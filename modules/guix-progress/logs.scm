;;; SPDX-License-Identifier: MIT
;;; Bounded log tails and byte-transparent capture of the command's descriptors.

(define-module (guix-progress logs)
  #:use-module (guix utils)
  #:use-module (ice-9 binary-ports)
  #:use-module (ice-9 match)
  #:use-module (ice-9 popen)
  #:use-module (rnrs bytevectors)
  #:use-module (rnrs io ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-11)
  #:use-module (srfi srfi-14)
  #:export (tail-feed tail-lines read-tail write-tail! read-build-tail
            call-with-command-log capture-main))

(define %line-limit 2048)
(define %separators (char-set #\return #\newline))
(define (value state key default)
  (match (assq key state) ((_ . result) result) (#f default)))
(define (last-lines lines)
  (drop lines (max 0 (- (length lines) 10))))
(define (bounded-line text)
  (string-take-right text (min %line-limit (string-length text))))

(define (tail-feed state text)
  "Append text, retaining ten recent lines, a partial line, and CRLF state."
  (let loop ((offset 0) (lines (value state 'lines '()))
             (partial (value state 'partial ""))
             (open? (value state 'open? #f)) (cr? (value state 'cr? #f)))
    (if (= offset (string-length text))
        `((lines . ,lines) (partial . ,partial) (open? . ,open?) (cr? . ,cr?))
        (let ((end (string-index text %separators offset)))
          (cond
           ((and cr? (= (or end -1) offset) (char=? (string-ref text offset) #\newline))
            (loop (+ offset 1) lines partial open? #f))
           (end
            (loop (+ end 1)
                  (last-lines (append lines
                                      (list (bounded-line (string-append partial (substring text offset end))))))
                  "" #f (char=? (string-ref text end) #\return)))
           (else
            (loop (string-length text) lines
                  (bounded-line (string-append partial (substring text offset))) #t #f)))))))

(define (tail-lines state)
  (last-lines (append (value state 'lines '())
                      (if (value state 'open? #f) (list (value state 'partial "")) '()))))

(define (read-tail file)
  (or (and file (false-if-exception
   (call-with-input-file file
     (lambda (port)
       (set-port-encoding! port "UTF-8")
                     (let ((state (read port)))
                       (and (list? state) state))))))
      '()))

(define (write-tail! file state)
  (let ((temporary (string-append file ".tmp")))
    (call-with-output-file temporary
      (lambda (port)
        (set-port-encoding! port "UTF-8")
        (write state port) (newline port)))
    (chmod temporary #o600)
    (rename-file temporary file)))

(define %build-tail-cache (make-hash-table))
(define (read-build-tail file)
  "Read local legacy logs, including gzip/bzip2. Cache by file identity/mtime."
  (or (and file
           (false-if-exception
            (let* ((stat (stat file))
                   (stamp (list (stat:ino stat) (stat:mtime stat)
                                (stat:mtimensec stat) (stat:size stat)))
                   (cached (hash-ref %build-tail-cache file)))
              (if (and cached (equal? stamp (car cached)))
                  (cdr cached)
                  (let ((state '()))
                    ;; An active compressed log may end mid-stream. Preserve
                    ;; complete text decoded before an incomplete final block.
                    (false-if-exception
                     (call-with-input-file file
                       (lambda (port)
                         (call-with-decompressed-port
                          (cond ((string-suffix? ".gz" file) 'gzip)
                                ((string-suffix? ".bz2" file) 'bzip2)
                                (else 'none))
                          port
                          (lambda (input)
                            (set-port-encoding! input "UTF-8")
                            (set-port-conversion-strategy! input 'substitute)
                            (let loop ()
                              (let ((text (get-string-n input 8192)))
                                (unless (eof-object? text)
                                  (set! state (tail-feed state text))
                                  (loop)))))))))
                    (when (> (hash-count (const #t) %build-tail-cache) 32)
                      (hash-clear! %build-tail-cache))
                    (let ((lines (tail-lines state)))
                      (hash-set! %build-tail-cache file (cons stamp lines))
                      lines))))))
      '()))

(define (decode-chunk bytes pending)
  ;; Preserve a multibyte UTF-8 character split across pipe reads. Invalid
  ;; bytes are substituted in the preview only; forwarding is byte-for-byte.
  (let* ((bytes (if (zero? (bytevector-length pending)) bytes
                    (let ((both (make-bytevector (+ (bytevector-length pending)
                                                   (bytevector-length bytes)))))
                      (bytevector-copy! pending 0 both 0 (bytevector-length pending))
                      (bytevector-copy! bytes 0 both (bytevector-length pending) (bytevector-length bytes))
                      both)))
         (size (bytevector-length bytes))
         (cut (let loop ((index (- size 1)))
                (if (or (< index 0) (< index (- size 4))) size
                    (let ((byte (bytevector-u8-ref bytes index)))
                      (cond
                       ((<= #x80 byte #xbf) (loop (- index 1)))
                       (else
                        (let ((need (cond ((<= #xc2 byte #xdf) 2)
                                          ((<= #xe0 byte #xef) 3)
                                          ((<= #xf0 byte #xf4) 4) (else 1))))
                          (if (< (- size index) need) index size))))))))
         (prefix (make-bytevector cut)) (suffix (make-bytevector (- size cut))))
    (bytevector-copy! bytes 0 prefix 0 cut)
    (bytevector-copy! bytes cut suffix 0 (- size cut))
    (let ((input (open-bytevector-input-port prefix)))
      (set-port-encoding! input "UTF-8")
      (set-port-conversion-strategy! input 'substitute)
      (values (get-string-all input) suffix))))

(define (capture-loop inputs outputs file)
  (define state (read-tail file))
  (define fragments (make-hash-table))
  (define dirty? #f)
  (define saved 0)
  (define (save!)
    (when dirty?
      (write-tail! file state)
      (set! saved (get-internal-real-time))
      (set! dirty? #f)))
  (let loop ((inputs inputs))
    (if (null? inputs)
        (save!)
        (let ((ready (car (select inputs '() '() 0 100000))))
          (for-each
           (lambda (input)
             (let* ((data (get-bytevector-some input))
                    (output (assq-ref outputs input))
                    (pending (hashq-ref fragments input #vu8())))
               (if (eof-object? data)
                   (begin
                     (when (> (bytevector-length pending) 0)
                       (set! state (tail-feed state "�"))
                       (set! dirty? #t))
                     (set! inputs (delq input inputs))
                     (close-port input))
                   (begin
                     (put-bytevector output data)
                     (force-output output)
                     (let-values (((text suffix) (decode-chunk data pending)))
                       (hashq-set! fragments input suffix)
                       (set! state (tail-feed state text))
                       (set! dirty? #t))))))
           ready)
          (when (> (- (get-internal-real-time) saved) (/ internal-time-units-per-second 10))
            (save!))
          (loop inputs)))))

(define (call-with-command-log file thunk)
  "Tee descriptors 1/2 to FILE's bounded preview, including subprocess output.
The small reader process survives exec handoffs and drains both pipes."
  (if (equal? (getenv "GUIX_PROGRESS_CAPTURE_FILE") file)
      (thunk)
      (let* ((stdout (current-output-port)) (stderr (current-error-port))
             (_ (begin (force-output stdout) (force-output stderr)))
             (out (fdopen (dup 1) "wb")) (err (fdopen (dup 2) "wb"))
             (out-fifo (string-append file ".stdout.fifo"))
             (err-fifo (string-append file ".stderr.fifo"))
             (ready (string-append file ".ready"))
             (keepers '())
             (previous (getenv "GUIX_PROGRESS_CAPTURE_FILE"))
             (helper-args
              (append '("guile" "--no-auto-compile")
                      (append-map (lambda (path) (list "-L" path)) (reverse %load-path))
                      (append-map (lambda (path) (list "-C" path)) (reverse %load-compiled-path))
                      (list "-c" "(use-modules (guix-progress logs)) (apply capture-main (cdr (command-line)))"
                            file)))
             (pid #f))
        (for-each (lambda (port) (fcntl (fileno port) F_SETFD FD_CLOEXEC))
                  (list out err))
        (dynamic-wind
          (lambda ()
            ;; Private FIFOs let the C spawn path close unrelated descriptors.
            ;; Keep both sides open until the helper has opened its readers.
            (for-each (lambda (path) (mknod path 'fifo #o600 0)) (list out-fifo err-fifo))
            (set! keepers (map (lambda (path) (open-file path "r+")) (list out-fifo err-fifo)))
            (set! pid ((@@ (ice-9 popen) piped-process)
                       (readlink "/proc/self/exe") (cdr helper-args) #f #f))
            (let wait ((remaining 1000))
              (unless (file-exists? ready)
                (when (or (zero? remaining) (not (zero? (car (waitpid pid WNOHANG)))))
                  (error "command log helper failed to start"))
                (usleep 10000)
                (wait (- remaining 1))))
            (let ((out-write (open-file out-fifo "wb")) (err-write (open-file err-fifo "wb")))
              (dup2 (fileno out-write) 1) (dup2 (fileno err-write) 2)
              (close-port out-write) (close-port err-write))
            (for-each close-port keepers)
            (setenv "GUIX_PROGRESS_CAPTURE_FILE" file))
          thunk
          (lambda ()
            (force-output stdout) (force-output stderr)
            (dup2 (fileno out) 1) (dup2 (fileno err) 2)
            (close-port out) (close-port err)
            (if previous (setenv "GUIX_PROGRESS_CAPTURE_FILE" previous)
                (unsetenv "GUIX_PROGRESS_CAPTURE_FILE"))
            ;; Usually EOF is immediate. Do not wait indefinitely for a command
            ;; which intentionally left a background child holding stdout open.
            (let loop ((remaining 100))
              (when (and (zero? (car (waitpid pid WNOHANG))) (> remaining 0))
                (usleep 10000)
                (loop (- remaining 1)))))))))

(define (capture-main file)
  (sigaction SIGINT SIG_IGN)
  (sigaction SIGTERM SIG_IGN)
  (let* ((input (open-file "/dev/null" "r"))
         (paths (list (string-append file ".stdout.fifo") (string-append file ".stderr.fifo")))
         (inputs (map (lambda (path) (open-file path "rb")) paths))
         (outputs (list (current-output-port) (current-error-port))))
    (dup2 (fileno input) 0)
    (close-port input)
    (call-with-output-file (string-append file ".ready") (lambda (port) (display "ready" port)))
    (catch #t
      (lambda ()
        (capture-loop inputs (map cons inputs outputs) file)
        (for-each (lambda (path) (false-if-exception (delete-file path)))
                  (cons (string-append file ".ready") paths))
        (primitive-exit 0))
      (lambda (key . args)
        (format (cadr outputs) "progress: command log capture failed: ~s ~s~%" key args)
        (force-output (cadr outputs))
        (primitive-exit 1)))))
