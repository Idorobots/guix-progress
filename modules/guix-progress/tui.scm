;;; SPDX-License-Identifier: MIT
;;; An ANSI terminal UI, intentionally requiring no ncurses package at startup.

(define-module (guix-progress tui)
  #:use-module (guix build syscalls)
  #:use-module (guix-progress session)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:export (derivation-rows render-dashboard run-viewer clean-text))

(define (clean-text text)
  ;; Never interpret escape sequences from commands, errors or store names.
  (string-map (lambda (char)
                (if (or (char<? char #\space) (char=? char #\delete)) #\space char))
              (if (string? text) text (format #f "~a" text))))

(define (fit text width)
  (let* ((text (clean-text text)) (width (max 0 width)))
    (if (> (string-length text) width)
        (string-take text width)
        (string-pad-right text width))))

(define (duration start end)
  (if start
      (let* ((seconds (max 0 (inexact->exact (floor (- (or end (now)) start)))))
             (minutes (quotient seconds 60)))
        (format #f "~a:~2,'0d" minutes (modulo seconds 60)))
      "-"))

(define (rank node)
  (or (list-index (lambda (state) (eq? state (field node 'state)))
                  '(failed building substituting pending blocked cancelled
                    succeeded substituted available cached))
      99))

(define* (derivation-rows snapshot #:key (tree? #t) (cached? #f)
                         (filter "") (collapsed '()) (sort-name? #f))
  "Flatten the recorded DAG, preserving ancestors of matches and marking links."
  (let ((table (make-hash-table)) (seen (make-hash-table))
        (reachable (make-hash-table)) (matches (make-hash-table)) (rows '()))
    (for-each (lambda (node) (hash-set! table (field node 'id) node))
              (field snapshot 'nodes '()))
    (define (node<? a b)
      (if (or sort-name? (= (rank a) (rank b)))
          (string<? (field a 'name "") (field b 'name ""))
          (< (rank a) (rank b))))
    (define (children node)
      (sort (filter-map (lambda (id) (hash-ref table id))
                        (field node 'deps '())) node<?))
    (define (matches? node path)
      (let* ((id (field node 'id)) (cached (hash-ref matches id 'missing)))
        (case cached
          ((checking) #f)
          ((missing)
           (hash-set! matches id 'checking)
           (let ((result
                  (or (and (or cached? (not (eq? (field node 'kind) 'cached)))
                           (or (string-null? filter)
                               (string-contains-ci (field node 'name "") filter)
                               (string-contains-ci id filter)
                               (string-contains-ci (symbol->string (field node 'state)) filter)))
                      (any (lambda (child) (matches? child '())) (children node)))))
             (hash-set! matches id (and result #t))
             result))
          (else cached))))
    (define (mark-reachable! node)
      (unless (hash-ref reachable (field node 'id))
        (hash-set! reachable (field node 'id) #t)
        (for-each mark-reachable! (children node))))
    (define (visit node depth path)
      (let* ((id (field node 'id)) (shared? (hash-ref seen id)))
        (when (matches? node path)
          (set! rows (cons `((node . ,node) (depth . ,depth) (shared? . ,shared?)) rows))
          (hash-set! seen id #t)
          (unless (or shared? (member id collapsed))
            (for-each (lambda (child) (visit child (+ 1 depth) (cons id path)))
                      (children node))))))
    (if tree?
        (begin
          (for-each mark-reachable!
                    (filter-map (lambda (id) (hash-ref table id))
                                (field snapshot 'roots '())))
          (for-each (lambda (node) (visit node 0 '()))
                    (sort (filter-map (lambda (id) (hash-ref table id))
                                      (field snapshot 'roots '())) node<?))
          ;; Events can introduce work absent from the initial plan.
          (for-each (lambda (node)
                      (unless (or (hash-ref seen (field node 'id))
                                  (hash-ref reachable (field node 'id)))
                        (visit node 0 '())))
                    (sort (field snapshot 'nodes '()) node<?)))
        (for-each
         (lambda (node)
           (when (and (or cached? (not (eq? (field node 'kind) 'cached)))
                      (or (string-null? filter)
                          (string-contains-ci (field node 'name "") filter)
                          (string-contains-ci (field node 'id "") filter)
                          (string-contains-ci (symbol->string (field node 'state)) filter)))
             (set! rows (cons `((node . ,node) (depth . 0)) rows))))
         (sort (field snapshot 'nodes '()) node<?)))
    (reverse rows)))

(define (read-first-line file)
  (false-if-exception (call-with-input-file file read-line)))

(define (memory-summary)
  (or (false-if-exception
       (call-with-input-file "/proc/meminfo"
         (lambda (port)
           (let loop ((total #f) (available #f))
             (let ((line (read-line port)))
               (cond
                ((or (eof-object? line) (and total available))
                 (and total available
                      (format #f "Memory ~,1f / ~,1f GiB"
                              (/ (- total available) 1048576.0) (/ total 1048576.0))))
                (else
                 (let ((parts (string-tokenize line)))
                   (loop (if (string=? (car parts) "MemTotal:")
                             (string->number (cadr parts)) total)
                         (if (string=? (car parts) "MemAvailable:")
                             (string->number (cadr parts)) available))))))))))
      "Memory unavailable"))

(define* (render-full-dashboard snapshot sessions rows #:key (width 100) (height 30)
                           (selected 0) (offset 0) (filter "") (tree? #t)
                           (editing? #f) (details? #t))
  "Return (STYLE . TEXT) lines.  Rendering is separate from terminal effects."
  (let* ((nodes (field snapshot 'nodes '()))
         (builds (work-counts nodes)) (downloads (work-counts nodes 'substitution))
         (active (count (lambda (session) (eq? (effective-status session) 'running)) sessions))
         (chosen (and (< selected (length rows)) (field (list-ref rows selected) 'node)))
         (footer-lines (if details? 5 1))
         (capacity (max 1 (- height 8 footer-lines)))
         (visible (take (drop rows (min offset (length rows)))
                        (min capacity (max 0 (- (length rows) offset)))))
         (lines
          (list
           (cons 'title (format #f " GUIX PROGRESS   ~a   ~a active / ~a sessions   ~a"
                                (gethostname) active (length sessions)
                                (strftime "%H:%M:%S" (localtime (current-time)))))
           (cons 'normal (format #f " Load ~a   ~a"
                                 (or (read-first-line "/proc/loadavg") "unavailable")
                                 (memory-summary)))
           (cons 'session
                 (if snapshot
                     (format #f " ~a  PID ~a  ~a  elapsed ~a"
                             (field snapshot 'id) (field snapshot 'pid)
                             (effective-status snapshot)
                             (duration (field snapshot 'started) (field snapshot 'ended)))
                     " No recorded sessions. Start: guix progress -- build PACKAGE"))
           (cons 'normal (string-append " " (string-join (field snapshot 'command '()) " ")))
           (cons 'builds
                 (format #f " Builds ~a known | ~a running | ~a pending | ~a succeeded | ~a failed | ~a reused | ~a stopped"
                         (field builds 'total 0) (field builds 'building 0)
                         (field builds 'pending 0) (field builds 'succeeded 0)
                         (field builds 'failed 0) (field builds 'available 0)
                         (+ (field builds 'blocked 0) (field builds 'cancelled 0))))
           (cons 'downloads
                 (format #f " Substitutes ~a known | ~a active | ~a completed | ~a failed    Stage: ~a"
                         (field downloads 'total 0) (field downloads 'substituting 0)
                         (field downloads 'substituted 0) (field downloads 'failed 0)
                         (field snapshot 'stage 'idle)))
           (cons 'normal (format #f " ~a  Filter~a: ~a   Rows ~a-~a/~a   [shared] = another DAG edge"
                                 (if tree? "TREE" "LIST") (if editing? " (typing)" "") filter
                                 (if (null? rows) 0 (+ 1 offset))
                                 (+ offset (length visible)) (length rows)))
           (cons 'columns " STATE         BUILD SYSTEM     TIME    PHASE          DERIVATION"))))
    (for-each
     (lambda (row index)
       (let* ((node (field row 'node))
              (phase (or (field node 'phase) "-"))
              (percent (field node 'completion))
              (tree-prefix (if tree? (string-append (make-string (* 2 (min 16 (field row 'depth 0))) #\space)
                                                    (if (> (field row 'depth 0) 0) "`- " "")) "")))
         (set! lines
               (append lines
                       (list
                        (cons (if (= (+ offset index) selected) 'selected
                                  (field node 'state))
                              (format #f " ~a ~a ~a ~a ~a~a~a"
                                      (fit (field node 'state) 13)
                                      (fit (field node 'system "-") 16)
                                      (fit (duration (field node 'started) (field node 'ended)) 7)
                                      (fit (if percent (format #f "~a ~a%" phase (inexact->exact (round percent))) phase) 14)
                                      tree-prefix (field node 'name)
                                      (if (field row 'shared?) " [shared]" ""))))))))
     visible (iota (length visible)))
    (when (null? visible)
      (set! lines (append lines (list (cons 'normal " No matching derivations (cached prerequisites are pruned).")))))
    (when details?
      (set! lines
            (append (take (append lines (make-list height (cons 'normal "")))
                          (max 9 (- height 5)))
                    (list
                     (cons 'columns " SELECTED DERIVATION")
                     (cons 'normal (string-append " " (if chosen (field chosen 'id) "-")))
                     (cons 'normal (format #f " Outputs: ~a" (if chosen (string-join (field chosen 'outputs '()) " ") "-")))
                     (cons (if (and chosen (field chosen 'error)) 'failed 'normal)
                           (format #f " ~a" (if chosen (or (field chosen 'error) (field chosen 'log) "") "")))))))
    (append lines
            (list (cons 'footer " q Quit  Tab Session  / Filter  t Tree  s Sort  a Cached  Enter Details  j/k Move  <-/-> Fold")))))

(define* (render-dashboard snapshot sessions rows #:key (width 100) (height 30)
                           (selected 0) (offset 0) (filter "") (tree? #t)
                           (editing? #f) (details? #t))
  (if (or (< width 60) (< height 14))
      (take (list (cons 'title " GUIX PROGRESS")
                  (cons 'normal " Resize the terminal to at least 60 columns by 14 rows.")
                  (cons 'footer " q Quit"))
            (min 3 (max 1 height)))
      (render-full-dashboard snapshot sessions rows #:width width #:height height
                             #:selected selected #:offset offset #:filter filter
                             #:tree? tree? #:editing? editing? #:details? details?)))

(define (style-code style)
  (case style
    ((title) "1;37;44") ((session columns) "30;46") ((selected) "30;42")
    ((footer) "30;46") ((builds building) "1;32") ((downloads substituting) "1;36")
    ((failed blocked cancelled lost) "1;31") ((succeeded substituted) "32")
    ((cached available) "2;37") (else "0")))

(define (draw lines port width)
  (display "\x1b[H" port)
  (for-each (lambda (line index)
              (format port "\x1b[~am~a\x1b[0m\x1b[K"
                      (style-code (car line)) (fit (cdr line) (max 1 (- width 1))))
              (unless (= index (- (length lines) 1)) (display "\r\n" port)))
            lines (iota (length lines)))
  (display "\x1b[J" port)
  (force-output port))

(define (wait-input port seconds)
  (or (char-ready? port)
      (catch 'system-error
        (lambda ()
          (let* ((whole (inexact->exact (floor seconds)))
                 (micro (inexact->exact (floor (* 1000000 (- seconds whole))))))
            (pair? (car (select (list port) '() '() whole micro)))))
        (lambda args
          (if (= EINTR (system-error-errno args)) #f (apply throw args))))))

(define (read-key port refresh)
  (and (wait-input port refresh)
       (let ((char (read-char port)))
         (cond
          ((eof-object? char) "q")
          ((char=? char #\esc)
           (let loop ((key "\x1b") (left 6))
             (if (and (> left 0) (wait-input port 0.015))
                 (let* ((char (read-char port))
                        (next (string-append key (string char))))
                   (if (or (char-alphabetic? char) (char=? char #\~)) next
                       (loop next (- left 1))))
                 key)))
          (else (string char))))))

(define (call-with-terminal input output thunk)
  (let* ((fd (fileno input)) (original (tcgetattr fd))
         ;; Guix's record constructor is syntax, so reference it at expansion time.
         (raw ((@@ (guix build syscalls) termios)
                           (termios-input-flags original) (termios-output-flags original)
                           (termios-control-flags original)
                           (logand (termios-local-flags original)
                                   (lognot (logior (local-flags ICANON) (local-flags ECHO))))
                           (termios-line-discipline original) (termios-control-chars original)
                           (termios-input-speed original) (termios-output-speed original)))
         (stop? #f) (handlers '()))
    (define (leave-screen)
      (display "\x1b[0m\x1b[?25h\x1b[?1049l" output)
      (force-output output)
      (tcsetattr fd (tcsetattr-action TCSANOW) original))
    (define (enter-screen)
      (tcsetattr fd (tcsetattr-action TCSANOW) raw)
      (display "\x1b[?1049h\x1b[?25l\x1b[2J" output)
      (force-output output))
    (dynamic-wind
      (lambda ()
        (for-each (lambda (signal)
                    (set! handlers
                          (cons (cons signal (sigaction signal (lambda (_) (set! stop? #t)))) handlers)))
                  (list SIGINT SIGTERM))
        (set! handlers
              (cons (cons SIGTSTP
                          (sigaction SIGTSTP
                                     (lambda (_)
                                       (leave-screen)
                                       (kill (getpid) SIGSTOP)
                                       (enter-screen))))
                    handlers))
        (enter-screen))
      (lambda () (thunk (lambda () stop?)))
      (lambda ()
        (leave-screen)
        (for-each (lambda (entry) (sigaction (car entry) (cadr entry) (cddr entry))) handlers)))))

(define* (run-viewer #:key (root (state-directory)) (once? #f)
                     (session-id #f) (refresh 0.5))
  (define (pick sessions id)
    (or (and id (find (lambda (session) (string-prefix? id (field session 'id))) sessions))
        (find (lambda (session) (eq? (effective-status session) 'running)) sessions)
        (and (pair? sessions) (car sessions))))
  (if (or once? (not (and (isatty? (current-input-port)) (isatty? (current-output-port)))))
      (let* ((sessions (read-sessions root)) (snapshot (pick sessions session-id))
             (rows (derivation-rows snapshot)))
        (for-each (lambda (line) (display (clean-text (cdr line))) (newline))
                  (render-dashboard snapshot sessions rows #:height (+ 14 (length rows)) #:details? #f)))
      (call-with-terminal
       (current-input-port) (current-output-port)
       (lambda (stop?)
         (let loop ((id session-id) (selected 0) (offset 0) (filter "")
                    (editing? #f) (tree? #t) (cached? #f) (sort-name? #f)
                    (collapsed '()) (details? #t))
           (let* ((sessions (read-sessions root)) (snapshot (pick sessions id))
                  (id (and snapshot (field snapshot 'id)))
                  (rows (derivation-rows snapshot #:tree? tree? #:cached? cached?
                                         #:filter filter #:collapsed collapsed #:sort-name? sort-name?))
                  (selected (max 0 (min selected (- (length rows) 1))))
                  (height (max 1 (terminal-rows))) (width (terminal-columns))
                  (capacity (max 1 (- height 8 (if details? 5 1))))
                  (offset (max 0 (min offset selected)))
                  (offset (if (>= selected (+ offset capacity)) (+ 1 (- selected capacity)) offset)))
             (draw (render-dashboard snapshot sessions rows #:width width #:height height
                                     #:selected selected #:offset offset #:filter filter
                                     #:tree? tree? #:editing? editing? #:details? details?)
                   (current-output-port) width)
             (let* ((key (read-key (current-input-port) refresh))
                    (node (and (pair? rows) (field (list-ref rows selected) 'node)))
                    (node-id (and node (field node 'id))))
               (cond
                ((or (stop?) (and (not editing?) (member key '("q" "Q" "\x1b[21~")))) #t)
                (editing?
                 (cond
                  ((member key '("\r" "\n" "\x1b")) (set! editing? #f))
                  ((member key '("\x7f" "\b"))
                   (unless (string-null? filter) (set! filter (string-drop-right filter 1))))
                  ((and key (= (string-length key) 1) (char>=? (string-ref key 0) #\space))
                   (set! filter (string-append filter key))))
                 (loop id 0 0 filter editing? tree? cached? sort-name? collapsed details?))
                (else
                 (cond
                  ((member key '("j" "\x1b[B")) (set! selected (+ selected 1)))
                  ((member key '("k" "\x1b[A")) (set! selected (max 0 (- selected 1))))
                  ((equal? key "\x1b[6~") (set! selected (+ selected capacity)))
                  ((equal? key "\x1b[5~") (set! selected (max 0 (- selected capacity))))
                  ((equal? key "\t")
                   (let ((index (or (list-index (lambda (session) (equal? id (field session 'id))) sessions) 0)))
                     (when (pair? sessions)
                       (set! id (field (list-ref sessions (modulo (+ index 1) (length sessions))) 'id)))
                     (set! selected 0) (set! offset 0)))
                  ((equal? key "/") (set! editing? #t))
                  ((equal? key "t") (set! tree? (not tree?)))
                  ((equal? key "a") (set! cached? (not cached?)))
                  ((equal? key "s") (set! sort-name? (not sort-name?)))
                  ((member key '("\r" "\n")) (set! details? (not details?)))
                  ((and node-id (equal? key "\x1b[D")) (set! collapsed (cons node-id collapsed)))
                  ((and node-id (equal? key "\x1b[C")) (set! collapsed (delete node-id collapsed))))
                 (loop id selected offset filter editing? tree? cached? sort-name? collapsed details?))))))))))
