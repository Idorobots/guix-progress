;;; SPDX-License-Identifier: MIT
;;; Durable, per-user build sessions.  Snapshot files contain data, never code.

(define-module (guix-progress session)
  #:use-module (guix build utils)
  #:use-module (guix-progress logs)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 match)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:export (field put-field state-directory make-session resume-session
            session-directory session-snapshot session-node session-nodes
            session-update! session-add-roots! session-update-node!
            session-journal! session-save! session-finish! session-close!
            session-log-file session-append-log! session-flush-logs! session-reset-log!
            session-builder session-set-builder!
            read-snapshot read-sessions effective-status effective-end work-counts
            process-stamp now))

(define* (field object key #:optional (default #f))
  (match (assq key (or object '()))
    ((_ . value) value)
    (#f default)))

(define (put-field object key value)
  (acons key value (alist-delete key object)))

(define (now)
  (let ((time (gettimeofday)))
    (+ (car time) (/ (cdr time) 1000000.0))))

(define (state-directory)
  (or (getenv "GUIX_PROGRESS_STATE_DIRECTORY")
      (string-append (or (getenv "XDG_STATE_HOME")
                         (string-append (or (getenv "HOME") ".")
                                        "/.local/state"))
                     "/guix-progress")))

(define (process-stamp pid)
  ;; Linux start time disambiguates PID reuse, including after an exec.
  (false-if-exception
   (call-with-input-file (format #f "/proc/~a/stat" pid)
     (lambda (port)
       (let* ((line (read-line port))
              (fields (string-tokenize
                       (substring line (+ 2 (string-rindex line #\)))))))
         (list-ref fields 19))))))

(define %boot-id
  (false-if-exception
   (call-with-input-file "/proc/sys/kernel/random/boot_id" read-line)))

(define-record-type <session>
  (%session directory metadata nodes journal lock last-save dirty? logs builders)
  session?
  (directory session-directory)
  (metadata session-metadata set-session-metadata!)
  (nodes session-table)
  (journal session-journal)
  (lock session-lock)
  (last-save session-last-save set-session-last-save!)
  (dirty? session-dirty? set-session-dirty!)
  (logs session-logs)
  (builders session-builders))

(define (open-journal directory)
  (let* ((file (string-append directory "/events.scm"))
         (port (open-file file "a")))
    (chmod file #o600)
    (fcntl (fileno port) F_SETFD FD_CLOEXEC)
    port))

(define* (make-session command #:optional (root (state-directory)))
  (mkdir-p root)
  (let* ((root (canonicalize-path root))
         (id (format #f "~a-~a-~a" (getpid) (car (gettimeofday))
                     (cdr (gettimeofday))))
         (directory (string-append root "/" id))
         (metadata `((schema . 1) (id . ,id) (pid . ,(getpid))
                     (boot-id . ,%boot-id)
                     (process-stamp . ,(process-stamp (getpid)))
                     (command . ,command) (status . running)
                     (command-log . ,(string-append directory "/command-log.scm"))
                     (stage . evaluating) (started . ,(now)) (roots . ())))
         (session #f))
    (mkdir directory #o700)
    (set! session (%session directory metadata (make-hash-table)
                            (open-journal directory)
                            (make-recursive-mutex) 0 #t (make-hash-table) (make-hash-table)))
    (mkdir (string-append directory "/logs") #o700)
    (session-journal! session 'session-started command)
    (session-save! session #t)
    session))

(define (resume-session directory)
  (let ((data (read-snapshot directory)))
    (unless (and data (= (field data 'pid 0) (getpid))
                 (equal? (field data 'process-stamp) (process-stamp (getpid))))
      (error "cannot resume a session belonging to another process" directory))
    (let ((table (make-hash-table)))
      (for-each (lambda (node) (hash-set! table (field node 'id) node))
                (field data 'nodes '()))
      (%session directory (alist-delete 'nodes data) table
                (open-journal directory)
                (make-recursive-mutex) 0 #t (make-hash-table) (make-hash-table)))))

(define (session-node session id)
  (hash-ref (session-table session) id))

(define (session-nodes session)
  (hash-map->list (lambda (id node) node) (session-table session)))

(define (session-snapshot session)
  (with-mutex (session-lock session)
    (put-field (session-metadata session) 'nodes
               (sort (session-nodes session)
                     (lambda (a b) (string<? (field a 'id) (field b 'id)))))))

(define (session-update! session key value)
  (with-mutex (session-lock session)
    (set-session-metadata! session
                           (put-field (session-metadata session) key value))
    (set-session-dirty! session #t)))

(define (session-add-roots! session roots)
  (with-mutex (session-lock session)
    (session-update! session 'roots
                     (delete-duplicates
                      (append (field (session-metadata session) 'roots '()) roots)))))

(define (session-update-node! session id changes)
  (with-mutex (session-lock session)
    (let ((old (or (session-node session id)
                   `((id . ,id) (name . ,(basename id))
                     (kind . build) (state . pending) (deps . ()) (outputs . ())))))
      (hash-set! (session-table session) id
                 (fold (lambda (entry result)
                         (put-field result (car entry) (cdr entry)))
                       old changes))
      (set-session-dirty! session #t))))

(define (session-log-file session id)
  (string-append (session-directory session) "/logs/" (basename id) ".scm"))

(define (session-append-log! session id text)
  (with-mutex (session-lock session)
    (let* ((file (session-log-file session id))
           (old (hash-ref (session-logs session) id)))
      (hash-set! (session-logs session) id
                 (tail-feed (or old (read-tail file)) text)))))

(define (session-reset-log! session id)
  (with-mutex (session-lock session)
    (hash-set! (session-logs session) id '())))

(define (session-flush-logs! session)
  (with-mutex (session-lock session)
    (unless (zero? (hash-count (const #t) (session-logs session)))
      (mkdir-p (string-append (session-directory session) "/logs"))
      (hash-for-each (lambda (id state)
                       (write-tail! (session-log-file session id) state))
                     (session-logs session))
      (hash-clear! (session-logs session)))))

(define (session-set-builder! session pid id)
  (with-mutex (session-lock session)
    (if id (hash-set! (session-builders session) (or pid id) id)
        (hash-remove! (session-builders session) pid))))

(define (session-builder session pid)
  (with-mutex (session-lock session)
    (if pid (hash-ref (session-builders session) pid)
        ;; Unmultiplexed output can only be attributed unambiguously to one job.
        (let ((ids (delete-duplicates
                    (hash-map->list (lambda (pid id) id) (session-builders session)))))
          (and (= (length ids) 1) (car ids))))))

(define (session-journal! session event data)
  (with-mutex (session-lock session)
    (let ((port (session-journal session)))
      (unless (port-closed? port)
        (write (list (now) event data) port)
        (newline port)
        (force-output port)))))

(define* (session-save! session #:optional (force? #f))
  (with-mutex (session-lock session)
    (let ((time (now)))
      (when (or force? (and (session-dirty? session)
                           (> (- time (session-last-save session)) 0.3)))
        (session-update! session 'updated time)
        (let ((temporary (string-append (session-directory session) "/snapshot.tmp"))
              (destination (string-append (session-directory session) "/snapshot.scm")))
          (call-with-output-file temporary
            (lambda (port) (write (session-snapshot session) port) (newline port)))
          (chmod temporary #o600)
          (rename-file temporary destination))
        (set-session-last-save! session time)
        (set-session-dirty! session #f)))))

(define* (session-finish! session status #:optional (exit-code 0))
  (with-mutex (session-lock session)
    (when (eq? (field (session-metadata session) 'status) 'running)
      (session-update! session 'status status)
      (session-update! session 'stage 'finished)
      (session-update! session 'ended (now))
      (session-update! session 'exit-code exit-code)
      (unless (memq status '(succeeded dry-run))
        (for-each
         (lambda (node)
           (when (memq (field node 'state) '(pending building substituting))
             (session-update-node! session (field node 'id)
                                   `((state . ,(if (eq? status 'interrupted)
                                                    'cancelled 'blocked))
                                     (ended . ,(field (session-metadata session) 'ended))))))
         (session-nodes session)))
      (session-journal! session 'session-finished (list status exit-code))
      (session-flush-logs! session)
      (session-save! session #t))))

(define (session-close! session)
  (unless (port-closed? (session-journal session))
    (close-port (session-journal session))))

(define (read-snapshot directory)
  (false-if-exception
   (call-with-input-file (string-append directory "/snapshot.scm")
     (lambda (port)
       (let ((data (read port)))
         (and (list? data) (equal? (field data 'schema) 1) data))))))

(define* (read-sessions #:optional (root (state-directory)))
  (if (file-exists? root)
      (sort (filter-map
             (lambda (entry)
               (and (not (string-prefix? "." entry))
                    (read-snapshot (string-append root "/" entry))))
             (or (scandir root) '()))
            (lambda (a b) (> (field a 'started 0) (field b 'started 0))))
      '()))

(define (effective-status snapshot)
  (let ((status (field snapshot 'status)))
    (if (and (eq? status 'running)
             (not (and (or (not (field snapshot 'boot-id))
                           (equal? (field snapshot 'boot-id) %boot-id))
                       (false-if-exception (begin (kill (field snapshot 'pid) 0) #t))
                       (equal? (field snapshot 'process-stamp)
                               (process-stamp (field snapshot 'pid))))))
        'lost
        status)))

(define (effective-end snapshot)
  ;; A vanished client cannot record its exact end.  Freeze at its last known
  ;; update rather than continuing to charge elapsed time forever.  This also
  ;; handles old recordings that have a terminal status but no end timestamp.
  (or (field snapshot 'ended)
      (and (not (eq? (effective-status snapshot) 'running))
           (or (field snapshot 'updated) (field snapshot 'started)))))

(define* (work-counts nodes #:optional (kind 'build))
  (fold (lambda (node counts)
          (if (eq? (field node 'kind) kind)
              (let ((state (field node 'state)))
                (put-field (put-field counts 'total (+ 1 (field counts 'total 0)))
                           state (+ 1 (field counts state 0))))
              counts))
        '() nodes))
