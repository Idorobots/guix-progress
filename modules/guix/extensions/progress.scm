;;; SPDX-License-Identifier: MIT

(define-module (guix extensions progress)
  #:use-module (guix scripts)
  #:use-module (guix ui)
  #:use-module (guix-progress session)
  #:use-module (guix-progress observe)
  #:use-module (guix-progress tui)
  #:use-module (guix-progress logs)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-11)
  #:export (guix-progress))

(define (show-help)
  (display "Usage: guix progress [OPTIONS] [-- COMMAND ARGS...]

With no command, display recorded Guix sessions using Guile-Ncurses.
With a command, run the normal Guix subcommand and record its build activity.
The command's stdout, diagnostics, and exit status retain their usual meaning.

  --once                 print a plain-text snapshot and exit
  --session              browse and choose a recorded session
  --session=ID           open a recorded session directly (prefix accepted)
  --list-sessions        list recorded sessions with date, status and command
  --refresh=SECONDS      viewer refresh interval (default: 0.5)
  --state-directory=DIR  session storage directory
  --record-only          suppress the wrapper's session announcements
  -h, --help             display this help

Examples:
  guix progress -- build hello
  guix progress -- system image --system=armhf-linux configuration.scm
  guix progress
  guix progress --list-sessions
  guix progress --session
  guix time-machine -C channels.scm -- progress -- build hello

Viewer keys: q quit, Tab active session, S browse sessions, / filter,
             T tree/list, a cached, s state, b system, t time, p phase,
             d derivation sort, j/k, arrows or mouse wheel move, left/right fold,
             Escape command log, Enter details, PgUp/PgDn.
"))

(define (list-recorded-sessions)
  (let ((sessions (read-sessions (state-directory))))
    (if (null? sessions)
        (format #t "No recorded sessions.~%")
        (for-each (lambda (line) (display line) (newline))
                  (session-summary-lines sessions)))))

(define (time-machine-command command)
  ;; Carry the session through time-machine's exec.  The extension must be
  ;; discoverable by the selected Guix as well as by the invoking Guix.
  (match command
    (("time-machine" args ...)
     (let-values (((options inner) (break (lambda (arg) (string=? arg "--")) args)))
       (if (and (pair? inner) (pair? (cdr inner))
                (not (string=? (cadr inner) "progress")))
           (append '("time-machine") options '("--" "progress" "--") (cdr inner))
           command)))
    (_ command)))

(define (run-recorded command record-only?)
  (let* ((resume (getenv "GUIX_PROGRESS_SESSION"))
         (previous (and resume (read-snapshot resume)))
         ;; A shell or another child may inherit this variable. Only exec of
         ;; the same process resumes a journal; a new client gets a new session.
         (same-process? (and previous (= (field previous 'pid 0) (getpid))
                             (equal? (field previous 'process-stamp)
                                     (process-stamp (getpid)))))
         (session (if same-process? (resume-session resume) (make-session command)))
         (record-only? (or record-only? (and same-process? (field previous 'record-only?))))
         (previous-env (getenv "GUIX_PROGRESS_SESSION"))
         (finished? #f))
    (define owner (getpid))
    (define (finish status code)
      (unless finished?
        (set! finished? #t)
        (when (and (eq? status 'succeeded)
                   (field (session-snapshot session) 'dry-run?))
          (set! status 'dry-run))
        (session-finish! session status code)
        (unless record-only?
          (let ((counts (work-counts (session-nodes session))))
            (format (current-error-port)
                    "progress: ~a; ~a builds succeeded, ~a failed, ~a reused (~a known).~%"
                    status (field counts 'succeeded 0) (field counts 'failed 0)
                    (field counts 'available 0) (field counts 'total 0))))
        (session-close! session)))
    (define (with-signals thunk)
      (let ((previous '()))
        (dynamic-wind
          (lambda ()
            (for-each
             (lambda (signal)
               (let ((old (sigaction signal)))
                 (unless (eqv? (car old) SIG_IGN)
                   (set! previous (cons (cons signal old) previous))
                   (sigaction signal
                              (lambda (_)
                                 (when (= (getpid) owner)
                                   (finish 'interrupted (+ 128 signal)))
                                (sigaction signal (car old) (cdr old))
                                (kill (getpid) signal))))))
             (list SIGINT SIGTERM)))
          thunk
          (lambda ()
            (for-each (lambda (entry)
                        (sigaction (car entry) (cadr entry) (cddr entry)))
                      previous)))))
    (setenv "GUIX_PROGRESS_SESSION" (session-directory session))
    (session-update! session 'stage 'evaluating)
    (session-update! session 'active-command command)
    (session-update! session 'record-only? record-only?)
    (session-save! session #t)
    (unless record-only?
      (format (current-error-port) "progress: session ~a; view with 'guix progress'.~%"
              (field (session-snapshot session) 'id)))
    (catch #t
      (lambda ()
        (call-with-values
            (lambda ()
              (call-with-command-log
               (field (session-snapshot session) 'command-log
                      (string-append (session-directory session) "/command-log.scm"))
               (lambda ()
                 (with-signals
                  (lambda ()
                    (call-with-progress session
                      (lambda () (apply run-guix (time-machine-command command)))))))))
          (lambda results
            (finish 'succeeded 0)
            (if previous-env (setenv "GUIX_PROGRESS_SESSION" previous-env)
                (unsetenv "GUIX_PROGRESS_SESSION"))
            (apply values results))))
      (lambda (key . args)
        (let ((code (if (eq? key 'quit)
                        (cond ((null? args) 0)
                              ((integer? (car args)) (car args))
                              ((eq? (car args) #t) 0)
                              (else 1))
                        1)))
          (finish (cond ((zero? code) 'succeeded)
                        ((memv code '(130 143)) 'interrupted)
                        (else 'failed)) code))
        (if previous-env (setenv "GUIX_PROGRESS_SESSION" previous-env)
            (unsetenv "GUIX_PROGRESS_SESSION"))
        (apply throw key args)))))

(define-command (guix-progress . args)
  (category development)
  (synopsis "run Guix commands with recorded build activity, or view sessions")
  (let loop ((args args) (once? #f) (session #f) (browse? #f)
             (list-sessions? #f) (refresh 0.5) (record-only? #f))
    (match args
      (() (if list-sessions?
              (list-recorded-sessions)
              (run-viewer #:once? once? #:session-id session
                          #:refresh refresh #:browse? browse?)))
      (((or "--help" "-h")) (show-help))
      (("--" command ...)
       (when (null? command) (error "expected a Guix command after --"))
       (run-recorded command record-only?))
      (("--once" rest ...)
       (loop rest #t session browse? list-sessions? refresh record-only?))
      (("--session" rest ...)
       (loop rest once? session #t list-sessions? refresh record-only?))
      (("--list-sessions" rest ...)
       (loop rest once? session browse? #t refresh record-only?))
      (("--record-only" rest ...)
       (loop rest once? session browse? list-sessions? refresh #t))
      ((option rest ...)
       (cond
        ((string-prefix? "--state-directory=" option)
         (setenv "GUIX_PROGRESS_STATE_DIRECTORY" (substring option 18))
         (loop rest once? session browse? list-sessions? refresh record-only?))
        ((string-prefix? "--session=" option)
         (loop rest once? (substring option 10) browse? list-sessions? refresh
               record-only?))
        ((string-prefix? "--refresh=" option)
         (let ((value (string->number (substring option 10))))
           (unless (and (real? value) (<= 0.1 value 60))
             (error "refresh interval must be between 0.1 and 60 seconds" option))
           (loop rest once? session browse? list-sessions? value record-only?)))
        (else (error "unknown progress option; use -- before the Guix command" option)))))))
