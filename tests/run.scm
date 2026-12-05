(use-modules (guix extensions progress)
             (guix-progress session)
             (guix-progress observe)
             (guix-progress tui)
             (guix status)
             (guix build utils)
             ((guix build syscalls) #:select (mkdtemp!))
             (ice-9 format)
             (srfi srfi-1)
             (srfi srfi-64))

(define root (mkdtemp! (string-copy "/tmp/guix-progress-unit-XXXXXX")))
(define session (make-session '("build" "test") root))
(test-begin "guix-progress")

(test-equal "Guix accepts the channel metadata" "/modules"
  ((@@ (guix channels) channel-metadata-directory)
   (call-with-input-file ".guix-channel" (@@ (guix channels) read-channel-metadata))))

(test-assert "live process stamp can be read" (process-stamp (getpid)))
(test-equal "initial snapshot is readable" 'running
  (field (read-snapshot (session-directory session)) 'status))
(test-equal "live session is recognized" 'running
  (effective-status (session-snapshot session)))
(test-equal "PID reuse is detected" 'lost
  (effective-status (put-field (session-snapshot session) 'process-stamp "not-this-process")))
(test-equal "sessions from a previous boot are not live" 'lost
  (effective-status (put-field (session-snapshot session) 'boot-id "previous-boot")))
(test-equal "snapshot is private" #o600
  (logand #o777 (stat:perms (stat (string-append (session-directory session) "/snapshot.scm")))))
(test-equal "journal is private" #o600
  (logand #o777 (stat:perms (stat (string-append (session-directory session) "/events.scm")))))

(define (node id deps)
  `((id . ,id) (name . ,id) (kind . build) (state . pending)
    (system . "x86_64-linux") (outputs . ()) (deps . ,deps)))
(define graph
  `((roots . ("root"))
    (nodes . ,(list (node "root" '("left" "right"))
                   (node "left" '("shared"))
                   (node "right" '("shared"))
                   (node "shared" '())))))
(define rows (derivation-rows graph))
(test-equal "DAG retains both shared edges" 5 (length rows))
(test-equal "shared dependency is marked once" 1
  (count (lambda (row) (field row 'shared?)) rows))
(test-equal "flat view deduplicates derivations" 4
  (length (derivation-rows graph #:tree? #f)))
(test-equal "filter retains dependency ancestors" '("root" "left")
  (map (lambda (row) (field (field row 'node) 'id))
       (derivation-rows graph #:filter "left")))
(test-equal "flat filtering returns only matches" 1
  (length (derivation-rows graph #:tree? #f #:filter "left")))
(test-equal "folded descendants do not reappear as roots" 1
  (length (derivation-rows graph #:collapsed '("root"))))
(test-assert "cycles terminate"
  (< (length (derivation-rows `((roots . ("a"))
                                (nodes . ,(list (node "a" '("b")) (node "b" '("a")))))))
     5))
(test-equal "empty state renders a useful hint" #t
  (any (lambda (line) (and (string-contains (cdr line) "Start:") #t))
       (render-dashboard #f '() '())))
(test-assert "small terminal rendering fits its height"
  (<= (length (render-dashboard graph '() rows #:width 40 #:height 2)) 2))
(test-equal "full screen fits without scrolling" 24
  (length (render-dashboard graph '() rows #:width 100 #:height 24)))
(test-equal "terminal controls are neutralized" "a [31mb c"
  (clean-text "a\x1b[31mb\nc"))

(session-update-node! session "same-hash" (node "same-hash" '()))
(session-update-node! session "same-hash" '((phase . build)))
(test-equal "repeated nodes do not inflate counts" 1
  (field (work-counts (session-nodes session)) 'total))
(session-update-node! session "download" '((kind . substitution) (state . pending)))
(test-equal "substitutions are counted separately" 1
  (field (work-counts (session-nodes session) 'substitution) 'total))

(define drv "/gnu/store/00000000000000000000000000000000-example.drv")
(define empty (build-status))
(define start `(build-started ,drv "-" "armhf-linux" "/tmp/example.log" "42"))
(define started (compute-status start empty))
(record-event! session start empty started)
(test-equal "start captures architecture" "armhf-linux"
  (field (session-node session drv) 'system))
(define phase '(build-log 42 "starting phase `check'\n"))
(define checking (compute-status phase started))
(record-event! session phase started checking)
(test-equal "Guix phase parser is used" 'check (field (session-node session drv) 'phase))
(define fraction '(build-log 42 "[3/4] compile\n"))
(define compiling (compute-status fraction checking))
(record-event! session fraction checking compiling)
(test-equal "Ninja fractions are captured" 75.0 (field (session-node session drv) 'completion))
(define failure `(build-failed ,drv "-" "1" "test failure"))
(record-event! session failure compiling (compute-status failure compiling))
(test-equal "failures are not counted as successes" 'failed
  (field (session-node session drv) 'state))
(test-equal "failure reason is retained" "- 1 test failure"
  (field (session-node session drv) 'error))
(session-finish! session 'failed 1)
(test-equal "unstarted work is blocked when session fails" 'blocked
  (field (session-node session "same-hash") 'state))
(test-equal "actual failure remains failed" 'failed
  (field (session-node session drv) 'state))
(test-equal "final snapshot retains exit status" 1
  (field (read-snapshot (session-directory session)) 'exit-code))
(test-equal "session can be rediscovered" 1 (length (read-sessions root)))
(test-equal "history remains failed after process status changes" 'failed
  (effective-status (read-snapshot (session-directory session))))
(session-close! session)

(test-equal "time-machine carries the recording command through exec"
  '("time-machine" "-C" "channels.scm" "--" "progress" "--" "build" "hello")
  ((@@ (guix extensions progress) time-machine-command)
   '("time-machine" "-C" "channels.scm" "--" "build" "hello")))
(test-equal "ordinary arguments are not rewritten"
  '("build" "--" "hello")
  ((@@ (guix extensions progress) time-machine-command) '("build" "--" "hello")))

(let* ((module (resolve-module '(guix ui)))
       (original (module-ref module 'build-notifier))
       (recording (make-session '("test-unwind") root)))
  (catch 'test-unwind
    (lambda () (call-with-progress recording (lambda () (throw 'test-unwind))))
    (lambda _ #t))
  (test-assert "instrumentation is restored after an exception"
    (eq? original (module-ref module 'build-notifier)))
  (session-finish! recording 'failed 1)
  (session-close! recording))

(let ((result (test-runner-current)))
  (test-end "guix-progress")
  (delete-file-recursively root)
  (exit (if (zero? (test-runner-fail-count result)) 0 1)))
