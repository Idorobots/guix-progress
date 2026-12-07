(use-modules (guix extensions progress)
             (guix-progress session)
             (guix-progress observe)
             (guix-progress tui)
             (guix-progress logs)
             (guix status)
             (guix build utils)
             ((guix build syscalls) #:select (mkdtemp!))
             (ice-9 format)
             (srfi srfi-1)
             (srfi srfi-11)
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
(test-equal "a live session has no inferred end" #f
  (effective-end (session-snapshot session)))
(test-equal "lost session time freezes at its last recorded update" 120
  (effective-end (put-field (put-field (session-snapshot session)
                                      'process-stamp "gone") 'updated 120)))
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
(define shared-path '("root" "right" "shared"))
(test-equal "selection preserves a shared occurrence instead of jumping to the first" 4
  ((@@ (guix-progress tui) selection-index) rows shared-path))
(test-equal "folding a selected occurrence falls back to its visible ancestor" 0
  ((@@ (guix-progress tui) selection-index)
   (derivation-rows graph #:collapsed '("root")) shared-path))
(test-equal "tree/list switching retains the selected derivation" 3
  ((@@ (guix-progress tui) selection-index)
   (derivation-rows graph #:tree? #f) shared-path))
(test-equal "flat view deduplicates derivations" 4
  (length (derivation-rows graph #:tree? #f)))
(define (ordered-node id state order . fields)
  (fold (lambda (entry result) (put-field result (car entry) (cdr entry)))
        (put-field (put-field (put-field (node id '()) 'state state)
                              'order order)
                   'started 1000)
        fields))
(define ordered-graph
  `((roots . ())
    (nodes . ,(list (ordered-node "built-early" 'succeeded 2 '(phase . "build"))
                    (ordered-node "pending-next" 'pending 1 '(phase . "configure"))
                    (ordered-node "built-late" 'succeeded 5 '(phase . "install"))
                    (ordered-node "building" 'building 4 '(phase . "check"))
                    (ordered-node "pending-later" 'pending 3 '(phase . "configure"))))))
(define* (row-ids graph #:key (tree? #f) sort-key)
  (map (lambda (row) (field (field row 'node) 'id))
       (derivation-rows graph #:tree? tree? #:sort-key sort-key)))
(test-equal "flat view lists active, pending, then built work in build order"
  '("building" "pending-next" "pending-later" "built-early" "built-late")
  (row-ids ordered-graph))
(test-equal "state sort uses state priority"
  '("building" "pending-later" "pending-next" "built-early" "built-late")
  (row-ids ordered-graph #:sort-key 'state))
(test-equal "phase sort orders by the phase column"
  '("built-early" "building" "pending-later" "pending-next" "built-late")
  (row-ids ordered-graph #:sort-key 'phase))
(test-equal "derivation sort orders by name"
  '("building" "built-early" "built-late" "pending-later" "pending-next")
  (row-ids ordered-graph #:sort-key 'derivation))
(define time-graph
  `((roots . ())
    (nodes . ,(list (ordered-node "slow" 'succeeded 1 '(started . 1000) '(ended . 1400))
                    (ordered-node "fast" 'succeeded 2 '(started . 1000) '(ended . 1100))
                    (ordered-node "active" 'building 3 '(started . 1000))))))
(test-equal "time sort orders by elapsed time and puts unfinished work last"
  '("fast" "slow" "active")
  (row-ids time-graph #:sort-key 'time))
(define system-graph
  `((roots . ())
    (nodes . ,(list (ordered-node "x" 'pending 1 '(system . "aarch64-linux"))
                    (ordered-node "y" 'pending 2 '(system . "x86_64-linux"))))))
(test-equal "system sort orders by build system"
  '("x" "y")
  (row-ids system-graph #:sort-key 'system))
(let ((line ((@@ (guix-progress tui) column-header-line) 'phase)))
  (test-equal "column header marks the sorted column" '(columns 40 45) (car line))
  (test-equal "column header labels keep their alignment"
    " STATE         BUILD SYSTEM     TIME    PHASE          DERIVATION" (cdr line)))
(test-equal "unsorted column header is plain"
  'columns (car ((@@ (guix-progress tui) column-header-line) #f)))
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

(define log-text
  (string-concatenate (map (lambda (n) (format #f "test-log-~2,'0d\n" n)) (iota 20))))
(define log-state (tail-feed '() log-text))
(test-equal "log tail retains the most recent ten lines"
  (map (lambda (n) (format #f "test-log-~2,'0d" n)) (iota 10 10))
  (tail-lines log-state))
(test-equal "partial writes extend one line instead of adding rows" '("hello world")
  (tail-lines (tail-feed (tail-feed '() "hello ") "world")))
(test-equal "CRLF split across writes is one line break" '("one" "two")
  (tail-lines (tail-feed (tail-feed '() "one\r") "\ntwo\n")))
(test-equal "real empty lines remain visible" '("one" "" "two")
  (tail-lines (tail-feed '() "one\n\ntwo\n")))
(test-assert "unbounded lines have bounded previews"
  (<= (string-length (car (tail-lines (tail-feed '() (make-string 100000 #\a))))) 2048))
(let-values (((prefix suffix) ((@@ (guix-progress logs) decode-chunk) #vu8(226 130) #vu8())))
  (test-equal "split UTF-8 is held until complete" "" prefix)
  (let-values (((text rest) ((@@ (guix-progress logs) decode-chunk) #vu8(172) suffix)))
    (test-equal "split UTF-8 decodes without corruption" "€" text)))
(define log-screen
  (render-dashboard graph '() rows #:height 40 #:selected 0 #:logs (tail-lines log-state)))
(test-equal "bottom pane displays at most ten log lines" 10
  (count (lambda (line) (eq? (car line) 'log)) log-screen))
(let ((output-row (list-index (lambda (line) (string-prefix? " Outputs:" (cdr line))) log-screen)))
  (test-equal "one blank line separates outputs from the build log" '(normal . "")
    (list-ref log-screen (+ 1 output-row)))
  (test-equal "build log follows the blank separator" (+ 2 output-row)
    (list-index (lambda (line) (eq? (car line) 'log)) log-screen)))
(test-equal "selected derivation has only one pane heading" 1
  (count (lambda (line) (string-contains (cdr line) "SELECTED DERIVATION")) log-screen))
(test-assert "selected log has no separate build-log heading"
  (not (any (lambda (line) (string-contains (cdr line) "BUILD LOG")) log-screen)))
(test-assert "cleared selection displays command output"
  (any (lambda (line) (string-contains (cdr line) "COMMAND LOG"))
       (render-dashboard graph '() rows #:selected #f #:logs '("command line"))))
(test-equal "no row stays highlighted after clearing selection" 0
  (count (lambda (line) (eq? (car line) 'selected))
         (render-dashboard graph '() rows #:selected #f)))
(let ((screen (render-dashboard graph '() rows #:logs '("command line"))))
  (test-assert "dashboard defaults to the command log with no derivation selected"
    (and (any (lambda (line) (string-contains (cdr line) "COMMAND LOG")) screen)
         (not (any (lambda (line) (eq? (car line) 'selected)) screen)))))
(define busy-graph
  `((nodes . ,(map (lambda (n) (node (format #f "job-~a" n) '())) (iota 40)))))
(define busy-rows (derivation-rows busy-graph))
(define (visible-derivations screen)
  (count (lambda (line) (memq (car line) '(selected pending))) screen))
(for-each
 (lambda (height)
   (let ((screen (render-dashboard busy-graph '() busy-rows #:height height #:selected 0
                                   #:logs (tail-lines log-state)))
         (command-screen (render-dashboard busy-graph '() busy-rows #:height height
                                           #:selected #f #:logs (tail-lines log-state))))
     (test-equal (format #f "all ten build log lines take priority at height ~a" height)
       10 (count (lambda (line) (eq? (car line) 'log)) screen))
     (test-equal (format #f "all ten command log lines take priority at height ~a" height)
       10 (count (lambda (line) (eq? (car line) 'log)) command-screen))
     (test-assert (format #f "log and derivation panes fit height ~a" height)
       (and (= height (length screen)) (= height (length command-screen))
            (or (= height 14) (> (visible-derivations screen) 0))
            (> (visible-derivations command-screen) 0)))))
 '(14 15 18 24 30))
(let* ((logs (tail-lines log-state))
       (full (render-dashboard busy-graph '() busy-rows #:height 30 #:selected 0 #:logs logs))
       (short (render-dashboard busy-graph '() busy-rows #:height 30 #:selected 0 #:logs (take logs 3))))
  (test-equal "fewer available log lines return rows to the derivation list" 7
    (- (visible-derivations short) (visible-derivations full)))
  (test-equal "only available log lines are rendered" 3
    (count (lambda (line) (eq? (car line) 'log)) short)))
(let ((screen (render-dashboard graph '() rows #:height 14 #:selected 0 #:details? #f
                                #:logs (tail-lines log-state))))
  (test-assert "hiding details retains the selected derivation heading"
    (any (lambda (line) (string-contains (cdr line) "SELECTED DERIVATION")) screen))
  (test-equal "hiding details retains all ten log lines" 10
    (count (lambda (line) (eq? (car line) 'log)) screen)))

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
(define other-drv "/gnu/store/11111111111111111111111111111111-other.drv")
(define other-start `(build-started ,other-drv "-" "armhf-linux" "/tmp/other.log" "43"))
(define parallel (compute-status other-start compiling))
(record-event! session other-start compiling parallel)
(record-event! session '(build-log 43 "other job output\n") parallel parallel)
(record-event! session '(build-log 42 "selected job output\n") parallel parallel)
(session-flush-logs! session)
(test-assert "parallel builder output is attributed by PID"
  (member "selected job output" (tail-lines (read-tail (session-log-file session drv)))))
(test-equal "parallel jobs do not mix their log tails" '("other job output")
  (tail-lines (read-tail (session-log-file session other-drv))))
(let ((preview (string-append root "/empty-preview.scm"))
      (log (string-append root "/available-build.log")))
  (write-tail! preview '())
  (call-with-output-file log (lambda (port) (display "available build output\n" port)))
  (test-equal "empty previews fall back to the available build log" '("available build output")
    (selected-log-lines #f `((id . ,drv) (log-tail . ,preview) (log . ,log))))
  (call-with-output-file preview (lambda (port) (display "(broken" port)))
  (test-equal "unreadable previews also fall back to the build log" '("available build output")
    (selected-log-lines #f `((id . ,drv) (log-tail . ,preview) (log . ,log)))))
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

(let ((recording (make-session '("cancel-test") root)))
  (session-update-node! recording "active" '((state . building) (started . 100)))
  (session-finish! recording 'interrupted 130)
  (let* ((snapshot (session-snapshot recording))
         (end (field snapshot 'ended))
         (active (session-node recording "active")))
    (test-equal "cancelled derivations receive the session end timestamp" end
      (field active 'ended))
    (test-equal "cancelled session end remains fixed on repeated finalization" end
      (begin (session-finish! recording 'failed 1)
             (effective-end (session-snapshot recording))))
    (let* ((legacy (put-field snapshot 'ended 120))
           (old-node (put-field active 'ended #f))
           (legacy (put-field legacy 'nodes (list old-node)))
           (screen (render-dashboard legacy (list legacy) (derivation-rows legacy))))
      (test-assert "old cancelled derivation timers use the recorded session end"
        (any (lambda (line) (and (eq? (car line) 'cancelled)
                                (string-contains (cdr line) "0:20"))) screen))))
  (session-close! recording))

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
