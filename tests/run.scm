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
(test-equal "phase sort orders by the visible phase column"
  '("building" "pending-later" "pending-next" "built-early" "built-late")
  (row-ids ordered-graph #:sort-key 'phase))
(let* ((done (ordered-node "done" 'succeeded 1 '(phase . "install")
                           '(completion . 100)))
       (row `((node . ,done) (path . ("done")) (depth . 0)))
       (text ((@@ (guix-progress tui) row-text) row #f 2000)))
  (test-assert "a completed build displays the finished phase"
    (string-contains text "finished"))
  (test-assert "a completed build hides its stale phase and progress"
    (not (string-contains text "install"))))
(let* ((failed (ordered-node "failed" 'failed 1 '(phase . "check")
                             '(completion . 50)))
       (row `((node . ,failed) (path . ("failed")) (depth . 0)))
       (text ((@@ (guix-progress tui) row-text) row #f 2000)))
  (test-assert "a broken build retains the phase where it failed"
    (string-contains text "check 50%"))
  (test-assert "a broken build is not shown as finished"
    (not (string-contains text "finished"))))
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
(let* ((cross (ordered-node "cross" 'pending 1 '(system . "x86_64-linux")
                            '(target . "aarch64-linux")))
       (row `((node . ,cross) (path . ("cross")) (depth . 0)))
       (text ((@@ (guix-progress tui) row-text) row #f 2000))
       (build-index (string-contains text "x86_64-linux"))
       (target-index (string-contains text "aarch64-linux")))
  (test-assert "row shows build and target systems separately"
    (and build-index target-index (< build-index target-index))))
(let* ((native (ordered-node "native" 'pending 1 '(system . "x86_64-linux")))
       (row `((node . ,native) (path . ("native")) (depth . 0)))
       (text ((@@ (guix-progress tui) row-text) row #f 2000))
       (fit (@@ (guix-progress tui) fit))
       (target-column (string-append (fit "x86_64-linux" 16) " " (fit "-" 16))))
  (test-assert "a missing target renders a dash in the target column"
    (string-contains text target-column)))
(let ((line ((@@ (guix-progress tui) column-header-line) 'phase)))
  (test-equal "column header marks the sorted column"
    '(columns (57 62 column-sorted)) (car line))
  (test-equal "column header labels keep their alignment"
    " STATE         BUILD SYSTEM     TARGET SYSTEM    TIME    PHASE          DERIVATION"
    (cdr line)))
(test-equal "unsorted column header is plain"
  'columns (car ((@@ (guix-progress tui) column-header-line) #f)))
(test-assert "derivation header carries the active filter"
  (string-suffix? "DERIVATION (filter: left)"
                  (cdr ((@@ (guix-progress tui) column-header-line) #f "left"))))
(test-assert "an empty filter adds no header suffix"
  (string-suffix? "DERIVATION"
                  (cdr ((@@ (guix-progress tui) column-header-line) #f ""))))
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
(define (line-has-style? line styles)
  (let ((style (car line)))
    (if (pair? style)
        (or (memq (car style) styles)
            (any (lambda (span) (memq (caddr span) styles)) (cdr style)))
        (memq style styles))))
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
(let ((first-log (list-index (lambda (line) (eq? (car line) 'log)) log-screen))
      (selected-row (list-index (lambda (line) (string-contains (cdr line) "SELECTED DERIVATION"))
                                log-screen))
      (output-row (list-index (lambda (line) (string-prefix? " Outputs:" (cdr line)))
                              log-screen)))
  (test-assert "selected details form a footer before the build log"
    (and first-log selected-row (< selected-row first-log)))
  (test-assert "selected footer retains outputs"
    (and selected-row output-row (< selected-row output-row)
         (< output-row first-log))))
(test-equal "selected derivation has only one footer heading" 1
  (count (lambda (line) (string-contains (cdr line) "SELECTED DERIVATION")) log-screen))
(test-assert "selected derivation name is in the selected heading"
  (any (lambda (line) (and (string-contains (cdr line) "SELECTED DERIVATION")
                           (string-contains (cdr line) "root")))
       log-screen))
(test-equal "selected heading uses one space before the derivation name"
  " SELECTED DERIVATION root"
  (cdr (find (lambda (line) (string-contains (cdr line) "SELECTED DERIVATION"))
             log-screen)))
(test-equal "build log heading carries no derivation name" " BUILD LOG"
  (cdr (find (lambda (line) (string-contains (cdr line) "BUILD LOG")) log-screen)))
(let* ((logged (put-field (node "logged" '()) 'log "/tmp/full-build.log"))
       (logged-graph `((roots . ("logged"))
                       (nodes . (,logged))))
       (logged-screen (render-dashboard logged-graph '() (derivation-rows logged-graph)
                                       #:height 24 #:selected 0)))
  (test-equal "build log heading names the full log file"
    " BUILD LOG /tmp/full-build.log"
    (cdr (find (lambda (line) (string-contains (cdr line) "BUILD LOG"))
               logged-screen))))
(let ((log-heading (list-index (lambda (line) (string-contains (cdr line) "BUILD LOG"))
                                     log-screen)))
  (test-equal "blank line separates selected details from the build log" '(normal . "")
    (list-ref log-screen (- log-heading 1))))
(test-assert "selected section orders path, state, then outputs"
  (let ((path (list-index (lambda (line) (equal? (cdr line) " root"))
                          log-screen))
        (state (list-index (lambda (line) (string-contains (cdr line) " State: pending"))
                           log-screen))
        (outputs (list-index (lambda (line) (string-contains (cdr line) " Outputs:"))
                             log-screen)))
    (and path state outputs (< path state outputs))))
(test-assert "selected section no longer shows a phase"
  (not (any (lambda (line) (string-contains (cdr line) "Phase:")) log-screen)))
(let* ((outputs (list (string-append "/gnu/store/" (make-string 48 #\a) "-one")
                      (string-append "/gnu/store/" (make-string 48 #\b) "-two")
                      (string-append "/gnu/store/" (make-string 48 #\c) "-three")))
       (multiple (put-field (node "multiple-outputs" '()) 'outputs outputs))
       (graph `((roots . ("multiple-outputs")) (nodes . (,multiple))))
       (screen (render-dashboard graph '() (derivation-rows graph)
                                 #:width 72 #:height 32 #:selected 0))
       (lines (map cdr screen)))
  (test-assert "all selected outputs remain visible after wrapping"
    (every (lambda (output)
             (any (lambda (line) (and (string-contains line output) #t)) lines))
           outputs))
  (test-assert "wrapped selected output lines fit the terminal width"
    (every (lambda (line)
             (or (not (any (lambda (output) (string-contains line output)) outputs))
                 (<= (string-length line) 72)))
           lines)))
(test-assert "selected log has a build-log heading"
  (any (lambda (line) (and (eq? (car line) 'section)
                           (string-contains (cdr line) "BUILD LOG")))
       log-screen))
(let ((stage-row (find (lambda (line) (string-contains (cdr line) "Stage"))
                        log-screen)))
  (test-assert "Stage label stays bold in the rendered row"
    (line-has-style? stage-row '(section))))
(test-assert "cleared selection displays command output"
  (any (lambda (line) (string-contains (cdr line) "COMMAND LOG"))
       (render-dashboard graph '() rows #:selected #f #:logs '("command line"))))
(test-equal "no row stays highlighted after clearing selection" 0
  (count (lambda (line) (line-has-style? line '(selected)))
         (render-dashboard graph '() rows #:selected #f)))
(let ((screen (render-dashboard graph '() rows #:logs '("command line"))))
  (test-assert "dashboard defaults to the command log with no derivation selected"
    (and (any (lambda (line) (string-contains (cdr line) "COMMAND LOG")) screen)
         (not (any (lambda (line) (eq? (car line) 'selected)) screen)))))
(define busy-graph
  `((nodes . ,(map (lambda (n) (node (format #f "job-~a" n) '())) (iota 40)))))
(define busy-rows (derivation-rows busy-graph))
(define (visible-derivations screen)
  (count (lambda (line) (line-has-style? line '(selected pending))) screen))
(for-each
 (lambda (case)
   (let ((height (car case)) (selected-logs (cadr case)) (command-logs (caddr case)))
     (let ((screen (render-dashboard busy-graph '() busy-rows #:height height #:selected 0
                                     #:logs (tail-lines log-state)))
           (command-screen (render-dashboard busy-graph '() busy-rows #:height height
                                             #:selected #f #:logs (tail-lines log-state))))
       (test-equal (format #f "build log lines fit height ~a" height)
         selected-logs (count (lambda (line) (eq? (car line) 'log)) screen))
       (test-equal (format #f "command log lines fit height ~a" height)
         command-logs (count (lambda (line) (eq? (car line) 'log)) command-screen))
       (test-assert (format #f "log and derivation panes fit height ~a" height)
         (and (= height (length screen)) (= height (length command-screen))
              (or (<= height 15) (> (visible-derivations screen) 0))
              (> (visible-derivations command-screen) 0))))))
 '((14 0 3) (15 0 4) (18 2 7) (24 8 10) (30 10 10)))
(let* ((logs (tail-lines log-state))
       (full (render-dashboard busy-graph '() busy-rows #:height 30 #:selected 0 #:logs logs))
       (short (render-dashboard busy-graph '() busy-rows #:height 30 #:selected 0 #:logs (take logs 3))))
  (test-equal "fewer available log lines return rows to the derivation list" 7
    (- (visible-derivations short) (visible-derivations full)))
  (test-equal "only available log lines are rendered" 3
    (count (lambda (line) (eq? (car line) 'log)) short)))
(let* ((long (string-append "log-prefix-" (make-string 120 #\x)))
       (screen (render-dashboard graph '() rows #:width 60 #:height 30 #:selected 0
                                 #:logs (list long)))
       (log-lines (filter (lambda (line) (eq? (car line) 'log)) screen)))
  (test-assert "long log lines wrap onto multiple rows"
    (> (length log-lines) 1))
  (test-assert "wrapped log rows fit the terminal width"
    (every (lambda (line) (<= (string-length (cdr line)) 59)) log-lines))
  (test-equal "wrapped log rows retain all text" long
    (string-concatenate
     (map (lambda (line) (string-drop (cdr line) 1)) log-lines))))
(let* ((raw (map (lambda (n)
                   (format #f "~a-~a" n (make-string 100 #\x)))
                 (iota 6)))
       (screen (render-dashboard graph '() rows #:width 60 #:height 40 #:selected 0
                                 #:logs raw))
       (log-lines (filter (lambda (line) (eq? (car line) 'log)) screen)))
  (test-equal "ten-line cap applies after log wrapping" 10 (length log-lines))
  (test-assert "the newest wrapped log content is retained"
    (any (lambda (line) (string-contains (cdr line) "5-")) log-lines))
  (test-assert "older wrapped log content is dropped"
    (not (any (lambda (line) (string-contains (cdr line) "0-")) log-lines))))
(let ((screen (render-dashboard graph '() rows #:height 14 #:selected 0 #:details? #f
                                #:logs (tail-lines log-state))))
  (test-assert "hiding details retains the selected derivation heading"
    (any (lambda (line) (string-contains (cdr line) "SELECTED DERIVATION")) screen))
  (test-equal "hiding details leaves log room" 1
    (count (lambda (line) (eq? (car line) 'log)) screen)))

(let* ((capacity (@@ (guix-progress tui) capacity-stats))
       (gib (expt 1024 3))
       (system `((cpu . 40.0)
                  (memory . ,(capacity (* 16 gib) (* 6 gib)))
                  (disk . ,(capacity (* 128 gib) (* 32 gib)))
                  (load . (1.0 2.0 3.0))
                  (cores . 4) (hostname . "host") (sysname . "Linux")
                  (release . "6.12") (machine . "x86_64")
                  (ip . "192.0.2.1")))
       (screen (render-dashboard graph '() rows #:width 130 #:height 24
                                 #:filter "left" #:system system))
       (mem (cdr (list-ref screen 4)))
       (disk (cdr (list-ref screen 5)))
       (load (cdr (list-ref screen 6))))
  (test-assert "header shows builder system and IP"
    (any (lambda (line) (and (string-contains (cdr line) "host - Linux 6.12 x86_64")
                             (string-contains (cdr line) "IP 192.0.2.1")))
         screen))
  (test-assert "filter moves into the derivation header"
    (any (lambda (line) (string-contains (cdr line) "DERIVATION (filter: left)")) screen))
  (test-assert "CPU, memory, disk and load bars are rendered"
    (every (lambda (label)
             (any (lambda (line) (and (string-prefix? (string-append " " label)
                                                      (cdr line))
                                      (string-contains (cdr line) "[")))
                  screen))
           '("CPU" "MEM" "DISK" "LOAD")))
  (test-assert "disk sits immediately below memory and uses used / total"
    (and (string-prefix? " DISK" disk) (string-contains disk "75.0%")))
  (test-assert "memory retains available-memory usage semantics"
    (string-contains mem "62.5%"))
  (for-each
   (lambda (label memory-value disk-value load-value)
     (let ((memory-end (+ (string-contains mem memory-value (string-contains mem label))
                          (string-length memory-value)))
           (disk-end (+ (string-contains disk disk-value) (string-length disk-value)))
           (load-end (+ (string-contains load load-value) (string-length load-value))))
       (test-equal "capacity numbers align vertically" memory-end disk-end)
       (test-equal "load numbers align with capacity numbers, not units" memory-end load-end)
       (test-equal "capacity units follow the numeric column" " GiB"
         (substring mem memory-end (+ memory-end 4)))
       (test-equal "load leaves the units column blank" "    "
         (substring load load-end (+ load-end 4)))))
   '("total:" "used:" "free:") '("16.0" "10.0" "6.0")
   '("128.0" "96.0" "32.0") '("1.00" "2.00" "3.00"))
  (test-assert "load line labels all three intervals"
    (every (lambda (label) (string-contains load label)) '("1 min:" "5 min:" "15 min:")))
  (test-equal "title fills the terminal width for a right-aligned clock" 130
    (string-length (cdar screen)))
  (test-assert "elapsed label is absent from the header"
    (not (any (lambda (line) (string-contains (cdr line) "elapsed")) (take screen 8))))
  (test-equal "blank line follows the load bar" '(normal . "")
    (list-ref screen 7))
  (test-assert "load line does not show a core count"
    (not (any (lambda (line) (string-contains (cdr line) "cores")) screen)))
  (test-assert "build stats occupy the main content"
    (and (any (lambda (line) (string-contains (cdr line) "Builds")) screen)
         (any (lambda (line) (string-contains (cdr line) "Substitutes")) screen)))
  (test-assert "footer no longer carries filter or row counts"
    (not (any (lambda (line) (or (string-contains (cdr line) "Rows ")
                                 (string-contains (cdr line) "Filter:")))
              (take-right screen 1)))))
(let* ((disk-stats (@@ (guix-progress tui) disk-stats))
       (fs ((@ (guix build syscalls) statfs) "/gnu/store"))
       (size ((@ (guix build syscalls) file-system-block-size) fs))
       (stats (disk-stats)))
  (test-equal "disk capacity comes from the store's filesystem"
    (* size ((@ (guix build syscalls) file-system-block-count) fs))
    (field stats 'total))
  (test-equal "unavailable store filesystem yields no metric" #f
    (disk-stats (string-append root "/missing-store")))
  (test-equal "zero-capacity filesystems yield no metric" #f
    ((@@ (guix-progress tui) capacity-stats) 0 0)))
(let* ((screen (render-dashboard graph '() rows #:width 130 #:height 24))
       (disk (cdr (list-ref screen 5))))
  (test-assert "unavailable disk metrics display n/a without failing"
    (and (string-prefix? " DISK" disk)
         (string-contains disk "n/a]") (string-contains disk "total:")
         (string-contains disk "free:"))))
(let ((bars (@@ (guix-progress tui) bar-text))
      (metric-style (@@ (guix-progress tui) metric-style)))
  (test-equal "usage bars keep a fixed width" 44 (string-length (bars 50)))
  (test-assert "overloaded bars cap their fill but show the value"
    (string-contains (bars 250) ">100%"))
  (test-equal "metric colours follow glances thresholds" '(ok careful warning critical)
    (map (lambda (value) (metric-style value 50 70 90)) '(10 60 80 95)))
  (test-equal "load uses its own thresholds" '(ok careful warning critical)
    (map (lambda (value) (metric-style value 70 100 500)) '(50 80 150 600))))
(let* ((stats ((@@ (guix-progress tui) stats-lines)
               '((stage . building))
               '((total . 10) (building . 1) (pending . 2) (succeeded . 3)
                 (failed . 1) (available . 4) (blocked . 0) (cancelled . 0))
               '((total . 6) (substituting . 1) (pending . 1)
                 (substituted . 2) (failed . 1))))
       (substitutes (list-index (lambda (line) (string-contains (cdr line) "Substitutes"))
                                stats))
       (download-stats (take (drop stats (+ substitutes 1)) 5))
       (stage (list-index (lambda (line) (string-contains (cdr line) "Stage")) stats))
       (stage-line (list-ref stats stage))
       (succeeded (find (lambda (line) (string-contains (cdr line) "succeeded")) stats))
       (failed (find (lambda (line) (string-contains (cdr line) "failed")) stats)))
  (test-equal "Stage sits above Builds" 0 stage)
  (test-assert "Stage label is bold" (line-has-style? stage-line '(section)))
  (test-equal "only the Stage label carries bold styling"
    (list (list 0 6 'section)) (cdr (car stage-line)))
  (test-assert "Stage name is right aligned"
    (and (= 34 (string-length (cdr stage-line)))
         (string-suffix? "building" (cdr stage-line))))
  (test-assert "Result sits directly under Stage"
    (string-contains (cdr (list-ref stats 1)) "Result"))
  (test-assert "Result label is bold"
    (line-has-style? (list-ref stats 1) '(section)))
  (test-equal "blank line follows Result" '(normal . "")
    (list-ref stats 2))
  (test-equal "blank line follows Builds" '(normal . "")
    (list-ref stats (- substitutes 1)))
  (test-equal "blank line follows Substitutes" '(normal . "")
    (list-ref stats (- (length stats) 1)))
  (test-assert "substitute counters include pending work"
    (any (lambda (line) (string-contains (cdr line) "pending")) download-stats))
  (test-assert "substitute counters use build lifecycle labels"
    (and (any (lambda (line) (string-contains (cdr line) "running")) download-stats)
         (any (lambda (line) (string-contains (cdr line) "succeeded")) download-stats)
         (not (any (lambda (line) (string-contains (cdr line) "active")) download-stats))
         (not (any (lambda (line) (string-contains (cdr line) "completed")) download-stats))))
  (test-assert "succeeded value is green" (line-has-style? succeeded '(succeeded)))
  (test-assert "failed value is red" (line-has-style? failed '(failed))))
(test-equal "long commands wrap to the terminal width"
  '(" alpha beta" " gamma")
  ((@@ (guix-progress tui) wrapped-command)
   '((command . ("alpha" "beta" "gamma"))) 12))
(define (active-live id started)
  `((schema . 1) (id . ,id) (pid . ,(getpid))
    (process-stamp . ,(process-stamp (getpid)))
    (status . running) (started . ,started) (command . ("build" ,id))))
(define (active-done id started status)
  `((schema . 1) (id . ,id) (pid . 0) (status . ,status)
    (started . ,started) (ended . ,started) (command . ("build" ,id))))
(let* ((live (active-live "live" 900))
       (new (active-live "new" 1100))
       (old (active-done "old" 800 'succeeded))
       (fast (active-done "fast" 1200 'succeeded))
       (finished (put-field (active-live "finished" 900) 'status 'succeeded)))
  (test-equal "initial active sessions only include running work plus an explicit choice"
    '("live" "old")
    ((@@ (guix-progress tui) initial-active-ids) (list live old) "old"))
  (test-equal "new running and fast completed sessions join the active set"
    '("new" "fast")
    ((@@ (guix-progress tui) new-active-ids)
     '("live") '("live" "old") (list new old live fast) 1000))
  (test-equal "completed active sessions stay visible until the viewer exits"
    '("finished")
    (map (lambda (session) (field session 'id))
         ((@@ (guix-progress tui) active-session-list)
          (list finished) '("finished"))))
  (test-equal "dashboard title counts active sessions and names the current one"
    " GUIX PROGRESS - 2/2 - fast - 0:00"
    ((@@ (guix-progress tui) dashboard-title) fast (list live fast)))
  (test-equal "session date uses the recorded start time"
    (strftime "%Y-%m-%d %H:%M:%S" (localtime 1200))
    ((@@ (guix-progress tui) session-date) fast))
  (let ((summary ((@@ (guix-progress tui) session-summary-lines)
                  (list finished old))))
    (test-assert "session list has date, status, id and command columns"
      (and (string-contains (car summary) "STARTED")
           (string-contains (car summary) "STATUS")
           (string-contains (car summary) "SESSION")
           (string-contains (car summary) "COMMAND")))
    (test-assert "session summary includes the completed status and command"
      (any (lambda (line)
             (and (string-contains line "succeeded")
                  (string-contains line "finished")
                  (string-contains line "build finished")))
           summary)))
  (let* ((screen ((@@ (guix-progress tui) render-session-browser)
                  (list finished old) #:width 100 #:height 10 #:selected 1))
         (selected (find (lambda (line) (line-has-style? line '(selected))) screen)))
    (test-assert "session browser names its purpose"
      (string-contains (cdr (car screen)) "SELECT SESSION"))
    (test-assert "session browser shows status, id and command"
      (any (lambda (line)
             (and (string-contains (cdr line) "succeeded")
                  (string-contains (cdr line) "old")
                  (string-contains (cdr line) "build old")))
           screen))
    (test-assert "session browser highlights the chosen row"
      (and selected (string-contains (cdr selected) "old"))))
  (test-assert "session browser explains an empty history"
    (any (lambda (line) (string-contains (cdr line) "No recorded sessions."))
         ((@@ (guix-progress tui) render-session-browser) '() #:height 8))))
(test-assert "folded subtrees are marked"
  (any (lambda (line) (string-contains (cdr line) "root [+]"))
       (render-dashboard graph '() (derivation-rows graph #:collapsed '("root"))
                         #:height 24)))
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
        (any (lambda (line) (and (line-has-style? line '(cancelled))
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
