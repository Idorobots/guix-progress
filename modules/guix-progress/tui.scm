;;; SPDX-License-Identifier: MIT
;;; Dashboard model and navigation, with a lazily loaded Guile-Ncurses backend.

(define-module (guix-progress tui)
  #:autoload (guix-progress curses)
  (call-with-curses curses-size curses-draw curses-read-keys)
  #:use-module (guix-progress session)
  #:use-module (guix-progress logs)
  #:use-module ((guix store) #:select (derivation-log-file))
  #:use-module (guix build syscalls)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:export (derivation-rows render-dashboard run-viewer clean-text selected-log-lines))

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

(define (wrap-text text width)
  (let ((width (max 1 width)))
    (let loop ((words (string-tokenize text)) (line "") (lines '()))
      (cond
       ((null? words)
        (reverse (if (string-null? line) lines (cons line lines))))
       (else
        (let* ((word (car words))
               (candidate (if (string-null? line) word
                              (string-append line " " word))))
          (cond
           ((<= (string-length candidate) width)
            (loop (cdr words) candidate lines))
           ((string-null? line)
            (let ((head (string-take word width))
                  (tail (string-drop word width)))
              (loop (if (string-null? tail) (cdr words) (cons tail (cdr words)))
                    "" (cons head lines))))
           (else
            (loop words "" (cons line lines))))))))))

(define (wrapped-command snapshot width)
  (let* ((text (if snapshot
                   (string-join (field snapshot 'command '()) " ")
                   "No recorded sessions. Start: guix progress -- build PACKAGE"))
         (lines (wrap-text text (max 1 (- width 2)))))
    (map (lambda (line) (string-append " " line))
         (if (null? lines) (list "") lines))))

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
                         (filter "") (collapsed '()) (sort-key #f))
  "Flatten the recorded DAG, preserving ancestors of matches and marking links."
  (let ((table (make-hash-table)) (seen (make-hash-table))
        (reachable (make-hash-table)) (matches (make-hash-table)) (rows '()))
    (for-each (lambda (node) (hash-set! table (field node 'id) node))
              (field snapshot 'nodes '()))
    (define session-end
      (or (and snapshot (effective-end snapshot))
          (and snapshot (now))))
    (define (name<? a b)
      (let ((na (field a 'name "")) (nb (field b 'name "")))
        (if (string=? na nb)
            (string<? (field a 'id "") (field b 'id ""))
            (string<? na nb))))
    (define (string-key key node)
      (let ((value (field node key)))
        (cond ((string? value) value)
              ((not value) "-")
              (else (format #f "~a" value)))))
    (define (string-field-order key)
      (lambda (a b)
        (let ((sa (string-key key a)) (sb (string-key key b)))
          (cond ((string<? sa sb) #t)
                ((string<? sb sa) #f)
                (else (name<? a b))))))
    (define (state-order a b)
      (let ((ra (rank a)) (rb (rank b)))
        (if (= ra rb) (name<? a b) (< ra rb))))
    (define (elapsed node)
      (let* ((started (field node 'started))
             (end (or (field node 'ended) session-end)))
        (and started end (max 0 (- end started)))))
    (define (time-order a b)
      (let ((ta (or (elapsed a) +inf.0))
            (tb (or (elapsed b) +inf.0)))
        (cond ((< ta tb) #t) ((> ta tb) #f) (else (name<? a b)))))
    (define (tree-default-order a b)
      (if (= (rank a) (rank b))
          (name<? a b)
          (< (rank a) (rank b))))
    (define (node<? a b)
      (case sort-key
        ((state) (state-order a b))
        ((system) ((string-field-order 'system) a b))
        ((time) (time-order a b))
        ((phase) ((string-field-order 'phase) a b))
        ((derivation) (name<? a b))
        (else (tree-default-order a b))))
    (define (flat-group node)
      (case (field node 'state)
        ((building substituting) 0)
        ((pending) 1)
        (else 2)))
    (define (flat-order node)
      (or (field node 'order) (field node 'started) (field node 'ended)
          +inf.0))
    (define (flat-default-order a b)
      (let ((ga (flat-group a)) (gb (flat-group b)))
        (if (= ga gb)
            (let ((oa (flat-order a)) (ob (flat-order b)))
              (cond ((< oa ob) #t) ((> oa ob) #f) (else (name<? a b))))
            (< ga gb))))
    (define (flat-node<? a b)
      (if sort-key (node<? a b) (flat-default-order a b)))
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
      (let* ((id (field node 'id)) (shared? (hash-ref seen id))
             (child-nodes (children node))
             (folded? (and (member id collapsed) (pair? child-nodes))))
        (when (matches? node path)
          (set! rows (cons `((node . ,node) (path . ,(reverse (cons id path)))
                            (depth . ,depth) (shared? . ,shared?)
                            (folded? . ,folded?)) rows))
          (hash-set! seen id #t)
          (unless (or shared? (member id collapsed))
            (for-each (lambda (child) (visit child (+ 1 depth) (cons id path)))
                      child-nodes)))))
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
             (set! rows (cons `((node . ,node) (path . (,(field node 'id)))
                               (depth . 0)) rows))))
         (sort (field snapshot 'nodes '()) flat-node<?)))
    (reverse rows)))

(define (read-cpu-times)
  (false-if-exception
   (call-with-input-file "/proc/stat"
     (lambda (port)
       (let* ((parts (string-tokenize (read-line port)))
              (values (and (pair? parts) (string=? (car parts) "cpu")
                           (map string->number (cdr parts)))))
         (when (and values (>= (length values) 5))
           (cons (apply + values)
                 (+ (list-ref values 3) (list-ref values 4)))))))))

(define (cpu-percent previous current)
  (and previous current
       (let ((total (- (car current) (car previous)))
             (idle (- (cdr current) (cdr previous))))
         (and (> total 0)
              (max 0 (min 100 (* 100.0 (/ (- total idle) total))))))))

(define (memory-percent)
  (or (false-if-exception
       (call-with-input-file "/proc/meminfo"
         (lambda (port)
           (let loop ((total #f) (available #f))
             (let ((line (read-line port)))
               (cond
                ((or (eof-object? line) (and total available))
                 (and total available
                      (* 100.0 (/ (- total available) total))))
                (else
                 (let ((parts (string-tokenize line)))
                   (loop (if (string=? (car parts) "MemTotal:")
                             (string->number (cadr parts)) total)
                         (if (string=? (car parts) "MemAvailable:")
                             (string->number (cadr parts)) available))))))))))
      #f))

(define (load-averages)
  (false-if-exception
   (call-with-input-file "/proc/loadavg"
     (lambda (port)
       (let ((parts (string-tokenize (read-line port))))
         (and (>= (length parts) 3)
              (map string->number (take parts 3))))))))

(define (cpu-count)
  (or (false-if-exception
       (call-with-input-file "/proc/cpuinfo"
         (lambda (port)
           (let loop ((count 0))
             (let ((line (read-line port)))
               (cond ((eof-object? line) (and (> count 0) count))
                     ((string-prefix? "processor" line) (loop (+ count 1)))
                     (else (loop count))))))))
      1))

(define (local-ip)
  (or (false-if-exception
       (any (lambda (interface)
              (let ((address (interface-address interface)))
                (and address
                     (= (sockaddr:fam address) AF_INET)
                     (zero? (logand (interface-flags interface)
                                    IFF_LOOPBACK))
                     (inet-ntop AF_INET (sockaddr:addr address)))))
            (network-interfaces)))
      "no IP"))

(define* (system-stats #:optional (cpu #f))
  (let ((uts (false-if-exception (uname))))
    `((cpu . ,cpu)
      (memory . ,(memory-percent))
      (load . ,(load-averages))
      (cores . ,(cpu-count))
      (hostname . ,(or (and uts (utsname:nodename uts)) (gethostname)))
      (sysname . ,(or (and uts (utsname:sysname uts)) "Linux"))
      (release . ,(or (and uts (utsname:release uts)) "?"))
      (machine . ,(or (and uts (utsname:machine uts)) "?"))
      (ip . ,(local-ip)))))

(define %bar-fill-width 36)

(define (metric-style value careful warning critical)
  (cond ((>= value critical) 'critical)
        ((>= value warning) 'warning)
        ((>= value careful) 'careful)
        (else 'ok)))

(define (bar-text percent)
  (if percent
      (let* ((value (max 0 percent))
             (filled (inexact->exact
                      (round (* %bar-fill-width (min value 100) 0.01))))
             (value-text (if (>= value 100)
                             (format #f " ~a100%" (if (> value 100) ">" " "))
                             (format #f "~5,1f%" value))))
        (format #f "[~a~a~a]"
                (make-string filled #\=)
                (make-string (- %bar-fill-width filled) #\space)
                value-text))
      (format #f "[~a   n/a]" (make-string %bar-fill-width #\space))))

(define (bar-line label percent right width careful warning critical)
  (let* ((bar (bar-text percent))
         (start 6)
         (level (and percent (metric-style percent careful warning critical)))
         (right-width (max 0 (- width start (string-length bar) 4)))
         (text (string-append " " (fit label 4) " " bar "    "
                              (fit (or right "") right-width)))
         (style (if level
                    (list 'normal (list start (+ start (string-length bar)) level))
                    'normal)))
    (cons style text)))

(define %stats-width 34)

(define (stat-line label value style)
  (let* ((text (format #f "  ~a~6@a"
                       (string-pad-right label (- %stats-width 8)) value))
         (spans (if (and style (not (zero? value)))
                    (list (list 28 %stats-width style))
                    '())))
    (if (null? spans)
        (cons 'normal text)
        (cons (cons 'normal spans) text))))

(define (stat-spans entry offset width)
  (let ((style (car entry)))
    (if (pair? style)
        (map (lambda (span)
               (list (+ offset (car span))
                     (+ offset (cadr span))
                     (caddr span)))
             (cdr style))
        (list (list offset (+ offset width) style)))))

(define (stats-lines snapshot builds downloads)
  (list
   (cons (list 'normal (list 0 6 'section))
         (format #f " Stage~28@a" (field snapshot 'stage 'idle)))
   (cons (list 'normal (list 0 7 'section))
         (format #f " Result~27@a"
                 (or (and snapshot (effective-status snapshot)) "-")))
   (cons 'normal "")
   (cons 'section " Builds")
   (stat-line "known" (field builds 'total 0) #f)
   (stat-line "running" (field builds 'building 0) #f)
   (stat-line "pending" (field builds 'pending 0) #f)
   (stat-line "succeeded" (field builds 'succeeded 0) 'succeeded)
   (stat-line "failed" (field builds 'failed 0) 'failed)
   (stat-line "reused" (field builds 'available 0) #f)
   (stat-line "stopped" (+ (field builds 'blocked 0)
                           (field builds 'cancelled 0)) #f)
   (cons 'normal "")
   (cons 'section " Substitutes")
   (stat-line "known" (field downloads 'total 0) #f)
   (stat-line "active" (field downloads 'substituting 0) #f)
   (stat-line "completed" (field downloads 'substituted 0) 'succeeded)
   (stat-line "failed" (field downloads 'failed 0) 'failed)
   (cons 'normal "")))

(define (row-text row tree? session-end)
  (let* ((node (field row 'node))
         (phase (or (field node 'phase) "-"))
         (percent (field node 'completion))
         (tree-prefix (if tree?
                          (string-append
                           (make-string (* 2 (min 16 (field row 'depth 0))) #\space)
                           (if (> (field row 'depth 0) 0) "`- " ""))
                          "")))
    (format #f " ~a ~a ~a ~a ~a~a~a~a"
            (fit (field node 'state) 13)
            (fit (field node 'system "-") 16)
            (fit (duration (field node 'started)
                           (or (field node 'ended) session-end)) 7)
            (fit (if percent
                     (format #f "~a ~a%" phase (inexact->exact (round percent)))
                     phase)
                 14)
            tree-prefix (field node 'name)
            (if (field row 'folded?) " [+]" "")
            (if (field row 'shared?) " [shared]" ""))))

(define (coalesce-scroll keys)
  ;; Terminals translate wheel notches into bursts of arrow keys when mouse
  ;; reporting is off. Treat one burst as one scroll step.
  (let loop ((keys keys) (last #f) (result '()))
    (cond ((null? keys) (reverse result))
          ((and (memq (car keys) '(up down)) (eq? (car keys) last))
           (loop (cdr keys) last result))
          (else
           (loop (cdr keys)
                 (and (memq (car keys) '(up down)) (car keys))
                 (cons (car keys) result))))))

(define (selected-node rows selected)
  (and (integer? selected) (<= 0 selected) (< selected (length rows))
       (field (list-ref rows selected) 'node)))

(define (selection-index rows selection)
  ;; Paths identify DAG occurrences, not just derivations.  Fall back to the
  ;; same derivation, then its nearest visible ancestor after a fold/filter.
  (cond
   ((null? rows) #f)
   ((integer? selection) (max 0 (min selection (- (length rows) 1))))
   ((pair? selection)
    (or (list-index (lambda (row) (equal? selection (field row 'path))) rows)
        (list-index (lambda (row) (equal? (last selection) (field (field row 'node) 'id))) rows)
        (let loop ((path (drop-right selection 1)))
          (and (pair? path)
               (or (list-index (lambda (row) (equal? path (field row 'path))) rows)
                   (loop (drop-right path 1)))))))
   (else #f)))

(define (selected-log-lines snapshot node)
  (if node
      (let* ((preview (tail-lines (read-tail (field node 'log-tail))))
             (recorded (field node 'log)))
        (if (pair? preview) preview
            (let ((legacy (read-build-tail (and recorded
                                               (not (string-null? recorded)) recorded))))
              (if (pair? legacy) legacy
                  (read-build-tail
                   (and (string-suffix? ".drv" (field node 'id ""))
                        (derivation-log-file (field node 'id))))))))
      (tail-lines (read-tail (field snapshot 'command-log)))))

(define %column-headers
  '((state "STATE" 13) (system "BUILD SYSTEM" 16)
    (time "TIME" 7) (phase "PHASE" 14) (derivation "DERIVATION" 0)))

(define* (column-header-line sort-key #:optional (filter ""))
  (define (padded text width)
    (string-append text
                   (make-string (max 0 (- width (string-length text))) #\space)))
  (let loop ((entries %column-headers) (offset 1) (parts '()) (span #f))
    (if (null? entries)
        (cons (if span (list 'columns (list (car span) (cdr span) 'column-sorted))
                  'columns)
              (string-append " " (string-join (reverse parts) " ")
                             (if (string-null? filter)
                                 ""
                                 (format #f " (filter: ~a)" filter))))
        (let* ((entry (car entries))
               (label (cadr entry))
               (width (caddr entry))
               (start offset)
               (end (+ offset (string-length label))))
          (loop (cdr entries)
                (+ offset (string-length (padded label width)) 1)
                (cons (padded label width) parts)
                (if (eq? (car entry) sort-key) (cons start end) span))))))

(define* (dashboard-layout height details? logs chosen
                           #:optional (command-count 1))
  ;; Header rows, an optional selected footer, then the table and log tail.
  (let* ((header-count (+ 6 command-count))
         (detail-count (if chosen (if details? 5 2) 0))
         (available (max 0 (- height header-count detail-count)))
         (log-body (if (pair? logs) (min 10 (length logs)) 1))
         (log-body (max 0 (min log-body (- available 3))))
         (log-area (+ 1 log-body))
         (main-height (max 0 (- available log-area)))
         (capacity (max 0 (- main-height 1))))
    (list detail-count log-body capacity header-count)))

(define* (render-full-dashboard snapshot sessions rows #:key (width 100) (height 30)
                           (selected #f) (offset 0) (filter "") (tree? #t)
                           (editing? #f) (details? #t) (logs '()) (sort-key #f)
                           (system #f))
  "Return (STYLE . TEXT) lines.  Rendering is separate from terminal effects."
  (let* ((nodes (field snapshot 'nodes '()))
         (session-end (effective-end snapshot))
         (builds (work-counts nodes)) (downloads (work-counts nodes 'substitution))
         (active (count (lambda (session) (eq? (effective-status session) 'running))
                        sessions))
         (chosen (selected-node rows selected))
         (column-header (column-header-line sort-key filter))
         (command-lines (wrapped-command snapshot width))
         (layout (dashboard-layout height details? logs chosen
                                  (length command-lines)))
         (detail-count (car layout)) (log-count (cadr layout))
         (capacity (caddr layout)) (header-count (list-ref layout 3))
         (visible (take (drop rows (min offset (length rows)))
                        (min capacity (max 0 (- (length rows) offset)))))
         (stats-width (if (>= width 90) %stats-width 0))
         (stats (stats-lines snapshot builds downloads))
         (loads (field system 'load))
         (cores (or (field system 'cores) 0))
         (load-percent (and loads (> cores 0)
                            (* 100.0 (/ (third loads) cores))))
         (cpu-right (if system
                        (format #f "~a - ~a ~a ~a   IP ~a"
                                (field system 'hostname "?")
                                (field system 'sysname "Linux")
                                (field system 'release "?")
                                (field system 'machine "?")
                                (field system 'ip "no IP"))
                        "System unavailable"))
         (mem-right (format #f "~a active / ~a sessions"
                             active (length sessions)))
         (load-right
          (format #f "elapsed ~a   ~a"
                  (duration (and snapshot (field snapshot 'started))
                            session-end)
                  (strftime "%H:%M:%S" (localtime (current-time)))))
         (header
          (append
           (list
            (cons 'title
                  (format #f " GUIX PROGRESS   ~a"
                          (if snapshot (field snapshot 'id) "no session"))))
           (map (lambda (line) (cons 'normal line)) command-lines)
           (list
            (cons 'normal "")
            (bar-line "CPU" (field system 'cpu) cpu-right width 50 70 90)
            (bar-line "MEM" (field system 'memory) mem-right width 50 70 90)
            (bar-line "LOAD" load-percent load-right width 70 100 500)
            (cons 'normal ""))))
         (ch-style (car column-header))
         (ch-spans (if (pair? ch-style) (cdr ch-style) '()))
         (table-header
          (if (> stats-width 0)
              (let* ((left-entry (car stats))
                     (left (fit (cdr left-entry) stats-width))
                     (offset (+ stats-width 1))
                     (text (string-append left " " (cdr column-header)))
                     (spans (append
                             (stat-spans left-entry 0 stats-width)
                             (map (lambda (span)
                                    (list (+ offset (car span))
                                          (+ offset (cadr span))
                                          (caddr span)))
                                  ch-spans))))
                (cons (cons 'normal spans) text))
              column-header)))
    (define (stats-entry index)
      (if (< index (length stats)) (list-ref stats index)
          (cons 'normal "")))
    (define (table-line row index)
      (let* ((node (field row 'node))
             (row-style (if (and selected (= (+ offset index) selected))
                            'selected
                            (field node 'state)))
             (text (row-text row tree? session-end)))
        (if (> stats-width 0)
            (let* ((entry (stats-entry (+ index 1)))
                   (left (fit (cdr entry) stats-width))
                   (offset (+ stats-width 1))
                   (full (string-append left " " text))
                   (spans (append (stat-spans entry 0 stats-width)
                                  (list (list offset (string-length full) row-style)))))
              (cons (cons 'normal spans) full))
            (cons row-style text))))
    (define (empty-table-line index)
      (if (> stats-width 0)
          (let* ((entry (stats-entry (+ index 1)))
                 (left (fit (cdr entry) stats-width))
                 (rest (make-string (max 1 (- width stats-width 1)) #\space)))
            (cons (cons 'normal (stat-spans entry 0 stats-width))
                  (string-append left " " rest)))
          (cons 'normal "")))
    (define (message-line)
      (let ((message " No matching derivations (cached prerequisites are pruned)."))
        (if (> stats-width 0)
            (let* ((entry (stats-entry 1))
                   (left (fit (cdr entry) stats-width))
                   (offset (+ stats-width 1))
                   (full (string-append left " " message)))
              (cons (cons 'normal
                          (append (stat-spans entry 0 stats-width)
                                  (list (list offset (string-length full) 'normal))))
                    full))
            (cons 'normal message))))
    (let ((lines (append header (list table-header))))
      (let loop ((index 0))
        (when (< index capacity)
          (set! lines
                (append lines
                        (list
                         (cond ((and (null? visible) (= index 0))
                                (message-line))
                               ((< index (length visible))
                                (table-line (list-ref visible index) index))
                               (else
                                (empty-table-line index))))))
          (loop (+ index 1))))
      (set! lines (take lines (+ header-count (+ 1 capacity))))
      (when (> detail-count 0)
        (set! lines
              (append lines
                      (list
                       (cons (if (field chosen 'error) 'failed 'section)
                             (format #f " SELECTED DERIVATION   ~a"
                                     (field chosen 'name))))))
        (when (= detail-count 5)
          (set! lines
                (append lines
                        (list
                         (cons 'normal (string-append " " (field chosen 'id)))
                         (cons 'normal (format #f " State: ~a" (field chosen 'state)))
                         (cons 'normal
                               (if (field chosen 'error)
                                   (format #f " Error: ~a" (field chosen 'error))
                                   (format #f " Outputs: ~a"
                                           (string-join (field chosen 'outputs '()) " "))))))))
        (set! lines (append lines (list (cons 'normal "")))))
      (set! lines
            (append lines
                    (list
                     (cons 'section
                           (if chosen
                               (let ((log-file (field chosen 'log)))
                                 (if (and log-file (not (string-null? log-file)))
                                     (format #f " BUILD LOG ~a" log-file)
                                     " BUILD LOG"))
                               (format #f " COMMAND LOG (latest ~a lines)" log-count))))
                    (if (> log-count 0)
                        (if (null? logs)
                            (list (cons 'normal
                                        (if chosen
                                            " No build output available yet."
                                            " No command output available yet.")))
                            (map (lambda (line) (cons 'log (string-append " " line)))
                                 (take-right logs (min log-count (length logs)))))
                        '())))
      lines)))

(define* (render-dashboard snapshot sessions rows #:key (width 100) (height 30)
                           (selected #f) (offset 0) (filter "") (tree? #t)
                           (editing? #f) (details? #t) (logs '()) (sort-key #f)
                           (system #f))
  (if (or (< width 60) (< height 14))
      (take (list (cons 'title " GUIX PROGRESS")
                  (cons 'normal " Resize the terminal to at least 60 columns by 14 rows."))
            (min 2 (max 1 height)))
      (render-full-dashboard snapshot sessions rows #:width width #:height height
                             #:selected selected #:offset offset #:filter filter
                             #:tree? tree? #:editing? editing? #:details? details?
                             #:logs logs #:sort-key sort-key #:system system)))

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
                  (render-dashboard snapshot sessions rows #:height (+ 24 (length rows))
                                    #:selected #f #:details? #f
                                    #:logs (selected-log-lines snapshot #f)
                                    #:system (system-stats))))
      (call-with-curses
        (lambda (screen colors? stop?)
         (let ((sessions '()) (read-at #f)
               (row-snapshot #f) (row-options #f) (cached-rows '())
               (cpu-sample (read-cpu-times)) (system (system-stats)))
          (define (rows-for snapshot tree? cached? filter collapsed sort-key)
            (let ((options (list tree? cached? filter collapsed sort-key)))
              (unless (and (eq? snapshot row-snapshot) (equal? options row-options))
                (set! cached-rows
                      (derivation-rows snapshot #:tree? tree? #:cached? cached?
                                       #:filter filter #:collapsed collapsed #:sort-key sort-key))
                (set! row-snapshot snapshot)
                (set! row-options options))
              cached-rows))
          (let loop ((id session-id) (selected #f) (offset 0) (filter "")
                     (editing? #f) (tree? #t) (cached? #f) (sort-key #f)
                     (collapsed '()) (details? #t))
            ;; Navigation uses the last snapshot; disk polling follows the
            ;; refresh clock rather than the number of wheel/key events.
            (when (or (not read-at) (>= (- (now) read-at) refresh))
              (let ((current (read-cpu-times)))
                (set! system (system-stats (cpu-percent cpu-sample current)))
                (set! cpu-sample current))
              (set! sessions (read-sessions root))
              (set! read-at (now)))
            (let* ((snapshot (pick sessions id))
                   (id (and snapshot (field snapshot 'id)))
                   (rows (rows-for snapshot tree? cached? filter collapsed sort-key))
                   (selected (selection-index rows selected))
                   (chosen (selected-node rows selected))
                  (logs (selected-log-lines snapshot chosen))
                   (size (curses-size screen))
                   (height (max 1 (car size))) (width (max 1 (cadr size)))
                   (command-count (length (wrapped-command snapshot width)))
                  ;; Navigation still moves one row when the log fills the screen.
                  (capacity (max 1 (caddr (dashboard-layout height details? logs chosen
                                                             command-count))))
                   (offset (max 0 (min offset (max 0 (- (length rows) capacity))
                                       (or selected offset))))
                   (offset (if (and selected (>= selected (+ offset capacity))) (+ 1 (- selected capacity)) offset)))
              (define (rebuild!)
                (let ((path (and selected (field (list-ref rows selected) 'path))))
                  (set! rows (rows-for snapshot tree? cached? filter collapsed sort-key))
                  (set! selected (selection-index rows path))))
              (define (dashboard-lines line-count)
                (map (lambda (line) (cons (car line) (clean-text (cdr line))))
                     (render-dashboard snapshot sessions rows #:width width
                                       #:height line-count #:selected selected
                                       #:offset offset #:filter filter #:tree? tree?
                                       #:editing? editing? #:details? details?
                                       #:logs logs #:sort-key sort-key #:system system)))
              (curses-draw screen (dashboard-lines height) colors?)
              (let ((keys (curses-read-keys screen refresh)) (quit? #f))
                (for-each
                 (lambda (key)
                   (unless quit?
                     (let* ((node (selected-node rows selected))
                            (node-id (and node (field node 'id))))
                       (cond
                        ((and (not editing?) (member key '("q" "Q" quit)))
                         (set! quit? #t))
                        (editing?
                         (cond
                          ((memq key '(enter escape)) (set! editing? #f))
                          ((eq? key 'backspace)
                           (unless (string-null? filter) (set! filter (string-drop-right filter 1))))
                          ((and (string? key) (= (string-length key) 1) (char>=? (string-ref key 0) #\space))
                           (set! filter (string-append filter key))))
                         (rebuild!) (set! offset 0))
                        (else
                         (cond
                          ((member key '("j" down)) (set! selected (if selected (+ selected 1) 0)))
                          ((member key '("k" up)) (set! selected (max 0 (- (or selected 1) 1))))
                          ((eq? key 'page-down) (set! selected (+ (or selected 0) capacity)))
                          ((eq? key 'page-up) (set! selected (max 0 (- (or selected 0) capacity))))
                          ((eq? key 'escape) (set! selected #f))
                          ((eq? key 'next-session)
                           (let ((index (or (list-index (lambda (session) (equal? id (field session 'id))) sessions) 0)))
                             (when (pair? sessions)
                               (set! snapshot (list-ref sessions (modulo (+ index 1) (length sessions))))
                               (set! id (field snapshot 'id)))
                             (set! selected #f) (set! offset 0) (rebuild!)))
                          ((equal? key "/") (set! editing? #t))
                          ((equal? key "T") (set! tree? (not tree?)) (rebuild!))
                          ((equal? key "a") (set! cached? (not cached?)) (rebuild!))
                          ((equal? key "s")
                           (set! sort-key (and (not (eq? sort-key 'state)) 'state))
                           (rebuild!))
                          ((equal? key "b")
                           (set! sort-key (and (not (eq? sort-key 'system)) 'system))
                           (rebuild!))
                          ((equal? key "t")
                           (set! sort-key (and (not (eq? sort-key 'time)) 'time))
                           (rebuild!))
                          ((equal? key "p")
                           (set! sort-key (and (not (eq? sort-key 'phase)) 'phase))
                           (rebuild!))
                          ((equal? key "d")
                           (set! sort-key (and (not (eq? sort-key 'derivation)) 'derivation))
                           (rebuild!))
                          ((eq? key 'enter) (set! details? (not details?)))
                          ((and node-id (eq? key 'left))
                           (set! collapsed (cons node-id collapsed)) (rebuild!))
                          ((and node-id (eq? key 'right))
                           (set! collapsed (delete node-id collapsed)) (rebuild!)))
                         (set! selected (selection-index rows selected)))))))
                 (coalesce-scroll keys))
                (if (or quit? (stop?)) #t
                    (loop id (and selected (field (list-ref rows selected) 'path))
                          offset filter editing? tree? cached? sort-key collapsed details?))))))))))
