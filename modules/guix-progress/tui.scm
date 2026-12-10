;;; SPDX-License-Identifier: MIT
;;; Dashboard model and navigation, with a lazily loaded Guile-Ncurses backend.

(define-module (guix-progress tui)
  #:autoload (guix-progress curses)
  (call-with-curses curses-size curses-draw curses-read-keys char-cells)
  #:use-module (guix-progress session)
  #:use-module (guix-progress logs)
  #:use-module ((guix store) #:select (derivation-log-file))
  #:use-module (guix build syscalls)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:export (derivation-rows render-dashboard render-session-browser run-viewer
            clean-text selected-log-lines session-summary-lines))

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

(define (text-cells text)
  (let loop ((chars (string->list text)) (width 0))
    (if (null? chars)
        width
        (loop (cdr chars) (+ width (char-cells (car chars)))))))

(define (split-at-cells text width)
  ;; Return the longest prefix that fits WIDTH terminal cells and the rest.
  ;; Always take at least one character so wrapping always makes progress.
  (let loop ((chars (string->list text)) (taken '()) (used 0))
    (cond
     ((null? chars) (values (list->string (reverse taken)) ""))
     (else
      (let* ((char (car chars)) (cells (char-cells char)))
        (if (and (pair? taken) (> (+ used cells) width))
            (values (list->string (reverse taken))
                    (list->string chars))
            (loop (cdr chars) (cons char taken) (+ used cells))))))))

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
           ((<= (text-cells candidate) width)
            (loop (cdr words) candidate lines))
           ((string-null? line)
            (call-with-values (lambda () (split-at-cells word width))
              (lambda (head tail)
                (loop (if (string-null? tail) (cdr words) (cons tail (cdr words)))
                      "" (cons head lines)))))
           (else
            (loop words "" (cons line lines))))))))))

(define (wrap-fixed text width)
  ;; Hard-wrap a log line by terminal cell width, preserving spaces and the
  ;; original text order. Combining marks have zero width.
  (if (string-null? text)
      (list "")
      (let ((width (max 1 width)))
        (let loop ((chars (string->list text)) (line '()) (used 0) (lines '()))
          (cond
           ((null? chars)
            (reverse (if (null? line) lines
                         (cons (list->string (reverse line)) lines))))
           (else
            (let* ((char (car chars)) (cells (char-cells char)))
              (if (and (pair? line) (> (+ used cells) width))
                  (loop chars '() 0
                        (cons (list->string (reverse line)) lines))
                  (loop (cdr chars) (cons char line) (+ used cells) lines)))))))))

(define (wrap-log-lines lines width)
  (append-map (lambda (line) (wrap-fixed line width)) lines))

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

(define (session-date snapshot)
  (let ((started (field snapshot 'started)))
    (if (and (number? started) (> started 0))
        (or (false-if-exception
             (strftime "%Y-%m-%d %H:%M:%S"
                       (localtime (inexact->exact (floor started)))))
            "?")
        "?")))

(define (session-status-text snapshot)
  (let ((status (effective-status snapshot)))
    (if (symbol? status) (symbol->string status) "?")))

(define (session-command-text snapshot)
  (let ((command (field snapshot 'command '())))
    (if (pair? command)
        (clean-text (string-join command " "))
        "-")))

(define (session-summary-lines sessions)
  (cons
   (format #f "~a  ~a  ~a  ~a"
           (fit "STARTED" 19) (fit "STATUS" 11) (fit "SESSION" 32)
           "COMMAND")
   (map (lambda (snapshot)
          (format #f "~a  ~a  ~a  ~a"
                  (fit (session-date snapshot) 19)
                  (fit (session-status-text snapshot) 11)
                  (fit (field snapshot 'id "") 32)
                  (session-command-text snapshot)))
        sessions)))

(define (dashboard-title snapshot sessions)
  (let* ((id (and snapshot (field snapshot 'id)))
         (total (length sessions))
         (index (and snapshot
                     (list-index (lambda (session)
                                   (equal? id (field session 'id)))
                                 sessions))))
    (string-append
     (if (and index (> total 0))
         (format #f " GUIX PROGRESS - ~a/~a - ~a" (+ index 1) total id)
         (format #f " GUIX PROGRESS   ~a" (or id "no session")))
     (if snapshot
         (format #f " - ~a" (duration (field snapshot 'started)
                                     (effective-end snapshot)))
         ""))))

(define (dashboard-heading snapshot sessions width)
  (let* ((clock (strftime "%H:%M:%S" (localtime (current-time))))
         (left-width (max 0 (- width (string-length clock) 1))))
    (string-append (fit (dashboard-title snapshot sessions) left-width)
                   " " clock)))

(define (running-session? snapshot)
  (eq? (effective-status snapshot) 'running))

(define (initial-active-ids sessions chosen-id)
  (delete-duplicates
   (append (map (lambda (session) (field session 'id))
                (filter running-session? sessions))
           (if chosen-id (list chosen-id) '()))
   equal?))

(define (new-active-ids active known sessions viewer-start)
  ;; Active means visible in this viewer: a session that finished while the
  ;; viewer was open remains until it closes.  Only genuinely new directories
  ;; are considered, and a fast session is caught by its start timestamp even
  ;; if it completed before the next poll.
  (let loop ((sessions sessions)
             (known (delete-duplicates known equal?))
             (new '()))
    (if (null? sessions)
        (reverse new)
        (let* ((session (car sessions))
               (id (field session 'id)))
          (if (member id known)
              (loop (cdr sessions) known new)
              (loop (cdr sessions)
                    (cons id known)
                    (if (or (running-session? session)
                            (>= (field session 'started 0) viewer-start))
                        (cons id new)
                        new)))))))

(define (active-session-list sessions active-ids)
  (filter-map (lambda (id)
                (find (lambda (session) (equal? id (field session 'id)))
                      sessions))
              active-ids))

(define (rank node)
  (or (list-index (lambda (state) (eq? state (field node 'state)))
                  '(failed building substituting pending blocked cancelled
                    succeeded substituted available cached))
      99))

(define (display-phase node)
  (if (eq? (field node 'state) 'succeeded)
      "finished"
      (or (field node 'phase) "-")))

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
    (define (phase-order a b)
      (let ((sa (display-phase a)) (sb (display-phase b)))
        (cond ((string<? sa sb) #t)
              ((string<? sb sa) #f)
              (else (name<? a b)))))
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
        ((phase) (phase-order a b))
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

(define (capacity-stats total free)
  (and total free (> total 0)
       (let ((used (- total free)))
         `((total . ,total) (used . ,used) (free . ,free)
           (percent . ,(* 100.0 (/ used total)))))))

(define (memory-stats)
  (false-if-exception
   (call-with-input-file "/proc/meminfo"
     (lambda (port)
       (let loop ((total #f) (available #f))
         (let ((line (read-line port)))
           (cond
            ((or (eof-object? line) (and total available))
             ;; MemAvailable includes reclaimable caches, matching the bar.
             (and total available
                  (capacity-stats (* 1024 total) (* 1024 available))))
            (else
             (let ((parts (string-tokenize line)))
               (loop (if (string=? (car parts) "MemTotal:")
                         (string->number (cadr parts)) total)
                     (if (string=? (car parts) "MemAvailable:")
                         (string->number (cadr parts)) available)))))))))))

(define* (disk-stats #:optional (path "/gnu/store"))
  (false-if-exception
   (let* ((fs (statfs path))
          (size (file-system-block-size fs)))
     ;; Query the store's filesystem, including separate mounts and bind mounts.
     ;; Free blocks include reserved space; used / total is the bar's value.
     (capacity-stats (* size (file-system-block-count fs))
                     (* size (file-system-blocks-free fs))))))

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
      (memory . ,(memory-stats))
      (disk . ,(disk-stats))
      (load . ,(load-averages))
      (cores . ,(cpu-count))
      (hostname . ,(or (and uts (utsname:nodename uts)) (gethostname)))
      (sysname . ,(or (and uts (utsname:sysname uts)) "Linux"))
      (release . ,(or (and uts (utsname:release uts)) "?"))
      (machine . ,(or (and uts (utsname:machine uts)) "?"))
      (ip . ,(local-ip)))))

(define %bar-fill-width 36)

(define (capacity-value bytes)
  (if bytes
      (let loop ((value bytes) (units '("B" "KiB" "MiB" "GiB" "TiB" "PiB" "EiB")))
        (if (and (>= value 1024) (pair? (cdr units)))
            (loop (/ value 1024.0) (cdr units))
            (cons (format #f "~,1f" value) (car units))))
      (cons "n/a" "")))

(define (header-metric-details memory disk loads)
  (let* ((capacities (map (lambda (stats)
                           (map (lambda (key) (capacity-value (field stats key)))
                                '(total used free)))
                         (list memory disk)))
         (load-values (map (lambda (value)
                            (cons (if value (format #f "~,2f" value) "n/a") ""))
                          (or loads '(#f #f #f))))
         (rows (append capacities (list load-values)))
         (number-width (apply max 6 (map (lambda (value) (string-length (car value)))
                                        (concatenate rows)))))
    (map (lambda (labels values)
           (string-join
            (map (lambda (label value)
                   ;; Keep numbers in their own column; load values must align
                   ;; with capacity numbers, not with the capacity units.
                   (string-append (fit label 7) " "
                                  (string-pad (car value) number-width) " "
                                  (fit (cdr value) 3)))
                 labels values)
            "   "))
         '(("total:" "used:" "free:") ("total:" "used:" "free:")
           ("1 min:" "5 min:" "15 min:"))
         rows)))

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
   (stat-line "running" (field downloads 'substituting 0) #f)
   (stat-line "pending" (field downloads 'pending 0) #f)
   (stat-line "succeeded" (field downloads 'substituted 0) 'succeeded)
   (stat-line "failed" (field downloads 'failed 0) 'failed)
   (cons 'normal "")))

(define (row-text row tree? session-end)
  (let* ((node (field row 'node))
         (phase (display-phase node))
         (percent (and (not (eq? (field node 'state) 'succeeded))
                       (field node 'completion)))
         (tree-prefix (if tree?
                          (string-append
                           (make-string (* 2 (min 16 (field row 'depth 0))) #\space)
                           (if (> (field row 'depth 0) 0) "`- " ""))
                          "")))
    (format #f " ~a ~a ~a ~a ~a ~a~a~a~a"
            (fit (field node 'state) 13)
            (fit (field node 'system "-") 16)
            (fit (or (field node 'target) "-") 16)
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
    (target "TARGET SYSTEM" 16) (time "TIME" 7) (phase "PHASE" 14)
    (derivation "DERIVATION" 0)))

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

(define (detail-labeled-lines label text width)
  (map (lambda (line) (string-append " " line))
       (wrap-text (format #f "~a ~a" label text) (max 1 (- width 2)))))

(define* (selected-detail-lines chosen width #:optional (details? #t))
  (if (not chosen)
      '()
      (let* ((heading
              (cons (if (field chosen 'error) 'failed 'section)
                    (format #f " SELECTED DERIVATION ~a" (field chosen 'name))))
             (body
              (if details?
                  (append
                   (list (cons 'normal (string-append " " (field chosen 'id)))
                         (cons 'normal (format #f " State: ~a" (field chosen 'state))))
                   (map (lambda (line) (cons 'normal line))
                        (if (field chosen 'error)
                            (detail-labeled-lines "Error:" (field chosen 'error) width)
                            (detail-labeled-lines
                             "Outputs:"
                             (string-join (field chosen 'outputs '()) " ")
                             width))))
                  '())))
        (append (list heading) body (list (cons 'normal ""))))))

(define* (dashboard-layout height detail-count logs
                           #:optional (command-count 1))
  ;; Header rows, an optional selected footer, then the table and log tail.
  (let* ((header-count (+ 7 command-count))
         (detail-count (min detail-count (max 0 (- height header-count 2))))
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
         (chosen (selected-node rows selected))
         (column-header (column-header-line sort-key filter))
         (command-lines (wrapped-command snapshot width))
         (log-lines (wrap-log-lines logs (max 1 (- width 2))))
         (detail-lines (selected-detail-lines chosen width details?))
         (layout (dashboard-layout height (length detail-lines) log-lines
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
         (memory (field system 'memory))
         (disk (field system 'disk))
         (metric-details (header-metric-details memory disk loads))
         (header
          (append
           (list
            (cons 'title (dashboard-heading snapshot sessions width)))
           (map (lambda (line) (cons 'normal line)) command-lines)
           (list
            (cons 'normal "")
            (bar-line "CPU" (field system 'cpu) cpu-right width 50 70 90)
            (bar-line "MEM" (field memory 'percent) (first metric-details) width 50 70 90)
            (bar-line "DISK" (field disk 'percent) (second metric-details) width 50 70 90)
            (bar-line "LOAD" load-percent (third metric-details) width 70 100 500)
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
        (set! lines (append lines (take detail-lines detail-count))))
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
                         (if (null? log-lines)
                             (list (cons 'normal
                                         (if chosen
                                             " No build output available yet."
                                             " No command output available yet.")))
                             (map (lambda (line) (cons 'log (string-append " " line)))
                                  (take-right log-lines
                                             (min log-count (length log-lines)))))
                         '())))
      lines)))

(define %browser-column-widths '(19 11 32))

(define (browser-prefix date status id)
  (format #f " ~a  ~a  ~a  "
          (fit date (first %browser-column-widths))
          (fit status (second %browser-column-widths))
          (fit id (third %browser-column-widths))))

(define (browser-row session width selected)
  (let* ((prefix (browser-prefix (session-date session)
                                 (session-status-text session)
                                 (field session 'id "")))
         (remaining (max 1 (- width (string-length prefix) 1))))
    (cons (if selected 'selected 'normal)
          (string-append prefix
                         (fit (session-command-text session) remaining)))))

(define* (render-session-browser sessions #:key (width 100) (height 30)
                                 (selected 0) (offset 0))
  "Render the session browser.  Selection is an index into SESSIONS."
  (let* ((title (cons 'title " GUIX PROGRESS - SELECT SESSION"))
         (header (cons 'columns (browser-prefix "STARTED" "STATUS" "SESSION")))
         (footer (cons 'normal " j/k or arrows move   Enter open   q close"))
         (capacity (max 0 (- height 3)))
         (offset (max 0 (min offset (max 0 (- (length sessions) capacity)))))
         (visible (take (drop sessions offset)
                        (min capacity (max 0 (- (length sessions) offset)))))
         (body (if (null? visible)
                   (list (cons 'normal " No recorded sessions."))
                   (map (lambda (session index)
                          (browser-row session width
                                       (and (pair? sessions)
                                            (= (+ offset index) selected))))
                        visible (iota (length visible)))))
         (lines (append (list title header) body (list footer))))
    (take lines (min (max 0 height) (length lines)))))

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

(define* (run-session-browser screen colors? stop?
                              #:key (root (state-directory)) (refresh 0.5)
                              (initial-sessions '()) (auto-open? #f)
                              (viewer-start (now)))
  (let ((sessions initial-sessions) (read-at #f)
        (baseline (map (lambda (session) (field session 'id)) initial-sessions)))
    (let loop ((selected-id #f) (offset 0))
      (when (or (not read-at) (>= (- (now) read-at) refresh))
        (set! sessions (read-sessions root))
        (set! read-at (now)))
      (let ((new-active
             (and auto-open?
                  (find (lambda (session)
                          (let ((id (field session 'id)))
                            (and (not (member id baseline))
                                 (or (running-session? session)
                                     (>= (field session 'started 0) viewer-start)))))
                        sessions))))
        (if new-active
            (field new-active 'id)
            (let* ((selected
                    (if (and selected-id (pair? sessions))
                        (or (list-index (lambda (session)
                                          (equal? selected-id (field session 'id)))
                                        sessions)
                            0)
                        0))
                   (size (curses-size screen))
                   (height (max 1 (car size))) (width (max 1 (cadr size)))
                   (capacity (max 0 (- height 3)))
                   (offset (max 0 (min offset (max 0 (- (length sessions) capacity)))))
                   (offset (if (and (pair? sessions)
                                    (>= selected (+ offset capacity)))
                               (max 0 (+ 1 (- selected capacity)))
                               offset)))
              (curses-draw screen
                           (render-session-browser sessions #:width width
                                                   #:height height
                                                   #:selected selected #:offset offset)
                           colors?)
              (let ((keys (curses-read-keys screen refresh)) (action #f))
                (define (selected-index)
                  (if (and selected-id (pair? sessions))
                      (or (list-index (lambda (session)
                                        (equal? selected-id (field session 'id)))
                                      sessions)
                          0)
                      0))
                (define (move! index)
                  (when (and (pair? sessions) (<= 0 index) (< index (length sessions)))
                    (set! selected-id (field (list-ref sessions index) 'id))))
                (for-each
                 (lambda (key)
                   (unless action
                     (let ((index (selected-index)))
                       (cond
                        ((member key '("q" "Q" quit)) (set! action 'quit))
                        ((eq? key 'enter)
                         (when (pair? sessions)
                           (set! action (field (list-ref sessions index) 'id))))
                        ((member key '("j" down)) (move! (+ index 1)))
                        ((member key '("k" up)) (move! (- index 1)))
                        ((eq? key 'page-down) (move! (+ index capacity)))
                        ((eq? key 'page-up) (move! (- index capacity)))))))
                 (coalesce-scroll keys))
                (if (or action (stop?))
                    (and (string? action) action)
                    (loop selected-id offset)))))))))

(define* (run-dashboard screen colors? stop?
                        #:key (root (state-directory)) id
                        (initial-sessions '()) (refresh 0.5))
  (let* ((viewer-start (now))
         (known (map (lambda (session) (field session 'id)) initial-sessions))
         (active (initial-active-ids initial-sessions id))
         (sessions initial-sessions) (read-at #f)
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
    (let loop ((id id) (selected #f) (offset 0) (filter "")
               (editing? #f) (tree? #t) (cached? #f) (sort-key #f)
               (collapsed '()) (details? #t))
      ;; Navigation uses the last snapshot; disk polling follows the
      ;; refresh clock rather than the number of wheel/key events.
      (when (or (not read-at) (>= (- (now) read-at) refresh))
        (let ((current (read-cpu-times)))
          (set! system (system-stats (cpu-percent cpu-sample current)))
          (set! cpu-sample current))
        (set! sessions (read-sessions root))
        (let ((new (new-active-ids active known sessions viewer-start)))
          (unless (null? new)
            (set! active (append active new)))
          (set! known (map (lambda (session) (field session 'id)) sessions)))
        (set! read-at (now)))
      (let* ((active-list (active-session-list sessions active))
             (snapshot (or (and id (find (lambda (session)
                                           (equal? id (field session 'id)))
                                         sessions))
                           (and (pair? active-list) (car active-list))))
             (id (and snapshot (field snapshot 'id)))
             (rows (rows-for snapshot tree? cached? filter collapsed sort-key))
             (selected (selection-index rows selected))
             (chosen (selected-node rows selected))
             (logs (selected-log-lines snapshot chosen))
             (size (curses-size screen))
             (height (max 1 (car size))) (width (max 1 (cadr size)))
             (log-lines (wrap-log-lines logs (max 1 (- width 2))))
             (detail-count (length (selected-detail-lines chosen width details?)))
             (command-count (length (wrapped-command snapshot width)))
             ;; Navigation still moves one row when the log fills the screen.
             (capacity (max 1 (caddr (dashboard-layout height detail-count log-lines
                                                       command-count))))
             (offset (max 0 (min offset (max 0 (- (length rows) capacity))
                                 (or selected offset))))
             (offset (if (and selected (>= selected (+ offset capacity)))
                         (+ 1 (- selected capacity)) offset)))
        (define (rebuild!)
          (let ((path (and selected (field (list-ref rows selected) 'path))))
            (set! rows (rows-for snapshot tree? cached? filter collapsed sort-key))
            (set! selected (selection-index rows path))))
        (define (dashboard-lines line-count)
          (map (lambda (line) (cons (car line) (clean-text (cdr line))))
               (render-dashboard snapshot active-list rows #:width width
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
                    ((and (string? key) (= (string-length key) 1)
                          (char>=? (string-ref key 0) #\space))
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
                     (when (pair? active-list)
                       (let ((index (or (list-index (lambda (session)
                                                      (equal? id (field session 'id)))
                                                    active-list)
                                        0)))
                         (set! snapshot
                               (list-ref active-list
                                         (modulo (+ index 1) (length active-list))))
                         (set! id (field snapshot 'id))))
                     (set! selected #f) (set! offset 0) (rebuild!))
                    ((equal? key "S")
                     (let ((choice (run-session-browser
                                    screen colors? stop?
                                    #:root root #:refresh refresh
                                    #:initial-sessions sessions)))
                       (when (and choice (not (equal? choice id)))
                         (set! id choice)
                         (unless (member choice active)
                           (set! active (append active (list choice))))
                         (set! selected #f) (set! offset 0))))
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
                    offset filter editing? tree? cached? sort-key collapsed details?)))))))

(define* (run-viewer #:key (root (state-directory)) (once? #f)
                     (session-id #f) (refresh 0.5) (browse? #f))
  (define (pick sessions id)
    (or (and id (find (lambda (session) (string-prefix? id (field session 'id))) sessions))
        (find (lambda (session) (eq? (effective-status session) 'running)) sessions)
        (and (pair? sessions) (car sessions))))
  (if (or once? (not (and (isatty? (current-input-port)) (isatty? (current-output-port)))))
      (let* ((sessions (read-sessions root)) (snapshot (pick sessions session-id))
             (active (if snapshot (list snapshot) '()))
             (rows (derivation-rows snapshot)))
        (for-each (lambda (line) (display (clean-text (cdr line))) (newline))
                  (render-dashboard snapshot active rows #:height (+ 24 (length rows))
                                    #:selected #f #:details? #f
                                    #:logs (selected-log-lines snapshot #f)
                                    #:system (system-stats))))
      (call-with-curses
       (lambda (screen colors? stop?)
         (let* ((viewer-start (now))
                (initial (read-sessions root))
                (running (filter running-session? initial))
                (requested (and session-id
                                (find (lambda (session)
                                        (string-prefix? session-id (field session 'id)))
                                      initial)))
                (chosen (or requested
                            (and (not browse?) (pair? running) (car running))))
                (auto-browser? (and (not session-id) (not browse?) (not chosen)))
                (browse? (and (not chosen) (or browse? (null? running))))
                (id (if chosen
                        (field chosen 'id)
                        (run-session-browser screen colors? stop?
                                             #:root root #:refresh refresh
                                             #:initial-sessions initial
                                             #:auto-open? auto-browser?
                                             #:viewer-start viewer-start))))
           (if id
               (run-dashboard screen colors? stop? #:root root #:id id
                              #:refresh refresh
                              #:initial-sessions (read-sessions root))
               #t))))))
