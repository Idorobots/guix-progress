;;; SPDX-License-Identifier: MIT
;;; An ANSI terminal UI, intentionally requiring no ncurses package at startup.

(define-module (guix-progress tui)
  #:use-module (guix build syscalls)
  #:use-module (guix-progress session)
  #:use-module (guix-progress logs)
  #:use-module ((guix store) #:select (derivation-log-file))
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
          (set! rows (cons `((node . ,node) (path . ,(reverse (cons id path)))
                            (depth . ,depth) (shared? . ,shared?)) rows))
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
             (set! rows (cons `((node . ,node) (path . (,(field node 'id)))
                               (depth . 0)) rows))))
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

(define (dashboard-layout height details? logs chosen)
  ;; Reserve the available log tail first.  Shrink the tree and its summary,
  ;; then optional identity details, rather than taking rows from the log.
  (let* ((log-count (min 10 (max 1 (length logs))))
         (separator (if chosen 1 0))
         (details (if (and chosen details?)
                      (min 2 (max 1 (- height log-count separator 3))) 0))
         ;; The pane heading and footer each use one row.  Prefer one tree row
         ;; over summary/identity rows; at minimum height the log can fill it.
         (main-height (max 0 (- height log-count details separator 2)))
         (header-count (min 8 (max 0 (- main-height 1))))
         (capacity (- main-height header-count)))
    (list details log-count capacity header-count)))

(define* (render-full-dashboard snapshot sessions rows #:key (width 100) (height 30)
                           (selected #f) (offset 0) (filter "") (tree? #t)
                           (editing? #f) (details? #t) (logs '()))
  "Return (STYLE . TEXT) lines.  Rendering is separate from terminal effects."
  (let* ((nodes (field snapshot 'nodes '()))
         (session-end (effective-end snapshot))
         (builds (work-counts nodes)) (downloads (work-counts nodes 'substitution))
         (active (count (lambda (session) (eq? (effective-status session) 'running)) sessions))
         (chosen (selected-node rows selected))
         (layout (dashboard-layout height details? logs chosen))
         (detail-count (car layout)) (log-count (cadr layout)) (capacity (caddr layout))
         (header-count (list-ref layout 3))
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
                             (duration (field snapshot 'started) session-end))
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
    (set! lines (take lines header-count))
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
                         (cons (if (and selected (= (+ offset index) selected)) 'selected
                                  (field node 'state))
                              (format #f " ~a ~a ~a ~a ~a~a~a"
                                      (fit (field node 'state) 13)
                                      (fit (field node 'system "-") 16)
                                      (fit (duration (field node 'started)
                                                     (or (field node 'ended) session-end)) 7)
                                      (fit (if percent (format #f "~a ~a%" phase (inexact->exact (round percent))) phase) 14)
                                      tree-prefix (field node 'name)
                                      (if (field row 'shared?) " [shared]" ""))))))))
     visible (iota (length visible)))
    (when (and (null? visible) (> capacity 0))
      (set! lines (append lines (list (cons 'normal " No matching derivations (cached prerequisites are pruned).")))))
    ;; Anchor the detail/log pane at the bottom, separating outputs from logs.
    (set! lines (take (append lines (make-list height (cons 'normal "")))
                      (+ header-count capacity)))
    (set! lines
          (append lines
                  (list
                   (cons (if (and chosen (field chosen 'error)) 'failed 'columns)
                         (if chosen
                             (format #f " SELECTED DERIVATION   State: ~a   Phase: ~a~a"
                                     (field chosen 'state) (or (field chosen 'phase) "-")
                                     (if (field chosen 'error)
                                         (string-append "  " (field chosen 'error)) ""))
                             (format #f " COMMAND LOG (latest ~a lines)" log-count))))))
    (when (> detail-count 0)
      (set! lines
            (append lines
                    (if (= detail-count 2)
                        (list (cons 'normal (string-append " " (field chosen 'id))))
                        '())
                    (list (cons 'normal (format #f " Outputs: ~a" (string-join (field chosen 'outputs '()) " ")))))))
    (set! lines
          (append lines
                  (if chosen (list (cons 'normal "")) '())
                  (if (null? logs)
                      (list (cons 'normal (if chosen " No build output available yet." " No command output available yet.")))
                      (map (lambda (line) (cons 'log (string-append " " line)))
                           (take-right logs (min log-count (length logs)))))))
    (append lines
            (list (cons 'footer " q Quit  Tab Session  / Filter  Esc Command log  t Tree  s Sort  a Cached  Enter Info  Arrows Move/Fold")))))

(define* (render-dashboard snapshot sessions rows #:key (width 100) (height 30)
                           (selected #f) (offset 0) (filter "") (tree? #t)
                           (editing? #f) (details? #t) (logs '()))
  (if (or (< width 60) (< height 14))
      (take (list (cons 'title " GUIX PROGRESS")
                  (cons 'normal " Resize the terminal to at least 60 columns by 14 rows.")
                  (cons 'footer " q Quit"))
            (min 3 (max 1 height)))
      (render-full-dashboard snapshot sessions rows #:width width #:height height
                             #:selected selected #:offset offset #:filter filter
                             #:tree? tree? #:editing? editing? #:details? details? #:logs logs)))

(define (style-code style)
  (case style
    ((title) "1;37;44") ((session columns) "30;46") ((selected) "30;42")
    ((footer) "30;46") ((builds building) "1;32") ((downloads substituting) "1;36")
    ((failed blocked cancelled lost) "1;31") ((succeeded substituted) "32")
    ((cached available) "2;37") (else "0")))

(define (draw lines port width)
  ;; Address rows explicitly. Newlines at the bottom of a resized screen can
  ;; scroll the entire dashboard and leave the header mixed with the old pane.
  (for-each (lambda (line index)
              (format port "\x1b[~a;1H\x1b[~am~a\x1b[0m\x1b[K"
                      (+ index 1) (style-code (car line))
                      (fit (cdr line) (max 1 (- width 1)))))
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
            (if (and (wait-input port 0.015)
                     (memv (peek-char port) '(#\[ #\O)))
                (let ((prefix (string #\esc (read-char port))))
                  (let loop ((key prefix) (left 64))
                    (if (and (> left 0) (wait-input port 0.015))
                        (let* ((char (read-char port))
                               (next (if (eof-object? char) key
                                         (string-append key (string char)))))
                          (cond
                           ((eof-object? char) next)
                           ;; X10 mouse reports have three bytes after CSI M.
                           ((string=? next "\x1b[M")
                            (let mouse ((key next) (left 3))
                              (if (and (> left 0) (wait-input port 0.015))
                                  (let ((char (read-char port)))
                                    (if (eof-object? char) key
                                        (mouse (string-append key (string char)) (- left 1))))
                                  key)))
                           ((char<=? #\@ char #\~) next)
                           (else (loop next (- left 1)))))
                        key)))
                "\x1b"))
           (else (string char))))))

(define (read-keys port refresh)
  ;; Drain bursts before touching disk or painting. Bound the batch so a busy
  ;; input source cannot starve the display or signal handling.
  (let ((first (read-key port refresh)))
    (if (not first) '()
        (let loop ((keys (list first)) (left 127))
          (if (and (> left 0) (wait-input port 0) (not (eof-object? (peek-char port))))
              (let ((key (read-key port 0)))
                (if key (loop (cons key keys) (- left 1)) (reverse keys)))
              (reverse keys))))))

(define (navigation-key key)
  (cond
   ((member key '("j" "\x1b[B" "\x1bOB")) 'down)
   ((member key '("k" "\x1b[A" "\x1bOA")) 'up)
   ((and (string-prefix? "\x1b[<" key) (string-suffix? "M" key))
    (let ((button (string->number (car (string-split
                                      (substring key 3 (- (string-length key) 1)) #\;)))))
      (and button (case (logand button #x43) ((64) 'up) ((65) 'down) (else #f)))))
   ((and (string-prefix? "\x1b[M" key) (= (string-length key) 6))
    (case (- (char->integer (string-ref key 3)) 32)
      ((64) 'up) ((65) 'down) (else #f)))
   (else #f)))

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
      (display "\x1b[?1000l\x1b[?1006l\x1b[0m\x1b[?25h\x1b[?1049l" output)
      (force-output output)
      (tcsetattr fd (tcsetattr-action TCSANOW) original))
    (define (enter-screen)
      (tcsetattr fd (tcsetattr-action TCSANOW) raw)
      (display "\x1b[?1049h\x1b[?25l\x1b[?1000h\x1b[?1006h\x1b[2J" output)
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
                  (render-dashboard snapshot sessions rows #:height (+ 24 (length rows))
                                    #:selected #f #:details? #f
                                    #:logs (selected-log-lines snapshot #f))))
      (call-with-terminal
        (current-input-port) (current-output-port)
        (lambda (stop?)
         (let ((sessions '()) (read-at #f)
               (row-snapshot #f) (row-options #f) (cached-rows '()))
          (define (rows-for snapshot tree? cached? filter collapsed sort-name?)
            (let ((options (list tree? cached? filter collapsed sort-name?)))
              (unless (and (eq? snapshot row-snapshot) (equal? options row-options))
                (set! cached-rows
                      (derivation-rows snapshot #:tree? tree? #:cached? cached?
                                       #:filter filter #:collapsed collapsed #:sort-name? sort-name?))
                (set! row-snapshot snapshot)
                (set! row-options options))
              cached-rows))
          (let loop ((id session-id) (selected #f) (offset 0) (filter "")
                     (editing? #f) (tree? #t) (cached? #f) (sort-name? #f)
                     (collapsed '()) (details? #t))
            ;; Navigation uses the last snapshot; disk polling follows the
            ;; refresh clock rather than the number of wheel/key events.
            (when (or (not read-at) (>= (- (now) read-at) refresh))
              (set! sessions (read-sessions root))
              (set! read-at (now)))
            (let* ((snapshot (pick sessions id))
                   (id (and snapshot (field snapshot 'id)))
                   (rows (rows-for snapshot tree? cached? filter collapsed sort-name?))
                   (selected (selection-index rows selected))
                   (chosen (selected-node rows selected))
                  (logs (selected-log-lines snapshot chosen))
                  (height (max 1 (terminal-rows))) (width (terminal-columns))
                  ;; Navigation still moves one row when the log fills the screen.
                  (capacity (max 1 (caddr (dashboard-layout height details? logs chosen))))
                   (offset (max 0 (min offset (max 0 (- (length rows) capacity))
                                       (or selected offset))))
                   (offset (if (and selected (>= selected (+ offset capacity))) (+ 1 (- selected capacity)) offset)))
              (define (rebuild!)
                (let ((path (and selected (field (list-ref rows selected) 'path))))
                  (set! rows (rows-for snapshot tree? cached? filter collapsed sort-name?))
                  (set! selected (selection-index rows path))))
              (draw (render-dashboard snapshot sessions rows #:width width #:height height
                                     #:selected selected #:offset offset #:filter filter
                                     #:tree? tree? #:editing? editing? #:details? details? #:logs logs)
                   (current-output-port) width)
              (let ((keys (read-keys (current-input-port) refresh)) (quit? #f))
                (for-each
                 (lambda (key)
                   (unless quit?
                     (let* ((node (selected-node rows selected))
                            (node-id (and node (field node 'id)))
                            (navigation (navigation-key key)))
                       (cond
                        ((and (not editing?) (member key '("q" "Q" "\x1b[21~")))
                         (set! quit? #t))
                        (editing?
                         (cond
                          ((member key '("\r" "\n" "\x1b")) (set! editing? #f))
                          ((member key '("\x7f" "\b"))
                           (unless (string-null? filter) (set! filter (string-drop-right filter 1))))
                          ((and (= (string-length key) 1) (char>=? (string-ref key 0) #\space))
                           (set! filter (string-append filter key))))
                         (rebuild!) (set! offset 0))
                        (else
                         (cond
                          ((eq? navigation 'down) (set! selected (if selected (+ selected 1) 0)))
                          ((eq? navigation 'up) (set! selected (max 0 (- (or selected 1) 1))))
                          ((equal? key "\x1b[6~") (set! selected (+ (or selected 0) capacity)))
                          ((equal? key "\x1b[5~") (set! selected (max 0 (- (or selected 0) capacity))))
                          ((equal? key "\x1b") (set! selected #f))
                          ((equal? key "\t")
                           (let ((index (or (list-index (lambda (session) (equal? id (field session 'id))) sessions) 0)))
                             (when (pair? sessions)
                               (set! snapshot (list-ref sessions (modulo (+ index 1) (length sessions))))
                               (set! id (field snapshot 'id)))
                             (set! selected #f) (set! offset 0) (rebuild!)))
                          ((equal? key "/") (set! editing? #t))
                          ((equal? key "t") (set! tree? (not tree?)) (rebuild!))
                          ((equal? key "a") (set! cached? (not cached?)) (rebuild!))
                          ((equal? key "s") (set! sort-name? (not sort-name?)) (rebuild!))
                          ((member key '("\r" "\n")) (set! details? (not details?)))
                          ((and node-id (member key '("\x1b[D" "\x1bOD")))
                           (set! collapsed (cons node-id collapsed)) (rebuild!))
                          ((and node-id (member key '("\x1b[C" "\x1bOC")))
                           (set! collapsed (delete node-id collapsed)) (rebuild!)))
                         (set! selected (selection-index rows selected)))))))
                 keys)
                (if (or quit? (stop?)) #t
                    (loop id (and selected (field (list-ref rows selected) 'path))
                          offset filter editing? tree? cached? sort-name? collapsed details?))))))))))
