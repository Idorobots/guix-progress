;;; SPDX-License-Identifier: MIT
;;; Guile-Ncurses owns terminal modes, terminfo, input decoding and redisplay.

(define-module (guix-progress curses)
  #:use-module (srfi srfi-1)
  #:export (call-with-curses curses-size curses-draw curses-read-keys char-cells))

;; Guile's compiler resolves autoloads eagerly. Import both constants and
;; procedures at viewer startup so a normal channel build needs no native
;; ncurses library, and recording/plain snapshots never load that library.
(define-syntax-rule (define-curses-bindings loader name ...)
  (begin
    (define name #f) ...
    (define (loader)
      (let ((interface (resolve-interface '(ncurses curses))))
        (set! name (module-ref interface 'name)) ...))))

(define-curses-bindings load-curses!
   initscr endwin cbreak! noecho! keypad! curs-set
   has-colors? start-color! use-default-colors init-pair! attr-set!
   erase addstr noutrefresh doupdate getmaxyx getch timeout!
   mousemask mouseinterval getmouse def-prog-mode reset-prog-mode clearok!
   A_NORMAL A_BOLD A_DIM A_REVERSE A_UNDERLINE
   COLOR_WHITE COLOR_BLACK COLOR_BLUE COLOR_CYAN COLOR_GREEN COLOR_RED
   COLOR_MAGENTA
   BUTTON4_PRESSED BUTTON5_PRESSED
   KEY_UP KEY_DOWN KEY_LEFT KEY_RIGHT KEY_PPAGE KEY_NPAGE KEY_BACKSPACE
   KEY_ENTER KEY_MOUSE KEY_RESIZE key-f)

(define wcwidth #f)

(define (char-cells char)
  ;; Before ncurses is loaded, or for characters without a defined width, use
  ;; one cell. Combining marks report zero once the terminal backend loads.
  (let ((width (and wcwidth (wcwidth char))))
    (if (and (integer? width) (>= width 0)) width 1)))

(define (fit-cells text width)
  ;; ncurses uses cell widths, not Scheme string lengths. Keep wide characters
  ;; and combining marks intact.
  (let loop ((chars (string->list text)) (left (max 0 width)) (result '()))
    (if (null? chars)
        (string-append (list->string (reverse result)) (make-string left #\space))
        (let* ((char (car chars)) (size (wcwidth char))
               (char (if (< size 0) #\space char)) (size (max 0 (if (< size 0) 1 size))))
          (if (> size left)
              (string-append (list->string (reverse result)) (make-string left #\space))
              (loop (cdr chars) (- left size) (cons char result)))))))

(define (style-attributes style colors?)
  (cons (case style
          ((title) (logior A_BOLD (if colors? A_NORMAL A_REVERSE)))
          ((selected) (if colors? A_NORMAL A_REVERSE))
          ((column-sorted) (logior A_BOLD A_UNDERLINE
                                   (if colors? A_NORMAL A_REVERSE)))
          ((builds building downloads substituting failed blocked cancelled lost) A_BOLD)
          ((section) A_BOLD)
          ((warning critical) (logior A_BOLD (if colors? A_NORMAL A_REVERSE)))
          ((cached available) A_DIM)
          (else A_NORMAL))
        (if colors?
            (case style
              ((title) 1) ((selected) 3)
              ((builds building succeeded substituted ok) 4)
              ((downloads substituting) 5)
              ((failed blocked cancelled lost critical) 6)
              ((careful) 7) ((warning) 8)
              (else 0))
            0)))

(define (curses-size screen)
  (getmaxyx screen))

(define (mouse-off!)
  (mousemask 0)
  (mouseinterval 0)
  (def-prog-mode))

(define (curses-draw screen lines colors?)
  (let* ((size (getmaxyx screen)) (height (car size)) (width (cadr size)))
    (attr-set! screen A_NORMAL 0)
    (erase screen)
    (for-each
     (lambda (line row)
       (let* ((style (car line)) (text (cdr line))
              ;; Only the bottom-right cell must remain untouched.  In
              ;; particular, let the header clock reach the rightmost column.
              (line-width (max 0 (- width (if (= row (- height 1)) 1 0)))))
         (if (pair? style)
             (let* ((base (style-attributes (car style) colors?))
                    (text (fit-cells text line-width)))
               (attr-set! screen (car base) (cdr base))
               (addstr screen text #:y row #:x 0)
               (for-each
                (lambda (span)
                  (let* ((start (max 0 (min (car span) (string-length text))))
                         (end (max start (min (cadr span) (string-length text))))
                         (attributes (style-attributes (caddr span) colors?)))
                    (when (< start end)
                      (attr-set! screen (car attributes) (cdr attributes))
                      (addstr screen (substring text start end) #:y row #:x start))))
                (cdr style)))
             (let ((attributes (style-attributes style colors?)))
               (attr-set! screen (car attributes) (cdr attributes))
               (addstr screen (fit-cells text line-width) #:y row #:x 0)))))
     (take lines (min height (length lines))) (iota (min height (length lines))))
    (attr-set! screen A_NORMAL 0)
    ;; Change the virtual screen first, then let ncurses diff it against the
    ;; physical terminal. No raw cursor positioning or escape sequences.
    (noutrefresh screen)
    (doupdate)))

(define (input-event key)
  (cond
   ((not key) #f)
   ((char? key)
    (case key
      ((#\esc) 'escape) ((#\tab) 'next-session)
      ((#\return #\newline) 'enter) ((#\delete #\backspace) 'backspace)
      (else (string key))))
   ((= key KEY_UP) 'up) ((= key KEY_DOWN) 'down)
   ((= key KEY_LEFT) 'left) ((= key KEY_RIGHT) 'right)
   ((= key KEY_PPAGE) 'page-up) ((= key KEY_NPAGE) 'page-down)
   ((= key KEY_BACKSPACE) 'backspace) ((= key KEY_ENTER) 'enter)
   ((= key (key-f 10)) 'quit)
   ((= key KEY_RESIZE) 'resize)
   ((= key KEY_MOUSE)
    (let ((event (getmouse)))
      (if event
          (let ((buttons (list-ref event 4)))
            (cond ((logtest buttons BUTTON4_PRESSED) 'up)
                  ((logtest buttons BUTTON5_PRESSED) 'down)
                  (else 'ignored)))
          'ignored)))
   (else 'ignored)))

(define (curses-read-keys screen seconds)
  (timeout! screen (inexact->exact (ceiling (* 1000 seconds))))
  (let ((first (input-event (getch screen))))
    (if (not first) '()
        (begin
          (timeout! screen 0)
          ;; Drain bursts without starving data refreshes or signal handling.
          (let loop ((keys (list first)) (left 127))
            (let ((key (and (> left 0) (input-event (getch screen)))))
              (if key (loop (cons key keys) (- left 1)) (reverse keys))))))))

(define (call-with-curses thunk)
  (load-curses!)
  (set! wcwidth (module-ref (resolve-interface '(ncurses extra)) 'wcwidth))
  (let ((screen #f) (colors? #f) (cursor #f) (handlers '())
        (stop? #f) (suspend? #f) (escape-delay (getenv "ESCDELAY")))
    (define (stopped?)
      ;; Do terminal I/O outside signal handlers. SIGSTOP also works for a
      ;; viewer launched without a controlling terminal (e.g. the PTY tests).
      (when suspend?
        (set! suspend? #f)
        (mouse-off!)
        (endwin)
        (kill (getpid) SIGSTOP)
        (curs-set 0)
        (clearok! screen #t))
      stop?)
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        ;; Honor an explicit user setting; otherwise Escape should feel like a
        ;; key, rather than waiting ncurses' usual one-second disambiguation.
        (unless escape-delay (setenv "ESCDELAY" "25"))
        (set! screen (initscr))
        (cbreak!)
        (noecho!)
        (keypad! screen #t)
        (set! cursor (curs-set 0))
        (set! colors? (has-colors?))
        (when colors?
          (start-color!)
          (let ((background (if (use-default-colors) -1 COLOR_BLACK)))
            (init-pair! 1 COLOR_WHITE COLOR_BLUE)
            (init-pair! 2 COLOR_BLACK COLOR_CYAN)
            (init-pair! 3 COLOR_BLACK COLOR_GREEN)
            (init-pair! 4 COLOR_GREEN background)
            (init-pair! 5 COLOR_CYAN background)
            (init-pair! 6 COLOR_RED background)
            (init-pair! 7 COLOR_BLUE background)
            (init-pair! 8 COLOR_MAGENTA background)))
        (mouse-off!)
        (for-each
         (lambda (signal)
           (set! handlers
                 (cons (cons signal (sigaction signal (lambda (_) (set! stop? #t)))) handlers)))
         (list SIGINT SIGTERM))
        (set! handlers
              (cons (cons SIGTSTP (sigaction SIGTSTP (lambda (_) (set! suspend? #t)))) handlers))
        (thunk screen colors? stopped?))
      (lambda ()
        (when screen
          (mousemask 0)
          (when cursor (curs-set cursor))
          (endwin))
        (for-each (lambda (entry) (sigaction (car entry) (cadr entry) (cddr entry))) handlers)
        (unless escape-delay (unsetenv "ESCDELAY"))))))
