;;; Loaded by the temporary pull profile with no ambient Guile library paths.
(use-modules (ncurses curses) (ncurses extra) (guix-progress tui))

(unless (and (procedure? getch) (procedure? run-viewer) (= 2 (wcwidth "界")))
  (error "bundled viewer or native ncurses bindings are unavailable"))
(display (search-path %load-path "ncurses/curses.scm"))
(newline)
(display (search-path %load-compiled-path "ncurses/curses.go"))
(newline)
(display "channel-runtime-ok\n")
