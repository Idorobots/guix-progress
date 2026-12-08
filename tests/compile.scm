;;; Compile exactly the modules a channel installation will compile.
(use-modules (system base compile)
             (guix build utils)
             ((guix build syscalls) #:select (mkdtemp!))
             (ice-9 format))

(define supplied (and (> (length (command-line)) 1) (cadr (command-line))))
(define output (or supplied (mkdtemp! "/tmp/guix-progress-compile-XXXXXX")))
(for-each
 (lambda (module)
   (let ((file (string-append "modules/" module ".scm"))
         (target (string-append output "/" module ".go"))
         (warnings (open-output-string)))
     (mkdir-p (dirname target))
     (parameterize ((current-warning-port warnings))
       (compile-file file #:output-file target
                     #:opts '(#:warnings (unbound-variable))))
     (unless (string-null? (get-output-string warnings))
       (error "channel module compilation produced warnings" file (get-output-string warnings)))
     (format #t "Compiled ~a~%" file)))
  '("guix-progress/logs" "guix-progress/session" "guix-progress/derivations"
    "guix-progress/observe" "guix-progress/curses" "guix-progress/tui"
   "guix/extensions/progress"))
(unless supplied (delete-file-recursively output))
