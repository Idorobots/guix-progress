;;; Ensure CLI tests exercise this checkout even if the channel is installed.
;;; Guix otherwise inserts installed channels before GUILE_LOAD_PATH.
(define-module (guix scripts progress)
  #:export (guix-progress))

(set! %load-path (cons (getenv "GUIX_PROGRESS_TEST_MODULES") %load-path))
(set! %load-compiled-path
      (cons (getenv "GUIX_PROGRESS_TEST_COMPILED") %load-compiled-path))

(define guix-progress
  (module-ref (resolve-interface '(guix extensions progress)) 'guix-progress))
