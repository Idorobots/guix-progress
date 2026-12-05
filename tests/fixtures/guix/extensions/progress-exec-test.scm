;;; Exercise the same exec/resume boundary as time-machine, without fetching
;;; or building another Guix. This command is only on the test extension path.
(define-module (guix extensions progress-exec-test)
  #:use-module (guix scripts)
  #:export (guix-progress-exec-test))

(define-command (guix-progress-exec-test . args)
  (synopsis "test progress session handoff")
  (execl (getenv "GUIX_PROGRESS_TEST_GUIX") "guix"
         "progress" "--" "describe" "--format=channels"))
