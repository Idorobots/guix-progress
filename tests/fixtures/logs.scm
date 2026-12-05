;;; A streamed log fixture with a pause long enough to attach the TUI.
(use-modules (guix packages) (guix gexp) (guix build-system trivial)
             ((guix licenses) #:prefix license:))
(package
  (name "progress-test-logs")
  (version (getenv "GUIX_PROGRESS_TEST_NONCE"))
  (source #f)
  (build-system trivial-build-system)
  (arguments
   (list #:builder
         #~(begin
             (use-modules (ice-9 format))
             (display "starting phase `stream-output'\n")
             (do ((i 0 (+ i 1))) ((= i 12))
               (format #t "derivation-log-~2,'0d~%" i))
             (force-output)
             (sleep 6)
             (display "derivation-log-live-update\n")
             (force-output)
             (sleep 2)
             (mkdir #$output))))
  (home-page "https://github.com/Idorobots/guix-progress")
  (synopsis "Streaming log test")
  (description "A small build emitting two batches of log output.")
  (license license:expat))
