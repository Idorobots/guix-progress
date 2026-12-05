;;; Exercise the outer adapter without using build-notifier or status helpers.
(use-modules (guix store) (guix gexp) (guix monads) (guix derivations))
(define nonce (getenv "GUIX_PROGRESS_TEST_NONCE"))
(define child
  (computed-file (string-append "progress-direct-child-" nonce)
                 #~(begin (sleep 1) (mkdir #$output))))
(define parent
  (computed-file (string-append "progress-direct-parent-" nonce)
                 #~(begin (stat #$child) (sleep 1) (mkdir #$output))))
(define later
  (computed-file (string-append "progress-direct-later-" nonce)
                 #~(begin (stat #$parent) (mkdir #$output))))
(with-store store
  (set-build-options store #:use-substitutes? #f
                     #:print-extended-build-trace? #t #:multiplexed-build-output? #t)
  (let ((drv (run-with-store store (lower-object parent))))
    (build-derivations store (list drv)))
  ;; A new batch is discovered after the first one finishes. Exercise the
  ;; monadic API too, and ensure the first batch is not counted twice.
  (let ((drv (run-with-store store (lower-object later))))
    (run-with-store store (built-derivations (list drv)))
    (display (derivation->output-path drv))
    (newline)))
