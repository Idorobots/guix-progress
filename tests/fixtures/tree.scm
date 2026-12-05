;;; Small real store builds for integration tests, with a shared dependency.
(use-modules (guix packages) (guix gexp) (guix build-system trivial)
             ((guix licenses) #:prefix license:))

(define version (or (getenv "GUIX_PROGRESS_TEST_NONCE") "1"))
(define fail? (and (getenv "GUIX_PROGRESS_TEST_FAIL") #t))
(define (component name inputs)
  (package
    (name name) (version version) (source #f)
    (build-system trivial-build-system)
    (inputs inputs)
    (arguments
     (list #:builder
           #~(begin
               (format #t "starting phase `generate'~%")
               (sleep 1)
               (when (and #$fail? (string=? #$name "progress-test-shared"))
                 (error "intentional integration-test failure"))
               (mkdir #$output)
               (call-with-output-file (string-append #$output "/component")
                 (lambda (port) (display #$name port))))))
    (home-page "https://github.com/Idorobots/guix-progress")
    (synopsis "Progress integration fixture")
    (description "A tiny generated package used to exercise actual daemon events.")
    (license license:expat)))

(define shared (component "progress-test-shared" '()))
(define left (component "progress-test-left" (list shared)))
(define right (component "progress-test-right" (list shared)))
(component "progress-test-root" (list left right))
