;;; A real GNU build chain: hello -> which -> generated build configuration.
;;; Run from the checkout: guix progress -- build --no-grafts -f examples/demo.scm
(use-modules (guix packages)
             (guix gexp)
             (guix build-system trivial)
             (gnu packages base)
             ((guix licenses) #:prefix license:))

(define configuration
  (package
    (name "guix-progress-demo-configuration")
    (version "1")
    (source #f)
    (build-system trivial-build-system)
    (arguments
     (list #:builder
           #~(begin
               (display "starting phase `generate-configuration'\n")
               (mkdir #$output)
               (call-with-output-file (string-append #$output "/demo.conf")
                 (lambda (port) (display "guix-progress demo\n" port)))
               ;; Give a second terminal time to attach to the live demo.
               (sleep 3))))
    (home-page "https://github.com/Idorobots/guix-progress")
    (synopsis "Configuration for the progress demonstration")
    (description "A generated input at the bottom of the demonstration build tree.")
    (license license:expat)))

(define demo-which
  (package
    (inherit which)
    (name "guix-progress-demo-which")
    (native-inputs
     (cons (list "demo-configuration" configuration)
           (package-native-inputs which)))))

(package
  (inherit hello)
  (name "guix-progress-demo-hello")
  (native-inputs
   (cons (list "demo-which" demo-which) (package-native-inputs hello))))
