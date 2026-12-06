;;; Build an uncommitted checkout through Guix's actual channel dispatch.
;;; Print the resulting channel output for the isolated runtime tests.
(use-modules (guix channels)
             (guix describe)
             (guix derivations)
             (guix gexp)
             (guix monads)
             (guix profiles)
             (guix store)
             (guix utils)
             (ice-9 format)
             (srfi srfi-1))

(define root
  (canonicalize-path (string-append (dirname (current-filename)) "/..")))
(define source
  (local-file root "guix-progress-checkout" #:recursive? #t
              #:select?
              (lambda (file stat)
                (let ((relative (if (string=? file root) ""
                                    (substring file (+ 1 (string-length root))))))
                  (or (member relative '("" ".guix-channel" "LICENSE" "modules" "build-aux"))
                      (string-prefix? "modules/" relative)
                      (string-prefix? "build-aux/" relative))))))

(with-store store
  (let* ((checkout (run-with-store store (lower-object source)))
         (builder (save-module-excursion
                   (lambda () (primitive-load (string-append checkout "/build-aux/build-self.scm")))))
         (instance (checkout->channel-instance checkout #:name 'guix-progress))
         (derivation
          (run-with-store store
            ((@@ (guix channels) build-channel-instance) instance (%current-system))))
         (core (or (find (lambda (entry) (string=? (manifest-entry-name entry) "guix"))
                         (current-profile-entries))
                   (manifest-entry
                     (name "guix") (version "test")
                     (item (module-ref (resolve-interface '(gnu packages package-management)) 'guix))
                     (properties
                      '((source . (repository (version 0) (name guix)
                                              (url "https://git.guix.gnu.org/guix.git"))))))))
         (profile
          (run-with-store store
            (profile-derivation
             (manifest
              (list core
                    (manifest-entry
                      (name "guix-progress") (version "test") (item derivation)
                      (properties
                       `((source . ,((@@ (guix channels) channel-instance->sexp) instance)))))))
             #:hooks '() #:locales? #f))))
    (when (run-with-store store (builder checkout #:pull-version 999))
      (error "channel builder accepted an unsupported pull protocol"))
    (build-derivations store (list profile))
    (format #t "~a~%~a~%" (derivation->output-path derivation)
            (derivation->output-path profile))))
