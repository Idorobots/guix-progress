;;; SPDX-License-Identifier: MIT
;;; Channel self-build entry point, called by guix pull and time-machine.

(define-module (guix-progress channel-build)
  #:use-module (guix channels)
  #:use-module (guix describe)
  #:use-module (guix gexp)
  #:use-module (guix monads)
  #:use-module (guix profiles)
  #:use-module (guix store)
  #:use-module (guix utils)
  #:use-module (gnu packages guile-xyz)
  #:use-module (srfi srfi-1))

(define (build-guix system)
  ;; Reuse the immutable Guix entry that is already running this build. A
  ;; standalone installation (or a different requested system) uses the Guix
  ;; package instead. Never capture the user's mutable profile symlink.
  (let ((entry (and (string=? system (%current-system))
                    (find (lambda (entry) (string=? (manifest-entry-name entry) "guix"))
                          (current-profile-entries)))))
    (if entry
        (computed-file "guix-for-channel-build"
                       #~(symlink #$(manifest-entry-item entry) #$output))
        (module-ref (resolve-interface '(gnu packages package-management)) 'guix))))

(define* (build source #:key (system (%current-system)) (pull-version 1)
                #:allow-other-keys)
  (with-monad %store-monad
    (if (not (= pull-version 1))
        (return #f)
        (let ((core (build-guix system)))
          (state-parameterize ((%current-system system))
            ;; Reuse Guix's normal channel compiler, including .guix-channel's
            ;; module directory and an isolated Guix compilation environment.
            (mlet %store-monad
                ((modules ((@@ (guix channels) standard-module-derivation)
                           "guix-progress-modules" source core (list guile-ncurses))))
              (gexp->derivation
               "guix-progress"
               (with-imported-modules '((guix build union))
                 #~(begin
                     (use-modules (guix build union))
                     ;; Both module trees are visible through the channel's
                     ;; standard Scheme/compiled search paths. Store references
                     ;; retain the native bindings and their ncurses closure.
                     (union-build #$output (list #$modules #$guile-ncurses))))
               #:system system)))))))

build
