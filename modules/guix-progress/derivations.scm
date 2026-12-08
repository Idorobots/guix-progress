;;; SPDX-License-Identifier: MIT
;;; Recover the output platform for derivations recorded before target fields.

(define-module (guix-progress derivations)
  #:use-module (guix derivations)
  #:use-module ((guix utils) #:select (gnu-triplet->nix-system))
  #:use-module (ice-9 regex)
  #:use-module (rnrs io ports)
  #:use-module (srfi srfi-1)
  #:export (derivation-target-system))

(define (cross-derivation? drv)
  (any (lambda (input)
         (string-contains (derivation-name (derivation-input-derivation input))
                          "-cross-"))
       (derivation-inputs drv)))

(define (builder-target drv)
  ;; Guix derivations do not store a target field.  Cross build systems put
  ;; their #:target in the generated builder script, so read it when the
  ;; derivation's inputs show that it is a cross build.
  (and (cross-derivation? drv)
       (let* ((script (find (lambda (arg)
                             (and (string? arg)
                                  (string-suffix? "-builder" arg)
                                  (file-exists? arg)))
                           (derivation-builder-arguments drv)))
              (text (and script
                         (false-if-exception
                          (call-with-input-file script
                            (lambda (port)
                              (set-port-encoding! port "UTF-8")
                              (get-string-all port))))))
              (target-match (and text
                                 (string-match "#:target[ \t\r\n]+\"([^\"]+)\"" text))))
         (and target-match
              (let ((target (match:substring target-match 1)))
                (or (false-if-exception (gnu-triplet->nix-system target))
                    target))))))

(define (derivation-target-system drv)
  (builder-target drv))
