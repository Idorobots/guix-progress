;;; SPDX-License-Identifier: MIT
;;; A process-local adapter for Guix's shared CLI helpers.  In particular,
;;; observe the planner the command already calls: do not query substitutes twice.

(define-module (guix-progress observe)
  #:use-module (guix derivations)
  #:use-module (guix status)
  #:use-module (guix store)
  #:use-module (guix ui)
  #:use-module (guix-progress derivations)
  #:use-module (guix-progress session)
  #:use-module (ice-9 match)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-14)
  #:export (call-with-progress record-plan! record-event! reconcile!))

(define %collect-plan? (make-parameter #f))

(define (drv-name drv)
  (derivation-name drv))

(define (record-plan! session inputs builds downloads)
  ;; Plans arrive in topological build order.  Remember that order so a later
  ;; flat view can list pending work in the sequence the daemon will build it.
  (define next-order
    (fold (lambda (node next)
            (let ((order (field node 'order)))
              (if order (max next (+ 1 order)) next)))
          0 (session-nodes session)))
  (define (take-order!)
    (let ((order next-order))
      (set! next-order (+ 1 next-order))
      order))
  (define (register-drv! drv kind state outputs)
    (let* ((id (derivation-file-name drv))
           (old (session-node session id))
           (target (or (and old (field old 'target))
                       (derivation-target-system drv)))
           (changes
            `((name . ,(drv-name drv)) (system . ,(derivation-system drv))
              ,@(if target `((target . ,target)) '())
              (kind . ,kind) (state . ,(if (and old (eq? kind 'cached))
                                          (field old 'state) state))
              (outputs . ,(delete-duplicates
                           (append outputs (if old (field old 'outputs '()) '())))))))
      (when (and (eq? kind 'build)
                 (not (and old (field old 'order))))
        (set! changes (acons 'order (take-order!) changes)))
      (session-update-node! session id changes)))
  (session-update! session 'stage 'building)
  (for-each
   (lambda (drv)
     (register-drv! drv 'build 'pending
                    (map (lambda (entry) (derivation-output-path (cdr entry)))
                         (derivation-outputs drv))))
   builds)
  (for-each
   (lambda (item)
     (let* ((id (substitutable-path item))
            (old (session-node session id)))
       (session-update-node!
        session id `((name . ,(store-path-package-name id))
                     (kind . substitution)
                     (state . ,(if old (field old 'state) 'pending))
                     (outputs . (,id))
                     (size . ,(substitutable-nar-size item))
                     (download-size . ,(substitutable-download-size item))))))
   downloads)
  ;; Include requested cached roots, without walking their unused build trees.
  (for-each
   (lambda (input)
     (let* ((drv (derivation-input-derivation input))
            (id (derivation-file-name drv)))
       (unless (session-node session id)
         (let ((substituted? (any (lambda (path) (session-node session path))
                                 (derivation-input-output-paths input))))
           (register-drv! drv (if substituted? 'request 'cached)
                          (if substituted? 'pending 'cached)
                          (derivation-input-output-paths input))))
       (session-add-roots! session (list id))))
   inputs)
  ;; Edges use exact hashes.  Substituted dependencies are store-output nodes;
  ;; build dependencies are derivation nodes.  Cached build prerequisites are cut.
  (for-each
   (lambda (drv)
     (let* ((id (derivation-file-name drv))
            (output-nodes (filter (lambda (path) (session-node session path))
                                  (map (lambda (entry)
                                         (derivation-output-path (cdr entry)))
                                       (derivation-outputs drv))))
            (deps (append
                   output-nodes
                   (append-map
                    (lambda (input)
                      (let ((id (derivation-input-path input)))
                        (if (session-node session id)
                            (list id)
                            (filter (lambda (path) (session-node session path))
                                    (derivation-input-output-paths input)))))
                    (if (eq? (field (session-node session id) 'kind) 'build)
                        (derivation-inputs drv) '())))))
       (session-update-node! session id `((deps . ,(delete-duplicates deps))))))
   (delete-duplicates (append builds (map derivation-input-derivation inputs))
                      (lambda (a b) (string=? (derivation-file-name a)
                                              (derivation-file-name b)))))
  (session-journal! session 'plan
                    (list (map derivation-file-name builds)
                          (map substitutable-path downloads)))
  (session-save! session #t))

(define (record-event! session event old-status new-status)
  (define (update! id changes)
    (session-update-node! session id changes)
    (session-journal! session (car event) (cdr event))
    (session-save! session))
  (match event
    (('build-started drv _ system log-file . rest)
     (let ((old (session-node session drv)))
       (session-reset-log! session drv)
       (session-set-builder! session (and (pair? rest) (string->number (car rest))) drv)
       (update! drv `((name . ,(string-drop-right (store-path-package-name drv) 4))
                      (kind . build) (state . building) (system . ,system)
                      (started . ,(now)) (ended . #f) (phase . #f)
                       (completion . #f) (log . ,log-file)
                       (log-tail . ,(session-log-file session drv))
                       (builder-pid . ,(and (pair? rest) (string->number (car rest))))
                      (attempts . ,(+ 1 (if old (field old 'attempts 0) 0)))))))
    (('build-succeeded drv . _)
     (session-set-builder! session (or (field (session-node session drv) 'builder-pid) drv) #f)
     (session-flush-logs! session)
     (update! drv `((state . succeeded) (ended . ,(now)))))
    (('build-failed drv . rest)
     (session-set-builder! session (or (field (session-node session drv) 'builder-pid) drv) #f)
     (session-flush-logs! session)
     (update! drv `((state . failed) (ended . ,(now))
                    (error . ,(string-join rest " ")))))
    (('substituter-started item . _)
     (update! item `((name . ,(store-path-package-name item))
                     (kind . substitution) (state . substituting)
                     (started . ,(now)) (outputs . (,item)))))
    (('substituter-succeeded item . _)
     (update! item `((state . substituted) (ended . ,(now)))))
    (('substituter-failed item . rest)
     (update! item `((state . failed) (ended . ,(now))
                    (error . ,(string-join rest " ")))))
    (((or 'download-started 'download-progress 'download-succeeded)
      item uri size . rest)
     ;; Fixed-output source downloads are still builds, not binary substitutes.
     (let ((node (session-node session item)))
       (when (and node (eq? (field node 'kind) 'substitution))
         (session-update-node!
          session item
          `((uri . ,uri) (size . ,(string->number size))
            (transferred . ,(if (pair? rest) (string->number (car rest))
                                 (if (eq? (car event) 'download-succeeded)
                                     (string->number size) 0)))))
         (session-save! session))))
    (('build-log pid text)
     (let ((id (session-builder session pid)))
       (when id (session-append-log! session id text)))
     ;; Guix already parses Ninja/CMake fractions and GNU build phases.
     (for-each
      (lambda (build)
        (let* ((id (build-derivation build))
               (node (session-node session id)))
          (when (and node
                     (or (not (equal? (field node 'phase) (build-phase build)))
                         (not (equal? (field node 'completion)
                                      (build-completion build)))))
            (session-update-node! session id
                                  `((phase . ,(build-phase build))
                                    (completion . ,(build-completion build))))
            (session-save! session))))
      (build-status-building new-status)))
    (_ #f)))

(define (reconcile! session store)
  ;; Another client may realize an output, producing no build event for us.
  (for-each
   (lambda (node)
     (let ((outputs (field node 'outputs '())))
       (when (and (eq? (field node 'state) 'pending) (pair? outputs)
                  (every (lambda (path) (valid-path? store path)) outputs))
         (session-update-node! session (field node 'id)
                               `((state . available) (ended . ,(now)))))))
   (session-nodes session))
  (session-save! session #t))

(define (request-inputs things)
  (filter-map
   (lambda (thing)
     (match thing
       (((? string? path) . outputs)
        (and (derivation-path? path) (file-exists? path)
             (derivation-input (read-derivation-from-file path)
                               (string-tokenize outputs
                                                (char-set-complement
                                                 (char-set #\,))))))
       ((? string? path)
        (and (derivation-path? path) (file-exists? path)
             (derivation-input (read-derivation-from-file path))))
       (_ #f)))
   things))

(define (call-with-progress session thunk)
  (define replacements '())
  (define owner (getpid))
  (define stop-writer? #f)
  (define writer #f)
  (define substitute-settings (make-hash-table))
  (define (replace! module-name name wrapper)
    (let* ((module (resolve-module module-name))
           (original (module-ref module name)))
      (unless (procedure? original)
        (error "unsupported Guix client helper" module-name name))
      (set! replacements (cons (list module name original) replacements))
      (module-set! module name (wrapper original))))
  (define (on-event event old new)
    (record-event! session event old new))
  (define (fallback-handler continue store things mode)
    ;; Covers commands/extensions which use the store without a build-notifier.
    (parameterize ((%collect-plan? #t))
      (if (hashq-ref substitute-settings (store-connection-socket store) #t)
          (derivation-build-plan store (request-inputs things) #:mode mode)
          (derivation-build-plan store (request-inputs things) #:mode mode
                                 #:substitutable-info (const #f))))
    (call-with-values
        (lambda () (continue #t))
      (lambda results
        ;; Store-monad actions return both a value and the updated store.
        (unless (port-closed? (store-connection-socket store))
          (reconcile! session store))
        (apply values results))))
  (define (observe-direct-call thunk)
    ;; Put the prompt at the API boundary, below primitive-load/VM barriers.
    ;; An outer prompt around an arbitrary command cannot safely resume a
    ;; continuation captured inside a Guile script loader.
    (if ((@@ (guix store) current-build-prompt))
        (thunk)
        (with-build-handler fallback-handler (thunk))))
  (dynamic-wind
    (lambda ()
      ;; Publish the final burst even when no further events arrive to trip
      ;; the save throttle. Log files are small; snapshots contain no log text.
      (set! writer
            (call-with-new-thread
             (lambda ()
               (let loop ()
                 (unless stop-writer?
                   (session-flush-logs! session)
                   (session-save! session)
                   (usleep 100000)
                   (loop))))))
      (for-each
       (match-lambda
         ((module name)
          (replace! module name
                    (lambda (original)
                      (lambda args
                        (observe-direct-call (lambda () (apply original args))))))))
       '(((guix store) build-things) ((guix derivations) build-derivations)))
      (for-each
       (match-lambda
         ((module name)
          (replace! module name
                    (lambda (original)
                      (lambda args
                        (let ((action (apply original args)))
                          (lambda (store)
                            (observe-direct-call (lambda () (action store))))))))))
       '(((guix store) build) ((guix derivations) built-derivations)))
      (replace!
       '(guix store) 'set-build-options
       (lambda (original)
         (lambda (store . options)
           (let ((flag (memq #:use-substitutes? options)))
             (hashq-set! substitute-settings (store-connection-socket store)
                         (if flag (cadr flag) #t)))
           (apply original store options))))
      (replace!
       '(guix derivations) 'derivation-build-plan
       (lambda (original)
         (lambda (store inputs . options)
           (call-with-values
               (lambda () (apply original store inputs options))
             (lambda (builds downloads)
               (when (%collect-plan?)
                 (record-plan! session inputs builds downloads))
               (values builds downloads))))))
      (replace!
       '(guix ui) 'build-notifier
       (lambda (original)
         (lambda options
           (let ((handler (apply original options)))
             (lambda (continue store things mode)
               (when (eq? (cadr (or (memq #:dry-run? options) '(#f #f))) #t)
                 (session-update! session 'dry-run? #t))
               (parameterize ((%collect-plan? #t))
                 (handler
                  (lambda (value)
                    (parameterize ((%collect-plan? #f))
                      (call-with-values
                          (lambda () (continue value))
                        (lambda results
                          (reconcile! session store)
                          (apply values results)))))
                  store things mode)))))))
      (replace!
       '(guix status) 'call-with-status-verbosity
       (lambda (original)
         (let* ((module (resolve-module '(guix status)))
                (report (module-ref module 'call-with-status-report))
                (logger (module-ref module 'logger-for-level)))
           (lambda (level thunk)
             (report (lambda (event old new)
                       (on-event event old new)
                       ((logger level) event old new))
                     thunk)))))
      ;; shell/environment and time-machine replace the Guix process.  Record
      ;; the handoff before exec; arbitrary program exit status is not a build
      ;; result.  A selected Guix running `progress` resumes the same session.
      (for-each
       (lambda (name)
         (replace!
          '(guile) name
          (lambda (original)
            (lambda (executable . args)
              (if (not (= (getpid) owner))
                  ;; A forked shell/helper is not replacing the build client.
                  (apply original executable args)
                   (let ((resume? (and (string=? (basename executable) "guix")
                                   (member "progress" args))))
                 (session-flush-logs! session)
                (if resume?
                    (session-update! session 'stage 'handoff)
                    (session-finish! session 'handed-off #f))
                ;; execle's final operand is an environment. Never journal it.
                (session-journal! session 'exec executable)
                (session-save! session #t)
                (catch #t
                  (lambda () (apply original executable args))
                  (lambda (key . error-args)
                    (session-update! session 'status 'running)
                    (session-update! session 'ended #f)
                    (apply throw key error-args)))))))))
       '(execl execle execlp)))
    (lambda ()
      (with-status-report (lambda (event old new)
                            (on-event event old new)
                            (print-build-event event old new))
        (thunk)))
    (lambda ()
      (set! stop-writer? #t)
      (when writer (join-thread writer))
      (session-flush-logs! session)
      (session-save! session)
      (for-each (match-lambda
                  ((module name original) (module-set! module name original)))
                replacements))))
