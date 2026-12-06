;;; Exercise dynamic-wind cleanup after a failure inside the interactive UI.
(use-modules (guix-progress curses))

(catch 'viewer-error
  (lambda ()
    (call-with-curses
     (lambda (screen colors? stopped?)
       (curses-draw screen '((title . "Error restoration test")) colors?)
       (throw 'viewer-error))))
  (lambda _ (display "expected-viewer-error\n")))
