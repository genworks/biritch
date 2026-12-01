;;; load.lisp -- compile and load Biritch into :biritch and publish /biritch.
;;;
;;; biritch.lisp is a single deployable Prompt Lab model file (no in-package form).
;;; Usage:
;;;   (load "/projects/gw/biritch/load.lisp")

(in-package :gdl-user)

(unless (find-package :biritch)
  (eval '(gwl:define-package :biritch)))

(let* ((here (directory-namestring (or *load-truename* "/projects/gw/biritch/")))
       (source (merge-pathnames "biritch.lisp" here))
       (*package* (find-package :biritch)))
  (load (compile-file source :output-file "/tmp/biritch-in-house.fasl")))

(gwl:publish-gwl-app "/biritch" (intern "APP" :biritch))
