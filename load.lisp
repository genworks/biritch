;;; load.lisp -- load Biritch in-house, outside the Prompt Lab.
;;;
;;; The code is the cl-lite codebase in source/ (file-ordering.sexp gives the order;
;;; biritch.asd beside this file is generated from the .sexp files).  Here it is compiled
;;; and loaded with cl-lite, which leaves the systems under it alone, and published at
;;; /biritch:
;;;
;;;   (load "/projects/gw/biritch/load.lisp")
;;;
;;; in a Gendl room that has the prompt-lab system loaded.  Reload after edits; cl-lite
;;; recompiles what changed.  The single file the Prompt Lab deploys is built from the
;;; same files by build/handover.lisp.

(in-package :gdl-user)

(let ((here (directory-namestring (or *load-truename* "/projects/gw/biritch/"))))
  (gdl:cl-lite here))

(gwl:publish-gwl-app "/biritch" (intern "APP" :biritch))
