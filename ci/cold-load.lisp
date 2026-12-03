;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; ci/cold-load.lisp -- load Biritch on a COLD Gendl image, then smoke it.
;;;;
;;;; Run inside genworks/gendl:devo-ccl:
;;;;   1. start Gendl, load Quicklisp, load :prompt-lab from DEMOS_DIR (and MONOCLE_DIR);
;;;;   2. load :biritch via ASDF from generated biritch.asd (zero warnings allowed);
;;;;   3. publish /biritch and fetch it over HTTP from the local server;
;;;;   4. build the Prompt Lab handover via build/handover.lisp and verify admission
;;;;      with admit.lisp (:admitted t :warnings nil), plus run tests.lisp.

(in-package :gdl-user)

(gendl:start-gendl!)
(load-quicklisp)

(defun env-dir (name &optional fallback)
  (let ((dir (or (uiop:getenv name) (and fallback (uiop:getenv fallback)))))
    (and dir (plusp (length dir)) (uiop:ensure-directory-pathname dir))))

(defparameter *biritch-dir*
  (or (env-dir "BIRITCH_DIR" "CI_PROJECT_DIR")
      (error "Set BIRITCH_DIR or CI_PROJECT_DIR to the biritch checkout.")))
(defparameter *demos-dir* (or (env-dir "DEMOS_DIR") (error "Set DEMOS_DIR to a demos checkout.")))
(defparameter *monocle-dir* (env-dir "MONOCLE_DIR"))

(defvar *failures* nil)

(defun step! (what thunk)
  (let ((start (get-internal-real-time)) (problem nil))
    (handler-case (unless (funcall thunk) (setq problem "check failed"))
      (error (e) (setq problem (format nil "~a: ~a" (type-of e) e))))
    (format t "~&~a ~a (~,1f s)~%" (if problem "FAIL" "ok  ") what
            (/ (- (get-internal-real-time) start) internal-time-units-per-second))
    (when problem
      (format t "      ~a~%" problem)
      (push (list what problem) *failures*))
    (null problem)))

(format t "~&Cold load of Biritch from ~a~%Image: ~a ~a, Gendl ~a~%"
        *biritch-dir* (lisp-implementation-type) (lisp-implementation-version) *gendl-version*)

(dolist (dir (remove nil (list *biritch-dir* *demos-dir* *monocle-dir*)))
  (pushnew (namestring dir) ql:*local-project-directories* :test #'equalp))
(ql:register-local-projects)

(step! "the Prompt Lab"
       (lambda ()
         (let ((*compile-verbose* nil) (*load-verbose* nil))
           (handler-bind ((warning #'muffle-warning))
             (asdf:load-system :prompt-lab)))
         t))

(step! (if (uiop:getenv "CREATE_ASD") "biritch.asd written by cl-lite, then biritch by ASDF" "biritch, by ASDF")
       (lambda ()
         (let ((warnings nil) (*compile-verbose* nil) (*load-verbose* nil))
           (handler-bind ((warning (lambda (w)
                                     (push (format nil "~a: ~a" (type-of w) w) warnings)
                                     (muffle-warning w))))
             (when (uiop:getenv "CREATE_ASD")
               (gdl:cl-lite *biritch-dir* :create-asd-file? t)
               (asdf:clear-system :biritch))
             (asdf:load-system :biritch :force '(:biritch)))
           (when warnings
             (error "~d warning~:p:~{~%        ~a~}" (length warnings) (reverse warnings)))
           (find-class (uiop:find-symbol* "APP" :biritch)))))

(defun http-port ()
  (or (and (boundp 'gwl:*http-port*) (integerp gwl:*http-port*) gwl:*http-port*)
      (socket:local-port (net.aserve:wserver-socket gwl::*http-server*))))

(step! "the page at /biritch"
       (lambda ()
         (gwl:publish-gwl-app "/biritch" (uiop:find-symbol* "APP" :biritch))
         (multiple-value-bind (body status)
             (net.aserve.client:do-http-request (format nil "http://127.0.0.1:~a/biritch" (http-port))
               :redirect 5 :timeout 180)
           (unless (eql status 200) (error "/biritch answered ~a" status))
           (dolist (mark '("</html>" "br-root" "br-play-computer-btn"))
             (unless (search mark body :test #'char-equal)
               (error "the page (~a characters) has no ~s" (length body) mark)))
           t)))

(defparameter *handover* "/tmp/biritch-handover.lisp")

(step! "the handover: made and admitted"
       (lambda ()
         (load (merge-pathnames "build/handover.lisp" *biritch-dir*))
         (uiop:symbol-call :biritch-build :write-handover *handover* :root *biritch-dir*
                           :commit (or (uiop:getenv "CI_COMMIT_SHA") "local"))
         (load (merge-pathnames "admit.lisp" *biritch-dir*))
         (let ((r (uiop:symbol-call :biritch-admit :check *handover*)))
           (format t "~&      ~s~%" r)
           (unless (and (getf r :admitted) (null (getf r :warnings)))
             (error "not admitted cleanly: ~s" r))
           t)))

(step! "the test suite"
       (lambda ()
         (load (merge-pathnames "tests.lisp" *biritch-dir*))
         (let ((r (uiop:symbol-call :biritch-tests :run-all)))
           (format t "~&      ~s~%" r)
           ;; none run is a failure too, not a pass
           (unless (and (getf r :ok) (integerp (getf r :passed)) (plusp (getf r :passed)))
             (error "tests failed, or none ran: ~s" r))
           t)))

(format t "~&~:[Every step passed.~;~:*~d step~:p failed.~]~%" (and *failures* (length *failures*)))
(finish-output)
(uiop:quit (if *failures* 1 0))
