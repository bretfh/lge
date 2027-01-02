(defpackage #:lisp-graphics/client/keep
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/net #:send)
  (:import-from #:lisp-graphics/wire/scene #:act)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:import-from #:lisp-graphics/wire/touch #:keep-name #:keep-value #:recall-name
                #:+kept+ #:+recalled+)
  (:export #:accept-keep #:accept-recall))
(in-package #:lisp-graphics/client/keep)

(defparameter +slot+ "lge.slot")

(defvar *slot* nil)
(defvar *fresh* nil)

(defun %slot ()
  (or *slot*
      (let ((held ((oget #j:sessionStorage "getItem") +slot+)))
        (when (absent-p held)
          (setf held ((oget #j:sessionStorage "getItem") "lge2.slot"))
          (unless (absent-p held)
            ((oget #j:sessionStorage "setItem") +slot+ held)))
        (if (absent-p held)
            (let ((made (concatenate 'string
                                     (clstring ((oget (#j:Date:now) "toString") 36))
                                     (clstring ((oget (#j:Math:random) "toString") 36)))))
              ((oget #j:sessionStorage "setItem") +slot+ (jsstring made))
              (setf *fresh* t *slot* made))
            (setf *slot* (clstring held))))))

(defun %get (key)
  (let ((value ((oget #j:localStorage "getItem") (jsstring key))))
    (if (absent-p value) nil (clstring value))))

(defun %own (name) (concatenate 'string name "." (%slot)))

(defun %latest (name) (concatenate 'string name ".latest"))

(defun accept-keep (parsed)
  (let ((name (keep-name parsed)))
    (send (act :name +kept+ :action name
               :down (handler-case
                         (progn
                           ((oget #j:localStorage "setItem") (jsstring (%own name))
                            (jsstring (keep-value parsed)))
                           ((oget #j:localStorage "setItem") (jsstring (%latest name))
                            (jsstring (%slot)))
                           t)
                       (error () nil))
               :x 0.0 :y 0.0))))

(defun accept-recall (parsed)
  (let* ((name (recall-name parsed))
         (value (handler-case
                    (or (%get (%own name))
                        (and *fresh*
                             (let ((latest (%get (%latest name))))
                               (and latest (%get (concatenate 'string name "." latest))))))
                  (error () nil))))
    (send (act :name +recalled+ :action (or value "") :down (and value t)
               :x 0.0 :y 0.0))))
