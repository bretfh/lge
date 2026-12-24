(defpackage #:lisp-graphics/client/tracing
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/net #:on #:send)
  (:import-from #:lisp-graphics/client/trace #:*on* #:*names* #:*data* #:begin)
  (:import-from #:lisp-graphics/wire/trace #:tracing-on #:spans)
  (:documentation "Tracing switched by the server, and the page's spans sent home when it stops."))
(in-package #:lisp-graphics/client/tracing)

(defparameter +chunk+ 300)

(defun %rtt ()
  (let ((rtt (oget (oget #j:window "lge2stats") "rttMedian")))
    (if (numberp rtt) rtt 0)))

(on "tracing"
    (lambda (parsed)
      (cond ((tracing-on parsed) (begin))
            (*on*
             (setf *on* nil)
             (let ((n (oget *names* "length")))
               (loop :for at :from 0 :below n :by +chunk+
                     :do (let ((to (min n (+ at +chunk+))))
                           (send (spans :names ((oget *names* "slice") at to)
                                        :data ((oget *data* "slice") (* 3 at) (* 3 to))
                                        :now ((oget #j:performance "now")) :rtt (%rtt))))))))))
