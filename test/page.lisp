(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/page
  (:use #:cl)
  (:local-nicknames (#:frame #:lisp-graphics/wire/frame)
                    (#:wire #:lisp-graphics/wire/page)
                    (#:page #:lisp-graphics/serve/page)
                    (#:build #:lisp-graphics/build/client)))
(in-package #:lisp-graphics/test/page)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(check "navigate is a declared frame with url, how and confirm"
       (equal (mapcar #'car (frame:frame-fields "navigate")) '("url" "how" "confirm")))

(check "navigate builds with every field"
       (let ((f (wire:navigate :url "/feedback" :how "over" :confirm "")))
         (and (equal (frame:field-of f "url") "/feedback")
              (equal (frame:field-of f "how") "over")
              (equal (frame:field-of f "confirm") ""))))

(check "the client reads the page frames and builds them"
       (and (member "src/wire/page" build:*client-files* :test #'string=)
            (member "src/client/page" build:*client-files* :test #'string=)
            (< (position "src/client/page" build:*client-files* :test #'string=)
               (position "src/client/run" build:*client-files* :test #'string=))))

(check "the page carries a phone viewport"
       (search "width=device-width" (page:render)))

(check "with nothing declared, a browser that cannot draw reports nowhere"
       (let ((page:*unsupported* nil))
         (and (not (search "fetch(" (page:loader)))
              (not (search "Tell us" (page:render))))))

(check "a declared report is fetched once and a declared link is shown"
       (let ((page:*unsupported* '(:report "/nogl" :link "/feedback/webgl" :text "Tell us")))
         (and (search "fetch(\"/nogl\"" (page:loader))
              (search "href=/feedback/webgl" (remove #\" (page:render)))
              (search "Tell us" (page:render)))))

(check "a declared layer is in the first page, html and css"
       (let ((page:*layers* '(("intro" "<p>hello</p>" ".x{color:red}"))))
         (let ((html (page:render)))
           (and (search "lisp-graphics-layer-intro" html)
                (search "<p>hello</p>" html)
                (search ".x{color:red}" html)))))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
