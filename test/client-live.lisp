(require :asdf)
(asdf:load-system :stage)
(load (merge-pathnames "live-harness.lisp" *load-truename*))

(defpackage #:lisp-graphics/test/client-live
  (:use #:cl)
  (:local-nicknames (#:page #:lisp-graphics/test/live-harness)
                    (#:serve #:lisp-graphics/game/serve)))
(in-package #:lisp-graphics/test/client-live)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (if ,form
                            (format t "~&  ok  ~a~%" ,name)
                            (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(setf *random-state* (make-random-state t))
(defparameter +port+ (+ 8800 (random 40)))
(defparameter +debug-port+ (+ 8850 (random 40)))

(defun js (body) (page:page-js body))

(defun held () (js "return L('(prin1-to-string (lisp-graphics/client/input:held))').join('')"))

(defun key (code down &optional (options "{}"))
  (js (format nil "var e=new KeyboardEvent('~a',Object.assign({code:'~a',bubbles:true,cancelable:true},~a));window.dispatchEvent(e);return e.defaultPrevented"
              (if down "keydown" "keyup") code options)))

(defun sent (test) (js (format nil "return framesSent.~a" test)))

(serve:start 'stage:stage :port +port+)
(unwind-protect
     (progn
       (check "the page comes up"
              (page:open-page (format nil "http://localhost:~d/" +port+) +debug-port+))
       (check "the latency probe and existing clients see the same stats"
              (js "return !!window.lgeStats && window.lgeStats === window.lge2stats"))
       (check "a game writing the old eye property updates the current camera"
              (js "const saved = window.lgeEye, eye = [1,2,3];
                   try { window.lge2eye = eye; return window.lgeEye === eye }
                   finally { window.lgeEye = saved }"))
       (check "a tab keeps its saved slot across the rename"
              (js "sessionStorage.removeItem('lge.slot');
                   sessionStorage.setItem('lge2.slot', 'before');
                   L('(let ((lisp-graphics/client/keep::*slot* nil)) (lisp-graphics/client/keep::%slot))');
                   return sessionStorage.getItem('lge.slot') === 'before'"))
       (js "window.framesSent=[];window.captureFrame=f=>framesSent.push(JSON.parse(JSON.stringify(f)));
            L(\"(setf (symbol-function 'lisp-graphics/client/net:send) (lambda (f) (#j:window:captureFrame f)))\");
            window.fixtureMap={name:'fixture',keys:[{key:'KeyW',action:'forward'},{key:'KeyA',action:'left'},{key:'KeyC',action:'crouch'}]};
            L('(lisp-graphics/client/input:accept-keymap #j:window:fixtureMap)');return 1")
       (key "KeyW" t)
       (check "a held key is held" (search "KeyW" (held)))
       (js "window.dispatchEvent(new Event('blur'));return 1")
       (check "blur lets go of every key" (equal (held) "NIL"))
       (check "blur says forward went up and the mouse came back"
              (let* ((frames (page::evaluate "framesSent"))
                     (released (position-if (lambda (f)
                                              (and (equal "forward" (gethash "action" f))
                                                   (null (gethash "down" f)))) frames)))
                (and released
                     (position "unlock" frames :start (1+ released) :test #'equal
                               :key (lambda (f) (gethash "name" f))))))
       (key "KeyA" t)
       (js "framesSent=[];Object.defineProperty(document,'hidden',{configurable:true,get:()=>true});
            document.dispatchEvent(new Event('visibilitychange'));delete document.hidden;return 1")
       (check "a hidden tab lets go" (equal (held) "NIL"))
       (check "a hidden tab is reported" (sent "some(f=>f.name==='hidden'&&f.down)"))
       (key "KeyW" t) (key "KeyW" t)
       (check "a second press of a held key is not a second hold"
              (equal "1" (js "return L('(prin1-to-string (lisp-graphics/client/keys::%count \"forward\"))').join('')")))
       (key "KeyW" nil)
       (check "letting go ends the hold"
              (equal "NIL" (js "return L('(prin1-to-string (lisp-graphics/client/input:held-p \"forward\"))').join('')")))
       (js "framesSent=[];return 1")
       (key "KeyC" t) (key "KeyC" t "{repeat:true}")
       (check "a native repeat is not a press" (eql 1 (sent "filter(f=>f.action==='crouch'&&f.down).length")))
       (key "KeyC" nil)
       (js "framesSent=[];return 1")
       (key "KeyW" t)
       (check "ctrl shortcuts stay the browser's" (eq :false (or (key "KeyS" t "{ctrlKey:true}") :false)))
       (check "and release what was held" (equal (held) "NIL"))
       (check "and are not sent" (not (sent "some(f=>f.name==='KeyS'&&f.down)")))
       (key "KeyW" t) (key "KeyD" t "{metaKey:true}")
       (check "meta shortcuts release too" (equal (held) "NIL"))
       (key "KeyA" t)
       (js "document.dispatchEvent(new Event('pointerlockchange'));return 1")
       (check "losing the lock releases" (equal (held) "NIL"))
       ;; A menu intentionally drops pointer lock while its opening key is
       ;; still physically down. Replaying that key toggles it closed again.
       (js "framesSent=[];L('(progn (setf lisp-graphics/client/input::*may-lock* nil lisp-graphics/client/mouse::*pressed* (list \"KeyP\") lisp-graphics/client/keys:*held* nil) (lisp-graphics/client/mouse::%press-again))');return 1")
       (check "intentional menu unlock does not replay the opening key"
              (not (sent "some(f=>f.name==='KeyP'&&f.down)")))
       (js "framesSent=[];L('(progn (setf lisp-graphics/client/input::*may-lock* t lisp-graphics/client/mouse::*pressed* (list \"KeyW\") lisp-graphics/client/keys:*held* nil) (lisp-graphics/client/mouse::%press-again))');return 1")
       (check "gameplay unlock still restores held movement"
              (sent "some(f=>f.name==='KeyW'&&f.action==='forward'&&f.down)"))
       (key "KeyW" nil)
       (js "framesSent=[];window.fixtureControls={type:'controls',items:[{kind:'stick'},{kind:'button',label:'GO',action:'forward'},{kind:'button',label:'SKIP',key:'Enter',place:'corner',name:'Skip'}]};
            L('(lisp-graphics/client/input:set-touch-mode t)');L('(lisp-graphics/client/touch:accept-controls #j:window:fixtureControls)');return 1")
       (check "touch controls are drawn" (js "return !document.getElementById('lisp-graphics-touch').hidden && !!document.querySelector('.lisp-graphics-stick')"))
       (check "a button carries its name" (equal "Skip" (js "return document.querySelector('.lisp-graphics-corner button').getAttribute('aria-label')")))
       (js "var b=[...document.querySelectorAll('#lisp-graphics-touch button')].find(b=>b.textContent==='GO');
            b.dispatchEvent(new PointerEvent('pointerdown',{pointerId:7,bubbles:true}));
            b.dispatchEvent(new PointerEvent('pointerup',{pointerId:7,bubbles:true}));return 1")
       (check "a button presses its action on a virtual key"
              (sent "some(f=>f.name==='touch:KeyW'&&f.action==='forward'&&f.down) && framesSent.some(f=>f.name==='touch:KeyW'&&!f.down)"))
       (js "framesSent=[];localStorage.clear();window.fixtureKeep={type:'keep',name:'fixture.v1',value:'saved run'};
            L('(lisp-graphics/client/keep:accept-keep #j:window:fixtureKeep)');
            window.fixtureRecall={type:'recall',name:'fixture.v1'};L('(lisp-graphics/client/keep:accept-recall #j:window:fixtureRecall)');return 1")
       (check "keep stores and says so" (sent "some(f=>f.name==='kept'&&f.down)"))
       (check "recall answers what was kept" (sent "some(f=>f.name==='recalled'&&f.down&&f.action==='saved run')"))
       (js "window.fixtureGo={type:'navigate',url:'/nothing-here',how:'over',confirm:''};
            L('(lisp-graphics/client/page:accept-navigate #j:window:fixtureGo)');return 1")
       (check "navigate over opens a sheet" (js "return document.querySelector('#lisp-graphics-sheet iframe').getAttribute('src')==='/nothing-here'"))
       (js "document.querySelector('#lisp-graphics-sheet button').click();return 1")
       (check "and close takes it away" (js "return !document.getElementById('lisp-graphics-sheet')"))
       (check "the page culls the boxes the engine culls"
              (eql 3009 (js (format nil "return L(~A)" (com.inuoe.jzon:stringify (uiop:read-file-string "test/client-culling.lisp"))))))
       (load "test/client-performance.lisp")
       (check "uniform plans upload what they are given" (funcall 'check-client-performance #'js)))
  (page:close-page)
  (serve:stop))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
