(require :asdf)
(asdf:load-system :stage)
(load (merge-pathnames "live-harness.lisp" *load-truename*))

(defpackage #:lge2/test/client-live
  (:use #:cl)
  (:local-nicknames (#:page #:lge2/test/live-harness)
                    (#:serve #:lge2/game/serve)))
(in-package #:lge2/test/client-live)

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

(defun held () (js "return L('(prin1-to-string (lge2/client/input:held))').join('')"))

(defun key (code down &optional (options "{}"))
  (js (format nil "var e=new KeyboardEvent('~a',Object.assign({code:'~a',bubbles:true,cancelable:true},~a));window.dispatchEvent(e);return e.defaultPrevented"
              (if down "keydown" "keyup") code options)))

(defun sent (test) (js (format nil "return framesSent.~a" test)))

(serve:start 'stage:stage :port +port+)
(unwind-protect
     (progn
       (check "the page comes up"
              (page:open-page (format nil "http://localhost:~d/" +port+) +debug-port+))
       (js "window.framesSent=[];window.captureFrame=f=>framesSent.push(JSON.parse(JSON.stringify(f)));
            L(\"(setf (symbol-function 'lge2/client/net:send) (lambda (f) (#j:window:captureFrame f)))\");
            window.fixtureMap={name:'fixture',keys:[{key:'KeyW',action:'forward'},{key:'KeyA',action:'left'},{key:'KeyC',action:'crouch'}]};
            L('(lge2/client/input:accept-keymap #j:window:fixtureMap)');return 1")
       (key "KeyW" t)
       (check "a held key is held" (search "KeyW" (held)))
       (js "window.dispatchEvent(new Event('blur'));return 1")
       (check "blur lets go of every key" (equal (held) "NIL"))
       (check "blur says forward went up and the mouse came back"
              (sent "some(f=>f.action==='forward'&&f.down===false) && framesSent.at(-1).name==='unlock'"))
       (key "KeyA" t)
       (js "framesSent=[];Object.defineProperty(document,'hidden',{configurable:true,get:()=>true});
            document.dispatchEvent(new Event('visibilitychange'));delete document.hidden;return 1")
       (check "a hidden tab lets go" (equal (held) "NIL"))
       (check "a hidden tab is reported" (sent "some(f=>f.name==='hidden'&&f.down)"))
       (key "KeyW" t) (key "KeyW" t)
       (check "a second press of a held key is not a second hold"
              (equal "1" (js "return L('(prin1-to-string (lge2/client/keys::%count \"forward\"))').join('')")))
       (key "KeyW" nil)
       (check "letting go ends the hold"
              (equal "NIL" (js "return L('(prin1-to-string (lge2/client/input:held-p \"forward\"))').join('')")))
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
       (js "framesSent=[];L('(progn (setf lge2/client/input::*may-lock* nil lge2/client/mouse::*pressed* (list \"KeyP\") lge2/client/keys:*held* nil) (lge2/client/mouse::%press-again))');return 1")
       (check "intentional menu unlock does not replay the opening key"
              (not (sent "some(f=>f.name==='KeyP'&&f.down)")))
       (js "framesSent=[];L('(progn (setf lge2/client/input::*may-lock* t lge2/client/mouse::*pressed* (list \"KeyW\") lge2/client/keys:*held* nil) (lge2/client/mouse::%press-again))');return 1")
       (check "gameplay unlock still restores held movement"
              (sent "some(f=>f.name==='KeyW'&&f.action==='forward'&&f.down)"))
       (key "KeyW" nil)
       (js "framesSent=[];window.fixtureControls={type:'controls',items:[{kind:'stick'},{kind:'button',label:'GO',action:'forward'},{kind:'button',label:'SKIP',key:'Enter',place:'corner',name:'Skip'}]};
            L('(lge2/client/input:set-touch-mode t)');L('(lge2/client/touch:accept-controls #j:window:fixtureControls)');return 1")
       (check "touch controls are drawn" (js "return !document.getElementById('lge2-touch').hidden && !!document.querySelector('.lge2-stick')"))
       (check "a button carries its name" (equal "Skip" (js "return document.querySelector('.lge2-corner button').getAttribute('aria-label')")))
       (js "var b=[...document.querySelectorAll('#lge2-touch button')].find(b=>b.textContent==='GO');
            b.dispatchEvent(new PointerEvent('pointerdown',{pointerId:7,bubbles:true}));
            b.dispatchEvent(new PointerEvent('pointerup',{pointerId:7,bubbles:true}));return 1")
       (check "a button presses its action on a virtual key"
              (sent "some(f=>f.name==='touch:KeyW'&&f.action==='forward'&&f.down) && framesSent.some(f=>f.name==='touch:KeyW'&&!f.down)"))
       (js "framesSent=[];localStorage.clear();window.fixtureKeep={type:'keep',name:'fixture.v1',value:'saved run'};
            L('(lge2/client/keep:accept-keep #j:window:fixtureKeep)');
            window.fixtureRecall={type:'recall',name:'fixture.v1'};L('(lge2/client/keep:accept-recall #j:window:fixtureRecall)');return 1")
       (check "keep stores and says so" (sent "some(f=>f.name==='kept'&&f.down)"))
       (check "recall answers what was kept" (sent "some(f=>f.name==='recalled'&&f.down&&f.action==='saved run')"))
       (js "window.fixtureGo={type:'navigate',url:'/nothing-here',how:'over',confirm:''};
            L('(lge2/client/page:accept-navigate #j:window:fixtureGo)');return 1")
       (check "navigate over opens a sheet" (js "return document.querySelector('#lge2-sheet iframe').getAttribute('src')==='/nothing-here'"))
       (js "document.querySelector('#lge2-sheet button').click();return 1")
       (check "and close takes it away" (js "return !document.getElementById('lge2-sheet')")))
  (page:close-page)
  (serve:stop))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
