(defpackage #:lisp-graphics/sdl
  (:use #:cl #:cffi)
  (:export #:gl-current #:gl-create #:gl-destroy #:gl-proc #:gl-swap #:ensure-loaded #:wake #:system-pointer #:select-pointer #:free-pointer #:open-window #:close-window #:window-size #:pixel-size
           #:minimum-size #:resize #:next-event #:push-event #:clipboard #:ime #:checked
           #:driver #:offscreen-p #:bindings #:with-record #:slot #:sub))
(in-package #:lisp-graphics/sdl)

(defmacro bindings (&rest specs)
  `(progn
     ,@(loop for (name foreign result . args) in specs
             collect `(defcfun (,foreign ,name) ,result
                        ,@(loop for type in args collect (list (gensym "ARG") type))))))
(defmacro slot (obj type field)
  `(foreign-slot-value ,obj '(:struct ,type) ',field))
(defmacro sub (obj type field)
  `(foreign-slot-pointer ,obj '(:struct ,type) ',field))
(defmacro with-record ((var type &rest fields) &body body)
  `(with-foreign-object (,var '(:struct ,type))
     (foreign-funcall "memset" :pointer ,var :int 0 :size (foreign-type-size '(:struct ,type)) :pointer)
     ,@(loop for (field value) on fields by #'cddr collect
             `(setf (slot ,var ,type ,field) ,value))
     ,@body))

(define-foreign-library sdl3
  (:darwin (:or "libSDL3.0.dylib" "libSDL3.dylib"))
  (:unix "libSDL3.so.0"))
(bindings
 (init "SDL_Init" :bool :uint32)
 (quit-subsystem "SDL_QuitSubSystem" :void :uint32)
 (gl-attribute "SDL_GL_SetAttribute" :bool :int :int)
 (gl-create "SDL_GL_CreateContext" :pointer :pointer)
 (gl-current "SDL_GL_MakeCurrent" :bool :pointer :pointer)
 (gl-destroy "SDL_GL_DestroyContext" :bool :pointer)
 (gl-proc "SDL_GL_GetProcAddress" :pointer :string)
 (gl-swap "SDL_GL_SwapWindow" :bool :pointer)
 (last-error "SDL_GetError" :string)
 (driver "SDL_GetCurrentVideoDriver" :string)
 (create "SDL_CreateWindow" :pointer :string :int :int :uint64)
 (destroy "SDL_DestroyWindow" :void :pointer)
 (window-id "SDL_GetWindowID" :uint32 :pointer)
 (dimensions "SDL_GetWindowSize" :bool :pointer :pointer :pointer)
 (pixels "SDL_GetWindowSizeInPixels" :bool :pointer :pointer :pointer)
 (minimum-size "SDL_SetWindowMinimumSize" :bool :pointer :int :int)
 (set-size "SDL_SetWindowSize" :bool :pointer :int :int)
 (sync-window "SDL_SyncWindow" :bool :pointer)
 (begin-text "SDL_StartTextInput" :bool :pointer)
 (end-text "SDL_StopTextInput" :bool :pointer)
 (input-area "SDL_SetTextInputArea" :bool :pointer :pointer :int)
 (read-clipboard "SDL_GetClipboardText" :pointer)
 (write-clipboard "SDL_SetClipboardText" :bool :string)
 (release "SDL_free" :void :pointer)
 (system-pointer "SDL_CreateSystemCursor" :pointer :int)
 (select-pointer "SDL_SetCursor" :bool :pointer)
 (free-pointer "SDL_DestroyCursor" :void :pointer)
 (register-events "SDL_RegisterEvents" :uint32 :int)
 (push-sdl "SDL_PushEvent" :bool :pointer)
 (wait-sdl "SDL_WaitEventTimeout" :bool :pointer :int)
 (poll-sdl "SDL_PollEvent" :bool :pointer))
(defun checked (value)
  (when (or (null value) (and (pointerp value) (null-pointer-p value)))
    (error "SDL3 failed. ~A" (last-error)))
  value)
(defun offscreen-p () (equal (driver) "offscreen"))
(defvar *wake-event* nil)
(defun ensure-loaded ()
  "Load the SDL shared library once, without opening a window."
  (unless (foreign-library-loaded-p 'sdl3) (use-foreign-library sdl3)))
(defun open-window (title width height &key gl hidden)
  (ensure-loaded)
  (checked (init #x20))
  (handler-case
      (progn
        (when (zerop (setf *wake-event* (register-events 1)))
          (error "Could not reserve an SDL wake event. ~A" (last-error)))
        (when gl
          ;; GLES 3.0 accepts the same GLSL ES sources as WebGL 2.
          (dolist (attribute '((20 4) (17 3) (18 0) (6 24) (7 8)))
            (checked (apply #'gl-attribute attribute))))
        (checked (create title width height (logior #x2020 (if gl 2 0) (if (or hidden (offscreen-p)) 8 0)))))
    (error (e) (quit-subsystem #x20) (error e))))
(defun close-window (window) (destroy window) (quit-subsystem #x20))
(defun size-of (fn window)
  (with-foreign-objects ((x :int) (y :int))
    (checked (funcall fn window x y))
    (values (mem-ref x :int) (mem-ref y :int))))
(defun window-size (window) (size-of #'dimensions window))
(defun pixel-size (window) (size-of #'pixels window))
(defun resize (window w h)
  (checked (set-size window w h))
  (checked (sync-window window)))
(defun ime (window &optional x y width height)
  (if x
      (with-foreign-object (rect :int 4)
        (loop for n in (list x y width height) for i from 0
              do (setf (mem-aref rect :int i) (round n)))
        (checked (input-area window rect 0))
        (checked (begin-text window)))
      (checked (end-text window))))
(defun clipboard ()
  (let ((p (checked (read-clipboard))))
    (unwind-protect (foreign-string-to-lisp p) (release p))))
(defun (setf clipboard) (text) (checked (write-clipboard text)) text)

;; SDL3 public SDL_Event layout on 64-bit Linux and macOS. Copy strings
;; immediately since SDL owns them only until the next poll.
(defun decode (e)
  (flet ((u (offset) (mem-ref e :uint32 offset))
         (f (offset) (mem-ref e :float offset)))
    (let ((type (u 0)))
      (when (eql type *wake-event*) (return-from decode '(:wake)))
      (case type
        ((#x100 #x210) '(:quit))
        ((#x204 #x206 #x207 #x20b #x214) '(:refresh))
        (#x20d '(:leave))
        (#x20f '(:blur))
        (#x20e '(:activate))
        ((#x300 #x301) (list (if (= type #x300) :key :key-up)
                             (u 24) (mem-ref e :uint16 32) (u 28) (mem-ref e :uint8 37)))
        ((#x302 #x303)
         (list (if (= type #x302) :composition :text)
               (foreign-string-to-lisp (mem-ref e :pointer 24))))
        (#x400 (list :move (f 28) (f 32)))
        ((#x401 #x402) (list (if (= type #x401) :down :up)
                             (f 28) (f 32) (mem-ref e :uint8 24)))
        (#x403 (list :wheel (f 36) (f 40) (* (if (= 1 (u 32)) -1 1) (f 28))))))))
(defun wake ()
  "Wake the SDL wait from another thread. No Lisp objects cross the queue."
  (with-foreign-object (e :uint64 16)
    (dotimes (i 16) (setf (mem-aref e :uint64 i) 0))
    (setf (mem-ref e :uint32) *wake-event*)
    (push-sdl e)))

(defun next-event (&optional (timeout 0))
  (with-foreign-object (e :uint64 16)
    (loop for wait = timeout then 0
          while (if (zerop wait) (poll-sdl e) (wait-sdl e wait))
          thereis (decode e))))
(defun push-event (window event)
  "Feed a fixture through SDL's queue. SDL copies pointer-free records."
  (destructuring-bind (kind &optional (x 0) (y 0) (v 1) (repeat 0)) event
    (with-foreign-object (e :uint64 16)
      (dotimes (i 16) (setf (mem-aref e :uint64 i) 0))
      (setf (mem-ref e :uint32) (ecase kind
                                  (:quit #x100) (:move #x400) (:down #x401) (:up #x402) (:wheel #x403)
                                  (:blur #x20f) (:key #x300) (:key-up #x301))
            (mem-ref e :uint32 16) (window-id window))
      (case kind
        ((:key :key-up)
         (setf (mem-ref e :uint32 24) x (mem-ref e :uint16 32) y
               (mem-ref e :uint32 28) (if (fourth event) v 0) (mem-ref e :uint8 37) repeat
               (mem-ref e :uint8 36) (if (eq kind :key) 1 0)))
        (:wheel (setf (mem-ref e :float 36) (float x 1f0)
                      (mem-ref e :float 40) (float y 1f0)
                      (mem-ref e :float 28) (float v 1f0)))
        (otherwise
         (setf (mem-ref e :float 28) (float x 1f0)
               (mem-ref e :float 32) (float y 1f0)
               (mem-ref e :uint8 24) v)))
      (checked (push-sdl e)))))
