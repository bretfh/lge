(require :asdf)
(asdf:load-system :lisp-graphics/gpu)
(in-package #:lisp-graphics/gpu)
(sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
  (let* ((w (lisp-graphics/sdl:open-window "Depth test" 256 128)) (d (open-device w))
         (mesh nil) (pipeline nil))
    (unwind-protect
         (progn
           (setf pipeline
                 (build-pipeline d "#version 450
layout(location=0) in vec2 point;
layout(location=1) in vec2 offset;
layout(location=2) in vec3 rgb;
layout(location=0) out vec3 color;
void main() { color=rgb; gl_Position=vec4(point.x+offset.x,point.y,offset.y,1); }"
                                 "#version 450
layout(location=0) in vec3 color;
layout(location=0) out vec4 pixel;
void main(){ pixel=vec4(color,1); }" '(2) :instances '(2 3)))
           (with-foreign-object (p :uint32 (* 256 128))
             (dotimes (i (* 256 128)) (setf (mem-aref p :uint32 i) #xff123456))
             (present d 256 128 p
                      :render (lambda (d cmd)
                                (setf mesh (mesh d cmd pipeline
                                                 #(-.4 -.7 .4 -.7 0.0 .7) #(0 1 2)
                                                 #(-.5 .2 1.0 0.0 0.0  -.5 .8 0.0 0.0 1.0  .5 .6 0.0 1.0 0.0)))
                                (draw d cmd (list mesh) '(0 0 256 128)))
                      :capture (lambda (ptr w h)
                                 (assert (= (mem-ref ptr :uint32) #xff123456))
                                 (assert (= (mem-aref ptr :uint32 (+ (* 64 w) 64)) #xffff0000))
                                 (assert (= (mem-aref ptr :uint32 (+ (* 64 w) 192)) #xff00ff00))
                                 (format t "PASS ~A ~Dx~D indexed instances, depth and framebuffer~%"
                                         (driver d) w h)))))
      (when mesh (release-mesh d mesh))
      (when pipeline (release-pipeline d pipeline))
      (close-device d) (lisp-graphics/sdl:close-window w))))
