;;; Build-time inputs for the saved Studio image. No compiler, source tree,
;;; Guix profile or installed Miser is consulted during a packaged export.
(in-package #:lisp-graphics/studio/native)
(host:define-alien-routine "memfd_create" host:int (name host:c-string) (flags host:unsigned-int))

(defun kit-bytes (file) (alexandria:read-file-into-byte-vector file))
(defparameter *baker-vm*
  (kit-bytes (if *portable* "output/lisp-distribution/kit/vm-linux"
                 "output/miser/toolchain/build/miser-vm")))
(defparameter *baker-world* (kit-bytes "output/miser/toolchain/build/subsets/lge.mir"))
(defparameter *players*
  (loop for suffix in (if *portable* '("-linux-x86_64") '("-guix" "-linux-x86_64"))
        collect (cons suffix (kit-bytes (concatenate 'string
                  "output/lisp-distribution/kit/player" suffix)))))
(defun source-text (&rest files)
  (with-output-to-string (s)
    (dolist (file files) (write-line (uiop:read-file-string file) s))))
(defparameter *game-prelude*
  (source-text "native/reader.lisp" "src/shared/scalar.lisp" "src/shared/rnd.lisp"
               "src/client/sprite.lisp" "native/offline/runtime.lisp" "native/studio/canvas-api.lisp"))
(defparameter *game-end* (source-text "native/studio/canvas-image.lisp" "native/save.lisp"))
(defparameter *player-credits*
  (format nil "Miser~%~A~%SDL~%~A" (uiop:read-file-string "output/miser/toolchain/LICENSE")
          (uiop:read-file-string "output/miser/offline/sdl-source-tree/LICENSE.txt")))

(defun with-baker-file (bytes function)
  (let ((fd (memfd-create "lge-miser" 1)))
    (when (minusp fd) (error "Cannot create an in-memory Miser tool"))
    (with-open-stream (s (sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8) :auto-close t))
      (write-sequence bytes s)
      (finish-output s)
      (funcall function (format nil "/proc/~D/fd/~D" (sb-posix:getpid) fd)))))

(defun strip-game (doc build)
  (let ((script (merge-pathnames "image.lisp" build)))
    (with-open-file (s script :direction :output :if-exists :error :external-format :utf-8)
      (write-string *game-prelude* s)
      (let ((*print-pretty* nil) (*print-length* nil) (*print-level* nil))
        (loop for key in '("*sheet*" "*stages*" "*settings*" "*effects*") for v in (canvas-values doc)
              do (format s "(setf ~A '~S)~%" key v)))
      (loop for script across (canvas-list doc "scripts") do (write-line (field script "source") s))
      (write-string *game-end* s)
      (write-line "(save-embedded \"game\" #'lisp-graphics/offline:dispatch)" s))
    (with-baker-file
     *baker-vm*
     (lambda (vm)
       (with-baker-file
        *baker-world*
        (lambda (world)
          (uiop:run-program (list vm "--control-stack-size" "16" world "image.lisp")
                            :directory build :output :interactive :error-output :interactive)))))
    (kit-bytes (merge-pathnames "game.mir" build))))

(defun rgba-word (s)
  (let ((v (parse-integer s :start 1 :radix 16)))
    (+ #xff000000 (ash (logand v 255) 16) (logand v #xff00) (ash v -16))))
(defun write-word (s n &optional (bytes 4))
  (dotimes (i bytes) (write-byte (ldb (byte 8 (* 8 i)) n) s)))
(defun pad-to (s n)
  (loop repeat (mod (- (file-position s)) n) do (write-byte 0 s)))
(defun write-label (s text)
  (let ((v (lisp-graphics/studio/objects:octets text)))
    (write-word s (* 4 (ceiling (1+ (length v)) 4)))
    (write-sequence v s) (write-byte 0 s) (pad-to s 4)))

;; Layout and limits are shared with native/canvas/bundle.h. The audio
;; and pixel bytes live outside the VM heap, so stripping stays inexpensive.
(defun write-assets (s title doc board)
  (let ((sprites (canvas-list doc "sprites")) (tracks (field doc "tracks")))
    (write-label s title) (write-label s *player-credits*)
    (write-word s (length sprites)) (write-word s (length tracks))
    (loop for a across sprites for frames = (field a "frames") for rows = (aref frames 0)
          for palette = (map 'vector #'rgba-word (field a "palette")) do
      (dolist (n (list (length (aref rows 0)) (length rows) (length frames) (field a "fps")))
        (write-word s n))
      (loop for frame across frames do
        (loop for row across frame do
          (loop for ch across row do
            (write-word s (if (char= ch #\.) 0 (aref palette (digit-char-p ch 36))))))))
    (loop for song across tracks for parts = (field song "parts")
          for pcm = (cue-audio song board) do
      (write-word s (field song "bpm")) (write-word s (length parts))
      (loop for p across parts do
        (write-word s (field p "voice")) (write-word s (field p "gain"))
        (loop for n across (field p "notes") do (write-word s n)))
      (write-word s (truncate (length pcm) 4))
      (when pcm (write-sequence pcm s)))))

(defun assemble-player (path player image title doc board)
  (with-open-file (s path :direction :output :if-exists :error :element-type '(unsigned-byte 8))
    (write-sequence player s) (pad-to s 4096)
    (let ((start (file-position s)))
      (write-sequence image s) (pad-to s 4)
      (let ((assets (file-position s)))
        (write-assets s title doc board)
        (write-word s start 8) (write-word s assets 8)
        (write-sequence (lisp-graphics/studio/objects:octets "LGECAN01") s)))
    (finish-output s)
    (sb-posix:fchmod (sys:fd-stream-fd s) #o755)
    (format t "~&Built ~A (~D bytes, Miser image ~D)~%" path (file-position s) (length image))))

(defun bake-canvas (project board destination name)
  (let* ((out (uiop:ensure-directory-pathname destination))
         (build (ensure-directories-exist (merge-pathnames "build/" out)))
         (doc (checked-workshop (json:parse (uiop:read-file-string board))))
         (title (label-of (load-project project)))
         (stem (export-name name)))
    (assert (plusp (length (canvas-list doc "scripts"))) () "Save game code before exporting")
    (let ((image (strip-game doc build)))
      (loop for (suffix . player) in *players* do
        (assemble-player (merge-pathnames (concatenate 'string stem suffix) out)
                         player image title doc board)))))
