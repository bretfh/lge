(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/asset
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:blob #:lisp-graphics/wire/blob)
                    (#:bulk #:lisp-graphics/gl/bulk)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:tex #:lisp-graphics/gl/texture)
                    (#:snd #:lisp-graphics/audio/sound)
                    (#:asset #:lisp-graphics/serve/asset)))
(in-package #:lisp-graphics/test/asset)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun refused (thunk)
  (handler-case (progn (funcall thunk) nil)
    (error () t)))

(defun octets (n &optional (from 0))
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (mod (+ i from) 256)))))

(defun heard (thunk &optional (as :asset-probe))
  "Every (kind . name) a registry listener hears while THUNK runs, in order."
  (let ((log (d:box '())))
    (registry:watch as
                    (lambda (kind name)
                      (d:swap! log (lambda (all) (cons (cons kind name) all)))))
    (unwind-protect (funcall thunk)
      (registry:unwatch as))
    (reverse (d:held log))))

(defun status-of (answer)
  (and (consp answer) (first answer)))

(defun body-of (answer)
  (and (consp answer) (third answer)))

(defun header-of (answer key)
  (getf (second answer) key))

(asset:forget "probe")

(check "an asset answers a URL naming it and holding its hash"
       (let ((url (asset:asset "probe" (octets 32))))
         (and (stringp url)
              (eql 0 (search "/asset/probe/" url))
              (search (asset:hash (asset:named "probe")) url)
              (string= url (asset:url-of "probe")))))

(check "the hash is over the octets and nothing else"
       (string= (asset:hash-of (octets 32)) (asset:hash-of (octets 32))))

(check "different octets hash differently"
       (string/= (asset:hash-of (octets 32)) (asset:hash-of (octets 32 1))))

(check "the octets come back as they went in"
       (equalp (octets 32) (asset:octets-of "probe")))

(check "a name that was never registered has no url and no octets"
       (and (null (asset:url-of "probe-nonesuch"))
            (null (asset:octets-of "probe-nonesuch"))
            (null (asset:named "probe-nonesuch"))))

(check "an asset that is not octets is refused, and registers nothing"
       (and (refused (lambda () (asset:asset "probe-bad" (vector 1 2 3))))
            (refused (lambda () (asset:asset "probe-bad" "not octets")))
            (refused (lambda () (asset:asset 7 (octets 4))))
            (null (asset:named "probe-bad"))))

(defvar *first-url* (asset:url-of "probe"))

(check "re-registering different octets answers a different url"
       (let ((again (asset:asset "probe" (octets 32 7))))
         (and (string/= *first-url* again)
              (string= again (asset:url-of "probe"))
              (equalp (octets 32 7) (asset:octets-of "probe")))))

(check "re-registering the same octets answers the same url"
       (string= (asset:url-of "probe") (asset:asset "probe" (octets 32 7))))

(check "the old url still serves the octets it always did"
       (let ((answer (asset:route '() *first-url*)))
         (and (eql 200 (status-of answer))
              (equalp (octets 32) (body-of answer)))))

(check "a served asset says it is immutable and how long it is"
       (let ((answer (asset:route '() (asset:url-of "probe"))))
         (and (eql 200 (status-of answer))
              (eql 32 (header-of answer :content-length))
              (search "immutable" (header-of answer :cache-control))
              (string= "application/octet-stream"
                       (header-of answer :content-type)))))

(check "a content type travels"
       (let ((url (asset:asset "probe-typed" (octets 8) :type "image/png")))
         (string= "image/png"
                  (header-of (asset:route '() url) :content-type))))

(check "the route declines a path that is not an asset"
       (and (null (asset:route '() "/"))
            (null (asset:route '() "/client.js"))
            (null (asset:route '() "/slynk"))
            (null (asset:route '() "/assets/probe/0"))
            (null (asset:route '() "/asse"))))

(check "an unknown hash under a known name is a 404 and not a decline"
       (let ((answer (asset:route '() "/asset/probe/0000000000000000")))
         (and (eql 404 (status-of answer)))))

(check "a name nobody registered is a 404 too"
       (eql 404 (status-of (asset:route '() "/asset/nobody/0000000000000000"))))

(check "forgetting takes the current url and every older one with it"
       (let ((current (asset:url-of "probe")))
         (asset:forget "probe")
         (and (null (asset:url-of "probe"))
              (null (asset:named "probe"))
              (eql 404 (status-of (asset:route '() current)))
              (eql 404 (status-of (asset:route '() *first-url*))))))

(check "forgetting one asset leaves another alone"
       (eql 200 (status-of (asset:route '() (asset:url-of "probe-typed")))))

(check "the registry is told when an asset is declared"
       (equal '((:asset . "probe-heard"))
              (heard (lambda () (asset:asset "probe-heard" (octets 16))))))

(check "the registry is told when an asset is forgotten"
       (equal '((:asset . "probe-heard"))
              (heard (lambda () (asset:forget "probe-heard")))))

(check "forgetting a name nobody registered says nothing"
       (null (heard (lambda () (asset:forget "probe-never-was")))))

(check "an asset that is refused says nothing"
       (null (heard (lambda () (refused (lambda ()
                                          (asset:asset "probe-bad"
                                                       (vector 1 2))))))))

(check "serve takes the route by name and unserve gives it back"
       (let ((before (length (sock:routes))))
         (asset:serve)
         (let ((during (length (sock:routes))))
           (asset:serve)
           (let ((twice (length (sock:routes))))
             (asset:unserve)
             (and (= (1+ before) during)
                  (= during twice)
                  (= before (length (sock:routes))))))))

(check "serve-bytes hands clack a specialised vector whatever it was given"
       (let ((answer (sock:serve-bytes (vector 1 2 3) "application/octet-stream")))
         (and (eql 200 (status-of answer))
              (typep (body-of answer) '(simple-array (unsigned-byte 8) (*)))
              (eql 3 (header-of answer :content-length)))))

(check "the threshold is one number and it is over sixty kilobytes"
       (and (integerp bulk:*limit*)
            (bulk:largep (1+ bulk:*limit*))
            (not (bulk:largep bulk:*limit*))))

(defun chain (width height &optional (layers 1))
  (loop :for level :below (tex:full-chain width height)
        :collect (octets (tex:level-bytes width height layers :rgba8 level))))

(tex:forget "asset-small")
(tex:deftexture "asset-small"
  :kind :2d :width 8 :height 8 :levels (chain 8 8))

(check "a small picture rides the socket exactly as it did"
       (let ((f (tex:frame "asset-small")))
         (and (null (frame:read-of "texture" "url" f))
              (every #'stringp
                     (coerce (frame:read-of "texture" "levels" f) 'list)))))

(check "a small picture registers no asset"
       (null (asset:named "texture/asset-small")))

(tex:forget "asset-big")
(tex:deftexture "asset-big"
  :kind :2d-array :width 64 :height 64 :layers 8 :levels (chain 64 64 8))

(check "a large picture carries a url where its levels were"
       (let ((f (tex:frame "asset-big")))
         (and (stringp (frame:read-of "texture" "url" f))
              (string= (frame:read-of "texture" "url" f)
                       (asset:url-of "texture/asset-big")))))

(check "its levels are one octet count each, coarsest last, and they add up"
       (let* ((f (tex:frame "asset-big"))
              (counts (coerce (frame:read-of "texture" "levels" f) 'list)))
         (and (= (tex:full-chain 64 64) (length counts))
              (every #'integerp counts)
              (= (* 64 64 8 4) (first counts))
              (= (reduce #'+ counts)
                 (length (asset:octets-of "texture/asset-big"))))))

(check "the body is the levels, in order, and nothing else"
       (let ((body (asset:octets-of "texture/asset-big"))
             (levels (tex:levels (tex:named "asset-big")))
             (at 0))
         (every (lambda (level)
                  (let ((was at))
                    (setf at (+ at (length level)))
                    (equalp level (subseq body was at))))
                levels)))

(check "redeclaring a large picture mints a new url and keeps the old body"
       (let ((was (asset:url-of "texture/asset-big")))
         (tex:deftexture "asset-big"
           :kind :2d-array :width 64 :height 64 :layers 8
           :levels (mapcar (lambda (level)
                             (let ((copy (copy-seq level)))
                               (setf (aref copy 0) 42)
                               copy))
                           (chain 64 64 8)))
         (and (string/= was (asset:url-of "texture/asset-big"))
              (eql 200 (status-of (asset:route '() was)))
              (eql 200 (status-of (asset:route
                                   '() (asset:url-of "texture/asset-big")))))))

(check "forgetting the picture retires its asset while delivered URLs remain fetchable"
       (let ((was (asset:url-of "texture/asset-big")))
         (tex:forget "asset-big")
         (and (null (asset:url-of "texture/asset-big"))
              (eql 200 (status-of (asset:route '() was))))))

(layout:deflayout "asset-verts" (pos 3 :f32))

(defun quads (n)
  "N unrelated triangles as a vertex blob and an index blob."
  (values (octets (* n 3 12))
          (let ((out (make-array (* n 3) :element-type '(unsigned-byte 32))))
            (dotimes (i (* n 3) out) (setf (aref out i) i)))))

(multiple-value-bind (verts indices) (quads 4)
  (geometry:defmesh "asset-small-mesh"
    :layout "asset-verts" :verts verts :indices indices
    :bounds (list -1.0 -1.0 -1.0 1.0 1.0 1.0)))

(check "a small mesh rides the socket exactly as it did"
       (let ((f (geometry:frame "asset-small-mesh")))
         (and (null (frame:read-of "mesh" "url" f))
              (stringp (frame:read-of "mesh" "verts"
                                (com.inuoe.jzon:parse (com.inuoe.jzon:stringify f))))
              (null (asset:named "mesh/asset-small-mesh")))))

(multiple-value-bind (verts indices) (quads 3000)
  (geometry:defmesh "asset-big-mesh"
    :layout "asset-verts" :verts verts :indices indices
    :bounds (list -1.0 -1.0 -1.0 1.0 1.0 1.0)))

(check "a large mesh carries a url and neither blob"
       (let ((f (geometry:frame "asset-big-mesh")))
         (and (stringp (frame:read-of "mesh" "url" f))
              (null (frame:read-of "mesh" "verts" f))
              (null (frame:read-of "mesh" "indices" f))
              (string= (frame:read-of "mesh" "url" f)
                       (asset:url-of "mesh/asset-big-mesh")))))

(check "the body is the indices and then the vertices, split where TRIS says"
       (let* ((f (geometry:frame "asset-big-mesh"))
              (tris (frame:read-of "mesh" "tris" f))
              (body (asset:octets-of "mesh/asset-big-mesh"))
              (m (geometry:named "asset-big-mesh")))
         (and (= 3000 tris)
              (= (+ (* 12 tris) (length (geometry:verts m))) (length body))
              (equalp (geometry:verts m) (subseq body (* 12 tris)))
              (= 0 (aref body 0))
              (= 1 (aref body 4)))))

(check "forgetting the mesh retires its asset while delivered URLs remain fetchable"
       (let ((was (asset:url-of "mesh/asset-big-mesh")))
         (geometry:forget "asset-big-mesh")
         (and (null (asset:url-of "mesh/asset-big-mesh"))
              (eql 200 (status-of (asset:route '() was))))))

(check "a declared sound's clip answers over the asset route"
       (progn
         (snd:forget "asset-chime")
         (snd:defsound "asset-chime" :clips (list (octets 40 3) (octets 40 9))
                       :mime "audio/wav")
         (let* ((urls (snd:urls (snd:named "asset-chime")))
                (answers (mapcar (lambda (u) (asset:route '() u)) urls)))
           (and (= 2 (length urls))
                (every (lambda (a) (eql 200 (status-of a))) answers)
                (equalp (octets 40 3) (body-of (first answers)))
                (string= "audio/wav" (header-of (first answers) :content-type))))))

(check "a clip is served whatever its size, because a sound has no other way"
       (progn
         (snd:forget "asset-blip")
         (snd:defsound "asset-blip" :clips (list (octets 4 1)))
         (let ((url (first (snd:urls (snd:named "asset-blip")))))
           (and (stringp url)
                (not (bulk:largep 4))
                (eql 200 (status-of (asset:route '() url)))))))

(check "forgetting a sound preserves queued clip downloads for the grace period"
       (let ((urls (snd:urls (snd:named "asset-chime"))))
         (snd:forget "asset-chime")
         (every (lambda (u) (eql 200 (status-of (asset:route '() u)))) urls)))

(check "a mesh and a texture of one name do not take each other's octets"
       (progn (asset:asset "mesh/twin" (octets 4))
              (asset:asset "texture/twin" (octets 4))
              (asset:forget "mesh/twin")
              (and (null (asset:url-of "mesh/twin"))
                   (eql 200 (status-of (asset:route
                                        '() (asset:url-of "texture/twin")))))))

(dolist (name '("probe" "probe-typed" "probe-heard" "texture/twin"))
  (asset:forget name))
(tex:forget "asset-small")
(geometry:forget "asset-small-mesh")

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
