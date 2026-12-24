(defpackage #:lisp-graphics/demo
  (:use #:cl #:lisp-graphics/ui/runtime #:lisp-graphics/window/host)
  (:import-from #:lisp-graphics/ui/runtime #:app-fixture #:app-scrolls)
  (:export #:fixture #:reset-fixture #:compare-frames))
(in-package #:lisp-graphics/demo)
(defun fixture-view (app)
  (let ((data (app-value app)))
    (column
     (list
      (row (list (caption "Library" :style :heading :w 155) (gap)
                 (button "options" "Options" :menu :w 96)) :h 52 :pad 9 :bg :bar)
      (row
       (list (column
              (list (caption "SCENES" :style :section)
                    (virtual-list "scenes" 10000 36
                       (lambda (i)
                         (button (format nil "scene-~D" i) (format nil "Scene ~4,'0D" i)
                                 :choose :arg i :h 34 :w :grow
                                 :style (if (= i (getf data :selected)) :selected :item)))))
              :w (min 230 (floor (app-width app) 3)) :pad 10 :gap 8 :bg :panel)
             (column
              (list (caption "Scene details" :style :heading :h 38)
                    (caption "Name" :style :small)
                    (field "name" (getf data :name) :rename)
                    (caption "Enter to apply changes" :style :small)
                    (control :role :zone :id "pin" :drop :pin :title (or (getf data :pin) "Drag a scene here to pin it")
                             :style :selected :h 70)
                    (gap)
                    (button "details" "Inspect selection" :details :style :primary))
              :w :grow :pad 22 :gap 8))
       :h :grow))
     :w :grow :h :grow)))
(defun fixture-action (app action arg)
  (let ((data (app-value app)))
    (ecase action
      (:choose (setf (getf data :selected) arg (getf data :name) (format nil "Scene ~4,'0D" arg)))
      (:pin (when (alexandria:starts-with-subseq "scene-" arg) (setf (getf data :pin) arg)))
      (:rename (setf (getf data :name) arg))
      (:menu (menu app "options" (list (button "light" "Light appearance" :light)
                                       (button "dark" "Dark appearance" :dark))))
      ((:dark :light) (setf (app-theme app) (theme action)) (dialog app nil nil 0 0))
      (:details
       (dialog app "details"
               (lambda (a) (declare (ignore a))
                 (column (list (caption (getf data :name) :style :heading :h 38)
                               (caption (or (getf data :pin) "No pinned scene") :style :small)
                               (button "close" "Done" :close :style :primary))
                         :bg :bar :pad 18 :gap 10 :w :grow :h :grow)) 320 152))
      (:close (dialog app nil nil 0 0)))))
(defun fresh-values () (list :selected 0 :name "Scene 0000" :pin nil))
(defun fixture ()
  "Create the Library demo with a virtual list, text input, drag target and theme menu."
  (make-app :title "Library  /  LGE" :width 800 :height 520 :fixture t
            :value (fresh-values) :view #'fixture-view :handler #'fixture-action))
(defun reset-fixture (app)
  (assert (app-fixture app))
  (dialog app nil nil 0 0)
  (clrhash (app-scrolls app))
  (setf (app-value app) (fresh-values) (app-inspect app) nil (app-inspecting app) nil
        (app-theme app) (theme) (app-mx app) 0 (app-my app) 0)
  (inject app '(:resize 800 520)))
(defun compare-frames (before after)
  "Report controls added, removed or changed, keyed by stable ID."
  (loop for id in (remove-duplicates (mapcar (lambda (e) (getf e :id)) (append before after)) :test #'equal)
        for key = (lambda (x) (getf x :id))
        unless (equal (find id before :test #'equal :key key) (find id after :test #'equal :key key))
          collect id))
