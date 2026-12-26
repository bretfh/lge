(in-package #:lisp-graphics/studio/native)

(defun studio-text (text &optional (class "body") (width :grow) (height 24))
  (ui:label text :class class :width width :height height))
(defun studio-rule () (ui:row nil :class "rule" :height 1))
(defun studio-space (w) (ui:row nil :width w :height 1))
(defun studio-heading (text &optional trailing)
  (ui:row (list (studio-text text "strong") trailing) :align :center :height 34 :gap 6))

(defun studio-section (text &optional detail)
  (ui:row (list (studio-text text "strong" nil 32)
                (ui:row nil :class "rule" :height 1 :width :grow)
                (when detail (studio-text detail "tiny subtle" nil 32)))
          :align :center :height 34 :gap 10 :width :grow))

(defun studio-chip (color &optional (size 24))
  (ui:row nil :width size :height size :class "swatch"
          :style (list :background-color (title "#~6,'0X" color) :border-width 1 :border-color :edge)))

(defun studio-scroll (id items)
  (ui:box (remove nil items) :id id :height :grow :width :grow
          :style '(:overflow "scroll" :gap "6px" :padding "0 12px 0 0" :flex-direction "column")))

(defun studio-copy (text)
  (ui:label text :class "body subtle" :width :grow :height nil :style '(:white-space :normal)))

;; Icons use the same logical pixel coordinates as the rest of the editor.
(defun studio-icon (kind &optional (color :subtle) (size 18))
  (ui:surface
   (lambda ()
     (let ((s p:*surface*) (color (ui:ink (or color :accent))))
       (flet ((stroke (&rest pts)
                (p:path s (loop for (x y) on pts by #'cddr for i from 0
                                collect (list (if (zerop i) :move :line) x y))
                        :stroke color :weight 1.6))
              (dot (x y r) (p:circle s x y r color)))
         (case kind
           (:left (stroke 2 3 18 3 18 17 2 17 2 3) (stroke 7 3 7 17))
           (:right-panel (stroke 2 3 18 3 18 17 2 17 2 3) (stroke 13 3 13 17))
           (:eye (stroke 1 10 5 6 10 5 15 6 19 10 15 14 10 15 5 14 1 10) (dot 10 10 2.8))
           (:hidden (stroke 1 8 5 12 10 13 15 12 19 8) (stroke 3 16 17 2))
           (:logo
            (p:path s '((:move 1 6) (:line 10 1) (:line 19 6) (:line 10 11) (:close)) :fill (ui:ink :link))
            (p:path s '((:move 1 8) (:line 9 12.5) (:line 9 19) (:line 1 14.5) (:close)) :fill (ui:ink :violet))
            (p:path s '((:move 11 12.5) (:line 19 8) (:line 19 14.5) (:line 11 19) (:close)) :fill (ui:ink :accent)))
           (:interface (stroke 2 3 18 3 18 17 2 17 2 3) (stroke 2 8 18 8) (stroke 7 8 7 17))
           (:art (stroke 3 13 13 3 17 7 7 17 2 18 3 13 7 17) (stroke 10 6 14 10))
           (:audio (stroke 2 8 2 12) (stroke 6 5 6 15) (stroke 10 2 10 18) (stroke 14 6 14 14) (stroke 18 8 18 12))
           (:code (stroke 6 5 1 10 6 15) (stroke 14 5 19 10 14 15) (stroke 12 2 8 18))
           (:cube (stroke 2 6 10 2 18 6 18 14 10 18 2 14 2 6 10 10 18 6) (stroke 10 10 10 18))
           (:scene (stroke 1 6 10 1 19 6 10 11 1 6) (stroke 1 10 10 15 19 10) (stroke 1 14 10 19 19 14))
           (:group (stroke 2 16 2 4 8 4 10 6 18 6 18 16 2 16))
           (:player (dot 10 6 3.4) (stroke 3 18 3 15 6 12 14 12 17 15 17 18))
           (:gate (stroke 2 18 2 4 18 4 18 18) (stroke 6 18 6 8 14 8 14 18) (stroke 1 4 19 4))
           (:switch (stroke 2 9 10 5 18 9 10 13 2 9) (stroke 2 13 10 17 18 13))
           (:counter (stroke 4 8 4 17) (stroke 10 3 10 17) (stroke 16 11 16 17))
           (:select (stroke 3 2 17 9 11 11 8 17 3 2))
           (:move (stroke 1 10 19 10) (stroke 10 1 10 19) (stroke 5 6 1 10 5 14)
                  (stroke 15 6 19 10 15 14) (stroke 6 5 10 1 14 5) (stroke 6 15 10 19 14 15))
           (:rotate (p:path s '((:move 3 9) (:curve 3 0 17 0 17 10) (:curve 17 18 7 20 4 14))
                            :stroke color :weight 1.7) (stroke 2 4 3 9 8 8))
           (:snap (loop for i in '(3 10 17) do (loop for j in '(3 10 17) do (dot i j 1.5))))
           (:focus (stroke 2 8 2 2 8 2) (stroke 12 2 18 2 18 8) (stroke 2 12 2 18 8 18) (stroke 12 18 18 18 18 12))
           (:play (p:path s '((:move 5 2) (:line 18 10) (:line 5 18) (:close)) :fill color))
           (:stop (p:rect s 3 3 14 14 color 2))
           (:search (p:rect s 2 2 12 12 color 6 1.8) (stroke 12 12 18 18))
           (:right (stroke 7 4 13 10 7 16))
           (:back (stroke 9 4 3 10 9 16) (stroke 3 10 17 10))
           (:down (stroke 4 7 10 13 16 7))
           (:dot (dot 10 10 4))))))
   :width size :height size :columns 20 :rows 20))

(defun studio-kind (n)
  (or (second (assoc (kind n) '(("Group" :group) ("Player" :player) ("Gate" :gate)
                                ("Switch" :switch) ("Counter" :counter)) :test #'equal)) :cube))
(defun studio-symbol (n &optional (size 17))
  (let ((icon (if (field n "source") (if (equal (kind n) "Gate") :gate :cube) (studio-kind n))))
    (studio-icon icon (case icon (:player :success) (:gate :violet) (:switch :warn)
                         (:counter :accent) (:group :subtle) (t (if (field n "source") :violet :subtle))) size)))

(defun studio-button (id label action value width &key icon (ink :subtle) (class "flat") (style :quiet) (height 32))
  (ui:button (if icon
                 (ui:row (list (studio-icon icon ink 16)
                               (studio-text label (if (member icon '(:play :stop)) "strong" "body") nil))
                         :height height :gap 5 :align :center :justify :center)
                 label)
             :id id :accessible-name label :on-activate action :value value
             :width width :height height :class class :style style))
