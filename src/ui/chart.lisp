(in-package #:lisp-graphics/ui)

(defun chart-number (value)
  (if (= (round value) value) (princ-to-string (round value))
      (string-right-trim "." (string-right-trim "0" (format nil "~,3F" value)))))

(defun draw-series (labels data title kind)
  (multiple-value-bind (width height) (drawing-size)
    (let* ((surface p:*surface*) (count (length labels)) (top 9)
           (bottom (- height 25)) (low 0) (high 0) (right (- width 9))
           (foreground (ink :text)) (muted (ink :subtle)) (rule (ink :edge)))
      (p:with-clip (surface 0 0 width height)
        (when title
          (p:text surface title 0 0 foreground :size 16 :face "Sans Bold")
          (incf top 25))
        (let ((x 0))
          (loop for (name points color) in data for span = (+ 32 (p:extent surface name 12)) do
            (when (and (plusp x) (> (+ x span) width)) (setf x 0) (incf top 19))
            (p:rect surface x top 10 10 (ink color) 2)
            (p:text surface name (+ x 15) (- top 3) muted :size 12)
            (incf x span)
            (loop for n across points when n do (setf low (min low n) high (max high n)))))
        (incf top 25)
        (when (= low high) (incf high))
        (when (zerop count)
          (p:text surface "No data" 0 top muted :size 13)
          (return-from draw-series nil))
        (let* ((ticks (if (> (- bottom top) 130) 4 2))
               (step (/ (- high low) ticks))
               (marks (loop for i from 0 to ticks collect (chart-number (+ low (* i step)))))
               (left (+ 10 (loop for value in marks maximize (p:extent surface value 11))))
               (cell (/ (- right left) count))
               (bar (/ (* .72 cell) (length data))))
          (when (or (<= right left) (< (- bottom top) 36)) (return-from draw-series nil))
          (flet ((x (i) (+ left (* (+ i .5) cell)))
                 (y (n) (- bottom (* (- bottom top) (/ (- n low) (- high low))))))
            (loop for value in marks for i from 0 for y = (y (+ low (* step i))) do
              (p:line surface left y right y rule)
              (p:text surface value (- left 8 (p:extent surface value 11)) (- y 7) muted :size 11))
            (p:line surface left (y 0) right (y 0) muted 1)
            (loop with edge = left for label across labels for i from 0 for w = (p:extent surface label 11)
                  for x = (max left (min (- width w) (- (x i) (/ w 2)))) when (>= x edge) do
              (p:text surface label x (+ bottom 5) muted :size 11)
              (setf edge (+ x w 8)))
            (loop for (nil points color) in data for j from 0 for rgb = (ink color) do
              (loop with previous = nil for n across points for i from 0 for x = (x i) do
                (when n
                  (ecase kind
                    (:bar (p:rect surface (+ (- x (* cell .36)) (* j bar)) (min (y n) (y 0))
                                  (* bar .94) (abs (- (y n) (y 0))) rgb))
                    (:line
                     (when previous (p:line surface (- x cell) (y previous) x (y n) rgb 2))
                     (when (> cell 8) (p:circle surface x (y n) 3 rgb)))))
                (setf previous n)))))))))

(defun chart (labels series &key id title (kind :line) (width :grow) (height 240) accessible-name class style stylesheet)
  "A :LINE or grouped :BAR chart. LABELS are category strings. Each series is
(NAME VALUES [COLOR]) with a real number or NIL for a gap at each label.
COLOR can be a theme keyword or RGB integer. The accessible name defaults to
a text equivalent including the values."
  (check-type kind (member :line :bar))
  (unless series (error "Provide at least one chart series."))
  (unless (every #'stringp labels) (error "Use strings for chart labels."))
  (let* ((labels (coerce labels 'vector))
         (rows (loop for (name points color) in series for i from 0
                     do (unless (and (stringp name) (= (length points) (length labels))
                                     (every (lambda (x) (or (null x) (realp x))) points))
                          (error "Series ~S needs a name and one number or NIL per label." name))
                     collect (list name (coerce points 'vector)
                                   (or color (nth (mod i 4) '(:accent :link :warn :text)))))))
    (surface (lambda () (draw-series labels rows title kind)) :width width :height height :id id
             :class class :style style :stylesheet stylesheet
             :accessible-name
             (or accessible-name
                 (with-output-to-string (out)
                   (write-string (or title "Chart") out)
                   (loop for (name values) in rows do
                     (format out ". ~A" name)
                     (loop for x across labels for n across values
                           do (format out ", ~A ~A" x (if n (chart-number n) "missing")))))))))

(defgeneric write-pdf (backend path pages width height margin)
  (:method (backend path pages width height margin)
    (declare (ignore backend path pages width height margin))
    (error "Load LISP-GRAPHICS/WINDOW for PDF output.")))

(defun print-pdf (file pages &key (width 595) (height 842) (margin 36))
  "Write one widget tree or a list of trees as a PDF. Dimensions and margins
are in points. Use fresh trees with an explicit page break between list items.
Returns FILE after all pages have rendered. Requires LISP-GRAPHICS/WINDOW."
  (unless (and pages (plusp width) (plusp height) (<= 0 margin) (< (* 2 margin) (min width height)))
    (error "Supply pages and a positive printable area."))
  (write-pdf :cairo (pathname file) (if (listp pages) pages (list pages)) width height margin)
  file)

(defun print-document (pages &key printer (copies 1) (width 595) (height 842) (margin 36) submit)
  "Print widget pages using the local lp command, optionally choosing PRINTER.
To use another spooler, SUBMIT takes a temporary PDF pathname, printer and copy
count. The file exists only for that call. Returns the spooler's result."
  (check-type copies (integer 1 *))
  (when printer (check-type printer string))
  (uiop:with-temporary-file (:pathname file :type "pdf" :stream out)
    (close out)
    (print-pdf file pages :width width :height height :margin margin)
    (if submit (funcall submit file printer copies)
        (uiop:run-program (append (list "lp" "-n" (princ-to-string copies))
                                  (when printer (list "-d" printer)) (list (uiop:native-namestring file)))
                          :output :string :error-output :output))))
