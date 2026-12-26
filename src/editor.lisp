(defpackage #:lisp-graphics/editor
  (:use #:cl)
  (:documentation "One text buffer for interactive editing and line-oriented automation.")
  (:export #:buffer #:make-buffer #:text #:modified-p #:select-range #:selection
           #:replace-range #:undo #:redo #:save #:execute #:serve #:line-count
           #:line-start #:line-end #:line-index #:caret #:anchor #:edit-file
           #:can-undo-p #:can-redo-p #:open-file #:revise #:revision))
(in-package #:lisp-graphics/editor)

(defstruct (buffer (:constructor %buffer) (:conc-name nil))
  "One document with a selection, undo history and optional save callback."
  text original writer (caret 0) (anchor 0) starts past future (revision 0))

(setf (documentation 'text 'function) "Return the current string. Use REPLACE-RANGE to edit it."
      (documentation 'revision 'function) "A number that grows with every edit."
      (documentation 'anchor 'function) "Fixed character offset of the selection."
      (documentation 'caret 'function) "Moving character offset of the selection.")

(defun make-buffer (text &key writer)
  "Open TEXT. WRITER receives the new text and the last saved text, in that order.
Signal an error in WRITER to keep the buffer dirty when saving fails."
  (check-type text string)
  (%buffer :text text :original text :writer writer))

(defun modified-p (b)
  "True when the current contents differ from the last successful save."
  (not (string= (original b) (text b))))

(defun save (b)
  "Commit a successful write as the new baseline, keeping undo history."
  (unless (writer b) (error "Read-only buffer"))
  (funcall (writer b) (text b) (original b))
  (setf (original b) (text b))
  (length (text b)))

(defun index-lines (b)
  (or (starts b)
      (setf (starts b)
            (coerce (cons 0 (loop for c across (text b) for i from 1
                                  when (char= c #\Newline) collect i)) 'vector))))
(defun line-count (b)
  "Count display rows, including a caret row after a final newline."
  (length (index-lines b)))
(defun line-start (b line)
  "First character offset on zero-based display row LINE."
  (aref (index-lines b) line))
(defun line-end (b line)
  "Exclusive end of zero-based row LINE, excluding its newline."
  (if (= (1+ line) (line-count b)) (length (text b)) (1- (line-start b (1+ line)))))
(defun line-index (b pos)
  "Return the zero-based display line containing character offset POS."
  (loop with lo = 0 with hi = (line-count b) for mid = (ash (+ lo hi) -1)
        while (> (- hi lo) 1)
        do (if (> (line-start b mid) pos) (setf hi mid) (setf lo mid))
        finally (return lo)))

(defun selection (b)
  "Return the lower and upper character offsets as two values."
  (values (min (anchor b) (caret b)) (max (anchor b) (caret b))))
(defun select-range (b start end)
  "Select from START to END using zero-based character offsets, keeping direction."
  (unless (and (<= 0 start (length (text b))) (<= 0 end (length (text b))))
    (error "Outside the buffer"))
  (setf (anchor b) start (caret b) end))
(defun snapshot (b) (list (text b) (anchor b) (caret b)))
(defun restore (b entry)
  (setf (text b) (first entry) (starts b) nil)
  (incf (revision b))
  (select-range b (second entry) (third entry)))

(defun replace-range (b from to replacement)
  "Replace [FROM,TO) with REPLACEMENT in a single undo step."
  (unless (<= 0 from to (length (text b))) (error "Invalid range"))
  (check-type replacement string)
  (let ((next (make-string (+ (- (length (text b)) (- to from)) (length replacement))))
        (point (+ from (length replacement))))
    (replace next (text b) :end1 from)
    (replace next replacement :start1 from)
    (replace next (text b) :start1 point :start2 to)
    (unless (equal next (text b))
      (push (snapshot b) (past b))
      (let ((limit (min 128 (max 1 (floor 8000000 (max 1 (length next)))))))
        (when (nthcdr (1- limit) (past b)) (setf (cdr (nthcdr (1- limit) (past b))) nil)))
      (incf (revision b))
      (setf (future b) nil (starts b) nil (text b) next))
    (select-range b point point)))

(defun revise (b text)
  "Take TEXT as the saved contents. Keep the caret beside the same text, and undo."
  (let* ((old (text b)) (head (mismatch old text)) (point (caret b)))
    (when head
      (let* ((room (- (min (length old) (length text)) head))
             (tail (min room (- (length old) (or (mismatch old text :from-end t) 0))))
             (end (- (length old) tail)) (after (- (length text) tail)))
        (replace-range b head end (subseq text head after))
        (let ((point (cond ((<= point head) point) ((>= point end) (+ point (- after end))) (t after))))
          (select-range b point point))))
    (setf (original b) text)
    b))

(defun can-undo-p (b)
  "Whether the buffer has an earlier edit."
  (consp (past b)))
(defun can-redo-p (b)
  "Whether the buffer has an undone edit."
  (consp (future b)))
(defun undo (b)
  "Restore the text and selection before the latest change."
  (when (past b) (push (snapshot b) (future b)) (restore b (pop (past b)))))
(defun redo (b)
  "Reapply the last undone change, including its selection."
  (when (future b) (push (snapshot b) (past b)) (restore b (pop (future b)))))

(defun last-line (b)
  (let ((n (length (text b))))
    (if (or (zerop n) (char= (char (text b) (1- n)) #\Newline))
        (1- (line-count b)) (line-count b))))

(defun address (s i current last)
  (if (= i (length s)) (values nil i)
      (case (char s i)
        (#\. (values current (1+ i))) (#\$ (values last (1+ i)))
        (t (if (digit-char-p (char s i)) (parse-integer s :start i :junk-allowed t)
               (values nil i))))))

(defun substitute-text (line command)
  (unless (> (length command) 3) (error "Use s/old/new/ or s/old/new/g"))
  (let* ((separator (char command 1))
         (middle (position separator command :start 2))
         (end (when middle (position separator command :start (1+ middle)))))
    (unless (and end (> middle 2) (member (subseq command (1+ end)) '("" "g") :test #'equal))
      (error "Invalid literal substitution"))
    (let ((old (subseq command 2 middle)) (new (subseq command (1+ middle) end))
          (global (< (1+ end) (length command))))
      (with-output-to-string (out)
        (loop with at = 0 for found = (search old line :start2 at)
              while found do (write-string line out :start at :end found) (write-string new out)
                (setf at (+ found (length old)))
              while global finally (write-string line out :start at))))))

(defun execute (b command &key (input *standard-input*) (output *standard-output*))
  "Run one ed-style command. Addresses are 1-based, inclusive, with . and $.
Read a/i/c text through a single dot line. Literal substitution, no shell or eval.
Return :QUIT for q or Q. Errors signal conditions to Lisp callers."
  (let* ((last (last-line b)) (dot (min last (1+ (line-index b (caret b)))))
         (i 0) first end)
    (multiple-value-setq (first i) (address command i dot last))
    (when (and (< i (length command)) (char= #\, (char command i)))
      (incf i)
      (multiple-value-setq (end i) (address command i dot last))
      (setf first (or first 1) end (or end last)))
    (let* ((op (subseq command i))
           (a (or first dot)) (z (or end a)))
      (cond
        ((and (not first) (equal op "w"))
         (save b) (format output "~D~%" (length (sb-ext:string-to-octets (text b) :external-format :utf-8))))
        ((and (not first) (equal op "u")) (undo b))
        ((and (not first) (member op '("q" "Q") :test #'equal))
         (when (and (equal op "q") (modified-p b)) (error "Unsaved changes"))
         (return-from execute :quit))
        ((equal op "=") (when (> z last) (error "Invalid address")) (format output "~D~%" (if first z last)))
        (t
         (unless (<= (if (equal op "a") 0 1) a z last) (error "Invalid range"))
         (let ((start (if (zerop a) 0 (line-start b (1- a))))
               (after (if (< z (line-count b)) (line-start b z) (length (text b)))))
           (cond
             ((member op '("p" "n" "") :test #'equal)
              (loop for j from (1- a) below z do
                (when (equal op "n") (format output "~D~C" (1+ j) #\Tab))
                (write-line (text b) output :start (line-start b j) :end (line-end b j)))
              (select-range b (line-start b (1- z)) (line-start b (1- z))))
             ((equal op "d") (replace-range b start after ""))
             ((member op '("a" "c" "i") :test #'equal)
              (let* ((from (if (equal op "a") after start))
                     (body (with-output-to-string (out)
                             (loop for line = (read-line input nil) do
                               (unless line (error "Missing terminating dot"))
                               (when (equal line ".") (return))
                               (write-line (if (equal line "..") "." line) out)))))
                (when (and (plusp from) (plusp (length body))
                           (char/= (char (text b) (1- from)) #\Newline))
                  (setf body (concatenate 'string (string #\Newline) body)))
                (replace-range b from (if (equal op "c") after from) body)
                (when (plusp (length body))
                  (let ((pos (1- (caret b)))) (select-range b pos pos)))))
             ((uiop:string-prefix-p "s" op)
              (let ((changed
                      (with-output-to-string (out)
                        (loop for j from (1- a) below z do
                          (write-string (substitute-text (subseq (text b) (line-start b j) (line-end b j)) op) out)
                          (when (< (line-end b j) after) (terpri out))))))
                (when (string= changed (subseq (text b) start after)) (error "No match"))
                (replace-range b start after changed)
                (let ((pos (line-start b (1- z)))) (select-range b pos pos))))
             (t (error "Unknown command"))))))))
  :ok)

(defun serve (b &key (input *standard-input*) (output *standard-output*))
  "Process a batch, stopping on the first error. EOF never implicitly writes."
  (loop for command = (read-line input nil) while command
        do (when (eq :quit (execute b command :input input :output output)) (return))
           (finish-output output)
        finally (when (modified-p b) (error "Unsaved changes at EOF")))
  b)

(defun open-file (pathname)
  "Return a buffer at the end of an existing UTF-8 file. SAVE checks for
external changes and atomically replaces the file under a directory lock."
  (let ((path (truename pathname)))
    (labels ((read-current ()
               (let ((mode (sb-posix:stat-mode (sb-posix:lstat (namestring path)))))
                 (unless (sb-posix:s-isreg mode) (error "Expected a regular file"))
                 (values (uiop:read-file-string path :external-format :utf-8) mode)))
             (write-current (new old)
               (lisp-graphics/files:locked
                (uiop:pathname-directory-pathname path)
                (lambda ()
                  (multiple-value-bind (current mode) (read-current)
                    (unless (string= old current) (error "File changed on disk"))
                    (lisp-graphics/files:replace-file
                     path (lisp-graphics/files:octets new) :mode mode))))))
      (let ((b (make-buffer (read-current) :writer #'write-current)))
        (select-range b (length (text b)) (length (text b)))
        b))))

(defun edit-file (pathname &key (input *standard-input*) (output *standard-output*))
  "Run an ed-style batch on a single UTF-8 file, with no shell or evaluation."
  (serve (open-file pathname) :input input :output output))
