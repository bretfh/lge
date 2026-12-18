(defpackage #:lge2/studio/reference
  (:use #:cl)
  (:documentation "Read-only search of exported Lisp documentation in the running engine.")
  (:export #:dialog #:results))
(in-package #:lge2/studio/reference)

(defun public-name (package)
  (cond ((eq package (find-package :lge2/scene)) "lge2/scene")
        ((eq package (find-package :lge2/studio)) "lge2/studio")
        (t (string-downcase (package-name package)))))

(defun signature (sym)
  (handler-case
      (let ((*package* (symbol-package sym)) (*print-case* :downcase)
            (*print-level* 4) (*print-length* 30) (*print-pretty* nil))
        (format nil "(~A~{ ~S~})" (string-downcase (symbol-name sym))
                (sb-introspect:function-lambda-list sym)))
    (error () nil)))

(defun operation-help (entry)
  (with-output-to-string (s)
    (format s "~A~%~%Version ~D    Effect  ~A~%" (gethash "help" entry)
            (gethash "version" entry) (gethash "effect" entry))
    (loop for port across (gethash "inputs" entry) do
      (format s "~%~A    ~A~A" (gethash "name" port) (gethash "type" port)
              (if (zerop (gethash "required" port)) " (optional)" "")))
    (format s "~%~%Example inputs~%~A~%~%Use lge2/studio/core:make-request with a draft, scene ID, node ID and input object."
            (com.inuoe.jzon:stringify (gethash "example" entry)))))

(defun entries (query)
  (let ((words (uiop:split-string query :separator '(#\Space #\Tab)))
        (found nil))
    (flet ((consider (object type label name short)
             (let ((doc (if type (documentation object type) (operation-help object))))
               (when (and doc (every (lambda (word)
                                       (or (search word name :test #'char-equal)
                                           (search word doc :test #'char-equal)))
                                     words))
                 (push (list (cond ((or (string-equal query name) (string-equal query short)) 0)
                                   ((search query name :test #'char-equal) 1)
                                   (t 2))
                             name label object doc)
                       found)))))
      (loop for op across (lge2/studio/core:operations) for id = (gethash "id" op)
            do (consider op nil "Operation" id id))
      (dolist (package (list-all-packages))
        (let ((pkg (public-name package)))
          (when (and (uiop:string-prefix-p "lge2/" pkg)
                     (not (uiop:string-prefix-p "lge2/test" pkg)))
            (consider package t "Package" pkg pkg)
            (do-external-symbols (sym package)
              (let* ((short (string-downcase (symbol-name sym)))
                     (name (concatenate 'string pkg ":" short)))
                (when (fboundp sym)
                  (consider sym 'function (if (macro-function sym) "Macro" "Function") name short))
                (when (find-class sym nil) (consider sym 'type "Type" name short))
                (when (boundp sym) (consider sym 'variable "Variable" name short))))))))
    (let ((seen (make-hash-table :test 'equal)))
      (remove-if
       (lambda (entry)
         (let ((key (list (fourth entry) (third entry))))
           (prog1 (gethash key seen) (setf (gethash key seen) t))))
       (stable-sort
        (sort found (lambda (a b)
                      (if (= (length a) (length b)) (string< a b) (< (length a) (length b))))
              :key #'second)
        #'< :key #'first)))))

(defun results (text)
  "Return escaped HTML for a plain-text search across loaded LGE2 exports.
The query is never read as Lisp. Limit the result list to 30 entries."
  (unless (and (stringp text) (<= (length text) 120)) (error "Enter up to 120 characters"))
  (let* ((term (string-trim '(#\Space #\Tab) text))
         (matches (entries (if (equal term "") "lge2/scene:" term))))
    (spinneret:with-html-string
      (:p (cond ((null matches) "No documented exports match. Try a shorter name or search for a package.")
                ((> (length matches) 30) (format nil "Showing 30 of ~D matches. Type more to narrow the list." (length matches)))
                (t (format nil "~D ~A" (length matches) (if (rest matches) "matches" "match")))))
      (loop for (rank name label sym doc) in matches for i below 30 do
        (spinneret:with-html
          (:details :open (when (zerop i) t)
            (:summary (:code name) (:small label))
            (when (member label '("Function" "Macro") :test #'equal)
              (let ((form (signature sym))) (when form (spinneret:with-html (:pre :class "signature" form))))
              (spinneret:with-html
                (:button :data-act "browse-symbol" :data-key name "Definition and callers")))
            (:pre doc)))))))

(defun dialog ()
  "Write the searchable Lisp reference dialog and its suggested starting queries."
  (spinneret:with-html
    (:dialog :id "reference" :aria-label "Lisp API reference"
      (:div :class "bar"
        (:b "Lisp API reference") (:div :class "fill")
        (:button :id "close-reference" :data-act "close-reference" "Close  Esc"))
      (:div :id "search-bar"
        (:input :id "api-query" :type "search" :maxlength 120 :aria-label "Search Lisp docstrings"
                :placeholder "Search by package, function or phrase")
        (:div :class "queries"
          (loop for (label term) in '(("Edits" "scene/") ("Scenes" "lge2/scene:") ("Studio" "lge2/studio:")
                                      ("Node kinds" "register-kind") ("Game loop" "lge2/game/protocol:")
                                      ("Rigging" "wrist")) do
            (:button :data-act "reference" :data-key term label))))
      (:div :id "results" :class "scroll" :aria-live "polite"))))
