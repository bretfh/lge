(defpackage #:lisp-graphics/studio/reference-page
  (:use #:cl #:lisp-graphics/studio/reference)
  (:export #:dialog #:results))
(in-package #:lisp-graphics/studio/reference-page)

(defun results (text)
  "Return escaped HTML for a plain-text search across loaded Lisp contracts.
The query is never read as Lisp. Limit the result list to 30 entries."
  (unless (and (stringp text) (<= (length text) 120)) (error "Enter up to 120 characters"))
  (let* ((term (string-trim '(#\Space #\Tab) text))
         (start-p (equal term ""))
         (matches (entries (if start-p "ui:button" term)))
         (info (when (and (null matches) (position #\: term))
                 (lisp-graphics/help:lookup term))))
    (spinneret:with-html-string
      (when start-p
        (spinneret:with-html
          (:div :class "queries"
            (loop for (title call) in (lisp-graphics/help:tasks) do
              (spinneret:with-html
                (:button :data-act "reference" :data-key call title))))))
      (:p (cond ((and info (equal "unloaded" (gethash "status" info)))
                 (format nil "Load ~A to inspect ~A in Lisp." (gethash "system" info) term))
                ((null matches) "No documented exports match. Try a shorter name or search for a package.")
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
          (loop for (label term) in '(("Edits" "scene/") ("Controls" "ui:") ("World" "world:") ("Studio" "draft:")
                                      ("Node kinds" "register-kind") ("Game loop" "game:")
                                      ("Rigging" "lisp-graphics/scene:rig-info")) do
            (:button :data-act "reference" :data-key term label))))
      (:div :id "results" :class "scroll" :aria-live "polite"))))
