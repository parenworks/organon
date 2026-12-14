;;;; emit.lisp - Emit an organon AST back to org-mode text

(in-package #:organon)

(defun emit-org (document)
  "Emit a DOCUMENT AST as org-mode text."
  (with-output-to-string (out)
    (dolist (node (document-children document))
      (emit-node node out))))

(defun emit-node (node out)
  "Emit a single NODE to stream OUT."
  (etypecase node
    (headline (emit-headline node out))
    (paragraph (emit-paragraph node out))
    (code-block (emit-code-block node out))
    (list-node (emit-list node out))
    (table (emit-table node out))
    (comment (emit-comment node out))
    (org-keyword (emit-org-keyword node out))
    (property-drawer (emit-property-drawer node out))
    (drawer (emit-drawer node out))
    (footnote-definition (emit-footnote-definition node out))
    (org-block (emit-org-block node out))
    (named-block (emit-named-block node out))))

(defun non-empty (string)
  (and string (plusp (length string)) string))

(defun emit-headline (node out)
  (format out "~a~@[ ~a~]~@[ [#~a]~]~@[ ~a~]~@[ :~{~a~^:~}:~]~%"
          (make-string (headline-level node) :initial-element #\*)
          (headline-todo node)
          (headline-priority node)
          (non-empty (headline-title node))
          (headline-tags node))
  (let ((p (headline-planning node)))
    (when p
      (let ((parts (remove nil
                           (list (and (planning-closed p)
                                      (format nil "CLOSED: ~a" (planning-closed p)))
                                 (and (planning-scheduled p)
                                      (format nil "SCHEDULED: ~a" (planning-scheduled p)))
                                 (and (planning-deadline p)
                                      (format nil "DEADLINE: ~a" (planning-deadline p)))))))
        (when parts
          (format out "~{~a~^ ~}~%" parts)))))
  (when (headline-properties node)
    (emit-properties (headline-properties node) out))
  (dolist (child (headline-children node))
    (emit-node child out)))

(defun emit-paragraph (node out)
  (format out "~a~%~%" (paragraph-text node)))

(defun emit-header-params (params out)
  (when params
    (format out "#+HEADER:~:{ :~a~@[ ~a~]~}~%"
            (mapcar (lambda (p) (list (car p) (non-empty (cdr p)))) params))))

(defun emit-code-block (node out)
  (emit-header-params (code-block-header-params node) out)
  (format out "#+BEGIN_SRC~@[ ~a~]~@[ ~{~a~^ ~}~]~%~a~%#+END_SRC~%~%"
          (code-block-language node)
          (code-block-params node)
          (or (code-block-content node) "")))

(defun emit-org-block (node out)
  (emit-header-params (org-block-header-params node) out)
  (format out "#+BEGIN_~a~%~a~%#+END_~:*~:*~a~%~%"
          (org-block-block-type node)
          (or (org-block-content node) "")))

(defun emit-named-block (node out)
  (format out "#+NAME: ~a~%" (named-block-name node))
  (emit-node (named-block-block node) out))

(defun checkbox-string (checkbox)
  (case checkbox (:on "[X]") (:off "[ ]") (:trans "[-]")))

(defun emit-list-items (node out indent)
  (let ((pad (make-string indent :initial-element #\Space))
        (n 0))
    (dolist (item (list-node-items node))
      (incf n)
      (let* ((item (if (stringp item) (make-list-item :text item) item))
             (bullet (if (list-node-ordered-p node)
                         (format nil "~d~a" n
                                 (if (find #\) (or (list-item-bullet item) "")) ")" "."))
                         (if (equal (list-item-bullet item) "+") "+" "-")))
             (lines (split-sequence:split-sequence
                     #\Newline (or (list-item-text item) "")))
             (child-indent (+ indent (length bullet) 1)))
        (format out "~a~a~@[ ~a~]~@[ ~a ::~]~@[ ~a~]~%"
                pad bullet
                (checkbox-string (list-item-checkbox item))
                (list-item-tag item)
                (non-empty (first lines)))
        (dolist (line (rest lines))
          (format out "~v@{ ~}~a~%" child-indent nil line))
        (dolist (child (list-item-children item))
          (if (list-node-p child)
              (emit-list-items child out child-indent)
              (with-input-from-string (stream (with-output-to-string (s) (emit-node child s)))
                (loop for line = (read-line stream nil)
                      while line
                      do (unless (zerop (length line))
                           (write-string (make-string child-indent :initial-element #\Space) out))
                         (write-line line out)))))))))

(defun emit-list (node out)
  (emit-list-items node out 0)
  (terpri out))

(defun emit-table (node out)
  (let* ((all (append (table-header node) (table-rows node)))
         (cols (reduce #'max all :key #'length :initial-value 0))
         (widths (loop for c below cols
                       collect (reduce #'max all
                                       :key (lambda (r) (length (or (nth c r) "")))
                                       :initial-value 1))))
    (flet ((row (r)
             (format out "|~{ ~a |~}~%"
                     (loop for c below cols
                           for w in widths
                           collect (format nil "~va" w (or (nth c r) ""))))))
      (dolist (r (table-header node)) (row r))
      (when (table-header node)
        (format out "|~{~a~^+~}|~%"
                (mapcar (lambda (w) (make-string (+ w 2) :initial-element #\-))
                        widths)))
      (dolist (r (table-rows node)) (row r))))
  (terpri out))

(defun emit-comment (node out)
  (format out "#~a~%" (comment-text node)))

(defun emit-org-keyword (node out)
  (format out "#+~a: ~a~%" (org-keyword-key node) (org-keyword-value node)))

(defun emit-properties (node out)
  (format out ":PROPERTIES:~%")
  (dolist (prop (property-drawer-properties node))
    (format out ":~a: ~a~%" (car prop) (cdr prop)))
  (format out ":END:~%"))

(defun emit-property-drawer (node out)
  (emit-properties node out)
  (terpri out))

(defun emit-drawer (node out)
  (format out ":~a:~%~@[~a~%~]:END:~%"
          (drawer-name node) (non-empty (drawer-content node))))

(defun emit-footnote-definition (node out)
  (format out "[fn:~a] ~a~%~%"
          (footnote-definition-label node) (footnote-definition-text node)))
