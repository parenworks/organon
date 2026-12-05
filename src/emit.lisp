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
    (org-keyword (emit-org-keyword node out))))

(defun emit-headline (node out)
  (let ((stars (make-string (headline-level node) :initial-element #\*)))
    (format out "~a~@[ ~a~]~@[ [~a]~] ~a~@[ :~{~a~^:~}:~]~%"
            stars
            (headline-todo node)
            (and (headline-priority node)
                 (format nil "[#~a]" (headline-priority node)))
            (headline-title node)
            (headline-tags node))
    (dolist (child (headline-children node))
      (emit-node child out))
    (format out "~%")))

(defun emit-paragraph (node out)
  (format out "~a~%~%" (paragraph-text node)))

(defun emit-code-block (node out)
  (format out "#+BEGIN_SRC ~a~@[ ~{~a~^ ~}~]~%~a~%#+END_SRC~%~%"
          (code-block-language node)
          (code-block-params node)
          (code-block-content node)))

(defun emit-list (node out)
  (let ((i 1))
    (dolist (item (list-node-items node))
      (if (list-node-ordered-p node)
          (format out "~d. ~a~%" i item)
          (format out "- ~a~%" item))
      (incf i)))
  (format out "~%"))

(defun emit-table (node out)
  (dolist (row (table-rows node))
    (format out "|~{ ~a |~}~%" row))
  (format out "~%"))

(defun emit-comment (node out)
  (format out "#~a~%" (comment-text node)))

(defun emit-org-keyword (node out)
  (format out "#+~a: ~a~%" (org-org-keyword-key node) (org-org-keyword-value node)))
