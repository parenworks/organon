;;;; emit.lisp - Emit an organon AST back to org-mode text

(in-package #:organon)

(defun emit-org (document)
  "Emit a DOCUMENT AST as org-mode text."
  (with-output-to-string (out)
    (dolist (node (document-children document))
      (emit-node node out))))

(defun emit-node (node out)
  "Emit a single NODE to stream OUT."
  (typecase node
    (headline (emit-headline node out))
    (paragraph (emit-paragraph node out))
    (code-block (emit-code-block node out))
    (list-node (emit-list node out))
    (table (emit-table node out))
    (comment (emit-comment node out))
    (org-keyword (emit-org-keyword node out))
    (property-drawer (emit-property-drawer node out))
    (org-block (emit-org-block node out))
    (named-block (emit-named-block node out))))

(defun emit-headline (node out)
  (let ((stars (make-string (headline-level node) :initial-element #\*)))
    (format out "~a~@[ ~a~]~@[ [~a]~] ~a~@[ :~{~a~^:~}:~]~%"
            stars
            (headline-todo node)
            (and (headline-priority node)
                 (format nil "[#~a]" (headline-priority node)))
            (headline-title node)
            (headline-tags node))
    ;; Planning
  (when (headline-planning node)
    (let ((p (headline-planning node)))
      (when (planning-scheduled p)
        (format out "SCHEDULED: ~a~%" (planning-scheduled p)))
      (when (planning-deadline p)
        (format out "DEADLINE: ~a~%" (planning-deadline p)))
      (when (planning-closed p)
        (format out "CLOSED: [~a]~%" (planning-closed p)))))
  ;; Property drawer
  (when (headline-properties node)
    (format out ":PROPERTIES:~%")
    (dolist (prop (property-drawer-properties (headline-properties node)))
      (format out ":~a: ~a~%" (car prop) (cdr prop)))
    (format out ":END:~%"))
  (dolist (child (headline-children node))
      (emit-node child out))
    (format out "~%")))

(defun emit-paragraph (node out)
  (format out "~a~%~%" (paragraph-text node)))

(defun emit-code-block (node out)
  ;; Emit #+HEADER: lines when present
  (dolist (header (code-block-header-params node))
    (format out "#+HEADER: ~a: ~a~%" (car header) (cdr header)))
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
  (format out "#+~a: ~a~%" (org-keyword-key node) (org-keyword-value node)))

(defun emit-property-drawer (node out)
  (format out ":PROPERTIES:~%")
  (dolist (prop (property-drawer-properties node))
    (format out ":~a: ~a~%" (car prop) (cdr prop)))
  (format out ":END:~%~%"))


(defun emit-block (node out)
  (format out "#+BEGIN_~a~%~a~%#+END_~a~%~%"
          (org-block-block-type node)
          (org-block-content node)
          (org-block-block-type node)))


(defun emit-named-block (node out)
  (format out "#+NAME: ~a~%" (named-block-name node))
  (emit-node (named-block-block node) out))

(defun emit-inline-source (node out)
  (if (inline-source-header node)
      (format out "src_~a[~a]{~a}" (inline-source-language node)
              (inline-source-header node) (inline-source-code node))
      (format out "src_~a{~a}" (inline-source-language node)
              (inline-source-code node))))
