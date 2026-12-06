;;;; query.lisp - Traverse and query organon ASTs

(in-package #:organon)

(defun node-children (node)
  "Child nodes of NODE that MAP-TREE descends into."
  (typecase node
    (headline (headline-children node))
    (named-block (list (named-block-block node)))
    (list-node (loop for item in (list-node-items node)
                     when (list-item-p item)
                       append (list-item-children item)))))

(defun map-tree (function document)
  "Call FUNCTION on every node in DOCUMENT, depth-first.
Descends into headline children, nested lists and named blocks."
  (labels ((walk (nodes)
             (dolist (node nodes)
               (funcall function node)
               (walk (node-children node)))))
    (walk (document-children document))))

(defun find-nodes (document predicate)
  "Return every node in DOCUMENT satisfying PREDICATE, in document order."
  (let ((results '()))
    (map-tree (lambda (node)
                (when (funcall predicate node)
                  (push node results)))
              document)
    (nreverse results)))

(defun find-headlines (document &key (test #'identity))
  "Return all headlines in DOCUMENT for which TEST returns T on the headline."
  (find-nodes document (lambda (node)
                         (and (headline-p node) (funcall test node)))))

(defun find-headlines-by-tag (document tag)
  "Return all headlines in DOCUMENT tagged with TAG."
  (find-headlines document
                  :test (lambda (hl)
                          (member tag (headline-tags hl) :test #'string=))))

(defun find-headline-by-path (document path)
  "Find a headline by its path of titles (list of strings).
Returns the headline node or NIL."
  (let ((nodes (document-children document)))
    (loop for (title . more) on path
          for found = (find-if (lambda (node)
                                 (and (headline-p node)
                                      (string= (headline-title node) title)))
                               nodes)
          unless found return nil
          do (if more
                 (setf nodes (headline-children found))
                 (return found)))))

(defun find-code-blocks (document &key (test #'identity))
  "Return all code blocks in DOCUMENT for which TEST returns T."
  (find-nodes document (lambda (node)
                         (and (code-block-p node) (funcall test node)))))

(defun find-code-blocks-by-language (document language)
  "Return all code blocks in DOCUMENT with the given LANGUAGE."
  (find-code-blocks document
                    :test (lambda (cb)
                            (equal (code-block-language cb) language))))

(defun all-tags (document)
  "Return a sorted list of all unique tags in DOCUMENT."
  (let ((tags '()))
    (dolist (hl (find-headlines document))
      (dolist (tag (headline-tags hl))
        (pushnew tag tags :test #'string=)))
    (sort tags #'string<)))

(defun get-property (headline key)
  "Value of property KEY in HEADLINE's property drawer, or NIL."
  (let ((drawer (headline-properties headline)))
    (when drawer
      (cdr (assoc key (property-drawer-properties drawer) :test #'string-equal)))))

(defun find-drawers (document &optional name)
  "Return drawers in DOCUMENT, optionally only those called NAME."
  (find-nodes document (lambda (node)
                         (and (drawer-p node)
                              (or (null name)
                                  (string-equal name (drawer-name node)))))))

(defun find-footnotes (document)
  "Return all footnote definitions in DOCUMENT."
  (find-nodes document #'footnote-definition-p))

(defun find-footnote (document label)
  "Return the footnote definition with LABEL, or NIL."
  (find label (find-footnotes document)
        :key #'footnote-definition-label :test #'string=))
