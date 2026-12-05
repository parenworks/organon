;;;; query.lisp - Traverse and query organon ASTs

(in-package #:organon)

(defun map-tree (function document)
  "Call FUNCTION on every node in DOCUMENT, depth-first."
  (labels ((walk (nodes)
             (dolist (node nodes)
               (funcall function node)
               (when (headline-p node)
                 (walk (headline-children node))))))
    (walk (document-children document))))

(defun find-headlines (document &key (test #'identity))
  "Return all headlines in DOCUMENT for which TEST returns T on the headline."
  (let ((results '()))
    (map-tree (lambda (node)
                (when (and (headline-p node)
                           (funcall test node))
                  (push node results)))
              document)
    (nreverse results)))

(defun find-headlines-by-tag (document tag)
  "Return all headlines in DOCUMENT tagged with TAG."
  (find-headlines document
                  :test (lambda (hl)
                          (member tag (headline-tags hl) :test #'string=))))

(defun find-headline-by-path (document path)
  "Find a headline by its path of titles (list of strings).
Returns the headline node or NIL."
  (let ((current-children (document-children document))
        (target (first path))
        (rest (rest path)))
    (loop for node in current-children
          when (and (headline-p node)
                    (string= (headline-title node) target))
            return (if (null rest)
                      node
                      (find-headline-by-path
                       (make-document :children (headline-children node))
                       rest)))))

(defun find-code-blocks (document &key (test #'identity))
  "Return all code blocks in DOCUMENT for which TEST returns T."
  (let ((results '()))
    (map-tree (lambda (node)
                (when (and (code-block-p node)
                           (funcall test node))
                  (push node results)))
              document)
    (nreverse results)))

(defun find-code-blocks-by-language (document language)
  "Return all code blocks in DOCUMENT with the given LANGUAGE."
  (find-code-blocks document
                    :test (lambda (cb)
                            (string= (code-block-language cb) language))))

(defun all-tags (document)
  "Return a sorted list of all unique tags in DOCUMENT."
  (let ((tags '()))
    (map-tree (lambda (node)
                (when (headline-p node)
                  (dolist (tag (headline-tags node))
                    (pushnew tag tags :test #'string=))))
              document)
    (sort tags #'string<)))
