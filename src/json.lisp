;;;; json.lisp - Convert organon ASTs to and from JSON
;;;; Every node is an object with a "type" key; see README.org.

(defpackage #:organon-json
  (:use #:cl #:organon)
  (:export #:node-to-json
           #:json-to-node
           #:org-to-json
           #:json-to-org))

(in-package #:organon-json)

(defun obj (&rest pairs)
  "Build a JSON object from alternating keys and values, keeping order."
  (let ((table (make-hash-table :test #'equal)))
    (loop for (key value) on pairs by #'cddr
          do (setf (gethash key table) value))
    table))

(defun nodes-to-json (nodes)
  (map 'vector #'node-to-json nodes))

(defun alist-to-json (alist)
  (let ((table (make-hash-table :test #'equal)))
    (dolist (pair alist table)
      (setf (gethash (car pair) table) (cdr pair)))))

(defun checkbox-to-json (checkbox)
  (and checkbox (string-downcase (symbol-name checkbox))))

(defun item-to-json (item)
  (if (stringp item)
      (obj "bullet" nil "checkbox" nil "tag" nil "text" item "children" #())
      (obj "bullet" (list-item-bullet item)
           "checkbox" (checkbox-to-json (list-item-checkbox item))
           "tag" (list-item-tag item)
           "text" (list-item-text item)
           "children" (nodes-to-json (list-item-children item)))))

(defun rows-to-json (rows)
  (map 'vector (lambda (row) (coerce row 'vector)) rows))

(defun node-to-json (node)
  "Convert an organon NODE (or document) into yason-encodable data."
  (etypecase node
    (document (obj "type" "document"
                   "children" (nodes-to-json (document-children node))))
    (headline
     (obj "type" "headline"
          "level" (headline-level node)
          "todo" (headline-todo node)
          "priority" (headline-priority node)
          "title" (headline-title node)
          "tags" (coerce (headline-tags node) 'vector)
          "planning" (let ((p (headline-planning node)))
                       (and p (obj "scheduled" (planning-scheduled p)
                                   "deadline" (planning-deadline p)
                                   "closed" (planning-closed p))))
          "properties" (let ((d (headline-properties node)))
                         (and d (alist-to-json (property-drawer-properties d))))
          "children" (nodes-to-json (headline-children node))))
    (paragraph (obj "type" "paragraph" "text" (paragraph-text node)))
    (code-block
     (obj "type" "src"
          "language" (code-block-language node)
          "params" (coerce (code-block-params node) 'vector)
          "header_params" (alist-to-json (code-block-header-params node))
          "content" (code-block-content node)))
    (org-block
     (obj "type" "block"
          "block_type" (org-block-block-type node)
          "header_params" (alist-to-json (org-block-header-params node))
          "content" (org-block-content node)))
    (named-block
     (obj "type" "named"
          "name" (named-block-name node)
          "block" (node-to-json (named-block-block node))))
    (list-node
     (obj "type" "list"
          "ordered" (if (list-node-ordered-p node) 'yason:true 'yason:false)
          "items" (map 'vector #'item-to-json (list-node-items node))))
    (table (obj "type" "table"
                "header" (rows-to-json (table-header node))
                "rows" (rows-to-json (table-rows node))))
    (comment (obj "type" "comment" "text" (comment-text node)))
    (org-keyword (obj "type" "keyword"
                      "key" (org-keyword-key node)
                      "value" (org-keyword-value node)))
    (property-drawer
     (obj "type" "properties"
          "properties" (alist-to-json (property-drawer-properties node))))
    (drawer (obj "type" "drawer"
                 "name" (drawer-name node)
                 "content" (drawer-content node)))
    (footnote-definition
     (obj "type" "footnote"
          "label" (footnote-definition-label node)
          "text" (footnote-definition-text node)))))

;;; --- JSON -> AST ---

(defun field (object key &optional default)
  (multiple-value-bind (value found) (gethash key object)
    (if (and found value (not (eq value :null))) value default)))

(defun string-field (object key)
  (let ((value (field object key)))
    (and value (princ-to-string value))))

(defun json-alist (object)
  "Alist from a JSON object; empty and null values are dropped."
  (when (hash-table-p object)
    (let ((alist '()))
      (maphash (lambda (key value)
                 (when (and value (not (eq value :null))
                            (plusp (length (princ-to-string value))))
                   (push (cons key (princ-to-string value)) alist)))
               object)
      (nreverse alist))))

(defun json-strings (value)
  (map 'list #'princ-to-string (or value '())))

(defun json-nodes (value)
  (remove nil (map 'list #'json-to-node (or value '()))))

(defun json-item (object)
  (make-list-item
   :bullet (string-field object "bullet")
   :checkbox (let ((c (field object "checkbox")))
               (cond ((null c) nil)
                     ((eq c t) :on)
                     ((string-equal c "on") :on)
                     ((string-equal c "off") :off)
                     ((string-equal c "trans") :trans)))
   :tag (string-field object "tag")
   :text (or (string-field object "text") "")
   :children (json-nodes (field object "children"))))

(defun json-to-node (object)
  "Convert parsed JSON (hash tables and vectors) into an organon node.
Unknown types are dropped. Properties with empty values are omitted."
  (let ((type (field object "type" "")))
    (cond
      ((string= type "document")
       (make-document :children (json-nodes (field object "children"))))
      ((string= type "headline")
       (let ((planning (field object "planning"))
             (properties (json-alist (field object "properties"))))
         (make-headline
          :level (or (field object "level") 1)
          :todo (string-field object "todo")
          :priority (string-field object "priority")
          :title (or (string-field object "title") "")
          :tags (remove "" (json-strings (field object "tags")) :test #'string=)
          :planning (when (and (hash-table-p planning)
                               (or (field planning "scheduled")
                                   (field planning "deadline")
                                   (field planning "closed")))
                      (make-planning :scheduled (string-field planning "scheduled")
                                     :deadline (string-field planning "deadline")
                                     :closed (string-field planning "closed")))
          :properties (and properties
                           (make-property-drawer :properties properties))
          :children (json-nodes (field object "children")))))
      ((string= type "paragraph")
       (let ((text (string-field object "text")))
         (and text (plusp (length text)) (make-paragraph :text text))))
      ((string= type "src")
       (make-code-block :language (string-field object "language")
                        :params (json-strings (field object "params"))
                        :header-params (json-alist (field object "header_params"))
                        :content (or (string-field object "content") "")))
      ((string= type "block")
       (make-org-block :block-type (string-upcase (field object "block_type" "EXAMPLE"))
                       :header-params (json-alist (field object "header_params"))
                       :content (or (string-field object "content") "")))
      ((string= type "named")
       (make-named-block :name (string-field object "name")
                         :block (json-to-node (field object "block"))))
      ((string= type "list")
       (make-list-node :ordered-p (eq (field object "ordered") t)
                       :items (map 'list #'json-item (field object "items" '()))))
      ((string= type "table")
       (make-table :header (map 'list #'json-strings (field object "header" '()))
                   :rows (map 'list #'json-strings (field object "rows" '()))))
      ((string= type "comment")
       (make-comment :text (or (string-field object "text") "")))
      ((string= type "keyword")
       (make-org-keyword :key (string-field object "key")
                         :value (or (string-field object "value") "")))
      ((string= type "properties")
       (make-property-drawer :properties (json-alist (field object "properties"))))
      ((string= type "drawer")
       (make-drawer :name (string-field object "name")
                    :content (or (string-field object "content") "")))
      ((string= type "footnote")
       (make-footnote-definition :label (string-field object "label")
                                 :text (or (string-field object "text") ""))))))

(defun org-to-json (text)
  "Parse org TEXT and return the AST as a JSON string."
  (with-output-to-string (out)
    (yason:encode (node-to-json (parse-org text)) out)))

(defun json-to-org (json)
  "Read a JSON AST (a document, or a single node) and emit org text."
  (let* ((data (yason:parse json :object-as :hash-table
                                 :json-arrays-as-vectors t
                                 :json-booleans-as-symbols nil))
         (node (if (hash-table-p data)
                   (json-to-node data)
                   (error "expected a JSON object with a \"type\" key"))))
    (emit-org (if (document-p node)
                  node
                  (make-document :children (and node (list node)))))))
