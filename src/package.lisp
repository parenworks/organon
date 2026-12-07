;;;; package.lisp - Package definitions for organon

(defpackage #:organon
  (:use #:cl)
  (:local-nicknames (#:p #:parsector))
  (:export #:parse-org
           #:emit-org
           ;; Node types
           #:document
           #:document-children
           #:headline
           #:headline-level
           #:headline-todo
           #:headline-priority
           #:headline-title
           #:headline-tags
           #:headline-children
           #:paragraph
           #:paragraph-text
           #:code-block
           #:code-block-language
           #:code-block-params
           #:code-block-content
           #:list-node
           #:list-node-ordered-p
           #:list-node-items
           #:table
           #:table-rows
           #:comment
           #:comment-text
           #:org-keyword
           #:org-keyword-key
           #:org-keyword-value
           ;; Constructors
           #:make-document
           #:make-headline
           #:make-paragraph
           #:make-code-block
           #:make-list-node
           #:make-table
           #:make-comment
           #:make-org-keyword
           ;; Queries
           #:find-headlines
           #:find-headlines-by-tag
           #:find-headline-by-path
           #:find-code-blocks
           #:find-code-blocks-by-language
           #:all-tags
           #:map-tree
           ;; Inline formatting
           #:parse-inline
           #:emit-inline
           #:paragraph-inline
           #:find-links
           #:find-links-by-url-pattern
           #:inline-text
           #:inline-text-content
           #:inline-bold
           #:inline-bold-content
           #:inline-italic
           #:inline-italic-content
           #:inline-code
           #:inline-code-content
           #:inline-verbatim
           #:inline-verbatim-content
           #:inline-strike
           #:inline-strike-content
           #:inline-link
           #:inline-link-url
           #:inline-link-description
           ;; Predicates
           #:inline-text-p
           #:inline-bold-p
           #:inline-italic-p
           #:inline-code-p
           #:inline-verbatim-p
           #:inline-strike-p
           #:inline-link-p
           ;; Property drawers and planning
           #:property-drawer
           #:property-drawer-properties
           #:planning
           #:planning-scheduled
           #:planning-deadline
           #:planning-closed
           #:headline-properties
           #:headline-planning
           #:get-property
           #:org-block
           #:org-block-block-type
           #:org-block-content
           #:org-block-p
           #:named-block
           #:named-block-name
           #:named-block-block
           #:inline-source
           #:inline-source-language
           #:inline-source-header
           #:inline-source-code
           #:inline-source-p
           #:code-block-header-params
           #:org-block-header-params
           ;; Struct predicates
           #:document-p
           #:headline-p
           #:paragraph-p
           #:code-block-p
           #:list-node-p
           #:table-p
           #:comment-p
           #:org-keyword-p
           #:property-drawer-p
           #:planning-p
           #:named-block-p
           ;; Parsing
           #:parse-org-file
           #:*todo-keywords*
           ;; Nested lists and checkboxes
           #:list-item
           #:list-item-p
           #:make-list-item
           #:list-item-bullet
           #:list-item-checkbox
           #:list-item-tag
           #:list-item-text
           #:list-item-children
           #:table-header
           ;; Drawers
           #:drawer
           #:drawer-p
           #:make-drawer
           #:drawer-name
           #:drawer-content
           #:make-property-drawer
           #:make-planning
           #:make-org-block
           #:make-named-block
           #:find-drawers
           ;; Footnotes
           #:footnote-definition
           #:footnote-definition-p
           #:make-footnote-definition
           #:footnote-definition-label
           #:footnote-definition-text
           #:inline-footnote-ref
           #:inline-footnote-ref-p
           #:inline-footnote-ref-label
           #:inline-footnote-ref-definition
           #:find-footnotes
           #:find-footnote
           #:find-footnote-references
           ;; Timestamps
           #:org-timestamp
           #:org-timestamp-p
           #:make-org-timestamp
           #:parse-timestamp
           #:emit-timestamp
           #:timestamp-universal-time
           #:timestamp-active-p
           #:timestamp-year
           #:timestamp-month
           #:timestamp-day
           #:timestamp-day-name
           #:timestamp-hour
           #:timestamp-minute
           #:timestamp-end-hour
           #:timestamp-end-minute
           #:timestamp-repeater
           #:timestamp-warning
           #:timestamp-range-end
           #:planning-timestamp
           ;; Generic queries
           #:find-nodes
           #:find-inline))
