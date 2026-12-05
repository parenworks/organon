;;;; types.lisp - AST node types for organon

(in-package #:organon)

(defstruct property-drawer
  "A property drawer (:PROPERTIES: ... :END:)."
  properties)                              ; alist of (key . value)

(defstruct planning
  "Planning metadata (SCHEDULED/DEADLINE/CLOSED) on a headline."
  scheduled
  deadline
  closed)

(defstruct headline
  "A headline node (lines starting with asterisks)."
  level                                   ; integer 1+
  todo                                    ; "TODO", "DONE", or nil
  priority                                ; "A", "B", "C", or nil
  title                                   ; string, without todo/priority/tags
  tags                                    ; list of strings
  children                                ; list of child nodes
  planning                               ; planning struct or nil
  properties)                             ; property-drawer struct or nil

(defstruct document
  "Top-level org document: a list of nodes."
  (children '() :type list))

(defstruct paragraph
  "A block of plain text."
  text)

(defstruct code-block
  "A source code block (#+BEGIN_SRC...#+END_SRC)."
  language
  params
  content
  header-params)                          ; alist from #+HEADER: lines

(defstruct list-node
  "A list (- or 1. items)."
  ordered-p
  items)                                   ; list of strings

(defstruct table
  "An org table (| cell | cell | rows)."
  rows)                                   ; list of list-of-strings

(defstruct comment
  "A comment line (# ...)."
  text)

(defstruct org-keyword
  "A keyword line (#+KEY: VALUE)."
  key
  value)

(defstruct org-block
  "A generic block node (#+BEGIN_QUOTE, #+BEGIN_EXAMPLE, etc.)."
  block-type                              ; "QUOTE", "EXAMPLE", "VERSE", "COMMENT"
  content
  header-params)                          ; alist from #+HEADER: lines

(defstruct named-block
  "A named block: a code-block or org-block preceded by #+NAME:.
The name enables referencing from other blocks or inline."
  name                                    ; string, the #+NAME: value
  block)                                  ; the underlying code-block or org-block node
