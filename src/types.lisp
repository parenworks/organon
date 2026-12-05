;;;; types.lisp - AST node types for organon

(in-package #:organon)

(defstruct document
  "Top-level org document: a list of nodes."
  (children '() :type list))

(defstruct headline
  "A headline node (lines starting with asterisks)."
  level                                   ; integer 1+
  todo                                    ; "TODO", "DONE", or nil
  priority                                ; "A", "B", "C", or nil
  title                                   ; string, without todo/priority/tags
  tags                                    ; list of strings
  children)                               ; list of child nodes

(defstruct paragraph
  "A block of plain text."
  text)

(defstruct code-block
  "A source code block (#+BEGIN_SRC...#+END_SRC)."
  language
  params
  content)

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
