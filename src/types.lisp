;;;; types.lisp - AST node types for organon

(in-package #:organon)

(defstruct property-drawer
  "A property drawer (:PROPERTIES: ... :END:)."
  properties)                              ; alist of (key . value)

(defstruct drawer
  "A drawer other than :PROPERTIES:, e.g. :LOGBOOK: ... :END:."
  name                                    ; string, e.g. "LOGBOOK"
  content)                                ; raw text between the markers

(defstruct planning
  "Planning metadata (SCHEDULED/DEADLINE/CLOSED) on a headline."
  scheduled
  deadline
  closed)

(defstruct (org-timestamp (:conc-name timestamp-))
  "A parsed org timestamp; see PARSE-TIMESTAMP."
  active-p                                ; T for <...>, NIL for [...]
  year month day
  day-name                                ; "Thu", or nil
  hour minute                             ; start time, or nil
  end-hour end-minute                     ; 09:00-10:00 style end, or nil
  repeater                                ; "+1w", ".+1d", "++1m", or nil
  warning                                 ; "-2d", "--1w", or nil
  range-end)                              ; ORG-TIMESTAMP for <a>--<b>, or nil

(defstruct headline
  "A headline node (lines starting with asterisks)."
  level                                   ; integer 1+
  todo                                    ; member of *todo-keywords*, or nil
  priority                                ; "A", "B", "C", or nil
  title                                   ; string, without todo/priority/tags
  tags                                    ; list of strings
  children                                ; list of child nodes
  planning                                ; planning struct or nil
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
  "A plain list (-, +, 1. or 1) items), possibly nested."
  ordered-p
  items)                                  ; list of list-item structs

(defstruct list-item
  "One item of a list-node."
  bullet                                  ; "-", "+", "1.", "2)", ...
  checkbox                                ; :on, :off, :trans, or nil
  tag                                     ; description-list term, or nil
  text                                    ; item text (lines joined by newline)
  children)                               ; ordered blocks, sublists and following prose

(defstruct table
  "An org table (| cell | cell | rows)."
  header                                  ; rows above the first |---| rule
  rows)                                   ; list of list-of-strings

(defstruct comment
  "A comment line (# ...)."
  text)

(defstruct org-keyword
  "A keyword line (#+KEY: VALUE)."
  key
  value)

(defstruct footnote-definition
  "A footnote definition: [fn:label] text."
  label
  text)

(defstruct org-block
  "A generic block node (#+BEGIN_QUOTE, #+BEGIN_EXAMPLE, etc.)."
  block-type                              ; upcased type, e.g. "QUOTE"
  content
  header-params)                          ; alist from #+HEADER: lines

(defstruct named-block
  "A named block: a code-block or org-block preceded by #+NAME:.
The name enables referencing from other blocks or inline."
  name                                    ; string, the #+NAME: value
  block)                                  ; the underlying code-block or org-block node
