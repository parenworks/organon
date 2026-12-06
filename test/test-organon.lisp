;;;; test/test-organon.lisp

(in-package #:organon-tests)

(in-suite organon-tests)

(defparameter *sample-org*
  "#+TITLE: Test Document
#+AUTHOR: Glenn

* Introduction

This is a paragraph.

* Tasks
** TODO Buy milk :shopping:errand:
** DONE Write parser :code:

Some code:

#+BEGIN_SRC lisp
(defun hello ()
  (format t \"Hello\"))
#+END_SRC

** WAITING Review PR

* Notes

- First item
- Second item
- Third item

1. Ordered one
2. Ordered two

| Name | Value |
|------+-------|
| foo  | 1     |
| bar  | 2     |
")

(test parse-document-structure
  (let ((doc (parse-org *sample-org*)))
    (is (= 3 (count-if #'headline-p (document-children doc))))
    (is-true (find-if #'org-keyword-p (document-children doc)))))

(test parse-headline-details
  (let ((doc (parse-org *sample-org*)))
    (let ((intro (find-headline-by-path doc '("Introduction"))))
      (is-true (headline-p intro))
      (is (= 1 (headline-level intro)))
      (is (string= "Introduction" (headline-title intro))))
    (let ((buy (find-headline-by-path doc '("Tasks" "Buy milk"))))
      (is (string= "TODO" (headline-todo buy)))
      (is (equal '("shopping" "errand") (headline-tags buy))))
    (let ((done (find-headline-by-path doc '("Tasks" "Write parser"))))
      (is (string= "DONE" (headline-todo done)))
      (is (equal '("code") (headline-tags done))))))

(test parse-code-block
  (let ((doc (parse-org *sample-org*)))
    (let ((blocks (find-code-blocks doc)))
      (is (= 1 (length blocks)))
      (is (string= "lisp" (code-block-language (first blocks))))
      (is-true (search "defun hello" (code-block-content (first blocks)))))))

(test parse-lists-and-tables
  (let ((doc (parse-org *sample-org*)))
    (let ((lists (find-nodes doc #'list-node-p)))
      (is (= 2 (length lists))))
    (let ((tables (find-nodes doc #'table-p)))
      (is (= 1 (length tables)))
      (is (equal '("foo" "1") (first (table-rows (first tables))))))))

(test query-by-tag
  (let ((doc (parse-org *sample-org*)))
    (is (= 1 (length (find-headlines-by-tag doc "shopping"))))
    (is (= 1 (length (find-headlines-by-tag doc "code"))))
    (is (null (find-headlines-by-tag doc "nonexistent")))
    (is (equal '("code" "errand" "shopping")
               (all-tags doc)))))

(test round-trip-emit
  (let* ((doc (parse-org *sample-org*))
         (emitted (emit-org doc))
         (reparsed (parse-org emitted)))
    ;; Key structure survives a round trip
    (is (= (length (find-headlines doc))
           (length (find-headlines reparsed))))
    (is (= (length (find-code-blocks doc))
           (length (find-code-blocks reparsed))))
    (is (equal (all-tags doc) (all-tags reparsed)))))

(test round-trip-headlines-preserved
  (let* ((doc (parse-org *sample-org*))
         (emitted (emit-org doc))
         (reparsed (parse-org emitted)))
    (dolist (original (find-headlines doc))
      (let ((reparsed-hl (find-headline-by-path
                          reparsed
                          (headline-path original doc))))
        (is-true reparsed-hl)
        (when reparsed-hl
          (is (string= (headline-title original)
                       (headline-title reparsed-hl)))
          (is (= (headline-level original)
                 (headline-level reparsed-hl)))
          (is (equal (headline-tags original)
                     (headline-tags reparsed-hl))))))))

(defun headline-path (headline document)
  "Return the title path to HEADLINE in DOCUMENT."
  (labels ((search-in (nodes path)
             (dolist (node nodes)
               (when (headline-p node)
                 (let ((here (cons (headline-title node) path)))
                   (when (eq node headline)
                     (return-from headline-path (reverse here)))
                   (search-in (headline-children node) here))))))
    (search-in (document-children document) '())
    nil))

;;; --- Property drawers and planning ---

(test parse-property-drawer
  (let ((doc (organon:parse-org
              "* Headline
:PROPERTIES:
:CUSTOM_ID: my-section
:CREATED: [2026-12-05]
:END:
Some content.")))
    (let ((hl (organon:find-headline-by-path doc '("Headline"))))
      (is-true hl)
      (is-true (organon:headline-properties hl))
      (is (equal '(("CUSTOM_ID" . "my-section") ("CREATED" . "[2026-12-05]"))
                 (organon:property-drawer-properties
                  (organon:headline-properties hl)))))))

(test parse-planning-metadata
  (let ((doc (organon:parse-org
              "* TODO Task
SCHEDULED: <2026-12-10 Tue>
DEADLINE: <2026-12-15 Tue>
Some content.")))
    (let ((hl (organon:find-headline-by-path doc '("Task"))))
      (is-true hl)
      (is-true (organon:headline-planning hl))
      (is (string= "<2026-12-10 Tue>"
                   (organon:planning-scheduled (organon:headline-planning hl))))
      (is (string= "<2026-12-15 Tue>"
                   (organon:planning-deadline (organon:headline-planning hl)))))))

(test round-trip-with-properties
  (let* ((org-text "* Section
:PROPERTIES:
:ID: abc123
:END:
Content here.")
         (doc (organon:parse-org org-text))
         (emitted (organon:emit-org doc))
         (reparsed (organon:parse-org emitted)))
    (let ((orig (organon:find-headline-by-path doc '("Section")))
          (re (organon:find-headline-by-path reparsed '("Section"))))
      (is (equal (organon:property-drawer-properties (organon:headline-properties orig))
                 (organon:property-drawer-properties (organon:headline-properties re)))))))

(test round-trip-with-planning
  (let* ((org-text "* TODO Task
SCHEDULED: <2026-12-10 Tue>
Task body.")
         (doc (organon:parse-org org-text))
         (emitted (organon:emit-org doc))
         (reparsed (organon:parse-org emitted)))
    (let ((orig (organon:find-headline-by-path doc '("Task")))
          (re (organon:find-headline-by-path reparsed '("Task"))))
      (is (string= (organon:planning-scheduled (organon:headline-planning orig))
                   (organon:planning-scheduled (organon:headline-planning re)))))))

;;; --- Generic blocks ---

(test parse-quote-block
  (let ((doc (organon:parse-org
              "#+BEGIN_QUOTE
This is quoted text.
It can span lines.
#+END_QUOTE")))
    (let ((blocks (remove-if-not #'organon:org-block-p (organon:document-children doc))))
      (is (= 1 (length blocks)))
      (is (string= "QUOTE" (organon:org-block-block-type (first blocks))))
      (is-true (search "quoted text" (organon:org-block-content (first blocks)))))))

(test parse-example-block
  (let ((doc (organon:parse-org
              "#+BEGIN_EXAMPLE
$ command here
output line
#+END_EXAMPLE")))
    (let ((blocks (remove-if-not #'organon:org-block-p (organon:document-children doc))))
      (is (= 1 (length blocks)))
      (is (string= "EXAMPLE" (organon:org-block-block-type (first blocks)))))))

(test parse-verse-block
  (let ((doc (organon:parse-org
              "#+BEGIN_VERSE
Roses are red
Violets are blue
#+END_VERSE")))
    (let ((blocks (remove-if-not #'organon:org-block-p (organon:document-children doc))))
      (is (= 1 (length blocks)))
      (is (string= "VERSE" (organon:org-block-block-type (first blocks))))
      (is-true (search "Roses" (organon:org-block-content (first blocks)))))))

(test parse-comment-block
  (let ((doc (organon:parse-org
              "#+BEGIN_COMMENT
This is hidden
#+END_COMMENT")))
    (let ((blocks (remove-if-not #'organon:org-block-p (organon:document-children doc))))
      (is (= 1 (length blocks)))
      (is (string= "COMMENT" (organon:org-block-block-type (first blocks)))))))

(test round-trip-quote-block
  (let* ((org-text "#+BEGIN_QUOTE
some quoted text
#+END_QUOTE")
         (doc (organon:parse-org org-text))
         (emitted (organon:emit-org doc))
         (reparsed (organon:parse-org emitted)))
    (let ((orig (remove-if-not #'organon:org-block-p (organon:document-children doc)))
          (re (remove-if-not #'organon:org-block-p (organon:document-children reparsed))))
      (is (= 1 (length re)))
      (is (string= (organon:org-block-content (first orig))
                   (organon:org-block-content (first re)))))))
