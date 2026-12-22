;;;; test/test-structure.lisp - Nested lists, checkboxes, drawers,
;;;; footnotes, inline source and large inputs.

(in-package #:organon-tests)

(in-suite organon-tests)

(defun first-node (doc predicate)
  (first (find-nodes doc predicate)))

(test parse-nested-list
  (let* ((doc (parse-org "- one
  - one.a
  - one.b
    1. deep
- two
  continued text"))
         (list (first-node doc #'list-node-p))
         (items (list-node-items list)))
    (is (= 2 (length items)))
    (is (string= "one" (list-item-text (first items))))
    (is (string= (format nil "two~%continued text") (list-item-text (second items))))
    (let ((sub (first (list-item-children (first items)))))
      (is-true (list-node-p sub))
      (is (equal '("one.a" "one.b") (mapcar #'list-item-text (list-node-items sub))))
      (let ((deep (first (list-item-children (second (list-node-items sub))))))
        (is-true (list-node-ordered-p deep))
        (is (string= "deep" (list-item-text (first (list-node-items deep)))))))
    (is (= 3 (length (find-nodes doc #'list-node-p))))))

(test parse-indented-list
  (let ((doc (parse-org "Intro text.

   - indented
   - also indented")))
    (is (= 2 (length (list-node-items (first-node doc #'list-node-p)))))))

(test list-blank-line-between-items
  (let ((doc (parse-org "- a

- b


- c")))
    (is (equal '(2 1) (mapcar (lambda (l) (length (list-node-items l)))
                              (find-nodes doc #'list-node-p))))))

(test blocks-in-list-items
  (let ((doc (parse-org "1. Run this:

   #+begin_src bash
   echo one
     - not a nested list

   echo two
   #+end_src
   Follow up:
   #+begin_example
   output
   #+end_example
   - nested
     #+name: answer
     #+begin_src lisp
     42
     #+end_src
2. Next step")))
    (dolist (version (list doc (parse-org (emit-org doc))))
      (let* ((items (list-node-items (first-node version #'list-node-p)))
             (children (list-item-children (first items))))
        (is (equal '("Run this:" "Next step") (mapcar #'list-item-text items)))
        (is (= 4 (length children)))
        (is (string= "Follow up:" (paragraph-text (second children))))
        (is (string= "output" (org-block-content (third children))))
        (is (equal (list (format nil "echo one~%  - not a nested list~%~%echo two") "42")
                   (mapcar #'code-block-content (find-code-blocks version))))
        (is (string= "answer" (named-block-name (first-node version #'named-block-p))))))))

(test unclosed-list-block-preserves-following-heading
  (let ((doc (parse-org "- Item
  #+begin_src bash
  unfinished
* Next section")))
    (is (equal '("Next section") (mapcar #'headline-title (find-headlines doc))))))

(test parse-checkboxes
  (let* ((doc (parse-org "- [X] done
- [ ] open
- [-] partial
- plain"))
         (items (list-node-items (first-node doc #'list-node-p))))
    (is (equal '(:on :off :trans nil) (mapcar #'list-item-checkbox items)))
    (is (equal '("done" "open" "partial" "plain") (mapcar #'list-item-text items)))))

(test parse-description-list
  (let ((item (first (list-node-items
                      (first-node (parse-org "- Term :: Meaning") #'list-node-p)))))
    (is (string= "Term" (list-item-tag item)))
    (is (string= "Meaning" (list-item-text item)))))

(test round-trip-nested-list
  (let* ((text "- [X] one
  - [ ] one.a
    1) deep
- two :: desc
+ ignored")
         (doc (parse-org text))
         (again (parse-org (emit-org doc))))
    (is (string= (emit-org doc) (emit-org again)))
    (is (= (length (find-nodes doc #'list-node-p))
           (length (find-nodes again #'list-node-p))))))

(test parse-generic-drawer
  (let* ((doc (parse-org "* Task
:PROPERTIES:
:ID: 42
:END:
:LOGBOOK:
CLOCK: [2026-12-05 Sat 10:00]--[2026-12-05 Sat 11:00] =>  1:00
:END:
Body."))
         (hl (find-headline-by-path doc '("Task")))
         (drawer (first (find-drawers doc "LOGBOOK"))))
    (is (string= "42" (get-property hl "ID")))
    (is-true drawer)
    (is (search "CLOCK:" (drawer-content drawer)))
    (is-true (find-if #'paragraph-p (headline-children hl)))
    (let ((again (parse-org (emit-org doc))))
      (is (string= (drawer-content drawer)
                   (drawer-content (first (find-drawers again "LOGBOOK"))))))))

(test unclosed-drawer-is-text
  (let ((doc (parse-org ":NOTADRAWER:
just text")))
    (is (null (find-drawers doc)))
    (is-true (first-node doc #'paragraph-p))))

(test parse-footnotes
  (let* ((doc (parse-org "Text with a note[fn:1] and inline[fn:x:defined here].

[fn:1] The first note.
spanning two lines.

[fn:2] Second."))
         (defs (find-footnotes doc))
         (refs (find-footnote-references doc)))
    (is (equal '("1" "2") (mapcar #'footnote-definition-label defs)))
    (is (string= (format nil "The first note.~%spanning two lines.")
                 (footnote-definition-text (find-footnote doc "1"))))
    (is (equal '("1" "x") (mapcar #'inline-footnote-ref-label refs)))
    (is (string= "defined here" (inline-footnote-ref-definition (second refs))))
    (is (equal '("1" "2") (mapcar #'footnote-definition-label
                                  (find-footnotes (parse-org (emit-org doc))))))))

(test inline-footnote-round-trip
  (let ((text "a[fn:1] b[fn::anon] c[fn:n:def]"))
    (is (string= text (emit-inline (parse-inline text))))))

(test parse-inline-source
  (let ((nodes (parse-inline "Run src_python[:results output]{print(1)} or src_sh{ls}.")))
    (let ((srcs (remove-if-not #'inline-source-p nodes)))
      (is (= 2 (length srcs)))
      (is (string= "python" (inline-source-language (first srcs))))
      (is (string= ":results output" (inline-source-header (first srcs))))
      (is (string= "ls" (inline-source-code (second srcs)))))))

(test markup-needs-word-boundaries
  (let ((nodes (parse-inline "see a/b/c and 2+2=4 here")))
    (is (= 1 (length nodes)))
    (is-true (inline-text-p (first nodes)))))

(test nested-table-and-continuation
  (let ((doc (parse-org "- Contract ::
  | Input | Result |
  |-------+--------|
  || Empty input |
  | Empty output ||
  More text
- Next")))
    (dolist (tree (list doc (parse-org (emit-org doc))))
      (let* ((items (list-node-items (first (document-children tree))))
             (children (list-item-children (first items))))
        (is (= 2 (length items)))
        (is (equal "Contract" (list-item-tag (first items))))
        (is (equal '(("Input" "Result")) (table-header (first children))))
        (is (equal '(("" "Empty input") ("Empty output" "")) (table-rows (first children))))
        (is (equal "More text" (paragraph-text (second children))))))))

(test table-header
  (let* ((doc (parse-org "| a | b |
|---+---|
| 1 | 2 |"))
         (table (first-node doc #'table-p)))
    (is (equal '(("a" "b")) (table-header table)))
    (is (equal '(("1" "2")) (table-rows table)))
    (is (equal '(("a" "b")) (table-header (first-node (parse-org (emit-org doc)) #'table-p))))))

(test lowercase-blocks-and-headers
  (let* ((doc (parse-org "#+name: example
#+header: :results output :exports both
#+begin_src lisp :tangle no
(+ 1 2)
#+end_src"))
         (named (first (document-children doc)))
         (block (named-block-block named)))
    (is-true (named-block-p named))
    (is (string= "example" (named-block-name named)))
    (is (equal '(("results" . "output") ("exports" . "both"))
               (code-block-header-params block)))
    (is (equal '(":tangle" "no") (code-block-params block)))
    (is (= 1 (length (find-code-blocks doc))))
    (let ((again (named-block-block (first (document-children (parse-org (emit-org doc)))))))
      (is (equal (code-block-header-params block) (code-block-header-params again))))))

(test headline-priority-round-trip
  (let* ((doc (parse-org "** TODO [#A] Important :work:"))
         (hl (first (find-headlines (parse-org (emit-org doc))))))
    (is (string= "A" (headline-priority hl)))
    (is (string= "Important" (headline-title hl)))
    (is (equal '("work") (headline-tags hl)))))

(test large-document
  (let* ((text (with-output-to-string (out)
                 (dotimes (i 5000)
                   (format out "* Entry ~d :log:~%Line one of ~d.~%- item~%  - sub~%~%" i i))))
         (start (get-internal-real-time))
         (doc (parse-org text))
         (seconds (/ (- (get-internal-real-time) start)
                     internal-time-units-per-second)))
    (is (= 5000 (length (find-headlines doc))))
    (is (= 10000 (length (find-nodes doc #'list-node-p))))
    (is (< seconds 5))))
