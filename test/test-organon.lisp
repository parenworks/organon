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
    (is (find-if #'org-keyword-p (document-children doc)))))

(test parse-headline-details
  (let ((doc (parse-org *sample-org*)))
    (let ((intro (find-headline-by-path doc '("Introduction"))))
      (is (headline-p intro))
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
      (is (search "defun hello" (code-block-content (first blocks)))))))

(test parse-lists-and-tables
  (let ((doc (parse-org *sample-org*)))
    (let ((lists (remove-if-not #'list-node-p (document-children doc))))
      (is (>= (length lists) 2)))
    (let ((tables (remove-if-not #'table-p (document-children doc))))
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
        (is reparsed-hl)
        (when reparsed-hl
          (is (string= (headline-title original)
                       (headline-title reparsed-hl)))
          (is (= (headline-level original)
                 (headline-level reparsed-hl)))
          (is (equal (headline-tags original)
                     (headline-tags reparsed-hl))))))))

(defun headline-path (headline document)
  "Return the title path to HEADLINE in DOCUMENT."
  (let ((paths '()))
    (map-tree (lambda (node)
                (when (eq node headline)
                  (return-from headline-path (reverse paths)))
                (when (headline-p node)
                  ;; Rebuild by searching from root each time
                  ))
              document)
    ;; Fallback: use the title
    (list (headline-title headline))))
