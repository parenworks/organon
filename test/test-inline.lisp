;;;; test/test-inline.lisp

(in-package #:organon-tests)

(in-suite organon-tests)

(test parse-inline-bold
  (let ((nodes (organon:parse-inline "This is *bold* text")))
    (is (= 3 (length nodes)))
    (is-true (organon:inline-text-p (first nodes)))
    (is-true (organon:inline-bold-p (second nodes)))
    (is (string= "bold" (organon:inline-bold-content (second nodes))))
    (is-true (organon:inline-text-p (third nodes)))))

(test parse-inline-italic
  (let ((nodes (organon:parse-inline "/italic/ here")))
    (is (= 2 (length nodes)))
    (is-true (organon:inline-italic-p (first nodes)))
    (is (string= "italic" (organon:inline-italic-content (first nodes))))))

(test parse-inline-code
  (let ((nodes (organon:parse-inline "Use =format t= to print")))
    (is-true (find-if #'organon:inline-code-p nodes))
    (is (string= "format t"
                 (organon:inline-code-content
                  (find-if #'organon:inline-code-p nodes))))))

(test parse-inline-verbatim
  (let ((nodes (organon:parse-inline "The ~key~ is here")))
    (is-true (find-if #'organon:inline-verbatim-p nodes))
    (is (string= "key"
                 (organon:inline-verbatim-content
                  (find-if #'organon:inline-verbatim-p nodes))))))

(test parse-inline-strike
  (let ((nodes (organon:parse-inline "+deleted+ text")))
    (is-true (find-if #'organon:inline-strike-p nodes))
    (is (string= "deleted"
                 (organon:inline-strike-content
                  (find-if #'organon:inline-strike-p nodes))))))

(test parse-inline-link-with-desc
  (let ((nodes (organon:parse-inline "See [[https://example.com][the site]] now")))
    (let ((link (find-if #'organon:inline-link-p nodes)))
      (is-true link)
      (is (string= "https://example.com" (organon:inline-link-url link)))
      (is (string= "the site" (organon:inline-link-description link))))))

(test parse-inline-link-no-desc
  (let ((nodes (organon:parse-inline "Go to [[https://example.com]]")))
    (let ((link (find-if #'organon:inline-link-p nodes)))
      (is-true link)
      (is (string= "https://example.com" (organon:inline-link-url link)))
      (is (string= "https://example.com" (organon:inline-link-description link))))))

(test parse-inline-multiple
  (let ((nodes (organon:parse-inline "*bold* and /italic/ and =code=")))
    (is (= 5 (length nodes)))
    (is-true (organon:inline-bold-p (first nodes)))
    (is-true (organon:inline-text-p (second nodes)))
    (is-true (organon:inline-italic-p (third nodes)))
    (is-true (organon:inline-text-p (fourth nodes)))
    (is-true (organon:inline-code-p (fifth nodes)))))

(test parse-inline-no-markup
  (let ((nodes (organon:parse-inline "just plain text")))
    (is (= 1 (length nodes)))
    (is-true (organon:inline-text-p (first nodes)))
    (is (string= "just plain text" (organon:inline-text-content (first nodes))))))

(test emit-inline-round-trip
  "Parse then emit yields the same string."
  (let ((text "*bold* /italic/ =code= ~verb~ +strike+ [[url][desc]]"))
    (is (string= text (organon:emit-inline (organon:parse-inline text))))))

(test find-links-in-table-order
  (let ((doc (organon:parse-org
              "| [[file:first.org]] | Kind |
| Label | [[file:second.org]] |
|-------+------|
| Body | [[file:third.org]] |")))
    (is (equal '("file:first.org" "file:second.org" "file:third.org")
               (mapcar #'organon:inline-link-url (organon:find-links doc))))))

(test find-links-in-document
  (let ((doc (organon:parse-org
              "#+TITLE: Test

* Links

Check out [[https://clatter.example][clatter]] and [[https://crafterbin.example]].
")))
    (let ((links (organon:find-links doc)))
      (is (= 2 (length links)))
      (is (string= "https://clatter.example"
                   (organon:inline-link-url (first links))))
      (is (string= "clatter"
                   (organon:inline-link-description (first links)))))))
