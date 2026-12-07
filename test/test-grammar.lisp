;;;; test/test-grammar.lisp - parsector grammars, timestamps and limits

(in-package #:organon-tests)

(in-suite organon-tests)

(test headline-grammar
  (multiple-value-bind (level todo priority title tags)
      (organon::parse-headline-line "*** TODO [#B] Write tests   :code:lisp:")
    (is (= 3 level))
    (is (string= "TODO" todo))
    (is (string= "B" priority))
    (is (string= "Write tests" title))
    (is (equal '("code" "lisp") tags)))
  (multiple-value-bind (level todo priority title tags)
      (organon::parse-headline-line "* TODOS are not keywords :not tags")
    (is (= 1 level))
    (is (null todo))
    (is (null priority))
    (is (string= "TODOS are not keywords :not tags" title))
    (is (null tags)))
  (let ((organon:*todo-keywords* '("NEXT")))
    (is (string= "NEXT" (nth-value 1 (organon::parse-headline-line "** NEXT Thing"))))))

(test list-item-grammar
  (is (equal '(2 "1)" :on "done")
             (multiple-value-list (organon::list-item-match "  1) [X] done"))))
  (is (null (organon::list-item-match "* headline, not item")))
  (is (null (organon::list-item-match "1.5 litres")))
  (is (equal '(0 "-" nil "") (multiple-value-list (organon::list-item-match "-")))))

(test header-args-grammar
  (is (equal '(("results" . "output silent") ("var" . "x=1") ("exports" . ""))
             (organon::parse-header-args ":results output silent :var x=1 :exports"))))

(test parse-timestamps
  (let ((ts (parse-timestamp "<2026-12-10 Thu 09:00-10:30 .+1w/2w -2d>")))
    (is-true (timestamp-active-p ts))
    (is (equal '(2026 12 10 "Thu" 9 0 10 30)
               (list (timestamp-year ts) (timestamp-month ts) (timestamp-day ts)
                     (timestamp-day-name ts) (timestamp-hour ts) (timestamp-minute ts)
                     (timestamp-end-hour ts) (timestamp-end-minute ts))))
    (is (string= ".+1w/2w" (timestamp-repeater ts)))
    (is (string= "-2d" (timestamp-warning ts)))
    (is (string= "<2026-12-10 Thu 09:00-10:30 .+1w/2w -2d>" (emit-timestamp ts))))
  (let ((ts (parse-timestamp "[2026-12-05]")))
    (is-false (timestamp-active-p ts))
    (is (null (timestamp-hour ts))))
  (let ((range (parse-timestamp "<2026-12-10 Thu>--<2026-12-12 Sat>")))
    (is (= 12 (timestamp-day (timestamp-range-end range))))
    (is (= (* 2 86400) (- (timestamp-universal-time range t)
                          (timestamp-universal-time range)))))
  (is (null (parse-timestamp "<2026-13>")))
  (is (null (parse-timestamp "not a date"))))

(test planning-timestamps
  (let* ((doc (parse-org "* TODO Task
SCHEDULED: <2026-12-10 Thu +1w> DEADLINE: <2026-12-15 Tue -1d>"))
         (planning (headline-planning (first (find-headlines doc)))))
    (is (string= "+1w" (timestamp-repeater (planning-timestamp planning :scheduled))))
    (is (string= "-1d" (timestamp-warning (planning-timestamp planning :deadline))))))

(test inline-word-boundaries
  (is (= 1 (length (parse-inline "path/to/file and a*b*c"))))
  (let ((nodes (parse-inline "(*bold*) and \"/it/\" here")))
    (is-true (find-if #'inline-bold-p nodes))
    (is-true (find-if #'inline-italic-p nodes)))
  (is (= 1 (length (parse-inline "* not bold*"))))
  (let ((nodes (parse-inline "word[fn:1] and x[[https://a.example]]y")))
    (is-true (find-if #'inline-footnote-ref-p nodes))
    (is-true (find-if #'inline-link-p nodes))))

(test long-paragraph
  (let* ((text (with-output-to-string (o)
                 (dotimes (i 20000) (format o "word ~d *b~d* [[u~d][d]] " i i i))))
         (nodes (parse-inline text)))
    (is (= 20000 (count-if #'inline-bold-p nodes)))
    (is (= 20000 (count-if #'inline-link-p nodes)))
    (is (string= text (emit-inline nodes)))))
