;;;; grammar.lisp - parsector grammars for org lines and timestamps
;;;; The block-level loop in parse.lisp classifies lines with cheap
;;;; checks; these grammars then read the structure of a single line.

(in-package #:organon)

(defvar *todo-keywords* '("TODO" "DONE" "WAITING" "CANCELLED")
  "Words recognised as headline TODO states.")

(defparameter *parse-reads-strings*
  (handler-case (progn (p:parse (p:ok t) "") t)
    (error () nil))
  "True when parsector's PARSE accepts a string, which it reads directly
and faster than a string stream. Older parsectors only take streams.")

(defun run-grammar (parser string &key (start 0))
  "Run the parsector PARSER over STRING from START. Returns its value and
the index where it stopped, or NIL when the text does not match."
  (handler-case
      (if *parse-reads-strings*
          (p:parse parser string :start start)
          (with-input-from-string (stream string :start start)
            (values (p:parse parser stream) (+ start (file-position stream)))))
    (p:parser-error () nil)))

;;; Parsers built inside a LET! body are rebuilt every time the body
;;; runs, so every sub-parser below is built once, at load time, and
;;; character classes carry explicit messages.

(defparameter +blank-chars+ '(#\Space #\Tab))

(defparameter *blank* (p:char-in +blank-chars+ "blank"))
(defparameter *blanks* (p:collect *blank*))
(defparameter *blanks1* (p:collect1 *blank*))
(defparameter *non-blank* (p:none-of +blank-chars+ "non-blank"))
(defparameter *any-char* (p:any-char))
(defparameter *rest-of-line* (p:collect-into-string *any-char*))
(defparameter *blank-or-end* (p:or! *blank* (p:eof)))
(defparameter *digit* (p:char-if #'digit-char-p "digit"))

(defun text1 (char-parser)
  "One or more characters from CHAR-PARSER, as a string."
  (p:let! ((chars (p:collect1 char-parser)))
    (p:ok (coerce chars 'string))))

(defparameter *digits* (text1 *digit*))

(defun fixed-digits (n)
  (p:let! ((chars (p:parse-count n *digit*)))
    (p:ok (parse-integer (coerce chars 'string)))))

;;; --- Headlines ---

(defun tag-char-p (c)
  (or (alphanumericp c) (member c '(#\_ #\@ #\# #\%))))

(defparameter *tags-grammar*
  (let ((tag (p:prog1! (text1 (p:char-if #'tag-char-p "tag character")) (p:char-of #\: "':'"))))
    (p:progn! (p:char-of #\: "':'") (p:prog1! (p:collect1 tag) (p:eof)))))

(defparameter *todo-word*
  (p:try! (p:let! ((word (text1 *non-blank*)))
            (if (member word *todo-keywords* :test #'string=)
                (p:ok word)
                (p:fail "TODO keyword")))))

(defparameter *headline-grammar*
  (let ((stars (p:prog1! (p:collect1 (p:char-of #\* "'*'")) *blanks1*))
        (todo (p:optional (p:prog1! *todo-word* *blanks*)))
        (priority (p:optional
                   (p:prog1! (p:between (p:string-of "[#")
                                        (p:char-if #'alpha-char-p "priority letter")
                                        (p:char-of #\] "']'"))
                             *blanks*))))
    (p:let! ((level stars)
             (todo todo)
             (priority priority))
      (p:ok (list (length level) todo (and priority (string priority)))))))

(defun split-headline-tags (text)
  "Split \"Title  :a:b:\" into (values \"Title\" (\"a\" \"b\"))."
  (let* ((text (string-right-trim '(#\Space #\Tab) text))
         (space (position-if #'whitespacep text :from-end t))
         (tags (and (plusp (length text))
                    (char= #\: (char text (1- (length text))))
                    (run-grammar *tags-grammar* (if space (subseq text (1+ space)) text)))))
    (cond ((null tags) (values text nil))
          (space (values (string-right-trim '(#\Space #\Tab) (subseq text 0 space)) tags))
          (t (values "" tags)))))

(defun parse-headline-line (line)
  "Parse a headline LINE, returning (values level todo priority title tags)."
  (multiple-value-bind (result end) (run-grammar *headline-grammar* line)
    (if result
        (multiple-value-bind (title tags) (split-headline-tags (subseq line end))
          (destructuring-bind (level todo priority) result
            (values level todo priority title tags)))
        (let ((level (line-headline-level line)))
          (values level nil nil (trim (subseq line level)) nil)))))

;;; --- List items ---

(defparameter *list-item-grammar*
  (let ((bullet (p:prog1! (p:or! (p:let! ((c (p:char-in "-+*" "bullet"))) (p:ok (string c)))
                                 (p:let! ((n *digits*)
                                          (d (p:char-in ".)" "'.' or ')'")))
                                   (p:ok (format nil "~a~a" n d))))
                          *blank-or-end*))
        (checkbox (p:optional
                   (p:prog1! (p:between (p:char-of #\[ "'['")
                                        (p:char-in " xX-" "checkbox state")
                                        (p:char-of #\] "']'"))
                             *blank-or-end*))))
    (p:let! ((indent *blanks*)
             (bullet bullet)
             (checkbox checkbox))
      (p:ok (list (length indent) bullet checkbox)))))

(defun list-item-match (line)
  "When LINE is a list item, return (values indent bullet checkbox text)."
  (let ((start (indentation line)))
    (when (and (< start (length line))
               (let ((c (char line start)))
                 (or (find c "-+") (digit-char-p c) (and (char= c #\*) (> start 0)))))
      (multiple-value-bind (result end) (run-grammar *list-item-grammar* line)
        (when result
          (destructuring-bind (indent bullet checkbox) result
           (values indent bullet
                  (case checkbox
                    ((nil) nil)
                    (#\Space :off)
                    (#\- :trans)
                    (t :on))
                  (trim (subseq line end)))))))))

;;; --- Keywords and header arguments ---

(defparameter *keyword-grammar*
  (let ((key (p:progn! *blanks* (p:string-of "#+")
                       (text1 (p:none-of '(#\: #\Space #\Tab) "keyword character"))))
        (colon (p:char-of #\: "':'")))
    (p:prog1! key colon)))

(defun keyword-line (line)
  "Return (values key value) when LINE is #+KEY: VALUE."
  (when (prefix-p "#+" line)
    (multiple-value-bind (key end) (run-grammar *keyword-grammar* line)
      (when key (values key (trim (subseq line end)))))))

(defparameter *header-args-grammar*
  (let* ((word (p:let! ((c (p:none-of '(#\: #\Space #\Tab) "value"))
                        (cs (p:collect *non-blank*)))
                 (p:ok (coerce (cons c cs) 'string))))
         (key (p:progn! (p:char-of #\: "':'") (text1 *non-blank*)))
         (words (p:collect (p:try! (p:progn! *blanks1* word))))
         (arg (p:let! ((key key)
                       (words words))
                (p:progn! *blanks*
                          (p:ok (cons key (format nil "~{~a~^ ~}" words)))))))
    (p:progn! *blanks* (p:collect arg))))

(defun parse-header-args (string)
  "Parse \":key value :key2 value2\" into ((\"key\" . \"value\") ...)."
  (run-grammar *header-args-grammar* string))

;;; --- Timestamps ---

(defparameter *clock-grammar*
  (let ((minute (p:progn! (p:char-of #\: "':'") (fixed-digits 2))))
    (p:let! ((hour *digits*)
             (minute minute))
      (p:ok (cons (parse-integer hour) minute)))))

(defparameter *timestamp-modifier-grammar*
  (let ((mark (p:or! (p:try! (p:string-of "++")) (p:try! (p:string-of ".+"))
                     (p:try! (p:string-of "--")) (p:try! (p:string-of "+"))
                     (p:try! (p:string-of "-"))))
        (unit-parser (p:char-in "hdwmy" "time unit"))
        (limit (p:optional (p:progn! (p:char-of #\/ "'/'") *digits*))))
    (p:let! ((mark mark)
             (n *digits*)
             (unit unit-parser)
             (limit limit)
             (limit-unit (if limit unit-parser (p:ok nil))))
      (p:ok (format nil "~a~a~a~@[/~a~]~@[~a~]" mark n unit limit limit-unit)))))

(defun timestamp-grammar (open close)
  (let ((year (p:progn! (p:char-of open) (fixed-digits 4)))
        (two (p:progn! (p:char-of #\- "'-'") (fixed-digits 2)))
        (day-name (p:optional (p:progn! *blanks1* (text1 (p:char-if #'alpha-char-p "day name")))))
        (start (p:optional (p:progn! *blanks1* *clock-grammar*)))
        (end (p:optional (p:progn! (p:char-of #\- "'-'") *clock-grammar*)))
        (modifiers (p:collect (p:try! (p:progn! *blanks1* *timestamp-modifier-grammar*))))
        (closing (p:progn! *blanks* (p:char-of close))))
    (p:let! ((year year)
             (month two)
             (day two)
             (day-name day-name)
             (start start)
             (end end)
             (modifiers modifiers))
      (p:progn! closing
                (p:ok (make-org-timestamp
                       :active-p (char= open #\<)
                       :year year :month month :day day :day-name day-name
                       :hour (car start) :minute (cdr start)
                       :end-hour (car end) :end-minute (cdr end)
                       :repeater (find-if (lambda (m) (find (char m 0) "+.")) modifiers)
                       :warning (find #\- modifiers :key (lambda (m) (char m 0)))))))))

(defparameter *timestamp-grammar*
  (let* ((one (p:or! (timestamp-grammar #\< #\>) (timestamp-grammar #\[ #\])))
         (second (p:optional (p:progn! (p:string-of "--") one)))
         (end (p:progn! *blanks* (p:eof))))
    (p:let! ((first one)
             (second second))
      (p:progn! end
                (progn (when second (setf (timestamp-range-end first) second))
                       (p:ok first))))))

(defun parse-timestamp (string)
  "Parse an org timestamp such as <2026-12-10 Thu 09:00-10:00 +1w -2d>,
[2026-12-10 Thu], or a <...>--<...> range. Returns an ORG-TIMESTAMP, or
NIL when STRING is not a timestamp."
  (and (stringp string) (run-grammar *timestamp-grammar* (trim string))))

(defun timestamp-universal-time (timestamp &optional end)
  "Universal time (local time zone) of TIMESTAMP's start, or with END its end time."
  (let ((ts (if (and end (timestamp-range-end timestamp))
                (timestamp-range-end timestamp)
                timestamp)))
    (encode-universal-time 0
                           (or (and end (timestamp-end-minute ts)) (timestamp-minute ts) 0)
                           (or (and end (timestamp-end-hour ts)) (timestamp-hour ts) 0)
                           (timestamp-day ts) (timestamp-month ts) (timestamp-year ts))))

(defun emit-timestamp (timestamp)
  "Org text for TIMESTAMP."
  (labels ((one (ts)
             (format nil "~a~4,'0d-~2,'0d-~2,'0d~@[ ~a~]~@[ ~a~]~@[ ~a~]~@[ ~a~]~a"
                     (if (timestamp-active-p ts) "<" "[")
                     (timestamp-year ts) (timestamp-month ts) (timestamp-day ts)
                     (timestamp-day-name ts)
                     (and (timestamp-hour ts)
                          (format nil "~2,'0d:~2,'0d~@[-~a~]"
                                  (timestamp-hour ts) (timestamp-minute ts)
                                  (and (timestamp-end-hour ts)
                                       (format nil "~2,'0d:~2,'0d"
                                               (timestamp-end-hour ts) (timestamp-end-minute ts)))))
                     (timestamp-repeater ts) (timestamp-warning ts)
                     (if (timestamp-active-p ts) ">" "]"))))
    (format nil "~a~@[--~a~]" (one timestamp)
            (and (timestamp-range-end timestamp) (one (timestamp-range-end timestamp))))))

(defun planning-timestamp (planning which)
  "The :scheduled, :deadline or :closed timestamp of PLANNING as an ORG-TIMESTAMP."
  (and planning
       (parse-timestamp (ecase which
                          (:scheduled (planning-scheduled planning))
                          (:deadline (planning-deadline planning))
                          (:closed (planning-closed planning))))))
