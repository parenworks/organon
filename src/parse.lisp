;;;; parse.lisp - Parse org-mode text into an AST
;;;; Lines are held in a vector and every parser returns
;;;; (values node next-index), so parsing is linear in file size.

(in-package #:organon)

(defvar *todo-keywords* '("TODO" "DONE" "WAITING" "CANCELLED")
  "Words recognised as headline TODO states.")

;;; --- Line helpers ---

(defun whitespacep (c)
  (member c '(#\Space #\Tab #\Newline #\Return)))

(defun blank-line-p (line)
  (every #'whitespacep line))

(defun indentation (line)
  (or (position-if-not #'whitespacep line) (length line)))

(defun trim (string)
  (string-trim '(#\Space #\Tab #\Return) string))

(defun prefix-p (prefix line)
  "T when LINE, ignoring indentation, starts with PREFIX (case-insensitive)."
  (let* ((start (indentation line))
         (end (+ start (length prefix))))
    (and (<= end (length line))
         (string-equal prefix line :start2 start :end2 end))))

(defun join-lines (lines)
  (format nil "~{~a~^~%~}" lines))

;;; --- Headlines ---

(defun line-headline-level (line)
  "Return the headline level (asterisk count) for LINE, or NIL."
  (let ((pos (position #\* line :test-not #'char=)))
    (and pos (plusp pos)
         (char= (char line pos) #\Space)
         pos)))

(defun parse-headline-line (line)
  "Parse a headline LINE, returning (values level todo priority title tags)."
  (let* ((level (line-headline-level line))
         (rest (trim (subseq line level)))
         (todo nil) (priority nil) (tags nil))
    (let ((space (position #\Space rest)))
      (when (and space (member (subseq rest 0 space) *todo-keywords*
                               :test #'string=))
        (setf todo (subseq rest 0 space))
        (setf rest (trim (subseq rest (1+ space))))))
    (when (and (> (length rest) 3)
               (string= rest "[#" :end1 2)
               (alpha-char-p (char rest 2))
               (char= (char rest 3) #\]))
      (setf priority (string (char rest 2)))
      (setf rest (trim (subseq rest 4))))
    (let ((tag-end (1- (length rest))))
      (when (and (> tag-end 0) (char= (char rest tag-end) #\:))
        (let ((tag-start (position #\Space rest :from-end t)))
          (when (and tag-start
                     (char= (char rest (1+ tag-start)) #\:)
                     (< (1+ tag-start) tag-end)
                     (every (lambda (c) (or (alphanumericp c)
                                            (member c '(#\_ #\- #\@ #\# #\% #\:))))
                            (subseq rest (1+ tag-start))))
            (setf tags (remove "" (split-sequence:split-sequence
                                   #\: (subseq rest (1+ tag-start)))
                               :test #'string=))
            (setf rest (trim (subseq rest 0 tag-start)))))))
    (values level todo priority rest tags)))

(defun planning-line-p (line)
  "T when LINE starts with SCHEDULED:, DEADLINE:, or CLOSED:."
  (and (stringp line)
       (or (prefix-p "SCHEDULED:" line)
           (prefix-p "DEADLINE:" line)
           (prefix-p "CLOSED:" line))))

(defun extract-org-timestamp (line prefix)
  "Extract the <...> or [...] timestamp after PREFIX in LINE."
  (let ((start (search prefix line)))
    (when start
      (let ((ts-start (position-if-not #'whitespacep line
                                       :start (+ start (length prefix)))))
        (when (and ts-start (member (char line ts-start) '(#\< #\[)))
          (let ((ts-end (position (if (char= (char line ts-start) #\<) #\> #\])
                                  line :start ts-start)))
            (when ts-end
              (subseq line ts-start (1+ ts-end)))))))))

(defun merge-planning (planning line)
  (let ((p (or planning (make-planning))))
    (let ((s (extract-org-timestamp line "SCHEDULED:"))
          (d (extract-org-timestamp line "DEADLINE:"))
          (c (extract-org-timestamp line "CLOSED:")))
      (when s (setf (planning-scheduled p) s))
      (when d (setf (planning-deadline p) d))
      (when c (setf (planning-closed p) c)))
    p))

(defun parse-headline (lines i)
  "Parse the headline at LINES[I] with its planning, properties and children."
  (multiple-value-bind (level todo priority title tags)
      (parse-headline-line (aref lines i))
    (let ((n (length lines))
          (j (1+ i))
          (planning nil)
          (properties nil))
      (loop while (and (< j n) (planning-line-p (aref lines j)))
            do (setf planning (merge-planning planning (aref lines j)))
               (incf j))
      (when (and (< j n)
                 (string-equal (trim (aref lines j)) ":PROPERTIES:")
                 (drawer-end lines j))
        (multiple-value-setq (properties j) (parse-drawer lines j)))
      (multiple-value-bind (children next) (parse-nodes lines j level)
        (values (make-headline :level level :todo todo :priority priority
                               :title title :tags tags :children children
                               :planning planning :properties properties)
                next)))))

;;; --- Blocks and keywords ---

(defun block-begin-type (line)
  "Return the upcased type if LINE is #+BEGIN_<type>, else NIL."
  (when (prefix-p "#+BEGIN_" line)
    (let* ((start (+ (indentation line) 8))
           (end (or (position-if #'whitespacep line :start start)
                    (length line))))
      (when (> end start)
        (string-upcase (subseq line start end))))))

(defun parse-block (lines i)
  "Parse the #+BEGIN_<type> block at LINES[I].
SRC blocks become code-block nodes; all others become org-block nodes."
  (let* ((line (aref lines i))
         (type (block-begin-type line))
         (args (trim (subseq line (+ (indentation line) 8 (length type)))))
         (end-marker (concatenate 'string "#+END_" type))
         (n (length lines))
         (j (1+ i))
         (content '()))
    (loop while (and (< j n)
                     (not (string-equal (trim (aref lines j)) end-marker)))
          do (push (aref lines j) content)
             (incf j))
    (let ((text (join-lines (nreverse content)))
          (next (min n (1+ j))))
      (values (if (string= type "SRC")
                  (let ((parts (remove "" (split-sequence:split-sequence
                                           #\Space args)
                                       :test #'string=)))
                    (make-code-block :language (first parts)
                                     :params (rest parts)
                                     :content text))
                  (make-org-block :block-type type :content text))
              next))))

(defun keyword-line (line)
  "Return (values key value) when LINE is #+KEY: VALUE."
  (when (prefix-p "#+" line)
    (let* ((start (+ (indentation line) 2))
           (colon (position #\: line :start start)))
      (when (and colon (> colon start)
                 (not (find-if #'whitespacep line :start start :end colon)))
        (values (subseq line start colon)
                (trim (subseq line (1+ colon))))))))

(defun parse-header-args (string)
  "Parse \":key value :key2 value2\" into ((\"key\" . \"value\") ...)."
  (let ((pairs '()))
    (dolist (token (remove "" (split-sequence:split-sequence #\Space string)
                           :test #'string=))
      (if (and (> (length token) 1) (char= (char token 0) #\:))
          (push (cons (subseq token 1) "") pairs)
          (if pairs
              (setf (cdr (first pairs))
                    (if (string= (cdr (first pairs)) "")
                        token
                        (concatenate 'string (cdr (first pairs)) " " token)))
              (push (cons token "") pairs))))
    (nreverse pairs)))

(defun parse-affiliated (lines i)
  "Parse #+NAME: / #+HEADER: lines. When they precede a block, attach
them to it; otherwise LINES[I] is an ordinary keyword."
  (let ((n (length lines)) (j i) (name nil) (headers '()))
    (loop while (< j n)
          do (multiple-value-bind (key value) (keyword-line (aref lines j))
               (cond ((and key (string-equal key "NAME")) (setf name value))
                     ((and key (string-equal key "HEADER"))
                      (setf headers (append headers (parse-header-args value))))
                     (t (loop-finish))))
             (incf j))
    (if (and (< j n) (block-begin-type (aref lines j)))
        (multiple-value-bind (node next) (parse-block lines j)
          (when headers
            (if (code-block-p node)
                (setf (code-block-header-params node) headers)
                (setf (org-block-header-params node) headers)))
          (values (if name (make-named-block :name name :block node) node)
                  next))
        (multiple-value-bind (key value) (keyword-line (aref lines i))
          (values (make-org-keyword :key key :value value) (1+ i))))))

;;; --- Drawers ---

(defun line-drawer-name (line)
  "Return NAME when LINE is a :NAME: drawer opener (not :END:)."
  (let ((s (trim line)))
    (when (and (> (length s) 2)
               (char= (char s 0) #\:)
               (char= (char s (1- (length s))) #\:)
               (every (lambda (c) (or (alphanumericp c) (member c '(#\_ #\-))))
                      (subseq s 1 (1- (length s))))
               (not (string-equal s ":END:")))
      (subseq s 1 (1- (length s))))))

(defun drawer-end (lines i)
  "Index of the :END: closing the drawer at LINES[I], or NIL."
  (loop for j from (1+ i) below (length lines)
        for line = (aref lines j)
        when (line-headline-level line) return nil
        when (string-equal (trim line) ":END:") return j))

(defun parse-properties (lines)
  (let ((props '()))
    (dolist (line lines (nreverse props))
      (let ((s (trim line)))
        (when (and (> (length s) 1) (char= (char s 0) #\:))
          (let ((colon (position #\: s :start 1)))
            (when (and colon (> colon 1))
              (push (cons (subseq s 1 colon) (trim (subseq s (1+ colon))))
                    props))))))))

(defun parse-drawer (lines i)
  "Parse the drawer at LINES[I]. :PROPERTIES: becomes a property-drawer."
  (let ((name (line-drawer-name (aref lines i)))
        (end (drawer-end lines i))
        (body '()))
    (loop for j from (1+ i) below end
          do (push (aref lines j) body))
    (setf body (nreverse body))
    (values (if (string-equal name "PROPERTIES")
                (make-property-drawer :properties (parse-properties body))
                (make-drawer :name name :content (join-lines body)))
            (1+ end))))

;;; --- Footnotes ---

(defun footnote-definition-start (line)
  "Return (values label text) when LINE starts with [fn:label]."
  (when (and (> (length line) 4) (string= "[fn:" line :end2 4))
    (let ((close (position #\] line :start 4)))
      (when (and close (> close 4))
        (values (subseq line 4 close) (trim (subseq line (1+ close))))))))

(defun parse-footnote-definition (lines i)
  (multiple-value-bind (label text) (footnote-definition-start (aref lines i))
    (let ((n (length lines)) (j (1+ i)) (body (list text)))
      (loop while (and (< j n)
                       (not (blank-line-p (aref lines j)))
                       (not (line-headline-level (aref lines j)))
                       (not (footnote-definition-start (aref lines j))))
            do (push (trim (aref lines j)) body)
               (incf j))
      (values (make-footnote-definition
               :label label
               :text (join-lines (remove "" (nreverse body) :test #'string=)))
              j))))

;;; --- Lists ---

(defun list-item-match (line)
  "When LINE is a list item, return (values indent bullet checkbox text)."
  (let ((ind (indentation line))
        (len (length line))
        (bullet-end nil))
    (when (< ind len)
      (let ((c (char line ind)))
        (cond ((member c '(#\- #\+)) (setf bullet-end (1+ ind)))
              ((and (char= c #\*) (> ind 0)) (setf bullet-end (1+ ind)))
              ((digit-char-p c)
               (let ((p (position-if-not #'digit-char-p line :start ind)))
                 (when (and p (member (char line p) '(#\. #\))))
                   (setf bullet-end (1+ p))))))))
    (when (and bullet-end
               (or (= bullet-end len) (whitespacep (char line bullet-end))))
      (let ((rest (if (< bullet-end len) (subseq line (1+ bullet-end)) ""))
            (checkbox nil))
        (when (and (>= (length rest) 3)
                   (char= (char rest 0) #\[)
                   (char= (char rest 2) #\])
                   (member (char rest 1) '(#\Space #\X #\x #\-))
                   (or (= (length rest) 3) (char= (char rest 3) #\Space)))
          (setf checkbox (case (char rest 1)
                           (#\Space :off)
                           (#\- :trans)
                           (t :on))
                rest (if (> (length rest) 3) (subseq rest 4) "")))
        (values ind (subseq line ind bullet-end) checkbox (trim rest))))))

(defun list-item-indent (line)
  (values (list-item-match line)))

(defun parse-list (lines i)
  "Parse the (possibly nested) list starting at LINES[I]."
  (let* ((n (length lines))
         (indent (list-item-indent (aref lines i)))
         (ordered (digit-char-p (char (aref lines i) indent)))
         (items '())
         (j i))
    (loop while (< j n)
          do (multiple-value-bind (ind bullet checkbox text)
                 (list-item-match (aref lines j))
               (unless (and ind (= ind indent)
                            (eq (and ordered t)
                                (and (digit-char-p (char bullet 0)) t)))
                 (loop-finish))
               (let ((body (list text)) (children '()))
                 (incf j)
                 (loop while (< j n)
                       do (let ((line (aref lines j)))
                            (cond
                              ((blank-line-p line)
                               (let ((k (1+ j)))
                                 (if (and (< k n)
                                          (not (blank-line-p (aref lines k)))
                                          (or (> (indentation (aref lines k)) indent)
                                              (eql (list-item-indent (aref lines k))
                                                   indent)))
                                     (setf j k)
                                     (loop-finish))))
                              ((<= (indentation line) indent) (loop-finish))
                              ((list-item-indent line)
                               (multiple-value-bind (sub next) (parse-list lines j)
                                 (push sub children)
                                 (setf j next)))
                              (t (push (trim line) body)
                                 (incf j)))))
                 (let* ((full (join-lines (remove "" (reverse body) :test #'string=)))
                        (sep (and (not ordered) (search " :: " full)))
                        (tag (and sep (subseq full 0 sep))))
                   (push (make-list-item :bullet bullet
                                         :checkbox checkbox
                                         :tag tag
                                         :text (if sep (subseq full (+ sep 4)) full)
                                         :children (nreverse children))
                         items)))))
    (values (make-list-node :ordered-p (and ordered t) :items (nreverse items))
            j)))

;;; --- Tables ---

(defun table-separator-p (line)
  "T for a rule row like |---+---|."
  (and (> (length line) 1) (char= (char line 1) #\-)))

(defun table-cells (line)
  (mapcar #'trim (split-sequence:split-sequence #\| (string-trim "|" line))))

(defun parse-table (lines i)
  "Parse a table. Rows above the first rule row become the header."
  (let ((n (length lines)) (j i) (rows '()) (header nil))
    (loop while (and (< j n) (prefix-p "|" (aref lines j)))
          do (let ((line (trim (aref lines j))))
               (if (table-separator-p line)
                   (when (and (null header) rows)
                     (setf header (nreverse rows) rows '()))
                   (push (table-cells line) rows)))
             (incf j))
    (values (make-table :header header :rows (nreverse rows)) j)))

;;; --- Paragraphs ---

(defun element-start-p (lines i)
  "T when LINES[I] begins an element other than a paragraph."
  (let ((line (aref lines i)))
    (or (line-headline-level line)
        (prefix-p "#" line)
        (prefix-p "|" line)
        (list-item-indent line)
        (footnote-definition-start line)
        (and (line-drawer-name line) (drawer-end lines i)))))

(defun parse-paragraph (lines i)
  (let ((n (length lines)) (j (1+ i)) (body (list (aref lines i))))
    (loop while (and (< j n)
                     (not (blank-line-p (aref lines j)))
                     (not (element-start-p lines j)))
          do (push (aref lines j) body)
             (incf j))
    (values (make-paragraph :text (join-lines (nreverse body))) j)))

;;; --- Main parser ---

(defun parse-one (lines i)
  "Parse the element at LINES[I]. Returns (values node-or-nil next-index)."
  (let ((line (aref lines i)))
    (cond
      ((blank-line-p line) (values nil (1+ i)))
      ((line-headline-level line) (parse-headline lines i))
      ((block-begin-type line) (parse-block lines i))
      ((let ((key (keyword-line line)))
         (and key (member key '("NAME" "HEADER") :test #'string-equal)))
       (parse-affiliated lines i))
      ((keyword-line line)
       (multiple-value-bind (key value) (keyword-line line)
         (values (make-org-keyword :key key :value value) (1+ i))))
      ((char= (char line 0) #\#)
       (values (make-comment :text (subseq line 1)) (1+ i)))
      ((prefix-p "|" line) (parse-table lines i))
      ((list-item-indent line) (parse-list lines i))
      ((footnote-definition-start line) (parse-footnote-definition lines i))
      ((and (line-drawer-name line) (drawer-end lines i)) (parse-drawer lines i))
      (t (parse-paragraph lines i)))))

(defun parse-nodes (lines start parent-level)
  "Parse elements from START until a headline of PARENT-LEVEL or shallower.
Returns (values nodes next-index)."
  (let ((n (length lines)) (i start) (nodes '()))
    (loop while (< i n)
          do (let ((level (line-headline-level (aref lines i))))
               (when (and level (<= level parent-level)) (loop-finish))
               (multiple-value-bind (node next) (parse-one lines i)
                 (when node (push node nodes))
                 (setf i next))))
    (values (nreverse nodes) i)))

(defun parse-org (text)
  "Parse org-mode TEXT into a document AST."
  (let ((lines (map 'vector (lambda (l) (string-right-trim '(#\Return) l))
                    (split-sequence:split-sequence #\Newline text))))
    (make-document :children (values (parse-nodes lines 0 0)))))

(defun parse-org-file (pathname)
  "Parse the org file at PATHNAME into a document AST."
  (parse-org (alexandria:read-file-into-string pathname
                                               :external-format :utf-8)))
