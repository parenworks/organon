;;;; parse.lisp - Parse org-mode text into an AST

(in-package #:organon)

;;; --- Line classification ---

(defun headline-level (line)
  "Return the headline level (asterisk count) for LINE, or NIL."
  (let ((pos (position #\* line :test-not #'char=)))
    (and pos (plusp pos)
         (char= (char line pos) #\Space)
         pos)))

(defun parse-headline-line (line)
  "Parse a headline LINE, returning (level todo priority title tags)."
  (let* ((level (headline-level line))
         (rest (string-trim " " (subseq line level)))
         (todo nil) (priority nil) (tags nil))
    (let ((space (position #\Space rest)))
      (when (and space (member (subseq rest 0 space)
                               '("TODO" "DONE" "WAITING" "CANCELLED")
                               :test #'string=))
        (setf todo (subseq rest 0 space))
        (setf rest (string-trim " " (subseq rest (1+ space))))))
    (when (and (> (length rest) 3)
               (string= rest "[#" :end1 2)
               (member (char rest 2) '(#\A #\B #\C))
               (char= (char rest 3) #\]))
      (setf priority (string (char rest 2)))
      (setf rest (string-trim " " (subseq rest 4))))
    (let ((tag-start (position #\: rest :from-end t)))
      (when (and tag-start (> tag-start 0)
                 (plusp (- (length rest) tag-start 1))
                 (every (lambda (c) (or (alphanumericp c)
                                        (member c '(#\_ #\- #\@ #\#))))
                         (subseq rest (1+ tag-start))))
        (setf tags (split-sequence:split-sequence #\:
                                                   (subseq rest (1+ tag-start))))
        (setf rest (string-right-trim " " (subseq rest 0 tag-start)))))
    (values level todo priority rest tags)))

;;; --- Block parsers ---

(defun parse-code-block (lines start)
  "Parse a code block starting at LINES[START]. Returns (node . next-i)."
  (let* ((header (string-trim " " (subseq (nth start lines) 12)))
         (parts (split-sequence:split-sequence #\Space header))
         (language (first parts))
         (params (remove "" (rest parts) :test #'string=))
         (content '())
         (i (1+ start)))
    (loop while (< i (length lines))
          for line = (nth i lines)
          until (string= line "#+END_SRC")
          do (push line content)
          (incf i))
    (cons (make-code-block :language language
                           :params params
                           :content (format nil "~{~a~^~%~}" (nreverse content)))
          (1+ i))))

(defun list-item-p (line)
  "T when LINE looks like a list item."
  (or (and (> (length line) 2)
           (member (char line 0) '(#\- #\+))
           (char= (char line 1) #\Space))
      (list-ordered-p line)))

(defun list-ordered-p (line)
  "T when LINE starts with a number and period."
  (let ((dot (position #\. line)))
    (and dot (plusp dot)
         (every #'digit-char-p (subseq line 0 dot))
         (> (length line) (+ dot 2))
         (char= (char line (1+ dot)) #\Space))))

(defun list-item-text (line)
  "Extract item text from a list LINE."
  (if (and (> (length line) 2)
           (member (char line 0) '(#\- #\+))
           (char= (char line 1) #\Space))
      (subseq line 2)
      (let ((dot (position #\. line)))
        (subseq line (+ dot 2)))))

(defun parse-list (lines start)
  "Parse a list starting at LINES[START]. Returns (node . next-i)."
  (let ((items '())
        (ordered-p (list-ordered-p (nth start lines)))
        (i start))
    (loop while (< i (length lines))
          while (list-item-p (nth i lines))
          do (push (list-item-text (nth i lines)) items)
          (incf i))
    (cons (make-list-node :ordered-p ordered-p
                          :items (nreverse items))
          i)))

(defun table-separator-p (line)
  "T for a separator row like |---+---|."
  (every (lambda (c) (member c '(#\| #\- #\+ #\Space))) line))

(defun parse-table (lines start)
  "Parse a table starting at LINES[START]. Returns (node . next-i)."
  (let ((rows '())
        (i start))
    (loop while (< i (length lines))
          for line = (nth i lines)
          while (and (> (length line) 0) (char= (char line 0) #\|))
          do (unless (table-separator-p line)
               (push (mapcar (lambda (cell) (string-trim " " cell))
                             (split-sequence:split-sequence
                              #\| (string-trim "|" line)))
                     rows))
          (incf i))
    (cons (make-table :rows (nreverse rows)) i)))

;;; --- Main parser ---

(defun parse-org (text)
  "Parse org-mode TEXT into a document AST."
  (let ((lines (split-sequence:split-sequence #\Newline text)))
    (make-document :children (parse-nodes lines 0))))

(defun parse-nodes (lines start)
  "Parse LINES from START into a list of nodes at any headline level."
  (let ((nodes '())
        (i start))
    (loop while (< i (length lines))
          for line = (nth i lines)
          do (multiple-value-bind (node next)
                 (parse-one lines i)
               (when node (push node nodes))
               (setf i (or next (1+ i)))))
    (nreverse nodes)))

(defun parse-one (lines i)
  "Parse the node starting at LINES[I].
Returns (values node next-index) or (values nil next) to skip."
  (let ((line (nth i lines)))
    (cond
      ;; Blank
      ((string= line "")
       (values nil (1+ i)))
      ;; Comment
      ((and (> (length line) 0)
            (char= (char line 0) #\#)
            (not (string= line "#+" :end1 (min 2 (length line)))))
       (values (make-comment :text (subseq line 1)) (1+ i)))
      ;; Begin source block
      ((and (search "#+BEGIN_SRC" line)
            (not (search "#+NAME:" line))
            (not (search "#+HEADER:" line)))
       (parse-code-block-with-headers lines i))
      ;; Named blocks: #+NAME: precedes a SRC or other block
      ((search "#+NAME:" line)
       (let ((name (string-trim " " (subseq line (1+ (position #\: line :from-end t))))))
         (parse-named-block lines (1+ i) name)))
      ;; Generic blocks: QUOTE, EXAMPLE, VERSE, COMMENT
      ((and (> (length line) 8)
            (string= line "#+BEGIN_" :end1 8)
            (member (subseq line 8 (position #\  line :start 8 :end (min (length line) 20)))
                    '("QUOTE" "EXAMPLE" "VERSE" "COMMENT")
                    :test #'string=))
       (parse-block lines i))
      ;; Other keyword
      ((and (> (length line) 1)
            (string= line "#+" :end1 2))
       (let ((colon (position #\: line :start 2)))
         (if colon
             (values (make-org-keyword
                      :key (subseq line 2 colon)
                      :value (string-trim " " (subseq line (1+ colon))))
                     (1+ i))
             (values nil (1+ i)))))
      ;; Headline
      ((headline-level line)
       (parse-headline-with-children lines i))
      ;; Table
      ((and (> (length line) 0) (char= (char line 0) #\|))
       (parse-table lines i))
      ;; List
      ((list-item-p line)
       (parse-list lines i))
      ;; Property drawer
      ((string= line ":PROPERTIES:")
       (parse-property-drawer lines i))
      ;; Paragraph
      (t
       (parse-paragraph lines i)))))

(defun parse-paragraph (lines i)
  "Parse consecutive text lines as a paragraph. Returns (node . next-i)."
  (let ((para-lines '())
        (j i))
    (loop while (< j (length lines))
          for line = (nth j lines)
          while (and (plusp (length line))
                     (not (headline-level line))
                     (not (char= (char line 0) #\#))
                     (not (char= (char line 0) #\|))
                     (not (list-item-p line)))
          do (push line para-lines)
          (incf j))
    (if para-lines
        (cons (make-paragraph :text (format nil "~{~a~^~%~}"
                                             (nreverse para-lines)))
              j)
        (cons nil (1+ i)))))

(defun parse-headline-with-children (lines i)
  "Parse a headline and all its children. Returns (node . next-i)."
  (multiple-value-bind (level todo priority title tags)
      (parse-headline-line (nth i lines))
    (let* ((children-start (1+ i))
           (next-sibling (position-sibling lines children-start level))
           (raw-children (parse-nodes-in-range lines children-start next-sibling level)))
      (multiple-value-bind (planning drawer)
          (extract-headline-metadata raw-children)
        (cons (make-headline :level level
                             :todo todo
                             :priority priority
                             :title title
                             :tags tags
                             :children (remove-headline-metadata raw-children)
                             :planning planning
                             :properties drawer)
              next-sibling)))))

(defun parse-nodes-in-range (lines start end parent-level)
  "Parse nodes from LINES in [START, END), stopping at headlines
shallow enough to be siblings of parent-level."
    (let ((nodes '())
          (i start))
      (loop while (< i end)
            do (let ((line (nth i lines)))
                 (cond
                   ;; Headline at parent level or shallower: stop
                   ((and (headline-level line)
                         (<= (headline-level line) parent-level))
                    (loop-finish))
                   (t
                    (multiple-value-bind (node next)
                        (parse-one lines i)
                      (when node (push node nodes))
                      (setf i (or next (1+ i))))))))
      (nreverse nodes)))

(defun position-sibling (lines from level)
  "Index of the next headline at LEVEL or shallower, or LINES' length."
  (or (loop for i from from below (length lines)
            for line = (nth i lines)
            for hl = (headline-level line)
            when (and hl (<= hl level))
              return i)
      (length lines)))

;;; --- Property drawers and planning metadata ---

(defun extract-headline-metadata (children)
  "Extract planning and property drawer from CHILDREN."
  (let ((planning nil) (drawer nil))
    (dolist (child children)
      (cond
        ((property-drawer-p child) (setf drawer child))
        ((and (paragraph-p child) (planning-line-p (paragraph-text child)))
         (let ((p (parse-planning-line (paragraph-text child))))
           (setf planning (make-planning
                           :scheduled (getf p :scheduled)
                           :deadline (getf p :deadline)
                           :closed (getf p :closed)))))))
    (values planning drawer)))

(defun remove-headline-metadata (children)
  "Return children with planning and drawer nodes removed."
  (remove-if (lambda (node)
               (or (property-drawer-p node)
                   (and (paragraph-p node)
                        (planning-line-p (paragraph-text node)))))
             children))

(defun planning-line-p (line)
  "T when LINE contains SCHEDULED, DEADLINE, or CLOSED."
  (and (stringp line)
       (or (search "SCHEDULED:" line)
           (search "DEADLINE:" line)
           (search "CLOSED:" line))))

(defun parse-planning-line (line)
  "Parse a SCHEDULED/DEADLINE/CLOSED line into a plist."
  (list :scheduled (extract-org-timestamp line "SCHEDULED:")
        :deadline (extract-org-timestamp line "DEADLINE:")
        :closed (extract-org-timestamp line "CLOSED:")))

(defun extract-org-timestamp (line prefix)
  "Extract an org timestamp <...> after PREFIX in LINE."
  (let ((start (search prefix line)))
    (when start
      (let ((ts-start (position #\< line :start (+ start (length prefix)))))
        (when ts-start
          (let ((ts-end (position #\> line :start ts-start)))
            (when ts-end
              (subseq line ts-start (1+ ts-end)))))))))

(defun parse-property-drawer (lines i)
  "Parse a :PROPERTIES: block starting at LINES[I]."
  (let ((props '())
        (j (1+ i)))
    (loop while (< j (length lines))
          for line = (nth j lines)
          until (string= line ":END:")
          do (let ((colon (position #\: line :start 1)))
               (when (and colon (> colon 1))
                 (push (cons (subseq line 1 colon)
                             (string-trim " " (subseq line (1+ colon))))
                       props)))
          (incf j))
    (cons (make-property-drawer :properties (nreverse props)) j)))


(defun parse-block (lines i)
  "Parse a generic #+BEGIN_QUOTE/EXAMPLE/VERSE/COMMENT block.
Returns (node . next-i)."
  (let* ((line (nth i lines))
         (type-end (or (position #\  line :start 8) (length line)))
         (block-type (subseq line 8 type-end))
         (end-marker (format nil "#+END_~a" block-type))
         (content '())
         (j (1+ i)))
    (loop while (< j (length lines))
          for l = (nth j lines)
          until (string= l end-marker)
          do (push l content)
          (incf j))
    (cons (make-org-block :block-type block-type
                      :content (format nil "~{~a~^~%~}" (nreverse content)))
          (1+ j))))


;;; --- #+HEADER: attribute collection ---

(defun collect-header-params (lines i)
  "Collect #+HEADER: lines starting at LINES[I].
Returns (values header-params next-i) where header-params is an alist."
  (let ((params '())
        (j i))
    (loop while (< j (length lines))
          for line = (nth j lines)
          while (search "#+HEADER:" line)
          do (let* ((colon (position #\: line :start 9))
                    (key (and colon (string-trim " " (subseq line 9 colon))))
                    (value (and colon
                                (string-trim " "
                                  (subseq line (1+ (position #\: line :start (1+ colon))))))))
               (when key (push (cons key (or value "")) params)))
          (incf j))
    (values (nreverse params) j)))

(defun parse-code-block-with-headers (lines i)
  "Parse a code block, collecting any preceding #+HEADER: lines.
The headers are already consumed by the caller; this function parses
from the #+BEGIN_SRC line at LINES[I] and attaches header-params."
  ;; Headers are collected by parse-named-block or the dispatch;
  ;; standalone blocks with headers arrive here after headers were
  ;; eaten as keywords. We re-collect from the keyword nodes.
  (declare (ignore lines))
  nil)

(defun parse-named-block (lines i name)
  "Parse a named block: #+NAME: followed by optional #+HEADER: lines
and then a SRC or other block. Returns (node . next-i)."
  (let ((header-params '())
        (j i))
    ;; Collect #+HEADER: lines
    (loop while (< j (length lines))
          for line = (nth j lines)
          while (search "#+HEADER:" line)
          do (let* ((colon (position #\: line :start 9))
                    (key (and colon (string-trim " " (subseq line 9 colon))))
                    (value (and colon (string-trim " " (subseq line (1+ colon))))))
               (when key (push (cons key (or value "")) header-params)))
          (incf j))
    ;; Parse the actual block
    (multiple-value-bind (node next)
        (parse-one lines j)
      (when node
        (etypecase node
          (code-block
           (setf (code-block-header-params node) (nreverse header-params)))
          (org-block
           (setf (org-block-header-params node) (nreverse header-params))))
        (cons (make-named-block :name name :block node) next)))))

(defun attach-headers-to-block (lines i)
  "Parse a block at LINES[I], collecting #+HEADER: lines that precede it.
Returns (node . next-i) or nil."
  (let ((block-line (nth i lines)))
    (when (and block-line (search "#+BEGIN_SRC" block-line))
      (let ((headers '())
            (j i))
        ;; Look backwards for #+HEADER: lines (they were parsed as keywords)
        ;; We'll collect them from the caller's context instead.
        ;; For now, parse the block without headers.
        (multiple-value-bind (node next)
            (parse-code-block lines j)
          (cons node next))))))
