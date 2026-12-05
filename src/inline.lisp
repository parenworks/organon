;;;; inline.lisp - Inline formatting and link parsing for organon
;;;; Parses *bold*, /italic/, =code=, ~verbatim~, +strike+,
;;;; and [[url][desc]] links within paragraph text.

(in-package #:organon)

;;; --- Inline node types ---

(defstruct inline-text
  "A plain text run."
  content)

(defstruct inline-bold
  "Bold text (*text*)."
  content)

(defstruct inline-italic
  "Italic text (/text/)."
  content)

(defstruct inline-code
  "Inline code (=text=)."
  content)

(defstruct inline-verbatim
  "Verbatim text (~text~)."
  content)

(defstruct inline-strike
  "Strikethrough text (+text+)."
  content)

(defstruct inline-link
  "A link: [[url][desc]] or [[url]]."
  url
  description)

(defstruct inline-source
  "Inline source code: src_lang{code} or src_lang[header]{code}."
  language
  header
  code)

;;; --- Inline parsing ---

(defun parse-inline (text)
  "Parse TEXT into a list of inline nodes.
Handles *bold*, /italic/, =code=, ~verbatim~, +strike+,
and [[url][desc]] links."
  (let ((nodes '())
        (pos 0)
        (len (length text)))
    (loop while (< pos len)
          do (let ((next (find-inline-start text pos)))
                (if (null next)
                    ;; No more markup: rest is plain text
                    (progn
                      (push (make-inline-text :content (subseq text pos)) nodes)
                      (setf pos len))
                    (let ((markup-type (first next))
                          (markup-start (second next)))
                      ;; Plain text before the markup
                      (when (> markup-start pos)
                        (push (make-inline-text
                               :content (subseq text pos markup-start))
                              nodes))
                      ;; Parse the markup
                      (multiple-value-bind (node after-pos)
                          (parse-inline-at text markup-start markup-type)
                        (if node
                            (push node nodes)
                            ;; Not actually markup: treat as plain text
                            (progn
                              (push (make-inline-text
                                     :content (subseq text markup-start
                                                      (1+ markup-start)))
                                    nodes)
                              (setf after-pos (1+ markup-start))))
                        (setf pos after-pos))))))
    (nreverse (remove-if (lambda (n)
                           (and (inline-text-p n)
                                (zerop (length (inline-text-content n)))))
                         nodes))))

(defun find-inline-start (text from)
  "Find the next inline markup character in TEXT from position FROM.
Returns (type . position) or NIL."
  (let ((best nil))
    (dolist (spec '((#\* inline-bold)
                    (#\/ inline-italic)
                    (#\= inline-code)
                    (#\~ inline-verbatim)
                    (#\+ inline-strike)
                    (#\[ inline-link)))
      (let ((pos (position (first spec) text :start from)))
        (when (and pos (or (null best) (< pos (second best))))
          (setf best (list (second spec) pos)))))
    best))

(defun parse-inline-at (text start type)
  "Parse inline markup of TYPE starting at position START in TEXT.
Returns (values node next-pos) or (values nil next-pos) on failure."
  (case type
    (inline-link (parse-inline-link text start))
    (otherwise
     (let ((source (parse-inline-source text start)))
       (if source
           source
           (let* ((delimiter (case type
                              (inline-bold #\*)
                              (inline-italic #\/)
                              (inline-code #\=)
                              (inline-verbatim #\~)
                              (inline-strike #\+))))
             (parse-inline-delimited text start delimiter type)))))))

(defun parse-inline-delimited (text start delimiter type)
  "Parse *text* style markup delimited by DELIMITER.
Returns (values node next-pos) or (values nil next-pos)."
  (let ((close (position delimiter text :start (1+ start))))
    (if (and close (> close (1+ start)))
        ;; Found closing delimiter; content is between them
        (let ((content (subseq text (1+ start) close)))
          ;; Validate: content shouldn't start with space (org convention)
          (if (and (> (length content) 0)
                   (char= (char content 0) #\Space))
              (values nil (1+ start))
              (values (ecase type
                        (inline-bold (make-inline-bold :content content))
                        (inline-italic (make-inline-italic :content content))
                        (inline-code (make-inline-code :content content))
                        (inline-verbatim (make-inline-verbatim :content content))
                        (inline-strike (make-inline-strike :content content)))
                      (1+ close))))
        (values nil (1+ start)))))

(defun parse-inline-link (text start)
  "Parse a [[url][desc]] or [[url]] link starting at START.
Returns (values node next-pos) or (values nil next-pos)."
  (when (and (< (1+ start) (length text))
             (char= (char text (1+ start)) #\[))
    (let ((close-url (position #\] text :start (+ start 2))))
      (when close-url
        (parse-inline-link-body text start close-url)))))

(defun parse-inline-link-body (text start close-url)
  "Parse the body of a link after the URL close bracket was found."
  (let ((url (subseq text (+ start 2) close-url)))
    (cond
     ;; [[url][desc]] - with description
     ((and (< (+ close-url 1) (length text))
           (char= (char text (1+ close-url)) #\[))
      (let ((close-desc (position #\] text :start (+ close-url 2))))
        (if close-desc
            (values (make-inline-link
                     :url url
                     :description (subseq text (+ close-url 2) close-desc))
                    (1+ close-desc))
            ;; Unclosed desc: not a link
            (values nil (1+ start)))))
     ;; [[url]] - no description
     (t
      (values (make-inline-link :url url :description url)
              (1+ close-url))))))

(defun emit-inline (nodes)
  "Emit a list of inline NODES as an org-mode text string."
  (with-output-to-string (out)
    (dolist (node nodes)
      (etypecase node
        (inline-text (write-string (inline-text-content node) out))
        (inline-bold (format out "*~a*" (inline-bold-content node)))
        (inline-italic (format out "/~a/" (inline-italic-content node)))
        (inline-code (format out "=~a=" (inline-code-content node)))
        (inline-verbatim (format out "~~~a~~" (inline-verbatim-content node)))
        (inline-strike (format out "+~a+" (inline-strike-content node)))
        (inline-link
         (let ((url (inline-link-url node))
               (desc (inline-link-description node)))
           (if (and desc (not (string= desc url)))
               (format out "[[~a][~a]]" url desc)
               (format out "[[~a]]" url))))))))

;;; --- Convenience: parse a paragraph's text ---

(defun paragraph-inline (paragraph)
  "Parse a PARAGRAPH's text into inline nodes.
Returns a list of inline-bold, inline-italic, inline-code,
inline-verbatim, inline-strike, inline-link, and inline-text nodes."
  (parse-inline (paragraph-text paragraph)))

(defun find-links (document)
  "Find all inline links in DOCUMENT's paragraphs.
Returns a list of inline-link nodes."
  (let ((links '()))
    (map-tree (lambda (node)
                (when (paragraph-p node)
                  (dolist (inline (parse-inline (paragraph-text node)))
                    (when (inline-link-p inline)
                      (push inline links)))))
              document)
    (nreverse links)))

(defun find-links-by-url-pattern (document pattern)
  "Find all links in DOCUMENT whose URL matches PATTERN (a regex)."
  (remove-if-not (lambda (link)
                  (cl-ppcre:scan pattern (inline-link-url link)))
                (find-links document)))


(defun parse-inline-source (text start)
  "Parse src_lang{code} or src_lang[header]{code} starting at START.
Returns (values node next-pos) or NIL if not inline source."
  (when (and (< start (length text))
             (string= text "src_" :start1 start :end1 (min (+ start 4) (length text))))
    (let* ((lang-start (+ start 4))
           (brace (position #\{ text :start lang-start))
           (bracket (and (not brace) (position #\[ text :start lang-start))))
      (cond
       ;; src_lang{code}
       ((and brace (> brace lang-start))
        (let ((lang (subseq text lang-start brace))
              (close (position #\} text :start (1+ brace))))
          (when close
            (values (make-inline-source :language lang :header nil
                                        :code (subseq text (1+ brace) close))
                    (1+ close)))))
       ;; src_lang[header]{code}
       ((and bracket (> bracket lang-start))
        (let ((bracket-close (position #\] text :start (1+ bracket))))
          (when bracket-close
            (let* ((lang (subseq text lang-start bracket))
                   (header (subseq text (1+ bracket) bracket-close))
                   (brace-start (position #\{ text :start (1+ bracket-close))))
              (when (and brace-close brace-start)
                (let ((brace-close2 (position #\} text :start (1+ brace-start))))
                  (when brace-close2
                    (values (make-inline-source :language lang :header header
                                                :code (subseq text (1+ brace-start) brace-close2))
                            (1+ brace-close2)))))))))))))

(defun emit-inline-source (node out)
  (if (inline-source-header node)
      (format out "src_~a[~a]{~a}" (inline-source-language node)
              (inline-source-header node) (inline-source-code node))
      (format out "src_~a{~a}" (inline-source-language node)
              (inline-source-code node))))
