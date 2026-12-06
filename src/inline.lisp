;;;; inline.lisp - Inline formatting and link parsing for organon
;;;; Parses *bold*, /italic/, =code=, ~verbatim~, +strike+,
;;;; [[url][desc]] links, footnote references and src_lang{code}.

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

(defstruct inline-footnote-ref
  "A footnote reference: [fn:label], [fn:label:def] or [fn::def]."
  label
  definition)

(defstruct inline-source
  "Inline source code: src_lang{code} or src_lang[header]{code}."
  language
  header
  code)

;;; --- Inline parsing ---

(defun merge-text-nodes (nodes)
  "Join adjacent inline-text NODES and drop empty ones."
  (let ((result '()))
    (dolist (node nodes (nreverse result))
      (cond ((and (inline-text-p node) (zerop (length (inline-text-content node)))))
            ((and (inline-text-p node) (inline-text-p (first result)))
             (setf (first result)
                   (make-inline-text
                    :content (concatenate 'string
                                          (inline-text-content (first result))
                                          (inline-text-content node)))))
            (t (push node result))))))

(defun parse-inline (text)
  "Parse TEXT into a list of inline nodes.
Handles *bold*, /italic/, =code=, ~verbatim~, +strike+, [[url][desc]]
links, [fn:label] footnote references and src_lang{code}."
  (let ((nodes '())
        (pos 0)
        (len (length text)))
    (loop while (< pos len)
          do (let ((next (find-inline-start text pos)))
               (if (null next)
                   (progn
                     (push (make-inline-text :content (subseq text pos)) nodes)
                     (setf pos len))
                   (destructuring-bind (markup-type markup-start) next
                     (when (> markup-start pos)
                       (push (make-inline-text
                              :content (subseq text pos markup-start))
                             nodes))
                     (multiple-value-bind (node after-pos)
                         (parse-inline-at text markup-start markup-type)
                       (if node
                           (progn (push node nodes)
                                  (setf pos after-pos))
                           (progn
                             (push (make-inline-text
                                    :content (subseq text markup-start
                                                     (1+ markup-start)))
                                   nodes)
                             (setf pos (1+ markup-start)))))))))
    (merge-text-nodes (nreverse nodes))))

(defun inline-markup-char-p (c)
  (find c "*/=~+[s"))

(defun find-inline-start (text from)
  "Find the next possible inline markup in TEXT from position FROM.
Returns (type position) or NIL."
  (let ((pos (position-if #'inline-markup-char-p text :start from)))
    (loop while pos
          do (let ((c (char text pos)))
               (cond ((char/= c #\s)
                      (return (list (ecase c
                                      (#\* 'inline-bold)
                                      (#\/ 'inline-italic)
                                      (#\= 'inline-code)
                                      (#\~ 'inline-verbatim)
                                      (#\+ 'inline-strike)
                                      (#\[ 'inline-link))
                                    pos)))
                     ((and (<= (+ pos 4) (length text))
                           (string= "src_" text :start2 pos :end2 (+ pos 4))
                           (or (zerop pos)
                               (not (alphanumericp (char text (1- pos))))))
                      (return (list 'inline-source pos)))
                     (t (setf pos (position-if #'inline-markup-char-p text
                                               :start (1+ pos)))))))))

(defun parse-inline-at (text start type)
  "Parse inline markup of TYPE starting at position START in TEXT.
Returns (values node next-pos), or NIL when it is not markup."
  (case type
    (inline-link (if (and (<= (+ start 4) (length text))
                          (string= "[fn:" text :start2 start :end2 (+ start 4)))
                     (parse-inline-footnote text start)
                     (parse-inline-link text start)))
    (inline-source (parse-inline-source text start))
    (otherwise
     (parse-inline-delimited text start
                             (ecase type
                               (inline-bold #\*)
                               (inline-italic #\/)
                               (inline-code #\=)
                               (inline-verbatim #\~)
                               (inline-strike #\+))
                             type))))

(defun markup-pre-ok-p (text start)
  (or (zerop start)
      (let ((c (char text (1- start))))
        (or (whitespacep c) (find c "-('\"{")))))

(defun markup-post-ok-p (text pos)
  (or (>= (1+ pos) (length text))
      (let ((c (char text (1+ pos))))
        (or (whitespacep c) (find c "-.,;:!?')\"}[")))))

(defun parse-inline-delimited (text start delimiter type)
  "Parse *text* style markup delimited by DELIMITER, following org's
rules: no whitespace just inside the markers, and the markers must sit
at word boundaries."
  (when (and (markup-pre-ok-p text start)
             (< (1+ start) (length text))
             (not (whitespacep (char text (1+ start)))))
    (let ((close (loop for p from (+ start 2) below (length text)
                       when (and (char= (char text p) delimiter)
                                 (not (whitespacep (char text (1- p))))
                                 (markup-post-ok-p text p))
                         return p)))
      (when close
        (let ((content (subseq text (1+ start) close)))
          (values (ecase type
                    (inline-bold (make-inline-bold :content content))
                    (inline-italic (make-inline-italic :content content))
                    (inline-code (make-inline-code :content content))
                    (inline-verbatim (make-inline-verbatim :content content))
                    (inline-strike (make-inline-strike :content content)))
                  (1+ close)))))))

(defun parse-inline-link (text start)
  "Parse a [[url][desc]] or [[url]] link starting at START."
  (when (and (< (1+ start) (length text))
             (char= (char text (1+ start)) #\[))
    (let ((close-url (position #\] text :start (+ start 2))))
      (when close-url
        (let ((url (subseq text (+ start 2) close-url))
              (after (1+ close-url)))
          (cond
            ((and (< after (length text)) (char= (char text after) #\]))
             (values (make-inline-link :url url :description url)
                     (1+ after)))
            ((and (< after (length text)) (char= (char text after) #\[))
             (let ((close-desc (search "]]" text :start2 (1+ after))))
               (when close-desc
                 (values (make-inline-link
                          :url url
                          :description (subseq text (1+ after) close-desc))
                         (+ close-desc 2)))))))))))

(defun parse-inline-footnote (text start)
  "Parse [fn:label], [fn:label:definition] or [fn::definition]."
  (let ((close (position #\] text :start (+ start 4))))
    (when close
      (let* ((body (subseq text (+ start 4) close))
             (colon (position #\: body))
             (label (if colon (subseq body 0 colon) body)))
        (when (or colon (plusp (length label)))
          (values (make-inline-footnote-ref
                   :label (and (plusp (length label)) label)
                   :definition (and colon (subseq body (1+ colon))))
                  (1+ close)))))))

(defun parse-inline-source (text start)
  "Parse src_lang{code} or src_lang[header]{code} starting at START."
  (let* ((len (length text))
         (lang-start (+ start 4))
         (lang-end (position-if (lambda (c) (or (find c "[{") (whitespacep c)))
                                text :start lang-start)))
    (when (and lang-end (> lang-end lang-start)
               (not (whitespacep (char text lang-end))))
      (let ((header nil)
            (brace lang-end))
        (when (char= (char text lang-end) #\[)
          (let ((close (position #\] text :start lang-end)))
            (unless close
              (return-from parse-inline-source nil))
            (setf header (subseq text (1+ lang-end) close)
                  brace (1+ close))))
        (when (and (< brace len) (char= (char text brace) #\{))
          (let ((close (position #\} text :start brace)))
            (when close
              (values (make-inline-source :language (subseq text lang-start lang-end)
                                          :header header
                                          :code (subseq text (1+ brace) close))
                      (1+ close)))))))))

(defun emit-inline-source (node out)
  (format out "src_~a~@[[~a]~]{~a}"
          (inline-source-language node)
          (inline-source-header node)
          (inline-source-code node)))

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
        (inline-source (emit-inline-source node out))
        (inline-footnote-ref
         (format out "[fn:~@[~a~]~@[:~a~]]"
                 (inline-footnote-ref-label node)
                 (inline-footnote-ref-definition node)))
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

(defun node-text (node)
  "Texts in NODE that may contain inline markup."
  (typecase node
    (paragraph (list (paragraph-text node)))
    (headline (list (headline-title node)))
    (list-node (loop for item in (list-node-items node)
                     if (stringp item) collect item
                     else append (remove nil (list (list-item-tag item)
                                                   (list-item-text item)))))
    (footnote-definition (list (footnote-definition-text node)))
    (table (apply #'append (table-header node) (table-rows node)))))

(defun find-inline (document predicate)
  "Return inline nodes in DOCUMENT satisfying PREDICATE, in document order."
  (let ((found '()))
    (map-tree (lambda (node)
                (dolist (text (node-text node))
                  (dolist (inline (parse-inline text))
                    (when (funcall predicate inline)
                      (push inline found)))))
              document)
    (nreverse found)))

(defun find-links (document)
  "Find all inline links in DOCUMENT's text.
Returns a list of inline-link nodes."
  (find-inline document #'inline-link-p))

(defun find-footnote-references (document)
  "Find all inline footnote references in DOCUMENT."
  (find-inline document #'inline-footnote-ref-p))

(defun find-links-by-url-pattern (document pattern)
  "Find all links in DOCUMENT whose URL matches PATTERN (a regex)."
  (remove-if-not (lambda (link)
                  (cl-ppcre:scan pattern (inline-link-url link)))
                (find-links document)))
