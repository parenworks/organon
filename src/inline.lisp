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

;;; The inline grammar (parsector). Emphasis may only open at the start
;;; of the text or after whitespace or one of -('"{ ; WORD-CHUNK swallows
;;; the rest of a word so markers inside words stay plain text. Links and
;;; footnote references may appear anywhere.

(defparameter +markup-pre-chars+ '(#\Space #\Tab #\Newline #\Return #\- #\( #\' #\" #\{))
(defparameter +markup-post-chars+
  '(#\Space #\Tab #\Newline #\Return #\- #\. #\, #\; #\: #\! #\? #\' #\) #\" #\} #\[))

(defparameter *markup-post* (p:lookahead (p:or! (p:eof) (p:char-in +markup-post-chars+ "end of markup"))))
(defparameter *not-whitespace* (p:none-of '(#\Space #\Tab #\Newline #\Return) "non-whitespace"))
(defparameter *close-bracket* (p:char-of #\] "']'"))
(defparameter *until-close-bracket* (p:collect-into-string (p:none-of '(#\]) "not ']'")))

(defun inline-emphasis (marker make)
  (let* ((open (p:progn! (p:char-of marker) *not-whitespace*))
         (more (p:many-till *any-char* (p:progn! (p:char-of marker) *markup-post*))))
    (p:try!
     (p:let! ((first open)
              (more more))
       (let ((content (coerce (cons first more) 'string)))
         (if (whitespacep (char content (1- (length content))))
             (p:fail "emphasis")
             (p:ok (funcall make :content content))))))))

(defparameter *inline-link-grammar*
  (let ((description (p:or! (p:progn! *close-bracket* (p:ok nil))
                            (p:let! ((chars (p:progn! (p:char-of #\[ "'['")
                                                      (p:many-till *any-char* (p:string-of "]]")))))
                              (p:ok (coerce chars 'string))))))
    (p:try!
     (p:let! ((url (p:progn! (p:string-of "[[") *until-close-bracket*))
              (description (p:progn! *close-bracket* description)))
       (p:ok (make-inline-link :url url :description (or description url)))))))

(defparameter *inline-footnote-grammar*
  (let ((label (p:collect-into-string (p:none-of '(#\: #\]) "footnote label")))
        (definition (p:or! (p:progn! *close-bracket* (p:ok nil))
                           (p:prog1! (p:progn! (p:char-of #\: "':'") *until-close-bracket*)
                                     *close-bracket*))))
    (p:try!
     (p:let! ((label (p:progn! (p:string-of "[fn:") label))
              (definition definition))
       (if (and (zerop (length label)) (null definition))
           (p:fail "footnote label")
           (p:ok (make-inline-footnote-ref :label (and (plusp (length label)) label)
                                           :definition definition)))))))

(defparameter *inline-source-grammar*
  (let ((language (p:progn! (p:string-of "src_")
                            (text1 (p:none-of '(#\[ #\{ #\Space #\Tab #\Newline) "language"))))
        (header (p:optional (p:between (p:char-of #\[ "'['") *until-close-bracket* *close-bracket*)))
        (code (p:between (p:char-of #\{ "'{'")
                         (p:collect-into-string (p:none-of '(#\}) "not '}'"))
                         (p:char-of #\} "'}'"))))
    (p:try!
     (p:let! ((language language)
              (header header)
              (code code))
       (p:ok (make-inline-source :language language :header header :code code))))))

(defparameter *inline-construct-grammar*
  (let ((bracket (p:or! *inline-link-grammar* *inline-footnote-grammar*))
        (emphasis (loop for (marker . make) in (list (cons #\* #'make-inline-bold)
                                                     (cons #\/ #'make-inline-italic)
                                                     (cons #\= #'make-inline-code)
                                                     (cons #\~ #'make-inline-verbatim)
                                                     (cons #\+ #'make-inline-strike))
                        collect (cons marker (inline-emphasis marker make)))))
    (p:let! ((c (p:lookahead *any-char*)))
      (cond ((char= c #\[) bracket)
            ((char= c #\s) *inline-source-grammar*)
            ((cdr (assoc c emphasis)))
            (t (p:fail "inline markup"))))))

(defun inline-candidate-p (text i)
  "True when an inline construct could start at TEXT[I]. Emphasis and
src_ only open at the start of TEXT or after whitespace or -('\"{ ."
  (let ((c (char text i))
        (n (length text)))
    (flet ((boundary-p ()
             (or (zerop i) (member (char text (1- i)) +markup-pre-chars+))))
      (case c
        (#\[ (and (< (1+ i) n) (find (char text (1+ i)) "[f")))
        (#\s (and (boundary-p) (< (+ i 4) n) (string= "src_" text :start2 i :end2 (+ i 4))))
        ((#\* #\/ #\= #\~ #\+)
         (and (boundary-p) (< (1+ i) n) (not (whitespacep (char text (1+ i))))))))))

(defun inline-construct-at (text start)
  "Parse one inline construct at TEXT[START]: (values node end), or NIL."
  (with-input-from-string (stream text :start start)
    (let ((node (handler-case (p:parse *inline-construct-grammar* stream)
                  (p:parser-error () nil))))
      (when node
        (values node (+ start (file-position stream)))))))

(defun parse-inline (text)
  "Parse TEXT into a list of inline nodes.
Handles *bold*, /italic/, =code=, ~verbatim~, +strike+, [[url][desc]]
links, [fn:label] footnote references and src_lang{code}. Plain text is
skipped by a scan; each construct is read by its parsector grammar."
  (let ((nodes '())
        (plain 0)
        (i 0)
        (n (length text)))
    (flet ((flush (end)
             (when (< plain end)
               (push (make-inline-text :content (subseq text plain end)) nodes))))
      (loop while (< i n)
            do (multiple-value-bind (node end)
                   (and (inline-candidate-p text i) (inline-construct-at text i))
                 (cond (node (flush i)
                             (push node nodes)
                             (setf i end plain end))
                       (t (incf i)))))
      (flush n))
    (nreverse nodes)))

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
