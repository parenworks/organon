;;;; test/test-json.lisp - JSON bridge

(in-package #:organon-tests)

(in-suite organon-tests)

(test json-round-trip
  (let* ((text "#+TITLE: T
* TODO [#B] Task :a:b:
SCHEDULED: <2026-12-10 Thu>
:PROPERTIES:
:ID: 1
:END:
Body with [[https://x.example][link]].
- [X] one
  - two
| h |
|---|
| v |
#+NAME: n
#+BEGIN_SRC lisp :tangle no
(+ 1 2)
#+END_SRC
:LOGBOOK:
note
:END:
[fn:1] Foot.
")
         (org (emit-org (parse-org text)))
         (again (organon-json:json-to-org (organon-json:org-to-json text))))
    (is (string= org again))))

(test json-builds-headline
  (let ((org (organon-json:json-to-org
              "{\"type\":\"headline\",\"level\":1,\"todo\":\"TODO\",\"title\":\"Fix pump\",
                \"tags\":[\"cmms\"],\"properties\":{\"ASSET\":\"P-1\",\"RECUR\":\"\"},
                \"children\":[{\"type\":\"paragraph\",\"text\":\"Leaking seal.\"},
                              {\"type\":\"paragraph\",\"text\":\"\"}]}")))
    (is (string= (format nil "* TODO Fix pump :cmms:~%:PROPERTIES:~%:ASSET: P-1~%:END:~%Leaking seal.~%~%")
                 org))))
