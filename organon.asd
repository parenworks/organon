;;;; organon.asd - ASDF system definition for organon

(defsystem "organon"
  :name "organon"
  :version "0.1.0"
  :author "Glenn Thompson"
  :license "MIT"
  :description "A Common Lisp org-mode parser and generator"
  :long-description "Organon parses org-mode files into an AST,
manipulates the tree, and emits valid org back out. Use cases include
server-side org processing, log conversion, README generation, and
source block extraction."
  :depends-on ("split-sequence" "alexandria" "cl-ppcre")
  :serial t
  :components
  ((:module "src"
    :serial t
    :components ((:file "package")
                 (:file "types")
                 (:file "parse")
                 (:file "emit")
                 (:file "query")
                 (:file "inline"))))
  :in-order-to ((test-op (test-op "organon/test"))))

(defsystem "organon/test"
  :depends-on ("organon" "fiveam")
  :components ((:module "test"
                :serial t
                :components ((:file "package")
                             (:file "test-organon")
                             (:file "test-inline")
                             (:file "test-structure"))))
  :perform (test-op (o s)
             (uiop:symbol-call :organon-tests :run-organon-tests)))
