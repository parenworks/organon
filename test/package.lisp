;;;; test/package.lisp

(defpackage #:organon-tests
  (:use #:cl #:fiveam #:organon)
  (:export #:run-organon-tests))

(in-package #:organon-tests)

(def-suite organon-tests
  :description "All organon tests.")

(defun run-organon-tests ()
  (run! 'organon-tests))
