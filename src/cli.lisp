;;;; cli.lisp - Command-line entry point for the organon executable
;;;;
;;;;   organon parse      org on stdin  -> JSON AST on stdout
;;;;   organon emit       JSON on stdin -> org on stdout
;;;;   organon normalize  org on stdin  -> re-emitted org on stdout

(defpackage #:organon-cli
  (:use #:cl)
  (:export #:main))

(in-package #:organon-cli)

(defun usage (stream)
  (format stream "usage: organon parse|emit|normalize < input~%"))

(defun main ()
  (let ((in (sb-sys:make-fd-stream 0 :input t :external-format :utf-8))
        (out (sb-sys:make-fd-stream 1 :output t :external-format :utf-8
                                      :buffering :full))
        (command (first (uiop:command-line-arguments))))
    (handler-case
        (let ((transform
                (cond ((equal command "parse") #'organon-json:org-to-json)
                      ((equal command "emit") #'organon-json:json-to-org)
                      ((equal command "normalize")
                       (lambda (text) (organon:emit-org (organon:parse-org text))))
                      (t (usage *error-output*)
                         (uiop:quit 2)))))
          (write-string (funcall transform (uiop:slurp-stream-string in)) out)
          (finish-output out)
          (uiop:quit 0))
      (error (e)
        (format *error-output* "organon: ~a~%" e)
        (uiop:quit 1)))))
