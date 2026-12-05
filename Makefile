# organon Makefile

SBCL := sbcl
LOAD = --eval '(progn (load (format nil "~a/quicklisp/setup.lisp" (sb-ext:posix-getenv "HOME"))) (push #p"$(CURDIR)/" asdf:*central-registry*))'

.PHONY: test lint clean

test:
	$(SBCL) --non-interactive $(LOAD) \
	  --eval '(ql:quickload :organon/test :silent t)' \
	  --eval '(uiop:symbol-call :organon-tests :run-organon-tests)'

lint:
	$(SBCL) --non-interactive $(LOAD) \
	  --eval '(ql:quickload :organon)' \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  --eval '(dolist (f (directory "src/*.lisp")) (byte-compile-file f))'

clean:
	find ~/.cache/common-lisp -type d -name "organon*" -exec rm -rf {} + 2>/dev/null; true
