# organon Makefile

SBCL := sbcl
QL := --eval '(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))' \
      --eval '(push (uiop:getcwd) asdf:*central-registry*)' \
      --eval '(push (merge-pathnames "../parsector/" (uiop:getcwd)) asdf:*central-registry*)'

.PHONY: test lint build clean

test:
	$(SBCL) --non-interactive $(QL) \
	  --eval '(ql:quickload :organon/test :silent t)' \
	  --eval '(uiop:quit (if (uiop:symbol-call :organon-tests :run-organon-tests) 0 1))'

# Fails on any compiler warning or style-warning in organon itself.
lint:
	$(SBCL) --non-interactive $(QL) \
	  --eval '(ql:quickload (list :split-sequence :alexandria :cl-ppcre :parsector) :silent t)' \
	  --eval '(handler-bind ((warning (lambda (c) (format *error-output* "~&~a~%" c) (uiop:quit 1)))) (asdf:load-system :organon :force (list :organon)))'

# Standalone executable for non-Lisp callers (see clients/node).
build:
	mkdir -p bin
	$(SBCL) --non-interactive $(QL) \
	  --eval '(ql:quickload :organon/cli :silent t)' \
	  --eval '(sb-ext:save-lisp-and-die "bin/organon" :executable t :toplevel (function organon-cli:main))'

clean:
	find ~/.cache/common-lisp -type d -name "organon*" -exec rm -rf {} + 2>/dev/null; rm -rf bin; true
