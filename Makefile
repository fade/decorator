ROOT_DIR := $(dir $(abspath $(lastword $(MAKEFILE_LIST))))
SBCL ?= sbcl
PYTHON ?= python3
ZEBRA_DIR ?= $(ROOT_DIR)../zebra
PACKAGE := decorator
PACKAGEUTILS := decorator.app-utils
OUT := decorator
ENTRY := -main
LISP_SOURCES := app-utils.lisp decorator.lisp index.lisp interface.lisp

.DEFAULT_GOAL := all
.PHONY: all build test test-unit test-cli check check-docs help clean

all: build
build: $(OUT)

$(OUT): buildapp $(LISP_SOURCES) quicklisp-manifest.txt
	./buildapp --manifest-file quicklisp-manifest.txt \
		--load-system asdf \
		--eval '(push "$(ROOT_DIR)" asdf:*central-registry*)' \
		--load-system $(PACKAGE) \
		--eval '($(PACKAGEUTILS)::internal-disable-debugger)' \
		--compress-core --output $(OUT) --entry $(PACKAGE):$(ENTRY)

quicklisp-manifest.txt: decorator.asd
	$(SBCL) --non-interactive \
		--eval '(push #P"$(ROOT_DIR)" asdf:*central-registry*)' \
		--eval '(ql:quickload "$(PACKAGE)")' \
		--eval '(ql:write-asdf-manifest-file "quicklisp-manifest.txt")'

buildapp:
	$(SBCL) --non-interactive --eval '(ql:quickload "buildapp")' \
		--eval '(buildapp:build-buildapp)'

test: test-unit test-cli

test-unit:
	DECORATOR_SOURCE_DIR='$(ROOT_DIR)' ZEBRA_SOURCE_DIR='$(ZEBRA_DIR)' \
	$(SBCL) --non-interactive \
		--eval '(require :asdf)' \
		--eval '(push (uiop:ensure-directory-pathname (uiop:getenv "DECORATOR_SOURCE_DIR")) asdf:*central-registry*)' \
		--eval '(let ((dir (uiop:ensure-directory-pathname (uiop:getenv "ZEBRA_SOURCE_DIR")))) (when (probe-file dir) (push dir asdf:*central-registry*)))' \
		--eval '(ql:quickload :decorator)' \
		--eval '(asdf:test-system :decorator)'

test-cli: $(OUT)
	$(PYTHON) test/cli-index.py

check-docs:
	$(PYTHON) test/check-docs.py

check: test check-docs

help:
	@printf '%s\n' \
		'make / make build  Build the standalone executable' \
		'make test          Run Zebra and executable tests' \
		'make test-unit     Run the offline Zebra suite through ASDF' \
		'make test-cli      Build and run executable index tests' \
		'make check-docs    Validate local Org links and source blocks' \
		'make check         Run all tests and documentation checks' \
		'make clean         Remove generated build products' \
		'Override SBCL, PYTHON, or ZEBRA_DIR as needed.'

clean:
	rm -f *.fasl $(OUT) buildapp quicklisp-manifest.txt
