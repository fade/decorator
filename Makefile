ROOT_DIR := $(dir $(abspath $(lastword $(MAKEFILE_LIST))))
SBCL ?= sbcl
PYTHON ?= python3
INSTALL ?= install
PREFIX ?= $(HOME)/.local
SYSTEM_PREFIX ?= /usr/local
BINDIR ?= $(PREFIX)/bin
DOCDIR ?= $(PREFIX)/share/doc/decorator
SYSTEM_BINDIR ?= $(SYSTEM_PREFIX)/bin
SYSTEM_DOCDIR ?= $(SYSTEM_PREFIX)/share/doc/decorator
DESTDIR ?=
ZEBRA_DIR ?= $(ROOT_DIR)../zebra
PACKAGE := decorator
PACKAGEUTILS := decorator.app-utils
OUT := decorator
ENTRY := -main
LISP_SOURCES := app-utils.lisp decorator.lisp index.lisp interface.lisp

.DEFAULT_GOAL := all
.PHONY: all build test test-unit test-cli test-install check check-docs help clean install install-user install-system uninstall uninstall-user uninstall-system

all: build
build: $(OUT)

$(OUT): buildapp $(LISP_SOURCES) quicklisp-manifest.txt
	./buildapp --manifest-file quicklisp-manifest.txt \
		--load-system asdf \
		--eval '(push "$(ROOT_DIR)" asdf:*central-registry*)' \
		--load-system $(PACKAGE) \
		--eval '($(PACKAGEUTILS)::internal-disable-debugger)' \
		--eval '($(PACKAGE)::capture-build-metadata)' \
		--compress-core --output $(OUT) --entry $(PACKAGE):$(ENTRY)

quicklisp-manifest.txt: decorator.asd
	$(SBCL) --non-interactive \
		--eval '(push #P"$(ROOT_DIR)" asdf:*central-registry*)' \
		--eval '(ql:quickload "$(PACKAGE)")' \
		--eval '(ql:write-asdf-manifest-file "quicklisp-manifest.txt")'

buildapp:
	$(SBCL) --non-interactive --eval '(ql:quickload "buildapp")' \
		--eval '(buildapp:build-buildapp)'

test: test-unit test-cli test-install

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

test-install: $(OUT)
	$(PYTHON) test/install.py

check-docs:
	$(PYTHON) test/check-docs.py

check: test check-docs

# DESTDIR stages installation without changing the runtime prefix.
install: install-user
install-user: $(OUT)
	$(INSTALL) -d "$(DESTDIR)$(BINDIR)" "$(DESTDIR)$(DOCDIR)/docs"
	$(INSTALL) -m 755 $(OUT) "$(DESTDIR)$(BINDIR)/decorator"
	$(INSTALL) -m 644 README.org "$(DESTDIR)$(DOCDIR)/README.org"
	$(INSTALL) -m 644 docs/*.org "$(DESTDIR)$(DOCDIR)/docs/"

install-system: $(OUT)
	$(INSTALL) -d "$(DESTDIR)$(SYSTEM_BINDIR)" "$(DESTDIR)$(SYSTEM_DOCDIR)/docs"
	$(INSTALL) -m 755 $(OUT) "$(DESTDIR)$(SYSTEM_BINDIR)/decorator"
	$(INSTALL) -m 644 README.org "$(DESTDIR)$(SYSTEM_DOCDIR)/README.org"
	$(INSTALL) -m 644 docs/*.org "$(DESTDIR)$(SYSTEM_DOCDIR)/docs/"

uninstall: uninstall-user
uninstall-user:
	rm -f "$(DESTDIR)$(BINDIR)/decorator" "$(DESTDIR)$(DOCDIR)/README.org"
	$(foreach doc,$(notdir $(wildcard docs/*.org)),rm -f "$(DESTDIR)$(DOCDIR)/docs/$(doc)";)
	-rmdir "$(DESTDIR)$(DOCDIR)/docs" "$(DESTDIR)$(DOCDIR)" 2>/dev/null

uninstall-system:
	rm -f "$(DESTDIR)$(SYSTEM_BINDIR)/decorator" "$(DESTDIR)$(SYSTEM_DOCDIR)/README.org"
	$(foreach doc,$(notdir $(wildcard docs/*.org)),rm -f "$(DESTDIR)$(SYSTEM_DOCDIR)/docs/$(doc)";)
	-rmdir "$(DESTDIR)$(SYSTEM_DOCDIR)/docs" "$(DESTDIR)$(SYSTEM_DOCDIR)" 2>/dev/null

help:
	@printf '%s\n' \
		'make / make build  Build the standalone executable' \
		'make test          Run Zebra and executable tests' \
		'make test-unit     Run the offline Zebra suite through ASDF' \
		'make test-cli      Build and run executable index tests' \
		'make test-install  Test staged installation and removal' \
		'make check-docs    Validate local Org links and source blocks' \
		'make check         Run all tests and documentation checks' \
		'make install       Install for this user (PREFIX defaults to ~/.local)' \
		'make install-system Install globally (SYSTEM_PREFIX defaults to /usr/local)' \
		'make uninstall / uninstall-system Remove installed files' \
		'make clean         Remove generated build products' \
		'Override SBCL, PYTHON, or ZEBRA_DIR as needed.'

clean:
	rm -f *.fasl $(OUT) buildapp quicklisp-manifest.txt
