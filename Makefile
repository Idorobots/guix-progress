GUIX ?= guix
PYTHON ?= python3

.PHONY: test unit integration check

test: unit integration

unit:
	$(GUIX) repl -L modules tests/run.scm

integration:
	GUIX="$(GUIX)" $(PYTHON) tests/integration.py

check:
	$(GUIX) repl -L modules tests/compile.scm
