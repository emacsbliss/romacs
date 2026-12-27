# Use quick while editing, gate-small for affected tests and gate-full for all suites.
# Lisp: check-MODULE (one package or library), check (all).
#
# The check targets run bundled Lisp packages' ERT suites on a prebuilt host, with
# the targets and variables of GNU's test/Makefile.in.
PYTHON ?= python3
BASE ?=
GATE_ARGS ?=

.PHONY: quick gate-small gate-full check check-expensive check-all check-list check-runner

gate-small:
	$(PYTHON) tools/test changed $(BASE) $(GATE_ARGS)

quick:
	$(PYTHON) tools/test quick $(BASE)

gate-full:
	$(PYTHON) tools/test full $(GATE_ARGS)

check:
	$(PYTHON) tools/test ert

check-expensive:
	$(PYTHON) tools/test ert --selector '(not (tag :unstable))'

check-all:
	$(PYTHON) tools/test ert --selector t

check-list:
	$(PYTHON) tools/test ert --list

check-runner:
	$(PYTHON) -m unittest discover -s tools/tests -p test_module_ert.py

check-%:
	$(PYTHON) tools/test ert --module $*
