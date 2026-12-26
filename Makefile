# Makefile for Vernier Distributed Tracing & Telemetry Engine

.PHONY: all test test-runner test-unit test-integration test-property test-python test-c server demo bench clean

RACKET ?= racket
PYTHON ?= python3
CC ?= gcc
CFLAGS ?= -std=c99 -Wall -Wextra -pedantic -O2

all: test

test: test-runner test-unit test-integration test-property test-python test-c
	@echo "================================================================================"
	@echo "All Vernier test suites passed successfully!"
	@echo "================================================================================"

# Top-level rackunit test-case failures may be printed while plain racket exits
# zero. Verify the actual runner rejects a deliberately failing fixture.
test-runner:
	@set -eu; \
	fixture=$$(mktemp -d "$${TMPDIR:-/tmp}/vernier-runner.XXXXXX"); \
	trap 'rm -rf "$$fixture"' EXIT HUP INT TERM; \
	printf '%s\n' '#lang racket/base' '(require rackunit)' '(test-case "positive control" (check-equal? 1 1))' > "$$fixture/pass.rkt"; \
	printf '%s\n' '#lang racket/base' '(require rackunit)' '(test-case "negative control" (check-equal? 1 2))' > "$$fixture/fail.rkt"; \
	$(RACKET) tools/run-rackunit.rkt "$$fixture/pass.rkt"; \
	if $(RACKET) tools/run-rackunit.rkt "$$fixture/fail.rkt" > "$$fixture/fail.log" 2>&1; then cat "$$fixture/fail.log"; exit 1; fi; \
	grep -F 'negative control' "$$fixture/fail.log"; \
	echo "Racket runner rejected the intentional RackUnit failure."

test-unit:
	@echo "--> Running Racket Unit Tests..."
	@for f in tests/unit/test_*.rkt; do \
		echo "    Executing $$f"; \
		$(RACKET) tools/run-rackunit.rkt "$$f" || exit 1; \
	done

test-integration:
	@echo "--> Running End-to-End Pipeline Integration Tests..."
	@for f in tests/integration/test_*.rkt; do \
		echo "    Executing $$f"; \
		$(RACKET) tools/run-rackunit.rkt "$$f" || exit 1; \
	done

test-property:
	@echo "--> Running Property-Based Invariant Tests..."
	@for f in tests/property/test_*.rkt; do \
		echo "    Executing $$f"; \
		$(RACKET) tools/run-rackunit.rkt "$$f" || exit 1; \
	done

test-python:
	@echo "--> Running Python SDK Unit Tests..."
	@$(PYTHON) -m unittest tests/unit/test_python_sdk.py

test-c:
	@echo "--> Compiling and Running C99 SDK Unit Tests..."
	@set -eu; \
	tmpdir=$$(mktemp -d "$${TMPDIR:-/tmp}/vernier-c-sdk.XXXXXX"); \
	trap 'rm -rf "$$tmpdir"' EXIT; \
	trap 'exit 1' HUP INT TERM; \
	$(CC) $(CFLAGS) vernier/sdk/c/vernier.c tests/unit/test_c_sdk.c -o "$$tmpdir/test"; \
	"$$tmpdir/test"

server:
	$(RACKET) vernier.rkt server --port 9876

demo:
	$(RACKET) vernier.rkt demo --port 9876 --count 25

bench:
	$(RACKET) vernier.rkt benchmark --count 10000

clean:
	@rm -rf compiled/ .racket/
	@find . -type d -name "compiled" -exec rm -rf {} +
	@find . -type d -name "__pycache__" -exec rm -rf {} +
