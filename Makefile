## Makefile

PACKAGE_NAME := vowls
EMACS ?= emacs
VOW_URL := https://github.com/conao3/vow.el

.PHONY: all
all: help

.PHONY: help
help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Show this help)
	$(info   - make build    # Compile Elisp files)
	$(info   - make lint     # Lint Elisp files)
	$(info   - make test     # Compile Elisp files and run the tests)
	$(info   - make check    # Run lint and test)
	$(info   - make integration # Run the tests with ruff and ty)
	$(info   - make check-protocol # Check LSP conformance against Touchstone)
	$(info   - make clean    # Clean compiled files)
	$(info )

.PHONY: deps
deps:
	$(EMACS) -Q --batch --eval "(progn (setq user-emacs-directory (expand-file-name (format \".keg/%s/\" emacs-version)) package-user-dir (expand-file-name \"elpa\" user-emacs-directory)) (make-directory user-emacs-directory t) (package-initialize) (unless (package-installed-p (quote vow)) (package-vc-install \"$(VOW_URL)\")))"

.PHONY: build
build: deps
	keg build

.PHONY: lint
lint: deps
	keg lint

.PHONY: test
test: build
	keg exec $(EMACS) --batch -L . -L test -l test/$(PACKAGE_NAME)-tests.el -f cort-test-run

.PHONY: integration
integration: build
	keg exec $(EMACS) --batch -L . -L test -l test/$(PACKAGE_NAME)-integration.el -f cort-test-run

define touchstone-summary
import json
import sys

path = sys.argv[1]
with open(path, encoding="utf-8") as stream:
    report = json.load(stream)

session, = report["Sessions"]
print(f"{path}: {session['Messages']} messages, {report['Errors']} client errors, "
      f"{report['Warnings']} client warnings, {report['CounterpartFindings']} server findings, "
      f"client exit {report['CommandExitCode']}")
for finding in report["Findings"]:
    print(*(finding[key] for key in ("Severity", "Party", "Code", "Method", "Message")), sep="\t")
sys.exit(report["CommandExitCode"] != 0)
endef

.PHONY: check-protocol
check-protocol: export TOUCHSTONE_SUMMARY := $(touchstone-summary)
check-protocol: build
	@mkdir -p test-out
	@out=$$(mktemp -d test-out/touchstone.XXXXXX) || exit 1; \
	status=0; \
	for mode in strict probe; do \
	  probe=; \
	  if [ "$$mode" = probe ]; then probe=--probe-undeclared-requests; fi; \
	  report="$$out/$$mode.json"; \
	  lsp-touchstone check check-client --record-file "$$out/$$mode.ndjson" $$probe \
	    --client-command-args keg exec $(EMACS) --batch -L . -l test/$(PACKAGE_NAME)-touchstone.el \
	    > "$$report" || status=1; \
	  python3 -c "$$TOUCHSTONE_SUMMARY" "$$report" || status=1; \
	done; \
	exit $$status

.PHONY: check
check: lint test

.PHONY: clean
clean:
	keg clean
