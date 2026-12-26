## Makefile

PACKAGE_NAME := vowls
EMACS ?= emacs
ELSMITH ?= elsmith
VOW_URL := https://github.com/conao3/vow.el
VOW_REV := v0.2.0
SRCS := $(filter-out %-autoloads.el,$(wildcard *.el))

.PHONY: all
all: help

.PHONY: help
help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make               # Show this help)
	$(info   - make build         # Compile Elisp files)
	$(info   - make lint          # Lint Elisp, test, and benchmark files)
	$(info   - make version-check # Check uses of functions newer than the minimum Emacs)
	$(info   - make test          # Compile Elisp files and run the tests)
	$(info   - make check         # Run lint and test)
	$(info   - make integration   # Run the tests with ruff and ty)
	$(info   - make check-protocol # Check LSP conformance against Touchstone)
	$(info   - make clean         # Clean compiled files)
	$(info )

.PHONY: deps
deps:
	$(EMACS) -Q --batch --eval "(progn (setq user-emacs-directory (expand-file-name (format \".keg/%s/\" emacs-version)) package-user-dir (expand-file-name \"elpa\" user-emacs-directory)) (make-directory user-emacs-directory t) (package-initialize) (unless (package-installed-p (quote vow)) (package-vc-install \"$(VOW_URL)\" \"$(VOW_REV)\")))"

.PHONY: build
build: deps
	keg build

.PHONY: lint
lint: build
	keg lint
	keg exec $(EMACS) --batch -L . -L test --eval "(progn (require (quote bytecomp)) (let* ((tmp (make-temp-file \"vowls-test-elc-\" t)) (byte-compile-error-on-warn t) (byte-compile-dest-file-function (lambda (f) (expand-file-name (concat (file-name-nondirectory f) \"c\") tmp)))) (unwind-protect (dolist (f (directory-files \"test\" t \"\\\\.el\\\\'\")) (unless (byte-compile-file f) (kill-emacs 1))) (delete-directory tmp t))))"
	bash -n bench/vowls-bench
	python3 -B -m py_compile bench/report.py

.PHONY: version-check
version-check:
	@req=$$(grep -m 1 '^;; Package-Requires:' $(PACKAGE_NAME).el) || exit 1; \
	status=0; \
	for f in $(SRCS); do \
	  if grep -q '^;; Package-Requires:' "$$f"; then \
	    json=$$($(ELSMITH) check check-file --file "$$f" --output json) || exit 1; \
	  else \
	    json=$$(awk -v r="$$req" 'NR==2 && $$0=="" {print r; next} NR==1 {print; print r; next} {print}' "$$f" \
	      | $(ELSMITH) check check-file --file - --output json) || exit 1; \
	  fi; \
	  out=$$(printf '%s' "$$json" | jq -r '.Diagnostics[] | select(.Code == "emacs-version-requirement") | "\(.Line + 1):\(.Character + 1): \(.Message)"') || exit 1; \
	  if [ -n "$$out" ]; then printf '%s\n' "$$out" | sed "s|^|$$f:|"; status=1; fi; \
	done; \
	exit $$status

.PHONY: test
test: build
	keg exec $(EMACS) --batch -L . -L test -l test/$(PACKAGE_NAME)-tests.el -f cort-test-run
	keg exec $(EMACS) --batch -L . -L test -l test/$(PACKAGE_NAME)-tests.el -f ert-run-tests-batch-and-exit

.PHONY: integration
integration: build
	keg exec $(EMACS) --batch -L . -L test -l test/$(PACKAGE_NAME)-integration.el -f cort-test-run

define touchstone-summary
import json
import sys

path = sys.argv[1]
mode = sys.argv[2] if len(sys.argv) > 2 else "strict"
with open(path, encoding="utf-8") as stream:
    report = json.load(stream)

expected_probes = (
    {
        ("server", "capability/client-did-not-declare", "window/workDoneProgress/create"),
        ("server", "capability/dynamic-registration-not-supported", "client/registerCapability"),
        ("server", "capability/client-did-not-declare", "workspace/configuration"),
    }
    if mode == "probe"
    else set()
)
unexpected_findings = [
    f for f in report["Findings"]
    if (f["Party"], f["Code"], f["Method"]) not in expected_probes
]

session, = report["Sessions"]
print(f"{path}: {session['Messages']} messages, {report['Errors']} client errors, "
      f"{report['Warnings']} client warnings, {report['CounterpartFindings']} server findings, "
      f"client exit {report['CommandExitCode']}")
for finding in unexpected_findings:
    print(*(finding[key] for key in ("Severity", "Party", "Code", "Method", "Message")), sep="\t")
sys.exit(
    report["CommandExitCode"] != 0
    or report["Errors"] != 0
    or report["Warnings"] != 0
    or report["CounterpartFindings"] != len(expected_probes)
    or bool(unexpected_findings)
)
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
	  python3 -c "$$TOUCHSTONE_SUMMARY" "$$report" "$$mode" || status=1; \
	done; \
	exit $$status

.PHONY: check
check: lint test

.PHONY: clean
clean:
	keg clean
