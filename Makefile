# Makefile for whisper-gt.
#
# Package-specific settings only; every shared rule lives in
# Makefile.common, which is an identical copy across the dmg packages
# (see ../sync-makefile-common.sh).  Run `make help' for the targets.

PACKAGE = whisper-gt

EL_FILES = whisper-gt.el

# `websocket' is the runtime dependency declared in Package-Requires;
# `package-lint' is the lint tool itself.
DEPS = websocket package-lint

TEST_DIR = test

INFO_SRC = readme.org

HELP_EXTRA = "  make test-live      tests against a real recording server (see test/live/)"

include Makefile.common

# A stale whisper-gt.elc is loaded in preference to newer source, so the
# tests would run against old code: compile first.
test: compile

# Tests against a real recording server, started by the tests themselves
# with --test-file and --port 0.  Opt-in: both variables must name the
# Python and the whisper_stream.py to use; nothing is detected.
.PHONY: test-live
test-live: $(ELPA_DIR)/.installed
	@if [ -z "$$WHISPER_GT_STREAM_PYTHON" ] || [ -z "$$WHISPER_GT_STREAM_SCRIPT" ]; then \
	  echo "test-live: set WHISPER_GT_STREAM_PYTHON and WHISPER_GT_STREAM_SCRIPT"; exit 1; \
	fi
	@echo "test-live: $$($(EMACS) --version | head -1)"
	@echo "test-live: python $$WHISPER_GT_STREAM_PYTHON ($$($$WHISPER_GT_STREAM_PYTHON --version 2>&1))"
	@echo "test-live: server $$WHISPER_GT_STREAM_SCRIPT"
	@echo "test-live: transcriber $${WHISPER_GT_TRANSCRIBER_URL:-(not set: dictation test skipped)}"
	$(EMACS_BATCH) -L . -L $(TEST_DIR)/live \
	  -l $(TEST_DIR)/live/whisper-gt-live-test.el \
	  -f ert-run-tests-batch-and-exit
