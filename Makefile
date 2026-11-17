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

include Makefile.common
