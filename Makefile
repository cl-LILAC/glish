SBCL         ?= sbcl
CC           ?= cc
CFLAGS       ?= -std=c11 -O2 -fPIC -Wall -Wextra -Werror -D_GNU_SOURCE
LDFLAGS      ?= -shared
SBCL_HEAP_MB ?= 256
BUILD_DIR    := build
SHIM_SO      := $(BUILD_DIR)/libglish_spawn.so
IMAGE        := $(BUILD_DIR)/glish

.PHONY: all build-shim build-image test test-spawn test-parser test-eval test-pty clean

all: build-shim build-image

$(BUILD_DIR):
	mkdir -p $(BUILD_DIR)

build-shim: | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(LDFLAGS) c/glish_spawn.c -o "$(SHIM_SO).tmp"
	mv -f "$(SHIM_SO).tmp" "$(SHIM_SO)"

test: build-shim
	$(SBCL) --dynamic-space-size $(SBCL_HEAP_MB) --noinform --non-interactive --load tests/run-tests.lisp

test-pty: build-image
	python3 tests/test-pty.py

test-spawn: build-shim
	$(SBCL) --dynamic-space-size $(SBCL_HEAP_MB) --noinform --non-interactive --load tests/test-spawn.lisp

test-parser:
	$(SBCL) --dynamic-space-size $(SBCL_HEAP_MB) --noinform --non-interactive --load tests/test-parser.lisp

build-image: build-shim | $(BUILD_DIR)
	$(SBCL) --dynamic-space-size $(SBCL_HEAP_MB) --noinform --non-interactive \
		--eval '(require :asdf)' \
		--eval '(asdf:load-asd (merge-pathnames "glish.asd" (truename ".")))' \
		--eval '(asdf:load-system "glish")' \
		--eval '(sb-ext:save-lisp-and-die "$(IMAGE).tmp" :toplevel (function glish:glish-main) :executable t :save-runtime-options t :compression (if (member :sb-core-compression *features*) t nil))'
	mv -f "$(IMAGE).tmp" "$(IMAGE)"

clean:
	rm -rf $(BUILD_DIR)
