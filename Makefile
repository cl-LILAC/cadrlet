CC ?= gcc
CFLAGS ?= -std=c11 -O2 -Wall -Wextra -Werror -fPIC
SBCL ?= sbcl
SBCL_HEAP_MB ?= 160
CL_SIDE2_DIR ?= $(abspath ../cl-side2)
GLISH_DIR ?= $(abspath ../glish)
HAS_GLISH := $(wildcard $(GLISH_DIR)/glish.asd)

SHIM := build/libcadrlet_tty.so
INPUT_SHIM := build/libcadrlet_input.so
BIN := build/cadrlet

CL_SIDE2_CORE_FILES := \
	src/package.lisp \
	src/json.lisp \
	src/ws-frame.lisp \
	src/frame-binary.lisp \
	src/model.lisp \
	src/transport.lisp \
	src/tls.lisp \
	src/client.lisp

CL_SIDE2_CORE_SRCS := $(addprefix $(CL_SIDE2_DIR)/,$(CL_SIDE2_CORE_FILES))

LISP_SRCS := \
	lisp/package.lisp \
	lisp/ffi.lisp \
	lisp/json.lisp \
	lisp/grid.lisp \
	lisp/ws.lisp \
	lisp/hardware.lisp \
	lisp/side2.lisp \
	lisp/switchyard.lisp \
	lisp/generix.lisp \
	lisp/glish-bridge.lisp \
	lisp/ui.lisp \
	lisp/wifi.lisp \
	lisp/juice.lisp \
	lisp/greeter.lisp \
	lisp/main.lisp

.PHONY: all shim test test-128m build-image build-alpine-x86 build-debian-arm64 clean

all: build-image

$(SHIM): c/cadrlet_tty.c c/cadrlet_tty.h
	@mkdir -p build
	$(CC) $(CFLAGS) -shared -o $@ c/cadrlet_tty.c

$(INPUT_SHIM): c/cadrlet_input.c
	@mkdir -p build
	$(CC) $(CFLAGS) -shared -o $@ c/cadrlet_input.c -ldl

shim: $(SHIM) $(INPUT_SHIM)

test: $(SHIM) $(CL_SIDE2_CORE_SRCS)
	scratch=$$(mktemp -d) || exit 1; trap 'rm -rf -- "$$scratch"' EXIT; \
	export HOME="$$scratch" XDG_RUNTIME_DIR="$$scratch/run" XDG_CONFIG_HOME="$$scratch/config" \
		XDG_STATE_HOME="$$scratch/state" XDG_CACHE_HOME="$$scratch/cache" XDG_DATA_HOME="$$scratch/data"; \
	mkdir -m 700 "$$XDG_RUNTIME_DIR"; \
	CADRLET_SHIM=$(CURDIR)/$(SHIM) CL_SIDE2_DIR=$(CL_SIDE2_DIR) GLISH_SHIM_PATH=$(GLISH_DIR)/build/libglish_spawn.so \
		$(SBCL) --dynamic-space-size $(SBCL_HEAP_MB) \
		--noinform --non-interactive --disable-debugger \
		--eval '(require :asdf)' \
		--eval '(when (probe-file "$(GLISH_DIR)/glish.asd") (asdf:load-asd (truename "$(GLISH_DIR)/glish.asd")) (asdf:load-system "glish"))' \
		--load tests/test-cadrlet.lisp

test-128m:
	$(MAKE) SBCL_HEAP_MB=128 test

build-image: $(SHIM) $(CL_SIDE2_CORE_SRCS) $(LISP_SRCS)
	@mkdir -p build
	CADRLET_SHIM=$(CURDIR)/$(SHIM) CL_SIDE2_DIR=$(CL_SIDE2_DIR) GLISH_SHIM_PATH=$(GLISH_DIR)/build/libglish_spawn.so \
		$(SBCL) --dynamic-space-size $(SBCL_HEAP_MB) \
		--noinform --non-interactive --disable-debugger \
		--eval '(require :asdf)' \
		--eval '(when (probe-file "$(GLISH_DIR)/glish.asd") (asdf:load-asd (truename "$(GLISH_DIR)/glish.asd")) (asdf:load-system "glish"))' \
		--eval '(dolist (f (list $(foreach s,$(CL_SIDE2_CORE_SRCS),"$(s)") $(foreach s,$(LISP_SRCS),"$(s)"))) (load f))' \
		--eval '(setf cadrlet::*tty-shim-loaded* nil)' \
		--eval '(let ((s (and (find-package "GLISH.POSIX") (find-symbol "*SHIM-LOADED-P*" "GLISH.POSIX")))) (when s (setf (symbol-value s) nil)))' \
		--eval '(sb-ext:save-lisp-and-die "$(BIN)" :toplevel (function cadrlet::toplevel-entry) :executable t :compression t :save-runtime-options t)'
	@ls -lh $(BIN) $(SHIM)

build-alpine-x86:
	@test -f "$(CL_SIDE2_DIR)/src/client.lisp" || { echo "ERROR: CL_SIDE2_DIR=$(CL_SIDE2_DIR) missing src/client.lisp" >&2; exit 1; }
	@mkdir -p build/alpine-x86
	podman run --rm --arch 386 -v "$(CURDIR):/src:Z" -v "$(CL_SIDE2_DIR):/cl-side2:ro" $(if $(HAS_GLISH),-v "$(GLISH_DIR):/glish:ro") docker.io/library/alpine:3.25 sh -eu -c '\
		echo "https://dl-cdn.alpinelinux.org/alpine/v3.25/main" > /etc/apk/repositories; \
		echo "https://dl-cdn.alpinelinux.org/alpine/v3.25/community" >> /etc/apk/repositories; \
		apk add --no-cache gcc musl-dev sbcl >/dev/null; \
		cd /src; \
		gcc -std=c11 -O2 -Wall -Wextra -Werror -fPIC -shared -o build/alpine-x86/libcadrlet_tty.so c/cadrlet_tty.c; \
		gcc -std=c11 -O2 -Wall -Wextra -Werror -fPIC -shared -o build/alpine-x86/libcadrlet_input.so c/cadrlet_input.c; \
		if [ -f /glish/c/glish_spawn.c ]; then \
			gcc -std=c11 -O2 -Wall -Wextra -Werror -D_GNU_SOURCE -fPIC -shared -o /tmp/libglish_spawn.so /glish/c/glish_spawn.c; \
			cp /tmp/libglish_spawn.so build/alpine-x86/libglish_spawn.so; \
		fi; \
		CADRLET_SHIM=/src/build/alpine-x86/libcadrlet_tty.so CL_SIDE2_DIR=/cl-side2 GLISH_SHIM_PATH=/tmp/libglish_spawn.so sbcl --dynamic-space-size 128 \
			--noinform --non-interactive --disable-debugger \
			--eval "(require :asdf)" \
			--eval "(when (probe-file \"/glish/glish.asd\") (asdf:load-asd (truename \"/glish/glish.asd\")) (asdf:load-system \"glish\"))" \
			--eval "(dolist (f (list $(foreach f,$(CL_SIDE2_CORE_FILES),\"/cl-side2/$(f)\") $(foreach f,$(LISP_SRCS),\"$(f)\"))) (load f))" \
			--eval "(setf cadrlet::*tty-shim-loaded* nil)" \
			--eval "(let ((s (and (find-package \"GLISH.POSIX\") (find-symbol \"*SHIM-LOADED-P*\" \"GLISH.POSIX\")))) (when s (setf (symbol-value s) nil)))" \
			--eval "(sb-ext:save-lisp-and-die \"build/alpine-x86/cadrlet\" :toplevel (function cadrlet::toplevel-entry) :executable t :compression t :save-runtime-options t)"; \
		ls -lh build/alpine-x86/cadrlet build/alpine-x86/libcadrlet_tty.so'

ARM64_BUILDER_IMAGE ?= localhost/lilac-arm64-builder

build-debian-arm64:
	@test -f "$(CL_SIDE2_DIR)/src/client.lisp" || { echo "ERROR: CL_SIDE2_DIR=$(CL_SIDE2_DIR) missing src/client.lisp" >&2; exit 1; }
	@mkdir -p build/debian-arm64
	podman run --rm --arch arm64 --memory=2g --memory-swap=2g --cpus=4 -v "$(CURDIR):/src:Z" -v "$(CL_SIDE2_DIR):/cl-side2:ro" $(if $(HAS_GLISH),-v "$(GLISH_DIR):/glish:ro") "$(ARM64_BUILDER_IMAGE)" bash -euo pipefail -c '\
		cd /src; \
		gcc -std=c11 -O2 -Wall -Wextra -Werror -fPIC -shared -o build/debian-arm64/libcadrlet_tty.so c/cadrlet_tty.c; \
		gcc -std=c11 -O2 -Wall -Wextra -Werror -fPIC -shared -o build/debian-arm64/libcadrlet_input.so c/cadrlet_input.c -ldl; \
		if [ -f /glish/c/glish_spawn.c ]; then \
			gcc -std=c11 -O2 -Wall -Wextra -Werror -D_GNU_SOURCE -fPIC -shared -o /tmp/libglish_spawn.so /glish/c/glish_spawn.c; \
			cp /tmp/libglish_spawn.so build/debian-arm64/libglish_spawn.so; \
		fi; \
		CADRLET_SHIM=/src/build/debian-arm64/libcadrlet_tty.so CL_SIDE2_DIR=/cl-side2 GLISH_SHIM_PATH=/tmp/libglish_spawn.so sbcl --dynamic-space-size 384 \
			--noinform --non-interactive --disable-debugger \
			--eval "(require :asdf)" \
			--eval "(when (probe-file \"/glish/glish.asd\") (asdf:load-asd (truename \"/glish/glish.asd\")) (asdf:load-system \"glish\"))" \
			--eval "(dolist (f (list $(foreach f,$(CL_SIDE2_CORE_FILES),\"/cl-side2/$(f)\") $(foreach f,$(LISP_SRCS),\"$(f)\"))) (load f))" \
			--eval "(setf cadrlet::*tty-shim-loaded* nil)" \
			--eval "(let ((s (and (find-package \"GLISH.POSIX\") (find-symbol \"*SHIM-LOADED-P*\" \"GLISH.POSIX\")))) (when s (setf (symbol-value s) nil)))" \
			--eval "(sb-ext:save-lisp-and-die \"build/debian-arm64/cadrlet\" :toplevel (function cadrlet::toplevel-entry) :executable t :compression t :save-runtime-options t)"; \
		ls -lh build/debian-arm64/cadrlet build/debian-arm64/libcadrlet_tty.so build/debian-arm64/libcadrlet_input.so'

clean:
	rm -rf build
