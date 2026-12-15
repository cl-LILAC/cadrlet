CC ?= gcc
CFLAGS ?= -std=c11 -O2 -Wall -Wextra -Werror -fPIC
SBCL ?= sbcl
SBCL_HEAP_MB ?= 128

SHIM := build/libcadrlet_tty.so
BIN := build/cadrlet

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
	lisp/ui.lisp \
	lisp/juice.lisp \
	lisp/greeter.lisp \
	lisp/main.lisp

.PHONY: all shim test build-image build-alpine-x86 clean

all: build-image

$(SHIM): c/cadrlet_tty.c c/cadrlet_tty.h
	@mkdir -p build
	$(CC) $(CFLAGS) -shared -o $@ c/cadrlet_tty.c

shim: $(SHIM)

test: $(SHIM)
	CADRLET_SHIM=$(CURDIR)/$(SHIM) $(SBCL) --dynamic-space-size $(SBCL_HEAP_MB) \
		--noinform --non-interactive --disable-debugger \
		--load tests/test-cadrlet.lisp

build-image: $(SHIM) $(LISP_SRCS)
	@mkdir -p build
	CADRLET_SHIM=$(CURDIR)/$(SHIM) $(SBCL) --dynamic-space-size $(SBCL_HEAP_MB) \
		--noinform --non-interactive --disable-debugger \
		--eval '(dolist (f (list $(foreach s,$(LISP_SRCS),"$(s)"))) (load f))' \
		--eval '(setf cadrlet::*tty-shim-loaded* nil)' \
		--eval '(sb-ext:save-lisp-and-die "$(BIN)" :toplevel (function cadrlet::toplevel-entry) :executable t :compression t :save-runtime-options t)'
	@ls -lh $(BIN) $(SHIM)

build-alpine-x86:
	@mkdir -p build/alpine-x86
	podman run --rm --arch 386 -v "$(CURDIR):/src:Z" docker.io/library/alpine:3.25 sh -eu -c '\
		echo "https://dl-cdn.alpinelinux.org/alpine/v3.25/main" > /etc/apk/repositories; \
		echo "https://dl-cdn.alpinelinux.org/alpine/v3.25/community" >> /etc/apk/repositories; \
		apk add --no-cache gcc musl-dev sbcl >/dev/null; \
		cd /src; \
		gcc -std=c11 -O2 -Wall -Wextra -Werror -fPIC -shared -o build/alpine-x86/libcadrlet_tty.so c/cadrlet_tty.c; \
		CADRLET_SHIM=/src/build/alpine-x86/libcadrlet_tty.so sbcl --dynamic-space-size 96 \
			--noinform --non-interactive --disable-debugger \
			--eval "(dolist (f (list \"lisp/package.lisp\" \"lisp/ffi.lisp\" \"lisp/json.lisp\" \"lisp/grid.lisp\" \"lisp/ws.lisp\" \"lisp/hardware.lisp\" \"lisp/side2.lisp\" \"lisp/switchyard.lisp\" \"lisp/generix.lisp\" \"lisp/ui.lisp\" \"lisp/juice.lisp\" \"lisp/greeter.lisp\" \"lisp/main.lisp\")) (load f))" \
			--eval "(setf cadrlet::*tty-shim-loaded* nil)" \
			--eval "(sb-ext:save-lisp-and-die \"build/alpine-x86/cadrlet\" :toplevel (function cadrlet::toplevel-entry) :executable t :compression t :save-runtime-options t)"; \
		ls -lh build/alpine-x86/cadrlet build/alpine-x86/libcadrlet_tty.so'

clean:
	rm -rf build
