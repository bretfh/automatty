.PHONY: repl check deps sbcl sbcl-bin test test-term run bench latency mux-bench stress eval release app clean install uninstall

# Two ways to get what atty needs, and every target works under either. Guix is
# what it develops against and what plain `make' uses: manifest.scm names the
# lisp systems. FOREIGN=1 is for a mac or a linux without guix: ocicl.csv pins
# the same systems and `make deps' fetches them into ./ocicl, with curl and tar
# (deps.lisp; the ocicl program itself is only for changing what is pinned).
# Either way sbcl runs without the user's init file and sees exactly this
# directory and the one place the dependencies are, so what is on a machine's
# sbclrc or in its home never reaches a build. The SBCL build needs no C compiler. The separate
# Miser target links its Unix bindings into a fresh VM.
#
#   make test                       guix
#   make FOREIGN=1 deps test        whatever sbcl is on this machine
FOREIGN ?=

GUIX := guix shell -m manifest.scm --

# asdf reads this directory for atty.asd and libatty.asd, not the tree under
# it: what is under ocicl/ or dist/ is not atty's to find by itself
REGISTRY = (:source-registry (:directory \"$$PWD/\") $(DEP_TREE) :ignore-inherited-configuration)

# which sbcl runs the build, and where what it compiles goes: one place per
# sbcl, since a fasl is only good for the sbcl that wrote it
SBCL_BIN ?= sbcl
FASL_DIR ?= $$HOME/.cache/common-lisp/atty/
HEAP ?= 8GB

ifeq ($(FOREIGN),)
  IN   := $(GUIX) sh -c
  DEP_TREE := (:tree \"$$GUIX_ENVIRONMENT/share/common-lisp/\")
else
  IN   := sh -c
  DEP_TREE := (:tree \"$$PWD/ocicl/\")
endif
SBCL = $(SBCL_BIN) $(ATTY_STACK) --no-userinit --eval "(require :asdf)"
ENV := CL_SOURCE_REGISTRY="$(REGISTRY)" ASDF_OUTPUT_TRANSLATIONS="/:$(FASL_DIR)"

# the build says which commit it is; a tag makes that a version
VERSION := $(shell git describe --tags --always --dirty 2>/dev/null || echo unknown)
OS      := $(shell uname -s | tr A-Z a-z)
ARCH    := $(shell uname -m)
ifeq ($(OS),darwin)
ifneq ($(ARCH),arm64)
$(error Automatty requires Apple silicon on macOS)
endif
endif
SHA256  := $(shell command -v sha256sum >/dev/null 2>&1 && echo sha256sum || echo "shasum -a 256")

# The sbcl a release is built with: roswell's build of it for this platform,
# pinned. save-lisp-and-die puts the runtime of the sbcl that runs it into
# atty, with whatever that runtime needs; brew's needs brew's zstd and the
# macOS it was built on. roswell's link nothing but the system and run on old
# systems: glibc 2.17 on Linux and macOS 14 on Apple silicon.
SBCL_VERSION  := 2.6.8
SBCL_ARCH     := $(if $(filter arm64 aarch64,$(ARCH)),arm64,x86-64)
SBCL_PLATFORM := $(SBCL_ARCH)-$(if $(filter darwin,$(OS)),darwin,linux-glibc2.19)
SBCL_ROOT     := $(CURDIR)/sbcl/$(SBCL_VERSION)
PINNED_SBCL   := $(SBCL_ROOT)/bin/sbcl

# what make run puts on the pty, quoted so a shell does not read it first
CMD ?= ls --color=always -la /
CMD_Q = '$(subst ','\'',$(CMD))'

# where make bench puts the corpora it reads
BENCH_DIR ?= /tmp/atty-bench
SESSIONS ?= 1,10,100,1000
CHARS ?= 1k,100k,1m
PROFILE ?= cpu

repl:
	$(IN) '$(ENV) $(SBCL) --eval "(asdf:load-system :atty/all)"'

# the lisp systems atty needs, where this build looks for them. Under guix
# they are the manifest's and there is nothing to do. Otherwise deps.lisp
# fetches what ocicl.csv pins into ./ocicl.
deps:
ifeq ($(FOREIGN),)
	@echo "guix has them: manifest.scm"
else
	$(SBCL_BIN) --no-userinit --non-interactive --load deps.lisp
endif

# the pinned sbcl, in ./sbcl/<version>; sbcl-bin says where, for a PATH
sbcl: $(PINNED_SBCL)

$(PINNED_SBCL):
	mkdir -p sbcl
	curl -fsSL https://github.com/roswell/sbcl_bin/releases/download/$(SBCL_VERSION)/sbcl-$(SBCL_VERSION)-$(SBCL_PLATFORM)-binary.tar.bz2 | tar xj -C sbcl
	cd sbcl/sbcl-$(SBCL_VERSION)-$(SBCL_PLATFORM) && INSTALL_ROOT="$(SBCL_ROOT)" sh install.sh >/dev/null
	rm -rf sbcl/sbcl-$(SBCL_VERSION)-$(SBCL_PLATFORM)
	$(PINNED_SBCL) --version

sbcl-bin:
	@echo "$(SBCL_ROOT)/bin"

# load everything and say so, without running anything
check:
	$(IN) '$(ENV) $(SBCL) --non-interactive --eval "(asdf:load-system :atty/all)" --eval "(format t \"~&libatty loaded, ~D symbols~%\" (let ((n 0)) (do-external-symbols (s :libatty) (declare (ignore s)) (incf n)) n))"'

# the fiveam suite. Exits nonzero on failure.
test:
	$(IN) '$(ENV) $(SBCL) --non-interactive --eval "(asdf:test-system :atty/test)"'

# the emulator's own suite, with nothing but the emulator loaded: libatty
# depends on nothing and this is what says so
test-term:
	$(IN) '$(ENV) $(SBCL) --non-interactive --eval "(asdf:test-system :libatty)"'

# run a command on a pty and print the screen it drew:
#   make run CMD='top -b -n 1'
run:
	CMD=$(CMD_Q) $(IN) '$(ENV) $(SBCL) --non-interactive --load examples/screen.lisp'

# how many bytes a second it reads, over plain, coloured and redrawing output,
# through the parser and through a real pty. BENCH_DIR is where the corpora go.
bench:
	$(IN) '$(ENV) BENCH_DIR="$(BENCH_DIR)" $(SBCL) --non-interactive --load bench/throughput.lisp'

# what one read costs, how long a collection stops it, and what it weighs
latency:
	$(IN) '$(ENV) BENCH_DIR="$(BENCH_DIR)" $(SBCL) --non-interactive --load bench/latency.lisp'

# the program. ./atty is the whole of it: run it, put it on PATH, copy it to
# another machine. Everything it does is its own argument, not a make target.
ATTY_OUT ?= atty
# Keep Linux x86-64 SBCL thread stacks below the 2 MiB huge-page threshold.
ifeq ($(OS)-$(ARCH),linux-x86_64)
ATTY_STACK ?= --control-stack-size 1
endif
$(ATTY_OUT): build.lisp atty.asd libatty.asd automatty.asd $(wildcard src/*/*.lisp src/*/*/*.lisp src/*/*/*/*.lisp) $(wildcard readers/*/*/reader.lisp)
	$(IN) '$(ENV) ATTY_OUT="$(abspath $(ATTY_OUT))" ATTY_VERSION="$(VERSION)" $(SBCL_BIN) --dynamic-space-size $(HEAP) $(ATTY_STACK) --no-userinit --eval "(require :asdf)" --non-interactive --load build.lisp'

# the binary as a release carries it: one tarball named for the version and
# the platform, and the sum to check it by. A tag workflow uploads these.
RELEASE_DIR ?= dist/release/$(VERSION)/$(OS)-$(ARCH)
DESKTOP_DIR := $(CURDIR)/dist/desktop
ARCHIVE := atty-$(VERSION)-$(OS)-$(ARCH).tar.gz
APP_ZIP := atty-$(VERSION)-darwin-arm64-app.zip

.PHONY: archive test-upgrade
release: $(PINNED_SBCL)
	$(MAKE) archive FOREIGN=1 SBCL_BIN="$(PINNED_SBCL)" FASL_DIR="$(CURDIR)/sbcl/fasl/"

archive: desktop
	mkdir -p "$(RELEASE_DIR)"
	tar czf "$(RELEASE_DIR)/$(ARCHIVE)" -C "$(DESKTOP_DIR)" atty automatty-desktop
	cd "$(RELEASE_DIR)" && $(SHA256) $(ARCHIVE) > SHA256SUMS
	@echo "$(RELEASE_DIR)/$(ARCHIVE)"
	$(if $(filter darwin-arm64,$(OS)-$(ARCH)),$(MAKE) bundle-desktop)

.PHONY: bundle-desktop
app: desktop
	$(MAKE) bundle-desktop

bundle-desktop:
	mkdir -p "$(RELEASE_DIR)"
	stage=$$(mktemp -d "$(RELEASE_DIR)/bundle.XXXXXXXX") && \
	  mkdir -p "$$stage/Atty.app/Contents/MacOS" && \
	  cp "$(DESKTOP_DIR)/atty" "$(DESKTOP_DIR)/automatty-desktop" "$$stage/Atty.app/Contents/MacOS/" && \
	  sed 's/VERSION/$(patsubst v%,%,$(VERSION))/' macos/Info.plist > "$$stage/Atty.app/Contents/Info.plist" && \
	  ditto -c -k --norsrc --noextattr --keepParent "$$stage/Atty.app" "$(RELEASE_DIR)/$(APP_ZIP)"
	cd "$(RELEASE_DIR)" && $(SHA256) $(APP_ZIP) >> SHA256SUMS
	@echo "$(RELEASE_DIR)/$(APP_ZIP)"

test-upgrade: $(ATTY_OUT)
	test -x "$(PREVIOUS)"
	python3 -B tests/upgrade.py "$(PREVIOUS)" "$(ATTY_OUT)"

# builds atty and puts it on PATH. PREFIX defaults to /usr/local, which usually
# wants root; PREFIX=$$HOME/.local avoids that if that is already on PATH.
PREFIX ?= /usr/local

install: atty
	install -d "$(DESTDIR)$(PREFIX)/bin"
	install -m 755 atty "$(DESTDIR)$(PREFIX)/bin/atty"

uninstall:
	rm -f "$(DESTDIR)$(PREFIX)/bin/atty"

# what a frame costs: a pane blitted to a screen, diffed against what was last
# sent, and encoded as the bytes a terminal reads
# RUNS times each keystroke run; PROFILE=cpu or alloc samples every thread of it
#   make mux-bench RUNS=5 PROFILE=alloc
RUNS ?= 3
mux-bench:
	$(IN) '$(ENV) BENCH_DIR="$(BENCH_DIR)" RUNS="$(RUNS)" PROFILE="$(if $(filter command line,$(origin PROFILE)),$(PROFILE))" $(SBCL) --non-interactive --load bench/mux.lisp'

# the server under load, a profile of each run and a csv in BENCH_DIR/trace:
#   make stress SESSIONS=1,10 CHARS=1k,1m PROFILE=alloc
stress: atty
	./atty bench --sessions $(SESSIONS) --chars $(CHARS) --trace "$(BENCH_DIR)/trace" --profile $(PROFILE)

# evaluate one form in an image with the test system loaded, in ATTY/TEST, with
# the debugger left on so a fault prints its backtrace: make eval FORM='(...)'
eval:
	FORM='$(FORM)' $(IN) '$(ENV) $(SBCL) --disable-debugger --eval "(asdf:load-system :atty/test)" --eval "(in-package :atty/test)" --eval "(eval (read-from-string (uiop:getenv \"FORM\")))" --quit'

clean:
	rm -rf $(BENCH_DIR) atty dist "$$HOME/.cache/common-lisp/atty"

# Miser runs the dependency-free library from source. Read its serial load
# order from the first system only, so no ASDF or FiveAM is needed in the VM.
MISER ?= miser
REPLAY ?= $(CURDIR)/atty-replay
TERM_FILES = $(shell sed '/:in-order-to/,$$d' libatty.asd | sed -n 's/.*:file "\([^"]*\)".*/src\/term\/\1.lisp/p')
TERM_TESTS = $(shell sed -n '/:pathname "tests\/term\/"/,$$p' libatty.asd | sed -n 's/.*:file "\([^"]*\)".*/tests\/term\/\1.lisp/p')
MISER_TERM = $(MISER) $(foreach file,$(TERM_FILES),-l $(file))

.PHONY: test-portable test-miser miser-replay
test-portable:
	$(IN) '$(ENV) $(SBCL) --non-interactive --eval "(asdf:load-system :libatty)" --load tests/term/portable.lisp'

test-miser:
	$(MISER_TERM) $(foreach file,$(TERM_TESTS),-l $(file)) -e "(libatty/test:run-them)" tests/term/portable.lisp

miser-replay: test-miser
	REPLAY="$(REPLAY)" $(MISER_TERM) tools/replay.lisp

# The matrix writes JSON to stdout, progress to stderr. SPACE-separated HOSTS
# runs a subset of the adapters in tests/terminals.py.
HOSTS ?=
.PHONY: test-agents test-codex test-terminals test-clipboard test-packaged
test-packaged: $(ATTY_OUT)
	python3 -B tests/packaged.py "$(ATTY_OUT)"

.PHONY: test-pixels
test-pixels: $(ATTY_OUT)
	guix shell --no-grafts -m guix/terminals.scm -- python3 -B tests/pixels.py "$(ATTY_OUT)"

.PHONY: test-gtk-input
test-gtk-input: $(ATTY_OUT)
	guix shell --no-grafts -m guix/terminals.scm xdotool -- python3 -B tests/gtk-input.py "$(ATTY_OUT)"

test-clipboard: $(ATTY_OUT)
	guix shell --no-grafts -m guix/terminals.scm xclip xdotool -- python3 -B tests/clipboard.py "$(ATTY_OUT)"

test-agents: $(ATTY_OUT)
	python3 tests/agents.py "$(ATTY_OUT)"

# Optional live TUI check. Requires codex on PATH and uses a loopback provider.
test-codex: $(ATTY_OUT)
	python3 tests/codex.py "$(ATTY_OUT)"

test-terminals:
	@$(MAKE) --no-print-directory "$(ATTY_OUT)" >&2
	@guix shell --no-grafts -m guix/terminals.scm -- python3 tests/terminals.py --atty "$(ATTY_OUT)" $(if $(HOSTS),--hosts $(HOSTS))

# Standalone Linux application. Use a local Miser checkout with a built
# world. Rebuild the VM here to enable libffi without changing that tree.
MISER_ROOT ?= $(abspath ../miser)
MISER_DIR ?= $(CURDIR)/dist/miser-dev
MISER_OUT ?= $(MISER_DIR)/atty-miser
PPCRE ?= $(if $(FOREIGN),$(firstword $(wildcard $(CURDIR)/ocicl/cl-ppcre*)),$$GUIX_ENVIRONMENT/share/common-lisp/sbcl/cl-ppcre)
MISER_CC ?= gcc
MISER_CC_ENV = $(if $(FOREIGN),,guix shell gcc-toolchain libffi pkg-config --)
.PHONY: miser-atty test-miser-atty compare-implementations
$(MISER_DIR)/miser-vm: $(wildcard $(MISER_ROOT)/src/vm/*.[ch]) src/miser/unix.c
	mkdir -p "$(MISER_DIR)"
	$(MISER_CC_ENV) sh -c '$(MISER_CC) -std=c11 -O2 -fno-bit-tests -rdynamic -o "$@" "$(MISER_ROOT)"/src/vm/*.c src/miser/unix.c -ldl -lm -lpthread $$(pkg-config --cflags --libs libffi)'

miser-atty: $(MISER_DIR)/miser-vm
	$(IN) 'MISER_ROOT="$(MISER_ROOT)" PPCRE="$(PPCRE)" ATTY_VERSION="$(VERSION)" ATTY_OUT="$(abspath $(MISER_OUT))" "$<" --control-stack-size 16 "$(MISER_ROOT)/build/miser.mir" tools/miser.lisp'

test-miser-atty: miser-atty
	"$(MISER_OUT)" readers verify
	python3 -B tests/agents.py "$(MISER_OUT)"
	python3 -B tests/servers.py "$(MISER_OUT)"
	python3 -B tests/lifecycle.py "$(MISER_OUT)"

.PHONY: demo demo-aws
demo demo-aws: $(ATTY_OUT)
	cd examples/parcels && unset MAKELEVEL MAKEFLAGS MFLAGS && \
	  export PATH="$(dir $(abspath $(ATTY_OUT))):$$PATH" XDG_CONFIG_HOME="$$PWD" && \
	  "$(abspath $(ATTY_OUT))" -L parcels start && "$(abspath $(ATTY_OUT))" -L parcels attach parcels

.PHONY: test-servers test-ops
test-ops: test-agents test-servers
	python3 -B tests/operations.py "$(ATTY_OUT)"
	"$(abspath $(ATTY_OUT))" readers verify

test-servers: $(ATTY_OUT)
	python3 tests/servers.py "$(ATTY_OUT)"
	python3 tests/lifecycle.py "$(ATTY_OUT)"

.PHONY: test-runtime-handoff
test-runtime-handoff: miser-atty $(ATTY_OUT)
	python3 tests/lifecycle.py "$(ATTY_OUT)" "$(MISER_OUT)"
	python3 tests/lifecycle.py "$(MISER_OUT)" "$(ATTY_OUT)"

compare-implementations: miser-atty $(ATTY_OUT)
	python3 bench/implementations.py "$(ATTY_OUT)" "$(MISER_OUT)"

# Each drill creates disposable state. External services are opt-in.
.PHONY: test-recovery test-ssh test-guests test-aws test-amazon-linux
.PHONY: test-keepass
test-keepass: $(ATTY_OUT)
	$(if $(FOREIGN),,guix shell --no-grafts keepassxc -- )sh tests/keepass.sh "$(abspath $(ATTY_OUT))"

test-recovery: $(ATTY_OUT)
	python3 -B tests/verification.py "$(ATTY_OUT)"

test-ssh: $(ATTY_OUT)
	python3 -B tests/openssh.py "$(ATTY_OUT)"

# Two RAM-only guests with distinct kernels. Requires x86-64 Guix System and KVM.
GUEST_PEER ?= $(ATTY_OUT)
test-guests: $(ATTY_OUT)
	guix shell --no-grafts cpio -- python3 -Bu tests/guests.py "$(ATTY_OUT)" "$(GUEST_PEER)"

test-aws: $(ATTY_OUT)
	python3 -B tests/ec2.py "$(ATTY_OUT)"
	python3 -B tests/operations.py "$(ATTY_OUT)" --aws

# Supply a generic Linux build. Guix binaries depend on their store paths.
AMAZON_LINUX_IMAGE ?= public.ecr.aws/amazonlinux/amazonlinux:2023
test-amazon-linux:
	docker run --rm --network=none --read-only --tmpfs /tmp -w /tmp \
	  -v "$(abspath $(ATTY_OUT)):/atty:ro" -v "$(CURDIR)/tests/recovery.sh:/recovery.sh:ro" \
	  "$(AMAZON_LINUX_IMAGE)" /bin/sh /recovery.sh /atty

LGE_ROOT ?= ../lisp-game-engine-v2
.PHONY: desktop desktop-check desktop-replay desktop-studio desktop-run desktop-test desktop-parcels desktop-codex desktop-package install-desktop
desktop:
	mkdir -p "$(DESKTOP_DIR)"
	$(MAKE) ATTY_OUT="$(DESKTOP_DIR)/atty" "$(DESKTOP_DIR)/atty"
ifneq ($(FOREIGN),)
	ATTY_DESKTOP_DEPS="$(LGE_ROOT)/ocicl.csv" $(SBCL_BIN) --no-userinit --non-interactive --load deps.lisp
endif
	LGE_LOCAL="$(if $(FOREIGN),1,)" LGE_ROOT="$(LGE_ROOT)" sh desktop/build build

desktop-studio desktop-run desktop-test:
	LGE_LOCAL="$(if $(FOREIGN),1,)" LGE_ROOT="$(LGE_ROOT)" sh desktop/build $(@:desktop-%=%)

install-desktop: desktop
	install -d "$(DESTDIR)$(PREFIX)/bin"
	install -m 755 "$(DESKTOP_DIR)/atty" "$(DESKTOP_DIR)/automatty-desktop" "$(DESTDIR)$(PREFIX)/bin/"

desktop-package: desktop
	ATTY_VERSION="$(VERSION)" guix build --no-grafts -f desktop/package.scm

desktop-codex: desktop
	LGE_ROOT="$(LGE_ROOT)" sh desktop/build codex

desktop-check: desktop
	sh desktop/standalone "$(DESKTOP_DIR)"
	LGE_ROOT="$(LGE_ROOT)" sh desktop/build check

desktop-parcels: desktop
	LGE_ROOT="$(LGE_ROOT)" sh desktop/build parcels

desktop-replay: export ATTY_REPLAY=$(CURDIR)/dist/desktop/studio-steps.json
desktop-replay: desktop-check
	LGE_ROOT="$(LGE_ROOT)" sh desktop/build replay
