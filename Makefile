CHARON_HOME 	?= $(dir $(abspath $(lastword $(MAKEFILE_LIST))))/charon
KRML_HOME 	?= $(dir $(abspath $(lastword $(MAKEFILE_LIST))))/karamel
LIBCRUX_HOME 	?= $(dir $(abspath $(lastword $(MAKEFILE_LIST))))/libcrux
EURYDICE	?= ./eurydice $(EURYDICE_FLAGS)
CHARON		?= $(CHARON_HOME)/bin/charon

BROKEN_TESTS		= where_clauses println chunks mutable_slice_range issue_99 issue_14 issue_311
TEST_DIRS		= $(filter-out $(BROKEN_TESTS),$(basename $(notdir $(wildcard test/*.rs))))

# Warn on old versions of bash
_ := $(shell bash -c '(( $${BASH_VERSION%%.*} >= 4 ))')
ifneq ($(.SHELLSTATUS),0)
_: $(error "bash version is too old; hint: brew install bash")
endif

# Warn on old versions of make
ifeq (3.81,$(MAKE_VERSION))
  $(error You seem to be using the OSX antiquated Make version. Hint: brew \
    install make, then invoke gmake instead of make)
endif

# Enable `foo/**` glob syntax
SHELL := bash -O globstar 

ifeq ($(shell uname -s),Darwin)
  ifeq (,$(shell which gsed))
    $(error gsed not found; try brew install gnu-sed)
  endif
  SED=gsed
else
  SED=sed
endif

ifneq ($(shell $(CHARON) version), $(shell cat .charon_version &>/dev/null || true))
  _ := $(shell $(CHARON) version > .charon_version)
endif

.PHONY: all
all: format-check
	@ocamlfind list | grep -q charon || test -L lib/charon || echo "⚠️⚠️⚠️ Charon not found; we suggest run 'make setup-charon'"
	@ocamlfind list | grep -q krml || test -L lib/krml || echo "⚠️⚠️⚠️ krml not found; we suggest run 'make setup-karamel'"
	$(MAKE) build

.PHONY: build
build: check-karamel check-charon
	dune build && ln -sf _build/default/bin/main.exe eurydice

CFLAGS		:= -Wall -Werror -Wno-unused-variable -Wno-unused-but-set-variable $(CFLAGS) -I$(KRML_HOME)/include
CXXFLAGS	:= -std=c++17

test: $(addprefix test-,$(TEST_DIRS)) custom-test-libcrux-ml-kem-no-const custom-test-array custom-test-for testxx-result check-charon check-libcrux test-libcrux-ml-kem

clean-and-test:
	$(MAKE) clean-llbc
	$(MAKE) test

.PRECIOUS: %.llbc
%.llbc: %.rs .charon_version
	# --mir elaborated --add-drop-bounds 
	$(CHARON) rustc --preset=eurydice --dest-file "$@" $(CHARON_EXTRA) -- -Aunused $<

out/test-%/main.c: test/main.c
	mkdir -p out/test-$*
	sed 's/__NAME__/$*/g' $< > $@

test/issue_99.llbc: CHARON_EXTRA = \
  --include=core::option::*::as_ref

test/issue_105.llbc: CHARON_EXTRA = \
  --include=core::result::*::branch \
  --include=core::result::*::from_residual \
  --include=core::result::*::eq \
  --include=core::cmp::* \
  --include=core::convert::*

test/array2d.llbc: CHARON_EXTRA = --include=core::array::equality::*

test/core_num.llbc: CHARON_EXTRA = \
  --include=core::num::*::BITS \
  --include=core::num::*::MAX

test/issue_461.llbc: CHARON_EXTRA = \
  --include=core::num::*::MAX \
  --include=core::num::*::MIN

test/println.llbc: CHARON_EXTRA = \
  --include=core::fmt::Arguments --include=core::fmt::rt::*::new_const \
  --include=core::fmt::rt::Argument

test/option.llbc: CHARON_EXTRA = \
  --include=core::option::*

test/lvalue.llbc: CHARON_EXTRA = \
  --mir elaborated

test-substr: EXTRA_C = -I../../test ../../test/substr_impl.c
test-substr: EXTRA = --config test/substr.yaml
test-partial_eq: EXTRA_C = ../../test/partial_eq_stubs.c
test-nested_arrays: EXTRA = -funroll-loops 0
test-array: EXTRA = -fcomments
test-symcrust: CFLAGS += -Wno-unused-function
test-more_str: EXTRA_C = ../../test/core_str_lib.c
test-more_primitive_types: EXTRA = --config test/more_primitive_types.yaml
test-global_ref: EXTRA_C = ../../test/core_cmp_lib.c
test-lvalue: CFLAGS += -Wno-unused-but-set-variable
test-issue_shift: CFLAGS += -fsanitize=undefined
test-borrow_in_block: CFLAGS += -fsanitize=address


test-%: test/%.llbc out/test-%/main.c | all
	$(EURYDICE) $(EXTRA) --output out/test-$* $<
	$(SED) -i 's/  KaRaMeL version: .*//' out/test-$*/**/*.{c,h} # This changes on every commit
	$(SED) -i 's/  KaRaMeL invocation: .*//' out/test-$*/**/*.{c,h} # This changes between local and CI
	cd out/test-$* && $(CC) $(CFLAGS) -I. -I../../include $(EXTRA_C) $*.c main.c && ./a.out

# C++ tests

out/testxx-%/main.cc: test/main.c
	mkdir -p out/testxx-$*
	sed 's/__NAME__/$*/g' $< > $@

testxx-%: test/%.llbc out/testxx-%/main.cc | all
	$(EURYDICE) $(EXTRA) -fc++17-compat --output out/testxx-$* $<
	$(SED) -i 's/  KaRaMeL version: .*//' out/testxx-$*/**/*.{c,h} # This changes on every commit
	$(SED) -i 's/  KaRaMeL invocation: .*//' out/testxx-$*/**/*.{c,h} # This changes between local and CI
	mv out/testxx-$*/$*.c out/testxx-$*/$*.cc
	cd out/testxx-$* && $(CXX) $(CXXFLAGS) $(CFLAGS) -I. -I../../include $(EXTRA_C) $*.cc main.cc && ./a.out

custom-test-array: test-array
	grep -q XXX1 out/test-array/array.c && \
	grep -q XXX2 out/test-array/array.c && \
	true

custom-test-for: test-for
	! grep -q while out/test-for/for.c

# libcrux tests

custom-test-libcrux-ml-kem-no-const: test/libcrux-ml-kem.llbc
	mkdir -p out/test-libcrux-ml-kem-no-const
	$(EURYDICE) --config test/libcrux-ml-kem/c.yaml -funroll-loops 16 \
	  $< --keep-going --output out/test-libcrux-ml-kem-no-const --no-const
	$(SED) -i 's/  KaRaMeL version: .*//' out/test-libcrux-ml-kem-no-const/**/*.{c,h} # This changes on every commit
	$(SED) -i 's/  KaRaMeL invocation: .*//' out/test-libcrux-ml-kem-no-const/**/*.{c,h} # This changes between local and CI

test-libcrux-%: test/libcrux-%.llbc
	mkdir -p out/test-libcrux-$*
	$(EURYDICE) --config test/libcrux-$*/c.yaml -funroll-loops 16 \
	  $< --keep-going --output out/test-libcrux-$*
	$(SED) -i 's/  KaRaMeL version: .*//' out/test-libcrux-$*/**/*.{c,h} # This changes on every commit
	$(SED) -i 's/  KaRaMeL invocation: .*//' out/test-libcrux-$*/**/*.{c,h} # This changes between local and CI
	cd test/libcrux-$*/ && cmake $(CMAKE_FLAGS) -B build -G "Ninja Multi-Config" && cmake --build build --config Debug
	cd test/libcrux-$*/ && ./build/Debug/$(subst -,_,$*)_test
	cd test/libcrux-$*/ && if [ -x ./build/Debug/sha3_test ]; then ./build/Debug/sha3_test; fi


.PHONY: .FORCE

test/libcrux-%.llbc: .FORCE
	@# Use our committed `Cargo.lock` by default.
	cp libcrux-Cargo.lock $(LIBCRUX_HOME)/Cargo.lock
	RUSTFLAGS="-Cdebug-assertions=no --cfg eurydice" $(CHARON) cargo --preset eurydice \
	  --include 'libcrux_sha3' \
	  --include 'libcrux_secrets' \
	  --include=core::option::* \
	  --rustc-arg='-Aunused' \
	  --start-from libcrux_$(subst -,_,$*) --start-from libcrux_sha3 \
	  --include 'core::num::*::BITS' --include 'core::num::*::MAX' \
	  --dest-file $$PWD/$@ -- \
	  --manifest-path $(LIBCRUX_HOME)/libcrux-$*/Cargo.toml \
	  --target=x86_64-apple-darwin
	@# Commit the `Cargo.lock` so that the nix CI can use it
	cp $(LIBCRUX_HOME)/Cargo.lock libcrux-Cargo.lock

.PRECIOUS: out/%
out/%:
	mkdir -p $@

.PHONY: check-dependencies
check-dependencies: check-karamel check-charon check-libcrux
# % can be "charon", "karamel" or "libcrux".
.PHONY: check-%
check-%:
	@bash ./scripts/check-dependency.sh "$*"
.PHONY: setup-%
setup-%:
	bash ./scripts/check-dependency.sh "$*" --force

.PHONY: nix-magic
nix-magic:
	nix flake update karamel charon libcrux --extra-experimental-features nix-command --extra-experimental-features flakes

nix-update-%:
	PROJECT_REMOTE=$(shell cd $* && git config --get remote.origin.url | cut -d ':' -f 2 | sed s/.git//g); \
	PROJECT_REV=$(shell cd $* && git rev-parse head); \
	nix flake update $* --override-input $* "github:$$PROJECT_REMOTE/$$PROJECT_REV"

# Updates `flake.lock` with the latest commit from our local charon clone (the one that is symlinked into `lib/charon`).
.PHONY: update-charon-pin
update-charon-pin:
	nix-shell -p jq --run ./scripts/update-charon-pin.sh

FORMAT_FILE=include/eurydice_glue.h

.PHONY: format-check
format-check:
	FORMAT_FILE=$(FORMAT_FILE) ./scripts/format.sh check

.PHONY: format-apply
format-apply:
	FORMAT_FILE=$(FORMAT_FILE) ./scripts/format.sh apply

.PHONY: clean-llbc
clean-llbc:
	rm test/*.llbc || true

debug-ppx-%: lib/%
	dune describe pp $<
