SHELL = /usr/bin/env bash
ROOTDIR = .
include Makefile.config_if_required
export ARCH

# By default, the OCaml programs that make runs (the compilers, the tests) do
# no major GC marking, unless they ask for a collection, until they have 128M
# words of GC work, which few of them reach: this makes the tests faster.
# Not with the debug or instrumented runtime, whose GC is under test. Upstream
# runtimes ignore the setting. An Xsmall_heap_limit in OCAMLRUNPARAM disables
# this (256k is the runtime's default); see testsuite/HACKING.adoc.
ifeq "$(USE_RUNTIME)$(findstring Xsmall_heap_limit,$(OCAMLRUNPARAM))" ""
comma := ,
ifeq "$(origin OCAMLRUNPARAM)" "undefined"
# the runtime reads CAMLRUNPARAM when OCAMLRUNPARAM is not set
OCAMLRUNPARAM := $(CAMLRUNPARAM)
endif
export OCAMLRUNPARAM := \
  Xsmall_heap_limit=128M$(if $(OCAMLRUNPARAM),$(comma)$(OCAMLRUNPARAM))
endif

dune = $(opam_exec) $(DUNE)

boot_ocamlc = main_native.exe
boot_ocamlopt = boot_ocamlopt.exe
boot_ocamlmklib = tools/ocamlmklib.exe
boot_ocamldep = tools/ocamldep.exe
boot_ocamlobjinfo = tools/objinfo.exe
ocamldir = .
toplevels_installed = top opttop

CLEAN_DUNE_WORKSPACES = \
  duneconf/main.ws

# These are getting rm -rf'd, so be careful with this.

CLEAN_DIRS = \
  _build \
  external/ast-dependent-libs/_build \
  _build_upstream \
  _compare \
  _coverage \
  _install \
  _profile \
  _runtest

CLEAN_FILES = \
  $(CLEAN_DUNE_WORKSPACES) \
  duneconf/ast-dependent-libs.ws \
  duneconf/dirs-to-ignore.inc \
  duneconf/ox-extra.inc \
  natdynlinkops \
  otherlibs/dynlink/natdynlinkops \
  ocamlopt_upstream_flags.sexp \
  ocamlopt_oxcaml_flags.sexp \
  boot_oc_cflags.sexp \
  oc_cflags.sexp \
  oc_cppflags.sexp \
  sharedlib_cflags.sexp \
  build_map_cflags.sexp \
  build_map_ccopt.sexp \
  bytecode_launcher_flags_oxcaml.sexp \
  .rsync-output \
  .rsync-output-compare \
  ocamlc \
  ocamlopt \
  .ocamldebug

DISTCLEAN_DIRS = \
  $(CLEAN_DIRS) \
  autom4te.cache

DISTCLEAN_FILES = \
  $(CLEAN_FILES) \
  Makefile.build_config \
  Makefile.config \
  config.cache \
  config.log \
  config.status \
  configure \
  configure~ \
  libtool \
  manual/src/version.tex \
  manual/src/html_processing/src/common.ml \
  ocamltest/ocamltest_config.ml \
  ocamltest/ocamltest_unix.ml \
  utils/config.common.ml \
  utils/config.generated.ml \
  utils/config.fixed_libdir.ml \
  compilerlibs/META \
  external/ocaml-jit/lib/META \
  otherlibs/dynlink/dynlink_cmo_format.mli \
  otherlibs/dynlink/dynlink_cmxs_format.mli \
  otherlibs/dynlink/dynlink_config.ml \
  otherlibs/dynlink/dynlink_platform_intf.mli \
  otherlibs/unix/unix.ml \
  stdlib/META \
  stdlib/runtime.info \
  stdlib/target_runtime.info \
  stdlib/sys.ml \
  runtime/caml/exec.h \
  runtime/caml/m.h \
  runtime/caml/s.h \
  runtime/caml/version.h \
  runtime/ld.conf \
  $(wildcard otherlibs/*/META)

ifdef dune
  CLEAN_DUNE_BIN := $(dune)
else
  CLEAN_DUNE_BIN := $(shell command -v dune 2>/dev/null)
endif

.PHONY: clean
clean:
	$(if $(filter 1,$(V)),,@)set -eu; \
	  dirs="$(CLEAN_DIRS)"; \
	  if [ -z "$$dirs" ]; then echo "Refusing to clean empty directory list" >&2; exit 1; fi; \
	  for dir in $$dirs; do \
	    case "$$dir" in ""|"/"|".") echo "Refusing to clean $$dir" >&2; exit 1;; esac; \
	  done; \
	  ws_list="$(CLEAN_DUNE_WORKSPACES)"; \
	  if [ -n "$(strip $(CLEAN_DUNE_BIN))" ]; then \
	    for ws in $$ws_list; do \
	      if [ -f $$ws ]; then \
	        if ! "$(strip $(CLEAN_DUNE_BIN))" clean --root=. --workspace=$$ws; then \
	          echo "dune clean failed for workspace $$ws, continuing with manual cleanup" >&2; \
	        fi; \
	      fi; \
	    done; \
	  fi; \
	  rm -rf -- $$dirs; \
	  rm -f -- $(CLEAN_FILES)

.PHONY: distclean
distclean: clean
	$(if $(filter 1,$(V)),,@)set -eu; \
	  dirs="$(DISTCLEAN_DIRS)"; \
	  if [ -z "$$dirs" ]; then echo "Refusing to distclean empty directory list" >&2; exit 1; fi; \
	  for dir in $$dirs; do \
	    case "$$dir" in ""|"/"|".") echo "Refusing to distclean $$dir" >&2; exit 1;; esac; \
	  done; \
	  rm -rf -- $$dirs; \
	  rm -f -- $(DISTCLEAN_FILES)

# With a relative libdir, the boot compiler's target bindir is its own
# directory, so the bytecode executables it links in the main context (e.g. the
# tests of js_of_ocaml) expect the runtime alongside it. On Linux, that is
# _build/default, as the symlinks of _build/_bootinstall are resolved.
$(ocamldir)/duneconf/ox-extra.inc: Makefile Makefile.build_config
	echo '(rule (alias runtime_all)' \
	     '(enabled_if (= %{context_name} "default"))' \
	     '(action (copy runtime/ocamlrun $(RUNTIME_NAME))))' > $@

# Whether make test also runs the testsuite under JSIR (ocamlopt -target
# js_of_ocaml and -target wasm_of_ocaml), which needs js_of_ocaml and
# wasm_of_ocaml (see jsoo-build), the Binaryen tools and node. A nix shell
# built with withJsoo=true sets OXCAML_WITH_JSIR=true.
with_jsir ?= $(if $(filter true,$(OXCAML_WITH_JSIR)),true,false)

ifeq ($(with_jsir),true)
WITH_JSOO = 1
endif

include Makefile.common-ox

.PHONY: ci
ifeq ($(coverage),yes)
ci: ci-coverage
else
ci: ci-no-coverage
endif

.PHONY: ci-no-coverage
ci-no-coverage: runtest runtest-upstream minimizer

.PHONY: ci-coverage
ci-coverage: boot-runtest coverage

# Check an existing install at $(prefix); these targets do not install.
# Both check compiler location, META paths/dependencies, native archive ownership,
# Dune availability and native toplevel/JIT/eval consumers. The bundled target
# also checks inventories and native consumers for the complete Nix library set.
.PHONY: check-installed
check-installed:
	bash tools/ci/actions/check-installed.sh "$(prefix)"

.PHONY: check-installed-bundled
check-installed-bundled:
	bash tools/ci/actions/check-installed.sh "$(prefix)" --bundled

# CR mshinwell: build is broken
# .PHONY: minimizer-upstream
# minimizer-upstream:
# 	cp chamelon/compat/dune.upstream chamelon/compat/dune
# 	$(dune) build $(ws_main) @chamelon/all

.PHONY: boot-minimizer
boot-minimizer:
	cp chamelon/compat/dune.ox chamelon/compat/dune
	$(dune) build $(ws_boot) @chamelon/all

.PHONY: minimizer
minimizer: boot-compiler
	cp chamelon/compat/dune.ox chamelon/compat/dune
	$(dune) build $(ws_main) @chamelon/all

.PHONY: hacking-externals
hacking-externals: _build/_bootinstall
	$(dune) build $(ws_boot) $(coverage_dune_flags) -w "extract_externals/extract_externals.exe"


.PHONY: hacking-runtest
hacking-runtest: _build/_bootinstall
	$(dune) build $(ws_boot) $(coverage_dune_flags) -w $(boot_targets) $(runtest_targets)

# Only needed for running the test tools by hand; runtest will take care of
# building them using Dune
.PHONY: test-tools
test-tools: boot-compiler
	$(dune) build $(ws_main) @middle_end/flambda2/tests/tools/all

.PHONY: boot-test-tools
boot-test-tools: boot-compiler
	$(dune) build @middle_end/flambda2/tests/tools/all

ARCHES=amd64 arm64
.PHONY: check_all_arches
check_all_arches: _build/_bootinstall
	STATUS=0; \
	for arch in $(ARCHES); do \
	  ARCH=$$arch $(dune) build $(ws_boot) ocamloptcomp.cma || STATUS=1; \
	done; \
	exit $$STATUS

# Compare the OxCaml installation tree against the upstream one.

.PHONY: compare
compare: _compare/config.status _install
	rm -f .rsync-output-compare
	rsync -i -a --filter=':- $$(pwd)/ocaml/.gitignore' \
	  $$(pwd)/ocaml/ $$(pwd)/_compare \
	  | grep -v '/$$' \
	  | tee .rsync-output-compare
	if [ -s .rsync-output-compare ] || ! [ -d _compare/_install ]; then \
	  (cd _compare && \
	    $(MAKE) world.opt && \
	    $(MAKE) ocamlnat && \
	    $(MAKE) install); \
	fi
	./scripts/compare.sh $$(pwd)/_compare/_install $$(pwd)/_install \
	  _install/bin/ocamlobjinfo.opt

_compare/config.status: ocaml/config.status
	set -eu; rm -rf _compare
	mkdir _compare
	rsync -a --filter=':- $$(pwd)/ocaml/.gitignore' \
	  $$(pwd)/ocaml/ $$(pwd)/_compare
	(cd _compare && ./configure $(CONFIGURE_ARGS) --prefix=$$(pwd)/_install)

.PHONY: promote
promote:
	$(dune) promotion apply $(ws_main)

.PHONY: merlin-build
merlin-build:
	$(MAKE) -C external/merlin build

.PHONY: merlin-test
merlin-test:
	$(MAKE) -C external/merlin test

.PHONY: merlin-promote
merlin-promote:
	$(MAKE) -C external/merlin test-promote

# AST-dependent libraries: ppxlib, js_of_ocaml and their dependencies, and
# the standard library compiled for ocamlopt -target js_of_ocaml and -target
# wasm_of_ocaml (which run js_of_ocaml and wasm_of_ocaml, so it can only be
# built once they are; wasm_of_ocaml also needs wasm-opt and wasm-merge from
# Binaryen in the PATH).
#
# Built with external/ast-dependent-libs as the dune root, against the
# installed compiler in $(OXCAML_INSTALL) (found through PATH and OCAMLLIB).
# That root only holds symlinks to the projects involved, which keeps the
# compiler's own dune rules and $(OXCAML_INSTALL) out of the workspace.
# Sources that are not checked in come from nix (see default.nix). The
# libraries that are only there as dependencies are symlinked into the
# oxcaml-private/ directory of the project that uses them, and are installed as
# its private sub-libraries; ppx_derivers and sexp_type, which are shipped as
# their own packages, and test-only dependencies are symlinked into
# external/ast-dependent-libs/deps/. Both are gitignored.
#
# They can also be built by the compiler build itself, against the compiler
# being built: `make compiler WITH_JSOO=1` builds them along with it, in its
# main context, and jsoo-install-shipped installs from that build.

ast_dependent_libs_root = external/ast-dependent-libs
ast_dependent_libs_deps = $(ast_dependent_libs_root)/deps
jsoo_private_deps = external/js_of_ocaml/oxcaml-private
ppxlib_private_deps = external/ppxlib/oxcaml-private
# Where the compiler's main build builds the libraries of the stdlib-jsir and
# stdlib-wasm packages (see jsoo-install-shipped).
stdlib_jsir_build = _build/main/$(ast_dependent_libs_root)/stdlib-jsir/build

# The build directory is the default, $(ast_dependent_libs_root)/_build: with an
# absolute --build-dir, dune install records absolute build-directory paths for
# library archives in the installed dune-package files.
ws_ast_dependent_libs = --root=$(ast_dependent_libs_root) \
  --workspace=$(CURDIR)/duneconf/ast-dependent-libs.ws

define dune_ast_dependent_libs_context
(lang dune 3.23)
(context (default
  (profile release)))
endef

duneconf/ast-dependent-libs.ws: export contents = $(dune_ast_dependent_libs_context)
duneconf/ast-dependent-libs.ws: Makefile

OXCAML_INSTALL ?= $(CURDIR)/_install

# OCAMLPARAM turns syntax quotations off for every compiler and ocamldep
# invocation: the vendored libraries use $ as an ordinary operator, which a
# compiler configured with --enable-syntax-quotations would reject.
ast_dependent_libs_env = \
  env -u OCAMLPATH \
    PATH="$(OXCAML_INSTALL)/bin:$(PATH)" \
    OCAMLLIB="$(OXCAML_INSTALL)/lib/ocaml" \
    OCAMLFIND_CONF=/dev/null \
    OCAMLPARAM="_,syntax-quotations=0" \
    DUNE_CACHE=disabled \
    $(build_stdlib_jsir)

# The .install files are not promoted, as some of the sources are read-only.
ast_dependent_libs_dune = \
  $(ast_dependent_libs_env) $(dune) build --promote-install-files=false

.PHONY: ast-dependent-libs-compiler
# Refresh the local compiler, but never rebuild an externally supplied install.
ifeq ($(abspath $(OXCAML_INSTALL)),$(CURDIR)/_install)
ast-dependent-libs-compiler: _install
endif
ast-dependent-libs-compiler:
	@test -x "$(OXCAML_INSTALL)/bin/ocamlc.opt" || { \
	  echo "error: no compiler in OXCAML_INSTALL=$(OXCAML_INSTALL)" >&2; \
	  exit 1; }
	@mkdir -p _build

# Against the system compiler, in an isolated dune root so that ppxlib_jane's
# (select ...) picks the upstream shim.
.PHONY: ppxlib-jane-build-boot
ppxlib-jane-build-boot:
	mkdir -p _build
	$(dune) build \
	  --root=external/ppxlib_jane \
	  --build-dir="$(CURDIR)/_build/ppxlib-jane-boot" \
	  @default

.PHONY: ast-dependent-libs-build-boot
ast-dependent-libs-build-boot: ppxlib-jane-build-boot

$(ast_dependent_libs_deps)/ppx_derivers: src_var = PPXLIB_PPX_DERIVERS_SRC
$(ast_dependent_libs_deps)/sexp_type: src_var = PPXLIB_SEXP_TYPE_SRC
$(ppxlib_private_deps)/lrgrep: src_var = PPXLIB_LRGREP_SRC
$(ppxlib_private_deps)/menhirSdk: src_var = PPXLIB_MENHIR_SDK_SRC
$(ppxlib_private_deps)/pprint: src_var = PPXLIB_PPRINT_SRC
$(ppxlib_private_deps)/cmon: src_var = PPXLIB_CMON_SRC
$(ppxlib_private_deps)/grenier: src_var = PPXLIB_GRENIER_SRC
$(jsoo_private_deps)/gen: src_var = SEDLEX_GEN_SRC
$(jsoo_private_deps)/sedlex: src_var = JSOO_SEDLEX_SRC
$(jsoo_private_deps)/cmdliner: src_var = JSOO_CMDLINER_SRC
$(jsoo_private_deps)/menhir: src_var = JSOO_MENHIR_SRC
$(jsoo_private_deps)/yojson: src_var = JSOO_YOJSON_SRC
$(ast_dependent_libs_deps)/out-channel-redirect: src_var = JSOO_OUT_CHANNEL_REDIRECT_SRC
$(ast_dependent_libs_deps)/qcheck: src_var = JSOO_QCHECK_SRC

PPXLIB_DEPS = \
  $(ast_dependent_libs_deps)/ppx_derivers \
  $(ast_dependent_libs_deps)/sexp_type \
  $(ppxlib_private_deps)/lrgrep \
  $(ppxlib_private_deps)/menhirSdk \
  $(ppxlib_private_deps)/pprint \
  $(ppxlib_private_deps)/cmon \
  $(ppxlib_private_deps)/grenier

JSOO_DEPS = \
  $(jsoo_private_deps)/gen \
  $(jsoo_private_deps)/sedlex \
  $(jsoo_private_deps)/cmdliner \
  $(jsoo_private_deps)/menhir \
  $(jsoo_private_deps)/yojson

JSOO_TEST_DEPS = \
  $(ast_dependent_libs_deps)/out-channel-redirect \
  $(ast_dependent_libs_deps)/qcheck

.PHONY: $(PPXLIB_DEPS) $(JSOO_DEPS) $(JSOO_TEST_DEPS)
$(PPXLIB_DEPS) $(JSOO_DEPS) $(JSOO_TEST_DEPS):
	@if [ -z "$($(src_var))" ]; then \
	  echo "error: $(src_var) is not set; the sources of $(@F) are provided" \
	       "by the nix development shell (see default.nix)" >&2; \
	  exit 1; \
	fi
	@mkdir -p $(@D)
	ln -sfn "$($(src_var))" $@

.PHONY: ppxlib-build
ppxlib-build: ast-dependent-libs-compiler duneconf/ast-dependent-libs.ws $(PPXLIB_DEPS)
	$(ast_dependent_libs_dune) $(ws_ast_dependent_libs) @ppxlib-libs

.PHONY: jsoo-build
jsoo-build: ast-dependent-libs-compiler duneconf/ast-dependent-libs.ws \
  $(PPXLIB_DEPS) $(JSOO_DEPS)
	$(ast_dependent_libs_dune) $(ws_ast_dependent_libs) @jsoo-libs

# The packages built by the ppxlib-libs and jsoo-libs aliases. js_of_ocaml's
# private dependencies are installed with its packages, as sub-libraries.
PPXLIB_PACKAGES = ppx_derivers sexp_type ppxlib_ast ppxlib ppxlib_jane
JSOO_PACKAGES = $(PPXLIB_PACKAGES) js_of_ocaml-compiler \
  wasm_of_ocaml-compiler js_of_ocaml-ppx js_of_ocaml-runtime js_of_ocaml \
  js_of_ocaml-toplevel

# Enables the rules of $(ast_dependent_libs_root)/stdlib-jsir, which other
# builds of the compiler's workspace leave disabled (see its dune file).
build_stdlib_jsir = OXCAML_BUILD_STDLIB_JSIR=true

stdlib_jsir_install = \
  $(call ast_dependent_libs_install,--sections=lib_root stdlib-jsir stdlib-wasm)

AST_DEPENDENT_LIBS_PREFIX ?= $(OXCAML_INSTALL)

ast_dependent_libs_install = \
  $(ast_dependent_libs_env) $(dune) install $(ws_ast_dependent_libs) \
    --prefix="$(AST_DEPENDENT_LIBS_PREFIX)" $(1)

.PHONY: ppxlib-install
ppxlib-install: ppxlib-build
	$(call ast_dependent_libs_install,$(PPXLIB_PACKAGES))

.PHONY: jsoo-install
jsoo-install: jsoo-build
	$(call ast_dependent_libs_install,$(JSOO_PACKAGES))
	$(stdlib_jsir_install)

SHIPPED_BIN_PACKAGES = js_of_ocaml-compiler wasm_of_ocaml-compiler \
  js_of_ocaml-toplevel
SHIPPED_LIB_PACKAGES = $(JSOO_PACKAGES)
SHIPPED_LIB_SECTIONS = lib,lib_root,libexec,libexec_root,stublibs

ifeq ($(WITH_JSOO),1)
compiler_jsoo_targets = @$(ast_dependent_libs_root)/jsoo-libs
compiler_jsoo_env = $(build_stdlib_jsir)
compiler: $(PPXLIB_DEPS) $(JSOO_DEPS)
endif

# From the compiler build (see above): the build is a no-op after
# `make compiler WITH_JSOO=1`.
.PHONY: jsoo-install-shipped
jsoo-install-shipped: boot-compiler $(PPXLIB_DEPS) $(JSOO_DEPS)
	$(build_stdlib_jsir) $(dune) build $(ws_main) \
	  --promote-install-files=false @$(ast_dependent_libs_root)/jsoo-libs
	$(build_stdlib_jsir) $(dune) install $(ws_main) \
	  --prefix="$(AST_DEPENDENT_LIBS_PREFIX)" \
	  --sections=bin $(SHIPPED_BIN_PACKAGES)
	$(build_stdlib_jsir) $(dune) install $(ws_main) \
	  --prefix="$(AST_DEPENDENT_LIBS_PREFIX)" \
	  --sections=$(SHIPPED_LIB_SECTIONS) $(SHIPPED_LIB_PACKAGES)
	$(build_stdlib_jsir) $(dune) install $(ws_main) \
	  --prefix="$(AST_DEPENDENT_LIBS_PREFIX)" \
	  --sections=lib_root stdlib-jsir stdlib-wasm

# The tests run in the compiler build too, against the js_of_ocaml it ships
# (the main context sets up what js_of_ocaml's dune-workspace does). The nix
# oxcaml package runs them in its check phase. The programs the tests compile
# with ocamlc, some of which use unix, are compiled with the local _install.
# Their expected outputs assume that OCAMLRUNPARAM does not ask for backtraces.
# Like `make test`, this installs the compiler: the bytecode executables of the
# tests refer to the installed ocamlrun.
.PHONY: jsoo-test
jsoo-test: install $(PPXLIB_DEPS) $(JSOO_DEPS) $(JSOO_TEST_DEPS)
	PROJECT_ROOT="$(CURDIR)/_build/main/$(ast_dependent_libs_root)/js_of_ocaml" \
	OCAMLC="env OCAMLLIB=$(CURDIR)/_install/lib/ocaml $(CURDIR)/_install/bin/ocamlc.opt" \
	CAML_LD_LIBRARY_PATH="$(CURDIR)/_install/lib/ocaml/stublibs" \
	WASM_OF_OCAML=true \
	  env -u OCAMLRUNPARAM \
	  $(dune) build $(ws_main) --promote-install-files=false \
	  @@$(ast_dependent_libs_root)/jsoo-test

ifeq ($(with_jsir),true)
install_for_test: jsoo-install-shipped
endif

.PHONY: test-without-jsir
test-without-jsir:
	$(MAKE) test with_jsir=false

.PHONY: fmt
fmt: $(dune_config_targets)
	$(if $(filter 1,$(V)),,@)bash scripts/fmt.sh


.PHONY: check-fmt
check-fmt: $(dune_config_targets)
	$(if $(filter 1,$(V)),,@)bash tools/ci/actions/check-fmt.sh

.PHONY: regen-flambda2-parser-messages
regen-flambda2-parser-messages: $(dune_config_targets)
	$(dune) build $(ws_boot) @middle_end/flambda2/parser/regen-messages --auto-promote || true

.PHONY: regen-flambda2-tests
regen-flambda2-tests: boot-compiler regen-flambda2-test-dune-rules
	$(dune) build $(ws_runstd) @middle_end/flambda2/tests/regen --auto-promote || true
	$(dune) build $(ws_runstd) @middle_end/flambda2/tests/regen

.PHONY: regen-flambda2-test-dune-rules
regen-flambda2-test-dune-rules: $(dune_config_targets)
	$(dune) build $(ws_boot) @middle_end/flambda2/tests/regen-dune-rules --auto-promote || true
	$(dune) build $(ws_boot) @middle_end/flambda2/tests/regen-dune-rules

## Build upstream compiler.
.PHONY: build_upstream
build_upstream: ocaml/config.status
	rsync -a ocaml/ _build_upstream
	(cd _build_upstream && \
	    $(MAKE) world.opt && \
	    $(MAKE) ocamlnat)

.PHONY: install_upstream
install_upstream: build_upstream
	(cd _build_upstream && $(MAKE) install)
	cp ocaml/VERSION $(prefix)/lib/ocaml/
	ln -s ocamltoplevel.cmxa \
	  $(prefix)/lib/ocaml/compiler-libs/ocamlopttoplevel.cmxa
	ln -s ocamltoplevel.a \
	  $(prefix)/lib/ocaml/compiler-libs/ocamlopttoplevel.a

.PHONY: build_and_test_upstream
build_and_test_upstream: build_upstream
	if $$(which gfortran > /dev/null 2>&1); then \
	  export LIBRARY_PATH=$$(dirname $$(gfortran -print-file-name=libgfortran.a)); \
	fi; \
	export OCAMLSRCDIR=$$(pwd)/_build_upstream \
         && cd _build_upstream/testsuite \
	 && if $$(which parallel > /dev/null 2>&1); \
            then \
	      echo "Running testsuite in parallel (nproc=$$(nproc))"; \
	      make --no-print-directory parallel; \
            else \
	      echo "Running testsuite sequentially"; \
              make --no-print-directory all; \
            fi
	cd _build_upstream && $(MAKE) check_all_arches

.PHONY: coverage
coverage: boot-runtest
	set -eu; rm -rf _coverage
	$(opam_exec) bisect-ppx-report html --tree -o _coverage \
	  --coverage-path=_build/default \
		--source-path=. \
	  --source-path=_build/default
	@echo Coverage report generated in _coverage/index.html

.PHONY: debug
.NOTPARALLEL: debug
debug: install debug-printers ocamlc ocamlopt .ocamldebug

ocamlc:
	ln -s $(prefix)/bin/ocamlc.byte ocamlc

ocamlopt:
	ln  -s $(prefix)/bin/ocamlopt.byte ocamlopt

.ocamldebug: install
	find _build/main -name '*.cmo' -type f -exec dirname {} \; | sort -u | sed 's/^/directory /' > .ocamldebug
	echo "source _build/main/$(ocamldir)/tools/debug_printers" >> .ocamldebug
