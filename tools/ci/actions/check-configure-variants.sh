#!/usr/bin/env bash

#**************************************************************************#
#*                                                                        *#
#*                                 OCaml                                  *#
#*                                                                        *#
#*                  Jacob Van Buren, Jane Street, New York                *#
#*                                                                        *#
#*   Copyright 2026 Jane Street Group LLC                                 *#
#*                                                                        *#
#*   All rights reserved.  This file is distributed under the terms of    *#
#*   the GNU Lesser General Public License version 2.1, with the          *#
#*   special exception on linking described in the file LICENSE.          *#
#*                                                                        *#
#**************************************************************************#

# Check what configure decides about codegen variants in situations that no
# build of the compiler meets: a C compiler that cannot link AddressSanitizer
# executables, as a Clang installed without the AddressSanitizer runtime
# library of compiler-rt cannot; every rule of the --enable-<axis>,
# --disable-<axis> and --with-codegen-variants options; other targets. The
# table below has one run of configure for each rule, with what it must
# decide; the checks after it look at what some of the runs wrote.
#
#   check-configure-variants.sh [CC]
#
# CC (default: clang) must be a Clang for x86_64 Linux that can link
# AddressSanitizer executables. Run it in a source tree whose configure
# script has been generated; it configures in temporary directories and
# changes nothing in the tree.

set -euo pipefail
srcdir=$(cd "$(dirname "$0")/../../.." && pwd)
cc=$(command -v "${1:-clang}") || { echo "$0: no ${1:-clang}" >&2; exit 2; }
# configure runs in other directories.
case $cc in /*) ;; *) cc=$PWD/$cc ;; esac
[ -x "$srcdir/configure" ] ||
  { echo "$0: $srcdir/configure is missing: run autoconf" >&2; exit 2; }
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# configure uses the value of CC as a command line, which a path with a
# space in it is not: the compilers go by plain names in a directory of
# PATH. The second is the same compiler without the library: its links with
# -fsanitize=address fail, and nothing else does.
mkdir "$work/bin"
export CHECK_CONFIGURE_VARIANTS_CC=$cc
cat > "$work/bin/cc-with-asan-runtime" <<'END'
#!/bin/sh
exec "$CHECK_CONFIGURE_VARIANTS_CC" "$@"
END
cat > "$work/bin/cc-without-asan-runtime" <<'END'
#!/bin/sh
link=true
for arg; do
  case $arg in -c | -E | -S | -M | -MM) link=false ;; esac
done
if $link; then
  for arg; do
    case $arg in
      -fsanitize=address)
        echo "ld: cannot find libclang_rt.asan.a" >&2
        exit 1 ;;
    esac
  done
fi
exec "$CHECK_CONFIGURE_VARIANTS_CC" "$@"
END
chmod +x "$work/bin/cc-with-asan-runtime" "$work/bin/cc-without-asan-runtime"
PATH=$work/bin:$PATH

# A line of the table is one run of configure and what it must decide:
#   builds NAME WHERE LIST [OPTION]...
#     it succeeds, and builds exactly the variants of LIST besides base
#   refuses NAME WHERE PATTERN [OPTION]...
#     it fails, with an error that matches PATTERN
# WHERE is `here`, for this machine and CC; `no-asan`, for this machine and
# the compiler that cannot link AddressSanitizer executables; or the triplet
# of another target. No machine is needed for what configure decides from
# the target: it is given the triplet as the one of the build machine, and
# tests the C compiler of this machine believing that.
# The run is in $work/NAME: its exit code goes to the file status there and
# its output to the file log. The runs go on at the same time, one per
# processor at most.
processors=$(getconf _NPROCESSORS_ONLN 2> /dev/null || echo 4)
names=()
declare -A outcome expected run
start() {
  local name=$2 where=$3 compiler='cc-with-asan-runtime'
  outcome[$name]=$1
  expected[$name]=$4
  shift 4
  run[$name]="configure${*:+ $*}"
  case $where in
    here) ;;
    no-asan)
      compiler='cc-without-asan-runtime'
      run[$name]+=' with a compiler that cannot link AddressSanitizer'
      run[$name]+=' executables' ;;
    *)
      run[$name]+=" for $where"
      set -- "--build=$where" "--host=$where" "$@" ;;
  esac
  names+=("$name")
  while [ "$(jobs -rp | wc -l)" -ge "$processors" ]; do sleep 1; done
  (
    status=0
    mkdir -p "$work/$name"
    cd "$work/$name"
    "$srcdir/configure" CC="$compiler" "$@" > log 2>&1 || status=$?
    echo "$status" > status
  ) &
}
builds() { start builds "$@"; }
refuses() { start refuses "$@"; }

# The automatic list here, and parts of the errors.
all='asan-fp fp fp-sc poll sc'
cannot_link='cannot link an Address Sanitizer executable'
no_fp='frame pointers not supported on this platform'
unbuildable='codegen variants cannot be built'
arm64=aarch64-unknown-linux-gnu
riscv=riscv64-unknown-linux-gnu

# With no option, the automatic list. It has asan-fp only where the C
# compiler can link AddressSanitizer executables; where it cannot, asking
# for AddressSanitizer is an error.
builds control here "$all"
builds plain no-asan 'fp fp-sc poll sc'
refuses listed-asan no-asan "'asan-fp' cannot be built: .*$cannot_link" \
  --with-codegen-variants=asan-fp
refuses enabled-asan no-asan "--enable-address-sanitizer: .*$cannot_link" \
  --enable-address-sanitizer
# The option that used to allow a program several domains is accepted, on
# and off, and changes nothing.
builds multidomain here "$all" --enable-multidomain
builds no-multidomain here "$all" --disable-multidomain
# No variant, variants without frame pointers, and one with frame pointers
# where the user's flags drop them: for the C flags, below.
builds none here '' --disable-codegen-variants
builds nofp here 'poll sc' --with-codegen-variants=poll,sc
builds omit here 'fp-sc' --with-codegen-variants=fp-sc \
  COMPILER_BYTECODE_CFLAGS=-fomit-frame-pointer \
  COMPILER_NATIVE_CFLAGS=-fomit-frame-pointer \
  COMPILER_BYTECODE_CPPFLAGS=-fomit-frame-pointer \
  COMPILER_NATIVE_CPPFLAGS=-fomit-frame-pointer
# A name that is a file name pattern is not a variant name, whatever files
# it matches: this run is in a directory that the pattern matches.
mkdir -p "$work/pattern/poll"
refuses pattern here "unknown codegen variant name 'p\[oa\]ll'" \
  '--with-codegen-variants=p[oa]ll'
# --enable-<axis>: the variant with exactly the enabled axes is built. It is
# in the automatic list already (AddressSanitizer brings frame pointers), or
# is added to it.
builds enable-asan here "$all" --enable-address-sanitizer
builds enable-asan-poll here 'asan-fp asan-fp-poll fp fp-sc poll sc' \
  --enable-address-sanitizer --enable-poll-insertion
builds enable-fp-poll-sc here 'asan-fp fp fp-poll-sc fp-sc poll sc' \
  --enable-frame-pointers --enable-poll-insertion --enable-stack-checks
# --disable-<axis>: no variant with the axis is built.
builds disable-fp-poll here 'sc' \
  --disable-frame-pointers --disable-poll-insertion
builds disable-asan-sc here 'fp poll' --enable-frame-pointers \
  --disable-address-sanitizer --disable-stack-checks
# The same two rules with a list. The required variant has to be in it,
# which its axes in two other variants are not, and an empty list is a
# list; a variant with a disabled axis must not be in it. Building no
# variant conflicts with requiring one.
builds list-with-required here 'fp sc' \
  --enable-frame-pointers --with-codegen-variants=fp,sc
refuses list-with-axes-apart here "'poll-sc' has to be built" \
  --enable-poll-insertion --enable-stack-checks --with-codegen-variants=poll,sc
refuses list-empty here "'sc' has to be built" \
  --enable-stack-checks --with-codegen-variants=
refuses list-with-disabled here \
  "'fp-sc' conflicts with --disable-frame-pointers" \
  --disable-frame-pointers --with-codegen-variants=poll,fp-sc
refuses none-required here "conflicts with --disable-codegen-variants" \
  --enable-frame-pointers --disable-codegen-variants
# AddressSanitizer goes neither with stack checks nor without frame pointers.
refuses asan-sc here "stack checks together with Address Sanitizer" \
  --enable-address-sanitizer --enable-stack-checks
refuses asan-no-fp here "conflicts with --disable-frame-pointers" \
  --enable-address-sanitizer --disable-frame-pointers
# arm64: poll and sc, and no variant with frame pointers or AddressSanitizer.
builds arm64 "$arm64" 'poll sc'
builds arm64-macos aarch64-apple-darwin 'poll sc'
refuses arm64-fp "$arm64" "$no_fp" --enable-frame-pointers
refuses arm64-asan "$arm64" "Address Sanitizer requires Clang on x86_64 Linux" \
  --enable-address-sanitizer
refuses arm64-list-fp "$arm64" "'fp-sc' cannot be built: $no_fp" \
  --with-codegen-variants=fp-sc
# Another backend: no variants. Its stack checks are mandatory, and the
# option about them changes nothing.
builds riscv-sc "$riscv" '' --enable-stack-checks
refuses riscv-poll "$riscv" "--enable-poll-insertion: $unbuildable" \
  --enable-poll-insertion
# No native compiler: no variants either, whatever the triplet.
refuses bytecode-sc here "--enable-stack-checks: $unbuildable" \
  --disable-native-compiler --enable-stack-checks
refuses bytecode-list here \
  "--with-codegen-variants: codegen variants are not supported" \
  --disable-native-compiler --with-codegen-variants=sc
wait

failed=false
# fail NAME MESSAGE
fail() {
  echo "error: $2" >&2
  echo "The end of the output of that configure:" >&2
  tail -n 15 "$work/$1/log" | sed 's/^/  /' >&2
  failed=true
}
# setting NAME VARIABLE: its value in the Makefile.config of the run
setting() { sed -n "s/^$2=//p" "$work/$1/Makefile.config"; }
variants() { setting "$1" CODEGEN_VARIANTS; }

for name in "${names[@]}"; do
  status=$(cat "$work/$name/status")
  case ${outcome[$name]}/$status in
    builds/0)
      if [ "$(variants "$name")" = "${expected[$name]}" ]; then
        echo "${run[$name]}: builds" \
          "${expected[$name]:-no variant besides base}"
      else
        fail "$name" "${run[$name]} selected the variants \
[$(variants "$name")], not [${expected[$name]}]"
      fi ;;
    builds/*) fail "$name" "${run[$name]} failed" ;;
    refuses/0) fail "$name" "${run[$name]} succeeded" ;;
    refuses/*)
      if grep -q "error: .*${expected[$name]}" "$work/$name/log"; then
        echo "${run[$name]}: an error"
      else
        fail "$name" "${run[$name]} failed, but not with an error that \
matches '${expected[$name]}'"
      fi ;;
  esac
done
# The checks below read what the runs wrote: they mean nothing unless every
# run did what the table says.
if $failed; then exit 1; fi

grep -q "not building an Address Sanitizer codegen variant: .*$cannot_link" \
  "$work/plain/log" ||
  fail plain "${run[plain]} does not say why it builds no AddressSanitizer \
variant"

# frame_pointer NAME VARIABLE...: whether a function that calls another,
# compiled with the C flags that the VARIABLEs hold in the run, in that
# order, sets up a frame: prints kept or dropped, or failed if the flags do
# not compile it. The assembly goes to a file and is read once the compiler
# is done, in AT&T syntax whatever the flags ask for.
printf 'void callee(void);\nvoid caller(void) { callee(); callee(); }\n' \
  > "$work/caller.c"
frame_pointer() {
  local name=$1 flags='' variable assembly
  shift
  for variable; do flags="$flags $(setting "$name" "$variable")"; done
  assembly=$work/$name/$(IFS=+; echo "$*").s
  # shellcheck disable=SC2086
  if ! "$cc" $flags -masm=att -S -o "$assembly" "$work/caller.c" \
    > "$assembly.log" 2>&1; then
    echo failed
  elif grep -q 'movq[[:space:]]*%rsp, *%rbp' "$assembly"; then
    echo kept
  else
    echo dropped
  fi
}

# The C flags that ocamlopt gives to C files, and that build systems read
# from its configuration, are those of a build without variants unless a
# variant with frame pointers is built. There they keep the frame pointer.
flags=$(setting none OCAMLOPT_CFLAGS)
if [ "$(setting nofp OCAMLOPT_CFLAGS)" != "$flags" ]; then
  fail nofp "the variants poll and sc change the configured C flags from \
[$flags] to [$(setting nofp OCAMLOPT_CFLAGS)]"
else
  echo "Variants without frame pointers: C flags as with no variant"
fi
case " $flags " in
  *" -fno-omit-frame-pointer "*)
    fail none "the C flags keep the frame pointer with no variant: [$flags]" ;;
esac
# They keep it whatever flags the user adds, to the C flags or to the
# preprocessor flags that follow them on the command line of a C
# compilation by ocamlopt or ocamlc.
for check in "control OCAMLOPT_CFLAGS OCAMLOPT_CPPFLAGS" \
  "omit OCAMLOPT_CFLAGS" "omit OCAMLC_CFLAGS" \
  "omit OCAMLOPT_CFLAGS OCAMLOPT_CPPFLAGS" \
  "omit OCAMLC_CFLAGS OCAMLC_CPPFLAGS"; do
  name=${check%% *}
  # shellcheck disable=SC2086
  case $(frame_pointer $check) in
    kept)
      echo "${run[$name]}: C code compiled with ${check#* } keeps the" \
        "frame pointer" ;;
    dropped) fail "$name" "${run[$name]} builds a variant with frame \
pointers, and C code compiled with ${check#* } has no frame pointer" ;;
    *) fail "$name" "${run[$name]}: the flags of ${check#* } do not compile \
a C file" ;;
  esac
done

# The runtime and the stubs of the library root are compiled for base: their
# C flags are those of a build without variants, whatever variants are
# built. A variant with frame pointers gets its own flags.
runtime_flags() {
  grep '^OC_[A-Z_]*CFLAGS = ' "$work/$1/Makefile.build_config"
}
if [ -n "$(runtime_flags none)" ] &&
   [ "$(runtime_flags control)" = "$(runtime_flags none)" ]; then
  echo "${run[control]}: C flags of the runtime as with no variant"
else
  fail control "${run[control]} changes the C flags of the runtime:
$(diff <(runtime_flags none) <(runtime_flags control) | head -n 6)"
fi

# No option sets a default. What configure writes for the build is what the
# control run wrote, the list of variants and the record of the options
# aside: the C and linker flags, the settings of the compiler, the macros
# of the runtime's headers. No header defines the macro of an axis.
# configuration NAME: what the run wrote, to compare
configuration() {
  (cd "$work/$1" &&
    grep -v -e '^CODEGEN_VARIANTS=' -e '^CONFIGURE_ARGS=' \
      Makefile.config Makefile.build_config &&
    cat runtime/caml/m.h runtime/caml/s.h utils/config.generated.ml)
}
configuration control > "$work/control.configuration"
for name in enable-asan enable-fp-poll-sc multidomain no-multidomain; do
  configuration "$name" > "$work/$name.configuration"
  if cmp -s "$work/control.configuration" "$work/$name.configuration"; then
    echo "${run[$name]}: sets no default"
  else
    fail "$name" "${run[$name]} changes more of the configuration than the \
list of variants:
$(diff "$work/control.configuration" "$work/$name.configuration" | head -n 20)"
  fi
done
axis_macros='WITH_FRAME_POINTERS|STACK_CHECKS_ENABLED|WITH_ADDRESS_SANITIZER'
if grep -Eq "^#define ($axis_macros)" "$work/control/runtime/caml/m.h"; then
  fail control "m.h defines the macro of an axis"
fi
# Where stack checks are mandatory, the C runtime has them.
grep -q '^#define STACK_CHECKS_ENABLED' "$work/riscv-sc/runtime/caml/m.h" ||
  fail riscv-sc "${run[riscv-sc]} leaves the stack checks out of the C runtime"

# configure ends with a notice that says so: with an option of an axis, and
# only then.
notice='these options decide which codegen variants are built'
# has_notice NAME: the output of the run has the notice, for its options
has_notice() { grep -q -- "${run[$1]#configure }: $notice" "$work/$1/log"; }
name=enable-fp-poll-sc
if has_notice "$name" &&
   grep -q "builds the variants: base ${expected[$name]}\$" \
     "$work/$name/log" &&
   grep -q "for 'fp-poll-sc', OCAMLPARAM=frame-pointers=1,poll-insertion=1,\
stack-checks=1,_" "$work/$name/log"; then
  echo "${run[$name]}: says that it sets no default, what it builds and" \
    "how to set one"
else
  fail "$name" "${run[$name]} does not end with the notice about defaults"
fi
has_notice disable-fp-poll ||
  fail disable-fp-poll "${run[disable-fp-poll]} does not end with the notice \
about defaults"
if grep -q "$notice" "$work/control/log"; then
  fail control "a configure without an option of an axis prints the \
notice about defaults"
fi

# With --enable-multidomain or --disable-multidomain, its last two lines
# say that the option has no effect and what a program needs to run several
# domains.
for name in multidomain no-multidomain; do
  if tail -n 2 "$work/$name/log" |
       grep -q -- "${run[$name]#configure }: this option has no effect" &&
     tail -n 1 "$work/$name/log" | grep -q 'compiled with poll insertion'; then
    echo "${run[$name]}: says that the option has no effect"
  else
    fail "$name" "${run[$name]} does not end with the notice that the \
option has no effect"
  fi
done

if $failed; then exit 1; fi
