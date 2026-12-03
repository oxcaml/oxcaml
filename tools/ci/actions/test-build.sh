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

# Ship a build to the build.yml jobs that test it on other machines.
#
#   test-build.sh pack ARCHIVE
#     Pack the whole build as one file: what configure and make generated
#     in the source tree, the install tree, the test tree and the build
#     tree. Run it where `make install_for_test` has succeeded.
#
#   test-build.sh unpack ARCHIVE [SHA256] [VARIANT | --all]
#     Unpack in a fresh checkout of the same commit, after checking that
#     ARCHIVE has the digest SHA256, if given. ARCHIVE may also be a
#     directory that holds the archive and nothing else.
#     The exit status is 3, and only then, when ARCHIVE is that file, of
#     this commit and for this kind of machine, and this machine cannot
#     use it (see below): nothing was unpacked, and a caller that can
#     build what it needs may do that instead.
#     Without VARIANT, unpack what `make test-no-rebuild` reads: the
#     install tree, the test tree, and the two configure outputs that the
#     top-level Makefile includes.
#     With a codegen variant (`base`, `sc`, ...), also unpack the generated
#     files and the part of the build tree that the dune tests and the
#     minimizer of that variant need: what the boot compiler is made of,
#     and the build context of the variant. `make runtest-no-rebuild` and
#     `make minimizer-no-rebuild` then run for that variant without
#     building the compiler again; the other contexts are not there.
#     With --all, unpack everything: the targets that need a build tree
#     (`make install`, say) run as where the build was made.
#
#   test-build.sh rebuilt
#     After tests ran in a tree that `unpack` made for a variant or with
#     --all: fail if a file of the build tree has been written again since.
#     Dune then executed rules of the build instead of using what was
#     shipped, as it does when something that a rule depends on differs
#     from the builder's: the tests ran, but not on the build that the
#     other jobs test. The failure says where to look.
#
# The trees contain absolute paths (shebangs, ld.conf, the compiler's
# default library directory, the dune workspace files) and code compiled
# against the builder's C library. They only work on a machine like the
# builder, in a checkout at the same path. `pack` describes the builder in
# _runtest/BUILD_INFO, and `unpack` reads that first: when this machine
# differs it unpacks nothing, and exits with status 3; a build of another
# commit, or for another kind of machine, is a failure. An `unpack` that
# fails later leaves nothing either. The build tree also needs what dune
# runs from outside the tree to be what the builder had: dune itself and
# the tools of the opam switch. The description has them too, and an
# `unpack` that takes a part of the build tree compares them as well, with
# status 3 when they differ.
#
# tar, find and grep are GNU's.

set -euo pipefail
usage() {
  echo "Usage: $0 pack ARCHIVE" >&2
  echo "       $0 unpack ARCHIVE [SHA256] [VARIANT | --all]" >&2
  echo "       $0 rebuilt" >&2
  exit 2
}
case ${1:-}/$# in
  pack/2 | unpack/2 | unpack/3 | unpack/4 | rebuilt/1) ;;
  *) usage ;;
esac
action=$1
archive=${2:-}

# What `make test-no-rebuild` reads.
packed=(Makefile.config Makefile.build_config _install _runtest)
info=_runtest/BUILD_INFO
# The build tree without what dune makes again by itself (its log and
# traces, its lock, the sandboxes): its record of the rules that it ran,
# what the boot compiler is made of, the links of dune's installations;
# and the build contexts, _build/main and _build/main-<variant>.
build_members=(_build/.db _build/.digest-db _build/_bootinstall
  _build/default _build/install)
# The files of the build tree as `unpack` left them, each with the time of
# its last change, for `rebuilt`.
record=_runtest/BUILD_FILES
# What an `unpack` that does not finish leaves nothing of: the directory in
# which it reads the description of the build, and what it has unpacked.
staged=''
unpacking=false
unpacking_build=false
refused=false
cleanup() {
  local path
  local trees=("${packed[@]}")
  if $unpacking; then
    ! $unpacking_build || trees+=(_build)
    # The entries of a directory that the archive made without a
    # permission of its owner would stay: each directory gets them before
    # find looks inside it. find does not follow links.
    find "${trees[@]}" -type d ! -perm -700 -exec chmod u+rwx {} \; \
      2>/dev/null || :
    rm -rf -- "${trees[@]}"
    # The generated files, from the list that tar wrote of what it
    # unpacked.
    if [ -f "$staged/unpacked" ]; then
      grep -v -e '^_build/' -e '^_install/' -e '^_runtest/' \
        "$staged/unpacked" |
        while IFS= read -r path; do
          [ -d "$path" ] || rm -f -- "$path"
        done
    fi
  fi
  [ -z "$staged" ] || rm -rf -- "$staged"
}
# Status 3 is that of `refuse` alone: a command that fails with it is a
# failure like another.
at_exit() {
  local status=$?
  cleanup
  [ "$status" -ne 3 ] || $refused || exit 1
}
trap at_exit EXIT
# The trees repeat a lot of code far apart: each codegen variant's native
# libraries and test programs are near copies of those of base, and many
# executables link the same libraries. Only a window this long lets zstd
# find the repeats: without it the archive is nearly twice the size.
# Decompression must allow the same window.
zstd_window=--long=30

# On standard error: some callers have their output in a file.
die() {
  if [ "${GITHUB_ACTIONS:-}" = true ]; then
    echo "::error::$*" >&2
  else
    echo "$0: error: $*" >&2
  fi
  exit 1
}

# For an archive that this machine cannot use, before anything of it is
# unpacked: status 3, by which a caller tells this from a failure. In a
# workflow it is a warning: the caller says whether its job fails.
refuse() {
  if [ "${GITHUB_ACTIONS:-}" = true ]; then
    echo "::warning::$*" >&2
  else
    echo "$0: error: $*" >&2
  fi
  refused=true
  exit 3
}

# What must agree between the builder and a machine that runs its tests,
# as FIELD=VALUE lines. The C compiler and the C library are described by
# their own versions, not by the revisions of the distribution's packages:
# the jobs of a run install and upgrade packages at different times, and a
# package revision that changes in between does not stop the tests from
# running.
# $1 is the Makefile.config of the build.
describe_machine() {
  local commit machine cc command version
  # Each on a line of its own: a command that fails inside the argument of
  # another one would leave its field empty, here as on the other machine.
  commit=$(git rev-parse --verify 'HEAD^{commit}') ||
    die "cannot tell which commit this checkout is at"
  machine=$(uname -m)
  echo "commit=$commit"
  echo "workspace=$PWD"
  echo "machine=$machine"
  # The whole command, as the build runs it: its first word can be a
  # launcher, which says nothing of the compiler behind it.
  cc=$(sed -n 's/^CC=//p' "$1")
  read -ra command <<< "$cc"
  [ ${#command[@]} -gt 0 ] ||
    die "Makefile.config does not name the C compiler"
  # gcc prints its full version for the first option and clang for the
  # second; each ignores the other.
  version=$("${command[@]}" -dumpfullversion -dumpversion) &&
    [ -n "$version" ] ||
    die "cannot tell the version of the C compiler, $cc"
  echo "cc=$cc $version"
  version=$(getconf GNU_LIBC_VERSION 2>/dev/null) || version=unknown
  echo "libc=$version"
}

# The programs from outside the tree that dune is, runs or asks about the
# compiler in the boot context: those of the opam switch. Dune finds a rule
# of the shipped build up to date only if the programs that the rule runs
# are the builder's, at the same place and byte for byte. As FIELD=VALUE
# lines: where the program is, its SHA-256 and its version, or `missing`.
# The last line has dune's own settings in the environment (DUNE_CACHE and
# the like), which decide too: their names and values, nothing else of the
# environment.
tools=(dune menhir ocamllex ocaml ocamlc ocamlopt ocamldep)
describe_tools() {
  local tool path digest option version settings
  for tool in "${tools[@]}"; do
    if ! path=$(command -v "$tool"); then
      echo "$tool=missing"
      continue
    fi
    digest=$(sha256sum < "$path") || die "cannot read $path"
    case $tool in
      dune | menhir) option=--version ;;
      *) option=-version ;;
    esac
    version=$("$path" "$option" 2>/dev/null) || version=''
    version=${version%%$'\n'*}
    echo "$tool=$path ${digest%% *} ${version:-unknown version}"
  done
  settings=$(env | grep '^DUNE_' | LC_ALL=C sort | tr '\n' ' ') || settings=''
  echo "dune_settings=${settings:-none}"
}

# Succeeds if every symbolic link of the install and test trees resolves to
# a file inside them. The trees hold tens of thousands of links, so this
# resolves them all with a few processes.
links_stay_inside() {
  local root=$1
  find _install _runtest -type l -print0 |
    xargs -0 -r realpath -e -- 2>&1 |
    awk -v install="$root/_install" -v runtest="$root/_runtest" '
      $0 != install && index($0, install "/") != 1 &&
      $0 != runtest && index($0, runtest "/") != 1 { outside = 1; exit }
      END { exit outside }'
}

# `unpack` stops reading the archive after its first members, with an
# option that only GNU tar has: `pack` asks for the same tar, so that what
# it packs can be unpacked where it was packed.
need_gnu_tar() {
  case $(tar --version 2>/dev/null) in
    *'GNU tar'*) ;;
    *) die "tar is not GNU tar, which \`unpack\` needs" ;;
  esac
}

# Print the build contexts that are here, one per line.
build_contexts() {
  local context
  for context in _build/main _build/main-*; do
    [ ! -d "$context" ] || echo "$context"
  done
}

# Print the members of the archive that are in the three trees, each
# terminated by a NUL, in the order that makes the archive small.
#
# The build contexts of the codegen variants hold the same files, compiled
# for another variant: bytecode and interfaces that are equal, native code
# that is close. A context is gigabytes, so zstd finds none of that when
# the contexts are packed one after the other. Here the same file of every
# context is next to its copies, and so are the library trees that the
# boot compiler builds for each variant.
#
# The install tree is made of hard links to files of the build tree, and
# the test tree has hard links to both. tar packs every name as a file of
# its own (--hard-dereference), so that any part of the archive can be
# unpacked without the rest; such a file goes next to the file of the
# build tree that it is a link to, where zstd finds all of it again.
tree_members() {
  local contexts
  mapfile -t contexts < <(build_contexts)
  [ ${#contexts[@]} -gt 0 ] ||
    die "_build has no build context: run \`make install_for_test\` first"
  find "${build_members[@]}" "${contexts[@]}" _install _runtest \
    -printf '%y\t%i\t%n\t%p\n' |
    awk -F '\t' '
      # Where a file goes: with the files of the same path in the other
      # contexts, for the files that every context has.
      function place(path) {
        if (match(path, "^_build/main(-[^/]+)?/"))
          return "2/" substr(path, RLENGTH + 1)
        if (match(path, "^_build/default/stdlib/build(_[^/]+)?/"))
          return "1/stdlib/" substr(path, RLENGTH + 1)
        if (index(path, "_build/") == 1) return "1/" path
        return "3/" path
      }
      {
        count++
        path[count] = $4
        own[count] = place($4)
        if ($1 == "f" && $3 > 1) {
          # A file with several names goes where its name in the build
          # tree goes: the first one in this order, if it has several.
          inode[count] = $2
          rank = (index($4, "_build/") == 1) ? 0 : 1
          if (!($2 in best) || rank < best_rank[$2] ||
              (rank == best_rank[$2] && own[count] < best[$2])) {
            best[$2] = own[count]
            best_rank[$2] = rank
          }
        }
      }
      END {
        for (i = 1; i <= count; i++)
          print ((i in inode) ? best[inode[i]] : own[i]) "\t" path[i]
      }' |
    LC_ALL=C sort -t "$(printf '\t')" -k 1,1 -k 2,2 |
    cut -f 2- |
    tr '\n' '\0'
}

pack() {
  local path prefix link target root name
  need_gnu_tar
  root=$(pwd -P)
  for path in "${packed[@]}" "${build_members[@]}"; do
    [ -e "$path" ] ||
      die "$path is missing: run \`make install_for_test\` first"
  done
  # `unpack` reads Makefile.config before the trees: as a link to a file
  # of theirs it would point nowhere then. configure writes a file.
  [ ! -L Makefile.config ] ||
    die "Makefile.config is a symbolic link, which \`unpack\` cannot read"
  prefix=$(sed -n 's/^prefix=//p' Makefile.config)
  [ "$prefix" = "$PWD/_install" ] ||
    die "the configured prefix is $prefix, not $PWD/_install"
  # A link that leaves the two trees would dangle on the other machine.
  if ! links_stay_inside "$root"; then
    # Name the first such link, one link at a time.
    while IFS= read -r -d '' link; do
      target=$(realpath -e -- "$link" 2>/dev/null) ||
        die "$link is a dangling link"
      case $target in
        "$root"/_install | "$root"/_install/* | \
        "$root"/_runtest | "$root"/_runtest/*) ;;
        *) die "$link points outside the packed trees, to $target" ;;
      esac
    done < <(find _install _runtest -type l -print0)
    die "a link of the packed trees could not be resolved"
  fi
  # The list of the members is sorted by lines of two fields.
  name=$(find _build _install _runtest -name $'*[\t\n]*' -print -quit)
  [ -z "$name" ] ||
    die "the name of '$name' has a tab or a newline, which this script" \
      "does not pack"
  # A tree that `unpack` made has the record of that.
  rm -f -- "$record"
  describe_machine Makefile.config > "$info"
  describe_tools >> "$info"
  # The description comes first, with the makefile that `unpack` describes
  # the other machine with, so that it reads both without the rest; they
  # are then packed again where they are. After them, what configure and
  # make generated in the source tree, the dune workspace files and the
  # files that dune rules read among it: the files that git ignores. A
  # directory that git ignores as a whole is one of the three trees, or
  # none of the build's.
  {
    printf '%s\0' "$info" Makefile.config
    git ls-files -z --others --ignored --exclude-standard --directory |
      grep -z -v -e '/$'
    tree_members
  } |
    tar --null --no-recursion --hard-dereference -T - -cf - |
    zstd -q -T0 -3 "$zstd_window" -f -o "$archive"
  cat "$info"
  echo "Packed the build into $archive:" \
    "$(du -h "$archive" | cut -f1) in $SECONDS s"
}

# Print the files of the build tree that are here, apart from dune's own
# records, each after the time of its last change, sorted.
build_files() {
  local roots
  mapfile -t roots < <(build_contexts)
  [ ! -d _build/default ] || roots+=(_build/default)
  [ ${#roots[@]} -gt 0 ] || die "there is no build tree here"
  find "${roots[@]}" -type f -printf '%T@\t%p\n' | LC_ALL=C sort
}

# $1 is the digest of the archive or empty, $2 what to unpack of the build
# tree: nothing if empty, the part of a codegen variant, or --all.
unpack() {
  local digest=$1 what=$2
  local files path field actual expected differing='' variants variant
  local context
  local absent=("${packed[@]}")
  local selection=()
  need_gnu_tar
  if [ -d "$archive" ]; then
    # Whatever the file is called: it is the only one there.
    files=("$archive"/*)
    [ -e "${files[0]}" ] || die "$archive is empty"
    [ ${#files[@]} -eq 1 ] ||
      die "expected exactly one file in $archive, found ${#files[@]}"
    archive=${files[0]}
  fi
  [ -f "$archive" ] || die "$archive does not exist"
  if [ -n "$digest" ]; then
    actual=$(sha256sum < "$archive")
    actual=${actual%% *}
    [ "$actual" = "$digest" ] ||
      die "the SHA-256 of $archive is $actual, not $digest: it is not the" \
        "build to use"
  fi
  [ -z "$what" ] || absent+=(_build)
  for path in "${absent[@]}"; do
    # -e is false for a link that points nowhere.
    [ ! -e "$path" ] && [ ! -L "$path" ] ||
      die "$path already exists: unpack in a fresh checkout"
  done
  # The description first, with the makefile that this machine describes
  # itself with, into a directory of its own: nothing is unpacked here for
  # a machine that differs. tar stops reading once it has the two files,
  # which closes the pipe on zstd: zstd is not in a pipeline with it, whose
  # status that would make a failure.
  staged=$(mktemp -d)
  tar -xf - -C "$staged" --occurrence=1 "$info" Makefile.config \
    < <(zstd -q -d "$zstd_window" -c "$archive" 2>/dev/null) ||
    die "cannot read $info and Makefile.config from $archive"
  echo "$archive was built on:"
  cat "$staged/$info"
  # Written to a file by a command of its own, so that a failure to
  # describe this machine stops the script.
  describe_machine "$staged/Makefile.config" > "$staged/here"
  while IFS='=' read -r field actual; do
    expected=$(sed -n "s/^$field=//p" "$staged/$info")
    if [ -z "$expected" ]; then
      die "$archive does not say which $field built it"
    elif [ "$expected" != "$actual" ]; then
      echo "$field differs: this machine has $actual" >&2
      differing+=" $field"
    fi
  done < "$staged/here"
  # Not a build for this checkout, or not for this kind of machine: the
  # caller asked for the wrong one, and must not go on without it.
  case " $differing " in
    *" commit "* | *" machine "*)
      die "the build is of another commit or for another kind of machine" \
        "than this one (${differing# }: see the log of this step):" \
        "nothing was unpacked" ;;
  esac
  [ -z "$differing" ] ||
    refuse "this machine differs from the one that built the tests" \
      "(${differing# }: see the log of this step), so they cannot run" \
      "here and nothing was unpacked. To use that build, re-run all the" \
      "jobs of the run, not only the failed ones, so that it is made again."
  if [ -n "$what" ]; then
    # With a part of the build tree, the tools that dune runs as well.
    describe_tools > "$staged/tools"
    while IFS='=' read -r field actual; do
      expected=$(sed -n "s/^$field=//p" "$staged/$info")
      if [ -z "$expected" ]; then
        die "$archive does not say which $field built it: it was packed" \
          "by a version of this script that did not record the tools of" \
          "the builder. Pack the build again."
      elif [ "$expected" != "$actual" ]; then
        echo "$field differs: this machine has $actual" >&2
        differing+=" $field"
      fi
    done < "$staged/tools"
    [ -z "$differing" ] ||
      refuse "the tools or the settings of dune on this machine are not" \
        "those that built the compiler (different or missing here:" \
        "${differing# }; see the log of this step), so dune would build" \
        "the compiler again here, and nothing was unpacked. To use that" \
        "build when a tool of the opam switch differs, re-run all the jobs" \
        "of the run, not only the failed ones, so that every job restores" \
        "the same switch."
  fi
  # What tar takes from the archive: the members named or, of the build
  # tree, every member but those excluded.
  read -ra variants <<< "$(sed -n 's/^CODEGEN_VARIANTS=//p' \
    "$staged/Makefile.config")"
  case $what in
    '') selection=("${packed[@]}") ;;
    --all) context=_build/main ;;
    *)
      case " base ${variants[*]} " in
        *" $what "*) ;;
        *) die "$archive has no build for the codegen variant '$what':" \
             "it has base ${variants[*]}" ;;
      esac
      # Without the contexts of the other variants, nor the library trees
      # that the boot compiler built for them.
      selection=(--anchored)
      for variant in base ${variants[@]+"${variants[@]}"}; do
        if [ "$variant" = "$what" ]; then
          continue
        elif [ "$variant" = base ]; then
          selection+=(--exclude=_build/main
            --exclude=_build/default/stdlib/build)
        else
          selection+=("--exclude=_build/main-$variant"
            "--exclude=_build/default/stdlib/build_$variant")
        fi
      done
      if [ "$what" = base ]; then
        context=_build/main
      else
        context=_build/main-$what
      fi ;;
  esac
  unpacking=true
  [ -z "$what" ] || unpacking_build=true
  zstd -q -d "$zstd_window" -c "$archive" |
    tar -xf - -v --quoting-style=literal --delay-directory-restore \
      ${selection[@]+"${selection[@]}"} > "$staged/unpacked"
  for path in "${packed[@]}" "$info"; do
    [ -e "$path" ] || die "$archive has no $path"
  done
  if [ -n "$what" ]; then
    for path in "${build_members[@]}" "$context"; do
      [ -e "$path" ] || die "$archive has no $path"
    done
    build_files > "$record"
  fi
  unpacking=false
  echo "Unpacked $archive in $SECONDS s:" \
    "$(wc -l < "$staged/unpacked") files and directories."
}

rebuilt() {
  local path count
  [ -f "$record" ] ||
    die "$record is missing: \`rebuilt\` is for a tree that \`unpack\`" \
      "made for a codegen variant or with --all"
  staged=$(mktemp -d)
  build_files > "$staged/now"
  # The files of the record that are still there, with another time.
  LC_ALL=C comm -23 "$record" "$staged/now" | cut -f 2- |
    while IFS= read -r path; do
      [ ! -e "$path" ] || printf '%s\n' "$path"
    done > "$staged/rewritten"
  count=$(wc -l < "$staged/rewritten")
  [ "$count" -gt 0 ] || return 0
  echo "Files of the build tree that were written again after \`unpack\`" \
    "($count, of which the first are):" >&2
  head -n 10 "$staged/rewritten" >&2
  die "dune executed rules of the build instead of using what was" \
    "shipped: $count files of the build tree were written again here (the" \
    "log of this step names the first). The tests ran, but not on the" \
    "build that the other jobs test. \`unpack\` compared the builder's" \
    "description with this machine (the C compiler by its command and" \
    "version; dune, menhir and the OCaml of the opam switch byte for" \
    "byte; dune's settings in the environment), so look at what the" \
    "steps that run dune set after that, and for a file that this" \
    "checkout has and the builder's had not, or the reverse. The files" \
    "above are the outputs of the first rules that dune ran again."
}

case $action in
  pack) pack ;;
  unpack)
    digest=''
    what=''
    case $# in
      3)
        # A digest, or what to unpack of the build tree. Only hexadecimal
        # digits are a digest that is not one.
        if [[ $3 =~ ^[0-9a-f]{64}$ ]]; then
          digest=$3
        elif [[ $3 =~ ^[0-9a-fA-F]*$ ]]; then
          die "'$3' is not a SHA-256"
        else
          what=$3
        fi ;;
      4)
        [[ $3 =~ ^[0-9a-f]{64}$ ]] || die "'$3' is not a SHA-256"
        [ -n "$4" ] || usage
        digest=$3
        what=$4 ;;
    esac
    unpack "$digest" "$what" ;;
  rebuilt) rebuilt ;;
esac
