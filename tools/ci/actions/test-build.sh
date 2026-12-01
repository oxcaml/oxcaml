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
#     Pack what `make test-no-rebuild` reads: the install tree, the test
#     tree, and the two configure outputs that the top-level Makefile
#     includes. Run it where `make install_for_test` has succeeded.
#
#   test-build.sh unpack ARCHIVE [SHA256]
#     Unpack in a fresh checkout of the same commit, after checking that
#     ARCHIVE has the digest SHA256, if given. ARCHIVE may also be a
#     directory that holds the archive and nothing else.
#
# The trees contain absolute paths (shebangs, ld.conf, the compiler's
# default library directory) and code compiled against the builder's C
# library. They only work on a machine like the builder, in a checkout at
# the same path. `pack` describes the builder in _runtest/BUILD_INFO, and
# `unpack` reads that first: when this machine differs it fails and unpacks
# nothing. An `unpack` that fails later leaves nothing either.

set -euo pipefail
usage() {
  echo "Usage: $0 pack ARCHIVE | unpack ARCHIVE [SHA256]" >&2
  exit 2
}
case ${1:-}/$# in
  pack/2 | unpack/2 | unpack/3) ;;
  *) usage ;;
esac
action=$1
archive=$2

# In the order of the archive: the makefiles before the trees, so that
# `unpack` reads Makefile.config without them.
packed=(Makefile.config Makefile.build_config _install _runtest)
info=_runtest/BUILD_INFO
# What an `unpack` that does not finish leaves nothing of: the directory in
# which it reads the description of the build, and what it has unpacked.
staged=''
unpacking=false
cleanup() {
  [ -z "$staged" ] || rm -rf -- "$staged"
  if $unpacking; then
    # The entries of a directory that the archive made without a
    # permission of its owner would stay: each directory gets them before
    # find looks inside it. find does not follow links.
    find "${packed[@]}" -type d ! -perm -700 -exec chmod u+rwx {} \; \
      2>/dev/null || :
    rm -rf -- "${packed[@]}"
  fi
}
trap cleanup EXIT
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

# Succeeds if every symbolic link of the packed trees resolves to a file
# inside them. The trees hold tens of thousands of links, so this resolves
# them all with a few processes.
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

pack() {
  local path prefix link target root
  need_gnu_tar
  root=$(pwd -P)
  for path in "${packed[@]}"; do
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
  describe_machine Makefile.config > "$info"
  # The description comes first, so that `unpack` reads it without the
  # trees; it is then packed again where it is, in _runtest.
  tar -cf - "$info" "${packed[@]}" |
    zstd -q -T0 -3 "$zstd_window" -f -o "$archive"
  cat "$info"
  echo "Packed ${packed[*]} into $archive:" \
    "$(du -h "$archive" | cut -f1) in $SECONDS s"
}

unpack() {
  local files path field actual expected differing=''
  need_gnu_tar
  if [ -d "$archive" ]; then
    # actions/download-artifact names the file after a header of the
    # server's response: take whatever single file it left.
    files=("$archive"/*)
    [ -e "${files[0]}" ] || die "$archive is empty"
    [ ${#files[@]} -eq 1 ] ||
      die "expected exactly one file in $archive, found ${#files[@]}"
    archive=${files[0]}
  fi
  [ -f "$archive" ] || die "$archive does not exist"
  if [ $# -eq 1 ]; then
    [[ $1 =~ ^[0-9a-f]{64}$ ]] || die "'$1' is not a SHA-256"
    actual=$(sha256sum < "$archive")
    actual=${actual%% *}
    [ "$actual" = "$1" ] ||
      die "the SHA-256 of $archive is $actual, not $1: it is not the build" \
        "to use"
  fi
  for path in "${packed[@]}"; do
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
    if [ "$expected" != "$actual" ]; then
      echo "$field differs: this machine has $actual" >&2
      differing+=" $field"
    fi
  done < "$staged/here"
  [ -z "$differing" ] ||
    die "this machine differs from the one that built the tests" \
      "(${differing# }: see the log of this step), so they cannot run" \
      "here and nothing was unpacked. Re-run all the jobs of the run, not" \
      "only the failed ones, so that the build is made again."
  unpacking=true
  zstd -q -d "$zstd_window" -c "$archive" | tar -xf -
  for path in "${packed[@]}" "$info"; do
    [ -e "$path" ] || die "$archive has no $path"
  done
  unpacking=false
  echo "Unpacked $archive in $SECONDS s."
}

case $action in
  pack) pack ;;
  unpack) unpack "${@:3}" ;;
esac
