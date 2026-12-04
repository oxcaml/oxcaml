#!/bin/sh

# usage: sh archive_member_path.sh <variant>
#
# Checks that archive.cmxa and archive.a hold the unit as it was compiled
# for <variant>. The unit info has the fingerprint of the variant. The
# object file in the native archive says the same in the symbols that it
# refers to: the link-time guards of the variant's runtime settings and of
# its poll-insertion setting.

variant=$1

# usage: has <token>
has () {
  case -$variant- in
    *-$1-*) echo true;;
    *) echo false;;
  esac
}

expected="Codegen fingerprint: frame_pointers=$(has fp),\
 stack_checks=$(has sc), address_sanitizer=$(has asan),\
 poll_insertion=$(has poll)"
actual=$($ocamlrun $ocamlsrcdir/tools/ocamlobjinfo archive.cmxa \
  | grep -e '^Codegen fingerprint: ' | sort -u)

# The guard of the runtime is named after the variant without its poll
# token.
guard=$(echo "$variant" | sed -e 's/^poll$/base/' -e 's/^poll-//' \
  -e 's/-poll$//' -e 's/-poll-/-/' -e 's/-/_/g')
if [ "$(has poll)" = true ]; then poll=enabled; else poll=disabled; fi
expected_symbols="caml_poll_insertion_is_$poll
caml_runtime_codegen_variant_is_$guard"
actual_symbols=$(nm -u archive.a 2>&1 | awk '{ print $NF }' | sed 's/^_//' \
  | grep -e '^caml_runtime_codegen_variant_is_' \
      -e '^caml_poll_insertion_is_' | sort -u)

if [ "$actual" = "$expected" ] && [ "$actual_symbols" = "$expected_symbols" ]
then
  echo "the unit of the variant's tree"
else
  echo "expected:"
  echo "$expected"
  echo "$expected_symbols"
  echo "in the archive:"
  echo "$actual"
  echo "$actual_symbols"
fi
