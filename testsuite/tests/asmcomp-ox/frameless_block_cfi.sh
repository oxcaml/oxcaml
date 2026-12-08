#!/bin/sh

set -eu

asm="frameless_block_cfi.${asmext}"

# The response file is not read, so the message goes to the log too.
fail () {
    echo "$1" >&2
    echo "$1" > "${ocamltest_response}"
    exit "${TEST_FAIL}"
}

[ -e "$asm" ] || fail "not found $asm"

# A compiler configured without CFI gives nothing to check. Exiting with
# TEST_SKIP would be reported as a failure: only a config_script can skip a
# test, and it runs before the compiler.
if ! grep -q '^[[:space:]]*\.cfi_startproc' "$asm"; then
    echo "no CFI directives in $asm" >&2
    exit "${TEST_PASS}"
fi

# The CFA is an offset from sp, which is 0 at the start of a function, and
# register 30 holds the return address. The epilogue keeps the rule for
# register 30 at its own return, which is the return that follows a negative
# adjustment of the CFA in the same block; no other return has the rule.
wrong=$("${AWK:-awk}" '
  /^[ \t]*\.cfi_startproc/ {
    cfa = 0; saved = 0; depth = 0; epilogue = 0; next
  }
  /^[._A-Za-z0-9$]+:/ { epilogue = 0; next }
  /^[ \t]*\.cfi_def_cfa_offset[ \t]/ { cfa = $2; next }
  /^[ \t]*\.cfi_adjust_cfa_offset[ \t]/ {
    cfa += $2; if ($2 < 0) epilogue = 1; next
  }
  /^[ \t]*\.cfi_offset[ \t]+30,/ { saved = 1; next }
  /^[ \t]*\.cfi_restore[ \t]+30[ \t]*$/ { saved = 0; next }
  /^[ \t]*\.cfi_remember_state/ {
    cfas[depth] = cfa; saveds[depth] = saved; depth++; next
  }
  /^[ \t]*\.cfi_restore_state/ {
    depth--; cfa = cfas[depth]; saved = saveds[depth]; next
  }
  /^[ \t]*ret[ \t]*$/ {
    if (cfa != 0) printf "line %d: return with the CFA at sp+%d; ", NR, cfa
    if (saved && !epilogue)
      printf "line %d: return without a frame and with a rule for x30; ", NR
  }
  /^[ \t]*blr?[ \t]/ {
    if (!saved) printf "line %d: call without a rule for x30; ", NR
  }' "$asm")

[ -z "$wrong" ] || fail "$wrong"

exit "${TEST_PASS}"
