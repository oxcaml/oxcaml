#!/bin/sh
set -eu
asm=low_bits_equal_shifts.${asmext}
if grep -q 'ubfm.*#0, #63' "$asm"; then
    echo "found a shift by zero in $asm" > ${ocamltest_response}
    exit ${TEST_FAIL}
fi
exit ${TEST_PASS}
