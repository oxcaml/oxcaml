#!/bin/sh
# The component of the mutable variable [n] is named after [n] ...
grep -q -a 'n_unboxed0' unbox.cmx || exit 1
# ... and no such name embeds a stamp.
if grep -q -a -E '_[0-9]+_unboxed' unbox.cmx; then exit 1; fi
exit 0
