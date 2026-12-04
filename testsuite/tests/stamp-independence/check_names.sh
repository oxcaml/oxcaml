#!/bin/sh
# The component of the mutable variable [n] is named after [n] ...
grep -q -a 'n_unboxed0' unbox.dump || exit 1
# ... and no such name embeds a stamp, in the dump or in the .cmx.
if grep -q -a -E '_[0-9]+_unboxed' unbox.dump unbox.cmx; then exit 1; fi
exit 0
