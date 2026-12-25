#!/bin/sh
# $1 and $2 are .cmx files that must differ (in their import tables) but
# have the same CRC (the last 16 bytes of the file).
if cmp -s "$1" "$2"; then echo "$1 and $2 are identical"; exit 1; fi
tail -c 16 "$1" > crc1
tail -c 16 "$2" > crc2
if cmp -s crc1 crc2; then exit 0; fi
echo "$1 and $2 have different CRCs"
exit 1
