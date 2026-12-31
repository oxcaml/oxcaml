Modules can be compiled against a library concurrently, even when each
creates the same directory for its .olean file.

  $ mkdir -p libpar/src/Para libpar/out
  $ cd libpar
  $ for name in One Two Three; do
  >   printf 'prelude\nimport Init.Data.Repr\ndef name%s : String := "%s"\n' \
  >     "$name" "$name" > "src/Para/$name.lean"
  > done
  $ pids=
  > for name in One Two Three; do
  >   ocamlopt_lean -O3 -lean-library ../small_library -lean-root src \
  >     -o "out/Para__$name.cmx" -c "src/Para/$name.lean" \
  >     > "$name.log" 2>&1 &
  >   pids="$pids $!"
  > done
  > for pid in $pids; do
  >   wait "$pid" || echo "a compilation failed"
  > done
  $ LC_ALL=C ls out/Para
  One.olean
  Three.olean
  Two.olean
