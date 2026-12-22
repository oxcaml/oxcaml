This file is a regression test for a bug that caused stack-or-heap results to be incorrect
upon repeated queries.

  $ $MERLIN server stop-server
  $ cat > test.ml <<'EOF'
  > let f g x y =
  >   let z = Some (g x) in
  >   y
  > let n = 1
  > EOF
  $ query() {
  >   $MERLIN server stack-or-heap-enclosing -filename test.ml -position 2:16 |
  >     jq -r '.value[0].stack_or_heap'
  > }

Repeat the query without editing the buffer.

  $ query < test.ml
  stack
  $ query < test.ml
  stack
  $ query < test.ml
  stack

Change only the binding after f.

  $ sed 's/let n = 1/let n = 2/' test.ml | query
  stack

  $ $MERLIN server stop-server
