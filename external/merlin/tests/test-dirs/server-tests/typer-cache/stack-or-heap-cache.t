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
TODO: Fix this

  $ query < test.ml
  stack
  $ query < test.ml
  could be stack or heap
  $ query < test.ml
  could be stack or heap

Change only the binding after f.

  $ sed 's/let n = 1/let n = 2/' test.ml | query
  could be stack or heap

  $ $MERLIN server stop-server
