  $ $MERLIN server stop-server

  $ ( cd hidden1 ; $OCAMLC -c *.mli )
  $ ( cd hidden2 ; $OCAMLC -c *.mli )
  $ ( cd lib1 ; $OCAMLC -c -I ../hidden1 -I ../hidden2 *.mli )
  $ ( cd lib2 ; $OCAMLC -c -I ../hidden1 -I ../hidden2 *.mli )
  $ ( cd lib3 ; $OCAMLC -c -I ../hidden1 -I ../hidden2 *.mli )

  $ query () {
  >   filename=$1
  >   contents=$2
  >   shift 2
  >   echo "$contents" | $MERLIN server errors -filename "$filename" "$@" \
  >     -log-section workspace -log-file log > result
  >   jq -es '.[0] | .class == "return" and .value == []' result >/dev/null ||
  >     { echo "Query failed for $filename"; cat result; return 1; }
  >   show_log
  > }
  $ query_a () {
  >   query a.ml "$1" -I lib1 -I lib2 -H hidden1 -H hidden2
  > }
  $ query_b () {
  >   query b.ml "$1" -I lib2 -I lib3 -H hidden1 -H hidden2
  > }

Merlin registers CMIs for all direct dependencies in one batch, regardless of
whether it uses them. It also registers listings of all files on its load path.

  $ query_a 'let _ = ()'
  # workspace - register
  batch size: 5
  Listing $STDLIB/<merlin-files>
  Listing $TESTCASE_ROOT/hidden1/<merlin-files>
  Listing $TESTCASE_ROOT/hidden2/<merlin-files>
  Listing $TESTCASE_ROOT/lib1/<merlin-files>
  Listing $TESTCASE_ROOT/lib2/<merlin-files>
  # workspace - register
  batch size: 4
  $STDLIB/*.cmi
  $TESTCASE_ROOT/*.cmi
  $TESTCASE_ROOT/lib1/*.cmi
  $TESTCASE_ROOT/lib2/*.cmi

  $ query_a 'type t = Lib1.t'

Merlin registers CMIs for indirect deps when necessary. When doing so, it
registers all CMIs in the same directory.

  $ query_a 'type t = Lib2.Hidden1_a.t'
  # workspace - register
  batch size: 1
  $TESTCASE_ROOT/hidden1/*.cmi
  $ query_a 'type t = Lib2.Hidden1_b.t'

Querying another file reuses the existing registrations.

  $ query_b 'type t = Lib2.t'
  # workspace - register
  batch size: 1
  Listing $TESTCASE_ROOT/lib3/<merlin-files>
  # workspace - register
  batch size: 1
  $TESTCASE_ROOT/lib3/*.cmi

  $ query_b 'type t = Lib3.t * Lib2.Hidden2_a.t'
  # workspace - register
  batch size: 1
  $TESTCASE_ROOT/hidden2/*.cmi

Returning to a.ml reuses its registrations.

  $ query_a 'type t = Lib2.t * Lib2.Hidden1_a.t'

The typer cache holds the typer state for the six most recently queried files.
When one is evicted from the cache, the relevant items are deregistered.

  $ for file in c d e f; do query "$file.ml" '' || break; done

This evicts b.ml from the cache.

  $ query g.ml ''
  # workspace - deregister
  batch size: 2
  $TESTCASE_ROOT/hidden2/*.cmi
  $TESTCASE_ROOT/lib3/*.cmi
  # workspace - deregister
  batch size: 1
  Listing $TESTCASE_ROOT/lib3/<merlin-files>

This evicts a.ml from the cache.

  $ query h.ml ''
  # workspace - deregister
  batch size: 3
  $TESTCASE_ROOT/hidden1/*.cmi
  $TESTCASE_ROOT/lib1/*.cmi
  $TESTCASE_ROOT/lib2/*.cmi
  # workspace - deregister
  batch size: 4
  Listing $TESTCASE_ROOT/hidden1/<merlin-files>
  Listing $TESTCASE_ROOT/hidden2/<merlin-files>
  Listing $TESTCASE_ROOT/lib1/<merlin-files>
  Listing $TESTCASE_ROOT/lib2/<merlin-files>

Now evict a.ml and b.ml in the opposite order.

  $ query a.ml 'type t = Lib2.t' -I lib1 -I lib2
  # workspace - register
  batch size: 2
  Listing $TESTCASE_ROOT/lib1/<merlin-files>
  Listing $TESTCASE_ROOT/lib2/<merlin-files>
  # workspace - register
  batch size: 2
  $TESTCASE_ROOT/lib1/*.cmi
  $TESTCASE_ROOT/lib2/*.cmi
  $ query b.ml 'type t = Lib2.t' -I lib2 -I lib3
  # workspace - register
  batch size: 1
  Listing $TESTCASE_ROOT/lib3/<merlin-files>
  # workspace - register
  batch size: 1
  $TESTCASE_ROOT/lib3/*.cmi
  $ for file in c d e f; do query "$file.ml" '' || break; done

This evicts a.ml from the cache.

  $ query g.ml ''
  # workspace - deregister
  batch size: 1
  $TESTCASE_ROOT/lib1/*.cmi
  # workspace - deregister
  batch size: 1
  Listing $TESTCASE_ROOT/lib1/<merlin-files>

This evicts b.ml from the cache.

  $ query h.ml ''
  # workspace - deregister
  batch size: 2
  $TESTCASE_ROOT/lib2/*.cmi
  $TESTCASE_ROOT/lib3/*.cmi
  # workspace - deregister
  batch size: 2
  Listing $TESTCASE_ROOT/lib2/<merlin-files>
  Listing $TESTCASE_ROOT/lib3/<merlin-files>

Adding new direct dependencies cause them to get registered. But removing them
doesn't deregister them.

  $ query change_deps.ml 'let () = ()' -I lib1
  # workspace - register
  batch size: 1
  Listing $TESTCASE_ROOT/lib1/<merlin-files>
  # workspace - register
  batch size: 1
  $TESTCASE_ROOT/lib1/*.cmi
  $ query change_deps.ml 'let () = ()' -I lib1 -I lib2 -I lib3
  # workspace - register
  batch size: 2
  Listing $TESTCASE_ROOT/lib2/<merlin-files>
  Listing $TESTCASE_ROOT/lib3/<merlin-files>
  # workspace - register
  batch size: 2
  $TESTCASE_ROOT/lib2/*.cmi
  $TESTCASE_ROOT/lib3/*.cmi
  $ query change_deps.ml 'let () = ()'

Adding new indirect dependencies cause their listings to get registered. But
removing them doesn't deregister them.

  $ query change_deps.ml 'let () = ()' -H hidden1
  # workspace - register
  batch size: 1
  Listing $TESTCASE_ROOT/hidden1/<merlin-files>
  $ query change_deps.ml 'let () = ()' -H hidden1 -H hidden2
  # workspace - register
  batch size: 1
  Listing $TESTCASE_ROOT/hidden2/<merlin-files>
  $ query change_deps.ml 'let () = ()'

  $ $MERLIN server stop-server
