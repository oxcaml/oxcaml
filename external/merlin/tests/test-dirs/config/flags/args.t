The flags -args and -args0 read further flags from a file, as they do for the
compiler.

  $ dump () {
  >   echo | $MERLIN single dump-configuration -filename main.ml "$@" |
  >   jq -c '.value.ocaml | {include_dirs, hidden_dirs, scope_args, principal}'
  > }

Arguments terminated by newlines:

  $ printf '%s\n' -I lib -open Foo > flags.txt
  $ dump -args flags.txt
  {"include_dirs":[{"path":"$TESTCASE_ROOT/lib","cmx_guaranteed":false}],"hidden_dirs":[],"scope_args":[{"open":"Foo"}],"principal":false}

Arguments terminated by null characters:

  $ printf '%s\0' -H lib -open Bar > flags0.txt
  $ dump -args0 flags0.txt
  {"include_dirs":[],"hidden_dirs":[{"path":"$TESTCASE_ROOT/lib","cmx_guaranteed":false}],"scope_args":[{"open":"Bar"}],"principal":false}

The flags after the file are still read, and a file can name another file:

  $ printf '%s\n' -args0 flags0.txt -principal > nested.txt
  $ dump -args nested.txt -I other
  {"include_dirs":[{"path":"$TESTCASE_ROOT/other","cmx_guaranteed":false}],"hidden_dirs":[{"path":"$TESTCASE_ROOT/lib","cmx_guaranteed":false}],"scope_args":[{"open":"Bar"}],"principal":true}

When the flag comes from a .merlin file, the file and the paths it contains
are relative to the directory of that .merlin file:

  $ mkdir sub
  $ printf '%s\n' -I lib > sub/subflags.txt
  $ echo "FLG -args subflags.txt" > sub/.merlin
  $ echo | $MERLIN single dump-configuration -filename sub/main.ml |
  > jq -c '.value.ocaml.include_dirs'
  [{"path":"$TESTCASE_ROOT/sub/lib","cmx_guaranteed":false}]

Flags that Merlin ignores are also ignored when read from a file:

  $ printf '%s\n' -g -o out.exe -I lib > ignored.txt
  $ echo | $MERLIN single check-configuration -filename main.ml \
  >   -args ignored.txt | jq '.value.failures'
  []

A file that cannot be read is reported:

  $ echo | $MERLIN single check-configuration -filename main.ml \
  >   -args missing.txt | jq '.value.failures'
  [
    "unknown flag missing.txt",
    "flag -args $TESTCASE_ROOT/missing.txt: No such file or directory"
  ]
