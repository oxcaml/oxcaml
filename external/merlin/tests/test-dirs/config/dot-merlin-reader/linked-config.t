Three libraries. In the first instance, c depends upon b, but not directly on a. b depends upon a.

  $ mkdir -p a b c
  $ cat > c/.merlin <<EOF
  > SELF_B ../_build/c
  > SELF_S .
  > DEP ../b/.merlin
  > EOF
  $ cat > b/.merlin <<EOF
  > SELF_B ../_build/b
  > SELF_S .
  > DEP ../a/.merlin
  > EOF
  $ cat > a/.merlin <<EOF
  > SELF_B ../_build/a
  > SELF_S .
  > EOF

We'll also make a little findlib install

  $ mkdir -p lib/foo && echo 'version = "1"' > lib/foo/META
  $ mkdir -p lib/bar && echo 'version = "2"' > lib/bar/META
  $ echo 'stdlib="/stdlib"' > findlib.conf

First let's check we can read the .merlin file at all:

  $ cd c
  $ FILE=$(pwd)/test.ml; dot-merlin-reader <<EOF | sed 's#[0-9]*:#?:#g'
  > (4:File${#FILE}:$FILE)
  > EOF
  ((?:B?:$TESTCASE_ROOT/_build/c)(?:S?:$TESTCASE_ROOT/c)(?:B?:$TESTCASE_ROOT/_build/b)(?:S?:$TESTCASE_ROOT/b)(?:BH?:$TESTCASE_ROOT/_build/a)(?:SH?:$TESTCASE_ROOT/a))

Now, c only references b directly, so both c and b should be in the source path but not a, which should be in the hidden paths.

  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin | {build_path, source_path, hidden_build_path, hidden_source_path}'
  {
    "build_path": [
      "$TESTCASE_ROOT/_build/c",
      "$TESTCASE_ROOT/_build/b"
    ],
    "source_path": [
      "$TESTCASE_ROOT/c",
      "$TESTCASE_ROOT/b"
    ],
    "hidden_build_path": [
      "$TESTCASE_ROOT/_build/a"
    ],
    "hidden_source_path": [
      "$TESTCASE_ROOT/a"
    ]
  }

Let's make c reference a directly now, which should promote a into the visible paths:

  $ cat >> .merlin <<EOF
  > DEP ../a/.merlin
  > EOF
  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin | {build_path, source_path, hidden_build_path, hidden_source_path}'
  {
    "build_path": [
      "$TESTCASE_ROOT/_build/c",
      "$TESTCASE_ROOT/_build/b",
      "$TESTCASE_ROOT/_build/a"
    ],
    "source_path": [
      "$TESTCASE_ROOT/c",
      "$TESTCASE_ROOT/b",
      "$TESTCASE_ROOT/a"
    ],
    "hidden_build_path": [],
    "hidden_source_path": []
  }

Let's add a direct dependency on +baz to a

  $ cat >> .merlin <<EOF
  > STDLIB /stdlib
  > FINDLIB ../findlib.conf
  > FINDLIB_PATH ../lib
  > EOF
  $ cat >> ../a/.merlin <<EOF
  > B +baz
  > EOF
  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin | {build_path, source_path, hidden_build_path, hidden_source_path}'
  {
    "build_path": [
      "$TESTCASE_ROOT/_build/c",
      "$TESTCASE_ROOT/_build/b",
      "$TESTCASE_ROOT/_build/a"
    ],
    "source_path": [
      "$TESTCASE_ROOT/c",
      "$TESTCASE_ROOT/b",
      "$TESTCASE_ROOT/a"
    ],
    "hidden_build_path": [
      "/stdlib/baz"
    ],
    "hidden_source_path": []
  }

Let's add it to b too to check for dedup, and to test the difference between SELF_B and B,
where SELF_B in b/.merlin ought to be visible to c, but B in b/.merlin should be hidden.

  $ cat >> ../b/.merlin <<EOF
  > B +baz
  > EOF
  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin | {build_path, source_path, hidden_build_path, hidden_source_path}'
  {
    "build_path": [
      "$TESTCASE_ROOT/_build/c",
      "$TESTCASE_ROOT/_build/b",
      "$TESTCASE_ROOT/_build/a"
    ],
    "source_path": [
      "$TESTCASE_ROOT/c",
      "$TESTCASE_ROOT/b",
      "$TESTCASE_ROOT/a"
    ],
    "hidden_build_path": [
      "/stdlib/baz"
    ],
    "hidden_source_path": []
  }

And adding it to c ought to make it non-hidden

  $ cat >> .merlin <<EOF
  > B +baz
  > EOF
  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin | {build_path, source_path, hidden_build_path, hidden_source_path}'
  {
    "build_path": [
      "$TESTCASE_ROOT/_build/c",
      "/stdlib/baz",
      "$TESTCASE_ROOT/_build/b",
      "$TESTCASE_ROOT/_build/a"
    ],
    "source_path": [
      "$TESTCASE_ROOT/c",
      "$TESTCASE_ROOT/b",
      "$TESTCASE_ROOT/a"
    ],
    "hidden_build_path": [],
    "hidden_source_path": []
  }

Check flag handling. Flags are ignored in DEP merlin files, so flags_applied ought to be only -principal here:

  $ cat >> ../b/.merlin <<EOF
  > FLG -rectypes
  > EOF
  $ cat >> .merlin << EOF
  > FLG -principal
  > EOF

  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin.flags_applied'
  [
    {
      "workdir": "$TESTCASE_ROOT/c",
      "workval": [
        "-principal"
      ]
    }
  ]

We also ignore other things like `PKG`, `CMI` and `CMT` from linked merlin files, which aren't used in JS.
Also check 'INDEX' which _is_ used in JS. We'll set up a couple of fake ocamlfind packages for this.

  $ cat >> .merlin <<EOF
  > PKG foo
  > CMI some/path
  > CMT some/other/path
  > INDEX this/index/file/should/be/used
  > EOF
  $ cat >> ../b/.merlin <<EOF
  > PKG bar
  > CMI some/unused/path
  > CMT some/other/unused/path
  > INDEX this/should/be/ignored
  > EOF

  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin | {build_path, source_path, hidden_build_path, hidden_source_path, cmi_path, cmt_path, index_files }'
  {
    "build_path": [
      "$TESTCASE_ROOT/_build/c",
      "/stdlib/baz",
      "$TESTCASE_ROOT/_build/b",
      "$TESTCASE_ROOT/_build/a",
      "$TESTCASE_ROOT/lib/foo"
    ],
    "source_path": [
      "$TESTCASE_ROOT/c",
      "$TESTCASE_ROOT/b",
      "$TESTCASE_ROOT/a",
      "$TESTCASE_ROOT/lib/foo"
    ],
    "hidden_build_path": [],
    "hidden_source_path": [],
    "cmi_path": [
      "$TESTCASE_ROOT/c/some/path"
    ],
    "cmt_path": [
      "$TESTCASE_ROOT/c/some/other/path"
    ],
    "index_files": [
      "$TESTCASE_ROOT/c/this/index/file/should/be/used"
    ]
  }

Missing files ought to be reported as an error, but everything else should continue to work.

  $ cat >> ../b/.merlin <<EOF
  > DEP ../does/not/exist/.merlin
  > EOF
  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin | {failures, build_path, cmi_path, cmt_path}'
  {
    "failures": [
      "Error while handling dependency $TESTCASE_ROOT/does/not/exist/.merlin from file $TESTCASE_ROOT/b/.merlin: $TESTCASE_ROOT/does/not/exist/.merlin: No such file or directory"
    ],
    "build_path": [
      "$TESTCASE_ROOT/_build/c",
      "/stdlib/baz",
      "$TESTCASE_ROOT/_build/b",
      "$TESTCASE_ROOT/_build/a",
      "$TESTCASE_ROOT/lib/foo"
    ],
    "cmi_path": [
      "$TESTCASE_ROOT/c/some/path"
    ],
    "cmt_path": [
      "$TESTCASE_ROOT/c/some/other/path"
    ]
  }

Cycles shouldn't cause problems - this would probably hang if we were failing to detect them.

  $ cat >> ../a/.merlin <<EOF
  > DEP ../c/.merlin
  > EOF
  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin | {failures, build_path, hidden_build_path, cmi_path, cmt_path}'
  {
    "failures": [
      "Error while handling dependency $TESTCASE_ROOT/does/not/exist/.merlin from file $TESTCASE_ROOT/b/.merlin: $TESTCASE_ROOT/does/not/exist/.merlin: No such file or directory"
    ],
    "build_path": [
      "$TESTCASE_ROOT/_build/c",
      "/stdlib/baz",
      "$TESTCASE_ROOT/_build/b",
      "$TESTCASE_ROOT/_build/a",
      "$TESTCASE_ROOT/lib/foo"
    ],
    "hidden_build_path": [],
    "cmi_path": [
      "$TESTCASE_ROOT/c/some/path"
    ],
    "cmt_path": [
      "$TESTCASE_ROOT/c/some/other/path"
    ]
  }

Let's check a diamond. This also resets the merlin files we've been building up.
d requires c and b. c and b each require only a. There should be no duplicates.

  $ mkdir -p ../d
  $ cd ..
  $ cat > a/.merlin <<EOF
  > SELF_S .
  > SELF_B ../_build/a
  > B +baz
  > EOF
  $ cat > b/.merlin <<EOF
  > SELF_S .
  > SELF_B ../_build/b
  > DEP ../a/.merlin
  > EOF
  $ cat > c/.merlin <<EOF
  > SELF_S .
  > SELF_B ../_build/c
  > DEP ../a/.merlin
  > EOF
  $ cat > d/.merlin <<EOF
  > STDLIB /stdlib
  > SELF_S .
  > SELF_B ../_build/d
  > DEP ../b/.merlin
  > DEP ../c/.merlin
  > EOF
  $ cd d
  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin | {build_path, source_path, hidden_build_path, hidden_source_path}'
  {
    "build_path": [
      "$TESTCASE_ROOT/_build/d",
      "$TESTCASE_ROOT/_build/b",
      "$TESTCASE_ROOT/_build/c"
    ],
    "source_path": [
      "$TESTCASE_ROOT/d",
      "$TESTCASE_ROOT/b",
      "$TESTCASE_ROOT/c"
    ],
    "hidden_build_path": [
      "$TESTCASE_ROOT/_build/a",
      "/stdlib/baz"
    ],
    "hidden_source_path": [
      "$TESTCASE_ROOT/a"
    ]
  }

Let's check another error path.

  $ cat >> .merlin <<EOF
  > DEP ../a
  > EOF
  $ echo | $MERLIN single dump-configuration -filename test.ml 2> /dev/null \
  >   | jq '.value.merlin | {build_path, source_path, hidden_build_path, hidden_source_path, failures}'
  {
    "build_path": [
      "$TESTCASE_ROOT/_build/d",
      "$TESTCASE_ROOT/_build/b",
      "$TESTCASE_ROOT/_build/c"
    ],
    "source_path": [
      "$TESTCASE_ROOT/d",
      "$TESTCASE_ROOT/b",
      "$TESTCASE_ROOT/c"
    ],
    "hidden_build_path": [
      "$TESTCASE_ROOT/_build/a",
      "/stdlib/baz"
    ],
    "hidden_source_path": [
      "$TESTCASE_ROOT/a"
    ],
    "failures": [
      "Error while handling dependency $TESTCASE_ROOT/a from file $TESTCASE_ROOT/d/.merlin: Is a directory"
    ]
  }
