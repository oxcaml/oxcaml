[%intf] in an implementation denotes the type-level part of its own interface.

  $ cat >foo.mli <<EOF
  > module type S = sig type t val x : t end
  > type id = int
  > val y : id
  > EOF

  $ cat >foo.ml <<EOF
  > include [%intf]
  > module M : S = struct type t = id let x = 1 end
  > let y : id = 2
  > EOF

  $ $OCAMLC -c foo.mli

There should be no errors
  $ $MERLIN single errors -filename foo.ml <foo.ml | jq '.value'
  []

The type of the included module type
  $ $MERLIN single type-enclosing -position 2:12 -filename foo.ml <foo.ml |
  > jq '.value[0].type'
  "sig type t val x : t end"

A value of the interface is not part of [%intf]
  $ cat >bar.mli <<EOF
  > type t = int
  > val y : t
  > val z : t
  > EOF
  $ $OCAMLC -c bar.mli
  $ cat >bar.ml <<EOF
  > include [%intf]
  > let z = y
  > let y = 3
  > EOF
  $ $MERLIN single errors -filename bar.ml <bar.ml
  {
    "class": "return",
    "value": [
      {
        "start": {
          "line": 2,
          "col": 8
        },
        "end": {
          "line": 2,
          "col": 9
        },
        "type": "typer",
        "sub": [
          {
            "start": {
              "line": 2,
              "col": 8
            },
            "end": {
              "line": 2,
              "col": 9
            },
            "message": "Hint: y is declared in bar.mli, but [%intf] does not include values:
  define it in this file."
          }
        ],
        "valid": true,
        "message": "Unbound value y"
      }
    ],
    "notifications": []
  }

Without an interface
  $ cat >baz.ml <<EOF
  > include [%intf]
  > EOF
  $ $MERLIN single errors -filename baz.ml <baz.ml
  {
    "class": "return",
    "value": [
      {
        "start": {
          "line": 1,
          "col": 8
        },
        "end": {
          "line": 1,
          "col": 15
        },
        "type": "typer",
        "sub": [],
        "valid": true,
        "message": "[%intf] denotes the interface of this implementation,
  but there is no interface file baz.mli."
      }
    ],
    "notifications": []
  }

In an interface
  $ cat >qux.mli <<EOF
  > module type T = module type of [%intf]
  > EOF
  $ $MERLIN single errors -filename qux.mli <qux.mli
  {
    "class": "return",
    "value": [
      {
        "start": {
          "line": 1,
          "col": 31
        },
        "end": {
          "line": 1,
          "col": 38
        },
        "type": "typer",
        "sub": [],
        "valid": true,
        "message": "[%intf] denotes the interface of the implementation being compiled.
  It can only be used in a .ml file."
      }
    ],
    "notifications": []
  }
