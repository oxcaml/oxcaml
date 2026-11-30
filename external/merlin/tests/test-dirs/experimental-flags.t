Experimental feature switches are ignored by their shape, on the command line
and in configuration, without swallowing the following flag. Merlin does not
know which features the compiler registers, so check a few sample names as
well as the switches of the compiler under test.

  $ OCAMLOPT="$MERLIN_TEST_OCAML_PATH/bin/ocamlopt.opt"
  $ "$OCAMLOPT" --help | grep -oP '(?<=  )-[a-zA-Z\-._0-9]+(?= )' > ocamlopt-flags.txt

  $ check_flag () {
  >   check='.class == "return" and .value.merlin.failures == [] and .value.ocaml.principal'
  >   $MERLIN single dump-configuration -filename flag-check.ml "$1" -principal \
  >     < /dev/null | jq -e "$check" > /dev/null &&
  >   $MERLIN single dump-configuration -filename flag-check.ml -flags "$1 -principal" \
  >     < /dev/null | jq -e "$check" > /dev/null
  > }
  $ { printf '%s\n' -experimental-sample -no-experimental-sample \
  >     -experimental-0 -no-experimental-a.b-1
  >   cat ocamlopt-flags.txt; } |
  > while IFS= read -r flag; do
  >   case "$flag" in
  >     -experimental-universe) ;;
  >     -experimental-* | -no-experimental-*)
  >       check_flag "$flag" || echo "Unhandled flag: $flag"
  >       ;;
  >   esac
  > done

The universe selector accepts both argument forms. These flags must also work
when passed through the configuration's FLG directive.

  $ for flags in '-experimental-universe ai-reviewed -test-optimizations' '-experimental-universe=human-reviewed'; do
  >   printf 'FLG %s\n' "$flags" > .merlin
  >   $MERLIN single check-configuration -filename flag-check.ml < /dev/null \
  >     | jq '.value.failures'
  > done
  []
  []
  $ : > .merlin

Names that cannot be registered as features are still reported, among them
the former optimizations flag, and so are names that are not well formed.

  $ for flag in -experimental-optimizations -no-experimental-optimizations \
  >     -no-experimental-universe -experimental-Sample; do
  >   $MERLIN single check-configuration -filename flag-check.ml "$flag" \
  >     < /dev/null | jq -c '.value.failures'
  > done
  ["unknown flag -experimental-optimizations"]
  ["unknown flag -no-experimental-optimizations"]
  ["unknown flag -no-experimental-universe"]
  ["unknown flag -experimental-Sample"]
