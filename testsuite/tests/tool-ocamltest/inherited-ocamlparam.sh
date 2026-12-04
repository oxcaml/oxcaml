#!/bin/sh

# Helper for inherited_ocamlparam.ml: runs ocamltest on tests whose block
# selects a codegen variant, and checks what the script of the block sees
# in OCAMLPARAM after the keys of the variant.

ocamltest="$1"
seen=$PWD/seen

# The test that this script writes and runs. ocamltest builds it in a
# directory named after it, next to those of the tests that run at the same
# time as this one: the name is this script's own.
inner=inherited_ocamlparam_inner

cat > show.sh <<SCRIPT
printf '%s\\n' "\$OCAMLPARAM" > $seen
SCRIPT

# sees <expected> <statements> [<OCAMLPARAM of ocamltest>]
sees () {
  cat > $inner.ml <<TEST
(* TEST
 codegen_variant = "+sc";
 $2
 script = "sh $PWD/show.sh";
 script;
*)
TEST
  rm -f "$seen"
  if ! OCAMLPARAM=$3 "$ocamltest" $inner.ml > output 2>&1; then
    echo "the test failed:"
    cat output
    exit 1
  fi
  case $(cat "$seen") in
    *stack-checks=1*,"$1") ;;
    *)
      echo "the script did not see '$1' after the keys of the variant, but:"
      cat "$seen"
      exit 1 ;;
  esac
}

# The value that ocamltest inherited is not a test's: nothing in it names a
# test variable.
inherited='a=$x,_,ccopt=-Wl,-rpath,$ORIGIN,b=${y}\$z\\'
sees "$inherited" '' "$inherited"

# The value that a test sets is expanded once, as it is without a variant.
sees '_,ccopt=$ORIGIN,key=value' \
  'arguments = "value";
 set OCAMLPARAM = "_,ccopt=\$ORIGIN,key=${arguments}";'
