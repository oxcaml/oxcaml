#!/bin/sh

# usage: sh max_domains.sh polled|unpolled|by-hand|plugin
#
# Helper of max_domains.ml: compiles units with and without -max-domains,
# links them into programs in several ways, and runs each program, which
# says how many domains it may have and whether it can spawn one. The
# compilers that this script starts compile for the codegen variant of the
# block: one without poll insertion (unpolled), where a program without a
# limit has one domain, or one with it (the others), where it may have 128.
# The block has compiled max_domains.ml, the unit that reports.

set -e

ocamlopt="$ocamlrun_sys $ocamlopt_byte -nostdlib -I $stdlib"
ocamlobjinfo="$ocamlrun $ocamlsrcdir/tools/ocamlobjinfo"

# usage: unit <name> <option>...
# Compiles a unit of that name.
unit() {
  name=$1
  shift
  echo 'let v = 0' > "$name.ml"
  $ocamlopt "$@" -c "$name.ml"
}

# usage: runs <program> [<value of OCAMLRUNPARAM>]
# What the program prints, the warnings of its runtime included, without
# the settings that the testsuite itself may run under, and its exit status
# when that is not 0.
runs() {
  OCAMLRUNPARAM=$2 "./$1" 2>&1 || echo "exit status $?"
}

# usage: program <description> <option or file of the link>...
# Links the files with the unit that reports, and runs the result.
program() {
  description=$1
  shift
  $ocamlopt "$@" max_domains.cmx -o program.exe
  echo "$description: $(runs program.exe)"
}

# usage: recorded <file>...
# What ocamlobjinfo shows of the limit of each unit of each file.
recorded() {
  for file; do
    information=$($ocamlobjinfo "$file")
    echo "in $file:" $(printf '%s\n' "$information" | grep '^Max domains: ')
  done
}

case $1 in
  polled)
    unit free
    unit two -max-domains 2
    unit four -max-domains 4

    program "no limit" free.cmx
    program "a unit with the limit 4" four.cmx
    echo "  and d=2: $(runs program.exe d=2)"
    echo "  and d=8: $(runs program.exe d=8)"
    program "units with the limits 4 and 2, and without one" \
      four.cmx free.cmx two.cmx
    program "units without a limit, linked with the limit 5" \
      free.cmx -max-domains 5
    program "a unit with the limit 4, linked with the limit 5" \
      four.cmx -max-domains 5

    # The limit of a program is that of the units linked into it: the
    # second unit of this archive is not one of them.
    unit three -max-domains 3
    unit unused -max-domains 1
    echo 'let v = Three.v' > user.ml
    $ocamlopt -c user.ml
    $ocamlopt -a three.cmx unused.cmx -o members.cmxa
    program "an archive, one of whose two units is linked, with the limit 3" \
      members.cmxa user.cmx

    # Each unit of an archive gets the lower limit of its own and of the
    # invocation that makes the archive. The program links the first and
    # the third unit of this one.
    unit eight -max-domains 8
    $ocamlopt -a -max-domains 7 free.cmx four.cmx eight.cmx -o archive.cmxa
    echo 'let v = Free.v + Eight.v' > wide.ml
    $ocamlopt -c wide.ml
    program "an archive made with the limit 7, of units with none, 4 and 8" \
      archive.cmxa wide.cmx

    unit member -for-pack Pack -max-domains 2
    $ocamlopt -pack member.cmx -o pack.cmx
    program "a pack with a member that has the limit 2" pack.cmx
    unit inner -for-pack Outer -max-domains 8
    $ocamlopt -pack -max-domains 6 inner.cmx -o outer.cmx
    program "a pack made with the limit 6, of a member with 8" outer.cmx
    recorded free.cmx four.cmx members.cmxa archive.cmxa pack.cmx outer.cmx

    # The key goes in front of an OCAMLPARAM that has the variant's keys,
    # and that may start with the separator that it uses.
    case $OCAMLPARAM in
      [:\|\;\ ,]*) separator=$(printf %.1s "$OCAMLPARAM"); rest=$OCAMLPARAM;;
      *) separator=; rest=,${OCAMLPARAM:-_};;
    esac
    (OCAMLPARAM=${separator}max-domains=9$rest; export OCAMLPARAM; unit key)
    program "a unit compiled under max-domains=9 in OCAMLPARAM" key.cmx

    unit one -max-domains 1
    program "a unit with the limit 1" one.cmx
    echo "  and d=2: $(runs program.exe d=2)"

    # A limit that is not a number of domains is an error, in OCAMLPARAM
    # too, where a bad value of another key is a warning.
    for limit in 0 none; do
      if $ocamlopt -max-domains $limit -c free.ml 2> /dev/null; then
        echo "-max-domains $limit: accepted"
      else
        echo "-max-domains $limit: refused"
      fi
      (OCAMLPARAM=${separator}max-domains=$limit$rest; export OCAMLPARAM
       if $ocamlopt -c free.ml 2>&1; then
         echo "max-domains=$limit in OCAMLPARAM: accepted"
       else
         echo "max-domains=$limit in OCAMLPARAM: refused"
       fi)
    done
    ;;
  by-hand)
    # A link that this script writes: the limit is in the object file that
    # -output-obj makes of the program.
    unit two -max-domains 2
    $ocamlopt -output-obj two.cmx max_domains.cmx -o camlcode."$objext"
    sh "$test_source_directory/link_guard.sh" runtime "$stdlib" \
      runtime."$libext"
    $mkexe -I"$runtime" link_guard_main.c camlcode."$objext" \
      runtime."$libext" $nativecc_libs -o by_hand.exe
    echo "a unit with the limit 2: $(runs by_hand.exe)"
    echo "  and d=8: $(runs by_hand.exe d=8)"
    ;;
  unpolled)
    # A limit raises nothing: these programs have one domain unless
    # OCAMLRUNPARAM gives them more, and then at most the limit.
    unit free
    unit four -max-domains 4
    unit one -max-domains 1

    program "no limit" free.cmx
    program "a unit with the limit 4" four.cmx
    echo "  and d=2: $(runs program.exe d=2)"
    echo "  and d=8: $(runs program.exe d=8)"
    program "a unit with the limit 1" one.cmx
    echo "  and d=2: $(runs program.exe d=2)"
    ;;
  plugin)
    # The program keeps the number of domains that it started with, and
    # refuses a plugin that was compiled, or linked, for fewer.
    unit free
    unit other -max-domains 4
    unit one -max-domains 1
    unit member -max-domains 1
    $ocamlopt -shared free.cmx -o free.cmxs
    $ocamlopt -shared one.cmx -o compiled.cmxs
    $ocamlopt -shared -max-domains 1 other.cmx -o linked.cmxs
    $ocamlopt -a member.cmx -o archive.cmxa
    $ocamlopt -shared -linkall archive.cmxa -o archive.cmxs
    recorded free.cmxs linked.cmxs
    # Without warning 58: a compiler that inlines more (-O3) looks for the
    # .cmx files of units of Dynlink that an installation does not have.
    host="-w -58 -I $stdlib/dynlink dynlink.cmxa max_domains_host.ml"
    $ocamlopt $host -o host.exe
    $ocamlopt $host -max-domains 1 -o limited.exe
    # The messages of Dynlink name a file as it is given when the name
    # starts with a directory.
    plugins="./free.cmxs ./compiled.cmxs ./linked.cmxs ./archive.cmxs"
    echo "a program without a limit:"
    OCAMLRUNPARAM= ./host.exe $plugins
    echo "the same program under d=1:"
    OCAMLRUNPARAM=d=1 ./host.exe $plugins
    echo "a program linked with the limit 1:"
    OCAMLRUNPARAM= ./limited.exe $plugins
    ;;
esac
