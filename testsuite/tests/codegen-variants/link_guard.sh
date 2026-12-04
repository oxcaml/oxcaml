#!/bin/sh

# Helpers of the tests of the link-time guard of the codegen variant: the
# symbol caml_runtime_codegen_variant_is_<axes> that a runtime defines for
# the frame-pointer, stack-check and AddressSanitizer settings it was built
# for, and that every object file of generated code refers to. (Such an
# object file also refers to the guard of its poll-insertion setting,
# caml_poll_insertion_is_enabled or caml_poll_insertion_is_disabled, which
# the startup code of a program defines: "refusal" knows it.)
#
#   sh link_guard.sh runtime <library tree> <copy>
#     Copies the runtime archive of a library tree: libasmrun.a in the tree
#     of the base variant, libasmrun_<axes>.a in the others.
#
#   sh link_guard.sh generate <generator> <library tree> <file>
#     Generates the archive of cached generic functions <file> for the
#     variant of a library tree: the one that the tree is named after under
#     variants/, and base for a library root.
#
#   sh link_guard.sh refusal <file> <log>
#     Says why the link that wrote <log> failed, in words that depend
#     neither on the linker nor on the variants. <file> is an object file
#     or an archive of generated code that took part in the link: what the
#     linker must name is a guard that <file> refers to, which nothing
#     defined, or the symbol that two runtimes both define.
#
#   sh link_guard.sh refuse <file> <command> <argument>...
#     Runs a command that must fail, a link or a program that loads a
#     plugin, and says why as above.
#
#   sh link_guard.sh runtime-suffix <library root> <compiler>...
#     For each variant tree whose runtime archive has a name of its own,
#     libasmrun<suffix>.a, links a program compiled for the base variant
#     with that tree on the search path and -runtime-variant <suffix>, the
#     way that archive can be given for a debug or instrumented runtime of
#     the base variant. Every such link must be refused.
#
#   sh link_guard.sh variant-error <log>
#     Says whether the compiler's output in <log> is the error for a file
#     compiled for another codegen variant, whose text names the variants.
#
#   sh link_guard.sh shared-runtime <library tree> <copy>
#     Like "runtime", for the runtime as a shared library.
#
#   sh link_guard.sh refuse-start <program> <argument>...
#     Runs a program that the runtime must refuse to start, because the
#     program was linked for the runtime of another variant, and says
#     whether it did.
#
#   sh link_guard.sh exports <plugin>...
#     Says whether each plugin exports a guard to the programs that load it,
#     or that it cannot tell.
#
#   sh link_guard.sh poll-exports <program>...
#     Says whether each program exports the guard of its poll-insertion
#     setting to what is loaded with it, or that it cannot tell.
#
#   sh link_guard.sh sectioned <object file>
#     Says whether an object file has sections of their own for its
#     functions (-function-sections).
#
#   sh link_guard.sh generic-functions <plugin>...
#     Says whether each plugin defines generic functions (caml_apply<n>,
#     caml_curry<n>, ...).
#
#   sh link_guard.sh refers <assembly file>
#     Says whether an assembly file that the compiler kept refers to a guard.
#
#   sh link_guard.sh needs <shared object> <object file>
#     Says whether a shared object still needs, from outside it when it is
#     loaded, the guard that an object file linked into it refers to.

# The guards that a file needs or defines, one per line, without the
# underscore that some systems put in front of C symbols.
guards_of() {
  nm "$1" 2>/dev/null \
    | grep -o 'caml_runtime_codegen_variant_is_[a-z_]*' | sort -u
}

# The guard of a poll-insertion setting that a file needs or defines.
poll_guard_of() {
  nm "$1" 2>/dev/null | grep -o 'caml_poll_insertion_is_[a-z]*' | sort -u
}

# Whether the log names the symbol, alone or with the underscore that some
# systems put in front of it, and not a longer symbol that contains it. A
# static or a dynamic linker that fails on a symbol names it, each in its
# own words.
named_in() {
  grep -E "(^|[^A-Za-z0-9_])_?$1([^A-Za-z0-9_]|\$)" "$2" > /dev/null
}

# Whether the log says that the symbol is defined twice: "multiple
# definition of `<symbol>'" (GNU ld), "duplicate symbol: <symbol>" (lld),
# "duplicate symbol '_<symbol>' in:" (the macOS linker). A symbol that a
# link fails on is one that nothing defines unless the linker says this.
defined_twice_in() {
  twice='(multiple definition of .|duplicate symbol:? .?)'
  grep -E "${twice}_?$1([^A-Za-z0-9_]|\$)" "$2" > /dev/null
}

# The symbol that every runtime defines next to its guard.
unique=caml_runtime_codegen_variant_must_be_unique

# The symbols that a shared object defines for what loads it or is loaded
# after it, and those that it needs from there: the dynamic symbols where
# the format has such a table, and the external symbols elsewhere: where nm
# fails for the dynamic symbols, or shows none. A symbol that is defined has
# an address, in the first column. Both fail when the file cannot be read.
exported_symbols() {
  table=$(nm -D "$1" 2>/dev/null)
  [ -n "$table" ] || table=$(nm -g "$1" 2>/dev/null) || return 1
  echo "$table" | grep -E '^[0-9a-fA-F]+ ' || true
}
needed_symbols() {
  nm -D -u "$1" 2>/dev/null || nm -u "$1" 2>/dev/null
}

# In what follows, a command that reads a pipe reads all of it: one that
# stops at what it looks for (grep -q, head) leaves the writer with a
# closed pipe, which is an error message in the output of the test where
# the signal for it is ignored.

refusal() {
  guard=$(guards_of "$1")
  count=$(printf '%s\n' "$guard" | grep -c .)
  if [ "$count" -ne 1 ]; then
    echo "$1 does not refer to exactly one guard, but to $count"
    return
  fi
  poll_guard=$(poll_guard_of "$1" | sed -n 1p)
  poll_guard=${poll_guard:-no guard}
  if defined_twice_in "$unique" "$2"; then
    echo "refused: two runtimes"
  elif { named_in "$guard" "$2" || named_in "$poll_guard" "$2"; } \
       && ! defined_twice_in "$guard" "$2" \
       && ! defined_twice_in "$poll_guard" "$2"; then
    echo "refused: nothing defines the guard of the code"
  else
    echo "failed for another reason:"
    cat "$2"
  fi
}

mode=$1
shift
case $mode in
  runtime)
    runtime=$(ls "$1"/libasmrun.a "$1"/libasmrun_*.a 2>/dev/null \
                | grep -v '/libasmrun_pic')
    cp "$runtime" "$2"
    ;;
  generate)
    case $2 in
      */variants/*) variant=$(basename "$2") ;;
      *) variant=base ;;
    esac
    "$1" -codegen-variant "$variant" "$3"
    ;;
  refusal)
    refusal "$1" "$2"
    ;;
  refuse)
    file=$1
    shift
    if "$@" > refuse.log 2>&1; then
      echo "not refused"
      cat refuse.log
    else
      refusal "$file" refuse.log
    fi
    ;;
  runtime-suffix)
    root=$1
    shift
    unset OCAMLPARAM
    "$@" -c -o default_unit.cmx link_guard_unit.ml || exit 2
    tried=0
    for runtime in "$root"/variants/*/libasmrun_*.a; do
      case $runtime in
        */libasmrun_pic*) continue ;;
        *.a) ;;
      esac
      [ -f "$runtime" ] || continue
      suffix=$(basename "$runtime" .a)
      suffix=${suffix#libasmrun}
      tried=$((tried + 1))
      if "$@" -I "$root" -I "$(dirname "$runtime")" \
           -runtime-variant "$suffix" default_unit.cmx -o suffix.exe \
           > suffix.log 2>&1; then
        echo "not refused: -runtime-variant $suffix"
      else
        verdict=$(refusal default_unit.o suffix.log)
        case $verdict in
          "refused: nothing defines the guard of the code") ;;
          *) echo "-runtime-variant $suffix: $verdict" ;;
        esac
      fi
    done
    if [ "$tried" -gt 0 ]; then
      echo "the runtime of every other variant was tried"
    else
      echo "no runtime of another variant to try"
    fi
    ;;
  variant-error)
    if tr '\n' ' ' < "$1" | sed -e 's/  */ /g' \
         | grep 'was compiled with codegen configuration' > /dev/null; then
      echo "refused: compiled for another codegen variant"
    else
      echo "no such error:"
      cat "$1"
    fi
    ;;
  shared-runtime)
    cp "$1"/libasmrun_shared*.so "$2"
    ;;
  refuse-start)
    # The runtime aborts: the shell that waits for the program, and says
    # so, must be one whose output goes to the log. It need not leave a
    # core file for that.
    ( ulimit -c 0 2>/dev/null; "$@"; echo "exit status: $?" ) > start.log 2>&1
    if grep '^exit status: 0$' start.log > /dev/null; then
      echo "not refused"
      cat start.log
    elif grep 'linked for the runtime of another codegen variant' start.log \
           > /dev/null
    then
      echo "refused: the runtime that starts is not the one of the code"
    else
      echo "failed for another reason:"
      cat start.log
    fi
    ;;
  exports)
    for plugin; do
      if symbols=$(exported_symbols "$plugin"); then
        if echo "$symbols" | grep -e 'caml_runtime_codegen_variant_is_' \
             -e 'caml_poll_insertion_is_' > /dev/null; then
          echo "$plugin exports a guard"
        else
          echo "$plugin exports no guard"
        fi
      else
        echo "$plugin cannot be inspected"
      fi
    done
    ;;
  poll-exports)
    for program; do
      if symbols=$(exported_symbols "$program"); then
        if echo "$symbols" | grep 'caml_poll_insertion_is_' > /dev/null; then
          echo "$program exports the guard of its poll-insertion setting"
        else
          echo "$program exports no guard of a poll-insertion setting"
        fi
      else
        echo "$program cannot be inspected"
      fi
    done
    ;;
  generic-functions)
    for plugin; do
      if symbols=$(nm "$plugin" 2>/dev/null); then
        if echo "$symbols" \
             | grep -E ' [TtWw] _?caml_(apply|curry|send|tuplify)' > /dev/null
        then
          echo "$plugin defines generic functions"
        else
          echo "$plugin defines no generic function"
        fi
      else
        echo "$plugin cannot be inspected"
      fi
    done
    ;;
  refers)
    if grep -q 'caml_runtime_codegen_variant_is_' "$1"; then
      echo "$1 refers to a guard"
    else
      echo "$1 refers to no guard"
    fi
    ;;
  needs)
    guard=$(guards_of "$2")
    if [ "$(printf '%s\n' "$guard" | grep -c .)" -ne 1 ]; then
      echo "$2 does not refer to exactly one guard"
    elif symbols=$(needed_symbols "$1"); then
      if echo "$symbols" | grep -E "(^| )_?$guard\$" > /dev/null; then
        echo "$1 needs the guard of $2"
      else
        echo "$1 does not need the guard of $2"
      fi
    else
      echo "$1 cannot be inspected"
    fi
    ;;
  sectioned)
    if sections=$(objdump -h "$1" 2>/dev/null); then
      if echo "$sections" | grep '\.text\.caml\.' > /dev/null; then
        echo "$1 has sections of their own for its functions"
      else
        echo "$1 has one section for its functions"
      fi
    else
      echo "$1 cannot be inspected"
    fi
    ;;
  *)
    echo "link_guard.sh: unknown mode $mode"
    exit 2
    ;;
esac
