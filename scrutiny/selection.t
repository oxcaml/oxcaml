Use the production flag state and parsers with a synthetic three-feature
registry. sample-excluded is at ai-reviewed but excluded from universes.
Neither the compiler's registry nor the feature code is changed by these tests.

  $ export OCAMLPARAM=

Features start disabled; individual options apply in command-line order.

  $ ./selection_driver.exe
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-sample-ai
  sample-ai=true sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-sample-human
  sample-ai=false sample-excluded=false sample-human=true cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-sample-ai -no-experimental-sample-ai
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ ./selection_driver.exe -no-experimental-sample-ai -experimental-sample-ai
  sample-ai=true sample-excluded=false sample-human=false cfg-merge-blocks=false

Universes select a minimum review level and replace previous selections.
Both the separate-argument and equals spellings are accepted.

  $ ./selection_driver.exe -experimental-universe ai-reviewed
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-universe=human-reviewed
  sample-ai=false sample-excluded=false sample-human=true cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-sample-ai \
  >   -experimental-universe=human-reviewed
  sample-ai=false sample-excluded=false sample-human=true cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-universe=human-reviewed \
  >   -experimental-sample-ai
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-universe=ai-reviewed \
  >   -no-experimental-sample-human
  sample-ai=true sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ ./selection_driver.exe -no-experimental-sample-human \
  >   -experimental-universe=ai-reviewed
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-universe=ai-reviewed \
  >   -experimental-universe=none
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=false

Universe selection does not change ordinary flags.

  $ ./selection_driver.exe -cfg-merge-blocks -experimental-universe=none
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=true

The testing preset enables the legacy bundle and the ai-reviewed universe.
Later options override it; a later preset replaces earlier selections.
Disabling the universe does not undo the legacy bundle.

  $ ./selection_driver.exe -test-optimizations
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=true
  $ ./selection_driver.exe -test-optimizations -no-experimental-sample-ai
  sample-ai=false sample-excluded=false sample-human=true cfg-merge-blocks=true
  $ ./selection_driver.exe -no-experimental-sample-ai -test-optimizations
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=true
  $ ./selection_driver.exe -test-optimizations \
  >   -experimental-universe=human-reviewed
  sample-ai=false sample-excluded=false sample-human=true cfg-merge-blocks=true
  $ ./selection_driver.exe -test-optimizations -experimental-universe=none
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=true
  $ ./selection_driver.exe -experimental-universe=none -test-optimizations
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=true
  $ ./selection_driver.exe -test-optimizations -no-cfg-merge-blocks
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=false

The environment spelling applies the same preset, at the usual phase.

  $ OCAMLPARAM='_,test-optimizations=1' ./selection_driver.exe
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=true
  $ OCAMLPARAM='test-optimizations=1,_' \
  >   ./selection_driver.exe -no-experimental-sample-ai
  sample-ai=false sample-excluded=false sample-human=true cfg-merge-blocks=true
  $ OCAMLPARAM='_,test-optimizations=1' \
  >   ./selection_driver.exe -no-experimental-sample-ai
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=true

OCAMLPARAM supports universes and positive/negative feature names, with 0 or 1.
Values before _ precede the arguments; values after _ override them.

  $ OCAMLPARAM='experimental-universe=ai-reviewed,_' \
  >   ./selection_driver.exe -experimental-universe=none
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,experimental-universe=ai-reviewed' \
  >   ./selection_driver.exe -experimental-universe=none
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=false
  $ OCAMLPARAM='experimental-sample-ai=1,_' \
  >   ./selection_driver.exe -no-experimental-sample-ai
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,experimental-sample-ai=0' \
  >   ./selection_driver.exe -experimental-sample-ai
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,no-experimental-sample-ai=1' \
  >   ./selection_driver.exe -experimental-sample-ai
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,no-experimental-sample-ai=0' ./selection_driver.exe
  sample-ai=true sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='experimental-universe=ai-reviewed,_,experimental-sample-ai=0' \
  >   ./selection_driver.exe
  sample-ai=false sample-excluded=false sample-human=true cfg-merge-blocks=false
  $ OCAMLPARAM='_,experimental-sample-ai=1,experimental-universe=none' \
  >   ./selection_driver.exe
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,experimental-universe=none,experimental-sample-ai=1' \
  >   ./selection_driver.exe
  sample-ai=true sample-excluded=false sample-human=false cfg-merge-blocks=false

Universes and the testing preset leave a feature excluded from universes
unchanged, whether they come before or after its own options.

  $ ./selection_driver.exe -experimental-sample-excluded
  sample-ai=false sample-excluded=true sample-human=false cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-sample-excluded \
  >   -experimental-universe=none
  sample-ai=false sample-excluded=true sample-human=false cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-sample-excluded \
  >   -experimental-universe=human-reviewed
  sample-ai=false sample-excluded=true sample-human=true cfg-merge-blocks=false
  $ ./selection_driver.exe -experimental-sample-excluded -test-optimizations
  sample-ai=true sample-excluded=true sample-human=true cfg-merge-blocks=true
  $ ./selection_driver.exe -test-optimizations -experimental-sample-excluded
  sample-ai=true sample-excluded=true sample-human=true cfg-merge-blocks=true
  $ ./selection_driver.exe -experimental-sample-excluded -test-optimizations \
  >   -no-experimental-sample-excluded
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=true
  $ ./selection_driver.exe -no-experimental-sample-excluded \
  >   -experimental-universe=ai-reviewed
  sample-ai=true sample-excluded=false sample-human=true cfg-merge-blocks=false
  $ OCAMLPARAM='_,test-optimizations=1' \
  >   ./selection_driver.exe -experimental-sample-excluded
  sample-ai=true sample-excluded=true sample-human=true cfg-merge-blocks=true
  $ OCAMLPARAM='_,experimental-universe=none' \
  >   ./selection_driver.exe -experimental-sample-excluded
  sample-ai=false sample-excluded=true sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,experimental-sample-excluded=1' \
  >   ./selection_driver.exe -test-optimizations
  sample-ai=true sample-excluded=true sample-human=true cfg-merge-blocks=true
  $ OCAMLPARAM='experimental-sample-excluded=1,_' \
  >   ./selection_driver.exe -experimental-universe=none
  sample-ai=false sample-excluded=true sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,experimental-sample-excluded=0' \
  >   ./selection_driver.exe -experimental-sample-excluded
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,no-experimental-sample-excluded=0' ./selection_driver.exe
  sample-ai=false sample-excluded=true sample-human=false cfg-merge-blocks=false

Invalid boolean and universe values warn without changing the selection.
Unknown parameter names use the compiler's existing discarded-parameter
diagnostic.

  $ OCAMLPARAM='_,experimental-sample-ai=invalid' \
  >   ./selection_driver.exe -experimental-sample-ai
  File "_none_", line 1:
  Warning 46 [bad-env-variable]: illegal environment variable OCAMLPARAM : bad value invalid for experimental-sample-ai
  sample-ai=true sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,no-experimental-sample-ai=invalid' \
  >   ./selection_driver.exe -experimental-sample-ai
  File "_none_", line 1:
  Warning 46 [bad-env-variable]: illegal environment variable OCAMLPARAM : bad value invalid for no-experimental-sample-ai
  sample-ai=true sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,experimental-universe=invalid' \
  >   ./selection_driver.exe -experimental-sample-ai
  File "_none_", line 1:
  Warning 46 [bad-env-variable]: illegal environment variable OCAMLPARAM : bad value invalid for experimental-universe (expected one of: none, ai-reviewed, human-reviewed)
  sample-ai=true sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ OCAMLPARAM='_,experimental-missing=1' ./selection_driver.exe 2> warning
  sample-ai=false sample-excluded=false sample-human=false cfg-merge-blocks=false
  $ sed '/^$/d' warning
  File "_none_", line 1:
  Warning 46 [bad-env-variable]: illegal environment variable OCAMLPARAM : Warning: discarding value of variable "experimental-missing" in OCAMLPARAM

On the command line, invalid universe values and unknown features are rejected.

  $ ./selection_driver.exe -experimental-universe=invalid 2> error
  [2]
  $ head -1 error
  ./selection_driver.exe: wrong argument 'invalid'; option '-experimental-universe=invalid' expects one of: none ai-reviewed human-reviewed.
  $ ./selection_driver.exe -experimental-missing 2> error
  [2]
  $ head -1 error
  ./selection_driver.exe: unknown option '-experimental-missing'.
  $ ./selection_driver.exe -no-experimental-missing 2> error
  [2]
  $ head -1 error
  ./selection_driver.exe: unknown option '-no-experimental-missing'.

Help includes both generated feature switches and the universe selector.

  $ ./selection_driver.exe -help | grep -E -- ' -([a-z-]*experimental-)'
    -experimental-universe {none|ai-reviewed|human-reviewed} Select registered experimental features by minimum review level (default: none)
    -experimental-sample-ai  Enable experimental feature sample-ai
    -no-experimental-sample-ai  Disable experimental feature sample-ai
    -experimental-sample-excluded  Enable experimental feature sample-excluded
    -no-experimental-sample-excluded  Disable experimental feature sample-excluded
    -experimental-sample-human  Enable experimental feature sample-human
    -no-experimental-sample-human  Disable experimental feature sample-human
