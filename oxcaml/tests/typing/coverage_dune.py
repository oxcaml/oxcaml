#!/usr/bin/env python3
"""Write the coverage rules of the unit tests in oxcaml/tests/typing.

Usage (from the root of the tree): oxcaml/tests/typing/coverage_dune.py

For each dune file under oxcaml/tests/typing, replaces everything after its
`tests` stanza with a rule per test, in the oxmut-coverage alias (see
"Coverage" in HACKING.ox.adoc): the rule runs the test with the instrumented
compiler libraries, which record its coverage in <test>.hits, and compares
its output with <test>.expected if there is one. The `tests` stanza and the
rules run each test with quiet.sh, which shows its stderr only if it fails.
"""
import glob
import os
import re

ROOT = 'oxcaml/tests/typing'
MARKER = '; Coverage (make oxmut-coverage, see HACKING.ox.adoc)'


def quiet(d):
    """The path of quiet.sh from directory [d]."""
    return os.path.relpath(f'{ROOT}/quiet.sh', d)


def rule(d, t, expected):
    deps = f'{t}.exe' + (f' {t}.expected' if expected else '')
    diff = f'\n   (diff {t}.expected {t}.cov-output)' if expected else ''
    return f'''
(rule
 (alias oxmut-coverage)
 (targets {t}.hits {t}.cov-output)
 (deps {deps})
 (action
  (progn
   (write-file {t}.hits "#test\\t{d}/{t}.ml\\n")
   (with-stdout-to
    {t}.cov-output
    (setenv
     OXMUT_COVERAGE_FILE
     {t}.hits
     (run sh %{{dep:{quiet(d)}}} {t}.exe))){diff})))
'''


for f in sorted(glob.glob(f'{ROOT}/**/dune', recursive=True)):
    d = os.path.dirname(f)
    s = open(f).read()
    m = re.match(r'\(tests\s+\(names\s+([^)]*)\)', s)
    if not m:
        continue
    stanza_end = s.index('\n\n') if '\n\n' in s else len(s)
    head = s[:stanza_end].rstrip('\n')
    names = m.group(1).split()
    # quiet.sh runs %{test}, which is then not a dependency of the action
    exes = ' '.join(f'{t}.exe' for t in names)
    action = (f'\n (deps {exes})'
              f'\n (action\n  (run sh %{{dep:{quiet(d)}}} %{{test}})))')
    head = re.sub(r'\n \((deps|action)\n?.*', ')', head, flags=re.S)
    head = head[:-1] + action
    out = head + '\n\n' + MARKER + ''': a run of each test
; with the instrumented compiler libraries records its coverage in
; <test>.hits. Written by oxcaml/tests/typing/coverage_dune.py.
'''
    for t in names:
        out += rule(d, t, os.path.exists(f'{d}/{t}.expected'))
    open(f, 'w').write(out)
