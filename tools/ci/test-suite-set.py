#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/ci/suite-set.py's decisions on fixed trees and changes (test ci_suite_set): prints OK, or each
case that differs."""
import importlib.util, os, sys

sys.dont_write_bytecode = True  # the source tree stays as it is
spec = importlib.util.spec_from_file_location(
    'suite_set', os.path.join(os.path.dirname(os.path.abspath(__file__)), 'suite-set.py'))
ss = importlib.util.module_from_spec(spec)
spec.loader.exec_module(ss)


class T:
    """a tree as decide() reads it: per test its command line and inputs, and what the build reads"""

    def __init__(self, tests, build=(), configure=('tests/present/tests.cmake', 'src/files.cmake'), ninja='n'):
        self.tests = {n: {'argv': t.get('argv', [n]), 'files': t.get('files', []), 'prefixes': t.get('prefixes', []),
                          'written': t.get('written', {}), 'readable': t.get('readable', True)}
                      for n, t in tests.items()}
        self.files = set(build)
        self.configure = set(configure)
        self.ninja = ninja
        self.prefixes = sorted({p for t in self.tests.values() for p in t['prefixes']})
        for t in self.tests.values():
            self.files |= set(t['files'])


CORE = ['src/core/package.lisp', 'src/core/bits.lisp', 'src/core/texfmt.lisp']
CTIL = ['tools/ctil/', 'tools/btil/']
TREE = {'isel_prove': {'files': CORE + ['src/isel/prove.lisp', 'tests/isel/prove.lisp'], 'prefixes': CTIL},
        'rec_enc': {'files': CORE + ['src/rec/enc.lisp'], 'prefixes': CTIL},
        'core_bc': {'files': CORE + ['src/lib/texfmt/bc.lisp', 'tests/core/bc.lisp'], 'prefixes': CTIL},
        'core_float': {'files': CORE + ['src/core/float.lisp'], 'prefixes': CTIL}}
PS1 = {'ps1_gpu': {'files': CORE + ['src/sys/ps1/gpu.lisp'], 'prefixes': CTIL},
       'isel_prove': TREE['isel_prove']}
bad = 0


def case(name, machine, changed, head, base, want_run, want_excl, want_why=None, full=None):
    global bad
    go, excl, why = ss.decide(machine, changed, head, base, full)
    if go != want_run or sorted(excl) != sorted(want_excl) or (want_why and not any(want_why in w for w in why)):
        bad += 1
        print('FAIL %s: run %s, left out %s, why %s' % (name, go, excl, why))


h = b = T(TREE)
# a core file only the BC decoder's test reads leaves every isel and rec test out
case('bc only', 'ps3', ['src/lib/texfmt/bc.lisp'], h, b, True, ['isel_prove', 'rec_enc'], 'isel_prove left out')
# a file isel_prove loads selects it, and only it
case('prove reads it', 'ps3', ['src/isel/prove.lisp'], h, b, True, ['rec_enc'], 'isel_prove runs: it reads')
# a file every test loads selects every heavy test
case('core for all', 'ps3', ['src/core/package.lisp'], h, b, True, [])
# ctil's sources reach every test through the ctil binary
case('ctil', 'ps3', ['tools/btil/src/lower.c'], h, b, True, [])
case('ctil lisp', 'ps3', ['tools/ctil/lisp/prelude.lisp'], h, b, True, [])
# a command line that changed (an input added to every test) selects the test
grown = dict(TREE, isel_prove=dict(TREE['isel_prove'], argv=['isel_prove', 'src/lib/texfmt/bc.lisp']))
case('command changed', 'ps3', ['src/lib/texfmt/bc.lisp'], T(grown), b, True, ['rec_enc'], 'command line changed')
# a file the configure step writes for a test (the Vulkan limits) changed: the test runs
lim = dict(TREE, rec_enc=dict(TREE['rec_enc'], written={'$B/gen/vklimits.lisp': 'x'}))
lim2 = dict(TREE, rec_enc=dict(TREE['rec_enc'], written={'$B/gen/vklimits.lisp': 'y'}))
case('configure wrote', 'ps3', ['cmake/vklimits.cmake'], T(lim2), T(lim), True, ['isel_prove'], 'configure step writes')
case('configure same', 'ps3', ['cmake/vklimits.cmake'], T(lim), T(lim), True, ['isel_prove', 'rec_enc'])
# a heavy test new in the change runs
fewer = {k: v for k, v in TREE.items() if k != 'rec_enc'}
case('new heavy', 'ps3', ['docs/x.md'], h, T(fewer), True, ['isel_prove'], 'rec_enc runs: new')
# a file no build or test reads: ps3 runs (it always does), every heavy test left out; ps1 does not run
case('docs ps3', 'ps3', ['docs/tests.md'], h, b, True, ['isel_prove', 'rec_enc'])
case('docs ps1', 'ps1', ['docs/tests.md'], T(PS1), T(PS1), False, [], 'ps1 does not run')
# ps1 runs when a file its tests read changed, and leaves out the heavy test that does not read it
case('ps1 own', 'ps1', ['src/sys/ps1/gpu.lisp'], T(PS1), T(PS1), True, ['isel_prove'], 'ps1 runs: its build or tests read')
# a file only the build reads runs the machine
case('ps1 build', 'ps1', ['src/sys/ps1/main.lisp'], T(PS1, ['src/sys/ps1/main.lisp']), T(PS1), True, ['isel_prove'])
# a build file the configure step read counts only when the build.ninja it wrote differs
case('cmake, same build', 'ps1', ['tests/present/tests.cmake'], T(PS1), T(PS1), False, [], 'ps1 does not run')
case('cmake, other build', 'ps1', ['src/files.cmake'], T(PS1, ninja='m'), T(PS1), True, ['isel_prove'])
# the CI itself changed: everything, on every machine
case('ci self', 'ps1', ['tools/ci/suite-set.py'], T(PS1), T(PS1), True, [], 'full: the CI itself changed')
case('full', 'ps2', ['docs/x.md'], T(PS1), T(PS1), True, [], 'full: push to main', full='push to main')
# a heavy test whose inputs cannot be read falls back to the area rule
blind = dict(TREE, isel_prove={'files': [], 'prefixes': [], 'readable': False})
case('area fallback out', 'ps3', ['docs/x.md'], T(blind), T(blind), True, ['isel_prove', 'rec_enc'], 'area rule')
case('area fallback in', 'ps3', ['src/isel/x.lisp'], T(blind), T(blind), True, ['rec_enc'], 'isel_prove runs (area rule')
# no base tree: the area rule for all of it
case('no base, isel', 'ps3', ['src/isel/x.lisp'], h, None, True, [], 'rule: area')
case('no base, present', 'ps3', ['src/present/x.lisp'], h, None, True, ['isel_prove', 'rec_enc'])
case('no base, ps1 shared', 'ps1', ['src/lib/x.lisp'], T(PS1), None, True, ['isel_prove'])
case('no base, ps1 btil', 'ps1', ['tools/btil/src/lower.c'], T(PS1), None, True, [])
case('no base, ps1 ps3-only', 'ps1', ['src/sys/ps3/x.lisp'], T(PS1), None, False, [])
print('OK' if bad == 0 else '%d failed' % bad)
sys.exit(1 if bad else 0)
