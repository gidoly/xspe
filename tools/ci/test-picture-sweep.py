#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""test-picture-sweep.py - what tools/ci/picture-sweep.py plants in a description, and which files it leaves out, on fixed texts"""
import importlib.util
import random
import re
import sys
from pathlib import Path

sys.dont_write_bytecode = True  # the source tree stays as it is
HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location('picture_sweep', HERE / 'picture-sweep.py')
sweep = importlib.util.module_from_spec(spec)
spec.loader.exec_module(sweep)

bad = 0


def same(what, got, want):
    global bad
    if got != want:
        bad += 1
        print(f'{what}: {got!r}, not {want!r}')


def planted(text, macros=frozenset()):
    return [(text[a:b], news) for a, b, news in sweep.faults(text, macros)]


# a number is one more, a mask one bit less too, a comparison turned; the size and the colours stay
same('a layer', planted('(deflayers a "9" (:size 40 16) (:colours 32) (:layer m (:at (logand x 63) y) (:shows (< x 5))))'),
     [('63', ['62']), ('63', ['64']), ('<', ['<=']), ('5', ['6'])])
# a rank is an order: only the others of the picture in its place; a test's numbers in it are numbers
same('ranks', planted('(deflayers a "" (:layer m (:rank (if (= x 4) 1 2))) (:layer n (:rank 3)))'),
     [('=', ['/=']), ('4', ['5']), ('1', ['2', '3']), ('2', ['1', '3']), ('3', ['1', '2'])])
same('the last in front', planted('(deflayers a "" (:sprites o (n 24 :last)))'), [('24', ['25']), (':last', [''])])
# the call of a description's own macro; another call, and a function, are no description
same('a macro\'s call', planted('(deftiles a "" (:map 5)) (other a "" (:map 6)) (defun f (x) 7)', {'deftiles'}), [('5', ['6'])])


def places(text):
    return [(text[a:b], news[0], *names) for a, b, news, names in sweep.place_faults(text)]


# a read of a memory: 256 off, half the memory off, and out of the other one, each still in its memory
same('a layer\'s places', places('(deflayers a "" (:memory m 1024 8) (:memory p 40 16) (:layer l (:let (n (m (+ 9 x) y)) (q (p n)))))'),
     [('(m (+ 9 x) y)', '(m (mod (+ 256 (+ (+ 9 x) y)) 1024))', 'm', 'm^256'), ('(m (+ 9 x) y)', '(m (mod (+ 512 (+ (+ 9 x) y)) 1024))', 'm', 'm^512'),
      ('(m (+ 9 x) y)', '(logand (p (mod (+ (+ 9 x) y) 40)) 255)', 'm', 'p'),
      ('(p n)', '(p (mod (+ 32 n) 40))', 'p', 'p^32'), ('(p n)', '(logand (m (logand n 1023)) 65535)', 'p', 'm')])
same('a register file\'s', places('(defregs a (m :count 512 :width 8) (r :count 4 :width 8)) (definsn a b "1" (set-reg r 0 (reg m (reg r 1))))'),
     [('(reg m (reg r 1))', '(reg m (logand (logxor 256 (reg r 1)) 511))', 'm', 'm^256')])

# the parts together are all of the faults, each once; a part that is none is refused
same('parts', sorted(x for i in '123' for x in range(8)[slice(sweep.part(i + '/3')[0], None, 3)]), list(range(8)))
for said in ('0/3', '4/3', '1', 'a/2'):
    try:
        same('a part', (said, sweep.part(said)), 'refused')
    except sweep.argparse.ArgumentTypeError:
        pass

# the hash of a line (tests/grv/picstates.lisp): after one pixel that differs no single other one may make the two states equal again
found = re.search(r'\(logxor hash v\) #x([0-9A-F]{16})\)\) hash \(logxor hash \(ash hash -(\d+)\)\)', (HERE.parents[1] / 'tests/grv/picstates.lisp').read_text(encoding='utf-8'))
times, down = int(found.group(1), 16), int(found.group(2))
some = random.Random(1)
undone = 0
for trial in range(1000):
    states = [some.getrandbits(64)] * 2
    first = some.getrandbits(24)
    for v in ((first, first ^ (1 << trial % 32)), *((v, v) for v in (some.getrandbits(24) for _ in range(30)))):
        states = [(h ^ x) * times % 2**64 for h, x in zip(states, v)]
        states = [h ^ h >> down for h in states]
        undone += (states[0] ^ states[1]) < 2**32
same('pixels that another one undoes', undone, 0)

for path, out in (('/r/src/isa/m68k/gen/opcodes.lisp', False), ('/w/md_sw/gen/planset.lisp', True), ('/w/md_sw/gen/build.lisp', False),
                  ('/r/src/isa/x86/gen/gp.lisp', True), ('/r/src/sys/md/show.lisp', True), ('/r/src/sys/md/render.lisp', False)):
    same(path, bool(sweep.LEFT_OUT.search(path)), out)

print('picture-sweep: ' + ('as wanted' if not bad else f'{bad} wrong'))
sys.exit(1 if bad else 0)
