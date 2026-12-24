#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""picture-sweep.py MACHINE - does a machine still make the same picture, now that it is described?

For somebody who turns functions that draw into a description (DEFLAYERS, a pixel's DEFINSNs). The machine as it was at
--base and as it is in the working tree make the same random pictures, and every pixel and flag of every line is compared.
No kit, no C, no configured build: ctil's evaluator, seconds.

    tools/ci/picture-sweep.py sms --ctil PATH --was vdp-line=vdp-render-line
    tools/ci/picture-sweep.py sms --ctil PATH --was vdp-line=vdp-render-line --plant

The random states are the machine's own file, tests/sys/MACHINE/picture.lisp, or --file's (tests/grv/picstates.lisp says how
it is written); both sides run it. --was gives a name that it calls and the old text does not have: the old one's name, or a form
with the arguments as $1, $2.

A comparison is worth what its states reach, so the old text says what it met. Of the functions that the new text no longer
has (and those of --fn), these are asked, and what was not met is NO PASS, with its line:

  - each test (=, <, LOGBITP, ...) both ways, and an order (<, <=, >, >=) with its two sides equal and one apart;
  - each clause of a COND and a CASE, each side of a MIN and a MAX;
  - each bit of each variable that is read, array element or guest memory: seen as 0 and as 1. An array of up to 64
    elements is asked element by element, a longer one, and guest memory, as a whole.

What cannot be met is said in the state file, one line each, with the reason; the output repeats it:

    ;; given: *vdp-cram* C0: a write keeps six bits
    ;; given: (>= y +screen-h+): only the visible lines are drawn

--plant changes the description's numbers one at a time, and turns its comparisons: a change that no pixel shows is
listed. It is either a number that no state reaches, so that the state file wants more, or one that cannot matter, which
the state file says with the reason. A :RANK is only an order: another place in it has to show.

    ;; equal: 9 as 10 in (bit-field entry 0 9): the cell's bit 9 is past the memory's end

And at each read of a memory it plants three faults of the place: 256 off, half the memory off (a bank), and the same place
in another memory of the description. They ask the states too: where what stands at an address repeats with such a step, or
is the same in two memories, a read from a wrong place looks right. --plant places does only these.

    ;; equal: tiles as tiles^2048 in (tiles (+ (* 8 name) row)): the board has 2 KiB, twice

--part 2/8 plants the second eighth of them, every eighth one: a machine whose pictures take long goes in pieces, each on
a computer of its own. All parts together plant what a run without it does.

Exit code 0: the same, all met. 1: a difference, the first ones with the line's pixels; something not met; a planted fault
not found. 2: could not run.
"""

import argparse
import concurrent.futures
import importlib.util
import os
import re
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
# what a machine's list has that no picture needs: the search, the presenters, the host's own instructions, a drawing's loops
# and what a kit draws with them
LEFT_OUT = re.compile(
    r'src/(isa/x86|isa/arm64|present|isel|run|hostisa|rec)/|/cmake/|src/core/(body|pixelcuts|pixelloops|grv|satfraig|matchcore|coverbatch|laneplan|fmodelexact)'
    r'|src/core/gfx/(gxtev|gputrack)|_sw/gen/(?!build\.lisp)|/(main|show|loops)\.lisp$|/\.\./isa/\w+/line\.lisp$')
ORDERS = {'<': (1, 2), '>=': (1, 2), '>': (2, 3), '<=': (2, 3)}  # which of a - b = -1, 0, 1 it has to see
TESTS = {'=', '/=', 'eql', 'logbitp', 'zerop', 'evenp', 'oddp', 'plusp', 'minusp', 'logtest'}
PLACES = {'setf', 'setq', 'incf', 'decf', 'push', 'pop'}


class Node:
    """a form of the text with its place: a list (KIDS) or an atom (TEXT)"""

    __slots__ = ('start', 'end', 'kids', 'text')

    def __init__(self, start, end, kids=None, text=''):
        self.start, self.end, self.kids, self.text = start, end, kids, text

    def head(self):
        return self.kids[0].text.lower() if self.kids and self.kids[0].kids is None else ''


def read_forms(text: str):
    """the top-level forms of TEXT"""
    token = re.compile(r'\s+|;[^\n]*|#\|.*?\|#|"(?:[^"\\]|\\.)*"|#\\.[A-Za-z]*|#\'|#?\(|\)|,@|[\'`,]|[^\s()"\';`,]+', re.S)
    out, stack, at = [], [], 0
    while at < len(text):
        m = token.match(text, at)
        t = m.group(0)
        at = m.end()
        if t[0].isspace() or t[0] == ';' or t.startswith('#|') or t in ("'", '`', ',', ',@', "#'"):
            continue
        if t.endswith('(') and not t.startswith('#\\'):
            stack.append(Node(m.start(), 0, []))
        elif t == ')':
            n = stack.pop()
            n.end = at
            (stack[-1].kids if stack else out).append(n)
        else:
            (stack[-1].kids if stack else out).append(Node(m.start(), at, None, t))
    return out


def defuns(text: str):
    return {n.kids[1].text.lower(): n for n in read_forms(text) if n.head() == 'defun' and len(n.kids) > 2}


class Watch:
    """the old functions' text, each test and read of it noted as it runs"""

    def __init__(self):
        self.tests, self.variables, self.written = [], {}, set()  # WRITTEN: their own output

    def function(self, text: str, node: Node, where: str) -> str:
        self.text, self.where, self.edits = text, where, []
        for kid in node.kids[3:]:
            self.walk(kid)
        out, at = [], node.start
        for start, end, new in sorted(self.edits):
            out += [text[at:start], new]
            at = end
        return ''.join([*out, text[at:node.end]])

    def note(self, node, kind):
        line = self.text.count('\n', 0, node.start) + 1
        self.tests.append((kind, f'{self.where}:{line}', ' '.join(self.text[node.start:node.end].split())))
        return len(self.tests) - 1

    def variable(self, name, atom):
        key = (name.lower(), atom)
        return self.variables.setdefault(key, len(self.variables))

    def walk(self, n: Node):
        if n.kids is None:
            if re.fullmatch(r'\*[^*\s]+\*', n.text):
                self.edits.append((n.start, n.end, f'(lib::seen-value {self.variable(n.text, True)} 0 {n.text})'))
            return
        head = n.head()
        if head in ('declare', 'quote', 'function', 'the') or not n.kids:
            if head == 'the':
                self.walk(n.kids[2])
            return
        rest = n.kids[1:]
        if head in PLACES:
            for i, k in enumerate(rest):
                if i % 2 == 0 and head in ('setf', 'setq') or i == 0 and head in ('incf', 'decf', 'pop') or i == 1 and head == 'push':
                    to = k.kids[1] if k.head() == 'aref' else k
                    if to.kids is None and to.text.startswith('*'):
                        self.written.add(to.text.lower())
                    for index in (k.kids or [])[2:] if k.head() == 'aref' else (k.kids or [])[1:]:
                        self.walk(index)
                else:
                    self.walk(k)
            return
        if head in ORDERS or head in TESTS:
            k = self.note(n, head)
            if head in ORDERS or head in ('=', '/='):
                self.edits.append((n.kids[0].start, n.kids[0].end, f'lib::seen-order {k} {head}'))
            else:
                self.edits.append((n.start, n.start, f'(lib::seen-test {k} '))
                self.edits.append((n.end, n.end, ')'))
        elif head in ('min', 'max') and len(rest) == 2:
            self.edits.append((n.kids[0].start, n.kids[0].end, f'lib::seen-most {self.note(n, head)} {head}'))
        elif head == 'cond':
            for c in rest:
                if len(c.kids) > 1:
                    self.edits.append((c.kids[1].start, c.kids[1].start, f'(lib::seen-hit {self.note(c, "clause")}) '))
                for k in c.kids:
                    self.walk(k)
            return
        elif head in ('case', 'ecase'):
            self.walk(rest[0])
            for c in rest[1:]:
                if len(c.kids) > 1:
                    self.edits.append((c.kids[1].start, c.kids[1].start, f'(lib::seen-hit {self.note(c, "clause")}) '))
                for k in c.kids[1:]:
                    self.walk(k)
            return
        elif head == 'aref' and rest[0].kids is None and rest[0].text.startswith('*') and len(rest) == 2:
            self.edits.append((n.start, rest[0].end, f'(lib::seen-element {self.variable(rest[0].text, False)} {rest[0].text}'))  # a comma may stand before the index
            self.walk(rest[1])
            return
        elif head == 'mem-read' and len(rest) >= 2:
            self.edits.append((n.kids[0].start, n.kids[0].end, f'lib::seen-memory {self.variable("guest memory", False)} mem-read'))
        elif head in ('let', 'let*', 'do', 'do*'):
            for b in rest[0].kids or []:
                for k in (b.kids or [])[1:]:
                    self.walk(k)
            for k in rest[1:]:
                self.walk(k)
            return
        elif head in ('dotimes', 'dolist'):
            self.walk(rest[0].kids[1])
            for k in rest[1:]:
                self.walk(k)
            return
        for k in rest if n.kids[0].kids is None else n.kids:
            self.walk(k)


WATCH = """
(in-package :lib)
(defvar *seen-tests* (make-array {tests} :initial-element 0))
(defvar *seen-ones* (make-hash-table :test 'eql)) (defvar *seen-zeros* (make-hash-table :test 'eql))
(defun seen-bits (id k v)
  (let ((key (+ (* id 4294967296) k)))
    (setf (gethash key *seen-ones*) (logior v (gethash key *seen-ones* 0)) (gethash key *seen-zeros*) (logior (lognot v) (gethash key *seen-zeros* 0))))
  v)
(defun seen-mark (id bits) (setf (aref *seen-tests* id) (logior bits (aref *seen-tests* id))) nil)
(defmacro seen-value (id k form) `(let ((seen ,form)) (if (integerp seen) (seen-bits ,id ,k seen) seen)))
(defmacro seen-element (id array index) `(let ((seen-at ,index)) (seen-bits ,id seen-at (aref ,array seen-at))))
(defmacro seen-memory (id reader width at &rest more) `(let ((seen-at ,at)) (seen-bits ,id seen-at (,reader ,width seen-at ,@more))))
(defmacro seen-test (id form) `(let ((seen ,form)) (seen-mark ,id (if seen 32 64)) seen))
(defmacro seen-hit (id) `(seen-mark ,id 1))
(defun seen-apart (id a b) (let ((d (- a b))) (seen-mark id (cond ((< d -1) 1) ((= d -1) 2) ((= d 0) 4) ((= d 1) 8) (t 16)))))
(defmacro seen-order (id op a &rest more)
  (if (and more (null (cdr more)))
      `(let ((seen-a ,a) (seen-b ,(first more))) (seen-apart ,id seen-a seen-b) (,op seen-a seen-b))
      `(seen-test ,id (,op ,a ,@more))))
(defmacro seen-most (id op a b) `(let ((seen-a ,a) (seen-b ,b)) (seen-apart ,id seen-a seen-b) (,op seen-a seen-b)))
(defun seen-said (tests)
  (dotimes (k tests) (format t "test ~D ~D~%" k (aref *seen-tests* k)))
  (maphash (lambda (key v) (format t "bits ~D ~D ~D~%" (floor key 4294967296) (mod key 4294967296) (logand v (gethash key *seen-zeros*)))
             (format t "wide ~D ~D ~D~%" (floor key 4294967296) (mod key 4294967296) v))
           *seen-ones*))
"""


def load(root: Path, name: str):
    spec = importlib.util.spec_from_file_location(name.replace('-', '_'), root / f'tools/ci/{name}.py')
    m = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m)
    return m


def machine_files(cm, root: Path, machine: str, work: Path):
    work.mkdir(parents=True, exist_ok=True)
    script = work / 'resolve.cmake'
    script.write_text(cm.RESOLVE_CMAKE, encoding='utf-8')
    _, files, why = cm.resolve(root, 'cmake', work, script, machine, 'sw', 120)
    if why:
        sys.exit(f'picture-sweep: {why}')
    return [f for f in files if not LEFT_OUT.search(f)]


def command(args, files):
    return [str(args.ctil), '--eval', '-P', str(args.root / 'tools/ctil/lisp/prelude.lisp'), *map(str, files)]


def part(said: str):
    """'2/8' -> (1, 8): every eighth one from the second on"""
    m = re.fullmatch(r'(\d+)/(\d+)', said)
    if not m or not 1 <= int(m.group(1)) <= int(m.group(2)):
        raise argparse.ArgumentTypeError(f'{said!r} is no part I/N, with I from 1 to N')
    return int(m.group(1)) - 1, int(m.group(2))


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('machine')
    ap.add_argument('--ctil', type=Path, required=True)
    ap.add_argument('--root', type=Path, default=ROOT)
    ap.add_argument('--base', default='origin/main', help='the revision whose text draws the old picture')
    ap.add_argument('--was', action='append', default=[], metavar='NEW=OLD', help='a function that the states call, and what the old text has for it')
    ap.add_argument('--fn', action='append', default=[], help='ask what this old function met too')
    ap.add_argument('--not', action='append', default=[], dest='without', metavar='FN', help='do not ask this old function: another test compares what it drew')
    ap.add_argument('--file', type=Path, help="the state file, of a chip that several machines have (default: tests/sys/MACHINE/picture.lisp)")
    ap.add_argument('--states', type=int, default=0, help="how many random pictures (default: the state file's own number)")
    ap.add_argument('--plant', nargs='?', const='all', choices=('all', 'places'),
                    help='change each number of the description, one at a time, and each place that it reads; places: only these')
    ap.add_argument('--part', type=part, default=(0, 1), metavar='I/N', help='of the faults that --plant has, every Nth one from the Ith on')
    ap.add_argument('--jobs', type=int, default=max(1, (os.cpu_count() or 2) // 2))
    ap.add_argument('--timeout', type=int, default=900)
    ap.add_argument('--keep', type=Path, help='a folder for what is run')
    args = ap.parse_args()
    args.root, args.ctil = args.root.resolve(), args.ctil.resolve()
    root = args.root
    states = root / (args.file or f'tests/sys/{args.machine}/picture.lisp')
    for f in (args.ctil, states):
        if not f.is_file():
            print(f'picture-sweep: no {f}', file=sys.stderr)
            return 2
    with tempfile.TemporaryDirectory(prefix='picture-sweep-') as tmp:
        work = args.keep or Path(tmp)
        work.mkdir(parents=True, exist_ok=True)
        return sweep(args, root, states, work.resolve())


def sweep(args, root: Path, states: Path, work: Path) -> int:
    cm = load(root, 'check-machines')
    # the old side is the old tree, whole: a file that is gone now, or that says the machine's files, is there
    old = work / 'old'
    if not old.is_dir():
        tar = work / 'old.tar'
        r = subprocess.run(['git', 'archive', '-o', str(tar), args.base, 'src', 'cmake', 'tools/ci', 'CMakeLists.txt'], cwd=root, capture_output=True, text=True)
        if r.returncode:
            print(f'picture-sweep: {r.stderr.strip()}', file=sys.stderr)
            return 2
        with tarfile.open(tar) as t:
            t.extractall(old, filter='data')
        tar.unlink()
    new_files, old_files = machine_files(cm, root, args.machine, work / 'new-list'), machine_files(cm, old, args.machine, work / 'old-list')
    text = states.read_text(encoding='utf-8')
    package = re.search(r'\(in-package\s+(:[^\s)]+)', text).group(1)
    name = re.search(r'\(define-picture-states\s+(\S+)', text).group(1)
    size = tuple(map(int, re.search(r':size\s+\((\d+)\s+(\d+)\)', text).groups()))
    given = re.findall(r'^;; given: (.+?): (.+)$', text, re.M)

    # what the new text no longer has, watched
    watch, watched = Watch(), []
    now = {}
    for f in new_files:
        now.update(dict.fromkeys(defuns(Path(f).read_text(encoding='utf-8'))) if re.search(r'src/(sys|dev)/', f) else {})
    for i, f in enumerate(old_files):
        there = root / Path(f).relative_to(old) if Path(f).is_relative_to(old) else None
        t = Path(f).read_text(encoding='utf-8')
        if there is None or (there.is_file() and there.read_text(encoding='utf-8') == t and not args.fn):
            continue
        if not re.search(r'src/(sys|dev)/', f):
            continue
        all_fns = defuns(t)
        fns = {n: node for n, node in all_fns.items() if n not in args.without and (n not in now or n in args.fn)}
        more = True
        while more:  # and what they call of the same file
            more = {n for n in all_fns if n not in fns and n not in args.without and any(re.search(r'\(' + re.escape(n) + r'[\s)]', t[k.start:k.end]) for k in fns.values())}
            fns.update((n, all_fns[n]) for n in more)
        out, at = [], 0
        for n, node in sorted(fns.items(), key=lambda x: x[1].start):
            out += [t[at:node.start], watch.function(t, node, str(Path(f).relative_to(old)))]
            at = node.end
            watched.append(n)
        w = work / 'watched' / f'{i}-{Path(f).name}'     # two folders may have a file of one name
        w.parent.mkdir(exist_ok=True)
        w.write_text(''.join([*out, t[at:]]), encoding='utf-8')
        old_files[i] = str(w)
    if not watched:
        print('picture-sweep: no function of the old text is gone, so there is nothing to compare with (--base, --fn)', file=sys.stderr)
        return 2
    seen = work / 'seen.lisp'
    seen.write_text(WATCH.replace('{tests}', str(len(watch.tests) + 1)), encoding='utf-8')
    first = next(i for i, f in enumerate(old_files) if f.endswith('src/lib/package.lisp'))
    old_files[first + 1:first + 1] = [str(seen)]
    renames = []
    for w in args.was:
        new, _, form = w.partition('=')
        n = max([int(x) for x in re.findall(r'\$(\d)', form)], default=0)
        renames.append(f'(defmacro {new} ({" ".join(f"a{i + 1}" for i in range(n))}) `{re.sub(r"[$]([0-9])", r",a\1", form)})' if n else f'(defmacro {new} (&rest a) `({form} ,@a))')
    shim = work / 'was.lisp'
    shim.write_text(f'(in-package {package})\n' + '\n'.join(renames) + '\n', encoding='utf-8')
    base = [str(root / 'tests/grv/picstates.lisp')]

    def program(tag, form):
        p = work / f'{tag}.lisp'
        p.write_text(f'(in-package {package})\n{form}\n', encoding='utf-8')
        return str(p)

    def run(files, tag, form):
        r = subprocess.run(command(args, [*files, program(tag, form)]), capture_output=True, text=True, timeout=args.timeout)
        return r.stdout, r.stderr.strip(), r.returncode

    old_all, new_all = [*old_files, str(shim), *base, str(states)], [*new_files, *base, str(states)]
    count = f'({name} 0 {args.states} 1)'
    with concurrent.futures.ThreadPoolExecutor(2) as pool:
        a = pool.submit(run, old_all, 'old-run', f'{count} (lib::seen-said {len(watch.tests)})')
        b = pool.submit(run, new_all, 'new-run', count)
        (o, o_why, o_code), (n, n_why, n_code) = a.result(), b.result()
    for side, why, code in (('old', o_why, o_code), ('new', n_why, n_code)):
        if code or why:
            print(f'picture-sweep: the {side} text does not run (exit {code}):\n{why[:2000]}', file=sys.stderr)
            return 2
    lines = [x for x in o.splitlines() if re.match(r'\d+ \d+ [0-9A-F]{16}', x)]
    others = [x for x in n.splitlines() if re.match(r'\d+ \d+ [0-9A-F]{16}', x)]
    said = [x for x in n.splitlines() if x and x not in others]
    bad = 0
    if said:
        bad = 1
        print('the new text says: ' + ' / '.join(said[:3]))
    differ = [(p, q) for p, q in zip(lines, others) if p != q]
    if len(lines) != len(others) or not lines:
        print(f'picture-sweep: {len(lines)} lines by the old text, {len(others)} by the new one', file=sys.stderr)
        return 2
    pictures, shown = len(lines) // size[1], len({x.split()[2] for x in lines})
    print(f'{args.machine}: {pictures} pictures, {len(lines)} lines of {size[0]} pixels, {shown} different ones; {len(differ)} lines differ')
    for p, q in differ[:3]:
        bad = 1
        k, y = p.split()[:2]
        if p.split()[2] == q.split()[2]:
            print(f'  picture {k} line {y}: flags {" ".join(p.split()[3:])}, now {" ".join(q.split()[3:])}')
            continue
        form = f'({name}-line {k} {y})'
        u, v = (run(f, t, form)[0].split() for f, t in ((old_all, 'old-line'), (new_all, 'new-line')))
        at = [x for x in range(min(len(u), len(v))) if u[x] != v[x]]
        print(f'  picture {k} line {y}: {len(at)} pixels, the first at {at[0] if at else "?"}: {" ".join(u[at[0]:at[0] + 8]) if at else ""}, now {" ".join(v[at[0]:at[0] + 8]) if at else ""}')

    # what was met
    tests, bits, wide = {}, {}, {}
    for x in o.splitlines():
        w = x.split()
        if len(w) == 3 and w[0] == 'test':
            tests[int(w[1])] = int(w[2])
        elif len(w) == 4 and w[0] in ('bits', 'wide'):
            (bits if w[0] == 'bits' else wide).setdefault(int(w[1]), {})[int(w[2])] = int(w[3])
    missing = []
    for k, (kind, where, form) in enumerate(watch.tests):
        m = tests.get(k, 0)
        if kind == 'clause':
            why = '' if m else 'never reached'
        elif m & 96 or kind not in ORDERS and kind not in ('=', '/=', 'min', 'max'):
            why = {0: 'never run', 32: 'always true', 64: 'never true', 96: ''}[m & 96]
        elif kind in ORDERS:
            lack = [d for d in ORDERS[kind] if not m >> d & 1]
            why = ('never run' if not m else 'never with a - b = ' + ' or '.join(str(d - 2) for d in lack)) if lack else ''
        elif kind in ('=', '/='):
            why = 'never run' if not m else 'never equal' if not m & 4 and m > 3 else 'always equal' if m == 4 else ''
        else:
            why = '' if m & 3 and m & 24 else 'always the same side'
        if why:
            missing.append((form, f'{where}: {why}: {form[:150]}'))
    elements = 0
    for (var, _), k in sorted(watch.variables.items(), key=lambda x: x[1]):
        if var in watch.written:
            continue
        got = bits.get(k, {})
        elements += len(got)
        width = {e: max(8 * ((max(v, 1).bit_length() + 7) // 8), 0) for e, v in wide.get(k, {}).items()}
        if not got:
            missing.append((var, f'{var} is never read'))
        elif len(got) <= 64:
            still = {}
            for e, v in sorted(got.items()):
                still.setdefault((1 << width[e]) - 1 & ~v, []).append(e)
            for v, es in still.items():
                if v:
                    missing.append((var, f'{var}: bits {v:X} never change in {"element" if len(es) == 1 else "elements"} {", ".join(map(str, es))}', v))
        else:
            full, v = (1 << max(width.values())) - 1, 0
            for x in got.values():
                v |= x
            if v & full != full:
                missing.append((var, f'{var}: bits {full & ~v:X} never change in any of {len(got)} elements', full & ~v))
    used = set()
    left = []
    for m in missing:
        for g in given:
            mask = re.fullmatch(r'(\S+|guest memory) ([0-9A-Fa-f]+)', g[0])
            if g[0] in m[0] or (mask and len(m) > 2 and m[0] == mask.group(1).lower() and not m[2] & ~int(mask.group(2), 16)):
                used.add(g)
                break
        else:
            left.append(m)
    print(f'  the old text ({", ".join(watched)}): {len(watch.tests)} tests, {len(watch.variables)} variables read, {elements} elements')
    for g in given:
        print(f'  given{"" if g in used else " and not needed"}: {g[0]}: {g[1]}')
    if left:
        bad = 1
        print(f'  NO PASS: {len(left)} things were not met')
        for m in left[:40]:
            print(f'    {m[1]}')
    if args.plant and not bad:
        bad = plant(args, root, new_all, text, lines, work, program, count)
    print('PASS' if not bad else 'FAIL')
    return bad


def faults(text: str, macros=frozenset()):
    """(start, end, [new, ...]) of each fault planted in the descriptions of TEXT, the calls of MACROS (the names of the
    descriptions' own DEFMACROs) too: one of the NEWs has to show"""
    turned = {'<': '<=', '<=': '<', '>': '>=', '>=': '>', '=': '/=', '/=': '=', 'min': 'max', 'max': 'min', 'and': 'or', 'or': 'and'}
    out, ranks = [], []

    def walk(n, rank=False):
        if n.kids is None:
            m = re.fullmatch(r'(-?\d+)|#x([0-9A-Fa-f]+)', n.text)
            if m and rank:
                ranks.append(n)
            elif m:
                v = int(m.group(1)) if m.group(1) else int(m.group(2), 16)
                out.append((n.start, n.end, [str(v + 1)]))
                if v & (v + 1) == 0 and v > 1 or m.group(2):  # a mask: one bit less
                    out.append((n.start, n.end, [str(v & (v - 1))]))
            elif n.text.lower() == ':last':
                out.append((n.start, n.end, ['']))
            return
        if n.head() in turned:
            out.append((n.kids[0].start, n.kids[0].end, [turned[n.head()]]))
        if n.head() == ':rank':  # its numbers are the order's, those of a test in it are not
            n = n.kids[1]
            while n.head() == 'if':
                walk(n.kids[1])
                walk(n.kids[2], True)
                n = n.kids[3]
            if n.kids is None:
                walk(n, True)
                return
        for k in n.kids:
            walk(k)

    for form in read_forms(text):
        if form.head() in ('deflayers', 'definsn', 'defmacro') or form.head() in macros:
            for k in form.kids[2:]:
                # its size, its memories' and how many colours there are: the machine's side refuses another
                if k.head() not in (':size', ':memory', ':chip', ':colours'):
                    walk(k)
            order = {n.text for n in ranks}
            out += [(n.start, n.end, sorted(order - {n.text})) for n in ranks if len(order) > 1]
            ranks.clear()
    return sorted(out)


def place_faults(text: str):
    """(start, end, [new], name) of the faults planted at each read of a memory of TEXT: (NAME A B) of a DEFLAYERS' (:memory NAME
    WORDS BITS), (reg NAME A) of a DEFREGS' file of 512 or more. The place stays in the memory, so what shows is the pixels"""
    forms = read_forms(text)
    layers, files = {}, {}
    for form in forms:
        for k in form.kids[1:] if form.kids else []:
            if form.head() == 'deflayers' and k.head() == ':memory':
                layers[k.kids[1].text.lower()] = (int(k.kids[2].text), int(k.kids[3].text))
            if form.head() == 'defregs' and k.kids:
                said = [x.text.lower() for x in k.kids]
                if ':count' in said and ':width' in said and ':alias' not in said and int(said[said.index(':count') + 1]) >= 512:
                    files[said[0]] = (int(said[said.index(':count') + 1]), int(said[said.index(':width') + 1]))
    out = []

    def walk(n):
        if n.kids is None:
            return
        name, args, of = n.head(), n.kids[1:], layers
        if name == 'reg' and len(args) == 2 and args[0].kids is None:
            name, args, of = args[0].text.lower(), args[1:], files
        if name in of and args:
            words, bits = of[name]
            place = '(+ ' + ' '.join(text[a.start:a.end] for a in args) + ')' if len(args) > 1 else text[args[0].start:args[0].end]
            read = '({} {{}})'.format(name) if of is layers else '(reg {} {{}})'.format(name)
            held = (lambda x, w: f'(logand {x} {w - 1})' if w & (w - 1) == 0 else f'(mod {x} {w})')
            for off in sorted({256, 1 << ((words - 1).bit_length() - 1)}):
                if off < words:
                    # added in a DEFLAYERS: it takes no bits of a place that could be below 0
                    away = f'(mod (+ {off} {place}) {words})' if of is layers else held(f'(logxor {off} {place})', words)
                    out.append((n.start, n.end, [read.format(away)], (name, f'{name}^{off}')))
            other = next((x for x in of if x != name), None)
            if other:
                words2 = of[other][0]
                new = held(read.replace(name, other).format(held(place, words2)), 1 << bits)
                out.append((n.start, n.end, [new], (name, other)))
        for k in n.kids:
            walk(k)

    for form in forms:
        if form.head() in ('deflayers', 'definsn', 'defmacro'):
            for k in form.kids[2:]:
                walk(k)
    return out


def plant(args, root: Path, files, states: str, lines, work: Path, program, count) -> int:
    changed = subprocess.run(['git', 'diff', '--name-only', args.base, '--', 'src/isa'], cwd=root, capture_output=True, text=True).stdout.split()
    changed += subprocess.run(['git', 'ls-files', '--others', '--exclude-standard', 'src/isa'], cwd=root, capture_output=True, text=True).stdout.split()
    texts = {f: Path(f).read_text(encoding='utf-8') for f in files if any(f.endswith('/' + c) for c in changed)}
    macros = {form.kids[1].text.lower() for t in texts.values() for form in read_forms(t) if form.head() == 'defmacro'}
    jobs = [(f, t, x) for f, t in texts.items() for x in (faults(t, macros) if args.plant == 'all' else []) + place_faults(t)]
    if not jobs:
        print('picture-sweep: no description to plant a fault in (src/isa, changed since --base)', file=sys.stderr)
        return 1
    every, (first, step) = len(jobs), args.part
    jobs = jobs[first::step]

    def one(k, job):
        f, t, (start, end, news, *names) = job
        found = [shows(f'{k}-{i}', f, t[:start] + new + t[end:]) for i, new in enumerate(news)]
        # a place that the machine refuses says nothing of the states: only its pixels do
        return 'found' if any(x == 'shown' or x and not names for x in found) else 'refused' if any(found) else 'not found'

    def shows(tag, f, planted):
        p = work / f'planted-{tag}.lisp'
        p.write_text(planted, encoding='utf-8')
        proc = subprocess.Popen(command(args, [str(p) if x == f else x for x in files] + [program('plant', count)]), stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True)
        same = 0
        try:
            for x in proc.stdout:
                if x.rstrip('\n') != (lines[same] if same < len(lines) else ''):
                    return 'shown'
                same += 1
            return 'refused' if proc.wait() != 0 and same == 0 else 'shown' if same != len(lines) else ''
        finally:
            proc.kill()
            proc.wait()
            p.unlink()

    program('plant', count)
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        found = list(pool.map(lambda x: one(*x), enumerate(jobs)))
    print(f'  {len(jobs)} faults planted, {found.count("found")} found' + (f' (part {first + 1} of {step}, of {every} faults)' if step > 1 else ''))
    equal = re.findall(r'^;; equal: (\S+) as (.+?) in (.+?): (.+)$', states, re.M)
    bad = 0
    for ok, (f, t, (start, end, news, *names)) in zip(found, jobs):
        if ok == 'found':
            continue
        row = t.count('\n', 0, start) + 1
        said = t.splitlines()[row - 1].strip()
        old, new = names[0] if names else (t[start:end], ' or '.join(news) or 'nothing')
        why = next((e[3] for e in equal if e[0] == old and e[1] == new and e[2] in said), '')
        bad |= not why
        print(f'    {"equal" if why else ok}: {Path(f).relative_to(root)}:{row}: {old} as {new}: {why or said[:110]}')
    return int(bad)


if __name__ == '__main__':
    sys.exit(main())
