#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-by-hand.py - what is still written by hand only gets less.

A place that is written by hand where a description is wanted has a line that says so (docs/landing.md):

    ;;; BY HAND (#1259): the bus decode. Wanted: DEFBUSMAP.

by-hand-untagged.txt, beside this script, has the places that are known and have no such line yet, "KIND PATH" a line;
KINDS below says which issue each kind belongs to. LEFT has one number for each issue: how many places src/ and tools/ may
have, by both. More is refused, with every place of that issue; so is an issue that has no number. Less is right, and the
number may then fall too. Who gives a place of the list its line in the source takes it out of the list: the number stays.

Refused in the list as well: a file that is not there, a kind that is unknown, and a bus or a device whose file has the
form by now (DEFBUSMAP, DEFDEVICE). Then the work is done and the line goes, or a part is left and gets its line in the source.

  check-by-hand.py [ROOT]            check the tree (git ls-files); exit 1 when something is refused
  check-by-hand.py --update [ROOT]   write the numbers of the tree as it is into this file

A number goes up for one reason: the place was there before and nobody had said so. Then --update, and the commit's message
names the place. New code by hand is no reason (docs/landing.md).
"""

import collections
import re
import subprocess
import sys
from pathlib import Path

# issue (or the document that stands for one) -> places left
LEFT = {
    '#905': 2,
    '#1259': 4,
    '#1283': 3,
    '#1294': 4,
    '#1299': 1,
    '#3421': 1,
    '#3422': 2,
    '#3427': 4,
    '#3674': 3,
    '#3954': 3,
    '#3988': 11,
    '#4131': 34,
    '#4142': 2,
    '#4247': 6,
    '#4292': 2,
    '#4365': 4,
    '#4373': 1,
    '#4379': 7,
    '#4380': 10,
    '#4389': 3,
    '#4415': 2,
    '#4506': 51,
    '#4507': 39,
    '#4508': 5,
    'docs/plan.md': 31,
}

# kind of an untagged place -> its issue
KINDS = {
    'bus': '#1259',
    'device': '#4131',
    'sound': '#4131',
    'commands': '#4506',
    'coprocessor': '#4508',
    'picture': '#4507',
}
# kind -> the form that it is to become, where the form is one
FORMS = {
    'bus': re.compile(r'^\((?:core:)?defbusmap\b', re.M | re.I),
    'device': re.compile(r'^\((?:core:)?defdevice\b', re.M | re.I),
}

TAG = re.compile(r'\bBY HAND \(([^\s,)]+)')
HERE = Path(__file__).resolve()
UNTAGGED = 'tools/ci/by-hand-untagged.txt'


def tags(root: Path):
    """issue -> ["path:line", ...], by the lines in the source"""
    listed = subprocess.run(['git', 'ls-files', '-z', '--', 'src', 'tools'], cwd=root, capture_output=True, check=True)
    found = collections.defaultdict(list)
    for name in listed.stdout.decode().split('\0'):
        # the checks and their tests write such lines to be read as examples
        if not name or name.startswith('tools/ci/') or not (root / name).is_file():
            continue
        data = (root / name).read_bytes()
        if b'BY HAND (' not in data:
            continue
        text = data.decode('utf-8', 'replace')
        for m in TAG.finditer(text):
            found[m.group(1)].append(f'{name}:{text.count(chr(10), 0, m.start()) + 1}')
    return found


def untagged(root: Path, found):
    """the list's places added to FOUND; what is wrong with the list"""
    wrong, seen = [], set()
    path = root / UNTAGGED
    lines = path.read_text(encoding='utf-8').splitlines() if path.is_file() else []
    for number, line in enumerate(lines, 1):
        words = line.split()
        if not words or line.startswith('#'):
            continue
        at = f'{UNTAGGED}:{number}: {line.strip()}'
        if len(words) != 2 or words[0] not in KINDS:
            wrong.append(f'{at}: not "KIND PATH" with a kind of {", ".join(sorted(KINDS))}')
        elif tuple(words) in seen:
            wrong.append(f'{at}: twice in the list')
        elif not (root / words[1]).is_file():
            wrong.append(f'{at}: no such file')
        else:
            kind, name = words
            seen.add((kind, name))
            if kind in FORMS and FORMS[kind].search((root / name).read_text(encoding='utf-8', errors='replace')):
                wrong.append(f'{at}: the file has the form now: take the line out; what is left by hand gets its own BY HAND line there')
            found[KINDS[kind]].append(f'{name} ({kind}, no line of its own)')
    return wrong


def order(issue: str):
    return (0, int(issue[1:]), '') if re.fullmatch(r'#\d+', issue) else (1, 0, issue)


def update(found) -> int:
    rows = ''.join(f"    '{i}': {len(found[i])},\n" for i in sorted(found, key=order))
    text = HERE.read_text(encoding='utf-8')
    new = re.sub(r'^LEFT = \{\n.*?^\}\n', lambda _: 'LEFT = {\n' + rows + '}\n', text, count=1, flags=re.S | re.M)
    if new != text:
        HERE.write_text(new, encoding='utf-8')
    for i in sorted(set(LEFT) | set(found), key=order):
        was, now = LEFT.get(i, 0), len(found.get(i, ()))
        if was != now:
            print(f'{i}: {was} -> {now}')
    return 0


def main(argv) -> int:
    paths = [a for a in argv if a != '--update']
    if len(paths) > 1 or any(p.startswith('-') for p in paths):
        print(__doc__, file=sys.stderr)
        return 2
    root = Path(paths[0] if paths else HERE.parents[2]).resolve()
    found = tags(root)
    tagged = sum(map(len, found.values()))
    wrong = untagged(root, found)
    for w in wrong:
        print(w)
    if '--update' in argv:
        return 1 if wrong else update(found)
    over = [i for i in sorted(found, key=order) if len(found[i]) > LEFT.get(i, 0)]
    for i in over:
        print(f'{i}: {len(found[i])} places are by hand, and {LEFT.get(i, 0)} are allowed:')
        for place in found[i]:
            print(f'  {place}')
    if over:
        print('Write the description that the issue wants. A place that was there before and that nobody had named: '
              'check-by-hand.py --update, and name it in the commit (docs/landing.md).')
    if over or wrong:
        return 1
    total = sum(map(len, found.values()))
    less = [f'{i} {LEFT[i]} -> {len(found.get(i, ()))}' for i in sorted(LEFT, key=order) if len(found.get(i, ())) < LEFT[i]]
    print(f'{total} places by hand, {total - tagged} of them without a line of their own'
          + (f'; the numbers may fall (--update): {", ".join(less)}' if less else ''))
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
