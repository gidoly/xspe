#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-x86-gen.py - check generated x86/i386 DEFINSN bit-range specs.

Guards src/isa/x86/gen/*.lisp and src/isa/x86/ia32/gen/*.lisp against Intel SDM typos
(such as DEST[207192] read as (byte 1 207192) in vpshufhw.ymm.ymm/m256.imm8):
  - Every integer (byte sz pos) must satisfy 0 < sz <= 512, 0 <= pos < 512, pos + sz <= 512.
  - Every (dpb val (byte sz pos) target) with integer sz/pos and known target width
    (operand width, (declare (type (unsigned-byte W) target)), rax/eax) must fit in
    [0, width), except 64-bit cmov*.r32.r/m32's explicit (dpb 0 (byte 32 32) dest).
  - Every integer (bit-at expr pos) and (bit-field expr pos sz) must stay within [0, 512).

  check-x86-gen.py [ROOT]   check ROOT (default: repo root); exit 1 on any violation.
"""

import glob
import os
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GEN_DIRS = ('src/isa/x86/gen', 'src/isa/x86/ia32/gen')
DELIMS = set('()";\'`, \t\r\n')


class Form(list):
    line = 0


def parse_forms(text):
    """Parse top-level Lisp s-expressions with start line numbers."""
    pos = 0
    line = 1
    n = len(text)

    def skip():
        nonlocal pos, line
        while pos < n:
            c = text[pos]
            if c == '\n':
                line += 1
                pos += 1
            elif c in ' \t\r\f':
                pos += 1
            elif c == ';':
                while pos < n and text[pos] != '\n':
                    pos += 1
            elif text.startswith('#|', pos):
                depth = 1
                pos += 2
                while pos < n and depth:
                    if text.startswith('|#', pos):
                        depth -= 1
                        pos += 2
                    elif text.startswith('#|', pos):
                        depth += 1
                        pos += 2
                    else:
                        if text[pos] == '\n':
                            line += 1
                        pos += 1
            else:
                return

    def read():
        nonlocal pos, line
        skip()
        if pos >= n:
            raise EOFError
        c = text[pos]
        start_line = line
        if c == '(':
            pos += 1
            lst = Form()
            lst.line = start_line
            while True:
                skip()
                if pos >= n:
                    return lst
                if text[pos] == ')':
                    pos += 1
                    return lst
                lst.append(read())
        if c == '"':
            pos += 1
            chars = []
            while pos < n and text[pos] != '"':
                if text[pos] == '\\' and pos + 1 < n:
                    chars.append(text[pos + 1])
                    if text[pos + 1] == '\n':
                        line += 1
                    pos += 2
                else:
                    if text[pos] == '\n':
                        line += 1
                    chars.append(text[pos])
                    pos += 1
            if pos < n:
                pos += 1
            return ('str', ''.join(chars))
        if c in "'`,":
            pos += 1
            if pos < n and text[pos] == '@':
                pos += 1
            return read()
        if c == '#':
            if text.startswith('#\\', pos):
                pos += 2
                if pos < n:
                    if text[pos] == '\n':
                        line += 1
                    pos += 1
                return '#char'
            if text.startswith("#'", pos):
                pos += 2
                return read()
            if text.startswith('#x', pos) or text.startswith('#X', pos):
                pos += 2
                while pos < n and text[pos] not in DELIMS:
                    pos += 1
                return '#hex'
        start = pos
        while pos < n and text[pos] not in DELIMS:
            if text[pos] == '\n':
                line += 1
            pos += 1
        return text[start:pos].lower()

    forms = []
    while True:
        skip()
        if pos >= n:
            break
        try:
            forms.append(read())
        except EOFError:
            break
    return forms


def as_int(tok):
    if isinstance(tok, str):
        try:
            return int(tok, 10)
        except ValueError:
            return None
    return None


def check_expr(expr, rel, insn, isa, ops, locals_w, errors):
    if not isinstance(expr, list) or not expr:
        return
    ln = getattr(expr, 'line', 0)
    head = expr[0]
    if head == 'let' and len(expr) >= 3 and isinstance(expr[1], list):
        lw = dict(locals_w)
        for item in expr[2:]:
            if isinstance(item, list) and item[:1] == ['declare']:
                for decl in item[1:]:
                    if isinstance(decl, list) and decl[:1] == ['type'] and len(decl) >= 3:
                        t = decl[1]
                        if isinstance(t, list) and t[:1] == ['unsigned-byte'] and len(t) == 2:
                            w = as_int(t[1])
                            if w is not None:
                                for var in decl[2:]:
                                    if isinstance(var, str):
                                        lw[var] = w
        for item in expr[1:]:
            check_expr(item, rel, insn, isa, ops, lw, errors)
        return

    if head == 'byte':
        if len(expr) != 3:
            errors.append(f'{rel}:{ln}: {insn}: malformed (byte ...) of {len(expr) - 1} args')
        else:
            sz = as_int(expr[1])
            pos = as_int(expr[2])
            if sz is not None and (sz <= 0 or sz > 512):
                errors.append(f'{rel}:{ln}: {insn}: out-of-range byte size {sz}')
            if pos is not None and (pos < 0 or pos >= 512):
                errors.append(f'{rel}:{ln}: {insn}: out-of-range byte position {pos}')
            elif sz is not None and pos is not None and pos + sz > 512:
                errors.append(f'{rel}:{ln}: {insn}: byte range [{pos}, {pos + sz}) exceeds 512 bits')

    elif head == 'dpb' and len(expr) == 4 and isinstance(expr[2], list) and expr[2][:1] == ['byte'] and len(expr[2]) == 3:
        sz = as_int(expr[2][1])
        pos = as_int(expr[2][2])
        tgt = expr[3]
        if sz is not None and pos is not None and isinstance(tgt, str):
            w = ops.get(tgt)
            if w is None:
                w = locals_w.get(tgt)
            if w is None and tgt == 'rax':
                w = 64
            if w is None and tgt == 'eax':
                w = 32
            if w is not None and (pos < 0 or sz <= 0 or pos >= w or pos + sz > w):
                # 64-bit CMOVcc r32 zero-extends DEST[63:32] := 0 explicitly
                if not (isa == 'x86' and insn.startswith('cmov') and tgt == 'dest' and w == 32 and sz == 32 and pos == 32):
                    errors.append(
                        f'{rel}:{ln}: {insn}: (dpb ... (byte {sz} {pos}) {tgt}) exceeds {tgt} width {w}'
                    )

    elif head == 'bit-at' and len(expr) == 3:
        pos = as_int(expr[2])
        if pos is not None and (pos < 0 or pos >= 512):
            errors.append(f'{rel}:{ln}: {insn}: out-of-range bit-at position {pos}')

    elif head == 'bit-field' and len(expr) == 4:
        pos = as_int(expr[2])
        sz = as_int(expr[3])
        if sz is not None and (sz <= 0 or sz > 512):
            errors.append(f'{rel}:{ln}: {insn}: out-of-range bit-field size {sz}')
        if pos is not None and (pos < 0 or pos >= 512):
            errors.append(f'{rel}:{ln}: {insn}: out-of-range bit-field position {pos}')
        elif sz is not None and pos is not None and pos + sz > 512:
            errors.append(f'{rel}:{ln}: {insn}: bit-field [{pos}, {pos + sz}) exceeds 512 bits')

    for sub in expr:
        if isinstance(sub, list):
            check_expr(sub, rel, insn, isa, ops, locals_w, errors)


def check_file(path, root):
    rel = Path(path).relative_to(root).as_posix()
    text = Path(path).read_text(encoding='utf-8')
    errors = []
    for form in parse_forms(text):
        if not isinstance(form, list) or len(form) < 6 or form[0] != 'definsn':
            continue
        isa = form[1] if isinstance(form[1], str) else ''
        insn = form[2] if isinstance(form[2], str) else '<unknown>'
        ops = {}
        if isinstance(form[4], list):
            for op in form[4]:
                if isinstance(op, list) and len(op) >= 4 and isinstance(op[0], str):
                    w = as_int(op[3])
                    if w is not None:
                        ops[op[0]] = w
        for body in form[6:]:
            check_expr(body, rel, insn, isa, ops, {}, errors)
    return errors


def main(argv=None):
    args = sys.argv[1:] if argv is None else argv
    root = Path(args[0]).resolve() if args else ROOT
    files = []
    for rel_dir in GEN_DIRS:
        files.extend(sorted(glob.glob(os.path.join(str(root), rel_dir, '*.lisp'))))
    if not files:
        print(f'check-x86-gen: no generated x86 Lisp files under {root}', file=sys.stderr)
        return 1
    errors = []
    for path in files:
        errors.extend(check_file(path, root))
    if errors:
        print('\n'.join(errors), file=sys.stderr)
        return 1
    return 0


if __name__ == '__main__':
    sys.exit(main())
