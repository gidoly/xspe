# SPDX-License-Identifier: GPL-3.0-or-later
"""osgen's GNU Hurd system: the Mach traps, the MIG routines of the interface definitions (.defs) and glibc's
constants, as src/os/hurd/gen/*.lisp. osgen.py runs it (SYSTEMS['hurd']).

The .defs reader takes the subsystem's base, each routine's position (skip counts) and each argument's type, and
gives for each message field the type code, the size of an element in bits and the number of elements that MIG's
stubs write on a 64-bit machine. The files go through the C preprocessor first, as MIG's build does (gcc -E)."""

import pathlib
import re
import subprocess
import tempfile

# where each pinned file is for #include, by repository path
PLACE = [('gnumach/include/', ''), ('gnumach/i386/include/mach/i386/', 'mach/machine/'),
         ('hurd/hurd/', 'hurd/'), ('glibc/bits/', 'bits/')]

MIG_FILES = {
    'mach': 'gnumach/include/mach/mach.defs',
    'mach_port': 'gnumach/include/mach/mach_port.defs',
    'mach_host': 'gnumach/include/mach/mach_host.defs',
    'io': 'hurd/hurd/io.defs',
    'fs': 'hurd/hurd/fs.defs',
    'process': 'hurd/hurd/process.defs',
    'auth': 'hurd/hurd/auth.defs',
    'socket': 'hurd/hurd/socket.defs',
    'msg': 'hurd/hurd/msg.defs',
}
INCLUDED = ['gnumach/include/mach/std_types.defs', 'gnumach/include/mach/mach_types.defs',
            'gnumach/i386/include/mach/i386/machine_types.defs', 'gnumach/include/device/device_types.defs',
            'hurd/hurd/hurd_types.defs', 'glibc/bits/utsname.h']
TRAPS = 'gnumach/include/mach/syscall_sw.h'
MSG_HEADERS = ['gnumach/include/mach/message.h', 'gnumach/include/mach/kern_return.h',
               'gnumach/include/mach/mig_errors.h']
ERRNO = 'glibc/sysdeps/mach/hurd/bits/errno.h'
FCNTL = 'glibc/sysdeps/mach/hurd/bits/fcntl.h'

# MIG's built-in types: (msgt_name as sent, msgt_name as received, bits of an element)
BUILTIN = {
    'BOOLEAN': (0, 0, 32), 'INTEGER_16': (1, 1, 16), 'INTEGER_32': (2, 2, 32), 'CHAR': (8, 8, 8),
    'BYTE': (9, 9, 8), 'INTEGER_8': (9, 9, 8), 'REAL': (10, 10, 32), 'INTEGER_64': (11, 11, 64),
    'STRING_C': (12, 12, 8), 'STRING': (12, 12, 8), 'PORT_NAME': (15, 15, 32),
    # a right in a message: what the sender names, what the receiver gets; an inline name is 64 bits
    'MOVE_RECEIVE': (16, 16, 64), 'MOVE_SEND': (17, 17, 64), 'MOVE_SEND_ONCE': (18, 18, 64),
    'COPY_SEND': (19, 17, 64), 'MAKE_SEND': (20, 17, 64), 'MAKE_SEND_ONCE': (21, 18, 64),
    # the sender chooses how it gives these: MIG's stubs write the caller's type name (polymorphic)
    'PORT_RECEIVE': (None, 16, 64), 'PORT_SEND': (None, 17, 64), 'PORT_SEND_ONCE': (None, 18, 64),
}
INLINE_BYTES = 2048  # MIG sends at most this much of an unbounded array inline
# arguments that are not fields of the message
NOT_SENT = {'requestport', 'replyport', 'sreplyport', 'ureplyport', 'waittime', 'msgoption', 'msgseqno',
            'msgsenderport'}
DIRECTIONS = {'in', 'out', 'inout'} | NOT_SENT

TOKEN = re.compile(r'<[^<>\s]*>|"[^"]*"|[A-Za-z_]\w*|0[xX][0-9a-fA-F]+|\d+|.', re.S)


class Type:
    def __init__(self, codes, bits, count, align, var=False, most=None, ool=False):
        self.codes, self.bits, self.count, self.align = codes, bits, count, align
        self.var, self.most, self.ool = var, most, ool

    def bytes(self):
        return self.count * self.bits // 8


def tokens(text):
    return [t for t in TOKEN.findall(text) if not t.isspace()]


def statements(toks):
    """the statements of a .defs file: a ';' outside every bracket ends one"""
    depth, at = 0, []
    for t in toks:
        if t in '([{':
            depth += 1
        elif t in ')]}':
            depth -= 1
        if t == ';' and depth == 0:
            if at:
                yield at
            at = []
        else:
            at.append(t)
    if at:
        raise SystemExit('osgen: .defs: a statement with no ";": %s' % ' '.join(at[:8]))


def number(toks):
    expr = ' '.join(toks)
    if not re.fullmatch(r'[0-9 ()*+]+', expr):
        raise SystemExit('osgen: .defs: "%s" is not a size' % expr)
    return eval(expr, {'__builtins__': {}})


def closing(toks, i):
    """the index of the bracket that closes toks[i]"""
    depth = 0
    for j in range(i, len(toks)):
        if toks[j] in '([{':
            depth += 1
        elif toks[j] in ')]}':
            depth -= 1
            if depth == 0:
                return j
    raise SystemExit('osgen: .defs: unbalanced %s' % ' '.join(toks[i:i + 8]))


def align_to(n, a):
    return (n + a - 1) // a * a


def parse_type(toks, types):
    """(type, tokens used). Annotations after the type (ctype:, intran: ...) are not the wire's and are left"""
    if toks[0] == '^':  # always out of line: the message holds the data's address
        t, used = parse_type(toks[1:], types)
        # a right out of line is a 32-bit name in the sender's memory
        bits = 32 if t.bits == 64 and t.codes and t.codes[1] in (16, 17, 18) else t.bits
        return Type(t.codes, bits, t.count, t.align, t.var, t.most, True), used + 1
    i = 0
    head = toks[i]
    if head in ('array', 'c_string', 'struct') and toks[i + 1] == '[':
        close = closing(toks, i + 1)
        size = toks[i + 2:close]
        var, most = False, None
        if head != 'struct' and (not size or size[0] == '*'):
            var, most = True, number(size[2:]) if size else None
        count = most if var else number(size)
        if head == 'c_string':
            return Type(BUILTIN['STRING_C'], 8, count, 1, var, most), close + 1
        element, used = parse_type(toks[close + 2:], types)
        if element.var:
            raise SystemExit('osgen: .defs: an array of variable arrays is not read')
        if var:
            most = most if most is not None else INLINE_BYTES // element.bytes()
            return Type(element.codes, element.bits, element.count, element.align, True, most), close + 2 + used
        return Type(element.codes, element.bits, element.count * count, element.align), close + 2 + used
    if head == 'struct' and toks[i + 1] == '{':
        close = closing(toks, i + 1)
        size, align = 0, 1
        for field in statements(toks[i + 2:close]):
            t = types[field[0]]
            size = align_to(size, t.align) + t.bytes()
            align = max(align, t.align)
        size = align_to(size, align)
        code = {1: 'BYTE', 2: 'INTEGER_16', 4: 'INTEGER_32', 8: 'INTEGER_64'}[align]
        return Type(BUILTIN[code], align * 8, size // align, align), close + 1
    if head == '(':
        close = closing(toks, i)
        name = toks[i + 1][len('MACH_MSG_TYPE_'):]
        sent, got, _ = BUILTIN[name]
        bits = number(toks[i + 3:close])
        return Type((sent, got), bits, 1, bits // 8), close + 1
    if head.startswith('MACH_MSG_TYPE_'):
        name = head[len('MACH_MSG_TYPE_'):]
        if name == 'POLYMORPHIC':
            return Type(None, 64, 1, 8), i + 1
        sent, got, bits = BUILTIN[name]
        i += 1
        while i < len(toks) and toks[i] == '|':
            i += 2
        return Type((sent, got), bits, 1, bits // 8), i
    if head == 'polymorphic':
        return Type(None, 64, 1, 8), i + 1
    if head not in types:
        raise SystemExit('osgen: .defs: no type %s' % head)
    return types[head], i + 1


def field(name, t, out):
    code = None if t.codes is None else t.codes[1 if out else 0]
    code = ':poly' if code is None else code
    count = ':ool' if t.ool else ':var %d' % (t.most * t.count) if t.var else '%d' % t.count
    return '("%s" %s %d %s)' % (name, code, t.bits, count)


def routines(text):
    """(subsystem, base, [(name, id, simple, in fields, out fields)]) of a preprocessed .defs file"""
    # the C types that MIG declares itself (mig's type.c, init_type), for a 64-bit target
    types = {n: Type((c, c), b, 1, b // 8)
             for n, c, b in (('char', 8, 8), ('short', 1, 16), ('int', 2, 32), ('int64', 11, 64),
                             ('uintptr_t', 11, 64), ('intptr_t', 11, 64))}
    base, name, position, out = None, None, 0, []
    for st in statements(tokens(text)):
        word = st[0]
        if word == 'subsystem':
            name, base = st[-2], int(st[-1])
        elif word == 'type':
            types[st[1]] = parse_type(st[3:], types)[0]
        elif word == 'skip':
            position += 1
        elif word in ('routine', 'simpleroutine'):
            routine, open_ = st[1], 2
            args = st[open_ + 1:closing(st, open_)]
            sent, got, first = [], [], True
            for arg in statements(args + [';']):
                direction = 'in'
                if arg[0] in DIRECTIONS:
                    direction, arg = arg[0], arg[1:]
                elif first:
                    direction = 'requestport'
                first = False
                if direction in NOT_SENT:
                    continue
                spec = arg[2:]
                if spec[1:2] == ['=']:  # the argument says its type itself: name : type = spec
                    spec = spec[2:]
                t = parse_type(spec, types)[0]
                if direction in ('in', 'inout'):
                    sent.append(field(arg[0], t, False))
                if direction in ('out', 'inout'):
                    got.append(field(arg[0], t, True))
                    if 'CountInOut' in arg:  # the request says how much room the caller has
                        sent.append('("%sCnt" 2 32 1)' % arg[0])
            out.append((routine, base + position, word == 'simpleroutine', sent, got))
            position += 1
        elif word not in ('import', 'uimport', 'simport', 'dimport', 'iimport', 'serverprefix', 'userprefix',
                          'serverdemux', 'rcsid', 'error', 'serverpreterm'):
            raise SystemExit('osgen: .defs: %s is not read' % ' '.join(st[:4]))
    if base is None:
        raise SystemExit('osgen: .defs: no subsystem')
    return name, base, out


def preprocess(src, path):
    with tempfile.TemporaryDirectory() as tmp:
        tmp = pathlib.Path(tmp)
        for f in INCLUDED + list(MIG_FILES.values()):
            for prefix, under in PLACE:
                if f.startswith(prefix):
                    at = tmp / under / f[len(prefix):]
                    at.parent.mkdir(parents=True, exist_ok=True)
                    at.write_text(src(f))
                    if f == path:
                        root = at
        r = subprocess.run(['gcc', '-E', '-P', '-x', 'c', '-undef', '-nostdinc', '-D__x86_64__', '-D__LP64__',
                            '-I', str(tmp), str(root)], capture_output=True, text=True)
        if r.returncode:
            raise SystemExit('osgen: %s: %s' % (path, r.stderr))
        return r.stdout


def notice(src, inputs):
    """the inputs' copyright, licence and permission comments, whole, one time each"""
    blocks = []
    for path in inputs:
        for block in re.findall(r'/\*(.*?)\*/', src(path), re.S):
            if 'Copyright' in block:
                lines = [re.sub(r'^\s*\*(?!/) ?', '', line).rstrip() for line in block.strip('\n').splitlines()]
                if lines not in blocks:
                    blocks.append(lines)
                break
    out = ';;;; Inputs under GPL-2.0-or-later (the Hurd), LGPL-2.1-or-later (glibc) and Mach\'s permissive licence.\n'
    out += ';;;; Their copyright and licence notices:\n;;;;\n'
    for lines in blocks:
        out += ''.join((';;;;   %s' % line.strip()).rstrip() + '\n' for line in lines) + ';;;;\n'
    return out


def rpc_file(src):
    text = '\n(in-package :os.hurd)\n'
    for _, path in MIG_FILES.items():
        subsystem, base, found = routines(preprocess(src, path))
        text += '\n(define-mig-subsystem "%s" %d)\n' % (subsystem, base)
        for name, msg_id, simple, sent, got in found:
            text += '(define-mig-routine "%s" "%s" %d%s\n  :in (%s)\n  :out (%s))\n' % (
                subsystem, name, msg_id, ' :simple t' if simple else '', ' '.join(sent), ' '.join(got))
    return text


def trap_file(src):
    found = re.findall(r'^kernel_trap\((\w+),\s*-(\d+),\s*(\d+)\)', src(TRAPS), re.M)
    text = '\n(in-package :os.hurd)\n\n(define-mach-traps'
    for name, n, argc in sorted(found, key=lambda t: int(t[1])):
        text += '\n  (%s "%s" %s)' % (n, name, argc)
    return text + ')\n\n(in-package :os.unix)\n'


def defines(text, want):
    """(name, value) of each #define of a plain number whose name matches WANT, in the file's order"""
    out = []
    for name, value in re.findall(r'^#[ \t]*define[ \t]+(\w+)[ \t]+\(?(-?(?:0x[0-9a-fA-F]+|\d+))\)?[ \t]*(?:/\*.*)?$',
                                  text, re.M):
        if re.match(want, name):
            out.append((name, int(value, 0)))
    return out


def tables(src, constants):
    """[(file, numbering, body, constant groups, inputs)]; CONSTANTS is osgen's reader of #define groups"""
    groups = constants([src(ERRNO), src(FCNTL)])
    messages = ''.join(src(h) for h in MSG_HEADERS)
    consts = {
        'errno': groups['errno'],
        'open': groups['open'],
        'msg': defines(messages, r'MACH_(SEND|RCV|MSG)_|MACH_MSGH_BITS_COMPLEX$'),
        'kern': defines(messages, r'KERN_|MIG_'),
    }
    yield ('traps', None, trap_file, {}, [TRAPS])
    yield ('consts', 'hurd', lambda src: '\n(os.unix:define-unix-numbers hurd)\n', consts,
           MSG_HEADERS + [ERRNO, FCNTL])
    yield ('rpc', None, rpc_file, {}, list(MIG_FILES.values()) + INCLUDED)
