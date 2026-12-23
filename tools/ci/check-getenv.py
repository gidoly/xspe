#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-getenv.py - xspe's own code reads no environment variable (CLAUDE.md, "No getenv").

A setting is an option on a command line: ctil's (--workers, --set NAME=VALUE, docs/ctil.md "Usage"), the
binary's (define-options, docs/run.md) or a CMake cache variable (-D). An environment variable is state that no
command line shows, so a run cannot be repeated from what it says. This check finds each read of one:

  C, C++, Objective-C  getenv, secure_getenv, _wgetenv, getenv_s, _dupenv_s, GetEnvironmentVariable(A|W),
                       CTIL_ENV("NAME") (a resolute's KIT_NAME)
  Lisp                 %getenv, ext:getenv, si:getenv, sb-ext:posix-getenv
  CMake                $ENV{NAME}, DEFINED ENV{NAME}
  Python               os.environ[...], os.environ.get(...), os.getenv(...)
  PowerShell           $env:NAME

A read is allowed when its name is one of the platform's (ALLOWED: where the user's files are, the display the
session has and its X authority file, whether the session is a remote one (SSH_TTY), the search path, MS-DOS's sound
cards) or one a host program owns and that xspe reads to talk to it (the Vulkan loader's VK_DRIVER_FILES, SDL's
SDL_VIDEODRIVER, Metal's validation and capture switches, make's MAKEFLAGS, where its jobserver is). Every other read
is refused.

A read names its variable where it is made: a string literal, or in C CTIL_ENV("NAME") or CTIL_ENV_PREFIX "NAME"
(a resolute's KIT_NAME). A read of any other argument (a variable, a name built at run time) is refused whatever
getenv-left.txt allows, for it hides the name from this check; so is a function that hands its own parameter to a
read (a wrapper: each of its callers reads a name no line shows). C's comments and string literals are no reads.

Files that implement a getenv instead of calling one are not read (NOT_READS: the guest's C runtime of the Win32
HLE, which reads the guest's environment block; xcc's libc and its tests; the vendored CPM), nor are the functions
that implement one inside a file (IMPLEMENTS: a bitcode program's own environment, cmk's $ENV{NAME}). Nor are the
programs that are not xspe's but stand in for another's: a Win9x guest's test program (w9xtest.c), and the ASIO
tests' driver (asiostub.c), a vendor's driver as the ASIO host loads it, a DLL that takes no arguments.

What is left to remove (tools/ci/getenv-left.txt, "PATH COUNT" a line) is a ratchet: a file may have as many
reads as its line says, a file with no line none. A count that falls must fall in the file too (--update).

  check-getenv.py [ROOT]          check the tree (git ls-files); exit 1 with each read refused
  check-getenv.py --update [ROOT] write getenv-left.txt from the tree as it is (after a removal)
  check-getenv.py --hook          a PreToolUse hook: refuse an Edit or Write whose new text reads one
"""

import bisect
import json
import os
import re
import subprocess
import sys

ALLOWED = re.compile(
    r'^(HOME|USERPROFILE|HOMEDRIVE|HOMEPATH|APPDATA|LOCALAPPDATA|PROGRAMDATA|PROGRAMFILES|SYSTEMROOT|WINDIR|'
    r'TMPDIR|TEMP|TMP|PATH|PATHEXT|SHELL|USER|USERNAME|LOGNAME|LANG|LC_[A-Z]+|TERM|'
    r'XDG_[A-Z_]+|DISPLAY|WAYLAND_DISPLAY|WAYLAND_SOCKET|XAUTHORITY|SSH_TTY|'
    r'VK_DRIVER_FILES|VK_ICD_FILENAMES|VK_LAYER_PATH|VK_ADD_LAYER_PATH|VULKAN_SDK|'
    r'MTL_DEBUG_LAYER|MTL_DEBUG_LAYER_[A-Z_]+|MTL_SHADER_VALIDATION|MTL_CAPTURE_ENABLED|'
    r'SDL_ORIENTATIONS|SDL_VIDEODRIVER|BLASTER|ULTRASND|'
    r'CCACHE_DIR|CPM_SOURCE_CACHE|CPM_DONT_UPDATE_MODULE_PATH|CMAKE_BUILD_PARALLEL_LEVEL|MAKEFLAGS|'
    r'CLAUDE_PROJECT_DIR)$'
)

NOT_READS = re.compile(
    r'^(src/os/win32/dll/|tools/xcc/libc/|tests/xcc/|tests/win32/w9xtest\.c$|tests/audio/asiostub\.c$|cmake/cpmutil/|'
    r'src/os/orbis/gen/nids\.lisp$|tools/ci/check-getenv\.py$|tools/ci/test-check-getenv\.py$)'
)

# functions that implement a getenv for what they run, by file and name: their reads are the program's, not xspe's
IMPLEMENTS = {
    ('tools/ctil/resolute/unix/unix.c', 'host_cbc_sys'): 'a bitcode program\'s getenv (src/isa/cbc/sys.lisp, env)',
    ('tools/ctil/resolute/win32/win32.c', 'host_cbc_sys'): 'a bitcode program\'s getenv (src/isa/cbc/sys.lisp, env)',
    ('tools/ctil/resolute/dos/dos.c', 'host_cbc_sys'): 'a bitcode program\'s getenv (src/isa/cbc/sys.lisp, env)',
    ('tools/gui/cmk.c', 'expand_ref'): 'CMake\'s $ENV{NAME} in the scripts cmk runs',
    ('tools/gui/cmk.c', 'c_prim'): 'CMake\'s if(DEFINED ENV{NAME}) in the scripts cmk runs',
    ('tools/gui/win/winport.c', 'setenv'): 'POSIX setenv on Windows: whether NAME is set already',
}

LEFT = 'tools/ci/getenv-left.txt'

C_EXT = ('.c', '.h', '.cc', '.cpp', '.m', '.mm')

# a call of the getenv family (dos_getenv: the dos resolute's, the DOS environment's); its name is the argument
# NAME_ARG says (the first, else the last), the rest is C_ARGS'
C_CALL = re.compile(r'\b(secure_getenv|getenv|_wgetenv|getenv_s|_dupenv_s|_wdupenv_s|GetEnvironmentVariable[AW]?|'
                    r'dos_getenv)\s*\(')
NAME_LAST = ('getenv_s', '_dupenv_s', '_wdupenv_s')
C_ENV = re.compile(r'CTIL_ENV\s*\(\s*"(\w+)"\s*\)$')
C_ENV_PREFIX = re.compile(r'CTIL_ENV_PREFIX\s*"(\w+)"$')
# a comment, or a string or character literal
C_TOKEN = re.compile(r'/\*.*?(?:\*/|$)|//[^\n]*|"(?:\\.|[^"\\\n])*"?|\'(?:\\.|[^\'\\\n])*\'?', re.S)
# a function's head: NAME (or CTIL_N(NAME)) and its parameters, at the end of the text before its body
C_HEAD = re.compile(r'(?:CTIL_N\s*\(\s*(\w+)\s*\)|(\w+))\s*\(([^()]*(?:\([^()]*\)[^()]*)*)\)\s*$')
C_CALLER = ('return', 'else', 'do', 'case')
LISP_READ = re.compile(r'\((%getenv|ext:getenv|si:getenv|sb-ext:posix-getenv)\s+([^)\s]*)')
CMAKE_READ = re.compile(r'\$ENV\{(\w*)\}|DEFINED\s+ENV\{(\w*)\}')
PY_READ = re.compile(r'\bos\.(?:environ\s*\[|environ\.get\s*\(|getenv\s*\()\s*([^,\])]*)')
PS_READ = re.compile(r'\$env:(\w+)', re.I)


def literal(arg):
    """the name a read's argument spells, or None when it is not a literal"""
    m = re.match(r'\s*(?:L)?["\']([^"\']*)["\']\s*$', arg)
    return m.group(1) if m else None


def c_lex(text):
    """(CODE, LITS): TEXT with each comment blanked, its newlines kept (so offsets and lines stay), and the
    [start, end) spans of its string and character literals"""
    out, lits, at = [], [], 0
    for m in C_TOKEN.finditer(text):
        out.append(text[at:m.start()])
        if m.group(0)[0] == '/':
            out.append(re.sub(r'[^\n]', ' ', m.group(0)))
        else:
            out.append(m.group(0))
            lits.append((m.start(), m.end()))
        at = m.end()
    out.append(text[at:])
    return ''.join(out), lits


def in_spans(pos, spans, starts):
    i = bisect.bisect_right(starts, pos) - 1
    return i >= 0 and spans[i][0] <= pos < spans[i][1]


def c_blank_literals(code, lits):
    """CODE with each literal's characters blanked: brackets in it are no brackets"""
    out, at = [], 0
    for a, b in lits:
        out.append(code[at:a])
        out.append(' ' * (b - a))
        at = b
    out.append(code[at:])
    return ''.join(out)


def c_close(bare, at):
    """the offset of the bracket that closes the one at AT in BARE (literals blanked), or len(BARE)"""
    depth = 0
    for i in range(at, len(bare)):
        c = bare[i]
        if c in '([{':
            depth += 1
        elif c in ')]}':
            depth -= 1
            if depth == 0:
                return i
    return len(bare)


def c_split(args):
    """ARGS split at its top-level commas"""
    parts, depth, cur = [], 0, ''
    for c in args:
        if c in '([{':
            depth += 1
        elif c in ')]}':
            depth -= 1
        if c == ',' and depth == 0:
            parts.append(cur)
            cur = ''
        else:
            cur += c
    parts.append(cur)
    return parts


def c_functions(bare):
    """[(start, end, name, params)] of the function bodies in BARE (literals blanked): the braces at the top level
    whose head is NAME(PARAMS)"""
    funcs, depth, head_from = [], 0, 0
    i, n = 0, len(bare)
    while i < n:
        c = bare[i]
        if c == '#' and (i == 0 or bare[bare.rfind('\n', 0, i) + 1:i].strip() == ''):
            j = i
            while True:  # a preprocessor line, its continuations too
                j = bare.find('\n', j)
                if j < 0 or bare[j - 1] != '\\':
                    break
                j += 1
            i = n if j < 0 else j
            if depth == 0:
                head_from = i
            continue
        if c == '{':
            if depth == 0:
                m = C_HEAD.search(bare[head_from:i])
                end = c_close(bare, i)
                if m:
                    params = []
                    for p in c_split(m.group(3)):
                        w = re.findall(r'\w+', re.sub(r'\[[^\]]*\]', '', p))
                        if w and w != ['void']:
                            params.append(w[-1])
                    funcs.append((i, end, m.group(1) or m.group(2), params))
                i = end + 1
                head_from = i
                continue
            depth += 1
        elif c == '}':
            depth -= 1
        elif c == ';' and depth == 0:
            head_from = i + 1
        i += 1
    return funcs


def c_reads(path, text):
    """[(offset, name or None, how, why)] of the getenv-family calls in TEXT, the C file at PATH. WHY is None for a
    read whose name is spelt, else what hides it"""
    if not re.search(r'getenv|GetEnvironmentVariable', text):
        return []
    code, lits = c_lex(text)
    starts = [a for a, _ in lits]
    bare = c_blank_literals(code, lits)
    funcs = None
    found = []
    for m in C_CALL.finditer(code):
        if in_spans(m.start(), lits, starts):
            continue
        before = code[:m.start()].rstrip()
        prev = re.search(r'(\w+)$', before)
        if before.endswith('*') or (prev and prev.group(1) not in C_CALLER):
            continue  # a declaration or the definition: char *getenv(const char *name)
        close = c_close(bare, m.end() - 1)
        args = c_split(code[m.end():close])
        arg = ' '.join((args[-1] if m.group(1) in NAME_LAST else args[0]).split())
        if funcs is None:
            funcs = c_functions(bare)
        func = next((f for f in funcs if f[0] < m.start() < f[1]), None)
        if func and (path, func[2]) in IMPLEMENTS:
            continue
        name = literal(arg)
        if name is None:
            e = C_ENV.match(arg) or C_ENV_PREFIX.match(arg)
            name = 'KIT_' + e.group(1) if e else None
        why = None
        if name is None:
            if func and arg in func[3]:
                why = f'the function {func[2]} hands its parameter {arg} to it, so no caller\'s name shows'
            else:
                why = f'its argument, {arg or "nothing"}, is no literal nor CTIL_ENV("NAME")'
        found.append((m.start(), name, m.group(1), why))
    return found


def reads(path, text):
    """[(line, name or None, how, why)] of each environment read in TEXT, the file at PATH: WHY, when it is not
    None, says why its name is hidden (refused whatever getenv-left.txt allows)"""
    found = []

    def add(pos, name, how, why=None):
        found.append((text.count('\n', 0, pos) + 1, name, how, why))

    def param_of(arg, pos, head):
        """the function whose parameter ARG is, of the HEAD forms before POS, or None"""
        last = None
        for m in head.finditer(text, 0, pos):
            last = m
        if last and re.fullmatch(r'\w[\w-]*', arg.strip()) and arg.strip() in re.findall(r'[\w-]+', last.group(2)):
            return last.group(1)
        return None

    def hidden(arg, pos, head):
        f = param_of(arg, pos, head) if head else None
        if f:
            return f'the function {f} hands its parameter {arg.strip()} to it, so no caller\'s name shows'
        return f'its argument, {arg.strip() or "nothing"}, is no literal'

    if path.endswith(C_EXT):
        for pos, name, how, why in c_reads(path, text):
            add(pos, name, how, why)
    elif path.endswith('.lisp'):
        code = re.sub(r';[^\n]*', lambda m: ' ' * len(m.group(0)), text)
        head = re.compile(r'\((?:defun|defmacro)\s+([^\s()]+)\s*\(([^)]*)\)')
        for m in LISP_READ.finditer(code):
            name = literal(m.group(2))
            add(m.start(), name, m.group(1), None if name else hidden(m.group(2), m.start(), head))
    elif path.endswith('.cmake') or os.path.basename(path) == 'CMakeLists.txt':
        code = re.sub(r'(?m)^\s*#[^\n]*', '', text)
        for m in CMAKE_READ.finditer(code):
            name = m.group(1) or m.group(2) or None
            add(m.start(), name, '$ENV', None if name else 'its name is empty or built')
    elif path.endswith('.py'):
        head = re.compile(r'(?m)^[ \t]*def\s+(\w+)\s*\(([^)]*)\)')
        for m in PY_READ.finditer(text):
            name = literal(m.group(1))
            add(m.start(), name, 'os.environ', None if name else hidden(m.group(1), m.start(), head))
    elif path.endswith('.ps1'):
        for m in PS_READ.finditer(text):
            add(m.start(), m.group(1).upper(), '$env:')
    return found


def refused(path, text):
    """[(line, name, how, why)] of the reads in TEXT, the file at PATH, that are not the platform's"""
    if NOT_READS.match(path):
        return []
    return [r for r in reads(path, text) if not (r[1] and ALLOWED.match(r[1]))]


def tracked(root):
    out = subprocess.run(['git', '-C', root, 'ls-files', '-z'], capture_output=True, check=True).stdout
    return [p for p in out.decode().split('\0') if p]


def scan(root):
    """{path: [(line, name, how, why)]} of the reads refused in the tree"""
    result = {}
    for path in tracked(root):
        if not (path.endswith(C_EXT + ('.lisp', '.cmake', '.py', '.ps1')) or os.path.basename(path) == 'CMakeLists.txt'):
            continue
        try:
            with open(os.path.join(root, path), encoding='utf-8', errors='replace') as f:
                text = f.read()
        except OSError:
            continue
        r = refused(path, text)
        if r:
            result[path] = r
    return result


def read_left(root):
    left = {}
    p = os.path.join(root, LEFT)
    if os.path.exists(p):
        for line in open(p, encoding='utf-8'):
            line = line.split('#', 1)[0].strip()
            if line:
                path, n = line.rsplit(None, 1)
                left[path] = int(n)
    return left


def write_left(root, found):
    with open(os.path.join(root, LEFT), 'w', encoding='utf-8') as f:
        f.write('# The environment reads left to remove (tools/ci/check-getenv.py): PATH COUNT a line.\n'
                '# A count may only fall. Remove the reads, then run tools/ci/check-getenv.py --update.\n')
        for path in sorted(found):
            n = len(counted(found[path]))
            if n:
                f.write(f'{path} {n}\n')


def counted(rs):
    """the reads of RS that getenv-left.txt counts: those whose name is spelt"""
    return [r for r in rs if r[3] is None]


def hidden(rs):
    """the reads of RS whose name is hidden: refused whatever getenv-left.txt says"""
    return [r for r in rs if r[3] is not None]


def describe(path, line, name, how, why=None):
    if why:
        return f'{path}:{line}: {how} reads a name it does not spell: {why} (CLAUDE.md, "No getenv")'
    return f'{path}:{line}: {how} reads {name}: give it as an option (CLAUDE.md, "No getenv")'


def check(root):
    found, left, bad = scan(root), read_left(root), []
    for path in sorted(set(found) | set(left)):
        rs = found.get(path, [])
        bad += [describe(path, *r) for r in hidden(rs)]
        n, allowed = len(counted(rs)), left.get(path, 0)
        if n > allowed:
            bad += [describe(path, *r) for r in counted(rs)]
            if allowed:
                bad.append(f'{path}: {n} reads, {LEFT} allows {allowed}')
        elif n < allowed:
            bad.append(f'{path}: {n} reads, {LEFT} says {allowed}: run tools/ci/check-getenv.py --update')
    for b in bad:
        print(b)
    print(f'check-getenv: {sum(len(counted(v)) for v in found.values())} reads left in '
          f'{sum(1 for v in found.values() if counted(v))} files'
          f'{"" if not bad else ", " + str(len(bad)) + " problems"}')
    return 1 if bad else 0


def hook():
    """refuse an Edit, MultiEdit or Write whose new text reads an environment variable"""
    call = json.load(sys.stdin)
    params = call.get('tool_input', {})
    path = params.get('file_path') or ''
    project = os.environ.get('CLAUDE_PROJECT_DIR', os.getcwd()).rstrip('/') + '/'
    if not path.startswith(project):
        return 0
    rel = path[len(project):]
    tool = call.get('tool_name', '')
    if tool == 'Write':
        new = [params.get('content', '')]
    elif tool == 'Edit':
        new = [params.get('new_string', '')]
    elif tool == 'MultiEdit':
        new = [e.get('new_string', '') for e in params.get('edits', [])]
    else:
        return 0
    old = params.get('old_string', '') if tool == 'Edit' else ''
    before = refused(rel, old)
    after = [r for text in new for r in refused(rel, text)]
    if len(after) > len(before) or len(hidden(after)) > len(hidden(before)):
        for r in after:
            print(describe(rel, *r), file=sys.stderr)
        print('xspe reads no environment variable except the platform\'s (HOME, XDG_*, ...): make it an option '
              '(ctil --set, define-options, a CMake -D). tools/ci/check-getenv.py', file=sys.stderr)
        return 2
    return 0


def main(argv):
    if argv[1:2] == ['--hook']:
        return hook()
    update = argv[1:2] == ['--update']
    args = argv[2:] if update else argv[1:]
    root = args[0] if args else subprocess.run(['git', 'rev-parse', '--show-toplevel'], capture_output=True,
                                               text=True, check=True).stdout.strip()
    if update:
        found, left = scan(root), read_left(root)
        rise = [p for p in found if len(counted(found[p])) > left.get(p, 0)]
        if os.path.exists(os.path.join(root, LEFT)) and rise:
            for p in rise:
                for r in counted(found[p]):
                    print(describe(p, *r))
            print(f'check-getenv: --update lowers counts only; {len(rise)} files read more than {LEFT} allows')
            return 1
        write_left(root, found)
        return check(root)
    return check(root)


if __name__ == '__main__':
    sys.exit(main(sys.argv))
