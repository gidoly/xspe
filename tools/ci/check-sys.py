#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Check the sys/ architecture boundary: keep GPU/CPU host backend specifics out of src/sys/.

Rules enforced across src/sys/:
  1. No new host-backend-named .lisp files outside LEGACY_BACKEND_FILES.
  2. No new CMake conditionals (if/elseif) testing XSPE_GPU or XSPE_HOST outside
     LEGACY_CMAKE_BRANCHES (declarative XSPE_MACHINE_GPUS, comments, and generic
     capability variables such as XSPE_GPU_HAS_RASTER are allowed).
  3. No new non-comment/non-string references to host-only graphics/compute API
     packages (isa.vk, isa.spirv, isa.dx12, isa.dxil, isa.mtl, isa.air, isa.i915,
     isa.amdgpu, isa.adreno, isa.cuda, isa.voodoo, hostisa.d3dkmt*, hostisa.gpu)
     outside LEGACY_BACKEND_FILES and LEGACY_HOST_API_FILES.
  4. No new hand-rolled *frame-done* frame loops in src/sys/*/loop.lisp outside
     LEGACY_FRAME_LOOP_FILES; use lib:run-until-frame-end (src/lib/sched.lisp)
     and declarative hooks (define-hook, src/core/hook.lisp).
  5. Monotonic shrinking: every entry in the legacy allowlists must still exist
     and still trigger the rule that exempted it; stale entries fail with a
     removal prompt.
"""
import argparse
import bisect
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

LEGACY_BACKEND_FILES = frozenset({
    'src/sys/ctr/gpuvk.lisp',
    'src/sys/gc/gpuvk.lisp',
    'src/sys/n64/showvd.lisp',
    'src/sys/nx/gpudx12.lisp',
    'src/sys/nx/gpuvk.lisp',
    'src/sys/ps3/presenta8.lisp',
    'src/sys/ps3/presenta8mem.lisp',
    'src/sys/ps3/presentam.lisp',
    'src/sys/ps3/presentdx12.lisp',
    'src/sys/ps3/presenti9.lisp',
    'src/sys/ps3/presentsw.lisp',
    'src/sys/ps3/presentswgrv.lisp',
    'src/sys/ps3/presentvd.lisp',
})

LEGACY_HOST_API_FILES = frozenset({
    'src/sys/n64/main.lisp',
    'src/sys/n64/rdram.lisp',
})

LEGACY_CMAKE_BRANCHES = frozenset({
    'src/sys/n64/machine.cmake',
    'src/sys/nx/files.cmake',
    'src/sys/ounce/files.cmake',  # still branches on XSPE_GPU for ../nx/gpudx12.lisp vs ../nx/gpuvk.lisp
    'src/sys/ps3/files.cmake',
})

LEGACY_FRAME_LOOP_FILES = frozenset()

BACKEND_STEM_RE = re.compile(
    r'(?:'
    r'(?:vk|dx12|dxil|spirv|spv|mtl|metal|i915|amdgpu|voodoo|adreno|d3dkmt|swgrv|grvx64)$'
    r'|^(?:vk|dx12|dxil|spirv|mtl|i915|amdgpu|voodoo|adreno|d3dkmt)[_-]'
    r'|^(?:present|show)(?:a8|a8mem|am|i9|sw|swgrv|vd)$'
    r')'
)

HOST_API_RE = re.compile(
    r'(?<![A-Za-z0-9_.*+-])(?::|\')?'
    r'(isa\.(?:vk|spirv|dx12|dxil|mtl|air|i915|amdgpu|adreno|cuda|voodoo)'
    r'|hostisa\.(?:d3dkmt(?:\.nv)?|gpu))'
    r'(?=[:\s()\'\`,]|$)',
    re.IGNORECASE,
)

CMAKE_IF_START_RE = re.compile(r'(?<![A-Za-z0-9_])(?:if|elseif)\s*\(', re.IGNORECASE)
CMAKE_GPU_HOST_RE = re.compile(r'\b(?:XSPE_GPU|XSPE_HOST)\b')

FRAME_DONE_RE = re.compile(r'(?<![A-Za-z0-9_.*+-])\*frame-done\*(?![A-Za-z0-9_.*+-])', re.IGNORECASE)
LISP_LOOP_RE = re.compile(r'\(\s*loop(?:\s|$|\()', re.IGNORECASE)
RUN_UNTIL_FRAME_END_RE = re.compile(
    r'(?<![A-Za-z0-9_.*+-])(?:lib:+)?run-until-frame-end(?![A-Za-z0-9_.*+-])',
    re.IGNORECASE,
)


class Failures:
    def __init__(self):
        self.items = []

    def add(self, path, line, text):
        self.items.append((str(path), line, text))

    def __bool__(self):
        return bool(self.items)

    def __len__(self):
        return len(self.items)

    def __iter__(self):
        return (f'{p}:{n}: {t}' if n else f'{p}: {t}' for p, n, t in self.items)


def in_order(paths):
    return sorted(paths, key=lambda p: p.parts)


def is_backend_lisp_stem(stem):
    return bool(BACKEND_STEM_RE.search(stem.lower()))


def _line_starts(text):
    starts = [0]
    for i, ch in enumerate(text):
        if ch == '\n':
            starts.append(i + 1)
    return starts


def _line_of(starts, offset):
    return bisect.bisect_right(starts, offset)


def strip_lisp_comments_and_strings(text):
    """Replace Lisp comments, strings, and character literals with spaces, preserving newlines."""
    out = []
    i = 0
    n = len(text)
    in_string = False
    block_depth = 0
    while i < n:
        ch = text[i]
        if block_depth > 0:
            if ch == '#' and i + 1 < n and text[i + 1] == '|':
                block_depth += 1
                out.extend((' ', ' '))
                i += 2
            elif ch == '|' and i + 1 < n and text[i + 1] == '#':
                block_depth -= 1
                out.extend((' ', ' '))
                i += 2
            else:
                out.append('\n' if ch == '\n' else ' ')
                i += 1
        elif in_string:
            if ch == '\\' and i + 1 < n:
                nxt = text[i + 1]
                out.append(' ')
                out.append('\n' if nxt == '\n' else ' ')
                i += 2
            elif ch == '"':
                in_string = False
                out.append(' ')
                i += 1
            else:
                out.append('\n' if ch == '\n' else ' ')
                i += 1
        else:
            if ch == '#' and i + 1 < n and text[i + 1] == '|':
                block_depth = 1
                out.extend((' ', ' '))
                i += 2
            elif ch == '#' and i + 1 < n and text[i + 1] == '\\':
                out.extend((' ', ' '))
                i += 2
                if i < n:
                    out.append('\n' if text[i] == '\n' else ' ')
                    i += 1
            elif ch == ';':
                while i < n and text[i] != '\n':
                    out.append(' ')
                    i += 1
            elif ch == '"':
                in_string = True
                out.append(' ')
                i += 1
            else:
                out.append(ch)
                i += 1
    return ''.join(out)


def find_lisp_host_api_refs(text):
    """Return [(line_no, pkg_name), ...] for non-comment/non-string host API package refs."""
    stripped = strip_lisp_comments_and_strings(text)
    starts = _line_starts(stripped)
    hits = []
    for m in HOST_API_RE.finditer(stripped):
        hits.append((_line_of(starts, m.start()), m.group(1).lower()))
    return hits


def find_handrolled_frame_loop(text):
    """Return line_no of the first (loop ...) if text hand-rolls a *frame-done* loop without run-until-frame-end."""
    stripped = strip_lisp_comments_and_strings(text)
    if RUN_UNTIL_FRAME_END_RE.search(stripped):
        return 0
    if not FRAME_DONE_RE.search(stripped):
        return 0
    m = LISP_LOOP_RE.search(stripped)
    if not m:
        return 0
    starts = _line_starts(stripped)
    return _line_of(starts, m.start())


def strip_cmake_comments(text):
    """Replace CMake # and #[[...]] comments outside double-quoted strings with spaces, preserving newlines."""
    out = []
    i = 0
    n = len(text)
    in_string = False
    while i < n:
        ch = text[i]
        if in_string:
            if ch == '\\' and i + 1 < n:
                nxt = text[i + 1]
                out.append(ch)
                out.append(nxt)
                i += 2
            else:
                if ch == '"':
                    in_string = False
                out.append(ch)
                i += 1
        else:
            if ch == '"':
                in_string = True
                out.append(ch)
                i += 1
            elif ch == '#':
                m = re.match(r'#\[(=*)\[', text[i:])
                if m:
                    close = ']' + m.group(1) + ']'
                    end = text.find(close, i + len(m.group(0)))
                    end = n if end < 0 else end + len(close)
                    while i < end:
                        out.append('\n' if text[i] == '\n' else ' ')
                        i += 1
                else:
                    while i < n and text[i] != '\n':
                        out.append(' ')
                        i += 1
            else:
                out.append(ch)
                i += 1
    return ''.join(out)


def find_cmake_gpu_host_branches(text):
    """Return [(line_no, var_name), ...] for if/elseif conditionals testing XSPE_GPU or XSPE_HOST."""
    stripped = strip_cmake_comments(text)
    starts = _line_starts(stripped)
    hits = []
    n = len(stripped)
    for m in CMAKE_IF_START_RE.finditer(stripped):
        i = m.end()
        depth = 1
        in_string = False
        while i < n and depth > 0:
            ch = stripped[i]
            if in_string:
                if ch == '\\' and i + 1 < n:
                    i += 2
                    continue
                if ch == '"':
                    in_string = False
            else:
                if ch == '"':
                    in_string = True
                elif ch == '(':
                    depth += 1
                elif ch == ')':
                    depth -= 1
            i += 1
        cond_start = m.end()
        cond_end = i - 1 if depth == 0 else n
        cond = stripped[cond_start:cond_end]
        for vm in CMAKE_GPU_HOST_RE.finditer(cond):
            hits.append((_line_of(starts, cond_start + vm.start()), vm.group(0)))
    return hits


def check(
    root,
    *,
    legacy_backend_files=LEGACY_BACKEND_FILES,
    legacy_host_api_files=LEGACY_HOST_API_FILES,
    legacy_cmake_branches=LEGACY_CMAKE_BRANCHES,
    legacy_frame_loop_files=LEGACY_FRAME_LOOP_FILES,
    check_stale=True,
):
    failures = Failures()
    sys_dir = root / 'src' / 'sys'
    if not sys_dir.is_dir():
        failures.add('src/sys', 0, 'directory does not exist')
        return failures

    for path in in_order(sys_dir.rglob('*.lisp')):
        rel = path.relative_to(root).as_posix()
        if is_backend_lisp_stem(path.stem) and rel not in legacy_backend_files:
            failures.add(
                rel,
                0,
                'host-backend-named .lisp file under src/sys/; place host lowering in src/isel/ '
                'or src/present/',
            )
        text = None
        if rel not in legacy_backend_files and rel not in legacy_host_api_files:
            text = path.read_text(encoding='utf-8', errors='replace')
            hits = find_lisp_host_api_refs(text)
            if hits:
                line, pkg = hits[0]
                failures.add(
                    rel,
                    line,
                    f'references host API package {pkg} inside src/sys/; keep host backend '
                    'specifics out of sys/',
                )
        if path.name == 'loop.lisp' and rel not in legacy_frame_loop_files:
            if text is None:
                text = path.read_text(encoding='utf-8', errors='replace')
            loop_line = find_handrolled_frame_loop(text)
            if loop_line:
                failures.add(
                    rel,
                    loop_line,
                    'hand-rolls a *frame-done* loop in src/sys/; use lib:run-until-frame-end '
                    '(src/lib/sched.lisp)',
                )

    for path in in_order(sys_dir.rglob('*.cmake')):
        rel = path.relative_to(root).as_posix()
        if rel not in legacy_cmake_branches:
            text = path.read_text(encoding='utf-8', errors='replace')
            hits = find_cmake_gpu_host_branches(text)
            if hits:
                line, var = hits[0]
                failures.add(
                    rel,
                    line,
                    f'branches on {var} inside src/sys/; declare capabilities instead of '
                    'host backend conditionals',
                )

    if check_stale:
        for rel in sorted(legacy_backend_files):
            path = root / rel
            if not path.is_file():
                failures.add(rel, 0, 'stale LEGACY_BACKEND_FILES entry (file removed; drop from allowlist)')
            elif not is_backend_lisp_stem(path.stem):
                failures.add(rel, 0, 'stale LEGACY_BACKEND_FILES entry (filename no longer triggers guard; drop from allowlist)')

        for rel in sorted(legacy_host_api_files):
            path = root / rel
            if not path.is_file():
                failures.add(rel, 0, 'stale LEGACY_HOST_API_FILES entry (file removed; drop from allowlist)')
            else:
                text = path.read_text(encoding='utf-8', errors='replace')
                if not find_lisp_host_api_refs(text):
                    failures.add(rel, 0, 'stale LEGACY_HOST_API_FILES entry (no host API reference remains; drop from allowlist)')

        for rel in sorted(legacy_cmake_branches):
            path = root / rel
            if not path.is_file():
                failures.add(rel, 0, 'stale LEGACY_CMAKE_BRANCHES entry (file removed; drop from allowlist)')
            else:
                text = path.read_text(encoding='utf-8', errors='replace')
                if not find_cmake_gpu_host_branches(text):
                    failures.add(rel, 0, 'stale LEGACY_CMAKE_BRANCHES entry (no XSPE_GPU/XSPE_HOST branch remains; drop from allowlist)')

        for rel in sorted(legacy_frame_loop_files):
            path = root / rel
            if not path.is_file():
                failures.add(rel, 0, 'stale LEGACY_FRAME_LOOP_FILES entry (file removed; drop from allowlist)')
            else:
                text = path.read_text(encoding='utf-8', errors='replace')
                if not find_handrolled_frame_loop(text):
                    failures.add(rel, 0, 'stale LEGACY_FRAME_LOOP_FILES entry (uses run-until-frame-end or no longer hand-rolls *frame-done* loop; drop from allowlist)')

    return failures


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n\n')[0])
    ap.add_argument('--root', type=Path, default=ROOT, help="the checkout (default: this script's)")
    ap.add_argument('--no-stale', action='store_true', help='skip stale-allowlist checks (for partial test trees)')
    args = ap.parse_args()
    failures = check(args.root.resolve(), check_stale=not args.no_stale)
    for line in failures:
        print(line)
    if failures:
        print(f'{len(failures)} failures', file=sys.stderr)
        return 1
    return 0


if __name__ == '__main__':
    sys.exit(main())
