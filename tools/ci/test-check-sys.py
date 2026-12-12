#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/ci/check-sys.py on synthetic trees (test ci_check_sys): passes on clean trees and
detects host-backend filenames, CMake XSPE_GPU/XSPE_HOST branches, host API package references,
and stale allowlist entries. Prints OK, or each case that differs."""
import importlib.util
import os
import subprocess
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True  # the source tree stays as it is
CHECK_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'check-sys.py')
spec = importlib.util.spec_from_file_location('check_sys', CHECK_PATH)
check_sys = importlib.util.module_from_spec(spec)
spec.loader.exec_module(check_sys)

CLEAN_TREE = {
    'src/sys/foo/machine.cmake': (
        '# (on MS-DOS with no presenter, XSPE_GPU=vk)\n'
        'set(XSPE_MACHINE_GPUS vk mtl)\n'
        'if(XSPE_GPU_HAS_RASTER)\n'
        '    set(xspe_foo_show show.lisp)\n'
        'endif()\n'
    ),
    'src/sys/foo/files.cmake': (
        'list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/gpu.lisp)\n'
    ),
    'src/sys/foo/gpu.lisp': (
        ';;;; generic machine GPU glue\n'
        ';;; commented ref: (isa.vk:vk-cmd x)\n'
        '#| nested block comment (isa.spirv::sps-iface x) |#\n'
        '(defun say-info ()\n'
        '  (say 0 "XSPE_GPU isa.vk:not-code #\\; still-string"))\n'
    ),
    'src/sys/foo/present.lisp': '(defun foo-present () nil)\n',
    'src/sys/foo/presentgen.lisp': '(defun foo-present-gen () nil)\n',
    'src/sys/foo/service/am.lisp': '(defun am-stub () nil)\n',
    'src/sys/win32/dll/nvcuda.lisp': '(defwin32-dll "nvcuda.dll")\n',
}


def write_tree(root, files):
    for rel, content in files.items():
        p = root / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(content, encoding='utf-8')


def run_cli(root, *extra):
    done = subprocess.run(
        [sys.executable, '-B', CHECK_PATH, '--root', str(root), *extra],
        capture_output=True,
        text=True,
        timeout=30,
    )
    return done.returncode, [l for l in done.stdout.splitlines() if l.strip()]


def expect_case(
    name,
    files,
    want_substr,
    *,
    allow_backend=(),
    allow_api=(),
    allow_cmake=(),
    allow_frame_loop=(),
    cli_no_stale=False,
):
    with tempfile.TemporaryDirectory() as d:
        root = Path(d)
        write_tree(root, CLEAN_TREE)
        write_tree(root, files)
        if cli_no_stale:
            rc, lines = run_cli(root, '--no-stale')
        else:
            failures = check_sys.check(
                root,
                legacy_backend_files=frozenset(allow_backend),
                legacy_host_api_files=frozenset(allow_api),
                legacy_cmake_branches=frozenset(allow_cmake),
                legacy_frame_loop_files=frozenset(allow_frame_loop),
            )
            lines = list(failures)
            rc = 1 if failures else 0
    if not want_substr:
        if rc != 0 or lines:
            return f'FAIL {name}: expected pass, got rc={rc} lines={lines}'
        return ''
    if rc == 0 or not any(want_substr in line for line in lines):
        return f'FAIL {name}: expected failure containing {want_substr!r}, got rc={rc} lines={lines}'
    return ''


def main():
    cases = [
        expect_case('clean synthetic tree (API)', {}, ''),
        expect_case('clean synthetic tree (CLI --no-stale)', {}, '', cli_no_stale=True),
        expect_case(
            'backend-named vk lisp file',
            {'src/sys/foo/barvk.lisp': '(defun noop () nil)\n'},
            'src/sys/foo/barvk.lisp: host-backend-named .lisp file',
            cli_no_stale=True,
        ),
        expect_case(
            'backend-named dx12 lisp file',
            {'src/sys/foo/present_dx12.lisp': '(defun noop () nil)\n'},
            'src/sys/foo/present_dx12.lisp: host-backend-named .lisp file',
        ),
        expect_case(
            'cmake XSPE_GPU branch in files.cmake',
            {'src/sys/foo/files.cmake': 'if(XSPE_GPU STREQUAL "vk")\nendif()\n'},
            'src/sys/foo/files.cmake:1: branches on XSPE_GPU',
            cli_no_stale=True,
        ),
        expect_case(
            'cmake multiline XSPE_HOST branch in machine.cmake',
            {'src/sys/foo/machine.cmake': 'if(\n  DEFINED XSPE_HOST\n)\nendif()\n'},
            'src/sys/foo/machine.cmake:2: branches on XSPE_HOST',
        ),
        expect_case(
            'lisp isa.vk reference outside comments/strings',
            {'src/sys/foo/gpu.lisp': '(defun bad () (isa.vk:vk-cmd 1))\n'},
            'src/sys/foo/gpu.lisp:1: references host API package isa.vk',
            cli_no_stale=True,
        ),
        expect_case(
            'lisp isa.spirv double-colon reference',
            {'src/sys/foo/gpu.lisp': '(defun bad (x) (isa.spirv::sps-iface x))\n'},
            'src/sys/foo/gpu.lisp:1: references host API package isa.spirv',
        ),
        expect_case(
            'lisp hostisa.d3dkmt reference',
            {'src/sys/foo/gpu.lisp': '(defun bad () (hostisa.d3dkmt:d3dkmt-const 0))\n'},
            'src/sys/foo/gpu.lisp:1: references host API package hostisa.d3dkmt',
        ),
        expect_case(
            'lisp char literal #\\" does not confuse string stripper',
            {'src/sys/foo/gpu.lisp': '(let ((c #\\"))\n  (isa.vk:vk-cmd c))\n'},
            'src/sys/foo/gpu.lisp:2: references host API package isa.vk',
        ),
        expect_case(
            'stale LEGACY_BACKEND_FILES entry (missing file)',
            {},
            'src/sys/gone/gpuvk.lisp: stale LEGACY_BACKEND_FILES entry',
            allow_backend=('src/sys/gone/gpuvk.lisp',),
        ),
        expect_case(
            'stale LEGACY_HOST_API_FILES entry (clean file)',
            {},
            'src/sys/foo/gpu.lisp: stale LEGACY_HOST_API_FILES entry',
            allow_api=('src/sys/foo/gpu.lisp',),
        ),
        expect_case(
            'stale LEGACY_CMAKE_BRANCHES entry (clean cmake)',
            {},
            'src/sys/foo/files.cmake: stale LEGACY_CMAKE_BRANCHES entry',
            allow_cmake=('src/sys/foo/files.cmake',),
        ),
        expect_case(
            'hand-rolled *frame-done* loop in loop.lisp',
            {'src/sys/foo/loop.lisp': '(defun foo-run ()\n  (loop (when (/= *frame-done* 0) (return))))\n'},
            'src/sys/foo/loop.lisp:2: hand-rolls a *frame-done* loop',
            cli_no_stale=True,
        ),
        expect_case(
            'loop.lisp using run-until-frame-end passes',
            {
                'src/sys/foo/loop.lisp': (
                    '(defun foo-run ()\n'
                    '  (run-until-frame-end (*stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)\n'
                    '    (foo-step)))\n'
                )
            },
            '',
        ),
        expect_case(
            'stale LEGACY_FRAME_LOOP_FILES entry (migrated loop.lisp)',
            {
                'src/sys/foo/loop.lisp': (
                    '(defun foo-run ()\n'
                    '  (run-until-frame-end (*stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)\n'
                    '    (foo-step)))\n'
                )
            },
            'src/sys/foo/loop.lisp: stale LEGACY_FRAME_LOOP_FILES entry',
            allow_frame_loop=('src/sys/foo/loop.lisp',),
        ),
    ]
    bad = [c for c in cases if c]
    for b in bad:
        print(b)
    if bad:
        return 1
    print(f'OK: {len(cases)} sys-boundary cases')
    return 0


if __name__ == '__main__':
    sys.exit(main())
