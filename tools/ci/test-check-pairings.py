#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/ci/check-pairings.py on the real repo and synthetic trees (test ci_check_pairings)."""
import importlib.util
import os
import subprocess
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True  # the source tree stays as it is
CI_DIR = Path(__file__).resolve().parent
REPO_ROOT = CI_DIR.parents[1]
CHECK_PATH = CI_DIR / 'check-pairings.py'
spec = importlib.util.spec_from_file_location('check_pairings', str(CHECK_PATH))
check_pairings = importlib.util.module_from_spec(spec)
spec.loader.exec_module(check_pairings)

CLEAN_TREE = {
    'src/isel/egraph.lisp': '(in-package :isel)\n',
    'src/isel/autopair.lisp': '(in-package :isel)\n',
    'src/isel/grv.lisp': '(in-package :isel)\n',
    'src/isel/grvi915.lisp': '(in-package :isel)\n',
    'src/isel/grvrdna.lisp': '(in-package :isel)\n',
    'src/isel/grvx64.lisp': '(in-package :isel)\n',
    'src/isel/rsxgrv.lisp': '(in-package :isel)\n',
    'src/isel/sm89grv.lisp': '(in-package :isel)\n',
    'src/isel/ip2k.lisp': '(in-package :isel)\n',
    'src/isel/x86.lisp': '(in-package :isel)\n',
    'src/isel/x86vec.lisp': '(in-package :isel)\n',
    'src/isel/x86lane.lisp': '(in-package :isel)\n',
    'src/isel/guest-a32.lisp': '(in-package :isel)\n',
    'src/isel/host-x86.lisp': '(in-package :isel)\n',
    'src/rec/emit.lisp': '(in-package :rec)\n',
    'src/rec/emitx86.lisp': '(in-package :rec)\n',
    'src/rec/gena64.lisp': '(in-package :rec)\n',
    'src/rec/mips.lisp': '(in-package :rec)\n',
}


def write_tree(root, files):
    for rel, content in files.items():
        p = root / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(content, encoding='utf-8')


def run_cli(root, *extra):
    done = subprocess.run(
        [sys.executable, '-B', str(CHECK_PATH), '--root', str(root), *extra],
        capture_output=True,
        text=True,
        timeout=30,
    )
    return done.returncode, [l for l in done.stdout.splitlines() if l.strip()]


def expect_case(name, files, want_substr, *, allow=(), cli_no_stale=False):
    with tempfile.TemporaryDirectory() as d:
        root = Path(d)
        write_tree(root, CLEAN_TREE)
        write_tree(root, files)
        if cli_no_stale:
            rc, lines = run_cli(root, '--no-stale')
        else:
            failures = check_pairings.check(root, legacy_pairing_files=frozenset(allow))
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
    bad = []

    # 1. Real repository passes with current LEGACY_PAIRING_FILES
    rc, lines = run_cli(REPO_ROOT)
    if rc != 0 or lines:
        bad.append(f'FAIL real repo: expected pass, got rc={rc} lines={lines}')

    cases = [
        expect_case('clean synthetic tree (API)', {}, ''),
        expect_case('clean synthetic tree (CLI --no-stale)', {}, '', cli_no_stale=True),
        expect_case(
            'new single-ISA and generic solver files pass',
            {
                'src/isa/newcpu/files.cmake': 'list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/sample.lisp)\n',
                'src/isel/newcpu.lisp': '(in-package :isel)\n',
                'src/isel/guest-newcpu.lisp': '(in-package :isel)\n',
                'src/isel/host-newcpu.lisp': '(in-package :isel)\n',
                'src/isel/grvnewgpu.lisp': '(in-package :isel)\n',
                'src/rec/newcpu.lisp': '(in-package :rec)\n',
                'src/rec/emitnewcpu.lisp': '(in-package :rec)\n',
            },
            '',
        ),
        expect_case(
            'new bespoke guest-host pairing in src/isel fails with justification',
            {'src/isel/rv64x86.lisp': '(in-package :isel)\n'},
            'strong architectural justification',
            cli_no_stale=True,
        ),
        expect_case(
            'new bespoke gpu-host pairing in src/isel fails',
            {'src/isel/sm86dx12.lisp': '(in-package :isel)\n'},
            'bespoke M x N guest/host pairing file (sm86 -> dx12)',
        ),
        expect_case(
            'new separator-named pairing in src/isel fails',
            {'src/isel/newgpu_vk.lisp': '(in-package :isel)\n'},
            'bespoke M x N guest/host pairing file (newgpu -> vk)',
        ),
        expect_case(
            'new dynamic ISA pairing in src/isel fails',
            {
                'src/isa/myisa/files.cmake': 'set(XSPE_PAIR_NAME_myisa myi)\n',
                'src/isel/myia64.lisp': '(in-package :isel)\n',
            },
            'bespoke M x N guest/host pairing file (myi -> a64)',
        ),
        expect_case(
            'new bespoke pairing in src/rec fails',
            {'src/rec/rv64x86m.lisp': '(in-package :rec)\n'},
            'bespoke M x N guest/host pairing file (rv64 -> x86)',
        ),
        expect_case(
            'grandfathered pairing passes when present',
            {'src/isel/rv64x86.lisp': '(in-package :isel)\n'},
            '',
            allow=('src/isel/rv64x86.lisp',),
        ),
        expect_case(
            'stale allowlist entry (removed file) fails',
            {},
            'stale LEGACY_PAIRING_FILES entry (file removed; drop from allowlist)',
            allow=('src/isel/removedvk.lisp',),
        ),
        expect_case(
            'stale allowlist entry (non-pairing file) fails',
            {'src/isel/notapair.lisp': '(in-package :isel)\n'},
            'stale LEGACY_PAIRING_FILES entry (filename no longer triggers pairing guard',
            allow=('src/isel/notapair.lisp',),
        ),
    ]

    bad.extend(c for c in cases if c)
    if bad:
        for line in bad:
            print(line)
        return 1
    print('OK')
    return 0


if __name__ == '__main__':
    sys.exit(main())
