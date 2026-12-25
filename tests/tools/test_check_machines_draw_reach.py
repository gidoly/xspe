#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Regression test for issue #4435: check-machines.py must reach Switch/Switch 2 drawing
(gpudraw.lisp / mx-vk-note-target-writes) and include DX12 presenter coverage."""

import argparse
import importlib.util
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument('ctil', type=Path, help='Path to ctil binary')
    args = ap.parse_args()
    ctil = args.ctil.resolve()

    spec = importlib.util.spec_from_file_location('check_machines', ROOT / 'tools/ci/check-machines.py')
    cm = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(cm)

    for m in ('nx', 'ounce'):
        if 'gpudraw.lisp' in cm.left_out_of(m, 'vk'):
            print(f'FAIL: {m}:vk still excludes gpudraw.lisp', file=sys.stderr)
            return 1
    if not any(g == 'dx12' for _, g, _ in cm.DEFAULT_CASES):
        print('FAIL: DEFAULT_CASES has no dx12 case', file=sys.stderr)
        return 1

    with tempfile.TemporaryDirectory(prefix='xspe-test-cm-draw-reach-') as td:
        td_path = Path(td)
        work = td_path / 'work'
        cache = td_path / 'cache'
        cache.mkdir()

        r = subprocess.run(
            [
                sys.executable,
                str(ROOT / 'tools/ci/check-machines.py'),
                '--ctil',
                str(ctil),
                '--root',
                str(ROOT),
                '--work-dir',
                str(work),
                '--cache',
                str(cache),
                '--jobs',
                '2',
                'nx:vk',
                'ounce:vk',
                'dreamcast:dx12',
            ],
            cwd=str(td_path),
            capture_output=True,
            text=True,
            timeout=180,
        )
        if r.returncode != 0:
            print(f'FAIL: check-machines nx:vk/ounce:vk/dreamcast:dx12 failed (rc={r.returncode}):\n{r.stdout}\n{r.stderr}', file=sys.stderr)
            return 1

        for tag in ('nx_vk', 'ounce_vk'):
            rsp_lines = (work / tag / 'check.rsp').read_text(encoding='utf-8').splitlines()
            names = {Path(p).name for p in rsp_lines}
            if 'gpudraw.lisp' not in names or 'mxvkprog.lisp' not in names:
                print(f'FAIL: {tag}/check.rsp missing gpudraw.lisp or mxvkprog.lisp', file=sys.stderr)
                return 1

        # Inject a type fault inside mx-vk-note-target-writes (#4435) and prove nx:vk catches it.
        gpudraw = ROOT / 'src/sys/nx/gpudraw.lisp'
        marker = '(defun mx-vk-note-target-writes (p clear)\n'
        text = gpudraw.read_text(encoding='utf-8')
        if marker not in text:
            print(f'FAIL: marker not found in {gpudraw}', file=sys.stderr)
            return 1
        bad_gpudraw = td_path / 'gpudraw-bad.lisp'
        bad_gpudraw.write_text(
            text.replace(
                marker,
                marker + '  (let ((bad-ci-probe 0)) (declare (type i64 bad-ci-probe)) bad-ci-probe)\n',
                1,
            ),
            encoding='utf-8',
        )
        nx_lines = (work / 'nx_vk' / 'check.rsp').read_text(encoding='utf-8').splitlines()
        bad_lines = [bad_gpudraw.as_posix() if Path(p).name == 'gpudraw.lisp' else p for p in nx_lines]
        bad_rsp = td_path / 'nx-bad.rsp'
        bad_rsp.write_text('\n'.join(bad_lines) + '\n', encoding='utf-8')
        r = subprocess.run(
            [str(ctil), '--check', f'@{bad_rsp}'],
            capture_output=True,
            text=True,
            timeout=120,
        )
        if r.returncode == 0 or 'no fixed-width runtime representation' not in (r.stderr or ''):
            print(f'FAIL: fault in mx-vk-note-target-writes was not caught (rc={r.returncode}): {r.stderr}', file=sys.stderr)
            return 1

    print('OK: nx:vk and ounce:vk reach gpudraw.lisp/mx-vk-note-target-writes and dreamcast:dx12 passes')
    return 0


if __name__ == '__main__':
    sys.exit(main())
