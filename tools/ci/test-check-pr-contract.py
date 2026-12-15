#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/ci/check-pr-contract.py unit tests (test ci_check_pr_contract).

Tests the real .github/PULL_REQUEST_TEMPLATE.md contract against valid and invalid PR bodies,
N/A justifications, placeholder-only sections, fenced blocks, HTML comments, and CLI modes.
Prints OK, or each failing case.
"""

import importlib.util
import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True  # the source tree stays as it is

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
CHECK_PATH = HERE / 'check-pr-contract.py'
TEMPLATE_PATH = ROOT / '.github' / 'PULL_REQUEST_TEMPLATE.md'

spec = importlib.util.spec_from_file_location('check_pr_contract', str(CHECK_PATH))
check_pr_contract = importlib.util.module_from_spec(spec)
spec.loader.exec_module(check_pr_contract)

TEMPLATE_TEXT = TEMPLATE_PATH.read_text(encoding='utf-8')


def make_valid_body(
    *,
    summary='Add enforceable PR sign-off template and CI contract checker for xspe.',
    verification=(
        '- `cmake --build build --target ctil kit` — exit 0\n'
        '- `python3 tools/ci/affected-tests.py --build build origin/main...HEAD` — 4 affected tests\n'
        '- `ctest --test-dir build -j12 -R "^(ci_check_pr_contract|ci_check_sys)$" --output-on-failure` — 2/2 passed, 0 timeouts\n'
        '- `python3 tools/ci/check-sys.py` — exit 0\n'
        '- `git diff --check origin/main...HEAD` — exit 0'
    ),
    unverified='None.',
    overrides=None,
    drop_items=(),
    extra_checklist_lines=(),
    checklist_heading='Sign-off checklist',
    unverified_heading='Unverified / Skipped',
):
    overrides = overrides or {}
    items = check_pr_contract.parse_template_items(TEMPLATE_TEXT)
    checklist_lines = []
    for item_id, desc in items:
        if item_id in drop_items:
            continue
        if item_id in overrides:
            checklist_lines.append(overrides[item_id])
        else:
            checklist_lines.append(f'- [x] **[{item_id}]** {desc}')
    checklist_lines.extend(extra_checklist_lines)
    parts = [
        '## Summary',
        '',
        summary,
        '',
        '## Verification',
        '',
        verification,
        '',
        f'## {unverified_heading}',
        '',
        unverified,
        '',
        f'## {checklist_heading}',
        '',
        '\n'.join(checklist_lines),
        '',
    ]
    return '\n'.join(parts)


def expect_pass(name, body):
    failures = check_pr_contract.check_pr_body(body, TEMPLATE_TEXT)
    if failures:
        return f'FAIL {name}: expected pass, got failures={failures}'
    return ''


def expect_fail(name, body, want_substr):
    failures = check_pr_contract.check_pr_body(body, TEMPLATE_TEXT)
    if not failures:
        return f'FAIL {name}: expected failure containing {want_substr!r}, got pass'
    if not any(want_substr in err for err in failures):
        return f'FAIL {name}: expected failure containing {want_substr!r}, got failures={failures}'
    return ''


def test_cli():
    errors = []
    valid = make_valid_body()
    invalid = TEMPLATE_TEXT

    with tempfile.TemporaryDirectory() as tmp:
        tmp_path = Path(tmp)

        # 1. --event-path valid + --summary-file
        event_ok = tmp_path / 'event_ok.json'
        summary_ok = tmp_path / 'summary_ok.md'
        event_ok.write_text(
            json.dumps({'pull_request': {'number': 42, 'title': 'ci: add PR contract', 'body': valid}}),
            encoding='utf-8',
        )
        done = subprocess.run(
            [
                sys.executable,
                '-B',
                str(CHECK_PATH),
                '--event-path',
                str(event_ok),
                '--template',
                str(TEMPLATE_PATH),
                '--summary-file',
                str(summary_ok),
            ],
            capture_output=True,
            text=True,
            timeout=30,
        )
        if done.returncode != 0 or 'OK:' not in done.stdout:
            errors.append(f'FAIL cli event_ok: rc={done.returncode} out={done.stdout!r} err={done.stderr!r}')
        elif 'PASS:' not in summary_ok.read_text(encoding='utf-8'):
            errors.append('FAIL cli event_ok summary: missing PASS in summary file')

        # 2. --event-path with null PR body
        event_null = tmp_path / 'event_null.json'
        summary_fail = tmp_path / 'summary_fail.md'
        event_null.write_text(
            json.dumps({'pull_request': {'number': 43, 'title': 'empty PR', 'body': None}}),
            encoding='utf-8',
        )
        done = subprocess.run(
            [
                sys.executable,
                '-B',
                str(CHECK_PATH),
                '--event-path',
                str(event_null),
                '--template',
                str(TEMPLATE_PATH),
                '--summary-file',
                str(summary_fail),
            ],
            capture_output=True,
            text=True,
            timeout=30,
        )
        if done.returncode != 1 or 'PR body is empty' not in done.stdout:
            errors.append(f'FAIL cli event_null: rc={done.returncode} out={done.stdout!r} err={done.stderr!r}')
        elif 'FAIL:' not in summary_fail.read_text(encoding='utf-8'):
            errors.append('FAIL cli event_null summary: missing FAIL in summary file')

        # 3. --body-file - (stdin) valid & invalid
        done = subprocess.run(
            [sys.executable, '-B', str(CHECK_PATH), '--body-file', '-', '--template', str(TEMPLATE_PATH)],
            input=valid,
            capture_output=True,
            text=True,
            timeout=30,
        )
        if done.returncode != 0:
            errors.append(f'FAIL cli stdin valid: rc={done.returncode} out={done.stdout!r}')

        done = subprocess.run(
            [sys.executable, '-B', str(CHECK_PATH), '--body-file', '-', '--template', str(TEMPLATE_PATH)],
            input=invalid,
            capture_output=True,
            text=True,
            timeout=30,
        )
        if done.returncode != 1:
            errors.append(f'FAIL cli stdin template: rc={done.returncode} out={done.stdout!r}')

    return errors


def main():
    ordered_items = check_pr_contract.parse_template_items(TEMPLATE_TEXT)
    items = dict(ordered_items)
    if [item_id for item_id, _ in ordered_items] != ['build', 'tests', 'goldens', 'track']:
        print(f'FAIL template items: expected [build, tests, goldens, track], got {[i for i, _ in ordered_items]}')
        return 1

    cases = [
        expect_pass('valid full PR body', make_valid_body()),
        expect_pass('valid PR body with CRLF', make_valid_body().replace('\n', '\r\n')),
        expect_pass(
            'valid PR body with justified N/A on conditional items',
            make_valid_body(
                overrides={
                    'build': f'- [x] **[build]** {items["build"]} — N/A: Python CI tooling only; no C or Lisp targets changed.',
                    'goldens': f'- [x] **[goldens]** {items["goldens"]} (N/A: no golden files modified by this PR)',
                }
            ),
        ),
        expect_pass(
            'valid PR body with fenced unchecked box and ## heading inside code block',
            make_valid_body(
                summary=(
                    'Adds PR template enforcement.\n\n'
                    '```markdown\n'
                    '## Fake heading inside fence\n'
                    '- [ ] unchecked example inside fence\n'
                    '```'
                )
            ),
        ),
        expect_pass(
            'valid PR body mentioning todo-sync.py and docs/todo.md',
            make_valid_body(
                verification=(
                    '- `python3 tools/ci/todo-sync.py --check-links` — exit 0\n'
                    '- Checked docs/todo.md and `python3 tools/ci/test-check-pr-contract.py` (OK).'
                ),
                unverified='Tracked follow-up items remain in docs/todo.md; no hardware GPU run needed.',
            ),
        ),
        expect_pass(
            'valid PR body with uppercase [X] and Unverified/Skipped spacing',
            make_valid_body(
                unverified_heading='Unverified/Skipped',
                overrides={'build': f'- [X] **[build]** {items["build"]}'},
            ),
        ),
        expect_pass(
            'valid PR body with leftover HTML comments alongside real content',
            make_valid_body(
                summary='<!-- comment -->\nAdds PR sign-off contract enforcement for xspe.',
                verification='<!-- paste output -->\n- `python3 tools/ci/test-check-pr-contract.py` — OK (26 cases)',
            ),
        ),
        expect_fail('unmodified PR template', TEMPLATE_TEXT, 'unchecked checkbox'),
        expect_fail('empty body', '', 'PR body is empty'),
        expect_fail('None body', None, 'PR body is empty'),
        expect_fail(
            'unchecked box in checklist',
            make_valid_body(overrides={'goldens': f'- [ ] **[goldens]** {items["goldens"]}'}),
            'unchecked checkbox',
        ),
        expect_fail(
            'unchecked box in Summary',
            make_valid_body(summary='Summary text here.\n- [ ] forgot to finish this task'),
            'unchecked checkbox',
        ),
        expect_fail(
            'missing required checklist item',
            make_valid_body(drop_items=('goldens',)),
            'missing required checklist item [goldens]',
        ),
        expect_fail(
            'checklist item hidden in HTML comment',
            make_valid_body(
                overrides={'build': f'<!-- - [x] **[build]** {items["build"]} -->'},
            ),
            'missing required checklist item [build]',
        ),
        expect_fail(
            'checklist item hidden in fenced code block',
            make_valid_body(
                overrides={'build': f'```md\n- [x] **[build]** {items["build"]}\n```'},
            ),
            'missing required checklist item [build]',
        ),
        expect_fail(
            'duplicate checklist item id',
            make_valid_body(
                extra_checklist_lines=(f'- [x] **[build]** {items["build"]}',),
            ),
            'checklist item [build] appears more than once',
        ),
        expect_fail(
            'placeholder-only HTML comment in Verification',
            make_valid_body(verification='<!-- paste commands and test counts here -->'),
            'section "## Verification" is empty',
        ),
        expect_fail(
            'vague Verification without concrete command or count',
            make_valid_body(verification='I ran everything locally and all checks looked totally fine to me.'),
            'lacks concrete command/test evidence',
        ),
        expect_fail(
            'Verification containing TODO placeholder',
            make_valid_body(verification='- `ctest --test-dir build` — TODO fill in results later'),
            'unfilled placeholder text',
        ),
        expect_fail(
            'bare N/A without reason',
            make_valid_body(overrides={'goldens': f'- [x] **[goldens]** {items["goldens"]} — N/A'}),
            '[goldens]: N/A requires a concrete reason',
        ),
        expect_fail(
            'N/A with trailing colon only',
            make_valid_body(overrides={'goldens': f'- [x] **[goldens]** {items["goldens"]} — N/A:'}),
            '[goldens]: N/A requires a concrete reason',
        ),
        expect_fail(
            'N/A with angle-bracket placeholder',
            make_valid_body(overrides={'goldens': f'- [x] **[goldens]** {items["goldens"]} — N/A: <concrete reason>'}),
            '[goldens]: N/A justification still contains a template placeholder',
        ),
        expect_fail(
            'N/A with vacuous reason',
            make_valid_body(overrides={'goldens': f'- [x] **[goldens]** {items["goldens"]} — N/A: not applicable'}),
            'is too vague',
        ),
        expect_fail(
            'N/A with 1-word reason',
            make_valid_body(overrides={'goldens': f'- [x] **[goldens]** {items["goldens"]} — N/A: skipped'}),
            'is too vague',
        ),
        expect_fail(
            'empty Unverified / Skipped section',
            make_valid_body(unverified='<!-- list skipped tests -->'),
            'section "## Unverified / Skipped" is empty',
        ),
        expect_fail(
            'empty Summary section',
            make_valid_body(summary='<!-- describe change -->'),
            'section "## Summary" is empty',
        ),
        expect_fail(
            'missing Sign-off checklist heading',
            make_valid_body(checklist_heading='Checklist'),
            'missing required section',
        ),
    ]

    failures = [msg for msg in cases if msg]
    failures.extend(test_cli())

    if failures:
        for msg in failures:
            print(msg)
        return 1

    print(f'OK: {len(cases)} contract cases + 4 CLI checks')
    return 0


if __name__ == '__main__':
    sys.exit(main())
