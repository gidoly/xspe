#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/ci/cache-verify.py and ctil --cache-verify on a throwaway run cache (test ci_cache_verify_selftest): a run
kept, then verified; its result changed by hand, then found different; an input its key's list forgot (a false
green: the next run takes the stale result), then found different; an input that changes while the check runs,
a run whose file is gone, nothing to verify;
--cache-verify without --cache, refused. Prints OK, or each case that differs.

  test-cache-verify.py CTIL"""
import os, subprocess, sys, tempfile, time

sys.dont_write_bytecode = True  # the source tree stays as it is
HERE = os.path.dirname(os.path.abspath(__file__))
TOOL = os.path.join(HERE, 'cache-verify.py')
bad = 0


def case(name, got_rc, out, want_rc, *wants, absent=()):
    global bad
    why = []
    if got_rc != want_rc:
        why.append('exit %d, not %d' % (got_rc, want_rc))
    why += ['no "%s"' % w for w in wants if w not in out]
    why += ['"%s" printed' % w for w in absent if w in out]
    if why:
        bad += 1
        print('FAIL %s: %s\n%s' % (name, '; '.join(why), out.strip()[-1500:]))


def ctil(ctil_path, cwd, *args):
    r = subprocess.run([ctil_path] + list(args), cwd=cwd, capture_output=True, text=True)
    return r.returncode, r.stdout, r.stderr


def tool(ctil_path, cache, *more):
    r = subprocess.run([sys.executable, TOOL, '--ctil', ctil_path, '--cache', cache] + list(more),
                       capture_output=True, text=True)
    return r.returncode, r.stdout + r.stderr


def is_file_line(line, path):
    if not line.startswith('file\t'):
        return False
    parts = line.rstrip('\r\n').split('\t', 2)
    return len(parts) == 3 and os.path.normcase(os.path.normpath(parts[2])) == os.path.normcase(os.path.normpath(path))


def write(path, text):
    with open(path, 'w', newline='\n') as f:
        f.write(text)


def main():
    global bad
    if len(sys.argv) != 2:
        print(__doc__)
        return 2
    exe = os.path.realpath(sys.argv[1])
    with tempfile.TemporaryDirectory(prefix='xspe-cache-verify-test-') as top:
        cache, work = os.path.join(top, 'cache'), os.path.join(top, 'work')
        os.makedirs(cache)
        os.makedirs(work)
        data = os.path.join(work, 'data.txt')
        data_lisp = data.replace('\\', '/')
        write(data, 'one\n')
        write(os.path.join(work, 'a.lisp'),
              '(let ((s (%%open "%s" nil nil))) (format t "read ~A~%%" (read-line s)) (close s))\n' % data_lisp)

        rc, out, err = ctil(exe, work, '--eval', '--cache', cache, 'a.lisp')
        case('the run kept', rc, out + err, 0, 'read one', 'this run is kept in the run cache')
        lists = [os.path.join(cache, n) for n in os.listdir(cache) if n.endswith('.inputs')]
        text = open(lists[0]).read() if len(lists) == 1 else ''
        case('its list says how it was started', 0, text, 0, 'cmd\tcwd\t' + work + '\n', 'cmd\targ\ta.lisp\n',
             'cmd\tsearch\t0\n', 'file\t')

        before = {n: open(os.path.join(cache, n), 'rb').read() for n in os.listdir(cache)}
        rc, out = tool(exe, cache)
        case('the kept run, verified', rc, out, 0, '1 candidate(s)', 'verified ', '1 verified, 0 differ')
        after = {n: open(os.path.join(cache, n), 'rb').read() for n in os.listdir(cache)}
        if after != before:
            bad += 1
            print('FAIL the check changed the cache: %s before, %s after' % (sorted(before), sorted(after)))
        rc, out, err = ctil(exe, work, '--eval', '--cache', cache, 'a.lisp')
        case('after the check, the run still taken', rc, out + err, 0, 'read one', 'the run cache had this run')

        # the kept result changed by hand: the check finds it
        run = [os.path.join(cache, n) for n in os.listdir(cache) if n.endswith('.run')][0]
        kept = open(run, 'rb').read()
        open(run, 'wb').write(kept.replace(b'read one', b'read eno'))
        rc, out = tool(exe, cache)
        case('a kept result that differs', rc, out, 1, 'DIFFERS ', 'this run gave other bytes than the run cache keeps',
             '0 verified, 1 differ')
        open(run, 'wb').write(kept)

        # a false green: the key's list forgets the file the run opens; the file changes; a run takes the stale
        # result; the check runs it again and finds it
        text = open(lists[0]).read()
        forgot = ''.join(l for l in text.splitlines(True) if not is_file_line(l, data))
        if forgot == text:
            bad += 1
            print('FAIL no line of %s names %s:\n%s' % (lists[0], data, text))
        write(lists[0], forgot)
        write(data, 'two\n')
        rc, out, err = ctil(exe, work, '--eval', '--cache', cache, 'a.lisp')
        case('the false green: a stale result taken', rc, out + err, 0, 'read one', 'the run cache had this run')
        rc, out = tool(exe, cache)
        case('the false green, found', rc, out, 1, 'DIFFERS ', 'this run gave other bytes', '0 verified, 1 differ')
        rc, out, err = ctil(exe, work, '--eval', '--cache', cache, '--cache-verify', 'a.lisp')
        case('ctil --cache-verify names the kept result and this run\'s bytes', rc, out + err, 1,
             'read two', '.differs this run\'s')

        # an input that changes while the check runs (another tree's checkout): nothing to verify, not a difference
        slow = os.path.join(work, 'slow.lisp')
        write(slow, '(let ((s (%%open "%s" nil nil))) (format t "read ~A~%%" (read-line s)) (close s))\n'
                    '(let ((end (+ (get-internal-real-time) 1500000))) (loop while (< (get-internal-real-time) end)))\n'
              % data_lisp)
        rc, out, err = ctil(exe, work, '--eval', '--cache', cache, 'slow.lisp')
        case('the slow run kept', rc, out + err, 0, 'read two', 'this run is kept in the run cache')
        p = subprocess.Popen([exe, '--eval', '--cache', cache, '--cache-verify', 'slow.lisp'], cwd=work,
                             stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
        time.sleep(0.7)
        write(data, 'three\n')
        out, err = p.communicate()
        case('an input changed while the check ran', p.returncode, out + err, 3, 'nothing to verify',
             absent=('other bytes', 'other inputs'))

        # nothing to verify: a run whose file is gone, a key with no kept run; --cache-verify with no --cache
        os.remove(os.path.join(work, 'a.lisp'))
        rc, out = tool(exe, cache)
        case('a run whose file is gone', rc, out, 0, '0 verified, 0 differ, 2 with nothing to verify')
        write(os.path.join(work, 'b.lisp'), '(format t "b~%")\n')
        rc, out, err = ctil(exe, work, '--eval', '--cache', cache, '--cache-verify', 'b.lisp')
        case('a key with no kept run', rc, out + err, 3, 'nothing to verify', absent=('b\n',))
        rc, out, err = ctil(exe, work, '--eval', '--cache-verify', 'b.lisp')
        case('--cache-verify without --cache', rc, out + err, 2, 'give --cache DIR')
        rc, out = tool(exe, os.path.join(top, 'none'))
        case('a cache that is no folder', rc, out, 2, 'refused')
    if bad == 0:
        print('test-cache-verify: OK')
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
