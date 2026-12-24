# SPDX-License-Identifier: GPL-3.0-or-later
"""What the generators of random C programs share (randfloat.py, randstruct.py): each program is xcc's bitcode through
cbcaot, linked with the host's C library, and must print what clang makes of it, or the build's C compiler CC where
there is no clang.

  NAME.py XCC LIBC CBCAOT RUNTIME CC OUT FIRST LAST [CBCAOT OPTIONS]    the seeds FIRST to LAST
  NAME.py SEED                                                          that program alone, to stdout"""
import os
import shutil
import subprocess
import sys


def run(*command, **more):
    p = subprocess.run(command, stderr=subprocess.PIPE, timeout=120, **more)
    if p.returncode:
        sys.exit("%s: %d\n%s" % (" ".join(command), p.returncode, p.stderr.decode()[-2000:]))
    return p.stdout


def reference(cc):
    """the compiler whose output is the right one: clang, for GCC (15 and 16) makes 0.0f - (float)i of an int i that is
    0 to -0, a sign flip where C has a subtraction (#4488)"""
    if b"clang" in run(cc, "--version", stdout=subprocess.PIPE):
        return cc
    clang = shutil.which("clang")
    if not clang:
        print("no clang here: compared with %s, whose own faults count as xcc's (#4488)" % cc)
    return clang or cc


def main(name, program):
    """the command line of the generator NAME, whose PROGRAM gives a seed's text"""
    if len(sys.argv) == 2:
        print(program(int(sys.argv[1])), end="")
        return
    xcc, libc, cbcaot, runtime, cc, out = sys.argv[1:7]
    first, last, options = int(sys.argv[7]), int(sys.argv[8]), sys.argv[9:]
    os.makedirs(out, exist_ok=True)
    path = lambda name: os.path.join(out, name)
    library = [os.path.join(libc, x) for x in
               ("start.c", "stdio.c", "sys.c", "malloc.c", "ctype.c", "stdlib.c")]
    right = reference(cc)
    wrong = []
    for seed in range(first, last + 1):
        with open(path("t.c"), "w") as f:
            f.write(program(seed))
        # not optimized: Clang 23.1.6 at -O1 makes (0.0 / v) * w of a v that is 0 to w * 0.0, no NaN
        run(right, "-w", "-O0", "-fno-builtin", "-ffp-contract=off", path("t.c"), "-o", path("cc"), "-lm")
        want = run(path("cc"), stdout=subprocess.PIPE)
        for level in ("-O0", "-O2"):
            run(xcc, level, "--native", "--exe", path("t.img"), path("t.c"), *library)
            with open(path("t.o"), "wb") as f:
                run(cbcaot, *options, path("t.img"), stdout=f)
            run(cc, path("t.o"), runtime, "-o", path("t"), "-lm", "-lpthread")
            p = subprocess.run([path("t")], stdout=subprocess.PIPE, timeout=120)
            if p.returncode or p.stdout != want:
                differs = [g for g, w in zip(p.stdout.split(b"\n"), want.split(b"\n")) if g != w]
                print("seed %d %s: status %d, first line that %s has otherwise: %s"
                      % (seed, level, p.returncode, right, differs[0].decode() if differs else "none"))
                wrong.append(seed)
    if wrong:
        sys.exit("%s: %d of %d programs wrong" % (name, len(set(wrong)), last - first + 1))
    print("%s ok: %d programs, compared with %s" % (name, last - first + 1, right))
