# SPDX-License-Identifier: GPL-3.0-or-later
# Random words of the C bitcode through cbcaot, against their evaluation here.
#
# words.py XCC LIBC CBCAOT RUNTIME CC OUT SEEDS [cbcaot's options...]
#
# xcc compiles a program of COUNT functions, each called on an array of 24 values that it prints afterwards. For each
# seed from 1 to SEEDS the words of those functions become random ones: integer and float words of both widths over
# few registers, loads and stores of the array, constants, branches forward and, in some, a loop round it all. cbcaot
# compiles the image, CC links it with RUNTIME, and what the program prints must be what the definitions in
# src/isa/cbc say, which EVALUATE follows on its own.
import ctypes
import math
import os
import random
import struct
import subprocess
import sys

COUNT = 300
CELLS = 24
M = (1 << 64) - 1
RETURN = 0x3500000000FE0000


def signed(v, bits):
    v &= (1 << bits) - 1
    return v - (1 << bits) if v >> (bits - 1) else v


# --- floats (src/isa/cbc/float.lisp) ---------------------------------------------------------------------------------

def number(b, w):
    return struct.unpack("<f", struct.pack("<I", b))[0] if w == 32 else struct.unpack("<d", struct.pack("<Q", b))[0]


def pattern(x, w):
    return struct.unpack("<I", bytes(ctypes.c_float(x)))[0] if w == 32 else struct.unpack("<Q", struct.pack("<d", x))[0]


FRACTION = {32: 23, 64: 52}
INFINITY = {32: 0x7F800000, 64: 0x7FF0000000000000}
DEFAULT_NAN = {32: 0xFFC00000, 64: 0xFFF8000000000000}


def is_nan(b, w):
    return b & (1 << (w - 1)) - 1 > INFINITY[w]


def arithmetic(name, x, y, w):
    quiet = 1 << (FRACTION[w] - 1)
    if is_nan(x, w):
        return x | quiet
    if name != "fsqrt" and is_nan(y, w):
        return y | quiet
    a, b = number(x, w), number(y, w)
    if name == "fsqrt":
        return DEFAULT_NAN[w] if a < 0 else pattern(math.sqrt(a), w)
    if name == "fdiv":
        if b == 0:
            return DEFAULT_NAN[w] if a == 0 else (x ^ y) & 1 << (w - 1) | INFINITY[w]
        r = a / b
    else:
        r = a + b if name == "fadd" else a - b if name == "fsub" else a * b
    return DEFAULT_NAN[w] if r != r else pattern(r, w)


def convert(x, w):
    """to width W from the other: a NaN keeps its sign and the high bits of its payload"""
    f = 96 - w
    if not is_nan(x, f):
        return pattern(number(x, f), w)
    payload = x & (1 << FRACTION[f]) - 1
    payload = payload << 29 if w == 64 else payload >> 29
    return x >> (f - 1) << (w - 1) | INFINITY[w] | 1 << (FRACTION[w] - 1) | payload


def from_integer(v, w):
    if w == 32 and abs(v) >> 53:  # rounded once: a double has room for the single and what decides its last bit
        a = abs(v)
        a = (a >> 11 | (a & 0x7FF != 0)) << 11
        v = a if v > 0 else -a
    return pattern(float(v), w)


def to_integer(x, w, low, high):
    if is_nan(x, w):
        return 0
    a = number(x, w)
    return high if a == math.inf else low & M if a == -math.inf else min(high, max(low, int(a))) & M


# --- the words -------------------------------------------------------------------------------------------------------

INTEGER = {"add": 0x01, "sub": 0x02, "mul": 0x03, "and": 0x08, "or": 0x09, "xor": 0x0A, "shl": 0x0B, "shru": 0x0C,
           "shrs": 0x0D, "eq": 0x10, "ne": 0x11, "ltu": 0x12, "lts": 0x13, "leu": 0x14, "les": 0x15}
FLOAT = {"fadd": 0x40, "fsub": 0x41, "fmul": 0x42, "fdiv": 0x43}
COMPARE = {"feq": 0x48, "fne": 0x49, "flt": 0x4A, "fle": 0x4B}
UNARY = {"zext": 0x18, "sext": 0x19, "fsqrt": 0x44, "fcvt": 0x4C, "itof": 0x4D, "utof": 0x4E, "ftoi": 0x4F, "ftou": 0x50}
BINARY = {**INTEGER, **FLOAT, **COMPARE}


def evaluate(program, cells):
    """the array after PROGRAM: tuples (name, width code, destination, a, b), or as ENCODE reads them"""
    r, cells, pc = {}, list(cells), 0
    while True:
        name, c, d, a, b = program[pc]
        pc += 1
        w = 8 << c
        mask = (1 << w) - 1
        if name == "jr":
            return cells
        if name == "ld":
            r[d] = cells[a] & mask
        elif name == "st":
            cells[a] = cells[a] & ~mask | r[d] & mask
        elif name == "li":
            r[d] = a & M
        elif name == "addi":
            r[d] = (r[a] + b) & M
        elif name == "br" or name in ("bnz", "bz") and (r[d] != 0) == (name == "bnz"):
            pc = a
        elif name in ("bnz", "bz"):
            pass
        elif name in UNARY:
            x = r[a] & mask
            if name == "zext":
                r[d] = x
            elif name == "sext":
                r[d] = signed(x, w) & M
            elif name == "fsqrt":
                r[d] = arithmetic(name, x, 0, w)
            elif name == "fcvt":
                r[d] = convert(r[a] & (1 << (96 - w)) - 1, w)
            elif name in ("itof", "utof"):
                r[d] = from_integer(signed(r[a], 64) if name == "itof" else r[a], w)
            else:
                r[d] = to_integer(x, w, -1 << 63, (1 << 63) - 1) if name == "ftoi" else to_integer(x, w, 0, M)
        else:
            x, y = r[a] & mask, r[b] & mask
            if name in FLOAT:
                r[d] = arithmetic(name, x, y, w)
            elif name in COMPARE:
                if is_nan(x, w) or is_nan(y, w):
                    r[d] = int(name == "fne")
                else:
                    x, y = number(x, w), number(y, w)
                    r[d] = int({"feq": x == y, "fne": x != y, "flt": x < y, "fle": x <= y}[name])
            else:
                n, sx, sy = r[b] & w - 1, signed(x, w), signed(y, w)
                r[d] = {"add": lambda: x + y, "sub": lambda: x - y, "mul": lambda: x * y, "and": lambda: x & y,
                        "or": lambda: x | y, "xor": lambda: x ^ y, "shl": lambda: x << n, "shru": lambda: x >> n,
                        "shrs": lambda: sx >> n, "eq": lambda: x == y, "ne": lambda: x != y, "ltu": lambda: x < y,
                        "lts": lambda: sx < sy, "leu": lambda: x <= y, "les": lambda: sx <= sy}[name]() & mask


def encode(program, i):
    name, c, d, a, b = program[i]
    if name == "jr":
        return RETURN
    if name == "ld":
        return 0x20 << 56 | c << 52 | d << 32 | 8 * a
    if name == "st":
        return 0x21 << 56 | c << 52 | 8 * a << 32 | d
    if name == "li":
        return 0x1A << 56 | d << 32 | a & 0xFFFFFFFF
    if name == "addi":
        return 0x1C << 56 | d << 32 | a << 16 | b & 0xFFFF
    if name in ("br", "bnz", "bz"):
        return {"br": 0x30, "bnz": 0x31, "bz": 0x32}[name] << 56 | d << 32 | 8 * (a - i) & 0xFFFFFFFF
    return (UNARY.get(name) or BINARY[name]) << 56 | c << 52 | d << 32 | a << 16 | (b if name in BINARY else 0)


CONSTANTS = [0, 1, 2, 3, 4, 7, 8, 15, 31, 32, 63, 255, -1, -8, 0x3F800000, 0x40400000, -0x40000000]


def generate(g, room):
    registers = g.sample(range(80, 100) if g.random() < .6 else range(16, 79), g.choice([3, 4, 6, 14]))
    floats, width = g.choice([0, .3, .6, .85]), g.choice([2, 2, 3, 0])
    program, forward = [], []

    def reg(): return g.choice(registers)
    def cell(): return g.randrange(CELLS)
    def fw(): return width or g.choice([2, 3])
    def iw(): return g.choice([3, 3, 3, 3, 2, 2, 2, 1, 0])

    for r in registers:
        if floats and g.random() < .7:
            program += [("ld", g.choice([0, 1]), r, cell(), 0), ("itof", fw(), r, r, 0)]
        else:
            program.append(("ld", 3, r, cell(), 0))
    loop = g.random() < .6
    if loop:
        program.append(("li", 0, 120, g.randrange(1, 4), 0))
    top = len(program)
    for _ in range(g.randrange(4, max(5, min(60, room - top - len(registers) - 4)))):
        x = g.random()
        if g.random() < floats:
            program.append(
                (g.choice(["fadd", "fsub", "fmul"] * 2 + ["fdiv"]), fw(), reg(), reg(), reg()) if x < .62 else
                (g.choice(list(COMPARE)), fw(), reg(), reg(), reg()) if x < .70 else
                ("fcvt", fw(), reg(), reg(), 0) if x < .74 else
                (g.choice(["itof", "itof", "utof"]), fw(), reg(), reg(), 0) if x < .82 else
                (g.choice(["ftoi", "ftoi", "ftou"]), fw(), reg(), reg(), 0) if x < .89 else
                ("fsqrt", fw(), reg(), reg(), 0) if x < .91 else
                ("ld", fw(), reg(), cell(), 0) if x < .95 else
                ("zext", 3, reg(), reg(), 0) if x < .98 else
                ("st", fw(), reg(), cell(), 0))
        elif x < .58 and x >= .50:
            forward.append(len(program))
            program.append((g.choice(["bnz", "bz"]), 0, reg(), 0, 0) if x < .57 else ("br", 0, 0, 0, 0))
        else:
            program.append(
                ("ld", iw(), reg(), cell(), 0) if x < .12 else
                ("st", iw(), reg(), cell(), 0) if x < .22 else
                ("li", 0, reg(), g.choice(CONSTANTS + [g.randrange(-1 << 31, 1 << 31)]), 0) if x < .38 else
                ("addi", 0, reg(), reg(), g.randrange(-300, 300)) if x < .43 else
                (g.choice(["zext", "zext", "sext"]), iw(), reg(), reg(), 0) if x < .50 else
                (g.choice(list(INTEGER) + ["shl", "shru", "sub", "eq", "ltu", "lts"]), g.choice([3, 3, 3, 2, 2]),
                 reg(), reg(), reg()))
    end = len(program)
    for i in forward:
        name, c, d, _, _ = program[i]
        program[i] = (name, c, d, g.randrange(i + 1, min(end, i + 12) + 1), 0)
    if loop:
        program += [("addi", 0, 120, 120, -1), ("bnz", 0, 120, top, 0)]
    return program + [("st", 3, r, q, 0) for q, r in enumerate(registers)] + [("jr", 0, 0, 0, 0)]


# --- the program that carries them -----------------------------------------------------------------------------------

def values(k):
    return [signed(0x9E3779B97F4A7C15 * (i + 1 + k * 31), 64) >> (i * 5 & 63) & M for i in range(CELLS)]


def carrier():
    out = ["#include <stdio.h>", "#include <stdint.h>"]
    for k in range(COUNT):
        out.append("__attribute__((noinline)) void words_%d(int64_t *p) { %s }" % (k, " ".join(
            "p[%d] = p[%d] * %d + p[%d];" % (i % 24, (i * 7 + k) % 24, i + k + 3, i * 5 % 24) for i in range(40))))
    out.append("static void (*const f[])(int64_t *) = { %s };" % ", ".join("words_%d" % k for k in range(COUNT)))
    out.append("""int main(void)
{
    for (int k = 0; k < %d; k++) {
        int64_t v[24];
        for (int i = 0; i < 24; i++)
            v[i] = (int64_t)(0x9E3779B97F4A7C15ull * (uint64_t)(i + 1 + k * 31)) >> (i * 5 & 63);
        f[k](v);
        for (int i = 0; i < 24; i++)
            printf(" %%llx", (long long)v[i]);
        printf("\\n");
    }
    return 0;
}
""" % COUNT)
    return "\n".join(out)


def functions(image):
    """word index and number of words of each function to fill (the image: src/rec/aot.lisp, AOT-LOAD)"""
    header = struct.unpack_from("<14Q", image)
    base, words, code, symbols, at, found = header[1], header[3], header[11], header[13], 112 + 8 * header[3], {}
    for _ in range(symbols):
        value, flags, name, more = struct.unpack_from("<4Q", image, at)
        if flags & 1:
            found[image[at + 32:at + 32 + name].decode()] = (value - base) // 8
        at += 32 + 8 * ((name + 7) // 8) + 8 * ((more + 7) // 8)
    ends = sorted(found.values()) + [code]
    return [(i, min(e for e in ends if e > i) - i) for i in (found["words_%d" % k] for k in range(COUNT))]


def run(*command, **more):
    p = subprocess.run(command, stderr=subprocess.PIPE, **more)
    if p.returncode:
        sys.exit("%s: %d\n%s" % (" ".join(command), p.returncode, p.stderr.decode()[-2000:]))
    return p.stdout


def main():
    xcc, libc, cbcaot, runtime, cc, out = sys.argv[1:7]
    seeds, options = int(sys.argv[7]), sys.argv[8:]
    os.makedirs(out, exist_ok=True)
    path = lambda name: os.path.join(out, name)
    with open(path("words.c"), "w") as f:
        f.write(carrier())
    run(xcc, "-O2", "--native", "--exe", path("base.img"), path("words.c"),
        *(os.path.join(libc, x) for x in ("start.c", "stdio.c", "sys.c", "malloc.c", "ctype.c", "stdlib.c")))
    with open(path("base.img"), "rb") as f:
        base = f.read()
    places, wrong = functions(base), 0
    for seed in range(1, seeds + 1):
        g, image, programs, want = random.Random(seed), bytearray(base), [], []
        for k, (at, room) in enumerate(places):
            program = generate(g, room)
            want.append(evaluate(program, values(k)))
            programs.append(program)
            for i in range(room):
                struct.pack_into("<Q", image, 112 + 8 * (at + i), encode(program, i) if i < len(program) else RETURN)
        with open(path("words.img"), "wb") as f:
            f.write(image)
        with open(path("words.o"), "wb") as f:
            run(cbcaot, *options, path("words.img"), stdout=f)
        run(cc, path("words.o"), runtime, "-o", path("words"), "-lm", "-lpthread")
        got = [[int(x, 16) for x in line.split()] for line in run(path("words"), stdout=subprocess.PIPE).splitlines()]
        bad = [k for k in range(COUNT) if k >= len(got) or got[k] != want[k]]
        wrong += len(bad)
        if bad:
            k = min(bad, key=lambda k: len(programs[k]))
            print("seed %d: %d of %d functions wrong, the shortest:" % (seed, len(bad), COUNT))
            for i, word in enumerate(programs[k]):
                print("  %2d %016x %s" % (i, encode(programs[k], i), " ".join(map(str, word))))
            for i in range(CELLS):
                if k < len(got) and got[k][i] != want[k][i]:
                    print("  cell %d is %x, not %x" % (i, got[k][i], want[k][i]))
    if wrong:
        sys.exit(1)
    print("words ok: %d functions" % (COUNT * seeds))


main()
