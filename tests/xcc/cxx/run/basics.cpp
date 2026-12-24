// SPDX-License-Identifier: GPL-3.0-or-later
// C++23 core language: arithmetic, references, pointers, arrays, control flow, overloads, defaults, enums, strings
extern "C" int putchar(int);
extern "C" int puts(const char *);

void put_i64(long long n) {
    if (n < 0) {
        putchar('-');
        unsigned long long u = 0ull - static_cast<unsigned long long>(n);
        if (u >= 10) put_i64(static_cast<long long>(u / 10));
        putchar(static_cast<int>('0' + (u % 10)));
        return;
    }
    if (n >= 10) put_i64(n / 10);
    putchar(static_cast<int>('0' + (n % 10)));
}
void out(long long n) { put_i64(n); putchar('\n'); }

int ov(int x) { return x + 1; }
int ov(long x) { return static_cast<int>(x + 10); }
int ov(int a, int b) { return a * 10 + b; }
int def_arg(int a, int b = 7, int c = 3) { return a * 100 + b * 10 + c; }

int &pick(int &a, int &b, bool first) { return first ? a : b; }
int side_count = 0;
int bump(int v) { side_count += v; return v; }

enum Color { red = 2, green = 5, blue };
enum class Kind : unsigned char { alpha = 10, beta = 20 };

namespace math {
    int sq(int x) { return x * x; }
    int apply(int (*f)(int), int x) { return f(x); }
}

int main() {
    signed char sc = -10;
    unsigned char uc = 250;
    short sh = -300;
    unsigned short ush = 65000;
    out(sc + 3);
    out(uc + 10);
    out(sh / 7);
    out(sh % 7);
    out(ush - 64000);
    out((1u << 31) >> 30);
    out((-16) >> 2);
    out((0x55 & 0x33) | (0x0f ^ 0xf0));
    out(~0);
    out(!0);
    out(!5);

    side_count = 0;
    bool b1 = (bump(0) && bump(10));
    bool b2 = (bump(1) || bump(20));
    out(b1 ? 1 : 0);
    out(b2 ? 1 : 0);
    out(side_count);
    int c = (bump(2), bump(4) + 1);
    out(c);
    out(side_count);

    int a[5] = {10, 20, 30, 40, 50};
    int *p = a;
    out(*p++);
    out(*++p);
    p += 2;
    out(*p--);
    out(p - a);
    int sum = 0;
    for (int &x : a) x += 1;
    for (int x : a) sum += x;
    out(sum);

    int r1 = 5, r2 = 9;
    pick(r1, r2, true) += 100;
    pick(r1, r2, false) *= 2;
    out(r1);
    out(r2);
    const int &cref = r1 + r2;
    out(cref);

    int sw = 0;
    for (int i = 0; i < 6; ++i) {
        if (int k = i % 4; k == 0) sw += 1;
        else switch (k) {
            case 1: sw += 10;
            case 2: sw += 100; break;
            default: sw += 1000; break;
        }
    }
    out(sw);
    int w = 5, acc = 1;
    while (w > 0) { acc *= w; --w; }
    out(acc);
    int d = 0;
    do { d += 3; } while (d < 10);
    out(d);

    out(ov(5));
    out(ov(5L));
    out(ov(3, 4));
    out(def_arg(2));
    out(def_arg(2, 5));
    out(def_arg(2, 5, 9));
    out(math::apply(&math::sq, 9));
    out(red + blue + static_cast<int>(Kind::beta));
    char buf[8] = "hi";
    out(buf[0] + buf[1] + buf[2] + buf[7]);
    puts("done");
    return 0;
}
