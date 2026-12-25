// SPDX-License-Identifier: GPL-3.0-or-later
// Calls and conditionals returning class references (PR #4858 finding 1)
extern "C" int putchar(int);

void put_i64(long long n) {
    if (n < 0) { putchar('-'); n = -n; }
    if (n >= 10) put_i64(n / 10);
    putchar(static_cast<int>('0' + (n % 10)));
}
void out(long long n) { put_i64(n); putchar('\n'); }

struct Vec {
    int a, b;
    Vec(int a, int b) : a(a), b(b) {}
};

Vec &pick(Vec &x, Vec &y, bool first) { return first ? x : y; }

int main() {
    Vec v1(10, 20);
    Vec v2(30, 40);
    pick(v1, v2, false).b = 99;
    out(v2.b);
    Vec c1 = pick(v1, v2, true);
    out(c1.a * 100 + c1.b);
    Vec c2 = pick(v1, v2, false);
    out(c2.a * 100 + c2.b);
    bool flag = true;
    Vec c3 = flag ? v1 : v2;
    Vec c4 = !flag ? v1 : v2;
    out(c3.a * 100 + c3.b);
    out(c4.a * 100 + c4.b);
    return 0;
}
