// SPDX-License-Identifier: GPL-3.0-or-later
// Unreachable function with dynamic static local must not run before main (PR #4858 finding 4)
extern "C" int putchar(int);

void put_i64(long long n) {
    if (n < 0) { putchar('-'); n = -n; }
    if (n >= 10) put_i64(n / 10);
    putchar(static_cast<int>('0' + (n % 10)));
}
void out(long long n) { put_i64(n); putchar('\n'); }

int side = 0;
int bump() { side += 1; return side; }

int unused(int p) {
    static int a = bump();
    static int b = p + 1;
    return a + b;
}

int used() {
    static int c = 41;
    return c + 1;
}

int main() {
    out(side);
    out(used());
    return 0;
}
