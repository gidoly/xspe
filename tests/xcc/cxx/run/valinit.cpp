// SPDX-License-Identifier: GPL-3.0-or-later
// Value-init and partial braced array init with default member initializers (PR #4858 finding 3)
extern "C" int putchar(int);

void put_i64(long long n) {
    if (n < 0) { putchar('-'); n = -n; }
    if (n >= 10) put_i64(n / 10);
    putchar(static_cast<int>('0' + (n % 10)));
}
void out(long long n) { put_i64(n); putchar('\n'); }

struct Pair {
    int x;
    int y = 7;
};

int main() {
    Pair p1{};
    Pair p2 = Pair();
    out(p1.x * 10 + p1.y);
    out(p2.x * 10 + p2.y);

    Pair arr[3] = {{1}};
    out(arr[0].x * 10 + arr[0].y);
    out(arr[1].x * 10 + arr[1].y);
    out(arr[2].x * 10 + arr[2].y);

    Pair arr0[2] = {};
    out(arr0[0].x * 10 + arr0[0].y);
    out(arr0[1].x * 10 + arr0[1].y);
    return 0;
}
