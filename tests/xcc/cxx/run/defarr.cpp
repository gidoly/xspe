// SPDX-License-Identifier: GPL-3.0-or-later
// Default-initializing arrays of classes without user constructors (PR #4858 finding 2)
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
    Pair arr[3];
    out(arr[0].y * 100 + arr[1].y * 10 + arr[2].y);
    Pair mat[2][2];
    out(mat[0][0].y + mat[0][1].y + mat[1][0].y + mat[1][1].y);
    return 0;
}
