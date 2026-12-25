// SPDX-License-Identifier: GPL-3.0-or-later
// Bool-underlying enum static_cast normalization and dependent 2D array in template (PR #4858 findings 9-10)
extern "C" int putchar(int);

void put_i64(long long n) {
    if (n < 0) { putchar('-'); n = -n; }
    if (n >= 10) put_i64(n / 10);
    putchar(static_cast<int>('0' + (n % 10)));
}
void out(long long n) { put_i64(n); putchar('\n'); }

enum E : bool { no = false, yes = true };

template <class T>
int arr_nd() {
    constexpr int n = sizeof(T);
    int a[2][n];
    a[1][0] = 55;
    return a[1][0];
}

int main() {
    // 3 normalizes to 1 under [expr.static.cast]/10 (and avoids GCC's truncation quirk on even values)
    int v = 3;
    E e1 = static_cast<E>(v);
    E e2 = static_cast<E>(0);
    out(static_cast<int>(e1));
    out(static_cast<int>(e2));
    out(arr_nd<int>());
    return 0;
}
