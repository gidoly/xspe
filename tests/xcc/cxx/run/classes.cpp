// SPDX-License-Identifier: GPL-3.0-or-later
// C++23 classes, inheritance, operators, copy elision, static/dynamic initializers, templates, if constexpr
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

class Counter {
    int n;
    int step;
public:
    Counter() : n(0), step(1) {}
    explicit Counter(int s) : n(0), step{s} {}
    void tick() { n += step; }
    int get() const { return n; }
    static int twice(int v) { return 2 * v; }
    static constexpr int limit = 10;
};

struct Vec {
    int a, b;
    Vec(int a, int b) : a(a), b(b) {}
    Vec operator+(const Vec &o) const { return Vec(a + o.a, b + o.b); }
    bool operator==(const Vec &o) const { return a == o.a && b == o.b; }
    int &operator[](int i) { return i ? b : a; }
    int operator()(int k) const { return a * k + b; }
};

struct Base {
    int bx;
    Base() : bx(11) {}
    Base(int x) : bx(x) {}
    int get() const { return bx; }
};
struct Der : Base {
    int dx;
    Der() : dx(22) {}
    Der(int x, int y) : Base(x), dx(y) {}
    int total() const { return get() + dx; }
};

int read_base(const Base &b) { return b.get(); }
Vec make_vec(int x, bool alt) { return alt ? Vec(x, x + 1) : Vec(x + 2, x + 3); }
int sum_vec_copy(Vec v) { v.a += 100; return v.a + v.b; }

struct Id {
    static int next;
    int id;
    Id() : id(next++) {}
};
int Id::next = 1;

namespace N {
    struct Box { int v; };
    int unwrap(const Box &b) { return b.v; }
}
template <class T> int call_unwrap(const T &t) { return unwrap(t); }
template <class T> T add_t(T a, T b) { return a + b; }
template <class R, class A> R widen(A a) { return static_cast<R>(a); }
template <class T> int size_kind(T) {
    if constexpr (sizeof(T) == 4) return 40;
    else return 80;
}

int g_const = 100 + 23;
int g_dyn = Counter::twice(g_const);
Id g_ids[3];

int main() {
    out(g_const);
    out(g_dyn);
    out(g_ids[0].id * 100 + g_ids[1].id * 10 + g_ids[2].id);

    Pair p1{5};
    Pair p2 = {2, 3};
    Pair p3 = p1;
    out(p1.x * 10 + p1.y);
    out(p2.x * 10 + p2.y);
    out(p3.x * 10 + p3.y);

    Counter c1;
    Counter c2(5);
    c1.tick(); c1.tick(); c2.tick();
    out(c1.get() + c2.get() + Counter::limit);

    Vec v = make_vec(3, true) + make_vec(4, false);
    out(v.a);
    out(v.b);
    out(v == Vec(9, 11) ? 1 : 0);
    out(v != Vec(9, 10) ? 1 : 0);
    v[0] = 20;
    out(v(3));
    out(sum_vec_copy(v));
    out(v.a);

    Der d0;
    Der d1(4, 9);
    Base *bp = &d1;
    out(d0.total());
    out(d1.total());
    out(read_base(d1) + bp->get());

    Id local_ids[2];
    out(local_ids[0].id * 10 + local_ids[1].id);

    N::Box bx{77};
    out(call_unwrap(bx));
    out(add_t(12, 30));
    out(widen<long long>(1234567));
    out(size_kind(1));
    out(size_kind(1LL));
    return 0;
}
