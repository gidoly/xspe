// SPDX-License-Identifier: GPL-3.0-or-later
// ok.cpp: units that the checker accepts. Each case after a //-- line is one unit (cases.cmake).
//-- calls
extern "C" int ext_c(int);
using I = int;
int g = 3;
int add(int a, int b) { I(3); return a + b; }
int main() { int x = add(g, 2); return x - 5; }
//-- declarations
namespace N { int x = 1; using T = long; int twice(int v) { return v * 2; } }
namespace M = N;
using namespace N;
using N::x;
enum E : unsigned char { A, B = 3 };
enum class F { C, D = C + 2 };
static_assert(sizeof(int) == 4, "m");
static_assert(B == 3 && static_cast<int>(F::D) == 2);
constexpr int k = 4 * 10 + 2;
static_assert(k == 42);
const int sz = k / 2;
int arr[sz];
static_assert(sizeof arr == 84 && sizeof(long) == 8);
constexpr char s[] = "ab\n";
static_assert(sizeof s == 4);
const int *p = nullptr, &r = x, a3[3] = {1, 2};
int (*fp)(int) = &twice;
int (*fp2)(int) = M::twice;
int f(int a, int b = 2) {
  if (int q = a; q > 0) return q;
  else { for (int i = 0; i < 3; ++i) continue; }
  switch (a) { case 1: break; case 2: { int z = 1; a += z; } break; default: ; }
  while (a > 100) --a;
  do { a++; } while (a < 0);
  int arr[] = {1, 2, 3};
  for (int v : arr) a += v;
  for (auto &v : arr) v = a ? v : -v;
  unsigned u = 1u << 31;
  long long big = 0x7fffffffffff;
  return (int)a + static_cast<long>(b) + sizeof a + f(1) + x++ + fp(3) + (*fp2)(4) + u + big;
}
auto half(double d) { return d / 2; }
void g(int &r);
void g(const int &r);
void g(int &&r);
void h() { int v = 0; const int c = 1; g(v); g(c); g(1); auto *q = &v; const auto &z = 3.5f; auto &&w = v; q = &w; }
//-- classes
struct P { int x; int y = 7; };
class Counter {
public:
  Counter() : n(0), step(1) {}
  explicit Counter(int s) : n(0), step{s} {}
  void tick() { n += step; }
  int get() const { return n; }
  static int twice(int v) { return 2 * v; }
  static constexpr int limit = 10;
private:
  int n;
  int step;
};
struct V { int a, b; V(int a, int b) : a(a), b(b) {} V operator+(const V &o) const { return V(a + o.a, b + o.b); }
           bool operator==(const V &o) const { return a == o.a && b == o.b; } int &operator[](int i) { return i ? b : a; } };
struct B { int bx; int get() const { return bx; } };
struct D : B { int dx; };
int use(const B &b) { return b.get(); }
int main() {
  P p{1}; P q = {2, 3}; P r = p;
  Counter c; Counter d(5); c.tick(); d.tick();
  V v(1, 2), w{3, 4}; V u = v + w; bool e = u == v; bool ne = u != v; u[0] = 3;
  D dd{}; dd.bx = 1; B *bp = &dd; const B &br = dd; int t = use(dd) + bp->get() + br.bx;
  return c.get() + d.get() + Counter::twice(3) + Counter::limit + p.y + q.x + r.x + t + e + ne + u[1];
}
//-- accept_1
int f(int *p, int n) { int s = 0; for (int i = 0; i < n; i++) s += p[i]; return s; }
//-- accept_2
const char *const names[] = {"a", "bb"}; int n = sizeof names / sizeof *names; static_assert(sizeof names / sizeof names[0] == 2);
//-- accept_3
struct A { int x; struct A *next; }; int len(const A *a) { int n = 0; for (; a; a = a->next) ++n; return n; }
//-- accept_4
typedef unsigned long size_t; size_t f(const char *s) { const char *p = s; while (*p) ++p; return p - s; }
//-- accept_7
enum Color { red, green }; int f(Color c) { switch (c) { case red: return 1; case green: return 2; } return 0; } int x = red + 1;
//-- accept_9
struct S { static int count; int id; S() : id(count++) {} }; int S::count = 0; S a, b[3];
//-- accept_11
void f(int (&a)[3]) { for (int &v : a) v = 0; } void g() { int a[3]; f(a); int *p = a; p += 1; p - a; }
//-- accept_12
int (*table[2])(int); int id(int x) { return x; } void s() { table[0] = id; table[1] = &id; table[0](1); }
//-- accept_13
struct A { int v; A &operator=(int x) { v = x; return *this; } int operator()(int y) const { return v + y; } }; int f() { A a{}; a = 3; return a(1); }
//-- accept_14
void f(long); void f(int); void g(short s, char c) { f(s); f(c); f(1u + 1L); }
//-- accept_15
using F = void(int); F *p; void q(int) {} void r() { p = q; p = nullptr; if (p) p(1); }
//-- template_adl
namespace N { struct S { int v; }; int get(const S &s) { return s.v; } } template <class T> int call(const T &t) { return get(t); } int f() { N::S s{1}; return call(s); }
//-- template_array
template <class T> int len(const T (&)[3]) { return 3; } int a[3]; int n = len(a);
//-- template_explicit
template <class R, class A> R conv(A a) { return static_cast<R>(a); } long x = conv<long>(1);
//-- template_fwd
template <class T> int f(T &&) { return 1; } void g() { int x = 0; const int c = 0; f(x); f(c); f(2); }
//-- template_ifc
template <class T> int k(T v) { if constexpr (sizeof(T) > 4) return 8; else return 4; } int a = k(1) + k(1L);
//-- template_inmember
template <class T> T id(T t) { return t; } struct A { int f() { return id(n); } int n; }; 
//-- template_max
template <class T> T mx(T a, T b) { return a < b ? b : a; } int i = mx(1, 2); long l = mx(1L, 2L); double d = mx<double>(1, 2.5);
//-- template_member
struct V { int x; int get() const { return x; } }; template <class T> int g(const T &t) { return t.get() + t.x; } int f() { V v{1}; return g(v); }
//-- template_nested
template <class T> T id(T t) { return t; } template <class T> T twice(T t) { return id(t) + id<T>(t); } int x = twice(3);
//-- template_prefer
template <class T> int f(T) { return 1; } int f(int) { return 2; } int a = f(1) + f(1L);
//-- template_ptr
template <class T> T deref(const T *p) { return *p; } int x = 4; int y = deref(&x);
//-- template_qual
namespace N { template <class T> T one() { return T(1); } } int x = N::one<int>();
//-- template_recursive
template <class T> T fact(T n) { return n > 1 ? n * fact(n - 1) : 1; } int x = fact(5);
//-- template_refs
template <typename T> void sw(T &a, T &b) { T t = a; a = b; b = t; } void f() { int x = 1, y = 2; sw(x, y); }
//-- template_unused_ok
template <class T> T add(T a, T b) { return a + b; }
//-- template_dependentname
template <class T> void f(T) { typename T::type x; }
//-- template_dep_inst
template <class T> void f(T) { typename T::type x = 1; } struct A { using type = int; }; void g() { f(A{}); }
//-- template_ifc_dep_discard
template <class T> int f(T t) { if constexpr (sizeof(T) > 4) return t.big(); else return t; } int x = f(1);
//-- template_ifc_sa_false
template <class T> void f(T) { if constexpr (sizeof(T) > 4) { static_assert(false); } } void g() { f(1); }
//-- template_dep_constexpr
template <class T> void f(T) { constexpr int n = sizeof(T); int a[n]; if constexpr (n > 4) {} }
