// SPDX-License-Identifier: GPL-3.0-or-later
// bad.cpp: ill-formed units, that the checker names as errors. Each case after a //-- line is one unit (cases.cmake).
//-- amb_name
namespace A { int x; } namespace B { int x; } using namespace A; using namespace B; int y = x;
//-- ambig
void f(long); void f(float); void g() { f(1); }
//-- ambig2
struct A { A(int); }; struct B { B(int); }; void f(A); void f(B); void g() { f(1); }
//-- arith_ptr
void f(void *p) { p + 1; }
//-- arrayassign
int a[2], b[2]; void f() { a = b; }
//-- autodiff
auto f(bool b) { if (b) return 1; return 1.0; }
//-- bound
int n; int a[n];
//-- breakout
void f() { break; }
//-- call_nonfn
int x; void f() { x(); }
//-- casts
const int c = 0; int *p = static_cast<int *>(&c);
//-- conflict
int f(); long f();
//-- constassign
void g() { const int c = 1; c = 2; }
//-- constmember
struct A { int x; void f() const { x = 1; } };
//-- defarg
void f(int = 1, int);
//-- deleted
void f(int) = delete; void g() { f(1); }
//-- divzero
static_assert(1 / 0);
//-- dupcase
void f(int a) { switch (a) { case 1: case 1: break; } }
//-- explicit
struct A { explicit A(int); }; A a = 1;
//-- incomplete
struct S; S s;
//-- intenum
enum E { a }; E e = 1;
//-- jumpinit
void f(int a) { switch (a) { int x = 1; case 1: break; } }
//-- lvalue
void f() { 1 = 2; }
//-- main
void main() {}
//-- memberfn_later
struct A { int f() { return later; } }; int later;
//-- name_later
int f() { return later; } int later;
//-- narrow
int x{1.5};
//-- narrow2
void g(int n) { char c{n}; }
//-- needinit
void f() { const int x; }
//-- noreturnvalue
int f() { return; }
//-- noviable
void f(int*); void g() { f(1); }
//-- overflow
constexpr int x = 2147483647 + 1;
//-- private
class A { int x; }; int f(A &a) { return a.x; }
//-- protected
struct A { protected: int x; }; struct B : A { int f(A &a) { return a.x; } };
//-- ptrconv
int *p; const int **pp = &p;
//-- redef
int x = 1; int x = 2;
//-- refbind
int &r = 1;
//-- refcv
const int c = 0; int &r = c;
//-- scopedenum
enum class E { a }; int x = E::a;
//-- staticassert
static_assert(1 + 1 == 3);
//-- thisstatic
struct A { int x; static int f() { return x; } };
//-- twotypes
int long float x;
//-- undeclared
int f() { return y; }
//-- voidobj
void v;
//-- voidret
void f() { return 1; }
//-- agg
struct P{int x,y;}; P p{1,2,3};
//-- arrinit
int a[2] = {1,2,3};
//-- arrowonobj
struct A{int x;}; void f(A a) { a->x = 1; }
//-- auto_noinit
auto x;
//-- auto_param_list
auto a = 1, b = 1.0;
//-- base_access
struct B { int x; }; class D : B {}; int f(D d) { return d.x; }
//-- base_conv
struct B {}; class D : B {}; B *f(D *d) { return d; }
//-- bigbound
int a[-1];
//-- block_hide
void f(int); void g() { void f(int*); f(1); }
//-- case_nonconst
void f(int a, int b) { switch (a) { case b: ; } }
//-- charmulti
char c = '';
//-- condtypes
struct A{}; void f(bool b) { b ? A() : 1; }
//-- constexpr_if
void f(int a) { if constexpr (a) ; }
//-- constexprnonconst
int n; constexpr int m = n;
//-- constmember_uninit
struct A { const int c; }; A a;
//-- constref_mod
void f(const int &r) { r++; }
//-- constthis
struct A { int n; void m() {} }; void f(const A &a) { a.m(); }
//-- ctor_order
struct A { int x; A() : x(0), x(1) {} };
//-- ctor_ret
struct A { A() { return 1; } };
//-- cvinit
const int c=1; int *p = &c;
//-- deepconst
void f(const int *const *p) { int **q = p; }
//-- default_on_ref
void f(int &r = 1);
//-- deref
void f(int a) { *a = 1; }
//-- dotonptr
struct A{int x;}; void f(A *a) { a.x = 1; }
//-- dupmember
struct A { int x; int x; };
//-- dupparam
void f(int a, int a) {}
//-- elab
struct A{}; enum A e;
//-- enum_range
enum E : char { a = 200 };
//-- enumarith
enum class E{a,b}; int f() { return E::a + 1; }
//-- explicit_bool
struct A{}; void f(A a) { if (a) ; }
//-- fnredef
void f() {} void f() {}
//-- forredef
void f() { for (int i = 0;;) { int i; } }
//-- hidden
void f(int); struct A { void f(); void g() { f(1); } };
//-- ifredef
void f() { if (int a = 1) { int a = 2; } }
//-- inclass_dup_init
struct A { static int x = 1; };
//-- incr_bool
void f(bool b) { b++; }
//-- literal_suffix
int x = 1q;
//-- localredef
void f(int a) { int a = 1; }
//-- logic_struct
struct A{}; bool f(A a) { return !a; }
//-- memberptr_call
struct A { static int s; }; int f() { return A.s; }
//-- modfloat
double d = 1.0 % 2;
//-- nodefarr
struct A { A(int) {} }; A a[2];
//-- nodefault
struct A { A(int) {} }; A a;
//-- ns_reopen_dup
namespace N { int x; } namespace N { int x; }
//-- null_arith
int f() { return nullptr + 1; }
//-- octal
int x = 09;
//-- order
struct P{int x,y;}; P p{.y=1,.x=2};
//-- overload_ret
struct A { void f(); void f(); };
//-- privctor
class A { A() {} }; A a;
//-- ptr_add
void f(int *p, int *q) { p + q; }
//-- ptr_cmp
void f(int *p, char *q) { p == q; }
//-- ptrbool
bool b{nullptr}; int *p = false;
//-- ptrint
int *p = 1;
//-- qualnotfound
namespace N {} int x = N::y;
//-- refmember_uninit
struct A { int &r; }; A a;
//-- refrv
void f(int&&); void g(int x) { f(x); }
//-- retlocal_conv
struct A{}; int f() { A a; return a; }
//-- retref
int &f() { return 1; }
//-- shift
static_assert(1 << 40);
//-- sizeof_fn
void g(); int x = sizeof(g);
//-- static_def_twice
struct A { static int x; }; int A::x; int A::x;
//-- static_redecl
int x; static int x;
//-- str
char s[3] = "abc";
//-- strptr
char *p = "abc";
//-- structcmp
struct A{int x;}; bool f(A a, A b) { return a == b; }
//-- switch_float
void f(double d) { switch (d) {} }
//-- this_outside
int *p = this;
//-- two_default
void f(int a) { switch (a) { default:; default:; } }
//-- type_as_value
struct A{}; int x = A;
//-- undecl_member
struct A{}; void f(A a) { a.zz = 1; }
//-- using_conflict
namespace N { int x; } int x; using N::x;
//-- value_as_type
int x; x y;
//-- voiduse
void g(); int x = g();
//-- zero
int a[0];
//-- template_bodytype
struct S {}; template <class T> int f(T t) { return t + 1; } S s; int x = f(s);
//-- template_conflict
template <class T> T mx(T a, T b) { return a; } int x = mx(1, 2L);
//-- template_constT
template <class T> void f(T &a) { a = 0; } const int c = 1; void g() { f(c); }
//-- template_dupparam
template <class T, class T> void f(T) {} void g() { f(1,2); }
//-- template_hidden_later
template <class T> void f(T t) { g(1); } void g(int); void h() { f(1); }
//-- template_member
template <class T> int f(T t) { return t.nope; } struct S {}; int x = f(S{});
//-- template_nodeduce
template <class T> T make() { return T(); } int x = make();
//-- template_nondep
template <class T> void f(T) { int *p = 1; } void g() { f(1); }
//-- template_redef
template <class T> void f(T) {} template <class U> void f(U) {} void g() { f(1); }
//-- template_retinst
template <class T> int *f(T t) { return t; } void g() { f(1); }
//-- template_shadow
template <class T> void f() { int T = 0; } void g() { f<int>(); }
//-- template_shadownest
template <class T> void f(T) { { int T = 0; } } void g() { f(1); }
//-- template_shadowp
template <class T> void f(T T) {} void g() { f(1); }
//-- template_toomany
template <class T> void f(T) {} void g() { f<int, int>(1); }
//-- template_twophase
template <class T> void f(T) { later(); } void later(); void g() { f(1); }
//-- template_unused
template <class T> void f(T) { nothing(); }
//-- template_discarded
template <class T> void f(T) { if constexpr (sizeof(T) > 100) { whatever(); } } void g() { f(1); }
//-- template_ifc_nondep
template <class T> void f(T) { if constexpr (sizeof(T) > 0) {} else { undeclared(); } } void g() { f(1); }
//-- template_unused_nondep
template <class T> void f(T) { int *p = 1; }
//-- template_unused_jump
template <class T> void f(T) { break; }
//-- template_unused_ret
template <class T> void f(T) { return 1; }
//-- template_unused_member_arg
template <class T> void f(T t) { t.foo(undeclared); }
//-- template_unused_fcast_arg
template <class T> void f(T) { T x = T(undeclared); }
//-- template_unused_ptr_qual
template <class T> void f(T) { using P = T *; typename P::type x; }
//-- template_unused_shadow
template <class T> void f(T) { int T = 0; }
//-- template_dep_inst_bad
template <class T> void f(T) { typename T::type x; } struct A {}; void g() { f(A{}); }
