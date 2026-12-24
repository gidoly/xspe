/* SPDX-License-Identifier: GPL-3.0-or-later */
/* __attribute__((cleanup)) where xcc refuses it: -DCASE=n (cuparse.cmake) */
#define CU __attribute__((cleanup(f)))
static void f(int *p) { (void)p; }
static void two(int *p, int q) { (void)p; (void)q; }
static void other(long *p) { (void)p; }
#if CASE == 0
CU int file_scope;
#elif CASE == 1
static void g(CU int parameter) { (void)parameter; }
#elif CASE == 2
struct s { CU int member; };
#endif
void h(void)
{
#if CASE == 3
	static CU int kept;
#elif CASE == 4
	extern CU int elsewhere;
#elif CASE == 5
	typedef CU int alias;
#elif CASE == 6
	CU int function(void);
#elif CASE == 7
	__attribute__((cleanup(none))) int a;
#elif CASE == 8
	__attribute__((cleanup(two))) int b;
#elif CASE == 9
	__attribute__((cleanup(other))) int c;
#elif CASE == 10
	__attribute__((cleanup)) int d;
#endif
}
