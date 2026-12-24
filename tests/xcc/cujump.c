/* SPDX-License-Identifier: GPL-3.0-or-later */
/* jumps into the scope of an object with a cleanup, which the lowering refuses, a function each */
static void f(int *p) { (void)p; }

int forward(int k)
{
	if (k)
		goto in;
	{
		__attribute__((cleanup(f))) int a = 1;
in:
		return 0;
	}
}

int sideways(int k)
{
	{
		__attribute__((cleanup(f))) int a = 1;
		if (k)
			goto in;
	}
	{
		__attribute__((cleanup(f))) int b = 2;
in:
		return 0;
	}
}

int into_case(int k)
{
	switch (k) {
		__attribute__((cleanup(f))) int a;
	case 1:
		return 1;
	}
	return 0;
}

int into_default(int k)
{
	switch (k) {
	case 0: ;
		__attribute__((cleanup(f))) int a = 1;
	default:
		return 1;
	}
}
