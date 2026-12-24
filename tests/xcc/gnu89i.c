/* SPDX-License-Identifier: GPL-3.0-or-later */
/* gnu89.c's second file: the symbols that gnu89's inline asks of another
 * file, and a call of the one that gnu89.c's plain inline defines. */

/* gnu89.c has this as extern inline: here is the definition with a symbol */
int
both(x)
{
	return x * 2;
}

int
other_file(x)
{
	return plain(x) * 10 + both(x);
}
