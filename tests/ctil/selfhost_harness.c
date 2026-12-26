/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Standalone C99 verification harness for self-hosted ctilcore (heap+ival+read+rdnum+print).
 * Zero tools/btil/ headers or sources: links directly against C99 emitted by lower.lisp. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

extern int64_t rd_reset(void);
extern int64_t rd_text_byte(int64_t b);
extern int64_t rd_read_all(void);
extern int64_t rd_failed(void);
extern int64_t rd_ntop(void);
extern int64_t rd_top(int64_t i);
extern int64_t pr_reset(void);
extern int64_t pr_print(int64_t h);
extern int64_t pr_out_byte(int64_t i);

static int check_roundtrip(const char *input, const char *expected)
{
	char buf[4096];
	size_t n = strlen(input);
	size_t pos = 0;

	(void)rd_reset();
	for (size_t i = 0; i < n; i++)
		(void)rd_text_byte((unsigned char)input[i]);
	(void)rd_read_all();
	if (rd_failed() != 0) {
		fprintf(stderr, "FAIL: rd_failed=%lld on input: %s\n", (long long)rd_failed(), input);
		return 1;
	}
	int64_t ntop = rd_ntop();
	for (int64_t k = 0; k < ntop; k++) {
		if (k > 0 && pos + 1 < sizeof(buf))
			buf[pos++] = '\n';
		(void)pr_reset();
		int64_t plen = pr_print(rd_top(k));
		for (int64_t j = 0; j < plen && pos + 1 < sizeof(buf); j++)
			buf[pos++] = (char)(pr_out_byte(j) & 0xFF);
	}
	buf[pos] = '\0';
	if (strcmp(buf, expected) != 0) {
		fprintf(stderr, "FAIL mismatch on input: %s\n  got:      [%s]\n  expected: [%s]\n",
			input, buf, expected);
		return 1;
	}
	return 0;
}

int main(void)
{
	int err = 0;
	err |= check_roundtrip("(+ 1 2 3)", "(+ 1 2 3)");
	err |= check_roundtrip("(defun f (x) (let ((y -42)) (+ x y)))",
			       "(DEFUN F (X) (LET ((Y -42)) (+ X Y)))");
	err |= check_roundtrip("123456789012345678901234567890 -99999999999999999999999",
			       "123456789012345678901234567890\n-99999999999999999999999");
	err |= check_roundtrip("\"hello world\" #(10 20 30) 'foo :bar",
			       "\"hello world\"\n#(10 20 30)\n'FOO\n:BAR");
	err |= check_roundtrip("#xDEADBEEF #b101010 (a . (b . (c . nil)))",
			       "3735928559\n42\n(A B C)");
	if (err != 0)
		return 1;
	printf("PASS: self-hosted ctilcore reader+printer+bignum round-tripped all cases\n");
	return 0;
}
