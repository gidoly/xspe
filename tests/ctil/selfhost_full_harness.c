/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Standalone C99 driver for ctil_selfhost_full (ALL 12 ctilcore files lowered by lower.lisp).
 * Zero tools/btil/ headers or sources: runs ev_reset -> ev_load(prelude, clsyms, program) -> lw_lower()
 * inside the self-hosted compiler and writes the stage-2 lowered C99 output to argv[3]. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

extern int64_t ev_reset(void);
extern int64_t ev_new_text(void);
extern int64_t ev_file_byte(int64_t b);
extern int64_t ev_add_file(void);
extern int64_t ev_user_package(void);
extern int64_t ev_load(int64_t file_id);
extern int64_t ev_err_line(void);
extern int64_t ev_err_start(void);
extern int64_t pr_length(void);
extern int64_t pr_out_byte(int64_t i);
extern int64_t rd_text_byte(int64_t b);
extern int64_t lw_lower(void);
extern int64_t lw_length(void);
extern int64_t lw_out_byte(int64_t i);
extern int64_t lw_fail_line(void);

static void print_ev_err(const char *tag, int64_t rc)
{
	int64_t n = pr_length();
	int64_t st = (rc == 2) ? ev_err_start() : 0;
	fprintf(stderr, "selfhost_full: ev_load failed (rc=%lld line=%lld) on %s: ",
		(long long)rc, (long long)ev_err_line(), tag);
	for (int64_t i = st; i < n; i++)
		fputc((int)(pr_out_byte(i) & 0xFF), stderr);
	fputc('\n', stderr);
}

static int load_file(const char *path, int64_t id)
{
	FILE *f = fopen(path, "rb");
	if (!f) {
		fprintf(stderr, "selfhost_full: cannot open %s\n", path);
		return 1;
	}
	(void)ev_new_text();
	for (const char *p = path; *p; p++)
		(void)ev_file_byte((unsigned char)*p);
	(void)ev_add_file();
	int ch;
	while ((ch = fgetc(f)) != EOF)
		(void)rd_text_byte((unsigned char)ch);
	fclose(f);
	int64_t rc = ev_load(id);
	if (rc != 0) {
		print_ev_err(path, rc);
		return 1;
	}
	return 0;
}

static int load_str(const char *name, const char *text, int64_t id)
{
	(void)ev_new_text();
	for (const char *p = name; *p; p++)
		(void)ev_file_byte((unsigned char)*p);
	(void)ev_add_file();
	for (const char *p = text; *p; p++)
		(void)rd_text_byte((unsigned char)*p);
	int64_t rc = ev_load(id);
	if (rc != 0) {
		print_ev_err(name, rc);
		return 1;
	}
	return 0;
}

static const char *k_prog =
	"(defpackage :core (:use :cl))\n"
	"(in-package :core)\n"
	"(defmacro square (x) `(let ((v ,x)) (* v v)))\n"
	"(defstruct acc (sum 0 :type (signed-byte 64)) (cnt 0 :type (signed-byte 64)))\n"
	"(defun acc-add (a x)\n"
	"  (declare (type acc a) (type (signed-byte 64) x))\n"
	"  (setf (acc-sum a) (+ (acc-sum a) (square x))\n"
	"        (acc-cnt a) (+ (acc-cnt a) 1))\n"
	"  (acc-sum a))\n"
	"(defun main ()\n"
	"  (let ((a (make-acc)))\n"
	"    (dotimes (i 6)\n"
	"      (acc-add a (+ i 1)))\n"
	"    (host-write-dec (acc-sum a)) (host-newline)\n"
	"    (host-write-dec (acc-cnt a)) (host-newline))\n"
	"  0)\n";

int main(int argc, char **argv)
{
	if (argc < 4) {
		fprintf(stderr, "usage: %s <prelude.lisp> <clsyms.lisp> <out.c>\n", argv[0]);
		return 1;
	}
	(void)ev_reset();
	if (load_file(argv[1], 1) != 0)
		return 1;
	if (load_file(argv[2], 2) != 0)
		return 1;
	(void)ev_user_package();
	if (load_str("<prog>", k_prog, 3) != 0)
		return 1;
	int64_t lr = lw_lower();
	if (lr != 0) {
		fprintf(stderr, "selfhost_full: lw_lower failed (line=%lld)\n", (long long)lw_fail_line());
		return 1;
	}
	int64_t n = lw_length();
	FILE *out = fopen(argv[3], "wb");
	if (!out) {
		fprintf(stderr, "selfhost_full: cannot write %s\n", argv[3]);
		return 1;
	}
	for (int64_t i = 0; i < n; i++)
		fputc((int)(lw_out_byte(i) & 0xFF), out);
	fclose(out);
	printf("PASS: self-hosted full 12-file ctilcore emitted %lld bytes of stage-2 C99\n", (long long)n);
	return 0;
}
