/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Standalone zero-btil ISO C99 CLI driver for self-hosted ctilcore (tools/ctil/src/).
 * Links exclusively against C99 emitted by tools/ctil/src/lower.lisp and standard C99 libc. */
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
extern int64_t lw_lower_engine(void);
extern int64_t lw_length(void);
extern int64_t lw_out_byte(int64_t i);
extern int64_t lw_fail_line(void);

static const char *k_core_stub =
	"(defpackage :core (:use :cl)\n"
	"  (:export #:u8 #:u16 #:u32 #:u64 #:s8 #:s16 #:s32 #:s64\n"
	"           #:defstore #:define-engine-entry #:define-entry #:defhost\n"
	"           #:*ctil-engines* #:*ctil-hosts* #:%engine))\n"
	"(in-package :core)\n"
	"(deftype u8 () '(unsigned-byte 8))\n"
	"(deftype u16 () '(unsigned-byte 16))\n"
	"(deftype u32 () '(unsigned-byte 32))\n"
	"(deftype u64 () '(unsigned-byte 64))\n"
	"(deftype s8 () '(signed-byte 8))\n"
	"(deftype s16 () '(signed-byte 16))\n"
	"(deftype s32 () '(signed-byte 32))\n"
	"(deftype s64 () '(signed-byte 64))\n"
	"(defun %engine (x) (declare (ignore x)) nil)\n"
	"(defvar *ctil-hosts* nil)\n"
	"(defvar *ctil-engines* nil)\n"
	"(defmacro defhost (name params result &body reference)\n"
	"  `(progn\n"
	"     (setq *ctil-hosts* (cons (list ',name ',params ',result)\n"
	"                              (remove ',name *ctil-hosts* :key #'car)))\n"
	"     (defun ,name ,(mapcar #'car params)\n"
	"       (declare (ignorable ,@(mapcar #'car params)))\n"
	"       ,@(or reference '(nil)))))\n"
	"(defmacro define-entry (name cname params &body body)\n"
	"  (declare (ignore cname))\n"
	"  `(defun ,name ,params ,@body))\n"
	"(defmacro define-engine-entry (engine name c-name lambda-list &body body)\n"
	"  `(progn\n"
	"     (let ((e (assoc ',engine *ctil-engines*)))\n"
	"       (unless e\n"
	"         (setq e (list ',engine))\n"
	"         (setq *ctil-engines* (cons e *ctil-engines*)))\n"
	"       (rplacd e (cons (cons ',name ,c-name)\n"
	"                       (remove ',name (cdr e) :key #'car))))\n"
	"     (defun ,name ,lambda-list ,@body)))\n"
	"(defmacro defstore (name var &rest slots)\n"
	"  (let ((sforms\n"
	"          (mapcar (lambda (s)\n"
	"                    (let* ((sn (car s)) (sz (cadr s))\n"
	"                           (ty (or (caddr s) '(unsigned-byte 32))))\n"
	"                      (if sz\n"
	"                          (let ((n (symbol-value sz)))\n"
	"                            `(,sn nil :type (simple-array ,ty (,n))))\n"
	"                          `(,sn 0 :type ,ty))))\n"
	"                  slots)))\n"
	"    `(progn\n"
	"       (defstruct (,name (:conc-name ,(intern (format nil \"~A-\" name)))) ,@sforms)\n"
	"       (declaim (type ,name ,var))\n"
	"       (defvar ,var nil))))\n";

static void print_ev_err(const char *tag, int64_t rc)
{
	int64_t n = pr_length();
	int64_t st = (rc == 2) ? ev_err_start() : 0;
	fprintf(stderr, "ctil_selfhost: ev_load failed (rc=%lld line=%lld) on %s: ",
		(long long)rc, (long long)ev_err_line(), tag);
	for (int64_t i = st; i < n; i++)
		fputc((int)(pr_out_byte(i) & 0xFF), stderr);
	fputc('\n', stderr);
}

static int load_file(const char *path, int64_t id)
{
	FILE *f = fopen(path, "rb");
	if (!f) {
		fprintf(stderr, "ctil_selfhost: cannot open %s\n", path);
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

int main(int argc, char **argv)
{
#ifdef CTIL_PRELUDE
	const char *prelude = CTIL_PRELUDE;
#else
	const char *prelude = NULL;
#endif
#ifdef CTIL_CLSYMS
	const char *clsyms = CTIL_CLSYMS;
#else
	const char *clsyms = NULL;
#endif
	const char *emit_out = NULL;
	int emit_engine = 0;
	int core_stub = 0;
	const char *inputs[256];
	int ninputs = 0;

	for (int i = 1; i < argc; i++) {
		if (strcmp(argv[i], "--prelude") == 0 && i + 1 < argc) {
			prelude = argv[++i];
		} else if (strcmp(argv[i], "--clsyms") == 0 && i + 1 < argc) {
			clsyms = argv[++i];
		} else if (strcmp(argv[i], "--core-stub") == 0) {
			core_stub = 1;
		} else if (strcmp(argv[i], "--emit") == 0 && i + 1 < argc) {
			emit_out = argv[++i];
			emit_engine = 0;
		} else if (strcmp(argv[i], "--emit-engine") == 0 && i + 1 < argc) {
			emit_out = argv[++i];
			emit_engine = 1;
		} else if (strcmp(argv[i], "--eval") == 0) {
			emit_out = NULL;
		} else if (argv[i][0] == '-') {
			fprintf(stderr, "ctil_selfhost: unknown option %s\n", argv[i]);
			return 2;
		} else {
			if (ninputs >= 256) {
				fprintf(stderr, "ctil_selfhost: too many input files\n");
				return 2;
			}
			inputs[ninputs++] = argv[i];
		}
	}

	int64_t fid = 0;
	(void)ev_reset();
	if (prelude && load_file(prelude, ++fid) != 0)
		return 1;
	if (clsyms && load_file(clsyms, ++fid) != 0)
		return 1;
	(void)ev_user_package();
	if (core_stub && load_str("<core-stub>", k_core_stub, ++fid) != 0)
		return 1;
	for (int i = 0; i < ninputs; i++) {
		if (load_file(inputs[i], ++fid) != 0)
			return 1;
	}
	if (emit_out) {
		int64_t lr = emit_engine ? lw_lower_engine() : lw_lower();
		if (lr != 0) {
			fprintf(stderr, "ctil_selfhost: lowering failed (line=%lld)\n",
				(long long)lw_fail_line());
			return 1;
		}
		int64_t n = lw_length();
		FILE *out = fopen(emit_out, "wb");
		if (!out) {
			fprintf(stderr, "ctil_selfhost: cannot write %s\n", emit_out);
			return 1;
		}
		for (int64_t i = 0; i < n; i++)
			fputc((int)(lw_out_byte(i) & 0xFF), out);
		fclose(out);
	}
	return 0;
}
