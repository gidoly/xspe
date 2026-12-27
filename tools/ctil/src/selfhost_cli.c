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
#ifdef CTIL_CORE_STUB
	const char *core_stub_path = CTIL_CORE_STUB;
#else
	const char *core_stub_path = NULL;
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
		} else if (strcmp(argv[i], "--core-stub-file") == 0 && i + 1 < argc) {
			core_stub_path = argv[++i];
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
	if (core_stub) {
		if (!core_stub_path) {
			fprintf(stderr, "ctil_selfhost: --core-stub requested with no stub path\n");
			return 2;
		}
		if (load_file(core_stub_path, ++fid) != 0)
			return 1;
	}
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
