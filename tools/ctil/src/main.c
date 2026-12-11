/* ctil driver.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *   ctil --read FILE...            print every form read (reader tests)
 *   ctil --eval [--cache DIR [--cache-max MIB]] [-P PRELUDE] FILE...
 *                                    load the CL prelude, then evaluate the
 *                                    files (evaluator tests: golden output)
 *   ctil --emit OUT.c [--cache DIR [--cache-max MIB]] [-P PRELUDE] [-R RESOLUTES] [--prefix NAME]
 *              [--engine ENGINE] FILE...
 *                                    evaluate the files, then lower every
 *                                    function reachable from the entries
 *                                    (define-entry) to C99; RESOLUTES is a
 *                                    comma-separated list (default unix,
 *                                    none with --engine);
 *                                    NAME_ starts every C name the code
 *                                    shares with the resolutes (default kit);
 *                                    ENGINE: the entries of that engine
 *                                    instead (define-engine-entry), with
 *                                    their table for ctil's evaluator
 *                                    (engine.h, docs/ctil.md "Engines")
 *
 *   @FILE                          read whitespace-separated arguments from
 *                                    FILE (single/double quotes kept, @FILE
 *                                    may nest up to 8 levels)
 *
 * --cache DIR: a run with the same inputs as one DIR keeps takes its output from there and evaluates
 * nothing; another is kept there when it ends well (runcache.c). --cache-max MIB: the most DIR's results
 * may take (0, the default: no limit).
 */
#include "lisp.h"
#include "lower.h"

#include <ctype.h>
#include <stdlib.h>
#include <string.h>

void lisp_init_symbols(void);
extern const char *ctil_prefix;
void eval_prims_init(void);

static void usage(void)
{
	fputs("usage: ctil --read FILE...\n"
	      "       ctil --eval [--cache DIR [--cache-max MIB]] [-P PRELUDE] FILE...\n"
	      "       ctil --emit OUT.c [--cache DIR [--cache-max MIB]] [-P PRELUDE] [-R RESOLUTES] [--prefix NAME]\n"
	      "                         [--engine ENGINE] FILE...\n"
	      "       @FILE reads whitespace-separated arguments from FILE (quotes kept)\n",
	      stderr);
	exit(2);
}

typedef struct {
	char **v;
	int n, cap;
} rsp_vec;

static rsp_vec rsp_owned;

static void rsp_free(void)
{
	int i;
	for (i = 0; i < rsp_owned.n; i++)
		free(rsp_owned.v[i]);
	free(rsp_owned.v);
	rsp_owned.v = NULL;
	rsp_owned.n = rsp_owned.cap = 0;
}

static void rsp_push(rsp_vec *out, char *s)
{
	if (out->n == out->cap) {
		int cap = out->cap ? out->cap * 2 : 32;
		char **v = realloc(out->v, (size_t)cap * sizeof *v);
		if (!v) {
			fputs("ctil: out of memory reading response file\n", stderr);
			exit(1);
		}
		out->v = v;
		out->cap = cap;
	}
	out->v[out->n++] = s;
}

static int rsp_space(unsigned char c)
{
	return c == ' ' || c == '\t' || c == '\r' || c == '\n' || c == '\v' || c == '\f';
}

/* read a whole @FILE into one buffer and register it for cleanup on exit */
static char *rsp_slurp(const char *path)
{
	FILE *f = fopen(path, "rb");
	char *buf = NULL;
	size_t len = 0, cap = 0;
	if (!f) {
		fprintf(stderr, "ctil: cannot open response file %s\n", path);
		exit(1);
	}
	for (;;) {
		size_t got;
		if (len + 4096 + 1 > cap) {
			size_t ncap = cap ? cap * 2 : 8192;
			char *nbuf;
			while (ncap < len + 4096 + 1)
				ncap *= 2;
			nbuf = realloc(buf, ncap);
			if (!nbuf) {
				free(buf);
				fclose(f);
				fprintf(stderr, "ctil: out of memory reading response file %s\n", path);
				exit(1);
			}
			buf = nbuf;
			cap = ncap;
		}
		got = fread(buf + len, 1, 4096, f);
		len += got;
		if (got < 4096)
			break;
	}
	if (ferror(f)) {
		free(buf);
		fclose(f);
		fprintf(stderr, "ctil: error reading response file %s\n", path);
		exit(1);
	}
	fclose(f);
	if (!buf) {
		buf = malloc(1);
		if (!buf) {
			fputs("ctil: out of memory reading response file\n", stderr);
			exit(1);
		}
	}
	buf[len] = '\0';
	rsp_push(&rsp_owned, buf);
	return buf;
}

/* expand @FILE into out; quotes (' and ") keep whitespace without altering backslashes */
static void rsp_expand_file(rsp_vec *out, const char *path, int depth)
{
	char *buf, *p;
	if (!*path) {
		fputs("ctil: empty response file '@'\n", stderr);
		exit(2);
	}
	if (depth >= 8) {
		fprintf(stderr, "ctil: response files nested past 8: %s\n", path);
		exit(2);
	}
	buf = rsp_slurp(path);
	p = buf;
	if ((unsigned char)p[0] == 0xEF && (unsigned char)p[1] == 0xBB && (unsigned char)p[2] == 0xBF)
		p += 3;
	while (*p) {
		char *tok, *w;
		char q = 0;
		while (*p && rsp_space((unsigned char)*p))
			p++;
		if (!*p)
			break;
		tok = w = p;
		while (*p) {
			if (!q) {
				if (rsp_space((unsigned char)*p)) {
					p++;
					break;
				}
				if (*p == '"' || *p == '\'')
					q = *p++;
				else
					*w++ = *p++;
			} else {
				if (*p == q) {
					p++;
					q = 0;
				} else
					*w++ = *p++;
			}
		}
		if (q) {
			fprintf(stderr, "ctil: unterminated quote in response file %s\n", path);
			exit(2);
		}
		*w = '\0';
		if (tok[0] == '@')
			rsp_expand_file(out, tok + 1, depth + 1);
		else
			rsp_push(out, tok);
	}
}

/* expand any @FILE arguments after worker_boot keeps the compact command line for Windows child workers */
static void expand_rsp(int *argcp, char ***argvp)
{
	int i, argc = *argcp;
	char **argv = *argvp;
	rsp_vec out = { NULL, 0, 0 };
	for (i = 1; i < argc; i++)
		if (argv[i][0] == '@')
			break;
	if (i == argc)
		return;
	atexit(rsp_free);
	rsp_push(&out, argv[0]);
	for (i = 1; i < argc; i++) {
		if (argv[i][0] == '@')
			rsp_expand_file(&out, argv[i] + 1, 0);
		else
			rsp_push(&out, argv[i]);
	}
	rsp_push(&out, NULL);
	*argcp = out.n - 1;
	*argvp = out.v;
	rsp_push(&rsp_owned, (char *)out.v);
}

/* --cache-max's MiB: a whole number from 0 */
static long cache_max_arg(const char *a)
{
	char *end;
	long n = strtol(a, &end, 10);
	if (!*a || *end || n < 0 || n > 1L << 30) {
		fprintf(stderr, "ctil: --cache-max %s is not a count of MiB from 0 to %ld (0: no limit)\n", a, 1L << 30);
		exit(2);
	}
	return n;
}

/* the files a run loads, in order: the prelude, the symbols' file, then FILES; and whether a kept run with
 * the same inputs gave this run's output already (runcache.c) */
static int run_taken(const char *cache, long cache_max, const char *mode, const char *out, const char *res,
		     const char *prefix, const char *prelude, int nfiles, char **files)
{
	char **all;
	int taken, k;
	if (!cache)
		return 0;
	all = malloc((size_t)(nfiles + 2) * sizeof *all);
	if (!all) {
		fprintf(stderr, "ctil: --cache %s: no memory for the list of %d files\n", cache, nfiles + 2);
		exit(1);
	}
	all[0] = (char *)prelude, all[1] = (char *)ctil_lisp_paths[1];
	for (k = 0; k < nfiles; k++)
		all[2 + k] = files[k];
	taken = runcache_take(cache, cache_max, mode, out, res, prefix, nfiles + 2, all);
	free(all);
	return taken;
}

/* a file ctil was started with: its bytes are in the run's key, not among what the Lisp read besides */
static void load_started_with(const char *path)
{
	runcache_static_load();
	load_file(path);
}

int main(int argc, char **argv)
{
	int i;
	jmp_buf top;
	if (argc < 2)
		usage();
	ctil_argv0 = argv[0];
	worker_boot(argc, argv);
	expand_rsp(&argc, &argv);
	if (argc < 2)
		usage();
	gc_init(&top);
	lisp_init_symbols();
	add_feature(":CTIL");
	ctil_err_jmp = &top;
	if (CTIL_SETJMP(top)) {
		worker_fail(ctil_err_msg); /* in a worker: the message to ctil, and the worker ends */
		fprintf(stderr, "ctil: %s\n", ctil_err_msg);
		return 1;
	}
	if (!strcmp(argv[1], "--read")) {
		SYM_VALUE(intern("*PACKAGE*")) = pkg_user->obj;
		for (i = 2; i < argc; i++) {
			L forms = read_file(argv[i]);
			for (; CONSP(forms); forms = CDR(forms)) {
				prin1(stdout, CAR(forms));
				putchar('\n');
			}
		}
		return 0;
	}
	if (!strcmp(argv[1], "--eval")) {
		const char *prelude = ctil_lisp_paths[0], *cache = NULL;
		long cache_max = 0;
		i = 2;
		for (;;) {
			if (i + 1 < argc && !strcmp(argv[i], "--cache")) {
				cache = argv[i + 1];
				i += 2;
			} else if (i + 1 < argc && !strcmp(argv[i], "--cache-max")) {
				cache_max = cache_max_arg(argv[i + 1]);
				i += 2;
			} else if (i + 1 < argc && !strcmp(argv[i], "-P")) {
				prelude = argv[i + 1];
				i += 2;
			} else
				break;
		}
		if (!worker_is_child() && run_taken(cache, cache_max, "eval", NULL, "", "", prelude, argc - i, argv + i))
			return 0;
		eval_init();
		builtins_init();
		digest_init();
		engine_init();
		worker_init();
		eval_prims_init();
		lower_init();
		load_started_with(prelude);
		load_started_with(ctil_lisp_paths[1]);
		SYM_VALUE(intern("*PACKAGE*")) = pkg_user->obj;
		for (; i < argc; i++)
			load_started_with(argv[i]);
		fflush(stdout);
		if (!worker_is_child())
			runcache_keep();
		return 0;
	}
	if (!strcmp(argv[1], "--emit") && argc >= 3) {
		const char *prelude = ctil_lisp_paths[0], *res = NULL, *outp = argv[2], *cache = NULL, *engine = NULL;
		long cache_max = 0;
		FILE *out;
		i = 3;
		for (;;) {
			if (i + 1 < argc && !strcmp(argv[i], "--cache")) {
				cache = argv[i + 1];
				i += 2;
			} else if (i + 1 < argc && !strcmp(argv[i], "--cache-max")) {
				cache_max = cache_max_arg(argv[i + 1]);
				i += 2;
			} else if (i + 1 < argc && !strcmp(argv[i], "-P")) {
				prelude = argv[i + 1];
				i += 2;
			} else if (i + 1 < argc && !strcmp(argv[i], "-R")) {
				res = argv[i + 1];
				i += 2;
			} else if (i + 1 < argc && !strcmp(argv[i], "--prefix")) {
				const char *p = argv[i + 1];
				if (!*p || isdigit((unsigned char)*p))
					usage();
				for (; *p; p++)
					if (!isalnum((unsigned char)*p) && *p != '_')
						usage();
				ctil_prefix = argv[i + 1];
				i += 2;
			} else if (i + 1 < argc && !strcmp(argv[i], "--engine")) {
				engine = argv[i + 1];
				i += 2;
			} else
				break;
		}
		if (!res)
			res = engine ? "" : "unix"; /* an engine runs inside ctil: no resolute */
		{
			/* the engine lowered is part of the run's key: the same files give another C for another */
			char mode[96];
			snprintf(mode, sizeof mode, "emit%s%.80s", engine ? " --engine " : "", engine ? engine : "");
			if (!worker_is_child() && run_taken(cache, cache_max, mode, outp, res, ctil_prefix, prelude, argc - i, argv + i))
				return 0;
		}
		eval_init();
		builtins_init();
		digest_init();
		engine_init();
		worker_init();
		eval_prims_init();
		lower_init();
		load_started_with(prelude);
		load_started_with(ctil_lisp_paths[1]);
		SYM_VALUE(intern("*PACKAGE*")) = pkg_user->obj;
		for (; i < argc; i++)
			load_started_with(argv[i]);
		fflush(stdout);
		out = fopen(worker_is_child() ? "nul" : outp, "w");
		if (!out) {
			fprintf(stderr, "ctil: cannot write %s\n", outp);
			return 1;
		}
		lower_program(out, res, engine);
		if (fclose(out) != 0) {
			fprintf(stderr, "ctil: cannot write %s\n", outp);
			return 1;
		}
		if (!worker_is_child())
			runcache_keep();
		return 0;
	}
	usage();
	return 2;
}
