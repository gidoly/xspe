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
	      "                         [--engine ENGINE] FILE...\n",
	      stderr);
	exit(2);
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
	gc_init(&top);
	lisp_init_symbols();
	add_feature(":CTIL");
	ctil_err_jmp = &top;
	if (setjmp(top)) {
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
		sat_init();
		mca_init();
		feg_init();
		fuse_init();
		rules_init();
		poly_init();
		region_init();
		holes_init();
		stoke_init();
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
		sat_init();
		mca_init();
		feg_init();
		fuse_init();
		rules_init();
		poly_init();
		region_init();
		holes_init();
		stoke_init();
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
