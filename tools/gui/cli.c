/* SPDX-License-Identifier: GPL-3.0-or-later */
/* cli.c - the tools of the command line of tools/gui (cli.h), which xmb runs before it opens a window */
#include "port.h"
#include "cli.h"
#include "cmk.h"
#include "front.h"
#include "isa.h"
#include "mach.h"
#include "sync.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

void cli_usage(FILE *f, const char *prog)
{
	const char *p = prog;
	fprintf(f,
		"       %s --build MACHINE [MODE] [--src DIR] [--out DIR] [--jobs N] [--vk-limits spec|device]\n"
		"           [--configure-only] [-D NAME=VALUE]...  build kit.<console>.<model>.<mode> without CMake\n"
		"       %s --options MACHINE [MODE] [--format lh|gui|panel] [-D NAME=VALUE]...  the cache entries\n"
		"           the CMake files define (lh: as cmake -LH lists them)\n"
		"       %s --list [--src DIR]                 the consoles and their modes\n"
		"       %s --describe MACHINE [MODE] [--src DIR]   a console, its kit and its parts\n"
		"       %s --machine-options MACHINE FEATURES   the console's own options, read from its description\n"
		"       %s --accuracy MACHINE [MODE] [--src DIR]   the accuracy preset and its CMake options\n"
		"       %s --isa-list ISA|all                 the reading of src/isa: each ISA's entries\n"
		"       %s --sync [ensure|clone|update|status|branches] [--src DIR] [--url URL] [--branch NAME]\n"
		"           [--depth N]                       clone or update the source tree with libgit2: the branch\n"
		"                                              NAME (main) only, its last N commits (1; 0: all, as a\n"
		"                                              local URL needs); branches lists the remote's\n"
		"       %s -P SCRIPT | -E COMMAND...          the build's own `cmake -P` and `cmake -E`\n"
		"       %s --unknown FILE...                 the commands of CMake files that this program cannot do\n"
		"The source tree is --src, else the working folder or one above it that has src/sys, else ./src or\n"
		"<program>/src, else the tree the program was built in. The build folder is --out, else\n"
		"SRC/build-kit/MACHINE.MODE.\n",
		p, p, p, p, p, p, p, p, p, p);
}

/* the tool's word, if ARG is one */
static int is_tool(const char *s)
{
	static const char *const tools[] = {"--build",	  "--options", "--list", "--describe", "--machine-options",
					    "--accuracy", "--isa-list", "--sync"};
	for (unsigned i = 0; i < sizeof tools / sizeof tools[0]; i++)
		if (!strcmp(s, tools[i]))
			return 1;
	return 0;
}

static int need_tree(const char *prog, const char *src)
{
	if (is_tree(src))
		return 0;
	fprintf(stderr, "%s: %s is not an xspe source tree (no CMakeLists.txt and src/sys): give --src\n", prog, src);
	return 1;
}

static int isa_list(const char *src, const char *which)
{
	char(*names)[32];
	int n = isa_names(src, &names);
	for (int i = 0; i < n; i++) {
		if (strcmp(which, "all") && strcmp(which, names[i]))
			continue;
		Isa isa;
		isa_load(src, names[i], &isa);
		printf("%-8s %5d entries %5d read  %s\n", names[i], isa.n, isa.nread, isa.unread);
		if (strcmp(which, "all")) {
			printf("  %s\n", isa.notes);
			for (int k = 0; k < isa.n; k++)
				printf("  %s %s:%d [%s] %s%s\n", isa.v[k].name, isa.files[isa.v[k].file], isa.v[k].line,
				       isa.v[k].section, isa.v[k].enc[0] ? isa.v[k].enc : "UNREAD: ", isa.v[k].unread);
		}
		isa_free(&isa);
	}
	free(names);
	return 0;
}

static int mach_print(const char *src)
{
	MachInfo *ms;
	int n = mach_list(src, &ms);
	for (int i = 0; i < n; i++) {
		char modes[16] = "";
		for (int k = 0; k < ms[i].nmodes; k++)
			snprintf(modes + strlen(modes), sizeof modes - strlen(modes), "%s%s", k ? "," : "", ms[i].modes[k]);
		int sk = ms[i].refused[0] && !strstr(ms[i].title, "skeleton");
		printf("%-10s %-12s %s%s\n", ms[i].name, modes, ms[i].title, sk ? " (a skeleton)" : "");
	}
	free(ms);
	return 0;
}

int cli_run(int argc, char **argv, const char *prog, const char *self)
{
	/* the build calls this program as cmake: -P SCRIPT, -E COMMAND, and -DNAME=VALUE... -P SCRIPT */
	if (argc > 1 && argv[1][0] == '-' && argv[1][1] && strchr("DPE", argv[1][1]))
		return cmk_main(argc, argv, self);
	if (argc > 1 && !strcmp(argv[1], "--unknown"))
		return cmk_unknown(argc - 2, argv + 2);
	int tool = 0;
	for (int i = 1; i < argc && !tool; i++)
		tool = is_tool(argv[i]);
	if (!tool)
		return -1;
	const char *src = NULL, *out = NULL, *machine = NULL, *mode = NULL, *vk = "spec", *optfmt = NULL;
	const char *mopt_m = NULL, *mopt_f = NULL, *isalist = NULL, *acc_m = NULL, *acc_mode = NULL;
	const char *sync_act = NULL, *sync_url = NULL, *sync_branch = NULL;
	int sync_depth = XSPE_SYNC_DEPTH;
	int jobs = 0, vkset = 0, cfg = 0, list = 0, desc = 0, build = 0, ndefs = 0, rc = 2;
	const char **defs = calloc((size_t)argc + 1, sizeof *defs);
	for (int i = 1; i < argc; i++) {
		const char *s = argv[i];
		int more = i + 1 < argc;
		if (!strcmp(s, "--src") && more) {
			src = argv[++i];
		} else if (!strcmp(s, "--out") && more) {
			out = argv[++i];
		} else if (!strcmp(s, "--jobs") && more) {
			jobs = atoi(argv[++i]);
		} else if (!strcmp(s, "--vk-limits") && more) {
			vk = argv[++i], vkset = 1;
		} else if (!strncmp(s, "-D", 2) && (s[2] || more)) {
			const char *d = s[2] ? s + 2 : argv[++i];
			if (!strchr(d, '=')) {
				fprintf(stderr, "%s: -D wants NAME=VALUE, not %s\n", prog, d);
				goto out;
			}
			defs[ndefs++] = d;
		} else if (!strcmp(s, "--configure-only")) {
			cfg = 1;
		} else if (!strcmp(s, "--list")) {
			list = 1;
		} else if (!strcmp(s, "--isa-list") && more) {
			isalist = argv[++i];
		} else if ((!strcmp(s, "--build") || !strcmp(s, "--describe")) && more) {
			*(s[2] == 'b' ? &build : &desc) = 1;
			machine = argv[++i];
			if (i + 1 < argc && argv[i + 1][0] != '-')
				mode = argv[++i];
		} else if (!strcmp(s, "--options") && more) {
			build = 1;
			machine = argv[++i];
			if (i + 1 < argc && argv[i + 1][0] != '-')
				mode = argv[++i];
			optfmt = optfmt ? optfmt : "lh";
			vkset = vkset ? vkset : 2;
		} else if (!strcmp(s, "--format") && more) {
			optfmt = argv[++i];
		} else if (!strcmp(s, "--machine-options") && i + 2 < argc) {
			mopt_m = argv[++i];
			mopt_f = argv[++i];
		} else if (!strcmp(s, "--accuracy") && more) {
			acc_m = argv[++i];
			if (i + 1 < argc && argv[i + 1][0] != '-')
				acc_mode = argv[++i];
		} else if (!strcmp(s, "--sync")) {
			sync_act = i + 1 < argc && argv[i + 1][0] != '-' ? argv[++i] : "ensure";
		} else if (!strcmp(s, "--url") && more) {
			sync_url = argv[++i];
		} else if (!strcmp(s, "--branch") && more) {
			sync_branch = argv[++i];
		} else if (!strcmp(s, "--depth") && more) {
			char *end;
			long d = strtol(argv[++i], &end, 10);
			if (*end || d < 0 || d > 1000000) {
				fprintf(stderr, "%s: --depth %s: a number of commits, 0 (all of them) or more\n", prog, argv[i]);
				goto out;
			}
			sync_depth = (int)d;
		} else {
			fprintf(stderr, "%s: %s is not an option of the tools\n", prog, s);
			fprintf(stderr, "usage:\n");
			cli_usage(stderr, prog);
			goto out;
		}
	}
	char srcbuf[PATH_MAX];
	if (src) {
		if (resolve_src_path(src, srcbuf, sizeof srcbuf) < 0) {
			fprintf(stderr, "%s: %s: %s\n", prog, src, strerror(errno));
			rc = 1;
			goto out;
		}
	} else {
		default_src_for(self, srcbuf, sizeof srcbuf);
	}
	if (sync_act)
		rc = front_sync(sync_act, sync_url, srcbuf, sync_branch, sync_depth);
	else if (mopt_m)
		rc = front_machine_options(srcbuf, mopt_m, mopt_f);
	else if (isalist)
		rc = isa_list(srcbuf, isalist);
	else if ((rc = need_tree(prog, srcbuf)) != 0)
		;
	else if (acc_m)
		rc = front_accuracy_report(srcbuf, acc_m, acc_mode);
	else if (list)
		rc = mach_print(srcbuf);
	else if (desc) {
		char kit[256];
		char *t = mach_describe(srcbuf, machine, mode, kit, sizeof kit, NULL);
		fputs(t ? t : "", stdout);
		free(t);
		rc = kit[0] ? 0 : 1;
	} else
		rc = front_build(self, srcbuf, machine, mode, out, jobs, vk, vkset, cfg, defs, optfmt);
out:
	free(defs);
	return rc;
}
