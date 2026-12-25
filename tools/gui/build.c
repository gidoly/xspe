/* SPDX-License-Identifier: GPL-3.0-or-later
   build.c: a kit built without the cmake binary (README.md, "How a kit is built without CMake").

   1. The build's own CMakeLists.txt runs in cmk.c, the GUI's reader of the CMake language, with the cache that a
      first `cmake -S SRC -B OUT -DXSPE_MACHINE=... -DXSPE_MODE=...` has. It decides what CMake decides: the
      switches and the areas of the machine (src/files.cmake, cmake/switch.cmake), the generated files of
      <build>/gen (cmake/vklimits.cmake, hostcpu.cmake, hostgpu.cmake, ps3.cmake...), the targets ctil and kit
      and their custom commands (tools/ctil/CMakeLists.txt, cmake/kit.cmake).
   2. The target kit is built here, as a generator such as Ninja would: its dependencies first, each custom
      command when an input is newer than its output, each C source compiled to an object when it or a header
      changed (the compiler's -MD list), the objects linked with the system's cc. The jobs run at once up to
      --jobs. Each command goes to stdout before it runs, and its output follows.

   What CMake would do and the GUI does not: FFmpeg (XSPE_MEDIA_HOST=ffmpeg, built from cpmfile.json's pins by
   cmake/ffmpeg.cmake through CPM) is left out (none), so the kit has no media decoders; the tests are not configured. */
#include "port.h"
#include "build.h"
#include "cmk.h"
#include "mach.h"
#include "proc.h"
#include "prog.h"
#include "../state/state.h"

#include <dirent.h>
#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/utsname.h>
#include <sys/wait.h>
#include "spawn.h"
#include <time.h>
#include <unistd.h>

#ifndef GUI_SRC
#define GUI_SRC ""
#endif
#ifndef GUI_VERSION
#define GUI_VERSION "unknown"
#endif

/* ---- the log ---- */

static void say(void *user, const char *kind, const char *text)
{
	(void)user;
	if (!strcmp(kind, "STATUS"))
		printf("-- %s\n", text);
	else if (!strcmp(kind, "COMMAND"))
		printf("$ %s\n", text);
	else if (!strcmp(kind, "WARNING") || !strcmp(kind, "AUTHOR_WARNING") || !strcmp(kind, "DEPRECATION"))
		printf("warning: %s\n", text);
	else
		printf("%s\n", text);
	fflush(stdout);
}

static void print_argv(char *const *argv, const char *dir)
{
	(void)dir;
	fputs("$", stdout);
	for (; *argv; argv++) {
		const char *a = *argv;
		int plain = *a != 0;
		for (const char *p = a; *p && plain; p++)
			plain = !strchr(" \t\n'\"\\$`;&|<>()*?[]{}#~", *p);
		if (plain)
			printf(" %s", a);
		else {
			fputs(" '", stdout);
			for (const char *p = a; *p; p++)
				if (*p == '\'')
					fputs("'\\''", stdout);
				else
					putchar(*p);
			putchar('\'');
		}
	}
	putchar('\n');
	fflush(stdout);
}

/* ---- files ---- */

#ifdef __DJGPP__
struct timespec {
	time_t tv_sec;
	long tv_nsec;
};
#endif

static int mtime(const char *path, struct timespec *t)
{
	struct stat st;
	if (stat(path, &st))
		return -1;
#if defined(_WIN32) || defined(__DJGPP__)
	/* Windows' and DJGPP's stat give whole seconds */
	t->tv_sec = st.st_mtime, t->tv_nsec = 0;
#elif defined(__APPLE__)
	*t = st.st_mtimespec;
#else
	*t = st.st_mtim;
#endif
	return 0;
}

static int newer(struct timespec a, struct timespec b)
{
	return a.tv_sec > b.tv_sec || (a.tv_sec == b.tv_sec && a.tv_nsec > b.tv_nsec);
}

static char *readall(const char *path)
{
	FILE *f = fopen(path, "rb");
	if (!f)
		return NULL;
	size_t cap = 4096, n = 0;
	char *s = xmalloc(cap);
	size_t r;
	while ((r = fread(s + n, 1, cap - n - 1, f)) > 0) {
		n += r;
		if (cap - n < 2)
			s = xrealloc(s, cap *= 2);
	}
	s[n] = 0;
	fclose(f);
	return s;
}

static void mkdirs(const char *path)
{
	char *p = xstrdup(path);
	for (char *s = p + 1; *s; s++)
		if (*s == '/') {
			*s = 0;
			mkdir(p, 0700);
			*s = '/';
		}
	mkdir(p, 0700);
	free(p);
}

static void parent_dir(const char *path)
{
	char *d = xstrdup(path);
	char *s = strrchr(d, '/');
	if (s && s != d) {
		*s = 0;
		mkdirs(d);
	}
	free(d);
}

static char *cat(const char *a, const char *b, const char *c)
{
	size_t n = strlen(a) + strlen(b) + (c ? strlen(c) : 0) + 1;
	char *s = xmalloc(n);
	snprintf(s, n, "%s%s%s", a, b, c ? c : "");
	return s;
}

static char *argv_text(const Strs *a)
{
	return list_join(a, "\n");
}

/* ---- the graph ---- */

enum { N_RULE, N_COMPILE, N_LINK, N_CUSTOM, N_GROUP };
enum { S_WAIT, S_RUN, S_DONE, S_FAILED };

typedef struct Node {
	int kind, state;
	Rule *rule;
	Target *tg;
	char *src, *out, *stamp, *depfile;
	struct Node **deps;
	size_t ndeps;
	struct Node **after; /* order only: built first, their files' times not compared */
	size_t nafter;
	Strs *cmds;
	size_t ncmds, next;
	char **dirs;
	Strs objs; /* N_LINK, N_GROUP: the objects */
	Proc pid;
	int ran;
	size_t step_idx;
	uint64_t start_ms;
} Node;

typedef struct {
	Cmk *m;
	const BuildOpts *o;
	Node **nodes;
	size_t nnodes;
	Strs launcher;
	char *cc;
	char *cflags_type;
	char *std;
} Graph;

static Node *node_new(Graph *g, int kind)
{
	Node *n = xmalloc(sizeof *n);
	memset(n, 0, sizeof *n);
	n->kind = kind;
	g->nodes = xrealloc(g->nodes, (g->nnodes + 1) * sizeof *g->nodes);
	g->nodes[g->nnodes++] = n;
	return n;
}

static void dep_add(Node *n, Node *d, int order_only)
{
	if (!d || d == n)
		return;
	Node ***l = order_only ? &n->after : &n->deps;
	size_t *k = order_only ? &n->nafter : &n->ndeps;
	for (size_t i = 0; i < *k; i++)
		if ((*l)[i] == d)
			return;
	*l = xrealloc(*l, (*k + 1) * sizeof **l);
	(*l)[(*k)++] = d;
}

static void cmd_add(Node *n, Strs *argv, const char *dir)
{
	n->cmds = xrealloc(n->cmds, (n->ncmds + 1) * sizeof *n->cmds);
	n->dirs = xrealloc(n->dirs, (n->ncmds + 1) * sizeof *n->dirs);
	n->cmds[n->ncmds] = *argv;
	n->dirs[n->ncmds] = dir ? xstrdup(dir) : NULL;
	n->ncmds++;
	memset(argv, 0, sizeof *argv);
}

static Node *target_node(Graph *g, Target *t);

/* how the system's C compiler makes a shared library, and its name (CMake's Modules/Platform/Darwin.cmake, and
   CMakeCInformation.cmake for the ELF systems) */
#ifdef __APPLE__
#define SHLIB_SUFFIX ".dylib"
#else
#define SHLIB_SUFFIX ".so"
#endif
#ifdef _WIN32 /* as CMake names it; the compiler puts .exe only behind a name without a dot, not behind a kit's */
#define EXE_SUFFIX ".exe"
#else
#define EXE_SUFFIX ""
#endif

static const char *prop_or(Graph *g, const Target *t, const char *name, const char *none)
{
	const char *v = cmk_target_prop(g->m, t, name);
	return v ? v : none;
}

/* the name of a target's file: OUTPUT_NAME, with lib and the system's suffix for a shared library */
static char *target_name(Graph *g, Target *t)
{
	int sh = t->kind == TGT_SHARED;
	return cat(prop_or(g, t, "PREFIX", sh ? "lib" : ""), t->output_name ? t->output_name : t->name,
		   prop_or(g, t, "SUFFIX", sh ? SHLIB_SUFFIX : t->kind == TGT_EXE ? EXE_SUFFIX : ""));
}

static char *target_file(Graph *g, Target *t)
{
	char *name = target_name(g, t);
	const char *dir = prop_or(g, t, t->kind == TGT_SHARED ? "LIBRARY_OUTPUT_DIRECTORY" : "RUNTIME_OUTPUT_DIRECTORY", "");
	char *in = path_is_abs(dir) ? xstrdup(dir) : *dir ? cat(t->bindir, "/", dir) : xstrdup(t->bindir);
	char *f = cat(in, "/", name);
	free(in), free(name);
	return f;
}

#ifdef __APPLE__
static int prop_is_true(const char *s)
{
	char b[8];
	size_t i = 0;
	for (; s[i] && i + 1 < sizeof b; i++)
		b[i] = (char)toupper((unsigned char)s[i]);
	b[i] = 0;
	return !strcmp(b, "ON") || !strcmp(b, "TRUE") || !strcmp(b, "YES") || !strcmp(b, "1");
}
#endif

/* the link's words that make a shared library: Mach-O's install name is INSTALL_NAME_DIR's when the build has it
   (BUILD_WITH_INSTALL_NAME_DIR), else @rpath's; ELF's is the soname */
static void shared_link(Graph *g, Target *t, Strs *a)
{
	char *name = target_name(g, t);
#ifdef __APPLE__
	const char *own = prop_or(g, t, "BUILD_WITH_INSTALL_NAME_DIR", "OFF");
	const char *dir = !prop_is_true(own) ? "@rpath" : prop_or(g, t, "INSTALL_NAME_DIR", "@rpath");
	size_t n = strlen(dir);
	char *id = cat(dir, n && dir[n - 1] != '/' ? "/" : "", name);
	strs_push(a, "-dynamiclib");
	strs_push(a, "-Wl,-headerpad_max_install_names");
	strs_push(a, "-install_name");
#else
	char *id = cat("-Wl,-soname,", name, NULL);
	strs_push(a, "-shared");
#endif
	strs_push(a, id);
	free(id), free(name);
}

/* the generator expressions the build uses: $<TARGET_FILE:t>, $<TARGET_OBJECTS:t> (as a list), $<CONFIG> */
static int genex(Graph *g, Node *n, const char *s, Strs *out)
{
	if (!strstr(s, "$<")) {
		strs_push(out, s);
		return 0;
	}
	if (!strncmp(s, "$<TARGET_OBJECTS:", 17)) {
		char *name = xstrdup(s + 17);
		char *e = strchr(name, '>');
		if (e)
			*e = 0;
		Target *t = cmk_target(g->m, name);
		if (!t) {
			printf("error: $<TARGET_OBJECTS:%s>: no such target\n", name);
			free(name);
			return -1;
		}
		Node *tn = target_node(g, t);
		dep_add(n, tn, 0);
		for (size_t i = 0; i < tn->objs.n; i++)
			strs_push(out, tn->objs.v[i]);
		free(name);
		return 0;
	}
	char buf[PATH_MAX * 2];
	size_t k = 0;
	for (const char *p = s; *p;) {
		if (!strncmp(p, "$<TARGET_FILE:", 14)) {
			const char *b = p + 14, *e = strchr(b, '>');
			if (!e)
				break;
			char *name = strndup(b, (size_t)(e - b));
			Target *t = cmk_target(g->m, name);
			if (!t) {
				printf("error: $<TARGET_FILE:%s>: no such target\n", name);
				free(name);
				return -1;
			}
			dep_add(n, target_node(g, t), 0);
			char *f = target_file(g, t);
			k += (size_t)snprintf(buf + k, sizeof buf - k, "%s", f);
			free(f);
			free(name);
			p = e + 1;
		} else if (!strncmp(p, "$<CONFIG>", 9)) {
			k += (size_t)snprintf(buf + k, sizeof buf - k, "RelWithDebInfo");
			p += 9;
		} else if (!strncmp(p, "$<", 2)) {
			printf("error: the generator expression in \"%s\" is not read here\n", s);
			return -1;
		} else if (k + 1 < sizeof buf)
			buf[k++] = *p++, buf[k] = 0;
		else
			break;
	}
	buf[k < sizeof buf ? k : sizeof buf - 1] = 0;
	strs_push(out, buf);
	return 0;
}

static Node *rule_node(Graph *g, Rule *r);

/* a custom command's argument list: a target's name as the program is its file */
static int custom_argv(Graph *g, Node *n, const Strs *in, Strs *out)
{
	for (size_t i = 0; i < in->n; i++) {
		if (i == 0) {
			Target *t = cmk_target(g->m, in->v[0]);
			if (t && t->kind == TGT_EXE) {
				dep_add(n, target_node(g, t), 0);
				char *f = target_file(g, t);
				strs_push(out, f);
				free(f);
				continue;
			}
		}
		if (genex(g, n, in->v[i], out))
			return -1;
	}
	return 0;
}

/* DEPENDS: a file of another rule, a target (an executable's file; a custom target only orders), a file */
static void depends_add(Graph *g, Node *n, const Strs *deps)
{
	for (size_t i = 0; i < deps->n; i++) {
		const char *d = deps->v[i];
		Target *t = strchr(d, '/') ? NULL : cmk_target(g->m, d);
		if (t) {
			dep_add(n, target_node(g, t), t->kind == TGT_CUSTOM);
			continue;
		}
		Rule *r = cmk_rule_for(g->m, d);
		if (r)
			dep_add(n, rule_node(g, r), 0);
	}
}

static unsigned long hash_str(const char *s)
{
	unsigned long h = 5381;
	while (*s)
		h = h * 33 ^ (unsigned char)*s++;
	return h;
}

static Node *rule_node(Graph *g, Rule *r)
{
	for (size_t i = 0; i < g->nnodes; i++)
		if (g->nodes[i]->rule == r)
			return g->nodes[i];
	Node *n = node_new(g, N_RULE);
	n->rule = r;
	char name[64];
	snprintf(name, sizeof name, "/gui/stamps/%lx", hash_str(r->outputs.n ? r->outputs.v[0] : "?"));
	n->stamp = cat(g->o->out, name, NULL);
	for (size_t k = 0; k < r->ncmds; k++) {
		Strs a = {0};
		if (custom_argv(g, n, &r->cmds[k], &a)) {
			n->state = S_FAILED;
			strs_free(&a);
			continue;
		}
		cmd_add(n, &a, r->workdir);
	}
	depends_add(g, n, &r->depends);
	return n;
}

/* what the C compiler makes an object of: C, and macOS's Objective-C (the Metal host) */
static int is_c(const char *s)
{
	size_t n = strlen(s);
	return n > 2 && (!strcmp(s + n - 2, ".c") || !strcmp(s + n - 2, ".m"));
}

/* the words of S, which spaces part */
static void words(const char *s, Strs *out)
{
	char *t = xstrdup(s ? s : "");
	for (char *w = strtok(t, " "); w; w = strtok(NULL, " "))
		strs_push(out, w);
	free(t);
}

static char *obj_path(Graph *g, Target *t, const char *src)
{
	char *rel = xstrdup(src[0] == '/' ? src + 1 : src);
	for (char *p = rel; *p; p++)
		if (*p == '/' || (GUI_PATH_DOS && (*p == '\\' || *p == ':'))) /* on Windows D:\... and D:/... */
			*p = '_';
	char *dir = cat(g->o->out, "/gui/obj/", t->name);
	char *o = cat(dir, "/", rel);
	char *r = cat(o, ".o", NULL);
	free(rel), free(dir), free(o);
	return r;
}

static Node *target_node(Graph *g, Target *t)
{
	for (size_t i = 0; i < g->nnodes; i++)
		if (g->nodes[i]->tg == t && (g->nodes[i]->kind == N_LINK || g->nodes[i]->kind == N_CUSTOM ||
					     g->nodes[i]->kind == N_GROUP))
			return g->nodes[i];
	if (t->kind == TGT_CUSTOM) {
		Node *n = node_new(g, N_CUSTOM);
		n->tg = t;
		if (!strcmp(t->name, "Threads::Threads"))
			return n;
		for (size_t k = 0; k < t->ncmds; k++) {
			Strs a = {0};
			if (custom_argv(g, n, &t->cmds[k], &a)) {
				n->state = S_FAILED;
				strs_free(&a);
				continue;
			}
			if (a.n)
				cmd_add(n, &a, t->workdir);
			else
				strs_free(&a);
		}
		depends_add(g, n, &t->cdepends);
		for (size_t i = 0; i < t->deps.n; i++) {
			Target *d = cmk_target(g->m, t->deps.v[i]);
			if (d)
				dep_add(n, target_node(g, d), 1);
		}
		return n;
	}
	Node *n = node_new(g, t->kind == TGT_EXE || t->kind == TGT_SHARED ? N_LINK : N_GROUP);
	n->tg = t;
	/* what the target waits for: its add_dependencies, and the rules that make its generated sources */
	Node *pre = node_new(g, N_GROUP);
	for (size_t i = 0; i < t->deps.n; i++) {
		Target *d = cmk_target(g->m, t->deps.v[i]);
		if (d)
			dep_add(pre, target_node(g, d), 1);
	}
	Strs srcs = {0};
	for (size_t i = 0; i < t->srcs.n; i++)
		if (genex(g, n, t->srcs.v[i], &srcs)) {
			n->state = S_FAILED;
			break;
		}
	for (size_t i = 0; i < srcs.n; i++) {
		Rule *r = cmk_rule_for(g->m, srcs.v[i]);
		if (r)
			dep_add(pre, rule_node(g, r), 0);
	}
	/* the libraries' objects and options */
	Strs libs = {0}, imp_defs = {0}, imp_incs = {0}, imp_copts = {0};
	for (size_t i = 0; i < t->libs.n; i++) {
		const char *l = t->libs.v[i];
		Target *lt = cmk_target(g->m, l);
		if (lt && lt->kind == TGT_OBJLIB) {
			Node *ln = target_node(g, lt);
			dep_add(n, ln, 0);
			for (size_t k = 0; k < ln->objs.n; k++)
				strs_push(&n->objs, ln->objs.v[k]);
			for (size_t k = 0; k < lt->libs.n; k++)
				strs_push(&libs, lt->libs.v[k]);
		} else if (lt && lt->kind == TGT_IMPORTED) {
			for (size_t k = 0; k < lt->defs.n; k++)
				strs_push(&imp_defs, lt->defs.v[k]);
			for (size_t k = 0; k < lt->incs.n; k++)
				strs_push(&imp_incs, lt->incs.v[k]);
			for (size_t k = 0; k < lt->copts.n; k++)
				strs_push(&imp_copts, lt->copts.v[k]);
			for (size_t k = 0; k < lt->libs.n; k++)
				strs_push(&libs, lt->libs.v[k]);
		} else if (lt && lt->kind == TGT_SHARED) {
			printf("error: the target %s links the shared library %s, which the GUI does not do\n", t->name, l);
			n->state = S_FAILED;
		} else if (!strcmp(l, "Threads::Threads"))
			strs_push(&libs, "-pthread");
		else if (path_is_abs(l))
			strs_push(&libs, l);
		else if (l[0] == '-') /* ("-framework Metal" is two words of the command, as CMake writes it there) */
			words(l, &libs);
		else if (strstr(l, "::")) {
			printf("error: the target %s links %s, an imported target the GUI does not make\n", t->name, l);
			n->state = S_FAILED;
		} else {
			char *x = cat("-l", l, NULL);
			strs_push(&libs, x);
			free(x);
		}
	}
	const char *dirc = cmk_get(g->m, "CMAKE_C_COMPILER_LAUNCHER");
	(void)dirc;
	for (size_t i = 0; i < srcs.n; i++) {
		const char *s = srcs.v[i];
		size_t sl = strlen(s);
		if (sl > 2 && !strcmp(s + sl - 2, ".o")) {
			strs_push(&n->objs, s);
			continue;
		}
		if (!is_c(s))
			continue;
		Node *c = node_new(g, N_COMPILE);
		c->tg = t;
		c->src = xstrdup(s);
		c->out = obj_path(g, t, s);
		c->depfile = cat(c->out, ".d", NULL);
		c->stamp = cat(c->out, ".cmd", NULL);
		dep_add(c, pre, 1);
		Strs od = {0};
		list_split(cmk_source_depends(g->m, s), &od);
		depends_add(g, c, &od);
		strs_free(&od);
		Strs a = {0};
		for (size_t k = 0; k < g->launcher.n; k++)
			strs_push(&a, g->launcher.v[k]);
		strs_push(&a, g->cc);
		if (t->kind == TGT_SHARED) {
			/* CMake's DEFINE_SYMBOL, <target>_EXPORTS as a C name */
			char *d = cat("-D", t->name, "_EXPORTS");
			for (char *p = d + 2; *p; p++)
				if (!strchr("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_", *p))
					*p = '_';
			strs_push(&a, d);
			free(d);
		}
		for (size_t k = 0; k < t->defs.n; k++) {
			char *d = cat("-D", t->defs.v[k], NULL);
			strs_push(&a, d);
			free(d);
		}
		for (size_t k = 0; k < imp_defs.n; k++) {
			char *d = cat("-D", imp_defs.v[k], NULL);
			strs_push(&a, d);
			free(d);
		}
		for (size_t k = 0; k < t->incs.n; k++) {
			Strs inc = {0};
			genex(g, c, t->incs.v[k], &inc);
			for (size_t j = 0; j < inc.n; j++) {
				char *d = cat("-I", inc.v[j], NULL);
				strs_push(&a, d);
				free(d);
			}
			strs_free(&inc);
		}
		for (size_t k = 0; k < imp_incs.n; k++) {
			char *d = cat("-I", imp_incs.v[k], NULL);
			strs_push(&a, d);
			free(d);
		}
		list_split(g->cflags_type, &a);
		if (g->std)
			strs_push(&a, g->std);
		if (t->kind == TGT_SHARED)
			strs_push(&a, "-fPIC");
		for (size_t k = 0; k < t->copts.n; k++)
			strs_push(&a, t->copts.v[k]);
		for (size_t k = 0; k < imp_copts.n; k++)
			strs_push(&a, imp_copts.v[k]);
		list_split(cmk_source_opts(g->m, s), &a);
		strs_push(&a, "-MD");
		strs_push(&a, "-MF");
		strs_push(&a, c->depfile);
		strs_push(&a, "-o");
		strs_push(&a, c->out);
		strs_push(&a, "-c");
		strs_push(&a, s);
		cmd_add(c, &a, t->bindir);
		dep_add(n, c, 0);
		strs_push(&n->objs, c->out);
	}
	strs_free(&imp_defs);
	strs_free(&imp_incs);
	strs_free(&imp_copts);
	strs_free(&srcs);
#if defined(_WIN32) || defined(__DJGPP__)
	if (t->kind == TGT_SHARED) {
		printf("error: the target %s is a shared library, which the GUI does not make on this system\n", t->name);
		n->state = S_FAILED;
	}
#endif
	if (t->kind == TGT_EXE || t->kind == TGT_SHARED) {
		n->out = target_file(g, t);
		parent_dir(n->out);
		n->stamp = cat(g->o->out, "/gui/obj/", t->name);
		char *s2 = cat(n->stamp, ".link", NULL);
		free(n->stamp);
		n->stamp = s2;
		Strs a = {0};
		strs_push(&a, g->cc);
		list_split(g->cflags_type, &a);
		if (t->kind == TGT_SHARED)
			shared_link(g, t, &a);
		for (size_t k = 0; k < t->lopts.n; k++)
			strs_push(&a, t->lopts.v[k]);
		/* a kit by xcc has xcc's own C library: with -lm alone xcc takes the system's shared one where its
		   libm.so is (tools/xcc/README.md, "The link"), whose variable arguments it cannot all pass */
		const char *id = cmk_get(g->m, "CMAKE_C_COMPILER_ID");
		if (id && !strcmp(id, "XCC"))
			strs_push(&a, "-static");
		for (size_t k = 0; k < n->objs.n; k++)
			strs_push(&a, n->objs.v[k]);
		strs_push(&a, "-o");
		strs_push(&a, n->out);
		for (size_t k = 0; k < libs.n; k++)
			strs_push(&a, libs.v[k]);
		cmd_add(n, &a, t->bindir);
	} else
		dep_add(n, pre, 1);
	strs_free(&libs);
	return n;
}

/* ---- up to date ---- */

/* the newest of a compiler's -MD list; -1 when it cannot be read */
/* the newest time of the files PATH's dependency list names; a relative name is from DIR, where the compiler ran
   (ccache under CCACHE_BASEDIR writes the names relative to it) */
static int depfile_newest(const char *path, const char *dir, struct timespec *newest, int *missing)
{
	char *t = readall(path);
	if (!t)
		return -1;
	char *p = strchr(t, ':');
	if (!p) {
		free(t);
		return -1;
	}
	p++;
	char tok[PATH_MAX];
	for (;;) {
		while (*p == ' ' || *p == '\t' || *p == '\n' || *p == '\r' || (*p == '\\' && (p[1] == '\n' || p[1] == '\r')))
			p++;
		if (!*p)
			break;
		size_t k = 0;
		while (*p && !(*p == ' ' || *p == '\t' || *p == '\n' || *p == '\r')) {
			if (*p == '\\' && p[1] == ' ')
				p++;
			else if (*p == '\\' && (p[1] == '\n' || p[1] == '\r'))
				break;
			if (k + 1 < sizeof tok)
				tok[k++] = *p;
			p++;
		}
		tok[k] = 0;
		if (!k)
			continue;
		struct timespec m;
		char full[PATH_MAX * 2];
		if (!path_is_abs(tok) && dir && *dir)
			snprintf(full, sizeof full, "%s/%s", dir, tok);
		else
			snprintf(full, sizeof full, "%s", tok);
		if (mtime(full, &m))
			*missing = 1;
		else if (newer(m, *newest))
			*newest = m;
	}
	free(t);
	return 0;
}

static char *cmds_text(Node *n)
{
	Strs all = {0};
	for (size_t i = 0; i < n->ncmds; i++) {
		char *t = argv_text(&n->cmds[i]);
		strs_push(&all, t);
		free(t);
	}
	char *s = list_join(&all, "\n--\n");
	strs_free(&all);
	return s;
}

static int stamp_same(Node *n)
{
	char *want = cmds_text(n), *have = readall(n->stamp);
	int same = have && !strcmp(want, have);
	free(want);
	free(have);
	return same;
}

static void stamp_write(Node *n)
{
	char *t = cmds_text(n);
	parent_dir(n->stamp);
	FILE *f = fopen(n->stamp, "wb");
	if (f) {
		fputs(t, f);
		fclose(f);
	}
	free(t);
}

static Target *find_dep_target(Graph *g, const char *d)
{
	return strchr(d, '/') ? NULL : cmk_target(g->m, d);
}

/* 1 when the node has nothing to do */
static int up_to_date(Graph *g, Node *n)
{
	struct timespec made, m, newest = {0, 0};
	int missing = 0;
	if (n->kind == N_CUSTOM)
		return n->ncmds == 0;
	if (n->kind == N_GROUP)
		return 1;
	if (!stamp_same(n))
		return 0;
	if (mtime(n->stamp, &made))
		return 0;
	for (size_t i = 0; i < n->ndeps; i++)
		if (n->deps[i]->ran)
			return 0;
	if (n->kind == N_RULE) {
		Rule *r = n->rule;
		for (size_t i = 0; i < r->outputs.n; i++)
			if (mtime(r->outputs.v[i], &m))
				return 0;
		for (size_t i = 0; i < r->depends.n; i++) {
			const char *d = r->depends.v[i];
			Target *t = find_dep_target(g, d);
			if (t) {
				if (t->kind != TGT_EXE && t->kind != TGT_SHARED)
					continue;
				char *f = target_file(g, t);
				int bad = mtime(f, &m);
				free(f);
				if (bad)
					return 0;
			} else if (mtime(d, &m))
				return 0;
			if (newer(m, newest))
				newest = m;
		}
		return !newer(newest, made);
	}
	if (n->kind == N_COMPILE) {
		if (mtime(n->out, &m) || mtime(n->src, &newest))
			return 0;
		if (depfile_newest(n->depfile, n->ncmds ? n->dirs[0] : NULL, &newest, &missing) || missing)
			return 0;
		return !newer(newest, made) && !newer(newest, m);
	}
	/* N_LINK */
	if (mtime(n->out, &m))
		return 0;
	for (size_t i = 0; i < n->objs.n; i++) {
		struct timespec o;
		if (mtime(n->objs.v[i], &o) || newer(o, m))
			return 0;
	}
	return 1;
}

/* ---- running ---- */

#ifdef __DJGPP__
static int dos_status;
static Proc dos_pid;

/* the one command spawn() ran, as proc_wait_any gives a child */
static Proc wait_any_dos(const Proc *ps, int n, int *st)
{
	(void)ps, (void)n;
	*st = WEXITSTATUS(dos_status);
	return dos_pid;
}
#define proc_wait_any wait_any_dos
#endif

static Proc spawn(Strs *argv, const char *dir)
{
	strs_push(argv, "");
	free(argv->v[argv->n - 1]);
	argv->v[argv->n - 1] = NULL;
	print_argv(argv->v, dir);
#ifdef __DJGPP__
	/* DOS: the command runs to its end now (spawn.h); waitpid below gives its status */
	dos_status = dos_run(argv->v, dir, NULL);
	argv->n--;
	return dos_pid = dos_pid % 30000 + 1;
#endif
	char msg[512];
	Proc pid = proc_start(argv->v, dir, PROC_SEARCH, NULL, NULL, msg, sizeof msg);
	if (!pid)
		printf("error: %s\n", msg);
	argv->n--;
	return pid ? pid : -1;
}

static int deps_done(Node *n, int *failed)
{
	for (size_t i = 0; i < n->ndeps; i++) {
		if (n->deps[i]->state == S_FAILED)
			*failed = 1;
		if (n->deps[i]->state != S_DONE)
			return 0;
	}
	for (size_t i = 0; i < n->nafter; i++) {
		if (n->after[i]->state == S_FAILED)
			*failed = 1;
		if (n->after[i]->state != S_DONE)
			return 0;
	}
	return 1;
}

static void node_start_next(Node *n)
{
	if (n->kind == N_COMPILE || n->kind == N_LINK || n->kind == N_RULE)
		parent_dir(n->out ? n->out : n->stamp);
	if (n->kind == N_RULE)
		for (size_t i = 0; i < n->rule->outputs.n; i++)
			parent_dir(n->rule->outputs.v[i]);
	if (n->kind == N_RULE && n->next == 0 && n->rule->comment)
		printf("[%s]\n", n->rule->comment);
	if (n->kind == N_CUSTOM && n->next == 0 && n->tg->comment)
		printf("[%s]\n", n->tg->comment);
	if (n->dirs[n->next])
		mkdirs(n->dirs[n->next]);
	n->pid = spawn(&n->cmds[n->next], n->dirs[n->next]);
}

static const char *node_label(const Node *n)
{
	if (n->kind == N_RULE && n->rule && n->rule->comment)
		return n->rule->comment;
	if (n->kind == N_CUSTOM && n->tg && n->tg->comment)
		return n->tg->comment;
	const char *s = n->out ? n->out
		: n->src ? n->src
		: (n->next < n->ncmds && n->cmds[n->next].n ? n->cmds[n->next].v[0] : "step");
	size_t parent = 0, name = 0;
	path_split(s, GUI_PATH_DOS, &parent, &name);
	return s[name] ? s + name : s;
}

#define BUILD_HEARTBEAT_MS 30000

static int run_graph(Graph *g, Node *root, int jobs)
{
	(void)root;
	int running = 0, failed = 0;
	int hb_ms = BUILD_HEARTBEAT_MS;
	size_t total = 0, finished = 0;
	for (size_t i = 0; i < g->nnodes; i++)
		total += g->nodes[i]->kind != N_GROUP;
	for (;;) {
		int progress = 1;
		while (progress && !failed) {
			progress = 0;
			for (size_t i = 0; i < g->nnodes && running < jobs; i++) {
				Node *n = g->nodes[i];
				int dep_failed = 0;
				if (n->state != S_WAIT || !deps_done(n, &dep_failed)) {
					if (dep_failed && n->state == S_WAIT) {
						n->state = S_FAILED;
						progress = 1;
					}
					continue;
				}
				progress = 1;
				if (up_to_date(g, n) || n->ncmds == 0) {
					n->state = S_DONE;
					finished += n->kind != N_GROUP;
					continue;
				}
				n->state = S_RUN;
				n->next = 0;
				n->ran = 1;
				n->step_idx = finished + 1;
				n->start_ms = proc_monotonic_ms();
				printf("[%zu/%zu] ", finished + 1, total);
				node_start_next(n);
				if (n->pid < 0) {
					n->state = S_FAILED;
					failed = 1;
				} else
					running++;
			}
		}
		if (!running)
			break;
		int st = 0, timed_out = 0;
		Proc *ps = xmalloc((g->nnodes + 1) * sizeof *ps);
		int nps = 0;
		for (size_t i = 0; i < g->nnodes; i++)
			if (g->nodes[i]->state == S_RUN)
				ps[nps++] = g->nodes[i]->pid;
		Proc pid = proc_wait_any_timeout(ps, nps, hb_ms > 0 ? hb_ms : -1, &st, &timed_out);
		free(ps);
		if (timed_out) {
			uint64_t now = proc_monotonic_ms();
			const Node *oldest = NULL;
			for (size_t i = 0; i < g->nnodes; i++) {
				const Node *n = g->nodes[i];
				if (n->state == S_RUN && (!oldest || n->start_ms < oldest->start_ms))
					oldest = n;
			}
			if (oldest) {
				uint64_t elapsed = now >= oldest->start_ms ? (now - oldest->start_ms) / 1000u : 0;
				printf("still running [%zu/%zu] %s (%llus)...\n", oldest->step_idx, total,
				       node_label(oldest), (unsigned long long)elapsed);
				fflush(stdout);
			}
			continue;
		}
		if (!pid)
			break;
		for (size_t i = 0; i < g->nnodes; i++) {
			Node *n = g->nodes[i];
			if (n->state != S_RUN || n->pid != pid)
				continue;
			running--;
			int ok = st == 0;
			if (!ok) {
				const char *who = (n->kind == N_RULE && n->rule && n->rule->comment) ? n->rule->comment
					: (n->kind == N_CUSTOM && n->tg && n->tg->comment) ? n->tg->comment
					: n->out ? n->out
					: n->src ? n->src
					: (n->next < n->ncmds && n->cmds[n->next].n ? n->cmds[n->next].v[0] : "command");
				if (st >= 0 && st <= 128)
					printf("error: %s failed (exit %d)\n", who, st);
				else
					printf("error: %s ended by signal %d\n", who, st - 128);
				n->state = S_FAILED;
				failed = 1;
				break;
			}
			if (++n->next < n->ncmds && !failed) {
				node_start_next(n);
				running++;
				break;
			}
			if (n->stamp && n->kind != N_CUSTOM)
				stamp_write(n);
			n->state = S_DONE;
			finished++;
			break;
		}
		fflush(stdout);
	}
	return failed || root->state != S_DONE ? -1 : 0;
}

/* ---- the compiler ---- */

/* the folder of the compiler CC first on the PATH: on Windows its own programs, and those it makes, find their DLLs there */
static void cc_folder_first(const char *cc)
{
	size_t parent, last;
	const char *old = getenv("PATH");
	path_split(cc, GUI_PATH_DOS, &parent, &last);
	if (!GUI_PATH_DOS || !parent || (old && !strncmp(old, cc, parent) && (old[parent] == ';' || !old[parent])))
		return;
	size_t size = parent + (old ? strlen(old) : 0) + 2;
	char *path = malloc(size);
	if (!path)
		return;
	snprintf(path, size, "%.*s%s%s", (int)parent, cc, old ? ";" : "", old ? old : "");
	setenv("PATH", path, 1);
	free(path);
}

/* CMAKE_C_COMPILER_ID and CMAKE_C_COMPILER_VERSION from the compiler's own words */
static void compiler_id(const char *cc, char *id, size_t idn, char *ver, size_t vern)
{
	char *argv[] = {(char *)cc, "--version", NULL};
	char *out = NULL;
	snprintf(id, idn, "Unknown");
	snprintf(ver, vern, "0");
	if (run_capture(argv, NULL, &out, NULL, 1) != 0 || !out) {
		free(out);
		return;
	}
	if (!strncmp(out, "xcc (xspe)", 10)) /* cmake/xccid.cmake's id: tools/xcc */
		snprintf(id, idn, "XCC");
	else if (strstr(out, "clang"))
		snprintf(id, idn, strstr(out, "Apple") ? "AppleClang" : "Clang");
	else if (strstr(out, "gcc") || strstr(out, "GCC") || strstr(out, "Free Software Foundation"))
		snprintf(id, idn, "GNU");
	/* the first word of digits and dots with a dot: "version 19.1.7", "(GCC) 14.2.0" */
	for (char *p = out; *p; p++) {
		if ((p == out || p[-1] == ' ') && p[0] >= '0' && p[0] <= '9') {
			size_t k = 0;
			while ((p[k] >= '0' && p[k] <= '9') || p[k] == '.')
				k++;
			if (k && memchr(p, '.', k) && k < vern) {
				memcpy(ver, p, k);
				ver[k] = 0;
				break;
			}
		}
	}
	free(out);
}

static const char *modules_dir(const char *src, char *buf, size_t n)
{
	snprintf(buf, n, "%s/tools/gui/modules", src);
	if (access(buf, R_OK) == 0)
		return buf;
	snprintf(buf, n, "%s/tools/gui/modules", GUI_SRC);
	return buf;
}

/* ---- the kit ---- */

/* the cache entries the GUI's build sets itself whatever is asked: what it cannot do as CMake would */
static const struct {
	const char *name, *value, *why;
} fixed[] = {
	{"XSPE_MEDIA_HOST", "none",
	 "the GUI's build does not build FFmpeg (cmake/ffmpeg.cmake builds it from cpmfile.json's pins through CPM): "
	 "the kit has no media decoders"},
	{"XSPE_ENABLE_TESTING", "OFF", "the GUI's build makes the kit, not the tests (tests/*.cmake are not configured)"},
};

const char *kit_unhonoured(const char *name)
{
	for (size_t i = 0; i < sizeof fixed / sizeof *fixed; i++)
		if (!strcmp(fixed[i].name, name))
			return fixed[i].why;
	return NULL;
}

static char conf_err[1024]; /* configure's last error */

static int cc_ptr; /* the bytes of a pointer in what the compiler makes, CMake's CMAKE_SIZEOF_VOID_P */

/* CC makes a program of a small C file in OUT/CMakeFiles before the CMake files are read, as CMake's project()
   checks its compiler: one that cannot (xcc with no cbcaot or library beside it, a sandbox that refuses its
   programs) is said here with its exit status, before a check or a file of the kit. The program is not run (cc_ptr is read
   out of its file, as CMake does it). Once a process: the GPUs of
   kit_options configure again with the same compiler. With NEXT the search goes on past one that cannot, which is then no
   error. 0 when it works */
static int cc_works(const char *cc, const char *out, int next)
{
	static char done[PATH_MAX];
	static int rc;
	if (!strcmp(done, cc))
		return rc;
	char src[PATH_MAX], exe[PATH_MAX];
	snprintf(src, sizeof src, "%s/CMakeFiles/cctest.c", out);
#if defined(_WIN32) || defined(__DJGPP__) /* (the compiler would put .exe behind another name) */
	snprintf(exe, sizeof exe, "%s/CMakeFiles/cctest.exe", out);
#else
	snprintf(exe, sizeof exe, "%s/CMakeFiles/cctest", out);
#endif
	printf("-- Check for working C compiler: %s\n", cc);
	fflush(stdout);
	FILE *f = fopen(src, "w");
	static const char mark[] = "XSPE_SIZEOF_VOID_P[";
	if (!f || fprintf(f, "#include <stdio.h>\nstatic const struct {\n\tchar name[%d];\n\tchar size[3];\n} ptr = {\"%s\", "
			     "{'0' + sizeof(void *), ']', 0}};\nint main(void)\n{\n\tputs(ptr.size);\n\treturn 0;\n}\n",
			  (int)sizeof mark - 1, mark) < 0) {
		snprintf(conf_err, sizeof conf_err, "cannot write CMakeFiles/cctest.c: %s", strerror(errno));
		printf("error: %s (%s)\n", conf_err, src);
		if (f)
			fclose(f);
		return 1;
	}
	fclose(f);
	char *argv[] = {(char *)cc, "-o", exe, src, NULL};
	char *said = NULL, *wrong = NULL;
	rc = run_capture(argv, NULL, &said, &wrong, 0);
	/* gcc without a word: the cc1 that it started ended before main, as Windows found no DLL for it (0xC0000135) */
	const char *words = !said || *said || *wrong ? "its messages are above"
			    : GUI_PATH_DOS  ? "it printed nothing, as gcc does when Windows does not find a DLL of its: the whole "
					      "folder of the compiler must be there and on the PATH, not its .exe alone"
					    : "it printed nothing";
	printf("%s%s", said ? said : "", wrong ? wrong : "");
	free(said);
	free(wrong);
	if (rc && next) {
		printf("-- passed over: %s cannot make a program of CMakeFiles/cctest.c: exit status %d (%s)\n", cc, rc, words);
	} else if (rc) {
		snprintf(conf_err, sizeof conf_err, "the C compiler cannot make a program of CMakeFiles/cctest.c: exit "
			 "status %d", rc);
		printf("error: %s (%s, %s)\n", conf_err, cc, words);
	} else {
		printf("-- Check for working C compiler: %s - works\n", cc);
		cc_ptr = 0;
		f = fopen(exe, "rb");
		for (int c, k = 0; f && !cc_ptr && (c = fgetc(f)) != EOF;) {
			if (!mark[k] && (c == '2' || c == '4' || c == '8'))
				cc_ptr = c - '0';
			k = mark[k] && c == mark[k] ? k + 1 : c == mark[0];
		}
		if (f)
			fclose(f);
		if (!cc_ptr)
			printf("warning: the size of a pointer is not in the program that %s made: CMAKE_SIZEOF_VOID_P is not "
			       "set, and the CMake files take their own default for it\n", cc);
	}
	fflush(stdout);
	remove(exe);
	snprintf(done, sizeof done, "%s", cc);
	return rc;
}

/* what the search for a C compiler passed over: the first of MSYS2's or Cygwin's POSIX layer, whose programs are not
   Windows', and how many that make no program */
static struct {
	const char *out; /* cc_works' folder; none: the compiler is given by name, and not tried here */
	int first;	 /* its folder comes first on the PATH before it runs */
	char layer[PATH_MAX];
	int broken;
} cc_search;

static int cc_takes(const char *path)
{
	if (!prog_runs(path))
		return 0;
	if (cc_search.first)
		cc_folder_first(path);
	char *argv[] = {(char *)path, "-dumpmachine", NULL}, *machine = NULL;
	int layer = GUI_PATH_DOS && run_capture(argv, NULL, &machine, NULL, 1) == 0 && machine && prog_posix_layer(machine);
	free(machine);
	if (layer) {
		if (!cc_search.layer[0])
			snprintf(cc_search.layer, sizeof cc_search.layer, "%s", path);
		printf("-- passed over: %s makes programs of MSYS2 or Cygwin, not of Windows\n", path);
		return 0;
	}
	if (cc_search.out && cc_works(path, cc_search.out, 1)) {
		cc_search.broken++;
		return 0;
	}
	return 1;
}

static char *find_cc(const char *const *names, size_t n, const char *list)
{
	char out[PATH_MAX];
	for (size_t i = 0; i < n; i++)
		if (prog_find(names[i], list, GUI_PATH_DOS, cc_takes, out, sizeof out))
			return xstrdup(out);
	return NULL;
}

static char *find_xcc(const char *self)
{
	char out[PATH_MAX];
	return prog_xcc(self, getenv("PATH"), GUI_PATH_DOS, prog_runs, out, sizeof out) ? xstrdup(out) : NULL;
}

/* the archive's sdl3/ folder beside SELF (tools/dist/dist.sh): absolute path with '/' separators, or 0 */
static int find_sdl3_bundle(const char *self, char *out, size_t size)
{
	if (!self || !*self)
		return 0;
	size_t parent, last;
	path_split(self, GUI_PATH_DOS, &parent, &last);
	if (!parent)
		return 0;
	char cand[PATH_MAX], hdr[PATH_MAX], r[PATH_MAX];
	int k = snprintf(cand, sizeof cand, "%.*s%ssdl3", (int)parent, self,
			 path_sep(self[parent - 1], GUI_PATH_DOS) ? "" : "/");
	if (k < 0 || (size_t)k >= sizeof cand)
		return 0;
	k = snprintf(hdr, sizeof hdr, "%s/include/SDL3/SDL.h", cand);
	if (k < 0 || (size_t)k >= sizeof hdr || access(hdr, F_OK) != 0)
		return 0;
	const char *res = realpath(cand, r) ? r : cand;
	if (strlen(res) >= size)
		return 0;
	strcpy(out, res);
	for (char *p = out; GUI_PATH_DOS && *p; p++)
		if (*p == '\\')
			*p = '/';
	return 1;
}

/* the processor's name as CMake asks for it (its CMakeDetermineSystem.cmake): `uname -m` on Linux and macOS, `arch -s`
   on OpenBSD, and elsewhere `uname -p`, or -m where that fails. uname() has -m's alone, which FreeBSD on ppc64 gives as
   powerpc and NetBSD on arm64 as evbarm */
static void system_processor(const struct utsname *u, char *out, size_t size)
{
	char *text = NULL;
	snprintf(out, size, "%s", u->machine);
	if (!strcmp(u->sysname, "Darwin") && !strcmp(out, "Power Macintosh"))
		snprintf(out, size, "powerpc");
	if (strcmp(u->sysname, "Linux") && strcmp(u->sysname, "Darwin") && strcmp(u->sysname, "Windows")) {
		int openbsd = !strcmp(u->sysname, "OpenBSD");
		char *argv[] = {openbsd ? "arch" : "uname", openbsd ? "-s" : "-p", NULL};
		if (run_capture(argv, NULL, &text, NULL, 1) == 0 && text && text[0] > ' ')
			snprintf(out, size, "%.*s", (int)strcspn(text, "\r\n"), text);
	}
	free(text);
}

static Cmk *configure(const BuildOpts *o, char **ccp)
{
	char tmp[PATH_MAX];
	Cmk *m = cmk_new(say, NULL);
	struct utsname u;
	uname(&u);
	/* the compiler a -D CMAKE_C_COMPILER=... names (CMake's own way), else cc, gcc or clang, else xcc */
	const char *ccdef = NULL;
	for (const char **d = o->defs; d && *d; d++)
		if (!strncmp(*d, "CMAKE_C_COMPILER=", 17))
			ccdef = *d + 17;
	char *cc = NULL;
	memset(&cc_search, 0, sizeof cc_search);
	if (ccdef && !strcmp(ccdef, "xcc")) {
		cc = find_xcc(o->self);
	} else if (ccdef && *ccdef) {
		cc_search.first = strpbrk(ccdef, "/\\") != NULL;
		cc = find_cc(&ccdef, 1, getenv("PATH"));
	} else {
		static const char *const names[] = {"cc", "gcc", "clang"};
		const size_t n = sizeof names / sizeof *names;
		char bins[PATH_MAX];
		cc_search.out = o->out;
		cc = find_cc(names, n, getenv("PATH"));
		if (!cc && cc_search.layer[0] && prog_msys_bins(cc_search.layer, bins, sizeof bins)) {
			cc_search.first = 1;
			cc = find_cc(names, n, bins);
		}
		if (!cc && !cc_search.layer[0]) {
			cc = find_xcc(o->self);
			if (cc)
				printf("-- no cc, gcc or clang %s: the C compiler is xcc, %s\n",
				       cc_search.broken ? "that works is on the PATH" : "is on the PATH", cc);
		}
	}
	if (!cc) {
		if (cc_search.layer[0])
			printf("error: %s makes programs of MSYS2 or Cygwin, not of Windows, and so no kit. Install a C compiler for "
			       "Windows, MSYS2's of UCRT64 (pacman -S mingw-w64-ucrt-x86_64-gcc) or llvm-mingw, and put the folder of "
			       "its gcc.exe or clang.exe on the PATH\n",
			       cc_search.layer);
		else if (ccdef && *ccdef)
			printf("error: no C compiler: -D CMAKE_C_COMPILER=%s was not found\n", ccdef);
		else if (cc_search.broken)
			printf("error: no C compiler: of cc, gcc and clang, those on the PATH make no program (each is named above with "
			       "its messages), and no xcc is beside this program or on it (or give -D CMAKE_C_COMPILER=...)\n");
		else
			printf("error: no C compiler: none of cc, gcc and clang is on the PATH, nor xcc beside this program "
			       "or on it (or give -D CMAKE_C_COMPILER=...)\n");
		cmk_free(m);
		return NULL;
	}
	char id[64], ver[64];
	compiler_id(cc, id, sizeof id, ver, sizeof ver);
	printf("-- the C compiler: %s (%s %s)\n", cc, id, ver);
	if (cc_works(cc, o->out, 0)) {
		cmk_free(m);
		free(cc);
		return NULL;
	}
	static const char *dirs[] = {"CMAKE_SOURCE_DIR", "PROJECT_SOURCE_DIR", "CMAKE_CURRENT_SOURCE_DIR",
				     "xspe_SOURCE_DIR", NULL};
	static const char *bdirs[] = {"CMAKE_BINARY_DIR", "PROJECT_BINARY_DIR", "CMAKE_CURRENT_BINARY_DIR",
				      "xspe_BINARY_DIR", NULL};
	for (int i = 0; dirs[i]; i++)
		cmk_set(m, dirs[i], o->src);
	for (int i = 0; bdirs[i]; i++)
		cmk_set(m, bdirs[i], o->out);
	cmk_set(m, "PROJECT_NAME", "xspe");
	cmk_set(m, "CMAKE_COMMAND", o->self);
	cmk_set(m, "CMAKE_C_COMPILER", cc);
	cmk_set(m, "CMAKE_C_COMPILER_LOADED", "1"); /* it works: the CMake files ask it what this system has */
	cmk_set(m, "CMAKE_C_COMPILER_ID", id);
	cmk_set(m, "CMAKE_C_COMPILER_VERSION", ver);
	if (cc_ptr)
		cmk_set(m, "CMAKE_SIZEOF_VOID_P", cc_ptr == 8 ? "8" : cc_ptr == 4 ? "4" : "2");
	system_processor(&u, tmp, sizeof tmp);
	cmk_set(m, "CMAKE_SYSTEM_PROCESSOR", tmp);
	cmk_set(m, "CMAKE_HOST_SYSTEM_PROCESSOR", tmp);
	cmk_platform(m, 1);
	cmk_system_paths(m);
	cmk_set(m, "CMAKE_VERSION", "3.28.0");
	cmk_set(m, "CMAKE_C_FLAGS", "");
	cmk_set(m, "CMAKE_C_FLAGS_RELWITHDEBINFO", "-O2 -g -DNDEBUG");
	cmk_set(m, "CMAKE_C_FLAGS_RELEASE", "-O3 -DNDEBUG");
	cmk_set(m, "CMAKE_C_FLAGS_DEBUG", "-g");
	cmk_set(m, "CMAKE_C_FLAGS_MINSIZEREL", "-Os -DNDEBUG");
	cmk_set(m, "CMAKE_MODULE_PATH", modules_dir(o->src, tmp, sizeof tmp));
	if (find_sdl3_bundle(o->self, tmp, sizeof tmp))
		cmk_set(m, "XSPE_SDL3_BUNDLE", tmp);
	cmk_cache(m, "XSPE_MACHINE", o->machine);
	if (o->mode && *o->mode)
		cmk_cache(m, "XSPE_MODE", o->mode);
	if (o->vk_limits && *o->vk_limits) /* NULL (gui --options): cmake/vklimits.cmake's own default, as cmake's */
		cmk_cache(m, "XSPE_VK_LIMITS", o->vk_limits);
	for (size_t i = 0; i < sizeof fixed / sizeof *fixed; i++)
		cmk_cache(m, fixed[i].name, fixed[i].value);
	cmk_cache(m, "XSPE_WITH_EXPLORE", "ON"); /* the Explore tab runs KIT --explore; a -D below can turn it off */
	for (const char **d = o->defs; d && *d; d++) {
		char *k = xstrdup(*d), *eq = strchr(k, '=');
		if (eq) {
			*eq = 0;
			char *colon = strchr(k, ':'); /* NAME:TYPE=VALUE */
			if (colon)
				*colon = 0;
			const char *why = kit_unhonoured(k);
			if (why && strcmp(eq + 1, cmk_cache_get(m, k)))
				printf("-- -D %s=%s not honoured: %s\n", k, eq + 1, why);
			else
				cmk_cache(m, k, eq + 1);
		}
		free(k);
	}
	printf("-- %s/CMakeLists.txt, read by the GUI (%s, no cmake binary): XSPE_MACHINE=%s XSPE_MODE=%s XSPE_VK_LIMITS=%s "
	       "XSPE_MEDIA_HOST=none XSPE_WITH_EXPLORE=ON\n",
	       o->src, GUI_VERSION, o->machine, o->mode && *o->mode ? o->mode : "(the machine's first)",
	       o->vk_limits && *o->vk_limits ? o->vk_limits : "(its default)");
	fflush(stdout);
	if (cmk_project(m, o->src, o->out)) {
		printf("error: %s\n", cmk_error(m));
		if (strcmp(GUI_VERSION, "unknown") != 0) {
			const char *dash = strchr(GUI_VERSION, '-');
			const char *built_sha = dash ? dash + 1 : GUI_VERSION;
			char *argv[] = {"git", "-C", (char *)o->src, "log", "-1", "--format=%h", "--", "tools/gui", NULL};
			int fd = -1;
			char msg[128];
			Proc p = proc_start(argv, NULL, PROC_SEARCH | PROC_QUIET, &fd, NULL, msg, sizeof msg);
			if (p) {
				char buf[64] = {0};
				size_t len = 0;
				ssize_t r;
				while (len + 1 < sizeof buf && (r = read(fd, buf + len, sizeof buf - 1 - len)) > 0)
					len += (size_t)r;
				close(fd);
				int st = proc_wait(p);
				while (len && (buf[len - 1] == '\n' || buf[len - 1] == '\r' || buf[len - 1] == ' '))
					buf[--len] = 0;
				if (st == 0 && len && strcmp(buf, built_sha) != 0)
					printf("note: running GUI binary (%s) differs from %s/tools/gui (%s); rebuild tools/gui to update its CMake reader\n",
					       GUI_VERSION, o->src, buf);
			}
		}
		snprintf(conf_err, sizeof conf_err, "%s", cmk_error(m));
		cmk_free(m);
		free(cc);
		return NULL;
	}
	*ccp = cc;
	return m;
}

static int cmp_opt(const void *x, const void *y)
{
	return strcmp((*(const CmkOpt *const *)x)->name, (*(const CmkOpt *const *)y)->name);
}

/* the options M defines, sorted (V: n of them, to free) */
static const CmkOpt **sorted_opts(Cmk *m, size_t *np)
{
	size_t n = cmk_nopts(m);
	const CmkOpt **v = xmalloc((n ? n : 1) * sizeof *v);
	for (size_t i = 0; i < n; i++)
		v[i] = cmk_opt(m, i);
	qsort(v, n, sizeof *v, cmp_opt);
	*np = n;
	return v;
}

/* the values of XSPE_GPU the CMake files test beside its STRINGS (cmake/kit.cmake's mtl): `XSPE_GPU STREQUAL "x"` */
static void gpu_tested(const char *src, Strs *vals)
{
	char dir[PATH_MAX];
	snprintf(dir, sizeof dir, "%s/cmake", src);
	Strs files = {0};
	DIR *d = opendir(dir);
	struct dirent *e;
	while (d && (e = readdir(d))) {
		size_t l = strlen(e->d_name);
		if (l > 6 && !strcmp(e->d_name + l - 6, ".cmake")) {
			char p[PATH_MAX + 256];
			snprintf(p, sizeof p, "%s/%s", dir, e->d_name);
			strs_push(&files, p);
		}
	}
	if (d)
		closedir(d);
	snprintf(dir, sizeof dir, "%s/src/files.cmake", src);
	strs_push(&files, dir);
	for (size_t i = 0; i < files.n; i++) {
		char *t = NULL;
		FILE *fp = fopen(files.v[i], "r");
		if (fp) {
			size_t cap = 0, len = 0, k;
			char chunk[8192];
			while ((k = fread(chunk, 1, sizeof chunk, fp)) > 0) {
				if (len + k + 1 > cap)
					cap = (len + k + 1) * 2, t = xrealloc(t, cap);
				memcpy(t + len, chunk, k);
				len += k;
			}
			if (t)
				t[len] = 0;
			fclose(fp);
		}
		for (char *q = t; q && (q = strstr(q, "XSPE_GPU STREQUAL \"")); ) {
			q += 19;
			char *end = strchr(q, '"');
			if (!end)
				break;
			char v[64];
			snprintf(v, sizeof v, "%.*s", (int)(end - q) < 63 ? (int)(end - q) : 63, q);
			int have = 0;
			for (size_t k = 0; k < vals->n; k++)
				have |= !strcmp(vals->v[k], v);
			if (!have)
				strs_push(vals, v);
			q = end;
		}
		free(t);
	}
	strs_free(&files);
}

/* OUT and its folder SUB, or the reason in conf_err */
static int out_folder(const char *out, const char *sub)
{
	char d[PATH_MAX];
#if XSPE_FILE_SPEC_COMPLIANT
	char cache[PATH_MAX];
	if (state_app(ST_CACHE, cache, sizeof cache) == 0) {
		size_t n = strlen(cache);
		if (!strncmp(out, cache, n) && (out[n] == '/' || !out[n]) && state_mkapp(ST_CACHE) != 0) {
			snprintf(conf_err, sizeof conf_err, "the build folder \"%.900s\" cannot be made", out);
			return -1;
		}
	}
#endif
	if (out[0] && state_join(d, sizeof d, out, sub) == 0 && state_mkdir(d) == 0)
		return 0;
	snprintf(conf_err, sizeof conf_err, "the build folder \"%.900s\" cannot be made", out);
	return -1;
}

int kit_options(const BuildOpts *o, const char *format)
{
	if (out_folder(o->out, "CMakeFiles") != 0) {
		if (!strcmp(format, "panel"))
			printf("@error\t%s\n", conf_err);
		else
			fprintf(stderr, "error: %s\n", conf_err);
		return 1;
	}
	fflush(stdout);
	int keep = dup(1);
	dup2(2, 1);
	char *cc = NULL;
	Cmk *m = configure(o, &cc);
	fflush(stdout);
	dup2(keep, 1);
	if (!m) {
		if (!strcmp(format, "panel"))
			printf("@error\t%s\n", conf_err);
		close(keep);
		return 1;
	}
	size_t n;
	const CmkOpt **v = sorted_opts(m, &n);
	int lh = !strcmp(format, "lh"), panel = !strcmp(format, "panel");
	if (panel) {
		/* the build's switches, as cmake/switch.cmake wrote them in gen/build.lisp: the branches of a
		   machine's BUILD-CASE that this build takes (xmb reads its options from the description) */
		char bl[PATH_MAX + 32], line[8192];
		snprintf(bl, sizeof bl, "%s/gen/build.lisp", o->out);
		FILE *f = fopen(bl, "r");
		while (f && fgets(line, sizeof line, f)) {
			char *p = line[0] == ';' ? NULL : strstr(line, ":features (");
			if (!p)
				continue;
			p += strlen(":features (");
			p[strcspn(p, ")\n")] = 0;
			printf("@features\t%s\n", p);
			break;
		}
		if (f)
			fclose(f);
	}
	if (lh)
		printf("-- Cache values\n");
	size_t sl = strlen(o->src);
	Strs gpus = {0};
	for (size_t i = 0; i < n; i++) {
		const CmkOpt *q = v[i];
		const char *val = cmk_cache_get(m, q->name);
		if (!val)
			val = "";
		if (lh) {
			if (q->advanced || !strcmp(q->type, "INTERNAL") || !strcmp(q->type, "STATIC"))
				continue;
			printf("// %s\n%s:%s=%s\n\n", q->doc, q->name, q->type, val);
			continue;
		}
		if (!strcmp(q->name, "XSPE_GPU"))
			for (size_t k = 0; k < q->strings.n; k++)
				strs_push(&gpus, q->strings.v[k]);
		const char *f = !strncmp(q->file, o->src, sl) && q->file[sl] == '/' ? q->file + sl + 1 : q->file;
		printf("%s%s\t%s\t%s\t%s\t%d\t%s\t%d\t", panel ? "@opt\t" : "", q->name, q->type, val, q->def,
		       q->advanced, f, q->line);
		for (size_t k = 0; k < q->strings.n; k++)
			printf("%s%s", k ? "|" : "", q->strings.v[k]);
		printf("\t");
		for (const char *d = q->doc; *d; d++)
			putchar(*d == '\t' || *d == '\n' ? ' ' : *d);
		printf("\n");
	}
	free(v);
	cmk_free(m);
	free(cc);
	if (panel) {
		/* each GPU back end configured in turn: the ones the CMake files refuse for this machine and host, with
		   their words */
		printf("@opts-end\n");
		/* auto (XSPE_GPUS's default, docs/multigpu.md): the configuration above, the processor and every GPU of
		   this computer */
		printf("@gpu\tauto\t\n");
		fflush(stdout);
		gpu_tested(o->src, &gpus);
		int nul = open("/dev/null", O_WRONLY), keep2 = dup(2);
		for (size_t g = 0; g < gpus.n; g++) {
			if (!strcmp(gpus.v[g], "auto"))
				continue;
			size_t nd = 0;
			while (o->defs && o->defs[nd])
				nd++;
			const char **defs = xmalloc((nd + 2) * sizeof *defs);
			for (size_t k = 0; k < nd; k++)
				defs[k] = o->defs[k];
			char def[96];
			/* the back end alone: one slot (cmake/gpuslots.cmake makes it XSPE_GPU) */
			snprintf(def, sizeof def, "XSPE_GPUS=%s", gpus.v[g]);
			defs[nd] = def, defs[nd + 1] = NULL;
			BuildOpts o2 = *o;
			o2.defs = defs;
			dup2(nul, 1), dup2(nul, 2);
			conf_err[0] = 0;
			char *cc2 = NULL;
			Cmk *m2 = configure(&o2, &cc2);
			fflush(stdout);
			dup2(keep, 1), dup2(keep2, 2);
			printf("@gpu\t%s\t%s\n", gpus.v[g], m2 ? "" : conf_err[0] ? conf_err : "the CMake files fail");
			fflush(stdout);
			if (m2)
				cmk_free(m2);
			free(cc2);
			free(defs);
		}
		close(nul), close(keep2);
		printf("@end\n");
	}
	close(keep);
	strs_free(&gpus);
	return 0;
}

int kit_build(const BuildOpts *o)
{
	/* CMakeFiles: CMake's own folder, where cmake/hostcpu.cmake builds its probe */
	if (out_folder(o->out, "gui") != 0 || out_folder(o->out, "CMakeFiles") != 0) {
		printf("error: %s\n", conf_err);
		return 1;
	}
	char *cc = NULL;
	Cmk *m = configure(o, &cc);
	if (!m)
		return 1;
	{
		/* the effective options: the CMake files' documented entries that are not advanced, as cmake -LH lists
		   them; * marks one given with -D */
		size_t n;
		const CmkOpt **v = sorted_opts(m, &n);
		printf("-- options (* given with -D):\n");
		for (size_t i = 0; i < n; i++) {
			const CmkOpt *q = v[i];
			if (q->advanced || !strcmp(q->type, "INTERNAL") || !strcmp(q->type, "STATIC"))
				continue;
			int given = 0;
			size_t l = strlen(q->name);
			for (const char **d = o->defs; d && *d; d++)
				given |= !strncmp(*d, q->name, l) && ((*d)[l] == '=' || (*d)[l] == ':');
			const char *val = cmk_cache_get(m, q->name);
			printf("--  %s%s=%s%s%s\n", given ? "*" : " ", q->name, val ? val : "",
			       kit_unhonoured(q->name) ? "  (fixed: " : "", kit_unhonoured(q->name) ? "not honoured)" : "");
		}
		for (const char **d = o->defs; d && *d; d++) {
			int known = 0;
			for (size_t i = 0; i < n; i++) {
				size_t l = strlen(v[i]->name);
				known |= !strncmp(*d, v[i]->name, l) && ((*d)[l] == '=' || (*d)[l] == ':');
			}
			if (!known)
				printf("-- -D %s: no CMake file of the tree defines it as a cache entry\n", *d);
		}
		free(v);
		fflush(stdout);
	}
	const char *pre = cmk_get(m, "XSPE_PREFIX");
	if (!pre)
		pre = "kit";
	if (o->configure_only) {
		Strs l = {0};
		list_split(cmk_get(m, "XSPE_LISP"), &l);
		for (size_t i = 0; i < l.n; i++)
			printf("lisp %s\n", l.v[i]);
		list_split(cmk_get(m, "XSPE_MAIN"), &l);
		strs_free(&l);
		const char *mainf = cmk_get(m, "XSPE_MAIN");
		printf("main %s\n", mainf ? mainf : "");
		Target *t = cmk_target(m, pre);
		if (t)
			for (size_t i = 0; i < t->srcs.n; i++)
				printf("source %s\n", t->srcs.v[i]);
		Rule *r = cmk_rule_for(m, cmk_get(m, "kit_c") ? cmk_get(m, "kit_c") : "");
		if (r)
			for (size_t k = 0; k < r->ncmds; k++) {
				char *c = list_join(&r->cmds[k], " ");
				printf("ctil %s\n", c);
				free(c);
			}
		cmk_free(m);
		free(cc);
		return 0;
	}
	Target *kit = cmk_target(m, pre);
	if (!kit || kit->kind != TGT_EXE) {
		printf("error: the CMake files made no target %s: the messages above say why (a machine that refuses "
		       "the mode, a CPU host that is not complete, no Vulkan headers or loader)\n",
		       pre);
		cmk_free(m);
		free(cc);
		return 1;
	}
	char name[256];
	mach_kit_name(m, o->machine, name, sizeof name);
	if (!kit->output_name)
		kit->output_name = xstrdup(name);
	Graph g = {0};
	g.m = m;
	g.o = o;
	g.cc = cc;
	list_split(cmk_get(m, "CMAKE_C_COMPILER_LAUNCHER"), &g.launcher);
	const char *bt = cmk_get(m, "CMAKE_BUILD_TYPE");
	char key[64];
	snprintf(key, sizeof key, "CMAKE_C_FLAGS_%s", bt && *bt ? bt : "RELWITHDEBINFO");
	for (char *p = key; *p; p++)
		*p = (char)(*p >= 'a' && *p <= 'z' ? *p - 32 : *p);
	Strs fl = {0};
	words(cmk_get(m, key), &fl);
	g.cflags_type = list_join(&fl, ";");
	strs_free(&fl);
	const char *std = cmk_get(m, "CMAKE_C_STANDARD"), *ext = cmk_get(m, "CMAKE_C_EXTENSIONS");
	if (std && *std) {
		char s[32];
		snprintf(s, sizeof s, "-std=%s%s", ext && (!strcmp(ext, "OFF") || !strcmp(ext, "0")) ? "c" : "gnu", std);
		g.std = xstrdup(s);
	}
	char *file = target_file(&g, kit);
	printf("-- the build: the target %s, %s\n", pre, file);
	fflush(stdout);
	Node *root = target_node(&g, kit);
#ifdef __DJGPP__
	int rc = run_graph(&g, root, 1); /* DOS runs one command at a time (spawn) */
#else
	int rc = run_graph(&g, root, o->jobs > 0 ? o->jobs : 1);
#endif
	if (rc == 0)
		printf("== made %s\n", file);
	else
		printf("== the build failed\n");
	free(file);
	fflush(stdout);
	for (size_t i = 0; i < g.nnodes; i++) {
		Node *n = g.nodes[i];
		for (size_t k = 0; k < n->ncmds; k++) {
			strs_free(&n->cmds[k]);
			free(n->dirs[k]);
		}
		free(n->cmds), free(n->dirs), free(n->deps), free(n->after);
		free(n->src), free(n->out), free(n->stamp), free(n->depfile);
		strs_free(&n->objs);
		free(n);
	}
	free(g.nodes);
	strs_free(&g.launcher);
	free(g.cflags_type);
	free(g.std);
	free(cc);
	cmk_free(m);
	return rc ? 1 : 0;
}
