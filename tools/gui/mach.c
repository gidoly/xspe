/* SPDX-License-Identifier: GPL-3.0-or-later
   mach.c: the machines of a source tree and their components, read at run time: src/sys/<machine>/machine.cmake
   runs in the GUI's reader of CMake (cmk.c) with cmake/models.cmake before it and cmake/switch.cmake after it,
   as src/files.cmake runs them, and the README.md files of the machine, its guest ISAs and its areas give the
   words. Nothing about a machine is written here. */
#include "port.h"
#include "mach.h"
#include "cmk.h"

#include <ctype.h>
#include <dirent.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <sys/stat.h>
#include <sys/utsname.h>
#include <unistd.h>

typedef struct {
	char *p;
	size_t n, cap;
} Text;

static void put(Text *t, const char *s)
{
	size_t n = strlen(s);
	if (t->n + n + 1 > t->cap) {
		while (t->n + n + 1 > t->cap)
			t->cap = t->cap ? 2 * t->cap : 1024;
		t->p = xrealloc(t->p, t->cap);
	}
	memcpy(t->p + t->n, s, n + 1);
	t->n += n;
}

static void putf(Text *t, const char *fmt, const char *a, const char *b)
{
	char line[2048];
	snprintf(line, sizeof line, fmt, a ? a : "", b ? b : "");
	put(t, line);
}

/* the first FATAL_ERROR's words, kept */
static void capture(void *user, const char *kind, const char *text)
{
	(void)user, (void)kind, (void)text;
}

static char *readfile(const char *path)
{
	FILE *f = fopen(path, "rb");
	if (!f)
		return NULL;
	Text t = {0};
	char buf[4096];
	size_t n;
	while ((n = fread(buf, 1, sizeof buf - 1, f)) > 0) {
		buf[n] = 0;
		put(&t, buf);
	}
	fclose(f);
	if (!t.p)
		put(&t, "");
	return t.p;
}

/* Markdown to plain words: `code` and [text](link) as their text, ** and _ dropped */
static void plain(const char *s, Text *out)
{
	while (*s) {
		if (*s == '`' || (*s == '*' && s[1] == '*')) {
			s += *s == '*' ? 2 : 1;
			continue;
		}
		if (*s == '[') {
			const char *e = strstr(s, "](");
			const char *close = e ? strchr(e, ')') : NULL;
			if (e && close && !memchr(s, '\n', (size_t)(e - s))) {
				char tmp[512];
				size_t n = (size_t)(e - s - 1) < sizeof tmp - 1 ? (size_t)(e - s - 1) : sizeof tmp - 1;
				memcpy(tmp, s + 1, n);
				tmp[n] = 0;
				put(out, tmp);
				s = close + 1;
				continue;
			}
		}
		char c[2] = {*s == '\n' ? ' ' : *s, 0};
		put(out, c);
		s++;
	}
}

/* README.md's first heading, and its first paragraph after it */
static void readme(const char *path, char *title, size_t tsize, Text *para)
{
	char *t = readfile(path);
	if (title)
		title[0] = 0;
	if (!t)
		return;
	char *s = t;
	while (*s) {
		char *e = strchr(s, '\n');
		size_t n = e ? (size_t)(e - s) : strlen(s);
		if (n > 2 && s[0] == '#' && s[1] == ' ') {
			if (title) {
				Text p = {0};
				char *h = strndup(s + 2, n - 2);
				plain(h, &p);
				snprintf(title, tsize, "%s", p.p ? p.p : "");
				free(h);
				free(p.p);
			}
			s = e ? e + 1 : s + n;
			break;
		}
		s = e ? e + 1 : s + n;
	}
	if (para) {
		/* the first paragraph of words: not a heading, a table, a picture or HTML */
		while (*s) {
			while (*s == '\n')
				s++;
			char *end = strstr(s, "\n\n");
			size_t n = end ? (size_t)(end - s) : strlen(s);
			if (n && s[0] != '#' && s[0] != '|' && s[0] != '<' && s[0] != '!' && s[0] != '*' && s[0] != '-') {
				char *p = strndup(s, n);
				plain(p, para);
				free(p);
				break;
			}
			s += n;
		}
	}
	free(t);
}

static Cmk *eval(const char *src, const char *machine, const char *mode, const char *gen, int switches)
{
	struct utsname u;
	uname(&u);
	Cmk *m = cmk_new(capture, NULL);
	cmk_set(m, "PROJECT_SOURCE_DIR", src);
	cmk_set(m, "CMAKE_SOURCE_DIR", src);
	cmk_set(m, "CMAKE_CURRENT_SOURCE_DIR", src);
	cmk_set(m, "CMAKE_BINARY_DIR", gen);
	cmk_set(m, "CMAKE_CURRENT_BINARY_DIR", gen);
	cmk_set(m, "XSPE_GEN_DIR", gen);
	cmk_set(m, "CMAKE_SYSTEM_NAME", u.sysname);
	cmk_set(m, "CMAKE_SYSTEM_VERSION", u.release);
	cmk_set(m, "CMAKE_C_COMPILER_ID", "Clang");
	cmk_set(m, "CMAKE_C_COMPILER_VERSION", "0");
	cmk_set(m, "CMAKE_HOST_UNIX", "1");
	cmk_set(m, "UNIX", "1");
	cmk_set(m, "CMAKE_BUILD_TYPE", "RelWithDebInfo");
	cmk_cache(m, "XSPE_MACHINE", machine);
	cmk_cache(m, "XSPE_HOST", "x86");
	cmk_cache(m, "XSPE_GPU", "vk");
	if (mode && *mode)
		cmk_cache(m, "XSPE_MODE", mode);
	char path[4096];
	snprintf(path, sizeof path, "%s/cmake/models.cmake", src);
	if (cmk_include(m, path))
		return m;
	snprintf(path, sizeof path, "%s/src/sys/%s/machine.cmake", src, machine);
	if (cmk_include(m, path) || !switches)
		return m;
	snprintf(path, sizeof path, "%s/cmake/switch.cmake", src);
	cmk_include(m, path);
	return m;
}

static int cmp(const void *a, const void *b)
{
	return strcmp(((const MachInfo *)a)->name, ((const MachInfo *)b)->name);
}

static char *tmpgen(void)
{
	char t[] = "/tmp/xspe-gui.XXXXXX";
	char *d = mkdtemp(t);
	return d ? xstrdup(d) : xstrdup("/tmp");
}

static void rmgen(char *d)
{
	if (strcmp(d, "/tmp")) {
		DIR *dir = opendir(d);
		struct dirent *e;
		while (dir && (e = readdir(dir)) != NULL) {
			if (e->d_name[0] == '.')
				continue;
			char p[4096];
			snprintf(p, sizeof p, "%s/%s", d, e->d_name);
			unlink(p);
		}
		if (dir)
			closedir(dir);
		rmdir(d);
	}
	free(d);
}

/* a README's heading without the folder it starts with: "src/sys/nx: the Nintendo Switch", "src/sys/ps3 - the
   PlayStation 3" and "src/isa/spu" and an em dash to the words after the path */
static void untitle(char *t)
{
	if (strncmp(t, "src/", 4))
		return;
	const char *s = t + strcspn(t, " :");
	static const char *const seps[] = {": ", " - ", " \xe2\x80\x94 "};
	for (int i = 0; i < 3; i++)
		if (!strncmp(s, seps[i], strlen(seps[i]))) {
			s += strlen(seps[i]);
			memmove(t, s, strlen(s) + 1);
			return;
		}
}

int mach_list(const char *src, MachInfo **out)
{
	char dir[4096];
	snprintf(dir, sizeof dir, "%s/src/sys", src);
	DIR *d = opendir(dir);
	*out = NULL;
	if (!d)
		return 0;
	int n = 0, cap = 0;
	MachInfo *v = NULL;
	char *gen = tmpgen();
	struct dirent *e;
	while ((e = readdir(d)) != NULL) {
		if (e->d_name[0] == '.' || strlen(e->d_name) >= sizeof v->name)
			continue;
		char p[4096];
		snprintf(p, sizeof p, "%s/%s/machine.cmake", dir, e->d_name);
		if (access(p, R_OK))
			continue;
		if (n == cap) {
			cap = cap ? 2 * cap : 64;
			v = xrealloc(v, (size_t)cap * sizeof *v);
		}
		MachInfo *mi = &v[n++];
		memset(mi, 0, sizeof *mi);
		snprintf(mi->name, sizeof mi->name, "%s", e->d_name);
		snprintf(p, sizeof p, "%s/%s/README.md", dir, e->d_name);
		readme(p, mi->title, sizeof mi->title, NULL);
		untitle(mi->title);
		Cmk *m = eval(src, mi->name, NULL, gen, 0);
		if (*cmk_error(m)) {
			const char *err = cmk_error(m);
			const char *colon = strstr(err, "): ");
			snprintf(mi->refused, sizeof mi->refused, "%s", colon ? colon + 3 : err);
		}
		/* the names for the front ends (docs/machines.md, "The names"); they are set before a skeleton stops */
		const char *v;
		if ((v = cmk_get(m, "XSPE_MACHINE_NAME")) != NULL)
			snprintf(mi->sname, sizeof mi->sname, "%s", v);
		if ((v = cmk_get(m, "XSPE_MACHINE_MAKER")) != NULL)
			snprintf(mi->maker, sizeof mi->maker, "%s", v);
		if ((v = cmk_get(m, "XSPE_MACHINE_KIND")) != NULL)
			snprintf(mi->kind, sizeof mi->kind, "%s", v);
		v = cmk_get(m, "XSPE_MACHINE_GPUS");
		snprintf(mi->gpus, sizeof mi->gpus, "%s", v && *v ? v : "vk");
		Strs modes = {0};
		list_split(cmk_get(m, "XSPE_MACHINE_MODES"), &modes);
		if (!modes.n)
			strs_push(&modes, "hle");
		for (size_t k = 0; k < modes.n && mi->nmodes < 3; k++)
			snprintf(mi->modes[mi->nmodes++], sizeof mi->modes[0], "%s", modes.v[k]);
		strs_free(&modes);
		cmk_free(m);
	}
	closedir(d);
	rmgen(gen);
	qsort(v, (size_t)n, sizeof *v, cmp);
	*out = v;
	return n;
}

int mach_groups(const char *src, MachInfo *m, int n, MachGroup **out)
{
	char path[4096], var[160];
	snprintf(path, sizeof path, "%s/cmake/kinds.cmake", src);
	*out = NULL;
	for (int i = 0; i < n; i++)
		m[i].group = -1, m[i].kind_known = 0;
	Cmk *c = cmk_new(capture, NULL);
	if (access(path, R_OK) || cmk_include(c, path)) {
		cmk_free(c);
		return 0;
	}
	Strs kinds = {0};
	list_split(cmk_get(c, "XSPE_MACHINE_KINDS"), &kinds);
	MachGroup *g = NULL;
	int ng = 0;
	/* each kind's group: the first group of its words, else a new one */
	int *kg = xmalloc((kinds.n + 1) * sizeof *kg);
	for (size_t k = 0; k < kinds.n; k++) {
		snprintf(var, sizeof var, "XSPE_MACHINE_KIND_GROUP_%s", kinds.v[k]);
		const char *t = cmk_get(c, var);
		t = t && *t ? t : kinds.v[k];
		int j = 0;
		while (j < ng && strcmp(g[j].title, t))
			j++;
		if (j == ng) {
			g = xrealloc(g, (size_t)(ng + 1) * sizeof *g);
			memset(&g[ng], 0, sizeof *g);
			snprintf(g[ng].title, sizeof g[ng].title, "%s", t);
			snprintf(var, sizeof var, "XSPE_MACHINE_KIND_ICON_%s", kinds.v[k]);
			const char *ic = cmk_get(c, var);
			snprintf(g[ng].icon, sizeof g[ng].icon, "%s", ic ? ic : "");
			ng++;
		}
		size_t l = strlen(g[j].kinds);
		snprintf(g[j].kinds + l, sizeof g[j].kinds - l, "%s%s", l ? " " : "", kinds.v[k]);
		kg[k] = j;
	}
	for (int i = 0; i < n && ng; i++) {
		m[i].group = ng - 1;
		for (size_t k = 0; k < kinds.n; k++)
			if (!strcmp(m[i].kind, kinds.v[k])) {
				m[i].group = kg[k], m[i].kind_known = 1;
				break;
			}
		g[m[i].group].n++;
	}
	free(kg);
	strs_free(&kinds);
	cmk_free(c);
	/* the groups with no machine are left out, and the machines' numbers follow */
	int k = 0, *map = xmalloc((size_t)(ng + 1) * sizeof *map);
	for (int j = 0; j < ng; j++) {
		map[j] = g[j].n ? k : -1;
		if (g[j].n)
			g[k++] = g[j];
	}
	for (int i = 0; i < n; i++)
		if (m[i].group >= 0)
			m[i].group = map[m[i].group];
	free(map);
	*out = g;
	return k;
}

/* the model of the kit's name, as cmake/kit.cmake names the binary: XSPE_MACHINE_CPU, else the first model of
   the first guest's XSPE_<ISA>_MODELS, else that guest's name */
static void kit_model(Cmk *m, char *model, size_t size)
{
	const char *cpu = cmk_get(m, "XSPE_MACHINE_CPU");
	model[0] = 0;
	if (cpu && *cpu) {
		snprintf(model, size, "%s", cpu);
		return;
	}
	Strs g = {0};
	list_split(cmk_get(m, "XSPE_GUESTS"), &g);
	if (g.n) {
		char var[160];
		snprintf(var, sizeof var, "XSPE_%s_MODELS", g.v[0]);
		for (char *p = var; *p; p++)
			*p = (char)(*p >= 'a' && *p <= 'z' ? *p - 32 : *p);
		Strs ms = {0};
		list_split(cmk_get(m, var), &ms);
		snprintf(model, size, "%s", ms.n ? ms.v[0] : g.v[0]);
		strs_free(&ms);
	}
	strs_free(&g);
}

void mach_kit_name(Cmk *m, const char *machine, char *out, size_t size)
{
	const char *pre = cmk_get(m, "XSPE_PREFIX"), *mode = cmk_get(m, "XSPE_MODE");
	char model[128];
	kit_model(m, model, sizeof model);
	snprintf(out, size, "%s.%s.%s.%s", pre && *pre ? pre : "kit", machine, model, mode ? mode : "hle");
	for (char *p = out; *p; p++)
		*p = (char)(*p >= 'A' && *p <= 'Z' ? *p + 32 : *p);
}

static void area_line(Text *t, const char *src, const char *area, const char *what)
{
	char p[4096], title[256];
	snprintf(p, sizeof p, "%s/src/%s/README.md", src, area);
	readme(p, title, sizeof title, NULL);
	untitle(title);
	put(t, "    ");
	put(t, area);
	if (what && *what) {
		put(t, " (");
		put(t, what);
		put(t, ")");
	}
	if (title[0]) {
		put(t, ": ");
		put(t, title);
	}
	put(t, "\n");
}

static int in_list(const Strs *l, const char *s)
{
	for (size_t i = 0; i < l->n; i++)
		if (!strcmp(l->v[i], s))
			return 1;
	return 0;
}

void mach_parts_free(MachParts *p)
{
	free(p->v);
	memset(p, 0, sizeof *p);
}

static MachPart *part_add(MachParts *p, const char *name, size_t n, int kind, int on)
{
	for (int i = 0; i < p->n; i++)
		if (!strncasecmp(p->v[i].name, name, n) && !p->v[i].name[n < 23 ? n : 23])
			return &p->v[i];
	if (p->n == p->cap) {
		p->cap = p->cap ? 2 * p->cap : 16;
		p->v = realloc(p->v, (size_t)p->cap * sizeof *p->v);
		if (!p->v)
			abort();
	}
	MachPart *q = &p->v[p->n++];
	if (n > sizeof q->name - 1)
		n = sizeof q->name - 1;
	for (size_t i = 0; i < n; i++)
		q->name[i] = (char)(name[i] >= 'a' && name[i] <= 'z' ? name[i] - 32 : name[i]);
	q->name[n] = 0;
	q->kind = kind, q->on = on;
	q->file[0] = 0;
	q->about[0] = 0;
	q->role = ROLE_IO;
	return q;
}

/* the first Lisp file of the folder SRC/src/AREA, as AREA/NAME.lisp in OUT, the package's last */
static void first_lisp(const char *src, const char *area, char *out, size_t size)
{
	char dir[4096], best[256] = "";
	snprintf(dir, sizeof dir, "%s/src/%s", src, area);
	DIR *d = opendir(dir);
	struct dirent *e;
	while (d && (e = readdir(d))) {
		size_t l = strlen(e->d_name);
		if (l < 6 || strcmp(e->d_name + l - 5, ".lisp") || l >= sizeof best)
			continue;
		int pk = !strcmp(e->d_name, "package.lisp");
		if (!best[0] || (!strcmp(best, "package.lisp") && !pk) || (!pk && strcmp(e->d_name, best) < 0))
			snprintf(best, sizeof best, "%s", e->d_name);
	}
	if (d)
		closedir(d);
	if (best[0])
		snprintf(out, size, "%s/%s", area, best);
}

/* whether WORD is in TEXT as a word of its own, case ignored */
static int names(const char *text, const char *word)
{
	size_t n = strlen(word);
	for (const char *s = text; text && *s; s++)
		if (!strncasecmp(s, word, n) && (s == text || !isalnum((unsigned char)s[-1])) &&
		    !isalnum((unsigned char)s[n]))
			return 1;
	return 0;
}

/* the run's own files in a machine's folder, not its hardware (the layout every machine has, docs/design.md) */
static int run_file(const char *stem)
{
	static const char *const own[] = {"package", "main", "loop", "sched", "boot", "save", "present", "show", "bus"};
	for (size_t i = 0; i < sizeof own / sizeof *own; i++)
		if (!strncmp(stem, own[i], strlen(own[i])))
			return 1;
	/* a model's host thread (n64's rspthr.lisp) is the run's too */
	const char *dot = strchr(stem, '.');
	size_t l = dot ? (size_t)(dot - stem) : strlen(stem);
	return l > 3 && !strncmp(stem + l - 3, "thr", 3);
}

/* the hardware files of the folder SRC/src/AREA as parts of KIND (memories as PART_MEM) */
static void parts_in(MachParts *p, const char *src, const char *area, int kind, int on, int all)
{
	char dir[4096];
	snprintf(dir, sizeof dir, "%s/src/%s", src, area);
	DIR *d = opendir(dir);
	if (!d)
		return;
	char **v = NULL;
	size_t n = 0;
	struct dirent *e;
	while ((e = readdir(d))) {
		size_t l = strlen(e->d_name);
		if (l < 6 || strcmp(e->d_name + l - 5, ".lisp") || (!all && run_file(e->d_name)) ||
		    !strcmp(e->d_name, "package.lisp"))
			continue;
		v = realloc(v, (n + 1) * sizeof *v);
		v[n++] = strdup(e->d_name);
	}
	closedir(d);
	qsort(v, n, sizeof *v, cmp);
	for (size_t i = 0; i < n; i++) {
		size_t l = strlen(v[i]) - 5;
		int mem = (strstr(v[i], "ram") && strstr(v[i], "ram") < v[i] + l) || !strncmp(v[i], "mem", 3);
		MachPart *q = part_add(p, v[i], l, mem ? PART_MEM : kind, on);
		if (!q->file[0])
			snprintf(q->file, sizeof q->file, "%s/%s", area, v[i]);
		free(v[i]);
	}
	free(v);
}

/* the first lines of the Lisp files in the machine's own device areas (sys/<machine>/...): what they say the
   chip is, as soc.lisp's "the Switch's Tegra X1 (T210)" */
static void own_heads(const Strs *dev, const char *src, const char *own, Text *t)
{
	char path[4096];
	for (size_t i = 0; i < dev->n; i++) {
		if (strncmp(dev->v[i], own, strlen(own)))
			continue;
		snprintf(path, sizeof path, "%s/src/%s", src, dev->v[i]);
		DIR *d = opendir(path);
		struct dirent *e;
		while (d && (e = readdir(d))) {
			size_t l = strlen(e->d_name);
			if (l < 6 || strcmp(e->d_name + l - 5, ".lisp"))
				continue;
			char f[4400];
			snprintf(f, sizeof f, "%s/%s", path, e->d_name);
			char *x = readfile(f);
			if (x) {
				char *nl = strchr(x, '\n');
				if (nl)
					*nl = 0;
				put(t, x);
				put(t, "\n");
				free(x);
			}
		}
		if (d)
			closedir(d);
	}
}

/* the words of the first line of SRC/src/REL after its " - " (";;;; dc.lisp - Tegra's display controller..."), or
   of a README's first heading after its ": " */
static void heading(const char *src, const char *rel, char *out, size_t size)
{
	char path[4096], line[512] = "";
	out[0] = 0;
	snprintf(path, sizeof path, "%s/src/%s", src, rel);
	FILE *f = fopen(path, "r");
	if (!f)
		return;
	if (!fgets(line, sizeof line, f))
		line[0] = 0;
	fclose(f);
	line[strcspn(line, "\r\n")] = 0;
	const char *s = strstr(line, " - ");
	s = s ? s + 3 : line[0] == '#' && strstr(line, ": ") ? strstr(line, ": ") + 2 : line[0] == '#' ? line + 2 : "";
	snprintf(out, size, "%s", s);
}

/* whether TEXT has one of the words (case ignored, a word's start) */
static int says(const char *text, const char *const *words)
{
	for (int i = 0; words[i]; i++) {
		size_t n = strlen(words[i]);
		for (const char *s = text; *s; s++)
			if (!strncasecmp(s, words[i], n) && (s == text || !isalnum((unsigned char)s[-1])))
				return 1;
	}
	return 0;
}

/* a part's role (mach.h) from its file's first line; a processor's from its model's file, else its ISA's README */
static void part_role(const char *src, MachPart *q)
{
	static const char *const memc[] = {"memory controller", "external memory", "RDRAM interface", NULL};
	static const char *const gpu[] = {"GPU", "RDP", "graphics", "shader", "3D", "rasteri", NULL};
	static const char *const disp[] = {"display", "panel", "video", "scan", "DSI", "HDMI", NULL};
	static const char *const cpu[] = {"CPU", "processor", "core", NULL};
	if (q->file[0])
		heading(src, q->file, q->about, sizeof q->about);
	char words[1024];
	snprintf(words, sizeof words, "%s", q->about);
	if (q->kind == PART_COPRO && !strstr(q->file, "/model/")) {
		/* a unit drawn by its ISA's name: the ISA's README (its heading and first paragraph) says what it is */
		char rd[4200], isa[64];
		snprintf(isa, sizeof isa, "%s", q->file + 4);
		isa[strcspn(isa, "/")] = 0;
		snprintf(rd, sizeof rd, "%s/src/isa/%s/README.md", src, isa);
		Text para = {0};
		readme(rd, q->about, sizeof q->about, &para);
		const char *colon = strstr(q->about, ": ");
		if (!strncmp(q->about, "src/isa/", 8) && colon)
			memmove(q->about, colon + 2, strlen(colon + 2) + 1);
		snprintf(words, sizeof words, "%s %s", q->about, para.p ? para.p : "");
		free(para.p);
	}
	const char *t = words;
	if (q->kind == PART_CPU)
		q->role = ROLE_CPU;
	else if (q->kind == PART_MEM)
		q->role = ROLE_MEMC;
	else
		q->role = says(t, memc)	  ? ROLE_MEMC
			  : says(t, gpu)  ? ROLE_GPU
			  : says(t, disp) ? ROLE_DISPLAY
			  : says(t, cpu) || q->kind == PART_COPRO ? ROLE_CPU
								      : ROLE_IO;
}

/* the guests that have no models (XSPE_<ISA>_MODELS empty), after the other parts: such a guest is drawn by its
   ISA's name (the N64's RDP), unless the tree shows it is a part drawn already or inside one:
   - a file isa/<guest>/model/<part>.lisp of a part drawn (sm53's gm20b.lisp: the Switch's GM20B; a64's a57.lisp:
     the CPU);
   - another guest's file named after it (dev/gpu/nvgpu/macro-mme.lisp: MME is the SM53 GPU's macro unit). */
static void units_without_models(Cmk *m, const char *src, MachParts *p)
{
	char path[4096], var[96];
	Strs guests = {0};
	list_split(cmk_get(m, "XSPE_GUESTS"), &guests);
	for (size_t i = 0; i < guests.n; i++) {
		const char *g = guests.v[i];
		snprintf(var, sizeof var, "XSPE_%s_MODELS", g);
		for (char *q = var; *q; q++)
			*q = (char)toupper((unsigned char)*q);
		const char *ms = cmk_get(m, var);
		if (ms && *ms)
			continue;
		int drawn = 0;
		struct stat st;
		for (int k = 0; k < p->n && !drawn; k++) {
			char low[24];
			size_t l = strlen(p->v[k].name);
			for (size_t c = 0; c <= l; c++)
				low[c] = (char)tolower((unsigned char)p->v[k].name[c]);
			snprintf(path, sizeof path, "%s/src/isa/%s/model/%s.lisp", src, g, low);
			drawn = !stat(path, &st);
		}
		for (size_t h = 0; h < guests.n && !drawn; h++) {
			if (h == i)
				continue;
			snprintf(path, sizeof path, "%s/src/isa/%s", src, guests.v[h]);
			DIR *d = opendir(path);
			struct dirent *e;
			size_t gl = strlen(g);
			while (d && (e = readdir(d)) && !drawn) {
				const char *s = e->d_name;
				for (const char *x = strstr(s, g); x && !drawn; x = strstr(x + 1, g))
					drawn = (x == s || !isalnum((unsigned char)x[-1])) && !isalnum((unsigned char)x[gl]) &&
						strstr(s, ".lisp");
			}
			if (d)
				closedir(d);
		}
		if (drawn)
			continue;
		MachPart *q = part_add(p, g, strlen(g), PART_COPRO, 1);
		if (!q->file[0]) {
			snprintf(var, sizeof var, "isa/%s", g);
			first_lisp(src, var, q->file, sizeof q->file);
		}
	}
	strs_free(&guests);
}

static void board_parts(Cmk *m, const char *src, const char *machine, MachParts *p)
{
	char path[4096], var[96];
	snprintf(p->machine, sizeof p->machine, "%s", machine);
	const char *cpu = cmk_get(m, "XSPE_MACHINE_CPU");
	if (cpu && *cpu)
		part_add(p, cpu, strlen(cpu), PART_CPU, 1);
	Strs guests = {0};
	list_split(cmk_get(m, "XSPE_GUESTS"), &guests);
	for (size_t i = 0; i < guests.n; i++) {
		snprintf(var, sizeof var, "XSPE_%s_MODELS", guests.v[i]);
		for (char *q = var; *q; q++)
			*q = (char)(*q >= 'a' && *q <= 'z' ? *q - 32 : *q);
		/* processors by their models only: a guest without models is an ISA (A64, MME, SM53), not a part */
		Strs models = {0};
		list_split(cmk_get(m, var), &models);
		for (size_t k = 0; k < models.n; k++) {
			MachPart *q = part_add(p, models.v[k], strlen(models.v[k]), PART_COPRO, 1);
			if (q->file[0])
				continue;
			struct stat st;
			snprintf(path, sizeof path, "%s/src/isa/%s/model/%s.lisp", src, guests.v[i], models.v[k]);
			if (!stat(path, &st))
				snprintf(q->file, sizeof q->file, "isa/%s/model/%s.lisp", guests.v[i], models.v[k]);
			else {
				snprintf(var, sizeof var, "isa/%s", guests.v[i]);
				first_lisp(src, var, q->file, sizeof q->file);
			}
		}
		strs_free(&models);
	}
	strs_free(&guests);
	const char *on_d = cmk_get(m, "XSPE_DEVICES");
	int D = on_d && !strcmp(on_d, "ON");
	Strs dev = {0};
	list_split(cmk_get(m, "XSPE_MACHINE_DEVICE_AREAS"), &dev);
	char own[64];
	snprintf(own, sizeof own, "sys/%s/", machine);
	Text heads = {0};
	own_heads(&dev, src, own, &heads);
	const char *about = heads.p ? heads.p : "";
	for (size_t i = 0; i < dev.n; i++) {
		const char *a = dev.v[i], *last = strrchr(a, '/');
		last = last ? last + 1 : a;
		int chip = !strncmp(a, own, strlen(own)) || (!strncmp(a, "dev/", 4) && names(about, last));
		if (chip && strncmp(a, own, strlen(own)) && !p->chip[0])
			snprintf(p->chip, sizeof p->chip, "%s", last);
		/* the machine's own areas (sys/<machine>/...: soc, ccplex, bpmp) are xspe's glue: they name the chip but are
		   not parts; a dev/dev area is the devices' framework */
		if (!strncmp(a, own, strlen(own)) || (last != a && !strncmp(a, last, (size_t)(last - a - 1)) &&
						      strlen(last) == (size_t)(last - a - 1)))
			continue;
		if (chip) {
			parts_in(p, src, a, PART_CHIP, D, 1);
		} else {
			MachPart *q = part_add(p, last, strlen(last), PART_CTRL, D);
			if (!q->file[0])
				first_lisp(src, a, q->file, sizeof q->file);
		}
	}
	if (!dev.n) {
		snprintf(path, sizeof path, "sys/%s", machine);
		parts_in(p, src, path, PART_CTRL, 1, 0);
	}
	strs_free(&dev);
	free(heads.p);
	units_without_models(m, src, p);
	for (int i = 0; i < p->n; i++)
		part_role(src, &p->v[i]);
	for (char *q = p->chip; *q; q++)
		*q = (char)(*q >= 'a' && *q <= 'z' ? *q - 32 : *q);
}

char *mach_describe(const char *src, const char *machine, const char *mode, char *kit, unsigned long kitsize,
		    MachParts *parts)
{
	Text t = {0};
	char path[4096], title[256];
	char *gen = tmpgen();
	Cmk *m = eval(src, machine, mode, gen, 1);
	const char *err = cmk_error(m);
	Text para = {0};
	snprintf(path, sizeof path, "%s/src/sys/%s/README.md", src, machine);
	readme(path, title, sizeof title, &para);
	untitle(title);
	putf(&t, "%s (src/sys/%s)\n", title[0] ? title : machine, machine);
	if (para.p) {
		put(&t, para.p);
		put(&t, "\n");
	}
	put(&t, "\n");
	if (*err) {
		const char *colon = strstr(err, "): ");
		putf(&t, "Refused: %s\n", colon ? colon + 3 : err, NULL);
		if (kit && kitsize)
			kit[0] = 0;
		goto done;
	}
	const char *md = cmk_get(m, "XSPE_MODE");
	char model[128];
	kit_model(m, model, sizeof model);
	if (kit && kitsize) {
		mach_kit_name(m, machine, kit, kitsize);
		putf(&t, "The kit: %s\n", kit, NULL);
	}
	const char *modes = cmk_get(m, "XSPE_MACHINE_MODES");
	Strs ml = {0};
	list_split(modes, &ml);
	char *mj = list_join(&ml, ", ");
	putf(&t, "Modes: %s; this build: %s\n", mj, md);
	free(mj);
	strs_free(&ml);
	if (model[0])
		putf(&t, "Main CPU: %s\n", model, NULL);

	put(&t, "\nGuest ISAs (src/isa):\n");
	Strs guests = {0}, rec = {0};
	list_split(cmk_get(m, "XSPE_GUESTS"), &guests);
	list_split(cmk_get(m, "XSPE_MACHINE_REC_PAIRS"), &rec);
	for (size_t i = 0; i < guests.n; i++) {
		char isa[64], ititle[256];
		snprintf(isa, sizeof isa, "isa/%s", guests.v[i]);
		snprintf(path, sizeof path, "%s/src/isa/%s/README.md", src, guests.v[i]);
		readme(path, ititle, sizeof ititle, NULL);
		untitle(ititle);
		char var[96], *p;
		snprintf(var, sizeof var, "XSPE_%s_MODELS", guests.v[i]);
		for (p = var; *p; p++)
			*p = (char)(*p >= 'a' && *p <= 'z' ? *p - 32 : *p);
		const char *models = cmk_get(m, var);
		char how[256] = "";
		int recd = 0;
		for (size_t k = 0; k < rec.n; k++)
			recd |= !strncmp(rec.v[k], guests.v[i], strlen(guests.v[i]));
		snprintf(how, sizeof how, "%s%s%s%s", models ? "models " : "", models ? models : "",
			 models && recd ? ", " : "", recd ? "recompiled onto the CPU host" : "");
		for (p = how; *p; p++)
			if (*p == ';')
				*p = ' ';
		put(&t, "    ");
		put(&t, guests.v[i]);
		if (how[0]) {
			put(&t, " (");
			put(&t, how);
			put(&t, ")");
		}
		if (ititle[0]) {
			put(&t, ": ");
			put(&t, ititle);
		}
		put(&t, "\n");
	}
	if (!rec.n)
		put(&t, "    (no recompiler onto the CPU host: the guests run in their interpreters)\n");
	strs_free(&guests);
	strs_free(&rec);

	Strs gpus = {0};
	list_split(cmk_get(m, "XSPE_MACHINE_GPUS"), &gpus);
	if (!gpus.n)
		strs_push(&gpus, "vk");
	char *gj = list_join(&gpus, ", ");
	putf(&t, "\nGPU hosts: %s\n", gj, NULL);
	free(gj);
	strs_free(&gpus);

	/* the areas, with the ones this mode leaves out marked (src/files.cmake's rule: hle areas with the hle
	   switch, service areas with services, device areas with devices) */
	Strs areas = {0}, hle = {0}, svc = {0}, dev = {0}, base = {0};
	list_split(cmk_get(m, "XSPE_MACHINE_AREAS"), &areas);
	list_split(cmk_get(m, "XSPE_MACHINE_HLE_AREAS"), &hle);
	list_split(cmk_get(m, "XSPE_MACHINE_SERVICE_AREAS"), &svc);
	list_split(cmk_get(m, "XSPE_MACHINE_DEVICE_AREAS"), &dev);
	list_split(cmk_get(m, "XSPE_MACHINE_BASE"), &base);
	const char *on_h = cmk_get(m, "XSPE_HLE"), *on_s = cmk_get(m, "XSPE_SERVICES"), *on_d = cmk_get(m, "XSPE_DEVICES");
	int H = on_h && !strcmp(on_h, "ON"), S = on_s && !strcmp(on_s, "ON"), D = on_d && !strcmp(on_d, "ON");
	put(&t, "\nSystem areas (src/sys):\n");
	for (size_t i = 0; i < base.n; i++)
		area_line(&t, src, base.v[i], "shared with its family");
	snprintf(path, sizeof path, "sys/%s", machine);
	area_line(&t, src, path, "the machine's glue");
	for (size_t i = 0; i < areas.n; i++) {
		const char *w = in_list(&hle, areas.v[i]) ? (H ? "hooks of a game's SDK" : "hooks: not in this mode")
			      : in_list(&svc, areas.v[i]) ? (S ? "kernel and services" : "services: not in this mode")
							   : "";
		area_line(&t, src, areas.v[i], w);
	}
	if (dev.n) {
		put(&t, D ? "\nDevices (the hardware modelled, in this mode):\n"
			  : "\nDevices (the hardware modelled; lle only, not in this mode):\n");
		for (size_t i = 0; i < dev.n; i++)
			area_line(&t, src, dev.v[i], NULL);
	}
	strs_free(&areas), strs_free(&hle), strs_free(&svc), strs_free(&dev), strs_free(&base);

	Strs sw = {0};
	list_split(cmk_get(m, "XSPE_SWITCHES"), &sw);
	Text on = {0};
	for (size_t i = 0; i < sw.n; i++) {
		char var[160];
		snprintf(var, sizeof var, "XSPE_SWITCH_VAR_%s", sw.v[i]);
		const char *vn = cmk_get(m, var);
		const char *v = vn ? cmk_get(m, vn) : NULL;
		if (v && !strcmp(v, "ON")) {
			put(&on, on.p ? " " : "");
			put(&on, sw.v[i]);
		}
	}
	if (on.p)
		putf(&t, "\nBuild switches on (cmake/switch.cmake): %s\n", on.p, NULL);
	free(on.p);
	strs_free(&sw);

	/* machine.cmake's own words: its first comment */
	snprintf(path, sizeof path, "%s/src/sys/%s/machine.cmake", src, machine);
	char *mc = readfile(path);
	if (mc) {
		Text c = {0};
		for (char *s = mc; *s;) {
			char *e = strchr(s, '\n');
			if (e)
				*e = 0;
			if (s[0] != '#')
				break;
			if (!strstr(s, "SPDX-License-Identifier")) {
				put(&c, c.p ? " " : "");
				put(&c, s[1] == ' ' ? s + 2 : s + 1);
			}
			if (!e)
				break;
			s = e + 1;
		}
		if (c.p)
			putf(&t, "\nmachine.cmake: %s\n", c.p, NULL);
		free(c.p);
		free(mc);
	}
	if (parts)
		board_parts(m, src, machine, parts);
done:
	free(para.p);
	cmk_free(m);
	rmgen(gen);
	return t.p;
}
