/* SPDX-License-Identifier: GPL-3.0-or-later
   mopts.c: a console's own options from its description (mopts.h). */
#include "port.h"

#include <ctype.h>
#include <dirent.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>

#include "cmk.h"
#include "mopts.h"
#include "sexp.h"

int mopts_mode_bit(const char *mode)
{
	return !strcmp(mode, "mle") ? MO_NEEDS_MLE : !strcmp(mode, "lle") ? MO_NEEDS_LLE : 0;
}

int mopts_path_pick(const MOpt *o)
{
	if (!o)
		return MO_PICK_FILE;
	int has_dir = strstr(o->meta, "DIR") != NULL;
	int has_file = strstr(o->meta, "FILE") != NULL;
	if (has_dir && has_file)
		return MO_PICK_EITHER;
	return has_dir ? MO_PICK_DIR : MO_PICK_FILE;
}

int mopts_features(const char *build_lisp, char ***feat)
{
	*feat = NULL;
	FILE *f = fopen(build_lisp, "rb");
	if (!f)
		return -1;
	char line[8192];
	int n = -1;
	while (n < 0 && fgets(line, sizeof line, f)) {
		if (line[0] == ';')
			continue;
		char *p = strstr(line, ":features (");
		if (!p)
			continue;
		p += strlen(":features (");
		char *e = strchr(p, ')');
		if (e)
			*e = 0;
		n = 0;
		*feat = xmalloc(sizeof **feat);
		for (char *t = strtok(p, " \t\n"); t; t = strtok(NULL, " \t\n")) {
			*feat = realloc(*feat, (size_t)(n + 2) * sizeof **feat);
			(*feat)[n++] = xstrdup(t[0] == ':' ? t + 1 : t);
		}
		(*feat)[n] = NULL;
	}
	fclose(f);
	return n;
}

void mopts_features_free(char **feat)
{
	for (int i = 0; feat && feat[i]; i++)
		free(feat[i]);
	free(feat);
}

void mopts_free(MOpts *o)
{
	free(o->v);
	o->v = NULL;
	o->n = 0;
}

/* ---- the walk ---- */

typedef struct {
	const char *name, *rest; /* the macro, its &rest parameter (NULL: none) */
	const Sx *body;
} Mac;

typedef struct {
	const char *rest; /* in a macro's template: its &rest parameter, bound to ARGS */
	Sx *const *args;
	int nargs;
} Env;

typedef struct {
	Mac mac[32];
	int nmac, found, failed;
	char *const *feat;
	MOpts *out;
	char *err;
	size_t errsz;
	const char *file;
	const char *src, *machine; /* for a constant that an option names (constant_list) */
} Ctx;

static int is_sym(const Sx *x, const char *s) { return x && x->kind == SX_SYM && !strcasecmp(x->text, s); }
static int is_key(const Sx *x, const char *s) { return x && x->kind == SX_KEY && !strcasecmp(x->text, s); }
static int head(const Sx *x, const char *s) { return x && x->kind == SX_LIST && x->n > 0 && is_sym(x->kids[0], s); }

static void fail(Ctx *c, const Sx *x, const char *why)
{
	if (!c->failed)
		snprintf(c->err, c->errsz, "%s:%d: %s", c->file, x ? x->line : 0, why);
	c->failed = 1;
}

static int feature_on(const Ctx *c, const Sx *k)
{
	if (is_sym(k, "t"))
		return 1;
	if (k->kind == SX_KEY) {
		for (int i = 0; c->feat && c->feat[i]; i++)
			if (!strcasecmp(c->feat[i], k->text + 1))
				return 1;
		return 0;
	}
	if (k->kind == SX_LIST)
		for (int i = 0; i < k->n; i++)
			if (k->kids[i]->kind == SX_KEY && feature_on(c, k->kids[i]))
				return 1;
	return 0;
}

/* a string's text with its escapes (\" and \\) taken out */
static void unescape(char *out, size_t size, const char *s)
{
	size_t k = 0;
	for (; *s && k + 1 < size; s++) {
		if (*s == '\\' && s[1])
			s++;
		out[k++] = *s;
	}
	out[k] = 0;
}

static const char *str_of(const Sx *x) { return x && x->kind == SX_STR ? x->text : NULL; }

static long num_of(const Sx *x, long none)
{
	if (!x || x->kind != SX_NUM)
		return none;
	const char *t = x->text;
	return t[0] == '#' && (t[1] == 'x' || t[1] == 'X') ? strtol(t + 2, NULL, 16) : strtol(t, NULL, 10);
}

/* the quoted list of a DEFPARAMETER, DEFCONSTANT or DEFVAR of NAME in F (at its top or in an EVAL-WHEN), or NULL */
static const Sx *constant_in(const Sx *f, const char *name)
{
	if (!f || f->kind != SX_LIST || f->n < 1)
		return NULL;
	if (head(f, "eval-when"))
		for (int i = 2; i < f->n; i++) {
			const Sx *r = constant_in(f->kids[i], name);
			if (r)
				return r;
		}
	if ((head(f, "defparameter") || head(f, "defconstant") || head(f, "defvar")) && f->n > 2 &&
	    is_sym(f->kids[1], name)) {
		const Sx *v = f->kids[2];
		if (v->kind == SX_PREFIX && !strcmp(v->text, "'") && v->n > 0 && v->kids[0]->kind == SX_LIST)
			return v->kids[0];
	}
	return NULL;
}

/* the list that X is: a list as it is, or the quoted list of the constant that the symbol X names in one of the
   machine's own Lisp files (the .lisp files of src/sys/<machine>): data only, nothing is evaluated. FN gets it while the file
   is read -> 1 when found */
static int constant_list(Ctx *c, const Sx *x, void (*fn)(MOpt *, const Sx *), MOpt *m)
{
	if (x && x->kind == SX_LIST) {
		fn(m, x);
		return 1;
	}
	if (!x || x->kind != SX_SYM || !c->src)
		return 0;
	const char *name = strrchr(x->text, ':') ? strrchr(x->text, ':') + 1 : x->text;
	char dir[4096];
	snprintf(dir, sizeof dir, "%s/src/sys/%s", c->src, c->machine);
	DIR *d = opendir(dir);
	struct dirent *e;
	int found = 0;
	while (d && !found && (e = readdir(d)) != NULL) {
		size_t l = strlen(e->d_name);
		if (l < 6 || strcmp(e->d_name + l - 5, ".lisp"))
			continue;
		char p[4096 + 256];
		snprintf(p, sizeof p, "%s/%s", dir, e->d_name);
		SxFile *f = sx_read_file(p);
		for (int i = 0; f && i < sx_count(f) && !found; i++) {
			const Sx *v = constant_in(sx_form(f, i), name);
			if (v)
				fn(m, v), found = 1;
		}
		if (f)
			sx_free(f);
	}
	if (d)
		closedir(d);
	return found;
}

/* :banks's :table: ((MIB D0 D1 ...) ...) */
static void bank_table(MOpt *m, const Sx *t)
{
	for (int i = 0; i < t->n && m->nbank_rows < MO_MAXBANKS; i++) {
		const Sx *r = t->kids[i];
		if (r->kind != SX_LIST || r->n < 2)
			continue;
		int k = m->nbank_rows++;
		m->bank_mib[k] = (int)num_of(r->kids[0], 0);
		for (int b = 1; b < r->n && b <= 8; b++)
			m->bank_depth[k][b - 1] = (int)num_of(r->kids[b], 0);
		if (r->n - 1 > m->nbanks)
			m->nbanks = r->n - 1 > 8 ? 8 : r->n - 1;
	}
}

/* the keys of a :shorthand after its words: :through, :rw, :mib, :banks */
static void shorthand_keys(Ctx *c, const Sx *o, MOpt *m)
{
	for (int i = 5; i + 1 < o->n; i += 2) {
		const Sx *k = o->kids[i], *v = o->kids[i + 1];
		if (is_key(k, ":through") && str_of(v)) {
			m->shape = MO_SHAPE_DISKS;
			unescape(m->through, sizeof m->through, str_of(v));
		} else if (is_key(k, ":rw")) {
			m->rw = 1;
		} else if (is_key(k, ":mib") && v->kind == SX_LIST && v->n == 2) {
			m->shape = MO_SHAPE_MEM;
			m->mib_lo = num_of(v->kids[0], 0), m->mib_hi = num_of(v->kids[1], 0);
		} else if (is_key(k, ":banks") && v->kind == SX_LIST) {
			for (int j = 0; j + 1 < v->n; j += 2) {
				if (is_key(v->kids[j], ":simms"))
					m->bank_simms = (int)num_of(v->kids[j + 1], 0);
				else if (is_key(v->kids[j], ":bits"))
					m->bank_bits = (int)num_of(v->kids[j + 1], 0);
				else if (is_key(v->kids[j], ":table") && !constant_list(c, v->kids[j + 1], bank_table, m))
					fail(c, v->kids[j + 1], ":banks's :table is neither a list nor a constant of the machine");
			}
		}
	}
}

/* one option, cli.lisp's form or a machine.lisp form that becomes one */
static void option(Ctx *c, const Sx *o)
{
	if (o->kind != SX_LIST || o->n < 1 || o->kids[0]->kind != SX_KEY) {
		fail(c, o, "an option of define-machine-options that is not a (:kind ...) list");
		return;
	}
	const char *k = o->kids[0]->text;
	if (!strcasecmp(k, ":env") || !strcasecmp(k, ":group") || !strcasecmp(k, ":refuse"))
		return;
	MOpt m;
	memset(&m, 0, sizeof m);
	m.kind = MO_OTHER;
	const char *name = o->n > 1 ? str_of(o->kids[1]) : NULL;
	int what_at = -1, keys_at = -1;
	if (!strcasecmp(k, ":path") || !strcasecmp(k, ":shorthand")) {
		/* (:path NAME VAR META WHAT &key needs), (:shorthand NAME VAR META WHAT &key through mib needs) */
		m.kind = MO_PATH;
		if (o->n > 3 && str_of(o->kids[3]))
			unescape(m.meta, sizeof m.meta, str_of(o->kids[3]));
		what_at = 4, keys_at = 5;
		for (int i = 5; i + 1 < o->n; i += 2)
			if (is_key(o->kids[i], ":through") || is_key(o->kids[i], ":mib"))
				m.kind = MO_OTHER;
		shorthand_keys(c, o, &m);
	} else if (!strcasecmp(k, ":device")) {
		/* (:device NAME META WHAT ((DRIVER VAR WHAT PROPS) ...)) */
		m.kind = MO_OTHER, m.shape = MO_SHAPE_DEVICE;
		if (o->n > 2 && str_of(o->kids[2]))
			unescape(m.meta, sizeof m.meta, str_of(o->kids[2]));
		what_at = 3;
		const Sx *dl = o->n > 4 ? o->kids[4] : NULL;
		for (int i = 0; dl && dl->kind == SX_LIST && i < dl->n && m.ndrv < MO_MAXDRV; i++) {
			const Sx *d = dl->kids[i];
			if (d->kind != SX_LIST || d->n < 1 || !str_of(d->kids[0]))
				continue;
			MODriver *v = &m.drv[m.ndrv++];
			unescape(v->name, sizeof v->name, str_of(d->kids[0]));
			if (d->n > 2 && str_of(d->kids[2]))
				unescape(v->what, sizeof v->what, str_of(d->kids[2]));
		}
	} else if (!strcasecmp(k, ":flag")) {
		m.kind = MO_FLAG;
		what_at = 3;
	} else if (!strcasecmp(k, ":setting")) {
		if (o->n > 3 && str_of(o->kids[3]))
			unescape(m.meta, sizeof m.meta, str_of(o->kids[3]));
		what_at = 4, keys_at = 5;
		if (strstr(m.meta, "FILE") || strstr(m.meta, "DIR"))
			m.kind = MO_PATH;
	} else if (!strcasecmp(k, ":number") || !strcasecmp(k, ":word") || !strcasecmp(k, ":paths")) {
		if (o->n > 3 && str_of(o->kids[3]))
			unescape(m.meta, sizeof m.meta, str_of(o->kids[3]));
		what_at = 4;
	} else if (!strcasecmp(k, ":video-aspect")) {
		name = "--video-aspect";
		what_at = 2;
	} else {
		return; /* :acpi, :path-range: groups that the GUI does not show */
	}
	if (!name) {
		fail(c, o, "an option with no name");
		return;
	}
	unescape(m.name, sizeof m.name, name);
	if (what_at > 0 && what_at < o->n && str_of(o->kids[what_at]))
		unescape(m.what, sizeof m.what, str_of(o->kids[what_at]));
	for (int i = keys_at; keys_at > 0 && i + 1 < o->n; i += 2)
		if (is_key(o->kids[i], ":needs") && o->kids[i + 1]->kind == SX_LIST)
			for (int j = 0; j < o->kids[i + 1]->n; j++) {
				const Sx *md = o->kids[i + 1]->kids[j];
				m.needs |= is_key(md, ":mle") ? MO_NEEDS_MLE : is_key(md, ":lle") ? MO_NEEDS_LLE : 0;
			}
	c->out->v = realloc(c->out->v, (size_t)(c->out->n + 1) * sizeof *c->out->v);
	c->out->v[c->out->n++] = m;
}

static void walk(Ctx *c, const Sx *f, const Env *env);

static int add_unit_options(Ctx *c, const Sx *o)
{
	if (o->kind != SX_PREFIX || strcmp(o->text, ",@") || !o->n)
		return 0;
	const Sx *call = o->kids[0];
	if (call->kind != SX_LIST || call->n != 2 || !is_sym(call->kids[0], "unit-options"))
		return 0;
	const Sx *arg = call->kids[1];
	if (arg->kind != SX_PREFIX || strcmp(arg->text, "'") || !arg->n || arg->kids[0]->kind != SX_SYM)
		return 0;
	const char *sym = arg->kids[0]->text;
	const char *colon = strrchr(sym, ':');
	if (colon)
		sym = colon + 1;
	char lo[64], up[64];
	size_t n = strlen(sym);
	if (n >= sizeof lo)
		n = sizeof lo - 1;
	for (size_t i = 0; i < n; i++) {
		lo[i] = (char)tolower((unsigned char)sym[i]);
		up[i] = (char)toupper((unsigned char)sym[i]);
	}
	lo[n] = up[n] = '\0';
	MOpt a, b;
	memset(&a, 0, sizeof a);
	memset(&b, 0, sizeof b);
	a.kind = MO_FLAG;
	snprintf(a.name, sizeof a.name, "--no-%s-spu", lo);
	snprintf(a.what, sizeof a.what, "on a PS3: the %s on the PPU (default: on an SPU, in a kit that writes code for them)", up);
	b.kind = MO_OTHER;
	snprintf(b.name, sizeof b.name, "--%s-spu-check", lo);
	snprintf(b.meta, sizeof b.meta, "N");
	snprintf(b.what, sizeof b.what, "on a PS3: up to field N the PPU runs each of the SPU's jobs again to compare (default 0: never)");
	c->out->v = realloc(c->out->v, (size_t)(c->out->n + 2) * sizeof *c->out->v);
	c->out->v[c->out->n++] = a;
	c->out->v[c->out->n++] = b;
	return 1;
}

static void options(Ctx *c, const Sx *f, const Env *env)
{
	if (c->found) {
		fail(c, f, "a second define-machine-options in the same build");
		return;
	}
	c->found = 1;
	for (int i = 2; i < f->n; i++) {
		const Sx *o = f->kids[i];
		if (o->kind == SX_PREFIX && !strcmp(o->text, ",@") && env && o->n && is_sym(o->kids[0], env->rest)) {
			for (int k = 0; k < env->nargs; k++)
				option(c, env->args[k]);
		} else if (add_unit_options(c, o)) {
			/* expanded from src/run/unit.lisp */
		} else if (o->kind == SX_PREFIX && o->text[0] == ',') {
			fail(c, o, "an option made by a form that is not the macro's &rest parameter");
		} else {
			option(c, o);
		}
	}
}

static void walk(Ctx *c, const Sx *f, const Env *env)
{
	if (c->failed || !f)
		return;
	if (f->kind == SX_PREFIX && !strcmp(f->text, "`") && f->n) {
		walk(c, f->kids[0], env);
		return;
	}
	if (f->kind != SX_LIST || !f->n)
		return;
	if (head(f, "define-machine-options")) {
		options(c, f, env);
	} else if (head(f, "progn")) {
		for (int i = 1; i < f->n; i++)
			walk(c, f->kids[i], env);
	} else if (head(f, "build-case")) {
		/* core's BUILD-CASE: the first clause whose key is T, a switch that is on, or a list with one */
		for (int i = 1; i < f->n; i++) {
			const Sx *cl = f->kids[i];
			if (cl->kind == SX_LIST && cl->n && feature_on(c, cl->kids[0])) {
				for (int k = 1; k < cl->n; k++)
					walk(c, cl->kids[k], env);
				break;
			}
		}
	} else if (head(f, "defmacro") && f->n >= 4 && f->kids[1]->kind == SX_SYM && c->nmac < 32) {
		const Sx *ll = f->kids[2];
		Mac *m = &c->mac[c->nmac];
		m->name = f->kids[1]->text, m->rest = NULL, m->body = f->kids[f->n - 1];
		if (ll->kind == SX_LIST && ll->n == 2 && is_sym(ll->kids[0], "&rest") && ll->kids[1]->kind == SX_SYM)
			m->rest = ll->kids[1]->text;
		else if (ll->kind != SX_LIST || ll->n)
			return; /* a macro of another form: kept out, refused only when it is called below */
		c->nmac++;
	} else if (f->kids[0]->kind == SX_SYM) {
		for (int i = 0; i < c->nmac; i++)
			if (!strcasecmp(c->mac[i].name, f->kids[0]->text)) {
				Env e = {c->mac[i].rest ? c->mac[i].rest : "", f->kids + 1, f->n - 1};
				walk(c, c->mac[i].body, &e);
				return;
			}
	}
}

int mopts_read(const char *src, const char *machine, char *const *feat, MOpts *out, char *err, size_t errsz)
{
	char path[4096];
	snprintf(path, sizeof path, "%s/src/sys/%s/main.lisp", src, machine);
	out->v = NULL, out->n = 0;
	SxFile *f = sx_read_file(path);
	if (!f) {
		snprintf(err, errsz, "src/sys/%s/main.lisp cannot be read", machine);
		return -1;
	}
	Ctx c;
	memset(&c, 0, sizeof c);
	c.feat = feat, c.out = out, c.err = err, c.errsz = errsz;
	c.src = src, c.machine = machine;
	char rel[256];
	snprintf(rel, sizeof rel, "src/sys/%s/main.lisp", machine);
	c.file = rel;
	for (int i = 0; i < sx_count(f) && !c.failed; i++)
		walk(&c, sx_form(f, i), NULL);
	sx_free(f);
	if (!c.failed && !c.found)
		fail(&c, NULL, "no define-machine-options for this build's switches");
	if (c.failed) {
		mopts_free(out);
		return -1;
	}
	return 0;
}
