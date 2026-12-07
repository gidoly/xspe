/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * costgen: ucas's cost models -> xspe's Lisp cost tables.
 *
 *   costgen -u UCAS_DIR -c COMMIT --x86 DIR --spirv DIR [--vkcost DIR]
 *
 * ucas (the same author's programmer CAS, GPL-3.0-or-later) prices host
 * instructions for its own code generators.  Two of its models seed
 * xspe's (docs/cost.md):
 *
 * x86-64: costgen is compiled together with ucas's src/x86data.c (the
 *   µarchs, the instruction classes and their latency, reciprocal
 *   throughput, uops and ports per µarch and vector width, each row with
 *   its source) and reads them through xcost_get(), so the numbers are the
 *   ones ucas itself uses, derivations included (Zen 1-3 from Zen 4 plus
 *   their measured latencies, ymm from xmm, the generic levels as the worst
 *   of their cores).  It writes DIR/xclass.lisp (the classes: name, the
 *   forms ucas puts in each, and the mnemonic stems of that description)
 *   and DIR/<model>.lisp for every µarch.
 *
 * SPIR-V: the GPU models exist only as ucas-language text, `model NAME
 *   [: PARENT] { ... }`: the prelude's (a C string in src/parse.c) or a
 *   calibration run's fitted block (tests/<gpu>/results/*.model.ucas).
 *   costgen reads them (gpu_models[], each model named by its chip: gp108,
 *   the prelude's gt1030; ad102, the RTX 4090's fitted block on the prelude's sm86, as ucas's
 *   tests/rtx4090/README.md says it goes in; ga104 and vangogh, the
 *   prelude's measured blocks on its sm86 and rdna2; navi22, a card ucas
 *   did not measure, on vangogh's block), the class names, dot groups
 *   and parameter names out of src/model.c (the enum comes from ucas.h,
 *   compiled in), applies ucas's rules for inheritance and for what a model
 *   does not list (model_new() and parse.c's parse_model()), and writes
 *   DIR/<model>.lisp.  The blocks have no latencies; those of each
 *   calibration run's single-operation tests (its report's "lat", SM
 *   clocks a step in one warp) are added where a primary test is one
 *   operation of a class.  Then DIR/generic.lisp, the model generic-gpu:
 *   per class the median of the four measured cards (generic_gpus[],
 *   write_generic_gpu()).
 *
 * Vulkan commands: a GPU model with measured command prices (gpu_models[]'s
 *   vk: ad102, navi22) gets them after its classes, from xspe's own tools/vkcost (its
 *   README.md): --vkcost DIR/<vk>/fits.csv, the fit cost = A + B1*C1 + ...
 *   of each command and group, for the GPU time and the CPU time
 *   (write_vk_costs()).  One DEFVKCOST form for each command and group.
 *
 * The rest of ucas is not linked: the few functions x86data.c refers to
 * for its own commands (reports, the string buffer, the parser) are stubs
 * here that are never called.
 */
/* strdup is POSIX's, which -std=c99 declares only with this */
#define _POSIX_C_SOURCE 200809L

#include "x86.h"

#include <ctype.h>
#include <errno.h>
#include <sys/stat.h>
#ifdef _WIN32
#include <direct.h>
#endif
#include <math.h>
#include <stdarg.h>
#include <stdlib.h>
#include <string.h>

/* ---- stubs for what x86data.c's commands use (never called) ---- */

void sb_puts(struct sbuf *b, const char *s) { (void)b; (void)s; }
void sb_printf(struct sbuf *b, const char *fmt, ...) { (void)b; (void)fmt; }
void sb_clear(struct sbuf *b) { (void)b; }
const char *sb_str(struct sbuf *b) { (void)b; return ""; }
const char *sym_str(uint32_t id) { (void)id; return ""; }
void run_source(const char *src, const char *file, int echo) { (void)src; (void)file; (void)echo; }
void rep_begin(const char *kind) { (void)kind; }
void rep_str(const char *key, const char *s) { (void)key; (void)s; }
void rep_num(const char *key, double v) { (void)key; (void)v; }
void rep_int(const char *key, long long v) { (void)key; (void)v; }
void rep_list(const char *key) { (void)key; }
void rep_obj(const char *key) { (void)key; }
void rep_end(void) {}

/* ---- utilities ---- */

static const char *ucas_dir, *commit, *vkcost_dir;

static void
die(const char *fmt, ...)
{
	va_list ap;

	va_start(ap, fmt);
	fprintf(stderr, "costgen: ");
	vfprintf(stderr, fmt, ap);
	fprintf(stderr, "\n");
	va_end(ap);
	exit(1);
}

static char *
read_file(const char *dir, const char *name)
{
	char path[4096];
	FILE *f;
	char *p;
	long n;

	snprintf(path, sizeof path, "%s/%s", dir, name);
	if (!(f = fopen(path, "rb")))
		die("%s: %s", path, strerror(errno));
	fseek(f, 0, SEEK_END);
	n = ftell(f);
	fseek(f, 0, SEEK_SET);
	p = malloc((size_t)n + 1);
	if (!p || fread(p, 1, (size_t)n, f) != (size_t)n)
		die("%s: read failed", path);
	p[n] = 0;
	fclose(f);
	return p;
}

static FILE *
open_out(const char *dir, const char *name)
{
	char path[4096], *p;
	FILE *f;

	snprintf(path, sizeof path, "%s/%s", dir, name);
	/* the folders NAME names under DIR (a GPU model's vendor/family/) */
	for (p = path + strlen(dir) + 1; (p = strchr(p, '/')); p++) {
		*p = 0;
#ifdef _WIN32
		if (_mkdir(path) && errno != EEXIST)
#else
		if (mkdir(path, 0777) && errno != EEXIST)
#endif
			die("%s: %s", path, strerror(errno));
		*p = '/';
	}
	if (!(f = fopen(path, "w")))
		die("%s: %s", path, strerror(errno));
	return f;
}

/* a Lisp string literal */
static void
lstr(FILE *f, const char *s)
{
	fputc('"', f);
	for (; *s; s++) {
		if (*s == '"' || *s == '\\')
			fputc('\\', f);
		fputc(*s, f);
	}
	fputc('"', f);
}

/* a number as Lisp reads it back: 1, 0.25, 28.5 */
static void
lnum(FILE *f, double v)
{
	fprintf(f, "%g", v);
}

/* "ALU_X" -> "alu-x", "atomic_shared" -> "atomic-shared" */
static void
lkey(FILE *f, const char *s)
{
	fputc(':', f);
	for (; *s; s++)
		fputc(*s == '_' ? '-' : tolower((unsigned char)*s), f);
}

static void
header(FILE *f, const char *file, const char *what)
{
	fprintf(f, ";;;; %s - %s (generated, do not edit).\n", file, what);
	fprintf(f, ";;;; SPDX-License-Identifier: GPL-3.0-or-later\n;;;;\n");
}

static void
footer_regen(FILE *f)
{
	fprintf(f, ";;;; Regenerate with cmake -DXSPE_REGEN=ON -DXSPE_UCAS_DIR=<ucas> (target cost_gen);\n"
	    ";;;; the test cost_regen checks the committed files against a fresh run.\n");
}

/* ---- x86-64 ---- */

#define XCN(c) [XC_##c] = #c
static const char *const xc_enum[XC_N] = {
	XCN(NONE),
	XCN(ALU), XCN(LEA), XCN(SHIFT), XCN(SHIFTX), XCN(SHIFTCL), XCN(IMUL), XCN(MULX),
	XCN(DIV32), XCN(DIV64), XCN(BITCNT), XCN(BMI), XCN(PDEP), XCN(CMOV), XCN(SETCC),
	XCN(ADC), XCN(BR), XCN(LOAD), XCN(STORE), XCN(CRC32), XCN(LOCK), XCN(LIBM),
	XCN(CVTI2F), XCN(CVTF2I), XCN(MOVX2G), XCN(MOVG2X),
	XCN(PAUSE), XCN(RDTSC), XCN(RDTSCP), XCN(LFENCE), XCN(MWAITX),
	XCN(VALU), XCN(VALU01), XCN(VSHIFT), XCN(VSHIFTX), XCN(VSHUF), XCN(VPERM),
	XCN(VBLEND), XCN(VBLENDV), XCN(VMUL), XCN(VMULLD), XCN(VMULLQ), XCN(VSAD),
	XCN(VPCMPQ), XCN(VMOVMSK), XCN(VTEST), XCN(VEXTR), XCN(VINSR), XCN(VPMOVX),
	XCN(VPMOVN), XCN(VHADD), XCN(VCMPK),
	XCN(VFADD), XCN(VFMUL), XCN(VFMA), XCN(VFDIVS), XCN(VFDIVD), XCN(VFSQRTS),
	XCN(VFSQRTD), XCN(VRCP), XCN(VROUND), XCN(VFMINMAX), XCN(VFCMP), XCN(VCVT),
	XCN(VCVTW),
	XCN(VGATHERD), XCN(VGATHERQ), XCN(VTERNLOG), XCN(VPOPCNT), XCN(VLZCNT),
	XCN(VGF2P8), XCN(PCLMUL), XCN(AES), XCN(VCOMPRESS), XCN(KOP), XCN(KMOV),
	XCN(VMPSAD), XCN(VLOAD), XCN(VSTORE), XCN(VMASKLD), XCN(VMASKST), XCN(VBCASTG),
};
static const char src_letters[] = "UAIDMEGVZH";
static const char *const vw_key[3] = {":x", ":y", ":z"};

/* the model's name in xspe: GCC's -march for AMD, ucas's own otherwise */
static const char *
model_name(int ua)
{
	const struct uarch *u = &uarchs[ua];

	return !strncmp(u->alias, "znver", 5) ? u->alias : u->name;
}

/* the mnemonic stems a class's description names, one string each */
static void
desc_stems(FILE *f, const char *desc)
{
	char tok[64], part[8][32];
	const char *s = desc;
	int first = 1;

	while (*s) {
		size_t n = 0;
		int np = 0, i;
		char *t;

		while (*s && !(isalnum((unsigned char)*s) || *s == '/'))
			s++;
		while (*s && (isalnum((unsigned char)*s) || *s == '/') && n < sizeof tok - 1)
			tok[n++] = *s++;
		tok[n] = 0;
		if (!n)
			continue;
		/* "paddb/w/d/q": suffixes replace the first part's last letters;
		 * "psll/psrl/psra": alternatives */
		for (t = strtok(tok, "/"); t && np < 8; t = strtok(NULL, "/"))
			snprintf(part[np++], sizeof part[0], "%s", t);
		for (i = 1; i < np; i++) {
			size_t l0 = strlen(part[0]), li = strlen(part[i]);
			if (li <= 2 && li < l0 && isalpha((unsigned char)part[i][0])) {
				char r[32];
				snprintf(r, sizeof r, "%.*s%s", (int)(l0 - li), part[0], part[i]);
				snprintf(part[i], sizeof part[0], "%s", r);
			}
		}
		for (i = 0; i < np; i++) {
			const char *p = part[i];
			size_t k, l = strlen(p);
			int ok = l >= 2 && isalpha((unsigned char)p[0]);
			for (k = 0; ok && k < l; k++)
				ok = islower((unsigned char)p[k]) || isdigit((unsigned char)p[k]);
			if (!ok)
				continue;
			fputs(first ? "" : " ", f);
			lstr(f, p);
			first = 0;
		}
	}
}

static void
write_xclass(const char *dir)
{
	FILE *f = open_out(dir, "xclass.lisp");
	int c;

	header(f, "xclass.lisp", "ucas's x86-64 instruction classes");
	fprintf(f, ";;;; Generated by tools/costgen/costgen.c from ucas %s: src/x86.h (the XC_*\n"
	    ";;;; enum) and src/x86data.c (xc_name, xc_desc). A class groups the forms that\n"
	    ";;;; cost the same; the per-µarch numbers are in <model>.lisp.\n", commit);
	footer_regen(f);
	fprintf(f, "\n(in-package :isa.x86)\n\n");
	fprintf(f, ";; (class ucas-name \"the forms ucas puts in it\" (mnemonic stems of that text))\n");
	fprintf(f, "(defparameter *x86-cost-classes*\n  '(");
	for (c = 1; c < XC_N; c++) {
		if (!xc_enum[c])
			die("x86.h has a class costgen does not name (%d)", c);
		fprintf(f, "%s(", c > 1 ? "\n    " : "");
		lkey(f, xc_enum[c]);
		fputc(' ', f);
		lstr(f, xc_name[c]);
		fputc(' ', f);
		lstr(f, xc_desc[c]);
		fprintf(f, "\n     (");
		desc_stems(f, xc_desc[c]);
		fprintf(f, "))");
	}
	fprintf(f, "))\n");
	fclose(f);
}

static void
write_uarch(const char *dir, int ua)
{
	const struct uarch *u = &uarchs[ua];
	const char *name = model_name(ua);
	char file[64], what[160];
	FILE *f;
	int c, w, i, first;
	const char *colon = strchr(u->desc, ':');

	snprintf(file, sizeof file, "%s.lisp", name);
	snprintf(what, sizeof what, "x86-64 cost model %s, %.*s", name,
	    colon ? (int)(colon - u->desc) : (int)strlen(u->desc), u->desc);
	f = open_out(dir, file);
	header(f, file, what);
	fprintf(f, ";;;; Generated by tools/costgen/costgen.c from ucas %s, src/x86data.c (compiled\n"
	    ";;;; in: uarchs[] and xcost_get(), whose table x86_init() derives from the\n"
	    ";;;; transcribed rows; see that file's header for the method).\n", commit);
	footer_regen(f);
	fprintf(f, ";;;;\n;;;; A row: (class (width latency reciprocal-throughput uops \"ports\" source) ...),\n"
	    ";;;; cycles; width :x scalar or xmm, :y ymm, :z zmm. Sources:\n");
	for (i = 0; src_letters[i]; i++)
		fprintf(f, ";;;;   :%c  %s\n", tolower((unsigned char)src_letters[i]),
		    xsrc_text(src_letters[i]));
	fprintf(f, "\n(in-package :isa.x86)\n\n(defcostmodel %s :isa :x86 :role :cpu :unit :cycle\n  :doc ", name);
	lstr(f, u->desc);
	fprintf(f, "\n  :props (:ucas ");
	lstr(f, u->name);
	fprintf(f, " :alias ");
	lstr(f, u->alias);
	fprintf(f, "\n          :features (");
	for (i = 0, first = 1; i < XF_N; i++)
		if (u->feat & XB(i)) {
			fputs(first ? "" : " ", f);
			lstr(f, xfeat_name[i]);
			first = 0;
		}
	fprintf(f, ")\n          :dispatch %d :rob %d :sched %d :mispredict %d\n          :ports (",
	    u->width, u->rob, u->sched, u->mispredict);
	for (i = 0; i < u->nport; i++) {
		fputs(i ? " " : "", f);
		lstr(f, u->port[i]);
	}
	fprintf(f, "))\n  :rows\n  (");
	for (c = 1, first = 1; c < XC_N; c++) {
		int any = 0;
		for (w = 0; w < 3; w++) {
			const struct xcost *x = xcost_get(ua, c, w);
			char ports[128] = "";
			size_t at = 0;
			if (!x || (w > VW_X && c < XC_VALU))
				continue;
			if (!any) {
				fprintf(f, "%s(", first ? "" : "\n   ");
				lkey(f, xc_enum[c]);
				first = 0;
				any = 1;
			}
			for (i = 0; i < u->nport; i++)
				if (x->ports >> i & 1)
					at += (size_t)snprintf(ports + at, sizeof ports - at, "%s%s",
					    at ? " " : "", u->port[i]);
			fprintf(f, " (%s ", vw_key[w]);
			lnum(f, x->lat);
			fputc(' ', f);
			lnum(f, x->rtp);
			fprintf(f, " %d ", x->uops);
			lstr(f, ports);
			fprintf(f, " :%c)", tolower((unsigned char)x->src));
		}
		if (any)
			fputc(')', f);
	}
	fprintf(f, "))\n");
	fclose(f);
}

/* ---- the generic CPU model (src/core/cost/generic.lisp) ---- */

/*
 * The kinds of operation a CPU host's forms are priced by when the build
 * has no model of their own core: ISA-neutral (integer, float and vector
 * lane operations, memory, branches, the special units), each the ucas x86
 * classes that are that operation.  Where ucas's own x86 prelude
 * (x86data.c, model_text()) prices one of its generic classes by an x86
 * class, the kind takes that class (iadd, logic and cmp: ALU; shift:
 * SHIFT; imul: IMUL; idiv: DIV64; select: CMOV; bitcnt: BITCNT; conv:
 * CVTI2F; bitcast: MOVX2G; fadd, fmul, fdiv, fsqrt: VFADD, VFMUL, VFDIVS,
 * VFSQRTS; load: LOAD; the atomics: LOCK).  Every class an xspe x86 form
 * has is in exactly one kind; the AVX-512-only classes (no xspe form) are
 * in none.
 */
static const struct {
	const char *kind;
	int cls[3];		/* 0 ends */
} cpu_kinds[] = {
	{"alu", {XC_ALU, XC_LEA}},			/* add sub logic compare move extend */
	{"shift", {XC_SHIFT, XC_SHIFTX, XC_SHIFTCL}},	/* shifts and rotates */
	{"mul", {XC_IMUL}},				/* the low half of a product */
	{"mulh", {XC_MULX}},				/* the high half (or both) */
	{"div32", {XC_DIV32}},
	{"div64", {XC_DIV64}},
	{"select", {XC_CMOV}},				/* a conditional move */
	{"setcc", {XC_SETCC}},				/* a condition as a value */
	{"carry", {XC_ADC}},				/* add or subtract with a carry in */
	{"bitcnt", {XC_BITCNT}},			/* population count, leading/trailing zeros */
	{"bitmanip", {XC_BMI}},				/* and-not, lowest set bit, bit field extract */
	{"bitdeposit", {XC_PDEP}},			/* scatter or gather bits under a mask */
	{"branch", {XC_BR}},
	{"load", {XC_LOAD}},
	{"store", {XC_STORE}},
	{"atomic", {XC_LOCK}},				/* an atomic read-modify-write */
	{"crc", {XC_CRC32}},
	{"libm", {XC_LIBM}},				/* a call to a sequence (exp, sin ...) */
	{"cvt-i2f", {XC_CVTI2F}},
	{"cvt-f2i", {XC_CVTF2I}},
	{"mov-f2i", {XC_MOVX2G}},			/* bits from a float/vector register */
	{"mov-i2f", {XC_MOVG2X}},			/* bits to one */
	{"pause", {XC_PAUSE}},				/* one turn of a spin-wait loop */
	{"timestamp", {XC_RDTSC, XC_RDTSCP}},		/* the time-stamp counter */
	{"fence", {XC_LFENCE}},				/* what orders a read of it */
	{"timedwait", {XC_MWAITX}},			/* the shortest timed wait */
	{"fadd", {XC_VFADD}},
	{"fmul", {XC_VFMUL}},
	{"fma", {XC_VFMA}},
	{"fdiv32", {XC_VFDIVS}},
	{"fdiv64", {XC_VFDIVD}},
	{"fsqrt32", {XC_VFSQRTS}},
	{"fsqrt64", {XC_VFSQRTD}},
	{"frcp", {XC_VRCP}},				/* reciprocal (square root) estimates */
	{"fround", {XC_VROUND}},			/* to an integral value */
	{"fminmax", {XC_VFMINMAX}},
	{"fcmp", {XC_VFCMP}},
	{"fcvt", {XC_VCVTW}},				/* between float widths */
	{"valu", {XC_VALU}},				/* lane add sub logic, vector moves */
	{"vcmp", {XC_VALU01, XC_VPCMPQ}},		/* lane compare min max abs avg, saturating */
	{"vshift", {XC_VSHIFT, XC_VSHIFTX}},
	{"vmul", {XC_VMUL}},				/* 16-bit lane products */
	{"vmul32", {XC_VMULLD}},			/* 32-bit lane products */
	{"vmul64", {XC_VMULLQ}},			/* 64-bit lane products */
	{"vshuf", {XC_VSHUF}},				/* within 128-bit lanes */
	{"vperm", {XC_VPERM}},				/* across them, broadcasts */
	{"vblend", {XC_VBLEND}},			/* by a constant mask */
	{"vselect", {XC_VBLENDV}},			/* by a vector mask */
	{"vextract", {XC_VEXTR}},			/* a lane to a scalar */
	{"vinsert", {XC_VINSR}},			/* a scalar to a lane */
	{"vmovmsk", {XC_VMOVMSK}},			/* the lanes' signs as bits */
	{"vtest", {XC_VTEST}},				/* a vector test or ordered compare to flags */
	{"vwiden", {XC_VPMOVX}},			/* lanes sign or zero extended */
	{"vhadd", {XC_VHADD}},				/* horizontal add */
	{"vsad", {XC_VSAD}},				/* sum of absolute differences */
	{"vcvt", {XC_VCVT}},				/* lanes between int and float */
	{"vbitcnt", {XC_VPOPCNT, XC_VLZCNT}},		/* lane population count, leading zeros */
	{"vload", {XC_VLOAD}},
	{"vstore", {XC_VSTORE}},
	{"vmaskload", {XC_VMASKLD}},
	{"vmaskstore", {XC_VMASKST}},
	{"clmul", {XC_PCLMUL}},				/* carry-less multiply */
	{"crypto", {XC_AES}},				/* an AES round */
	{"gf2p8", {XC_VGF2P8}},
	{"kmov", {XC_KMOV}},
	{"kop", {XC_KOP}},
	{"mpsad", {XC_VMPSAD}},
};

/* the cores the generic model is the median of: ucas's, not its x86-64-vN
 * levels (each the worst of three of these, so not data of its own) */
static const int generic_cores[] = {
	UA_SKL, UA_SKX, UA_GLC, UA_RPL, UA_ZEN1, UA_ZEN2, UA_ZEN3, UA_ZEN4,
};
#define NGENERIC_CORE (int)(sizeof generic_cores / sizeof generic_cores[0])

static double median(double *v, int n);

static void
write_generic_cpu(const char *dir)
{
	FILE *f = open_out(dir, "generic.lisp");
	double lat[NGENERIC_CORE * 3], rtp[NGENERIC_CORE * 3], uops[NGENERIC_CORE * 3];
	int k, j, i, w, n, first = 1;

	header(f, "generic.lisp", "CPU cost model generic-cpu, the median of ucas's x86-64 cores");
	fprintf(f, ";;;; Generated by tools/costgen/costgen.c from ucas %s, src/x86data.c (compiled\n"
	    ";;;; in: uarchs[] and xcost_get(), the numbers of src/isa/x86/cost/<model>.lisp).\n", commit);
	footer_regen(f);
	fprintf(f, ";;;;\n"
	    ";;;; The model of a CPU host whose core the build has no model of: an x86-64 one\n"
	    ";;;; cmake/hostcpu.cmake does not recognize, or a host ISA with no models of its\n"
	    ";;;; own (RV64). It prices kinds of operation, not one ISA's classes: each kind\n"
	    ";;;; (:kinds below) is the ucas x86-64 classes that perform it, and each of its\n"
	    ";;;; numbers is the median, over the (core, class) pairs that have an entry, of\n"
	    ";;;; ucas's cores");
	for (i = 0; i < NGENERIC_CORE; i++)
		fprintf(f, "%s %s", i ? (i == NGENERIC_CORE - 1 ? " and" : ",") : "",
		    model_name(generic_cores[i]));
	fprintf(f, "\n;;;; (not the x86-64-vN levels, each the worst of three of them). Of an even\n"
	    ";;;; count the median is the mean of the middle two. The source :median-N says\n"
	    ";;;; how many pairs gave the row. Latency, reciprocal throughput and uops are\n"
	    ";;;; medians each on their own; no ports (they are one core's). Width :x is a\n"
	    ";;;; scalar or 128-bit form, :y a 256-bit one (vector kinds only); no :z (no\n"
	    ";;;; xspe form is 512 bits wide). A host maps its forms onto kinds: x86 by\n"
	    ";;;; class through :kinds (src/isa/x86/cost.lisp), RV64 and later hosts by\n"
	    ";;;; the operations their semantics perform (COST-SEM-KIND, src/core/cost.lisp).\n");
	fprintf(f, "\n(in-package :core)\n\n(defcostmodel generic-cpu :isa :generic :role :cpu :unit :cycle\n  :doc ");
	lstr(f, "a CPU whose core the build has no model of: per kind of operation, the median "
	    "of ucas's x86-64 cores (Skylake, Skylake-X, Golden Cove, Raptor Lake, Zen 1 to 4) "
	    "over the classes that perform it");
	fprintf(f, "\n  :props (:ucas-median (");
	for (i = 0; i < NGENERIC_CORE; i++) {
		fputs(i ? " " : "", f);
		lstr(f, model_name(generic_cores[i]));
	}
	fprintf(f, ")\n          :kinds (");
	for (k = 0; k < (int)(sizeof cpu_kinds / sizeof cpu_kinds[0]); k++) {
		fprintf(f, "%s(", k ? "\n                  " : "");
		lkey(f, cpu_kinds[k].kind);
		for (j = 0; j < 3 && cpu_kinds[k].cls[j]; j++) {
			fputc(' ', f);
			lkey(f, xc_enum[cpu_kinds[k].cls[j]]);
		}
		fputc(')', f);
	}
	fprintf(f, "))\n  :rows\n  (");
	for (k = 0; k < (int)(sizeof cpu_kinds / sizeof cpu_kinds[0]); k++) {
		int vector = cpu_kinds[k].cls[0] >= XC_VALU;
		fprintf(f, "%s(", first ? "" : "\n   ");
		first = 0;
		lkey(f, cpu_kinds[k].kind);
		for (w = 0; w < (vector ? 2 : 1); w++) {
			for (i = n = 0; i < NGENERIC_CORE; i++)
				for (j = 0; j < 3 && cpu_kinds[k].cls[j]; j++) {
					const struct xcost *x = xcost_get(generic_cores[i], cpu_kinds[k].cls[j], w);
					if (!x)
						continue;
					lat[n] = x->lat;
					rtp[n] = x->rtp;
					uops[n] = x->uops;
					n++;
				}
			if (!n) {
				if (w == 0)
					die("kind %s: no core has its classes", cpu_kinds[k].kind);
				continue;
			}
			fprintf(f, " (%s ", vw_key[w]);
			lnum(f, median(lat, n));
			fputc(' ', f);
			lnum(f, median(rtp, n));
			fputc(' ', f);
			lnum(f, median(uops, n));
			fprintf(f, " \"\" :median-%d)", n);
		}
		fputc(')', f);
	}
	fprintf(f, "))\n");
	fclose(f);
}

/* ---- C text: string literals ---- */

/*
 * The string literals from p on, up to the ';' that ends the declaration:
 * adjacent literals are one string, ',' and '}' end one.  Comments are
 * skipped.  Returns the count; out[] gets malloc'd strings.
 */
static int
c_strings(const char *p, char **out, int max)
{
	char *cur = NULL;
	size_t len = 0;
	int n = 0;

	for (; *p && *p != ';'; p++) {
		if (p[0] == '/' && p[1] == '*') {
			const char *e = strstr(p + 2, "*/");
			if (!e)
				die("unterminated comment");
			p = e + 1;
		} else if (p[0] == '/' && p[1] == '/') {
			while (*p && *p != '\n')
				p++;
		} else if (*p == '"') {
			for (p++; *p && *p != '"'; p++) {
				char ch = *p;
				if (ch == '\\') {
					p++;
					ch = *p == 'n' ? '\n' : *p == 't' ? '\t' : *p;
				}
				cur = realloc(cur, len + 2);
				if (!cur)
					die("out of memory");
				cur[len++] = ch;
				cur[len] = 0;
			}
			if (!cur) {
				cur = calloc(1, 1);
				if (!cur)
					die("out of memory");
			}
		} else if ((*p == ',' || *p == '}') && cur) {
			if (n == max)
				die("too many strings");
			out[n++] = cur;
			cur = NULL;
			len = 0;
		}
	}
	if (cur) {
		if (n == max)
			die("too many strings");
		out[n++] = cur;
	}
	return n;
}

static int
c_array(const char *text, const char *marker, char **out, int max, const char *file)
{
	const char *p = strstr(text, marker);

	if (!p)
		die("%s: no '%s'", file, marker);
	return c_strings(p + strlen(marker), out, max);
}

/* ---- SPIR-V: the GPU models ---- */

/*
 * A GPU model is ucas-language text: `model NAME [: PARENT] { ... }`, in
 * the prelude (a C string in src/parse.c) or in a calibration run's fitted
 * block (tests/<gpu>/results/<date>.model.ucas).  A child starts from its
 * parent's classes, parameters, fusions and folds, as parse.c's
 * parse_model() does, and only a model without a parent derives its stores
 * and signed divisions.  Latencies are the calibration report's, never
 * inherited: they are another card's.
 */
struct gpu_model {
	const char *name;	/* xspe's, its chip's: cost/<dir>/<name>.lisp */
	const char *dir;	/* vendor/family, as src/isa/vk/gpus.lisp names them in lower case */
	const char *file;	/* the block's file in ucas; NULL: the prelude */
	const char *block;	/* the block's name there */
	const char *parent;	/* a prelude model it goes in on; NULL: its own `: P`, if any */
	const char *results;	/* the report: "## Every test", "lat" */
	const char *what;	/* the file's title */
	const char *doc;
	const char *vk;		/* its Vulkan command prices: --vkcost DIR/<vk>/fits.csv; NULL: none */
	int other_card;		/* 1: the block was measured on another chip, its rows are that one's */
};

static const struct gpu_model gpu_models[] = {
	/* a model is named by its chip; the block by the card ucas measured */
	{"gp108", "nvidia/pascal", NULL, "gt1030", NULL, "tests/gt1030/results/2026-11-11.md",
	    "SPIR-V cost model gp108, NVIDIA GP108 (GeForce GT 1030)",
	    "NVIDIA GeForce GT 1030 (GP108, sm_61, 3 SMs, warp 32) through SPIR-V, "
	    "measured on the card (driver 580.178.04) by ucas's tests/gt1030: issue cost "
	    "per SPIR-V operation relative to fadd", NULL, 0},
	/* ucas's tests/rtx4090/README.md: the block "would go in as `ad102 :
	 * sm86`", the way the measured ga104 goes in on sm86 */
	{"ad102", "nvidia/ada", "tests/rtx4090/results/2026-12-01.model.ucas", "rtx4090_measured", "sm86",
	    "tests/rtx4090/results/2026-12-01.md",
	    "SPIR-V cost model ad102, NVIDIA AD102 (GeForce RTX 4090)",
	    "NVIDIA GeForce RTX 4090 (AD102, sm_89, 128 SMs, warp 32) through SPIR-V, "
	    "measured on the card (driver 621.01, Windows 11, SM clock 2775 MHz) by "
	    "ucas's tests/gt1030 corpus (tests/rtx4090), on the prelude's sm86 for what "
	    "the fit does not give: issue cost per SPIR-V operation relative to fadd",
	    "nvidia/ada/ad102/2684-a1/nvidia/v2/reference", 0},
	/* the prelude's measured blocks on its estimates: `model ga104 : sm86`,
	 * `model vangogh : rdna2` (ucas's tests/ga104, tests/vangogh) */
	{"ga104", "nvidia/ampere", NULL, "ga104", NULL, "tests/ga104/results/2026-11-16/2026-11-16.md",
	    "SPIR-V cost model ga104, NVIDIA GeForce RTX 3060 Ti",
	    "NVIDIA GeForce RTX 3060 Ti (GA104, sm_86, warp 32) through SPIR-V, measured on "
	    "the card (driver 620.70.06) by ucas's tests/gt1030 corpus (tests/ga104), on the "
	    "prelude's sm86 for what the fit does not give: issue cost per SPIR-V operation "
	    "relative to fadd", NULL, 0},
	{"vangogh", "amd/rdna2", NULL, "vangogh", NULL, "tests/vangogh/results/2026-11-16/2026-11-16.md",
	    "SPIR-V cost model vangogh, AMD Steam Deck GPU",
	    "AMD Custom GPU 0932 of the Steam Deck (VanGogh, gfx10.3 / RDNA2) through SPIR-V, "
	    "measured on the device (RADV, Mesa 26.x) by ucas's tests/gt1030 corpus "
	    "(tests/vangogh, the mean of two runs), on the prelude's rdna2 for what the fit "
	    "does not give: issue cost per SPIR-V operation relative to fadd", NULL, 0},
	/* the RX 6700 XT: no ucas run measured it, so its shader rows are the
	 * RDNA2 chip's that ucas measured (`model vangogh : rdna2`), and its
	 * Vulkan command prices are its own */
	{"navi22", "amd/rdna2", NULL, "vangogh", NULL, "tests/vangogh/results/2026-11-16/2026-11-16.md",
	    "SPIR-V cost model navi22, AMD Radeon RX 6700 XT",
	    "AMD Radeon RX 6700 XT (NAVI22, gfx10.3 / RDNA2) through SPIR-V: the shader rows, "
	    "latencies included, of vangogh, the RDNA2 chip ucas measured (the Steam Deck's "
	    "VanGogh, the same gfx10.3 compute unit), as no ucas run measured this card; the "
	    "Vulkan commands measured on the card (RADV, Mesa 26.2.6) by tools/vkcost",
	    "amd/rdna2/navi22/73df-c5/radv/v1/reference", 1},
	{"m5", "apple/apple10", "tests/apple-m5/results/2026-12-04.model.ucas", "apple_m5_measured", NULL,
	    "tests/apple-m5/results/2026-12-04.md",
	    "SPIR-V cost model m5, Apple M5 GPU",
	    "Apple M5 (applegpu_g17g, 10-core GPU, simdgroup 32) through SPIR-V, "
	    "measured on the device (MoltenVK 1.4.2, macOS 27.2.1) by ucas's tests/gt1030 corpus "
	    "(tests/apple-m5): issue cost per SPIR-V operation relative to fadd", NULL, 0},
};

/*
 * The generic GPU model: per class, the median of the GPUs ucas measured
 * on the card, each as ucas resolves it (with its parents).  These are the
 * names in gpu_models[].
 */
static const char *const generic_gpus[] = {"gp108", "ga104", "vangogh", "ad102", "m5"};
#define NGENERIC_GPU (int)(sizeof generic_gpus / sizeof generic_gpus[0])

static char *cname[C_NCLASS + 8], *dgroup[8], *pname[MP_NPAR + 8];
static double cval[C_NCLASS], clat[C_NCLASS], par[MP_NPAR];
static char csrc[C_NCLASS];		/* 'l' listed, 'i' inherited, 'd' default, 'r' derived */
static char *fuse[32], *folds[8];
static int nfuse, nfolds;
static char *prelude_text;
static const char *cur_model;		/* for messages */

/* one model as read, for the generic model */
struct gpu_snap {
	double cval[C_NCLASS], clat[C_NCLASS], par[MP_NPAR];
	char *fuse[32], *folds[8];
	int nfuse, nfolds;
};
static struct gpu_snap gpu_snaps[NGENERIC_GPU];

static int
class_find(const char *s)
{
	int k;

	for (k = 0; k < C_NCLASS; k++)
		if (!strcmp(cname[k], s))
			return k;
	return -1;
}

/* the text up to the next ch (or the end), which *s then follows; NULL at the end */
static char *
split(char **s, int ch)
{
	char *t = *s, *e;

	if (!t || !*t)
		return NULL;
	if ((e = strchr(t, ch))) {
		*e = 0;
		*s = e + 1;
	} else
		*s = t + strlen(t);
	return t;
}

static char *
trim(char *s)
{
	char *e;

	while (isspace((unsigned char)*s))
		s++;
	e = s + strlen(s);
	while (e > s && isspace((unsigned char)e[-1]))
		*--e = 0;
	return s;
}

static void
set_class(int k, double v)
{
	cval[k] = v;
	csrc[k] = 'l';
}

/* `none` for class k: a dot form or subgroup operation is unavailable, a
 * memory kind is back to its fallback's price (parse_model()) */
static void
none_class(int k)
{
	if (k < C_DOT_FIRST)
		die("%s: %s: only a dot form, a subgroup operation or a memory kind can be none",
		    cur_model, cname[k]);
	cval[k] = C_ABSENT(k) ? INFINITY : NAN;
	csrc[k] = 'l';
}

/* one `name: value` of the model's body */
static void
model_entry(char *e)
{
	char *colon = strchr(e, ':'), *name, *end, *val;
	double v;
	int k, none;

	if (!colon)
		die("%s: '%s' is not 'name: value'", cur_model, e);
	*colon = 0;
	name = trim(e);
	val = trim(colon + 1);
	none = !strcmp(val, "none");
	v = none ? 0 : strtod(val, &end);
	if (!none && (end == val || *trim(end)))
		die("%s: %s: '%s' is not a number", cur_model, name, val);
	if ((k = class_find(name)) >= 0) {
		if (none)
			none_class(k);
		else
			set_class(k, v);
		return;
	}
	for (k = 0; k < 6; k++)
		if (!strcmp(dgroup[k], name)) {
			/* a dot group sets its u, s and su forms */
			int j, j0 = C_DOT_FIRST + 3 * k;
			for (j = j0; j < j0 + 3; j++)
				if (none)
					none_class(j);
				else
					set_class(j, v);
			return;
		}
	for (k = 0; k < MP_NPAR; k++)
		if (!strcmp(pname[k], name)) {
			par[k] = v;
			return;
		}
	die("%s: unknown class or parameter '%s'", cur_model, name);
}

/* model_new(): what a model that does not list a class has */
static void
model_defaults(void)
{
	int k;

	for (k = 0; k < C_NCLASS; k++) {
		cval[k] = 1;
		csrc[k] = 'd';
		if (k >= C_MEM_FIRST && k <= C_MEM_LAST)
			cval[k] = NAN;	/* priced as its fallback */
		if (C_ABSENT(k))
			cval[k] = INFINITY;	/* unavailable */
	}
	cval[C_BITCAST] = 0;
	cval[C_F64] = 1;
	for (k = 0; k < MP_NPAR; k++)
		par[k] = 0;
	nfuse = nfolds = 0;
}

/*
 * Read `model NAME [: PARENT] { ... }` out of TEXT (FILE for messages) into
 * the tables; PARENT overrides (or supplies) the block's own parent, a
 * prelude model.  Returns the parent it went in on (NULL: none).
 */
static char *
read_block(char *text, const char *file, const char *name, const char *parent)
{
	char key[256], own[256], *p, *body, *end, *line, *rest;
	int inherited = 0, k;

	snprintf(key, sizeof key, "model %s", name);
	for (p = text; (p = strstr(p, key)); p++) {
		char c = p[strlen(key)];
		if ((p == text || isspace((unsigned char)p[-1])) && (c == ' ' || c == ':' || c == '{'))
			break;
	}
	if (!p)
		die("%s: no '%s'", file, key);
	p += strlen(key);
	if (!(body = strchr(p, '{')))
		die("%s: model %s has no '{'", file, name);
	/* its own `: PARENT` */
	*body++ = 0;
	p = trim(p);
	if (*p == ':') {
		snprintf(own, sizeof own, "%s", trim(p + 1));
		if (!parent)
			parent = own;
	} else if (*p)
		die("%s: model %s: '%s' before '{'", file, name, p);
	if (!(end = strchr(body, '}')))
		die("%s: model %s has no '}'", file, name);
	*end = 0;

	if (parent) {
		/* the prelude is read again for each model: read_block cuts it */
		char *pre = strdup(prelude_text);
		if (!pre || !(parent = strdup(parent)))
			die("out of memory");
		read_block(pre, "parse.c", parent, NULL);
		for (k = 0; k < C_NCLASS; k++)
			if (csrc[k] != 'd')
				csrc[k] = 'i';
		inherited = 1;
	} else
		model_defaults();

	cur_model = name;
	for (rest = body; (line = split(&rest, '\n'));) {
		char *l = trim(line), *e, *items;
		if (!*l || *l == '#')
			continue;
		if (!strncmp(l, "fuse ", 5)) {
			if (nfuse < 32)
				fuse[nfuse++] = trim(l + 5);
			continue;
		}
		if (!strncmp(l, "nofuse", 6))
			die("%s: model %s: nofuse; costgen does not read it yet", file, name);
		if (!strncmp(l, "folds", 5)) {
			char *t = trim(l + 5);
			if (*t == ':')
				t = trim(t + 1);
			if (!strcmp(t, "none"))
				nfolds = 0;	/* not the parent's either */
			else if (nfolds < 8)
				folds[nfolds++] = t;
			continue;
		}
		if (!strncmp(l, "latency", 7))
			die("%s: model %s lists latencies; costgen does not read them yet", file, name);
		if (!strncmp(l, "float_controls", 14))
			die("%s: model %s: float_controls; costgen does not read it yet", file, name);
		for (items = l; (e = split(&items, ','));)
			if (*trim(e))
				model_entry(e);
	}
	if (inherited)
		return (char *)parent;
	/* parse.c, the end of a model: stores as dear as loads, signed
	 * division and the remainders as the divisions (not inherited here) */
	if (csrc[C_STORE] != 'l') {
		cval[C_STORE] = cval[C_LOAD];
		csrc[C_STORE] = 'r';
	}
	for (k = 0; k < 2; k++) {
		if (csrc[C_SDIV + k] != 'l')
			cval[C_SDIV + k] = cval[C_IDIV + k], csrc[C_SDIV + k] = 'r';
		if (csrc[C_IREM + k] != 'l')
			cval[C_IREM + k] = cval[C_IDIV + k], csrc[C_IREM + k] = 'r';
		if (csrc[C_SREM + k] != 'l') {
			cval[C_SREM + k] = cval[C_SDIV + k] + cval[C_IREM + k] - cval[C_IDIV + k];
			csrc[C_SREM + k] = 'r';
		}
	}
	return NULL;
}

/*
 * Latencies: the calibration's table of every test, "| name * | ops |
 * measured | fitted | prelude | B/step | lat | note |"; a primary test (*)
 * of one operation of a class gives that class's latency.  f64 is a factor
 * on the float classes, not an operation: skipped.
 */
static void
read_latencies(const char *results)
{
	char *res = read_file(ucas_dir, results), *line, *rest, *p;
	int k;

	for (k = 0; k < C_NCLASS; k++)
		clat[k] = NAN;
	if (!(line = strstr(res, "## Every test")))
		die("%s: no '## Every test'", results);
	for (rest = line; (line = split(&rest, '\n'));) {
		char *fld[10];
		int nf = 0;
		size_t nl;
		double lat;
		if (strncmp(line, "| ", 2))
			continue;
		p = line;
		while (nf < 10 && (p = strchr(p, '|'))) {
			*p++ = 0;
			fld[nf++] = p;
		}
		if (nf < 8)
			continue;
		for (k = 0; k < nf; k++)
			fld[k] = trim(fld[k]);
		nl = strlen(fld[0]);
		if (nl < 2 || strcmp(fld[0] + nl - 2, " *") || strchr(fld[1], ' '))
			continue;
		k = class_find(fld[1]);
		if (k < 0 || k == C_F64 || !isnan(clat[k]))
			continue;
		lat = strtod(fld[6], &p);
		if (p != fld[6] && !*p)
			clat[k] = lat;
	}
}

/* -> the parent the model went in on (NULL: none) */
static char *
read_gpu_model(const struct gpu_model *g)
{
	char *model = read_file(ucas_dir, "src/model.c");
	char *parse = read_file(ucas_dir, "src/parse.c");
	char *prelude[1], *text, *parent;
	int n;

	n = c_array(model, "cclass_name[C_NCLASS] = {", cname, C_NCLASS + 8, "model.c");
	if (n != C_NCLASS)
		die("model.c: cclass_name has %d names, ucas.h %d classes", n, C_NCLASS);
	if (c_array(model, "dot_group[6] = {", dgroup, 8, "model.c") != 6)
		die("model.c: dot_group is not 6 names");
	if (c_array(model, "mparam_name[MP_NPAR] = {", pname, MP_NPAR + 8, "model.c") != MP_NPAR)
		die("model.c: mparam_name is not MP_NPAR names");
	if (c_array(parse, "static const char prelude[] =", prelude, 1, "parse.c") != 1)
		die("parse.c: the prelude is not one string");
	prelude_text = prelude[0];
	text = g->file ? read_file(ucas_dir, g->file) : strdup(prelude_text);
	if (!text)
		die("out of memory");
	parent = read_block(text, g->file ? g->file : "parse.c", g->block, g->parent);
	read_latencies(g->results);
	return parent;
}

/* ---- Vulkan commands (tools/vkcost) ---- */

/*
 * One field of a CSV line as Python's csv module writes it: plain, or in
 * double quotes with "" for a quote.  *P moves past the field and its comma;
 * the field is cut out in place.
 */
static char *
csv_field(char **p)
{
	char *s = *p, *out, *w;

	if (*s != '"') {
		out = s;
		while (*s && *s != ',')
			s++;
		if (*s == ',')
			*s++ = 0;
		*p = s;
		return out;
	}
	out = w = ++s;
	for (;;) {
		if (!*s)
			die("vkcost: an open quote in fits.csv");
		if (*s == '"' && s[1] == '"') {
			*w++ = '"';
			s += 2;
		} else if (*s == '"') {
			s++;
			break;
		} else
			*w++ = *s++;
	}
	*w = 0;
	if (*s == ',')
		s++;
	else if (*s)
		die("vkcost: text after a quoted field in fits.csv");
	*p = s;
	return out;
}

struct vk_row {
	char *metric, *command, *group, *param, *value, *err, *points, *resid;
	int line, done;
};

/* by command, then group, then the order of fits.csv (A first in each fit) */
static int
vk_row_cmp(const void *a, const void *b)
{
	const struct vk_row *x = a, *y = b;
	int c = strcmp(x->command, y->command);

	if (!c)
		c = strcmp(x->group, y->group);
	return c ? c : (x->line > y->line) - (x->line < y->line);
}

/* a number of fits.csv, checked: it goes into the Lisp as its text */
static const char *
vk_num(const char *s, const char *what)
{
	char *end;
	double v = strtod(s, &end);

	if (end == s || *end || !isfinite(v))
		die("vkcost: %s is \"%s\", not a finite number", what, s);
	return s;
}

/* "groups of 64" -> ":groups-of-64", "A" -> ":a" */
static void
vk_key(FILE *f, const char *s)
{
	fputc(':', f);
	for (; *s; s++)
		fputc(*s == ' ' || *s == '_' ? '-' : tolower((unsigned char)*s), f);
}

/*
 * The fit of the command and group of row FIRST in metric M0 or M1:
 * (:points N :resid R :terms ((:a VALUE STDERR) (:bytes VALUE STDERR) ...)),
 * nil when the group has none.
 */
static void
vk_fit(FILE *f, struct vk_row *r, int n, int first, const char *m0, const char *m1)
{
	int i, any = 0;

	for (i = first; i < n; i++) {
		if (strcmp(r[i].command, r[first].command) || strcmp(r[i].group, r[first].group) ||
		    (strcmp(r[i].metric, m0) && (!m1 || strcmp(r[i].metric, m1))))
			continue;
		if (!any)
			fprintf(f, "(:points %s :resid %s :terms (", vk_num(r[i].points, "points"),
			    vk_num(r[i].resid, "max_rel_resid"));
		else
			fputc(' ', f);
		any = 1;
		fputc('(', f);
		vk_key(f, r[i].param);
		fprintf(f, " %s %s)", vk_num(r[i].value, "value_ns"),
		    *r[i].err ? vk_num(r[i].err, "stderr_ns") : "nil");
		r[i].done = 1;
	}
	fputs(any ? "))" : "nil", f);
}

/*
 * The model's Vulkan command prices, after its DEFCOSTMODEL: for each
 * command and group of fits.csv (tools/vkcost/fit.py), by command and
 * group, (defvkcost MODEL "command" "group" :gpu FIT :cpu FIT): the GPU time of
 * the metric gpu, the CPU time of cpu_record (recording) or of cpu (a
 * call that records nothing, such as vkQueueSubmit).
 */
static void
write_vk_costs(FILE *f, const struct gpu_model *g)
{
	char dir[4096], *text, *p, *line;
	struct vk_row *r = NULL;
	int n = 0, cap = 0, i;

	if (!vkcost_dir)
		die("%s: its Vulkan command prices need --vkcost DIR (xspe's tools/vkcost/results)", g->name);
	snprintf(dir, sizeof dir, "%s/%s", vkcost_dir, g->vk);
	text = read_file(dir, "fits.csv");
	for (p = text; *p;) {
		char *e = strchr(p, '\n'), *q;
		struct vk_row *v;

		line = p;
		if (e) {
			*e = 0;
			p = e + 1;
			if (e > line && e[-1] == '\r')
				e[-1] = 0;
		} else
			p += strlen(p);
		if (!*line)
			continue;
		if (line == text) {
			if (strcmp(line, "metric,command,group,param,value_ns,stderr_ns,points,max_rel_resid"))
				die("%s/fits.csv: not fit.py's header: %s", dir, line);
			continue;
		}
		if (n == cap) {
			cap = cap ? 2 * cap : 512;
			if (!(r = realloc(r, (size_t)cap * sizeof *r)))
				die("out of memory");
		}
		q = line;
		v = &r[n++];
		v->metric = csv_field(&q);
		v->command = csv_field(&q);
		v->group = csv_field(&q);
		v->param = csv_field(&q);
		v->value = csv_field(&q);
		v->err = csv_field(&q);
		v->points = csv_field(&q);
		v->resid = csv_field(&q);
		v->line = n;
		v->done = 0;
		if (*q)
			die("%s/fits.csv: more than 8 fields: %s", dir, v->metric);
		if (strcmp(v->metric, "gpu") && strcmp(v->metric, "cpu_record") && strcmp(v->metric, "cpu"))
			die("%s/fits.csv: metric %s", dir, v->metric);
	}
	if (r)
		qsort(r, (size_t)n, sizeof *r, vk_row_cmp);
	fprintf(f, "\n;; Vulkan commands, measured on the card: for each command and group, the fit\n"
	    ";; cost = A + B1*C1 + B2*C2 ... of tools/vkcost/fit.py in ns, for the GPU time (:gpu)\n"
	    ";; and the CPU time (:cpu: the recording, or the call itself for one that records\n"
	    ";; nothing). A term is (category value-ns stderr-ns), A's category :a; :resid is the\n"
	    ";; worst |fit - median| / median of the group's points (core's COST-COMMAND-PRICE).\n");
	for (i = 0; i < n; i++) {
		if (r[i].done)
			continue;
		fprintf(f, "(defvkcost %s ", g->name);
		lstr(f, r[i].command);
		fputc(' ', f);
		lstr(f, r[i].group);
		fprintf(f, "\n  :gpu ");
		vk_fit(f, r, n, i, "gpu", NULL);
		fprintf(f, "\n  :cpu ");
		vk_fit(f, r, n, i, "cpu_record", "cpu");
		fprintf(f, ")\n");
	}
	free(r);
	free(text);
}

static void
write_gpu_model(const char *dir, const struct gpu_model *g)
{
	char file[256], path[512], *parent;
	FILE *f;
	int k, first;

	snprintf(file, sizeof file, "%s.lisp", g->name);
	snprintf(path, sizeof path, "%s/%s", g->dir, file);
	f = open_out(dir, path);
	parent = read_gpu_model(g);
	header(f, file, g->what);
	if (!g->file && parent)
		fprintf(f, ";;;; Generated by tools/costgen/costgen.c from ucas %s, transliterated from\n"
		    ";;;; ucas-language text: the prelude's `model %s : %s { ... }` (a C string in\n"
		    ";;;; src/parse.c) on its parent chain, with the class names, dot groups and\n"
		    ";;;; parameter names of src/model.c and the class enum of src/ucas.h;\n"
		    ";;;; inheritance and what the model does not list follow ucas's rules (model.c\n"
		    ";;;; model_new(), parse.c's model parser). Latencies: %s,\n"
		    ";;;; the primary tests of one operation (SM clocks a step in one warp).\n",
		    commit, g->block, parent, g->results);
	else if (!g->file)
		fprintf(f, ";;;; Generated by tools/costgen/costgen.c from ucas %s, transliterated from\n"
		    ";;;; ucas-language text: the prelude's `model %s { ... }` (a C string in\n"
		    ";;;; src/parse.c), with the class names, dot groups and parameter names of\n"
		    ";;;; src/model.c and the class enum of src/ucas.h; what the model does not\n"
		    ";;;; list follows ucas's rules (model.c model_new(), parse.c's model parser).\n"
		    ";;;; Latencies: %s, the primary tests of\n"
		    ";;;; one operation (SM clocks a step in one warp); the prelude has none.\n",
		    commit, g->block, g->results);
	else if (g->file && !parent)
		fprintf(f, ";;;; Generated by tools/costgen/costgen.c from ucas %s, transliterated from\n"
		    ";;;; ucas-language text: the fitted block `model %s { ... }` of\n"
		    ";;;; %s,\n"
		    ";;;; with the class names, dot groups and parameter names of src/model.c and\n"
		    ";;;; the class enum of src/ucas.h; what the model does not list follows\n"
		    ";;;; ucas's rules (model.c model_new(), parse.c's model parser). Latencies:\n"
		    ";;;; %s, the primary tests of one operation.\n",
		    commit, g->block, g->file, g->results);
	else
		fprintf(f, ";;;; Generated by tools/costgen/costgen.c from ucas %s, transliterated from\n"
		    ";;;; ucas-language text: the fitted block `model %s { ... }` of\n"
		    ";;;; %s,\n"
		    ";;;; going in on the prelude's `model %s` (a C string in src/parse.c) as its\n"
		    ";;;; parent, with the class names, dot groups and parameter names of\n"
		    ";;;; src/model.c and the class enum of src/ucas.h; inheritance and what the\n"
		    ";;;; model does not list follow ucas's rules (model.c model_new(), parse.c's\n"
		    ";;;; model parser). Latencies: %s,\n"
		    ";;;; the primary tests of one operation (SM clocks a step in one warp).\n",
		    commit, g->block, g->file, parent, g->results);
	if (g->other_card)
		fprintf(f, ";;;; Its shader rows, latencies included, are model %s's: no ucas run\n"
		    ";;;; measured %s (the :doc below says why they fit).\n", g->block, g->name);
	if (g->vk)
		fprintf(f, ";;;; Vulkan commands: tools/vkcost/results/%s/fits.csv,\n"
		    ";;;; xspe's own measurements on the card (tools/vkcost/README.md, report.md above it).\n",
		    g->vk);
	footer_regen(f);
	fprintf(f, ";;;;\n"
	    ";;;; The unit is ucas's: issue cost per warp instruction relative to an fadd,\n"
	    ";;;; measured with the SMs full (throughput). A row: (class (:x latency cost nil nil\n"
	    ";;;; source)); source :listed (the %s gives it), ", g->file ? "fitted block" : "prelude");
	if (parent)
		fprintf(f, ":inherited (the parent\n;;;; chain gives it), ");
	fprintf(f, ":default (ucas's price for a\n"
	    ";;;; class a model does not list), :derived (stores as loads, signed division and\n"
	    ";;;; remainders from the others). A class the model lacks has no row: an absent\n"
	    ";;;; one (dot forms, subgroup and catalogue operations) is unavailable, an\n"
	    ";;;; unlisted memory kind is priced by ucas as its fallback. f64 is the factor\n"
	    ";;;; on the float classes at 64 bits.\n");
	fprintf(f, "\n(in-package :isa.spirv)\n\n(defcostmodel %s :isa :spirv :role :gpu :unit :fadd\n  :doc ",
	    g->name);
	lstr(f, g->doc);
	fprintf(f, "\n  :props (:ucas ");
	lstr(f, g->block);
	if (parent) {
		fprintf(f, " :parent ");
		lstr(f, parent);
	}
	for (k = 0; k < MP_NPAR; k++)
		if (par[k] != 0) {
			fputc(' ', f);
			lkey(f, pname[k]);
			fputc(' ', f);
			lnum(f, par[k]);
		}
	fprintf(f, "\n          :folds (");
	for (k = 0; k < nfolds; k++) {
		fputs(k ? " " : "", f);
		lstr(f, folds[k]);
	}
	fprintf(f, ")\n          :fuse (");
	for (k = 0; k < nfuse; k++) {
		fputs(k ? "\n                 " : "", f);
		lstr(f, fuse[k]);
	}
	fprintf(f, "))\n  :rows\n  (");
	for (k = 0, first = 1; k < C_NCLASS; k++) {
		if (isinf(cval[k]) || isnan(cval[k]))
			continue;
		fprintf(f, "%s(", first ? "" : "\n   ");
		first = 0;
		lkey(f, cname[k]);
		fprintf(f, " (:x ");
		if (isnan(clat[k]))
			fputs("nil", f);
		else
			lnum(f, clat[k]);
		fputc(' ', f);
		lnum(f, cval[k]);
		fprintf(f, " nil nil %s))", csrc[k] == 'l' ? ":listed" : csrc[k] == 'i' ? ":inherited" :
		    csrc[k] == 'd' ? ":default" : ":derived");
	}
	fprintf(f, "))\n");
	if (g->vk)
		write_vk_costs(f, g);
	fclose(f);
	/* kept for the generic model */
	for (k = 0; k < NGENERIC_GPU; k++)
		if (!strcmp(generic_gpus[k], g->name)) {
			struct gpu_snap *s = &gpu_snaps[k];
			memcpy(s->cval, cval, sizeof cval);
			memcpy(s->clat, clat, sizeof clat);
			memcpy(s->par, par, sizeof par);
			memcpy(s->fuse, fuse, sizeof fuse);
			memcpy(s->folds, folds, sizeof folds);
			s->nfuse = nfuse;
			s->nfolds = nfolds;
		}
}

static int
dbl_cmp(const void *a, const void *b)
{
	double x = *(const double *)a, y = *(const double *)b;

	return x < y ? -1 : x > y;
}

/* the median of V[0..N-1] (sorted in place): the mean of the middle two for an even N */
static double
median(double *v, int n)
{
	qsort(v, (size_t)n, sizeof *v, dbl_cmp);
	return n % 2 ? v[n / 2] : (v[n / 2 - 1] + v[n / 2]) / 2;
}

/* is S one of the N strings of LIST? */
static int
str_in(const char *s, char *const *list, int n)
{
	int i;

	for (i = 0; i < n; i++)
		if (!strcmp(s, list[i]))
			return 1;
	return 0;
}

/*
 * The generic GPU model (gpu_models[] written first): per class, the median
 * over generic_gpus[] of those that price it (an absent or unlisted class is
 * left out, and the row says how many models gave it); the latency the median
 * of the latencies measured.  A parameter, fusion or fold is kept only when
 * every model has it, the same.
 */
static void
write_generic_gpu(const char *dir)
{
	FILE *f = open_out(dir, "generic.lisp");
	double v[NGENERIC_GPU], l[NGENERIC_GPU];
	int k, i, n, nl, first;

	header(f, "generic.lisp", "SPIR-V cost model generic-gpu, the median of the GPUs ucas measured");
	fprintf(f, ";;;; Generated by tools/costgen/costgen.c from ucas %s: per class, the median of\n"
	    ";;;; the models of the GPUs ucas measured on the card, each as costgen writes it\n"
	    ";;;; here (ucas's model with its parents, cost/<model>.lisp):\n", commit);
	for (i = 0; i < NGENERIC_GPU; i++)
		for (k = 0; k < (int)(sizeof gpu_models / sizeof gpu_models[0]); k++)
			if (!strcmp(gpu_models[k].name, generic_gpus[i]))
				fprintf(f, ";;;;   %-8s %s (%s)\n", gpu_models[k].name, strchr(gpu_models[k].what, ',') + 2,
				    gpu_models[k].file ? gpu_models[k].file : "src/parse.c");
	fprintf(f, ";;;; A class some models lack (unavailable, or an unlisted memory kind) is the\n"
	    ";;;; median of those that price it; the source :median-N says how many did. Of\n"
	    ";;;; an even count the median is the mean of the middle two. The latency is the\n"
	    ";;;; median of the latencies the models' reports measured (SM clocks of each\n"
	    ";;;; card), the comment after a row says of how many. The parameters, fusions\n"
	    ";;;; and folds are those every model has, the same.\n");
	footer_regen(f);
	fprintf(f, ";;;;\n"
	    ";;;; The unit is ucas's: issue cost per warp instruction relative to an fadd,\n"
	    ";;;; measured with the SMs full (throughput). A row: (class (:x latency cost nil nil\n"
	    ";;;; source)). f64 is the factor on the float classes at 64 bits.\n");
	fprintf(f, "\n(in-package :isa.spirv)\n\n(defcostmodel generic-gpu :isa :spirv :role :gpu :unit :fadd\n  :doc ");
	lstr(f, "a GPU ucas has not measured, through SPIR-V: per class the median of the "
	    "GPUs it measured on the card (GT 1030, RTX 3060 Ti, Steam Deck, RTX 4090, "
	    "Apple M5): issue cost per SPIR-V operation relative to fadd");
	fprintf(f, "\n  :props (:ucas-median (");
	for (i = 0; i < NGENERIC_GPU; i++) {
		fputs(i ? " " : "", f);
		lstr(f, generic_gpus[i]);
	}
	fputc(')', f);
	for (k = 0; k < MP_NPAR; k++) {
		for (i = 1; i < NGENERIC_GPU && gpu_snaps[i].par[k] == gpu_snaps[0].par[k]; i++)
			;
		if (i == NGENERIC_GPU && gpu_snaps[0].par[k] != 0) {
			fputc(' ', f);
			lkey(f, pname[k]);
			fputc(' ', f);
			lnum(f, gpu_snaps[0].par[k]);
		}
	}
	fprintf(f, "\n          :folds (");
	for (k = 0, first = 1; k < gpu_snaps[0].nfolds; k++) {
		for (i = 1; i < NGENERIC_GPU &&
		    str_in(gpu_snaps[0].folds[k], gpu_snaps[i].folds, gpu_snaps[i].nfolds); i++)
			;
		if (i < NGENERIC_GPU)
			continue;
		fputs(first ? "" : " ", f);
		lstr(f, gpu_snaps[0].folds[k]);
		first = 0;
	}
	fprintf(f, ")\n          :fuse (");
	for (k = 0, first = 1; k < gpu_snaps[0].nfuse; k++) {
		for (i = 1; i < NGENERIC_GPU &&
		    str_in(gpu_snaps[0].fuse[k], gpu_snaps[i].fuse, gpu_snaps[i].nfuse); i++)
			;
		if (i < NGENERIC_GPU)
			continue;
		fputs(first ? "" : "\n                 ", f);
		lstr(f, gpu_snaps[0].fuse[k]);
		first = 0;
	}
	fprintf(f, "))\n  :rows\n  (");
	for (k = 0, first = 1; k < C_NCLASS; k++) {
		double lat;
		for (i = n = nl = 0; i < NGENERIC_GPU; i++) {
			const struct gpu_snap *s = &gpu_snaps[i];
			if (!isinf(s->cval[k]) && !isnan(s->cval[k]))
				v[n++] = s->cval[k];
			if (!isnan(s->clat[k]))
				l[nl++] = s->clat[k];
		}
		if (!n)
			continue;
		fprintf(f, "%s(", first ? "" : "\n   ");
		first = 0;
		lkey(f, cname[k]);
		fprintf(f, " (:x ");
		if (nl) {
			lat = median(l, nl);
			lnum(f, lat);
		} else
			fputs("nil", f);
		fputc(' ', f);
		lnum(f, median(v, n));
		fprintf(f, " nil nil :median-%d))", n);
		if (nl)
			fprintf(f, "  ; latency of %d", nl);
	}
	/* on a line of its own: the last row may end in a comment */
	fprintf(f, "\n  ))\n");
	fclose(f);
}

int
main(int argc, char **argv)
{
	const char *x86 = NULL, *spirv = NULL, *core = NULL;
	int i, ua;

	for (i = 1; i < argc; i++) {
		if (!strcmp(argv[i], "-u") && i + 1 < argc)
			ucas_dir = argv[++i];
		else if (!strcmp(argv[i], "-c") && i + 1 < argc)
			commit = argv[++i];
		else if (!strcmp(argv[i], "--x86") && i + 1 < argc)
			x86 = argv[++i];
		else if (!strcmp(argv[i], "--spirv") && i + 1 < argc)
			spirv = argv[++i];
		else if (!strcmp(argv[i], "--core") && i + 1 < argc)
			core = argv[++i];
		else if (!strcmp(argv[i], "--vkcost") && i + 1 < argc)
			vkcost_dir = argv[++i];
		else
			die("usage: costgen -u UCAS_DIR -c COMMIT [--x86 DIR] [--spirv DIR] [--core DIR] [--vkcost DIR]");
	}
	if (!ucas_dir || !commit)
		die("usage: costgen -u UCAS_DIR -c COMMIT [--x86 DIR] [--spirv DIR] [--core DIR] [--vkcost DIR]");
	if (x86) {
		x86_init();
		write_xclass(x86);
		for (ua = 0; ua < UA_N; ua++)
			write_uarch(x86, ua);
	}
	if (core) {
		x86_init();
		write_generic_cpu(core);
	}
	if (spirv) {
		for (i = 0; i < (int)(sizeof gpu_models / sizeof gpu_models[0]); i++)
			write_gpu_model(spirv, &gpu_models[i]);
		write_generic_gpu(spirv);
	}
	return 0;
}
