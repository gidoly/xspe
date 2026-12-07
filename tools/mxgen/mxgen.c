/* SPDX-License-Identifier: GPL-3.0-or-later */
/* mxgen: the Maxwell GPU's class tables for xspe, from NVIDIA's open-gpu-doc class headers ([OPENGPUDOC] in
   docs/refs.md, MIT). It reads the headers and writes one Lisp file of forms, which is committed
   (src/isa/sm53/gen/methods.lisp; src/isa/sm53/defmx.lisp reads them):

     (define-mx-class ENGINE #xCLASS "NAME" "HEADER"
       (METHOD INDEX (STRIDE...) ((FIELD HI LO (VALUE N) ...) ...))
       ...)

   One form for each header, its methods in the header's order. INDEX is the method's number (its byte offset in
   the header divided by 4), and each STRIDE is in methods too: (j) of NVB197_SET_COLOR_TARGET_A(j) is (16), the
   (i,j) of a method with two indices is (I-STRIDE J-STRIDE). A FIELD is a bit range HI:LO of the method's value,
   with the values the header names for it.

   The header's lines, as NVIDIA's sw_header.pl writes them:
     #define NVB197_NAME           0x0114 | (0x00000114) | (0x0800+(j)*64) | (0x2800+(i)*128+(j)*4)    a method
     #define NVB197_NAME_FIELD     31:0                                                               a field
     #define NVB197_NAME_FIELD_VAL 0x00000001 | (0x00000001)                                         a value
   A value belongs to the last field when its name starts with the field's name and it fits the field; a field
   belongs to the last method when its name starts with the method's. Other lines (the include guard, the class's
   own number) are not the class's: they are read and dropped. A field or a value with no owner stops the
   generator, as a header that is not in this form does.

   Names are Lisp's: lower case, '_' as '-', without the class's prefix (NVB197_SET_COLOR_TARGET_A is
   set-color-target-a, its field V is v). A name that starts with a digit gets a 'v' in front (a Lisp reader takes
   1E5 as a number).

   With --formats it writes the GPU's formats instead (src/isa/sm53/gen/formats.lisp; format.lisp reads them):

     (define-mx-formats KIND "HEADER" "PREFIX"
       (FORMAT #xCODE WIDTH HEIGHT BITS) ...)

   each define PREFIX<FORMAT> with a number, as a block of WIDTH by HEIGHT texels in BITS bits (format_block below:
   from the format's name, and for the compressed formats from a table of the Vulkan registry's blocks).

   With --qmd it writes the fields of a compute class's launch descriptor, the QMD, instead
   (src/isa/sm53/gen/qmd.lisp; compute.lisp reads them):
     (define-mx-qmd ENGINE "HEADER" "PREFIX"
       (FIELD HI LO (STRIDE...) (VALUE #xN) ...) ...)
   each define PREFIX<FIELD> MW(HI:LO), a bit range of the QMD's words (bit 32 w + b is bit b of word w), or
   MW((HI+(i)*S):(LO+(i)*S)), field i of an array S bits apart (HI and LO then of i 0, STRIDE (S)), with the values
   the header names for it. A field must lie in one 32-bit word.

   With --tex it writes the texture header (TIC) and sampler (TSC) fields in the same form
   (src/isa/sm53/gen/tex.lisp; tic.lisp reads them):
     (define-mx-tex KIND "HEADER" "PREFIX"
       (FIELD HI LO (STRIDE...) (VALUE #xN) ...) ...)
   A header's fields are MW(HI:LO) as above. A sampler's are PREFIX<W>_<FIELD> HI:LO, bits of its word W (0 to 7):
   bit 32 W + HI and LO here.
   With --sph it writes the shader program header's fields in the same form (src/isa/sm53/gen/sph.lisp; sph.lisp
   reads them), from NVIDIA's cla097sph.h (version 3) and clc797sph.h (version 4), one form for each type of header
   (1 the vertex, tessellation and geometry programs', 2 the pixel programs') of each version:
     (define-mx-sph KIND "HEADER" "PREFIX"
       (FIELD HI LO (STRIDE...) (VALUE #xN) ...) ...)
   each define PREFIX<FIELD> MW(HI:LO) or MW((HI+(i)*S):(LO+(i)*S)), bits of the header's words (20 or 32).
   With --gmmu it writes the fields of the GMMU's page directory and page table entries instead
   (src/isa/sm53/gen/gmmu.lisp; mmu.lisp reads them), from nvgpu's hw_gmmu_<chip>.h ([NVGPU], MIT):
     (defptentry CHIP-pde (FIELD HI LO [:values ((:VALUE N) ...)]) ...)
     (defptentry CHIP-pte ...)
   The header's functions, as NVIDIA writes them:
     static inline u32 gmmu_pte_kind_w(void) { return 1U; }                 the field's 32-bit word
     static inline u32 gmmu_pte_kind_f(u32 v) { return (v & 0xffU) << 4U; } its bits in the word
     static inline u32 gmmu_pte_kind_invalid_v(void) { return 0x000000ffU; } a value
     static inline u32 gmmu_pte_vol_true_f(void) { return 0x1U; }           a value in place
     static inline u32 gmmu_pte_comptagline_s(void) { return 17U; }          the field's width
   A field is a name with a _w function. Its bits come from its _f(v) mask and shift, else from its values in
   place (the lowest to the highest bit they set) and its _s width. A field whose values are all 0 and that has no
   _f(v) cannot be placed: it is named in a comment. The _vid address fields go: the T210's GPU has no video
   memory, and they lie over the _sys address fields. A function of no field (address_shift_v, _size_v) is a
   constant.
   Usage: mxgen --root DIR --version V -o OUT.lisp ENGINE=HEADER...  (each HEADER relative to DIR, the
          open-gpu-doc tree; the file names each HEADER and V, not DIR, which is a path of this machine)
          mxgen --formats --root DIR --version V -o OUT.lisp KIND=HEADER:PREFIX...
          mxgen --qmd --root DIR --version V -o OUT.lisp ENGINE=HEADER:PREFIX
          mxgen --tex --root DIR --version V -o OUT.lisp KIND=HEADER:PREFIX...
          mxgen --sph --root DIR --version V -o OUT.lisp KIND=HEADER:PREFIX...
          mxgen --gmmu --root DIR --version V -o OUT.lisp CHIP=HEADER  (DIR the nvgpu tree)
   With --model NAME, the class tables or the QMD of the GPU model NAME (src/isa/sm53/model/NAME.lisp), whose
   file is not the Switch's (gen/ga10f.lisp, gen/qmd3.lisp: the Switch 2's GA10F): the file's first line names
   OUT's file and the model, and its text names the test NAME_regen (methods) or qmd3_regen (the QMD) of OUT's
   base name. Without it the output is as before, the Switch's GM20B.
   The output is only rewritten when it changes. */
#include <ctype.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define MAX_LINE    1024
#define MAX_NAME    128
#define MAX_CLASSES 8
#define MAX_OUT     (8u << 20)

static void die(const char* fmt, ...) {
    va_list ap;
    va_start(ap, fmt);
    fputs("mxgen: ", stderr);
    vfprintf(stderr, fmt, ap);
    fputc('\n', stderr);
    va_end(ap);
    exit(1);
}

static char* out;
static size_t out_n;
static void emit(const char* fmt, ...) {
    va_list ap;
    int n;
    va_start(ap, fmt);
    n = vsnprintf(out + out_n, MAX_OUT - out_n, fmt, ap);
    va_end(ap);
    if (n < 0 || (size_t)n >= MAX_OUT - out_n) die("the output is larger than %u bytes", MAX_OUT);
    out_n += (size_t)n;
}

/* NAME without PREFIX ("NVB197_"), as a Lisp symbol */
static void emit_name(const char* name) {
    const char* p;
    if (isdigit((unsigned char)name[0])) emit("v");
    for (p = name; *p; p++) emit("%c", *p == '_' ? '-' : tolower((unsigned char)*p));
}

static int starts(const char* s, const char* prefix) { return strncmp(s, prefix, strlen(prefix)) == 0; }

/* "0x1F" or "(0x1F)": 1 and its value */
static int parse_hex(const char* v, unsigned long* out_v) {
    char* end;
    int paren = v[0] == '(';
    const char* p = v + paren;
    if (p[0] != '0' || (p[1] != 'x' && p[1] != 'X') || !isxdigit((unsigned char)p[2])) return 0;
    *out_v = strtoul(p, &end, 16);
    if (paren) {
        if (*end != ')') return 0;
        end++;
    }
    return *end == 0;
}

/* "31:0": 1, HI and LO */
static int parse_range(const char* v, unsigned* hi, unsigned* lo) {
    char* end;
    if (!isdigit((unsigned char)v[0])) return 0;
    *hi = (unsigned)strtoul(v, &end, 10);
    if (*end != ':' || !isdigit((unsigned char)end[1])) return 0;
    *lo = (unsigned)strtoul(end + 1, &end, 10);
    return *end == 0 && *hi >= *lo && *hi < 32;
}

/* "(0x0800+(j)*64)" or "(0x2800+(i)*128+(j)*4)": 1, the byte offset and the strides in bytes */
static int parse_array(const char* v, unsigned long* base, unsigned long* strides, int* n) {
    const char* p = v;
    char* end;
    if (*p++ != '(' || p[0] != '0' || p[1] != 'x') return 0;
    *base = strtoul(p, &end, 16);
    p = end;
    *n = 0;
    while (p[0] == '+' && p[1] == '(' && islower((unsigned char)p[2]) && p[3] == ')' && p[4] == '*') {
        if (*n == 2) return 0;
        strides[(*n)++] = strtoul(p + 5, &end, 10);
        p = end;
    }
    return *n > 0 && p[0] == ')' && p[1] == 0;
}

/* HEADER's name and its copyright line, as the header has it */
static void emit_copyright(const char* root, const char* header) {
    char path[4096], line[MAX_LINE];
    const char* c = NULL;
    FILE* f;
    snprintf(path, sizeof path, "%s/%s", root, header);
    f = fopen(path, "r");
    if (!f) die("cannot read %s", path);
    while (fgets(line, sizeof line, f) && !(c = strstr(line, "Copyright (c)"))) {
    }
    fclose(f);
    if (!c) die("%s has no copyright line", header);
    line[strcspn(line, "\r\n")] = 0;
    emit(";;;;   %s: %s\n", header, c);
}

static void read_class(const char* root, const char* engine, const char* header) {
    char path[4096], line[MAX_LINE], prefix[16] = {0};
    char method[MAX_NAME] = {0}, field[MAX_NAME] = {0};
    unsigned fhi = 0, flo = 0;
    int in_method = 0, in_field = 0, lineno = 0;
    unsigned long cls = 0;
    char cls_name[MAX_NAME] = {0};
    FILE* f;
    snprintf(path, sizeof path, "%s/%s", root, header);
    f = fopen(path, "r");
    if (!f) die("cannot read %s", path);
    while (fgets(line, sizeof line, f)) {
        char name[MAX_NAME], value[MAX_NAME];
        unsigned long hex, base, strides[2];
        unsigned hi, lo;
        int ns, k;
        lineno++;
        if (sscanf(line, " #define %127s %127s", name, value) != 2) continue;
        if (strchr(name, '(')) *strchr(name, '(') = 0; /* NAME(j): its index is in the value */
        /* the class's own number: "#define MAXWELL_B 0xB197", the first define that is a number */
        if (!cls && parse_hex(value, &hex) && hex > 0xFF && hex <= 0xFFFF && !starts(name, "NV")) {
            cls = hex;
            snprintf(cls_name, sizeof cls_name, "%s", name);
            snprintf(prefix, sizeof prefix, "NV%04lX_", hex);
            emit("\n(define-mx-class :%s #x%04lX \"%s\" \"%s\"", engine, hex, cls_name, header);
            continue;
        }
        if (!cls || !starts(name, prefix)) continue;
        {
            const char* n = name + strlen(prefix);
            size_t fl = strlen(field), ml = strlen(method);
            if (in_field && parse_hex(value, &hex) && starts(n, field) && n[fl] == '_' &&
                (fhi - flo == 31 || hex < (1ul << (fhi - flo + 1)))) {
                emit(" (");
                emit_name(n + fl + 1);
                emit(" #x%lX)", hex);
                continue;
            }
            if (parse_range(value, &hi, &lo)) {
                if (!in_method || !starts(n, method) || n[ml] != '_')
                    die("%s:%d: the field %s has no method", header, lineno, name);
                emit("%s(", in_field ? ")\n    " : "");
                emit_name(n + ml + 1);
                emit(" %u %u", hi, lo);
                snprintf(field, sizeof field, "%s", n);
                fhi = hi, flo = lo, in_field = 1;
                continue;
            }
            if (parse_hex(value, &hex)) {
                base = hex, ns = 0;
            } else if (parse_array(value, &base, strides, &ns)) {
            } else {
                die("%s:%d: %s is neither a method, a field nor a value", header, lineno, name);
            }
            if (base % 4) die("%s:%d: the method %s is not at a multiple of 4", header, lineno, name);
            if (in_method) emit("%s))", in_field ? ")" : "");
            emit("\n  (");
            emit_name(n);
            emit(" #x%lX (", base / 4);
            for (k = 0; k < ns; k++) {
                if (strides[k] % 4) die("%s:%d: a stride of %s is not a multiple of 4", header, lineno, name);
                emit("%s%lu", k ? " " : "", strides[k] / 4);
            }
            emit(") (");
            snprintf(method, sizeof method, "%s", n);
            field[0] = 0, in_method = 1, in_field = 0;
        }
    }
    fclose(f);
    if (!cls) die("%s names no class", header);
    if (in_method) emit("%s))", in_field ? ")" : "");
    emit(")\n");
}

/* ---- the formats (--formats) ------------------------------------------------------------------------------------ */

/* The block-compressed formats: a block's texels across and down, and its bits. The headers name these formats but
   not their blocks; the blocks are the Vulkan registry's for the same codecs ([VKXML] <format> blockSize and
   blockExtent: BC1 to BC7, ETC2, EAC, ASTC) */
static const struct {
    const char* name;
    unsigned w, h, bits;
} blocks[] = {
    {"DXT1", 4, 4, 64},       {"DXT23", 4, 4, 128},      {"DXT45", 4, 4, 128},     {"DXN1", 4, 4, 64},
    {"DXN2", 4, 4, 128},      {"BC6H_SF16", 4, 4, 128},  {"BC6H_UF16", 4, 4, 128}, {"BC7U", 4, 4, 128},
    {"ETC2_RGB", 4, 4, 64},   {"ETC2_RGB_PTA", 4, 4, 64}, {"ETC2_RGBA", 4, 4, 128}, {"EAC", 4, 4, 64},
    {"EACX2", 4, 4, 128},
};

/* the names that are not formats: the field's width marker and a target's "none" */
static int not_a_format(const char* n) { return !strcmp(n, "CS_BITFIELD_SIZE") || !strcmp(n, "DISABLED"); }

/* a format's block from its name: a compressed one from the table above, ASTC_2D_WxH a block of W by H texels in
   128 bits, any other the sum of the widths in its name (each letter group followed by digits: RF32_GF32 is 64 bits,
   A2B10G10R10 is 32), up to the "__" that names a coverage format's other part; a name that has a colour component
   twice (G8B8G8R8, the 4:2:2 formats) is a block of 2 texels across. 0: no block */
static int format_block(const char* name, unsigned* w, unsigned* h, unsigned* bits) {
    size_t k;
    const char* p;
    char seen[32] = {0};
    int nseen = 0, twice = 0;
    for (k = 0; k < sizeof blocks / sizeof blocks[0]; k++)
        if (!strcmp(name, blocks[k].name)) {
            *w = blocks[k].w, *h = blocks[k].h, *bits = blocks[k].bits;
            return 1;
        }
    if (sscanf(name, "ASTC_2D_%uX%u", w, h) == 2) {
        *bits = 128;
        return 1;
    }
    *w = 1, *h = 1, *bits = 0;
    for (p = name; *p && !(p[0] == '_' && p[1] == '_');) {
        const char* start = p;
        if (!isupper((unsigned char)*p)) {
            p++;
            continue;
        }
        while (isupper((unsigned char)*p)) p++;
        if (!isdigit((unsigned char)*p)) continue;
        if (*start == 'R' || *start == 'G' || *start == 'B') {
            int j;
            for (j = 0; j < nseen; j++)
                if (seen[j] == *start) twice = 1;
            if (nseen < (int)sizeof seen) seen[nseen++] = *start;
        }
        *bits += (unsigned)strtoul(p, (char**)&p, 10);
    }
    if (twice) *w = 2;
    return *bits > 0;
}

/* KIND=HEADER:PREFIX: each define PREFIX<NAME> with a number is a format */
static void read_formats(const char* root, const char* kind, const char* spec) {
    char path[4096], header[1024], line[MAX_LINE];
    const char* colon = strchr(spec, ':');
    const char* prefix;
    FILE* f;
    int lineno = 0, n = 0;
    if (!colon || (size_t)(colon - spec) >= sizeof header) die("bad format table %s", spec);
    memcpy(header, spec, (size_t)(colon - spec));
    header[colon - spec] = 0;
    prefix = colon + 1;
    snprintf(path, sizeof path, "%s/%s", root, header);
    f = fopen(path, "r");
    if (!f) die("cannot read %s", path);
    emit("\n(define-mx-formats :%s \"%s\" \"%s\"", kind, header, prefix);
    while (fgets(line, sizeof line, f)) {
        char name[MAX_NAME], value[MAX_NAME];
        unsigned long code;
        unsigned w, h, bits;
        lineno++;
        if (sscanf(line, " #define %127s %127s", name, value) != 2 || !starts(name, prefix)) continue;
        if (!parse_hex(value, &code)) continue; /* the field itself: 6:0, MW(6:0) */
        if (not_a_format(name + strlen(prefix))) continue;
        if (!format_block(name + strlen(prefix), &w, &h, &bits))
            die("%s:%d: the format %s has no size in its name and is not in mxgen's block table", header, lineno,
                name);
        emit("\n  (");
        emit_name(name + strlen(prefix));
        emit(" #x%02lX %u %u %u)", code, w, h, bits);
        n++;
    }
    fclose(f);
    if (!n) die("%s has no %s formats", header, prefix);
    emit(")\n");
}

/* ---- the launch descriptor (--qmd) ------------------------------------------------------------------------------ */

/* "MW(62:32)" or "MW((959+(i)*64):(928+(i)*64))": 1, HI, LO and the stride in bits (0 for a field that is no array) */
static int parse_mw(const char* v, unsigned* hi, unsigned* lo, unsigned* stride) {
    unsigned s2;
    int n = 0;
    if (sscanf(v, "MW(%u:%u)%n", hi, lo, &n) == 2 && v[n] == 0) {
        *stride = 0;
        return *hi >= *lo;
    }
    n = 0;
    if (sscanf(v, "MW((%u+(i)*%u):(%u+(i)*%u))%n", hi, stride, lo, &s2, &n) == 4 && v[n] == 0)
        return *hi >= *lo && *stride == s2 && *stride > 0;
    return 0;
}

/* the fields of PREFIX in HEADER as (FORM ENGINE ...): FORM define-mx-qmd or define-mx-tex. With WORDS, a name of the
   form PREFIX<W>_<FIELD> with HI:LO is bits HI:LO of word W (the sampler's TEXSAMP0_ADDRESS_U) */
static void read_fields(const char* root, const char* form, const char* engine, const char* spec, int words) {
    char path[4096], header[1024], line[MAX_LINE], field[MAX_NAME] = {0};
    const char* colon = strchr(spec, ':');
    const char* prefix;
    unsigned fhi = 0, flo = 0;
    int in_field = 0, lineno = 0, n = 0;
    FILE* f;
    if (!colon || (size_t)(colon - spec) >= sizeof header) die("bad QMD %s", spec);
    memcpy(header, spec, (size_t)(colon - spec));
    header[colon - spec] = 0;
    prefix = colon + 1;
    snprintf(path, sizeof path, "%s/%s", root, header);
    f = fopen(path, "r");
    if (!f) die("cannot read %s", path);
    emit("\n(%s :%s \"%s\" \"%s\"", form, engine, header, prefix);
    while (fgets(line, sizeof line, f)) {
        char name[MAX_NAME], value[MAX_NAME];
        unsigned long hex;
        unsigned hi, lo, stride = 0;
        lineno++;
        if (sscanf(line, " #define %127s %127s", name, value) != 2 || !starts(name, prefix)) continue;
        if (strchr(name, '(')) *strchr(name, '(') = 0; /* NAME(i): its index is in the value */
        {
            const char* nm = name + strlen(prefix);
            size_t fl = strlen(field);
            unsigned word = 0;
            if (words) {
                if (!isdigit((unsigned char)nm[0]) || nm[1] != '_') die("%s:%d: %s has no word", header, lineno, name);
                word = (unsigned)(nm[0] - '0');
                nm += 2;
            }
            if (in_field && parse_hex(value, &hex) && starts(nm, field) && nm[fl] == '_' &&
                (fhi - flo == 31 || hex < (1ul << (fhi - flo + 1)))) {
                emit(" (");
                emit_name(nm + fl + 1);
                emit(" #x%lX)", hex);
                continue;
            }
            if (words && parse_range(value, &hi, &lo))
                hi += 32 * word, lo += 32 * word, stride = 0;
            else if (words || !parse_mw(value, &hi, &lo, &stride))
                die("%s:%d: %s is neither a field nor a value", header, lineno, name);
            if (hi / 32 != lo / 32 || hi - lo > 31) die("%s:%d: the field %s is not in one word", header, lineno, name);
            if (in_field) emit(")");
            emit("\n  (");
            emit_name(nm);
            emit(" %u %u (", hi, lo);
            if (stride) emit("%u", stride);
            emit(")");
            snprintf(field, sizeof field, "%s", nm);
            fhi = hi, flo = lo, in_field = 1, n++;
        }
    }
    fclose(f);
    if (!n) die("%s has no %s fields", header, prefix);
    emit("))\n");
}

static void read_qmd(const char* root, const char* engine, const char* spec) {
    read_fields(root, "define-mx-qmd", engine, spec, 0);
}

/* a texture header's fields (MW), or with a KIND that starts with "tsc" a sampler's (by word) */
static void read_tex(const char* root, const char* kind, const char* spec) {
    read_fields(root, "define-mx-tex", kind, spec, starts(kind, "tsc"));
}

/* the shader program header's fields (MW), one form for each type */
static void read_sph(const char* root, const char* kind, const char* spec) {
    read_fields(root, "define-mx-sph", kind, spec, 0);
}

/* ---- the GMMU's entries (--gmmu) ------------------------------------------------------------------------------- */

#define MAX_FUNCS 256

struct gfunc {
    char name[MAX_NAME]; /* without "gmmu_" */
    int arg;             /* takes (u32 v) */
    char expr[MAX_NAME];
};

static struct gfunc gfuncs[MAX_FUNCS];
static int ngfuncs;

/* the header's "static inline u32 NAME(ARGS) { return EXPR; }" functions, in order */
static void read_gfuncs(const char* root, const char* header) {
    char path[4096], line[MAX_LINE];
    FILE* f;
    struct gfunc* g = NULL;
    snprintf(path, sizeof path, "%s/%s", root, header);
    f = fopen(path, "r");
    if (!f) die("cannot read %s", path);
    while (fgets(line, sizeof line, f)) {
        char* p;
        if (starts(line, "static inline u32 gmmu_")) {
            char* open = strchr(line, '(');
            size_t n;
            if (!open || ngfuncs == MAX_FUNCS) die("%s: a function the generator cannot read: %s", header, line);
            g = &gfuncs[ngfuncs++];
            n = (size_t)(open - (line + strlen("static inline u32 gmmu_")));
            if (n >= MAX_NAME) die("%s: a long name", header);
            memcpy(g->name, line + strlen("static inline u32 gmmu_"), n);
            g->name[n] = 0;
            g->arg = strstr(open, "u32 v") != NULL;
            g->expr[0] = 0;
        } else if (g && (p = strstr(line, "return ")) != NULL) {
            char* end = strchr(p, ';');
            size_t n;
            if (!end) die("%s: %s has no ';'", header, g->name);
            p += strlen("return ");
            n = (size_t)(end - p);
            if (n >= MAX_NAME) die("%s: a long expression", header);
            memcpy(g->expr, p, n);
            g->expr[n] = 0;
            g = NULL;
        }
    }
    fclose(f);
    if (ngfuncs == 0) die("%s has no gmmu_ functions", header);
}

/* "0x1fU", "17U": 1 and the value */
static int parse_const(const char* e, unsigned long* v) {
    char* end;
    *v = strtoul(e, &end, 0);
    if (end == e) return 0;
    if (*end == 'U' || *end == 'u') end++;
    return *end == 0;
}

/* "(v & 0xffU) << 4U": 1, the mask and the shift */
static int parse_mask_shift(const char* e, unsigned long* mask, unsigned* shift) {
    char* end;
    if (!starts(e, "(v & ")) return 0;
    *mask = strtoul(e + 5, &end, 0);
    if (*end == 'U') end++;
    if (!starts(end, ") << ")) return 0;
    *shift = (unsigned)strtoul(end + 5, &end, 0);
    if (*end == 'U') end++;
    return *end == 0;
}

static unsigned low_bit(unsigned long v) {
    unsigned b = 0;
    while (!(v & 1ul)) v >>= 1, b++;
    return b;
}

static unsigned high_bit(unsigned long v) {
    unsigned b = 0;
    while (v >>= 1) b++;
    return b;
}

/* the fields of one entry, ENTRY "pde" or "pte", as (defptentry CHIP-ENTRY ...) */
static void emit_gmmu_entry(const char* chip, const char* entry) {
    char prefix[16];
    int i, j;
    snprintf(prefix, sizeof prefix, "%s_", entry);
    emit("\n(defptentry %s-%s", chip, entry);
    for (i = 0; i < ngfuncs; i++) {
        const char* n = gfuncs[i].name;
        size_t fl = strlen(n);
        char field[MAX_NAME];
        unsigned long word, mask = 0, ored = 0, width = 0;
        unsigned shift = 0, lo, hi;
        int placed = 0, has_f = 0, has_s = 0;
        if (!starts(n, prefix) || fl < 2 || strcmp(n + fl - 2, "_w") != 0) continue;
        memcpy(field, n + strlen(prefix), fl - 2 - strlen(prefix));
        field[fl - 2 - strlen(prefix)] = 0;
        if (!parse_const(gfuncs[i].expr, &word) || word > 1) die("%s: the word of %s is not 0 or 1", entry, field);
        if (strlen(field) > 4 && !strcmp(field + strlen(field) - 4, "_vid")) {
            emit("\n  ;; ");
            emit_name(field);
            emit(": dropped, video memory's address (the T210 has none; it lies over the _sys address)");
            continue;
        }
        /* its bits */
        for (j = 0; j < ngfuncs; j++) {
            const char* m = gfuncs[j].name;
            size_t pl = strlen(prefix) + strlen(field);
            unsigned long v;
            if (!starts(m, prefix) || strncmp(m + strlen(prefix), field, strlen(field)) != 0 || m[pl] != '_') continue;
            if (!strcmp(m + pl, "_f") && gfuncs[j].arg) {
                if (!parse_mask_shift(gfuncs[j].expr, &mask, &shift)) die("%s: %s's _f(v) is not (v & M) << S", entry, field);
                has_f = 1;
            } else if (!strcmp(m + pl, "_s")) {
                if (!parse_const(gfuncs[j].expr, &width)) die("%s: %s's _s", entry, field);
                has_s = 1;
            } else if (strlen(m + pl) > 2 && !strcmp(m + strlen(m) - 2, "_f") && !gfuncs[j].arg) {
                if (!parse_const(gfuncs[j].expr, &v)) die("%s: a value of %s", entry, field);
                ored |= v;
            }
        }
        if (has_f) {
            unsigned long w = 0;
            while (mask >> w & 1ul) w++;
            if (mask >> w) die("%s: the mask of %s has a hole", entry, field);
            lo = shift;
            hi = shift + (unsigned)w - 1;
            placed = 1;
        } else if (ored) {
            lo = low_bit(ored);
            hi = has_s ? lo + (unsigned)width - 1 : high_bit(ored);
            placed = 1;
        } else {
            lo = hi = 0;
        }
        if (!placed) {
            emit("\n  ;; ");
            emit_name(field);
            emit(" (word %lu): not placed: the header gives it no mask, and its values are all 0", word);
            continue;
        }
        if (has_s && hi - lo + 1 != width) die("%s: %s's _s %lu and its bits %u:%u differ", entry, field, width, hi, lo);
        emit("\n  (");
        emit_name(field);
        emit(" %lu %lu", word * 32 + hi, word * 32 + lo);
        /* its values: VALUE_f in place, VALUE_v as numbers */
        {
            int nv = 0;
            for (j = 0; j < ngfuncs; j++) {
                const char* m = gfuncs[j].name;
                size_t pl = strlen(prefix) + strlen(field);
                size_t ml = strlen(m);
                unsigned long v;
                char value[MAX_NAME];
                int in_place;
                if (gfuncs[j].arg || !starts(m, prefix) || strncmp(m + strlen(prefix), field, strlen(field)) != 0 ||
                    m[pl] != '_' || ml < pl + 3)
                    continue;
                if (!strcmp(m + ml - 2, "_f"))
                    in_place = 1;
                else if (!strcmp(m + ml - 2, "_v"))
                    in_place = 0;
                else
                    continue;
                /* a value of a longer field (vol_small is not a value of vol) */
                {
                    int k, longer = 0;
                    for (k = 0; k < ngfuncs; k++) {
                        const char* o = gfuncs[k].name;
                        size_t ol = strlen(o);
                        if (ol > 2 && !strcmp(o + ol - 2, "_w") && ol - 2 > pl && !strncmp(m, o, ol - 2) && m[ol - 2] == '_')
                            longer = 1;
                    }
                    if (longer) continue;
                }
                memcpy(value, m + pl + 1, ml - 2 - pl - 1);
                value[ml - 2 - pl - 1] = 0;
                if (!parse_const(gfuncs[j].expr, &v)) die("%s: the value %s of %s", entry, value, field);
                if (in_place) v >>= lo;
                emit(nv++ ? " (:" : " :values ((:");
                emit_name(value);
                emit(" %lu)", v);
            }
            if (nv) emit(")");
        }
        emit(")");
    }
    emit(")\n");
}

static void read_gmmu(const char* root, const char* chip, const char* header) {
    int i;
    read_gfuncs(root, header);
    emit_gmmu_entry(chip, "pde");
    emit_gmmu_entry(chip, "pte");
    /* the functions of no field: constants */
    for (i = 0; i < ngfuncs; i++) {
        const char* n = gfuncs[i].name;
        unsigned long v;
        size_t nl = strlen(n);
        if (gfuncs[i].arg || nl < 3 || strcmp(n + nl - 2, "_v") != 0) continue;
        if (!strstr(n, "address_shift") && !strstr(n, "__size")) continue;
        if (!parse_const(gfuncs[i].expr, &v)) die("the constant %s", n);
        emit("(defconstant +%s-", chip);
        {
            char c[MAX_NAME];
            size_t k, o = 0;
            for (k = 0; k + 2 < nl && o + 1 < sizeof c; k++)
                if (!(n[k] == '_' && n[k + 1] == '_')) c[o++] = n[k];
            c[o] = 0;
            emit_name(c);
        }
        emit("+ %lu)\n", v);
    }
}

int main(int argc, char** argv) {
    const char *root = NULL, *version = NULL, *outp = NULL, *model = NULL, *base;
    char test[64];
    int formats = 0, qmd = 0, tex = 0, gmmu = 0, sph = 0;
    const char* specs[MAX_CLASSES];
    int nspecs = 0, i;
    FILE* f;
    for (i = 1; i < argc; i++) {
        if (!strcmp(argv[i], "--root") && i + 1 < argc)
            root = argv[++i];
        else if (!strcmp(argv[i], "--version") && i + 1 < argc)
            version = argv[++i];
        else if (!strcmp(argv[i], "--formats"))
            formats = 1;
        else if (!strcmp(argv[i], "--qmd"))
            qmd = 1;
        else if (!strcmp(argv[i], "--tex"))
            tex = 1;
        else if (!strcmp(argv[i], "--gmmu"))
            gmmu = 1;
        else if (!strcmp(argv[i], "--sph"))
            sph = 1;
        else if (!strcmp(argv[i], "--model") && i + 1 < argc)
            model = argv[++i];
        else if (!strcmp(argv[i], "-o") && i + 1 < argc)
            outp = argv[++i];
        else if (strchr(argv[i], '=') && nspecs < MAX_CLASSES)
            specs[nspecs++] = argv[i];
        else
            die("usage: mxgen [--formats | --qmd | --tex | --sph | --gmmu] [--model NAME] --root DIR --version V -o OUT.lisp ENGINE=HEADER[:PREFIX]...");
    }
    if (!root || !version || !outp || !nspecs) die("usage: mxgen --root DIR --version V -o OUT.lisp ENGINE=HEADER...");
    out = malloc(MAX_OUT);
    if (!out) die("out of memory");
    if (formats + qmd + tex + gmmu + sph > 1) die("--formats, --qmd, --tex, --sph and --gmmu are separate runs");
    if (model && (formats || tex || gmmu || sph)) die("--model goes with the class tables or --qmd only");
    base = strrchr(outp, '/') ? strrchr(outp, '/') + 1 : outp;
    /* the regen test of OUT: maxwell_<base>_regen of a model's file (maxwell_ga10f_regen, maxwell_qmd3_regen) */
    if (model && (strlen(base) < 6 || strlen(base) > 40 || strcmp(base + strlen(base) - 5, ".lisp")))
        die("--model writes NAME.lisp, not %s", base);
    if (model)
        snprintf(test, sizeof test, "maxwell_%.*s_regen", (int)(strlen(base) - 5), base);
    if (model && qmd)
        emit(";;;; %s - the %s GPU's compute class's launch descriptor, generated by tools/mxgen: do not edit.\n", base,
             model);
    else if (model)
        emit(";;;; %s - the %s GPU's classes' methods, generated by tools/mxgen: do not edit.\n", base, model);
    else if (sph)
        emit(";;;; sph.lisp - the Maxwell shader program header's fields, generated by tools/mxgen: do not edit.\n");
    else if (gmmu)
        emit(";;;; gmmu.lisp - the GM20B GMMU's page directory and page table entries, generated by tools/mxgen: do not edit.\n");
    else if (tex)
        emit(";;;; tex.lisp - the Maxwell texture header's and sampler's fields, generated by tools/mxgen: do not edit.\n");
    else if (qmd)
        emit(";;;; qmd.lisp - the Maxwell compute class's launch descriptor, generated by tools/mxgen: do not edit.\n");
    else if (formats)
        emit(";;;; formats.lisp - the Maxwell GPU's formats and their blocks, generated by tools/mxgen: do not edit.\n");
    else
        emit(";;;; methods.lisp - the Maxwell classes' methods, generated by tools/mxgen: do not edit.\n");
    emit(";;;; SPDX-License-Identifier: GPL-3.0-or-later\n;;;;\n");
    if (gmmu)
        emit(";;;; From NVIDIA's nvgpu ([NVGPU]), commit %s, whose file's copyright line is:\n", version);
    else
        emit(";;;; From NVIDIA's open-gpu-doc ([OPENGPUDOC]), commit %s, whose files' copyright lines are:\n", version);
    for (i = 0; i < nspecs; i++) {
        char header[1024];
        const char* h = strchr(specs[i], '=') + 1;
        size_t n = (formats || qmd || tex || sph) && strchr(h, ':') ? (size_t)(strchr(h, ':') - h) : strlen(h);
        if (n >= sizeof header) die("bad spec %s", specs[i]);
        memcpy(header, h, n);
        header[n] = 0;
        {
            int j, dup = 0;
            for (j = 0; j < i; j++) dup |= !strncmp(strchr(specs[j], '=') + 1, header, n);
            if (!dup) emit_copyright(root, header);
        }
    }
    emit(";;;; whose licence is MIT:\n");
    emit(";;;;   Permission is hereby granted, free of charge, to any person obtaining a copy of this software and\n");
    emit(";;;;   associated documentation files (the \"Software\"), to deal in the Software without restriction,\n");
    emit(";;;;   including without limitation the rights to use, copy, modify, merge, publish, distribute,\n");
    emit(";;;;   sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is\n");
    emit(";;;;   furnished to do so, subject to the following conditions:\n");
    emit(";;;;   The above copyright notice and this permission notice shall be included in all copies or\n");
    emit(";;;;   substantial portions of the Software.\n");
    emit(";;;;   THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT\n");
    emit(";;;;   NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND\n");
    emit(";;;;   NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES\n");
    emit(";;;;   OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN\n");
    emit(";;;;   CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.\n;;;;\n");
    if (sph) {
        emit(";;;; Made again with the target maxwell_gen (XSPE_REGEN); the test maxwell_sph_regen checks this file\n");
        emit(";;;; against a fresh run. src/isa/sm53/sph.lisp reads the forms: (define-mx-sph KIND HEADER PREFIX\n");
        emit(";;;; (FIELD HI LO (STRIDE...) (VALUE N)...)...): bits of the header's words (bit 32 w + b is bit b of\n");
        emit(";;;; word w), the stride in bits.\n\n");
    } else if (gmmu) {
        emit(";;;; Made again with the target maxwell_gen (XSPE_REGEN); the test maxwell_gmmu_regen checks this file\n");
        emit(";;;; against a fresh run. src/isa/sm53/mmu.lisp gives the fields their classes (src/core/pt.lisp):\n");
        emit(";;;; (defptentry ENTRY (FIELD HI LO [:values ((:VALUE N)...)])...), bits of the 64-bit entry, LSB-0.\n\n");
    } else if (tex) {
        emit(";;;; Made again with the target maxwell_gen (XSPE_REGEN); the test maxwell_tex_regen checks this file\n");
        emit(";;;; against a fresh run. src/isa/sm53/tic.lisp reads the forms: (define-mx-tex KIND HEADER PREFIX\n");
        emit(";;;; (FIELD HI LO (STRIDE...) (VALUE N)...)...): bits of the descriptor's words (bit 32 w + b is bit b\n");
        emit(";;;; of word w).\n\n");
    } else if (qmd) {
        emit(";;;; Made again with the target maxwell_gen (XSPE_REGEN); the test %s checks this file\n",
             model ? test : "maxwell_qmd_regen");
        emit(";;;; against a fresh run. src/isa/sm53/compute.lisp reads the forms: (define-mx-qmd ENGINE HEADER\n");
        emit(";;;; PREFIX (FIELD HI LO (STRIDE...) (VALUE N)...)...): bits of its words, the stride in bits.\n\n");
    } else if (formats) {
        emit(";;;; The blocks of the compressed formats are the Vulkan registry's for the same codecs ([VKXML]).\n;;;;\n");
        emit(";;;; Made again with the target maxwell_gen (XSPE_REGEN); the test maxwell_formats_regen checks this file\n");
        emit(";;;; against a fresh run. src/isa/sm53/format.lisp reads the forms: (define-mx-formats KIND HEADER\n");
        emit(";;;; PREFIX (FORMAT CODE WIDTH HEIGHT BITS)...): a block of WIDTH by HEIGHT texels in BITS bits.\n\n");
    } else if (model) {
        emit(";;;; Made again with the target maxwell_gen (XSPE_REGEN); the test %s checks this file against a\n",
             test);
        emit(";;;; fresh run. src/isa/sm53/defmx.lisp reads the forms: (define-mx-class ENGINE CLASS NAME HEADER\n");
        emit(";;;; (METHOD INDEX (STRIDE...) ((FIELD HI LO (VALUE N)...)...))...), indices and strides in methods.\n\n");
    } else {
        emit(";;;; Made again with the target maxwell_gen (XSPE_REGEN); the test maxwell_regen checks this file against a\n");
        emit(";;;; fresh run. src/isa/sm53/defmx.lisp reads the forms: (define-mx-class ENGINE CLASS NAME HEADER\n");
        emit(";;;; (METHOD INDEX (STRIDE...) ((FIELD HI LO (VALUE N)...)...))...), indices and strides in methods.\n\n");
    }
    emit("(in-package :isa.sm53)\n");
    for (i = 0; i < nspecs; i++) {
        char engine[32];
        const char* eq = strchr(specs[i], '=');
        size_t n = (size_t)(eq - specs[i]);
        if (n == 0 || n >= sizeof engine) die("bad class %s", specs[i]);
        memcpy(engine, specs[i], n);
        engine[n] = 0;
        if (sph)
            read_sph(root, engine, eq + 1);
        else if (gmmu)
            read_gmmu(root, engine, eq + 1);
        else if (tex)
            read_tex(root, engine, eq + 1);
        else if (qmd)
            read_qmd(root, engine, eq + 1);
        else if (formats)
            read_formats(root, engine, eq + 1);
        else
            read_class(root, engine, eq + 1);
    }
    /* rewrite only on a change */
    f = fopen(outp, "rb");
    if (f) {
        char* old = malloc(out_n + 1);
        size_t got = old ? fread(old, 1, out_n + 1, f) : 0;
        int same = old && got == out_n && memcmp(old, out, out_n) == 0;
        free(old);
        fclose(f);
        if (same) return 0;
    }
    f = fopen(outp, "wb");
    if (!f || fwrite(out, 1, out_n, f) != out_n || fclose(f) != 0) die("cannot write %s", outp);
    return 0;
}
