/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the ScarletNX contributors
   From ScarletNX's tools/hookgen/hookgen.c ([SCARLETNX] in docs/refs.md): its parser of the hook language
   (docs/platforms/nx/hooks.md in ScarletNX), its checks of versions and struct layouts, and its split of each hook's
   versions at the bounds of the structs it uses, in C99; a writer of Lisp in place of its C adapters and tables. */
/* hookgen: Horizon's nn hooks for xspe. It reads ScarletNX's .hook files and writes one Lisp file of forms
   (src/sys/horizon/nn/hook.lisp reads them), which is committed (src/sys/horizon/nn/gen/hooks.lisp):

     (defhook-family NAME)                     a family line, in spec order
     (defhook-struct "nn::os::X" SYMBOL INDEX :key K :lo LO :hi HI :size N :fields ((NAME TYPE OFFSET) ...))
                                               one declaration of a struct, its variants in version order
     (defhook-decl "SYMBOL" :family F :handler H :ret TYPE :args ((NAME TYPE) ...) :key K :lo LO :hi HI
                   :layouts ((STRUCT INDEX) ...) :pure 0|1 :check C :pattern 0|1 :a32 0|1|2 :line N)
                                               one entry of the table: a hook for one range of versions, with one
                                               variant of each struct it uses, sorted by symbol, then by version

   The types are the language's: :void :bool :u8 :u16 :u32 :u64 :i8 :i16 :i32 :i64 :addr :f32 :f64 :usize :isize.
   A pointer is :addr. Names are Lisp's: a handler, an argument, a field or a family in lower case with '-' for '_',
   a struct's symbol its name with "::" as '-' (nn-os-light-event-type). A version key is :any, :sdk, :nvn or :movie;
   [LO, HI) are its packed versions (sdk x << 16 | y << 8 | z), :any 0 to #xFFFFFFFF. A buffer's use (in[...]) is
   read and dropped: xspe has no verify mode. A pattern (a '*' in the symbol) is written with :pattern 1.

   An include line names a C header (found under --root or -I DIR): hookgen reads its typedefs so that pointer
   types (NVNdevice*, void* typedefs, function pointers) become :addr and enums become :i32.
   Not taken from ScarletNX's language: address hooks ([BUILDID:OFF]), NID hooks (--vita) and route lines
   (read and dropped: xspe routes no call, each hook takes its function's entry or a stub site).

   Usage: hookgen --root DIR [-I DIR]... -o OUT.lisp SPEC...   (each SPEC relative to DIR, ScarletNX's src/; the header names
   each SPEC, not DIR, which is a path of this machine)
   The output is only rewritten when it changes. */
#include <ctype.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(__GNUC__)
#define NORETURN __attribute__((noreturn))
#else
#define NORETURN
#endif

#define MAX_HOOKS    2048
#define MAX_ENTRIES  2048
#define MAX_FAMILIES 64
#define MAX_ARGS     24
#define MAX_USES     4
#define MAX_RANGES32 4
#define MAX_VARIANTS 256
#define MAX_FIELDS   64
#define MAX_NAME     256
#define MAX_SPECS    64
#define MAX_TYPES    1024
#define MAX_DIRS     32
#define UNBOUNDED    0xFFFFFFFFul

typedef enum { T_VOID, T_BOOL, T_U8, T_U16, T_U32, T_U64, T_I8, T_I16, T_I32, T_I64, T_ADDR, T_F32, T_F64,
               T_USIZE, T_ISIZE } Kind;
static const struct {
    const char* name;
    unsigned bytes;
} kinds[] = {{"void", 0}, {"bool", 1}, {"u8", 1},   {"u16", 2},  {"u32", 4},  {"u64", 8},   {"i8", 1},    {"i16", 2},
             {"i32", 4},  {"i64", 8},  {"addr", 8}, {"f32", 4},  {"f64", 8},  {"usize", 8}, {"isize", 8}};

enum { K_ANY, K_SDK, K_NVN, K_MOVIE };
static const char* const key_name[] = {"any", "sdk", "nvn", "movie"};

typedef struct {
    int key;
    unsigned long lo, hi;
} Range;

typedef struct {
    Kind kind;
    char name[MAX_NAME];
} Arg;

enum { FOR_A32_TOO = 1, FOR_A32_ALONE };
typedef struct {
    char symbol[MAX_NAME], handler[MAX_NAME], check[MAX_NAME];
    int pattern, nargs, line, family, nuses, pure, a32;
    Arg args[MAX_ARGS];
    Kind ret;
    Range range;
    Range range32[MAX_RANGES32];
    int nrange32;
    char use_name[MAX_USES][MAX_NAME];
    int use[MAX_USES];
} Hook;

typedef struct {
    Kind kind;
    char name[MAX_NAME];
    unsigned long offset;
} Field;

typedef struct {
    char name[MAX_NAME];
    Field fields[MAX_FIELDS];
    int nfields, line, first, index;
    unsigned long size;
    Range range;
} Variant;

typedef struct {
    int hook;
    Range range;
    int variant[MAX_USES];
} Entry;

static Hook hooks[MAX_HOOKS];
static int nhooks;
static Variant variants[MAX_VARIANTS];
static int nvariants;
static Entry entries[MAX_ENTRIES];
static int nentries;
static char families[MAX_FAMILIES][MAX_NAME];
static int nfamilies;
static const char* spec_path;
static struct {
    const char* path;
    int base;
} spec_read[MAX_SPECS];
static int nspec_read, lines_read, spec_families, cur_family = -1;
enum { H_OTHER, H_ENUM, H_POINTER };
static struct {
    char name[MAX_NAME];
    int what;
} types[MAX_TYPES];
static int ntypes;
static char include_name[MAX_NAME];
static int include_line;
static const char* include_dirs[MAX_DIRS];
static int ninclude_dirs;

static char* obuf;
static size_t olen, ocap;

/* ---- messages: a line of all the specs read names its spec and its own line there -------------------------------- */
static int spec_of(int line) {
    int i = nspec_read - 1;
    while (i > 0 && line <= spec_read[i].base) i--;
    return i;
}
static int local(int line) { return nspec_read ? line - spec_read[spec_of(line)].base : line; }
static const char* ref(int a, int b) {
    static char buf[MAX_NAME + 32];
    if (spec_of(a) == spec_of(b))
        sprintf(buf, "line %d", local(a));
    else
        sprintf(buf, "%.*s:%d", MAX_NAME, spec_read[spec_of(a)].path, local(a));
    return buf;
}
static NORETURN void fail(int line, const char* fmt, ...) {
    va_list ap;
    if (line)
        fprintf(stderr, "%s:%d: ", nspec_read ? spec_read[spec_of(line)].path : spec_path, local(line));
    else
        fprintf(stderr, "hookgen: ");
    va_start(ap, fmt);
    vfprintf(stderr, fmt, ap);
    va_end(ap);
    fputc('\n', stderr);
    exit(1);
}

static void out(const char* fmt, ...) {
    va_list ap;
    int n;
    va_start(ap, fmt);
    n = vsnprintf(NULL, 0, fmt, ap);
    va_end(ap);
    if (n < 0) fail(0, "a formatting error");
    if (olen + (size_t)n + 1 > ocap) {
        ocap = (olen + (size_t)n + 1) * 2;
        obuf = (char*)realloc(obuf, ocap);
        if (!obuf) fail(0, "out of memory");
    }
    va_start(ap, fmt);
    vsnprintf(obuf + olen, (size_t)n + 1, fmt, ap);
    va_end(ap);
    olen += (size_t)n;
}

/* write the output to path unless the file holds it already */
static void flush(const char* path) {
    FILE* f = fopen(path, "rb");
    if (f) {
        size_t n = 0;
        char* old = (char*)malloc(olen + 1);
        if (old) n = fread(old, 1, olen + 1, f);
        fclose(f);
        if (old && n == olen && !memcmp(old, obuf, olen)) {
            free(old);
            return;
        }
        free(old);
    }
    f = fopen(path, "wb");
    if (!f || fwrite(obuf, 1, olen, f) != olen || fclose(f)) fail(0, "cannot write %s", path);
}

/* ---- the lexer ------------------------------------------------------------------------------------------------- */
static const char* skip_space(const char* p) {
    while (*p == ' ' || *p == '\t') p++;
    return p;
}
static const char* word(const char* p, char* buf, int line, const char* what) {
    size_t n = 0;
    int star = !strcmp(what, "symbol");
    p = skip_space(p);
    while (isalnum((unsigned char)*p) || *p == '_' || *p == '.' || *p == '$' || (star && *p == '*')) {
        if (n + 1 >= MAX_NAME) fail(line, "the %s is too long", what);
        buf[n++] = *p++;
    }
    buf[n] = 0;
    if (!n) fail(line, "expected the %s", what);
    return p;
}
static const char* expect(const char* p, const char* token, int line) {
    size_t n = strlen(token);
    p = skip_space(p);
    if (strncmp(p, token, n)) fail(line, "expected '%s'", token);
    return p + n;
}
static int keyword(const char* p, const char* w) {
    size_t n = strlen(w);
    return !strncmp(p, w, n) && (p[n] == ' ' || p[n] == '\t' || !p[n]);
}
static Kind find_kind(const char* name, int line) {
    size_t i;
    for (i = 0; i < sizeof kinds / sizeof *kinds; i++)
        if (!strcmp(kinds[i].name, name)) return (Kind)i;
    fail(line, "unknown type '%s'", name);
}
static int is_identifier(const char* s) {
    if (!isalpha((unsigned char)*s) && *s != '_') return 0;
    for (; *s; s++)
        if (!isalnum((unsigned char)*s) && *s != '_') return 0;
    return 1;
}
static const char* number(const char* p, unsigned long* v, int line, const char* what) {
    int hex, digits = 0;
    p = skip_space(p);
    hex = p[0] == '0' && (p[1] == 'x' || p[1] == 'X');
    if (hex) p += 2;
    *v = 0;
    while (hex ? isxdigit((unsigned char)*p) : isdigit((unsigned char)*p)) {
        int d = isdigit((unsigned char)*p) ? *p - '0' : tolower((unsigned char)*p) - 'a' + 10;
        *v = *v * (hex ? 16u : 10u) + (unsigned long)d;
        if (*v > 0xFFFFFFFFul) fail(line, "the %s is too large", what);
        p++, digits++;
    }
    if (!digits) fail(line, "expected the %s", what);
    return p;
}
static int const_word(const char* p) { return !strncmp(p, "const", 5) && !isalnum((unsigned char)p[5]) && p[5] != '_'; }

/* ---- the include line's header (from ScarletNX's tools/hookgen/hookgen.c) ------------------------------------ */
static int c_token(const char** pp, char* tok, const char* path) {
    const char* p = *pp;
    int t;
    for (;;) {
        while (isspace((unsigned char)*p)) p++;
        if (p[0] == '/' && p[1] == '*') {
            const char* end = strstr(p + 2, "*/");
            p = end ? end + 2 : p + strlen(p);
        } else if (p[0] == '/' && p[1] == '/') {
            p += strcspn(p, "\n");
        } else if (*p == '#') {
            while (*p && *p != '\n') p += p[0] == '\\' && p[1] ? 2 : 1;
        } else if (*p == '"' || *p == '\'') {
            char quote = *p++;
            while (*p && *p != quote) p += p[0] == '\\' && p[1] ? 2 : 1;
            if (*p) p++;
        } else if (isdigit((unsigned char)*p)) {
            while (isalnum((unsigned char)*p) || *p == '_' || *p == '.') p++;
        } else {
            break;
        }
    }
    if (isalpha((unsigned char)*p) || *p == '_') {
        size_t n = 0;
        while (isalnum((unsigned char)*p) || *p == '_') {
            if (n + 1 >= MAX_NAME) fail(0, "%s: an identifier is too long", path);
            tok[n++] = *p++;
        }
        tok[n] = 0;
        t = 1;
    } else {
        t = (unsigned char)*p;
        if (*p) p++;
    }
    *pp = p;
    return t;
}

static void read_header(int line) {
    char path[4096], tok[MAX_NAME];
    const char* p;
    char* text;
    long size = 0;
    FILE* f = NULL;
    int i, t;
    for (i = 0; !f && i < ninclude_dirs; i++) {
        snprintf(path, sizeof path, "%s/%s", include_dirs[i], include_name);
        f = fopen(path, "rb");
    }
    if (!f) fail(line, "cannot find %s: give the folder it is in with --root or -I", include_name);
    if (fseek(f, 0, SEEK_END) || (size = ftell(f)) < 0 || fseek(f, 0, SEEK_SET)) fail(line, "cannot read %s", path);
    text = (char*)malloc((size_t)size + 1);
    if (!text) fail(0, "out of memory");
    if (fread(text, 1, (size_t)size, f) != (size_t)size) fail(line, "cannot read %s", path);
    text[size] = 0;
    fclose(f);
    p = text;
    while ((t = c_token(&p, tok, path)) != 0) {
        char name[MAX_NAME] = {0}, last_name[MAX_NAME] = {0}, fn_name[MAX_NAME] = {0};
        int depth = 0, what = H_OTHER, star = 0, last[3] = {0, 0, 0};
        if (t != 1 || strcmp(tok, "typedef")) continue;
        t = c_token(&p, tok, path);
        if (t == 1 && !strcmp(tok, "enum")) what = H_ENUM;
        for (; t && !(t == ';' && !depth); t = c_token(&p, tok, path)) {
            if (t == ')' && depth == 1 && last[0] == '(' && last[1] == '*' && last[2] == 1)
                strcpy(fn_name, last_name);
            if (t == '{' || t == '(' || t == '[') depth++;
            if (t == '}' || t == ')' || t == ']') depth--;
            if (t == '*' && !depth) star = 1;
            if (t == 1) {
                strcpy(last_name, tok);
                if (!depth) strcpy(name, tok);
            }
            last[0] = last[1], last[1] = last[2], last[2] = t;
        }
        if (fn_name[0]) strcpy(name, fn_name), star = 1;
        if (!name[0]) continue;
        if (ntypes == MAX_TYPES) fail(line, "%s declares more than %d types", include_name, MAX_TYPES);
        strcpy(types[ntypes].name, name);
        types[ntypes++].what = star ? H_POINTER : what;
    }
    free(text);
}

static void parse_include(const char* p, int line) {
    size_t n = 0;
    if (include_name[0]) fail(line, "a spec has one include line, on %s", ref(include_line, line));
    include_line = line;
    p = expect(p, "\"", line);
    while (*p && *p != '"') {
        if (n + 1 >= MAX_NAME) fail(line, "the header's name is too long");
        include_name[n++] = *p++;
    }
    include_name[n] = 0;
    if (*p != '"' || !n) fail(line, "expected the header's name in quotes");
    if (*skip_space(p + 1)) fail(line, "unexpected text after the header's name");
    read_header(line);
}

/* a type: a kind, a type of the include line's header, or either followed by '*'s (each optionally followed by
   const) after an optional const. Its kind (T_ADDR for a pointer); the text after it */
static const char* parse_type(const char* p, Kind* kind, int line, const char* what) {
    char base[MAX_NAME];
    int is_const = 0, stars = 0, k = -1, t = -1, i;
    p = skip_space(p);
    if (const_word(p)) is_const = 1, p += 5;
    p = word(p, base, line, what);
    for (i = 0; k < 0 && i < (int)(sizeof kinds / sizeof *kinds); i++)
        if (!strcmp(kinds[i].name, base)) k = i;
    for (i = 0; k < 0 && t < 0 && i < ntypes; i++)
        if (!strcmp(types[i].name, base)) t = i;
    if (k < 0 && t < 0 && strcmp(base, "char")) fail(line, "unknown type '%s'", base);
    for (;;) {
        const char* q = skip_space(p);
        if (*q == '*') {
            stars++;
            p = q + 1;
        } else if (stars && const_word(q) && *skip_space(q + 5) == '*') {
            p = q + 5;
        } else {
            break;
        }
    }
    if (stars && const_word(skip_space(p))) fail(line, "a const after the last '*' says nothing to the caller");
    if (stars) {
        *kind = T_ADDR;
        return p;
    }
    if (is_const) fail(line, "const %s has no '*' after it", base);
    if (k >= 0) {
        *kind = (Kind)k;
        return p;
    }
    if (t < 0 || types[t].what == H_OTHER)
        fail(line, "%s is passed by value, but it isn't %s's enum or pointer", base,
             include_name[0] ? include_name : "the include line");
    *kind = types[t].what == H_ENUM ? T_I32 : T_ADDR;
    return p;
}

/* the handler a symbol names: a '_' before its first capital, after a part in lower case */
static int derived_handler(const char* symbol, char* buf) {
    size_t i = 0;
    if (!islower((unsigned char)symbol[0])) return 0;
    while (islower((unsigned char)symbol[i]) || isdigit((unsigned char)symbol[i])) i++;
    if (!isupper((unsigned char)symbol[i]) || strlen(symbol) + 2 > MAX_NAME) return 0;
    memcpy(buf, symbol, i);
    buf[i] = '_';
    strcpy(buf + i + 1, symbol + i);
    return is_identifier(buf);
}

static const char* version(const char* p, int key, unsigned long* v, int line) {
    char text[64];
    const char* s = text;
    unsigned long part[3] = {0, 0, 0};
    int nparts = 0, most = key == K_NVN ? 2 : 3;
    size_t n = 0;
    p = skip_space(p);
    while (isalnum((unsigned char)*p) || *p == '.' || *p == '_') {
        if (n + 1 >= sizeof text) fail(line, "malformed version: too long");
        text[n++] = *p++;
    }
    text[n] = 0;
    if (!n) fail(line, "expected a version");
    for (;;) {
        int digits = 0;
        if (nparts == most) fail(line, "malformed version '%s': at most %d parts", text, most);
        while (isdigit((unsigned char)*s)) {
            part[nparts] = part[nparts] * 10 + (unsigned long)(*s++ - '0');
            if (part[nparts] > 65535) fail(line, "malformed version '%s': a part is too large", text);
            digits++;
        }
        if (!digits) fail(line, "malformed version '%s'", text);
        nparts++;
        if (!*s) break;
        if (*s++ != '.') fail(line, "malformed version '%s'", text);
    }
    if (key != K_NVN) {
        if (part[0] > 255 || part[1] > 255 || part[2] > 255) fail(line, "malformed version '%s'", text);
        *v = part[0] << 16 | part[1] << 8 | part[2];
    } else {
        if (part[0] > 255) fail(line, "malformed version '%s'", text);
        *v = part[0] << 16 | part[1];
    }
    return p;
}

/* @version([KEY] OP VERSION, ...), p after "@version": the text after its ')' */
static const char* parse_version(const char* p, Range* r, int line) {
    char key[MAX_NAME];
    p = expect(p, "(", line);
    p = skip_space(p);
    r->key = K_SDK;
    r->lo = 0;
    r->hi = UNBOUNDED;
    if (isalpha((unsigned char)*p)) {
        size_t n = 0;
        while (isalnum((unsigned char)*p) || *p == '_') {
            if (n + 1 >= sizeof key) fail(line, "the version key is too long");
            key[n++] = *p++;
        }
        key[n] = 0;
        if (!strcmp(key, "sdk"))
            r->key = K_SDK;
        else if (!strcmp(key, "nvn"))
            r->key = K_NVN;
        else if (!strcmp(key, "movie"))
            r->key = K_MOVIE;
        else
            fail(line, "unknown version key '%s' (sdk, nvn or movie)", key);
    }
    for (;;) {
        unsigned long v;
        int op;
        p = skip_space(p);
        if (!strncmp(p, ">=", 2))
            op = 0, p += 2;
        else if (!strncmp(p, "<=", 2))
            op = 1, p += 2;
        else if (!strncmp(p, "==", 2))
            op = 2, p += 2;
        else if (*p == '>')
            op = 3, p++;
        else if (*p == '<')
            op = 4, p++;
        else
            fail(line, "expected a comparison (>=, >, <=, <, ==)");
        p = version(p, r->key, &v, line);
        if ((op == 0 || op == 2) && v > r->lo) r->lo = v;
        if (op == 3 && v + 1 > r->lo) r->lo = v + 1;
        if ((op == 1 || op == 2) && v + 1 < r->hi) r->hi = v + 1;
        if (op == 4 && v < r->hi) r->hi = v;
        p = skip_space(p);
        if (*p == ')') break;
        if (*p != ',') fail(line, "expected ',' or ')'");
        p++;
    }
    if (r->lo >= r->hi) fail(line, "no version satisfies this @version");
    return p + 1;
}

/* a buffer's use and length after an argument, read and dropped (xspe has no verify mode) */
static const char* skip_buffer(const char* p, const Arg* a, int line) {
    char mode[MAX_NAME];
    p = word(p, mode, line, "buffer's use");
    if (strcmp(mode, "in") && strcmp(mode, "out") && strcmp(mode, "inout"))
        fail(line, "expected in[...], out[...] or inout[...] after %s, not %s", a->name, mode);
    if (a->kind != T_ADDR) fail(line, "only an addr or a pointer argument is a buffer, not %s", a->name);
    p = expect(p, "[", line);
    while (*p && *p != ']') p++;
    return expect(p, "]", line);
}

static void parse_hook(const char* p, int line, const Range* range, int nranges, int alone) {
    Hook* h;
    char derived[MAX_NAME];
    if (nhooks == MAX_HOOKS) fail(line, "more than %d hooks", MAX_HOOKS);
    if (cur_family < 0) fail(line, "a hook comes after a family line, which names its family");
    h = &hooks[nhooks++];
    memset(h, 0, sizeof *h);
    h->line = line;
    h->family = cur_family;
    h->range = *range;
    memcpy(h->range32, range, (size_t)nranges * sizeof *range);
    h->nrange32 = nranges;
    h->a32 = alone ? FOR_A32_ALONE : 0;
    p = word(p, h->symbol, line, "symbol");
    h->pattern = strchr(h->symbol, '*') != NULL;
    p = expect(p, "(", line);
    p = skip_space(p);
    while (*p != ')') {
        Arg* a;
        if (h->nargs == MAX_ARGS) fail(line, "more than %d arguments", MAX_ARGS);
        a = &h->args[h->nargs++];
        p = parse_type(p, &a->kind, line, "argument's type");
        if (a->kind == T_VOID) fail(line, "an argument can't be void");
        p = word(p, a->name, line, "argument's name");
        if (!is_identifier(a->name) || !strcmp(a->name, "c")) fail(line, "'%s' can't name an argument", a->name);
        p = skip_space(p);
        if (isalpha((unsigned char)*p)) p = skip_space(skip_buffer(p, a, line));
        if (*p == ',')
            p = skip_space(p + 1);
        else if (*p != ')')
            fail(line, "expected ',' or ')'");
    }
    p = skip_space(p + 1);
    h->ret = T_VOID;
    if (!strncmp(p, "->", 2)) p = parse_type(p + 2, &h->ret, line, "result's type");
    p = skip_space(p);
    if (*p == '=') {
        p = word(p + 1, h->handler, line, "handler");
        if (!is_identifier(h->handler)) fail(line, "'%s' can't name a handler", h->handler);
        if (derived_handler(h->symbol, derived) && !strcmp(derived, h->handler))
            fail(line, "%s is the handler that %s names already", h->handler, h->symbol);
    } else if (h->pattern) {
        fail(line, "a pattern names its handler: give one with '= HANDLER'");
    } else if (!derived_handler(h->symbol, h->handler)) {
        fail(line, "%s names no handler: give one with '= HANDLER'", h->symbol);
    }
    p = skip_space(p);
    if (keyword(p, "uses")) {
        p += 4;
        for (;;) {
            const char* s = skip_space(p);
            size_t n = 0;
            if (h->nuses == MAX_USES) fail(line, "a handler uses at most %d structs", MAX_USES);
            while (isalnum((unsigned char)*s) || *s == '_' || *s == ':') {
                if (n + 1 >= MAX_NAME) fail(line, "the struct's name is too long");
                h->use_name[h->nuses][n++] = *s++;
            }
            h->use_name[h->nuses][n] = 0;
            if (!n) fail(line, "expected the struct a handler uses");
            h->nuses++;
            p = skip_space(s);
            if (*p != ',') break;
            p++;
        }
    }
    if (keyword(p, "check")) {
        p = skip_space(word(p + 5, h->check, line, "check"));
    }
    if (keyword(p, "pure")) {
        h->pure = 1;
        p = skip_space(p + 4);
    }
    if (keyword(p, "a32")) {
        if (alone) fail(line, "the a32 before hook says it already");
        h->a32 = FOR_A32_TOO;
        p = skip_space(p + 3);
        if (!strncmp(p, "@version", 8)) h->nrange32 = 0;
        while (!strncmp(p, "@version", 8)) {
            if (h->nrange32 == MAX_RANGES32) fail(line, "too many version groups for a 32-bit program");
            p = skip_space(parse_version(p + 8, &h->range32[h->nrange32++], line));
        }
    }
    if (*p) fail(line, "unexpected text after the hook's handler");
}

static void parse_family(const char* p, int line) {
    char name[MAX_NAME];
    int i;
    p = word(p, name, line, "family");
    if (!is_identifier(name)) fail(line, "'%s' can't name a family", name);
    if (*skip_space(p)) fail(line, "unexpected text after the family");
    for (i = spec_families; i < nfamilies; i++)
        if (!strcmp(families[i], name)) fail(line, "family %s is named twice", families[i]);
    for (i = 0; i < spec_families; i++)
        if (!strcmp(families[i], name)) {
            cur_family = i;
            return;
        }
    if (nfamilies == MAX_FAMILIES) fail(line, "more than %d families", MAX_FAMILIES);
    strcpy(families[nfamilies], name);
    cur_family = nfamilies++;
}

static const char* parse_struct(const char* p, int line, const Range* range, int versioned) {
    Variant* s;
    size_t n = 0;
    if (nvariants == MAX_VARIANTS) fail(line, "more than %d struct declarations", MAX_VARIANTS);
    s = &variants[nvariants++];
    memset(s, 0, sizeof *s);
    s->line = line;
    s->range = *range;
    p = skip_space(p);
    for (;;) {
        size_t start = n;
        while (isalnum((unsigned char)*p) || *p == '_') {
            if (n + 1 >= MAX_NAME) fail(line, "the struct's name is too long");
            s->name[n++] = *p++;
        }
        if (n == start || isdigit((unsigned char)s->name[start])) fail(line, "expected the struct's name");
        if (strncmp(p, "::", 2)) break;
        if (n + 3 >= MAX_NAME) fail(line, "the struct's name is too long");
        s->name[n++] = ':', s->name[n++] = ':';
        p += 2;
    }
    s->name[n] = 0;
    p = skip_space(p);
    if (!strncmp(p, "@version", 8)) {
        if (versioned) fail(line, "a struct has one @version");
        p = parse_version(p + 8, &s->range, line);
    }
    return expect(p, "{", line);
}

static int parse_fields(const char* p, int line) {
    Variant* s = &variants[nvariants - 1];
    int i;
    for (;;) {
        Field* f;
        char type[MAX_NAME];
        p = skip_space(p);
        if (*p == ';') {
            p++;
            continue;
        }
        if (!*p) return 0;
        if (*p == '}') break;
        if (s->nfields == MAX_FIELDS) fail(line, "a struct has at most %d fields", MAX_FIELDS);
        f = &s->fields[s->nfields++];
        p = word(p, type, line, "field's type");
        f->kind = find_kind(type, line);
        if (f->kind == T_VOID) fail(line, "a field can't be void");
        if (f->kind == T_USIZE || f->kind == T_ISIZE) fail(line, "a field's size can't change with the guest's ABI");
        p = word(p, f->name, line, "field's name");
        if (!is_identifier(f->name) || !strcmp(f->name, "size")) fail(line, "'%s' can't name a field", f->name);
        for (i = 0; i < s->nfields - 1; i++)
            if (!strcmp(s->fields[i].name, f->name)) fail(line, "struct %s has two fields %s", s->name, f->name);
        p = expect(p, "@", line);
        p = number(p, &f->offset, line, "field's offset");
        p = skip_space(p);
        if (*p && *p != ';' && *p != '}') fail(line, "expected ';', '}' or the end of the line after a field");
    }
    p = skip_space(p + 1);
    if (!keyword(p, "size")) fail(line, "expected 'size' after the struct's '}'");
    p = number(p + 4, &s->size, line, "struct's size");
    if (*skip_space(p)) fail(line, "unexpected text after the struct's size");
    if (!s->nfields) fail(line, "struct %s has no fields", s->name);
    for (i = 0; i < s->nfields; i++)
        if (s->fields[i].offset + kinds[s->fields[i].kind].bytes > s->size)
            fail(line, "field %s runs past the end of struct %s", s->fields[i].name, s->name);
    return 1;
}

static void read_spec(const char* path) {
    char buf[2048];
    int line = lines_read, versioned = 0, version_line = 0, open = 0;
    Range range[MAX_RANGES32], any = {K_ANY, 0, UNBOUNDED};
    FILE* f = fopen(path, "r");
    if (!f) fail(0, "cannot open %s", path);
    if (nspec_read == MAX_SPECS) fail(0, "more than %d specs", MAX_SPECS);
    spec_path = path;
    spec_read[nspec_read].path = path;
    spec_read[nspec_read++].base = lines_read;
    spec_families = nfamilies;
    cur_family = -1;
    include_name[0] = 0;
    include_line = 0;
    ntypes = 0;
    while (fgets(buf, sizeof buf, f)) {
        const char* p = skip_space(buf);
        size_t n = strlen(buf);
        line++;
        if (n && buf[n - 1] != '\n' && !feof(f)) fail(line, "line too long");
        while (n && (buf[n - 1] == '\n' || buf[n - 1] == '\r')) buf[--n] = 0;
        if (!*p || *p == '#') continue;
        if (open) {
            open = !parse_fields(p, line);
            continue;
        }
        while (!strncmp(p, "@version", 8)) {
            if (versioned == MAX_RANGES32) fail(line, "too many version groups");
            p = skip_space(parse_version(p + 8, &range[versioned], line));
            if (!versioned) version_line = line;
            versioned++;
        }
        if (versioned && !*p) continue;
        if (versioned > 1 && !keyword(p, "a32")) fail(version_line, "two @version for one declaration");
        if (*p == '[') {
            fail(line, "an address hook names one build of a game: xspe takes none");
        } else if (keyword(p, "hook")) {
            parse_hook(p + 4, line, versioned ? range : &any, 1, 0);
        } else if (keyword(p, "a32")) {
            p = skip_space(p + 3);
            if (!keyword(p, "hook")) fail(line, "expected 'hook' after a32");
            parse_hook(p + 4, line, versioned ? range : &any, versioned ? versioned : 1, 1);
        } else if (keyword(p, "struct")) {
            open = !parse_fields(parse_struct(p + 6, line, versioned ? range : &any, versioned), line);
        } else if (keyword(p, "family")) {
            if (versioned) fail(version_line, "@version goes before a hook or a struct");
            parse_family(p + 6, line);
        } else if (keyword(p, "route")) {
            if (versioned) fail(version_line, "@version goes before a hook or a struct");
        } else if (keyword(p, "include")) {
            if (versioned) fail(version_line, "@version goes before a hook or a struct");
            parse_include(p + 7, line);
        } else {
            fail(line, "expected a family, a hook, a struct, a route or a comment");
        }
        versioned = 0;
    }
    fclose(f);
    lines_read = line;
    if (open) fail(variants[nvariants - 1].line, "struct %s isn't closed", variants[nvariants - 1].name);
    if (versioned) fail(version_line, "@version goes before a hook or a struct");
}

/* ---- checks and the split by version ------------------------------------------------------------------------- */
static void check_ranges(const char* what, const Range* a, int a_line, const Range* b, int b_line) {
    const char* at = ref(a_line, b_line);
    if (a->key == K_ANY && b->key == K_ANY) fail(b_line, "%s is declared on %s too", what, at);
    if (a->key == K_ANY) fail(b_line, "%s is declared without @version on %s", what, at);
    if (b->key == K_ANY) fail(b_line, "%s is versioned on %s, so every declaration of it is", what, at);
    if (a->key != b->key) fail(b_line, "%s is versioned by %s on %s", what, key_name[a->key], at);
    if (a->lo < b->hi && b->lo < a->hi) fail(b_line, "%s's versions overlap %s's", what, at);
}

static int by_range(const Range* a, const Range* b) { return a->lo < b->lo ? -1 : a->lo > b->lo; }
static int by_variant(const void* a, const void* b) {
    const Variant *x = (const Variant*)a, *y = (const Variant*)b;
    int order = x->first - y->first;
    return order ? order : by_range(&x->range, &y->range);
}

static void check_structs(void) {
    int i, j, k;
    for (i = 0; i < nvariants; i++) {
        Variant* b = &variants[i];
        char what[MAX_NAME + 8];
        b->first = i;
        sprintf(what, "struct %.*s", MAX_NAME - 1, b->name);
        for (j = 0; j < i; j++) {
            const Variant* a = &variants[j];
            if (strcmp(a->name, b->name)) continue;
            if (b->first == i) b->first = j;
            check_ranges(what, &a->range, a->line, &b->range, b->line);
            if (j != b->first) continue;
            for (k = 0; k < b->nfields; k++) {
                int m;
                for (m = 0; m < a->nfields && strcmp(a->fields[m].name, b->fields[k].name); m++) {
                }
                if (m == a->nfields) fail(b->line, "%s has a field %s, which %s's hasn't", what, b->fields[k].name,
                                          ref(a->line, b->line));
                if (a->fields[m].kind != b->fields[k].kind)
                    fail(b->line, "%s's field %s changes its type", what, b->fields[k].name);
            }
            if (a->nfields != b->nfields) fail(b->line, "%s has another count of fields than on %s", what,
                                               ref(a->line, b->line));
        }
    }
    qsort(variants, (size_t)nvariants, sizeof *variants, by_variant);
    for (i = 0; i < nvariants; i++) {
        int same = i && !strcmp(variants[i - 1].name, variants[i].name);
        variants[i].index = same ? variants[i - 1].index + 1 : 0;
        variants[i].first = same ? variants[i - 1].first : i;
    }
}

static int by_symbol(const void* a, const void* b) {
    const Hook *x = (const Hook*)a, *y = (const Hook*)b;
    int order = strcmp(x->symbol, y->symbol);
    if (!order) order = (x->a32 == FOR_A32_ALONE) - (y->a32 == FOR_A32_ALONE);
    return order ? order : by_range(&x->range, &y->range);
}

static void split_hook(int i, const Range* range) {
    const Hook* h = &hooks[i];
    int first = nentries, end, j, u;
    if (nentries == MAX_ENTRIES) fail(h->line, "more than %d hooks once split by version", MAX_ENTRIES);
    memset(&entries[nentries], 0, sizeof entries[nentries]);
    entries[nentries].hook = i;
    entries[nentries].range = *range;
    nentries++;
    for (u = 0; u < h->nuses; u++) {
        int start = nentries;
        end = nentries;
        for (j = first; j < end; j++) {
            int v;
            for (v = h->use[u]; v < nvariants && !strcmp(variants[v].name, h->use_name[u]); v++) {
                const Range *a = &entries[j].range, *b = &variants[v].range;
                Range r;
                if (a->key != K_ANY && b->key != K_ANY && a->key != b->key)
                    fail(h->line, "%s's versions and struct %s's take two keys", h->symbol, h->use_name[u]);
                r.key = a->key != K_ANY ? a->key : b->key;
                r.lo = a->lo > b->lo ? a->lo : b->lo;
                r.hi = a->hi < b->hi ? a->hi : b->hi;
                if (r.lo >= r.hi) continue;
                if (nentries == MAX_ENTRIES) fail(h->line, "more than %d hooks once split by version", MAX_ENTRIES);
                entries[nentries] = entries[j];
                entries[nentries].range = r;
                entries[nentries].variant[u] = v;
                nentries++;
            }
        }
        memmove(&entries[first], &entries[start], sizeof *entries * (size_t)(nentries - start));
        nentries = first + (nentries - start);
        if (nentries == first) fail(h->line, "no declaration of struct %s holds for %s's versions", h->use_name[u],
                                    h->symbol);
    }
}

/* each symbol's declarations against each other; each hook's uses resolved and its versions split into the entries
   of a 64-bit program's table (a declaration for a 32-bit program alone has none: xspe runs 64-bit programs) */
static void check_hooks(void) {
    int i, j, u;
    for (i = 0; i < nhooks; i++)
        for (j = 0; j < i; j++)
            if (!strcmp(hooks[i].symbol, hooks[j].symbol)) {
                const Hook *a = hooks[i].line < hooks[j].line ? &hooks[i] : &hooks[j],
                           *b = a == &hooks[i] ? &hooks[j] : &hooks[i];
                if (a->a32 != FOR_A32_ALONE && b->a32 != FOR_A32_ALONE)
                    check_ranges(b->symbol, &a->range, a->line, &b->range, b->line);
            }
    qsort(hooks, (size_t)nhooks, sizeof *hooks, by_symbol);
    for (i = 0; i < nhooks; i++) {
        Hook* h = &hooks[i];
        for (u = 0; u < h->nuses; u++) {
            for (j = 0; j < nvariants && strcmp(variants[j].name, h->use_name[u]); j++) {
            }
            if (j == nvariants) fail(h->line, "unknown struct '%s'", h->use_name[u]);
            h->use[u] = j;
        }
        if (h->a32 != FOR_A32_ALONE) split_hook(i, &h->range);
    }
}

/* ---- the Lisp writer ----------------------------------------------------------------------------------------- */
/* a C name in Lisp: lower case, '_' as '-', "::" as '-' */
static void lisp_name(char* o, const char* in) {
    size_t n = 0;
    for (; *in && n + 2 < MAX_NAME; in++) {
        if (in[0] == ':' && in[1] == ':') {
            o[n++] = '-';
            in++;
        } else if (*in == '_') {
            o[n++] = '-';
        } else if (isupper((unsigned char)*in)) {
            /* a capital after a lower-case letter or a digit begins a word: LightEventType, light-event-type */
            if (n && o[n - 1] != '-' && (islower((unsigned char)in[-1]) || isdigit((unsigned char)in[-1])))
                o[n++] = '-';
            o[n++] = (char)tolower((unsigned char)*in);
        } else {
            o[n++] = *in;
        }
    }
    o[n] = 0;
}

static void write_range(const Range* r) {
    out(":key :%s :lo #x%06lX :hi #x%06lX", key_name[r->key], r->key == K_ANY ? 0ul : r->lo,
        r->key == K_ANY ? UNBOUNDED : r->hi);
}

static void write_lisp(const char* path, char** specs, int nspecs) {
    char name[MAX_NAME];
    int i, j, k, npatterns = 0;
    out(";;;; hooks.lisp - Horizon's nn hooks, generated by tools/hookgen: do not edit.\n");
    out(";;;; SPDX-License-Identifier: GPL-3.0-or-later\n");
    out(";;;; Copyright 2026 the ScarletNX contributors\n;;;;\n");
    out(";;;; From ScarletNX's .hook files ([SCARLETNX]):\n;;;;  ");
    for (i = 0; i < nspecs; i++) out(" %s", specs[i]);
    out("\n;;;; Made again with the target horizon_hook_gen (XSPE_SCARLETNX_DIR); the test\n");
    out(";;;; horizon_hook_regen (XSPE_REGEN) checks this file against a fresh run.\n");
    out(";;;; src/sys/horizon/nn/hook.lisp reads the forms.\n\n(in-package :sys.horizon.nn)\n\n");
    for (i = 0; i < nfamilies; i++) {
        lisp_name(name, families[i]);
        out("(defhook-family %s)\n", name);
    }
    out("\n");
    for (i = 0; i < nvariants; i++) {
        const Variant* v = &variants[i];
        lisp_name(name, v->name);
        out("(defhook-struct \"%s\" %s %d ", v->name, name, v->index);
        write_range(&v->range);
        out(" :size #x%lX\n  :fields (", v->size);
        for (j = 0; j < v->nfields; j++) {
            lisp_name(name, v->fields[j].name);
            out("%s(%s :%s #x%lX)", j ? " " : "", name, kinds[v->fields[j].kind].name, v->fields[j].offset);
        }
        out("))\n");
    }
    out("\n");
    for (i = 0; i < nentries; i++) {
        const Entry* e = &entries[i];
        const Hook* h = &hooks[e->hook];
        npatterns += h->pattern;
        out("(defhook-decl \"%s\"\n  :family ", h->symbol);
        lisp_name(name, families[h->family]);
        out("%s :handler ", name);
        lisp_name(name, h->handler);
        out("%s :ret :%s\n  :args (", name, kinds[h->ret].name);
        for (k = 0; k < h->nargs; k++) {
            lisp_name(name, h->args[k].name);
            out("%s(%s :%s)", k ? " " : "", name, kinds[h->args[k].kind].name);
        }
        out(")\n  ");
        write_range(&e->range);
        out(" :layouts (");
        for (k = 0; k < h->nuses; k++) {
            lisp_name(name, variants[e->variant[k]].name);
            out("%s(%s %d)", k ? " " : "", name, variants[e->variant[k]].index);
        }
        out(") :pure %d :check ", h->pure);
        if (h->check[0]) {
            lisp_name(name, h->check);
            out("%s", name);
        } else {
            out("nil");
        }
        out(" :pattern %d :a32 %d :line %d)\n", h->pattern, h->a32, local(h->line));
    }
    out("\n;;;; %d entries, %d of them patterns; %d families; %d struct declarations\n", nentries, npatterns,
        nfamilies, nvariants);
    flush(path);
}

int main(int argc, char** argv) {
    const char *o = NULL, *root = NULL;
    char* specs[MAX_SPECS];
    static char paths[MAX_SPECS][4096];
    int i, nspecs = 0;
    for (i = 1; i < argc; i++) {
        if (!strcmp(argv[i], "-o") && i + 1 < argc)
            o = argv[++i];
        else if (!strcmp(argv[i], "--root") && i + 1 < argc)
            root = argv[++i];
        else if (!strcmp(argv[i], "-I") && i + 1 < argc && ninclude_dirs < MAX_DIRS)
            include_dirs[ninclude_dirs++] = argv[++i];
        else if (argv[i][0] != '-' && nspecs < MAX_SPECS)
            specs[nspecs++] = argv[i];
        else
            nspecs = 0, i = argc;
    }
    if (!o || !root || !nspecs) {
        fprintf(stderr, "usage: hookgen --root DIR [-I DIR]... -o OUT.lisp SPEC...\n");
        return 2;
    }
    if (ninclude_dirs < MAX_DIRS) include_dirs[ninclude_dirs++] = root;
    for (i = 0; i < nspecs; i++) {
        if (strlen(root) + strlen(specs[i]) + 2 > sizeof paths[i]) fail(0, "the path of %s is too long", specs[i]);
        sprintf(paths[i], "%s/%s", root, specs[i]);
        read_spec(paths[i]);
    }
    spec_path = specs[0];
    check_structs();
    check_hooks();
    write_lisp(o, specs, nspecs);
    free(obuf);
    return 0;
}
