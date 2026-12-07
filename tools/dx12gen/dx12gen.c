/* SPDX-License-Identifier: GPL-3.0-or-later */
/* dx12gen: Microsoft DirectX-Headers IDLs -> Lisp tables for src/isa/dx12/gen.

   dx12gen -v VERSION -o DIR <directx-headers-include-dir>

   Parses Microsoft DirectX-Headers ([DXHEADERS], MIT) IDLs:
     directx/dxgiformat.idl
     directx/dxgicommon.idl
     directx/d3dcommon.idl
     directx/d3d12.idl

   and emits six deterministic Lisp files into DIR:
     DIR/enums.lisp    D3D12/DXGI constants, enums, and flag bitmasks
     DIR/types.lisp    base scalar/Win32 typedefs and COM interface handles
     DIR/structs.lisp  C structs and unions (including anonymous nested ones)
     DIR/cmds.lisp     COM interface method signatures
     DIR/formats.lisp  DXGI_FORMAT properties (bytes, block size, kind)
     DIR/limits.lisp   D3D12 spec limits and feature-level guarantees

   Pure C99 with zero external dependencies. Element order follows IDL
   declaration order so a rerun on the same DirectX-Headers tag produces
   identical bytes. */

#include <ctype.h>
#include <inttypes.h>
#include <stdarg.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static const char *const IDL_FILES[] = {
	"directx/dxgiformat.idl",
	"directx/dxgicommon.idl",
	"directx/d3dcommon.idl",
	"directx/d3d12.idl",
	NULL,
};

/* ---- errors and memory ---- */

static void die(const char *fmt, ...)
{
	va_list ap;
	va_start(ap, fmt);
	fprintf(stderr, "dx12gen: ");
	vfprintf(stderr, fmt, ap);
	fprintf(stderr, "\n");
	va_end(ap);
	exit(1);
}

static void *xmalloc(size_t n)
{
	void *p = malloc(n ? n : 1);
	if (!p)
		die("out of memory (%zu bytes)", n);
	return p;
}

static void *xrealloc(void *p, size_t n)
{
	void *q = realloc(p, n ? n : 1);
	if (!q)
		die("out of memory (%zu bytes)", n);
	return q;
}

static char *xstrdup(const char *s)
{
	size_t n = strlen(s) + 1;
	char *p = xmalloc(n);
	memcpy(p, s, n);
	return p;
}

static char *xstrndup(const char *s, size_t n)
{
	char *p = xmalloc(n + 1);
	memcpy(p, s, n);
	p[n] = '\0';
	return p;
}

static char *slurp(const char *path)
{
	FILE *f = fopen(path, "rb");
	if (!f)
		die("cannot open %s", path);
	if (fseek(f, 0, SEEK_END) != 0)
		die("fseek failed on %s", path);
	long sz = ftell(f);
	if (sz < 0)
		die("ftell failed on %s", path);
	rewind(f);
	char *buf = xmalloc((size_t)sz + 1);
	if (sz > 0 && fread(buf, 1, (size_t)sz, f) != (size_t)sz)
		die("short read on %s", path);
	buf[sz] = '\0';
	fclose(f);
	return buf;
}

static const char *basename_of(const char *path)
{
	const char *s = strrchr(path, '/');
	return s ? s + 1 : path;
}

/* ---- data model ---- */

typedef struct {
	char *name;
	int64_t value;
	bool is_hex;
	bool is_const; /* true = top-level const, false = enum member */
} ConstEntry;

typedef struct {
	char *name;
	int64_t value;
	bool is_hex;
} EnumItem;

typedef struct {
	char *name;
	char *header;
	bool is_bitmask;
	EnumItem *items;
	size_t nitems, cap;
} EnumDef;

typedef struct {
	char *name;
	char *ctype;
	int ptr;
} BasetypeDef;

typedef struct {
	char *name;
	char *parent;
	char *header;
} HandleDef;

typedef struct {
	char *name; /* "" for anonymous nested union/struct */
	char *type;
	int ptr;
	int ndims;
	int64_t dims[4];
	int bits; /* 0 if not a bitfield */
} MemberDef;

typedef struct {
	char *name;
	char *header;
	bool is_union;
	bool is_anon;
	MemberDef *members;
	size_t nmembers, cap;
} StructDef;

typedef struct {
	char *iface;
	char *name;
	char *ret_type;
	int ret_ptr;
	char *header;
	MemberDef *params;
	size_t nparams, cap;
} CmdDef;

static ConstEntry *g_consts;
static size_t g_nconsts, g_cap_consts;

static EnumDef *g_enums;
static size_t g_nenums, g_cap_enums;

static BasetypeDef *g_basetypes;
static size_t g_nbasetypes, g_cap_basetypes;

static HandleDef *g_handles;
static size_t g_nhandles, g_cap_handles;

static StructDef *g_structs;
static size_t g_nstructs, g_cap_structs;

static CmdDef *g_cmds;
static size_t g_ncmds, g_cap_cmds;

static int g_anon_counter;

static bool lookup_const(const char *name, int64_t *out)
{
	for (size_t i = g_nconsts; i > 0; i--) {
		if (strcmp(g_consts[i - 1].name, name) == 0) {
			*out = g_consts[i - 1].value;
			return true;
		}
	}
	return false;
}

static void add_const(const char *name, int64_t value, bool is_hex, bool is_const)
{
	for (size_t i = 0; i < g_nconsts; i++) {
		if (strcmp(g_consts[i].name, name) == 0) {
			g_consts[i].value = value;
			if (is_const)
				g_consts[i].is_const = true;
			return;
		}
	}
	if (g_nconsts == g_cap_consts) {
		g_cap_consts = g_cap_consts ? g_cap_consts * 2 : 512;
		g_consts = xrealloc(g_consts, g_cap_consts * sizeof(*g_consts));
	}
	g_consts[g_nconsts].name = xstrdup(name);
	g_consts[g_nconsts].value = value;
	g_consts[g_nconsts].is_hex = is_hex;
	g_consts[g_nconsts].is_const = is_const;
	g_nconsts++;
}

static EnumDef *add_enum(const char *name, const char *header)
{
	for (size_t i = 0; i < g_nenums; i++) {
		if (strcmp(g_enums[i].name, name) == 0)
			return &g_enums[i];
	}
	if (g_nenums == g_cap_enums) {
		g_cap_enums = g_cap_enums ? g_cap_enums * 2 : 128;
		g_enums = xrealloc(g_enums, g_cap_enums * sizeof(*g_enums));
	}
	EnumDef *e = &g_enums[g_nenums++];
	memset(e, 0, sizeof(*e));
	e->name = xstrdup(name);
	e->header = xstrdup(header);
	return e;
}

static void enum_add_item(EnumDef *e, const char *name, int64_t value, bool is_hex)
{
	if (e->nitems == e->cap) {
		e->cap = e->cap ? e->cap * 2 : 16;
		e->items = xrealloc(e->items, e->cap * sizeof(*e->items));
	}
	e->items[e->nitems].name = xstrdup(name);
	e->items[e->nitems].value = value;
	e->items[e->nitems].is_hex = is_hex;
	e->nitems++;
	add_const(name, value, is_hex, false);
}

static void mark_bitmask(const char *name)
{
	for (size_t i = 0; i < g_nenums; i++) {
		if (strcmp(g_enums[i].name, name) == 0) {
			g_enums[i].is_bitmask = true;
			return;
		}
	}
}

static void add_basetype(const char *name, const char *ctype, int ptr)
{
	for (size_t i = 0; i < g_nbasetypes; i++) {
		if (strcmp(g_basetypes[i].name, name) == 0)
			return;
	}
	if (g_nbasetypes == g_cap_basetypes) {
		g_cap_basetypes = g_cap_basetypes ? g_cap_basetypes * 2 : 64;
		g_basetypes = xrealloc(g_basetypes, g_cap_basetypes * sizeof(*g_basetypes));
	}
	g_basetypes[g_nbasetypes].name = xstrdup(name);
	g_basetypes[g_nbasetypes].ctype = xstrdup(ctype);
	g_basetypes[g_nbasetypes].ptr = ptr;
	g_nbasetypes++;
}

static void add_handle(const char *name, const char *parent, const char *header)
{
	for (size_t i = 0; i < g_nhandles; i++) {
		if (strcmp(g_handles[i].name, name) == 0) {
			if (parent && !g_handles[i].parent)
				g_handles[i].parent = xstrdup(parent);
			return;
		}
	}
	if (g_nhandles == g_cap_handles) {
		g_cap_handles = g_cap_handles ? g_cap_handles * 2 : 64;
		g_handles = xrealloc(g_handles, g_cap_handles * sizeof(*g_handles));
	}
	g_handles[g_nhandles].name = xstrdup(name);
	g_handles[g_nhandles].parent = parent ? xstrdup(parent) : NULL;
	g_handles[g_nhandles].header = xstrdup(header);
	g_nhandles++;
}

static size_t alloc_struct(const char *name, const char *header, bool is_union, bool is_anon)
{
	if (g_nstructs == g_cap_structs) {
		g_cap_structs = g_cap_structs ? g_cap_structs * 2 : 256;
		g_structs = xrealloc(g_structs, g_cap_structs * sizeof(*g_structs));
	}
	size_t idx = g_nstructs++;
	memset(&g_structs[idx], 0, sizeof(StructDef));
	g_structs[idx].name = xstrdup(name);
	g_structs[idx].header = xstrdup(header);
	g_structs[idx].is_union = is_union;
	g_structs[idx].is_anon = is_anon;
	return idx;
}

static void struct_add_member(size_t sidx, MemberDef m)
{
	StructDef *s = &g_structs[sidx];
	if (s->nmembers == s->cap) {
		s->cap = s->cap ? s->cap * 2 : 8;
		s->members = xrealloc(s->members, s->cap * sizeof(*s->members));
	}
	s->members[s->nmembers++] = m;
}

static bool has_struct(const char *name)
{
	for (size_t i = 0; i < g_nstructs; i++) {
		if (strcmp(g_structs[i].name, name) == 0)
			return true;
	}
	return false;
}

static CmdDef *add_cmd(const char *iface, const char *name, const char *ret_type,
		       int ret_ptr, const char *header)
{
	if (g_ncmds == g_cap_cmds) {
		g_cap_cmds = g_cap_cmds ? g_cap_cmds * 2 : 256;
		g_cmds = xrealloc(g_cmds, g_cap_cmds * sizeof(*g_cmds));
	}
	CmdDef *c = &g_cmds[g_ncmds++];
	memset(c, 0, sizeof(*c));
	c->iface = xstrdup(iface);
	c->name = xstrdup(name);
	c->ret_type = xstrdup(ret_type);
	c->ret_ptr = ret_ptr;
	c->header = xstrdup(header);
	return c;
}

static void cmd_add_param(CmdDef *c, MemberDef p)
{
	if (c->nparams == c->cap) {
		c->cap = c->cap ? c->cap * 2 : 8;
		c->params = xrealloc(c->params, c->cap * sizeof(*c->params));
	}
	c->params[c->nparams++] = p;
}

/* ---- lexer ---- */

typedef enum {
	TOK_EOF = 0,
	TOK_IDENT,
	TOK_INT,
	TOK_STR,
	TOK_LBRACE,
	TOK_RBRACE,
	TOK_LPAREN,
	TOK_RPAREN,
	TOK_LBRACK,
	TOK_RBRACK,
	TOK_SEMI,
	TOK_COMMA,
	TOK_EQ,
	TOK_COLON,
	TOK_STAR,
	TOK_PIPE,
	TOK_AMP,
	TOK_CARET,
	TOK_PLUS,
	TOK_MINUS,
	TOK_TILDE,
	TOK_SLASH,
	TOK_LSHIFT,
	TOK_RSHIFT,
	TOK_OTHER,
} TokKind;

typedef struct {
	TokKind kind;
	char *text;
	int64_t ival;
	bool is_hex;
	int line;
} Token;

typedef struct {
	Token *toks;
	size_t n, pos;
	const char *file;
} Lexer;

static void lex_push(Lexer *L, Token t)
{
	if (L->n == L->pos) {
		L->pos = L->pos ? L->pos * 2 : 4096;
		L->toks = xrealloc(L->toks, L->pos * sizeof(*L->toks));
	}
	L->toks[L->n++] = t;
}

static Lexer tokenize(const char *src, const char *file)
{
	Lexer L = {0};
	L.file = file;
	const char *p = src;
	int line = 1;

	while (*p) {
		if (*p == '\n') {
			line++;
			p++;
			continue;
		}
		if (isspace((unsigned char)*p)) {
			p++;
			continue;
		}
		if (p[0] == '/' && p[1] == '/') {
			p += 2;
			while (*p && *p != '\n')
				p++;
			continue;
		}
		if (p[0] == '/' && p[1] == '*') {
			p += 2;
			while (*p && !(p[0] == '*' && p[1] == '/')) {
				if (*p == '\n')
					line++;
				p++;
			}
			if (*p)
				p += 2;
			continue;
		}
		/* Preprocessor directives in IDL (#pragma, #if, etc.) */
		if (*p == '#') {
			while (*p && *p != '\n') {
				if (p[0] == '\\' && p[1] == '\r' && p[2] == '\n') {
					p += 3;
					line++;
				} else if (p[0] == '\\' && p[1] == '\n') {
					p += 2;
					line++;
				} else {
					p++;
				}
			}
			continue;
		}
		if (*p == '"') {
			p++;
			size_t cap = 64, len = 0;
			char *buf = xmalloc(cap);
			while (*p && *p != '"') {
				char ch = *p++;
				if (ch == '\\' && *p) {
					char esc = *p++;
					if (esc == 'n') ch = '\n';
					else if (esc == 't') ch = '\t';
					else if (esc == 'r') ch = '\r';
					else ch = esc;
				} else if (ch == '\n') {
					line++;
				}
				if (len + 2 >= cap) {
					cap *= 2;
					buf = xrealloc(buf, cap);
				}
				buf[len++] = ch;
			}
			if (*p == '"')
				p++;
			buf[len] = '\0';
			Token t = {TOK_STR, buf, 0, false, line};
			lex_push(&L, t);
			continue;
		}
		if (isalpha((unsigned char)*p) || *p == '_') {
			const char *s = p;
			while (isalnum((unsigned char)*p) || *p == '_')
				p++;
			Token t = {TOK_IDENT, xstrndup(s, (size_t)(p - s)), 0, false, line};
			lex_push(&L, t);
			continue;
		}
		if (isdigit((unsigned char)*p)) {
			const char *s = p;
			bool is_hex = (p[0] == '0' && (p[1] == 'x' || p[1] == 'X'));
			bool is_float = false;
			if (is_hex) {
				p += 2;
				while (isxdigit((unsigned char)*p))
					p++;
			} else {
				while (isdigit((unsigned char)*p))
					p++;
				if (*p == '.' || *p == 'e' || *p == 'E') {
					is_float = true;
					if (*p == '.') {
						p++;
						while (isdigit((unsigned char)*p))
							p++;
					}
					if (*p == 'e' || *p == 'E') {
						p++;
						if (*p == '+' || *p == '-')
							p++;
						while (isdigit((unsigned char)*p))
							p++;
					}
				}
			}
			char *num = xstrndup(s, (size_t)(p - s));
			while (*p == 'u' || *p == 'U' || *p == 'l' || *p == 'L' || *p == 'f' || *p == 'F') {
				if (*p == 'f' || *p == 'F')
					is_float = true;
				p++;
			}
			Token t = {is_float ? TOK_OTHER : TOK_INT, num, 0, is_hex, line};
			if (!is_float) {
				uint64_t uv = strtoull(num, NULL, is_hex ? 16 : 10);
				t.ival = (int64_t)uv;
			}
			lex_push(&L, t);
			continue;
		}

		Token t = {TOK_OTHER, NULL, 0, false, line};
		if (p[0] == '<' && p[1] == '<') { t.kind = TOK_LSHIFT; p += 2; }
		else if (p[0] == '>' && p[1] == '>') { t.kind = TOK_RSHIFT; p += 2; }
		else {
			char c = *p++;
			switch (c) {
			case '{': t.kind = TOK_LBRACE; break;
			case '}': t.kind = TOK_RBRACE; break;
			case '(': t.kind = TOK_LPAREN; break;
			case ')': t.kind = TOK_RPAREN; break;
			case '[': t.kind = TOK_LBRACK; break;
			case ']': t.kind = TOK_RBRACK; break;
			case ';': t.kind = TOK_SEMI; break;
			case ',': t.kind = TOK_COMMA; break;
			case '=': t.kind = TOK_EQ; break;
			case ':': t.kind = TOK_COLON; break;
			case '*': t.kind = TOK_STAR; break;
			case '|': t.kind = TOK_PIPE; break;
			case '&': t.kind = TOK_AMP; break;
			case '^': t.kind = TOK_CARET; break;
			case '+': t.kind = TOK_PLUS; break;
			case '-': t.kind = TOK_MINUS; break;
			case '~': t.kind = TOK_TILDE; break;
			case '/': t.kind = TOK_SLASH; break;
			default: t.kind = TOK_OTHER; break;
			}
		}
		lex_push(&L, t);
	}
	Token eof = {TOK_EOF, NULL, 0, false, line};
	lex_push(&L, eof);
	L.pos = 0;
	return L;
}

static void free_lexer(Lexer *L)
{
	for (size_t i = 0; i < L->n; i++)
		free(L->toks[i].text);
	free(L->toks);
}

static const Token *peek(const Lexer *L)
{
	return &L->toks[L->pos];
}

static const Token *peek_n(const Lexer *L, size_t off)
{
	if (L->pos + off >= L->n)
		return &L->toks[L->n - 1];
	return &L->toks[L->pos + off];
}

static const Token *next_tok(Lexer *L)
{
	const Token *t = &L->toks[L->pos];
	if (t->kind != TOK_EOF)
		L->pos++;
	return t;
}

static bool is_ident(const Token *t, const char *s)
{
	return t->kind == TOK_IDENT && strcmp(t->text, s) == 0;
}

static void skip_balanced(Lexer *L, TokKind open, TokKind close)
{
	if (peek(L)->kind != open)
		return;
	int depth = 0;
	while (peek(L)->kind != TOK_EOF) {
		TokKind k = next_tok(L)->kind;
		if (k == open) depth++;
		else if (k == close && --depth == 0)
			return;
	}
}

static void skip_attrs(Lexer *L)
{
	while (peek(L)->kind == TOK_LBRACK)
		skip_balanced(L, TOK_LBRACK, TOK_RBRACK);
}

/* ---- constant expression evaluator ---- */

static bool parse_expr(Lexer *L, int64_t *out, bool *is_hex);

static bool parse_primary(Lexer *L, int64_t *out, bool *is_hex)
{
	const Token *t = peek(L);
	if (t->kind == TOK_INT) {
		next_tok(L);
		*out = t->ival;
		if (t->is_hex)
			*is_hex = true;
		return true;
	}
	if (t->kind == TOK_IDENT) {
		next_tok(L);
		if (lookup_const(t->text, out))
			return true;
		return false;
	}
	if (t->kind == TOK_LPAREN) {
		next_tok(L);
		if (!parse_expr(L, out, is_hex))
			return false;
		if (peek(L)->kind == TOK_RPAREN)
			next_tok(L);
		return true;
	}
	return false;
}

static bool parse_unary(Lexer *L, int64_t *out, bool *is_hex)
{
	if (peek(L)->kind == TOK_MINUS) {
		next_tok(L);
		if (!parse_unary(L, out, is_hex))
			return false;
		*out = -(*out);
		return true;
	}
	if (peek(L)->kind == TOK_PLUS) {
		next_tok(L);
		return parse_unary(L, out, is_hex);
	}
	if (peek(L)->kind == TOK_TILDE) {
		next_tok(L);
		if (!parse_unary(L, out, is_hex))
			return false;
		*out = ~(*out);
		return true;
	}
	return parse_primary(L, out, is_hex);
}

static bool parse_mul(Lexer *L, int64_t *out, bool *is_hex)
{
	if (!parse_unary(L, out, is_hex))
		return false;
	while (peek(L)->kind == TOK_STAR || peek(L)->kind == TOK_SLASH) {
		TokKind op = next_tok(L)->kind;
		int64_t rhs = 0;
		if (!parse_unary(L, &rhs, is_hex))
			return false;
		if (op == TOK_STAR)
			*out *= rhs;
		else if (rhs != 0)
			*out /= rhs;
	}
	return true;
}

static bool parse_add(Lexer *L, int64_t *out, bool *is_hex)
{
	if (!parse_mul(L, out, is_hex))
		return false;
	while (peek(L)->kind == TOK_PLUS || peek(L)->kind == TOK_MINUS) {
		TokKind op = next_tok(L)->kind;
		int64_t rhs = 0;
		if (!parse_mul(L, &rhs, is_hex))
			return false;
		*out = (op == TOK_PLUS) ? (*out + rhs) : (*out - rhs);
	}
	return true;
}

static bool parse_shift(Lexer *L, int64_t *out, bool *is_hex)
{
	if (!parse_add(L, out, is_hex))
		return false;
	while (peek(L)->kind == TOK_LSHIFT || peek(L)->kind == TOK_RSHIFT) {
		TokKind op = next_tok(L)->kind;
		int64_t rhs = 0;
		if (!parse_add(L, &rhs, is_hex))
			return false;
		if (op == TOK_LSHIFT)
			*out = (int64_t)((uint64_t)(*out) << (unsigned)rhs);
		else
			*out = (int64_t)((uint64_t)(*out) >> (unsigned)rhs);
	}
	return true;
}

static bool parse_bitand(Lexer *L, int64_t *out, bool *is_hex)
{
	if (!parse_shift(L, out, is_hex))
		return false;
	while (peek(L)->kind == TOK_AMP) {
		next_tok(L);
		int64_t rhs = 0;
		if (!parse_shift(L, &rhs, is_hex))
			return false;
		*out &= rhs;
	}
	return true;
}

static bool parse_bitxor(Lexer *L, int64_t *out, bool *is_hex)
{
	if (!parse_bitand(L, out, is_hex))
		return false;
	while (peek(L)->kind == TOK_CARET) {
		next_tok(L);
		int64_t rhs = 0;
		if (!parse_bitand(L, &rhs, is_hex))
			return false;
		*out ^= rhs;
	}
	return true;
}

static bool parse_expr(Lexer *L, int64_t *out, bool *is_hex)
{
	if (!parse_bitxor(L, out, is_hex))
		return false;
	while (peek(L)->kind == TOK_PIPE) {
		next_tok(L);
		int64_t rhs = 0;
		if (!parse_bitxor(L, &rhs, is_hex))
			return false;
		*out |= rhs;
	}
	return true;
}

/* ---- IDL parser ---- */

static void parse_cpp_quote(Lexer *L)
{
	/* cpp_quote("...") */
	next_tok(L); /* cpp_quote */
	if (peek(L)->kind != TOK_LPAREN)
		return;
	next_tok(L);
	if (peek(L)->kind == TOK_STR) {
		const char *s = peek(L)->text;
		const char *p = strstr(s, "DEFINE_ENUM_FLAG_OPERATORS");
		if (p) {
			p = strchr(p, '(');
			if (p) {
				p++;
				while (*p && isspace((unsigned char)*p))
					p++;
				const char *start = p;
				while (*p && (isalnum((unsigned char)*p) || *p == '_'))
					p++;
				if (p > start) {
					char *ename = xstrndup(start, (size_t)(p - start));
					mark_bitmask(ename);
					free(ename);
				}
			}
		}
		next_tok(L);
	}
	while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_RPAREN)
		next_tok(L);
	if (peek(L)->kind == TOK_RPAREN)
		next_tok(L);
}

static void parse_const_decl(Lexer *L)
{
	next_tok(L); /* const */
	if (peek(L)->kind != TOK_IDENT)
		return;
	const char *ty = next_tok(L)->text;
	if (peek(L)->kind != TOK_IDENT)
		return;
	const char *name = next_tok(L)->text;
	if (peek(L)->kind != TOK_EQ) {
		while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_SEMI)
			next_tok(L);
		if (peek(L)->kind == TOK_SEMI)
			next_tok(L);
		return;
	}
	next_tok(L); /* = */
	bool is_int_type = (strcmp(ty, "UINT") == 0 || strcmp(ty, "INT") == 0 ||
			    strcmp(ty, "UINT64") == 0 || strcmp(ty, "INT64") == 0 ||
			    strcmp(ty, "DWORD") == 0 || strcmp(ty, "SIZE_T") == 0);
	int64_t val = 0;
	bool is_hex = false;
	if (is_int_type && parse_expr(L, &val, &is_hex) && peek(L)->kind == TOK_SEMI) {
		add_const(name, val, is_hex, true);
	}
	while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_SEMI)
		next_tok(L);
	if (peek(L)->kind == TOK_SEMI)
		next_tok(L);
}

static void parse_enum(Lexer *L, const char *header)
{
	next_tok(L); /* enum */
	char *tag = NULL;
	if (peek(L)->kind == TOK_IDENT)
		tag = xstrdup(next_tok(L)->text);
	if (peek(L)->kind != TOK_LBRACE) {
		free(tag);
		return;
	}
	next_tok(L); /* { */

	/* Collect items first, then get typedef name after } */
	EnumItem *items = NULL;
	size_t nitems = 0, cap = 0;
	int64_t next_val = 0;

	while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_RBRACE) {
		if (is_ident(peek(L), "cpp_quote")) {
			parse_cpp_quote(L);
			continue;
		}
		if (peek(L)->kind != TOK_IDENT) {
			next_tok(L);
			continue;
		}
		char *iname = xstrdup(next_tok(L)->text);
		int64_t val = next_val;
		bool is_hex = false;
		if (peek(L)->kind == TOK_EQ) {
			next_tok(L);
			if (!parse_expr(L, &val, &is_hex)) {
				while (peek(L)->kind != TOK_EOF &&
				       peek(L)->kind != TOK_COMMA &&
				       peek(L)->kind != TOK_RBRACE)
					next_tok(L);
			}
		}
		if (nitems == cap) {
			cap = cap ? cap * 2 : 16;
			items = xrealloc(items, cap * sizeof(*items));
		}
		items[nitems].name = iname;
		items[nitems].value = val;
		items[nitems].is_hex = is_hex;
		nitems++;
		add_const(iname, val, is_hex, false);
		next_val = val + 1;
		if (peek(L)->kind == TOK_COMMA)
			next_tok(L);
	}
	if (peek(L)->kind == TOK_RBRACE)
		next_tok(L);

	char *tname = NULL;
	if (peek(L)->kind == TOK_IDENT)
		tname = xstrdup(next_tok(L)->text);
	if (peek(L)->kind == TOK_SEMI)
		next_tok(L);

	const char *final_name = tname ? tname : tag;
	if (final_name) {
		EnumDef *e = add_enum(final_name, header);
		for (size_t i = 0; i < nitems; i++)
			enum_add_item(e, items[i].name, items[i].value, items[i].is_hex);
	}
	for (size_t i = 0; i < nitems; i++)
		free(items[i].name);
	free(items);
	free(tag);
	free(tname);
}

static size_t parse_struct_body(Lexer *L, const char *name, const char *header,
				bool is_union, bool is_anon);

static void parse_struct_members(Lexer *L, size_t sidx, const char *parent_name, const char *header)
{
	/* L is right after '{' */
	while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_RBRACE) {
		if (is_ident(peek(L), "cpp_quote")) {
			parse_cpp_quote(L);
			continue;
		}
		skip_attrs(L);
		if (peek(L)->kind == TOK_RBRACE || peek(L)->kind == TOK_EOF)
			break;
		if (peek(L)->kind == TOK_SEMI) {
			next_tok(L);
			continue;
		}

		/* Nested anonymous or named union/struct */
		if ((is_ident(peek(L), "union") || is_ident(peek(L), "struct")) &&
		    (peek_n(L, 1)->kind == TOK_LBRACE ||
		     (peek_n(L, 1)->kind == TOK_IDENT && peek_n(L, 2)->kind == TOK_LBRACE))) {
			bool sub_union = is_ident(next_tok(L), "union");
			if (peek(L)->kind == TOK_IDENT)
				next_tok(L); /* optional tag */
			char aname[256];
			snprintf(aname, sizeof(aname), "%s__anon%d", parent_name, g_anon_counter++);
			size_t sub_idx = parse_struct_body(L, aname, header, sub_union, true);
			(void)sub_idx;
			char *mname = xstrdup("");
			if (peek(L)->kind == TOK_IDENT) {
				free(mname);
				mname = xstrdup(next_tok(L)->text);
			}
			MemberDef m = {0};
			m.name = mname;
			m.type = xstrdup(aname);
			while (peek(L)->kind == TOK_LBRACK) {
				next_tok(L);
				int64_t d = 0;
				bool hx = false;
				if (parse_expr(L, &d, &hx) && m.ndims < 4)
					m.dims[m.ndims++] = d;
				while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_RBRACK)
					next_tok(L);
				if (peek(L)->kind == TOK_RBRACK)
					next_tok(L);
			}
			if (peek(L)->kind == TOK_SEMI)
				next_tok(L);
			struct_add_member(sidx, m);
			continue;
		}

		/* Regular field: [const] [struct|enum] Type [*] name [dims] [: bits] [, ...]; */
		while (is_ident(peek(L), "const") || is_ident(peek(L), "struct") ||
		       is_ident(peek(L), "enum") || is_ident(peek(L), "unsigned"))
			next_tok(L);
		if (peek(L)->kind != TOK_IDENT) {
			next_tok(L);
			continue;
		}
		char *base_type = xstrdup(next_tok(L)->text);

		/* Handle comma-separated declarators */
		for (;;) {
			int ptr = 0;
			while (peek(L)->kind == TOK_STAR || is_ident(peek(L), "const")) {
				if (peek(L)->kind == TOK_STAR)
					ptr++;
				next_tok(L);
			}
			if (peek(L)->kind != TOK_IDENT)
				break;
			char *mname = xstrdup(next_tok(L)->text);
			MemberDef m = {0};
			m.name = mname;
			m.type = xstrdup(base_type);
			m.ptr = ptr;
			while (peek(L)->kind == TOK_LBRACK) {
				next_tok(L);
				int64_t d = 0;
				bool hx = false;
				if (parse_expr(L, &d, &hx) && m.ndims < 4)
					m.dims[m.ndims++] = d;
				while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_RBRACK)
					next_tok(L);
				if (peek(L)->kind == TOK_RBRACK)
					next_tok(L);
			}
			if (peek(L)->kind == TOK_COLON) {
				next_tok(L);
				if (peek(L)->kind == TOK_INT) {
					m.bits = (int)next_tok(L)->ival;
				}
			}
			struct_add_member(sidx, m);
			if (peek(L)->kind == TOK_COMMA) {
				next_tok(L);
				continue;
			}
			break;
		}
		free(base_type);
		while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_SEMI &&
		       peek(L)->kind != TOK_RBRACE)
			next_tok(L);
		if (peek(L)->kind == TOK_SEMI)
			next_tok(L);
	}
}

static size_t parse_struct_body(Lexer *L, const char *name, const char *header,
				bool is_union, bool is_anon)
{
	if (peek(L)->kind == TOK_LBRACE)
		next_tok(L);

	size_t sidx = alloc_struct(name, header, is_union, is_anon);
	parse_struct_members(L, sidx, name, header);
	if (peek(L)->kind == TOK_RBRACE)
		next_tok(L);

	/* Move g_structs[sidx] to the end so any nested anon structs emitted during
	   parse_struct_members precede it in g_structs. */
	if (sidx + 1 < g_nstructs) {
		StructDef saved = g_structs[sidx];
		memmove(&g_structs[sidx], &g_structs[sidx + 1],
			(g_nstructs - sidx - 1) * sizeof(StructDef));
		g_structs[g_nstructs - 1] = saved;
		sidx = g_nstructs - 1;
	}
	return sidx;
}

static void parse_typedef(Lexer *L, const char *header)
{
	next_tok(L); /* typedef */
	skip_attrs(L);
	if (is_ident(peek(L), "enum")) {
		parse_enum(L, header);
		return;
	}
	if (is_ident(peek(L), "struct") || is_ident(peek(L), "union")) {
		bool is_union = is_ident(next_tok(L), "union");
		char *tag = NULL;
		if (peek(L)->kind == TOK_IDENT)
			tag = xstrdup(next_tok(L)->text);
		if (peek(L)->kind == TOK_LBRACE) {
			/* Peek ahead or parse with tag, then rename if typedef alias differs */
			size_t sidx = parse_struct_body(L, tag ? tag : "__anon__", header, is_union, false);
			char *tname = NULL;
			if (peek(L)->kind == TOK_IDENT)
				tname = xstrdup(next_tok(L)->text);
			while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_SEMI)
				next_tok(L);
			if (peek(L)->kind == TOK_SEMI)
				next_tok(L);
			if (tname) {
				if (has_struct(tname) && strcmp(g_structs[sidx].name, tname) != 0) {
					/* Duplicate typedef of same struct; ignore */
				} else {
					free(g_structs[sidx].name);
					g_structs[sidx].name = xstrdup(tname);
				}
			}
			free(tag);
			free(tname);
			return;
		}
		/* Forward struct typedef: typedef struct Foo Foo; */
		while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_SEMI)
			next_tok(L);
		if (peek(L)->kind == TOK_SEMI)
			next_tok(L);
		free(tag);
		return;
	}
	/* Simple typedef: typedef ExistingType [*] NewName; */
	while (is_ident(peek(L), "const") || is_ident(peek(L), "unsigned"))
		next_tok(L);
	if (peek(L)->kind != TOK_IDENT) {
		while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_SEMI)
			next_tok(L);
		if (peek(L)->kind == TOK_SEMI)
			next_tok(L);
		return;
	}
	char *base = xstrdup(next_tok(L)->text);
	int ptr = 0;
	while (peek(L)->kind == TOK_STAR) {
		ptr++;
		next_tok(L);
	}
	if (peek(L)->kind == TOK_LPAREN) {
		/* Function pointer typedef: typedef Ret ([__stdcall]* Name)(...); */
		next_tok(L);
		while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_RPAREN) {
			if (peek(L)->kind == TOK_STAR) {
				next_tok(L);
				if (peek(L)->kind == TOK_IDENT)
					add_basetype(next_tok(L)->text, "void*", 1);
				break;
			}
			next_tok(L);
		}
	} else if (peek(L)->kind == TOK_IDENT) {
		const char *newname = next_tok(L)->text;
		if (peek(L)->kind == TOK_SEMI)
			add_basetype(newname, base, ptr);
	}
	free(base);
	while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_SEMI)
		next_tok(L);
	if (peek(L)->kind == TOK_SEMI)
		next_tok(L);
}

static void parse_interface(Lexer *L, const char *header)
{
	next_tok(L); /* interface */
	if (peek(L)->kind != TOK_IDENT)
		return;
	char *iname = xstrdup(next_tok(L)->text);
	if (peek(L)->kind == TOK_SEMI) {
		next_tok(L);
		add_handle(iname, NULL, header);
		free(iname);
		return;
	}
	char *parent = NULL;
	if (peek(L)->kind == TOK_COLON) {
		next_tok(L);
		if (peek(L)->kind == TOK_IDENT)
			parent = xstrdup(next_tok(L)->text);
	}
	add_handle(iname, parent, header);
	if (peek(L)->kind != TOK_LBRACE) {
		free(iname);
		free(parent);
		return;
	}
	next_tok(L); /* { */

	while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_RBRACE) {
		if (is_ident(peek(L), "cpp_quote")) {
			parse_cpp_quote(L);
			continue;
		}
		skip_attrs(L);
		if (peek(L)->kind == TOK_RBRACE || peek(L)->kind == TOK_EOF)
			break;
		if (peek(L)->kind == TOK_SEMI) {
			next_tok(L);
			continue;
		}
		/* Method: [const] RetType [*] MethodName ( params ) ; */
		while (is_ident(peek(L), "const") || is_ident(peek(L), "virtual"))
			next_tok(L);
		if (peek(L)->kind != TOK_IDENT) {
			next_tok(L);
			continue;
		}
		char *rtype = xstrdup(next_tok(L)->text);
		int rptr = 0;
		while (peek(L)->kind == TOK_STAR) {
			rptr++;
			next_tok(L);
		}
		if (peek(L)->kind != TOK_IDENT) {
			free(rtype);
			while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_SEMI &&
			       peek(L)->kind != TOK_RBRACE)
				next_tok(L);
			if (peek(L)->kind == TOK_SEMI)
				next_tok(L);
			continue;
		}
		char *mname = xstrdup(next_tok(L)->text);
		if (peek(L)->kind != TOK_LPAREN) {
			free(rtype);
			free(mname);
			while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_SEMI &&
			       peek(L)->kind != TOK_RBRACE)
				next_tok(L);
			if (peek(L)->kind == TOK_SEMI)
				next_tok(L);
			continue;
		}
		next_tok(L); /* ( */
		CmdDef *c = add_cmd(iname, mname, rtype, rptr, header);
		free(rtype);
		free(mname);

		while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_RPAREN) {
			skip_attrs(L);
			if (peek(L)->kind == TOK_RPAREN)
				break;
			while (is_ident(peek(L), "const") || is_ident(peek(L), "struct") ||
			       is_ident(peek(L), "enum") || is_ident(peek(L), "unsigned"))
				next_tok(L);
			if (peek(L)->kind != TOK_IDENT) {
				next_tok(L);
				continue;
			}
			char *ptype = xstrdup(next_tok(L)->text);
			int pptr = 0;
			while (peek(L)->kind == TOK_STAR || is_ident(peek(L), "const")) {
				if (peek(L)->kind == TOK_STAR)
					pptr++;
				next_tok(L);
			}
			/* Handle (void) */
			if (strcmp(ptype, "void") == 0 && pptr == 0 && peek(L)->kind == TOK_RPAREN) {
				free(ptype);
				break;
			}
			char *pname = NULL;
			if (peek(L)->kind == TOK_IDENT)
				pname = xstrdup(next_tok(L)->text);
			else
				pname = xstrdup("arg");
			MemberDef p = {0};
			p.name = pname;
			p.type = ptype;
			p.ptr = pptr;
			while (peek(L)->kind == TOK_LBRACK) {
				next_tok(L);
				int64_t d = 0;
				bool hx = false;
				if (parse_expr(L, &d, &hx) && p.ndims < 4)
					p.dims[p.ndims++] = d;
				while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_RBRACK)
					next_tok(L);
				if (peek(L)->kind == TOK_RBRACK)
					next_tok(L);
			}
			cmd_add_param(c, p);
			while (peek(L)->kind != TOK_EOF && peek(L)->kind != TOK_COMMA &&
			       peek(L)->kind != TOK_RPAREN)
				next_tok(L);
			if (peek(L)->kind == TOK_COMMA)
				next_tok(L);
		}
		if (peek(L)->kind == TOK_RPAREN)
			next_tok(L);
		if (peek(L)->kind == TOK_SEMI)
			next_tok(L);
	}
	if (peek(L)->kind == TOK_RBRACE)
		next_tok(L);
	if (peek(L)->kind == TOK_SEMI)
		next_tok(L);
	free(iname);
	free(parent);
}

static void parse_idl(const char *path)
{
	char *src = slurp(path);
	const char *hdr = basename_of(path);
	Lexer L = tokenize(src, path);

	while (peek(&L)->kind != TOK_EOF) {
		skip_attrs(&L);
		const Token *t = peek(&L);
		if (t->kind == TOK_EOF)
			break;
		if (is_ident(t, "import")) {
			while (peek(&L)->kind != TOK_EOF && peek(&L)->kind != TOK_SEMI)
				next_tok(&L);
			if (peek(&L)->kind == TOK_SEMI)
				next_tok(&L);
		} else if (is_ident(t, "cpp_quote")) {
			parse_cpp_quote(&L);
		} else if (is_ident(t, "const")) {
			parse_const_decl(&L);
		} else if (is_ident(t, "typedef")) {
			parse_typedef(&L, hdr);
		} else if (is_ident(t, "interface")) {
			parse_interface(&L, hdr);
		} else {
			next_tok(&L);
		}
	}

	free_lexer(&L);
	free(src);
}

/* ---- DXGI format metadata helper ---- */

static void classify_dxgi_format(const char *name, int *bytes, int *bw, int *bh, const char **kind)
{
	*bytes = 0;
	*bw = 1;
	*bh = 1;
	*kind = "color";

	const char *s = name;
	if (strncmp(s, "DXGI_FORMAT_", 12) == 0)
		s += 12;

	if (strcmp(s, "UNKNOWN") == 0) {
		*kind = "unknown";
		return;
	}
	if (strstr(s, "TYPELESS"))
		*kind = "typeless";
	else if (strncmp(s, "D32_FLOAT_S8X24", 15) == 0 || strncmp(s, "D24_UNORM_S8", 12) == 0)
		*kind = "depth-stencil";
	else if (s[0] == 'D' && isdigit((unsigned char)s[1]))
		*kind = "depth";
	else if (strncmp(s, "BC", 2) == 0)
		*kind = "compressed";
	else if (strncmp(s, "NV1", 3) == 0 || strncmp(s, "YUY2", 4) == 0 ||
		 strncmp(s, "AYUV", 4) == 0 || strncmp(s, "Y41", 3) == 0 ||
		 strncmp(s, "Y21", 3) == 0 || strncmp(s, "P01", 3) == 0 ||
		 strncmp(s, "420_", 4) == 0 || strncmp(s, "AI44", 4) == 0 ||
		 strncmp(s, "IA44", 4) == 0 || strncmp(s, "P8", 2) == 0 ||
		 strncmp(s, "A8P8", 4) == 0 || strncmp(s, "P208", 4) == 0 ||
		 strncmp(s, "V208", 4) == 0 || strncmp(s, "V408", 4) == 0 ||
		 strncmp(s, "SAMPLER_FEEDBACK", 16) == 0)
		*kind = "video";

	/* Block-compressed formats */
	if (strncmp(s, "BC1_", 4) == 0 || strncmp(s, "BC4_", 4) == 0) {
		*bytes = 8; *bw = 4; *bh = 4;
		return;
	}
	if (strncmp(s, "BC2_", 4) == 0 || strncmp(s, "BC3_", 4) == 0 ||
	    strncmp(s, "BC5_", 4) == 0 || strncmp(s, "BC6H_", 5) == 0 ||
	    strncmp(s, "BC7_", 4) == 0) {
		*bytes = 16; *bw = 4; *bh = 4;
		return;
	}
	if (strcmp(s, "R1_UNORM") == 0) {
		*bytes = 1; *bw = 8; *bh = 1;
		return;
	}
	if (strcmp(s, "R8G8_B8G8_UNORM") == 0 || strcmp(s, "G8R8_G8B8_UNORM") == 0) {
		*bytes = 4; *bw = 2; *bh = 1;
		return;
	}
	if (strncmp(s, "R32G32B32A32_", 13) == 0) { *bytes = 16; return; }
	if (strncmp(s, "R32G32B32_", 10) == 0) { *bytes = 12; return; }
	if (strncmp(s, "R16G16B16A16_", 13) == 0 || strncmp(s, "R32G32_", 7) == 0 ||
	    strncmp(s, "R32G8X24_", 9) == 0 || strncmp(s, "D32_FLOAT_S8X24_", 16) == 0 ||
	    strncmp(s, "R32_FLOAT_X8X24_", 16) == 0 || strncmp(s, "X32_TYPELESS_G8X24_", 19) == 0) {
		*bytes = 8; return;
	}
	if (strncmp(s, "R10G10B10A2_", 12) == 0 || strncmp(s, "R11G11B10_", 10) == 0 ||
	    strncmp(s, "R8G8B8A8_", 9) == 0 || strncmp(s, "R16G16_", 7) == 0 ||
	    strncmp(s, "R32_", 4) == 0 || strcmp(s, "D32_FLOAT") == 0 ||
	    strncmp(s, "R24G8_", 6) == 0 || strcmp(s, "D24_UNORM_S8_UINT") == 0 ||
	    strncmp(s, "R24_UNORM_X8_", 13) == 0 || strncmp(s, "X24_TYPELESS_G8_", 16) == 0 ||
	    strncmp(s, "R9G9B9E5_", 9) == 0 || strncmp(s, "B8G8R8A8_", 9) == 0 ||
	    strncmp(s, "B8G8R8X8_", 9) == 0 || strncmp(s, "R10G10B10_XR_", 13) == 0) {
		*bytes = 4; return;
	}
	if (strncmp(s, "R8G8_", 5) == 0 || strncmp(s, "R16_", 4) == 0 ||
	    strcmp(s, "D16_UNORM") == 0 || strncmp(s, "B5G6R5_", 7) == 0 ||
	    strncmp(s, "B5G5R5A1_", 9) == 0 || strncmp(s, "B4G4R4A4_", 9) == 0 ||
	    strncmp(s, "A4B4G4R4_", 9) == 0) {
		*bytes = 2; return;
	}
	if (strncmp(s, "R8_", 3) == 0 || strncmp(s, "A8_", 3) == 0) {
		*bytes = 1; return;
	}
}

/* ---- emitters ---- */

static FILE *open_out(const char *dir, const char *file)
{
	char path[1024];
	snprintf(path, sizeof(path), "%s/%s", dir, file);
	FILE *f = fopen(path, "wb");
	if (!f)
		die("cannot open %s for writing", path);
	return f;
}

static void emit_header(FILE *f, const char *file, const char *desc, const char *ver)
{
	fprintf(f, ";;;; %s - %s (generated, do not edit).\n", file, desc);
	fprintf(f, ";;;; SPDX-License-Identifier: GPL-3.0-or-later\n");
	fprintf(f, ";;;;\n");
	fprintf(f, ";;;; Generated by tools/dx12gen/dx12gen.c from Microsoft DirectX-Headers\n");
	fprintf(f, ";;;; [DXHEADERS] (%s, MIT).\n", ver);
	fprintf(f, ";;;; Regenerate with cmake -DXSPE_REGEN=ON (target dx12_gen).\n\n");
	fprintf(f, "(in-package :isa.dx12)\n\n");
}

static void emit_enums(const char *dir, const char *ver)
{
	FILE *f = open_out(dir, "enums.lisp");
	emit_header(f, "enums.lisp", "D3D12/DXGI constants, enums and flag bitmasks", ver);
	fprintf(f, ";; (dx12-const \"D3D12_NAME\" value)\n");
	fprintf(f, ";; (dx12-enum \"D3D12_TYPE\" width (\"D3D12_VAL\" value) ...)\n");
	fprintf(f, ";; (dx12-bitmask \"D3D12_FLAGS\" width (\"D3D12_FLAG\" value) ...)\n\n");

	for (size_t i = 0; i < g_nconsts; i++) {
		if (!g_consts[i].is_const)
			continue;
		if (g_consts[i].is_hex && g_consts[i].value >= 0)
			fprintf(f, "(dx12-const \"%s\" #x%" PRIx64 ")\n",
				g_consts[i].name, (uint64_t)g_consts[i].value);
		else
			fprintf(f, "(dx12-const \"%s\" %" PRId64 ")\n",
				g_consts[i].name, g_consts[i].value);
	}
	fprintf(f, "\n");

	for (size_t i = 0; i < g_nenums; i++) {
		EnumDef *e = &g_enums[i];
		fprintf(f, "(%s \"%s\" 32", e->is_bitmask ? "dx12-bitmask" : "dx12-enum", e->name);
		for (size_t j = 0; j < e->nitems; j++) {
			EnumItem *it = &e->items[j];
			if ((e->is_bitmask || it->is_hex) && it->value >= 0)
				fprintf(f, "\n  (\"%s\" #x%" PRIx64 ")", it->name, (uint64_t)it->value);
			else
				fprintf(f, "\n  (\"%s\" %" PRId64 ")", it->name, it->value);
		}
		fprintf(f, ")\n\n");
	}
	fclose(f);
}

static void emit_types(const char *dir, const char *ver)
{
	FILE *f = open_out(dir, "types.lisp");
	emit_header(f, "types.lisp", "D3D12/Win32 base types and COM interface handles", ver);
	fprintf(f, ";; (dx12-basetype \"Name\" \"CType\")\n");
	fprintf(f, ";; (dx12-handle \"ID3D12Interface\" :interface \"header\" [:parent \"Parent\"])\n\n");

	/* Standard Win32 / DirectX-Headers scalar & opaque base types */
	static const char *const BASE_TYPES[][2] = {
		{"BYTE", "uint8_t"},
		{"INT8", "int8_t"},
		{"UINT8", "uint8_t"},
		{"SHORT", "int16_t"},
		{"USHORT", "uint16_t"},
		{"WORD", "uint16_t"},
		{"INT16", "int16_t"},
		{"UINT16", "uint16_t"},
		{"INT", "int32_t"},
		{"UINT", "uint32_t"},
		{"INT32", "int32_t"},
		{"UINT32", "uint32_t"},
		{"LONG", "int32_t"},
		{"ULONG", "uint32_t"},
		{"DWORD", "uint32_t"},
		{"BOOL", "int32_t"},
		{"HRESULT", "int32_t"},
		{"FLOAT", "float"},
		{"DOUBLE", "double"},
		{"INT64", "int64_t"},
		{"UINT64", "uint64_t"},
		{"LONGLONG", "int64_t"},
		{"ULONGLONG", "uint64_t"},
		{"SIZE_T", "size_t"},
		{"SSIZE_T", "int64_t"},
		{"INT_PTR", "int64_t"},
		{"LONG_PTR", "int64_t"},
		{"UINT_PTR", "uint64_t"},
		{"ULONG_PTR", "uint64_t"},
		{"HANDLE", "void*"},
		{"LPCSTR", "void*"},
		{"LPCWSTR", "void*"},
		{"LPWSTR", "void*"},
		{"LPVOID", "void*"},
		{"LPCVOID", "void*"},
		{"REFIID", "void*"},
		{"REFGUID", "void*"},
		{"WCHAR", "uint16_t"},
		{"CHAR", "char"},
		{NULL, NULL},
	};
	for (size_t i = 0; BASE_TYPES[i][0]; i++)
		fprintf(f, "(dx12-basetype \"%s\" \"%s\")\n", BASE_TYPES[i][0], BASE_TYPES[i][1]);

	/* Typedefs extracted from IDLs */
	for (size_t i = 0; i < g_nbasetypes; i++) {
		if (g_basetypes[i].ptr > 0)
			fprintf(f, "(dx12-basetype \"%s\" \"void*\")\n", g_basetypes[i].name);
		else
			fprintf(f, "(dx12-basetype \"%s\" \"%s\")\n",
				g_basetypes[i].name, g_basetypes[i].ctype);
	}
	fprintf(f, "\n");

	/* Win32 base interfaces referenced by D3D12 */
	fprintf(f, "(dx12-handle \"IUnknown\" :interface \"unknwn.h\")\n");
	for (size_t i = 0; i < g_nhandles; i++) {
		HandleDef *h = &g_handles[i];
		if (h->parent)
			fprintf(f, "(dx12-handle \"%s\" :interface \"%s\" :parent \"%s\")\n",
				h->name, h->header, h->parent);
		else
			fprintf(f, "(dx12-handle \"%s\" :interface \"%s\")\n",
				h->name, h->header);
	}
	fclose(f);
}

static void emit_member(FILE *f, const MemberDef *m)
{
	fprintf(f, "\n  (\"%s\" \"%s\"", m->name, m->type);
	if (m->ptr > 0)
		fprintf(f, " :ptr %d", m->ptr);
	if (m->ndims > 0) {
		fprintf(f, " :array (");
		for (int i = 0; i < m->ndims; i++)
			fprintf(f, "%s%" PRId64, i ? " " : "", m->dims[i]);
		fprintf(f, ")");
	}
	if (m->bits > 0)
		fprintf(f, " :bits %d", m->bits);
	fprintf(f, ")");
}

static void emit_structs(const char *dir, const char *ver)
{
	FILE *f = open_out(dir, "structs.lisp");
	emit_header(f, "structs.lisp", "D3D12/DXGI C structs and unions", ver);
	fprintf(f, ";; (dx12-struct \"Name\" (:header \"H.idl\" [:anon t]) (\"member\" \"type\" ...) ...)\n");
	fprintf(f, ";; (dx12-union  \"Name\" (:header \"H.idl\" [:anon t]) (\"member\" \"type\" ...) ...)\n\n");

	/* Win32 structs referenced by D3D12 structs */
	fprintf(f, "(dx12-struct \"RECT\" (:header \"winadapter.h\")\n"
		   "  (\"left\" \"LONG\")\n"
		   "  (\"top\" \"LONG\")\n"
		   "  (\"right\" \"LONG\")\n"
		   "  (\"bottom\" \"LONG\"))\n\n");
	fprintf(f, "(dx12-struct \"LUID\" (:header \"winadapter.h\")\n"
		   "  (\"LowPart\" \"DWORD\")\n"
		   "  (\"HighPart\" \"LONG\"))\n\n");
	fprintf(f, "(dx12-struct \"GUID\" (:header \"winadapter.h\")\n"
		   "  (\"Data1\" \"uint32_t\")\n"
		   "  (\"Data2\" \"uint16_t\")\n"
		   "  (\"Data3\" \"uint16_t\")\n"
		   "  (\"Data4\" \"uint8_t\" :array (8)))\n\n");
	fprintf(f, "(dx12-struct \"SECURITY_ATTRIBUTES\" (:header \"winadapter.h\")\n"
		   "  (\"nLength\" \"DWORD\")\n"
		   "  (\"lpSecurityDescriptor\" \"LPVOID\")\n"
		   "  (\"bInheritHandle\" \"BOOL\"))\n\n");

	for (size_t i = 0; i < g_nstructs; i++) {
		StructDef *s = &g_structs[i];
		fprintf(f, "(%s \"%s\" (:header \"%s\"%s)",
			s->is_union ? "dx12-union" : "dx12-struct",
			s->name, s->header, s->is_anon ? " :anon t" : "");
		for (size_t j = 0; j < s->nmembers; j++)
			emit_member(f, &s->members[j]);
		fprintf(f, ")\n\n");
	}
	fclose(f);
}

static void emit_cmds(const char *dir, const char *ver)
{
	FILE *f = open_out(dir, "cmds.lisp");
	emit_header(f, "cmds.lisp", "D3D12 COM interface commands", ver);
	fprintf(f, ";; (dx12-command \"Interface\" \"Method\" \"RetType\" (:header \"H.idl\" [:ret-ptr n]) (\"param\" \"type\" ...) ...)\n\n");

	for (size_t i = 0; i < g_ncmds; i++) {
		CmdDef *c = &g_cmds[i];
		fprintf(f, "(dx12-command \"%s\" \"%s\" \"%s\" (:header \"%s\"",
			c->iface, c->name, c->ret_type, c->header);
		if (c->ret_ptr > 0)
			fprintf(f, " :ret-ptr %d", c->ret_ptr);
		fprintf(f, ")");
		for (size_t j = 0; j < c->nparams; j++)
			emit_member(f, &c->params[j]);
		fprintf(f, ")\n");
	}
	fclose(f);
}

static void emit_formats(const char *dir, const char *ver)
{
	FILE *f = open_out(dir, "formats.lisp");
	emit_header(f, "formats.lisp", "DXGI_FORMAT properties", ver);
	fprintf(f, ";; (dx12-format \"DXGI_FORMAT_...\" (:code n :bytes b :block (w h) :kind k))\n\n");

	EnumDef *df = NULL;
	for (size_t i = 0; i < g_nenums; i++) {
		if (strcmp(g_enums[i].name, "DXGI_FORMAT") == 0) {
			df = &g_enums[i];
			break;
		}
	}
	if (!df)
		die("DXGI_FORMAT enum not found");

	for (size_t i = 0; i < df->nitems; i++) {
		EnumItem *it = &df->items[i];
		if (strcmp(it->name, "DXGI_FORMAT_FORCE_UINT") == 0)
			continue;
		int bytes = 0, bw = 1, bh = 1;
		const char *kind = "color";
		classify_dxgi_format(it->name, &bytes, &bw, &bh, &kind);
		fprintf(f, "(dx12-format \"%s\" (:code %" PRId64 " :bytes %d :block (%d %d) :kind :%s))\n",
			it->name, it->value, bytes, bw, bh, kind);
	}
	fclose(f);
}

static int64_t must_const(const char *name)
{
	int64_t v = 0;
	if (!lookup_const(name, &v))
		die("required D3D12 constant %s not found in IDLs", name);
	return v;
}

static void emit_limits(const char *dir, const char *ver)
{
	FILE *f = open_out(dir, "limits.lisp");
	emit_header(f, "limits.lisp", "D3D12 spec limits and feature-level guarantees", ver);
	fprintf(f, ";; (defdx12limit name kind \"const\" \"C type\" count (\"fl12_0\" value ...))\n");
	fprintf(f, ";;   kind :min  minimum guaranteed by the spec (device has >=)\n");
	fprintf(f, ";;        :max  maximum alignment / bound (device has <=)\n");
	fprintf(f, ";; (defdx12feature name \"property\" (\"fl12_0\" t ...))\n\n");

	struct {
		const char *lisp_name;
		const char *kind;
		const char *cname;
	} const_limits[] = {
		{"max-color-attachments", "min", "D3D12_SIMULTANEOUS_RENDER_TARGET_COUNT"},
		{"max-viewports", "min", "D3D12_VIEWPORT_AND_SCISSORRECT_OBJECT_COUNT_PER_PIPELINE"},
		{"max-vertex-input-slots", "min", "D3D12_IA_VERTEX_INPUT_RESOURCE_SLOT_COUNT"},
		{"max-vertex-input-elements", "min", "D3D12_IA_VERTEX_INPUT_STRUCTURE_ELEMENT_COUNT"},
		{"max-texture-dimension1d", "min", "D3D12_REQ_TEXTURE1D_U_DIMENSION"},
		{"max-texture-dimension2d", "min", "D3D12_REQ_TEXTURE2D_U_OR_V_DIMENSION"},
		{"max-texture-dimension3d", "min", "D3D12_REQ_TEXTURE3D_U_V_OR_W_DIMENSION"},
		{"max-texture-dimension-cube", "min", "D3D12_REQ_TEXTURECUBE_DIMENSION"},
		{"max-texture-array-layers", "min", "D3D12_REQ_TEXTURE2D_ARRAY_AXIS_DIMENSION"},
		{"max-anisotropy", "min", "D3D12_REQ_MAXANISOTROPY"},
		{"max-clip-distances", "min", "D3D12_CLIP_OR_CULL_DISTANCE_COUNT"},
		{"max-constant-buffer-slots", "min", "D3D12_COMMONSHADER_CONSTANT_BUFFER_API_SLOT_COUNT"},
		{"max-sampler-slots", "min", "D3D12_COMMONSHADER_SAMPLER_SLOT_COUNT"},
		{"max-srv-slots", "min", "D3D12_COMMONSHADER_INPUT_RESOURCE_SLOT_COUNT"},
		{"max-uav-slots", "min", "D3D12_PS_CS_UAV_REGISTER_COUNT"},
		{"max-root-cost", "min", "D3D12_MAX_ROOT_COST"},
		{"max-compute-threads-per-group", "min", "D3D12_CS_THREAD_GROUP_MAX_THREADS_PER_GROUP"},
		{"max-compute-group-x", "min", "D3D12_CS_THREAD_GROUP_MAX_X"},
		{"max-compute-group-y", "min", "D3D12_CS_THREAD_GROUP_MAX_Y"},
		{"max-compute-group-z", "min", "D3D12_CS_THREAD_GROUP_MAX_Z"},
		{"max-compute-dispatch-dim", "min", "D3D12_CS_DISPATCH_MAX_THREAD_GROUPS_PER_DIMENSION"},
		{"min-compute-tgsm-bytes", "min", "D3D12_CS_TGSM_BYTES_MINIMUM_SUPPORT"},
		{"constant-buffer-alignment", "max", "D3D12_CONSTANT_BUFFER_DATA_PLACEMENT_ALIGNMENT"},
		{"texture-row-pitch-alignment", "max", "D3D12_TEXTURE_DATA_PITCH_ALIGNMENT"},
		{"texture-placement-alignment", "max", "D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT"},
		{"default-resource-placement-alignment", "max", "D3D12_DEFAULT_RESOURCE_PLACEMENT_ALIGNMENT"},
		{"max-multisample-count", "min", "D3D12_MAX_MULTISAMPLE_SAMPLE_COUNT"},
		{NULL, NULL, NULL},
	};

	for (size_t i = 0; const_limits[i].lisp_name; i++) {
		int64_t val = must_const(const_limits[i].cname);
		fprintf(f, "(defdx12limit %s :%s \"%s\" \"uint32_t\" 1 (\"fl12_0\" %" PRId64 "))\n",
			const_limits[i].lisp_name, const_limits[i].kind,
			const_limits[i].cname, val);
	}

	/* Feature-level guarantees ([D3D12SPEC]) */
	fprintf(f, "\n;; feature-level guarantees ([D3D12SPEC])\n");
	fprintf(f, "(defdx12feature resource-binding-tier2 \"ResourceBindingTier >= 2\" (\"fl12_0\" t))\n");
	fprintf(f, "(defdx12feature resource-binding-tier3 \"ResourceBindingTier >= 3\" (\"fl12_2\" t))\n");
	fprintf(f, "(defdx12feature tiled-resources-tier2 \"TiledResourcesTier >= 2\" (\"fl12_0\" t))\n");
	fprintf(f, "(defdx12feature tiled-resources-tier3 \"TiledResourcesTier >= 3\" (\"fl12_2\" t))\n");
	fprintf(f, "(defdx12feature conservative-rasterization-tier1 \"ConservativeRasterizationTier >= 1\" (\"fl12_1\" t))\n");
	fprintf(f, "(defdx12feature conservative-rasterization-tier3 \"ConservativeRasterizationTier >= 3\" (\"fl12_2\" t))\n");
	fprintf(f, "(defdx12feature rasterizer-ordered-views \"ROVsSupported\" (\"fl12_1\" t))\n");
	fprintf(f, "(defdx12feature raytracing-tier1-1 \"RaytracingTier >= 1_1\" (\"fl12_2\" t))\n");
	fprintf(f, "(defdx12feature mesh-shader-tier1 \"MeshShaderTier >= 1\" (\"fl12_2\" t))\n");
	fprintf(f, "(defdx12feature variable-shading-rate-tier2 \"VariableShadingRateTier >= 2\" (\"fl12_2\" t))\n");
	fprintf(f, "(defdx12feature sampler-feedback-tier0-9 \"SamplerFeedbackTier >= 0_9\" (\"fl12_2\" t))\n");
	fprintf(f, "(defdx12feature enhanced-barriers \"EnhancedBarriersSupported\" (\"fl12_2\" t))\n");
	fclose(f);
}

int main(int argc, char **argv)
{
	const char *version = "unknown";
	const char *outdir = NULL;
	const char *incdir = NULL;

	for (int i = 1; i < argc; i++) {
		if (strcmp(argv[i], "-v") == 0 && i + 1 < argc)
			version = argv[++i];
		else if (strcmp(argv[i], "-o") == 0 && i + 1 < argc)
			outdir = argv[++i];
		else if (argv[i][0] == '-')
			die("unknown option: %s", argv[i]);
		else
			incdir = argv[i];
	}
	if (!outdir || !incdir)
		die("usage: dx12gen -v VERSION -o DIR <directx-headers-include-dir>");

	for (size_t i = 0; IDL_FILES[i]; i++) {
		char path[1024];
		snprintf(path, sizeof(path), "%s/%s", incdir, IDL_FILES[i]);
		parse_idl(path);
	}

	emit_enums(outdir, version);
	emit_types(outdir, version);
	emit_structs(outdir, version);
	emit_cmds(outdir, version);
	emit_formats(outdir, version);
	emit_limits(outdir, version);
	return 0;
}
