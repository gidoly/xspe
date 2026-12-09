/* ctil: the digest of what an evaluation has read, for a cache of a search's result.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Every input the Lisp can see is noted in order: each file loaded (its bytes), each file opened
 * for reading (its path and bytes) or probed (its path and whether it is there), each environment
 * value read. A digest is SHA-256 (FIPS 180-4) of ctil's own binary, those notes as they stand, and a
 * name the caller gives: two evaluations that read the same things before they ask it get the same
 * digest. The binary counts without the one part that says where it was built, the paths of the Lisp
 * files it loads first (ctil_lisp_paths): their bytes are inputs as loads, so the ctil of another
 * tree built the same from the same sources is the same ctil.
 *
 *   (%input-digest NAME)   -> the digest as 64 hex digits (an error when ctil cannot read its own
 *                            binary: /proc/self/exe, else the path it was started by)
 *   (%cache-read PATH)     -> the whole file PATH as a string, NIL when there is none; not an input
 *   (%cache-write PATH STR) -> STR written to PATH through a temporary file renamed over it, so that a
 *                            reader sees the whole file or none; T
 *
 * What the Lisp reads from the cache is no input of the digest: a search that ran and one that was
 * read back leave the same notes for what comes after.
 */
#define _POSIX_C_SOURCE 200809L /* rename, getpid: ctil is C99 */
#include "lisp.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <process.h>
#else
#include <unistd.h>
#endif

typedef ctil_sha256 sha256;

static const uint32_t K[64] = {
	0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
	0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
	0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
	0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
	0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
	0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
	0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
	0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2};

static uint32_t ror(uint32_t x, int n) { return (x >> n) | (x << (32 - n)); }

void ctil_sha_init(ctil_sha256 *s)
{
	static const uint32_t h0[8] = {0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
				       0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19};
	memcpy(s->h, h0, sizeof h0);
	s->n = 0;
	s->used = 0;
}

static void sha_block(sha256 *s, const unsigned char *p)
{
	uint32_t w[64], a, b, c, d, e, f, g, h, t1, t2;
	int i;
	for (i = 0; i < 16; i++)
		w[i] = (uint32_t)p[4 * i] << 24 | (uint32_t)p[4 * i + 1] << 16 | (uint32_t)p[4 * i + 2] << 8 | p[4 * i + 3];
	for (; i < 64; i++)
		w[i] = (ror(w[i - 2], 17) ^ ror(w[i - 2], 19) ^ (w[i - 2] >> 10)) + w[i - 7] +
		       (ror(w[i - 15], 7) ^ ror(w[i - 15], 18) ^ (w[i - 15] >> 3)) + w[i - 16];
	a = s->h[0], b = s->h[1], c = s->h[2], d = s->h[3], e = s->h[4], f = s->h[5], g = s->h[6], h = s->h[7];
	for (i = 0; i < 64; i++) {
		t1 = h + (ror(e, 6) ^ ror(e, 11) ^ ror(e, 25)) + ((e & f) ^ (~e & g)) + K[i] + w[i];
		t2 = (ror(a, 2) ^ ror(a, 13) ^ ror(a, 22)) + ((a & b) ^ (a & c) ^ (b & c));
		h = g, g = f, f = e, e = d + t1, d = c, c = b, b = a, a = t1 + t2;
	}
	s->h[0] += a, s->h[1] += b, s->h[2] += c, s->h[3] += d, s->h[4] += e, s->h[5] += f, s->h[6] += g, s->h[7] += h;
}

void ctil_sha_add(ctil_sha256 *s, const void *data, size_t n)
{
	const unsigned char *p = data;
	s->n += n;
	while (n) {
		size_t k = 64 - s->used < n ? 64 - s->used : n;
		memcpy(s->buf + s->used, p, k);
		s->used += (unsigned)k, p += k, n -= k;
		if (s->used == 64) {
			sha_block(s, s->buf);
			s->used = 0;
		}
	}
}

void ctil_sha_end(ctil_sha256 *s, unsigned char out[32])
{
	uint64_t bits = s->n * 8;
	unsigned char pad = 0x80, len[8];
	int i;
	ctil_sha_add(s, &pad, 1);
	pad = 0;
	while (s->used != 56)
		ctil_sha_add(s, &pad, 1);
	for (i = 0; i < 8; i++)
		len[i] = (unsigned char)(bits >> (56 - 8 * i));
	ctil_sha_add(s, len, 8);
	for (i = 0; i < 8; i++) {
		out[4 * i] = (unsigned char)(s->h[i] >> 24), out[4 * i + 1] = (unsigned char)(s->h[i] >> 16);
		out[4 * i + 2] = (unsigned char)(s->h[i] >> 8), out[4 * i + 3] = (unsigned char)s->h[i];
	}
}

const char *ctil_argv0;

static sha256 inputs; /* every note, in order */
static int inputs_begun;

/* a note: its kind, then each part's length and bytes, so that no two notes read alike */
void ctil_note_input(const char *kind, const void *a, size_t na, const void *b, size_t nb)
{
	uint64_t len[2];
	if (!inputs_begun) {
		ctil_sha_init(&inputs);
		inputs_begun = 1;
	}
	len[0] = na, len[1] = nb;
	ctil_sha_add(&inputs, kind, strlen(kind) + 1);
	ctil_sha_add(&inputs, len, sizeof len);
	ctil_sha_add(&inputs, a, na);
	ctil_sha_add(&inputs, b, nb);
}

/* the whole of FILE in a buffer of its own (*N its length), NULL when it cannot be read */
unsigned char *ctil_read_whole(const char *path, size_t *n)
{
	FILE *f = fopen(path, "rb");
	unsigned char *p = NULL;
	size_t cap = 0, k;
	*n = 0;
	if (!f)
		return NULL;
	for (;;) {
		if (*n == cap) {
			unsigned char *q = realloc(p, cap = cap ? 2 * cap : 1 << 20);
			if (!q) {
				free(p);
				fclose(f);
				return NULL;
			}
			p = q;
		}
		k = fread(p + *n, 1, cap - *n, f);
		*n += k;
		if (k == 0)
			break;
	}
	if (ferror(f)) {
		free(p);
		p = NULL;
	}
	fclose(f);
	return p;
}

void ctil_sha_hex(const unsigned char d[32], char hex[65])
{
	int i;
	for (i = 0; i < 32; i++)
		sprintf(hex + 2 * i, "%02x", d[i]);
}

static void bytes_hex(const void *p, size_t n, char hex[65])
{
	sha256 s;
	unsigned char d[32];
	ctil_sha_init(&s);
	ctil_sha_add(&s, p, n);
	ctil_sha_end(&s, d);
	ctil_sha_hex(d, hex);
}

/* Each input is noted twice: in the digest's notes, and for the run cache (runcache.c), which keeps
 * what the Lisp read besides the files ctil was started with, by name, to ask it again. */

void ctil_note_load(const char *path, const void *bytes, size_t n)
{
	ctil_note_input("load", "", 0, bytes, n);
	if (runcache_notes()) {
		char hex[65];
		bytes_hex(bytes, n, hex);
		runcache_note_load(path, bytes, n, hex);
	}
}

void ctil_note_file(const char *path)
{
	size_t n;
	unsigned char *p = ctil_read_whole(path, &n);
	char hex[65];
	if (p)
		ctil_note_input("file", path, strlen(path), p, n);
	else
		ctil_note_input("no file", path, strlen(path), "", 0);
	if (runcache_notes()) {
		if (p)
			bytes_hex(p, n, hex);
		runcache_note("file", path, p ? hex : "none");
	}
	free(p);
}

void ctil_note_probe(const char *path, int there)
{
	ctil_note_input(there ? "probe there" : "probe missing", path, strlen(path), "", 0);
	if (runcache_notes())
		runcache_note("probe", path, there ? "there" : "missing");
}

void ctil_note_env(const char *name, const char *value)
{
	char hex[65];
	ctil_note_input(value ? "env" : "no env", name, strlen(name), value ? value : "", value ? strlen(value) : 0);
	if (runcache_notes()) {
		if (value)
			bytes_hex(value, strlen(value), hex);
		runcache_note("env", name, value ? hex : "none");
	}
}

static uint16_t rd16(const unsigned char *p) { return (uint16_t)p[0] | ((uint16_t)p[1] << 8); }
static uint32_t rd32(const unsigned char *p)
{
	return (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

/* SHA-256 of ctil's own binary, the bytes of ctil_lisp_paths (paths.c) in it as zeros; 0 when ctil
 * cannot read it. A binary that does not hold those bytes once (packed, or another file at the path
 * ctil was started by) counts whole. On PE binaries (Windows), also clear COFF TimeDateStamp, PE
 * CheckSum, and the trailing COFF symbol/string table (whose .rdata CRC varies with ctil_lisp_paths). */
int ctil_self_digest(unsigned char out[32])
{
	static int known; /* 0 not read yet, 1 read, -1 cannot be read */
	static unsigned char digest[32];
	if (!known) {
		size_t n, i, at = 0, found = 0;
		const size_t field = sizeof ctil_lisp_paths;
		unsigned char *p = ctil_read_whole("/proc/self/exe", &n);
#ifdef _WIN32
		if (!p) {
			char exe[4096];
			DWORD m = GetModuleFileNameA(NULL, exe, sizeof exe);
			if (m > 0 && m < sizeof exe)
				p = ctil_read_whole(exe, &n);
		}
#endif
		if (!p && ctil_argv0 && (strchr(ctil_argv0, '/') || strchr(ctil_argv0, '\\')))
			p = ctil_read_whole(ctil_argv0, &n);
		if (p) {
			sha256 s;
			for (i = 0; i + field <= n; i++)
				if (p[i] == (unsigned char)ctil_lisp_paths[0][0] && !memcmp(p + i, ctil_lisp_paths, field)) {
					at = i;
					found++;
				}
			if (found == 1) {
				memset(p + at, 0, field);
				if (n >= 0x40 && p[0] == 'M' && p[1] == 'Z') {
					uint32_t pe = rd32(p + 0x3c);
					if (pe <= n - 24 && !memcmp(p + pe, "PE\0\0", 4)) {
						uint32_t sym = rd32(p + pe + 12), nsym = rd32(p + pe + 16);
						uint16_t opt = rd16(p + pe + 20);
						memset(p + pe + 8, 0, 4);
						if (opt >= 68 && (size_t)pe + 24 + opt <= n) {
							uint16_t magic = rd16(p + pe + 24);
							if (magic == 0x10b || magic == 0x20b)
								memset(p + pe + 24 + 64, 0, 4);
						}
						if (sym && nsym && (size_t)sym >= (size_t)pe + 24 + opt &&
						    (size_t)sym <= n && (size_t)nsym <= (n - sym) / 18) {
							size_t end = (size_t)sym + (size_t)nsym * 18;
							if (end + 4 <= n) {
								uint32_t ssz = rd32(p + end);
								end += (ssz >= 4 && (size_t)ssz <= n - end) ? (size_t)ssz : 4;
							}
							memset(p + sym, 0, end - sym);
						}
					}
				}
			}
			ctil_sha_init(&s);
			ctil_sha_add(&s, p, n);
			ctil_sha_end(&s, digest);
			known = 1;
			free(p);
		} else
			known = -1;
	}
	if (known > 0)
		memcpy(out, digest, 32);
	return known > 0;
}

#define DEF(name) static L name(L args, L form)
#define A0 car(args)
#define A1 car(cdr(args))

static const char *string_arg(L x, size_t *n, L form)
{
	if (!STRP(x))
		ctil_error(form, "%s is not a string", print_to_string(x, 1));
	*n = STR_N(x);
	return STR_P(x);
}

DEF(p_input_digest)
{
	size_t nn;
	const char *name = string_arg(A0, &nn, form);
	sha256 s;
	unsigned char self[32], d[32];
	char hex[65];
	if (!ctil_self_digest(self))
		ctil_error(form, "%%input-digest: ctil cannot read its own binary (/proc/self/exe, nor %s): no digest for %.*s",
			   ctil_argv0 ? ctil_argv0 : "a path it was started by", (int)nn, name);
	if (!inputs_begun) {
		ctil_sha_init(&inputs);
		inputs_begun = 1;
	}
	s = inputs; /* the notes go on after this digest */
	ctil_sha_add(&s, self, sizeof self);
	ctil_sha_add(&s, name, nn);
	ctil_sha_end(&s, d);
	ctil_sha_hex(d, hex);
	return mk_str(hex, 64);
}

DEF(p_cache_read)
{
	size_t plen, n = 0;
	const char *path = string_arg(A0, &plen, form);
	unsigned char *p = NULL;
	L r;
	if (!worker_replay_cache_read(&p, &n)) {
		p = ctil_read_whole(path, &n);
		worker_record_cache_read(p, n);
	}
	if (!p)
		return NIL;
	r = mk_str((const char *)p, n);
	free(p);
	return r;
}

DEF(p_cache_write)
{
	size_t plen, n;
	const char *path = string_arg(A0, &plen, form);
	const char *text = string_arg(A1, &n, form);
	char *tmp;
	FILE *f;
	if (worker_in_replay())
		return T;
	tmp = malloc(plen + 32);
	if (!tmp)
		ctil_error(form, "%%cache-write: no memory for the name of %s's temporary file", path);
#ifdef _WIN32
	sprintf(tmp, "%s.%ld.tmp", path, (long)_getpid());
#else
	sprintf(tmp, "%s.%ld.tmp", path, (long)getpid());
#endif
	f = fopen(tmp, "wb");
	if (!f || fwrite(text, 1, n, f) != n || fclose(f) != 0) {
		if (f)
			remove(tmp);
		ctil_error(form, "%%cache-write: cannot write %s", tmp);
	}
#ifdef _WIN32
	if (!MoveFileExA(tmp, path, MOVEFILE_REPLACE_EXISTING)) {
		remove(tmp);
		ctil_error(form, "%%cache-write: cannot rename %s to %s", tmp, path);
	}
#else
	if (rename(tmp, path) != 0) {
		remove(tmp);
		ctil_error(form, "%%cache-write: cannot rename %s to %s", tmp, path);
	}
#endif
	free(tmp);
	return T;
}

void digest_init(void)
{
	defprim("%INPUT-DIGEST", p_input_digest, 1, 1);
	defprim("%CACHE-READ", p_cache_read, 1, 1);
	defprim("%CACHE-WRITE", p_cache_write, 2, 2);
}
