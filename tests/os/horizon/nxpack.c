/* SPDX-License-Identifier: GPL-3.0-or-later
 * nxpack: the Switch's executable formats made from an ELF of tests/os/horizon
 * (assembled with llvm-mc, linked by ld.lld with module.ld), for the loader's
 * tests. No game content: the inputs are this directory's assembly.
 *
 *   nxpack nro IN.elf OUT.nro       the image, uncompressed, its header at 0x10
 *   nxpack nso IN.elf OUT.nso       the three segments, each one LZ4 block
 *   nxpack nso-zbic IN.elf OUT.nso  the three segments, each a ZBIC frame (flags 0xBF)
 *   nxpack npdm OUT.npdm         a 64-bit program's NPDM, with an ACI0 and
 *                                a Switch ACID (its magic at 0x200)
 *   nxpack npdm2 OUT.npdm        the same with a Switch 2 ACID: a signature
 *                                and a key of 0x180 bytes each, its magic at
 *                                0x300 ([SCARLETNX] src/nx/loader/ounce.h)
 *
 * The ELF's three PT_LOADs are the text, the read-only data and the data
 * (module.ld), from address 0, each on a page boundary. The formats are
 * Switchbrew's "NRO", "NSO" and "NPDM" pages; LZ4's block format is
 * lz4_Block_format.md ([LZ4BLOCK] in docs/refs.md): this compressor finds
 * matches of at least 4 bytes with a hash of 4 bytes, and keeps the rules
 * that the last 5 bytes are literals and that the last match starts 12 bytes
 * or more before the end. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static uint8_t *slurp(const char *path, size_t *size)
{
	FILE *f = fopen(path, "rb");
	uint8_t *b;
	long n;
	if (!f || fseek(f, 0, SEEK_END) || (n = ftell(f)) < 0 || fseek(f, 0, SEEK_SET)) {
		fprintf(stderr, "nxpack: cannot read %s\n", path);
		exit(1);
	}
	b = malloc((size_t)n + 1);
	if (!b || fread(b, 1, (size_t)n, f) != (size_t)n) {
		fprintf(stderr, "nxpack: cannot read %s\n", path);
		exit(1);
	}
	fclose(f);
	*size = (size_t)n;
	return b;
}

static void spit(const char *path, const uint8_t *b, size_t n)
{
	FILE *f = fopen(path, "wb");
	if (!f || fwrite(b, 1, n, f) != n || fclose(f)) {
		fprintf(stderr, "nxpack: cannot write %s\n", path);
		exit(1);
	}
}

static uint32_t ld32(const uint8_t *p) { return (uint32_t)p[0] | (uint32_t)p[1] << 8 | (uint32_t)p[2] << 16 | (uint32_t)p[3] << 24; }
static uint64_t ld64(const uint8_t *p) { return ld32(p) | (uint64_t)ld32(p + 4) << 32; }
static uint16_t ld16(const uint8_t *p) { return (uint16_t)(p[0] | p[1] << 8); }
static void st32(uint8_t *p, uint32_t v) { p[0] = (uint8_t)v; p[1] = (uint8_t)(v >> 8); p[2] = (uint8_t)(v >> 16); p[3] = (uint8_t)(v >> 24); }
static void st64(uint8_t *p, uint64_t v) { st32(p, (uint32_t)v); st32(p + 4, (uint32_t)(v >> 32)); }

/* the module: its image (text, ro, data by address) and the segments */
struct module {
	uint8_t *image;
	uint32_t size, off[3], len[3], bss;
};

static void read_elf(const char *path, struct module *m)
{
	size_t n;
	uint8_t *e = slurp(path, &n);
	uint64_t phoff = ld64(e + 0x20);
	unsigned phnum = ld16(e + 0x38), k = 0, i;
	if (n < 0x40 || memcmp(e, "\x7f" "ELF\x02\x01", 6) || ld16(e + 0x12) != 183) {
		fprintf(stderr, "nxpack: %s is not an AArch64 ELF64\n", path);
		exit(1);
	}
	memset(m, 0, sizeof *m);
	for (i = 0; i < phnum; i++) {
		const uint8_t *ph = e + phoff + (uint64_t)i * 56;
		if (ld32(ph) != 1)
			continue;
		if (k == 3) {
			fprintf(stderr, "nxpack: %s has more than three PT_LOADs\n", path);
			exit(1);
		}
		m->off[k] = (uint32_t)ld64(ph + 0x10);
		m->len[k] = (uint32_t)ld64(ph + 0x20);
		if (k == 2)
			m->bss = (uint32_t)(ld64(ph + 0x28) - ld64(ph + 0x20));
		if (!m->image) {
			m->image = calloc(1, 64u << 20);
		}
		memcpy(m->image + m->off[k], e + ld64(ph + 8), m->len[k]);
		k++;
	}
	if (k != 3 || m->off[0] != 0 || (m->off[1] & 0xFFF) || (m->off[2] & 0xFFF)) {
		fprintf(stderr, "nxpack: %s is not laid out as module.ld does\n", path);
		exit(1);
	}
	/* the text and the read-only data run to the next segment */
	m->len[0] = m->off[1];
	m->len[1] = m->off[2] - m->off[1];
	m->size = m->off[2] + m->len[2];
	free(e);
}

/* LZ4: one block of IN (N bytes) into OUT -> its size */
static size_t lz4_block(const uint8_t *in, size_t n, uint8_t *out)
{
	static uint32_t table[1 << 12];
	size_t ip = 0, anchor = 0, op = 0;
	memset(table, 0xFF, sizeof table);
	while (n >= 13 && ip + 12 < n) {
		uint32_t h = (ld32(in + ip) * 2654435761u) >> 20, cand = table[h];
		size_t lits, len, l;
		table[h] = (uint32_t)ip;
		if (cand == 0xFFFFFFFFu || ip - cand > 0xFFFF || ld32(in + cand) != ld32(in + ip)) {
			ip++;
			continue;
		}
		len = 4;
		while (ip + len + 5 < n && in[cand + len] == in[ip + len])
			len++;
		lits = ip - anchor;
		out[op++] = (uint8_t)((lits >= 15 ? 15 : lits) << 4 | (len - 4 >= 15 ? 15 : len - 4));
		if (lits >= 15) {
			for (l = lits - 15; l >= 255; l -= 255)
				out[op++] = 255;
			out[op++] = (uint8_t)l;
		}
		memcpy(out + op, in + anchor, lits);
		op += lits;
		out[op++] = (uint8_t)(ip - cand);
		out[op++] = (uint8_t)((ip - cand) >> 8);
		if (len - 4 >= 15) {
			for (l = len - 4 - 15; l >= 255; l -= 255)
				out[op++] = 255;
			out[op++] = (uint8_t)l;
		}
		ip += len;
		anchor = ip;
	}
	/* the last literals */
	{
		size_t lits = n - anchor, l;
		out[op++] = (uint8_t)((lits >= 15 ? 15 : lits) << 4);
		if (lits >= 15) {
			for (l = lits - 15; l >= 255; l -= 255)
				out[op++] = 255;
			out[op++] = (uint8_t)l;
		}
		memcpy(out + op, in + anchor, lits);
		op += lits;
	}
	return op;
}

/* ZBIC: wrap IN (N bytes) as a ZBIC frame of raw blocks (<= 128 KiB each) into OUT -> its size */
static size_t zbic_raw_frame(const uint8_t *in, size_t n, uint8_t *out)
{
	size_t op = 0, off = 0;
	memcpy(out, "ZBIC", 4);
	out[4] = 0x80;                  /* 4-byte content size, no dictionary, no checksum */
	out[5] = 0x58;                  /* window descriptor */
	st32(out + 6, (uint32_t)n);
	op = 10;
	do {
		size_t chunk = n - off > 0x20000 ? 0x20000 : n - off;
		uint32_t last = (off + chunk == n) ? 1u : 0u;
		uint32_t hdr = (uint32_t)(chunk << 3) | last;   /* type 0 = raw */
		out[op++] = (uint8_t)hdr;
		out[op++] = (uint8_t)(hdr >> 8);
		out[op++] = (uint8_t)(hdr >> 16);
		if (chunk)
			memcpy(out + op, in + off, chunk);
		op += chunk;
		off += chunk;
	} while (off < n);
	return op;
}

/* FIPS 180-4 SHA-256 for nso-zbic segment digests at NSO + 0xA0 + 0x20*i */
static uint32_t rotr32(uint32_t x, unsigned n)
{
	return (x >> n) | (x << (32u - n));
}

static void sha256_block(uint32_t h[8], const uint8_t *blk)
{
	static const uint32_t k[64] = {
		0x428a2f98u, 0x71374491u, 0xb5c0fbcfu, 0xe9b5dba5u,
		0x3956c25bu, 0x59f111f1u, 0x923f82a4u, 0xab1c5ed5u,
		0xd807aa98u, 0x12835b01u, 0x243185beu, 0x550c7dc3u,
		0x72be5d74u, 0x80deb1feu, 0x9bdc06a7u, 0xc19bf174u,
		0xe49b69c1u, 0xefbe4786u, 0x0fc19dc6u, 0x240ca1ccu,
		0x2de92c6fu, 0x4a7484aau, 0x5cb0a9dcu, 0x76f988dau,
		0x983e5152u, 0xa831c66du, 0xb00327c8u, 0xbf597fc7u,
		0xc6e00bf3u, 0xd5a79147u, 0x06ca6351u, 0x14292967u,
		0x27b70a85u, 0x2e1b2138u, 0x4d2c6dfcu, 0x53380d13u,
		0x650a7354u, 0x766a0abbu, 0x81c2c92eu, 0x92722c85u,
		0xa2bfe8a1u, 0xa81a664bu, 0xc24b8b70u, 0xc76c51a3u,
		0xd192e819u, 0xd6990624u, 0xf40e3585u, 0x106aa070u,
		0x19a4c116u, 0x1e376c08u, 0x2748774cu, 0x34b0bcb5u,
		0x391c0cb3u, 0x4ed8aa4au, 0x5b9cca4fu, 0x682e6ff3u,
		0x748f82eeu, 0x78a5636fu, 0x84c87814u, 0x8cc70208u,
		0x90befffau, 0xa4506cebu, 0xbef9a3f7u, 0xc67178f2u
	};
	uint32_t w[64], a, b, c, d, e, f, g, hh;
	for (int i = 0; i < 16; i++)
		w[i] = ((uint32_t)blk[4 * i] << 24) | ((uint32_t)blk[4 * i + 1] << 16)
		     | ((uint32_t)blk[4 * i + 2] << 8) | (uint32_t)blk[4 * i + 3];
	for (int i = 16; i < 64; i++) {
		uint32_t s0 = rotr32(w[i - 15], 7) ^ rotr32(w[i - 15], 18) ^ (w[i - 15] >> 3);
		uint32_t s1 = rotr32(w[i - 2], 17) ^ rotr32(w[i - 2], 19) ^ (w[i - 2] >> 10);
		w[i] = w[i - 16] + s0 + w[i - 7] + s1;
	}
	a = h[0]; b = h[1]; c = h[2]; d = h[3];
	e = h[4]; f = h[5]; g = h[6]; hh = h[7];
	for (int i = 0; i < 64; i++) {
		uint32_t s1 = rotr32(e, 6) ^ rotr32(e, 11) ^ rotr32(e, 25);
		uint32_t ch = (e & f) ^ ((~e) & g);
		uint32_t t1 = hh + s1 + ch + k[i] + w[i];
		uint32_t s0 = rotr32(a, 2) ^ rotr32(a, 13) ^ rotr32(a, 22);
		uint32_t maj = (a & b) ^ (a & c) ^ (b & c);
		uint32_t t2 = s0 + maj;
		hh = g; g = f; f = e; e = d + t1;
		d = c; c = b; b = a; a = t1 + t2;
	}
	h[0] += a; h[1] += b; h[2] += c; h[3] += d;
	h[4] += e; h[5] += f; h[6] += g; h[7] += hh;
}

static void sha256(const uint8_t *msg, size_t len, uint8_t out[32])
{
	uint32_t h[8] = {
		0x6a09e667u, 0xbb67ae85u, 0x3c6ef372u, 0xa54ff53au,
		0x510e527fu, 0x9b05688cu, 0x1f83d9abu, 0x5be0cd19u
	};
	uint8_t tail[128] = {0};
	size_t off = 0;
	while (len - off >= 64) {
		sha256_block(h, msg + off);
		off += 64;
	}
	size_t rem = len - off;
	if (rem)
		memcpy(tail, msg + off, rem);
	tail[rem] = 0x80;
	size_t nblk = (rem < 56) ? 64 : 128;
	uint64_t bits = (uint64_t)len * 8u;
	for (size_t i = 0; i < 8; i++)
		tail[nblk - 1 - i] = (uint8_t)(bits >> (8u * i));
	sha256_block(h, tail);
	if (nblk == 128)
		sha256_block(h, tail + 64);
	for (int i = 0; i < 8; i++) {
		out[4 * i]     = (uint8_t)(h[i] >> 24);
		out[4 * i + 1] = (uint8_t)(h[i] >> 16);
		out[4 * i + 2] = (uint8_t)(h[i] >> 8);
		out[4 * i + 3] = (uint8_t)h[i];
	}
}

/* the module id: a fixed pattern of this test, not a build's */
static void module_id(uint8_t *p)
{
	for (int i = 0; i < 32; i++)
		p[i] = (uint8_t)(0xA0 + i);
}

int main(int argc, char **argv)
{
	struct module m;
	if (argc == 3 && (!strcmp(argv[1], "npdm") || !strcmp(argv[1], "npdm2"))) {
		/* the ACID after the ACI: the signature and the key (zeros here,
		 * as nothing checks them), the magic, then 0x40 bytes of fields */
		uint32_t magic = strcmp(argv[1], "npdm2") ? 0x200 : 0x300;
		uint8_t npdm[0xC0 + 0x300 + 0x40] = {0};
		memcpy(npdm, "META", 4);
		npdm[0x0C] = 1 | 3 << 1;        /* 64-bit, a 39-bit space */
		npdm[0x0E] = 44;                /* the main thread's priority */
		npdm[0x0F] = 0;                 /* its core */
		st32(npdm + 0x1C, 0x40000);     /* its stack */
		memcpy(npdm + 0x20, "xspe-test", 9);
		st32(npdm + 0x70, 0x80);        /* the ACI */
		st32(npdm + 0x74, 0x40);
		memcpy(npdm + 0x80, "ACI0", 4);
		st64(npdm + 0x90, 0x0100000000001234ull);
		st32(npdm + 0x78, 0xC0);        /* the ACID */
		st32(npdm + 0x7C, magic + 0x40);
		memcpy(npdm + 0xC0 + magic, "ACID", 4);
		spit(argv[2], npdm, 0xC0 + magic + 0x40);
		return 0;
	}
	if (argc != 4 || (strcmp(argv[1], "nro") && strcmp(argv[1], "nso") && strcmp(argv[1], "nso-zbic"))) {
		fprintf(stderr, "usage: nxpack nro|nso|nso-zbic IN.elf OUT | nxpack npdm|npdm2 OUT\n");
		return 1;
	}
	read_elf(argv[2], &m);
	if (!strcmp(argv[1], "nro")) {
		uint8_t *h = m.image;
		memcpy(h + 0x10, "NRO0", 4);
		st32(h + 0x14, 0);
		st32(h + 0x18, m.size);
		st32(h + 0x1C, 0);
		for (int i = 0; i < 3; i++) {
			st32(h + 0x20 + 8 * i, m.off[i]);
			st32(h + 0x24 + 8 * i, m.len[i]);
		}
		st32(h + 0x38, m.bss);
		module_id(h + 0x40);
		spit(argv[3], m.image, m.size);
	} else {
		int zbic = !strcmp(argv[1], "nso-zbic");
		uint8_t *out = calloc(1, 0x100 + 3 * (64u << 20) / 16);
		size_t at = 0x100;
		memcpy(out, "NSO0", 4);
		st32(out + 0x0C, zbic ? 0xBFu : 7u);
		for (int i = 0; i < 3; i++) {
			size_t z = zbic ? zbic_raw_frame(m.image + m.off[i], m.len[i], out + at)
			                : lz4_block(m.image + m.off[i], m.len[i], out + at);
			st32(out + 0x10 + 0x10 * i, (uint32_t)at);
			st32(out + 0x14 + 0x10 * i, m.off[i]);
			st32(out + 0x18 + 0x10 * i, m.len[i]);
			st32(out + 0x60 + 4 * i, (uint32_t)z);
			if (zbic)
				sha256(m.image + m.off[i], m.len[i], out + 0xA0 + 0x20 * i);
			at += z;
		}
		st32(out + 0x3C, m.bss);
		module_id(out + 0x40);
		spit(argv[3], out, at);
	}
	return 0;
}
