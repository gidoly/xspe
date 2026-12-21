/* blobcache.h - shared cross-platform C99 atomic on-disk blob cache.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Pure C99 Win32/POSIX persistent key-value blob store (128-bit key -> raw bytes),
 * 100% graphics-API-agnostic and guest-system-agnostic.
 *
 * File format (little-endian):
 *   [0..3]   magic       = "XSBC" (0x43425358)
 *   [4..7]   version     = 1
 *   [8..11]  payload_len = N (1..0x7FFFFFFF)
 *   [12..15] reserved    = 0
 *   [16..23] checksum    = FNV-1a 64-bit over [0..15] followed by payload[0..N-1]
 *   [24..24+N-1] payload
 *
 * Cache directory resolution:
 *   1. Programmatic override via host_blobcache_set_dir(dir) (for tests/embedding).
 *   2. XSPE_SHADER_CACHE environment variable ("0"/"off"/"false"/"none" disables).
 *   3. Platform default:
 *      - Win32: %LOCALAPPDATA%/xspe/shader-cache (fallback %TEMP%/xspe/shader-cache)
 *      - POSIX: $XDG_CACHE_HOME/xspe/shader-cache (fallback $HOME/.cache/xspe/shader-cache,
 *               $TMPDIR/xspe/shader-cache, or /tmp/xspe/shader-cache)
 *
 * Atomic writes write to <dir>/<key_hi_hex>_<key_lo_hex>.bin.tmp and replace .bin.
 */
#ifndef CTIL_COMMON_BLOBCACHE_H
#define CTIL_COMMON_BLOBCACHE_H

#include <stdint.h>

#ifndef CTIL_N
#define CTIL_N(x) x
#endif

#if defined(CTIL_DOS_H) || defined(CTIL_NO_BLOBCACHE)

static inline void host_blobcache_set_dir(const char *dir)
{
	(void)dir;
}

int32_t CTIL_N(host_blobcache_get)(uint64_t key_lo, uint64_t key_hi, uint8_t *dst, uint32_t cap)
{
	(void)key_lo;
	(void)key_hi;
	(void)dst;
	(void)cap;
	return 0;
}

int32_t CTIL_N(host_blobcache_put)(uint64_t key_lo, uint64_t key_hi, const uint8_t *src, uint32_t len)
{
	(void)key_lo;
	(void)key_hi;
	(void)src;
	(void)len;
	return 0;
}

#else /* Win32 + POSIX */

#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <errno.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

#define BLOBCACHE_MAGIC      0x43425358u /* "XSBC" little-endian */
#define BLOBCACHE_VERSION    1u
#define BLOBCACHE_HDR_BYTES  24u
#define BLOBCACHE_MAX_LEN    0x7FFFFFFFu
#define BLOBCACHE_PATH_CAP   1024u
#define BLOBCACHE_FNV_BASIS  0xcbf29ce484222325ULL
#define BLOBCACHE_FNV_PRIME  0x100000001b3ULL

static int blobcache_override_set = 0;
static char blobcache_override_dir[BLOBCACHE_PATH_CAP];

static inline uint64_t blobcache_fnv1a(uint64_t h, const uint8_t *data, size_t n)
{
	size_t i;
	for (i = 0; i < n; i++)
		h = (h ^ (uint64_t)data[i]) * BLOBCACHE_FNV_PRIME;
	return h;
}

static inline void blobcache_put_u32(uint8_t *p, uint32_t v)
{
	p[0] = (uint8_t)(v & 0xFFu);
	p[1] = (uint8_t)((v >> 8) & 0xFFu);
	p[2] = (uint8_t)((v >> 16) & 0xFFu);
	p[3] = (uint8_t)((v >> 24) & 0xFFu);
}

static inline uint32_t blobcache_get_u32(const uint8_t *p)
{
	return (uint32_t)p[0]
	     | ((uint32_t)p[1] << 8)
	     | ((uint32_t)p[2] << 16)
	     | ((uint32_t)p[3] << 24);
}

static inline void blobcache_put_u64(uint8_t *p, uint64_t v)
{
	blobcache_put_u32(p, (uint32_t)(v & 0xFFFFFFFFULL));
	blobcache_put_u32(p + 4, (uint32_t)(v >> 32));
}

static inline uint64_t blobcache_get_u64(const uint8_t *p)
{
	return (uint64_t)blobcache_get_u32(p)
	     | ((uint64_t)blobcache_get_u32(p + 4) << 32);
}

static inline int blobcache_is_disabled_str(const char *s)
{
	if (!s || !s[0])
		return 1;
	if (strcmp(s, "0") == 0)
		return 1;
	if (strcmp(s, "off") == 0 || strcmp(s, "OFF") == 0 || strcmp(s, "Off") == 0)
		return 1;
	if (strcmp(s, "false") == 0 || strcmp(s, "FALSE") == 0)
		return 1;
	if (strcmp(s, "none") == 0 || strcmp(s, "NONE") == 0)
		return 1;
	return 0;
}

static inline void host_blobcache_set_dir(const char *dir)
{
	if (!dir) {
		blobcache_override_set = 1;
		blobcache_override_dir[0] = '\0';
		return;
	}
	blobcache_override_set = 1;
	snprintf(blobcache_override_dir, sizeof blobcache_override_dir, "%s", dir);
}

static inline int blobcache_resolve_dir(char *out, size_t cap)
{
	int n;

	if (blobcache_override_set) {
		if (blobcache_is_disabled_str(blobcache_override_dir))
			return 0;
		n = snprintf(out, cap, "%s", blobcache_override_dir);
		return n > 0 && (size_t)n < cap;
	}

	n = snprintf(out, cap, "kit-fs/shader-cache");
	return n > 0 && (size_t)n < cap;
}

static inline int blobcache_is_dir(const char *path)
{
#ifdef _WIN32
	DWORD a = GetFileAttributesA(path);
	return a != INVALID_FILE_ATTRIBUTES && (a & FILE_ATTRIBUTE_DIRECTORY) != 0;
#else
	struct stat st;
	return stat(path, &st) == 0 && S_ISDIR(st.st_mode);
#endif
}

static inline int blobcache_mkdir_one(const char *path)
{
#ifdef _WIN32
	if (CreateDirectoryA(path, NULL))
		return 0;
	return GetLastError() == ERROR_ALREADY_EXISTS && blobcache_is_dir(path) ? 0 : -1;
#else
	if (mkdir(path, 0755) == 0)
		return 0;
	return errno == EEXIST && blobcache_is_dir(path) ? 0 : -1;
#endif
}

static inline int blobcache_mkdirs(const char *path)
{
	char copy[BLOBCACHE_PATH_CAP];
	char *p;
	int n = snprintf(copy, sizeof copy, "%s", path);
	if (n <= 0 || (size_t)n >= sizeof copy)
		return -1;
	for (p = copy; *p; p++) {
		if (*p != '/' && *p != '\\')
			continue;
		if (p == copy)
			continue;
#ifdef _WIN32
		if (p == copy + 2 && copy[1] == ':')
			continue;
#endif
		*p = '\0';
		if (blobcache_mkdir_one(copy) != 0)
			return -1;
		*p = '/';
	}
	if (copy[0] && blobcache_mkdir_one(copy) != 0)
		return -1;
	return 0;
}

static inline int blobcache_format_path(char *out, size_t cap, const char *dir,
                                        uint64_t key_lo, uint64_t key_hi, const char *suffix)
{
	size_t dlen = strlen(dir);
	int need_sep = dlen > 0 && dir[dlen - 1] != '/' && dir[dlen - 1] != '\\';
	int n = snprintf(out, cap, "%s%s%016llx_%016llx%s",
	                 dir, need_sep ? "/" : "",
	                 (unsigned long long)key_hi, (unsigned long long)key_lo,
	                 suffix);
	return n > 0 && (size_t)n < cap;
}

int32_t CTIL_N(host_blobcache_get)(uint64_t key_lo, uint64_t key_hi, uint8_t *dst, uint32_t cap)
{
	char dir[BLOBCACHE_PATH_CAP];
	char path[BLOBCACHE_PATH_CAP];
	uint8_t hdr[BLOBCACHE_HDR_BYTES];
	FILE *f;
	uint32_t magic, version, plen, reserved;
	uint64_t want_crc, got_crc;
	long sz;

	if (!dst || cap == 0)
		return 0;
	if (!blobcache_resolve_dir(dir, sizeof dir))
		return 0;
	if (!blobcache_format_path(path, sizeof path, dir, key_lo, key_hi, ".bin"))
		return 0;

	f = fopen(path, "rb");
	if (!f)
		return 0;
	if (fseek(f, 0, SEEK_END) != 0 || (sz = ftell(f)) < (long)BLOBCACHE_HDR_BYTES ||
	    fseek(f, 0, SEEK_SET) != 0) {
		fclose(f);
		return 0;
	}
	if (fread(hdr, 1, BLOBCACHE_HDR_BYTES, f) != BLOBCACHE_HDR_BYTES) {
		fclose(f);
		return 0;
	}

	magic    = blobcache_get_u32(hdr + 0);
	version  = blobcache_get_u32(hdr + 4);
	plen     = blobcache_get_u32(hdr + 8);
	reserved = blobcache_get_u32(hdr + 12);
	want_crc = blobcache_get_u64(hdr + 16);

	if (magic != BLOBCACHE_MAGIC || version != BLOBCACHE_VERSION || reserved != 0 ||
	    plen == 0 || plen > BLOBCACHE_MAX_LEN || plen > cap ||
	    (uint64_t)sz != (uint64_t)BLOBCACHE_HDR_BYTES + (uint64_t)plen) {
		fclose(f);
		return 0;
	}

	if (fread(dst, 1, (size_t)plen, f) != (size_t)plen) {
		fclose(f);
		return 0;
	}
	fclose(f);

	got_crc = blobcache_fnv1a(BLOBCACHE_FNV_BASIS, hdr, 16);
	got_crc = blobcache_fnv1a(got_crc, dst, (size_t)plen);
	if (got_crc != want_crc)
		return 0;

	return (int32_t)plen;
}

int32_t CTIL_N(host_blobcache_put)(uint64_t key_lo, uint64_t key_hi, const uint8_t *src, uint32_t len)
{
	char dir[BLOBCACHE_PATH_CAP];
	char path[BLOBCACHE_PATH_CAP];
	char tmp[BLOBCACHE_PATH_CAP];
	uint8_t hdr[BLOBCACHE_HDR_BYTES];
	uint64_t crc;
	FILE *f;

	if (!src || len == 0 || len > BLOBCACHE_MAX_LEN)
		return 0;
	if (!blobcache_resolve_dir(dir, sizeof dir))
		return 0;
	if (blobcache_mkdirs(dir) != 0)
		return 0;
	if (!blobcache_format_path(path, sizeof path, dir, key_lo, key_hi, ".bin"))
		return 0;
	if (!blobcache_format_path(tmp, sizeof tmp, dir, key_lo, key_hi, ".bin.tmp"))
		return 0;

	blobcache_put_u32(hdr + 0, BLOBCACHE_MAGIC);
	blobcache_put_u32(hdr + 4, BLOBCACHE_VERSION);
	blobcache_put_u32(hdr + 8, len);
	blobcache_put_u32(hdr + 12, 0u);
	crc = blobcache_fnv1a(BLOBCACHE_FNV_BASIS, hdr, 16);
	crc = blobcache_fnv1a(crc, src, (size_t)len);
	blobcache_put_u64(hdr + 16, crc);

	f = fopen(tmp, "wb");
	if (!f)
		return 0;
	{
		int ok = (fwrite(hdr, 1, BLOBCACHE_HDR_BYTES, f) == BLOBCACHE_HDR_BYTES &&
		          fwrite(src, 1, (size_t)len, f) == (size_t)len &&
		          fflush(f) == 0);
		if (fclose(f) != 0)
			ok = 0;
		if (!ok) {
			remove(tmp);
			return 0;
		}
	}

#ifdef _WIN32
	if (!MoveFileExA(tmp, path, MOVEFILE_REPLACE_EXISTING)) {
		DeleteFileA(tmp);
		return 0;
	}
#else
	if (rename(tmp, path) != 0) {
		unlink(tmp);
		return 0;
	}
#endif
	return 1;
}

#endif /* CTIL_DOS_H || CTIL_NO_BLOBCACHE */

#endif /* CTIL_COMMON_BLOBCACHE_H */
