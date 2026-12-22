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
 * Cache directory resolution (zero getenv() calls; CLAUDE.md, "No getenv"):
 *   1. Programmatic override via host_blobcache_set_dir(dir) (for tests/embedding;
 *      NULL, "", "0", "off", "false", or "none" disables).
 *   2. When setting.h (CTIL_SETTING_H) is active:
 *      - SHADER_CACHE setting (--shader-cache DIR; "0"/"off"/"false"/"none" disables).
 *      - Otherwise <FS_ROOT>/shader-cache when FS_ROOT (--fs-root DIR, or
 *        --deterministic's temporary root) is set.
 *   3. Default: <CTIL_NAME>-fs/shader-cache ("kit-fs/shader-cache").
 *
 * A blob of host_blobcache_kit_put lies in a folder of its KIT, <dir>/<kit_hex>/: what one build of the kit made and
 * no other can use. The kits' folders are the subfolders of <dir> named by 16 hex digits that have a file "used",
 * which is written each time a kit starts to use its folder. When a kit makes its folder, the least recently used ones go until
 * BLOBCACHE_KITS are left, said once on stderr. What goes is the blobs in them, by name, and a folder that is then
 * empty: no other file, no link, and nothing beside those folders. host_blobcache_put's blobs, kit 0, lie in <dir>.
 *
 * Atomic writes write to <dir>/<key_hi_hex>_<key_lo_hex>.<pid>.<tid>.bin.tmp
 * and atomically replace <dir>/<key_hi_hex>_<key_lo_hex>.bin.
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

static inline void host_blobcache_clear_override(void)
{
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

int32_t CTIL_N(host_blobcache_kit_get)(uint64_t kit, uint64_t key_lo, uint64_t key_hi, uint8_t *dst, uint32_t cap)
{
	(void)kit;
	return CTIL_N(host_blobcache_get)(key_lo, key_hi, dst, cap);
}

int32_t CTIL_N(host_blobcache_kit_put)(uint64_t kit, uint64_t key_lo, uint64_t key_hi, const uint8_t *src, uint32_t len)
{
	(void)kit;
	return CTIL_N(host_blobcache_put)(key_lo, key_hi, src, len);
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
#include <dirent.h>
#include <errno.h>
#include <pthread.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

#define BLOBCACHE_MAGIC      0x43425358u /* "XSBC" little-endian */
#define BLOBCACHE_VERSION    1u
#define BLOBCACHE_HDR_BYTES  24u
#define BLOBCACHE_MAX_LEN    0x7FFFFFFFu
#define BLOBCACHE_PATH_CAP   1024u
#define BLOBCACHE_KITS       3u /* two kits side by side and an update of one */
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
	if (strcmp(s, "false") == 0 || strcmp(s, "FALSE") == 0 || strcmp(s, "False") == 0)
		return 1;
	if (strcmp(s, "none") == 0 || strcmp(s, "NONE") == 0 || strcmp(s, "None") == 0)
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

static inline void host_blobcache_clear_override(void)
{
	blobcache_override_set = 0;
	blobcache_override_dir[0] = '\0';
}

static inline int blobcache_resolve_dir(char *out, size_t cap)
{
	int n;
#ifdef CTIL_SETTING_H
	const char *cfg;
	const char *root;
#endif

	if (blobcache_override_set) {
		if (blobcache_is_disabled_str(blobcache_override_dir))
			return 0;
		n = snprintf(out, cap, "%s", blobcache_override_dir);
		return n > 0 && (size_t)n < cap;
	}

#ifdef CTIL_SETTING_H
	cfg = CTIL_N(setting)("SHADER_CACHE");
	if (cfg) {
		if (blobcache_is_disabled_str(cfg))
			return 0;
		n = snprintf(out, cap, "%s", cfg);
		return n > 0 && (size_t)n < cap;
	}
	root = CTIL_N(setting)("FS_ROOT");
	if (root && root[0]) {
		size_t rlen = strlen(root);
		int need_sep = root[rlen - 1] != '/' && root[rlen - 1] != '\\';
		n = snprintf(out, cap, "%s%sshader-cache", root, need_sep ? "/" : "");
		return n > 0 && (size_t)n < cap;
	}
#endif

#ifdef CTIL_NAME
	n = snprintf(out, cap, "%s-fs/shader-cache", CTIL_NAME);
#else
	n = snprintf(out, cap, "kit-fs/shader-cache");
#endif
	return n > 0 && (size_t)n < cap;
}

static inline uint64_t blobcache_pid_u64(void)
{
#ifdef _WIN32
	return (uint64_t)GetCurrentProcessId();
#else
	return (uint64_t)(unsigned long)getpid();
#endif
}

static inline uint64_t blobcache_tid_u64(void)
{
#ifdef _WIN32
	return (uint64_t)GetCurrentThreadId();
#else
	pthread_t self = pthread_self();
	return blobcache_fnv1a(BLOBCACHE_FNV_BASIS, (const uint8_t *)&self, sizeof self);
#endif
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

/* 1 when S starts with N lower case hex digits */
static inline int blobcache_hex(const char *s, int n)
{
	int i;
	for (i = 0; i < n; i++)
		if (!((s[i] >= '0' && s[i] <= '9') || (s[i] >= 'a' && s[i] <= 'f')))
			return 0;
	return 1;
}

/* 1 when NAME is one this cache gives a file in a kit's folder: a blob, a blob being written, "used" */
static inline int blobcache_own_file(const char *name)
{
	size_t n = strlen(name);
	if (strcmp(name, "used") == 0)
		return 1;
	if (n < 37 || !blobcache_hex(name, 16) || name[16] != '_' || !blobcache_hex(name + 17, 16) || name[33] != '.')
		return 0;
	return strcmp(name + 33, ".bin") == 0 || strcmp(name + n - 8, ".bin.tmp") == 0;
}

/* FN of each folder (DIRS 1) or each file (DIRS 0) in DIR, no link among them, with when it was written */
static inline void blobcache_each(const char *dir, int dirs, void (*fn)(void *, const char *, const char *, uint64_t),
                                  void *arg)
{
	char path[BLOBCACHE_PATH_CAP + 260];
#ifdef _WIN32
	WIN32_FIND_DATAA e;
	HANDLE h;
	if (snprintf(path, sizeof path, "%s/*", dir) >= (int)sizeof path)
		return;
	h = FindFirstFileA(path, &e);
	if (h == INVALID_HANDLE_VALUE)
		return;
	do {
		int is_dir = (e.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) != 0;
		if (is_dir != dirs || (e.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT) || e.cFileName[0] == '.')
			continue;
		if (snprintf(path, sizeof path, "%s/%s", dir, e.cFileName) < (int)sizeof path)
			fn(arg, path, e.cFileName, ((uint64_t)e.ftLastWriteTime.dwHighDateTime << 32) | e.ftLastWriteTime.dwLowDateTime);
	} while (FindNextFileA(h, &e));
	FindClose(h);
#else
	struct dirent *e;
	struct stat st;
	DIR *d = opendir(dir);
	if (!d)
		return;
	while ((e = readdir(d)) != NULL) {
		if (e->d_name[0] == '.' || snprintf(path, sizeof path, "%s/%s", dir, e->d_name) >= (int)sizeof path)
			continue;
		if (lstat(path, &st) == 0 && (dirs ? S_ISDIR(st.st_mode) : S_ISREG(st.st_mode)))
			fn(arg, path, e->d_name, (uint64_t)st.st_mtime);
	}
	closedir(d);
#endif
}

static inline void blobcache_used_when(void *arg, const char *path, const char *name, uint64_t when)
{
	(void)path;
	if (strcmp(name, "used") == 0)
		*(uint64_t *)arg = when;
}

static inline void blobcache_remove_own(void *arg, const char *path, const char *name, uint64_t when)
{
	(void)when;
	if (blobcache_own_file(name) && remove(path) == 0 && strcmp(name, "used") != 0)
		++*(uint32_t *)arg;
}

/* the kits' folders seen, those with a "used": how many, and the least recently used one but KEEP's */
typedef struct {
	const char *keep;
	uint32_t n;
	uint64_t when;
	char oldest[BLOBCACHE_PATH_CAP + 260];
} blobcache_kits;

static inline void blobcache_see_kit(void *arg, const char *path, const char *name, uint64_t when)
{
	blobcache_kits *k = (blobcache_kits *)arg;
	if (strlen(name) != 16 || !blobcache_hex(name, 16))
		return;
	when = 0;
	blobcache_each(path, 0, blobcache_used_when, &when);
	if (when == 0)
		return;
	k->n++;
	if (strcmp(name, k->keep) == 0)
		return;
	if (!k->oldest[0] || when < k->when) {
		k->when = when;
		snprintf(k->oldest, sizeof k->oldest, "%s", path);
	}
}

/* the least recently used kits' folders in DIR removed until BLOBCACHE_KITS are left, KEEP among them */
static inline void blobcache_drop_kits(const char *dir, const char *keep)
{
	uint32_t blobs = 0, folders = 0, turn;
	for (turn = 0; turn < 64u; turn++) {
		blobcache_kits k = {0};
		k.keep = keep;
		blobcache_each(dir, 1, blobcache_see_kit, &k);
		if (k.n <= BLOBCACHE_KITS || !k.oldest[0])
			break;
		blobcache_each(k.oldest, 0, blobcache_remove_own, &blobs);
		/* a folder with a file that is not this cache's stays, and without its "used" it is no kit's any more */
#ifdef _WIN32
		folders += RemoveDirectoryA(k.oldest) != 0;
#else
		folders += rmdir(k.oldest) == 0;
#endif
	}
	if (folders || blobs)
		fprintf(stderr, "%s: shader cache: %u files of %u older kits removed from %s\n",
#ifdef CTIL_NAME
			CTIL_NAME,
#else
			"kit",
#endif
			(unsigned)blobs, (unsigned)folders, dir);
}

/* DIR, the cache's folder, made KIT's in it (0: as it is). The first use of a kit's folder in this process writes
 * its "used"; MAKE: the folder is made when it is not there, and older ones go */
static inline int blobcache_kit_dir(char *dir, size_t cap, uint64_t kit, int make)
{
	static uint64_t begun;
	char root[BLOBCACHE_PATH_CAP], path[BLOBCACHE_PATH_CAP], name[17];
	size_t n = strlen(dir);
	int made;
	FILE *f;

	if (kit == 0)
		return !make || blobcache_mkdirs(dir) == 0;
	snprintf(root, sizeof root, "%s", dir);
	snprintf(name, sizeof name, "%016llx", (unsigned long long)kit);
	if (snprintf(dir + n, cap - n, "%s%s", n && dir[n - 1] != '/' && dir[n - 1] != '\\' ? "/" : "", name) >= (int)(cap - n))
		return 0;
	made = !blobcache_is_dir(dir);
	if (made && (!make || blobcache_mkdirs(dir) != 0))
		return 0;
	if (!made && begun == kit)
		return 1;
	begun = kit;
	if (snprintf(path, sizeof path, "%s/used", dir) < (int)sizeof path && (f = fopen(path, "wb")) != NULL) {
		fputc('\n', f);
		fclose(f);
	}
	if (made)
		blobcache_drop_kits(root, name);
	return 1;
}

int32_t CTIL_N(host_blobcache_kit_get)(uint64_t kit, uint64_t key_lo, uint64_t key_hi, uint8_t *dst, uint32_t cap)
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
	if (!blobcache_resolve_dir(dir, sizeof dir) || !blobcache_kit_dir(dir, sizeof dir, kit, 0))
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

int32_t CTIL_N(host_blobcache_kit_put)(uint64_t kit, uint64_t key_lo, uint64_t key_hi, const uint8_t *src, uint32_t len)
{
	char dir[BLOBCACHE_PATH_CAP];
	char path[BLOBCACHE_PATH_CAP];
	char tmp[BLOBCACHE_PATH_CAP];
	char tmp_suffix[64];
	uint8_t hdr[BLOBCACHE_HDR_BYTES];
	uint64_t crc;
	FILE *f;
	int sn;

	if (!src || len == 0 || len > BLOBCACHE_MAX_LEN)
		return 0;
	if (!blobcache_resolve_dir(dir, sizeof dir) || !blobcache_kit_dir(dir, sizeof dir, kit, 1))
		return 0;
	if (!blobcache_format_path(path, sizeof path, dir, key_lo, key_hi, ".bin"))
		return 0;
	sn = snprintf(tmp_suffix, sizeof tmp_suffix, ".%llu.%016llx.bin.tmp",
	              (unsigned long long)blobcache_pid_u64(),
	              (unsigned long long)blobcache_tid_u64());
	if (sn <= 0 || (size_t)sn >= sizeof tmp_suffix)
		return 0;
	if (!blobcache_format_path(tmp, sizeof tmp, dir, key_lo, key_hi, tmp_suffix))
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

int32_t CTIL_N(host_blobcache_get)(uint64_t key_lo, uint64_t key_hi, uint8_t *dst, uint32_t cap)
{
	return CTIL_N(host_blobcache_kit_get)(0, key_lo, key_hi, dst, cap);
}

int32_t CTIL_N(host_blobcache_put)(uint64_t key_lo, uint64_t key_hi, const uint8_t *src, uint32_t len)
{
	return CTIL_N(host_blobcache_kit_put)(0, key_lo, key_hi, src, len);
}

#endif /* CTIL_DOS_H || CTIL_NO_BLOBCACHE */

#endif /* CTIL_COMMON_BLOBCACHE_H */
