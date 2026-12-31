/* filerd.h - the win32 resolute's reads of a host file (host_file_read of win32.c: the image, the ROM, the ELF),
 * one form a build (XSPE_FILE_HOST, cmake/switch.cmake). The unix resolute's filerd.h has the same interface.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *   CTIL_FILE_PREAD  ReadFile at an offset (an OVERLAPPED with no event, on a handle that is not overlapped: the
 *                    call returns with the bytes), one call a piece
 *   CTIL_FILE_MMAP   the file mapped at its first read (CreateFileMapping, MapViewOfFile); 64 KiB aligned spans in
 *                    placeholder-backed guest memory are mapped copy-on-write (MapViewOfFile3, PAGE_WRITECOPY),
 *                    and unaligned heads/tails or fallback spans are copied from the map. A write of the file
 *                    drops the map, and the next read maps it again
 *   CTIL_FILE_IOCP   the image opened FILE_FLAG_OVERLAPPED and read with per-thread manual-reset events:
 *                    single-piece reads complete synchronously when cached or wait on their own event, and
 *                    multi-piece batches issue all pieces concurrently via ReadFile then collect each via
 *                    GetOverlappedResult. Thread-safe across concurrent readers on the same HANDLE. A file
 *                    that the kit made (host_file_create) is not overlapped, and is read as in pread
 *
 * The pieces of a read are next to each other in the file. filerd_batch(h, fh, piece, count) -> the bytes read
 * from the first piece on, up to the first piece that the file ended in; -1 when the host refuses a read. A map or
 * a port that the host refuses is said once, and each read then fails. UNVERIFIED: built with mingw-w64 alone; no
 * run on Windows. */
#ifndef CTIL_FILERD_H
#define CTIL_FILERD_H

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define FILERD_BATCH 64u /* the most pieces of a batch */

struct filerd_piece {
	uint8_t *dst;
	uint64_t off;
	uint32_t len;
};

/* one piece by ReadFile at its offset, on a handle that is not overlapped -> its bytes, -1 */
static int64_t fr_read_at(HANDLE fh, const struct filerd_piece *p)
{
	OVERLAPPED ov;
	DWORD got = 0;
	memset(&ov, 0, sizeof ov);
	ov.Offset = (DWORD)(p->off & 0xFFFFFFFFu);
	ov.OffsetHigh = (DWORD)(p->off >> 32);
	if (!ReadFile(fh, p->dst, p->len, &got, &ov))
		return GetLastError() == ERROR_HANDLE_EOF ? 0 : -1;
	return (int64_t)got;
}

static int64_t fr_read_each(HANDLE fh, const struct filerd_piece *p, unsigned count)
{
	uint64_t done = 0;
	for (unsigned i = 0; i < count; i++) {
		int64_t k = fr_read_at(fh, &p[i]);
		if (k < 0)
			return done > 0 ? (int64_t)done : -1;
		done += (uint64_t)k;
		if ((uint64_t)k < p[i].len)
			break;
	}
	return (int64_t)done;
}

#if defined(CTIL_FILE_MMAP)
#define FILERD_OPEN_FLAGS 0

#ifndef FILERD_COMMIT
#define FILERD_COMMIT(dst, len) ((void)(dst), (void)(len))
#endif
#ifndef FILERD_COW_IN_ARENA
#define FILERD_COW_IN_ARENA(dst, len) 0
#endif
#ifndef FILERD_MAP_COW_CHUNK
#define FILERD_MAP_COW_CHUNK(sec, dst, off) 0
#endif

static SRWLOCK fr_map_lock = SRWLOCK_INIT;
static HANDLE fr_mapping[HOST_FILE_MAX];
static uint8_t *fr_map[HOST_FILE_MAX];
static uint64_t fr_len[HOST_FILE_MAX];
static int fr_said;

static int filerd_opened(uint32_t h, HANDLE fh)
{
	(void)h;
	(void)fh;
	return 0;
}

static void filerd_forget(uint32_t h)
{
	if (h < HOST_FILE_MAX) {
		AcquireSRWLockExclusive(&fr_map_lock);
		if (fr_map[h]) {
			UnmapViewOfFile(fr_map[h]);
			CloseHandle(fr_mapping[h]);
			fr_map[h] = NULL;
			fr_mapping[h] = NULL;
			fr_len[h] = 0;
		}
		ReleaseSRWLockExclusive(&fr_map_lock);
	}
}

static int64_t filerd_batch(uint32_t h, HANDLE fh, const struct filerd_piece *p, unsigned count)
{
	uint64_t done = 0;
	AcquireSRWLockShared(&fr_map_lock);
	if (!fr_map[h]) {
		ReleaseSRWLockShared(&fr_map_lock);
		AcquireSRWLockExclusive(&fr_map_lock);
		if (!fr_map[h]) {
			LARGE_INTEGER sz;
			if (!GetFileSizeEx(fh, &sz)) {
				ReleaseSRWLockExclusive(&fr_map_lock);
				return -1;
			}
			if (sz.QuadPart == 0) {
				ReleaseSRWLockExclusive(&fr_map_lock);
				return 0; /* a mapping of 0 bytes is refused */
			}
			fr_mapping[h] = (uint64_t)sz.QuadPart > (uint64_t)SIZE_MAX
			                    ? NULL
			                    : CreateFileMappingW(fh, NULL, PAGE_READONLY, 0, 0, NULL);
			fr_map[h] = fr_mapping[h] ? (uint8_t *)MapViewOfFile(fr_mapping[h], FILE_MAP_READ, 0, 0, 0) : NULL;
			if (!fr_map[h]) {
				if (!fr_said++)
					fprintf(stderr, "file: XSPE_FILE_HOST is mmap, and Windows refuses to map a file of %lld bytes "
					                "(error %lu): its reads fail\n", (long long)sz.QuadPart, (unsigned long)GetLastError());
				if (fr_mapping[h])
					CloseHandle(fr_mapping[h]);
				fr_mapping[h] = NULL;
				ReleaseSRWLockExclusive(&fr_map_lock);
				return -1;
			}
			fr_len[h] = (uint64_t)sz.QuadPart;
		}
		ReleaseSRWLockExclusive(&fr_map_lock);
		AcquireSRWLockShared(&fr_map_lock);
		if (!fr_map[h]) {
			ReleaseSRWLockShared(&fr_map_lock);
			return -1;
		}
	}
	for (unsigned i = 0; i < count; i++) {
		uint64_t n = p[i].off >= fr_len[h] ? 0 : fr_len[h] - p[i].off;
		if (n > p[i].len)
			n = p[i].len;
		if (n > 0) {
			uint8_t *dst = p[i].dst;
			uint64_t off = p[i].off, rem = n;
			size_t gran = 0x10000u, mask = gran - 1u;
			size_t head = (gran - ((uintptr_t)dst & mask)) & mask;
			if ((((uintptr_t)dst ^ (size_t)off) & mask) == 0 && rem >= (uint64_t)head + gran &&
			    FILERD_COW_IN_ARENA(dst + head, (rem - head) & ~(uint64_t)mask)) {
				if (head > 0) {
					FILERD_COMMIT(dst, head);
					memcpy(dst, fr_map[h] + off, head);
					dst += head;
					off += head;
					rem -= head;
				}
				while (rem >= gran) {
					if (!FILERD_MAP_COW_CHUNK(fr_mapping[h], dst, off)) {
						FILERD_COMMIT(dst, gran);
						memcpy(dst, fr_map[h] + off, gran);
					}
					dst += gran;
					off += gran;
					rem -= gran;
				}
			}
			if (rem > 0) {
				FILERD_COMMIT(dst, rem);
				memcpy(dst, fr_map[h] + off, (size_t)rem);
			}
		}
		done += n;
		if (n < p[i].len)
			break;
	}
	ReleaseSRWLockShared(&fr_map_lock);
	return (int64_t)done;
}

#elif defined(CTIL_FILE_IOCP)
#define FILERD_OPEN_FLAGS FILE_FLAG_OVERLAPPED

static uint8_t fr_joined[HOST_FILE_MAX]; /* 1: the handle is opened FILE_FLAG_OVERLAPPED */

struct fr_tls_events {
	HANDLE ev[FILERD_BATCH];
};

static INIT_ONCE fr_fls_once = INIT_ONCE_STATIC_INIT;
static DWORD fr_fls_idx = FLS_OUT_OF_INDEXES;

static VOID WINAPI fr_tls_cleanup(PVOID data)
{
	struct fr_tls_events *e = (struct fr_tls_events *)data;
	if (!e)
		return;
	for (unsigned i = 0; i < FILERD_BATCH; i++) {
		if (e->ev[i])
			CloseHandle(e->ev[i]);
	}
	free(e);
}

static BOOL CALLBACK fr_fls_init(PINIT_ONCE once, PVOID param, PVOID *ctx)
{
	(void)once;
	(void)param;
	(void)ctx;
	fr_fls_idx = FlsAlloc(fr_tls_cleanup);
	return TRUE;
}

static HANDLE fr_thread_event(unsigned slot)
{
	struct fr_tls_events *e;
	InitOnceExecuteOnce(&fr_fls_once, fr_fls_init, NULL, NULL);
	if (fr_fls_idx == FLS_OUT_OF_INDEXES)
		return NULL;
	e = (struct fr_tls_events *)FlsGetValue(fr_fls_idx);
	if (!e) {
		e = (struct fr_tls_events *)calloc(1, sizeof *e);
		if (!e)
			return NULL;
		if (!FlsSetValue(fr_fls_idx, e)) {
			free(e);
			return NULL;
		}
	}
	if (!e->ev[slot])
		e->ev[slot] = CreateEventW(NULL, TRUE, FALSE, NULL);
	return e->ev[slot];
}

static int filerd_opened(uint32_t h, HANDLE fh)
{
	(void)fh;
	if (h < HOST_FILE_MAX)
		fr_joined[h] = 1;
	return 0;
}

static void filerd_forget(uint32_t h)
{
	if (h < HOST_FILE_MAX)
		fr_joined[h] = 0;
}

static int64_t filerd_batch(uint32_t h, HANDLE fh, const struct filerd_piece *p, unsigned count)
{
	OVERLAPPED ov[FILERD_BATCH];
	unsigned issued = 0;
	uint64_t done = 0;
	DWORD refused = 0; /* the error of the first piece that Windows did not take */
	if (!fr_joined[h])
		return fr_read_each(fh, p, count);
	if (count == 0)
		return 0;
	if (count > FILERD_BATCH)
		count = FILERD_BATCH;
	if (count == 1) {
		HANDLE ev = fr_thread_event(0);
		DWORD got = 0;
		if (!ev)
			return -1;
		memset(&ov[0], 0, sizeof ov[0]);
		ov[0].Offset = (DWORD)(p[0].off & 0xFFFFFFFFu);
		ov[0].OffsetHigh = (DWORD)(p[0].off >> 32);
		ov[0].hEvent = ev;
		if (!ReadFile(fh, p[0].dst, p[0].len, NULL, &ov[0])) {
			DWORD err = GetLastError();
			if (err == ERROR_HANDLE_EOF)
				return 0;
			if (err != ERROR_IO_PENDING)
				return -1;
		}
		if (!GetOverlappedResult(fh, &ov[0], &got, TRUE))
			return GetLastError() == ERROR_HANDLE_EOF ? 0 : -1;
		return (int64_t)got;
	}
	/* Multi-piece batch: issue all pieces asynchronously with per-thread events (zero global IOCP contention). */
	for (unsigned i = 0; i < count; i++) {
		HANDLE ev = fr_thread_event(i);
		if (!ev) {
			refused = ERROR_NOT_ENOUGH_MEMORY;
			break;
		}
		memset(&ov[i], 0, sizeof ov[i]);
		ov[i].Offset = (DWORD)(p[i].off & 0xFFFFFFFFu);
		ov[i].OffsetHigh = (DWORD)(p[i].off >> 32);
		ov[i].hEvent = ev;
		if (!ReadFile(fh, p[i].dst, p[i].len, NULL, &ov[i]) && (refused = GetLastError()) != ERROR_IO_PENDING)
			break; /* EOF or refusal: later pieces are not issued */
		refused = 0;
		issued++;
	}
	for (unsigned i = 0; i < issued; i++) {
		DWORD got = 0;
		if (!GetOverlappedResult(fh, &ov[i], &got, TRUE)) {
			DWORD err = GetLastError();
			/* Drain any remaining in-flight overlapped reads before returning so stack ov[] stays valid. */
			for (unsigned j = i + 1; j < issued; j++) {
				DWORD skip = 0;
				GetOverlappedResult(fh, &ov[j], &skip, TRUE);
			}
			if (err == ERROR_HANDLE_EOF)
				break;
			return done > 0 ? (int64_t)done : -1;
		}
		done += got;
		if (got < p[i].len) {
			for (unsigned j = i + 1; j < issued; j++) {
				DWORD skip = 0;
				GetOverlappedResult(fh, &ov[j], &skip, TRUE);
			}
			break;
		}
	}
	if (issued == 0 && refused != 0)
		return refused == ERROR_HANDLE_EOF ? 0 : -1;
	return (int64_t)done;
}

#else /* ReadFile at an offset */
#define FILERD_OPEN_FLAGS 0

static int filerd_opened(uint32_t h, HANDLE fh)
{
	(void)h;
	(void)fh;
	return 0;
}

static void filerd_forget(uint32_t h) { (void)h; }

static int64_t filerd_batch(uint32_t h, HANDLE fh, const struct filerd_piece *p, unsigned count)
{
	(void)h;
	return fr_read_each(fh, p, count);
}
#endif

#endif
