/* filerd.h - the unix resolute's reads of a host file (host_file_read of unix.c: the image, the ROM, the ELF), one
 * form a build (XSPE_FILE_HOST, cmake/switch.cmake).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *   CTIL_FILE_PREAD         pread(2), one call a piece
 *   CTIL_FILE_MMAP          the file mapped at its first read (mmap(2), MAP_PRIVATE); page-aligned spans in
 *                           guest memory are mapped copy-on-write (MAP_PRIVATE | MAP_FIXED) directly from the fd,
 *                           and unaligned heads/tails or fallback spans are copied from the map. A write of the
 *                           file (host_file_write) drops the map, and the next read maps it again
 *   CTIL_FILE_IO_URING_RAW  io_uring by its system calls (uring.h): the pieces of a read as IORING_OP_READ (Linux
 *                           5.6), all submitted by one io_uring_enter, which waits for them
 *
 * A read is a batch of pieces: each a span of guest memory and the bytes of the file at its offset, the pieces
 * next to each other in the file (one piece, or one a page where guest memory is mapped page by page).
 * filerd_batch(h, fd, piece, count) -> the bytes read from the first piece on, up to the first piece that the file
 * ended in; -1 when the host refuses a read. A map or a ring that the host refuses is said once, and each read then
 * fails: the build chose the form, and a run never changes it. */
#ifndef CTIL_FILERD_H
#define CTIL_FILERD_H

#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <sys/types.h>
#include <unistd.h>

#define FILERD_BATCH 64u /* the most pieces of a batch */

struct filerd_piece {
	uint8_t *dst;
	uint64_t off;
	uint32_t len;
};

/* guest memory whose writes are watched (page_watch.h): a system call that writes there fails where a store would fault, so it
 * stands between FILERD_LET and FILERD_DONE of a FILERD_CALL. FILERD_MAPPED: other memory is mapped there now */
#ifndef FILERD_LET
struct filerd_call { uint8_t *dst; };
#define FILERD_CALL struct filerd_call
#define FILERD_LET(call, at, len) ((void)((call)->dst = (at)))
#define FILERD_DONE(call) ((void)(call))
#define FILERD_MAPPED(dst, len) ((void)0)
#endif

#define FILERD_HERE (-1) /* a read's offset: where the file stands */

/* pread(2), or read(2) with FILERD_HERE, made again when a signal ends it */
static inline ssize_t filerd_read(int fd, uint8_t *dst, size_t len, int64_t off)
{
	FILERD_CALL call;
	ssize_t k;
	FILERD_LET(&call, dst, len);
	do
		k = off == FILERD_HERE ? read(fd, dst, len) : pread(fd, dst, len, (off_t)off);
	while (k < 0 && errno == EINTR);
	FILERD_DONE(&call);
	return k;
}

#if defined(CTIL_FILE_MMAP)
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>

#include <pthread.h>

#ifndef FILERD_COW_OK
#define FILERD_COW_OK(dst, len) 1
#endif

static pthread_rwlock_t fr_map_lock = PTHREAD_RWLOCK_INITIALIZER;
static uint8_t *fr_map[HOST_FILE_MAX]; /* the map of each handle, NULL when none */
static uint64_t fr_len[HOST_FILE_MAX]; /* its length: the file's size at its map */
static int fr_said;

static size_t fr_pagesz(void)
{
	static size_t ps;
	if (!ps) {
		long v = sysconf(_SC_PAGESIZE);
		ps = v > 0 ? (size_t)v : 4096u;
	}
	return ps;
}

static void filerd_forget(uint32_t h)
{
	if (h < HOST_FILE_MAX) {
		pthread_rwlock_wrlock(&fr_map_lock);
		if (fr_map[h]) {
			munmap(fr_map[h], (size_t)fr_len[h]);
			fr_map[h] = NULL;
			fr_len[h] = 0;
		}
		pthread_rwlock_unlock(&fr_map_lock);
	}
}

static int64_t filerd_batch(uint32_t h, int fd, const struct filerd_piece *p, unsigned count)
{
	uint64_t done = 0;
	pthread_rwlock_rdlock(&fr_map_lock);
	if (!fr_map[h]) {
		pthread_rwlock_unlock(&fr_map_lock);
		pthread_rwlock_wrlock(&fr_map_lock);
		if (!fr_map[h]) {
			struct stat st;
			void *m;
			if (fstat(fd, &st) != 0) {
				pthread_rwlock_unlock(&fr_map_lock);
				return -1;
			}
			if (st.st_size == 0) {
				pthread_rwlock_unlock(&fr_map_lock);
				return 0;
			}
			m = (uint64_t)st.st_size > (uint64_t)SIZE_MAX
			        ? MAP_FAILED
			        : mmap(NULL, (size_t)st.st_size, PROT_READ, MAP_PRIVATE, fd, 0);
			if (m == MAP_FAILED) {
				if (!fr_said++)
					fprintf(stderr, "file: XSPE_FILE_HOST is mmap, and the host refuses to map a file of %lld bytes "
					                "(errno %d): its reads fail\n", (long long)st.st_size, errno);
				pthread_rwlock_unlock(&fr_map_lock);
				return -1;
			}
			fr_map[h] = m;
			fr_len[h] = (uint64_t)st.st_size;
		}
		pthread_rwlock_unlock(&fr_map_lock);
		pthread_rwlock_rdlock(&fr_map_lock);
		if (!fr_map[h]) {
			pthread_rwlock_unlock(&fr_map_lock);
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
			size_t ps = fr_pagesz(), mask = ps - 1u;
			size_t head = (ps - ((uintptr_t)dst & mask)) & mask;
			if ((((uintptr_t)dst ^ (size_t)off) & mask) == 0 && rem >= (uint64_t)head + ps &&
			    FILERD_COW_OK(dst + head, (rem - head) & ~(uint64_t)mask)) {
				if (head > 0) {
					memcpy(dst, fr_map[h] + off, head);
					dst += head;
					off += head;
					rem -= head;
				}
				{
					uint64_t full = rem & ~(uint64_t)mask;
					if (mmap(dst, (size_t)full, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_FIXED, fd,
					         (off_t)off) != MAP_FAILED) {
						FILERD_MAPPED(dst, full);
						dst += full;
						off += full;
						rem -= full;
					}
				}
			}
			if (rem > 0)
				memcpy(dst, fr_map[h] + off, (size_t)rem);
		}
		done += n;
		if (n < p[i].len)
			break;
	}
	pthread_rwlock_unlock(&fr_map_lock);
	return (int64_t)done;
}

#elif defined(CTIL_FILE_IO_URING_RAW)
#include <pthread.h>
#include "uring.h"

static pthread_mutex_t fr_ring_lock = PTHREAD_MUTEX_INITIALIZER;
static struct uring fr_ring;
static int fr_state; /* 0: no ring yet, 1: the ring, -1: the kernel refused it */

static void filerd_forget(uint32_t h) { (void)h; }

static int64_t filerd_batch(uint32_t h, int fd, const struct filerd_piece *p, unsigned count)
{
	int32_t res[FILERD_BATCH];
	FILERD_CALL call[FILERD_BATCH];
	unsigned queued = 0, seen = 0;
	int refused = 0;
	uint64_t done = 0;
	(void)h;
	if (count == 0)
		return 0;
	if (count == 1) {
		ssize_t k = filerd_read(fd, p[0].dst, p[0].len, (int64_t)p[0].off);
		return k < 0 ? -1 : (int64_t)k;
	}
	pthread_mutex_lock(&fr_ring_lock);
	if (fr_state == 0) {
		int r = uring_open(&fr_ring, FILERD_BATCH);
		fr_state = r == 0 ? 1 : -1;
		if (r != 0)
			fprintf(stderr, "file: XSPE_FILE_HOST is io_uring, and this kernel refuses io_uring (%d): the "
			                "image's reads fail\n", r);
	}
	if (fr_state != 1) {
		pthread_mutex_unlock(&fr_ring_lock);
		return -1;
	}
	if (count > FILERD_BATCH)
		count = FILERD_BATCH;
	for (unsigned i = 0; i < count; i++) {
		struct io_uring_sqe *e = uring_sqe(&fr_ring);
		if (!e)
			break;
		e->opcode = IORING_OP_READ;
		e->fd = fd;
		e->addr = (uint64_t)(uintptr_t)p[i].dst;
		e->len = p[i].len;
		e->off = p[i].off;
		e->user_data = i;
		FILERD_LET(&call[i], p[i].dst, p[i].len);
		res[i] = 0;
		queued++;
	}
	/* a signal can end the wait early: wait again for the rest */
	for (unsigned want = queued; seen < queued; want = queued - seen) {
		int r = uring_submit(&fr_ring, want);
		refused = r < 0 && r != -EINTR;
		if (refused)
			break;
		URING_EACH_CQE(&fr_ring, data, rv, {
			if (data < FILERD_BATCH)
				res[data] = rv;
			seen++;
		});
	}
	pthread_mutex_unlock(&fr_ring_lock);
	for (unsigned i = 0; i < queued; i++)
		FILERD_DONE(&call[i]);
	if (refused)
		return -1;
	for (unsigned i = 0; i < queued; i++) {
		if (res[i] < 0)
			return done > 0 ? (int64_t)done : -1;
		done += (uint32_t)res[i];
		if ((uint32_t)res[i] < p[i].len)
			break;
	}
	return (int64_t)done;
}

#else /* pread */

static void filerd_forget(uint32_t h) { (void)h; }

static int64_t filerd_batch(uint32_t h, int fd, const struct filerd_piece *p, unsigned count)
{
	uint64_t done = 0;
	(void)h;
	for (unsigned i = 0; i < count; i++) {
		ssize_t k = filerd_read(fd, p[i].dst, p[i].len, (int64_t)p[i].off);
		if (k < 0)
			return -1;
		done += (uint64_t)k;
		if ((uint32_t)k < p[i].len)
			break;
	}
	return (int64_t)done;
}
#endif

#endif
