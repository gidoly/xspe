/* filerd_mt.c - multi-threaded concurrent read test for win32/filerd.h and unix/filerd.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Spawns 6 threads concurrently calling filerd_batch (both count == 1 and multi-piece count == 4,
 * plus EOF-crossing reads) on a single shared open file handle and verifies every byte returned.
 */
#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#else
#define _XOPEN_SOURCE 700
#define _DEFAULT_SOURCE
#include <fcntl.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#define FILERD_CALL int
#define FILERD_LET(call, at, len) ((void)(call), (void)(at), (void)(len))
#define FILERD_DONE(call) ((void)(call))
#define FILERD_MAPPED(dst, len) ((void)(dst), (void)(len))
#define FILERD_COW_OK(dst, len) 0
#endif

#define HOST_FILE_MAX 4
#include "filerd.h"

#define FILE_SIZE (256u * 1024u + 137u)
#define NUM_THREADS 6u
#define NUM_ITERS 300u

static uint8_t byte_at(uint64_t off)
{
	return (uint8_t)(off * 7u + (off >> 8) + 1u);
}

static long long differs(const uint8_t *dst, uint64_t off, uint64_t n)
{
	for (uint64_t i = 0; i < n; i++)
		if (dst[i] != byte_at(off + i))
			return (long long)i;
	return -1;
}

struct worker_arg {
	unsigned tid;
#if defined(_WIN32)
	HANDLE fh;
#else
	int fd;
#endif
	int errors;
};

static void run_worker(struct worker_arg *a)
{
	uint8_t *buf = (uint8_t *)malloc(8u * 4096u);
	struct filerd_piece p[4];
	if (!buf) {
		a->errors++;
		return;
	}
	for (unsigned iter = 0; iter < NUM_ITERS; iter++) {
		unsigned kind = (iter + a->tid) % 3u;
		uint64_t seed = (uint64_t)a->tid * 65537u + (uint64_t)iter * 1999u;
		if (kind == 0) {
			/* count == 1 contiguous read */
			uint32_t len = 1024u + (uint32_t)(seed % (16u * 1024u));
			uint64_t off = seed % (FILE_SIZE - len);
			int64_t got;
			memset(buf, 0xA5, len);
			p[0].dst = buf;
			p[0].off = off;
			p[0].len = len;
#if defined(_WIN32)
			got = filerd_batch(0, a->fh, p, 1);
#else
			got = filerd_batch(0, a->fd, p, 1);
#endif
			if (got != (int64_t)len || differs(buf, off, len) != -1) {
				a->errors++;
				break;
			}
		} else if (kind == 1) {
			/* count == 4 scatter multi-piece read */
			uint64_t base = seed % (FILE_SIZE - 4u * 4096u);
			int64_t got;
			memset(buf, 0x5A, 8u * 4096u);
			for (unsigned k = 0; k < 4; k++) {
				p[k].dst = buf + (2u * k) * 4096u;
				p[k].off = base + (uint64_t)k * 4096u;
				p[k].len = 4096u;
			}
#if defined(_WIN32)
			got = filerd_batch(0, a->fh, p, 4);
#else
			got = filerd_batch(0, a->fd, p, 4);
#endif
			if (got != 4 * 4096) {
				a->errors++;
				break;
			}
			for (unsigned k = 0; k < 4; k++) {
				if (differs(buf + (2u * k) * 4096u, base + (uint64_t)k * 4096u, 4096u) != -1) {
					a->errors++;
					break;
				}
			}
			if (a->errors)
				break;
		} else {
			/* EOF-crossing multi-piece read */
			uint64_t tail = 2000u + (seed % 5000u);
			uint64_t off = FILE_SIZE - tail;
			int64_t got;
			memset(buf, 0, 3u * 4096u);
			p[0].dst = buf;
			p[0].off = off;
			p[0].len = 4096u;
			p[1].dst = buf + 4096u;
			p[1].off = off + 4096u;
			p[1].len = 4096u;
#if defined(_WIN32)
			got = filerd_batch(0, a->fh, p, 2);
#else
			got = filerd_batch(0, a->fd, p, 2);
#endif
			if (got != (int64_t)tail || differs(buf, off, tail) != -1) {
				a->errors++;
				break;
			}
		}
#if defined(CTIL_FILE_MMAP)
		if (a->tid == 0 && (iter % 50u) == 25u)
			filerd_forget(0);
#endif
	}
	free(buf);
}

#if defined(_WIN32)
static DWORD WINAPI worker_entry(LPVOID param)
{
	run_worker((struct worker_arg *)param);
	return 0;
}
#else
static void *worker_entry(void *param)
{
	run_worker((struct worker_arg *)param);
	return NULL;
}
#endif

int main(int argc, char **argv)
{
	char path[4096];
	uint8_t *data;
	struct worker_arg args[NUM_THREADS];
	int failed = 0;

	if (argc != 2) {
		fprintf(stderr, "usage: filerd_mt FOLDER\n");
		return 2;
	}
	snprintf(path, sizeof path, "%s/filerd_mt.bin", argv[1]);
	data = (uint8_t *)malloc(FILE_SIZE);
	if (!data)
		return 2;
	for (uint64_t i = 0; i < FILE_SIZE; i++)
		data[i] = byte_at(i);

#if defined(_WIN32)
	{
		HANDLE fw = CreateFileA(path, GENERIC_WRITE, 0, NULL, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, NULL);
		DWORD written = 0;
		if (fw == INVALID_HANDLE_VALUE || !WriteFile(fw, data, FILE_SIZE, &written, NULL) || written != FILE_SIZE) {
			fprintf(stderr, "FAIL: create/write %s (err=%lu)\n", path, (unsigned long)GetLastError());
			free(data);
			return 2;
		}
		CloseHandle(fw);
		free(data);

		HANDLE fh = CreateFileA(path, GENERIC_READ, FILE_SHARE_READ, NULL, OPEN_EXISTING,
		                        FILE_ATTRIBUTE_NORMAL | FILERD_OPEN_FLAGS, NULL);
		if (fh == INVALID_HANDLE_VALUE) {
			fprintf(stderr, "FAIL: reopen %s (err=%lu)\n", path, (unsigned long)GetLastError());
			DeleteFileA(path);
			return 2;
		}
		if (filerd_opened(0, fh) != 0) {
			fprintf(stderr, "FAIL: filerd_opened\n");
			CloseHandle(fh);
			DeleteFileA(path);
			return 1;
		}

		HANDLE th[NUM_THREADS];
		unsigned spawned = 0;
		for (unsigned t = 0; t < NUM_THREADS; t++) {
			args[t].tid = t;
			args[t].fh = fh;
			args[t].errors = 0;
			th[t] = CreateThread(NULL, 0, worker_entry, &args[t], 0, NULL);
			if (!th[t]) {
				fprintf(stderr, "FAIL: CreateThread %u\n", t);
				failed = 1;
				break;
			}
			spawned++;
		}
		if (spawned > 0)
			WaitForMultipleObjects(spawned, th, TRUE, INFINITE);
		for (unsigned t = 0; t < spawned; t++) {
			CloseHandle(th[t]);
			if (args[t].errors != 0) {
				printf("FAIL thread %u: %d errors\n", t, args[t].errors);
				failed = 1;
			} else {
				printf("ok thread %u: %u concurrent reads verified\n", t, NUM_ITERS);
			}
		}
		filerd_forget(0);
		CloseHandle(fh);
		DeleteFileA(path);
	}
#else
	{
		int fd = open(path, O_RDWR | O_CREAT | O_TRUNC, 0644);
		if (fd < 0 || write(fd, data, FILE_SIZE) != (ssize_t)FILE_SIZE) {
			perror(path);
			free(data);
			return 2;
		}
		free(data);

		pthread_t th[NUM_THREADS];
		unsigned spawned = 0;
		for (unsigned t = 0; t < NUM_THREADS; t++) {
			args[t].tid = t;
			args[t].fd = fd;
			args[t].errors = 0;
			if (pthread_create(&th[t], NULL, worker_entry, &args[t]) != 0) {
				perror("pthread_create");
				failed = 1;
				break;
			}
			spawned++;
		}
		for (unsigned t = 0; t < spawned; t++) {
			pthread_join(th[t], NULL);
			if (args[t].errors != 0) {
				printf("FAIL thread %u: %d errors\n", t, args[t].errors);
				failed = 1;
			} else {
				printf("ok thread %u: %u concurrent reads verified\n", t, NUM_ITERS);
			}
		}
		filerd_forget(0);
		close(fd);
		unlink(path);
	}
#endif
	return failed;
}
