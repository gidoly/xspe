/* pipeline_record_fs.h - cross-platform C99 filesystem and hash helpers ([SCARLETNX] src/nx/gpu/vk/pipeline_record.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Copyright 2026 the ScarletNX contributors
 */
#ifndef CTIL_VULKAN_PIPELINE_RECORD_FS_H
#define CTIL_VULKAN_PIPELINE_RECORD_FS_H

#include <errno.h>
#include <stdint.h>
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
#include <sys/stat.h>
#include <sys/time.h>
#include <unistd.h>
#endif

#define REC_FNV_BASIS 0xcbf29ce484222325ULL
#define REC_FNV_PRIME 0x100000001b3ULL

static inline uint64_t rec_fnv1a(uint64_t h, const void *data, size_t n)
{
	const unsigned char *p = (const unsigned char *)data;
	size_t i;
	for (i = 0; i < n; i++)
		h = (h ^ p[i]) * REC_FNV_PRIME;
	return h;
}

static inline char *rec_strdup(const char *s)
{
	size_t len = strlen(s) + 1;
	char *p = (char *)malloc(len);
	if (p)
		memcpy(p, s, len);
	return p;
}

static inline char *rec_path_join(const char *a, const char *b)
{
	size_t la = strlen(a), lb = strlen(b);
	int sep = la > 0 && a[la - 1] != '/' && a[la - 1] != '\\';
	char *p = (char *)malloc(la + (size_t)sep + lb + 1);
	if (!p)
		return NULL;
	memcpy(p, a, la);
	if (sep)
		p[la] = '/';
	memcpy(p + la + sep, b, lb + 1);
	return p;
}

static inline void rec_os_error(char *buf, size_t n)
{
#ifdef _WIN32
	snprintf(buf, n, "error %lu", (unsigned long)GetLastError());
#else
	snprintf(buf, n, "%s", strerror(errno));
#endif
}

static inline int rec_is_file(const char *path)
{
#ifdef _WIN32
	DWORD a = GetFileAttributesA(path);
	return a != INVALID_FILE_ATTRIBUTES && !(a & FILE_ATTRIBUTE_DIRECTORY);
#else
	struct stat st;
	return stat(path, &st) == 0 && S_ISREG(st.st_mode);
#endif
}

static inline int rec_is_dir(const char *path)
{
#ifdef _WIN32
	DWORD a = GetFileAttributesA(path);
	return a != INVALID_FILE_ATTRIBUTES && (a & FILE_ATTRIBUTE_DIRECTORY);
#else
	struct stat st;
	return stat(path, &st) == 0 && S_ISDIR(st.st_mode);
#endif
}

static inline unsigned char *rec_read_file(const char *path, size_t *out_size)
{
	FILE *f = fopen(path, "rb");
	long sz;
	unsigned char *buf;
	size_t got;
	if (!f)
		return NULL;
	if (fseek(f, 0, SEEK_END) != 0 || (sz = ftell(f)) < 0 || fseek(f, 0, SEEK_SET) != 0) {
		fclose(f);
		return NULL;
	}
	buf = (unsigned char *)malloc((size_t)(sz > 0 ? sz : 1));
	if (!buf) {
		fclose(f);
		return NULL;
	}
	got = sz > 0 ? fread(buf, 1, (size_t)sz, f) : 0;
	fclose(f);
	if (got != (size_t)sz) {
		free(buf);
		return NULL;
	}
	*out_size = (size_t)sz;
	return buf;
}

static inline int rec_mkdir_one(const char *path)
{
#ifdef _WIN32
	if (CreateDirectoryA(path, NULL))
		return 0;
	return GetLastError() == ERROR_ALREADY_EXISTS && rec_is_dir(path) ? 0 : -1;
#else
	if (mkdir(path, 0755) == 0)
		return 0;
	return errno == EEXIST && rec_is_dir(path) ? 0 : -1;
#endif
}

static inline int rec_mkdirs(const char *path)
{
	char *copy = rec_strdup(path);
	char *p;
	if (!copy)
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
		if (rec_mkdir_one(copy) != 0) {
			free(copy);
			return -1;
		}
		*p = '/';
	}
	if (copy[0] && rec_mkdir_one(copy) != 0) {
		free(copy);
		return -1;
	}
	free(copy);
	return 0;
}

static inline int rec_write_replace(const char *path, const void *data, size_t size, char *why, size_t why_n)
{
	size_t len = strlen(path);
	char *tmp = (char *)malloc(len + 5);
	FILE *f;
	size_t wrote;
	if (!tmp) {
		snprintf(why, why_n, "out of memory");
		return -1;
	}
	memcpy(tmp, path, len);
	memcpy(tmp + len, ".tmp", 5);
	f = fopen(tmp, "wb");
	if (!f) {
		rec_os_error(why, why_n);
		free(tmp);
		return -1;
	}
	wrote = size ? fwrite(data, 1, size, f) : 0;
	if (wrote != size || fflush(f) != 0 || fclose(f) != 0) {
		rec_os_error(why, why_n);
		remove(tmp);
		free(tmp);
		return -1;
	}
#ifdef _WIN32
	if (!MoveFileExA(tmp, path, MOVEFILE_REPLACE_EXISTING)) {
		rec_os_error(why, why_n);
		DeleteFileA(tmp);
		free(tmp);
		return -1;
	}
#else
	if (rename(tmp, path) != 0) {
		rec_os_error(why, why_n);
		unlink(tmp);
		free(tmp);
		return -1;
	}
#endif
	free(tmp);
	return 0;
}

static inline int rec_copy_file(const char *from, const char *to)
{
	size_t size = 0;
	unsigned char *data = rec_read_file(from, &size);
	char why[160];
	int rc;
	if (!data)
		return -1;
	rc = rec_write_replace(to, data, size, why, sizeof why);
	free(data);
	return rc;
}

/* DIR and what it holds; a link inside it is removed as a link, never followed out of DIR */
static inline int rec_remove_tree(const char *dir)
{
#ifdef _WIN32
	char *pat = rec_path_join(dir, "*");
	WIN32_FIND_DATAA fd;
	HANDLE h;
	if (!pat)
		return -1;
	h = FindFirstFileA(pat, &fd);
	free(pat);
	if (h != INVALID_HANDLE_VALUE) {
		do {
			char *child;
			if (!strcmp(fd.cFileName, ".") || !strcmp(fd.cFileName, ".."))
				continue;
			child = rec_path_join(dir, fd.cFileName);
			if (!child) {
				FindClose(h);
				return -1;
			}
			if ((fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) && (fd.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT))
				RemoveDirectoryA(child);
			else if (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY)
				rec_remove_tree(child);
			else
				DeleteFileA(child);
			free(child);
		} while (FindNextFileA(h, &fd));
		FindClose(h);
	}
	return RemoveDirectoryA(dir) ? 0 : -1;
#else
	DIR *d = opendir(dir);
	struct dirent *de;
	if (d) {
		while ((de = readdir(d)) != NULL) {
			char *child;
			struct stat st;
			if (!strcmp(de->d_name, ".") || !strcmp(de->d_name, ".."))
				continue;
			child = rec_path_join(dir, de->d_name);
			if (!child) {
				closedir(d);
				return -1;
			}
			if (lstat(child, &st) == 0 && S_ISDIR(st.st_mode))
				rec_remove_tree(child);
			else
				unlink(child);
			free(child);
		}
		closedir(d);
	}
	return rmdir(dir);
#endif
}

static inline uint64_t rec_run_stamp(void)
{
#ifdef _WIN32
	return (uint64_t)GetTickCount64() ^ ((uint64_t)GetCurrentProcessId() << 32);
#else
	struct timeval tv;
	gettimeofday(&tv, NULL);
	return ((uint64_t)tv.tv_sec * 1000000ULL + (uint64_t)tv.tv_usec) ^ ((uint64_t)getpid() << 40);
#endif
}

static inline const char *rec_vk_result_str(VkResult r)
{
	switch (r) {
	case VK_SUCCESS: return "VK_SUCCESS";
	case VK_NOT_READY: return "VK_NOT_READY";
	case VK_TIMEOUT: return "VK_TIMEOUT";
	case VK_INCOMPLETE: return "VK_INCOMPLETE";
	case VK_ERROR_OUT_OF_HOST_MEMORY: return "VK_ERROR_OUT_OF_HOST_MEMORY";
	case VK_ERROR_OUT_OF_DEVICE_MEMORY: return "VK_ERROR_OUT_OF_DEVICE_MEMORY";
	case VK_ERROR_INITIALIZATION_FAILED: return "VK_ERROR_INITIALIZATION_FAILED";
	case VK_ERROR_DEVICE_LOST: return "VK_ERROR_DEVICE_LOST";
	case VK_ERROR_MEMORY_MAP_FAILED: return "VK_ERROR_MEMORY_MAP_FAILED";
	case VK_ERROR_LAYER_NOT_PRESENT: return "VK_ERROR_LAYER_NOT_PRESENT";
	case VK_ERROR_EXTENSION_NOT_PRESENT: return "VK_ERROR_EXTENSION_NOT_PRESENT";
	case VK_ERROR_FEATURE_NOT_PRESENT: return "VK_ERROR_FEATURE_NOT_PRESENT";
	case VK_ERROR_INCOMPATIBLE_DRIVER: return "VK_ERROR_INCOMPATIBLE_DRIVER";
	case VK_ERROR_TOO_MANY_OBJECTS: return "VK_ERROR_TOO_MANY_OBJECTS";
	case VK_ERROR_FORMAT_NOT_SUPPORTED: return "VK_ERROR_FORMAT_NOT_SUPPORTED";
	case VK_ERROR_UNKNOWN: return "VK_ERROR_UNKNOWN";
	default: return "VkResult";
	}
}

#endif
