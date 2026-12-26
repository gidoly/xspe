/* SPDX-License-Identifier: GPL-3.0-or-later
   win/winport.c: the POSIX names of winport.h and of the headers in win/, on Windows. */
#ifdef _WIN32
#include "../port.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <windows.h>

#include "fnmatch.h"
#include "glob.h"
#include "sys/utsname.h"
#include "../../ctil/resolute/win32/utf8argv.h"

void win_utf8_argv(int *argc, char ***argv)
{
	win32_utf8_argv(argc, argv);
}

static int win_to_wide(const char *s, wchar_t *out, int cap)
{
	int n;
	if (!s || cap <= 0)
		return 0;
	n = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, s, -1, out, cap);
	if (n <= 0)
		n = MultiByteToWideChar(CP_ACP, 0, s, -1, out, cap);
	return n > 0;
}

static int win_from_wide(const wchar_t *w, char *out, int cap)
{
	int n;
	if (!w || cap <= 0)
		return 0;
	n = WideCharToMultiByte(CP_UTF8, 0, w, -1, out, cap, NULL, NULL);
	return n > 0;
}

char *realpath(const char *path, char *resolved)
{
	wchar_t wp[PATH_MAX], wf[PATH_MAX];
	struct _stat64 st;
	char t[PATH_MAX];
	if (!win_to_wide(path, wp, PATH_MAX) || !_wfullpath(wf, wp, PATH_MAX) || _wstat64(wf, &st) != 0 ||
	    !win_from_wide(wf, t, sizeof t)) {
		errno = ENOENT;
		return NULL;
	}
	for (char *p = t; *p; p++)
		if (*p == '\\')
			*p = '/';
	size_t n = strlen(t);
	if (n > 3 && t[n - 1] == '/')
		t[n - 1] = 0;
	if (!resolved)
		return strdup(t);
	snprintf(resolved, PATH_MAX, "%s", t);
	return resolved;
}

int win_self(char *out, size_t size)
{
	wchar_t wt[PATH_MAX];
	char t[PATH_MAX], r[PATH_MAX];
	DWORD n = GetModuleFileNameW(NULL, wt, PATH_MAX);
	if (!n || n >= PATH_MAX || !win_from_wide(wt, t, sizeof t) || !realpath(t, r) || strlen(r) >= size)
		return 0;
	strcpy(out, r);
	return 1;
}

int setenv(const char *name, const char *value, int overwrite)
{
	if (!overwrite && getenv(name))
		return 0;
	return _putenv_s(name, value) ? -1 : 0;
}

int unsetenv(const char *name) { return _putenv_s(name, "") ? -1 : 0; }

char *strndup(const char *s, size_t n)
{
	size_t k = 0;
	while (k < n && s[k])
		k++;
	char *r = malloc(k + 1);
	if (r) {
		memcpy(r, s, k);
		r[k] = 0;
	}
	return r;
}

int win_rename(const char *from, const char *to)
{
	wchar_t wf[PATH_MAX], wt[PATH_MAX];
	if (win_to_wide(from, wf, PATH_MAX) && win_to_wide(to, wt, PATH_MAX) &&
	    MoveFileExW(wf, wt, MOVEFILE_REPLACE_EXISTING))
		return 0;
	DWORD e = GetLastError();
	errno = e == ERROR_DISK_FULL ? ENOSPC : e == ERROR_FILE_NOT_FOUND || e == ERROR_PATH_NOT_FOUND ? ENOENT : EACCES;
	return -1;
}

int symlink(const char *target, const char *path)
{
	(void)target, (void)path;
	errno = ENOSYS;
	return -1;
}

ssize_t readlink(const char *path, char *buf, size_t size)
{
	(void)path, (void)buf, (void)size;
	errno = EINVAL;
	return -1;
}

long sysconf(int name)
{
	SYSTEM_INFO si;
	GetNativeSystemInfo(&si);
	if (name == _SC_NPROCESSORS_ONLN)
		return (long)si.dwNumberOfProcessors;
	if (name == _SC_PAGESIZE)
		return (long)si.dwPageSize;
	if (name == _SC_PHYS_PAGES) {
		MEMORYSTATUSEX m;
		m.dwLength = sizeof m;
		return GlobalMemoryStatusEx(&m) && si.dwPageSize ? (long)(m.ullTotalPhys / si.dwPageSize) : -1;
	}
	return -1;
}

int uname(struct utsname *u)
{
	memset(u, 0, sizeof *u);
	snprintf(u->sysname, sizeof u->sysname, "Windows");
	DWORD n = sizeof u->nodename;
	GetComputerNameA(u->nodename, &n);
	SYSTEM_INFO si;
	GetNativeSystemInfo(&si);
	const char *m = si.wProcessorArchitecture == PROCESSOR_ARCHITECTURE_AMD64   ? "x86_64"
			: si.wProcessorArchitecture == PROCESSOR_ARCHITECTURE_ARM64 ? "aarch64"
			: si.wProcessorArchitecture == PROCESSOR_ARCHITECTURE_INTEL ? "i686"
										    : "unknown";
	snprintf(u->machine, sizeof u->machine, "%s", m);
	return 0;
}

/* ---- fnmatch ---- */

int fnmatch(const char *p, const char *s, int flags)
{
	(void)flags;
	for (; *p; p++, s++) {
		if (*p == '*') {
			while (*p == '*')
				p++;
			if (!*p)
				return 0;
			for (; *s; s++)
				if (!fnmatch(p, s, flags))
					return 0;
			return FNM_NOMATCH;
		}
		if (!*s)
			return FNM_NOMATCH;
		if (*p == '?')
			continue;
		if (*p == '[') {
			const char *q = p + 1;
			int neg = *q == '!' || *q == '^', hit = 0;
			q += neg;
			do {
				char lo = *q, hi = lo;
				if (q[1] == '-' && q[2] && q[2] != ']')
					hi = q[2], q += 2;
				hit |= *s >= lo && *s <= hi;
				q++;
			} while (*q && *q != ']');
			if (!*q || hit == neg)
				return FNM_NOMATCH;
			p = q;
			continue;
		}
		if (*p == '\\' && p[1])
			p++;
		if (*p != *s)
			return FNM_NOMATCH;
	}
	return *s ? FNM_NOMATCH : 0;
}

/* ---- glob ---- */

static void push(glob_t *g, const char *path)
{
	g->gl_pathv = realloc(g->gl_pathv, (g->gl_pathc + 2) * sizeof *g->gl_pathv);
	g->gl_pathv[g->gl_pathc++] = strdup(path);
	g->gl_pathv[g->gl_pathc] = NULL;
}

/* the matches of the names of REST below DIR ("" the working folder) */
static void expand(glob_t *g, const char *dir, const char *rest)
{
	const char *sl = strchr(rest, '/');
	size_t n = sl ? (size_t)(sl - rest) : strlen(rest);
	char name[MAX_PATH];
	snprintf(name, sizeof name, "%.*s", (int)n, rest);
	char path[PATH_MAX];
	if (!strpbrk(name, "*?[")) {
		snprintf(path, sizeof path, "%s%s%s", dir, *dir && dir[strlen(dir) - 1] != '/' ? "/" : "", name);
		wchar_t wp[PATH_MAX];
		struct _stat64 st;
		if (sl)
			expand(g, path, sl + 1);
		else if (win_to_wide(path, wp, PATH_MAX) && _wstat64(wp, &st) == 0)
			push(g, path);
		return;
	}
	char find[PATH_MAX];
	wchar_t wfind[PATH_MAX];
	snprintf(find, sizeof find, "%s%s*", dir, *dir && dir[strlen(dir) - 1] != '/' ? "/" : "");
	if (!win_to_wide(find, wfind, PATH_MAX))
		return;
	WIN32_FIND_DATAW f;
	HANDLE h = FindFirstFileW(wfind, &f);
	if (h == INVALID_HANDLE_VALUE)
		return;
	do {
		char entry[PATH_MAX];
		if (!win_from_wide(f.cFileName, entry, sizeof entry))
			continue;
		if (entry[0] == '.' && name[0] != '.')
			continue;
		if (fnmatch(name, entry, 0))
			continue;
		snprintf(path, sizeof path, "%s%s%s", dir, *dir && dir[strlen(dir) - 1] != '/' ? "/" : "", entry);
		if (sl) {
			if (f.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY)
				expand(g, path, sl + 1);
		} else {
			push(g, path);
		}
	} while (FindNextFileW(h, &f));
	FindClose(h);
}

static int cmp(const void *a, const void *b) { return strcmp(*(char *const *)a, *(char *const *)b); }

int glob(const char *pattern, int flags, int (*errfunc)(const char *, int), glob_t *g)
{
	(void)flags, (void)errfunc;
	memset(g, 0, sizeof *g);
	if (pattern[0] == '/')
		expand(g, "/", pattern + 1);
	else if (pattern[0] && pattern[1] == ':' && pattern[2] == '/') {
		char d[4] = {pattern[0], ':', '/', 0};
		expand(g, d, pattern + 3);
	} else
		expand(g, "", pattern);
	if (!g->gl_pathc)
		return GLOB_NOMATCH;
	qsort(g->gl_pathv, g->gl_pathc, sizeof *g->gl_pathv, cmp);
	return 0;
}

void globfree(glob_t *g)
{
	for (size_t i = 0; i < g->gl_pathc; i++)
		free(g->gl_pathv[i]);
	free(g->gl_pathv);
	memset(g, 0, sizeof *g);
}

#else
typedef int winport_unused; /* POSIX systems have these names */
#endif
