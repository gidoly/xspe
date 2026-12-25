/* SPDX-License-Identifier: GPL-3.0-or-later
   prog.h: a program looked for by its name, on the folders of a PATH or beside another program (build.c, front.c).
   DOS is port.h's: on Windows and MS-DOS ';' stands between the folders of a PATH, a program's file may be NAME.exe,
   and what is found has '/' between its names, as the CMake files need it. RUNS says if a path is a program's:
   prog_runs on this system, a table in tests/pathtest.c. */
#ifndef GUI_PROG_H
#define GUI_PROG_H
#include "port.h"

#include <stdio.h>
#include <string.h>
#include <unistd.h>

typedef int ProgRuns(const char *path);

static inline int prog_runs(const char *path) { return access(path, X_OK) == 0; }

/* NAME in the folder of DIR's first N letters (none: NAME is a path) -> 1 and its path in OUT, else 0 */
static inline int prog_at(const char *dir, size_t n, const char *name, int dos, ProgRuns *runs, char *out, size_t size)
{
	for (int bare = !dos; bare < 2; bare++) {
		int k = snprintf(out, size, "%.*s%s%s%s", (int)n, dir, n && !path_sep(dir[n - 1], dos) ? "/" : "", name,
				 bare ? "" : ".exe");
		if (k < 0 || (size_t)k >= size)
			continue;
		for (char *p = out; dos && *p; p++)
			if (*p == '\\')
				*p = '/';
		if (runs(out))
			return 1;
	}
	out[0] = 0;
	return 0;
}

/* NAME in the folders of LIST, a PATH; a NAME with a folder is looked for there alone */
static inline int prog_find(const char *name, const char *list, int dos, ProgRuns *runs, char *out, size_t size)
{
	size_t parent, last;
	path_split(name, dos, &parent, &last);
	if (parent)
		return prog_at("", 0, name, dos, runs, out, size);
	for (const char *p = list; p && *p;) {
		size_t n = strcspn(p, dos ? ";" : ":");
		if (n && prog_at(p, n, name, dos, runs, out, size))
			return 1;
		p += n + (p[n] != 0);
	}
	out[0] = 0;
	return 0;
}

/* MACHINE, a compiler's answer to -dumpmachine, is the POSIX layer of MSYS2 or Cygwin: what it makes is no program of
   Windows (x86_64-pc-msys, x86_64-pc-cygwin, x86_64-pc-windows-cygnus; of Windows: x86_64-w64-mingw32) */
static inline int prog_posix_layer(const char *machine)
{
	return strstr(machine, "-msys") || strstr(machine, "-cygwin") || strstr(machine, "-cygnus");
}

/* the folders of MSYS2's compilers for Windows, a PATH, by CC, its compiler of the POSIX layer (<MSYS2>/usr/bin/cc.exe);
   0 and none when CC does not stand so */
static inline int prog_msys_bins(const char *cc, char *out, size_t size)
{
	const char *at = NULL;
	for (const char *p = cc; (p = strstr(p, "/usr/bin/")); p++)
		at = p;
	int n = (int)(at ? at - cc : 0), k = -1;
	if (at && !strchr(at + 9, '/'))
		k = snprintf(out, size, "%.*s/ucrt64/bin;%.*s/clang64/bin;%.*s/mingw64/bin", n, cc, n, cc, n, cc);
	if (k > 0 && (size_t)k < size)
		return 1;
	out[0] = 0;
	return 0;
}

/* a kit's machine and mode by its file's NAME, kit.<machine>.<model>.<mode>, on Windows with .exe; 0 for another name */
static inline int prog_kit_name(const char *name, char m[32], char mode[8])
{
	return sscanf(name, "kit.%31[^.].%*[^.].%7[^.]", m, mode) == 2;
}

/* xcc beside SELF (a dist's; libxcc.so in an Android app's native library folder, tools/dist/dist.sh), else in LIST */
static inline int prog_xcc(const char *self, const char *list, int dos, ProgRuns *runs, char *out, size_t size)
{
	size_t parent, last;
	path_split(self, dos, &parent, &last);
	return (parent && (prog_at(self, parent, "xcc", dos, runs, out, size) ||
			   prog_at(self, parent, "libxcc.so", 0, runs, out, size))) ||
	       prog_find("xcc", list, dos, runs, out, size);
}
#endif
