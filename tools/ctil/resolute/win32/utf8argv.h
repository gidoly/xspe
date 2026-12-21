/* utf8argv.h - Win32 UTF-16 GetCommandLineW() to UTF-8 argc/argv conversion.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The Windows CRT populates main(argc, argv) via the system ANSI code page (CP_ACP),
 * replacing characters outside CP_ACP (such as 'é', en-dash '–', or CJK on non-matching
 * locales) with '?' or best-fit ASCII before main() runs. Converting GetCommandLineW()
 * directly to UTF-8 preserves every Unicode path without requiring shell32.dll or -municode.
 */
#ifndef CTIL_WIN32_UTF8ARGV_H
#define CTIL_WIN32_UTF8ARGV_H

#include <stdlib.h>
#include <string.h>
#include <wchar.h>
#include <windows.h>

static inline void win32_free_utf8_argv(int argc, char **argv)
{
	int i;
	if (!argv)
		return;
	for (i = 0; i < argc; i++)
		free(argv[i]);
	free(argv);
}

static inline int win32_warg_push(wchar_t **buf, wchar_t **heap, size_t *len, size_t *cap, wchar_t ch)
{
	if (*len >= *cap) {
		size_t ncap = (*cap) * 2u;
		wchar_t *nb;
		if (ncap < *cap)
			return 0;
		if (*heap) {
			nb = (wchar_t *)realloc(*heap, ncap * sizeof(wchar_t));
		} else {
			nb = (wchar_t *)malloc(ncap * sizeof(wchar_t));
			if (nb)
				memcpy(nb, *buf, (*len) * sizeof(wchar_t));
		}
		if (!nb)
			return 0;
		*heap = nb;
		*buf = nb;
		*cap = ncap;
	}
	(*buf)[(*len)++] = ch;
	return 1;
}

static inline char *win32_warg_to_utf8(const wchar_t *w, size_t wlen)
{
	int need;
	char *out;
	if (wlen == 0) {
		out = (char *)malloc(1u);
		if (out)
			out[0] = '\0';
		return out;
	}
	need = WideCharToMultiByte(CP_UTF8, 0, w, (int)wlen, NULL, 0, NULL, NULL);
	if (need <= 0)
		return NULL;
	out = (char *)malloc((size_t)need + 1u);
	if (!out)
		return NULL;
	if (WideCharToMultiByte(CP_UTF8, 0, w, (int)wlen, out, need, NULL, NULL) != need) {
		free(out);
		return NULL;
	}
	out[need] = '\0';
	return out;
}

/* Parse a Win32 UTF-16 command line into a freshly allocated UTF-8 argv array
 * following Microsoft CRT / CommandLineToArgvW quoting and backslash rules.
 * Returns 1 on success (caller owns *argv_out), 0 on empty/error. */
static inline int win32_parse_cmdline_utf8(const wchar_t *cmd, int *argc_out, char ***argv_out)
{
	const wchar_t *p = cmd;
	char **argv = NULL;
	int argc = 0, cap = 0;
	wchar_t wstack[512];
	wchar_t *wbuf = wstack, *wheap = NULL;
	size_t wcap = sizeof wstack / sizeof wstack[0];

	if (!cmd || !*cmd || !argc_out || !argv_out)
		return 0;

	cap = 16;
	argv = (char **)malloc((size_t)(cap + 1) * sizeof(char *));
	if (!argv)
		return 0;

	for (;;) {
		size_t wlen = 0;
		char *u8;

		if (argc == 0) {
			/* argv[0]: quotes delimit without backslash escaping. */
			if (*p == L'"') {
				p++;
				while (*p && *p != L'"') {
					if (!win32_warg_push(&wbuf, &wheap, &wlen, &wcap, *p++))
						goto fail;
				}
				if (*p == L'"')
					p++;
			} else {
				while (*p && *p != L' ' && *p != L'\t') {
					if (!win32_warg_push(&wbuf, &wheap, &wlen, &wcap, *p++))
						goto fail;
				}
			}
		} else {
			int in_quotes = 0;
			while (*p == L' ' || *p == L'\t')
				p++;
			if (!*p)
				break;
			while (*p) {
				if (!in_quotes && (*p == L' ' || *p == L'\t'))
					break;
				if (*p == L'\\') {
					size_t bs = 0, k;
					while (p[bs] == L'\\')
						bs++;
					if (p[bs] == L'"') {
						for (k = 0; k < bs / 2u; k++) {
							if (!win32_warg_push(&wbuf, &wheap, &wlen, &wcap, L'\\'))
								goto fail;
						}
						p += bs;
						if (bs & 1u) {
							if (!win32_warg_push(&wbuf, &wheap, &wlen, &wcap, L'"'))
								goto fail;
							p++;
						} else if (in_quotes && p[1] == L'"') {
							if (!win32_warg_push(&wbuf, &wheap, &wlen, &wcap, L'"'))
								goto fail;
							p += 2;
						} else {
							in_quotes = !in_quotes;
							p++;
						}
					} else {
						for (k = 0; k < bs; k++) {
							if (!win32_warg_push(&wbuf, &wheap, &wlen, &wcap, L'\\'))
								goto fail;
						}
						p += bs;
					}
				} else if (*p == L'"') {
					if (in_quotes && p[1] == L'"') {
						if (!win32_warg_push(&wbuf, &wheap, &wlen, &wcap, L'"'))
							goto fail;
						p += 2;
					} else {
						in_quotes = !in_quotes;
						p++;
					}
				} else {
					if (!win32_warg_push(&wbuf, &wheap, &wlen, &wcap, *p++))
						goto fail;
				}
			}
		}

		u8 = win32_warg_to_utf8(wbuf, wlen);
		if (!u8)
			goto fail;
		if (argc >= cap) {
			int ncap = cap * 2;
			char **nargv = (char **)realloc(argv, (size_t)(ncap + 1) * sizeof(char *));
			if (!nargv) {
				free(u8);
				goto fail;
			}
			argv = nargv;
			cap = ncap;
		}
		argv[argc++] = u8;
		if (!*p)
			break;
	}

	argv[argc] = NULL;
	free(wheap);
	*argc_out = argc;
	*argv_out = argv;
	return 1;

fail:
	free(wheap);
	win32_free_utf8_argv(argc, argv);
	return 0;
}

static inline void win32_utf8_argv(int *argc_io, char ***argv_io)
{
#ifndef CTIL_WIN32_9X
	const wchar_t *cmd = GetCommandLineW();
	int wargc = 0;
	char **wargv = NULL;
	if (win32_parse_cmdline_utf8(cmd, &wargc, &wargv) && wargc > 0) {
		*argc_io = wargc;
		*argv_io = wargv;
	}
#else
	(void)argc_io;
	(void)argv_io;
#endif
}

#endif /* CTIL_WIN32_UTF8ARGV_H */
