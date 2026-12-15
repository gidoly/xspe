/* xverify.c - the audio state's output stage on two hosts: the reference's frames against SDL 3's resampler.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *   xverify convert IN INRATE OUTRATE OUT         SDL 3's own conversion of IN (stereo s16le) to OUT, no device
 *   xverify compare REF GOT LAG MINDB [EXACT]     GOT against REF, both stereo s16le at one rate
 *   xverify check IN INRATE OUTRATE DELAY REF LAG MINDB [EXACT]
 *                                                 convert IN after DELAY frames of silence, then compare
 *
 * A rule of the reference interpolates DELAY input frames late (its look-behind: 1 for NEAREST and LINEAR, 2 for
 * GAUSS-SPU, 4 for SINC; src/core/audio/audio.lisp, AUD-RS-FEED), and SDL with none: SDL's input is given the same delay
 * in silence first, so both place output frame k at the same instant, k * INRATE / OUTRATE - DELAY input frames (a
 * whole number of input frames, not of output frames).
 *
 * The comparison: GOT is shifted by each lag of -LAG..LAG frames (two resamplers delay a signal differently: the
 * reference's rules by their stated look-behind, SDL by its filter's), and the lag of least error is taken. Over
 * the frames both have, 256 from each end left out (the filters' start and end), it says the samples equal, the
 * largest difference, and the signal-to-difference ratio in dB, 10 log10(sum ref^2 / sum (ref - got)^2). The
 * check fails below MINDB (the tolerance: where the hosts' resamplers differ, the stated floor of their
 * agreement), or, with EXACT 1, at any sample that differs. [SDL3AUDIO] */
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <SDL3/SDL.h>

static short *load(const char *path, long *n)
{
	FILE *f = fopen(path, "rb");
	long size;
	short *s;
	unsigned char *b;
	long i;
	if (!f) {
		fprintf(stderr, "xverify: cannot open %s\n", path);
		exit(2);
	}
	fseek(f, 0, SEEK_END);
	size = ftell(f);
	fseek(f, 0, SEEK_SET);
	b = malloc((size_t)size + 1);
	if (fread(b, 1, (size_t)size, f) != (size_t)size) {
		fprintf(stderr, "xverify: cannot read %s\n", path);
		exit(2);
	}
	fclose(f);
	*n = size / 2;
	s = malloc(sizeof *s * (size_t)(*n + 1));
	for (i = 0; i < *n; i++)
		s[i] = (short)(b[2 * i] | b[2 * i + 1] << 8);
	free(b);
	return s;
}

/* SDL 3's conversion of N samples (stereo) from IN to OUT Hz -> the samples, *M of them */
static short *convert(const short *in, long n, int inrate, int outrate, long *m)
{
	SDL_AudioSpec src, dst;
	SDL_AudioStream *st;
	long cap = n * (long)outrate / inrate + 4096, got;
	short *out = malloc(sizeof *out * (size_t)cap);
	unsigned char *b = (unsigned char *)malloc((size_t)(n > cap ? n : cap) * 2);
	long i;
	src.format = dst.format = SDL_AUDIO_S16LE;
	src.channels = dst.channels = 2;
	src.freq = inrate;
	dst.freq = outrate;
	st = SDL_CreateAudioStream(&src, &dst);
	if (!st) {
		fprintf(stderr, "xverify: SDL_CreateAudioStream: %s\n", SDL_GetError());
		exit(2);
	}
	for (i = 0; i < n; i++) {
		b[2 * i] = (unsigned char)(in[i] & 0xFF);
		b[2 * i + 1] = (unsigned char)((in[i] >> 8) & 0xFF);
	}
	SDL_PutAudioStreamData(st, b, (int)(n * 2));
	SDL_FlushAudioStream(st);
	got = SDL_GetAudioStreamData(st, b, (int)(cap * 2));
	if (got < 0)
		got = 0;
	*m = got / 2;
	for (i = 0; i < *m; i++)
		out[i] = (short)(b[2 * i] | b[2 * i + 1] << 8);
	free(b);
	SDL_DestroyAudioStream(st);
	return out;
}

static void save(const char *path, const short *s, long n)
{
	FILE *f = fopen(path, "wb");
	long i;
	for (i = 0; i < n; i++) {
		fputc(s[i] & 0xFF, f);
		fputc((s[i] >> 8) & 0xFF, f);
	}
	fclose(f);
}

/* -> 0 when GOT agrees with REF to MINDB (and, with EXACT, in every sample) */
static int compare(const short *ref, long nr, const short *got, long ng, int lagmax, double mindb, int exact)
{
	long fr = nr / 2, fg = ng / 2, best_lag = 0, i, from, to;
	double best = -1.0, sig = 0.0;
	long equal = 0, worst = 0, count = 0;
	int lag;
	for (lag = -lagmax; lag <= lagmax; lag++) {
		double err = 0.0;
		from = 256;
		to = (fr < fg - lag ? fr : fg - lag) - 256;
		for (i = from; i < to; i++) {
			long k;
			for (k = 0; k < 2; k++) {
				double d = (double)ref[2 * i + k] - (double)got[2 * (i + lag) + k];
				err += d * d;
			}
		}
		if (to > from && (best < 0.0 || err < best)) {
			best = err;
			best_lag = lag;
		}
	}
	from = 256;
	to = (fr < fg - best_lag ? fr : fg - best_lag) - 256;
	for (i = from; i < to; i++) {
		long k;
		for (k = 0; k < 2; k++) {
			long a = ref[2 * i + k], b = got[2 * (i + best_lag) + k], d = labs(a - b);
			sig += (double)a * (double)a;
			equal += d == 0;
			worst = d > worst ? d : worst;
			count++;
		}
	}
	{
		double db = best > 0.0 ? 10.0 * log10(sig / best) : 999.0;
		int ok = db >= mindb && (!exact || equal == count);
		printf("frames %ld and %ld, lag %ld: %ld of %ld samples equal, largest difference %ld, %.1f dB (floor %.1f dB%s): %s\n",
		       fr, fg, best_lag, equal, count, worst, db, mindb, exact ? ", exact" : "", ok ? "ok" : "FAIL");
		return !ok;
	}
}

int main(int argc, char **argv)
{
	long n, m, r;
	short *in, *out, *ref;
	if (argc >= 6 && !strcmp(argv[1], "convert")) {
		in = load(argv[2], &n);
		out = convert(in, n, atoi(argv[3]), atoi(argv[4]), &m);
		save(argv[5], out, m);
		return 0;
	}
	if (argc >= 6 && !strcmp(argv[1], "compare")) {
		ref = load(argv[2], &r);
		out = load(argv[3], &m);
		return compare(ref, r, out, m, atoi(argv[4]), atof(argv[5]), argc > 6 && atoi(argv[6]));
	}
	if (argc >= 9 && !strcmp(argv[1], "check")) {
		long d = 2 * atol(argv[5]), i;
		short *pad;
		in = load(argv[2], &n);
		pad = calloc((size_t)(n + d), sizeof *pad);
		for (i = 0; i < n; i++)
			pad[d + i] = in[i];
		out = convert(pad, n + d, atoi(argv[3]), atoi(argv[4]), &m);
		ref = load(argv[6], &r);
		printf("%s against SDL 3's %s to %s Hz: ", argv[6], argv[3], argv[4]);
		return compare(ref, r, out, m, atoi(argv[7]), atof(argv[8]), argc > 9 && atoi(argv[9]));
	}
	fprintf(stderr, "usage: xverify convert IN INRATE OUTRATE OUT | compare REF GOT LAG MINDB [EXACT] |"
	                " check IN INRATE OUTRATE DELAY REF LAG MINDB [EXACT]\n");
	return 2;
}
