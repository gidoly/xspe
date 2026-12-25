/* Regression test for Windows PE32+ cbcaot_exe above-image sliding: cbcaot slides its
 * DYNAMIC_BASE PE32+ runtime above the guest image whatever the image's size (staying at
 * 0x70000000 for small images, sliding cleanly past 0x70000000 for large images such as
 * full-cons ctil). Only a handful of pages of the large .bss array are touched. */
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>

#ifdef SMALL_IMG
#define ARENA_WORDS (1024u)
#else
/* On Windows x86_64-win64, guest image base is 0x10000000; 220M * 8 bytes = 1.76 GB (~0x68E77800),
 * so the image reaches ~0x78E80000 (well past 0x70000000 while staying below xcc's 2^31 address limit). */
#define ARENA_WORDS (220000000u)
#endif

static uint64_t big_arena[ARENA_WORDS];

static int cmp_u64(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a;
	uint64_t y = *(const uint64_t *)b;
	return (x > y) - (x < y);
}

int main(void)
{
	uint64_t tail = (uint64_t)(ARENA_WORDS - 1u);
	big_arena[0] = 0x1122334455667788ull;
	big_arena[ARENA_WORDS / 2u] = 0xCAFEBABE12345678ull;
	big_arena[tail] = 0xDEADBEEF87654321ull;

	if (big_arena[0] != 0x1122334455667788ull ||
	    big_arena[ARENA_WORDS / 2u] != 0xCAFEBABE12345678ull ||
	    big_arena[tail] != 0xDEADBEEF87654321ull) {
		fprintf(stderr, "arena mismatch\n");
		return 1;
	}
	uint64_t vals[4] = {40, 10, 30, 20};
	qsort(vals, 4, sizeof(vals[0]), cmp_u64);
	if (vals[0] != 10 || vals[1] != 20 || vals[2] != 30 || vals[3] != 40) {
		fprintf(stderr, "qsort mismatch\n");
		return 2;
	}
	printf("pe_runtime_above_image: ok words=%u tail=%llx qsort=%llu,%llu\n",
	       (unsigned)ARENA_WORDS,
	       (unsigned long long)big_arena[tail],
	       (unsigned long long)vals[0], (unsigned long long)vals[3]);
	return 0;
}
