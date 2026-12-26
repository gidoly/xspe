/* code_link_jmp.h - shared direct jmp rel32 patching for known-PC x86-64 block links.
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Included by unix.c and win32.c after defining:
 *   CODE_LINK_JMPS_ALLOC(bytes)       - allocate zeroed memory (or NULL on failure)
 *   CODE_LINK_JMPS_FREE(ptr, bytes)   - release memory from a lost allocation race
 *   CODE_LINK_JMPS_VIEW               - writable pointer to code buffer (code_view / code_base)
 *   CODE_LINK_JMPS_ICACHE_FLUSH(a, b) - flush instruction cache for [a, b)
 *   CODE_LINK_JMPS_LOAD(p)            - atomic acquire load
 *   CODE_LINK_JMPS_STORE(p, v)        - atomic release store
 *   CODE_LINK_JMPS_CAS(p, exp, des)   - atomic acq_rel/acquire compare-exchange
 */

/* Per-cell direct-jmp metadata for known-PC x86-64 exits (4-byte-aligned disp32 patching).
 * Allocated lazily so non-x86-64 hosts and non-linking tests pay zero memory.
 * jmp_off_plus1 == 0 means no direct jmp is registered for this cell (zero-initialized). */
struct code_link_jmp {
	uint32_t jmp_off_plus1; /* byte offset of E9 opcode in code_view + 1, or 0 for none */
	uint32_t miss_off;      /* byte offset of inline miss handler in code_view */
	uint32_t cmp_off;       /* byte offset of imm8 in cmp dword [rcx+4], imm8, or CODE_FULL */
	uint32_t chain_off;     /* byte offset from target entry to post-prologue chain entry */
	uint32_t max_need;      /* maximum target budget (len) allowed to chain directly */
};

static struct code_link_jmp *code_link_jmps_mem;
static uint32_t code_link_jmps_hi;

static struct code_link_jmp *code_link_jmps_get(void)
{
	struct code_link_jmp *t = CODE_LINK_JMPS_LOAD(&code_link_jmps_mem);
	if (!t) {
		size_t bytes = (size_t)CODE_LINKS * sizeof(struct code_link_jmp);
		struct code_link_jmp *n = (struct code_link_jmp *)CODE_LINK_JMPS_ALLOC(bytes);
		if (!n)
			CTIL_TRAP_HOST("the direct link jmp table has no room", "code_link_jmps_get");
#if UINTPTR_MAX > 0xFFFFFFFFu
		if (CODE_LINK_JMPS_CAS(&code_link_jmps_mem, &t, n))
			t = n;
		else
			CODE_LINK_JMPS_FREE(n, bytes);
#else
		code_link_jmps_mem = n;
		t = n;
#endif
	}
	return t;
}

static void code_link_jmps_hi_note(uint32_t cell)
{
	uint32_t want = cell + 1u;
	uint32_t cur = CODE_LINK_JMPS_LOAD(&code_link_jmps_hi);
	while (want > cur) {
#if UINTPTR_MAX > 0xFFFFFFFFu
		if (CODE_LINK_JMPS_CAS(&code_link_jmps_hi, &cur, want))
			break;
#else
		code_link_jmps_hi = want;
		break;
#endif
	}
}

static void code_link_jmps_reset(void)
{
	struct code_link_jmp *jmps = CODE_LINK_JMPS_LOAD(&code_link_jmps_mem);
	uint32_t hi = CODE_LINK_JMPS_LOAD(&code_link_jmps_hi);
	if (jmps && hi) {
		if (hi > CODE_LINKS)
			hi = CODE_LINKS;
		memset(jmps, 0, (size_t)hi * sizeof(struct code_link_jmp));
	}
	CODE_LINK_JMPS_STORE(&code_link_jmps_hi, 0u);
}

static int code_jmp32_valid(uint32_t jmp_off, uint32_t target_off, uint32_t *out_udisp)
{
#if defined(__x86_64__) || defined(_M_X64)
	int64_t disp;
	if (!CODE_LINK_JMPS_VIEW || !code_base || jmp_off == CODE_FULL || target_off == CODE_FULL)
		return 0;
	if (jmp_off > CODE_SIZE - 5u || target_off >= CODE_SIZE)
		return 0;
	/* disp32 at jmp_off + 1 must be 4-byte aligned for atomic single-store patching */
	if (((jmp_off + 1u) & 3u) != 0u)
		return 0;
	disp = (int64_t)target_off - (int64_t)(jmp_off + 5u);
	if (disp < -2147483648LL || disp > 2147483647LL)
		return 0;
	*out_udisp = (uint32_t)(int32_t)disp;
	return 1;
#else
	(void)jmp_off;
	(void)target_off;
	(void)out_udisp;
	return 0;
#endif
}

static void code_patch_jmp32_udisp(uint32_t jmp_off, uint32_t udisp)
{
#if defined(__x86_64__) || defined(_M_X64)
	CODE_LINK_JMPS_STORE((uint32_t *)(void *)(CODE_LINK_JMPS_VIEW + jmp_off + 1u), udisp);
	CODE_LINK_JMPS_ICACHE_FLUSH(code_base + jmp_off, code_base + jmp_off + 5u);
#else
	(void)jmp_off;
	(void)udisp;
#endif
}

static void code_patch_jmp32(uint32_t jmp_off, uint32_t target_off)
{
	uint32_t udisp = 0u;
	if (code_jmp32_valid(jmp_off, target_off, &udisp))
		code_patch_jmp32_udisp(jmp_off, udisp);
}

static void code_patch_cmp_imm8(uint32_t cmp_off, uint32_t val)
{
#if defined(__x86_64__) || defined(_M_X64)
	if (!CODE_LINK_JMPS_VIEW || !code_base || cmp_off == CODE_FULL || cmp_off >= CODE_SIZE || val > 127u)
		return;
	CODE_LINK_JMPS_STORE((uint8_t *)(CODE_LINK_JMPS_VIEW + cmp_off), (uint8_t)val);
	CODE_LINK_JMPS_ICACHE_FLUSH(code_base + cmp_off, code_base + cmp_off + 1u);
#else
	(void)cmp_off;
	(void)val;
#endif
}

static void code_link_patch_direct(uint32_t cell, uint32_t entry, uint32_t len)
{
	struct code_link_jmp *jmps = CODE_LINK_JMPS_LOAD(&code_link_jmps_mem);
	if (jmps) {
		uint32_t jp1 = CODE_LINK_JMPS_LOAD(&jmps[cell].jmp_off_plus1);
		if (jp1 != 0u && len > 0u && len <= jmps[cell].max_need && len <= 127u &&
		    entry < CODE_SIZE && jmps[cell].chain_off < CODE_SIZE - entry) {
			uint32_t udisp = 0u;
			uint32_t jmp_off = jp1 - 1u;
			uint32_t target_off = entry + jmps[cell].chain_off;
			/* Validate all jmp preconditions before touching cmp_off. */
			if (!code_jmp32_valid(jmp_off, target_off, &udisp))
				return;
			/* Never live-patch cmp imm8 while another thread may execute code (XMC race):
			 * only patch cmp_off when no other thread has entered code (runners == 0, or
			 * runners == 1 and this thread is that sole runner); otherwise cmp stays static
			 * at max_need (+rec-max-insns+), which is sound since len <= max_need. */
			{
				uint32_t runners = CODE_LINK_JMPS_LOAD(&code_runners);
				if (runners == 0u || (runners == 1u && code_runner != 0))
					code_patch_cmp_imm8(jmps[cell].cmp_off, len);
			}
			code_patch_jmp32_udisp(jmp_off, udisp);
		}
	}
}

static void code_link_unpatch_direct(uint32_t cell)
{
	struct code_link_jmp *jmps = CODE_LINK_JMPS_LOAD(&code_link_jmps_mem);
	if (jmps) {
		uint32_t jp1 = CODE_LINK_JMPS_LOAD(&jmps[cell].jmp_off_plus1);
		if (jp1 != 0u) {
			code_patch_jmp32(jp1 - 1u, jmps[cell].miss_off);
			code_patch_cmp_imm8(jmps[cell].cmp_off, jmps[cell].max_need);
		}
	}
}

void CTIL_N(host_code_link_jmp)(uint32_t cell, uint32_t jmp_off, uint32_t miss_off,
                                uint32_t cmp_off, uint32_t chain_off, uint32_t max_need)
{
	CTIL_CHECK(cell < CODE_LINKS, "link cell out of range", "CTIL_N(host_code_link_jmp)");
	if (jmp_off == CODE_FULL) {
		struct code_link_jmp *jmps = CODE_LINK_JMPS_LOAD(&code_link_jmps_mem);
		if (jmps) {
			uint32_t jp1 = CODE_LINK_JMPS_LOAD(&jmps[cell].jmp_off_plus1);
			if (jp1 != 0u) {
				code_patch_jmp32(jp1 - 1u, jmps[cell].miss_off);
				code_patch_cmp_imm8(jmps[cell].cmp_off, jmps[cell].max_need);
				CODE_LINK_JMPS_STORE(&jmps[cell].jmp_off_plus1, 0u);
			}
		}
		return;
	}
	{
		struct code_link_jmp *jmps = code_link_jmps_get();
		jmps[cell].miss_off = miss_off;
		jmps[cell].cmp_off = cmp_off;
		jmps[cell].chain_off = chain_off;
		jmps[cell].max_need = max_need;
		code_link_jmps_hi_note(cell);
		CODE_LINK_JMPS_STORE(&jmps[cell].jmp_off_plus1, jmp_off + 1u);
	}
}
