/* dxbc_md5_test.c - byte-for-byte parity test: pure-C99 DXBC MD5 vs dxil.dll IDxcValidator.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled with -std=c99 -Wall -Wextra -Werror and linked with dx12.o.
 * Verifies:
 *   1. Pure-C99 DXBC MD5 digest matches dxil.dll IDxcValidator::Validate byte-for-byte
 *      across real DXIL containers spanning every 4-byte-aligned (size - 20) % 64 residue
 *      (< 56, 56..63, and multi-block >= 64).
 *   2. Pure-C99 DXBC MD5 digest matches d3dcompiler_47.dll DXBC digests across multiple
 *      compiled SM5.0 shaders of varying lengths.
 *   3. Warm disk-cache skip: pre-signed blobs with a non-zero digest at bytes 4..19 are
 *      preserved untouched when DX12_VALIDATE_DXIL is off.
 */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef COBJMACROS
#define COBJMACROS
#endif
#include <windows.h>
#include <d3dcommon.h>

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "dx12.h"
#include "dx12_priv.h"
#include "setting.h"

static const char *t_dx12_validate_dxil = "0";
static const char *t_dxil_dll = NULL;

const char *CTIL_N(setting)(const char *name)
{
	if (!strcmp(name, "DX12_VALIDATE_DXIL"))
		return t_dx12_validate_dxil;
	if (!strcmp(name, "DXIL_DLL"))
		return t_dxil_dll;
	return NULL;
}

const char *CTIL_N(setting_said)(const char *name)
{
	return name;
}

void CTIL_N(trap)(const char *what, const char *where)
{
	fprintf(stderr, "trap: %s at %s\n", what ? what : "", where ? where : "");
	abort();
}

void CTIL_N(dx12p_flush_barriers_for_cmd)(ID3D12GraphicsCommandList *cl)
{
	(void)cl;
}

int CTIL_N(dx12p_rtv_handle_live)(uint64_t handle)
{
	(void)handle;
	return 1;
}

int CTIL_N(dx12p_dsv_handle_live)(uint64_t handle)
{
	(void)handle;
	return 1;
}

static uint32_t rd32_le(const uint8_t *p)
{
	return (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

static void wr32_le(uint8_t *p, uint32_t v)
{
	p[0] = (uint8_t)(v & 0xFFu);
	p[1] = (uint8_t)((v >> 8) & 0xFFu);
	p[2] = (uint8_t)((v >> 16) & 0xFFu);
	p[3] = (uint8_t)((v >> 24) & 0xFFu);
}

static int digest_is_nonzero(const uint8_t d[16])
{
	uint32_t i;
	for (i = 0u; i < 16u; i++) {
		if (d[i] != 0u)
			return 1;
	}
	return 0;
}

static void print_hex16(FILE *f, const uint8_t d[16])
{
	uint32_t i;
	for (i = 0u; i < 16u; i++)
		fprintf(f, "%02x", d[i]);
}

/* Rebuild DXBC container SRC[0..SRC_LEN-1] with an extra PRIV chunk of PAYLOAD_LEN bytes
 * (must be 4-byte aligned) so IDxcValidator::Validate accepts and signs it at any target
 * (size - 20) % 64 residue. Returns newly allocated buffer and sets *OUT_LEN. */
static uint8_t *append_priv_chunk(const uint8_t *src, size_t src_len, uint32_t payload_len, size_t *out_len)
{
	uint32_t part_count, i;
	size_t hdr_old, hdr_new, parts_len, priv_off, total;
	uint8_t *dst;

	if (src_len < 32u || memcmp(src, "DXBC", 4) != 0)
		return NULL;
	part_count = rd32_le(src + 28u);
	hdr_old = 32u + (size_t)part_count * 4u;
	if (hdr_old > src_len)
		return NULL;
	hdr_new = 32u + (size_t)(part_count + 1u) * 4u;
	parts_len = src_len - hdr_old;
	priv_off = hdr_new + parts_len;
	total = priv_off + 8u + (size_t)payload_len;

	dst = (uint8_t *)malloc(total);
	if (!dst)
		return NULL;
	memcpy(dst, src, 32u);
	memset(dst + 4u, 0, 16u);
	wr32_le(dst + 24u, (uint32_t)total);
	wr32_le(dst + 28u, part_count + 1u);
	for (i = 0u; i < part_count; i++) {
		uint32_t off = rd32_le(src + 32u + (size_t)i * 4u);
		wr32_le(dst + 32u + (size_t)i * 4u, off + 4u);
	}
	wr32_le(dst + 32u + (size_t)part_count * 4u, (uint32_t)priv_off);
	memcpy(dst + hdr_new, src + hdr_old, parts_len);
	memcpy(dst + priv_off, "PRIV", 4u);
	wr32_le(dst + priv_off + 4u, payload_len);
	for (i = 0u; i < payload_len; i++)
		dst[priv_off + 8u + i] = (uint8_t)((i * 37u + 11u) & 0xFFu);
	*out_len = total;
	return dst;
}

static uint8_t *read_file_all(const char *path, size_t *out_len)
{
	FILE *f = fopen(path, "rb");
	long sz;
	uint8_t *buf;
	if (!f)
		return NULL;
	if (fseek(f, 0, SEEK_END) != 0) {
		fclose(f);
		return NULL;
	}
	sz = ftell(f);
	if (sz <= 0 || fseek(f, 0, SEEK_SET) != 0) {
		fclose(f);
		return NULL;
	}
	buf = (uint8_t *)malloc((size_t)sz);
	if (!buf) {
		fclose(f);
		return NULL;
	}
	if (fread(buf, 1u, (size_t)sz, f) != (size_t)sz) {
		free(buf);
		fclose(f);
		return NULL;
	}
	fclose(f);
	*out_len = (size_t)sz;
	return buf;
}

typedef HRESULT(WINAPI *pfn_D3DCompile)(const void *src, SIZE_T src_size, const char *src_name,
	const void *defines, void *include, const char *entrypoint, const char *target, UINT flags1, UINT flags2,
	ID3DBlob **code, ID3DBlob **errors);

static int dxil_validator_available(const char *hint_path)
{
	typedef HRESULT (__stdcall *dxc_create_fn)(const GUID *, const GUID *, void **);
	typedef struct {
		HRESULT (__stdcall *QueryInterface)(void *, const GUID *, void **);
		ULONG (__stdcall *AddRef)(void *);
		ULONG (__stdcall *Release)(void *);
	} IUnknownMinVtbl;
	typedef struct {
		IUnknownMinVtbl *vtbl;
	} IUnknownMin;
	static const GUID clsid_val = {
		0x8ca3e215u, 0xf728u, 0x4cf3u, { 0x8cu, 0xddu, 0x88u, 0xafu, 0x91u, 0x75u, 0x87u, 0xa1u }
	};
	static const GUID iid_val = {
		0xA6E82BD2u, 0x1FD7u, 0x4826u, { 0x98u, 0x11u, 0x28u, 0x57u, 0xE7u, 0x97u, 0xF4u, 0x9Au }
	};
	HMODULE dll = NULL;
	FARPROC fp;
	dxc_create_fn create;
	IUnknownMin *val = NULL;
	HRESULT hr;

	if (hint_path && hint_path[0])
		dll = LoadLibraryA(hint_path);
	if (!dll)
		dll = LoadLibraryA("dxil.dll");
	if (!dll)
		return 0;
	fp = GetProcAddress(dll, "DxcCreateInstance");
	if (!fp) {
		FreeLibrary(dll);
		return 0;
	}
	memcpy(&create, &fp, sizeof create);
	hr = create(&clsid_val, &iid_val, (void **)&val);
	if (SUCCEEDED(hr) && val) {
		val->vtbl->Release(val);
		FreeLibrary(dll);
		return 1;
	}
	FreeLibrary(dll);
	return 0;
}

static int test_d3dcompiler_parity(void)
{
	static const char *shaders[] = {
		"float4 main() : SV_Position { return float4(0, 0, 0, 1); }",
		"float4 main(float4 p : POSITION) : SV_Position { return p * float4(2, 3, 4, 1); }",
		"cbuffer C : register(b0) { float4 a; float4 b; }; float4 main(float4 p : POSITION) : SV_Position { return p * a + b; }",
		"float4 main(float4 p : SV_Position) : SV_Target { return float4(p.xy, 0.5, 1.0); }"
	};
	static const char *targets[] = { "vs_5_0", "vs_5_0", "vs_5_0", "ps_5_0" };
	HMODULE mod = LoadLibraryA("d3dcompiler_47.dll");
	union {
		FARPROC raw;
		pfn_D3DCompile fn;
	} u;
	size_t i;

	if (!mod) {
		fprintf(stderr, "d3dcompiler_47.dll not found\n");
		return -1;
	}
	u.raw = GetProcAddress(mod, "D3DCompile");
	if (!u.fn) {
		FreeLibrary(mod);
		return -1;
	}
	for (i = 0u; i < sizeof(shaders) / sizeof(shaders[0]); i++) {
		ID3DBlob *code = NULL;
		ID3DBlob *errs = NULL;
		HRESULT hr = u.fn(shaders[i], strlen(shaders[i]), "test.hlsl", NULL, NULL, "main", targets[i], 0u, 0u,
			&code, &errs);
		const uint8_t *bc;
		size_t sz;
		uint8_t got[16];
		if (errs)
			ID3D10Blob_Release(errs);
		if (FAILED(hr) || !code) {
			fprintf(stderr, "D3DCompile[%zu] failed (0x%08lX)\n", i, (unsigned long)hr);
			if (code)
				ID3D10Blob_Release(code);
			FreeLibrary(mod);
			return -1;
		}
		bc = (const uint8_t *)ID3D10Blob_GetBufferPointer(code);
		sz = (size_t)ID3D10Blob_GetBufferSize(code);
		CTIL_N(dx12_dxbc_md5_hash)(bc, (uint64_t)sz, got);
		if (!digest_is_nonzero(got) || memcmp(bc + 4u, got, 16u) != 0) {
			fprintf(stderr, "FAIL d3dcompiler[%zu] size=%zu (rem=%zu):\n  want: ", i, sz, (sz - 20u) & 63u);
			print_hex16(stderr, bc + 4u);
			fprintf(stderr, "\n  got : ");
			print_hex16(stderr, got);
			fprintf(stderr, "\n");
			ID3D10Blob_Release(code);
			FreeLibrary(mod);
			return -1;
		}
		if (i == 0u && sz >= 32u) {
			/* Warm disk-cache skip check: non-zero sentinel digest must not be overwritten. */
			uint8_t *tmp = (uint8_t *)malloc(sz);
			if (!tmp) {
				ID3D10Blob_Release(code);
				FreeLibrary(mod);
				return -1;
			}
			memcpy(tmp, bc, sz);
			memset(tmp + 4u, 0, 16u);
			tmp[4u] = 0x5Au;
			tmp[19u] = 0xA5u;
			t_dx12_validate_dxil = "0";
			if (CTIL_N(dx12_sign_dxil_inplace)(tmp, (uint64_t)sz) != 0 || tmp[4u] != 0x5Au || tmp[19u] != 0xA5u) {
				fprintf(stderr, "FAIL pre-signed digest was modified on warm load (d3dcompiler)\n");
				free(tmp);
				ID3D10Blob_Release(code);
				FreeLibrary(mod);
				return -1;
			}
			free(tmp);
		}
		ID3D10Blob_Release(code);
	}
	FreeLibrary(mod);
	return 0;
}

int main(int argc, char **argv)
{
	uint8_t *base = NULL;
	size_t base_len = 0u;
	uint32_t pad;
	int seen_lt56 = 0, seen_56_63 = 0, seen_ge64 = 0;
	int checked = 0;
	int have_dxil_val;

	if (argc >= 2 && argv[1][0])
		base = read_file_all(argv[1], &base_len);
	if (argc >= 3 && argv[2][0])
		t_dxil_dll = argv[2];

	have_dxil_val = dxil_validator_available(t_dxil_dll);
	if (!base || base_len < 32u) {
		printf("dx12_dxbc_md5: no base.dxil provided, skipping dxil.dll IDxcValidator loop\n");
		free(base);
		base = NULL;
	} else if (!have_dxil_val) {
		printf("dx12_dxbc_md5: dxil.dll IDxcValidator not available, skipping dxil.dll loop\n");
		free(base);
		base = NULL;
	}

	/* Sweep 17 PRIV payload lengths (0..64 step 4) to cover every 4-byte-aligned (size - 20) % 64 residue. */
	for (pad = 0u; base && pad <= 64u; pad += 4u) {
		size_t sz = 0u;
		uint8_t *a = append_priv_chunk(base, base_len, pad, &sz);
		uint8_t *b = NULL;
		uint8_t direct[16];
		size_t rem;

		if (!a) {
			fprintf(stderr, "append_priv_chunk(%u) failed\n", pad);
			free(base);
			return 1;
		}
		b = (uint8_t *)malloc(sz);
		if (!b) {
			free(a);
			free(base);
			return 1;
		}
		memcpy(b, a, sz);

		/* Copy A: sign via dxil.dll IDxcValidator::Validate */
		t_dx12_validate_dxil = "1";
		if (CTIL_N(dx12_sign_dxil_inplace)(a, (uint64_t)sz) != 0) {
			fprintf(stderr, "FAIL dxil.dll validation failed for pad=%u size=%zu\n", pad, sz);
			free(a);
			free(b);
			free(base);
			return 1;
		}
		if (!digest_is_nonzero(a + 4u)) {
			fprintf(stderr, "FAIL dxil.dll produced zero digest for pad=%u size=%zu\n", pad, sz);
			free(a);
			free(b);
			free(base);
			return 1;
		}

		/* Copy B: sign via pure-C99 DXBC MD5 */
		t_dx12_validate_dxil = "0";
		if (CTIL_N(dx12_sign_dxil_inplace)(b, (uint64_t)sz) != 0) {
			fprintf(stderr, "FAIL pure-C99 signing failed for pad=%u size=%zu\n", pad, sz);
			free(a);
			free(b);
			free(base);
			return 1;
		}
		CTIL_N(dx12_dxbc_md5_hash)(b, (uint64_t)sz, direct);

		rem = (sz - 20u) & 63u;
		if (memcmp(a + 4u, b + 4u, 16u) != 0 || memcmp(a + 4u, direct, 16u) != 0) {
			fprintf(stderr, "FAIL DXIL MD5 mismatch pad=%u size=%zu rem=%zu:\n  dxil.dll: ", pad, sz, rem);
			print_hex16(stderr, a + 4u);
			fprintf(stderr, "\n  pure-c99: ");
			print_hex16(stderr, b + 4u);
			fprintf(stderr, "\n");
			free(a);
			free(b);
			free(base);
			return 1;
		}
		if (rem < 56u)
			seen_lt56++;
		else
			seen_56_63++;
		if (sz - 20u >= 64u)
			seen_ge64++;
		checked++;

		/* Warm disk-cache skip check: non-zero sentinel digest must not be overwritten. */
		memset(b + 4u, 0, 16u);
		b[4u] = 0x5Au;
		b[19u] = 0xA5u;
		t_dx12_validate_dxil = "0";
		if (CTIL_N(dx12_sign_dxil_inplace)(b, (uint64_t)sz) != 0 || b[4u] != 0x5Au || b[19u] != 0xA5u) {
			fprintf(stderr, "FAIL pre-signed digest was modified on warm load (pad=%u)\n", pad);
			free(a);
			free(b);
			free(base);
			return 1;
		}

		free(a);
		free(b);
	}
	free(base);

	if (checked > 0 && (seen_lt56 == 0 || seen_56_63 == 0 || seen_ge64 == 0)) {
		fprintf(stderr, "FAIL incomplete mod-64 coverage: lt56=%d 56_63=%d ge64=%d\n",
			seen_lt56, seen_56_63, seen_ge64);
		return 1;
	}

	if (test_d3dcompiler_parity() != 0)
		return 1;

	printf("dx12_dxbc_md5 ok (checked=%d dxil blobs: lt56=%d 56_63=%d ge64=%d; d3dcompiler=4)\n",
		checked, seen_lt56, seen_56_63, seen_ge64);
	return 0;
}
