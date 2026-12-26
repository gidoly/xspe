/* winframe.c - unit and live Windows tests for winwin.c's frame_crtc and frame_vblank (tests/window/winframe.cmake).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Tests (CTIL_WINDOW_WIN_RAW on live Windows, and CTIL_WINDOW_GDI for named refusal):
 *   1. Live DXGI output + DWM detection: frame_crtc reported once on open (0 DWM-composited, 1 if DWM off)
 *   2. Live D3DKMTWaitForVerticalBlankEvent in win_pic_show FIFO: stamps frame_vblank tagged via frame_next()
 *   3. Live D3D11/DXGI IDXGISwapChain::GetFrameStatistics: stamps frame_vblank with PresentCount -> frame_next(),
 *      SyncQPCTime converted accurately to monotonic ns, and SyncRefreshCount as MSC
 *   4. Mock DXGI swapchain COM unit tests: exclusive fullscreen -> frame_crtc(1), independent-flip overlay ->
 *      frame_crtc(1) + exact SyncQPCTime ns conversion, composed -> frame_crtc(0), and GetFrameStatistics failure ->
 *      named refusal on stderr with zero fabricated stamps
 *   5. GDI-only (CTIL_WINDOW_GDI) mode: named refusal on stderr for frame_crtc and frame_vblank, zero fabricated calls
 */
#ifndef COBJMACROS
#define COBJMACROS
#endif
#include <io.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <windows.h>

#ifndef CTIL_WINDOW_GDI
#include <d3d11.h>
#include <dxgi.h>
#include <dxgi1_3.h>
#endif

#include "window.h"
#include "hostframe.h"

uint64_t CTIL_N(host_real_usec)(void) { return 1; }

static int failed;
#define CHECK(c, ...) do { if (!(c)) { printf("FAIL %s:%d: ", __FILE__, __LINE__); printf(__VA_ARGS__); \
	printf("\n"); failed++; } } while (0)

static int t_crtc_said = -1, t_crtc_calls;
static uint64_t t_seq, t_vblanks, t_vb_seq, t_vb_ns, t_vb_msc, t_vb_bad;

void CTIL_N(frame_crtc)(int real)
{
	t_crtc_said = real;
	t_crtc_calls++;
}

uint64_t CTIL_N(frame_next)(void) { return t_seq; }

void CTIL_N(frame_vblank)(uint64_t seq, uint64_t ns, uint64_t msc)
{
	if (seq >= t_seq || (t_vblanks && (seq <= t_vb_seq || msc < t_vb_msc || ns < t_vb_ns)))
		t_vb_bad++;
	t_vblanks++;
	t_vb_seq = seq;
	t_vb_ns = ns;
	t_vb_msc = msc;
}

static int stderr_saved = -1;
static FILE *stderr_tmp;

static void capture_stderr_begin(void)
{
	fflush(stderr);
	stderr_saved = _dup(_fileno(stderr));
	stderr_tmp = tmpfile();
	if (stderr_tmp)
		_dup2(_fileno(stderr_tmp), _fileno(stderr));
}

static void capture_stderr_end(char *buf, size_t cap)
{
	size_t n = 0;
	fflush(stderr);
	if (stderr_saved >= 0) {
		_dup2(stderr_saved, _fileno(stderr));
		_close(stderr_saved);
		stderr_saved = -1;
	}
	if (stderr_tmp) {
		rewind(stderr_tmp);
		n = fread(buf, 1, cap - 1, stderr_tmp);
		fclose(stderr_tmp);
		stderr_tmp = NULL;
	}
	buf[n] = 0;
}

#ifndef CTIL_WINDOW_GDI
static const GUID test_IID_IUnknown = {
	0x00000000u, 0x0000u, 0x0000u, { 0xc0u, 0x00u, 0x00u, 0x00u, 0x00u, 0x00u, 0x00u, 0x46u }
};
static const GUID test_IID_IDXGISwapChain = {
	0x310d36a0u, 0xd2e7u, 0x4c0au, { 0xaau, 0x04u, 0x6au, 0x9du, 0x23u, 0xb8u, 0x88u, 0x6au }
};
static const GUID test_IID_IDXGISwapChainMedia = {
	0xdd95b90bu, 0xf05fu, 0x4f6au, { 0xbdu, 0x65u, 0x25u, 0xbfu, 0xb2u, 0x64u, 0xbdu, 0x84u }
};
static const GUID test_IID_ID3D11Texture2D = {
	0x6f15aaf2u, 0xd208u, 0x4e89u, { 0x9au, 0xb4u, 0x48u, 0x95u, 0x35u, 0xd3u, 0x4fu, 0x9cu }
};

static uint64_t ref_qpc_to_ns(LONGLONG qpc)
{
	LARGE_INTEGER f;
	QueryPerformanceFrequency(&f);
	return (uint64_t)(qpc / f.QuadPart) * 1000000000ull +
	       (uint64_t)(qpc % f.QuadPart) * 1000000000ull / (uint64_t)f.QuadPart;
}

/* ---- minimal COM mocks for IDXGIOutput / IDXGISwapChain / IDXGISwapChainMedia ---- */
struct mock_output {
	const IDXGIOutputVtbl *lpVtbl;
	DXGI_OUTPUT_DESC desc;
	HRESULT stats_hr;
};

struct mock_media {
	const IDXGISwapChainMediaVtbl *lpVtbl;
	DXGI_FRAME_STATISTICS_MEDIA media;
};

struct mock_sc {
	const IDXGISwapChainVtbl *lpVtbl;
	struct mock_media media_iface;
	struct mock_output *out;
	LONG refcount;
	BOOL fullscreen;
	HRESULT stats_hr;
	DXGI_FRAME_STATISTICS stats;
};

static HRESULT STDMETHODCALLTYPE mo_qi(IDXGIOutput *This, REFIID riid, void **ppv)
{
	(void)riid;
	*ppv = This;
	return S_OK;
}
static ULONG STDMETHODCALLTYPE mo_addref(IDXGIOutput *This) { (void)This; return 2; }
static ULONG STDMETHODCALLTYPE mo_release(IDXGIOutput *This) { (void)This; return 1; }
static HRESULT STDMETHODCALLTYPE mo_set_priv(IDXGIObject *This, REFGUID g, UINT n, const void *d)
{
	(void)This; (void)g; (void)n; (void)d; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_set_priv_iface(IDXGIObject *This, REFGUID g, const IUnknown *u)
{
	(void)This; (void)g; (void)u; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_get_priv(IDXGIObject *This, REFGUID g, UINT *n, void *d)
{
	(void)This; (void)g; (void)n; (void)d; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_get_parent(IDXGIObject *This, REFIID r, void **p)
{
	(void)This; (void)r; *p = NULL; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_get_desc(IDXGIOutput *This, DXGI_OUTPUT_DESC *d)
{
	struct mock_output *m = (struct mock_output *)This;
	*d = m->desc;
	return S_OK;
}
static HRESULT STDMETHODCALLTYPE mo_get_modes(IDXGIOutput *This, DXGI_FORMAT f, UINT fl, UINT *n, DXGI_MODE_DESC *d)
{
	(void)This; (void)f; (void)fl; (void)n; (void)d; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_find_mode(IDXGIOutput *This, const DXGI_MODE_DESC *a, DXGI_MODE_DESC *b, IUnknown *c)
{
	(void)This; (void)a; (void)b; (void)c; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_wait_vb(IDXGIOutput *This) { (void)This; return S_OK; }
static HRESULT STDMETHODCALLTYPE mo_take_own(IDXGIOutput *This, IUnknown *d, BOOL e)
{
	(void)This; (void)d; (void)e; return S_OK;
}
static void STDMETHODCALLTYPE mo_rel_own(IDXGIOutput *This) { (void)This; }
static HRESULT STDMETHODCALLTYPE mo_get_gamma_caps(IDXGIOutput *This, DXGI_GAMMA_CONTROL_CAPABILITIES *c)
{
	(void)This; (void)c; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_set_gamma(IDXGIOutput *This, const DXGI_GAMMA_CONTROL *c)
{
	(void)This; (void)c; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_get_gamma(IDXGIOutput *This, DXGI_GAMMA_CONTROL *c)
{
	(void)This; (void)c; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_set_disp(IDXGIOutput *This, IDXGISurface *s)
{
	(void)This; (void)s; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_get_disp(IDXGIOutput *This, IDXGISurface *s)
{
	(void)This; (void)s; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE mo_get_stats(IDXGIOutput *This, DXGI_FRAME_STATISTICS *s)
{
	struct mock_output *m = (struct mock_output *)This;
	memset(s, 0, sizeof *s);
	return m->stats_hr;
}

static const IDXGIOutputVtbl mock_output_vtbl = {
	mo_qi, mo_addref, mo_release,
	(HRESULT (STDMETHODCALLTYPE *)(IDXGIOutput *, REFGUID, UINT, const void *))mo_set_priv,
	(HRESULT (STDMETHODCALLTYPE *)(IDXGIOutput *, REFGUID, const IUnknown *))mo_set_priv_iface,
	(HRESULT (STDMETHODCALLTYPE *)(IDXGIOutput *, REFGUID, UINT *, void *))mo_get_priv,
	(HRESULT (STDMETHODCALLTYPE *)(IDXGIOutput *, REFIID, void **))mo_get_parent,
	mo_get_desc, mo_get_modes, mo_find_mode, mo_wait_vb, mo_take_own, mo_rel_own,
	mo_get_gamma_caps, mo_set_gamma, mo_get_gamma, mo_set_disp, mo_get_disp, mo_get_stats
};

static HRESULT STDMETHODCALLTYPE mm_qi(IDXGISwapChainMedia *This, REFIID riid, void **ppv)
{
	(void)riid; *ppv = This; return S_OK;
}
static ULONG STDMETHODCALLTYPE mm_addref(IDXGISwapChainMedia *This) { (void)This; return 2; }
static ULONG STDMETHODCALLTYPE mm_release(IDXGISwapChainMedia *This) { (void)This; return 1; }
static HRESULT STDMETHODCALLTYPE mm_get_stats(IDXGISwapChainMedia *This, DXGI_FRAME_STATISTICS_MEDIA *s)
{
	struct mock_media *m = (struct mock_media *)This;
	*s = m->media;
	return S_OK;
}
static HRESULT STDMETHODCALLTYPE mm_set_dur(IDXGISwapChainMedia *This, UINT d) { (void)This; (void)d; return E_NOTIMPL; }
static HRESULT STDMETHODCALLTYPE mm_chk_dur(IDXGISwapChainMedia *This, UINT d, UINT *a, UINT *b)
{
	(void)This; (void)d; (void)a; (void)b; return E_NOTIMPL;
}

static const IDXGISwapChainMediaVtbl mock_media_vtbl = {
	mm_qi, mm_addref, mm_release, mm_get_stats, mm_set_dur, mm_chk_dur
};

static HRESULT STDMETHODCALLTYPE msc_qi(IDXGISwapChain *This, REFIID riid, void **ppv)
{
	struct mock_sc *m = (struct mock_sc *)This;
	if (memcmp(riid, &test_IID_IDXGISwapChainMedia, sizeof *riid) == 0) {
		*ppv = &m->media_iface;
		return S_OK;
	}
	if (memcmp(riid, &test_IID_IDXGISwapChain, sizeof *riid) == 0 ||
	    memcmp(riid, &test_IID_IUnknown, sizeof *riid) == 0) {
		*ppv = This;
		return S_OK;
	}
	*ppv = NULL;
	return E_NOINTERFACE;
}
static ULONG STDMETHODCALLTYPE msc_addref(IDXGISwapChain *This)
{
	struct mock_sc *m = (struct mock_sc *)This;
	return (ULONG)++m->refcount;
}
static ULONG STDMETHODCALLTYPE msc_release(IDXGISwapChain *This)
{
	struct mock_sc *m = (struct mock_sc *)This;
	return m->refcount > 0 ? (ULONG)--m->refcount : 0;
}
static HRESULT STDMETHODCALLTYPE msc_get_dev(IDXGIDeviceSubObject *This, REFIID r, void **p)
{
	(void)This; (void)r; *p = NULL; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE msc_present(IDXGISwapChain *This, UINT s, UINT f)
{
	(void)This; (void)s; (void)f; return S_OK;
}
static HRESULT STDMETHODCALLTYPE msc_get_buf(IDXGISwapChain *This, UINT b, REFIID r, void **p)
{
	(void)This; (void)b; (void)r; *p = NULL; return E_NOTIMPL;
}
static HRESULT STDMETHODCALLTYPE msc_set_fs(IDXGISwapChain *This, BOOL f, IDXGIOutput *o)
{
	(void)This; (void)f; (void)o; return S_OK;
}
static HRESULT STDMETHODCALLTYPE msc_get_fs(IDXGISwapChain *This, BOOL *f, IDXGIOutput **o)
{
	struct mock_sc *m = (struct mock_sc *)This;
	*f = m->fullscreen;
	if (o)
		*o = (m->fullscreen && m->out) ? (IDXGIOutput *)m->out : NULL;
	return S_OK;
}
static HRESULT STDMETHODCALLTYPE msc_get_desc(IDXGISwapChain *This, DXGI_SWAP_CHAIN_DESC *d)
{
	(void)This; memset(d, 0, sizeof *d); return S_OK;
}
static HRESULT STDMETHODCALLTYPE msc_resize_buf(IDXGISwapChain *This, UINT a, UINT b, UINT c, DXGI_FORMAT d, UINT e)
{
	(void)This; (void)a; (void)b; (void)c; (void)d; (void)e; return S_OK;
}
static HRESULT STDMETHODCALLTYPE msc_resize_tgt(IDXGISwapChain *This, const DXGI_MODE_DESC *m)
{
	(void)This; (void)m; return S_OK;
}
static HRESULT STDMETHODCALLTYPE msc_get_out(IDXGISwapChain *This, IDXGIOutput **o)
{
	struct mock_sc *m = (struct mock_sc *)This;
	*o = (IDXGIOutput *)m->out;
	return m->out ? S_OK : DXGI_ERROR_NOT_FOUND;
}
static HRESULT STDMETHODCALLTYPE msc_get_stats(IDXGISwapChain *This, DXGI_FRAME_STATISTICS *s)
{
	struct mock_sc *m = (struct mock_sc *)This;
	*s = m->stats;
	return m->stats_hr;
}
static HRESULT STDMETHODCALLTYPE msc_get_last(IDXGISwapChain *This, UINT *p)
{
	struct mock_sc *m = (struct mock_sc *)This;
	*p = m->stats.PresentCount;
	return S_OK;
}

static const IDXGISwapChainVtbl mock_sc_vtbl = {
	msc_qi, msc_addref, msc_release,
	(HRESULT (STDMETHODCALLTYPE *)(IDXGISwapChain *, REFGUID, UINT, const void *))mo_set_priv,
	(HRESULT (STDMETHODCALLTYPE *)(IDXGISwapChain *, REFGUID, const IUnknown *))mo_set_priv_iface,
	(HRESULT (STDMETHODCALLTYPE *)(IDXGISwapChain *, REFGUID, UINT *, void *))mo_get_priv,
	(HRESULT (STDMETHODCALLTYPE *)(IDXGISwapChain *, REFIID, void **))mo_get_parent,
	(HRESULT (STDMETHODCALLTYPE *)(IDXGISwapChain *, REFIID, void **))msc_get_dev,
	msc_present, msc_get_buf, msc_set_fs, msc_get_fs, msc_get_desc,
	msc_resize_buf, msc_resize_tgt, msc_get_out, msc_get_stats, msc_get_last
};

static int test_live_dxgi_swapchain(HWND hwnd)
{
	HMODULE d3d11 = LoadLibraryW(L"d3d11.dll");
	PFN_D3D11_CREATE_DEVICE_AND_SWAP_CHAIN pCreate;
	DXGI_SWAP_CHAIN_DESC scd;
	IDXGISwapChain *sc = NULL;
	ID3D11Device *dev = NULL;
	ID3D11DeviceContext *ctx = NULL;
	ID3D11Texture2D *bb = NULL;
	ID3D11RenderTargetView *rtv = NULL;
	HRESULT hr;
	uint64_t t_start, t_end, vb_before = t_vblanks;
	int i, k;

	if (!d3d11) {
		printf("winframe: d3d11.dll absent: skipping live DXGI GetFrameStatistics subtest\n");
		return 0;
	}
	pCreate = (PFN_D3D11_CREATE_DEVICE_AND_SWAP_CHAIN)(void (*)(void))GetProcAddress(
		d3d11, "D3D11CreateDeviceAndSwapChain");
	if (!pCreate) {
		FreeLibrary(d3d11);
		printf("winframe: D3D11CreateDeviceAndSwapChain absent: skipping live DXGI subtest\n");
		return 0;
	}
	memset(&scd, 0, sizeof scd);
	scd.BufferCount = 2;
	scd.BufferDesc.Width = 320;
	scd.BufferDesc.Height = 240;
	scd.BufferDesc.Format = DXGI_FORMAT_B8G8R8A8_UNORM;
	scd.BufferUsage = DXGI_USAGE_RENDER_TARGET_OUTPUT;
	scd.OutputWindow = hwnd;
	scd.SampleDesc.Count = 1;
	scd.Windowed = TRUE;
	scd.SwapEffect = DXGI_SWAP_EFFECT_FLIP_DISCARD;
	hr = pCreate(NULL, D3D_DRIVER_TYPE_HARDWARE, NULL, 0, NULL, 0, D3D11_SDK_VERSION, &scd, &sc, &dev, NULL, &ctx);
	if (FAILED(hr) || !sc) {
		hr = pCreate(NULL, D3D_DRIVER_TYPE_WARP, NULL, 0, NULL, 0, D3D11_SDK_VERSION, &scd, &sc, &dev, NULL, &ctx);
	}
	if (FAILED(hr) || !sc) {
		FreeLibrary(d3d11);
		printf("winframe: flip swapchain creation failed (hr=0x%08lx): skipping live DXGI subtest\n",
		       (unsigned long)hr);
		return 0;
	}
	if (SUCCEEDED(IDXGISwapChain_GetBuffer(sc, 0, &test_IID_ID3D11Texture2D, (void **)&bb)) && bb) {
		ID3D11Device_CreateRenderTargetView(dev, (ID3D11Resource *)bb, NULL, &rtv);
		ID3D11Texture2D_Release(bb);
	}
	CHECK(CTIL_N(win_dxgi_swapchain)(0, sc) == 0, "win_dxgi_swapchain attach failed");
	t_start = CTIL_N(win_now_ns)();
	for (i = 0; i < 8; i++) {
		UINT pc = 0;
		if (rtv) {
			float c[4] = { (float)(i & 1), 0.3f, 0.6f, 1.0f };
			ID3D11DeviceContext_ClearRenderTargetView(ctx, rtv, c);
		}
		IDXGISwapChain_Present(sc, 1, 0);
		IDXGISwapChain_GetLastPresentCount(sc, &pc);
		CHECK(CTIL_N(win_dxgi_presented)(0, pc) == 0, "win_dxgi_presented failed at frame %d", i);
		t_seq++;
		CTIL_N(host_win_pump)();
	}
	for (k = 0; k < 200 && t_vblanks < vb_before + 3; k++) {
		CTIL_N(host_win_pump)();
		Sleep(5);
	}
	t_end = CTIL_N(win_now_ns)();
	CHECK(t_vblanks >= vb_before + 3, "DXGI GetFrameStatistics: got %llu new frame_vblank calls (want >= 3)",
	      (unsigned long long)(t_vblanks - vb_before));
	CHECK(t_vb_bad == 0, "DXGI GetFrameStatistics: %llu out-of-order or untagged frame_vblank calls",
	      (unsigned long long)t_vb_bad);
	CHECK(t_vb_ns >= t_start && t_vb_ns <= t_end,
	      "DXGI SyncQPCTime ns %llu outside monotonic window [%llu, %llu]",
	      (unsigned long long)t_vb_ns, (unsigned long long)t_start, (unsigned long long)t_end);
	CHECK(t_vb_msc > 0, "DXGI SyncRefreshCount was 0");
	printf("live DXGI GetFrameStatistics: +%llu frame_vblank calls, last seq %llu, MSC %llu\n",
	       (unsigned long long)(t_vblanks - vb_before), (unsigned long long)t_vb_seq,
	       (unsigned long long)t_vb_msc);

	CHECK(CTIL_N(win_dxgi_swapchain)(0, NULL) == 0, "win_dxgi_swapchain detach failed");
	if (rtv)
		ID3D11RenderTargetView_Release(rtv);
	IDXGISwapChain_Release(sc);
	ID3D11DeviceContext_Release(ctx);
	ID3D11Device_Release(dev);

	/* Test win_dxgi_create_swapchain (FLIP_DISCARD + FRAME_LATENCY_WAITABLE_OBJECT + ALLOW_TEARING) */
	{
		PFN_D3D11_CREATE_DEVICE pCreateDev =
			(PFN_D3D11_CREATE_DEVICE)(void (*)(void))GetProcAddress(d3d11, "D3D11CreateDevice");
		ID3D11Device *dev2 = NULL;
		ID3D11DeviceContext *ctx2 = NULL;
		void *sc_void = NULL;
		void *waitable = NULL;
		uint32_t sc_flags = 0;
		int tear_sup = CTIL_N(win_dxgi_tearing_supported)();
		if (pCreateDev &&
		    SUCCEEDED(pCreateDev(NULL, D3D_DRIVER_TYPE_HARDWARE, NULL, 0, NULL, 0, D3D11_SDK_VERSION,
					 &dev2, NULL, &ctx2)) && dev2) {
			IDXGISwapChain *sc2 = NULL;
			ID3D11Texture2D *bb2 = NULL;
			ID3D11RenderTargetView *rtv2 = NULL;
			uint64_t wait_ns[8], pres_ns[8], tear_ns[16];
			int nw = 0, np = 0, nt = 0;
			CHECK(CTIL_N(win_dxgi_create_swapchain)(0, NULL, dev2, 320, 240,
								(uint32_t)DXGI_FORMAT_B8G8R8A8_UNORM, 2,
								1, 1, &sc_void, &sc_flags, &waitable) == 0 &&
			      sc_void != NULL,
			      "win_dxgi_create_swapchain failed");
			sc2 = (IDXGISwapChain *)sc_void;
			if (sc2) {
				CHECK((sc_flags & 0x40u) != 0 && waitable != NULL &&
				      waitable == CTIL_N(win_dxgi_waitable)(0),
				      "expected waitable swapchain handle (flags=0x%x waitable=%p)", sc_flags, waitable);
				if (tear_sup) {
					CHECK((sc_flags & 0x800u) != 0,
					      "expected ALLOW_TEARING flag when tearing supported (flags=0x%x)", sc_flags);
					CHECK(CTIL_N(win_dxgi_present_flags)(0, 1) == 0x200u,
					      "expected DXGI_PRESENT_ALLOW_TEARING when vsync_off=1");
				}
				CHECK(CTIL_N(win_dxgi_present_flags)(0, 0) == 0u,
				      "expected 0 present flags when vsync_off=0");
				if (SUCCEEDED(IDXGISwapChain_GetBuffer(sc2, 0, &test_IID_ID3D11Texture2D,
								       (void **)&bb2)) && bb2) {
					ID3D11Device_CreateRenderTargetView(dev2, (ID3D11Resource *)bb2, NULL, &rtv2);
					ID3D11Texture2D_Release(bb2);
				}
				for (i = 0; i < 6; i++) {
					UINT pc = 0;
					uint64_t a, b;
					if (waitable) {
						a = CTIL_N(win_now_ns)();
						CHECK(WaitForSingleObjectEx((HANDLE)waitable, 1000u, TRUE) == WAIT_OBJECT_0,
						      "WaitForSingleObjectEx(waitable) failed at %d", i);
						b = CTIL_N(win_now_ns)();
						wait_ns[nw++] = b - a;
					}
					if (rtv2) {
						float c[4] = { 0.2f, (float)(i & 1), 0.5f, 1.0f };
						ID3D11DeviceContext_ClearRenderTargetView(ctx2, rtv2, c);
					}
					a = CTIL_N(win_now_ns)();
					CHECK(SUCCEEDED(IDXGISwapChain_Present(sc2, 1, 0)), "waitable Present(1,0) failed");
					b = CTIL_N(win_now_ns)();
					pres_ns[np++] = b - a;
					IDXGISwapChain_GetLastPresentCount(sc2, &pc);
					CHECK(CTIL_N(win_dxgi_presented)(0, pc) == 0, "win_dxgi_presented(waitable) failed");
					t_seq++;
					CTIL_N(host_win_pump)();
				}
				for (i = 0; i < 16; i++) {
					uint32_t pf = CTIL_N(win_dxgi_present_flags)(0, 1);
					uint64_t a, b;
					if (waitable)
						WaitForSingleObjectEx((HANDLE)waitable, 1000u, TRUE);
					a = CTIL_N(win_now_ns)();
					CHECK(SUCCEEDED(IDXGISwapChain_Present(sc2, 0, pf)),
					      "tearing Present(0, 0x%x) failed", pf);
					b = CTIL_N(win_now_ns)();
					tear_ns[nt++] = b - a;
				}
				printf("live DXGI Flip Model hook: tearing=%d flags=0x%x waitable_median=%llu ns "
				       "present_sync1_median=%llu ns present_sync0_median=%llu ns\n",
				       tear_sup, sc_flags,
				       (unsigned long long)(nw ? wait_ns[nw / 2] : 0),
				       (unsigned long long)(np ? pres_ns[np / 2] : 0),
				       (unsigned long long)(nt ? tear_ns[nt / 2] : 0));
				CTIL_N(win_dxgi_swapchain)(0, NULL);
				CHECK(CTIL_N(win_dxgi_waitable)(0) == NULL, "waitable not cleared on detach");
				if (rtv2)
					ID3D11RenderTargetView_Release(rtv2);
				IDXGISwapChain_Release(sc2);
			}
			ID3D11DeviceContext_Release(ctx2);
			ID3D11Device_Release(dev2);
		}
	}
	FreeLibrary(d3d11);
	return 1;
}

static void test_mock_dxgi_modes_and_refusal(HWND hwnd, struct mock_sc *out_close_sc)
{
	struct mock_output mo;
	struct mock_sc msc;
	LARGE_INTEGER qpc;
	uint64_t expected_ns, seq_overlay, prev_vb, base_msc;
	char errbuf[2048];
	int calls_before;

	base_msc = t_vb_msc + 100;

	memset(&mo, 0, sizeof mo);
	mo.lpVtbl = &mock_output_vtbl;
	mo.desc.AttachedToDesktop = TRUE;
	mo.desc.Monitor = MonitorFromWindow(hwnd, MONITOR_DEFAULTTONEAREST);
	mo.stats_hr = DXGI_ERROR_INVALID_CALL;

	memset(&msc, 0, sizeof msc);
	msc.lpVtbl = &mock_sc_vtbl;
	msc.media_iface.lpVtbl = &mock_media_vtbl;
	msc.out = &mo;
	msc.refcount = 1;
	msc.fullscreen = TRUE;
	msc.stats_hr = S_OK;

	/* 1. Exclusive fullscreen -> frame_crtc(1), COM refcount held across attach/detach */
	CHECK(CTIL_N(win_dxgi_swapchain)(0, &msc) == 0, "mock exclusive swapchain attach failed");
	CHECK(msc.refcount == 2, "swapchain attach refcount %ld, want 2", (long)msc.refcount);
	CHECK(CTIL_N(win_dxgi_swapchain)(0, &msc) == 0 && msc.refcount == 2,
	      "swapchain self-reattach refcount %ld, want 2", (long)msc.refcount);
	CHECK(t_crtc_said == 1, "mock exclusive fullscreen: frame_crtc said %d, want 1", t_crtc_said);

	/* 2. Independent-flip / overlay -> frame_crtc(1) and exact QPC -> ns + frame_next() tag */
	msc.fullscreen = FALSE;
	msc.media_iface.media.PresentCount = 1;
	msc.media_iface.media.CompositionMode = DXGI_FRAME_PRESENTATION_MODE_OVERLAY;
	QueryPerformanceCounter(&qpc);
	expected_ns = ref_qpc_to_ns(qpc.QuadPart);
	seq_overlay = t_seq;
	CHECK(CTIL_N(win_dxgi_presented)(0, 200) == 0, "mock overlay present failed");
	t_seq++;
	msc.stats.PresentCount = 200;
	msc.stats.SyncRefreshCount = (UINT)base_msc;
	msc.stats.SyncQPCTime = qpc;
	CTIL_N(host_win_pump)();
	CHECK(t_crtc_said == 1, "mock overlay: frame_crtc said %d, want 1", t_crtc_said);
	CHECK(t_vb_seq == seq_overlay && t_vb_ns == expected_ns && t_vb_msc == base_msc,
	      "mock overlay frame_vblank mismatch: got (%llu, %llu, %llu) want (%llu, %llu, %llu)",
	      (unsigned long long)t_vb_seq, (unsigned long long)t_vb_ns, (unsigned long long)t_vb_msc,
	      (unsigned long long)seq_overlay, (unsigned long long)expected_ns, (unsigned long long)base_msc);
	CHECK(t_vb_bad == 0, "mock overlay: t_vb_bad=%llu", (unsigned long long)t_vb_bad);

	/* 3. Transition back to DWM-composited -> frame_crtc(0) */
	msc.media_iface.media.PresentCount = 2;
	msc.media_iface.media.CompositionMode = DXGI_FRAME_PRESENTATION_MODE_COMPOSED;
	qpc.QuadPart += 166670;
	expected_ns = ref_qpc_to_ns(qpc.QuadPart);
	CHECK(CTIL_N(win_dxgi_presented)(0, 201) == 0, "mock composed present failed");
	t_seq++;
	msc.stats.PresentCount = 201;
	msc.stats.SyncRefreshCount = (UINT)(base_msc + 1);
	msc.stats.SyncQPCTime = qpc;
	calls_before = t_crtc_calls;
	CTIL_N(host_win_pump)();
	CHECK(t_crtc_said == 0 && t_crtc_calls == calls_before + 1,
	      "mock composed transition: said=%d calls=%d (before %d)", t_crtc_said, t_crtc_calls, calls_before);

	/* 4. DXGI_ERROR_FRAME_STATISTICS_DISJOINT resets ring so stale PresentCount never stamps */
	CHECK(CTIL_N(win_dxgi_presented)(0, 202) == 0, "pre-disjoint present failed");
	t_seq++;
	msc.stats_hr = DXGI_ERROR_FRAME_STATISTICS_DISJOINT;
	msc.stats.PresentCount = 0;
	prev_vb = t_vblanks;
	CTIL_N(host_win_pump)();
	msc.stats_hr = S_OK;
	msc.stats.PresentCount = 202;
	qpc.QuadPart += 166670;
	msc.stats.SyncQPCTime = qpc;
	CTIL_N(host_win_pump)();
	CHECK(t_vblanks == prev_vb, "DISJOINT must clear ring and not stamp pre-disjoint seq 202");

	/* 5. Named refusal when DXGI GetFrameStatistics fails */
	msc.stats_hr = DXGI_ERROR_UNSUPPORTED;
	prev_vb = t_vblanks;
	capture_stderr_begin();
	CHECK(CTIL_N(win_dxgi_presented)(0, 203) == -1, "expected -1 when GetFrameStatistics fails");
	t_seq++;
	capture_stderr_end(errbuf, sizeof errbuf);
	CHECK(t_vblanks == prev_vb, "fabricated frame_vblank on GetFrameStatistics failure");
	CHECK(strstr(errbuf, "GetFrameStatistics") != NULL && strstr(errbuf, "frame_vblank unavailable") != NULL,
	      "missing named refusal on GetFrameStatistics failure: %s", errbuf);

	/* 6. NULL detach Releases held reference cleanly; re-attach caller-owned swapchain for win_close check */
	CHECK(CTIL_N(win_dxgi_swapchain)(0, NULL) == 0 && msc.refcount == 1,
	      "swapchain NULL detach refcount %ld, want 1", (long)msc.refcount);
	memset(out_close_sc, 0, sizeof *out_close_sc);
	out_close_sc->lpVtbl = &mock_sc_vtbl;
	out_close_sc->media_iface.lpVtbl = &mock_media_vtbl;
	out_close_sc->out = NULL;
	out_close_sc->refcount = 1;
	out_close_sc->stats_hr = DXGI_ERROR_FRAME_STATISTICS_DISJOINT;
	CHECK(CTIL_N(win_dxgi_swapchain)(0, out_close_sc) == 0 && out_close_sc->refcount == 2,
	      "caller swapchain attach refcount %ld, want 2", (long)out_close_sc->refcount);
}
#endif

int main(void)
{
	setvbuf(stdout, NULL, _IONBF, 0);
#ifdef CTIL_WINDOW_GDI
	{
		char errbuf[2048];
		uint32_t *p;
		capture_stderr_begin();
		CHECK(CTIL_N(win_open)(0, 320, 240, CTIL_WIN_OPEN_PICTURE) == 0, "win_gdi open failed");
		p = CTIL_N(win_pic_begin)(0, 160, 120);
		CHECK(p != NULL, "win_gdi pic_begin failed");
		if (p) {
			memset(p, 0x42, 160u * 120u * 4u);
			CHECK(CTIL_N(win_pic_show)(0, 160, 120) == 0, "win_gdi pic_show failed");
		}
		CHECK(CTIL_N(win_dxgi_swapchain)(0, (void *)1) == -1, "win_gdi win_dxgi_swapchain must refuse");
		CHECK(CTIL_N(win_dxgi_presented)(0, 1) == -1, "win_gdi win_dxgi_presented must refuse");
		CHECK(CTIL_N(win_dxgi_tearing_supported)() == 0, "win_gdi tearing must be 0");
		{
			void *sc_out = NULL;
			CHECK(CTIL_N(win_dxgi_create_swapchain)(0, NULL, (void *)1, 320, 240, 0, 2, 1, 1,
								&sc_out, NULL, NULL) == -1,
			      "win_gdi win_dxgi_create_swapchain must refuse");
		}
		CHECK(CTIL_N(win_dxgi_waitable)(0) == NULL, "win_gdi waitable must be NULL");
		CHECK(CTIL_N(win_dxgi_present_flags)(0, 1) == 0u, "win_gdi present_flags must be 0");
		CHECK(CTIL_N(win_d3dkmt_wait_vblank)(0, NULL) == -1, "win_gdi win_d3dkmt_wait_vblank must refuse");
		CHECK(CTIL_N(win_d3dkmt_scanline)(0, NULL, NULL) == -1, "win_gdi win_d3dkmt_scanline must refuse");
		CTIL_N(win_close)(0);
		capture_stderr_end(errbuf, sizeof errbuf);
		CHECK(t_crtc_calls == 0, "win_gdi must not fabricate frame_crtc (%d calls)", t_crtc_calls);
		CHECK(t_vblanks == 0, "win_gdi must not fabricate frame_vblank (%llu calls)",
		      (unsigned long long)t_vblanks);
		CHECK(strstr(errbuf, "CTIL_WINDOW_GDI") != NULL && strstr(errbuf, "frame_crtc") != NULL &&
		      strstr(errbuf, "D3DKMTWaitForVerticalBlankEvent") != NULL &&
		      strstr(errbuf, "GetFrameStatistics") != NULL,
		      "win_gdi named refusal incomplete: %s", errbuf);
		printf("win_gdi named refusal: ok\n");
	}
#else
	{
		HWND hwnd;
		uint64_t t0, t1;
		int k;
		CHECK(CTIL_N(win_open)(0, 320, 240, CTIL_WIN_OPEN_PICTURE) == 0, "win_raw open failed");
		CHECK(t_crtc_calls == 1 && (t_crtc_said == 0 || t_crtc_said == 1),
		      "open frame_crtc called %d times, said %d", t_crtc_calls, t_crtc_said);
		printf("live frame_crtc on open: %d\n", t_crtc_said);
		if (CTIL_N(win_dxgi_hwnd)(0, (void **)&hwnd) == 0 && hwnd) {
			SetWindowPos(hwnd, HWND_TOPMOST, 0, 0, 0, 0,
				     SWP_NOMOVE | SWP_NOSIZE | SWP_NOACTIVATE | SWP_SHOWWINDOW);
			CTIL_N(host_win_pump)();
		}

		/* Live D3DKMTWaitForVerticalBlankEvent path in win_pic_show FIFO */
		t0 = CTIL_N(win_now_ns)();
		for (k = 0; k < 4; k++) {
			uint32_t *p = CTIL_N(win_pic_begin)(0, 160, 120);
			CHECK(p != NULL, "pic_begin %d failed", k);
			if (p)
				memset(p, 0x20 + k * 17, 160u * 120u * 4u);
			CHECK(CTIL_N(win_pic_show)(0, 160, 120) == 0, "pic_show %d failed", k);
			t_seq++;
			CTIL_N(host_win_pump)();
		}
		t1 = CTIL_N(win_now_ns)();
		CHECK(t_vblanks == 4, "D3DKMT path: expected 4 frame_vblank calls, got %llu",
		      (unsigned long long)t_vblanks);
		CHECK(t_vb_bad == 0, "D3DKMT path: %llu out-of-order or untagged frame_vblank calls",
		      (unsigned long long)t_vb_bad);
		CHECK(t_vb_seq == 3 && t_vb_msc == 4, "D3DKMT path: last seq %llu msc %llu, want 3 / 4",
		      (unsigned long long)t_vb_seq, (unsigned long long)t_vb_msc);
		CHECK(t_vb_ns >= t0 && t_vb_ns <= t1 && t_vb_ns == CTIL_N(host_win_stamp)(0, CTIL_WIN_STAMP_VSYNC),
		      "D3DKMT timestamp %llu not in [%llu, %llu] or != vsync stamp %llu",
		      (unsigned long long)t_vb_ns, (unsigned long long)t0, (unsigned long long)t1,
		      (unsigned long long)CTIL_N(host_win_stamp)(0, CTIL_WIN_STAMP_VSYNC));
		printf("live D3DKMTWaitForVerticalBlankEvent: 4 frames shown, 4 frame_vblank calls, MSC %llu\n",
		       (unsigned long long)t_vb_msc);
		{
			uint64_t vb_a = 0, vb_b = 0, sl_t0, sl_t1;
			int in_vb = -1;
			uint32_t sl = 0;
			CHECK(CTIL_N(win_d3dkmt_wait_vblank)(0, &vb_a) == 0 && vb_a > 0,
			      "win_d3dkmt_wait_vblank #1 failed");
			CHECK(CTIL_N(win_d3dkmt_wait_vblank)(0, &vb_b) == 0 && vb_b > vb_a,
			      "win_d3dkmt_wait_vblank #2 failed");
			sl_t0 = CTIL_N(win_now_ns)();
			CHECK(CTIL_N(win_d3dkmt_scanline)(0, &in_vb, &sl) == 0 && (in_vb == 0 || in_vb == 1),
			      "win_d3dkmt_scanline failed");
			sl_t1 = CTIL_N(win_now_ns)();
			printf("live D3DKMT hooks: vblank_period=%llu ns, scanline=%u in_vblank=%d (query %llu ns)\n",
			       (unsigned long long)(vb_b - vb_a), sl, in_vb, (unsigned long long)(sl_t1 - sl_t0));
		}
		{
			HWND hwnd_hide;
			if (CTIL_N(win_dxgi_hwnd)(0, (void **)&hwnd_hide) == 0 && hwnd_hide) {
				uint32_t *ph;
				uint64_t vb_hidden_before = t_vblanks;
				ShowWindow(hwnd_hide, SW_HIDE);
				CTIL_N(host_win_pump)();
				ph = CTIL_N(win_pic_begin)(0, 160, 120);
				CHECK(ph != NULL, "hidden pic_begin failed");
				if (ph)
					memset(ph, 0x33, 160u * 120u * 4u);
				CHECK(CTIL_N(win_pic_show)(0, 160, 120) == 0, "hidden pic_show failed");
				t_seq++;
				CTIL_N(host_win_pump)();
				CHECK(t_vblanks == vb_hidden_before,
				      "hidden window must skip D3DKMTWaitForVerticalBlankEvent (vb=%llu, before=%llu)",
				      (unsigned long long)t_vblanks, (unsigned long long)vb_hidden_before);
				ShowWindow(hwnd_hide, SW_SHOWNOACTIVATE);
				CTIL_N(host_win_pump)();
			}
		}
		CTIL_N(win_close)(0);

		/* Fresh window with no GDI DIB/StretchBlt before attaching a DXGI flip swapchain */
		{
			struct mock_sc close_sc;
			CHECK(CTIL_N(win_open)(0, 320, 240, 0) == 0, "win_raw reopen for DXGI failed");
			CHECK(CTIL_N(win_dxgi_hwnd)(0, (void **)&hwnd) == 0 && hwnd != NULL, "win_dxgi_hwnd failed");
			test_live_dxgi_swapchain(hwnd);
			test_mock_dxgi_modes_and_refusal(hwnd, &close_sc);
			CTIL_N(win_close)(0);
			CHECK(close_sc.refcount == 1, "win_close swapchain refcount %ld, want 1", (long)close_sc.refcount);
		}
		/* Live Win32 fit/placement regression (#5263): outer size held to work area, unmoved re-centres, moved clamps. */
		{
			MONITORINFO mi;
			RECT wr, wa;
			int32_t wx = 0, wy = 0;
			uint32_t wa_w, wa_h;
			CHECK(CTIL_N(win_open)(0, 320, 240, 0) == 0, "win_raw open for fit test failed");
			CHECK(CTIL_N(win_dxgi_hwnd)(0, (void **)&hwnd) == 0 && hwnd != NULL, "fit test hwnd failed");
			mi.cbSize = sizeof mi;
			if (hwnd && GetMonitorInfoW(MonitorFromWindow(hwnd, MONITOR_DEFAULTTONEAREST), &mi) &&
			    mi.rcWork.right > mi.rcWork.left && mi.rcWork.bottom > mi.rcWork.top) {
				wa = mi.rcWork;
				wa_w = (uint32_t)(wa.right - wa.left);
				wa_h = (uint32_t)(wa.bottom - wa.top);
				/* Grow via WANT_FIT to full work-area dimensions: outer frame must still fit & re-centre. */
				CTIL_N(host_win_want)(0, CTIL_WIN_WANT_FIT, (wa_w & 0xFFFFu) | ((wa_h & 0xFFFFu) << 16));
				CTIL_N(host_win_pump)();
				Sleep(50);
				CTIL_N(host_win_pump)();
				CHECK(GetWindowRect(hwnd, &wr), "fit GetWindowRect failed");
				CHECK(wr.left >= wa.left && wr.top >= wa.top &&
				      wr.right <= wa.right && wr.bottom <= wa.bottom,
				      "unmoved fit left work area: rect=(%ld,%ld,%ld,%ld) wa=(%ld,%ld,%ld,%ld)",
				      wr.left, wr.top, wr.right, wr.bottom, wa.left, wa.top, wa.right, wa.bottom);
				ctil_win_center_in_work_area((int32_t)wa.left, (int32_t)wa.top,
							     (int32_t)wa.right, (int32_t)wa.bottom,
							     (int32_t)(wr.right - wr.left), (int32_t)(wr.bottom - wr.top),
							     &wx, &wy);
				CHECK(wr.left == wx && wr.top == wy,
				      "unmoved fit not re-centred: got (%ld,%ld), want (%d,%d)",
				      wr.left, wr.top, wx, wy);

				/* Shrink, move near bottom-right (simulating user drag), then grow: must clamp, not re-centre. */
				CTIL_N(host_win_want)(0, CTIL_WIN_WANT_FIT, 320u | (240u << 16));
				CTIL_N(host_win_pump)();
				Sleep(50);
				CTIL_N(host_win_pump)();
				if (wa_w > 700 && wa_h > 550) {
					SetWindowPos(hwnd, NULL, wa.right - 360, wa.bottom - 300, 0, 0,
						     SWP_NOSIZE | SWP_NOZORDER | SWP_NOACTIVATE);
					Sleep(50);
					CTIL_N(host_win_pump)();
					CTIL_N(host_win_want)(0, CTIL_WIN_WANT_FIT, 640u | (480u << 16));
					CTIL_N(host_win_pump)();
					Sleep(50);
					CTIL_N(host_win_pump)();
					CHECK(GetWindowRect(hwnd, &wr), "moved fit GetWindowRect failed");
					CHECK(wr.left >= wa.left && wr.top >= wa.top &&
					      wr.right <= wa.right && wr.bottom <= wa.bottom,
					      "moved fit left work area: rect=(%ld,%ld,%ld,%ld) wa=(%ld,%ld,%ld,%ld)",
					      wr.left, wr.top, wr.right, wr.bottom, wa.left, wa.top, wa.right, wa.bottom);
					CHECK(wr.right == wa.right && wr.bottom == wa.bottom,
					      "moved fit should clamp to bottom-right edge: rect=(%ld,%ld,%ld,%ld) wa=(%ld,%ld,%ld,%ld)",
					      wr.left, wr.top, wr.right, wr.bottom, wa.left, wa.top, wa.right, wa.bottom);
				}
			}
			CTIL_N(win_close)(0);

			/* Oversized initial open must also clamp outer size to work area. */
			CHECK(CTIL_N(win_open)(0, 4000, 3000, 0) == 0, "win_raw oversized open failed");
			CHECK(CTIL_N(win_dxgi_hwnd)(0, (void **)&hwnd) == 0 && hwnd != NULL, "oversized hwnd failed");
			if (hwnd && GetMonitorInfoW(MonitorFromWindow(hwnd, MONITOR_DEFAULTTONEAREST), &mi) &&
			    mi.rcWork.right > mi.rcWork.left && mi.rcWork.bottom > mi.rcWork.top) {
				wa = mi.rcWork;
				CHECK(GetWindowRect(hwnd, &wr), "oversized GetWindowRect failed");
				CHECK(wr.left >= wa.left && wr.top >= wa.top &&
				      wr.right <= wa.right && wr.bottom <= wa.bottom,
				      "oversized open left work area: rect=(%ld,%ld,%ld,%ld) wa=(%ld,%ld,%ld,%ld)",
				      wr.left, wr.top, wr.right, wr.bottom, wa.left, wa.top, wa.right, wa.bottom);
			}
			CTIL_N(win_close)(0);
			printf("live win32 fit/placement: ok\n");
		}
		CHECK(t_vblanks > 0, "missing vblanks check sanity");
	}
#endif
	printf("winframe: %s\n", failed ? "FAILED" : "ok");
	return failed != 0;
}
