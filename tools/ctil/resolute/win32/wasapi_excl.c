/* wasapi_excl.c - Windows WASAPI exclusive event-driven audio host (XSPE_AUDIO_HOST=wasapi_excl).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Plain C over COM IAudioClient (AUDCLNT_SHAREMODE_EXCLUSIVE + AUDCLNT_STREAMFLAGS_EVENTCALLBACK) +
 * IAudioRenderClient + IAudioClock + MMCSS "Pro Audio". Bypasses the Windows Audio Engine mixer
 * and resampler completely, handling AUDCLNT_E_BUFFER_SIZE_NOT_ALIGNED re-alignment per Microsoft docs.
 * Links ole32 and avrt alone (all GUIDs defined locally; no SDL 3, no -luuid).
 * References: [MS-WASAPI-EXCL], [MS-MMCSS] in docs/refs.md.
 */
#define COBJMACROS
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <objbase.h>
#include <mmreg.h>
#include <mmdeviceapi.h>
#include <audioclient.h>
#include <avrt.h>

#include <stdio.h>
#include <string.h>

#include "wasapi_excl.h"

static const GUID we_clsid_mmdev_enum = {
	0xbcde0395u, 0xe52fu, 0x467cu, { 0x8eu, 0x3du, 0xc4u, 0x57u, 0x92u, 0x91u, 0x69u, 0x2eu }
};
static const GUID we_iid_mmdev_enum = {
	0xa95664d2u, 0x9614u, 0x4f35u, { 0xa7u, 0x46u, 0xdeu, 0x8du, 0xb6u, 0x36u, 0x17u, 0xe6u }
};
static const GUID we_iid_audio_client = {
	0x1cb9ad4cu, 0xdbfau, 0x4c32u, { 0xb1u, 0x78u, 0xc2u, 0xf5u, 0x68u, 0xa7u, 0x03u, 0xb2u }
};
static const GUID we_iid_render_client = {
	0xf294acfcu, 0x3146u, 0x4483u, { 0xa7u, 0xbfu, 0xadu, 0xdcu, 0xa7u, 0xc2u, 0x60u, 0xe2u }
};
static const GUID we_iid_audio_clock = {
	0xcd63314fu, 0x3fbau, 0x4a1bu, { 0x81u, 0x2cu, 0xefu, 0x96u, 0x35u, 0x87u, 0x28u, 0xe7u }
};
static const GUID we_subfmt_pcm = {
	0x00000001u, 0x0000u, 0x0010u, { 0x80u, 0x00u, 0x00u, 0xaau, 0x00u, 0x38u, 0x9bu, 0x71u }
};
static const GUID we_subfmt_ieee_float = {
	0x00000003u, 0x0000u, 0x0010u, { 0x80u, 0x00u, 0x00u, 0xaau, 0x00u, 0x38u, 0x9bu, 0x71u }
};

#ifndef AUDCLNT_E_DEVICE_INVALIDATED
#define AUDCLNT_E_DEVICE_INVALIDATED ((HRESULT)0x88890004L)
#endif
#ifndef AUDCLNT_E_DEVICE_IN_USE
#define AUDCLNT_E_DEVICE_IN_USE ((HRESULT)0x8889000AL)
#endif
#ifndef AUDCLNT_E_EXCLUSIVE_MODE_NOT_ALLOWED
#define AUDCLNT_E_EXCLUSIVE_MODE_NOT_ALLOWED ((HRESULT)0x8889000EL)
#endif
#ifndef AUDCLNT_E_BUFFER_SIZE_NOT_ALIGNED
#define AUDCLNT_E_BUFFER_SIZE_NOT_ALIGNED ((HRESULT)0x88890019L)
#endif
#ifndef AUDCLNT_E_SERVICE_NOT_RUNNING
#define AUDCLNT_E_SERVICE_NOT_RUNNING ((HRESULT)0x8889001DL)
#endif
#ifndef E_NOTFOUND
#define E_NOTFOUND ((HRESULT)0x80070490L)
#endif

static int we_fail(struct wasapi_excl_out *o, const char *what, HRESULT hr)
{
	const char *hint = "";
	if (hr == E_NOTFOUND)
		hint = " (no audio render endpoint)";
	else if (hr == AUDCLNT_E_SERVICE_NOT_RUNNING)
		hint = " (Windows Audio service not running)";
	else if (hr == AUDCLNT_E_DEVICE_INVALIDATED)
		hint = " (audio device invalidated)";
	else if (hr == AUDCLNT_E_DEVICE_IN_USE)
		hint = " (exclusive mode device in use)";
	else if (hr == AUDCLNT_E_EXCLUSIVE_MODE_NOT_ALLOWED)
		hint = " (exclusive mode disabled on endpoint)";
	snprintf(o->why, sizeof o->why, "%s: 0x%08lx%s", what, (unsigned long)(uint32_t)hr, hint);
	return -1;
}

static const char *we_fmt_name(uint32_t fmt)
{
	switch (fmt) {
	case WINAUD_FMT_F32: return "f32le";
	case WINAUD_FMT_S16: return "s16le";
	case WINAUD_FMT_S24: return "s24le";
	case WINAUD_FMT_S32: return "s32le";
	default: return "unknown";
	}
}

static void we_fill_wfx(WAVEFORMATEXTENSIBLE *ext, uint32_t rate, uint32_t ch, uint32_t bits,
			uint32_t valid_bits, int is_float)
{
	memset(ext, 0, sizeof *ext);
	ext->Format.wFormatTag = WAVE_FORMAT_EXTENSIBLE;
	ext->Format.nChannels = (WORD)ch;
	ext->Format.nSamplesPerSec = rate;
	ext->Format.wBitsPerSample = (WORD)bits;
	ext->Format.nBlockAlign = (WORD)(ch * (bits / 8u));
	ext->Format.nAvgBytesPerSec = rate * ext->Format.nBlockAlign;
	ext->Format.cbSize = 22;
	ext->Samples.wValidBitsPerSample = (WORD)valid_bits;
	ext->dwChannelMask = (ch == 1u) ? SPEAKER_FRONT_CENTER : (SPEAKER_FRONT_LEFT | SPEAKER_FRONT_RIGHT);
	ext->SubFormat = is_float ? we_subfmt_ieee_float : we_subfmt_pcm;
}

static int we_negotiate_format(IAudioClient *client, uint32_t want_rate, WAVEFORMATEXTENSIBLE *out_wfx,
			       uint32_t *out_fmt)
{
	static const struct {
		uint32_t bits;
		uint32_t valid;
		int is_float;
		uint32_t fmt;
	} fmts[] = {
		{ 16, 16, 0, WINAUD_FMT_S16 },
		{ 32, 24, 0, WINAUD_FMT_S32 },
		{ 32, 32, 0, WINAUD_FMT_S32 },
		{ 24, 24, 0, WINAUD_FMT_S24 },
		{ 32, 32, 1, WINAUD_FMT_F32 }
	};
	uint32_t rates[3];
	uint32_t nr = 0, ri, fi;
	WAVEFORMATEX *mix = NULL;

	if (want_rate > 0)
		rates[nr++] = want_rate;
	if (SUCCEEDED(IAudioClient_GetMixFormat(client, &mix)) && mix) {
		uint32_t mr = (uint32_t)mix->nSamplesPerSec;
		CoTaskMemFree(mix);
		if (mr > 0 && (nr == 0 || rates[0] != mr))
			rates[nr++] = mr;
	}
	if (nr == 0 || (rates[0] != 48000u && (nr < 2 || rates[1] != 48000u)))
		rates[nr++] = 48000u;

	for (ri = 0; ri < nr; ri++) {
		for (fi = 0; fi < (uint32_t)(sizeof fmts / sizeof fmts[0]); fi++) {
			WAVEFORMATEXTENSIBLE cand;
			HRESULT hr;
			we_fill_wfx(&cand, rates[ri], 2u, fmts[fi].bits, fmts[fi].valid, fmts[fi].is_float);
			hr = IAudioClient_IsFormatSupported(client, AUDCLNT_SHAREMODE_EXCLUSIVE,
							    &cand.Format, NULL);
			if (hr == S_OK) {
				*out_wfx = cand;
				*out_fmt = fmts[fi].fmt;
				return 0;
			}
		}
	}
	return -1;
}

void wasapi_excl_close(struct wasapi_excl_out *o)
{
	if (!o)
		return;
	if (o->client) {
		IAudioClient *client = (IAudioClient *)o->client;
		if (o->begun && o->render) {
			IAudioRenderClient_ReleaseBuffer((IAudioRenderClient *)o->render, 0, 0);
			o->begun = 0;
		}
		if (o->started)
			IAudioClient_Stop(client);
		if (o->clock) {
			IAudioClock_Release((IAudioClock *)o->clock);
			o->clock = NULL;
		}
		if (o->render) {
			IAudioRenderClient_Release((IAudioRenderClient *)o->render);
			o->render = NULL;
		}
		IAudioClient_Release(client);
		o->client = NULL;
	}
	if (o->ev) {
		CloseHandle((HANDLE)o->ev);
		o->ev = NULL;
	}
	if (o->mmcss) {
		AvRevertMmThreadCharacteristics((HANDLE)o->mmcss);
		o->mmcss = NULL;
	}
	if (o->com_init) {
		CoUninitialize();
		o->com_init = 0;
	}
	o->started = 0;
}

int wasapi_excl_open(struct wasapi_excl_out *o, const char *dev, uint32_t want_rate,
		     uint32_t want_period, uint32_t want_periods)
{
	IMMDeviceEnumerator *enumerator = NULL;
	IMMDevice *device = NULL;
	IAudioClient *client = NULL;
	IAudioRenderClient *render = NULL;
	IAudioClock *clock = NULL;
	WAVEFORMATEXTENSIBLE wfx;
	REFERENCE_TIME def_hns = 0, min_hns = 0, hns = 0;
	UINT32 buf_frames = 0;
	UINT64 clk_freq = 0;
	LARGE_INTEGER qf;
	HANDLE ev = NULL;
	DWORD task_idx = 0;
	uint32_t fmt = WINAUD_FMT_S16;
	HRESULT hr;

	(void)want_periods;
	memset(o, 0, sizeof *o);
	if (QueryPerformanceFrequency(&qf))
		o->qpc_freq = (uint64_t)qf.QuadPart;

	hr = CoInitializeEx(NULL, COINIT_MULTITHREADED);
	if (hr == S_OK || hr == S_FALSE) {
		o->com_init = 1;
	} else if (hr != RPC_E_CHANGED_MODE) {
		return we_fail(o, "CoInitializeEx", hr);
	}

	hr = CoCreateInstance(&we_clsid_mmdev_enum, NULL, CLSCTX_ALL,
			      &we_iid_mmdev_enum, (void **)&enumerator);
	if (FAILED(hr) || !enumerator) {
		we_fail(o, "CoCreateInstance(MMDeviceEnumerator)", hr);
		goto err;
	}

	if (dev && *dev) {
		WCHAR wid[256];
		int wn = MultiByteToWideChar(CP_UTF8, 0, dev, -1, wid, 256);
		if (wn <= 0) {
			snprintf(o->why, sizeof o->why, "invalid device id: %s", dev);
			goto err;
		}
		hr = IMMDeviceEnumerator_GetDevice(enumerator, wid, &device);
	} else {
		hr = IMMDeviceEnumerator_GetDefaultAudioEndpoint(enumerator, eRender, eConsole, &device);
	}
	IMMDeviceEnumerator_Release(enumerator);
	enumerator = NULL;
	if (FAILED(hr) || !device) {
		we_fail(o, dev && *dev ? "GetDevice" : "GetDefaultAudioEndpoint", hr);
		goto err;
	}

	hr = IMMDevice_Activate(device, &we_iid_audio_client, CLSCTX_ALL, NULL, (void **)&client);
	if (FAILED(hr) || !client) {
		we_fail(o, "IMMDevice::Activate(IAudioClient)", hr);
		goto err;
	}

	if (we_negotiate_format(client, want_rate, &wfx, &fmt) != 0) {
		snprintf(o->why, sizeof o->why, "no supported exclusive-mode PCM/float format");
		goto err;
	}

	hr = IAudioClient_GetDevicePeriod(client, &def_hns, &min_hns);
	if (FAILED(hr) || min_hns <= 0)
		min_hns = 30000; /* 3 ms fallback */

	if (want_period > 0) {
		hns = (REFERENCE_TIME)(((uint64_t)want_period * 10000000u + wfx.Format.nSamplesPerSec / 2u) /
				       wfx.Format.nSamplesPerSec);
		if (hns < min_hns)
			hns = min_hns;
	} else {
		hns = min_hns;
	}

	hr = IAudioClient_Initialize(client, AUDCLNT_SHAREMODE_EXCLUSIVE, AUDCLNT_STREAMFLAGS_EVENTCALLBACK,
				     hns, hns, &wfx.Format, NULL);
	if (hr == AUDCLNT_E_BUFFER_SIZE_NOT_ALIGNED) {
		/* Microsoft docs alignment retry: query aligned frame count, re-activate IAudioClient. */
		UINT32 aligned = 0;
		hr = IAudioClient_GetBufferSize(client, &aligned);
		if (FAILED(hr) || aligned == 0) {
			we_fail(o, "IAudioClient::GetBufferSize(align)", hr);
			goto err;
		}
		IAudioClient_Release(client);
		client = NULL;
		hns = (REFERENCE_TIME)(((uint64_t)aligned * 10000000u + wfx.Format.nSamplesPerSec / 2u) /
				       wfx.Format.nSamplesPerSec);
		hr = IMMDevice_Activate(device, &we_iid_audio_client, CLSCTX_ALL, NULL, (void **)&client);
		if (FAILED(hr) || !client) {
			we_fail(o, "IMMDevice::Activate(retry)", hr);
			goto err;
		}
		hr = IAudioClient_Initialize(client, AUDCLNT_SHAREMODE_EXCLUSIVE,
					     AUDCLNT_STREAMFLAGS_EVENTCALLBACK, hns, hns, &wfx.Format, NULL);
	}
	IMMDevice_Release(device);
	device = NULL;
	if (FAILED(hr)) {
		we_fail(o, "IAudioClient::Initialize(EXCLUSIVE)", hr);
		goto err;
	}

	ev = CreateEventW(NULL, FALSE, FALSE, NULL);
	if (!ev) {
		we_fail(o, "CreateEventW", HRESULT_FROM_WIN32(GetLastError()));
		goto err;
	}
	hr = IAudioClient_SetEventHandle(client, ev);
	if (FAILED(hr)) {
		we_fail(o, "IAudioClient::SetEventHandle", hr);
		goto err;
	}

	hr = IAudioClient_GetBufferSize(client, &buf_frames);
	if (FAILED(hr) || buf_frames == 0) {
		we_fail(o, "IAudioClient::GetBufferSize", hr);
		goto err;
	}

	hr = IAudioClient_GetService(client, &we_iid_render_client, (void **)&render);
	if (FAILED(hr) || !render) {
		we_fail(o, "IAudioClient::GetService(IAudioRenderClient)", hr);
		goto err;
	}

	if (SUCCEEDED(IAudioClient_GetService(client, &we_iid_audio_clock, (void **)&clock)) && clock) {
		if (FAILED(IAudioClock_GetFrequency(clock, &clk_freq)) || clk_freq == 0) {
			IAudioClock_Release(clock);
			clock = NULL;
			clk_freq = 0;
		}
	}

	o->mmcss = (void *)AvSetMmThreadCharacteristicsW(L"Pro Audio", &task_idx);

	o->client = client;
	o->render = render;
	o->clock = clock;
	o->clock_freq = (uint64_t)clk_freq;
	o->ev = ev;
	o->rate = (uint32_t)wfx.Format.nSamplesPerSec;
	o->channels = (uint32_t)wfx.Format.nChannels;
	o->fmt = fmt;
	o->buf_frames = (uint32_t)buf_frames;
	o->period = (uint32_t)buf_frames;
	o->periods = 2u;
	o->ring_frames = o->period * 2u;
	return 0;

err:
	if (clock)
		IAudioClock_Release(clock);
	if (render)
		IAudioRenderClient_Release(render);
	if (client)
		IAudioClient_Release(client);
	if (device)
		IMMDevice_Release(device);
	if (enumerator)
		IMMDeviceEnumerator_Release(enumerator);
	if (ev)
		CloseHandle(ev);
	if (o->com_init) {
		CoUninitialize();
		o->com_init = 0;
	}
	return -1;
}

static uint64_t we_clock_played(struct wasapi_excl_out *o)
{
	UINT64 pos = 0;
	if (!o || !o->clock || !o->clock_freq)
		return o ? o->played : 0;
	if (SUCCEEDED(IAudioClock_GetPosition((IAudioClock *)o->clock, &pos, NULL))) {
		uint64_t frames = (pos * o->rate) / o->clock_freq;
		if (frames > o->written)
			frames = o->written;
		if (frames > o->played)
			o->played = frames;
	}
	return o->played;
}

void *wasapi_excl_begin(struct wasapi_excl_out *o, uint32_t frames)
{
	BYTE *ptr = NULL;
	HRESULT hr;
	if (!o || !o->client || !o->render || o->stalled || o->begun || frames == 0)
		return NULL;
	if (frames > o->buf_frames)
		frames = o->buf_frames;
	if (o->started && o->last_commit_qpc && o->qpc_freq) {
		LARGE_INTEGER now;
		if (QueryPerformanceCounter(&now)) {
			uint64_t dt_us = ((uint64_t)now.QuadPart - o->last_commit_qpc) * 1000000u / o->qpc_freq;
			uint64_t ring_us = ((uint64_t)o->ring_frames * 1000000u) / (o->rate ? o->rate : 48000u);
			if (dt_us > ring_us + 5000u)
				o->underruns++;
		}
	}
	hr = IAudioRenderClient_GetBuffer((IAudioRenderClient *)o->render, frames, &ptr);
	if (FAILED(hr) || !ptr) {
		if (hr == AUDCLNT_E_DEVICE_INVALIDATED) {
			we_fail(o, "IAudioRenderClient::GetBuffer", hr);
			o->stalled = 1;
		}
		return NULL;
	}
	o->begun = 1;
	o->begun_frames = frames;
	return (void *)ptr;
}

int wasapi_excl_commit(struct wasapi_excl_out *o, uint32_t frames)
{
	HRESULT hr;
	LARGE_INTEGER now;
	if (!o || !o->client || !o->render || !o->begun)
		return -1;
	hr = IAudioRenderClient_ReleaseBuffer((IAudioRenderClient *)o->render, frames, 0);
	o->begun = 0;
	o->begun_frames = 0;
	if (FAILED(hr)) {
		if (hr == AUDCLNT_E_DEVICE_INVALIDATED) {
			we_fail(o, "IAudioRenderClient::ReleaseBuffer", hr);
			o->stalled = 1;
		}
		return -1;
	}
	o->written += frames;
	if (QueryPerformanceCounter(&now))
		o->last_commit_qpc = (uint64_t)now.QuadPart;
	if (!o->started) {
		hr = IAudioClient_Start((IAudioClient *)o->client);
		if (FAILED(hr)) {
			we_fail(o, "IAudioClient::Start", hr);
			o->stalled = 1;
			return -1;
		}
		o->started = 1;
	}
	return 0;
}

uint64_t wasapi_excl_played(struct wasapi_excl_out *o)
{
	if (!o || !o->client)
		return 0;
	if (o->stalled) {
		o->played = o->written;
		return o->played + o->dropped;
	}
	if (o->clock) {
		we_clock_played(o);
	} else {
		UINT32 pad = 0;
		if (SUCCEEDED(IAudioClient_GetCurrentPadding((IAudioClient *)o->client, &pad))) {
			uint64_t p = o->written > pad ? o->written - pad : 0;
			if (p > o->played)
				o->played = p;
		}
	}
	return o->played + o->dropped;
}

uint64_t wasapi_excl_wait(struct wasapi_excl_out *o, uint64_t want_frames, uint32_t timeout_ms)
{
	ULONGLONG start, now;
	uint64_t cur;
	if (!o || !o->client || o->stalled)
		return wasapi_excl_played(o);
	cur = wasapi_excl_played(o);
	if (cur >= want_frames)
		return cur;
	start = GetTickCount64();
	for (;;) {
		uint32_t rem;
		DWORD wr;
		now = GetTickCount64();
		if (now - start >= (ULONGLONG)timeout_ms)
			break;
		rem = (uint32_t)((ULONGLONG)timeout_ms - (now - start));
		wr = WaitForSingleObject((HANDLE)o->ev, rem < 20u ? rem : 20u);
		if (wr == WAIT_OBJECT_0 && !o->clock) {
			/* Each exclusive event signals one DMA half-buffer consumed. */
			uint64_t next = o->played + o->period;
			if (next > o->written)
				next = o->written;
			o->played = next;
		}
		cur = wasapi_excl_played(o);
		if (cur >= want_frames || o->stalled)
			break;
	}
	return cur;
}

int wasapi_excl_delay(struct wasapi_excl_out *o)
{
	if (!o || !o->client || o->stalled)
		return -1;
	if (o->clock) {
		uint64_t p = we_clock_played(o);
		return (int)(o->written > p ? o->written - p : 0);
	}
	{
		UINT32 pad = 0;
		if (FAILED(IAudioClient_GetCurrentPadding((IAudioClient *)o->client, &pad)))
			return -1;
		return (int)pad;
	}
}

uint32_t wasapi_excl_write_48k_s16(struct wasapi_excl_out *o, const int16_t *pcm, uint32_t frames,
				   uint32_t max_queued_ms)
{
	uint32_t done = 0;
	(void)max_queued_ms;
	if (!o || !o->client || !o->render || o->stalled || frames == 0)
		return 0;
	/* In exclusive event-driven mode, each GetBuffer must be the exact DMA period size;
	 * write complete periods and drop partial tails if non-blocking. */
	while (done + o->period <= frames) {
		void *dst = wasapi_excl_begin(o, o->period);
		struct winaud_ring ring;
		uint32_t i;
		if (!dst)
			break;
		ring.cur = dst;
		ring.fmt = o->fmt;
		ring.chans = o->channels;
		for (i = 0; i < o->period; i++)
			winaud_ring_store(&ring, i, pcm[2u * (done + i)], pcm[2u * (done + i) + 1u]);
		if (wasapi_excl_commit(o, o->period) != 0)
			break;
		done += o->period;
	}
	return done;
}

void wasapi_excl_describe(const struct wasapi_excl_out *o, char *s, size_t n)
{
	if (!o || !s || n == 0)
		return;
	snprintf(s, n, "%u Hz %uch %s, exclusive DMA period %u frames (2x=%u), MMCSS=%s",
		 (unsigned)o->rate, (unsigned)o->channels, we_fmt_name(o->fmt),
		 (unsigned)o->period, (unsigned)o->ring_frames,
		 o->mmcss ? "Pro Audio" : "none");
}
