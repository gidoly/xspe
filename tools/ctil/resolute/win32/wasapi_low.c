/* wasapi_low.c - Windows WASAPI low-latency shared-mode audio host (XSPE_AUDIO_HOST=wasapi_low).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Plain C over COM IAudioClient3::GetSharedModeEnginePeriod + InitializeSharedAudioStream +
 * AUDCLNT_STREAMFLAGS_EVENTCALLBACK + MMCSS AvSetMmThreadCharacteristicsW("Pro Audio").
 * Links ole32 and avrt alone (all GUIDs defined locally; no SDL 3, no -luuid).
 * References: [MS-WASAPI-LOWLAT], [MS-MMCSS] in docs/refs.md.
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

#include "wasapi_low.h"

static const GUID wl_clsid_mmdev_enum = {
	0xbcde0395u, 0xe52fu, 0x467cu, { 0x8eu, 0x3du, 0xc4u, 0x57u, 0x92u, 0x91u, 0x69u, 0x2eu }
};
static const GUID wl_iid_mmdev_enum = {
	0xa95664d2u, 0x9614u, 0x4f35u, { 0xa7u, 0x46u, 0xdeu, 0x8du, 0xb6u, 0x36u, 0x17u, 0xe6u }
};
static const GUID wl_iid_audio_client3 = {
	0x7ed4ee07u, 0x8e67u, 0x4cd4u, { 0x8cu, 0x1au, 0x2bu, 0x7au, 0x59u, 0x87u, 0xadu, 0x42u }
};
static const GUID wl_iid_render_client = {
	0xf294acfcu, 0x3146u, 0x4483u, { 0xa7u, 0xbfu, 0xadu, 0xdcu, 0xa7u, 0xc2u, 0x60u, 0xe2u }
};
static const GUID wl_subfmt_pcm = {
	0x00000001u, 0x0000u, 0x0010u, { 0x80u, 0x00u, 0x00u, 0xaau, 0x00u, 0x38u, 0x9bu, 0x71u }
};
static const GUID wl_subfmt_ieee_float = {
	0x00000003u, 0x0000u, 0x0010u, { 0x80u, 0x00u, 0x00u, 0xaau, 0x00u, 0x38u, 0x9bu, 0x71u }
};

#ifndef AUDCLNT_E_DEVICE_INVALIDATED
#define AUDCLNT_E_DEVICE_INVALIDATED ((HRESULT)0x88890004L)
#endif
#ifndef AUDCLNT_E_SERVICE_NOT_RUNNING
#define AUDCLNT_E_SERVICE_NOT_RUNNING ((HRESULT)0x8889001DL)
#endif
#ifndef E_NOTFOUND
#define E_NOTFOUND ((HRESULT)0x80070490L)
#endif

static int wl_fail(struct wasapi_low_out *o, const char *what, HRESULT hr)
{
	const char *hint = "";
	if (hr == E_NOTFOUND)
		hint = " (no audio render endpoint)";
	else if (hr == AUDCLNT_E_SERVICE_NOT_RUNNING)
		hint = " (Windows Audio service not running)";
	else if (hr == AUDCLNT_E_DEVICE_INVALIDATED)
		hint = " (audio device invalidated)";
	else if (hr == E_NOINTERFACE)
		hint = " (IAudioClient3 requires Windows 10+)";
	snprintf(o->why, sizeof o->why, "%s: 0x%08lx%s", what, (unsigned long)(uint32_t)hr, hint);
	return -1;
}

static int wl_parse_format(const WAVEFORMATEX *wfx, uint32_t *out_fmt)
{
	if (!wfx || wfx->nChannels == 0 || wfx->nSamplesPerSec == 0)
		return -1;
	if (wfx->wFormatTag == WAVE_FORMAT_IEEE_FLOAT && wfx->wBitsPerSample == 32) {
		*out_fmt = WINAUD_FMT_F32;
		return 0;
	}
	if (wfx->wFormatTag == WAVE_FORMAT_PCM) {
		if (wfx->wBitsPerSample == 16) {
			*out_fmt = WINAUD_FMT_S16;
			return 0;
		}
		if (wfx->wBitsPerSample == 24) {
			*out_fmt = WINAUD_FMT_S24;
			return 0;
		}
		if (wfx->wBitsPerSample == 32) {
			*out_fmt = WINAUD_FMT_S32;
			return 0;
		}
		return -1;
	}
	if (wfx->wFormatTag == WAVE_FORMAT_EXTENSIBLE && wfx->cbSize >= 22) {
		const WAVEFORMATEXTENSIBLE *ext = (const WAVEFORMATEXTENSIBLE *)wfx;
		if (memcmp(&ext->SubFormat, &wl_subfmt_ieee_float, sizeof(GUID)) == 0 &&
		    wfx->wBitsPerSample == 32) {
			*out_fmt = WINAUD_FMT_F32;
			return 0;
		}
		if (memcmp(&ext->SubFormat, &wl_subfmt_pcm, sizeof(GUID)) == 0) {
			if (wfx->wBitsPerSample == 16) {
				*out_fmt = WINAUD_FMT_S16;
				return 0;
			}
			if (wfx->wBitsPerSample == 24) {
				*out_fmt = WINAUD_FMT_S24;
				return 0;
			}
			if (wfx->wBitsPerSample == 32) {
				*out_fmt = WINAUD_FMT_S32;
				return 0;
			}
		}
	}
	return -1;
}

static const char *wl_fmt_name(uint32_t fmt)
{
	switch (fmt) {
	case WINAUD_FMT_F32: return "f32le";
	case WINAUD_FMT_S16: return "s16le";
	case WINAUD_FMT_S24: return "s24le";
	case WINAUD_FMT_S32: return "s32le";
	default: return "unknown";
	}
}

void wasapi_low_close(struct wasapi_low_out *o)
{
	if (!o)
		return;
	if (o->client) {
		IAudioClient3 *client = (IAudioClient3 *)o->client;
		if (o->begun && o->render) {
			IAudioRenderClient_ReleaseBuffer((IAudioRenderClient *)o->render, 0, 0);
			o->begun = 0;
		}
		if (o->started)
			IAudioClient3_Stop(client);
		if (o->render) {
			IAudioRenderClient_Release((IAudioRenderClient *)o->render);
			o->render = NULL;
		}
		IAudioClient3_Release(client);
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

int wasapi_low_open(struct wasapi_low_out *o, const char *dev, uint32_t want_rate,
		    uint32_t want_period, uint32_t want_periods)
{
	IMMDeviceEnumerator *enumerator = NULL;
	IMMDevice *device = NULL;
	IAudioClient3 *client = NULL;
	IAudioRenderClient *render = NULL;
	WAVEFORMATEX *mix_fmt = NULL;
	UINT32 def_p = 0, fund_p = 0, min_p = 0, max_p = 0, req_p = 0, buf_frames = 0;
	HANDLE ev = NULL;
	DWORD task_idx = 0;
	HRESULT hr;
	uint32_t fmt = WINAUD_FMT_F32;

	(void)want_rate;
	(void)want_periods;
	memset(o, 0, sizeof *o);

	hr = CoInitializeEx(NULL, COINIT_MULTITHREADED);
	if (hr == S_OK || hr == S_FALSE) {
		o->com_init = 1;
	} else if (hr != RPC_E_CHANGED_MODE) {
		return wl_fail(o, "CoInitializeEx", hr);
	}

	hr = CoCreateInstance(&wl_clsid_mmdev_enum, NULL, CLSCTX_ALL,
			      &wl_iid_mmdev_enum, (void **)&enumerator);
	if (FAILED(hr) || !enumerator) {
		wl_fail(o, "CoCreateInstance(MMDeviceEnumerator)", hr);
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
		wl_fail(o, dev && *dev ? "GetDevice" : "GetDefaultAudioEndpoint", hr);
		goto err;
	}

	hr = IMMDevice_Activate(device, &wl_iid_audio_client3, CLSCTX_ALL, NULL, (void **)&client);
	IMMDevice_Release(device);
	device = NULL;
	if (FAILED(hr) || !client) {
		wl_fail(o, "IMMDevice::Activate(IAudioClient3)", hr);
		goto err;
	}

	hr = IAudioClient3_GetMixFormat(client, &mix_fmt);
	if (FAILED(hr) || !mix_fmt) {
		wl_fail(o, "IAudioClient3::GetMixFormat", hr);
		goto err;
	}

	if (wl_parse_format(mix_fmt, &fmt) != 0) {
		snprintf(o->why, sizeof o->why, "unsupported mix format tag=0x%x bits=%u ch=%u",
			 (unsigned)mix_fmt->wFormatTag, (unsigned)mix_fmt->wBitsPerSample,
			 (unsigned)mix_fmt->nChannels);
		goto err;
	}

	hr = IAudioClient3_GetSharedModeEnginePeriod(client, mix_fmt, &def_p, &fund_p, &min_p, &max_p);
	if (FAILED(hr) || min_p == 0) {
		wl_fail(o, "IAudioClient3::GetSharedModeEnginePeriod", hr);
		goto err;
	}

	/* Default to the lowest supported shared-mode engine period; if the caller asked for a
	 * specific period, clamp to [min_p, max_p] and align to fund_p. */
	if (want_period == 0) {
		req_p = min_p;
	} else {
		req_p = want_period;
		if (req_p < min_p)
			req_p = min_p;
		if (req_p > max_p)
			req_p = max_p;
		if (fund_p > 1u) {
			req_p = ((req_p + fund_p - 1u) / fund_p) * fund_p;
			if (req_p > max_p)
				req_p = (max_p / fund_p) * fund_p;
			if (req_p < min_p)
				req_p = min_p;
		}
	}

	hr = IAudioClient3_InitializeSharedAudioStream(client, AUDCLNT_STREAMFLAGS_EVENTCALLBACK,
						       req_p, mix_fmt, NULL);
	if (FAILED(hr)) {
		wl_fail(o, "IAudioClient3::InitializeSharedAudioStream", hr);
		goto err;
	}

	o->rate = (uint32_t)mix_fmt->nSamplesPerSec;
	o->channels = (uint32_t)mix_fmt->nChannels;
	CoTaskMemFree(mix_fmt);
	mix_fmt = NULL;

	ev = CreateEventW(NULL, FALSE, FALSE, NULL);
	if (!ev) {
		wl_fail(o, "CreateEventW", HRESULT_FROM_WIN32(GetLastError()));
		goto err;
	}
	hr = IAudioClient3_SetEventHandle(client, ev);
	if (FAILED(hr)) {
		wl_fail(o, "IAudioClient3::SetEventHandle", hr);
		goto err;
	}

	hr = IAudioClient3_GetBufferSize(client, &buf_frames);
	if (FAILED(hr) || buf_frames == 0) {
		wl_fail(o, "IAudioClient3::GetBufferSize", hr);
		goto err;
	}

	hr = IAudioClient3_GetService(client, &wl_iid_render_client, (void **)&render);
	if (FAILED(hr) || !render) {
		wl_fail(o, "IAudioClient3::GetService(IAudioRenderClient)", hr);
		goto err;
	}

	/* Promote the audio thread via MMCSS "Pro Audio" (non-fatal if MMCSS is unavailable). */
	o->mmcss = (void *)AvSetMmThreadCharacteristicsW(L"Pro Audio", &task_idx);

	o->client = client;
	o->render = render;
	o->ev = ev;
	o->fmt = fmt;
	o->def_period = (uint32_t)def_p;
	o->fund_period = (uint32_t)fund_p;
	o->min_period = (uint32_t)min_p;
	o->max_period = (uint32_t)max_p;
	o->period = (uint32_t)req_p;
	o->buf_frames = (uint32_t)buf_frames;
	o->periods = buf_frames / req_p;
	if (o->periods < 1u)
		o->periods = 1u;
	o->ring_frames = o->periods * o->period;
	return 0;

err:
	if (mix_fmt)
		CoTaskMemFree(mix_fmt);
	if (render)
		IAudioRenderClient_Release(render);
	if (client)
		IAudioClient3_Release(client);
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

static int wl_get_padding(struct wasapi_low_out *o, uint32_t *out_pad)
{
	UINT32 pad = 0;
	HRESULT hr;
	if (!o || !o->client || o->stalled) {
		*out_pad = 0;
		return -1;
	}
	hr = IAudioClient3_GetCurrentPadding((IAudioClient3 *)o->client, &pad);
	if (FAILED(hr)) {
		wl_fail(o, "IAudioClient3::GetCurrentPadding", hr);
		o->stalled = 1;
		*out_pad = 0;
		return -1;
	}
	*out_pad = (uint32_t)pad;
	return 0;
}

void *wasapi_low_begin(struct wasapi_low_out *o, uint32_t frames)
{
	uint32_t pad = 0, avail;
	BYTE *ptr = NULL;
	HRESULT hr;
	if (!o || !o->client || !o->render || o->stalled || frames == 0)
		return NULL;
	if (o->begun)
		return NULL;
	if (wl_get_padding(o, &pad) != 0)
		return NULL;
	if (o->started && pad == 0 && o->written > 0)
		o->underruns++;
	avail = o->buf_frames > pad ? o->buf_frames - pad : 0;
	if (avail < frames)
		return NULL;
	hr = IAudioRenderClient_GetBuffer((IAudioRenderClient *)o->render, frames, &ptr);
	if (FAILED(hr) || !ptr) {
		if (hr == AUDCLNT_E_DEVICE_INVALIDATED) {
			wl_fail(o, "IAudioRenderClient::GetBuffer", hr);
			o->stalled = 1;
		}
		return NULL;
	}
	o->begun = 1;
	o->begun_frames = frames;
	return (void *)ptr;
}

int wasapi_low_commit(struct wasapi_low_out *o, uint32_t frames)
{
	HRESULT hr;
	if (!o || !o->client || !o->render || !o->begun)
		return -1;
	hr = IAudioRenderClient_ReleaseBuffer((IAudioRenderClient *)o->render, frames, 0);
	o->begun = 0;
	o->begun_frames = 0;
	if (FAILED(hr)) {
		if (hr == AUDCLNT_E_DEVICE_INVALIDATED) {
			wl_fail(o, "IAudioRenderClient::ReleaseBuffer", hr);
			o->stalled = 1;
		}
		return -1;
	}
	o->written += frames;
	if (!o->started) {
		hr = IAudioClient3_Start((IAudioClient3 *)o->client);
		if (FAILED(hr)) {
			wl_fail(o, "IAudioClient3::Start", hr);
			o->stalled = 1;
			return -1;
		}
		o->started = 1;
	}
	return 0;
}

uint64_t wasapi_low_played(struct wasapi_low_out *o)
{
	uint32_t pad = 0;
	uint64_t p;
	if (!o || !o->client)
		return 0;
	if (o->stalled || wl_get_padding(o, &pad) != 0) {
		o->played = o->written;
		return o->played + o->dropped;
	}
	if (o->started && pad == 0 && o->written > o->played) {
		/* Track monotonic played; underrun is accounted in begin() when starved. */
	}
	p = o->written > pad ? o->written - pad : 0;
	if (p > o->played)
		o->played = p;
	return o->played + o->dropped;
}

uint64_t wasapi_low_wait(struct wasapi_low_out *o, uint64_t want_frames, uint32_t timeout_ms)
{
	ULONGLONG start, now;
	uint64_t cur;
	if (!o || !o->client || o->stalled)
		return wasapi_low_played(o);
	cur = wasapi_low_played(o);
	if (cur >= want_frames)
		return cur;
	start = GetTickCount64();
	for (;;) {
		uint32_t rem;
		now = GetTickCount64();
		if (now - start >= (ULONGLONG)timeout_ms)
			break;
		rem = (uint32_t)((ULONGLONG)timeout_ms - (now - start));
		WaitForSingleObject((HANDLE)o->ev, rem < 20u ? rem : 20u);
		cur = wasapi_low_played(o);
		if (cur >= want_frames || o->stalled)
			break;
	}
	return cur;
}

int wasapi_low_delay(struct wasapi_low_out *o)
{
	uint32_t pad = 0;
	if (wl_get_padding(o, &pad) != 0)
		return -1;
	return (int)pad;
}

static uint32_t wl_write_native_s16(struct wasapi_low_out *o, const int16_t *pcm, uint32_t frames)
{
	uint32_t done = 0;
	while (done < frames) {
		uint32_t pad = 0, avail, take, i;
		void *dst;
		struct winaud_ring ring;
		if (wl_get_padding(o, &pad) != 0) {
			o->dropped += frames - done;
			return done;
		}
		avail = o->buf_frames > pad ? o->buf_frames - pad : 0;
		if (avail == 0) {
			o->dropped += frames - done;
			return done;
		}
		take = frames - done;
		if (take > avail)
			take = avail;
		dst = wasapi_low_begin(o, take);
		if (!dst) {
			o->dropped += frames - done;
			return done;
		}
		ring.cur = dst;
		ring.fmt = o->fmt;
		ring.chans = o->channels;
		for (i = 0; i < take; i++)
			winaud_ring_store(&ring, i, pcm[2u * (done + i)], pcm[2u * (done + i) + 1u]);
		if (wasapi_low_commit(o, take) != 0) {
			o->dropped += frames - done;
			return done;
		}
		done += take;
	}
	return done;
}

uint32_t wasapi_low_write_48k_s16(struct wasapi_low_out *o, const int16_t *pcm, uint32_t frames,
				  uint32_t max_queued_ms)
{
	int d;
	if (!o || !o->client || !o->render || o->stalled || frames == 0)
		return 0;
	if (max_queued_ms > 0) {
		uint64_t max_frames = ((uint64_t)o->rate * max_queued_ms) / 1000u;
		d = wasapi_low_delay(o);
		if (d < 0)
			return 0;
		if (max_frames > 0 && (uint64_t)d >= max_frames)
			return 0;
	}
	if (o->rate == 48000u)
		return wl_write_native_s16(o, pcm, frames);
	{
		int16_t tmp[512 * 2];
		uint32_t step = (uint32_t)((((uint64_t)48000u << 16) + o->rate / 2u) / o->rate);
		uint32_t total_out = 0, limit = frames << 16, phase = o->rs_phase, n_out = 0;
		while (phase < limit) {
			uint32_t idx = phase >> 16, frac = phase & 0xFFFFu;
			int32_t l0, r0, l1, r1;
			if (idx == 0) {
				l0 = o->rs_have_prev ? o->rs_prev[0] : pcm[0];
				r0 = o->rs_have_prev ? o->rs_prev[1] : pcm[1];
				l1 = pcm[0];
				r1 = pcm[1];
			} else {
				l0 = pcm[2u * (idx - 1u)];
				r0 = pcm[2u * (idx - 1u) + 1u];
				l1 = pcm[2u * idx];
				r1 = pcm[2u * idx + 1u];
			}
			tmp[2u * n_out] = (int16_t)(l0 + (((l1 - l0) * (int32_t)frac) >> 16));
			tmp[2u * n_out + 1u] = (int16_t)(r0 + (((r1 - r0) * (int32_t)frac) >> 16));
			n_out++;
			phase += step;
			if (n_out == 512u) {
				total_out += wl_write_native_s16(o, tmp, n_out);
				n_out = 0;
			}
		}
		if (n_out > 0)
			total_out += wl_write_native_s16(o, tmp, n_out);
		o->rs_phase = phase - limit;
		o->rs_prev[0] = pcm[2u * (frames - 1u)];
		o->rs_prev[1] = pcm[2u * (frames - 1u) + 1u];
		o->rs_have_prev = 1;
		return total_out;
	}
}

void wasapi_low_describe(const struct wasapi_low_out *o, char *s, size_t n)
{
	if (!o || !s || n == 0)
		return;
	snprintf(s, n, "%u Hz %uch %s, period %u frames (min %u, def %u, fund %u), buffer %u frames, MMCSS=%s",
		 (unsigned)o->rate, (unsigned)o->channels, wl_fmt_name(o->fmt),
		 (unsigned)o->period, (unsigned)o->min_period, (unsigned)o->def_period,
		 (unsigned)o->fund_period, (unsigned)o->buf_frames,
		 o->mmcss ? "Pro Audio" : "none");
}
