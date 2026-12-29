/* wasapi.c - the win32 resolute's Windows WASAPI shared-mode audio host (docs/audio.md, "Hosts").
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Plain C over standard COM / MMDevice / IAudioClient / IAudioRenderClient interfaces: links ole32
 * alone (all required GUIDs are defined locally so no extra uuid library is needed) and works on
 * both MinGW-w64 (Clang / GCC) and MSVC with no SDL 3 dependency.
 *
 * Supports both:
 * - the audio state's ring (host_audio_info / open / commit / played / wait), at the endpoint's
 *   native shared-mode mix rate with event-driven pacing;
 * - f32 block playback (host_audio_block / host_audio_period, 48 kHz stereo), converting and
 *   resampling to the mix format if the endpoint runs at another rate.
 *
 * Missing or headless audio devices (no audio endpoint, AudioSrv stopped) fail cleanly in
 * wasapi_open with o->why set, allowing the caller to log and disable audio without crashing.
 *
 * Built only with XSPE_AUDIO_HOST=wasapi (CTIL_AUDIO_WASAPI), on Windows.
 */
#define COBJMACROS
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <objbase.h>
#include <mmreg.h>
#include <mmdeviceapi.h>
#include <audioclient.h>

#include <stdio.h>
#include <string.h>

#include "wasapi.h"

/* Locally defined GUIDs so linking only requires -lole32 (no -luuid). */
static const GUID wasapi_clsid_mmdev_enum = {
	0xbcde0395u, 0xe52fu, 0x467cu, { 0x8eu, 0x3du, 0xc4u, 0x57u, 0x92u, 0x91u, 0x69u, 0x2eu }
};
static const GUID wasapi_iid_mmdev_enum = {
	0xa95664d2u, 0x9614u, 0x4f35u, { 0xa7u, 0x46u, 0xdeu, 0x8du, 0xb6u, 0x36u, 0x17u, 0xe6u }
};
static const GUID wasapi_iid_audio_client = {
	0x1cb9ad4cu, 0xdbfau, 0x4c32u, { 0xb1u, 0x78u, 0xc2u, 0xf5u, 0x68u, 0xa7u, 0x03u, 0xb2u }
};
static const GUID wasapi_iid_render_client = {
	0xf294acfcu, 0x3146u, 0x4483u, { 0xa7u, 0xbfu, 0xadu, 0xdcu, 0xa7u, 0xc2u, 0x60u, 0xe2u }
};
static const GUID wasapi_subfmt_pcm = {
	0x00000001u, 0x0000u, 0x0010u, { 0x80u, 0x00u, 0x00u, 0xaau, 0x00u, 0x38u, 0x9bu, 0x71u }
};
static const GUID wasapi_subfmt_ieee_float = {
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

static int wasapi_fail(struct wasapi_out *o, const char *what, HRESULT hr)
{
	const char *hint = "";
	if (hr == E_NOTFOUND)
		hint = " (no audio render endpoint)";
	else if (hr == AUDCLNT_E_SERVICE_NOT_RUNNING)
		hint = " (Windows Audio service not running)";
	else if (hr == AUDCLNT_E_DEVICE_INVALIDATED)
		hint = " (audio device invalidated)";
	snprintf(o->why, sizeof o->why, "%s: 0x%08lx%s", what, (unsigned long)(uint32_t)hr, hint);
	return -1;
}

static int wasapi_parse_format(const WAVEFORMATEX *wfx, int *out_fmt)
{
	if (!wfx || wfx->nChannels == 0 || wfx->nSamplesPerSec == 0)
		return -1;
	if (wfx->wFormatTag == WAVE_FORMAT_IEEE_FLOAT && wfx->wBitsPerSample == 32) {
		*out_fmt = WASAPI_FMT_F32;
		return 0;
	}
	if (wfx->wFormatTag == WAVE_FORMAT_PCM) {
		if (wfx->wBitsPerSample == 16) {
			*out_fmt = WASAPI_FMT_S16;
			return 0;
		}
		if (wfx->wBitsPerSample == 32) {
			*out_fmt = WASAPI_FMT_S32;
			return 0;
		}
		return -1;
	}
	if (wfx->wFormatTag == WAVE_FORMAT_EXTENSIBLE && wfx->cbSize >= 22) {
		const WAVEFORMATEXTENSIBLE *ext = (const WAVEFORMATEXTENSIBLE *)wfx;
		if (memcmp(&ext->SubFormat, &wasapi_subfmt_ieee_float, sizeof(GUID)) == 0 &&
		    wfx->wBitsPerSample == 32) {
			*out_fmt = WASAPI_FMT_F32;
			return 0;
		}
		if (memcmp(&ext->SubFormat, &wasapi_subfmt_pcm, sizeof(GUID)) == 0) {
			if (wfx->wBitsPerSample == 16) {
				*out_fmt = WASAPI_FMT_S16;
				return 0;
			}
			if (wfx->wBitsPerSample == 32) {
				*out_fmt = WASAPI_FMT_S32;
				return 0;
			}
		}
	}
	return -1;
}

static const char *wasapi_fmt_name(int fmt)
{
	switch (fmt) {
	case WASAPI_FMT_F32: return "f32le";
	case WASAPI_FMT_S16: return "s16le";
	case WASAPI_FMT_S32: return "s32le";
	default: return "unknown";
	}
}

void wasapi_close(struct wasapi_out *o)
{
	if (!o)
		return;
	if (o->client) {
		IAudioClient *client = (IAudioClient *)o->client;
		if (o->started)
			IAudioClient_Stop(client);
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
	if (o->com_init) {
		CoUninitialize();
		o->com_init = 0;
	}
	o->started = 0;
}

int wasapi_open(struct wasapi_out *o, uint32_t want_period)
{
	IMMDeviceEnumerator *enumerator = NULL;
	IMMDevice *device = NULL;
	IAudioClient *client = NULL;
	IAudioRenderClient *render = NULL;
	WAVEFORMATEX *mix_fmt = NULL;
	REFERENCE_TIME def_period = 0, min_period = 0, buf_hns;
	UINT32 buf_frames = 0;
	HANDLE ev = NULL;
	HRESULT hr;
	int fmt = WASAPI_FMT_F32;
	uint32_t rate, channels, period, ring_frames;

	memset(o, 0, sizeof *o);

	hr = CoInitializeEx(NULL, COINIT_MULTITHREADED);
	if (hr == S_OK || hr == S_FALSE) {
		o->com_init = 1;
	} else if (hr != RPC_E_CHANGED_MODE) {
		return wasapi_fail(o, "CoInitializeEx", hr);
	}

	hr = CoCreateInstance(&wasapi_clsid_mmdev_enum, NULL, CLSCTX_ALL,
			      &wasapi_iid_mmdev_enum, (void **)&enumerator);
	if (FAILED(hr) || !enumerator) {
		wasapi_fail(o, "CoCreateInstance(MMDeviceEnumerator)", hr);
		goto err;
	}

	hr = IMMDeviceEnumerator_GetDefaultAudioEndpoint(enumerator, eRender, eConsole, &device);
	IMMDeviceEnumerator_Release(enumerator);
	enumerator = NULL;
	if (FAILED(hr) || !device) {
		wasapi_fail(o, "GetDefaultAudioEndpoint", hr);
		goto err;
	}

	hr = IMMDevice_Activate(device, &wasapi_iid_audio_client, CLSCTX_ALL, NULL, (void **)&client);
	IMMDevice_Release(device);
	device = NULL;
	if (FAILED(hr) || !client) {
		wasapi_fail(o, "IMMDevice::Activate(IAudioClient)", hr);
		goto err;
	}

	hr = IAudioClient_GetMixFormat(client, &mix_fmt);
	if (FAILED(hr) || !mix_fmt) {
		wasapi_fail(o, "IAudioClient::GetMixFormat", hr);
		goto err;
	}

	if (wasapi_parse_format(mix_fmt, &fmt) != 0) {
		snprintf(o->why, sizeof o->why, "unsupported mix format tag=0x%x bits=%u ch=%u",
			 (unsigned)mix_fmt->wFormatTag, (unsigned)mix_fmt->wBitsPerSample,
			 (unsigned)mix_fmt->nChannels);
		goto err;
	}

	rate = (uint32_t)mix_fmt->nSamplesPerSec;
	channels = (uint32_t)mix_fmt->nChannels;

	if (FAILED(IAudioClient_GetDevicePeriod(client, &def_period, &min_period)) || def_period <= 0)
		def_period = 100000; /* 10 ms fallback */

	period = want_period;
	if (period == 0) {
		uint64_t def_f = ((uint64_t)def_period * rate + 5000000u) / 10000000u;
		period = (uint32_t)(def_f < 128u ? 128u : def_f > 1024u ? 1024u : def_f);
	}

	/* Ask for at least 4 periods (minimum 40 ms) so shared-mode scheduling has headroom. */
	buf_hns = (REFERENCE_TIME)(((uint64_t)period * 4u * 10000000u + rate - 1u) / rate);
	if (buf_hns < def_period * 4)
		buf_hns = def_period * 4;
	if (buf_hns < 400000)
		buf_hns = 400000; /* 40 ms */

	hr = IAudioClient_Initialize(client, AUDCLNT_SHAREMODE_SHARED, AUDCLNT_STREAMFLAGS_EVENTCALLBACK,
				     buf_hns, 0, mix_fmt, NULL);
	if (SUCCEEDED(hr)) {
		ev = CreateEventW(NULL, FALSE, FALSE, NULL);
		if (!ev) {
			wasapi_fail(o, "CreateEventW", HRESULT_FROM_WIN32(GetLastError()));
			goto err;
		}
		hr = IAudioClient_SetEventHandle(client, ev);
		if (FAILED(hr)) {
			wasapi_fail(o, "IAudioClient::SetEventHandle", hr);
			goto err;
		}
		o->event_driven = 1;
	} else {
		/* Fall back to non-event-driven shared mode if EVENTCALLBACK is rejected. */
		hr = IAudioClient_Initialize(client, AUDCLNT_SHAREMODE_SHARED, 0, buf_hns, 0, mix_fmt, NULL);
		if (FAILED(hr)) {
			wasapi_fail(o, "IAudioClient::Initialize", hr);
			goto err;
		}
		o->event_driven = 0;
	}

	CoTaskMemFree(mix_fmt);
	mix_fmt = NULL;

	hr = IAudioClient_GetBufferSize(client, &buf_frames);
	if (FAILED(hr) || buf_frames == 0) {
		wasapi_fail(o, "IAudioClient::GetBufferSize", hr);
		goto err;
	}

	hr = IAudioClient_GetService(client, &wasapi_iid_render_client, (void **)&render);
	if (FAILED(hr) || !render) {
		wasapi_fail(o, "IAudioClient::GetService(IAudioRenderClient)", hr);
		goto err;
	}

	/* Ensure ring_frames is an exact multiple of period (audout.lisp requires frames % period == 0)
	 * and fits within buf_frames when possible. */
	if (period > buf_frames / 2u)
		period = buf_frames >= 128u ? buf_frames / 2u : (buf_frames > 0 ? buf_frames : 1u);
	ring_frames = (buf_frames / period) * period;
	if (ring_frames < period)
		ring_frames = period;

	hr = IAudioClient_Start(client);
	if (FAILED(hr)) {
		wasapi_fail(o, "IAudioClient::Start", hr);
		goto err;
	}

	o->client = client;
	o->render = render;
	o->ev = ev;
	o->rate = rate;
	o->channels = channels;
	o->buf_frames = (uint32_t)buf_frames;
	o->period = period;
	o->ring_frames = ring_frames;
	o->fmt = fmt;
	o->started = 1;
	return 0;

err:
	if (mix_fmt)
		CoTaskMemFree(mix_fmt);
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

void wasapi_describe(const struct wasapi_out *o, char *s, size_t n)
{
	if (!o || !s || n == 0)
		return;
	snprintf(s, n, "%u Hz %uch %s, period %u frames, buffer %u frames (%s)",
		 (unsigned)o->rate, (unsigned)o->channels, wasapi_fmt_name(o->fmt),
		 (unsigned)o->period, (unsigned)o->buf_frames,
		 o->event_driven ? "event" : "poll");
}

static void wasapi_convert_s16(const struct wasapi_out *o, BYTE *dst, const int16_t *pcm, uint32_t frames)
{
	uint32_t i, c, ch = o->channels;
	if (o->fmt == WASAPI_FMT_F32) {
		float *out = (float *)dst;
		const float scale = 1.0f / 32768.0f;
		if (ch == 2) {
			for (i = 0; i < frames; i++) {
				out[2 * i] = (float)pcm[2 * i] * scale;
				out[2 * i + 1] = (float)pcm[2 * i + 1] * scale;
			}
		} else if (ch == 1) {
			for (i = 0; i < frames; i++) {
				int32_t m = ((int32_t)pcm[2 * i] + (int32_t)pcm[2 * i + 1]) >> 1;
				out[i] = (float)m * scale;
			}
		} else {
			for (i = 0; i < frames; i++) {
				out[i * ch] = (float)pcm[2 * i] * scale;
				out[i * ch + 1] = (float)pcm[2 * i + 1] * scale;
				for (c = 2; c < ch; c++)
					out[i * ch + c] = 0.0f;
			}
		}
	} else if (o->fmt == WASAPI_FMT_S16) {
		int16_t *out = (int16_t *)dst;
		if (ch == 2) {
			memcpy(out, pcm, (size_t)frames * 4u);
		} else if (ch == 1) {
			for (i = 0; i < frames; i++)
				out[i] = (int16_t)(((int32_t)pcm[2 * i] + (int32_t)pcm[2 * i + 1]) >> 1);
		} else {
			for (i = 0; i < frames; i++) {
				out[i * ch] = pcm[2 * i];
				out[i * ch + 1] = pcm[2 * i + 1];
				for (c = 2; c < ch; c++)
					out[i * ch + c] = 0;
			}
		}
	} else {
		int32_t *out = (int32_t *)dst;
		if (ch == 2) {
			for (i = 0; i < frames; i++) {
				out[2 * i] = (int32_t)pcm[2 * i] << 16;
				out[2 * i + 1] = (int32_t)pcm[2 * i + 1] << 16;
			}
		} else if (ch == 1) {
			for (i = 0; i < frames; i++) {
				int32_t m = ((int32_t)pcm[2 * i] + (int32_t)pcm[2 * i + 1]) >> 1;
				out[i] = m << 16;
			}
		} else {
			for (i = 0; i < frames; i++) {
				out[i * ch] = (int32_t)pcm[2 * i] << 16;
				out[i * ch + 1] = (int32_t)pcm[2 * i + 1] << 16;
				for (c = 2; c < ch; c++)
					out[i * ch + c] = 0;
			}
		}
	}
}

static void wasapi_sleep_step(struct wasapi_out *o, uint32_t ms)
{
	if (o->event_driven && o->ev)
		WaitForSingleObject((HANDLE)o->ev, ms);
	else
		Sleep(ms < 10u ? ms : 10u);
}

static int wasapi_get_padding(struct wasapi_out *o, uint32_t *out_padding)
{
	UINT32 pad = 0;
	HRESULT hr;
	if (!o->client || o->stalled) {
		*out_padding = 0;
		return -1;
	}
	hr = IAudioClient_GetCurrentPadding((IAudioClient *)o->client, &pad);
	if (FAILED(hr)) {
		wasapi_fail(o, "IAudioClient::GetCurrentPadding", hr);
		o->stalled = 1;
		*out_padding = 0;
		return -1;
	}
	*out_padding = (uint32_t)pad;
	return 0;
}

uint32_t wasapi_write_s16(struct wasapi_out *o, const int16_t *pcm, uint32_t frames, int block)
{
	uint32_t done = 0;
	int tries = 0;
	if (!o || !o->client || !o->render || frames == 0)
		return 0;
	if (o->stalled) {
		o->dropped += frames;
		return 0;
	}

	while (done < frames) {
		uint32_t pad = 0, avail, take;
		BYTE *dst = NULL;
		HRESULT hr;

		if (wasapi_get_padding(o, &pad) != 0) {
			o->dropped += frames - done;
			return done;
		}
		avail = o->buf_frames > pad ? o->buf_frames - pad : 0;
		if (avail == 0) {
			if (!block || tries >= 8) {
				o->dropped += frames - done;
				return done;
			}
			wasapi_sleep_step(o, 20u);
			tries++;
			continue;
		}

		take = frames - done;
		if (take > avail)
			take = avail;

		hr = IAudioRenderClient_GetBuffer((IAudioRenderClient *)o->render, take, &dst);
		if (FAILED(hr) || !dst) {
			if (hr == AUDCLNT_E_DEVICE_INVALIDATED) {
				wasapi_fail(o, "IAudioRenderClient::GetBuffer", hr);
				o->stalled = 1;
			}
			o->dropped += frames - done;
			return done;
		}

		wasapi_convert_s16(o, dst, pcm + (size_t)done * 2u, take);

		hr = IAudioRenderClient_ReleaseBuffer((IAudioRenderClient *)o->render, take, 0);
		if (FAILED(hr)) {
			if (hr == AUDCLNT_E_DEVICE_INVALIDATED) {
				wasapi_fail(o, "IAudioRenderClient::ReleaseBuffer", hr);
				o->stalled = 1;
			}
			o->dropped += frames - done;
			return done;
		}

		o->written += take;
		done += take;
		tries = 0;
	}
	return done;
}

uint32_t wasapi_write_48k_s16(struct wasapi_out *o, const int16_t *pcm, uint32_t frames, uint32_t max_queued_ms)
{
	uint32_t pad = 0;
	if (!o || !o->client || !o->render || o->stalled || frames == 0)
		return 0;

	if (max_queued_ms > 0) {
		uint64_t max_frames = ((uint64_t)o->rate * max_queued_ms) / 1000u;
		if (wasapi_get_padding(o, &pad) != 0)
			return 0;
		if (max_frames > 0 && (uint64_t)pad >= max_frames)
			return 0;
	}

	if (o->rate == 48000u)
		return wasapi_write_s16(o, pcm, frames, 0);

	/* Linear resample from 48000 Hz to o->rate into a small stack buffer. */
	{
		int16_t tmp[512 * 2];
		uint32_t step = (uint32_t)((((uint64_t)48000u << 16) + o->rate / 2u) / o->rate);
		uint32_t total_out = 0;
		uint32_t limit = frames << 16;
		uint32_t phase = o->rs_phase;
		uint32_t n_out = 0;

		while (phase < limit) {
			uint32_t idx = phase >> 16;
			uint32_t frac = phase & 0xFFFFu;
			int32_t l0, r0, l1, r1;
			if (idx == 0) {
				l0 = o->rs_have_prev ? o->rs_prev[0] : pcm[0];
				r0 = o->rs_have_prev ? o->rs_prev[1] : pcm[1];
				l1 = pcm[0];
				r1 = pcm[1];
			} else {
				l0 = pcm[2 * (idx - 1)];
				r0 = pcm[2 * (idx - 1) + 1];
				l1 = pcm[2 * idx];
				r1 = pcm[2 * idx + 1];
			}
			tmp[2 * n_out] = (int16_t)(l0 + (((l1 - l0) * (int32_t)frac) >> 16));
			tmp[2 * n_out + 1] = (int16_t)(r0 + (((r1 - r0) * (int32_t)frac) >> 16));
			n_out++;
			phase += step;
			if (n_out == 512u) {
				total_out += wasapi_write_s16(o, tmp, n_out, 0);
				n_out = 0;
			}
		}
		if (n_out > 0)
			total_out += wasapi_write_s16(o, tmp, n_out, 0);

		o->rs_phase = phase - limit;
		o->rs_prev[0] = pcm[2 * (frames - 1)];
		o->rs_prev[1] = pcm[2 * (frames - 1) + 1];
		o->rs_have_prev = 1;
		return total_out;
	}
}

uint64_t wasapi_played(struct wasapi_out *o)
{
	uint32_t pad = 0;
	uint64_t p;
	if (!o || !o->client)
		return 0;
	if (o->stalled || wasapi_get_padding(o, &pad) != 0) {
		o->played = o->written;
		return o->played + o->dropped;
	}
	p = o->written > pad ? o->written - pad : 0;
	if (p > o->played)
		o->played = p;
	return o->played + o->dropped;
}

uint64_t wasapi_wait(struct wasapi_out *o, uint64_t want_frames, uint32_t timeout_ms)
{
	ULONGLONG start, now;
	uint64_t cur;
	if (!o || !o->client)
		return 0;
	cur = wasapi_played(o);
	if (o->stalled) {
		if (cur < want_frames) {
			o->dropped += want_frames - cur;
			cur = want_frames;
		}
		return cur;
	}
	if (cur >= want_frames)
		return cur;
	start = GetTickCount64();
	for (;;) {
		uint32_t rem;
		now = GetTickCount64();
		if (now - start >= (ULONGLONG)timeout_ms)
			break;
		rem = (uint32_t)((ULONGLONG)timeout_ms - (now - start));
		wasapi_sleep_step(o, rem < 20u ? rem : 20u);
		cur = wasapi_played(o);
		if (cur >= want_frames || o->stalled)
			break;
	}
	if (cur < want_frames) {
		if (!o->stalled) {
			o->stalled = 1;
			snprintf(o->why, sizeof o->why, "device wait timed out (%u ms)", (unsigned)timeout_ms);
		}
		o->played = o->written;
		cur = o->played + o->dropped;
		if (cur < want_frames) {
			o->dropped += want_frames - cur;
			cur = want_frames;
		}
	}
	return cur;
}
