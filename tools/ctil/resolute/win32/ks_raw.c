/* ks_raw.c - Windows WDM Kernel Streaming raw audio host (XSPE_AUDIO_HOST=ks_raw).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Plain C over SetupDi (KSCATEGORY_RENDER) + DeviceIoControl(IOCTL_KS_PROPERTY /
 * IOCTL_KS_WRITE_STREAM) + KsCreatePin (ksuser.dll). Links ksuser and setupapi alone
 * (all KS GUIDs defined locally; no SDL 3, no ole32, no -luuid).
 * References: [MS-WDM-KS] in docs/refs.md.
 */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <winioctl.h>
#include <mmreg.h>
#include <setupapi.h>
#include <ks.h>
#include <ksmedia.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ks_raw.h"

/* Locally defined WDM KS GUIDs so linking only requires -lksuser -lsetupapi. */
static const GUID kr_cat_render = {
	0x65e8773eu, 0x8f56u, 0x11d0u, { 0xa3u, 0xb9u, 0x00u, 0xa0u, 0xc9u, 0x22u, 0x31u, 0x96u }
};
static const GUID kr_propset_pin = {
	0x8c134960u, 0x51adu, 0x11cfu, { 0x87u, 0x8au, 0x94u, 0xf8u, 0x01u, 0xc1u, 0x00u, 0x00u }
};
static const GUID kr_propset_connection = {
	0x1d58c920u, 0xac9bu, 0x11cfu, { 0xa5u, 0xd6u, 0x28u, 0xdbu, 0x04u, 0xc1u, 0x00u, 0x00u }
};
static const GUID kr_propset_audio = {
	0x45ffaaa0u, 0x6e1bu, 0x11d0u, { 0xbcu, 0xf2u, 0x44u, 0x45u, 0x53u, 0x54u, 0x00u, 0x00u }
};
static const GUID kr_interset_standard = {
	0x1a8766a0u, 0x62ceu, 0x11cfu, { 0xa5u, 0xd6u, 0x28u, 0xdbu, 0x04u, 0xc1u, 0x00u, 0x00u }
};
static const GUID kr_medset_standard = {
	0x4747b320u, 0x62ceu, 0x11cfu, { 0xa5u, 0xd6u, 0x28u, 0xdbu, 0x04u, 0xc1u, 0x00u, 0x00u }
};
static const GUID kr_fmt_audio = {
	0x73647561u, 0x0000u, 0x0010u, { 0x80u, 0x00u, 0x00u, 0xaau, 0x00u, 0x38u, 0x9bu, 0x71u }
};
static const GUID kr_subfmt_pcm = {
	0x00000001u, 0x0000u, 0x0010u, { 0x80u, 0x00u, 0x00u, 0xaau, 0x00u, 0x38u, 0x9bu, 0x71u }
};
static const GUID kr_spec_wfx = {
	0x05589f81u, 0xc356u, 0x11ceu, { 0xbfu, 0x01u, 0x00u, 0xaau, 0x00u, 0x55u, 0x59u, 0x5au }
};

/* Compile-time check that OVERLAPPED fits in ks_raw_slot.ov[64]. */
typedef char kr_ov_size_check[(sizeof(OVERLAPPED) <= 64) ? 1 : -1];

static int kr_ioctl_sync(HANDLE h, DWORD code, void *in_buf, DWORD in_sz, void *out_buf, DWORD out_sz,
			 DWORD *out_bytes)
{
	OVERLAPPED ov;
	DWORD got = 0;
	BOOL ok;
	memset(&ov, 0, sizeof ov);
	ov.hEvent = CreateEventW(NULL, TRUE, FALSE, NULL);
	if (!ov.hEvent)
		return 0;
	ok = DeviceIoControl(h, code, in_buf, in_sz, out_buf, out_sz, &got, &ov);
	if (!ok && GetLastError() == ERROR_IO_PENDING)
		ok = GetOverlappedResult(h, &ov, &got, TRUE);
	CloseHandle(ov.hEvent);
	if (out_bytes)
		*out_bytes = got;
	return ok ? 1 : 0;
}

static int kr_set_pin_state(HANDLE pin, KSSTATE state)
{
	KSPROPERTY prop;
	DWORD got = 0;
	memset(&prop, 0, sizeof prop);
	prop.Set = kr_propset_connection;
	prop.Id = KSPROPERTY_CONNECTION_STATE;
	prop.Flags = KSPROPERTY_TYPE_SET;
	return kr_ioctl_sync(pin, IOCTL_KS_PROPERTY, &prop, sizeof prop, &state, sizeof state, &got);
}

static int kr_try_create_pin(HANDLE filter, ULONG pin_id, uint32_t rate, uint32_t bits, HANDLE *out_pin)
{
	struct {
		KSPIN_CONNECT connect;
		KSDATAFORMAT_WAVEFORMATEX format;
	} req;
	DWORD err;

	memset(&req, 0, sizeof req);
	req.connect.Interface.Set = kr_interset_standard;
	req.connect.Interface.Id = KSINTERFACE_STANDARD_STREAMING;
	req.connect.Interface.Flags = 0;
	req.connect.Medium.Set = kr_medset_standard;
	req.connect.Medium.Id = KSMEDIUM_STANDARD_DEVIO;
	req.connect.Medium.Flags = 0;
	req.connect.PinId = pin_id;
	req.connect.PinToHandle = NULL;
	req.connect.Priority.PriorityClass = KSPRIORITY_NORMAL;
	req.connect.Priority.PrioritySubClass = 1;

	req.format.DataFormat.FormatSize = sizeof(KSDATAFORMAT_WAVEFORMATEX);
	req.format.DataFormat.Flags = 0;
	req.format.DataFormat.SampleSize = (ULONG)(2u * (bits / 8u));
	req.format.DataFormat.Reserved = 0;
	req.format.DataFormat.MajorFormat = kr_fmt_audio;
	req.format.DataFormat.SubFormat = kr_subfmt_pcm;
	req.format.DataFormat.Specifier = kr_spec_wfx;

	req.format.WaveFormatEx.wFormatTag = WAVE_FORMAT_PCM;
	req.format.WaveFormatEx.nChannels = 2;
	req.format.WaveFormatEx.nSamplesPerSec = rate;
	req.format.WaveFormatEx.wBitsPerSample = (WORD)bits;
	req.format.WaveFormatEx.nBlockAlign = (WORD)(2u * (bits / 8u));
	req.format.WaveFormatEx.nAvgBytesPerSec = rate * req.format.WaveFormatEx.nBlockAlign;
	req.format.WaveFormatEx.cbSize = 0;

	err = KsCreatePin(filter, &req.connect, GENERIC_WRITE, out_pin);
	if (err == ERROR_SUCCESS && *out_pin && *out_pin != INVALID_HANDLE_VALUE)
		return 0;
	*out_pin = NULL;
	return (int)(err ? err : ERROR_GEN_FAILURE);
}

static int kr_try_filter(struct ks_raw_out *o, const WCHAR *path, uint32_t want_rate, DWORD *last_err)
{
	HANDLE filter = INVALID_HANDLE_VALUE;
	KSPROPERTY prop;
	ULONG pin_count = 0, pid;
	DWORD got = 0;
	uint32_t rates[2];
	uint32_t nr = 0, ri;

	filter = CreateFileW(path, GENERIC_READ | GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE,
			     NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL | FILE_FLAG_OVERLAPPED, NULL);
	if (filter == INVALID_HANDLE_VALUE) {
		*last_err = GetLastError();
		return -1;
	}

	memset(&prop, 0, sizeof prop);
	prop.Set = kr_propset_pin;
	prop.Id = KSPROPERTY_PIN_CTYPES;
	prop.Flags = KSPROPERTY_TYPE_GET;
	if (!kr_ioctl_sync(filter, IOCTL_KS_PROPERTY, &prop, sizeof prop, &pin_count, sizeof pin_count, &got) ||
	    pin_count == 0) {
		*last_err = GetLastError();
		CloseHandle(filter);
		return -1;
	}

	rates[nr++] = want_rate ? want_rate : 48000u;
	if (rates[0] != 48000u)
		rates[nr++] = 48000u;

	for (pid = 0; pid < pin_count; pid++) {
		KSP_PIN ksp;
		KSPIN_DATAFLOW flow = 0;
		KSPIN_COMMUNICATION comm = 0;

		memset(&ksp, 0, sizeof ksp);
		ksp.Property.Set = kr_propset_pin;
		ksp.Property.Id = KSPROPERTY_PIN_DATAFLOW;
		ksp.Property.Flags = KSPROPERTY_TYPE_GET;
		ksp.PinId = pid;
		if (!kr_ioctl_sync(filter, IOCTL_KS_PROPERTY, &ksp, sizeof ksp, &flow, sizeof flow, &got) ||
		    flow != KSPIN_DATAFLOW_IN)
			continue;

		ksp.Property.Id = KSPROPERTY_PIN_COMMUNICATION;
		if (!kr_ioctl_sync(filter, IOCTL_KS_PROPERTY, &ksp, sizeof ksp, &comm, sizeof comm, &got) ||
		    (comm != KSPIN_COMMUNICATION_SINK && comm != KSPIN_COMMUNICATION_BOTH))
			continue;

		for (ri = 0; ri < nr; ri++) {
			static const uint32_t bits_list[2] = { 16u, 32u };
			uint32_t bi;
			for (bi = 0; bi < 2u; bi++) {
				HANDLE pin = NULL;
				int err = kr_try_create_pin(filter, pid, rates[ri], bits_list[bi], &pin);
				if (err == 0) {
					o->filter = (void *)filter;
					o->pin = (void *)pin;
					o->pin_id = (uint32_t)pid;
					o->rate = rates[ri];
					o->channels = 2u;
					o->fmt = bits_list[bi] == 16u ? WINAUD_FMT_S16 : WINAUD_FMT_S32;
					o->bpf = 2u * (bits_list[bi] / 8u);
					WideCharToMultiByte(CP_UTF8, 0, path, -1, o->dev_name,
							    (int)sizeof o->dev_name, NULL, NULL);
					return 0;
				}
				*last_err = (DWORD)err;
			}
		}
	}

	CloseHandle(filter);
	return -1;
}

void ks_raw_close(struct ks_raw_out *o)
{
	uint32_t i;
	if (!o)
		return;
	if (o->pin) {
		HANDLE pin = (HANDLE)o->pin;
		if (o->started) {
			kr_set_pin_state(pin, KSSTATE_PAUSE);
			kr_set_pin_state(pin, KSSTATE_STOP);
		}
		CancelIo(pin);
		CloseHandle(pin);
		o->pin = NULL;
	}
	if (o->filter) {
		CloseHandle((HANDLE)o->filter);
		o->filter = NULL;
	}
	for (i = 0; i < KS_RAW_MAX_PERIODS; i++) {
		if (o->slots[i].ev) {
			CloseHandle((HANDLE)o->slots[i].ev);
			o->slots[i].ev = NULL;
		}
		free(o->slots[i].hdr);
		o->slots[i].hdr = NULL;
		free(o->slots[i].buf);
		o->slots[i].buf = NULL;
		o->slots[i].pending = 0;
	}
	o->started = 0;
	o->active = 0;
}

int ks_raw_open(struct ks_raw_out *o, const char *dev, uint32_t want_rate,
		uint32_t want_period, uint32_t want_periods)
{
	HDEVINFO devinfo = INVALID_HANDLE_VALUE;
	SP_DEVICE_INTERFACE_DATA iface;
	DWORD idx, last_err = ERROR_FILE_NOT_FOUND;
	uint32_t i, period, periods, filters_seen = 0;

	memset(o, 0, sizeof *o);

	period = want_period ? want_period : 256u;
	if (period < 16u)
		period = 16u;
	if (period > 8192u)
		period = 8192u;
	periods = want_periods ? want_periods : 4u;
	if (periods < 2u)
		periods = 2u;
	if (periods > KS_RAW_MAX_PERIODS)
		periods = KS_RAW_MAX_PERIODS;

	if (dev && *dev) {
		WCHAR wpath[512];
		if (MultiByteToWideChar(CP_UTF8, 0, dev, -1, wpath, 512) <= 0) {
			snprintf(o->why, sizeof o->why, "invalid KS device path: %s", dev);
			return -1;
		}
		if (kr_try_filter(o, wpath, want_rate, &last_err) != 0) {
			snprintf(o->why, sizeof o->why, "KS filter %s: win32 error %lu",
				 dev, (unsigned long)last_err);
			return -1;
		}
	} else {
		devinfo = SetupDiGetClassDevsW(&kr_cat_render, NULL, NULL,
					       DIGCF_PRESENT | DIGCF_DEVICEINTERFACE);
		if (devinfo == INVALID_HANDLE_VALUE) {
			snprintf(o->why, sizeof o->why, "SetupDiGetClassDevsW(KSCATEGORY_RENDER): error %lu",
				 (unsigned long)GetLastError());
			return -1;
		}

		memset(&iface, 0, sizeof iface);
		iface.cbSize = sizeof iface;
		for (idx = 0; SetupDiEnumDeviceInterfaces(devinfo, NULL, &kr_cat_render, idx, &iface); idx++) {
			DWORD need = 0;
			SP_DEVICE_INTERFACE_DETAIL_DATA_W *detail;
			SetupDiGetDeviceInterfaceDetailW(devinfo, &iface, NULL, 0, &need, NULL);
			if (need == 0)
				continue;
			detail = (SP_DEVICE_INTERFACE_DETAIL_DATA_W *)malloc(need);
			if (!detail)
				continue;
			detail->cbSize = sizeof(SP_DEVICE_INTERFACE_DETAIL_DATA_W);
			if (SetupDiGetDeviceInterfaceDetailW(devinfo, &iface, detail, need, NULL, NULL)) {
				filters_seen++;
				if (kr_try_filter(o, detail->DevicePath, want_rate, &last_err) == 0) {
					free(detail);
					break;
				}
			}
			free(detail);
		}
		SetupDiDestroyDeviceInfoList(devinfo);
		if (!o->pin) {
			snprintf(o->why, sizeof o->why,
				 "no openable KSCATEGORY_RENDER sink pin (%u filter(s) probed, last error %lu)",
				 (unsigned)filters_seen, (unsigned long)last_err);
			return -1;
		}
	}

	o->period = period;
	o->periods = periods;
	o->ring_frames = period * periods;
	o->buf_frames = o->ring_frames;

	for (i = 0; i < periods; i++) {
		o->slots[i].buf = calloc(period, o->bpf);
		o->slots[i].hdr = calloc(1, sizeof(KSSTREAM_HEADER));
		o->slots[i].ev = (void *)CreateEventW(NULL, TRUE, TRUE, NULL);
		if (!o->slots[i].buf || !o->slots[i].hdr || !o->slots[i].ev) {
			snprintf(o->why, sizeof o->why, "failed to allocate KS ring slot %u", (unsigned)i);
			ks_raw_close(o);
			return -1;
		}
	}

	kr_set_pin_state((HANDLE)o->pin, KSSTATE_ACQUIRE);
	kr_set_pin_state((HANDLE)o->pin, KSSTATE_PAUSE);
	return 0;
}

static void kr_reap(struct ks_raw_out *o)
{
	uint32_t i;
	if (!o || !o->pin)
		return;
	for (i = 0; i < o->periods; i++) {
		struct ks_raw_slot *s = &o->slots[i];
		DWORD xfer = 0;
		if (!s->pending)
			continue;
		if (GetOverlappedResult((HANDLE)o->pin, (OVERLAPPED *)s->ov, &xfer, FALSE)) {
			s->pending = 0;
			if (o->active > 0)
				o->active--;
			o->played += s->frames;
		} else {
			DWORD err = GetLastError();
			if (err != ERROR_IO_INCOMPLETE && err != ERROR_IO_PENDING) {
				s->pending = 0;
				if (o->active > 0)
					o->active--;
				o->played += s->frames;
				o->stalled = 1;
				snprintf(o->why, sizeof o->why, "KS write completion error %lu", (unsigned long)err);
			}
		}
	}
}

void *ks_raw_begin(struct ks_raw_out *o, uint32_t frames)
{
	struct ks_raw_slot *s;
	if (!o || !o->pin || o->stalled || o->begun || frames == 0 || frames > o->period)
		return NULL;
	kr_reap(o);
	if (o->started && o->active == 0 && o->written > 0)
		o->underruns++;
	if (o->active >= o->periods)
		return NULL;
	s = &o->slots[o->next_slot];
	if (s->pending)
		return NULL;
	o->begun = 1;
	o->begun_slot = o->next_slot;
	o->begun_frames = frames;
	return s->buf;
}

int ks_raw_commit(struct ks_raw_out *o, uint32_t frames)
{
	struct ks_raw_slot *s;
	KSSTREAM_HEADER *hdr;
	OVERLAPPED *ov;
	DWORD bytes, got = 0;
	BOOL ok;

	if (!o || !o->pin || !o->begun)
		return -1;
	s = &o->slots[o->begun_slot];
	o->begun = 0;
	if (frames == 0 || frames > o->period)
		return -1;

	bytes = frames * o->bpf;
	hdr = (KSSTREAM_HEADER *)s->hdr;
	memset(hdr, 0, sizeof *hdr);
	hdr->Size = sizeof(KSSTREAM_HEADER);
	hdr->FrameExtent = bytes;
	hdr->DataUsed = bytes;
	hdr->Data = s->buf;

	ov = (OVERLAPPED *)s->ov;
	memset(ov, 0, sizeof *ov);
	ResetEvent((HANDLE)s->ev);
	ov->hEvent = (HANDLE)s->ev;

	ok = DeviceIoControl((HANDLE)o->pin, IOCTL_KS_WRITE_STREAM, NULL, 0,
			     hdr, sizeof(KSSTREAM_HEADER), &got, ov);
	if (!ok) {
		DWORD err = GetLastError();
		if (err != ERROR_IO_PENDING) {
			o->stalled = 1;
			snprintf(o->why, sizeof o->why, "IOCTL_KS_WRITE_STREAM: error %lu", (unsigned long)err);
			return -1;
		}
		s->pending = 1;
		s->frames = frames;
		o->active++;
	} else {
		s->pending = 0;
		o->played += frames;
	}

	o->written += frames;
	o->next_slot = (o->begun_slot + 1u) % o->periods;
	if (!o->started) {
		kr_set_pin_state((HANDLE)o->pin, KSSTATE_RUN);
		o->started = 1;
	}
	return 0;
}

uint64_t ks_raw_played(struct ks_raw_out *o)
{
	if (!o || !o->pin)
		return 0;
	kr_reap(o);
	return o->played + o->dropped;
}

uint64_t ks_raw_wait(struct ks_raw_out *o, uint64_t want_frames, uint32_t timeout_ms)
{
	ULONGLONG start, now;
	uint64_t cur;
	if (!o || !o->pin || o->stalled)
		return ks_raw_played(o);
	cur = ks_raw_played(o);
	if (cur >= want_frames)
		return cur;
	start = GetTickCount64();
	for (;;) {
		HANDLE evs[KS_RAW_MAX_PERIODS];
		DWORD nev = 0, rem;
		uint32_t i;
		now = GetTickCount64();
		if (now - start >= (ULONGLONG)timeout_ms)
			break;
		rem = (DWORD)((ULONGLONG)timeout_ms - (now - start));
		for (i = 0; i < o->periods; i++) {
			if (o->slots[i].pending)
				evs[nev++] = (HANDLE)o->slots[i].ev;
		}
		if (nev > 0)
			WaitForMultipleObjects(nev, evs, FALSE, rem < 20u ? rem : 20u);
		else
			Sleep(rem < 5u ? rem : 5u);
		cur = ks_raw_played(o);
		if (cur >= want_frames || o->stalled)
			break;
	}
	return cur;
}

int ks_raw_delay(struct ks_raw_out *o)
{
	KSPROPERTY prop;
	KSAUDIO_POSITION pos;
	DWORD got = 0;
	if (!o || !o->pin || o->stalled)
		return -1;
	kr_reap(o);
	memset(&prop, 0, sizeof prop);
	prop.Set = kr_propset_audio;
	prop.Id = KSPROPERTY_AUDIO_POSITION;
	prop.Flags = KSPROPERTY_TYPE_GET;
	memset(&pos, 0, sizeof pos);
	if (kr_ioctl_sync((HANDLE)o->pin, IOCTL_KS_PROPERTY, &prop, sizeof prop, &pos, sizeof pos, &got) &&
	    got >= sizeof pos && pos.WriteOffset >= pos.PlayOffset) {
		uint64_t q = (pos.WriteOffset - pos.PlayOffset) / (o->bpf ? o->bpf : 4u);
		return (int)q;
	}
	return (int)(o->written > o->played ? o->written - o->played : 0);
}

uint32_t ks_raw_write_48k_s16(struct ks_raw_out *o, const int16_t *pcm, uint32_t frames,
			      uint32_t max_queued_ms)
{
	uint32_t done = 0;
	if (!o || !o->pin || o->stalled || frames == 0)
		return 0;
	if (max_queued_ms > 0) {
		int d = ks_raw_delay(o);
		uint64_t max_f = ((uint64_t)o->rate * max_queued_ms) / 1000u;
		if (d >= 0 && max_f > 0 && (uint64_t)d >= max_f)
			return 0;
	}
	while (done < frames) {
		uint32_t take = frames - done;
		void *dst;
		struct winaud_ring ring;
		uint32_t i;
		if (take > o->period)
			take = o->period;
		dst = ks_raw_begin(o, take);
		if (!dst) {
			o->dropped += frames - done;
			return done;
		}
		ring.cur = dst;
		ring.fmt = o->fmt;
		ring.chans = o->channels;
		for (i = 0; i < take; i++)
			winaud_ring_store(&ring, i, pcm[2u * (done + i)], pcm[2u * (done + i) + 1u]);
		if (ks_raw_commit(o, take) != 0) {
			o->dropped += frames - done;
			return done;
		}
		done += take;
	}
	return done;
}

void ks_raw_describe(const struct ks_raw_out *o, char *s, size_t n)
{
	if (!o || !s || n == 0)
		return;
	snprintf(s, n, "%u Hz %uch %s, pin %u, ring %ux%u frames (WDM KS IOCTL_KS_WRITE_STREAM)",
		 (unsigned)o->rate, (unsigned)o->channels,
		 o->fmt == WINAUD_FMT_S16 ? "s16le" : "s32le",
		 (unsigned)o->pin_id, (unsigned)o->periods, (unsigned)o->period);
}
