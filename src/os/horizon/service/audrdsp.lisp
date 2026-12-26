;;;; audrdsp.lisp - the audio renderer's DSP: voices, mixes, splitters and sinks, a frame each 5 ms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/audren_dsp.c ([SCARLETNX], as
;;;; commit 370c8620 has it: update_voice, take_wave, voice_prepare,
;;;; voice_channel, end_wave, decode_pcm, decode_adpcm, make_lut, resample,
;;;; the voice biquads, play_voice, send_ramp, update_splitters, sort_mixes,
;;;; mix_to_splitter, sink_frame, audren_frame, update_stateful, mix_effects,
;;;; aux_ring, effect_aux, capture_write, effect_capture, effect_mix, q14,
;;;; effect_biquad, recip_estimate, effect_limiter, effect_delay,
;;;; effect_reverb, effect_i3dl2 and effect_compressor with their helpers),
;;;; which is ported from Eden
;;;; (src/audio_core/renderer/voice/voice_info.cpp,
;;;; renderer/behavior/info_updater.cpp,
;;;; renderer/command/data_source/decode.cpp,
;;;; renderer/command/resample/resample.cpp,
;;;; renderer/command/effect/biquad_filter.cpp, aux_.cpp, capture.cpp,
;;;; light_limiter.cpp, delay.cpp, reverb.cpp, i3dl2_reverb.cpp,
;;;; compressor.cpp,
;;;; renderer/effect/, renderer/command/mix/,
;;;; renderer/command/sink/, renderer/mix/mix_context.cpp,
;;;; renderer/splitter/, renderer/sink/):
;;;; SPDX-FileCopyrightText: Copyright 2025-2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2019-2022 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The renderer's DSP, ScarletNX's (audren_dsp.c at 370c8620): the state
;;;; that RequestUpdate sets (audio.lisp's AUDREN-UPDATE calls ARD-BEGIN,
;;;; ARD-VOICE-UPDATE and the other updates here) and the frame of 5 ms that
;;;; each started renderer renders (AUDREN-TICK calls ARD-FRAME):
;;;;
;;;;   * A renderer has a slot (8 at most, ScarletNX's SNX_AUDREN_MAX), and a
;;;;     slot has room for 0x400 voices and voice channels, 0x101 mixes and
;;;;     0x40 sinks, the most that OpenAudioRenderer takes. A renderer has as
;;;;     many voice channels as voices. Its splitters and their destinations
;;;;     (0x1000 and 0x4000 at most, as ScarletNX clamps them) come from one
;;;;     pool of each that the slots share. A renderer whose splitters do
;;;;     not fit in what is free has none (said one time).
;;;;   * The update: a new voice (is_new) starts over, stopped, with no wave
;;;;     buffer. A voice in use takes its play state (a stop of a voice that
;;;;     plays is "stopping" until the next frame), format, rate, channels
;;;;     (1 to 6), pitch, volume, biquads, quality, wave buffer count and
;;;;     index, ADPCM coefficients, flush count, flags, mix, splitter and
;;;;     channel resources. It takes each wave buffer that the program has
;;;;     not yet sent, when its start and end lie in its size (Eden's
;;;;     VoiceInfo::UpdateWaveBuffer). The update also takes each channel
;;;;     resource's send volumes, each mix's volume, buffers, matrix and
;;;;     destination, each sink's parameters and the splitters.
;;;;   * A voice's out: the played sample count and the consumed wave
;;;;     buffers of its first channel. A voice that no frame has played
;;;;     since it was new reads 0. A circular buffer sink's out: where it
;;;;     wrote two frames before.
;;;;   * A frame, as Eden's command generator orders it: the mixes sorted
;;;;     from the farthest from the final mix to it, each with its offset in
;;;;     the mix buffers. Then each voice in use with wave buffers, prepared
;;;;     (a flush drops buffers from the wave buffer index; a started voice
;;;;     gives its new buffers to its channels; a stopping voice consumes
;;;;     each buffer that it holds and starts its channels again). Each
;;;;     channel of a started voice with a buffer decodes the samples of a
;;;;     frame at its ratio (its rate over the renderer's, times its pitch,
;;;;     in Q15) from its buffers in ring order. A buffer that ends is
;;;;     consumed. A looping buffer starts again at its loop start until its
;;;;     loop count runs out. The samples are resampled (4 taps, 8 at high
;;;;     quality, the nearest at low), go through the voice's biquads and
;;;;     its volume ramp, and go to its mix's buffers (or through its
;;;;     splitter) with each send ramped from the last frame's volume. Then
;;;;     each submix goes to its destination through its matrix (or through
;;;;     its splitter), the final mix takes its volume, and the device sinks
;;;;     and the circular buffer sinks take the final mix's buffers.
;;;;   * The formats decoded: PCM16, float and DSP-ADPCM. Another format
;;;;     reads nothing and consumes its buffers (said one time), as
;;;;     ScarletNX and Eden do: neither decodes PCM8.
;;;;   * The effects: an update takes each effect's type, state, mix, process
;;;;     order and parameters (a delay or a reverb as Eden's DelayInfo::Update
;;;;     takes them; another type in a slot starts from nothing). In a frame,
;;;;     each mix that is mixed runs its effects in their process order before
;;;;     it goes to its destination. An aux effect writes its inputs to its
;;;;     send ring and reads its outputs from its return ring, a capture writes
;;;;     its inputs to its ring, each in guest memory with the DSP's offsets
;;;;     beside it. A buffer mixer adds its inputs to its outputs at their
;;;;     volumes. A biquad filter copies its inputs to its outputs and filters
;;;;     them there, as the voices' biquads do. A light limiter takes a gain
;;;;     from a detector of each channel's level, applied to the samples of a
;;;;     look-ahead line. Its lines come from one pool of 0x100000 samples that
;;;;     the renderers share. A limiter that does not fit passes its input
;;;;     (said one time). A delay feeds a line of each channel back through
;;;;     a matrix and a low-pass, in Eden's fixed point (Q14). A reverb takes
;;;;     early reflections from a pre-delay line, then a network of four
;;;;     feedback lines with all-passes; an I3DL2 reverb does the same with
;;;;     its own taps and filters. Their lines come from a second pool of
;;;;     0x200000 64-bit samples that the renderers share; one that does not
;;;;     fit, or a reverb with a line past a million samples, passes its
;;;;     input (said one time). A compressor takes a gain from the mean power
;;;;     of its channels in dB over a knee. Another type is not rendered:
;;;;     its buffers stay as they are (said one time for each type).
;;;;   * The first device sink of a renderer at 48 kHz goes to the host
;;;;     (lib's AUDIO-PUT), all such renderers summed. A renderer at another
;;;;     rate is not played (said one time).

(in-package :os.horizon.service)

(defconstant ard-slots 8)                ; renderers open at once (ScarletNX's SNX_AUDREN_MAX)
(defconstant ard-voices #x400)           ; the voices (and voice channels) of a slot
(defconstant ard-waves 4)                ; wave buffers a voice
(defconstant ard-chans 6)                ; channels a voice
(defconstant ard-temp #x4000)            ; the samples that one voice channel reads in a frame, at most
(defconstant ard-started 0)              ; a voice's play state (ScarletNX's SNX_AUDREN_*)
(defconstant ard-stopped 1)
(defconstant ard-paused 2)
(defconstant ard-stopping 3)
(defconstant ard-pcm16 2)                ; sample formats
(defconstant ard-pcmf32 5)
(defconstant ard-adpcm 6)
(defconstant ard-mixes #x101)            ; mixes a slot: 0x100 submixes and the final mix
(defconstant ard-sinks #x40)             ; sinks a slot
(defconstant ard-outs 24)                ; destination buffers of a voice channel or a mix (SNX_AUDREN_MIX_OUTS)
(defconstant ard-history 8)              ; samples a resampler keeps from the frame before
(defconstant ard-split-max #x1000)       ; splitters and destinations of a renderer, and of the pools
(defconstant ard-dest-max #x4000)
(defconstant ard-unused-mix #x7FFFFFFF)  ; a voice or mix that sends through a splitter
(defconstant ard-sink-device 1)
(defconstant ard-sink-circular 2)
(defconstant ard-effects #x100)          ; effects a slot
(defconstant ard-fx-p #xA0)              ; the bytes of an effect's own parameters
(defconstant ard-fx-mix 1)               ; effect types (ScarletNX's SNX_AUDREN_EFFECT_*)
(defconstant ard-fx-aux 2)
(defconstant ard-fx-delay 3)
(defconstant ard-fx-reverb 4)
(defconstant ard-fx-i3dl2 5)
(defconstant ard-fx-biquad 6)
(defconstant ard-fx-limiter 7)
(defconstant ard-fx-capture 8)
(defconstant ard-fx-compressor 9)
(defconstant ard-param-initialized 0)    ; an effect's parameter state: the program sets it, a frame makes it updated
(defconstant ard-param-updating 1)
(defconstant ard-param-updated 2)
(defconstant ard-fx-bq #x4000)           ; the first biquad state of the effects, past the voice channels' (#x2000 * 2)
(defconstant ard-dest-bq #x7000)         ; the first biquad state of the splitter destinations, past the effects' (#x4000 + #x3000)
(defconstant ard-look-max #x100000)      ; the light limiters' look-ahead samples, all renderers together
(defconstant ard-lines-max #x200000)     ; the delays' and the reverbs' line samples, all renderers together

(defmacro ard-r16 (a) `(wmem-read 16 (ldb (byte +aspace-bits+ 0) ,a)))
(defmacro ard-s32 (a) `(sext 32 (wr32 ,a)))

(defmacro ard-table (type n &rest names)
  `(progn (declaim (type (simple-array ,type (,n)) ,@names))
          ,@(mapcar (lambda (x)
                      `(defparameter ,x (make-array ,n :element-type ',type
                                                       :initial-element ,(case type (single-float 0.0) (double-float 0.0d0) (t 0)))))
                    names)))

;; each slot: in use, and its renderer's rate, samples a frame, mix buffers, voices, mixes and sinks, the revision
;; of its last update, and its splitters and destinations in their pools
(ard-table u8 8 *ard-on*)
(ard-table u32 8 *ard-rate* *ard-frame* *ard-buffers* *ard-nvoices* *ard-nmix* *ard-nsinks* *ard-neffects* *ard-rev*
  *ard-sbase* *ard-nsplit* *ard-dbase* *ard-ndest*)
;; each voice, by slot * 0x400 + its number
(ard-table u8 8192 *av-in-use* *av-fresh* *av-format* *av-quality* *av-channels* *av-flags* *av-play*
  *av-last-play*)
(ard-table u32 8192 *av-rate* *av-wave-count* *av-wave-index* *av-flush* *av-mix* *av-splitter*)
(ard-table single-float 8192 *av-pitch* *av-volume* *av-prev-volume*)
(ard-table u8 16384 *av-bq-on* *av-bq-was-on*)  ; its two biquads, by voice * 2 + filter
(ard-table single-float 49152 *av-bq-b*)        ; their b, by voice * 6 + filter * 3, and a, by voice * 4 + filter
(ard-table single-float 32768 *av-bq-a*)        ; * 2: the feedback ones added, Q14 over 16384 before revision 15
(ard-table u64 8192 *av-data* *av-data-size*)  ; the ADPCM coefficients
(ard-table u32 49152 *av-res*)                  ; a channel resource for each channel
;; each wave buffer, by voice * 4 + its number. sent: given to the channels, and the program's slot free again
(ard-table u64 32768 *aw-addr* *aw-size* *aw-ctx* *aw-ctx-size*)
(ard-table s32 32768 *aw-start* *aw-end* *aw-loop-start* *aw-loop-end* *aw-loop-count*)
(ard-table u8 32768 *aw-loop* *aw-ended* *aw-sent*)
;; each voice channel, by slot * 0x400 + its number: the buffers it may read (by channel * 4 + buffer), the one
;; it reads, those it consumed, where in it, the samples played, the resampler's fraction (Q15) and the loops
(ard-table u8 32768 *ac-valid*)
(ard-table u32 8192 *ac-index* *ac-consumed* *ac-offset*)
(ard-table u64 8192 *ac-played*)
(ard-table s64 8192 *ac-fraction*)
(ard-table s32 8192 *ac-loop-count*)
;; and its resource's in use and send volumes, the last frame's volumes (by channel * 24 + buffer), the ADPCM
;; decoder's header and last two samples, the resampler's last samples (by channel * 8) and its biquads' states
;; (by channel * 2 + filter: the last two inputs and outputs in float, two accumulators in Q14)
(ard-table u8 8192 *ac-in-use*)
(ard-table single-float 196608 *ac-mix* *ac-prev-mix*)
(ard-table u16 8192 *ac-adpcm-header*)
(ard-table s16 8192 *ac-yn0* *ac-yn1*)
(ard-table s16 65536 *ac-history*)
;; then the biquad filter effects' states, from ARD-FX-BQ by effect * 6 + channel, and the splitter destinations'
;; biquad states, from ARD-DEST-BQ by destination * 2 + filter
(ard-table double-float 61440 *ac-bq-x1* *ac-bq-x2* *ac-bq-y1* *ac-bq-y2*)
(ard-table s64 61440 *ac-bq-s0* *ac-bq-s1*)
;; each mix, by slot * 0x101 + its id: in use, volume, buffers, destination mix and splitter, its distance from
;; the final mix this frame (-1: not mixed), its first buffer, and its matrix (by mix * 576 + buffer * 24 + out)
(ard-table u8 2056 *am-in-use*)
(ard-table single-float 2056 *am-volume*)
(ard-table u32 2056 *am-buffers* *am-dest* *am-dest-split* *am-offset*)
(ard-table s32 2056 *am-distance*)
(ard-table single-float 1184256 *am-vol*)
;; each sink, by slot * 0x40 + its number: type, in use, its parameters as the program wrote them (0x120 bytes a
;; sink), and a circular buffer's write position and where it was one and two frames before
(ard-table u8 512 *ak-type* *ak-in-use*)
(ard-table u8 147456 *ak-p*)
(ard-table u32 512 *ak-pos* *ak-last* *ak-last2*)
;; each effect, by slot * 0x100 + its number: type, enabled, new since its last frame (fresh), its mix and process
;; order, and its own parameters as the program wrote them (0xA0 bytes an effect)
(ard-table u8 2048 *ae-type* *ae-on* *ae-fresh*)
(ard-table u32 2048 *ae-mix* *ae-order*)
(ard-table u8 327680 *ae-p*)
;; the first sample of an effect's lines in their pool, their samples (0: none) and a channel's; and the light
;; limiter's detector and gain (by effect * 6 + channel), and where each channel's look-ahead line is
(ard-table u32 2048 *ae-line* *ae-line-n* *ae-each*)
(ard-table single-float 12288 *ae-avg* *ae-gain*)
(ard-table u32 12288 *ae-look-pos* *ae-look-tail*)
(ard-table single-float 1048576 *ard-look*)
;; the delays' and the reverbs' lines, one pool of 64-bit samples (Eden's FixedPoint<50, 14>) that the renderers
;; share. An effect that made its state (made), and the delay's: its channels, its gains in Q14, and each channel's
;; position in its line and low-pass state (by effect * 6 + channel)
(ard-table s64 2097152 *ard-lines*)
(ard-table u8 2048 *ae-made*)
(ard-table u32 2048 *afd-count*)
(ard-table s32 2048 *afd-fb* *afd-dfb* *afd-cross* *afd-lp* *afd-lpfb*)
(ard-table u32 12288 *afd-pos*)
(ard-table s64 12288 *afd-z*)
(ard-table u32 2048 *afd-tail*)
;; the reverbs' lines, by effect * 14 + line: the first sample in the pool, its end, where it writes and reads, its
;; length (an I3DL2 line's delay), its maximum, and the gain of an all-pass, Q14 for the reverb, float for the I3DL2
;; reverb. The reverb's lines: 0 to 3 the feedback network's, 4 to 7 the all-passes', 8 the pre-delay, 9 the centre.
;; The I3DL2 reverb's: 0 to 3 the feedback network's, 4 to 7 and 8 to 11 the all-passes', 12 the centre, 13 the
;; early reflections
(ard-table u32 28672 *al-base*)
(ard-table s32 28672 *al-end* *al-in* *al-out* *al-count* *al-max*)
(ard-table s64 28672 *al-decay*)
(ard-table single-float 28672 *al-wet*)
;; the reverb's state: its early reflections' times and gains (by effect * 10 + tap), its pre-delay, its feedback
;; network's high-frequency gains and states (by effect * 4 + line) and the cosine of its first update
(ard-table s32 20480 *arv-etime*)
(ard-table s64 20480 *arv-egain*)
(ard-table s32 2048 *arv-pre-time*)
(ard-table s64 8192 *arv-hfgain* *arv-hfprev* *arv-fb*)
(ard-table s64 2048 *arv-cos*)
(ard-table u8 2048 *arv-cos-set*)
(ard-table u32 2048 *arv-tail*)
;; the I3DL2 reverb's state: its low-pass, gains, echo and dry gain, its early taps (by effect * 20 + tap) and the
;; tap of the late reverb, and its feedback network's filters (by effect * 12 + line * 3) and shelves
(ard-table single-float 2048 *ai3-lp0* *ai3-lp1* *ai3-lp2* *ai3-egain* *ai3-lgain* *ai3-echo* *ai3-dry*)
(ard-table s32 40960 *ai3-taps*)
(ard-table s32 2048 *ai3-e2l*)
(ard-table u32 2048 *ai3-tail*)
(ard-table single-float 24576 *ai3-coef*)
(ard-table single-float 8192 *ai3-shelf*)
;; the compressor's state (ScarletNX's ARCompressor)
(ard-table single-float 2048 *acp-det* *acp-held* *acp-gain* *acp-knee* *acp-klo* *acp-khi* *acp-rate* *acp-out*)
;; a frame's work for these effects: each channel's buffers, its input, the lines' outputs, the early taps' sums
;; and the all-passes' outputs (by channel), the delay's feedback matrix (by line * 6 + channel), the reverb's mix
;; and filters (by line), and the lengths of the lines an effect makes
(ard-table s32 6 *ard-fin* *ard-fout*)
(ard-table s64 6 *ard-xs* *ard-dl* *ard-o* *ard-ap*)
(ard-table s32 36 *ard-mx*)
(ard-table s64 4 *ard-mixk* *ard-fk*)
(ard-table u32 14 *ard-len*)
;; scratch table for the current voice's 16 cached signed 16-bit ADPCM coefficients
(ard-table s16 16 *ard-adpcm-coef*)

(defmacro ard-consts (name type &rest xs)
  `(progn (declaim (type (simple-array ,type (,(length xs))) ,name))
          (defparameter ,name (make-array ,(length xs) :element-type ',type :initial-contents ',xs))))

;; ScarletNX's tables (from Eden's reverb and I3DL2 reverb), as the bits of their single floats: the reverb's early
;; reflections' times and gains (by mode * 11 or 10 + tap), its lines' times (by mode * 4 + line) and maxima, then
;; the I3DL2 reverb's lines' minima and maxima, its all-passes' times, and its early taps' times and gains
(ard-consts *ard-rv-early-times* u32 #x00000000 #x40600000 #x40333301 #x407998FE #x402CCBFF #x41566640 #x40FCCC7F
  #x41066640 #x411E6640 #x41400000 #x41480000 #x00000000 #x413CCCC0 #x40B00000 #x41333300 #x41266640 #x42186660
  #x41B19980 #x41ECCCC0 #x41A99980 #x41C66660 #x42200000 #x00000000 #x42260000 #x41A40000 #x42253330 #x00000000
  #x41EC0000 #x42073330 #x4234CCC0 #x423B3330 #x00000000 #x42480000 #x42046660 #x422D3330 #x41B66660 #x42179990
  #x416E6640 #x420D3330 #x418F3320 #x4208CCC0 #x00000000 #x422D3330 #x42480000 #x00000000 #x00000000 #x00000000
  #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000)
(ard-consts *ard-rv-early-gains* u32 #x3F332FFD #x3F2E1405 #x3F332FFD #x3F2E1405 #x3F332FFD #x3F2E1405 #x3F332FFD
  #x3F2E1405 #x3F2E1405 #x3F2E1405 #x3F332FFD #x3F2E1405 #x3F332FFD #x3F2E1405 #x3F332FFD #x3F2E1405 #x3F2E1405
  #x3F2E1405 #x3F2E1405 #x3F2E1405 #x3F000000 #x3F332FFD #x3F332FFD #x3F2E1405 #x3F000000 #x3F2E1405 #x3F2E1405
  #x3F332FFD #x3F2E1405 #x00000000 #x3F6E1405 #x3F6B8402 #x3F5EB7FE #x3F5C27FA #x3F709FF9 #x3F4F5C07 #x3F4CCC03
  #x3F451BF8 #x3F428C05 #x3F2663FA #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
  #x00000000 #x00000000 #x00000000)
(ard-consts *ard-rv-fdn-times* u32 #x4257D020 #x429E6298 #x42E87A40 #x43029D84 #x4257D020 #x429E6298 #x42E87A40
  #x432A9D84 #x40A00000 #x41200000 #x40A00000 #x41200000 #x423C1EB0 #x428E0000 #x42CE0000 #x432A0000 #x4257D020
  #x429E6298 #x42E87A40 #x432A9D84)
(ard-consts *ard-rv-decay-times* u32 #x40E00000 #x41100000 #x41500000 #x41880000 #x40E00000 #x41100000 #x41500000
  #x41880000 #x3F800000 #x3F800000 #x3F800000 #x3F800000 #x40E00000 #x40E00000 #x41500000 #x41100000 #x40E00000
  #x41100000 #x41500000 #x41880000)
(ard-consts *ard-rv-fdn-max* u32 #x4257D020 #x429E6298 #x42E87A40 #x432A9D84)
(ard-consts *ard-rv-decay-max* u32 #x40E00000 #x41100000 #x41500000 #x41880000)
(ard-consts *ard-i3-min* u32 #x40A00000 #x40C00000 #x41500000 #x41600000)
(ard-consts *ard-i3-max* u32 #x4236D11A #x42A5903B #x4315F034 #x4387C9B4)
(ard-consts *ard-i3-decay0* u32 #x41880000 #x41500000 #x41100000 #x40E00000)
(ard-consts *ard-i3-decay1* u32 #x41980000 #x41300000 #x41200000 #x40C00000)
(ard-consts *ard-i3-tap-times* u32 #x3C8C60CC #x3D724B77 #x3E259D56 #x3EC7C676 #x3ED9BBF1 #x3EE92BA1 #x3F30929B
  #x3F3EF3F5 #x3F5576CD #x3F5C0853 #x00000000 #x3D99A62F #x3E2CD6C3 #x3E998CA0 #x3EACC554 #x3EBE6A12 #x3F1958C9
  #x3F377C57 #x3F515F35 #x3F5A06A7)
;; the I3DL2 reverb's 20 early tap gains, precomputed in Q14 (ard-fq of ScarletNX's snx_i3dl2_tap_gains)
(ard-consts *ard-i3-tap-gains-q* s64 10993 9998 16384 5845 11200 10809 8509 4048 7527 7376 10517 8991 15224 6270
  11938 11435 8952 4024 7407 7215)
;; the output each early tap goes to, by channel count * 10 + tap (the reverb) or * 20 + tap (the I3DL2 reverb)
(ard-consts *ard-rv-taps* u8 0 0 0 0 0 0 0 0 0 0  0 0 0 0 0 0 0 0 0 0  0 0 1 1 0 1 0 0 1 1  0 0 0 0 0 0 0 0 0 0
  0 0 1 1 0 1 2 2 3 3  0 0 0 0 0 0 0 0 0 0  0 0 1 1 2 2 4 4 5 5)
(ard-consts *ard-i3-taps* u8 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0  0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
  0 0 0 1 1 1 1 0 0 0 1 1 1 0 0 0 0 1 1 1  0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
  0 0 0 1 1 1 1 2 2 2 1 1 1 0 0 0 0 3 3 3  0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
  2 0 0 1 1 1 1 4 4 4 1 1 1 0 0 0 0 5 5 5)
;; the pools of splitters (their first destination, -1 for none, and their count) and of destinations (send
;; volumes and the last frame's, by destination * 24; the mix; the next of its splitter, -1 at the end; in use; a
;; voice sent through it this frame)
(ard-table s32 4096 *asp-head*)
(ard-table u32 4096 *asp-count*)
(ard-table single-float 393216 *ad-vol* *ad-prev*)
(ard-table u32 16384 *ad-mix*)
(ard-table s32 16384 *ad-next*)
(ard-table u8 16384 *ad-in-use* *ad-need*)
(ard-table u8 32768 *ad-bq-on* *ad-bq-was-on*)  ; its two biquads (REV12+), by destination * 2 + filter
(ard-table single-float 98304 *ad-bq-b*)        ; their b, by destination * 6 + filter * 3, and a, by destination * 4
(ard-table single-float 65536 *ad-bq-a*)        ; + filter * 2: the feedback ones added, Q14 over 16384 before REV15
;; a frame's work: the mix buffers, then one for each channel of the voice it plays plus one scratch buffer for a
;; splitter destination's biquads ((0x400 + 6 + 1) x 1024), the decoded samples of a voice channel, the mixes in their
;; order, the mix sort's search and each mix's state in it, then the edges of the one it searches
(ard-table single-float 1055744 *ard-buf*)
(ard-table u8 1032 *ard-buf-nz*)
(ard-table s16 16392 *ard-temp*)
(ard-table u32 257 *ard-order*)
(ard-table u32 66306 *ard-stack*)
(ard-table u8 514 *ard-seen*)
;; each slot's device sink in its last frame (1 when it wrote), and that frame in stereo (by slot * 2048); the
;; host's frame, all renderers at 48 kHz summed
(ard-table u8 8 *ard-device*)
(ard-table s16 16384 *ard-stereo*)
(ard-table single-float 2048 *ard-host*)

(declaim (type u32 *ard-warn-bits* *ard-warn-fmt* *ard-warn-eff* *ard-warn-la* *ard-warn-dl*))
(defparameter *ard-warn-bits* 0)
(defparameter *ard-warn-fmt* 0)
(defparameter *ard-warn-eff* 0)
(defparameter *ard-warn-la* 0)
(defparameter *ard-warn-dl* 0)

(defun ard-reset ()
  "no slot in use"
  (setq *ard-warn-bits* 0)
  (dotimes (k ard-slots) (setf (aref *ard-on* k) 0))
  nil)

(defun ard-pool-at (k n dests)
  "the first index of N free splitters (DESTS 0) or destinations (DESTS 1) for slot K in their pool -> it, or
   the pool's size when they do not fit"
  (declare (type u32 k n dests))
  (let* ((cap (if (= dests 1) ard-dest-max ard-split-max)) (at cap))
    (declare (type u32 cap at))
    (dotimes (j (+ ard-slots 1))                    ; the candidates: 0, and the end of each slot's range
      (let ((c (if (= j ard-slots) 0
                   (if (and (/= j k) (/= (aref *ard-on* j) 0))
                       (if (= dests 1) (+ (aref *ard-dbase* j) (aref *ard-ndest* j))
                           (+ (aref *ard-sbase* j) (aref *ard-nsplit* j)))
                       cap)))
            (free t))
        (declare (type u32 c))
        (when (> (+ c n) cap) (setq free nil))
        (dotimes (o ard-slots)
          (when (and free (/= o k) (/= (aref *ard-on* o) 0))
            (let ((b (if (= dests 1) (aref *ard-dbase* o) (aref *ard-sbase* o)))
                  (m (if (= dests 1) (aref *ard-ndest* o) (aref *ard-nsplit* o))))
              (declare (type u32 b m))
              (when (and (/= m 0) (< c (+ b m)) (< b (+ c n))) (setq free nil)))))
        (when (and free (< c at)) (setq at c))))
    at))

(defun ard-open (rate frame buffers submixes voices sinks effects splitters dests)
  "a slot for a renderer of these counts, its state zero -> the slot, or ARD-SLOTS when none is free"
  (declare (type u32 rate frame buffers submixes voices sinks effects splitters dests))
  (let ((k ard-slots))
    (declare (type u32 k))
    (dotimes (i ard-slots)
      (when (and (= k ard-slots) (= (aref *ard-on* i) 0)) (setq k i)))
    (when (< k ard-slots)
      (setf (aref *ard-rate* k) rate (aref *ard-frame* k) frame (aref *ard-buffers* k) buffers
            (aref *ard-nvoices* k) voices (aref *ard-nmix* k) (+ submixes 1) (aref *ard-nsinks* k) sinks
            (aref *ard-neffects* k) (min effects ard-effects)
            (aref *ard-rev* k) 0 (aref *ard-device* k) 0 (aref *ard-nsplit* k) 0 (aref *ard-ndest* k) 0)
      ;; without both, no splitter is used
      (when (and (/= splitters 0) (/= dests 0))
        (let* ((ns (min splitters ard-split-max)) (nd (min dests ard-dest-max))
               (sb (ard-pool-at k ns 0)) (db (ard-pool-at k nd 1)))
          (declare (type u32 ns nd sb db))
          (if (or (= sb ard-split-max) (= db ard-dest-max))
              (ipc-say 1 "audren: no room for " (udec ns) " splitters and " (udec nd)
                       " destinations: the renderer has none")
              (setf (aref *ard-sbase* k) sb (aref *ard-nsplit* k) ns (aref *ard-dbase* k) db (aref *ard-ndest* k) nd))))
      (setf (aref *ard-on* k) 1)
      (dotimes (i ard-voices)
        (ard-voice-zero (+ (* k ard-voices) i))
        (ard-chan-zero (+ (* k ard-voices) i)))
      (dotimes (i ard-mixes)
        (let ((m (+ (* k ard-mixes) i)))
          (declare (type u32 m))
          (setf (aref *am-in-use* m) 0 (aref *am-volume* m) 0.0 (aref *am-buffers* m) 0 (aref *am-dest* m) 0
                (aref *am-dest-split* m) 0 (aref *am-offset* m) 0 (aref *am-distance* m) 0)
          (dotimes (j 576) (setf (aref *am-vol* (+ (* m 576) j)) 0.0))))
      (dotimes (i ard-effects) (ard-effect-zero (+ (* k ard-effects) i)))
      (dotimes (i ard-sinks)
        (let ((x (+ (* k ard-sinks) i)))
          (declare (type u32 x))
          (setf (aref *ak-type* x) 0 (aref *ak-in-use* x) 0 (aref *ak-pos* x) 0 (aref *ak-last* x) 0
                (aref *ak-last2* x) 0)
          (dotimes (j #x120) (setf (aref *ak-p* (+ (* x #x120) j)) 0))))
      (dotimes (i (aref *ard-nsplit* k))
        (setf (aref *asp-head* (+ (aref *ard-sbase* k) i)) -1 (aref *asp-count* (+ (aref *ard-sbase* k) i)) 0))
      (dotimes (i (aref *ard-ndest* k))
        (let ((d (+ (aref *ard-dbase* k) i)))
          (declare (type u32 d))
          (setf (aref *ad-mix* d) ard-unused-mix (aref *ad-next* d) -1 (aref *ad-in-use* d) 0 (aref *ad-need* d) 0)
          (dotimes (j ard-outs)
            (setf (aref *ad-vol* (+ (* d ard-outs) j)) 0.0 (aref *ad-prev* (+ (* d ard-outs) j)) 0.0))
          (ard-dest-bq-zero d))))
    k))

(defun ard-dest-bq-zero (d)
  "the biquad parameters and states of destination D zero"
  (declare (type u32 d))
  (dotimes (f 2)
    (let ((b (+ ard-dest-bq (* d 2) f)))
      (declare (type u32 b))
      (setf (aref *ad-bq-on* (+ (* d 2) f)) 0 (aref *ad-bq-was-on* (+ (* d 2) f)) 0
            (aref *ac-bq-x1* b) 0d0 (aref *ac-bq-x2* b) 0d0 (aref *ac-bq-y1* b) 0d0 (aref *ac-bq-y2* b) 0d0
            (aref *ac-bq-s0* b) 0 (aref *ac-bq-s1* b) 0))
    (dotimes (j 3) (setf (aref *ad-bq-b* (+ (* d 6) (* f 3) j)) 0.0))
    (dotimes (j 2) (setf (aref *ad-bq-a* (+ (* d 4) (* f 2) j)) 0.0)))
  nil)

(defun ard-effect-zero (e)
  "effect E (an index) as a new renderer has it: no type, its state zero"
  (declare (type u32 e))
  (setf (aref *ae-type* e) 0 (aref *ae-on* e) 0 (aref *ae-fresh* e) 0 (aref *ae-mix* e) 0 (aref *ae-order* e) 0
        (aref *ae-line* e) 0 (aref *ae-line-n* e) 0 (aref *ae-each* e) 0 (aref *ae-made* e) 0
        (aref *afd-tail* e) 0 (aref *arv-tail* e) 0)
  (dotimes (j ard-fx-p) (setf (aref *ae-p* (+ (* e ard-fx-p) j)) 0))
  (ard-fx-bq-zero e)
  nil)

(defun ard-fx-bq-zero (e)
  "the biquad states of effect E zero"
  (declare (type u32 e))
  (dotimes (ch ard-chans)
    (let ((b (+ ard-fx-bq (* e ard-chans) ch)))
      (declare (type u32 b))
      (setf (aref *ac-bq-x1* b) 0d0 (aref *ac-bq-x2* b) 0d0 (aref *ac-bq-y1* b) 0d0 (aref *ac-bq-y2* b) 0d0
            (aref *ac-bq-s0* b) 0 (aref *ac-bq-s1* b) 0)))
  nil)

(defun ard-close (k)
  (declare (type u32 k))
  (when (< k ard-slots) (setf (aref *ard-on* k) 0))
  nil)

(defun ard-voice-zero (v)
  (declare (type u32 v))
  (setf (aref *av-in-use* v) 0 (aref *av-fresh* v) 0 (aref *av-format* v) 0 (aref *av-quality* v) 0
        (aref *av-channels* v) 0 (aref *av-flags* v) 0 (aref *av-play* v) 0 (aref *av-last-play* v) 0
        (aref *av-rate* v) 0 (aref *av-wave-count* v) 0 (aref *av-wave-index* v) 0 (aref *av-flush* v) 0
        (aref *av-mix* v) 0 (aref *av-splitter* v) 0 (aref *av-pitch* v) 0.0 (aref *av-volume* v) 0.0
        (aref *av-data* v) 0 (aref *av-data-size* v) 0 (aref *av-prev-volume* v) 0.0)
  (dotimes (c ard-chans) (setf (aref *av-res* (+ (* v ard-chans) c)) 0))
  (dotimes (f 2) (setf (aref *av-bq-on* (+ (* v 2) f)) 0 (aref *av-bq-was-on* (+ (* v 2) f)) 0))
  (dotimes (j 6) (setf (aref *av-bq-b* (+ (* v 6) j)) 0.0))
  (dotimes (j 4) (setf (aref *av-bq-a* (+ (* v 4) j)) 0.0))
  (dotimes (w ard-waves)
    (let ((x (+ (* v ard-waves) w)))
      (declare (type u32 x))
      (setf (aref *aw-addr* x) 0 (aref *aw-size* x) 0 (aref *aw-ctx* x) 0 (aref *aw-ctx-size* x) 0
            (aref *aw-start* x) 0 (aref *aw-end* x) 0 (aref *aw-loop-start* x) 0 (aref *aw-loop-end* x) 0
            (aref *aw-loop-count* x) 0 (aref *aw-loop* x) 0 (aref *aw-ended* x) 0 (aref *aw-sent* x) 0)))
  nil)

(defun ard-chan-clean (c)
  "voice channel C as at the first frame of its voice: what the DSP keeps of it zero, its send volumes kept and the
   last frame's the same, so they do not ramp"
  (declare (type u32 c))
  (dotimes (w ard-waves) (setf (aref *ac-valid* (+ (* c ard-waves) w)) 0))
  (setf (aref *ac-index* c) 0 (aref *ac-consumed* c) 0 (aref *ac-offset* c) 0 (aref *ac-played* c) 0
        (aref *ac-fraction* c) 0 (aref *ac-loop-count* c) 0 (aref *ac-adpcm-header* c) 0 (aref *ac-yn0* c) 0
        (aref *ac-yn1* c) 0)
  (dotimes (j ard-history) (setf (aref *ac-history* (+ (* c ard-history) j)) 0))
  (dotimes (f 2)
    (let ((b (+ (* c 2) f)))
      (declare (type u32 b))
      (setf (aref *ac-bq-x1* b) 0d0 (aref *ac-bq-x2* b) 0d0 (aref *ac-bq-y1* b) 0d0 (aref *ac-bq-y2* b) 0d0
            (aref *ac-bq-s0* b) 0 (aref *ac-bq-s1* b) 0)))
  (dotimes (j ard-outs) (setf (aref *ac-prev-mix* (+ (* c ard-outs) j)) (aref *ac-mix* (+ (* c ard-outs) j))))
  nil)

(defun ard-chan-zero (c)
  (declare (type u32 c))
  (setf (aref *ac-in-use* c) 0)
  (dotimes (j ard-outs) (setf (aref *ac-mix* (+ (* c ard-outs) j)) 0.0))
  (ard-chan-clean c))

;;; ---- the update (ScarletNX's update_voice and take_wave) ----------------------------------------------

(defun ard-adpcm-bytes (n)
  "the bytes of ADPCM that hold sample N: 8 a frame of 14, a header byte, 2 samples a byte"
  (declare (type u32 n))
  (let ((r (mod n 14)))
    (declare (type u32 r))
    (+ (* (floor n 14) 8) (if (= r 0) 0 (+ (floor r 2) 1 (mod r 2))))))

(defun ard-take-wave (x wb format)
  "wave buffer X from the WaveBuffer at WB, when its start and end lie in its size"
  (declare (type u32 x format) (type u64 wb))
  (let ((st (ard-s32 (+ wb #x10))) (en (ard-s32 (+ wb #x14))) (size (wr64 (+ wb 8))))
    (declare (type s32 st en) (type u64 size))
    (when (and (>= st 0) (>= en 0)
               (if (= format ard-adpcm)
                   (and (<= (ard-adpcm-bytes st) size) (<= (ard-adpcm-bytes en) size))
                   (let ((bytes (if (= format ard-pcmf32) 4 2)))
                     (declare (type u32 bytes))
                     (and (<= (* st bytes) size) (<= (* en bytes) size)))))
      (setf (aref *aw-addr* x) (wr64 wb) (aref *aw-size* x) size (aref *aw-start* x) st (aref *aw-end* x) en
            (aref *aw-loop* x) (wr8 (+ wb #x18)) (aref *aw-ended* x) (wr8 (+ wb #x19))
            (aref *aw-loop-count* x) (ard-s32 (+ wb #x1C))
            (aref *aw-ctx* x) (wr64 (+ wb #x20)) (aref *aw-ctx-size* x) (wr64 (+ wb #x28))
            (aref *aw-loop-start* x) (ard-s32 (+ wb #x30)) (aref *aw-loop-end* x) (ard-s32 (+ wb #x34))
            (aref *aw-sent* x) 0)))
  nil)

(defun ard-voice-update (k i vi vo v2)
  "voice I of slot K from the VoiceInParameter at VI (V2: revision 15's, 0x18 bytes longer), its VoiceOutStatus
   written at VO. VoiceIn: is_new 8, in_use 9, play state 0xA, format 0xB, rate 0xC, channels 0x18, pitch 0x1C,
   volume 0x20; then, 0x18 further on with V2: wave buffer count 0x3C and index 0x40, data 0x48 and size 0x50, mix
   0x58, splitter 0x5C, wave buffers 0x60 (0x38 each), channel resources 0x140, flush count 0x159, flags 0x15C,
   quality 0x15E"
  (declare (type u32 k i v2) (type u64 vi vo))
  (let ((v (+ (* k ard-voices) i)) (base (* k ard-voices)))
    (declare (type u32 v base))
    (when (/= (wr8 (+ vi 8)) 0)
      (ard-voice-zero v)
      (setf (aref *av-fresh* v) 1 (aref *av-play* v) ard-stopped)
      (dotimes (w ard-waves) (setf (aref *aw-sent* (+ (* v ard-waves) w)) 1)))
    (setf (aref *av-in-use* v) (wr8 (+ vi 9)))
    (when (/= (aref *av-in-use* v) 0)
      (setf (aref *av-last-play* v) (aref *av-play* v))
      (case (wr8 (+ vi #xA))
        (0 (setf (aref *av-play* v) ard-started))
        (1 (when (/= (aref *av-play* v) ard-stopped) (setf (aref *av-play* v) ard-stopping)))
        (2 (setf (aref *av-play* v) ard-paused)))
      (setf (aref *av-format* v) (wr8 (+ vi #xB)) (aref *av-rate* v) (wr32 (+ vi #xC))
            (aref *av-channels* v) (max 1 (min ard-chans (wr32 (+ vi #x18))))
            (aref *av-pitch* v) (bits-f32 (wr32 (+ vi #x1C))) (aref *av-volume* v) (bits-f32 (wr32 (+ vi #x20))))
      ;; the biquads: enabled 0, Q14 b 2 and a 8; V2's floats b 4 and a 0x10
      (dotimes (f 2)
        (let ((bq (+ vi #x24 (* f (if (= v2 1) #x18 #xC)))))
          (declare (type u64 bq))
          (setf (aref *av-bq-on* (+ (* v 2) f)) (wr8 bq))
          (dotimes (j 3)
            (setf (aref *av-bq-b* (+ (* v 6) (* f 3) j))
                  (if (= v2 1) (bits-f32 (wr32 (+ bq 4 (* j 4))))
                      (/ (float (sext 16 (ard-r16 (+ bq 2 (* j 2)))) 1.0) 16384.0))))
          (dotimes (j 2)
            (setf (aref *av-bq-a* (+ (* v 4) (* f 2) j))
                  (if (= v2 1) (bits-f32 (wr32 (+ bq #x10 (* j 4))))
                      (/ (float (sext 16 (ard-r16 (+ bq 8 (* j 2)))) 1.0) 16384.0))))))
      (let ((p (+ vi (if (= v2 1) #x18 0))))
        (declare (type u64 p))
        (when (<= (wr8 (+ p #x15E)) 2) (setf (aref *av-quality* v) (wr8 (+ p #x15E))))
        (setf (aref *av-wave-count* v) (wr32 (+ p #x3C)) (aref *av-wave-index* v) (mod (ard-r16 (+ p #x40)) ard-waves)
              (aref *av-data* v) (wr64 (+ p #x48)) (aref *av-data-size* v) (wr64 (+ p #x50))
              (aref *av-flush* v) (wrap 32 (+ (aref *av-flush* v) (wr8 (+ p #x159))))
              (aref *av-mix* v) (wr32 (+ p #x58)) (aref *av-splitter* v) (wr32 (+ p #x5C))
              (aref *av-flags* v) (wr8 (+ p #x15C)))
        (dotimes (c ard-chans) (setf (aref *av-res* (+ (* v ard-chans) c)) (wr32 (+ p #x140 (* c 4)))))
        (dotimes (w ard-waves)
          (let ((wb (+ p #x60 (* w #x38))))
            (declare (type u64 wb))
            (when (= (wr8 (+ wb #x1A)) 0) (ard-take-wave (+ (* v ard-waves) w) wb (aref *av-format* v)))))))
    ;; the out: its first channel's played samples and consumed buffers, 0 until a frame played it
    (let ((r (aref *av-res* (* v ard-chans))))
      (declare (type u32 r))
      (when (and (= (aref *av-fresh* v) 0) (< r (aref *ard-nvoices* k)))
        (ww64 vo (aref *ac-played* (+ base r)))
        (ww32 (+ vo 8) (aref *ac-consumed* (+ base r))))))
  nil)

;;; ---- the rest of the update (ScarletNX's audren_state_update and update_splitters) ------------------

(defun ard-splitters (k p size revn)
  "slot K's splitters from the section at P of SIZE bytes: a header 'SNDH', infos 'SNDI', destinations 'SNDD'"
  (declare (type u32 k size revn) (type u64 p))
  (let ((nsplit (aref *ard-nsplit* k)) (ndest (aref *ard-ndest* k))
        (sb (aref *ard-sbase* k)) (db (aref *ard-dbase* k)) (off #x20))
    (declare (type u32 nsplit ndest sb db) (type u64 off))
    (when (and (/= nsplit 0) (>= revn 2) (>= size #x20) (= (wr32 p) #x48444E53))
      (let ((ninfo (wr32 (+ p 4))) (ndata (wr32 (+ p 8))))
        (declare (type u32 ninfo ndata))
        (block infos
          (dotimes (i ninfo)
            (when (or (> (+ off #x10) size) (/= (wr32 (+ p off)) #x49444E53)) (return-from infos))
            (let* ((id (wr32 (+ p off 4))) (listed (wr32 (+ p off #xC))) (n listed) (last -1))
              (declare (type u32 id listed n) (type s32 last))
              (when (or (>= id nsplit) (> (+ off #x1C (* listed 4)) size)) (return-from infos))
              ;; the old chain undone
              (let ((sp (+ sb id)))
                (declare (type u32 sp))
                (dotimes (j ndest)
                  (when (>= (aref *asp-head* sp) 0)
                    (let ((h (+ db (aref *asp-head* sp))))
                      (declare (type u32 h))
                      (setf (aref *asp-head* sp) (aref *ad-next* h) (aref *ad-next* h) -1))))
                (setf (aref *asp-head* sp) -1 (aref *asp-count* sp) 0)
                (when (and (< revn 5) (> n (floor ndest nsplit))) (setq n (floor ndest nsplit))) ; fixed in REV5
                (block dests
                  (dotimes (j n)
                    (let ((d (wr32 (+ p off #x10 (* j 4)))))
                      (declare (type u32 d))
                      (when (>= d ndest) (return-from dests))
                      (if (< last 0)
                          (setf (aref *asp-head* sp) d)
                          (setf (aref *ad-next* (+ db last)) d))
                      (setf (aref *ad-next* (+ db d)) -1 last d
                            (aref *asp-count* sp) (+ (aref *asp-count* sp) 1))))))
              (setq off (+ off #x1C (* listed 4))))))
        (let* ((dsize (cond ((>= revn 15) #xA8) ((>= revn 12) #x90) (t #x70)))
               (use (cond ((>= revn 15) #x9C) ((>= revn 12) #x84) (t #x6C))))
          (declare (type u32 dsize use))
          (block datas
            (dotimes (i ndata)
              (when (or (> (+ off dsize) size) (/= (wr32 (+ p off)) #x44444E53)) (return-from datas))
              (let ((id (wr32 (+ p off 4))))
                (declare (type u32 id))
                (when (>= id ndest) (return-from datas))
                (let ((d (+ db id)) (on (wr8 (+ p off use))))
                  (declare (type u32 d on))
                  (setf (aref *ad-mix* d) (wr32 (+ p off #x68)))
                  (dotimes (j ard-outs)
                    (setf (aref *ad-vol* (+ (* d ard-outs) j)) (bits-f32 (wr32 (+ p off 8 (* j 4))))))
                  (if (>= revn 12)
                      (let ((v2 (if (>= revn 15) 1 0)))
                        (declare (type u32 v2))
                        (dotimes (f 2)
                          (let ((bq (+ p off #x6C (* f (if (= v2 1) #x18 #xC)))))
                            (declare (type u64 bq))
                            (setf (aref *ad-bq-on* (+ (* d 2) f)) (wr8 bq))
                            (dotimes (j 3)
                              (setf (aref *ad-bq-b* (+ (* d 6) (* f 3) j))
                                    (if (= v2 1) (bits-f32 (wr32 (+ bq 4 (* j 4))))
                                        (/ (float (sext 16 (ard-r16 (+ bq 2 (* j 2)))) 1.0) 16384.0))))
                            (dotimes (j 2)
                              (setf (aref *ad-bq-a* (+ (* d 4) (* f 2) j))
                                    (if (= v2 1) (bits-f32 (wr32 (+ bq #x10 (* j 4))))
                                        (/ (float (sext 16 (ard-r16 (+ bq 8 (* j 2)))) 1.0) 16384.0)))))))
                      (dotimes (f 2) (setf (aref *ad-bq-on* (+ (* d 2) f)) 0)))
                  (when (and (= (aref *ad-in-use* d) 0) (/= on 0)) ; newly in use: no ramp
                    (dotimes (j ard-outs)
                      (setf (aref *ad-prev* (+ (* d ard-outs) j)) (aref *ad-vol* (+ (* d ard-outs) j))))
                    (dotimes (f 2) (setf (aref *ad-bq-was-on* (+ (* d 2) f)) 0))
                    (setf (aref *ad-need* d) 0))
                  (setf (aref *ad-in-use* d) on)))
              (setq off (+ off dsize))))))))
  nil)

(defun ard-begin (k rev splitters size)
  "the start of an update of slot K that fits its output: its revision, and its splitters from the section at
   SPLITTERS of SIZE bytes"
  (declare (type u32 k rev size) (type u64 splitters))
  (setf (aref *ard-rev* k) rev)
  (ard-splitters k splitters size (ard-rev-number rev))
  nil)

(defun ard-rev-number (rev)
  "the number in a revision, 'REV' and '0' + n, 0 below '0'"
  (declare (type u32 rev))
  (let ((c (ldb (byte 8 24) rev))) (declare (type u32 c)) (if (< c #x30) 0 (- c #x30))))

(defun ard-res-update (k i r)
  "voice channel resource I of slot K from the VoiceChannelResource at R: in use 0x64, send volumes 4"
  (declare (type u32 k i) (type u64 r))
  (let ((c (+ (* k ard-voices) i)))
    (declare (type u32 c))
    (setf (aref *ac-in-use* c) (wr8 (+ r #x64)))
    (when (/= (aref *ac-in-use* c) 0)
      (dotimes (j ard-outs) (setf (aref *ac-mix* (+ (* c ard-outs) j)) (bits-f32 (wr32 (+ r 4 (* j 4))))))))
  nil)

(defun ard-mix-update (k id mi)
  "mix ID of slot K from the MixInParameter at MI: volume 0, buffers 8, in use 0xC, matrix 0x24, destination
   0x924 and its splitter 0x928"
  (declare (type u32 k id) (type u64 mi))
  (let ((m (+ (* k ard-mixes) id)))
    (declare (type u32 m))
    (setf (aref *am-in-use* m) (wr8 (+ mi #xC)) (aref *am-volume* m) (bits-f32 (wr32 mi))
          (aref *am-buffers* m) (min ard-outs (wr32 (+ mi 8)))
          (aref *am-dest* m) (wr32 (+ mi #x924)) (aref *am-dest-split* m) (wr32 (+ mi #x928)))
    (dotimes (j 576) (setf (aref *am-vol* (+ (* m 576) j)) (bits-f32 (wr32 (+ mi #x24 (* j 4)))))))
  nil)

(defun ard-mixes-update (k mixes size revn)
  "slot K's mixes from the section at MIXES of SIZE bytes (checked): before REV7 entry i is mix i, from it a header
   of 32 bytes with the count, and each entry names its mix (one past the opened ones is skipped)"
  (declare (type u32 k size revn) (type u64 mixes))
  (let ((n (if (>= revn 7) (wr32 (+ mixes 4)) (floor size #x930))) (at (if (>= revn 7) (+ mixes #x20) mixes)))
    (declare (type u32 n) (type u64 at))
    (when (and (> n (aref *ard-nmix* k)) (ipc-say-once #x41520003))
      (ipc-say 1 "audren: an update holds " (udec n) " mixes, the renderer opened " (udec (aref *ard-nmix* k))))
    (dotimes (i n)
      (let* ((mi (+ at (* i #x930))) (id (if (>= revn 7) (wr32 (+ mi #x10)) i)))
        (declare (type u64 mi) (type u32 id))
        (if (< id (aref *ard-nmix* k))
            (ard-mix-update k id mi)
            (when (and (>= revn 7) (ipc-say-once #x41520004))
              (ipc-say 1 "audren: the update of mix " (udec id) " is skipped: the renderer opened "
                       (udec (aref *ard-nmix* k)) " mixes"))))))
  nil)

(defun ard-sink-update (k i si so)
  "sink I of slot K from the SinkInParameter at SI: type 0, in use 1, its parameters from 0x20. Its out at SO: a
   circular buffer's write offset two frames before"
  (declare (type u32 k i) (type u64 si so))
  (let ((x (+ (* k ard-sinks) i)))
    (declare (type u32 x))
    (setf (aref *ak-type* x) (wr8 si) (aref *ak-in-use* x) (wr8 (+ si 1)))
    (dotimes (j #x120) (setf (aref *ak-p* (+ (* x #x120) j)) (wr8 (+ si #x20 j))))
    (ww32 so (aref *ak-last2* x)))
  nil)

(defmacro ard-fx (e o) `(aref *ae-p* (+ (* ,e ard-fx-p) ,o)))
(defmacro ard-fx16 (e o) `(logior (ard-fx ,e ,o) (ash (ard-fx ,e (+ ,o 1)) 8)))
(defmacro ard-fx32 (e o)
  `(logior (ard-fx ,e ,o) (ash (ard-fx ,e (+ ,o 1)) 8) (ash (ard-fx ,e (+ ,o 2)) 16) (ash (ard-fx ,e (+ ,o 3)) 24)))
(defmacro ard-fx64 (e o) `(logior (ard-fx32 ,e ,o) (ash (ard-fx32 ,e (+ ,o 4)) 32)))

(defun ard-channels-ok (c)
  "C is a channel count that a delay or a reverb takes"
  (declare (type u32 c))
  (or (= c 1) (= c 2) (= c 4) (= c 6)))

(defun ard-stateful-at (type)
  "where an effect of TYPE keeps its parameter state, for the types that take it as Eden's DelayInfo::Update does,
   else 0"
  (declare (type u32 type))
  (cond ((= type ard-fx-delay) #x34) ((= type ard-fx-reverb) #x40) ((= type ard-fx-i3dl2) #x48) (t 0)))

(defun ard-effect-stateful (e ei at)
  "effect E (a delay or a reverb) from the EffectInParameter at EI, its parameter state at AT: an invalid input
   channel count takes nothing, an invalid output count takes the input count and keeps the state, and a state
   that is not updated is kept (Eden's DelayInfo::Update)"
  (declare (type u32 e at) (type u64 ei))
  (let ((in (+ ei #x20)))
    (declare (type u64 in))
    (when (ard-channels-ok (ard-r16 (+ in #xC)))
      (let ((old (ard-fx e at)) (count-ok (ard-channels-ok (ard-r16 (+ in #xE)))))
        (declare (type u32 old))
        (setf (aref *ae-on* e) (wr8 (+ ei 2)) (aref *ae-mix* e) (wr32 (+ ei 4)) (aref *ae-order* e) (wr32 (+ ei #x18)))
        (dotimes (j ard-fx-p) (setf (ard-fx e j) (wr8 (+ in j))))
        (unless count-ok (setf (ard-fx e #xE) (wr8 (+ in #xC)) (ard-fx e #xF) (wr8 (+ in #xD))))
        (when (or (not count-ok) (/= old ard-param-updated)) (setf (ard-fx e at) old))
        (when (/= (wr8 (+ ei 1)) 0) (setf (ard-fx e at) ard-param-initialized)))))
  nil)

(defun ard-effect-update (k i ei revn)
  "effect I of slot K from the EffectInParameter at EI: type 0, is_new 1, enabled 2, mix 4, process order 0x18, its
   own parameters from 0x20. Another type in the slot starts from nothing (Eden's ResetEffect). A compressor before
   revision 9 takes no update, as in Eden"
  (declare (type u32 k i revn) (type u64 ei))
  (when (< i (aref *ard-neffects* k))
    (let* ((e (+ (* k ard-effects) i)) (type (wr8 ei)) (at (ard-stateful-at type)))
      (declare (type u32 e type at))
      (when (/= (aref *ae-type* e) type)
        (dotimes (j ard-fx-p) (setf (ard-fx e j) 0))
        (setf (aref *ae-on* e) 0 (aref *ae-mix* e) ard-unused-mix (aref *ae-line-n* e) 0 (aref *ae-each* e) 0
              (aref *ae-made* e) 0)
        (ard-fx-bq-zero e))
      (when (or (/= (wr8 (+ ei 1)) 0) (/= (aref *ae-type* e) type)) (setf (aref *ae-fresh* e) 1))
      (setf (aref *ae-type* e) type)
      (cond ((/= at 0) (ard-effect-stateful e ei at))
            ((and (= type ard-fx-compressor) (< revn 9)) nil)
            (t
             (setf (aref *ae-on* e) (wr8 (+ ei 2)) (aref *ae-mix* e) (wr32 (+ ei 4))
                   (aref *ae-order* e) (wr32 (+ ei #x18)))
             (dotimes (j ard-fx-p) (setf (ard-fx e j) (wr8 (+ ei #x20 j))))))))
  nil)

;;; ---- a frame (ScarletNX's voice_prepare, voice_channel and end_wave) --------------------------------

(defun ard-chan (k v ch)
  "the voice channel of channel CH of voice V (an index) in slot K"
  (declare (type u32 k v ch))
  (+ (* k ard-voices) (aref *av-res* (+ (* v ard-chans) ch))))

(defun ard-next (c)
  "voice channel C past the buffer it reads, which is consumed"
  (declare (type u32 c))
  (setf (aref *ac-index* c) (mod (+ (aref *ac-index* c) 1) ard-waves)
        (aref *ac-consumed* c) (wrap 32 (+ (aref *ac-consumed* c) 1)))
  nil)

(defun ard-prepare (k v)
  "the flush and the play state of voice V (an index) of slot K -> T when it has a buffer to play this frame"
  (declare (type u32 k v))
  (let ((n (aref *av-channels* v)) (ok t))
    (declare (type u32 n))
    (dotimes (ch n)
      (when (>= (aref *av-res* (+ (* v ard-chans) ch)) (aref *ard-nvoices* k)) (setq ok nil)))
    (when ok
      ;; the first frame since it was new: its channels start clean
      (when (/= (aref *av-fresh* v) 0)
        (dotimes (ch n) (ard-chan-clean (ard-chan k v ch)))
        (setf (aref *av-prev-volume* v) (aref *av-volume* v) (aref *av-fresh* v) 0))
      ;; a flush drops buffers from the wave buffer index on
      (when (/= (aref *av-flush* v) 0)
        (let ((w (aref *av-wave-index* v)))
          (declare (type u32 w))
          (dotimes (i (min (aref *av-flush* v) ard-waves))
            (setf (aref *aw-sent* (+ (* v ard-waves) w)) 1)
            (dotimes (ch n)
              (let ((c (ard-chan k v ch)))
                (declare (type u32 c))
                (when (= (aref *ac-index* c) w) (ard-next c))
                (setf (aref *ac-valid* (+ (* c ard-waves) w)) 0)))
            (setq w (mod (+ w 1) ard-waves))))
        (setf (aref *av-flush* v) 0))
      (case (aref *av-play* v)
        (0                                              ; started: its new buffers to its channels
         (dotimes (w ard-waves)
           (when (= (aref *aw-sent* (+ (* v ard-waves) w)) 0)
             (dotimes (ch n) (setf (aref *ac-valid* (+ (* (ard-chan k v ch) ard-waves) w)) 1))
             (setf (aref *aw-sent* (+ (* v ard-waves) w)) 1)))
         (let ((c (ard-chan k v 0)) (any nil))
           (declare (type u32 c))
           (dotimes (w ard-waves) (when (/= (aref *ac-valid* (+ (* c ard-waves) w)) 0) (setq any t)))
           (setq ok any)))
        (3                                              ; stopping: each buffer consumed, the channels again
         (dotimes (w ard-waves)
           (setf (aref *aw-sent* (+ (* v ard-waves) w)) 1)
           (dotimes (ch n)
             (let ((c (ard-chan k v ch)))
               (declare (type u32 c))
               (when (/= (aref *ac-valid* (+ (* c ard-waves) w)) 0) (ard-next c))
               (setf (aref *ac-valid* (+ (* c ard-waves) w)) 0))))
         (dotimes (ch n)
           (let ((c (ard-chan k v ch)))
             (declare (type u32 c))
             (setf (aref *ac-offset* c) 0 (aref *ac-played* c) 0 (aref *ac-fraction* c) 0
                   (aref *ac-adpcm-header* c) 0 (aref *ac-yn0* c) 0 (aref *ac-yn1* c) 0)
             (dotimes (j ard-history) (setf (aref *ac-history* (+ (* c ard-history) j)) 0))))
         (setf (aref *av-play* v) ard-stopped)
         (setq ok nil))
        (t (setq ok nil))))
    ok))

;;; ---- decode (ScarletNX's decode_pcm and decode_adpcm) -------------------------------------------------

(defmacro ard-w16 (a v) `(wmem-write 16 (ldb (byte +aspace-bits+ 0) ,a) ,v))

(defmacro ard-i64+ (a b) `(sext 64 (wrap 64 (+ ,a ,b))))
(defmacro ard-i64- (a b) `(sext 64 (wrap 64 (- ,a ,b))))
(defmacro ard-i64-neg (a) `(sext 64 (wrap 64 (- ,a))))

(defmacro ard-sat16-m (x)
  (let ((vx (gensym "X")) (vf (gensym "F")) (vd (gensym "D")))
    `(let ((,vx ,x))
       (declare (type single-float ,vx))
       (cond ((>= ,vx 32767.0) 32767)
             ((<= ,vx -32768.0) -32768)
             (t (let* ((,vf (floor ,vx)) (,vd (- ,vx (float ,vf 1.0))))
                  (declare (type s32 ,vf) (type single-float ,vd))
                  (cond ((> ,vd 0.5) (+ ,vf 1))
                        ((< ,vd 0.5) ,vf)
                        ((= (logand ,vf 1) 0) ,vf)
                        (t (+ ,vf 1)))))))))

(defmacro ard-sat32-m (x)
  (let ((vx (gensym "X")) (vf (gensym "F")) (vd (gensym "D")))
    `(let ((,vx ,x))
       (declare (type single-float ,vx))
       (cond ((>= ,vx 2147483520.0) 2147483647)
             ((<= ,vx -2147483648.0) -2147483648)
             (t (let* ((,vf (floor ,vx)) (,vd (- ,vx (float ,vf 1.0))))
                  (declare (type s64 ,vf) (type single-float ,vd))
                  (cond ((> ,vd 0.5) (ard-i64+ ,vf 1))
                        ((< ,vd 0.5) ,vf)
                        ((= (logand ,vf 1) 0) ,vf)
                        (t (ard-i64+ ,vf 1)))))))))

(defun ard-rint (x)
  "X to the nearest integer, a tie to the even one (lrintf in the default rounding)"
  (declare (type single-float x))
  (let* ((f (floor x)) (d (- x (float f 1.0))))
    (declare (type s64 f) (type single-float d))
    (cond ((> d 0.5) (ard-i64+ f 1)) ((< d 0.5) f) ((= (logand f 1) 0) f) (t (ard-i64+ f 1)))))

(defun ard-sat16 (x)
  "X as a 16-bit sample, rounded and saturated"
  (declare (type single-float x))
  (ard-sat16-m x))

(defun ard-sat32 (x)
  (declare (type single-float x))
  (ard-sat32-m x))

(defun ard-pcm (v x ch st en offset want at)
  "channel CH of voice V's samples of PCM16 or float from wave buffer X, from OFFSET past ST, before EN, WANT at
   most, into the decoded samples at AT -> how many"
  (declare (type u32 v x ch offset want at) (type s32 st en))
  (if (or (= (aref *aw-addr* x) 0) (= (aref *aw-size* x) 0) (>= st en))
      0
      (let* ((n (min want (wrap 32 (- (- en st) offset))))
             (f32 (= (aref *av-format* v) ard-pcmf32))
             (bytes (if f32 4 2))
             (chans (aref *av-channels* v))
             (first (wrap 64 (* (wrap 64 (sext 32 (wrap 32 (+ st offset)))) chans bytes))))
        (declare (type u32 n bytes chans) (type u64 first))
        (if (> (wrap 64 (+ first (* n chans bytes))) (aref *aw-size* x))
            0
            (let* ((src (wrap 64 (+ (aref *aw-addr* x) first)))
                   (nbytes (wrap 64 (* (the u64 n) chans bytes)))
                   (psp (if (<= nbytes #xFFFFFFFF) (ard-wmem-span src (wrap 32 nbytes)) 0))
                   (cur-pg #xFFFFFFFFFFFFFFFF)
                   (cur-sp 0)
                   (tmp *ard-temp*)
                   (i 0))
              (declare (type u64 src nbytes psp cur-pg cur-sp) (type u32 i))
              (macrolet ((pcm-r64 (off-expr)
                           `(let ((a (wrap 64 (+ src ,off-expr))))
                              (declare (type u64 a))
                              (if (/= psp 0)
                                  (span-read 64 (+ psp ,off-expr))
                                  (let ((poff (logand (wrap 32 a) 4095)))
                                    (declare (type u32 poff))
                                    (if (<= poff 4088)
                                        (let ((pg (ash a -12)))
                                          (declare (type u64 pg))
                                          (when (/= pg cur-pg)
                                            (setq cur-pg pg
                                                  cur-sp (ard-wmem-span (ash pg 12) 4096)))
                                          (if (/= cur-sp 0)
                                              (span-read 64 (+ cur-sp poff))
                                              (wr64 a)))
                                        (wr64 a)))))))
                (cond
                  ((and (not f32) (= chans 1))
                   (loop while (<= (+ i 4) n) do
                     (let ((w (pcm-r64 (ash (the u64 i) 1))))
                       (declare (type u64 w))
                       (setf (aref tmp (+ at i)) (sext 16 (ldb (byte 16 0) w))
                             (aref tmp (+ at i 1)) (sext 16 (ldb (byte 16 16) w))
                             (aref tmp (+ at i 2)) (sext 16 (ldb (byte 16 32) w))
                             (aref tmp (+ at i 3)) (sext 16 (ldb (byte 16 48) w))))
                     (setq i (+ i 4)))
                   (loop while (< i n) do
                     (setf (aref tmp (+ at i))
                           (sext 16 (if (/= psp 0)
                                        (span-read 16 (+ psp (ash (the u64 i) 1)))
                                        (ard-r16 (wrap 64 (+ src (ash i 1)))))))
                     (setq i (+ i 1))))
                  ((and (not f32) (= chans 2))
                   (let ((sh (if (= ch 0) 0 16)))
                     (declare (type u32 sh))
                     (loop while (<= (+ i 2) n) do
                       (let ((w (pcm-r64 (ash (the u64 i) 2))))
                         (declare (type u64 w))
                         (setf (aref tmp (+ at i)) (sext 16 (logand (ash w (- sh)) #xFFFF))
                               (aref tmp (+ at i 1)) (sext 16 (logand (ash w (- (+ sh 32))) #xFFFF))))
                       (setq i (+ i 2)))
                     (loop while (< i n) do
                       (let ((off (* (+ (* i 2) ch) 2)))
                         (declare (type u32 off))
                         (setf (aref tmp (+ at i))
                               (sext 16 (if (/= psp 0)
                                            (span-read 16 (+ psp off))
                                            (ard-r16 (wrap 64 (+ src off)))))))
                       (setq i (+ i 1)))))
                  ((and f32 (= chans 1))
                   (loop while (<= (+ i 2) n) do
                     (let ((w (pcm-r64 (ash (the u64 i) 2))))
                       (declare (type u64 w))
                       (setf (aref tmp (+ at i)) (ard-sat16-m (* (bits-f32 (ldb (byte 32 0) w)) 32767.0))
                             (aref tmp (+ at i 1)) (ard-sat16-m (* (bits-f32 (ldb (byte 32 32) w)) 32767.0))))
                     (setq i (+ i 2)))
                   (loop while (< i n) do
                     (let ((w32 (if (/= psp 0)
                                    (span-read 32 (+ psp (ash (the u64 i) 2)))
                                    (wr32 (wrap 64 (+ src (ash i 2)))))))
                       (declare (type u32 w32))
                       (setf (aref tmp (+ at i)) (ard-sat16-m (* (bits-f32 w32) 32767.0))))
                     (setq i (+ i 1))))
                  (t
                   (dotimes (j n)
                     (let ((off (* (+ (* j chans) ch) bytes)))
                       (declare (type u32 off))
                       (setf (aref tmp (+ at j))
                             (if f32
                                 (ard-sat16-m (* (bits-f32 (if (/= psp 0)
                                                               (span-read 32 (+ psp off))
                                                               (wr32 (wrap 64 (+ src off)))))
                                                 32767.0))
                                 (sext 16 (if (/= psp 0)
                                              (span-read 16 (+ psp off))
                                              (ard-r16 (wrap 64 (+ src off))))))))))))
              n)))))

(defun ard-adpcm (v c x st en offset want at)
  "voice V's samples of DSP-ADPCM from wave buffer X for voice channel C (its decoder's header and last two
   samples), from OFFSET past ST, before EN, WANT at most, into the decoded samples at AT -> how many. 8-byte
   frames: a header (scale, coefficient pair) and 14 four-bit codes, predicted from the last two samples with the
   voice's 8 coefficient pairs"
  (declare (type u32 v c x offset want at) (type s32 st en))
  (if (or (= (aref *aw-addr* x) 0) (= (aref *aw-size* x) 0) (< en st) (< (aref *av-data-size* v) 32)
          (= (aref *av-data* v) 0))
      0
      (let ((end (+ (mod en 14) (* 16 (floor en 14)) (if (= (mod en 14) 0) 1 3)))
            (start (wrap 32 (+ st offset))))
        (declare (type u32 end start))
        (if (or (< (aref *aw-size* x) (floor end 2)) (<= en start))
            0
            (let* ((left (min want (- en start))) (wi 0) (data (aref *aw-addr* x)) (size (aref *aw-size* x))
                   (vdata (aref *av-data* v))
                   (vsp (ard-wmem-span vdata 32))
                   (cur-pg #xFFFFFFFFFFFFFFFF)
                   (cur-sp 0)
                   (tmp *ard-temp*)
                   (coef *ard-adpcm-coef*)
                   (pos (+ (* (floor start 14) 16) (mod start 14) (if (= (mod start 14) 0) 0 2))) ; in codes, the headers too
                   (header (aref *ac-adpcm-header* c)) (yn0 (aref *ac-yn0* c)) (yn1 (aref *ac-yn1* c)))
              (declare (type u32 left wi pos header) (type u64 data size vdata vsp cur-pg cur-sp) (type s32 yn0 yn1))
              ;; Load all 16 signed 16-bit ADPCM coefficients once via four 64-bit span/wide reads.
              (dotimes (q 4)
                (let ((cw (if (/= vsp 0)
                              (span-read 64 (+ vsp (ash (the u64 q) 3)))
                              (wr64 (wrap 64 (+ vdata (ash q 3))))))
                      (base (ash q 2)))
                  (declare (type u64 cw) (type u32 base))
                  (setf (aref coef base) (sext 16 (ldb (byte 16 0) cw))
                        (aref coef (+ base 1)) (sext 16 (ldb (byte 16 16) cw))
                        (aref coef (+ base 2)) (sext 16 (ldb (byte 16 32) cw))
                        (aref coef (+ base 3)) (sext 16 (ldb (byte 16 48) cw)))))
              ;; Per-4KiB-page cached span reads hit 100% on :pt-sparse even for multi-MiB wave buffers.
              (macrolet ((adpcm-r64 (off-expr)
                           `(let* ((a (wrap 64 (+ data ,off-expr)))
                                   (poff (logand (wrap 32 a) 4095)))
                              (declare (type u64 a) (type u32 poff))
                              (if (<= poff 4088)
                                  (let ((pg (ash a -12)))
                                    (declare (type u64 pg))
                                    (when (/= pg cur-pg)
                                      (setq cur-pg pg
                                            cur-sp (ard-wmem-span (ash pg 12) 4096)))
                                    (if (/= cur-sp 0)
                                        (span-read 64 (+ cur-sp poff))
                                        (wr64 a)))
                                  (wr64 a))))
                         (adpcm-r8 (off-expr)
                           `(let* ((a (wrap 64 (+ data ,off-expr)))
                                   (poff (logand (wrap 32 a) 4095))
                                   (pg (ash a -12)))
                              (declare (type u64 a pg) (type u32 poff))
                              (when (/= pg cur-pg)
                                (setq cur-pg pg
                                      cur-sp (ard-wmem-span (ash pg 12) 4096)))
                              (if (/= cur-sp 0)
                                  (span-read 8 (+ cur-sp poff))
                                  (wr8 a)))))
                (loop
                  (unless (and (> left 0) (< (ash pos -1) size)) (return))
                  (let ((boff (ash pos -1)))
                    (declare (type u32 boff))
                    (if (and (= (logand pos 15) 0) (>= left 14) (<= (+ boff 8) size))
                        ;; Full aligned 8-byte ADPCM frame: 1 64-bit page-cached span read -> header + 14 nibbles.
                        (let* ((fw (adpcm-r64 boff))
                               (h (ldb (byte 8 0) fw))
                               (ci (ash (logand (ash h -4) 7) 1)))
                          (declare (type u64 fw) (type u32 h ci))
                          (setq header h)
                          (with-adpcm (dsp h ((aref coef ci) (aref coef (+ ci 1)))) (yn0 yn1)
                            (dotimes (k 7)
                              (let ((b (logand (ash fw (- (ash (+ k 1) 3))) #xFF))
                                    (dst (+ at wi (ash k 1))))
                                (declare (type u32 b dst))
                                (setf (aref tmp dst) (adpcm-next (ash b -4))
                                      (aref tmp (+ dst 1)) (adpcm-next b)))))
                          (setq pos (+ pos 16) wi (+ wi 14) left (- left 14)))
                        ;; Partial / unaligned leading or trailing frame.
                        (progn
                          (when (= (logand pos 15) 0)
                            (setq header (adpcm-r8 boff) pos (+ pos 2)))
                          (let ((n (min left (- 16 (logand pos 15)) (- (* 2 (min 8 (- size (ash pos -1)))) (logand pos 1))))
                                (ci (ash (logand (ash header -4) 7) 1)))
                            (declare (type u32 n ci))
                            (with-adpcm (dsp header ((aref coef ci) (aref coef (+ ci 1)))) (yn0 yn1)
                              (let ((j 0))
                                (declare (type u32 j))
                                (when (and (< j n) (logbitp 0 pos))
                                  (let ((b (adpcm-r8 (ash pos -1))))
                                    (declare (type u32 b))
                                    (setf (aref tmp (+ at wi)) (adpcm-next b)))
                                  (setq j 1))
                                (loop while (<= (+ j 2) n) do
                                  (let ((b (adpcm-r8 (ash (+ pos j) -1))))
                                    (declare (type u32 b))
                                    (setf (aref tmp (+ at wi j)) (adpcm-next (ash b -4))
                                          (aref tmp (+ at wi j 1)) (adpcm-next b)))
                                  (setq j (+ j 2)))
                                (when (< j n)
                                  (let ((b (adpcm-r8 (ash (+ pos j) -1))))
                                    (declare (type u32 b))
                                    (setf (aref tmp (+ at wi j)) (adpcm-next (ash b -4)))))))
                            (setq pos (+ pos n) wi (+ wi n) left (- left n))))))))
              (setf (aref *ac-adpcm-header* c) header (aref *ac-yn0* c) yn0 (aref *ac-yn1* c) yn1)
              wi)))))

;;; ---- the resampler (ScarletNX's make_lut and resample) -----------------------------------------------

;; the polyphase tables (Q15-quantized and pre-scaled to single-float), made when this file expands: 128 phases of 4 taps (default quality) or 8 (high
;; quality). Row p, tap k is sample n = 128 k + 127 - p of a windowed sinc of 128 * taps points. Each table is a
;; cutoff, a gain and a window, Hamming (0.54) or Kaiser (beta), fitted by ScarletNX to the console's tables as
;; Eden carries them
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ard-bessel-i0 (x)
    (let ((sum 1d0) (term 1d0))
      (loop for k from 1 below 64 while (> term (* 1d-17 sum))
            do (setq term (* term (/ (* (/ x 2) (/ x 2)) (* (float k 1d0) k))) sum (+ sum term)))
      sum))
  (defun ard-make-lut (taps cutoff gain hamming beta)
    (let ((n-all (* 128 taps)) (pi-d 3.14159265358979323846d0))
      (loop for p below 128
            append (loop for k below taps
                         collect (let* ((n (+ (* 128 k) (- 127 p)))
                                        (tt (/ (- n (/ (- n-all 1) 2d0)) 128d0))
                                        (x (* (* pi-d cutoff) tt))
                                        (u (- (/ (* 2d0 n) (- n-all 1)) 1d0))
                                        (w (if (> hamming 0)
                                               (- hamming (* (- 1 hamming) (cos (/ (* (* 2 pi-d) n) (- n-all 1)))))
                                               (/ (ard-bessel-i0 (* beta (sqrt (max 0d0 (- 1 (* u u))))))
                                                  (ard-bessel-i0 beta)))))
                                   (* (float (round (* (* (* gain cutoff) (if (= x 0) 1d0 (/ (sin x) x))) w)) 1.0)
                                      (/ 1.0 32768.0))))))))

(defmacro ard-define-luts ()
  `(progn
     (declaim (type (simple-array single-float (1536)) *ard-lut4*) (type (simple-array single-float (3072)) *ard-lut8*))
     ;; ratios over 1.3, up to 1 (the pass-through one), between
     (defparameter *ard-lut4*
       (make-array 1536 :element-type 'single-float
                        :initial-contents ',(append (ard-make-lut 4 0.499991d0 38852.97d0 0.54d0 0d0)
                                                    (ard-make-lut 4 0.999998d0 32640.38d0 0.54d0 0d0)
                                                    (ard-make-lut 4 0.752909d0 34914.86d0 0d0 7.02743d0))))
     ;; the cutoffs 0.5, 0.75 and 1 (up to 1) times 1024 / 1023
     (defparameter *ard-lut8*
       (make-array 3072 :element-type 'single-float
                        :initial-contents ',(append (ard-make-lut 8 (/ (* 0.5d0 1024) 1023) 32740.59d0 0d0 5.9d0)
                                                    (ard-make-lut 8 (/ (* 0.75d0 1024) 1023) 32787.99d0 0d0 5.9d0)
                                                    (ard-make-lut 8 (/ 1024d0 1023) 32735.86d0 0d0 5.9d0))))))
(ard-define-luts)

(defmacro ard-tap (table i) `(aref ,table ,i))

(defun ard-resample (out ratio c n quality)
  "N samples at OUT of the frame's buffers from the decoded samples, stepping RATIO (Q15) from voice channel C's
   fraction, which moves: 4 taps (a default quality), 8 (high quality, 1) or the nearest sample (low, 2). A ratio up
   to 1 takes the pass-through table"
  (declare (type u32 out c n quality) (type s64 ratio))
  (let ((ri 0) (f (aref *ac-fraction* c)) (buf *ard-buf*) (tmp *ard-temp*))
    (declare (type u32 ri) (type s64 f))
    (cond
      ((= quality 2)
       (dotimes (i n)
         (setf (aref buf (+ out i))
               (float (aref tmp (+ ri (if (>= f #x4000) 1 0))) 1.0))
         (setq f (+ f ratio) ri (+ ri (ash f -15)) f (logand f #x7FFF))))
      ((= quality 1)
       (let ((tb (cond ((<= ratio #x8000) 2048) ((< ratio 42598) 1024) (t 0)))
             (lut *ard-lut8*))
         (declare (type u32 tb))
         (dotimes (i n)
           (let ((kk (+ tb (logand (ash (ash f -8) 3) 1023)))
                 (acc 0.0))
             (declare (type u32 kk) (type single-float acc))
             (dotimes (j 8)
               (setq acc (+ acc (* (float (aref tmp (+ ri j)) 1.0) (ard-tap lut (+ kk j))))))
             (setf (aref buf (+ out i)) (float (floor acc) 1.0)))
           (setq f (+ f ratio) ri (+ ri (ash f -15)) f (logand f #x7FFF)))))
      (t
       (let ((tb (cond ((<= ratio #x8000) 512) ((< ratio 42598) 1024) (t 0)))
             (lut *ard-lut4*))
         (declare (type u32 tb))
         (dotimes (i n)
           (let ((kk (+ tb (logand (ash (ash f -8) 2) 511))))
             (declare (type u32 kk))
             (setf (aref buf (+ out i))
                   (float (floor (+ (+ (+ (* (float (aref tmp ri) 1.0) (ard-tap lut kk))
                                          (* (float (aref tmp (+ ri 1)) 1.0) (ard-tap lut (+ kk 1))))
                                       (* (float (aref tmp (+ ri 2)) 1.0) (ard-tap lut (+ kk 2))))
                                    (* (float (aref tmp (+ ri 3)) 1.0) (ard-tap lut (+ kk 3)))))
                          1.0)))
           (setq f (+ f ratio) ri (+ ri (ash f -15)) f (logand f #x7FFF))))))
    (setf (aref *ac-fraction* c) f))
  nil)

;;; ---- a voice in a frame (ScarletNX's voice_channel, end_wave, biquad and play_voice) ---------------------

(defun ard-end-wave (c x)
  "voice channel C past wave buffer X, which ended: consumed, its loops 0, and the played count 0 at a stream's end"
  (declare (type u32 c x))
  (setf (aref *ac-valid* (+ (* c ard-waves) (aref *ac-index* c))) 0 (aref *ac-loop-count* c) 0)
  (when (/= (aref *aw-ended* x) 0) (setf (aref *ac-played* c) 0))
  (ard-next c))

(defun ard-ratio (k v)
  "voice V's step through its samples for each sample of slot K's renderer, in Q15: its rate over the renderer's,
   times its pitch (a rate past 192 kHz or 0 is the renderer's, a pitch outside (0, 8] is 1)"
  (declare (type u32 k v))
  (let* ((p (aref *av-pitch* v)) (pitch (if (and (> p 0.0) (<= p 8.0)) p 1.0))
         (r (aref *av-rate* v)) (rate (if (and (/= r 0) (<= r 192000)) r (aref *ard-rate* k)))
         (ratio (truncate (* (* (/ (float rate 1.0) (float (aref *ard-rate* k) 1.0)) pitch) 32768.0))))
    (declare (type single-float p pitch) (type u32 r rate) (type s64 ratio))
    (if (<= ratio 0) #x8000 ratio)))

(defun ard-channel (k v ch out)
  "channel CH of voice V (an index) of slot K for a frame, into the frame's buffers at OUT: the samples that it
   reads from its wave buffers in ring order from the one it reads, decoded and resampled to the renderer's rate
   (ScarletNX's voice_channel, Eden's DecodeFromWaveBuffers)"
  (declare (type u32 k v ch out))
  (let* ((c (ard-chan k v ch))
         (n (aref *ard-frame* k))
         (taps (if (= (aref *av-quality* v) 1) 8 4))
         (ratio (ard-ratio k v))
         (need (ash (+ (aref *ac-fraction* c) (* n ratio)) -15))
         (pos taps)
         (read 0))
    (declare (type u32 c n taps pos read) (type s64 ratio need))
    (if (> (+ need taps) ard-temp)                    ; more than a frame can decode: silence, the state kept
        (dotimes (i n) (setf (aref *ard-buf* (+ out i)) 0.0))
        (progn
          (dotimes (j taps) (setf (aref *ard-temp* j) (aref *ac-history* (+ (* c ard-history) j))))
          (tagbody
           top
             (when (>= read need) (go done))
             (when (= (aref *ac-valid* (+ (* c ard-waves) (aref *ac-index* c))) 0) (go done)) ; starved
             (let* ((x (+ (* v ard-waves) (aref *ac-index* c)))
                    (format (aref *av-format* v)))
               (declare (type u32 x format))
               ;; an ADPCM buffer's context at its start: the header and the last two samples
               (when (and (= (aref *ac-offset* c) 0) (= format ard-adpcm) (/= (aref *aw-ctx* x) 0)
                          (>= (aref *aw-ctx-size* x) 6))
                 (setf (aref *ac-adpcm-header* c) (ard-r16 (aref *aw-ctx* x))
                       (aref *ac-yn0* c) (sext 16 (ard-r16 (+ (aref *aw-ctx* x) 2)))
                       (aref *ac-yn1* c) (sext 16 (ard-r16 (+ (aref *aw-ctx* x) 4)))))
               (let* ((looped (and (/= (aref *aw-loop* x) 0) (> (aref *ac-loop-count* c) 0)
                                   (< (aref *aw-loop-start* x) (aref *aw-loop-end* x))))
                      (st (if looped (aref *aw-loop-start* x) (aref *aw-start* x)))
                      (en (if looped (aref *aw-loop-end* x) (aref *aw-end* x)))
                      (want (- need read))
                      (got (cond ((or (= format ard-pcm16) (= format ard-pcmf32))
                                  (ard-pcm v x ch st en (aref *ac-offset* c) want pos))
                                 ((= format ard-adpcm) (ard-adpcm v c x st en (aref *ac-offset* c) want pos))
                                 (t (setq *ard-warn-bits* (logior *ard-warn-bits* 1)
                                          *ard-warn-fmt* format)
                                    0))))
                 (declare (type u32 want got) (type s32 st en))
                 (setf (aref *ac-played* c) (wrap 64 (+ (aref *ac-played* c) got))
                       (aref *ac-offset* c) (wrap 32 (+ (aref *ac-offset* c) got)))
                 (setq read (+ read got) pos (+ pos got))
                 (when (and (/= got 0) (< (aref *ac-offset* c) (wrap 32 (- en st)))) (go top))
                 (setf (aref *ac-offset* c) 0)
                 (if (/= (aref *aw-loop* x) 0)
                     (progn
                       (setf (aref *ac-loop-count* c) (sext 32 (+ (aref *ac-loop-count* c) 1)))
                       (when (and (>= (aref *aw-loop-count* x) 0)
                                  (or (> (aref *ac-loop-count* c) (aref *aw-loop-count* x)) (= got 0)))
                         (ard-end-wave c x))
                       (when (= got 0) (go done))
                       (when (logbitp 0 (aref *av-flags* v)) (setf (aref *ac-played* c) 0))) ; from the loop
                     (ard-end-wave c x))))
             (go top)
           done)
          ;; the samples the buffers did not give are 0; the resampler's last samples kept for the next frame
          (loop for j from pos below (+ taps need) do (setf (aref *ard-temp* j) 0))
          (ard-resample out ratio c n (aref *av-quality* v))
          (dotimes (j taps) (setf (aref *ac-history* (+ (* c ard-history) j)) (aref *ard-temp* (+ need j)))))))
  nil)

(defun ard-biquad (out n b0 b1 b2 a0 a1 b float-processing)
  "the N samples at OUT through a biquad of coefficients B0 B1 B2 A0 A1, with the state B: in doubles from revision
   7, else in Q14 rounded at bit 14 (Eden's BiquadFilterCommand)"
  (declare (type u32 out n b float-processing) (type single-float b0 b1 b2 a0 a1))
  (progn
    (if (= float-processing 1)
        (let ((db0 (float b0 1d0)) (db1 (float b1 1d0)) (db2 (float b2 1d0)) (da0 (float a0 1d0))
              (da1 (float a1 1d0)))
          (declare (type double-float db0 db1 db2 da0 da1))
          (dotimes (i n)
            (let* ((in (float (aref *ard-buf* (+ out i)) 1d0))
                   (y (+ (+ (+ (+ (* in db0) (* (aref *ac-bq-x1* b) db1)) (* (aref *ac-bq-x2* b) db2))
                            (* (aref *ac-bq-y1* b) da0))
                         (* (aref *ac-bq-y2* b) da1))))
              (declare (type double-float in y))
              (setf (aref *ard-buf* (+ out i))
                    (float (truncate (cond ((>= y 2147483647d0) 2147483647d0) ((<= y -2147483648d0) -2147483648d0)
                                           (t y)))
                           1.0)
                    (aref *ac-bq-x2* b) (aref *ac-bq-x1* b) (aref *ac-bq-x1* b) in
                    (aref *ac-bq-y2* b) (aref *ac-bq-y1* b) (aref *ac-bq-y1* b) y))))
        (let ((qb0 (truncate (* b0 16384.0))) (qb1 (truncate (* b1 16384.0))) (qb2 (truncate (* b2 16384.0)))
              (qa0 (truncate (* a0 16384.0))) (qa1 (truncate (* a1 16384.0))))
          (declare (type s64 qb0 qb1 qb2 qa0 qa1))
          (dotimes (i n)
            (let* ((in (ard-sat32 (aref *ard-buf* (+ out i))))
                   (acc (sext 64 (+ (* in qb0) (aref *ac-bq-s0* b))))
                   (y (max -2147483648 (min 2147483647 (ash (+ acc 8192) -14)))))
              (declare (type s64 in acc y))
              (setf (aref *ard-buf* (+ out i)) (float y 1.0)
                    (aref *ac-bq-s0* b) (sext 64 (+ (aref *ac-bq-s1* b) (* qb1 in) (* qa0 y)))
                    (aref *ac-bq-s1* b) (sext 64 (+ (* qb2 in) (* qa1 y)))))))))
  nil)

(defun ard-mix (k id) (declare (type u32 k id)) (+ (* k ard-mixes) id))

(defun ard-split-dest (k sp i)
  "destination I of splitter SP of slot K -> its index in the pool, or -1 past the last"
  (declare (type u32 k sp i))
  (if (or (>= sp (aref *ard-nsplit* k)) (>= i (aref *asp-count* (+ (aref *ard-sbase* k) sp))))
      -1
      (let ((d (aref *asp-head* (+ (aref *ard-sbase* k) sp))))
        (declare (type s32 d))
        (dotimes (j i) (when (>= d 0) (setq d (aref *ad-next* (+ (aref *ard-dbase* k) d)))))
        (if (>= d 0) (+ (aref *ard-dbase* k) d) -1))))

(defmacro ard-each-dest ((d j k sp start step) &body body)
  "BODY for each destination D (in the pool) of splitter SP of slot K, J its number from START by STEP"
  `(let* ((,j ,start) (,d (ard-split-dest ,k ,sp ,j)))
     (declare (type u32 ,j) (type s32 ,d))
     (loop while (>= ,d 0)
           do (progn ,@body)
              (setq ,j (+ ,j ,step) ,d (ard-split-dest ,k ,sp ,j)))))

(defun ard-dest-mix (k d)
  "the mix that destination D (in the pool) sends to -> its index, or -1 when D is not in use or that mix is not
   mixed this frame"
  (declare (type u32 k) (type s32 d))
  (if (or (< d 0) (= (aref *ad-in-use* d) 0) (>= (aref *ad-mix* d) (aref *ard-nmix* k)))
      -1
      (let ((m (ard-mix k (aref *ad-mix* d))))
        (declare (type u32 m))
        (if (>= (aref *am-distance* m) 0) m -1))))

(defun ard-splitters-on (k)
  "the renderer opened splitters, and the revision has them (2)"
  (declare (type u32 k))
  (and (/= (aref *ard-nsplit* k) 0) (>= (ard-rev-number (aref *ard-rev* k)) 2)))

(defun ard-dest-filter (k d src)
  "the frame at SRC through splitter destination D's enabled biquads (REV12+), in the destination scratch buffer so
   SRC is not mutated -> the buffer offset to send from (SRC itself when neither biquad is on)"
  (declare (type u32 k d src))
  (if (and (= (aref *ad-bq-on* (* d 2)) 0) (= (aref *ad-bq-on* (+ (* d 2) 1)) 0))
      (progn
        (setf (aref *ad-bq-was-on* (* d 2)) 0 (aref *ad-bq-was-on* (+ (* d 2) 1)) 0)
        src)
      (let* ((n (aref *ard-frame* k))
             (dtmp (* (+ (aref *ard-buffers* k) ard-chans) n)))
        (declare (type u32 n dtmp))
        (dotimes (i n) (setf (aref *ard-buf* (+ dtmp i)) (aref *ard-buf* (+ src i))))
        (dotimes (f 2)
          (if (/= (aref *ad-bq-on* (+ (* d 2) f)) 0)
              (let ((b (+ ard-dest-bq (* d 2) f)))
                (declare (type u32 b))
                (when (= (aref *ad-bq-was-on* (+ (* d 2) f)) 0)
                  (setf (aref *ac-bq-x1* b) 0d0 (aref *ac-bq-x2* b) 0d0 (aref *ac-bq-y1* b) 0d0
                        (aref *ac-bq-y2* b) 0d0 (aref *ac-bq-s0* b) 0 (aref *ac-bq-s1* b) 0))
                (ard-biquad dtmp n (aref *ad-bq-b* (+ (* d 6) (* f 3))) (aref *ad-bq-b* (+ (* d 6) (* f 3) 1))
                            (aref *ad-bq-b* (+ (* d 6) (* f 3) 2)) (aref *ad-bq-a* (+ (* d 4) (* f 2)))
                            (aref *ad-bq-a* (+ (* d 4) (* f 2) 1)) b 1)
                (setf (aref *ad-bq-was-on* (+ (* d 2) f)) 1))
              (setf (aref *ad-bq-was-on* (+ (* d 2) f)) 0)))
        dtmp)))

(defun ard-send (k m tmp prev vol prev-tab)
  "the voice channel's frame at TMP into mix M's buffers, each send ramped from its last frame's volume to its new
   one: those at PREV and VOL of the channels' tables (PREV-TAB 0) or the destinations' (1)"
  (declare (type u32 k m tmp prev vol prev-tab))
  (let ((n (aref *ard-frame* k)) (abuf *ard-buf*) (bnz *ard-buf-nz*) (moff (aref *am-offset* m)))
    (declare (type u32 n moff))
    (dotimes (j (aref *am-buffers* m))
      (let* ((g (if (= prev-tab 0) (aref *ac-prev-mix* (+ prev j)) (aref *ad-prev* (+ prev j))))
             (to (if (= prev-tab 0) (aref *ac-mix* (+ vol j)) (aref *ad-vol* (+ vol j))))
             (dg (/ (- to g) (float n 1.0)))
             (dst-b (+ moff j))
             (dst (* dst-b n)))
        (declare (type single-float g to dg) (type u32 dst-b dst))
        (unless (and (= g 0.0) (= dg 0.0))
          (setf (aref bnz dst-b) 1)
          (if (= dg 0.0)
              (dotimes (i n)
                (setf (aref abuf (+ dst i)) (+ (aref abuf (+ dst i)) (* (aref abuf (+ tmp i)) g))))
              (dotimes (i n)
                (setf (aref abuf (+ dst i))
                      (+ (aref abuf (+ dst i)) (* (aref abuf (+ tmp i)) (+ g (* dg (float i 1.0))))))))))))
  nil)

(defun ard-play (k v)
  "voice V (an index) of slot K for a frame: each channel decoded, through its biquads and the volume's ramp, and
   sent to its mix or through its splitter (Eden's GenerateVoiceCommand)"
  (declare (type u32 k v))
  (let* ((n (aref *ard-frame* k))
         (mid (aref *av-mix* v))
         (m (if (< mid (aref *ard-nmix* k)) (ard-mix k mid) ard-unused-mix))
         (split (and (= mid ard-unused-mix) (< (aref *av-splitter* v) (aref *ard-nsplit* k)) (ard-splitters-on k)))
         (sent nil))
    (declare (type u32 n mid m))
    (dotimes (ch (aref *av-channels* v))
      (let ((tmp (* (+ (aref *ard-buffers* k) ch) n)))
        (declare (type u32 tmp))
        (ard-channel k v ch tmp)
        (when (or split (and (/= m ard-unused-mix) (>= (aref *am-distance* m) 0)))
          (let ((c (ard-chan k v ch)))
            (declare (type u32 c))
            (setq sent t)
            (dotimes (f 2)
              (when (/= (aref *av-bq-on* (+ (* v 2) f)) 0)
                (let ((b (+ (* c 2) f)))
                  (declare (type u32 b))
                  (when (= (aref *av-bq-was-on* (+ (* v 2) f)) 0)
                    (setf (aref *ac-bq-x1* b) 0d0 (aref *ac-bq-x2* b) 0d0 (aref *ac-bq-y1* b) 0d0
                          (aref *ac-bq-y2* b) 0d0 (aref *ac-bq-s0* b) 0 (aref *ac-bq-s1* b) 0))
                  (ard-biquad tmp n (aref *av-bq-b* (+ (* v 6) (* f 3))) (aref *av-bq-b* (+ (* v 6) (* f 3) 1))
                              (aref *av-bq-b* (+ (* v 6) (* f 3) 2)) (aref *av-bq-a* (+ (* v 4) (* f 2)))
                              (aref *av-bq-a* (+ (* v 4) (* f 2) 1)) b
                              (if (>= (ard-rev-number (aref *ard-rev* k)) 7) 1 0)))))
            (let* ((vol (aref *av-prev-volume* v))
                   (dv (/ (- (aref *av-volume* v) vol) (float n 1.0)))
                   (abuf *ard-buf*))
              (declare (type single-float vol dv))
              (cond ((and (= dv 0.0) (= vol 1.0)) nil)
                    ((and (= dv 0.0) (= vol 0.0))
                     (dotimes (i n) (setf (aref abuf (+ tmp i)) 0.0)))
                    ((= dv 0.0)
                     (dotimes (i n) (setf (aref abuf (+ tmp i)) (* (aref abuf (+ tmp i)) vol))))
                    (t
                     (dotimes (i n)
                       (setf (aref abuf (+ tmp i)) (* (aref abuf (+ tmp i)) (+ vol (* dv (float i 1.0)))))))))
            (if split
                (ard-each-dest (d j k (aref *av-splitter* v) ch (aref *av-channels* v))
                  (let ((dm (ard-dest-mix k d)))
                    (declare (type s32 dm))
                    (when (>= dm 0)
                      (let ((dsrc (ard-dest-filter k d tmp)))
                        (declare (type u32 dsrc))
                        (ard-send k dm dsrc (* d ard-outs) (* d ard-outs) 1)
                        (setf (aref *ad-need* d) 1)))))
                (progn
                  (ard-send k m tmp (* c ard-outs) (* c ard-outs) 0)
                  (dotimes (j ard-outs)
                    (setf (aref *ac-prev-mix* (+ (* c ard-outs) j)) (aref *ac-mix* (+ (* c ard-outs) j))))))))))
    (when sent
      (dotimes (f 2) (setf (aref *av-bq-was-on* (+ (* v 2) f)) (aref *av-bq-on* (+ (* v 2) f)))))
    (setf (aref *av-prev-volume* v) (aref *av-volume* v)))
  nil)

;;; ---- the effects in a frame (ScarletNX's effect_*, from Eden's renderer/command/effect) ---------------------
;; the reverbs stay by hand: two positions a line, registers rounded to a float and back between the stages, another
;; path at six channels. It is this service's program, not a circuit that DEFVOICE's network words say

(defun ard-effect-said (type)
  "an effect of TYPE that is not rendered: said one time, its buffers stay as they are"
  (declare (type u32 type))
  (setq *ard-warn-bits* (logior *ard-warn-bits* 2)
        *ard-warn-eff* type)
  nil)

(declaim (inline ard-wmem-span ard-buf-zero-p))
(defun ard-wmem-span (addr nbytes)
  "Host span address for NBYTES of guest wide memory at ADDR, or 0 if unmapped/split/out-of-range."
  (declare (type u64 addr) (type u32 nbytes))
  (if (= nbytes 0)
      0
      (let ((ea (ldb (byte +aspace-bits+ 0) addr)))
        (declare (type u64 ea))
        (if (> nbytes (- (ash 1 +aspace-bits+) ea)) 0 (host-wmem-span ea nbytes)))))

(defun ard-buf-zero-p (base n)
  "T when all N samples of *ard-buf* starting at BASE are identically 0.0."
  (declare (type u32 base n))
  (let ((abuf *ard-buf*) (z t))
    (dotimes (i n)
      (when (/= (aref abuf (+ base i)) 0.0)
        (setq z nil)
        (return)))
    z))

(defun ard-aux-ring (info count-max buf n place advance write)
  "N samples of the frame's buffers from BUF into (WRITE 1) or out of (0) the aux ring at INFO of COUNT-MAX samples.
   Its DSP's offsets are at info + 0x40 (read 0, write 4, lost 8, total 0xC), its 32-bit samples from info + 0x80.
   The samples go at the offset + PLACE, and ADVANCE moves the offset (Eden's WriteAuxBufferDsp and
   ReadAuxBufferDsp) -> N, or 0 when the ring does not take them"
  (declare (type u64 info) (type u32 count-max buf n place advance write))
  (let ((r 0))
    (declare (type u32 r))
    (when (and (/= info 0) (/= count-max 0) (<= n count-max))
      (let* ((off (+ info #x40 (if (= write 1) 4 0))) (ring (+ info #x80)) (at (wrap 32 (+ (wr32 off) place))))
        (declare (type u64 off ring) (type u32 at))
        (when (<= at count-max)
          (let ((left n) (k 0) (abuf *ard-buf*))
            (declare (type u32 left k))
            (loop while (> left 0) do
              (let* ((base (+ ring (* (the u64 at) 4)))
                     (pmax (if (= (logand (wrap 32 base) 3) 0)
                               (ash (- 4096 (logand (wrap 32 base) 4095)) -2)
                               left))
                     (run (min (- count-max at) left pmax))
                     (sp (if (<= run #x3FFFFFFF) (ard-wmem-span base (ash run 2)) 0)))
                (declare (type u32 pmax run) (type u64 base sp))
                (if (/= sp 0)
                    (if (= write 1)
                        (dotimes (i run)
                          (span-write 32 (+ sp (ash (the u64 i) 2)) (wrap 32 (ard-sat32-m (aref abuf (+ buf k)))))
                          (setq k (+ k 1)))
                        (dotimes (i run)
                          (setf (aref abuf (+ buf k)) (float (sext 32 (span-read 32 (+ sp (ash (the u64 i) 2)))) 1.0))
                          (setq k (+ k 1))))
                    (if (= write 1)
                        (dotimes (i run)
                          (ww32 (+ base (* (the u64 i) 4)) (wrap 32 (ard-sat32-m (aref abuf (+ buf k)))))
                          (setq k (+ k 1)))
                        (dotimes (i run)
                          (setf (aref abuf (+ buf k)) (float (sext 32 (wr32 (+ base (* (the u64 i) 4)))) 1.0))
                          (setq k (+ k 1)))))
                (setq at (mod (+ at run) count-max) left (- left run))))
          (when (/= advance 0) (ww32 off (mod (wrap 32 (+ (wr32 off) advance)) count-max)))
          (setq r n)))))
    r))

(defun ard-aux (k m e)
  "aux effect E on mix M of slot K: inputs 0, outputs 0x18, channels 0x30, ring samples 0x38, send info 0x40, return
   info 0x50. Each input goes to the send ring and each output comes from the return ring, 0 when that ring has no
   frame. Switched off, the DSP's offsets of both rings go to 0 and each input is copied to its output"
  (declare (type u32 k m e))
  (let ((count (min ard-outs (ard-fx32 e #x30))) (count-max (ard-fx32 e #x38)) (n (aref *ard-frame* k))
        (send (ard-fx64 e #x40)) (ret (ard-fx64 e #x50)))
    (declare (type u32 count count-max n) (type u64 send ret))
    (when (and (/= send 0) (/= ret 0))
      (if (= (aref *ae-on* e) 0)
          (progn
            (dotimes (j 4) (ww32 (+ send #x40 (* j 4)) 0))
            (dotimes (j 4) (ww32 (+ ret #x40 (* j 4)) 0))
            (dotimes (ch count)
              (let ((in (ard-mixbuf m (ard-fx e ch))) (out (ard-mixbuf m (ard-fx e (+ #x18 ch)))))
                (declare (type s32 in out))
                (when (and (>= in 0) (>= out 0) (/= in out))
                  (dotimes (i n) (setf (aref *ard-buf* (+ (* out n) i)) (aref *ard-buf* (+ (* in n) i))))))))
          (dotimes (ch count)
            (let ((in (ard-mixbuf m (ard-fx e ch))) (out (ard-mixbuf m (ard-fx e (+ #x18 ch))))
                  (advance (if (= (+ ch 1) count) (* count n) 0)))
              (declare (type s32 in out) (type u32 advance))
              (when (>= in 0) (ard-aux-ring send count-max (* in n) n (* ch n) advance 1))
              (when (and (>= out 0) (/= (ard-aux-ring ret count-max (* out n) n (* ch n) advance 0) n))
                (dotimes (i n) (setf (aref *ard-buf* (+ (* out n) i)) 0.0))))))))
  nil)

(defun ard-capture-write (info count-max buf n place update)
  "the frame's buffer BUF (-1: none) at PLACE past the write offset of the capture ring at INFO. With UPDATE, the
   DSP's write offset moves by it, and its total and lost count grow, each held back so that it does not pass the
   CPU's (at info) by a whole ring (Eden's CaptureCommand)"
  (declare (type u64 info) (type u32 count-max n place update) (type s32 buf))
  (when (and (/= count-max 0) (<= n count-max))
    (let ((dsp (+ info #x40)))
      (declare (type u64 dsp))
      (when (<= (wrap 32 (+ (wr32 (+ dsp 4)) place)) count-max)
        (when (>= buf 0) (ard-aux-ring info count-max (* buf n) n place 0 1))
        (when (/= update 0)
          (let ((diff (wrap 32 (- (wr32 (+ dsp #xC)) (wr32 (+ info #xC))))))
            (declare (type u32 diff))
            (when (>= diff count-max)
              (let ((lost (wrap 32 (+ (wr32 (+ dsp 8)) update))))
                (declare (type u32 lost))
                (when (< (wrap 32 (- lost (wr32 (+ info 8)))) (wrap 32 (- (wr32 (+ dsp 8)) (wr32 (+ info 8)))))
                  (setq lost (wrap 32 (- (wr32 (+ info 8)) 1))))
                (ww32 (+ dsp 8) lost)))
            (ww32 (+ dsp 4) (mod (wrap 32 (+ (wr32 (+ dsp 4)) update count-max)) count-max))
            (let ((total (wrap 32 (+ (wr32 (+ dsp #xC)) update))))
              (declare (type u32 total))
              (when (< (wrap 32 (- total (wr32 (+ info #xC)))) diff) (setq total (wrap 32 (- (wr32 (+ info #xC)) 1))))
              (ww32 (+ dsp #xC) total)))))))
  nil)

(defun ard-capture (k m e)
  "capture effect E on mix M of slot K, an aux send with no return (Eden's CaptureInfo): inputs 0, channels 0x30,
   ring samples 0x38, info 0x40. Switched off, the DSP's read and write offsets and its total go to 0"
  (declare (type u32 k m e))
  (let ((count (min ard-outs (ard-fx32 e #x30))) (count-max (ard-fx32 e #x38)) (n (aref *ard-frame* k))
        (info (ard-fx64 e #x40)))
    (declare (type u32 count count-max n) (type u64 info))
    (when (/= info 0)
      (if (= (aref *ae-on* e) 0)
          (progn (ww32 (+ info #x40) 0) (ww32 (+ info #x44) 0) (ww32 (+ info #x4C) 0))
          (dotimes (ch count)
            (ard-capture-write info count-max (ard-mixbuf m (ard-fx e ch)) n (* ch n)
                               (if (= (+ ch 1) count) (* count n) 0))))))
  nil)

(defun ard-fx-mixer (k m e)
  "buffer mixer E on mix M of slot K: inputs 0, outputs 0x18, volumes 0x30, count 0x90. Each input is added to its
   output at its volume"
  (declare (type u32 k m e))
  (let ((n (aref *ard-frame* k)))
    (declare (type u32 n))
    (when (/= (aref *ae-on* e) 0)
      (dotimes (i (min ard-outs (ard-fx32 e #x90)))
        (let ((vol (bits-f32 (ard-fx32 e (+ #x30 (* i 4))))) (in (ard-mixbuf m (ard-fx e i)))
              (out (ard-mixbuf m (ard-fx e (+ #x18 i)))))
          (declare (type single-float vol) (type s32 in out))
          (when (and (>= in 0) (>= out 0) (/= vol 0.0))
            (dotimes (j n)
              (setf (aref *ard-buf* (+ (* out n) j))
                    (+ (aref *ard-buf* (+ (* out n) j)) (* (aref *ard-buf* (+ (* in n) j)) vol)))))))))
  nil)

(defun ard-q14 (v)
  "a float coefficient in Q14, clamped and truncated (Eden's ToQ14Clamped)"
  (declare (type single-float v))
  (let ((x (* v 16384.0)))
    (declare (type single-float x))
    (truncate (cond ((>= x 32767.0) 32767.0) ((<= x -32768.0) -32768.0) (t x)))))

(defun ard-biquad-state-at (k)
  "where a biquad filter effect keeps its parameter state in slot K's revision"
  (declare (type u32 k))
  (if (>= (ard-rev-number (aref *ard-rev* k)) 9) #x25 #x17))

(defun ard-fx-biquad (k m e)
  "biquad filter effect E on mix M of slot K (Eden's BiquadFilterInfo): inputs 0, outputs 6, from revision 9 float
   coefficients b at 0x10 and a at 0x1C taken to Q14, channels 0x24 and the state 0x25; before, Q14 coefficients b
   at 0xC and a at 0x12, channels 0x16 and the state 0x17. Each input is copied to its output, filtered there when
   the effect is on. An initialized state starts the filter again, and before revision 6 an updating one does too"
  (declare (type u32 k m e))
  (let* ((revn (ard-rev-number (aref *ard-rev* k))) (v2 (>= revn 9)) (n (aref *ard-frame* k))
         (channels (sext 8 (ard-fx e (if v2 #x24 #x16)))) (state (ard-fx e (ard-biquad-state-at k))))
    (declare (type u32 revn n state) (type s32 channels))
    (macrolet ((coef (o1 o2)
                 `(/ (float (if v2 (ard-q14 (bits-f32 (ard-fx32 e ,o1))) (sext 16 (ard-fx16 e ,o2))) 1.0) 16384.0)))
      (let ((b0 (coef #x10 #xC)) (b1 (coef #x14 #xE)) (b2 (coef #x18 #x10)) (a0 (coef #x1C #x12))
            (a1 (coef #x20 #x14))
            (clear (or (= state ard-param-initialized) (and (= state ard-param-updating) (< revn 6)))))
        (declare (type single-float b0 b1 b2 a0 a1))
        (when (and (> channels 0) (<= state ard-param-updated))
          (dotimes (ch (min channels ard-chans))
            (let ((in (ard-mixbuf m (ard-fx e ch))) (out (ard-mixbuf m (ard-fx e (+ 6 ch))))
                  (b (+ ard-fx-bq (* e ard-chans) ch)))
              (declare (type s32 in out) (type u32 b))
              (when (and (>= in 0) (>= out 0))
                (when (/= in out)
                  (dotimes (i n) (setf (aref *ard-buf* (+ (* out n) i)) (aref *ard-buf* (+ (* in n) i)))))
                (when (/= (aref *ae-on* e) 0)
                  (when clear
                    (setf (aref *ac-bq-x1* b) 0d0 (aref *ac-bq-x2* b) 0d0 (aref *ac-bq-y1* b) 0d0
                          (aref *ac-bq-y2* b) 0d0 (aref *ac-bq-s0* b) 0 (aref *ac-bq-s1* b) 0))
                  (ard-biquad (* out n) n b0 b1 b2 a0 a1 b (if (>= revn 7) 1 0))))))))))
  nil)

(defun ard-line-pool (type)
  "the pool of the lines of an effect of TYPE: 0 the light limiters' samples, 1 the delays' and the reverbs', 2 none"
  (declare (type u32 type))
  (cond ((= type ard-fx-limiter) 0)
        ((or (= type ard-fx-delay) (= type ard-fx-reverb) (= type ard-fx-i3dl2)) 1)
        (t 2)))

(defun ard-line-at (pool n)
  "the first index of N free samples in POOL -> it, or the pool's size when they do not fit. The lines held are
   those of the effects of the open renderers"
  (declare (type u32 pool n))
  (let* ((cap (if (= pool 0) ard-look-max ard-lines-max)) (at cap) (all (* ard-slots ard-effects)))
    (declare (type u32 cap at all))
    (macrolet ((held (x) `(and (/= (aref *ae-line-n* ,x) 0) (/= (aref *ard-on* (floor ,x ard-effects)) 0)
                               (= (ard-line-pool (aref *ae-type* ,x)) pool))))
      (dotimes (j (+ all 1))                       ; the candidates: 0, and the end of each line held
        (when (or (= j all) (held j))
          (let ((c (if (= j all) 0 (+ (aref *ae-line* j) (aref *ae-line-n* j)))) (free t))
            (declare (type u32 c))
            (when (> (+ c n) cap) (setq free nil))
            (dotimes (o all)
              (when (and free (held o))
                (let ((b (aref *ae-line* o)) (len (aref *ae-line-n* o)))
                  (declare (type u32 b len))
                  (when (and (< c (+ b len)) (< b (+ c n))) (setq free nil)))))
            (when (and free (< c at)) (setq at c))))))
    at))

(declaim (inline ard-recip-estimate))
(defun ard-recip-estimate (a)
  "Eden's reciprocal estimate: A in 1/512ths rounded down, its reciprocal from the middle of that step in 1/256ths"
  (declare (type double-float a))
  (let* ((q (truncate (* a 512d0))) (r (/ 1d0 (/ (+ (float q 1d0) 0.5d0) 512d0))))
    (declare (type s64 q) (type double-float r))
    (/ (float (truncate (+ (* 256d0 r) 0.5d0)) 1d0) 256d0)))

(defun ard-fx-limiter (k m e)
  "light limiter E on mix M of slot K (Eden's LightLimiterCommand): inputs 0, outputs 6, channels 0xE, attack 0x24,
   release 0x28, threshold 0x2C, input gain 0x30, output gain 0x34, look-ahead 0x38 and its maximum 0x3C, mode 0x43.
   A detector averages |x| with the attack or the release coefficient, a gain follows threshold over the detector
   while it is above the threshold, applied to the samples delayed by the look-ahead. Mode 1 takes the detector's
   reciprocal estimate, another mode an exact reciprocal. New, or with another maximum, its lines start again"
  (declare (type u32 k m e))
  (let* ((channels (min ard-chans (ard-fx16 e #xE))) (n (aref *ard-frame* k))
         (la-max (max 1 (min 4800 (sext 32 (ard-fx32 e #x3C)))))
         (la-min (min la-max (max 1 (sext 32 (ard-fx32 e #x38))))))
    (declare (type u32 channels n) (type s32 la-max la-min))
    (when (or (/= (aref *ae-fresh* e) 0) (/= (aref *ae-each* e) la-max))
      (setf (aref *ae-line-n* e) 0 (aref *ae-each* e) 0)
      (let ((at (ard-line-at 0 (* la-max ard-chans))))
        (declare (type u32 at))
        (if (= at ard-look-max)
            (setq *ard-warn-bits* (logior *ard-warn-bits* 4)
                  *ard-warn-la* la-max)
            (progn
              (dotimes (j (* la-max ard-chans)) (setf (aref *ard-look* (+ at j)) 0.0))
              (setf (aref *ae-line* e) at (aref *ae-line-n* e) (* la-max ard-chans) (aref *ae-each* e) la-max))))
      (dotimes (c ard-chans)
        (setf (aref *ae-avg* (+ (* e ard-chans) c)) 0.0 (aref *ae-gain* (+ (* e ard-chans) c)) 1.0
              (aref *ae-look-pos* (+ (* e ard-chans) c)) 0
              (aref *ae-look-tail* (+ (* e ard-chans) c)) 0)))
    (setf (aref *ae-fresh* e) 0)
    (let ((attack (bits-f32 (ard-fx32 e #x24))) (release (bits-f32 (ard-fx32 e #x28)))
          (threshold (bits-f32 (ard-fx32 e #x2C))) (in-gain (bits-f32 (ard-fx32 e #x30)))
          (out-gain (bits-f32 (ard-fx32 e #x34))) (mode1 (= (ard-fx e #x43) 1))
          (abuf *ard-buf*) (alook *ard-look*))
      (declare (type single-float attack release threshold in-gain out-gain))
      (dotimes (ch channels)
        (let ((in (ard-mixbuf m (ard-fx e ch))) (out (ard-mixbuf m (ard-fx e (+ 6 ch)))) (x (+ (* e ard-chans) ch)))
          (declare (type s32 in out) (type u32 x))
          (when (and (>= in 0) (>= out 0))
            (if (or (= (aref *ae-on* e) 0) (= (aref *ae-each* e) 0))
                (when (/= in out)
                  (dotimes (i n) (setf (aref abuf (+ (* out n) i)) (aref abuf (+ (* in n) i)))))
                (let ((look (+ (aref *ae-line* e) (* ch (aref *ae-each* e))))
                      (in-base (* in n))
                      (out-base (* out n))
                      (in-scale (* in-gain (/ 1.0 32768.0)))
                      (out-scale (* out-gain 32768.0))
                      (avg (aref *ae-avg* x))
                      (gain (aref *ae-gain* x))
                      (lp (aref *ae-look-pos* x))
                      (tail (aref *ae-look-tail* x))
                      (any-in 0))
                  (declare (type u32 look in-base out-base tail any-in)
                           (type s32 lp)
                           (type single-float in-scale out-scale avg gain))
                  (dotimes (i n)
                    (when (/= (aref abuf (+ in-base i)) 0.0)
                      (setq any-in 1)
                      (return)))
                  (cond
                    ;; Silent drained channel fast path: input is 0, look-ahead drained, envelope/gain idle.
                    ((and (= any-in 0) (= tail 0) (= avg 0.0) (= gain 1.0)
                          (>= threshold 0.0) (= (* 0.0 in-scale) 0.0) (= (* 0.0 out-scale) 0.0))
                     (setq lp (mod (+ lp (the s32 n)) la-min))
                     (when (/= in out)
                       (dotimes (i n) (setf (aref abuf (+ out-base i)) 0.0))))
                    ;; Silent input draining look-ahead while envelope & gain are already idle.
                    ((and (= any-in 0) (= avg 0.0) (= gain 1.0)
                          (>= threshold 0.0) (= (* 0.0 in-scale) 0.0))
                     (dotimes (i n)
                       (let ((delayed (aref alook (+ look lp))))
                         (declare (type single-float delayed))
                         (setf (aref alook (+ look lp)) 0.0
                               (aref abuf (+ out-base i)) (* delayed out-scale))
                         (setq lp (+ lp 1))
                         (when (>= lp la-min) (setq lp 0)))))
                    (mode1
                     (dotimes (i n)
                       (let* ((s (* (aref abuf (+ in-base i)) in-scale)) (as (abs s))
                              (delayed (aref alook (+ look lp))))
                         (declare (type single-float s as delayed))
                         (setq avg (+ avg (* (- as avg) (if (> as avg) attack release))))
                         (if (and (<= avg threshold) (= gain 1.0))
                             (setf (aref alook (+ look lp)) s
                                   (aref abuf (+ out-base i)) (* delayed out-scale))
                             (let ((att (if (> avg threshold)
                                            (* threshold (float (ard-recip-estimate (float avg 1d0)) 1.0))
                                            1.0)))
                               (declare (type single-float att))
                               (setq gain (+ gain (* (- att gain) (if (< att gain) attack release))))
                               (setf (aref alook (+ look lp)) s
                                     (aref abuf (+ out-base i)) (* (* delayed gain) out-scale))))
                         (setq lp (+ lp 1))
                         (when (>= lp la-min) (setq lp 0)))))
                    (t
                     (dotimes (i n)
                       (let* ((s (* (aref abuf (+ in-base i)) in-scale)) (as (abs s))
                              (delayed (aref alook (+ look lp))))
                         (declare (type single-float s as delayed))
                         (setq avg (+ avg (* (- as avg) (if (> as avg) attack release))))
                         (if (and (<= avg threshold) (= gain 1.0))
                             (setf (aref alook (+ look lp)) s
                                   (aref abuf (+ out-base i)) (* delayed out-scale))
                             (let ((att (if (> avg threshold)
                                            (* threshold (float (/ 1d0 (float avg 1d0)) 1.0))
                                            1.0)))
                               (declare (type single-float att))
                               (setq gain (+ gain (* (- att gain) (if (< att gain) attack release))))
                               (setf (aref alook (+ look lp)) s
                                     (aref abuf (+ out-base i)) (* (* delayed gain) out-scale))))
                         (setq lp (+ lp 1))
                         (when (>= lp la-min) (setq lp 0))))))
                  (setf (aref *ae-avg* x) avg
                        (aref *ae-gain* x) gain
                        (aref *ae-look-pos* x) lp
                        (aref *ae-look-tail* x) (if (/= any-in 0)
                                                    (the u32 la-max)
                                                    (if (> tail n) (- tail n) 0))))))))))
  nil)

;; delay and reverbs, in Eden's FixedPoint: Q14 gains, samples Q14 at 64 times the 16-bit scale (ScarletNX's q14mul,
;; q14mul64, fq, qf, q_int and q_div)
(defun ard-qm (a b)
  "A times B in Q14, as a 32-bit value"
  (declare (type s32 a b))
  (sext 32 (ash (* a b) -14)))

(declaim (inline ard-qm64 ard-fq ard-qf ard-qint ard-sat32 ard-line-write ard-line-head ard-line-tick ard-line-tap ard-i3-tick ard-i3-tap))

(defmacro ard-qm64-m (a b)
  (let ((va (gensym "A")) (vb (gensym "B")))
    `(let ((,va ,a) (,vb ,b))
       (declare (type s64 ,va ,vb))
       (ash (sext 64 (wrap 64 (* ,va ,vb))) -14))))

(defmacro ard-fq-m (f)
  (let ((vf (gensym "F")) (vq (gensym "Q")))
    `(let* ((,vf ,f)
            (,vq (truncate (* ,vf 16384.0))))
       (declare (type single-float ,vf) (type s64 ,vq))
       ,vq)))

(defmacro ard-qf-m (q)
  (let ((vq (gensym "Q")))
    `(let ((,vq ,q))
       (declare (type s64 ,vq))
       (* (float ,vq 1.0) (/ 1.0 16384.0)))))

(defun ard-qm64 (a b)
  "A times B in Q14: the whole product shifted, its low 64 bits"
  (declare (type s64 a b))
  (sext 64 (ash (* a b) -14)))

(defun ard-fq (f)
  "the float F in Q14, truncated"
  (declare (type single-float f))
  (ard-fq-m f))

(defun ard-qf (q)
  (declare (type s64 q))
  (ard-qf-m q))

(defun ard-qint (q)
  "Q to an integer, up from two thirds (Eden's to_int)"
  (declare (type s64 q))
  (sext 32 (ash (+ q (ash (logand q #x3FFF) -1)) -14)))

(defun ard-qdiv (a b)
  "A over B in Q14, toward zero; 0 over 0"
  (declare (type s64 a b))
  (if (= b 0) 0 (sext 64 (truncate (* a 16384) b))))

(defun ard-pow10 (v)
  "10 to V, 1 from 0 up and 0 from -5.3 down"
  (declare (type single-float v))
  (cond ((>= v 0.0) 1.0) ((<= v -5.3) 0.0) (t (expt 10.0 v))))

(defmacro ard-pi () '(bits-f32 #x40490FDB))   ; 3.14159265358979f
(defun ard-cosd (d) (declare (type single-float d)) (cos (/ (* d (ard-pi)) 180.0)))
(defun ard-sind (d) (declare (type single-float d)) (sin (/ (* d (ard-pi)) 180.0)))
(defmacro ard-cf (table i) `(bits-f32 (aref ,table ,i)))

(defun ard-clamp-time (x max)
  (declare (type s32 x max))
  (cond ((< x 0) 0) ((> x max) max) (t x)))

(defun ard-fx-buffers (k m e count)
  "the COUNT channels of delay or reverb E on mix M of slot K as frame buffers, in *ARD-FIN* and *ARD-FOUT* -> t,
   or nil when one is not the mix's. Before revision 11, six channels take the old order: fronts, backs, centre, LFE
   (Eden's UseOldChannelMapping)"
  (declare (type u32 k m e count))
  (let ((ok t) (old (and (= count 6) (< (ard-rev-number (aref *ard-rev* k)) 11))))
    (dotimes (c count)
      (let* ((from (if (and old (>= c 2)) (if (< c 4) (+ c 2) (- c 2)) c))
             (in (ard-mixbuf m (ard-fx e from))) (out (ard-mixbuf m (ard-fx e (+ 6 from)))))
        (declare (type u32 from) (type s32 in out))
        (setf (aref *ard-fin* c) in (aref *ard-fout* c) out)
        (when (or (< in 0) (< out 0)) (setq ok nil))))
    ok))

(defun ard-fx-pass (count n)
  "the COUNT channels' inputs copied to their outputs, N samples"
  (declare (type u32 count n))
  (dotimes (c count)
    (let ((in (aref *ard-fin* c)) (out (aref *ard-fout* c)))
      (declare (type s32 in out))
      (when (/= in out)
        (dotimes (i n) (setf (aref *ard-buf* (+ (* out n) i)) (aref *ard-buf* (+ (* in n) i)))))))
  nil)

(defun ard-fx-lines (e n)
  "N samples of the lines' pool for effect E, zero -> t, or nil when they do not fit (said one time)"
  (declare (type u32 e n))
  (setf (aref *ae-line-n* e) 0 (aref *ae-each* e) 0)
  (let ((at (ard-line-at 1 n)))
    (declare (type u32 at))
    (if (= at ard-lines-max)
        (progn
          (setq *ard-warn-bits* (logior *ard-warn-bits* 8)
                *ard-warn-dl* n)
          nil)
        (progn
          (dotimes (j n) (setf (aref *ard-lines* (+ at j)) 0))
          (setf (aref *ae-line* e) at (aref *ae-line-n* e) n)
          t))))

(defun ard-lines-too-long ()
  (setq *ard-warn-bits* (logior *ard-warn-bits* 16))
  nil)

;;; the delay (Eden's DelayInfo and DelayCommand): a line a channel, feedback through a matrix, low-passed

(defun ard-delay-gains (e)
  "delay E's gains from its feedback 0x20, spread 0x2C and low-pass 0x30"
  (declare (type u32 e))
  (let ((spread (sext 32 (ard-fx32 e #x2C))) (count (ard-fx16 e #xE))
        (fb (ard-qm (sext 32 (ard-fx32 e #x20)) 16056)))           ; 0.97998046875
    (declare (type s32 spread fb) (type u32 count))
    (setf (aref *afd-fb* e) fb (aref *afd-dfb* e) (ard-qm fb (sext 32 (- 16384 spread))))
    (when (or (= count 4) (= count 6)) (setq spread (ash spread -1)))
    (setf (aref *afd-cross* e) (ard-qm spread fb))
    (let ((lpfb (ard-qm (sext 32 (ard-fx32 e #x30)) 15564)))      ; 0.949951171875
      (declare (type s32 lpfb))
      (setf (aref *afd-lpfb* e) lpfb (aref *afd-lp* e) (- 16384 lpfb)
            (aref *afd-tail* e) (max 1 (aref *ae-each* e)))))
  nil)

(defun ard-delay-init (e)
  "delay E made again: channels 0xE, maximum time 0x10 (ms), time 0x14 (ms), rate 0x18 (Q14). Its line is the time
   in samples, at most 0.064 times the rate times the maximum (Q32.32), one sample at least"
  (declare (type u32 e))
  (setf (aref *ae-made* e) 0)
  (let* ((count (ard-fx16 e #xE)) (rate (sext 32 (ard-fx32 e #x18)))
         (time (ard-qm (sext 32 (wrap 32 (* (ard-fx32 e #x14) 16384)))
                       (sext 32 (truncate (ash rate 14) (* 1000 16384)))))
         (n-max (wrap 32 (* (wrap 32 (ash rate -14)) (ard-fx32 e #x10))))
         (len-max (sext 64 (ash (* 274877920 (sext 64 (ash n-max 32))) -32)))   ; 0.064f in Q32.32
         (len (min len-max (sext 64 (logior (wrap 64 (ash (ash time -14) 32)) (ash (logand time #x3FFF) 18)))))
         (samples (sext 32 (ash len -32)))
         (each (if (> samples 0) samples 1)))
    (declare (type u32 count n-max each) (type s32 rate time samples) (type s64 len-max len))
    (when (ard-fx-lines e (* each count))
      (setf (aref *ae-each* e) each (aref *afd-count* e) count (aref *ae-made* e) 1)
      (dotimes (c ard-chans)
        (setf (aref *afd-pos* (+ (* e ard-chans) c)) 0 (aref *afd-z* (+ (* e ard-chans) c)) 0))
      (ard-delay-gains e)
      (setf (aref *afd-tail* e) 0)))
  nil)

(defmacro ard-mx-set (v &rest pairs)
  `(progn ,@(mapcar (lambda (p) `(setf (aref *ard-mx* ,(+ (* (first p) 6) (second p))) ,v)) pairs)))

(defun ard-delay-run (k e count)
  "delay E over the frame of slot K: in gain 0x1C, wet 0x24, dry 0x28"
  (declare (type u32 k e count))
  (let ((n (aref *ard-frame* k)) (in-gain (sext 32 (ard-fx32 e #x1C))) (wet (sext 32 (ard-fx32 e #x24)))
        (dry (sext 32 (ard-fx32 e #x28))) (fb (aref *afd-dfb* e)) (x (aref *afd-cross* e))
        (base (aref *ae-line* e)) (each (aref *ae-each* e)) (lp (aref *afd-lp* e)) (lpfb (aref *afd-lpfb* e))
        (any-in 0) (z-nonzero 0) (any-energy 0))
    (declare (type u32 n base each any-in z-nonzero any-energy) (type s32 in-gain wet dry fb x lp lpfb))
    ;; Silent-block fast path: ONLY when input is identically zero, all IIR states are zero,
    ;; and the full delay-line drain horizon has elapsed with zero energy.
    (dotimes (c count)
      (let ((in-off (* (aref *ard-fin* c) n)))
        (declare (type u32 in-off))
        (dotimes (i n)
          (when (/= (aref *ard-buf* (+ in-off i)) 0.0)
            (setq any-in 1)
            (return))))
      (when (/= any-in 0) (return)))
    (when (and (= any-in 0) (= (aref *afd-tail* e) 0))
      (dotimes (c count)
        (when (/= (aref *afd-z* (+ (* e ard-chans) c)) 0)
          (setq z-nonzero 1)
          (return)))
      (when (= z-nonzero 0)
        (when (and (> n 0) (> each 0))
          (dotimes (c count)
            (let ((z (+ (* e ard-chans) c)))
              (declare (type u32 z))
              (setf (aref *afd-pos* z) (mod (+ (aref *afd-pos* z) n) each)))))
        (dotimes (c count)
          (let ((in-ch (aref *ard-fin* c)) (out-ch (aref *ard-fout* c)))
            (declare (type u32 in-ch out-ch))
            (unless (= in-ch out-ch)
              (let ((out-off (* out-ch n)))
                (declare (type u32 out-off))
                (dotimes (i n)
                  (setf (aref *ard-buf* (+ out-off i)) 0.0))))))
        (return-from ard-delay-run nil)))
    (setq any-energy any-in)
    (dotimes (j 36) (setf (aref *ard-mx* j) 0))
    ;; mx[from][to]: what line FROM feeds into channel TO
    (cond ((= count 1) (ard-mx-set (aref *afd-fb* e) (0 0)))
          ((= count 2) (ard-mx-set fb (0 0) (1 1)) (ard-mx-set x (0 1) (1 0)))
          ((= count 4)
           (ard-mx-set fb (0 0) (1 1) (2 2) (3 3))
           (ard-mx-set x (0 1) (0 2) (1 0) (1 3) (2 0) (2 3) (3 1) (3 2)))
          (t                                   ; 6: centre and LFE apart, the LFE fed back at the feedback parameter
           (ard-mx-set fb (0 0) (1 1) (2 2) (4 4) (5 5))
           (ard-mx-set (sext 32 (ard-fx32 e #x20)) (3 3))
           (ard-mx-set x (0 2) (0 4) (1 2) (1 5) (2 0) (2 1) (4 0) (4 5) (5 1) (5 4))))
    (dotimes (i n)
      (dotimes (c count)
        (let ((dl (aref *ard-lines* (+ base (* c each) (aref *afd-pos* (+ (* e ard-chans) c))))))
          (declare (type s64 dl))
          (when (/= dl 0) (setq any-energy 1))
          (setf (aref *ard-xs* c) (* (ard-sat32 (aref *ard-buf* (+ (* (aref *ard-fin* c) n) i))) 64 16384)
                (aref *ard-dl* c) dl)))
      (dotimes (c count)
        (let ((fed 0) (z (+ (* e ard-chans) c)))
          (declare (type s64 fed) (type u32 z))
          (dotimes (j count) (setq fed (+ fed (ard-qm64 (aref *ard-dl* j) (aref *ard-mx* (+ (* j 6) c))))))
          (let* ((g (+ (ard-qm64 (aref *ard-xs* c) in-gain) fed))
                 (nz (+ (ard-qm64 g lp) (ard-qm64 (aref *afd-z* z) lpfb)))
                 (p (aref *afd-pos* z))
                 (np (+ p 1)))
            (declare (type s64 g nz) (type u32 p np))
            (when (/= nz 0) (setq any-energy 1))
            (setf (aref *afd-z* z) nz
                  (aref *ard-lines* (+ base (* c each) p)) nz
                  (aref *afd-pos* z) (if (>= np each) 0 np)))))
      (dotimes (c count)
        (let ((v (sext 32 (ash (+ (ard-qm64 (aref *ard-xs* c) dry) (ard-qm64 (aref *ard-dl* c) wet)) -14))))
          (declare (type s32 v))
          (setf (aref *ard-buf* (+ (* (aref *ard-fout* c) n) i))
                (float (ash (+ v (if (< v 0) 63 0)) -6) 1.0)))))
    (if (/= any-energy 0)
        (setf (aref *afd-tail* e) each)
        (let ((rem-tail (aref *afd-tail* e)))
          (declare (type u32 rem-tail))
          (setf (aref *afd-tail* e) (if (> rem-tail n) (- rem-tail n) 0)))))
  nil)

(defun ard-fx-delay (k m e)
  "delay E on mix M of slot K: inputs 0, outputs 6, channels 0xE, its state 0x34. On, it is made when it is not, is
   initialized, or has another channel count, and an updating state takes its gains again. Off or not made, each
   input is copied to its output"
  (declare (type u32 k m e))
  (let ((count (ard-fx16 e #xE)))
    (declare (type u32 count))
    (when (and (ard-channels-ok count) (ard-fx-buffers k m e count))
      (when (/= (aref *ae-on* e) 0)
        (if (or (= (aref *ae-made* e) 0) (= (ard-fx e #x34) ard-param-initialized) (/= (aref *afd-count* e) count))
            (ard-delay-init e)
            (when (= (ard-fx e #x34) ard-param-updating) (ard-delay-gains e))))
      (if (or (= (aref *ae-on* e) 0) (= (aref *ae-made* e) 0))
          (ard-fx-pass count (aref *ard-frame* k))
          (ard-delay-run k e count))))
  nil)

;;; the reverb's lines (Eden's ReverbDelayLine): a ring of max + 1 samples

(defun ard-line-init (l base time decay)
  (declare (type u32 l base) (type s32 time) (type s64 decay))
  (setf (aref *al-base* l) base (aref *al-end* l) time (aref *al-count* l) time (aref *al-max* l) time
        (aref *al-in* l) 0 (aref *al-out* l) 0 (aref *al-decay* l) decay (aref *al-wet* l) 0.0)
  nil)

(defun ard-line-write (l v)
  (declare (type u32 l) (type s64 v))
  (setf (aref *ard-lines* (+ (aref *al-base* l) (aref *al-in* l))) v)
  (setf (aref *al-in* l) (+ (aref *al-in* l) 1))
  (when (>= (aref *al-in* l) (aref *al-end* l)) (setf (aref *al-in* l) 0))
  nil)

(defun ard-line-head (l)
  "the sample line L reads next"
  (declare (type u32 l))
  (aref *ard-lines* (+ (aref *al-base* l) (aref *al-out* l))))

(defun ard-line-tick (l v)
  "the sample line L reads, then V written"
  (declare (type u32 l) (type s64 v))
  (let ((r (ard-line-head l)))
    (declare (type s64 r))
    (setf (aref *al-out* l) (+ (aref *al-out* l) 1))
    (when (>= (aref *al-out* l) (aref *al-end* l)) (setf (aref *al-out* l) 0))
    (ard-line-write l v)
    r))

(defun ard-line-tap (l index wrap)
  "the sample INDEX + 1 before where line L writes, in a ring of WRAP"
  (declare (type u32 l) (type s32 index wrap))
  (if (<= wrap 0)
      0
      (let ((at (rem (- (aref *al-in* l) index 1) wrap)))
        (declare (type s64 at))
        (aref *ard-lines* (+ (aref *al-base* l) (if (< at 0) (+ at wrap) at))))))

;;; the reverb (Eden's ReverbInfo and ReverbCommand): an update moves each delay and gain a quarter of the way

(defun ard-rv-count (l ms rate)
  "reverb line L's length a quarter of the way to MS at RATE, its end one less"
  (declare (type u32 l) (type single-float ms) (type s64 rate))
  (let ((target (ard-clamp-time (ard-qint (ard-qm64 (ard-fq ms) rate)) (aref *al-max* l))))
    (declare (type s32 target))
    (setf (aref *al-count* l) (+ (aref *al-count* l) (truncate (- target (aref *al-count* l)) 4))
          (aref *al-end* l) (- (aref *al-count* l) 1)))
  nil)

(defun ard-reverb-params (e)
  "reverb E's state from its rate 0x10 (Q14, kHz), early mode 0x14 and gain 0x18, pre-delay 0x1C, late mode 0x20,
   decay time 0x28, high-frequency decay 0x2C and colouration 0x30 (Eden's UpdateReverbEffectParameter). A mode past
   the tables takes their last, with no early reflections"
  (declare (type u32 e))
  (let* ((early (min 4 (ard-fx32 e #x14))) (late (min 4 (ard-fx32 e #x20)))
         (rate (ard-fx32 e #x10)) (pre (sext 32 (ard-fx32 e #x1C)))
         (l (* e 14)) (pre-max (aref *al-max* (+ l 8))))
    (declare (type u32 early late l) (type s64 rate pre) (type s32 pre-max))
    (when (< (ard-qf rate) 1.0) (setq rate 16384))
    (when (< (ard-qf pre) 0.0) (setq pre 0))
    (dotimes (i 10)
      (let* ((x (+ (* e 10) i))
             (target (ard-clamp-time
                      (ard-qint (ard-qm64 (+ pre (ard-fq (ard-cf *ard-rv-early-times* (+ (* early 11) i)))) rate))
                      pre-max))
             (old (- (aref *arv-etime* x) 1))
             (gain (ard-qm64 (sext 32 (ard-fx32 e #x18)) (ard-fq (ard-cf *ard-rv-early-gains* (+ (* early 10) i))))))
        (declare (type u32 x) (type s32 target old) (type s64 gain))
        (setf (aref *arv-etime* x) (+ old (truncate (- target old) 4) 1))
        (when (< (ard-qf gain) 0.0) (setq gain 0))
        (when (> (ard-qf gain) 1.0) (setq gain 16384))
        (setf (aref *arv-egain* x) (+ (aref *arv-egain* x) (ard-qdiv (- gain (aref *arv-egain* x)) (* 4 16384))))))
    (when (= (ard-fx16 e #xE) 2)
      (let ((x (* e 10)))
        (declare (type u32 x))
        (setf (aref *arv-egain* (+ x 4)) (ard-qm64 (aref *arv-egain* (+ x 4)) 8192)
              (aref *arv-egain* (+ x 5)) (ard-qm64 (aref *arv-egain* (+ x 5)) 8192))))
    (let ((target (ard-clamp-time
                   (ard-qint (ard-qm64 (+ pre (ard-fq (ard-cf *ard-rv-early-times* (+ (* early 11) 10)))) rate))
                   pre-max)))
      (declare (type s32 target))
      (setf (aref *arv-pre-time* e) (+ (aref *arv-pre-time* e) (truncate (- target (aref *arv-pre-time* e)) 4))))
    (when (= (aref *arv-cos-set* e) 0)       ; Eden keeps it from the first reverb it updates; one a reverb here
      (setf (aref *arv-cos* e) (ard-fq (ard-cosd (ard-qf (ard-qdiv (* 1280 16384) rate)))) (aref *arv-cos-set* e) 1))
    (dotimes (i 4)
      (let* ((f (+ l i)) (d (+ l 4 i)) (y (+ (* e 4) i))
             (colour (sext 32 (ard-fx32 e #x30))) (decay-time (sext 32 (ard-fx32 e #x28)))
             (hf (sext 32 (ard-fx32 e #x2C))) (c 0) (dd 16384))
        (declare (type u32 f d y) (type s64 colour decay-time hf c dd))
        (ard-rv-count f (ard-cf *ard-rv-fdn-times* (+ (* late 4) i)) rate)
        (ard-rv-count d (ard-cf *ard-rv-decay-times* (+ (* late 4) i)) rate)
        (when (< (ard-qf colour) 0.0) (setq colour 0))
        (when (> (ard-qf colour) 1.0) (setq colour 16384))
        (setf (aref *al-decay* d)                                    ; 0.5999755859375
              (+ (aref *al-decay* d) (ard-qdiv (- (ard-qm64 9830 (- 16384 colour)) (aref *al-decay* d)) (* 4 16384))))
        (when (<= (ard-qf decay-time) 0.0) (setq decay-time 1))      ; 0.0001
        (let* ((a (ard-qm64 (* (+ (aref *al-max* f) (aref *al-max* d)) 16384) (* -3 16384)))
               (b (ard-qdiv a (ard-qm64 decay-time rate))))
          (declare (type s64 a b))
          (when (< (ard-qf hf) 0.001) (setq hf 16))
          (when (> (ard-qf hf) 0.999) (setq hf 16367))
          (when (<= (ard-qf hf) 0.9949)
            (let* ((ee (ard-pow10 (ard-qf (ard-qm64 (ard-fq (/ (* (- (/ 1.0 (ard-qf hf)) 1.0) 2.0) 100.0))
                                                    (ard-qdiv b (* 10 16384))))))
                   (ee2 (cond ((< ee 0.0001) 0.0001) ((> ee 1.0) 1.0) (t ee)))
                   (ff (if (< (- 1.0 ee2) 0.0001) 0.0001 (- 1.0 ee2)))
                   (g (- 2.0 (* (* (ard-qf (aref *arv-cos* e)) ee2) 2.0)))
                   (h2 (- (* g g) (* (* ff ff) 4.0))))
              (declare (type single-float ee ee2 ff g h2))
              (setq c (ard-fq (/ (- g (sqrt (if (< h2 0.0) 0.0 h2))) (* ff 2.0))) dd (- 16384 c))))
          (setf (aref *arv-hfprev* y) (+ (aref *arv-hfprev* y) (ard-qdiv (- c (aref *arv-hfprev* y)) (* 4 16384))))
          (let ((gain (ard-qm64 (ard-qm64 (ard-fq (ard-pow10 (ard-qf (ard-qdiv b (* 1000 16384))))) dd)
                                11585)))                              ; 0.70709228515625
            (declare (type s64 gain))
            (setf (aref *arv-hfgain* y) (+ (aref *arv-hfgain* y) (ard-qdiv (- gain (aref *arv-hfgain* y)) (* 4 16384)))
                  (aref *arv-fb* y) 0)))))
    (setf (aref *arv-tail* e) (ard-rv-drain-samples e)))
  nil)

(defun ard-rv-drain-samples (e)
  "Conservative sample horizon to drain all 10 reverb delay lines of effect E."
  (declare (type u32 e))
  (let ((l (* e 14)) (total 0))
    (declare (type u32 l total))
    (dotimes (j 10)
      (let ((m (aref *al-max* (+ l j))))
        (declare (type s32 m))
        (setq total (+ total (if (> m 0) m 1)))))
    total))

(defun ard-reverb-init (e long-pre)
  "reverb E made again: its lines' lengths at its rate (Eden's InitializeReverbEffect), the pre-delay 350 ms with
   LONG-PRE (from revision 3), else 150 ms -> t, or nil when a line would pass a million samples or they do not fit"
  (declare (type u32 e))
  (setf (aref *ae-made* e) 0)
  (let ((rate (ard-fx32 e #x10)) (total 0) (ok t))
    (declare (type s64 rate) (type u32 total))
    (macrolet ((len (ms) `(wrap 32 (ash (ard-qm64 (ard-fq ,ms) rate) -14))))
      (dotimes (i 4)
        (setf (aref *ard-len* i) (len (ard-cf *ard-rv-fdn-max* i))
              (aref *ard-len* (+ 4 i)) (len (ard-cf *ard-rv-decay-max* i))))
      (setf (aref *ard-len* 8) (len (if long-pre 350.0 150.0))
            (aref *ard-len* 9) (wrap 32 (ash (ard-qm64 (* 5 16384) rate) -14))))
    (dotimes (i 10)
      (when (> (aref *ard-len* i) #x100000) (setq ok nil))
      (when ok (setq total (+ total (aref *ard-len* i) 1))))
    (if (not ok)
        (ard-lines-too-long)
        (when (ard-fx-lines e total)
          (let ((at (aref *ae-line* e)) (l (* e 14)))
            (declare (type u32 at l))
            (dotimes (i 4)
              (ard-line-init (+ l i) at (aref *ard-len* i) 16384)
              (setq at (+ at (aref *ard-len* i) 1))
              (ard-line-init (+ l 4 i) at (aref *ard-len* (+ 4 i)) 0)
              (setq at (+ at (aref *ard-len* (+ 4 i)) 1)))
            (ard-line-init (+ l 8) at (aref *ard-len* 8) 16384)
            (setq at (+ at (aref *ard-len* 8) 1))
            (ard-line-init (+ l 9) at (aref *ard-len* 9) 16384))
          (dotimes (i 10) (setf (aref *arv-etime* (+ (* e 10) i)) 0 (aref *arv-egain* (+ (* e 10) i)) 0))
          (dotimes (i 4)
            (let ((y (+ (* e 4) i)))
              (declare (type u32 y))
              (setf (aref *arv-hfgain* y) 0 (aref *arv-hfprev* y) 0 (aref *arv-fb* y) 0)))
          (setf (aref *arv-pre-time* e) 0 (aref *arv-cos* e) 0 (aref *arv-cos-set* e) 0 (aref *ae-made* e) 1)
          (ard-reverb-params e)
          (setf (aref *arv-tail* e) 0)
          t))))

(defun ard-reverb-run (k e count)
  "reverb E over the frame of slot K: base gain 0x34, late gain 0x24, wet 0x38, dry 0x3C"
  (declare (type u32 k e count))
  (let ((n (aref *ard-frame* k)) (base (sext 32 (ard-fx32 e #x34))) (late (sext 32 (ard-fx32 e #x24)))
        (wet (sext 32 (ard-fx32 e #x38))) (dry (sext 32 (ard-fx32 e #x3C))) (l (* e 14)) (y (* e 4))
        (any-in 0) (any-energy 0))
    (declare (type u32 n l y any-in any-energy) (type s64 base late wet dry))
    ;; Silent-block fast path: ONLY when input is identically zero, all 4 feedback IIR states are zero,
    ;; and the full 10-line delay drain horizon has elapsed with zero energy.
    (dotimes (c count)
      (let ((in-off (* (aref *ard-fin* c) n)))
        (declare (type u32 in-off))
        (dotimes (i n)
          (when (/= (aref *ard-buf* (+ in-off i)) 0.0)
            (setq any-in 1)
            (return))))
      (when (/= any-in 0) (return)))
    (when (and (= any-in 0) (= (aref *arv-tail* e) 0)
               (= (aref *arv-fb* y) 0) (= (aref *arv-fb* (+ y 1)) 0)
               (= (aref *arv-fb* (+ y 2)) 0) (= (aref *arv-fb* (+ y 3)) 0))
      (when (> n 0)
        (macrolet ((adv-in (ll)
                     `(let* ((llv ,ll) (lim (aref *al-end* llv)) (p-in (aref *al-in* llv)))
                        (declare (type u32 llv) (type s32 lim p-in))
                        (setf (aref *al-in* llv)
                              (if (<= lim 0) 0
                                  (if (>= p-in lim) (mod (- (the s32 n) 1) lim) (mod (+ p-in (the s32 n)) lim))))))
                   (adv-both (ll)
                     `(let* ((llv ,ll) (lim (aref *al-end* llv))
                             (p-in (aref *al-in* llv)) (p-out (aref *al-out* llv)))
                        (declare (type u32 llv) (type s32 lim p-in p-out))
                        (if (<= lim 0)
                            (setf (aref *al-in* llv) 0 (aref *al-out* llv) 0)
                            (setf (aref *al-in* llv)
                                  (if (>= p-in lim) (mod (- (the s32 n) 1) lim) (mod (+ p-in (the s32 n)) lim))
                                  (aref *al-out* llv)
                                  (if (>= p-out lim) (mod (- (the s32 n) 1) lim) (mod (+ p-out (the s32 n)) lim)))))))
          (dotimes (j 8) (adv-both (+ l j)))
          (adv-in (+ l 8))
          (when (= count 6) (adv-both (+ l 9)))))
      (dotimes (c count)
        (let ((in-ch (aref *ard-fin* c)) (out-ch (aref *ard-fout* c)))
          (declare (type u32 in-ch out-ch))
          (unless (= in-ch out-ch)
            (let ((out-off (* out-ch n)))
              (declare (type u32 out-off))
              (dotimes (i n)
                (setf (aref *ard-buf* (+ out-off i)) 0.0))))))
      (return-from ard-reverb-run nil))
    (setq any-energy any-in)
    (dotimes (i n)
      (let ((sum 0) (pre (+ l 8)))
        (declare (type s64 sum) (type u32 pre))
        (dotimes (c ard-chans) (setf (aref *ard-o* c) 0))
        (dotimes (tap 10)
          (let ((v (ard-qm64 (ard-line-tap pre (aref *arv-etime* (+ (* e 10) tap)) (aref *al-count* pre))
                             (aref *arv-egain* (+ (* e 10) tap))))
                (to (aref *ard-rv-taps* (+ (* count 10) tap))))
            (declare (type s64 v) (type u32 to))
            (when (/= v 0) (setq any-energy 1))
            (setf (aref *ard-o* to) (+ (aref *ard-o* to) v))
            (when (= count 6) (setf (aref *ard-o* 3) (+ (aref *ard-o* 3) v)))))   ; the LFE takes them all, at 0.2
        (when (= count 6) (setf (aref *ard-o* 3) (ard-qm64 (aref *ard-o* 3) 3276)))
        (dotimes (c count)
          (setf (aref *ard-xs* c) (ard-sat32 (aref *ard-buf* (+ (* (aref *ard-fin* c) n) i))))
          (setq sum (+ sum (* (aref *ard-xs* c) 16384))))
        (ard-line-write pre (ard-qm64 (* sum 64) base))
        (dotimes (j 4)
          (let ((nv (+ (ard-qm64 (aref *arv-fb* (+ y j)) (aref *arv-hfprev* (+ y j)))
                       (ard-qm64 (ard-line-head (+ l j)) (aref *arv-hfgain* (+ y j))))))
            (declare (type s64 nv))
            (when (/= nv 0) (setq any-energy 1))
            (setf (aref *arv-fb* (+ y j)) nv)))
        (let ((p (ard-qm64 (ard-line-tap pre (aref *arv-pre-time* e) (aref *al-count* pre)) late))
              (f0 (aref *arv-fb* y)) (f1 (aref *arv-fb* (+ y 1))) (f2 (aref *arv-fb* (+ y 2)))
              (f3 (aref *arv-fb* (+ y 3))))
          (declare (type s64 p f0 f1 f2 f3))
          (when (/= p 0) (setq any-energy 1))
          (setf (aref *ard-mixk* 0) (+ (+ f2 f1) p) (aref *ard-mixk* 1) (+ (- (- f0) f3) p)
                (aref *ard-mixk* 2) (+ (- f0 f3) p) (aref *ard-mixk* 3) (+ (- f1 f2) p)))
        (dotimes (j 4)                       ; Eden's Axfx2AllPassTick
          (let* ((d (+ l 4 j)) (mixed (- (aref *ard-mixk* j) (ard-qm64 (ard-line-head d) (aref *al-decay* d))))
                 (apv (+ (ard-line-tick d mixed) (ard-qm64 mixed (aref *al-decay* d)))))
            (declare (type u32 d) (type s64 mixed apv))
            (when (/= apv 0) (setq any-energy 1))
            (setf (aref *ard-ap* j) apv)
            (ard-line-tick (+ l j) apv)))
        (when (= count 6)                    ; centre (through its line, at half) and LFE from the third and fourth
          (let ((cv (ard-line-tick (+ l 9) (ard-qm64 (- (aref *ard-ap* 2) (aref *ard-ap* 3)) 8192))))
            (declare (type s64 cv))
            (when (/= cv 0) (setq any-energy 1))
            (setf (aref *ard-ap* 5) (aref *ard-ap* 3) (aref *ard-ap* 4) (aref *ard-ap* 2)
                  (aref *ard-ap* 2) cv)))
        (dotimes (c count)
          (let ((qwet (ard-qm64 (+ (aref *ard-o* c) (aref *ard-ap* c)) wet)))
            (declare (type s64 qwet))
            (setf (aref *ard-buf* (+ (* (aref *ard-fout* c) n) i))
                  (float (ard-qint (+ (ard-qm64 (* (aref *ard-xs* c) 16384) dry)
                                      ;; Exact signed truncation toward zero for (ard-qdiv qwet (* 64 16384)) = truncate(qwet, 64)
                                      (ash (+ qwet (if (< qwet 0) 63 0)) -6)))
                         1.0))))))
    (if (/= any-energy 0)
        (setf (aref *arv-tail* e) (ard-rv-drain-samples e))
        (let ((rem-tail (aref *arv-tail* e)))
          (declare (type u32 rem-tail))
          (setf (aref *arv-tail* e) (if (> rem-tail n) (- rem-tail n) 0)))))
  nil)

(defun ard-fx-reverb (k m e)
  "reverb E on mix M of slot K: inputs 0, outputs 6, channels 0xE, its state 0x40. On, it is made when it is not or
   is initialized, and an updating state takes its parameters again. Off or not made, each input is copied to its
   output"
  (declare (type u32 k m e))
  (let ((count (ard-fx16 e #xE)))
    (declare (type u32 count))
    (when (and (ard-channels-ok count) (ard-fx-buffers k m e count))
      (when (/= (aref *ae-on* e) 0)
        (if (or (= (aref *ae-made* e) 0) (= (ard-fx e #x40) ard-param-initialized))
            (ard-reverb-init e (>= (ard-rev-number (aref *ard-rev* k)) 3))
            (when (= (ard-fx e #x40) ard-param-updating) (ard-reverb-params e))))
      (if (or (= (aref *ae-on* e) 0) (= (aref *ae-made* e) 0))
          (ard-fx-pass count (aref *ard-frame* k))
          (ard-reverb-run k e count))))
  nil)

;;; the I3DL2 reverb (Eden's I3dl2ReverbInfo and I3dl2ReverbCommand), its lines Eden's I3dl2DelayLine: a ring of
;;; max + 1 samples, written then read on a tick

(defun ard-i3-set-delay (l d)
  "line L's delay D, when it is not past its maximum"
  (declare (type u32 l) (type s32 d))
  (when (>= (aref *al-max* l) d)
    (let ((at (rem (+ (aref *al-out* l) d) (+ (aref *al-max* l) 1))))
      (declare (type s64 at))
      (setf (aref *al-count* l) d (aref *al-in* l) (if (< at 0) (+ at (aref *al-max* l) 1) at))))
  nil)

(defun ard-i3-init (l base time)
  (declare (type u32 l base) (type s32 time))
  (setf (aref *al-base* l) base (aref *al-max* l) time (aref *al-out* l) 0 (aref *al-in* l) 0 (aref *al-end* l) 0
        (aref *al-count* l) 0 (aref *al-decay* l) 0)
  (ard-i3-set-delay l time)
  (setf (aref *al-wet* l) 0.0)
  nil)

(defun ard-i3-tick (l v)
  "V written to line L, then the sample it reads"
  (declare (type u32 l) (type s64 v))
  (setf (aref *ard-lines* (+ (aref *al-base* l) (aref *al-in* l))) v)
  (setf (aref *al-in* l) (+ (aref *al-in* l) 1))
  (when (>= (aref *al-in* l) (aref *al-max* l)) (setf (aref *al-in* l) 0))
  (let ((r (ard-line-head l)))
    (declare (type s64 r))
    (setf (aref *al-out* l) (+ (aref *al-out* l) 1))
    (when (>= (aref *al-out* l) (aref *al-max* l)) (setf (aref *al-out* l) 0))
    r))

(defun ard-i3-tap (l index)
  (declare (type u32 l) (type s32 index))
  (let* ((m (+ (aref *al-max* l) 1))
         (at (- (aref *al-in* l) index 1)))
    (declare (type s64 m at))
    (cond ((and (>= at 0) (< at m)))
          ((and (< at 0) (>= (+ at m) 0)) (setq at (+ at m)))
          (t (setq at (rem at m))
             (when (< at 0) (setq at (+ at m)))))
    (aref *ard-lines* (+ (aref *al-base* l) at))))

(defun ard-min5000 (x) (declare (type single-float x)) (if (< 5000.0 x) 5000.0 x))

(defun ard-i3-drain-samples (e)
  "total capacity across all 14 delay lines of I3DL2 reverb E (samples required to drain)"
  (declare (type u32 e))
  (let ((l (* e 14)) (total 0))
    (declare (type u32 l total))
    (dotimes (j 14)
      (setq total (+ total (the u32 (+ (aref *al-max* (+ l j)) 1)))))
    total))

(defun ard-i3dl2-params (e)
  "I3DL2 reverb E's state from its rate 0x14 (Hz), room high-frequency gain 0x18, reference frequency 0x1C, decay
   time 0x20 and its high-frequency ratio 0x24, room gain 0x28, reflections' gain 0x2C, reverb gain 0x30, diffusion
   0x34, reflections' delay 0x38, reverb delay 0x3C, density 0x40 and dry gain 0x44, as floats (Eden's
   UpdateI3dl2ReverbEffectParameter)"
  (declare (type u32 e))
  (let* ((rate (ard-fx32 e #x14)) (frate (float rate 1.0))
         (ref-hf (bits-f32 (ard-fx32 e #x1C))) (decay-time (bits-f32 (ard-fx32 e #x20)))
         (hf-ratio (bits-f32 (ard-fx32 e #x24))) (room (bits-f32 (ard-fx32 e #x28)))
         (density (bits-f32 (ard-fx32 e #x40))) (reverb-delay (bits-f32 (ard-fx32 e #x3C)))
         (reflection-delay (bits-f32 (ard-fx32 e #x38)))
         (delay (ard-fq (/ frate 1000.0)))
         (hf (ard-fq (ard-pow10 (/ (bits-f32 (ard-fx32 e #x18)) 2000.0))))
         (l (* e 14)))
    (declare (type u32 rate l) (type single-float frate ref-hf decay-time hf-ratio room density reverb-delay
                                                  reflection-delay)
             (type s64 delay hf))
    (setf (aref *ai3-dry* e) (bits-f32 (ard-fx32 e #x44))
          (aref *ai3-egain* e)
          (ard-pow10 (ard-qf (ard-fq (/ (ard-min5000 (+ room (bits-f32 (ard-fx32 e #x2C)))) 2000.0))))
          (aref *ai3-lgain* e)
          (ard-pow10 (ard-qf (ard-fq (/ (ard-min5000 (+ room (bits-f32 (ard-fx32 e #x30)))) 2000.0)))))
    (if (>= hf 16384)
        (setf (aref *ai3-lp1* e) 0.0 (aref *ai3-lp2* e) 1.0)
        (let* ((a (ard-fq (- 1.0 (ard-qf hf))))
               (b (+ (* 2 16384) (ard-qm64 (ard-fq (- (ard-cosd (/ (* ref-hf 256.0) frate)))) (* hf 2))))
               (c (ard-fq (sqrt (+ (expt (ard-qf b) 2.0) (* (expt (ard-qf a) 2.0) -4.0)))))
               (lp (ard-qf (ard-qdiv (- b c) (ard-qm64 a (* 2 16384))))))
          (declare (type s64 a b c) (type single-float lp))
          (setf (aref *ai3-lp1* e) (if (< 0.99723 lp) 0.99723 lp))
          (setf (aref *ai3-lp2* e) (- 1.0 (aref *ai3-lp1* e)))))
    (setf (aref *ai3-e2l* e) (ard-qint (ard-qm64 (ard-fq (* (+ reflection-delay reverb-delay) 1000.0)) delay))
          (aref *ai3-echo* e) (* (* (bits-f32 (ard-fx32 e #x34)) 0.6) 0.01))
    (dotimes (i 4)
      (let ((span (- (ard-cf *ard-i3-max* i) (ard-cf *ard-i3-min* i))) (f (+ l i)) (d0 (+ l 4 i)) (d1 (+ l 8 i)))
        (declare (type single-float span) (type u32 f d0 d1))
        (ard-i3-set-delay f (ard-qint (ard-qm64 (ard-fq (+ (ard-cf *ard-i3-min* i) (* (/ density 100.0) span)))
                                                delay)))
        (let* ((a (/ (* (float (+ (aref *al-count* f) (aref *al-count* d0) (aref *al-count* d1)) 1.0) -60.0)
                     (* decay-time frate)))
               (b (/ a hf-ratio))
               (w (/ (* (* ref-hf 0.5) 128.0) frate))
               (c (/ (ard-cosd w) (ard-sind w)))
               (d (ard-pow10 (/ (- b a) 40.0)))
               (ee (* (ard-pow10 (/ (+ b a) 40.0)) 0.7071))
               (x (* e 12)))
          (declare (type single-float a b w c d ee) (type u32 x))
          (setf (aref *ai3-coef* (+ x (* i 3))) (/ (* (+ (* c d) 1.0) ee) (+ c d))
                (aref *ai3-coef* (+ x (* i 3) 1)) (/ (* (- 1.0 (* c d)) ee) (+ c d))
                (aref *ai3-coef* (+ x (* i 3) 2)) (/ (- c d) (+ c d))
                (aref *al-wet* d0) (aref *ai3-echo* e)
                (aref *al-wet* d1) (* (aref *ai3-echo* e) -0.9)))))
    (let ((reflection-time (* (+ (* reverb-delay 0.9998) 0.02) 1000.0)) (max (aref *al-max* (+ l 13))))
      (declare (type single-float reflection-time) (type s32 max))
      (dotimes (i 20)
        (let ((len (ard-qint (ard-qm64 (ard-fq (+ (* reflection-delay 1000.0)
                                                  (* reflection-time (ard-cf *ard-i3-tap-times* i))))
                                       delay))))
          (declare (type s32 len))
          (setf (aref *ai3-taps* (+ (* e 20) i)) (if (>= len max) max len)))))
    (setf (aref *ai3-tail* e) (ard-i3-drain-samples e)))
  nil)

(defun ard-i3dl2-init (e)
  "I3DL2 reverb E made again: its lines' lengths at its rate (Eden's InitializeI3dl2ReverbEffect) -> t, or nil when
   a line would pass a million samples or they do not fit"
  (declare (type u32 e))
  (setf (aref *ae-made* e) 0)
  (let ((delay (ard-fq (/ (float (ard-fx32 e #x14) 1.0) 1000.0))) (total 0) (ok t))
    (declare (type s64 delay) (type u32 total))
    (macrolet ((len (ms) `(wrap 32 (ash (ard-qm64 (ard-fq ,ms) delay) -14))))
      (dotimes (i 4)
        (setf (aref *ard-len* i) (len (ard-cf *ard-i3-max* i))
              (aref *ard-len* (+ 4 i)) (len (ard-cf *ard-i3-decay0* i))
              (aref *ard-len* (+ 8 i)) (len (ard-cf *ard-i3-decay1* i))))
      (setf (aref *ard-len* 12) (wrap 32 (ash (ard-qm64 (* 5 16384) delay) -14))
            (aref *ard-len* 13) (wrap 32 (ash (ard-qm64 (* 400 16384) delay) -14))))
    (dotimes (i 14)
      (when (> (aref *ard-len* i) #x100000) (setq ok nil))
      (when ok (setq total (+ total (aref *ard-len* i) 1))))
    (if (not ok)
        (ard-lines-too-long)
        (when (ard-fx-lines e total)
          (let ((at (aref *ae-line* e)))
            (declare (type u32 at))
            (dotimes (i 14)
              (ard-i3-init (+ (* e 14) i) at (aref *ard-len* i))
              (setq at (+ at (aref *ard-len* i) 1))))
          (setf (aref *ai3-lp0* e) 0.0 (aref *ae-made* e) 1)
          (dotimes (i 4) (setf (aref *ai3-shelf* (+ (* e 4) i)) 0.0))
          (ard-i3dl2-params e)
          (setf (aref *ai3-tail* e) 0)
          t))))

(declaim (type (simple-array s32 (20)) *ard-i3-tap-off*)
         (type (simple-array u32 (20)) *ard-i3-tap-to*)
         (type (simple-array u32 (6)) *ard-i3-fin-off* *ard-i3-fout-off*))
(defvar *ard-i3-tap-off* (make-array 20 :element-type 's32 :initial-element 0))
(defvar *ard-i3-tap-to* (make-array 20 :element-type 'u32 :initial-element 0))
(defvar *ard-i3-fin-off* (make-array 6 :element-type 'u32 :initial-element 0))
(defvar *ard-i3-fout-off* (make-array 6 :element-type 'u32 :initial-element 0))

(defun ard-i3dl2-run (k e count)
  "I3DL2 reverb E over the frame of slot K"
  (declare (type u32 k e count))
  (let* ((n (aref *ard-frame* k)) (l (* e 14)) (y (* e 4)) (x (* e 12))
         (early (+ l 13)) (e2l (aref *ai3-e2l* e))
         (lgain (ard-fq-m (aref *ai3-lgain* e)))
         (lp1 (aref *ai3-lp1* e))
         (lp2 (ard-fq-m (aref *ai3-lp2* e)))
         (egain (ard-fq-m (aref *ai3-egain* e)))
         (dry (aref *ai3-dry* e))
         (lp0 (aref *ai3-lp0* e))
         (sh0 (aref *ai3-shelf* (+ y 0)))
         (sh1 (aref *ai3-shelf* (+ y 1)))
         (sh2 (aref *ai3-shelf* (+ y 2)))
         (sh3 (aref *ai3-shelf* (+ y 3)))
         (cbase (* count 20)) (ebase (* e 20))
         (ebase-line (aref *al-base* early))
         (emax1 (max 1 (+ (aref *al-max* early) 1)))
         (any-in 0) (any-energy 0)
         (c0 (ard-fq-m (aref *ai3-coef* (+ x 0)))) (c1 (ard-fq-m (aref *ai3-coef* (+ x 1)))) (c2 (ard-fq-m (aref *ai3-coef* (+ x 2))))
         (c3 (ard-fq-m (aref *ai3-coef* (+ x 3)))) (c4 (ard-fq-m (aref *ai3-coef* (+ x 4)))) (c5 (ard-fq-m (aref *ai3-coef* (+ x 5))))
         (c6 (ard-fq-m (aref *ai3-coef* (+ x 6)))) (c7 (ard-fq-m (aref *ai3-coef* (+ x 7)))) (c8 (ard-fq-m (aref *ai3-coef* (+ x 8))))
         (c9 (ard-fq-m (aref *ai3-coef* (+ x 9)))) (c10 (ard-fq-m (aref *ai3-coef* (+ x 10)))) (c11 (ard-fq-m (aref *ai3-coef* (+ x 11))))
         (wa0 (ard-fq-m (aref *al-wet* (+ l 4)))) (wb0 (ard-fq-m (aref *al-wet* (+ l 8))))
         (wa1 (ard-fq-m (aref *al-wet* (+ l 5)))) (wb1 (ard-fq-m (aref *al-wet* (+ l 9))))
         (wa2 (ard-fq-m (aref *al-wet* (+ l 6)))) (wb2 (ard-fq-m (aref *al-wet* (+ l 10))))
         (wa3 (ard-fq-m (aref *al-wet* (+ l 7)))) (wb3 (ard-fq-m (aref *al-wet* (+ l 11)))))
    (declare (type u32 n l y x early cbase ebase ebase-line any-in any-energy)
             (type s32 e2l emax1)
             (type s64 lgain lp2 egain c0 c1 c2 c3 c4 c5 c6 c7 c8 c9 c10 c11 wa0 wb0 wa1 wb1 wa2 wb2 wa3 wb3)
             (type single-float lp1 dry lp0 sh0 sh1 sh2 sh3))
    ;; Silent-block fast path: only when input is all zero, all IIR float states are zero,
    ;; and the full 14-line delay drain horizon has elapsed with zero energy.
    (dotimes (c count)
      (let ((in-off (* (aref *ard-fin* c) n)))
        (declare (type u32 in-off))
        (dotimes (i n)
          (when (/= (aref *ard-buf* (+ in-off i)) 0.0)
            (setq any-in 1)
            (return))))
      (when (/= any-in 0) (return)))
    (when (and (= any-in 0) (= (aref *ai3-tail* e) 0)
               (= lp0 0.0) (= sh0 0.0) (= sh1 0.0) (= sh2 0.0) (= sh3 0.0))
      (when (> n 0)
        (macrolet ((advance-line (ll)
                     `(let* ((llv ,ll)
                             (lim (aref *al-max* llv))
                             (p-in (aref *al-in* llv))
                             (p-out (aref *al-out* llv)))
                        (declare (type u32 llv) (type s32 lim p-in p-out))
                        (if (<= lim 0)
                            (setf (aref *al-in* llv) 0 (aref *al-out* llv) 0)
                            (setf (aref *al-in* llv)
                                  (if (>= p-in lim) (mod (- (the s32 n) 1) lim) (mod (+ p-in (the s32 n)) lim))
                                  (aref *al-out* llv)
                                  (if (>= p-out lim) (mod (- (the s32 n) 1) lim) (mod (+ p-out (the s32 n)) lim)))))))
          (dotimes (j 12) (advance-line (+ l j)))
          (advance-line early)
          (when (= count 6) (advance-line (+ l 12)))))
      (dotimes (c count)
        (let ((in-ch (aref *ard-fin* c))
              (out-ch (aref *ard-fout* c)))
          (declare (type u32 in-ch out-ch))
          (unless (= in-ch out-ch)
            (let ((out-off (* out-ch n)))
              (declare (type u32 out-off))
              (dotimes (i n)
                (setf (aref *ard-buf* (+ out-off i)) 0.0))))))
      (return-from ard-i3dl2-run nil))
    (setq any-energy any-in)
    ;; Precompute normalized early-tap offsets in [0, emax1) and hoisted channel buffer base offsets.
    (let ((e2l-off (rem (- (- e2l) 1) emax1))
          (b0 (aref *al-base* (+ l 0))) (m0l (aref *al-max* (+ l 0))) (i0 (aref *al-in* (+ l 0))) (o0 (aref *al-out* (+ l 0)))
          (b1 (aref *al-base* (+ l 1))) (m1l (aref *al-max* (+ l 1))) (i1 (aref *al-in* (+ l 1))) (o1 (aref *al-out* (+ l 1)))
          (b2 (aref *al-base* (+ l 2))) (m2l (aref *al-max* (+ l 2))) (i2 (aref *al-in* (+ l 2))) (o2 (aref *al-out* (+ l 2)))
          (b3 (aref *al-base* (+ l 3))) (m3l (aref *al-max* (+ l 3))) (i3 (aref *al-in* (+ l 3))) (o3 (aref *al-out* (+ l 3)))
          (b4 (aref *al-base* (+ l 4))) (m4l (aref *al-max* (+ l 4))) (i4 (aref *al-in* (+ l 4))) (o4 (aref *al-out* (+ l 4)))
          (b5 (aref *al-base* (+ l 5))) (m5l (aref *al-max* (+ l 5))) (i5 (aref *al-in* (+ l 5))) (o5 (aref *al-out* (+ l 5)))
          (b6 (aref *al-base* (+ l 6))) (m6l (aref *al-max* (+ l 6))) (i6 (aref *al-in* (+ l 6))) (o6 (aref *al-out* (+ l 6)))
          (b7 (aref *al-base* (+ l 7))) (m7l (aref *al-max* (+ l 7))) (i7 (aref *al-in* (+ l 7))) (o7 (aref *al-out* (+ l 7)))
          (b8 (aref *al-base* (+ l 8))) (m8l (aref *al-max* (+ l 8))) (i8 (aref *al-in* (+ l 8))) (o8 (aref *al-out* (+ l 8)))
          (b9 (aref *al-base* (+ l 9))) (m9l (aref *al-max* (+ l 9))) (i9 (aref *al-in* (+ l 9))) (o9 (aref *al-out* (+ l 9)))
          (b10 (aref *al-base* (+ l 10))) (m10l (aref *al-max* (+ l 10))) (i10 (aref *al-in* (+ l 10))) (o10 (aref *al-out* (+ l 10)))
          (b11 (aref *al-base* (+ l 11))) (m11l (aref *al-max* (+ l 11))) (i11 (aref *al-in* (+ l 11))) (o11 (aref *al-out* (+ l 11)))
          (b12 (aref *al-base* (+ l 12))) (m12l (aref *al-max* (+ l 12))) (i12 (aref *al-in* (+ l 12))) (o12 (aref *al-out* (+ l 12)))
          (me (aref *al-max* early)) (ie (aref *al-in* early)) (oe (aref *al-out* early)))
      (declare (type s32 e2l-off)
               (type u32 b0 b1 b2 b3 b4 b5 b6 b7 b8 b9 b10 b11 b12)
               (type s32 m0l m1l m2l m3l m4l m5l m6l m7l m8l m9l m10l m11l m12l me
                         i0 i1 i2 i3 i4 i5 i6 i7 i8 i9 i10 i11 i12 ie
                         o0 o1 o2 o3 o4 o5 o6 o7 o8 o9 o10 o11 o12 oe))
      (when (< e2l-off 0) (setq e2l-off (+ e2l-off emax1)))
      (dotimes (tap 20)
        (let ((off (rem (- (- (aref *ai3-taps* (+ ebase tap))) 1) emax1)))
          (declare (type s32 off))
          (when (< off 0) (setq off (+ off emax1)))
          (setf (aref *ard-i3-tap-off* tap) off
                (aref *ard-i3-tap-to* tap) (aref *ard-i3-taps* (+ cbase tap)))))
      (dotimes (c count)
        (setf (aref *ard-i3-fin-off* c) (* (aref *ard-fin* c) n)
              (aref *ard-i3-fout-off* c) (* (aref *ard-fout* c) n)))
      (let ((lines *ard-lines*) (abuf *ard-buf*)
            (tap-off *ard-i3-tap-off*) (tap-gq *ard-i3-tap-gains-q*) (tap-to *ard-i3-tap-to*)
            (fin-off *ard-i3-fin-off*) (fout-off *ard-i3-fout-off*)
            (a-xs *ard-xs*) (a-o *ard-o*) (a-ap *ard-ap*)
            (in0 (if (> count 0) (aref *ard-i3-fin-off* 0) 0))
            (in1 (if (> count 1) (aref *ard-i3-fin-off* 1) 0))
            (in2 (if (> count 2) (aref *ard-i3-fin-off* 2) 0))
            (in3 (if (> count 3) (aref *ard-i3-fin-off* 3) 0))
            (in4 (if (> count 4) (aref *ard-i3-fin-off* 4) 0))
            (in5 (if (> count 5) (aref *ard-i3-fin-off* 5) 0))
            (out0 (if (> count 0) (aref *ard-i3-fout-off* 0) 0))
            (out1 (if (> count 1) (aref *ard-i3-fout-off* 1) 0))
            (out2 (if (> count 2) (aref *ard-i3-fout-off* 2) 0))
            (out3 (if (> count 3) (aref *ard-i3-fout-off* 3) 0))
            (out4 (if (> count 4) (aref *ard-i3-fout-off* 4) 0))
            (out5 (if (> count 5) (aref *ard-i3-fout-off* 5) 0))
            (to0 (aref *ard-i3-tap-off* 0)) (to1 (aref *ard-i3-tap-off* 1))
            (to2 (aref *ard-i3-tap-off* 2)) (to3 (aref *ard-i3-tap-off* 3))
            (to4 (aref *ard-i3-tap-off* 4)) (to5 (aref *ard-i3-tap-off* 5))
            (to6 (aref *ard-i3-tap-off* 6)) (to7 (aref *ard-i3-tap-off* 7))
            (to8 (aref *ard-i3-tap-off* 8)) (to9 (aref *ard-i3-tap-off* 9))
            (to10 (aref *ard-i3-tap-off* 10)) (to11 (aref *ard-i3-tap-off* 11))
            (to12 (aref *ard-i3-tap-off* 12)) (to13 (aref *ard-i3-tap-off* 13))
            (to14 (aref *ard-i3-tap-off* 14)) (to15 (aref *ard-i3-tap-off* 15))
            (to16 (aref *ard-i3-tap-off* 16)) (to17 (aref *ard-i3-tap-off* 17))
            (to18 (aref *ard-i3-tap-off* 18)) (to19 (aref *ard-i3-tap-off* 19))
            (any-e (the s64 any-in)))
        (declare (type u32 in0 in1 in2 in3 in4 in5 out0 out1 out2 out3 out4 out5)
                 (type s32 to0 to1 to2 to3 to4 to5 to6 to7 to8 to9 to10 to11 to12 to13 to14 to15 to16 to17 to18 to19)
                 (type s64 any-e))
        ;; Single-wrap early-tap-norm is exact because ein and off are both normalized to [0, emax1).
        (macrolet ((early-tap-norm (ein-var off-expr)
                     `(let ((at (+ ,ein-var ,off-expr)))
                        (declare (type s32 at))
                        (when (>= at emax1) (setq at (- at emax1)))
                        (aref lines (+ ebase-line (the u32 at)))))
                   (tap-v (ein-var off-var gq)
                     `(ard-qm64-m (early-tap-norm ,ein-var ,off-var) ,gq))
                   (line-tick-loc (base lim inv outv vv)
                     `(progn
                        (setf (aref lines (+ ,base (the u32 ,inv))) ,vv)
                        (setq ,inv (+ ,inv 1))
                        (when (>= ,inv ,lim) (setq ,inv 0))
                        (let ((r (aref lines (+ ,base (the u32 ,outv)))))
                          (declare (type s64 r))
                          (setq ,outv (+ ,outv 1))
                          (when (>= ,outv ,lim) (setq ,outv 0))
                          r)))
                   (i3-out-sample (q-expr)
                     `(let* ((q ,q-expr)
                             (v (ard-qf-m q)))
                        (declare (type s64 q) (type single-float v))
                        (setq any-e (logior any-e q))
                        (float (truncate (cond ((< v -8388600.0) -8388600.0)
                                               ((> v 8388600.0) 8388600.0)
                                               (t v)))
                               1.0))))
          (dotimes (i n)
            (let* ((ein (if (and (>= ie 0) (< ie emax1)) ie (mod ie emax1)))
                   (sum 0)
                   (e2l-raw (early-tap-norm ein e2l-off))
                   (late (ard-qm64-m e2l-raw lgain))
                   (oo0 0) (oo1 0) (oo2 0) (oo3 0) (oo4 0) (oo5 0)
                   (xs0 0) (xs1 0) (xs2 0) (xs3 0) (xs4 0) (xs5 0)
                   (f0 0) (f1 0) (f2 0) (f3 0)
                   (m0 0) (m1 0) (m2 0) (m3 0)
                   (ap0 0) (ap1 0) (ap2 0) (ap3 0))
              (declare (type s32 ein)
                       (type s64 sum e2l-raw late oo0 oo1 oo2 oo3 oo4 oo5 xs0 xs1 xs2 xs3 xs4 xs5
                             f0 f1 f2 f3 m0 m1 m2 m3 ap0 ap1 ap2 ap3))
              (setq any-e (logior any-e e2l-raw))
              (when (/= egain 0)
                (cond
                  ((= count 2)
                   ;; Unrolled compile-time tap routing & Q14 gains for stereo (*ard-i3-taps* row 2)
                   (setq oo0 (ard-i64+ (ard-i64+ (ard-i64+ (ard-i64+ (tap-v ein to0 10993) (tap-v ein to1 9998))
                                                           (ard-i64+ (tap-v ein to2 16384) (tap-v ein to7 4048)))
                                                 (ard-i64+ (ard-i64+ (tap-v ein to8 7527) (tap-v ein to9 7376))
                                                           (ard-i64+ (tap-v ein to13 6270) (tap-v ein to14 11938))))
                                       (ard-i64+ (tap-v ein to15 11435) (tap-v ein to16 8952)))
                         oo1 (ard-i64+ (ard-i64+ (ard-i64+ (ard-i64+ (tap-v ein to3 5845) (tap-v ein to4 11200))
                                                           (ard-i64+ (tap-v ein to5 10809) (tap-v ein to6 8509)))
                                                 (ard-i64+ (ard-i64+ (tap-v ein to10 10517) (tap-v ein to11 8991))
                                                           (ard-i64+ (tap-v ein to12 15224) (tap-v ein to17 4024))))
                                       (ard-i64+ (tap-v ein to18 7407) (tap-v ein to19 7215))))
                   (setq oo0 (ard-qm64-m oo0 egain)
                         oo1 (ard-qm64-m oo1 egain)))
                  ((= count 6)
                   ;; Unrolled compile-time tap routing & Q14 gains for 6-ch (*ard-i3-taps* row 6).
                   ;; Row 6 never targets ch 3 directly, so LFE (oo3) is the exact associative s64 sum of all 20 taps.
                   (setq oo2 (tap-v ein to0 10993)
                         oo0 (ard-i64+ (ard-i64+ (ard-i64+ (tap-v ein to1 9998) (tap-v ein to2 16384))
                                                 (ard-i64+ (tap-v ein to13 6270) (tap-v ein to14 11938)))
                                       (ard-i64+ (tap-v ein to15 11435) (tap-v ein to16 8952)))
                         oo1 (ard-i64+ (ard-i64+ (ard-i64+ (tap-v ein to3 5845) (tap-v ein to4 11200))
                                                 (ard-i64+ (tap-v ein to5 10809) (tap-v ein to6 8509)))
                                       (ard-i64+ (ard-i64+ (tap-v ein to10 10517) (tap-v ein to11 8991))
                                                 (tap-v ein to12 15224)))
                         oo4 (ard-i64+ (ard-i64+ (tap-v ein to7 4048) (tap-v ein to8 7527)) (tap-v ein to9 7376))
                         oo5 (ard-i64+ (ard-i64+ (tap-v ein to17 4024) (tap-v ein to18 7407)) (tap-v ein to19 7215))
                         oo3 (ard-i64+ (ard-i64+ (ard-i64+ oo0 oo1) (ard-i64+ oo2 oo4)) oo5))
                   (setq oo0 (ard-qm64-m oo0 egain) oo1 (ard-qm64-m oo1 egain)
                         oo2 (ard-qm64-m oo2 egain) oo3 (ard-qm64-m oo3 egain)
                         oo4 (ard-qm64-m oo4 egain) oo5 (ard-qm64-m oo5 egain)))
                  (t
                   (dotimes (c ard-chans) (setf (aref a-o c) 0))
                   (dotimes (tap 20)
                     (let ((v (ard-qm64-m (early-tap-norm ein (aref tap-off tap)) (aref tap-gq tap)))
                           (to (aref tap-to tap)))
                       (declare (type s64 v) (type u32 to))
                       (setf (aref a-o to) (ard-i64+ (aref a-o to) v))))
                   (dotimes (c count) (setf (aref a-o c) (ard-qm64-m (aref a-o c) egain))))))
              (cond
                ((= count 2)
                 (setq xs0 (ard-sat32-m (aref abuf (+ in0 i)))
                       xs1 (ard-sat32-m (aref abuf (+ in1 i)))
                       sum (ard-i64+ (ash xs0 14) (ash xs1 14))))
                ((= count 6)
                 (setq xs0 (ard-sat32-m (aref abuf (+ in0 i)))
                       xs1 (ard-sat32-m (aref abuf (+ in1 i)))
                       xs2 (ard-sat32-m (aref abuf (+ in2 i)))
                       xs3 (ard-sat32-m (aref abuf (+ in3 i)))
                       xs4 (ard-sat32-m (aref abuf (+ in4 i)))
                       xs5 (ard-sat32-m (aref abuf (+ in5 i)))
                       sum (ash (ard-i64+ (ard-i64+ (ard-i64+ xs0 xs1) (ard-i64+ xs2 xs3))
                                          (ard-i64+ xs4 xs5))
                                14)))
                (t
                 (dotimes (c count)
                   (let ((xs (ard-sat32-m (aref abuf (+ (aref fin-off c) i)))))
                     (declare (type s64 xs))
                     (setf (aref a-xs c) xs)
                     (setq sum (ard-i64+ sum (ash xs 14)))))))
              (setq lp0 (ard-qf-m (ard-i64+ (ard-qm64-m sum lp2) (ard-fq-m (* lp0 lp1)))))
              (let ((lp0-q (ard-fq-m lp0)))
                (declare (type s64 lp0-q))
                (setq any-e (logior any-e lp0-q (logand (f32-bits lp0) #x7FFFFFFF)))
                (line-tick-loc ebase-line me ie oe lp0-q))
              (macrolet ((shelf (bv ov fvar shv ca cb cc)
                           `(let* ((rd (aref lines (+ ,bv (the u32 ,ov))))
                                   (f (ard-i64+ (ard-qm64-m rd ,ca) (ard-fq-m ,shv))))
                              (declare (type s64 rd f))
                              (setq ,fvar f
                                    ,shv (ard-qf-m (ard-i64+ (ard-qm64-m f ,cc) (ard-qm64-m rd ,cb)))
                                    any-e (logior any-e rd f (logand (f32-bits ,shv) #x7FFFFFFF))))))
                (shelf b0 o0 f0 sh0 c0 c1 c2) (shelf b1 o1 f1 sh1 c3 c4 c5)
                (shelf b2 o2 f2 sh2 c6 c7 c8) (shelf b3 o3 f3 sh3 c9 c10 c11))
              (setq m0 (ard-i64+ (ard-i64+ f1 f2) late)
                    m1 (ard-i64+ (ard-i64- (ard-i64-neg f0) f3) late)
                    m2 (ard-i64+ (ard-i64- f0 f3) late)
                    m3 (ard-i64+ (ard-i64- f1 f2) late))
              (macrolet ((ap (fb fm fi fo d0b d0m d0i d0o d1b d1m d1i d1o mvar apvar w0 w1)
                           `(let* ((h0 (aref lines (+ ,d0b (the u32 ,d0o))))
                                   (mixed (ard-i64- ,mvar (ard-qm64-m h0 ,w0)))
                                   (a (ard-i64+ (line-tick-loc ,d0b ,d0m ,d0i ,d0o mixed) (ard-qm64-m mixed ,w0)))
                                   (h1 (aref lines (+ ,d1b (the u32 ,d1o)))))
                              (declare (type s64 h0 mixed a h1))
                              (setq any-e (logior any-e h0 mixed a h1))
                              (setq mixed (ard-i64- a (ard-qm64-m h1 ,w1)))
                              (setq ,apvar (ard-i64+ (line-tick-loc ,d1b ,d1m ,d1i ,d1o mixed) (ard-qm64-m mixed ,w1)))
                              (setq any-e (logior any-e mixed ,apvar))
                              (line-tick-loc ,fb ,fm ,fi ,fo ,apvar))))
                (ap b0 m0l i0 o0 b4 m4l i4 o4 b8 m8l i8 o8 m0 ap0 wa0 wb0)
                (ap b1 m1l i1 o1 b5 m5l i5 o5 b9 m9l i9 o9 m1 ap1 wa1 wb1)
                (ap b2 m2l i2 o2 b6 m6l i6 o6 b10 m10l i10 o10 m2 ap2 wa2 wb2)
                (ap b3 m3l i3 o3 b7 m7l i7 o7 b11 m11l i11 o11 m3 ap3 wa3 wb3))
              (cond
                ((= count 2)
                 (setf (aref abuf (+ out0 i)) (i3-out-sample (ard-i64+ (ard-i64+ oo0 ap0) (ard-fq-m (* dry (float xs0 1.0)))))
                       (aref abuf (+ out1 i)) (i3-out-sample (ard-i64+ (ard-i64+ oo1 ap1) (ard-fq-m (* dry (float xs1 1.0)))))))
                ((= count 6)                    ; as the reverb's: centre through its line at half, backs after
                 (let ((cv (line-tick-loc b12 m12l i12 o12 (ard-qm64-m (ard-i64- ap2 ap3) 8192))))
                   (declare (type s64 cv))
                   (setq any-e (logior any-e cv))
                   (setf (aref abuf (+ out0 i)) (i3-out-sample (ard-i64+ (ard-i64+ oo0 ap0) (ard-fq-m (* dry (float xs0 1.0)))))
                         (aref abuf (+ out1 i)) (i3-out-sample (ard-i64+ (ard-i64+ oo1 ap1) (ard-fq-m (* dry (float xs1 1.0)))))
                         (aref abuf (+ out2 i)) (i3-out-sample (ard-i64+ (ard-i64+ oo2 cv)  (ard-fq-m (* dry (float xs2 1.0)))))
                         (aref abuf (+ out3 i)) (i3-out-sample (ard-i64+ (ard-i64+ oo3 ap3) (ard-fq-m (* dry (float xs3 1.0)))))
                         (aref abuf (+ out4 i)) (i3-out-sample (ard-i64+ (ard-i64+ oo4 ap2) (ard-fq-m (* dry (float xs4 1.0)))))
                         (aref abuf (+ out5 i)) (i3-out-sample (ard-i64+ (ard-i64+ oo5 ap3) (ard-fq-m (* dry (float xs5 1.0))))))))
                (t
                 (when (= egain 0) (dotimes (c count) (setf (aref a-o c) 0)))
                 (setf (aref a-ap 0) ap0 (aref a-ap 1) ap1
                       (aref a-ap 2) ap2 (aref a-ap 3) ap3)
                 (dotimes (c count)
                   (setf (aref abuf (+ (aref fout-off c) i))
                         (i3-out-sample (ard-i64+ (ard-i64+ (aref a-o c) (aref a-ap c))
                                                  (ard-fq-m (* dry (float (aref a-xs c) 1.0)))))))))))
          (setq any-energy (if (/= any-e 0) 1 0))))
      (setf (aref *al-in* (+ l 0)) i0 (aref *al-out* (+ l 0)) o0
            (aref *al-in* (+ l 1)) i1 (aref *al-out* (+ l 1)) o1
            (aref *al-in* (+ l 2)) i2 (aref *al-out* (+ l 2)) o2
            (aref *al-in* (+ l 3)) i3 (aref *al-out* (+ l 3)) o3
            (aref *al-in* (+ l 4)) i4 (aref *al-out* (+ l 4)) o4
            (aref *al-in* (+ l 5)) i5 (aref *al-out* (+ l 5)) o5
            (aref *al-in* (+ l 6)) i6 (aref *al-out* (+ l 6)) o6
            (aref *al-in* (+ l 7)) i7 (aref *al-out* (+ l 7)) o7
            (aref *al-in* (+ l 8)) i8 (aref *al-out* (+ l 8)) o8
            (aref *al-in* (+ l 9)) i9 (aref *al-out* (+ l 9)) o9
            (aref *al-in* (+ l 10)) i10 (aref *al-out* (+ l 10)) o10
            (aref *al-in* (+ l 11)) i11 (aref *al-out* (+ l 11)) o11
            (aref *al-in* early) ie (aref *al-out* early) oe)
      (when (= count 6)
        (setf (aref *al-in* (+ l 12)) i12 (aref *al-out* (+ l 12)) o12)))
    (if (or (/= any-energy 0)
            (/= lp0 0.0) (/= sh0 0.0) (/= sh1 0.0) (/= sh2 0.0) (/= sh3 0.0))
        (setf (aref *ai3-tail* e) (ard-i3-drain-samples e))
        (let ((rem-tail (aref *ai3-tail* e)))
          (declare (type u32 rem-tail))
          (setf (aref *ai3-tail* e) (if (> rem-tail n) (- rem-tail n) 0))))
    (setf (aref *ai3-lp0* e) lp0
          (aref *ai3-shelf* (+ y 0)) sh0
          (aref *ai3-shelf* (+ y 1)) sh1
          (aref *ai3-shelf* (+ y 2)) sh2
          (aref *ai3-shelf* (+ y 3)) sh3))
  nil)

(defun ard-fx-i3dl2 (k m e)
  "I3DL2 reverb E on mix M of slot K: inputs 0, outputs 6, channels 0xE, its state 0x48, as the reverb's"
  (declare (type u32 k m e))
  (let ((count (ard-fx16 e #xE)))
    (declare (type u32 count))
    (when (and (ard-channels-ok count) (ard-fx-buffers k m e count))
      (when (/= (aref *ae-on* e) 0)
        (if (or (= (aref *ae-made* e) 0) (= (ard-fx e #x48) ard-param-initialized))
            (ard-i3dl2-init e)
            (when (= (ard-fx e #x48) ard-param-updating) (ard-i3dl2-params e))))
      (if (or (= (aref *ae-on* e) 0) (= (aref *ae-made* e) 0))
          (ard-fx-pass count (aref *ard-frame* k))
          (ard-i3dl2-run k e count))))
  nil)

;;; the compressor (Eden's CompressorInfo and CompressorCommand), from revision 9

(defun ard-db-gain (db)
  (declare (type single-float db))
  (let ((x (* (/ db 20.0) 3.3219)))
    (declare (type single-float x))
    (expt 2.0 (* (- x (float (truncate x) 1.0)) 0.69315))))

(defun ard-compressor-params (e)
  "compressor E's gains from its threshold 0x14, ratio 0x18, release 0x28, output gain 0x30 and makeup 0x35"
  (declare (type u32 e))
  (let ((threshold (bits-f32 (ard-fx32 e #x14))) (ratio (/ 1.0 (bits-f32 (ard-fx32 e #x18)))) (makeup 0.0))
    (declare (type single-float threshold ratio makeup))
    (when (/= (ard-fx e #x35) 0) (setq makeup (- (* (* threshold 0.5) (- ratio 1.0)) 3.0)))
    (setf (aref *acp-rate* e) (bits-f32 (ard-fx32 e #x28))
          (aref *acp-out* e) (ard-db-gain (+ (bits-f32 (ard-fx32 e #x30)) makeup))
          (aref *acp-knee* e) (/ (- 1.0 ratio) 6.0)
          (aref *acp-khi* e) (+ threshold 1.5)
          (aref *acp-klo* e) (- threshold 1.5)))
  nil)

(defun ard-fx-compressor (k m e)
  "compressor E on mix M of slot K: inputs 0, outputs 6, channels 0xE, its state 0x34, detector 0x24, attack 0x28
   and release 0x2C. A detector of the mean power gives a level in dB, and a gain over the knee follows it"
  (declare (type u32 k m e))
  (let ((count (ard-fx16 e #xE)) (n (aref *ard-frame* k)) (ok t))
    (declare (type u32 count n))
    (when (ard-channels-ok count)
      (dotimes (c count)
        (let ((in (ard-mixbuf m (ard-fx e c))) (out (ard-mixbuf m (ard-fx e (+ 6 c)))))
          (declare (type s32 in out))
          (setf (aref *ard-fin* c) in (aref *ard-fout* c) out)
          (when (or (< in 0) (< out 0)) (setq ok nil))))
      (when ok
        (when (/= (aref *ae-on* e) 0)
          (if (or (= (aref *ae-made* e) 0) (= (ard-fx e #x34) ard-param-initialized))
              (progn
                (setf (aref *ae-made* e) 1 (aref *acp-det* e) 0.0 (aref *acp-held* e) 1.0 (aref *acp-gain* e) 1.0)
                (ard-compressor-params e))
              (when (= (ard-fx e #x34) ard-param-updating) (ard-compressor-params e))))
        (if (or (= (aref *ae-on* e) 0) (= (aref *ae-made* e) 0))
            (ard-fx-pass count n)
            (let ((threshold (bits-f32 (ard-fx32 e #x14))) (ratio (bits-f32 (ard-fx32 e #x18)))
                  (detector (aref *acp-det* e)))
              (declare (type single-float threshold ratio detector))
              (dotimes (i n)
                (let ((power 0.0) (level -100.0) (target 0.0) (held 0.0))
                  (declare (type single-float power level target held))
                  (dotimes (c count)
                    (let ((v (ard-sat32 (aref *ard-buf* (+ (* (aref *ard-fin* c) n) i)))))
                      (declare (type s64 v))
                      (setf (aref *ard-xs* c) v)
                      (setq power (+ power (float (* v v) 1.0)))))
                  (setq detector (+ detector (* (bits-f32 (ard-fx32 e #x24))
                                                (- (/ power (float count 1.0)) (aref *acp-det* e)))))
                  (when (>= (float detector 1d0) 1d-10)
                    (setq level (* (log detector 10) 10.0) target 1.0))
                  (when (>= level (aref *acp-klo* e))
                    (setq target (ard-db-gain (if (>= level (aref *acp-khi* e))
                                                  (* (- (/ 1.0 ratio) 1.0) (- level threshold))
                                                  (* (* (- level (aref *acp-klo* e)) (- level (aref *acp-klo* e)))
                                                     (- (aref *acp-knee* e)))))))
                  (setq held target)
                  (setf (aref *acp-rate* e) (bits-f32 (ard-fx32 e #x28)))
                  (when (<= (- (aref *acp-held* e) target) 0.08)
                    (setf (aref *acp-rate* e) (bits-f32 (ard-fx32 e #x2C)))
                    (when (and (>= (- (aref *acp-held* e) target) -0.08)
                               (>= (abs (- (aref *acp-gain* e) target)) 0.001))
                      (setq held (aref *acp-held* e))))
                  (setf (aref *acp-held* e) held
                        (aref *acp-gain* e)
                        (+ (aref *acp-gain* e) (* (- target (aref *acp-gain* e)) (aref *acp-rate* e))))
                  (dotimes (c count)
                    (setf (aref *ard-buf* (+ (* (aref *ard-fout* c) n) i))
                          (float (truncate (* (* (float (aref *ard-xs* c) 1.0) (aref *acp-gain* e)) (aref *acp-out* e)))
                                 1.0)))))
              (setf (aref *acp-det* e) detector))))))
  nil)

(defun ard-mix-effects (k id)
  "the effects of mix ID of slot K in their process order (ScarletNX's mix_effects)"
  (declare (type u32 k id))
  (let ((m (ard-mix k id)) (none (* ard-slots ard-effects)) (done 0) (ran 0) (more t))
    (declare (type u32 m none done ran))
    (loop while more do
      (let ((next none))
        (declare (type u32 next))
        (dotimes (i (aref *ard-neffects* k))
          (let ((e (+ (* k ard-effects) i)))
            (declare (type u32 e))
            (when (and (/= (aref *ae-type* e) 0) (= (aref *ae-mix* e) id) (>= (aref *ae-order* e) done)
                       (or (= next none) (< (aref *ae-order* e) (aref *ae-order* next))))
              (setq next e))))
        (if (= next none)
            (setq more nil)
            (let ((type (aref *ae-type* next)))
              (declare (type u32 type))
              (setq ran 1)
              (cond ((= type ard-fx-aux) (ard-aux k m next))
                    ((= type ard-fx-capture) (ard-capture k m next))
                    ((= type ard-fx-mix) (ard-fx-mixer k m next))
                    ((= type ard-fx-limiter) (ard-fx-limiter k m next))
                    ((= type ard-fx-biquad)
                     (ard-fx-biquad k m next)
                     (setf (ard-fx next (ard-biquad-state-at k)) ard-param-updated))
                    ((= type ard-fx-delay) (ard-fx-delay k m next) (setf (ard-fx next #x34) ard-param-updated))
                    ((= type ard-fx-reverb) (ard-fx-reverb k m next) (setf (ard-fx next #x40) ard-param-updated))
                    ((= type ard-fx-i3dl2) (ard-fx-i3dl2 k m next) (setf (ard-fx next #x48) ard-param-updated))
                    ((= type ard-fx-compressor)
                     (ard-fx-compressor k m next)
                     (setf (ard-fx next #x34) ard-param-updated))
                    (t (ard-effect-said type)))
              ;; past the last order, the order wraps: no more
              (setq done (wrap 32 (+ (aref *ae-order* next) 1)))
              (when (= done 0) (setq more nil))))))
    (when (/= ran 0)
      (let ((off (aref *am-offset* m)) (bnz *ard-buf-nz*))
        (declare (type u32 off))
        (dotimes (b (aref *am-buffers* m))
          (setf (aref bnz (+ off b)) 1)))))
  nil)

;;; ---- the mixes and the sinks in a frame (ScarletNX's sort_mixes, mix_to_splitter, sink_frame) ------------

(defun ard-tsort (k)
  "with splitters, Eden's depth-first sort (NodeStates::Tsort) of slot K's mixes into *ARD-ORDER*, the final mix
   first -> how many, or -1 for a cycle"
  (declare (type u32 k))
  (let* ((nmix (aref *ard-nmix* k)) (sp 0) (done 0) (ok t))
    (declare (type u32 nmix sp done))
    (dotimes (i nmix) (setf (aref *ard-seen* i) 0))
    (dotimes (node nmix)
      (when ok
        (when (= (aref *ard-seen* node) 0) (setf (aref *ard-stack* sp) node) (setq sp (+ sp 1)))
        (loop while (and ok (> sp 0)) do
          (let ((cur (aref *ard-stack* (- sp 1))))
            (declare (type u32 cur))
            (cond ((= (aref *ard-seen* cur) 2) (setq sp (- sp 1)))
                  ((= (aref *ard-seen* cur) 1)           ; its edges done: it comes after all it feeds
                   (setf (aref *ard-seen* cur) 2 (aref *ard-order* done) cur)
                   (setq done (+ done 1) sp (- sp 1)))
                  (t
                   (setf (aref *ard-seen* cur) 1)
                   (let ((m (ard-mix k cur)))
                     (declare (type u32 m))
                     (dotimes (e nmix) (setf (aref *ard-seen* (+ nmix e)) 0))
                     (when (/= (aref *am-in-use* m) 0)
                       (if (< (aref *am-dest* m) nmix)
                           (setf (aref *ard-seen* (+ nmix (aref *am-dest* m))) 1)
                           (when (= (aref *am-dest* m) ard-unused-mix)
                             (ard-each-dest (d j k (aref *am-dest-split* m) 0 1)
                               (when (< (aref *ad-mix* d) nmix)
                                 (setf (aref *ard-seen* (+ nmix (aref *ad-mix* d))) 1))))))
                     (dotimes (e nmix)
                       (when (and ok (/= (aref *ard-seen* (+ nmix e)) 0) (/= (aref *ard-seen* e) 2))
                         (cond ((= (aref *ard-seen* e) 1) (setq ok nil))
                               ((>= sp (* nmix (+ nmix 1))) (setq ok nil))
                               (t (setf (aref *ard-stack* sp) e) (setq sp (+ sp 1)))))))))))))
    (if (not ok)
        -1
        (progn
          ;; the search finishes the final mix first
          (let ((a 0) (b (if (> done 0) (- done 1) 0)))
            (declare (type u32 a b))
            (loop while (< a b) do
              (let ((tv (aref *ard-order* a)))
                (declare (type u32 tv))
                (setf (aref *ard-order* a) (aref *ard-order* b) (aref *ard-order* b) tv))
              (setq a (+ a 1) b (- b 1))))
          done))))

(defun ard-sort (k)
  "the mixes of slot K that reach the final mix, farthest first, into *ARD-ORDER*, and their buffers in that order
   (Eden's MixContext::SortInfo and CalcMixBufferOffset) -> how many"
  (declare (type u32 k))
  (let ((nmix (aref *ard-nmix* k)) (n 0) (sorted nil))
    (declare (type u32 nmix n))
    (when (ard-splitters-on k)
      (let ((r (ard-tsort k)))
        (declare (type s32 r))
        (if (>= r 0)
            (let ((offset 0))
              (declare (type u32 offset))
              (setq n r sorted t)
              (dotimes (i n)
                (let ((m (ard-mix k (aref *ard-order* i))))
                  (declare (type u32 m))
                  (setf (aref *am-distance* m) -1)
                  (when (and (/= (aref *am-in-use* m) 0) (<= (+ offset (aref *am-buffers* m)) (aref *ard-buffers* k)))
                    (setf (aref *am-distance* m) 0 (aref *am-offset* m) offset)
                    (setq offset (+ offset (aref *am-buffers* m)))))))
            (setq *ard-warn-bits* (logior *ard-warn-bits* 32)))))
    (unless sorted
      (setq n 0)
      (dotimes (i nmix)
        (let ((m (ard-mix k i)))
          (declare (type u32 m))
          (setf (aref *am-distance* m) -1)
          (when (/= (aref *am-in-use* m) 0)
            (let ((d 0) (id i))
              (declare (type s32 d) (type u32 id))
              (loop while (and (>= d 0) (/= id 0)) do
                (if (or (>= d nmix) (>= id nmix) (= (aref *am-in-use* (ard-mix k id)) 0))
                    (setq d -1)
                    (setq id (aref *am-dest* (ard-mix k id)) d (+ d 1))))
              (when (>= d 0)
                (setf (aref *am-distance* m) d (aref *ard-order* n) i)
                (setq n (+ n 1)))))))
      ;; farthest first; a stable insertion sort keeps equal ones in mix order
      (loop for a from 1 below n do
        (loop for b from a above 0
              while (< (aref *am-distance* (ard-mix k (aref *ard-order* (- b 1))))
                       (aref *am-distance* (ard-mix k (aref *ard-order* b))))
              do (let ((tv (aref *ard-order* b)))
                   (declare (type u32 tv))
                   (setf (aref *ard-order* b) (aref *ard-order* (- b 1)) (aref *ard-order* (- b 1)) tv))))
      (let ((offset 0))
        (declare (type u32 offset))
        (dotimes (i n)
          (let ((m (ard-mix k (aref *ard-order* i))))
            (declare (type u32 m))
            (if (> (+ offset (aref *am-buffers* m)) (aref *ard-buffers* k))
                (setf (aref *am-distance* m) -1)    ; more buffers than the renderer opened: not mixed
                (progn (setf (aref *am-offset* m) offset) (setq offset (+ offset (aref *am-buffers* m)))))))))
    n))

(defun ard-mix-to-splitter (k m)
  "submix M through its splitter: buffer i mod its count to destination i, not ramped (Eden's GenerateMixCommands)"
  (declare (type u32 k m))
  (let ((n (aref *ard-frame* k)) (nb (aref *am-buffers* m)))
    (declare (type u32 n nb))
    (when (/= nb 0)
      (ard-each-dest (d j k (aref *am-dest-split* m) 0 1)
        (let ((dm (ard-dest-mix k d)))
          (declare (type s32 dm))
          (when (>= dm 0)
            (let ((src-b (+ (aref *am-offset* m) (mod j nb)))
                  (abuf *ard-buf*) (bnz *ard-buf-nz*))
              (declare (type u32 src-b))
              (if (and (= (aref bnz src-b) 0)
                       (= (aref *ad-bq-on* (* d 2)) 0)
                       (= (aref *ad-bq-on* (+ (* d 2) 1)) 0))
                  (setf (aref *ad-bq-was-on* (* d 2)) 0
                        (aref *ad-bq-was-on* (+ (* d 2) 1)) 0)
                  (let ((src (ard-dest-filter k d (* src-b n))))
                    (declare (type u32 src))
                    (unless (ard-buf-zero-p src n)
                      (dotimes (b (aref *am-buffers* dm))
                        (let* ((g (* (aref *am-volume* m) (aref *ad-vol* (+ (* d ard-outs) b))))
                               (dst-b (+ (aref *am-offset* dm) b))
                               (dst (* dst-b n)))
                          (declare (type single-float g) (type u32 dst-b dst))
                          (unless (= g 0.0)
                            (setf (aref bnz dst-b) 1)
                            (dotimes (i n)
                              (setf (aref abuf (+ dst i))
                                    (+ (aref abuf (+ dst i)) (* (aref abuf (+ src i)) g))))))))))))))))
  nil)

(defun ard-mixbuf (m index)
  "buffer INDEX (a signed byte) of mix M -> its first sample in the frame's buffers / the frame's length, or -1"
  (declare (type u32 m index))
  (let ((i (sext 8 index)))
    (declare (type s32 i))
    (if (or (< i 0) (>= i (aref *am-buffers* m))) -1 (+ (aref *am-offset* m) i))))

(defun ard-sink (k x device)
  "sink X (an index) of slot K for a frame: a device sink's channels of the final mix to the slot's stereo (DEVICE
   1: the first one), or a circular buffer sink's into its ring in guest memory -> 1 when it wrote the stereo"
  (declare (type u32 k x device))
  (let ((f (ard-mix k 0)) (n (aref *ard-frame* k)) (p (* x #x120)) (wrote 0))
    (declare (type u32 f n p wrote))
    (if (= (aref *ak-type* x) ard-sink-device)
        ;; name 0, input count 0x100, inputs 0x104, downmix 0x10B, coefficients 0x10C
        (let ((count (logior (aref *ak-p* (+ p #x100)) (ash (aref *ak-p* (+ p #x101)) 8)
                             (ash (aref *ak-p* (+ p #x102)) 16) (ash (aref *ak-p* (+ p #x103)) 24)))
              (ok t))
          (declare (type u32 count))
          (when (and (/= count 0) (<= count ard-chans) (= device 1))
            (dotimes (c count) (when (< (ard-mixbuf f (aref *ak-p* (+ p #x104 c))) 0) (setq ok nil)))
            (when ok
              (let ((c0 1.0) (c1 0.707) (c2 0.251) (c3 0.707)
                    (in0 (* (ard-mixbuf f (aref *ak-p* (+ p #x104))) n))
                    (in1 (if (>= count 2) (* (ard-mixbuf f (aref *ak-p* (+ p #x105))) n) 0))
                    (in2 (if (>= count 6) (* (ard-mixbuf f (aref *ak-p* (+ p #x106))) n) 0))
                    (in3 (if (>= count 6) (* (ard-mixbuf f (aref *ak-p* (+ p #x107))) n) 0))
                    (in4 (if (>= count 6) (* (ard-mixbuf f (aref *ak-p* (+ p #x108))) n) 0))
                    (in5 (if (>= count 6) (* (ard-mixbuf f (aref *ak-p* (+ p #x109))) n) 0))
                    (sbase (* k 2048)) (abuf *ard-buf*) (stereo *ard-stereo*))
                (declare (type single-float c0 c1 c2 c3) (type u32 in0 in1 in2 in3 in4 in5 sbase))
                (when (/= (aref *ak-p* (+ p #x10B)) 0)
                  (macrolet ((coef (o) `(bits-f32 (logior (aref *ak-p* (+ p ,o)) (ash (aref *ak-p* (+ p ,o 1)) 8)
                                                          (ash (aref *ak-p* (+ p ,o 2)) 16)
                                                          (ash (aref *ak-p* (+ p ,o 3)) 24)))))
                    (setq c0 (coef #x10C) c1 (coef #x110) c2 (coef #x114) c3 (coef #x118))))
                (cond
                  ((>= count 6)                 ; front left, front right, centre, LFE, back left, back right
                   (dotimes (i n)
                     (let* ((mid (+ (* (aref abuf (+ in2 i)) c1) (* (aref abuf (+ in3 i)) c2)))
                            (l (+ (+ (* (aref abuf (+ in0 i)) c0) mid) (* (aref abuf (+ in4 i)) c3)))
                            (r (+ (+ (* (aref abuf (+ in1 i)) c0) mid) (* (aref abuf (+ in5 i)) c3))))
                       (declare (type single-float mid l r))
                       (setf (aref stereo (+ sbase (* i 2))) (ard-sat16-m l)
                             (aref stereo (+ sbase (* i 2) 1)) (ard-sat16-m r)))))
                  ((>= count 2)
                   (dotimes (i n)
                     (setf (aref stereo (+ sbase (* i 2))) (ard-sat16-m (aref abuf (+ in0 i)))
                           (aref stereo (+ sbase (* i 2) 1)) (ard-sat16-m (aref abuf (+ in1 i))))))
                  (t
                   (dotimes (i n)
                     (let ((s (ard-sat16-m (aref abuf (+ in0 i)))))
                       (declare (type s16 s))
                       (setf (aref stereo (+ sbase (* i 2))) s
                             (aref stereo (+ sbase (* i 2) 1)) s)))))
                (setq wrote 1)))))
        (when (= (aref *ak-type* x) ard-sink-circular)
          ;; address 0, size 8, input count 0xC, inputs 0x1C: a frame is each input in turn, n samples of 16 bits
          ;; apiece (Eden's CircularBufferSinkCommand)
          (macrolet ((p32 (o) `(logior (aref *ak-p* (+ p ,o)) (ash (aref *ak-p* (+ p ,o 1)) 8)
                                       (ash (aref *ak-p* (+ p ,o 2)) 16) (ash (aref *ak-p* (+ p ,o 3)) 24))))
            (let ((addr (logior (p32 0) (ash (p32 4) 32))) (size (p32 8)) (count (p32 #xC)) (abuf *ard-buf*))
              (declare (type u64 addr) (type u32 size count))
              (when (and (/= addr 0) (/= size 0) (<= count ard-chans))
                (let ((pos (aref *ak-pos* x)))
                  (declare (type u64 pos))
                  (dotimes (c count)
                    (let ((b (ard-mixbuf f (aref *ak-p* (+ p #x1C c)))))
                      (declare (type s32 b))
                      (when (<= (+ pos (* n 2)) size)
                        (let ((done 0) (src (if (< b 0) 0 (* b n))))
                          (declare (type u32 done src))
                          (loop while (< done n) do
                            (let* ((cur (+ addr pos (ash (the u64 done) 1)))
                                   (rem (- n done))
                                   (chunk (if (= (logand (wrap 32 cur) 1) 0)
                                              (min rem (ash (- 4096 (logand (wrap 32 cur) 4095)) -1))
                                              rem))
                                   (sp (if (<= chunk #x7FFFFFFF) (ard-wmem-span cur (ash chunk 1)) 0)))
                              (declare (type u64 cur sp) (type u32 rem chunk))
                              (if (/= sp 0)
                                  (if (< b 0)
                                      (dotimes (i chunk) (span-write 16 (+ sp (ash (the u64 i) 1)) 0))
                                      (dotimes (i chunk)
                                        (span-write 16 (+ sp (ash (the u64 i) 1))
                                                    (ldb (byte 16 0) (ard-sat16-m (aref abuf (+ src done i)))))))
                                  (dotimes (i chunk)
                                    (ard-w16 (+ cur (ash (the u64 i) 1))
                                             (ldb (byte 16 0) (if (< b 0) 0 (ard-sat16-m (aref abuf (+ src done i))))))))
                              (setq done (+ done chunk))))))
                      (setq pos (+ pos (* n 2)))
                      (when (>= pos size) (setq pos 0)))))
                (setf (aref *ak-last2* x) (aref *ak-last* x) (aref *ak-last* x) (aref *ak-pos* x)
                      (aref *ak-pos* x) (mod (wrap 32 (+ (aref *ak-pos* x) (* count n 2))) size)))))))
    wrote))

;; a frame of the renderer in slot K (ScarletNX's audren_frame): the mixes sorted, each voice in use with wave
;; buffers prepared and played, the submixes into their destinations, the final mix's volume, then the device
;; sinks and the circular buffer sinks
(defun ard-frame (k)
  (declare (type u32 k))
  (let* ((n (aref *ard-frame* k)) (nsorted 0) (device 0))
    (declare (type u32 n nsorted device))
    (let ((nbufs (aref *ard-buffers* k)) (abuf *ard-buf*) (bnz *ard-buf-nz*))
      (declare (type u32 nbufs))
      (dotimes (b nbufs) (setf (aref bnz b) 0))
      (dotimes (i (* (+ nbufs ard-chans) n)) (setf (aref abuf i) 0.0)))
    (setq nsorted (ard-sort k))
    (dotimes (i (aref *ard-nvoices* k))
      (let ((v (+ (* k ard-voices) i)))
        (declare (type u32 v))
        (when (and (/= (aref *av-in-use* v) 0) (/= (aref *av-wave-count* v) 0) (ard-prepare k v))
          (ard-play k v))))
    ;; the destinations that voices sent through ramp from here next frame
    (dotimes (j (aref *ard-ndest* k))
      (let ((d (+ (aref *ard-dbase* k) j)))
        (declare (type u32 d))
        (when (and (/= (aref *ad-in-use* d) 0) (/= (aref *ad-need* d) 0))
          (dotimes (b ard-outs) (setf (aref *ad-prev* (+ (* d ard-outs) b)) (aref *ad-vol* (+ (* d ard-outs) b)))))
        (setf (aref *ad-need* d) 0)))
    (dotimes (o nsorted)
      (let* ((id (aref *ard-order* o)) (m (ard-mix k id)))
        (declare (type u32 id m))
        (when (>= (aref *am-distance* m) 0)
          (ard-mix-effects k id)
          (cond ((= id 0)                             ; the final mix: its volume
                 (let ((vol (aref *am-volume* m)))
                   (declare (type single-float vol))
                   (unless (= vol 1.0)
                     (dotimes (b (aref *am-buffers* m))
                       (let ((x (* (+ (aref *am-offset* m) b) n)))
                         (declare (type u32 x))
                         (dotimes (i n)
                           (setf (aref *ard-buf* (+ x i)) (* (aref *ard-buf* (+ x i)) vol))))))))
                ((= (aref *am-dest* m) ard-unused-mix)
                 (when (ard-splitters-on k) (ard-mix-to-splitter k m)))
                ((and (< (aref *am-dest* m) (aref *ard-nmix* k))
                      (>= (aref *am-distance* (ard-mix k (aref *am-dest* m))) 0))
                 (let ((d (ard-mix k (aref *am-dest* m))) (abuf *ard-buf*) (bnz *ard-buf-nz*))
                   (declare (type u32 d))
                   (dotimes (a (aref *am-buffers* m))
                     (let* ((src-b (+ (aref *am-offset* m) a))
                            (src (* src-b n)))
                       (declare (type u32 src-b src))
                       (when (/= (aref bnz src-b) 0)
                         (dotimes (b (aref *am-buffers* d))
                           (let* ((g (* (aref *am-volume* m) (aref *am-vol* (+ (* m 576) (* a ard-outs) b))))
                                  (dst-b (+ (aref *am-offset* d) b))
                                  (dst (* dst-b n)))
                             (declare (type single-float g) (type u32 dst-b dst))
                             (unless (= g 0.0)
                               (setf (aref bnz dst-b) 1)
                               (dotimes (i n)
                                 (setf (aref abuf (+ dst i))
                                       (+ (aref abuf (+ dst i)) (* (aref abuf (+ src i)) g))))))))))))))))
    (when (>= (aref *am-distance* (ard-mix k 0)) 0)
      (dotimes (i (aref *ard-nsinks* k))
        (let ((x (+ (* k ard-sinks) i)))
          (declare (type u32 x))
          (when (and (/= (aref *ak-in-use* x) 0) (= (aref *ak-type* x) ard-sink-device))
            (when (= (ard-sink k x (if (= device 0) 1 0)) 1) (setq device 1)))))
      (dotimes (i (aref *ard-nsinks* k))
        (let ((x (+ (* k ard-sinks) i)))
          (declare (type u32 x))
          (when (and (/= (aref *ak-in-use* x) 0) (= (aref *ak-type* x) ard-sink-circular))
            (ard-sink k x 0)))))
    (setf (aref *ard-device* k) device))
  nil)

;; the host's share of an audio tick: each slot whose device sink wrote this frame, linearly resampled to 48 kHz
;; when its sample rate differs, summed and scaled by IAudioDevice volume (*AUDIO-VOLUME*), to lib's AUDIO-PUT.
(declaim (type u32 *ard-host-n*))
(defparameter *ard-host-n* 0)
(defun ard-host-begin () (setq *ard-host-n* 0) nil)
(defun ard-host-add (k)
  (declare (type u32 k))
  (when (/= (aref *ard-device* k) 0)
    (let ((n (aref *ard-frame* k))
          (rate (aref *ard-rate* k)))
      (declare (type u32 n rate))
      (when (and (> n 0) (> rate 0))
        (if (= rate 48000)
            (progn
              (loop for i from *ard-host-n* below (* n 2) do (setf (aref *ard-host* i) 0.0))
              (dotimes (i (* n 2))
                (setf (aref *ard-host* i)
                      (+ (aref *ard-host* i) (/ (float (aref *ard-stereo* (+ (* k 2048) i)) 1.0) 32768.0))))
              (setq *ard-host-n* (max *ard-host-n* (* n 2))))
            ;; UNVERIFIED: derived from ScarletNX audren.c — non-48 kHz renderer output resampled to 48 kHz host stream
            (let* ((out-n (min 1024 (max 1 (floor (* n 48000) rate))))
                   (step (/ (float rate 1.0) 48000.0)))
              (declare (type u32 out-n) (type single-float step))
              (loop for i from *ard-host-n* below (* out-n 2) do (setf (aref *ard-host* i) 0.0))
              (dotimes (i out-n)
                (let* ((pos (* (float i 1.0) step))
                       (i0 (min (- n 1) (floor pos)))
                       (i1 (min (- n 1) (+ i0 1)))
                       (frac (- pos (float i0 1.0))))
                  (declare (type single-float pos frac) (type u32 i0 i1))
                  (dotimes (c 2)
                    (let* ((s0 (/ (float (aref *ard-stereo* (+ (* k 2048) (* i0 2) c)) 1.0) 32768.0))
                           (s1 (/ (float (aref *ard-stereo* (+ (* k 2048) (* i1 2) c)) 1.0) 32768.0))
                           (v (+ s0 (* frac (- s1 s0)))))
                      (declare (type single-float s0 s1 v))
                      (setf (aref *ard-host* (+ (* i 2) c)) (+ (aref *ard-host* (+ (* i 2) c)) v))))))
              (setq *ard-host-n* (max *ard-host-n* (* out-n 2))))))))
  nil)
(defun ard-flush-warnings ()
  "Under sched_lock: emit any one-shot DSP warnings deferred during unlocked ard-frame."
  (let ((bits *ard-warn-bits*))
    (declare (type u32 bits))
    (when (/= bits 0)
      (setq *ard-warn-bits* 0)
      (when (and (logbitp 0 bits) (ipc-say-once #x41520002))
        (ipc-say 1 "audren: voice sample format " (udec *ard-warn-fmt*) " is not decoded: the voice is silent"))
      (when (and (logbitp 1 bits) (ipc-say-once (+ #x41520100 (min *ard-warn-eff* #xFF))))
        (ipc-say 1 "audren: effect type " (udec *ard-warn-eff*)
                 " is not rendered here: its buffers pass it unchanged"))
      (when (and (logbitp 2 bits) (ipc-say-once #x41520008))
        (ipc-say 1 "audren: no room for a light limiter's look-ahead of " (udec *ard-warn-la*)
                 " samples: it passes its input"))
      (when (and (logbitp 3 bits) (ipc-say-once #x4152000A))
        (ipc-say 1 "audren: no room for an effect's delay lines of " (udec *ard-warn-dl*)
                 " samples: it passes its input"))
      (when (and (logbitp 4 bits) (ipc-say-once #x41520009))
        (ipc-say 1 "audren: a reverb's delay lines would be too long: it passes its input"))
      (when (and (logbitp 5 bits) (ipc-say-once #x41520006))
        (ipc-say 1 "audren: the mixes send to each other in a cycle: splitters are not followed"))))
  nil)

(defun ard-host-end ()
  (let ((gain (bits-f32 *audio-volume*)))
    (declare (type single-float gain))
    (dotimes (i (floor *ard-host-n* 2))
      (let ((l (* gain (aref *ard-host* (* i 2))))
            (r (* gain (aref *ard-host* (+ (* i 2) 1)))))
        (declare (type single-float l r))
        (audio-put (max -1.0 (min 1.0 l)) (max -1.0 (min 1.0 r))))))
  nil)

(lock-allow machine :audio-wait ard-host-end :issue 5210)
