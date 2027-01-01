;;;; dspmix.lisp - DSP HLE unit test: PCM16, GC-ADPCM, biquad/interp filters, mixing, host ring out.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tests src/sys/ctr/audio/{source,dsp,out}.lisp end-to-end:
;;;;   1. Source 0 plays a 320-sample mono PCM16 ramp at rate 1.0 with linear interpolation and
;;;;      biquad passthrough/attenuation into mix 0 (master volume 1.0).
;;;;   2. Source 1 plays a 320-sample GC-ADPCM buffer (non-zero header, nibbles, coefficients)
;;;;      into mix 0, mixed together with source 0 by DSP-TICK.
;;;;   3. Output frames from *DSP-FRAME* are verified non-zero and fed into AUDIO-FRAME -> host
;;;;      48 kHz sound output ring (soundcatch.lisp).

(in-package :sys.ctr.hle)

(defun check-u32 (label got want)
  (declare (type u32 got want))
  (format t "~A: ~A (~D == ~D)~%" label (if (= got want) "ok" "FAIL") got want))

(defun check-true (label ok)
  (format t "~A: ~A~%" label (if ok "ok" "FAIL")))

(defun send-ipc (sess hdr &rest words)
  (let ((cb (+ (tls-of *cur*) #x80)) (i 1))
    (wr32 cb hdr)
    (dolist (w words) (wr32 (+ cb (* 4 i)) w) (setq i (1+ i)))
    (ipc-request sess)
    (rd32 (+ cb 4))))

(defun cb-word (idx) (rd32 (+ (tls-of *cur*) #x80 (* 4 idx))))

(setq *fmt-verbose* 0)
(mem-reset)
(mem-set-mode 0)
(mem-set-linear #x220)
(handles-reset)
(threads-reset)
(services-reset)
(setq *cur* 0)
(audio-reset)
(dsp-service-reset)

;; Allocate FCRAM linear pages for PCM16 (source 0) and GC-ADPCM (source 1) sample buffers
(let* ((va-pcm #x08000000)
       (va-adpcm #x08001000))
  (fc-alloc va-pcm #x2000 0)
  (ctr-map va-pcm #x2000 +ms-private+ (logior +perm-r+ +perm-w+))
  (let ((pa-pcm (ctr-vaddr->paddr va-pcm))
        (pa-adpcm (ctr-vaddr->paddr va-adpcm)))
    ;; Write 320 mono PCM16 samples: constant +4000
    (dotimes (k 320)
      (wr16 (+ va-pcm (* 2 k)) 4000))
    ;; Write 24 GC-ADPCM frames (24 * 14 = 336 samples):
    ;; header = #x04 (coeff pair 0, scale 2^4 = 16), nibbles = +1 (+16 per step)
    (dotimes (f 24)
      (let ((base (+ va-adpcm (* 8 f))))
        (wr8 base #x04)
        (dotimes (b 7) (wr8 (+ base 1 b) #x11))))

    ;; Start DSP via audio pipe (state = 0 -> reset, addresses, start)
    (let ((cmd-va (+ va-pcm #x1F00)))
      (wr32 cmd-va 0)
      (dsp-pipe-write 2 cmd-va 4))
    (check-u32 "dsp-state-on" *dsp-state* 1)

    ;; Configure shared memory region 0: frame counter 1, master volume 1.0, stereo
    (let* ((r0 +dsp-region0+)
           (cfg (+ r0 +dsp-config+))
           (s0 (+ r0 +dsp-source-config+))
           (s1 (+ r0 +dsp-source-config+ 192))
           (c1 (+ r0 +dsp-coeffs+ 32)))
      (wr16 (+ r0 +dsp-frame-counter+) 1)
      ;; Master volume = 1.0 (#x3F800000), format = 1 (stereo), dirty bits 16 | 26
      (wr32 (+ cfg 4) #x3F800000)
      (wr16 (+ cfg #x16) 1)
      (wr32 cfg (logior (ash 1 16) (ash 1 26)))

      ;; Source 0: PCM16 mono, rate 1.0, gain 0.5 (#x3F000000) on L/R mix 0, biquad half-gain (b0 = #x2000)
      (wr8 (+ s0 #xA0) 1)                        ; enable
      (wr32 (+ s0 #x34) #x3F800000)              ; rate = 1.0
      (wr8 (+ s0 #x38) 1)                        ; linear interpolation
      (wr16 (+ s0 #x3A) 2)                       ; enable biquad filter
      (wr16 (+ s0 #x40) 0) (wr16 (+ s0 #x42) 0)  ; a2=0, a1=0
      (wr16 (+ s0 #x44) 0) (wr16 (+ s0 #x46) 0)  ; b2=0, b1=0
      (wr16 (+ s0 #x48) #x2000)                  ; b0 = 0.5 in Q14
      (wr32 (+ s0 4) #x3F000000)                 ; mix 0 ch0 gain = 0.5
      (wr32 (+ s0 8) #x3F000000)                 ; mix 0 ch1 gain = 0.5
      (wr16 (+ s0 #xB4) (logior (ash +dsp-pcm16+ 2) 1)) ; PCM16, mono
      (wr32 (+ s0 #xAC) (dsp32 pa-pcm))
      (wr32 (+ s0 #xB0) (dsp32 320))
      (wr16 (+ s0 #xBE) 1)                       ; buffer id 1
      (wr32 s0 (logior (ash 1 16) (ash 1 17) (ash 1 18) (ash 1 22) (ash 1 24)
                       (ash 1 25) (ash 1 30) #x40000003))

      ;; Source 1: GC-ADPCM mono, coeff pair 0 = (1024, 0) (0.5 * yn1), gain 1.0 on L/R mix 0
      (wr16 c1 1024) (wr16 (+ c1 2) 0)
      (wr8 (+ s1 #xA0) 1)
      (wr32 (+ s1 #x34) #x3F800000)
      (wr8 (+ s1 #x38) 2)                        ; no interpolation
      (wr32 (+ s1 4) #x3F800000)                 ; mix 0 ch0 gain = 1.0
      (wr32 (+ s1 8) #x3F800000)                 ; mix 0 ch1 gain = 1.0
      (wr16 (+ s1 #xB4) (logior (ash +dsp-adpcm+ 2) 1)) ; ADPCM, mono
      (wr32 (+ s1 #xAC) (dsp32 pa-adpcm))
      (wr32 (+ s1 #xB0) (dsp32 320))
      (wr16 (+ s1 #xBE) 2)
      (wr32 s1 (logior (ash 1 2) (ash 1 16) (ash 1 17) (ash 1 18)
                       (ash 1 25) (ash 1 30) #x40000003))

      ;; Frame 1 dequeues buffers into both sources; frame 2 renders & mixes both!
      (check-u32 "tick-1" (dsp-tick) 1)
      (audio-frame *dsp-frame*)
      (check-u32 "tick-2" (dsp-tick) 1)
      (audio-frame *dsp-frame*)

      ;; Verify source 0 (4000 * 0.5 biquad * 0.5 gain = 1000) + source 1 (ADPCM > 0) mixed into *dsp-frame*
      (let ((l10 (aref *dsp-frame* 20))
            (r10 (aref *dsp-frame* 21))
            (ram10 (sext 16 (rd16 (+ +dsp-region1+ +dsp-final+ 40)))))
        (check-true "mix-left-positive" (> l10 1000))
        (check-u32 "mix-stereo-match" (wrap 32 l10) (wrap 32 r10))
        (check-u32 "mix-written-dsp-ram" (wrap 32 l10) (wrap 32 ram10)))
      (check-u32 "out-frames-count" (wrap 32 *out-frames*) 2)
      (check-true "host-audio-periods" (> *sound-periods* 0))

      ;; Verify dsp::DSP IPC commands: SendData (#x03), SendDataIsEmpty (#x04), GetSemaphore (#x08)
      (let* ((o-dsp (session-new (iface-of "xspe::ctr::dsp")))
             (h-dsp (obj-handle o-dsp)))
        (check-u32 "ipc-send-data" (send-ipc h-dsp #x00030080 0 0) +ok+)
        (check-u32 "ipc-send-empty-res" (send-ipc h-dsp #x00040040 0) +ok+)
        (check-u32 "ipc-send-empty-val" (cb-word 2) 1)
        (check-u32 "ipc-get-sem-res" (send-ipc h-dsp #x00080000) +ok+)
        (check-u32 "ipc-get-sem-val" (cb-word 2) 0)))))
