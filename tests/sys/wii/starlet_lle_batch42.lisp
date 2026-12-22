;;;; starlet_lle_batch42.lisp - Wii LLE Batch 42: VI HLW=0/all-zero timing fallbacks,
;;;; VCT/HCT RO & POFF XFB addressing, MI IMR/ICR W1C & PI +INT-MI+ level reassertion,
;;;; unlinked GX write-gather pipe / PI_FIFO_RESET / CP_SR RO / CP_CLEAR / ring wraparound,
;;;; and AI AIINTVLD suppression, AISCNT RO guard, and mid-stream AISFR rate switch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. VI (0C002000h): 54/27 MHz half-line ticks, HLW=0 fallback to 429,
;;    all-zero field timing fallback to 1050, VCT/HCT read-only beam tracking,
;;    TFBL/BFBL POFF (bit 28) shift-left-5, WPL/STD width/stride, and DCR.NIN.
;; UNVERIFIED against live Hollywood/GC VI hardware.
(let* ((t54  (sys.gc::vi-ticks-per-half-line))
       (w0   (sys.gc::vi-width))
       (s0   (sys.gc::vi-stride-bytes))
       (il0  (if (sys.gc::vi-interlaced-p) 1 0))
       (vct0 (sys.gc::gc-read16 #x0C00202C))
       (hct0 (sys.gc::gc-read16 #x0C00202E)))
  (sys.gc::gc-write16 #x0C00206C 0) ; 27 MHz VI clock
  (let ((t27 (sys.gc::vi-ticks-per-half-line)))
    (sys.gc::gc-write16 #x0C00206C 1) ; restore 54 MHz
    ;; HLW=0 falls back to IPL's 429 samples (11583 ticks at 54 MHz on 729 MHz Wii).
    (sys.gc::gc-write16 #x0C002006 0)
    (let ((thlw0   (sys.gc::vi-ticks-per-half-line))
          (hct-mid (progn (incf sys.gc::*now* 11583) (sys.gc::gc-read16 #x0C00202E)))
          (hct-max (progn (incf sys.gc::*now* 11583) (sys.gc::gc-read16 #x0C00202E))))
      ;; All-zero field timing falls back to 1050 total half-lines.
      (sys.gc::gc-write16 #x0C002000 0)
      (sys.gc::gc-write16 #x0C00200C 0) (sys.gc::gc-write16 #x0C00200E 0)
      (sys.gc::gc-write16 #x0C002010 0) (sys.gc::gc-write16 #x0C002012 0)
      (let ((tot0 (sys.gc::vi-total-half-lines))
            (u0   sys.gc::*io-unknown-count*))
        ;; VCT/HCT are read-only.
        (sys.gc::gc-write16 #x0C00202C #x1234)
        (sys.gc::gc-write16 #x0C00202E #x5678)
        (let ((ro-du (- sys.gc::*io-unknown-count* u0)))
          ;; TFBL/BFBL POFF (bit 28) shift-left-5 vs unshifted address.
          (sys.gc::gc-write16 #x0C00201C #x0001) (sys.gc::gc-write16 #x0C00201E #x2000)
          (let ((xfb-raw (sys.gc::vi-xfb-address 0)))
            (sys.gc::gc-write16 #x0C00201C #x1001) (sys.gc::gc-write16 #x0C00201E #x2000)
            (sys.gc::gc-write16 #x0C002024 #x1002) (sys.gc::gc-write16 #x0C002026 #x3000)
            ;; DCR.NIN (bit 2) overrides odd even-field half-line count.
            (sys.gc::gc-write16 #x0C002010 4) (sys.gc::gc-write16 #x0C002012 503)
            (sys.gc::gc-write16 #x0C002000 6)
            (sys.gc::gc-write16 #x0C002002 5) ; ENB | NIN
            (format t "vi-timing: t ~D/~D/~D tot ~D wh ~D/~D il ~D/~D vct ~D hct ~D/~D/~D ro ~D xfb ~8,'0X/~8,'0X/~8,'0X~%"
                    t54 t27 thlw0 tot0 w0 s0 il0 (if (sys.gc::vi-interlaced-p) 1 0)
                    vct0 hct0 hct-mid hct-max ro-du
                    xfb-raw (sys.gc::vi-xfb-address 0) (sys.gc::vi-xfb-address 1))))))))

;; 2. MI (0C004000h): register retention (< 80h), MI_IMR (1Ch) / MI_ICR (1Eh) W1C,
;;    PI +INT-MI+ (bit 7) level reassertion on PI INTSR W1C, and out-of-range >= 80h.
;; UNVERIFIED against live Hollywood/GC MI hardware.
(gc-reset)
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write16 #x0C004000 #x1234)
(let ((r0   (sys.gc::gc-read16 #x0C004000))
      (imr0 (sys.gc::gc-read16 #x0C00401C)))
  (sys.gc::gc-write16 #x0C00401C #x0005)
  (sys.gc::mi-raise-irq #x0003)
  (let ((pi-on (ldb (byte 1 7) (sys.gc::gc-read32 #x0C003000)))
        (icr0  (sys.gc::gc-read16 #x0C00401E)))
    (sys.gc::gc-write32 #x0C003000 sys.gc::+int-mi+)
    (let ((pi-re (ldb (byte 1 7) (sys.gc::gc-read32 #x0C003000))))
      (sys.gc::gc-write16 #x0C00401E #x0001)
      (let ((icr1   (sys.gc::gc-read16 #x0C00401E))
            (pi-off (ldb (byte 1 7) (sys.gc::gc-read32 #x0C003000)))
            (u0     sys.gc::*io-unknown-count*))
        (sys.gc::gc-read16 #x0C004080)
        (format t "mi-ctrl: r0 ~4,'0X imr ~4,'0X icr ~4,'0X/~4,'0X pi ~D/~D/~D du ~D~%"
                r0 imr0 icr0 icr1 pi-on pi-re pi-off
                (- sys.gc::*io-unknown-count* u0))))))

;; 3. Unlinked GX write-gather pipe (0C008000h), PI_FIFO_RESET (0C003018h),
;;    PI_FIFO_WPTR wraparound with bit 29 wrap flag, CP_SR read-only & CP_CLEAR
;;    OVF/UVF clearing, and CP_FIFO_RPTR ring wraparound drain.
;; UNVERIFIED against live Hollywood/GC GX/CP hardware.
(gc-reset)
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C00300C #x10010000) ; BASE
(sys.gc::gc-write32 #x0C003010 #x10010020) ; END (limit = 10010040h)
(sys.gc::gc-write32 #x0C003014 #x10010020) ; WPTR at END -> 32B flush wraps to BASE | 20000000h
(sys.gc::mem-write 32 #x10010020 0)
(sys.gc::gc-write32 #x0C008000 #x11223344)
(let ((cnt-mid sys.gc::*wgp-count*))
  (sys.gc::gc-write32 #x0C003018 1) ; PI_FIFO_RESET clears buffered count
  (let ((cnt-rst sys.gc::*wgp-count*))
    (dotimes (i 8)
      (sys.gc::gc-write32 #x0C008000 (+ #xA0B0C000 i)))
    (let ((flushed   (sys.gc::mem-read 32 #x10010020))
          (wptr-wrap (sys.gc::gc-read32 #x0C003014))
          (cp-sr-def (sys.gc::gc-read16 #x0C000000)))
      (sys.gc::gc-write16 #x0C000000 #xFFFF) ; ignored: CP_SR is read-only
      (let ((cp-sr-ro (sys.gc::gc-read16 #x0C000000)))
        (sys.gc::gc-write16 #x0C000002 #x000C) ; OVFIntMsk | UVFIntMsk
        (sys.gc::cp-set-status #x0003)         ; OVF | UVF
        (let ((pi-ovf (ldb (byte 1 11) (sys.gc::gc-read32 #x0C003000))))
          (sys.gc::gc-write16 #x0C000004 #x0001) ; clear OVF
          (let ((sr-mid (sys.gc::gc-read16 #x0C000000))
                (pi-mid (ldb (byte 1 11) (sys.gc::gc-read32 #x0C003000))))
            (sys.gc::gc-write16 #x0C000004 #x0002) ; clear UVF
            (let ((sr-clr (sys.gc::gc-read16 #x0C000000))
                  (pi-clr (ldb (byte 1 11) (sys.gc::gc-read32 #x0C003000))))
              (dotimes (i 16) (sys.gc::mem-write 32 (+ #x10010000 (* i 4)) 0))
              (sys.gc::gc-write16 #x0C000020 #x0000) (sys.gc::gc-write16 #x0C000022 #x1001)
              (sys.gc::gc-write16 #x0C000024 #x0020) (sys.gc::gc-write16 #x0C000026 #x1001)
              (sys.gc::gc-write16 #x0C000030 #x0020) (sys.gc::gc-write16 #x0C000032 #x0000)
              (sys.gc::gc-write16 #x0C000034 #x0000) (sys.gc::gc-write16 #x0C000036 #x1001)
              (sys.gc::gc-write16 #x0C000038 #x0020) (sys.gc::gc-write16 #x0C00003A #x1001)
              (sys.gc::gc-write16 #x0C000002 #x0001) ; GPReadEnable -> wraparound drain
              (format t "gx-wgp: cnt ~D/~D fl ~8,'0X wp ~8,'0X sr ~4,'0X/~4,'0X/~4,'0X/~4,'0X pi ~D/~D/~D rp ~8,'0X d ~X~%"
                      cnt-mid cnt-rst flushed wptr-wrap cp-sr-def cp-sr-ro sr-mid sr-clr
                      pi-ovf pi-mid pi-clr
                      (logior (ash (sys.gc::gc-read16 #x0C00003A) 16) (sys.gc::gc-read16 #x0C000038))
                      (logior (ash (sys.gc::gc-read16 #x0C000032) 16) (sys.gc::gc-read16 #x0C000030))))))))))

;; 4. AI (0C006C00h): AIINTVLD (bit 4) suppresses AIINT on match, AISCNT (08h)
;;    is read-only, and mid-stream AISFR rate switch (32 kHz -> 48 kHz) preserves
;;    already-elapsed sample count without retroactive rescaling.
;; UNVERIFIED against live Hollywood/GC AI hardware.
(gc-reset)
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C006C0C 320)
(sys.gc::gc-write32 #x0C006C00 #x00000035) ; SCRESET | AIINTVLD | AIINTMSK | PSTAT
(incf sys.gc::*now* 7290000)
(when (>= sys.gc::*now* sys.gc::*next-event*) (sys.gc::run-events))
(let ((sc1    (sys.gc::gc-read32 #x0C006C08))
      (cr-vld (sys.gc::gc-read32 #x0C006C00))
      (pi-vld (ldb (byte 1 5) (sys.gc::gc-read32 #x0C003000))))
  (sys.gc::gc-write32 #x0C006C08 #xDEADBEEF)
  (let ((sc-ro (sys.gc::gc-read32 #x0C006C08)))
    (sys.gc::gc-write32 #x0C006C0C 800)
    (sys.gc::gc-write32 #x0C006C00 #x00000007) ; AIINTMSK | AISFR (48 kHz) | PSTAT
    (incf sys.gc::*now* 7290000)
    (when (>= sys.gc::*now* sys.gc::*next-event*) (sys.gc::run-events))
    (let ((sc2    (sys.gc::gc-read32 #x0C006C08))
          (cr-hit (sys.gc::gc-read32 #x0C006C00))
          (pi-hit (ldb (byte 1 5) (sys.gc::gc-read32 #x0C003000))))
      (format t "ai-ctrl: sc ~D/~D/~D cr ~8,'0X/~8,'0X pi ~D/~D~%"
              sc1 sc-ro sc2 cr-vld cr-hit pi-vld pi-hit))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
