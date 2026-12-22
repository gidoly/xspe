;;;; starlet_lle_batch41.lisp - Wii LLE Batch 41: DSP 16-entry mailbox FIFO overflow &
;;;; RES/HALT DSPInitCode timeout, ARAM DMA 16 MiB wraparound & bounds/u32-wrap guard,
;;;; PI (0C003000h) reset/RO/alignment/RSW masks, and Starlet physical memory boundaries
;;;; with HW_RESETS Broadway hold and HW_PPCIRQFLAG -> PI +INT-ACR+ gating.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. DSP (0C005000h): RES+HALT holds init mail until HALT clears; DSPInitCode (bit 10)
;;    clears after 130 timebase ticks; 16-entry DSP->CPU mailbox FIFO clamps overflow on
;;    17th push, preserves exact FIFO order, clears DSPINT/PI+INT-DSP+ on drain, and
;;    retains last latched word with bit 15 clear.
;; UNVERIFIED against live Hollywood/GC DSP hardware.
(sys.gc::gc-write16 #x0C00500A #x0005) ; RES | HALT
(let ((rst-csr (sys.gc::gc-read16 #x0C00500A))
      (rst-mb  (sys.gc::gc-read16 #x0C005004)))
  (sys.gc::gc-write16 #x0C00500A #x0400) ; clear HALT, keep DSPInitCode
  (let ((init-hi (sys.gc::gc-read16 #x0C005004))
        (init-lo (sys.gc::gc-read16 #x0C005006)))
    ;; Advance 130 timebase ticks (130 * 12 = 1560 core cycles) so DSPInitCode clears.
    (incf sys.gc::*now* 1560)
    (let ((post-csr (sys.gc::gc-read16 #x0C00500A)))
      ;; Enable DSPINTMSK (bit 8) and push 17 mails; 17th must be dropped.
      (sys.gc::gc-write16 #x0C00500A #x0100)
      (dotimes (i 17)
        (sys.gc::dsp-send-mail (logior #xA0000000 (* i #x0101))))
      (let ((cnt-full sys.gc::*dsp-mail-count*)
            (pi-on (ldb (byte 1 6) (sys.gc::gc-read32 #x0C003000)))
            (peek1 (sys.gc::gc-read16 #x0C005004))
            (peek2 (sys.gc::gc-read16 #x0C005004))
            (order-ok 1))
        (dotimes (i 16)
          (when (/= (sys.gc::gc-read16 #x0C005006) (* i #x0101))
            (setq order-ok 0)))
        (let ((cnt-empty sys.gc::*dsp-mail-count*)
              (dsp-int (ldb (byte 1 7) (sys.gc::gc-read16 #x0C00500A)))
              (pi-off (ldb (byte 1 6) (sys.gc::gc-read32 #x0C003000)))
              (latch-hi (sys.gc::gc-read16 #x0C005004))
              (latch-lo (sys.gc::gc-read16 #x0C005006)))
          (format t "dsp-fifo: rst ~4,'0X/~4,'0X init ~4,'0X~4,'0X post ~4,'0X cnt ~D/~D pi ~D/~D int ~D peek ~4,'0X/~4,'0X ord ~D latch ~4,'0X/~4,'0X~%"
                  rst-csr rst-mb init-hi init-lo post-csr cnt-full cnt-empty
                  pi-on pi-off dsp-int peek1 peek2 order-ok latch-hi latch-lo))))))

;; 2. DSP ARAM DMA (0C005020h-0C00502Bh): 64-byte MRAM->ARAM write straddling 16 MiB
;;    boundary wraps to ARAM offset 0, AR_DMA_BUSY sets then clears with ARINT, and
;;    out-of-range/u32-wraparound DMAs are skipped without corrupting RAM or ARAM.
;; UNVERIFIED against live Hollywood/GC DSP hardware.
(sys.gc::mem-write 32 #x00010000 #x11223344)
(sys.gc::mem-write 32 #x00010020 #x55667788)
(sys.gc::mem-write 32 #x00010080 #xCAFEBABE)
(sys.gc::gc-write16 #x0C00500A #x0060) ; W1C ARINT, enable ARINTMSK (bit 6)
(sys.gc::gc-write32 #x0C005020 #x00010000)
(sys.gc::gc-write32 #x0C005024 #x00FFFFE0) ; 32B at end of 16 MiB ARAM + 32B wrapped to 0
(sys.gc::gc-write32 #x0C005028 64)
(let ((busy (ldb (byte 1 9) (sys.gc::gc-read16 #x0C00500A))))
  (incf sys.gc::*now* 64)
  (when (>= sys.gc::*now* sys.gc::*next-event*) (sys.gc::run-events))
  (let ((done-csr (sys.gc::gc-read16 #x0C00500A))
        (pi-ar (ldb (byte 1 5) (sys.gc::gc-read16 #x0C00500A))))
    ;; Read back wrapped 32 bytes from ARAM 00000000h -> MEM1 00010080h.
    (sys.gc::gc-write16 #x0C00500A #x0060) ; W1C ARINT, keep ARINTMSK
    (sys.gc::gc-write32 #x0C005020 #x00010080)
    (sys.gc::gc-write32 #x0C005024 #x00000000)
    (sys.gc::gc-write32 #x0C005028 (logior #x80000000 32))
    (incf sys.gc::*now* 32)
    (when (>= sys.gc::*now* sys.gc::*next-event*) (sys.gc::run-events))
    (let ((wrapped (sys.gc::mem-read 32 #x00010080)))
      ;; Attempt out-of-range DMA (mm=#x03FFFFE0, len=64 -> past MEM1 and below MEM2).
      (sys.gc::gc-write16 #x0C00500A #x0060)
      (sys.gc::gc-write32 #x0C005020 #xFFFFFFE0)
      (sys.gc::gc-write32 #x0C005024 #x00000000)
      (sys.gc::gc-write32 #x0C005028 64)
      (incf sys.gc::*now* 64)
      (when (>= sys.gc::*now* sys.gc::*next-event*) (sys.gc::run-events))
      ;; Attempt MEM1-end straddle DMA (mm=#x017FFFE0, len=64 -> rejected by dsp-ram-span-ok).
      (sys.gc::gc-write16 #x0C00500A #x0060)
      (sys.gc::gc-write32 #x0C005020 #x017FFFE0)
      (sys.gc::gc-write32 #x0C005024 #x00000000)
      (sys.gc::gc-write32 #x0C005028 64)
      (incf sys.gc::*now* 64)
      (when (>= sys.gc::*now* sys.gc::*next-event*) (sys.gc::run-events))
      ;; Verify ARAM 00000000h still holds #x55667788 (both invalid DMAs were skipped).
      (sys.gc::gc-write16 #x0C00500A #x0060)
      (sys.gc::gc-write32 #x0C005020 #x000100C0)
      (sys.gc::gc-write32 #x0C005024 #x00000000)
      (sys.gc::gc-write32 #x0C005028 (logior #x80000000 32))
      (incf sys.gc::*now* 32)
      (when (>= sys.gc::*now* sys.gc::*next-event*) (sys.gc::run-events))
      (let ((after-skip (sys.gc::mem-read 32 #x000100C0)))
        (sys.gc::gc-write16 #x0C00500A #x0020) ; W1C ARINT, clear ARINTMSK
        (format t "dsp-aram: busy ~D csr ~4,'0X arint ~D wrap ~8,'0X skip ~8,'0X~%"
                busy done-csr pi-ar wrapped after-skip)))))

;; 3. Processor Interface (0C003000h): reset defaults, sticky RSW bit 16 on W1C,
;;    RO revision guard, Wii 32-byte FIFO masks (1FFFFFE0h), and 3-bit error cause mask.
(gc-reset)
(let ((rst-sr  (sys.gc::gc-read32 #x0C003000))
      (rst-rev (sys.gc::gc-read32 #x0C00302C))
      (rst-unk (sys.gc::gc-read32 #x0C003028))
      (rst-str (sys.gc::gc-read32 #x0C003030)))
  (sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
  (sys.gc::gc-write32 #x0C00302C #xDEADBEEF)
  (sys.gc::gc-write32 #x0C00300C #xFFFFFFFF)
  (sys.gc::gc-write32 #x0C003010 #x1234567F)
  (sys.gc::gc-write32 #x0C003014 #x1000001F)
  (sys.gc::gc-write32 #x0C00301C #xFFFFFFFF)
  (format t "pi-ctrl: rst ~8,'0X/~8,'0X/~8,'0X/~8,'0X rsw ~8,'0X rev ~8,'0X fifo ~8,'0X/~8,'0X/~8,'0X err ~8,'0X~%"
          rst-sr rst-rev rst-unk rst-str
          (sys.gc::gc-read32 #x0C003000)
          (sys.gc::gc-read32 #x0C00302C)
          (sys.gc::gc-read32 #x0C00300C)
          (sys.gc::gc-read32 #x0C003010)
          (sys.gc::gc-read32 #x0C003014)
          (sys.gc::gc-read32 #x0C00301C)))

;; 4. Starlet physical memory boundaries (last word of MEM1/MEM2/SRAM/high mirror),
;;    unmapped access accounting just past MEM1/MEM2, HW_RESETS Broadway hold/release,
;;    and HW_PPCIRQFLAG -> PI +INT-ACR+ (bit 14) gating.
;; UNVERIFIED against live Hollywood hardware.
(starlet-reset)
(arm-bus-write32 #x0D80018C #x00001000) ; disable boot0 ROM
(arm-bus-write32 #x0D800060 #x00000000) ; SRNPROT bit 5 = 0 -> high SRAM (offset 10000h)
(starlet-phys-write32 #x017FFFFC #x11223344) ; last word of MEM1
(starlet-phys-write32 #x13FFFFFC #x55667788) ; last word of MEM2
(starlet-phys-write32 #x0D417FFC #x99AABBCC) ; last word of Starlet SRAM
(let ((b-m1  (starlet-phys-read32 #x017FFFFC))
      (b-m2  (starlet-phys-read32 #x13FFFFFC))
      (b-sr  (starlet-phys-read32 #x0D417FFC))
      (b-hi  (starlet-phys-read32 #xFFFF7FFC))
      (u0    *starlet-unmapped*))
  (let ((um1 (starlet-phys-read32 #x01800000))) ; 1 word past MEM1
    (starlet-phys-write32 #x01800000 #xDEADBEEF)
    (let ((um2 (starlet-phys-read32 #x14000000))) ; 1 word past MEM2
      (starlet-phys-write32 #x14000000 #xDEADBEEF)
      (let ((unm-d (- *starlet-unmapped* u0))
            (rs-def (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
        (arm-bus-write32 #x0D800194 #xFFFFFFEF) ; clear RSTB_CPU (bit 4)
        (let ((rs-hold (if (sys.gc::hw-ppc-in-reset-p) 1 0))
              (t0 sys.gc::*now*))
          (starlet-step-dual 2 0)
          (let ((dt (- sys.gc::*now* t0))
                (w-rst *starlet-ppc-was-reset*))
            (arm-bus-write32 #x0D800194 #xFFFFFFFF) ; release Broadway
            (let ((rs-rel (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
              ;; Verify HW_PPCIRQFLAG & HW_PPCIRQMASK -> PI +INT-ACR+ (bit 14).
              (arm-bus-write32 #x0D800034 #x00000001)
              (setq sys.gc::*hw-ppc-irq-flag* #x00000001)
              (sys.gc::hw-update-irqs)
              (let ((acr-on (ldb (byte 1 14) (sys.gc::gc-read32 #x0C003000))))
                (arm-bus-write32 #x0D800030 #x00000001)
                (let ((acr-off (ldb (byte 1 14) (sys.gc::gc-read32 #x0C003000))))
                  (format t "starlet-phys: m1 ~8,'0X m2 ~8,'0X sr ~8,'0X hi ~8,'0X um ~D/~D d ~D rst ~D/~D/~D dt ~D w ~D acr ~D/~D~%"
                          b-m1 b-m2 b-sr b-hi um1 um2 unm-d rs-def rs-hold rs-rel dt w-rst acr-on acr-off))))))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
