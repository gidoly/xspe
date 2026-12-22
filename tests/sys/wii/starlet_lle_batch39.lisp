;;;; starlet_lle_batch39.lisp - Wii LLE Batch 39: Hollywood AES-128-CBC multi-block
;;;; IV chaining & copy-mode/IOS isolation, SHA-1 multi-chunk streaming DMA from Starlet SRAM,
;;;; HW_GPIOB edge polarity/DIR/INTMASK/W1C, and HW_TIMER/HW_ALARM 32-bit wraparound & cancel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. Hollywood AES (#x0D020000): multi-block CBC IV chaining, single vs chained equivalence,
;;    no-encrypt copy mode, IOS key/IV isolation, and dual-CPU +HW-IRQ-AES+ latch.
;; UNVERIFIED against live Hollywood hardware.
(let ((saved-iv (make-array 16 :element-type 'u8 :initial-element 0)))
  (dotimes (i 16)
    (setf (aref sys.gc::*ios-aes-key* i) (logand (+ #xA0 i) #xFF)
          (aref sys.gc::*ios-aes-iv* i)  (logand (+ #xB0 i) #xFF)))
  ;; Load HW AES key (00..0F) and IV (10..1F).
  (arm-bus-write32 #x0D02000C #x00010203)
  (arm-bus-write32 #x0D02000C #x04050607)
  (arm-bus-write32 #x0D02000C #x08090A0B)
  (arm-bus-write32 #x0D02000C #x0C0D0E0F)
  (arm-bus-write32 #x0D020010 #x10111213)
  (arm-bus-write32 #x0D020010 #x14151617)
  (arm-bus-write32 #x0D020010 #x18191A1B)
  (arm-bus-write32 #x0D020010 #x1C1D1E1F)
  ;; 32-byte plaintext at MEM1 #x00010000.
  (dotimes (i 32)
    (arm-bus-write8 (+ #x00010000 i) i))
  ;; Chained 2x1-block encrypt (block 1 sets CHAIN bit 26 + IRQ bit 30).
  (arm-bus-write32 #x0D020004 #x00010000)
  (arm-bus-write32 #x0D020008 #x00010100)
  (arm-bus-write32 #x0D020000 #x90000000)
  (let ((s1 (arm-bus-read32 #x0D020004))
        (d1 (arm-bus-read32 #x0D020008)))
    (arm-bus-write32 #x0D020000 #xD4000000)
    (let ((s2 (arm-bus-read32 #x0D020004))
          (d2 (arm-bus-read32 #x0D020008))
          (irq-aes (if (and (/= (logand (arm-bus-read32 #x0D800030) sys.gc::+hw-irq-aes+) 0)
                            (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-aes+) 0))
                       1 0)))
      ;; Single 2-block encrypt from initial IV must match chained 2x1-block output.
      (arm-bus-write32 #x0D020004 #x00010000)
      (arm-bus-write32 #x0D020008 #x00010200)
      (arm-bus-write32 #x0D020000 #x90000001)
      ;; Unchained encrypt of block 1 (CHAIN=0) must differ from chained block 1.
      (arm-bus-write32 #x0D020004 #x00010010)
      (arm-bus-write32 #x0D020008 #x00010280)
      (arm-bus-write32 #x0D020000 #x90000000)
      ;; Single 2-block decrypt must recover original 32-byte plaintext.
      (arm-bus-write32 #x0D020004 #x00010100)
      (arm-bus-write32 #x0D020008 #x00010300)
      (arm-bus-write32 #x0D020000 #x98000001)
      ;; Save chaining IV, then run no-encrypt copy mode (bit 28 = 0) from Starlet SRAM.
      (dotimes (i 16)
        (setf (aref saved-iv i) (aref sys.gc::*hw-aes-cur-iv* i))
        (arm-bus-write8 (+ #x0D400100 i) (logand (+ #xC0 i) #xFF)))
      (arm-bus-write32 #x0D020004 #x0D400100)
      (arm-bus-write32 #x0D020008 #x00010380)
      (arm-bus-write32 #x0D020000 #x80000000)
      (let ((chain-eq 1) (diff-unchain 0) (dec-eq 1) (copy-eq 1) (iv-kept 1) (iso-ok 1))
        (dotimes (i 32)
          (when (/= (arm-bus-read8 (+ #x00010100 i)) (arm-bus-read8 (+ #x00010200 i)))
            (setq chain-eq 0))
          (when (/= (arm-bus-read8 (+ #x00010300 i)) (arm-bus-read8 (+ #x00010000 i)))
            (setq dec-eq 0)))
        (dotimes (i 16)
          (when (/= (arm-bus-read8 (+ #x00010110 i)) (arm-bus-read8 (+ #x00010280 i)))
            (setq diff-unchain 1))
          (when (/= (arm-bus-read8 (+ #x00010380 i)) (logand (+ #xC0 i) #xFF))
            (setq copy-eq 0))
          (when (/= (aref sys.gc::*hw-aes-cur-iv* i) (aref saved-iv i))
            (setq iv-kept 0))
          (when (or (/= (aref sys.gc::*ios-aes-key* i) (logand (+ #xA0 i) #xFF))
                    (/= (aref sys.gc::*ios-aes-iv* i)  (logand (+ #xB0 i) #xFF)))
            (setq iso-ok 0)))
        (format t "aes-chain: src ~8,'0X/~8,'0X dst ~8,'0X/~8,'0X chain ~D diff ~D dec ~D copy ~D ivk ~D iso ~D irq ~D~%"
                s1 s2 d1 d2 chain-eq diff-unchain dec-eq copy-eq iv-kept iso-ok irq-aes))))
  (arm-bus-write32 #x0D800030 sys.gc::+hw-irq-aes+)
  (arm-bus-write32 #x0D800038 sys.gc::+hw-irq-aes+))

;; 2. Hollywood SHA-1 (#x0D030000): 2-chunk streaming DMA from Starlet SRAM, exact digest,
;;    single 2-block equivalence, *IOS-SHA-H* isolation, and dual-CPU +HW-IRQ-SHA+ latch.
;; UNVERIFIED against live Hollywood hardware.
(setf (aref sys.gc::*ios-sha-h* 0) #x01020304
      (aref sys.gc::*ios-sha-h* 1) #x11223344
      (aref sys.gc::*ios-sha-h* 2) #x55667788
      (aref sys.gc::*ios-sha-h* 3) #x99AABBCC
      (aref sys.gc::*ios-sha-h* 4) #xDDEEFF00)
;; 60-byte message (0x00..0x3B) padded per FIPS 180-4 to 128 bytes in Starlet SRAM #x0D400200.
(dotimes (i 128)
  (arm-bus-write8 (+ #x0D400200 i) 0))
(dotimes (i 60)
  (arm-bus-write8 (+ #x0D400200 i) i))
(arm-bus-write8 (+ #x0D400200 60) #x80)
(arm-bus-write8 (+ #x0D400200 126) #x01)
(arm-bus-write8 (+ #x0D400200 127) #xE0)
(arm-bus-write32 #x0D030008 #x67452301)
(arm-bus-write32 #x0D03000C #xEFCDAB89)
(arm-bus-write32 #x0D030010 #x98BADCFE)
(arm-bus-write32 #x0D030014 #x10325476)
(arm-bus-write32 #x0D030018 #xC3D2E1F0)
(arm-bus-write32 #x0D030004 #x0D400200)
(arm-bus-write32 #x0D030000 #x80000000) ; chunk 0 (64 bytes)
(let ((s1 (arm-bus-read32 #x0D030004)))
  (arm-bus-write32 #x0D030000 #xC0000000) ; chunk 1 (64 bytes) + IRQ
  (let ((s2 (arm-bus-read32 #x0D030004))
        (h0 (arm-bus-read32 #x0D030008))
        (h1 (arm-bus-read32 #x0D03000C))
        (h2 (arm-bus-read32 #x0D030010))
        (h3 (arm-bus-read32 #x0D030014))
        (h4 (arm-bus-read32 #x0D030018))
        (irq-sha (if (and (/= (logand (arm-bus-read32 #x0D800030) sys.gc::+hw-irq-sha+) 0)
                          (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-sha+) 0))
                     1 0)))
    ;; Re-run as a single 2-block DMA EXEC and verify identical digest.
    (arm-bus-write32 #x0D030008 #x67452301)
    (arm-bus-write32 #x0D03000C #xEFCDAB89)
    (arm-bus-write32 #x0D030010 #x98BADCFE)
    (arm-bus-write32 #x0D030014 #x10325476)
    (arm-bus-write32 #x0D030018 #xC3D2E1F0)
    (arm-bus-write32 #x0D030004 #x0D400200)
    (arm-bus-write32 #x0D030000 #x80000001)
    (let ((eq (if (and (= h0 (arm-bus-read32 #x0D030008))
                       (= h1 (arm-bus-read32 #x0D03000C))
                       (= h2 (arm-bus-read32 #x0D030010))
                       (= h3 (arm-bus-read32 #x0D030014))
                       (= h4 (arm-bus-read32 #x0D030018)))
                  1 0))
          (iso (if (and (= (aref sys.gc::*ios-sha-h* 0) #x01020304)
                        (= (aref sys.gc::*ios-sha-h* 1) #x11223344)
                        (= (aref sys.gc::*ios-sha-h* 2) #x55667788)
                        (= (aref sys.gc::*ios-sha-h* 3) #x99AABBCC)
                        (= (aref sys.gc::*ios-sha-h* 4) #xDDEEFF00))
                   1 0)))
      (format t "sha-stream: src ~8,'0X/~8,'0X h ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X eq ~D iso ~D irq ~D~%"
              s1 s2 h0 h1 h2 h3 h4 eq iso irq-sha))))
(arm-bus-write32 #x0D800030 sys.gc::+hw-irq-sha+)
(arm-bus-write32 #x0D800038 sys.gc::+hw-irq-sha+)

;; 3. HW_GPIOB (#x0D8000C0..#x0D8000D4): DIR output masking, INTLVL rising/falling polarity,
;;    INTMASK gating & re-assert, and W1C clearing +HW-IRQ-GPIO+ on both CPUs.
;; UNVERIFIED against live Hollywood hardware.
(arm-bus-write32 #x0D8000C0 #x00000004) ; OUT bit 2 = 1
(arm-bus-write32 #x0D8000C4 #x00000004) ; DIR bit 2 = output; bits 0,1 = input
(arm-bus-write32 #x0D8000CC #x00000001) ; INTLVL: bit 0 rising, bit 1 falling
(arm-bus-write32 #x0D8000D4 #x00000003) ; INTMASK: bits 0,1 enabled
(flet ((gpio-irq-p ()
         (if (and (/= (logand (arm-bus-read32 #x0D800030) sys.gc::+hw-irq-gpio+) 0)
                  (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-gpio+) 0))
             1 0)))
  (sys.gc::hw-gpiob-drive #x00000004 #x00000000) ; ignored for output pin
  (let ((in0 (arm-bus-read32 #x0D8000C8)))
    (sys.gc::hw-gpiob-drive #x00000001 #x00000001) ; rising on bit 0 -> latch + IRQ
    (let ((f1 (arm-bus-read32 #x0D8000D0)) (i1 (gpio-irq-p)))
      (arm-bus-write32 #x0D8000D0 #x00000001)      ; W1C bit 0 -> clear IRQ
      (let ((f2 (arm-bus-read32 #x0D8000D0)) (i2 (gpio-irq-p)))
        (sys.gc::hw-gpiob-drive #x00000002 #x00000002) ; rising on bit 1 (INTLVL=0) -> no latch
        (let ((f3 (arm-bus-read32 #x0D8000D0)) (i3 (gpio-irq-p)))
          (sys.gc::hw-gpiob-drive #x00000002 #x00000000) ; falling on bit 1 -> latch + IRQ
          (let ((f4 (arm-bus-read32 #x0D8000D0)) (i4 (gpio-irq-p)))
            (arm-bus-write32 #x0D8000D4 #x00000000)      ; mask off -> drops IRQ
            (let ((i5 (gpio-irq-p)))
              (arm-bus-write32 #x0D8000D4 #x00000002)    ; mask on -> re-asserts IRQ
              (let ((i6 (gpio-irq-p)))
                (arm-bus-write32 #x0D8000D0 #x00000002)  ; W1C bit 1 -> clear IRQ
                (let ((f7 (arm-bus-read32 #x0D8000D0)) (i7 (gpio-irq-p)))
                  (format t "gpiob-pol: in ~8,'0X flg ~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X irq ~D/~D/~D/~D/~D/~D/~D~%"
                          in0 f1 f2 f3 f4 f7 i1 i2 i3 i4 i5 i6 i7))))))))))

;; 4. HW_TIMER (#x0D800010) + HW_ALARM (#x0D800014): 32-bit wraparound across 0,
;;    single-shot IRQ into both PPC/ARM flag regs, and cancel on HW_ALARM = 0.
(arm-bus-write32 #x0D800030 #xFFFFFFFF)
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write32 #x0D800010 #xFFFFFFF0)
(arm-bus-write32 #x0D800014 #x00000010)
(let ((p0 (logand (arm-bus-read32 #x0D800030) sys.gc::+hw-irq-timer+))
      (a0 (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-timer+)))
  (arm-bus-write32 #x0D800010 #x00000008)
  (let ((p1 (logand (arm-bus-read32 #x0D800030) sys.gc::+hw-irq-timer+))
        (a1 (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-timer+)))
    (arm-bus-write32 #x0D800010 #x00000010)
    (let ((p2 (logand (arm-bus-read32 #x0D800030) sys.gc::+hw-irq-timer+))
          (a2 (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-timer+)))
      (arm-bus-write32 #x0D800030 sys.gc::+hw-irq-timer+)
      (arm-bus-write32 #x0D800038 sys.gc::+hw-irq-timer+)
      (arm-bus-write32 #x0D800010 #x00000020)
      (let ((p3 (logand (arm-bus-read32 #x0D800030) sys.gc::+hw-irq-timer+))
            (a3 (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-timer+)))
        (arm-bus-write32 #x0D800014 #x00000050)
        (arm-bus-write32 #x0D800014 #x00000000) ; cancel
        (arm-bus-write32 #x0D800010 #x00000060)
        (let ((p4 (logand (arm-bus-read32 #x0D800030) sys.gc::+hw-irq-timer+))
              (a4 (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-timer+)))
          (format t "timer-wrap: ppc ~D/~D/~D/~D/~D arm ~D/~D/~D/~D/~D~%"
                  p0 p1 p2 p3 p4 a0 a1 a2 a3 a4))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
