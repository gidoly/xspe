;;;; starlet_lle_batch61.lisp - Wii LLE Batch 61: end-to-end Starlet boot0 ->
;;;; NAND -> AES-128-CBC -> SHA-1 -> HW_BOOT0 sticky disable -> SRAM boot1 ->
;;;; HW_RESETS Broadway release, /dev/di DVDLowOpenPartition pre-open out0 wrap
;;;; guard, dual-CPU IPC LLE doorbell round-trip, /dev/es content lifecycle &
;;;; seek guards, and /dev/fs virtual NAND lifecycle & wrap guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. End-to-end Starlet boot0 -> NAND page 0 -> AES-128-CBC decrypt -> SHA-1
;;    verify -> HW_BOOT0 sticky disable -> SRAM boot1 -> HW_RESETS Broadway release.
;; UNVERIFIED against live Hollywood boot0/NAND/AES/SHA/reset timing.
(gc-reset)
(starlet-reset)
(sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x30)) ; hold Broadway in reset
(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (plain #x0D400400)
      (cipher #x0D400500)
      (nand-dst #x0D400600)
      (boot1-dst #x0D400800))
  ;; Seed 64-byte boot1 image (LE ARM926EJ-S) in SRAM plain buffer:
  ;; releases Broadway RSTB_CPU|SRSTB_CPU via HW_RESETS, loads R2=B0071001h, halts.
  (starlet-phys-write32 (+ plain #x00) #xE59F0010) ; LDR R0, =0D800194h (HW_RESETS)
  (starlet-phys-write32 (+ plain #x04) #xE5901000) ; LDR R1, [R0]
  (starlet-phys-write32 (+ plain #x08) #xE3811030) ; ORR R1, R1, #0x30
  (starlet-phys-write32 (+ plain #x0C) #xE5801000) ; STR R1, [R0]
  (starlet-phys-write32 (+ plain #x10) #xE59F2004) ; LDR R2, =B0071001h
  (starlet-phys-write32 (+ plain #x14) #xEAFFFFFE) ; B .
  (starlet-phys-write32 (+ plain #x18) #x0D800194) ; HW_RESETS
  (starlet-phys-write32 (+ plain #x1C) #xB0071001) ; boot1 marker
  ;; Compute reference SHA-1(boot1) (64B = 1 block).
  (starlet-mmio-write32 #x0D030008 #x67452301)
  (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
  (starlet-mmio-write32 #x0D030010 #x98BADCFE)
  (starlet-mmio-write32 #x0D030014 #x10325476)
  (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)
  (starlet-mmio-write32 #x0D030004 plain)
  (starlet-mmio-write32 #x0D030000 #x80000000)
  (let ((h0 (starlet-mmio-read32 #x0D030008))
        (h1 (starlet-mmio-read32 #x0D03000C))
        (h2 (starlet-mmio-read32 #x0D030010))
        (h3 (starlet-mmio-read32 #x0D030014))
        (h4 (starlet-mmio-read32 #x0D030018)))
    ;; Encrypt boot1 (4 blocks = 64B) via Hollywood AES-128-CBC and store in NAND page 0.
    (starlet-mmio-write32 #x0D02000C #x00112233)
    (starlet-mmio-write32 #x0D02000C #x44556677)
    (starlet-mmio-write32 #x0D02000C #x8899AABB)
    (starlet-mmio-write32 #x0D02000C #xCCDDEEFF)
    (dotimes (i 4) (starlet-mmio-write32 #x0D020010 0))
    (starlet-mmio-write32 #x0D020004 plain)
    (starlet-mmio-write32 #x0D020008 cipher)
    (starlet-mmio-write32 #x0D020000 #x90000003)
    (dotimes (i 64)
      (starlet-nand-poke8 0 i (starlet-phys-read8 (+ cipher i))))
    ;; Read NAND page 0 into SRAM, AES-decrypt to boot1-dst, and verify SHA-1.
    (starlet-mmio-write32 #x0D010008 0)
    (starlet-mmio-write32 #x0D01000C 0)
    (starlet-mmio-write32 #x0D010010 nand-dst)
    (starlet-mmio-write32 #x0D010000 #xD0300040)
    (dotimes (i 4) (starlet-mmio-write32 #x0D020010 0))
    (starlet-mmio-write32 #x0D020004 nand-dst)
    (starlet-mmio-write32 #x0D020008 boot1-dst)
    (starlet-mmio-write32 #x0D020000 #x98000003)
    (starlet-mmio-write32 #x0D030008 #x67452301)
    (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
    (starlet-mmio-write32 #x0D030010 #x98BADCFE)
    (starlet-mmio-write32 #x0D030014 #x10325476)
    (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)
    (starlet-mmio-write32 #x0D030004 boot1-dst)
    (starlet-mmio-write32 #x0D030000 #x80000000)
    (let ((sha-diff (if (and (= h0 (starlet-mmio-read32 #x0D030008))
                             (= h1 (starlet-mmio-read32 #x0D03000C))
                             (= h2 (starlet-mmio-read32 #x0D030010))
                             (= h3 (starlet-mmio-read32 #x0D030014))
                             (= h4 (starlet-mmio-read32 #x0D030018)))
                        0 1)))
      ;; Load boot0 ROM at FFFF0000h: disable HW_BOOT0 bit 12 and BX to SRAM boot1.
      (starlet-boot0-write32 #x00 #xE59F0010) ; LDR R0, =0D80018Ch (HW_BOOT0)
      (starlet-boot0-write32 #x04 #xE3A01A01) ; MOV R1, #0x1000
      (starlet-boot0-write32 #x08 #xE59F200C) ; LDR R2, =0D400800h (boot1)
      (starlet-boot0-write32 #x0C #xE5801000) ; STR R1, [R0]
      (starlet-boot0-write32 #x10 #xE12FFF12) ; BX R2
      ;; Mirror BX R2 in SRAM at 0D400010h so fetch at FFFF0010h succeeds right after boot0 unmaps itself.
      (starlet-phys-write32 #x0D400010 #xE12FFF12)
      (starlet-boot0-write32 #x14 #xEAFFFFFE) ; B .
      (starlet-boot0-write32 #x18 #x0D80018C) ; HW_BOOT0
      (starlet-boot0-write32 #x1C #x0D400800) ; boot1 entry
      (setf (arm-cpsr *starlet*) #xD3
            (arm-pc *starlet*) #xFFFF0000
            (arm-npc *starlet*) #xFFFF0004)
      (starlet-step 11)
      (format t "boot0-chain: sha ~D b0 ~D rst ~D/~D r2 ~X pc ~X insns ~D~%"
              sha-diff
              (starlet-boot0-active-p)
              rst-before
              (if (sys.gc::hw-ppc-in-reset-p) 1 0)
              (aref (arm-r *starlet*) 2)
              (arm-pc *starlet*)
              *starlet-insns*))))

;; 2. /dev/di DVDLowOpenPartition (#x8B) pre-open out0 u32-wrap guard.
;; UNVERIFIED exact hardware error code for wrapping /dev/di IOCTLV outputs.
(gc-reset)
(let ((vec #x10040100)
      (in0 #x10040120)
      (out1 #x10040140)
      (out0-ok #x10040180)
      (tmd0 sys.gc::*wii-part-tmd-size*))
  (sys.gc::gc-write32 in0 0)
  (sys.gc::gc-write32 (+ in0 4) 0)
  (sys.gc::gc-write32 vec in0)
  (sys.gc::gc-write32 (+ vec 4) 8)
  (sys.gc::gc-write32 (+ vec 8) #xFFFFFFF8)
  (sys.gc::gc-write32 (+ vec 12) 64)
  (sys.gc::gc-write32 (+ vec 16) out1)
  (sys.gc::gc-write32 (+ vec 20) 4)
  (let ((wrp (sys.gc::ios-handle-di-ioctlv #x8B 1 2 vec)))
    (sys.gc::gc-write32 (+ vec 8) out0-ok)
    (let ((nodisc (sys.gc::ios-handle-di-ioctlv #x8B 1 2 vec)))
      (format t "di-openpart-wrap: tmd0 ~D wrp ~X nodisc ~D~%"
              tmd0 wrp nodisc))))

;; 3. Dual-CPU Broadway <-> Starlet IPC LLE doorbell round-trip.
;; UNVERIFIED against live Hollywood IPC IRQ edge/level timing.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x034 sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80003C sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80000C #x30)
(sys.gc::hw-write32 #x004 #x30)
(sys.gc::hw-write32 #x000 #x10026000)
(sys.gc::hw-write32 #x004 #x31) ; X1
(starlet-update-irqs)
(let ((a-flag1 (if (/= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-ipc+) 0) 1 0))
      (a-line1 (arm-irq-line *starlet*)))
  (starlet-mmio-write32 #x0D800008 #x10026000)
  (starlet-mmio-write32 #x0D80000C #x37) ; W1C X1, W1S Y1|Y2
  (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-ipc+)
  (let ((p-flag1 (if (/= (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-ipc+) 0) 1 0))
        (a-clr1 (if (/= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-ipc+) 0) 1 0)))
    (sys.gc::hw-write32 #x004 #x3E) ; W1C Y1|Y2, W1S X2
    (sys.gc::hw-write32 #x030 sys.gc::+hw-irq-ipc+)
    (starlet-mmio-write32 #x0D80000C #x38) ; W1C X2
    (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-ipc+)
    (format t "ipc-doorbell: a1 ~D/~D p1 ~D/~D idle ~X/~D/~D~%"
            a-flag1 a-line1 p-flag1 a-clr1
            (logand (starlet-mmio-read32 #x0D80000C) #x0F)
            (if (/= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-ipc+) 0) 1 0)
            (arm-irq-line *starlet*))))

;; 4. /dev/es content lifecycle, ES_LAUNCHTITLE, and seek/overflow guards.
(gc-reset)
(let ((vec #x10040200)
      (b0 #x10040240)
      (b1 #x10040250)
      (b2 #x10040260)
      (out0 #x10040280))
  ;; ES_LAUNCHTITLE (#x08): 00010001 / 12345678
  (sys.gc::gc-write32 b0 #x00010001)
  (sys.gc::gc-write32 (+ b0 4) #x12345678)
  (sys.gc::gc-write32 vec b0)
  (sys.gc::gc-write32 (+ vec 4) 8)
  (let ((lt (sys.gc::ios-es-ioctlv #x08 1 0 vec)))
    ;; ES_GETTITLEID (#x20)
    (sys.gc::gc-write32 vec out0)
    (sys.gc::gc-write32 (+ vec 4) 8)
    (sys.gc::ios-es-ioctlv #x20 0 1 vec)
    (let ((tid-hi (sys.gc::gc-read32 out0))
          (tid-lo (sys.gc::gc-read32 (+ out0 4))))
      ;; ES_GETSTOREDTMDSIZE (#x2C)
      (sys.gc::gc-write32 (+ vec 4) 4)
      (sys.gc::ios-es-ioctlv #x2C 0 1 vec)
      (let ((tmd-sz (sys.gc::gc-read32 out0)))
        ;; ES_OPENCONTENT (#x16)
        (sys.gc::gc-write32 b0 0)
        (sys.gc::gc-write32 vec b0)
        (sys.gc::gc-write32 (+ vec 4) 4)
        (let ((cfd (sys.gc::ios-es-ioctlv #x16 1 0 vec)))
          ;; ES_SEEKCONTENT (#x23): whence 0, 1, 2, invalid 3, overflow
          (sys.gc::gc-write32 b0 cfd)
          (sys.gc::gc-write32 vec b0)
          (sys.gc::gc-write32 (+ vec 4) 4)
          (sys.gc::gc-write32 (+ vec 8) b1)
          (sys.gc::gc-write32 (+ vec 12) 4)
          (sys.gc::gc-write32 (+ vec 16) b2)
          (sys.gc::gc-write32 (+ vec 20) 4)
          (sys.gc::gc-write32 b1 16) (sys.gc::gc-write32 b2 0)
          (let ((sk0 (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
            (sys.gc::gc-write32 b1 8) (sys.gc::gc-write32 b2 1)
            (let ((sk1 (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
              (sys.gc::gc-write32 b1 0) (sys.gc::gc-write32 b2 2)
              (let ((sk2 (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
                (sys.gc::gc-write32 b1 0) (sys.gc::gc-write32 b2 3)
                (let ((sk-bad (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
                  (sys.gc::gc-write32 b1 1) (sys.gc::gc-write32 b2 2)
                  (let ((sk-ovf (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
                    ;; Seek back to 16 and read 4 bytes (#x40 + 16 = #x50).
                    (sys.gc::gc-write32 b1 16) (sys.gc::gc-write32 b2 0)
                    (sys.gc::ios-es-ioctlv #x23 3 0 vec)
                    (sys.gc::gc-write32 (+ vec 8) out0)
                    (sys.gc::gc-write32 (+ vec 12) 4)
                    (let ((rd (sys.gc::ios-es-ioctlv #x0A 1 1 vec))
                          (rd0 (sys.gc::gc-read8 out0))
                          (cl0 (sys.gc::ios-es-ioctlv #x0B 1 0 vec))
                          (cl1 (sys.gc::ios-es-ioctlv #x0B 1 0 vec)))
                      (format t "es-lifecycle: lt ~D tid ~X/~X tmd ~D cfd ~D sk ~D/~D/~D/~X/~X rd ~D/~X cl ~D/~X~%"
                              lt tid-hi tid-lo tmd-sz cfd sk0 sk1 sk2 sk-bad sk-ovf rd rd0 cl0 cl1))))))))))))

;; 5. /dev/fs virtual NAND file lifecycle, seek guards, stats, and wrap guards.
(gc-reset)
(let ((attr #x10040300)
      (buf #x10040380)
      (out0 #x100403C0))
  (dotimes (i 74) (sys.gc::gc-write8 (+ attr i) 0))
  (sys.gc::gc-write32 attr #x1001)
  (sys.gc::gc-write16 (+ attr 4) #x3031)
  ;; Path "/tmp/t61" at attr+6
  (sys.gc::gc-write8 (+ attr 6) 47)  ; '/'
  (sys.gc::gc-write8 (+ attr 7) 116) ; 't'
  (sys.gc::gc-write8 (+ attr 8) 109) ; 'm'
  (sys.gc::gc-write8 (+ attr 9) 112) ; 'p'
  (sys.gc::gc-write8 (+ attr 10) 47) ; '/'
  (sys.gc::gc-write8 (+ attr 11) 116); 't'
  (sys.gc::gc-write8 (+ attr 12) 54) ; '6'
  (sys.gc::gc-write8 (+ attr 13) 49) ; '1'
  (sys.gc::gc-write8 (+ attr 14) 0)
  (let ((cf (sys.gc::ios-fs-ioctl #x09 attr 74 0 0))
        (slot (sys.gc::ios-fs-open-file (+ attr 6))))
    (dotimes (i 8) (sys.gc::gc-write8 (+ buf i) (+ #xA0 i)))
    (let ((wr (sys.gc::ios-fs-write slot 0 buf 8))
          (wr-wrap (sys.gc::ios-fs-write slot 0 #xFFFFFFFC 8))
          (sk-ok (sys.gc::ios-fs-seek slot 2 3 1))
          (sk-neg (sys.gc::ios-fs-seek slot 0 #xFFFFFFFF 0))
          (st (sys.gc::ios-fs-file-ioctl slot 5 #x0B out0 8))
          (st-sz (sys.gc::gc-read32 out0))
          (st-pos (sys.gc::gc-read32 (+ out0 4)))
          (rd (sys.gc::ios-fs-read slot 4 buf 4))
          (rd-b0 (sys.gc::gc-read8 buf))
          (rd-wrap (sys.gc::ios-fs-read slot 0 #xFFFFFFFC 8))
          (del (sys.gc::ios-fs-ioctl #x07 (+ attr 6) 9 0 0))
          (reopen (sys.gc::ios-fs-open-file (+ attr 6))))
      (format t "fs-lifecycle: cf ~D wr ~D/~X sk ~D/~X st ~D/~D/~D rd ~D/~X/~X del ~D ro ~X~%"
              cf wr wr-wrap sk-ok sk-neg st st-sz st-pos rd rd-b0 rd-wrap del reopen))))

(format t "err: unmapped ~D unknown ~D~%" *starlet-unmapped* sys.gc::*io-unknown-count*)
