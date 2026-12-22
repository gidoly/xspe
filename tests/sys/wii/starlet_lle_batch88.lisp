;;;; starlet_lle_batch88.lisp - Wii LLE Batch 88: Full HW_AHBPROT Multi-Device Gating Matrix.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies Broadway vs Starlet access gating across all 15 HW_AHBPROT domains:
;;;;   EHCI, OHCI0, OHCI1, SD0, SD1, NAND, AES, SHA, DI, SI, EXI, AI, GPIO, MEM,
;;;;   and PPC-protected write registers (bit 31, +hw-ahbprot-ppc+).
;;;;
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

(defun b88-dev-bit (idx)
  (declare (type u32 idx))
  (cond ((= idx 0)  sys.gc::+hw-ahbprot-ehci+)
        ((= idx 1)  sys.gc::+hw-ahbprot-ohci0+)
        ((= idx 2)  sys.gc::+hw-ahbprot-ohci1+)
        ((= idx 3)  sys.gc::+hw-ahbprot-sd0+)
        ((= idx 4)  sys.gc::+hw-ahbprot-sd1+)
        ((= idx 5)  sys.gc::+hw-ahbprot-nand+)
        ((= idx 6)  sys.gc::+hw-ahbprot-aes+)
        ((= idx 7)  sys.gc::+hw-ahbprot-sha+)
        ((= idx 8)  sys.gc::+hw-ahbprot-di+)
        ((= idx 9)  sys.gc::+hw-ahbprot-si+)
        ((= idx 10) sys.gc::+hw-ahbprot-exi+)
        ((= idx 11) sys.gc::+hw-ahbprot-ai+)
        ((= idx 12) sys.gc::+hw-ahbprot-gpio+)
        ((= idx 13) sys.gc::+hw-ahbprot-mem+)
        (t 0)))

(defun b88-dev-off (idx)
  (declare (type u32 idx))
  (cond ((= idx 0)  #x40024) ; EHCI PERIODICLISTBASE
        ((= idx 1)  #x50018) ; OHCI0 HcHCCA
        ((= idx 2)  #x60018) ; OHCI1 HcHCCA
        ((= idx 3)  #x70008) ; SDHC0 ARGUMENT
        ((= idx 4)  #x80008) ; SDHC1 ARGUMENT
        ((= idx 5)  #x10004) ; HW_NAND_CONF
        ((= idx 6)  #x20004) ; HW_AES_SRC
        ((= idx 7)  #x30004) ; HW_SHA_SRC
        ((= idx 8)  #x06008) ; DI_CMDBUF0
        ((= idx 9)  #x06430) ; SI_POLL
        ((= idx 10) #x06804) ; EXI0_MAR
        ((= idx 11) #x06C04) ; AI_VR
        ((= idx 12) #x000EC) ; HW_GPIO_INTLVL
        ((= idx 13) #xB4000) ; HW_MEM_DDR[0]
        (t 0)))

(defun b88-dev-seed (idx)
  (declare (type u32 idx))
  (wrap 32 (+ #x11000001 idx)))

(defun b88-dev-ppc (idx)
  (declare (type u32 idx))
  (wrap 32 (+ #x22000001 idx)))

(defun b88-ppc-off (idx)
  (declare (type u32 idx))
  (cond ((= idx 0) #x060) ; HW_SRNPROT
        ((= idx 1) #x064) ; HW_AHBPROT
        ((= idx 2) #x070) ; HW_AIPPROT
        ((= idx 3) #x0D8) ; HW_GPIOB_STRAPS
        ((= idx 4) #x0DC) ; HW_GPIOB_OWNER
        ((= idx 5) #x0F8) ; HW_GPIO_STRAPS
        ((= idx 6) #x18C) ; HW_BOOT0
        ((= idx 7) #x194) ; HW_RESETS
        ((= idx 8) #x1EC) ; HW_OTP_CMD
        ((= idx 9) #x1F0) ; HW_OTP_DATA
        (t 0)))

;; ---- Part 1: Reset & full lock (HW_AHBPROT = 0) ----
(gc-reset)
(starlet-reset)

(let ((def-ahb (sys.gc::hw-read32 #x064)))
  (declare (type u32 def-ahb))
  ;; Seed all 14 gated peripheral regs + HW_AIPPROT (#x070) + HW_GPIO_STRAPS (#x0F8) via Starlet.
  (dotimes (i 14)
    (starlet-mmio-write32 (logior #x0D800000 (b88-dev-off i)) (b88-dev-seed i)))
  (starlet-mmio-write32 #x0D800070 #x1100000F)
  (starlet-mmio-write32 #x0D8000F8 #x12345678)

  ;; Lock HW_AHBPROT = 0 via Starlet.
  (starlet-mmio-write32 #x0D800064 0)

  (let ((rd-ok 0)
        (wr-blk 0)
        (arm-ok 0))
    (declare (type u32 rd-ok wr-blk arm-ok))
    (dotimes (i 14)
      (let ((off (b88-dev-off i))
            (seed (b88-dev-seed i)))
        (declare (type u32 off seed))
        (when (/= (sys.gc::hw-read32 off) 0)
          (setq rd-ok (+ rd-ok 1)))
        (sys.gc::hw-write32 off (wrap 32 (+ #xBAD00000 i)))
        (when (= (starlet-mmio-read32 (logior #x0D800000 off)) seed)
          (setq wr-blk (+ wr-blk 1))
          (setq arm-ok (+ arm-ok 1)))))
    ;; Also check HW_AIPPROT (#x070) is blocked to Broadway writes and readable by Starlet.
    (sys.gc::hw-write32 #x070 #xBAD0000F)
    (when (= (starlet-mmio-read32 #x0D800070) #x1100000F)
      (setq wr-blk (+ wr-blk 1))
      (setq arm-ok (+ arm-ok 1)))
    (format t "locked: def ~8,'0X ahb ~8,'0X rd-ok ~D/14 wr-blk ~D/15 arm-ok ~D/15~%"
            def-ahb (sys.gc::hw-read32 #x064) rd-ok wr-blk arm-ok)))

;; ---- Part 2: 14x14 selective single-bit isolation matrix ----
(let ((self-rd 0)
      (other-rd-blk 0)
      (self-wr 0)
      (other-wr-blk 0))
  (declare (type u32 self-rd other-rd-blk self-wr other-wr-blk))
  (dotimes (i 14)
    (let ((bit (b88-dev-bit i))
          (off-i (b88-dev-off i))
          (seed-i (b88-dev-seed i))
          (ppc-i (b88-dev-ppc i)))
      (declare (type u32 bit off-i seed-i ppc-i))
      (starlet-mmio-write32 #x0D800064 bit)
      ;; Read isolation check
      (dotimes (j 14)
        (let ((off-j (b88-dev-off j))
              (rv (sys.gc::hw-read32 (b88-dev-off j))))
          (declare (type u32 off-j rv))
          (if (= i j)
              (when (and (= rv seed-i) (= (sys.gc::hw-ppc-ahb-read-allowed-p off-j) 1))
                (setq self-rd (+ self-rd 1)))
              (when (and (= rv 0) (= (sys.gc::hw-ppc-ahb-read-allowed-p off-j) 0))
                (setq other-rd-blk (+ other-rd-blk 1))))))
      ;; Write isolation check
      (dotimes (j 14)
        (let ((off-j (b88-dev-off j)))
          (declare (type u32 off-j))
          (if (= i j)
              (progn
                (sys.gc::hw-write32 off-j ppc-i)
                (when (and (= (starlet-mmio-read32 (logior #x0D800000 off-j)) ppc-i)
                           (= (sys.gc::hw-ppc-ahb-write-allowed-p off-j) 1))
                  (setq self-wr (+ self-wr 1))))
              (progn
                (sys.gc::hw-write32 off-j (wrap 32 (+ #xDEAD0000 j)))
                (when (and (= (starlet-mmio-read32 (logior #x0D800000 off-j)) (b88-dev-seed j))
                           (= (sys.gc::hw-ppc-ahb-write-allowed-p off-j) 0))
                  (setq other-wr-blk (+ other-wr-blk 1)))))))
      ;; Restore device i seed via Starlet before next iteration.
      (starlet-mmio-write32 (logior #x0D800000 off-i) seed-i)))
  (format t "matrix: devs 14 self-rd ~D/14 other-rd-blk ~D/182 self-wr ~D/14 other-wr-blk ~D/182~%"
          self-rd other-rd-blk self-wr other-wr-blk))

;; ---- Part 3: Bit 31 (+hw-ahbprot-ppc+) PPC-protected write gating ----
(let ((blk-cnt 0)
      (en-cnt 0)
      (other-blk 0))
  (declare (type u32 blk-cnt en-cnt other-blk))
  ;; All 14 peripheral bits enabled, bit 31 = 0: all 10 PPC-protected writes blocked.
  (starlet-mmio-write32 #x0D800064 #x003FFFFF)
  (dotimes (k 10)
    (when (= (sys.gc::hw-ppc-ahb-write-allowed-p (b88-ppc-off k)) 0)
      (setq blk-cnt (+ blk-cnt 1))))
  (sys.gc::hw-write32 #x070 #xBAD00070)
  (sys.gc::hw-write32 #x0F8 #xBAD000F8)
  ;; Only bit 31 enabled, all 14 peripheral bits = 0: all 10 PPC-protected writes enabled.
  (starlet-mmio-write32 #x0D800064 sys.gc::+hw-ahbprot-ppc+)
  (dotimes (k 10)
    (when (= (sys.gc::hw-ppc-ahb-write-allowed-p (b88-ppc-off k)) 1)
      (setq en-cnt (+ en-cnt 1))))
  (sys.gc::hw-write32 #x070 #x2200000F)
  (sys.gc::hw-write32 #x0F8 #x55AA55AA)
  (let ((aip-val (starlet-mmio-read32 #x0D800070))
        (f8-rd (sys.gc::hw-read32 #x0F8))
        (f8-wr (starlet-mmio-read32 #x0D8000F8)))
    (declare (type u32 aip-val f8-rd f8-wr))
    (dotimes (i 14)
      (when (= (sys.gc::hw-read32 (b88-dev-off i)) 0)
        (setq other-blk (+ other-blk 1))))
    (format t "ppc31: blk ~D/10 en ~D/10 aip ~8,'0X f8r ~8,'0X f8w ~8,'0X other-blk ~D/14~%"
            blk-cnt en-cnt aip-val f8-rd f8-wr other-blk)))

;; ---- Part 4: Restore full access (HW_AHBPROT = FFFFFFFFh) ----
(starlet-mmio-write32 #x0D800064 #xFFFFFFFF)
(format t "restore: ahb ~8,'0X ehci ~8,'0X mem ~8,'0X unknown ~D unmapped ~D~%"
        (sys.gc::hw-read32 #x064)
        (sys.gc::hw-read32 #x40024)
        (sys.gc::hw-read32 #xB4000)
        sys.gc::*io-unknown-count*
        *starlet-unmapped*)
