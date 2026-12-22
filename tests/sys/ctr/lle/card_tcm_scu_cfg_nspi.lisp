;;;; card_tcm_scu_cfg_nspi.lisp - Batch 7 LLE tests: NTRCARD/CTRCARD sub-word command lanes,
;;;;                              NTRCARD 0-word IRQ & empty-slot DRQ clear, ARM946E-S TCM load mode,
;;;;                              New3DS CFG11/PDN_LGR Old3DS gating, MPCore SCU sub-word power lanes,
;;;;                              NSPI bus-isolated CS, and FIRM loader bounds/reset hardening.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun nvram-cmd-addr (cmd addr)
  (declare (type u8 cmd) (type u32 addr))
  (logior cmd
          (ash (ldb (byte 8 16) addr) 8)
          (ash (ldb (byte 8 8) addr) 16)
          (ash (ldb (byte 8 0) addr) 24)))

(defun test-card-subword-irq-and-drq ()
  ;; Group 1: NTRCARD/CTRCARD 8/16-bit command register lanes, NTRCARD 0-word IRQ & DRQ clear.
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; NTRCARD byte & halfword writes across #x10004008..#x1000400F
    (lle-write8 1 #x10004008 #xB7)
    (lle-write8 1 #x10004009 #x00)
    (lle-write8 1 #x1000400A #x00)
    (lle-write8 1 #x1000400B #x02)
    (lle-write16 1 #x1000400C #x1200)
    (lle-write16 1 #x1000400E #x5634)
    (check-eq 1 (lle-read32 1 #x10004008) #x020000B7)
    (check-eq 2 (lle-read32 1 #x1000400C) #x56341200)
    (check-eq 3 (lle-read8 1 #x1000400B) #x02)
    (check-eq 4 (lle-read16 1 #x1000400E) #x5634)
    ;; Seed 1024-byte NTR ROM with #xCAFEBABE at offset #x200 and execute 1-word #xB7 read
    (lle-write32 0 #x20004200 #xCAFEBABE)
    (check-eq 5 (card-load-rom #x20004000 1024 0) 1024)
    (lle-write32 1 #x10004004 #xA7000000)
    (check-eq 6 (lle-read32 1 #x10004010) #xCAFEBABE)
    ;; NTRCARD 0-word transfer completion fires ARM9 IRQ 23 when AUXSPICNT bit 14 is set
    (lle-write32 1 #x10001000 (ash 1 23))
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write16 1 #x10004000 #xC000)
    (lle-write8 1 #x10004008 #x9F)
    (lle-write32 1 #x10004004 #xA0000000)
    (check-eq 7 (logand (lle-read32 1 #x10001004) (ash 1 23)) (ash 1 23))
    (check-eq 8 (arm-irq-line *arm9*) 1)
    (lle-write32 1 #x10001004 (ash 1 23))
    (lle-write8 1 #x10004008 #xB7)
    (lle-write32 1 #x10004004 #xA0000000)
    (check-eq 9 (logand (lle-read32 1 #x10001004) (ash 1 23)) (ash 1 23))
    ;; Empty-slot #x90 sets DRQ, and reading NTR_ROMDATA returns #xFFFFFFFF and clears DRQ
    (card-eject)
    (lle-write8 1 #x10004008 #x90)
    (lle-write32 1 #x10004004 #xA0000000)
    (check-eq 10 (logand (lle-read32 1 #x10004004) #x00800000) #x00800000)
    (check-eq 11 (lle-read32 1 #x10004010) #xFFFFFFFF)
    (check-eq 12 (logand (lle-read32 1 #x10004004) #x00800000) 0)
    ;; CTRCARD sub-word byte/halfword writes across #x10164010..#x10164017 & #x10164020..#x1016402F
    (lle-write8 0 #x10164020 #x11)
    (lle-write8 0 #x10164021 #x22)
    (lle-write8 0 #x10164022 #x33)
    (lle-write8 0 #x10164023 #x82)
    (lle-write16 0 #x10164014 #xBEEF)
    (lle-write16 0 #x10164016 #xDEAD)
    (lle-write8 0 #x1016402A #x77)
    (lle-write8 0 #x1016402B #x88)
    (check-eq 13 (lle-read32 0 #x10164020) #x82332211)
    (check-eq 14 (lle-read32 0 #x10164010) #x82332211)
    (check-eq 15 (lle-read32 0 #x10164024) #xDEADBEEF)
    (check-eq 16 (lle-read16 0 #x10164016) #xDEAD)
    (check-eq 17 (lle-read8 0 #x1016402A) #x77)
    (check-eq 18 (lle-read32 0 #x10164028) #x88770000)
    ;; Execute #x82 chip-ID read assembled via byte writes
    (card-load-rom #x20004000 1024 1)
    (card-set-chip-id #xC2123456)
    (lle-write32 0 #x10164000 #x80000000)
    (check-eq 19 (lle-read32 0 #x10164030) #xC2123456)
    (check-eq 20 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun test-arm9-tcm-load-mode ()
  ;; Group 2: ARM946E-S CP15 c1 bit 17 (DTCM load mode) and bit 19 (ITCM load mode) bypass TCM on reads.
  (lle-reset)
  ;; Relocate DTCM to #x08004000 (16 KiB: size code 5 -> #x0800400A) overlapping ARM9 WRAM
  (setf (aref (arm-cp15 *arm9*) +cp15-dtcm+) #x0800400A
        (aref (arm-cp15 *arm9*) +cp15-control+) #x00000000)
  (lle-write32 1 #x08004000 #x11112222)
  ;; DTCM normal mode (bit 16 = 1, bit 17 = 0)
  (setf (aref (arm-cp15 *arm9*) +cp15-control+) #x00010000)
  (lle-write32 1 #x08004000 #xAAAAAAAA)
  (check-eq 21 (lle-read32 1 #x08004000) #xAAAAAAAA)
  ;; DTCM load mode (bit 16 = 1, bit 17 = 1): reads see WRAM, writes go to DTCM
  (setf (aref (arm-cp15 *arm9*) +cp15-control+) #x00030000)
  (check-eq 22 (lle-read32 1 #x08004000) #x11112222)
  (lle-write32 1 #x08004000 #xBBBBBBBB)
  (check-eq 23 (lle-read32 1 #x08004000) #x11112222)
  ;; Back to normal mode: DTCM holds #xBBBBBBBB
  (setf (aref (arm-cp15 *arm9*) +cp15-control+) #x00010000)
  (check-eq 24 (lle-read32 1 #x08004000) #xBBBBBBBB)
  ;; ITCM 256 MiB (size code 19 -> #x26) overlaps ARM9 WRAM at #x08000000
  (setf (aref (arm-cp15 *arm9*) +cp15-itcm+) #x00000026
        (aref (arm-cp15 *arm9*) +cp15-control+) #x00000000)
  (lle-write32 1 #x08000000 #x33334444)
  ;; ITCM normal mode (bit 18 = 1, bit 19 = 0)
  (setf (aref (arm-cp15 *arm9*) +cp15-control+) #x00040000)
  (lle-write32 1 #x08000000 #xCCCCCCCC)
  (check-eq 25 (lle-read32 1 #x08000000) #xCCCCCCCC)
  ;; ITCM load mode (bit 18 = 1, bit 19 = 1): reads see WRAM, writes go to ITCM
  (setf (aref (arm-cp15 *arm9*) +cp15-control+) #x000C0000)
  (check-eq 26 (lle-read32 1 #x08000000) #x33334444)
  (lle-write32 1 #x08000000 #xDDDDDDDD)
  (check-eq 27 (lle-read32 1 #x08000000) #x33334444)
  ;; Back to normal mode: ITCM holds #xDDDDDDDD
  (setf (aref (arm-cp15 *arm9*) +cp15-control+) #x00040000)
  (check-eq 28 (lle-read32 1 #x08000000) #xDDDDDDDD)
  nil)

(defun test-n3ds-cfg-gating ()
  ;; Group 3: New3DS-only CFG11_BOOTROM_OVERLAY and PDN_LGR_CLK_CNT/PDN_LGR_CNT Old3DS gating.
  (lle-reset)
  (lle-write32 0 #x10140420 1)
  (lle-write32 0 #x10140424 #xE3A00042)
  (lle-write32 0 #x10141300 3)
  (lle-write32 0 #x10141304 #x1234)
  (check-eq 30 (lle-read32 0 #x10140420) 1)
  (check-eq 31 (lle-read32 0 #x10140424) #xE3A00042)
  (check-eq 32 (lle-read32 0 #x10141300) 3)
  (check-eq 33 (lle-read32 0 #x10141304) #x1234)
  ;; Switch to Old3DS (SOCINFO bit 2 = 0): reads return 0, writes ignored
  (lle-write32 0 #x10140FFC 1)
  (check-eq 34 (lle-read32 0 #x10140420) 0)
  (check-eq 35 (lle-read32 0 #x10140424) 0)
  (check-eq 36 (lle-read32 0 #x10141300) 0)
  (check-eq 37 (lle-read32 0 #x10141304) 0)
  (lle-write32 0 #x10140420 0)
  (lle-write32 0 #x10140424 #xDEADBEEF)
  (lle-write32 0 #x10141300 0)
  (lle-write32 0 #x10141304 #x9999)
  ;; Restore New3DS (SOCINFO = 7): original state preserved
  (lle-write32 0 #x10140FFC 7)
  (check-eq 38 (lle-read32 0 #x10140420) 1)
  (check-eq 39 (lle-read32 0 #x10140424) #xE3A00042)
  (check-eq 40 (lle-read32 0 #x10141300) 3)
  (check-eq 41 (lle-read32 0 #x10141304) #x1234)
  nil)

(defun test-scu-power-lanes ()
  ;; Group 4: ARM11 MPCore SCU_CPU_POWER_STATUS (#x17E00008..#x17E0000B) sub-word lanes & 2-bit masking.
  (lle-reset)
  (lle-write32 0 #x17E00008 #xFFFFFFFF)
  (check-eq 50 (lle-read32 0 #x17E00008) #x03030303)
  ;; Byte write to CPU1 lane (#x17E00009) updates only lane 1 and masks to 2 bits
  (lle-write8 0 #x17E00009 #xFE)
  (check-eq 51 (lle-read32 0 #x17E00008) #x03030203)
  (check-eq 52 (lle-read8 0 #x17E00009) #x02)
  ;; Halfword write to CPU2/CPU3 lanes (#x17E0000A) preserves CPU0/CPU1
  (lle-write16 0 #x17E0000A #xFD00)
  (check-eq 53 (lle-read32 0 #x17E00008) #x01000203)
  (check-eq 54 (lle-read16 0 #x17E0000A) #x0100)
  (check-eq 55 (lle-read16 0 #x17E00008) #x0203)
  nil)

(defun test-nspi-cs-isolation-and-firm-bounds ()
  ;; Group 5: NSPI bus-isolated NSPI_CS (#x04) + FIRM parser reset & 32-bit overflow guard.
  (lle-reset)
  ;; Start NVRAM PP (#x02) at addr 0 on bus 1 dev 1, then pulse CS on bus 0 and bus 2
  (lle-write32 0 #x10142008 4)
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write32 0 #x1014200C (nvram-cmd-addr #x02 #x000000))
  (lle-write32 0 #x10160004 1) ; bus 0 CS must not reset bus 1 NVRAM
  (lle-write32 0 #x10143004 1) ; bus 2 CS must not reset bus 1 NVRAM
  (lle-write32 0 #x1014200C #x55667788)
  (lle-write32 0 #x10142004 1)
  ;; Read back addr 0 from NVRAM
  (lle-write32 0 #x10142008 4)
  (lle-write32 0 #x10142000 #x00008040)
  (lle-write32 0 #x1014200C (nvram-cmd-addr #x03 #x000000))
  (check-eq 60 (lle-read32 0 #x1014200C) #x55667788)
  ;; Start multi-word CODEC write on bus 0 (BLKLEN=5: hdr + 4 bytes -> regs 5..8)
  (lle-write32 0 #x10160008 5)
  (lle-write32 0 #x10160000 #x0000A000)
  (lle-write32 0 #x1016000C #x3322110A)
  ;; Pulse CS on bus 1 (dev 1 selected): must not reset bus 0 CODEC state
  (lle-write32 0 #x10142004 1)
  (lle-write32 0 #x1016000C #x00000044)
  (lle-write32 0 #x10160004 1)
  ;; Read back CODEC page 0 reg 8 -> #x44
  (lle-write32 0 #x10160008 1)
  (lle-write32 0 #x10160000 #x00008000)
  (lle-write32 0 #x1016000C #x00000011)
  (check-eq 61 (logand (lle-read32 0 #x1016000C) #xFF) #x44)
  (lle-write32 0 #x10160004 1)
  ;; FIRM loader 32-bit (off + sz) overflow guard & invalid-header state reset
  (let ((firm #x20010000))
    (declare (type u32 firm))
    (lle-zero-range firm #x200)
    (mem-write 32 firm #x4D524946 :le)
    (mem-write 32 (+ firm #x08) #x20001000 :le)
    (mem-write 32 (+ firm #x0C) #x08001000 :le)
    ;; Section 0: off=#xFFFFF000, sz=#x2000 wraps u32 (+ off sz) to #x1000 <= #x2000
    (mem-write 32 (+ firm #x40) #xFFFFF000 :le)
    (mem-write 32 (+ firm #x44) #x20008000 :le)
    (mem-write 32 (+ firm #x48) #x00002000 :le)
    (mem-write 32 (+ firm #x4C) #x00000000 :le)
    (lle-write32 0 #x20008000 #xA5A5A5A5)
    ;; Hardened lle-load-firm-mem rejects out-of-bounds/overflowing FIRM sections
    ;; before mutating memory and clears *firm-ok*.
    (check-eq 62 (lle-load-firm-mem firm #x2000) 0)
    (check-eq 63 *firm-ok* 0)
    (check-eq 64 (lle-read32 0 #x20008000) #xA5A5A5A5)
    ;; Invalid FIRM parse clears stale *firm-ok* and entry points
    (check-eq 65 (lle-parse-firm firm #x100) 0)
    (check-eq 66 *firm-ok* 0)
    (check-eq 67 *firm-arm11-entry* 0)
    (check-eq 68 *firm-arm9-entry* 0))
  nil)

(defun run-card-tcm-scu-cfg-nspi-tests ()
  (setq *fail* 0)
  (test-card-subword-irq-and-drq)
  (test-arm9-tcm-load-mode)
  (test-n3ds-cfg-gating)
  (test-scu-power-lanes)
  (test-nspi-cs-isolation-and-firm-bounds)
  (say 0 "ctr_lle_card_tcm_scu_cfg_nspi: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-card-tcm-scu-cfg-nspi-tests) 0)
  (error "ctr_lle_card_tcm_scu_cfg_nspi failed"))
