;;;; hw_mem2_mirror.lisp - Wii LLE Slice 31 tests: MEM2 bounds/isolation, Hollywood mirror, ARM IRQ and protection regs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w16 (pa v) (gc-write16 pa v))
(defun r16 (pa) (gc-read16 pa))
(defun w8 (pa v) (gc-write8 pa v))
(defun r8 (pa) (gc-read8 pa))

(gc-reset)
(dol-boot)

;; 1. Wii MEM2 (10000000h..13FFFFFFh, 64 MiB): 8/16/32-bit R/W at low, mid, high + isolation from MEM1
(w32 #x00000000 #xDEADBEEF)
(w32 #x10000000 #x11223344)
(w16 #x12000000 #x5566)
(w8  #x12000002 #x77)
(w8  #x12000003 #x88)
(w32 #x13FFFFFC #xAABBCCDD)
(format t "mem2: lo ~8,'0X/~4,'0X/~2,'0X mid ~8,'0X/~4,'0X/~2,'0X hi ~8,'0X/~4,'0X/~2,'0X mem1 ~8,'0X~%"
        (r32 #x10000000) (r16 #x10000002) (r8 #x10000000)
        (r32 #x12000000) (r16 #x12000000) (r8 #x12000003)
        (r32 #x13FFFFFC) (r16 #x13FFFFFE) (r8 #x13FFFFFC)
        (r32 #x00000000))

;; 2. Reset defaults for HW_ARMIRQFLAG, HW_ARMIRQMASK, HW_AHBPROT, HW_AIPPROT
(format t "hw-def: flag ~8,'0X mask ~8,'0X ahb ~8,'0X aip ~8,'0X clk ~8,'0X~%"
        (r32 #x0D000038) (r32 #x0D00003C) (r32 #x0D000060)
        (r32 #x0D000070) (r32 #x0D000190))

;; 3. Hollywood mirror equivalence (0D000000h <-> 0D800000h)
(w32 #x0D000190 #x11223344)
(let ((clk-hi (r32 #x0D800190)))
  (w32 #x0D800190 #x55667788)
  (let ((clk-lo (r32 #x0D000190)))
    (w32 #x0D000060 #x00000001)
    (let ((ahb-hi (r32 #x0D800060)))
      (w32 #x0D800060 #x0000000F)
      (let ((ahb-lo (r32 #x0D000060)))
        (w32 #x0D000070 #x00000007)
        (let ((aip-hi (r32 #x0D800070)))
          (w32 #x0D800070 #x000000A5)
          (format t "mirror: clk ~8,'0X/~8,'0X ahb ~8,'0X/~8,'0X aip ~8,'0X/~8,'0X~%"
                  clk-hi clk-lo ahb-hi ahb-lo aip-hi (r32 #x0D000070)))))))

;; 4. HW_ARMIRQFLAG (038h, W1C) and HW_ARMIRQMASK (03Ch, R/W) + hw-reset restoration
(w32 #x0D000038 #x000000FF)
(let ((f-zero (r32 #x0D000038)))
  (setq *hw-arm-irq-flag* #x0000000F)
  (w32 #x0D000038 #x00000005)
  (let ((f-clr1 (r32 #x0D800038)))
    (w32 #x0D800038 #x0000000A)
    (let ((f-clr2 (r32 #x0D000038)))
      (w32 #x0D00003C #x12345678)
      (let ((m-hi (r32 #x0D80003C)))
        (setq *hw-arm-irq-flag* #x00000003)
        (hw-reset)
        (format t "arm-irq: z ~8,'0X c1 ~8,'0X c2 ~8,'0X m ~8,'0X rst ~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X~%"
                f-zero f-clr1 f-clr2 m-hi
                (r32 #x0D000038) (r32 #x0D00003C) (r32 #x0D000060)
                (r32 #x0D000070) (r32 #x0D000190))))))

(format t "hw-mem2-mirror-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
