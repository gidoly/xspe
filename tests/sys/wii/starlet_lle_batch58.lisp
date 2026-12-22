;;;; starlet_lle_batch58.lisp - Wii LLE Batch 58: Starlet ARM926EJ-S FIQ entry/return
;;;; with banked R8..R12 isolation, SWP/STMIA/LDMIA + CP15 TLB invalidate-by-MVA,
;;;; /dev/usb/oh0 USBV0_GETDEVLIST ioctlv wrap guard, and /dev/fs ISFS_READDIR /
;;;; ISFS_GETUSAGE + nand-load-path-a u32-wrap guard.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Starlet ARM926EJ-S FIQ entry/return (HW_ARMFIQMASK + vector FFFF001Ch)
;;    and banked R8..R12 isolation.
;; UNVERIFIED against live Starlet ARM926EJ-S FIQ pipeline timing.
(gc-reset)
(starlet-reset)
;; Disable boot0 ROM and select low SRAM bank (SRNPROT bit 5 = 1) for FFFF0000h mirror.
(starlet-mmio-write32 #x0D80018C #x1000)
(starlet-mmio-write32 #x0D800060 #x20)
(starlet-phys-write32 #xFFFF0000 #xEA000006) ; B 0xFFFF0020
(starlet-phys-write32 #xFFFF001C #xEA00001F) ; FIQ vector: B 0xFFFF00A0
(starlet-phys-write32 #xFFFF0020 #xE1A00000) ; NOP
(starlet-phys-write32 #xFFFF0024 #xEAFFFFFE) ; B .
;; FIQ handler at FFFF00A0h: save SPSR_fiq to SRAM 0D400400h, W1C HW_ARMIRQFLAG.TIMER,
;; clobber banked R12, and return via SUBS PC, LR, #4.
(starlet-phys-write32 #xFFFF00A0 #xE14FB000) ; MRS R11, SPSR
(starlet-phys-write32 #xFFFF00A4 #xE58AB000) ; STR R11, [R10] (SRAM 0D400400h)
(starlet-phys-write32 #xFFFF00A8 #xE5889000) ; STR R9, [R8]  (W1C HW_ARMIRQFLAG)
(starlet-phys-write32 #xFFFF00AC #xE3A0C042) ; MOV R12, #0x42
(starlet-phys-write32 #xFFFF00B0 #xE25EF004) ; SUBS PC, LR, #4
;; Pre-load FIQ banked R8..R10 while in FIQ mode (#x11), then switch to SYS (#x1F).
(arm-switch-mode *starlet* #x11)
(setf (aref (arm-r *starlet*) 8)  #x0D800038
      (aref (arm-r *starlet*) 9)  sys.gc::+hw-irq-timer+
      (aref (arm-r *starlet*) 10) #x0D400400
      (aref (arm-r *starlet*) 12) #x00000000)
;; Switch to System mode (#x9F: SYS, I=1, F=0) with distinct R8/R12.
(arm-switch-mode *starlet* #x1F)
(setf (arm-cpsr *starlet*) #x9F
      (arm-pc *starlet*) #xFFFF0000
      (arm-npc *starlet*) #xFFFF0004
      (aref (arm-r *starlet*) 8)  #x11223344
      (aref (arm-r *starlet*) 12) #xAABBCCDD)
(starlet-step 1)
;; Arm HW_ARMFIQMASK (0D800040h) and latch HW_ARMIRQFLAG.TIMER.
(starlet-mmio-write32 #x0D800040 sys.gc::+hw-irq-timer+)
(setq sys.gc::*hw-arm-irq-flag*
      (logior sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-timer+))
(starlet-step 10)
(format t "fiq-bank: pc ~X r8 ~X r12 ~X cpsr ~X spsr ~X clr ~D~%"
        (arm-pc *starlet*)
        (aref (arm-r *starlet*) 8)
        (aref (arm-r *starlet*) 12)
        (logand (arm-cpsr *starlet*) #xFF)
        (logand (starlet-phys-read32 #x0D400400) #xFF)
        (if (= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-timer+) 0) 1 0))

;; 2. Starlet ARM926EJ-S SWP, STMIA!/LDMIA!, and CP15 TLB invalidate-by-MVA (c8, c7, 1).
;; UNVERIFIED against live Starlet ARM926EJ-S cache/TLB timing.
(gc-reset)
(starlet-reset)
(starlet-mmio-write32 #x0D80018C #x1000)
(starlet-mmio-write32 #x0D800060 #x20)
(starlet-phys-write32 #x0D400500 #x12345678)
(starlet-phys-write32 #xFFFF0000 #xE1002091) ; SWP R2, R1, [R0]
(starlet-phys-write32 #xFFFF0004 #xE8A00038) ; STMIA R0!, {R3-R5}
(starlet-phys-write32 #xFFFF0008 #xE8B60380) ; LDMIA R6!, {R7-R9}
(starlet-phys-write32 #xFFFF000C #xEE080F37) ; MCR p15, 0, R0, c8, c7, 1
(starlet-phys-write32 #xFFFF0010 #xEAFFFFFE) ; B .
(setf (arm-cpsr *starlet*) #xDF
      (arm-pc *starlet*) #xFFFF0000
      (arm-npc *starlet*) #xFFFF0004
      (aref (arm-r *starlet*) 0) #x0D400500
      (aref (arm-r *starlet*) 1) #xDEADC0DE
      (aref (arm-r *starlet*) 3) #x11111111
      (aref (arm-r *starlet*) 4) #x22222222
      (aref (arm-r *starlet*) 5) #x33333333
      (aref (arm-r *starlet*) 6) #x0D400500)
;; Step SWP, STMIA!, LDMIA!
(starlet-step 3)
(let ((swp-old (aref (arm-r *starlet*) 2))
      (swp-mem (starlet-phys-read32 #x0D400500))
      (r0-wb (aref (arm-r *starlet*) 0))
      (r6-wb (aref (arm-r *starlet*) 6))
      (r7 (aref (arm-r *starlet*) 7))
      (r8 (aref (arm-r *starlet*) 8))
      (r9 (aref (arm-r *starlet*) 9)))
  ;; Seed two 4 KiB TLB entries (VPN #x10000 and VPN #x10001) and invalidate only #x10000000.
  (setf (aref *starlet-tlb-valid* 0) 1
        (aref *starlet-tlb-flags* 0) #x1F
        (aref *starlet-tlb-vpage* 0) #x10000
        (aref *starlet-tlb-valid* 1) 1
        (aref *starlet-tlb-flags* 1) #x1F
        (aref *starlet-tlb-vpage* 1) #x10001
        (aref (arm-r *starlet*) 0) #x10000000)
  (starlet-step 1)
  (format t "swp-ldm-tlb: swp ~X/~X wb ~X/~X ldm ~X/~X/~X tlb ~D/~D~%"
          swp-old swp-mem r0-wb r6-wb r7 r8 r9
          (aref *starlet-tlb-valid* 0)
          (aref *starlet-tlb-valid* 1)))

;; 3. /dev/usb/oh0 USBV0_GETDEVLIST ioctlv wrap guard (Batch 58 fix).
;; UNVERIFIED exact hardware error code for u32-wrapping /dev/usb/oh0 IOCTLV pointers.
(gc-reset)
(let ((vec #x10040000)
      (out0 #x10040100)
      (out1 #x10040110))
  ;; Wrapping out0 (FFFFFFFEh, len 4) must return +ipc-einval+ (FFFFFC07h).
  (sys.gc::gc-write32 vec #xFFFFFFFE)
  (sys.gc::gc-write32 (+ vec 4) 4)
  (let ((r0 (sys.gc::ios-usb-oh0-ioctlv #x00 0 1 vec)))
    ;; Valid out0 (seeded to CAFEBABEh) + wrapping out1 (FFFFFFFDh, len 4):
    ;; must return +ipc-einval+ without modifying out0.
    (sys.gc::gc-write32 out0 #xCAFEBABE)
    (sys.gc::gc-write32 vec out0)
    (sys.gc::gc-write32 (+ vec 4) 4)
    (sys.gc::gc-write32 (+ vec 8) #xFFFFFFFD)
    (sys.gc::gc-write32 (+ vec 12) 4)
    (let ((r1 (sys.gc::ios-usb-oh0-ioctlv #x00 0 2 vec))
          (keep (sys.gc::gc-read32 out0)))
      ;; Valid out0 + out1: must return 0 and zero both.
      (sys.gc::gc-write32 out1 #x12345678)
      (sys.gc::gc-write32 (+ vec 8) out1)
      (sys.gc::gc-write32 (+ vec 12) 4)
      (let ((r2 (sys.gc::ios-usb-oh0-ioctlv #x00 0 2 vec)))
        (format t "oh0-vec: wrp0 ~X wrp1 ~X keep ~X ok ~D/~X/~X~%"
                r0 r1 keep r2 (sys.gc::gc-read32 out0) (sys.gc::gc-read32 out1))))))

;; 4. /dev/fs ISFS_READDIR & ISFS_GETUSAGE + nand-load-path-a u32-wrap guard.
;; UNVERIFIED exact hardware error code for near-FFFFFFFFh ISFS path pointers.
(gc-reset)
(let ((vec #x10041000)
      (path #x10041100)
      (cnt #x10041140)
      (blk #x10041150)
      (ino #x10041160))
  ;; Near-FFFFFFFFh path pointer (FFFFFFFCh, passes ipc-range-ok pa 1):
  ;; nand-load-path-a must stop at #x100000000 and return +fs-enoent+ (FFFFFF96h).
  (sys.gc::gc-write32 vec #xFFFFFFFC)
  (sys.gc::gc-write32 (+ vec 4) 4)
  (sys.gc::gc-write32 (+ vec 8) cnt)
  (sys.gc::gc-write32 (+ vec 12) 4)
  (let ((r-wrp (sys.gc::ios-fs-ioctlv #x04 1 1 vec)))
    ;; Valid "/" count-only ISFS_READDIR (3 direct children: shared2, title, tmp).
    (sys.gc::gc-write8 path 47) ; '/'
    (sys.gc::gc-write8 (+ path 1) 0)
    (sys.gc::gc-write32 vec path)
    (sys.gc::gc-write32 (+ vec 4) 2)
    (let ((r-rd (sys.gc::ios-fs-ioctlv #x04 1 1 vec))
          (rd-cnt (sys.gc::gc-read32 cnt)))
      ;; ISFS_GETUSAGE on "/" (12 seeded inodes, 1 block for 16 KiB SYSCONF).
      (sys.gc::gc-write32 (+ vec 8) blk)
      (sys.gc::gc-write32 (+ vec 12) 4)
      (sys.gc::gc-write32 (+ vec 16) ino)
      (sys.gc::gc-write32 (+ vec 20) 4)
      (let ((r-us (sys.gc::ios-fs-ioctlv #x0C 1 2 vec)))
        (format t "fs-vec: wrp ~X rd ~D/~D usage ~D/~D/~D~%"
                r-wrp r-rd rd-cnt r-us (sys.gc::gc-read32 blk) (sys.gc::gc-read32 ino))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
