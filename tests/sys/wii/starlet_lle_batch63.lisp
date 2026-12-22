;;;; starlet_lle_batch63.lisp - Wii LLE Batch 63: end-to-end Starlet IOS kernel
;;;; IRQ-driven IPC dispatcher running in ARM926EJ-S with 2-level MMU enabled
;;;; (TTBR0 + L1 sections + L2 coarse 4 KiB pages + high vector FFFF0018h +
;;;; WFI wake + SUBS PC, LR, #4), level-sensitive HW_ARMIRQFLAG.IPC W1C
;;;; re-assertion, /dev/es content handle lifecycle & wrap guards, /dev/fs
;;;; virtual NAND file lifecycle & wrap guards, and HW_SRNPROT reset invariant.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. End-to-end Starlet IOS kernel IRQ-driven IPC dispatcher with 2-level MMU.
;;    - Disables boot0 overlay so high vector FFFF0018h reads low SRAM bank.
;;    - Builds little-endian ARM926EJ-S page tables in MEM2 (L1 10004000h,
;;      coarse L2 10008000h mapping VA 40001000h -> PA 10001000h kernel code
;;      and VA 40002000h -> PA 10002000h IPC command/reply & dispatch log).
;;    - Boot trampoline enables MMU, enables HW_IPC_ARMCTRL.IY1|IY2 and
;;      HW_ARMIRQMASK.IPC, unmasks CPSR.I (CPSR=53h), jumps to VA 40001000h,
;;      and enters WFI.
;;    - Broadway submits a 32-byte IOS IPC command block at PA 10002000h
;;      (cmd=6 IOS_IOCTL, fd=5, arg0=12340000h) via HW_IPC_PPCMSG + X1 doorbell.
;;    - Starlet wakes from WFI, vectors to FFFF0018h -> VA 40001100h, parses
;;      the request via L2 4 KiB translation at VA 40002000h, writes the 3-word
;;      IPC reply (8, cmd^arg0, cmd), increments dispatch count at VA 40002100h,
;;      writes HW_IPC_ARMMSG, ACKs via HW_IPC_ARMCTRL (W1C X1 / W1S Y1|Y2),
;;      W1Cs HW_ARMIRQFLAG.IPC, and returns via SUBS PC, LR, #4 into WFI.
;; UNVERIFIED against live Hollywood boot/MMU/IRQ/IPC timing.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x034 sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80018C #x1000) ; disable boot0 overlay at FFFF0000h

(let ((l1 #x10004000)
      (l2 #x10008000)
      (kern-pa #x10001000)
      (irq-pa #x10001100)
      (ipc-pa #x10002000)
      (b1 #x0D400100))
  ;; Little-endian L1 section + L2 coarse 4 KiB page table descriptors.
  (arm-bus-write32 (+ l1 (ash #x0D4 2)) #x0D400C02) ; 1 MiB identity SRAM
  (arm-bus-write32 (+ l1 (ash #x0D8 2)) #x0D800C02) ; 1 MiB identity Hollywood MMIO
  (arm-bus-write32 (+ l1 (ash #x100 2)) #x10000C02) ; 1 MiB identity MEM2
  (arm-bus-write32 (+ l1 (ash #xFFF 2)) #xFFF00C02) ; 1 MiB identity high vectors
  (arm-bus-write32 (+ l1 (ash #x400 2)) (logior l2 #x001)) ; coarse L2 for 40000000h..400FFFFFh
  (arm-bus-write32 (+ l2 4) #x10001FF2) ; VA 40001000h -> PA 10001000h (AP=3 RW)
  (arm-bus-write32 (+ l2 8) #x10002FF2) ; VA 40002000h -> PA 10002000h (AP=3 RW)

  ;; High IRQ vector at FFFF0018h (low SRAM offset 18h) -> VA 40001100h.
  (starlet-sram-write32 #x18 #xE51FF004) ; LDR PC, [PC, #-4]
  (starlet-sram-write32 #x1C #x40001100) ; IRQ handler VA

  ;; Clear IPC dispatch counter at PA 10002100h.
  (arm-bus-write32 (+ ipc-pa #x100) 0)

  ;; Kernel idle loop at PA 10001000h (VA 40001000h).
  (arm-bus-write32 (+ kern-pa #x00) #xE3A00000) ; MOV R0, #0
  (arm-bus-write32 (+ kern-pa #x04) #xEE070F90) ; MCR p15, 0, R0, c7, c0, 4 (WFI)
  (arm-bus-write32 (+ kern-pa #x08) #xEAFFFFFD) ; B 40001000h

  ;; IRQ-driven IPC dispatcher at PA 10001100h (VA 40001100h).
  (arm-bus-write32 (+ irq-pa #x00) #xE59F0040) ; LDR R0, =0D800000h (HW_IPC base)
  (arm-bus-write32 (+ irq-pa #x04) #xE5901000) ; LDR R1, [R0, #0x00] (HW_IPC_PPCMSG)
  (arm-bus-write32 (+ irq-pa #x08) #xE59F203C) ; LDR R2, =40002000h (L2 4 KiB IPC VA)
  (arm-bus-write32 (+ irq-pa #x0C) #xE5923000) ; LDR R3, [R2, #0x00] (cmd)
  (arm-bus-write32 (+ irq-pa #x10) #xE5924008) ; LDR R4, [R2, #0x08] (fd)
  (arm-bus-write32 (+ irq-pa #x14) #xE592500C) ; LDR R5, [R2, #0x0C] (arg0)
  (arm-bus-write32 (+ irq-pa #x18) #xE0236005) ; EOR R6, R3, R5 (reply result)
  (arm-bus-write32 (+ irq-pa #x1C) #xE3A07008) ; MOV R7, #8 (IPC_REPLY)
  (arm-bus-write32 (+ irq-pa #x20) #xE5827000) ; STR R7, [R2, #0x00] (reply header)
  (arm-bus-write32 (+ irq-pa #x24) #xE5826004) ; STR R6, [R2, #0x04] (reply result)
  (arm-bus-write32 (+ irq-pa #x28) #xE5823008) ; STR R3, [R2, #0x08] (prev cmd)
  (arm-bus-write32 (+ irq-pa #x2C) #xE5928100) ; LDR R8, [R2, #0x100] (dispatch cnt)
  (arm-bus-write32 (+ irq-pa #x30) #xE2888001) ; ADD R8, R8, #1
  (arm-bus-write32 (+ irq-pa #x34) #xE5828100) ; STR R8, [R2, #0x100]
  (arm-bus-write32 (+ irq-pa #x38) #xE5801008) ; STR R1, [R0, #0x08] (HW_IPC_ARMMSG)
  (arm-bus-write32 (+ irq-pa #x3C) #xE3A09037) ; MOV R9, #0x37 (IY1|IY2|Y1|Y2|W1C X1)
  (arm-bus-write32 (+ irq-pa #x40) #xE580900C) ; STR R9, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ irq-pa #x44) #xEA000002) ; B +0x54 (skip literal pool)
  (arm-bus-write32 (+ irq-pa #x48) #x0D800000) ; literal: HW_IPC base
  (arm-bus-write32 (+ irq-pa #x4C) #x40002000) ; literal: IPC VA (L2 4 KiB)
  (arm-bus-write32 (+ irq-pa #x50) #xE1A00000) ; NOP (skipped)
  (arm-bus-write32 (+ irq-pa #x54) #xE3A09101) ; MOV R9, #0x40000000 (+hw-irq-ipc+)
  (arm-bus-write32 (+ irq-pa #x58) #xE5809038) ; STR R9, [R0, #0x38] (W1C HW_ARMIRQFLAG)
  (arm-bus-write32 (+ irq-pa #x5C) #xE25EF004) ; SUBS PC, LR, #4

  ;; Boot trampoline in SRAM (0D400100h): enable MMU, IPC IRQ, unmask CPSR.I, BX VA 40001000h.
  (arm-bus-write32 (+ b1 #x00) #xE59F0038) ; LDR R0, =10004000h (TTBR0)
  (arm-bus-write32 (+ b1 #x04) #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0
  (arm-bus-write32 (+ b1 #x08) #xE3A00001) ; MOV R0, #1 (domain 0 client)
  (arm-bus-write32 (+ b1 #x0C) #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0
  (arm-bus-write32 (+ b1 #x10) #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ b1 #x14) #xE3800001) ; ORR R0, R0, #1 (SCTLR.M = 1)
  (arm-bus-write32 (+ b1 #x18) #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ b1 #x1C) #xE59F0020) ; LDR R0, =0D800000h (HW_IPC base)
  (arm-bus-write32 (+ b1 #x20) #xE3A01030) ; MOV R1, #0x30 (IY1|IY2)
  (arm-bus-write32 (+ b1 #x24) #xE580100C) ; STR R1, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ b1 #x28) #xE3A01101) ; MOV R1, #0x40000000 (+hw-irq-ipc+)
  (arm-bus-write32 (+ b1 #x2C) #xE580103C) ; STR R1, [R0, #0x3C] (HW_ARMIRQMASK)
  (arm-bus-write32 (+ b1 #x30) #xE321F053) ; MSR CPSR_c, #0x53 (SVC, IRQ enabled)
  (arm-bus-write32 (+ b1 #x34) #xE59F000C) ; LDR R0, =40001000h (kernel idle VA)
  (arm-bus-write32 (+ b1 #x38) #xE12FFF10) ; BX R0
  (arm-bus-write32 (+ b1 #x3C) #xEAFFFFFE) ; B .
  (arm-bus-write32 (+ b1 #x40) #x10004000) ; literal: TTBR0
  (arm-bus-write32 (+ b1 #x44) #x0D800000) ; literal: HW_IPC base
  (arm-bus-write32 (+ b1 #x48) #x40001000) ; literal: kernel idle VA

  (setf (arm-cpsr *starlet*) #xD3
        (arm-pc *starlet*) b1
        (arm-npc *starlet*) (+ b1 4))
  (starlet-step 17)
  (let ((halted-pre (arm-halted *starlet*)))
    ;; Broadway submits 32-byte IOS IPC request at PA 10002000h (little-endian words for Starlet).
    (arm-bus-write32 (+ ipc-pa #x00) 6)          ; cmd = IOS_IOCTL
    (arm-bus-write32 (+ ipc-pa #x04) 0)          ; result slot
    (arm-bus-write32 (+ ipc-pa #x08) 5)          ; fd = 5
    (arm-bus-write32 (+ ipc-pa #x0C) #x12340000) ; arg0
    (sys.gc::hw-write32 #x000 ipc-pa)
    (sys.gc::hw-write32 #x004 #x31) ; IY1|IY2|X1 doorbell
    (starlet-step 32)
    (format t "irq-mmu-ipc: hpre ~D hpost ~D hdr ~D res ~X cmd ~D cnt ~D armmsg ~X ctrl ~X pirq ~D airq ~D cpsr ~X~%"
            halted-pre
            (arm-halted *starlet*)
            (arm-bus-read32 (+ ipc-pa #x00))
            (arm-bus-read32 (+ ipc-pa #x04))
            (arm-bus-read32 (+ ipc-pa #x08))
            (arm-bus-read32 (+ ipc-pa #x100))
            (sys.gc::hw-read32 #x008)
            (logand (sys.gc::hw-read32 #x004) #x0F)
            (if (/= (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-ipc+) 0) 1 0)
            (if (/= (logand (sys.gc::hw-read32 #x038) sys.gc::+hw-irq-ipc+) 0) 1 0)
            (arm-cpsr *starlet*))

    ;; 2. Level-sensitive HW_ARMIRQFLAG.IPC W1C re-assertion while X1 & IY1 stay latched.
    (sys.gc::hw-write32 #x004 #x31) ; re-assert X1 with IY1|IY2
    (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-ipc+)
    (let ((reassert (arm-irq-line *starlet*)))
      (starlet-mmio-write32 #x0D80000C #x31) ; W1C X1 while keeping IY1|IY2
      (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-ipc+)
      (let ((cleared (arm-irq-line *starlet*)))
        (format t "ipc-level-w1c: reassert ~D cleared ~D~%" reassert cleared)))))

;; 3. /dev/es content handle lifecycle & wrap/bounds guards.
;; UNVERIFIED exact hardware error code for wrapping /dev/es IPC pointers.
(gc-reset)
(let ((vec #x10043000)
      (buf #x10043100)
      (arg0 #x10043200)
      (arg1 #x10043204)
      (arg2 #x10043208))
  (sys.gc::gc-write32 vec buf)
  (sys.gc::gc-write32 (+ vec 4) 4)
  (let ((r-dev (sys.gc::ios-es-ioctlv #x07 0 1 vec))
        (dev-id (sys.gc::gc-read32 buf)))
    ;; ES_OPENTITLECONTENT (index 0)
    (sys.gc::gc-write32 arg0 0)
    (sys.gc::gc-write32 vec arg0)
    (sys.gc::gc-write32 (+ vec 4) 4)
    (let ((cfd (sys.gc::ios-es-ioctlv #x09 1 0 vec)))
      ;; ES_SEEKCONTENT (cfd, 16, SEEK_SET)
      (sys.gc::gc-write32 arg0 cfd)
      (sys.gc::gc-write32 arg1 16)
      (sys.gc::gc-write32 arg2 0)
      (sys.gc::gc-write32 vec arg0)
      (sys.gc::gc-write32 (+ vec 4) 4)
      (sys.gc::gc-write32 (+ vec 8) arg1)
      (sys.gc::gc-write32 (+ vec 12) 4)
      (sys.gc::gc-write32 (+ vec 16) arg2)
      (sys.gc::gc-write32 (+ vec 20) 4)
      (let ((sk-ok (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
        ;; Negative wrapping seek (-32 from pos 16) must fail with +ipc-einval+.
        (sys.gc::gc-write32 arg1 #xFFFFFFE0)
        (sys.gc::gc-write32 arg2 1)
        (let ((sk-bad (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
          ;; ES_READCONTENT (8 bytes ok, then wrapping out-pa rejected).
          (sys.gc::gc-write32 (+ vec 8) buf)
          (sys.gc::gc-write32 (+ vec 12) 8)
          (let ((rd-ok (sys.gc::ios-es-ioctlv #x0A 1 1 vec)))
            (sys.gc::gc-write32 (+ vec 8) #xFFFFFFFC)
            (sys.gc::gc-write32 (+ vec 12) 8)
            (let ((rd-wrp (sys.gc::ios-es-ioctlv #x0A 1 1 vec))
                  (cl-ok (sys.gc::ios-es-ioctlv #x0B 1 0 vec))
                  (cl-dbl (sys.gc::ios-es-ioctlv #x0B 1 0 vec)))
              (format t "es-content: dev ~D/~X open ~D seek ~D/~X rd ~D/~X close ~D/~X~%"
                      r-dev dev-id cfd sk-ok sk-bad rd-ok rd-wrp cl-ok cl-dbl))))))))

;; 4. /dev/fs virtual NAND file lifecycle & wrap/bounds guards.
(gc-reset)
(let ((attr #x10044000)
      (path #x10044006)
      (wbuf #x10044100)
      (rbuf #x10044140))
  (dotimes (i 74)
    (sys.gc::gc-write8 (+ attr i) 0))
  ;; "/tmp/b63"
  (sys.gc::gc-write8 (+ path 0) 47)
  (sys.gc::gc-write8 (+ path 1) 116)
  (sys.gc::gc-write8 (+ path 2) 109)
  (sys.gc::gc-write8 (+ path 3) 112)
  (sys.gc::gc-write8 (+ path 4) 47)
  (sys.gc::gc-write8 (+ path 5) 98)
  (sys.gc::gc-write8 (+ path 6) 54)
  (sys.gc::gc-write8 (+ path 7) 51)
  (dotimes (i 16)
    (sys.gc::gc-write8 (+ wbuf i) (logand (+ #x50 i) #xFF)))
  (let ((cr (sys.gc::ios-fs-ioctl #x09 attr 74 0 0))
        (slot (sys.gc::ios-fs-open-file path)))
    (let ((w-ok (sys.gc::ios-fs-write slot 0 wbuf 16))
          (w-ptr (sys.gc::ios-fs-write slot 0 #xFFFFFFF8 16))
          (w-pos (sys.gc::ios-fs-write slot #xFFFFFFF8 wbuf 16))
          (sk-set (sys.gc::ios-fs-seek slot 0 8 0))
          (sk-cur (sys.gc::ios-fs-seek slot 8 4 1))
          (sk-end (sys.gc::ios-fs-seek slot 0 0 2))
          (sk-bad (sys.gc::ios-fs-seek slot 8 #xFFFFFFE0 1))
          (r-ok (sys.gc::ios-fs-read slot 0 rbuf 16))
          (r-ptr (sys.gc::ios-fs-read slot 0 #xFFFFFFF8 16))
          (diff 0))
      (dotimes (i 16)
        (when (/= (sys.gc::gc-read8 (+ rbuf i)) (sys.gc::gc-read8 (+ wbuf i)))
          (setq diff 1)))
      (let ((del (sys.gc::ios-fs-ioctl #x07 path 9 0 0)))
        (format t "fs-file: cr ~D w ~D/~X/~X sk ~D/~D/~D/~X r ~D/~X diff ~D del ~D~%"
                cr w-ok w-ptr w-pos sk-set sk-cur sk-end sk-bad r-ok r-ptr diff del)))))

;; 5. HW_SRNPROT reset invariant (bit 5 = 1 = low SRAM bank) and zero unknown IO errors.
(gc-reset)
(starlet-reset)
(format t "srnprot-err: srnprot ~X bank ~D unknown ~D~%"
        sys.gc::*hw-srnprot*
        (if (/= (logand sys.gc::*hw-srnprot* #x20) 0) 1 0)
        sys.gc::*io-unknown-count*)
