;;;; starlet_lle_batch62.lisp - Wii LLE Batch 62: Starlet boot1 -> boot2 MEM2
;;;; load with L1 section + L2 coarse 4 KiB MMU enable, virtual-address IPC
;;;; request servicing via HW_IPC_PPCMSG / HW_IPC_ARMMSG / HW_IPC_ARMCTRL,
;;;; CP15 c8,c7,1 MVA TLB invalidation and permission fault checks, /dev/di
;;;; read/inquiry/error wrap guards, /dev/aes multi-block CBC chaining and
;;;; /dev/sha 2-block final padding wrap guards, and HW_SRNPROT reset check.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Starlet boot1 -> boot2 MEM2 multi-segment setup, 2-level MMU enable
;;    (TTBR0 + L1 sections + L2 coarse 4 KiB small pages + SCTLR.M=1),
;;    virtual-address execution (VA 40001000h -> PA 10001000h), and servicing
;;    a real Broadway IPC request from Starlet ARM926EJ-S code.
;; UNVERIFIED against live Hollywood boot1/boot2/MMU/IPC timing.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x034 sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80003C sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80000C #x30)
(sys.gc::hw-write32 #x004 #x30)
(sys.gc::hw-write32 #x000 #x10026000)
(sys.gc::hw-write32 #x004 #x31) ; X1: Broadway submits IPC request

;; Build ARM926EJ-S little-endian page tables in MEM2 (PA 10004000h L1, 10008000h coarse L2).
(let ((l1 #x10004000)
      (l2 #x10008000)
      (code-pa #x10001000)
      (data-pa #x10002000)
      (alt-pa #x10003000)
      (b1 #x0D400100))
  ;; Clear active L1/L2 entries we touch via arm-bus-write32 (little-endian).
  (arm-bus-write32 (+ l1 (ash #x0D4 2)) #x0D400C02) ; 1 MiB identity SRAM
  (arm-bus-write32 (+ l1 (ash #x0D8 2)) #x0D800C02) ; 1 MiB identity Hollywood MMIO
  (arm-bus-write32 (+ l1 (ash #x100 2)) #x10000C02) ; 1 MiB identity MEM2
  (arm-bus-write32 (+ l1 (ash #x200 2)) #x10000C02) ; 1 MiB VA 20000000h -> PA 10000000h
  (arm-bus-write32 (+ l1 (ash #x400 2)) (logior l2 #x001)) ; Coarse L2 for VA 40000000h..400FFFFFh
  ;; L2[1]: VA 40001000h -> PA 10001000h (4 KiB small page, AP=3 RW)
  (arm-bus-write32 (+ l2 4) #x10001FF2)
  ;; L2[2]: VA 40002000h -> PA 10002000h (4 KiB small page, AP=3 RW)
  (arm-bus-write32 (+ l2 8) #x10002FF2)
  ;; Seed data segments in MEM2.
  (arm-bus-write32 data-pa #x00000042)
  (arm-bus-write32 alt-pa #xCAFEBABE)
  ;; Stage boot2 IPC server segment at PA 10001000h (runs at VA 40001000h).
  (arm-bus-write32 (+ code-pa #x00) #xE59F4024) ; LDR R4, =0D800000h (HW_IPC base)
  (arm-bus-write32 (+ code-pa #x04) #xE5945000) ; LDR R5, [R4, #0x00] (HW_IPC_PPCMSG)
  (arm-bus-write32 (+ code-pa #x08) #xE59F6020) ; LDR R6, =40002000h (data VA via L2 4 KiB)
  (arm-bus-write32 (+ code-pa #x0C) #xE5967000) ; LDR R7, [R6, #0x00]
  (arm-bus-write32 (+ code-pa #x10) #xE0858007) ; ADD R8, R5, R7
  (arm-bus-write32 (+ code-pa #x14) #xE5848008) ; STR R8, [R4, #0x08] (HW_IPC_ARMMSG)
  (arm-bus-write32 (+ code-pa #x18) #xE3A09037) ; MOV R9, #0x37 (IY1|IY2|Y1|Y2|W1C X1)
  (arm-bus-write32 (+ code-pa #x1C) #xE584900C) ; STR R9, [R4, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ code-pa #x20) #xE59FA00C) ; LDR R10, =20002000h (data VA via L1 1 MiB)
  (arm-bus-write32 (+ code-pa #x24) #xE59AB000) ; LDR R11, [R10, #0x00]
  (arm-bus-write32 (+ code-pa #x28) #xEAFFFFFE) ; B .
  (arm-bus-write32 (+ code-pa #x2C) #x0D800000) ; HW_IPC base
  (arm-bus-write32 (+ code-pa #x30) #x40002000) ; L2 4 KiB data VA
  (arm-bus-write32 (+ code-pa #x34) #x20002000) ; L1 1 MiB data VA
  ;; Stage boot1 trampoline in SRAM (0D400100h): enable MMU (dom 0 client) and BX to VA 40001000h.
  (arm-bus-write32 (+ b1 #x00) #xE59F0024) ; LDR R0, =10004000h (TTBR0)
  (arm-bus-write32 (+ b1 #x04) #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0
  (arm-bus-write32 (+ b1 #x08) #xE3A00001) ; MOV R0, #1 (domain 0 client)
  (arm-bus-write32 (+ b1 #x0C) #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0
  (arm-bus-write32 (+ b1 #x10) #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ b1 #x14) #xE3800001) ; ORR R0, R0, #1 (SCTLR.M = 1)
  (arm-bus-write32 (+ b1 #x18) #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ b1 #x1C) #xE59F000C) ; LDR R0, =40001000h (boot2 VA)
  (arm-bus-write32 (+ b1 #x20) #xE12FFF10) ; BX R0
  (arm-bus-write32 (+ b1 #x24) #xEAFFFFFE) ; B .
  (arm-bus-write32 (+ b1 #x28) #xE1A00000) ; NOP
  (arm-bus-write32 (+ b1 #x2C) #x10004000) ; TTBR0
  (arm-bus-write32 (+ b1 #x30) #x40001000) ; boot2 virtual entry
  (setf (arm-cpsr *starlet*) #xD3
        (arm-pc *starlet*) b1
        (arm-npc *starlet*) (+ b1 4))
  (starlet-step 19)
  (format t "boot1-mmu-ipc: r5 ~X r7 ~X r8 ~X r11 ~X armmsg ~X ctrl ~X pirq ~D pc ~X~%"
          (aref (arm-r *starlet*) 5)
          (aref (arm-r *starlet*) 7)
          (aref (arm-r *starlet*) 8)
          (aref (arm-r *starlet*) 11)
          (sys.gc::hw-read32 #x008)
          (logand (sys.gc::hw-read32 #x004) #x0F)
          (if (/= (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-ipc+) 0) 1 0)
          (arm-pc *starlet*))

  ;; 2. Warm TLB slot 2 for VA 40002000h (evicted by 20002000h section read), then remap
  ;;    L2[2] -> PA 10003000h, verify stale TLB hit, CP15 c8,c7,1 MVA flush, and user fault.
  (starlet-read32 #x40002000)
  (starlet-phys-write32 (+ l2 8) #x10003FF2)
  (let ((stale (starlet-read32 #x40002000)))
    (arm-cp15-written *starlet* #x0871 #x40002000)
    (let ((fresh (starlet-read32 #x40002000)))
      (starlet-phys-write32 (+ l2 8) #x10003552) ; AP=1 (priv RW, user no access)
      (starlet-tlb-flush)
      (setf (arm-cpsr *starlet*) #x10
            (arm-exc *starlet*) 0)
      (starlet-read32 #x40002000)
      (let ((dfsr (aref (arm-cp15 *starlet*) +cp15-dfsr+))
            (far (aref (arm-cp15 *starlet*) +cp15-far+))
            (exc (arm-exc *starlet*)))
        (setf (arm-cpsr *starlet*) #xD3
              (arm-exc *starlet*) 0)
        (format t "mmu-tlb-mva: stale ~X fresh ~X dfsr ~X far ~X exc ~D~%"
                stale fresh dfsr far exc)))))

;; 3. /dev/di inquiry, DVDLowRead/UnencryptedRead u32-wrap guards, and DVDLowRequestError clear.
;; UNVERIFIED exact hardware error code for wrapping /dev/di IPC pointers.
(gc-reset)
(let ((inq #x10041000)
      (in0 #x10041040)
      (err #x10041080))
  (let ((r-inq (sys.gc::ios-handle-di-ioctl #x12 0 0 inq 32))
        (w0 (sys.gc::gc-read32 inq))
        (w1 (sys.gc::gc-read32 (+ inq 4)))
        (w-inq (sys.gc::ios-handle-di-ioctl #x12 0 0 #xFFFFFFF0 32)))
    (sys.gc::gc-write32 in0 0)
    (sys.gc::gc-write32 (+ in0 4) 64)
    (sys.gc::gc-write32 (+ in0 8) 0)
    (let ((w-rd (sys.gc::ios-handle-di-ioctl #x71 in0 12 #xFFFFFFF0 64))
          (w-urd (sys.gc::ios-handle-di-ioctl #x8D in0 12 #xFFFFFFF0 64))
          (short (sys.gc::ios-handle-di-ioctl #x8D in0 12 err 16)))
      (sys.gc::ios-handle-di-ioctl #xE0 0 0 err 4)
      (let ((e1 (sys.gc::gc-read32 err)))
        (sys.gc::ios-handle-di-ioctl #xE0 0 0 err 4)
        (let ((e2 (sys.gc::gc-read32 err)))
          (format t "di-guards: inq ~D/~X/~X winq ~X wrd ~X wurd ~X short ~D err ~X/~X~%"
                  r-inq w0 w1 w-inq w-rd w-urd short e1 e2))))))

;; 4. /dev/aes multi-block CBC chaining + wrap guard, /dev/sha 2-block final pad + wrap guard.
;; UNVERIFIED exact hardware error code for wrapping /dev/aes and /dev/sha pointers.
(gc-reset)
(let ((vec #x10042000)
      (src #x10042100)
      (key #x10042140)
      (enc #x10042180)
      (dec #x100421C0)
      (iv #x10042200)
      (ctx #x10042240)
      (dig #x10042280))
  (dotimes (i 32)
    (sys.gc::gc-write8 (+ src i) (logand (+ #x10 i) #xFF)))
  (dotimes (i 16)
    (sys.gc::gc-write8 (+ key i) (logand (+ #xA0 i) #xFF))
    (sys.gc::gc-write8 (+ iv i) (logand (+ #x20 i) #xFF)))
  (sys.gc::gc-write32 vec src)
  (sys.gc::gc-write32 (+ vec 4) 32)
  (sys.gc::gc-write32 (+ vec 8) key)
  (sys.gc::gc-write32 (+ vec 12) 16)
  (sys.gc::gc-write32 (+ vec 16) enc)
  (sys.gc::gc-write32 (+ vec 20) 32)
  (sys.gc::gc-write32 (+ vec 24) iv)
  (sys.gc::gc-write32 (+ vec 28) 16)
  (let ((ae (sys.gc::ios-aes-ioctlv #x02 2 2 vec))
        (iv-diff 0))
    (dotimes (i 16)
      (when (/= (sys.gc::gc-read8 (+ iv i)) (sys.gc::gc-read8 (+ enc 16 i)))
        (setq iv-diff 1)))
    ;; Reset IV and decrypt back to dec.
    (dotimes (i 16)
      (sys.gc::gc-write8 (+ iv i) (logand (+ #x20 i) #xFF)))
    (sys.gc::gc-write32 vec enc)
    (sys.gc::gc-write32 (+ vec 16) dec)
    (let ((ad (sys.gc::ios-aes-ioctlv #x03 2 2 vec))
          (pt-diff 0))
      (dotimes (i 32)
        (when (/= (sys.gc::gc-read8 (+ dec i)) (sys.gc::gc-read8 (+ src i)))
          (setq pt-diff 1)))
      (sys.gc::gc-write32 (+ vec 16) #xFFFFFFF8)
      (let ((awrp (sys.gc::ios-aes-ioctlv #x02 2 2 vec)))
        ;; /dev/sha: INIT -> UPDATE (64B) -> FINAL (56B, 2-block pad) + wrapping digest guard.
        (sys.gc::gc-write32 vec ctx)
        (sys.gc::gc-write32 (+ vec 4) 28)
        (let ((si (sys.gc::ios-sha-ioctlv #x00 0 1 vec)))
          (sys.gc::gc-write32 vec src)
          (sys.gc::gc-write32 (+ vec 4) 64)
          (sys.gc::gc-write32 (+ vec 8) ctx)
          (sys.gc::gc-write32 (+ vec 12) 28)
          (let ((su (sys.gc::ios-sha-ioctlv #x01 1 1 vec)))
            (sys.gc::gc-write32 (+ vec 4) 56)
            (sys.gc::gc-write32 (+ vec 16) dig)
            (sys.gc::gc-write32 (+ vec 20) 20)
            (let ((sf (sys.gc::ios-sha-ioctlv #x02 1 2 vec))
                  (bits (sys.gc::gc-read32 (+ ctx 24))))
              (sys.gc::gc-write32 (+ vec 16) #xFFFFFFF8)
              (let ((swrp (sys.gc::ios-sha-ioctlv #x02 1 2 vec)))
                (format t "crypto-stream: aes ~D/~D ivd ~D ptd ~D wrp ~X sha ~D/~D/~D bits ~D wrp ~X~%"
                        ae ad iv-diff pt-diff awrp si su sf bits swrp)))))))))

;; 5. HW_SRNPROT reset invariant (bit 5 = 1 = low SRAM bank) and zero unknown IO errors.
(gc-reset)
(starlet-reset)
(format t "srnprot-err: srnprot ~X bank ~D unknown ~D~%"
        sys.gc::*hw-srnprot*
        (if (/= (logand sys.gc::*hw-srnprot* #x20) 0) 1 0)
        sys.gc::*io-unknown-count*)
