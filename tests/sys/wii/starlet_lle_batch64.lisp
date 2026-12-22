;;;; starlet_lle_batch64.lisp - Wii LLE Batch 64: multi-request Starlet IOS kernel
;;;; IRQ-driven IPC dispatcher running in ARM926EJ-S with 2-level MMU enabled
;;;; (back-to-back IOS_OPEN / IOS_IOCTL with Hollywood AES+SHA DMA offload /
;;;; IOS_CLOSE), Hollywood AES-128-CBC decrypt & IV chaining verification,
;;;; Hollywood SHA-1 repeatability check, /dev/usb/oh1 Bluetooth HCI/ACL guards,
;;;; /dev/net/ssl & /dev/net/wd/command lifecycle & wrap guards, and HW_SRNPROT
;;;; reset invariant.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Multi-request Starlet IRQ-driven IPC dispatcher with 2-level MMU enabled
;;    and Hollywood AES/SHA DMA offload from inside the Starlet IRQ handler.
;;    UNVERIFIED against live Hollywood boot/MMU/IRQ/crypto/IPC timing.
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
      (aes-src #x10002200)
      (aes-dst #x10002240)
      (aes-dec #x10002280)
      (sha-src #x10002300)
      (b1 #x0D400100))
  ;; Little-endian L1 section + L2 coarse 4 KiB page table descriptors.
  (arm-bus-write32 (+ l1 (ash #x0D0 2)) #x0D000C02) ; 1 MiB identity Hollywood AES/SHA/NAND MMIO
  (arm-bus-write32 (+ l1 (ash #x0D4 2)) #x0D400C02) ; 1 MiB identity SRAM
  (arm-bus-write32 (+ l1 (ash #x0D8 2)) #x0D800C02) ; 1 MiB identity Hollywood IPC/IRQ MMIO
  (arm-bus-write32 (+ l1 (ash #x100 2)) #x10000C02) ; 1 MiB identity MEM2
  (arm-bus-write32 (+ l1 (ash #xFFF 2)) #xFFF00C02) ; 1 MiB identity high vectors
  (arm-bus-write32 (+ l1 (ash #x400 2)) (logior l2 #x001)) ; coarse L2 for 40000000h..400FFFFFh
  (arm-bus-write32 (+ l2 4) #x10001FF2) ; VA 40001000h -> PA 10001000h (AP=3 RW)
  (arm-bus-write32 (+ l2 8) #x10002FF2) ; VA 40002000h -> PA 10002000h (AP=3 RW)

  ;; High IRQ vector at FFFF0018h (low SRAM offset 18h) -> VA 40001100h.
  (starlet-sram-write32 #x18 #xE51FF004) ; LDR PC, [PC, #-4]
  (starlet-sram-write32 #x1C #x40001100) ; IRQ handler VA

  ;; Seed AES key, IV, plaintext (16 bytes), and SHA-1 block (64 bytes).
  (dotimes (i 4)
    (starlet-mmio-write32 #x0D02000C (logior #x00010203 (ash i 24)))
    (starlet-mmio-write32 #x0D020010 (logior #x10203040 i)))
  (dotimes (i 16)
    (arm-bus-write8 (+ aes-src i) (logand (+ #xA0 i) #xFF))
    (arm-bus-write8 (+ aes-dst i) 0)
    (arm-bus-write8 (+ aes-dec i) 0))
  (dotimes (i 64)
    (arm-bus-write8 (+ sha-src i) (logand (+ #x30 i) #xFF)))
  (starlet-mmio-write32 #x0D020004 aes-src)
  (starlet-mmio-write32 #x0D020008 aes-dst)
  (starlet-mmio-write32 #x0D030004 sha-src)
  (starlet-mmio-write32 #x0D030008 #x67452301)
  (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
  (starlet-mmio-write32 #x0D030010 #x98BADCFE)
  (starlet-mmio-write32 #x0D030014 #x10325476)
  (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)

  ;; Clear IPC dispatch counter at PA 10002100h.
  (arm-bus-write32 (+ ipc-pa #x100) 0)

  ;; Kernel idle loop at PA 10001000h (VA 40001000h).
  (arm-bus-write32 (+ kern-pa #x00) #xE3A00000) ; MOV R0, #0
  (arm-bus-write32 (+ kern-pa #x04) #xEE070F90) ; MCR p15, 0, R0, c7, c0, 4 (WFI)
  (arm-bus-write32 (+ kern-pa #x08) #xEAFFFFFD) ; B 40001000h

  ;; Multi-request IRQ-driven IPC dispatcher at PA 10001100h (VA 40001100h).
  (arm-bus-write32 (+ irq-pa #x00) #xE59F0088) ; LDR R0, =0D800000h (HW_IPC base)
  (arm-bus-write32 (+ irq-pa #x04) #xE5901000) ; LDR R1, [R0, #0x00] (HW_IPC_PPCMSG)
  (arm-bus-write32 (+ irq-pa #x08) #xE59F2084) ; LDR R2, =40002000h (IPC VA via L2)
  (arm-bus-write32 (+ irq-pa #x0C) #xE5923000) ; LDR R3, [R2, #0x00] (cmd)
  (arm-bus-write32 (+ irq-pa #x10) #xE3530001) ; CMP R3, #1 (IOS_OPEN)
  (arm-bus-write32 (+ irq-pa #x14) #x03A06007) ; MOVEQ R6, #7 (fd)
  (arm-bus-write32 (+ irq-pa #x18) #xE3530002) ; CMP R3, #2 (IOS_CLOSE)
  (arm-bus-write32 (+ irq-pa #x1C) #x03A06000) ; MOVEQ R6, #0
  (arm-bus-write32 (+ irq-pa #x20) #xE3530006) ; CMP R3, #6 (IOS_IOCTL)
  (arm-bus-write32 (+ irq-pa #x24) #x1A000009) ; BNE +0x50 (common reply path)
  (arm-bus-write32 (+ irq-pa #x28) #xE59F4068) ; LDR R4, =0D020000h (HW_AES base)
  (arm-bus-write32 (+ irq-pa #x2C) #xE59F5068) ; LDR R5, =90000000h (EXEC|CRYPT|enc|16B)
  (arm-bus-write32 (+ irq-pa #x30) #xE5845000) ; STR R5, [R4, #0x00] (HW_AES_CTRL)
  (arm-bus-write32 (+ irq-pa #x34) #xE59F4064) ; LDR R4, =0D030000h (HW_SHA base)
  (arm-bus-write32 (+ irq-pa #x38) #xE3A05102) ; MOV R5, #0x80000000 (EXEC|1 block)
  (arm-bus-write32 (+ irq-pa #x3C) #xE5845000) ; STR R5, [R4, #0x00] (HW_SHA_CTRL)
  (arm-bus-write32 (+ irq-pa #x40) #xE5946008) ; LDR R6, [R4, #0x08] (HW_SHA_H0)
  (arm-bus-write32 (+ irq-pa #x44) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x48) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x4C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x50) #xE3A07008) ; MOV R7, #8 (IPC_REPLY)
  (arm-bus-write32 (+ irq-pa #x54) #xE5827000) ; STR R7, [R2, #0x00] (reply header)
  (arm-bus-write32 (+ irq-pa #x58) #xE5826004) ; STR R6, [R2, #0x04] (reply result)
  (arm-bus-write32 (+ irq-pa #x5C) #xE5823008) ; STR R3, [R2, #0x08] (prev cmd)
  (arm-bus-write32 (+ irq-pa #x60) #xE5928100) ; LDR R8, [R2, #0x100] (dispatch cnt)
  (arm-bus-write32 (+ irq-pa #x64) #xE2888001) ; ADD R8, R8, #1
  (arm-bus-write32 (+ irq-pa #x68) #xE5828100) ; STR R8, [R2, #0x100]
  (arm-bus-write32 (+ irq-pa #x6C) #xE5801008) ; STR R1, [R0, #0x08] (HW_IPC_ARMMSG)
  (arm-bus-write32 (+ irq-pa #x70) #xE3A09037) ; MOV R9, #0x37 (IY1|IY2|Y1|Y2|W1C X1)
  (arm-bus-write32 (+ irq-pa #x74) #xE580900C) ; STR R9, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ irq-pa #x78) #xE3A09101) ; MOV R9, #0x40000000 (+hw-irq-ipc+)
  (arm-bus-write32 (+ irq-pa #x7C) #xE5809038) ; STR R9, [R0, #0x38] (W1C HW_ARMIRQFLAG)
  (arm-bus-write32 (+ irq-pa #x80) #xE25EF004) ; SUBS PC, LR, #4
  (arm-bus-write32 (+ irq-pa #x84) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x88) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x8C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x90) #x0D800000) ; literal: HW_IPC base
  (arm-bus-write32 (+ irq-pa #x94) #x40002000) ; literal: IPC VA
  (arm-bus-write32 (+ irq-pa #x98) #x0D020000) ; literal: HW_AES base
  (arm-bus-write32 (+ irq-pa #x9C) #x90000000) ; literal: HW_AES_CTRL EXEC|CRYPT|enc|16B
  (arm-bus-write32 (+ irq-pa #xA0) #x0D030000) ; literal: HW_SHA base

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
  (let ((hpre (arm-halted *starlet*)))
    ;; Request 1: IOS_OPEN (cmd=1)
    (arm-bus-write32 (+ ipc-pa #x00) 1)
    (arm-bus-write32 (+ ipc-pa #x04) 0)
    (arm-bus-write32 (+ ipc-pa #x08) 0)
    (sys.gc::hw-write32 #x000 ipc-pa)
    (sys.gc::hw-write32 #x004 #x31)
    (starlet-step 40)
    (let ((r1-hdr (arm-bus-read32 (+ ipc-pa #x00)))
          (r1-res (arm-bus-read32 (+ ipc-pa #x04)))
          (r1-cmd (arm-bus-read32 (+ ipc-pa #x08)))
          (h1 (arm-halted *starlet*)))
      ;; Request 2: IOS_IOCTL (cmd=6) -> triggers Hollywood AES + SHA offload inside IRQ
      (arm-bus-write32 (+ ipc-pa #x00) 6)
      (arm-bus-write32 (+ ipc-pa #x04) 0)
      (arm-bus-write32 (+ ipc-pa #x08) r1-res)
      (sys.gc::hw-write32 #x000 ipc-pa)
      (sys.gc::hw-write32 #x004 #x31)
      (starlet-step 56)
      (let ((r2-hdr (arm-bus-read32 (+ ipc-pa #x00)))
            (r2-res (arm-bus-read32 (+ ipc-pa #x04)))
            (r2-cmd (arm-bus-read32 (+ ipc-pa #x08)))
            (h2 (arm-halted *starlet*))
            (aes-chg (if (/= (arm-bus-read32 aes-dst) (arm-bus-read32 aes-src)) 1 0))
            (sha-chg (if (/= (arm-bus-read32 (+ ipc-pa #x04)) #x67452301) 1 0)))
        ;; Request 3: IOS_CLOSE (cmd=2)
        (arm-bus-write32 (+ ipc-pa #x00) 2)
        (arm-bus-write32 (+ ipc-pa #x04) #x99)
        (arm-bus-write32 (+ ipc-pa #x08) r1-res)
        (sys.gc::hw-write32 #x000 ipc-pa)
        (sys.gc::hw-write32 #x004 #x31)
        (starlet-step 40)
        (format t "multi-irq-ipc: h ~D/~D/~D/~D r1 ~D/~D/~D r2 ~D/~D/~D r3 ~D/~D/~D cnt ~D aes ~D sha ~D cpsr ~X~%"
                hpre h1 h2 (arm-halted *starlet*)
                r1-hdr r1-res r1-cmd
                r2-hdr (if (/= r2-res 0) 1 0) r2-cmd
                (arm-bus-read32 (+ ipc-pa #x00))
                (arm-bus-read32 (+ ipc-pa #x04))
                (arm-bus-read32 (+ ipc-pa #x08))
                (arm-bus-read32 (+ ipc-pa #x100))
                aes-chg sha-chg (arm-cpsr *starlet*))

        ;; 2. Decrypt the IRQ-encrypted block & verify IV chaining (bit 26).
        (starlet-mmio-write32 #x0D020004 aes-dst)
        (starlet-mmio-write32 #x0D020008 aes-dec)
        (starlet-mmio-write32 #x0D020000 #x98000000) ; EXEC|CRYPT|DECRYPT|16B
        (let ((dec-diff 0))
          (dotimes (i 16)
            (when (/= (arm-bus-read8 (+ aes-dec i)) (arm-bus-read8 (+ aes-src i)))
              (setq dec-diff 1)))
          (starlet-mmio-write32 #x0D020004 aes-src)
          (starlet-mmio-write32 #x0D020008 aes-dec)
          (starlet-mmio-write32 #x0D020000 #x94000000) ; EXEC|CRYPT|CHAIN_IV|encrypt|16B
          (let ((chain-diff (if (/= (arm-bus-read32 aes-dec) (arm-bus-read32 aes-dst)) 1 0)))
            (format t "hw-aes-chain: decdiff ~D chaindiff ~D~%" dec-diff chain-diff)))

        ;; 3. Repeat SHA-1 compression from fresh IV and compare against IRQ handler's H0.
        (starlet-mmio-write32 #x0D030004 sha-src)
        (starlet-mmio-write32 #x0D030008 #x67452301)
        (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
        (starlet-mmio-write32 #x0D030010 #x98BADCFE)
        (starlet-mmio-write32 #x0D030014 #x10325476)
        (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)
        (starlet-mmio-write32 #x0D030000 #x80000000)
        (let ((same (if (= (starlet-mmio-read32 #x0D030008) r2-res) 1 0)))
          (format t "hw-sha-repeat: same ~D~%" same))))))

;; 4. /dev/usb/oh1 Bluetooth HCI reset + INTRMSG pop + wrap/bounds guards.
;; UNVERIFIED exact hardware error code for wrapping /dev/usb/oh1 IPC pointers.
(gc-reset)
(sys.gc::ios-bt-reset)
(let ((vec #x10045000)
      (cmd #x10045100)
      (evt #x10045140)
      (ep #x10045180))
  ;; HCI_Reset (opcode 0x0C03, len 0)
  (sys.gc::gc-write8 cmd #x03)
  (sys.gc::gc-write8 (+ cmd 1) #x0C)
  (sys.gc::gc-write8 (+ cmd 2) 0)
  (sys.gc::gc-write32 vec cmd)
  (sys.gc::gc-write32 (+ vec 4) 3)
  (let ((cr (sys.gc::ios-bt-ioctlv #x10045200 0 1 0 vec)))
    (sys.gc::gc-write32 (+ vec 16) evt)
    (sys.gc::gc-write32 (+ vec 20) 16)
    (let ((ir (sys.gc::ios-bt-ioctlv #x10045240 2 1 2 vec))
          (e0 (sys.gc::gc-read8 evt))
          (e3 (sys.gc::gc-read8 (+ evt 3)))
          (e4 (sys.gc::gc-read8 (+ evt 4)))
          (e5 (sys.gc::gc-read8 (+ evt 5)))
          ;; Wrap guards
          (w-vec (sys.gc::ios-bt-ioctlv #x10045280 0 1 1 #xFFFFFFFC)))
      (sys.gc::gc-write32 vec #xFFFFFFFE)
      (sys.gc::gc-write32 (+ vec 4) 3)
      (let ((w-cmd (sys.gc::ios-bt-ioctlv #x10045280 0 1 0 vec)))
        (sys.gc::gc-write32 (+ vec 16) #xFFFFFFFC)
        (sys.gc::gc-write32 (+ vec 20) 8)
        (let ((w-int (sys.gc::ios-bt-ioctlv #x10045280 2 1 2 vec)))
          (sys.gc::gc-write32 vec ep)
          (sys.gc::gc-write32 (+ vec 4) 0)
          (let ((w-ep (sys.gc::ios-bt-ioctlv #x10045280 1 1 2 vec)))
            (format t "bt-oh1-guards: cr ~D ir ~D evt ~X/~X/~X/~X w ~X/~X/~X/~X~%"
                    cr ir e0 e4 e3 e5 w-vec w-cmd w-int w-ep)))))))

;; 5. /dev/net/ssl context lifecycle & /dev/net/wd/command config/info & wrap guards.
;; UNVERIFIED exact hardware error codes for offline SSL/WD calls and wrapping pointers.
(gc-reset)
(sys.gc::ios-net-reset)
(let ((vec #x10046000)
      (res #x10046100)
      (arg #x10046104)
      (wd-in #x10046140)
      (wd-out #x10046180))
  (sys.gc::gc-write32 vec res)
  (sys.gc::gc-write32 (+ vec 4) 4)
  (sys.gc::gc-write32 (+ vec 8) arg)
  (sys.gc::gc-write32 (+ vec 12) 4)
  (sys.gc::gc-write32 arg 0)
  (sys.gc::ios-ssl-ioctlv #x01 1 1 vec) ; SSL_NEW
  (let ((ctx (sys.gc::gc-read32 res)))
    (sys.gc::gc-write32 arg ctx)
    (sys.gc::ios-ssl-ioctlv #x0B 1 1 vec) ; SSL_SETROOTCADEFAULT
    (let ((r-ca (sys.gc::gc-read32 res)))
      (sys.gc::ios-ssl-ioctlv #x02 1 1 vec) ; SSL_CONNECT (offline)
      (let ((r-con (sys.gc::gc-read32 res)))
        (sys.gc::ios-ssl-ioctlv #x06 1 1 vec) ; SSL_SHUTDOWN
        (let ((r-sh (sys.gc::gc-read32 res)))
          (sys.gc::ios-ssl-ioctlv #x06 1 1 vec) ; double shutdown
          (let ((r-dbl (sys.gc::gc-read32 res)))
            ;; WD_SetConfig (ch=6), WD_GetChannel, WD_GetInfo, wrap guard
            (sys.gc::gc-write32 wd-in 6)
            (let ((w-set (sys.gc::ios-wd-ioctl #x1005 wd-in 4 0 0))
                  (w-get (sys.gc::ios-wd-ioctl #x100F 0 0 wd-out 4))
                  (w-ch (sys.gc::gc-read32 wd-out))
                  (w-inf (sys.gc::ios-wd-ioctl #x100E 0 0 wd-out #x90))
                  (w-r0 (sys.gc::gc-read8 (+ wd-out 6)))
                  (w-r1 (sys.gc::gc-read8 (+ wd-out 7)))
                  (w-bad (sys.gc::ios-wd-ioctl #x100F 0 0 #xFFFFFFFE 4)))
              (format t "net-ssl-wd: ssl ~D/~D/~X/~D/~X wd ~D/~D/~D/~D/~X~X/~X~%"
                      ctx r-ca r-con r-sh r-dbl
                      w-set w-get w-ch w-inf w-r0 w-r1 w-bad))))))))

;; 6. HW_SRNPROT reset invariant (bit 5 = 1 = low SRAM bank) and zero unknown IO errors.
(gc-reset)
(starlet-reset)
(format t "srnprot-err: srnprot ~X bank ~D unknown ~D~%"
        sys.gc::*hw-srnprot*
        (if (/= (logand sys.gc::*hw-srnprot* #x20) 0) 1 0)
        sys.gc::*io-unknown-count*)
