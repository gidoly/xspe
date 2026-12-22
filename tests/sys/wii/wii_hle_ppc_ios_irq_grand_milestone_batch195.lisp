;;;; wii_hle_ppc_ios_irq_grand_milestone_batch195.lisp - Wii/GC HLE/MLE Grand Milestone Batch 195:
;;;;   Unified live Broadway PPC32 guest at VA 0x80004000 with a shared real-mode 0x500
;;;;   External Interrupt handler at PA 0x00000500 driving all 4 stages in sequence:
;;;;     Stage 1 (Hardware IRQs): VI_DI0 0x500 IRQ, BP #x48 (TOKEN_INT #xBEEF) & BP #x45
;;;;       (DRAW_DONE) PE 0x500 IRQs, AI/DSP Audio Interface DMA (AIDINT + sample counter).
;;;;     Stage 2 (BT + Wiimote + STM + DI + Hollywood MMIO): /dev/usb/oh1/57e/305 HCI Reset,
;;;;       Read_BD_ADDR, L2CAP HID Control/Interrupt, live Wiimote input report 0x30 (0x0808),
;;;;       /dev/stm/immediate idle/dim, DI MMIO (DISR/DICVR/DICFG), HW_AHBPROT/HW_VERSION.
;;;;     Stage 3 (Crypto + Security + Storage IPC): /dev/aes AES-128-CBC round-trip,
;;;;       /dev/sha SHA-1("abc"), /dev/es DeviceID/Views, /dev/fs create/write/rename/read/
;;;;       delete/ENOENT, /dev/sdio/slot0 status, /dev/usb/oh0 port status.
;;;;     Stage 4 (Network & Wireless IPC): /dev/net/ncd/manage MAC/config, /dev/net/kd/time
;;;;       UTC/enabled, /dev/net/ssl context lifecycle, /dev/wl0 info/channel/mode.
;;;;   Writes done marker B195D00E, verifies unk=0 and unmap=0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun ppc-lis (rd imm)
  (logior (ash 15 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-li (rd imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-addi (rd ra imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-ori (ra rs imm)
  (logior (ash 24 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-andi-dot (ra rs imm)
  (logior (ash 28 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lhz (rd d ra)
  (logior (ash 40 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-sth (rs d ra)
  (logior (ash 44 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stb (rs d ra)
  (logior (ash 38 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-cmpwi (ra simm)
  (logior (ash 11 26) (ash (logand ra 31) 16) (logand simm #xFFFF)))
(defun ppc-mfmsr (rd)
  (logior #x7C0000A6 (ash (logand rd 31) 21)))
(defun ppc-mtmsr (rs)
  (logior #x7C000124 (ash (logand rs 31) 21)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))
(defun emit-beq ()
  (let ((at *asm-pc*))
    (emit (logior (ash 16 26) (ash 12 21) (ash 2 16)))
    at))
(defun emit-bne-to (target)
  (let ((rel (logand (- target *asm-pc*) #xFFFC)))
    (emit (logior (ash 16 26) (ash 4 21) (ash 2 16) rel))))
(defun patch-bc (at target)
  (let ((old (gc-read32 at))
        (rel (logand (- target at) #xFFFC)))
    (gc-write32 at (logior (logand old #xFFFF0000) rel))
    nil))

;; Synchronous Hollywood IPC submit of req-pa in r22, reply result loaded into r4
(defun emit-ipc-call ()
  (emit (ppc-stw 22 #x00 21))  ; HW_IPC_PPCMSG = PA 0x00400000
  (emit (ppc-li 4 #x01))       ; X1 = submit request
  (emit (ppc-stw 4 #x04 21))   ; HW_IPC_PPCCTRL = X1
  (emit (ppc-lwz 4 #x04 23))   ; read reply result at VA 0x80400004
  (emit (ppc-li 5 #x06))       ; W1C Y2 (bit 1) | Y1 (bit 2)
  (emit (ppc-stw 5 #x04 21)))  ; HW_IPC_PPCCTRL = Y2 | Y1

(defun emit-ipc-open (path-pa mode)
  (emit (ppc-li 4 1))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x08 23))
  (emit-li32 4 path-pa)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 mode))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call))

(defun emit-ipc-close ()
  (emit (ppc-li 4 2))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit-ipc-call))

(defun emit-ipc-read (buf-pa len)
  (emit (ppc-li 4 3))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit-li32 4 buf-pa)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 len))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call))

(defun emit-ipc-write (buf-pa len)
  (emit (ppc-li 4 4))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit-li32 4 buf-pa)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 len))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call))

(defun emit-ipc-ioctl (ioctl in-pa in-len out-pa out-len)
  (emit (ppc-li 4 6))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit (ppc-li 4 ioctl))
  (emit (ppc-stw 4 #x0C 23))
  (emit-li32 4 in-pa)
  (emit (ppc-stw 4 #x10 23))
  (emit (ppc-li 4 in-len))
  (emit (ppc-stw 4 #x14 23))
  (emit-li32 4 out-pa)
  (emit (ppc-stw 4 #x18 23))
  (emit (ppc-li 4 out-len))
  (emit (ppc-stw 4 #x1C 23))
  (emit-ipc-call))

(defun emit-ipc-ioctlv (ioctl in-cnt out-cnt vec-pa)
  (emit (ppc-li 4 7))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit (ppc-li 4 ioctl))
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 in-cnt))
  (emit (ppc-stw 4 #x10 23))
  (emit (ppc-li 4 out-cnt))
  (emit (ppc-stw 4 #x14 23))
  (emit-li32 4 vec-pa)
  (emit (ppc-stw 4 #x18 23))
  (emit-ipc-call))

;; Set iovec entry idx at base PA 0x00400300 (r23 + 0x300)
(defun emit-set-vec (idx ptr-pa len)
  (let ((off (+ #x300 (* idx 8))))
    (emit-li32 4 ptr-pa)
    (emit (ppc-stw 4 off 23))
    (emit (ppc-li 4 len))
    (emit (ppc-stw 4 (+ off 4) 23))))

;; BT INTRMSG pop (EP IN 0x82) into 0x00400480 (len 32) -> bytes read in r4
(defun emit-bt-intr-pop ()
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x480 23))
  (emit (ppc-stw 4 #x484 23))
  (emit (ppc-stw 4 #x488 23))
  (emit (ppc-stw 4 #x48C 23))
  (emit-set-vec 0 #x00400581 1)
  (emit-set-vec 1 #x00400584 2)
  (emit-set-vec 2 #x00400480 32)
  (emit-ipc-ioctlv 2 2 1 #x00400300))

;; BT CTRLMSG (3-byte HCI cmd in cmd-be) + INTRMSG pop into 0x00400480
(defun emit-bt-hci-cmd (cmd-be)
  (emit-li32 4 cmd-be)
  (emit (ppc-stw 4 #x400 23))
  (emit-set-vec 0 #x00400400 3)
  (emit-ipc-ioctlv 0 1 0 #x00400300)
  (emit-bt-intr-pop))

;; BT BLKMSG OUT (EP OUT 0x02) of pkt-pa, pkt-len
(defun emit-bt-blk-out (pkt-pa pkt-len)
  (emit-set-vec 0 #x00400580 1)
  (emit-set-vec 1 #x00400584 2)
  (emit-set-vec 2 pkt-pa pkt-len)
  (emit-ipc-ioctlv 1 3 0 #x00400300))

;; BT BLKMSG IN (EP IN 0x82) into 0x00400480 (max 32) -> bytes read in r4
(defun emit-bt-blk-in ()
  (emit-set-vec 0 #x00400581 1)
  (emit-set-vec 1 #x00400584 2)
  (emit-set-vec 2 #x00400480 32)
  (emit-ipc-ioctlv 1 2 1 #x00400300))

(defun write-cstr (pa s)
  (let ((n (length s)))
    (dotimes (i n)
      (gc-write8 (+ pa i) (char-code (char s i))))
    (gc-write8 (+ pa n) 0))
  nil)

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)

;; Zero result buffer (0x5000..0x51FF), PCM16 buffer (0x6000..0x603F), IPC workspace (0x400000..0x400FFF)
(dotimes (i 128)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16)
  (gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 1024)
  (gc-write32 (+ #x00400000 (ash i 2)) 0))

;; Device & NAND path strings (32-byte aligned slots in 0x00400100..0x004002BF)
(write-cstr #x00400100 "/dev/usb/oh1/57e/305")
(write-cstr #x00400120 "/dev/stm/immediate")
(write-cstr #x00400140 "/dev/aes")
(write-cstr #x00400160 "/dev/sha")
(write-cstr #x00400180 "/dev/es")
(write-cstr #x004001A0 "/dev/fs")
(write-cstr #x004001C0 "/tmp/b195_a.bin")
(write-cstr #x004001E0 "/tmp/b195_b.bin")
(write-cstr #x00400200 "/dev/sdio/slot0")
(write-cstr #x00400220 "/dev/usb/oh0")
(write-cstr #x00400240 "/dev/net/ncd/manage")
(write-cstr #x00400260 "/dev/net/kd/time")
(write-cstr #x00400280 "/dev/net/ssl")
(write-cstr #x004002A0 "/dev/wl0")

;; BT endpoint bytes and L2CAP Connection Request packets
(gc-write8  #x00400580 #x02)       ; EP OUT 0x02
(gc-write8  #x00400581 #x82)       ; EP IN  0x82
;; L2CAP Conn Req for HID Control (PSM=0x0011, SCID=0x0080, ident=0x01)
(gc-write32 #x004005A0 #x0B200C00)
(gc-write32 #x004005A4 #x08000100)
(gc-write32 #x004005A8 #x02010400)
(gc-write32 #x004005AC #x11008000)
;; L2CAP Conn Req for HID Interrupt (PSM=0x0013, SCID=0x0081, ident=0x02)
(gc-write32 #x004005C0 #x0B200C00)
(gc-write32 #x004005C4 #x08000100)
(gc-write32 #x004005C8 #x02020400)
(gc-write32 #x004005CC #x13008100)

;; AES-128-CBC NIST SP 800-38A F.2.1 key, IV, plaintext (32 bytes)
(gc-write32 #x00400600 #x2B7E1516)
(gc-write32 #x00400604 #x28AED2A6)
(gc-write32 #x00400608 #xABF71588)
(gc-write32 #x0040060C #x09CF4F3C)
(gc-write32 #x00400620 #x00010203)
(gc-write32 #x00400624 #x04050607)
(gc-write32 #x00400628 #x08090A0B)
(gc-write32 #x0040062C #x0C0D0E0F)
(gc-write32 #x00400640 #x6BC1BEE2)
(gc-write32 #x00400644 #x2E409F96)
(gc-write32 #x00400648 #xE93D7E11)
(gc-write32 #x0040064C #x7393172A)
(gc-write32 #x00400650 #xAE2D8A57)
(gc-write32 #x00400654 #x1E03AC9C)
(gc-write32 #x00400658 #x9EB76FAC)
(gc-write32 #x0040065C #x45AF8E51)

;; SHA-1 input "abc"
(gc-write8 #x00400700 #x61)
(gc-write8 #x00400701 #x62)
(gc-write8 #x00400702 #x63)

;; FSAttr struct (76 bytes) at 0x00400780 for ISFS_CREATEFILE
(gc-write32 #x00400780 0)
(gc-write16 #x00400784 0)
(write-cstr #x00400786 "/tmp/b195_a.bin")
(gc-write8  #x004007C6 3)
(gc-write8  #x004007C7 3)
(gc-write8  #x004007C8 3)
(gc-write8  #x004007C9 0)

;; ISFS_RENAME pair (128 bytes) at 0x00400800
(write-cstr #x00400800 "/tmp/b195_a.bin")
(write-cstr #x00400840 "/tmp/b195_b.bin")

;; ES test title ID 00010001-42313935 ("B195")
(gc-write32 #x00400900 #x00010001)
(gc-write32 #x00400904 #x42313935)

;; ============================================================================
;; Shared real-mode 0x500 External Interrupt Handler (uses r8..r12 only)
;; ============================================================================
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))        ; r12 = result buffer PA 0x00005000
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))     ; r11 = PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))       ; r10 = PI_INTSR

;; VI Display Interrupt (bit 8 = 0x0100)
(emit (ppc-andi-dot 9 10 #x0100))
(let ((skip-vi (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x2000))     ; r8 = VI regs PA 0x0C002000
  (emit (ppc-lwz 9 #x30 8))       ; r9 = VI_DI0
  (emit (ppc-stw 9 #x08 12))      ; save vi-di0-seen at +0x08
  (emit (ppc-lis 9 #x1002))
  (emit (ppc-ori 9 9 #x0001))     ; clear IR_INT, keep IR_MASK | VCT=2 | HCT=1
  (emit (ppc-stw 9 #x30 8))
  (emit (ppc-lwz 9 #x04 12))      ; vi-irq-cnt++ at +0x04
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x04 12))
  (patch-bc skip-vi *asm-pc*))

;; PE_TOKEN (bit 9 = 0x0200)
(emit (ppc-andi-dot 9 10 #x0200))
(let ((skip-tok (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x1000))     ; r8 = PE regs PA 0x0C001000
  (emit (ppc-lhz 9 #x0E 8))       ; r9 = PE_TOKEN
  (emit (ppc-stw 9 #x10 12))      ; save pe-tok-seen at +0x10
  (emit (ppc-li 9 #x0007))
  (emit (ppc-sth 9 #x0A 8))       ; W1C TOKEN_STATUS, keep enables
  (emit (ppc-lwz 9 #x0C 12))      ; pe-tok-cnt++ at +0x0C
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x0C 12))
  (patch-bc skip-tok *asm-pc*))

;; PE_FINISH (bit 10 = 0x0400)
(emit (ppc-andi-dot 9 10 #x0400))
(let ((skip-fin (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x1000))     ; r8 = PE regs PA 0x0C001000
  (emit (ppc-lhz 9 #x0A 8))       ; r9 = PE_SR
  (emit (ppc-stw 9 #x18 12))      ; save pe-fin-sr-seen at +0x18
  (emit (ppc-li 9 #x000B))
  (emit (ppc-sth 9 #x0A 8))       ; W1C FINISH_STATUS, keep enables
  (emit (ppc-lwz 9 #x14 12))      ; pe-fin-cnt++ at +0x14
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x14 12))
  (patch-bc skip-fin *asm-pc*))

(emit #x4C000064)                 ; rfi

;; ============================================================================
;; Unified Live Broadway PPC32 Guest at VA 0x80004000 (PA 0x00004000)
;; ============================================================================
(setq *asm-pc* #x00010000)
(emit-li32 14 #x80005000)         ; r14 = result buffer VA 0x80005000
(emit-li32 16 #xCC001000)         ; r16 = PE regs VA
(emit-li32 17 #xCC008000)         ; r17 = GX WGP VA
(emit-li32 18 #xCC005000)         ; r18 = DSP regs VA
(emit-li32 19 #xCC003000)         ; r19 = PI regs VA
(emit-li32 20 #xCC002000)         ; r20 = VI regs VA
(emit-li32 21 #xCD000000)         ; r21 = Hollywood IPC/MMIO VA
(emit-li32 22 #x00400000)         ; r22 = IPC req block PA
(emit-li32 23 #x80400000)         ; r23 = IPC req block VA
(emit-li32 26 #xCC006000)         ; r26 = DI regs VA
(emit-li32 27 #xCC006C00)         ; r27 = AI regs VA

;; ----------------------------------------------------------------------------
;; Stage 1: Hardware IRQs (VI_DI0 + PE Token/Finish) + AI/DSP Audio DMA
;; ----------------------------------------------------------------------------
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x34 20))        ; disable VI_DI1
(emit-li32 4 #x10020001)
(emit (ppc-stw 4 #x30 20))        ; VI_DI0: IR_MASK=1, VCT=2, HCT=1
(emit (ppc-li 4 #x0003))
(emit (ppc-sth 4 #x0A 16))        ; PE_SR = TOKEN_EN | FINISH_EN
(emit (ppc-li 4 #x0700))
(emit (ppc-stw 4 #x00 19))        ; W1C PI_INTSR VI | PE_TOKEN | PE_FINISH
(emit (ppc-stw 4 #x04 19))        ; PI_INTMR = VI | PE_TOKEN | PE_FINISH
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))       ; MSR.EE = 1
(emit (ppc-mtmsr 4))
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x00 14))        ; vi-armed = 1

(let ((wait-vi *asm-pc*))
  (emit (ppc-lwz 4 #x04 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-vi))

;; BP #x48 (TOKEN_INT #xBEEF)
(emit (ppc-li 4 #x61))
(emit (ppc-stb 4 #x00 17))
(emit-li32 4 #x4800BEEF)
(emit (ppc-stw 4 #x00 17))
(let ((wait-tok *asm-pc*))
  (emit (ppc-lwz 4 #x0C 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-tok))

;; BP #x45 (DRAW_DONE / FINISH)
(emit (ppc-li 4 #x61))
(emit (ppc-stb 4 #x00 17))
(emit-li32 4 #x45000002)
(emit (ppc-stw 4 #x00 17))
(let ((wait-fin *asm-pc*))
  (emit (ppc-lwz 4 #x14 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-fin))

(emit (ppc-lhz 4 #x0A 16))
(emit (ppc-stw 4 #x1C 14))        ; pe-sr-final = 0003

;; AI/DSP Audio Interface DMA (2 blocks = 64 bytes from 0x00006000)
(emit-li32 25 #x80006000)
(emit-li32 4 #x12345678)
(emit (ppc-stw 4 #x00 25))
(emit (ppc-stw 4 #x20 25))
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x30 18))        ; DSP_DMA_START_H
(emit (ppc-li 4 #x6000))
(emit (ppc-sth 4 #x32 18))        ; DSP_DMA_START_L
(emit-li32 4 #x00008002)
(emit (ppc-sth 4 #x36 18))        ; DSP_DMA_CONTROL_LENGTH = enable | 2 blocks
(emit (ppc-li 4 #x0023))
(emit (ppc-stw 4 #x00 27))        ; AI_CONTROL = 48 kHz + PSTAT
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x20 14))        ; audio-armed = 1
(let ((wait-audio *asm-pc*))
  (emit (ppc-lwz 4 #x24 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-audio))
(emit (ppc-li 4 #x0002))
(emit (ppc-sth 4 #x36 18))        ; disable audio DMA
(emit (ppc-lhz 4 #x36 18))
(emit (ppc-stw 4 #x28 14))        ; audio-off-ctrl = 0002

;; ----------------------------------------------------------------------------
;; Stage 2: BT HCI + Wiimote ACL/L2CAP + STM + DI + Hollywood MMIO
;; ----------------------------------------------------------------------------
(emit-ipc-open #x00400100 0)
(emit (ppc-addi 24 4 0))          ; r24 = bt-fd

(emit-bt-hci-cmd #x030C0000)      ; HCI_Reset -> 6: 0E0401030C00
(emit (ppc-stw 4 #x2C 14))
(emit (ppc-lwz 4 #x480 23))
(emit (ppc-stw 4 #x30 14))
(emit (ppc-lhz 4 #x484 23))
(emit (ppc-stw 4 #x34 14))

(emit-bt-hci-cmd #x09100000)      ; HCI_Read_BD_ADDR -> 12: 0E0A010910000100001D1900
(emit (ppc-stw 4 #x38 14))
(emit (ppc-lwz 4 #x480 23))
(emit (ppc-stw 4 #x3C 14))
(emit (ppc-lwz 4 #x484 23))
(emit (ppc-stw 4 #x40 14))
(emit (ppc-lwz 4 #x488 23))
(emit (ppc-stw 4 #x44 14))

(emit-li32 4 #x05040000)          ; HCI_Create_Connection
(emit (ppc-stw 4 #x400 23))
(emit-set-vec 0 #x00400400 3)
(emit-ipc-ioctlv 0 1 0 #x00400300)
(emit-bt-intr-pop)                ; Command Status (6B)
(emit-bt-intr-pop)                ; Connection Complete (13B)
(emit (ppc-stw 4 #x48 14))
(emit (ppc-lwz 4 #x480 23))
(emit (ppc-stw 4 #x4C 14))

(emit-bt-blk-out #x004005A0 16)   ; L2CAP HID Control (PSM 0x0011, SCID 0x0080)
(emit-bt-blk-in)
(emit (ppc-stw 4 #x50 14))
(emit (ppc-lwz 4 #x48C 23))
(emit (ppc-stw 4 #x54 14))

(emit-bt-blk-out #x004005C0 16)   ; L2CAP HID Interrupt (PSM 0x0013, SCID 0x0081)
(emit-bt-blk-in)
(emit (ppc-stw 4 #x58 14))
(emit (ppc-lwz 4 #x48C 23))
(emit (ppc-stw 4 #x5C 14))

(emit-bt-blk-in)                  ; Host-injected Wiimote report 0x30 (0x0808)
(emit (ppc-stw 4 #x60 14))
(emit (ppc-lwz 4 #x480 23))
(emit (ppc-stw 4 #x64 14))
(emit (ppc-lwz 4 #x484 23))
(emit (ppc-stw 4 #x68 14))
(emit (ppc-lwz 4 #x488 23))
(emit (ppc-stw 4 #x6C 14))

(emit-ipc-close)
(emit (ppc-stw 4 #x70 14))

;; /dev/stm/immediate
(emit-ipc-open #x00400120 0)
(emit (ppc-addi 24 4 0))
(emit-ipc-ioctl #x3001 0 0 #x00400480 4)
(emit (ppc-lwz 4 #x480 23))
(emit (ppc-stw 4 #x74 14))        ; idle0 = 0
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x400 23))
(emit-ipc-ioctl #x4001 #x00400400 4 #x00400480 4)
(emit-ipc-ioctl #x3001 0 0 #x00400480 4)
(emit (ppc-lwz 4 #x480 23))
(emit (ppc-stw 4 #x78 14))        ; idle1 = 1
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x400 23))
(emit-ipc-ioctl #x5001 #x00400400 4 #x00400480 4)
(emit-ipc-ioctl #x5002 0 0 #x00400480 4)
(emit (ppc-lwz 4 #x480 23))
(emit (ppc-stw 4 #x7C 14))        ; dim = 1
(emit-ipc-close)
(emit (ppc-stw 4 #x80 14))

;; DI & Hollywood MMIO
(emit (ppc-lwz 4 #x00 26))        ; DISR
(emit (ppc-stw 4 #x84 14))
(emit (ppc-lwz 4 #x04 26))        ; DICVR
(emit (ppc-stw 4 #x88 14))
(emit (ppc-lwz 4 #x24 26))        ; DICFG
(emit (ppc-stw 4 #x8C 14))
(emit (ppc-lwz 4 #x064 21))       ; HW_AHBPROT
(emit (ppc-stw 4 #x90 14))
(emit (ppc-lwz 4 #x214 21))       ; HW_VERSION
(emit (ppc-stw 4 #x94 14))

;; ----------------------------------------------------------------------------
;; Stage 3: Crypto (/dev/aes, /dev/sha) + Security (/dev/es) + Storage (/dev/fs, sdio, oh0)
;; ----------------------------------------------------------------------------
(emit-ipc-open #x00400140 0)
(emit (ppc-addi 24 4 0))
(emit-set-vec 0 #x00400640 32)
(emit-set-vec 1 #x00400600 16)
(emit-set-vec 2 #x00400660 32)
(emit-set-vec 3 #x00400620 16)
(emit-ipc-ioctlv #x02 2 2 #x00400300)
(emit (ppc-stw 4 #x98 14))
(emit (ppc-lwz 4 #x660 23))
(emit (ppc-stw 4 #x9C 14))        ; 7649ABAC
(emit (ppc-lwz 4 #x67C 23))
(emit (ppc-stw 4 #xA0 14))        ; 917678B2

(emit-li32 4 #x00010203) (emit (ppc-stw 4 #x620 23))
(emit-li32 4 #x04050607) (emit (ppc-stw 4 #x624 23))
(emit-li32 4 #x08090A0B) (emit (ppc-stw 4 #x628 23))
(emit-li32 4 #x0C0D0E0F) (emit (ppc-stw 4 #x62C 23))
(emit-set-vec 0 #x00400660 32)
(emit-set-vec 1 #x00400600 16)
(emit-set-vec 2 #x00400680 32)
(emit-set-vec 3 #x00400620 16)
(emit-ipc-ioctlv #x03 2 2 #x00400300)
(emit (ppc-stw 4 #xA4 14))
(emit (ppc-lwz 4 #x680 23))
(emit (ppc-stw 4 #xA8 14))        ; 6BC1BEE2
(emit (ppc-lwz 4 #x69C 23))
(emit (ppc-stw 4 #xAC 14))        ; 45AF8E51
(emit-ipc-close)
(emit (ppc-stw 4 #xB0 14))

;; /dev/sha
(emit-ipc-open #x00400160 0)
(emit (ppc-addi 24 4 0))
(emit-set-vec 0 #x00400720 28)
(emit-ipc-ioctlv #x00 0 1 #x00400300)
(emit (ppc-stw 4 #xB4 14))
(emit-set-vec 0 #x00400700 3)
(emit-set-vec 1 #x00400720 28)
(emit-set-vec 2 #x00400740 20)
(emit-ipc-ioctlv #x02 1 2 #x00400300)
(emit (ppc-stw 4 #xB8 14))
(emit (ppc-lwz 4 #x740 23)) (emit (ppc-stw 4 #xBC 14))
(emit (ppc-lwz 4 #x744 23)) (emit (ppc-stw 4 #xC0 14))
(emit (ppc-lwz 4 #x748 23)) (emit (ppc-stw 4 #xC4 14))
(emit (ppc-lwz 4 #x74C 23)) (emit (ppc-stw 4 #xC8 14))
(emit (ppc-lwz 4 #x750 23)) (emit (ppc-stw 4 #xCC 14))
(emit-ipc-close)
(emit (ppc-stw 4 #xD0 14))

;; /dev/es
(emit-ipc-open #x00400180 0)
(emit (ppc-addi 24 4 0))
(emit-set-vec 0 #x00400910 4)
(emit-ipc-ioctlv #x07 0 1 #x00400300)
(emit (ppc-stw 4 #xD4 14))
(emit (ppc-lwz 4 #x910 23)) (emit (ppc-stw 4 #xD8 14))
(emit-set-vec 0 #x00400910 4)
(emit-ipc-ioctlv #x12 0 1 #x00400300)
(emit (ppc-stw 4 #xDC 14))
(emit (ppc-lwz 4 #x910 23)) (emit (ppc-stw 4 #xE0 14))
(emit-set-vec 0 #x00400980 216)
(emit-ipc-ioctlv #x13 0 1 #x00400300)
(emit (ppc-stw 4 #xE4 14))
(emit-ipc-close)
(emit (ppc-stw 4 #xE8 14))

;; /dev/fs
(emit-ipc-open #x004001A0 0)
(emit (ppc-addi 25 4 0))          ; r25 = fs-fd
(emit (ppc-addi 24 4 0))
(emit-ipc-ioctl #x09 #x00400780 76 0 0)
(emit (ppc-stw 4 #xEC 14))
(emit-ipc-open #x004001C0 3)
(emit (ppc-addi 24 4 0))
(emit-li32 4 #xDEADBEEF) (emit (ppc-stw 4 #x880 23))
(emit-li32 4 #x12345678) (emit (ppc-stw 4 #x884 23))
(emit-ipc-write #x00400880 8)
(emit (ppc-stw 4 #xF0 14))
(emit-ipc-close)
(emit (ppc-addi 24 25 0))
(emit-ipc-ioctl #x08 #x00400800 128 0 0)
(emit (ppc-stw 4 #xF4 14))
(emit-ipc-open #x004001E0 1)
(emit (ppc-addi 24 4 0))
(emit-ipc-read #x004008A0 8)
(emit (ppc-stw 4 #xF8 14))
(emit (ppc-lwz 4 #x8A0 23)) (emit (ppc-stw 4 #xFC 14))
(emit (ppc-lwz 4 #x8A4 23)) (emit (ppc-stw 4 #x100 14))
(emit-ipc-close)
(emit (ppc-addi 24 25 0))
(emit-ipc-ioctl #x07 #x004001E0 64 0 0)
(emit (ppc-stw 4 #x104 14))
(emit-ipc-close)
(emit-ipc-open #x004001E0 1)
(emit (ppc-stw 4 #x108 14))       ; ENOENT = FFFFFF96

;; /dev/sdio/slot0
(emit-ipc-open #x00400200 0)
(emit (ppc-addi 24 4 0))
(emit-ipc-ioctl #x0B 0 0 #x00400480 4)
(emit (ppc-stw 4 #x10C 14))
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x110 14))
(emit-ipc-close)
(emit (ppc-stw 4 #x114 14))

;; /dev/usb/oh0
(emit-ipc-open #x00400220 0)
(emit (ppc-addi 24 4 0))
(emit (ppc-li 4 #x0101)) (emit (ppc-stw 4 #x400 23))
(emit-ipc-ioctl #x05 #x00400400 4 0 0)
(emit (ppc-stw 4 #x118 14))
(emit-ipc-ioctl #x01 0 0 #x00400480 4)
(emit (ppc-stw 4 #x11C 14))
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x120 14))
(emit-ipc-close)
(emit (ppc-stw 4 #x124 14))

;; ----------------------------------------------------------------------------
;; Stage 4: Network & Wireless IPC (ncd, kd/time, ssl, wl0)
;; ----------------------------------------------------------------------------
(emit-ipc-open #x00400240 0)
(emit (ppc-addi 24 4 0))
(emit-set-vec 0 #x00400480 4)
(emit-ipc-ioctlv #x01 0 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x128 14))
(emit-set-vec 0 #x00400480 6)
(emit-ipc-ioctlv #x06 0 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x12C 14))
(emit (ppc-lhz 4 #x484 23)) (emit (ppc-stw 4 #x130 14))
(emit-li32 4 #xA1B2C3D4) (emit (ppc-stw 4 #x400 23))
(emit-set-vec 0 #x00400400 16)
(emit-set-vec 1 #x00400480 4)
(emit-ipc-ioctlv #x04 1 1 #x00400300)
(emit (ppc-li 4 0)) (emit (ppc-stw 4 #x480 23))
(emit-set-vec 0 #x00400480 16)
(emit-ipc-ioctlv #x03 0 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x134 14))
(emit-set-vec 0 #x00400480 4)
(emit-ipc-ioctlv #x02 0 1 #x00400300)
(emit (ppc-stw 4 #x138 14))
(emit-ipc-close)
(emit (ppc-stw 4 #x13C 14))

;; /dev/net/kd/time
(emit-ipc-open #x00400260 0)
(emit (ppc-addi 24 4 0))
(emit-ipc-ioctl #x15 0 0 #x00400480 12)
(emit (ppc-stw 4 #x140 14))
(emit (ppc-lwz 4 #x488 23)) (emit (ppc-stw 4 #x144 14))
(emit-ipc-ioctl #x19 0 0 #x00400480 8)
(emit (ppc-lwz 4 #x484 23)) (emit (ppc-stw 4 #x148 14))
(emit-ipc-close)
(emit (ppc-stw 4 #x14C 14))

;; /dev/net/ssl
(emit-ipc-open #x00400280 0)
(emit (ppc-addi 24 4 0))
(emit-set-vec 0 #x00400480 4)
(emit-set-vec 1 #x00400400 4)
(emit (ppc-li 4 0)) (emit (ppc-stw 4 #x400 23))
(emit-ipc-ioctlv #x01 1 1 #x00400300)
(emit (ppc-lwz 4 #x480 23))
(emit (ppc-stw 4 #x150 14))
(emit (ppc-stw 4 #x400 23))
(emit-ipc-ioctlv #x0D 1 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x154 14))
(emit-ipc-ioctlv #x02 1 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x158 14))
(emit-ipc-ioctlv #x06 1 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x15C 14))
(emit-ipc-close)
(emit (ppc-stw 4 #x160 14))

;; /dev/wl0
(emit-ipc-open #x004002A0 0)
(emit (ppc-addi 24 4 0))
(emit-set-vec 0 #x00400480 #x90)
(emit-ipc-ioctlv #x100E 0 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x164 14))
(emit (ppc-lhz 4 #x484 23)) (emit (ppc-stw 4 #x168 14))
(emit (ppc-lhz 4 #x486 23)) (emit (ppc-stw 4 #x16C 14))
(emit (ppc-lhz 4 #x488 23)) (emit (ppc-stw 4 #x170 14))
(emit-set-vec 0 #x00400480 4)
(emit-ipc-ioctlv #x1001 0 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x174 14))
(emit (ppc-li 4 2)) (emit (ppc-stw 4 #x400 23))
(emit-set-vec 0 #x00400400 4)
(emit-ipc-ioctlv #x1005 1 0 #x00400300)
(emit-set-vec 0 #x00400480 4)
(emit-ipc-ioctlv #x1001 0 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x178 14))
(emit (ppc-li 4 6)) (emit (ppc-stw 4 #x400 23))
(emit-set-vec 0 #x00400400 4)
(emit-ipc-ioctlv #x1010 1 0 #x00400300)
(emit-set-vec 0 #x00400480 4)
(emit-ipc-ioctlv #x100F 0 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x17C 14))
(emit-ipc-ioctlv #x100A 0 0 0)
(emit-ipc-ioctlv #x1001 0 1 #x00400300)
(emit (ppc-lwz 4 #x480 23)) (emit (ppc-stw 4 #x180 14))
(emit-ipc-close)
(emit (ppc-stw 4 #x184 14))

;; Completion marker + spin
(emit-li32 4 #xB195D00E)
(emit (ppc-stw 4 #x188 14))
(emit #x48000000)                 ; b 0

;; ============================================================================
;; Step live Broadway PPC32 guest across all 4 stages
;; ============================================================================
(let ((steps 0)
      (vi-adv 0)
      (aud-start 0)
      (aud-ctrl 0)
      (aud-left0 0)
      (aud-left2 0)
      (ai-cnt2 0)
      (aid-int2 0)
      (bt-injected 0))
  (declare (type u32 steps vi-adv aud-start aud-ctrl aud-left0 aud-left2 ai-cnt2 aid-int2 bt-injected))
  (loop while (and (< steps 20000)
                   (/= (gc-read32 #x00005188) #xB195D00E))
        do (when (and (= (gc-read32 #x00005000) 1)
                      (= (gc-read32 #x00005004) 0)
                      (= (logand *pi-cause* +int-vi+) 0)
                      (< vi-adv 4))
             (incf *now* (vi-ticks-per-half-line))
             (run-events)
             (setq vi-adv (+ vi-adv 1)))
           (when (and (= (gc-read32 #x00005020) 1)
                      (= (gc-read32 #x00005024) 0))
             (setq aud-start (logior (ash (gc-read16 #x0C005030) 16) (gc-read16 #x0C005032))
                   aud-ctrl (gc-read16 #x0C005036)
                   aud-left0 (gc-read16 #x0C00503A))
             (incf *now* (aid-block-cycles))
             (run-events)
             (incf *now* (aid-block-cycles))
             (run-events)
             (setq ai-cnt2 (gc-read32 #x0C006C08)
                   aud-left2 (gc-read16 #x0C00503A)
                   aid-int2 (ldb (byte 1 3) (gc-read16 #x0C00500A)))
             (gc-write32 #x00005024 1))
           (when (and (= bt-injected 0) (/= *bt-intr-scid* 0))
             (ios-bt-push-input-report #x0808)
             (setq bt-injected 1))
           (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (format t "irq: vi=~D/~A/~D tok=~A/~D fin=~A/~D sr=~A aud=~A/~A/~D->~D/scnt=~D/aid=~D/off=~A~%"
          vi-adv (hex (gc-read32 #x00005008) 8) (gc-read32 #x00005004)
          (hex (gc-read32 #x00005010) 4) (gc-read32 #x0000500C)
          (hex (gc-read32 #x00005018) 4) (gc-read32 #x00005014)
          (hex (gc-read32 #x0000501C) 4)
          (hex aud-start 8) (hex aud-ctrl 4) aud-left0 aud-left2
          ai-cnt2 aid-int2 (hex (gc-read32 #x00005028) 4))
  (format t "bt: rst=~D/~A~A bda=~D/~A~A~A cc=~D/~A ctrl=~D/~A intr=~D/~A rpt=~D/~A~A~A close=~D~%"
          (gc-read32 #x0000502C) (hex (gc-read32 #x00005030) 8) (hex (gc-read32 #x00005034) 4)
          (gc-read32 #x00005038) (hex (gc-read32 #x0000503C) 8) (hex (gc-read32 #x00005040) 8) (hex (gc-read32 #x00005044) 8)
          (gc-read32 #x00005048) (hex (gc-read32 #x0000504C) 8)
          (gc-read32 #x00005050) (hex (gc-read32 #x00005054) 8)
          (gc-read32 #x00005058) (hex (gc-read32 #x0000505C) 8)
          (gc-read32 #x00005060) (hex (gc-read32 #x00005064) 8) (hex (gc-read32 #x00005068) 8) (hex (gc-read32 #x0000506C) 8)
          (gc-read32 #x00005070))
  (format t "mmio: stm=~D->~D/dim=~D/c=~D di=~A/~A/~A hw=~A/~A~%"
          (gc-read32 #x00005074) (gc-read32 #x00005078) (gc-read32 #x0000507C) (gc-read32 #x00005080)
          (hex (gc-read32 #x00005084) 8) (hex (gc-read32 #x00005088) 8) (hex (gc-read32 #x0000508C) 8)
          (hex (gc-read32 #x00005090) 8) (hex (gc-read32 #x00005094) 8))
  (format t "crypto: aes=~D/~A..~A/dec=~D/~A..~A/c=~D sha=~D/~D/~A~A~A~A~A/c=~D~%"
          (gc-read32 #x00005098) (hex (gc-read32 #x0000509C) 8) (hex (gc-read32 #x000050A0) 8)
          (gc-read32 #x000050A4) (hex (gc-read32 #x000050A8) 8) (hex (gc-read32 #x000050AC) 8)
          (gc-read32 #x000050B0)
          (gc-read32 #x000050B4) (gc-read32 #x000050B8)
          (hex (gc-read32 #x000050BC) 8) (hex (gc-read32 #x000050C0) 8)
          (hex (gc-read32 #x000050C4) 8) (hex (gc-read32 #x000050C8) 8) (hex (gc-read32 #x000050CC) 8)
          (gc-read32 #x000050D0))
  (format t "store: es=~D/~A/~D/~D/~D/~D fs=~D/~D/~D/~D/~A~A/~D/~A sdio=~D/~A/~D oh0=~D/~D/~A/~D~%"
          (gc-read32 #x000050D4) (hex (gc-read32 #x000050D8) 8)
          (gc-read32 #x000050DC) (gc-read32 #x000050E0) (gc-read32 #x000050E4) (gc-read32 #x000050E8)
          (gc-read32 #x000050EC) (gc-read32 #x000050F0) (gc-read32 #x000050F4) (gc-read32 #x000050F8)
          (hex (gc-read32 #x000050FC) 8) (hex (gc-read32 #x00005100) 8)
          (gc-read32 #x00005104) (hex (gc-read32 #x00005108) 8)
          (gc-read32 #x0000510C) (hex (gc-read32 #x00005110) 8) (gc-read32 #x00005114)
          (gc-read32 #x00005118) (gc-read32 #x0000511C) (hex (gc-read32 #x00005120) 8) (gc-read32 #x00005124))
  (format t "net: ncd=~D/~A~A/~A/~D/~D kd=~D/~A/~D/~D ssl=~D/~D/~A/~D/~D wl0=~A~A/~A/~A/~D->~D/ch=~D/s=~D/~D~%"
          (gc-read32 #x00005128) (hex (gc-read32 #x0000512C) 8) (hex (gc-read32 #x00005130) 4)
          (hex (gc-read32 #x00005134) 8) (gc-read32 #x00005138) (gc-read32 #x0000513C)
          (gc-read32 #x00005140) (hex (gc-read32 #x00005144) 8) (gc-read32 #x00005148) (gc-read32 #x0000514C)
          (gc-read32 #x00005150) (gc-read32 #x00005154) (hex (gc-read32 #x00005158) 8)
          (gc-read32 #x0000515C) (gc-read32 #x00005160)
          (hex (gc-read32 #x00005164) 8) (hex (gc-read32 #x00005168) 4)
          (hex (gc-read32 #x0000516C) 4) (hex (gc-read32 #x00005170) 4)
          (gc-read32 #x00005174) (gc-read32 #x00005178) (gc-read32 #x0000517C)
          (gc-read32 #x00005180) (gc-read32 #x00005184))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005188) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch195: done~%"))
