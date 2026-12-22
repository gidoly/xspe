;;;; wii_hle_ppc_net_usb_stm_batch182.lisp - Wii/GC HLE/MLE Batch 182:
;;;;   Live Broadway PPC32 guest execution driving Hollywood IPC (0xCD000000/0xCD000004)
;;;;   with a real-mode 0x500 External Interrupt handler:
;;;;     1) /dev/net/ip/top: IOS_Open, SO_STARTUP (#x0F), SO_SOCKET (#x0E),
;;;;        SO_GETHOSTID (#x14), SO_ICMPCANCEL (#x17), SO_CLOSE (#x03),
;;;;        SO_CLEANUP (#x10), IOS_Close.
;;;;     2) /dev/usb/ven & /dev/usb/hid: IOS_Open, USBV5_GETVERSION (#x00 -> 00050001),
;;;;        IOS_Close.
;;;;     3) /dev/stm/eventhook: IOS_Open, async IOCTL #x1000 with eh-out buffer,
;;;;        live 0x500 Hollywood IPC IRQ fired via (ios-stm-fire-event +stm-event-reset+),
;;;;        guest verifies eh-out = 00020000, captures HW_IPC_ARMMSG (0x0D000008),
;;;;        increments ipc-irq-cnt, closes ehfd, writes done marker B182D00E.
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
(defun ppc-andis-dot (ra rs imm)
  (logior (ash 29 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-cmpw (ra rb)
  (logior #x7C000000 (ash (logand ra 31) 16) (ash (logand rb 31) 11)))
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

;; Helper: emit synchronous Hollywood IPC submit of req-pa in r22, result loaded into r4
(defun emit-ipc-call ()
  (emit (ppc-stw 22 #x00 21))  ; HW_IPC_PPCMSG = PA 0x00400000
  (emit (ppc-li 4 #x01))       ; X1 = submit request
  (emit (ppc-stw 4 #x04 21))   ; HW_IPC_PPCCTRL = X1
  (emit (ppc-lwz 4 #x04 23))   ; read reply result at VA 0x80400004
  (emit (ppc-li 5 #x06))       ; W1C Y2 (bit 1) | Y1 (bit 2)
  (emit (ppc-stw 5 #x04 21)))  ; HW_IPC_PPCCTRL = Y2 | Y1

(defun write-cstr (pa s)
  (let ((n (length s)))
    (dotimes (i n)
      (gc-write8 (+ pa i) (char-code (char s i))))
    (gc-write8 (+ pa n) 0))
  nil)

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80004000)
(dol-boot)

;; Zero result buffer (0x5000..0x50FF) and IPC workspace (0x400000..0x4007FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 512)
  (gc-write32 (+ #x00400000 (ash i 2)) 0))

;; Write device path strings in IPC workspace
(write-cstr #x00400100 "/dev/net/ip/top")
(write-cstr #x00400120 "/dev/usb/ven")
(write-cstr #x00400140 "/dev/usb/hid")
(write-cstr #x00400160 "/dev/stm/eventhook")

;; Install real-mode 0x500 External Interrupt handler (uses r8..r12, disjoint from main r14..r26)
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))        ; r12 = result buffer PA 0x00005000
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))     ; r11 = PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))       ; r10 = PI_INTSR

;; Check HOLLYWOOD (bit 14 = 0x4000) -> HW_PPCIRQFLAG.IPC (bit 30 = 0x40000000)
(emit (ppc-andi-dot 9 10 #x4000))
(let ((skip-hw (emit-beq)))
  (emit (ppc-lis 8 #x0D80))
  (emit (ppc-lwz 9 #x30 8))       ; r9 = HW_PPCIRQFLAG (0x0D800030)
  (emit (ppc-andis-dot 9 9 #x4000))
  (let ((skip-ipc (emit-beq)))
    (emit (ppc-lis 9 #x0D00))
    (emit (ppc-lwz 8 #x08 9))     ; r8 = HW_IPC_ARMMSG (0x0D000008)
    (emit (ppc-stw 8 #x54 12))    ; save ipc-armmsg at +0x54
    (emit (ppc-li 8 #x16))        ; W1C Y2|Y1 (0x06), keep IY1 (0x10)
    (emit (ppc-stw 8 #x04 9))     ; write HW_IPC_PPCCTRL (0x0D000004)
    (emit (ppc-lis 8 #x0D80))
    (emit (ppc-lis 9 #x4000))
    (emit (ppc-stw 9 #x30 8))     ; W1C HW_PPCIRQFLAG.IPC
    (emit (ppc-lwz 9 #x58 12))    ; ipc-irq-cnt++ at +0x58
    (emit (ppc-addi 9 9 1))
    (emit (ppc-stw 9 #x58 12))
    (patch-bc skip-ipc *asm-pc*))
  (patch-bc skip-hw *asm-pc*))

(emit #x4C000064)                 ; rfi

;; Assemble live Broadway PPC32 guest program at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit-li32 14 #x80005000)         ; r14 = result buffer VA 0x80005000
(emit-li32 19 #xCC003000)         ; r19 = PI regs VA 0xCC003000
(emit-li32 20 #xCD800000)         ; r20 = Hollywood IRQ regs VA 0xCD800000
(emit-li32 21 #xCD000000)         ; r21 = Hollywood IPC regs VA 0xCD000000
(emit-li32 22 #x00400000)         ; r22 = IPC req block PA 0x00400000
(emit-li32 23 #x80400000)         ; r23 = IPC req block VA 0x80400000

;; ============================================================================
;; Part 1: Live PPC32 /dev/net/ip/top (offline socket stack)
;; ============================================================================

;; 1a. IOS_Open("/dev/net/ip/top", 0) -> r24 = net-fd
(emit (ppc-li 4 1))               ; cmd = IOS_Open
(emit (ppc-stw 4 #x00 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x08 23))
(emit-li32 4 #x00400100)
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit-ipc-call)
(emit (ppc-addi 24 4 0))          ; r24 = net-fd

;; 1b. SO_STARTUP (#x0F)
(emit (ppc-li 4 6))               ; cmd = IOS_Ioctl
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x0F))            ; SO_STARTUP
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit (ppc-stw 4 #x18 23))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x00 14))        ; save startup rc at +0x00

;; 1c. SO_SOCKET (#x0E, in=0x00400200 len=12: AF_INET=2, SOCK_STREAM=1, proto=0)
(emit (ppc-li 4 2))     (emit (ppc-stw 4 #x200 23))
(emit (ppc-li 4 1))     (emit (ppc-stw 4 #x204 23))
(emit (ppc-li 4 0))     (emit (ppc-stw 4 #x208 23))
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x0E))            ; SO_SOCKET
(emit (ppc-stw 4 #x0C 23))
(emit-li32 4 #x00400200)
(emit (ppc-stw 4 #x10 23))
(emit (ppc-li 4 12))
(emit (ppc-stw 4 #x14 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x18 23))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-addi 25 4 0))          ; r25 = so-fd
(emit (ppc-stw 4 #x04 14))        ; save so-fd at +0x04

;; 1d. SO_GETHOSTID (#x14, out=0x00400220 len=4)
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x14))            ; SO_GETHOSTID
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit-li32 4 #x00400220)
(emit (ppc-stw 4 #x18 23))
(emit (ppc-li 4 4))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x08 14))        ; save gethostid rc at +0x08
(emit (ppc-lwz 4 #x220 23))
(emit (ppc-stw 4 #x0C 14))        ; save hostid at +0x0C

;; 1e. SO_ICMPCANCEL (#x17)
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x17))            ; SO_ICMPCANCEL
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit (ppc-stw 4 #x18 23))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x10 14))        ; save icmpcancel rc at +0x10

;; 1f. SO_CLOSE (#x03, in=0x00400200 len=4: so-fd)
(emit (ppc-stw 25 #x200 23))
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x03))            ; SO_CLOSE
(emit (ppc-stw 4 #x0C 23))
(emit-li32 4 #x00400200)
(emit (ppc-stw 4 #x10 23))
(emit (ppc-li 4 4))
(emit (ppc-stw 4 #x14 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x18 23))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x14 14))        ; save so-close rc at +0x14

;; 1g. SO_CLEANUP (#x10)
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x10))            ; SO_CLEANUP
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit (ppc-stw 4 #x18 23))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x18 14))        ; save cleanup rc at +0x18

;; 1h. IOS_Close(net-fd)
(emit (ppc-li 4 2))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x1C 14))        ; save net close rc at +0x1C

;; ============================================================================
;; Part 2: Live PPC32 /dev/usb/ven & /dev/usb/hid (USBv5 GETVERSION)
;; ============================================================================

;; 2a. IOS_Open("/dev/usb/ven", 0) -> r24 = ven-fd
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x08 23))
(emit-li32 4 #x00400120)
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit-ipc-call)
(emit (ppc-addi 24 4 0))

;; 2b. USBV5_GETVERSION (#x00, out=0x00400300 len=4)
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x300 23))
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x00))            ; USBV5_GETVERSION
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit-li32 4 #x00400300)
(emit (ppc-stw 4 #x18 23))
(emit (ppc-li 4 4))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x20 14))        ; save ven-ver rc at +0x20
(emit (ppc-lwz 4 #x300 23))
(emit (ppc-stw 4 #x24 14))        ; save ven-ver at +0x24

;; 2c. IOS_Close(ven-fd)
(emit (ppc-li 4 2))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x28 14))        ; save ven close rc at +0x28

;; 2d. IOS_Open("/dev/usb/hid", 0) -> r24 = hid-fd
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x08 23))
(emit-li32 4 #x00400140)
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit-ipc-call)
(emit (ppc-addi 24 4 0))

;; 2e. USBV5_GETVERSION (#x00, out=0x00400300 len=4)
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x300 23))
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x00))            ; USBV5_GETVERSION
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit-li32 4 #x00400300)
(emit (ppc-stw 4 #x18 23))
(emit (ppc-li 4 4))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x2C 14))        ; save hid-ver rc at +0x2C
(emit (ppc-lwz 4 #x300 23))
(emit (ppc-stw 4 #x30 14))        ; save hid-ver at +0x30

;; 2f. IOS_Close(hid-fd)
(emit (ppc-li 4 2))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x34 14))        ; save hid close rc at +0x34

;; ============================================================================
;; Part 3: Live PPC32 /dev/stm/eventhook Async Reset Event via 0x500 IRQ
;; ============================================================================

;; 3a. IOS_Open("/dev/stm/eventhook", 0) -> r24 = eh-fd
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x08 23))
(emit-li32 4 #x00400160)
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit-ipc-call)
(emit (ppc-addi 24 4 0))

;; 3b. Register async IOCTL #x1000 with eh-out at PA 0x00400600 (len=4)
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x600 23))
(emit (ppc-li 4 6))               ; cmd = IOS_Ioctl
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x1000))          ; register eventhook
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit-li32 4 #x00400600)
(emit (ppc-stw 4 #x18 23))
(emit (ppc-li 4 4))
(emit (ppc-stw 4 #x1C 23))
(emit (ppc-stw 22 #x00 21))       ; HW_IPC_PPCMSG = req_pa
(emit (ppc-li 4 #x01))            ; X1 = submit async request (+ipc-pending+)
(emit (ppc-stw 4 #x04 21))        ; HW_IPC_PPCCTRL = X1
(emit (ppc-li 4 #x06))            ; clear Y2|Y1 so Y1=0 when async reply fires
(emit (ppc-stw 4 #x04 21))

;; 3c. Arm Hollywood IPC 0x500 IRQ and MSR.EE=1, then signal arm-eh-flag = 1
(emit (ppc-lis 4 #x4000))
(emit (ppc-stw 4 #x34 20))        ; HW_PPCIRQMASK = +hw-irq-ipc+ (#x40000000)
(emit (ppc-li 4 #x4000))
(emit (ppc-stw 4 #x04 19))        ; PI_INTMR = HOLLYWOOD (bit 14)
(emit (ppc-li 4 #x10))
(emit (ppc-stw 4 #x04 21))        ; HW_IPC_PPCCTRL = IY1 (#x10)
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))       ; MSR.EE = 1
(emit (ppc-mtmsr 4))
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x50 14))        ; arm-eh-flag = 1 at result+0x50

;; 3d. Wait for eh-out == +stm-event-reset+ (#x00020000)
(emit (ppc-lis 26 #x0002))        ; r26 = #x00020000
(let ((wait-loop *asm-pc*))
  (emit (ppc-lwz 4 #x600 23))
  (emit (ppc-cmpw 4 26))
  (emit-bne-to wait-loop))
(emit (ppc-stw 4 #x48 14))        ; save eh-out at result+0x48

;; 3e. IOS_Close(eh-fd)
(emit (ppc-li 4 2))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x4C 14))        ; save eh close rc at result+0x4C

;; Completion marker + spin
(emit-li32 4 #xB182D00E)
(emit (ppc-stw 4 #x60 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 with take-interrupt + run-events; fire STM reset event once armed
(let ((steps 0)
      (fired 0)
      (fire-rc 0))
  (declare (type u32 steps fired fire-rc))
  (loop while (and (< steps 2000)
                   (/= (gc-read32 #x00005060) #xB182D00E))
        do (when (and (= fired 0)
                      (= (gc-read32 #x00005050) 1))
             (setq fire-rc (ios-stm-fire-event +stm-event-reset+))
             (setq fired 1))
           (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (format t "net: startup=~D sock=~D hostid=~D/~A icmp=~D sclose=~D cleanup=~D close=~D~%"
          (gc-read32 #x00005000)
          (gc-read32 #x00005004)
          (gc-read32 #x00005008)
          (hex (gc-read32 #x0000500C) 8)
          (gc-read32 #x00005010)
          (gc-read32 #x00005014)
          (gc-read32 #x00005018)
          (gc-read32 #x0000501C))
  (format t "usb: ven=~D/~A/~D hid=~D/~A/~D~%"
          (gc-read32 #x00005020)
          (hex (gc-read32 #x00005024) 8)
          (gc-read32 #x00005028)
          (gc-read32 #x0000502C)
          (hex (gc-read32 #x00005030) 8)
          (gc-read32 #x00005034))
  (format t "stm: fire=~D eh=~A armmsg=~A irq=~D close=~D~%"
          fire-rc
          (hex (gc-read32 #x00005048) 8)
          (hex (gc-read32 #x00005054) 8)
          (gc-read32 #x00005058)
          (gc-read32 #x0000504C))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005060) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch182: done~%"))
