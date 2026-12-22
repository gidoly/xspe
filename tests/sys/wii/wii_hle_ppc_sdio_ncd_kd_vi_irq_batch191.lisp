;;;; wii_hle_ppc_sdio_ncd_kd_vi_irq_batch191.lisp - Wii/GC HLE/MLE Batch 191:
;;;;   Live Broadway PPC32 guest execution driving Hollywood IPC (0xCD000000/0xCD000004)
;;;;   and VI Display Interrupt (0xCC002000 + PI_INTMR bit 8) with a real-mode 0x500 handler:
;;;;     1) /dev/sdio/slot0: IOS_Open, RESETCARD (#x04), GETSTATUS (#x0B -> 00000002),
;;;;        SETCLK (#x06), SETBUSWIDTH (#x09), WRITEHCREG/READHCREG (#x01/#x02),
;;;;        PRESENT_STATE (+0x24 bit 16 = 0), CLOCK_CONTROL (+0x2C bit 1 = 1),
;;;;        IOCTL/IOCTLV SENDCMD (#x07 -> FFFFFFFE no card), IOS_Close.
;;;;     2) /dev/net/ncd/manage: IOS_Open, LOCK (#x01 -> 1), GET_WIRELESS_MAC (#x06 -> 00:17:AB:00:00:02),
;;;;        WRITE_CONFIG (#x04) / READ_CONFIG (#x03) round-trip, GET_LINK_STATUS (#x05 -> 0),
;;;;        UNLOCK (#x02 -> 0), IOS_Close.
;;;;     3) /dev/net/kd/request & /dev/net/kd/time: SUSPEND_SCHEDULER (#x01), GET_SCHEDULER_STAT (#x11),
;;;;        EXEC_RESUME_SCHEDULER (#x03), GET_UTC_TIME (#x15 -> 20000000), GET_TIME_ENABLED (#x19 -> 1).
;;;;     4) /dev/usb/oh0: GETDEVLIST (#x00 -> 0), SETRHPORTSTATUS (#x05 -> 00000101),
;;;;        GETRHPORTSTATUS (#x01 -> 00000101), IOS_Close.
;;;;     5) VI Display Interrupt: disable DI1, arm DI0 (VCT=2, HCT=1, IR_MASK=1), enable PI_INTMR.VI
;;;;        (bit 8), advance VI half-lines, verify real-mode 0x500 handler observes DI0=90020001,
;;;;        clears IR_INT, increments vi-irq-cnt, writes done marker B191D00E.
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

;; Helper: emit synchronous Hollywood IPC submit of req-pa in r22, result loaded into r4
(defun emit-ipc-call ()
  (emit (ppc-stw 22 #x00 21))  ; HW_IPC_PPCMSG = PA 0x00400000
  (emit (ppc-li 4 #x01))       ; X1 = submit request
  (emit (ppc-stw 4 #x04 21))   ; HW_IPC_PPCCTRL = X1
  (emit (ppc-lwz 4 #x04 23))   ; read reply result at VA 0x80400004
  (emit (ppc-li 5 #x06))       ; W1C Y2 (bit 1) | Y1 (bit 2)
  (emit (ppc-stw 5 #x04 21)))  ; HW_IPC_PPCCTRL = Y2 | Y1

;; Helper: emit IOS_Open(path-pa, 0) -> result in r4
(defun emit-ipc-open (path-pa)
  (emit (ppc-li 4 1))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x08 23))
  (emit-li32 4 path-pa)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call))

;; Helper: emit IOS_Close(fd in r24) -> result in r4
(defun emit-ipc-close ()
  (emit (ppc-li 4 2))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit-ipc-call))

;; Helper: emit IOS_Ioctl(fd in r24, ioctl, in-pa, in-len, out-pa, out-len) -> result in r4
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

;; Helper: emit IOS_Ioctlv(fd in r24, ioctl, in-cnt, out-cnt, vec-pa) -> result in r4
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
(write-cstr #x00400100 "/dev/sdio/slot0")
(write-cstr #x00400120 "/dev/net/ncd/manage")
(write-cstr #x00400140 "/dev/net/kd/request")
(write-cstr #x00400160 "/dev/net/kd/time")
(write-cstr #x00400180 "/dev/usb/oh0")

;; Install real-mode 0x500 External Interrupt handler (uses r8..r12, disjoint from main r14..r26)
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))        ; r12 = result buffer PA 0x00005000
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))     ; r11 = PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))       ; r10 = PI_INTSR

;; Check VI (bit 8 = 0x0100)
(emit (ppc-andi-dot 9 10 #x0100))
(let ((skip-vi (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x2000))     ; r8 = VI regs PA 0x0C002000
  (emit (ppc-lwz 9 #x30 8))       ; r9 = VI_DI0 (0x0C002030)
  (emit (ppc-stw 9 #x74 12))      ; save vi-di0-seen at +0x74
  (emit (ppc-lis 9 #x1002))
  (emit (ppc-ori 9 9 #x0001))     ; clear IR_INT (bit 31), keep IR_MASK (bit 28) | VCT=2 | HCT=1
  (emit (ppc-stw 9 #x30 8))       ; acknowledge VI_DI0
  (emit (ppc-lwz 9 #x78 12))      ; vi-irq-cnt++ at +0x78
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x78 12))
  (patch-bc skip-vi *asm-pc*))

(emit #x4C000064)                 ; rfi

;; Assemble live Broadway PPC32 guest program at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit-li32 14 #x80005000)         ; r14 = result buffer VA 0x80005000
(emit-li32 19 #xCC003000)         ; r19 = PI regs VA 0xCC003000
(emit-li32 20 #xCC002000)         ; r20 = VI regs VA 0xCC002000
(emit-li32 21 #xCD000000)         ; r21 = Hollywood IPC regs VA 0xCD000000
(emit-li32 22 #x00400000)         ; r22 = IPC req block PA 0x00400000
(emit-li32 23 #x80400000)         ; r23 = IPC req block VA 0x80400000

;; ============================================================================
;; Part 1: Live PPC32 /dev/sdio/slot0 (no card inserted contract in ios_sdio.lisp)
;; ============================================================================
(emit-ipc-open #x00400100)
(emit (ppc-addi 24 4 0))          ; r24 = sd-fd

;; 1a. IOCTL_SDIO_RESETCARD (#x04)
(emit-ipc-ioctl #x04 0 0 #x00400240 4)
(emit (ppc-stw 4 #x00 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x04 14))

;; 1b. IOCTL_SDIO_GETSTATUS (#x0B -> 00000002 no card)
(emit-ipc-ioctl #x0B 0 0 #x00400240 4)
(emit (ppc-stw 4 #x08 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x0C 14))

;; 1c. IOCTL_SDIO_SETCLK (#x06, clk=1) & IOCTL_SDIO_SETBUSWIDTH (#x09, width=4)
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x200 23))
(emit-ipc-ioctl #x06 #x00400200 4 0 0)
(emit (ppc-stw 4 #x10 14))
(emit (ppc-li 4 4))
(emit (ppc-stw 4 #x200 23))
(emit-ipc-ioctl #x09 #x00400200 4 0 0)
(emit (ppc-stw 4 #x14 14))

;; 1d. IOCTL_SDIO_WRITEHCREG (#x01) & READHCREG (#x02) on reg #x28, width 1, val #xA5
(emit (ppc-li 4 #x28))  (emit (ppc-stw 4 #x200 23))
(emit (ppc-li 4 0))     (emit (ppc-stw 4 #x204 23))
(emit (ppc-stw 4 #x208 23))
(emit (ppc-li 4 1))     (emit (ppc-stw 4 #x20C 23))
(emit (ppc-li 4 #xA5))  (emit (ppc-stw 4 #x210 23))
(emit (ppc-li 4 0))     (emit (ppc-stw 4 #x214 23))
(emit-ipc-ioctl #x01 #x00400200 24 0 0)
(emit (ppc-stw 4 #x18 14))
(emit (ppc-li 4 0))     (emit (ppc-stw 4 #x210 23))
(emit-ipc-ioctl #x02 #x00400200 24 #x00400240 4)
(emit (ppc-stw 4 #x1C 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x20 14))

;; 1e. PRESENT_STATE (+0x24, width 4 -> bit 16 = 0) & CLOCK_CONTROL (+0x2C, width 2 -> bit 1 = 1)
(emit (ppc-li 4 #x24))  (emit (ppc-stw 4 #x200 23))
(emit (ppc-li 4 4))     (emit (ppc-stw 4 #x20C 23))
(emit-ipc-ioctl #x02 #x00400200 24 #x00400240 4)
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x24 14))
(emit (ppc-li 4 #x2C))  (emit (ppc-stw 4 #x200 23))
(emit (ppc-li 4 2))     (emit (ppc-stw 4 #x20C 23))
(emit-ipc-ioctl #x02 #x00400200 24 #x00400240 4)
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x28 14))

;; 1f. IOCTL_SDIO_SENDCMD (#x07) & IOCTLV_SDIO_SENDCMD (#x07) -> FFFFFFFE (no card)
(emit-ipc-ioctl #x07 0 0 0 0)
(emit (ppc-stw 4 #x2C 14))
(emit-ipc-ioctlv #x07 0 0 0)
(emit (ppc-stw 4 #x30 14))

(emit-ipc-close)
(emit (ppc-stw 4 #x34 14))

;; ============================================================================
;; Part 2: Live PPC32 /dev/net/ncd/manage
;; ============================================================================
(emit-ipc-open #x00400120)
(emit (ppc-addi 24 4 0))          ; r24 = ncd-fd

;; 2a. NCD_LOCK_WIRELESS_DRIVER (#x01)
(emit-li32 4 #x00400240) (emit (ppc-stw 4 #x300 23))
(emit (ppc-li 4 4))       (emit (ppc-stw 4 #x304 23))
(emit-ipc-ioctlv #x01 0 1 #x00400300)
(emit (ppc-stw 4 #x38 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x3C 14))

;; 2b. NCD_GET_WIRELESS_MAC_ADDRESS (#x06 -> 00:17:AB:00:00:02)
(emit (ppc-li 4 6))       (emit (ppc-stw 4 #x304 23))
(emit-ipc-ioctlv #x06 0 1 #x00400300)
(emit (ppc-stw 4 #x40 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x44 14))
(emit (ppc-lhz 4 #x244 23))
(emit (ppc-stw 4 #x48 14))

;; 2c. NCD_WRITE_CONFIG (#x04) & NCD_READ_CONFIG (#x03) round-trip
(emit-li32 4 #xA1B2C3D4) (emit (ppc-stw 4 #x200 23))
(emit-li32 4 #x00400200) (emit (ppc-stw 4 #x300 23))
(emit (ppc-li 4 16))      (emit (ppc-stw 4 #x304 23))
(emit-li32 4 #x00400240) (emit (ppc-stw 4 #x308 23))
(emit (ppc-li 4 4))       (emit (ppc-stw 4 #x30C 23))
(emit-ipc-ioctlv #x04 1 1 #x00400300)
(emit (ppc-stw 4 #x4C 14))

(emit (ppc-li 4 0))       (emit (ppc-stw 4 #x240 23))
(emit-li32 4 #x00400240) (emit (ppc-stw 4 #x300 23))
(emit (ppc-li 4 16))      (emit (ppc-stw 4 #x304 23))
(emit-ipc-ioctlv #x03 0 1 #x00400300)
(emit (ppc-stw 4 #x50 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x54 14))

;; 2d. NCD_GET_LINK_STATUS (#x05 -> 0 offline)
(emit (ppc-li 4 4))       (emit (ppc-stw 4 #x304 23))
(emit-ipc-ioctlv #x05 0 1 #x00400300)
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x58 14))

;; 2e. NCD_UNLOCK_WIRELESS_DRIVER (#x02)
(emit-ipc-ioctlv #x02 0 1 #x00400300)
(emit (ppc-stw 4 #x5C 14))

(emit-ipc-close)
(emit (ppc-stw 4 #x60 14))

;; ============================================================================
;; Part 3: Live PPC32 /dev/net/kd/request & /dev/net/kd/time
;; ============================================================================
(emit-ipc-open #x00400140)
(emit (ppc-addi 24 4 0))          ; r24 = kd-fd

(emit-ipc-ioctl #x01 0 0 #x00400240 4) ; NWC24_SUSPEND_SCHEDULER
(emit (ppc-stw 4 #x64 14))
(emit-ipc-ioctl #x11 0 0 #x00400240 4) ; NWC24_GET_SCHEDULER_STAT -> 1
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x68 14))
(emit-ipc-ioctl #x03 0 0 #x00400240 4) ; NWC24_EXEC_RESUME_SCHEDULER
(emit (ppc-stw 4 #x6C 14))
(emit-ipc-ioctl #x11 0 0 #x00400240 4) ; NWC24_GET_SCHEDULER_STAT -> 0
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x70 14))
(emit-ipc-close)
(emit (ppc-stw 4 #x7C 14))

(emit-ipc-open #x00400160)
(emit (ppc-addi 24 4 0))          ; r24 = kd-time-fd

(emit-ipc-ioctl #x15 0 0 #x00400240 12) ; KD_GET_UTC_TIME -> 0, 0, 20000000
(emit (ppc-stw 4 #x80 14))
(emit (ppc-lwz 4 #x248 23))
(emit (ppc-stw 4 #x84 14))
(emit-ipc-ioctl #x19 0 0 #x00400240 8)  ; KD_GET_TIME_ENABLED -> 0, 1
(emit (ppc-stw 4 #x88 14))
(emit (ppc-lwz 4 #x244 23))
(emit (ppc-stw 4 #x8C 14))
(emit-ipc-close)
(emit (ppc-stw 4 #x90 14))

;; ============================================================================
;; Part 4: Live PPC32 /dev/usb/oh0
;; ============================================================================
(emit-ipc-open #x00400180)
(emit (ppc-addi 24 4 0))          ; r24 = oh0-fd

(emit-ipc-ioctl #x00 0 0 #x00400240 4) ; USBV0_GETDEVLIST -> 0
(emit (ppc-stw 4 #x94 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x98 14))
(emit (ppc-li 4 #x0101))
(emit (ppc-stw 4 #x200 23))
(emit-ipc-ioctl #x05 #x00400200 4 0 0) ; USBV0_SETRHPORTSTATUS
(emit (ppc-stw 4 #x9C 14))
(emit-ipc-ioctl #x01 0 0 #x00400240 4) ; USBV0_GETRHPORTSTATUS
(emit (ppc-stw 4 #xA0 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #xA4 14))
(emit-ipc-close)
(emit (ppc-stw 4 #xA8 14))

;; ============================================================================
;; Part 5: Live PPC32 VI Display Interrupt (0xCC002000 + PI_INTMR bit 8)
;; ============================================================================
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x34 20))        ; disable VI_DI1 (reset default VCT=1, HCT=1)
(emit-li32 4 #x10020001)
(emit (ppc-stw 4 #x30 20))        ; VI_DI0: IR_MASK=1, VCT=2, HCT=1
(emit (ppc-li 4 #x0100))
(emit (ppc-stw 4 #x00 19))        ; W1C PI_INTSR.VI
(emit (ppc-stw 4 #x04 19))        ; PI_INTMR = VI (bit 8)
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))       ; MSR.EE = 1
(emit (ppc-mtmsr 4))
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #xAC 14))        ; vi-armed = 1 at result+0xAC

;; Wait for real-mode 0x500 handler to increment vi-irq-cnt at result+0x78
(let ((wait-loop *asm-pc*))
  (emit (ppc-lwz 4 #x78 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-loop))

;; Completion marker + spin
(emit-li32 4 #xB191D00E)
(emit (ppc-stw 4 #xB0 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 with take-interrupt + run-events; advance VI half-lines once armed
(let ((steps 0)
      (vi-adv 0))
  (declare (type u32 steps vi-adv))
  (loop while (and (< steps 4000)
                   (/= (gc-read32 #x000050B0) #xB191D00E))
        do (when (and (= (gc-read32 #x000050AC) 1)
                      (= (gc-read32 #x00005078) 0)
                      (= (logand *pi-cause* +int-vi+) 0)
                      (< vi-adv 4))
             (incf *now* (vi-ticks-per-half-line))
             (run-events)
             (setq vi-adv (+ vi-adv 1)))
           (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (format t "sdio: rst=~D/~D st=~D/~A clk=~D bw=~D hc=~D/~D/~A ps=~A cc=~A cmd=~A/~A close=~D~%"
          (gc-read32 #x00005000)
          (gc-read32 #x00005004)
          (gc-read32 #x00005008)
          (hex (gc-read32 #x0000500C) 8)
          (gc-read32 #x00005010)
          (gc-read32 #x00005014)
          (gc-read32 #x00005018)
          (gc-read32 #x0000501C)
          (hex (gc-read32 #x00005020) 2)
          (hex (gc-read32 #x00005024) 8)
          (hex (gc-read32 #x00005028) 4)
          (hex (gc-read32 #x0000502C) 8)
          (hex (gc-read32 #x00005030) 8)
          (gc-read32 #x00005034))
  (format t "ncd: lock=~D/~D mac=~D/~A~A cfg=~D/~D/~A link=~D unlock=~D close=~D~%"
          (gc-read32 #x00005038)
          (gc-read32 #x0000503C)
          (gc-read32 #x00005040)
          (hex (gc-read32 #x00005044) 8)
          (hex (gc-read32 #x00005048) 4)
          (gc-read32 #x0000504C)
          (gc-read32 #x00005050)
          (hex (gc-read32 #x00005054) 8)
          (gc-read32 #x00005058)
          (gc-read32 #x0000505C)
          (gc-read32 #x00005060))
  (format t "kd: susp=~D/~D res=~D/~D close=~D utc=~D/~A en=~D/~D tclose=~D~%"
          (gc-read32 #x00005064)
          (gc-read32 #x00005068)
          (gc-read32 #x0000506C)
          (gc-read32 #x00005070)
          (gc-read32 #x0000507C)
          (gc-read32 #x00005080)
          (hex (gc-read32 #x00005084) 8)
          (gc-read32 #x00005088)
          (gc-read32 #x0000508C)
          (gc-read32 #x00005090))
  (format t "oh0: list=~D/~D setrh=~D getrh=~D/~A close=~D~%"
          (gc-read32 #x00005094)
          (gc-read32 #x00005098)
          (gc-read32 #x0000509C)
          (gc-read32 #x000050A0)
          (hex (gc-read32 #x000050A4) 8)
          (gc-read32 #x000050A8))
  (format t "vi: adv=~D di0=~A irq=~D~%"
          vi-adv
          (hex (gc-read32 #x00005074) 8)
          (gc-read32 #x00005078))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x000050B0) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch191: done~%"))
