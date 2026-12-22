;;;; wii_hle_ppc_pe_irq_audio_ssl_batch194.lisp - Wii/GC HLE/MLE Batch 194:
;;;;   Live Broadway PPC32 guest execution driving:
;;;;     1) PE Token (BP #x47/#x48) & Finish (BP #x45) 0x500 IRQs (PE_SR 0xCC00100A,
;;;;        PE_TOKEN 0xCC00100E, PI_INTMR bits 9 & 10 = 0x0600, WGP 0xCC008000) with
;;;;        a real-mode 0x500 External Exception handler returning via rfi.
;;;;     2) AI + DSP Audio Interface DMA (0xCC005030..0xCC00503A & 0xCC006C00):
;;;;        32-byte aligned PCM16 stereo buffer in MEM1 (0x00006000), 2-block DMA at
;;;;        48 kHz (121500 cycles/block on Wii 729 MHz), verifying AI_SAMPLE_COUNTER
;;;;        (8/16), DSP_DMA_BYTES_LEFT (2/1/2), DSPCR.AIDINT (1), and clean disable.
;;;;     3) /dev/net/ssl & /dev/wl0 (alias of /dev/net/wd/command) via Hollywood IPC:
;;;;        SSL_NEW, SETBUILTINROOTCA, CONNECT (offline), DISABLEVERIFYOPTIONFORDEBUG,
;;;;        SHUTDOWN (twice), close; WD_GetInfo, GetMode, SetConfig, SetChannel,
;;;;        GetChannel, GetLinkLevel, GetRadioLevel, Stop, close.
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

;; Zero result buffer (0x5000..0x50FF), PCM16 buffer (0x6000..0x603F), IPC workspace (0x400000..0x4007FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16)
  (gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 512)
  (gc-write32 (+ #x00400000 (ash i 2)) 0))

;; Write device path strings in IPC workspace
(write-cstr #x00400100 "/dev/net/ssl")
(write-cstr #x00400120 "/dev/wl0")

;; Install real-mode 0x500 External Interrupt handler (uses r8..r12, disjoint from main r14..r26)
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))        ; r12 = result buffer PA 0x00005000
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))     ; r11 = PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))       ; r10 = PI_INTSR
(emit (ppc-lis 8 #x0C00))
(emit (ppc-ori 8 8 #x1000))       ; r8 = PE regs PA 0x0C001000

;; Check PE_TOKEN (bit 9 = 0x0200)
(emit (ppc-andi-dot 9 10 #x0200))
(let ((skip-tok (emit-beq)))
  (emit (ppc-lhz 9 #x0E 8))       ; r9 = PE_TOKEN (0x0C00100E)
  (emit (ppc-stw 9 #x08 12))      ; save pe-tok-seen at +0x08
  (emit (ppc-li 9 #x0007))
  (emit (ppc-sth 9 #x0A 8))       ; W1C TOKEN_STATUS (bit 2), keep enables (bits 0..1)
  (emit (ppc-lwz 9 #x04 12))      ; pe-tok-cnt++ at +0x04
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x04 12))
  (patch-bc skip-tok *asm-pc*))

;; Check PE_FINISH (bit 10 = 0x0400)
(emit (ppc-andi-dot 9 10 #x0400))
(let ((skip-fin (emit-beq)))
  (emit (ppc-lhz 9 #x0A 8))       ; r9 = PE_SR (0x0C00100A)
  (emit (ppc-stw 9 #x0C 12))      ; save pe-fin-sr-seen at +0x0C
  (emit (ppc-li 9 #x000B))
  (emit (ppc-sth 9 #x0A 8))       ; W1C FINISH_STATUS (bit 3), keep enables (bits 0..1)
  (emit (ppc-lwz 9 #x10 12))      ; pe-fin-cnt++ at +0x10
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x10 12))
  (patch-bc skip-fin *asm-pc*))

(emit #x4C000064)                 ; rfi

;; Assemble live Broadway PPC32 guest program at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit-li32 14 #x80005000)         ; r14 = result buffer VA 0x80005000
(emit-li32 16 #xCC001000)         ; r16 = PE regs VA 0xCC001000
(emit-li32 17 #xCC008000)         ; r17 = GX WGP VA 0xCC008000
(emit-li32 18 #xCC005000)         ; r18 = DSP regs VA 0xCC005000
(emit-li32 19 #xCC003000)         ; r19 = PI regs VA 0xCC003000
(emit-li32 20 #xCC006C00)         ; r20 = AI regs VA 0xCC006C00
(emit-li32 21 #xCD000000)         ; r21 = Hollywood IPC regs VA 0xCD000000
(emit-li32 22 #x00400000)         ; r22 = IPC req block PA 0x00400000
(emit-li32 23 #x80400000)         ; r23 = IPC req block VA 0x80400000

;; ============================================================================
;; Part 1: Live PPC32 PE Token (BP #x47/#x48) & Finish (BP #x45) 0x500 IRQs
;; ============================================================================
(emit (ppc-li 4 #x0003))
(emit (ppc-sth 4 #x0A 16))        ; PE_SR = TOKEN_EN | FINISH_EN
(emit (ppc-li 4 #x0600))
(emit (ppc-stw 4 #x00 19))        ; W1C PI_INTSR PE_TOKEN (bit 9) | PE_FINISH (bit 10)
(emit (ppc-stw 4 #x04 19))        ; PI_INTMR = PE_TOKEN | PE_FINISH
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))       ; MSR.EE = 1
(emit (ppc-mtmsr 4))

;; 1a. BP #x47 (TOKEN #x1234, no IRQ)
(emit (ppc-li 4 #x61))
(emit (ppc-stb 4 #x00 17))
(emit-li32 4 #x47001234)
(emit (ppc-stw 4 #x00 17))
(emit (ppc-lhz 4 #x0E 16))        ; read PE_TOKEN (0xCC00100E)
(emit (ppc-stw 4 #x00 14))
(emit (ppc-lwz 4 #x04 14))        ; verify pe-tok-cnt is still 0
(emit (ppc-stw 4 #x90 14))

;; 1b. BP #x48 (TOKEN_INT #xBEEF -> fires PE_TOKEN IRQ bit 9)
(emit (ppc-li 4 #x61))
(emit (ppc-stb 4 #x00 17))
(emit-li32 4 #x4800BEEF)
(emit (ppc-stw 4 #x00 17))
(let ((wait-tok *asm-pc*))
  (emit (ppc-lwz 4 #x04 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-tok))

;; 1c. BP #x45 (DRAW_DONE / FINISH -> fires PE_FINISH IRQ bit 10)
(emit (ppc-li 4 #x61))
(emit (ppc-stb 4 #x00 17))
(emit-li32 4 #x45000002)
(emit (ppc-stw 4 #x00 17))
(let ((wait-fin *asm-pc*))
  (emit (ppc-lwz 4 #x10 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-fin))

(emit (ppc-lhz 4 #x0A 16))        ; read final PE_SR (expect 0x0003)
(emit (ppc-stw 4 #x20 14))

;; ============================================================================
;; Part 2: Live PPC32 AI + DSP Audio Interface DMA (0xCC005030 & 0xCC006C00)
;; ============================================================================
(emit-li32 25 #x80006000)         ; r25 = PCM16 stereo buffer VA 0x80006000
(emit-li32 4 #x12345678)
(emit (ppc-stw 4 #x00 25))
(emit (ppc-stw 4 #x20 25))

(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x30 18))        ; DSP_DMA_START_H = 0x0000
(emit (ppc-li 4 #x6000))
(emit (ppc-sth 4 #x32 18))        ; DSP_DMA_START_L = 0x6000
(emit-li32 4 #x00008002)
(emit (ppc-sth 4 #x36 18))        ; DSP_DMA_CONTROL_LENGTH = enable (bit 15) | 2 blocks (64B)
(emit (ppc-li 4 #x0023))
(emit (ppc-stw 4 #x00 20))        ; AI_CONTROL = SCRESET | AISFR (48 kHz) | PSTAT=1

;; Signal host to advance 2 audio DMA blocks (121500 cycles each on Wii 729 MHz)
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x14 14))        ; audio-armed = 1
(let ((wait-audio *asm-pc*))
  (emit (ppc-lwz 4 #x18 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-audio))

;; Disable audio DMA cleanly
(emit (ppc-li 4 #x0002))
(emit (ppc-sth 4 #x36 18))        ; clear bit 15
(emit (ppc-lhz 4 #x36 18))
(emit (ppc-stw 4 #x1C 14))        ; audio-off-ctrl = 0x0002

;; ============================================================================
;; Part 3: Live PPC32 /dev/net/ssl (vector order: in0=result, io0=opt/ctx)
;; ============================================================================
(emit-ipc-open #x00400100)
(emit (ppc-addi 24 4 0))          ; r24 = ssl-fd

(emit-li32 4 #x00400240) (emit (ppc-stw 4 #x300 23)) ; vec[0] = res0 (PA 0x00400240, len 4)
(emit (ppc-li 4 4))       (emit (ppc-stw 4 #x304 23))
(emit-li32 4 #x00400200) (emit (ppc-stw 4 #x308 23)) ; vec[1] = arg0 (PA 0x00400200, len 4)
(emit (ppc-li 4 4))       (emit (ppc-stw 4 #x30C 23))

;; 3a. SSL_NEW (#x01, opt=0) -> IPC 0, ctx 1
(emit (ppc-li 4 0))       (emit (ppc-stw 4 #x200 23))
(emit-ipc-ioctlv #x01 1 1 #x00400300)
(emit (ppc-stw 4 #x24 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x28 14))        ; ctx1
(emit (ppc-stw 4 #x200 23))       ; arg0 = ctx1 for subsequent calls

;; 3b. SSL_SETBUILTINROOTCA (#x0D) -> IPC 0, res 0
(emit-ipc-ioctlv #x0D 1 1 #x00400300)
(emit (ppc-stw 4 #x2C 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x30 14))

;; 3c. SSL_CONNECT (#x02) offline -> IPC 0, res 0xFFFFFFFF (-1)
(emit-ipc-ioctlv #x02 1 1 #x00400300)
(emit (ppc-stw 4 #x34 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x38 14))

;; 3d. SSL_DISABLEVERIFYOPTIONFORDEBUG (#x0F) -> IPC 0, res 0
(emit-ipc-ioctlv #x0F 1 1 #x00400300)
(emit (ppc-stw 4 #x3C 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x40 14))

;; 3e. SSL_SHUTDOWN (#x06) twice -> 0, then 0xFFFFFFFB (-5 invalid id)
(emit-ipc-ioctlv #x06 1 1 #x00400300)
(emit (ppc-stw 4 #x44 14))
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x48 14))
(emit-ipc-ioctlv #x06 1 1 #x00400300)
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x4C 14))

(emit-ipc-close)
(emit (ppc-stw 4 #x50 14))

;; ============================================================================
;; Part 4: Live PPC32 /dev/wl0 (alias of /dev/net/wd/command)
;; ============================================================================
(emit-ipc-open #x00400120)
(emit (ppc-addi 24 4 0))          ; r24 = wl0-fd

;; 4a. WD_GetInfo (#x100E, out0 = 0x90 bytes)
(emit-li32 4 #x00400240) (emit (ppc-stw 4 #x300 23))
(emit (ppc-li 4 #x90))    (emit (ppc-stw 4 #x304 23))
(emit-ipc-ioctlv #x100E 0 1 #x00400300)
(emit (ppc-stw 4 #x54 14))
(emit (ppc-lwz 4 #x240 23))       ; MAC[0..3] = 0017AB00
(emit (ppc-stw 4 #x58 14))
(emit (ppc-lhz 4 #x244 23))       ; MAC[4..5] = 0002
(emit (ppc-stw 4 #x5C 14))
(emit (ppc-lhz 4 #x246 23))       ; CC = "US" (5553)
(emit (ppc-stw 4 #x60 14))
(emit (ppc-lhz 4 #x248 23))       ; channels = 07FF
(emit (ppc-stw 4 #x64 14))

;; 4b. WD_GetMode (#x1001) -> 1, WD_SetConfig (#x1005, 2) -> 0, WD_GetMode -> 2
(emit (ppc-li 4 4))       (emit (ppc-stw 4 #x304 23))
(emit-ipc-ioctlv #x1001 0 1 #x00400300)
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x68 14))

(emit (ppc-li 4 2))       (emit (ppc-stw 4 #x200 23))
(emit-li32 4 #x00400200) (emit (ppc-stw 4 #x300 23))
(emit (ppc-li 4 4))       (emit (ppc-stw 4 #x304 23))
(emit-ipc-ioctlv #x1005 1 0 #x00400300)
(emit (ppc-stw 4 #x6C 14))

(emit-li32 4 #x00400240) (emit (ppc-stw 4 #x300 23))
(emit-ipc-ioctlv #x1001 0 1 #x00400300)
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x70 14))

;; 4c. WD_SetChannel (#x1010, 6) -> 0, WD_GetChannel (#x100F) -> 6
(emit (ppc-li 4 6))       (emit (ppc-stw 4 #x200 23))
(emit-li32 4 #x00400200) (emit (ppc-stw 4 #x300 23))
(emit-ipc-ioctlv #x1010 1 0 #x00400300)
(emit (ppc-stw 4 #x74 14))

(emit-li32 4 #x00400240) (emit (ppc-stw 4 #x300 23))
(emit-ipc-ioctlv #x100F 0 1 #x00400300)
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x78 14))

;; 4d. WD_GetLinkLevel (#x1002) -> 0, WD_GetRadioLevel (#x100B) -> 0
(emit-ipc-ioctlv #x1002 0 1 #x00400300)
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x7C 14))
(emit-ipc-ioctlv #x100B 0 1 #x00400300)
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x80 14))

;; 4e. WD_Stop (#x100A) -> 0, WD_GetMode -> 0
(emit-ipc-ioctlv #x100A 0 0 0)
(emit (ppc-stw 4 #x84 14))
(emit-ipc-ioctlv #x1001 0 1 #x00400300)
(emit (ppc-lwz 4 #x240 23))
(emit (ppc-stw 4 #x88 14))

(emit-ipc-close)
(emit (ppc-stw 4 #x8C 14))

;; Completion marker + spin
(emit-li32 4 #xB194D00E)
(emit (ppc-stw 4 #x94 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 with take-interrupt + run-events
(let ((steps 0)
      (aud-start 0)
      (aud-ctrl 0)
      (aud-left0 0)
      (aud-left1 0)
      (aud-left2 0)
      (ai-cnt1 0)
      (ai-cnt2 0)
      (aid-int2 0))
  (declare (type u32 steps aud-start aud-ctrl aud-left0 aud-left1 aud-left2 ai-cnt1 ai-cnt2 aid-int2))
  (loop while (and (< steps 4000)
                   (/= (gc-read32 #x00005094) #xB194D00E))
        do (when (and (= (gc-read32 #x00005014) 1)
                      (= (gc-read32 #x00005018) 0))
             (setq aud-start (logior (ash (gc-read16 #x0C005030) 16) (gc-read16 #x0C005032))
                   aud-ctrl (gc-read16 #x0C005036)
                   aud-left0 (gc-read16 #x0C00503A))
             (incf *now* (aid-block-cycles))
             (run-events)
             (setq ai-cnt1 (gc-read32 #x0C006C08)
                   aud-left1 (gc-read16 #x0C00503A))
             (incf *now* (aid-block-cycles))
             (run-events)
             (setq ai-cnt2 (gc-read32 #x0C006C08)
                   aud-left2 (gc-read16 #x0C00503A)
                   aid-int2 (ldb (byte 1 3) (gc-read16 #x0C00500A)))
             (gc-write32 #x00005018 1))
           (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (format t "pe: t47=~A/~D tok=~A/~D fin=~A/~D sr=~A~%"
          (hex (gc-read32 #x00005000) 4)
          (gc-read32 #x00005090)
          (hex (gc-read32 #x00005008) 4)
          (gc-read32 #x00005004)
          (hex (gc-read32 #x0000500C) 4)
          (gc-read32 #x00005010)
          (hex (gc-read32 #x00005020) 4))
  (format t "audio: start=~A ctrl=~A pcm=~A left=~D/~D/~D scnt=~D/~D aidint=~D off=~A~%"
          (hex aud-start 8)
          (hex aud-ctrl 4)
          (hex (gc-read32 #x00006000) 8)
          aud-left0 aud-left1 aud-left2
          ai-cnt1 ai-cnt2 aid-int2
          (hex (gc-read32 #x0000501C) 4))
  (format t "ssl: new=~D/~D brca=~D/~D conn=~D/~A nover=~D/~D sd=~D/~D/~A close=~D~%"
          (gc-read32 #x00005024)
          (gc-read32 #x00005028)
          (gc-read32 #x0000502C)
          (gc-read32 #x00005030)
          (gc-read32 #x00005034)
          (hex (gc-read32 #x00005038) 8)
          (gc-read32 #x0000503C)
          (gc-read32 #x00005040)
          (gc-read32 #x00005044)
          (gc-read32 #x00005048)
          (hex (gc-read32 #x0000504C) 8)
          (gc-read32 #x00005050))
  (format t "wl0: info=~D/~A~A cc=~A ch=~A mode=~D/~D/~D chan=~D/~D lvl=~D/~D stop=~D/~D close=~D~%"
          (gc-read32 #x00005054)
          (hex (gc-read32 #x00005058) 8)
          (hex (gc-read32 #x0000505C) 4)
          (hex (gc-read32 #x00005060) 4)
          (hex (gc-read32 #x00005064) 4)
          (gc-read32 #x00005068)
          (gc-read32 #x0000506C)
          (gc-read32 #x00005070)
          (gc-read32 #x00005074)
          (gc-read32 #x00005078)
          (gc-read32 #x0000507C)
          (gc-read32 #x00005080)
          (gc-read32 #x00005084)
          (gc-read32 #x00005088)
          (gc-read32 #x0000508C))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005094) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch194: done~%"))
