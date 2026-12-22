;;;; wii_hle_ppc_live_boot_batch176.lisp - Wii/GC HLE/MLE Batch 176:
;;;;   Live Broadway PPC32 boot execution end-to-end test.
;;;;   Assembles a minimal Broadway PPC32 program into MEM1 (VA 0x80004000 /
;;;;   PA 0x00004000) and steps the live PPC32 CPU via (gc-step-one *cpu* 1)
;;;;   after (gc-reset) + (dol-boot). The live guest PPC32 code itself:
;;;;     1. Reads Wii lowmem globals (0x80000028 MEM1 size, 0x800000F8 bus
;;;;        clock, 0x800000FC CPU clock, 0x80003138 Hollywood version,
;;;;        0x80003140 IOS version) into result buffer 0x80005000.
;;;;     2. Issues live Hollywood IPC IOS_Open("/dev/stm/immediate"),
;;;;        IOCTL_STM_READVER (0x7001), and IOS_Close directly through
;;;;        0xCD000000 / 0xCD000004 and verifies replies in guest RAM.
;;;;     3. Drives live GX WGP writes (0xCC008000) setting BP 0x47
;;;;        (PE_TOKEN = 0x1760) and BP 0x45 (PE_DONE), then reads back
;;;;        PE_TOKEN from 0xCC00100E.
;;;;     4. Executes a live PPC32 sc (0xC00 System Call) exception and rfi
;;;;        return, verifying SRR0, call count, and transformed r3.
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
(defun ppc-xoris (ra rs imm)
  (logior (ash 27 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lhz (rd d ra)
  (logior (ash 40 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stb (rs d ra)
  (logior (ash 38 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)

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

;; Zero result buffer (0x5000..0x50FF) and IPC request buffer (0x6000..0x60FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0)
  (gc-write32 (+ #x00006000 (ash i 2)) 0))

;; Write "/dev/stm/immediate" at PA 0x6040 and seed outbuf at PA 0x6080 with sentinel
(write-cstr #x00006040 "/dev/stm/immediate")
(gc-write32 #x00006080 #xDEADBEEF)

;; Install real-mode 0xC00 System Call handler (uses r9..r12, disjoint from main r14..r24)
(setq *asm-pc* #x00000C00)
(emit #x7D5A02A6)              ; mfspr r10, SRR0
(emit (ppc-li 12 #x5000))      ; li r12, 0x5000 (result buffer PA)
(emit (ppc-stw 10 #x2C 12))    ; stw r10, 0x2C(r12) (sc_srr0)
(emit (ppc-lwz 9 #x28 12))     ; lwz r9, 0x28(r12) (sc_cnt)
(emit (ppc-addi 9 9 1))        ; addi r9, r9, 1
(emit (ppc-stw 9 #x28 12))     ; stw r9, 0x28(r12)
(emit (ppc-xoris 3 3 #x1760))  ; xoris r3, r3, 0x1760
(emit #x4C000064)              ; rfi

;; Assemble main Broadway PPC32 program at VA 0x80004000 (PA 0x00004000)
(let ((sc-ret-va 0))
  (setq *asm-pc* #x00004000)
  ;; Base registers
  (emit (ppc-lis 14 #x8000))
  (emit (ppc-ori 14 14 #x5000))   ; r14 = result buffer VA 0x80005000
  (emit (ppc-lis 15 #x8000))
  (emit (ppc-ori 15 15 #x6000))   ; r15 = IPC req VA 0x80006000
  (emit (ppc-lis 16 #x0000))
  (emit (ppc-ori 16 16 #x6000))   ; r16 = IPC req PA 0x00006000
  (emit (ppc-lis 17 #xCD00))      ; r17 = Hollywood MMIO VA 0xCD000000
  (emit (ppc-lis 18 #xCC00))
  (emit (ppc-ori 18 18 #x8000))   ; r18 = GX WGP VA 0xCC008000
  (emit (ppc-lis 19 #xCC00))
  (emit (ppc-ori 19 19 #x1000))   ; r19 = PE regs VA 0xCC001000
  (emit (ppc-lis 20 #x8000))      ; r20 = lowmem base VA 0x80000000

  ;; 1. Read Wii lowmem globals and store to result buffer
  (emit (ppc-lwz 4 #x0028 20))    ; MEM1 size (0x01800000)
  (emit (ppc-stw 4 #x00 14))
  (emit (ppc-lwz 4 #x00F8 20))    ; Bus clock (243 MHz = 0x0E7BE2C0)
  (emit (ppc-stw 4 #x04 14))
  (emit (ppc-lwz 4 #x00FC 20))    ; CPU clock (729 MHz = 0x2B73A840)
  (emit (ppc-stw 4 #x08 14))
  (emit (ppc-lwz 4 #x3138 20))    ; Hollywood version (0x00000021)
  (emit (ppc-stw 4 #x0C 14))
  (emit (ppc-lwz 4 #x3140 20))    ; IOS version (0x003A1920)
  (emit (ppc-stw 4 #x10 14))

  ;; 2a. IOS_Open("/dev/stm/immediate", 0) via HW_IPC_PPCMSG/PPCCTRL
  (emit (ppc-li 21 0))
  (emit (ppc-li 4 1))             ; cmd = IOS_Open (1)
  (emit (ppc-stw 4 #x00 15))
  (emit (ppc-stw 21 #x08 15))     ; fd = 0
  (emit (ppc-li 4 #x6040))        ; path PA = 0x00006040
  (emit (ppc-stw 4 #x0C 15))
  (emit (ppc-stw 21 #x10 15))     ; mode = 0
  (emit (ppc-stw 16 #x00 17))     ; HW_IPC_PPCMSG = req_pa
  (emit (ppc-li 4 1))             ; X1 doorbell
  (emit (ppc-stw 4 #x04 17))      ; HW_IPC_PPCCTRL = X1
  (emit (ppc-lwz 22 #x04 15))     ; r22 = reply fd
  (emit (ppc-stw 22 #x14 14))     ; save open_ret
  (emit (ppc-li 4 6))             ; W1C Y1 | Y2
  (emit (ppc-stw 4 #x04 17))

  ;; 2b. IOCTL_STM_READVER (0x7001) -> outbuf PA 0x6080
  (emit (ppc-li 4 6))             ; cmd = IOS_Ioctl (6)
  (emit (ppc-stw 4 #x00 15))
  (emit (ppc-stw 22 #x08 15))     ; fd
  (emit (ppc-li 4 #x7001))        ; ioctl = IOCTL_STM_READVER
  (emit (ppc-stw 4 #x0C 15))
  (emit (ppc-stw 21 #x10 15))     ; in_pa = 0
  (emit (ppc-stw 21 #x14 15))     ; in_len = 0
  (emit (ppc-li 4 #x6080))        ; out_pa = 0x00006080
  (emit (ppc-stw 4 #x18 15))
  (emit (ppc-li 4 4))             ; out_len = 4
  (emit (ppc-stw 4 #x1C 15))
  (emit (ppc-stw 16 #x00 17))     ; HW_IPC_PPCMSG = req_pa
  (emit (ppc-li 4 1))             ; X1 doorbell
  (emit (ppc-stw 4 #x04 17))      ; HW_IPC_PPCCTRL = X1
  (emit (ppc-lwz 4 #x04 15))      ; reply rc
  (emit (ppc-stw 4 #x18 14))      ; save ioctl_ret
  (emit (ppc-lwz 4 #x80 15))      ; read outbuf word at 0x80006080
  (emit (ppc-stw 4 #x1C 14))      ; save stm_ver
  (emit (ppc-li 4 6))             ; W1C Y1 | Y2
  (emit (ppc-stw 4 #x04 17))

  ;; 2c. IOS_Close(fd)
  (emit (ppc-li 4 2))             ; cmd = IOS_Close (2)
  (emit (ppc-stw 4 #x00 15))
  (emit (ppc-stw 22 #x08 15))     ; fd
  (emit (ppc-stw 16 #x00 17))     ; HW_IPC_PPCMSG = req_pa
  (emit (ppc-li 4 1))             ; X1 doorbell
  (emit (ppc-stw 4 #x04 17))      ; HW_IPC_PPCCTRL = X1
  (emit (ppc-lwz 4 #x04 15))      ; reply rc
  (emit (ppc-stw 4 #x20 14))      ; save close_ret
  (emit (ppc-li 4 6))             ; W1C Y1 | Y2
  (emit (ppc-stw 4 #x04 17))

  ;; 3. Live GX WGP writes: BP 0x47 (PE_TOKEN = 0x1760), BP 0x45 (PE_DONE), read 0xCC00100E
  (emit (ppc-li 5 #x61))          ; BP load opcode
  (emit (ppc-stb 5 #x00 18))
  (emit (ppc-lis 4 #x4700))
  (emit (ppc-ori 4 4 #x1760))
  (emit (ppc-stw 4 #x00 18))      ; BP 0x47 = 0x1760
  (emit (ppc-stb 5 #x00 18))
  (emit (ppc-lis 4 #x4500))
  (emit (ppc-stw 4 #x00 18))      ; BP 0x45 = PE_DONE
  (emit (ppc-lhz 4 #x0E 19))      ; read PE_TOKEN at 0xCC00100E
  (emit (ppc-stw 4 #x24 14))      ; save token

  ;; 4. Live PPC32 sc (0xC00) exception + rfi return
  (emit (ppc-li 3 #x5678))
  (emit #x44000002)               ; sc
  (setq sc-ret-va (logior #x80000000 *asm-pc*))
  (emit (ppc-stw 3 #x30 14))      ; save transformed r3

  ;; Completion marker + spin
  (emit (ppc-lis 4 #xB176))
  (emit (ppc-ori 4 4 #xD00E))
  (emit (ppc-stw 4 #x34 14))
  (emit #x48000000)               ; b 0

  ;; Step live Broadway PPC32 until done marker 0xB176D00E or step cap
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 400)
                     (/= (gc-read32 #x00005034) #xB176D00E))
          do (gc-step-one *cpu* 1)
             (setq steps (+ steps 1)))
    (format t "lowmem: mem1=~A bus=~A cpu=~A hwver=~A ios=~A~%"
            (hex (gc-read32 #x00005000) 8)
            (hex (gc-read32 #x00005004) 8)
            (hex (gc-read32 #x00005008) 8)
            (hex (gc-read32 #x0000500C) 8)
            (hex (gc-read32 #x00005010) 8))
    (format t "ipc: open=~A ioctl=~A stmver=~A close=~A~%"
            (hex (gc-read32 #x00005014) 8)
            (hex (gc-read32 #x00005018) 8)
            (hex (gc-read32 #x0000501C) 8)
            (hex (gc-read32 #x00005020) 8))
    (format t "gx: token=~A finish=~D~%"
            (hex (gc-read32 #x00005024) 8)
            (logand (ash (gc-read16 #x0C00100A) -3) 1))
    (format t "sc: cnt=~D srr0-ok=~D r3=~A~%"
            (gc-read32 #x00005028)
            (if (= (gc-read32 #x0000502C) sc-ret-va) 1 0)
            (hex (gc-read32 #x00005030) 8))
    (format t "done=~A unk=~D unmap=~D~%"
            (hex (gc-read32 #x00005034) 8)
            *io-unknown-count*
            *gc-unmapped*)
    (format t "batch176: done~%")))
