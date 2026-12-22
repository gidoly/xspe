;;;; wii_hle_ppc_storage_audio_batch179.lisp - Wii/GC HLE/MLE Batch 179:
;;;;   Live Broadway PPC32 guest execution driving:
;;;;     1) EXI Memory Card Slot A (0xCC006800..0xCC006810): ID read, sector 0
;;;;        erase (0xF1), 4-byte program (0xF2, #xCAFE1790), readback (0x52).
;;;;     2) DSP ARAM DMA (0xCC005020..0xCC00502C) with real 0x500 External
;;;;        Interrupt handler clearing DSP_CSR ARINT (bit 5 W1C): MEM1->ARAM
;;;;        and ARAM->MEM1 32-byte round-trip of #x1790BEEF, arint-cnt=2.
;;;;     3) Hollywood /dev/fs IPC (0xCD000000/0xCD000004): IOS_Open("/dev/fs"),
;;;;        ISFS_CreateFile("/tmp/b179.bin"), IOS_Open(3), IOS_Write(#x57494939),
;;;;        IOS_Seek(0, 0), IOS_Read, IOS_Close.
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
(defun ppc-cmpwi (ra simm)
  (logior (ash 11 26) (ash (logand ra 31) 16) (logand simm #xFFFF)))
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
(defun emit-blt-to (target)
  (let ((rel (logand (- target *asm-pc*) #xFFFC)))
    (emit (logior (ash 16 26) (ash 12 21) rel))))
(defun patch-bc (at target)
  (let ((old (gc-read32 at))
        (rel (logand (- target at) #xFFFC)))
    (gc-write32 at (logior (logand old #xFFFF0000) rel))
    nil))

;; Helper: emit EXI0 immediate write of (nbytes) from immediate 32-bit val
(defun emit-exi-wr (val cr)
  (emit-li32 4 val)
  (emit (ppc-stw 4 #x10 18))   ; EXI0_DATA
  (emit (ppc-li 4 cr))
  (emit (ppc-stw 4 #x0C 18)))  ; EXI0_CR

;; Helper: emit EXI0 immediate read of 4 bytes into r4
(defun emit-exi-rd4 ()
  (emit (ppc-li 4 #x31))       ; TSTART=1, DMA=0, RW=0 (read), TLEN=3 (4 bytes)
  (emit (ppc-stw 4 #x0C 18))   ; EXI0_CR
  (emit (ppc-lwz 4 #x10 18)))  ; EXI0_DATA

;; Helper: emit Hollywood IPC submit of req-pa in r22, result loaded into r4
(defun emit-ipc-call ()
  (emit (ppc-stw 22 #x00 21))  ; HW_IPC_PPCMSG = PA 0x00400000
  (emit (ppc-li 4 #x01))       ; X1 = submit request
  (emit (ppc-stw 4 #x04 21))   ; HW_IPC_PPCCTRL = X1
  (emit (ppc-lwz 4 #x04 23))   ; read reply result at VA 0x80400004
  (emit (ppc-li 5 #x06))       ; W1C Y2 (bit 1) | Y1 (bit 2)
  (emit (ppc-stw 5 #x04 21)))  ; HW_IPC_PPCCTRL = Y2 | Y1

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80004000)
(dol-boot)
(exi-card-attach 0)

;; Zero result buffer (0x5000..0x50FF), ARAM DMA buffers (0x300000..0x3001FF),
;; and IPC/FS workspace (0x400000..0x4003FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 128)
  (gc-write32 (+ #x00300000 (ash i 2)) 0))
(dotimes (i 256)
  (gc-write32 (+ #x00400000 (ash i 2)) 0))

;; Install real-mode 0x500 External Interrupt handler
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))        ; r12 = result buffer PA 0x00005000
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))     ; r11 = PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))       ; r10 = PI_INTSR

;; Check DSP interrupt (PI bit 6 = 0x0040)
(emit (ppc-andi-dot 9 10 #x0040))
(let ((skip-dsp (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x5000))     ; r8 = DSP regs PA 0x0C005000
  (emit (ppc-lhz 9 #x0A 8))       ; r9 = DSP_CSR
  (emit (ppc-andi-dot 9 9 #x0020)) ; ARINT (bit 5)?
  (let ((skip-ar (emit-beq)))
    (emit (ppc-li 9 #x0060))      ; W1C ARINT (bit 5) | keep ARINTMSK (bit 6)
    (emit (ppc-sth 9 #x0A 8))     ; write DSP_CSR
    (emit (ppc-lwz 9 #x08 12))    ; arint_cnt++ at +0x08
    (emit (ppc-addi 9 9 1))
    (emit (ppc-stw 9 #x08 12))
    (patch-bc skip-ar *asm-pc*))
  (patch-bc skip-dsp *asm-pc*))

(emit #x4C000064)                ; rfi

;; Assemble live Broadway PPC32 guest program at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit-li32 14 #x80005000)         ; r14 = result buffer VA 0x80005000
(emit-li32 18 #xCC006800)         ; r18 = EXI0 regs VA 0xCC006800
(emit-li32 19 #xCC005000)         ; r19 = DSP regs VA 0xCC005000
(emit-li32 20 #xCC003000)         ; r20 = PI regs VA 0xCC003000
(emit-li32 21 #xCD000000)         ; r21 = Hollywood IPC regs VA 0xCD000000
(emit-li32 22 #x00400000)         ; r22 = IPC req block PA 0x00400000
(emit-li32 23 #x80400000)         ; r23 = IPC req block VA 0x80400000
(emit-li32 26 #x80300000)         ; r26 = MEM1 ARAM DMA buf VA 0x80300000

;; ============================================================================
;; Part 1: Live PPC32 EXI Memory Card Slot A (ID, Erase, Program, Readback)
;; ============================================================================

;; 1a. Read Card ID (0x00 -> 0x00000004)
(emit (ppc-li 4 #x0080))          ; select Slot A (CS bit 7)
(emit (ppc-stw 4 #x00 18))        ; EXI0_CSR
(emit-exi-wr #x00000000 #x15)     ; write 2 bytes: cmd 0x00, 0x00
(emit-exi-rd4)                    ; read 4-byte ID -> r4
(emit (ppc-stw 4 #x00 14))        ; save ID at +0x00
(emit (ppc-li 4 #x0008))          ; deselect CS, W1C TCINT
(emit (ppc-stw 4 #x00 18))

;; 1b. Erase sector 0 (0xF1 0x00 0x00)
(emit (ppc-li 4 #x0080))          ; select Slot A
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr #xF1000000 #x25)     ; write 3 bytes: 0xF1, 0x00, 0x00
(emit (ppc-li 4 #x0008))          ; deselect CS
(emit (ppc-stw 4 #x00 18))

;; 1c. Program 4 bytes (#xCAFE1790) to sector 0 (0xF2 + 4-byte addr + 4-byte data)
(emit (ppc-li 4 #x0080))          ; select Slot A
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr #xF2000000 #x05)     ; write 1 byte: cmd 0xF2
(emit-exi-wr #x00000000 #x35)     ; write 4-byte address: 0
(emit-exi-wr #xCAFE1790 #x35)     ; write 4-byte payload: #xCAFE1790
(emit (ppc-li 4 #x0008))          ; deselect CS
(emit (ppc-stw 4 #x00 18))

;; 1d. Read back 4 bytes from sector 0 (0x52 + 4-byte addr + read 4 bytes)
(emit (ppc-li 4 #x0080))          ; select Slot A
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr #x52000000 #x05)     ; write 1 byte: cmd 0x52
(emit-exi-wr #x00000000 #x35)     ; write 4-byte address: 0
(emit-exi-rd4)                    ; read 4-byte data -> r4
(emit (ppc-stw 4 #x04 14))        ; save readback at +0x04
(emit (ppc-li 4 #x0008))          ; deselect CS
(emit (ppc-stw 4 #x00 18))

;; ============================================================================
;; Part 2: Live PPC32 DSP ARAM DMA + ARINT 0x500 IRQ Round-Trip
;; ============================================================================

;; Enable DSP ARINTMSK (bit 6), PI_INTMR DSP (bit 6), and MSR.EE
(emit (ppc-li 4 #x0040))
(emit (ppc-sth 4 #x0A 19))        ; DSP_CSR = ARINTMSK
(emit (ppc-li 4 #x0040))
(emit (ppc-stw 4 #x04 20))        ; PI_INTMR = DSP
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))       ; MSR.EE = 1
(emit (ppc-mtmsr 4))

;; Store #x1790BEEF to MEM1 0x80300000
(emit-li32 4 #x1790BEEF)
(emit (ppc-stw 4 #x00 26))

;; DMA 1: MEM1 0x00300000 -> ARAM 0x00000000, 32 bytes
(emit (ppc-li 4 #x0030))
(emit (ppc-sth 4 #x20 19))        ; AR_DMA_MMADDR_H
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x22 19))        ; AR_DMA_MMADDR_L
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x24 19))        ; AR_DMA_ARADDR_H
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x26 19))        ; AR_DMA_ARADDR_L
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x28 19))        ; AR_DMA_CNT_H (dir=0: MEM1->ARAM)
(emit (ppc-li 4 #x0020))
(emit (ppc-sth 4 #x2A 19))        ; AR_DMA_CNT_L (32 bytes, start DMA)

;; Wait for first ARINT (arint_cnt >= 1)
(let ((wait1 *asm-pc*))
  (emit (ppc-lwz 4 #x08 14))
  (emit (ppc-cmpwi 4 1))
  (emit-blt-to wait1))

;; DMA 2: ARAM 0x00000000 -> MEM1 0x00300100, 32 bytes
(emit (ppc-li 4 #x0030))
(emit (ppc-sth 4 #x20 19))        ; AR_DMA_MMADDR_H
(emit (ppc-li 4 #x0100))
(emit (ppc-sth 4 #x22 19))        ; AR_DMA_MMADDR_L
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x24 19))        ; AR_DMA_ARADDR_H
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x26 19))        ; AR_DMA_ARADDR_L
(emit (ppc-li 4 #x8000))          ; sign-extended 0xFFFF8000; low 16 bits = 0x8000 (dir=1)
(emit (ppc-sth 4 #x28 19))        ; AR_DMA_CNT_H (dir=1: ARAM->MEM1)
(emit (ppc-li 4 #x0020))
(emit (ppc-sth 4 #x2A 19))        ; AR_DMA_CNT_L (32 bytes, start DMA)

;; Wait for second ARINT (arint_cnt >= 2)
(let ((wait2 *asm-pc*))
  (emit (ppc-lwz 4 #x08 14))
  (emit (ppc-cmpwi 4 2))
  (emit-blt-to wait2))

;; Read back #x1790BEEF from MEM1 0x80300100 and save at +0x0C
(emit (ppc-lwz 4 #x100 26))
(emit (ppc-stw 4 #x0C 14))

;; ============================================================================
;; Part 3: Live PPC32 Hollywood /dev/fs NAND File Lifecycle
;; ============================================================================

;; Populate "/dev/fs\0" at VA 0x80400100 (PA 0x00400100)
(emit-li32 4 #x2F646576)          ; "/dev"
(emit (ppc-stw 4 #x100 23))
(emit-li32 4 #x2F667300)          ; "/fs\0"
(emit (ppc-stw 4 #x104 23))

;; Populate "/tmp/b179.bin\0" at VA 0x80400120 (PA 0x00400120)
(emit-li32 4 #x2F746D70)          ; "/tmp"
(emit (ppc-stw 4 #x120 23))
(emit-li32 4 #x2F623137)          ; "/b17"
(emit (ppc-stw 4 #x124 23))
(emit-li32 4 #x392E6269)          ; "9.bi"
(emit (ppc-stw 4 #x128 23))
(emit-li32 4 #x6E000000)          ; "n\0\0\0"
(emit (ppc-stw 4 #x12C 23))

;; Populate FSAttr struct at VA 0x80400200 (PA 0x00400200)
;; path at +0x06 ("/tmp/b179.bin\0") written as 2-byte aligned halfwords
(emit (ppc-li 4 #x2F74)) (emit (ppc-sth 4 #x206 23)) ; "/t"
(emit (ppc-li 4 #x6D70)) (emit (ppc-sth 4 #x208 23)) ; "mp"
(emit (ppc-li 4 #x2F62)) (emit (ppc-sth 4 #x20A 23)) ; "/b"
(emit (ppc-li 4 #x3137)) (emit (ppc-sth 4 #x20C 23)) ; "17"
(emit (ppc-li 4 #x392E)) (emit (ppc-sth 4 #x20E 23)) ; "9."
(emit (ppc-li 4 #x6269)) (emit (ppc-sth 4 #x210 23)) ; "bi"
(emit (ppc-li 4 #x6E00)) (emit (ppc-sth 4 #x212 23)) ; "n\0"
;; perms: owner=3, group=3, other=3 at offsets +70..+72 (0x46..0x48)
(emit (ppc-li 4 3))
(emit (ppc-stb 4 #x246 23))
(emit (ppc-stb 4 #x247 23))
(emit (ppc-stb 4 #x248 23))

;; Write payload #x57494939 ("WII9") at VA 0x80400300 (PA 0x00400300)
(emit-li32 4 #x57494939)
(emit (ppc-stw 4 #x300 23))

;; 3a. IOS_Open("/dev/fs", 0) -> r24 = fs-fd
(emit (ppc-li 4 1))               ; cmd = IOS_Open
(emit (ppc-stw 4 #x00 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x08 23))        ; fd = 0
(emit-li32 4 #x00400100)
(emit (ppc-stw 4 #x0C 23))        ; arg0 = path PA
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))        ; arg1 = mode 0
(emit-ipc-call)
(emit (ppc-addi 24 4 0))          ; r24 = fs-fd

;; 3b. ISFS_CreateFile("/tmp/b179.bin") via IOS_Ioctl(fs-fd, #x09, 0x00400200, 76, 0, 0)
(emit (ppc-li 4 6))               ; cmd = IOS_Ioctl
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))       ; fd = fs-fd
(emit (ppc-li 4 #x09))
(emit (ppc-stw 4 #x0C 23))        ; ioctl = ISFS_CREATEFILE (#x09)
(emit-li32 4 #x00400200)
(emit (ppc-stw 4 #x10 23))        ; in_pa
(emit (ppc-li 4 76))
(emit (ppc-stw 4 #x14 23))        ; in_len
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x18 23))        ; out_pa
(emit (ppc-stw 4 #x1C 23))        ; out_len
(emit-ipc-call)
(emit (ppc-stw 4 #x10 14))        ; save create result at +0x10

;; 3c. IOS_Open("/tmp/b179.bin", 3) -> r25 = file-fd
(emit (ppc-li 4 1))               ; cmd = IOS_Open
(emit (ppc-stw 4 #x00 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x08 23))        ; fd = 0
(emit-li32 4 #x00400120)
(emit (ppc-stw 4 #x0C 23))        ; arg0 = path PA
(emit (ppc-li 4 3))
(emit (ppc-stw 4 #x10 23))        ; arg1 = mode 3 (R/W)
(emit-ipc-call)
(emit (ppc-addi 25 4 0))          ; r25 = file-fd

;; 3d. IOS_Write(file-fd, 0x00400300, 4)
(emit (ppc-li 4 4))               ; cmd = IOS_Write
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 25 #x08 23))       ; fd = file-fd
(emit-li32 4 #x00400300)
(emit (ppc-stw 4 #x0C 23))        ; buf PA
(emit (ppc-li 4 4))
(emit (ppc-stw 4 #x10 23))        ; len = 4
(emit-ipc-call)
(emit (ppc-stw 4 #x14 14))        ; save write result at +0x14

;; 3e. IOS_Seek(file-fd, 0, 0)
(emit (ppc-li 4 5))               ; cmd = IOS_Seek
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 25 #x08 23))       ; fd = file-fd
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x0C 23))        ; where = 0
(emit (ppc-stw 4 #x10 23))        ; whence = 0 (SEEK_SET)
(emit-ipc-call)
(emit (ppc-stw 4 #x18 14))        ; save seek result at +0x18

;; 3f. IOS_Read(file-fd, 0x00400320, 4)
(emit (ppc-li 4 3))               ; cmd = IOS_Read
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 25 #x08 23))       ; fd = file-fd
(emit-li32 4 #x00400320)
(emit (ppc-stw 4 #x0C 23))        ; buf PA
(emit (ppc-li 4 4))
(emit (ppc-stw 4 #x10 23))        ; len = 4
(emit-ipc-call)
(emit (ppc-stw 4 #x1C 14))        ; save read result at +0x1C

;; 3g. IOS_Close(file-fd) and IOS_Close(fs-fd)
(emit (ppc-li 4 2))               ; cmd = IOS_Close
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 25 #x08 23))       ; fd = file-fd
(emit-ipc-call)
(emit (ppc-stw 4 #x20 14))        ; save close result at +0x20

(emit (ppc-li 4 2))               ; cmd = IOS_Close
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))       ; fd = fs-fd
(emit-ipc-call)

;; Read back payload from VA 0x80400320 and save at +0x24
(emit (ppc-lwz 4 #x320 23))
(emit (ppc-stw 4 #x24 14))

;; Completion marker + spin
(emit-li32 4 #xB179D00E)
(emit (ppc-stw 4 #x28 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 with take-interrupt + run-events until done
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 1500)
                   (/= (gc-read32 #x00005028) #xB179D00E))
        do (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (format t "exi: id=~A read=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8))
  (format t "dsp: arint-cnt=~D aram=~A~%"
          (gc-read32 #x00005008)
          (hex (gc-read32 #x0000500C) 8))
  (format t "fs: create=~D write=~D seek=~D read=~D close=~D data=~A~%"
          (gc-read32 #x00005010)
          (gc-read32 #x00005014)
          (gc-read32 #x00005018)
          (gc-read32 #x0000501C)
          (gc-read32 #x00005020)
          (hex (gc-read32 #x00005024) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005028) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch179: done~%"))
