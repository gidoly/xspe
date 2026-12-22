;;;; wii_hle_ppc_irq_ps_batch177.lisp - Wii/GC HLE/MLE Batch 177:
;;;;   Live Broadway PPC32 External Interrupt (0x500) dispatch for GX PE
;;;;   (PE_TOKEN + PE_FINISH) and Hollywood IPC, plus Paired-Singles SIMD
;;;;   vertex math (psq_l / ps_madd / psq_st).
;;;;   Installs a real-mode 0x500 External Interrupt handler that dispatches
;;;;   PI_INTSR (0x0C003000), clears PE_INTRCTL (0x0C00100A) / HW_IPC_PPCCTRL
;;;;   (0x0D000004) / HW_PPCIRQFLAG (0x0D800030), increments per-IRQ counters,
;;;;   and returns via rfi.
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
(defun ppc-oris (ra rs imm)
  (logior (ash 25 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-andi-dot (ra rs imm)
  (logior (ash 28 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-andis-dot (ra rs imm)
  (logior (ash 29 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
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
(defun ppc-mtspr (spr rs)
  (logior #x7C0003A6
          (ash (logand rs 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-psq-l (frt d ra w i)
  (logior (ash 56 26) (ash (logand frt 31) 21) (ash (logand ra 31) 16)
          (ash (logand w 1) 15) (ash (logand i 7) 12) (logand d #xFFF)))
(defun ppc-psq-st (frs d ra w i)
  (logior (ash 60 26) (ash (logand frs 31) 21) (ash (logand ra 31) 16)
          (ash (logand w 1) 15) (ash (logand i 7) 12) (logand d #xFFF)))
(defun ppc-ps-madd (frt fra frc frb)
  (logior (ash 4 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 29 1)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-beq ()
  (let ((at *asm-pc*))
    (emit (logior (ash 16 26) (ash 12 21) (ash 2 16)))
    at))
(defun patch-bc (at target)
  (let ((old (gc-read32 at))
        (rel (logand (- target at) #xFFFC)))
    (gc-write32 at (logior (logand old #xFFFF0000) rel))
    nil))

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

;; Zero result buffer (0x5000..0x50FF) and data/IPC buffer (0x6000..0x60FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0)
  (gc-write32 (+ #x00006000 (ash i 2)) 0))

;; Write "/dev/stm/immediate" at PA 0x6040
(write-cstr #x00006040 "/dev/stm/immediate")

;; Seed paired-singles vertex transform inputs at PA 0x6080 (unquantized f32 pairs):
;;   a = (2.0, 3.0), scale c = (4.0, 5.0), bias b = (1.5, 2.5)
;;   ps_madd = a * c + b = (9.5, 17.5) = (0x41180000, 0x418C0000)
(gc-write32 #x00006080 #x40000000) ; 2.0f
(gc-write32 #x00006084 #x40400000) ; 3.0f
(gc-write32 #x00006088 #x40800000) ; 4.0f
(gc-write32 #x0000608C #x40A00000) ; 5.0f
(gc-write32 #x00006090 #x3FC00000) ; 1.5f
(gc-write32 #x00006094 #x40200000) ; 2.5f

;; Install real-mode 0x500 External Interrupt handler (uses r8..r12, disjoint from main r14..r24)
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))        ; r12 = result buffer PA 0x00005000
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))     ; r11 = PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))       ; r10 = PI_INTSR

;; Check PE_TOKEN (bit 9 = 0x0200)
(emit (ppc-andi-dot 9 10 #x0200))
(let ((skip-tok (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x1000))     ; r8 = PE regs PA 0x0C001000
  (emit (ppc-lhz 9 #x0E 8))       ; r9 = PE_TOKEN (0x0C00100E)
  (emit (ppc-stw 9 #x04 12))      ; save pe_tok_val
  (emit (ppc-li 9 #x0007))        ; W1C token status (bit 2), keep enables (bits 0..1)
  (emit (ppc-sth 9 #x0A 8))       ; write PE_INTRCTL
  (emit (ppc-lwz 9 #x00 12))      ; pe_tok_cnt++
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x00 12))
  (patch-bc skip-tok *asm-pc*))

;; Check PE_FINISH (bit 10 = 0x0400)
(emit (ppc-andi-dot 9 10 #x0400))
(let ((skip-fin (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x1000))     ; r8 = PE regs PA 0x0C001000
  (emit (ppc-li 9 #x000B))        ; W1C finish status (bit 3), keep enables (bits 0..1)
  (emit (ppc-sth 9 #x0A 8))       ; write PE_INTRCTL
  (emit (ppc-lwz 9 #x08 12))      ; pe_fin_cnt++
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x08 12))
  (patch-bc skip-fin *asm-pc*))

;; Check HOLLYWOOD (bit 14 = 0x4000) -> HW_PPCIRQFLAG.IPC (bit 30 = 0x40000000)
(emit (ppc-andi-dot 9 10 #x4000))
(let ((skip-hw (emit-beq)))
  (emit (ppc-lis 8 #x0D80))
  (emit (ppc-lwz 9 #x30 8))       ; r9 = HW_PPCIRQFLAG (0x0D800030)
  (emit (ppc-andis-dot 9 9 #x4000))
  (let ((skip-ipc (emit-beq)))
    (emit (ppc-li 9 #x6000))      ; read IPC reply fd from PA 0x00006004
    (emit (ppc-lwz 9 #x04 9))
    (emit (ppc-stw 9 #x10 12))    ; save ipc_open_fd
    (emit (ppc-lis 9 #x0D00))
    (emit (ppc-li 8 #x16))        ; W1C Y1|Y2 (0x06), keep IY1 (0x10)
    (emit (ppc-stw 8 #x04 9))     ; write HW_IPC_PPCCTRL (0x0D000004)
    (emit (ppc-lis 8 #x0D80))
    (emit (ppc-lis 9 #x4000))
    (emit (ppc-stw 9 #x30 8))     ; W1C HW_PPCIRQFLAG.IPC
    (emit (ppc-lwz 9 #x0C 12))    ; hw_ipc_cnt++
    (emit (ppc-addi 9 9 1))
    (emit (ppc-stw 9 #x0C 12))
    (patch-bc skip-ipc *asm-pc*))
  (patch-bc skip-hw *asm-pc*))

(emit #x4C000064)                 ; rfi

;; Assemble main Broadway PPC32 program at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 15 #x8000))
(emit (ppc-ori 15 15 #x6000))     ; r15 = IPC/data buffer VA 0x80006000
(emit (ppc-li 16 #x6000))         ; r16 = IPC req PA 0x00006000
(emit (ppc-lis 17 #xCD00))        ; r17 = Hollywood IPC MMIO VA 0xCD000000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 19 #xCC00))
(emit (ppc-ori 19 19 #x1000))     ; r19 = PE regs VA 0xCC001000
(emit (ppc-lis 20 #xCC00))
(emit (ppc-ori 20 20 #x3000))     ; r20 = PI regs VA 0xCC003000
(emit (ppc-lis 21 #xCD80))        ; r21 = Hollywood IRQ MMIO VA 0xCD800000

;; Enable HID2.LSQE + HID2.PSE (0xA0000000)
(emit (ppc-lis 4 #xA000))
(emit (ppc-mtspr 920 4))          ; mtspr HID2, r4

;; Unmask PE_INTRCTL (0x000F), HW_PPCIRQMASK (0x40000000), PI_INTMR (0x4600 = PE_TOK|PE_FIN|HW)
(emit (ppc-li 4 #x000F))
(emit (ppc-sth 4 #x0A 19))        ; PE_INTRCTL = 0x000F
(emit (ppc-lis 4 #x4000))
(emit (ppc-stw 4 #x34 21))        ; HW_PPCIRQMASK = 0x40000000 (IPC)
(emit (ppc-li 4 #x4600))
(emit (ppc-stw 4 #x04 20))        ; PI_INTMR = PE_TOKEN | PE_FINISH | HOLLYWOOD

;; Enable MSR.FP (0x2000) + MSR.EE (0x8000)
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #xA000))
(emit (ppc-mtmsr 4))

;; Part 1: Live PPC32 0x500 External Interrupts from GX PE (BP 0x48 + BP 0x45)
(emit (ppc-li 5 #x61))            ; BP load opcode
(emit (ppc-stb 5 #x00 18))
(emit (ppc-lis 4 #x4800))
(emit (ppc-ori 4 4 #x1770))       ; BP 0x48 = PE_TOKEN_INT_ID (0x1770)
(emit (ppc-stw 4 #x00 18))
(emit (ppc-stb 5 #x00 18))
(emit (ppc-lis 4 #x4500))         ; BP 0x45 = PE_DONE
(emit (ppc-stw 4 #x00 18))

;; Part 2: Live PPC32 0x500 External Interrupt from Hollywood IPC
(emit (ppc-li 22 0))
(emit (ppc-li 4 1))               ; cmd = IOS_Open (1)
(emit (ppc-stw 4 #x00 15))
(emit (ppc-stw 22 #x08 15))       ; fd = 0
(emit (ppc-li 4 #x6040))          ; path PA = 0x00006040
(emit (ppc-stw 4 #x0C 15))
(emit (ppc-stw 22 #x10 15))       ; mode = 0
(emit (ppc-stw 16 #x00 17))       ; HW_IPC_PPCMSG = req_pa
(emit (ppc-li 4 #x15))            ; X1 | Y1(W1C) | IY1
(emit (ppc-stw 4 #x04 17))        ; HW_IPC_PPCCTRL = 0x15 -> fires IPC 0x500 IRQ
(emit (ppc-lwz 4 #x04 17))        ; read HW_IPC_PPCCTRL after 0x500 acked it
(emit (ppc-stw 4 #x14 14))        ; save ipc_ctrl_after

;; Part 3: Live Broadway Paired-Singles SIMD Vertex Transform (psq_l / ps_madd / psq_st)
(emit (ppc-psq-l 1 #x80 15 0 0))  ; f1 = (2.0, 3.0)
(emit (ppc-psq-l 3 #x88 15 0 0))  ; f3 = (4.0, 5.0) (scale)
(emit (ppc-psq-l 2 #x90 15 0 0))  ; f2 = (1.5, 2.5) (bias)
(emit (ppc-ps-madd 4 1 3 2))      ; f4 = f1 * f3 + f2 = (9.5, 17.5)
(emit (ppc-psq-st 4 #x18 14 0 0)) ; store f4 pair to result+0x18 (0x80005018)

;; Completion marker + spin
(emit (ppc-lis 4 #xB177))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 #x20 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 with take-interrupt until done marker or step cap
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 400)
                   (/= (gc-read32 #x00005020) #xB177D00E))
        do (when (= (take-interrupt *cpu*) 0)
             (gc-step-one *cpu* 1))
           (setq steps (+ steps 1)))
  (let ((ctrl (gc-read32 #x00005014)))
    (format t "irq: pe-tok=~D tok=~A pe-fin=~D hw-ipc=~D~%"
            (gc-read32 #x00005000)
            (hex (gc-read32 #x00005004) 8)
            (gc-read32 #x00005008)
            (gc-read32 #x0000500C))
    (format t "ipc: fd=~A ctrl=~A ack=~D~%"
            (hex (gc-read32 #x00005010) 8)
            (hex ctrl 8)
            (if (and (= (logand ctrl #x06) 0)
                     (/= (logand ctrl #x10) 0))
                1 0))
    (format t "ps: x=~A y=~A~%"
            (hex (gc-read32 #x00005018) 8)
            (hex (gc-read32 #x0000501C) 8))
    (format t "done=~A unk=~D unmap=~D~%"
            (hex (gc-read32 #x00005020) 8)
            *io-unknown-count*
            *gc-unmapped*)
    (format t "batch177: done~%")))
