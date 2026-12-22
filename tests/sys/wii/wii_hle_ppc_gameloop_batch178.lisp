;;;; wii_hle_ppc_gameloop_batch178.lisp - Wii/GC HLE/MLE Batch 178:
;;;;   Live Broadway PPC32 mini game-loop frame: PPC32 guest enables MSR.EE,
;;;;   arms DEC (0x900), submits a live 0x80 QUAD to WGP (0xCC008000), triggers
;;;;   PE_TOKEN + PE_FINISH (0x500 IRQs), peeks the rendered EFB pixel directly
;;;;   from 0xC8005014, executes BP 0x52 EFB-to-XFB copy to MEM1 0x00200000,
;;;;   reads back a non-zero YUYV word from 0x80200000, reads SI channel 0
;;;;   button state from SIC0INBUFH (0xCC006404), and writes done marker.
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
(defun ppc-mfmsr (rd)
  (logior #x7C0000A6 (ash (logand rd 31) 21)))
(defun ppc-mtmsr (rs)
  (logior #x7C000124 (ash (logand rs 31) 21)))
(defun ppc-mtspr (spr rs)
  (logior #x7C0003A6
          (ash (logand rs 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))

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

(defun emit-bp (reg val)
  (emit (ppc-li 5 #x61))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-lis 4 (logior (ash (logand reg #xFF) 8) (logand (ash val -16) #xFF))))
  (emit (ppc-ori 4 4 (logand val #xFFFF)))
  (emit (ppc-stw 4 0 18)))

(defun emit-vtx (x y z rgba)
  (emit (ppc-li 4 x))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 y))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 z))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-lis 4 (logand (ash rgba -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand rgba #xFFFF)))
  (emit (ppc-stw 4 0 18)))

(defun cp-wgp (reg val)
  (gc-write8 #x0C008000 #x08)
  (gc-write8 #x0C008000 (logand reg #xFF))
  (gc-write32 #x0C008000 (logand val #xFFFFFFFF))
  nil)

(defun xf-wgp1 (addr val)
  (gc-write8 #x0C008000 #x10)
  (gc-write16 #x0C008000 0)
  (gc-write16 #x0C008000 (logand addr #xFFFF))
  (gc-write32 #x0C008000 (logand val #xFFFFFFFF))
  nil)

(defun bp-wgp (reg val)
  (gc-write8 #x0C008000 #x61)
  (gc-write32 #x0C008000 (logior (ash (logand reg #xFF) 24) (logand val #xFFFFFF)))
  nil)

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80004000)
(dol-boot)

;; Zero result buffer (0x5000..0x50FF) and XFB header (0x200000..0x2003FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 256)
  (gc-write32 (+ #x00200000 (ash i 2)) 0))

;; Pre-setup GX pipeline state (ortho, viewport, scissor, TEV, VAT/VCD)
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(gc-write16 #x0C001008 #x0002) ; PE alpha read mode 2

;; Identity position matrix 0
(dotimes (i 12) (xf-wgp1 i 0))
(xf-wgp1 0 #x3F800000)
(xf-wgp1 5 #x3F800000)
(xf-wgp1 10 #x3F800000)
(xf-wgp1 #x1018 0)

;; Ortho projection: clip = eye, w = 1.0
(xf-wgp1 #x1020 #x3F800000)
(xf-wgp1 #x1021 0)
(xf-wgp1 #x1022 #x3F800000)
(xf-wgp1 #x1023 0)
(xf-wgp1 #x1024 #x3F800000)
(xf-wgp1 #x1025 0)
(xf-wgp1 #x1026 1)

;; Viewport: screen = (clip.x + 342 - 342, clip.y + 342 - 342, clip.z)
(xf-wgp1 #x101A #x3F800000)
(xf-wgp1 #x101B #x3F800000)
(xf-wgp1 #x101C #x3F800000)
(xf-wgp1 #x101D #x43AB0000)
(xf-wgp1 #x101E #x43AB0000)
(xf-wgp1 #x101F 0)

;; Color channel 0: unlit vertex color
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100E 1)
(xf-wgp1 #x1010 1)

;; Scissor [0..15] x [0..15], offset (171, 171) -> (0, 0)
(bp-wgp #x59 #x02ACAB)
(bp-wgp #x20 #x156156)
(bp-wgp #x21 #x165165)

;; Genmode (1 TEV stage, no cull), PE_CONTROL, ZMODE, blend, alpha compare
(bp-wgp #x00 #x000000)
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #xF3 #x3F0000)

;; TEV stage 0: pass-through RAS0 with identity swap table 0
(bp-wgp #x28 #x000000)
(bp-wgp #xF6 #x000004)
(bp-wgp #xF7 #x00000E)
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)

;; VAT 0: pos XYZ s16 shift 0, col0 RGBA8; VCD_LO: pos=direct, col0=direct
(cp-wgp #x50 #x00002200)
(cp-wgp #x60 #x00000000)
(cp-wgp #x70 #x00014007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Pre-clear EFB depth [0..15] x [0..15] to #x00FFFFFF
(dotimes (y 16)
  (dotimes (x 16)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Seed SI channel 0 with A (south, bit 14) + B (west, bit 15) pressed and poll
(lib::ref-hid-set 0 (logior (ash 1 14) (ash 1 15)) 0 0 0 0 0 0)
(gc-write32 #x0C006430 #x80)
(si-poll-field)

;; Install real-mode 0x900 Decrementer handler
(setq *asm-pc* #x00000900)
(emit (ppc-li 12 #x5000))        ; r12 = result buffer PA 0x00005000
(emit (ppc-lwz 9 #x00 12))       ; dec_cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x00 12))
(emit (ppc-lis 9 #x7FFF))
(emit (ppc-ori 9 9 #xFFFF))      ; r9 = 0x7FFFFFFF (disarm next DEC)
(emit (ppc-mtspr 22 9))          ; mtspr DEC(22), r9
(emit #x4C000064)                ; rfi

;; Install real-mode 0x500 External Interrupt handler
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
  (emit (ppc-stw 9 #x08 12))      ; save pe_tok_val at +0x08
  (emit (ppc-li 9 #x0007))        ; W1C token status (bit 2), keep enables
  (emit (ppc-sth 9 #x0A 8))       ; write PE_INTRCTL
  (emit (ppc-lwz 9 #x04 12))      ; pe_tok_cnt++ at +0x04
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x04 12))
  (patch-bc skip-tok *asm-pc*))

;; Check PE_FINISH (bit 10 = 0x0400)
(emit (ppc-andi-dot 9 10 #x0400))
(let ((skip-fin (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x1000))     ; r8 = PE regs PA 0x0C001000
  (emit (ppc-li 9 #x000B))        ; W1C finish status (bit 3), keep enables
  (emit (ppc-sth 9 #x0A 8))       ; write PE_INTRCTL
  (emit (ppc-lwz 9 #x0C 12))      ; pe_fin_cnt++ at +0x0C
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x0C 12))
  (patch-bc skip-fin *asm-pc*))

(emit #x4C000064)                ; rfi

;; Assemble main Broadway PPC32 mini game-loop at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 19 #xCC00))
(emit (ppc-ori 19 19 #x1000))     ; r19 = PE regs VA 0xCC001000
(emit (ppc-lis 20 #xCC00))
(emit (ppc-ori 20 20 #x3000))     ; r20 = PI regs VA 0xCC003000
(emit (ppc-lis 21 #xCC00))
(emit (ppc-ori 21 21 #x6400))     ; r21 = SI regs VA 0xCC006400
(emit (ppc-lis 22 #xC800))
(emit (ppc-ori 22 22 #x5014))     ; r22 = EFB pixel (5, 5) uncached VA 0xC8005014
(emit (ppc-lis 23 #x8020))        ; r23 = XFB VA 0x80200000

;; 1. Unmask PE_INTRCTL (0x000F), PI_INTMR (0x0600), enable MSR.EE, arm DEC=40
(emit (ppc-li 4 #x000F))
(emit (ppc-sth 4 #x0A 19))        ; PE_INTRCTL = 0x000F
(emit (ppc-li 4 #x0600))
(emit (ppc-stw 4 #x04 20))        ; PI_INTMR = PE_TOKEN | PE_FINISH
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))       ; MSR.EE = 1
(emit (ppc-mtmsr 4))
(emit (ppc-li 4 40))
(emit (ppc-mtspr 22 4))           ; mtdec 40

;; 2. Submit live 0x80 QUAD (#x4080C0FF at [0..10]x[0..10], z=50) to WGP
(emit (ppc-li 4 #x80))
(emit (ppc-stb 4 0 18))           ; GX_QUADS
(emit (ppc-li 4 4))
(emit (ppc-sth 4 0 18))           ; 4 vertices
(emit-vtx 0  0  50 #x4080C0FF)
(emit-vtx 10 0  50 #x4080C0FF)
(emit-vtx 10 10 50 #x4080C0FF)
(emit-vtx 0  10 50 #x4080C0FF)

;; Emit BP 0x48 (PE_TOKEN_INT_ID = 0x1780) and BP 0x45 (PE_DONE)
(emit-bp #x48 #x001780)
(emit-bp #x45 #x000000)

;; 3. Read rendered EFB pixel directly via lwz from 0xC8005014 -> FF4080C0
(emit (ppc-lwz 4 0 22))
(emit (ppc-stw 4 #x10 14))

;; 4. Trigger BP 0x52 EFB-to-XFB copy to MEM1 0x00200000 and read YUYV word
(emit-bp #x49 #x000000)           ; src (x0=0, y0=0)
(emit-bp #x4A #x003C0F)           ; w-1=15, h-1=15
(emit-bp #x4B #x010000)           ; dest=0x00200000 >> 5
(emit-bp #x4D #x000001)           ; stride=1 (32 bytes/row)
(emit-bp #x4E #x000000)           ; yscale=0 (1:1)
(emit-bp #x52 #x004000)           ; copy to XFB (bit 14 = 1)
(emit (ppc-lwz 4 0 23))           ; read YUYV word from 0x80200000
(emit (ppc-stw 4 #x14 14))

;; 5. Read SI channel 0 status (SIC0INBUFH at 0xCC006404)
(emit (ppc-lwz 4 #x04 21))
(emit (ppc-stw 4 #x18 14))

;; 6. Completion marker + spin
(emit (ppc-lis 4 #xB178))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 #x1C 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 with take-interrupt + run-events until done and DEC fired
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 1000)
                   (or (/= (gc-read32 #x0000501C) #xB178D00E)
                       (= (gc-read32 #x00005000) 0)))
        do (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (let ((xfb (gc-read32 #x00005014)))
    (format t "irq: dec-cnt=~D pe-tok=~D tok=~A pe-fin=~D~%"
            (gc-read32 #x00005000)
            (gc-read32 #x00005004)
            (hex (gc-read32 #x00005008) 8)
            (gc-read32 #x0000500C))
    (format t "gfx: efb=~A xfb-nz=~D~%"
            (hex (gc-read32 #x00005010) 8)
            (if (/= xfb 0) 1 0))
    (format t "si: btn=~A~%"
            (hex (gc-read32 #x00005018) 8))
    (format t "done=~A unk=~D unmap=~D~%"
            (hex (gc-read32 #x0000501C) 8)
            *io-unknown-count*
            *gc-unmapped*)
    (format t "batch178: done~%")))
