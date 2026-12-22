;;;; wii_hle_ppc_hw_gx_grand_milestone_batch210.lisp - Wii/GC HLE/MLE Grand Milestone Batch 210:
;;;;   Unified live Broadway PPC32 guest execution at VA 0x80010000 with a shared
;;;;   real-mode 0x500 External Interrupt handler driving all 4 stages in sequence:
;;;;     Stage 1 (Batch 206): XF perspective projection + W-divide, GENMODE
;;;;                          CULL_BACK / CULL_FRONT, strip/fan/line/point draws + EFB peeks.
;;;;     Stage 2 (Batch 207): EXI0 Slot A MemCard 128-byte DMA write/readback,
;;;;                          SI 4-channel poll & rumble mask, AI volume/48kHz/32kHz,
;;;;                          PI console type & MI protection/IRQ registers.
;;;;     Stage 3 (Batch 208): DI Inquiry + Read DMA catching DIINT (PI_INTSR bit 2)
;;;;                          in 0x500 handler, MEM2 cached/uncached alias (0x90100000/
;;;;                          0xD0100000), and Broadway SPR audit (PVR/HID0/HID2/L2CR/
;;;;                          DABR/DEC/TB).
;;;;     Stage 4 (Batch 209): EXI0 Dev1 RTC/SRAM read+write/IPL Font ROM (ROMDIS),
;;;;                          64-byte MEM1->ARAM->MEM1 DMA catching ARINT (PI_INTSR
;;;;                          bit 6) in 0x500 handler, and CP FIFO register readback.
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
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lhz (rd d ra)
  (logior (ash 40 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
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
(defun ppc-mfspr (rt spr)
  (let ((s (logior (ash (logand spr #x1F) 5) (logand (ash spr -5) #x1F))))
    (logior (ash 31 26) (ash (logand rt 31) 21) (ash s 11) (ash 339 1))))
(defun ppc-mtspr (spr rs)
  (let ((s (logior (ash (logand spr #x1F) 5) (logand (ash spr -5) #x1F))))
    (logior (ash 31 26) (ash (logand rs 31) 21) (ash s 11) (ash 467 1))))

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

;; GX WGP emitters (Stage 1)
(defun emit-bp (reg val)
  (let ((word (logior (ash (logand reg #xFF) 24) (logand val #xFFFFFF))))
    (emit (ppc-li 5 #x61))
    (emit (ppc-stb 5 0 18))
    (emit-li32 4 word)
    (emit (ppc-stw 4 0 18))))

(defun emit-xf (addr val)
  (emit (ppc-li 5 #x10))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-li 4 (logand addr #xFFFF)))
  (emit (ppc-stw 4 0 18))
  (emit-li32 4 val)
  (emit (ppc-stw 4 0 18)))

(defun emit-begin (op count)
  (emit (ppc-li 4 op))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 count))
  (emit (ppc-sth 4 0 18)))

(defun emit-vtx (x y z rgba)
  (emit (ppc-li 4 x))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 y))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 z))
  (emit (ppc-sth 4 0 18))
  (emit-li32 4 rgba)
  (emit (ppc-stw 4 0 18)))

(defun emit-peek-base-store (base-reg offset slot)
  (cond ((>= offset #x8000)
         (emit (ppc-ori 24 base-reg offset))
         (emit (ppc-lwz 4 0 24)))
        (t
         (emit (ppc-lwz 4 offset base-reg))))
  (emit (ppc-stw 4 (* 4 slot) 14)))

;; EXI emitters (Stage 2 & Stage 4)
(defun emit-exi-wr (base-reg val cr)
  (emit-li32 4 val)
  (emit (ppc-stw 4 #x10 base-reg))
  (emit (ppc-li 4 cr))
  (emit (ppc-stw 4 #x0C base-reg)))

(defun emit-exi-sel (base-reg)
  (emit (ppc-li 4 #x0080))
  (emit (ppc-stw 4 #x00 base-reg)))
(defun emit-exi-desel (base-reg)
  (emit (ppc-li 4 #x0008))
  (emit (ppc-stw 4 #x00 base-reg)))

(defun emit-exi-wr32 (val)
  (emit-li32 4 val)
  (emit (ppc-stw 4 #x10 18))
  (emit (ppc-li 4 #x35))
  (emit (ppc-stw 4 #x0C 18)))

(defun emit-exi-rd32 (res-off)
  (emit (ppc-li 4 #x31))
  (emit (ppc-stw 4 #x0C 18))
  (emit (ppc-lwz 4 #x10 18))
  (emit (ppc-stw 4 res-off 14)))

;; CP emitters (Stage 4)
(defun emit-cp-wr32 (off val)
  (emit (ppc-li 4 (logand val #xFFFF)))
  (emit (ppc-sth 4 off 20))
  (emit (ppc-li 4 (logand (ash val -16) #xFFFF)))
  (emit (ppc-sth 4 (+ off 2) 20)))

(defun emit-cp-rd32 (off res-off)
  (emit (ppc-lhz 4 off 20))
  (emit (ppc-lhz 5 (+ off 2) 20))
  (emit (ppc-sth 5 res-off 14))
  (emit (ppc-sth 4 (+ res-off 2) 14)))

;; Host GX pre-setup helpers (Stage 1)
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

(defun make-batch210-disc ()
  (let ((img (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0))
        (magic "WII208!!"))
    (dotimes (i (length magic))
      (setf (aref img (+ #x40 i)) (char-code (char magic i))))
    (dotimes (i 24)
      (setf (aref img (+ #x48 i)) (logand (+ #x80 (logxor i #x5A)) #xFF)))
    img))

;; ============================================================================
;; System Reset, Pre-Setup & Buffers
;; ============================================================================
(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)
(ref-hid-reset)
(exi-card-attach 0)

;; Mount synthetic 512-byte disc image with "WII208!!" at offset 0x40 (Stage 3)
(defparameter *b210-disc* (make-batch210-disc))
(ref-host-file-put "batch210.gcm" *b210-disc*)
(setq *ref-host-args* '("batch210.gcm"))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (di-mount-handle h #x200))

;; Zero result buffer (0x00005000..0x000051FF, 128 u32 words)
(dotimes (i 128)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Stage 2: 128-byte EXI MemCard source at 0x00180000, dest cleared at 0x00180200
(dotimes (i 32)
  (gc-write32 (+ #x00180000 (ash i 2))
              (logior #x20700000 (ash i 8) (logxor i #xA5)))
  (gc-write32 (+ #x00180200 (ash i 2)) 0))

;; Stage 3: clear DI DMA destination buffers 0x00190000..0x0019003F
(dotimes (i 16)
  (gc-write32 (+ #x00190000 (ash i 2)) 0))

;; Stage 4: seed 64 bytes in MEM1 0x001A0000 and zero dest 0x001A0100
(dotimes (i 64)
  (gc-write8 (+ #x001A0000 i) (logand (+ #xA0 (logxor i #x5A)) #xFF))
  (gc-write8 (+ #x001A0100 i) 0))

;; Stage 1: pre-setup GX pipeline state
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(gc-write16 #x0C001008 #x0002) ; PE alpha read mode 2

(dotimes (i 12) (xf-wgp1 i 0))
(xf-wgp1 0 #x3F800000)
(xf-wgp1 5 #x3F800000)
(xf-wgp1 10 #x3F800000)
(xf-wgp1 #x1018 #x00000000)
(xf-wgp1 #x101A #x3F800000)
(xf-wgp1 #x101B #x3F800000)
(xf-wgp1 #x101C #x3F800000)
(xf-wgp1 #x101D #x43AB0000) ; 342.0f
(xf-wgp1 #x101E #x43AB0000) ; 342.0f
(xf-wgp1 #x101F #x00000000) ; 0.0f
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100E 1)
(xf-wgp1 #x1010 1)
(xf-wgp1 #x1012 0)
(xf-wgp1 #x103F 0)

(bp-wgp #x59 #x02ACAB)
(bp-wgp #x20 #x156156)
(bp-wgp #x21 #x175165)
(bp-wgp #xF6 #x000004)
(bp-wgp #xF7 #x00000E)
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #x42 #x000000)
(bp-wgp #xF3 #x3F0000)
(bp-wgp #x00 #x000000)
(bp-wgp #x28 #x000000)
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)
(bp-wgp #x10 #x000000)
(bp-wgp #x22 #x001818)

(cp-wgp #x50 #x00002200)
(cp-wgp #x60 #x00000000)
(cp-wgp #x70 #x00016007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

(dotimes (y 16)
  (dotimes (x 32)
    (gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #x00000000)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; ============================================================================
;; Shared Real-Mode 0x500 External Interrupt Handler (uses r8..r12 only)
;;   DI  (PI_INTSR bit 2 = 0x0004): DISR->+0x68, PI_INTSR->+0x6C, cnt->+0x70
;;   DSP (PI_INTSR bit 6 = 0x0040): CSR->+0xD4,  PI_INTSR->+0xD8, cnt->+0xDC
;; ============================================================================
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))             ; r12 = result buffer PA 0x00005000
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))          ; r11 = PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))            ; r10 = PI_INTSR

;; Check DI (bit 2 = 0x0004)
(emit (ppc-andi-dot 9 10 #x0004))
(let ((skip-di (emit-beq)))
  (emit (ppc-stw 10 #x6C 12))          ; save PI_INTSR seen at +0x6C
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x6000))           ; r8 = DI regs PA 0x0C006000
  (emit (ppc-lwz 9 #x00 8))            ; r9 = DISR
  (emit (ppc-stw 9 #x68 12))           ; save DISR seen at +0x68
  (emit (ppc-li 9 #x18))               ; W1C TCINT(0x10), keep TCINTMASK(0x08)
  (emit (ppc-stw 9 #x00 8))
  (emit (ppc-lwz 9 #x70 12))           ; di-irq-cnt++ at +0x70
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x70 12))
  (patch-bc skip-di *asm-pc*))

;; Check DSP (bit 6 = 0x0040)
(emit (ppc-andi-dot 9 10 #x0040))
(let ((skip-dsp (emit-beq)))
  (emit (ppc-stw 10 #xD8 12))          ; save PI_INTSR seen at +0xD8
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x5000))           ; r8 = DSP regs PA 0x0C005000
  (emit (ppc-lhz 9 #x0A 8))            ; r9 = DSP_CSR
  (emit (ppc-stw 9 #xD4 12))           ; save DSP_CSR seen at +0xD4
  (emit (ppc-li 9 #x0864))             ; W1C ARINT(0x20), keep DSPInit|ARINTMSK|HALT
  (emit (ppc-sth 9 #x0A 8))
  (emit (ppc-lwz 9 #xDC 12))           ; ar-irq-cnt++ at +0xDC
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #xDC 12))
  (patch-bc skip-dsp *asm-pc*))

(emit #x4C000064)                      ; rfi

;; ============================================================================
;; Unified Live Broadway PPC32 Guest at VA 0x80010000 (PA 0x00010000)
;; ============================================================================
(setq *asm-pc* #x00010000)
(emit-li32 14 #x80005000)              ; r14 = result buffer VA 0x80005000

;; ----------------------------------------------------------------------------
;; Stage 1: GX Perspective + Culling + Strip/Fan/Line/Point (slots 0..9)
;; ----------------------------------------------------------------------------
(emit-li32 18 #xCC008000)              ; r18 = GX WGP VA
(emit (ppc-lis 22 #xC800))             ; r22 = EFB color base VA 0xC8000000

;; Perspective projection (XF 1026h = 0) & W-divide
(emit-xf #x1020 #x3F800000)
(emit-xf #x1021 #x00000000)
(emit-xf #x1022 #x3F800000)
(emit-xf #x1023 #x00000000)
(emit-xf #x1024 #xBF800000)
(emit-xf #x1025 #x00000000)
(emit-xf #x1026 #x00000000)
(emit-begin #x80 4)
(emit-vtx 0 0 -2 #xFF0000FF)
(emit-vtx 8 0 -2 #xFF0000FF)
(emit-vtx 8 8 -2 #xFF0000FF)
(emit-vtx 0 8 -2 #xFF0000FF)
(emit-peek-base-store 22 #x100C 0)     ; +0x00: EFB (3,1) -> FFFF0000
(emit-peek-base-store 22 #x5014 1)     ; +0x04: EFB (5,5) -> 00000000

;; Orthographic projection + CULL_BACK / CULL_FRONT
(emit-xf #x1024 #x3F800000)
(emit-xf #x1026 #x00000001)
(emit-bp #x00 #x004000)                ; CULL_BACK
(emit-begin #x90 3)
(emit-vtx 8 0 0 #x00FF00FF)
(emit-vtx 8 4 0 #x00FF00FF)
(emit-vtx 12 0 0 #x00FF00FF)
(emit-begin #x90 3)
(emit-vtx 12 0 0 #x00FF00FF)
(emit-vtx 16 0 0 #x00FF00FF)
(emit-vtx 12 4 0 #x00FF00FF)
(emit-peek-base-store 22 #x1024 2)     ; +0x08: EFB (9,1) -> 00000000
(emit-peek-base-store 22 #x1034 3)     ; +0x0C: EFB (13,1) -> FF00FF00

(emit-bp #x00 #x008000)                ; CULL_FRONT
(emit-begin #x90 3)
(emit-vtx 16 0 0 #x0000FFFF)
(emit-vtx 20 0 0 #x0000FFFF)
(emit-vtx 16 4 0 #x0000FFFF)
(emit-begin #x90 3)
(emit-vtx 20 0 0 #x0000FFFF)
(emit-vtx 20 4 0 #x0000FFFF)
(emit-vtx 24 0 0 #x0000FFFF)
(emit-peek-base-store 22 #x1044 4)     ; +0x10: EFB (17,1) -> 00000000
(emit-peek-base-store 22 #x1054 5)     ; +0x14: EFB (21,1) -> FF0000FF

;; Primitive assembly: strip (98h), fan (A0h), line (A8h), point (B8h)
(emit-bp #x00 #x000000)
(emit-begin #x98 4)
(emit-vtx 0 8 0 #xFFFF00FF)
(emit-vtx 4 8 0 #xFFFF00FF)
(emit-vtx 0 12 0 #xFFFF00FF)
(emit-vtx 4 12 0 #xFFFF00FF)
(emit-peek-base-store 22 #xB00C 6)     ; +0x18: EFB (3,11) -> FFFFFF00

(emit-begin #xA0 4)
(emit-vtx 8 8 0 #x00FFFFFF)
(emit-vtx 12 8 0 #x00FFFFFF)
(emit-vtx 12 12 0 #x00FFFFFF)
(emit-vtx 8 12 0 #x00FFFFFF)
(emit-peek-base-store 22 #xB024 7)     ; +0x1C: EFB (9,11) -> FF00FFFF

(emit-begin #xA8 2)
(emit-vtx 16 10 0 #xFF00FFFF)
(emit-vtx 20 10 0 #xFF00FFFF)
(emit-peek-base-store 22 #xA048 8)     ; +0x20: EFB (18,10) -> FFFF00FF

(emit-begin #xB8 1)
(emit-vtx 26 10 0 #xFFFFFFFF)
(emit-peek-base-store 22 #xA068 9)     ; +0x24: EFB (26,10) -> FFFFFFFF

;; ----------------------------------------------------------------------------
;; Stage 2: EXI MemCard DMA + SI 4-Port + AI Volume/Rate + PI/MI (+0x28..+0x65)
;; ----------------------------------------------------------------------------
(emit-li32 18 #xCC006800)              ; r18 = EXI0 regs
(emit-li32 19 #xCC006400)              ; r19 = SI regs
(emit-li32 20 #xCC006C00)              ; r20 = AI regs
(emit-li32 21 #xCC003000)              ; r21 = PI regs
(emit-li32 22 #xCC004000)              ; r22 = MI regs

;; EXI Slot A MemCard erase + 128-byte DMA write + readback
(emit-exi-sel 18)
(emit-exi-wr 18 #xF1000000 #x25)
(emit-exi-desel 18)

(emit-exi-sel 18)
(emit-exi-wr 18 #xF2000000 #x05)
(emit-exi-wr 18 #x00000000 #x35)
(emit-li32 4 #x00180000)
(emit (ppc-stw 4 #x04 18))
(emit (ppc-li 4 128))
(emit (ppc-stw 4 #x08 18))
(emit (ppc-li 4 #x07))
(emit (ppc-stw 4 #x0C 18))
(emit-exi-desel 18)

(emit-exi-sel 18)
(emit-exi-wr 18 #x52000000 #x05)
(emit-exi-wr 18 #x00000000 #x35)
(emit-li32 4 #x00180200)
(emit (ppc-stw 4 #x04 18))
(emit (ppc-li 4 128))
(emit (ppc-stw 4 #x08 18))
(emit (ppc-li 4 #x03))
(emit (ppc-stw 4 #x0C 18))
(emit-exi-desel 18)

(emit (ppc-lwz 4 #x00 18))
(emit (ppc-stw 4 #x28 14))             ; +0x28: EXI0_CSR
(emit-li32 5 #x80180200)
(emit (ppc-lwz 4 #x00 5))
(emit (ppc-stw 4 #x2C 14))             ; +0x2C: w0
(emit (ppc-lwz 4 #x7C 5))
(emit (ppc-stw 4 #x30 14))             ; +0x30: w31

;; SI 4-channel poll & rumble mask
(emit-li32 4 #x00400301)
(emit (ppc-stw 4 #x00 19))
(emit-li32 4 #x00400300)
(emit (ppc-stw 4 #x0C 19))
(emit-li32 4 #x00400301)
(emit (ppc-stw 4 #x18 19))
(emit-li32 4 #x00400300)
(emit (ppc-stw 4 #x24 19))

(emit (ppc-li 4 #x00F0))
(emit (ppc-stw 4 #x30 19))
(emit (ppc-lwz 4 #x30 19))
(emit (ppc-stw 4 #x34 14))             ; +0x34: SIPOLL

(emit-li32 4 #x40030100)
(emit (ppc-stw 4 #x80 19))
(emit-li32 4 #x00030801)
(emit (ppc-stw 4 #x34 19))
(emit (ppc-lwz 4 #x80 19))
(emit (ppc-stw 4 #x38 14))             ; +0x38: pad0

(emit-li32 4 #x40030000)
(emit (ppc-stw 4 #x80 19))
(emit-li32 4 #x00030803)
(emit (ppc-stw 4 #x34 19))
(emit (ppc-lwz 4 #x38 19))
(emit (ppc-stw 4 #x3C 14))             ; +0x3C: SISR before

(emit-li32 4 #x80080000)
(emit (ppc-stw 4 #x38 19))
(emit (ppc-lwz 4 #x38 19))
(emit (ppc-stw 4 #x40 14))             ; +0x40: SISR after

;; AI volume & 48kHz/32kHz sample rate
(emit-li32 4 #x000080C0)
(emit (ppc-stw 4 #x04 20))
(emit (ppc-lwz 4 #x04 20))
(emit (ppc-stw 4 #x44 14))             ; +0x44: AI_VR
(emit (ppc-li 4 96))
(emit (ppc-stw 4 #x0C 20))
(emit (ppc-lwz 4 #x0C 20))
(emit (ppc-stw 4 #x48 14))             ; +0x48: AI_IT
(emit (ppc-li 4 #x27))
(emit (ppc-stw 4 #x00 20))
(emit (ppc-lwz 4 #x00 20))
(emit (ppc-stw 4 #x4C 14))             ; +0x4C: AI_CR 48kHz
(emit (ppc-li 4 #x25))
(emit (ppc-stw 4 #x00 20))
(emit (ppc-lwz 4 #x00 20))
(emit (ppc-stw 4 #x50 14))             ; +0x50: AI_CR 32kHz

;; PI console type & MI registers
(emit (ppc-lwz 4 #x2C 21))
(emit (ppc-stw 4 #x54 14))             ; +0x54: PI_CONSOLE_TYPE
(emit (ppc-lwz 4 #x28 21))
(emit (ppc-stw 4 #x58 14))             ; +0x58: PI_UNKNOWN
(emit (ppc-lwz 4 #x30 21))
(emit (ppc-stw 4 #x5C 14))             ; +0x5C: PI_BUS_STRENGTH

(emit (ppc-li 4 #x1234))
(emit (ppc-sth 4 #x00 22))
(emit (ppc-lhz 4 #x00 22))
(emit (ppc-sth 4 #x60 14))             ; +0x60: MI_PROT0
(emit (ppc-li 4 #x0005))
(emit (ppc-sth 4 #x1C 22))
(emit (ppc-lhz 4 #x1C 22))
(emit (ppc-sth 4 #x62 14))             ; +0x62: MI_IMR
(emit (ppc-li 4 #xFFFF))
(emit (ppc-sth 4 #x1E 22))
(emit (ppc-lhz 4 #x1E 22))
(emit (ppc-sth 4 #x64 14))             ; +0x64: MI_ICR

;; ----------------------------------------------------------------------------
;; Stage 3: DI Disc DMA + DIINT 0x500 IRQ + MEM2 Alias + SPRs (+0x68..+0xD3)
;; ----------------------------------------------------------------------------
(emit-li32 18 #xCC003000)              ; r18 = PI regs
(emit-li32 19 #xCC006000)              ; r19 = DI regs
(emit-li32 20 #x90100000)              ; r20 = MEM2 cached VA
(emit-li32 21 #xD0100000)              ; r21 = MEM2 uncached VA

(emit-li32 4 #xFFFFFFFF)
(emit (ppc-stw 4 #x00 18))             ; W1C clear all PI_INTSR bits
(emit (ppc-li 4 #x04))
(emit (ppc-stw 4 #x04 18))             ; PI_INTMR = DI (bit 2)
(emit (ppc-li 4 #x08))
(emit (ppc-stw 4 #x00 19))             ; DISR = TCINTMASK (bit 3)
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))            ; MSR.EE = 1
(emit (ppc-mtmsr 4))

;; DI Inquiry (0x12) -> 32 bytes to MEM1 0x00190020
(emit-li32 4 #x12000000)
(emit (ppc-stw 4 #x08 19))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x0C 19))
(emit (ppc-li 4 #x20))
(emit (ppc-stw 4 #x10 19))
(emit-li32 4 #x00190020)
(emit (ppc-stw 4 #x14 19))
(emit (ppc-li 4 #x20))
(emit (ppc-stw 4 #x18 19))
(emit (ppc-li 4 #x03))
(emit (ppc-stw 4 #x1C 19))

(let ((wait-inq *asm-pc*))
  (emit (ppc-lwz 4 #x70 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-inq))

;; DI Read (0xA8) offset 0x40 -> 32 bytes to MEM1 0x00190000
(emit-li32 4 #xA8000000)
(emit (ppc-stw 4 #x08 19))
(emit (ppc-li 4 #x10))
(emit (ppc-stw 4 #x0C 19))
(emit (ppc-li 4 #x20))
(emit (ppc-stw 4 #x10 19))
(emit-li32 4 #x00190000)
(emit (ppc-stw 4 #x14 19))
(emit (ppc-li 4 #x20))
(emit (ppc-stw 4 #x18 19))
(emit (ppc-li 4 #x03))
(emit (ppc-stw 4 #x1C 19))

(let ((wait-rd *asm-pc*))
  (emit (ppc-lwz 4 #x70 14))
  (emit (ppc-cmpwi 4 2))
  (emit-bne-to wait-rd))

(emit (ppc-lwz 4 #x00 19))
(emit (ppc-stw 4 #x74 14))             ; +0x74: DISR after
(emit (ppc-lwz 4 #x00 18))
(emit (ppc-stw 4 #x78 14))             ; +0x78: PI_INTSR after
(emit (ppc-lwz 4 #x14 19))
(emit (ppc-stw 4 #x7C 14))             ; +0x7C: DIMAR
(emit (ppc-lwz 4 #x18 19))
(emit (ppc-stw 4 #x80 14))             ; +0x80: DILENGTH
(emit (ppc-lwz 4 #x1C 19))
(emit (ppc-stw 4 #x84 14))             ; +0x84: DICR
(emit-li32 22 #x80190000)
(emit (ppc-lwz 4 #x00 22))
(emit (ppc-stw 4 #x88 14))             ; +0x88: rd0
(emit (ppc-lwz 4 #x04 22))
(emit (ppc-stw 4 #x8C 14))             ; +0x8C: rd1
(emit (ppc-lwz 4 #x20 22))
(emit (ppc-stw 4 #x90 14))             ; +0x90: inq0
(emit (ppc-lwz 4 #x24 22))
(emit (ppc-stw 4 #x94 14))             ; +0x94: inq1

;; MEM2 cached/uncached alias
(emit-li32 4 #xB208FACE)
(emit (ppc-stw 4 #x00 20))
(emit (ppc-lwz 5 #x00 21))
(emit (ppc-stw 5 #x98 14))             ; +0x98: c2u

(emit-li32 4 #xCAFE2080)
(emit (ppc-stw 4 #x04 21))
(emit (ppc-lwz 5 #x04 20))
(emit (ppc-stw 5 #x9C 14))             ; +0x9C: u2c

(emit (ppc-mfspr 4 1011))
(emit (ppc-stw 4 #xA0 14))             ; +0xA0: HID4
(emit (ppc-mfspr 4 568))
(emit (ppc-stw 4 #xA4 14))             ; +0xA4: DBAT4U
(emit (ppc-mfspr 4 570))
(emit (ppc-stw 4 #xA8 14))             ; +0xA8: DBAT5U

;; Broadway SPRs
(emit-li32 4 #xDEADBEEF)
(emit (ppc-mtspr 287 4))
(emit (ppc-mfspr 4 287))
(emit (ppc-stw 4 #xAC 14))             ; +0xAC: PVR

(emit (ppc-mfspr 4 1008))
(emit (ppc-stw 4 #xB0 14))             ; +0xB0: HID0 reset
(emit-li32 4 #x00114464)
(emit (ppc-mtspr 1008 4))
(emit (ppc-mfspr 4 1008))
(emit (ppc-stw 4 #xB4 14))             ; +0xB4: HID0 after

(emit (ppc-mfspr 4 920))
(emit (ppc-stw 4 #xB8 14))             ; +0xB8: HID2 reset
(emit-li32 4 #xEFFFFFFF)
(emit (ppc-mtspr 920 4))
(emit (ppc-mfspr 4 920))
(emit (ppc-stw 4 #xBC 14))             ; +0xBC: HID2 after

(emit-li32 4 #x80000000)
(emit (ppc-mtspr 1017 4))
(emit (ppc-mfspr 4 1017))
(emit (ppc-stw 4 #xC0 14))             ; +0xC0: L2CR

(emit-li32 4 #x80005003)
(emit (ppc-mtspr 1013 4))
(emit (ppc-mfspr 4 1013))
(emit (ppc-stw 4 #xC4 14))             ; +0xC4: DABR

(emit-li32 4 #x00100000)
(emit (ppc-mtspr 22 4))
(emit (ppc-mfspr 4 22))
(emit (ppc-stw 4 #xC8 14))             ; +0xC8: DEC

(emit (ppc-li 4 0))
(emit (ppc-mtspr 285 4))
(emit (ppc-li 4 #x1000))
(emit (ppc-mtspr 284 4))
(emit (ppc-mfspr 4 268))
(emit (ppc-stw 4 #xCC 14))             ; +0xCC: TBL
(emit (ppc-mfspr 4 269))
(emit (ppc-stw 4 #xD0 14))             ; +0xD0: TBU

;; ----------------------------------------------------------------------------
;; Stage 4: EXI Dev1 SRAM/RTC + DSP ARAM DMA/ARINT + CP Regs (+0xD4..+0x11B)
;; ----------------------------------------------------------------------------
(emit-li32 17 #xCC003000)              ; r17 = PI regs
(emit-li32 18 #xCC006800)              ; r18 = EXI0 regs
(emit-li32 19 #xCC005000)              ; r19 = DSP regs
(emit-li32 20 #xCC000000)              ; r20 = CP regs

;; EXI Ch0 Dev1: RTC, initial SRAM, write SRAM, readback SRAM, Font ROM (ROMDIS)
(emit (ppc-li 4 #x2100))
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr32 #x20000000)
(emit-exi-rd32 #xE8)                   ; +0xE8: RTC
(emit (ppc-li 4 #x2000))
(emit (ppc-stw 4 #x00 18))

(emit (ppc-li 4 #x2100))
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr32 #x20000100)
(emit-exi-rd32 #xEC)                   ; +0xEC: SRAM0
(emit (ppc-li 4 #x2000))
(emit (ppc-stw 4 #x00 18))

(emit (ppc-li 4 #x2100))
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr32 #xA0000100)
(emit-exi-wr32 #xB209FACE)
(emit (ppc-li 4 #x2000))
(emit (ppc-stw 4 #x00 18))

(emit (ppc-li 4 #x2100))
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr32 #x20000100)
(emit-exi-rd32 #xF0)                   ; +0xF0: SRAM1
(emit (ppc-li 4 #x2000))
(emit (ppc-stw 4 #x00 18))

(emit (ppc-li 4 #x2100))
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr32 #x00100000)
(emit-exi-rd32 #xF4)                   ; +0xF4: Font ROM (ROMDIS)
(emit (ppc-li 4 #x2000))
(emit (ppc-stw 4 #x00 18))

;; DSP ARAM DMA (MEM1 0x001A0000 -> ARAM 0x00001000 -> MEM1 0x001A0100)
(emit-li32 4 #xFFFFFFFF)
(emit (ppc-stw 4 #x00 17))             ; W1C clear all PI_INTSR bits
(emit (ppc-li 4 #x40))
(emit (ppc-stw 4 #x04 17))             ; PI_INTMR = DSP (bit 6)
(emit (ppc-li 4 #x0844))
(emit (ppc-sth 4 #x0A 19))             ; DSP_CSR = DSPInit | ARINTMSK | HALT

(emit (ppc-li 4 #x001A))
(emit (ppc-sth 4 #x20 19))
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x22 19))
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x24 19))
(emit (ppc-li 4 #x1000))
(emit (ppc-sth 4 #x26 19))
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x28 19))
(emit (ppc-li 4 #x0040))
(emit (ppc-sth 4 #x2A 19))

(let ((wait-ar1 *asm-pc*))
  (emit (ppc-lwz 4 #xDC 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-ar1))

(emit (ppc-li 4 #x001A))
(emit (ppc-sth 4 #x20 19))
(emit (ppc-li 4 #x0100))
(emit (ppc-sth 4 #x22 19))
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x24 19))
(emit (ppc-li 4 #x1000))
(emit (ppc-sth 4 #x26 19))
(emit (ppc-li 4 #x8000))
(emit (ppc-sth 4 #x28 19))
(emit (ppc-li 4 #x0040))
(emit (ppc-sth 4 #x2A 19))

(let ((wait-ar2 *asm-pc*))
  (emit (ppc-lwz 4 #xDC 14))
  (emit (ppc-cmpwi 4 2))
  (emit-bne-to wait-ar2))

(emit (ppc-lhz 4 #x0A 19))
(emit (ppc-stw 4 #xE0 14))             ; +0xE0: DSP_CSR after
(emit (ppc-lwz 4 #x00 17))
(emit (ppc-stw 4 #xE4 14))             ; +0xE4: PI_INTSR after

;; CP Command Processor FIFO registers
(emit (ppc-lhz 4 #x00 20))
(emit (ppc-stw 4 #xF8 14))             ; +0xF8: CP_SR
(emit (ppc-li 4 0))
(emit (ppc-sth 4 #x02 20))

(emit-cp-wr32 #x20 #x00180000)
(emit-cp-wr32 #x24 #x0018FFE0)
(emit-cp-wr32 #x28 #x0000C000)
(emit-cp-wr32 #x2C #x00004000)
(emit-cp-wr32 #x30 #x00000080)
(emit-cp-wr32 #x34 #x00180100)
(emit-cp-wr32 #x38 #x00180080)
(emit-cp-wr32 #x3C #x00180200)

(emit-cp-rd32 #x20 #xFC)
(emit-cp-rd32 #x24 #x100)
(emit-cp-rd32 #x28 #x104)
(emit-cp-rd32 #x2C #x108)
(emit-cp-rd32 #x30 #x10C)
(emit-cp-rd32 #x34 #x110)
(emit-cp-rd32 #x38 #x114)
(emit-cp-rd32 #x3C #x118)

;; Completion marker + spin
(emit-li32 4 #xB210D00E)
(emit (ppc-stw 4 #x1F0 14))
(emit #x48000000)                      ; b 0

;; ============================================================================
;; Step Unified Live Broadway PPC32 Guest with take-interrupt + run-events
;; ============================================================================
(let ((steps 0)
      (exi-match 0)
      (di-match 0)
      (aram-match 0))
  (declare (type u32 steps exi-match di-match aram-match))
  (loop while (and (< steps 25000)
                   (/= (gc-read32 #x000051F0) #xB210D00E))
        do (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (dotimes (i 128)
    (when (= (gc-read8 (+ #x00180000 i)) (gc-read8 (+ #x00180200 i)))
      (setq exi-match (+ exi-match 1))))
  (dotimes (i 32)
    (when (= (gc-read8 (+ #x00190000 i)) (aref *b210-disc* (+ #x40 i)))
      (setq di-match (+ di-match 1))))
  (dotimes (i 64)
    (when (= (gc-read8 (+ #x001A0100 i)) (gc-read8 (+ #x001A0000 i)))
      (setq aram-match (+ aram-match 1))))
  (si-poll-field)
  (let* ((sisr-poll (si-read32 #x38))
         (in0h (si-read32 #x04))
         (sisr-after (si-read32 #x38))
         (dec-v (gc-read32 #x000050C8))
         (tbl-v (gc-read32 #x000050CC))
         (tbu-v (gc-read32 #x000050D0))
         (dec-ok (if (and (> dec-v 0) (<= dec-v #x00100000)) 1 0))
         (tb-ok (if (and (>= tbl-v #x1000) (= tbu-v 0)) 1 0)))
    ;; Stage 1 output
    (format t "gx-persp: in=~A out=~A~%"
            (hex (gc-read32 #x00005000) 8)
            (hex (gc-read32 #x00005004) 8))
    (format t "gx-cull: back-ccw=~A back-cw=~A front-cw=~A front-ccw=~A~%"
            (hex (gc-read32 #x00005008) 8)
            (hex (gc-read32 #x0000500C) 8)
            (hex (gc-read32 #x00005010) 8)
            (hex (gc-read32 #x00005014) 8))
    (format t "gx-prims: strip=~A fan=~A line=~A point=~A~%"
            (hex (gc-read32 #x00005018) 8)
            (hex (gc-read32 #x0000501C) 8)
            (hex (gc-read32 #x00005020) 8)
            (hex (gc-read32 #x00005024) 8))
    ;; Stage 2 output
    (format t "exi-dma: csr=~A match=~D/128 w0=~A w31=~A~%"
            (hex (gc-read32 #x00005028) 8)
            exi-match
            (hex (gc-read32 #x0000502C) 8)
            (hex (gc-read32 #x00005030) 8))
    (format t "si4: poll=~A pad0=~A rumble=~D sr=~A/~A vbl=~A/~A in0=~A~%"
            (hex (gc-read32 #x00005034) 8)
            (hex (gc-read32 #x00005038) 8)
            (aref *si-rumble* 0)
            (hex (gc-read32 #x0000503C) 8)
            (hex (gc-read32 #x00005040) 8)
            (hex sisr-poll 8)
            (hex sisr-after 8)
            (hex in0h 8))
    (format t "ai: vr=~A it=~D cr48=~A cr32=~A~%"
            (hex (gc-read32 #x00005044) 8)
            (gc-read32 #x00005048)
            (hex (gc-read32 #x0000504C) 8)
            (hex (gc-read32 #x00005050) 8))
    (format t "pi-mi: type=~A unk=~A bus=~A prot0=~A imr=~A icr=~A~%"
            (hex (gc-read32 #x00005054) 8)
            (hex (gc-read32 #x00005058) 8)
            (hex (gc-read32 #x0000505C) 8)
            (hex (gc-read16 #x00005060) 4)
            (hex (gc-read16 #x00005062) 4)
            (hex (gc-read16 #x00005064) 4))
    ;; Stage 3 output
    (format t "di: sr=~A/~A pi=~A/~A irq=~D mar=~A len=~A cr=~A match=~D/32~%"
            (hex (gc-read32 #x00005068) 8)
            (hex (gc-read32 #x00005074) 8)
            (hex (gc-read32 #x0000506C) 8)
            (hex (gc-read32 #x00005078) 8)
            (gc-read32 #x00005070)
            (hex (gc-read32 #x0000507C) 8)
            (hex (gc-read32 #x00005080) 8)
            (hex (gc-read32 #x00005084) 8)
            di-match)
    (format t "di-data: rd=~A~A inq=~A/~A~%"
            (hex (gc-read32 #x00005088) 8)
            (hex (gc-read32 #x0000508C) 8)
            (hex (gc-read32 #x00005090) 8)
            (hex (gc-read32 #x00005094) 8))
    (format t "mem2: c2u=~A u2c=~A hid4=~A dbat4u=~A dbat5u=~A~%"
            (hex (gc-read32 #x00005098) 8)
            (hex (gc-read32 #x0000509C) 8)
            (hex (gc-read32 #x000050A0) 8)
            (hex (gc-read32 #x000050A4) 8)
            (hex (gc-read32 #x000050A8) 8))
    (format t "spr: pvr=~A hid0=~A/~A hid2=~A/~A l2cr=~A dabr=~A dec-ok=~D tb-ok=~D~%"
            (hex (gc-read32 #x000050AC) 8)
            (hex (gc-read32 #x000050B0) 8)
            (hex (gc-read32 #x000050B4) 8)
            (hex (gc-read32 #x000050B8) 8)
            (hex (gc-read32 #x000050BC) 8)
            (hex (gc-read32 #x000050C0) 8)
            (hex (gc-read32 #x000050C4) 8)
            dec-ok
            tb-ok)
    ;; Stage 4 output
    (format t "exi: rtc=~A sram0=~A sram1=~A font=~A~%"
            (hex (gc-read32 #x000050E8) 8)
            (hex (gc-read32 #x000050EC) 8)
            (hex (gc-read32 #x000050F0) 8)
            (hex (gc-read32 #x000050F4) 8))
    (format t "aram: csr=~A/~A pi=~A/~A irq=~D match=~D/64~%"
            (hex (gc-read32 #x000050D4) 8)
            (hex (gc-read32 #x000050E0) 8)
            (hex (gc-read32 #x000050D8) 8)
            (hex (gc-read32 #x000050E4) 8)
            (gc-read32 #x000050DC)
            aram-match)
    (format t "cp: sr=~A base=~A end=~A hi=~A lo=~A dist=~A wptr=~A rptr=~A bp=~A~%"
            (hex (gc-read32 #x000050F8) 4)
            (hex (gc-read32 #x000050FC) 8)
            (hex (gc-read32 #x00005100) 8)
            (hex (gc-read32 #x00005104) 8)
            (hex (gc-read32 #x00005108) 8)
            (hex (gc-read32 #x0000510C) 8)
            (hex (gc-read32 #x00005110) 8)
            (hex (gc-read32 #x00005114) 8)
            (hex (gc-read32 #x00005118) 8))
    (format t "done=~A unk=~D unmap=~D~%"
            (hex (gc-read32 #x000051F0) 8)
            *io-unknown-count*
            *gc-unmapped*)
    (format t "batch210: done~%")))
