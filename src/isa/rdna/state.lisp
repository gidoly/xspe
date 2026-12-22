;;;; state.lisp - RDNA's architected state of one wave: SGPRs, VGPRs, EXEC, VCC, SCC, the PC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [RDNA2ISA] chapter 3, "Kernel State" (3.1 Table 2): a wave has 106
;;;; SGPRs (s0-s105) of 32 bits, up to 256 VGPRs (v0-v255) of 32 bits per
;;;; lane, a 64-bit EXEC mask and VCC (one bit per lane), SCC, M0, the
;;;; trap temporaries TTMP0-15, MODE, STATUS and TRAPSTS, and a 48-bit
;;;; byte-address PC. A wave runs 32 lanes (wave32) or 64 (wave64, 2.1):
;;;; wave32 ignores the upper halves of EXEC and VCC.
;;;;
;;;; The scalar file is indexed by the scalar operand code of the encodings
;;;; (13.1.1 Table 63, SSRC0): 0-105 the SGPRs, 106/107 VCC_LO/VCC_HI,
;;;; 108-123 TTMP0-15, 124 M0, 125 NULL, 126/127 EXEC_LO/EXEC_HI. So EXEC
;;;; and VCC live in the file (an S_MOV_B64 to EXEC is a write of two of its
;;;; registers) and NULL is its hard-wired zero (core's :zero: a write is
;;;; dropped, a read gives 0). The vector file holds lane L of VGPR N at
;;;; N * 64 + L (RDNA-VGPR-INDEX): 64 lanes whatever the wave size, a
;;;; wave32 uses the first 32.
;;;;
;;;; RDNA 3 and RDNA 4 (gfx11 and gfx12; a model's :gfx 11 or 12) exchange two
;;;; codes: NULL is 124 and M0 125 ([AMDMRISA]'s amdgpu_isa_rdna3.xml and
;;;; amdgpu_isa_rdna4.xml, the operands' predefined values; llvm-mc
;;;; -mcpu=gfx1100 and -mcpu=gfx1201 write s_mov_b32 s0, null as 7C 00 80 BE).
;;;; RDNA-GFX gives the model's generation, 10 when it says none.
;;;;
;;;; The state is the stub's: no instruction has semantics yet, so nothing
;;;; reads it but tests. Slots may be added, never renamed (docs/isa.md).
;;;; Instructions are one or two 32-bit little-endian dwords, followed by a
;;;; literal dword, a DPP/SDWA dword or MIMG's extra address dwords
;;;; (defrdna.lisp); the core's step moves NPC by 4 (defcontrol), so a
;;;; step function will add what the format takes.

(in-package :isa.rdna)

(defisa rdna :width 96 :endian :little :state rdna :insn-bytes :variable
  :doc "AMD RDNA / GFX9-GFX12 shader ISA (32/64/96-bit microcode formats normalized to low 96 bits)")

(defconstant +rdna-lanes+ 64)           ; lanes of a wave64 (a wave32 uses the first 32)
(defconstant +rdna-vgprs+ 256)          ; v0-v255

(defstruct (rdna (:conc-name rdna-))
  (sgpr (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (vgpr (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16384)))
  (scc 0 :type (unsigned-byte 1))       ; the scalar condition code (3.8)
  (wave64 0 :type (unsigned-byte 1))    ; 1: a wave64, 0: a wave32 (2.1)
  (mode 0 :type (unsigned-byte 32))     ; MODE (3.5): rounding, denormals, exceptions
  (status 0 :type (unsigned-byte 32))   ; STATUS (3.4), read-only to the shader
  (trapsts 0 :type (unsigned-byte 32))  ; TRAPSTS (3.10.1)
  (pc 0 :type (unsigned-byte 64))       ; the instruction being executed (48 bits used)
  (npc 0 :type (unsigned-byte 64))      ; the next one (a taken branch writes it)
  (exc 0 :type (unsigned-byte 8)))      ; a pending exception, polled by the run loop

;;; scalar operand codes ([RDNA2ISA] 13.1.1 Table 63 for SSRC0, 13.3.1 Table
;;; 75 for the vector SRC0's nine bits, of which 256-511 are v0-v255)
(defconstant +src-vcc-lo+ 106)
(defconstant +src-vcc-hi+ 107)
(defconstant +src-ttmp0+ 108)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rdna-gfx ()
    "the build's RDNA model's generation: its :gfx, 9 (GCN 5 / Vega), 10 (RDNA 1 and 2, default), 11 (RDNA 3), 12 (RDNA 4)"
    (getf (find-model (isa-model 'rdna)) :gfx 10))
  (defun rdna-wave-size ()
    "the build's model's default wavefront width (64 on gfx9, 32 on gfx10+)"
    (getf (find-model (isa-model 'rdna)) :wave 32)))

(defmacro rdna-def-m0-null ()
  (cond ((>= (rdna-gfx) 11)
         `(progn (defconstant +src-m0+ 125) (defconstant +src-null+ 124) (defconstant +src-saddr-off+ 124)))
        ((< (rdna-gfx) 10)
         `(progn (defconstant +src-m0+ 124) (defconstant +src-null+ 125) (defconstant +src-saddr-off+ 127)))
        (t
         `(progn (defconstant +src-m0+ 124) (defconstant +src-null+ 125) (defconstant +src-saddr-off+ 125)))))
(rdna-def-m0-null)
(defconstant +src-exec-lo+ 126)
(defconstant +src-exec-hi+ 127)
(defconstant +src-zero+ 128)            ; 129-192: 1 to 64, 193-208: -1 to -16
(defconstant +src-dpp8+ 233)            ; VOP1/2/C src0: a DPP8 dword follows
(defconstant +src-dpp8fi+ 234)          ; the same, fetching inactive lanes
(defconstant +src-sdwa+ 249)            ; an SDWA dword follows
(defconstant +src-dpp16+ 250)           ; a DPP16 dword follows
(defconstant +src-vccz+ 251)
(defconstant +src-execz+ 252)
(defconstant +src-scc+ 253)
(defconstant +src-literal+ 255)         ; a 32-bit literal dword follows
(defconstant +src-vgpr0+ 256)

;;; pending exceptions (rdna-exc)
(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)           ; no instruction of the description has this encoding

(defmacro rdna-vgpr-index (n lane) `(+ (* ,n +rdna-lanes+) ,lane))

(defmacro rdna-def-regs ()
  `(defregs rdna
     (sgpr :count 128 :width 32 :zero ,(if (>= (rdna-gfx) 11) 124 125) :role :gpr :slot rdna-sgpr
           :doc "the scalar operand space 0-127: s0-s105, VCC, TTMP0-15, M0 and NULL (124 and 125; gfx11/12 the other way), EXEC")
     (vgpr :count 16384 :width 32 :slot rdna-vgpr :doc "lane L of v N at N * 64 + L")
     (scc :width 1)
     (wave64 :width 1)
     (mode :width 32)
     (status :width 32)
     (trapsts :width 32)))
(rdna-def-regs)
(defexceptions rdna :place (rdna-exc cpu) :kinds ((:illegal +exc-illegal+)))
;; branches are relative to the next instruction, in dwords (3.2; SOPP's
;; target is PC + 4 + SIMM16 * 4); the PC is a 48-bit byte address
(defcontrol rdna :pc (rdna-pc cpu) :npc (rdna-npc cpu) :addr-width 48 :align 4 :insn-bytes 4 :rel-base :next)
;; little-endian (chapter 13, "Endian Order"); the core memory takes
;; addresses modulo 2^32 (docs/isa.md, "As a guest")
(defmem rdna :order :le :addr-width 64)
