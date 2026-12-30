;;;; vldst.lisp - A64 loads and stores of the SIMD and FP registers: LDR, STR, LDP, STP in every addressing form, LD1-LD4, ST1-ST4, LD1R-LD4R.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As ldst.lisp: the Sail of gen/stubs.lisp ([SCARLETNX]'s a64.sail, from
;;;; [SAILARM]: execute_aarch64_instrs_memory_single_simdfp_*,
;;;; _pair_simdfp_*, _literal_simdfp, _vector_multiple_*, _vector_single_*)
;;;; in the normalized vocabulary, with nx.sail's fixups (little-endian
;;;; data, no alignment fault, a CONSTRAINED UNPREDICTABLE encoding run as
;;;; it is written). A register of B, H, S, D or Q (8 to 128 bits) is written
;;;; whole: the bits above the access are cleared (set-v).
;;;;
;;;; A single register's size is opc<1>:size (bit 23 and bits 31-30): B H S
;;;; D for opc<1> 0 and size 0 to 3, Q for opc<1> 1 and size 0 (else
;;;; undefined); bit 23 is fixed per instruction (DEFA64X): -BHSD and -Q. A
;;;; pair's opc is S, D or Q (11 undefined), as the literal's.
;;;;
;;;; LD1-LD4 and ST1-ST4 (multiple structures): opcode (bits 15-12) gives
;;;; the registers (rpt) and the structure's elements (selem); element e of
;;;; register t + s (modulo 32) of each structure is at offs = ((r * elements
;;;; + e) * selem + s) * ebytes. A load writes each register at the
;;;; datasize (Q: 64 or 128 bits). The single structure forms (opcode<2:1>,
;;;; bits 15-14: B, H, S or D by size) read or write one lane and keep the
;;;; rest of each register; LDxR (load and replicate) fills every lane. The
;;;; post-indexed forms add Xm, or for Rm 31 the bytes moved.

(in-package :isa.a64)

;; an access of BITS (8 to 128) bits of a V register: LOAD into Vt, else store
(defmacro vxfer (load bits reg addr)
  (if load `(set-v ,reg ,bits (mem ,bits ,addr)) `(set-mem ,bits ,addr (vget ,reg ,bits))))

;; the address, the access, the write-back: as ldst.lisp's LDST1
(defmacro vldst1 (load bits offset mode)
  `(let* ((base (xreg-sp rn 64))
          (off ,offset)
          (addr ,(if (eq mode :post) 'base '(wrap 64 (+ base off)))))
     (vxfer ,load ,bits rt addr)
     ,@(ecase mode
         (:offset nil)
         (:pre '((set-x-sp rn 64 addr)))
         (:post '((set-x-sp rn 64 (wrap 64 (+ addr off))))))))

;; (by-vsize body...): opc<1> 0: BODY for size 0 to 3, VBITS 8 << size and
;; VSCALE size in it
(defmacro by-vsize (&body body)
  `(case size
     ,@(loop for s below 4 collect `(,s ,@(sublis (list (cons 'vbits (ash 8 s)) (cons 'vscale s)) body)))))
;; opc<1> 1: Q, size 0, else undefined
(defmacro by-qsize (&body body)
  `(if (/= size 0) (raise :illegal) (progn ,@(sublis '((vbits . 128) (vscale . 4)) body))))

;;; ---- one register: post-, pre-indexed, unsigned offset, unscaled, register offset ------
;;; (defvldst name base load) defines NAME-BHSD-POST ... NAME-Q-REG on the
;;; encodings BASE-IMM-FPSIMD (post), BASE-IMM-FPSIMD-PRE-IDX,
;;; BASE-IMM-FPSIMD-IMMEDIATE-UNSIGNED, UNSCALED and REG
;; [a64.sail] execute_aarch64_instrs_memory_single_simdfp_immediate_signed_post_idx,
;; _pre_idx, _immediate_unsigned, _immediate_signed_offset_normal, _register
(defa64x ldr-v-bhsd-post ldr-imm-fpsimd ((23 0)) (:doc "ldr-v bhsd, post-indexed") (by-vsize (vldst1 t vbits (sext 9 imm9) :post)))
(defa64x ldr-v-bhsd-pre ldr-imm-fpsimd-pre-idx ((23 0)) (:doc "ldr-v bhsd, pre-indexed") (by-vsize (vldst1 t vbits (sext 9 imm9) :pre)))
(defa64x ldr-v-bhsd-uimm ldr-imm-fpsimd-immediate-unsigned ((23 0)) (:doc "ldr-v bhsd, unsigned offset") (by-vsize (vldst1 t vbits (ash imm12 vscale) :offset)))
(defa64x ldr-v-bhsd-unscaled ldur-fpsimd ((23 0)) (:doc "ldr-v bhsd, unscaled") (by-vsize (vldst1 t vbits (sext 9 imm9) :offset)))
(defa64x ldr-v-bhsd-reg ldr-reg-fpsimd ((23 0)) (:doc "ldr-v bhsd, register offset") (by-vsize (unless-reg-option (vldst1 t vbits (reg-offset vscale) :offset))))
(defa64x ldr-v-q-post ldr-imm-fpsimd ((23 1)) (:doc "ldr-v q, post-indexed") (by-qsize (vldst1 t vbits (sext 9 imm9) :post)))
(defa64x ldr-v-q-pre ldr-imm-fpsimd-pre-idx ((23 1)) (:doc "ldr-v q, pre-indexed") (by-qsize (vldst1 t vbits (sext 9 imm9) :pre)))
(defa64x ldr-v-q-uimm ldr-imm-fpsimd-immediate-unsigned ((23 1)) (:doc "ldr-v q, unsigned offset") (by-qsize (vldst1 t vbits (ash imm12 vscale) :offset)))
(defa64x ldr-v-q-unscaled ldur-fpsimd ((23 1)) (:doc "ldr-v q, unscaled") (by-qsize (vldst1 t vbits (sext 9 imm9) :offset)))
(defa64x ldr-v-q-reg ldr-reg-fpsimd ((23 1)) (:doc "ldr-v q, register offset") (by-qsize (unless-reg-option (vldst1 t vbits (reg-offset vscale) :offset))))
(defa64x str-v-bhsd-post str-imm-fpsimd ((23 0)) (:doc "str-v bhsd, post-indexed") (by-vsize (vldst1 nil vbits (sext 9 imm9) :post)))
(defa64x str-v-bhsd-pre str-imm-fpsimd-pre-idx ((23 0)) (:doc "str-v bhsd, pre-indexed") (by-vsize (vldst1 nil vbits (sext 9 imm9) :pre)))
(defa64x str-v-bhsd-uimm str-imm-fpsimd-immediate-unsigned ((23 0)) (:doc "str-v bhsd, unsigned offset") (by-vsize (vldst1 nil vbits (ash imm12 vscale) :offset)))
(defa64x str-v-bhsd-unscaled stur-fpsimd ((23 0)) (:doc "str-v bhsd, unscaled") (by-vsize (vldst1 nil vbits (sext 9 imm9) :offset)))
(defa64x str-v-bhsd-reg str-reg-fpsimd ((23 0)) (:doc "str-v bhsd, register offset") (by-vsize (unless-reg-option (vldst1 nil vbits (reg-offset vscale) :offset))))
(defa64x str-v-q-post str-imm-fpsimd ((23 1)) (:doc "str-v q, post-indexed") (by-qsize (vldst1 nil vbits (sext 9 imm9) :post)))
(defa64x str-v-q-pre str-imm-fpsimd-pre-idx ((23 1)) (:doc "str-v q, pre-indexed") (by-qsize (vldst1 nil vbits (sext 9 imm9) :pre)))
(defa64x str-v-q-uimm str-imm-fpsimd-immediate-unsigned ((23 1)) (:doc "str-v q, unsigned offset") (by-qsize (vldst1 nil vbits (ash imm12 vscale) :offset)))
(defa64x str-v-q-unscaled stur-fpsimd ((23 1)) (:doc "str-v q, unscaled") (by-qsize (vldst1 nil vbits (sext 9 imm9) :offset)))
(defa64x str-v-q-reg str-reg-fpsimd ((23 1)) (:doc "str-v q, register offset") (by-qsize (unless-reg-option (vldst1 nil vbits (reg-offset vscale) :offset))))

;;; ---- pairs ---------------------------------------------------------------------------------
;; [a64.sail] execute_aarch64_instrs_memory_pair_simdfp_*: opc 00 S, 01 D,
;; 10 Q, 11 undefined; Vt at the address, Vt2 after it; the offset imm7
;; scaled by the size. LDNP and STNP are the offset form (no hint is kept)
(defmacro vldst2 (load mode)
  `(case opc
     ,@(loop for o below 3
             collect
             (let ((bits (ash 32 o)) (bytes (ash 4 o)))
               `(,o (let* ((base (xreg-sp rn 64))
                           (off (ash (sext 7 imm7) ,(+ 2 o)))
                           (addr ,(if (eq mode :post) 'base '(wrap 64 (+ base off)))))
                      ,(if load
                           `(let ((data1 (mem ,bits addr)) (data2 (mem ,bits (wrap 64 (+ addr ,bytes)))))
                              (set-v rt ,bits data1)
                              (set-v rt2 ,bits data2))
                           `(let ((data1 (vget rt ,bits)) (data2 (vget rt2 ,bits)))
                              (set-mem ,bits addr data1)
                              (set-mem ,bits (wrap 64 (+ addr ,bytes)) data2)))
                      ,@(ecase mode
                          (:offset nil)
                          (:pre '((set-x-sp rn 64 addr)))
                          (:post '((set-x-sp rn 64 (wrap 64 (+ addr off))))))))))
     (t (raise :illegal))))
(defa64 ldp-fpsimd (:doc "ldp (simd&fp), post-indexed") (vldst2 t :post))
(defa64 ldp-fpsimd-pre-idx (:doc "ldp (simd&fp), pre-indexed") (vldst2 t :pre))
(defa64 ldp-fpsimd-simdfp-offset (:doc "ldp (simd&fp), signed offset") (vldst2 t :offset))
(defa64 ldnp-fpsimd (:doc "ldnp (simd&fp)") (vldst2 t :offset))
(defa64 stp-fpsimd (:doc "stp (simd&fp), post-indexed") (vldst2 nil :post))
(defa64 stp-fpsimd-pre-idx (:doc "stp (simd&fp), pre-indexed") (vldst2 nil :pre))
(defa64 stp-fpsimd-simdfp-offset (:doc "stp (simd&fp), signed offset") (vldst2 nil :offset))
(defa64 stnp-fpsimd (:doc "stnp (simd&fp)") (vldst2 nil :offset))

;;; ---- literal ---------------------------------------------------------------------------------
;; [a64.sail] execute_aarch64_instrs_memory_literal_simdfp: opc 00 S, 01 D, 10 Q
(defa64 ldr-lit-fpsimd (:doc "ldr (literal, simd&fp)")
  (let ((addr (pc-rel (sext 21 (ash imm19 2)))))
    (case opc
      (0 (set-v rt 32 (mem 32 addr)))
      (1 (set-v rt 64 (mem 64 addr)))
      (2 (set-v rt 128 (mem 128 addr)))
      (t (raise :illegal)))))

;;; ---- LD1-LD4, ST1-ST4 (multiple structures) -------------------------------------------------
;; [a64.sail] execute_aarch64_instrs_memory_vector_multiple_no_wb, _post_inc:
;; RPT registers of SELEM-element structures; size 11 with Q 0 is undefined
;; but for LD1 and ST1. For SELEM 1 (LD1/ST1) in little-endian mode the RPT
;; registers are contiguous 64-bit (Q 0) or 128-bit (Q 1) transfers regardless
;; of SIZE. The hot post-indexed forms (LD1 1/2-reg, ST1 1-reg) are split on
;; bit 30 (Q) so isel covers Q=1 with RM=31 alongside Q=0 without growing the
;; instruction table unnecessarily.
(defmacro vmult (load rpt selem post &optional q-fixed)
  (if (= selem 1)
      (flet ((contig (vbits)
               (let ((vbytes (floor vbits 8)))
                 `(progn
                    ,@(loop for r below rpt
                            collect `(vxfer ,load ,vbits
                                            ,(if (= r 0) 'rt `(logand (+ rt ,r) 31))
                                            ,(if (= r 0) 'address `(wrap 64 (+ address ,(* r vbytes))))))
                    ,@(when post
                        `((set-x-sp rn 64 (wrap 64 (+ address (if (= rm 31) ,(* rpt vbytes) (xreg rm 64)))))))))))
        `(let ((address (xreg-sp rn 64)))
           ,(case q-fixed
              (0 (contig 64))
              (1 (contig 128))
              (t `(if (= q 1) ,(contig 128) ,(contig 64))))))
      `(if (and (= size 3) (= q 0))
           (raise :illegal)
           (case size
             ,@(loop for s below 4
                     collect
                     (let ((esize (ash 8 s)) (ebytes (ash 1 s)))
                       `(,s (let* ((address (xreg-sp rn 64))
                                   (elements (if (= q 1) ,(floor 16 ebytes) ,(floor 8 ebytes))))
                              ,@(when load
                                  `((dotimes (k ,(* rpt selem))
                                      (let ((tt (logand (+ rt k) 31))) (set-reg vreg tt (if (= q 1) (vreg tt) 0))))))
                              (dotimes (r ,rpt)
                                (dotimes (e elements)
                                  (dotimes (sel ,selem)
                                    (let ((tt (logand (+ rt (* r ,selem) sel) 31))
                                          (addr (wrap 64 (+ address (* (+ (* (+ (* r elements) e) ,selem) sel) ,ebytes)))))
                                      ,(if load
                                           `(set-reg vreg tt (set-lane-le ,esize (vreg tt) e (mem ,esize addr)))
                                           `(set-mem ,esize addr (lane-le ,esize (vreg tt) e)))))))
                              ,@(when post
                                  `((set-x-sp rn 64 (wrap 64 (+ address (if (= rm 31)
                                                                            (* elements ,(* rpt selem ebytes))
                                                                            (xreg rm 64)))))))))))))))

;; opcode (bits 15-12): LD1/ST1 0111 one register, 1010 two, 0110 three,
;; 0010 four (bits 15, 14 and 12 fixed per instruction); LD2 1000, LD3
;; 0100, LD4 0000
(defa64x ld1-mult1 ld1-advsimd-mult ((15 0) (14 1) (12 1)) (:doc "ld1 (1 registers)") (vmult t 1 1 nil))
(defa64x ld1-mult1-post-d ld1-advsimd-mult-post-inc ((30 0) (15 0) (14 1) (12 1)) (:doc "ld1 (1 registers, d), post-indexed") (vmult t 1 1 t 0))
(defa64x ld1-mult1-post-q ld1-advsimd-mult-post-inc ((30 1) (15 0) (14 1) (12 1)) (:doc "ld1 (1 registers, q), post-indexed") (vmult t 1 1 t 1))
(defa64x ld1-mult2 ld1-advsimd-mult ((15 1) (14 0) (12 0)) (:doc "ld1 (2 registers)") (vmult t 2 1 nil))
(defa64x ld1-mult2-post-d ld1-advsimd-mult-post-inc ((30 0) (15 1) (14 0) (12 0)) (:doc "ld1 (2 registers, d), post-indexed") (vmult t 2 1 t 0))
(defa64x ld1-mult2-post-q ld1-advsimd-mult-post-inc ((30 1) (15 1) (14 0) (12 0)) (:doc "ld1 (2 registers, q), post-indexed") (vmult t 2 1 t 1))
(defa64x ld1-mult3 ld1-advsimd-mult ((15 0) (14 1) (12 0)) (:doc "ld1 (3 registers)") (vmult t 3 1 nil))
(defa64x ld1-mult3-post ld1-advsimd-mult-post-inc ((15 0) (14 1) (12 0)) (:doc "ld1 (3 registers), post-indexed") (vmult t 3 1 t))
(defa64x ld1-mult4 ld1-advsimd-mult ((15 0) (14 0) (12 0)) (:doc "ld1 (4 registers)") (vmult t 4 1 nil))
(defa64x ld1-mult4-post ld1-advsimd-mult-post-inc ((15 0) (14 0) (12 0)) (:doc "ld1 (4 registers), post-indexed") (vmult t 4 1 t))
(defa64 ld2-advsimd-mult (:doc "ld2 (multiple)") (vmult t 1 2 nil))
(defa64 ld2-advsimd-mult-post-inc (:doc "ld2 (multiple), post-indexed") (vmult t 1 2 t))
(defa64 ld3-advsimd-mult (:doc "ld3 (multiple)") (vmult t 1 3 nil))
(defa64 ld3-advsimd-mult-post-inc (:doc "ld3 (multiple), post-indexed") (vmult t 1 3 t))
(defa64 ld4-advsimd-mult (:doc "ld4 (multiple)") (vmult t 1 4 nil))
(defa64 ld4-advsimd-mult-post-inc (:doc "ld4 (multiple), post-indexed") (vmult t 1 4 t))
(defa64x st1-mult1 st1-advsimd-mult ((15 0) (14 1) (12 1)) (:doc "st1 (1 registers)") (vmult nil 1 1 nil))
(defa64x st1-mult1-post-d st1-advsimd-mult-post-inc ((30 0) (15 0) (14 1) (12 1)) (:doc "st1 (1 registers, d), post-indexed") (vmult nil 1 1 t 0))
(defa64x st1-mult1-post-q st1-advsimd-mult-post-inc ((30 1) (15 0) (14 1) (12 1)) (:doc "st1 (1 registers, q), post-indexed") (vmult nil 1 1 t 1))
(defa64x st1-mult2 st1-advsimd-mult ((15 1) (14 0) (12 0)) (:doc "st1 (2 registers)") (vmult nil 2 1 nil))
(defa64x st1-mult2-post st1-advsimd-mult-post-inc ((15 1) (14 0) (12 0)) (:doc "st1 (2 registers), post-indexed") (vmult nil 2 1 t))
(defa64x st1-mult3 st1-advsimd-mult ((15 0) (14 1) (12 0)) (:doc "st1 (3 registers)") (vmult nil 3 1 nil))
(defa64x st1-mult3-post st1-advsimd-mult-post-inc ((15 0) (14 1) (12 0)) (:doc "st1 (3 registers), post-indexed") (vmult nil 3 1 t))
(defa64x st1-mult4 st1-advsimd-mult ((15 0) (14 0) (12 0)) (:doc "st1 (4 registers)") (vmult nil 4 1 nil))
(defa64x st1-mult4-post st1-advsimd-mult-post-inc ((15 0) (14 0) (12 0)) (:doc "st1 (4 registers), post-indexed") (vmult nil 4 1 t))
(defa64 st2-advsimd-mult (:doc "st2 (multiple)") (vmult nil 1 2 nil))
(defa64 st2-advsimd-mult-post-inc (:doc "st2 (multiple), post-indexed") (vmult nil 1 2 t))
(defa64 st3-advsimd-mult (:doc "st3 (multiple)") (vmult nil 1 3 nil))
(defa64 st3-advsimd-mult-post-inc (:doc "st3 (multiple), post-indexed") (vmult nil 1 3 t))
(defa64 st4-advsimd-mult (:doc "st4 (multiple)") (vmult nil 1 4 nil))
(defa64 st4-advsimd-mult-post-inc (:doc "st4 (multiple), post-indexed") (vmult nil 1 4 t))

;;; ---- LD1-LD4, ST1-ST4 (single structure) and LD1R-LD4R --------------------------------------
;; [a64.sail] execute_aarch64_instrs_memory_vector_single_no_wb, _post_inc:
;; SELEM registers from Vt, lane INDEX of ESIZE bits each, the lanes
;; consecutive in memory; the rest of each register kept
(defmacro vsingle (load selem esize index post)
  (let ((ebytes (floor esize 8)))
    `(let ((address (xreg-sp rn 64)) (index ,index))
       (dotimes (sel ,selem)
         (let ((tt (logand (+ rt sel) 31)) (addr (wrap 64 (+ address (* sel ,ebytes)))))
           ,(if load
                `(set-reg vreg tt (set-lane-le ,esize (vreg tt) index (mem ,esize addr)))
                `(set-mem ,esize addr (lane-le ,esize (vreg tt) index)))))
       ,@(when post
           `((set-x-sp rn 64 (wrap 64 (+ address (if (= rm 31) ,(* selem ebytes) (xreg rm 64))))))))))

;; by opcode<2:1>: 00 B, index Q:S:size; 01 H, size<0> 1 undefined, index
;; Q:S:size<1>; 10 S (size 00, index Q:S) or D (size 01, S 0, index Q;
;; size 1x undefined)
(defmacro vsingle-by-scale (scale load selem post)
  (ecase scale
    (0 `(vsingle ,load ,selem 8 (logior (ash q 3) (ash s 2) size) ,post))
    (1 `(if (= (bit-at size 0) 1) (raise :illegal)
            (vsingle ,load ,selem 16 (logior (ash q 2) (ash s 1) (bit-at size 1)) ,post)))
    (2 `(cond ((= size 0) (vsingle ,load ,selem 32 (logior (ash q 1) s) ,post))
              ((and (= size 1) (= s 0)) (vsingle ,load ,selem 64 q ,post))
              (t (raise :illegal))))))

(defa64x ld1-sngl-b ld1-advsimd-sngl ((15 0) (14 0)) (:doc "ld1 (single structure, b)") (vsingle-by-scale 0 t 1 nil))
(defa64x ld1-sngl-b-post ld1-advsimd-sngl-post-inc ((15 0) (14 0)) (:doc "ld1 (single structure, b), post-indexed") (vsingle-by-scale 0 t 1 t))
(defa64x ld1-sngl-h ld1-advsimd-sngl ((15 0) (14 1)) (:doc "ld1 (single structure, h)") (vsingle-by-scale 1 t 1 nil))
(defa64x ld1-sngl-h-post ld1-advsimd-sngl-post-inc ((15 0) (14 1)) (:doc "ld1 (single structure, h), post-indexed") (vsingle-by-scale 1 t 1 t))
(defa64x ld1-sngl-s ld1-advsimd-sngl ((15 1) (14 0)) (:doc "ld1 (single structure, s)") (vsingle-by-scale 2 t 1 nil))
(defa64x ld1-sngl-s-post ld1-advsimd-sngl-post-inc ((15 1) (14 0)) (:doc "ld1 (single structure, s), post-indexed") (vsingle-by-scale 2 t 1 t))
(defa64x ld2-sngl-b ld2-advsimd-sngl ((15 0) (14 0)) (:doc "ld2 (single structure, b)") (vsingle-by-scale 0 t 2 nil))
(defa64x ld2-sngl-b-post ld2-advsimd-sngl-post-inc ((15 0) (14 0)) (:doc "ld2 (single structure, b), post-indexed") (vsingle-by-scale 0 t 2 t))
(defa64x ld2-sngl-h ld2-advsimd-sngl ((15 0) (14 1)) (:doc "ld2 (single structure, h)") (vsingle-by-scale 1 t 2 nil))
(defa64x ld2-sngl-h-post ld2-advsimd-sngl-post-inc ((15 0) (14 1)) (:doc "ld2 (single structure, h), post-indexed") (vsingle-by-scale 1 t 2 t))
(defa64x ld2-sngl-s ld2-advsimd-sngl ((15 1) (14 0)) (:doc "ld2 (single structure, s)") (vsingle-by-scale 2 t 2 nil))
(defa64x ld2-sngl-s-post ld2-advsimd-sngl-post-inc ((15 1) (14 0)) (:doc "ld2 (single structure, s), post-indexed") (vsingle-by-scale 2 t 2 t))
(defa64x ld3-sngl-b ld3-advsimd-sngl ((15 0) (14 0)) (:doc "ld3 (single structure, b)") (vsingle-by-scale 0 t 3 nil))
(defa64x ld3-sngl-b-post ld3-advsimd-sngl-post-inc ((15 0) (14 0)) (:doc "ld3 (single structure, b), post-indexed") (vsingle-by-scale 0 t 3 t))
(defa64x ld3-sngl-h ld3-advsimd-sngl ((15 0) (14 1)) (:doc "ld3 (single structure, h)") (vsingle-by-scale 1 t 3 nil))
(defa64x ld3-sngl-h-post ld3-advsimd-sngl-post-inc ((15 0) (14 1)) (:doc "ld3 (single structure, h), post-indexed") (vsingle-by-scale 1 t 3 t))
(defa64x ld3-sngl-s ld3-advsimd-sngl ((15 1) (14 0)) (:doc "ld3 (single structure, s)") (vsingle-by-scale 2 t 3 nil))
(defa64x ld3-sngl-s-post ld3-advsimd-sngl-post-inc ((15 1) (14 0)) (:doc "ld3 (single structure, s), post-indexed") (vsingle-by-scale 2 t 3 t))
(defa64x ld4-sngl-b ld4-advsimd-sngl ((15 0) (14 0)) (:doc "ld4 (single structure, b)") (vsingle-by-scale 0 t 4 nil))
(defa64x ld4-sngl-b-post ld4-advsimd-sngl-post-inc ((15 0) (14 0)) (:doc "ld4 (single structure, b), post-indexed") (vsingle-by-scale 0 t 4 t))
(defa64x ld4-sngl-h ld4-advsimd-sngl ((15 0) (14 1)) (:doc "ld4 (single structure, h)") (vsingle-by-scale 1 t 4 nil))
(defa64x ld4-sngl-h-post ld4-advsimd-sngl-post-inc ((15 0) (14 1)) (:doc "ld4 (single structure, h), post-indexed") (vsingle-by-scale 1 t 4 t))
(defa64x ld4-sngl-s ld4-advsimd-sngl ((15 1) (14 0)) (:doc "ld4 (single structure, s)") (vsingle-by-scale 2 t 4 nil))
(defa64x ld4-sngl-s-post ld4-advsimd-sngl-post-inc ((15 1) (14 0)) (:doc "ld4 (single structure, s), post-indexed") (vsingle-by-scale 2 t 4 t))
(defa64x st1-sngl-b st1-advsimd-sngl ((15 0) (14 0)) (:doc "st1 (single structure, b)") (vsingle-by-scale 0 nil 1 nil))
(defa64x st1-sngl-b-post st1-advsimd-sngl-post-inc ((15 0) (14 0)) (:doc "st1 (single structure, b), post-indexed") (vsingle-by-scale 0 nil 1 t))
(defa64x st1-sngl-h st1-advsimd-sngl ((15 0) (14 1)) (:doc "st1 (single structure, h)") (vsingle-by-scale 1 nil 1 nil))
(defa64x st1-sngl-h-post st1-advsimd-sngl-post-inc ((15 0) (14 1)) (:doc "st1 (single structure, h), post-indexed") (vsingle-by-scale 1 nil 1 t))
(defa64x st1-sngl-s st1-advsimd-sngl ((15 1) (14 0)) (:doc "st1 (single structure, s)") (vsingle-by-scale 2 nil 1 nil))
(defa64x st1-sngl-s-post st1-advsimd-sngl-post-inc ((15 1) (14 0)) (:doc "st1 (single structure, s), post-indexed") (vsingle-by-scale 2 nil 1 t))
(defa64x st2-sngl-b st2-advsimd-sngl ((15 0) (14 0)) (:doc "st2 (single structure, b)") (vsingle-by-scale 0 nil 2 nil))
(defa64x st2-sngl-b-post st2-advsimd-sngl-post-inc ((15 0) (14 0)) (:doc "st2 (single structure, b), post-indexed") (vsingle-by-scale 0 nil 2 t))
(defa64x st2-sngl-h st2-advsimd-sngl ((15 0) (14 1)) (:doc "st2 (single structure, h)") (vsingle-by-scale 1 nil 2 nil))
(defa64x st2-sngl-h-post st2-advsimd-sngl-post-inc ((15 0) (14 1)) (:doc "st2 (single structure, h), post-indexed") (vsingle-by-scale 1 nil 2 t))
(defa64x st2-sngl-s st2-advsimd-sngl ((15 1) (14 0)) (:doc "st2 (single structure, s)") (vsingle-by-scale 2 nil 2 nil))
(defa64x st2-sngl-s-post st2-advsimd-sngl-post-inc ((15 1) (14 0)) (:doc "st2 (single structure, s), post-indexed") (vsingle-by-scale 2 nil 2 t))
(defa64x st3-sngl-b st3-advsimd-sngl ((15 0) (14 0)) (:doc "st3 (single structure, b)") (vsingle-by-scale 0 nil 3 nil))
(defa64x st3-sngl-b-post st3-advsimd-sngl-post-inc ((15 0) (14 0)) (:doc "st3 (single structure, b), post-indexed") (vsingle-by-scale 0 nil 3 t))
(defa64x st3-sngl-h st3-advsimd-sngl ((15 0) (14 1)) (:doc "st3 (single structure, h)") (vsingle-by-scale 1 nil 3 nil))
(defa64x st3-sngl-h-post st3-advsimd-sngl-post-inc ((15 0) (14 1)) (:doc "st3 (single structure, h), post-indexed") (vsingle-by-scale 1 nil 3 t))
(defa64x st3-sngl-s st3-advsimd-sngl ((15 1) (14 0)) (:doc "st3 (single structure, s)") (vsingle-by-scale 2 nil 3 nil))
(defa64x st3-sngl-s-post st3-advsimd-sngl-post-inc ((15 1) (14 0)) (:doc "st3 (single structure, s), post-indexed") (vsingle-by-scale 2 nil 3 t))
(defa64x st4-sngl-b st4-advsimd-sngl ((15 0) (14 0)) (:doc "st4 (single structure, b)") (vsingle-by-scale 0 nil 4 nil))
(defa64x st4-sngl-b-post st4-advsimd-sngl-post-inc ((15 0) (14 0)) (:doc "st4 (single structure, b), post-indexed") (vsingle-by-scale 0 nil 4 t))
(defa64x st4-sngl-h st4-advsimd-sngl ((15 0) (14 1)) (:doc "st4 (single structure, h)") (vsingle-by-scale 1 nil 4 nil))
(defa64x st4-sngl-h-post st4-advsimd-sngl-post-inc ((15 0) (14 1)) (:doc "st4 (single structure, h), post-indexed") (vsingle-by-scale 1 nil 4 t))
(defa64x st4-sngl-s st4-advsimd-sngl ((15 1) (14 0)) (:doc "st4 (single structure, s)") (vsingle-by-scale 2 nil 4 nil))
(defa64x st4-sngl-s-post st4-advsimd-sngl-post-inc ((15 1) (14 0)) (:doc "st4 (single structure, s), post-indexed") (vsingle-by-scale 2 nil 4 t))

;; LD1R-LD4R: SELEM elements of 8 << size bits, each in every lane of a
;; register at the datasize. Post-indexed LD1R is split on bit 30 (Q) so
;; isel covers Q=1 with RM=31 alongside Q=0.
(defmacro vreplicate (selem post &optional q-fixed)
  `(let ((address (xreg-sp rn 64)))
     (case size
       ,@(loop for sz below 4
               collect
               (let* ((esize (ash 8 sz)) (ebytes (ash 1 sz)))
                 `(,sz (dotimes (sel ,selem)
                         (let* ((tt (logand (+ rt sel) 31))
                                (elem (mem ,esize (wrap 64 (+ address (* sel ,ebytes))))))
                           (set-reg vreg tt
                                    ,(case q-fixed
                                       (0 `(vlanes-le ,esize ,(floor 64 esize) (e) (wrap ,esize elem)))
                                       (1 `(vlanes-le ,esize ,(floor 128 esize) (e) (wrap ,esize elem)))
                                       (t `(if (= q 1)
                                               (vlanes-le ,esize ,(floor 128 esize) (e) (wrap ,esize elem))
                                               (vlanes-le ,esize ,(floor 64 esize) (e) (wrap ,esize elem))))))))
                       ,@(when post
                           `((set-x-sp rn 64 (wrap 64 (+ address (if (= rm 31) ,(* selem ebytes) (xreg rm 64)))))))))))))
(defa64 ld1r-advsimd (:doc "ld1r") (vreplicate 1 nil))
(defa64x ld1r-advsimd-post-d ld1r-advsimd-post-inc ((30 0)) (:doc "ld1r (d), post-indexed") (vreplicate 1 t 0))
(defa64x ld1r-advsimd-post-q ld1r-advsimd-post-inc ((30 1)) (:doc "ld1r (q), post-indexed") (vreplicate 1 t 1))
(defa64 ld2r-advsimd (:doc "ld2r") (vreplicate 2 nil))
(defa64 ld2r-advsimd-post-inc (:doc "ld2r, post-indexed") (vreplicate 2 t))
(defa64 ld3r-advsimd (:doc "ld3r") (vreplicate 3 nil))
(defa64 ld3r-advsimd-post-inc (:doc "ld3r, post-indexed") (vreplicate 3 t))
(defa64 ld4r-advsimd (:doc "ld4r") (vreplicate 4 nil))
(defa64 ld4r-advsimd-post-inc (:doc "ld4r, post-indexed") (vreplicate 4 t))
