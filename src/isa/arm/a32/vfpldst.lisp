;;;; vfpldst.lisp - the VFP's loads and stores, the transfers between the core and the FP registers, VMRS and VMSR.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As vfp.lisp: VLDR, VSTR, VLDM, VSTM (VPUSH and VPOP are VSTMDB and VLDMIA
;;;; of SP) and the VMOVs between the core registers and S, D or a scalar,
;;;; on [instrs32]'s decode and execute functions. Every access is MemA's: a
;;;; word that is not aligned raises :alignment; a doubleword is two words,
;;;; the first the low one (little-endian data). The list forms' UNPREDICTABLE
;;;; register counts (none, more than 16, past D31 or S31) and write-backs of
;;;; the pc are :unpredictable. FLDMX and FSTMX (imm8 odd, the D form) are the
;;;; D form. VMRS and VMSR reach the FPSCR alone at EL0 (FPSID, MVFR0-2 and
;;;; FPEXC are UNDEFINED there); VMRS APSR_nzcv copies FPSCR's N Z C V to
;;;; the CPSR, and VMSR writes the FPSCR's bits that the model keeps
;;;; (FPSCR-WRITE-MASK, state.lisp).

(in-package :isa.a32)

;; a word at A, aligned
(defmacro mema-read32 (a) `(mem 32 ,a))

;;; ---- the execute functions ---------------------------------------------------------

;; VLDR, VSTR ([instrs32] VLDR_Op_A, VSTR_Op_A): Rn (Align(PC, 4) for the
;; pc) plus or minus imm8 * 4; size 10 S[Vd:D], 11 D[D:Vd]; 00 and 01 (FP16) UNDEFINED
(defmacro vldr-op (store &environment env)
  `(if (< size 2)
       (raise :illegal)
       (let* ((base (if (= rn 15) (pc-align4) (r rn)))
              (addr (wrap 32 (if (= u 1) (+ base (ash imm8 2)) (- base (ash imm8 2))))))
         (cond ,@(d16-clauses env '(and (= size 3) (= d 1)))
               ((/= (logand addr 3) 0) (raise :alignment))
               ((= size 2)
                ,(if store
                     `(set-mem 32 addr (sreg (s-index vd d)))
                     `(set-sreg (s-index vd d) (mem 32 addr))))
               (t
                ,(if store
                     `(let ((v (dreg (d-index vd d))))
                        (set-mem 32 addr (logand v #xFFFFFFFF))
                        (set-mem 32 (wrap 32 (+ addr 4)) (ash v -32)))
                     `(set-dreg (d-index vd d)
                                (logior (mem 32 addr) (ash (mem 32 (wrap 32 (+ addr 4))) 32)))))))))

;; VLDM, VSTM ([instrs32] VLDM_Op_A, VSTM_Op_A): SINGLE, S[Vd:D] and imm8
;; registers; else D[D:Vd] and imm8 / 2; from Rn up (U 1) or from Rn minus
;; the size (U 0, decrement before); W writes the other end back
(defmacro vldm-op (store single &environment env)
  `(let* ((dd ,(if single '(s-index vd d) '(d-index vd d)))
          (regs ,(if single 'imm8 '(ash imm8 -1)))
          (size (ash imm8 2)))
     (cond ((or (and (= p 0) (= u 0) (= w 0)) (and (= p u) (= w 1))) (raise :illegal))
           ,@(unless single (d16-clauses env '(> (+ dd regs) 16)))
           ((or (and (= rn 15) (or (= w 1) (not (a32-p))))
                (= regs 0) ,@(unless single '((> regs 16))) (> (+ dd regs) 32)
                ,@(unless single '((and (= (logand imm8 1) 1) (> (+ dd regs) 16)))))
            (raise :unpredictable))
           (t
            (let* ((base (r rn)) (start (wrap 32 (if (= u 1) base (- base size)))))
              (if (/= (logand start 3) 0)
                  (raise :alignment)
                  (progn
                    (dotimes (k regs)
                      ,(if single
                           (if store
                               `(set-mem 32 (wrap 32 (+ start (* 4 k))) (sreg (+ dd k)))
                               `(set-sreg (+ dd k) (mem 32 (wrap 32 (+ start (* 4 k))))))
                           (if store
                               `(let ((v (dreg (+ dd k))) (a (wrap 32 (+ start (* 8 k)))))
                                  (set-mem 32 a (logand v #xFFFFFFFF))
                                  (set-mem 32 (wrap 32 (+ a 4)) (ash v -32)))
                               `(let ((a (wrap 32 (+ start (* 8 k)))))
                                  (set-dreg (+ dd k) (logior (mem 32 a) (ash (mem 32 (wrap 32 (+ a 4))) 32)))))))
                    (when (= w 1) (set-r rn (wrap 32 (if (= u 1) (+ base size) (- base size))))))))))))

;; VMOV between a core register and S[Vn:N] ([instrs32] VMOV_s_Op_A): op 1 to Rt
(defmacro vmov-s-op ()
  `(if (= rt 15)
       (raise :unpredictable)
       (if (= op 1) (set-r rt (sreg (s-index vn n))) (set-sreg (s-index vn n) (r rt)))))

;; VMOV between two core registers and S[Vm:M], S[Vm:M + 1] ([instrs32] VMOV_ss_Op_A)
(defmacro vmov-ss-op ()
  `(let ((mm (s-index vm m)))
     (if (or (= rt 15) (= rt2 15) (= mm 31) (and (= op 1) (= rt rt2)))
         (raise :unpredictable)
         (if (= op 1)
             (progn (set-r rt (sreg mm)) (set-r rt2 (sreg (+ mm 1))))
             (progn (set-sreg mm (r rt)) (set-sreg (+ mm 1) (r rt2)))))))

;; VMOV between two core registers and D[M:Vm] ([instrs32] VMOV_d_Op_A): Rt the low word
;; (D16-D31 UNDEFINED without :d32)
(defmacro vmov-d-op ()
  `(d16-check (m) (let ((mm (d-index vm m)))
     (if (or (= rt 15) (= rt2 15) (and (= op 1) (= rt rt2)))
         (raise :unpredictable)
         (if (= op 1)
             (let ((v (dreg mm))) (set-r rt (logand v #xFFFFFFFF)) (set-r rt2 (ash v -32)))
             (set-dreg mm (logior (r rt) (ash (r rt2) 32))))))))

;; a VMOV between a core register and a scalar that a model without
;; Advanced SIMD does not have: a byte or a halfword (only the word is
;; VFPv2's, [ARMARM7] A8.8.341), or a D16-D31 one without :d32
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vfp-only-word (env sel x)
    "the cond clauses that make such a VMOV UNDEFINED on the model in scope (none on a9 and a57)"
    (let ((tests (append (unless (a32-has-in env :neon) `((/= (logand ,sel 11) 0)))
                         (unless (a32-has-in env :d32) `((= ,x 1))))))
      (and tests `(((or ,@tests) (raise :illegal)))))))

;; VMOV from a core register to a scalar ([instrs32] VMOV_rs_Op_A):
;; opc1:opc2 1xxx a byte, 0xx1 a halfword, 0x00 a word; 0x10 UNDEFINED
(defmacro vmov-rs-op (&environment env)
  `(let ((dd (d-index vd d)) (sel (logior (ash opc1 2) opc2)))
     (cond ((= (logand sel 11) 2) (raise :illegal))
           ,@(vfp-only-word env 'sel 'd)
           ((= rt 15) (raise :unpredictable))
           ((= (bit-at sel 3) 1)
            (set-dreg dd (set-lane-le 8 (dreg dd) (logand sel 7) (logand (r rt) #xFF))))
           ((= (bit-at sel 0) 1)
            (set-dreg dd (set-lane-le 16 (dreg dd) (logior (ash (bit-at opc1 0) 1) (bit-at opc2 1)) (logand (r rt) #xFFFF))))
           (t (set-dreg dd (set-lane-le 32 (dreg dd) (bit-at opc1 0) (r rt)))))))

;; VMOV from a scalar to a core register ([instrs32] VMOV_sr_Op_A): as
;; VMOV_rs, U:opc1:opc2; U 1 zero-extends; a word with U 1, and x0x10, UNDEFINED
(defmacro vmov-sr-op (&environment env)
  `(let ((nn (d-index vn n)) (sel (logior (ash opc1 2) opc2)))
     (cond ((or (= (logand sel 11) 2) (and (= u 1) (= (logand sel 11) 0))) (raise :illegal))
           ,@(vfp-only-word env 'sel 'n)
           ((= rt 15) (raise :unpredictable))
           ((= (bit-at sel 3) 1)
            (let ((x (lane-le 8 (dreg nn) (logand sel 7)))) (set-r rt (if (= u 1) x (wrap 32 (sext 8 x))))))
           ((= (bit-at sel 0) 1)
            (let ((x (lane-le 16 (dreg nn) (logior (ash (bit-at opc1 0) 1) (bit-at opc2 1)))))
              (set-r rt (if (= u 1) x (wrap 32 (sext 16 x))))))
           (t (set-r rt (lane-le 32 (dreg nn) (bit-at opc1 0)))))))

;; VMRS ([instrs32] VMRS_Op_AS): FPSCR (reg 0001) into Rt, or its NZCV into
;; the APSR (Rt 15); the other registers UNDEFINED at EL0, those the Sail
;; does not name UNPREDICTABLE. A privileged model reads them in a mode
;; above User ([ARMARM7] B6.1, the VFP system registers): FPSID (0000),
;; MVFR1 (0110), MVFR0 (0111) and FPEXC (1000), the IDs its model's
;; (VFP-ID-REGS)
(defmacro vmrs-op (&environment env)
  `(cond ((not (or (<= reg 1) (= reg 5) (= reg 6) (= reg 7) (= reg 8))) (raise :unpredictable))
         ((and (= rt 15) (/= reg 1)) (raise :unpredictable))
         ,@(when (a32-has-in env :privileged)
             '(((and (/= reg 1) (/= reg 5) (/= (logand (reg cpsr) 31) +mode-usr+))
                (set-r rt (cond ((= reg 8) (arm-fpexc cpu)) ((= reg 0) (vfp-id-reg 0))
                                ((= reg 6) (vfp-id-reg 6)) (t (vfp-id-reg 7)))))))
         ((/= reg 1) (raise :illegal))
         ((= rt 15)
          (set-reg-fields cpsr n (reg-field fpscr n) z (reg-field fpscr z) c (reg-field fpscr c) v (reg-field fpscr v)))
         (t (set-r rt (reg fpscr)))))

;; VMSR ([instrs32] VMSR_Op_AS): Rt into the FPSCR's bits the model keeps; a
;; privileged model in a mode above User writes FPEXC (its EX (31), EN (30)
;; kept) and ignores a write of FPSID
(defmacro vmsr-op (&environment env)
  `(cond ((= rt 15) (raise :unpredictable))
         ,@(when (a32-has-in env :privileged)
             '(((and (or (= reg 0) (= reg 8)) (/= (logand (reg cpsr) 31) +mode-usr+))
                (when (= reg 8) (setf (arm-fpexc cpu) (logand (r rt) #xC0000000))))))
         ((/= reg 1) (if (or (= reg 0) (= reg 8)) (raise :illegal) (raise :unpredictable)))
         (t (set-reg fpscr (logand (r rt) (fpscr-write-mask))))))

;; the VFP's ID registers of the model in scope: FPSID (0), MVFR1 (6), MVFR0 (7); the Cortex-A9's
;; ([A9FPU] 2.5: VFPv3-D32 with the half-precision extension, *unverified: read from memory*); the ARM11's
;; ([ARM11MPTRM]: VFPv2, *unverified*)
(defmacro vfp-id-reg (n)
  `(model-case
     (:arm11 ,(case n (0 #x410120B4) (6 #x00000000) (t #x11111111)))
     (t ,(case n (0 #x41033094) (6 #x01111111) (t #x10110222)))))

;;; ---- A32 and T32 ----------------------------------------------------------------------
(defvfp (vldr-a1 vldr-t1) (vldr-op nil))
(defvfp (vstr-a1 vstr-t1) (vldr-op t))
(defvfp (vldm-a1 vldm-t1) (vldm-op nil nil))
(defvfp (vldm-a2 vldm-t2) (vldm-op nil t))
(defvfp (vstm-a1 vstm-t1) (vldm-op t nil))
(defvfp (vstm-a2 vstm-t2) (vldm-op t t))
(defvfp (vmov-s-a1 vmov-s-t1) (vmov-s-op))
(defvfp (vmov-ss-a1 vmov-ss-t1) (vmov-ss-op))
(defvfp (vmov-d-a1 vmov-d-t1) (vmov-d-op))
(defvfp (vmov-rs-a1 vmov-rs-t1) (vmov-rs-op))
(defvfp (vmov-sr-a1 vmov-sr-t1) (vmov-sr-op))
(defvfp (vmrs-a1 vmrs-t1) (vmrs-op))
(defvfp (vmsr-a1 vmsr-t1) (vmsr-op))
