;; The encodings each EL0 model leaves undefined (Q3 of the Switch 2's plan,
;; Maty's answer (a): two exact models, so that a program that probes an
;; instruction gets UNDEF where its console does). The same words run in el0
;; (a64_undef_el0, the Switch's Cortex-A57) and in a78c (a64_undef_a78c, the
;; Switch 2's Cortex-A78C). Each word is what llvm-mc (LLVM 23.1.5,
;; --triple=aarch64 with the -mattr of its feature) gave for the assembly in
;; its label. Which core has which feature: [A57TRM] (ARMv8.0 with the
;; Cryptographic Extension and CRC32) and [SCARLETNX]'s a64.profile, target
;; ounce, from the ID registers of the Cortex-A78C's TRM.
(in-package :isa.a64)

(defvar *fails* 0)
(defvar *cpu* (make-a64))
;; does this build's model have the A78C's features after ARMv8.0?
(defvar *a78c* (a64-has :lor :rcpc :rcpc2 :lse :rdm :dotprod :fp16 :flagm :ras :pauth))

(defun x (n) (aref (a64-x *cpu*) n))
(defun setx (n v) (setf (aref (a64-x *cpu*) n) v))

;; run WORD from a known state; -> t when it is undefined
(defun undefined-p (word)
  (dotimes (i 31) (setx i (+ #x6000 (* 16 i))))
  (setx 31 #x7000)
  (setf (a64-exc *cpu*) 0)
  (a64-execute *cpu* word)
  (= (a64-exc *cpu*) +exc-illegal+))

(defun check (what word want-undefined)
  (let ((got (undefined-p word)))
    (format t "~40A ~8,'0X ~:[runs~;undefined~]~:[  WRONG~;~]~%" what word got (eq got want-undefined))
    (unless (eq got want-undefined) (incf *fails*))))

(format t "model: ~(~A~)~%" (isa-model 'a64))

;;; ---- the A78C's features after ARMv8.0: they run in a78c, UNDEFINED in el0 ----
(dolist (c '(("cas w1, w2, [x3] (lse)" #x88A17C62)
             ("ldaddal x4, x5, [x3] (lse)" #xF8E40065)
             ("ldapr x1, [x3] (rcpc)" #xF8BFC061)
             ("ldapur x1, [x3, #-8] (rcpc2)" #xD95F8061)
             ("ldlar x1, [x3] (lor)" #xC8DF7C61)
             ("sqrdmlah v0.8h, v1.8h, v2.8h (rdm)" #x6E428420)
             ("sqrdmlsh s0, s1, v2.s[1] (rdm)" #x7FA2F020)
             ("sdot v0.4s, v1.16b, v2.16b (dotprod)" #x4E829420)
             ("udot v0.4s, v1.16b, v2.4b[1] (dotprod)" #x6FA2E020)
             ("cfinv (flagm)" #xD500401F)
             ("rmif x1, #4, #6 (flagm)" #xBA020426)
             ("setf8 w1 (flagm)" #x3A00082D)
             ("pacia x1, x2 (pauth)" #xDAC10041)
             ("autdza x1 (pauth)" #xDAC13BE1)
             ("xpaci x1 (pauth)" #xDAC143E1)
             ("pacga x1, x2, x3 (pauth)" #x9AC33041)
             ("braa x1, x2 (pauth)" #xD71F0822)
             ("blraaz x1 (pauth)" #xD63F083F)
             ("retab (pauth)" #xD65F0FFF)
             ("ldraa x1, [x3, #8] (pauth)" #xF8201461)
             ("fadd h0, h1, h2 (fp16)" #x1EE22820)
             ("fmov h0, w1 (fp16)" #x1EE70020)
             ("fadd v0.8h, v1.8h, v2.8h (fp16)" #x4E421420)
             ("faddp h0, v1.2h (fp16)" #x5E30D820)
             ("fmaxv h0, v1.4h (fp16)" #x0E30F820)
             ("fmul v0.8h, v1.8h, v2.h[7] (fp16)" #x4F329820)
             ("fmov v0.4h, #1.0 (fp16)" #x0F03FE00)
             ("fcvtzs v0.4h, v1.4h, #4 (fp16)" #x0F1CFC20)))
  (check (first c) (second c) (not *a78c*)))

;;; ---- hints: NOPs in ARMv8.0, so they run in both ---------------------------------
;; with the keys disabled (pauth.lisp) a PAC or AUT hint changes nothing; XPACLRI
;; strips X30 in a78c and is a NOP in el0
(dolist (c '(("paciasp" #xD503233F)
             ("autiasp" #xD50323BF)
             ("pacia1716" #xD503211F)
             ("xpaclri" #xD50320FF)
             ("esb (ras)" #xD503221F)
             ("bti c (no FEAT_BTI: a NOP)" #xD503245F)))
  (check (first c) (second c) nil))
(dotimes (i 31) (setx i 0))
(setx 30 #x00FF000000401000) (setx 17 #x00FF000000001234) (setf (a64-exc *cpu*) 0)
(a64-execute *cpu* #xD50320FF)
(let ((want (if *a78c* #xFFFFFF8000401000 #x00FF000000401000)))
  (format t "~40A ~16,'0X~:[  WRONG~;~]~%" "  xpaclri: x30" (x 30) (= (x 30) want))
  (unless (= (x 30) want) (incf *fails*)))
(a64-execute *cpu* #xD503211F)
(format t "~40A ~16,'0X~:[  WRONG~;~]~%" "  pacia1716: x17" (x 17) (= (x 17) #x00FF000000001234))
(unless (= (x 17) #x00FF000000001234) (incf *fails*))

;;; ---- not on the Cortex-A78C either: UNDEFINED in both -----------------------------
(dolist (c '(("fjcvtzs w0, d1 (jscvt)" #x1E7E0020)
             ("fcmla v0.4s, v1.4s, v2.4s, #90 (fcma)" #x6E82CC20)
             ("fcadd v0.4s, v1.4s, v2.4s, #90 (fcma)" #x6E82E420)
             ("bfdot v0.4s, v1.8h, v2.8h (bf16)" #x6E42FC20)
             ("usdot v0.4s, v1.16b, v2.16b (i8mm)" #x4E829C20)
             ("sha512h q0, q1, v2.2d (sha512)" #xCE628020)
             ("eor3 v0.16b, v1.16b, v2.16b, v3.16b (sha3)" #xCE020C20)
             ("sm3ss1 v0.4s, v1.4s, v2.4s, v3.4s (sm3)" #xCE420C20)
             ("axflag (flagm2)" #xD500405F)
             ("xaflag (flagm2)" #xD500403F)
             ("frint32z s0, s1 (frintts)" #x1E284020)
             ("msr ssbs, #1 (no MSR SSBS)" #xD503413F)
             ("mrs x0, ssbs (no MRS SSBS)" #xD53B42C0)
             ("msr dit, #1 (dit)" #xD503415F)
             ;; the A78C has PAN and UAO, which EL0 cannot write
             ("msr pan, #1 (at EL0)" #xD500419F)
             ("msr uao, #1 (at EL0)" #xD500417F)
             ("faddp h0, v1.2s? sz=1 (reserved)" #x5E70D820)
             ("fcvtzu immh=0 o2=1 (unallocated)" #x2F03FE00)))
  (check (first c) (second c) t))

(format t "~:[FAIL (~D)~;PASS~]~%" (= *fails* 0) *fails*)
