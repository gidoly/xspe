;;;; neon.lisp - the Advanced SIMD (NEON) vocabulary the neon-*.lisp files share.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The pseudocode works on D registers, Elem[D[n + r], e, esize] for r below
;;;; regs (1, or 2 for a Q register) and e below 64 / esize; a Q operand is
;;;; D[n]:D[n + 1], its register number even (else UNDEFINED). Here a D
;;;; register is a 64-bit value and its elements are lanes, LSB-0 (docs/norm.md,
;;;; topic 5): element e of size esize is bits esize*e .. esize*e + esize - 1.
;;;; A result is built whole from the operands read first (the pseudocode's
;;;; Din, Qin), then written, so a destination that overlaps a source reads
;;;; the source as it was.
;;;;
;;;; The size field gives esize = 8 << size; NEON-SIZED writes the body once
;;;; per size allowed, ESIZE in it a constant, the others UNDEFINED. The
;;;; macros that take an element size take it first, so that the ESIZE of a
;;;; body is substituted before they expand. The floating point is
;;;; armfp.lisp's under the standard FPSCR value (FP-STD).

(in-package :isa.a32)

;; element I of SIZE bits of the 64-bit (or 128-bit) V
(defmacro el (size v i) `(lane-le ,size ,v ,i))
;; a D register's value, element I being (wrap SIZE EXPR)
(defmacro lanes (size (i) expr) `(vlanes-le ,size ,(floor 64 size) (,i) ,expr))
;; a 128-bit value (a Q register, two D) the same way
(defmacro lanes128 (size (i) expr) `(vlanes-le ,size ,(floor 128 size) (,i) ,expr))
;; all ones in a SIZE-bit element where TEST holds, else 0: a compare's element (neon-int.lisp, neon-fp.lisp)
(defmacro mask-if (size test) `(if ,test ,(- (ash 1 size) 1) 0))

;; (neon-sized (sizes...) body...): BODY for each size field value listed,
;; ESIZE in it 8 << size and ESIZE2 twice that; any other size UNDEFINED. A
;; macro that needs the size as a number at its expansion takes ESIZE (or
;; ESIZE2) as an argument
(defmacro neon-sized ((&rest sizes) &body body)
  `(case size
     ,@(mapcar (lambda (s) `(,s ,@(sublis (list (cons 'esize (ash 8 s)) (cons 'esize2 (ash 16 s))) body))) sizes)
     (t (raise :illegal))))

;; Q 1 with an odd register number among VS: UNDEFINED
(defmacro q-odd-p (&rest vs) `(and (= q 1) (or ,@(mapcar (lambda (v) `(= (logand ,v 1) 1)) vs))))

;; D[X:V], the register number of an operand
(defmacro dn-of (v x) `(d-index ,v ,x))

;; a Q register by its first D number N (even): D[N + 1]:D[N] as one 128-bit value, and its write
(defmacro qreg (n) (let ((g (gensym "N"))) `(let ((,g ,n)) (logior (ash (dreg (+ ,g 1)) 64) (dreg ,g)))))
(defmacro set-qreg (n v)
  (let ((g (gensym "N")) (x (gensym "V")))
    `(let ((,g ,n) (,x ,v))
       (set-dreg ,g (logand ,x #xFFFFFFFFFFFFFFFF))
       (set-dreg (+ ,g 1) (ash ,x -64)))))

;; Int(X, unsigned) of a SIZE-bit X: U 1 unsigned, else signed
(defmacro int-of (size x u) `(if (= ,u 1) ,x (sext ,size ,x)))

;; FPSCR.QC, set by a saturation
(defmacro set-qc () `(set-reg-field fpscr qc 1))

;; SatQ(I, SIZE, unsigned) with QC: I clamped to SIZE bits, unsigned where U is 1
(defmacro satq (size i u)
  (let ((v (gensym "I")))
    `(let ((,v ,i))
       (if (= ,u 1)
           (progn (when (= (satu-p ,size ,v) 1) (set-qc)) (satu ,size ,v))
           (progn (when (= (sats-p ,size ,v) 1) (set-qc)) (wrap ,size (sats ,size ,v)))))))
;; the signed and unsigned ones
(defmacro ssatq (size i) `(satq ,size ,i 0))
(defmacro usatq (size i) `(satq ,size ,i 1))

;; (neon-map3 esize (d n m) (x y z) expr): for r below regs, D[d + r] whose
;; element e is EXPR, X Y Z bound to the elements e of D[n + r], D[m + r]
;; and D[d + r] (each ESIZE bits, unsigned)
(defmacro neon-map3 (esize (d n m) (x y z) expr)
  (let ((r (gensym "R")) (a (gensym "A")) (b (gensym "B")) (c (gensym "C")) (i (gensym "I")))
    `(dotimes (,r (+ q 1))
       (let ((,a (dreg (+ ,n ,r))) (,b (dreg (+ ,m ,r))) (,c (dreg (+ ,d ,r))))
         (declare (ignorable ,a ,b ,c))
         (set-dreg (+ ,d ,r)
                   (lanes ,esize (,i) (let ((,x (el ,esize ,a ,i)) (,y (el ,esize ,b ,i)) (,z (el ,esize ,c ,i)))
                                        (declare (ignorable ,x ,y ,z))
                                        ,expr)))))))

;; (neon-map2 esize (d m) (x z) expr): the same with one source, D[m + r]
(defmacro neon-map2 (esize (d m) (x z) expr)
  (let ((r (gensym "R")) (b (gensym "B")) (c (gensym "C")) (i (gensym "I")))
    `(dotimes (,r (+ q 1))
       (let ((,b (dreg (+ ,m ,r))) (,c (dreg (+ ,d ,r))))
         (declare (ignorable ,b ,c))
         (set-dreg (+ ,d ,r)
                   (lanes ,esize (,i) (let ((,x (el ,esize ,b ,i)) (,z (el ,esize ,c ,i)))
                                        (declare (ignorable ,x ,z))
                                        ,expr)))))))

;; VEXT ([instrs32] VEXT_Op_A): bytes imm4 up of Vm:Vn. Its fields are
;; read from the word, so that the encodings whose size 11 is VEXT's
;; ("SEE VEXT": VADDL, VSUBL, VQRDMULH by scalar ...), which the decoder
;; may prefer as they fix more bits, can run it as it is
(defmacro vext-op ()
  `(let ((vd (bit-field insn 12 4)) (d (bit-at insn 22)) (vn (bit-field insn 16 4)) (n (bit-at insn 7))
         (vm (bit-field insn 0 4)) (m (bit-at insn 5)) (q (bit-at insn 6)) (imm4 (bit-field insn 8 4)))
     (vext-op-fields)))
(defmacro vext-op-fields ()
  `(if (or (q-odd-p vd vn vm) (and (= q 0) (= (bit-at imm4 3) 1)))
       (raise :illegal)
       (let ((dd (dn-of vd d)) (nn (dn-of vn n)) (mm (dn-of vm m)))
         (if (= q 1)
             (let ((x (qreg nn)) (y (qreg mm)))
               (set-qreg dd (lanes128 8 (k) (let ((j (+ k imm4))) (if (< j 16) (el 8 x j) (el 8 y (- j 16)))))))
             (let ((x (dreg nn)) (y (dreg mm)))
               (set-dreg dd (lanes 8 (k) (let ((j (+ k imm4))) (if (< j 8) (el 8 x j) (el 8 y (- j 8)))))))))))

;; an encoding's size 11 that is VEXT's ("SEE VEXT": U 0, bit 24 in A32, 28 in T32)
(defmacro size3-vext () `(if (= (bit-at insn (if (a32-p) 24 28)) 0) (vext-op) (raise :illegal)))
