;;;; simd.lisp - the Advanced SIMD vocabulary the v*.lisp files share: element sizes, lane maps, saturation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Sail ([SCARLETNX]'s a64.sail, from [SAILARM]'s instrs64.sail)
;;;; works on V[n] at a datasize of 64 << Q bits, Elem[V, e, esize] its
;;;; element e, LSB-0 (docs/norm.md, topic 5): bits esize*e .. esize*e +
;;;; esize - 1. A result is built whole from the operands read first, then
;;;; written, so a destination that is also a source reads it as it was; a
;;;; 64-bit result clears the register's top half. The scalar (sisd) forms
;;;; work on element 0 at esize bits, the result written at esize bits.
;;;;
;;;; A vector map works on 64-bit halves, one or two (Q), each of 64 /
;;;; esize lanes, so that a 64-bit operation does not compute (and raise
;;;; flags for) the lanes of the top half. The size field gives esize = 8 <<
;;;; size; VSIZED writes the body once per size allowed, ESIZE and ESIZE2
;;;; (twice ESIZE) in it constants, the others undefined; size 11 with Q 0
;;;; (a vector of one 64-bit element) is reserved where the size allows 11.

(in-package :isa.a64)

;; element I of SIZE bits of V
(defmacro el (size v i) `(lane-le ,size ,v ,i))

;; (vsized (sizes...) body...): BODY for each size listed, ESIZE in it 8 <<
;; size and ESIZE2 twice that; any other size, and size 11 with Q 0,
;; undefined
(defmacro vsized ((&rest sizes) &body body)
  `(case size
     ,@(mapcar (lambda (s)
                 (let ((b (sublis (list (cons 'esize (ash 8 s)) (cons 'esize2 (ash 16 s))) body)))
                   (if (= s 3)
                       `(,s (if (= q 0) (raise :illegal) (progn ,@b)))
                       `(,s ,@b))))
               sizes)
     (t (raise :illegal))))
;; the same for a scalar form: no Q
(defmacro ssized ((&rest sizes) &body body)
  `(case size
     ,@(mapcar (lambda (s) `(,s ,@(sublis (list (cons 'esize (ash 8 s)) (cons 'esize2 (ash 16 s))) body))) sizes)
     (t (raise :illegal))))

;; (fsized body...): the vector FP forms by sz: 0 single (FMT :f32, ESIZE
;; 32), 1 double (Q 1 only); (fsized-s body...) the scalar forms
(defmacro fsized (&body body)
  `(case sz
     (0 ,@(sublis '((fmt . :f32) (esize . 32)) body))
     (t (if (= q 0) (raise :illegal) (progn ,@(sublis '((fmt . :f64) (esize . 64)) body))))))
(defmacro fsized-s (&body body)
  `(case sz
     (0 ,@(sublis '((fmt . :f32) (esize . 32)) body))
     (t ,@(sublis '((fmt . :f64) (esize . 64)) body))))

;; (a64-vmap esize (bindings...) expr): V[d] at the datasize, its element e
;; (the variable E) EXPR cut to ESIZE bits. A binding (X REG) binds X to
;; element e of the register REG's value, (X REG :raw) to the value. The
;; elements are one VLANES-LE of the arrangement's own count, so that
;; instruction selection reads the 128-bit arrangement as a lane map, the
;; cut written in it as the x86 forms write theirs (src/isel/match.lisp); the
;; 64-bit one has half of them, and EXPR (which may set FPSR.QC) runs for no
;; element the arrangement does not have. Only the registers EXPR names are
;; read. A scalar arrangement has one active lane regardless of Q.
(defmacro a64-vmap (esize (&rest bindings) expr &optional scalar)
  (labels ((names-p (name form)
             (cond ((eq form name) t)
                   ((consp form) (or (names-p name (car form)) (names-p name (cdr form))))
                   (t nil))))
    (let* ((n (floor 64 esize))
           (used (remove-if-not (lambda (b) (names-p (first b) expr)) bindings))
           (gs (mapcar (lambda (b) (declare (ignore b)) (gensym "V")) used))
           (elements (lambda (count)
                       `(vlanes-le ,esize ,count (e)
                          (let* (,@(mapcar (lambda (g b)
                                             `(,(first b) ,(if (eq (third b) :raw) g `(el ,esize ,g e))))
                                           gs used))
                            (wrap ,esize ,expr))))))
      `(let (,@(mapcar (lambda (g b) `(,g (vreg ,(second b)))) gs used))
         (set-reg vreg rd ,(if scalar (funcall elements 1)
                               `(if (= q 1) ,(funcall elements (* 2 n)) ,(funcall elements n))))))))

;; (smap esize (bindings...) expr): the scalar form: element 0 of each
;; register in BINDINGS ((X REG)), V[d] at ESIZE bits EXPR
(defmacro smap (esize (&rest bindings) expr)
  ;; Keep the sticky write inside the active lane, as for a vector.
  (if (and (consp expr) (member (car expr) '(ssatq usatq)))
      `(a64-vmap ,esize ,bindings ,expr t)
      `(let ,(mapcar (lambda (b) `(,(first b) (el ,esize (vreg ,(second b)) 0))) bindings)
         (set-v rd ,esize ,expr))))

;; (velems w n (bindings...) expr): an N-lane value of W-bit lanes, lane e
;; (E) EXPR; a binding (X REG EW BASE) binds X to element e + BASE of EW bits
;; of REG's value
(defmacro velems (w n (&rest bindings) expr)
  (let ((gs (mapcar (lambda (b) (declare (ignore b)) (gensym "V")) bindings)))
    `(let ,(mapcar (lambda (g b) `(,g (vreg ,(second b)))) gs bindings)
       (vlanes-le ,w ,n (e)
         (let ,(mapcar (lambda (g b) `(,(first b) (el ,(third b) ,g (+ e ,(or (fourth b) 0))))) gs bindings)
           (declare (ignorable ,@(mapcar #'first bindings)))
           ,expr)))))

;; the first element of the half Q of a register of ESIZE-bit elements
;; (the "2" forms, Q 1, read the top half)
(defmacro part (esize) `(* q ,(floor 64 esize)))

;; a narrow result (64 bits) in V[d]'s half Q: Q 0 clears the top half, Q
;; 1 keeps the low half
(defmacro set-narrow (v)
  (let ((x (gensym "V")))
    `(let ((,x ,v)) (set-reg vreg rd (if (= q 0) ,x (set-lane-le 64 (vreg rd) 1 ,x))))))

;; Int(X, unsigned) of a SIZE-bit X: U 1 unsigned, else signed
(defmacro int-of (size x u) `(if (= ,u 1) ,x (sext ,size ,x)))

(defmacro min-of (esize) (- (ash 1 (- esize 1))))
(defmacro max-of (esize) (- (ash 1 (- esize 1)) 1))
(defmacro mask-if (esize test) `(if ,test ,(- (ash 1 esize) 1) 0))

;; FPSR.QC, set by a saturation
(defmacro set-qc () `(set-reg-field fpsr qc 1))

;; The lane and its saturation test use the same exact integer, before
;; wrapping. A scalar exposes both bounds, a packed lane keeps the core
;; saturation operations so a map can reduce its flags across active lanes.
(defmacro satq-lane (size v u scalar flag)
  (let* ((unsigned (= u 1))
         (bits (if unsigned size (1- size)))
         (lo (if unsigned 0 (- (ash 1 bits))))
         (hi (1- (ash 1 bits))))
    (cond ((not scalar)
           (if flag
               `(= (,(if unsigned 'satu-p 'sats-p) ,size ,v) 1)
               (if unsigned `(satu ,size ,v) `(wrap ,size (sats ,size ,v)))))
          (flag `(or (< ,v ,lo) (> ,v ,hi)))
          (t `(wrap ,size (if (< ,v ,lo) ,lo (if (> ,v ,hi) ,hi ,v)))))))

(defmacro satq (size i u &optional scalar)
  (let ((v (gensym "I")))
    `(let ((,v ,i))
       (when (satq-lane ,size ,v ,u ,scalar t) (set-qc))
       (satq-lane ,size ,v ,u ,scalar nil))))
(defmacro ssatq (size i) `(satq ,size ,i 0))
(defmacro usatq (size i) `(satq ,size ,i 1))

;;; ---- the modified immediates ----------------------------------------------------------------
;; MOVI, MVNI, ORR, BIC and FMOV (vector, immediate) share one body; the
;; shifts by immediate's vector forms with immh 0000 are these too (the
;; Sail's "SEE asimdimm"), so they run it as well
;; AdvSIMDExpandImm(op, cmode, imm8): the 64-bit immediate
(defmacro adv-simd-expand-imm (op cmode imm8)
  `(case (ash ,cmode -1)
     (0 (replicate 64 ,imm8 32))
     (1 (replicate 64 (ash ,imm8 8) 32))
     (2 (replicate 64 (ash ,imm8 16) 32))
     (3 (replicate 64 (ash ,imm8 24) 32))
     (4 (replicate 64 ,imm8 16))
     (5 (replicate 64 (ash ,imm8 8) 16))
     (6 (if (= (bit-at ,cmode 0) 0)
            (replicate 64 (logior (ash ,imm8 8) #xFF) 32)
            (replicate 64 (logior (ash ,imm8 16) #xFFFF) 32)))
     (t (cond ((and (= ,cmode 14) (= ,op 0)) (replicate 64 ,imm8 8))
              ((= ,cmode 14)
               (logior ,@(loop for k below 8 collect `(* (bit-at ,imm8 ,k) ,(ash #xFF (* 8 k))))))
              ((= ,op 0) (replicate 64 (vfp-expand-imm 32 ,imm8) 32))
              (t (vfp-expand-imm 64 ,imm8))))))
;; _logical: cmode<0> 1 below cmode 1100 is ORR (op 0) or BIC (op 1),
;; else MOVI (op 0) or MVNI (op 1), but op 1 with cmode 1110 is MOVI of a
;; doubleword and with 1111 FMOV of a double (Q 1 only)
(defmacro adv-simd-imm ()
  `(let* ((op (bit-at insn 29)) (cmode (bit-field insn 12 4))
          (imm8 (logior (ash (bit-field insn 16 3) 5) (bit-field insn 5 5)))
          (imm (adv-simd-expand-imm op cmode imm8)))
     (cond ((or (and (= op 1) (= cmode 15) (= q 0))
                (and (= cmode 15) (= (bit-at insn 11) 1)))
            (raise :illegal))
           ((and (= (bit-at cmode 0) 1) (< cmode 12))
            (a64-vmap 64 ((z rd)) (if (= op 0) (logior z imm) (logand z (lognot imm)))))
           ((and (= op 1) (< cmode 14)) (a64-vmap 64 () (lognot imm)))
           (t (a64-vmap 64 () imm)))))
