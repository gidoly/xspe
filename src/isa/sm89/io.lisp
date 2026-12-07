;;;; io.lisp - SM89 attributes, system values, uniform constant loads and refused Ada tensor ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sm89)

(defmacro ain-word (a) `(aref (sm89-ain cpu) (ash ,a -2)))
(defmacro aout-word (a) `(aref (sm89-aout cpu) (ash ,a -2)))

(defmacro with-attr ((a n) &body body)
  `(if (> (+ ,a (* 4 ,n)) (* 4 +attr-words+))
       (raise :not-described)
       (progn ,@body)))

;;; ---- ALD, AST ---------------------------------------------------------------------
(defsm89 ald (:doc "ALD: attribute words to registers")
  (let ((a (logandc2 (wrap 32 (+ (reg gpr ra) addr)) 3)) (n (+ size 1)))
    (if (or (/= patch-phys 0) (/= vtx 255))
        (raise :not-described)
        (with-attr (a n)
          (dotimes (k n)
            (set-reg gpr (wrap 8 (+ rd k))
                     (if (= output 1) (aout-word (+ a (* 4 k))) (ain-word (+ a (* 4 k))))))))))

(defsm89 ast (:doc "AST: registers to output attribute words")
  (let ((a (logandc2 (wrap 32 (+ (reg gpr ra) addr)) 3)) (n (+ size 1)))
    (if (or (/= patch-phys 0) (/= vtx 255))
        (raise :not-described)
        (with-attr (a n)
          (dotimes (k n)
            (setf (aout-word (+ a (* 4 k))) (reg gpr (if (= data 255) 255 (wrap 8 (+ data k))))))))))

;;; ---- IPA, IPA.U -------------------------------------------------------------------
(defsm89 ipa (:doc "IPA: an interpolated input attribute word")
  (if (or (/= roff 255) (/= ra 0) (> freq 1) (> loc 1) (/= pred-d 7))
      (raise :not-described)
      (set-reg gpr rd (ain-word (* 4 attr)))))

(defsm89 ipa-u (:doc "IPA.U: an input attribute word at a uniform register's address")
  (let ((a (logandc2 (wrap 32 (+ (reg ugpr ua) (* 4 attr))) 3)))
    (if (or (/= uidx 1) (/= roff 255) (> freq 1) (> loc 1) (/= pred-d 7))
        (raise :not-described)
        (with-attr (a 1)
          (set-reg gpr rd (ain-word a))))))

;;; ---- OUT, ISBERD, ISBEWR, QMMA: refused until their layers are described ----------
(defsm89 out-rr (:doc "OUT: a geometry program's emit or cut") (raise :not-described))
(defsm89 out-ir (:doc "OUT: a geometry program's emit or cut") (raise :not-described))
(defsm89 out-cr (:doc "OUT: a geometry program's emit or cut") (raise :not-described))
(defsm89 out-ur (:doc "OUT: a geometry program's emit or cut") (raise :not-described))
(defsm89 isberd (:doc "ISBERD: a stage buffer's word (mesh stages)") (raise :not-described))
(defsm89 isbewr (:doc "ISBEWR: a word to a stage buffer (mesh stages)") (raise :not-described))
(defsm89 qmma (:doc "QMMA: Ada FP8 quarter-precision tensor MMA (not described yet)") (raise :not-described))

;;; ---- S2R, S2UR --------------------------------------------------------------------
(defmacro sysreg (n)
  `(let ((lane (sm89-lane cpu)) (n ,n))
     (case n
       (#x00 lane)
       (#x38 (ash 1 lane))
       (#x39 (- (ash 1 lane) 1))
       (#x3a (wrap 32 (- (ash 2 lane) 1)))
       (#x3b (wrap 32 (lognot (- (ash 2 lane) 1))))
       (#x3c (wrap 32 (lognot (- (ash 1 lane) 1))))
       (t (aref (sm89-sv cpu) n)))))

(defsm89 s2r (:doc "S2R: a system register") (set-reg gpr rd (sysreg sr)))
(defsm89 s2ur (:doc "S2UR: a system register into a uniform register") (set-reg ugpr urd (sysreg sr)))

;;; ---- ULDC, ULDC.IDX ---------------------------------------------------------------
(defmacro cbuf-typed (b a kind)
  `(let* ((w (cbuf ,b ,a)) (k ,kind))
     (case k
       (0 (bit-field w (* 8 (logand ,a 3)) 8))
       (1 (wrap 32 (sext 8 (bit-field w (* 8 (logand ,a 3)) 8))))
       (2 (bit-field w (* 8 (logand ,a 2)) 16))
       (3 (wrap 32 (sext 16 (bit-field w (* 8 (logand ,a 2)) 16))))
       (t w))))

(defmacro uldc-body (a)
  `(let ((a ,a))
     (if (> type 5)
         (raise :not-described)
         (progn
           (set-reg ugpr urd (cbuf-typed bank a type))
           (when (and (= type 5) (/= urd 63))
             (set-reg ugpr (wrap 6 (+ urd 1)) (cbuf bank (+ a 4))))))))

(defsm89 uldc (:doc "ULDC: a constant into a uniform register")
  (if (= bindless 1) (raise :not-described) (uldc-body offset)))

(defsm89 uldc-idx (:doc "ULDC.IDX: a constant at a uniform register's offset into a uniform register")
  (uldc-body (wrap 32 (+ (reg ugpr ua) (sext 16 offset)))))

(sm89-uniform-guard uldc uldc-idx)
