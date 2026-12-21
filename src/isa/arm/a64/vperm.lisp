;;;; vperm.lisp - A64 Advanced SIMD moves and permutes: DUP, INS, SMOV, UMOV, ZIP, UZP, TRN, EXT, TBL, TBX, and the modified immediates.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As vint.lisp. The element of DUP, INS, SMOV and UMOV is imm5's:
;;;; xxxx1 a byte, index imm5<4:1>; xxx10 a halfword, imm5<4:2>; xx100 a
;;;; word, imm5<4:3>; x1000 a doubleword, imm5<4>; x0000 undefined. The
;;;; modified immediate forms (MOVI, MVNI, ORR, BIC, FMOV (vector,
;;;; immediate)) overlap in their encodings, so one body serves them all:
;;;; it reads op, cmode and imm8 from the word and acts as the Sail's
;;;; AdvSIMDExpandImm and operation choice do, whichever encoding the
;;;; decoder picks (simd.lisp's ADV-SIMD-IMM, which the shifts by
;;;; immediate run for immh 0000 as well).

(in-package :isa.a64)

;; (by-imm5 (esizes...) body...): BODY for imm5's element size, ESIZE in it
;; a constant and INDEX bound to the element's index; a size not in ESIZES
;; undefined
(defmacro by-imm5 ((&rest esizes) &body body)
  `(cond
     ,@(loop for (es k) in '((8 0) (16 1) (32 2) (64 3))
             collect `((= (bit-field imm5 0 ,(+ k 1)) ,(ash 1 k))
                       ,(if (member es esizes)
                            `(let ((index (ash imm5 ,(- (+ k 1))))) ,@(sublis (list (cons 'esize es)) body))
                            '(raise :illegal))))
     (t (raise :illegal))))

;;; ---- DUP, INS, SMOV, UMOV ---------------------------------------------------------------------
;; _transfer_vector_cpy_dup: DUP (element): the element in each lane (the
;; scalar form, MOV, in the one)
(defa64 dup-advsimd-elt (:doc "dup (scalar, element)")
  (by-imm5 (8 16 32 64) (set-v rd esize (el esize (vreg rn) index))))
(defa64 dup-advsimd-elt-dup-simd (:doc "dup (element)")
  (by-imm5 (8 16 32 64)
    (if (and (= esize 64) (= q 0)) (raise :illegal) (let ((v (el esize (vreg rn) index))) (a64-vmap esize () v)))))
;; _transfer_integer_dup: DUP (general): Rn's low esize bits
(defa64 dup-advsimd-gen (:doc "dup (general)")
  (by-imm5 (8 16 32 64)
    (if (and (= esize 64) (= q 0)) (raise :illegal) (let ((v (xreg rn esize))) (a64-vmap esize () v)))))
;; _transfer_vector_insert: INS (element): Vn's element imm4 >> size into Vd's
(defa64 ins-advsimd-elt (:doc "ins (element)")
  (by-imm5 (8 16 32 64)
    (set-reg vreg rd (set-lane-le esize (vreg rd) index (el esize (vreg rn) (ash imm4 (- (integer-length (floor esize 16)))))))))
;; _transfer_integer_insert: INS (general)
(defa64 ins-advsimd-gen (:doc "ins (general)")
  (by-imm5 (8 16 32 64) (set-reg vreg rd (set-lane-le esize (vreg rd) index (xreg rn esize)))))
;; _transfer_integer_move_signed, _unsigned: SMOV to Wd (Q 0: a byte or
;; halfword) or Xd (Q 1: up to a word); UMOV to Wd (Q 0: up to a word) or
;; Xd (Q 1: a doubleword)
(defa64 smov-advsimd (:doc "smov")
  (if (= q 0)
      (by-imm5 (8 16) (set-x rd 32 (sext esize (el esize (vreg rn) index))))
      (by-imm5 (8 16 32) (set-x rd 64 (sext esize (el esize (vreg rn) index))))))
(defa64 umov-advsimd (:doc "umov")
  (if (= q 0)
      (by-imm5 (8 16 32) (set-x rd 32 (el esize (vreg rn) index)))
      (by-imm5 (64) (set-x rd 64 (el esize (vreg rn) index)))))

;;; ---- ZIP, UZP, TRN, EXT ------------------------------------------------------------------------
;; _permute_zip: ZIP1 (PART 0), ZIP2 (1): the elements of the half PART of
;; Vn and Vm interleaved
(defmacro zip (part)
  `(vsized (0 1 2 3)
     (a64-vmap esize ((a rn :raw) (b rm :raw))
       (let ((k (+ (ash e -1) (* ,part (ash (* (+ q 1) ,(list 'floor 64 'esize)) -1)))))
         (if (= (logand e 1) 0) (el esize a k) (el esize b k))))))
(defa64 zip1-advsimd (:doc "zip1") (zip 0))
(defa64 zip2-advsimd (:doc "zip2") (zip 1))
;; _permute_unzip: UZP1, UZP2: the even (odd) elements of Vm:Vn
(defmacro uzp (part) `(vsized (0 1 2 3) (a64-vmap esize ((a rn :raw) (b rm :raw)) (concat-el esize a b (+ (* 2 e) ,part)))))
(defa64 uzp1-advsimd (:doc "uzp1") (uzp 0))
(defa64 uzp2-advsimd (:doc "uzp2") (uzp 1))
;; _permute_transpose: TRN1, TRN2: element 2p from Vn, 2p + 1 from Vm, both
;; at 2p + PART
(defmacro trn (part)
  `(vsized (0 1 2 3)
     (a64-vmap esize ((a rn :raw) (b rm :raw))
       (let ((k (+ (- e (logand e 1)) ,part)))
         (if (= (logand e 1) 0) (el esize a k) (el esize b k))))))
(defa64 trn1-advsimd (:doc "trn1") (trn 0))
(defa64 trn2-advsimd (:doc "trn2") (trn 1))
;; _transfer_vector_extract: EXT: the bytes imm4 up of Vm:Vn; Q 0 with
;; imm4<3> 1 undefined
(defa64 ext-advsimd (:doc "ext")
  (if (and (= q 0) (= (bit-at imm4 3) 1))
      (raise :illegal)
      (a64-vmap 8 ((a rn :raw) (b rm :raw)) (concat-el 8 a b (+ e imm4)))))

;;; ---- TBL, TBX ------------------------------------------------------------------------------------
;; _transfer_vector_table: the table len + 1 registers from Vn (modulo 32),
;; byte i of register j byte 16j + i; an index past it gives 0 (TBL) or
;; keeps Vd's byte (TBX)
(defmacro tbl-body (tbx)
  `(case len
     ,@(loop for n from 0 to 3
             collect `(,n
                       (let ,(loop for k from 0 to n
                                   collect `(,(intern (format nil "T~D" k))
                                             ,(if (= k 0) '(vreg rn) `(vreg (logand (+ rn ,k) 31)))))
                         (a64-vmap 8 ((x rm) (z rd))
                           ,(labels ((build (k)
                                       (if (> k n)
                                           (if tbx 'z 0)
                                           `(if (< x ,(* 16 (1+ k)))
                                                (el 8 ,(intern (format nil "T~D" k)) (logand x 15))
                                                ,(build (1+ k))))))
                              (build 0))))))))
(defa64 tbl-advsimd (:doc "tbl") (tbl-body nil))
(defa64 tbx-advsimd (:doc "tbx") (tbl-body t))

;;; ---- MOVI, MVNI, ORR, BIC, FMOV (vector, immediate) --------------------------------------------
(defa64 movi-advsimd (:doc "movi") (adv-simd-imm))
(defa64 mvni-advsimd (:doc "mvni") (adv-simd-imm))
(defa64 orr-advsimd-imm (:doc "orr (vector, immediate)") (adv-simd-imm))
(defa64 bic-advsimd-imm (:doc "bic (vector, immediate)") (adv-simd-imm))
(defa64 fmov-advsimd (:doc "fmov (vector, immediate)") (adv-simd-imm))
