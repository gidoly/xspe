;;;; neon-mem.lisp - Advanced SIMD's element and structure loads and stores: VLD1-VLD4, VST1-VST4.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As vfp.lisp: [instrs32]'s decode and execute functions, an A32 and a T32
;;;; encoding on one body (DEFVFP). Three forms:
;;;;
;;;;  * multiple structures (VLDn, VSTn "m"): bits 11-8, the type, give the
;;;;    structure size n (1-4), the registers of each member (VLD1's 1-4, VLD2's
;;;;    1 or 2) and the spacing of the members (1 or 2, "inc"). Every type is
;;;;    one body here (NEON-LDST-MULTI), so T32's VLD3 and VLD4 encodings,
;;;;    whose type field is whole, take any type; one with none is UNDEFINED.
;;;;    Element e of member k of register r is at the address plus
;;;;    ((r * elements + e) * n + k) * ebytes;
;;;;  * one lane (VLDn, VSTn "1"): element index of D[d + k * inc] for k below
;;;;    n, at the address plus k * ebytes;
;;;;  * all lanes (VLDn "a"): element k replicated into D[d + k * inc] (VLD1:
;;;;    into one or two registers).
;;;;
;;;; The address is Rn's, which must be aligned to the alignment the align
;;;; or index_align field asks for (else :alignment, before any access); the
;;;; elements are MemU's, any alignment at EL0 (SCTLR.A 0). Data is
;;;; little-endian. The write-back: none for Rm 15, the bytes transferred for
;;;; Rm 13, else Rm. Rn 15 and a register list past D31 are UNPREDICTABLE.

(in-package :isa.a32)

;; the write-back of BYTES transferred
(defmacro neon-wback (bytes)
  `(unless (= rm 15) (set-r rn (wrap 32 (+ (r rn) (if (= rm 13) ,bytes (r rm)))))))

;; the address check: Rn aligned to ALIGN bytes (1: none)
(defmacro neon-aligned-p (addr align) `(= (logand ,addr (- ,align 1)) 0))

;;; ---- multiple structures -------------------------------------------------------------

;; VLD1-4, VST1-4 (multiple structures) ([instrs32] VLD1_m_Op_A ... VST4_m_Op_A)
(defmacro neon-ldst-multi (store)
  `(let* ((itype (bit-field insn 8 4))
          ;; the structure's size, the registers of a member, the members' spacing
          (sn (cond ((or (= itype 7) (= itype 10) (= itype 6) (= itype 2)) 1)
                    ((or (= itype 8) (= itype 9) (= itype 3)) 2)
                    ((or (= itype 4) (= itype 5)) 3)
                    ((or (= itype 0) (= itype 1)) 4)
                    (t 0)))
          (nregs (cond ((= itype 10) 2) ((= itype 6) 3) ((= itype 2) 4) ((= itype 3) 2) (t 1)))
          (inc (if (or (= itype 9) (= itype 3) (= itype 5) (= itype 1)) 2 1))
          (dd (dn-of vd d))
          (alignment (if (= sn 3)
                         (if (= (bit-at align 0) 1) 8 1)
                         (if (= align 0) 1 (ash 4 align)))))
     (cond ((or (= sn 0)
                (and (or (= itype 7) (= itype 6)) (= (bit-at align 1) 1))
                (and (= itype 10) (= align 3))
                (and (> sn 1) (= size 3))
                (and (or (= itype 8) (= itype 9)) (= align 3))
                (and (= sn 3) (= (bit-at align 1) 1)))
            (raise :illegal))
           ((or (= rn 15) (> (+ dd (* (- sn 1) inc) (- nregs 1)) 31)) (raise :unpredictable))
           (t
            (let ((addr (r rn)))
              (if (not (neon-aligned-p addr alignment))
                  (raise :alignment)
                  (progn
                    (neon-sized (0 1 2 3)
                      (dotimes (rr nregs)
                        (dotimes (e (floor 64 esize))
                          (dotimes (k sn)
                            (let ((a (wrap 32 (+ addr (* (ash esize -3) (+ k (* sn (+ e (* rr (floor 64 esize)))))))))
                                  (reg (+ dd (* k inc) rr)))
                              ,(if store
                                   '(set-mem esize a (el esize (dreg reg) e))
                                   '(set-dreg reg (set-lane-le esize (dreg reg) e (mem esize a)))))))))
                    (neon-wback (* 8 sn nregs)))))))))

;;; ---- one lane ----------------------------------------------------------------------

;; VLDn, VSTn (single n-element structure to one lane) ([instrs32]
;; VLD1_1_Op_A ...): SN the structure's size, EBYTES the element's (the
;; encoding's), the index, spacing and alignment from index_align
(defmacro neon-ldst-lane (store sn ebytes)
  (let* ((ia 'index-align)
         (index (ecase ebytes (1 `(bit-field ,ia 1 3)) (2 `(bit-field ,ia 2 2)) (4 `(bit-at ,ia 3))))
         (inc (if (= sn 1) 1 (ecase ebytes (1 1) (2 `(+ 1 (bit-at ,ia 1))) (4 `(+ 1 (bit-at ,ia 2))))))
         (undef (ecase sn
                  (1 (ecase ebytes
                       (1 `(/= (bit-at ,ia 0) 0))
                       (2 `(/= (bit-at ,ia 1) 0))
                       (4 `(or (/= (bit-at ,ia 2) 0) (= (bit-field ,ia 0 2) 1) (= (bit-field ,ia 0 2) 2)))))
                  (2 (if (= ebytes 4) `(/= (bit-at ,ia 1) 0) nil))
                  (3 (ecase ebytes (1 `(/= (bit-at ,ia 0) 0)) (2 `(/= (bit-at ,ia 0) 0)) (4 `(/= (bit-field ,ia 0 2) 0))))
                  (4 (if (= ebytes 4) `(= (bit-field ,ia 0 2) 3) nil))))
         (align (ecase sn
                  (1 (ecase ebytes (1 1) (2 `(if (= (bit-at ,ia 0) 1) 2 1)) (4 `(if (= (bit-field ,ia 0 2) 0) 1 4))))
                  (2 `(if (= (bit-at ,ia 0) 1) ,(* 2 ebytes) 1))
                  (3 1)
                  (4 (ecase ebytes
                       (1 `(if (= (bit-at ,ia 0) 1) 4 1))
                       (2 `(if (= (bit-at ,ia 0) 1) 8 1))
                       (4 `(if (= (bit-field ,ia 0 2) 0) 1 (ash 4 (bit-field ,ia 0 2))))))))
         (esize (* 8 ebytes)))
    `(let ((dd (dn-of vd d)) (inc ,inc) (index ,index))
       (cond (,(or undef nil) (raise :illegal))
             ((or (= rn 15) (> (+ dd (* ,(- sn 1) inc)) 31)) (raise :unpredictable))
             (t
              (let ((addr (r rn)))
                (if (not (neon-aligned-p addr ,align))
                    (raise :alignment)
                    (progn
                      (dotimes (k ,sn)
                        (let ((a (wrap 32 (+ addr (* ,ebytes k)))) (reg (+ dd (* k inc))))
                          ,(if store
                               `(set-mem ,esize a (el ,esize (dreg reg) index))
                               `(set-dreg reg (set-lane-le ,esize (dreg reg) index (mem ,esize a))))))
                      (neon-wback ,(* sn ebytes))))))))))

;;; ---- all lanes ---------------------------------------------------------------------

;; VLDn (single n-element structure to all lanes) ([instrs32] VLD1_a_Op_A
;; ...): element k replicated in D[d + k * inc]; VLD1's into T + 1
;; registers. VLD4's size 11 is 4-byte elements aligned to 16
(defmacro neon-ld-all (sn)
  `(let* ((dd (dn-of vd d))
          (ebytes (if (= size 3) 4 (ash 1 size)))
          (inc ,(if (= sn 1) 1 '(+ tt 1)))
          (nregs ,(if (= sn 1) '(+ tt 1) 1))
          (alignment ,(ecase sn
                        (1 '(if (= a 1) ebytes 1))
                        (2 '(if (= a 1) (* 2 ebytes) 1))
                        (3 1)
                        (4 '(cond ((= size 3) 16) ((= a 0) 1) ((= size 2) 8) (t (* 4 ebytes)))))))
     (cond (,(ecase sn
               (1 '(or (= size 3) (and (= size 0) (= a 1))))
               (2 '(= size 3))
               (3 '(or (= size 3) (= a 1)))
               (4 '(and (= size 3) (= a 0))))
            (raise :illegal))
           ((or (= rn 15) (> (+ dd (* ,(- sn 1) inc) (- nregs 1)) 31)) (raise :unpredictable))
           (t
            (let ((addr (r rn)))
              (if (not (neon-aligned-p addr alignment))
                  (raise :alignment)
                  (let ((size (if (= size 3) 2 size)))
                    (neon-sized (0 1 2)
                      (dotimes (k ,sn)
                        (let ((x (mem esize (wrap 32 (+ addr (* (ash esize -3) k))))))
                          (dotimes (rr nregs) (set-dreg (+ dd (* k inc) rr) (lanes esize (i) x))))))
                    (neon-wback (* ,sn ebytes)))))))))

;;; ---- A32 and T32 ----------------------------------------------------------------------
(defvfp (vld1-m-a1 vld1-m-t1) (neon-ldst-multi nil))
(defvfp (vld1-m-a2 vld1-m-t2) (neon-ldst-multi nil))
(defvfp (vld1-m-a3 vld1-m-t3) (neon-ldst-multi nil))
(defvfp (vld1-m-a4 vld1-m-t4) (neon-ldst-multi nil))
(defvfp (vld2-m-a1 vld2-m-t1) (neon-ldst-multi nil))
(defvfp (vld2-m-a2 vld2-m-t2) (neon-ldst-multi nil))
(defvfp (vld3-m-a1 vld3-m-t1) (neon-ldst-multi nil))
(defvfp (vld4-m-a1 vld4-m-t1) (neon-ldst-multi nil))
(defvfp (vst1-m-a1 vst1-m-t1) (neon-ldst-multi t))
(defvfp (vst1-m-a2 vst1-m-t2) (neon-ldst-multi t))
(defvfp (vst1-m-a3 vst1-m-t3) (neon-ldst-multi t))
(defvfp (vst1-m-a4 vst1-m-t4) (neon-ldst-multi t))
(defvfp (vst2-m-a1 vst2-m-t1) (neon-ldst-multi t))
(defvfp (vst2-m-a2 vst2-m-t2) (neon-ldst-multi t))
(defvfp (vst3-m-a1 vst3-m-t1) (neon-ldst-multi t))
(defvfp (vst4-m-a1 vst4-m-t1) (neon-ldst-multi t))

(defvfp (vld1-1-a1 vld1-1-t1) (neon-ldst-lane nil 1 1))
(defvfp (vld1-1-a2 vld1-1-t2) (neon-ldst-lane nil 1 2))
(defvfp (vld1-1-a3 vld1-1-t3) (neon-ldst-lane nil 1 4))
(defvfp (vld2-1-a1 vld2-1-t1) (neon-ldst-lane nil 2 1))
(defvfp (vld2-1-a2 vld2-1-t2) (neon-ldst-lane nil 2 2))
(defvfp (vld2-1-a3 vld2-1-t3) (neon-ldst-lane nil 2 4))
(defvfp (vld3-1-a1 vld3-1-t1) (neon-ldst-lane nil 3 1))
(defvfp (vld3-1-a2 vld3-1-t2) (neon-ldst-lane nil 3 2))
(defvfp (vld3-1-a3 vld3-1-t3) (neon-ldst-lane nil 3 4))
(defvfp (vld4-1-a1 vld4-1-t1) (neon-ldst-lane nil 4 1))
(defvfp (vld4-1-a2 vld4-1-t2) (neon-ldst-lane nil 4 2))
(defvfp (vld4-1-a3 vld4-1-t3) (neon-ldst-lane nil 4 4))
(defvfp (vst1-1-a1 vst1-1-t1) (neon-ldst-lane t 1 1))
(defvfp (vst1-1-a2 vst1-1-t2) (neon-ldst-lane t 1 2))
(defvfp (vst1-1-a3 vst1-1-t3) (neon-ldst-lane t 1 4))
(defvfp (vst2-1-a1 vst2-1-t1) (neon-ldst-lane t 2 1))
(defvfp (vst2-1-a2 vst2-1-t2) (neon-ldst-lane t 2 2))
(defvfp (vst2-1-a3 vst2-1-t3) (neon-ldst-lane t 2 4))
(defvfp (vst3-1-a1 vst3-1-t1) (neon-ldst-lane t 3 1))
(defvfp (vst3-1-a2 vst3-1-t2) (neon-ldst-lane t 3 2))
(defvfp (vst3-1-a3 vst3-1-t3) (neon-ldst-lane t 3 4))
(defvfp (vst4-1-a1 vst4-1-t1) (neon-ldst-lane t 4 1))
(defvfp (vst4-1-a2 vst4-1-t2) (neon-ldst-lane t 4 2))
(defvfp (vst4-1-a3 vst4-1-t3) (neon-ldst-lane t 4 4))

(defvfp (vld1-a-a1 vld1-a-t1) (neon-ld-all 1))
(defvfp (vld2-a-a1 vld2-a-t1) (neon-ld-all 2))
(defvfp (vld3-a-a1 vld3-a-t1) (neon-ld-all 3))
(defvfp (vld4-a-a1 vld4-a-t1) (neon-ld-all 4))
