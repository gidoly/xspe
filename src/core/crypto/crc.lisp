;;;; crc.lisp - carryless multiplication and reflected CRC-32 primitives in the core vocabulary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Carryless product of the low W bits of A and B, producing an unsigned 2W-bit value.
(defmacro clmul (w a b)
  (let ((va (gensym "A")) (vb (gensym "B")) (p (gensym "P")) (k (gensym "K")))
    `(let ((,va (wrap ,w ,a)) (,vb (wrap ,w ,b)) (,p 0))
       (declare (type (unsigned-byte ,(* 2 w)) ,va ,p)
                (type (unsigned-byte ,w) ,vb))
       (dotimes (,k ,w ,p)
         (when (/= (logand (ash ,vb (- ,k)) 1) 0)
           (setq ,p (logxor ,p (ash ,va ,k))))))))

;; Reflected 32-bit CRC over the low BITS bits of VAL starting from 32-bit CRC,
;; using reflected 32-bit generator polynomial POLY (#x82F63B78 for CRC-32C, #xEDB88320 for CRC-32).
(defmacro crc32-le (crc val bits poly)
  (let ((c (gensym "C")) (v (gensym "V")) (p (gensym "P")) (k (gensym "K")) (b (gensym "B")))
    `(let ((,c (wrap 32 ,crc)) (,v ,val) (,p (wrap 32 ,poly)))
       (declare (type u64 ,c ,v ,p))
       (dotimes (,k ,bits (wrap 32 ,c))
         (let ((,b (logand (logxor ,c ,v) 1)))
           (declare (type u64 ,b))
           (setq ,c (logxor (ash ,c -1) (if (= ,b 1) ,p 0))
                 ,v (ash ,v -1)))))))

;;; ---- Pure GF(2) CRC-32 folding & slicing-by-8 constant derivation (compile-time) ----------
;;; The constants that a CRC is folded with come from the 33-bit normal generator polynomial POLY33
;;; (#x104C11DB7 for IEEE CRC-32, #x11EDC6F41 for CRC-32C); none is written down.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun crc32-bitrev (x w)
    "Reverse the low W bits of non-negative integer X."
    (let ((r 0))
      (dotimes (i w r)
        (when (logbitp i x)
          (setq r (logior r (ash 1 (- w 1 i))))))))

  (defun crc32-poly-mod (n poly33)
    "Compute x^N mod POLY33 in GF(2)[x], returning a 32-bit normal remainder."
    (let ((r 1))
      (dotimes (i n r)
        (declare (ignore i))
        (setq r (ash r 1))
        (when (logbitp 32 r)
          (setq r (logxor r poly33))))))

  (defun crc32-fold-const (n poly33)
    "33-bit reflected folding constant for advancing a reflected CRC-32 state by N bits."
    (crc32-bitrev (crc32-poly-mod n poly33) 33))

  (defun crc32-slice8-table (poly-ref)
    "Build the 8x256 (2048-entry) slicing-by-8 reflected CRC-32 table for 32-bit reflected POLY-REF."
    (let ((tbl (make-array 2048 :element-type 'u32 :initial-element 0)))
      (dotimes (i 256)
        (let ((c i))
          (dotimes (b 8)
            (declare (ignore b))
            (setq c (if (logbitp 0 c) (logxor (ash c -1) poly-ref) (ash c -1))))
          (setf (aref tbl i) c)))
      (loop for s from 1 below 8 do
        (let ((base (* s 256)) (prev (* (- s 1) 256)))
          (dotimes (i 256)
            (let ((c (aref tbl (+ prev i))))
              (setf (aref tbl (+ base i))
                    (logxor (aref tbl (logand c #xFF)) (ash c -8)))))))
      tbl)))
