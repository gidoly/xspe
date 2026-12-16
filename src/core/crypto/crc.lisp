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
