;;;; gfni.lisp - x86-64 GF2P8AFFINEQB and VGF2P8AFFINEQB forms (GFNI)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From the Intel SDM 325383-093US, Vol. 2A, GF2P8AFFINEQB / VGF2P8AFFINEQB:
;;;; each byte of the destination qwords 0..1 is transformed in GF(2) by an
;;;; 8x8 bit matrix (bit i of output reads row i = byte 7 - i of the qword's
;;;; 64-bit matrix) and XORed with imm8.

(in-package :isa.x86)

(macrolet ((defgf2p8affine (name opcode operands options x mat imm dst)
             (labels ((xor-tree (terms)
                        (if (= (length terms) 1)
                            (car terms)
                            (let ((mid (floor (length terms) 2)))
                              `(logxor ,(xor-tree (subseq terms 0 mid))
                                       ,(xor-tree (subseq terms mid)))))))
               `(defx86 ,name ,opcode ,operands ,@options
                  (let ((tx ,x) (tm ,mat) (ti ,imm) (out 0) (xb 0) (p 0) (res 0))
                    ,@(loop for b below 16
                            for q = (floor b 8)
                            for xoff = (* 8 b)
                            nconc
                            `((setq xb (bit-field tx ,xoff 8) res 0)
                              ,@(loop for i below 8
                                      for moff = (+ (* 64 q) (* 8 (- 7 i)))
                                      for bit-expr = (xor-tree
                                                      `((bit-at ti ,i)
                                                        ,@(loop for j below 8 collect `(bit-at p ,j))))
                                      nconc
                                      `((setq p (logand xb (bit-field tm ,moff 8)))
                                        (setq res (dpb ,bit-expr (byte 1 ,i) res))))
                              (setq out (dpb res (byte 8 ,xoff) out))))
                    (setq ,dst out))))))
  (defgf2p8affine gf2p8affineqb.xmm.xmm/m128.imm8 "66 0F 3A CE /r ib"
    ((dest :reg vec 128 :rw) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r))
    ((:asm "GF2P8AFFINEQB xmm1, xmm2/m128, imm8") (:page "GF2P8AFFINEQB") (:vlen 128) (:cpuid :gfni))
    dest src1 src2 dest)
  (defgf2p8affine vgf2p8affineqb.xmm.xmm.xmm/m128.imm8 "VEX.128.66.0F3A.W1 CE /r ib"
    ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128) (src3 :imm imm 8 :r))
    ((:asm "VGF2P8AFFINEQB xmm1, xmm2, xmm3/m128, imm8") (:page "GF2P8AFFINEQB") (:vlen 128) (:cpuid :avx :gfni))
    src1 src2 src3 dest))
