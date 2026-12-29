;;;; texdecg.lisp - the compressed texture decoders as grv: texdec.lisp's shaders where SX's sink is grv (sxgrv.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The same decoders as texdec.lisp's SPIR-V (lib/texfmt/bc.lisp and lib/texfmt/astc.lisp through sxgcd.lisp's builders),
;;;; the same parameter block (texdec.lisp's header: words 0 to 9) at binding 1 (sxgrv.lisp), two words
;;;; more for the codecs' tables (sxgcd.lisp):
;;;;   10  the constant pool's byte offset (*SXG-CD-POOL-DATA*)
;;;;   11  the scratch's byte offset (TEXDECG-FRAME x 64 bytes a thread of 16 invocations)
;;;; Invocation i is texel i (BC4 in R16: texels 2i and 2i + 1; a codec whose row has a :split: block i); a thread group is
;;;; 16 invocations. An invocation past the image does nothing.
;;;;
;;;;   (texdecg-body kind float)   the graph of decoder KIND (SXG-BEGIN to SXG-END) -> 1
;;;;   (texdecg-frame kind)        the words of its frame
;;;; The float outputs (BC4 and BC5 with flag bit 1: R32 / R32G32 SFLOAT) are texdec.lisp's
;;;; SX-UNORM-TO-F32 and SX-SNORM-TO-F32 as grv's float kinds: u2f(v) / 65535, and max(i2f(v) / 32767, -1)
;;;; (v the 16-bit channel, sign-extended for SNORM), each rounded to nearest even (fdiv exact: an
;;;; expansion on gen 9, docs/float.md).

(in-package :present)

(define-sxg-codecs)

(defparameter *texdecg-why* 0 "0, or why a body was not built (no reason is left: always 0)")

(defun texdecg-f32 (snorm v)
  "the 16-bit channel V (a node) as an R32 SFLOAT: UNORM u2f(v) / 65535, SNORM max(i2f(v) / 32767, -1)"
  (declare (type u32 snorm v))
  (if (= snorm 1)
      (sxg-node "fmax"
                (sxg-node "fdiv" (sxg-node "i2f" (sxg-node "asr" (sxg-node "shl" v (sxg-const 16)) (sxg-const 16)))
                          (sxg-const #x46FFFE00))
                (sxg-const #xBF800000))
      (sxg-node "fdiv" (sxg-node "u2f" (sxg-node "and" v (sxg-const #xFFFF))) (sxg-const #x477FFF00))))

(defun texdecg-src (off)
  "source word OFF (a node) of the block, clamped to the last (word 5)"
  (declare (type u32 off))
  (let ((idx (sxg-node "add" (sxg-param (sxg-const 1)) off)) (lim (sxg-param (sxg-const 5))))
    (declare (type u32 idx lim))
    (sxg-param (sxg-node "select" (sxg-node "ult" idx lim) idx lim))))

(defun texdecg-store (off v)
  "output word OFF (a node) := V"
  (declare (type u32 off v))
  (sxg-store 1 (sxg-node "add" (sxg-node "param" :imm 0)
                         (sxg-node "shl" (sxg-node "add" (sxg-param (sxg-const 2)) off) (sxg-const 2)))
             v))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun texdecg-call-form (fn args)
    "the call of core's FN on the nodes that ARGS (a row's) name"
    `(sxg-codec-call ,fn
                     ,@(mapcar (lambda (a)
                                 (cond ((integerp a) `(sxg-const ,a))
                                       ((eq a 'srgb) '(sxg-node "and" (sxg-param (sxg-const 7)) (sxg-const 1)))
                                       (t a)))
                               args))))

(defmacro texdecg-texel (kind outs)
  "codec KIND's texel (a node), of the rows whose texel is one of OUTS, on the nodes W0 .. W3, X, Y, BW, BH around it"
  `(case ,kind
     ,@(loop for row in *texdecs* for k from 1
             when (member (texdec-out row) outs)
               collect `(,k ,(texdecg-call-form (texdec-fn row) (texdec-args row))))
     (t 0)))

(defmacro texdecg-split-call (kind part)
  "part PART (0: the block's, 1: the texel's) of codec KIND's :split, on the nodes around it"
  `(case ,kind
     ,@(loop for row in *texdecs* for k from 1
             when (texdec-split row)
               collect `(,k ,(texdecg-call-form (first (nth part (texdec-split row))) (rest (nth part (texdec-split row))))))
     (t 0)))

(defun texdecg-r16 (kind t4)
  "texel T4 (a node) of an R16 texture KIND (BC4 or EAC_R UNORM/SNORM)"
  (declare (type u32 kind t4))
  (let* ((w (sxg-param (sxg-const 3))) (c4 (sxg-const 4))
         (py (sxg-node "udiv" t4 w)) (px (sxg-node "urem" t4 w))
         (bidx (sxg-node "add" (sxg-node "udiv" px c4) (sxg-node "mul" (sxg-node "udiv" py c4) (sxg-param (sxg-const 4)))))
         (wb (sxg-node "shl" bidx (sxg-const 1)))
         (w0 (texdecg-src wb)) (w1 (texdecg-src (sxg-node "add" wb (sxg-const 1))))
         (x (sxg-node "urem" px c4)) (y (sxg-node "urem" py c4)))
    (declare (type u32 w c4 py px bidx wb w0 w1 x y))
    (texdecg-texel kind (:r16))))

(defun texdecg-px-store (out)
  "the four 16-bit channels *BC6-PX* holds, packed, to output words OUT and OUT + 1"
  (declare (type u32 out))
  (let* ((r (sxg-codec-aref core::*bc6-px* (sxg-const 0)))
         (g (sxg-codec-aref core::*bc6-px* (sxg-const 1)))
         (b (sxg-codec-aref core::*bc6-px* (sxg-const 2)))
         (a (sxg-codec-aref core::*bc6-px* (sxg-const 3))))
    (declare (type u32 r g b a))
    (texdecg-store out (sxg-node "or" r (sxg-node "shl" g (sxg-const 16))))
    (texdecg-store (sxg-node "add" out (sxg-const 1)) (sxg-node "or" b (sxg-node "shl" a (sxg-const 16)))))
  nil)

(defun texdecg-frame (kind)
  "the words of decoder KIND's frame: its scratch is 64 bytes a word for each thread of 16 invocations"
  (declare (type u32 kind))
  (macrolet ((frames ()
               `(case kind
                  ,@(loop for row in *texdecs* for k from 1 collect `(,k (sxg-codec-frame ,(texdec-fn row))))
                  (t 0))))
    (frames)))

(defun texdecg-out-stride (w)
  "Output row stride in texels: header word 14 when > 0 (e.g. DX12 256B-aligned pitch), else tight W."
  (declare (type u32 w))
  (let ((op (sxg-param (sxg-const 14))))
    (declare (type u32 op))
    (sxg-node "select" (sxg-node "ult" (sxg-const 0) op) op w)))

(defun texdecg-blocks (kind tidx texels &optional (padded 0))
  "decoder KIND's graph where its row has a :split: invocation TIDX is a block, prepared once, then a loop over its
   texels that are in the image (a word a texel; when PADDED /= 0, honour header word 14 padded row stride)"
  (declare (type u32 kind tidx texels padded))
  (let* ((w (sxg-param (sxg-const 3))) (nbx (sxg-param (sxg-const 4)))
         (stride (if (/= padded 0) (texdecg-out-stride w) w))
         (h (if (/= padded 0) (sxg-node "udiv" texels w) 0))
         (sized (if (texdec-sized-kind-p kind) 1 0))
         (bw (if (= sized 1) (sxg-param (sxg-const 8)) (sxg-const 4)))
         (bh (if (= sized 1) (sxg-param (sxg-const 9)) (sxg-const 4)))
         (x0 (sxg-node "mul" (sxg-node "urem" tidx nbx) bw))
         (y0 (if (/= padded 0) (sxg-node "mul" (sxg-node "udiv" tidx nbx) bh) 0))
         (row0 (if (/= padded 0)
                   (sxg-node "mul" y0 stride)
                   (sxg-node "mul" (sxg-node "mul" (sxg-node "udiv" tidx nbx) bh) w)))
         (m (sxg-when-begin (if (/= padded 0)
                                (sxg-node "band" (sxg-node "ult" x0 w) (sxg-node "ult" y0 h))
                                (sxg-node "ult" (sxg-node "add" row0 x0) texels))))
         (two (if (texdec-8byte-block-p kind) 1 0))
         (wb (sxg-node "shl" tidx (sxg-const (if (= two 1) 1 2))))
         (w0 (texdecg-src wb)) (w1 (texdecg-src (sxg-node "add" wb (sxg-const 1))))
         (w2 (if (= two 1) 0 (texdecg-src (sxg-node "add" wb (sxg-const 2)))))
         (w3 (if (= two 1) 0 (texdecg-src (sxg-node "add" wb (sxg-const 3))))))
    (declare (type u32 w nbx stride h sized bw bh x0 y0 row0 m two wb w0 w1 w2 w3) (ignorable w2 w3))
    (texdecg-split-call kind 0)
    ;; the values carried: X, Y and the row's first texel
    (setf (aref *sxg-vals* 0) (sxg-const 0) (aref *sxg-vals* 1) (sxg-const 0) (aref *sxg-vals* 2) row0)
    (dotimes (k 3) (setf (aref *sxg-vtys* k) isel::+grv-u32+))
    (let* ((lp (sxg-loop-begin 3)) (x (aref *sxg-vals* 0)) (y (aref *sxg-vals* 1)) (row (aref *sxg-vals* 2))
           (px (sxg-node "add" x0 x))
           (py (if (/= padded 0) (sxg-node "add" y0 y) 0))
           (at (sxg-node "add" row px))
           (in (sxg-when-begin (if (/= padded 0)
                                   (sxg-node "band" (sxg-node "ult" px w) (sxg-node "ult" py h))
                                   (sxg-node "band" (sxg-node "ult" px w) (sxg-node "ult" at texels))))))
      (declare (type u32 lp x y row px py at in))
      (texdecg-store at (texdecg-split-call kind 1))
      (sxg-when-end in)
      (let* ((x1 (sxg-node "add" x (sxg-const 1))) (end (sxg-node "eq" x1 bw))
             (y1 (sxg-node "add" y (sxg-node "select" end (sxg-const 1) (sxg-const 0)))))
        (declare (type u32 x1 end y1))
        (setf (aref *sxg-vals* 0) (sxg-node "select" end (sxg-const 0) x1) (aref *sxg-vals* 1) y1
              (aref *sxg-vals* 2) (sxg-node "add" row (sxg-node "select" end stride (sxg-const 0))))
        (dotimes (k 3) (setf (aref *sxg-vtys* k) isel::+grv-u32+))
        (sxg-loop-end lp 3 (sxg-node "ult" y1 bh))))
    (sxg-when-end m))
  nil)

(defun texdecg-body (kind float &optional (padded 0))
  "the graph of decoder KIND, its float output when FLOAT 1 (and padded row stride via header word 14 when PADDED /= 0) -> 1, or 0 (*TEXDECG-WHY*)"
  (declare (type u32 kind float padded))
  (setq *texdecg-why* 0)
  (sxg-begin)
  (let* ((tidx (sx (+ (sxg-gid 0) (* (sxg-gid 1) (param 6))))) (texels (sxg-param (sxg-const 0))))
    (declare (type u32 tidx texels))
    (if (= *sxg-cd-priv-shift* 2)
        (sxg-codec-begin 0 0 tidx 0)
        (sxg-codec-begin (sxg-param (sxg-const 10)) (sxg-param (sxg-const 11)) tidx (texdecg-frame kind)))
    (macrolet ((zeros ()
                 `(case kind
                    ,@(loop for row in *texdecs* for k from 1 collect `(,k (sxg-codec-zero ,(texdec-fn row)))))))
      (zeros))
    (when (texdec-split-kind-p kind)
      (texdecg-blocks kind tidx texels padded)
      (sxg-end)
      (return-from texdecg-body 1))
    (if (and (= float 0) (texdec-r16-kind-p kind))
        ;; R16, two texels an invocation: 2i, and 2i + 1 when there is one
        (let* ((t0 (sxg-node "shl" tidx (sxg-const 1))) (m (sxg-when-begin (sxg-node "ult" t0 texels))))
          (declare (type u32 t0 m))
          (let* ((v0 (texdecg-r16 kind t0))
                 (t1 (sxg-node "add" t0 (sxg-const 1))) (tok (sxg-if-begin (sxg-node "ult" t1 texels))))
            (declare (type u32 v0 t1 tok))
            (setf (aref *sxg-vals* 0) (texdecg-r16 kind t1) (aref *sxg-vtys* 0) isel::+grv-u32+)
            (sxg-if-else tok 1)
            (setf (aref *sxg-vals* 0) (sxg-const 0) (aref *sxg-vtys* 0) isel::+grv-u32+)
            (sxg-if-end tok 1)
            (if (/= padded 0)
                (let* ((w (sxg-param (sxg-const 3)))
                       (op (sxg-param (sxg-const 14)))
                       (dst-w (sxg-node "select" (sxg-node "ult" (sxg-const 0) op)
                                        (sxg-node "add" (sxg-node "mul" (sxg-node "udiv" t0 w) (sxg-node "shr" op (sxg-const 1)))
                                                  (sxg-node "shr" (sxg-node "urem" t0 w) (sxg-const 1)))
                                        tidx)))
                  (declare (type u32 w op dst-w))
                  (texdecg-store dst-w (sxg-node "or" v0 (sxg-node "shl" (aref *sxg-vals* 0) (sxg-const 16)))))
                (texdecg-store tidx (sxg-node "or" v0 (sxg-node "shl" (aref *sxg-vals* 0) (sxg-const 16))))))
          (sxg-when-end m))
        (let ((m (sxg-when-begin (sxg-node "ult" tidx texels))))
          (declare (type u32 m))
          (cond
            ((texdec-one-texel-p kind)
             (let* ((w0 (texdecg-src tidx))
                    (out-t (if (/= padded 0)
                               (let* ((w (sxg-param (sxg-const 3)))
                                      (stride (texdecg-out-stride w)))
                                 (declare (type u32 w stride))
                                 (sxg-node "add" (sxg-node "mul" (sxg-node "udiv" tidx w) stride) (sxg-node "urem" tidx w)))
                               tidx)))
               (declare (type u32 w0 out-t))
               (macrolet ((texel ()
                            `(case kind
                               ,@(loop for row in *texdecs* for k from 1
                                       when (eql (texdec-opt row :block) 1)
                                         collect `(,k (sxg-codec-call ,(texdec-fn row) w0))))))
                 (texel))
               (texdecg-px-store (sxg-node "shl" out-t (sxg-const 1)))))
            ((and (= float 1) (texdec-r16-kind-p kind))
             ;; R16 to R32 SFLOAT: a texel an invocation
             (let* ((sn (if (texdec-snorm-kind-p kind) 1 0))
                    (out-t (if (/= padded 0)
                               (let* ((w (sxg-param (sxg-const 3)))
                                      (stride (texdecg-out-stride w)))
                                 (declare (type u32 w stride))
                                 (sxg-node "add" (sxg-node "mul" (sxg-node "udiv" tidx w) stride) (sxg-node "urem" tidx w)))
                               tidx)))
               (declare (type u32 sn out-t))
               (texdecg-store out-t (texdecg-f32 sn (texdecg-r16 kind tidx)))))
            (t
             (let* ((sized (if (texdec-sized-kind-p kind) 1 0)) (two (if (texdec-8byte-block-p kind) 1 0))
                    (w (sxg-param (sxg-const 3)))
                    (stride (if (/= padded 0) (texdecg-out-stride w) 0))
                    (bw (if (= sized 1) (sxg-param (sxg-const 8)) (sxg-const 4)))
                    (bh (if (= sized 1) (sxg-param (sxg-const 9)) (sxg-const 4)))
                    (py (sxg-node "udiv" tidx w)) (px (sxg-node "urem" tidx w))
                    (out-t (if (/= padded 0) (sxg-node "add" (sxg-node "mul" py stride) px) tidx))
                    (x (sxg-node "urem" px bw)) (y (sxg-node "urem" py bh))
                    (bidx (sxg-node "add" (sxg-node "udiv" px bw)
                                    (sxg-node "mul" (sxg-node "udiv" py bh) (sxg-param (sxg-const 4)))))
                    (wb (sxg-node "shl" bidx (sxg-const (if (= two 1) 1 2))))
                    (w0 (texdecg-src wb)) (w1 (texdecg-src (sxg-node "add" wb (sxg-const 1))))
                    (w2 (if (= two 1) 0 (texdecg-src (sxg-node "add" wb (sxg-const 2)))))
                    (w3 (if (= two 1) 0 (texdecg-src (sxg-node "add" wb (sxg-const 3))))))
               (declare (type u32 sized two w stride bw bh py px out-t x y bidx wb w0 w1 w2 w3))
               (cond
                 ((texdec-px-kind-p kind)
                  (texdecg-texel kind (:rgba16))
                  (texdecg-px-store (sxg-node "shl" out-t (sxg-const 1))))
                 ((and (= float 1) (texdec-float-kind-p kind))
                  ;; R32G32 SFLOAT: two words a texel
                  (let ((rg (texdecg-texel kind (:rg16))) (sn (if (texdec-snorm-kind-p kind) 1 0))
                        (o (sxg-node "shl" out-t (sxg-const 1))))
                    (declare (type u32 rg sn o))
                    (texdecg-store o (texdecg-f32 sn rg))
                    (texdecg-store (sxg-node "add" o (sxg-const 1))
                                   (texdecg-f32 sn (sxg-node "shr" rg (sxg-const 16))))))
                 (t (texdecg-store out-t (texdecg-texel kind (:rgba8 :rg16))))))))
          (sxg-when-end m))))
  (sxg-end)
  1)
