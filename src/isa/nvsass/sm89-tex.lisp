;;;; tex.lisp - SM89 (Ada Lovelace) texture and surface instructions for one lane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Ada Lovelace (SM89) shares Ampere texture and surface instruction encodings
;;;; and semantics ([SCARLETNX] sm86_translate.c, sm86.sail, verified against
;;;; [DOCUMENTSASS] sm_89_instructions.txt):
;;;;
;;;;   TEX, TEX.B, TEX_U  sampled texture reads (DIM 61:3, LOD 87:3, DC 78:1,
;;;;     F16 79:1, SCR 60:1, AOFFI 76:1, RD2 64:8, MASK 72:4).
;;;;   TLD, TLD_U  integer texel fetch (LOD 87:3 -> 1 LZ, 3 LL; MS 78:1).
;;;;   TLD4, TLD4.B, TLD4_U  four-texel gather (COMP 87:2, DC 78:1, AOFFI 76:2).
;;;;   TXQ, TXQ.B, TXQ_U  texture size/mip query (QUERY 62:2 = 0).
;;;;   TMML  query mipmap level and lambda.
;;;;   TXD, TXD_U  explicit-gradient texture sample.
;;;;   SULD.P, SUST.P, SURED, SUATOM  formatted surface load/store/reduction/atomic.
;;;;
;;;; Refused (:not-described): cube arrays (dim 7), TLD on cube, texel offsets
;;;; (aoffi != 0), multisampled TLD (ms != 0), TEX LOD > 3, TLD LOD not in {1,3},
;;;; TLD4 on 1D/3D/1D_ARRAY, TXQ query != 0, .SCR with > 4 operands, and
;;;; unsupported surface atype/how combinations. Illegal encodings (dim 6 on
;;;; textures, aoffi 3 on TLD4, dim > 5 on surfaces) raise :illegal.

(in-package :isa.nvsass)

;;; ---- Hooks for ops without core shade primitives --------------------------------

(declaim (notinline sm89-tex-sample-grad sm89-tex-lod sm89-surf-load sm89-surf-store sm89-surf-atom))

(defun sm89-tex-sample-grad (k handle dim flags x y z dx0 dx1 dx2 dy0 dy1 dy2)
  "Component K of texture HANDLE sampled at X Y Z with explicit derivatives DX/DY -> bits. Here 0."
  (declare (type (unsigned-byte 8) k dim flags)
           (type (unsigned-byte 32) handle x y z dx0 dx1 dx2 dy0 dy1 dy2)
           (ignorable k handle dim flags x y z dx0 dx1 dx2 dy0 dy1 dy2))
  0)

(defun sm89-tex-lod (k handle dim flags x y z)
  "Component K of TMML for HANDLE at X Y Z -> bits. Here 0."
  (declare (type (unsigned-byte 8) k dim flags)
           (type (unsigned-byte 32) handle x y z)
           (ignorable k handle dim flags x y z))
  0)

(defun sm89-surf-load (k handle dim x y z)
  "Component K of formatted surface HANDLE at X Y Z -> bits. Here 0."
  (declare (type (unsigned-byte 8) k dim)
           (type (unsigned-byte 32) handle x y z)
           (ignorable k handle dim x y z))
  0)

(defun sm89-surf-store (handle dim mask x y z c0 c1 c2 c3)
  "Store components C0..C3 masked by MASK to surface HANDLE at X Y Z -> nil."
  (declare (type (unsigned-byte 8) dim mask)
           (type (unsigned-byte 32) handle x y z c0 c1 c2 c3)
           (ignorable handle dim mask x y z c0 c1 c2 c3))
  nil)

(defun sm89-surf-atom (handle dim how atype x y z val)
  "Atomic/reduction HOW of ATYPE (0 U32, 1 S32) with VAL on surface HANDLE at X Y Z -> old word. Here 0."
  (declare (type (unsigned-byte 8) dim how atype)
           (type (unsigned-byte 32) handle x y z val)
           (ignorable handle dim how atype x y z val))
  0)

;;; ---- Helpers --------------------------------------------------------------------

(defmacro sm89-tex-reg (r n)
  `(if (= ,r 255) 255 (min 255 (+ ,r ,n))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sm89-tex-code (kind name) (macroexpand-1 `(gfx-code ,kind ,name))))

(defmacro sm89-tex-handle-cb (h)
  "Read 32-bit handle from bound 19-bit cbuf reference H (bank at 18:14, word offset at 13:0)."
  `(let ((hv ,h))
     (declare (type (unsigned-byte 32) hv))
     (cbuf (ash hv -14) (ash (logand hv #x3FFF) 2))))

(defmacro sm89-tex-layer (r)
  `(int-to-f :f32 :rne (bit-field (reg gpr ,r) 0 16)))

(defmacro sm89-tex-halves (a b)
  `(logior (fcvt :f16 :f32 :rne ,a) (ash (fcvt :f16 :f32 :rne ,b) 16)))

(defmacro sm89-tex-op-reg (scr n0 n1 k)
  "Register index of operand K under normal (SCR=0) or scalarized (SCR=1) packing."
  `(let ((kk ,k))
     (declare (type (unsigned-byte 8) kk))
     (if (= ,scr 1)
         (let ((first (if (<= (+ ,n0 ,n1) 2) 1 2)))
           (declare (type (unsigned-byte 8) first))
           (if (< kk first) (sm89-tex-reg ra kk) (sm89-tex-reg rb (- kk first))))
         (if (< kk ,n0) (sm89-tex-reg ra kk) (sm89-tex-reg rb (- kk ,n0))))))

(defmacro sm89-tex-result-reg (k halves)
  "Destination register for result slot K: first 2 (1 if HALVES=1) in Rd.., rest in Rd2.. (or Rd.. if Rd2=RZ)."
  `(let ((kk ,k) (first (if (= ,halves 1) 1 2)))
     (declare (type (unsigned-byte 8) kk first))
     (if (and (< rd2 255) (>= kk first))
         (sm89-tex-reg rd2 (- kk first))
         (sm89-tex-reg rd kk))))

(defmacro sm89-tex-write-results (allow-f16 c0 c1 c2 c3)
  "Write selected MASK components from C0..C3 into Rd/Rd2, optionally packed as F16 pairs."
  `(let ((w0 ,c0) (w1 ,c1) (w2 ,c2) (w3 ,c3)
         (m (logand mask 15)))
     (declare (type (unsigned-byte 32) w0 w1 w2 w3) (type (unsigned-byte 8) m))
     (let* ((b0 (logbitp 0 m))
            (b1 (logbitp 1 m))
            (b2 (logbitp 2 m))
            (b3 (logbitp 3 m))
            (n (+ (if b0 1 0) (if b1 1 0) (if b2 1 0) (if b3 1 0)))
            (s0 (cond (b0 w0) (b1 w1) (b2 w2) (t w3)))
            (s1 (cond (b0 (cond (b1 w1) (b2 w2) (b3 w3) (t 0)))
                      (b1 (cond (b2 w2) (b3 w3) (t 0)))
                      ((and b2 b3) w3)
                      (t 0)))
            (s2 (cond ((and b0 b1 b2) w2)
                      ((and b3 (or (and b0 b1) (and b0 b2) (and b1 b2))) w3)
                      (t 0)))
            (s3 (if (= m 15) w3 0)))
       (declare (type (unsigned-byte 8) n) (type (unsigned-byte 32) s0 s1 s2 s3))
       (if ,(if (= allow-f16 1) '(= f16 1) nil)
           (progn
             (when (>= n 1) (set-reg gpr (sm89-tex-result-reg 0 1) (sm89-tex-halves s0 s1)))
             (when (>= n 3) (set-reg gpr (sm89-tex-result-reg 1 1) (sm89-tex-halves s2 s3))))
           (progn
             (when (>= n 1) (set-reg gpr (sm89-tex-result-reg 0 0) s0))
             (when (>= n 2) (set-reg gpr (sm89-tex-result-reg 1 0) s1))
             (when (>= n 3) (set-reg gpr (sm89-tex-result-reg 2 0) s2))
             (when (= n 4) (set-reg gpr (sm89-tex-result-reg 3 0) s3)))))))

;;; ---- TEX, TEX.B, TEX_U ----------------------------------------------------------

(defmacro sm89-tex-sample-arm (h-kind lod-kind sdim coords arr)
  (let* ((n0 (+ arr coords))
         (bindless (if (eq h-kind :b) 1 0))
         (has-lod (if (or (eq lod-kind 'bias) (eq lod-kind 'explicit-reg)) 1 0))
         (dc-base (+ n0 bindless))
         (h-expr (ecase h-kind
                   (:cb '(sm89-tex-handle-cb handle))
                   (:u '(reg ugpr ua))
                   (:b `(reg gpr (sm89-tex-op-reg scr ,n0 n1 ,n0)))))
         (lk (sm89-tex-code 'shade-lod (if (eq lod-kind 'explicit-reg) 'explicit lod-kind)))
         (sdim-c (sm89-tex-code 'shade-dim sdim)))
    `(let ((n1 (+ ,bindless ,has-lod dc)))
       (declare (type (unsigned-byte 8) n1))
       (if (and (= scr 1) (> (+ ,n0 n1) 4))
           (raise :not-described)
           (let* ((h ,h-expr)
                  (tx (reg gpr (sm89-tex-op-reg scr ,n0 n1 ,arr)))
                  (ty ,(if (>= coords 2) `(reg gpr (sm89-tex-op-reg scr ,n0 n1 ,(+ arr 1))) 0))
                  (tz ,(cond ((>= coords 3) `(reg gpr (sm89-tex-op-reg scr ,n0 n1 ,(+ arr 2))))
                             ((= arr 1) `(sm89-tex-layer (sm89-tex-op-reg scr ,n0 n1 0)))
                             (t 0)))
                  (tl ,(if (= has-lod 1) `(reg gpr (sm89-tex-op-reg scr ,n0 n1 ,dc-base)) 0))
                  (tr (if (= dc 1) (reg gpr (sm89-tex-op-reg scr ,n0 n1 ,(+ dc-base has-lod))) 0)))
             (declare (type (unsigned-byte 32) h tx ty tz tl tr))
             (if (= dc 1)
                 (sm89-tex-write-results 1
                   (shade-tex-sample 0 h ,sdim-c ,lk ,(if (= arr 1) 6 2) tx ty tz tr tl)
                   (fconst :f32 0.0) (fconst :f32 0.0) (fconst :f32 1.0))
                 (sm89-tex-write-results 1
                   (shade-tex-sample 0 h ,sdim-c ,lk ,(if (= arr 1) 4 0) tx ty tz 0 tl)
                   (shade-tex-sample 1 h ,sdim-c ,lk ,(if (= arr 1) 4 0) tx ty tz 0 tl)
                   (shade-tex-sample 2 h ,sdim-c ,lk ,(if (= arr 1) 4 0) tx ty tz 0 tl)
                   (shade-tex-sample 3 h ,sdim-c ,lk ,(if (= arr 1) 4 0) tx ty tz 0 tl))))))))

(defmacro sm89-tex-sample-dim (h-kind lod-kind)
  `(case dim
     (0 (sm89-tex-sample-arm ,h-kind ,lod-kind dim-1d 1 0))
     (1 (sm89-tex-sample-arm ,h-kind ,lod-kind dim-2d 2 0))
     (2 (sm89-tex-sample-arm ,h-kind ,lod-kind dim-3d 3 0))
     (3 (sm89-tex-sample-arm ,h-kind ,lod-kind dim-cube 3 0))
     (4 (sm89-tex-sample-arm ,h-kind ,lod-kind dim-1d 1 1))
     (5 (sm89-tex-sample-arm ,h-kind ,lod-kind dim-2d 2 1))
     (6 (raise :illegal))
     (t (raise :not-described))))

(defmacro sm89-tex-body (h-kind)
  `(cond ((= dim 6) (raise :illegal))
         ((/= aoffi 0) (raise :not-described))
         (t (case lod
              (0 (sm89-tex-sample-dim ,h-kind implicit))
              (1 (sm89-tex-sample-dim ,h-kind explicit))
              (2 (sm89-tex-sample-dim ,h-kind bias))
              (3 (sm89-tex-sample-dim ,h-kind explicit-reg))
              (t (raise :not-described))))))

(defsm89 tex (:doc "TEX: sampled texture read using bound handle") (sm89-tex-body :cb))
(defsm89 tex-b (:doc "TEX.B: sampled texture read using bindless GPR handle") (sm89-tex-body :b))
(defsm89 tex-u (:doc "TEX.U: sampled texture read using uniform register handle") (sm89-tex-body :u))

;;; ---- TLD, TLD_U -----------------------------------------------------------------

(defmacro sm89-tld-arm (h-kind lod-reg-p sdim coords arr)
  (let* ((n0 (+ arr coords))
         (n1 (if lod-reg-p 1 0))
         (h-expr (ecase h-kind (:cb '(sm89-tex-handle-cb handle)) (:u '(reg ugpr ua))))
         (sdim-c (sm89-tex-code 'shade-dim sdim)))
    `(if (and (= scr 1) (> ,(+ n0 n1) 4))
         (raise :not-described)
         (let* ((h ,h-expr)
                (tx (reg gpr (sm89-tex-op-reg scr ,n0 ,n1 ,arr)))
                (ty ,(if (>= coords 2) `(reg gpr (sm89-tex-op-reg scr ,n0 ,n1 ,(+ arr 1))) 0))
                (tz ,(cond ((>= coords 3) `(reg gpr (sm89-tex-op-reg scr ,n0 ,n1 ,(+ arr 2))))
                           ((= arr 1) `(bit-field (reg gpr (sm89-tex-op-reg scr ,n0 ,n1 0)) 0 16))
                           (t 0)))
                (tl ,(if lod-reg-p `(reg gpr (sm89-tex-op-reg scr ,n0 ,n1 ,n0)) 0)))
           (declare (type (unsigned-byte 32) h tx ty tz tl))
           (sm89-tex-write-results 1
             (shade-tex-fetch 0 h ,sdim-c ,(if (= arr 1) 4 0) tx ty tz tl)
             (shade-tex-fetch 1 h ,sdim-c ,(if (= arr 1) 4 0) tx ty tz tl)
             (shade-tex-fetch 2 h ,sdim-c ,(if (= arr 1) 4 0) tx ty tz tl)
             (shade-tex-fetch 3 h ,sdim-c ,(if (= arr 1) 4 0) tx ty tz tl))))))

(defmacro sm89-tld-dim (h-kind lod-reg-p)
  `(case dim
     (0 (sm89-tld-arm ,h-kind ,lod-reg-p dim-1d 1 0))
     (1 (sm89-tld-arm ,h-kind ,lod-reg-p dim-2d 2 0))
     (2 (sm89-tld-arm ,h-kind ,lod-reg-p dim-3d 3 0))
     (4 (sm89-tld-arm ,h-kind ,lod-reg-p dim-1d 1 1))
     (5 (sm89-tld-arm ,h-kind ,lod-reg-p dim-2d 2 1))
     (6 (raise :illegal))
     (t (raise :not-described))))

(defmacro sm89-tld-body (h-kind)
  `(cond ((= dim 6) (raise :illegal))
         ((or (/= aoffi 0) (/= ms 0) (and (/= lod 1) (/= lod 3))) (raise :not-described))
         ((= lod 1) (sm89-tld-dim ,h-kind nil))
         (t (sm89-tld-dim ,h-kind t))))

(defsm89 tld (:doc "TLD: integer texel fetch using bound handle") (sm89-tld-body :cb))
(defsm89 tld-u (:doc "TLD.U: integer texel fetch using uniform register handle") (sm89-tld-body :u))

;;; ---- TLD4, TLD4.B, TLD4_U -------------------------------------------------------

(defmacro sm89-tld4-emit (comp h-kind sdim coords arr)
  (let* ((n0 (+ arr coords))
         (bindless (if (eq h-kind :b) 1 0))
         (h-expr (ecase h-kind
                   (:cb '(sm89-tex-handle-cb handle))
                   (:u '(reg ugpr ua))
                   (:b `(reg gpr (sm89-tex-op-reg scr ,n0 n1 ,n0)))))
         (sdim-c (sm89-tex-code 'shade-dim sdim)))
    `(let ((n1 (+ ,bindless dc)))
       (declare (type (unsigned-byte 8) n1))
       (if (and (= scr 1) (> (+ ,n0 n1) 4))
           (raise :not-described)
           (let* ((h ,h-expr)
                  (tx (reg gpr (sm89-tex-op-reg scr ,n0 n1 ,arr)))
                  (ty (reg gpr (sm89-tex-op-reg scr ,n0 n1 ,(+ arr 1))))
                  (tz ,(cond ((>= coords 3) `(reg gpr (sm89-tex-op-reg scr ,n0 n1 ,(+ arr 2))))
                             ((= arr 1) `(sm89-tex-layer (sm89-tex-op-reg scr ,n0 n1 0)))
                             (t 0)))
                  (tr (if (= dc 1) (reg gpr (sm89-tex-op-reg scr ,n0 n1 ,(+ n0 bindless))) 0))
                  (fl (logior (if (= dc 1) 2 0) ,(if (= arr 1) 4 0))))
             (declare (type (unsigned-byte 32) h tx ty tz tr) (type (unsigned-byte 8) fl))
             (sm89-tex-write-results 1
               (shade-tex-gather 0 h ,sdim-c fl ,comp tx ty tz tr)
               (shade-tex-gather 1 h ,sdim-c fl ,comp tx ty tz tr)
               (shade-tex-gather 2 h ,sdim-c fl ,comp tx ty tz tr)
               (shade-tex-gather 3 h ,sdim-c fl ,comp tx ty tz tr)))))))

(defmacro sm89-tld4-comp (h-kind sdim coords arr)
  `(case comp
     (0 (sm89-tld4-emit 0 ,h-kind ,sdim ,coords ,arr))
     (1 (sm89-tld4-emit 1 ,h-kind ,sdim ,coords ,arr))
     (2 (sm89-tld4-emit 2 ,h-kind ,sdim ,coords ,arr))
     (t (sm89-tld4-emit 3 ,h-kind ,sdim ,coords ,arr))))

(defmacro sm89-tld4-body (h-kind)
  `(cond ((or (= dim 6) (= aoffi 3)) (raise :illegal))
         ((/= aoffi 0) (raise :not-described))
         (t (case dim
              (1 (sm89-tld4-comp ,h-kind dim-2d 2 0))
              (3 (sm89-tld4-comp ,h-kind dim-cube 3 0))
              (5 (sm89-tld4-comp ,h-kind dim-2d 2 1))
              (t (raise :not-described))))))

(defsm89 tld4 (:doc "TLD4: four-texel gather using bound handle") (sm89-tld4-body :cb))
(defsm89 tld4-b (:doc "TLD4.B: four-texel gather using bindless GPR handle") (sm89-tld4-body :b))
(defsm89 tld4-u (:doc "TLD4.U: four-texel gather using uniform register handle") (sm89-tld4-body :u))

;;; ---- TXQ, TXQ.B, TXQ_U ----------------------------------------------------------

(defmacro sm89-txq-body (h-expr tl-expr)
  `(if (/= query 0)
       (raise :not-described)
       (let* ((h ,h-expr) (tl ,tl-expr)
              (c0 (shade-tex-query 0 h tl))
              (c1 (shade-tex-query 1 h tl))
              (c2 (shade-tex-query 2 h tl))
              (c3 (shade-tex-query 3 h tl)))
         (declare (type (unsigned-byte 32) h tl c0 c1 c2 c3))
         (sm89-tex-write-results 0 c0 c1 c2 c3))))

(defsm89 txq (:doc "TXQ: query texture size and mip count using bound handle")
  (sm89-txq-body (sm89-tex-handle-cb handle) (reg gpr ra)))
(defsm89 txq-b (:doc "TXQ.B: query texture size and mip count using bindless GPR handle")
  (sm89-txq-body (reg gpr ra) (reg gpr (sm89-tex-reg ra 1))))
(defsm89 txq-u (:doc "TXQ.U: query texture size and mip count using uniform register handle")
  (sm89-txq-body (reg ugpr ua) (reg gpr ra)))

;;; ---- TMML -----------------------------------------------------------------------

(defmacro sm89-tmml-arm (sdim coords arr)
  (let ((n0 (+ arr coords))
        (sdim-c (sm89-tex-code 'shade-dim sdim)))
    `(if (and (= scr 1) (> ,n0 4))
         (raise :not-described)
         (let* ((h (sm89-tex-handle-cb handle))
                (tx (reg gpr (sm89-tex-op-reg scr ,n0 0 ,arr)))
                (ty ,(if (>= coords 2) `(reg gpr (sm89-tex-op-reg scr ,n0 0 ,(+ arr 1))) 0))
                (tz ,(cond ((>= coords 3) `(reg gpr (sm89-tex-op-reg scr ,n0 0 ,(+ arr 2))))
                           ((= arr 1) `(sm89-tex-layer (sm89-tex-op-reg scr ,n0 0 0)))
                           (t 0)))
                (fl ,(if (= arr 1) 4 0)))
           (declare (type (unsigned-byte 32) h tx ty tz) (type (unsigned-byte 8) fl))
           (sm89-tex-write-results 1
             (sm89-tex-lod 0 h ,sdim-c fl tx ty tz)
             (sm89-tex-lod 1 h ,sdim-c fl tx ty tz)
             (sm89-tex-lod 2 h ,sdim-c fl tx ty tz)
             (sm89-tex-lod 3 h ,sdim-c fl tx ty tz))))))

(defsm89 tmml (:doc "TMML: query mipmap level and lambda")
  (case dim
    (0 (sm89-tmml-arm dim-1d 1 0))
    (1 (sm89-tmml-arm dim-2d 2 0))
    (2 (sm89-tmml-arm dim-3d 3 0))
    (3 (sm89-tmml-arm dim-cube 3 0))
    (4 (sm89-tmml-arm dim-1d 1 1))
    (5 (sm89-tmml-arm dim-2d 2 1))
    (6 (raise :illegal))
    (t (raise :not-described))))

;;; ---- TXD, TXD_U -----------------------------------------------------------------

(defmacro sm89-txd-arm (h-expr sdim coords arr)
  (let ((sdim-c (sm89-tex-code 'shade-dim sdim)))
    `(let* ((h ,h-expr)
            (tx (reg gpr ra))
            (ty ,(if (>= coords 2) '(reg gpr (sm89-tex-reg ra 1)) 0))
            (tz ,(cond ((>= coords 3) '(reg gpr (sm89-tex-reg ra 2)))
                       ((= arr 1) `(sm89-tex-layer (sm89-tex-reg ra ,coords)))
                       (t 0)))
            (dx0 (reg gpr rb))
            (dy0 (reg gpr (sm89-tex-reg rb 1)))
            (dx1 ,(if (>= coords 2) '(reg gpr (sm89-tex-reg rb 2)) 0))
            (dy1 ,(if (>= coords 2) '(reg gpr (sm89-tex-reg rb 3)) 0))
            (dx2 ,(if (>= coords 3) '(reg gpr (sm89-tex-reg rb 4)) 0))
            (dy2 ,(if (>= coords 3) '(reg gpr (sm89-tex-reg rb 5)) 0))
            (fl ,(if (= arr 1) 4 0)))
       (declare (type (unsigned-byte 32) h tx ty tz dx0 dy0 dx1 dy1 dx2 dy2) (type (unsigned-byte 8) fl))
       (sm89-tex-write-results 1
         (sm89-tex-sample-grad 0 h ,sdim-c fl tx ty tz dx0 dx1 dx2 dy0 dy1 dy2)
         (sm89-tex-sample-grad 1 h ,sdim-c fl tx ty tz dx0 dx1 dx2 dy0 dy1 dy2)
         (sm89-tex-sample-grad 2 h ,sdim-c fl tx ty tz dx0 dx1 dx2 dy0 dy1 dy2)
         (sm89-tex-sample-grad 3 h ,sdim-c fl tx ty tz dx0 dx1 dx2 dy0 dy1 dy2)))))

(defmacro sm89-txd-body (h-expr)
  `(cond ((= dim 6) (raise :illegal))
         ((/= aoffi 0) (raise :not-described))
         (t (case dim
              (0 (sm89-txd-arm ,h-expr dim-1d 1 0))
              (1 (sm89-txd-arm ,h-expr dim-2d 2 0))
              (2 (sm89-txd-arm ,h-expr dim-3d 3 0))
              (3 (sm89-txd-arm ,h-expr dim-cube 3 0))
              (4 (sm89-txd-arm ,h-expr dim-1d 1 1))
              (5 (sm89-txd-arm ,h-expr dim-2d 2 1))
              (t (raise :not-described))))))

(defsm89 txd (:doc "TXD: texture sample with explicit gradients") (sm89-txd-body (sm89-tex-handle-cb handle)))
(defsm89 txd-u (:doc "TXD.U: explicit-gradient sample with uniform register handle")
  (sm89-txd-body (reg ugpr ua)))

;;; ---- SULD.P, SUST.P, SURED, SUATOM ----------------------------------------------

(defmacro sm89-with-surface ((h tx ty tz) &body body)
  `(if (> dim 5)
       (raise :illegal)
       (let ((,h (sm89-tex-handle-cb handle))
             (,tx (reg gpr ra))
             (,ty (if (<= dim 1) 0 (reg gpr (sm89-tex-reg ra 1))))
             (,tz (if (>= dim 4) (reg gpr (sm89-tex-reg ra 2)) 0)))
         (declare (type (unsigned-byte 32) ,h ,tx ,ty ,tz))
         ,@body)))

(defsm89 suld-p (:doc "SULD.P: formatted surface load using bound handle")
  (sm89-with-surface (h tx ty tz)
    (let ((c0 (sm89-surf-load 0 h dim tx ty tz))
          (c1 (sm89-surf-load 1 h dim tx ty tz))
          (c2 (sm89-surf-load 2 h dim tx ty tz))
          (c3 (sm89-surf-load 3 h dim tx ty tz))
          (written 0))
      (declare (type (unsigned-byte 32) c0 c1 c2 c3) (type (unsigned-byte 8) written))
      (when (logbitp 0 mask) (set-reg gpr (sm89-tex-reg rd written) c0) (incf written))
      (when (logbitp 1 mask) (set-reg gpr (sm89-tex-reg rd written) c1) (incf written))
      (when (logbitp 2 mask) (set-reg gpr (sm89-tex-reg rd written) c2) (incf written))
      (when (logbitp 3 mask) (set-reg gpr (sm89-tex-reg rd written) c3)))))

(defsm89 sust-p (:doc "SUST.P: formatted surface store using bound handle")
  (sm89-with-surface (h tx ty tz)
    (let ((c0 0) (c1 0) (c2 0) (c3 0) (next 0))
      (declare (type (unsigned-byte 32) c0 c1 c2 c3) (type (unsigned-byte 8) next))
      (when (logbitp 0 mask) (setq c0 (reg gpr (sm89-tex-reg data next))) (incf next))
      (when (logbitp 1 mask) (setq c1 (reg gpr (sm89-tex-reg data next))) (incf next))
      (when (logbitp 2 mask) (setq c2 (reg gpr (sm89-tex-reg data next))) (incf next))
      (when (logbitp 3 mask) (setq c3 (reg gpr (sm89-tex-reg data next))))
      (sm89-surf-store h dim mask tx ty tz c0 c1 c2 c3))))

(defsm89 sured (:doc "SURED: atomic surface reduction using bound handle")
  (sm89-with-surface (h tx ty tz)
    (if (or (> atype 1) (= how 3) (= how 4))
        (raise :not-described)
        (progn (sm89-surf-atom h dim how atype tx ty tz (reg gpr data)) nil))))

(defsm89 suatom (:doc "SUATOM: atomic surface operation returning prior word")
  (sm89-with-surface (h tx ty tz)
    (if (or (> atype 1) (> how 8) (= how 3) (= how 4))
        (raise :not-described)
        (set-reg gpr rd (sm89-surf-atom h dim how atype tx ty tz (reg gpr data))))))
