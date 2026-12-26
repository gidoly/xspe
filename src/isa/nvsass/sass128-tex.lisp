;;;; sass128-tex.lisp - Unified 128-bit NVSASS texture and surface instructions for one lane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Fields and semantics ([SCARLETNX] sm86_translate.c, sm86.sail, sm86.decode;
;;;; tools/sailscaf/sm86.names; verified against [DOCUMENTSASS] sm_89_instructions.txt):
;;;;
;;;;   TEX, TEX.B, TEX_U  sampled texture reads: DIM (61:3 -> 0 1D, 1 2D, 2 3D,
;;;;     3 CUBE, 4 ARRAY_1D, 5 ARRAY_2D, 7 ARRAY_CUBE), LOD (87:3 -> 0 implicit,
;;;;     1 LZ, 2 LB, 3 LL), DC (78:1), F16 (79:1), SCR (60:1), AOFFI (76:1),
;;;;     RD2 (64:8), MASK (72:4). Bound handles read c[handle[18:14]][handle[13:0]*4]
;;;;     (*<ISA>-CB*), *_U reads UR(ua) (40:6), and TEX.B takes its handle as the
;;;;     first list1 operand (via SCR packing when scr=1).
;;;;   TLD, TLD_U  integer texel fetch: LOD (87:3 -> 1 LZ, 3 LL), MS (78:1),
;;;;     AOFFI (76:1), SCR (60:1), F16 (79:1), RD2 (64:8), MASK (72:4).
;;;;   TLD4, TLD4.B, TLD4_U  four-texel gather of component COMP (87:2): DC (78:1),
;;;;     AOFFI (76:2), SCR (60:1), F16 (79:1), RD2 (64:8), MASK (72:4).
;;;;   TXQ, TXQ.B, TXQ_U  texture size/mip query (QUERY 62:2 = 0): bound/uniform
;;;;     level in Ra, bindless handle in Ra and level in Ra+1; ignores F16.
;;;;   TMML  query mipmap level and lambda: DIM (61:3), SCR (60:1), F16 (79:1).
;;;;   TXD, TXD_U  explicit-gradient sample: coordinates (then layer) from Ra,
;;;;     interleaved (dx, dy) pairs from Rb; F16 (79:1), AOFFI (76:1).
;;;;   SULD.P, SUST.P, SURED, SUATOM  formatted surface load/store/reduction/
;;;;     atomic: DIM (61:3 -> 0 1D, 1 1D_BUFFER, 2 1D_ARRAY, 3 2D, 4 2D_ARRAY,
;;;;     5 3D), bound handle at 40:19, ATYPE (73:3 -> 0 U32, 1 S32), HOW
;;;;     (87:3 SURED, 87:4 SUATOM -> 0 ADD, 1 MIN, 2 MAX, 5 AND, 6 OR, 7 XOR,
;;;;     8 EXCH on SUATOM).
;;;;
;;;; Refused (:not-described): cube arrays (dim 7), TLD on cube, texel offsets
;;;; (aoffi != 0), multisampled TLD (ms != 0), TEX LOD > 3, TLD LOD not in {1,3},
;;;; TLD4 on 1D/3D/1D_ARRAY, TXQ query != 0, .SCR with > 4 operands, and
;;;; unsupported surface atype/how combinations. Illegal encodings (dim 6 on
;;;; textures, aoffi 3 on TLD4, dim > 5 on surfaces) raise :illegal.
;;;;
;;;; HYPOTHESIS (no hardware capture verifies them here):
;;;; * DC sample outputs (result, 0.0, 0.0, 1.0) per [SCARLETNX] sm86_translate.c.
;;;; * TXD, TMML, SULD.P, SUST.P, SURED, and SUATOM invoke notinline stub hooks
;;;;   (returning 0 / nil by default) mirroring src/isa/nvsass/sm53-tex.lisp.

(in-package :isa.nvsass)

;;; ---- Helpers --------------------------------------------------------------------

(defmacro sass128-tex-reg (r n)
  `(if (= ,r 255) 255 (min 255 (+ ,r ,n))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sass128-tex-code (kind name)
    "Expand core:gfx enum code for KIND and NAME."
    (macroexpand-1 `(gfx-code ,kind ,name))))

(defmacro sass128-tex-handle-cb (h)
  "Read 32-bit handle from bound 19-bit cbuf reference H (bank at 18:14, word offset at 13:0)."
  `(let ((hv ,h))
     (declare (type (unsigned-byte 32) hv))
     (cbuf (ash hv -14) (ash (logand hv #x3FFF) 2))))

(defmacro sass128-tex-layer (r)
  `(int-to-f :f32 :rne (bit-field (reg gpr ,r) 0 16)))

(defmacro sass128-tex-halves (a b)
  `(logior (fcvt :f16 :f32 :rne ,a) (ash (fcvt :f16 :f32 :rne ,b) 16)))

(defmacro sass128-tex-op-reg (scr n0 n1 k)
  "Register index of operand K under normal (SCR=0) or scalarized (SCR=1) packing (sm86_translate.c tex_operands)."
  `(let ((kk ,k))
     (declare (type (unsigned-byte 8) kk))
     (if (= ,scr 1)
         (let ((first (if (<= (+ ,n0 ,n1) 2) 1 2)))
           (declare (type (unsigned-byte 8) first))
           (if (< kk first) (sass128-tex-reg ra kk) (sass128-tex-reg rb (- kk first))))
         (if (< kk ,n0) (sass128-tex-reg ra kk) (sass128-tex-reg rb (- kk ,n0))))))

(defmacro sass128-tex-result-reg (k halves)
  "Destination register for result slot K: first 2 (1 if HALVES=1) in Rd.., rest in Rd2.. (or Rd.. if Rd2=RZ)."
  `(let ((kk ,k) (first (if (= ,halves 1) 1 2)))
     (declare (type (unsigned-byte 8) kk first))
     (if (and (< rd2 255) (>= kk first))
         (sass128-tex-reg rd2 (- kk first))
         (sass128-tex-reg rd kk))))

(defmacro sass128-tex-write-results (allow-f16 c0 c1 c2 c3)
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
             (when (>= n 1) (set-reg gpr (sass128-tex-result-reg 0 1) (sass128-tex-halves s0 s1)))
             (when (>= n 3) (set-reg gpr (sass128-tex-result-reg 1 1) (sass128-tex-halves s2 s3))))
           (progn
             (when (>= n 1) (set-reg gpr (sass128-tex-result-reg 0 0) s0))
             (when (>= n 2) (set-reg gpr (sass128-tex-result-reg 1 0) s1))
             (when (>= n 3) (set-reg gpr (sass128-tex-result-reg 2 0) s2))
             (when (= n 4) (set-reg gpr (sass128-tex-result-reg 3 0) s3)))))))

;;; ---- TEX, TEX.B, TEX_U ----------------------------------------------------------

(defmacro sass128-tex-sample-arm (h-kind lod-kind sdim coords arr)
  (let* ((n0 (+ arr coords))
         (bindless (if (eq h-kind :b) 1 0))
         (has-lod (if (or (eq lod-kind 'bias) (eq lod-kind 'explicit-reg)) 1 0))
         (dc-base (+ n0 bindless))
         (h-expr (ecase h-kind
                   (:cb '(sass128-tex-handle-cb handle))
                   (:u '(reg ugpr ua))
                   (:b `(reg gpr (sass128-tex-op-reg scr ,n0 n1 ,n0)))))
         (lk (sass128-tex-code 'shade-lod (if (eq lod-kind 'explicit-reg) 'explicit lod-kind)))
         (sdim-c (sass128-tex-code 'shade-dim sdim)))
    `(let ((n1 (+ ,bindless ,has-lod dc)))
       (declare (type (unsigned-byte 8) n1))
       (if (and (= scr 1) (> (+ ,n0 n1) 4))
           (raise :not-described)
           (let* ((h ,h-expr)
                  (tx (reg gpr (sass128-tex-op-reg scr ,n0 n1 ,arr)))
                  (ty ,(if (>= coords 2) `(reg gpr (sass128-tex-op-reg scr ,n0 n1 ,(+ arr 1))) 0))
                  (tz ,(cond ((>= coords 3) `(reg gpr (sass128-tex-op-reg scr ,n0 n1 ,(+ arr 2))))
                             ((= arr 1) `(sass128-tex-layer (sass128-tex-op-reg scr ,n0 n1 0)))
                             (t 0)))
                  (tl ,(if (= has-lod 1) `(reg gpr (sass128-tex-op-reg scr ,n0 n1 ,dc-base)) 0))
                  (tr (if (= dc 1) (reg gpr (sass128-tex-op-reg scr ,n0 n1 ,(+ dc-base has-lod))) 0)))
             (declare (type (unsigned-byte 32) h tx ty tz tl tr))
             (if (= dc 1)
                 (sass128-tex-write-results 1
                   (shade-tex-sample 0 h ,sdim-c ,lk ,(if (= arr 1) 6 2) tx ty tz tr tl)
                   (fconst :f32 0.0) (fconst :f32 0.0) (fconst :f32 1.0))
                 (sass128-tex-write-results 1
                   (shade-tex-sample 0 h ,sdim-c ,lk ,(if (= arr 1) 4 0) tx ty tz 0 tl)
                   (shade-tex-sample 1 h ,sdim-c ,lk ,(if (= arr 1) 4 0) tx ty tz 0 tl)
                   (shade-tex-sample 2 h ,sdim-c ,lk ,(if (= arr 1) 4 0) tx ty tz 0 tl)
                   (shade-tex-sample 3 h ,sdim-c ,lk ,(if (= arr 1) 4 0) tx ty tz 0 tl))))))))

(defmacro sass128-tex-sample-dim (h-kind lod-kind)
  `(case dim
     (0 (sass128-tex-sample-arm ,h-kind ,lod-kind dim-1d 1 0))
     (1 (sass128-tex-sample-arm ,h-kind ,lod-kind dim-2d 2 0))
     (2 (sass128-tex-sample-arm ,h-kind ,lod-kind dim-3d 3 0))
     (3 (sass128-tex-sample-arm ,h-kind ,lod-kind dim-cube 3 0))
     (4 (sass128-tex-sample-arm ,h-kind ,lod-kind dim-1d 1 1))
     (5 (sass128-tex-sample-arm ,h-kind ,lod-kind dim-2d 2 1))
     (6 (raise :illegal))
     (t (raise :not-described))))

(defmacro sass128-tex-body (h-kind)
  `(cond ((= dim 6) (raise :illegal))
         ((/= aoffi 0) (raise :not-described))
         (t (case lod
              (0 (sass128-tex-sample-dim ,h-kind implicit))
              (1 (sass128-tex-sample-dim ,h-kind explicit))
              (2 (sass128-tex-sample-dim ,h-kind bias))
              (3 (sass128-tex-sample-dim ,h-kind explicit-reg))
              (t (raise :not-described))))))

;;; ---- TLD, TLD_U -----------------------------------------------------------------

(defmacro sass128-tld-arm (h-kind lod-reg-p sdim coords arr)
  (let* ((n0 (+ arr coords))
         (n1 (if lod-reg-p 1 0))
         (h-expr (ecase h-kind (:cb '(sass128-tex-handle-cb handle)) (:u '(reg ugpr ua))))
         (sdim-c (sass128-tex-code 'shade-dim sdim)))
    `(if (and (= scr 1) (> ,(+ n0 n1) 4))
         (raise :not-described)
         (let* ((h ,h-expr)
                (tx (reg gpr (sass128-tex-op-reg scr ,n0 ,n1 ,arr)))
                (ty ,(if (>= coords 2) `(reg gpr (sass128-tex-op-reg scr ,n0 ,n1 ,(+ arr 1))) 0))
                (tz ,(cond ((>= coords 3) `(reg gpr (sass128-tex-op-reg scr ,n0 ,n1 ,(+ arr 2))))
                           ((= arr 1) `(bit-field (reg gpr (sass128-tex-op-reg scr ,n0 ,n1 0)) 0 16))
                           (t 0)))
                (tl ,(if lod-reg-p `(reg gpr (sass128-tex-op-reg scr ,n0 ,n1 ,n0)) 0)))
           (declare (type (unsigned-byte 32) h tx ty tz tl))
           (sass128-tex-write-results 1
             (shade-tex-fetch 0 h ,sdim-c ,(if (= arr 1) 4 0) tx ty tz tl)
             (shade-tex-fetch 1 h ,sdim-c ,(if (= arr 1) 4 0) tx ty tz tl)
             (shade-tex-fetch 2 h ,sdim-c ,(if (= arr 1) 4 0) tx ty tz tl)
             (shade-tex-fetch 3 h ,sdim-c ,(if (= arr 1) 4 0) tx ty tz tl))))))

(defmacro sass128-tld-dim (h-kind lod-reg-p)
  `(case dim
     (0 (sass128-tld-arm ,h-kind ,lod-reg-p dim-1d 1 0))
     (1 (sass128-tld-arm ,h-kind ,lod-reg-p dim-2d 2 0))
     (2 (sass128-tld-arm ,h-kind ,lod-reg-p dim-3d 3 0))
     (4 (sass128-tld-arm ,h-kind ,lod-reg-p dim-1d 1 1))
     (5 (sass128-tld-arm ,h-kind ,lod-reg-p dim-2d 2 1))
     (6 (raise :illegal))
     (t (raise :not-described))))

(defmacro sass128-tld-body (h-kind)
  `(cond ((= dim 6) (raise :illegal))
         ((or (/= aoffi 0) (/= ms 0) (and (/= lod 1) (/= lod 3))) (raise :not-described))
         ((= lod 1) (sass128-tld-dim ,h-kind nil))
         (t (sass128-tld-dim ,h-kind t))))

;;; ---- TLD4, TLD4.B, TLD4_U -------------------------------------------------------

(defmacro sass128-tld4-emit (comp h-kind sdim coords arr)
  (let* ((n0 (+ arr coords))
         (bindless (if (eq h-kind :b) 1 0))
         (h-expr (ecase h-kind
                   (:cb '(sass128-tex-handle-cb handle))
                   (:u '(reg ugpr ua))
                   (:b `(reg gpr (sass128-tex-op-reg scr ,n0 n1 ,n0)))))
         (sdim-c (sass128-tex-code 'shade-dim sdim)))
    `(let ((n1 (+ ,bindless dc)))
       (declare (type (unsigned-byte 8) n1))
       (if (and (= scr 1) (> (+ ,n0 n1) 4))
           (raise :not-described)
           (let* ((h ,h-expr)
                  (tx (reg gpr (sass128-tex-op-reg scr ,n0 n1 ,arr)))
                  (ty (reg gpr (sass128-tex-op-reg scr ,n0 n1 ,(+ arr 1))))
                  (tz ,(cond ((>= coords 3) `(reg gpr (sass128-tex-op-reg scr ,n0 n1 ,(+ arr 2))))
                             ((= arr 1) `(sass128-tex-layer (sass128-tex-op-reg scr ,n0 n1 0)))
                             (t 0)))
                  (tr (if (= dc 1) (reg gpr (sass128-tex-op-reg scr ,n0 n1 ,(+ n0 bindless))) 0))
                  (fl (logior (if (= dc 1) 2 0) ,(if (= arr 1) 4 0))))
             (declare (type (unsigned-byte 32) h tx ty tz tr) (type (unsigned-byte 8) fl))
             (sass128-tex-write-results 1
               (shade-tex-gather 0 h ,sdim-c fl ,comp tx ty tz tr)
               (shade-tex-gather 1 h ,sdim-c fl ,comp tx ty tz tr)
               (shade-tex-gather 2 h ,sdim-c fl ,comp tx ty tz tr)
               (shade-tex-gather 3 h ,sdim-c fl ,comp tx ty tz tr)))))))

(defmacro sass128-tld4-comp (h-kind sdim coords arr)
  `(case comp
     (0 (sass128-tld4-emit 0 ,h-kind ,sdim ,coords ,arr))
     (1 (sass128-tld4-emit 1 ,h-kind ,sdim ,coords ,arr))
     (2 (sass128-tld4-emit 2 ,h-kind ,sdim ,coords ,arr))
     (t (sass128-tld4-emit 3 ,h-kind ,sdim ,coords ,arr))))

(defmacro sass128-tld4-body (h-kind)
  `(cond ((or (= dim 6) (= aoffi 3)) (raise :illegal))
         ((/= aoffi 0) (raise :not-described))
         (t (case dim
              (1 (sass128-tld4-comp ,h-kind dim-2d 2 0))
              (3 (sass128-tld4-comp ,h-kind dim-cube 3 0))
              (5 (sass128-tld4-comp ,h-kind dim-2d 2 1))
              (t (raise :not-described))))))

;;; ---- TXQ, TMML, TXD, Surface helpers --------------------------------------------

(defmacro sass128-txq-body (h-expr tl-expr)
  `(if (/= query 0)
       (raise :not-described)
       (let* ((h ,h-expr) (tl ,tl-expr)
              (c0 (shade-tex-query 0 h tl))
              (c1 (shade-tex-query 1 h tl))
              (c2 (shade-tex-query 2 h tl))
              (c3 (shade-tex-query 3 h tl)))
         (declare (type (unsigned-byte 32) h tl c0 c1 c2 c3))
         (sass128-tex-write-results 0 c0 c1 c2 c3))))

(defmacro sass128-tmml-arm (lod-fn sdim coords arr)
  (let ((n0 (+ arr coords))
        (sdim-c (sass128-tex-code 'shade-dim sdim)))
    `(if (and (= scr 1) (> ,n0 4))
         (raise :not-described)
         (let* ((h (sass128-tex-handle-cb handle))
                (tx (reg gpr (sass128-tex-op-reg scr ,n0 0 ,arr)))
                (ty ,(if (>= coords 2) `(reg gpr (sass128-tex-op-reg scr ,n0 0 ,(+ arr 1))) 0))
                (tz ,(cond ((>= coords 3) `(reg gpr (sass128-tex-op-reg scr ,n0 0 ,(+ arr 2))))
                           ((= arr 1) `(sass128-tex-layer (sass128-tex-op-reg scr ,n0 0 0)))
                           (t 0)))
                (fl ,(if (= arr 1) 4 0)))
           (declare (type (unsigned-byte 32) h tx ty tz) (type (unsigned-byte 8) fl))
           (sass128-tex-write-results 1
             (,lod-fn 0 h ,sdim-c fl tx ty tz)
             (,lod-fn 1 h ,sdim-c fl tx ty tz)
             (,lod-fn 2 h ,sdim-c fl tx ty tz)
             (,lod-fn 3 h ,sdim-c fl tx ty tz))))))

(defmacro sass128-txd-arm (grad-fn h-expr sdim coords arr)
  (let ((sdim-c (sass128-tex-code 'shade-dim sdim)))
    `(let* ((h ,h-expr)
            (tx (reg gpr ra))
            (ty ,(if (>= coords 2) '(reg gpr (sass128-tex-reg ra 1)) 0))
            (tz ,(cond ((>= coords 3) '(reg gpr (sass128-tex-reg ra 2)))
                       ((= arr 1) `(sass128-tex-layer (sass128-tex-reg ra ,coords)))
                       (t 0)))
            (dx0 (reg gpr rb))
            (dy0 (reg gpr (sass128-tex-reg rb 1)))
            (dx1 ,(if (>= coords 2) '(reg gpr (sass128-tex-reg rb 2)) 0))
            (dy1 ,(if (>= coords 2) '(reg gpr (sass128-tex-reg rb 3)) 0))
            (dx2 ,(if (>= coords 3) '(reg gpr (sass128-tex-reg rb 4)) 0))
            (dy2 ,(if (>= coords 3) '(reg gpr (sass128-tex-reg rb 5)) 0))
            (fl ,(if (= arr 1) 4 0)))
       (declare (type (unsigned-byte 32) h tx ty tz dx0 dy0 dx1 dy1 dx2 dy2) (type (unsigned-byte 8) fl))
       (sass128-tex-write-results 1
         (,grad-fn 0 h ,sdim-c fl tx ty tz dx0 dx1 dx2 dy0 dy1 dy2)
         (,grad-fn 1 h ,sdim-c fl tx ty tz dx0 dx1 dx2 dy0 dy1 dy2)
         (,grad-fn 2 h ,sdim-c fl tx ty tz dx0 dx1 dx2 dy0 dy1 dy2)
         (,grad-fn 3 h ,sdim-c fl tx ty tz dx0 dx1 dx2 dy0 dy1 dy2)))))

(defmacro sass128-txd-body (grad-fn h-expr)
  `(cond ((= dim 6) (raise :illegal))
         ((/= aoffi 0) (raise :not-described))
         (t (case dim
              (0 (sass128-txd-arm ,grad-fn ,h-expr dim-1d 1 0))
              (1 (sass128-txd-arm ,grad-fn ,h-expr dim-2d 2 0))
              (2 (sass128-txd-arm ,grad-fn ,h-expr dim-3d 3 0))
              (3 (sass128-txd-arm ,grad-fn ,h-expr dim-cube 3 0))
              (4 (sass128-txd-arm ,grad-fn ,h-expr dim-1d 1 1))
              (5 (sass128-txd-arm ,grad-fn ,h-expr dim-2d 2 1))
              (t (raise :not-described))))))

(defmacro sass128-surf-write-results (c0 c1 c2 c3)
  "Write selected MASK components from C0..C3 into consecutive registers starting at Rd."
  `(let* ((w0 ,c0) (w1 ,c1) (w2 ,c2) (w3 ,c3)
          (m (logand mask 15))
          (b0 (logbitp 0 m)) (b1 (logbitp 1 m)) (b2 (logbitp 2 m)) (b3 (logbitp 3 m))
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
     (declare (type (unsigned-byte 32) w0 w1 w2 w3 s0 s1 s2 s3) (type (unsigned-byte 8) m n))
     (when (>= n 1) (set-reg gpr (sass128-tex-reg rd 0) s0))
     (when (>= n 2) (set-reg gpr (sass128-tex-reg rd 1) s1))
     (when (>= n 3) (set-reg gpr (sass128-tex-reg rd 2) s2))
     (when (= n 4) (set-reg gpr (sass128-tex-reg rd 3) s3))))

(defmacro sass128-with-surface ((h tx ty tz) &body body)
  `(if (> dim 5)
       (raise :illegal)
       (let ((,h (sass128-tex-handle-cb handle))
             (,tx (reg gpr ra))
             (,ty (if (<= dim 1) 0 (reg gpr (sass128-tex-reg ra 1))))
             (,tz (if (>= dim 4) (reg gpr (sass128-tex-reg ra 2)) 0)))
         (declare (type (unsigned-byte 32) ,h ,tx ,ty ,tz))
         ,@body)))

(defmacro define-sass128-tex (isa)
  "Define texture/surface hooks and instruction semantics for 128-bit NVSASS model ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (def-mac (%sass128-sym "DEF" isa-sym))
         (grad-stub-p (eq isa-sym 'sm89))
         (grad-fn (if grad-stub-p (%sass128-sym isa-sym "-TEX-SAMPLE-GRAD") 'shade-tex-grad))
         (lod-stub (%sass128-sym isa-sym "-TEX-LOD"))
         (lod-fn (if grad-stub-p lod-stub 'shade-tex-lod))
         (sload-fn (%sass128-sym isa-sym "-SURF-LOAD"))
         (sstore-stub (%sass128-sym isa-sym "-SURF-STORE"))
         (sstore-fn (if grad-stub-p sstore-stub 'shade-surf-store))
         (satom-fn (%sass128-sym isa-sym "-SURF-ATOM")))
    `(progn
       (declaim (notinline ,@(when grad-stub-p (list grad-fn)) ,lod-stub ,sload-fn ,sstore-stub ,satom-fn))

       ,@(when grad-stub-p
           `((defun ,grad-fn (k handle dim flags x y z dx0 dx1 dx2 dy0 dy1 dy2)
               "Component K of texture HANDLE sampled at X Y Z with explicit derivatives DX/DY -> bits. Here 0."
               (declare (type (unsigned-byte 8) k dim flags)
                        (type (unsigned-byte 32) handle x y z dx0 dx1 dx2 dy0 dy1 dy2)
                        (ignorable k handle dim flags x y z dx0 dx1 dx2 dy0 dy1 dy2))
               0)))

       (defun ,lod-stub (k handle dim flags x y z)
         "HYPOTHESIS: component K of TMML for HANDLE at X Y Z -> bits. Here 0."
         (declare (type (unsigned-byte 8) k dim flags)
                  (type (unsigned-byte 32) handle x y z)
                  (ignorable k handle dim flags x y z))
         0)

       (defun ,sload-fn (k handle dim x y z)
         "HYPOTHESIS: component K of formatted surface HANDLE at X Y Z -> bits. Here 0."
         (declare (type (unsigned-byte 8) k dim)
                  (type (unsigned-byte 32) handle x y z)
                  (ignorable k handle dim x y z))
         0)

       (defun ,sstore-stub (handle dim mask x y z c0 c1 c2 c3)
         "HYPOTHESIS: store components C0..C3 masked by MASK to surface HANDLE at X Y Z -> nil."
         (declare (type (unsigned-byte 8) dim mask)
                  (type (unsigned-byte 32) handle x y z c0 c1 c2 c3)
                  (ignorable handle dim mask x y z c0 c1 c2 c3))
         nil)

       (defun ,satom-fn (handle dim how atype x y z val)
         "HYPOTHESIS: atomic/reduction HOW of ATYPE (0 U32, 1 S32) with VAL on surface HANDLE at X Y Z -> old word. Here 0."
         (declare (type (unsigned-byte 8) dim how atype)
                  (type (unsigned-byte 32) handle x y z val)
                  (ignorable handle dim how atype x y z val))
         0)

       (,def-mac tex (:doc "TEX: sampled texture read using bound handle") (sass128-tex-body :cb))
       (,def-mac tex-b (:doc "TEX.B: sampled texture read using bindless GPR handle") (sass128-tex-body :b))
       (,def-mac tex-u (:doc "TEX.U: sampled texture read using uniform register handle") (sass128-tex-body :u))

       (,def-mac tld (:doc "TLD: integer texel fetch using bound handle") (sass128-tld-body :cb))
       (,def-mac tld-u (:doc "TLD.U: integer texel fetch using uniform register handle") (sass128-tld-body :u))

       (,def-mac tld4 (:doc "TLD4: four-texel gather using bound handle") (sass128-tld4-body :cb))
       (,def-mac tld4-b (:doc "TLD4.B: four-texel gather using bindless GPR handle") (sass128-tld4-body :b))
       (,def-mac tld4-u (:doc "TLD4.U: four-texel gather using uniform register handle") (sass128-tld4-body :u))

       (,def-mac txq (:doc "TXQ: query texture size and mip count using bound handle")
         (sass128-txq-body (sass128-tex-handle-cb handle) (reg gpr ra)))
       (,def-mac txq-b (:doc "TXQ.B: query texture size and mip count using bindless GPR handle")
         (sass128-txq-body (reg gpr ra) (reg gpr (sass128-tex-reg ra 1))))
       (,def-mac txq-u (:doc "TXQ.U: query texture size and mip count using uniform register handle")
         (sass128-txq-body (reg ugpr ua) (reg gpr ra)))

       (,def-mac tmml (:doc "TMML: query mipmap level and lambda (HYPOTHESIS)")
         (case dim
           (0 (sass128-tmml-arm ,lod-fn dim-1d 1 0))
           (1 (sass128-tmml-arm ,lod-fn dim-2d 2 0))
           (2 (sass128-tmml-arm ,lod-fn dim-3d 3 0))
           (3 (sass128-tmml-arm ,lod-fn dim-cube 3 0))
           (4 (sass128-tmml-arm ,lod-fn dim-1d 1 1))
           (5 (sass128-tmml-arm ,lod-fn dim-2d 2 1))
           (6 (raise :illegal))
           (t (raise :not-described))))

       (,def-mac txd (:doc "TXD: texture sample with explicit gradients (HYPOTHESIS)")
         (sass128-txd-body ,grad-fn (sass128-tex-handle-cb handle)))
       (,def-mac txd-u (:doc "TXD.U: explicit-gradient sample with uniform register handle (HYPOTHESIS)")
         (sass128-txd-body ,grad-fn (reg ugpr ua)))

       (,def-mac suld-p (:doc "SULD.P: formatted surface load using bound handle (HYPOTHESIS)")
         ,(if grad-stub-p
              `(sass128-with-surface (h tx ty tz)
                 (let ((c0 (,sload-fn 0 h dim tx ty tz))
                       (c1 (,sload-fn 1 h dim tx ty tz))
                       (c2 (,sload-fn 2 h dim tx ty tz))
                       (c3 (,sload-fn 3 h dim tx ty tz))
                       (written 0))
                   (declare (type (unsigned-byte 32) c0 c1 c2 c3) (type (unsigned-byte 8) written))
                   (when (logbitp 0 mask) (set-reg gpr (sass128-tex-reg rd written) c0) (incf written))
                   (when (logbitp 1 mask) (set-reg gpr (sass128-tex-reg rd written) c1) (incf written))
                   (when (logbitp 2 mask) (set-reg gpr (sass128-tex-reg rd written) c2) (incf written))
                   (when (logbitp 3 mask) (set-reg gpr (sass128-tex-reg rd written) c3))))
              ;; UNVERIFIED: SM86 SULD.P formatted 2D surface load lowered via core:shade-surf-load; untested on retail hardware.
              `(sass128-with-surface (h tx ty tz)
                 (case dim
                   (3 (sass128-surf-write-results
                       (shade-surf-load 0 h 3 0 tx ty 0)
                       (shade-surf-load 1 h 3 0 tx ty 0)
                       (shade-surf-load 2 h 3 0 tx ty 0)
                       (shade-surf-load 3 h 3 0 tx ty 0)))
                   (t (sass128-surf-write-results
                       (shade-surf-load 0 h dim 0 tx ty tz)
                       (shade-surf-load 1 h dim 0 tx ty tz)
                       (shade-surf-load 2 h dim 0 tx ty tz)
                       (shade-surf-load 3 h dim 0 tx ty tz)))))))

       ;; UNVERIFIED: SM86 SUST.P wired to core:shade-surf-store (dim 0->1 1D, 3 2D, 4 2D_ARRAY, 5 3D); untested on retail hardware.
       (,def-mac sust-p (:doc "SUST.P: formatted surface store using bound handle (UNVERIFIED)")
         (sass128-with-surface (h tx ty tz)
           ,(if grad-stub-p
                `(let ((c0 0) (c1 0) (c2 0) (c3 0) (next 0))
                   (declare (type (unsigned-byte 32) c0 c1 c2 c3) (type (unsigned-byte 8) next))
                   (when (logbitp 0 mask) (setq c0 (reg gpr (sass128-tex-reg data next))) (incf next))
                   (when (logbitp 1 mask) (setq c1 (reg gpr (sass128-tex-reg data next))) (incf next))
                   (when (logbitp 2 mask) (setq c2 (reg gpr (sass128-tex-reg data next))) (incf next))
                   (when (logbitp 3 mask) (setq c3 (reg gpr (sass128-tex-reg data next))))
                   (,sstore-fn h dim mask tx ty tz c0 c1 c2 c3))
                `(if (or (= dim 1) (= dim 2))
                     (raise :not-described)
                     (let ((sdim (if (= dim 0) 1 dim))
                           (c0 (if (logbitp 0 mask) (reg gpr data) 0))
                           (c1 (if (logbitp 1 mask) (reg gpr (sass128-tex-reg data (logand mask 1))) 0))
                           (c2 (if (logbitp 2 mask) (reg gpr (sass128-tex-reg data (logcount (logand mask 3)))) 0))
                           (c3 (if (logbitp 3 mask) (reg gpr (sass128-tex-reg data (logcount (logand mask 7)))) 0)))
                       (declare (type (unsigned-byte 8) sdim)
                                (type (unsigned-byte 32) c0 c1 c2 c3))
                       (,sstore-fn h sdim mask tx ty tz c0 c1 c2 c3))))))

       (,def-mac sured (:doc "SURED: atomic surface reduction using bound handle (HYPOTHESIS)")
         (sass128-with-surface (h tx ty tz)
           (if (or (> atype 1) (= how 3) (= how 4))
               (raise :not-described)
               (progn (,satom-fn h dim how atype tx ty tz (reg gpr data)) nil))))

       (,def-mac suatom (:doc "SUATOM: atomic surface operation returning prior word (HYPOTHESIS)")
         (sass128-with-surface (h tx ty tz)
           (if (or (> atype 1) (> how 8) (= how 3) (= how 4))
               (raise :not-described)
               (set-reg gpr rd (,satom-fn h dim how atype tx ty tz (reg gpr data)))))))))

(defmacro define-sass128-tex-for-model ()
  `(define-sass128-tex ,(%sass128-sym (nvsass-sem-isa))))

(define-sass128-tex-for-model)
