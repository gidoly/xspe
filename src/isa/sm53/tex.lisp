;;;; tex.lisp - SM53 textures: TEXS, TLDS, TLD4S, TEX and TLD on the core's samples by handle, for one lane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A texture instruction names its texture and sampler by a handle: the
;;;; word OFFSET of the bound handles TH (state.lisp: c[tex-bank][4 offset],
;;;; the constant buffer the draw names). The handle's bits 19:0 are a
;;;; texture header's index and bits 31:20 a sampler's
;;;; (src/isa/sm53/tic.lisp). The sample itself is the core's
;;;; (src/core/shade.lisp): SHADE-TEX-SAMPLE, -FETCH and -GATHER give one
;;;; component's bits each. So the bodies only read the coordinates from
;;;; the registers and route the components to the registers, as the
;;;; hardware's forms put them.
;;;;
;;;; Fields and register layouts ([SCARLETNX] forms.c shader_texs_outputs,
;;;; shader_texs_type ... shader_texs_dref, emit_texture.c shader_tex_texs,
;;;; shader_tex_tlds, shader_tex_tld4, shader_tex_tex, shader_tex_tld; they
;;;; are [EDEN]'s fields; tools/sailscaf/sm53.names):
;;;;
;;;;   TEXS   TTYPE (53-56) the form: 0 1D.LZ, 1 2D, 2 2D.LZ, 3 2D.LL, 4
;;;;          2D.DC, 5 2D.LL.DC, 6 2D.LZ.DC, 7 ARRAY_2D, 8 ARRAY_2D.LZ, 9
;;;;          ARRAY_2D.LZ.DC, 10 3D, 11 3D.LZ, 12 CUBE, 13 CUBE.LL. x in Ra, y
;;;;          in Ra + 1 (in Rb for 2D and 2D.LZ); an array's layer in Ra's
;;;;          bits 15:0, x in Ra + 1 and y in Rb; a 3D or cube texture's z in
;;;;          Rb; the level and the depth reference in Rb, then Rb + 1
;;;;   TLDS   TTYPE: 0 1D.LZ, 1 1D.LL, 2 2D.LZ, 4 2D.LZ.AOFFI, 5 2D.LL, 6
;;;;          2D.LZ.MS, 7 3D.LZ, 8 ARRAY_2D.LZ, 12 2D.LL.AOFFI; integer
;;;;          coordinates: x in Ra (Rb for an array), y in Rb (Ra + 1 for
;;;;          the LL, 3D and the AOFFI and MS forms, Rb + 1 for an array),
;;;;          z in Rb, the layer in Ra's bits 15:0, the level in Rb
;;;;   TLD4S  a 2D gather of component COMP (52-53): x in Ra, y in Rb (in
;;;;          Ra + 1 with DC or AOFFI), the reference in Rb (Rb + 1 with
;;;;          AOFFI)
;;;;   TEXS, TLDS and TLD4S write their components to Rd, Rd + 1, RD2 and
;;;;          RD2 + 1: SWZ (50-52) picks which, with RD2 = RZ two of them to
;;;;          Rd and Rd + 1 (0 x, 1 y, 2 z, 3 w, 4 xy, 5 xw, 6 yw, 7 zw), else
;;;;          (0 xyz, 1 xyw, 2 xzw, 3 yzw, 4 xyzw) the first two to Rd, Rd +
;;;;          1 and the rest to RD2, RD2 + 1. FP32 (59, TEXS and TLDS) clear
;;;;          or F16 (55, TLD4S) set: as halves, two to a register, the first
;;;;          pair to Rd and the second to RD2 (a missing one 0)
;;;;   TEX    TTYPE (29-30) 1D, 2D, 3D, CUBE, ARRAY (28); LOD (55-57) 0 the
;;;;          implicit level, 1 LZ (level 0), 2 LB (a bias), 3 LL (a level);
;;;;          the layer in Ra's bits 15:0, then the coordinates from Ra (Ra
;;;;          + 1 with an array); the bias or level, then the reference (DC,
;;;;          50) from Rb; MASK (31-34) the components, written to Rd, Rd +
;;;;          1 ... in order
;;;;   TLD    TTYPE and ARRAY as TEX, LOD (55) 0 LZ, 1 LL; the integer
;;;;          coordinates from Ra; the level in Rb; MASK as TEX
;;;;
;;;; A depth compare (DC) gives its result in x, y and z, and 1.0 in w
;;;; (HYPOTHESIS: ScarletNX's translator writes so, [SCARLETNX]
;;;; shader_texs_store; no capture of the GM20B checks it). A pair of halves
;;;; is rounded to nearest, ties to even (HYPOTHESIS: the translator's
;;;; shader_pack_half_rte, for TLDS; PackHalf2x16 for the others, whose
;;;; rounding [GLSL450R17] leaves open).
;;;;
;;;; Not described (refused, :not-described): the bindless forms (TEX.B,
;;;; TLD.B, TLD4.B: the handle in a register), TLD4, TXQ, TMML, TXD and the
;;;; surfaces (SULD, SUST, SUATOM, SURED), the texel offsets (AOFFI), the
;;;; multisampled fetches (MS), TEX's LBA and LLA (a level clamp), a TLD of
;;;; an array (where its layer is read is not checked). TTYPE values no form
;;;; has raise :illegal.

(in-package :isa.sm53)

;;; register R + N for a form's next register: RZ stays RZ, and a register past R254 is RZ
(defmacro tex-reg (r n) `(if (= ,r 255) 255 (min 255 (+ ,r ,n))))

;;; a code of the core's enumeration KIND (shade-dim, shade-lod) as a literal, at expansion: the tiles bake it
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun tex-code (kind name) (macroexpand-1 `(gfx-code ,kind ,name))))

;;; the handle of the instruction's texture, and a register's bits as an integer layer (bits 15:0) made a float
(defmacro tex-handle () '(reg th offset))
(defmacro tex-layer (r) `(int-to-f :f32 :rne (bit-field (reg gpr ,r) 0 16)))

;;; two floats' bits as halves in one word, the first in bits 15:0
(defmacro tex-halves (a b)
  `(logior (fcvt :f16 :f32 :rne ,a) (ash (fcvt :f16 :f32 :rne ,b) 16)))

;;; the components C0 .. C3 to the registers of TEXS, TLDS and TLD4S (the header): SWZ's choice, as words or
;;; (WIDE 0) as halves
(defmacro tex-scalar-write (wide swz c0 c1 c2 c3)
  `(let ((o0 0) (o1 0) (o2 0) (o3 0) (n 0))
     (declare (type (unsigned-byte 32) o0 o1 o2 o3) (type (unsigned-byte 8) n))
     (if (= rd2 255)
         (case ,swz
           (0 (setq o0 ,c0 n 1)) (1 (setq o0 ,c1 n 1)) (2 (setq o0 ,c2 n 1)) (3 (setq o0 ,c3 n 1))
           (4 (setq o0 ,c0 o1 ,c1 n 2)) (5 (setq o0 ,c0 o1 ,c3 n 2)) (6 (setq o0 ,c1 o1 ,c3 n 2))
           (t (setq o0 ,c2 o1 ,c3 n 2)))
         (case ,swz
           (0 (setq o0 ,c0 o1 ,c1 o2 ,c2 n 3)) (1 (setq o0 ,c0 o1 ,c1 o2 ,c3 n 3))
           (2 (setq o0 ,c0 o1 ,c2 o2 ,c3 n 3)) (3 (setq o0 ,c1 o1 ,c2 o2 ,c3 n 3))
           (t (setq o0 ,c0 o1 ,c1 o2 ,c2 o3 ,c3 n 4))))
     (if (= ,wide 1)
         (progn
           (set-reg gpr rd o0)
           (when (>= n 2) (set-reg gpr (tex-reg rd 1) o1))
           (when (>= n 3) (set-reg gpr rd2 o2))
           (when (>= n 4) (set-reg gpr (tex-reg rd2 1) o3)))
         (progn
           (set-reg gpr rd (tex-halves o0 o1))
           (when (>= n 3) (set-reg gpr rd2 (tex-halves o2 o3)))))))

;;; the components C0 .. C3 to the registers of TEX and TLD: MASK's, in order from Rd
(defmacro tex-mask-write (c0 c1 c2 c3)
  `(let ((r rd))
     (declare (type (unsigned-byte 8) r))
     (when (logbitp 0 mask) (set-reg gpr r ,c0) (setq r (tex-reg r 1)))
     (when (logbitp 1 mask) (set-reg gpr r ,c1) (setq r (tex-reg r 1)))
     (when (logbitp 2 mask) (set-reg gpr r ,c2) (setq r (tex-reg r 1)))
     (when (logbitp 3 mask) (set-reg gpr r ,c3))))

;;; one sample's four components, bound to C0 .. C3 around BODY (a depth compare's w is 1.0, the header)
(defmacro with-sample-handle ((handle dim lod-kind flags x y z ref lod) &body body)
  (let ((dim (tex-code 'shade-dim dim)) (lod-kind (tex-code 'shade-lod lod-kind)))
    `(let* ((h ,handle) (tx ,x) (ty ,y) (tz ,z) (tr ,ref) (tl ,lod)
            (c0 (shade-tex-sample 0 h ,dim ,lod-kind ,flags tx ty tz tr tl))
            (c1 (shade-tex-sample 1 h ,dim ,lod-kind ,flags tx ty tz tr tl))
            (c2 (shade-tex-sample 2 h ,dim ,lod-kind ,flags tx ty tz tr tl))
            (c3 ,(if (logtest flags 2)
                     '(fconst :f32 1.0)
                     `(shade-tex-sample 3 h ,dim ,lod-kind ,flags tx ty tz tr tl))))
       (declare (type (unsigned-byte 32) h tx ty tz tr tl c0 c1 c2 c3))
       ,@body)))

(defmacro with-sample ((dim lod-kind flags x y z ref lod) &body body)
  `(with-sample-handle ((tex-handle) ,dim ,lod-kind ,flags ,x ,y ,z ,ref ,lod) ,@body))

(defmacro with-fetch-handle ((handle dim flags x y z lod) &body body)
  (let ((dim (tex-code 'shade-dim dim)))
    `(let* ((h ,handle) (tx ,x) (ty ,y) (tz ,z) (tl ,lod)
            (c0 (shade-tex-fetch 0 h ,dim ,flags tx ty tz tl))
            (c1 (shade-tex-fetch 1 h ,dim ,flags tx ty tz tl))
            (c2 (shade-tex-fetch 2 h ,dim ,flags tx ty tz tl))
            (c3 (shade-tex-fetch 3 h ,dim ,flags tx ty tz tl)))
       (declare (type (unsigned-byte 32) h tx ty tz tl c0 c1 c2 c3))
       ,@body)))

(defmacro with-fetch ((dim flags x y z lod) &body body)
  `(with-fetch-handle ((tex-handle) ,dim ,flags ,x ,y ,z ,lod) ,@body))

;;; ---- TEXS ([SCARLETNX] execute_TEXS) --------------------------------------------
(defmacro texs-form (dim lod-kind flags x y z ref lod)
  `(with-sample (,dim ,lod-kind ,flags ,x ,y ,z ,ref ,lod) (tex-scalar-write fp32 swz c0 c1 c2 c3)))

(defsm53 texs (:doc "TEXS: a texture sample, its components to two register pairs")
  (case ttype
    (0 (texs-form dim-1d explicit 0 (reg gpr ra) 0 0 0 0))
    (1 (texs-form dim-2d implicit 0 (reg gpr ra) (reg gpr rb) 0 0 0))
    (2 (texs-form dim-2d explicit 0 (reg gpr ra) (reg gpr rb) 0 0 0))
    (3 (texs-form dim-2d explicit 0 (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 0 (reg gpr rb)))
    (4 (texs-form dim-2d implicit 2 (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 (reg gpr rb) 0))
    (5 (texs-form dim-2d explicit 2 (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 (reg gpr (tex-reg rb 1)) (reg gpr rb)))
    (6 (texs-form dim-2d explicit 2 (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 (reg gpr rb) 0))
    (7 (texs-form dim-2d implicit 4 (reg gpr (tex-reg ra 1)) (reg gpr rb) (tex-layer ra) 0 0))
    (8 (texs-form dim-2d explicit 4 (reg gpr (tex-reg ra 1)) (reg gpr rb) (tex-layer ra) 0 0))
    (9 (texs-form dim-2d explicit 6 (reg gpr (tex-reg ra 1)) (reg gpr rb) (tex-layer ra) (reg gpr (tex-reg rb 1)) 0))
    (10 (texs-form dim-3d implicit 0 (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr rb) 0 0))
    (11 (texs-form dim-3d explicit 0 (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr rb) 0 0))
    (12 (texs-form dim-cube implicit 0 (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr rb) 0 0))
    (13 (texs-form dim-cube explicit 0 (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr rb) 0 (reg gpr (tex-reg rb 1))))
    (t (raise :illegal))))

;;; ---- TLDS ([SCARLETNX] execute_TLDS) --------------------------------------------
(defmacro tlds-form (dim flags x y z lod)
  `(with-fetch (,dim ,flags ,x ,y ,z ,lod) (tex-scalar-write fp32 swz c0 c1 c2 c3)))

(defsm53 tlds (:doc "TLDS: a texel fetch, its components to two register pairs")
  (case ttype
    (0 (tlds-form dim-1d 0 (reg gpr ra) 0 0 0))
    (1 (tlds-form dim-1d 0 (reg gpr ra) 0 0 (reg gpr rb)))
    (2 (tlds-form dim-2d 0 (reg gpr ra) (reg gpr rb) 0 0))
    (5 (tlds-form dim-2d 0 (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 (reg gpr rb)))
    (7 (tlds-form dim-3d 0 (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr rb) 0))
    (8 (tlds-form dim-2d 4 (reg gpr rb) (reg gpr (tex-reg rb 1)) (bit-field (reg gpr ra) 0 16) 0))
    ;; the texel offsets (AOFFI) and a multisampled texture's sample
    ((4 6 12) (raise :not-described))
    (t (raise :illegal))))

;;; ---- TLD4S ([SCARLETNX] execute_TLD4) -------------------------------------------
(defmacro tld4s-form (comp flags y ref)
  `(let* ((h (tex-handle)) (tx (reg gpr ra)) (ty ,y) (tr ,ref)
          (c0 (shade-tex-gather 0 h ,(tex-code 'shade-dim 'dim-2d) ,flags ,comp tx ty 0 tr))
          (c1 (shade-tex-gather 1 h ,(tex-code 'shade-dim 'dim-2d) ,flags ,comp tx ty 0 tr))
          (c2 (shade-tex-gather 2 h ,(tex-code 'shade-dim 'dim-2d) ,flags ,comp tx ty 0 tr))
          (c3 (shade-tex-gather 3 h ,(tex-code 'shade-dim 'dim-2d) ,flags ,comp tx ty 0 tr)))
     (declare (type (unsigned-byte 32) h tx ty tr c0 c1 c2 c3))
     (if (= f16 1)
         (progn (set-reg gpr rd (tex-halves c0 c1)) (set-reg gpr rd2 (tex-halves c2 c3)))
         (progn (set-reg gpr rd c0) (set-reg gpr (tex-reg rd 1) c1)
                (set-reg gpr rd2 c2) (set-reg gpr (tex-reg rd2 1) c3)))))

;;; one component's gather, with the compare or not (COMP a literal: the gather names it)
(defmacro tld4s-comp (comp)
  `(if (= dc 1)
       (tld4s-form ,comp 2 (reg gpr (tex-reg ra 1)) (reg gpr rb))
       (tld4s-form ,comp 0 (reg gpr rb) 0)))

(defsm53 tld4s (:doc "TLD4S: a gather of one component of four texels, to two register pairs")
  (cond ((= aoffi 1) (raise :not-described))
        (t (case comp
             (0 (tld4s-comp 0))
             (1 (tld4s-comp 1))
             (2 (tld4s-comp 2))
             (t (tld4s-comp 3))))))

;;; ---- TEX, TEX.B ([SCARLETNX] execute_TEX) ---------------------------------------
;;; the coordinates from register A (DIMS of them), the level or bias (L 1) and then the reference (DC) from
;;; Rb (or Rb + 1 when bindless, since Rb holds the handle)
(defmacro tex-form (handle rb-off dim dims lod-kind l flags a)
  `(let ((m0 (reg gpr ,(if (= rb-off 0) 'rb `(tex-reg rb ,rb-off))))
         (m1 (reg gpr (tex-reg rb ,(+ rb-off 1)))))
     (declare (type (unsigned-byte 32) m0 m1) (ignorable m0 m1))
     (with-sample-handle (,handle ,dim ,lod-kind ,flags (reg gpr ,a)
                                  ,(if (>= dims 2) `(reg gpr (tex-reg ,a 1)) 0)
                                  ,(cond ((>= dims 3) `(reg gpr (tex-reg ,a 2)))
                                         ((logtest flags 4) '(tex-layer ra))
                                         (t 0))
                                  ,(if (logtest flags 2) (if (= l 1) 'm1 'm0) 0)
                                  ,(if (= l 1) 'm0 0))
       (tex-mask-write c0 c1 c2 c3))))

;;; TEX's forms for one level mode: a dimension and the array and depth compare bits
(defmacro tex-forms (handle rb-off lod-kind l)
  `(case (logior (ash ttype 2) (ash array 1) dc)
     (#b0000 (tex-form ,handle ,rb-off dim-1d 1 ,lod-kind ,l 0 ra))
     (#b0001 (tex-form ,handle ,rb-off dim-1d 1 ,lod-kind ,l 2 ra))
     (#b0100 (tex-form ,handle ,rb-off dim-2d 2 ,lod-kind ,l 0 ra))
     (#b0101 (tex-form ,handle ,rb-off dim-2d 2 ,lod-kind ,l 2 ra))
     (#b0110 (tex-form ,handle ,rb-off dim-2d 2 ,lod-kind ,l 4 (tex-reg ra 1)))
     (#b0111 (tex-form ,handle ,rb-off dim-2d 2 ,lod-kind ,l 6 (tex-reg ra 1)))
     (#b1000 (tex-form ,handle ,rb-off dim-3d 3 ,lod-kind ,l 0 ra))
     (#b1100 (tex-form ,handle ,rb-off dim-cube 3 ,lod-kind ,l 0 ra))
     (#b1101 (tex-form ,handle ,rb-off dim-cube 3 ,lod-kind ,l 2 ra))
     ;; a 1D array, a cube array (its layer and three coordinates) and the 3D forms with an array or a compare
     (t (raise :not-described))))

(defmacro tex-body (handle rb-off)
  `(case lod
     (0 (tex-forms ,handle ,rb-off implicit 0))
     (1 (tex-forms ,handle ,rb-off explicit 0))
     (2 (tex-forms ,handle ,rb-off bias 1))
     (3 (tex-forms ,handle ,rb-off explicit 1))
     ;; LBA and LLA: a level clamp
     (t (raise :not-described))))

(defsm53 tex (:doc "TEX: a texture sample, the components of its mask to Rd ...")
  (cond ((= aoffi 1) (raise :not-described))
        (t (tex-body (tex-handle) 0))))

(defsm53 tex-b (:doc "TEX.B: a bindless texture sample by a handle in Rb, the components of its mask to Rd ...")
  (cond ((or (= aoffi 1) (= lc 1)) (raise :not-described))
        (t (tex-body (reg gpr rb) 1))))

;;; ---- TLD, TLD.B ([SCARLETNX] execute_TLD) ---------------------------------------
(defmacro tld-form (handle rb-off dim dims)
  `(with-fetch-handle (,handle ,dim 0 (reg gpr ra)
                               ,(if (>= dims 2) '(reg gpr (tex-reg ra 1)) 0)
                               ,(if (>= dims 3) '(reg gpr (tex-reg ra 2)) 0)
                               (if (= lod 1) (reg gpr ,(if (= rb-off 0) 'rb `(tex-reg rb ,rb-off))) 0))
     (tex-mask-write c0 c1 c2 c3)))

(defmacro tld-body (handle rb-off)
  `(case ttype
     (0 (tld-form ,handle ,rb-off dim-1d 1))
     (1 (tld-form ,handle ,rb-off dim-2d 2))
     (2 (tld-form ,handle ,rb-off dim-3d 3))
     (t (raise :not-described))))

(defsm53 tld (:doc "TLD: a texel fetch, the components of its mask to Rd ...")
  (cond ((or (= aoffi 1) (= ms 1) (= array 1)) (raise :not-described))
        (t (tld-body (tex-handle) 0))))

(defsm53 tld-b (:doc "TLD.B: a bindless texel fetch by a handle in Rb, the components of its mask to Rd ...")
  (cond ((or (= aoffi 1) (= ms 1) (= array 1)) (raise :not-described))
        (t (tld-body (reg gpr rb) 1))))

;;; ---- TXQ ([SCARLETNX] execute_TXQ, shader_tex_txq) ------------------------------
;;; HYPOTHESIS: derived from [SCARLETNX] sm53_tex.sail (query=1 only; unverified against GM20B hardware capture).
(defsm53 txq (:doc "TXQ: query a texture's dimensions and mipmap count (width, height, depth/layers, levels)")
  (if (/= query 1)
      (raise :not-described)
      (let* ((h (tex-handle)) (tl (reg gpr ra))
             (c0 (shade-tex-query 0 h tl))
             (c1 (shade-tex-query 1 h tl))
             (c2 (shade-tex-query 2 h tl))
             (c3 (shade-tex-query 3 h tl)))
        (declare (type (unsigned-byte 32) h tl c0 c1 c2 c3))
        (tex-mask-write c0 c1 c2 c3))))
