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
;;;;   TLD    TTYPE and ARRAY as TEX, LOD (55) 0 LZ, 1 LL; the layer in
;;;;          Ra's bits 15:0, then the integer coordinates from Ra (Ra + 1 with
;;;;          an array); the level in Rb (Rb + 1 when bindless); MASK as TEX
;;;;
;;;; A depth compare (DC) gives its result in x, y and z, and 1.0 in w
;;;; (HYPOTHESIS: ScarletNX's translator writes so, [SCARLETNX]
;;;; shader_texs_store; no capture of the GM20B checks it). A pair of halves
;;;; is rounded to nearest, ties to even (HYPOTHESIS: the translator's
;;;; shader_pack_half_rte, for TLDS; PackHalf2x16 for the others, whose
;;;; rounding [GLSL450R17] leaves open).
;;;;
;;;; Not described (refused, :not-described): the bindless gather (TLD4.B),
;;;; TLD4, TXQ (query /= 1), TMML, TXD and the surfaces (SULD, SUST, SUATOM,
;;;; SURED), the texel offsets (AOFFI), the multisampled fetches (MS), TEX's
;;;; LBA and LLA (a level clamp), TLD of a 3D or cube array, and TEX.B's LC.
;;;; TTYPE values no form has raise :illegal.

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

;;; packed 4-bit signed texel offset (AOFFI): bits 3:0 X, 7:4 Y, 11:8 Z (emit_texture.c)
(defmacro tex-aoffi (word shift)
  `(sext 4 (bit-field ,word ,shift 4)))

(defmacro tex-aoffi-add (coord ao shift)
  `(wrap 32 (+ ,coord (wrap 32 (tex-aoffi ,ao ,shift)))))

;;; ---- TLDS ([SCARLETNX] execute_TLDS) --------------------------------------------
(defmacro tlds-form (dim flags x y z lod)
  `(with-fetch (,dim ,flags ,x ,y ,z ,lod) (tex-scalar-write fp32 swz c0 c1 c2 c3)))

(defsm53 tlds (:doc "TLDS: a texel fetch, its components to two register pairs")
  (case ttype
    (0 (tlds-form dim-1d 0 (reg gpr ra) 0 0 0))
    (1 (tlds-form dim-1d 0 (reg gpr ra) 0 0 (reg gpr rb)))
    (2 (tlds-form dim-2d 0 (reg gpr ra) (reg gpr rb) 0 0))
    ;; UNVERIFIED: derived from ScarletNX emit_texture.c (shader_tex_tlds AOFFI / 2DMS sample layouts)
    (4 (let ((ao (reg gpr rb)))
         (tlds-form dim-2d 0 (tex-aoffi-add (reg gpr ra) ao 0) (tex-aoffi-add (reg gpr (tex-reg ra 1)) ao 4) 0 0)))
    (5 (tlds-form dim-2d 0 (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 (reg gpr rb)))
    ;; bit 3 (8) selects multisampled fetch (sample index in Rb; OpImageFetch Sample)
    (6 (tlds-form dim-2d 8 (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 (reg gpr rb)))
    (7 (tlds-form dim-3d 0 (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr rb) 0))
    (8 (tlds-form dim-2d 4 (reg gpr rb) (reg gpr (tex-reg rb 1)) (bit-field (reg gpr ra) 0 16) 0))
    (12 (let ((ao (reg gpr (tex-reg rb 1))))
          (tlds-form dim-2d 0 (tex-aoffi-add (reg gpr ra) ao 0) (tex-aoffi-add (reg gpr (tex-reg ra 1)) ao 4)
                     0 (reg gpr rb))))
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
(defmacro tex-aoffi-coord (coord handle qlod axis ao shift)
  `(let* ((d (shade-tex-query ,axis ,handle ,qlod))
          (dw (if (= d 0) 1 d)))
     (fadd :f32 :rne ,coord (fdiv :f32 :rne (int-to-f :f32 :rne (tex-aoffi ,ao ,shift)) (int-to-f :f32 :rne dw)))))

(defmacro tex-aoffi-qlod (handle l m0)
  (if (= l 1)
      `(if (= lod 3)
           (let* ((lvls (shade-tex-query 3 ,handle 0))
                  (maxl (if (> lvls 0) (wrap 32 (- lvls 1)) 0))
                  (s32 (wrap 32 (fcvt-to-int :f32 :rtz ,m0 ,(- (ash 1 31)) ,(1- (ash 1 31))))))
             (if (= (bit-at s32 31) 1) 0 (if (> s32 maxl) maxl s32)))
           0)
      0))

(defmacro tex-form (handle rb-off dim dims lod-kind l flags a has-aoffi)
  `(let ((m0 (reg gpr ,(if (= rb-off 0) 'rb `(tex-reg rb ,rb-off))))
         (m1 (reg gpr (tex-reg rb ,(+ rb-off 1))))
         (m2 (reg gpr (tex-reg rb ,(+ rb-off 2))))
         (h ,handle))
     (declare (type (unsigned-byte 32) m0 m1 m2 h) (ignorable m0 m1 m2))
     (let* ((ao ,(if (= has-aoffi 1) (if (= l 1) 'm1 'm0) 0))
            (ql ,(if (and (= has-aoffi 1) (not (eq dim 'dim-cube))) `(tex-aoffi-qlod h ,l m0) 0))
            (cx ,(if (and (= has-aoffi 1) (not (eq dim 'dim-cube)))
                     `(tex-aoffi-coord (reg gpr ,a) h ql 0 ao 0)
                     `(reg gpr ,a)))
            (cy ,(cond ((< dims 2) 0)
                       ((and (= has-aoffi 1) (not (eq dim 'dim-cube)))
                        `(tex-aoffi-coord (reg gpr (tex-reg ,a 1)) h ql 1 ao 4))
                       (t `(reg gpr (tex-reg ,a 1)))))
            (cz ,(cond ((>= dims 3)
                        (if (and (= has-aoffi 1) (not (eq dim 'dim-cube)))
                            `(tex-aoffi-coord (reg gpr (tex-reg ,a 2)) h ql 2 ao 8)
                            `(reg gpr (tex-reg ,a 2))))
                       ((logtest flags 4) '(tex-layer ra))
                       (t 0))))
       (declare (type (unsigned-byte 32) ao ql cx cy cz) (ignorable ao ql))
       (with-sample-handle (h ,dim ,lod-kind ,flags cx cy cz
                              ,(if (logtest flags 2)
                                   (case (+ l has-aoffi)
                                     (0 'm0)
                                     (1 'm1)
                                     (t 'm2))
                                   0)
                              ,(if (= l 1) 'm0 0))
         (tex-mask-write c0 c1 c2 c3)))))

;;; TEX's forms for one level mode: a dimension and the array and depth compare bits
(defmacro tex-forms (handle rb-off lod-kind l has-aoffi)
  `(case (logior (ash ttype 2) (ash array 1) dc)
     (#b0000 (tex-form ,handle ,rb-off dim-1d 1 ,lod-kind ,l 0 ra ,has-aoffi))
     (#b0001 (tex-form ,handle ,rb-off dim-1d 1 ,lod-kind ,l 2 ra ,has-aoffi))
     ;; UNVERIFIED: derived from ScarletNX emit_texture.c (1D_ARRAY / 1D_ARRAY.DC coordinate/layer layout)
     (#b0010 (tex-form ,handle ,rb-off dim-1d 1 ,lod-kind ,l 4 (tex-reg ra 1) ,has-aoffi))
     (#b0011 (tex-form ,handle ,rb-off dim-1d 1 ,lod-kind ,l 6 (tex-reg ra 1) ,has-aoffi))
     (#b0100 (tex-form ,handle ,rb-off dim-2d 2 ,lod-kind ,l 0 ra ,has-aoffi))
     (#b0101 (tex-form ,handle ,rb-off dim-2d 2 ,lod-kind ,l 2 ra ,has-aoffi))
     (#b0110 (tex-form ,handle ,rb-off dim-2d 2 ,lod-kind ,l 4 (tex-reg ra 1) ,has-aoffi))
     (#b0111 (tex-form ,handle ,rb-off dim-2d 2 ,lod-kind ,l 6 (tex-reg ra 1) ,has-aoffi))
     (#b1000 (tex-form ,handle ,rb-off dim-3d 3 ,lod-kind ,l 0 ra ,has-aoffi))
     (#b1100 (tex-form ,handle ,rb-off dim-cube 3 ,lod-kind ,l 0 ra ,has-aoffi))
     (#b1101 (tex-form ,handle ,rb-off dim-cube 3 ,lod-kind ,l 2 ra ,has-aoffi))
     ;; a cube array (its layer and three coordinates) and the 3D forms with an array or a compare
     (t (raise :not-described))))

(defmacro tex-body (handle rb-off)
  `(if (= aoffi 1)
       ;; UNVERIFIED: normalized coordinate offset via TXQ derived from ScarletNX emit_texture.c
       (case lod
         (0 (tex-forms ,handle ,rb-off implicit 0 1))
         (1 (tex-forms ,handle ,rb-off explicit 0 1))
         (2 (tex-forms ,handle ,rb-off bias 1 1))
         (3 (tex-forms ,handle ,rb-off explicit 1 1))
         (t (raise :not-described)))
       (case lod
         (0 (tex-forms ,handle ,rb-off implicit 0 0))
         (1 (tex-forms ,handle ,rb-off explicit 0 0))
         (2 (tex-forms ,handle ,rb-off bias 1 0))
         (3 (tex-forms ,handle ,rb-off explicit 1 0))
         ;; LBA and LLA: a level clamp
         (t (raise :not-described)))))

(defsm53 tex (:doc "TEX: a texture sample, the components of its mask to Rd ...")
  (tex-body (tex-handle) 0))

(defsm53 tex-b (:doc "TEX.B: a bindless texture sample by a handle in Rb, the components of its mask to Rd ...")
  (cond ((= lc 1) (raise :not-described))
        (t (tex-body (reg gpr rb) 1))))

;;; ---- TLD, TLD.B ([SCARLETNX] execute_TLD) ---------------------------------------
;;; UNVERIFIED: AOFFI and MS argument ordering derived from ScarletNX emit_texture.c (shader_tex_tld)
(defmacro tld-form (handle rb-off dim flags x y z has-aoffi has-ms)
  `(let* ((tl-raw (if (= lod 1) (reg gpr ,(if (= rb-off 0) 'rb `(tex-reg rb ,rb-off))) 0))
          (ao ,(if (= has-aoffi 1)
                   `(if (= lod 1)
                        (reg gpr (tex-reg rb ,(+ rb-off 1)))
                        (reg gpr ,(if (= rb-off 0) 'rb `(tex-reg rb ,rb-off))))
                   0))
          (sa ,(if (= has-ms 1)
                   `(if (= lod 1)
                        (reg gpr (tex-reg rb ,(+ rb-off 1 has-aoffi)))
                        (reg gpr ,(if (= (+ rb-off has-aoffi) 0) 'rb `(tex-reg rb ,(+ rb-off has-aoffi)))))
                   0))
          (cx ,(if (= has-aoffi 1) `(tex-aoffi-add ,x ao 0) x))
          (cy ,(if (and (= has-aoffi 1) (not (eq dim 'dim-1d))) `(tex-aoffi-add ,y ao 4) y))
          (cz ,(if (and (= has-aoffi 1) (eq dim 'dim-3d)) `(tex-aoffi-add ,z ao 8) z)))
     (declare (type (unsigned-byte 32) tl-raw ao sa cx cy cz) (ignorable ao sa))
     (with-fetch-handle (,handle ,dim ,flags cx cy cz ,(if (= has-ms 1) 'sa 'tl-raw))
       (tex-mask-write c0 c1 c2 c3))))

(defmacro tld-dispatch (handle rb-off ms-flag has-aoffi has-ms)
  `(case (logior (ash ttype 1) array)
     (#b000 (tld-form ,handle ,rb-off dim-1d ,ms-flag (reg gpr ra) 0 0 ,has-aoffi ,has-ms))
     (#b001 (tld-form ,handle ,rb-off dim-1d ,(logior 4 ms-flag) (reg gpr (tex-reg ra 1)) 0 (bit-field (reg gpr ra) 0 16) ,has-aoffi ,has-ms))
     (#b010 (tld-form ,handle ,rb-off dim-2d ,ms-flag (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 ,has-aoffi ,has-ms))
     (#b011 (tld-form ,handle ,rb-off dim-2d ,(logior 4 ms-flag) (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg ra 2))
                      (bit-field (reg gpr ra) 0 16) ,has-aoffi ,has-ms))
     (#b100 (tld-form ,handle ,rb-off dim-3d ,ms-flag (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg ra 2)) ,has-aoffi ,has-ms))
     (t (raise :not-described))))

(defmacro tld-body (handle rb-off)
  `(cond ((and (= aoffi 1) (= ms 1)) (tld-dispatch ,handle ,rb-off 8 1 1))
         ((= aoffi 1) (tld-dispatch ,handle ,rb-off 0 1 0))
         ((= ms 1) (tld-dispatch ,handle ,rb-off 8 0 1))
         (t (tld-dispatch ,handle ,rb-off 0 0 0))))

(defsm53 tld (:doc "TLD: a texel fetch, the components of its mask to Rd ...")
  (tld-body (tex-handle) 0))

(defsm53 tld-b (:doc "TLD.B: a bindless texel fetch by a handle in Rb, the components of its mask to Rd ...")
  (tld-body (reg gpr rb) 1))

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

;;; ---- Batch C hooks and helpers (surfaces, gradients, LOD query, gather) ----
;;; HYPOTHESIS: derived from [SCARLETNX] sm53_texture.sail, emit_texture.c, and forms.c (unverified against GM20B hardware captures).

(declaim (type (unsigned-byte 64) *mx-launch-code* *mx-launch-tex-pool*)
         (type (unsigned-byte 32) *mx-launch-tex-max* *mx-launch-tex-bank*))

(declaim (notinline sm53-tex-sample-grad sm53-tex-lod sm53-surf-load sm53-surf-store sm53-surf-atom))

(defun sm53-tex-sample-grad (k handle dim flags x y z dx0 dx1 dx2 dy0 dy1 dy2)
  "HYPOTHESIS: component K of texture HANDLE sampled at X Y Z with explicit derivatives DX/DY -> its bits. Here 0"
  (declare (type (unsigned-byte 8) k dim flags)
           (type (unsigned-byte 32) handle x y z dx0 dx1 dx2 dy0 dy1 dy2)
           (ignorable k handle dim flags x y z dx0 dx1 dx2 dy0 dy1 dy2))
  0)

(defun sm53-tex-lod (k handle dim flags x y z)
  "HYPOTHESIS: component K (0 mip level, 1 lambda in 24.8 fixed point, 2..3 zero) of TMML for HANDLE -> its bits. Here 0"
  (declare (type (unsigned-byte 8) k dim flags)
           (type (unsigned-byte 32) handle x y z)
           (ignorable k handle dim flags x y z))
  0)

;;; Compute-shader surface helpers reading TIC entries (gen/tex.lisp bit positions) from GMMU.
(defun sm53-surf-tic-addr (handle)
  "GMMU VA of TIC entry for HANDLE's low 20-bit index, or 0 if no pool or out of range"
  (declare (type (unsigned-byte 32) handle))
  (let ((idx (logand handle #xFFFFF)))
    (declare (type (unsigned-byte 32) idx))
    (if (or (= *mx-launch-tex-pool* 0) (> idx *mx-launch-tex-max*))
        0
        (+ *mx-launch-tex-pool* (ash idx 5)))))

(defun sm53-surf-bpp (comps)
  "Byte size of an uncompressed TIC COMPONENTS format code, or 0 if unsupported"
  (declare (type (unsigned-byte 32) comps))
  (case comps
    (1 16)
    (2 12)
    ((3 4 5) 8)
    ((7 8 9 #xC #xD #xE #xF #x20 #x21) 4)
    ((#x12 #x13 #x14 #x15 #x16 #x18 #x1B) 2)
    ((#x1C #x1D #x1E) 1)
    (otherwise 0)))

(defun sm53-surf-mip-bh (bh lh level)
  "GM20B block height log2 of mip LEVEL with LH rows from base block height BH"
  (declare (type (unsigned-byte 32) bh lh level))
  (if (= level 0)
      bh
      (let ((lbh bh))
        (declare (type (unsigned-byte 32) lbh))
        (loop while (and (> lbh 0) (<= lh (ash 8 (- lbh 1)))) do (setq lbh (- lbh 1)))
        lbh)))

(defun sm53-surf-mip-bd (bd ld level)
  "GM20B block depth log2 of 3D mip LEVEL with LD slices from base block depth BD"
  (declare (type (unsigned-byte 32) bd ld level))
  (if (= level 0)
      bd
      (let ((lbd bd))
        (declare (type (unsigned-byte 32) lbd))
        (loop while (and (> lbd 0) (<= ld (ash 1 (- lbd 1)))) do (setq lbd (- lbd 1)))
        lbd)))

(defun sm53-surf-texel-addr (tic-addr bpp dim x y z)
  "GMMU VA of texel (X, Y, Z) in TIC at TIC-ADDR for BPP bytes/texel and surface DIM, or 0 if out of bounds"
  (declare (type (unsigned-byte 64) tic-addr)
           (type (unsigned-byte 8) dim)
           (type (unsigned-byte 32) bpp x y z)
           (ignorable dim))
  (if (= bpp 0)
      0
      (let* ((w1 (mx-read32 (+ tic-addr 4)))
             (w2 (mx-read32 (+ tic-addr 8)))
             (w3 (mx-read32 (+ tic-addr 12)))
             (w4 (mx-read32 (+ tic-addr 16)))
             (w5 (mx-read32 (+ tic-addr 20)))
             (w7 (mx-read32 (+ tic-addr 28)))
             (ver (ldb (byte 3 21) w2))
             (hi (logand w2 #xFFFF))
             (ttype (ldb (byte 4 23) w4)))
        (declare (type (unsigned-byte 32) w1 w2 w3 w4 w5 w7 ver hi ttype))
        (cond
          ((= ver 0)
           (let ((base (logior (ash hi 32) w1))
                 (w (+ 1 (logior (ash (logand w3 #xFFFF) 16) (logand w4 #xFFFF)))))
             (declare (type (unsigned-byte 64) base) (type (unsigned-byte 32) w))
             (if (or (= base 0) (>= x w) (/= y 0) (/= z 0))
                 0
                 (+ base (* (the (unsigned-byte 64) x) bpp)))))
          ((or (= ver 1) (= ver 2))
           (let ((base (logior (ash hi 32) (logand w1 (lognot #x1F))))
                 (pitch (ash (logand w3 #xFFFF) 5))
                 (w (+ 1 (logand w4 #xFFFF)))
                 (h (+ 1 (logand w5 #xFFFF)))
                 (d (if (or (= ttype 2) (= ttype 5) (= ttype 3) (= ttype 8))
                        (+ 1 (ldb (byte 14 16) w5))
                        1)))
             (declare (type (unsigned-byte 64) base) (type (unsigned-byte 32) pitch w h d))
             (if (or (= base 0) (>= x w) (>= y h) (>= z d))
                 0
                 (+ base
                    (* (the (unsigned-byte 64) z) pitch h)
                    (* (the (unsigned-byte 64) y) pitch)
                    (* (the (unsigned-byte 64) x) bpp)))))
          ((or (= ver 3) (= ver 4))
           (let* ((base (logior (ash hi 32) (logand w1 (lognot #x1FF))))
                  (bh (ldb (byte 3 3) w3))
                  (bd (ldb (byte 3 6) w3))
                  (max-mip (ldb (byte 4 28) w3))
                  (min-mip (if (= ttype 7) 0 (ldb (byte 4 0) w7)))
                  (is-3d (= ttype 2))
                  (w0 (+ 1 (logand w4 #xFFFF)))
                  (h0 (+ 1 (logand w5 #xFFFF)))
                  (d0 (if (or is-3d (= ttype 5) (= ttype 3) (= ttype 8))
                          (+ 1 (ldb (byte 14 16) w5))
                          1))
                  (lw (max 1 (ash w0 (- min-mip))))
                  (lh (max 1 (ash h0 (- min-mip))))
                  (ld (if is-3d (max 1 (ash d0 (- min-mip))) d0)))
             (declare (type (unsigned-byte 64) base)
                      (type (unsigned-byte 32) bh bd max-mip min-mip w0 h0 d0 lw lh ld))
             (if (or (= base 0) (>= x lw) (>= y lh) (>= z ld))
                 0
                 (let ((layer-off 0)
                       (mip-off 0))
                   (declare (type (unsigned-byte 64) layer-off mip-off))
                   (when (and (not is-3d) (> z 0))
                     (let ((levels (if (= ttype 7) 1 (+ 1 max-mip)))
                           (sum 0))
                       (declare (type (unsigned-byte 32) levels) (type (unsigned-byte 64) sum))
                       (dotimes (l levels)
                         (let* ((mw (max 1 (ash w0 (- l))))
                                (mh (max 1 (ash h0 (- l))))
                                (mbh (sm53-surf-mip-bh bh mh l)))
                           (declare (type (unsigned-byte 32) mw mh mbh))
                           (setq sum (+ sum (mx-bl-size (* mw bpp) mh 1 mbh 0)))))
                       (when (> levels 1)
                         (let ((blk (ash 512 bh)))
                           (declare (type (unsigned-byte 64) blk))
                           (setq sum (logand (+ sum (- blk 1)) (lognot (- blk 1))))))
                       (setq layer-off (* (the (unsigned-byte 64) z) sum))))
                   (dotimes (l min-mip)
                     (let* ((mw (max 1 (ash w0 (- l))))
                            (mh (max 1 (ash h0 (- l))))
                            (md (if is-3d (max 1 (ash d0 (- l))) 1))
                            (mbh (sm53-surf-mip-bh bh mh l))
                            (mbd (if is-3d (sm53-surf-mip-bd bd md l) 0)))
                       (declare (type (unsigned-byte 32) mw mh md mbh mbd))
                       (setq mip-off (+ mip-off (mx-bl-size (* mw bpp) mh md mbh mbd)))))
                   (let* ((lbh (sm53-surf-mip-bh bh lh min-mip))
                          (lbd (if is-3d (sm53-surf-mip-bd bd ld min-mip) 0))
                          (tex-off (mx-bl-offset (* x bpp) y (if is-3d z 0) (* lw bpp) lh lbh lbd)))
                     (declare (type (unsigned-byte 32) lbh lbd) (type (unsigned-byte 64) tex-off))
                     (+ base layer-off mip-off tex-off))))))
          (t 0)))))

(defun sm53-surf-read16 (gva)
  (declare (type (unsigned-byte 64) gva))
  (logior (mx-read8 gva) (ash (mx-read8 (+ gva 1)) 8)))

(defun sm53-surf-write16 (gva v)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
  (mx-write8 gva (logand v #xFF))
  (mx-write8 (+ gva 1) (logand (ash v -8) #xFF))
  nil)

(defun sm53-surf-decode-comp (val bits dtype)
  "Convert raw BITS-wide texel component VAL using TIC data type DTYPE to SM53 register bits (UNVERIFIED)"
  (declare (type (unsigned-byte 32) val bits dtype))
  (case dtype
    (3 (wrap 32 (case bits (2 (sext 2 val)) (4 (sext 4 val)) (8 (sext 8 val))
                      (10 (sext 10 val)) (16 (sext 16 val)) (otherwise val))))
    (4 val)
    (7 (if (= bits 16) (ldb (byte 32 0) (texfmt-f16-f32-bits (logand val #xFFFF))) val))
    ((2 6) (case bits
             (2 (f32-bits (/ (float val 1.0) 3.0)))
             (4 (f32-bits (/ (float val 1.0) 15.0)))
             (5 (f32-bits (/ (float val 1.0) 31.0)))
             (6 (f32-bits (/ (float val 1.0) 63.0)))
             (8 (f32-bits (/ (float val 1.0) 255.0)))
             (10 (f32-bits (/ (float val 1.0) 1023.0)))
             (16 (f32-bits (/ (float val 1.0) 65535.0)))
             (otherwise 0)))
    ((1 5) (case bits
             (2 (f32-bits (max -1.0 (/ (float (sext 2 val) 1.0) 1.0))))
             (8 (f32-bits (max -1.0 (/ (float (sext 8 val) 1.0) 127.0))))
             (10 (f32-bits (max -1.0 (/ (float (sext 10 val) 1.0) 511.0))))
             (16 (f32-bits (max -1.0 (/ (float (sext 16 val) 1.0) 32767.0))))
             (otherwise 0)))
    (otherwise 0)))

(defun sm53-surf-encode-comp (c bits dtype)
  "Convert SM53 register bits C using TIC data type DTYPE into a BITS-wide raw component (UNVERIFIED)"
  (declare (type (unsigned-byte 32) c bits dtype))
  (case dtype
    ((3 4) (if (< bits 32) (logand c (- (ash 1 bits) 1)) c))
    (7 (if (= bits 16) (ldb (byte 16 0) (f16-bits c)) c))
    ((2 6) (texfmt-f32-unorm c bits))
    ((1 5) (case bits
             (2 (ldb (byte 2 0) (fcvt-to-int :f32 :rne (fmul :f32 :rne c (int-to-f :f32 :rne 1)) -1 1)))
             (8 (ldb (byte 8 0) (fcvt-to-int :f32 :rne (fmul :f32 :rne c (int-to-f :f32 :rne 127)) -127 127)))
             (10 (ldb (byte 10 0) (fcvt-to-int :f32 :rne (fmul :f32 :rne c (int-to-f :f32 :rne 511)) -511 511)))
             (16 (ldb (byte 16 0) (fcvt-to-int :f32 :rne (fmul :f32 :rne c (int-to-f :f32 :rne 32767)) -32767 32767)))
             (otherwise 0)))
    (otherwise 0)))

(defun sm53-surf-read-channel (addr comps dtype ch)
  "Read formatted channel CH (0..3) of texel at GMMU VA ADDR"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) comps dtype ch))
  (let* ((is-int (or (= dtype 3) (= dtype 4)))
         (one (if is-int 1 #x3F800000)))
    (declare (type (unsigned-byte 32) one))
    (case comps
      (1 (sm53-surf-decode-comp (mx-read32 (+ addr (* (the (unsigned-byte 64) ch) 4))) 32 dtype))
      (2 (if (= ch 3) one (sm53-surf-decode-comp (mx-read32 (+ addr (* (the (unsigned-byte 64) ch) 4))) 32 dtype)))
      (3 (let ((w (if (< ch 2) (mx-read32 addr) (mx-read32 (+ addr 4)))))
           (declare (type (unsigned-byte 32) w))
           (sm53-surf-decode-comp (if (oddp ch) (ash w -16) (logand w #xFFFF)) 16 dtype)))
      (4 (if (< ch 2) (sm53-surf-decode-comp (mx-read32 (+ addr (* (the (unsigned-byte 64) ch) 4))) 32 dtype)
             (if (= ch 3) one 0)))
      ((7 8) (if (and (= comps 7) (= ch 3))
                 one
                 (let ((w (mx-read32 addr)))
                   (declare (type (unsigned-byte 32) w))
                   (sm53-surf-decode-comp (logand (ash w (- (* ch 8))) #xFF) 8 dtype))))
      (9 (let ((w (mx-read32 addr)))
           (declare (type (unsigned-byte 32) w))
           (if (= ch 3)
               (sm53-surf-decode-comp (ash w -30) 2 dtype)
               (sm53-surf-decode-comp (logand (ash w (- (* ch 10))) #x3FF) 10 dtype))))
      (#xC (if (< ch 2)
               (let ((w (mx-read32 addr)))
                 (declare (type (unsigned-byte 32) w))
                 (sm53-surf-decode-comp (if (= ch 1) (ash w -16) (logand w #xFFFF)) 16 dtype))
               (if (= ch 3) one 0)))
      (#xF (if (= ch 0) (sm53-surf-decode-comp (mx-read32 addr) 32 dtype) (if (= ch 3) one 0)))
      (#x18 (if (< ch 2)
                (let ((w (sm53-surf-read16 addr)))
                  (declare (type (unsigned-byte 32) w))
                  (sm53-surf-decode-comp (logand (ash w (- (* ch 8))) #xFF) 8 dtype))
                (if (= ch 3) one 0)))
      (#x1B (if (= ch 0) (sm53-surf-decode-comp (sm53-surf-read16 addr) 16 dtype) (if (= ch 3) one 0)))
      (#x1D (if (= ch 0) (sm53-surf-decode-comp (mx-read8 addr) 8 dtype) (if (= ch 3) one 0)))
      (#x21 (let ((w (mx-read32 addr)))
              (declare (type (unsigned-byte 32) w))
              (case ch
                (0 (ldb (byte 32 0) (texfmt-uf-f32-bits (logand w #x7FF) 6)))
                (1 (ldb (byte 32 0) (texfmt-uf-f32-bits (logand (ash w -11) #x7FF) 6)))
                (2 (ldb (byte 32 0) (texfmt-uf-f32-bits (ash w -22) 5)))
                (otherwise one))))
      (#x12 (let ((w (sm53-surf-read16 addr)))
              (declare (type (unsigned-byte 32) w))
              (sm53-surf-decode-comp (logand (ash w (- (* ch 4))) #xF) 4 dtype)))
      (#x14 (let ((w (sm53-surf-read16 addr)))
              (declare (type (unsigned-byte 32) w))
              (case ch
                (0 (sm53-surf-decode-comp (logand w #x1F) 5 dtype))
                (1 (sm53-surf-decode-comp (logand (ash w -5) #x1F) 5 dtype))
                (2 (sm53-surf-decode-comp (logand (ash w -10) #x1F) 5 dtype))
                (otherwise (sm53-surf-decode-comp (ash w -15) 1 dtype)))))
      (#x15 (let ((w (sm53-surf-read16 addr)))
              (declare (type (unsigned-byte 32) w))
              (case ch
                (0 (sm53-surf-decode-comp (logand w #x1F) 5 dtype))
                (1 (sm53-surf-decode-comp (logand (ash w -5) #x3F) 6 dtype))
                (2 (sm53-surf-decode-comp (ash w -11) 5 dtype))
                (otherwise one))))
      (otherwise 0))))

(defun sm53-surf-swiz-channel (addr comps dtype w0 k)
  "Apply TIC component swizzle for output slot K (UNVERIFIED)"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) comps dtype w0 k))
  (let ((src (ldb (byte 3 (+ 19 (* k 3))) w0)))
    (declare (type (unsigned-byte 32) src))
    (case src
      (0 0)
      (2 (sm53-surf-read-channel addr comps dtype 0))
      (3 (sm53-surf-read-channel addr comps dtype 1))
      (4 (sm53-surf-read-channel addr comps dtype 2))
      (5 (sm53-surf-read-channel addr comps dtype 3))
      (6 1)
      (7 #x3F800000)
      (otherwise (sm53-surf-read-channel addr comps dtype k)))))

(defun sm53-surf-load (k handle dim raw x y z)
  "Component K of surface HANDLE at X Y Z (DIM: 1 buffer, 3 2d, 4 2d-array, 5 3d; RAW 1 for unformatted) -> its bits"
  (declare (type (unsigned-byte 8) k dim raw)
           (type (unsigned-byte 32) handle x y z))
  (let ((tic (sm53-surf-tic-addr handle)))
    (declare (type (unsigned-byte 64) tic))
    (if (= tic 0)
        0
        (let* ((w0 (mx-read32 tic))
               (comps (logand w0 #x7F))
               (bpp (sm53-surf-bpp comps))
               (addr (sm53-surf-texel-addr tic bpp dim x y z)))
          (declare (type (unsigned-byte 32) w0 comps bpp) (type (unsigned-byte 64) addr))
          (if (= addr 0)
              0
              (progn
                (mx-before-read addr bpp)
                (if (= raw 1)
                    (cond ((= bpp 1) (if (= k 0) (mx-read8 addr) 0))
                          ((= bpp 2) (if (= k 0) (sm53-surf-read16 addr) 0))
                          ((< (* k 4) bpp) (mx-read32 (+ addr (* (the (unsigned-byte 64) k) 4))))
                          (t 0))
                    (sm53-surf-swiz-channel addr comps (ldb (byte 3 7) w0) w0 k))))))))

(defun sm53-surf-store (handle dim mask x y z c0 c1 c2 c3)
  "Store components C0..C3 masked by MASK into surface HANDLE at X Y Z -> nil"
  (declare (type (unsigned-byte 8) dim mask)
           (type (unsigned-byte 32) handle x y z c0 c1 c2 c3))
  (let ((tic (sm53-surf-tic-addr handle)))
    (declare (type (unsigned-byte 64) tic))
    (when (/= tic 0)
      (let* ((w0 (mx-read32 tic))
             (comps (logand w0 #x7F))
             (dtype (ldb (byte 3 7) w0))
             (bpp (sm53-surf-bpp comps))
             (addr (sm53-surf-texel-addr tic bpp dim x y z)))
        (declare (type (unsigned-byte 32) w0 comps dtype bpp) (type (unsigned-byte 64) addr))
        (when (/= addr 0)
          (when (/= (logand mask #xF) #xF)
            (mx-before-read addr bpp)
            (unless (logbitp 0 mask) (setq c0 (sm53-surf-read-channel addr comps dtype 0)))
            (unless (logbitp 1 mask) (setq c1 (sm53-surf-read-channel addr comps dtype 1)))
            (unless (logbitp 2 mask) (setq c2 (sm53-surf-read-channel addr comps dtype 2)))
            (unless (logbitp 3 mask) (setq c3 (sm53-surf-read-channel addr comps dtype 3))))
          (case comps
            (1 (when (logbitp 0 mask) (mx-write32 addr (sm53-surf-encode-comp c0 32 dtype)))
               (when (logbitp 1 mask) (mx-write32 (+ addr 4) (sm53-surf-encode-comp c1 32 dtype)))
               (when (logbitp 2 mask) (mx-write32 (+ addr 8) (sm53-surf-encode-comp c2 32 dtype)))
               (when (logbitp 3 mask) (mx-write32 (+ addr 12) (sm53-surf-encode-comp c3 32 dtype))))
            (2 (when (logbitp 0 mask) (mx-write32 addr (sm53-surf-encode-comp c0 32 dtype)))
               (when (logbitp 1 mask) (mx-write32 (+ addr 4) (sm53-surf-encode-comp c1 32 dtype)))
               (when (logbitp 2 mask) (mx-write32 (+ addr 8) (sm53-surf-encode-comp c2 32 dtype))))
            (3 (when (or (logbitp 0 mask) (logbitp 1 mask))
                 (mx-write32 addr (logior (sm53-surf-encode-comp c0 16 dtype)
                                          (ash (sm53-surf-encode-comp c1 16 dtype) 16))))
               (when (or (logbitp 2 mask) (logbitp 3 mask))
                 (mx-write32 (+ addr 4) (logior (sm53-surf-encode-comp c2 16 dtype)
                                                (ash (sm53-surf-encode-comp c3 16 dtype) 16)))))
            (4 (when (logbitp 0 mask) (mx-write32 addr (sm53-surf-encode-comp c0 32 dtype)))
               (when (logbitp 1 mask) (mx-write32 (+ addr 4) (sm53-surf-encode-comp c1 32 dtype))))
            ((7 8)
             (mx-write32 addr
                         (logior (sm53-surf-encode-comp c0 8 dtype)
                                 (ash (sm53-surf-encode-comp c1 8 dtype) 8)
                                 (ash (sm53-surf-encode-comp c2 8 dtype) 16)
                                 (ash (if (= comps 7) 255 (sm53-surf-encode-comp c3 8 dtype)) 24))))
            (9
             (mx-write32 addr
                         (logior (sm53-surf-encode-comp c0 10 dtype)
                                 (ash (sm53-surf-encode-comp c1 10 dtype) 10)
                                 (ash (sm53-surf-encode-comp c2 10 dtype) 20)
                                 (ash (sm53-surf-encode-comp c3 2 dtype) 30))))
            (#xC
             (mx-write32 addr
                         (logior (sm53-surf-encode-comp c0 16 dtype)
                                 (ash (sm53-surf-encode-comp c1 16 dtype) 16))))
            (#xF
             (when (logbitp 0 mask)
               (mx-write32 addr (sm53-surf-encode-comp c0 32 dtype))))
            (#x18
             (sm53-surf-write16 addr
                                (logior (sm53-surf-encode-comp c0 8 dtype)
                                        (ash (sm53-surf-encode-comp c1 8 dtype) 8))))
            (#x1B
             (when (logbitp 0 mask)
               (sm53-surf-write16 addr (sm53-surf-encode-comp c0 16 dtype))))
            (#x1D
             (when (logbitp 0 mask)
               (mx-write8 addr (logand (sm53-surf-encode-comp c0 8 dtype) #xFF))))
            (#x21
             (mx-write32 addr
                         (logior (texfmt-f32-uf c0 6)
                                 (ash (texfmt-f32-uf c1 6) 11)
                                 (ash (texfmt-f32-uf c2 5) 22))))
            (#x12
             (sm53-surf-write16 addr
                                (logior (sm53-surf-encode-comp c0 4 dtype)
                                        (ash (sm53-surf-encode-comp c1 4 dtype) 4)
                                        (ash (sm53-surf-encode-comp c2 4 dtype) 8)
                                        (ash (sm53-surf-encode-comp c3 4 dtype) 12))))
            (#x14
             (sm53-surf-write16 addr
                                (logior (sm53-surf-encode-comp c0 5 dtype)
                                        (ash (sm53-surf-encode-comp c1 5 dtype) 5)
                                        (ash (sm53-surf-encode-comp c2 5 dtype) 10)
                                        (ash (sm53-surf-encode-comp c3 1 dtype) 15))))
            (#x15
             (sm53-surf-write16 addr
                                (logior (sm53-surf-encode-comp c0 5 dtype)
                                        (ash (sm53-surf-encode-comp c1 6 dtype) 5)
                                        (ash (sm53-surf-encode-comp c2 5 dtype) 11))))
            (otherwise nil))))))
  nil)

(defun sm53-surf-atom (handle dim op dtype x y z val)
  "HYPOTHESIS: atomic/reduction OP (0..8) of DTYPE (0 U32, 1 S32, 6 U32) with VAL on surface HANDLE at X Y Z -> old word. Here 0"
  (declare (type (unsigned-byte 8) dim op dtype)
           (type (unsigned-byte 32) handle x y z val)
           (ignorable handle dim op dtype x y z val))
  0)

;;; ---- TXQ.B ([SCARLETNX] execute_TXQ, shader_tex_txq) ----------------------------
(defsm53 txq-b (:doc "TXQ.B: query a bindless texture's dimensions and mipmap count (HYPOTHESIS)")
  (if (/= query 1)
      (raise :not-described)
      (let* ((h (reg gpr ra)) (tl (reg gpr (tex-reg ra 1)))
             (c0 (shade-tex-query 0 h tl))
             (c1 (shade-tex-query 1 h tl))
             (c2 (shade-tex-query 2 h tl))
             (c3 (shade-tex-query 3 h tl)))
        (declare (type (unsigned-byte 32) h tl c0 c1 c2 c3))
        (tex-mask-write c0 c1 c2 c3))))

;;; ---- TLD4 and TLD4.B ([SCARLETNX] execute_TLD4, shader_tex_tld4) -----------------
(defmacro tld4-emit (dim comp flags handle tx ty tz ref)
  `(let* ((c0 (shade-tex-gather 0 ,handle ,(tex-code 'shade-dim dim) ,flags ,comp ,tx ,ty ,tz ,ref))
          (c1 (shade-tex-gather 1 ,handle ,(tex-code 'shade-dim dim) ,flags ,comp ,tx ,ty ,tz ,ref))
          (c2 (shade-tex-gather 2 ,handle ,(tex-code 'shade-dim dim) ,flags ,comp ,tx ,ty ,tz ,ref))
          (c3 (shade-tex-gather 3 ,handle ,(tex-code 'shade-dim dim) ,flags ,comp ,tx ,ty ,tz ,ref)))
     (declare (type (unsigned-byte 32) c0 c1 c2 c3))
     (tex-mask-write c0 c1 c2 c3)))

(defmacro tld4-comp-dispatch (dim flags handle tx ty tz ref)
  `(let ((h ,handle) (x ,tx) (y ,ty) (z ,tz) (tr ,ref))
     (declare (type (unsigned-byte 32) h x y z tr))
     (case comp
       (0 (tld4-emit ,dim 0 ,flags h x y z tr))
       (1 (tld4-emit ,dim 1 ,flags h x y z tr))
       (2 (tld4-emit ,dim 2 ,flags h x y z tr))
       (t (tld4-emit ,dim 3 ,flags h x y z tr)))))

(defmacro tld4-dispatch (handle ref)
  `(cond ((= aoffi 3) (raise :illegal))
         ((/= aoffi 0) (raise :not-described))
         (t (let ((tr (if (= dc 1) ,ref 0)))
              (declare (type (unsigned-byte 32) tr))
              (case (logior (ash ttype 2) (ash array 1) dc)
                (#b0000 (tld4-comp-dispatch dim-1d 0 ,handle (reg gpr ra) 0 0 tr))
                (#b0001 (tld4-comp-dispatch dim-1d 2 ,handle (reg gpr ra) 0 0 tr))
                (#b0100 (tld4-comp-dispatch dim-2d 0 ,handle (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 tr))
                (#b0101 (tld4-comp-dispatch dim-2d 2 ,handle (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 tr))
                (#b0110 (tld4-comp-dispatch dim-2d 4 ,handle (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg ra 2)) (tex-layer ra) tr))
                (#b0111 (tld4-comp-dispatch dim-2d 6 ,handle (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg ra 2)) (tex-layer ra) tr))
                (#b1100 (tld4-comp-dispatch dim-cube 0 ,handle (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg ra 2)) tr))
                (#b1101 (tld4-comp-dispatch dim-cube 2 ,handle (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg ra 2)) tr))
                (t (raise :not-described)))))))

(defsm53 tld4 (:doc "TLD4: four-texel gather of one component into masked Rd... (HYPOTHESIS)")
  (tld4-dispatch (tex-handle) (reg gpr rb)))

(defsm53 tld4-b (:doc "TLD4.B: bindless four-texel gather of one component into masked Rd... (HYPOTHESIS)")
  (if (= min-lod 1)
      (raise :not-described)
      (tld4-dispatch (reg gpr rb) (reg gpr (tex-reg rb 1)))))

;;; ---- TXD and TXD.B ([SCARLETNX] execute_TXD, shader_tex_txd) --------------------
(defmacro txd-form (dim count flags handle coord-base)
  `(let* ((h ,handle)
          (tx (reg gpr ,coord-base))
          (ty ,(if (>= count 2) `(reg gpr (tex-reg ,coord-base 1)) 0))
          (tz ,(cond ((>= count 3) `(reg gpr (tex-reg ,coord-base 2)))
                     ((logtest flags 4) `(tex-layer (tex-reg ,coord-base ,count)))
                     (t 0)))
          (dx0 (reg gpr rb)) (dy0 (reg gpr (tex-reg rb 1)))
          (dx1 ,(if (>= count 2) '(reg gpr (tex-reg rb 2)) 0))
          (dy1 ,(if (>= count 2) '(reg gpr (tex-reg rb 3)) 0))
          (dx2 ,(if (>= count 3) '(reg gpr (tex-reg rb 4)) 0))
          (dy2 ,(if (>= count 3) '(reg gpr (tex-reg rb 5)) 0))
          (c0 (sm53-tex-sample-grad 0 h ,(tex-code 'shade-dim dim) ,flags tx ty tz dx0 dx1 dx2 dy0 dy1 dy2))
          (c1 (sm53-tex-sample-grad 1 h ,(tex-code 'shade-dim dim) ,flags tx ty tz dx0 dx1 dx2 dy0 dy1 dy2))
          (c2 (sm53-tex-sample-grad 2 h ,(tex-code 'shade-dim dim) ,flags tx ty tz dx0 dx1 dx2 dy0 dy1 dy2))
          (c3 (sm53-tex-sample-grad 3 h ,(tex-code 'shade-dim dim) ,flags tx ty tz dx0 dx1 dx2 dy0 dy1 dy2)))
     (declare (type (unsigned-byte 32) h tx ty tz dx0 dy0 dx1 dy1 dx2 dy2 c0 c1 c2 c3))
     (tex-mask-write c0 c1 c2 c3)))

(defmacro txd-dispatch (handle coord-base)
  `(cond ((or (= aoffi 1) (= dc 1)) (raise :not-described))
         (t (case (logior (ash ttype 1) array)
              (#b000 (txd-form dim-1d 1 0 ,handle ,coord-base))
              (#b010 (txd-form dim-2d 2 0 ,handle ,coord-base))
              (#b011 (txd-form dim-2d 2 4 ,handle ,coord-base))
              (#b100 (txd-form dim-3d 3 0 ,handle ,coord-base))
              (#b110 (txd-form dim-cube 3 0 ,handle ,coord-base))
              (t (raise :not-described))))))

(defsm53 txd (:doc "TXD: texture sample with explicit derivatives (HYPOTHESIS)")
  (txd-dispatch (tex-handle) ra))

(defsm53 txd-b (:doc "TXD.B: bindless texture sample with explicit derivatives (HYPOTHESIS)")
  (txd-dispatch (reg gpr ra) (tex-reg ra 1)))

;;; ---- TMML and TMML.B ([SCARLETNX] execute_TMML, shader_tex_tmml) ----------------
(defmacro tmml-form (dim dims flags handle)
  `(let* ((h ,handle)
          (base ,(if (logtest flags 4) '(tex-reg ra 1) 'ra))
          (tx (reg gpr base))
          (ty ,(if (>= dims 2) '(reg gpr (tex-reg base 1)) 0))
          (tz ,(cond ((>= dims 3) '(reg gpr (tex-reg base 2)))
                     ((logtest flags 4) '(tex-layer ra))
                     (t 0)))
          (c0 (shade-tex-lod 0 h ,(tex-code 'shade-dim dim) ,flags tx ty tz))
          (c1 (shade-tex-lod 1 h ,(tex-code 'shade-dim dim) ,flags tx ty tz))
          (c2 (shade-tex-lod 2 h ,(tex-code 'shade-dim dim) ,flags tx ty tz))
          (c3 (shade-tex-lod 3 h ,(tex-code 'shade-dim dim) ,flags tx ty tz)))
     (declare (type (unsigned-byte 8) base)
              (type (unsigned-byte 32) h tx ty tz c0 c1 c2 c3))
     (tex-mask-write c0 c1 c2 c3)))

(defmacro tmml-dispatch (handle)
  `(case (logior (ash ttype 1) array)
     (#b000 (tmml-form dim-1d 1 0 ,handle))
     (#b010 (tmml-form dim-2d 2 0 ,handle))
     (#b011 (tmml-form dim-2d 2 4 ,handle))
     (#b100 (tmml-form dim-3d 3 0 ,handle))
     (#b110 (tmml-form dim-cube 3 0 ,handle))
     (t (raise :not-described))))

(defsm53 tmml (:doc "TMML: query mipmap level and computed lambda (HYPOTHESIS)")
  (tmml-dispatch (tex-handle)))

(defsm53 tmml-b (:doc "TMML.B: bindless query of mipmap level and computed lambda (HYPOTHESIS)")
  (tmml-dispatch (reg gpr rb)))

;;; ---- SULD, SUST, SURED, SUATOM ([SCARLETNX] execute_SURFACE, shader_tex_surface) -
(defmacro surf-handle (bound-p off)
  `(if ,bound-p
       (if (/= *mx-launch-code* 0)
           (cbuf *mx-launch-tex-bank* (* ,off 4))
           (reg th ,off))
       (reg gpr (bit-field ,off 3 8))))

(defmacro surf-coords ((x y z) &body body)
  `(let* ((,x (reg gpr ra))
          (,y (if (= dim 1) 0 (reg gpr (tex-reg ra 1))))
          (,z (case dim
                (4 (bit-field (reg gpr (tex-reg ra 2)) 0 16))
                (5 (reg gpr (tex-reg ra 2)))
                (t 0))))
     (declare (type (unsigned-byte 32) ,x ,y ,z))
     ,@body))

(defsm53 suld (:doc "SULD: load from a bound or bindless surface (HYPOTHESIS)")
  (if (or (not (or (= dim 1) (= dim 3) (= dim 4) (= dim 5)))
          (and (= raw 1) (/= mask 4)))
      (raise :not-described)
      (surf-coords (tx ty tz)
        (let ((h (surf-handle (= bound 1) offset)))
          (declare (type (unsigned-byte 32) h))
          (if (= raw 1)
              (set-reg gpr rd (sm53-surf-load 0 h dim 1 tx ty tz))
              (let* ((c0 (sm53-surf-load 0 h dim 0 tx ty tz))
                     (c1 (sm53-surf-load 1 h dim 0 tx ty tz))
                     (c2 (sm53-surf-load 2 h dim 0 tx ty tz))
                     (c3 (sm53-surf-load 3 h dim 0 tx ty tz)))
                (declare (type (unsigned-byte 32) c0 c1 c2 c3))
                (tex-mask-write c0 c1 c2 c3)))))))

(defsm53 sust (:doc "SUST: store to a bound or bindless surface (HYPOTHESIS)")
  (if (or (= raw 1) (not (or (= dim 1) (= dim 3) (= dim 4) (= dim 5))))
      (raise :not-described)
      (surf-coords (tx ty tz)
        (let ((h (surf-handle (= bound 1) offset))
              (r rd) (c0 0) (c1 0) (c2 0) (c3 0))
          (declare (type (unsigned-byte 32) h c0 c1 c2 c3) (type (unsigned-byte 8) r))
          (when (logbitp 0 mask) (setq c0 (reg gpr r) r (tex-reg r 1)))
          (when (logbitp 1 mask) (setq c1 (reg gpr r) r (tex-reg r 1)))
          (when (logbitp 2 mask) (setq c2 (reg gpr r) r (tex-reg r 1)))
          (when (logbitp 3 mask) (setq c3 (reg gpr r)))
          (sm53-surf-store h dim mask tx ty tz c0 c1 c2 c3)))))

(defsm53 sured (:doc "SURED: atomic reduction on a bound or bindless surface (HYPOTHESIS)")
  (if (or (not (or (= dim 1) (= dim 3) (= dim 4) (= dim 5)))
          (> dtype 1) (/= b23 0) (/= f49w2 0))
      (raise :not-described)
      (surf-coords (tx ty tz)
        (let ((h (surf-handle (= bound 1) offset)))
          (declare (type (unsigned-byte 32) h))
          (sm53-surf-atom h dim op dtype tx ty tz (reg gpr rd))
          nil))))

(defsm53 suatom (:doc "SUATOM: atomic operation returning prior value on a surface (HYPOTHESIS)")
  (cond ((> op 8) (raise :illegal))
        ((or (not (or (= dim 1) (= dim 3) (= dim 4) (= dim 5)))
             (not (or (<= dtype 1) (= dtype 6)))
             (/= f49w2 0))
         (raise :not-described))
        (t (surf-coords (tx ty tz)
             (let ((h (surf-handle (= bindless 0) offset)))
               (declare (type (unsigned-byte 32) h))
               (set-reg gpr rd (sm53-surf-atom h dim op dtype tx ty tz (reg gpr rb))))))))
