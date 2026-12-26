;;;; tex.lisp - SM53 textures: TEXS, TLDS, TLD4S, TEX and TLD on the core's samples by handle, for one lane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A texture instruction names its texture and sampler by a handle: the
;;;; word OFFSET of the bound handles TH (state.lisp: c[tex-bank][4 offset],
;;;; the constant buffer the draw names). The handle's bits 19:0 are a
;;;; texture header's index and bits 31:20 a sampler's
;;;; (src/dev/gpu/nvgpu/tic.lisp). The sample itself is the core's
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

(in-package :isa.nvsass)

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

;;; the components C0 .. C3 to the registers of TEX and TLD: MASK's, packed into Rd, Rd + 1, ... Each register is written
;;; at one place and its value is the N-th set component by two or three tests, for each translated instruction has all
;;; four values (a table of the 15 masks in each made the Switch kit's C twice as large)
(defmacro tex-mask-write (c0 c1 c2 c3)
  `(progn
     (when (/= mask 0)
       (set-reg gpr rd (if (logbitp 0 mask) ,c0 (if (logbitp 1 mask) ,c1 (if (logbitp 2 mask) ,c2 ,c3)))))
     (when (>= (logcount mask) 2)
       (set-reg gpr (tex-reg rd 1)
                (if (= (logand mask 3) 3) ,c1 (if (and (logbitp 2 mask) (/= (logand mask 3) 0)) ,c2 ,c3))))
     (when (>= (logcount mask) 3)
       (set-reg gpr (tex-reg rd 2) (if (= (logand mask 7) 7) ,c2 ,c3)))
     (when (= mask 15)
       (set-reg gpr (tex-reg rd 3) ,c3))))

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
(defmacro tld4-off-coord (coord handle axis raw shift)
  "Shift COORD by signed 6-bit texel offset from RAW at SHIFT divided by queried mip-0 extent along AXIS."
  `(let* ((d (shade-tex-query ,axis ,handle 0))
          (dw (if (= d 0) 1 d)))
     (fadd :f32 :rne ,coord (fdiv :f32 :rne (int-to-f :f32 :rne (sext 6 (bit-field ,raw ,shift 6))) (int-to-f :f32 :rne dw)))))

(defmacro tld4s-form (comp flags y ref has-aoffi)
  `(let* ((h (tex-handle))
          (rx (reg gpr ra))
          (ry ,y)
          (tr ,ref)
          ,@(when (= has-aoffi 1) '((ao (reg gpr rb))))
          (tx ,(if (= has-aoffi 1) '(tld4-off-coord rx h 0 ao 0) 'rx))
          (ty ,(if (= has-aoffi 1) '(tld4-off-coord ry h 1 ao 8) 'ry))
          (c0 (shade-tex-gather 0 h ,(tex-code 'shade-dim 'dim-2d) ,flags ,comp tx ty 0 tr))
          (c1 (shade-tex-gather 1 h ,(tex-code 'shade-dim 'dim-2d) ,flags ,comp tx ty 0 tr))
          (c2 (shade-tex-gather 2 h ,(tex-code 'shade-dim 'dim-2d) ,flags ,comp tx ty 0 tr))
          (c3 (shade-tex-gather 3 h ,(tex-code 'shade-dim 'dim-2d) ,flags ,comp tx ty 0 tr)))
     (declare (type (unsigned-byte 32) h rx ry tr ,@(when (= has-aoffi 1) '(ao)) tx ty c0 c1 c2 c3))
     (if (= f16 1)
         (progn (set-reg gpr rd (tex-halves c0 c1)) (set-reg gpr rd2 (tex-halves c2 c3)))
         (progn (set-reg gpr rd c0) (set-reg gpr (tex-reg rd 1) c1)
                (set-reg gpr rd2 c2) (set-reg gpr (tex-reg rd2 1) c3)))))

;;; one component's gather, with optional AOFFI and depth compare (COMP a literal: the gather names it)
(defmacro tld4s-comp (comp)
  `(if (= aoffi 1)
       (if (= dc 1)
           (tld4s-form ,comp 2 (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg rb 1)) 1)
           (tld4s-form ,comp 0 (reg gpr (tex-reg ra 1)) 0 1))
       (if (= dc 1)
           (tld4s-form ,comp 2 (reg gpr (tex-reg ra 1)) (reg gpr rb) 0)
           (tld4s-form ,comp 0 (reg gpr rb) 0 0))))

(defsm53 tld4s (:doc "TLD4S: a gather of one component of four texels, to two register pairs")
  (case comp
    (0 (tld4s-comp 0))
    (1 (tld4s-comp 1))
    (2 (tld4s-comp 2))
    (t (tld4s-comp 3))))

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

(defmacro tex-form-cube-arr (handle rb-off lod-kind l flags a)
  (let ((lod-code (tex-code 'shade-lod lod-kind)))
    `(let* ((h ,handle) (tl ,(if (= l 1) `(reg gpr ,(if (= rb-off 0) 'rb `(tex-reg rb ,rb-off))) 0))
            (tw (tex-layer ,a)) (tx (reg gpr (tex-reg ,a 1)))
            (ty (reg gpr (tex-reg ,a 2))) (tz (reg gpr (tex-reg ,a 3)))
            (c0 (shade-tex-sample4 0 h ,(tex-code 'shade-dim 'dim-cube) ,lod-code ,flags tx ty tz tw 0 tl))
            (c1 (shade-tex-sample4 1 h ,(tex-code 'shade-dim 'dim-cube) ,lod-code ,flags tx ty tz tw 0 tl))
            (c2 (shade-tex-sample4 2 h ,(tex-code 'shade-dim 'dim-cube) ,lod-code ,flags tx ty tz tw 0 tl))
            (c3 (shade-tex-sample4 3 h ,(tex-code 'shade-dim 'dim-cube) ,lod-code ,flags tx ty tz tw 0 tl)))
       (declare (type (unsigned-byte 32) h tl tw tx ty tz c0 c1 c2 c3))
       (tex-mask-write c0 c1 c2 c3))))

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
     (#b1110 (tex-form-cube-arr ,handle ,rb-off ,lod-kind ,l 4 ra))
     ;; cube-array depth compare and 3D array/compare forms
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

(declaim (notinline sm53-tex-lod sm53-surf-atom))

(defun sm53-tex-lod (k handle dim flags x y z)
  "HYPOTHESIS: component K (0 mip level, 1 lambda in 24.8 fixed point, 2..3 zero) of TMML for HANDLE -> its bits. Here 0"
  (declare (type (unsigned-byte 8) k dim flags)
           (type (unsigned-byte 32) handle x y z)
           (ignorable k handle dim flags x y z))
  0)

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

(defmacro tld4-off1-emit (dim comp flags handle rb-off tx ty tz ref)
  `(let* ((h ,handle) (x ,tx) (y ,ty) (z ,tz) (tr ,ref)
          (ao (reg gpr (tex-reg rb ,rb-off))))
     (declare (type (unsigned-byte 32) h x y z tr ao))
     (tld4-emit ,dim ,comp ,flags h
                (tld4-off-coord x h 0 ao 0)
                ,(if (eq dim 'dim-1d) 'y '(tld4-off-coord y h 1 ao 8))
                z tr)))

(defmacro tld4-ptp-tap (dim comp flags h tx ty tz tr raw shift)
  `(shade-tex-gather 3 ,h ,(tex-code 'shade-dim dim) ,flags ,comp
                     (tld4-off-coord ,tx ,h 0 ,raw ,shift)
                     ,(if (eq dim 'dim-1d) ty `(tld4-off-coord ,ty ,h 1 ,raw ,(+ shift 8)))
                     ,tz ,tr))

(defmacro tld4-ptp-emit (dim comp flags handle rb-off tx ty tz ref)
  `(let* ((h ,handle) (x ,tx) (y ,ty) (z ,tz) (tr ,ref)
          (o0 (reg gpr (tex-reg rb ,rb-off)))
          (o1 (reg gpr (tex-reg rb ,(+ rb-off 1))))
          (c0 (tld4-ptp-tap ,dim ,comp ,flags h x y z tr o0 0))
          (c1 (tld4-ptp-tap ,dim ,comp ,flags h x y z tr o0 16))
          (c2 (tld4-ptp-tap ,dim ,comp ,flags h x y z tr o1 0))
          (c3 (tld4-ptp-tap ,dim ,comp ,flags h x y z tr o1 16)))
     (declare (type (unsigned-byte 32) h x y z tr o0 o1 c0 c1 c2 c3))
     (tex-mask-write c0 c1 c2 c3)))

(defmacro tld4-comp-dispatch (mode dim flags handle rb-off tx ty tz ref)
  (let ((emit (ecase mode (0 'tld4-emit) (1 'tld4-off1-emit) (2 'tld4-ptp-emit))))
    (flet ((arm (c)
             (if (= mode 0)
                 `(,emit ,dim ,c ,flags h x y z tr)
                 `(,emit ,dim ,c ,flags h ,rb-off x y z tr))))
      `(let ((h ,handle) (x ,tx) (y ,ty) (z ,tz) (tr ,ref))
         (declare (type (unsigned-byte 32) h x y z tr))
         (case comp
           (0 ,(arm 0))
           (1 ,(arm 1))
           (2 ,(arm 2))
           (t ,(arm 3)))))))

(defmacro tld4-dim-dispatch (mode handle rb-off ref)
  `(let ((tr (if (= dc 1) ,ref 0)))
     (declare (type (unsigned-byte 32) tr))
     (case (logior (ash ttype 2) (ash array 1) dc)
       (#b0000 (tld4-comp-dispatch ,mode dim-1d 0 ,handle ,rb-off (reg gpr ra) 0 0 tr))
       (#b0001 (tld4-comp-dispatch ,mode dim-1d 2 ,handle ,rb-off (reg gpr ra) 0 0 tr))
       (#b0100 (tld4-comp-dispatch ,mode dim-2d 0 ,handle ,rb-off (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 tr))
       (#b0101 (tld4-comp-dispatch ,mode dim-2d 2 ,handle ,rb-off (reg gpr ra) (reg gpr (tex-reg ra 1)) 0 tr))
       (#b0110 (tld4-comp-dispatch ,mode dim-2d 4 ,handle ,rb-off (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg ra 2)) (tex-layer ra) tr))
       (#b0111 (tld4-comp-dispatch ,mode dim-2d 6 ,handle ,rb-off (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg ra 2)) (tex-layer ra) tr))
       ,@(when (= mode 0)
           `((#b1100 (tld4-comp-dispatch 0 dim-cube 0 ,handle ,rb-off (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg ra 2)) tr))
             (#b1101 (tld4-comp-dispatch 0 dim-cube 2 ,handle ,rb-off (reg gpr ra) (reg gpr (tex-reg ra 1)) (reg gpr (tex-reg ra 2)) tr))))
       (t (raise :not-described)))))

(defmacro tld4-dispatch (handle rb-off)
  `(cond ((= aoffi 3) (raise :illegal))
         ((= aoffi 1) (tld4-dim-dispatch 1 ,handle ,rb-off (reg gpr (tex-reg rb ,(+ rb-off 1)))))
         ((= aoffi 2) (tld4-dim-dispatch 2 ,handle ,rb-off (reg gpr (tex-reg rb ,(+ rb-off 2)))))
         (t (tld4-dim-dispatch 0 ,handle ,rb-off (reg gpr (tex-reg rb ,rb-off))))))

(defsm53 tld4 (:doc "TLD4: four-texel gather of one component into masked Rd... (HYPOTHESIS)")
  (tld4-dispatch (tex-handle) 0))

(defsm53 tld4-b (:doc "TLD4.B: bindless four-texel gather of one component into masked Rd... (HYPOTHESIS)")
  (if (= min-lod 1)
      (raise :not-described)
      (tld4-dispatch (reg gpr rb) 1)))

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
          (c0 (shade-tex-grad 0 h ,(tex-code 'shade-dim dim) ,flags tx ty tz dx0 dx1 dx2 dy0 dy1 dy2))
          (c1 (shade-tex-grad 1 h ,(tex-code 'shade-dim dim) ,flags tx ty tz dx0 dx1 dx2 dy0 dy1 dy2))
          (c2 (shade-tex-grad 2 h ,(tex-code 'shade-dim dim) ,flags tx ty tz dx0 dx1 dx2 dy0 dy1 dy2))
          (c3 (shade-tex-grad 3 h ,(tex-code 'shade-dim dim) ,flags tx ty tz dx0 dx1 dx2 dy0 dy1 dy2)))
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
  `(if ,bound-p (reg th ,off) (reg gpr (bit-field ,off 3 8))))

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
  (case dim
    (3 (let ((h (surf-handle (= bound 1) offset)) (tx (reg gpr ra)) (ty (reg gpr (tex-reg ra 1))))
         (declare (type (unsigned-byte 32) h tx ty))
         (cond ((= raw 1) (if (/= mask 4) (raise :not-described) (set-reg gpr rd (shade-surf-load 0 h 3 1 tx ty 0))))
               (t (let* ((c0 (shade-surf-load 0 h 3 0 tx ty 0)) (c1 (shade-surf-load 1 h 3 0 tx ty 0))
                         (c2 (shade-surf-load 2 h 3 0 tx ty 0)) (c3 (shade-surf-load 3 h 3 0 tx ty 0)))
                    (declare (type (unsigned-byte 32) c0 c1 c2 c3))
                    (tex-mask-write c0 c1 c2 c3))))))
    ((1 4 5)
     (if (and (= raw 1) (/= mask 4))
         (raise :not-described)
         (surf-coords (tx ty tz)
           (let ((h (surf-handle (= bound 1) offset)))
             (declare (type (unsigned-byte 32) h))
             (if (= raw 1)
                 (set-reg gpr rd (shade-surf-load 0 h dim 1 tx ty tz))
                 (let* ((c0 (shade-surf-load 0 h dim 0 tx ty tz)) (c1 (shade-surf-load 1 h dim 0 tx ty tz))
                        (c2 (shade-surf-load 2 h dim 0 tx ty tz)) (c3 (shade-surf-load 3 h dim 0 tx ty tz)))
                   (declare (type (unsigned-byte 32) c0 c1 c2 c3))
                   (tex-mask-write c0 c1 c2 c3)))))))
    (t (raise :not-described))))

(defsm53 sust (:doc "SUST: store to a bound or bindless surface (HYPOTHESIS)")
  (if (or (= raw 1) (not (or (= dim 1) (= dim 3) (= dim 4) (= dim 5))))
      (raise :not-described)
      (surf-coords (tx ty tz)
        (let ((h (surf-handle (= bound 1) offset))
              (c0 (if (logbitp 0 mask) (reg gpr rd) 0))
              (c1 (if (logbitp 1 mask) (reg gpr (tex-reg rd (logand mask 1))) 0))
              (c2 (if (logbitp 2 mask) (reg gpr (tex-reg rd (logcount (logand mask 3)))) 0))
              (c3 (if (logbitp 3 mask) (reg gpr (tex-reg rd (logcount (logand mask 7)))) 0)))
          (declare (type (unsigned-byte 32) h c0 c1 c2 c3))
          (shade-surf-store h dim mask tx ty tz c0 c1 c2 c3)))))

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
