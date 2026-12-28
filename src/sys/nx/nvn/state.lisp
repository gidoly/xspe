;;;; state.lisp - NVN state objects and command buffer state binds, writing Maxwell 3D methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c, nvn_obj.h and
;;;; src/dev/gpu/nvgpu/draw.lisp ([SCARLETNX], [OPENGPUDOC] clb197.h).
;;;;
;;;; State objects are packed in place in guest memory within the SDK sizes
;;;; (NVNblendState 8B, NVNcolorState 4B, NVNchannelMaskState 4B,
;;;; NVNdepthStencilState 8B, NVNpolygonState 4B, NVNmultisampleState 24B,
;;;; NVNvertexAttribState 4B, NVNvertexStreamState 8B). Each Bind* / Set* call
;;;; writes the corresponding Maxwell 3D class methods directly into the command
;;;; buffer.

(in-package :sys.nx.nvn)

;;; ---- NVN -> Maxwell 3D enum conversions --------------------------------------------------------------------

(defmacro def-nvn-mx-enum (name param doc reg field default &rest pairs)
  "Define an NVN -> Maxwell 3D enum lookup function via (mxv :3d REG FIELD VAL)."
  `(defun ,name (,param)
     ,@(when doc (list doc))
     (declare (type (unsigned-byte 32) ,param))
     (case ,param
       ,@(mapcar (lambda (p) `(,(first p) (mxv :3d ,reg ,field ,(second p)))) pairs)
       (otherwise (mxv :3d ,reg ,field ,default)))))

(defmacro def-nvn-bit-setters (bits &rest specs)
  "Define single-field bit-packing setters for a BITS-bit (32 or 64) NVN state word.
   Each spec is (FN PARAM WIDTH POS &optional :bool)."
  (let ((rd (if (= bits 64) 'nr64 'nr32))
        (wr (if (= bits 64) 'nw64 'nw32)))
    `(progn
       ,@(mapcar (lambda (spec)
                   (let* ((fn (first spec))
                          (param (second spec))
                          (width (third spec))
                          (pos (fourth spec))
                          (val (if (eq (fifth spec) :bool)
                                   `(if (/= ,param 0) 1 0)
                                   `(logand ,param ,(- (ash 1 width) 1)))))
                     `(defun ,fn (s ,param)
                        (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) ,param))
                        (,wr s (dpb ,val (byte ,width ,pos) (,rd s)))
                        nil)))
                 specs))))

(defmacro def-nvn-stencil-face-cmds (&rest specs)
  "Define front/back stencil command emitters: (FN VAL-PARAM FRONT-REG BACK-REG)."
  `(progn
     ,@(mapcar (lambda (spec)
                 (let ((fn (first spec)) (vp (second spec)) (freg (third spec)) (breg (fourth spec)))
                   `(defun ,fn (cb face ,vp)
                      (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) face ,vp))
                      (when (/= (logand face +nvn-face-front+) 0)
                        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d ,freg) (logand ,vp #xFF)))
                      (when (/= (logand face +nvn-face-back+) 0)
                        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d ,breg) (logand ,vp #xFF)))
                      nil)))
               specs)))

(def-nvn-mx-enum nvn-mx-compare func
  "NVN compare func (1=NEVER..8=ALWAYS) -> Maxwell OGL compare func"
  set-depth-func v ogl-always
  (1 ogl-never) (2 ogl-less) (3 ogl-equal) (4 ogl-lequal)
  (5 ogl-greater) (6 ogl-notequal) (7 ogl-gequal) (8 ogl-always))

(def-nvn-mx-enum nvn-mx-stencil-op op
  "NVNstencilOp (1=KEEP..8=DECR_WRAP) -> Maxwell OGL stencil op"
  set-stencil-op-fail v ogl-keep
  (1 ogl-keep) (2 ogl-zero) (3 ogl-replace) (4 ogl-incrsat)
  (5 ogl-decrsat) (6 ogl-invert) (7 ogl-incr) (8 ogl-decr))

(def-nvn-mx-enum nvn-mx-blend-func f
  "NVNblendFunc -> Maxwell OGL blend factor"
  set-blend-color-source-coeff v ogl-one
  (#x01 ogl-zero) (#x02 ogl-one)
  (#x03 ogl-src-color) (#x04 ogl-one-minus-src-color)
  (#x05 ogl-src-alpha) (#x06 ogl-one-minus-src-alpha)
  (#x07 ogl-dst-alpha) (#x08 ogl-one-minus-dst-alpha)
  (#x09 ogl-dst-color) (#x0A ogl-one-minus-dst-color)
  (#x0B ogl-src-alpha-saturate)
  (#x10 ogl-src1color) (#x11 ogl-invsrc1color)
  (#x12 ogl-src1alpha) (#x13 ogl-invsrc1alpha)
  (#x61 ogl-constant-color) (#x62 ogl-one-minus-constant-color)
  (#x63 ogl-constant-alpha) (#x64 ogl-one-minus-constant-alpha))

(def-nvn-mx-enum nvn-mx-blend-eq eq
  "NVNblendEquation (1=ADD..5=MAX) -> Maxwell OGL blend op"
  set-blend-color-op v ogl-func-add
  (1 ogl-func-add) (2 ogl-func-subtract) (3 ogl-func-reverse-subtract) (4 ogl-min) (5 ogl-max))

(def-nvn-mx-enum nvn-mx-poly-mode mode nil
  set-front-polygon-mode v fill
  (0 point) (1 line))

(def-nvn-mx-enum nvn-mx-samples n nil
  set-anti-alias samples mode-1x1
  (2 mode-2x1) (4 mode-2x2) (8 mode-4x2) (16 mode-4x4))

(defun nvn-mx-vattr-size (bits comps)
  "component-bit-widths encoding for NVN R/RG/RGB/RGBA/RGBX vertex attributes"
  (declare (type (unsigned-byte 32) bits comps))
  (case bits
    (0 (case comps (1 #x1D) (2 #x18) (3 #x13) (otherwise #x0A)))
    (1 (case comps (1 #x1B) (2 #x0F) (3 #x05) (otherwise #x03)))
    (otherwise (case comps (1 #x12) (2 #x04) (3 #x02) (otherwise #x01)))))

(defun nvn-mx-vattr-kind (i)
  "numerical-type encoding (1=snorm, 2=unorm, 3=sint, 4=uint, 7=float) for the 12 formats per component count"
  (declare (type (unsigned-byte 32) i))
  (case i
    ((0 5) 2)
    ((1 6) 1)
    ((2 7 10) 4)
    ((3 8 11) 3)
    (otherwise 7)))

(defun nvn-mx-vattr-width (i)
  "byte-width step (0=8b, 1=16b, 2=32b) for the 12 formats per component count"
  (declare (type (unsigned-byte 32) i))
  (cond ((< i 4) 0)
        ((< i 9) 1)
        (t 2)))

(defun nvn-mx-vattr-fmt (fmt)
  "NVNformat -> packed (component-bit-widths << 21 | numerical-type << 27 | swap << 30) for SET_VERTEX_ATTRIBUTE_A,
   or 0 for a format no vertex attribute takes"
  (declare (type (unsigned-byte 32) fmt))
  (cond ((and (>= fmt #x01) (<= fmt #x30))
         (let* ((d (- fmt #x01))
                (i (mod d 12))
                (comps (+ (floor d 12) 1)))
           (declare (type (unsigned-byte 32) d i comps))
           (logior (ash (nvn-mx-vattr-size (nvn-mx-vattr-width i) comps) 21)
                   (ash (nvn-mx-vattr-kind i) 27))))
        ((and (>= fmt #x51) (<= fmt #x68)) ; R8_UI2F..RGBA32_I2F: 6 scaled formats per component count
         (let* ((d (- fmt #x51))
                (i (mod d 6))
                (comps (+ (floor d 6) 1))
                (kind (if (oddp i) 6 5))
                (bits (ash i -1)))
           (declare (type (unsigned-byte 32) d i comps kind bits))
           (logior (ash (nvn-mx-vattr-size bits comps) 21)
                   (ash kind 27))))
        ((and (>= fmt #x6D) (<= fmt #x78)) ; RGBX8..RGBX32I
         (let ((i (- fmt #x6D)))
           (declare (type (unsigned-byte 32) i))
           (logior (ash (nvn-mx-vattr-size (nvn-mx-vattr-width i) 4) 21)
                   (ash (nvn-mx-vattr-kind i) 27))))
        (t
         (case fmt
           (#x3D (logior (ash #x30 21) (ash 2 27))) ; RGB10A2
           (#x69 (logior (ash #x30 21) (ash 1 27))) ; RGB10A2SN
           (#x3E (logior (ash #x30 21) (ash 4 27))) ; RGB10A2UI
           (#x6A (logior (ash #x30 21) (ash 3 27))) ; RGB10A2I
           (#x6B (logior (ash #x30 21) (ash 5 27))) ; RGB10A2_UI2F
           (#x6C (logior (ash #x30 21) (ash 6 27))) ; RGB10A2_I2F
           (#x3F (logior (ash #x31 21) (ash 7 27))) ; R11G11B10F
           (#x38 (logior (ash #x0A 21) (ash 2 27))) ; RGBA8_SRGB
           (#x9A (logior (ash #x0A 21) (ash 2 27) (ash 1 30))) ; BGRA8 (swap R and B)
           (otherwise 0)))))

(defun nvn-mx-cb-group (stage)
  "NVNshaderStage (0=V 1=F 2=G 3=TC 4=TE) -> Maxwell 3D BIND_GROUP_CONSTANT_BUFFER group (0=V 1=TC 2=TE 3=G 4=F)"
  (declare (type (unsigned-byte 32) stage))
  (case stage
    (0 0)
    (1 4)
    (2 3)
    (3 1)
    (4 2)
    (otherwise 5)))

;;; ---- NVNblendState (u64) -----------------------------------------------------------------------------------

(defun nvn-blend-state-set-defaults (s)
  (declare (type (unsigned-byte 64) s))
  ;; target 0, src=ONE(2), dst=ZERO(1), srcA=ONE(2), dstA=ZERO(1), eqRGB=ADD(1), eqA=ADD(1); the advanced
  ;; mode's premultiplied source and normalized destination, as the driver sets them (stateext.lisp)
  (let ((w 0))
    (declare (type (unsigned-byte 64) w))
    (setq w (dpb 2 (byte 7 3) w)
          w (dpb 1 (byte 7 10) w)
          w (dpb 2 (byte 7 17) w)
          w (dpb 1 (byte 7 24) w)
          w (dpb 1 (byte 3 31) w)
          w (dpb 1 (byte 3 34) w)
          w (dpb 1 (byte 1 +blend-adv-pms+) w)
          w (dpb 1 (byte 1 +blend-adv-npm+) w))
    (nw64 s w))
  nil)

(def-nvn-bit-setters 64
  (nvn-blend-state-set-blend-target target 3 0))

(defun nvn-blend-state-set-blend-func (s src-rgb dst-rgb src-a dst-a)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) src-rgb dst-rgb src-a dst-a))
  (let ((w (nr64 s)))
    (declare (type (unsigned-byte 64) w))
    (setq w (dpb (logand src-rgb #x7F) (byte 7 3) w)
          w (dpb (logand dst-rgb #x7F) (byte 7 10) w)
          w (dpb (logand src-a #x7F) (byte 7 17) w)
          w (dpb (logand dst-a #x7F) (byte 7 24) w))
    (nw64 s w))
  nil)

(defun nvn-blend-state-set-blend-equation (s eq-rgb eq-a)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) eq-rgb eq-a))
  (let ((w (nr64 s)))
    (declare (type (unsigned-byte 64) w))
    (setq w (dpb (logand eq-rgb 7) (byte 3 31) w)
          w (dpb (logand eq-a 7) (byte 3 34) w))
    (nw64 s w))
  nil)

(defun nvn-cmd-bind-blend-state (cb blend)
  (declare (type (unsigned-byte 64) cb blend))
  (let* ((w (nr64 blend))
         (tgt (ldb (byte 3 0) w))
         (sr (nvn-mx-blend-func (ldb (byte 7 3) w)))
         (dr (nvn-mx-blend-func (ldb (byte 7 10) w)))
         (sa (nvn-mx-blend-func (ldb (byte 7 17) w)))
         (da (nvn-mx-blend-func (ldb (byte 7 24) w)))
         (er (nvn-mx-blend-eq (ldb (byte 3 31) w)))
         (ea (nvn-mx-blend-eq (ldb (byte 3 34) w)))
         (adv (ldb (byte 6 +blend-adv+) w)))
    (declare (type (unsigned-byte 64) w) (type (unsigned-byte 32) tgt sr dr sa da er ea adv))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-iterated-blend) (if (/= adv 0) 3 0))
    (when (/= adv 0)
      (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-iterated-blend-pass) adv))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-blend-state-per-target) 1)
    (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-blend-per-target-separate-for-alpha tgt) 7)
    (nvn-emit-word cb 1)
    (nvn-emit-word cb er)
    (nvn-emit-word cb sr)
    (nvn-emit-word cb dr)
    (nvn-emit-word cb ea)
    (nvn-emit-word cb sa)
    (nvn-emit-word cb da))
  nil)

;;; ---- NVNcolorState (u32) -----------------------------------------------------------------------------------

(defun nvn-color-state-set-defaults (s)
  (declare (type (unsigned-byte 64) s))
  ;; blend_en=0, logic_op=COPY(3), alpha_func=ALWAYS(8)
  (nw32 s (logior (ash 3 8) (ash 8 12)))
  nil)

(defun nvn-color-state-set-blend-enable (s index enable)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) index enable))
  (when (< index 8)
    (let ((w (nr32 s)))
      (declare (type (unsigned-byte 32) w))
      (nw32 s (if (/= enable 0) (logior w (ash 1 index)) (logand w (lognot (ash 1 index)))))))
  nil)

(def-nvn-bit-setters 32
  (nvn-color-state-set-logic-op   op   4 8)
  (nvn-color-state-set-alpha-test func 4 12))

(defun nvn-cmd-bind-color-state (cb color)
  (declare (type (unsigned-byte 64) cb color))
  (let* ((w (nr32 color))
         (en (ldb (byte 8 0) w))
         (lop (ldb (byte 4 8) w))
         (af (ldb (byte 4 12) w)))
    (declare (type (unsigned-byte 32) w en lop af))
    (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-blend 0) 8)
    (dotimes (i 8) (nvn-emit-word cb (if (logbitp i en) 1 0)))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-logic-op) (if (= lop 3) 0 1))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-logic-op-func) (+ #x1500 lop))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-alpha-test) (if (= af 8) 0 1))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-alpha-func) (nvn-mx-compare af)))
  nil)

;;; ---- NVNchannelMaskState (u32, 4 bits per target) ----------------------------------------------------------

(defun nvn-channel-mask-state-set-defaults (s)
  (declare (type (unsigned-byte 64) s))
  (nw32 s #xFFFFFFFF)
  nil)

(defun nvn-channel-mask-state-set-channel-mask (s index r g b a)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) index r g b a))
  (when (< index 8)
    (let ((m (logior (if (/= r 0) 1 0) (if (/= g 0) 2 0) (if (/= b 0) 4 0) (if (/= a 0) 8 0))))
      (declare (type (unsigned-byte 32) m))
      (nw32 s (dpb m (byte 4 (* 4 index)) (nr32 s)))))
  nil)

(defun nvn-cmd-bind-channel-mask-state (cb mask)
  (declare (type (unsigned-byte 64) cb mask))
  (let ((w (nr32 mask)))
    (declare (type (unsigned-byte 32) w))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-single-ct-write-control) 0)
    (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-ct-write 0) 8)
    (dotimes (i 8)
      (let ((m (ldb (byte 4 (* 4 i)) w)))
        (declare (type (unsigned-byte 32) m))
        (nvn-emit-word cb (logior (if (logbitp 0 m) #x0001 0)
                                  (if (logbitp 1 m) #x0010 0)
                                  (if (logbitp 2 m) #x0100 0)
                                  (if (logbitp 3 m) #x1000 0))))))
  nil)

;;; ---- NVNdepthStencilState (u64) ----------------------------------------------------------------------------

(defun nvn-depth-stencil-state-set-defaults (s)
  (declare (type (unsigned-byte 64) s))
  ;; test=0, write=1, func=LESS(2), stencil=0, sfuncF/B=ALWAYS(8), ops=KEEP(1)
  (let ((w 0))
    (declare (type (unsigned-byte 64) w))
    (setq w (dpb 1 (byte 1 1) w)
          w (dpb 2 (byte 4 2) w)
          w (dpb 8 (byte 4 7) w)
          w (dpb 8 (byte 4 11) w)
          w (dpb 1 (byte 4 15) w)
          w (dpb 1 (byte 4 19) w)
          w (dpb 1 (byte 4 23) w)
          w (dpb 1 (byte 4 27) w)
          w (dpb 1 (byte 4 31) w)
          w (dpb 1 (byte 4 35) w))
    (nw64 s w))
  nil)

(def-nvn-bit-setters 64
  (nvn-depth-stencil-state-set-depth-test-enable   en   1 0 :bool)
  (nvn-depth-stencil-state-set-depth-write-enable  en   1 1 :bool)
  (nvn-depth-stencil-state-set-depth-func          func 4 2)
  (nvn-depth-stencil-state-set-stencil-test-enable en   1 6 :bool))

(defun nvn-depth-stencil-state-set-stencil-func (s face func)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) face func))
  (let ((w (nr64 s)) (f (logand func #xF)))
    (declare (type (unsigned-byte 64) w) (type (unsigned-byte 32) f))
    (when (/= (logand face +nvn-face-front+) 0) (setq w (dpb f (byte 4 7) w)))
    (when (/= (logand face +nvn-face-back+) 0) (setq w (dpb f (byte 4 11) w)))
    (nw64 s w))
  nil)

(defun nvn-depth-stencil-state-set-stencil-op (s face fail zfail zpass)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) face fail zfail zpass))
  (let ((w (nr64 s)))
    (declare (type (unsigned-byte 64) w))
    (when (/= (logand face +nvn-face-front+) 0)
      (setq w (dpb (logand fail #xF) (byte 4 15) w)
            w (dpb (logand zfail #xF) (byte 4 19) w)
            w (dpb (logand zpass #xF) (byte 4 23) w)))
    (when (/= (logand face +nvn-face-back+) 0)
      (setq w (dpb (logand fail #xF) (byte 4 27) w)
            w (dpb (logand zfail #xF) (byte 4 31) w)
            w (dpb (logand zpass #xF) (byte 4 35) w)))
    (nw64 s w))
  nil)

(defun nvn-cmd-bind-depth-stencil-state (cb ds)
  (declare (type (unsigned-byte 64) cb ds))
  (let ((w (nr64 ds)))
    (declare (type (unsigned-byte 64) w))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-depth-test) (ldb (byte 1 0) w))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-depth-write) (ldb (byte 1 1) w))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-depth-func) (nvn-mx-compare (ldb (byte 4 2) w)))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-stencil-test) (ldb (byte 1 6) w))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-two-sided-stencil-test) 1)
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-stencil-func) (nvn-mx-compare (ldb (byte 4 7) w)))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-stencil-op-fail) (nvn-mx-stencil-op (ldb (byte 4 15) w)))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-stencil-op-zfail) (nvn-mx-stencil-op (ldb (byte 4 19) w)))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-stencil-op-zpass) (nvn-mx-stencil-op (ldb (byte 4 23) w)))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-back-stencil-func) (nvn-mx-compare (ldb (byte 4 11) w)))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-back-stencil-op-fail) (nvn-mx-stencil-op (ldb (byte 4 27) w)))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-back-stencil-op-zfail) (nvn-mx-stencil-op (ldb (byte 4 31) w)))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-back-stencil-op-zpass) (nvn-mx-stencil-op (ldb (byte 4 35) w))))
  nil)

;;; ---- NVNpolygonState (u32) ---------------------------------------------------------------------------------

(defun nvn-polygon-state-set-defaults (s)
  (declare (type (unsigned-byte 64) s))
  ;; cull=NONE(0), front=CCW(1), mode=FILL(2), offset=0
  (nw32 s (logior (ash +nvn-front-ccw+ 2) (ash +nvn-poly-fill+ 3)))
  nil)

(def-nvn-bit-setters 32
  (nvn-polygon-state-set-cull-face              face    2 0)
  (nvn-polygon-state-set-front-face             face    1 2)
  (nvn-polygon-state-set-polygon-mode           mode    2 3)
  (nvn-polygon-state-set-polygon-offset-enables enables 3 5))

(defun nvn-cmd-bind-polygon-state (cb poly)
  (declare (type (unsigned-byte 64) cb poly))
  (let* ((w (nr32 poly))
         (cull (ldb (byte 2 0) w))
         (front (ldb (byte 1 2) w))
         (mode (nvn-mx-poly-mode (ldb (byte 2 3) w)))
         (off (ldb (byte 3 5) w)))
    (declare (type (unsigned-byte 32) w cull front mode off))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d ogl-set-cull) (if (= cull +nvn-face-none+) 0 1))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d ogl-set-cull-face)
                (case cull
                  (1 (mxv :3d ogl-set-cull-face v front))
                  (3 (mxv :3d ogl-set-cull-face v front-and-back))
                  (otherwise (mxv :3d ogl-set-cull-face v back))))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d ogl-set-front-face)
                (if (= front +nvn-front-cw+)
                    (mxv :3d ogl-set-front-face v cw)
                    (mxv :3d ogl-set-front-face v ccw)))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-front-polygon-mode) mode)
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-back-polygon-mode) mode)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-poly-offset-point) (if (logbitp 0 off) 1 0))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-poly-offset-line) (if (logbitp 1 off) 1 0))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-poly-offset-fill) (if (logbitp 2 off) 1 0)))
  nil)

;;; ---- NVNmultisampleState (24 bytes) ------------------------------------------------------------------------

(defun nvn-multisample-state-set-defaults (s)
  (declare (type (unsigned-byte 64) s))
  (nvn-zero s 24)
  (nw8 s 1)    ; enable = 1
  (nw8 (+ s 1) 1) ; samples = 1
  (nw8 (+ s +ms-flags+) +nvn-ms-a2c-dither+)
  (dotimes (i 16) (nw8 (+ s +ms-locations+ i) #x88)) ; each sample at the pixel's center
  nil)

(defun nvn-multisample-state-set-multisample-enable (s en)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) en))
  (nw8 s (if (/= en 0) 1 0))
  nil)

(defun nvn-multisample-state-set-samples (s samples)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) samples))
  (nw8 (+ s 1) (wrap 8 samples))
  nil)

(defun nvn-multisample-state-set-alpha-to-coverage-enable (s en)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) en))
  (nw8 (+ s 2) (if (/= en 0) 1 0))
  nil)

(def-nvn-mx-enum nvn-mx-raster-samples n
  "raster samples (2, 4, 8, 16) -> SET_ANTI_ALIAS_RASTER's layout"
  set-anti-alias-raster samples mode-1x1
  (2 mode-2x1-d3d) (4 mode-2x2) (8 mode-4x2-d3d) (16 mode-4x4))

(defun nvn-bind-multisample-extras (cb ms samples)
  "the multisample state's other fields (stateext.lisp) as the registers that ScarletNX's Maxwell path reads
   (maxwell/draw_state.c, mx_draw_multisample): the raster samples and their coverage modulation, coverage to
   color, the alpha to coverage dither, and the sample locations of a 2x2 quad (4 words, a byte for each sample,
   0 for the standard ones). Locations that are not a grid are the same in each pixel"
  (declare (type (unsigned-byte 64) cb ms) (type (unsigned-byte 32) samples))
  (let* ((raster (nr8 (+ ms +ms-raster+)))
         (flags (nr8 (+ ms +ms-flags+)))
         (n (max 1 samples raster)))
    (declare (type (unsigned-byte 32) raster flags n))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-tir) (if (= raster 0) 0 1))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-tir-control)
                  (if (= (logand flags +nvn-ms-cov-trunc+) 0) 0 2))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-anti-alias-raster) (nvn-mx-raster-samples raster))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-tir-modulation) (logand (nr8 (+ ms +ms-coverage-mod+)) 3))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-coverage-to-color)
                  (if (= (logand flags +nvn-ms-cov-to-color+) 0)
                      0
                      (logior 1 (ash (logand (nr8 (+ ms +ms-cov-out+)) 7) 4))))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-alpha-to-coverage-dither-control)
                  (if (= (logand flags +nvn-ms-a2c-dither+) 0) 0 1))
    (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-anti-alias-sample-positions 0) 4)
    (dotimes (k 4)
      (let ((word 0))
        (declare (type (unsigned-byte 32) word))
        (when (/= (logand flags +nvn-ms-locations+) 0)
          (dotimes (b 4)
            (let ((j (+ (* 4 k) b)))
              (declare (type (unsigned-byte 32) j))
              (setq word (logior word (ash (nr8 (+ ms +ms-locations+
                                                    (if (= (logand flags +nvn-ms-grid+) 0) (mod j n) j)))
                                           (* 8 b)))))))
        (nvn-emit-word cb word))))
  nil)

(defun nvn-cmd-bind-multisample-state (cb ms)
  (declare (type (unsigned-byte 64) cb ms))
  (let ((en (nr8 ms))
        (samples (nr8 (+ ms 1)))
        (a2c (nr8 (+ ms 2))))
    (declare (type (unsigned-byte 32) en samples a2c))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-anti-alias-enable) (if (/= en 0) 1 0))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-anti-alias) (if (= en 0) 0 (nvn-mx-samples samples)))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-anti-alias-alpha-control) (if (/= a2c 0) 1 0))
    (nvn-bind-multisample-extras cb ms samples))
  nil)

;;; ---- NVNvertexAttribState & NVNvertexStreamState -----------------------------------------------------------

(defun nvn-vertex-attrib-state-set-defaults (s)
  (declare (type (unsigned-byte 64) s))
  (nw32 s 0)
  nil)

(defun nvn-vertex-attrib-state-set-format (s fmt offset)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) fmt offset))
  (let ((w (nr32 s)))
    (declare (type (unsigned-byte 32) w))
    (setq w (dpb (logand fmt #xFF) (byte 8 0) w)
          w (dpb (logand offset #x7FFFF) (byte 19 8) w))
    (nw32 s w))
  nil)

(def-nvn-bit-setters 32
  (nvn-vertex-attrib-state-set-stream-index stream 5 27))

(defun nvn-cmd-bind-vertex-attrib-state (cb num-attribs attribs)
  (declare (type (unsigned-byte 64) cb attribs) (type (unsigned-byte 32) num-attribs))
  (let ((n (if (and (/= attribs 0) (< num-attribs #x80000000)) (min 32 num-attribs) 0)))
    (declare (type (unsigned-byte 32) n))
    (when (> n 0)
      (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-vertex-attribute-a 0) n)
      (dotimes (i n)
        (let* ((w (nr32 (+ attribs (* 4 i))))
               (fmt (ldb (byte 8 0) w))
               (off (ldb (byte 14 8) w))
               (stream (ldb (byte 5 27) w))
               (mxfmt (nvn-mx-vattr-fmt fmt)))
          (declare (type (unsigned-byte 32) w fmt off stream mxfmt))
          (if (= mxfmt 0)
              (nvn-emit-word cb (mxw :3d set-vertex-attribute-a (source inactive)))
              (nvn-emit-word cb (logior stream (ash off 7) mxfmt)))))))
  nil)

(defun nvn-vertex-stream-state-set-defaults (s)
  (declare (type (unsigned-byte 64) s))
  (nw32 s 0)
  (nw32 (+ s 4) 0)
  nil)

(defun nvn-vertex-stream-state-set-stride (s stride)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) stride))
  (nw32 s stride)
  nil)

(defun nvn-vertex-stream-state-set-divisor (s divisor)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) divisor))
  (nw32 (+ s 4) divisor)
  nil)

(defun nvn-cmd-bind-vertex-stream-state (cb num-streams streams)
  (declare (type (unsigned-byte 64) cb streams) (type (unsigned-byte 32) num-streams))
  (let ((n (if (and (/= streams 0) (< num-streams #x80000000)) (min 16 num-streams) 0)))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n)
      (let ((stride (nr32 (+ streams (* 8 i))))
            (divisor (nr32 (+ streams (* 8 i) 4))))
        (declare (type (unsigned-byte 32) stride divisor))
        (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-vertex-stream-a-format i)
                    (logior (logand stride #xFFF) (ash 1 12)))
        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-vertex-stream-instance-a i)
                      (if (> divisor 0) 1 0))
        (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-vertex-stream-a-frequency i) divisor))))
  nil)

;;; ---- Vertex & Uniform Buffer Binds -------------------------------------------------------------------------

(defun nvn-cmd-bind-vertex-buffer (cb index buffer size)
  (declare (type (unsigned-byte 64) cb buffer size) (type (unsigned-byte 32) index))
  (when (< index 16)
    (with-nvn-emit-batch (cb 6)
      (put-addr +nvn-sub-3d+ (mxr :3d set-vertex-stream-a-location-a index) buffer)
      (mx-model-case
       (:ga10f (put-addr +nvn-sub-3d+ (mxr :3d set-vertex-stream-size-a index) size))
       (t (let ((limit (if (> size 0) (+ buffer size -1) 0)))
            (declare (type (unsigned-byte 64) limit))
            (put-addr +nvn-sub-3d+ (mxr :3d set-vertex-stream-limit-a-a index) limit))))))
  nil)

(defun nvn-cmd-bind-uniform-buffer (cb stage index buffer size)
  "bind NVN uniform buffer slot INDEX of STAGE to Maxwell constant buffer slot (3 + INDEX)"
  (declare (type (unsigned-byte 64) cb buffer size) (type (unsigned-byte 32) stage index))
  (if (= stage +nvn-stage-compute+)
      (when (< index +nvn-comp-ubo-slots+)
        (strongly (machine)
          (nvn-comp-ubo-set cb index buffer size)))
      (let ((grp (nvn-mx-cb-group stage))
            (slot (+ 3 index)))
        (declare (type (unsigned-byte 32) grp slot))
        (when (and (< grp 5) (< slot 18))
          (if (> size 0)
              (let ((aligned (logand (+ (wrap 32 size) 255) (lognot 255))))
                (declare (type (unsigned-byte 32) aligned))
                (with-nvn-emit-batch (cb 5)
                  (put-inc +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 3)
                  (put aligned)
                  (put (ldb (byte 8 32) buffer))
                  (put (ldb (byte 32 0) buffer))
                  (put-imm +nvn-sub-3d+ (mxr :3d bind-group-constant-buffer grp)
                           (logior 1 (ash slot 4)))))
              (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d bind-group-constant-buffer grp)
                            (ash slot 4))))))
  nil)

;;; ---- Dynamic State & Render Targets ------------------------------------------------------------------------

(defun nvn-cb-origin-upper-left-p (cb)
  "non-NIL when CB's device uses UPPER_LEFT window origin"
  (declare (type (unsigned-byte 64) cb))
  (let ((dev (nr64 (+ cb +cb-device+))))
    (declare (type (unsigned-byte 64) dev))
    (and (/= dev 0) (= (nr32 (+ dev +dev-origin+)) +nvn-origin-upper-left+))))

(defun nvn-cb-depth-zero-p (cb)
  "non-NIL when CB's device uses ZERO_TO_ONE depth mode"
  (declare (type (unsigned-byte 64) cb))
  (let ((dev (nr64 (+ cb +cb-device+))))
    (declare (type (unsigned-byte 64) dev))
    (and (/= dev 0) (= (nr32 (+ dev +dev-depth-mode+)) +nvn-depth-zero+))))

(defun nvn-cb-emit-z-clip (cb)
  "emit Maxwell 3D viewport Z-clip range matching CB's device depth mode"
  (declare (type (unsigned-byte 64) cb))
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-viewport-z-clip)
              (if (nvn-cb-depth-zero-p cb)
                  (mxv :3d set-viewport-z-clip range zero-to-positive-w)
                  (mxv :3d set-viewport-z-clip range negative-w-to-positive-w)))
  nil)

(defun nvn-cmd-set-viewport (cb x y w h)
  "set viewport 0 from integer pixel bounds X Y W H"
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) x y w h))
  (let* ((upper-left (nvn-cb-origin-upper-left-p cb))
         (xb (f32-bits (float x 1.0)))
         (yb (f32-bits (float y 1.0)))
         (wb (f32-bits (float w 1.0)))
         (hb (f32-bits (float h 1.0)))
         (slot (nvn-rec-prepare cb))
         (vidx (ash slot 4)))
    (declare (type (unsigned-byte 32) xb yb wb hb slot vidx))
    (nvn-rec-sync-origin slot upper-left)
    (let ((vmask (aref *nvn-rec-vp-valid* slot))
          (valid (aref *nvn-rec-valid* slot)))
      (declare (type (unsigned-byte 16) vmask) (type (unsigned-byte 32) valid))
      (when (and (/= (logand valid 4) 0)
                 (/= (logand vmask 1) 0)
                 (= (aref *nvn-rec-vp-x* vidx) xb)
                 (= (aref *nvn-rec-vp-y* vidx) yb)
                 (= (aref *nvn-rec-vp-w* vidx) wb)
                 (= (aref *nvn-rec-vp-h* vidx) hb))
        (return-from nvn-cmd-set-viewport nil))
      (let* ((need-en (= (logand valid 4) 0))
             (sx (* 0.5 (float w 1.0)))
             (half-h (* 0.5 (float h 1.0)))
             (sy (if upper-left (- half-h) half-h))
             (tx (+ (float x 1.0) sx))
             (ty (+ (float y 1.0) half-h))
             (cx (min #xFFFF (max 0 x)))
             (cy (min #xFFFF (max 0 y)))
             (cw (min (- #xFFFF cx) (max 0 w)))
             (ch (min (- #xFFFF cy) (max 0 h))))
        (declare (type single-float sx half-h sy tx ty)
                 (type (unsigned-byte 32) cx cy cw ch))
        (when (with-nvn-emit-batch (cb 11)
                (when need-en
                  (put-imm +nvn-sub-3d+ (mxr :3d set-viewport-scale-offset) 1))
                (put-2 +nvn-sub-3d+ (mxr :3d set-viewport-scale-x 0) (f32-bits sx) (f32-bits sy))
                (put-2 +nvn-sub-3d+ (mxr :3d set-viewport-offset-x 0) (f32-bits tx) (f32-bits ty))
                (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-horizontal 0)
                       (logior cx (ash cw 16)))
                (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-vertical 0)
                       (logior cy (ash ch 16))))
          (setf (aref *nvn-rec-vp-x* vidx) xb
                (aref *nvn-rec-vp-y* vidx) yb
                (aref *nvn-rec-vp-w* vidx) wb
                (aref *nvn-rec-vp-h* vidx) hb
                (aref *nvn-rec-vp-valid* slot) (logior vmask 1)
                (aref *nvn-rec-valid* slot) (logior valid 4))))))
  nil)

(defun nvn-cmd-set-depth-range (cb near-bits far-bits)
  "set viewport 0 depth range from IEEE single-float bit patterns NEAR-BITS and FAR-BITS"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) near-bits far-bits))
  (let* ((from0 (nvn-cb-depth-zero-p cb))
         (slot (nvn-rec-prepare cb)))
    (declare (type (unsigned-byte 32) slot))
    (nvn-rec-sync-depth-mode slot from0)
    (let* ((valid (aref *nvn-rec-valid* slot))
           (need-z (= (logand valid 8) 0))
           (n (bits-f32 near-bits))
           (f (bits-f32 far-bits))
           (sz (if from0 (- f n) (* 0.5 (- f n))))
           (tz (if from0 n (* 0.5 (+ f n)))))
      (declare (type (unsigned-byte 32) valid) (type single-float n f sz tz))
      (when (with-nvn-emit-batch (cb 9)
              (when need-z
                (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-z-clip)
                       (if from0
                           (mxv :3d set-viewport-z-clip range zero-to-positive-w)
                           (mxv :3d set-viewport-z-clip range negative-w-to-positive-w))))
              (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-scale-z 0) (f32-bits sz))
              (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-offset-z 0) (f32-bits tz))
              (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-min-z 0) (f32-bits (if (< n f) n f)))
              (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-max-z 0) (f32-bits (if (> n f) n f))))
        (when need-z
          (setf (aref *nvn-rec-valid* slot) (logior valid 8))))))
  nil)

(defun nvn-cmd-set-scissor (cb x y w h)
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) x y w h))
  (let* ((xe (+ (the (signed-byte 64) x) w))
         (ye (+ (the (signed-byte 64) y) h))
         (x0 (min #xFFFF (max 0 x))) (y0 (min #xFFFF (max 0 y)))
         (x1 (min #xFFFF (max 0 xe))) (y1 (min #xFFFF (max 0 ye)))
         (sh (logior x0 (ash x1 16)))
         (sv (logior y0 (ash y1 16)))
         (slot (nvn-rec-prepare cb))
         (sidx (ash slot 4))
         (smask (aref *nvn-rec-sc-valid* slot)))
    (declare (type (signed-byte 64) xe ye) (type (unsigned-byte 32) x0 y0 x1 y1 sh sv slot sidx)
             (type (unsigned-byte 16) smask))
    (unless (and (/= (logand smask 1) 0)
                 (= (aref *nvn-rec-sc-h* sidx) sh)
                 (= (aref *nvn-rec-sc-v* sidx) sv))
      (when (with-nvn-emit-batch (cb 5)
              (put-imm +nvn-sub-3d+ (mxr :3d set-scissor-enable 0) 1)
              (put-1 +nvn-sub-3d+ (mxr :3d set-scissor-horizontal 0) sh)
              (put-1 +nvn-sub-3d+ (mxr :3d set-scissor-vertical 0) sv))
        (setf (aref *nvn-rec-sc-h* sidx) sh
              (aref *nvn-rec-sc-v* sidx) sv
              (aref *nvn-rec-sc-valid* slot) (logior smask 1)))))
  nil)

(defun nvn-cmd-set-blend-color (cb color-addr)
  (declare (type (unsigned-byte 64) cb color-addr))
  (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-blend-const-red) 4)
  (dotimes (i 4) (nvn-emit-word cb (nr32 (+ color-addr (* 4 i)))))
  nil)

(def-nvn-stencil-face-cmds
  (nvn-cmd-set-stencil-value-mask mask set-stencil-func-mask set-back-stencil-func-mask)
  (nvn-cmd-set-stencil-mask       mask set-stencil-mask      set-back-stencil-mask)
  (nvn-cmd-set-stencil-ref        ref  set-stencil-func-ref  set-back-stencil-func-ref))

(defun nvn-cmd-set-line-width (cb width-bits)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) width-bits))
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-aliased-line-width-float) width-bits)
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-line-width-float) width-bits)
  nil)

(defun nvn-cmd-set-point-size (cb size-bits)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) size-bits))
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-point-size) size-bits)
  nil)

(defun nvn-cmd-set-alpha-ref (cb ref-bits)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) ref-bits))
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-alpha-ref) ref-bits)
  nil)

(defun nvn-cmd-set-polygon-offset-clamp (cb factor-bits units-bits clamp-bits)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) factor-bits units-bits clamp-bits))
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-slope-scale-depth-bias) factor-bits)
  ;; Maxwell 3D's depth bias units register is scaled by 2 relative to NVN's PolygonOffsetClamp units
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-depth-bias) (f32-bits (* 2.0 (bits-f32 units-bits))))
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-depth-bias-clamp) clamp-bits)
  nil)

(defun nvn-cmd-set-primitive-restart (cb enable index)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) enable index))
  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-da-primitive-restart) (if (/= enable 0) 1 0))
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-da-primitive-restart-index) index)
  nil)

(defun nvn-cmd-set-rasterizer-discard (cb discard)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) discard))
  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-raster-enable) (if (/= discard 0) 0 1))
  nil)

(defun nvn-rt-view-plane (tex view depth-p)
  "resolve a colour or depth render target TEX through optional NVNtextureView VIEW into Maxwell 3D target fields:
   (values gva width-reg lw lh layers fmt mem)"
  (declare (type (unsigned-byte 64) tex view))
  (let* ((w (max 1 (nr32 (+ tex +tex-width+))))
         (h (max 1 (nr32 (+ tex +tex-height+))))
         (d (max 1 (nr32 (+ tex +tex-depth+))))
         (target (nr32 (+ tex +tex-target+)))
         (raw-fmt (nr32 (+ tex +tex-format+)))
         (flags (nr32 (+ tex +tex-flags+)))
         (stride (nr32 (+ tex +tex-stride+)))
         (bits (nr8 (+ tex +tex-bits+)))
         (vs (if (= view 0) 0 (nr8 view)))
         (level (if (logbitp 0 vs) (nr8 (+ view 2)) 0))
         (eff-fmt (if (logbitp 2 vs) (nr16 (+ view 4)) raw-fmt))
         (fmt0 (if depth-p (nvn-fmt-zeta eff-fmt) (nvn-fmt-color eff-fmt)))
         (linear-p (= (nvn-tex-linear-p flags) 1))
         ;; A view of an uncompressed format whose texel matches the bytes of a compressed texture's block
         ;; (e.g. writing a BC texture through an integer view), OR a compressed texture bound directly as a
         ;; colour render target (each texel is one 8B RG32UI or 16B RGBA32UI block): size the target in blocks.
         (raw-bwh (nvn-tex-block-wh raw-fmt))
         (rbw (ldb (byte 8 0) raw-bwh))
         (rbh (ldb (byte 8 8) raw-bwh))
         (raw-bpb (nvn-tex-block-bytes raw-fmt))
         (direct-block-p (and (not depth-p) (= fmt0 0) (= eff-fmt raw-fmt)
                              (or (> rbw 1) (> rbh 1))
                              (or (= raw-bpb 8) (= raw-bpb 16))))
         (fmt (if direct-block-p (if (= raw-bpb 16) #xC2 #xCD) fmt0))
         (block-view-p (or direct-block-p
                           (and (/= eff-fmt raw-fmt)
                                (or (> rbw 1) (> rbh 1))
                                (= raw-bpb (nvn-tex-block-bytes eff-fmt)))))
         (bw (if block-view-p rbw 1))
         (bh (if block-view-p rbh 1))
         (lw (max 1 (floor (+ (max 1 (ash w (- level))) bw -1) bw)))
         (lh (if (or (= target +nvn-tex-target-1d+) (= target +nvn-tex-target-1d-array+))
                 1
                 (max 1 (floor (+ (max 1 (ash h (- level))) bh -1) bh))))
         (bh-h (max 1 (floor (+ h bh -1) bh)))
         (array-p (or (= target +nvn-tex-target-1d-array+) (= target +nvn-tex-target-2d-array+)
                      (= target 6) (= target +nvn-tex-target-cube+) (= target +nvn-tex-target-cube-array+)))
         (is-3d (= target +nvn-tex-target-3d+))
         (sliced-p (or array-p is-3d))
         (orig-layers (cond ((= target +nvn-tex-target-1d-array+) h)
                            ((= target +nvn-tex-target-cube+) 6)
                            (is-3d (max 1 (ash d (- level))))
                            (array-p d)
                            (t 1)))
         (min-layer (if (and sliced-p (logbitp 1 vs)) (nr16 (+ view 6)) 0))
         (vlayers (if (and sliced-p (logbitp 1 vs)) (nr16 (+ view 8)) 0))
         (layers (cond ((not sliced-p) orig-layers)
                       ((/= vlayers 0) (min vlayers (max 1 (- orig-layers min-layer))))
                       (t (max 1 (- orig-layers min-layer)))))
         (gva (multiple-value-bind (sx sy)
                  (nvn-tex-sample-xy target (max 1 (nr32 (+ tex +tex-samples+))))
                (declare (type (unsigned-byte 32) sx sy))
                (let ((mw (* w sx))
                      (mh (* (if (or (= target +nvn-tex-target-1d+) (= target +nvn-tex-target-1d-array+)) 1 h) sy)))
                  (declare (type (unsigned-byte 32) mw mh))
                  (+ (nr64 (+ tex +tex-gpu+))
                     (if is-3d
                         (nvn-tex-3d-slice-offset raw-fmt flags stride bits mw mh d level min-layer)
                         (+ (nvn-tex-level-offset raw-fmt flags bits mw mh level)
                            (if (> min-layer 0)
                                (* min-layer (nvn-tex-layer-size raw-fmt flags stride bits mw mh
                                                                 (max 1 (min 15 (nr32 (+ tex +tex-levels+))))))
                                0)))))))
         (mem (if linear-p
                  (ash 1 12)
                  (if is-3d
                      (let ((td (nvn-tex-level-bd flags d (max 1 (ash d (- level))))))
                        (declare (type (unsigned-byte 32) td))
                        (logior (ash td 8) (ash 1 16)))
                      (multiple-value-bind (sx sy)
                          (nvn-tex-sample-xy target (max 1 (nr32 (+ tex +tex-samples+))))
                        (declare (type (unsigned-byte 32) sx sy) (ignore sx))
                        (ash (nvn-tex-level-bh bits (* bh-h sy) (* lh sy)) 4)))))
         (width-reg (if linear-p (if (> stride 0) stride (* lw (if direct-block-p raw-bpb (nvn-fmt-bpp eff-fmt)))) lw)))
    (declare (type (unsigned-byte 8) vs)
             (type (unsigned-byte 32) w h d target raw-fmt flags stride bits level eff-fmt fmt0 raw-bpb fmt raw-bwh rbw rbh bw bh lw lh bh-h
                   orig-layers min-layer vlayers layers mem width-reg)
             (type (unsigned-byte 64) gva))
    (values gva width-reg lw lh layers fmt mem)))

(defun nvn-cmd-set-render-targets (cb num-colors colors color-views depth-stencil ds-view)
  "bind colour targets COLORS[0..num-colors-1] and optional DEPTH-STENCIL, writing Maxwell 3D target & clip methods"
  (declare (type (unsigned-byte 64) cb colors color-views depth-stencil ds-view)
           (type (unsigned-byte 32) num-colors))
  (let ((n (if (and (/= colors 0) (< num-colors #x80000000)) (min 8 num-colors) 0))
        (ct-sel 0)
        (clip-w 0)
        (clip-h 0))
    (declare (type (unsigned-byte 32) n ct-sel clip-w clip-h))
    (setq ct-sel n)
    (dotimes (i n)
      (setq ct-sel (logior ct-sel (ash i (+ 4 (* 3 i)))))
      (let ((tex (nr64 (+ colors (* 8 i))))
            (view (if (= color-views 0) 0 (nr64 (+ color-views (* 8 i))))))
        (declare (type (unsigned-byte 64) tex view))
        (if (= tex 0)
            (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-color-target-format i) 0)
            (multiple-value-bind (gva width-reg lw lh d fmt mem) (nvn-rt-view-plane tex view nil)
              (declare (type (unsigned-byte 32) width-reg lw lh d fmt mem)
                       (type (unsigned-byte 64) gva))
              (when (= clip-w 0) (setq clip-w lw clip-h lh))
              (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-color-target-a i) 7)
              (nvn-emit-word cb (ldb (byte 8 32) gva))
              (nvn-emit-word cb (ldb (byte 32 0) gva))
              (nvn-emit-word cb width-reg)
              (nvn-emit-word cb lh)
              (nvn-emit-word cb fmt)
              (nvn-emit-word cb mem)
              (nvn-emit-word cb d)))))
    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-ct-select) ct-sel)
    (if (= depth-stencil 0)
        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-zt-select) 0)
        (multiple-value-bind (gva width-reg lw lh d fmt mem) (nvn-rt-view-plane depth-stencil ds-view t)
          (declare (type (unsigned-byte 32) width-reg lw lh d fmt mem)
                   (type (unsigned-byte 64) gva) (ignore width-reg))
          (when (= clip-w 0) (setq clip-w lw clip-h lh))
          (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-zt-a) 4)
          (nvn-emit-word cb (ldb (byte 8 32) gva))
          (nvn-emit-word cb (ldb (byte 32 0) gva))
          (nvn-emit-word cb fmt)
          (nvn-emit-word cb mem)
          (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-zt-size-a) 3)
          (nvn-emit-word cb lw)
          (nvn-emit-word cb lh)
          (nvn-emit-word cb d)
          (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-zt-select) 1)))
    (when (> clip-w 0)
      (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-surface-clip-horizontal) (ash (logand clip-w #xFFFF) 16))
      (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-surface-clip-vertical) (ash (logand clip-h #xFFFF) 16))))
  nil)
