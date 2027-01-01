;;;; envgx.lisp - envshade's GX mode: TEV vertex/fragment shaders via core:grv (src/core/gfx/gxtev.lisp) + grvspv, and EFB copy shaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4389): EFB copy shader (PRESENT-GX-COPY-SHADER) still in SPIR-V; TEV stages lowered from core:grv.
;;;;
;;;; GX's texture environment (TEV-STAGE, TEV-SWAP, TEV-ALPHA in
;;;; src/core/gfx/gfx.lisp; src/isa/gx/derive.lisp writes them) is built as a
;;;; host-neutral core:grv graph in src/core/gfx/gxtev.lisp and lowered to
;;;; SPIR-V through src/isel/grvspv.lisp:
;;;;
;;;;   vertex inputs   location 0 the clip position, 1 colour 0, 2 colour 1
;;;;                   (each channel 0..1), 3-10 texture coordinates 0-7
;;;;                   (s t q), each a vec4; the vertex shader passes
;;;;                   locations 1-10 to outputs 0-9
;;;;   textures        set 0, binding u: texture map u's combined image
;;;;                   sampler (u 0-7), sampled at (s / q, t / q), row 0 of
;;;;                   the image the texture's row 0
;;;;   data block      set 1, binding 1 (cbank 1), 32-bit words (ISA.GX:GX-DRAW-WORD):
;;;;                   0-15 the registers PREV, C0-C2 as r g b a (11 bits
;;;;                   signed in the low bits), 16-19 the constants K0-K3
;;;;                   (#xAABBGGRR), 20 the alpha test's references (ref0
;;;;                   bits 0-7, ref1 8-15), then eight f32 words per stage
;;;;                   from 21 through the last indirect stage.

(in-package :present)

(declaim (type u32 *es-f32* *es-v4* *es-u32* *es-i32* *es-bool* *es-glsl* *es-data* *es-p-u32*
               *es-zero* *es-one* *es-half*))
(defparameter *es-f32* 0)
(defparameter *es-v4* 0)
(defparameter *es-u32* 0)
(defparameter *es-i32* 0)
(defparameter *es-bool* 0)
(defparameter *es-glsl* 0)
(defparameter *es-data* 0)
(defparameter *es-p-u32* 0)
(defparameter *es-zero* 0)
(defparameter *es-one* 0)
(defparameter *es-half* 0)

(defmacro es-m () '*present-spv*)

(defun es-fconst (x)
  (declare (type u32 x))
  (isa.spirv:spv-op (es-m) OpConstant *es-f32* :new x))

(defun es-add (vec a b)
  (declare (type u1 vec) (type u32 a b) (ignore vec))
  (isa.spirv:spv-op (es-m) OpFAdd *es-f32* :new a b))

(defun es-mul (vec a b)
  (declare (type u1 vec) (type u32 a b) (ignore vec))
  (isa.spirv:spv-op (es-m) OpFMul *es-f32* :new a b))

(defun es-word (index)
  (declare (type u32 index))
  (let ((m (es-m)))
    (isa.spirv:spv-op m OpLoad *es-u32* :new
                      (isa.spirv:spv-op m OpAccessChain *es-p-u32* :new *es-data*
                                        (isa.spirv:spv-op m OpConstant *es-i32* :new 0) index))))

(defun es-word-at (k)
  (declare (type u32 k))
  (es-word (isa.spirv:spv-op (es-m) OpConstant *es-u32* :new k)))

(defun es-chan (v k)
  (declare (type u32 v) (type (unsigned-byte 2) k))
  (isa.spirv:spv-op (es-m) OpCompositeExtract *es-f32* :new v k))

(defun es-glsl1 (inst ty a)
  (declare (type u32 inst ty a))
  (isa.spirv:spv-op (es-m) OpExtInst ty :new *es-glsl* inst a))

(defun es-floor (x)
  (declare (type u32 x))
  (es-glsl1 (isa.spirv::glsl-inst Floor) *es-f32* x))

(defun es-header (m)
  "capability, memory model, the GLSL import and the common types for EFB copy shaders"
  (declare (type isa.spirv::spv-module m))
  (present-spv-clear m)
  (isa.spirv:spv-op m OpCapability 'Shader)
  (setq *es-glsl* (isa.spirv:spv-op m OpExtInstImport :new "GLSL.std.450"))
  (isa.spirv:spv-op m OpMemoryModel 'Logical 'GLSL450)
  (setq *es-f32* (isa.spirv:spv-op m OpTypeFloat :new 32)
        *es-u32* (isa.spirv:spv-op m OpTypeInt :new 32 0)
        *es-i32* (isa.spirv:spv-op m OpTypeInt :new 32 1)
        *es-bool* (isa.spirv:spv-op m OpTypeBool :new)
        *es-v4* (isa.spirv:spv-op m OpTypeVector :new *es-f32* 4))
  nil)

(defun gi (k)
  "an i32 constant of the integer K"
  (declare (type (signed-byte 32) k))
  (isa.spirv:spv-op (es-m) OpConstant *es-i32* :new (ldb (byte 32 0) k)))

(defmacro gop (op a b) `(isa.spirv:spv-op (es-m) ,op *es-i32* :new ,a ,b))
(defun g+ (a b) (declare (type u32 a b)) (gop OpIAdd a b))
(defun g- (a b) (declare (type u32 a b)) (gop OpISub a b))
(defun g* (a b) (declare (type u32 a b)) (gop OpIMul a b))
(defun g& (a b) (declare (type u32 a b)) (gop OpBitwiseAnd a b))
(defun g<< (a n) (declare (type u32 a) (type u8 n)) (if (= n 0) a (gop OpShiftLeftLogical a (gi n))))
(defun g>> (a n) (declare (type u32 a) (type u8 n)) (if (= n 0) a (gop OpShiftRightArithmetic a (gi n))))
(defun gclamp (v lo hi)
  (declare (type u32 v) (type (signed-byte 32) lo hi))
  (isa.spirv:spv-op (es-m) OpExtInst *es-i32* :new *es-glsl* (isa.spirv::glsl-inst SClamp) v (gi lo) (gi hi)))
(defun gselect (c a b) (declare (type u32 c a b)) (isa.spirv:spv-op (es-m) OpSelect *es-i32* :new c a b))
(defmacro gbool (op a b) `(isa.spirv:spv-op (es-m) ,op *es-bool* :new ,a ,b))

(defun gx-f->i8 (f)
  "a channel in 0..1 (an f32 id) as an integer 0-255, times 255 rounded to the nearest"
  (declare (type u32 f))
  (let ((m (es-m)))
    (gclamp (isa.spirv:spv-op m OpConvertFToS *es-i32* :new
                              (es-glsl1 (isa.spirv::glsl-inst Floor) *es-f32*
                                        (es-add 0 (es-mul 0 f (es-fconst #x437F0000)) *es-half*)))
            0 255)))

(defun gx-word-i (k)
  "data word K as an i32"
  (declare (type u32 k))
  (isa.spirv:spv-op (es-m) OpBitcast *es-i32* :new (es-word-at k)))

(defun present-gx-key (g)
  "the hash of what GX's fragment shader of state G is written from, the mode first"
  (declare (type gfx g))
  (gx-tev-key g))

;;; ---- the EFB's copies ----------------------------------------------------------------------------
;;; A copy GX's host keeps on the GPU (src/isel/gxvk.lisp) is a draw over the copy's texels, one
;;; fragment each (its texel from FragCoord), with src/isa/gx/copy.lisp's arithmetic in integers:
;;; each pixel the copy reads fetched from the EFB's colour image (set 0, binding 0, no filtering;
;;; outside the EFB its nearest edge pixel), its alpha 255 unless the pixel format is RGBA6_Z24;
;;; the vertical filter over the line above, its own and the one below, weighed by data words 4-6
;;; in 64ths, the copy's first line (word 2) and last (word 3) reading their own line for the one
;;; outside when the copy clamps there; a halving copy the mean of the four pixels a texel halves;
;;; the copy's origin in the EFB words 0 and 1. Location 0 takes the filtered colour, from which
;;; the host writes the copy back to memory as copy.lisp would have; location 1 what a texture of
;;; the copy's own format samples there (the format's encoding, then tex.lisp's decoding), or for
;;; a display copy the colour the VI shows (ISA.GX:XFB-RGB of the pixel's Y' and its pair's Cb and
;;; Cr). Its mode (PRESENT-GX-COPY-KEY): the format bits 0-3, the intensity formats 4, halving 5,
;;; a display copy 6, clamping the top 7 and the bottom 8, the EFB's alpha 9.

(declaim (type u32 *gxc-img* *gxc-iv2* *gxc-top* *gxc-bottom* *gxc-w0* *gxc-w1* *gxc-w2*)
         (type (simple-array u32 (4)) *gxc-pa* *gxc-p* *gxc-pb* *gxc-c* *gxc-c0* *gxc-c1* *gxc-s*))
(defparameter *gxc-img* 0)
(defparameter *gxc-iv2* 0)
(defparameter *gxc-top* 0)
(defparameter *gxc-bottom* 0)
(defparameter *gxc-w0* 0)
(defparameter *gxc-w1* 0)
(defparameter *gxc-w2* 0)
(defparameter *gxc-pa* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *gxc-p* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *gxc-pb* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *gxc-c* (make-array 4 :element-type 'u32 :initial-element 0))     ; the filtered colour
(defparameter *gxc-c0* (make-array 4 :element-type 'u32 :initial-element 0))    ; a display copy's pair
(defparameter *gxc-c1* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *gxc-s* (make-array 4 :element-type 'u32 :initial-element 0))     ; what location 1 takes

(defun present-gx-copy-key (mode)
  "the hash a copy shader of MODE (the header's bits) is cached by"
  (declare (type u32 mode))
  (present-mix (present-mix #xCBF29CE484222325 #x47584350) mode))   ; "GXCP"

(defun gor (a b) (declare (type u32 a b)) (gop OpBitwiseOr a b))
(defun gmin (a b)
  (declare (type u32 a b))
  (isa.spirv:spv-op (es-m) OpExtInst *es-i32* :new *es-glsl* (isa.spirv::glsl-inst SMin) a b))

(defun gxc-fetch (x y out alpha)
  "the EFB's pixel (X, Y), i32 ids taken to its nearest edge, as channels 0-255 into OUT; its alpha 255
   unless ALPHA"
  (declare (type u32 x y) (type (simple-array u32 (4)) out) (type (unsigned-byte 1) alpha))
  (let* ((m (es-m))
         (coord (isa.spirv:spv-op m OpCompositeConstruct *gxc-iv2* :new (gclamp x 0 639) (gclamp y 0 527)))
         (v (isa.spirv:spv-op m OpImageFetch *es-v4* :new *gxc-img* coord 'Lod (gi 0))))
    (declare (type u32 coord v))
    (dotimes (i 3) (setf (aref out i) (gx-f->i8 (es-chan v i))))
    (setf (aref out 3) (if (= alpha 1) (gx-f->i8 (es-chan v 3)) (gi 255))))
  nil)

(defun gxc-filtered (sx sy mode out)
  "pixel (SX, SY) of the EFB through the vertical filter (copy.lisp's FILTERED) into OUT"
  (declare (type u32 sx sy mode) (type (simple-array u32 (4)) out))
  (let* ((m (es-m)) (alpha (ldb (byte 1 9) mode))
         (first (gbool OpIEqual sy (gi 0)))
         (same-above (if (logbitp 7 mode)
                         (isa.spirv:spv-op m OpLogicalOr *es-bool* :new first (gbool OpIEqual sy *gxc-top*))
                         first))
         (ya (gselect same-above sy (g- sy (gi 1))))
         (yb (if (logbitp 8 mode) (gselect (gbool OpIEqual sy *gxc-bottom*) sy (g+ sy (gi 1))) (g+ sy (gi 1)))))
    (declare (type u32 first same-above ya yb) (type (unsigned-byte 1) alpha))
    (gxc-fetch sx ya *gxc-pa* alpha)
    (gxc-fetch sx sy *gxc-p* alpha)
    (gxc-fetch sx yb *gxc-pb* alpha)
    (dotimes (i 4)
      (setf (aref out i)
            (gmin (g>> (g+ (g+ (g* *gxc-w0* (aref *gxc-pa* i)) (g* *gxc-w1* (aref *gxc-p* i))) (g* *gxc-w2* (aref *gxc-pb* i)))
                       6)
                  (gi 255)))))
  nil)

(defun gxc-luma (c)
  "Y' of the channels C (copy.lisp's LUMA), clamped"
  (declare (type (simple-array u32 (4)) c))
  (gclamp (g+ (g>> (g+ (g+ (g+ (g* (gi 66) (aref c 0)) (g* (gi 129) (aref c 1))) (g* (gi 25) (aref c 2))) (gi 128)) 8)
              (gi 16))
          0 255))

(defun gxc-chroma (c kr kg kb)
  "a chroma of the channels C: ((KR r + KG g + KB b + 128) >> 8) + 128 (copy.lisp's CHROMA-B, CHROMA-R)"
  (declare (type (simple-array u32 (4)) c) (type (signed-byte 32) kr kg kb))
  (g+ (g>> (g+ (g+ (g+ (g* (gi kr) (aref c 0)) (g* (gi kg) (aref c 1))) (g* (gi kb) (aref c 2))) (gi 128)) 8) (gi 128)))

(defun gx5 (v) (declare (type u32 v)) (gor (g<< v 3) (g>> v 2)))
(defun gx6 (v) (declare (type u32 v)) (gor (g<< v 2) (g>> v 4)))
(defun gx3 (v) (declare (type u32 v)) (gor (gor (g<< v 5) (g<< v 2)) (g>> v 1)))
(defun gx17 (v) (declare (type u32 v)) (g* v (gi 17)))

(defun gxc-set (r g b a)
  (declare (type u32 r g b a))
  (setf (aref *gxc-s* 0) r (aref *gxc-s* 1) g (aref *gxc-s* 2) b (aref *gxc-s* 3) a)
  nil)

(defun gxc-sampled (mode)
  "what a texture of the copy's own format samples for the filtered colour *GXC-C*, into *GXC-S*: the
   intensity formats from Y', the others from the channels (copy.lisp's COPY-TEXEL, tex.lisp's TEX-TEXEL)"
  (declare (type u32 mode))
  (let* ((c *gxc-c*) (fmt (ldb (byte 4 0) mode))
         (r (aref c 0)) (gg (aref c 1)) (b (aref c 2)) (a (aref c 3)))
    (declare (type u32 r gg b a) (type (unsigned-byte 4) fmt))
    (if (logbitp 4 mode)
        (let ((y (gxc-luma c)))
          (declare (type u32 y))
          (case fmt
            (0 (let ((i (gx17 (g>> y 4)))) (gxc-set i i i i)))
            (1 (gxc-set y y y y))
            (2 (let ((i (gx17 (g>> y 4)))) (gxc-set i i i (gx17 (g>> a 4)))))
            (t (gxc-set y y y a))))
        (case fmt
          (0 (let ((i (gx17 (g>> r 4)))) (gxc-set i i i i)))
          ((1 8) (gxc-set r r r r))
          (2 (let ((i (gx17 (g>> r 4)))) (gxc-set i i i (gx17 (g>> a 4)))))
          (3 (gxc-set r r r a))
          (4 (gxc-set (gx5 (g>> r 3)) (gx6 (g>> gg 2)) (gx5 (g>> b 3)) (gi 255)))
          (5 (let ((opaque (gbool OpIEqual a (gi 255))))
               (gxc-set (gselect opaque (gx5 (g>> r 3)) (gx17 (g>> r 4)))
                        (gselect opaque (gx5 (g>> gg 3)) (gx17 (g>> gg 4)))
                        (gselect opaque (gx5 (g>> b 3)) (gx17 (g>> b 4)))
                        (gselect opaque (gi 255) (gx3 (g>> a 5))))))
          (6 (gxc-set r gg b a))
          (7 (gxc-set a a a a))
          (9 (gxc-set gg gg gg gg))
          (t (gxc-set b b b b)))))
  nil)

(defun gxc-shown (odd)
  "the colour the VI shows for this pixel of a display copy (ODD a bool id: the pair's second), its pair
   *GXC-C0* and *GXC-C1*, into *GXC-S* (ISA.GX:XFB-RGB)"
  (declare (type u32 odd))
  (let* ((y0 (gxc-luma *gxc-c0*)) (y1 (gxc-luma *gxc-c1*)) (yy (g- (gselect odd y1 y0) (gi 16)))
         (cb (g- (gclamp (g>> (g+ (gxc-chroma *gxc-c0* -38 -74 112) (gxc-chroma *gxc-c1* -38 -74 112)) 1) 0 255) (gi 128)))
         (cr (g- (gclamp (g>> (g+ (gxc-chroma *gxc-c0* 112 -94 -18) (gxc-chroma *gxc-c1* 112 -94 -18)) 1) 0 255) (gi 128)))
         (c (g* (gi 298) yy)))
    (declare (type u32 y0 y1 yy cb cr c))
    (gxc-set (gclamp (g>> (g+ (g+ c (g* (gi 409) cr)) (gi 128)) 8) 0 255)
             (gclamp (g>> (g+ (g- (g- c (g* (gi 100) cb)) (g* (gi 208) cr)) (gi 128)) 8) 0 255)
             (gclamp (g>> (g+ (g+ c (g* (gi 516) cb)) (gi 128)) 8) 0 255)
             (gi 255)))
  nil)

(defun gxc-store (var ids)
  "the channels IDS (0-255) into the output VAR as a vec4 of 255ths"
  (declare (type u32 var) (type (simple-array u32 (4)) ids))
  (let* ((m (es-m)) (scale (es-fconst (f32-bits (/ 1.0 255.0))))
         (v (isa.spirv:spv-op m OpCompositeConstruct *es-v4* :new
                              (es-mul 0 (isa.spirv:spv-op m OpConvertSToF *es-f32* :new (aref ids 0)) scale)
                              (es-mul 0 (isa.spirv:spv-op m OpConvertSToF *es-f32* :new (aref ids 1)) scale)
                              (es-mul 0 (isa.spirv:spv-op m OpConvertSToF *es-f32* :new (aref ids 2)) scale)
                              (es-mul 0 (isa.spirv:spv-op m OpConvertSToF *es-f32* :new (aref ids 3)) scale))))
    (declare (type u32 scale v))
    (isa.spirv:spv-op m OpStore var v))
  nil)

(defun present-gx-copy-shader (m mode)
  "the fragment shader of a copy of MODE (the section's header)"
  (declare (type isa.spirv::spv-module m) (type u32 mode))
  (es-header m)
  (let* ((main (isa.spirv::spv-id m))
         (void (isa.spirv:spv-op m OpTypeVoid :new))
         (fn (isa.spirv:spv-op m OpTypeFunction :new void))
         (in (isa.spirv:spv-op m OpTypePointer :new 'Input *es-v4*))
         (out (isa.spirv:spv-op m OpTypePointer :new 'Output *es-v4*))
         (image (isa.spirv:spv-op m OpTypeImage :new *es-f32* (isa.spirv::spv-enum Dim "2D") 0 0 0 1 'Unknown))
         (sampled (isa.spirv:spv-op m OpTypeSampledImage :new image))
         (psampled (isa.spirv:spv-op m OpTypePointer :new 'UniformConstant sampled))
         (rt (isa.spirv:spv-op m OpTypeRuntimeArray :new *es-u32*))
         (st (isa.spirv:spv-op m OpTypeStruct :new rt))
         (pst (isa.spirv:spv-op m OpTypePointer :new 'Uniform st))
         (frag (isa.spirv:spv-op-in m :types OpVariable in :new 'Input))
         (efb (isa.spirv:spv-op-in m :types OpVariable psampled :new 'UniformConstant))
         (o0 (isa.spirv:spv-op-in m :types OpVariable out :new 'Output))
         (o1 (isa.spirv:spv-op-in m :types OpVariable out :new 'Output)))
    (setq *gxc-iv2* (isa.spirv:spv-op m OpTypeVector :new *es-i32* 2))
    (setq *es-p-u32* (isa.spirv:spv-op m OpTypePointer :new 'Uniform *es-u32*)
          *es-data* (isa.spirv:spv-op-in m :types OpVariable pst :new 'Uniform))
    (setq *es-zero* (es-fconst 0) *es-one* (es-fconst #x3F800000) *es-half* (es-fconst #x3F000000))
    (isa.spirv:spv-op m OpEntryPoint 'Fragment main "main" frag o0 o1)
    (isa.spirv:spv-op m OpExecutionMode main 'OriginUpperLeft)
    (isa.spirv:spv-op m OpDecorate frag 'BuiltIn 'FragCoord)
    (isa.spirv:spv-op m OpDecorate efb 'DescriptorSet 0)
    (isa.spirv:spv-op m OpDecorate efb 'Binding 0)
    (isa.spirv:spv-op m OpDecorate o0 'Location 0)
    (isa.spirv:spv-op m OpDecorate o1 'Location 1)
    (isa.spirv:spv-op m OpDecorate rt 'ArrayStride 4)
    (isa.spirv:spv-op m OpMemberDecorate st 0 'Offset 0)
    (isa.spirv:spv-op m OpMemberDecorate st 0 'NonWritable)
    (isa.spirv:spv-op m OpDecorate st 'BufferBlock)
    (isa.spirv:spv-op m OpDecorate *es-data* 'DescriptorSet 1)
    (isa.spirv:spv-op m OpDecorate *es-data* 'Binding 2)
    (isa.spirv:spv-op m OpFunction void main 'None fn)
    (isa.spirv:spv-op m OpLabel :new)
    (let* ((fc (isa.spirv:spv-op m OpLoad *es-v4* :new frag))
           (tx (isa.spirv:spv-op m OpConvertFToS *es-i32* :new (es-floor (es-chan fc 0))))
           (ty (isa.spirv:spv-op m OpConvertFToS *es-i32* :new (es-floor (es-chan fc 1))))
           (x0 (gx-word-i 0)) (y0 (gx-word-i 1)))
      (declare (type u32 fc tx ty x0 y0))
      (setq *gxc-img* (isa.spirv:spv-op m OpImage image :new (isa.spirv:spv-op m OpLoad sampled :new efb))
            *gxc-top* (gx-word-i 2) *gxc-bottom* (gx-word-i 3)
            *gxc-w0* (gx-word-i 4) *gxc-w1* (gx-word-i 5) *gxc-w2* (gx-word-i 6))
      (cond ((logbitp 6 mode)
             ;; a display copy: the pixel's pair, its own of the two
             (let* ((px (g+ x0 (g& tx (gi -2)))) (sy (g+ y0 ty))
                    (odd (gbool OpIEqual (g& tx (gi 1)) (gi 1))))
               (declare (type u32 px sy odd))
               (gxc-filtered px sy mode *gxc-c0*)
               (gxc-filtered (g+ px (gi 1)) sy mode *gxc-c1*)
               (dotimes (i 4) (setf (aref *gxc-c* i) (gselect odd (aref *gxc-c1* i) (aref *gxc-c0* i))))
               (gxc-shown odd)))
            ((logbitp 5 mode)
             ;; halving: the mean of four filtered pixels
             (let ((bx (g+ x0 (g<< tx 1))) (by (g+ y0 (g<< ty 1))))
               (declare (type u32 bx by))
               (gxc-filtered bx by mode *gxc-c0*)
               (dotimes (i 4) (setf (aref *gxc-c* i) (aref *gxc-c0* i)))
               (gxc-filtered (g+ bx (gi 1)) by mode *gxc-c0*)
               (dotimes (i 4) (setf (aref *gxc-c* i) (g+ (aref *gxc-c* i) (aref *gxc-c0* i))))
               (gxc-filtered bx (g+ by (gi 1)) mode *gxc-c0*)
               (dotimes (i 4) (setf (aref *gxc-c* i) (g+ (aref *gxc-c* i) (aref *gxc-c0* i))))
               (gxc-filtered (g+ bx (gi 1)) (g+ by (gi 1)) mode *gxc-c0*)
               (dotimes (i 4) (setf (aref *gxc-c* i) (g>> (g+ (aref *gxc-c* i) (aref *gxc-c0* i)) 2)))
               (gxc-sampled mode)))
            (t (gxc-filtered (g+ x0 tx) (g+ y0 ty) mode *gxc-c*)
               (gxc-sampled mode)))
      (gxc-store o0 *gxc-c*)
      (gxc-store o1 *gxc-s*))
    (isa.spirv:spv-op m OpReturn)
    (isa.spirv:spv-op m OpFunctionEnd))
  nil)

(defun present-gx-finish (a device)
  "the module *PRESENT-SPV* holds -> its handle, 0 on failure"
  (declare (type vk-arena a) (type (unsigned-byte 64) device))
  (let ((m *present-spv*) (words *present-spv-words*))
    (let ((n (isa.spirv:spv-finish m words #x00010000)))
      (if (= n 0)
          0
          (let ((code (vk-alloc a "uint32_t" n)))
            (if (= (vka-overflow a) 1)
                0
                (progn
                  (dotimes (i n)
                    (vk-set a "uint32_t" (vk-elt "uint32_t" code i) (aref words i)))
                  (vk-emit-shader-module a device code (* 4 n)))))))))

(defun present-gx-copy-module (a device mode)
  "the fragment shader of a copy of MODE as a module -> its handle, 0 on failure"
  (declare (type vk-arena a) (type (unsigned-byte 64) device) (type u32 mode))
  (present-gx-copy-shader *present-spv* mode)
  (present-gx-finish a device))

(defun present-gx-module (a device g kind)
  "GX's vertex shader (KIND 0) or the fragment shader of state G (KIND 1) lowered from core:grv -> handle, or 0"
  (declare (type vk-arena a) (type (unsigned-byte 64) device) (type gfx g) (type u8 kind))
  (let ((n 0))
    (declare (type u32 n))
    (if (= kind 0)
        (when (= (gx-tev-vs-graph) 1)
          (gx-tev-vs-iface isel:*gs-iface*)
          (setq n (isel:grvspv-compile-iface (gfx-code shade-stage vertex))))
        (when (= (gx-tev-fp-graph g 1) 1)
          (gx-tev-fp-iface isel:*gs-iface* (gx-tev-fog-active-p g))
          (setq n (isel:grvspv-compile-iface (gfx-code shade-stage fragment)))))
    (if (= n 0)
        0
        (let ((code (vk-alloc a "uint32_t" n)))
          (if (= (vka-overflow a) 1)
              0
              (progn
                (dotimes (i n)
                  (vk-set a "uint32_t" (vk-elt "uint32_t" code i) (aref isel:*gs-words* i)))
                (vk-emit-shader-module a device code (* 4 n))))))))
