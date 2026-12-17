;;;; sampler.lisp - NVNsamplerBuilder, NVNsampler and the rest of NVNsamplerPool.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c and nvn_tic.c ([SCARLETNX]). nvn_tic.c's nvn_tsc_encode is
;;;; ported from deko3d (source/maxwell/tsc_generate.cpp), whose notice follows:
;;;;
;;;;   Copyright (C) 2018-2020 fincs
;;;;
;;;;   This software is provided 'as-is', without any express or implied
;;;;   warranty.  In no event will the authors be held liable for any
;;;;   damages arising from the use of this software.
;;;;
;;;;   Permission is granted to anyone to use this software for any
;;;;   purpose, including commercial applications, and to alter it and
;;;;   redistribute it freely, subject to the following restrictions:
;;;;
;;;;   1. The origin of this software must not be misrepresented; you
;;;;      must not claim that you wrote the original software. If you use
;;;;      this software in a product, an acknowledgment in the product
;;;;      documentation would be appreciated but is not required.
;;;;   2. Altered source versions must be plainly marked as such, and
;;;;      must not be misrepresented as being the original software.
;;;;   3. This notice may not be removed or altered from any source
;;;;      distribution.
;;;;
;;;; Altered: deko3d's C++ as ScarletNX's C, then as Lisp.
;;;;
;;;; The sampler state is ScarletNX's NvnSamplerPar, 44 bytes: the builder
;;;; is that state (SDK 5.4's builder has room for a device, the newer ones'
;;;; 0x30 bytes only for the state, so the builder keeps no device), and a
;;;; sampler is a magic word and the state. The floats are kept as their
;;;; IEEE bits, as the calls give and take them. RegisterSampler and
;;;; RegisterSamplerBuilder write the sampler's TSC entry (32 bytes) at its
;;;; ID in the pool's memory, where src/dev/gpu/nvgpu/tic.lisp reads it.

(in-package :sys.nx.nvn)

;; the state, from the builder's byte 0 and the sampler's byte 4
(defconstant +smp-min+ 0)        ; u8 each: min and mag filter, wrap s t r, compare mode and func, reduction
(defconstant +smp-mag+ 1)
(defconstant +smp-wrap+ 2)
(defconstant +smp-cmode+ 5)
(defconstant +smp-cfunc+ 6)
(defconstant +smp-reduction+ 7)
(defconstant +smp-lod-min+ 8)    ; f32 bits each: LOD clamp, bias, anisotropy, LOD snap, then the border's 4 words
(defconstant +smp-lod-max+ 12)
(defconstant +smp-bias+ 16)
(defconstant +smp-aniso+ 20)
(defconstant +smp-snap+ 24)
(defconstant +smp-border+ 28)
(defconstant +smp-bytes+ 44)
(defconstant +smp-state+ 4)      ; the state in NVNsampler, after its magic
(defconstant +nvn-magic-smp+ #x00504D53) ; 'SMP\0'

(defun nvn-smp-defaults (p)
  "the builder's defaults: linear filters, REPEAT, compare LESS (off), LODs 0 to 1000, anisotropy 1"
  (declare (type (unsigned-byte 64) p))
  (nvn-zero p +smp-bytes+)
  (nw8 (+ p +smp-min+) 1)
  (nw8 (+ p +smp-mag+) 1)
  (dotimes (i 3) (nw8 (+ p +smp-wrap+ i) 1))
  (nw8 (+ p +smp-cfunc+) 2)
  (nw32 (+ p +smp-lod-max+) (f32-bits 1000.0))
  (nw32 (+ p +smp-aniso+) (f32-bits 1.0))
  nil)

(defun nvn-smp-get2 (p at a b)
  "the two bytes of state P at AT, each as a 4-byte enum at A and B"
  (declare (type (unsigned-byte 64) p a b) (type (unsigned-byte 32) at))
  (nw32 a (nr8 (+ p at)))
  (nw32 b (nr8 (+ p at 1)))
  nil)

(defun nvn-smp-copy (from to n)
  "N bytes (a multiple of 4) from FROM to TO"
  (declare (type (unsigned-byte 64) from to) (type (unsigned-byte 32) n))
  (dotimes (i (ash n -2)) (nw32 (+ to (* 4 i)) (nr32 (+ from (* 4 i)))))
  nil)

(defun nvn-smp-same (a b)
  "1 when the states at A and B are the same sampler state: the bytes, and the floats as numbers (ScarletNX's
   nvnSamplerCompare)"
  (declare (type (unsigned-byte 64) a b))
  (if (and (= (nr64 a) (nr64 b))
           (let ((same t))
             (dotimes (i 5)
               (unless (= (bits-f32 (nr32 (+ a +smp-lod-min+ (* 4 i)))) (bits-f32 (nr32 (+ b +smp-lod-min+ (* 4 i)))))
                 (setq same nil)))
             same)
           (= (nr64 (+ a +smp-border+)) (nr64 (+ b +smp-border+)))
           (= (nr64 (+ a +smp-border+ 8)) (nr64 (+ b +smp-border+ 8))))
      1 0))

;;; ---- the sampler's TSC entry ------------------------------------------------------------------------------

(defun nvn-tsc-clamp (bits lo hi)
  "the float with IEEE bits BITS clamped to LO..HI (a NaN to LO)"
  (declare (type (unsigned-byte 32) bits) (type single-float lo hi))
  (let ((f (bits-f32 bits)))
    (declare (type single-float f))
    (cond ((> f hi) hi) ((>= f lo) f) (t lo))))

(defun nvn-tsc-srgb8 (bits)
  "sRGB's 8-bit encoding of the linear value with IEEE bits BITS (deko3d's, after rygorous)"
  (declare (type (unsigned-byte 32) bits))
  (let* ((f (bits-f32 bits))
         (s (cond ((not (> f 0.0)) 0.0)
                  ((<= f 0.0031308) (* 12.92 f))
                  ((< f 1.0) (- (* 1.055 (expt f (/ 1.0 2.4))) 0.055))
                  (t 1.0))))
    (declare (type single-float f s))
    (truncate (+ (* s 255.0) 0.5))))

(defun nvn-tsc-wrap (v)
  "NVN's wrap mode V (CLAMP, REPEAT, MIRROR_CLAMP, MIRROR_CLAMP_TO_EDGE, MIRROR_CLAMP_TO_BORDER, CLAMP_TO_BORDER,
   MIRRORED_REPEAT, CLAMP_TO_EDGE) as the hardware's"
  (declare (type (unsigned-byte 32) v))
  (case (logand v 7) (0 4) (1 0) (2 7) (3 5) (4 6) (5 3) (6 1) (otherwise 2)))

(defun nvn-tsc-write (p slot gpu-slot)
  "the 8 words of the TSC entry of sampler state P at SLOT/GPU-SLOT (ScarletNX's nvn_tsc_encode)"
  (declare (type (unsigned-byte 64) p slot gpu-slot))
  (let* ((m (let ((v (nr8 (+ p +smp-min+)))) (if (< v 6) v 0)))
         (lo (nvn-tsc-clamp (nr32 (+ p +smp-lod-min+)) 0.0 15.0))
         (hi (max lo (nvn-tsc-clamp (nr32 (+ p +smp-lod-max+)) 0.0 15.0)))
         (bias (logand (wrap 32 (truncate (* (nvn-tsc-clamp (nr32 (+ p +smp-bias+)) -15.0 15.0) 256.0))) #x1FFF))
         (a (- (truncate (+ (nvn-tsc-clamp (nr32 (+ p +smp-aniso+)) 1.0 16.0) 0.5)) 1))
         (cfunc (nr8 (+ p +smp-cfunc+)))
         (o0 (logior (nvn-tsc-wrap (nr8 (+ p +smp-wrap+))) (ash (nvn-tsc-wrap (nr8 (+ p +smp-wrap+ 1))) 3)
                     (ash (nvn-tsc-wrap (nr8 (+ p +smp-wrap+ 2))) 6)
                     (ash (if (= (nr8 (+ p +smp-cmode+)) 1) 1 0) 9)
                     (ash (logand (if (> cfunc 0) (- cfunc 1) 0) 7) 10)
                     (ash 1 13) (ash 1 14) (ash 1 17)
                     (ash (case (logand a 15) (0 0) ((1 2) 1) ((3 4) 2) ((5 6) 3) ((7 8) 4) ((9 10) 5) (15 7)
                            (otherwise 6))
                          20)))
         ;; NVN's min filters (NEAREST, LINEAR, then with MIPMAP_NEAREST and MIPMAP_LINEAR) as the hardware's min
         ;; filter (1 nearest, 2 linear) and mip filter (1 none, 2 nearest, 3 linear)
         (o1 (logior (if (= (nr8 (+ p +smp-mag+)) 1) 2 1) (ash (if (oddp m) 2 1) 4)
                     (ash (+ 1 (ash m -1)) 6) (ash 1 8) (ash 1 9)
                     (ash (logand (nr8 (+ p +smp-reduction+)) 3) 10) (ash bias 12)))
         (o2 (logior (logand (truncate (* lo 256.0)) #xFFF) (ash (logand (truncate (* hi 256.0)) #xFFF) 12)
                     (ash (nvn-tsc-srgb8 (nr32 (+ p +smp-border+))) 24)))
         (o3 (logior (ash (nvn-tsc-srgb8 (nr32 (+ p +smp-border+ 4))) 12)
                     (ash (nvn-tsc-srgb8 (nr32 (+ p +smp-border+ 8))) 20)))
         (o4 (nr32 (+ p +smp-border+)))
         (o5 (nr32 (+ p +smp-border+ 4)))
         (o6 (nr32 (+ p +smp-border+ 8)))
         (o7 (nr32 (+ p +smp-border+ 12))))
    (declare (type (unsigned-byte 32) m bias a cfunc o0 o1 o2 o3 o4 o5 o6 o7) (type single-float lo hi))
    (nvn-desc-write slot gpu-slot o0 o1 o2 o3 o4 o5 o6 o7))
  nil)

(defun nvn-sampler-pool-register (sp id p)
  "write the TSC entry of sampler state P at ID of sampler pool SP (nothing for an ID outside the pool)"
  (declare (type (unsigned-byte 64) sp p) (type (signed-byte 32) id))
  (multiple-value-bind (slot gpu-slot) (nvn-desc-addrs sp id)
    (declare (type (unsigned-byte 64) slot gpu-slot))
    (when (/= slot 0) (nvn-tsc-write p slot gpu-slot)))
  nil)

(defun nvn-sampler-pool-reserve (sp)
  "the driver's own samplers, which its nvnSamplerPoolInitialize writes into descriptors 0 and 1: linear filters
   without mipmaps, CLAMP_TO_EDGE, LODs 0 to 1000, no compare, anisotropy 1 and 2. Games sample with them by those
   IDs without registering them. A pool with less than 2 descriptors or no storage is said once"
  (declare (type (unsigned-byte 64) sp))
  (let* ((pool (nr64 (+ sp +dpool-pool+)))
         (mem (if (= pool 0) 0 (nr64 (+ pool +mp-memory+))))
         (gpu (if (= pool 0) 0 (nr64 (+ pool +mp-gpu+))))
         (p (+ +nvn-scratch-cpu+ (- (nvn-scratch-alloc +smp-bytes+) +nvn-scratch-gpu+)))) ; the state, a moment
    (declare (type (unsigned-byte 64) pool mem gpu p))
    (if (or (= mem 0) (< (nr32 (+ sp +dpool-count+)) 2) (>= (nr32 (+ sp +dpool-count+)) #x80000000))
        (when (nvn-say-once 26)
          (say 0 "nvn: a sampler pool of " (udec (nr32 (+ sp +dpool-count+)))
               " descriptors or with no storage: the driver's samplers 0 and 1 are not written"))
        (progn
          (nvn-smp-defaults p)
          (dotimes (i 3) (nw8 (+ p +smp-wrap+ i) 7))
          (dotimes (i 2)
            (let ((off (nvn-desc-offset sp i)))
              (declare (type (unsigned-byte 64) off))
              (nw32 (+ p +smp-aniso+) (f32-bits (float (+ i 1) 1.0)))
              (nvn-tsc-write p (+ mem off) (if (= gpu 0) 0 (+ gpu off))))))))
  nil)

;;; ---- the hooks ---------------------------------------------------------------------------------------------

(defhook nvn-sampler-builder-set-defaults "nvnSamplerBuilderSetDefaults"
  :family sampler :ret :void :args ((b :addr))
  (nvn-smp-defaults b))
;; the builder has no room for a device: the device NVN made is the one it gives
(defhook nvn-sampler-builder-set-device "nvnSamplerBuilderSetDevice"
  :family sampler :ret :void :args ((b :addr) (d :addr))
  0)
(defhook nvn-sampler-builder-get-device "nvnSamplerBuilderGetDevice"
  :family sampler :ret :addr :args ((b :addr))
  *nvn-device*)
(defhook nvn-sampler-builder-set-min-mag-filter "nvnSamplerBuilderSetMinMagFilter"
  :family sampler :ret :void :args ((b :addr) (lo :i32) (hi :i32))
  (nw8 (+ b +smp-min+) (wrap 8 lo)) (nw8 (+ b +smp-mag+) (wrap 8 hi)) 0)
(defhook nvn-sampler-builder-get-min-mag-filter "nvnSamplerBuilderGetMinMagFilter"
  :family sampler :ret :void :args ((b :addr) (lo :addr) (hi :addr))
  (nvn-smp-get2 b +smp-min+ lo hi))
(defhook nvn-sampler-builder-set-wrap-mode "nvnSamplerBuilderSetWrapMode"
  :family sampler :ret :void :args ((b :addr) (ws :i32) (wt :i32) (wr :i32))
  (nw8 (+ b +smp-wrap+) (wrap 8 ws)) (nw8 (+ b +smp-wrap+ 1) (wrap 8 wt)) (nw8 (+ b +smp-wrap+ 2) (wrap 8 wr)) 0)
(defhook nvn-sampler-builder-get-wrap-mode "nvnSamplerBuilderGetWrapMode"
  :family sampler :ret :void :args ((b :addr) (ws :addr) (wt :addr) (wr :addr))
  (nw32 ws (nr8 (+ b +smp-wrap+))) (nw32 wt (nr8 (+ b +smp-wrap+ 1))) (nw32 wr (nr8 (+ b +smp-wrap+ 2))) 0)
(defhook nvn-sampler-builder-set-lod-clamp "nvnSamplerBuilderSetLodClamp"
  :family sampler :ret :void :args ((b :addr) (lo :f32) (hi :f32))
  (nw32 (+ b +smp-lod-min+) lo) (nw32 (+ b +smp-lod-max+) hi) 0)
(defhook nvn-sampler-builder-get-lod-clamp "nvnSamplerBuilderGetLodClamp"
  :family sampler :ret :void :args ((b :addr) (lo :addr) (hi :addr))
  (nw32 lo (nr32 (+ b +smp-lod-min+))) (nw32 hi (nr32 (+ b +smp-lod-max+))) 0)
(defhook nvn-sampler-builder-set-lod-bias "nvnSamplerBuilderSetLodBias"
  :family sampler :ret :void :args ((b :addr) (bias :f32))
  (nw32 (+ b +smp-bias+) bias) 0)
(defhook nvn-sampler-builder-get-lod-bias "nvnSamplerBuilderGetLodBias"
  :family sampler :ret :f32 :args ((b :addr))
  (nr32 (+ b +smp-bias+)))
(defhook nvn-sampler-builder-set-compare "nvnSamplerBuilderSetCompare"
  :family sampler :ret :void :args ((b :addr) (mode :i32) (func :i32))
  (nw8 (+ b +smp-cmode+) (wrap 8 mode)) (nw8 (+ b +smp-cfunc+) (wrap 8 func)) 0)
(defhook nvn-sampler-builder-get-compare "nvnSamplerBuilderGetCompare"
  :family sampler :ret :void :args ((b :addr) (mode :addr) (func :addr))
  (nvn-smp-get2 b +smp-cmode+ mode func))
;; the border's four words as given, for the float, integer and unsigned forms alike (the driver keeps raw words,
;; and the TSC entry takes them so)
(defhook nvn-sampler-builder-set-border-color "nvnSamplerBuilderSetBorderColor"
  :family sampler :ret :void :args ((b :addr) (color :addr))
  (nvn-smp-copy color (+ b +smp-border+) 16))
(defhook nvn-sampler-builder-set-border-colori "nvnSamplerBuilderSetBorderColori"
  :family sampler :ret :void :args ((b :addr) (color :addr))
  (nvn-smp-copy color (+ b +smp-border+) 16))
(defhook nvn-sampler-builder-set-border-colorui "nvnSamplerBuilderSetBorderColorui"
  :family sampler :ret :void :args ((b :addr) (color :addr))
  (nvn-smp-copy color (+ b +smp-border+) 16))
(defhook nvn-sampler-builder-get-border-color "nvnSamplerBuilderGetBorderColor"
  :family sampler :ret :void :args ((b :addr) (rgba :addr))
  (nvn-smp-copy (+ b +smp-border+) rgba 16))
(defhook nvn-sampler-builder-get-border-colori "nvnSamplerBuilderGetBorderColori"
  :family sampler :ret :void :args ((b :addr) (rgba :addr))
  (nvn-smp-copy (+ b +smp-border+) rgba 16))
(defhook nvn-sampler-builder-get-border-colorui "nvnSamplerBuilderGetBorderColorui"
  :family sampler :ret :void :args ((b :addr) (rgba :addr))
  (nvn-smp-copy (+ b +smp-border+) rgba 16))
(defhook nvn-sampler-builder-set-reduction-filter "nvnSamplerBuilderSetReductionFilter"
  :family sampler :ret :void :args ((b :addr) (filter :i32))
  (nw8 (+ b +smp-reduction+) (wrap 8 filter)) 0)
(defhook nvn-sampler-builder-get-reduction-filter "nvnSamplerBuilderGetReductionFilter"
  :family sampler :ret :i32 :args ((b :addr))
  (nr8 (+ b +smp-reduction+)))
(defhook nvn-sampler-builder-set-max-anisotropy "nvnSamplerBuilderSetMaxAnisotropy"
  :family sampler :ret :void :args ((b :addr) (anisotropy :f32))
  (nw32 (+ b +smp-aniso+) anisotropy) 0)
(defhook nvn-sampler-builder-get-max-anisotropy "nvnSamplerBuilderGetMaxAnisotropy"
  :family sampler :ret :f32 :args ((b :addr))
  (nr32 (+ b +smp-aniso+)))
;; the LOD snap: the hardware's trilinear optimization, kept for its getter (the TSC entry leaves it 0, as
;; ScarletNX's does)
(defhook nvn-sampler-builder-set-lod-snap "nvnSamplerBuilderSetLodSnap"
  :family sampler :ret :void :args ((b :addr) (snap :f32))
  (nw32 (+ b +smp-snap+) snap) 0)
(defhook nvn-sampler-builder-get-lod-snap "nvnSamplerBuilderGetLodSnap"
  :family sampler :ret :f32 :args ((b :addr))
  (nr32 (+ b +smp-snap+)))

(defhook nvn-sampler-initialize "nvnSamplerInitialize"
  :family sampler :ret :bool :args ((s :addr) (b :addr))
  (nvn-zero s (+ +smp-state+ +smp-bytes+))
  (nw32 s +nvn-magic-smp+)
  (nvn-smp-copy b (+ s +smp-state+) +smp-bytes+)
  1)
(defhook nvn-sampler-finalize "nvnSamplerFinalize"
  :family sampler :ret :void :args ((s :addr))
  (nw32 s 0) 0)
(defhook nvn-sampler-get-min-mag-filter "nvnSamplerGetMinMagFilter"
  :family sampler :ret :void :args ((s :addr) (lo :addr) (hi :addr))
  (nvn-smp-get2 (+ s +smp-state+) +smp-min+ lo hi))
(defhook nvn-sampler-get-wrap-mode "nvnSamplerGetWrapMode"
  :family sampler :ret :void :args ((s :addr) (ws :addr) (wt :addr) (wr :addr))
  (nw32 ws (nr8 (+ s +smp-state+ +smp-wrap+))) (nw32 wt (nr8 (+ s +smp-state+ +smp-wrap+ 1)))
  (nw32 wr (nr8 (+ s +smp-state+ +smp-wrap+ 2))) 0)
(defhook nvn-sampler-get-lod-clamp "nvnSamplerGetLodClamp"
  :family sampler :ret :void :args ((s :addr) (lo :addr) (hi :addr))
  (nw32 lo (nr32 (+ s +smp-state+ +smp-lod-min+))) (nw32 hi (nr32 (+ s +smp-state+ +smp-lod-max+))) 0)
(defhook nvn-sampler-get-lod-bias "nvnSamplerGetLodBias"
  :family sampler :ret :f32 :args ((s :addr))
  (nr32 (+ s +smp-state+ +smp-bias+)))
(defhook nvn-sampler-get-compare "nvnSamplerGetCompare"
  :family sampler :ret :void :args ((s :addr) (mode :addr) (func :addr))
  (nvn-smp-get2 (+ s +smp-state+) +smp-cmode+ mode func))
(defhook nvn-sampler-get-border-color "nvnSamplerGetBorderColor"
  :family sampler :ret :void :args ((s :addr) (rgba :addr))
  (nvn-smp-copy (+ s +smp-state+ +smp-border+) rgba 16))
(defhook nvn-sampler-get-border-colori "nvnSamplerGetBorderColori"
  :family sampler :ret :void :args ((s :addr) (rgba :addr))
  (nvn-smp-copy (+ s +smp-state+ +smp-border+) rgba 16))
(defhook nvn-sampler-get-border-colorui "nvnSamplerGetBorderColorui"
  :family sampler :ret :void :args ((s :addr) (rgba :addr))
  (nvn-smp-copy (+ s +smp-state+ +smp-border+) rgba 16))
(defhook nvn-sampler-get-max-anisotropy "nvnSamplerGetMaxAnisotropy"
  :family sampler :ret :f32 :args ((s :addr))
  (nr32 (+ s +smp-state+ +smp-aniso+)))
(defhook nvn-sampler-get-reduction-filter "nvnSamplerGetReductionFilter"
  :family sampler :ret :i32 :args ((s :addr))
  (nr8 (+ s +smp-state+ +smp-reduction+)))
(defhook nvn-sampler-compare "nvnSamplerCompare"
  :family sampler :ret :bool :args ((a :addr) (b :addr))
  (nvn-smp-same (+ a +smp-state+) (+ b +smp-state+)))

(defhook nvn-sampler-pool-get-memory-pool "nvnSamplerPoolGetMemoryPool"
  :family sampler :ret :addr :args ((sp :addr))
  (nr64 (+ sp +dpool-pool+)))
(defhook nvn-sampler-pool-get-memory-offset "nvnSamplerPoolGetMemoryOffset"
  :family sampler :ret :isize :args ((sp :addr))
  (nr32 (+ sp +dpool-offset+)))
(defhook nvn-sampler-pool-get-size "nvnSamplerPoolGetSize"
  :family sampler :ret :i32 :args ((sp :addr))
  (nr32 (+ sp +dpool-count+)))
(defhook nvn-sampler-pool-register-sampler "nvnSamplerPoolRegisterSampler"
  :family sampler :ret :void :args ((sp :addr) (id :i32) (s :addr))
  (nvn-sampler-pool-register sp id (+ s +smp-state+)))
(defhook nvn-sampler-pool-register-sampler-builder "nvnSamplerPoolRegisterSamplerBuilder"
  :family sampler :ret :void :args ((sp :addr) (id :i32) (b :addr))
  (nvn-sampler-pool-register sp id b))
