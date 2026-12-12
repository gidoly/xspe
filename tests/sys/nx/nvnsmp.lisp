;; nvnsmp.lisp - the sampler builder, sampler and sampler pool calls (src/sys/nx/nvn/sampler.lisp).
;; SPDX-License-Identifier: GPL-3.0-or-later
;; The values to check by hand:
;;  - the builder's defaults: filters LINEAR (1 1), wraps REPEAT (1 1 1), compare off and LESS (0 2), LODs 0 and
;;    1000 (#x447A0000), bias 0, anisotropy 1 (#x3F800000), reduction 0, snap 0, border 0;
;;  - each getter gives back what its setter stored; a float as its IEEE bits, the enums as 4 bytes;
;;  - the device: the one nvnDeviceInitialize made, whatever SetDevice gave;
;;  - a sampler takes the builder's state; Compare: 1 for the same state, 0 for another bias, 1 for -0.0 and 0.0;
;;  - the pool's samplers 0 and 1 after Initialize: CLAMP_TO_EDGE (hardware 2) on each axis and func LESS, #x26492
;;    with anisotropy 1 (code 0) and #x126492 with 2 (code 1); word 1 #x362: mag linear, min linear, mip none;
;;    word 2 #xF00000: LODs 0 to 15 (1000 clamped);
;;  - a registered sampler: wraps MIRRORED_REPEAT, CLAMP, CLAMP_TO_BORDER (1 4 3) as #xE1, compare on LESS (#x200 |
;;    1 << 10), anisotropy 8 (code 4 at bit 20), min LINEAR_MIPMAP_LINEAR (min 2, mip 3), bias -1.5 (#x1E80 at bit
;;    12), LODs 1 to 4.5 (#x100, #x480), the border 0.5 0 1 0.25 with its sRGB bytes (#xBC, 0, #xFF) and words;
;;  - an ID outside the pool writes nothing; every name of the group resolves.
(in-package :sys.nx.nvn)

(host-wmem-reserve 39)

(defconstant +b+ #x1000010000)      ; the sampler builder
(defconstant +smp+ #x1000011000)    ; a sampler
(defconstant +smp2+ #x1000011100)   ; another
(defconstant +sp+ #x1000013000)     ; the sampler pool
(defconstant +mpb+ #x1000014000)    ; the memory pool builder
(defconstant +mp+ #x1000015000)     ; the memory pool
(defconstant +dev+ #x1000016000)    ; the device
(defconstant +o+ #x1000020000)      ; the outputs, 16 bytes apart
(defconstant +str+ #x1000030000)    ; the names to look up
(defconstant +mem+ #x1000100000)    ; the pool's storage

(defun o (i) (+ +o+ (* i 16)))
(defun clear-out () (dotimes (i 8) (nw64 (o i) #xAAAAAAAAAAAAAAAA)))
(defun show (what &rest vs) (format t "~A:~{ ~X~}~%" what vs))
(defun put-name (a text)
  (loop for c across text for k from 0 do (nw8 (+ a k) (char-code c)))
  (nw8 (+ a (length text)) 0)
  a)
(hook-install)
(defun lookup (name) (nvn-device-get-proc-address 0 (put-name +str+ name)))
(defun trap (name &rest args)
  "call the stub that NAME's lookup gave, with ARGS in X0.. (floats as bits in V0..), from 0x400000 -> X0 (V0 for
   a float result)"
  (let ((cpu (make-a64)) (stub (lookup name)) (xi 0) (vi 0))
    (dolist (a args)
      (if (and (consp a) (eq (car a) :f))
          (progn (setf (aref (a64-v cpu) vi) (f32-bits (cdr a))) (incf vi))
          (progn (setf (aref (a64-x cpu) xi) a) (incf xi))))
    (setf (aref (a64-x cpu) 30) #x400000)
    (hook-trap cpu (ldb (byte 16 5) (nr32 stub)))
    (values (aref (a64-x cpu) 0) (ldb (byte 32 0) (aref (a64-v cpu) 0)))))
(defun trapf (name &rest args) (nth-value 1 (apply #'trap name args)))
(defun words (a n) (loop for i below n collect (nr32 (+ a (* 4 i)))))
(defun state (p)
  "the state through the getters of P's kind (builder or sampler), as one line of values"
  (let ((pre (if (= p +b+) "nvnSamplerBuilder" "nvnSampler")))
    (flet ((g (n &rest a) (apply #'trap (concatenate 'string pre n) p a)))
      (clear-out)
      (g "GetMinMagFilter" (o 0) (o 1))
      (g "GetWrapMode" (o 2) (o 3) (o 4))
      (g "GetCompare" (o 5) (o 6))
      (g "GetLodClamp" (o 7) (+ (o 7) 8))
      (append (list (nr64 (o 0)) (nr64 (o 1)) (nr64 (o 2)) (nr64 (o 3)) (nr64 (o 4)) (nr64 (o 5)) (nr64 (o 6))
                    (nr32 (o 7)) (nr32 (+ (o 7) 8))
                    (trapf (concatenate 'string pre "GetLodBias") p)
                    (trapf (concatenate 'string pre "GetMaxAnisotropy") p)
                    (g "GetReductionFilter"))
              (progn (g "GetBorderColor" (o 0)) (words (o 0) 4))))))

(nvn-device-builder-set-defaults (o 0))
(nvn-device-initialize +dev+ (o 0))
(nvn-memory-pool-builder-set-defaults +mpb+)
(nvn-memory-pool-builder-set-storage +mpb+ +mem+ #x10000)
(nvn-memory-pool-initialize +mp+ +mpb+)

;;; ---- the builder ------------------------------------------------------------------------------------------

(trap "nvnSamplerBuilderSetDefaults" +b+)
(apply #'show "builder defaults: min mag, wraps, compare, LODs, bias, anisotropy, reduction, border" (state +b+))
(show "builder: snap, device is the device (after SetDevice 5)" (trapf "nvnSamplerBuilderGetLodSnap" +b+)
      (progn (trap "nvnSamplerBuilderSetDevice" +b+ 5) (if (= (trap "nvnSamplerBuilderGetDevice" +b+) +dev+) 1 0)))
(trap "nvnSamplerBuilderSetMinMagFilter" +b+ 5 1)
(trap "nvnSamplerBuilderSetWrapMode" +b+ 6 0 5)
(trap "nvnSamplerBuilderSetCompare" +b+ 1 2)
(trap "nvnSamplerBuilderSetLodClamp" +b+ '(:f . 1.0) '(:f . 4.5))
(trap "nvnSamplerBuilderSetLodBias" +b+ '(:f . -1.5))
(trap "nvnSamplerBuilderSetMaxAnisotropy" +b+ '(:f . 8.0))
(trap "nvnSamplerBuilderSetReductionFilter" +b+ 1)
(trap "nvnSamplerBuilderSetLodSnap" +b+ '(:f . 0.25))
(nw32 (o 7) (f32-bits 0.5)) (nw32 (+ (o 7) 4) 0) (nw32 (+ (o 7) 8) (f32-bits 1.0)) (nw32 (+ (o 7) 12) (f32-bits 0.25))
(trap "nvnSamplerBuilderSetBorderColor" +b+ (o 7))
(apply #'show "builder set: 5 1, 6 0 5, 1 2, 1.0 4.5, -1.5, 8.0, 1, border 0.5 0 1 0.25" (state +b+))
(show "builder: snap 0.25" (trapf "nvnSamplerBuilderGetLodSnap" +b+))
(nw32 (o 7) #xFFFFFFFF) (nw32 (+ (o 7) 4) 2) (nw32 (+ (o 7) 8) 3) (nw32 (+ (o 7) 12) 4)
(trap "nvnSamplerBuilderSetBorderColori" (+ +b+ 0) (o 7))
(trap "nvnSamplerBuilderGetBorderColorui" +b+ (o 0))
(apply #'show "border i -1 2 3 4, read as ui" (words (o 0) 4))
(nw32 (o 7) (f32-bits 0.5)) (nw32 (+ (o 7) 4) 0) (nw32 (+ (o 7) 8) (f32-bits 1.0)) (nw32 (+ (o 7) 12) (f32-bits 0.25))
(trap "nvnSamplerBuilderSetBorderColorui" +b+ (o 7))

;;; ---- the sampler ------------------------------------------------------------------------------------------

(show "initialize" (trap "nvnSamplerInitialize" +smp+ +b+))
(apply #'show "sampler: the builder's state" (state +smp+))
(trap "nvnSamplerInitialize" +smp2+ +b+)
(show "compare: same, another bias" (trap "nvnSamplerCompare" +smp+ +smp2+)
      (progn (trap "nvnSamplerBuilderSetLodBias" +b+ '(:f . -1.0)) (trap "nvnSamplerInitialize" +smp2+ +b+)
             (trap "nvnSamplerCompare" +smp+ +smp2+)))
(trap "nvnSamplerBuilderSetLodBias" +b+ '(:f . 0.0))
(trap "nvnSamplerInitialize" +smp2+ +b+)
(trap "nvnSamplerBuilderSetLodBias" +b+ '(:f . -0.0))
(trap "nvnSamplerInitialize" +smp+ +b+)
(show "compare: bias -0.0 and 0.0" (trap "nvnSamplerCompare" +smp+ +smp2+))
(trap "nvnSamplerBuilderSetLodBias" +b+ '(:f . -1.5))
(trap "nvnSamplerInitialize" +smp+ +b+)
(trap "nvnSamplerFinalize" +smp2+)
(show "finalize: the magic 0" (nr32 +smp2+))

;;; ---- the pool ---------------------------------------------------------------------------------------------

(nvn-sampler-pool-initialize +sp+ +mp+ #x2000 4)
(show "pool: memory pool is +mp+, offset, size" (if (= (trap "nvnSamplerPoolGetMemoryPool" +sp+) +mp+) 1 0)
      (trap "nvnSamplerPoolGetMemoryOffset" +sp+) (trap "nvnSamplerPoolGetSize" +sp+))
(apply #'show "the driver's sampler 0" (words (+ +mem+ #x2000) 8))
(apply #'show "the driver's sampler 1" (words (+ +mem+ #x2020) 8))
(trap "nvnSamplerPoolRegisterSampler" +sp+ 2 +smp+)
(apply #'show "sampler 2: the sampler" (words (+ +mem+ #x2040) 8))
(trap "nvnSamplerPoolRegisterSamplerBuilder" +sp+ 3 +b+)
(show "sampler 3 from the builder: the same words" (if (equal (words (+ +mem+ #x2040) 8) (words (+ +mem+ #x2060) 8)) 1 0))
(nw32 (+ +mem+ #x2080) #x55)
(trap "nvnSamplerPoolRegisterSampler" +sp+ 4 +smp+)
(show "ID 4 of 4: nothing written" (nr32 (+ +mem+ #x2080)))
(show "sampler pool offset > 32 bits rejected" (trap "nvnSamplerPoolInitialize" +sp+ +mp+ #x100000000 4))

;;; ---- the lookups ------------------------------------------------------------------------------------------

(defvar *names*
  '("nvnSamplerBuilderGetBorderColor" "nvnSamplerBuilderGetBorderColori" "nvnSamplerBuilderGetBorderColorui"
    "nvnSamplerBuilderGetCompare" "nvnSamplerBuilderGetDevice" "nvnSamplerBuilderGetLodBias"
    "nvnSamplerBuilderGetLodClamp" "nvnSamplerBuilderGetLodSnap" "nvnSamplerBuilderGetMaxAnisotropy"
    "nvnSamplerBuilderGetMinMagFilter" "nvnSamplerBuilderGetReductionFilter" "nvnSamplerBuilderGetWrapMode"
    "nvnSamplerBuilderSetBorderColor" "nvnSamplerBuilderSetBorderColori" "nvnSamplerBuilderSetBorderColorui"
    "nvnSamplerBuilderSetCompare" "nvnSamplerBuilderSetDefaults" "nvnSamplerBuilderSetDevice"
    "nvnSamplerBuilderSetLodBias" "nvnSamplerBuilderSetLodClamp" "nvnSamplerBuilderSetLodSnap"
    "nvnSamplerBuilderSetMaxAnisotropy" "nvnSamplerBuilderSetMinMagFilter" "nvnSamplerBuilderSetReductionFilter"
    "nvnSamplerBuilderSetWrapMode" "nvnSamplerCompare" "nvnSamplerFinalize" "nvnSamplerGetBorderColor"
    "nvnSamplerGetBorderColori" "nvnSamplerGetBorderColorui" "nvnSamplerGetCompare" "nvnSamplerGetLodBias"
    "nvnSamplerGetLodClamp" "nvnSamplerGetMaxAnisotropy" "nvnSamplerGetMinMagFilter" "nvnSamplerGetReductionFilter"
    "nvnSamplerGetWrapMode" "nvnSamplerInitialize" "nvnSamplerPoolGetMemoryOffset" "nvnSamplerPoolGetMemoryPool"
    "nvnSamplerPoolGetSize" "nvnSamplerPoolRegisterSampler" "nvnSamplerPoolRegisterSamplerBuilder"))
(let ((zero (remove-if-not (lambda (n) (= (lookup n) 0)) *names*)))
  (format t "lookups: ~D names, ~D give 0~{ ~A~}~%" (length *names*) (length zero) zero))
