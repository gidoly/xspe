;;;; rop.lisp - CUDA compound ISA combinations and Emulated ROPs semantics on core's gfx state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CUDA is a compound ISA: it provides both a shader/compute ISA (PTX) and a
;;;; compute-driven graphics execution model (including emulated ROPs when no
;;;; hardware graphics pipeline is used). Valid GPU host combinations:
;;;;
;;;;   :vk-spirv-cuda  (Vulkan + SPIR-V + CUDA)
;;;;     Vulkan owns hardware graphics pipelines, ROPs and presentation; SPIR-V
;;;;     and CUDA kernels coexist via Vulkan/CUDA external memory & semaphore
;;;;     interop (VK_KHR_external_memory / cuImportExternalMemory).
;;;;
;;;;   :cuda           (CUDA standalone)
;;;;     CUDA owns compute, shaders and emulated ROPs (depth, stencil, logic-op,
;;;;     blend, colour write mask) in device memory without Vulkan.
;;;;
;;;;   :vk-cuda        (Vulkan + CUDA only, Emulated ROPs)
;;;;     Vulkan owns swapchain/presentation and surface allocations; CUDA runs
;;;;     all shader stages and emulated ROPs directly into shared surfaces
;;;;     without SPIR-V.
;;;;
;;;; The ROP operations below are written in core's normalized vocabulary over
;;;; canonical gfx enumerants (src/core/gfx.lisp) so that the matcher can
;;;; compile them directly to CUDA/PTX compute kernels.

(in-package :isa.cuda)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *cuda-combinations*
    '((:vk-spirv-cuda
       :isas (vk spirv cuda)
       :shaders (spirv cuda)
       :rops :vulkan
       :present :vulkan
       :interop t
       :doc "Vulkan + SPIR-V + CUDA: hardware ROPs via Vulkan, shaders via SPIR-V and CUDA interop")
      (:cuda
       :isas (cuda)
       :shaders (cuda)
       :rops :emulated
       :present :cuda
       :interop nil
       :doc "CUDA standalone: compute shaders and emulated ROPs in CUDA without Vulkan")
      (:vk-cuda
       :isas (vk cuda)
       :shaders (cuda)
       :rops :emulated
       :present :vulkan
       :interop t
       :doc "Vulkan + CUDA only: Vulkan presentation/surfaces, CUDA shaders and emulated ROPs"))
    "Valid compound GPU host combinations involving the CUDA ISA.")

  (defun cuda-combination-entry (isas)
    "Find the combination entry matching the unordered set of ISA keywords/symbols ISAS."
    (let ((norm (sort (mapcar (lambda (x) (string-downcase (if (symbolp x) (symbol-name x) x)))
                              (remove-duplicates isas :test #'string-equal))
                      #'string<)))
      (find norm *cuda-combinations*
            :key (lambda (e)
                   (sort (mapcar (lambda (s) (string-downcase (symbol-name s)))
                                 (getf (cdr e) :isas))
                         #'string<))
            :test #'equal)))

  (defun cuda-combination-valid-p (isas)
    "True when ISAS is a supported compound CUDA combination."
    (not (null (cuda-combination-entry isas))))

  (defun cuda-combination-roles (isas)
    "Return the role plist (:name :isas :shaders :rops :present :interop :doc) for ISAS, or nil."
    (let ((e (cuda-combination-entry isas)))
      (when e (list* :name (car e) (cdr e))))))

;;; ---- Emulated ROPs in the core vocabulary (static subset) ----
;;; Canonical compare-op codes (src/core/gfx.lisp):
;;;   0 NEVER, 1 LESS, 2 EQUAL, 3 LESS_OR_EQUAL, 4 GREATER,
;;;   5 NOT_EQUAL, 6 GREATER_OR_EQUAL, 7 ALWAYS

(defun cuda-rop-depth-test (op src dst)
  "Emulated depth compare on unsigned 32-bit depth values SRC and DST.
   Returns 1 if the fragment passes, 0 otherwise."
  (declare (type (unsigned-byte 8) op)
           (type (unsigned-byte 32) src dst))
  (case op
    (0 0)
    (1 (b2i (< src dst)))
    (2 (b2i (= src dst)))
    (3 (b2i (<= src dst)))
    (4 (b2i (> src dst)))
    (5 (b2i (/= src dst)))
    (6 (b2i (>= src dst)))
    (t 1)))

;;; Canonical stencil-op codes (src/core/gfx.lisp):
;;;   0 KEEP, 1 ZERO, 2 REPLACE, 3 INCREMENT_AND_CLAMP, 4 DECREMENT_AND_CLAMP,
;;;   5 INVERT, 6 INCREMENT_AND_WRAP, 7 DECREMENT_AND_WRAP

(defun cuda-rop-stencil-op (op cur ref)
  "Emulated 8-bit stencil update for canonical stencil-op OP."
  (declare (type (unsigned-byte 8) op cur ref))
  (case op
    (0 cur)
    (1 0)
    (2 ref)
    (3 (if (= cur 255) 255 (wrap 8 (+ cur 1))))
    (4 (if (= cur 0) 0 (wrap 8 (- cur 1))))
    (5 (wrap 8 (lognot cur)))
    (6 (wrap 8 (+ cur 1)))
    (7 (wrap 8 (- cur 1)))
    (t cur)))

;;; Canonical logic-op codes (src/core/gfx.lisp):
;;;   0 CLEAR, 1 AND, 2 AND_REVERSE, 3 COPY, 4 AND_INVERTED, 5 NO_OP,
;;;   6 XOR, 7 OR, 8 NOR, 9 EQUIVALENT, 10 INVERT, 11 OR_REVERSE,
;;;   12 COPY_INVERTED, 13 OR_INVERTED, 14 NAND, 15 SET

(defun cuda-rop-logic-op (op src dst)
  "Emulated 32-bit pixel logic operation for canonical logic-op OP."
  (declare (type (unsigned-byte 8) op)
           (type (unsigned-byte 32) src dst))
  (case op
    (0  0)
    (1  (logand src dst))
    (2  (logand src (wrap 32 (lognot dst))))
    (3  src)
    (4  (logand (wrap 32 (lognot src)) dst))
    (5  dst)
    (6  (logxor src dst))
    (7  (logior src dst))
    (8  (wrap 32 (lognot (logior src dst))))
    (9  (wrap 32 (lognot (logxor src dst))))
    (10 (wrap 32 (lognot dst)))
    (11 (logior src (wrap 32 (lognot dst))))
    (12 (wrap 32 (lognot src)))
    (13 (logior (wrap 32 (lognot src)) dst))
    (14 (wrap 32 (lognot (logand src dst))))
    (15 #xFFFFFFFF)
    (t  src)))

(defun cuda-rop-color-mask (mask src dst)
  "Emulated RGBA8 colour write mask (bit 0=R [7:0], 1=G [15:8], 2=B [23:16], 3=A [31:24])."
  (declare (type (unsigned-byte 8) mask)
           (type (unsigned-byte 32) src dst))
  (let* ((m0 (if (logbitp 0 mask) #x000000FF 0))
         (m1 (if (logbitp 1 mask) #x0000FF00 0))
         (m2 (if (logbitp 2 mask) #x00FF0000 0))
         (m3 (if (logbitp 3 mask) #xFF000000 0))
         (m  (logior m0 m1 m2 m3)))
    (logior (logand src m) (logand dst (wrap 32 (lognot m))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cuda-rop-plan (isas)
    "Return the ROP execution plan (:hardware-vk or :emulated-cuda) for combination ISAS."
    (let ((roles (cuda-combination-roles isas)))
      (unless roles
        (error "unsupported CUDA ISA combination ~S" isas))
      (if (eq (getf roles :rops) :vulkan)
          :hardware-vk
          :emulated-cuda))))
