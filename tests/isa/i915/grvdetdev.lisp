;;;; grvdetdev.lisp - grvdet.lisp's cases on the device (the target i915_grvdetdev).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Its "case" lines must be tests/golden/present_mxdetile.out's, the Vulkan device's.

(in-package :dev.gpu.nvgpu)

(defvar *detd* (isa.i915:make-i915-drm))

(define-entry main "main" ()
  (let ((d *detd*) (ok 0))
    (declare (type (unsigned-byte 32) ok))
    (when (and (= (isa.i915:i915-drm-open d) 1) (= (isa.i915:i915-drm-check-chip d) 1)
               (= (isa.i915:i915-drm-context d) 1)
               (= (isa.i915:i915-drm-alloc d #x10000) 0) (= (isa.i915:i915-drm-alloc d #x10000) 1)
               (= (isa.i915:i915-drm-alloc d #x10000) 2))
      (setq ok (det-run d)))
    (host-write-string (if (= ok 1) "i915: detile PASS" "i915: detile FAIL"))
    (host-newline)
    (isa.i915:i915-drm-close d)))
