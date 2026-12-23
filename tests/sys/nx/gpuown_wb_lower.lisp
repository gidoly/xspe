;;;; gpuown_wb_lower.lisp - lowered C test verifying wmem_fault uint32_t ABI + real host-wmem-guard landing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(declaim (type (unsigned-byte 32) *low-wb-calls*))
(defparameter *low-wb-calls* 0)

(defun mx-before-read (gva span)
  (declare (type (unsigned-byte 64) gva span))
  (setq *low-wb-calls* (+ *low-wb-calls* 1))
  ;; Simulate GPU landing the authoritative word at PA for GVA
  (let ((pa (gmmu-translate gva)))
    (declare (type (unsigned-byte 64) pa))
    (when (> pa 0)
      (core:wmem-write 32 pa #xCAFEBABE)))
  (mx-gpuown-touch-range gva span 1)
  nil)

(core:define-entry main "main" ()
  (core:host-wmem-reserve 39)
  (gmmu-reset)
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  (core:gpuown-reset core:*gpuown*)
  (core:wmem-write 32 #x100010000 #x11223344)
  (setq *mx-gpuown-trap-enabled* 1)
  (let ((armed (mx-gpuown-arm 3 #x10000000 #x10000)))
    (declare (type (unsigned-byte 32) armed))
    (let ((val (core:wmem-read 32 #x100010000)))
      (declare (type (unsigned-byte 32) val))
      (setq *mx-gpuown-trap-enabled* 0)
      (core:host-write-string "armed ") (core:host-write-udec armed) (core:host-newline)
      (core:host-write-string "val ") (core:host-write-hex val 8) (core:host-newline)
      (core:host-write-string "wb ") (core:host-write-udec *low-wb-calls*) (core:host-newline)
      (core:host-write-string "owners ") (core:host-write-udec (core:go-owners-active core:*gpuown*)) (core:host-newline))))
