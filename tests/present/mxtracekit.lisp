;;;; mxtracekit.lisp - multi-case reference-model trace runner for the 5 present_mx* trace tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after present_mx_lisp and the 5 trace test files under --set mx-trace-kit=1 so
;;;; Maxwell/mxgfx/gpuvk evaluation runs once and all 5 cases emit delimited stdout sections
;;;; that tests/present/tracekit.cmake splits into per-case outputs for golden comparison.

(in-package :dev.gpu.nvgpu)

(defun present-mx-trace-reset ()
  "Reset mutable Maxwell, presenter, and wide-memory state between trace cases."
  (clrhash core::*guest-wide-memory*)
  (maxwell-reset)
  (present::texcache-reset)
  (present::progs-reset)
  (setq present:*present-trace* nil
        present-mxready-test:*check* t
        present::*present-input-staged* 0
        present::*present-input-refused* 0
        present::*present-input-cut* 0
        dev.gpu.nvgpu::*mx-vk-unshaded* 0
        dev.gpu.nvgpu::*mx-vk-drawn* 0
        dev.gpu.nvgpu::*mx-vk-tex-refused* 0
        dev.gpu.nvgpu::*mx-vk-tex-made* 0
        dev.gpu.nvgpu::*mx-vk-tex-part-hits* 0
        dev.gpu.nvgpu::*mx-vk-tex-part-misses* 0
        dev.gpu.nvgpu::*mx-vk-cont-vtex-kept* 0
        dev.gpu.nvgpu::*mx-vk-cont-vtex-miss* 0)
  (dotimes (i 10) (setf (aref dev.gpu.nvgpu::*mx-vk-why* i) 0))
  (dotimes (i 5) (setf (aref dev.gpu.nvgpu::*mx-vk-tex-part-why* i) 0))
  (dotimes (i 20) (setf (aref dev.gpu.nvgpu::*mx-sph* i) 0))
  nil)

(defun present-mx-trace-run-case (name fn)
  (present-mx-trace-reset)
  (format t "===XSPE-TRACE-BEGIN ~A===~%" name)
  (funcall fn)
  (format t "===XSPE-TRACE-END ~A===~%" name)
  nil)

(present-mx-trace-run-case "present_mxtrace" #'present-mxtrace-run)
(present-mx-trace-run-case "present_mxdrawt" #'present-mxdrawt-run)
(present-mx-trace-run-case "present_mxcleart" #'present-mxcleart-run)
(present-mx-trace-run-case "present_mxinput" #'present-mxinput-run)
(present-mx-trace-run-case "present_mxreadytrace" #'present-mxreadytrace-run)
