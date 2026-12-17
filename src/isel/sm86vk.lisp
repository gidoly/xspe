;;;; sm86vk.lisp - the pair SM86 -> Vulkan: Switch 2 (GA10F / SM86) shader interface glue.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by src/isel/files.cmake (XSPE_ISEL_SM86VK, needs sm53) after src/present and
;;;; src/isel/sm86spv.lisp, before src/sys/nx/gpuvk.lisp. Provides only the SM86-specific
;;;; SPH v4 header setup and 128-bit instruction read over GMMU-TRANSLATE for ISEL:SM86SPV;
;;;; gpuvk.lisp parameterizes its single translation, emission, caching, and diagnostic path
;;;; over package SM86VK when loaded, skipping SM53's translator instantiation.

(defpackage :sm86vk
  (:use :cl :core)
  (:export #:*sm86vk-xl* #:sm86vk-setup #:sm86vk-load-code
           #:*sm86vk-unmapped* #:sm86vk-reset-faults))

(in-package :sm86vk)

(declaim (type isel:sm86spv-xl *sm86vk-xl*)
         (type (simple-array (unsigned-byte 32) (32)) *sm86vk-sph-a* *sm86vk-sph-b*))
(defvar *sm86vk-xl* (isel:make-sm86spv-xl))
(defvar *sm86vk-sph-a* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm86vk-sph-b* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))

(declaim (type (unsigned-byte 32) *sm86vk-unmapped*))
(defvar *sm86vk-unmapped* 0)

(defun sm86vk-reset-faults ()
  "Reset the unmapped GPU virtual address fault counter."
  (setq *sm86vk-unmapped* 0)
  nil)

(defun sm86vk-read32 (gva)
  "Read one 32-bit word at GPU virtual address GVA (0 when unmapped)."
  (declare (type (unsigned-byte 64) gva))
  (let ((cpu (dev.gpu.nvgpu:gmmu-translate gva)))
    (declare (type (unsigned-byte 64) cpu))
    (if (= cpu 0)
        (progn (when (< *sm86vk-unmapped* #xFFFFFFFF) (incf *sm86vk-unmapped*)) 0)
        (wmem-read 32 (ldb (byte 39 0) cpu)))))

(defun sm86vk-sph4-read (gva words)
  "Read 32 little-endian 32-bit words of an SPH v4 header at GPU address GVA into WORDS."
  (declare (type (unsigned-byte 64) gva) (type (simple-array (unsigned-byte 32) (32)) words))
  (dotimes (i 32 words)
    (setf (aref words i) (sm86vk-read32 (+ gva (* 4 i))))))

(defun sm86vk-setup (stage a b half)
  "Read SPH v4 header(s) at B (and VertexA A when /= 0) and configure *SM86VK-XL* -> 1 on success, 0 on refusal."
  (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 64) a b) (type (unsigned-byte 32) half))
  (if (= b 0)
      0
      (let ((before *sm86vk-unmapped*))
        (declare (type (unsigned-byte 32) before))
        (sm86vk-sph4-read b *sm86vk-sph-b*)
        (if (/= *sm86vk-unmapped* before)
            0
            (if (= a 0)
                (isel:sm86spv-setup-sph4 *sm86vk-xl* *sm86vk-sph-b* stage 1)
                (if (= half 0)
                    0
                    (progn
                      (sm86vk-sph4-read a *sm86vk-sph-a*)
                      (if (/= *sm86vk-unmapped* before)
                          0
                          (isel:sm86spv-setup-dual-vs *sm86vk-xl* *sm86vk-sph-a* 0 half *sm86vk-sph-b* half (* 2 half))))))))))

(defun sm86vk-load-code (base start count)
  "Read COUNT 128-bit SM86 instruction words following the 128-byte SPH v4 header at BASE into *SM86VK-XL*."
  (declare (type (unsigned-byte 64) base) (type (unsigned-byte 32) start count))
  (let ((code (isel:sm86spv-code *sm86vk-xl*)))
    (let ((cap (length code)))
      (declare (type (unsigned-byte 32) cap))
      (if (or (> start cap) (> count (- cap start)))
          0
          (let ((before *sm86vk-unmapped*))
            (declare (type (unsigned-byte 32) before))
            (dotimes (i count)
              (let ((addr (+ base 128 (* 16 i))))
                (declare (type (unsigned-byte 64) addr))
                (setf (aref code (+ start i))
                      (logior (sm86vk-read32 addr)
                              (ash (sm86vk-read32 (+ addr 4)) 32)
                              (ash (sm86vk-read32 (+ addr 8)) 64)
                              (ash (sm86vk-read32 (+ addr 12)) 96)))))
            (if (= *sm86vk-unmapped* before) 1 0))))))
