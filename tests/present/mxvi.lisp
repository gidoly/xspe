;;;; mxvi.lisp - queued frame buffer presentation on Vulkan (src/sys/nx/gpuvk.lisp MX-SHOW-BUFFER).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present-mxvi-test
  (:use :cl :core :lib :dev.gpu.nvgpu :isa.nvsass)
  (:import-from :dev.gpu.nvgpu #:mx-color-texfmt)
  (:export #:main))

(in-package :present-mxvi-test)

(defun mxm (m v) (mx-3d-method 0 m v 1))

(defun count-line (label x)
  (declare (type (unsigned-byte 64) x))
  (host-write-string label)
  (host-write-string " ")
  (host-write-udec x)
  (host-newline))

(defun show (label x)
  (declare (type (unsigned-byte 32) x))
  (host-write-string label)
  (host-write-string " ")
  (host-write-hex x 8)
  (host-newline))

(defun setup ()
  (maxwell-reset)
  (mx-3d-reset 0)
  (mxm #x487 1)
  (mxm #x200 0) (mxm #x201 #x100000) (mxm #x202 64) (mxm #x203 32)
  (mxm #x204 #xD5) (mxm #x205 0) (mxm #x206 1)
  (mxm #x3F8 0) (mxm #x3F9 #x200000) (mxm #x3FA #x13) (mxm #x3FB 0)
  (mxm #x48A 64) (mxm #x48B 32) (mxm #x48C #x10001) (mxm #x54E 1)
  (mxm #x3FD (ash 64 16)) (mxm #x3FE (ash 32 16))
  nil)

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (setup)
  ;; Map both a colour target (#x100000) and a depth target (#x200000) to #x2000000000:
  ;; MX-VK-TARGET-FOR-CPU must skip the depth target and present the colour target.
  (gmmu-map #x100000 #x2000000000 16384 0)
  (gmmu-map #x200000 #x2000000000 16384 0)
  (if (/= (present:present-open 64 32 2) 0)
      (progn (host-write-string "SKIP: no Vulkan device") (host-newline))
      (let ((p present:*present*))
        (mxm #x360 (f32-bits 0.25)) (mxm #x361 (f32-bits 0.5))
        (mxm #x362 (f32-bits 0.75)) (mxm #x363 (f32-bits 1.0))
        (mxm #x364 (f32-bits 0.5)) (mxm #x43E 0)
        (mxm #x674 #x3D)
        ;; Case 1: GPU colour render target matched via GMMU translation
        (count-line "gpu-rt show"
                    (mx-show-buffer #x2000000000 64 32 256 3 0 1 0 0 64 32 0 16384))
        (show "gpu target (8,8)" (present:host-vkp-pixel 8 8))
        ;; Case 2: refusals (null cpu, HDR fmt 3, truncated cpu-bytes)
        (count-line "refuse null" (mx-show-buffer 0 64 32 256 1 0 5 0 0 64 32 0 8192))
        (count-line "refuse hdr" (mx-show-buffer #x2000010000 64 32 256 1 0 3 0 0 64 32 0 8192))
        (count-line "refuse short" (mx-show-buffer #x2000010000 64 32 256 1 0 5 0 0 64 32 0 100))
        ;; Case 3: CPU pitch-linear BGRA8888 (fmt 5) -> RGBA8888
        (let ((bgra-base #x2000010000))
          (declare (type (unsigned-byte 64) bgra-base))
          (dotimes (i 2048) (wmem-write 32 (+ bgra-base (* i 4)) #xFF102030))
          (wmem-write 32 (+ bgra-base (* 4 256) (* 4 4)) #xFFA06020)
          (count-line "cpu-bgra show"
                      (mx-show-buffer bgra-base 64 32 256 1 0 5 0 0 64 32 0 8192))
          (show "bgra (4,4)" (present:host-vkp-pixel 4 4))
          (show "bgra (0,0)" (present:host-vkp-pixel 0 0)))
        ;; Case 4: CPU block-linear RGB565 (fmt 4, layout 3, bhl 1) -> RGBA8888
        (let ((bl-base #x2000020000)
              (bl-size (mx-bl-size 128 32 1 1 0)))
          (declare (type (unsigned-byte 64) bl-base) (type (unsigned-byte 32) bl-size))
          (dotimes (i (floor bl-size 4)) (wmem-write 32 (+ bl-base (* i 4)) 0))
          (wmem-write 16 (+ bl-base (mx-bl-offset (* 2 2) 3 0 128 32 1 0)) #xF800)
          (wmem-write 16 (+ bl-base (mx-bl-offset (* 10 2) 5 0 128 32 1 0)) #x07E0)
          (wmem-write 16 (+ bl-base (mx-bl-offset (* 20 2) 7 0 128 32 1 0)) #x001F)
          (count-line "cpu-rgb565-bl show"
                      (mx-show-buffer bl-base 64 32 128 3 1 4 0 0 64 32 0 bl-size))
          (show "rgb565 red (2,3)" (present:host-vkp-pixel 2 3))
          (show "rgb565 green (10,5)" (present:host-vkp-pixel 10 5))
          (show "rgb565 blue (20,7)" (present:host-vkp-pixel 20 7)))
        (count-line "frames" (present:pr-frames p))
        (present:present-close))))
