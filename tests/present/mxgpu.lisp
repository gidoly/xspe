;; The Switch's 3D engine through the presenter (src/sys/nx/gpuvk.lisp): channel 0's registers set by methods, as a
;; pushbuffer would set them, then its clears and a draw. Colour target 0 is A8B8G8R8 (#xD5), block linear, 64 x 32;
;; the depth target Z16 (#x13). The first clear writes colour (0.25 0.5 0.75 1.0) and depth 0.5 to the whole surface
;; clip; the second only red and alpha, to (1.0 0 0 0), in the clear rectangle x 0..31. Vulkan clears every channel,
;; so the presenter draws the second clear with a colour write mask: the left half keeps green and blue. Then a draw
;; of three vertices, which is refused (no translated program: step 9). Lowered with the vulkan resolute
;; (tests/present/gpu.cmake) it prints pixels of target 0's image; in ctil --eval (mxtrace.lisp) the reference device
;; and model.

(defpackage :present-mxgpu-test
  (:use :cl :core :lib :dev.gpu.nvgpu :isa.nvsass)
  (:import-from :dev.gpu.nvgpu #:mx-color-texfmt #:mx-zeta-texfmt #:*mx-vk-unshaded* #:*mx-clears* #:*mx-draws*)
  (:export #:main))

(in-package :present-mxgpu-test)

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
  (mxm #x487 1)                                         ; SET_CT_SELECT: one target, slot 0 takes target 0
  (mxm #x200 0) (mxm #x201 #x100000) (mxm #x202 64) (mxm #x203 32)
  (mxm #x204 #xD5) (mxm #x205 0) (mxm #x206 1)          ; A8B8G8R8, block linear (one GOB high), one layer
  (mxm #x3F8 0) (mxm #x3F9 #x200000) (mxm #x3FA #x13) (mxm #x3FB 0)
  (mxm #x48A 64) (mxm #x48B 32) (mxm #x48C #x10001) (mxm #x54E 1)  ; Z16, 64 x 32, one layer, on
  (mxm #x3FD (ash 64 16)) (mxm #x3FE (ash 32 16))       ; the surface clip
  nil)

(define-entry main "main" ()
  (setup)
  (if (/= (present:present-open 64 32 2) 0)
      (progn (host-write-string "SKIP: no Vulkan device") (host-newline))
      (let ((p present:*present*))
        (show "color format" (present:present-surface-vk-format (mx-color-texfmt #xD5)))
        (show "depth format" (present:present-surface-vk-format (mx-zeta-texfmt #x13)))
        ;; the whole surface: colour and depth (CLEAR_SURFACE Z R G B A)
        (mxm #x360 (f32-bits 0.25)) (mxm #x361 (f32-bits 0.5)) (mxm #x362 (f32-bits 0.75)) (mxm #x363 (f32-bits 1.0))
        (mxm #x364 (f32-bits 0.5)) (mxm #x43E 0)
        (mxm #x674 #x3D)
        ;; the left half, red and alpha only (CLEAR_SURFACE R A), in the clear rectangle
        (mxm #x360 (f32-bits 1.0)) (mxm #x361 0) (mxm #x362 0) (mxm #x363 0)
        (mxm #x35B (ash 32 16)) (mxm #x35C (ash 32 16)) (mxm #x43E #x10)
        (mxm #x674 #x24)
        ;; a draw: three vertices, triangles
        (mxm #x485 (logior (ash 3 16) (ash 4 28)))
        (count-line "clears" (present:pr-clears p))
        (count-line "skipped" (present:pr-skipped p))
        (count-line "unshaded" *mx-vk-unshaded*)
        (count-line "maxwell clears" *mx-clears*)
        (count-line "maxwell draws" *mx-draws*)
        (present:present-frame-end p (present:present-target p #x100000 64 32 (mx-color-texfmt #xD5)))
        (show "masked half (8,8)" (present:host-vkp-pixel 8 8))
        (show "masked half (31,31)" (present:host-vkp-pixel 31 31))
        (show "other half (40,8)" (present:host-vkp-pixel 40 8))
        (present:host-vkp-dump "present.ppm")
        (present:present-close))))
