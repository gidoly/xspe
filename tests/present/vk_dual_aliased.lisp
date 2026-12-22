;;;; vk_dual_aliased.lisp - smoke check for #3592 step 4: unmodified XSPE_PRESENT_SW loaded under
;;;; `--package-alias present=present-sw` AND unmodified Vulkan presenter files loaded under
;;;; `--package-alias present=present-vk` in ONE ctil invocation, followed by
;;;; `--package-alias-clear`, src/present/iface.lisp, and src/present/iface_dual.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present-vk-dual-aliased-test
  (:use :cl :core :present))

(in-package :present-vk-dual-aliased-test)

(defun check (label got expected)
  (if (equal got expected)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, expected ~S" label got expected)))

;;; 1. 3-package coexistence & independent globals (zero symbol collision)
(let ((pkg-iface (find-package :present))
      (pkg-sw (find-package :present-sw))
      (pkg-vk (find-package :present-vk)))
  (check "present package exists" (not (null pkg-iface)) t)
  (check "present-sw package exists" (not (null pkg-sw)) t)
  (check "present-vk package exists" (not (null pkg-vk)) t)
  (check "present /= present-sw" (not (eq pkg-iface pkg-sw)) t)
  (check "present /= present-vk" (not (eq pkg-iface pkg-vk)) t)
  (check "present-sw /= present-vk" (not (eq pkg-sw pkg-vk)) t))

(check "present-sw:*present* and present-vk:*present* are distinct symbols"
       (not (eq 'present-sw:*present* 'present-vk:*present*)) t)
(check "present-sw:*present* and present-vk:*present* are distinct instances"
       (not (eq present-sw:*present* present-vk:*present*)) t)
(check "present-sw:*raster* and present-vk:*raster* are distinct symbols"
       (not (eq 'present-sw:*raster* 'present-vk:*raster*)) t)
(check "present-sw:*raster* and present-vk:*raster* are distinct instances"
       (not (eq present-sw:*raster* present-vk:*raster*)) t)
(check "present:present-open distinct from both unit symbols"
       (and (not (eq 'present:present-open 'present-sw:present-open))
            (not (eq 'present:present-open 'present-vk:present-open))
            (not (eq 'present-sw:present-open 'present-vk:present-open)))
       t)

;;; 2. Planner capability queries across (:present-sw :present-vk)
(check "both units support present-open"
       (present-units-supporting *present-units* 'present-open)
       '(:present-sw :present-vk))
(check "both units support present-picture"
       (present-units-supporting *present-units* 'present-picture)
       '(:present-sw :present-vk))
(check "both units support present-raster-open"
       (present-units-supporting *present-units* 'present-raster-open)
       '(:present-sw :present-vk))
(check "present-sw does not support present-show-image"
       (present-unit-supports-p :present-sw 'present-show-image) nil)
(check "present-sw unsupported reason for present-show-image"
       (present-unit-unsupported-reason :present-sw 'present-show-image) "no form for this")
(check "present-vk supports present-show-image"
       (present-unit-supports-p :present-vk 'present-show-image) t)
(check "present-vk unsupported reason for present-show-image is nil"
       (present-unit-unsupported-reason :present-vk 'present-show-image) nil)
(check "only present-vk supports present-show-image"
       (present-units-supporting *present-units* 'present-show-image)
       '(:present-vk))
(check "both units support present-raster-recs-begin"
       (present-units-supporting *present-units* 'present-raster-recs-begin)
       '(:present-sw :present-vk))
(check "both units support present-raster-hash-rgb"
       (present-units-supporting *present-units* 'present-raster-hash-rgb)
       '(:present-sw :present-vk))

;;; 3. Dispatch :open and :picture to unit 0 (:present-sw) while unit 1 (:present-vk) stays untouched
(setq *present-unit* +present-unit-sw+)
(check "unit 0 present-open offscreen" (present-open 64 64 2) 0)
(check "unit 0 present-sw pr-open = 1" (present-sw:pr-open present-sw:*present*) 1)
(check "unit 1 present-vk pr-open still 0" (present-vk:pr-open present-vk:*present*) 0)
(check "unit 0 present-video-mode" (present-video-mode 64 64 4 3) nil)
(check "unit 0 present-poll" (present-poll) 0)
(check "unit 0 present-picture 4x4" (present-picture 4 4) 1)
(dotimes (i 16)
  (present-picture-put i (wrap 32 (+ #xFF102000 i))))
(check "unit 0 present-show" (present-show) nil)
(check "unit 0 present-sw pr-frames = 1" (present-sw:pr-frames present-sw:*present*) 1)
(check "unit 1 present-vk pr-frames still 0" (present-vk:pr-frames present-vk:*present*) 0)

;; Unsupported op on unit 0 records a clean runtime refusal
(let ((before *present-refused-count*))
  (present-show-image 1)
  (check "unit 0 present-show-image refused" (- *present-refused-count* before) 1)
  (check "refusal reason is no form for this" *present-last-refusal* "no form for this"))

;;; 4. Switch *present-unit* to unit 1 (:present-vk): :open and :picture dispatch to Vulkan unit
(let ((m (isa.vk::make-vk-model)))
  (setq present-vk:*present-arena* (isa.vk::vkm-arena m)
        isa.vk::*vk-reference-model* m))
(setq *present-unit* +present-unit-vk+)
(check "unit 1 present-open offscreen" (present-open 64 64 2) 0)
(check "unit 1 present-vk pr-open = 1" (present-vk:pr-open present-vk:*present*) 1)
(check "unit 0 present-sw pr-open still 1" (present-sw:pr-open present-sw:*present*) 1)
(check "unit 1 present-video-mode 320x240 4:3" (present-video-mode 320 240 4 3) nil)
(check "unit 1 present-vk aspect stored"
       (list (present-vk:pr-aspect-w present-vk:*present*)
             (present-vk:pr-aspect-h present-vk:*present*))
       '(4 3))
(check "unit 1 present-poll" (present-poll) 0)
(check "unit 1 present-picture 4x4" (present-picture 4 4) 1)
(dotimes (i 16)
  (present-picture-put i (wrap 32 (+ #xFF304000 i))))
(check "unit 1 present-show" (present-show) nil)
(check "unit 1 present-vk pr-frames = 1" (present-vk:pr-frames present-vk:*present*) 1)
(check "unit 0 present-sw pr-frames still 1" (present-sw:pr-frames present-sw:*present*) 1)
(check "unit 1 present-show-black" (present-show-black) nil)
(check "unit 1 present-vk pr-frames = 2" (present-vk:pr-frames present-vk:*present*) 2)

;; present-show-image succeeds on unit 1 with zero refusal
(let ((before *present-refused-count*))
  (present-show-image 1)
  (check "unit 1 present-show-image not refused" (- *present-refused-count* before) 0)
  (check "unit 1 present-vk pr-frames = 3" (present-vk:pr-frames present-vk:*present*) 3))

;;; 5. Dispatch :raster ops to unit 0 (:present-sw) and unit 1 (:present-vk) independently
(setq *present-unit* +present-unit-sw+)
(check "unit 0 present-raster-open 64x64" (present-raster-open 64 64) 0)
(check "unit 0 sxspr compiled 4 pipelines into present-sw" present-sw::*swg-npipes* 4)
(check "unit 0 present-sw rs-open = 1" (present-sw:rs-open present-sw:*raster*) 1)
(check "unit 1 present-vk rs-open still 0" (present-vk:rs-open present-vk:*raster*) 0)
(let ((at (present-raster-upload-begin 4 2)))
  (dotimes (i 8)
    (present-raster-put16 (+ at (* i 2)) (wrap 16 (+ #x2340 i))))
  (present-raster-upload 0 0 4 2 at))
(check "unit 0 present-raster-read 4x2" (present-raster-read 0 0 4 2) 0)
(check "unit 0 present-raster-get texel 0" (present-raster-get 0 2) #x2340)
(check "unit 0 present-raster-get texel 7" (present-raster-get 14 2) #x2347)

(setq *present-unit* +present-unit-vk+)
(check "unit 1 present-raster-memory 64x64x16" (present-raster-memory 64 64 16) 0)
(check "unit 1 present-vk *vkr-memory* = 1" present-vk::*vkr-memory* 1)
(check "unit 1 present-vk *vkr-bits* = 16" present-vk::*vkr-bits* 16)
(let ((blk (present-raster-block)))
  (check "unit 1 present-raster-block valid" (not (= blk #xFFFFFFFF)) t)
  (present-raster-put32 blk #xCAFEBABE))
(check "unit 1 present-raster-hashes = 0" (present-raster-hashes) 0)

;;; 6. Close each unit independently via *present-unit*
(setq *present-unit* +present-unit-vk+)
(check "unit 1 present-close" (present-close) nil)
(check "unit 1 present-vk pr-open = 0" (present-vk:pr-open present-vk:*present*) 0)
(check "unit 0 present-sw pr-open still 1" (present-sw:pr-open present-sw:*present*) 1)

(setq *present-unit* +present-unit-sw+)
(check "unit 0 present-close" (present-close) nil)
(check "unit 0 present-sw pr-open = 0" (present-sw:pr-open present-sw:*present*) 0)

(format t "ALL PRESENT_VK_DUAL_ALIASED CHECKS PASSED~%")
