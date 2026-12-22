;;;; iface_dual.lisp - bind :present to dual-unit dispatch over (:present-sw :present-vk) (#3592 step 4).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after:
;;;;   1. XSPE_PRESENT_SW (+ optional sxgrv.lisp, swgrvraster.lisp, sxspr.lisp) under
;;;;      `--package-alias present=present-sw`
;;;;   2. XSPE_PRESENT_VK (or its core presenter subset) under
;;;;      `--package-alias present=present-vk`
;;;;   3. `--package-alias-clear`
;;;;   4. src/present/iface.lisp
;;;;
;;;; Unit 0 is :present-sw (+present-unit-sw+); unit 1 is :present-vk (+present-unit-vk+).
;;;; Both units coexist in the same image with independent *present* / *raster* globals and
;;;; zero symbol collisions; switching *present-unit* dispatches :open, :picture, and :raster
;;;; operations to the selected unit (or records a clean "no form for this" refusal when the
;;;; selected unit does not implement an operation).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :present)
    (defpackage :present (:use :cl :core)))
  (unless (find-package :present-sw)
    (error "iface_dual.lisp: package PRESENT-SW is not loaded"))
  (unless (find-package :present-vk)
    (error "iface_dual.lisp: package PRESENT-VK is not loaded")))

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+put-span-words+ +present-unit-sw+ +present-unit-vk+ *present-units*
            present-select-unit present-select-unit-name present-active-unit-name
            present-select-fastest-unit present-open-selected present-finish-frame)))

(defconstant +put-span-words+ 262144 "maximum u32 span words copied in one call (matching hosts.lisp)")
(defconstant +present-unit-sw+ 0 "unit index for the software presenter (:present-sw)")
(defconstant +present-unit-vk+ 1 "unit index for the Vulkan presenter (:present-vk)")
(setq *present-units* '(:present-sw :present-vk))

;;; Bind all :open, :picture, and :raster interface operations to CASE dispatch over (present-sw present-vk)
(define-present-dispatch (present-sw present-vk))

;;; ---- startup unit selection (#3592 step 5: only the chosen unit opens a window) ------------------

(defun present-select-unit (unit)
  "Select the active presenter unit index (0 = :present-sw, 1 = :present-vk) before opening -> 0 or -1."
  (declare (type u8 unit))
  (cond ((or (= unit +present-unit-sw+) (= unit +present-unit-vk+))
         (setq *present-unit* unit)
         0)
        (t
         (present-refuse unit "present-select-unit")
         -1)))

(defun present-select-unit-name (name)
  "Select the active presenter unit by name (\"sw\" / :sw / :present-sw or \"vk\" / :vk / :present-vk) -> 0 or -1."
  (let ((s (string-downcase (string name))))
    (cond ((or (string= s "sw") (string= s "present-sw"))
           (present-select-unit +present-unit-sw+))
          ((or (string= s "vk") (string= s "vulkan") (string= s "present-vk"))
           (present-select-unit +present-unit-vk+))
          (t
           (present-refuse *present-unit* "present-select-unit-name")
           -1))))

(defun present-active-unit-name ()
  "Return the package keyword of the currently selected presenter unit (:present-sw or :present-vk)."
  (case *present-unit*
    (0 :present-sw)
    (1 :present-vk)
    (otherwise :unknown)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun present-select-fastest-unit (&optional op-or-family)
    "Choose and select the fastest supporting unit in *PRESENT-UNITS* for OP-OR-FAMILY -> unit index or -1."
    (let ((best (present-choose-fastest-unit op-or-family *present-units*)))
      (if (>= best 0)
          (progn
            (present-select-unit best)
            best)
          -1))))

(defun present-open-selected (width height mode)
  "Open only the currently selected presenter unit (never opening any other unit's window) -> 0 or negative."
  (declare (type u32 width height mode))
  (present-open width height mode))

(defun present-finish-frame (image)
  "End the active frame on the currently selected presenter unit with IMAGE.
   Zero timing overhead when *PRESENT-TIMING-ENABLED* is 0; records elapsed time when enabled."
  (declare (type u32 image))
  (case *present-unit*
    (0 (with-present-unit-timing (+present-unit-sw+ :gpu-p t)
         (present-sw:present-frame-end present-sw:*present* image)))
    (1 (with-present-unit-timing (+present-unit-vk+ :gpu-p t)
         (present-vk:present-frame-end present-vk:*present* image)))
    (otherwise (present-refuse *present-unit* "present-finish-frame") nil)))
