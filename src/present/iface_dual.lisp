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
  (export '(+present-unit-sw+ +present-unit-vk+ *present-units*)))

(defconstant +present-unit-sw+ 0 "unit index for the software presenter (:present-sw)")
(defconstant +present-unit-vk+ 1 "unit index for the Vulkan presenter (:present-vk)")
(defparameter *present-units* '(:present-sw :present-vk)
  "ordered list of presenter unit packages bound by iface_dual.lisp")

;;; Bind all :open, :picture, and :raster interface operations to CASE dispatch over (present-sw present-vk)
(define-present-dispatch (present-sw present-vk))
