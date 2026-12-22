;;;; iface_vk.lisp - bind the :present interface package to the :present-vk unit (#3592 step 4).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after XSPE_PRESENT_VK (or its core presenter subset) has been read under
;;;; `--package-alias present=present-vk`, followed by `--package-alias-clear` and
;;;; src/present/iface.lisp.
;;;;
;;;;   - Every operation in :open, :picture, and :raster is bound in :present via
;;;;     (define-present-dispatch (present-vk)) (zero-overhead single-unit macro aliases).
;;;;   - Non-dispatch symbols (state structs/accessors, globals, frame/pipeline helpers,
;;;;     host-vkp-* device layer, sxgrv shader DSL, and replay/vkgfx hooks) are imported
;;;;     from :present-vk and re-exported from :present so callers run unmodified.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :present)
    (defpackage :present (:use :cl :core))))

(in-package :present)

;;; Bind all :open, :picture, and :raster interface operations to :present-vk
(define-present-dispatch (present-vk))

;;; Re-export non-dispatch symbols owned by :present-vk so callers use :present unchanged
(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((vk (find-package :present-vk))
        (cur (find-package :present)))
    (unless vk
      (error "iface_vk.lisp: package PRESENT-VK is not loaded"))
    (dolist (name '(;; presenter state struct, globals, and frame/pass/pipeline helpers (vkstate, frame, picture)
                    "PRESENT" "*PRESENT*" "*PRESENT-ARENA*" "*PRESENT-GFX*"
                    "PR-OPEN" "PR-QUIT" "PR-DEVICE" "PR-LAYOUT" "PR-CB"
                    "PR-UPLOAD" "PR-UPLOAD-BUFFER" "PR-UPLOAD-SIZE"
                    "PR-FRAMES" "PR-UPLOADS" "PR-DRAWS" "PR-CLEARS" "PR-SKIPPED"
                    "PR-ASPECT-W" "PR-ASPECT-H"
                    "PRESENT-FRAME" "PRESENT-FRAME-END" "PRESENT-END-PASS" "PRESENT-PASS"
                    "PRESENT-CLEAR" "PRESENT-PIPELINE" "PRESENT-USE-PIPELINE" "PRESENT-PIPELINE-KEY"
                    "PRESENT-FIT-RECT" "PRESENT-FLUSH" "PRESENT-GPU-OPEN" "PRESENT-GPU-CLOSE"
                    "PRESENT-MAX-IMAGES" "PRESENT-SURFACE-DEPTH-P"
                    "*PRESENT-TRACE*" "*PRESENT-FORMAT-VERBOSE*"
                    ;; sxspr / raster state (raster.lisp, sxspr.lisp)
                    "*RASTER*" "RS-OPEN" "RS-DRAWS" "RS-SKIPPED" "RS-DISPATCHES" "RS-BITS"
                    "+PUT-SPAN-WORDS+" "+PUT-SPAN64-WORDS+"
                    ;; Vulkan device layer helpers (hosts.lisp)
                    "HOST-VKP-OPEN" "HOST-VKP-CLOSE" "HOST-VKP-POLL"
                    "HOST-VKP-DEVICE" "HOST-VKP-PIPELINE-LAYOUT"
                    "HOST-VKP-TITLE" "HOST-VKP-TITLE-FACT" "*REF-TITLE*"
                    "HOST-VKP-VIDEO-MODE" "HOST-VKP-SURFACE-SIZE" "*REF-SURFACE-SIZE*"
                    "HOST-VKP-SHOW-RECT" "HOST-VKP-FRAME-BEGIN" "HOST-VKP-FRAME-END"
                    "HOST-VKP-UPLOAD-BUFFER" "HOST-VKP-UPLOAD-SIZE" "HOST-VKP-UPLOAD-CHUNK"
                    "HOST-VKP-PUT32" "HOST-VKP-GET" "HOST-VKP-WAIT" "HOST-VKP-FLUSH"
                    ;; sxgrv shader DSL exports (when sxgrv.lisp was loaded into :present-vk)
                    "SX" "DEFINE-SX" "DEFINE-SX-PARAMS" "SX-PARAM-INDEX" "PARAM" "UP"
                    "I64" "I32" "SHL" "SHR" "LSR" "CLAMP" "BITS-F32"
                    "F+" "F-" "F*" "F/" "F<" "F<=" "F>" "F>=" "F=" "FMAX" "FABS" "FFLOOR"
                    "FLOOR-I32" "FLOOR-I64"
                    "SX-BEGIN" "SX-END" "SX-GID" "SX-CONST" "SX-PARAM"
                    "SX-MEM-READ" "SX-MEM-WRITE" "SX-MEM-AND" "SX-MEM-OR" "SX-OUT-WRITE"
                    "SX-WHEN-BEGIN" "SX-WHEN-END" "SX-PRIVATE" "SX-LOAD" "SX-STORE"
                    "SX-CTL-IF" "SX-CTL-ELSE" "SX-CTL-END"
                    "SX-LOOP-ENTER" "SX-LOOP-COND" "SX-LOOP-CONT" "SX-LOOP-EXIT"
                    "*SX-MEM-W*" "*SX-MEM-H*" "*SX-MEM-BITS*" "*SX-WROTE-MEM*" "*SX-WROTE-OUT*"
                    "*SX-VK-RASTER*" "*SXG-GROUP-Y-LOG2*" "*SX-IMAGE-IO*"
                    ;; vkgfx / replay layer (when vkgfx.lisp was loaded into :present-vk)
                    "VKGFX" "MAKE-VKGFX" "*VKGFX*"
                    "PRESENT-VKGFX-RESET" "PRESENT-VKGFX-DRAW" "PRESENT-VKGFX-DISPATCH"))
      (let ((sym (find-symbol name vk)))
        (when sym
          (import sym cur)
          (export sym cur))))))
