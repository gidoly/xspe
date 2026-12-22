;;;; iface_sw.lisp - bind the :present interface package to the :present-sw unit (#3592 step 3).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after XSPE_PRESENT_SW (and optionally sxgrv.lisp, swgrvraster.lisp, sxspr.lisp) has
;;;; been read under `--package-alias present=present-sw`, followed by `--package-alias-clear`
;;;; and src/present/iface.lisp.
;;;;
;;;;   - Every operation in :open, :picture, and :raster is bound in :present via
;;;;     (define-present-dispatch (present-sw)) (zero-overhead single-unit macro aliases).
;;;;   - Non-dispatch symbols (state structs/accessors, constants, swraster/swshade hooks,
;;;;     vdhosts screen/title helpers, and optional sxgrv shader DSL) are imported from
;;;;     :present-sw and re-exported from :present so callers and pairs run unmodified.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :present)
    (defpackage :present (:use :cl :core))))

(in-package :present)

;;; Bind all :open, :picture, and :raster interface operations to :present-sw
(define-present-dispatch (present-sw))

;;; Re-export non-dispatch symbols owned by :present-sw so callers use :present unchanged
(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((sw (find-package :present-sw))
        (cur (find-package :present)))
    (unless sw
      (error "iface_sw.lisp: package PRESENT-SW is not loaded"))
    (dolist (name '(;; presenter state struct, global, and frame/summary helpers (vdhosts, swframe, swgrvraster)
                    "PRESENT" "*PRESENT*" "PR-OPEN" "PR-FRAMES" "PR-DRAWS" "PR-SKIPPED" "PR-UPLOADS"
                    "PRESENT-FRAME-END" "PRESENT-PAIR-SUMMARY"
                    "PRESENT-RASTER-FLUSH" "PRESENT-RASTER-STATUS" "+PUT-SPAN-WORDS+"
                    ;; sxspr raster state (when loaded)
                    "*RASTER*" "RS-OPEN" "RS-DRAWS" "RS-SKIPPED" "RS-DISPATCHES" "RS-BITS"
                    ;; software rasterizer API (swraster.lisp)
                    "PRESENT-SW-CLEAR" "PRESENT-SW-DRAW" "PRESENT-SW-FLIP" "PRESENT-SW-STATUS"
                    "PRESENT-SW-SURFACE-PIXEL" "PRESENT-SW-WRITE-BACK" "PRESENT-SW-GPU-SHOW-GUEST"
                    "+SW-VARYINGS+" "+SW-TARGETS+"
                    ;; software shading hooks and state (swshade.lisp)
                    "PRESENT-SW-PROGRAM-BEGIN" "PRESENT-SW-VERTEX" "PRESENT-SW-FRAGMENT"
                    "PRESENT-SW-SAMPLE" "PRESENT-SW-SAMPLE-3D"
                    "PRESENT-SW-TEXEL-OFFSET" "PRESENT-SW-TEXEL-OFFSET-3D" "+SW-NO-OFFSET+"
                    "SW-IN-ATTR" "SW-SET-ATTR" "SW-VS-OUT" "SW-FS-IN" "SW-FS-OUT"
                    "SW-FS-X" "SW-FS-Y" "SW-FS-Z" "SW-FS-W" "SW-FS-FACING" "SW-FS-SET-DEPTH"
                    "*SW-VARYING-MASK*" "*SW-VARYING-INTERP*" "*SW-FS-KILLS*" "*SW-FS-WRITES-DEPTH*"
                    "SW-SHADE" "+SW-REASON-COUNT+" "SW-REFUSE"
                    ;; platform screen & title helpers (vdhosts.lisp)
                    "HOST-SCR-OPEN" "HOST-SCR-BEGIN" "HOST-SCR-PUT" "HOST-SCR-SHOW"
                    "HOST-SCR-POLL" "HOST-SCR-DUMP" "HOST-SCR-CLOSE"
                    "HOST-VKP-TITLE" "HOST-VKP-TITLE-FACT"
                    ;; sxgrv shader DSL exports (when sxgrv.lisp was loaded into :present-sw)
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
                    "*SX-VK-RASTER*" "*SXG-GROUP-Y-LOG2*" "*SX-IMAGE-IO*"))
      (let ((sym (find-symbol name sw)))
        (when sym
          (import sym cur)
          (export sym cur))))
    ;; Internal diagnostic symbols referenced via present::* by unmodified SW tests
    (dolist (name '("*SWG-NPIPES*" "*SWG-OUT*" "*SWG-LAST-OUT-OFF*"
                    "*SW-REASON-N*" "+SW-R-TEXTURE-RECT+"))
      (let ((sym (find-symbol name sw)))
        (when sym
          (import sym cur))))))
