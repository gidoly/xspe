;;;; present_parity.lisp - verify PS4 display and GCN -> core:grv -> DX12/Metal wiring parity.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs under xspe_eval_test against both the Direct3D 12 presenter (ps4_dx12_parity)
;;;; and the Metal presenter (ps4_mtl_parity). Live macOS Metal hardware execution is
;;;; UNVERIFIED; this test exercises the real DX12 and Metal presenter Lisp layers in
;;;; trace/eval mode: display detiling/presentation routing, PM4 -> core:gfx state
;;;; derivation, and GCN -> core:grv -> DXIL / AIR 2.9 shader lowering.

(in-package :sys.ps4)

(defconstant +pp-fb0+ #x10000000)
(defconstant +pp-fb1+ #x10100000)
(defconstant +pp-cb+  #x10200000)
(defconstant +pp-vs+  #x10300000)
(defconstant +pp-ps+  #x10301000)

(defun pp-emit-shaders ()
  "Assemble a minimal GCN VS (exp pos0) and PS (exp mrt0) into guest memory."
  (setq *at* +pp-vs+)
  (vop1 1 1 +zero+)
  (vop1 1 2 +one+)
  (exp4 12 1 1 1 2 1)
  (endpgm)
  (setq *at* +pp-ps+)
  (vop1 1 2 +one+)
  (vop1 1 3 +zero+)
  (exp4 0 2 3 3 2 1)
  (endpgm))

(defun pp-emit-draw-cb ()
  "Emit a PM4 command buffer programming VS, PS, colour target 0, and a 3-vertex draw -> dwords."
  (setq *at* +pp-cb+)
  (sh #x2C48 (ash +pp-vs+ -8)) (sh #x2C49 0)
  (sh #x2C08 (ash +pp-ps+ -8)) (sh #x2C09 0)
  (ctx #xA318 (ash +pp-fb0+ -8))
  (ctx #xA319 1)
  (ctx #xA31A 3)
  (ctx #xA31C (ash #xA 2))
  (ctx #xA08E #xF)
  (ctx #xA1B3 0)
  (put (pm4-header #x2D 2)) (put 3) (put 0)
  (floor (- *at* +pp-cb+) 4))

(defmacro pp-compile-backend-stages ()
  "Compile the active walked VS and PS via the active presenter's grv backend -> (values vs-bytes ps-bytes)."
  (let* ((dx-compile (find-symbol "PRESENT-DX12-COMPILE-GRV-IFACE" :present))
         (dx-bytes (find-symbol "PRESENT-DX12-GRV-BYTES" :present))
         (dxil-pkg (find-package :isa.dxil))
         (dx-vs (and dxil-pkg (find-symbol "+DXIL-STAGE-VS+" dxil-pkg)))
         (dx-ps (and dxil-pkg (find-symbol "+DXIL-STAGE-PS+" dxil-pkg)))
         (mtl-compile (find-symbol "PRESENT-MTL-COMPILE-GRV-STAGE" :present)))
    (cond
      ((and dx-compile dx-bytes dx-vs dx-ps)
       `(let ((vs-ok (isel:amdgrv-translate *xl* *vs-walk* 0)))
          (assert (= vs-ok 1))
          (let ((vs-ptr (,dx-compile ,dx-vs isel:*amdgrv-iface*))
                (vs-len (,dx-bytes)))
            (assert (> vs-ptr 0))
            (let ((ps-ok (isel:amdgrv-translate *xl* *ps-walk* 0)))
              (assert (= ps-ok 1))
              (let ((ps-ptr (,dx-compile ,dx-ps isel:*amdgrv-iface*))
                    (ps-len (,dx-bytes)))
                (assert (> ps-ptr 0))
                (values vs-len ps-len))))))
      (mtl-compile
       `(let ((vs-ok (isel:amdgrv-translate *xl* *vs-walk* 0)))
          (assert (= vs-ok 1))
          (let ((vs-len (,mtl-compile (gfx-code shade-stage vertex) isel:*amdgrv-iface*)))
            (let ((ps-ok (isel:amdgrv-translate *xl* *ps-walk* 0)))
              (assert (= ps-ok 1))
              (let ((ps-len (,mtl-compile (gfx-code shade-stage fragment) isel:*amdgrv-iface*)))
                (values vs-len ps-len))))))
      (t `(values 0 0)))))

(defmacro pp-with-trace-host (&body body)
  (let* ((dx-rst (find-symbol "PRESENT-DX12-TRACE-RESET" :present))
         (dx-tr (find-symbol "*DX12-TRACE*" :present))
         (mtl-rst (find-symbol "PRESENT-MTL-TRACE-RESET" :present))
         (mtl-pkg (find-package :isa.mtl))
         (mtl-mk (and mtl-pkg (find-symbol "MAKE-MTL-MODEL" mtl-pkg)))
         (mtl-ref (and mtl-pkg (find-symbol "*MTL-REFERENCE-MODEL*" mtl-pkg)))
         (mtl-tr (and mtl-pkg (find-symbol "*MTL-TRACE*" mtl-pkg)))
         (mtl-ar (find-symbol "*PRESENT-ARENA*" :present)))
    (cond
      ((and dx-rst dx-tr)
       `(progn (,dx-rst t) (setq ,dx-tr (list :start)) ,@body))
      ((and mtl-rst mtl-mk mtl-ref mtl-tr mtl-ar)
       `(progn
          (,mtl-rst t)
          (let* ((m (,mtl-mk :arena ,mtl-ar))
                 (,mtl-ref m)
                 (,mtl-tr ,mtl-ar))
            ,@body)))
      (t `(progn ,@body)))))

(defun run-ps4-present-parity ()
  ;; 1. Open the real DX12 or Metal presenter in eval/trace mode and verify display flips
  (pp-with-trace-host
    (assert (= (present:present-open 16 16 2) 0))
    (assert (= (present:pr-open present:*present*) 1))

    ;; Register tiled Display2DThin (A8R8G8B8) and linear (A8B8G8R8) buffers
    (display-register 0 +pp-fb0+ +pf-a8r8g8b8-srgb+ 0 16 16 16)
    (display-register 1 +pp-fb1+ +pf-a8b8g8r8-srgb+ 1 16 16 16)
    (let ((pitch (display-pitch 0)) (rows (display-rows 0)))
      (mem-write 32 (+ +pp-fb0+ (tile-offset 10 32 0 0 pitch rows)) #xFF112233 :le)
      (mem-write 32 (+ +pp-fb0+ (tile-offset 10 32 1 0 pitch rows)) #xFF445566 :le))
    (mem-write 32 +pp-fb1+ #xFFAA5511 :le)
    (mem-write 32 (+ +pp-fb1+ 4) #xFF00CC88 :le)

    ;; Pixel format conversion parity
    (assert (= (display-rgba +pf-a8r8g8b8-srgb+ #xFF112233) #xFF332211))
    (assert (= (display-rgba +pf-a8b8g8r8-srgb+ #xFFAA5511) #xFFAA5511))

    ;; Flip tiled buffer 0, linear buffer 1, and blank out-of-range buffer
    (display-flip 0 42)
    (assert (= *dsp-flips* 1))
    (assert (= *dsp-shown* 1))
    (display-flip 1 43)
    (assert (= *dsp-flips* 2))
    (assert (= *dsp-shown* 2))
    (assert (= (display-show +display-buffers+) 0))
    (assert (= *dsp-shown* 2))

    ;; 2. PM4 submission -> core:gfx + GCN -> amdgrv -> core:grv -> DXIL / AIR 2.9
    (pp-emit-shaders)
    (let ((n (pp-emit-draw-cb)))
      (assert (= (gpu-submit +pp-cb+ n) +lvp-ok+)))
    (assert (= (lvp-draws *lvp*) 1))
    (assert (= (gpu-walk *lvp* *vs-walk* isa.pm4::+spi-shader-pgm-lo-vs+
                         isa.pm4::+spi-shader-user-data-vs-0+) 1))
    (assert (= (gpu-walk *lvp* *ps-walk* isa.pm4::+spi-shader-pgm-lo-ps+
                         isa.pm4::+spi-shader-user-data-ps-0+) 1))
    (multiple-value-bind (vs-bytes ps-bytes) (pp-compile-backend-stages)
      (assert (> vs-bytes 0))
      (assert (> ps-bytes 0))
      (assert (>= (+ (gpu-drawn-count) (gpu-skip-count)) 1))
      (present:present-close)
      (format t "ps4-present-parity: ok vs-ok=~D ps-ok=~D shown=~D draws=~D~%"
              (if (> vs-bytes 0) 1 0) (if (> ps-bytes 0) 1 0)
              *dsp-shown* (lvp-draws *lvp*)))))

(run-ps4-present-parity)
