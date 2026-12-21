;;;; s8_depth.lisp - verify stencil-only guest depth targets (e.g. Maxwell S8 / 0x18048)
;;;; are backed by DXGI_FORMAT_D24_UNORM_S8_UINT under DX12.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

;; Register a stencil-only guest depth format matching Maxwell S8 (#x18048).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (deftexfmt test-zt-s8 (:code #x18048 :usage (:depth) :channels (s 0 0 1))
    (8 (s 8 uint)))
  (deftexfmt test-col-s8 (:code #x18049 :usage (:color) :channels (s 0 0 1))
    (8 (s 8 uint))))

(let* ((g (texfmt-find #x18048))
       (p (dx12-plan g :depth))
       (d24s8 (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT")))
  (unless p
    (error "dx12_s8_depth: dx12-plan returned NIL for stencil-only depth format #x18048"))
  (unless (string= (tf-name (getf p :host)) "DXGI_FORMAT_D24_UNORM_S8_UINT")
    (error "dx12_s8_depth: expected host DXGI_FORMAT_D24_UNORM_S8_UINT, got ~A" (tf-name (getf p :host))))
  (unless (eq (getf p :transform) :repack)
    (error "dx12_s8_depth: expected :repack transform, got ~S" (getf p :transform)))
  (unless (integerp (texfmt-cost p))
    (error "dx12_s8_depth: texfmt-cost did not return an integer: ~S" (texfmt-cost p)))
  (unless (= (dx12-format-of #x18048 :depth) d24s8)
    (error "dx12_s8_depth: dx12-format-of #x18048 :depth -> ~D, expected ~D"
           (dx12-format-of #x18048 :depth) d24s8))
  (unless (= (dx12-format-transform #x18048 :depth) 1)
    (error "dx12_s8_depth: dx12-format-transform #x18048 :depth -> ~D, expected 1"
           (dx12-format-transform #x18048 :depth)))
  (unless (= (dx12-format-host-bytes #x18048 :depth) 4)
    (error "dx12_s8_depth: dx12-format-host-bytes #x18048 :depth -> ~D, expected 4"
           (dx12-format-host-bytes #x18048 :depth)))
  (unless (dx12-depth-format-p (dx12-format-of #x18048 :depth))
    (error "dx12_s8_depth: dx12-depth-format-p returned NIL for D24_UNORM_S8_UINT"))
  ;; Verify the condition used by present:present-target-format allows D24_UNORM_S8_UINT
  ;; even when dx12-format-transform is 1 (:repack).
  (let* ((dxf (dx12-format-of #x18048 :depth))
         (ptf (if (or (= (dx12-format-transform #x18048 :depth) 0)
                      (= dxf (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT"))
                      (= dxf (dx12-value "DXGI_FORMAT_D32_FLOAT_S8X24_UINT")))
                  dxf 0)))
    (unless (= ptf d24s8)
      (error "dx12_s8_depth: present-target-format condition returned ~D, expected ~D" ptf d24s8)))
  ;; Stencil-only :color format must NOT fall back to D24_UNORM_S8_UINT.
  (let ((cp (dx12-plan (texfmt-find #x18049) :color)))
    (when (and cp (string= (tf-name (getf cp :host)) "DXGI_FORMAT_D24_UNORM_S8_UINT"))
      (error "dx12_s8_depth: stencil-only :color format unexpectedly fell back to D24_UNORM_S8_UINT")))
  (format t "dx12_s8_depth: PASS (0x18048 -> DXGI_FORMAT_D24_UNORM_S8_UINT (~D), repack, cost ~D)~%"
          d24s8 (texfmt-cost p)))
