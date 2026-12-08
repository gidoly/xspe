;; Host padding fields ("X", as in VK_FORMAT_X8_D24_UNORM_PACK32 and VK_FORMAT_D24_UNORM_S8_UINT)
;; must not be matched by TEXFMT-CANDIDATES as writable/readable colour channels, while depth-only
;; guest formats still match the host D field via :copy and swizzle cleanly.
(in-package :core)

(deftexfmt test-host-x8d24 (:code #x1FF10 :host t :props (:endian :little))
  (32 (x 8 unorm) (d 24 unorm)))

(deftexfmt test-host-rg32f (:code #x1FF11 :host t :props (:endian :little))
  (32 (r 32 sfloat)) (32 (g 32 sfloat)))

(deftexfmt test-guest-g8r24 (:code #x1FF12 :usage (:texture) :props (:endian :little))
  (32 (g 8 unorm) (r 24 unorm)))

(deftexfmt test-guest-d24 (:code #x1FF13 :usage (:depth :texture) :props (:endian :little))
  (32 (x 8 uint) (d 24 unorm)))

(let* ((hx (texfmt-find 'test-host-x8d24))
       (hf (texfmt-find 'test-host-rg32f))
       (gg (texfmt-find 'test-guest-g8r24))
       (gd (texfmt-find 'test-guest-d24))
       (px (texfmt-plan gg hx :swizzle t))
       (ps (texfmt-select gg (list hx hf) :swizzle t))
       (pd (texfmt-plan gd hx :swizzle t)))
  (format t "g8r24 on x8d24: ~A~%" (if px (tf-name (getf px :host)) "nil"))
  (format t "g8r24 selected: ~A ~S swizzle ~S~%"
          (tf-name (getf ps :host)) (getf ps :transform) (texfmt-swizzle gg ps))
  (format t "d24 on x8d24: ~A ~S swizzle ~S~%"
          (tf-name (getf pd :host)) (getf pd :transform) (texfmt-swizzle gd pd)))
