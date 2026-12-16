;;;; Vulkan ETC1/ETC2/EAC native host-sampling plans, optional-format pick, and decode fallback.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vk)

(defun etc2-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~S, want ~S~;~]~%" (equal got want) what (equal got want) got want))

(defun etc2-swizzle (code)
  (list (vk-texture-channel code 0)
        (vk-texture-channel code 1)
        (vk-texture-channel code 2)
        (vk-texture-channel code 3)))

(defun etc2-fmt-of (code)
  (case code
    (#x100E0 (vk-format-of #x100E0 :texture))
    (#x100E1 (vk-format-of #x100E1 :texture))
    (#x100E2 (vk-format-of #x100E2 :texture))
    (#x100E3 (vk-format-of #x100E3 :texture))
    (#x100E4 (vk-format-of #x100E4 :texture))
    (#x100E5 (vk-format-of #x100E5 :texture))
    (#x100E6 (vk-format-of #x100E6 :texture))
    (#x100E7 (vk-format-of #x100E7 :texture))
    (otherwise 0)))

(defun etc2-dec-of (code)
  (case code
    (#x100E0 (vk-decode-format-of #x100E0))
    (#x100E1 (vk-decode-format-of #x100E1))
    (#x100E2 (vk-decode-format-of #x100E2))
    (#x100E3 (vk-decode-format-of #x100E3))
    (#x100E4 (vk-decode-format-of #x100E4))
    (#x100E5 (vk-decode-format-of #x100E5))
    (#x100E6 (vk-decode-format-of #x100E6))
    (#x100E7 (vk-decode-format-of #x100E7))
    (otherwise 0)))

(defun etc2-dec-float (code)
  (case code
    (#x100E0 (vk-decode-float-p #x100E0))
    (#x100E1 (vk-decode-float-p #x100E1))
    (#x100E2 (vk-decode-float-p #x100E2))
    (#x100E3 (vk-decode-float-p #x100E3))
    (#x100E4 (vk-decode-float-p #x100E4))
    (#x100E5 (vk-decode-float-p #x100E5))
    (#x100E6 (vk-decode-float-p #x100E6))
    (#x100E7 (vk-decode-float-p #x100E7))
    (otherwise 0)))

(defun etc2-xform (code)
  (case code
    (#x100E0 (vk-format-transform #x100E0 :texture))
    (#x100E1 (vk-format-transform #x100E1 :texture))
    (#x100E2 (vk-format-transform #x100E2 :texture))
    (#x100E3 (vk-format-transform #x100E3 :texture))
    (#x100E4 (vk-format-transform #x100E4 :texture))
    (#x100E5 (vk-format-transform #x100E5 :texture))
    (#x100E6 (vk-format-transform #x100E6 :texture))
    (#x100E7 (vk-format-transform #x100E7 :texture))
    (otherwise 0)))

(defun etc2-hbytes (code)
  (case code
    (#x100E0 (vk-format-host-bytes #x100E0 :texture))
    (#x100E1 (vk-format-host-bytes #x100E1 :texture))
    (#x100E2 (vk-format-host-bytes #x100E2 :texture))
    (#x100E3 (vk-format-host-bytes #x100E3 :texture))
    (#x100E4 (vk-format-host-bytes #x100E4 :texture))
    (#x100E5 (vk-format-host-bytes #x100E5 :texture))
    (#x100E6 (vk-format-host-bytes #x100E6 :texture))
    (#x100E7 (vk-format-host-bytes #x100E7 :texture))
    (otherwise 0)))

(let ((cases
        (list (list "ETC1"          #x100E0 "VK_FORMAT_ETC2_R8G8B8_UNORM_BLOCK"   "VK_FORMAT_ETC2_R8G8B8_SRGB_BLOCK"   8  "VK_FORMAT_R8G8B8A8_UNORM" 0 '(3 4 5 2))
              (list "ETC2_RGB"      #x100E1 "VK_FORMAT_ETC2_R8G8B8_UNORM_BLOCK"   "VK_FORMAT_ETC2_R8G8B8_SRGB_BLOCK"   8  "VK_FORMAT_R8G8B8A8_UNORM" 0 '(3 4 5 2))
              (list "ETC2_RGBA"     #x100E2 "VK_FORMAT_ETC2_R8G8B8A1_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8A1_SRGB_BLOCK" 8  "VK_FORMAT_R8G8B8A8_UNORM" 0 '(3 4 5 6))
              (list "ETC2_EAC_RGBA" #x100E3 "VK_FORMAT_ETC2_R8G8B8A8_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8A8_SRGB_BLOCK" 16 "VK_FORMAT_R8G8B8A8_UNORM" 0 '(3 4 5 6))
              (list "EAC_R11_UNORM" #x100E4 "VK_FORMAT_EAC_R11_UNORM_BLOCK"     nil                                  8  "VK_FORMAT_R32_SFLOAT"     1 '(3 1 1 2))
              (list "EAC_R11_SNORM" #x100E5 "VK_FORMAT_EAC_R11_SNORM_BLOCK"     nil                                  8  "VK_FORMAT_R32_SFLOAT"     1 '(3 1 1 2))
              (list "EAC_RG11_UNORM" #x100E6 "VK_FORMAT_EAC_R11G11_UNORM_BLOCK" nil                                  16 "VK_FORMAT_R32G32_SFLOAT"  1 '(3 4 1 2))
              (list "EAC_RG11_SNORM" #x100E7 "VK_FORMAT_EAC_R11G11_SNORM_BLOCK" nil                                  16 "VK_FORMAT_R32G32_SFLOAT"  1 '(3 4 1 2)))))
  ;; 1. Spec/dynamic mode: optional-format plans + texdec kind for ETC1
  (etc2-check "texdec-kind-of-codec ETC1"
              (present::texdec-kind-of-codec "ETC1")
              present::+texdec-etc2-rgb+)
  (dolist (c cases)
    (destructuring-bind (name code vk-name srgb-name blk-bytes dec-name dec-flt sw) c
      (declare (ignore dec-name dec-flt sw))
      (let* ((gf (core:texfmt-find code))
             (opt (vk-optional-plan gf :texture))
             (vk-code (vk-find-value vk-name))
             (srgb-code (if srgb-name (vk-find-value srgb-name) 0)))
        (etc2-check (concatenate 'string "spec optional " name)
                    (list (and opt (core:tf-name (getf opt :host)))
                          (and opt (getf opt :transform))
                          (etc2-xform code)
                          (etc2-hbytes code))
                    (list vk-name :copy 0 blk-bytes))
        (etc2-check (concatenate 'string "srgb sibling " name)
                    (case vk-code
                      (147 (vk-srgb-format 147))
                      (149 (vk-srgb-format 149))
                      (151 (vk-srgb-format 151))
                      (153 (vk-srgb-format 153))
                      (154 (vk-srgb-format 154))
                      (155 (vk-srgb-format 155))
                      (156 (vk-srgb-format 156))
                      (otherwise 0))
                    srgb-code))))

  ;; 2. Spec/dynamic runtime pick: ETC2 present on device
  (let ((present:*ref-missing-formats* nil))
    (present::present-pick-formats)
    (dolist (c cases)
      (destructuring-bind (name code vk-name srgb-name blk-bytes dec-name dec-flt sw) c
        (declare (ignore srgb-name blk-bytes dec-name dec-flt))
        (etc2-check (concatenate 'string "pick-on " name)
                    (list (etc2-fmt-of code) (etc2-swizzle code))
                    (list (vk-find-value vk-name) sw)))))

  ;; 3. Spec/dynamic runtime pick: ETC2 absent on device (e.g. desktop GPU fallback)
  (let ((present:*ref-missing-formats*
          (mapcar #'vk-find-value
                  '("VK_FORMAT_ETC2_R8G8B8_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8_SRGB_BLOCK"
                    "VK_FORMAT_ETC2_R8G8B8A1_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8A1_SRGB_BLOCK"
                    "VK_FORMAT_ETC2_R8G8B8A8_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8A8_SRGB_BLOCK"
                    "VK_FORMAT_EAC_R11_UNORM_BLOCK" "VK_FORMAT_EAC_R11_SNORM_BLOCK"
                    "VK_FORMAT_EAC_R11G11_UNORM_BLOCK" "VK_FORMAT_EAC_R11G11_SNORM_BLOCK"))))
    (present::present-pick-formats)
    (dolist (c cases)
      (destructuring-bind (name code vk-name srgb-name blk-bytes dec-name dec-flt sw) c
        (declare (ignore vk-name srgb-name blk-bytes))
        (etc2-check (concatenate 'string "pick-off " name)
                    (list (etc2-fmt-of code) (etc2-dec-of code) (etc2-dec-float code) (etc2-swizzle code))
                    (list 0 (vk-find-value dec-name) dec-flt sw)))))

  ;; 4. Device mode WITH ETC2/EAC support: direct vk-plan, no optional plan, no decode plan
  (setf (gethash :model *vk-format-support*) "device")
  (dolist (fn '("VK_FORMAT_ETC2_R8G8B8_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8_SRGB_BLOCK"
                "VK_FORMAT_ETC2_R8G8B8A1_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8A1_SRGB_BLOCK"
                "VK_FORMAT_ETC2_R8G8B8A8_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8A8_SRGB_BLOCK"
                "VK_FORMAT_EAC_R11_UNORM_BLOCK" "VK_FORMAT_EAC_R11_SNORM_BLOCK"
                "VK_FORMAT_EAC_R11G11_UNORM_BLOCK" "VK_FORMAT_EAC_R11G11_SNORM_BLOCK"))
    (setf (gethash fn *vk-format-support*) '(:sampled :filter :transfer-dst :transfer-src)))
  (vk-register-formats)
  (clrhash *vk-plans*)
  (dolist (c cases)
    (destructuring-bind (name code vk-name srgb-name blk-bytes dec-name dec-flt sw) c
      (declare (ignore srgb-name blk-bytes dec-name dec-flt sw))
      (let* ((gf (core:texfmt-find code))
             (pl (vk-plan gf :texture))
             (op (vk-optional-plan gf :texture))
             (dp (vk-decode-plan gf :texture)))
        (etc2-check (concatenate 'string "device-etc2 " name)
                    (list (and pl (core:tf-name (getf pl :host))) op dp)
                    (list vk-name nil nil)))))

  ;; 5. Device mode WITHOUT ETC2/EAC support (e.g. desktop GPU): no vk-plan, no optional plan, decode plan active
  (dolist (fn '("VK_FORMAT_ETC2_R8G8B8_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8_SRGB_BLOCK"
                "VK_FORMAT_ETC2_R8G8B8A1_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8A1_SRGB_BLOCK"
                "VK_FORMAT_ETC2_R8G8B8A8_UNORM_BLOCK" "VK_FORMAT_ETC2_R8G8B8A8_SRGB_BLOCK"
                "VK_FORMAT_EAC_R11_UNORM_BLOCK" "VK_FORMAT_EAC_R11_SNORM_BLOCK"
                "VK_FORMAT_EAC_R11G11_UNORM_BLOCK" "VK_FORMAT_EAC_R11G11_SNORM_BLOCK"))
    (remhash fn *vk-format-support*))
  (vk-register-formats)
  (clrhash *vk-plans*)
  (dolist (c cases)
    (destructuring-bind (name code vk-name srgb-name blk-bytes dec-name dec-flt sw) c
      (declare (ignore vk-name srgb-name blk-bytes dec-flt sw))
      (let* ((gf (core:texfmt-find code))
             (pl (vk-plan gf :texture))
             (op (vk-optional-plan gf :texture))
             (dp (vk-decode-plan gf :texture)))
        (etc2-check (concatenate 'string "device-no-etc2 " name)
                    (list pl op (and dp (core:tf-name (getf dp :host))))
                    (list nil nil dec-name))))))
