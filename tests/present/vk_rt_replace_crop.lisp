;; Vulkan same-address RT in-place replacement (zero duplicate slot leak)
;; and vkc-crop-rt invalidation on RT free/replace.
;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *rtrep-freed* nil)

(setf (symbol-function 'present-surface-vk-format)
      (lambda (format)
        (if (= format 0) 0 (+ 36 format))))

(setf (symbol-function 'host-vkp-image-free)
      (lambda (img)
        (push img *rtrep-freed*)
        nil))

(let ((p (make-present))
      (c *present-vkcache*))
  (setf (pr-open p) 1)
  (let* ((addr #x10000000)
         (img1 (present-target-layers p addr 1280 720 1 1))
         (s1 (present-target-at p addr)))
    ;; Seed a cached crop entry keyed by img1
    (setf (aref (vkc-crop-image c) 0) 99
          (aref (vkc-crop-rt c) 0) img1
          (aref (vkc-crop-rt-gen c) 0) 1)
    ;; Reuse same address with new dims/format -> must replace in-place & invalidate crop 99
    (let* ((img2 (present-target-layers p addr 640 360 1 1))
           (s2 (present-target-at p addr))
           (crop-after (aref (vkc-crop-image c) 0))
           (rt-after (aref (vkc-crop-rt c) 0))
           (gen-after (aref (vkc-crop-rt-gen c) 0))
           (img3 (present-target-layers p addr 320 180 2 1))
           (s3 (present-target-at p addr))
           (count 0))
      (dotimes (i (present-targets))
        (when (= (aref (pr-target-address p) i) addr)
          (setq count (+ count 1))))
      (format t "slots: s1=~D s2=~D s3=~D same=~D count=~D~%"
              s1 s2 s3 (if (and (= s1 s2) (= s2 s3)) 1 0) count)
      (format t "latest: img=~D w=~D h=~D fmt=~D~%"
              (aref (pr-target-image p) (- s3 1))
              (aref (pr-target-width p) (- s3 1))
              (aref (pr-target-height p) (- s3 1))
              (aref (pr-target-format p) (- s3 1)))
      (format t "crop-invalidated: img=~D rt=~D gen=~D freed-crop=~D freed-old=~D~%"
              crop-after rt-after gen-after
              (if (member 99 *rtrep-freed*) 1 0)
              (if (and (member img1 *rtrep-freed*) (member img2 *rtrep-freed*) (not (member img3 *rtrep-freed*))) 1 0))
      ;; An actively bound depth target (pr-pass-open = 1, pr-pass-depth = img3) must NOT be replaced in-place
      (setf (pr-pass-open p) 1 (pr-pass-depth p) img3)
      (let ((img4 (present-target-layers p addr 160 90 2 1)))
        (format t "depth-busy: kept=~D new=~D~%"
                (if (not (member img3 *rtrep-freed*)) 1 0)
                (if (/= img4 img3) 1 0))))))
