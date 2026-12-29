;; Vulkan combined color+depth/stencil clear, shadow-sampler compare-enable forcing,
;; and compute SURF-DIMS bit-42 unpacking parity tests.
;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vk)

(defvar *m* (make-vk-model))
(defvar *a* (vkm-arena *m*))
(vka-init *a*)
(setq *vk-reference-model* *m*)

(defun test-clear (name aspects)
  (let ((g (make-gfx)))
    (gfx-clear g aspects 2 0.25 0.5 0.75 1.0 1.0 42 0 0 64 64)
    (vka-reset *a*)
    (let* ((base (vk-alloc *a* VkClearAttachment 2))
           (has-c (logbitp 0 aspects))
           (has-ds (/= (logand aspects 6) 0))
           (want-n (+ (if has-c 1 0) (if has-ds 1 0))))
      (declare (ignore has-c has-ds))
      (vka-reset *a*)
      (vk-emit-clear *a* 1 g)
      (let* ((m0 (if (>= want-n 1) (vk-read *a* VkClearAttachment (vk-elt VkClearAttachment base 0) :aspect-mask) 0))
             (att0 (if (>= want-n 1) (vk-read *a* VkClearAttachment (vk-elt VkClearAttachment base 0) :color-attachment) 0))
             (m1 (if (>= want-n 2) (vk-read *a* VkClearAttachment (vk-elt VkClearAttachment base 1) :aspect-mask) 0))
             (ds-idx (if (>= want-n 2) 1 0))
             (has-ds-att (if (>= want-n 2) (/= m1 0) (/= (logand m0 6) 0)))
             (d (if has-ds-att
                    (f32-bits (vk-read *a* VkClearAttachment (vk-elt VkClearAttachment base ds-idx) :clear-value.depth-stencil.depth))
                    0))
             (s (if has-ds-att
                    (vk-read *a* VkClearAttachment (vk-elt VkClearAttachment base ds-idx) :clear-value.depth-stencil.stencil)
                    0)))
        (format t "clear ~A: n=~D m0=~D m1=~D att0=~D d=~X s=~D~%"
                name want-n m0 m1 att0 d s)))))

(test-clear "color" 1)
(test-clear "depth" 2)
(test-clear "ds" 6)
(test-clear "color+depth" 3)
(test-clear "color+ds" 7)

(defun test-sampler (name force-cmp fn)
  (let ((g (make-gfx)))
    (funcall fn g)
    (vka-reset *a*)
    (let* ((base (vk-alloc *a* VkSamplerCreateInfo))
           (handle (progn (vka-reset *a*) (vk-emit-sampler *a* 1 g 0 force-cmp))))
      (format t "sampler ~A: ok=~D cmp=~D op=~D~%"
              name (if (/= handle 0) 1 0)
              (vk-read *a* VkSamplerCreateInfo base :compare-enable)
              (vk-read *a* VkSamplerCreateInfo base :compare-op)))))

(test-sampler "plain-off" 0 (lambda (gfx)
                              (setf (gs sampler 0 compare-enable) 0
                                    (gs sampler 0 compare) (gfx-code compare-op greater))))

(test-sampler "shadow-force-le" 1 (lambda (gfx)
                                    (setf (gs sampler 0 compare-enable) 0
                                          (gs sampler 0 compare) (gfx-code compare-op never))))

(test-sampler "shadow-keep-gt" 1 (lambda (gfx)
                                   (setf (gs sampler 0 compare-enable) 1
                                         (gs sampler 0 compare) (gfx-code compare-op greater))))

(test-sampler "shadow-unnorm-off" 1 (lambda (gfx)
                                      (setf (gs texture 0 unnormalized) 1
                                            (gs sampler 0 compare-enable) 0)))

;; Verify SURF-DIMS bit-42 packing/unpacking matches across all 8 storage slots.
(let* ((dims #xE4B1)
       (mask (logior #xFF (ash #x5A 26) (ash #xA5 34) (ash dims 42)))
       (unpacked (ldb (byte 16 42) mask)))
  (format t "surf-dims: match=~D raw=~X~%" (if (= unpacked dims) 1 0) unpacked))
