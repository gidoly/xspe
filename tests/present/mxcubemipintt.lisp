;;;; mxcubemipintt.lisp - reference-model and SPIR-V inspection tests for Switch 1 Vulkan
;;;;   cube textures, mip levels > 0, and integer vertex/target/texture support.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *model* (isa.vk:make-vk-model))
(setq present:*present-arena* (isa.vk:vkm-arena *model*)
      isa.vk:*vk-reference-model* *model*
      *cmi-allow-spec* 1)
(main)

(let ((g (isa.vk:vkm-gfx *model*)))
  (format t "model: clears ~D draws ~D, last draw blend0-enable ~D~%"
          (gfx-clear-serial g) (gfx-draw-serial g) (gfx-ref g blend 0 enable)))

;; Layout helpers: effective mip levels, GM20B block-height shrinking, and layer stride
(let ((bl-pitch nil))
  (format t "mip-helpers: eff-2d ~D eff-clamp ~D eff-pitch ~D bh0 ~D bh1 ~D bh2 ~D stride-2d5 ~D stride-cube1 ~D stride-cube4 ~D~%"
          (gfx-tex-levels 16 16 1 nil 5)
          (gfx-tex-levels 16 16 1 nil 16)
          (if bl-pitch (gfx-tex-levels 16 16 1 nil 5) 1)
          (isel:mxgfx-mip-bh 1 16 0)
          (isel:mxgfx-mip-bh 1 8 1)
          (isel:mxgfx-mip-bh 1 4 2)
          (isel:mxgfx-tex-layer-bytes #x08 16 16 1 5 t 64 1 0 nil nil)
          (isel:mxgfx-tex-layer-bytes #x08 16 16 1 1 t 64 1 0 nil nil)
          (isel:mxgfx-tex-layer-bytes #x08 8 8 1 4 t 32 0 0 nil nil)))

;; SPIR-V integer interface adaptation checks
(flet ((spv-stats (words n)
         (let ((u32-id 0) (i32-id 0) (v4u-id 0) (v4i-id 0)
               (ptr-in-u 0) (ptr-in-i 0) (ptr-out-u 0) (ptr-out-i 0)
               (img-u 0) (img-i 0) (bitcasts 0))
           (loop with at = 5 while (< at n)
                 for w = (aref words at)
                 for len = (ash w -16) for op = (logand w #xFFFF)
                 do (cond
                      ((and (= op (isa.spirv::spv-opcode OpTypeInt)) (= len 4)
                            (= (aref words (+ at 2)) 32))
                       (if (= (aref words (+ at 3)) 0)
                           (setq u32-id (aref words (+ at 1)))
                           (setq i32-id (aref words (+ at 1)))))
                      ((and (= op (isa.spirv::spv-opcode OpTypeVector)) (= len 4)
                            (= (aref words (+ at 3)) 4))
                       (when (= (aref words (+ at 2)) u32-id) (setq v4u-id (aref words (+ at 1))))
                       (when (= (aref words (+ at 2)) i32-id) (setq v4i-id (aref words (+ at 1)))))
                      ((and (= op (isa.spirv::spv-opcode OpTypePointer)) (= len 4))
                       (let ((sc (aref words (+ at 2))) (ty (aref words (+ at 3))))
                         (when (= sc (isa.spirv::spv-enum StorageClass Input))
                           (when (= ty v4u-id) (incf ptr-in-u))
                           (when (= ty v4i-id) (incf ptr-in-i)))
                         (when (= sc (isa.spirv::spv-enum StorageClass Output))
                           (when (= ty v4u-id) (incf ptr-out-u))
                           (when (= ty v4i-id) (incf ptr-out-i)))))
                      ((and (= op (isa.spirv::spv-opcode OpTypeImage)) (>= len 9))
                       (when (= (aref words (+ at 2)) u32-id) (incf img-u))
                       (when (= (aref words (+ at 2)) i32-id) (incf img-i)))
                      ((= op (isa.spirv::spv-opcode OpBitcast))
                       (incf bitcasts)))
                    (incf at len))
           (list (if (/= v4u-id 0) 1 0) ptr-in-u ptr-in-i ptr-out-u ptr-out-i img-u img-i bitcasts))))
  (flet ((translate-at (stage off key)
           (let ((x isa.nvsass::*mx-xl*) (b (+ #x300000 off)))
             (mx-sph-read b dev.gpu.nvgpu::*mx-sph*)
             (setf (isel::mxspv-stage x) stage
                   (isel::mxspv-array-base x) (if (= stage (gfx-code shade-stage vertex)) 0 72)
                   (isel::mxspv-unit-base x) (if (= stage (gfx-code shade-stage vertex)) 16 0)
                   (isel::mxspv-unit-count x) (if (= stage (gfx-code shade-stage vertex)) 4 16)
                   (isel::mxspv-corner-slots x) 0)
             (mx-sph-iface dev.gpu.nvgpu::*mx-sph* stage (isel::mxspv-iface x) (isel::mxspv-in-map x)
                           (isel::mxspv-in-scale x) (isel::mxspv-out-word x) (isel::mxspv-out-reg x))
             (dotimes (i 256)
               (setf (aref (isel::mxspv-code x) i)
                     (logior (dev.gpu.nvgpu::mx-gpu-read32 (+ b 80 (* 8 i)))
                             (ash (dev.gpu.nvgpu::mx-gpu-read32 (+ b 84 (* 8 i))) 32))))
             (setf (aref (isel::mxspv-part-entry x) 0) 0
                   (aref (isel::mxspv-part-end x) 0) 256
                   (isel::mxspv-parts x) 1)
             (let ((n (isel::mxspv-translate-parts x 0)))
               (when (and (/= n 0) (/= key 0))
                 (setq n (dev.gpu.nvgpu::mx-spv-adapt-int (isel::mxspv-sh x) stage key (isel::mxspv-words x) n)))
               n))))
    ;; Cube FS: verify sps-iface recorded dim-cube (3) on unit 0
    (let* ((n (translate-at (gfx-code shade-stage fragment) #x400 0))
           (f (isa.spirv::sps-iface (isel::mxspv-sh isa.nvsass::*mx-xl*))))
      (format t "spv cube fs: ok ~D unit0-dim ~D~%" (if (> n 0) 1 0) (aref (sif-sampler-dim f) 0)))
    ;; Integer VS: attr 1 UINT (nk=1 at bits 2..3), attr 2 SINT (nk=2 at bits 4..5)
    (let* ((n (translate-at (gfx-code shade-stage vertex) #x1000 (logior (ash 1 2) (ash 2 4))))
           (s (spv-stats (isel::mxspv-words isa.nvsass::*mx-xl*) n)))
      (format t "spv int vs: ok ~D v4u ~D in-u ~D in-i ~D bitcasts ~D~%"
              (if (> n 0) 1 0) (nth 0 s) (nth 1 s) (nth 2 s) (nth 7 s)))
    ;; Integer FS target UINT (nk=1 at bits 16..17)
    (let* ((n (translate-at (gfx-code shade-stage fragment) #x1400 (ash 1 16)))
           (s (spv-stats (isel::mxspv-words isa.nvsass::*mx-xl*) n)))
      (format t "spv int fs rt-uint: ok ~D v4u ~D out-u ~D bitcasts ~D~%"
              (if (> n 0) 1 0) (nth 0 s) (nth 3 s) (nth 7 s)))
    ;; Integer FS textures (unit 0 UINT at bits 32..33, unit 1 SINT at bits 34..35) + target SINT (bits 16..17)
    (let* ((n (translate-at (gfx-code shade-stage fragment) #x1800
                            (logior (ash 2 16) (ash 1 32) (ash 2 34))))
           (s (spv-stats (isel::mxspv-words isa.nvsass::*mx-xl*) n)))
      (format t "spv int fs tex+rt: ok ~D v4u ~D out-i ~D img-u ~D img-i ~D bitcasts ~D~%"
              (if (> n 0) 1 0) (nth 0 s) (nth 4 s) (nth 5 s) (nth 6 s) (nth 7 s)))))
