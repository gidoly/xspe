;; Maxwell render target writeback to guest memory (src/sys/nx/gpudraw.lisp, src/dev/gpu/nvgpu/dma.lisp):
;;
;;   1. Pitch-linear 16x16 A8B8G8R8 (#xD5) target cleared to opaque red (FF0000FF), then read via
;;      Maxwell DMA copy (triggering mx-before-read -> host-vkp-read-image -> guest RAM) without
;;      calling present-frame-end first. Both target RAM and DMA destination read FF0000FF.
;;   2. Block-linear 16x16 A8B8G8R8 (#xD5, bh=0) target cleared to transparent cyan (00FFFF00), then
;;      read via Maxwell block-linear-to-pitch DMA copy and directly via mx-bl-offset in guest RAM.
;;   3. Pitch-linear A8R8G8B8 (#xE6, B8G8R8A8 on host) clear to opaque red -> flushed via
;;      mx-flush-targets, verifying guest byte order matches A8R8G8B8 (FFFF0000).
;;   4. Guest write invalidation via mx-wrote clears dirty state and drops the cached target.

(defpackage :present-mxwriteback-test
  (:use :cl :core :lib :dev.gpu.nvgpu :isa.nvsass)
  (:import-from :dev.gpu.nvgpu #:mx-method-index #:mx-vk-target-at)
  (:export #:main))

(in-package :present-mxwriteback-test)

(defmacro mxi (name &rest idx) (apply #'mx-method-index :3d name idx))
(defun mxm (m v) (mx-3d-method 0 m v 1))
(defun dmm (m v) (maxwell-method 0 4 #xB0B5 m v 1))

(defun show (label x)
  (declare (type (unsigned-byte 32) x))
  (host-write-string label) (host-write-string " ") (host-write-hex x 8) (host-newline))

(defun show-u64 (label x)
  (declare (type (unsigned-byte 64) x))
  (host-write-string label) (host-write-string " ") (host-write-udec x) (host-newline))

(defun gget (gva)
  (declare (type (unsigned-byte 64) gva))
  (wmem-read 32 (gmmu-translate gva)))

(defun gfill (gva words val)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) words val))
  (let ((pa (gmmu-translate gva)))
    (declare (type (unsigned-byte 64) pa))
    (dotimes (i words)
      (wmem-write 32 (+ pa (* 4 i)) val)))
  nil)

(defun clear-target (gva w h fmt mem pitch-or-w r g b a)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) w h fmt mem pitch-or-w)
           (type single-float r g b a))
  (mxm (mxi set-ct-select) 1)
  (mxm #x200 (ldb (byte 8 32) gva))
  (mxm #x201 (ldb (byte 32 0) gva))
  (mxm #x202 pitch-or-w)
  (mxm #x203 h)
  (mxm #x204 fmt)
  (mxm #x205 mem)
  (mxm #x206 1)
  (mxm #x3F8 0) (mxm #x3F9 0) (mxm #x3FA 0) (mxm #x3FB 0)
  (mxm #x48A w) (mxm #x48B h) (mxm #x48C 1) (mxm #x54E 0)
  (mxm #x3FD (ash w 16))
  (mxm #x3FE (ash h 16))
  (mxm #x360 (f32-bits r))
  (mxm #x361 (f32-bits g))
  (mxm #x362 (f32-bits b))
  (mxm #x363 (f32-bits a))
  (mxm #x43E 0)
  (mxm #x674 #x3C)
  nil)

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (maxwell-reset)
  (mx-3d-reset 0)
  ;; #x100000..#x3FFFFF mapped pitch (except #x120000..#x12FFFF block-linear)
  (gmmu-map #x100000 #x2000100000 #x20000 0)
  (gmmu-map #x120000 #x2000120000 #x10000 #xFE)
  (gmmu-map #x130000 #x2000130000 #x200000 0)
  (if (/= (present:present-open 64 32 2) 0)
      (progn (host-write-string "SKIP: no Vulkan device") (host-newline))
      (let ((p present:*present*))
        ;; 1. Pitch-linear 16x16 A8B8G8R8 (#xD5) clear to opaque red -> DMA copy to staging
        (gfill #x100000 256 #xA5A5A5A5)
        (gfill #x300000 256 #xA5A5A5A5)
        (clear-target #x100000 16 16 #xD5 (ash 1 12) 64 1.0 0.0 0.0 1.0)
        (dmm #x100 0) (dmm #x101 #x100000)
        (dmm #x102 0) (dmm #x103 #x300000)
        (dmm #x104 64) (dmm #x105 64)
        (dmm #x106 64) (dmm #x107 16)
        (dmm #xC0 (mxw :dma launch-dma (data-transfer-type non-pipelined)
                       (src-memory-layout pitch) (dst-memory-layout pitch) (multi-line-enable true)))
        (show "pitch ram (0,0)" (gget #x100000))
        (show "pitch dma (0,0)" (gget #x300000))
        (show "pitch dma (15,15)" (gget (+ #x300000 (* 15 64) (* 15 4))))

        ;; 2. Block-linear 16x16 A8B8G8R8 (#xD5, bh=0) clear to transparent cyan -> BL-to-pitch DMA
        (gfill #x120000 512 #xA5A5A5A5)
        (gfill #x310000 256 #xA5A5A5A5)
        (clear-target #x120000 16 16 #xD5 0 16 0.0 1.0 1.0 0.0)
        (dmm #x1CA 0) (dmm #x1CB 64) (dmm #x1CC 16) (dmm #x1CD 1) (dmm #x1CE 0) (dmm #x1CF 0)
        (dmm #x100 0) (dmm #x101 #x120000)
        (dmm #x102 0) (dmm #x103 #x310000)
        (dmm #x104 64) (dmm #x105 64)
        (dmm #x106 64) (dmm #x107 16)
        (dmm #xC0 (mxw :dma launch-dma (data-transfer-type non-pipelined)
                       (src-memory-layout blocklinear) (dst-memory-layout pitch) (multi-line-enable true)))
        (show "bl dma (0,0)" (gget #x310000))
        (show "bl dma (15,15)" (gget (+ #x310000 (* 15 64) (* 15 4))))
        (show "bl ram (5,7)" (gget (+ #x120000 (mx-bl-offset (* 5 4) 7 0 64 16 0 0))))

        ;; 3. Pitch-linear A8R8G8B8 (#xCF, B8G8R8A8 host -> FFFF0000 when opaque red) via mx-flush-targets
        (gfill #x140000 64 #xA5A5A5A5)
        (clear-target #x140000 8 8 #xCF (ash 1 12) 32 1.0 0.0 0.0 1.0)
        (mx-flush-targets)
        (show "bgra ram (0,0)" (gget #x140000))
        (show-u64 "dirty after flush" (present:rtcache-dirty-p))

        ;; 4. Guest write invalidation via mx-wrote drops dirty target cleanly
        (clear-target #x100000 16 16 #xD5 (ash 1 12) 64 0.0 1.0 0.0 1.0)
        (show-u64 "dirty before wrote" (present:rtcache-dirty-p))
        (mx-wrote #x100000 1024)
        (show-u64 "target after wrote" (mx-vk-target-at p #x100000))
        (show-u64 "dirty after wrote" (present:rtcache-dirty-p))
        (show-u64 "rtwb pipe ready" (if (/= present::*rtwbgrv-pipe* 0) 1 0))
        (show-u64 "texrepack pipe ready" (if (/= (present::texrepackgrv-pipeline-of p) 0) 1 0))
        (show-u64 "rtwb gpu dispatches > 0" (if (> present::*present-rtwb-gpu-dispatches* 0) 1 0))
        (present:present-close))))
