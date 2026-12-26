;;;; bl_ds_stencil_upload.lisp - bit-exact parity tests for mx-put-stencil-slice & mx-put-ds-repack-slice.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defparameter *test-out8* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *test-ref8* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *test-out32* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *test-ref32* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))

(defun test-put8 (off val)
  (declare (type (unsigned-byte 32) off val))
  (setf (aref *test-out8* off) (logand val #xFF))
  nil)

(defun test-put32 (off val)
  (declare (type (unsigned-byte 32) off val))
  (setf (aref *test-out32* (ash off -2)) (logand val #xFFFFFFFF))
  nil)

(defun ref-stencil-slice (sat level-gva x0 y0 z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd st-off lin-y0)
  (declare (type (unsigned-byte 32) sat x0 y0 z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd st-off lin-y0)
           (type (unsigned-byte 64) level-gva))
  (dotimes (zi batch-d)
    (dotimes (yi lh)
      (dotimes (xi lw)
        (let* ((gx (+ x0 xi))
               (gy (+ y0 yi))
               (ly (+ lin-y0 yi))
               (gz (+ z0 zi))
               (va (wrap 64 (+ (if (/= bl 0)
                                   (wrap 64 (+ level-gva (mx-bl-offset (* gx gbytes) gy gz lwb lrows lbh lbd)))
                                   (wrap 64 (+ level-gva
                                               (* (the (unsigned-byte 64) gz) lpitch lrows)
                                               (* (the (unsigned-byte 64) ly) lpitch)
                                               (* (the (unsigned-byte 64) gx) gbytes))))
                               st-off)))
               (uo (wrap 32 (+ sat (* zi lw lh) (* yi lw) xi))))
          (declare (type (unsigned-byte 32) gx gy ly gz uo) (type (unsigned-byte 64) va))
          (setf (aref *test-ref8* uo) (isel:mxgfx-read8 va))))))
  nil)

(defun ref-ds-repack-slice (at level-gva x0 y0 z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd comps)
  (declare (type (unsigned-byte 32) at x0 y0 z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd comps)
           (type (unsigned-byte 64) level-gva))
  (dotimes (zi batch-d)
    (dotimes (yi lh)
      (dotimes (xi lw)
        (let* ((gx (+ x0 xi))
               (gy (+ y0 yi))
               (gz (+ z0 zi))
               (va (if (/= bl 0)
                       (wrap 64 (+ level-gva (mx-bl-offset (* gx gbytes) gy gz lwb lrows lbh lbd)))
                       (wrap 64 (+ level-gva
                                   (* (the (unsigned-byte 64) gz) lpitch lrows)
                                   (* (the (unsigned-byte 64) gy) lpitch)
                                   (* (the (unsigned-byte 64) gx) gbytes)))))
               (uo (wrap 32 (+ at (* zi lw lh 4) (* yi lw 4) (* xi 4)))))
          (declare (type (unsigned-byte 32) gx gy gz uo) (type (unsigned-byte 64) va))
          (setf (aref *test-ref32* (ash uo -2))
                (isel:mxgfx-ds-repack-bits comps (isel:mxgfx-read32 va)))))))
  nil)

(defun check-stencil-case (label sat level-gva x0 y0 z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd st-off lin-y0)
  (let ((n (* batch-d lw lh)))
    (dotimes (i (+ sat n))
      (setf (aref *test-out8* i) #xAA
            (aref *test-ref8* i) #x55))
    (ref-stencil-slice sat level-gva x0 y0 z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd st-off lin-y0)
    (mx-put-stencil-slice test-put8 sat level-gva x0 y0 z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd st-off lin-y0)
    (let ((mismatches 0)
          (nonzero 0))
      (dotimes (i n)
        (let ((a (aref *test-out8* (+ sat i)))
              (b (aref *test-ref8* (+ sat i))))
          (when (/= a 0) (setq nonzero (+ nonzero 1)))
          (unless (= a b)
            (setq mismatches (+ mismatches 1)))))
      (format t "stencil ~A: n=~D nz=~D err=~D~%" label n nonzero mismatches)))
  nil)

(defun check-repack-case (label at level-gva x0 y0 z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd comps)
  (let ((n (* batch-d lw lh))
        (base (ash at -2)))
    (dotimes (i (+ base n))
      (setf (aref *test-out32* i) #xAAAAAAAA
            (aref *test-ref32* i) #x55555555))
    (ref-ds-repack-slice at level-gva x0 y0 z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd comps)
    (mx-put-ds-repack-slice test-put32 at level-gva x0 y0 z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd comps)
    (let ((mismatches 0)
          (nonzero 0))
      (dotimes (i n)
        (let ((a (aref *test-out32* (+ base i)))
              (b (aref *test-ref32* (+ base i))))
          (when (/= a 0) (setq nonzero (+ nonzero 1)))
          (unless (= a b)
            (setq mismatches (+ mismatches 1)))))
      (format t "repack ~A: n=~D nz=~D err=~D~%" label n nonzero mismatches)))
  nil)

(defun test-bl-ds-stencil-upload ()
  ;; Fill backing WMEM with non-zero deterministic pattern at PA #x10000..#x35000
  (dotimes (i #x25000)
    (wmem-write 8 (+ #x10000 i) (logior 1 (logand (+ (* i 37) (ash i -7) 13) #xFF))))

  (gmmu-reset)
  ;; Contiguous 128 KiB mapped region at GVA #x10000000 -> PA #x10000
  (gmmu-map #x10000000 #x10000 #x20000 0)
  ;; Sparse region at GVA #x20000000: page 0 mapped, page 1 UNMAPPED, page 2 mapped, page 3 UNMAPPED, page 4 mapped
  (gmmu-map #x20000000 #x30000 #x1000 0)
  (gmmu-map #x20002000 #x32000 #x1000 0)
  (gmmu-map #x20004000 #x34000 #x1000 0)

  ;; 1. D24S8 (gbytes=4, st-off=3) block-linear across bh=0,1,2, aligned & odd widths, multi-slice z0=1
  (check-stencil-case "d24s8-bl-bh0-aligned" 0 #x10000000 0 0 0 1 16 10 4 64 10 64 1 0 0 3 0)
  (check-stencil-case "d24s8-bl-bh1-odd" 17 #x10000000 0 0 1 2 13 11 4 64 16 64 1 1 0 3 0)
  (check-stencil-case "d24s8-bl-bh2-subrect-al" 0 #x10000000 4 3 0 1 12 9 4 128 16 128 1 2 0 3 3)
  (check-stencil-case "d24s8-bl-bh1-subrect-un" 0 #x10000000 1 3 0 1 13 7 4 128 16 128 1 1 0 3 3)

  ;; 2. S8D24 (gbytes=4, st-off=0) block-linear sub-rects
  (check-stencil-case "s8d24-bl-bh1-subrect-al" 0 #x10000000 4 2 0 1 12 8 4 128 16 128 1 1 0 0 2)
  (check-stencil-case "s8d24-bl-bh1-subrect-un" 0 #x10000000 3 2 0 1 11 8 4 128 16 128 1 1 0 0 2)

  ;; 3. D32FS8 (gbytes=8, st-off=4) block-linear aligned & odd/unaligned
  (check-stencil-case "d32fs8-bl-bh1-al" 0 #x10000000 2 1 0 1 10 9 8 128 16 128 1 1 0 4 1)
  (check-stencil-case "d32fs8-bl-bh2-un" 5 #x10000000 1 2 0 1 7 9 8 128 16 128 1 2 0 4 2)

  ;; 4. Linear layout: DX12 (lin-y0=y0) and Vulkan gather-band (lin-y0=0)
  (check-stencil-case "d24s8-lin-dx12" 0 #x10000000 3 2 0 1 11 6 4 64 12 80 0 0 0 3 2)
  (check-stencil-case "d24s8-lin-vk-band" 0 #x10000000 3 5 0 1 11 6 4 64 12 80 0 0 0 3 0)
  (check-stencil-case "d32fs8-lin-vk-band" 0 #x10000000 1 4 0 1 9 5 8 128 12 160 0 0 0 4 0)

  ;; 5. Unaligned base GVA (must bypass 16B GOB fast strip and stay bit-exact)
  (check-stencil-case "d24s8-unaligned-gva4" 0 #x10000004 0 0 0 1 16 8 4 64 8 64 1 1 0 3 0)
  (check-stencil-case "d32fs8-unaligned-gva1" 0 #x10000001 0 0 0 1 10 8 8 128 8 128 1 1 0 4 0)

  ;; 6. Unmapped GMMU pages mid-surface (must output 0 on unmapped pages & never cache zero PA)
  (check-stencil-case "d24s8-sparse-pages" 0 #x20000000 0 0 0 1 64 32 4 256 32 256 1 1 0 3 0)
  (check-stencil-case "d32fs8-sparse-pages" 0 #x20000000 0 0 0 1 32 32 8 256 32 256 1 1 0 4 0)

  ;; 7. mx-put-ds-repack-slice: Z24S8 (#x2A) & S8Z24 (#x29), aligned/odd/subrect/linear/unaligned/sparse
  (check-repack-case "z24s8-bl-bh1-al" 0 #x10000000 0 0 0 1 16 10 4 64 10 64 1 1 0 #x2A)
  (check-repack-case "s8z24-bl-bh2-odd" 16 #x10000000 4 3 1 2 13 9 4 128 16 128 1 2 0 #x29)
  (check-repack-case "z24s8-bl-unaligned-x0" 0 #x10000000 1 2 0 1 11 7 4 128 16 128 1 1 0 #x2A)
  (check-repack-case "s8z24-lin" 0 #x10000000 2 3 0 1 11 6 4 64 12 80 0 0 0 #x29)
  (check-repack-case "z24s8-unaligned-gva1" 0 #x10000001 0 0 0 1 12 6 4 64 8 64 1 1 0 #x2A)
  (check-repack-case "s8z24-sparse-pages" 0 #x20000000 0 0 0 1 64 32 4 256 32 256 1 1 0 #x29))

(test-bl-ds-stencil-upload)
