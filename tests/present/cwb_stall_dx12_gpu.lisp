;;;; cwb_stall_dx12_gpu.lisp - Live RTX 4090 D3D12 parity test for Shared VK+DX12 CWB Stall Elimination:
;;;;   1. 1-sided gfx-win-wb GPU DMA: src-resident -> fresh dst CWB slice (respecting *present-dx12-ro-floor*),
;;;;      and dst-resident <- upload src.
;;;;   2. Multi-layer (2 layers), multi-mip (2 levels), and BC1 block-compressed present-dx12-tex-cwb-copy.
;;;;   3. Real dispatch-batch profiling in prof.lisp (4 dispatches in 1 open batch -> dispatches=4, batches=1).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(define-dx12-detile test-cwb-dx12-detile dev.gpu.nvgpu:mx-bl-offset 4 t)

(declaim (type (simple-array (unsigned-byte 32) (16)) *cwb-dx12-guest*))
(defvar *cwb-dx12-guest* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))

(defun present-guest-put (at address bytes)
  "Test guest memory hook for 1-sided upload-to-CWB DMA at VA #x300000 (64B) and #x301000 (5B)."
  (declare (type u32 at bytes) (type u64 address))
  (when (and (= address #x300000) (= bytes 64))
    (dotimes (i 16)
      (present-put32 (wrap 32 (+ at (* 4 i))) (aref *cwb-dx12-guest* i)))
    (return-from present-guest-put 1))
  (when (and (= address #x301000) (= bytes 5))
    (present-put32 at #x44332211)
    (present-put32 (wrap 32 (+ at 4)) #x00000055)
    (return-from present-guest-put 1))
  0)

(define-entry main "main" ()
  (when (/= (present-open 64 64 2) 0)
    (return-from main 1))
  (let ((p *present*)
        (mismatches 0))
    (declare (type u32 mismatches))
    ;; Part 1A: 1-sided DMA (src resident in gfx-win-wb, dst not -> fresh u1 SSBO slice respecting ro-floor)
    (present-frame p)
    (gfx-win-wb-reset)
    (let ((up0 (present-reserve-upload p 64 16 0)))
      (declare (type u32 up0))
      (if (= up0 #xFFFFFFFF)
          (setq mismatches (+ mismatches 1))
          (progn
            (dotimes (i 16)
              (present-put32 (wrap 32 (+ up0 (* 4 i))) (logior #xA5000000 i)))
            (host-dx12p-bind-uav-u1 0 up0 64)
            (gfx-win-wb-set-next-word 64)
            (gfx-win-wb-record #x200000 64 0)
            ;; Negative gate: tight *present-dx12-ro-floor* must refuse allocation cleanly.
            (let ((saved-act (pros-active *present-ro-ssbo*))
                  (saved-fl *present-dx12-ro-floor*))
              (setf (pros-active *present-ro-ssbo*) 1)
              (setq *present-dx12-ro-floor* 64)
              (when (/= (present-dx12-dma-copy-to-new-cwb p #x200000 #x220000 64) #xFFFFFFFF)
                (setq mismatches (+ mismatches 1)))
              (setf (pros-active *present-ro-ssbo*) saved-act)
              (setq *present-dx12-ro-floor* saved-fl))
            ;; Positive path: fresh slice allocated & copied GPU->GPU.
            (let ((dst-goff (present-dx12-dma-copy-to-new-cwb p #x200000 #x210000 64)))
              (declare (type u32 dst-goff))
              (when (or (= dst-goff #xFFFFFFFF)
                        (/= (gfx-win-wb-locate #x210000 64) dst-goff))
                (setq mismatches (+ mismatches 1)))))))
    ;; Part 1B: 1-sided DMA (dst resident in gfx-win-wb, src not -> upload ring -> SSBO dst)
    (dotimes (i 16)
      (setf (aref *cwb-dx12-guest* i) (logior #x5A000000 i)))
    (when (= (present-dx12-dma-upload-to-cwb p #x300000 #x200000 64) 0)
      (setq mismatches (+ mismatches 1)))
    ;; Part 1C: Non-4B-aligned 5-byte upload-to-cwb into #x210000 must preserve adjacent bytes [5..7]!
    (when (= (present-dx12-dma-upload-to-cwb p #x301000 #x210000 5) 0)
      (setq mismatches (+ mismatches 1)))
    ;; Flush both windows and verify exact GPU-written words
    (let ((wb-base (present-dx12-flush-win-wb p)))
      (declare (type u32 wb-base))
      (if (= wb-base #xFFFFFFFF)
          (setq mismatches (+ mismatches 1))
          (let ((o0 (gfx-win-wb-pack-off 0))
                (o1 (gfx-win-wb-pack-off 1)))
            (declare (type u32 o0 o1))
            (dotimes (i 16)
              (when (/= (host-dx12p-get (wrap 32 (+ o0 (* 4 i))) 4) (logior #x5A000000 i))
                (setq mismatches (+ mismatches 1))))
            (when (/= (host-dx12p-get o1 4) #x44332211)
              (setq mismatches (+ mismatches 1)))
            (when (/= (host-dx12p-get (wrap 32 (+ o1 4)) 4) #xA5000055)
              (setq mismatches (+ mismatches 1)))
            (loop for i from 2 below 16 do
              (when (/= (host-dx12p-get (wrap 32 (+ o1 (* 4 i))) 4) (logior #xA5000000 i))
                (setq mismatches (+ mismatches 1)))))))
    (gfx-win-wb-reset)

    ;; Part 2: Multi-layer (2 layers) + multi-mip (2 levels) RGBA8 and 2-mip BC1 block-linear tex-cwb-copy
    (present-frame p)
    (let ((dpso (test-cwb-dx12-detile-pso)))
      (declare (type u64 dpso))
      (if (= dpso 0)
          (setq mismatches (+ mismatches 1))
          (progn
            ;; 2A: 2-layer, 2-mip 8x8 RGBA8 + live pixel readback + 1-mip vs 2-mip slot separation
            (let ((up1 (present-reserve-upload p 2048 16 0)))
              (declare (type u32 up1))
              (if (= up1 #xFFFFFFFF)
                  (setq mismatches (+ mismatches 1))
                  (progn
                    (dotimes (w 512)
                      (present-put32 (wrap 32 (+ up1 (* 4 w))) (if (< w 256) #xFF0000FF #xFF00FF00)))
                    (host-dx12p-bind-uav-u1 0 up1 2048)
                    (gfx-win-wb-set-next-word 512)
                    (gfx-win-wb-record #x400000 2048 0)
                    (let ((img1 (present-dx12-tex-cwb-copy p #x400000 1 28 4 8 8 1 0 0 0 1024 1
                                                           1 1 0 0 dpso 2 1 512 1 1))
                          (img2 (present-dx12-tex-cwb-copy p #x400000 1 28 4 8 8 1 0 0 0 2048 2
                                                           1 1 0 0 dpso 2 2 1024 1 1)))
                      (declare (type u32 img1 img2))
                      (when (or (= img1 0) (= img2 0) (= img1 img2))
                        (setq mismatches (+ mismatches 1)))
                      (when (/= img2 0)
                        (present-read-rect-enqueue p img2 0 0 8 8 0 4 0)
                        (present-read-flush-wait p)
                        (when (/= (host-dx12p-get 0 4) #xFF0000FF)
                          (setq mismatches (+ mismatches 1))))))))
            ;; 2B: Non-multiple-of-4 6x6 BC1_UNORM (DXGI_FORMAT=71, 2 mips: 6x6 -> 3x3)
            (present-frame p)
            (let ((up2 (present-reserve-upload p 1024 16 0)))
              (declare (type u32 up2))
              (if (= up2 #xFFFFFFFF)
                  (setq mismatches (+ mismatches 1))
                  (progn
                    (dotimes (w 256)
                      (present-put32 (wrap 32 (+ up2 (* 4 w))) #x0000F800))
                    (host-dx12p-bind-uav-u1 2048 up2 1024)
                    (gfx-win-wb-set-next-word 768)
                    (gfx-win-wb-record #x500000 1024 2048)
                    (let ((img (present-dx12-tex-cwb-copy p #x500000 2 71 8 6 6 1 0 0 0 1024 3
                                                          1 1 0 0 dpso 1 2 1024 4 4)))
                      (declare (type u32 img))
                      (when (= img 0)
                        (setq mismatches (+ mismatches 1))))))))))
    (present-flush p)
    (present-wait 0)
    (gfx-win-wb-reset)

    ;; Part 3: Real dispatch-batch profiling in prof.lisp
    (present-frame p)
    (setq lib:*prof-enabled* 1
          lib:*prof-dispatches* 0
          lib:*prof-dispatch-batches* 0
          *prof-batch-dispatches* 0)
    (maybe-prof-dispatch)
    (maybe-prof-dispatch)
    (maybe-prof-dispatch)
    (maybe-prof-dispatch)
    (when (/= lib:*prof-dispatches* 0)
      (setq mismatches (+ mismatches 1)))
    (present-flush p)
    (when (or (/= lib:*prof-dispatches* 4)
              (/= lib:*prof-dispatch-batches* 1)
              (/= *prof-batch-dispatches* 0))
      (setq mismatches (+ mismatches 1)))
    (setq lib:*prof-enabled* 0)

    (let ((errs (present-debug-errors)))
      (declare (type s32 errs))
      (present-close)
      (host-write-string "PASS: present_cwb_stall_dx12_gpu errs=")
      (host-write-dec errs)
      (host-write-string " mismatches=")
      (host-write-dec mismatches)
      (host-newline)
      (if (and (= errs 0) (= mismatches 0)) 0 1))))
