;;;; dx12_detile_grv.lisp - Verify shared detilebody.lisp (mx-bl-offset) lowers cleanly through grvdxil cs_6_0
;;;; and dispatches through DX12 detile staging with 256B out-pitch alignment and oversized CPU fallback.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *td-fail* 0)
(defun td-check (name got want)
  (unless (equal got want)
    (setq *td-fail* (+ *td-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(define-dx12-detile test-mx-bl-detile dev.gpu.nvgpu:mx-bl-offset 4 t)

(defun run-dx12-detile-grv-test ()
  (assert (= (present-open 64 64 2) 0))
  (let ((p *present*))
    ;; 1. Verify grvdxil lowers mx-bl-offset detilebody with zero refusals.
    (detile-begin)
    (test-mx-bl-detile-body)
    (sxg-end)
    (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
    (let ((len (isel:grvdxil-compile-stage +dxil-stage-cs+)))
      (td-check "grvdxil why=0" isel:*grvdxil-why* 0)
      (td-check "grvdxil bytes>0" (> len 0) t)
      (format t "grvdxil mx-bl-offset cs_6_0: ~D bytes (why=~D)~%" len isel:*grvdxil-why*)
      ;; Optional dump for external dxil.dll validation + live RTX 4090 GPU harness
      (when (and (fboundp '%setting) (%setting "detile-dump"))
        (let ((path (%setting "detile-dump"))
              (buf (isa.dxil:dxm-out isel:*gd-m*)))
          (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
            (dotimes (i len) (write-byte (aref buf i) s)))
          (format t "dumped ~D bytes to ~A~%" len path))))

    ;; 2. Verify define-dx12-detile dispatch for 1024x1024 RGBA8, non-256B-aligned 100x64 RGBA8, and BC1/BC7.
    (setq *dx12-detile-dispatches* 0)
    (let ((img1 (host-dx12p-texture 1024 1024 1 1 1 28 0))
          (img2 (host-dx12p-texture 100 64 1 1 1 28 0))
          (img3 (host-dx12p-texture 256 256 1 1 1 98 0)))
      ;; 1024x1024 RGBA8: wb=4096, rows=1024, bh=4, bd=0
      (let* ((sb1 (dev.gpu.nvgpu:mx-bl-size 4096 1024 1 4 0))
             (at1 (dx12-detile-reserve-upload p (+ 64 sb1))))
        (setf (pr-pipeline p) 123)
        (td-check "1024x1024 dispatch=1"
                  (test-mx-bl-detile p at1 sb1 4096 1024 1 img1 0 0 0 0 0 1024 1024 1 1 4096 1024 4 0) 1)
        (td-check "detile invalidates pr-pipeline" (pr-pipeline p) 0))
      ;; 100x64 RGBA8 (wb=400, non-256B-aligned -> out-pitch=512): bh=2, bd=0
      (let* ((sb2 (dev.gpu.nvgpu:mx-bl-size 400 64 1 2 0))
             (at2 (dx12-detile-reserve-upload p (+ 64 sb2))))
        (td-check "100x64 dispatch=1"
                  (test-mx-bl-detile p at2 sb2 400 64 1 img2 0 0 0 0 0 100 64 1 1 400 64 2 0) 1))
      ;; 256x256 BC7 (wb=1024, rows=64): bh=2, bd=0
      (let* ((sb3 (dev.gpu.nvgpu:mx-bl-size 1024 64 1 2 0))
             (at3 (dx12-detile-reserve-upload p (+ 64 sb3))))
        (td-check "256x256 BC7 dispatch=1"
                  (test-mx-bl-detile p at3 sb3 1024 64 1 img3 0 0 0 0 0 256 256 1 1 1024 64 2 0) 1))
      (td-check "3 gpu detile dispatches" *dx12-detile-dispatches* 3)
      ;; 2b. Ring-boundary reservation: dx12-detile-reserve-upload reserves (+ al-src 256) in one call
      ;; so dx12-detile-dispatch uses the tail CBV with zero second reservation and zero pr-slot flip.
      (let* ((slice (present-upload-slice))
             (sb4 (dev.gpu.nvgpu:mx-bl-size 1024 64 1 2 0))
             (st4 (logand (+ 64 sb4 3) (lognot 3)))
             (al4 (gfx-align-up-u32 st4 256)))
        (when (> slice (+ al4 512))
          (let* ((slot-end (* (+ (pr-slot p) 1) slice)))
            ;; Leave enough room for st4, but < 256B tail for CBV: single reserve wraps first, dispatch keeps slot & upload ptr.
            (setf (pr-upload p) (- slot-end (+ al4 128)))
            (let* ((at4 (dx12-detile-reserve-upload p st4))
                   (slot-before (pr-slot p))
                   (up-before (pr-upload p))
                   (ok4 (test-mx-bl-detile p at4 sb4 1024 64 1 img3 0 0 0 0 0 256 256 1 1 1024 64 2 0)))
              (td-check "ring-boundary reserve valid" (/= at4 #xFFFFFFFF) t)
              (td-check "ring-boundary dispatch=1" ok4 1)
              (td-check "ring-boundary no slot-flip" (pr-slot p) slot-before)
              (td-check "ring-boundary no second upload reserve" (pr-upload p) up-before)))))
      ;; 3. Oversized (> 16 MiB scratch) MUST return 0 (clean CPU fallback).
      (td-check "oversized fallback=0"
                (test-mx-bl-detile p 0 (* 12 1024 1024) 8192 2048 1 img1 0 0 0 0 0 2048 2048 1 1 8192 2048 4 0) 0)
      ;; 4. Verify bidirectional SSBO detile (mode=1) and retile (mode=2) dispatch + unaligned fallback.
      (let ((pso (test-mx-bl-detile-pso))
            (bl-sz (dev.gpu.nvgpu:mx-bl-size 256 32 1 2 0))
            (lin-sz (* 256 32)))
        (td-check "ssbo detile(mode=1)=1"
                  (dx12-detile-dispatch-ssbo p pso 0 bl-sz 65536 lin-sz 256 32 256 1 0 256 32 2 0) 1)
        (td-check "ssbo retile(mode=2)=1"
                  (dx12-detile-dispatch-ssbo p pso 65536 lin-sz 0 bl-sz 256 32 256 2 1 256 32 2 0) 1)
        (td-check "ssbo unaligned row fallback=0"
                  (dx12-detile-dispatch-ssbo p pso 65536 lin-sz 0 bl-sz 254 32 256 2 1 256 32 2 0) 0)
        (td-check "ssbo invalid mode fallback=0"
                  (dx12-detile-dispatch-ssbo p pso 65536 lin-sz 0 bl-sz 256 32 256 0 1 256 32 2 0) 0)
        (td-check "ssbo linear span overflow fallback=0"
                  (dx12-detile-dispatch-ssbo p pso 0 bl-sz 65536 (- lin-sz 4) 256 32 256 1 0 256 32 2 0) 0)
        (td-check "6 gpu detile dispatches" *dx12-detile-dispatches* 6)))
    (present-close))
  (if (= *td-fail* 0)
      (format t "PASS: dx12_detile_grv (6 dispatches + ring-boundary + fallbacks, 0 failures)~%")
      (error "dx12_detile_grv failed with ~D errors" *td-fail*)))

(run-dx12-detile-grv-test)
