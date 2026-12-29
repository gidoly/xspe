;;;; dx12_texdec_grv.lisp - Verify texdecg.lisp ASTC/ETC2/EAC lower cleanly through grvdxil cs_6_0
;;;; and dispatch through DX12 single-pass + fused block-linear decode staging.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *tx-fail* 0)
(defun tx-check (name got want)
  (unless (equal got want)
    (setq *tx-fail* (+ *tx-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(define-dx12-detile test-td-bl-detile dev.gpu.nvgpu:mx-bl-offset 4)

(defun tx-dump-file (path bytes len)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i len) (write-byte (aref bytes i) s))))

(defun tx-dump-u32s (path arr count)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i count)
      (let ((w (aref arr i)))
        (write-byte (ldb (byte 8 0) w) s)
        (write-byte (ldb (byte 8 8) w) s)
        (write-byte (ldb (byte 8 16) w) s)
        (write-byte (ldb (byte 8 24) w) s)))))

(defun tx-compile-and-check (name kind dump-dir)
  (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0
        *sxg-cd-priv-binding* 2 *sxg-cd-priv-shift* 6)
  (let ((ok (texdecg-body kind 0 1)))
    (tx-check (format nil "~A body=1" name) ok 1)
    (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
    (let ((len (isel:grvdxil-compile-stage +dxil-stage-cs+)))
      (tx-check (format nil "~A why=0" name) isel:*grvdxil-why* 0)
      (tx-check (format nil "~A bytes>0" name) (> len 0) t)
      (format t "grvdxil ~A cs_6_0: ~D bytes (why=~D frame=~D)~%"
              name len isel:*grvdxil-why* (texdecg-frame kind))
      (when (and dump-dir (> len 0))
        (tx-dump-file (format nil "~A/~A.dxo" dump-dir name) (isa.dxil:dxm-out isel:*gd-m*) len)))))

(defun run-dx12-texdec-grv-test ()
  (assert (= (present-open 64 64 2) 0))
  (let* ((p *present*)
         (dump-dir (and (fboundp '%setting) (%setting "texdec-dump-dir"))))
    ;; 1. Verify ASTC, ETC2 RGB, ETC2 RGBA, EAC UNORM lower via grvdxil with why=0.
    (tx-compile-and-check "astc" +texdec-astc+ dump-dir)
    (tx-compile-and-check "etc2_rgb" +texdec-etc2-rgb+ dump-dir)
    (tx-compile-and-check "etc2_rgba" +texdec-etc2-rgba+ dump-dir)
    (tx-compile-and-check "eac_unorm" +texdec-eac-unorm+ dump-dir)

    ;; Dump LUT pool + CPU reference decoded pixels for live RTX 4090 GPU parity harness.
    (when dump-dir
      (tx-dump-u32s (format nil "~A/sxg_pool.bin" dump-dir) *sxg-cd-pool-data* +sxg-cd-pool-words+)
      ;; CPU reference: ASTC 4x4 (void-extent + CEM non-trivial block) and ASTC 8x8 + ETC2 RGBA
      (let ((ref (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)))
        ;; Block 0: ASTC void-extent solid color (R=0x40, G=0x80, B=0xC0, A=0xFF)
        ;; Block 1: ASTC void-extent solid color (R=0x11, G=0x22, B=0x33, A=0xEE)
        (core::astc-prepare #xFFFFFDFC #xFFFFFFFF #x80004000 #xFFFFC000 4 4 0)
        (dotimes (y 4)
          (dotimes (x 4)
            (setf (aref ref (+ (* y 4) x)) (core::astc-texel-of x y 0))))
        (tx-dump-u32s (format nil "~A/ref_astc_4x4.bin" dump-dir) ref 16)
        (core::astc-prepare #xFFFFFDFC #xFFFFFFFF #x80004000 #xFFFFC000 8 8 0)
        (dotimes (y 8)
          (dotimes (x 8)
            (setf (aref ref (+ (* y 8) x)) (core::astc-texel-of x y 0))))
        (tx-dump-u32s (format nil "~A/ref_astc_8x8.bin" dump-dir) ref 64)
        ;; ETC2 RGBA reference for a non-trivial 16-byte block
        (dotimes (y 4)
          (dotimes (x 4)
            (setf (aref ref (+ (* y 4) x))
                  (core::etc2-rgba-texel #x12345678 #x9ABCDEF0 #x11223344 #x55667788 x y))))
        (tx-dump-u32s (format nil "~A/ref_etc2_rgba.bin" dump-dir) ref 16)))

    ;; 2. Verify single-pass + fused block-linear dispatch and guardrails.
    (setq *dx12-texdec-dispatches* 0)
    (let ((img-a (host-dx12p-texture 256 256 1 1 1 28 0))
          (img-edge (host-dx12p-texture 102 66 1 1 1 28 0))
          (img-r16 (host-dx12p-texture 63 32 1 1 1 56 0))
          (det-pso (test-td-bl-detile-pso)))
      ;; Pitch-linear 256x256 ASTC 4x4 (64x64 blocks = 65536 bytes)
      (let ((at1 (present-reserve-upload p (+ 64 65536) 256 1)))
        (setf (pr-pipeline p) 123)
        (tx-check "pitch ASTC 4x4 dispatch=1"
                  (dx12-texdec-dispatch p 0 +texdec-astc+ at1 65536 1024 64 0 0 256 256 4 4 4 0 img-a 0 0 0) 1)
        (tx-check "texdec invalidates pr-pipeline" (pr-pipeline p) 0))
      ;; Fused block-linear 256x256 ASTC 8x8 (32x32 blocks, wb=512, rows=32, bh=2)
      (let* ((sb2 (dev.gpu.nvgpu:mx-bl-size 512 32 1 2 0))
             (at2 (present-reserve-upload p (+ 64 sb2) 256 1)))
        (tx-check "fused BL ASTC 8x8 dispatch=1"
                  (dx12-texdec-dispatch p det-pso +texdec-astc+ at2 sb2 512 32 2 0 256 256 8 8 4 0 img-a 0 0 0) 1))
      ;; Non-multiple-of-block edge case: 102x66 ASTC 8x8 (13x9 blocks, wb=208, rows=9, bh=1)
      (let* ((sb3 (dev.gpu.nvgpu:mx-bl-size 208 9 1 1 0))
             (at3 (present-reserve-upload p (+ 64 sb3) 256 1)))
        (tx-check "edge 102x66 ASTC 8x8 dispatch=1"
                  (dx12-texdec-dispatch p det-pso +texdec-astc+ at3 sb3 208 9 1 0 102 66 8 8 4 0 img-edge 0 0 0) 1))
      (tx-check "3 gpu texdec dispatches" *dx12-texdec-dispatches* 3)
      ;; Odd-width R16 (63x32 EAC UNORM) MUST fall back cleanly to CPU (= 0).
      (tx-check "odd-width R16 fallback=0"
                (dx12-texdec-dispatch p 0 +texdec-eac-unorm+ 0 1024 128 8 0 0 63 32 4 4 2 0 img-r16 0 0 0) 0)
      ;; Oversized (> 16 MiB scratch) MUST fall back cleanly to CPU (= 0).
      (tx-check "oversized ASTC fallback=0"
                (dx12-texdec-dispatch p 0 +texdec-astc+ 0 (* 4 1024 1024) 16384 256 0 0 4096 1024 4 4 4 0 img-a 0 0 0) 0)
      ;; Opt-in ASTC->BC7 dispatch (flags=4) on 256x256 BC7 texture + oversized scratch-buffer fallback.
      (let ((img-bc7 (host-dx12p-texture 256 256 1 1 1 98 0)))
        (tx-check "prepare pitch ASTC->BC7 256x256=1"
                  (dx12-texdec-prepare p 0 +texdec-astc+ 65536 1024 64 256 256 4 4 4 4) 1)
        (let ((at4 (present-reserve-upload p (+ 64 65536) 256 1)))
          (tx-check "pitch ASTC->BC7 256x256 dispatch=1"
                    (dx12-texdec-dispatch p 0 +texdec-astc+ at4 65536 1024 64 0 0 256 256 4 4 4 4 img-bc7 0 0 0) 1))
        (tx-check "prepare oversized ASTC->BC7 scratch fallback=0"
                  (dx12-texdec-prepare p 0 +texdec-astc+ (* 4 1024 1024) 16384 256 4096 1024 4 4 4 4) 0)
        (tx-check "oversized ASTC->BC7 scratch fallback=0"
                  (dx12-texdec-dispatch p 0 +texdec-astc+ 0 (* 4 1024 1024) 16384 256 0 0 4096 1024 4 4 4 4 img-bc7 0 0 0) 0)))
    (present-close))
  (if (= *tx-fail* 0)
      (format t "PASS: dx12_texdec_grv (ASTC/ETC2/EAC grvdxil + fused BL + edge + fallbacks, 0 failures)~%")
      (error "dx12_texdec_grv failed with ~D errors" *tx-fail*)))

(run-dx12-texdec-grv-test)
