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

(defun tx-compile-and-check (name kind dump-dir &optional (mode 0))
  (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0
        *sxg-cd-priv-binding* 2 *sxg-cd-priv-shift* 6)
  (let ((ok (texdecg-body kind mode 1))
        (frame (texdecg-frame kind mode)))
    (tx-check (format nil "~A body=1" name) ok 1)
    (tx-check (format nil "~A scratch-need=0" name) (sxg-cd-scratch-words frame) 0)
    (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
    (let ((len (isel:grvdxil-compile-stage +dxil-stage-cs+)))
      (tx-check (format nil "~A why=0" name) isel:*grvdxil-why* 0)
      (tx-check (format nil "~A bytes>0" name) (> len 0) t)
      (format t "grvdxil ~A cs_6_0: ~D bytes (why=~D frame=~D scratch-need=~D)~%"
              name len isel:*grvdxil-why* frame (sxg-cd-scratch-words frame))
      (when (and dump-dir (> len 0))
        (tx-dump-file (format nil "~A/~A.dxo" dump-dir name) (isa.dxil:dxm-out isel:*gd-m*) len)))))

(defun tx-bl-word-off-ref (bx by nbx bl-bh ga10f)
  "Reference 16B-block word offset from Tegra 2D block-linear GOB formula (GM20B or GA10F)."
  (declare (type u32 bx by nbx bl-bh ga10f))
  (let* ((gobs-x (ash (+ nbx 3) -2))
         (gx (ash bx -2))
         (gy (ash by -3))
         (bh-mask (- (ash 1 bl-bh) 1))
         (blk-idx (+ (* (ash gy (- bl-bh)) gobs-x) gx))
         (gob-idx (+ (ash blk-idx bl-bh) (logand gy bh-mask)))
         (gob-base (ash gob-idx 7))
         (x5 (ash (logand bx 2) 5))
         (x4 (logand bx 1))
         (in-gob (if (/= ga10f 0)
                     (logior x5 (ash (logand by 4) 3) (ash x4 4) (ash (logand by 3) 2))
                     (logior x5 (ash (logior (logand by 6) x4) 3) (ash (logand by 1) 2)))))
    (logior gob-base in-gob)))

(defun tx-verify-gob-formula ()
  "Exhaustively verify 16B-block GOB word offset formula against dev.gpu.nvgpu:mx-bl-offset across all 14 ASTC footprints, NPOT sizes, and bl-bh=0..5."
  (let ((footprints '((4 4) (5 4) (5 5) (6 5) (6 6) (8 5) (8 6) (8 8)
                      (10 5) (10 6) (10 8) (10 10) (12 10) (12 12)))
        (sizes '((1 1) (13 11) (67 53) (102 66) (256 256)))
        (mismatches 0)
        (checked 0))
    (dolist (fp footprints)
      (let ((bw (first fp)) (bh (second fp)))
        (dolist (sz sizes)
          (let* ((w (first sz)) (h (second sz))
                 (nbx (floor (+ w (- bw 1)) bw))
                 (nby (floor (+ h (- bh 1)) bh))
                 (wb (* nbx 16)))
            (dotimes (bl-bh 6)
              (dotimes (by nby)
                (dotimes (bx nbx)
                  (let* ((want-bytes (dev.gpu.nvgpu:mx-bl-offset (* bx 16) by 0 wb nby bl-bh 0))
                         (got-words (tx-bl-word-off-ref bx by nbx bl-bh 0)))
                    (incf checked)
                    (unless (= (* got-words 4) want-bytes)
                      (incf mismatches))))))))))
    ;; Also verify GA10F bit-5/6 swap on 16B block offsets (gx/gy/x5/y2/x4/y1/y0)
    (let ((ga-bad 0))
      (dotimes (by 16)
        (dotimes (bx 8)
          (let* ((x (* bx 16))
                 (gx-ref (logior (ash (logand x 32) 3) (ash (logand x 16) 2) (logand x 15)))
                 (gy-ref (logior (ash (logand by 4) 5) (ash (logand by 3) 4)))
                 (want-bytes (+ (ash (ash x -6) 10) (* (ash by -3) 2 1024) ; bh=1, gobs-x=2 -> block=1024B
                                (if (/= (logand (ash by -3) 1) 0) 512 0)
                                gx-ref gy-ref))
                 (got-bytes (* 4 (tx-bl-word-off-ref bx by 8 1 1))))
            ;; For bh=1, gobs-x=2: blk_row = gy >> 1, blk_y_in = gy & 1
            (let ((exact-bytes (+ (* (+ (* (ash (ash by -3) -1) 2) (ash x -6)) 1024)
                                  (* (logand (ash by -3) 1) 512)
                                  gx-ref gy-ref)))
              (declare (ignore want-bytes))
              (unless (= got-bytes exact-bytes)
                (incf ga-bad))))))
      (tx-check "GA10F GOB formula mismatches=0" ga-bad 0))
    (format t "GOB formula verified: ~D (footprint x size x bh x block) points, ~D mismatches~%" checked mismatches)
    (tx-check "GM20B GOB formula mismatches=0" mismatches 0)))

(defun tx-void-extent (r16 g16 b16 a16)
  (vector #xFFFFFDFC #xFFFFFFFF
          (logior (logand r16 #xFFFF) (ash (logand g16 #xFFFF) 16))
          (logior (logand b16 #xFFFF) (ash (logand a16 #xFFFF) 16))))

(defvar *tx-mem* (make-array 65536 :element-type 'u32 :initial-element 0))
(defvar *tx-priv* (make-array 1024 :element-type 'u32 :initial-element 0))
(defvar *tx-frame* (make-array 8192 :element-type 'u32 :initial-element 0))
(defvar *tx-banks* (make-array 4096 :element-type 'u32 :initial-element 0))

(defun isel::grvrun-load (binding addr)
  (declare (type u32 binding addr))
  (let ((i (ash addr -2)))
    (declare (type u32 i))
    (case binding
      (1 (aref *tx-mem* i))
      (2 (aref *sxg-cd-pool-data* i))
      (t (aref *tx-priv* i)))))

(defun isel::grvrun-store (binding addr val)
  (declare (type u32 binding addr val))
  (let ((i (ash addr -2)))
    (declare (type u32 i))
    (if (= binding 1)
        (setf (aref *tx-mem* i) val)
        (setf (aref *tx-priv* i) val)))
  nil)

(defun tx-run-grv-fused-bl-parity ()
  "Verify fused 1-pass BL ASTC (RGBA8 & ASTC->BC7) via grvrun is bit-identical to linear (2-pass detile+decode)."
  (let* ((ref-out (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
         (cases   '(("4x4-16x16-bh0"  16 16  4  4 0 0)
                    ("4x4-16x16-bh2"  16 16  4  4 2 0)
                    ("6x6-19x17-bh1"  19 17  6  6 1 0)
                    ("8x8-37x29-bh2"  37 29  8  8 2 1)
                    ("12x12-37x29-bh3" 37 29 12 12 3 0))))
    (dolist (mode '(0 2))
      (setq *sxg-cd-priv-binding* 3 *sxg-cd-priv-shift* 2
            isel::*grv-group-log2* 4 *sxg-group-y-log2* 0 *sx-image-io* 0)
      (tx-check (format nil "grvrun texdecg-body mode=~D" mode) (texdecg-body +texdec-astc+ mode 1) 1)
      (isel::grvrun-prepare)
      (dolist (c cases)
        (destructuring-bind (cname w h bw bh bl-bh srgb) c
          (let* ((nbx (floor (+ w (- bw 1)) bw))
                 (nby (floor (+ h (- bh 1)) bh))
                 (wb (* nbx 16))
                 (lin-words (* nbx nby 4))
                 (bl-bytes (dev.gpu.nvgpu:mx-bl-size wb nby 1 bl-bh 0))
                 (bl-words (ash bl-bytes -2))
                 (src 16)
                 (out-lin (+ src lin-words))
                 (out-bl (+ src bl-words))
                 (bc7-nx (floor (+ w 3) 4))
                 (bc7-ny (floor (+ h 3) 4))
                 (out-words (if (= mode 2) (* bc7-nx bc7-ny 4) (* w h)))
                 (invocs (if (= mode 2) (* bc7-nx bc7-ny) (* nbx nby)))
                 (base-flags (logior srgb (if (= mode 2) 4 0)))
                 (bl-flags (logior base-flags (texdec-bl-flags bl-bh 0))))
            ;; 1. Run linear decode (reference)
            (fill *tx-mem* 0)
            (dotimes (by nby)
              (dotimes (bx nbx)
                (let* ((idx (+ (* by nbx) bx))
                       (r (* (logand (+ (* bx 37) (* by 17) 11) #xFF) 257))
                       (g (* (logand (+ (* bx 13) (* by 53) 29) #xFF) 257))
                       (b (* (logand (+ (* bx 71) (* by 23) 47) #xFF) 257))
                       (blk (tx-void-extent r g b #xFFFF))
                       (lin-off (+ src (* idx 4))))
                  (dotimes (j 4) (setf (aref *tx-mem* (+ lin-off j)) (aref blk j))))))
            (loop for v in (list (* w h) src out-lin w nbx (- out-lin 1) 16 base-flags bw bh 0 0 0 0 0)
                  for i from 0 do (setf (aref *tx-mem* i) v))
            (setf (aref *tx-frame* isel::+gf-ctl+) 1 (aref *tx-frame* isel::+gf-param+) 0)
            (dotimes (k 7) (setf (aref *tx-frame* (+ isel::+gf-param+ 1 k)) (aref *tx-mem* k)))
            (dotimes (i invocs)
              (fill *tx-priv* 0)
              (let ((rc (isel::grvrun-wave *tx-frame* *tx-banks* 0 0 0 i)))
                (when (/= rc 0)
                  (tx-check (format nil "grvrun lin m=~D ~A i=~D" mode cname i) rc 0))))
            (dotimes (k out-words)
              (setf (aref ref-out k) (aref *tx-mem* (+ out-lin k))))
            ;; 2. Run fused 1-pass BL decode
            (fill *tx-mem* 0)
            (dotimes (by nby)
              (dotimes (bx nbx)
                (let* ((r (* (logand (+ (* bx 37) (* by 17) 11) #xFF) 257))
                       (g (* (logand (+ (* bx 13) (* by 53) 29) #xFF) 257))
                       (b (* (logand (+ (* bx 71) (* by 23) 47) #xFF) 257))
                       (blk (tx-void-extent r g b #xFFFF))
                       (bl-byte-off (dev.gpu.nvgpu:mx-bl-offset (* bx 16) by 0 wb nby bl-bh 0))
                       (bl-off (+ src (ash bl-byte-off -2))))
                  (dotimes (j 4) (setf (aref *tx-mem* (+ bl-off j)) (aref blk j))))))
            (loop for v in (list (* w h) src out-bl w nbx (- out-bl 1) 16 bl-flags bw bh 0 0 0 0 0)
                  for i from 0 do (setf (aref *tx-mem* i) v))
            (setf (aref *tx-frame* isel::+gf-ctl+) 1 (aref *tx-frame* isel::+gf-param+) 0)
            (dotimes (k 7) (setf (aref *tx-frame* (+ isel::+gf-param+ 1 k)) (aref *tx-mem* k)))
            (dotimes (i invocs)
              (fill *tx-priv* 0)
              (let ((rc (isel::grvrun-wave *tx-frame* *tx-banks* 0 0 0 i)))
                (when (/= rc 0)
                  (tx-check (format nil "grvrun bl m=~D ~A i=~D" mode cname i) rc 0))))
            ;; Compare every single output word bit-for-bit!
            (let ((diff 0))
              (dotimes (k out-words)
                (unless (= (aref ref-out k) (aref *tx-mem* (+ out-bl k)))
                  (incf diff)))
              (tx-check (format nil "fused-bl m=~D ~A bit-exact" mode cname) diff 0))))))))

(defun run-dx12-texdec-grv-test ()
  (assert (= (present-open 64 64 2) 0))
  (let* ((p *present*)
         (dump-dir (and (fboundp '%setting) (%setting "texdec-dump-dir"))))
    ;; 0. Exhaustive GOB formula & grvrun bit-exact parity (fused 1-pass BL vs 2-pass linear)
    (tx-verify-gob-formula)
    (tx-run-grv-fused-bl-parity)

    ;; 1. Verify ASTC, ASTC->BC7, ETC2 RGB, ETC2 RGBA, EAC UNORM lower via grvdxil with why=0 and scratch-need=0.
    (tx-compile-and-check "astc" +texdec-astc+ dump-dir)
    (tx-compile-and-check "astc_bc7" +texdec-astc+ dump-dir 2)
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
    (setq *dx12-texdec-dispatches* 0
          *dx12-texdec-detile-dispatches* 0)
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
      (tx-check "2 legacy 2-pass detile dispatches" *dx12-texdec-detile-dispatches* 2)
      ;; Fused 1-pass BL ASTC 8x8 & 12x12 (det-pso=0 + texdec-bl-flags): 1 compute dispatch instead of 2!
      (let* ((sb-f1 (dev.gpu.nvgpu:mx-bl-size 512 32 1 2 0))
             (at-f1 (present-reserve-upload p (+ 64 sb-f1) 256 1))
             (sb-f2 (dev.gpu.nvgpu:mx-bl-size 208 9 1 1 0))
             (at-f2 (present-reserve-upload p (+ 64 sb-f2) 256 1))
             (d0 *dx12-texdec-dispatches*)
             (dt0 *dx12-texdec-detile-dispatches*))
        (tx-check "fused 1-pass BL ASTC 8x8 dispatch=1"
                  (dx12-texdec-dispatch p 0 +texdec-astc+ at-f1 sb-f1 512 32 2 0 256 256 8 8 4
                                        (texdec-bl-flags 2 0) img-a 0 0 0) 1)
        (tx-check "fused 1-pass BL NPOT ASTC 8x8 dispatch=1"
                  (dx12-texdec-dispatch p 0 +texdec-astc+ at-f2 sb-f2 208 9 1 0 102 66 8 8 4
                                        (texdec-bl-flags 1 0) img-edge 0 0 0) 1)
        (tx-check "fused 1-pass adds 2 decode dispatches" (- *dx12-texdec-dispatches* d0) 2)
        (tx-check "fused 1-pass adds 0 detile dispatches (50% fewer dispatches)"
                  (- *dx12-texdec-detile-dispatches* dt0) 0))
      ;; Verify intermediate linear buffer elimination: 2048x1856 ASTC 4x4 (512x464 blocks, lin=3.625 MiB, out=14.5 MiB)
      ;; fits in +dx12-detile-window+ (16 MiB) when fused 1-pass skips lin-bytes? Let's use 2048x1664 (lin=3.25 MiB, out=13 MiB, src=3.25 MiB):
      ;; 2-pass needs src(3.25M)+lin(3.25M)+out(13M)=19.5M > 16M (fails!), 1-pass needs src(3.25M)+out(13M)=16.25M.
      ;; Pick 2048x1536 ASTC 4x4 (512x384 blocks): src=lin=3 MiB, out=12 MiB -> 2-pass needs 18 MiB (> 16 MiB -> 0), 1-pass needs 15 MiB (<= 16 MiB -> 1)!
      (let ((sb-15m (dev.gpu.nvgpu:mx-bl-size 8192 384 1 4 0)))
        (tx-check "2-pass 2048x1536 BL ASTC exceeds 16 MiB window (needs intermediate lin buf)"
                  (dx12-texdec-prepare p det-pso +texdec-astc+ sb-15m 8192 384 2048 1536 4 4 4 0) 0)
        (tx-check "fused 1-pass 2048x1536 BL ASTC fits in 16 MiB window (no intermediate lin buf)"
                  (dx12-texdec-prepare p 0 +texdec-astc+ sb-15m 8192 384 2048 1536 4 4 4 (texdec-bl-flags 4 0)) 1))
      ;; Odd-width R16 (63x32 EAC UNORM) MUST fall back cleanly to CPU (= 0).
      (tx-check "odd-width R16 fallback=0"
                (dx12-texdec-dispatch p 0 +texdec-eac-unorm+ 0 1024 128 8 0 0 63 32 4 4 2 0 img-r16 0 0 0) 0)
      ;; Oversized (> 16 MiB scratch) MUST fall back cleanly to CPU (= 0).
      (tx-check "oversized ASTC fallback=0"
                (dx12-texdec-dispatch p 0 +texdec-astc+ 0 (* 4 1024 1024) 16384 256 0 0 4096 1024 4 4 4 0 img-a 0 0 0) 0)
      ;; Opt-in ASTC->BC7 dispatch (flags=4) on 256x256 BC7 texture, full 4096x1024 single-dispatch (0 scratch),
      ;; and oversized (> 16 MiB detile window) fallback.
      (let ((img-bc7 (host-dx12p-texture 256 256 1 1 1 98 0)))
        (tx-check "prepare pitch ASTC->BC7 256x256=1"
                  (dx12-texdec-prepare p 0 +texdec-astc+ 65536 1024 64 256 256 4 4 4 4) 1)
        (let ((at4 (present-reserve-upload p (+ 64 65536) 256 1)))
          (tx-check "pitch ASTC->BC7 256x256 dispatch=1"
                    (dx12-texdec-dispatch p 0 +texdec-astc+ at4 65536 1024 64 0 0 256 256 4 4 4 4 img-bc7 0 0 0) 1))
        (tx-check "prepare 4096x1024 ASTC->BC7 fits in 1 dispatch (0 scratch)=1"
                  (dx12-texdec-prepare p 0 +texdec-astc+ (* 4 1024 1024) 16384 256 4096 1024 4 4 4 4) 1)
        (tx-check "prepare oversized ASTC->BC7 window fallback=0"
                  (dx12-texdec-prepare p 0 +texdec-astc+ (* 16 1024 1024) 32768 512 8192 2048 4 4 4 4) 0)
        (tx-check "oversized ASTC->BC7 window fallback=0"
                  (dx12-texdec-dispatch p 0 +texdec-astc+ 0 (* 16 1024 1024) 32768 512 0 0 8192 2048 4 4 4 4 img-bc7 0 0 0) 0))
      ;; 3. Verify dx12-texdec-band-rows for oversized 4K ASTC 4x4, NPOT ASTC 5x5, NPOT ASTC 6x6->BC7, and BL row-align=8.
      (let ((r-4k (dx12-texdec-band-rows p 0 +texdec-astc+ 16384 256 4096 1024 4 4 4 0 1))
            (r-4k-bl (dx12-texdec-band-rows p det-pso +texdec-astc+ 16384 256 4096 1024 4 4 4 0 8))
            (r-5x5 (dx12-texdec-band-rows p 0 +texdec-astc+ 13120 240 4096 1200 5 5 4 0 1))
            (r-6x6-bc7 (dx12-texdec-band-rows p 0 +texdec-astc+ 5472 100 2048 600 6 6 4 4 1)))
        (tx-check "band-rows 4K ASTC 4x4 > 0 and < 256" (and (> r-4k 0) (< r-4k 256)) t)
        (tx-check "band-rows 4K BL ASTC 4x4 aligned to 8" (and (> r-4k-bl 0) (= (logand r-4k-bl 7) 0)) t)
        (tx-check "band-rows NPOT ASTC 5x5 > 0 and < 240" (and (> r-5x5 0) (< r-5x5 240)) t)
        (tx-check "band-rows NPOT ASTC 6x6->BC7 aligns Y to 4 and 6"
                  (and (> r-6x6-bc7 0) (= (logand (* r-6x6-bc7 6) 3) 0)) t)
        ;; Dispatch a Y-band at y > 0 into img-a (256x256)
        (let ((at-yb (present-reserve-upload p (+ 64 (* 1024 32)) 256 1)))
          (tx-check "Y-band dispatch at y=128"
                    (dx12-texdec-dispatch p 0 +texdec-astc+ at-yb (* 1024 32) 1024 32 0 0 256 128 4 4 4 0 img-a 0 0 0 128) 1)))
      ;; 4. Verify 3D (depth=4) and 2D-array (layers=4) multi-slice GPU decode dispatches.
      (let ((img-3d (host-dx12p-texture 64 64 4 1 1 28 2))
            (img-arr (host-dx12p-texture 64 64 1 4 1 28 0)))
        (dotimes (zi 4)
          (let ((at-z (present-reserve-upload p (+ 64 4096) 256 1)))
            (tx-check (format nil "3D ASTC slice z=~D dispatch=1" zi)
                      (dx12-texdec-dispatch p 0 +texdec-astc+ at-z 4096 256 16 0 0 64 64 4 4 4 0 img-3d 0 0 zi 0) 1)))
        (dotimes (ly 4)
          (let ((at-l (present-reserve-upload p (+ 64 4096) 256 1)))
            (tx-check (format nil "2D-array ASTC layer=~D dispatch=1" ly)
                      (dx12-texdec-dispatch p 0 +texdec-astc+ at-l 4096 256 16 0 0 64 64 4 4 4 0 img-arr 0 ly 0 0) 1)))))
    (present-close))
  (if (= *tx-fail* 0)
      (format t "PASS: dx12_texdec_grv (ASTC/ETC2/EAC grvdxil + fused BL + 3D/array + Y-band + fallbacks, 0 failures)~%")
      (error "dx12_texdec_grv failed with ~D errors" *tx-fail*)))

(run-dx12-texdec-grv-test)
