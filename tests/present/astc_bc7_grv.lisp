;;;; astc_bc7_grv.lisp - Verify shared grv compute ASTC (4x4..12x12) -> BC7 Mode 6 transcoder:
;;;;   1. grvrun bit-exact parity against CPU astc-prepare/astc-texel-of + bc7-encode-mode6 across
;;;;      footprints 4x4, 6x6, 8x8, 10x8, 12x12, non-multiple-of-4 sizes (1x1, 2x2, 3x3, 13x11),
;;;;      sRGB & UNORM decode modes, and padded DX12 row strides.
;;;;   2. grvspv SPIR-V compute compilation (why=0, words>0) + optional .spv dump for spirv-val.
;;;;   3. grvdxil DXIL cs_6_0 compute compilation (why=0, bytes>0) + optional .dxo dump for dxil.dll.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *ab-fail* 0)
(defun ab-check (name got want)
  (unless (equal got want)
    (setq *ab-fail* (+ *ab-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(defvar *ab-mem* (make-array 65536 :element-type 'u32 :initial-element 0))
(defvar *ab-priv* (make-array 1024 :element-type 'u32 :initial-element 0))
(defvar *ab-frame* (make-array 8192 :element-type 'u32 :initial-element 0))
(defvar *ab-banks* (make-array 4096 :element-type 'u32 :initial-element 0))

(defun isel::grvrun-load (binding addr)
  (declare (type u32 binding addr))
  (let ((i (ash addr -2)))
    (declare (type u32 i))
    (case binding
      (1 (aref *ab-mem* i))
      (2 (aref *sxg-cd-pool-data* i))
      (t (aref *ab-priv* i)))))

(defun isel::grvrun-store (binding addr val)
  (declare (type u32 binding addr val))
  (let ((i (ash addr -2)))
    (declare (type u32 i))
    (if (= binding 1)
        (setf (aref *ab-mem* i) val)
        (setf (aref *ab-priv* i) val)))
  nil)

(defun ab-dump-bytes (path bytes len)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i len) (write-byte (aref bytes i) s))))

(defun ab-dump-u32s (path words len)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i len)
      (let ((w (aref words i)))
        (write-byte (ldb (byte 8 0) w) s)
        (write-byte (ldb (byte 8 8) w) s)
        (write-byte (ldb (byte 8 16) w) s)
        (write-byte (ldb (byte 8 24) w) s)))))

(defun ab-void-extent (r16 g16 b16 a16)
  "Construct a 2D LDR ASTC void-extent block (4 u32 words) with 16-bit UNORM channels."
  (vector #xFFFFFDFC #xFFFFFFFF
          (logior (logand r16 #xFFFF) (ash (logand g16 #xFFFF) 16))
          (logior (logand b16 #xFFFF) (ash (logand a16 #xFFFF) 16))))

(defun ab-cpu-ref-block (blocks nbx w h bw bh srgb bx by)
  "CPU reference BC7 Mode 6 words for BC7 block (BX, BY) from ASTC block vector BLOCKS."
  (let* ((x0 (ash bx 2)) (y0 (ash by 2))
         (w1 (- w 1)) (h1 (- h 1))
         (x1 (min (+ x0 3) w1)) (y1 (min (+ y0 3) h1))
         (ax0 (floor x0 bw)) (ax1 (floor x1 bw))
         (ay0 (floor y0 bh)) (ay1 (floor y1 bh)))
    (do ((ay ay0 (+ ay 1))) ((> ay ay1))
      (do ((ax ax0 (+ ax 1))) ((> ax ax1))
        (let* ((b (aref blocks (+ (* ay nbx) ax)))
               (left (* ax bw)) (top (* ay bh)))
          (core::astc-prepare (aref b 0) (aref b 1) (aref b 2) (aref b 3) bw bh srgb)
          (dotimes (k 16)
            (let ((px (min (+ x0 (logand k 3)) w1))
                  (py (min (+ y0 (ash k -2)) h1)))
              (when (and (>= px left) (< (- px left) bw)
                         (>= py top) (< (- py top) bh))
                (core::bc7-px-set k (core::astc-texel-of (- px left) (- py top) srgb))))))))
    (core::bc7-encode-mode6)
    (vector (aref core::*bc7-out* 0) (aref core::*bc7-out* 1)
            (aref core::*bc7-out* 2) (aref core::*bc7-out* 3))))

(defun ab-run-case (name w h bw bh srgb pad-stride)
  (let* ((nbx (floor (+ w (- bw 1)) bw))
         (nby (floor (+ h (- bh 1)) bh))
         (nblks (* nbx nby))
         (bc7-nx (floor (+ w 3) 4))
         (bc7-ny (floor (+ h 3) 4))
         (stride (if (> pad-stride 0) pad-stride bc7-nx))
         (blocks (make-array nblks))
         (src 16)
         (out (+ src (* nblks 4)))
         (per-blk (= (logand (logior bw bh) 3) 0))
         (invocs (if per-blk nblks (* bc7-nx bc7-ny))))
    (dotimes (i nblks)
      (let* ((r16 (logand (* (+ i 1) #x2345) #xFFFF))
             (g16 (logand (* (+ i 3) #x3456) #xFFFF))
             (b16 (logand (* (+ i 5) #x4567) #xFFFF))
             (a16 (if (= (logand i 1) 0) #xFFFF #x8080)))
        (setf (aref blocks i) (ab-void-extent r16 g16 b16 a16))))
    (fill *ab-mem* 0)
    (dotimes (i nblks)
      (dotimes (j 4)
        (setf (aref *ab-mem* (+ src (* i 4) j)) (aref (aref blocks i) j))))
    (loop for v in (list (* w h) src out w nbx (- out 1) (* 16 (ceiling invocs 16))
                         (logior 4 srgb) bw bh 0 0 (texdec-recip-18 bw) (texdec-recip-18 bh) pad-stride h)
          for i from 0 do (setf (aref *ab-mem* i) v))
    (setf (aref *ab-frame* isel::+gf-ctl+) 1
          (aref *ab-frame* isel::+gf-param+) 0)
    (dotimes (k 7) (setf (aref *ab-frame* (+ isel::+gf-param+ 1 k)) (aref *ab-mem* k)))
    (dotimes (i invocs)
      (fill *ab-priv* 0)
      (let ((rc (isel::grvrun-wave *ab-frame* *ab-banks* (floor i 16) 0 0 (mod i 16))))
        (when (/= rc 0)
          (ab-check (format nil "~A/wave-~D" name i) rc 0)
          (return-from ab-run-case nil))))
    (let ((diff 0))
      (dotimes (by bc7-ny)
        (dotimes (bx bc7-nx)
          (let* ((want (ab-cpu-ref-block blocks nbx w h bw bh srgb bx by))
                 (base (+ out (* (+ (* by stride) bx) 4))))
            (dotimes (j 4)
              (unless (= (aref *ab-mem* (+ base j)) (aref want j))
                (incf diff))))))
      (ab-check (format nil "~A/bit-exact" name) diff 0))))

(defun ab-run-collapse-case ()
  "Test quantized endpoint collapse (len2 == 0): 6x6 ASTC 8x4 with (100,100,100,255) and (101,100,100,255)."
  (let* ((w 8) (h 4) (bw 6) (bh 6) (nbx 2) (nblks 2) (bc7-nx 2) (bc7-ny 1) (src 16) (out (+ src (* nblks 4)))
         (blocks (vector (ab-void-extent (* 100 257) (* 100 257) (* 100 257) #xFFFF)
                         (ab-void-extent (* 101 257) (* 100 257) (* 100 257) #xFFFF))))
    (fill *ab-mem* 0)
    (dotimes (i nblks)
      (dotimes (j 4)
        (setf (aref *ab-mem* (+ src (* i 4) j)) (aref (aref blocks i) j))))
    (loop for v in (list (* w h) src out w nbx (- out 1) 16 4 bw bh 0 0
                         (texdec-recip-18 bw) (texdec-recip-18 bh) 0 h)
          for i from 0 do (setf (aref *ab-mem* i) v))
    (setf (aref *ab-frame* isel::+gf-ctl+) 1
          (aref *ab-frame* isel::+gf-param+) 0)
    (dotimes (k 7) (setf (aref *ab-frame* (+ isel::+gf-param+ 1 k)) (aref *ab-mem* k)))
    (dotimes (i (* bc7-nx bc7-ny))
      (fill *ab-priv* 0)
      (let ((rc (isel::grvrun-wave *ab-frame* *ab-banks* 0 0 0 i)))
        (when (/= rc 0)
          (ab-check (format nil "astc-collapse-len0/wave-~D" i) rc 0)
          (return-from ab-run-collapse-case nil))))
    (let ((diff 0))
      (dotimes (bx bc7-nx)
        (let* ((want (ab-cpu-ref-block blocks nbx w h bw bh 0 bx 0))
               (base (+ out (* bx 4))))
          (dotimes (j 4)
            (unless (= (aref *ab-mem* (+ base j)) (aref want j))
              (incf diff)))))
      (ab-check "astc-collapse-len0/bit-exact" diff 0))))

(defun ab-make-1part-4x4 (r0 g0 b0 a0 r1 g1 b1 a1 rev-weights)
  "Construct a valid 4x4 1-partition 1-plane ASTC LDR block (CEM 12 RGBA direct, 4x4 4-bit weights [0..15])."
  ;; Block mode for ww=4, wh=4, 16-level weights (4 bits/weight = 64 bits), dual=0:
  ;; low=1 (bits 0..1 = 2, bit 4 = 1 -> R=5 -> maxw=4 -> 8 levels? Let's use H=1, R=2 -> maxw=7 -> 16 levels = 4-bit!)
  ;; Layout 0 (bits 2..3=0, bit 8=0): A = bits[5..6] (ww = A + 4 -> A=0 => ww=4), B = bits[7..8] (wh = B + 2 -> B=2 => wh=4)
  ;; Wait: layout 0 has bit 8 = 0, so B = bits[7..8] can only be 0 or 1 (wh=2 or 3).
  ;; Layout 2 (bits 2..3=2, bit 8=0): ww = A + 4 (A=bits[5..6]=0 => ww=4), wh = B + 2 (B=bits[7..8]? No, let's check!)
  ;; Layout 0 with bit 8=0, bits 2..3=1 -> layout 1: A=bits[5..6], B=bits[7..8].
  ;; Even simpler: layout 2 (bits 2..3 = 2 = #b10, bit 8 = 0) gives ww=A+4, wh=B+2; wait let's check via mode:
  ;; In astc.lisp: low=1 (mode & 3 != 0), H = mode[9] = 1, dual = mode[10] = 0.
  ;; R = (mode[0..1] << 1) | mode[4]: for 16 levels (4-bit), maxw = (R - 1) + 6 = 7 => R = 2 => mode[0..1]=1, mode[4]=0.
  ;; Wait: layout 2 (mode[2..3]=2, mode[8]=0): ww = bits(mode,5,2)+2? Let's use layout 0 with A=0 (ww=4), B=0 -> wh=4 via layout 1:
  ;; Actually mode = #x245: bits0..1=1, bits2..3=1 (layout 1), bit4=0 (R=2, H=1 -> 16 levels), bits5..6=2 (B=2 -> ww=4), bits7..8=0 (A=0 -> wh=4), bit9=1 (H=1), bit10=0 (dual=0)!
  ;; Header bits 11..12 = 0 (np=1), bits 13..16 = 12 (CEM 12: RGBA direct, 8 endpoint bytes = 64 bits).
  ;; 17 header + 64 colour + 64 weights = 145 > 128! So 8-level (3-bit, 48 weight bits) fits: 17 + 64 + 48 = 129 (1 bit over);
  ;; 4-level (2-bit, 32 weight bits) fits with 8-bit RGBA endpoints: 17 + 64 + 32 = 113 <= 128!
  ;; 4-level weights: R=3 (mode[0..1]=1, mode[4]=1), H=0 (bit9=0) -> maxw = 3-1 = 2 -> 4 levels {0, 21, 43, 64} (exact BC7 w4!).
  (let* ((mode #x042) ; bits0..1=2, bits2..3=0 (layout 0), bit4=0 (R=4->4 levels, 2-bit), bits5..6=2 (wh=4), bits7..8=0 (ww=4), H=0, dual=0
         (hdr (logior mode (ash 12 13))) ; np=1 (bits 11..12=0), cem=12 (bits 13..16)
         ;; 8 endpoint bytes at bit 17: r0 r1 g0 g1 b0 b1 a0 a1
         (c0 (logior r0 (ash r1 8) (ash g0 16) (ash g1 24)))
         (c1 (logior b0 (ash b1 8) (ash a0 16) (ash a1 24)))
         ;; Pack 16 2-bit weights (32 bits total) in bit-reversed order at top of w3
         (wb 0))
    (dotimes (k 16)
      (let ((lv (if rev-weights (logand (- 3 (ash k -2)) 3) (logand (ash k -2) 3))))
        (setq wb (logior wb (ash lv (* k 2))))))
    (let* ((w0 (logior hdr (wrap 32 (ash c0 17))))
           (w1 (logior (ash c0 -15) (wrap 32 (ash c1 17))))
           (w2 (ash c1 -15))
           (w3 (core::astc-rev32 wb)))
      (vector w0 w1 w2 w3))))

(defun ab-run-direct-4x4-quality-case (srgb)
  "Verify direct 4x4 1-partition 1-plane ASTC->BC7 fast-path (no-flip + anchor-flip, UNORM & sRGB):
   max channel delta <= 2 LSB and PSNR >= 42 dB against decoded ASTC reference."
  (let* ((w 8) (h 4) (bw 4) (bh 4) (nbx 2) (nblks 2) (src 16) (out (+ src (* nblks 4)))
         (blocks (vector (ab-make-1part-4x4 20 220 40 255 210 50 180 255 nil)
                         (ab-make-1part-4x4 15 180 60 40 240 25 215 245 t))))
    ;; Sanity check that astc-prepare marks info == #x44 (ww=4, wh=4, dual=0, np=1, solid=0)
    (let ((b0 (aref blocks 0)))
      (core::astc-prepare (aref b0 0) (aref b0 1) (aref b0 2) (aref b0 3) 4 4 srgb)
      (ab-check (format nil "direct-4x4-info-srgb~D" srgb) (aref core::*astc-blk* 0) #x44))
    (fill *ab-mem* 0)
    (dotimes (i nblks)
      (dotimes (j 4)
        (setf (aref *ab-mem* (+ src (* i 4) j)) (aref (aref blocks i) j))))
    (loop for v in (list (* w h) src out w nbx (- out 1) 16 (logior 4 srgb) bw bh 0 0
                         (texdec-recip-18 bw) (texdec-recip-18 bh) 0 h)
          for i from 0 do (setf (aref *ab-mem* i) v))
    (setf (aref *ab-frame* isel::+gf-ctl+) 1
          (aref *ab-frame* isel::+gf-param+) 0)
    (dotimes (k 7) (setf (aref *ab-frame* (+ isel::+gf-param+ 1 k)) (aref *ab-mem* k)))
    (dotimes (i nblks)
      (fill *ab-priv* 0)
      (ab-check (format nil "direct-4x4-srgb~D/wave-~D" srgb i)
                (isel::grvrun-wave *ab-frame* *ab-banks* 0 0 0 i) 0))
    (let ((worst 0) (sse 0) (nch 0))
      (dotimes (bx nblks)
        (let* ((b (aref blocks bx))
               (base (+ out (* bx 4)))
               (bw0 (aref *ab-mem* base)) (bw1 (aref *ab-mem* (+ base 1)))
               (bw2 (aref *ab-mem* (+ base 2))) (bw3 (aref *ab-mem* (+ base 3))))
          (core::astc-prepare (aref b 0) (aref b 1) (aref b 2) (aref b 3) 4 4 srgb)
          (dotimes (y 4)
            (dotimes (x 4)
              (let* ((want (core::astc-texel-of x y srgb))
                     (got (core::bc7-texel bw0 bw1 bw2 bw3 x y))
                     (dr (abs (- (logand got 255) (logand want 255))))
                     (dg (abs (- (logand (ash got -8) 255) (logand (ash want -8) 255))))
                     (db (abs (- (logand (ash got -16) 255) (logand (ash want -16) 255))))
                     (da (abs (- (ash got -24) (ash want -24)))))
                (setq worst (max worst dr dg db da)
                      sse (+ sse (* dr dr) (* dg dg) (* db db) (* da da))
                      nch (+ nch 4)))))))
      ;; PSNR >= 42 dB <=> MSE <= 255^2 / 10^4.2 = 4.101 <=> sse * 1000 <= nch * 4101
      (ab-check (format nil "direct-4x4-srgb~D/max-delta<=2" srgb) (<= worst 2) t)
      (ab-check (format nil "direct-4x4-srgb~D/psnr>=42dB" srgb) (<= (* sse 1000) (* nch 4101)) t)
      (format t "direct 4x4 srgb=~D: max_delta=~D LSB, sse=~D/~D ch (MSE=~,3F)~%"
              srgb worst sse nch (/ (float sse) (float nch))))))

(defun ab-run-perblock-nonsolid-case (name w h bw bh srgb)
  "Verify PerAstcBlock() on non-void-extent 8x8/12x12 blocks with NPOT dimensions against CPU reference."
  (let* ((nbx (floor (+ w (- bw 1)) bw))
         (nby (floor (+ h (- bh 1)) bh))
         (nblks (* nbx nby))
         (bc7-nx (floor (+ w 3) 4))
         (bc7-ny (floor (+ h 3) 4))
         (blocks (make-array nblks))
         (src 16)
         (out (+ src (* nblks 4))))
    (dotimes (i nblks)
      (setf (aref blocks i)
            (ab-make-1part-4x4 (logand (* (+ i 1) 37) 255) (logand (* (+ i 2) 53) 255)
                               (logand (* (+ i 3) 71) 255) 255
                               (logand (* (+ i 5) 41) 255) (logand (* (+ i 7) 29) 255)
                               (logand (* (+ i 11) 19) 255) 255 (= (logand i 1) 1))))
    (fill *ab-mem* 0)
    (dotimes (i nblks)
      (dotimes (j 4)
        (setf (aref *ab-mem* (+ src (* i 4) j)) (aref (aref blocks i) j))))
    (loop for v in (list (* w h) src out w nbx (- out 1) (* 16 (ceiling nblks 16))
                         (logior 4 srgb) bw bh 0 0 (texdec-recip-18 bw) (texdec-recip-18 bh) 0 h)
          for i from 0 do (setf (aref *ab-mem* i) v))
    (setf (aref *ab-frame* isel::+gf-ctl+) 1
          (aref *ab-frame* isel::+gf-param+) 0)
    (dotimes (k 7) (setf (aref *ab-frame* (+ isel::+gf-param+ 1 k)) (aref *ab-mem* k)))
    (dotimes (i nblks)
      (fill *ab-priv* 0)
      (ab-check (format nil "~A/wave-~D" name i)
                (isel::grvrun-wave *ab-frame* *ab-banks* (floor i 16) 0 0 (mod i 16)) 0))
    (let ((diff 0))
      (dotimes (by bc7-ny)
        (dotimes (bx bc7-nx)
          (let* ((want (ab-cpu-ref-block blocks nbx w h bw bh srgb bx by))
                 (base (+ out (* (+ (* by bc7-nx) bx) 4))))
            (dotimes (j 4)
              (unless (= (aref *ab-mem* (+ base j)) (aref want j))
                (incf diff))))))
      (ab-check (format nil "~A/bit-exact" name) diff 0))))

(defun ab-check-recip-18 ()
  "Exhaustively verify (x * texdec-recip-18(d)) >> 18 == floor(x / d) for d in {4,5,6,8,10,12}, x in [0..16384]."
  (let ((bad 0))
    (dolist (d '(4 5 6 8 10 12))
      (let ((r (texdec-recip-18 d)))
        (dotimes (x 16385)
          (unless (= (ash (* x r) -18) (floor x d))
            (incf bad)))))
    (ab-check "recip-18-exact-0..16384" bad 0)))

(defun run-astc-bc7-grv-test ()
  (let ((dump-dir (and (fboundp '%setting) (%setting "astc-bc7-dump-dir"))))
    ;; 1. Build grv graph for Private-memory grvrun execution & test all footprints / edge sizes / sRGB / stride
    (setq *sxg-cd-priv-binding* 3 *sxg-cd-priv-shift* 2
          isel::*grv-group-log2* 4 *sxg-group-y-log2* 0 *sx-image-io* 0)
    (ab-check "texdecg-body-grvrun" (texdecg-body +texdec-astc+ 2) 1)
    (isel::grvrun-prepare)
    (ab-run-case "astc-4x4-8x8-unorm"    8  8  4  4 0 0)
    (ab-run-case "astc-4x4-8x8-srgb"     8  8  4  4 1 0)
    (ab-run-case "astc-6x6-13x11-unorm" 13 11  6  6 0 0)
    (ab-run-case "astc-8x8-13x11-srgb"  13 11  8  8 1 0)
    (ab-run-case "astc-10x8-13x11-pad"  13 11 10  8 0 16)
    (ab-run-case "astc-12x12-13x11"     13 11 12 12 0 0)
    (ab-run-case "astc-4x4-1x1"          1  1  4  4 0 0)
    (ab-run-case "astc-6x6-2x2"          2  2  6  6 0 0)
    (ab-run-case "astc-8x8-3x3"          3  3  8  8 1 0)
    (ab-run-collapse-case)
    (ab-run-direct-4x4-quality-case 0)
    (ab-run-direct-4x4-quality-case 1)
    (ab-run-perblock-nonsolid-case "perblk-8x8-13x11-nonsolid" 13 11 8 8 0)
    (ab-run-perblock-nonsolid-case "perblk-12x12-13x11-nonsolid" 13 11 12 12 0)
    (ab-check-recip-18)

    ;; 2. Verify compact local frame (<= 64w, down from 77w) and BC7 Mode 6 PSNR on smooth RGB & RGBA gradients
    (ab-check "astc->bc7 frame<=61w" (<= (texdecg-frame +texdec-astc+ 2) 61) t)
    (ab-check "astc->bc7 scratch-need=0" (sxg-cd-scratch-words (texdecg-frame +texdec-astc+ 2) 1) 0)
    (let ((mse-rgb 0) (mse-rgba 0))
      ;; Smooth opaque RGB gradient
      (dotimes (y 4)
        (dotimes (x 4)
          (core::bc7-px-set (+ (* y 4) x)
                            (logior (+ 20 (* x 60)) (ash (- 220 (* x 50)) 8) (ash (+ 40 (* x 40)) 16) (ash 255 24)))))
      (core::bc7-encode-mode6)
      (dotimes (y 4)
        (dotimes (x 4)
          (let* ((want (aref core::*bc7-px* (+ (* y 4) x)))
                 (got (core::bc7-texel (aref core::*bc7-out* 0) (aref core::*bc7-out* 1)
                                       (aref core::*bc7-out* 2) (aref core::*bc7-out* 3) x y))
                 (dr (- (logand got 255) (logand want 255)))
                 (dg (- (logand (ash got -8) 255) (logand (ash want -8) 255)))
                 (db (- (logand (ash got -16) 255) (logand (ash want -16) 255)))
                 (da (- (ash got -24) (ash want -24))))
            (setq mse-rgb (+ mse-rgb (* dr dr) (* dg dg) (* db db) (* da da))))))
      ;; Smooth diagonal RGBA gradient
      (dotimes (y 4)
        (dotimes (x 4)
          (let ((t4 (+ x y)))
            (core::bc7-px-set (+ (* y 4) x)
                              (logior (- 240 (* t4 30)) (ash (+ 10 (* t4 32)) 8)
                                      (ash (- 200 (* t4 25)) 16) (ash (- 255 (* t4 35)) 24))))))
      (core::bc7-encode-mode6)
      (dotimes (y 4)
        (dotimes (x 4)
          (let* ((want (aref core::*bc7-px* (+ (* y 4) x)))
                 (got (core::bc7-texel (aref core::*bc7-out* 0) (aref core::*bc7-out* 1)
                                       (aref core::*bc7-out* 2) (aref core::*bc7-out* 3) x y))
                 (dr (- (logand got 255) (logand want 255)))
                 (dg (- (logand (ash got -8) 255) (logand (ash want -8) 255)))
                 (db (- (logand (ash got -16) 255) (logand (ash want -16) 255)))
                 (da (- (ash got -24) (ash want -24))))
            (setq mse-rgba (+ mse-rgba (* dr dr) (* dg dg) (* db db) (* da da))))))
      ;; 64 channels total: PSNR >= 42 dB => total SSE <= 262 (MSE <= 4.10); >= 38 dB => total SSE <= 659
      (ab-check "bc7-opaque-grad PSNR>=42dB" (<= mse-rgb 262) t)
      (ab-check "bc7-rgba-grad PSNR>=38dB" (<= mse-rgba 659) t)
      (format t "bc7enc quality: opaque-grad SSE=~D/64, rgba-grad SSE=~D/64 (frame=~Dw)~%"
              mse-rgb mse-rgba (texdecg-frame +texdec-astc+ 2)))

    ;; 3. Compile via grvspv (Vulkan compute SPIR-V)
    (setq isel::*grv-group-log2* 6
          *sxg-cd-priv-binding* 3 *sxg-cd-priv-shift* 2
          isel:*gs-sb-flat* 1 isel:*gs-sb-set* 1 isel:*gs-sb-base* 2 isel:*gs-sb-readonly* 0
          isel:*gs-local-x* 64 isel:*gs-local-y* 1 isel:*gs-local-z* 1
          isel:*gs-nan-preserve* 0 isel:*gs-denorm-preserve* 0
          isel:*gs-use-iface* 0 isel:*gs-harness* 0
          isel:*gs-const-pool-words* +sxg-cd-pool-words+
          isel:*gs-priv-words* (texdecg-frame +texdec-astc+ 2))
    (dotimes (i +sxg-cd-pool-words+)
      (setf (aref isel:*gs-const-pool-data* i) (aref *sxg-cd-pool-data* i)))
    (ab-check "texdecg-body-spv" (texdecg-body +texdec-astc+ 2) 1)
    (let ((n (isel:grvspv-compile-stage (gfx-code shade-stage compute))))
      (ab-check "grvspv-why" isel:*grvspv-why* 0)
      (ab-check "grvspv-words>0" (> n 0) t)
      (format t "grvspv astc->bc7 compute: ~D words (priv=~D)~%" n isel:*gs-priv-words*)
      (when (and dump-dir (> n 0))
        (ab-dump-u32s (format nil "~A/astc_bc7.spv" dump-dir) isel:*gs-words* n)))

    ;; 3. Compile via grvdxil (DX12 compute cs_6_0)
    (let ((prev-local *sxg-cd-local-allow*))
      (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0
            *sxg-cd-priv-binding* 2 *sxg-cd-priv-shift* 6
            *sxg-cd-local-allow* 1)
      (ab-check "texdecg-body-dxil" (texdecg-body +texdec-astc+ 2) 1)
      (ab-check "astc-bc7-scratch-local=0" (sxg-cd-scratch-words (texdecg-frame +texdec-astc+ 2)) 0)
      (setq *sxg-cd-local-allow* prev-local)
      (ab-check "astc-bc7-scratch-default>0" (> (sxg-cd-scratch-words (texdecg-frame +texdec-astc+ 2)) 0) t))
    (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
    (let ((len (isel:grvdxil-compile-stage +dxil-stage-cs+)))
      (ab-check "grvdxil-why" isel:*grvdxil-why* 0)
      (ab-check "grvdxil-bytes>0" (> len 0) t)
      (format t "grvdxil astc->bc7 cs_6_0: ~D bytes (frame=~D)~%" len (texdecg-frame +texdec-astc+ 2))
      (when (and dump-dir (> len 0))
        (ab-dump-bytes (format nil "~A/astc_bc7.dxo" dump-dir) (isa.dxil:dxm-out isel:*gd-m*) len))))

  (if (= *ab-fail* 0)
      (format t "PASS: astc_bc7_grv (grvrun 10 cases + grvspv + grvdxil, 0 failures)~%")
      (error "astc_bc7_grv failed with ~D errors" *ab-fail*)))

(run-astc-bc7-grv-test)
