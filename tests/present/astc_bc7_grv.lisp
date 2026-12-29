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
         (invocs (* bc7-nx bc7-ny)))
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
                         (logior 4 srgb) bw bh 0 0 0 0 pad-stride)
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

    ;; 2. Compile via grvspv (Vulkan compute SPIR-V)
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
    (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0
          *sxg-cd-priv-binding* 2 *sxg-cd-priv-shift* 6)
    (ab-check "texdecg-body-dxil" (texdecg-body +texdec-astc+ 2) 1)
    (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
    (let ((len (isel:grvdxil-compile-stage +dxil-stage-cs+)))
      (ab-check "grvdxil-why" isel:*grvdxil-why* 0)
      (ab-check "grvdxil-bytes>0" (> len 0) t)
      (format t "grvdxil astc->bc7 cs_6_0: ~D bytes (frame=~D)~%" len (texdecg-frame +texdec-astc+ 2))
      (when (and dump-dir (> len 0))
        (ab-dump-bytes (format nil "~A/astc_bc7.dxo" dump-dir) (isa.dxil:dxm-out isel:*gd-m*) len))))

  (if (= *ab-fail* 0)
      (format t "PASS: astc_bc7_grv (grvrun 9 cases + grvspv + grvdxil, 0 failures)~%")
      (error "astc_bc7_grv failed with ~D errors" *ab-fail*)))

(run-astc-bc7-grv-test)
