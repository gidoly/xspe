;; ASTC LDR blocks decoded across all 14 2D footprints (src/lib/texfmt/astc.lisp), printed as texels so
;; core_astc_scarletnx cross-checks them bit-for-bit against ScarletNX's tests/support/astc.c.
(in-package :core)

(defvar *astc-seed* 67890)
(defun astc-rnd ()
  (setq *astc-seed* (logand (+ (* *astc-seed* 1664525) 1013904223) #xFFFFFFFF)))

(defun print-astc-samples (tag w0 w1 w2 w3 bw bh srgb full)
  (format t "~A:" tag)
  (if full
      (dotimes (y bh)
        (dotimes (x bw)
          (format t " ~8,'0X" (astc-texel w0 w1 w2 w3 bw bh x y srgb))))
      (dolist (pt (list (list 0 0) (list (- bw 1) 0) (list (floor bw 2) (floor bh 2)) (list (- bw 1) (- bh 1))))
        (format t " ~8,'0X" (astc-texel w0 w1 w2 w3 bw bh (first pt) (second pt) srgb))))
  (terpri))

;; 1. Void extent and non-void block infill across all 14 footprints (UNORM and sRGB)
(let ((footprints '((4 4) (5 4) (5 5) (6 5) (6 6) (8 5) (8 6) (8 8) (10 5) (10 6) (10 8) (10 10) (12 10) (12 12)))
      (ve-w0 #xFFFFFDFC) (ve-w1 #xFFFFFFFF)
      (ve-w2 (logior #x00FF (ash #x4080 16))) (ve-w3 (logior #xFFFF (ash #x8000 16)))
      (cem0-w0 (ldb (byte 32 0) (logior #x42 (ash #x20 17) (ash #xE0 25))))
      (cem0-w1 (ash #xE0 -7)))
  (dolist (fp footprints)
    (let ((bw (first fp)) (bh (second fp)))
      (print-astc-samples (format nil "ve-~Dx~D-unorm" bw bh) ve-w0 ve-w1 ve-w2 ve-w3 bw bh 0 nil)
      (print-astc-samples (format nil "ve-~Dx~D-srgb" bw bh) ve-w0 ve-w1 ve-w2 ve-w3 bw bh 1 nil)
      (print-astc-samples (format nil "fill-~Dx~D" bw bh) cem0-w0 cem0-w1 #x55AA33CC #xF0F00F0F bw bh 0 nil))))

;; 2. Error cases
(print-astc-samples "err-hdr-ve" #xFFFFFFFC #xFFFFFFFF 0 0 4 4 0 t)
(print-astc-samples "err-bad-ve" #x00000DFC 0 0 0 4 4 0 t)
(print-astc-samples "err-bad-mode" 0 0 0 0 4 4 0 t)
(print-astc-samples "err-hdr-cem" (logior #x42 (ash 2 13)) 0 0 0 4 4 0 t)

;; 3. CEM 0, 8, 12, 2-partition (seed 42), dual-plane, and sRGB blocks (full 4x4)
(let ((c0-w0 (ldb (byte 32 0) (logior #x42 (ash #x20 17) (ash #xE0 25)))) (c0-w1 (ash #xE0 -7)))
  (print-astc-samples "cem0-w0" c0-w0 c0-w1 0 0 4 4 0 t)
  (print-astc-samples "cem0-w64" c0-w0 c0-w1 0 #xFFFFFFFF 4 4 0 t)
  (print-astc-samples "cem0-srgb" c0-w0 c0-w1 #x12345678 #x9ABCDEF0 4 4 1 t))

(let* ((blk8 (logior #x42 (ash 8 13) (ash 10 17) (ash 200 25) (ash 20 33) (ash 180 41) (ash 30 49) (ash 160 57)))
       (blk12 (logior #x42 (ash 12 13) (ash 16 17) (ash 240 25) (ash 32 33) (ash 224 41) (ash 48 49) (ash 208 57)
                      (ash 64 65) (ash 192 73))))
  (print-astc-samples "cem8" (ldb (byte 32 0) blk8) (ldb (byte 32 32) blk8) (ldb (byte 32 64) blk8) #xA55A3C3C 4 4 0 t)
  (print-astc-samples "cem12" (ldb (byte 32 0) blk12) (ldb (byte 32 32) blk12) (ldb (byte 32 64) blk12) #x11223344 4 4 0 t))

(let* ((w0 (logior #x42 (ash 1 11) (ash 42 13)))
       (w1 #xE0C04020) (w2 #x109030B0) (w3 #x78563412))
  (print-astc-samples "part2" w0 w1 w2 w3 4 4 0 t))

(let* ((w0 (logior #x402 (ash 8 13) (ash #x55 17)))
       (w1 #x8844CC22) (w2 #x0F0F0F0F) (w3 #xCAFEBABE))
  (print-astc-samples "dual" w0 w1 w2 w3 4 4 0 t))

;; 4. PRNG blocks (forcing valid non-void mode #x42)
(dolist (fp '((4 4) (6 5) (8 8) (12 12)))
  (let ((bw (first fp)) (bh (second fp)))
    (dotimes (k 2)
      (let* ((w0 (logior (logand (astc-rnd) #xFFFFF800) #x42))
             (w1 (astc-rnd)) (w2 (astc-rnd)) (w3 (astc-rnd)))
        (print-astc-samples (format nil "rnd-~Dx~D-~D" bw bh k) w0 w1 w2 w3 bw bh (mod k 2) (= bw 4))))))
