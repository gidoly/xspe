;; BC4, BC5, BC6H, BC7 and E5B9G9R9 blocks decoded (src/lib/texfmt/bc.lisp), printed as texels so
;; core_bcn_scarletnx cross-checks BC4..BC7 bit-for-bit against ScarletNX's tests/support/bcn.c.
(in-package :core)

(defvar *bcn-seed* 12345)
(defun bcn-rnd ()
  (setq *bcn-seed* (logand (+ (* *bcn-seed* 1664525) 1013904223) #xFFFFFFFF)))

(defun bcn-lo64 (a) (ldb (byte 32 0) a))
(defun bcn-hi64 (a) (ldb (byte 32 32) a))

(defun print-blk (tag fn w0 w1 w2 w3 bits)
  (format t "~A:" tag)
  (dotimes (y 4)
    (dotimes (x 4)
      (let ((v (funcall fn w0 w1 w2 w3 x y)))
        (ecase bits
          (16 (format t " ~4,'0X" v))
          (32 (format t " ~8,'0X" v))
          (64 (format t " ~16,'0X" v))))))
  (terpri))

(let ((idx (loop for i below 16 sum (ash (mod i 8) (* 3 i)))))
  ;; BC4 UNORM: 8-value, 6-value, and PRNG blocks
  (let ((fn (lambda (w0 w1 w2 w3 x y) (declare (ignore w2 w3)) (bc4-unorm-texel w0 w1 x y))))
    (let ((a (logior 200 (ash 100 8) (ash idx 16))))
      (print-blk "bc4u-8val" fn (bcn-lo64 a) (bcn-hi64 a) 0 0 16))
    (let ((a (logior 50 (ash 150 8) (ash idx 16))))
      (print-blk "bc4u-6val" fn (bcn-lo64 a) (bcn-hi64 a) 0 0 16))
    (dotimes (k 4)
      (print-blk (format nil "bc4u-rnd-~D" k) fn (bcn-rnd) (bcn-rnd) 0 0 16)))

  ;; BC4 SNORM: 6-value (-128 clamp), 8-value, and PRNG blocks
  (let ((fn (lambda (w0 w1 w2 w3 x y) (declare (ignore w2 w3)) (bc4-snorm-texel w0 w1 x y))))
    (let ((a (logior #x80 (ash #x7F 8) (ash idx 16))))
      (print-blk "bc4s-6val" fn (bcn-lo64 a) (bcn-hi64 a) 0 0 16))
    (let ((a (logior #x7F (ash 0 8) (ash idx 16))))
      (print-blk "bc4s-8val" fn (bcn-lo64 a) (bcn-hi64 a) 0 0 16))
    (dotimes (k 4)
      (print-blk (format nil "bc4s-rnd-~D" k) fn (bcn-rnd) (bcn-rnd) 0 0 16)))

  ;; BC5 UNORM & SNORM
  (print-blk "bc5u-edge" #'bc5-unorm-texel #x000000FF 0 #x0000FF00 0 32)
  (dotimes (k 4)
    (print-blk (format nil "bc5u-rnd-~D" k) #'bc5-unorm-texel (bcn-rnd) (bcn-rnd) (bcn-rnd) (bcn-rnd) 32))
  (print-blk "bc5s-edge" #'bc5-snorm-texel #x00000080 0 #x0000007F 0 32)
  (dotimes (k 4)
    (print-blk (format nil "bc5s-rnd-~D" k) #'bc5-snorm-texel (bcn-rnd) (bcn-rnd) (bcn-rnd) (bcn-rnd) 32)))

;; BC6H UF16 & SF16: mode 11, reserved mode 31, plus all 14 mode codes
(let ((m11 (logior 3 (ash #x3FF 35) (ash #x200 45) (ash 15 68)))
      (m11s (logior 3 (ash #x201 5)))
      (modes '(0 1 2 6 10 14 18 22 26 30 3 7 11 15)))
  (print-blk "bc6u-m11" #'bc6h-uf16-texel (bcn-lo64 m11) (bcn-hi64 m11)
             (bcn-lo64 (ash m11 -64)) (bcn-hi64 (ash m11 -64)) 64)
  (print-blk "bc6s-m11" #'bc6h-sf16-texel (bcn-lo64 m11s) (bcn-hi64 m11s)
             (bcn-lo64 (ash m11s -64)) (bcn-hi64 (ash m11s -64)) 64)
  (print-blk "bc6u-res" #'bc6h-uf16-texel #x1F 0 0 0 64)
  (dolist (m modes)
    (let* ((mask (if (< m 2) 3 31))
           (w0 (logior (logand (bcn-rnd) (logxor #xFFFFFFFF mask)) m))
           (w1 (bcn-rnd)) (w2 (bcn-rnd)) (w3 (bcn-rnd)))
      (print-blk (format nil "bc6u-mode-~D" m) #'bc6h-uf16-texel w0 w1 w2 w3 64)
      (print-blk (format nil "bc6s-mode-~D" m) #'bc6h-sf16-texel w0 w1 w2 w3 64))))

;; BC7: mode 6, invalid mode 0, plus all 8 modes (0..7)
(let ((m6 (logior #x40 (ash 127 7) (ash 127 28) (ash 127 42) (ash 127 49) (ash 127 56) (ash 1 63) (ash 15 68))))
  (print-blk "bc7-m6" #'bc7-texel (bcn-lo64 m6) (bcn-hi64 m6)
             (bcn-lo64 (ash m6 -64)) (bcn-hi64 (ash m6 -64)) 32)
  (print-blk "bc7-invalid" #'bc7-texel 0 #xFFFFFFFF #xFFFFFFFF #xFFFFFFFF 32)
  (dotimes (m 8)
    (dotimes (k 2)
      (let* ((w0 (logior (logand (bcn-rnd) #xFFFFFF00) (ash 1 m)))
             (w1 (bcn-rnd)) (w2 (bcn-rnd)) (w3 (bcn-rnd)))
        (print-blk (format nil "bc7-m~D-~D" m k) #'bc7-texel w0 w1 w2 w3 32)))))

;; E5B9G9R9 (not present in ScarletNX bcn.c; verified up to the marker above)
(format t "--- e5b9g9r9 ---~%")
(format t "e5b9g9r9-1: ~16,'0X~%" (e5b9g9r9-texel (logior 256 (ash 128 9) (ash 15 27))))
(format t "e5b9g9r9-2: ~16,'0X~%" (e5b9g9r9-texel (logior 1 (ash 24 27))))
(format t "e5b9g9r9-3: ~16,'0X~%" (e5b9g9r9-texel 1))
