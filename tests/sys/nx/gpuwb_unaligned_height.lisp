;;;; gpuwb_unaligned_height.lisp - verify unaligned-height block-linear GPU RTWB eligibility & partial-band copy.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defparameter *rtwb-test-buf* (make-array (* 8 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0))

(defun rtwb-test-copy-to-wmem (wb-off pa bytes)
  (declare (type (unsigned-byte 32) wb-off bytes) (type (unsigned-byte 64) pa))
  (let ((buf *rtwb-test-buf*))
    (dotimes (i bytes)
      (wmem-write 8 (+ pa i) (aref buf (+ wb-off i)))))
  nil)

(defun rtwb-test-pixel (x y kind)
  (declare (type (unsigned-byte 32) x y kind))
  (if (= kind 0)
      ;; Z24S8 pattern: 24-bit depth in low bits, 8-bit stencil in high byte
      (let ((z24 (logand (+ (* y 1315423911) (* x 2654435761) #x13579B) #xFFFFFF))
            (st  (logand (+ (* x 7) (* y 13) #x2A) #xFF)))
        (logior z24 (ash st 24)))
      ;; RGBA8 pattern
      (logior #xFF000000
              (logand (+ (* x 5) 17) #xFF)
              (ash (logand (+ (* y 9) 31) #xFF) 8)
              (ash (logand (+ (* (+ x y) 11) 7) #xFF) 16))))

(defun run-unaligned-case (label w h bh kind &optional (gva-off 0))
  (declare (type (unsigned-byte 32) w h bh kind gva-off))
  (let* ((wb (* w 4))
         (bl-bytes (mx-bl-size wb h 1 bh 0))
         (guard-bytes 4096)
         (total-bytes (+ bl-bytes guard-bytes))
         (gva (+ #x10000000 gva-off))
         (pa-base (+ #x100000000 gva-off))
         (buf *rtwb-test-buf*)
         (sentinel #xA5)
         (active-mis 0)
         (pad-mis 0)
         (guard-mis 0))
    (assert (mx-rtwb-whole-gobs-p w h 4 wb bh 0))
    ;; Zero the simulated GPU RTWB readback buffer (matches rtwbgrv writing 0 for y >= h),
    ;; then populate every active pixel (0 <= x < w, 0 <= y < h) using scalar mx-bl-offset.
    (dotimes (i bl-bytes)
      (setf (aref buf i) 0))
    (dotimes (y h)
      (dotimes (x w)
        (let ((off (mx-bl-offset (* x 4) y 0 wb h bh 0))
              (val (rtwb-test-pixel x y kind)))
          (setf (aref buf off)       (logand val #xFF)
                (aref buf (+ off 1)) (logand (ash val -8) #xFF)
                (aref buf (+ off 2)) (logand (ash val -16) #xFF)
                (aref buf (+ off 3)) (logand (ash val -24) #xFF)))))
    ;; Fill guest RAM [pa-base, pa-base + bl-bytes + guard-bytes) with sentinel #xA5.
    (dotimes (i total-bytes)
      (wmem-write 8 (+ pa-base i) sentinel))
    ;; Execute the production RTWB copy macro.
    (mx-wb-copy-pixels-to-wmem gva wb h bh 0 bl-bytes rtwb-test-copy-to-wmem)
    ;; 1. Verify every active pixel (y < h) matches scalar reference.
    (dotimes (y h)
      (dotimes (x w)
        (let* ((off (mx-bl-offset (* x 4) y 0 wb h bh 0))
               (got (logior (wmem-read 8 (+ pa-base off))
                            (ash (wmem-read 8 (+ pa-base off 1)) 8)
                            (ash (wmem-read 8 (+ pa-base off 2)) 16)
                            (ash (wmem-read 8 (+ pa-base off 3)) 24)))
               (exp (rtwb-test-pixel x y kind)))
          (unless (= got exp)
            (setq active-mis (+ active-mis 1))))))
    ;; 2. Verify every padding row (h <= y < aligned-h) still holds sentinel #xA5 (zero corruption!).
    (let* ((blk-h (ash 8 bh))
           (aligned-h (* (mx-bl-block-rows h bh) blk-h)))
      (loop for y from h below aligned-h do
        (dotimes (x w)
          (let ((off (mx-bl-offset (* x 4) y 0 wb h bh 0)))
            (dotimes (k 4)
              (unless (= (wmem-read 8 (+ pa-base off k)) sentinel)
                (setq pad-mis (+ pad-mis 1))))))))
    ;; 3. Verify guard page past bl-bytes still holds sentinel #xA5.
    (dotimes (i guard-bytes)
      (unless (= (wmem-read 8 (+ pa-base bl-bytes i)) sentinel)
        (setq guard-mis (+ guard-mis 1))))
    (format t "~A active-mis=~D pad-mis=~D guard-mis=~D~%" label active-mis pad-mis guard-mis)))

(defun run-gpuwb-unaligned-height-tests ()
  (gmmu-reset)
  (gmmu-map #x10000000 #x100000000 #x800000 0)
  ;; Predicate checks
  (assert (mx-rtwb-whole-gobs-p 1200 900 4 4800 4 0))
  (assert (mx-rtwb-whole-gobs-p 1600 900 4 6400 4 0))
  (assert (mx-rtwb-whole-gobs-p 1280 720 4 5120 4 0))
  (assert (mx-rtwb-whole-gobs-p 64 5 4 256 2 0))
  (assert (not (mx-rtwb-whole-gobs-p 100 900 4 400 4 0)))
  (assert (not (mx-rtwb-whole-gobs-p 64 64 4 320 0 1)))
  (assert (not (mx-rtwb-whole-gobs-p 64 64 4 256 6 0)))
  (format t "predicates OK~%")
  ;; Parity + zero-corruption checks
  (run-unaligned-case "1200x900-bh4-z24s8" 1200 900 4 0)
  (run-unaligned-case "1600x900-bh4-rgba8" 1600 900 4 1)
  (run-unaligned-case "64x5-bh2-tail-only" 64 5 2 0)
  (run-unaligned-case "64x20-bh2-gobs+tail" 64 20 2 1)
  (run-unaligned-case "64x40-bh2-blk+gob" 64 40 2 0)
  (run-unaligned-case "64x20-bh2-unaligned-gva" 64 20 2 1 4))

(run-gpuwb-unaligned-height-tests)
