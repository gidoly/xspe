;;;; bc7enc.lisp - Unit tests for pure-integer BC7 Mode 6 block encoder (src/lib/texfmt/bc7enc.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defvar *bc7e-fail* 0)

(defun bc7e-check (name ok detail)
  (unless ok
    (setq *bc7e-fail* (+ *bc7e-fail* 1))
    (format t "FAIL ~A: ~A~%" name detail)))

(defun bc7e-pack-rgba (r g b a)
  (logior (logand r 255) (ash (logand g 255) 8) (ash (logand b 255) 16) (ash (logand a 255) 24)))

(defun bc7e-max-err (name max-allowed &optional exact-alpha)
  (bc7-encode-mode6)
  (let ((w0 (aref *bc7-out* 0)) (w1 (aref *bc7-out* 1))
        (w2 (aref *bc7-out* 2)) (w3 (aref *bc7-out* 3))
        (worst 0) (worst-a 0))
    (dotimes (y 4)
      (dotimes (x 4)
        (let* ((k (+ (* y 4) x))
               (want (aref *bc7-px* k))
               (got (bc7-texel w0 w1 w2 w3 x y))
               (dr (abs (- (logand got 255) (logand want 255))))
               (dg (abs (- (logand (ash got -8) 255) (logand (ash want -8) 255))))
               (db (abs (- (logand (ash got -16) 255) (logand (ash want -16) 255))))
               (da (abs (- (ash got -24) (ash want -24)))))
          (setq worst (max worst dr dg db da)
                worst-a (max worst-a da)))))
    (bc7e-check name (<= worst max-allowed)
                (format nil "worst channel err ~D > ~D (w=~8,'0X ~8,'0X ~8,'0X ~8,'0X)"
                        worst max-allowed w0 w1 w2 w3))
    (when exact-alpha
      (bc7e-check (format nil "~A/alpha" name) (= worst-a 0)
                  (format nil "alpha err ~D /= 0" worst-a)))))

(defun bc7e-fill-solid (r g b a)
  (let ((px (bc7e-pack-rgba r g b a)))
    (dotimes (k 16) (bc7-px-set k px))))

(defun run-bc7enc-tests ()
  ;; 1. Solid blocks: even, odd, mixed, opaque black/white, transparent
  (bc7e-fill-solid 0 0 0 0)       (bc7e-max-err "solid-zero" 0 t)
  (bc7e-fill-solid 255 255 255 255) (bc7e-max-err "solid-white" 0 t)
  (bc7e-fill-solid #x40 #x80 #xC0 #xFE) (bc7e-max-err "solid-even" 0 t)
  (bc7e-fill-solid #x41 #x81 #xC1 #xFF) (bc7e-max-err "solid-odd" 0 t)
  (bc7e-fill-solid #x40 #x80 #xC0 #xFF) (bc7e-max-err "solid-mixed-255" 0 t)
  (bc7e-fill-solid #x00 #x41 #x80 #xFE) (bc7e-max-err "solid-mixed-0" 0 t)
  (bc7e-fill-solid #x00 #x00 #x00 #xFF) (bc7e-max-err "solid-opaque-black" 1 t)

  ;; 2. Smooth 1D horizontal opaque RGB gradient (anchor flip + exact alpha 255)
  (dotimes (y 4)
    (dotimes (x 4)
      (bc7-px-set (+ (* y 4) x)
                  (bc7e-pack-rgba (+ 20 (* x 60)) (- 220 (* x 50)) (+ 40 (* x 40)) 255))))
  (bc7e-max-err "grad-opaque-rgb" 4 t)

  ;; 3. Smooth diagonal RGBA gradient (varying alpha + anchor >= 8 flip test)
  (dotimes (y 4)
    (dotimes (x 4)
      (let ((t4 (+ x y)))
        (bc7-px-set (+ (* y 4) x)
                    (bc7e-pack-rgba (- 240 (* t4 30)) (+ 10 (* t4 32)) (- 200 (* t4 25)) (- 255 (* t4 35)))))))
  (bc7e-max-err "grad-diagonal-rgba" 10)

  ;; 4. Transparent linear RGB gradient (exact alpha 0)
  (dotimes (y 4)
    (dotimes (x 4)
      (bc7-px-set (+ (* y 4) x)
                  (bc7e-pack-rgba (+ 10 (* (+ (* y 4) x) 15)) (+ 5 (* (+ (* y 4) x) 10)) 128 0))))
  (bc7e-max-err "grad-transparent" 10 t)

  ;; 5. Orthogonal 2D RGB plane (exact alpha 255 preserved even when channels span a 2D plane)
  (dotimes (y 4)
    (dotimes (x 4)
      (bc7-px-set (+ (* y 4) x)
                  (bc7e-pack-rgba (+ 20 (* x 60)) (- 220 (* x 50)) (+ 40 (* y 40)) 255))))
  (bc7e-max-err "grad-2d-plane" 68 t)

  ;; 6. Quantized endpoint collapse (len2 == 0 when p0=p1=1 maps 100 and 101 both to 101)
  (dotimes (k 16)
    (bc7-px-set k (bc7e-pack-rgba (if (< k 8) 100 101) 100 100 255)))
  (bc7e-max-err "endpoint-collapse-len0" 1 t)

  ;; 7. Direct 4x4 ASTC->BC7 Mode 6 fast-path (bc7-encode-direct-mode6):
  ;;    exact 4-bit ASTC weights (0,4,9,13,17,21,26,30,34,38,43,47,51,55,60,64) + anchor-bit-3 flip + solid fallback
  (flet ((check-direct (name e0 e1 ws max-allowed exact-a)
           (let* ((w0 (logior (aref ws 0) (ash (aref ws 1) 8) (ash (aref ws 2) 16) (ash (aref ws 3) 24)))
                  (w1 (logior (aref ws 4) (ash (aref ws 5) 8) (ash (aref ws 6) 16) (ash (aref ws 7) 24)))
                  (w2 (logior (aref ws 8) (ash (aref ws 9) 8) (ash (aref ws 10) 16) (ash (aref ws 11) 24)))
                  (w3 (logior (aref ws 12) (ash (aref ws 13) 8) (ash (aref ws 14) 16) (ash (aref ws 15) 24))))
             (bc7-encode-direct-mode6 e0 e1 w0 w1 w2 w3)
             (let ((bw0 (aref *bc7-out* 0)) (bw1 (aref *bc7-out* 1))
                   (bw2 (aref *bc7-out* 2)) (bw3 (aref *bc7-out* 3))
                   (worst 0) (worst-a 0))
               (dotimes (y 4)
                 (dotimes (x 4)
                   (let* ((k (+ (* y 4) x))
                          (wk (aref ws k))
                          (iw (- 64 wk))
                          (wr (ash (+ (* (logand e0 255) iw) (* (logand e1 255) wk) 32) -6))
                          (wg (ash (+ (* (logand (ash e0 -8) 255) iw) (* (logand (ash e1 -8) 255) wk) 32) -6))
                          (wb (ash (+ (* (logand (ash e0 -16) 255) iw) (* (logand (ash e1 -16) 255) wk) 32) -6))
                          (wa (ash (+ (* (ash e0 -24) iw) (* (ash e1 -24) wk) 32) -6))
                          (got (bc7-texel bw0 bw1 bw2 bw3 x y))
                          (dr (abs (- (logand got 255) wr)))
                          (dg (abs (- (logand (ash got -8) 255) wg)))
                          (db (abs (- (logand (ash got -16) 255) wb)))
                          (da (abs (- (ash got -24) wa))))
                     (setq worst (max worst dr dg db da)
                           worst-a (max worst-a da)))))
               (bc7e-check name (<= worst max-allowed)
                           (format nil "worst channel err ~D > ~D" worst max-allowed))
               (when exact-a
                 (bc7e-check (format nil "~A/alpha" name) (= worst-a 0)
                             (format nil "alpha err ~D /= 0" worst-a)))))))
    ;; No anchor flip (w[0]=0 -> idx[0]=0), 16-level ASTC weights match BC7 w4 exactly -> max delta <= 1 LSB
    (check-direct "direct-no-flip"
                  (bc7e-pack-rgba 20 220 40 255) (bc7e-pack-rgba 200 70 160 255)
                  #(0 4 9 13 17 21 26 30 34 38 43 47 51 55 60 64) 1 t)
    ;; Anchor-bit-3 flip (w[0]=64 -> idx[0]=15 >= 8), reversed weights + varying alpha -> max delta <= 1 LSB
    (check-direct "direct-anchor-flip"
                  (bc7e-pack-rgba 15 180 60 32) (bc7e-pack-rgba 240 20 210 245)
                  #(64 60 55 51 47 43 38 34 30 26 21 17 13 9 4 0) 1 nil)
    ;; Solid endpoints e0 == e1 -> delegates to exact bc7-encode-const
    (check-direct "direct-solid-mixed"
                  (bc7e-pack-rgba #x40 #x80 #xC0 #xFF) (bc7e-pack-rgba #x40 #x80 #xC0 #xFF)
                  #(0 21 43 64 0 21 43 64 0 21 43 64 0 21 43 64) 0 t))

  (if (= *bc7e-fail* 0)
      (format t "PASS: core_bc7enc (15 cases, 0 failures)~%")
      (error "core_bc7enc failed with ~D errors" *bc7e-fail*)))

(run-bc7enc-tests)
