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

  (if (= *bc7e-fail* 0)
      (format t "PASS: core_bc7enc (12 cases, 0 failures)~%")
      (error "core_bc7enc failed with ~D errors" *bc7e-fail*)))

(run-bc7enc-tests)
