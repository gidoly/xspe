;; The block linear detile shader (src/present/detile.lisp, written from src/dev/gpu/nvgpu/gob.lisp's MX-BL-OFFSET;
;; MX-BL-DETILE in src/sys/nx/gpuvk.lisp) on the device, against the CPU walk of the same function. Each case puts a
;; block linear surface into the upload buffer (byte o of it: SRC-BYTE o), lays it out in rows on the GPU, copies the
;; rows into an image and reads the image back. Each byte (x, y, z) of the rows must be SRC-BYTE of MX-BL-OFFSET's
;; offset for it. Case A: 64 x 40 texels of 4 bytes (A8B8G8R8), blocks 4 GOBs high: the word path. Case B: 50 x 20
;; x 3 texels of 1 byte (R8), blocks 2 GOBs high and 2 slices deep, read as a 50 x 60 image: the byte path (a row of
;; 50 bytes). The digest is FNV-1a of the bytes read back. Lowered with the vulkan resolute (tests/present/gpu.cmake).
;; tests/isa/sm53/dtref.cmake gives ScarletNX's blocklinear.glsl the same surfaces (maxwell_detile_scarletnx).

(defpackage :present-mxdetile-test
  (:use :cl :core :lib :dev.gpu.nvgpu)
  (:import-from :dev.gpu.nvgpu #:mx-texture-texfmt #:mx-bl-detile #:mx-bl-detile-close)
  (:export #:main))

(in-package :present-mxdetile-test)

(defun src-byte (o)
  "byte O of a case's block linear surface"
  (declare (type (unsigned-byte 32) o))
  (logand (ash (wrap 32 (* (+ o 1) 2654435761)) -13) 255))

(defun line (label a b c)
  (declare (type (unsigned-byte 32) a b c))
  (host-write-string label) (host-write-string " bytes ") (host-write-udec a)
  (host-write-string " differ ") (host-write-udec b) (host-write-string " digest ") (host-write-hex c 8)
  (host-newline))

(defun run-case (p w h d tb bh bd key word wb-at)
  "a case into the image's read-back at WB-AT -> the image"
  (declare (type present:present p) (type (unsigned-byte 32) w h d tb bh bd key word wb-at))
  (let* ((wb (* w tb)) (size (mx-bl-size wb h d bh bd)) (at (present::detile-reserve p size (* wb h d))))
    (declare (type (unsigned-byte 32) wb size at))
    (when (= at #xFFFFFFFF) (return-from run-case 0))
    (dotimes (k (floor size 4))
      (present:host-vkp-put32 (+ at 64 (* 4 k))
                              (logior (src-byte (* 4 k)) (ash (src-byte (+ (* 4 k) 1)) 8)
                                      (ash (src-byte (+ (* 4 k) 2)) 16) (ash (src-byte (+ (* 4 k) 3)) 24))))
    (let ((dst (mx-bl-detile p at wb h word wb h bh bd))
          (image (present:host-vkp-texture w (* h d) 1 1 1 (isa.vk:vk-format-of (mx-texture-texfmt key) :texture) 0)))
      (declare (type (unsigned-byte 32) dst image))
      (when (or (= dst #xFFFFFFFF) (= image 0)) (return-from run-case 0))
      (present:host-vkp-image-use image 3)
      (present:host-vkp-texture-copy image 0 0 w (* h d) 1 dst)
      (present:host-vkp-read-image image w (* h d) wb-at tb)
      image)))

(defun check-case (label w h d tb bh bd wb-at)
  "the bytes read back at WB-AT against the CPU walk"
  (declare (type (unsigned-byte 32) w h d tb bh bd wb-at))
  (let ((wb (* w tb)) (differ 0) (digest #x811C9DC5))
    (declare (type (unsigned-byte 32) wb differ digest))
    (dotimes (z d)
      (dotimes (y h)
        (dotimes (x wb)
          (let ((got (present:host-vkp-get (+ wb-at (* (+ (* z h) y) wb) x) 1))
                (want (src-byte (wrap 32 (mx-bl-offset x y z wb h bh bd)))))
            (declare (type (unsigned-byte 32) got want))
            (unless (= got want) (setq differ (+ differ 1)))
            (setq digest (wrap 32 (* (logxor digest got) #x01000193)))))))
    (line label (* wb h d) differ digest)))

(define-entry main "main" ()
  (maxwell-reset)
  (if (/= (present:present-open 64 32 2) 0)
      (progn (host-write-string "SKIP: no Vulkan device") (host-newline))
      (let ((p present:*present*))
        (present:present-frame p)
        (let ((a (run-case p 64 40 1 4 2 0 #x108 1 0))
              (b (run-case p 50 20 3 1 1 1 #x11D 0 #x4000)))
          (declare (type (unsigned-byte 32) a b))
          (present:present-flush p)
          (present:host-vkp-wait)
          (if (= a 0) (progn (host-write-string "case A not run") (host-newline)) (check-case "case A" 64 40 1 4 2 0 0))
          (if (= b 0) (progn (host-write-string "case B not run") (host-newline)) (check-case "case B" 50 20 3 1 1 1 #x4000)))
        (mx-bl-detile-close p)
        (present:present-close))))
