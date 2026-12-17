;;;; grvdet.lisp - the block linear detile shader (detilebody.lisp from gob.lisp's MX-BL-OFFSET) as grv on i915, against Vulkan's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tests/present/mxdetile.lisp's two cases, the same surfaces: case A, 64 x 40 texels of 4 bytes, blocks 4
;;;; GOBs high (the word path); case B, 50 x 20 x 3 texels of 1 byte, blocks 2 GOBs high and 2 slices deep
;;;; (the byte path). The detile body is built by detilegrv.lisp's sink, lowered by grvi915.lisp and run
;;;; over the output's words (16 a thread group). Each line is mxdetile's: the bytes, those unlike the
;;;; CPU walk of MX-BL-OFFSET, and FNV-1a of every byte of the packed rows. The digests must be
;;;; tests/golden/present_mxdetile.out's, which the Vulkan device's read-back gave: byte for byte the same.

(in-package :dev.gpu.nvgpu)

(present::define-detile mx-bl-detile mx-bl-offset 4)

(defconstant +det-block+ #x1000 "the block's byte offset in the data buffer")

(declaim (type (simple-array (unsigned-byte 32) (8)) *det-curbe*))
(defvar *det-curbe* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))

(defun det-src-byte (o)
  "byte O of a case's block linear surface (mxdetile.lisp's SRC-BYTE)"
  (declare (type (unsigned-byte 32) o))
  (logand (ash (wrap 32 (* (+ o 1) 2654435761)) -13) 255))

(defun det-case (d label w h dp tb bh bd word)
  "a case through the detile shader on D's render engine -> 1 when every byte is the CPU walk's"
  (declare (type isa.i915:i915-drm d) (type string label) (type (unsigned-byte 32) w h dp tb bh bd word))
  (let* ((m (aref (isa.i915:drm-map d) 2)) (wb (* w tb)) (size (mx-bl-size wb h dp bh bd))
         (src-words (floor (+ size 3) 4)) (dst (logand (+ 16 src-words 3) (lognot 3)))
         (out-bytes (* wb h dp)) (out-words (floor (+ out-bytes 3) 4)) (ninstr 0) (differ 0) (digest #x811C9DC5))
    (declare (type (unsigned-byte 32) m wb size src-words dst out-bytes out-words ninstr differ digest))
    ;; the block: detile.lisp's words, the source at word 16, the output at DST
    (dotimes (k 12)
      (host-dev-map-write32 m (+ +det-block+ (* 4 k))
                            (case k (0 out-words) (1 16) (2 dst) (3 wb) (4 h) (5 (max 16 (+ 15 src-words)))
                                  (6 out-words) (7 word) (8 wb) (9 h) (10 bh) (t bd))))
    (dotimes (k src-words)
      (host-dev-map-write32 m (+ +det-block+ 64 (* 4 k))
                            (logior (det-src-byte (* 4 k)) (ash (det-src-byte (+ (* 4 k) 1)) 8)
                                    (ash (det-src-byte (+ (* 4 k) 2)) 16) (ash (det-src-byte (+ (* 4 k) 3)) 24))))
    (dotimes (k out-words) (host-dev-map-write32 m (+ +det-block+ (* 4 (+ dst k))) #xA5A5A5A5))
    (setf (aref *det-curbe* 0) +det-block+)
    (dotimes (k 7) (setf (aref *det-curbe* (+ k 1)) (host-dev-map-read32 m (+ +det-block+ (* 4 k)))))
    (present::sxg-begin)
    (mx-bl-detile-body)
    (present::sxg-end)
    (setq ninstr (isel::grvi915-compile))
    (host-write-string "detile: kernel instructions ")
    (host-write-udec ninstr)
    (host-newline)
    (isa.i915::i915-cs-no-surfaces)
    (when (or (= ninstr 0)
              (= (isa.i915::i915-cs-run d 0 1 2 ninstr (floor (+ out-words 15) 16) *det-curbe* 1 #xFFFF) 0))
      (host-write-string label)
      (host-write-string " not run")
      (host-newline)
      (return-from det-case 0))
    (dotimes (z dp)
      (dotimes (y h)
        (dotimes (x wb)
          (let* ((i (+ (* (+ (* z h) y) wb) x))
                 (got (logand (ash (host-dev-map-read32 m (+ +det-block+ (* 4 dst) (* 4 (floor i 4)))) (- (* 8 (logand i 3))))
                              255))
                 (want (det-src-byte (wrap 32 (mx-bl-offset x y z wb h bh bd)))))
            (declare (type (unsigned-byte 32) i got want))
            (unless (= got want) (setq differ (+ differ 1)))
            (setq digest (wrap 32 (* (logxor digest got) #x01000193)))))))
    (host-write-string label) (host-write-string " bytes ") (host-write-udec out-bytes)
    (host-write-string " differ ") (host-write-udec differ) (host-write-string " digest ") (host-write-hex digest 8)
    (host-newline)
    (if (= differ 0) 1 0)))

(defun det-run (d)
  "both cases -> 1 when both hold"
  (declare (type isa.i915:i915-drm d))
  (if (and (= (det-case d "case A" 64 40 1 4 2 0 1) 1) (= (det-case d "case B" 50 20 3 1 1 1 0) 1)) 1 0))
