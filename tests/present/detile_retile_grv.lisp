;;;; detile_retile_grv.lisp - Verify bidirectional detilebody.lisp (mode=2 retile + mode=1 detile) via grvrun-wave
;;;; against CPU mx-bl-offset on both GM20B and GA10F, plus grvspv SPIR-V compilation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *dr-fail* 0)
(defun dr-check (name got want)
  (unless (equal got want)
    (setq *dr-fail* (+ *dr-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(define-detile-body test-bl-rt dev.gpu.nvgpu:mx-bl-offset 4 t)

(defvar *dr-mem* (make-array 131072 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *dr-frame* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *dr-banks* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))

(defun isel::grvrun-load (binding addr)
  (declare (type u32 binding addr) (ignore binding))
  (aref *dr-mem* (ash addr -2)))

(defun isel::grvrun-store (binding addr val)
  (declare (type u32 binding addr val) (ignore binding))
  (setf (aref *dr-mem* (ash addr -2)) val)
  nil)

(defun dr-src-word (w)
  (declare (type (unsigned-byte 32) w))
  (logior (logand (ash (core:wrap 32 (* (+ (* 4 w) 1) 2654435761)) -13) 255)
          (ash (logand (ash (core:wrap 32 (* (+ (* 4 w) 2) 2654435761)) -13) 255) 8)
          (ash (logand (ash (core:wrap 32 (* (+ (* 4 w) 3) 2654435761)) -13) 255) 16)
          (ash (logand (ash (core:wrap 32 (* (+ (* 4 w) 4) 2654435761)) -13) 255) 24)))

(defun dr-run-waves (lin-words)
  (let ((gx (ceiling (max 1 lin-words) 64)))
    (setf (aref *dr-frame* isel::+gf-ctl+) 1
          (aref *dr-frame* isel::+gf-param+) 0)
    (dotimes (k 7)
      (setf (aref *dr-frame* (+ isel::+gf-param+ 1 k)) (aref *dr-mem* k)))
    (dotimes (g gx)
      (dotimes (lane 64)
        (let ((r (isel::grvrun-wave *dr-frame* *dr-banks* g 0 0 lane)))
          (unless (= r 0)
            (error "grvrun-wave failed with code ~D at group ~D lane ~D" r g lane)))))))

(defun dr-verify-case (label row-bytes rows lin-pitch bl-wb bl-h bh bd)
  (let* ((lin-bytes (* lin-pitch rows))
         (lin-words (ash lin-bytes -2))
         (bl-bytes (dev.gpu.nvgpu:mx-bl-size bl-wb bl-h 1 bh bd))
         (bl-words (ash (+ bl-bytes 3) -2))
         (dst-w (logand (+ 16 lin-words 3) (lognot 3)))
         (sentinel #x5A3C96F1)
         (gx (ceiling (max 1 lin-words) 64)))
    (assert (< (+ dst-w bl-words) (length *dr-mem*)))
    ;; --- Pass 1: mode = 2 (Linear -> Block-Linear retile) ---
    (fill *dr-mem* 0)
    (dotimes (w lin-words)
      (setf (aref *dr-mem* (+ 16 w)) (dr-src-word w)))
    ;; Seed tiled destination with sentinel to verify subrect untouched words are preserved.
    (dotimes (w bl-words)
      (setf (aref *dr-mem* (+ dst-w w)) sentinel))
    (setf (aref *dr-mem* 0) lin-words
          (aref *dr-mem* 1) 16
          (aref *dr-mem* 2) dst-w
          (aref *dr-mem* 3) row-bytes
          (aref *dr-mem* 4) rows
          (aref *dr-mem* 5) bl-words
          (aref *dr-mem* 6) (* 64 gx)
          (aref *dr-mem* 7) 2
          (aref *dr-mem* 8) bl-wb
          (aref *dr-mem* 9) bl-h
          (aref *dr-mem* 10) bh
          (aref *dr-mem* 11) bd
          (aref *dr-mem* 14) lin-pitch)
    (dr-run-waves lin-words)
    ;; Check every word in [0..row-bytes) x [0..rows) against CPU mx-bl-offset.
    (let ((diff-retile 0)
          (diff-ext 0)
          (bl-copy (make-array bl-words :element-type '(unsigned-byte 32) :initial-element 0))
          (touched (make-array bl-words :element-type '(unsigned-byte 8) :initial-element 0)))
      (dotimes (w bl-words)
        (setf (aref bl-copy w) (aref *dr-mem* (+ dst-w w))))
      (dotimes (y rows)
        (dotimes (wx (ash row-bytes -2))
          (let* ((x (* 4 wx))
                 (off (core:wrap 32 (dev.gpu.nvgpu:mx-bl-offset x y 0 bl-wb bl-h bh bd)))
                 (ow (ash off -2))
                 (got (aref bl-copy ow))
                 (want (dr-src-word (+ (* y (ash lin-pitch -2)) wx))))
            (setf (aref touched ow) 1)
            (unless (= got want)
              (setq diff-retile (+ diff-retile 1))))))
      (dotimes (w bl-words)
        (when (and (= (aref touched w) 0) (/= (aref bl-copy w) sentinel))
          (setq diff-ext (+ diff-ext 1))))
      (dr-check (format nil "~A retile(mode=2) vs CPU" label) diff-retile 0)
      (dr-check (format nil "~A mode=2 exterior sentinel preserved" label) diff-ext 0)
      ;; --- Pass 2: mode = 1 (Block-Linear -> Linear detile round-trip) ---
      (let ((dst2-w (logand (+ 16 bl-words 3) (lognot 3))))
        (assert (< (+ dst2-w lin-words) (length *dr-mem*)))
        (fill *dr-mem* 0)
        (dotimes (w bl-words)
          (setf (aref *dr-mem* (+ 16 w)) (aref bl-copy w)))
        (dotimes (w lin-words)
          (setf (aref *dr-mem* (+ dst2-w w)) sentinel))
        (setf (aref *dr-mem* 0) lin-words
              (aref *dr-mem* 1) 16
              (aref *dr-mem* 2) dst2-w
              (aref *dr-mem* 3) row-bytes
              (aref *dr-mem* 4) rows
              (aref *dr-mem* 5) (max 16 (+ 15 bl-words))
              (aref *dr-mem* 6) (* 64 gx)
              (aref *dr-mem* 7) 1
              (aref *dr-mem* 8) bl-wb
              (aref *dr-mem* 9) bl-h
              (aref *dr-mem* 10) bh
              (aref *dr-mem* 11) bd
              (aref *dr-mem* 14) lin-pitch)
        (dr-run-waves lin-words)
        (let ((diff-rt 0) (diff-pad 0))
          (dotimes (y rows)
            (dotimes (wx (ash lin-pitch -2))
              (let ((got (aref *dr-mem* (+ dst2-w (* y (ash lin-pitch -2)) wx))))
                (if (< (* 4 wx) row-bytes)
                    (unless (= got (dr-src-word (+ (* y (ash lin-pitch -2)) wx)))
                      (setq diff-rt (+ diff-rt 1)))
                    (unless (= got sentinel)
                      (setq diff-pad (+ diff-pad 1)))))))
          (dr-check (format nil "~A round-trip(mode=2->1)" label) diff-rt 0)
          (dr-check (format nil "~A pitch-pad preserved" label) diff-pad 0))))))

(defun run-detile-retile-grv-test ()
  ;; Build shared detilebody graph once for grvrun-wave
  (detile-begin)
  (test-bl-rt-body)
  (sxg-end)
  (isel::grvrun-prepare)
  ;; Case 1: full surface, tight pitch, bh=2, bd=0 (64x40 RGBA8 = 256B x 40)
  (dr-verify-case "tight-256x40-bh2" 256 40 256 256 40 2 0)
  ;; Case 2: non-64B-multiple width + padded linear pitch (100B row, 128B pitch, 24 rows, bh=1)
  (dr-verify-case "padded-100x24-bh1" 100 24 128 100 24 1 0)
  ;; Case 3: sub-region at origin (0,0) inside larger BL surface (128x16 inside 256x32, bh=2)
  (dr-verify-case "subrect-128x16-in-256x32" 128 16 144 256 32 2 0)
  ;; Case 4: non-zero block depth (bd=2)
  (dr-verify-case "depth-128x16-bh1-bd2" 128 16 128 128 16 1 2)
  ;; Case 5: verify grvspv compiles the same bidirectional graph cleanly
  (detile-begin)
  (test-bl-rt-body)
  (let ((nwords (detile-compile-spv)))
    (dr-check "grvspv words>0" (> nwords 0) t)
    (format t "grvspv bidirectional detile/retile: ~D words~%" nwords)
    (when (and (fboundp '%setting) (%setting "spv-dump") (> nwords 0))
      (let ((path (%setting "spv-dump")))
        (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
          (dotimes (i nwords)
            (let ((w (aref isel:*gs-words* i)))
              (write-byte (logand w #xFF) s)
              (write-byte (logand (ash w -8) #xFF) s)
              (write-byte (logand (ash w -16) #xFF) s)
              (write-byte (logand (ash w -24) #xFF) s))))
        (format t "dumped ~D SPV bytes to ~A~%" (* 4 nwords) path))))
  (if (= *dr-fail* 0)
      (format t "PASS: detile_retile_grv (4 grvrun-wave round-trips + grvspv, 0 failures)~%")
      (error "detile_retile_grv failed with ~D errors" *dr-fail*)))

(run-detile-retile-grv-test)
