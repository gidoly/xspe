;;;; batch6grv.lisp - Verify src/present/dmagrv.lisp lowers cleanly through BOTH grvspv (SPIR-V)
;;;; and grvdxil (DXIL cs_6_0) and matches CPU reference bit-for-bit across pitch-2D, BL-to-BL
;;;; (X1 + T239), linear constant fill, and BL constant fill via grvrun-wave.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *batch6grv-out-dir* nil)
(defvar *batch6grv-fail* 0)

(defun b6-chk (name got want)
  (unless (equal got want)
    (setq *batch6grv-fail* (+ *batch6grv-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(defun b6-write-u32s (path arr count)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i count)
      (let ((w (aref arr i)))
        (write-byte (ldb (byte 8 0) w) s)
        (write-byte (ldb (byte 8 8) w) s)
        (write-byte (ldb (byte 8 16) w) s)
        (write-byte (ldb (byte 8 24) w) s)))))

(defun b6-write-bytes (path arr count)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i count) (write-byte (aref arr i) s))))

(defun b6-ref-bl-offset (x y z wb h bh bd t239)
  (let* ((gx (if (/= t239 0)
                 (logior (ash (logand x 32) 3) (ash (logand x 16) 2) (logand x 15))
                 (logior (ash (logand x 32) 3) (ash (logand x 16) 1) (logand x 15))))
         (gy-in (if (/= t239 0)
                    (logior (ash (logand y 4) 5) (ash (logand y 3) 4))
                    (logior (ash (ash (logand y 7) -1) 6) (ash (logand y 1) 4))))
         (bx (+ (ash (ash x -6) (+ 9 bh bd)) gx))
         (gy (ash y -3))
         (gobs-x (ash (+ wb 63) -6))
         (gob-rows (ash (+ h 7) -3))
         (bh-mask (- (ash 1 bh) 1))
         (bd-mask (- (ash 1 bd) 1))
         (block-rows (ash (+ gob-rows bh-mask) (- bh)))
         (block-size (ash 512 (+ bh bd)))
         (in-block (ash (+ (ash (logand z bd-mask) bh) (logand gy bh-mask)) 9))
         (slab-row (+ (* (ash z (- bd)) block-rows) (ash gy (- bh)))))
    (+ bx (* slab-row gobs-x block-size) in-block gy-in)))

(defun b6-ref-bl-size (wb h d bh bd)
  (let* ((gobs-x (ash (+ wb 63) -6))
         (gob-rows (ash (+ h 7) -3))
         (block-rows (ash (+ gob-rows (- (ash 1 bh) 1)) (- bh)))
         (slabs (ash (+ d (- (ash 1 bd) 1)) (- bd))))
    (* slabs block-rows gobs-x (ash 512 (+ bh bd)))))

(defvar *b6-ssbo* (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *b6-frame* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *b6-banks* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))

(defun isel::grvrun-load (binding addr)
  (declare (ignore binding))
  (let ((w (ash addr -2)))
    (if (< w (length *b6-ssbo*)) (aref *b6-ssbo* w) 0)))

(defun isel::grvrun-store (binding addr val)
  (declare (ignore binding))
  (let ((w (ash addr -2)))
    (when (< w (length *b6-ssbo*))
      (setf (aref *b6-ssbo* w) (logand val #xFFFFFFFF))))
  nil)

(defun b6-dispatch-wave (total-words)
  (setf (aref *b6-frame* isel::+gf-ctl+) 255
        (aref *b6-frame* (+ isel::+gf-ctl+ 1)) 255
        (aref *b6-frame* isel::+gf-param+) 0)
  (dotimes (k 7)
    (setf (aref *b6-frame* (+ isel::+gf-param+ 1 k)) (aref *b6-ssbo* k)))
  (let ((ngroups (ash (+ total-words 15) -4)))
    (dotimes (gx ngroups)
      (b6-chk "wave0" (isel::grvrun-wave *b6-frame* *b6-banks* gx 0 0 0) 0)
      (b6-chk "wave1" (isel::grvrun-wave *b6-frame* *b6-banks* gx 0 0 8) 0))))

(defun b6-test-pitch2d ()
  (let* ((rw 64) (row-words 16) (lines 10) (sp 96) (dp 128)
         (src-w 32) (src-words (* (ash sp -2) lines))
         (dst-w (logand (+ src-w src-words 3) (lognot 3)))
         (dst-words (* (ash dp -2) lines))
         (ref (make-array dst-words :element-type '(unsigned-byte 32) :initial-element 0)))
    (dotimes (i (length *b6-ssbo*)) (setf (aref *b6-ssbo* i) 0))
    (dotimes (i src-words)
      (setf (aref *b6-ssbo* (+ src-w i)) (logand (+ #x10203040 (* i #x01030507)) #xFFFFFFFF)))
    (dotimes (i dst-words)
      (let ((s (logand (+ #xA55A0000 i) #xFFFFFFFF)))
        (setf (aref *b6-ssbo* (+ dst-w i)) s (aref ref i) s)))
    (dotimes (y lines)
      (dotimes (wx row-words)
        (setf (aref ref (+ (* y (ash dp -2)) wx))
              (aref *b6-ssbo* (+ src-w (* y (ash sp -2)) wx)))))
    (setf (aref *b6-ssbo* 0) +dma-mode-pitch2d+
          (aref *b6-ssbo* 1) row-words
          (aref *b6-ssbo* 2) lines
          (aref *b6-ssbo* 3) 0
          (aref *b6-ssbo* 4) src-w
          (aref *b6-ssbo* 5) dst-w
          (aref *b6-ssbo* 6) (+ src-w src-words -1)
          (aref *b6-ssbo* 7) (+ dst-w dst-words)
          (aref *b6-ssbo* 8) (ash sp -2)
          (aref *b6-ssbo* 9) (ash dp -2))
    (b6-dispatch-wave (* row-words lines))
    (let ((mm 0))
      (dotimes (i dst-words)
        (unless (= (aref *b6-ssbo* (+ dst-w i)) (aref ref i))
          (setq mm (+ mm 1))))
      (b6-chk "grvrun pitch2d" mm 0))))

(defun b6-test-bl2bl (name t239)
  (let* ((swb 128) (sh 12) (sbh 1) (sbd 0) (sox 16) (soy 3) (soz 0)
         (dwb 128) (dh 14) (dbh 2) (dbd 0) (dox 8) (doy 4) (doz 0)
         (rw 64) (row-words 16) (lines 12)
         (src-bytes (b6-ref-bl-size swb sh 1 sbh sbd))
         (dst-bytes (b6-ref-bl-size dwb dh 1 dbh dbd))
         (src-w 32) (src-words (ash src-bytes -2))
         (dst-w (logand (+ src-w src-words 3) (lognot 3)))
         (dst-words (ash dst-bytes -2))
         (ref (make-array dst-words :element-type '(unsigned-byte 32) :initial-element 0)))
    (dotimes (i (length *b6-ssbo*)) (setf (aref *b6-ssbo* i) 0))
    (dotimes (i src-words)
      (setf (aref *b6-ssbo* (+ src-w i)) (logand (+ #x31415926 (* i #x00010203)) #xFFFFFFFF)))
    (dotimes (i dst-words)
      (let ((s (logand (+ #xCAFE0000 i) #xFFFFFFFF)))
        (setf (aref *b6-ssbo* (+ dst-w i)) s (aref ref i) s)))
    (dotimes (y lines)
      (when (< (+ doy y) dh)
        (dotimes (wx row-words)
          (let* ((x (* wx 4))
                 (v (if (< (+ soy y) sh)
                        (aref *b6-ssbo* (+ src-w (ash (b6-ref-bl-offset (+ sox x) (+ soy y) soz swb sh sbh sbd t239) -2)))
                        0))
                 (dw-idx (ash (b6-ref-bl-offset (+ dox x) (+ doy y) doz dwb dh dbh dbd t239) -2)))
            (setf (aref ref dw-idx) v)))))
    (setf (aref *b6-ssbo* 0) +dma-mode-bl2bl+
          (aref *b6-ssbo* 1) row-words
          (aref *b6-ssbo* 2) lines
          (aref *b6-ssbo* 3) 0
          (aref *b6-ssbo* 4) src-w
          (aref *b6-ssbo* 5) dst-w
          (aref *b6-ssbo* 6) (+ src-w src-words -1)
          (aref *b6-ssbo* 7) (+ dst-w dst-words)
          (aref *b6-ssbo* 8) swb
          (aref *b6-ssbo* 9) dwb
          (aref *b6-ssbo* 10) sh
          (aref *b6-ssbo* 11) dh
          (aref *b6-ssbo* 12) sox
          (aref *b6-ssbo* 13) soy
          (aref *b6-ssbo* 14) dox
          (aref *b6-ssbo* 15) doy
          (aref *b6-ssbo* 16) (logior sbh (ash sbd 4) (ash soz 8))
          (aref *b6-ssbo* 17) (logior dbh (ash dbd 4) (ash doz 8) (ash t239 24)))
    (b6-dispatch-wave (* row-words lines))
    (let ((mm 0))
      (dotimes (i dst-words)
        (unless (= (aref *b6-ssbo* (+ dst-w i)) (aref ref i))
          (setq mm (+ mm 1))))
      (b6-chk name mm 0))))

(defun b6-test-fill-lin ()
  (let* ((rw 64) (row-words 16) (lines 8) (dp 96)
         (dst-w 32) (dst-words (* (ash dp -2) lines))
         (p0 #x11223344) (p1 #x55667788) (p2 #x99AABBCC) (p3 #xDDEEFF00)
         (pats (vector p0 p1 p2 p3))
         (ref (make-array dst-words :element-type '(unsigned-byte 32) :initial-element 0)))
    (dotimes (i (length *b6-ssbo*)) (setf (aref *b6-ssbo* i) 0))
    (dotimes (i dst-words)
      (let ((s (logand (+ #xFACE0000 i) #xFFFFFFFF)))
        (setf (aref *b6-ssbo* (+ dst-w i)) s (aref ref i) s)))
    (dotimes (y lines)
      (dotimes (wx row-words)
        (setf (aref ref (+ (* y (ash dp -2)) wx)) (aref pats (logand wx 3)))))
    (setf (aref *b6-ssbo* 0) +dma-mode-fill-lin+
          (aref *b6-ssbo* 1) row-words
          (aref *b6-ssbo* 2) lines
          (aref *b6-ssbo* 3) 0
          (aref *b6-ssbo* 4) 0
          (aref *b6-ssbo* 5) dst-w
          (aref *b6-ssbo* 6) 31
          (aref *b6-ssbo* 7) (+ dst-w dst-words)
          (aref *b6-ssbo* 8) p0
          (aref *b6-ssbo* 9) (ash dp -2)
          (aref *b6-ssbo* 10) p1
          (aref *b6-ssbo* 12) p2
          (aref *b6-ssbo* 13) p3)
    (b6-dispatch-wave (* row-words lines))
    (let ((mm 0))
      (dotimes (i dst-words)
        (unless (= (aref *b6-ssbo* (+ dst-w i)) (aref ref i))
          (setq mm (+ mm 1))))
      (b6-chk "grvrun fill-lin" mm 0))))

(defun b6-test-fill-bl (name t239)
  (let* ((dwb 128) (dh 12) (dbh 1) (dbd 0) (dox 16) (doy 2) (doz 0)
         (rw 64) (row-words 16) (lines 8)
         (dst-bytes (b6-ref-bl-size dwb dh 1 dbh dbd))
         (dst-w 32) (dst-words (ash dst-bytes -2))
         (p0 #x0F1E2D3C) (p1 #x4B5A6978) (p2 p0) (p3 p1)
         (pats (vector p0 p1 p2 p3))
         (ref (make-array dst-words :element-type '(unsigned-byte 32) :initial-element 0)))
    (dotimes (i (length *b6-ssbo*)) (setf (aref *b6-ssbo* i) 0))
    (dotimes (i dst-words)
      (let ((s (logand (+ #xBEEF0000 i) #xFFFFFFFF)))
        (setf (aref *b6-ssbo* (+ dst-w i)) s (aref ref i) s)))
    (dotimes (y lines)
      (when (< (+ doy y) dh)
        (dotimes (wx row-words)
          (let ((dw-idx (ash (b6-ref-bl-offset (+ dox (* wx 4)) (+ doy y) doz dwb dh dbh dbd t239) -2)))
            (setf (aref ref dw-idx) (aref pats (logand wx 3)))))))
    (setf (aref *b6-ssbo* 0) +dma-mode-fill-bl+
          (aref *b6-ssbo* 1) row-words
          (aref *b6-ssbo* 2) lines
          (aref *b6-ssbo* 3) 0
          (aref *b6-ssbo* 4) 0
          (aref *b6-ssbo* 5) dst-w
          (aref *b6-ssbo* 6) 31
          (aref *b6-ssbo* 7) (+ dst-w dst-words)
          (aref *b6-ssbo* 8) p0
          (aref *b6-ssbo* 9) dwb
          (aref *b6-ssbo* 10) p1
          (aref *b6-ssbo* 11) dh
          (aref *b6-ssbo* 12) p2
          (aref *b6-ssbo* 13) p3
          (aref *b6-ssbo* 14) dox
          (aref *b6-ssbo* 15) doy
          (aref *b6-ssbo* 17) (logior dbh (ash dbd 4) (ash doz 8) (ash t239 24)))
    (b6-dispatch-wave (* row-words lines))
    (let ((mm 0))
      (dotimes (i dst-words)
        (unless (= (aref *b6-ssbo* (+ dst-w i)) (aref ref i))
          (setq mm (+ mm 1))))
      (b6-chk name mm 0))))

(defun run-batch6grv-test ()
  (let ((out-dir *batch6grv-out-dir*))
    ;; 1. Lower dmagrv-body through grvspv (SPIR-V) and execute via grvrun-wave
    (setq isel::*grv-group-log2* 4 *sxg-group-y-log2* 0 *sx-image-io* 0)
    (let ((ok (dmagrv-body)))
      (b6-chk "spv dmagrv-body=1" ok 1)
      (isel::grvrun-prepare)
      (b6-test-pitch2d)
      (b6-test-bl2bl "grvrun bl2bl-x1" 0)
      (b6-test-bl2bl "grvrun bl2bl-t239" 1)
      (b6-test-fill-lin)
      (b6-test-fill-bl "grvrun fill-bl-x1" 0)
      (b6-test-fill-bl "grvrun fill-bl-t239" 1)
      (setq isel:*gs-harness* 0 isel:*gs-use-iface* 0
            isel:*gs-sb-set* 2 isel:*gs-sb-base* 0 isel:*gs-sb-readonly* 0
            isel:*gs-local-x* 16 isel:*gs-local-y* 1 isel:*gs-local-z* 1
            isel:*gs-nan-preserve* 0 isel:*gs-denorm-preserve* 0)
      (let ((n (isel:grvspv-compile)))
        (b6-chk "spv why=0" isel:*grvspv-why* 0)
        (b6-chk "spv words>0" (> n 0) t)
        (format t "grvspv dmagrv: ~D words (why=~D)~%" n isel:*grvspv-why*)
        (when (and out-dir (> n 0))
          (b6-write-u32s (format nil "~A/dmagrv.spv" out-dir) isel:*gs-words* n))))

    ;; 2. Lower dmagrv-body through grvdxil (DXIL cs_6_0)
    (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
    (let ((ok (dmagrv-body)))
      (b6-chk "dxil dmagrv-body=1" ok 1)
      (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
      (let ((len (isel:grvdxil-compile-stage isa.dxil:+dxil-stage-cs+)))
        (b6-chk "dxil why=0" isel:*grvdxil-why* 0)
        (b6-chk "dxil bytes>0" (> len 0) t)
        (format t "grvdxil dmagrv cs_6_0: ~D bytes (why=~D)~%" len isel:*grvdxil-why*)
        (when (and out-dir (> len 0))
          (b6-write-bytes (format nil "~A/dmagrv.dxo" out-dir) (isa.dxil:dxm-out isel:*gd-m*) len))))

    (when (> *batch6grv-fail* 0)
      (error "present_batch6grv: ~D failures" *batch6grv-fail*))
    (format t "PASS: present_batch6grv (grvrun CPU execution + grvspv + grvdxil + pitch2d/bl2bl/fill)~%")))

(run-batch6grv-test)
