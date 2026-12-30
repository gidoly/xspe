;;;; vicgrv.lisp - Verify src/present/vicgrv.lisp lowers cleanly through BOTH grvspv (SPIR-V) and
;;;; grvdxil (DXIL cs_6_0) and matches src/lib/media/yuv.lisp Q16 BT.601/BT.709 pitch & block-linear bit-for-bit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *vicgrv-out-dir* nil)
(defvar *vicgrv-fail* 0)

(defun vic-chk (name got want)
  (unless (equal got want)
    (setq *vicgrv-fail* (+ *vicgrv-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(defun vic-write-u32s (path arr count)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i count)
      (let ((w (aref arr i)))
        (write-byte (ldb (byte 8 0) w) s)
        (write-byte (ldb (byte 8 8) w) s)
        (write-byte (ldb (byte 8 16) w) s)
        (write-byte (ldb (byte 8 24) w) s)))))

(defun vic-write-bytes (path arr count)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i count) (write-byte (aref arr i) s))))

(defun vic-ref-gob-offset (x y pitch bh)
  (if (= bh 255)
      (+ (* y pitch) x)
      (let* ((gx (logior (ash (logand x 32) 3) (ash (logand x 16) 1) (logand x 15)))
             (gy-in (logior (ash (ash (logand y 7) -1) 6) (ash (logand y 1) 4)))
             (bx (+ (ash (ash x -6) (+ 9 bh)) gx))
             (gy (ash y -3))
             (gobs-x (ash (+ pitch 63) -6))
             (blk-bytes (ash 512 bh))
             (in-blk (ash (logand gy (- (ash 1 bh) 1)) 9)))
        (+ bx (* (ash gy (- bh)) gobs-x blk-bytes) in-blk gy-in))))

(defun vic-ref-clamp (v)
  (cond ((< v 0) 0) ((> v 255) 255) (t v)))

(defun vic-ref-yuv-pixel (y8 u8 v8 bt709 full swap-rb)
  (let* ((idx (+ (* bt709 12) (* (if (= full 1) 0 1) 6)))
         (cy (aref lib::*media-yuv-coeff* (+ idx 0)))
         (yoff (aref lib::*media-yuv-coeff* (+ idx 1)))
         (crv (aref lib::*media-yuv-coeff* (+ idx 2)))
         (cgu (aref lib::*media-yuv-coeff* (+ idx 3)))
         (cgv (aref lib::*media-yuv-coeff* (+ idx 4)))
         (cbu (aref lib::*media-yuv-coeff* (+ idx 5)))
         (yv (+ (* cy (- y8 yoff)) 32768))
         (du (- u8 128))
         (dv (- v8 128))
         (r (vic-ref-clamp (ash (+ yv (* crv dv)) -16)))
         (g (vic-ref-clamp (ash (- (- yv (* cgu du)) (* cgv dv)) -16)))
         (b (vic-ref-clamp (ash (+ yv (* cbu du)) -16)))
         (b0 (if (= swap-rb 1) b r))
         (b2 (if (= swap-rb 1) r b)))
    (logior b0 (ash g 8) (ash b2 16) #xFF000000)))

(defvar *vic-ssbo* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *vic-frame* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *vic-banks* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))

(defun isel::grvrun-load (binding addr)
  (declare (ignore binding))
  (let ((w (ash addr -2)))
    (if (< w (length *vic-ssbo*)) (aref *vic-ssbo* w) 0)))

(defun isel::grvrun-store (binding addr val)
  (declare (ignore binding))
  (let ((w (ash addr -2)))
    (when (< w (length *vic-ssbo*))
      (setf (aref *vic-ssbo* w) (logand val #xFFFFFFFF))))
  nil)

(defun vic-ssbo-put-byte (base-word boff val)
  (let* ((w (+ base-word (ash boff -2)))
         (sh (* (logand boff 3) 8))
         (mask (logxor #xFFFFFFFF (ash #xFF sh))))
    (setf (aref *vic-ssbo* w)
          (logior (logand (aref *vic-ssbo* w) mask) (ash (logand val #xFF) sh)))))

(defun vic-run-case (name w h src-bh dst-bh flags)
  (let* ((y-pitch (if (= src-bh 255) w 64))
         (uv-pitch (if (= src-bh 255) w 64))
         (dst-pitch (if (= dst-bh 255) (* w 4) 64))
         (src-y-w 16)
         (src-uv-w 512)
         (dst-w 1024)
         (bt709 (logand flags 1))
         (full (logand (ash flags -1) 1))
         (swap-rb (logand (ash flags -2) 1))
         (swap-uv (logand (ash flags -3) 1)))
    (dotimes (i (length *vic-ssbo*)) (setf (aref *vic-ssbo* i) 0))
    ;; Populate NV12/NV21 input planes with varied Y/U/V samples
    (dotimes (py h)
      (dotimes (px w)
        (let ((y8 (logand (+ 16 (* px 13) (* py 23)) #xFF)))
          (vic-ssbo-put-byte src-y-w (vic-ref-gob-offset px py y-pitch src-bh) y8))))
    (dotimes (cy (ash h -1))
      (dotimes (cx (ash w -1))
        (let* ((u8 (logand (+ 40 (* cx 29) (* cy 37)) #xFF))
               (v8 (logand (+ 200 (- (* cx 19)) (* cy 31)) #xFF))
               (c0 (if (= swap-uv 1) v8 u8))
               (c1 (if (= swap-uv 1) u8 v8)))
          (vic-ssbo-put-byte src-uv-w (vic-ref-gob-offset (* cx 2) cy uv-pitch src-bh) c0)
          (vic-ssbo-put-byte src-uv-w (vic-ref-gob-offset (+ (* cx 2) 1) cy uv-pitch src-bh) c1))))
    ;; Parameter block at binding 1 words 0..12
    (setf (aref *vic-ssbo* 0) w
          (aref *vic-ssbo* 1) h
          (aref *vic-ssbo* 2) src-y-w
          (aref *vic-ssbo* 3) src-uv-w
          (aref *vic-ssbo* 4) dst-w
          (aref *vic-ssbo* 5) y-pitch
          (aref *vic-ssbo* 6) uv-pitch
          (aref *vic-ssbo* 7) dst-pitch
          (aref *vic-ssbo* 8) src-bh
          (aref *vic-ssbo* 9) dst-bh
          (aref *vic-ssbo* 10) flags
          (aref *vic-ssbo* 11) (- (length *vic-ssbo*) 1)
          (aref *vic-ssbo* 12) 0)
    ;; Execute actual vicgrv-body RVSDG graph on CPU via grvrun-wave (local-x = 16 -> 2 waves/group)
    ;; sxgrv.lisp: param 0 = byte offset of parameter block in binding 1; params 1..7 mirror words 0..6
    (setf (aref *vic-frame* isel::+gf-ctl+) 255
          (aref *vic-frame* (+ isel::+gf-ctl+ 1)) 255
          (aref *vic-frame* isel::+gf-param+) 0)
    (dotimes (k 7)
      (setf (aref *vic-frame* (+ isel::+gf-param+ 1 k)) (aref *vic-ssbo* k)))
    (let* ((total (* w h))
           (ngroups (ash (+ total 15) -4)))
      (dotimes (gx ngroups)
        (vic-chk (format nil "~A wave0" name)
                 (isel::grvrun-wave *vic-frame* *vic-banks* gx 0 0 0) 0)
        (vic-chk (format nil "~A wave1" name)
                 (isel::grvrun-wave *vic-frame* *vic-banks* gx 0 0 8) 0)))
    ;; Compare every output pixel against src/lib/media/yuv.lisp Q16 reference
    (let ((mismatches 0))
      (dotimes (py h)
        (dotimes (px w)
          (let* ((y8 (logand (+ 16 (* px 13) (* py 23)) #xFF))
                 (cx (ash px -1))
                 (cy (ash py -1))
                 (u8 (logand (+ 40 (* cx 29) (* cy 37)) #xFF))
                 (v8 (logand (+ 200 (- (* cx 19)) (* cy 31)) #xFF))
                 (want (vic-ref-yuv-pixel y8 u8 v8 bt709 full swap-rb))
                 (dst-boff (vic-ref-gob-offset (* px 4) py dst-pitch dst-bh))
                 (got (aref *vic-ssbo* (+ dst-w (ash dst-boff -2)))))
            (unless (= got want)
              (when (= mismatches 0)
                (format t "FAIL ~A (~D,~D): got #x~8,'0X want #x~8,'0X~%" name px py got want))
              (setq mismatches (+ mismatches 1))))))
      (vic-chk (format nil "~A pixel-exact" name) mismatches 0))))

(defun run-vicgrv-test ()
  (let ((out-dir *vicgrv-out-dir*))
    ;; 1. Lower vicgrv-body through grvspv (SPIR-V) and execute the RVSDG graph via grvrun
    (setq isel::*grv-group-log2* 4 *sxg-group-y-log2* 0 *sx-image-io* 0)
    (let ((ok (vicgrv-body)))
      (vic-chk "spv vicgrv-body=1" ok 1)
      (isel::grvrun-prepare)
      (vic-run-case "grvrun bt601-lim-rgba-lin" 16 8 255 255 0)
      (vic-run-case "grvrun bt709-full-bgra-lin" 16 8 255 255 7)
      (vic-run-case "grvrun bt709-lim-nv21-lin" 16 8 255 255 9)
      (vic-run-case "grvrun bt601-lim-rgba-gob" 16 8 1 1 0)
      (setq isel:*gs-harness* 0 isel:*gs-use-iface* 0
            isel:*gs-sb-set* 2 isel:*gs-sb-base* 0 isel:*gs-sb-readonly* 0
            isel:*gs-local-x* 16 isel:*gs-local-y* 1 isel:*gs-local-z* 1
            isel:*gs-nan-preserve* 0 isel:*gs-denorm-preserve* 0)
      (let ((n (isel:grvspv-compile)))
        (vic-chk "spv why=0" isel:*grvspv-why* 0)
        (vic-chk "spv words>0" (> n 0) t)
        (format t "grvspv vicgrv: ~D words (why=~D)~%" n isel:*grvspv-why*)
        (when (and out-dir (> n 0))
          (vic-write-u32s (format nil "~A/vicgrv.spv" out-dir)
                          isel:*gs-words* n))))

    ;; 2. Lower vicgrv-body through grvdxil (DXIL cs_6_0)
    (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
    (let ((ok (vicgrv-body)))
      (vic-chk "dxil vicgrv-body=1" ok 1)
      (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
      (let ((len (isel:grvdxil-compile-stage isa.dxil:+dxil-stage-cs+)))
        (vic-chk "dxil why=0" isel:*grvdxil-why* 0)
        (vic-chk "dxil bytes>0" (> len 0) t)
        (format t "grvdxil vicgrv cs_6_0: ~D bytes (why=~D)~%" len isel:*grvdxil-why*)
        (when (and out-dir (> len 0))
          (vic-write-bytes (format nil "~A/vicgrv.dxo" out-dir)
                           (isa.dxil:dxm-out isel:*gd-m*) len))))

    ;; 3. Lower vicgrv-multi-body (multi-slot RGBA/BGRA) through grvspv AND grvdxil
    (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
    (let ((ok (vicgrv-multi-body)))
      (vic-chk "spv vicgrv-multi-body=1" ok 1)
      (setq isel:*gs-harness* 0 isel:*gs-use-iface* 0
            isel:*gs-sb-set* 2 isel:*gs-sb-base* 0 isel:*gs-sb-readonly* 0
            isel:*gs-local-x* 64 isel:*gs-local-y* 1 isel:*gs-local-z* 1
            isel:*gs-nan-preserve* 0 isel:*gs-denorm-preserve* 0)
      (let ((n (isel:grvspv-compile)))
        (vic-chk "spv multi why=0" isel:*grvspv-why* 0)
        (vic-chk "spv multi words>0" (> n 0) t)
        (format t "grvspv vicgrv_multi: ~D words (why=~D)~%" n isel:*grvspv-why*)
        (when (and out-dir (> n 0))
          (vic-write-u32s (format nil "~A/vicgrv_multi.spv" out-dir)
                          isel:*gs-words* n))))
    (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
    (let ((ok (vicgrv-multi-body)))
      (vic-chk "dxil vicgrv-multi-body=1" ok 1)
      (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
      (let ((len (isel:grvdxil-compile-stage isa.dxil:+dxil-stage-cs+)))
        (vic-chk "dxil multi why=0" isel:*grvdxil-why* 0)
        (vic-chk "dxil multi bytes>0" (> len 0) t)
        (format t "grvdxil vicgrv_multi cs_6_0: ~D bytes (why=~D)~%" len isel:*grvdxil-why*)
        (when (and out-dir (> len 0))
          (vic-write-bytes (format nil "~A/vicgrv_multi.dxo" out-dir)
                           (isa.dxil:dxm-out isel:*gd-m*) len))))

    ;; 4. Lower vicgrv-yuv-body (multi-slot NV12/NV21 output) through grvspv AND grvdxil
    (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
    (let ((ok (vicgrv-yuv-body)))
      (vic-chk "spv vicgrv-yuv-body=1" ok 1)
      (setq isel:*gs-harness* 0 isel:*gs-use-iface* 0
            isel:*gs-sb-set* 2 isel:*gs-sb-base* 0 isel:*gs-sb-readonly* 0
            isel:*gs-local-x* 64 isel:*gs-local-y* 1 isel:*gs-local-z* 1
            isel:*gs-nan-preserve* 0 isel:*gs-denorm-preserve* 0)
      (let ((n (isel:grvspv-compile)))
        (vic-chk "spv yuv why=0" isel:*grvspv-why* 0)
        (vic-chk "spv yuv words>0" (> n 0) t)
        (format t "grvspv vicgrv_yuv: ~D words (why=~D)~%" n isel:*grvspv-why*)
        (when (and out-dir (> n 0))
          (vic-write-u32s (format nil "~A/vicgrv_yuv.spv" out-dir)
                          isel:*gs-words* n))))
    (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
    (let ((ok (vicgrv-yuv-body)))
      (vic-chk "dxil vicgrv-yuv-body=1" ok 1)
      (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
      (let ((len (isel:grvdxil-compile-stage isa.dxil:+dxil-stage-cs+)))
        (vic-chk "dxil yuv why=0" isel:*grvdxil-why* 0)
        (vic-chk "dxil yuv bytes>0" (> len 0) t)
        (format t "grvdxil vicgrv_yuv cs_6_0: ~D bytes (why=~D)~%" len isel:*grvdxil-why*)
        (when (and out-dir (> len 0))
          (vic-write-bytes (format nil "~A/vicgrv_yuv.dxo" out-dir)
                           (isa.dxil:dxm-out isel:*gd-m*) len))))

    (when (> *vicgrv-fail* 0)
      (error "present_vicgrv: ~D failures" *vicgrv-fail*))
    (format t "PASS: present_vicgrv (grvrun CPU + grvspv + grvdxil + multi-slot + NV12/YUV + GOB)~%")))

(run-vicgrv-test)
