;;;; batch4grv.lisp - Validate rtwbgrv-body and texrepackgrv-body through BOTH grvspv (SPIR-V)
;;;; and grvdxil (DXIL cs_6_0), emitting .spv and .dxo for spirv-val + dxc + dxil.dll validation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *batch4grv-out-dir* nil)
(defvar *batch4grv-fail* 0)

(defun b4-chk (name got want)
  (unless (equal got want)
    (setq *batch4grv-fail* (+ *batch4grv-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(defun b4-write-u32s (path arr count)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i count)
      (let ((w (aref arr i)))
        (write-byte (ldb (byte 8 0) w) s)
        (write-byte (ldb (byte 8 8) w) s)
        (write-byte (ldb (byte 8 16) w) s)
        (write-byte (ldb (byte 8 24) w) s)))))

(defun b4-write-bytes (path arr count)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i count) (write-byte (aref arr i) s))))

(defun b4-compile-shader (name body-fn out-dir)
  ;; 1. SPIR-V via grvspv
  (let ((ok (funcall body-fn)))
    (b4-chk (format nil "~A spv body=1" name) ok 1)
    (setq isel:*gs-harness* 0 isel:*gs-use-iface* 0
          isel:*gs-sb-set* 2 isel:*gs-sb-base* 0 isel:*gs-sb-readonly* 0
          isel:*gs-local-x* 64 isel:*gs-local-y* 1 isel:*gs-local-z* 1
          isel:*gs-nan-preserve* 0 isel:*gs-denorm-preserve* 0)
    (let ((n (isel:grvspv-compile)))
      (b4-chk (format nil "~A spv why=0" name) isel:*grvspv-why* 0)
      (b4-chk (format nil "~A spv words>0" name) (> n 0) t)
      (format t "grvspv ~A: ~D words (why=~D)~%" name n isel:*grvspv-why*)
      (when (and out-dir (> n 0))
        (b4-write-u32s (format nil "~A/~A.spv" out-dir name) isel:*gs-words* n))))
  ;; 2. DXIL cs_6_0 via grvdxil
  (let ((ok (funcall body-fn)))
    (b4-chk (format nil "~A dxil body=1" name) ok 1)
    (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
    (let ((len (isel:grvdxil-compile-stage isa.dxil:+dxil-stage-cs+)))
      (b4-chk (format nil "~A dxil why=0" name) isel:*grvdxil-why* 0)
      (b4-chk (format nil "~A dxil bytes>0" name) (> len 0) t)
      (format t "grvdxil ~A cs_6_0: ~D bytes (why=~D)~%" name len isel:*grvdxil-why*)
      (when (and out-dir (> len 0))
        (b4-write-bytes (format nil "~A/~A.dxo" out-dir name)
                        (isa.dxil:dxm-out isel:*gd-m*) len)))))

(defun run-batch4grv-test ()
  (b4-compile-shader "rtwbgrv" #'rtwbgrv-body *batch4grv-out-dir*)
  (b4-compile-shader "texrepackgrv" #'texrepackgrv-body *batch4grv-out-dir*)
  (when (> *batch4grv-fail* 0)
    (error "present_batch4grv: ~D failures" *batch4grv-fail*))
  (format t "PASS: present_batch4grv (rtwbgrv + texrepackgrv grvspv + grvdxil)~%"))

(run-batch4grv-test)
