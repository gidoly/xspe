;;;; d3dkmtgrv.lisp - compile and dispatch shared grv compute shaders via SM89 on d3dkmt_nv.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(present-nv-compile-grv present-nv-compile-grv-at present-nv-dispatch-grv
            present-nv-grv-bytes present-nv-grv-gprs present-nv-grv-why
            present-nv-upload-grv-bytes present-nv-dispatch-grv-bytes)))

(declaim (type (simple-array u8 (3072)) *d3dkmt-grv-code*)
         (type u32 *d3dkmt-grv-bytes* *d3dkmt-grv-gprs* *d3dkmt-grv-why*))
(defvar *d3dkmt-grv-code* (make-array 3072 :element-type 'u8 :initial-element 0))
(defparameter *d3dkmt-grv-bytes* 0)
(defparameter *d3dkmt-grv-gprs* 0)
(defparameter *d3dkmt-grv-why* 0)

(defun d3dkmt-grv-upload (dst-cpu bytes)
  "Upload BYTES from *D3DKMT-GRV-CODE* to mapped kernel memory DST-CPU -> BYTES."
  (declare (type u64 dst-cpu) (type u32 bytes))
  (let ((off 0))
    (declare (type u32 off))
    (loop while (< off bytes) do
      (let* ((rem (wrap 32 (- bytes off)))
             (chunk (if (< rem 256) rem 256))
             (nw (ash (+ chunk 3) -2))
             (w 0))
        (declare (type u32 rem chunk nw w))
        (host-d3dkmt-arg-clear)
        (loop while (< w nw) do
          (let ((b0 (wrap 32 (+ off (* w 4))))
                (dw 0)
                (k 0))
            (declare (type u32 b0 dw k))
            (loop while (< k 4) do
              (when (< (+ b0 k) bytes)
                (setq dw (logior dw (ash (aref *d3dkmt-grv-code* (+ b0 k)) (* 8 k)))))
              (incf k))
            (host-d3dkmt-arg-set32 (* 4 w) dw))
          (incf w))
        (host-d3dkmt-write-mem (+ dst-cpu off) 0 chunk)
        (setq off (wrap 32 (+ off chunk))))))
  bytes)

(defun present-nv-upload-grv-bytes (bytes gprs)
  "Upload pre-compiled GRV bytes from *D3DKMT-GRV-CODE* into the resident kernel slot -> byte length, or 0."
  (declare (type u32 bytes gprs))
  (if (and (= (present-nv-gpu) 1) (/= (present-nv-kern-cpu) 0) (> bytes 0) (<= bytes 3072))
      (progn
        (d3dkmt-grv-upload (present-nv-kern-cpu) bytes)
        (setq *d3dkmt-grv-bytes* bytes
              *d3dkmt-grv-gprs* gprs
              *d3dkmt-grv-why* 0)
        bytes)
      (progn
        (setq *d3dkmt-grv-bytes* 0
              *d3dkmt-grv-gprs* 0
              *d3dkmt-grv-why* 2)
        0)))

(defun present-nv-dispatch-grv-bytes (bytes gprs gx gy gz bx by bz cb0-bytes &optional (shared 0))
  "Upload pre-compiled GRV bytes from *D3DKMT-GRV-CODE* and dispatch on d3dkmt_nv compute -> 1 or 0."
  (declare (type u32 bytes gprs gx gy gz bx by bz cb0-bytes shared))
  (let ((up (present-nv-upload-grv-bytes bytes gprs)))
    (declare (type u32 up))
    (if (= up 0)
        0
        (present-nv-compute gx gy gz bx by bz cb0-bytes gprs shared))))

(defmacro define-d3dkmt-grv-compiler ()
  (let ((pkg (find-package :isel)))
    (when pkg
      (let ((compile-fn (intern "SM89GRV-COMPILE-BYTES" pkg))
            (gpr-fn (intern "SM89GRV-GPR-COUNT" pkg)))
        `(progn
           (defun present-nv-compile-grv-at (dst-cpu max-bytes)
             "Compile the active grv graph via sm89grv and upload into DST-CPU (<= MAX-BYTES) -> byte length, or 0."
             (declare (type u64 dst-cpu) (type u32 max-bytes))
             (let ((bytes (,compile-fn *d3dkmt-grv-code* 0)))
               (declare (type u32 bytes))
               (cond
                 ((= bytes 0)
                  (setq *d3dkmt-grv-bytes* 0
                        *d3dkmt-grv-gprs* 0
                        *d3dkmt-grv-why* 1)
                  0)
                 ((or (= (present-nv-gpu) 0) (= dst-cpu 0) (> bytes max-bytes))
                  (setq *d3dkmt-grv-bytes* 0
                        *d3dkmt-grv-gprs* 0
                        *d3dkmt-grv-why* 2)
                  0)
                 (t
                  (d3dkmt-grv-upload dst-cpu bytes)
                  (setq *d3dkmt-grv-bytes* bytes
                        *d3dkmt-grv-gprs* (wrap 32 (,gpr-fn))
                        *d3dkmt-grv-why* 0)
                  bytes))))

           (defun present-nv-compile-grv ()
             "Compile the active grv graph via sm89grv and upload into the resident kernel slot -> byte length, or 0."
             (present-nv-compile-grv-at (present-nv-kern-cpu) 3072))

           (defun present-nv-dispatch-grv (gx gy gz bx by bz cb0-bytes &optional (shared 0))
             "Compile the active grv graph, upload it, and dispatch it on d3dkmt_nv compute -> 1 or 0."
             (declare (type u32 gx gy gz bx by bz cb0-bytes shared))
             (let ((bytes (present-nv-compile-grv)))
               (declare (type u32 bytes))
               (if (= bytes 0)
                   0
                   (present-nv-compute gx gy gz bx by bz cb0-bytes *d3dkmt-grv-gprs* shared)))))))))

(define-d3dkmt-grv-compiler)

(defun present-nv-grv-bytes ()
  "Return byte count of the last sm89grv compilation."
  *d3dkmt-grv-bytes*)

(defun present-nv-grv-gprs ()
  "Return QMD GPR count of the last sm89grv compilation."
  *d3dkmt-grv-gprs*)

(defun present-nv-grv-why ()
  "Return reason code of the last present-nv-compile-grv* call (0=ok, 1=isel refusal, 2=upload/size refusal)."
  *d3dkmt-grv-why*)
