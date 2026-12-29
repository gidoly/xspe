;;;; dx12_querybody_grv.lisp - Verify shared core:gfx querybody.lisp kernels lower cleanly
;;;; through grvdxil cs_6_0 with zero refusals and optional DXIL binary dump for dxil.dll validation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *qbd-fail* 0)
(defun qbd-check (name got want)
  (unless (equal got want)
    (setq *qbd-fail* (+ *qbd-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(defun qbd-compile-and-dump (name fn)
  (detile-begin)
  (funcall fn)
  (sxg-end)
  (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
  (let ((len (isel:grvdxil-compile-stage +dxil-stage-cs+)))
    (qbd-check (format nil "~A why=0" name) isel:*grvdxil-why* 0)
    (qbd-check (format nil "~A bytes>0" name) (> len 0) t)
    (format t "grvdxil ~A cs_6_0: ~D bytes (why=~D)~%" name len isel:*grvdxil-why*)
    (when (and (fboundp '%setting) (%setting "dxil-dump-dir") (> len 0))
      (let ((path (format nil "~A/~A.dxil" (%setting "dxil-dump-dir") name))
            (buf (isa.dxil:dxm-out isel:*gd-m*)))
        (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
          (dotimes (i len) (write-byte (aref buf i) s)))
        (format t "dumped ~A (~D bytes) to ~A~%" name len path)))))

(defun run-dx12-querybody-grv-test ()
  (assert (= (present-open 64 64 2) 0))
  (qbd-compile-and-dump "query_pred" #'query-pred-body)
  (qbd-compile-and-dump "query_cmp" #'query-cmp-body)
  (qbd-compile-and-dump "xfb_indirect" #'xfb-indirect-body)
  (present-close)
  (if (= *qbd-fail* 0)
      (format t "PASS: dx12_querybody_grv (3 DXIL cs_6_0 kernels, 0 failures)~%")
      (error "dx12_querybody_grv failed with ~D errors" *qbd-fail*)))

(run-dx12-querybody-grv-test)
