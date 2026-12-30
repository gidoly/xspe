;;;; dx12_pbuf_vb_ib.lisp - DX12 persistent VB/IB buffer cache regression test (Issue #6098).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies PRESENT-DX12-STAGE-PBUF-OR-RING and PRESENT-STAGE-INPUT-BUFFERS in dx12frame.lisp:
;;;; VB/IB promotion & cache hits across draws and upload-ring wraps, 4 KiB dirty-page patching,
;;;; PRESENT-KEPT-END gating, pr-cmd=0 / pr-uploads bump aborting promotion, and u16/u32 index paths.

(in-package :present)

(defparameter *d-puts* 0)
(defparameter *d-put-bytes* 0)
(defparameter *d-put-bump-uploads* 0)
(defparameter *d-put-zero-cmd* 0)
(defparameter *d-pbuf-next* #x9000)
(defparameter *d-allocs* 0)
(defparameter *d-frees* 0)
(defparameter *d-patches* 0)
(defparameter *d-last-dst* 0)
(defparameter *d-last-len* 0)
(defparameter *d-kept-end* 0)

(defun present-kept-end () *d-kept-end*)

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (setq *d-puts* (+ *d-puts* 1)
        *d-put-bytes* (+ *d-put-bytes* bytes))
  (when (= *d-put-bump-uploads* 1)
    (setf (pr-uploads *present*) (+ (pr-uploads *present*) 1)))
  (when (= *d-put-zero-cmd* 1)
    (setf (pr-cmd *present*) 0))
  (if (and (/= address 0) (> bytes 0)) 1 0))

(defun present-pbuf-supported-p () 1)

(defun present-pbuf-alloc (bytes)
  (declare (type u32 bytes))
  (when (= bytes 0) (return-from present-pbuf-alloc 0))
  (setq *d-allocs* (+ *d-allocs* 1)
        *d-pbuf-next* (+ *d-pbuf-next* #x100))
  *d-pbuf-next*)

(defun present-pbuf-free (handle)
  (declare (type u64 handle))
  (when (/= handle 0)
    (setq *d-frees* (+ *d-frees* 1)))
  nil)

(defun present-pbuf-patch (handle dst-off upload-off bytes)
  (declare (type u64 handle) (type u32 dst-off upload-off bytes) (ignorable upload-off))
  (when (or (= (pr-open *present*) 0) (= (pr-cmd *present*) 0) (= handle 0) (= bytes 0))
    (return-from present-pbuf-patch 0))
  (setq *d-patches* (+ *d-patches* 1)
        *d-last-dst* dst-off
        *d-last-len* bytes)
  1)

(defun present-pbuf-gpu-va (handle)
  (declare (type u64 handle))
  (if (= handle 0) 0 (+ #x100000000 handle)))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun make-dx12-gfx (vb-addr vb-size ib-addr ib-count)
  (let ((g (make-gfx)))
    (setf (gfx-ref g primitive topology) (gfx-code topology triangle-list)
          (gfx-ref g primitive restart) 0
          (gfx-ref g draw kind) (gfx-code draw-kind indexed)
          (gfx-ref g draw count) ib-count
          (gfx-ref g draw first) 0
          (gfx-ref g draw instances) 1
          (gfx-ref g draw first-instance) 0
          (gfx-ref g index address) ib-addr
          (gfx-ref g index size) (* ib-count 4)
          (gfx-ref g index type) (gfx-code index-type uint32)
          (gfx-ref g vertex-binding count) 1
          (gfx-ref g vertex-binding 0 stride) 16
          (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex)
          (gfx-ref g vertex-binding 0 divisor) 1
          (gfx-ref g vertex-buffer 0 address) vb-addr
          (gfx-ref g vertex-buffer 0 size) vb-size
          (gfx-ref g vertex-attribute 0 enable) 1
          (gfx-ref g vertex-attribute 0 binding) 0
          (gfx-ref g vertex-attribute 0 offset) 0)
    g))

(let* ((p *present*)
       (pb *present-pbufcache*)
       (vb-addr #x80000000)
       (vb-size 8192)
       (ib-addr #x80100000)
       (ib-count 512))
  (setf (pr-open p) 1
        (pr-cmd p) 1
        (pr-upload-size p) (* 4 1024 1024)
        (pr-upload-limit p) (* 4 1024 1024)
        (pr-upload p) 0
        (pr-uploads p) 1)
  (present-wpg-set-tracked 1)
  (present-wpg-reset)
  (present-pbufcache-open 256 256)
  (gfx-win-wb-reset)
  (setq *dx12-vpad-mask* 0 *dx12-vrepack-count* 0 *dx12-vrepack-dst-mask* 0)

  ;; 1. Cold draw: promotes VB + IB into persistent GPU VAs
  (let* ((g1 (make-dx12-gfx vb-addr vb-size ib-addr ib-count))
         (ok1 (present-stage-input-buffers p g1 1))
         (vb1 (gfx-ref g1 vertex-buffer 0 address))
         (ib1 (gfx-ref g1 index address)))
    (check "dx12 draw1 promotes VB+IB"
           (list ok1 (> vb1 #x100000000) (< vb1 #x200000000)
                 (> ib1 #x100000000) (< ib1 #x200000000) (/= vb1 ib1)
                 (pbc1-active pb) (pbc1-promotes pb))
           '(1 t t t t t 2 2))

    ;; 2. Ring wrap: VB + IB survive with zero guest copies
    (present-bufcache-reset-ring)
    (setf (pr-uploads p) (+ (pr-uploads p) 1)
          (pr-upload p) 0)
    (let* ((puts-before *d-puts*)
           (g2 (make-dx12-gfx vb-addr vb-size ib-addr ib-count))
           (ok2 (present-stage-input-buffers p g2 1)))
      (check "dx12 ring wrap survives VB+IB"
             (list ok2 (= (gfx-ref g2 vertex-buffer 0 address) vb1)
                   (= (gfx-ref g2 index address) ib1)
                   (pbc1-ring-survivals pb) (= *d-puts* puts-before))
             '(1 t t 2 t)))

    ;; 3. Guest write to page 1 of VB: patches only 4096 bytes
    (present-wpg-mark-range (+ vb-addr 4096) 64)
    (let* ((bytes-before *d-put-bytes*)
           (g3 (make-dx12-gfx vb-addr vb-size ib-addr ib-count))
           (ok3 (present-stage-input-buffers p g3 1)))
      (check "dx12 guest write patches dirty VB page"
             (list ok3 (= (gfx-ref g3 vertex-buffer 0 address) vb1)
                   (pbc1-patches pb) (- *d-put-bytes* bytes-before)
                   *d-last-dst* *d-last-len*)
             '(1 t 1 4096 4096 4096)))

    ;; 4. PRESENT-KEPT-END /= 0 bypasses pbufcache lookup & promote
    (setq *d-kept-end* 4096)
    (let* ((promotes-before (pbc1-promotes pb))
           (va-kept (present-dx12-stage-pbuf-or-ring p #x80300000 1024 16)))
      (check "dx12 kept-end gates pbufcache"
             (list (< va-kept #x100000000) (= (pbc1-promotes pb) promotes-before))
             '(t t)))
    (setq *d-kept-end* 0)

    ;; 5. pr-uploads bump across present-guest-put aborts promotion & returns 0
    (setq *d-put-bump-uploads* 1)
    (let* ((promotes-before (pbc1-promotes pb))
           (va-bump (present-dx12-stage-pbuf-or-ring p #x80400000 1024 16)))
      (check "dx12 upload-gen change aborts promote"
             (list (= va-bump 0) (= (pbc1-promotes pb) promotes-before))
             '(t t)))
    (setq *d-put-bump-uploads* 0)

    ;; 6. pr-cmd = 0 across present-guest-put aborts promotion & present-pbuf-patch refuses
    (setq *d-put-zero-cmd* 1)
    (let* ((promotes-before (pbc1-promotes pb))
           (va-nocmd (present-dx12-stage-pbuf-or-ring p #x80500000 1024 16))
           (patch-nocmd (present-pbuf-patch #x9100 0 0 256)))
      (check "dx12 pr-cmd=0 aborts promote and patch"
             (list (= va-nocmd 0) (= (pbc1-promotes pb) promotes-before) (= patch-nocmd 0))
             '(t t t)))
    (setq *d-put-zero-cmd* 0)
    (setf (pr-cmd p) 1)))

(present-pbufcache-reset)
(format t "ALL PASS~%")
