;;;; vk_querybody_grv.lisp - Verify shared querybody.lisp lowers cleanly through grvspv (SPIR-V)
;;;; and test mx-zpass-pending-find-exact + present-query-eval-{pred,cmp} + mx-try-gpu-condition.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *qb-fail* 0)
(defun qb-check (name got want)
  (unless (equal got want)
    (setq *qb-fail* (+ *qb-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(defun qb-dump-spv (name n)
  (when (and (fboundp '%setting) (%setting "spv-dump-dir") (> n 0))
    (let ((path (format nil "~A/~A.spv" (%setting "spv-dump-dir") name)))
      (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
        (dotimes (i n)
          (let ((w (aref isel:*gs-words* i)))
            (write-byte (ldb (byte 8 0) w) s)
            (write-byte (ldb (byte 8 8) w) s)
            (write-byte (ldb (byte 8 16) w) s)
            (write-byte (ldb (byte 8 24) w) s))))
      (format t "dumped ~A (~D words) to ~A~%" name n path))))

;; Test hooks overriding notinline dev.gpu.nvgpu hooks (mx-query-zpass-mark-read, mx-query-cond-pred, mx-query-cond-cmp)
(defvar *qb-cond-ok* 1)
(defvar *qb-last-mark* 0)
(defvar *qb-last-prev* 0)
(defvar *qb-last-inv* 0)
(defvar *qb-mark-val* #x100000000) ; exact 2^32 (low word 0, high word 1)

(defun mx-query-zpass-mark-read (id)
  (declare (type (unsigned-byte 32) id))
  (if (= id 2) *qb-mark-val* 0))

(defun mx-query-cond-pred (mark-id prev-accum gfx addr)
  (declare (type (unsigned-byte 32) mark-id) (type (unsigned-byte 64) prev-accum addr) (type gfx gfx))
  (when (= *qb-cond-ok* 0) (return-from mx-query-cond-pred 0))
  (setq *qb-last-mark* mark-id *qb-last-prev* prev-accum *qb-last-inv* 0)
  (gfx-condition gfx (gfx-code condition-mode non-zero) 0 addr #xCAFE0000 #x820)
  1)

(defun mx-query-cond-cmp (mark-a prev-a mark-b prev-b invert gfx addr)
  (declare (type (unsigned-byte 32) mark-a mark-b) (type (unsigned-byte 64) prev-a prev-b addr)
           (type (unsigned-byte 8) invert) (type gfx gfx) (ignore mark-b prev-b))
  (when (= *qb-cond-ok* 0) (return-from mx-query-cond-cmp 0))
  (setq *qb-last-mark* mark-a *qb-last-prev* prev-a *qb-last-inv* invert)
  (gfx-condition gfx (gfx-code condition-mode non-zero) invert addr #xCAFE0000 #x830)
  1)

(defun run-vk-querybody-test ()
  ;; 1. Compile all 3 shared querybody.lisp RVSDG kernels via grvspv
  (present::detile-begin)
  (present:query-pred-body)
  (let ((n1 (present::detile-compile-spv)))
    (qb-check "grvspv query-pred-body words>0" (> n1 0) t)
    (qb-dump-spv "query_pred" n1)
    (format t "grvspv query-pred-body: ~D words~%" n1))

  (present::detile-begin)
  (present:query-cmp-body)
  (let ((n2 (present::detile-compile-spv)))
    (qb-check "grvspv query-cmp-body words>0" (> n2 0) t)
    (qb-dump-spv "query_cmp" n2)
    (format t "grvspv query-cmp-body: ~D words~%" n2))

  (present::detile-begin)
  (present:xfb-indirect-body)
  (let ((n3 (present::detile-compile-spv)))
    (qb-check "grvspv xfb-indirect-body words>0" (> n3 0) t)
    (qb-dump-spv "xfb_indirect" n3)
    (format t "grvspv xfb-indirect-body: ~D words~%" n3))

  ;; 2. Unit-test mx-zpass-pending-find-exact
  (setq *mx-zpass-n* 0)
  (qb-check "find-exact empty=0" (mx-zpass-pending-find-exact #x10000) 0)

  ;; Enqueue two pending 16-byte ZPASS reports at #x10000 (marks 1, 2) and one reducing report at #x20000
  (setf (aref *mx-zpass-addr* 0) #x10000
        (aref *mx-zpass-mark* 0) 1
        (aref *mx-zpass-sz* 0) 0
        (aref *mx-zpass-red* 0) 0
        (aref *mx-zpass-addr* 1) #x10000
        (aref *mx-zpass-mark* 1) 2
        (aref *mx-zpass-sz* 1) 0
        (aref *mx-zpass-red* 1) 0
        (aref *mx-zpass-addr* 2) #x20000
        (aref *mx-zpass-mark* 2) 3
        (aref *mx-zpass-sz* 2) 0
        (aref *mx-zpass-red* 2) 1
        *mx-zpass-n* 3)
  (qb-check "find-exact latest mark=2" (mx-zpass-pending-find-exact #x10000) 2)
  (qb-check "find-exact non-overlap=0" (mx-zpass-pending-find-exact #x10010) 0)
  (qb-check "find-exact partial overlap=FFFF" (mx-zpass-pending-find-exact #x10004) #xFFFFFFFF)
  (qb-check "find-exact reduction op=FFFF" (mx-zpass-pending-find-exact #x20000) #xFFFFFFFF)

  ;; 3. Unit-test present-query-eval-{pred,cmp} fallback + close cleanup
  (let ((p present:*present*))
    (setf (present:pr-open p) 0)
    (qb-check "eval-pred closed presenter=0" (present:present-query-eval-pred p 2 #x100000000) 0)
    (qb-check "eval-cmp closed presenter=0" (present:present-query-eval-cmp p 2 #x100000000 0 0) 0)
    (present:present-query-pred-close p)
    (qb-check "close resets pipe=0" present::*present-qpred-pipe* 0))

  ;; 4. Unit-test mx-try-gpu-condition across all modes + 64-bit 0x1_0000_0000 + unsupported fallback
  (let ((gfx *mx-gfx*))
    (setq *mx-cond-draws-gpu* 0 *qb-cond-ok* 1)
    (setf (reg-3d 0 set-render-enable-override)
          (mxv :3d set-render-enable-override mode use-render-enable)
          (reg-3d 0 set-render-enable-a) 0
          (reg-3d 0 set-render-enable-b) #x10000
          (reg-3d 0 set-render-enable-c)
          (mxv :3d set-render-enable-c mode conditional))
    (qb-check "cond mode=conditional -> T" (mx-try-gpu-condition 0 gfx) t)
    (qb-check "cond mode=conditional mark=2" *qb-last-mark* 2)
    (qb-check "cond mode=conditional 64-bit 2^32" *qb-last-prev* #x100000000)
    (qb-check "cond mode=conditional gfx.mode=non-zero"
              (gfx-ref gfx condition mode) (gfx-code condition-mode non-zero))
    (qb-check "cond mode=conditional invert=0" (gfx-ref gfx condition invert) 0)
    (qb-check "cond draws gpu=1" *mx-cond-draws-gpu* 1)

    ;; render-if-equal -> invert = 1
    (setf (reg-3d 0 set-render-enable-c)
          (mxv :3d set-render-enable-c mode render-if-equal))
    (qb-check "cond mode=render-if-equal -> T" (mx-try-gpu-condition 0 gfx) t)
    (qb-check "cond mode=render-if-equal invert=1" (gfx-ref gfx condition invert) 1)
    (qb-check "cond mode=render-if-equal 64-bit 2^32" *qb-last-prev* #x100000000)
    (qb-check "cond draws gpu=2" *mx-cond-draws-gpu* 2)

    ;; render-if-not-equal -> invert = 0
    (setf (reg-3d 0 set-render-enable-c)
          (mxv :3d set-render-enable-c mode render-if-not-equal))
    (qb-check "cond mode=render-if-not-equal -> T" (mx-try-gpu-condition 0 gfx) t)
    (qb-check "cond mode=render-if-not-equal invert=0" (gfx-ref gfx condition invert) 0)
    (qb-check "cond draws gpu=3" *mx-cond-draws-gpu* 3)

    ;; Host conditional rendering unsupported -> NIL fallback
    (setq *qb-cond-ok* 0)
    (qb-check "cond unsupported -> NIL" (mx-try-gpu-condition 0 gfx) nil)
    (setq *qb-cond-ok* 1)

    ;; Partial overlap / reducing address -> NIL fallback
    (setf (reg-3d 0 set-render-enable-b) #x20000)
    (qb-check "cond reducing report -> NIL" (mx-try-gpu-condition 0 gfx) nil)

    ;; Override always-render -> NIL (handled on CPU without GPU work)
    (setf (reg-3d 0 set-render-enable-b) #x10000
          (reg-3d 0 set-render-enable-override)
          (mxv :3d set-render-enable-override mode always-render))
    (qb-check "cond override always-render -> NIL" (mx-try-gpu-condition 0 gfx) nil))

  (if (= *qb-fail* 0)
      (format t "PASS: vk_querybody_grv (3 SPIR-V kernels + 64-bit pred + all render-enable modes, 0 failures)~%")
      (error "vk_querybody_grv failed with ~D errors" *qb-fail*)))

(run-vk-querybody-test)
