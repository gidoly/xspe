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
(defvar *qb-mark-read-calls* 0)

(defun mx-query-zpass-mark-read (id)
  (declare (type (unsigned-byte 32) id) (ignore id))
  (setq *qb-mark-read-calls* (+ *qb-mark-read-calls* 1))
  #x100000000)

(defun mx-query-cond-pred (mark-id gfx addr)
  (declare (type (unsigned-byte 32) mark-id) (type (unsigned-byte 64) addr) (type gfx gfx))
  (when (= *qb-cond-ok* 0) (return-from mx-query-cond-pred 0))
  (setq *qb-last-mark* mark-id *qb-last-inv* 0)
  (gfx-condition gfx (gfx-code condition-mode non-zero) 0 addr #xCAFE0000 #x820)
  1)

(defun mx-query-cond-cmp (mark-a prev-a mark-b prev-b invert gfx addr)
  (declare (type (unsigned-byte 32) mark-a mark-b) (type (unsigned-byte 64) prev-a prev-b addr)
           (type (unsigned-byte 8) invert) (type gfx gfx) (ignore mark-b prev-b))
  (when (= *qb-cond-ok* 0) (return-from mx-query-cond-cmp 0))
  (setq *qb-last-mark* mark-a *qb-last-prev* prev-a *qb-last-inv* invert)
  (gfx-condition gfx (gfx-code condition-mode non-zero) invert addr #xCAFE0000 #x830)
  1)

(defun qb-count-spv-op (n target-op)
  "Count instructions with SPIR-V opcode TARGET-OP in the N-word module in ISEL:*GS-WORDS*."
  (let ((i 5) (cnt 0))
    (loop while (< i n) do
      (let* ((w (aref isel:*gs-words* i))
             (wc (ash w -16))
             (op (logand w #xFFFF)))
        (when (= wc 0) (return))
        (when (= op target-op) (setq cnt (+ cnt 1)))
        (setq i (+ i wc))))
    cnt))

(defun qb-sim-pred-64 (prev-lo prev-hi segs)
  "Reference model of query-pred-body: 64-bit carry sum + (sum_lo != 0 && sum_hi != 0) matching mx-render-on-p."
  (let ((lo prev-lo) (hi prev-hi))
    (dolist (s segs)
      (let* ((c-lo (car s)) (c-hi (cdr s))
             (sum-lo (logand (+ lo c-lo) #xFFFFFFFF))
             (carry (if (< sum-lo lo) 1 0))
             (sum-hi (logand (+ hi c-hi carry) #xFFFFFFFF)))
        (setq lo sum-lo hi sum-hi)))
    (if (and (/= lo 0) (/= hi 0)) 1 0)))

(defun run-vk-querybody-test ()
  ;; 1. Compile all 3 shared querybody.lisp RVSDG kernels via grvspv
  (present::detile-begin)
  (present:query-pred-body)
  (let ((n1 (present::detile-compile-spv)))
    (qb-check "grvspv query-pred-body words>0" (> n1 0) t)
    ;; Verify qbody-accum64 carry (OpULessThan=176 >= 2) and (sum_lo != 0 && sum_hi != 0)
    ;; (OpINotEqual=171 >= 2, OpSelect=169 >= 3) matching mx-render-on-p bit-for-bit
    (qb-check "query-pred-body OpULessThan>=2 (loop+carry)" (>= (qb-count-spv-op n1 176) 2) t)
    (qb-check "query-pred-body OpINotEqual>=2 (lo!=0 && hi!=0)" (>= (qb-count-spv-op n1 171) 2) t)
    (qb-check "query-pred-body OpSelect>=3 (carry+nested-and)" (>= (qb-count-spv-op n1 169) 3) t)
    (qb-dump-spv "query_pred" n1)
    (format t "grvspv query-pred-body: ~D words~%" n1))

  ;; Verify 64-bit carry + (lo != 0 && hi != 0) parity with mx-render-on-p
  (qb-check "pred64 carry to exact 2^32 (lo=0,hi=1)->0"
            (qb-sim-pred-64 #xFFFFFFFF 0 (list (cons 1 0))) 0)
  (qb-check "pred64 carry past 2^32 (lo=1,hi=1)->1"
            (qb-sim-pred-64 #xFFFFFFFF 0 (list (cons 2 0))) 1)
  (qb-check "pred64 lo!=0 hi=0 ->0"
            (qb-sim-pred-64 5 0 nil) 0)
  (qb-check "pred64 lo=0 hi!=0 ->0"
            (qb-sim-pred-64 0 1 nil) 0)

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

  ;; 3. Unit-test present-query-eval-{pred,cmp} fallback, present-query-pred-open reset, and chunk-tail guard
  (let ((p present:*present*))
    (setf (present:pr-open p) 0)
    (qb-check "eval-pred closed presenter=0" (present:present-query-eval-pred p 2) 0)
    (qb-check "eval-cmp closed presenter=0" (present:present-query-eval-cmp p 2 0 0 0) 0)
    (setq present::*present-qpred-pipe* #x1111
          present::*present-qcmp-pipe* #x2222
          present::*present-qpred-failed* 1
          present::*present-qcmp-failed* 1
          present:*present-query-pred-buf* #x1234
          present:*present-query-pred-off* #x5678)
    (present:present-query-pred-open)
    (qb-check "query-pred-open resets qpred-pipe=0" present::*present-qpred-pipe* 0)
    (qb-check "query-pred-open resets qcmp-pipe=0" present::*present-qcmp-pipe* 0)
    (qb-check "query-pred-open resets qpred-failed=0" present::*present-qpred-failed* 0)
    (qb-check "query-pred-open resets qcmp-failed=0" present::*present-qcmp-failed* 0)
    (qb-check "query-pred-open resets pred-buf=0" present:*present-query-pred-buf* 0)
    (qb-check "query-pred-open resets pred-off=0" present:*present-query-pred-off* 0)
    (present:present-query-pred-close p)
    (qb-check "close resets pipe=0" present::*present-qpred-pipe* 0)
    ;; Deterministic chunk-tail refusal + in-bounds progression check under ctil --eval:
    ;; With chunk = 2 * gcn, headroom = chunk / 4 (flushes only > 3/4 * chunk), and
    ;; tail-off = (chunk - gcn) + 256 is below the headroom threshold so present-frame does NOT flush,
    ;; present-upload-block allocates at tail-off, and (> (+ local gcn) chunk) returns 0 BEFORE
    ;; present-end-pass (leaving pr-pass-open = 1). At ok-off = 256, eval-{pred,cmp} pass the
    ;; chunk-tail guard and reach present-end-pass (clearing pr-pass-open to 0).
    (let* ((gcn (present:present-gcn-data-bytes))
           (chunk (* 2 gcn))
           (tail-off (+ (- chunk gcn) 256))
           (ok-off 256))
      (qb-check "chunk-tail test gcn>0" (> gcn 0) t)
      (setf (present:pr-open p) 1
            (present::pr-cb p) 1
            (present::pr-in-flight p) 1
            (present::pr-slot p) 0
            (present::pr-upload-chunk p) chunk
            (present::pr-upload-total p) chunk
            (present::pr-upload-limit p) chunk
            (present::pr-upload-size p) chunk
            (aref (present::pr-upload-buffers p) 0) #xBEEF0000)
      (setq present::*present-qpred-pipe* #x1111
            present::*present-qcmp-pipe* #x2222)
      ;; Chunk-tail: must allocate tail-off and refuse at chunk-tail guard BEFORE present-end-pass
      (setf (present::pr-upload p) tail-off
            (present::pr-pass-open p) 1)
      (qb-check "eval-pred refuses chunk tail" (present:present-query-eval-pred p 1) 0)
      (qb-check "eval-pred tail reached upload-block" (present::pr-upload p) (+ tail-off 2112))
      (qb-check "eval-pred tail stopped before end-pass" (present::pr-pass-open p) 1)
      (setf (present::pr-upload p) tail-off
            (present::pr-pass-open p) 1)
      (qb-check "eval-cmp refuses chunk tail" (present:present-query-eval-cmp p 1 0 0 0) 0)
      (qb-check "eval-cmp tail reached upload-block" (present::pr-upload p) (+ tail-off 2112))
      (qb-check "eval-cmp tail stopped before end-pass" (present::pr-pass-open p) 1)
      ;; In-bounds: must pass chunk-tail guard and reach present-end-pass (clearing pr-pass-open to 0)
      (setf (present::pr-upload p) ok-off
            (present::pr-pass-open p) 1)
      (present:present-query-eval-pred p 1)
      (qb-check "eval-pred in-bounds reached upload-block" (present::pr-upload p) (+ ok-off 2112))
      (qb-check "eval-pred in-bounds passed chunk-tail to end-pass" (present::pr-pass-open p) 0)
      (setf (present::pr-upload p) ok-off
            (present::pr-pass-open p) 1)
      (present:present-query-eval-cmp p 1 0 0 0)
      (qb-check "eval-cmp in-bounds reached upload-block" (present::pr-upload p) (+ ok-off 2112))
      (qb-check "eval-cmp in-bounds passed chunk-tail to end-pass" (present::pr-pass-open p) 0)
      ;; Clean up mock state
      (setf (present:pr-open p) 0 (present::pr-cb p) 0 (present::pr-pass-open p) 0)
      (present:present-query-pred-open)))

  ;; 4. Unit-test mx-try-gpu-condition across all modes + no premature mark-read + unsupported fallback
  (let ((gfx *mx-gfx*))
    (setq *mx-cond-draws-gpu* 0 *qb-cond-ok* 1 *qb-mark-read-calls* 0)
    (setf (reg-3d 0 set-render-enable-override)
          (mxv :3d set-render-enable-override mode use-render-enable)
          (reg-3d 0 set-render-enable-a) 0
          (reg-3d 0 set-render-enable-b) #x10000
          (reg-3d 0 set-render-enable-c)
          (mxv :3d set-render-enable-c mode conditional))
    (qb-check "cond mode=conditional -> T" (mx-try-gpu-condition 0 gfx) t)
    (qb-check "cond mode=conditional mark=2" *qb-last-mark* 2)
    (qb-check "cond mode=conditional no premature mark-read" *qb-mark-read-calls* 0)
    (qb-check "cond mode=conditional gfx.mode=non-zero"
              (gfx-ref gfx condition mode) (gfx-code condition-mode non-zero))
    (qb-check "cond mode=conditional invert=0" (gfx-ref gfx condition invert) 0)
    (qb-check "cond draws gpu=1" *mx-cond-draws-gpu* 1)

    ;; render-if-equal -> invert = 1
    (setf (reg-3d 0 set-render-enable-c)
          (mxv :3d set-render-enable-c mode render-if-equal))
    (qb-check "cond mode=render-if-equal -> T" (mx-try-gpu-condition 0 gfx) t)
    (qb-check "cond mode=render-if-equal invert=1" (gfx-ref gfx condition invert) 1)
    (qb-check "cond mode=render-if-equal no premature mark-read" *qb-mark-read-calls* 0)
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
