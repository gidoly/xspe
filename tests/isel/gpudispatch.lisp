;;;; gpudispatch.lisp - Phase 1.5 PR 3 dispatcher tests (Phee's 3 rules + plancore +PLNK-GPU+ + grvcover parity)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

;;; ---- 1. Rule 2: CPU path is the default (uncalibrated / nogpu / failed probe) ----

(let ((core::*gpu-slots* nil))
  (multiple-value-bind (shares end) (core::gpu-dispatch-split 16 :gran 1 :bytes-per-item 64)
    (assert (equal shares '((0 . 16))))
    (assert (= end 0)))
  (multiple-value-bind (shares end) (core::gpu-dispatch-split 250000 :gran 64 :bytes-per-item 64)
    (assert (equal shares '((0 . 250000))))
    (assert (= end 0))))

;; Uncalibrated :dynamic slots and failed probes (:ok nil) must default 100% to CPU
(let ((core::*gpu-slots* nil))
  (core::register-gpu-slot 0 '(:host :sw :cost :cpu :dynamic t))
  (core::register-gpu-slot 1 '(:host :vk :cost generic-gpu :dynamic t))
  (multiple-value-bind (shares end) (core::gpu-dispatch-split 4096 :gran 64 :bytes-per-item 64)
    (assert (equal shares '((0 . 4096))))
    (assert (= end 0)))
  (let* ((disc (list (list :index 0 :host :vk :vendor #x1002 :device #x13c0 :tier :native :shadowed nil
                           :discrete nil :uma t :compute-queues 4 :int64 t :ban-srem nil :name "Mock iGPU")))
         (bad-probes (list (list :index 0 :ok nil :launch-fs 0 :wg-fs 0 :op-fs 0 :copy-mbps 0 :cost-fs 0)))
         (cprobe (list :ok t :op-fs 2000000 :item-fs 500000000)))
    (core::gpu-calibrate-slots :cpu-probe cprobe :gpu-probes bad-probes :discovered disc)
    (multiple-value-bind (shares end) (core::gpu-dispatch-split 4096 :gran 64 :bytes-per-item 64)
      (assert (equal shares '((0 . 4096))))
      (assert (> end 0)))))

;;; ---- 2. Rule 1: Zero fixed thresholds — split comes purely from calibrated prices ----

(let* ((core::*gpu-slots* nil)
       (disc (list
              (list :index 0 :host :vk :vendor #x1002 :device #x13c0 :tier :native :shadowed nil
                    :discrete nil :uma t :compute-queues 4 :int64 t :ban-srem nil :name "Mock iGPU")
              (list :index 1 :host :vk :vendor #x10de :device #x2684 :tier :native :shadowed nil
                    :discrete t :uma nil :compute-queues 8 :int64 t :ban-srem nil :name "Mock dGPU")))
       (gprobes (list
                 (list :index 0 :ok t :timestamp t :launch-fs 22000000000 :wg-fs 500000000
                       :op-fs 50000 :copy-mbps 0 :cost-fs 54000000000)
                 (list :index 1 :ok t :timestamp t :launch-fs 60000000000 :wg-fs 80000000
                       :op-fs 5000 :copy-mbps 24000 :cost-fs 65120000000)))
       (cprobe (list :ok t :op-fs 2000000 :item-fs 500000000)))
  (core::gpu-calibrate-slots :cpu-probe cprobe :gpu-probes gprobes :discovered disc :register t)
  ;; Small batch (16 items): stays on CPU purely by price (launch latency > 16 * CPU per-item)
  (multiple-value-bind (s16 e16)
      (core::gpu-dispatch-split 16 :gran 16 :bytes-per-item 64 :cpu-per-fs 500000000)
    (assert (equal s16 '((0 . 16))))
    (assert (= e16 (* 16 500000000))))
  ;; Medium batch whole-batch (4096 items): iGPU wins by price
  (multiple-value-bind (s4k e4k)
      (core::gpu-dispatch-split 4096 :gran 4096 :bytes-per-item 64 :cpu-per-fs 500000000)
    (assert (equal s4k '((1 . 4096))))
    (assert (< e4k (* 4096 500000000))))
  ;; Medium batch shared across CPU + iGPU (gran = 64): both slots get non-zero shares summing to 4096
  (multiple-value-bind (ssplit esplit)
      (core::gpu-dispatch-split 4096 :gran 64 :bytes-per-item 64 :cpu-per-fs 500000000)
    (assert (= (reduce #'+ ssplit :key #'cdr) 4096))
    (assert (assoc 0 ssplit))
    (assert (assoc 1 ssplit))
    (assert (< esplit (* 4096 500000000))))
  ;; Large batch whole-batch (250000 items): dGPU wins by throughput over iGPU and CPU
  (multiple-value-bind (s250k e250k)
      (core::gpu-dispatch-split 250000 :gran 250000 :bytes-per-item 64 :cpu-per-fs 500000000)
    (assert (equal s250k '((2 . 250000))))
    (assert (< e250k (* 250000 500000000))))
  ;; High transfer cost on a narrow link makes CPU cheaper than moving data to dGPU
  (core::register-gpu-slot 3 '(:host :vk :cost generic-gpu :dynamic t :memory :local
                               :launch-fs 1000 :op-fs 100 :copy-mbps 10 :link-mbps 10))
  (let ((core::*gpu-slots* (list (assoc 0 core::*gpu-slots*) (assoc 3 core::*gpu-slots*))))
    (multiple-value-bind (s-xfer e-xfer)
        (core::gpu-dispatch-split 1000 :gran 1000 :bytes-per-item 64 :cpu-per-fs 500000000)
      (declare (ignore e-xfer))
      (assert (equal s-xfer '((0 . 1000)))))))

;;; ---- 3. plancore +PLNK-GPU+ calibrated planning ----

;; Uncalibrated: never returns +PLNK-GPU+
(plng-gpu-cal 0 0 0 0 0)
(plng-begin 1 0 1 1000000 32 0 32)
(plng-fact +plnk-alu+ 0 64)
(assert (/= (plng-decide) +plnk-gpu+))

;; Calibrated: small constant count stays on CPU by price; large constant count chooses +PLNK-GPU+
(assert (= (plng-gpu-cal 1 22000000000 50000 0 2000000) 1))
(plng-begin 1 0 1 8 32 0 32)
(plng-fact +plnk-alu+ 0 4)
(assert (/= (plng-decide) +plnk-gpu+))

(plng-begin 1 0 1 1000000 32 0 32)
(plng-fact +plnk-alu+ 0 64)
(assert (= (plng-decide) +plnk-gpu+))
(assert (= (plng-gpu-launch) 22000000000))
(assert (< (plng-gpu-per) (plng-cpu-per)))
(assert (> (plng-threshold) 1))

;; Runtime-count loop: returns +PLNK-GPU+ when cbits reaches calibrated crossover, else stays on CPU
(plng-begin 1 0 0 0 32 0 32)
(plng-fact +plnk-alu+ 0 64)
(assert (= (plng-decide) +plnk-gpu+))
(let ((thr (plng-threshold)))
  (assert (> thr 1))
  ;; Narrow count type whose max < thr stays on CPU
  (plng-begin 1 0 0 0 4 0 32)
  (plng-fact +plnk-alu+ 0 64)
  (assert (/= (plng-decide) +plnk-gpu+)))

;; Host calls or nested loops never go to GPU
(plng-begin 0 0 1 1000000 32 0 32)
(plng-fact +plnk-alu+ 0 64)
(plng-fact +plnk-host+ 0 1)
(assert (/= (plng-decide) +plnk-gpu+))

(plng-begin 1 1 1 1000000 32 0 32)
(plng-fact +plnk-alu+ 0 64)
(assert (/= (plng-decide) +plnk-gpu+))

;; Reset plancore calibration back to CPU default
(plng-gpu-cal 0 0 0 0 0)

;;; ---- 4. Rule 3: Same answers (CPU vs GPU on a small grvcover batch) ----

(defun gd-pack-small-batch (mem params)
  "Pack a small 11-candidate diverse cover-search batch into MEM and PARAMS."
  (let* ((np 0) (nc 0) (ns 0)
         (ptag (make-array 256 :element-type 'u8 :initial-element 0))
         (pval (make-array 256 :element-type 'u32 :initial-element 0))
         (pnext (make-array 256 :element-type 'u32 :initial-element 0))
         (croot (make-array 64 :element-type 'u32 :initial-element 0))
         (cnvars (make-array 64 :element-type 'u8 :initial-element 0))
         (csubj (make-array 64 :element-type 'u32 :initial-element 0))
         (stag (make-array 64 :element-type 'u8 :initial-element 0))
         (sval (make-array 64 :element-type 'u32 :initial-element 0))
         (snext (make-array 64 :element-type 'u32 :initial-element 0))
         (sid (make-array 64 :element-type 'u32 :initial-element 0)))
    (labels ((snode (tag val next id)
               (let ((i ns))
                 (setf (aref stag i) tag (aref sval i) val (aref snext i) next (aref sid i) id)
                 (incf ns) i))
             (pnode (tag val next)
               (let ((i np))
                 (setf (aref ptag i) tag (aref pval i) val (aref pnext i) next)
                 (incf np) i))
             (cand (root nvars)
               (let ((c nc))
                 (setf (aref croot c) root (aref cnvars c) nvars (aref csubj c) 0)
                 (incf nc) c)))
      ;; Subject: (ADD (MUL x y) (MUL x y))
      (snode +grv-cover-tag-form+ 3 10 100)
      (snode +grv-cover-tag-atom+ 10 2 10)
      (snode +grv-cover-tag-form+ 3 6 101)
      (snode +grv-cover-tag-atom+ 11 4 11)
      (snode +grv-cover-tag-atom+ 20 5 20)
      (snode +grv-cover-tag-atom+ 21 6 21)
      (snode +grv-cover-tag-form+ 3 10 101)
      (snode +grv-cover-tag-atom+ 11 8 11)
      (snode +grv-cover-tag-atom+ 20 9 20)
      (snode +grv-cover-tag-atom+ 21 10 21)
      ;; P0: (ADD v0 v0) -> MATCH v0=2
      (let ((r0 np))
        (pnode +grv-cover-tag-form+ 3 (+ r0 4))
        (pnode +grv-cover-tag-atom+ 10 (+ r0 2))
        (pnode +grv-cover-tag-var+ 0 (+ r0 3))
        (pnode +grv-cover-tag-var+ 0 (+ r0 4))
        ;; P1: (ADD (MUL v0 v1) (MUL v1 v0)) -> FAIL
        (let ((r1 np))
          (pnode +grv-cover-tag-form+ 3 (+ r1 10))
          (pnode +grv-cover-tag-atom+ 10 (+ r1 2))
          (pnode +grv-cover-tag-form+ 3 (+ r1 6))
          (pnode +grv-cover-tag-atom+ 11 (+ r1 4))
          (pnode +grv-cover-tag-var+ 0 (+ r1 5))
          (pnode +grv-cover-tag-var+ 1 (+ r1 6))
          (pnode +grv-cover-tag-form+ 3 (+ r1 10))
          (pnode +grv-cover-tag-atom+ 11 (+ r1 8))
          (pnode +grv-cover-tag-var+ 1 (+ r1 9))
          (pnode +grv-cover-tag-var+ 0 (+ r1 10))
          ;; P2: (ADD (MUL v0 v1) (MUL v0 v1)) -> MATCH v0=4 v1=5
          (let ((r2 np))
            (pnode +grv-cover-tag-form+ 3 (+ r2 10))
            (pnode +grv-cover-tag-atom+ 10 (+ r2 2))
            (pnode +grv-cover-tag-form+ 3 (+ r2 6))
            (pnode +grv-cover-tag-atom+ 11 (+ r2 4))
            (pnode +grv-cover-tag-var+ 0 (+ r2 5))
            (pnode +grv-cover-tag-var+ 1 (+ r2 6))
            (pnode +grv-cover-tag-form+ 3 (+ r2 10))
            (pnode +grv-cover-tag-atom+ 11 (+ r2 8))
            (pnode +grv-cover-tag-var+ 0 (+ r2 9))
            (pnode +grv-cover-tag-var+ 1 (+ r2 10))
            ;; P3: (ADD v0 OPEN) -> ASK
            (let ((r3 np))
              (pnode +grv-cover-tag-form+ 3 (+ r3 4))
              (pnode +grv-cover-tag-atom+ 10 (+ r3 2))
              (pnode +grv-cover-tag-var+ 0 (+ r3 3))
              (pnode +grv-cover-tag-open+ 0 (+ r3 4))
              ;; P4: (SUB v0 v1) -> FAIL
              (let ((r4 np))
                (pnode +grv-cover-tag-form+ 3 (+ r4 4))
                (pnode +grv-cover-tag-atom+ 12 (+ r4 2))
                (pnode +grv-cover-tag-var+ 0 (+ r4 3))
                (pnode +grv-cover-tag-var+ 1 (+ r4 4))
                ;; P5: bare v7 -> MATCH v7=0
                (let ((r5 np))
                  (pnode +grv-cover-tag-var+ 7 (+ r5 1))
                  ;; P6: bare OPEN -> ASK
                  (let ((r6 np))
                    (pnode +grv-cover-tag-open+ 0 (+ r6 1))
                    (cand r0 1) (cand r1 2) (cand r2 2) (cand r3 1)
                    (cand r4 2) (cand r5 8) (cand r6 0)
                    (cand r0 1) (cand r2 2) (cand r3 1) (cand r4 2)))))))))
    (grv-cover-pack-batch mem params ptag pval pnext croot cnvars csubj stag sval snext sid np nc ns 8)))

(grv-cover-build-batch-graph 6)
(let ((spv-n (grvspv-compile)))
  (assert (> spv-n 0))
  (assert (= *grvspv-why* 0))
  (let* ((mem-init (make-array 4096 :element-type 'u32 :initial-element 0))
         (mem-want (make-array 4096 :element-type 'u32 :initial-element 0))
         (mem-cpu (make-array 4096 :element-type 'u32 :initial-element 0))
         (mem-disp (make-array 4096 :element-type 'u32 :initial-element 0))
         (params (make-array 16 :element-type 'u32 :initial-element 0))
         (total-words (gd-pack-small-batch mem-init params)))
    (dotimes (i total-words)
      (setf (aref mem-want i) (aref mem-init i)
            (aref mem-cpu i) (aref mem-init i)
            (aref mem-disp i) (aref mem-init i)))
    (grv-cover-cpu-run mem-want params)

    ;; 4a. Uncalibrated / empty discovery defaults to CPU and matches mem-want word-for-word
    (let ((core::*gpu-slots* nil))
      (multiple-value-bind (backend slot end)
          (core::gpu-dispatch-cover mem-cpu params *gs-words* spv-n
                                    :n-cand 11 :total-words total-words
                                    :cpu-fn #'grv-cover-cpu-run
                                    :cpu-probe (list :ok nil)
                                    :gpu-probes nil
                                    :discovered nil)
        (declare (ignore slot end))
        (assert (eq backend :cpu))
        (dotimes (i total-words)
          (assert (= (aref mem-cpu i) (aref mem-want i))))))

    ;; 4a-bis. Failed CPU probe falls back to CPU even when GPU discovery/probes are supplied
    (let ((core::*gpu-slots* nil))
      (dotimes (i total-words)
        (setf (aref mem-disp i) (aref mem-init i)))
      (multiple-value-bind (backend slot end)
          (core::gpu-dispatch-cover mem-disp params *gs-words* spv-n
                                    :n-cand 11 :total-words total-words
                                    :cpu-fn #'grv-cover-cpu-run
                                    :cpu-probe (list :ok nil)
                                    :gpu-probes (list (list :index 0 :ok t :launch-fs 1 :wg-fs 1 :op-fs 1 :copy-mbps 0 :cost-fs 65))
                                    :discovered (list (list :index 0 :host :vk :tier :native :uma t :compute-queues 1 :int64 t)))
        (declare (ignore slot end))
        (assert (eq backend :cpu))
        (dotimes (i total-words)
          (assert (= (aref mem-disp i) (aref mem-want i))))))

    ;; 4b. Invalid GPU slot in %gpu-dispatch degrades cleanly to NIL
    (when (fboundp '%gpu-dispatch)
      (assert (null (%gpu-dispatch -1 *gs-words* spv-n params 16 mem-disp total-words 1))))

    ;; 4c. Live GPU parity when Vulkan compute slot is present (else clean nogpu CPU fallback)
    (let* ((live-disc (and (fboundp '%gpu-slots) (funcall '%gpu-slots)))
           (live-gp (and (fboundp '%gpu-probe) (funcall '%gpu-probe)))
           (live-ok (find-if (lambda (p) (and (getf p :ok) (> (getf p :op-fs) 0))) live-gp)))
      (dotimes (i total-words)
        (setf (aref mem-disp i) (aref mem-init i)))
      (if live-ok
          ;; Force price win on the live GPU slot (low launch-fs) for the small 11-item batch
          (let* ((idx (getf live-ok :index))
                 (dmatch (or (find idx live-disc :key (lambda (x) (getf x :index)) :test #'eql)
                             (list :index idx :host :vk :tier :native :uma t :compute-queues 1 :int64 t)))
                 (low-gp (list (list :index idx :ok t :launch-fs 1 :wg-fs 1 :op-fs 1 :copy-mbps 0 :cost-fs 65)))
                 (hi-cp (list :ok t :op-fs 2000000 :item-fs 500000000))
                 (core::*gpu-slots* nil))
            (multiple-value-bind (backend slot end)
                (core::gpu-dispatch-cover mem-disp params *gs-words* spv-n
                                          :n-cand 11 :total-words total-words
                                          :cpu-fn #'grv-cover-cpu-run
                                          :cpu-probe hi-cp
                                          :gpu-probes low-gp
                                          :discovered (list dmatch))
              (declare (ignore slot end))
              (assert (eq backend :gpu))
              (dotimes (i total-words)
                (assert (= (aref mem-disp i) (aref mem-want i))))
              (format t "gpudispatch-ok: mode=gpu words=~D~%" total-words)))
          (let ((core::*gpu-slots* nil))
            (multiple-value-bind (backend slot end)
                (core::gpu-dispatch-cover mem-disp params *gs-words* spv-n
                                          :n-cand 11 :total-words total-words
                                          :cpu-fn #'grv-cover-cpu-run)
              (declare (ignore slot end))
              (assert (eq backend :cpu))
              (dotimes (i total-words)
                (assert (= (aref mem-disp i) (aref mem-want i))))
              (format t "gpudispatch-ok: mode=nogpu-fallback words=~D~%" total-words)))))))
