;;;; streamplan.lisp - declarative command-stream, syncpoint, stall-prevention & CPU/GPU multiplexing resolver.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds on passplan.lisp (PP-RT-TABLE, DEFINE-PASS-HOST) to resolve command streams,
;;;; monotonic syncpoints, cross-queue stall bubbles, and heterogeneous CPU/GPU workload
;;;; multiplexing across arbitrary graphics and compute backends without naming any vendor
;;;; or architecture.
;;;;
;;;; Two execution layers share one cost model:
;;;;   1. Ahead-of-time resolver (STREAMPLAN-RESOLVE / STREAMPLAN-VERIFY):
;;;;      - Elides provably redundant syncpoint waits (same-queue dominance or already
;;;;        satisfied monotonic threshold) and coalesces superseded signals.
;;;;      - Hoists independent work into cross-queue signal->wait bubbles to prevent
;;;;        wide-system stalls while preserving all RAW/WAR/WAW resource hazards.
;;;;      - Evaluates All-CPU, All-GPU, and Pair-Split (CPU+GPU concurrent makespan)
;;;;        accounting for VRAM headroom, upload/readback transfer cost, domain busy
;;;;        temperature (cold vs hot CPU/GPU), and wide-system stall penalties.
;;;;      - Automatically conjures a :dynamic dispatch path whenever workload size,
;;;;        domain temperature, or VRAM headroom cannot be gauged ahead of time.
;;;;   2. Data-Oriented zero-allocation static-subset runtime (SP-RT-*), lowered directly
;;;;      to native C99 by ctil:
;;;;      - SP-RT-CHOOSE evaluates All-CPU / All-GPU / Pair-Split in O(1) integer math
;;;;        over a runtime-probed PP-RT-TABLE + live CPU/GPU busy permille + VRAM free.
;;;;      - SP-RT-SYNC-TABLE tracks monotonic syncpoints across queues to elide redundant
;;;;        waits and record avoided stalls at run time.

(in-package :core)

;;; ============================================================================
;;; Part 1: Static-subset constants & Data-Oriented runtime structures (ctil C99)
;;; ============================================================================

(defconstant +sp-pick-none+  0 "No legal domain available.")
(defconstant +sp-pick-cpu+   1 "Run entire workload on primary/CPU domain.")
(defconstant +sp-pick-gpu+   2 "Run entire workload on accelerator/GPU domain.")
(defconstant +sp-pick-split+ 3 "Pair-split workload concurrently across both domains.")

(defconstant +sp-max-syncs+  64 "Maximum tracked monotonic syncpoint IDs (0..63).")
(defconstant +sp-max-queues+ 8  "Maximum tracked logical command queues (0..7).")
(defconstant +sp-max-qsync+  512 "+sp-max-queues+ * +sp-max-syncs+ flattened table size.")
(defconstant +sp-inf+        #xFFFFFFFFFFFFFFFF "Saturating infinite cost sentinel.")

(defstruct (sp-rt-decision (:constructor make-sp-rt-decision))
  "Zero-allocation output of SP-RT-CHOOSE."
  (mode       0 :type u32)   ; +sp-pick-none+/cpu/gpu/split
  (dom-a      0 :type u32)   ; chosen domain (or CPU side when split)
  (dom-b      0 :type u32)   ; GPU side when split (0 otherwise)
  (items-a    0 :type u64)   ; items assigned to dom-a
  (items-b    0 :type u64)   ; items assigned to dom-b
  (cost       0 :type u64)   ; estimated total cost / makespan
  (cost-a     0 :type u64)   ; standalone all-dom-a cost
  (cost-b     0 :type u64))  ; standalone all-dom-b cost

(defstruct (sp-rt-sync-table (:constructor make-sp-rt-sync-table))
  "Zero-allocation monotonic syncpoint tracker across up to 8 queues and 64 sync IDs.
   IN-ORDER-MASK bit q = 1 iff queue q's own submission order establishes a memory/execution
   dependency (0 by default: unordered queues require an explicit wait between signal and read)."
  (sig-val    (make-array 64  :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (sig-queue  (make-array 64  :element-type '(unsigned-byte 32) :initial-element 255)
   :type (simple-array (unsigned-byte 32) (64)))
  (sat-val    (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (in-order-mask 0 :type u32)
  (signals    0 :type u32)
  (waits      0 :type u32)
  (elided     0 :type u32)
  (coalesced  0 :type u32))

(defun sp-rt-sync-set-queue-order (st queue in-order-p)
  "Declare whether QUEUE's submission order is a dependency (IN-ORDER-P /= 0) on ST."
  (declare (type sp-rt-sync-table st) (type u32 queue in-order-p))
  (when (< queue +sp-max-queues+)
    (let ((bit (ash 1 queue))
          (cur (sp-rt-sync-table-in-order-mask st)))
      (declare (type u32 bit cur))
      (setf (sp-rt-sync-table-in-order-mask st)
            (if (/= in-order-p 0)
                (logior cur bit)
                (logand cur (logxor #xFFFFFFFF bit))))))
  nil)

(defun sp-rt-sync-reset (st)
  "Reset all syncpoint watermarks and counters."
  (declare (type sp-rt-sync-table st))
  (let ((sv (sp-rt-sync-table-sig-val st))
        (sq (sp-rt-sync-table-sig-queue st))
        (sat (sp-rt-sync-table-sat-val st)))
    (dotimes (i +sp-max-syncs+)
      (setf (aref sv i) 0
            (aref sq i) 255))
    (dotimes (i +sp-max-qsync+)
      (setf (aref sat i) 0))
    (setf (sp-rt-sync-table-signals st) 0
          (sp-rt-sync-table-waits st) 0
          (sp-rt-sync-table-elided st) 0
          (sp-rt-sync-table-coalesced st) 0))
  nil)

(defun sp-rt-sync-signal (st queue sid val)
  "Record monotonic signal (SID -> VAL) on QUEUE. Returns 1 if signal must be emitted, 0 if redundant."
  (declare (type sp-rt-sync-table st) (type u32 queue sid) (type u64 val))
  (when (or (>= sid +sp-max-syncs+) (>= queue +sp-max-queues+))
    (return-from sp-rt-sync-signal 1))
  (let* ((sv (sp-rt-sync-table-sig-val st))
         (sq (sp-rt-sync-table-sig-queue st))
         (sat (sp-rt-sync-table-sat-val st))
         (cur (aref sv sid))
         (cur-q (aref sq sid)))
    (declare (type u64 cur) (type u32 cur-q))
    ;; Same queue signaling a non-increasing value is redundant
    (when (and (= cur-q queue) (<= val cur) (> cur 0))
      (setf (sp-rt-sync-table-coalesced st) (+ (sp-rt-sync-table-coalesced st) 1))
      (return-from sp-rt-sync-signal 0))
    (when (> val cur)
      (setf (aref sv sid) val
            (aref sq sid) queue))
    ;; Only a queue whose submission order is a dependency satisfies its own signal watermark
    (when (/= (logand (sp-rt-sync-table-in-order-mask st) (ash 1 queue)) 0)
      (let ((qidx (+ (* queue +sp-max-syncs+) sid)))
        (declare (type u32 qidx))
        (when (> val (aref sat qidx))
          (setf (aref sat qidx) val))))
    (setf (sp-rt-sync-table-signals st) (+ (sp-rt-sync-table-signals st) 1))
    1))

(defun sp-rt-sync-wait-needed-p (st queue sid val)
  "Check if QUEUE must stall for (SID >= VAL). Returns 0 when dominated/same-queue (stall elided), 1 otherwise."
  (declare (type sp-rt-sync-table st) (type u32 queue sid) (type u64 val))
  (when (= val 0)
    (setf (sp-rt-sync-table-elided st) (+ (sp-rt-sync-table-elided st) 1))
    (return-from sp-rt-sync-wait-needed-p 0))
  (when (or (>= sid +sp-max-syncs+) (>= queue +sp-max-queues+))
    (setf (sp-rt-sync-table-waits st) (+ (sp-rt-sync-table-waits st) 1))
    (return-from sp-rt-sync-wait-needed-p 1))
  (let* ((sat (sp-rt-sync-table-sat-val st))
         (qidx (+ (* queue +sp-max-syncs+) sid))
         (have (aref sat qidx)))
    (declare (type u32 qidx) (type u64 have))
    (when (>= have val)
      (setf (sp-rt-sync-table-elided st) (+ (sp-rt-sync-table-elided st) 1))
      (return-from sp-rt-sync-wait-needed-p 0))
    (setf (aref sat qidx) val
          (sp-rt-sync-table-waits st) (+ (sp-rt-sync-table-waits st) 1))
    1))

(defun sp-rt-hot-scale-cost (base-cost busy-pm wide-stall-ns)
  "Scale execution cost by domain temperature (BUSY-PM in 0..1000).
   At 0% busy (cold): 1.0x base cost. As busy approaches 1000 (hot/saturated), adds queuing
   contention up to 4x plus a wide-system stall penalty above 750 permille."
  (declare (type u64 base-cost busy-pm wide-stall-ns))
  (let* ((bp (if (> busy-pm 1000) 1000 busy-pm))
         ;; Quadratic pressure: scale_pm = 1000 + (bp*bp)/333 (1000 at 0%, 1750 at 50%, 4003 at 100%)
         (sq (floor (* bp bp) 333))
         (scale-pm (+ 1000 sq))
         (scaled (floor (pp-rt-sat-mul base-cost scale-pm) 1000))
         (stall (if (> bp 750)
                    (floor (pp-rt-sat-mul wide-stall-ns (- bp 750)) 250)
                    0)))
    (declare (type u64 bp sq scale-pm scaled stall))
    (pp-rt-sat-add scaled stall)))

(defun sp-rt-domain-branch-cost (tbl dom op-kind items bytes src-mem dst-mem busy-pm wide-stall-ns)
  "Total cost of running ITEMS (consuming BYTES) on DOM with live BUSY-PM and WIDE-STALL-NS."
  (declare (type pp-rt-table tbl) (type u32 dom op-kind src-mem dst-mem)
           (type u64 items bytes busy-pm wide-stall-ns))
  (let* ((dmem (aref (pprt-dom-mem tbl) dom))
         (exec (pp-rt-exec-cost tbl dom op-kind items))
         (hot-exec (sp-rt-hot-scale-cost exec busy-pm wide-stall-ns))
         (x-in (pp-rt-xfer-cost tbl src-mem dmem bytes))
         (x-out (pp-rt-xfer-cost tbl dmem dst-mem bytes)))
    (declare (type u32 dmem) (type u64 exec hot-exec x-in x-out))
    (pp-rt-sat-add hot-exec (pp-rt-sat-add x-in x-out))))

(defun sp-rt-domain-legal-p (tbl dom op-kind bytes vram-bytes vram-free check-vram)
  "Check whether DOM is available, supports OP-KIND, satisfies min-bytes/cap, and fits VRAM-FREE."
  (declare (type pp-rt-table tbl) (type u32 dom op-kind check-vram)
           (type u64 bytes vram-bytes vram-free))
  (let ((nd (pprt-ndomains tbl)))
    (declare (type u32 nd))
    (when (>= dom nd) (return-from sp-rt-domain-legal-p 0))
    (when (= (logand (pprt-dom-avail tbl) (ash 1 dom)) 0)
      (return-from sp-rt-domain-legal-p 0))
    (when (= (logand (aref (pprt-dom-op-mask tbl) dom) (ash 1 (logand op-kind 31))) 0)
      (return-from sp-rt-domain-legal-p 0))
    (let ((cap (aref (pprt-dom-cap tbl) dom))
          (minb (aref (pprt-dom-min-bytes tbl) dom)))
      (declare (type u64 cap minb))
      (when (and (> cap 0) (> bytes cap))
        (return-from sp-rt-domain-legal-p 0))
      (when (and (> minb 0) (> bytes 0) (< bytes minb))
        (return-from sp-rt-domain-legal-p 0))
      (when (and (= check-vram 1) (> vram-bytes vram-free))
        (return-from sp-rt-domain-legal-p 0))
      1)))

(defun sp-rt-choose (tbl op-kind items bytes vram-bytes src-mem dst-mem
                     cpu-dom gpu-dom cpu-busy-pm gpu-busy-pm vram-free
                     wide-stall-ns splittable split-overhead out-dec)
  "O(1) Data-Oriented runtime dispatcher choosing between All-CPU, All-GPU, and Pair-Split
   multiplexing based on PP-RT-TABLE costs, live domain busy permille, VRAM headroom, and
   wide-system stall penalties. Populates OUT-DEC and returns chosen mode (+sp-pick-*)."
  (declare (type pp-rt-table tbl)
           (type u32 op-kind src-mem dst-mem cpu-dom gpu-dom splittable)
           (type u64 items bytes vram-bytes cpu-busy-pm gpu-busy-pm vram-free
                 wide-stall-ns split-overhead)
           (type sp-rt-decision out-dec))
  (let* ((cpu-ok (sp-rt-domain-legal-p tbl cpu-dom op-kind bytes 0 0 0))
         (gpu-ok (sp-rt-domain-legal-p tbl gpu-dom op-kind bytes vram-bytes vram-free 1))
         (best-mode +sp-pick-none+)
         (best-cost +sp-inf+)
         (best-a 0)
         (best-b 0)
         (cost-cpu +sp-inf+)
         (cost-gpu +sp-inf+))
    (declare (type u32 cpu-ok gpu-ok best-mode)
             (type u64 best-a best-b best-cost cost-cpu cost-gpu))
    (when (= cpu-ok 1)
      (setq cost-cpu (sp-rt-domain-branch-cost tbl cpu-dom op-kind items bytes
                                               src-mem dst-mem cpu-busy-pm wide-stall-ns))
      (when (< cost-cpu best-cost)
        (setq best-mode +sp-pick-cpu+ best-cost cost-cpu best-a items best-b 0)))
    (when (= gpu-ok 1)
      (setq cost-gpu (sp-rt-domain-branch-cost tbl gpu-dom op-kind items bytes
                                               src-mem dst-mem gpu-busy-pm wide-stall-ns))
      (when (< cost-gpu best-cost)
        (setq best-mode +sp-pick-gpu+ best-cost cost-gpu best-a 0 best-b items)))
    ;; Pair-split multiplexing: evaluate optimal k items on CPU, (items - k) items on GPU.
    ;; Also handles partial VRAM pressure where full batch exceeds vram-free but a slice fits!
    (when (and (= splittable 1) (> items 1) (= cpu-ok 1)
               (= (sp-rt-domain-legal-p tbl gpu-dom op-kind 0 0 0 0) 1))
      (let* ((max-gpu-items (cond ((= vram-bytes 0) (1- items))
                                  ((>= vram-free vram-bytes) (1- items))
                                  (t (let ((cap-n (floor (pp-rt-sat-mul items vram-free) vram-bytes)))
                                       (declare (type u64 cap-n))
                                       (if (>= cap-n items) (1- items) cap-n))))))
        (declare (type u64 max-gpu-items))
        (when (>= max-gpu-items 1)
          ;; Sample 7 split ratios (1/8 .. 7/8 of max-gpu-items) plus exact VRAM cap boundary: O(1) bounded!
          (dotimes (s 8)
            (let* ((g-items (if (= s 7)
                                max-gpu-items
                                (floor (* (1+ s) max-gpu-items) 8)))
                   (g-n (cond
                          ((< g-items 1) 1)
                          ((> g-items max-gpu-items) max-gpu-items)
                          (t g-items)))
                   (c-n (- items g-n))
                   (c-bytes (floor (pp-rt-sat-mul bytes c-n) items))
                   (g-bytes (- bytes c-bytes))
                   (g-vram (floor (pp-rt-sat-mul vram-bytes g-n) items)))
              (declare (type u64 g-items g-n c-n c-bytes g-bytes g-vram))
              (when (and (>= c-n 1) (>= g-n 1)
                         (= (sp-rt-domain-legal-p tbl gpu-dom op-kind g-bytes g-vram vram-free 1) 1))
                (let* ((ca (sp-rt-domain-branch-cost tbl cpu-dom op-kind c-n c-bytes
                                                     src-mem dst-mem cpu-busy-pm wide-stall-ns))
                       (cb (sp-rt-domain-branch-cost tbl gpu-dom op-kind g-n g-bytes
                                                     src-mem dst-mem gpu-busy-pm wide-stall-ns))
                       (makespan (pp-rt-sat-add split-overhead (if (> ca cb) ca cb))))
                  (declare (type u64 ca cb makespan))
                  (when (< makespan best-cost)
                    (setq best-mode +sp-pick-split+
                          best-cost makespan
                          best-a c-n
                          best-b g-n)))))))))
    (setf (sp-rt-decision-mode out-dec) best-mode
          (sp-rt-decision-dom-a out-dec) (if (= best-mode +sp-pick-gpu+) gpu-dom cpu-dom)
          (sp-rt-decision-dom-b out-dec) (if (= best-mode +sp-pick-split+) gpu-dom 0)
          (sp-rt-decision-items-a out-dec) (if (= best-mode +sp-pick-gpu+) best-b best-a)
          (sp-rt-decision-items-b out-dec) (if (= best-mode +sp-pick-split+) best-b 0)
          (sp-rt-decision-cost out-dec) best-cost
          (sp-rt-decision-cost-a out-dec) cost-cpu
          (sp-rt-decision-cost-b out-dec) cost-gpu)
    best-mode))

;;; ============================================================================
;;; Part 2: Ahead-of-Time Command-Stream, Syncpoint & Stall-Prevention Resolver
;;; ============================================================================

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun sp-sync-op-p (op)
    (member (getf op :op) '(:sync-signal :sync-wait)))

  (defun sp-sets-overlap-p (a b)
    "True when lists A and B share any EQUAL element, in O(|A| + |B|)."
    (cond ((or (null a) (null b)) nil)
          ((and (null (nthcdr 8 a)) (null (nthcdr 8 b)))
           (some (lambda (x) (member x b :test #'equal)) a))
          (t (let ((h (make-hash-table :test 'equal)))
               (dolist (x a) (setf (gethash x h) t))
               (some (lambda (y) (gethash y h)) b)))))

  (defun sp-op-conflicts-p (a b)
    "True when stream ops A and B have a RAW, WAR, or WAW resource conflict or share a queue/syncpoint."
    (let ((ra (getf a :reads)) (wa (getf a :writes))
          (rb (getf b :reads)) (wb (getf b :writes)))
      (or (sp-sets-overlap-p wa rb)
          (sp-sets-overlap-p ra wb)
          (sp-sets-overlap-p wa wb)
          (and (getf a :sync-id) (getf b :sync-id)
               (eql (getf a :sync-id) (getf b :sync-id)))
          (eq (getf a :stall-scope) :wide-system)
          (eq (getf b :stall-scope) :wide-system))))

  (defun sp-queue-in-order-p (queue profile)
    "True when PROFILE's :queues description declares QUEUE as :in-order (submission order is a dependency)."
    (let ((entry (assoc queue (getf profile :queues) :test #'eql)))
      (and entry (getf (cdr entry) :in-order) t)))

  (defun sp-elide-syncs (ops &optional profile)
    "Pass 1: Elide redundant syncpoint waits (same-queue only when QUEUE declares :in-order in
     PROFILE's :queues description, or already satisfied by an earlier wait on that queue) and
     coalesce back-to-back superseded signals on the same (queue, sync-id).
     Returns (values kept-ops elided-ids coalesced-ids)."
    (let ((sig-val (make-hash-table :test #'equal))
          (sig-q   (make-hash-table :test #'equal))
          (sat-val (make-hash-table :test #'equal))
          (kept nil)
          (elided nil)
          (coalesced nil))
      ;; First coalesce superseded signals when no intervening wait observes the earlier value
      (let* ((vec (coerce ops 'vector))
             (n (length vec))
             (drop (make-array n :initial-element nil)))
        (dotimes (i n)
          (let ((op (aref vec i)))
            (when (eq (getf op :op) :sync-signal)
              (let ((sid (getf op :sync-id))
                    (val (or (getf op :sync-value) 0))
                    (q   (or (getf op :queue) 0))
                    (observed nil))
                (loop for j from (1+ i) below n
                      for nxt = (aref vec j)
                      do (cond
                           ((and (eq (getf nxt :op) :sync-wait)
                                 (eql (getf nxt :sync-id) sid))
                            (setq observed t)
                            (return))
                           ((and (eq (getf nxt :op) :sync-signal)
                                 (eql (getf nxt :sync-id) sid)
                                 (eql (or (getf nxt :queue) 0) q)
                                 (>= (or (getf nxt :sync-value) 0) val)
                                 (not observed))
                            (setf (aref drop i) t)
                            (push (getf op :id) coalesced)
                            (return))))))))
        ;; Next pass: elide dominated/same-queue waits
        (dotimes (i n)
          (unless (aref drop i)
            (let* ((op (aref vec i))
                   (kind (getf op :op))
                   (q (or (getf op :queue) 0))
                   (sid (getf op :sync-id))
                   (val (or (getf op :sync-value) 0)))
              (case kind
                (:sync-signal
                  (when (> val (gethash sid sig-val 0))
                    (setf (gethash sid sig-val) val
                          (gethash sid sig-q) q))
                  (when (sp-queue-in-order-p q profile)
                    (let ((qk (cons q sid)))
                      (when (> val (gethash qk sat-val 0))
                        (setf (gethash qk sat-val) val))))
                  (push op kept))
                (:sync-wait
                  (let* ((qk (cons q sid))
                         (have (gethash qk sat-val 0)))
                    (if (or (= val 0) (>= have val))
                        (push (getf op :id) elided)
                        (progn
                          (setf (gethash qk sat-val) val)
                          (push op kept)))))
                (t (push op kept)))))))
      (values (nreverse kept) (nreverse elided) (nreverse coalesced))))

  (defun sp-sync-guarded-resources (ops)
    "Compute hash-table mapping sync-id -> list of resources written on producer queues before
     signaling that sync-id. Any consumer reading those resources must not hoist past a wait
     on that sync-id."
    (let ((q-writes (make-hash-table :test #'equal))
          (s-guard  (make-hash-table :test #'equal)))
      (dolist (op ops s-guard)
        (let ((q (or (getf op :queue) 0))
              (k (getf op :op)))
          (case k
            (:sync-signal
              (let ((sid (getf op :sync-id)))
                (dolist (r (gethash q q-writes))
                  (pushnew r (gethash sid s-guard) :test #'equal))))
            (:sync-wait
              (let ((sid (getf op :sync-id)))
                (dolist (r (getf op :reads))
                  (pushnew r (gethash sid s-guard) :test #'equal))
                (dolist (r (getf op :writes))
                  (pushnew r (gethash sid s-guard) :test #'equal))))
            (t
              (dolist (r (getf op :writes))
                (pushnew r (gethash q q-writes) :test #'equal))))))))

  (defun sp-wait-blocks-op-p (wait-op cand s-guard)
    "True when CAND reads or writes a resource guarded by WAIT-OP's sync-id."
    (let* ((sid (getf wait-op :sync-id))
           (guarded (and sid (gethash sid s-guard)))
           (cr (getf cand :reads))
           (cw (getf cand :writes)))
      (and guarded
           (or (sp-sets-overlap-p guarded cr)
               (sp-sets-overlap-p guarded cw)))))

  (defun sp-hoist-bubbles (ops)
    "Pass 2: Stall-prevention bubble hoisting. For each cross-queue :sync-wait, pull subsequent
     independent non-sync work ahead of the wait so the consumer queue executes useful work
     while the producer reaches the syncpoint. Respects all RAW/WAR/WAW hazards and all
     resources guarded by the syncpoint's producer signals.
     Returns (values reordered-ops hoisted-ids)."
    (let ((s-guard (sp-sync-guarded-resources ops))
          (seq (copy-list ops))
          (hoisted nil)
          (changed t))
      (loop while changed do
        (setq changed nil)
        (let ((vec (coerce seq 'vector))
              (n (length seq)))
          (block scan
            (dotimes (i n)
              (let ((wop (aref vec i)))
                (when (eq (getf wop :op) :sync-wait)
                  (loop for j from (1+ i) below n
                        for cand = (aref vec j)
                        do (when (and (not (sp-sync-op-p cand))
                                      (not (eq (getf cand :stall-scope) :wide-system))
                                      (not (member (getf cand :id) hoisted :test #'equal))
                                      (not (sp-wait-blocks-op-p wop cand s-guard))
                                      ;; Candidate must not conflict with wait or any op in [i..j-1]
                                      (loop for k from i below j
                                            for mid = (aref vec k)
                                            never (or (sp-op-conflicts-p mid cand)
                                                      (and (eq (getf mid :op) :sync-wait)
                                                           (sp-wait-blocks-op-p mid cand s-guard))
                                                      ;; Do not jump past an earlier non-wait op on the same queue
                                                      (and (eql (or (getf mid :queue) 0)
                                                                (or (getf cand :queue) 0))
                                                           (not (eq (getf mid :op) :sync-wait))))))
                             ;; Move cand from j to position i (immediately before wop)
                             (let ((new-list nil))
                               (dotimes (m n)
                                 (cond ((= m i) (push cand new-list) (push (aref vec m) new-list))
                                       ((= m j) nil)
                                       (t (push (aref vec m) new-list))))
                               (setq seq (nreverse new-list)
                                     changed t)
                               (push (getf cand :id) hoisted)
                               (return-from scan))))))))))
      (values seq (nreverse hoisted))))

  (defun sp-dynamic-param-p (x)
    (member x '(:unknown :dynamic nil)))

  (defun sp-aot-hot-scale (base busy-pm wide-stall-ns)
    (let* ((bp (min 1000 (max 0 busy-pm)))
           (scale-pm (+ 1000 (floor (* bp bp) 333)))
           (scaled (floor (* base scale-pm) 1000))
           (stall (if (> bp 750) (floor (* wide-stall-ns (- bp 750)) 250) 0)))
      (+ scaled stall)))

  (defun sp-aot-domain-cost (host-name dom op-kind items bytes src-mem dst-mem busy-pm wide-stall-ns)
    (let* ((dmem (passplan-engine-memory host-name dom))
           (exec (passplan-op-engine-cost host-name dom op-kind items))
           (xin (nth-value 0 (passplan-transfer-cost host-name src-mem dmem bytes)))
           (xout (nth-value 0 (passplan-transfer-cost host-name dmem dst-mem bytes))))
      (when (and dmem exec xin xout)
        (+ (sp-aot-hot-scale exec busy-pm wide-stall-ns) xin xout))))

  (defun sp-aot-domain-supports-p (host-name dom op-kind bytes vram-bytes vram-free check-vram)
    (let ((eng (assoc dom (getf (passplan-host host-name) :engines))))
      (and eng
           (passplan-domain-available-p host-name dom)
           (member op-kind (getf (cdr eng) :ops))
           (let ((cap (getf (cdr eng) :local-capacity))
                 (minb (or (getf (cdr eng) :min-bytes) 0)))
             (and (or (null cap) (= cap 0) (<= bytes cap))
                  (or (= minb 0) (= bytes 0) (>= bytes minb))
                  (or (not check-vram) (<= vram-bytes vram-free)))))))

  (defun sp-resolve-op (op host-name profile vram-rem)
    "Resolve placement of a single stream op into :static (:cpu/:gpu/:split) or conjured :dynamic."
    (let* ((kind (getf op :op))
           (items (getf op :items))
           (bytes (or (getf op :bytes) 0))
           (vram-req (or (getf op :vram-bytes) 0))
           (src-mem (or (getf op :src-mem) :host))
           (dst-mem (or (getf op :dst-mem) src-mem))
           (cpu-dom (or (getf profile :cpu-domain) :cpu))
           (gpu-dom (or (getf profile :gpu-domain) :gpu))
           (cpu-busy (getf profile :cpu-busy-permille))
           (gpu-busy (getf profile :gpu-busy-permille))
           (wide-stall (or (getf profile :wide-stall-ns) 0))
           (split-oh (or (getf profile :split-overhead-ns) 1200))
           (splittable (getf op :splittable)))
      (when (sp-sync-op-p op)
        (return-from sp-resolve-op
          (values (list :id (getf op :id) :op kind :dispatch :static :mode :sync
                        :queue (or (getf op :queue) 0)
                        :sync-id (getf op :sync-id) :sync-value (getf op :sync-value))
                  vram-rem)))
      ;; Conjure dynamic dispatch when size, busyness, or VRAM headroom cannot be gauged statically
      (when (or (sp-dynamic-param-p items)
                (member (getf op :bytes) '(:unknown :dynamic))
                (member cpu-busy '(:unknown :dynamic))
                (member gpu-busy '(:unknown :dynamic))
                (member vram-rem '(:unknown :dynamic)))
        (return-from sp-resolve-op
          (values (list :id (getf op :id) :op kind :dispatch :dynamic :mode :runtime
                        :cpu-domain cpu-dom :gpu-domain gpu-dom
                        :splittable (and splittable t)
                        :src-mem src-mem :dst-mem dst-mem
                        :rt-fn 'sp-rt-choose
                        :reason (cond ((sp-dynamic-param-p items) :unknown-items)
                                      ((member (getf op :bytes) '(:unknown :dynamic)) :unknown-bytes)
                                      ((member vram-rem '(:unknown :dynamic)) :dynamic-vram)
                                      (t :dynamic-load)))
                  vram-rem)))
      (let* ((cb (or cpu-busy 0))
             (gb (or gpu-busy 0))
             (stride-b (getf op :stride-bytes))
             (cpu-model (or (getf profile :cpu-model) *cost-cpu*))
             (dram-alias (and (integerp stride-b) (> stride-b 0)
                              (fboundp 'uarch-dram-channel-aliasing)
                              (uarch-dram-channel-aliasing cpu-model stride-b
                                                           :count (max 1 (min 64 (or items 8))))))
             (cpu-ok (sp-aot-domain-supports-p host-name cpu-dom kind bytes 0 0 nil))
             (gpu-ok (sp-aot-domain-supports-p host-name gpu-dom kind bytes vram-req vram-rem t))
             (c-cpu-raw (and cpu-ok (sp-aot-domain-cost host-name cpu-dom kind items bytes src-mem dst-mem cb wide-stall)))
             (c-cpu (if (and c-cpu-raw dram-alias (getf dram-alias :aliased-p))
                        (let* ((bw-pm (getf dram-alias :bw-scale-pm 1000))
                               (pen-cyc (getf dram-alias :penalty-cyc 0))
                               (ghz10 (getf (uarch-dram-params cpu-model) :cpu-ghz-tenths 35))
                               (pen-ns (ceiling (* pen-cyc 10) (max 1 ghz10))))
                          (+ (ceiling (* c-cpu-raw bw-pm) 1000) pen-ns))
                        c-cpu-raw))
             (c-gpu (and gpu-ok (sp-aot-domain-cost host-name gpu-dom kind items bytes src-mem dst-mem gb wide-stall)))
             (best-mode nil)
             (best-cost nil)
             (best-cpu-items 0)
             (best-gpu-items 0)
             (used-vram 0))
        (when c-cpu
          (setq best-mode :cpu best-cost c-cpu best-cpu-items items best-gpu-items 0 used-vram 0))
        (when (and c-gpu (or (null best-cost) (< c-gpu best-cost)))
          (setq best-mode :gpu best-cost c-gpu best-cpu-items 0 best-gpu-items items used-vram vram-req))
        ;; Pair-split multiplexing (including partial-VRAM spill when full batch exceeds vram-rem)
        (when (and splittable (> items 1) cpu-ok
                   (sp-aot-domain-supports-p host-name gpu-dom kind 0 0 0 nil))
          (let ((max-g (cond ((= vram-req 0) (1- items))
                             ((>= vram-rem vram-req) (1- items))
                             (t (min (1- items) (floor (* items vram-rem) vram-req))))))
            (when (>= max-g 1)
              (dotimes (s 8)
                (let* ((g-n (max 1 (min max-g (if (= s 7) max-g (floor (* (1+ s) max-g) 8)))))
                       (c-n (- items g-n))
                       (c-b (floor (* bytes c-n) items))
                       (g-b (- bytes c-b))
                       (g-v (floor (* vram-req g-n) items)))
                  (when (and (>= c-n 1) (>= g-n 1)
                             (sp-aot-domain-supports-p host-name gpu-dom kind g-b g-v vram-rem t))
                    (let* ((ca (sp-aot-domain-cost host-name cpu-dom kind c-n c-b src-mem dst-mem cb wide-stall))
                           (cb2 (sp-aot-domain-cost host-name gpu-dom kind g-n g-b src-mem dst-mem gb wide-stall))
                           (ms (and ca cb2 (+ split-oh (max ca cb2)))))
                      (when (and ms (or (null best-cost) (< ms best-cost)))
                        (setq best-mode :split best-cost ms
                              best-cpu-items c-n best-gpu-items g-n used-vram g-v)))))))))
        (values (append (list :id (getf op :id) :op kind :dispatch :static :mode best-mode
                              :cpu-domain cpu-dom :gpu-domain gpu-dom
                              :cpu-items best-cpu-items :gpu-items best-gpu-items
                              :cost best-cost :cost-cpu c-cpu :cost-gpu c-gpu
                              :vram-used used-vram)
                        (when dram-alias
                          (list :dram-aliasing dram-alias
                                :pad-bytes (getf dram-alias :pad-bytes)
                                :padded-stride (getf dram-alias :padded-stride))))
                (if (integerp vram-rem) (max 0 (- vram-rem used-vram)) vram-rem)))))

  (defun streamplan-resolve (host-name ops profile)
    "Ahead-of-time command-stream, syncpoint, stall-prevention & CPU/GPU multiplexing resolver.
     HOST-NAME is a registered DEFINE-PASS-HOST key; OPS is a list of stream-op plists;
     PROFILE sets :cpu-domain, :gpu-domain, :cpu-busy-permille, :gpu-busy-permille,
     :vram-free-bytes, :wide-stall-ns, and :split-overhead-ns.
     Returns a verified plan plist with :order, :placements, :elided-syncs, :coalesced-syncs,
     :hoisted-ops, :dynamic-ops, and :vram-remaining."
    (passplan-host host-name)
    (multiple-value-bind (kept elided coalesced) (sp-elide-syncs ops profile)
      (multiple-value-bind (ordered hoisted) (sp-hoist-bubbles kept)
        (let ((vram-rem (getf profile :vram-free-bytes))
              (placements nil)
              (dynamic-ids nil))
          (when (null vram-rem) (setq vram-rem 0))
          (dolist (op ordered)
            (multiple-value-bind (p next-vram) (sp-resolve-op op host-name profile vram-rem)
              (setq vram-rem next-vram)
              (when (eq (getf p :dispatch) :dynamic)
                (push (getf p :id) dynamic-ids))
              (push p placements)))
          (list :order ordered
                :placements (nreverse placements)
                :elided-syncs elided
                :coalesced-syncs coalesced
                :hoisted-ops hoisted
                :dynamic-ops (nreverse dynamic-ids)
                :vram-remaining vram-rem)))))

  (defun streamplan-verify (original-ops plan profile)
    "Independently verify PLAN against ORIGINAL-OPS and PROFILE.
     Checks: (1) all non-sync ops preserved once, (2) all RAW/WAR/WAW hazards & sync-guarded
     wait fences respected, (3) every live cross-queue :sync-wait has a dominating producer
     :sync-signal, (4) split item sums match original :items, (5) total static VRAM used does
     not exceed :vram-free-bytes, and (6) dynamic inputs always yield :dynamic dispatch.
     Returns (:ok) on success or (:error reason-string) on any violation."
    (let* ((ordered (getf plan :order))
           (placements (getf plan :placements))
           (orig-pos (make-hash-table :test #'equal))
           (new-pos  (make-hash-table :test #'equal))
           (orig-by-id (make-hash-table :test #'equal))
           (vram-cap (getf profile :vram-free-bytes))
           (vram-sum 0))
      (loop for op in original-ops for i from 0
            do (setf (gethash (getf op :id) orig-pos) i
                     (gethash (getf op :id) orig-by-id) op))
      (loop for op in ordered for i from 0
            do (when (gethash (getf op :id) new-pos)
                 (return-from streamplan-verify
                   (list :error (format nil "duplicate op ~S in resolved order" (getf op :id)))))
               (setf (gethash (getf op :id) new-pos) i))
      ;; 1. All non-sync ops preserved
      (dolist (op original-ops)
        (unless (sp-sync-op-p op)
          (unless (gethash (getf op :id) new-pos)
            (return-from streamplan-verify
              (list :error (format nil "non-sync op ~S was dropped" (getf op :id)))))))
      ;; 2. All RAW/WAR/WAW hazards & sync-guarded wait fences preserved between retained ops
      (let* ((s-guard (sp-sync-guarded-resources original-ops))
             (vec (coerce original-ops 'vector))
             (n (length vec)))
        (dotimes (i n)
          (let* ((a (aref vec i)) (pa (gethash (getf a :id) new-pos)))
            (when pa
              (loop for j from (1+ i) below n
                    for b = (aref vec j)
                    for pb = (gethash (getf b :id) new-pos)
                    when (and pb
                              (> pa pb)
                              (or (sp-op-conflicts-p a b)
                                  (and (eq (getf a :op) :sync-wait)
                                       (sp-wait-blocks-op-p a b s-guard))))
                    do (return-from streamplan-verify
                         (list :error (format nil "hazard violation: ~S moved after ~S"
                                              (getf a :id) (getf b :id)))))))))
      ;; 3. Syncpoint causality on resolved order & same-queue dependency preservation
      (let ((sig (make-hash-table :test #'equal)))
        (dolist (op ordered)
          (let ((k (getf op :op)) (sid (getf op :sync-id)) (val (or (getf op :sync-value) 0)))
            (case k
              (:sync-signal (when (> val (gethash sid sig 0)) (setf (gethash sid sig) val)))
              (:sync-wait
                (when (< (gethash sid sig 0) val)
                  (return-from streamplan-verify
                    (list :error (format nil "wait ~S for (~S >= ~D) not dominated by producer signal (~D)"
                                         (getf op :id) sid val (gethash sid sig 0))))))))))
      ;; 3b. Unordered queues must not drop a wait whose value was not satisfied by an earlier retained wait
      (let ((sat (make-hash-table :test #'equal)))
        (dolist (op original-ops)
          (let* ((k (getf op :op))
                 (id (getf op :id))
                 (q (or (getf op :queue) 0))
                 (sid (getf op :sync-id))
                 (val (or (getf op :sync-value) 0))
                 (qk (cons q sid)))
            (case k
              (:sync-signal
                (when (and (sp-queue-in-order-p q profile) (> val (gethash qk sat 0)))
                  (setf (gethash qk sat) val)))
              (:sync-wait
                (cond
                  ((gethash id new-pos)
                   (when (> val (gethash qk sat 0))
                     (setf (gethash qk sat) val)))
                  ((and (> val 0) (< (gethash qk sat 0) val))
                   (return-from streamplan-verify
                     (list :error (format nil "wait ~S on unordered queue ~S (~S >= ~D) illegally dropped (sat=~D)"
                                          id q sid val (gethash qk sat 0)))))))))))
      ;; 4-6. Placement, split conservation, VRAM budget, dynamic conjuring
      (dolist (p placements)
        (let* ((id (getf p :id))
               (orig (gethash id orig-by-id))
               (mode (getf p :mode))
               (disp (getf p :dispatch)))
          (unless (eq mode :sync)
            (let ((needs-dyn (or (sp-dynamic-param-p (getf orig :items))
                                 (member (getf orig :bytes) '(:unknown :dynamic))
                                 (member (getf profile :cpu-busy-permille) '(:unknown :dynamic))
                                 (member (getf profile :gpu-busy-permille) '(:unknown :dynamic))
                                 (member vram-cap '(:unknown :dynamic)))))
              (when (and needs-dyn (not (eq disp :dynamic)))
                (return-from streamplan-verify
                  (list :error (format nil "op ~S has dynamic/unknown cost inputs but was resolved :static" id)))))
            (when (eq disp :static)
              (when (null mode)
                (return-from streamplan-verify
                  (list :error (format nil "op ~S placed on no legal domain" id))))
              (when (eq mode :split)
                (let ((ci (getf p :cpu-items)) (gi (getf p :gpu-items)))
                  (unless (and (> ci 0) (> gi 0) (= (+ ci gi) (getf orig :items)))
                    (return-from streamplan-verify
                      (list :error (format nil "split op ~S does not conserve items (~D + ~D /= ~D)"
                                           id ci gi (getf orig :items)))))))
              (incf vram-sum (or (getf p :vram-used) 0))))))
      (when (and (integerp vram-cap) (> vram-sum vram-cap))
        (return-from streamplan-verify
          (list :error (format nil "total GPU VRAM used (~D) exceeds budget (~D)" vram-sum vram-cap))))
      (list :ok)))
)
