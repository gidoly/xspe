;;;; gputrack.lisp - unit & C99 lowering tests for src/core/gfx/gputrack.lisp (present_gputrack, lower_gputrack).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :gputrack)

;;; ---- test harness & backend hook overrides --------------------------------------------------------

(defconstant +sim-base+ #x10000000 "simulated guest aperture base")
(defconstant +sim-chunks+ 16 "16 x 4 KiB = 64 KiB simulated guest RAM for content hashing")
(defconstant +sim-words+ 16384 "16384 u32 words = 64 KiB")

(declaim (type (simple-array u32 (16384)) *sim-ram*)
         (type (simple-array u64 (32)) *wait-log*)
         (type (simple-array u64 (3)) *slot-pic-tag*)
         (type u32 *wait-log-n* *fail-checks*)
         (type gputrack *tr*)
         (type gputrack-budget *bud*))

(defvar *sim-ram* (make-array 16384 :element-type 'u32 :initial-element 0))
(defvar *wait-log* (make-array 32 :element-type 'u64 :initial-element 0))
(defvar *wait-log-n* 0)
(defvar *slot-pic-tag* (make-array 3 :element-type 'u64 :initial-element 0))
(defvar *fail-checks* 0)
(defvar *tr* (make-gputrack))
(defvar *bud* (make-gputrack-budget))

;; Override notinline backend hooks with deterministic test stubs
(defun gputrack-wait-fence (fence)
  (declare (type u64 fence))
  (when (< *wait-log-n* 32)
    (setf (aref *wait-log* *wait-log-n*) fence)
    (setq *wait-log-n* (+ *wait-log-n* 1)))
  1)

(defun gputrack-hash-chunk (addr bytes)
  (declare (type u64 addr bytes))
  (when (< addr +sim-base+)
    (return-from gputrack-hash-chunk 0))
  (let* ((rel (- addr +sim-base+))
         (word-off (wrap 32 (ash rel -2)))
         (nwords (wrap 32 (ash bytes -2))))
    (declare (type u64 rel) (type u32 word-off nwords))
    (if (<= (+ word-off nwords) +sim-words+)
        (gputrack-hash-u32 *sim-ram* word-off nwords)
        0)))

(defun gputrack-slot-hash-rgb (slot pic-off width height)
  (declare (type u32 slot pic-off width height))
  (let ((tag (if (< slot +gputrack-max-slots+) (aref *slot-pic-tag* slot) 0)))
    (declare (type u64 tag))
    ;; mix tag with slot's pic-off & dimensions so wrong slot/offset/size is caught immediately
    (logior (ash (logand tag #xFFFFFFFF) 32)
            (logand (logxor (wrap 64 pic-off) (ash (wrap 64 width) 12) (wrap 64 height)) #xFFFFFFFF))))

(defun reset-wait-log ()
  (dotimes (i 32) (setf (aref *wait-log* i) 0))
  (setq *wait-log-n* 0)
  nil)

(defun sim-fill-chunk (chunk pattern)
  (declare (type u32 chunk pattern))
  (let ((base (* chunk 1024)))
    (declare (type u32 base))
    (dotimes (i 1024)
      (setf (aref *sim-ram* (+ base i)) (wrap 32 (+ pattern i)))))
  nil)

(defun check-eq (label got want)
  (declare (type u64 got want))
  (if (= got want)
      (progn
        (host-write-string "ok ")
        (host-write-string label)
        (host-newline))
      (progn
        (setq *fail-checks* (+ *fail-checks* 1))
        (host-write-string "FAIL ")
        (host-write-string label)
        (host-write-string " got=") (host-write-udec got)
        (host-write-string " want=") (host-write-udec want)
        (host-newline)))
  nil)

;;; ---- 1. 4 KiB chunk dirty/valid transitions & static/dynamic split --------------------------------

(defun test-chunk-states-and-split ()
  (let ((tr *tr*))
    (gputrack-init tr +sim-base+ (* +sim-chunks+ +gputrack-chunk-bytes+) 2)
    (check-eq "init chunk-count" (gt-chunk-count tr) +sim-chunks+)
    (check-eq "init static-chunks" (gt-static-chunks tr) +sim-chunks+)
    (check-eq "init dynamic-chunks" (gt-dynamic-chunks tr) 0)
    (check-eq "out-of-bounds chunk-of" (gputrack-chunk-of tr #x100) #xFFFFFFFF)
    (check-eq "out-of-bounds write" (gputrack-mark-cpu-write tr #x100 64) 0)

    ;; Unaligned sub-chunk write into chunk 0, and cross-boundary write into chunks 0..1
    (check-eq "sub-chunk write count" (gputrack-mark-cpu-write tr (+ +sim-base+ #x80) 100) 1)
    (check-eq "chunk 0 dirty-cpu" (gputrack-chunk-dirty-cpu-p tr 0) 1)
    (check-eq "chunk 0 not valid" (gputrack-chunk-valid-p tr 0) 0)
    (check-eq "chunk 1 untouched" (gputrack-chunk-dirty-cpu-p tr 1) 0)
    (check-eq "cross-boundary write count" (gputrack-mark-cpu-write tr (+ +sim-base+ #xF00) 512) 2)
    (check-eq "chunk 1 now dirty-cpu" (gputrack-chunk-dirty-cpu-p tr 1) 1)

    ;; Streaming 8 writes to static chunk 2 in the SAME epoch -> write-count stays 1, pool stays static
    (dotimes (k 8)
      (gputrack-mark-cpu-write tr (+ +sim-base+ (* 2 4096) (* k 512)) 512))
    (check-eq "same-epoch streaming writes == 1" (gputrack-chunk-writes tr 2) 1)
    (check-eq "chunk 2 stays static" (gputrack-chunk-pool tr 2) +gt-pool-static+)

    ;; Upload chunks 0..2 with content hashes
    (sim-fill-chunk 0 #x1000)
    (sim-fill-chunk 1 #x2000)
    (sim-fill-chunk 2 #x3000)
    (check-eq "mark-uploaded 0..2" (gputrack-mark-uploaded tr +sim-base+ (* 3 4096) 1 1) 3)
    (check-eq "chunk 2 valid after upload" (gputrack-chunk-valid-p tr 2) 1)
    (check-eq "chunk 2 clean after upload" (gputrack-chunk-dirty-cpu-p tr 2) 0)
    (check-eq "chunk 2 fence == 1" (gputrack-chunk-fence tr 2) 1)

    ;; Mutate adjacent chunk 3 across 4 distinct epochs -> chunk 3 promotes to dynamic,
    ;; while adjacent static chunk 2 remains valid, clean, and in the static pool!
    (dotimes (e 4)
      (gputrack-next-epoch tr)
      (gputrack-mark-cpu-write tr (+ +sim-base+ (* 3 4096)) 256))
    (check-eq "chunk 3 promoted to dynamic" (gputrack-chunk-pool tr 3) +gt-pool-dynamic+)
    (check-eq "chunk 3 write-count == 4" (gputrack-chunk-writes tr 3) 4)
    (check-eq "promotions == 1" (gt-promotions tr) 1)
    (check-eq "adjacent static chunk 2 still valid" (gputrack-chunk-valid-p tr 2) 1)
    (check-eq "adjacent static chunk 2 still clean" (gputrack-chunk-dirty-cpu-p tr 2) 0)
    (check-eq "adjacent static chunk 2 still static" (gputrack-chunk-pool tr 2) +gt-pool-static+)
    (check-eq "pool count invariant" (+ (gt-static-chunks tr) (gt-dynamic-chunks tr)) +sim-chunks+)

    ;; Pinned static chunk 4 stays static even after 6 distinct epochs of writes
    (gputrack-pin-static tr (+ +sim-base+ (* 4 4096)) 4096)
    (dotimes (e 6)
      (gputrack-next-epoch tr)
      (gputrack-mark-cpu-write tr (+ +sim-base+ (* 4 4096)) 64))
    (check-eq "pinned chunk 4 stays static" (gputrack-chunk-pool tr 4) +gt-pool-static+)

    ;; GPU write -> valid + dirty-gpu; download -> valid + clean
    (gputrack-mark-gpu-write tr (+ +sim-base+ (* 5 4096)) 8192 7)
    (check-eq "gpu-write chunk 5 valid" (gputrack-chunk-valid-p tr 5) 1)
    (check-eq "gpu-write chunk 5 dirty-gpu" (gputrack-chunk-dirty-gpu-p tr 5) 1)
    (check-eq "gpu-write chunk 6 fence == 7" (gputrack-chunk-fence tr 6) 7)
    (gputrack-mark-downloaded tr (+ +sim-base+ (* 5 4096)) 8192 1)
    (check-eq "downloaded chunk 5 dirty-gpu == 0" (gputrack-chunk-dirty-gpu-p tr 5) 0)
    (check-eq "downloaded chunk 5 valid == 1" (gputrack-chunk-valid-p tr 5) 1)

    ;; Cool-down demotion after +gputrack-cool-epochs+ idle epochs
    (dotimes (e +gputrack-cool-epochs+)
      (gputrack-next-epoch tr))
    (check-eq "cool-chunks demotes idle chunk 3" (gputrack-cool-chunks tr) 1)
    (check-eq "chunk 3 cooled back to static" (gputrack-chunk-pool tr 3) +gt-pool-static+)
    (check-eq "demotions == 1" (gt-demotions tr) 1))
  nil)

;;; ---- 2. Content-hash skip & contiguous range coalescing -------------------------------------------

(defun test-hash-skip-and-coalescing ()
  (let ((tr *tr*))
    (gputrack-init tr +sim-base+ (* +sim-chunks+ +gputrack-chunk-bytes+) 2)
    (dotimes (c 8)
      (sim-fill-chunk c (wrap 32 (* (+ c 1) #x1111))))
    ;; Initial upload of chunks 0..7 with hashes recorded
    (gputrack-mark-uploaded tr +sim-base+ (* 8 4096) 1 1)

    ;; CPU writes chunks 1, 2, 3:
    ;; - chunk 1: genuine content change
    ;; - chunk 2: REDUNDANT write (identical contents!) -> must be hash-skipped and split the range!
    ;; - chunk 3: genuine content change
    (sim-fill-chunk 1 #x9991)
    (sim-fill-chunk 3 #x9993)
    (gputrack-mark-cpu-write tr (+ +sim-base+ (* 1 4096)) (* 3 4096))

    (check-eq "hash-skip range 1 count" (gputrack-next-upload-range tr 0 1 +gt-coalesce-any+) 1)
    (check-eq "hash-skip range 1 first" (gt-range-first tr) 1)
    (check-eq "hash-skip range 1 bytes" (gt-range-bytes tr) 4096)
    (check-eq "hash-skip skipped chunk 2" (gt-hash-skips tr) 1)
    (check-eq "chunk 2 restored valid" (gputrack-chunk-valid-p tr 2) 1)
    (check-eq "chunk 2 dirty-cpu cleared" (gputrack-chunk-dirty-cpu-p tr 2) 0)

    (check-eq "hash-skip range 2 count" (gputrack-next-upload-range tr (gt-range-next tr) 1 +gt-coalesce-any+) 1)
    (check-eq "hash-skip range 2 first" (gt-range-first tr) 3)
    (check-eq "hash-skip range done" (gputrack-next-upload-range tr (gt-range-next tr) 1 +gt-coalesce-any+) 0)

    ;; Contiguous coalescing: unified vs split-pool vs static-only vs dynamic-only
    ;; Chunks 1 (static), 2 (dynamic), 3 (dynamic), gap at 4, chunks 5..6 (static)
    (gputrack-init tr +sim-base+ (* +sim-chunks+ +gputrack-chunk-bytes+) 2)
    (gputrack-mark-dynamic tr (+ +sim-base+ (* 2 4096)) (* 2 4096))
    (gputrack-mark-cpu-write tr (+ +sim-base+ (* 1 4096)) (* 3 4096))
    (gputrack-mark-cpu-write tr (+ +sim-base+ (* 5 4096)) (* 2 4096))

    ;; Unified coalescing: [1..3] (12 KiB) then [5..6] (8 KiB)
    (check-eq "coal-any r1 count" (gputrack-next-upload-range tr 0 0 +gt-coalesce-any+) 3)
    (check-eq "coal-any r1 first" (gt-range-first tr) 1)
    (check-eq "coal-any r1 bytes" (gt-range-bytes tr) 12288)
    (check-eq "coal-any r2 count" (gputrack-next-upload-range tr (gt-range-next tr) 0 +gt-coalesce-any+) 2)
    (check-eq "coal-any r2 first" (gt-range-first tr) 5)
    (check-eq "coal-any r2 bytes" (gt-range-bytes tr) 8192)
    (check-eq "coal-any end" (gputrack-next-upload-range tr (gt-range-next tr) 0 +gt-coalesce-any+) 0)

    ;; Split-pool coalescing: [1] static, [2..3] dynamic, [5..6] static
    (check-eq "coal-split r1 count" (gputrack-next-upload-range tr 0 0 +gt-coalesce-split-pool+) 1)
    (check-eq "coal-split r1 pool" (gt-range-pool tr) +gt-pool-static+)
    (check-eq "coal-split r2 count" (gputrack-next-upload-range tr (gt-range-next tr) 0 +gt-coalesce-split-pool+) 2)
    (check-eq "coal-split r2 first" (gt-range-first tr) 2)
    (check-eq "coal-split r2 pool" (gt-range-pool tr) +gt-pool-dynamic+)
    (check-eq "coal-split r3 count" (gputrack-next-upload-range tr (gt-range-next tr) 0 +gt-coalesce-split-pool+) 2)
    (check-eq "coal-split r3 first" (gt-range-first tr) 5)
    (check-eq "coal-split r3 pool" (gt-range-pool tr) +gt-pool-static+)
    (check-eq "coal-split end" (gputrack-next-upload-range tr (gt-range-next tr) 0 +gt-coalesce-split-pool+) 0)

    ;; Dynamic-only filter: only [2..3]
    (check-eq "coal-dyn r1 count" (gputrack-next-upload-range tr 0 0 +gt-coalesce-dynamic+) 2)
    (check-eq "coal-dyn r1 first" (gt-range-first tr) 2)
    (check-eq "coal-dyn end" (gputrack-next-upload-range tr (gt-range-next tr) 0 +gt-coalesce-dynamic+) 0)

    ;; Download coalescing: GPU writes [2..4] and [7]
    (gputrack-mark-gpu-write tr (+ +sim-base+ (* 2 4096)) (* 3 4096) 2)
    (gputrack-mark-gpu-write tr (+ +sim-base+ (* 7 4096)) 4096 2)
    (check-eq "dl r1 count" (gputrack-next-download-range tr 0) 3)
    (check-eq "dl r1 first" (gt-range-first tr) 2)
    (check-eq "dl r1 bytes" (gt-range-bytes tr) 12288)
    (check-eq "dl r2 count" (gputrack-next-download-range tr (gt-range-next tr)) 1)
    (check-eq "dl r2 first" (gt-range-first tr) 7)
    (check-eq "dl end" (gputrack-next-download-range tr (gt-range-next tr)) 0))
  nil)

;;; ---- 3. Machine-model budget prediction (512 KiB, 4 MiB, 256 MiB) ---------------------------------

(defun test-budget-prediction ()
  (let ((b *bud*) (tr *tr*))
    ;; Compact 512 KiB VRAM (PS1-class)
    (gputrack-predict-budget b #x80000 0 320 240 0)
    (check-eq "512K chunks" (gtb-chunk-count b) 128)
    (check-eq "512K slots" (gtb-slots b) 2)
    (check-eq "512K static" (gtb-static-pool-bytes b) #x40000)
    (check-eq "512K dynamic" (gtb-dynamic-pool-bytes b) #x40000)
    (check-eq "512K ib-slot" (gtb-ib-slot-bytes b) #x10000)
    (check-eq "512K up-slot" (gtb-upload-slot-bytes b) #x40000)
    (check-eq "512K pic-slot" (gtb-pic-slot-bytes b) 307200)

    ;; Medium 4 MiB VRAM (PS2-class)
    (gputrack-predict-budget b #x400000 0 640 448 0)
    (check-eq "4M chunks" (gtb-chunk-count b) 1024)
    (check-eq "4M slots" (gtb-slots b) 2)
    (check-eq "4M static" (gtb-static-pool-bytes b) #x200000)
    (check-eq "4M dynamic" (gtb-dynamic-pool-bytes b) #x200000)
    (check-eq "4M ib-slot" (gtb-ib-slot-bytes b) #x40000)
    (check-eq "4M up-slot" (gtb-upload-slot-bytes b) #x200000)
    (check-eq "4M pic-slot" (gtb-pic-slot-bytes b) 1146880)

    ;; Large 256 MiB VRAM (PS3-class) + disjoint per-slot slice layout
    (gputrack-predict-budget b #x10000000 0 1280 720 0)
    (check-eq "256M chunks" (gtb-chunk-count b) 65536)
    (check-eq "256M slots" (gtb-slots b) 3)
    (check-eq "256M static" (gtb-static-pool-bytes b) #xC000000)
    (check-eq "256M dynamic" (gtb-dynamic-pool-bytes b) #x4000000)
    (check-eq "256M ib-slot" (gtb-ib-slot-bytes b) #x100000)
    (check-eq "256M ka-slot" (gtb-kernarg-slot-bytes b) #x40000)
    (check-eq "256M up-slot" (gtb-upload-slot-bytes b) #x1000000)
    (check-eq "256M pic-slot" (gtb-pic-slot-bytes b) 3686400)

    (gputrack-apply-budget tr +sim-base+ b)
    (check-eq "apply slots" (gt-slot-count tr) 3)
    (check-eq "slot 0 ib-off" (gputrack-slot-ib-off tr 0) 0)
    (check-eq "slot 1 ib-off" (gputrack-slot-ib-off tr 1) #x100000)
    (check-eq "slot 2 ib-off" (gputrack-slot-ib-off tr 2) #x200000)
    (check-eq "slot 2 up-off" (gputrack-slot-up-off tr 2) #x2000000)
    (check-eq "slot 2 pic-off" (gputrack-slot-pic-off tr 2) (* 2 3686400)))
  nil)

;;; ---- 4. N-in-flight submission & fence ring (N=2 and N=3) + deferred RGB hash FIFO ---------------

(defun test-ring-n2 ()
  (let ((tr *tr*) (b *bud*))
    (reset-wait-log)
    (gputrack-predict-budget b #x80000 2 320 240 0)
    (gputrack-apply-budget tr +sim-base+ b)

    ;; Frame 1 (slot 0): zero waits
    (let ((s0 (gputrack-slot-acquire tr)))
      (declare (type u32 s0))
      (check-eq "n2 f1 slot" s0 0)
      (check-eq "n2 f1 zero waits" *wait-log-n* 0)
      (setf (aref *slot-pic-tag* s0) #x1001)
      (gputrack-slot-defer-hash tr s0 320 240)
      (check-eq "n2 f1 fence" (gputrack-slot-submit tr) 1))

    ;; Frame 2 (slot 1): zero waits while N-1 = 1 frame in flight!
    (let ((s1 (gputrack-slot-acquire tr)))
      (declare (type u32 s1))
      (check-eq "n2 f2 slot" s1 1)
      (check-eq "n2 f2 zero waits" *wait-log-n* 0)
      (setf (aref *slot-pic-tag* s1) #x1002)
      (gputrack-slot-defer-hash tr s1 320 240)
      (check-eq "n2 f2 fence" (gputrack-slot-submit tr) 2))

    ;; Frame 3 (slot 0): ring full -> waits ONLY for oldest fence (1), never fence 2!
    (let ((s2 (gputrack-slot-acquire tr)))
      (declare (type u32 s2))
      (check-eq "n2 f3 slot reused" s2 0)
      (check-eq "n2 f3 wait count == 1" *wait-log-n* 1)
      (check-eq "n2 f3 waited oldest fence 1" (aref *wait-log* 0) 1)
      (check-eq "n2 f3 completed-fence == 1" (gt-completed-fence tr) 1)
      (check-eq "n2 f3 hash 1 ready" (gputrack-hashes-ready tr) 1)
      (setf (aref *slot-pic-tag* s2) #x1003)
      (gputrack-slot-defer-hash tr s2 320 240)
      (check-eq "n2 f3 fence" (gputrack-slot-submit tr) 3))

    ;; Settle all -> fences 2 and 3 retire in FIFO order
    (check-eq "n2 settle count" (gputrack-hashes-settle tr) 3)
    (check-eq "n2 hash 1 tag" (ash (gputrack-hash-take tr) -32) #x1001)
    (check-eq "n2 hash 2 tag" (ash (gputrack-hash-take tr) -32) #x1002)
    (check-eq "n2 hash 3 tag" (ash (gputrack-hash-take tr) -32) #x1003)
    (check-eq "n2 hash queue empty" (gputrack-hashes-ready tr) 0))
  nil)

(defun test-ring-n3-and-sync-range ()
  (let ((tr *tr*) (b *bud*))
    (reset-wait-log)
    (gputrack-predict-budget b #x100000 3 640 480 0)
    (gputrack-apply-budget tr +sim-base+ b)

    ;; Submit 3 frames in flight with ZERO waits, each writing a distinct 4 KiB chunk
    (dotimes (i 3)
      (let ((s (gputrack-slot-acquire tr)))
        (declare (type u32 s))
        (check-eq "n3 initial acquire slot" s i)
        (setf (aref *slot-pic-tag* s) (wrap 64 (+ #xAA01 i)))
        (gputrack-slot-defer-hash tr s 640 480)
        (let ((f (gputrack-slot-submit tr)))
          (declare (type u64 f))
          (gputrack-mark-gpu-write tr (+ +sim-base+ (* i 4096)) 4096 f))))
    (check-eq "n3 zero waits for 3 slots" *wait-log-n* 0)
    (check-eq "n3 in-flight == 3" (gt-slot-in-flight tr) 3)
    (check-eq "n3 chunk 0 busy" (gputrack-chunk-busy-p tr 0) 1)
    (check-eq "n3 chunk 1 busy" (gputrack-chunk-busy-p tr 1) 1)
    (check-eq "n3 chunk 2 busy" (gputrack-chunk-busy-p tr 2) 1)
    (check-eq "n3 chunk 5 idle" (gputrack-chunk-busy-p tr 5) 0)

    ;; Syncing untouched chunk 5 skips wait completely!
    (check-eq "n3 sync idle chunk ok" (gputrack-sync-range tr (+ +sim-base+ (* 5 4096)) 4096) 1)
    (check-eq "n3 sync idle did 0 waits" *wait-log-n* 0)
    (check-eq "n3 sync idle wait-skips == 1" (gt-wait-skips tr) 1)

    ;; Syncing chunk 1 (fence 2) waits ONLY for fence 2, NOT unrelated newer fence 3!
    ;; Retires slot 0 (fence 1) and slot 1 (fence 2) in strict FIFO order!
    (check-eq "n3 sync chunk 1 ok" (gputrack-sync-range tr (+ +sim-base+ (* 1 4096)) 4096) 1)
    (check-eq "n3 sync chunk 1 waits == 1" *wait-log-n* 1)
    (check-eq "n3 sync waited fence 2 only" (aref *wait-log* 0) 2)
    (check-eq "n3 chunk 0 now idle" (gputrack-chunk-busy-p tr 0) 0)
    (check-eq "n3 chunk 1 now idle" (gputrack-chunk-busy-p tr 1) 0)
    (check-eq "n3 chunk 2 STILL busy (fence 3)" (gputrack-chunk-busy-p tr 2) 1)
    (check-eq "n3 in-flight == 1" (gt-slot-in-flight tr) 1)
    (check-eq "n3 hashes ready == 2" (gputrack-hashes-ready tr) 2)
    (check-eq "n3 fifo hash 1" (ash (gputrack-hash-take tr) -32) #xAA01)
    (check-eq "n3 fifo hash 2" (ash (gputrack-hash-take tr) -32) #xAA02)

    ;; Now slots 0 and 1 are free -> next two acquires do ZERO waits!
    (let ((s0 (gputrack-slot-acquire tr)))
      (declare (type u32 s0))
      (check-eq "n3 f4 reuses slot 0" s0 0)
      (setf (aref *slot-pic-tag* s0) #xAA04)
      (gputrack-slot-defer-hash tr s0 640 480)
      (check-eq "n3 f4 fence == 4" (gputrack-slot-submit tr) 4))
    (let ((s1 (gputrack-slot-acquire tr)))
      (declare (type u32 s1))
      (check-eq "n3 f5 reuses slot 1" s1 1)
      (setf (aref *slot-pic-tag* s1) #xAA05)
      (gputrack-slot-defer-hash tr s1 640 480)
      (check-eq "n3 f5 fence == 5" (gputrack-slot-submit tr) 5))
    (check-eq "n3 f4+f5 zero extra waits" *wait-log-n* 1)

    ;; Ring full again (fences 3, 4, 5 in slots 2, 0, 1) -> acquire waits ONLY for oldest fence 3!
    (let ((s2 (gputrack-slot-acquire tr)))
      (declare (type u32 s2))
      (check-eq "n3 f6 reuses slot 2" s2 2)
      (check-eq "n3 f6 waited oldest fence 3" (aref *wait-log* 1) 3)
      (setf (aref *slot-pic-tag* s2) #xAA06)
      (gputrack-slot-defer-hash tr s2 640 480)
      (check-eq "n3 f6 fence == 6" (gputrack-slot-submit tr) 6))

    ;; Non-blocking poll completes fence 4 without backend wait
    (gputrack-poll-complete tr 4)
    (check-eq "n3 poll-complete 4 no extra wait" *wait-log-n* 2)
    (check-eq "n3 poll-complete in-flight == 2" (gt-slot-in-flight tr) 2)

    ;; Settle remaining fences 5 and 6 -> verify complete FIFO order AA03, AA04, AA05, AA06
    (check-eq "n3 settle ready == 4" (gputrack-hashes-settle tr) 4)
    (check-eq "n3 fifo hash 3" (ash (gputrack-hash-take tr) -32) #xAA03)
    (check-eq "n3 fifo hash 4" (ash (gputrack-hash-take tr) -32) #xAA04)
    (check-eq "n3 fifo hash 5" (ash (gputrack-hash-take tr) -32) #xAA05)
    (check-eq "n3 fifo hash 6" (ash (gputrack-hash-take tr) -32) #xAA06)
    (check-eq "n3 hash queue drained" (gputrack-hash-take tr) 0)

    (gputrack-say tr))
  nil)

;;; ---- 5. PR 5 byte rings & submit table (wrap-wait on oldest, rewind, separate out slices) --------

(defun test-byte-ring-submit-table ()
  (let ((tr *tr*) (b *bud*))
    (reset-wait-log)
    (gputrack-predict-budget b #x100000 3 320 240 0)
    (gputrack-apply-budget tr +sim-base+ b)
    (gputrack-ring-init tr 24 2048 1024 4096)
    (check-eq "br ring-mode==1" (gt-ring-mode tr) 1)
    (check-eq "br sub-cap==24" (gt-sub-cap tr) 24)

    ;; 4 submissions of 512 B IB + 256 B KA + 1024 B UP fit in 2048/1024/4096 with ZERO waits!
    (dotimes (i 4)
      (let ((ib-off (gputrack-ring-begin-ib tr 512 256))
            (ka-off (gputrack-ring-alloc-ka tr 256 128))
            (up-off (gputrack-ring-alloc-up tr 1024 16)))
        (declare (type u32 ib-off ka-off up-off))
        (check-eq "br init ib-off" ib-off (* i 512))
        (check-eq "br init ka-off" ka-off (* i 256))
        (check-eq "br init up-off" up-off (* i 1024))
        (let ((f (gputrack-ring-submit tr 512 256)))
          (declare (type u64 f))
          (check-eq "br init fence" f (+ i 1))
          (gputrack-mark-uploaded tr (+ +sim-base+ (* i 4096)) 4096 f 0))))
    (check-eq "br 4 submits zero waits" *wait-log-n* 0)
    (check-eq "br 4 submits in table" (gt-sub-in-flight tr) 4)

    ;; Range max fence on chunk 1 returns fence 2 (NOT newest fence 4)!
    (check-eq "br range-max-fence chunk 1 == 2"
              (gputrack-range-max-fence tr (+ +sim-base+ 4096) 4096) 2)

    ;; 5th submission wraps IB/KA/UP -> waits ONLY on fence 1 (oldest overlapping entry)!
    (let ((ib5 (gputrack-ring-begin-ib tr 512 256)))
      (declare (type u32 ib5))
      (check-eq "br wrap ib5 == 0" ib5 0)
      (check-eq "br wrap waits == 1" *wait-log-n* 1)
      (check-eq "br wrap waited fence 1 only" (aref *wait-log* 0) 1)
      (check-eq "br wrap sub-in-flight == 3" (gt-sub-in-flight tr) 3))

    ;; Upload rewind (used by :in-place put-pages) restores head cleanly
    (let ((h0 (gt-up-head tr)))
      (declare (type u64 h0))
      (let ((u5 (gputrack-ring-alloc-up tr 1024 16)))
        (declare (type u32 u5))
        (check-eq "br rewind alloc u5 == 0" u5 0)
        (gputrack-ring-rewind-up tr h0)
        (check-eq "br rewind restored head" (gt-up-head tr) h0)))

    ;; Separate 3-slice out frame binding retires deferred hash when its submission fence retires
    (let ((s0 (gputrack-slot-acquire tr)))
      (declare (type u32 s0))
      (setf (aref *slot-pic-tag* s0) #xBB05)
      (gputrack-slot-defer-hash tr s0 320 240)
      (let ((f5 (gputrack-ring-submit tr 512 256)))
        (declare (type u64 f5))
        (check-eq "br f5 == 5" f5 5)
        (gputrack-frame-bind-fence tr s0 f5)))
    (check-eq "br settle ready == 1" (gputrack-hashes-settle tr) 1)
    (check-eq "br settled hash tag" (ash (gputrack-hash-take tr) -32) #xBB05)
    (check-eq "br settled sub-in-flight == 0" (gt-sub-in-flight tr) 0))
  nil)

(define-entry core::main "main" ()
  (test-chunk-states-and-split)
  (test-hash-skip-and-coalescing)
  (test-budget-prediction)
  (test-ring-n2)
  (test-ring-n3-and-sync-range)
  (test-byte-ring-submit-table)
  (check-eq "total failures" *fail-checks* 0)
  nil)

#-ctil (core::main)
