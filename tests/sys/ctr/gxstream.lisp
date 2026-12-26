;;;; gxstream.lisp - lowered C99 threaded-vs-inline comparison test for CTR-GX :STREAM unit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies over real OS worker threads (tests/sched/hostmode.lisp):
;;;;   1. Queued MemoryFill + TextureCopy GX commands submitted through the SAME 32-byte guest slot
;;;;      (testing 128-slot command snapshotting) produce bit-for-bit identical FCRAM hashes,
;;;;      accumulated GSP IRQ masks (PSC0 | PPF = #x11), and command counters between inline
;;;;      (--deterministic) and threaded OS worker execution.
;;;;   2. CTR-GX-RUN returns 0 synchronously (no premature IRQ); CTR-GX-TAKE-IRQ drains via
;;;;      CTR-GX-SYNC and returns the exact accumulated IRQ mask.
;;;;   3. CTR-GPU-IO-READ32 / -WRITE32 and CORE:UNITS-REST drain queued work cleanly.

(in-package :sys.ctr)

(defconstant +gx-cmd-va+ #x14000000)
(defconstant +gx-src-va+ #x14004000)
(defconstant +gx-dst-va+ #x14010000)

(defun gx-write-fill (start end val ctrl)
  (declare (type u32 start end val ctrl))
  (wr32 +gx-cmd-va+ 2)
  (wr32 (+ +gx-cmd-va+ 4) start)
  (wr32 (+ +gx-cmd-va+ 8) val)
  (wr32 (+ +gx-cmd-va+ 12) end)
  (wr32 (+ +gx-cmd-va+ 16) 0)
  (wr32 (+ +gx-cmd-va+ 20) 0)
  (wr32 (+ +gx-cmd-va+ 24) 0)
  (wr32 (+ +gx-cmd-va+ 28) ctrl)
  nil)

(defun gx-write-copy (src dst size)
  (declare (type u32 src dst size))
  (wr32 +gx-cmd-va+ 4)
  (wr32 (+ +gx-cmd-va+ 4) src)
  (wr32 (+ +gx-cmd-va+ 8) dst)
  (wr32 (+ +gx-cmd-va+ 12) size)
  (wr32 (+ +gx-cmd-va+ 16) 0)
  (wr32 (+ +gx-cmd-va+ 20) 0)
  (wr32 (+ +gx-cmd-va+ 24) 0)
  (wr32 (+ +gx-cmd-va+ 28) 0)
  nil)

(defun gx-hash-range (va words)
  (declare (type u32 va words))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (dotimes (i words)
      (setq h (wrap 64 (* (logxor h (rd32 (+ va (* i 4)))) #x100000001B3))))
    h))

(defun gx-run-burst ()
  "reset GPU, queue 160 interleaved MemoryFill (GSP thread 0) + TextureCopy (GSP thread 1) commands
   through one guest slot (>128 to exercise 64-slot ring & 128-slot *CTR-GX-CMD-BUF* wrap-around),
   verify per-thread IRQ isolation (thread 0 = PSC0 #x01, thread 1 = PPF #x10), and return FCRAM hash"
  (ctr-gpu-reset)
  (setq *gx-runs* 0 *gx-fills* 0 *gx-transfers* 0 *gx-copies* 0)
  (dotimes (i 1024)
    (wr32 (+ +gx-src-va+ (* i 4)) 0)
    (wr32 (+ +gx-dst-va+ (* i 4)) 0))
  (let ((early-irq 0))
    (declare (type u32 early-irq))
    (dotimes (i 80)
      (let* ((off (* (logand i 15) 256))
             (s (+ +gx-src-va+ off))
             (d (+ +gx-dst-va+ off))
             (val (logior #xA5000000 (* i #x010305))))
        (declare (type u32 off s d val))
        (gx-write-fill s (+ s 256) val #x201)     ; 32-bit fill, trigger bit 0 -> PSC0 (1) on GSP thread 0
        (setq early-irq (logior early-irq (ctr-gx-run-for 0 +gx-cmd-va+)))
        (gx-write-copy s d 256)                   ; texture copy -> PPF (#x10) on GSP thread 1
        (setq early-irq (logior early-irq (ctr-gx-run-for 1 +gx-cmd-va+)))))
    (unless (= early-irq 0)
      (say 0 "FAIL: ctr-gx-run-for returned premature irq " (hex early-irq 8))
      (return-from gx-run-burst 0))
    ;; Verify per-GSP-thread IRQ isolation: taking thread 0 must NOT steal or clear thread 1's IRQ mask
    (let ((irq0 (ctr-gx-take-irq 0))
          (irq1 (ctr-gx-take-irq 1))
          (irq2 (ctr-gx-take-irq 2))
          (irq0-again (ctr-gx-take-irq 0)))
      (declare (type u32 irq0 irq1 irq2 irq0-again))
      (unless (and (= irq0 #x01) (= irq1 #x10) (= irq2 0) (= irq0-again 0))
        (say 0 "FAIL: per-thread irq mismatch t0=" (hex irq0 8) " t1=" (hex irq1 8)
             " t2=" (hex irq2 8) " t0b=" (hex irq0-again 8))
        (return-from gx-run-burst 0))
      (unless (and (= *gx-runs* 160) (= *gx-fills* 80) (= *gx-copies* 80))
        (say 0 "FAIL: counts runs=" (udec *gx-runs*) " fills=" (udec *gx-fills*) " copies=" (udec *gx-copies*))
        (return-from gx-run-burst 0))
      ;; Verify GPU MMIO access syncs cleanly after another queued fill
      (gx-write-fill +gx-src-va+ (+ +gx-src-va+ 64) #x12345678 #x201)
      (ctr-gx-run +gx-cmd-va+)
      (ctr-gpu-io-write32 #x1EF00018 #xDEADBEEF)
      (unless (and (= (rd32 +gx-src-va+) #x12345678)
                   (= (ctr-gpu-io-read32 #x1EF00018) #xDEADBEEF))
        (say 0 "FAIL: mmio sync mismatch")
        (return-from gx-run-burst 0))
      (ctr-gx-take-irq 0)
      (core:units-rest)
      (gx-hash-range +gx-dst-va+ 1024))))

(define-entry main "main" ()
  (mem-set-mode 0)
  (fc-alloc-linear #x14000000 #x200000)
  ;; 1. Deterministic inline baseline (*ctr-gx-thread* = 0)
  (sched:sched-conc-reset)
  (sched:sched-conc-set-deterministic 1)
  (sched:sched-host-set 0)
  (ctr-gx-thread-start)
  (let ((h-inline (gx-run-burst))
        (th-inline *ctr-gx-thread*))
    (declare (type u64 h-inline) (type u8 th-inline))
    (when (or (= h-inline 0) (/= th-inline 0))
      (say 0 "FAIL: inline run failed th=" (udec th-inline) " h=" (hex h-inline 16))
      (return-from main 1))
    ;; 2. Real OS worker thread run: configure a 4-core table so concplan always picks threaded even on 1-core CI
    (sched:sched-conc-reset)
    (setf (sched:ccrt-nclusters sched:*sched-conc-table*) 1
          (sched:ccrt-total-cores sched:*sched-conc-table*) 4)
    (sched:sched-conc-set-cluster 0 0 4 4000 15 0)
    (sched:sched-conc-set-deterministic 0)
    (sched:sched-host-set 1)
    (ctr-gx-thread-start)
    (when (/= *ctr-gx-thread* 1)
      (say 0 "FAIL: threaded run did not start worker thread th=" (udec *ctr-gx-thread*))
      (return-from main 1))
    (let ((h-thread (gx-run-burst)))
      (declare (type u64 h-thread))
      (core:units-rest)
      (when (or (/= *ctr-gx-thread* 1) (= *ctr-gx-syncs* 0))
        (say 0 "FAIL: threaded run did not sync on worker th=" (udec *ctr-gx-thread*)
             " syncs=" (udec *ctr-gx-syncs*))
        (return-from main 1))
      (when (/= h-thread h-inline)
        (say 0 "FAIL: threaded hash " (hex h-thread 16) " /= inline " (hex h-inline 16))
        (return-from main 1))
      (say 0 "lower_ctr_gx_stream: PASS")
      0)))
