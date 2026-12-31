;;;; svc_fastpath.lisp - unit tests for Horizon weak SVC fast paths (#x0B, #x1A, #x1B, #x1E).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon.kernel)

(defconstant +fp-code+ #x10000000)
(defconstant +fp-data+ #x20000000)
(defconstant +fp-free+ #x30000000)

(defun fp-ok (label cond)
  (host-write-string label)
  (host-write-string ": ")
  (host-write-string (if cond "PASS" "FAIL"))
  (host-newline))

(defun fp-prep-svc (slot n x0 x1 x2)
  (declare (type (unsigned-byte 32) slot n) (type (unsigned-byte 64) x0 x1 x2))
  (let ((cpu (aref *k-cpu* slot)))
    (declare (type a64 cpu))
    (dotimes (i 18) (setf (aref (a64-x cpu) i) #x5A))
    (setf (aref (a64-x cpu) 0) x0
          (aref (a64-x cpu) 1) x1
          (aref (a64-x cpu) 2) x2
          (a64-pc cpu) +fp-code+
          (a64-exc cpu) +exc-syscall+)
    (ww32 +fp-code+ (logior #xD4000001 (ash n 5)))
    cpu))

(defun fp-zero-range-p (cpu from to)
  (declare (type a64 cpu) (type (unsigned-byte 32) from to))
  (let ((ok t))
    (loop for i from from below to do
      (when (/= (aref (a64-x cpu) i) 0) (setq ok nil)))
    ok))

(define-entry main "main" ()
  (host-wmem-reserve +aspace-bits+)
  (kernel-reset)
  (vm-reset)
  (setq *npdm-is64* 1 *sched-host* 1 *horizon-trace* 0)
  (vm-change +fp-code+ #x2000 7 ms-normal perm-rx ma-all 0)
  (vm-change +fp-data+ #x2000 7 ms-normal perm-rw ma-all 0)
  (let* ((h0 (kernel-boot +fp-code+ 0 (+ +fp-data+ #x1000) 44 0))
         (s1 (thread-new +fp-code+ 0 (+ +fp-data+ #x1800) 44 1))
         (h1 (aref *k-handle* s1)))
    (declare (type (unsigned-byte 32) h0 s1 h1))
    (thread-start s1)
    (setf (aref *thr-held-core* 0) 0
          (aref *thr-held-core* s1) 1)

    ;; 1. GetSystemTick (#x1E): weak fast path in host mode, fallback in deterministic mode
    (let* ((cpu (fp-prep-svc 0 #x1E #x5A #x5A #x5A))
           (r1 (os-call-weak 0))
           (t1 (aref (a64-x cpu) 0))
           (z1 (fp-zero-range-p cpu 1 18))
           (pc1 (a64-pc cpu))
           (exc1 (a64-exc cpu)))
      (declare (type (unsigned-byte 16) r1) (type (unsigned-byte 64) t1 pc1) (type (unsigned-byte 8) exc1))
      (fp-prep-svc 0 #x1E #x5A #x5A #x5A)
      (let* ((r2 (os-call-weak 0))
             (t2 (aref (a64-x cpu) 0)))
        (declare (type (unsigned-byte 16) r2) (type (unsigned-byte 64) t2))
        (fp-ok "GetSystemTick weak host"
               (and (= r1 0) (= r2 0) (= pc1 (+ +fp-code+ 4)) (= exc1 0) z1
                    (>= t2 t1) (= (k-weak-svc-count 6) 2)))))
    (setq *sched-host* 0)
    (let* ((cpu (fp-prep-svc 0 #x1E #x5A #x5A #x5A))
           (r (os-call-weak 0)))
      (declare (type (unsigned-byte 16) r))
      (fp-ok "GetSystemTick det fallback" (and (= r os-call-not-weak) (= (a64-pc cpu) +fp-code+))))
    (setq *sched-host* 1)

    ;; 2. SleepThread(0/-1/-2) (#x0B): weak fast path when no core waiters, bounded budget, fallback for >0 / <=-3 / waiters
    (os-weak-allow-p 0)
    (let* ((cpu (fp-prep-svc 0 #x0B 0 #x5A #x5A))
           (b0 (aref *k-weak-yield-budget* 0))
           (r (os-call-weak 0))
           (b1 (aref *k-weak-yield-budget* 0)))
      (declare (type (unsigned-byte 16) r b0 b1))
      (fp-ok "SleepThread(0) weak"
             (and (= r 0) (= b0 +k-weak-yield-cap+) (= b1 (- +k-weak-yield-cap+ 1))
                  (= (a64-pc cpu) (+ +fp-code+ 4)) (= (a64-exc cpu) 0)
                  (fp-zero-range-p cpu 0 18) (= (k-weak-svc-count 7) 1))))
    (fp-prep-svc 0 #x0B #xFFFFFFFFFFFFFFFF #x5A #x5A)
    (let ((r-m1 (os-call-weak 0)))
      (declare (type (unsigned-byte 16) r-m1))
      (fp-prep-svc 0 #x0B #xFFFFFFFFFFFFFFFE #x5A #x5A)
      (let ((r-m2 (os-call-weak 0)))
        (declare (type (unsigned-byte 16) r-m2))
        (fp-ok "SleepThread(-1/-2) weak"
               (and (= r-m1 0) (= r-m2 0)
                    (= (aref *k-weak-yield-budget* 0) (- +k-weak-yield-cap+ 3))
                    (= (k-weak-svc-count 7) 3)))))
    (fp-prep-svc 0 #x0B 1000 #x5A #x5A)
    (let ((r-pos (os-call-weak 0)))
      (declare (type (unsigned-byte 16) r-pos))
      (fp-prep-svc 0 #x0B #xFFFFFFFFFFFFFFFD #x5A #x5A)
      (let ((r-neg (os-call-weak 0)))
        (declare (type (unsigned-byte 16) r-neg))
        (setf (aref *k-weak-yield-budget* 0) 0)
        (fp-prep-svc 0 #x0B 0 #x5A #x5A)
        (let ((r-zero (os-call-weak 0)))
          (declare (type (unsigned-byte 16) r-zero))
          (fp-ok "SleepThread fallbacks"
                 (and (= r-pos os-call-not-weak) (= r-neg os-call-not-weak) (= r-zero os-call-not-weak))))))
    (setf (aref sched::*thr-core-wait* 0) 2)
    (os-weak-allow-p 0)
    (fp-prep-svc 0 #x0B 0 #x5A #x5A)
    (let ((r-wait (os-call-weak 0)))
      (declare (type (unsigned-byte 16) r-wait))
      (setf (aref sched::*thr-core-wait* 0) 0)
      (fp-ok "SleepThread(0) core-waiter fallback"
             (and (= r-wait os-call-not-weak) (= (aref *k-weak-yield-budget* 0) 0))))

    ;; 3. ArbitrateLock (#x1A) & ArbitrateUnlock (#x1B): unmapped, uncontended, contended, unmap-invalidation
    (os-weak-allow-p 0)
    (os-weak-allow-p s1)
    ;; Unmapped page must fall back and return InvalidCurrentMemory
    (let* ((cpu0 (fp-prep-svc 0 #x1A h1 +fp-free+ h0))
           (rw (os-call-weak 0)))
      (declare (type (unsigned-byte 16) rw))
      (setq *thr-current* 0)
      (os-call 0)
      (fp-ok "ArbitrateLock unmapped fallback"
             (and (= rw os-call-not-weak) (= (wrap 32 (aref (a64-x cpu0) 0)) rc-invalid-current-memory))))

    ;; First mapped call on +fp-data+ warms VM cache under os-call, second unlocked call hits weak fast path
    (ww32 +fp-data+ 0)
    (let* ((cpu0 (fp-prep-svc 0 #x1A h1 +fp-data+ h0))
           (rw0 (os-call-weak 0)))
      (declare (type (unsigned-byte 16) rw0))
      (setq *thr-current* 0)
      (os-call 0)
      (fp-prep-svc 0 #x1A h1 +fp-data+ h0)
      (let ((rw1 (os-call-weak 0)))
        (declare (type (unsigned-byte 16) rw1))
        (fp-ok "ArbitrateLock uncontended weak"
               (and (= rw0 os-call-not-weak) (= rw1 0)
                    (= (wrap 32 (aref (a64-x cpu0) 0)) rc-ok)
                    (fp-zero-range-p cpu0 1 18)
                    (= (k-weak-svc-count 8) 1)))))

    ;; Contended ArbitrateLock (word = h1 | +handle-wait+) must fall back and block thread 0
    (ww32 +fp-data+ (logior h1 +handle-wait+))
    (fp-prep-svc 0 #x1A h1 +fp-data+ h0)
    (let ((rw-cont (os-call-weak 0)))
      (declare (type (unsigned-byte 16) rw-cont))
      (setq *thr-current* 0)
      (os-call 0)
      (fp-ok "ArbitrateLock contended blocks"
             (and (= rw-cont os-call-not-weak)
                  (= (aref *thr-state* 0) thread-waiting)
                  (= (aref *thr-wait* 0) wait-lock))))

    ;; Contended ArbitrateUnlock by thread 1 must fall back, hand lock to thread 0, and wake thread 0
    (fp-prep-svc s1 #x1B +fp-data+ 0 0)
    (let ((rw-ucont (os-call-weak s1)))
      (declare (type (unsigned-byte 16) rw-ucont))
      (setq *thr-current* s1)
      (os-call s1)
      (fp-ok "ArbitrateUnlock contended wakes waiter"
             (and (= rw-ucont os-call-not-weak)
                  (= (aref *thr-state* 0) thread-ready)
                  (= (wr32 +fp-data+) h0))))

    ;; Uncontended ArbitrateUnlock by thread 0 (word == h0, no +handle-wait+) hits weak CAS fast path
    (let* ((cpu0 (fp-prep-svc 0 #x1B +fp-data+ 0 0))
           (rw-uok (os-call-weak 0)))
      (declare (type (unsigned-byte 16) rw-uok))
      (fp-ok "ArbitrateUnlock uncontended weak CAS"
             (and (= rw-uok 0)
                  (= (wrap 32 (aref (a64-x cpu0) 0)) rc-ok)
                  (fp-zero-range-p cpu0 1 18)
                  (= (wr32 +fp-data+) 0)
                  (= (k-weak-svc-count 9) 1))))

    ;; Unmapping +fp-data+ invalidates cached VM range on next os-weak-allow-p
    (vm-change +fp-data+ #x2000 7 ms-free perm-none ma-all 0)
    (os-weak-allow-p 0)
    (fp-prep-svc 0 #x1A h1 +fp-data+ h0)
    (let ((rw-unmap (os-call-weak 0)))
      (declare (type (unsigned-byte 16) rw-unmap))
      (fp-ok "ArbitrateLock unmap invalidation" (= rw-unmap os-call-not-weak)))

    ;; Heap-resident mutex hits weak fast path immediately after os-weak-allow-p
    (vm-heap-set #x200000)
    (os-weak-allow-p 0)
    (let ((ha (aspace-heap-base)))
      (declare (type (unsigned-byte 64) ha))
      (ww32 ha 0)
      (fp-prep-svc 0 #x1A h1 ha h0)
      (let ((rl (os-call-weak 0)))
        (declare (type (unsigned-byte 16) rl))
        (ww32 ha h0)
        (fp-prep-svc 0 #x1B ha 0 0)
        (let ((ru (os-call-weak 0)))
          (declare (type (unsigned-byte 16) ru))
          (fp-ok "Heap mutex weak lock+unlock"
                 (and (= rl 0) (= ru 0) (= (wr32 ha) 0)
                      (= (k-weak-svc-count 8) 2)
                      (= (k-weak-svc-count 9) 2)))))

      ;; Heap-lo check: address below (aspace-heap-base) must NOT match heap weak range
      (let ((below (if (>= ha #x1000) (- ha #x1000) 0)))
        (declare (type (unsigned-byte 64) below))
        (fp-ok "Heap-lo rejects below aspace-heap-base"
               (and (= (aref *k-weak-heap-lo* 0) ha)
                    (not (k-weak-addr-mapped-p 0 below)))))

      ;; #x1A with owner without +handle-wait+ hits weak path without modifying mutex word;
      ;; #x1A with +handle-wait+ set must fall back without clobbering the word
      (ww32 ha h1)
      (fp-prep-svc 0 #x1A h1 ha h0)
      (let ((row (os-call-weak 0)))
        (declare (type (unsigned-byte 16) row))
        (fp-ok "ArbitrateLock owner-without-wait weak"
               (and (= row 0) (= (wr32 ha) h1))))
      (let ((hw (logior h1 +handle-wait+)))
        (declare (type (unsigned-byte 32) hw))
        (ww32 ha hw)
        (fp-prep-svc 0 #x1A h1 ha h0)
        (let ((rnz (os-call-weak 0)))
          (declare (type (unsigned-byte 16) rnz))
          (fp-ok "ArbitrateLock atomic CAS preserves non-zero"
                 (and (= rnz os-call-not-weak) (= (wr32 ha) hw)))))

      ;; Read-only page must not be cached by vm-record-mapped
      (vm-record-mapped 0 +fp-code+)
      (fp-ok "Read-only page not cached for weak CAS"
             (not (k-weak-addr-mapped-p 0 +fp-code+)))

      ;; Permission-downgrade invalidation on non-heap mapped block (perm-rw -> perm-r)
      (vm-change +fp-data+ #x2000 7 ms-normal perm-rw ma-all 0)
      (os-weak-allow-p 0)
      (vm-record-mapped 0 +fp-data+)
      (let ((was-mapped (k-weak-addr-mapped-p 0 +fp-data+))
            (gen-before (vm-unmap-gen)))
        (declare (type (unsigned-byte 64) gen-before))
        (vm-change +fp-data+ #x2000 2 0 perm-r 0 0)
        (os-weak-allow-p 0)
        (fp-ok "Permission downgrade invalidates non-heap cache"
               (and was-mapped
                    (> (vm-unmap-gen) gen-before)
                    (not (k-weak-addr-mapped-p 0 +fp-data+)))))
      (vm-change +fp-data+ #x2000 7 ms-free perm-none ma-all 0)

      ;; Partially-reprotected heap disables whole-heap weak range until restored to perm-rw
      (vm-change ha #x1000 2 0 perm-r 0 0)
      (os-weak-allow-p 0)
      (fp-prep-svc 0 #x1A h1 ha h0)
      (let ((r-ro-heap (os-call-weak 0))
            (hhi-ro (aref *k-weak-heap-hi* 0)))
        (declare (type (unsigned-byte 16) r-ro-heap) (type (unsigned-byte 64) hhi-ro))
        (vm-change ha #x1000 2 0 perm-rw 0 0)
        (os-weak-allow-p 0)
        (fp-ok "Partially-reprotected heap disables whole-heap range"
               (and (= hhi-ro 0)
                    (= r-ro-heap os-call-not-weak)
                    (> (aref *k-weak-heap-hi* 0) ha))))

      ;; Heap shrink quiesces cleanly, preserves *thr-current* and clears *sched-world-stop*, and invalidates weak heap range
      (setq *thr-current* s1)
      (let ((rc-shrink (vm-heap-set 0)))
        (declare (type (unsigned-byte 32) rc-shrink))
        (os-weak-allow-p 0)
        (fp-prep-svc 0 #x1A h1 ha h0)
        (let ((r-after (os-call-weak 0)))
          (declare (type (unsigned-byte 16) r-after))
          (fp-ok "Heap shrink quiesce and invalidation"
                 (and (= rc-shrink rc-ok)
                      (= *thr-current* s1)
                      (= *sched-world-stop* 0)
                      (= (aref *k-weak-heap-hi* 0) 0)
                      (= r-after os-call-not-weak)))))

      ;; 5. Save-state reload resync: sched-state-loaded rebuilds C bucket counts without underflow;
      ;;    vm-state-loaded bumps gens & resyncs sched_epoch, invalidating stale #x06 and #x1A caches.
      (let ((bkt (sched-wait-bucket wait-cv #x5000)))
        (declare (type (unsigned-byte 32) bkt))
        (sched-wait-bucket-set 0 wait-cv #x5000)
        (sched-wait-bucket-set s1 wait-cv #x5000)
        ;; Simulate save-state reload where C globals are zeroed while *thr-wait-buckets* holds saved bits
        (host-sched-wait-bucket-reset)
        (sched-state-loaded)
        (let ((c2 (host-sched-wait-bucket-get bkt)))
          (declare (type (unsigned-byte 32) c2))
          (sched-wait-bucket-clear 0 wait-cv #x5000)
          (let ((c1 (host-sched-wait-bucket-get bkt)))
            (declare (type (unsigned-byte 32) c1))
            (sched-wait-bucket-clear s1 wait-cv #x5000)
            (let ((c0 (host-sched-wait-bucket-get bkt)))
              (declare (type (unsigned-byte 32) c0))
              (fp-ok "State-loaded wait-bucket resync"
                     (and (= c2 2) (= c1 1) (= c0 0)))))))
      (vm-change +fp-data+ #x2000 7 ms-normal perm-rw ma-all 0)
      (os-weak-allow-p 0)
      (vm-record-mapped 0 +fp-data+)
      (vm-record-qm 0 +fp-data+ (+ +fp-data+ #x2000) ms-normal 0 perm-rw)
      (let ((qm-hit (progn (fp-prep-svc 0 #x06 +fp-data+ 0 +fp-data+) (os-call-weak 0))))
        (declare (type (unsigned-byte 16) qm-hit))
        ;; Simulate save-state reload: wipe C epoch, then call vm-state-loaded
        (host-sched-epoch-set 0)
        (vm-state-loaded)
        (let ((ep-ok (= (host-sched-epoch-get) (vm-change-gen)))
              (qm-stale (progn (fp-prep-svc 0 #x06 +fp-data+ 0 +fp-data+) (os-call-weak 0))))
          (declare (type (unsigned-byte 16) qm-stale))
          (os-weak-allow-p 0)
          (fp-ok "State-loaded epoch & cache invalidation"
                 (and (= qm-hit 0)
                      ep-ok
                      (= qm-stale os-call-not-weak)
                      (not (k-weak-addr-mapped-p 0 +fp-data+))))))
      (vm-change +fp-data+ #x2000 7 ms-free perm-none ma-all 0)))
  nil)

#-ctil (main)
