;;;; vm_heap_cache.lisp - vm-heap-end cache invalidation & O(1) heap-range fast path parity.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon.kernel)

(defvar *fails* 0)
(defun check (what got want)
  (unless (equal got want)
    (format t "FAIL ~A: got ~S want ~S~%" what got want)
    (incf *fails*)))

(defun cpu0 () (aref *k-cpu* 0))
(defun call-svc (fn &rest args)
  (loop for a in args for i from 0 do (setf (aref (a64-x (cpu0)) i) a))
  (funcall fn (cpu0))
  (aref (a64-x (cpu0)) 0))

(kernel-reset)
(setq *thr-current* 0)
(npdm-default)
(setq *npdm-sysres* #x1000000)
(setq *mod-count* 1)
(setf (aref *mod-base* 0) +code-base+ (aref *mod-size* 0) #x8000
      (aref *mod-text* 0) 0 (aref *mod-text-size* 0) #x3000 (aref *mod-ro* 0) #x3000
      (aref *mod-ro-size* 0) #x2000 (aref *mod-data* 0) #x5000 (aref *mod-data-size* 0) #x2000)
(vm-boot +code-base+)

(let ((hbase (aspace-heap-base)))
  ;; Empty heap: vm-heap-end = 0 and cached at *vm-change-gen*
  (check "empty heap end" (vm-heap-end) 0)
  (check "empty heap gen cached" (= *vm-heap-end-gen* *vm-change-gen*) t)
  (check "empty heap unmapped" (vm-mapped hbase 4) nil)
  (check "empty heap unwritable" (vm-writable hbase 4) nil)

  ;; Grow heap to 4 MiB
  (check "grow 4 MiB rc" (vm-heap-set #x400000) rc-ok)
  (let ((hend (+ hbase #x400000)))
    (check "4 MiB heap end" (vm-heap-end) hend)
    (check "4 MiB heap gen cached" (= *vm-heap-end-gen* *vm-change-gen*) t)
    ;; Heap fast path checks
    (check "heap base mapped" (vm-mapped hbase 4) t)
    (check "heap base writable" (vm-writable hbase 4) t)
    (check "heap full mapped" (vm-mapped hbase #x400000) t)
    (check "heap full writable" (vm-writable hbase #x400000) t)
    (check "heap tail mapped" (vm-mapped (- hend 4) 4) t)
    (check "heap tail writable" (vm-writable (- hend 4) 4) t)
    ;; Boundary & wraparound checks
    (check "cross heap end mapped" (vm-mapped (- hend 4) 8) nil)
    (check "cross heap end writable" (vm-writable (- hend 4) 8) nil)
    (check "at heap end mapped" (vm-mapped hend 4) nil)
    (check "at heap end writable" (vm-writable hend 4) nil)
    (check "wraparound mapped" (vm-mapped #xFFFFFFFFFFFFFFF0 #x20) nil)
    (check "wraparound writable" (vm-writable #xFFFFFFFFFFFFFFF0 #x20) nil)
    (check "heap huge size mapped" (vm-mapped hbase #xFFFFFFFFFFFFFFFF) nil)
    (check "heap huge size writable" (vm-writable hbase #xFFFFFFFFFFFFFFFF) nil)
    ;; Non-heap parity checks
    (check "text mapped" (vm-mapped #x08000000 4) t)
    (check "text unwritable" (vm-writable #x08000000 4) nil)
    (check "stack mapped" (vm-mapped #x07F00000 4) t)
    (check "stack writable" (vm-writable #x07F00000 4) t)
    (check "free unmapped" (vm-mapped #x10000000 4) nil)
    (check "free unwritable" (vm-writable #x10000000 4) nil)
    ;; vm-record-mapped skips heap addresses (already covered by weak heap range), records non-heap
    (dotimes (k +k-weak-vm-slots+)
      (setf (aref *k-weak-vm-lo* k) 0 (aref *k-weak-vm-hi* k) 0))
    (setf (aref *k-weak-vm-next* 0) 0 (aref *k-weak-vm-gen* 0) *vm-unmap-gen*)
    (vm-record-mapped 0 (+ hbase #x1000))
    (check "record-mapped skips heap" (aref *k-weak-vm-lo* 0) 0)
    (vm-record-mapped 0 #x07F00000)
    (check "record-mapped caches stack" (aref *k-weak-vm-lo* 0) #x07F00000)

    ;; Split heap with RO page at +2 MiB: invalidates cache and shortens vm-heap-end to +2 MiB
    (let ((mid (+ hbase #x200000)))
      (check "ro split rc" (call-svc #'svc-set-memory-permission mid #x1000 1) rc-ok)
      (check "split heap end" (vm-heap-end) mid)
      (check "ro page mapped" (vm-mapped mid 4) t)
      (check "ro page unwritable" (vm-writable mid 4) nil)
      (check "past ro page mapped" (vm-mapped (+ mid #x1000) 4) t)
      (check "past ro page writable" (vm-writable (+ mid #x1000) 4) t)
      ;; Restore RW: merges and restores vm-heap-end to +4 MiB
      (check "rw restore rc" (call-svc #'svc-set-memory-permission mid #x1000 3) rc-ok)
      (check "restored heap end" (vm-heap-end) hend)))

  ;; Shrink heap to 2 MiB
  (check "shrink 2 MiB rc" (vm-heap-set #x200000) rc-ok)
  (let ((hend2 (+ hbase #x200000)))
    (check "2 MiB heap end" (vm-heap-end) hend2)
    (check "shrunk page unmapped" (vm-mapped hend2 4) nil)
    (check "shrunk page unwritable" (vm-writable hend2 4) nil)
    ;; vm-state-loaded invalidates cache and recomputes cleanly
    (vm-state-loaded)
    (check "state-loaded invalidated gen" (/= *vm-heap-end-gen* *vm-change-gen*) t)
    (check "state-loaded recomputes" (vm-heap-end) hend2))

  ;; vm-reset clears heap end cache
  (vm-reset)
  (check "reset heap end" (vm-heap-end) 0)
  (check "reset heap unmapped" (vm-mapped hbase 4) nil)
  (check "reset heap unwritable" (vm-writable hbase 4) nil))

(if (= *fails* 0)
    (format t "horizon_vm_heap_cache: PASS~%")
    (format t "horizon_vm_heap_cache: FAIL (~D)~%" *fails*))
