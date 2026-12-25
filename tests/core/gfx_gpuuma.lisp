;;;; gfx_gpuuma.lisp - unit tests for src/core/gfx/gpuuma.lisp (UMA in-place buffer import manager).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun gpuuma-chk (name ok)
  (declare (type string name))
  (unless ok
    (host-write-string "FAIL: ")
    (host-write-string name)
    (host-newline))
  nil)

(defun test-gpuuma ()
  (let ((u *gpuuma*))
    (declare (type gpuuma u))

    ;; 1. Memory-model & cost-gating policy (discrete copy vs UMA vs UMA-dear)
    (gpuuma-configure u +gpuuma-model-copy+ +gpuuma-mode-auto+ 4096 0 125000)
    (gpuuma-reset u)
    (gpuuma-chk "discrete-copy-refuses-input"
                (= (gpuuma-should-import-p u +gpuuma-use-input+ 0) 0))
    (gpuuma-chk "discrete-copy-refuses-storage"
                (= (gpuuma-should-import-p u +gpuuma-use-storage+ 0) 0))

    ;; UMA-dear (e.g. amdgpu userptr: 6.4 us/MiB * 380 submits/present on 160 MiB)
    (gpuuma-configure u +gpuuma-model-uma-dear+ +gpuuma-mode-auto+ 4096
                      +gpuuma-dear-submit-ns-mib+ +gpuuma-default-copy-ns-mib+)
    (gpuuma-reset u)
    (gpuuma-chk "uma-dear-import-loses-380-submits"
                (= (gpuuma-import-loses-p u (* 160 #x100000) 380 (* 16 #x100000)) 1))
    (gpuuma-chk "uma-dear-import-wins-1-submit"
                (= (gpuuma-import-loses-p u (* 16 #x100000) 1 (* 16 #x100000)) 0))
    (gpuuma-chk "uma-dear-copies-input"
                (= (gpuuma-should-import-p u +gpuuma-use-input+ 0) 0))
    (gpuuma-chk "uma-dear-copies-cbuf"
                (= (gpuuma-should-import-p u +gpuuma-use-cbuf+ 0) 0))
    (gpuuma-chk "uma-dear-keeps-storage-in-place"
                (= (gpuuma-should-import-p u +gpuuma-use-storage+ 0) 1))
    (gpuuma-chk "uma-dear-keeps-pending-write-in-place"
                (= (gpuuma-should-import-p u +gpuuma-use-cbuf+ 1) 1))

    ;; 2. UMA cheap imports: 2 MiB window rounding, clipping, and fast hit reuse
    (gpuuma-configure u +gpuuma-model-uma+ +gpuuma-mode-auto+ 4096 0 +gpuuma-default-copy-ns-mib+)
    (gpuuma-reset u)
    (let ((act (gpuuma-plan u #x10001000 #x4000 #x10000000 #x11000000 +gpuuma-use-input+ 0 10)))
      (declare (type u8 act))
      (gpuuma-chk "uma-plan-requests-import" (= act +gpuuma-act-import+))
      (gpuuma-chk "uma-plan-2m-base" (= (gu-plan-base u) #x10000000))
      (gpuuma-chk "uma-plan-2m-size" (= (gu-plan-size u) #x200000))
      (gpuuma-chk "uma-plan-offset" (= (gu-plan-offset u) #x1000))
      (let ((slot (gpuuma-commit u (gu-plan-base u) (gu-plan-size u) #xBEEF0001 10)))
        (declare (type u32 slot))
        (gpuuma-chk "uma-commit-valid-slot" (< slot +gpuuma-max+))
        (gpuuma-chk "uma-commit-active-1" (= (gu-active-count u) 1))
        (gpuuma-chk "uma-commit-imported-bytes" (= (gu-imported-bytes u) #x200000))
        (gpuuma-chk "uma-bound-submit-10" (= (gpuuma-bound-submit u) 10))))

    ;; Fast hit inside same 2 MiB window
    (let ((act (gpuuma-plan u #x10050000 #x8000 #x10000000 #x11000000 +gpuuma-use-input+ 0 11)))
      (declare (type u8 act))
      (gpuuma-chk "uma-hit-action" (= act +gpuuma-act-hit+))
      (gpuuma-chk "uma-hit-offset" (= (gu-plan-offset u) #x50000))
      (gpuuma-chk "uma-hit-bytes-saved" (= (gu-bytes-saved u) #x8000))
      (gpuuma-chk "uma-bound-submit-11" (= (gpuuma-bound-submit u) 11)))

    ;; 3. Non-overlapping union coalescing across two adjacent 2 MiB windows
    (let ((act2 (gpuuma-plan u #x10210000 #x2000 #x10000000 #x11000000 +gpuuma-use-input+ 0 12)))
      (declare (type u8 act2))
      (gpuuma-chk "second-window-import" (= act2 +gpuuma-act-import+))
      (gpuuma-commit u (gu-plan-base u) (gu-plan-size u) #xBEEF0002 12)
      (gpuuma-chk "two-active-windows" (= (gu-active-count u) 2)))
    ;; Range crossing the #x10200000 boundary coalesces both windows into [0x10000000, 0x10400000)
    (let ((act3 (gpuuma-plan u #x101FF000 #x2000 #x10000000 #x11000000 +gpuuma-use-input+ 0 13)))
      (declare (type u8 act3))
      (gpuuma-chk "cross-boundary-import" (= act3 +gpuuma-act-import+))
      (gpuuma-chk "union-base" (= (gu-plan-base u) #x10000000))
      (gpuuma-chk "union-size" (= (gu-plan-size u) #x400000))
      (gpuuma-commit u (gu-plan-base u) (gu-plan-size u) #xBEEF0003 13)
      (gpuuma-chk "union-retires-two-old" (= (gu-drop-count u) 2))
      (gpuuma-chk "union-wait-submit-12" (= (gu-wait-submit u) 12))
      (gpuuma-chk "union-leaves-one-active" (= (gu-active-count u) 1))
      (gpuuma-chk "union-imported-bytes-4m" (= (gu-imported-bytes u) #x400000)))

    ;; 4. Refused-span cache prevents repeated driver probes for 600 presents
    (let ((act4 (gpuuma-plan u #x20001000 #x1000 #x20000000 #x21000000 +gpuuma-use-input+ 0 14)))
      (declare (type u8 act4))
      (gpuuma-chk "refused-first-asks-driver" (= act4 +gpuuma-act-import+))
      (gpuuma-refuse u (gu-plan-base u) (gu-plan-size u)))
    (let ((act5 (gpuuma-plan u #x20002000 #x1000 #x20000000 #x21000000 +gpuuma-use-input+ 0 15)))
      (declare (type u8 act5))
      (gpuuma-chk "refused-second-skips-driver" (= act5 +gpuuma-act-copy+))
      (gpuuma-chk "refused-skip-counted" (= (gu-refused-skips u) 1)))

    ;; 5. Front-end write hazard: waits once for overlapping active import, then copies
    (let ((wsub (gpuuma-note-front-write u #x10004000 #x100)))
      (declare (type u64 wsub))
      (gpuuma-chk "front-write-wait-submit-13" (= wsub 13))
      (gpuuma-chk "front-page-marked" (= (gpuuma-front-page-p u #x10004000 #x100) 1))
      (gpuuma-chk "neighbor-page-clean" (= (gpuuma-front-page-p u #x10005000 #x100) 0)))
    (gpuuma-chk "front-page-falls-back-to-copy"
                (= (gpuuma-plan u #x10004000 #x100 #x10000000 #x11000000 +gpuuma-use-cbuf+ 0 16)
                   +gpuuma-act-copy+))
    (gpuuma-chk "clean-page-in-same-window-still-hits"
                (= (gpuuma-plan u #x10005000 #x100 #x10000000 #x11000000 +gpuuma-use-cbuf+ 0 16)
                   +gpuuma-act-hit+))

    ;; 6. Mapping / ownership invalidation drops overlapping imports & clears refused/front state
    (let ((dc (gpuuma-invalidate u #x10000000 #x400000)))
      (declare (type u32 dc))
      (gpuuma-chk "invalidate-drops-1" (= dc 1))
      (gpuuma-chk "invalidate-wait-submit-16" (= (gu-wait-submit u) 16))
      (gpuuma-chk "invalidate-active-0" (= (gu-active-count u) 0))
      (gpuuma-chk "invalidate-clears-front" (= (gpuuma-front-page-p u #x10004000 #x100) 0)))
    (gpuuma-invalidate u #x20000000 #x200000)
    (gpuuma-chk "invalidate-clears-refused"
                (= (gpuuma-plan u #x20002000 #x1000 #x20000000 #x21000000 +gpuuma-use-input+ 0 17)
                   +gpuuma-act-import+))

    ;; 7. Idle expiry at +600 presents
    (gpuuma-reset u)
    (gpuuma-commit u #x30000000 #x200000 #xCAFE0001 20)
    (dotimes (f 599)
      (gpuuma-chk "not-expired-before-600" (= (gpuuma-advance-present u) 0)))
    (gpuuma-chk "expired-at-600" (= (gpuuma-advance-present u) 1))
    (gpuuma-chk "expired-active-0" (= (gu-active-count u) 0))

    ;; 8. Bounded 512-entry capacity with LRU eviction
    (gpuuma-reset u)
    (dotimes (k +gpuuma-max+)
      (let ((base (+ #x40000000 (* (the u64 k) #x200000))))
        (declare (type u64 base))
        (gpuuma-commit u base #x200000 (+ #x1000 k) (+ 100 k))))
    (gpuuma-chk "cap-512-active" (= (gu-active-count u) +gpuuma-max+))
    ;; Touch slot 0 so slot 1 becomes oldest LRU
    (gpuuma-lookup u #x40000000 #x1000 2 999)
    ;; 513th import evicts slot 1 (#x40200000, handle #x1001)
    (gpuuma-commit u #x80000000 #x200000 #x2000 1000)
    (gpuuma-chk "cap-stays-512" (= (gu-active-count u) +gpuuma-max+))
    (gpuuma-chk "lru-evicted-1" (= (gu-drop-count u) 1))
    (gpuuma-chk "lru-victim-is-slot1" (= (aref (gu-drop-handle u) 0) #x1001))

    ;; 9. Front-page hash table tombstone compaction (>4096 insert+invalidate cycles)
    (gpuuma-configure u +gpuuma-model-uma+ +gpuuma-mode-auto+ 4096 0 +gpuuma-default-copy-ns-mib+)
    (gpuuma-reset u)
    (dotimes (k 4500)
      (let ((a (+ #x50000000 (* (the u64 k) 4096))))
        (declare (type u64 a))
        (gpuuma-note-front-write u a 4096)
        (gpuuma-invalidate u a 4096)))
    (gpuuma-note-front-write u #x60000000 4096)
    (gpuuma-chk "tombstone-compacted-live-lookup"
                (= (gpuuma-front-page-p u #x60000000 4096) 1))
    (gpuuma-chk "tombstone-compacted-plan-copies"
                (= (gpuuma-plan u #x60000000 4096 #x60000000 #x61000000 +gpuuma-use-cbuf+ 0 2000)
                   +gpuuma-act-copy+))

    ;; 10. u64 wrap-around safety near #xFFFFFFFFFFFFFFFF (eval + C99 lowered)
    (gpuuma-configure u +gpuuma-model-uma+ +gpuuma-mode-auto+ 4096 0 +gpuuma-default-copy-ns-mib+)
    (gpuuma-reset u)
    (gpuuma-chk "wrap-plan-addr-plus-size-copies"
                (= (gpuuma-plan u #xFFFFFFFFFFFFF000 #x2000 #xFFFFFFFF00000000 #xFFFFFFFFFFFFFFFF
                                +gpuuma-use-input+ 0 2001)
                   +gpuuma-act-copy+))
    (gpuuma-chk "wrap-plan-near-top-2m-no-overflow"
                (= (gpuuma-plan u #xFFFFFFFFFFF00000 #x1000 #xFFFFFFFFFFE00000 #xFFFFFFFFFFFFF000
                                +gpuuma-use-input+ 0 2002)
                   +gpuuma-act-import+))
    (gpuuma-chk "wrap-plan-top-clipped-base" (= (gu-plan-base u) #xFFFFFFFFFFE00000))
    (gpuuma-chk "wrap-plan-top-clipped-size" (= (gu-plan-size u) #x1FF000))
    (gpuuma-chk "wrap-front-page-no-overflow"
                (= (gpuuma-front-page-p u #xFFFFFFFFFFFFF000 #x2000) 0))
    (gpuuma-configure u +gpuuma-model-uma-dear+ +gpuuma-mode-auto+ 4096
                      +gpuuma-dear-submit-ns-mib+ +gpuuma-default-copy-ns-mib+)
    (gpuuma-chk "wrap-import-loses-huge-saturates"
                (= (gpuuma-import-loses-p u #xFFFFFFFFFFFFFF00 #x100000000 #x100000) 1))

    ;; 11. Bulk front-end write (>512 pages / >2 MiB) retires overlapping imports & copies all pages
    (gpuuma-configure u +gpuuma-model-uma+ +gpuuma-mode-auto+ 4096 0 +gpuuma-default-copy-ns-mib+)
    (gpuuma-reset u)
    (gpuuma-commit u #x70000000 #x200000 #xDEAD0001 3001)
    (gpuuma-commit u #x70200000 #x200000 #xDEAD0002 3002)
    (let ((wsub (gpuuma-note-front-write u #x70000000 #x300000)))
      (declare (type u64 wsub))
      (gpuuma-chk "bulk-front-write-returns-max-submit" (= wsub 3002))
      (gpuuma-chk "bulk-front-write-retires-both-imports" (= (gu-drop-count u) 2))
      (gpuuma-chk "bulk-front-write-active-0" (= (gu-active-count u) 0))
      (gpuuma-chk "bulk-front-write-page-600-marked"
                  (= (gpuuma-front-page-p u (+ #x70000000 (* 600 4096)) 4096) 1))
      (gpuuma-chk "bulk-front-write-page-600-copies"
                  (= (gpuuma-plan u (+ #x70000000 (* 600 4096)) 4096
                                  #x70000000 #x71000000 +gpuuma-use-cbuf+ 0 3003)
                     +gpuuma-act-copy+)))
    (gpuuma-invalidate u #x70000000 #x300000)
    (gpuuma-chk "bulk-front-write-cleared-by-invalidate"
                (= (gpuuma-front-page-p u (+ #x70000000 (* 600 4096)) 4096) 0)))

  (host-write-string "core_gfx_gpuuma: ok")
  (host-newline)
  nil)

(define-entry main "main" ()
  (test-gpuuma))

(main)
