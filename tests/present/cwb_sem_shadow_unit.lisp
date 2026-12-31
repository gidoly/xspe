;;;; cwb_sem_shadow_unit.lisp - Unit test for NX gpuown / CWB / semaphore shadow:
;;;;   1. NX core:*gpuown* 4 KiB granule (shift 12) + 1-frame base cooldown floor + adaptive backoff,
;;;;      verifying adjacent 4 KiB pages do not share cooldown (unlike the old 64 KiB granule).
;;;;   2. Maxwell GPU semaphore shadow table: EQ & wrapping ACQ_GEQ hits, plus strict invalidation on
;;;;      mx-wrote, mx-before-cb-write, PA range (gpuown/CPU write), GMMU remap/unmap, and maxwell-reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *csu-fail* 0)
(defvar *csu-flush-calls* 0)
(defvar *csu-last-caller* 0)
(defvar *csu-rel-calls* 0)
(defvar *csu-events* nil)
(defvar *csu-try-ret* 1)
(defvar *csu-w32-hits* 0)

(defvar *csu-flushing* 0)
(declaim (type (unsigned-byte 8) *csu-flushing*))
(defmacro csu-valid-va-p (addr) `(/= (isel:mxgfx-valid-va-p ,addr) 0))

(define-mx-async-cwb-backend
  :enqueue-fn present:present-vk-enqueue-win-wb-marked
  :after-flush-form (setq present::*present-vk-flushing-wb* 0)
  :timeline-submitted-fn present:present-vk-timeline-submitted
  :timeline-completed-fn present:present-vk-timeline-completed
  :wait-timeline-fn present:present-vk-wait-timeline
  :wb-cap-form core:*gfx-writeback-chunk*
  :wb-to-wmem-fn present:host-vkp-wb-to-wmem
  :flushing-var *csu-flushing*
  :valid-va-fn csu-valid-va-p)

(defun csu-check (name ok)
  (unless ok
    (setq *csu-fail* (+ *csu-fail* 1))
    (format t "FAIL: ~A~%" name))
  nil)

(defun run-cwb-sem-shadow-unit ()
  ;; 1. 4 KiB gpuown granule & 1-frame base cooldown floor (adaptive backoff handles hot pages)
  (core:gpuown-reset core:*gpuown*)
  (mx-gpuown-init-page-size)
  (csu-check "granule-shift=12" (= (core:go-granule-shift core:*gpuown*) 12))
  (csu-check "asked-cooldown=1" (= (core:go-asked-cooldown core:*gpuown*) 1))
  (csu-check "wrote-cooldown=1" (= (core:go-wrote-cooldown core:*gpuown*) 1))
  ;; Touch page 0x100000 (4 KiB): page 0x100000 enters cooldown, adjacent 4 KiB page 0x101000 does NOT.
  (core:gpuown-begin core:*gpuown* #x100000 #x1000 1 0 1)
  (core:gpuown-touch core:*gpuown* #x100000 #x1000 0)
  (csu-check "page0-in-cooldown" (= (core:gpuown-granule-cooldown-p core:*gpuown* #x100000 #x1000) 1))
  (csu-check "page1-not-in-cooldown" (= (core:gpuown-granule-cooldown-p core:*gpuown* #x101000 #x1000) 0))
  ;; Advance 1 present -> 1-frame base cooldown expires.
  (core:gpuown-advance-present core:*gpuown*)
  (csu-check "page0-cooldown-expired" (= (core:gpuown-granule-cooldown-p core:*gpuown* #x100000 #x1000) 0))
  (core:gpuown-reset core:*gpuown*)

  ;; 2. Maxwell GPU semaphore shadow table + strict invalidation
  (maxwell-reset)
  (gmmu-map #x400000 #x200000 #x10000 0)
  (gmmu-map #x500000 #x210000 #x10000 0)
  (gmmu-map #x600000 #x200000 #x10000 0) ; PA alias of #x400000

  ;; Record 4-byte semaphore at #x400000 = 100
  (csu-check "shadow-live=0" (= *mx-sem-shadow-live* 0))
  (mx-sem-shadow-record #x400000 100 4)
  (csu-check "shadow-live=1" (= *mx-sem-shadow-live* 1))
  (csu-check "shadow-eq-hit" (mx-sem-shadow-met-p #x400000 100 0))
  (csu-check "shadow-eq-miss" (not (mx-sem-shadow-met-p #x400000 101 0)))
  (csu-check "shadow-geq-hit" (mx-sem-shadow-met-p #x400000 99 1))
  (csu-check "shadow-geq-miss" (not (mx-sem-shadow-met-p #x400000 101 1)))
  (csu-check "shadow-hits>=2" (>= *mx-sem-shadow-hits* 2))

  ;; PA-alias invalidation via GVA #x600000 (aliased to PA #x200000)
  (mx-sem-shadow-invalidate-range #x600000 4)
  (csu-check "inval-pa-alias-gva" (not (mx-sem-shadow-met-p #x400000 100 0)))
  (csu-check "shadow-live=0-after-alias" (= *mx-sem-shadow-live* 0))

  ;; Co-page gpuown-trapped check for 1-sided upload-to-cwb safety
  (core:gpuown-reset core:*gpuown*)
  (mx-gpuown-init-page-size)
  (core:gpuown-begin core:*gpuown* #x200000 #x1000 1 0 1)
  (csu-check "trapped-copage=1" (= (mx-gpuown-gva-trapped-p #x400800 64) 1))
  (csu-check "untrapped-page=0" (= (mx-gpuown-gva-trapped-p #x500000 64) 0))
  (core:gpuown-reset core:*gpuown*)

  ;; Wrapping ACQ_GEQ across 0xFFFFFFFF -> 0
  (mx-sem-shadow-record #x400000 5 4)
  (csu-check "shadow-geq-wrap-hit" (mx-sem-shadow-met-p #x400000 #xFFFFFFF0 1))
  (csu-check "shadow-geq-wrap-miss" (not (mx-sem-shadow-met-p #x400000 #x7FFFFFF0 1)))

  ;; Invalidation on mx-wrote (overlapping range)
  (mx-wrote #x400000 4)
  (csu-check "inval-mx-wrote" (not (mx-sem-shadow-met-p #x400000 5 0)))

  ;; Invalidation on mx-before-cb-write (partial overlap with 16-byte semaphore)
  (mx-sem-shadow-record #x400000 77 16)
  (csu-check "shadow-16b-hit" (mx-sem-shadow-met-p #x400000 77 0))
  (mx-before-cb-write #x400008 4)
  (csu-check "inval-cb-write" (not (mx-sem-shadow-met-p #x400000 77 0)))

  ;; Invalidation on PA range (gpuown land / CPU write to aliased PA)
  (mx-sem-shadow-record #x400000 88 4)
  (mx-gpuown-note-landed #x200000 #x1000)
  (csu-check "inval-pa-land" (not (mx-sem-shadow-met-p #x400000 88 0)))

  ;; Invalidation on GMMU remap (PA changes)
  (mx-sem-shadow-record #x500000 99 4)
  (csu-check "shadow-before-remap" (mx-sem-shadow-met-p #x500000 99 0))
  (gmmu-map #x500000 #x220000 #x10000 0)
  (csu-check "inval-gmmu-remap" (not (mx-sem-shadow-met-p #x500000 99 0)))

  ;; Invalidation on maxwell-reset
  (mx-sem-shadow-record #x500000 123 4)
  (csu-check "shadow-before-reset" (mx-sem-shadow-met-p #x500000 123 0))
  (maxwell-reset)
  (csu-check "inval-maxwell-reset" (not (mx-sem-shadow-met-p #x500000 123 0)))

  ;; 3. mx-wrote-reconcile-comp-wb (shared VK + DX12 mx-wrote CWB prune path):
  ;;    full-cover prune -> zero flush + shadow invalidation + gpuown release;
  ;;    mixed full-cover + partial overlap -> shadow invalidated, partial flush runs, then pruned gpuown guard released.
  (let ((orig-rel-pruned (symbol-function 'mx-gpuown-cwb-release-pruned-range)))
    (unwind-protect
        (progn
          (setq *csu-flush-calls* 0
                *csu-last-caller* 0
                *csu-rel-calls* 0
                *csu-events* nil)
          (setf (symbol-function 'mx-gpuown-cwb-release-pruned-range)
                (lambda (gva bytes)
                  (declare (ignore gva bytes))
                  (setq *csu-rel-calls* (+ *csu-rel-calls* 1))
                  (push :rel-pruned *csu-events*)
                  nil))
          ;; 3A: Full-cover overwrite -> pruned, zero flush, shadow invalidated, gpuown release called.
          (gmmu-map #x400000 #x200000 #x10000 0)
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400000 64 0)
          (mx-sem-shadow-record #x400000 55 4)
          (mx-wrote-reconcile-comp-wb #x400000 64
            (progn (setq *csu-flush-calls* (+ *csu-flush-calls* 1) *csu-last-caller* 13)
                   (push :flush-partial *csu-events*)))
          (csu-check "mx-wrote-full-cover-pruned" (= (present:gfx-win-wb-count) 0))
          (csu-check "mx-wrote-full-cover-zero-flush" (= *csu-flush-calls* 0))
          (csu-check "mx-wrote-full-cover-shadow-inval" (not (mx-sem-shadow-met-p #x400000 55 0)))
          (csu-check "mx-wrote-full-cover-gpuown-rel" (= *csu-rel-calls* 1))
          ;; 3B: Full cover of window 0 + partial overlap of window 1 -> window 0 pruned, shadow invalidated,
          ;;     partial flush runs with caller 13, THEN gpuown release runs so window 0's guard is not leaked.
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400000 64 0)
          (present:gfx-win-wb-record #x400020 128 64)
          (mx-sem-shadow-record #x400000 66 4)
          (setq *csu-flush-calls* 0 *csu-last-caller* 0 *csu-rel-calls* 0 *csu-events* nil)
          (mx-wrote-reconcile-comp-wb #x400000 64
            (progn (setq *csu-flush-calls* (+ *csu-flush-calls* 1) *csu-last-caller* 13)
                   (push :flush-partial *csu-events*)))
          (csu-check "mx-wrote-mixed-pruned-one" (= (present:gfx-win-wb-count) 1))
          (csu-check "mx-wrote-mixed-shadow-inval" (not (mx-sem-shadow-met-p #x400000 66 0)))
          (csu-check "mx-wrote-mixed-partial-flush" (= *csu-flush-calls* 1))
          (csu-check "mx-wrote-mixed-caller-13" (= *csu-last-caller* 13))
          (csu-check "mx-wrote-mixed-rel-after-flush" (= *csu-rel-calls* 1))
          (csu-check "mx-wrote-mixed-order" (equal (nreverse *csu-events*) '(:flush-partial :rel-pruned)))
          (present:gfx-win-wb-reset)
          ;; 3C: mx-i2m-flush dispatch: 1D contiguous linear calls mx-wrote-dense (prunes CWB),
          ;;     while 2D pitch hull (pitch > len, lines > 1) calls mx-wrote (does NOT prune CWB in gap).
          (let ((orig-wrote (symbol-function 'mx-wrote))
                (orig-dense (symbol-function 'mx-wrote-dense)))
            (unwind-protect
                (progn
                  (setf (symbol-function 'mx-wrote)
                        (lambda (gva bytes)
                          (declare (ignore gva bytes))
                          (push :mx-wrote *csu-events*)
                          nil))
                  (setf (symbol-function 'mx-wrote-dense)
                        (lambda (gva bytes)
                          (push :mx-wrote-dense *csu-events*)
                          (mx-wrote-reconcile-comp-wb gva bytes
                            (push :dense-flush *csu-events*))
                          nil))
                  ;; 1D contiguous linear I2M: len=64, size=64, pitch=64, linear=1 -> mx-wrote-dense prunes window.
                  (present:gfx-win-wb-reset)
                  (present:gfx-win-wb-record #x400000 64 0)
                  (setq *csu-events* nil *mx-i2m-pending* 1)
                  (setf (aref *mx-i2m-linear* 0) 1
                        (aref *mx-i2m-len* 0) 64
                        (aref *mx-i2m-size* 0) 64
                        (aref *mx-i2m-pitch* 0) 64
                        (aref *mx-i2m-wlo* 0) #x400000
                        (aref *mx-i2m-whi* 0) #x400040
                        (aref *mx-i2m-wact* 0) 1)
                  (mx-i2m-flush 0)
                  (csu-check "i2m-1d-dense-pruned" (= (present:gfx-win-wb-count) 0))
                  (csu-check "i2m-1d-dense-order" (equal (nreverse *csu-events*) '(:mx-wrote-dense :rel-pruned)))
                  ;; 2D pitch I2M hull: len=16, lines=2 (size=32), pitch=64, linear=1 -> calls mx-wrote, window in gap NOT pruned!
                  (present:gfx-win-wb-reset)
                  (present:gfx-win-wb-record #x400010 32 0)
                  (setq *csu-events* nil *mx-i2m-pending* 1)
                  (setf (aref *mx-i2m-linear* 0) 1
                        (aref *mx-i2m-len* 0) 16
                        (aref *mx-i2m-size* 0) 32
                        (aref *mx-i2m-pitch* 0) 64
                        (aref *mx-i2m-wlo* 0) #x400000
                        (aref *mx-i2m-whi* 0) #x400050
                        (aref *mx-i2m-wact* 0) 1)
                  (mx-i2m-flush 0)
                  (csu-check "i2m-2d-pitch-preserved" (= (present:gfx-win-wb-count) 1))
                  (csu-check "i2m-2d-pitch-calls-mx-wrote" (equal (nreverse *csu-events*) '(:mx-wrote)))
                  (present:gfx-win-wb-reset))
              (setf (symbol-function 'mx-wrote) orig-wrote
                    (symbol-function 'mx-wrote-dense) orig-dense))))
      (setf (symbol-function 'mx-gpuown-cwb-release-pruned-range) orig-rel-pruned)))

  ;; 4. Async semaphore release ordering: zpass-flush + i2m-flush-all BEFORE mx-try-gpu-semaphore,
  ;;    zero mx-flush-targets on GPU hit, and mx-flush-targets + CPU write on fallback.
  (let ((orig-zpass (symbol-function 'mx-zpass-flush))
        (orig-i2m (symbol-function 'mx-i2m-flush-all))
        (orig-try (symbol-function 'mx-try-gpu-semaphore))
        (orig-ft (symbol-function 'mx-flush-targets))
        (orig-bsw (symbol-function 'mx-before-sem-write))
        (orig-w32 (symbol-function 'mx-write32)))
    (unwind-protect
        (progn
          (setf (symbol-function 'mx-zpass-flush)
                (lambda () (push :zpass *csu-events*) nil))
          (setf (symbol-function 'mx-i2m-flush-all)
                (lambda () (push :i2m *csu-events*) nil))
          (setf (symbol-function 'mx-try-gpu-semaphore)
                (lambda (a lo hi four)
                  (declare (ignore a lo hi four))
                  (push :try-sem *csu-events*)
                  *csu-try-ret*))
          (setf (symbol-function 'mx-flush-targets)
                (lambda () (push :flush-targets *csu-events*) nil))
          (setf (symbol-function 'mx-before-sem-write)
                (lambda (gva bytes) (declare (ignore gva bytes)) (push :before-sem-write *csu-events*) nil))
          (setf (symbol-function 'mx-write32)
                (lambda (a v) (declare (ignore a v)) (setq *csu-w32-hits* (+ *csu-w32-hits* 1)) nil))
          ;; 4A: mx-report-semaphore RELEASE (GPU hit -> no flush-targets, zpass+i2m before try-sem)
          (setq *csu-events* nil *csu-try-ret* 1 *csu-w32-hits* 0)
          (mx-report-semaphore 0 0 #x400000 42 (ash 1 28))
          (csu-check "report-rel-gpu-order" (equal (nreverse *csu-events*) '(:zpass :i2m :try-sem)))
          (csu-check "report-rel-gpu-no-w32" (= *csu-w32-hits* 0))
          ;; 4B: mx-report-semaphore RELEASE (fallback -> flush-targets after try-sem + CPU write)
          (setq *csu-events* nil *csu-try-ret* 0 *csu-w32-hits* 0)
          (mx-report-semaphore 0 0 #x400000 42 (ash 1 28))
          (csu-check "report-rel-fb-order" (equal (nreverse *csu-events*) '(:zpass :i2m :try-sem :flush-targets :before-sem-write)))
          (csu-check "report-rel-fb-w32" (= *csu-w32-hits* 1))
          ;; 4B2: mx-report-semaphore REPORT-ONLY + REPORT NONE (GPU hit -> no flush-targets)
          (setq *csu-events* nil *csu-try-ret* 1 *csu-w32-hits* 0)
          (mx-report-semaphore 0 0 #x400000 42 (logior 2 (ash 1 28)))
          (csu-check "report-only-gpu-order" (equal (nreverse *csu-events*) '(:zpass :i2m :try-sem)))
          (csu-check "report-only-gpu-no-w32" (= *csu-w32-hits* 0))
          ;; 4C: mx-dma-release (GPU hit -> no flush-targets, zpass+i2m before try-sem)
          (setf (reg-dma 0 set-semaphore-a) 0
                (reg-dma 0 set-semaphore-b) #x400000
                (reg-dma 0 set-semaphore-payload) 77)
          (setq *csu-events* nil *csu-try-ret* 1 *csu-w32-hits* 0)
          (mx-dma-release 0 (mxv :dma launch-dma semaphore-type release-one-word-semaphore))
          (csu-check "dma-rel-gpu-order" (equal (nreverse *csu-events*) '(:zpass :i2m :try-sem)))
          (csu-check "dma-rel-gpu-no-w32" (= *csu-w32-hits* 0))
          ;; 4D: puller mx-semaphore RELEASE (GPU hit -> no flush-targets, zpass+i2m before try-sem)
          (setf (mx-puller 0 +p-semaphore-a+) 0
                (mx-puller 0 +p-semaphore-b+) #x400000
                (mx-puller 0 +p-semaphore-c+) 88)
          (setq *csu-events* nil *csu-try-ret* 1 *csu-w32-hits* 0)
          (mx-semaphore 0 (logior 2 (ash 1 24)) 0)
          (csu-check "puller-rel-gpu-order" (equal (nreverse *csu-events*) '(:zpass :i2m :try-sem)))
          (csu-check "puller-rel-gpu-no-w32" (= *csu-w32-hits* 0))
          ;; 4E: puller mx-semaphore RELEASE (fallback -> flush-targets + before-sem-write + CPU write)
          (setq *csu-events* nil *csu-try-ret* 0 *csu-w32-hits* 0)
          (mx-semaphore 0 (logior 2 (ash 1 24)) 0)
          (csu-check "puller-rel-fb-order" (equal (nreverse *csu-events*) '(:zpass :i2m :try-sem :flush-targets :before-sem-write)))
          (csu-check "puller-rel-fb-w32" (= *csu-w32-hits* 1))
          ;; 4F: mx-i2m-release-sem (GPU hit -> no flush-targets, zpass+i2m before try-sem)
          (setf (aref *mx-i2m-sem-act* 0) 1
                (aref *mx-i2m-sem-addr* 0) #x400000
                (aref *mx-i2m-sem-val* 0) 99
                (aref *mx-i2m-sem-one* 0) 1)
          (setq *csu-events* nil *csu-try-ret* 1 *csu-w32-hits* 0)
          (mx-i2m-release-sem 0)
          (csu-check "i2m-rel-gpu-order" (equal (nreverse *csu-events*) '(:zpass :i2m :try-sem)))
          (csu-check "i2m-rel-gpu-no-w32" (= *csu-w32-hits* 0))
          ;; 4G: mx-i2m-release-sem (fallback -> flush-targets + before-sem-write + CPU write)
          (setf (aref *mx-i2m-sem-act* 0) 1
                (aref *mx-i2m-sem-addr* 0) #x400000
                (aref *mx-i2m-sem-val* 0) 99
                (aref *mx-i2m-sem-one* 0) 1)
          (setq *csu-events* nil *csu-try-ret* 0 *csu-w32-hits* 0)
          (mx-i2m-release-sem 0)
          (csu-check "i2m-rel-fb-order" (equal (nreverse *csu-events*) '(:zpass :i2m :try-sem :flush-targets :before-sem-write)))
          (csu-check "i2m-rel-fb-w32" (= *csu-w32-hits* 1))
          ;; 4H: mx-sem-exec RELEASE (GA10F path: GPU hit -> no flush-targets; fallback -> flush-targets + CPU write)
          (setq *csu-events* nil *csu-try-ret* 1 *csu-w32-hits* 0)
          (mx-sem-exec 0 0 #x400000 55 0 0 1 0 0 nil 0 t 0 0)
          (csu-check "sem-exec-gpu-order" (equal (nreverse *csu-events*) '(:zpass :i2m :try-sem)))
          (csu-check "sem-exec-gpu-no-w32" (= *csu-w32-hits* 0))
          (setq *csu-events* nil *csu-try-ret* 0 *csu-w32-hits* 0)
          (mx-sem-exec 0 0 #x400000 55 0 0 1 0 0 nil 0 t 0 0)
          (csu-check "sem-exec-fb-order" (equal (nreverse *csu-events*) '(:zpass :i2m :try-sem :flush-targets :before-sem-write)))
          (csu-check "sem-exec-fb-w32" (= *csu-w32-hits* 1)))
      (setf (symbol-function 'mx-zpass-flush) orig-zpass
            (symbol-function 'mx-i2m-flush-all) orig-i2m
            (symbol-function 'mx-try-gpu-semaphore) orig-try
            (symbol-function 'mx-flush-targets) orig-ft
            (symbol-function 'mx-before-sem-write) orig-bsw
            (symbol-function 'mx-write32) orig-w32)))

  ;; 5. GPU-resident dirty RT protection check + stale displaced CWB slot reaping.
  (let ((orig-guard (symbol-function 'mx-gpuown-guard-span))
        (orig-trap *mx-gpuown-trap-enabled*)
        (orig-cwb *mx-gpuown-cwb-enabled*))
    (unwind-protect
        (progn
          (setf (symbol-function 'mx-gpuown-guard-span)
                (lambda (pa span on) (declare (ignore pa span on)) 0))
          ;; 5A: Dirty GPU-resident RT allows mx-gpuown-non-resident-rts-protected-p & mx-gpuown-try-protect-all -> 1;
          ;;     dirty non-resident unowned RT returns 0.
          (present:rtcache-reset)
          (present:gfx-win-wb-reset)
          (core:gpuown-reset core:*gpuown*)
          (mx-gpu-resident-reset)
          (mx-gpuown-init-page-size)
          (let ((rc present:*rtcache*))
            (setf (aref (present:rtc-image rc) 0) 1
                  (aref (present:rtc-address rc) 0) #x400000
                  (aref (present:rtc-span-bytes rc) 0) #x1000
                  (aref (present:rtc-dirty rc) 0) 1
                  (aref (core::rtc-owned rc) 0) 0)
            (core::rtcache-dirty-add rc 0)
            (mx-gpu-resident-add #x400000 #x1000)
            (setq *mx-gpuown-trap-enabled* 0 *mx-gpuown-cwb-enabled* 1)
            (csu-check "resident-rt-protected=1" (= (mx-gpuown-non-resident-rts-protected-p) 1))
            (csu-check "resident-rt-protect-all=1" (= (mx-gpuown-try-protect-all) 1))
            ;; Remove GPU-resident status -> non-resident unowned dirty RT must be rejected (0).
            (mx-gpu-resident-reset)
            (csu-check "non-resident-rt-protected=0" (= (mx-gpuown-non-resident-rts-protected-p) 0))
            (csu-check "non-resident-rt-protect-all=0" (= (mx-gpuown-try-protect-all) 0)))
          (present:rtcache-reset)

          ;; 5B: Stale displaced CWB slot in *mx-gpuown-cwb-pa* is reaped cleanly instead of leaking/fail-overlap.
          (maxwell-reset)
          (gmmu-map #x400000 #x200000 #x10000 0)
          (gmmu-map #x410000 #x220000 #x10000 0)
          (core:gpuown-reset core:*gpuown*)
          (mx-gpuown-init-page-size)
          (mx-gpuown-cwb-fail-reset)
          (setq *mx-gpuown-cwb-enabled* 1)
          ;; Single-run stale slot at index 0 (not present in core:*gpuown*): must be reaped & reused cleanly.
          (setf (aref *mx-gpuown-cwb-gva* 0) #x400000
                (aref *mx-gpuown-cwb-span* 0) #x1000
                (aref *mx-gpuown-cwb-pa* 0) #x200000)
          (csu-check "stale-cwb-single-reap-arm=1" (= (mx-gpuown-cwb-try-arm #x400000 #x1000) 1))
          (csu-check "stale-cwb-single-no-overlap-fail" (= *mx-gpuown-cwb-fail-overlap* 0))
          ;; Multi-run pre-check: seed stale conflicting slot 1 (same PA #x220000, different GVA, not in core:*gpuown*).
          (core:gpuown-reset core:*gpuown*)
          (mx-gpuown-init-page-size)
          (mx-gpuown-cwb-fail-reset)
          (setf (aref *mx-gpuown-cwb-gva* 1) #x900000
                (aref *mx-gpuown-cwb-span* 1) #x1000
                (aref *mx-gpuown-cwb-pa* 1) #x220000)
          ;; Multi-run span covering #x40F000..#x411000 (2 discontiguous PA runs: #x20F000 and #x220000).
          (csu-check "stale-cwb-multi-reap-arm=1" (= (mx-gpuown-cwb-try-arm #x40F000 #x2000) 1))
          (csu-check "stale-cwb-multi-no-overlap-fail" (= *mx-gpuown-cwb-fail-overlap* 0))
          ;; 5C: Partially displaced (trimmed/split) live CWB slot must NOT be reaped.
          (core:gpuown-reset core:*gpuown*)
          (mx-gpuown-release-all)
          (mx-gpuown-init-page-size)
          (mx-gpuown-cwb-fail-reset)
          (csu-check "partial-disp-arm-orig=1" (= (mx-gpuown-cwb-try-arm #x400000 #x2000) 1))
          (csu-check "partial-disp-slot0-pa" (= (aref *mx-gpuown-cwb-pa* 0) #x200000))
          ;; Displace first page (#x200000..#x201000) with RT resource 0, leaving #x201000..#x202000 live in CWB slot 0.
          (core:gpuown-begin core:*gpuown* #x200000 #x1000 0 0 99)
          (csu-check "partial-disp-resource-live=1" (= (mx-gpuown-cwb-resource-live-p core:*gpuown* 0) 1))
          ;; Single-run re-arm at #x400000 must NOT reap slot 0 (allocates fresh slot 1 instead).
          (csu-check "partial-disp-single-rearm=1" (= (mx-gpuown-cwb-try-arm #x400000 #x1000) 1))
          (csu-check "partial-disp-slot0-preserved" (= (aref *mx-gpuown-cwb-pa* 0) #x200000))
          ;; Multi-run overlapping partially displaced slot 0 must NOT reap slot 0 and must fail-overlap.
          (mx-gpuown-cwb-fail-reset)
          (csu-check "partial-disp-multi-reject=0" (= (mx-gpuown-cwb-try-arm #x400000 #x12000) 0))
          (csu-check "partial-disp-multi-overlap-fail" (> *mx-gpuown-cwb-fail-overlap* 0))
          (csu-check "partial-disp-slot0-still-preserved" (= (aref *mx-gpuown-cwb-pa* 0) #x200000))
          ;; 5D: 1..3-byte CWB run adjacent to another owner must NOT be falsely reaped (lookup width=1).
          (mx-gpuown-release-all)
          (mx-gpuown-init-page-size)
          (mx-gpuown-cwb-fail-reset)
          (core:gpuown-begin core:*gpuown* #x200000 2 (+ +mx-gpuown-cwb-base+ 0) 0 100)
          (core:gpuown-begin core:*gpuown* #x200002 4 0 0 101)
          (setf (aref *mx-gpuown-cwb-gva* 0) #x400000
                (aref *mx-gpuown-cwb-span* 0) 2
                (aref *mx-gpuown-cwb-pa* 0) #x200000)
          (csu-check "small-2b-adj-hit=1" (= (mx-gpuown-cwb-try-arm #x400000 2) 1))
          (csu-check "small-2b-adj-not-reaped" (= (aref *mx-gpuown-cwb-pa* 0) #x200000))
          ;; 5E: Full-table dead stale reaping increments free-cnt in multi-run so arm succeeds without fail-cap.
          (mx-gpuown-release-all)
          (mx-gpuown-init-page-size)
          (mx-gpuown-cwb-fail-reset)
          (dotimes (c +mx-gpuown-cwb-cap+)
            (setf (aref *mx-gpuown-cwb-gva* c) (+ #x800000 (* c #x1000))
                  (aref *mx-gpuown-cwb-span* c) #x1000
                  (aref *mx-gpuown-cwb-pa* c) (+ #x300000 (* c #x1000))))
          (csu-check "full-table-multi-reap-arm=1" (= (mx-gpuown-cwb-try-arm #x40F000 #x2000) 1))
          (csu-check "full-table-multi-no-cap-fail" (= *mx-gpuown-cwb-fail-cap* 0))
          ;; 5F: mx-gpuown-cwb-snap-rollback rolls back a slot reused after reaping a dead stale entry.
          (mx-gpuown-release-all)
          (mx-gpuown-init-page-size)
          (mx-gpuown-cwb-fail-reset)
          (setf (aref *mx-gpuown-cwb-gva* 0) #x400000
                (aref *mx-gpuown-cwb-span* 0) #x1000
                (aref *mx-gpuown-cwb-pa* 0) #x200000)
          (mx-gpuown-cwb-snap-take)
          (csu-check "snap-reap-reuse-arm=1" (= (mx-gpuown-cwb-try-arm #x400000 #x1000) 1))
          (csu-check "snap-reap-reuse-slot0" (= (aref *mx-gpuown-cwb-pa* 0) #x200000))
          (mx-gpuown-cwb-snap-rollback)
          (csu-check "snap-reap-rolled-back" (= (aref *mx-gpuown-cwb-pa* 0) 0))
          (mx-gpuown-release-all)

          ;; 6. mx-gpuown-before-cwb-copy: disarms sibling RT + CWB + PA-aliased multi-page guards before memcpy.
          (maxwell-reset)
          (gmmu-map #x400000 #x200000 #x10000 0)
          (gmmu-map #x410000 #x220000 #x10000 0)
          (gmmu-map #x500000 #x220000 #x10000 0) ; PA alias of #x410000
          (gmmu-map #x600000 #x250000 #x10000 0) ; disjoint untouched page
          (present:rtcache-reset)
          (mx-gpuown-release-all)
          (mx-gpuown-init-page-size)
          (setq *mx-gpuown-trap-enabled* 1 *mx-gpuown-cwb-enabled* 1)
          ;; Arm RT slot 0 at #x40F000 (PA #x20F000), CWB slot 0 at PA-aliased #x500000 (PA #x220000),
          ;; and disjoint RT slot 1 at #x600000 (PA #x250000).
          (let ((rc present:*rtcache*))
            (setf (aref (present:rtc-image rc) 0) 1
                  (aref (present:rtc-address rc) 0) #x40F000
                  (aref (present:rtc-span-bytes rc) 0) #x1000
                  (aref (present:rtc-image rc) 1) 2
                  (aref (present:rtc-address rc) 1) #x600000
                  (aref (present:rtc-span-bytes rc) 1) #x1000))
          (csu-check "cwb-copy-arm-rt0=1" (= (mx-gpuown-arm 0 #x40F000 #x1000) 1))
          (csu-check "cwb-copy-arm-rt1=1" (= (mx-gpuown-arm 1 #x600000 #x1000) 1))
          (csu-check "cwb-copy-arm-cwb0=1" (= (mx-gpuown-cwb-try-arm #x500000 #x1000) 1))
          ;; Disarm multi-page discontiguous CWB copy range #x40F000..#x411000 (PAs #x20F000 + #x220000).
          ;; Verify non-reentrancy in Pass 1 (0 mx-before-read calls), unguarding, and Pass-2 sibling flush drain.
          (let ((orig-br (symbol-function 'mx-before-read))
                (sib-base *mx-gpuown-cwb-sib-top*))
            (unwind-protect
                (progn
                  (setq *csu-events* nil)
                  (setf (symbol-function 'mx-before-read)
                        (lambda (gva bytes)
                          (push (list gva bytes) *csu-events*)
                          nil))
                  (mx-gpuown-before-cwb-copy #x40F000 #x2000)
                  (csu-check "cwb-copy-non-reentrant-pass1" (null *csu-events*))
                  (csu-check "cwb-copy-pa0-untrapped" (= (core:gpuown-trapped-p core:*gpuown* #x20F000 #x1000) 0))
                  (csu-check "cwb-copy-pa1-untrapped" (= (core:gpuown-trapped-p core:*gpuown* #x220000 #x1000) 0))
                  (csu-check "cwb-copy-rt0-cleared" (= (aref *mx-gpuown-pa* 0) 0))
                  (csu-check "cwb-copy-rt0-unowned" (= (aref (core::rtc-owned present:*rtcache*) 0) 0))
                  (csu-check "cwb-copy-cwb0-cleared" (= (aref *mx-gpuown-cwb-pa* 0) 0))
                  (csu-check "cwb-copy-disjoint-rt1-kept" (= (core:gpuown-trapped-p core:*gpuown* #x250000 #x1000) 1))
                  (csu-check "cwb-copy-sibs-recorded" (= (- *mx-gpuown-cwb-sib-top* sib-base) 2))
                  (mx-gpuown-flush-disarmed-siblings sib-base)
                  (csu-check "cwb-copy-sibs-drained-top" (= *mx-gpuown-cwb-sib-top* sib-base))
                  (csu-check "cwb-copy-sibs-flushed"
                             (equal (nreverse *csu-events*) '((#x40F000 #x1000) (#x500000 #x1000)))))
              (setf (symbol-function 'mx-before-read) orig-br)))
          (mx-gpuown-release-all)
          (present:rtcache-reset)

          ;; 7. Adaptive per-granule cooldown: 1 -> 4 -> 16 -> 64 -> 256 escalation + quiet decay back to 1.
          (core:gpuown-reset core:*gpuown*)
          (mx-gpuown-init-page-size)
          (mx-gpuown-adaptive-cool-reset)
          (csu-check "acool-cold=0" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 0))
          ;; Fault 1 + duplicate same-present (el == 0) faults -> stays at win=1 (never multi-escalates!)
          (mx-gpuown-adaptive-cool-record #x300000 #x1000)
          (mx-gpuown-adaptive-cool-record #x300000 #x1000)
          (mx-gpuown-adaptive-cool-record #x300000 #x1000)
          (csu-check "acool-lvl0-active" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 1))
          (csu-check "acool-adj-cold" (= (mx-gpuown-adaptive-cooldown-p #x301000 #x1000) 0))
          (core:gpuown-advance-present core:*gpuown*)
          (csu-check "acool-lvl0-expired" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 0))
          ;; Fault 2 (rapid thrash) -> win=4 (active at +3, expired at +4)
          (mx-gpuown-adaptive-cool-record #x300000 #x1000)
          (dotimes (k 3) (core:gpuown-advance-present core:*gpuown*))
          (csu-check "acool-lvl1-active-3" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 1))
          (core:gpuown-advance-present core:*gpuown*)
          (csu-check "acool-lvl1-expired-4" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 0))
          ;; Fault 3 -> win=16
          (mx-gpuown-adaptive-cool-record #x300000 #x1000)
          (dotimes (k 15) (core:gpuown-advance-present core:*gpuown*))
          (csu-check "acool-lvl2-active-15" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 1))
          (core:gpuown-advance-present core:*gpuown*)
          (csu-check "acool-lvl2-expired-16" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 0))
          ;; Fault 4 -> win=64
          (mx-gpuown-adaptive-cool-record #x300000 #x1000)
          (dotimes (k 63) (core:gpuown-advance-present core:*gpuown*))
          (csu-check "acool-lvl3-active-63" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 1))
          (core:gpuown-advance-present core:*gpuown*)
          (csu-check "acool-lvl3-expired-64" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 0))
          ;; Fault 5 -> win=256 (clamped max)
          (mx-gpuown-adaptive-cool-record #x300000 #x1000)
          (dotimes (k 255) (core:gpuown-advance-present core:*gpuown*))
          (csu-check "acool-lvl4-active-255" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 1))
          (core:gpuown-advance-present core:*gpuown*)
          (csu-check "acool-lvl4-expired-256" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 0))
          ;; Quiet decay: advance 700 quiet presents (512+128+32+8=680) -> decays 256->64->16->4->1.
          (dotimes (k 700) (core:gpuown-advance-present core:*gpuown*))
          (csu-check "acool-decayed-ready" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 0))
          ;; New fault after full quiet decay starts back at win=1 (not 256!).
          (mx-gpuown-adaptive-cool-record #x300000 #x1000)
          (csu-check "acool-post-decay-active-0" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 1))
          (core:gpuown-advance-present core:*gpuown*)
          (csu-check "acool-post-decay-expired-1" (= (mx-gpuown-adaptive-cooldown-p #x300000 #x1000) 0))
          ;; >4 colliding keys in same hash bucket (key = (logior (ash i 10) i) -> hash 0 for i=1..5)
          ;; evict oldest entry cleanly while keeping newest active.
          (mx-gpuown-adaptive-cool-reset)
          (mx-gpuown-adaptive-cool-record (ash #x400 12) #x1000)
          (core:gpuown-advance-present core:*gpuown*)
          (mx-gpuown-adaptive-cool-record (ash #x801 12) #x1000)
          (core:gpuown-advance-present core:*gpuown*)
          (mx-gpuown-adaptive-cool-record (ash #xC02 12) #x1000)
          (core:gpuown-advance-present core:*gpuown*)
          (mx-gpuown-adaptive-cool-record (ash #x1003 12) #x1000)
          (core:gpuown-advance-present core:*gpuown*)
          ;; 5th colliding key must evict oldest (key #x401) and stay active in cooldown.
          (mx-gpuown-adaptive-cool-record (ash #x1404 12) #x1000)
          (csu-check "acool-evict-newest-active" (= (mx-gpuown-adaptive-cooldown-p (ash #x1404 12) #x1000) 1))
          (csu-check "acool-evict-oldest-gone" (= (mx-gpuown-acool-find #x401) +mx-gpuown-acool-cap+))
          (mx-gpuown-adaptive-cool-reset)

          ;; 8. NVDEC published flag reset on gmmu-reset and invalidate-ch #xFFFFFFFF.
          (setq *mx-nvdec-published* 1)
          (mx-nvdec-invalidate-ch #xFFFFFFFF)
          (csu-check "nvdec-pub-clear-ch" (= *mx-nvdec-published* 0))
          (setq *mx-nvdec-published* 1)
          (gmmu-reset)
          (csu-check "nvdec-pub-clear-reset" (= *mx-nvdec-published* 0)))
      (setf (symbol-function 'mx-gpuown-guard-span) orig-guard
            *mx-gpuown-trap-enabled* orig-trap
            *mx-gpuown-cwb-enabled* orig-cwb)))

  ;; 7. Zero-VirtualProtect async CWB readback + deferred semaphore publication ring:
  ;;    7A: FIFO release-acquire ordering, 0 wait caller 11, 0 VirtualProtect/gpuown-arm on enqueue.
  ;;    7B: Two back-to-back deferred semaphores to same address publish in strict FIFO order (1 -> 2).
  ;;    7C: Stale-snapshot soundness: overlapping mx-before-read / mx-wrote drains pending ticket first;
  ;;        non-overlapping mx-before-read does NOT drain.
  (let ((orig-present present:*present*)
        (orig-cwb-en *mx-gpuown-cwb-enabled*)
        (orig-enq (symbol-function 'present:present-vk-enqueue-win-wb-marked))
        (orig-flush (symbol-function 'present:present-flush))
        (orig-sub (symbol-function 'present:present-vk-timeline-submitted))
        (orig-comp (symbol-function 'present:present-vk-timeline-completed))
        (orig-wait (symbol-function 'present:present-vk-wait-timeline))
        (orig-wb2w (symbol-function 'present:host-vkp-wb-to-wmem))
        (orig-arm (symbol-function 'mx-gpuown-cwb-try-arm))
        (orig-w32 (symbol-function 'mx-write32))
        (orig-br (symbol-function 'mx-before-read))
        (orig-wr (symbol-function 'mx-wrote))
        (orig-bsw (symbol-function 'mx-before-sem-write))
        (fake-sub 0)
        (fake-comp 0)
        (wait-calls 0)
        (arm-calls 0)
        (last-max-tail 0)
        (sem-val 0)
        (events nil))
    (unwind-protect
        (progn
          (maxwell-reset)
          (present:gfx-win-wb-reset)
          (core:rtcache-reset)
          (gmmu-map #x400000 #x200000 #x10000 0)
          (gmmu-map #x500000 #x210000 #x10000 0)
          (let ((p (present::make-present)))
            (setf (present:pr-open p) 1
                  (present::pr-in-flight p) 2
                  present:*present* p))
          ;; Disable gpuown CWB trapping so mx-try-gpu-semaphore hits the async CWB fallback path!
          (setq *mx-gpuown-cwb-enabled* 0)
          (setf (symbol-function 'mx-gpuown-cwb-try-arm)
                (lambda (gva span &optional (auto-unmap 1))
                  (declare (ignore gva span auto-unmap))
                  (setq arm-calls (+ arm-calls 1))
                  0))
          (setf (symbol-function 'present:present-vk-enqueue-win-wb-marked)
                (lambda (p &optional (dst-base 0) (keep-marked 0) (max-tail 0))
                  (declare (ignore p keep-marked))
                  (setq last-max-tail max-tail)
                  (let ((sel 0) (dst dst-base))
                    (dotimes (i (present:gfx-win-wb-count))
                      (when (/= (present:gfx-win-wb-mark-p i) 0)
                        (present:gfx-win-wb-set-pack-off sel dst)
                        (setq dst (+ dst (present:gfx-win-wb-size i))
                              sel (+ sel 1))))
                    (values 0 dst))))
          (setf (symbol-function 'present:present-flush)
                (lambda (p)
                  (declare (ignore p))
                  (setq fake-sub (+ fake-sub 1))
                  nil))
          (setf (symbol-function 'present:present-vk-timeline-submitted)
                (lambda () fake-sub))
          (setf (symbol-function 'present:present-vk-timeline-completed)
                (lambda () fake-comp))
          (setf (symbol-function 'present:present-vk-wait-timeline)
                (lambda (ticket &optional (caller 11))
                  (declare (ignore caller))
                  (setq wait-calls (+ wait-calls 1))
                  (when (< fake-comp ticket) (setq fake-comp ticket))
                  (push (list :wait ticket) events)
                  nil))
          (setf (symbol-function 'present:host-vkp-wb-to-wmem)
                (lambda (wb-off ea bytes)
                  (declare (ignore wb-off bytes))
                  (push (list :cwb ea) events)
                  nil))
          (setf (symbol-function 'mx-write32)
                (lambda (a v)
                  (mx-async-cwb-before-write a 4)
                  (setq sem-val v)
                  (push (list :sem a v) events)
                  (mx-wrote a 4)
                  nil))
          (setf (symbol-function 'mx-before-read)
                (lambda (gva bytes)
                  (when (= *mx-async-cwb-pub-sem* 0)
                    (mx-async-cwb-drain-range gva bytes))
                  nil))
          (setf (symbol-function 'mx-wrote)
                (lambda (gva bytes &optional (pre 0))
                  (if (= pre 1)
                      (mx-async-cwb-before-write gva bytes)
                      (progn
                        (when (= *mx-async-cwb-pub-sem* 0)
                          (mx-async-cwb-drain-range gva bytes))
                        (mx-sem-shadow-invalidate-range gva bytes)))
                  nil))

          ;; 7A: Record non-resident CWB window at #x400000 (64B), release semaphore at #x401000 = 101.
          (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
          (csu-check "async-entry-dirty" (< (present:gfx-win-wb-flushed-gen 0) (present:gfx-win-wb-entry-gen 0)))
          (let ((ok (mx-async-cwb-try-defer-sem #x401000 101 0 0 0)))
            (csu-check "async-defer-ok=1" (= ok 1))
            (csu-check "async-zero-wait-on-enqueue" (= wait-calls 0))
            (csu-check "async-zero-arm-on-enqueue" (= arm-calls 0))
            (csu-check "async-ring-count=1" (= *mx-async-cwb-ring-count* 1))
            (csu-check "async-flushed-gen-synced" (= (present:gfx-win-wb-flushed-gen 0) (present:gfx-win-wb-entry-gen 0)))
            ;; Semaphore shadow lets GPU-side ACQUIRE/ACQ_GEQ proceed immediately!
            (csu-check "async-sem-shadow-hit" (mx-sem-shadow-met-p #x401000 101 0))
            ;; Before GPU fence completes, poll MUST NOT publish CWB or semaphore!
            (mx-async-cwb-poll)
            (csu-check "async-not-published-early" (null events))
            (csu-check "async-still-pending" (= *mx-async-cwb-ring-count* 1))
            ;; Advance GPU fence -> non-blocking poll writes CWB strictly BEFORE sem!
            (setq fake-comp fake-sub)
            (mx-async-cwb-poll)
            (csu-check "async-retired-count=0" (= *mx-async-cwb-ring-count* 0))
            (csu-check "async-still-zero-waits" (= wait-calls 0))
            (csu-check "async-cwb-before-sem" (equal (nreverse events) '((:cwb #x200000) (:sem #x401000 101)))))

          ;; 7B: Two back-to-back deferred semaphores to the SAME address (#x401000: 1 then 2)
          ;;     must publish in strict FIFO order (1 -> 2, ending at 2).
          (setq events nil sem-val 0)
          (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
          (csu-check "async-fifo-t1" (= (mx-async-cwb-try-defer-sem #x401000 1 0 0 0) 1))
          (csu-check "async-fifo-t2" (= (mx-async-cwb-try-defer-sem #x401000 2 0 0 0) 1))
          (csu-check "async-fifo-count=2" (= *mx-async-cwb-ring-count* 2))
          (setq fake-comp fake-sub)
          (mx-async-cwb-poll)
          (csu-check "async-fifo-retired" (= *mx-async-cwb-ring-count* 0))
          (csu-check "async-fifo-final-val=2" (= sem-val 2))
          (csu-check "async-fifo-order" (equal (nreverse events)
                                               '((:cwb #x200000) (:sem #x401000 1) (:sem #x401000 2))))

          ;; 7C: Stale-snapshot soundness:
          ;;     Non-overlapping mx-before-read (#x500000) does NOT drain;
          ;;     Overlapping mx-wrote (#x400000) drains pending ticket FIRST so newer writes aren't clobbered!
          (setq events nil wait-calls 0)
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
          (csu-check "async-stale-enq" (= (mx-async-cwb-try-defer-sem #x401000 55 0 0 0) 1))
          ;; Non-overlapping read at #x500000 -> zero drain!
          (mx-before-read #x500000 64)
          (csu-check "async-nonoverlap-no-drain" (= *mx-async-cwb-ring-count* 1))
          (csu-check "async-nonoverlap-zero-wait" (= wait-calls 0))
          ;; Overlapping mx-wrote at #x400000 -> MUST wait & retire pending ticket first!
          (mx-wrote #x400000 64)
          (csu-check "async-overlap-drained" (= *mx-async-cwb-ring-count* 0))
          (csu-check "async-overlap-waited-once" (= wait-calls 1))
          (csu-check "async-overlap-order" (equal (nreverse events)
                                                  (list (list :wait fake-sub) '(:cwb #x200000) '(:sem #x401000 55))))
          (csu-check "async-max-tail-passed" (= last-max-tail 256))

          ;; 7D: Retiring flag & flushing-var are cleared BEFORE mx-before-sem-write so an RT sync
          ;;     overlapping sem-a cleanly drains remaining in-flight tickets instead of no-oping.
          (setq events nil wait-calls 0)
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
          (csu-check "async-retire-t1" (= (mx-async-cwb-try-defer-sem #x401000 10 0 0 0) 1))
          (present:gfx-win-wb-record #x400100 64 (logior #x80000000 64))
          (csu-check "async-retire-t2" (= (mx-async-cwb-try-defer-sem #x402000 20 0 0 0) 1))
          (let ((saw-clear 0) (rt-drained 0))
            (setf (symbol-function 'mx-before-sem-write)
                  (lambda (gva bytes)
                    (declare (ignore bytes))
                    (when (and (= gva #x401000) (= *mx-async-cwb-retiring* 0) (= *csu-flushing* 0))
                      (setq saw-clear 1)
                      (when (> *mx-async-cwb-ring-count* 0)
                        (mx-async-cwb-drain-all)
                        (when (= *mx-async-cwb-ring-count* 0)
                          (setq rt-drained 1))))
                    nil))
            ;; Complete only T1 (fake-sub - 1) and poll -> T1's mx-before-sem-write drains T2 cleanly!
            (setq fake-comp (- fake-sub 1))
            (mx-async-cwb-poll)
            (csu-check "async-retiring-cleared-before-bsw" (= saw-clear 1))
            (csu-check "async-rt-sync-drained-t2" (= rt-drained 1))
            (csu-check "async-ring-empty-after-rt-drain" (= *mx-async-cwb-ring-count* 0)))
          (setf (symbol-function 'mx-before-sem-write) orig-bsw)

          ;; 7E: Real present-vk-enqueue-win-wb-marked max-tail cap forces packed fallback when
          ;;     dst-base + span > max-tail while dst-base + live <= max-tail (preventing wb_buf overwrite).
          (setf (symbol-function 'present:present-vk-enqueue-win-wb-marked) orig-enq)
          (let ((p present:*present*)
                (saved-ssbo present::*present-vk-ssbo-size*))
            (setf (present::pr-cb p) 1
                  (present::pr-upload-chunk p) #x100000
                  (present::pr-upload-total p) #x100000
                  present::*present-vk-ssbo-size* #x100000)
            (present:gfx-win-wb-reset)
            ;; Two SSBO windows: offsets 0 (64B) and 1024 (64B) -> span=1088, live=128.
            ;; With dst-base=256 and max-tail=512: 256+1088 > 512, so must pack to [256..384]!
            (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
            (present:gfx-win-wb-record #x400400 64 (logior #x80000000 1024))
            (present:gfx-win-wb-mark-clear)
            (present:gfx-win-wb-mark-set 0)
            (present:gfx-win-wb-mark-set 1)
            (multiple-value-bind (ret tail) (present:present-vk-enqueue-win-wb-marked p 256 1 512)
              (setq present::*present-vk-flushing-wb* 0)
              (csu-check "async-max-tail-packed-ok" (= ret 0))
              (csu-check "async-max-tail-bounded" (and (= tail 384) (<= tail 512)))
              (csu-check "async-max-tail-pack0" (= (present:gfx-win-wb-pack-off 0) 256))
              (csu-check "async-max-tail-pack1" (= (present:gfx-win-wb-pack-off 1) 320)))
            (setq present::*present-vk-ssbo-size* saved-ssbo))

          ;; 7F: Ring full/empty aliasing check (w == old must drain oldest, NEVER overwrite live wb_buf!)
          ;;     and same-address mx-sem-shadow preservation when T1 (4-word) retires while T2 is still pending,
          ;;     with mock mx-write32 re-entering mx-wrote on every word (Gena #1).
          (setf (symbol-function 'present:present-vk-enqueue-win-wb-marked)
                (lambda (p &optional (dst-base 0) (keep-marked 0) (max-tail 0))
                  (declare (ignore p keep-marked max-tail))
                  (let ((sel 0) (dst dst-base))
                    (dotimes (i (present:gfx-win-wb-count))
                      (when (/= (present:gfx-win-wb-mark-p i) 0)
                        (present:gfx-win-wb-set-pack-off sel dst)
                        (setq dst (+ dst (present:gfx-win-wb-size i))
                              sel (+ sel 1))))
                    (values 0 dst))))
          (setq events nil wait-calls 0)
          (mx-async-cwb-reset)
          (present:gfx-win-wb-reset)
          ;; Enqueue T1 (4-word #x401000 = 100) and T2 (#x401000 = 200) on the SAME semaphore address.
          (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
          (csu-check "async-shadow-t1" (= (mx-async-cwb-try-defer-sem #x401000 100 0 1 #x123456789ABCDEF0) 1))
          (present:gfx-win-wb-record #x400100 64 (logior #x80000000 64))
          (csu-check "async-shadow-t2" (= (mx-async-cwb-try-defer-sem #x401000 200 0 0 0) 1))
          (csu-check "async-pending-count=2" (= (mx-async-cwb-pending-count) 2))
          ;; Retire ONLY T1 (fake-comp = fake-sub - 1) -> all 4 words publish WITHOUT draining T2, T2 shadow survives!
          (setq fake-comp (- fake-sub 1))
          (mx-async-cwb-poll)
          (csu-check "async-4w-no-reentrant-wait" (= wait-calls 0))
          (csu-check "async-pending-count=1" (= (mx-async-cwb-pending-count) 1))
          (csu-check "async-t2-shadow-preserved" (mx-sem-shadow-met-p #x401000 200 0))
          (csu-check "async-4w-all-words-published"
                     (equal (nreverse events)
                            '((:cwb #x200000)
                              (:sem #x401000 100)
                              (:sem #x401004 0)
                              (:sem #x401008 #x9ABCDEF0)
                              (:sem #x40100C #x12345678))))
          ;; Force w == old (256 == 256) with wb-cap=512, need=256 -> alloc-wb MUST drain T2 (not overwrite 256)!
          (setq *mx-async-cwb-wb-write* (aref *mx-async-cwb-wb-off* *mx-async-cwb-ring-head*))
          (let ((off (mx-async-cwb-alloc-wb 256 512)))
            (csu-check "async-w-eq-old-drained" (= *mx-async-cwb-ring-count* 0))
            (csu-check "async-w-eq-old-waited" (= wait-calls 1))
            (csu-check "async-w-eq-old-off=0" (= off 0)))

          ;; 7G (Gena #2): Pre-write drain before mx-write32 preserves new write (old CWB does NOT overwrite new value)
          ;;     and mx-cpu-mem-will-write drains overlapping PA without draining non-overlapping PA.
          (setq events nil wait-calls 0)
          (mx-async-cwb-reset)
          (present:gfx-win-wb-reset)
          (let ((saved-wb2w (symbol-function 'present:host-vkp-wb-to-wmem))
                (saved-mock-w32 (symbol-function 'mx-write32)))
            (setf (symbol-function 'present:host-vkp-wb-to-wmem)
                  (lambda (wb-off ea bytes)
                    (declare (ignore wb-off bytes))
                    (push (list :cwb ea) events)
                    (wmem-write 32 ea #x11111111)
                    nil)
                  (symbol-function 'mx-write32) orig-w32)
            (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
            (csu-check "async-prewrite-enq" (= (mx-async-cwb-try-defer-sem #x401000 33 0 0 0) 1))
            ;; Real mx-write32 to #x400000 must drain pending CWB BEFORE writing #xDEADBEEF!
            (mx-write32 #x400000 #xDEADBEEF)
            (csu-check "async-prewrite-drained" (= *mx-async-cwb-ring-count* 0))
            (csu-check "async-prewrite-preserved-new" (= (mx-read32 #x400000) #xDEADBEEF))
            ;; mx-cpu-mem-will-write: non-overlapping PA #x210000 does not drain; overlapping PA #x200000 drains!
            (setq wait-calls 0)
            (present:gfx-win-wb-reset)
            (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
            (csu-check "async-cpu-will-enq" (= (mx-async-cwb-try-defer-sem #x401000 44 0 0 0) 1))
            (mx-cpu-mem-will-write #x210000 64)
            (csu-check "async-cpu-will-nonoverlap" (= *mx-async-cwb-ring-count* 1))
            (mx-cpu-mem-will-write #x200000 64)
            (csu-check "async-cpu-will-overlap-drained" (= *mx-async-cwb-ring-count* 0))
            (csu-check "async-cpu-will-waited" (= wait-calls 1))
            (setf (symbol-function 'present:host-vkp-wb-to-wmem) saved-wb2w
                  (symbol-function 'mx-write32) saved-mock-w32))

          ;; 7H (Gena #3): 3+ re-entrantly drained tickets {T1(A), T2(A), T3(B)} must NOT let T1 overwrite A!
          (setq events nil wait-calls 0)
          (mx-async-cwb-reset)
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
          (csu-check "async-g3-t1" (= (mx-async-cwb-try-defer-sem #x401000 10 0 0 0) 1))
          (present:gfx-win-wb-record #x400100 64 (logior #x80000000 64))
          (csu-check "async-g3-t2" (= (mx-async-cwb-try-defer-sem #x401000 20 0 0 0) 1))
          (present:gfx-win-wb-record #x400200 64 (logior #x80000000 128))
          (csu-check "async-g3-t3" (= (mx-async-cwb-try-defer-sem #x402000 30 0 0 0) 1))
          (setf (symbol-function 'mx-before-sem-write)
                (lambda (gva bytes)
                  (declare (ignore bytes))
                  (when (and (= gva #x401000) (> *mx-async-cwb-ring-count* 0))
                    (mx-async-cwb-drain-all))
                  nil))
          (setq fake-comp (- fake-sub 2))
          (mx-async-cwb-poll)
          (setf (symbol-function 'mx-before-sem-write) orig-bsw)
          (let ((ord (nreverse events)))
            (csu-check "async-g3-ring-empty" (= *mx-async-cwb-ring-count* 0))
            (csu-check "async-g3-t2-written" (not (null (member '(:sem #x401000 20) ord :test #'equal))))
            (csu-check "async-g3-t3-written" (not (null (member '(:sem #x402000 30) ord :test #'equal))))
            (csu-check "async-g3-t1-suppressed" (null (member '(:sem #x401000 10) ord :test #'equal))))

          ;; 7H2 (Gena v4): Partial re-entrant drain of {T1(A), T2(A), T3(A)} where only T2 drains re-entrantly:
          ;;     T1 must NOT overwrite T2, and T3's shadow entry (300) remains active!
          (setq events nil wait-calls 0)
          (mx-async-cwb-reset)
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
          (csu-check "async-g3p-t1" (= (mx-async-cwb-try-defer-sem #x401000 100 0 0 0) 1))
          (present:gfx-win-wb-record #x400100 64 (logior #x80000000 64))
          (csu-check "async-g3p-t2" (= (mx-async-cwb-try-defer-sem #x401000 200 0 0 0) 1))
          (present:gfx-win-wb-record #x400200 64 (logior #x80000000 128))
          (csu-check "async-g3p-t3" (= (mx-async-cwb-try-defer-sem #x401000 300 0 0 0) 1))
          (let ((re-entered 0))
            (setf (symbol-function 'mx-before-sem-write)
                  (lambda (gva bytes)
                    (declare (ignore bytes))
                    (when (and (= gva #x401000) (= re-entered 0))
                      (setq re-entered 1)
                      ;; Drain ONLY T2 (leaving T3 pending!)
                      (mx-async-cwb-drain-oldest))
                    nil))
            (setq fake-comp (- fake-sub 2))
            (mx-async-cwb-poll)
            (setf (symbol-function 'mx-before-sem-write) orig-bsw))
          (let ((ord (nreverse events)))
            (csu-check "async-g3p-t3-still-pending" (= *mx-async-cwb-ring-count* 1))
            (csu-check "async-g3p-t2-written" (not (null (member '(:sem #x401000 200) ord :test #'equal))))
            (csu-check "async-g3p-t1-suppressed" (null (member '(:sem #x401000 100) ord :test #'equal)))
            (csu-check "async-g3p-t3-shadow-kept" (mx-sem-shadow-met-p #x401000 300 0)))

          ;; 7I (Frankbot #1): Syncpoint increment must NOT overtake deferred semaphore/CWB!
          (setq events nil wait-calls 0)
          (mx-async-cwb-reset)
          (present:gfx-win-wb-reset)
          (let ((orig-moved (symbol-function 'mx-syncpt-moved))
                (sp-before (maxwell-syncpt-read 5)))
            (unwind-protect
                (progn
                  (setf (symbol-function 'mx-syncpt-moved)
                        (lambda (id)
                          (push (list :syncpt id) events)
                          nil))
                  (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
                  (csu-check "async-sp-enq" (= (mx-async-cwb-try-defer-sem #x401000 77 0 0 0) 1))
                  ;; Issue syncpoint-b increment on sid=5 while timeline is incomplete -> MUST defer!
                  (mx-puller-method 0 0 +p-syncpoint-b+ (logior (ash 5 8) 1) 0)
                  (csu-check "async-sp-not-moved-early" (= (maxwell-syncpt-read 5) sp-before))
                  (csu-check "async-sp-events-empty-early" (null events))
                  ;; Advance timeline & poll -> CWB lands, semaphore publishes, THEN syncpoint increments!
                  (setq fake-comp fake-sub)
                  (mx-async-cwb-poll)
                  (csu-check "async-sp-moved-after-poll" (= (maxwell-syncpt-read 5) (+ sp-before 1)))
                  (csu-check "async-sp-strict-order"
                             (equal (nreverse events)
                                    '((:cwb #x200000) (:sem #x401000 77) (:syncpt 5))))
                  ;; Reset clears deferred syncpts cleanly.
                  (setq events nil)
                  (present:gfx-win-wb-reset)
                  (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
                  (csu-check "async-sp-reset-enq" (= (mx-async-cwb-try-defer-sem #x401000 88 0 0 0) 1))
                  (mx-puller-method 0 0 +p-syncpoint-b+ (logior (ash 5 8) 1) 0)
                  (mx-async-cwb-reset)
                  (setq fake-comp fake-sub)
                  (mx-async-cwb-poll)
                  (csu-check "async-sp-reset-cleared" (= (maxwell-syncpt-read 5) (+ sp-before 1))))
              (setf (symbol-function 'mx-syncpt-moved) orig-moved)))

          ;; 7J (v6a): In-place u1/upload-ring SSBO reuse after gfx-win-wb-set-flushed-gen re-dirties window.
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400000 64 #x100)
          (csu-check "v6a-initial-dirty" (= (present:gfx-win-wb-dirty-overlaps-p #x400000 64) 1))
          (present:gfx-win-wb-set-flushed-gen 0 (present:gfx-win-wb-entry-gen 0))
          (csu-check "v6a-clean-dirty-ov=0" (= (present:gfx-win-wb-dirty-overlaps-p #x400000 64) 0))
          (csu-check "v6a-clean-mark-dirty=0" (= (present:gfx-win-wb-mark-dirty-range #x400000 64) 0))
          (csu-check "v6a-clean-still-located" (= (present:gfx-win-wb-locate #x400000 64) #x100))
          (present:gfx-win-wb-write-gen-bump)
          (present:gfx-win-wb-touch-range #x400000 64)
          (csu-check "v6a-redirtied-gen" (> (present:gfx-win-wb-entry-gen 0) (present:gfx-win-wb-flushed-gen 0)))
          (csu-check "v6a-redirtied-dirty-ov=1" (= (present:gfx-win-wb-dirty-overlaps-p #x400000 64) 1))
          (csu-check "v6a-redirtied-mark-dirty=1" (= (present:gfx-win-wb-mark-dirty-range #x400000 64) 1))

          ;; 7K (v6b): dirty-overlaps-p / mark-dirty-range skip already-flushed windows;
          ;;           partial overwrite prunes clean GPU copy with 0 flush while keeping disjoint dirty window.
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400000 64 #x100)
          (present:gfx-win-wb-set-flushed-gen 0 (present:gfx-win-wb-entry-gen 0))
          (present:gfx-win-wb-record #x401000 64 #x200)
          (csu-check "v6b-clean-skip-ov" (= (present:gfx-win-wb-dirty-overlaps-p #x400000 64) 0))
          (csu-check "v6b-clean-skip-mark" (= (present:gfx-win-wb-mark-dirty-range #x400000 64) 0))
          (csu-check "v6b-dirty-hit-ov" (= (present:gfx-win-wb-dirty-overlaps-p #x401000 64) 1))
          (csu-check "v6b-dirty-hit-mark" (= (present:gfx-win-wb-mark-dirty-range #x401000 64) 1))
          (setq *csu-flush-calls* 0)
          (mx-wrote-reconcile-comp-wb #x400000 16
            (setq *csu-flush-calls* (+ *csu-flush-calls* 1)))
          (csu-check "v6b-clean-partial-zero-flush" (= *csu-flush-calls* 0))
          (csu-check "v6b-clean-partial-pruned" (= (present:gfx-win-wb-locate #x400000 64) #xFFFFFFFF))
          (csu-check "v6b-dirty-disjoint-kept" (= (present:gfx-win-wb-count) 1))
          (csu-check "v6b-dirty-still-dirty" (= (present:gfx-win-wb-dirty-overlaps-p #x401000 64) 1))

          ;; 7L (v6c): drain-oldest / drain-all / drain-range poll completed tickets without calling wait-timeline.
          (setq events nil wait-calls 0)
          (mx-async-cwb-reset)
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
          (csu-check "v6c-enq-t1" (= (mx-async-cwb-try-defer-sem #x401000 11 0 0 0) 1))
          (present:gfx-win-wb-record #x400100 64 (logior #x80000000 64))
          (csu-check "v6c-enq-t2" (= (mx-async-cwb-try-defer-sem #x401100 22 0 0 0) 1))
          ;; T1 completed, T2 still pending -> drain-oldest retires T1 with 0 wait-timeline calls, leaves T2.
          (setq fake-comp (- fake-sub 1) wait-calls 0)
          (mx-async-cwb-drain-oldest)
          (csu-check "v6c-drain-oldest-no-wait" (= wait-calls 0))
          (csu-check "v6c-drain-oldest-retired-one" (= *mx-async-cwb-ring-count* 1))
          ;; T2 completes -> drain-all retires T2 with 0 wait-timeline calls.
          (setq fake-comp fake-sub wait-calls 0)
          (mx-async-cwb-drain-all)
          (csu-check "v6c-drain-all-no-wait" (= wait-calls 0))
          (csu-check "v6c-drain-all-empty" (= *mx-async-cwb-ring-count* 0))
          ;; T3 completed -> drain-range retires T3 with 0 wait-timeline calls.
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400200 64 (logior #x80000000 0))
          (csu-check "v6c-enq-t3" (= (mx-async-cwb-try-defer-sem #x401200 33 0 0 0) 1))
          (setq fake-comp fake-sub wait-calls 0)
          (mx-async-cwb-drain-range #x400200 64)
          (csu-check "v6c-drain-range-no-wait" (= wait-calls 0))
          (csu-check "v6c-drain-range-empty" (= *mx-async-cwb-ring-count* 0))
          (present:gfx-win-wb-reset))
      (mx-async-cwb-reset)
      (setf present:*present* orig-present
            *mx-gpuown-cwb-enabled* orig-cwb-en
            (symbol-function 'present:present-vk-enqueue-win-wb-marked) orig-enq
            (symbol-function 'present:present-flush) orig-flush
            (symbol-function 'present:present-vk-timeline-submitted) orig-sub
            (symbol-function 'present:present-vk-timeline-completed) orig-comp
            (symbol-function 'present:present-vk-wait-timeline) orig-wait
            (symbol-function 'present:host-vkp-wb-to-wmem) orig-wb2w
            (symbol-function 'mx-gpuown-cwb-try-arm) orig-arm
            (symbol-function 'mx-write32) orig-w32
            (symbol-function 'mx-before-read) orig-br
            (symbol-function 'mx-wrote) orig-wr
            (symbol-function 'mx-before-sem-write) orig-bsw)))

  (format t "PASS: present_cwb_sem_shadow_unit fails=~D~%" *csu-fail*)
  (assert (= *csu-fail* 0)))

(run-cwb-sem-shadow-unit)
