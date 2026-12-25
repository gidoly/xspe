;;;; gpuuma.lisp - guest- and host-neutral unified-memory in-place buffer import manager.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Manages host-imported guest memory windows (e.g. VK_EXT_external_memory_host,
;;;; shared UMA storage, or dma-buf/AHardwareBuffer regions) and the cost model
;;;; deciding when reading guest memory in place wins over staging copies (#4231
;;;; Row 7, #1066).
;;;;
;;;; Design invariants (pure static-subset Lisp, ctil-lowerable to C99, zero
;;;; consing on hot paths; host API calls stay outside this module):
;;;;   - Cost-based gating: discrete GPUs copy via staging; UMA devices with cheap
;;;;     imports read VB/IB/CB/SSBO in place; UMA devices whose kernel driver
;;;;     re-faults user-pointer pages on every submit (e.g. amdgpu userptr at
;;;;     6.4 us/MiB per submit) refuse VB/IB/CB imports and keep them on the copy
;;;;     path while still allowing GPU-written storage or pending-write ranges.
;;;;   - Non-overlapping 2 MiB windows: imports round out to +GPUUMA-WINDOW-BYTES+
;;;;     clipped to mapped guest bounds [map-lo, map-hi) and aligned to
;;;;     import-align.  A range spanning two existing imports coalesces them into
;;;;     one union import and queues the old handles in gu-drop-* for deferred
;;;;     retirement after their last-submit completes.
;;;;   - Bounded capacity & idle expiry: at most +GPUUMA-MAX+ (512) active imports;
;;;;     LRU evicts past cap; imports unused for >= +GPUUMA-IDLE-PRESENTS+ (600)
;;;;     presents are collected on gpuuma-advance-present.
;;;;   - Refused-span cache: windows the driver rejects (e.g. unpinnable guard
;;;;     pages) are cached for 600 presents (or until gpuuma-invalidate) so draws
;;;;     immediately fall back to copy instead of re-probing the driver every draw.
;;;;   - Front-end write hazards: runtime/front-end CPU writes (inline constants,
;;;;     write-back) call gpuuma-note-front-write, which returns the highest
;;;;     last-submit of any overlapping active import so the caller waits once,
;;;;     then marks those 4 KiB pages front-written so later draws copy them
;;;;     without waiting.
;;;;   - Mapping / ownership invalidation: before guest unmap, decommit, or
;;;;     gpuown page-trap arming, gpuuma-invalidate collects all overlapping
;;;;     imports into gu-drop-* and sets gu-wait-submit so the caller quiesces
;;;;     and frees them before changing page protections or backing memory.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+gpuuma-max+ +gpuuma-window-shift+ +gpuuma-window-bytes+
            +gpuuma-idle-presents+ +gpuuma-refused-max+
            +gpuuma-front-cap+ +gpuuma-page-shift+ +gpuuma-page-bytes+
            +gpuuma-dear-submit-ns-mib+ +gpuuma-default-copy-ns-mib+
            +gpuuma-model-copy+ +gpuuma-model-uma+ +gpuuma-model-uma-dear+
            +gpuuma-mode-auto+ +gpuuma-mode-copy+ +gpuuma-mode-in-place+
            +gpuuma-use-input+ +gpuuma-use-cbuf+ +gpuuma-use-storage+
            +gpuuma-act-copy+ +gpuuma-act-hit+ +gpuuma-act-import+
            gpuuma make-gpuuma *gpuuma*
            gu-base gu-size gu-handle gu-last-present gu-last-submit gu-used
            gu-active gu-active-pos gu-active-count
            gu-ref-base gu-ref-size gu-ref-expire gu-ref-used gu-ref-count
            gu-front-key gu-front-used gu-front-count
            gu-plan-base gu-plan-size gu-plan-slot gu-plan-offset
            gu-drop-handle gu-drop-base gu-drop-size gu-drop-submit gu-drop-count
            gu-wait-submit gu-bound-submit
            gu-model gu-mode gu-import-align gu-submit-ns-mib gu-copy-ns-mib
            gu-present-seq
            gu-hits gu-misses gu-copies gu-imports-made gu-imports-failed
            gu-imports-dropped gu-imported-bytes gu-bytes-saved
            gu-front-waits gu-refused-skips
            gpuuma-configure gpuuma-reset
            gpuuma-import-loses-p gpuuma-should-import-p
            gpuuma-lookup gpuuma-plan gpuuma-commit gpuuma-refuse
            gpuuma-note-front-write gpuuma-front-page-p
            gpuuma-invalidate gpuuma-advance-present gpuuma-bound-submit)))

(defconstant +gpuuma-max+ 512)
(defconstant +gpuuma-window-shift+ 21)
(defconstant +gpuuma-window-bytes+ #x200000)
(defconstant +gpuuma-idle-presents+ 600)
(defconstant +gpuuma-refused-max+ 64)
(defconstant +gpuuma-front-cap+ 4096)
(defconstant +gpuuma-front-mask+ 4095)
(defconstant +gpuuma-front-prune-at+ 3072)
(defconstant +gpuuma-page-shift+ 12)
(defconstant +gpuuma-page-bytes+ 4096)
(defconstant +gpuuma-dear-submit-ns-mib+ 6400)
(defconstant +gpuuma-default-copy-ns-mib+ 125000)

(defconstant +gpuuma-model-copy+ 0)
(defconstant +gpuuma-model-uma+ 1)
(defconstant +gpuuma-model-uma-dear+ 2)

(defconstant +gpuuma-mode-auto+ 0)
(defconstant +gpuuma-mode-copy+ 1)
(defconstant +gpuuma-mode-in-place+ 2)

(defconstant +gpuuma-use-input+ 0)
(defconstant +gpuuma-use-cbuf+ 1)
(defconstant +gpuuma-use-storage+ 2)

(defconstant +gpuuma-act-copy+ 0)
(defconstant +gpuuma-act-hit+ 1)
(defconstant +gpuuma-act-import+ 2)

(defstruct (gpuuma (:conc-name gu-))
  ;; Active non-overlapping host-imported windows (indexed 0 .. +gpuuma-max+ - 1)
  (base (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (size (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (handle (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (last-present (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (last-submit (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (used (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  ;; Compact list of active slot indices for O(active) scans
  (active (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (active-pos (make-array 512 :element-type '(unsigned-byte 32) :initial-element 512)
   :type (simple-array (unsigned-byte 32) (512)))
  (active-count 0 :type (unsigned-byte 32))
  (next-slot 0 :type (unsigned-byte 32))
  ;; Refused-span cache (windows rejected by driver, TTL = +gpuuma-idle-presents+)
  (ref-base (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (ref-size (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (ref-expire (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (ref-used (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  (ref-count 0 :type (unsigned-byte 32))
  ;; Open-addressed 4 KiB page set of front-end/runtime-written pages (key = (addr >> 12) + 1)
  ;; front-used[i]: 0 = empty, 1 = live, 2 = tombstone.
  ;; front-count = live entries; front-slots = live + tombstones (compacted at +gpuuma-front-prune-at+).
  (front-key (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (4096)))
  (front-used (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (4096)))
  (front-tmp-key (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (4096)))
  (front-count 0 :type (unsigned-byte 32))
  (front-slots 0 :type (unsigned-byte 32))
  ;; Bulk (>512 pages / >2 MiB) front-end written spans (8-slot ring, cleared on invalidate/reset)
  (front-bulk-base (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8)))
  (front-bulk-size (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8)))
  (front-bulk-used (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (front-bulk-count 0 :type (unsigned-byte 32))
  (front-bulk-next 0 :type (unsigned-byte 32))
  ;; Non-consing plan & drop output buffers for caller
  (plan-base 0 :type (unsigned-byte 64))
  (plan-size 0 :type (unsigned-byte 64))
  (plan-slot 512 :type (unsigned-byte 32))
  (plan-offset 0 :type (unsigned-byte 64))
  (drop-handle (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (drop-base (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (drop-size (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (drop-submit (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (drop-count 0 :type (unsigned-byte 32))
  (wait-submit 0 :type (unsigned-byte 64))
  (bound-submit 0 :type (unsigned-byte 64))
  ;; Device memory model & cost configuration
  (model 0 :type (unsigned-byte 8))
  (mode 0 :type (unsigned-byte 8))
  (import-align 4096 :type (unsigned-byte 64))
  (submit-ns-mib 0 :type (unsigned-byte 64))
  (copy-ns-mib 125000 :type (unsigned-byte 64))
  ;; Present clock (1-based so 0 means never)
  (present-seq 1 :type (unsigned-byte 32))
  ;; Telemetry counters
  (hits 0 :type (unsigned-byte 64))
  (misses 0 :type (unsigned-byte 64))
  (copies 0 :type (unsigned-byte 64))
  (imports-made 0 :type (unsigned-byte 64))
  (imports-failed 0 :type (unsigned-byte 64))
  (imports-dropped 0 :type (unsigned-byte 64))
  (imported-bytes 0 :type (unsigned-byte 64))
  (bytes-saved 0 :type (unsigned-byte 64))
  (front-waits 0 :type (unsigned-byte 64))
  (refused-skips 0 :type (unsigned-byte 64)))

(declaim (type gpuuma *gpuuma*))
(defparameter *gpuuma* (make-gpuuma))

(defun gpuuma-hash-page (key)
  (declare (type u64 key))
  (let ((h (wrap 64 (* (logxor key (ash key -30)) #xBF58476D1CE4E5B9))))
    (declare (type u64 h))
    (setq h (wrap 64 (* (logxor h (ash h -27)) #x94D049BB133111EB)))
    (logand (logxor h (ash h -31)) +gpuuma-front-mask+)))

(defun gpuuma-add-sat (a b)
  "Saturating unsigned 64-bit addition."
  (declare (type u64 a b))
  (if (> b (- #xFFFFFFFFFFFFFFFF a))
      #xFFFFFFFFFFFFFFFF
      (+ a b)))

(defun gpuuma-mul-sat (a b)
  "Saturating unsigned 64-bit multiplication."
  (declare (type u64 a b))
  (if (or (= a 0) (= b 0))
      0
      (if (> a (truncate #xFFFFFFFFFFFFFFFF b))
          #xFFFFFFFFFFFFFFFF
          (* a b))))

(defun gpuuma-spans-overlap-p (a-lo a-sz b-lo b-sz)
  (declare (type u64 a-lo a-sz b-lo b-sz))
  (if (or (= a-sz 0) (= b-sz 0))
      0
      (let ((a-hi (gpuuma-add-sat a-lo a-sz))
            (b-hi (gpuuma-add-sat b-lo b-sz)))
        (declare (type u64 a-hi b-hi))
        (if (and (< a-lo b-hi) (< b-lo a-hi)) 1 0))))

(defun gpuuma-span-covers-p (outer-lo outer-sz inner-lo inner-sz)
  (declare (type u64 outer-lo outer-sz inner-lo inner-sz))
  (if (or (= outer-sz 0) (= inner-sz 0))
      0
      (let ((outer-hi (gpuuma-add-sat outer-lo outer-sz))
            (inner-hi (gpuuma-add-sat inner-lo inner-sz)))
        (declare (type u64 outer-hi inner-hi))
        (if (and (<= outer-lo inner-lo) (<= inner-hi outer-hi)) 1 0))))

(defun gpuuma-configure (u model mode import-align submit-ns-mib copy-ns-mib)
  "Configure memory model, override mode, host import alignment (0 = unsupported),
   per-submit per-MiB userptr overhead (ns), and staging copy cost (ns/MiB)."
  (declare (type gpuuma u)
           (type u8 model mode)
           (type u64 import-align submit-ns-mib copy-ns-mib))
  (setf (gu-model u) model
        (gu-mode u) mode
        (gu-import-align u) import-align
        (gu-submit-ns-mib u) submit-ns-mib
        (gu-copy-ns-mib u) (if (> copy-ns-mib 0) copy-ns-mib +gpuuma-default-copy-ns-mib+))
  nil)

(defun gpuuma-reset (u)
  "Clear all active imports, refused spans, front-written pages, and counters."
  (declare (type gpuuma u))
  (let ((used (gu-used u))
        (apos (gu-active-pos u))
        (rused (gu-ref-used u))
        (fused (gu-front-used u))
        (fkey (gu-front-key u)))
    (dotimes (i +gpuuma-max+)
      (setf (aref used i) 0
            (aref apos i) +gpuuma-max+))
    (dotimes (i +gpuuma-refused-max+)
      (setf (aref rused i) 0))
    (dotimes (i +gpuuma-front-cap+)
      (setf (aref fused i) 0
            (aref fkey i) 0))
    (let ((fbused (gu-front-bulk-used u)))
      (dotimes (i 8)
        (setf (aref fbused i) 0))))
  (setf (gu-active-count u) 0
        (gu-next-slot u) 0
        (gu-ref-count u) 0
        (gu-front-count u) 0
        (gu-front-slots u) 0
        (gu-front-bulk-count u) 0
        (gu-front-bulk-next u) 0
        (gu-plan-base u) 0
        (gu-plan-size u) 0
        (gu-plan-slot u) +gpuuma-max+
        (gu-plan-offset u) 0
        (gu-drop-count u) 0
        (gu-wait-submit u) 0
        (gu-bound-submit u) 0
        (gu-present-seq u) 1
        (gu-hits u) 0
        (gu-misses u) 0
        (gu-copies u) 0
        (gu-imports-made u) 0
        (gu-imports-failed u) 0
        (gu-imports-dropped u) 0
        (gu-imported-bytes u) 0
        (gu-bytes-saved u) 0
        (gu-front-waits u) 0
        (gu-refused-skips u) 0)
  nil)

(defun gpuuma-import-loses-p (u imported-bytes submits-per-present copy-bytes)
  "1 when per-submit userptr re-fault cost on IMPORTED-BYTES over SUBMITS-PER-PRESENT
   exceeds staging COPY-BYTES at gu-copy-ns-mib, else 0."
  (declare (type gpuuma u)
           (type u64 imported-bytes submits-per-present copy-bytes))
  (let ((sub-ns (gu-submit-ns-mib u))
        (cpy-ns (gu-copy-ns-mib u)))
    (declare (type u64 sub-ns cpy-ns))
    (if (or (= sub-ns 0) (= imported-bytes 0) (= submits-per-present 0))
        0
        (let ((imp-mib (ash (gpuuma-add-sat imported-bytes #xFFFFF) -20))
              (cpy-mib (ash (gpuuma-add-sat copy-bytes #xFFFFF) -20)))
          (declare (type u64 imp-mib cpy-mib))
          (let ((imp-cost (gpuuma-mul-sat (gpuuma-mul-sat imp-mib submits-per-present) sub-ns))
                (cpy-cost (gpuuma-mul-sat cpy-mib cpy-ns)))
            (declare (type u64 imp-cost cpy-cost))
            (if (> imp-cost cpy-cost) 1 0))))))

(defun gpuuma-should-import-p (u use pending-write-p)
  "1 when host-memory import should be used for usage class USE (0=input, 1=cbuf,
   2=storage) with PENDING-WRITE-P (1 if a GPU write-in-place is pending over it)."
  (declare (type gpuuma u) (type u8 use pending-write-p))
  (let ((align (gu-import-align u))
        (mode (gu-mode u))
        (model (gu-model u)))
    (declare (type u64 align) (type u8 mode model))
    (cond
      ((or (= align 0) (/= (logand align (- align 1)) 0)) 0)
      ((= mode +gpuuma-mode-copy+) 0)
      ((= mode +gpuuma-mode-in-place+) 1)
      ((= model +gpuuma-model-copy+) 0)
      ((= model +gpuuma-model-uma+) 1)
      ;; +gpuuma-model-uma-dear+: amdgpu userptr re-faults every import on every
      ;; submission. Copy VB/IB/CB unless a GPU write-in-place is pending; keep
      ;; GPU-written storage in place.
      ((= model +gpuuma-model-uma-dear+)
       (if (or (/= pending-write-p 0) (= use +gpuuma-use-storage+)) 1 0))
      (t 0))))

(defun gpuuma-drop-push (u slot)
  (declare (type gpuuma u) (type u32 slot))
  (let ((dc (gu-drop-count u)))
    (declare (type u32 dc))
    (when (< dc +gpuuma-max+)
      (let ((sub (aref (gu-last-submit u) slot)))
        (declare (type u64 sub))
        (setf (aref (gu-drop-handle u) dc) (aref (gu-handle u) slot)
              (aref (gu-drop-base u) dc) (aref (gu-base u) slot)
              (aref (gu-drop-size u) dc) (aref (gu-size u) slot)
              (aref (gu-drop-submit u) dc) sub
              (gu-drop-count u) (+ dc 1))
        (when (> sub (gu-wait-submit u))
          (setf (gu-wait-submit u) sub)))))
  nil)

(defun gpuuma-remove-slot (u slot)
  (declare (type gpuuma u) (type u32 slot))
  (let ((used (gu-used u)))
    (when (/= (aref used slot) 0)
      (let ((sz (aref (gu-size u) slot))
            (pos (aref (gu-active-pos u) slot))
            (cnt (gu-active-count u)))
        (declare (type u64 sz) (type u32 pos cnt))
        (setf (aref used slot) 0
              (aref (gu-handle u) slot) 0
              (aref (gu-active-pos u) slot) +gpuuma-max+)
        (when (>= (gu-imported-bytes u) sz)
          (setf (gu-imported-bytes u) (- (gu-imported-bytes u) sz)))
        (setf (gu-imports-dropped u) (+ (gu-imports-dropped u) 1))
        (when (and (> cnt 0) (< pos cnt))
          (let ((last-idx (- cnt 1)))
            (declare (type u32 last-idx))
            (when (< pos last-idx)
              (let ((moved (aref (gu-active u) last-idx)))
                (declare (type u32 moved))
                (setf (aref (gu-active u) pos) moved
                      (aref (gu-active-pos u) moved) pos)))
            (setf (gu-active-count u) last-idx))))))
  nil)

(defun gpuuma-alloc-slot (u)
  (declare (type gpuuma u))
  (let ((used (gu-used u))
        (ns (gu-next-slot u)))
    (declare (type u32 ns))
    (dotimes (step +gpuuma-max+)
      (let ((slot (logand (+ ns step) (- +gpuuma-max+ 1))))
        (declare (type u32 slot))
        (when (= (aref used slot) 0)
          (setf (gu-next-slot u) (logand (+ slot 1) (- +gpuuma-max+ 1)))
          (return-from gpuuma-alloc-slot slot)))))
  +gpuuma-max+)

(defun gpuuma-pick-lru-slot (u)
  (declare (type gpuuma u))
  (let ((cnt (gu-active-count u))
        (best +gpuuma-max+)
        (best-p #xFFFFFFFF)
        (best-s #xFFFFFFFFFFFFFFFF))
    (declare (type u32 cnt best best-p) (type u64 best-s))
    (dotimes (i cnt)
      (let* ((slot (aref (gu-active u) i))
             (lp (aref (gu-last-present u) slot))
             (ls (aref (gu-last-submit u) slot)))
        (declare (type u32 slot lp) (type u64 ls))
        (when (or (< lp best-p) (and (= lp best-p) (< ls best-s)))
          (setq best slot best-p lp best-s ls))))
    best))

(defun gpuuma-front-compact (u)
  "Rehash live entries in gu-front-* to eliminate tombstones and bound probe length."
  (declare (type gpuuma u))
  (let ((fkey (gu-front-key u))
        (fused (gu-front-used u))
        (tmp (gu-front-tmp-key u))
        (n 0))
    (declare (type u32 n))
    (dotimes (i +gpuuma-front-cap+)
      (when (= (aref fused i) 1)
        (setf (aref tmp n) (aref fkey i))
        (setq n (+ n 1)))
      (setf (aref fused i) 0
            (aref fkey i) 0))
    (setf (gu-front-count u) 0
          (gu-front-slots u) 0)
    ;; Keep live entries when below load threshold; otherwise leave cleared to bound probes
    (when (< n +gpuuma-front-prune-at+)
      (dotimes (j n)
        (let* ((key (aref tmp j))
               (idx (gpuuma-hash-page key)))
          (declare (type u64 key) (type u32 idx))
          (dotimes (step +gpuuma-front-cap+)
            (declare (ignore step))
            (when (= (aref fused idx) 0)
              (setf (aref fkey idx) key
                    (aref fused idx) 1
                    (gu-front-count u) (+ (gu-front-count u) 1)
                    (gu-front-slots u) (+ (gu-front-slots u) 1))
              (return))
            (setq idx (logand (+ idx 1) +gpuuma-front-mask+)))))))
  nil)

(defun gpuuma-front-insert-page (u pg-num)
  (declare (type gpuuma u) (type u64 pg-num))
  ;; Compact tombstones when live + tombstones reaches load threshold
  (when (>= (gu-front-slots u) +gpuuma-front-prune-at+)
    (gpuuma-front-compact u))
  (let ((key (+ pg-num 1))
        (fkey (gu-front-key u))
        (fused (gu-front-used u))
        (first-tomb +gpuuma-front-cap+))
    (declare (type u64 key) (type u32 first-tomb))
    (let ((idx (gpuuma-hash-page key)))
      (declare (type u32 idx))
      (dotimes (step +gpuuma-front-cap+)
        (declare (ignore step))
        (let ((st (aref fused idx)))
          (declare (type u8 st))
          (cond
            ((= st 0)
             (if (< first-tomb +gpuuma-front-cap+)
                 (setf (aref fkey first-tomb) key
                       (aref fused first-tomb) 1
                       (gu-front-count u) (+ (gu-front-count u) 1))
                 (setf (aref fkey idx) key
                       (aref fused idx) 1
                       (gu-front-count u) (+ (gu-front-count u) 1)
                       (gu-front-slots u) (+ (gu-front-slots u) 1)))
             (return-from gpuuma-front-insert-page nil))
            ((= st 2)
             (when (= first-tomb +gpuuma-front-cap+)
               (setq first-tomb idx)))
            ((and (= st 1) (= (aref fkey idx) key))
             (return-from gpuuma-front-insert-page nil))))
        (setq idx (logand (+ idx 1) +gpuuma-front-mask+))))
    (when (< first-tomb +gpuuma-front-cap+)
      (setf (aref fkey first-tomb) key
            (aref fused first-tomb) 1
            (gu-front-count u) (+ (gu-front-count u) 1))))
  nil)

(defun gpuuma-front-page-p (u addr size)
  "1 when any 4 KiB page in [ADDR, ADDR + SIZE) was marked front-written, else 0."
  (declare (type gpuuma u) (type u64 addr size))
  (when (= size 0)
    (return-from gpuuma-front-page-p 0))
  ;; Check bulk (>2 MiB) front-written spans first
  (when (> (gu-front-bulk-count u) 0)
    (let ((fbused (gu-front-bulk-used u))
          (fbbase (gu-front-bulk-base u))
          (fbsize (gu-front-bulk-size u)))
      (dotimes (i 8)
        (when (and (/= (aref fbused i) 0)
                   (= (gpuuma-spans-overlap-p addr size (aref fbbase i) (aref fbsize i)) 1))
          (return-from gpuuma-front-page-p 1)))))
  (when (= (gu-front-count u) 0)
    (return-from gpuuma-front-page-p 0))
  (let* ((last-byte (gpuuma-add-sat addr (- size 1)))
         (p0 (ash addr (- +gpuuma-page-shift+)))
         (p1 (ash last-byte (- +gpuuma-page-shift+)))
         (span (+ (- p1 p0) 1))
         (fkey (gu-front-key u))
         (fused (gu-front-used u)))
    (declare (type u64 last-byte p0 p1 span))
    ;; Cap direct page probes; if span is huge, scan table entries
    (if (<= span 64)
        (let ((pg p0))
          (declare (type u64 pg))
          (dotimes (k (the u32 span))
            (declare (ignore k))
            (let* ((key (+ pg 1))
                   (idx (gpuuma-hash-page key)))
              (declare (type u64 key) (type u32 idx))
              (dotimes (step +gpuuma-front-cap+)
                (declare (ignore step))
                (let ((st (aref fused idx)))
                  (declare (type u8 st))
                  (when (= st 0) (return))
                  (when (and (= st 1) (= (aref fkey idx) key))
                    (return-from gpuuma-front-page-p 1)))
                (setq idx (logand (+ idx 1) +gpuuma-front-mask+))))
            (setq pg (+ pg 1)))
          0)
        (let ((k0 (+ p0 1))
              (k1 (+ p1 1)))
          (declare (type u64 k0 k1))
          (dotimes (i +gpuuma-front-cap+)
            (when (= (aref fused i) 1)
              (let ((k (aref fkey i)))
                (declare (type u64 k))
                (when (and (>= k k0) (<= k k1))
                  (return-from gpuuma-front-page-p 1)))))
          0))))

(defun gpuuma-front-clear-range (u addr size)
  (declare (type gpuuma u) (type u64 addr size))
  (when (= size 0)
    (return-from gpuuma-front-clear-range nil))
  (when (> (gu-front-bulk-count u) 0)
    (let ((fbused (gu-front-bulk-used u))
          (fbbase (gu-front-bulk-base u))
          (fbsize (gu-front-bulk-size u)))
      (dotimes (i 8)
        (when (and (/= (aref fbused i) 0)
                   (= (gpuuma-spans-overlap-p addr size (aref fbbase i) (aref fbsize i)) 1))
          (setf (aref fbused i) 0)
          (when (> (gu-front-bulk-count u) 0)
            (setf (gu-front-bulk-count u) (- (gu-front-bulk-count u) 1)))))))
  (when (= (gu-front-count u) 0)
    (return-from gpuuma-front-clear-range nil))
  (let* ((last-byte (gpuuma-add-sat addr (- size 1)))
         (k0 (+ (ash addr (- +gpuuma-page-shift+)) 1))
         (k1 (+ (ash last-byte (- +gpuuma-page-shift+)) 1))
         (fkey (gu-front-key u))
         (fused (gu-front-used u)))
    (declare (type u64 last-byte k0 k1))
    ;; Mark tombstones (2) so open-addressed probe chains stay intact
    (dotimes (i +gpuuma-front-cap+)
      (when (= (aref fused i) 1)
        (let ((k (aref fkey i)))
          (declare (type u64 k))
          (when (and (>= k k0) (<= k k1))
            (setf (aref fused i) 2
                  (aref fkey i) 0)
            (when (> (gu-front-count u) 0)
              (setf (gu-front-count u) (- (gu-front-count u) 1))))))))
  nil)

(defun gpuuma-refused-overlap-p (u lo sz)
  (declare (type gpuuma u) (type u64 lo sz))
  (when (= (gu-ref-count u) 0)
    (return-from gpuuma-refused-overlap-p 0))
  (let ((now (gu-present-seq u))
        (rused (gu-ref-used u))
        (rbase (gu-ref-base u))
        (rsize (gu-ref-size u))
        (rexp (gu-ref-expire u)))
    (declare (type u32 now))
    (dotimes (i +gpuuma-refused-max+)
      (when (/= (aref rused i) 0)
        (if (>= now (aref rexp i))
            (progn
              (setf (aref rused i) 0)
              (when (> (gu-ref-count u) 0)
                (setf (gu-ref-count u) (- (gu-ref-count u) 1))))
            (when (= (gpuuma-spans-overlap-p lo sz (aref rbase i) (aref rsize i)) 1)
              (return-from gpuuma-refused-overlap-p 1))))))
  0)

(defun gpuuma-lookup (u addr size present-seq submit-seq)
  "Find an active import covering [ADDR, ADDR + SIZE).  On hit, updates LRU
   timestamps, bound-submit, hits, and bytes-saved, returning slot < +GPUUMA-MAX+.
   On miss, returns +GPUUMA-MAX+."
  (declare (type gpuuma u) (type u64 addr size submit-seq) (type u32 present-seq))
  (when (= size 0) (return-from gpuuma-lookup +gpuuma-max+))
  (let ((cnt (gu-active-count u))
        (act (gu-active u))
        (bases (gu-base u))
        (sizes (gu-size u)))
    (declare (type u32 cnt))
    (dotimes (i cnt)
      (let* ((slot (aref act i))
             (b (aref bases slot))
             (s (aref sizes slot)))
        (declare (type u32 slot) (type u64 b s))
        (when (= (gpuuma-span-covers-p b s addr size) 1)
          (setf (aref (gu-last-present u) slot) present-seq)
          (when (> submit-seq (aref (gu-last-submit u) slot))
            (setf (aref (gu-last-submit u) slot) submit-seq))
          (when (> submit-seq (gu-bound-submit u))
            (setf (gu-bound-submit u) submit-seq))
          (setf (gu-hits u) (+ (gu-hits u) 1)
                (gu-bytes-saved u) (+ (gu-bytes-saved u) size)
                (gu-plan-slot u) slot
                (gu-plan-offset u) (- addr b))
          (return-from gpuuma-lookup slot)))))
  +gpuuma-max+)

(defun gpuuma-plan (u addr size map-lo map-hi use pending-write-p submit-seq)
  "Decide how to serve guest range [ADDR, ADDR + SIZE) within mapped guest region
   [MAP-LO, MAP-HI) for usage class USE.  Returns:
     +GPUUMA-ACT-HIT+    active import in gu-plan-slot at gu-plan-offset (zero copy)
     +GPUUMA-ACT-IMPORT+ caller should import [gu-plan-base, gu-plan-base+gu-plan-size)
                         then call gpuuma-commit (or gpuuma-refuse on driver failure)
     +GPUUMA-ACT-COPY+   caller should use staging copy path."
  (declare (type gpuuma u)
           (type u64 addr size map-lo map-hi submit-seq)
           (type u8 use pending-write-p))
  (setf (gu-drop-count u) 0
        (gu-wait-submit u) 0
        (gu-plan-base u) 0
        (gu-plan-size u) 0
        (gu-plan-slot u) +gpuuma-max+
        (gu-plan-offset u) 0)
  (when (or (= size 0)
            (> size (- #xFFFFFFFFFFFFFFFF addr))
            (= (gpuuma-should-import-p u use pending-write-p) 0)
            (< addr map-lo)
            (> (+ addr size) map-hi))
    (setf (gu-copies u) (+ (gu-copies u) 1))
    (return-from gpuuma-plan +gpuuma-act-copy+))
  ;; Runtime/front-end written pages copy unless a GPU write-in-place is pending
  (when (and (= pending-write-p 0) (= (gpuuma-front-page-p u addr size) 1))
    (setf (gu-copies u) (+ (gu-copies u) 1))
    (return-from gpuuma-plan +gpuuma-act-copy+))
  ;; Fast hit against active imports
  (let ((hit (gpuuma-lookup u addr size (gu-present-seq u) submit-seq)))
    (declare (type u32 hit))
    (when (< hit +gpuuma-max+)
      (return-from gpuuma-plan +gpuuma-act-hit+)))
  ;; Compute 2 MiB window bounds clipped to [map-lo, map-hi) and aligned to import-align
  (let* ((align (gu-import-align u))
         (amask (- align 1))
         (wmask (- +gpuuma-window-bytes+ 1))
         (end (+ addr size))
         (wlo (logand addr (lognot wmask)))
         (whi (if (> wmask (- #xFFFFFFFFFFFFFFFF end))
                  map-hi
                  (logand (+ end wmask) (lognot wmask)))))
    (declare (type u64 align amask wmask end wlo whi))
    (when (< wlo map-lo) (setq wlo map-lo))
    (when (> whi map-hi) (setq whi map-hi))
    ;; Align wlo down and whi up to import-align while staying within [map-lo, map-hi]
    (setq wlo (logand wlo (lognot amask)))
    (setq whi (if (> amask (- #xFFFFFFFFFFFFFFFF whi))
                  map-hi
                  (logand (+ whi amask) (lognot amask))))
    (when (< wlo map-lo)
      (when (> amask (- #xFFFFFFFFFFFFFFFF map-lo))
        (setf (gu-copies u) (+ (gu-copies u) 1))
        (return-from gpuuma-plan +gpuuma-act-copy+))
      (setq wlo (logand (+ map-lo amask) (lognot amask))))
    (when (> whi map-hi)
      (setq whi (logand map-hi (lognot amask))))
    (when (or (>= wlo whi) (> wlo addr) (< whi end))
      (setf (gu-copies u) (+ (gu-copies u) 1))
      (return-from gpuuma-plan +gpuuma-act-copy+))
    ;; Expand to non-overlapping union with any existing active imports
    (let ((ulo wlo)
          (uhi whi)
          (cnt (gu-active-count u))
          (act (gu-active u))
          (bases (gu-base u))
          (sizes (gu-size u)))
      (declare (type u64 ulo uhi) (type u32 cnt))
      (dotimes (i cnt)
        (let* ((slot (aref act i))
               (b (aref bases slot))
               (s (aref sizes slot))
               (e (gpuuma-add-sat b s)))
          (declare (type u32 slot) (type u64 b s e))
          (when (= (gpuuma-spans-overlap-p ulo (- uhi ulo) b s) 1)
            (when (< b ulo) (setq ulo b))
            (when (> e uhi) (setq uhi e)))))
      (let ((usz (- uhi ulo)))
        (declare (type u64 usz))
        ;; Check refused-span cache before asking the driver
        (when (= (gpuuma-refused-overlap-p u ulo usz) 1)
          (setf (gu-refused-skips u) (+ (gu-refused-skips u) 1)
                (gu-copies u) (+ (gu-copies u) 1))
          (return-from gpuuma-plan +gpuuma-act-copy+))
        (setf (gu-misses u) (+ (gu-misses u) 1)
              (gu-plan-base u) ulo
              (gu-plan-size u) usz
              (gu-plan-offset u) (- addr ulo))
        +gpuuma-act-import+))))

(defun gpuuma-commit (u base size handle submit-seq)
  "Install newly imported HANDLE covering [BASE, BASE + SIZE).  Retires any
   overlapping active imports (and the LRU import if at +GPUUMA-MAX+ cap) into
   gu-drop-* with gu-wait-submit.  Returns assigned slot < +GPUUMA-MAX+."
  (declare (type gpuuma u) (type u64 base size handle submit-seq))
  (setf (gu-drop-count u) 0
        (gu-wait-submit u) 0)
  (when (or (= size 0) (= handle 0))
    (return-from gpuuma-commit +gpuuma-max+))
  ;; Retire any overlapping imports so active windows remain strictly disjoint
  (let ((i 0))
    (declare (type u32 i))
    (loop
      (when (>= i (gu-active-count u)) (return))
      (let* ((slot (aref (gu-active u) i))
             (b (aref (gu-base u) slot))
             (s (aref (gu-size u) slot)))
        (declare (type u32 slot) (type u64 b s))
        (if (= (gpuuma-spans-overlap-p base size b s) 1)
            (progn
              (gpuuma-drop-push u slot)
              (gpuuma-remove-slot u slot))
            (setq i (+ i 1))))))
  ;; If still full, evict LRU slot
  (when (>= (gu-active-count u) +gpuuma-max+)
    (let ((victim (gpuuma-pick-lru-slot u)))
      (declare (type u32 victim))
      (when (< victim +gpuuma-max+)
        (gpuuma-drop-push u victim)
        (gpuuma-remove-slot u victim))))
  (let ((slot (gpuuma-alloc-slot u)))
    (declare (type u32 slot))
    (when (>= slot +gpuuma-max+)
      (return-from gpuuma-commit +gpuuma-max+))
    (let ((pos (gu-active-count u)))
      (declare (type u32 pos))
      (setf (aref (gu-base u) slot) base
            (aref (gu-size u) slot) size
            (aref (gu-handle u) slot) handle
            (aref (gu-last-present u) slot) (gu-present-seq u)
            (aref (gu-last-submit u) slot) submit-seq
            (aref (gu-used u) slot) 1
            (aref (gu-active u) pos) slot
            (aref (gu-active-pos u) slot) pos
            (gu-active-count u) (+ pos 1)
            (gu-imports-made u) (+ (gu-imports-made u) 1)
            (gu-imported-bytes u) (+ (gu-imported-bytes u) size)
            (gu-plan-slot u) slot))
    (when (> submit-seq (gu-bound-submit u))
      (setf (gu-bound-submit u) submit-seq))
    slot))

(defun gpuuma-refuse (u base size)
  "Record [BASE, BASE + SIZE) as refused by the host driver for +GPUUMA-IDLE-PRESENTS+."
  (declare (type gpuuma u) (type u64 base size))
  (setf (gu-imports-failed u) (+ (gu-imports-failed u) 1))
  (when (= size 0) (return-from gpuuma-refuse nil))
  (let ((exp (+ (gu-present-seq u) +gpuuma-idle-presents+))
        (rused (gu-ref-used u))
        (rbase (gu-ref-base u))
        (rsize (gu-ref-size u))
        (rexp (gu-ref-expire u))
        (slot +gpuuma-refused-max+)
        (oldest 0)
        (oldest-exp #xFFFFFFFF))
    (declare (type u32 exp slot oldest oldest-exp))
    (dotimes (i +gpuuma-refused-max+)
      (if (= (aref rused i) 0)
          (when (= slot +gpuuma-refused-max+) (setq slot i))
          (when (< (aref rexp i) oldest-exp)
            (setq oldest i oldest-exp (aref rexp i)))))
    (when (= slot +gpuuma-refused-max+)
      (setq slot oldest))
    (when (= (aref rused slot) 0)
      (setf (gu-ref-count u) (+ (gu-ref-count u) 1)))
    (setf (aref rbase slot) base
          (aref rsize slot) size
          (aref rexp slot) exp
          (aref rused slot) 1))
  nil)

(defun gpuuma-invalidate (u addr size)
  "Drop every active import overlapping [ADDR, ADDR + SIZE) into gu-drop-* and
   set gu-wait-submit; also clear overlapping refused spans and front-written
   pages.  Returns drop count.  Must be called before unmap, decommit, or
   gpuown page-trap arming."
  (declare (type gpuuma u) (type u64 addr size))
  (setf (gu-drop-count u) 0
        (gu-wait-submit u) 0)
  (when (= size 0) (return-from gpuuma-invalidate 0))
  (let ((i 0))
    (declare (type u32 i))
    (loop
      (when (>= i (gu-active-count u)) (return))
      (let* ((slot (aref (gu-active u) i))
             (b (aref (gu-base u) slot))
             (s (aref (gu-size u) slot)))
        (declare (type u32 slot) (type u64 b s))
        (if (= (gpuuma-spans-overlap-p addr size b s) 1)
            (progn
              (gpuuma-drop-push u slot)
              (gpuuma-remove-slot u slot))
            (setq i (+ i 1))))))
  ;; Clear overlapping refused spans (backing pages are changing)
  (let ((rused (gu-ref-used u))
        (rbase (gu-ref-base u))
        (rsize (gu-ref-size u)))
    (dotimes (j +gpuuma-refused-max+)
      (when (and (/= (aref rused j) 0)
                 (= (gpuuma-spans-overlap-p addr size (aref rbase j) (aref rsize j)) 1))
        (setf (aref rused j) 0)
        (when (> (gu-ref-count u) 0)
          (setf (gu-ref-count u) (- (gu-ref-count u) 1))))))
  ;; Clear overlapping front-written pages and bulk spans
  (gpuuma-front-clear-range u addr size)
  (gu-drop-count u))

(defun gpuuma-note-front-write (u addr size)
  "Mark 4 KiB pages in [ADDR, ADDR + SIZE) as front-end written.  For bulk
   writes (>512 pages / >2 MiB), retires overlapping active imports via
   gpuuma-invalidate and records the span in gu-front-bulk-* so every page in
   the range routes cleanly to copy.  Returns the highest last-submit of any
   overlapping active import (0 if none) so the caller can wait once."
  (declare (type gpuuma u) (type u64 addr size))
  (when (= size 0) (return-from gpuuma-note-front-write 0))
  (let ((wait-sub 0)
        (cnt (gu-active-count u))
        (act (gu-active u))
        (bases (gu-base u))
        (sizes (gu-size u))
        (subs (gu-last-submit u)))
    (declare (type u64 wait-sub) (type u32 cnt))
    (dotimes (i cnt)
      (let ((slot (aref act i)))
        (declare (type u32 slot))
        (when (= (gpuuma-spans-overlap-p addr size (aref bases slot) (aref sizes slot)) 1)
          (let ((sub (aref subs slot)))
            (declare (type u64 sub))
            (when (> sub wait-sub) (setq wait-sub sub))))))
    (let* ((last-byte (gpuuma-add-sat addr (- size 1)))
           (p0 (ash addr (- +gpuuma-page-shift+)))
           (p1 (ash last-byte (- +gpuuma-page-shift+)))
           (span (+ (- p1 p0) 1)))
      (declare (type u64 last-byte p0 p1 span))
      (if (<= span 512)
          (let ((pg p0))
            (declare (type u64 pg))
            (dotimes (k (the u32 span))
              (declare (ignore k))
              (gpuuma-front-insert-page u pg)
              (setq pg (+ pg 1))))
          (progn
            (gpuuma-invalidate u addr size)
            (let ((slot (gu-front-bulk-next u)))
              (declare (type u32 slot))
              (when (= (aref (gu-front-bulk-used u) slot) 0)
                (setf (gu-front-bulk-count u) (+ (gu-front-bulk-count u) 1)))
              (setf (aref (gu-front-bulk-base u) slot) addr
                    (aref (gu-front-bulk-size u) slot) size
                    (aref (gu-front-bulk-used u) slot) 1
                    (gu-front-bulk-next u) (logand (+ slot 1) 7))))))
    (when (> wait-sub 0)
      (setf (gu-front-waits u) (+ (gu-front-waits u) 1)))
    wait-sub))

(defun gpuuma-advance-present (u)
  "Advance present clock by 1, retire active imports idle for >= +GPUUMA-IDLE-PRESENTS+
   into gu-drop-*, and expire old refused spans.  Returns drop count."
  (declare (type gpuuma u))
  (setf (gu-drop-count u) 0
        (gu-wait-submit u) 0
        (gu-present-seq u) (+ (gu-present-seq u) 1))
  (let ((now (gu-present-seq u))
        (i 0))
    (declare (type u32 now i))
    (loop
      (when (>= i (gu-active-count u)) (return))
      (let* ((slot (aref (gu-active u) i))
             (lp (aref (gu-last-present u) slot)))
        (declare (type u32 slot lp))
        (if (and (>= now lp) (>= (- now lp) +gpuuma-idle-presents+))
            (progn
              (gpuuma-drop-push u slot)
              (gpuuma-remove-slot u slot))
            (setq i (+ i 1)))))
    (let ((rused (gu-ref-used u))
          (rexp (gu-ref-expire u)))
      (dotimes (j +gpuuma-refused-max+)
        (when (and (/= (aref rused j) 0) (>= now (aref rexp j)))
          (setf (aref rused j) 0)
          (when (> (gu-ref-count u) 0)
            (setf (gu-ref-count u) (- (gu-ref-count u) 1)))))))
  (gu-drop-count u))

(defun gpuuma-bound-submit (u)
  "Highest submit-seq that bound guest memory in place (for guest release fencing)."
  (declare (type gpuuma u))
  (gu-bound-submit u))
