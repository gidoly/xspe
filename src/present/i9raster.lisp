;;;; i9raster.lisp - compute rasterizer on the Intel i915/xe GPU host (XSPE_GPU=i915, cfl):
;;;; gputrack N-in-flight submission ring, 4 KiB dirty-chunk upload tracking, SIMD16 grvi915 pipelines,
;;;; batched 2D GPGPU_WALKER dispatches with per-submit cap, bindings through the binding table, readback,
;;;; picture output, and pipelined deferred FNV-1a RGB hashes (shared ring via rastring.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs over i9frame.lisp's freebsd-drm device (*I9*), genxml 2D GPGPU_WALKER batches (checked by
;;;; bcheck.lisp on every exec), grvi915.lisp's SAT-proved gen 9 SIMD16 EU compiler (*GRV-GROUP-LOG2* = 4),
;;;; and gputrack.lisp's shared 4 KiB page/range tracker and N-in-flight submission & fence ring.
;;;;
;;;; BO layout (allocated on PRESENT-RASTER-MEMORY alongside i9frame's BOs 0..1, within +DRM-BOS+ = 8):
;;;;   batches[0..N-1]  N disjoint batch BOs (*I9R-BATCH-SLOT-BYTES* each; GEM_WAIT targets each slot's BO)
;;;;   state            compiled EU code [0..*I9R-CODE-BYTES*), the surface state's page [*I9R-IDD-BASE*..+4K): each
;;;;                    pipeline's IDD for each slot, each slot's binding table, the RENDER_SURFACE_STATEs,
;;;;                    N disjoint CURBE slices [*I9R-CURBE-BASE* + GT-SLOT-KA-OFF ..)
;;;;   data (<= 16 MiB) binding 0  local memory   [0 .. *I9R-MEM-BYTES*)            row stride *SX-MEM-W*
;;;;                    binding 1  parameter blk  [*I9R-UP-OFF* + at ..)           N disjoint upload slices
;;;;                    binding 2  picture output [*I9R-OUT-OFF* + pic-off ..)     N disjoint RGBA8 slices
;;;;                    binding 3  bulk upload    [*I9R-UP-OFF* + at + 1024 ..)    bulk data words (UP K)
;;;;
;;;; Synchronization & N-in-flight pipelining (gputrack.lisp, N = 1..3):
;;;;   - Multiple dispatches batch into the active slot's batch BO with MEDIA_STATE_FLUSH + DC-flush
;;;;     PIPE_CONTROL between dispatches, bounded by *I9R-MAX-SUBMIT-DISPATCHES* (default 256) so heavy
;;;;     batches never trip i915 hangcheck.
;;;;   - End of frame (PRESENT-FRAME-END) and mid-frame early flushes submit asynchronously via i915-drm-exec-file
;;;;     without a wait, rotating across N disjoint batch/CURBE/upload/picture-output slices. The slot keeps the
;;;;     sync file of its own batch.
;;;;   - I9R-LOOK asks the oldest slots' files whether they are done, at each frame's end, before a slot is taken and
;;;;     when the run loop's wait wakes for one (HOST-DEV-WATCH), and retires those: their deferred RGB picture hashes and screen shows come in strict FIFO frame order. It
;;;;     never waits. GPUTRACK-SLOT-ACQUIRE waits only when all N slots are still running, for the oldest.
;;;;   - Each wait that blocks is counted by its reason with its time (*I9R-WAIT-N*, PRESENT-RASTER-STATUS).
;;;;   - Explicit CPU readbacks (PRESENT-RASTER-READ, PRESENT-RASTER-HASH-RGB, PRESENT-RASTER-FLUSH,
;;;;     PRESENT-RASTER-HASHES-SETTLE) and dirty CPU uploads sync through GPUTRACK-WAIT-FOR-FENCE / -WAIT-ALL.

(in-package :present)

(defconstant +put-span-words+ 262144 "maximum u32 span words copied in one call (matching hosts.lisp)")
(defconstant +i9r-param-bytes+ 512 "parameter block alignment & size (matching raster.lisp)")
(defconstant +i9r-curbe-stride+ 64 "per-dispatch CURBE stride in state BO (64-byte aligned, 1 GRF + pad)")
(defconstant +i9r-idd-stride+ 32 "INTERFACE_DESCRIPTOR_DATA byte size (32-byte aligned)")
(defconstant +i9r-max-pipes+ 512 "maximum compiled grvi915 compute pipelines")
;; the surface state's region, from *I9R-IDD-BASE* (the surface state's base, inside its 64 KiB window)
(defconstant +i9r-bindings+ 4 "a slot's binding table: binding K of a graph is its entry K")
(defconstant +i9r-table-at+ (* 3 +i9r-max-pipes+ +i9r-idd-stride+) "the slots' binding tables, 32 bytes each, after the IDDs")
(defconstant +i9r-surface-at+ (+ +i9r-table-at+ 128) "the surfaces, 64 bytes each: 0 local memory, 1 upload, 2 on the slots' pictures")
(defconstant +i9r-surface-bytes+ (* (ceiling (+ +i9r-surface-at+ 512) 4096) 4096) "page-aligned bytes reserved for IDDs, binding tables and surfaces (< 64 KiB)")
(defconstant +i9r-rb-words+ 1048576 "4 MiB CPU readback staging buffer")
(defconstant +i9r-rb-bytes+ (* +i9r-rb-words+ 4))
(defconstant +i9r-slot-max+ #x1000000 "16 MiB max single i915-drm BO (+DRM-SLOT+)")
(defconstant +i9r-batch-preamble-dw+ 64 "max dwords for batch preamble (PIPELINE_SELECT, SBA, MEDIA_VFE_STATE)")
(defconstant +i9r-dispatch-dw+ 40 "max dwords per batched dispatch (CURBE, IDL, GPGPU_WALKER, FLUSH, PC)")
(defconstant +i9r-batch-reserve-dw+ 8 "dwords reserved for MI_BATCH_BUFFER_END + MI_NOOP alignment")

;; Configurable region sizes, ring depth, and per-submit dispatch cap (tests may shrink before PRESENT-RASTER-MEMORY)
(declaim (type u32 *i9r-batch-bytes* *i9r-code-bytes* *i9r-curbe-bytes* *i9r-up-bytes* *i9r-out-bytes*
               *i9r-ring-slots* *i9r-max-submit-dispatches*))
(defparameter *i9r-batch-bytes* #x30000 "192 KiB total batch BO budget across ring slots")
(defparameter *i9r-code-bytes*  #x20000 "128 KiB EU shader pool inside state BO")
(defparameter *i9r-curbe-bytes* #x30000 "192 KiB total CURBE ring inside state BO across ring slots")
(defparameter *i9r-up-bytes*    #x400000 "4 MiB total upload / parameter / bulk-data ring in data BO")
(defparameter *i9r-out-bytes*   #x600000 "6 MiB total RGBA8 picture output ring in data BO")
(defparameter *i9r-ring-slots*  0 "in-flight ring depth (0 = gputrack budget default 2..3; 1..3 explicit)")
(defparameter *i9r-max-submit-dispatches* 256 "maximum dispatches per batch submission to prevent i915 hangcheck")

;;; ---- buffer facts, coherence ops (PR 9) and passes/barriers (PR 10) (src/core/bufplan.lisp) ------
;;; The plan takes *I9R-BO-DATA* for write-combined (:host-wc), as it is where the GPU does not share the last-level
;;; cache and on xe; an i915 that shares it has the buffer cached (I915-DRM-ALLOC-RW), and what follows is right there
;;; too. In-place CPU reads of the upload slices break a fact in the plan:
;;; the solver forces :shadow for :param-words (CURBE r1.1..r1.7 filled from *I9R-PARAM-SHADOW*) and :drop
;;; for :row-hash. GPU-written outputs read back by the CPU (out) move to :host-wb with :inv-before-cpu-read
;;; (DRM_IOCTL_I915_GEM_SET_DOMAIN CPU) on non-coherent hosts (:llc-coherent 0) and to :host-cached with zero
;;; cache ops on coherent LLC/xe hosts (:llc-coherent 1). Passes derive pre-dispatch PIPE_CONTROL barriers
;;; and mem digest invalidation from bufplan-barrier / bufplan-invalidates.

(define-buffer-host :i915
  :memories ((:host-wc :where :host :cpu :wc :gpu :local)
             (:host-wb :where :host :cpu :cached :gpu :local :ops (:clean :inv))
             (:host-cached :where :host :cpu :cached :gpu :local :when :llc-coherent)
             (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :write :host-wc) nil) ((:gpu :read :host-wc) nil) ((:cpu :read :host-wc) nil)
          ((:cpu :read :host-wb) 10000) ((:cpu :read :host-cached) 8000)
          ((:gpu :write :host-wb) 25000) ((:gpu :write :host-cached) 20000)
          ((:cpu :write :system) nil) ((:cpu :hash) nil) ((:call :ffi) nil) ((:gpu :dispatch) nil))
  :classes (:llc-coherent)
  :engines ((:cpu-copy) (:gpu-compute))
  :barrier-today :visible
  :in-flight 1)
(define-buffer :i915 data :memory :host-wc :writer :cpu :ring 1 :bytes 2097152
  :access (((:cpu :write :mem) :bytes 1) ((:gpu :read :mem) :bytes 1))
  :cpu-reads ((:param-words :kind :value :bytes 28 :count 1000
                            :terms (((:cpu :read :mem) :bytes 1) ((:call :ffi) :words 1))
                            :shadow (((:cpu :write :system) :bytes 1)))
              (:row-hash :kind :check :bytes 524288 :hit 0
                         :terms (((:cpu :read :mem) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1))
                         :saves (((:gpu :read :mem) :bytes 1) ((:gpu :dispatch) :n 1)))))
(define-buffer :i915 mem :memory :host-wc :writer :gpu :ring 1)
(define-buffer :i915 out :memory (:any-of :host-wc :host-wb :host-cached) :writer :gpu :ring 3 :bytes 1146880
  :access (((:gpu :write :mem) :bytes 1))
  :cpu-reads ((:hash :kind :value :bytes 1146880 :terms (((:cpu :read :mem) :bytes 1)))))
(define-buffer-pass :i915 draws :reads (mem data) :writes ((mem :region)))
(define-buffer-pass :i915 picture :reads (mem data) :writes ((out :region)))
(define-buffer-pass :i915 hash :agent :cpu :reads (out))
(define-buffer-pass :i915 cpu-read :agent :cpu :reads (mem))

;;; ---- run-time state (Data-Oriented, zero dynamic allocation) -------------------------------------

(define-raster-ring-state i9r :mem-bits 16 :chunk-hashes nil :param-shadow t)

(declaim (type u8 *i9r-last-pass*)
         (type s32 *i9r-bo-batch* *i9r-bo-state* *i9r-bo-data*)
         (type (simple-array s32 (3)) *i9r-bo-batches* *i9r-slot-file*)
         (type (simple-array u64 (4)) *i9r-wait-n* *i9r-wait-ns*) (type u8 *i9r-wait-why*) (type u64 *i9r-looks* *i9r-wake-looks*)
         (type (simple-array u8 (512)) *i9r-pipe-pass*)
         (type (simple-array u32 (1048576)) *i9r-rb*)
         (type u32 *i9r-mem-bytes*
               *i9r-code-limit* *i9r-idd-base* *i9r-curbe-base* *i9r-state-total*
               *i9r-batch-slot-bytes* *i9r-ka-slot-bytes*
               *i9r-up-off* *i9r-out-off*
               *i9r-code-pos* *i9r-batch-pos* *i9r-ka-pos* *i9r-last-block-at*
               *i9r-emit-map* *i9r-emit-at*
               *i9r-barriers-visible* *i9r-barriers-wait* *i9r-barriers-elided*
               *i9r-cache-cleans* *i9r-cache-invs*)
         (type u64 *i9r-last-dispatch-fence*))

(defparameter *i9r-last-pass* 0 "PR 10 last pass in active batch: 0 :none, 1 draws, 2 picture")
(defparameter *i9r-bo-batch* -1)
(defparameter *i9r-bo-state* -1)
(defparameter *i9r-bo-data* -1)
(defvar *i9r-bo-batches*        (make-array 3 :element-type 's32 :initial-element -1))
(defvar *i9r-slot-file*         (make-array 3 :element-type 's32 :initial-element -1)
  "the sync file of each slot's batch, -1 none: its own, so that the oldest one's end is not the newest one's")
;; the waits that block, by their reason: 0 no slot is free, 1 the processor touches the picture memory, 2 all has to end,
;; 3 shaded fragments that the processor writes to the surfaces (i9fragment.lisp)
(defvar *i9r-wait-n*            (make-array 4 :element-type 'u64 :initial-element 0))
(defvar *i9r-wait-ns*           (make-array 4 :element-type 'u64 :initial-element 0))
(defparameter *i9r-wait-why* 0)
(defparameter *i9r-looks* 0)       ; slots found done by a look, with no wait
(defparameter *i9r-wake-looks* 0)  ; those of them found when the run loop's wait woke
(bufplan-read-case (:i915 data :row-hash)
  (:in-place
   (declaim (type (simple-array u64 (4096)) *i9r-chunk-hashes*))
   (defvar *i9r-chunk-hashes* (make-array 4096 :element-type 'u64 :initial-element 0)))
  (:drop nil))
(defvar *i9r-pipe-pass*         (make-array 512 :element-type 'u8  :initial-element 1)
  "PR 10 pass kind per pipeline: 1 draws (writes mem), 2 picture (writes out only)")
(defvar *i9r-rb*                (make-array 1048576 :element-type 'u32 :initial-element 0))
(defparameter *i9r-mem-bytes* 0)
(defparameter *i9r-code-limit* 0)
(defparameter *i9r-idd-base* 0)
(defparameter *i9r-curbe-base* 0)
(defparameter *i9r-state-total* 0)
(defparameter *i9r-batch-slot-bytes* 0)
(defparameter *i9r-ka-slot-bytes* 0)
(defparameter *i9r-up-off* 0)
(defparameter *i9r-out-off* 0)
(defparameter *i9r-code-pos* 0)
(defparameter *i9r-batch-pos* 0)
(defparameter *i9r-ka-pos* 0)
(defparameter *i9r-last-block-at* #xFFFFFFFF)
(defparameter *i9r-emit-map* 0)
(defparameter *i9r-emit-at* 0)
(defparameter *i9r-barriers-visible* 0 "PR 10 DC-flush PIPE_CONTROL barriers emitted")
(defparameter *i9r-barriers-wait* 0 "PR 10 CS-stall-only PIPE_CONTROL barriers emitted (no DC flush)")
(defparameter *i9r-barriers-elided* 0 "PR 10 redundant barriers elided by bufplan-barrier")
(defparameter *i9r-cache-cleans* 0 "PR 9 GEM_SET_DOMAIN clean ops emitted")
(defparameter *i9r-cache-invs* 0 "PR 9 GEM_SET_DOMAIN invalidate ops emitted")
(defparameter *i9r-last-dispatch-fence* 0)

;;; ---- gen 9 multi-dispatch batch & state emission helpers -----------------------------------------

(defun i9r-emit-put (w)
  "append dword W to *I9R-EMIT-MAP* at *I9R-EMIT-AT*"
  (declare (type u32 w))
  (host-dev-map-write32 *i9r-emit-map* *i9r-emit-at* w)
  (setq *i9r-emit-at* (+ *i9r-emit-at* 4))
  nil)

(defmacro i9r-cmd (name &rest values)
  `(isa.i915::i915-emit i9r-emit-put :cmd ,name ,@values))

(defun i9r-pipe-control (flush)
  "PIPE_CONTROL: 0 CS stall + PC flush, 1 + DC flush, 2 + state/const/tex/instr cache invalidation"
  (declare (type u32 flush))
  (cond ((= flush 2)
         (i9r-cmd "PIPE_CONTROL" ("Command Streamer Stall Enable" 1) ("Texture Cache Invalidation Enable" 1)
                  ("Constant Cache Invalidation Enable" 1) ("State Cache Invalidation Enable" 1)
                  ("Instruction Cache Invalidate Enable" 1)))
        ((= flush 1)
         (i9r-cmd "PIPE_CONTROL" ("Command Streamer Stall Enable" 1) ("Pipe Control Flush Enable" 1)
                  ("DC Flush Enable" 1)))
        (t (i9r-cmd "PIPE_CONTROL" ("Command Streamer Stall Enable" 1) ("Pipe Control Flush Enable" 1)))))

(defun i9r-idd-off (idx s)
  "the byte of pipeline IDX's INTERFACE_DESCRIPTOR_DATA for ring slot S in *I9R-BO-STATE*"
  (declare (type u32 idx s))
  (+ *i9r-idd-base* (* +i9r-idd-stride+ (+ (* idx 3) s))))

(defun i9r-write-surfaces ()
  "the RENDER_SURFACE_STATEs of *I9R-BO-DATA*'s parts (local memory, the upload ring, each slot's picture) and each
   slot's binding table: 0 local memory, 1 and 3 the upload ring, 2 its picture. An access past a part's end is
   dropped or reads 0, never another part's"
  (let ((sm (aref (drm-map *i9*) *i9r-bo-state*)) (db (aref (drm-gpu *i9*) *i9r-bo-data*)))
    (declare (type u32 sm) (type u64 db))
    (flet ((surface-at (k) (declare (type u32 k)) (+ +i9r-surface-at+ (* 64 k))))
      (isa.i915::i915-raw-surface sm (+ *i9r-idd-base* (surface-at 0)) db *i9r-mem-bytes*)
      (isa.i915::i915-raw-surface sm (+ *i9r-idd-base* (surface-at 1)) (+ db *i9r-up-off*) *i9r-up-total*)
      (dotimes (s 3)
        ;; a slot the ring does not have has the first one's picture
        (let ((n (if (< s (gputrack:gt-slot-count gputrack:*gputrack*)) s 0))
              (table (+ *i9r-idd-base* +i9r-table-at+ (* 32 s))))
          (declare (type u32 n table))
          (isa.i915::i915-raw-surface sm (+ *i9r-idd-base* (surface-at (+ 2 s)))
                                      (+ db *i9r-out-off* (gputrack:gputrack-slot-pic-off gputrack:*gputrack* n))
                                      *i9r-pic-slot-bytes*)
          (host-dev-map-write32 sm table (surface-at 0))
          (host-dev-map-write32 sm (+ table 4) (surface-at 1))
          (host-dev-map-write32 sm (+ table 8) (surface-at (+ 2 s)))
          (host-dev-map-write32 sm (+ table 12) (surface-at 1))))))
  nil)

(defun i9r-write-idd (idx s ksp)
  "write pipeline IDX's 32-byte INTERFACE_DESCRIPTOR_DATA for ring slot S in *I9R-BO-STATE*: kernel KSP, S's binding
   table"
  (declare (type u32 idx s ksp))
  (setq *i9r-emit-map* (aref (drm-map *i9*) *i9r-bo-state*)
        *i9r-emit-at* (i9r-idd-off idx s))
  (isa.i915::i915-emit i9r-emit-put :struct "INTERFACE_DESCRIPTOR_DATA"
                       ("Kernel Start Pointer" ksp)
                       ("Constant URB Entry Read Length" 1)
                       ("Constant URB Entry Read Offset" 0)
                       ("Number of Threads in GPGPU Thread Group" 1)
                       ("Binding Table Pointer" (+ +i9r-table-at+ (* 32 s)))
                       ("Binding Table Entry Count" +i9r-bindings+))
  nil)

(defun i9r-batch-begin ()
  "emit gen 9 GPGPU batch preamble (PIPELINE_SELECT, STATE_BASE_ADDRESS, MEDIA_VFE_STATE) into active batch BO"
  (let* ((d *i9*)
         (sb (aref (drm-gpu d) *i9r-bo-state*))
         (db (aref (drm-gpu d) *i9r-bo-data*))
         (spages (wrap 32 (floor (aref (isa.i915::drm-bytes d) *i9r-bo-state*) 4096)))
         (dpages (wrap 32 (floor (aref (isa.i915::drm-bytes d) *i9r-bo-data*) 4096)))
         (threads (* (isa.i915::cs-model :max-cs-threads) (drm-subslices d))))
    (declare (type u64 sb db) (type u32 spages dpages threads))
    (setq *i9r-emit-map* (aref (drm-map d) *i9r-bo-batch*)
          *i9r-emit-at* 0)
    (i9r-pipe-control 0)
    (i9r-cmd "PIPELINE_SELECT" ("Pipeline Selection" "GPGPU") ("Mask Bits" 3))
    (i9r-pipe-control 0)
    (i9r-cmd "STATE_BASE_ADDRESS"
             ("General State Base Address" db) ("General State Base Address Modify Enable" 1)
             ("General State MOCS" isa.i915::+cs-mocs+) ("General State Buffer Size" dpages)
             ("General State Buffer Size Modify Enable" 1) ("Stateless Data Port Access MOCS" isa.i915::+cs-mocs+)
             ("Surface State Base Address" (+ sb *i9r-idd-base*)) ("Surface State Base Address Modify Enable" 1)
             ("Surface State MOCS" isa.i915::+cs-mocs+)
             ("Dynamic State Base Address" sb) ("Dynamic State Base Address Modify Enable" 1)
             ("Dynamic State MOCS" isa.i915::+cs-mocs+) ("Dynamic State Buffer Size" spages)
             ("Dynamic State Buffer Size Modify Enable" 1)
             ("Indirect Object Base Address" sb) ("Indirect Object Base Address Modify Enable" 1)
             ("Indirect Object MOCS" isa.i915::+cs-mocs+) ("Indirect Object Buffer Size" spages)
             ("Indirect Object Buffer Size Modify Enable" 1)
             ("Instruction Base Address" sb) ("Instruction Base Address Modify Enable" 1)
             ("Instruction MOCS" isa.i915::+cs-mocs+) ("Instruction Buffer Size" spages)
             ("Instruction Buffer size Modify Enable" 1))
    (i9r-pipe-control 2)
    (i9r-cmd "MEDIA_VFE_STATE" ("Maximum Number of Threads" (- threads 1)) ("Number of URB Entries" 2)
             ("CURBE Allocation Size" 2))
    (i9r-pipe-control 0)
    (setq *i9r-batch-pos* *i9r-emit-at*))
  nil)

(defun i9r-barrier-code (prev next)
  "PR 10: map (bufplan-barrier (:i915 PREV NEXT)) to 0 :none, 1 :wait, 2 :visible, 3 :host"
  (declare (type u8 prev next))
  (macrolet ((bk (a b)
               (ecase (macroexpand (list 'bufplan-barrier (list :i915 a b)))
                 (:none 0) (:wait 1) (:visible 2) (:host 3))))
    (cond ((= prev 0) 0)
          ((= prev 1) (cond ((= next 1) (bk draws draws))
                            ((= next 2) (bk draws picture))
                            ((= next 3) (bk draws hash))
                            (t (bk draws cpu-read))))
          ((= prev 2) (cond ((= next 1) (bk picture draws))
                            ((= next 2) (bk picture picture))
                            ((= next 3) (bk picture hash))
                            (t (bk picture cpu-read))))
          (t 0))))

(defun i9r-pass-invalidates-mem-p (pass)
  "PR 10: 1 when PASS makes mem digests stale per (bufplan-invalidates (:i915 PASS mem)), else 0"
  (declare (type u8 pass))
  (macrolet ((inv (p)
               (if (eq (macroexpand (list 'bufplan-invalidates (list :i915 p 'mem))) :none) 0 1)))
    (cond ((= pass 1) (inv draws))
          ((= pass 2) (inv picture))
          (t 0))))

(defun i9r-sync-out-for-cpu ()
  "PR 9: invalidate CPU cache before reading GPU-written output when bufplan-buffer-obliged requires it
   (emitted on non-coherent :host-wb, elided on coherent LLC :host-cached)"
  (when (and (= *i9r-open* 1) (>= *i9r-bo-data* 0)
             (bufplan-buffer-obliged (:i915 out) :inv-before-cpu-read))
    (setq *i9r-cache-invs* (+ *i9r-cache-invs* 1))
    (i915-drm-sync-cache *i9* (wrap 8 *i9r-bo-data*) 2))
  nil)

(defun i9r-read-map ()
  "the map of *I9R-BO-DATA* that the processor reads what the GPU wrote through: the cached one, which is the one it
   writes through as well where I915-DRM-ALLOC-RW gives one for both"
  (i915-drm-read-map *i9* (wrap 8 *i9r-bo-data*)))

(defun i9r-sync-data-for-gpu ()
  "PR 9: clean CPU cache before GPU reads upload data when bufplan-buffer-obliged requires it (nil on :host-wc)"
  (when (and (= *i9r-open* 1) (>= *i9r-bo-data* 0)
             (bufplan-buffer-obliged (:i915 data) :clean-before-gpu-read))
    (setq *i9r-cache-cleans* (+ *i9r-cache-cleans* 1))
    (i915-drm-sync-cache *i9* (wrap 8 *i9r-bo-data*) 1))
  nil)

(defun i9r-batch-dispatch (curbe-off idd-off gx gy pass)
  "append one 2D SIMD16 GPGPU_WALKER preceded by the exact hazard-driven barrier from bufplan-barrier"
  (declare (type u32 curbe-off idd-off gx gy) (type u8 pass))
  (when (= *i9r-batch-pos* 0)
    (i9r-batch-begin))
  (setq *i9r-emit-map* (aref (drm-map *i9*) *i9r-bo-batch*)
        *i9r-emit-at* *i9r-batch-pos*)
  (let ((bk (i9r-barrier-code *i9r-last-pass* pass)))
    (declare (type u8 bk))
    (cond ((= bk 0)
           (when (/= *i9r-last-pass* 0)
             (setq *i9r-barriers-elided* (+ *i9r-barriers-elided* 1))))
          ((= bk 1)
           (i9r-cmd "MEDIA_STATE_FLUSH")
           (i9r-pipe-control 0)
           (setq *i9r-barriers-wait* (+ *i9r-barriers-wait* 1)))
          (t
           (i9r-cmd "MEDIA_STATE_FLUSH")
           (i9r-pipe-control 1)
           (setq *i9r-barriers-visible* (+ *i9r-barriers-visible* 1)))))
  (i9r-cmd "MEDIA_CURBE_LOAD" ("CURBE Total Data Length" 64) ("CURBE Data Start Address" curbe-off))
  (i9r-cmd "MEDIA_INTERFACE_DESCRIPTOR_LOAD" ("Interface Descriptor Total Length" 32)
           ("Interface Descriptor Data Start Address" idd-off))
  (i9r-cmd "GPGPU_WALKER" ("SIMD Size" 1) ("Thread Width Counter Maximum" 0)
           ("Thread Group ID X Dimension" gx) ("Thread Group ID Y Dimension" gy)
           ("Thread Group ID Z Dimension" 1) ("Right Execution Mask" #xFFFF) ("Bottom Execution Mask" #xFFFFFFFF))
  (setq *i9r-last-pass* pass
        *i9r-batch-pos* *i9r-emit-at*)
  nil)

(defun i9r-batch-finish ()
  "append final visibility flush (when pending) + MI_BATCH_BUFFER_END (+ MI_NOOP alignment) -> total dwords"
  (setq *i9r-emit-map* (aref (drm-map *i9*) *i9r-bo-batch*)
        *i9r-emit-at* *i9r-batch-pos*)
  (when (/= *i9r-last-pass* 0)
    (i9r-cmd "MEDIA_STATE_FLUSH")
    (i9r-pipe-control 1)
    (setq *i9r-barriers-visible* (+ *i9r-barriers-visible* 1)
          *i9r-last-pass* 0))
  (i9r-cmd "MI_BATCH_BUFFER_END")
  (when (= (logand *i9r-emit-at* 7) 4)
    (i9r-cmd "MI_NOOP"))
  (setq *i9r-batch-pos* *i9r-emit-at*)
  (ash *i9r-emit-at* -2))

;;; ---- gputrack backend hooks (the slot's sync file, else GEM_WAIT / SYNCOBJ_WAIT; deferred FNV-1a RGB hashing) ------

(defun gputrack:gputrack-wait-fence (fence)
  "gputrack backend hook: block until the batch of FENCE ends, by its slot's sync file, or by I915-DRM-WAIT on its buffer
   where there is none; counted by *I9R-WAIT-WHY* -> 1 ok, 0 fail/timeout"
  (declare (type u64 fence))
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0))
    (return-from gputrack:gputrack-wait-fence 0))
  (let ((tr gputrack:*gputrack*)
        (bo -1) (file -1) (t0 (host-dev-now-ns)) (ok 0))
    (declare (type s32 bo file) (type u64 t0) (type u8 ok))
    (dotimes (s gputrack:+gputrack-max-slots+)
      (when (= (aref (gputrack:gt-slot-fence tr) s) fence)
        (setq bo (aref *i9r-bo-batches* s) file (aref *i9r-slot-file* s))
        (return)))
    (when (< bo 0)
      (setq bo *i9r-bo-batch*))
    (when (< bo 0)
      (return-from gputrack:gputrack-wait-fence 1))
    (setq ok (if (>= file 0) (i915-drm-fence-wait file) (i915-drm-wait *i9* (wrap 8 bo))))
    (incf (aref *i9r-wait-n* *i9r-wait-why*))
    (incf (aref *i9r-wait-ns* *i9r-wait-why*) (- (host-dev-now-ns) t0))
    ok))

(defun i9r-files-close (all)
  "close the sync files of the slots that are no longer in flight; ALL 1: every one"
  (declare (type u8 all))
  (dotimes (s gputrack:+gputrack-max-slots+)
    (when (and (>= (aref *i9r-slot-file* s) 0)
               (or (= all 1) (/= (aref (gputrack:gt-slot-state gputrack:*gputrack*) s) 2)))
      (host-dev-unwatch (aref *i9r-slot-file* s))
      (host-dev-close (aref *i9r-slot-file* s))
      (setf (aref *i9r-slot-file* s) -1)))
  nil)

(define-raster-ring-shows i9r
  :gpu-guard (= *i9-gpu* 0)
  :pre-drain ((i9r-files-close 0))
  :hash-extra-guard (< *i9r-bo-data* 0)
  :hash-pre-body ((i9r-sync-out-for-cpu))
  :hash-let ((dm (i9r-read-map))
             (base (+ *i9r-out-off* pic-off)))
  :hash-let-vars (dm base)
  :hash-read-px (host-dev-map-read32 dm (+ base (* i 4)))
  :show-guard (>= *i9r-bo-data* 0)
  :show-let ((dm (i9r-read-map))
             (base (+ *i9r-out-off* (gputrack:gputrack-slot-pic-off gputrack:*gputrack* s))))
  :show-let-vars (dm base)
  :show-pre-body ((i9r-sync-out-for-cpu))
  :show-read-px (host-dev-map-read32 dm (+ base (* i 4)))
  :before-wait ((setq *i9r-wait-why* 2))
  :wait-fail (i9-gpu-failed))

;;; ---- sync-file look & slot acquisition -----------------------------------------------------------

(defun i9r-look ()
  "retire the slots whose batches are done, the oldest first, and show their pictures: it never waits. A slot with no
   sync file ends the look: only a wait can tell"
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0)) (return-from i9r-look nil))
  (let ((tr gputrack:*gputrack*) (done 0))
    (declare (type u32 done))
    (loop while (> (gputrack:gt-slot-in-flight tr) 0)
          do (let* ((s (gputrack:gt-slot-tail tr)) (file (aref *i9r-slot-file* s)))
               (declare (type u32 s) (type s32 file))
               (unless (and (>= file 0) (= (i915-drm-fence-ready file) 1)) (return))
               (gputrack:gputrack-poll-complete tr (aref (gputrack:gt-slot-fence tr) s))
               (incf done)))
    (when (> done 0)
      (incf *i9r-looks* done)
      (i9r-drain-retired-shows)))
  nil)

;; what the run loop's wait calls when a batch it watches is done (HOST-DEV-WATCH)
(define-entry present-look "present_look" ()
  (let ((before *i9r-looks*))
    (declare (type u64 before))
    (i9r-look)
    (setq *i9r-wake-looks* (+ *i9r-wake-looks* (- *i9r-looks* before))))
  nil)

(defun i9r-ensure-slot ()
  "acquire the active gputrack ring slot (waiting ONLY on the oldest slot when full) and reset its cursors -> 1 or 0"
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0))
    (return-from i9r-ensure-slot 0))
  (let ((tr gputrack:*gputrack*))
    (when (/= (gputrack:gt-slot-acquired tr) 0)
      (return-from i9r-ensure-slot 1))
    (i9r-look)
    (setq *i9r-wait-why* 0)
    (let ((s (gputrack:gputrack-slot-acquire tr)))
      (declare (type u32 s))
      (when (= s #xFFFFFFFF)
        (return-from i9r-ensure-slot (i9-gpu-failed)))
      (i9r-drain-retired-shows)
      (setf (aref *i9r-slot-hash-set* s) 0
            (aref *i9r-slot-show-pending* s) 0
            (aref *i9r-slot-show-fence* s) 0)
      (setq *i9r-slot* s
            *i9r-bo-batch* (aref *i9r-bo-batches* s)
            *i9r-batch-pos* 0
            *i9r-ka-pos* 0
            *i9r-up-pos* 0
            *i9r-pending* 0
            *i9r-last-pass* 0)
      1)))

;;; ---- BO lifecycle & budget-driven ring allocation ------------------------------------------------

(defun i9r-reset-state (clear-bos)
  (declare (type u8 clear-bos))
  (i9r-files-close 1)
  (dotimes (k 4) (setf (aref *i9r-wait-n* k) 0 (aref *i9r-wait-ns* k) 0))
  (setq *i9r-looks* 0 *i9r-wake-looks* 0)
  (dotimes (s gputrack:+gputrack-max-slots+)
    (when (/= clear-bos 0)
      (setf (aref *i9r-bo-batches* s) -1))
    (setf (aref *i9r-slot-hash-set* s) 0
          (aref *i9r-slot-show-pending* s) 0
          (aref *i9r-slot-show-fence* s) 0
          (aref *i9r-slot-show-w* s) 0
          (aref *i9r-slot-show-h* s) 0))
  (when (/= clear-bos 0)
    (setq *i9r-bo-batch* -1 *i9r-bo-state* -1 *i9r-bo-data* -1))
  (gputrack:gputrack-reset gputrack:*gputrack*)
  (setq *i9r-open* 0 *i9r-npipes* 0 *i9r-code-pos* 0
        *i9r-batch-pos* 0 *i9r-ka-pos* 0 *i9r-up-pos* 0 *i9r-pending* 0 *i9r-last-pass* 0
        *i9r-gpu-wrote-vram* 0 *i9r-gpu-write-fence* 0 *i9r-last-dispatch-fence* 0
        *i9r-track-hi* 0 *i9r-slot* 0 *i9r-last-out-off* 0
        *i9r-last-block-at* #xFFFFFFFF
        *i9r-up-total* 0 *i9r-out-total* 0
        *i9r-barriers-visible* 0 *i9r-barriers-wait* 0 *i9r-barriers-elided* 0
        *i9r-cache-cleans* 0 *i9r-cache-invs* 0)
  (i9r-param-shadow-clear)
  nil)

(defun i9r-ensure-bo (old size read)
  "reuse BO OLD if still valid on *I9* with at least SIZE bytes, else allocate a new BO, READ 1 for one that the
   processor reads as well as writes -> index or -1"
  (declare (type s32 old) (type u32 size) (type u8 read))
  (let ((d *i9*))
    (if (and (>= old 0) (< old (drm-nbos d)) (>= (aref (isa.i915::drm-bytes d) old) size))
        old
        (if (= read 1) (i915-drm-alloc-rw d size) (i915-drm-alloc d size)))))

(defun present-raster-memory (width height bits)
  "allocate gputrack-budgeted N-in-flight batch, state, and data BOs on *I9* for WIDTH x HEIGHT x BITS -> 0 or negative"
  (declare (type u32 width height bits))
  (when (or (= *i9-open* 0) (= *i9-gpu* 0))
    (return-from present-raster-memory -1))
  (when (or (= width 0) (= height 0)
            (/= (logand width (- width 1)) 0)
            (/= (logand height (- height 1)) 0)
            (and (/= bits 16) (/= bits 32)))
    (return-from present-raster-memory -2))
  (when (= *i9r-open* 1)
    (present-raster-hashes-settle)
    (i9r-reset-state 0))
  (let ((mem-bytes (* width height 4)))
    (declare (type u32 mem-bytes))
    ;; Predict N-in-flight budget via gputrack, then partition configured BO caps across N disjoint slices
    (gputrack:gputrack-predict-budget *i9r-budget* (wrap 64 mem-bytes) *i9r-ring-slots* 0 0 0 gputrack:+gputrack-chunk-bytes+)
    (let* ((n-slots (gputrack:gtb-slots *i9r-budget*))
           (batch-slot (i9r-slot-slice *i9r-batch-bytes* n-slots))
           (ka-slot (i9r-slot-slice *i9r-curbe-bytes* n-slots))
           (up-slot (i9r-slot-slice *i9r-up-bytes* n-slots))
           (pic-slot (i9r-slot-slice *i9r-out-bytes* n-slots))
           (code-lim (i9r-align-up (max 4096 *i9r-code-bytes*) 4096))
           (idd-base code-lim)
           (curbe-base (+ idd-base +i9r-surface-bytes+))
           (ka-total (* n-slots ka-slot))
           ;; the surface state is 64 KiB from its base (the binding table entries are offsets)
           (state-total (max (+ idd-base #x10000) (+ curbe-base ka-total)))
           (up-off (i9r-align-up mem-bytes 4096))
           (up-total (* n-slots up-slot))
           (out-off (+ up-off up-total))
           (out-total (* n-slots pic-slot))
           (data-total (+ out-off out-total))
           (bo-ok 1))
      (declare (type u32 n-slots batch-slot ka-slot up-slot pic-slot code-lim idd-base curbe-base
                     ka-total state-total up-off up-total out-off out-total data-total bo-ok))
      (when (or (= batch-slot 0) (= ka-slot 0) (= up-slot 0) (= pic-slot 0)
                (> batch-slot +i9r-slot-max+) (> state-total +i9r-slot-max+) (> data-total +i9r-slot-max+))
        (return-from present-raster-memory -2))
      (setf (gputrack:gtb-ib-slot-bytes *i9r-budget*) batch-slot
            (gputrack:gtb-kernarg-slot-bytes *i9r-budget*) ka-slot
            (gputrack:gtb-upload-slot-bytes *i9r-budget*) up-slot
            (gputrack:gtb-pic-slot-bytes *i9r-budget*) pic-slot
            (gputrack:gtb-upload-ring-bytes *i9r-budget*) (wrap 64 up-total))
      (gputrack:gputrack-apply-budget gputrack:*gputrack* 0 *i9r-budget*)
      (dotimes (s n-slots)
        (let ((b (i9r-ensure-bo (aref *i9r-bo-batches* s) batch-slot 0)))
          (declare (type s32 b))
          (setf (aref *i9r-bo-batches* s) b)
          (when (< b 0) (setq bo-ok 0))))
      (setq *i9r-bo-batch* (aref *i9r-bo-batches* 0)
            *i9r-bo-state* (i9r-ensure-bo *i9r-bo-state* state-total 0)
            *i9r-bo-data*  (i9r-ensure-bo *i9r-bo-data* data-total 1))
      (when (or (= bo-ok 0) (< *i9r-bo-batch* 0) (< *i9r-bo-state* 0) (< *i9r-bo-data* 0))
        (i9r-reset-state 0)
        (return-from present-raster-memory -2))
      (let ((dm (aref (drm-map *i9*) *i9r-bo-data*))
            (nwords (ash mem-bytes -2)))
        (declare (type u32 dm nwords))
        (dotimes (i nwords)
          (host-dev-map-write32 dm (* i 4) 0)))
      (setq isel::*grv-group-log2* 4
            *sx-mem-w* width *sx-mem-h* height *sx-mem-bits* bits
            *i9r-mem-w* width *i9r-mem-h* height *i9r-mem-bits* bits
            *i9r-mem-bytes* mem-bytes
            *i9r-code-limit* code-lim *i9r-idd-base* idd-base *i9r-curbe-base* curbe-base
            *i9r-state-total* state-total
            *i9r-batch-slot-bytes* batch-slot *i9r-ka-slot-bytes* ka-slot
            *i9r-up-slot-bytes* up-slot *i9r-pic-slot-bytes* pic-slot
            *i9r-up-off* up-off *i9r-up-total* up-total
            *i9r-out-off* out-off *i9r-out-total* out-total
            *i9r-slot* 0 *i9r-last-out-off* 0 *i9r-track-hi* 0
            *i9r-code-pos* 0 *i9r-batch-pos* 0 *i9r-ka-pos* 0 *i9r-up-pos* 0
            *i9r-pending* 0 *i9r-last-pass* 0 *i9r-npipes* 0 *i9r-out-w* 0 *i9r-out-h* 0
            *i9r-last-block-at* #xFFFFFFFF
            *i9r-gpu-wrote-vram* 0 *i9r-gpu-write-fence* 0 *i9r-last-dispatch-fence* 0
            *i9r-dispatches* 0 *i9r-submits* 0 *i9r-early* 0
            *i9r-uploads* 0 *i9r-reads* 0 *i9r-outputs* 0
            *i9r-barriers-visible* 0 *i9r-barriers-wait* 0 *i9r-barriers-elided* 0
            *i9r-cache-cleans* 0 *i9r-cache-invs* 0
            *i9r-open* 1)
      ;; the kernel's answer: without a shared last-level cache the plan takes the GEM_SET_DOMAIN cache ops
      (bufplan-set-class :i915 :llc-coherent (drm-llc *i9*))
      (i9r-param-shadow-clear)
      (i9r-write-surfaces)
      (when (= (i9r-ensure-slot) 0)
        (i9r-reset-state 0)
        (return-from present-raster-memory -2))
      0)))

;;; ---- pipeline compilation (grv -> grvi915 -> state BO EU code & IDDs) ----------------------------

(defun present-raster-module-failed (name)
  "say why shader NAME failed to compile on grv/grvi915"
  (declare (type string name))
  (host-write-string "gsvk: the ") (host-write-string name)
  (host-write-string " shader was not built: grv has ")
  (host-write-udec isel::*grv-n*) (host-write-string " nodes, why ")
  (host-write-udec isel::*grvi915-why*) (host-write-string ", kind ")
  (host-write-udec isel::*grvi915-why-kind*) (host-newline)
  nil)

(defun i9r-grv-uses-out-p ()
  "1 when the current grv graph accesses binding 2 (picture output), else 0"
  (let ((kl (isel::grv-kind "load"))
        (ks (isel::grv-kind "store"))
        (ka (isel::grv-kind "atomic-add"))
        (kn (isel::grv-kind "atomic-and"))
        (ko (isel::grv-kind "atomic-or"))
        (n isel::*grv-n*))
    (declare (type u32 kl ks ka kn ko n))
    (dotimes (x n 0)
      (let ((k (aref isel::*grv-kind* x)))
        (declare (type u32 k))
        (when (and (or (= k kl) (= k ks) (= k ka) (= k kn) (= k ko))
                   (= (aref isel::*grv-imm* x) 2))
          (return 1))))))

(defun i9r-grv-writes-mem-p ()
  "1 when the current grv graph writes binding 0 (local memory), else 0"
  (let ((ks (isel::grv-kind "store"))
        (ka (isel::grv-kind "atomic-add"))
        (kn (isel::grv-kind "atomic-and"))
        (ko (isel::grv-kind "atomic-or"))
        (n isel::*grv-n*))
    (declare (type u32 ks ka kn ko n))
    (dotimes (x n 0)
      (let ((k (aref isel::*grv-kind* x)))
        (declare (type u32 k))
        (when (and (or (= k ks) (= k ka) (= k kn) (= k ko))
                   (= (aref isel::*grv-imm* x) 0))
          (return 1))))))

(defun i9r-upload-kernel (idx)
  "compile current grv graph and write its EU code and an IDD for each ring slot into *I9R-BO-STATE*: the slot's
   binding table names its picture slice -> 1 or 0"
  (declare (type u32 idx))
  (setq isel::*grv-group-log2* 4)
  (dotimes (k +i9r-bindings+) (setf (aref isel::*be-binding* k) k))
  (let ((ninstr (isel::grvi915-compile)))
    (declare (type u32 ninstr))
    (when (= ninstr 0)
      (host-write-string "present: i915 raster shader refused by grvi915 (why ")
      (host-write-udec isel::*grvi915-why*)
      (host-write-string ", kind ")
      (host-write-udec isel::*grvi915-why-kind*)
      (host-write-string ")") (host-newline)
      (return-from i9r-upload-kernel 0))
    (let ((ksp (i9r-align-up *i9r-code-pos* 64))
          (bytes (* ninstr 16))
          (sm (aref (drm-map *i9*) *i9r-bo-state*)))
      (declare (type u32 ksp bytes sm))
      (when (> (+ ksp bytes) *i9r-code-limit*)
        (host-write-string "present: i915 state BO shader pool full") (host-newline)
        (return-from i9r-upload-kernel 0))
      (dotimes (k ninstr)
        (let ((lo (isa.i915::eu-code-lo k))
              (hi (isa.i915::eu-code-hi k)))
          (declare (type u64 lo hi))
          (host-dev-map-write32 sm (+ ksp (* 16 k)) (ldb (byte 32 0) lo))
          (host-dev-map-write32 sm (+ ksp (* 16 k) 4) (ldb (byte 32 32) lo))
          (host-dev-map-write32 sm (+ ksp (* 16 k) 8) (ldb (byte 32 0) hi))
          (host-dev-map-write32 sm (+ ksp (* 16 k) 12) (ldb (byte 32 32) hi))))
      (dotimes (s 3) (i9r-write-idd idx s ksp))
      (setq *i9r-code-pos* (+ ksp bytes))
      1)))

(defun present-raster-module-pipeline ()
  "compile the current grv graph with grvi915-compile (SIMD16) into *I9R-BO-STATE* -> 1..512, or 0"
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0) (>= *i9r-npipes* +i9r-max-pipes+))
    (return-from present-raster-module-pipeline 0))
  (let ((idx *i9r-npipes*))
    (declare (type u32 idx))
    (when (= (i9r-upload-kernel idx) 0)
      (return-from present-raster-module-pipeline 0))
    (setf (aref *i9r-pipe-pass* idx) (if (and (= (i9r-grv-uses-out-p) 1) (= (i9r-grv-writes-mem-p) 0)) 2 1))
    (setq *i9r-npipes* (+ idx 1))
    *i9r-npipes*))

;;; ---- asynchronous submission & auto-flush across the N-in-flight ring ----------------------------

(declaim (notinline i9r-on-submit))
(defun i9r-on-submit (batch-dwords)
  "test hook invoked right before i915-drm-exec (no-op in production builds)"
  (declare (type u32 batch-dwords) (ignore batch-dwords))
  nil)

(defun i9r-submit-async ()
  "submit active slot's batched dispatches asynchronously (NO GEM_WAIT) -> gputrack fence (>= 1), or 0"
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0) (= *i9r-pending* 0))
    (return-from i9r-submit-async 0))
  (let* ((s *i9r-slot*)
         (ndw (i9r-batch-finish)))
    (declare (type u32 s ndw))
    (i9r-sync-data-for-gpu)
    (i915-drm-uses-none *i9*)
    (i915-drm-uses *i9* (wrap 8 *i9r-bo-state*) +drm-read+)
    (i915-drm-uses *i9* (wrap 8 *i9r-bo-data*) +drm-written+)
    (i9r-on-submit ndw)
    (setq *i9r-submits* (+ *i9r-submits* 1)
          *i9r-pending* 0
          *i9r-batch-pos* 0)
    (i9r-files-close 0)
    (setf (aref *i9r-slot-file* s) (i915-drm-exec-file *i9* (wrap 8 *i9r-bo-batch*) ndw (i915-kmd-const "I915_EXEC_RENDER")))
    (when (= (aref *i9r-slot-file* s) -1)
      (setf (aref *i9r-slot-hash-set* s) 0
            (aref *i9r-slot-show-pending* s) 0
            (aref *i9r-slot-show-fence* s) 0)
      (i9-gpu-failed)
      (return-from i9r-submit-async 0))
    (let ((f (gputrack:gputrack-slot-submit gputrack:*gputrack*)))
      (declare (type u64 f))
      (setq *i9r-last-dispatch-fence* f)
      ;; the run loop's wait between two frames wakes at its end, and looks
      (when (>= (aref *i9r-slot-file* s) 0) (host-dev-watch (aref *i9r-slot-file* s)))
      f)))

(defun present-raster-flush ()
  "submit all pending dispatches and wait for all in-flight slots in FIFO order -> 1 or 0"
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0))
    (return-from present-raster-flush 0))
  (when (> *i9r-pending* 0)
    (when (= (i9r-submit-async) 0)
      (return-from present-raster-flush 0)))
  (i9r-wait-all))

(defun i9r-ensure-room (batch-dwords ka-bytes up-bytes for-dispatch)
  "advance to the next ring slot asynchronously when batch, CURBE, upload slice, or dispatch cap is reached -> 1 or 0"
  (declare (type u32 batch-dwords ka-bytes up-bytes for-dispatch))
  (when (= (i9r-ensure-slot) 0)
    (return-from i9r-ensure-room 0))
  (let ((batch-max (ash *i9r-batch-slot-bytes* -2))
        (cur-dw (ash *i9r-batch-pos* -2)))
    (declare (type u32 batch-max cur-dw))
    (when (or (> (+ +i9r-batch-preamble-dw+ batch-dwords +i9r-batch-reserve-dw+) batch-max)
              (> ka-bytes *i9r-ka-slot-bytes*)
              (> up-bytes *i9r-up-slot-bytes*))
      (return-from i9r-ensure-room 0))
    (let* ((need-dw (if (= cur-dw 0) (+ +i9r-batch-preamble-dw+ batch-dwords) batch-dwords))
           (cap-hit (and (/= for-dispatch 0)
                         (> *i9r-pending* 0)
                         (> *i9r-max-submit-dispatches* 0)
                         (>= *i9r-pending* *i9r-max-submit-dispatches*))))
      (declare (type u32 need-dw))
      (when (or cap-hit
                (> (+ cur-dw need-dw +i9r-batch-reserve-dw+) batch-max)
                (> (+ *i9r-ka-pos* ka-bytes) *i9r-ka-slot-bytes*)
                (> (+ *i9r-up-pos* up-bytes) *i9r-up-slot-bytes*))
        (if (> *i9r-pending* 0)
            (progn
              (setq *i9r-early* (+ *i9r-early* 1))
              (when (= (i9r-submit-async) 0)
                (return-from i9r-ensure-room 0))
              (when (= (i9r-ensure-slot) 0)
                (return-from i9r-ensure-room 0)))
            (setq *i9r-ka-pos* 0 *i9r-up-pos* 0))))
    1))

;;; ---- upload ring (per-slot disjoint parameter blocks, bulk data, and direct puts) ----------------

(define-raster-ring-ops i9r
  :int64-p 0
  :param-bytes +i9r-param-bytes+
  :param-shadow t
  :block-ensure-room (i9r-ensure-room +i9r-dispatch-dw+ +i9r-curbe-stride+ (* 2 +i9r-param-bytes+) 1)
  :block-data-ensure-room (i9r-ensure-room +i9r-dispatch-dw+ +i9r-curbe-stride+ need 1)
  :block-room-limit *i9r-up-slot-bytes*
  :block-room-ensure-room (i9r-ensure-room (* 32 +i9r-dispatch-dw+) (* 32 +i9r-curbe-stride+) bytes 1)
  :on-block-alloc ((setq *i9r-last-block-at* at))
  :on-block-data-alloc ((setq *i9r-last-block-at* at))
  :up-let ((dm (aref (drm-map *i9*) *i9r-bo-data*)))
  :up-let-vars (dm)
  :up-read32 (host-dev-map-read32 dm (+ *i9r-up-off* off))
  :up-write32 (host-dev-map-write32 dm (+ *i9r-up-off* off) val)
  :define-put-spans t
  :define-get t
  :rb-var *i9r-rb*
  :rb-bytes +i9r-rb-bytes+
  :define-xfer-stubs t)

;;; ---- 2D SIMD16 batched compute dispatch ----------------------------------------------------------

(defun present-raster-dispatch (pipeline at w h)
  "record a 2D SIMD16 GPGPU_WALKER dispatch of compiled PIPELINE (1..*I9R-NPIPES*) over W x H invocations
   into the active slot's batch BO -> 1 or 0"
  (declare (type u64 pipeline) (type u32 at w h))
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0) (= pipeline 0) (> pipeline *i9r-npipes*) (= w 0) (= h 0))
    (return-from present-raster-dispatch 0))
  (when (= (i9r-ensure-room +i9r-dispatch-dw+ +i9r-curbe-stride+ 0 1) 0)
    (return-from present-raster-dispatch 0))
  (let* ((idx (wrap 32 (- pipeline 1)))
         (tr gputrack:*gputrack*)
         (s *i9r-slot*)
         (dm (aref (drm-map *i9*) *i9r-bo-data*))
         (sm (aref (drm-map *i9*) *i9r-bo-state*))
         (curbe-off (+ *i9r-curbe-base* (gputrack:gputrack-slot-ka-off tr s) *i9r-ka-pos*))
         (idd-off (i9r-idd-off idx s))
         (gx (floor (+ w 15) 16)))
    (declare (type u32 idx s dm sm curbe-off idd-off gx))
    ;; Write :w (word 3) and :h (word 4) into the parameter block and its shadow (writer-writes-shadow)
    (when (<= (+ at 20) *i9r-up-total*)
      (host-dev-map-write32 dm (+ *i9r-up-off* at 12) w)
      (host-dev-map-write32 dm (+ *i9r-up-off* at 16) h))
    (when (= at *i9r-last-block-at*)
      (setf (aref *i9r-param-shadow* 3) w
            (aref *i9r-param-shadow* 4) h))
    ;; Populate 64-byte CURBE in active slot's slice: r1.0 = at, r1.1..r1.7 = param words (shadowed on :host-wc), pad 32B
    (host-dev-map-write32 sm curbe-off at)
    (bufplan-read-case (:i915 data :param-words)
      (:in-place
       (dotimes (k 7)
         (host-dev-map-write32 sm (+ curbe-off 4 (* k 4))
                               (if (<= (+ at (* k 4) 4) *i9r-up-total*)
                                   (host-dev-map-read32 dm (+ *i9r-up-off* at (* k 4)))
                                   0))))
      (:shadow
       (dotimes (k 7)
         (host-dev-map-write32 sm (+ curbe-off 4 (* k 4))
                               (aref *i9r-param-shadow* k)))))
    (dotimes (k 8)
      (host-dev-map-write32 sm (+ curbe-off 32 (* k 4)) 0))
    (setq *i9r-ka-pos* (+ *i9r-ka-pos* +i9r-curbe-stride+))
    (let ((pass (aref *i9r-pipe-pass* idx)))
      (declare (type u8 pass))
      (i9r-batch-dispatch curbe-off idd-off gx h pass)
      (setq *i9r-pending* (+ *i9r-pending* 1)
            *i9r-dispatches* (+ *i9r-dispatches* 1))
      (when (= (i9r-pass-invalidates-mem-p pass) 1)
        (setq *i9r-gpu-wrote-vram* 1
              *i9r-gpu-write-fence* (gputrack:gt-next-fence tr))))
    1))

;;; ---- local memory upload (4 KiB dirty tracking, hash-skip & coalescing) & readback ---------------

(bufplan-read-case (:i915 data :row-hash)
  (:in-place
   (defun i9r-hash-upload-row (dm byte-off nwords)
     "64-bit FNV-1a digest of NWORDS u32 words in *I9R-BO-DATA* starting at BYTE-OFF"
     (declare (type u32 dm byte-off nwords))
     (let ((h #xCBF29CE484222325))
       (declare (type u64 h))
       (dotimes (i nwords h)
         (setq h (gputrack:gputrack-hash-mix h (host-dev-map-read32 dm (+ byte-off (* i 4)))))))))
  (:drop nil))

(defun i9r-sync-vram-for-cpu ()
  "ensure prior GPU dispatches complete before CPU writes or reads local memory -> 1 or 0"
  (when (> *i9r-pending* 0)
    (when (= (i9r-submit-async) 0)
      (return-from i9r-sync-vram-for-cpu 0)))
  (when (> *i9r-last-dispatch-fence* 0)
    (setq *i9r-wait-why* 1)
    (when (= (gputrack:gputrack-wait-for-fence gputrack:*gputrack* *i9r-last-dispatch-fence*) 0)
      (return-from i9r-sync-vram-for-cpu (i9-gpu-failed)))
    (i9r-drain-retired-shows))
  1)

(defun i9r-copy-rect-to-mem (dm x y w h at)
  "CPU copy W x H elements from *I9R-BO-DATA* upload offset AT into local memory (X, Y, W, H)"
  (declare (type u32 dm x y w h at))
  (if (= *i9r-mem-bits* 16)
      (let ((off at))
        (declare (type u32 off))
        (dotimes (j h)
          (let ((row (* (+ y j) *i9r-mem-w*)))
            (declare (type u32 row))
            (dotimes (i w)
              (let* ((word (host-dev-map-read32 dm (+ *i9r-up-off* (logand off #xFFFFFFFC))))
                     (hv (if (= (logand off 2) 0) (logand word #xFFFF) (ldb (byte 16 16) word)))
                     (dst (* (+ row x i) 4)))
                (declare (type u32 word hv dst))
                (when (< dst *i9r-mem-bytes*)
                  (host-dev-map-write32 dm dst hv))
                (setq off (+ off 2)))))))
      (let ((off at))
        (declare (type u32 off))
        (dotimes (j h)
          (let ((row (* (+ y j) *i9r-mem-w*)))
            (declare (type u32 row))
            (dotimes (i w)
              (let ((dst (* (+ row x i) 4)))
                (declare (type u32 dst))
                (when (and (< dst *i9r-mem-bytes*) (<= (+ off 4) *i9r-up-total*))
                  (host-dev-map-write32 dm dst (host-dev-map-read32 dm (+ *i9r-up-off* off))))
                (setq off (+ off 4))))))))
  nil)

(define-raster-ring-upload i9r
  :gpu-guard (= *i9-gpu* 0)
  :ensure-room-expr (i9r-ensure-room 0 0 (+ bytes 16) 0)
  :up-let ((dm (aref (drm-map *i9*) *i9r-bo-data*)))
  :up-let-vars (dm)
  :row-hash-body
  (bufplan-read-case (:i915 data :row-hash)
    (:in-place
     (let ((row-up-words (ash row-up-bytes -2)))
       (declare (type u32 row-up-words))
       (dotimes (r h)
         (let* ((c (+ y r))
                (digest (i9r-hash-upload-row dm (+ *i9r-up-off* at (* r row-up-bytes)) row-up-words)))
           (declare (type u32 c) (type u64 digest))
           (when (= (gputrack:gputrack-check-chunk-hash tr c digest) 0)
             (setf (aref *i9r-chunk-hashes* r) digest))))))
    (:drop nil))
  :sync-before-copy (i9r-sync-vram-for-cpu)
  :copy-full-row-expr (i9r-copy-rect-to-mem dm 0 first w run src-at)
  :uploaded-hash-body
  (bufplan-read-case (:i915 data :row-hash)
    (:in-place
     (dotimes (k run)
       (gputrack:gputrack-chunk-uploaded-hash tr (+ first k) 0
                                              (aref *i9r-chunk-hashes* (+ rel-y k)))))
    (:drop
     (gputrack:gputrack-mark-uploaded tr
                                      (ash (wrap 64 first) gputrack:+gputrack-chunk-shift+)
                                      (ash (wrap 64 run) gputrack:+gputrack-chunk-shift+)
                                      0 0)))
  :copy-subrect-expr (i9r-copy-rect-to-mem dm x y w h at))

(defun present-raster-read (x y w h)
  "sync pending GPU work and copy rectangle (X, Y, W, H) from local memory into *I9R-RB* -> 0 or -1"
  (declare (type u32 x y w h))
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0) (= w 0) (= h 0))
    (return-from present-raster-read -1))
  (let ((bytes (* (if (= *i9r-mem-bits* 32) 4 2) w h))
        (dm (i9r-read-map)))
    (declare (type u32 bytes dm))
    (when (> bytes +i9r-rb-bytes+)
      (return-from present-raster-read -1))
    (when (= (i9r-sync-vram-for-cpu) 0)
      (return-from present-raster-read -1))
    (i9r-sync-out-for-cpu)
    (if (= *i9r-mem-bits* 16)
        (let ((off 0))
          (declare (type u32 off))
          (dotimes (j h)
            (let ((row (* (+ y j) *i9r-mem-w*)))
              (declare (type u32 row))
              (dotimes (i w)
                (let* ((src (* (+ row x i) 4))
                       (hv (if (< src *i9r-mem-bytes*) (logand (host-dev-map-read32 dm src) #xFFFF) 0))
                       (wi (ash off -2)))
                  (declare (type u32 src hv wi))
                  (if (= (logand off 2) 0)
                      (setf (aref *i9r-rb* wi) hv)
                      (setf (aref *i9r-rb* wi) (logior (aref *i9r-rb* wi) (ash hv 16))))
                  (setq off (+ off 2)))))))
        (let ((dst 0))
          (declare (type u32 dst))
          (dotimes (j h)
            (let ((row (* (+ y j) *i9r-mem-w*)))
              (declare (type u32 row))
              (dotimes (i w)
                (let ((src (* (+ row x i) 4)))
                  (declare (type u32 src))
                  (setf (aref *i9r-rb* dst) (if (< src *i9r-mem-bytes*) (host-dev-map-read32 dm src) 0))
                  (setq dst (+ dst 1))))))))
    (let* ((vram-addr (wrap 64 (* (+ (* y *i9r-mem-w*) x) 4)))
           (vram-end (wrap 64 (* (+ (* (+ y (- h 1)) *i9r-mem-w*) x w) 4)))
           (vram-bytes (if (> vram-end vram-addr) (- vram-end vram-addr) 0)))
      (declare (type u64 vram-addr vram-end vram-bytes))
      (when (> vram-bytes 0)
        (gputrack:gputrack-mark-downloaded gputrack:*gputrack* vram-addr vram-bytes 0)))
    (setq *i9r-reads* (+ *i9r-reads* 1))
    0))

(define-raster-ring-ops i9r :define-recs-stubs t :define-read-older-pages t)

;;; ---- picture output, pipelined frame presentation & deferred FNV-1a RGB hashing ------------------

(define-raster-ring-tail i9r
  :gpu-guard (= *i9-gpu* 0)
  :submit-for-hash (when (= (i9r-submit-async) 0) (return-from present-raster-hash-rgb 0))
  :submit-for-settle (i9r-submit-async)
  :before-settle-wait ((setq *i9r-wait-why* 2))
  :pre-frame-end ((i9r-look))
  :submit-for-frame (i9r-submit-async)
  :show-settled
  (if (= (present-picture *i9r-out-w* *i9r-out-h*) 1)
      (let ((dm (i9r-read-map))
            (base (+ *i9r-out-off* *i9r-last-out-off*))
            (n (* *i9r-out-w* *i9r-out-h*)))
        (declare (type u32 dm base n))
        (i9r-sync-out-for-cpu)
        (dotimes (i n)
          (present-picture-put i (host-dev-map-read32 dm (+ base (* i 4)))))
        (present-show)
        (setq *i9r-outputs* (+ *i9r-outputs* 1)))
      (present-show-black))
  :status-label "i915"
  :status-after-waits
  ((macrolet ((waits (what k)
                `(progn (host-write-string ,what) (host-write-udec (aref *i9r-wait-n* ,k)) (host-write-string " in ")
                        (host-write-udec (floor (aref *i9r-wait-ns* ,k) 1000)) (host-write-string " us"))))
     (waits " (no slot free " 0) (waits ", the processor's touch " 1) (waits ", to end all " 2)
     (when (> (aref *i9r-wait-n* 3) 0) (waits ", shaded fragments " 3)))
   (host-write-string "), found done without one ") (host-write-udec *i9r-looks*)
   (host-write-string " (") (host-write-udec *i9r-wake-looks*) (host-write-string " when the frame's wait woke)")))

(defun present-i9-raster-close ()
  "settle in-flight ring slots, print i915 rasterizer counts, and reset state on close when opened"
  (when (= *i9r-open* 1)
    (present-raster-hashes-settle)
    (present-raster-status)
    (i9r-reset-state 1))
  nil)
