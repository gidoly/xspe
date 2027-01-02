;;;; statememo.lisp - host-neutral draw/dispatch state & descriptor-binding memoization.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tracks bound programs/pipelines, UBO/SSBO/texture/sampler descriptor bindings,
;;;; dynamic raster/viewport/scissor/depth/stencil/blend state, and pass/target
;;;; signatures across consecutive draws and compute dispatches so every GPU host
;;;; backend can skip redundant re-validation, state emission, and descriptor writes
;;;; while guaranteeing exact invalidation on resource mutations, target/pass changes,
;;;; and frame/command-stream resets.
;;;;
;;;; Pure static-subset Lisp (zero consing, zero runtime funcall, directly lowerable
;;;; to C99 by ctil).  All slot arrays have fixed compile-time bounds and follow the
;;;; 0 = unbound/invalid convention.

(in-package :present)

(defconstant +gsm-max-ubos+ 32)
(defconstant +gsm-max-ssbos+ 16)
(defconstant +gsm-max-tex+ 32)
(defconstant +gsm-max-samplers+ 32)

(defconstant +gsm-bp-graphics+ 0)
(defconstant +gsm-bp-compute+ 1)

(defconstant +gsm-dirty-program+     #x001)
(defconstant +gsm-dirty-ubo+         #x002)
(defconstant +gsm-dirty-ssbo+        #x004)
(defconstant +gsm-dirty-tex+         #x008)
(defconstant +gsm-dirty-sampler+     #x010)
(defconstant +gsm-dirty-dyn-vp+      #x020)
(defconstant +gsm-dirty-dyn-sc+      #x040)
(defconstant +gsm-dirty-dyn-depth+   #x080)
(defconstant +gsm-dirty-dyn-raster+  #x100)
(defconstant +gsm-dirty-dyn-stencil+ #x200)
(defconstant +gsm-dirty-dyn-blend+   #x400)
(defconstant +gsm-dirty-target+      #x800)
(defconstant +gsm-dirty-desc-all+    #x01E)
(defconstant +gsm-dirty-dyn-all+     #x7E0)
(defconstant +gsm-dirty-all+         #xFFF)

(defstruct (gfx-state-memo (:conc-name gsm-))
  ;; Bind point identity (+gsm-bp-graphics+ or +gsm-bp-compute+) and stream context
  (bind-point 0 :type u8)
  (valid 0 :type u1)
  (cmd-id 0 :type u64)
  (pass-serial 0 :type u64)
  (rt-key 0 :type u64)
  (dirty-flags #xFFF :type u32)
  ;; Bound pipeline / program stage handles
  (program-valid 0 :type u1)
  (pipeline 0 :type u64)
  (layout 0 :type u64)
  (vs 0 :type u64)
  (fs 0 :type u64)
  (gs 0 :type u64)
  (tcs 0 :type u64)
  (tes 0 :type u64)
  (cs 0 :type u64)
  ;; Uniform / constant buffer bindings (32 slots)
  (ubo-active-mask 0 :type u32)
  (ubo-dirty-mask 0 :type u32)
  (ubo-valid (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (ubo-buf (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (ubo-va (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (ubo-off (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (ubo-size (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (ubo-gen (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  ;; Storage buffer bindings (16 slots)
  (ssbo-active-mask 0 :type u32)
  (ssbo-dirty-mask 0 :type u32)
  (ssbo-valid (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (16)))
  (ssbo-buf (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (16)))
  (ssbo-va (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (16)))
  (ssbo-off (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (16)))
  (ssbo-size (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (ssbo-write (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (16)))
  (ssbo-gen (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  ;; Sampled texture / image-view bindings (32 slots)
  (tex-active-mask 0 :type u32)
  (tex-dirty-mask 0 :type u32)
  (tex-valid (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (tex-view (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (tex-res (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (tex-layout (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (tex-gen (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  ;; Sampler bindings (32 slots)
  (smp-active-mask 0 :type u32)
  (smp-dirty-mask 0 :type u32)
  (smp-valid (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (smp-key (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  ;; Dynamic state shadow (bitmask of +gsm-dirty-dyn-*+ currently valid)
  (dyn-valid-mask 0 :type u32)
  (vp-x 0 :type u32) (vp-y 0 :type u32) (vp-w 0 :type u32) (vp-h 0 :type u32)
  (vp-min 0 :type u32) (vp-max 0 :type u32)
  (sc-x 0 :type s32) (sc-y 0 :type s32) (sc-w 0 :type u32) (sc-h 0 :type u32)
  (d-test 0 :type u8) (d-write 0 :type u8) (d-cmp 0 :type u8)
  (d-bounds-en 0 :type u8) (d-bounds-min 0 :type u32) (d-bounds-max 0 :type u32)
  (d-bias-en 0 :type u8) (d-bias-const 0 :type u32) (d-bias-slope 0 :type u32) (d-bias-clamp 0 :type u32)
  (r-cull 0 :type u8) (r-front 0 :type u8) (r-fill 0 :type u8) (r-depth-clip 0 :type u8) (r-topo 0 :type u32)
  (st-ref0 0 :type u32) (st-ref1 0 :type u32)
  (bc-r 0 :type u32) (bc-g 0 :type u32) (bc-b 0 :type u32) (bc-a 0 :type u32)
  ;; Telemetry counters
  (commits 0 :type u64)
  (fast-hits 0 :type u64)
  (dirty-commits 0 :type u64)
  (program-hits 0 :type u64)
  (program-misses 0 :type u64)
  (ubo-hits 0 :type u64)
  (ubo-misses 0 :type u64)
  (ssbo-hits 0 :type u64)
  (ssbo-misses 0 :type u64)
  (tex-hits 0 :type u64)
  (tex-misses 0 :type u64)
  (smp-hits 0 :type u64)
  (smp-misses 0 :type u64)
  (dyn-hits 0 :type u64)
  (dyn-misses 0 :type u64)
  (res-invalidations 0 :type u64)
  (range-invalidations 0 :type u64)
  (frame-resets 0 :type u64)
  (pass-resets 0 :type u64))

;;; ---- Reset & invalidation helpers --------------------------------------------------------------

(defun gsm-invalidate-program (m)
  "Invalidate the memoized pipeline/program binding on M (preserves layout for descriptor compatibility)."
  (declare (type gfx-state-memo m))
  (setf (gsm-program-valid m) 0
        (gsm-pipeline m) 0
        (gsm-vs m) 0 (gsm-fs m) 0 (gsm-gs m) 0
        (gsm-tcs m) 0 (gsm-tes m) 0 (gsm-cs m) 0
        (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-program+))
  nil)

(defun gsm-invalidate-descriptors (m)
  "Invalidate all memoized UBO, SSBO, texture, and sampler bindings on M."
  (declare (type gfx-state-memo m))
  (let ((uv (gsm-ubo-valid m))
        (sv (gsm-ssbo-valid m))
        (tv (gsm-tex-valid m))
        (mv (gsm-smp-valid m)))
    (dotimes (i +gsm-max-ubos+) (setf (aref uv i) 0))
    (dotimes (i +gsm-max-ssbos+) (setf (aref sv i) 0))
    (dotimes (i +gsm-max-tex+) (setf (aref tv i) 0))
    (dotimes (i +gsm-max-samplers+) (setf (aref mv i) 0)))
  (setf (gsm-ubo-active-mask m) 0
        (gsm-ubo-dirty-mask m) #xFFFFFFFF
        (gsm-ssbo-active-mask m) 0
        (gsm-ssbo-dirty-mask m) #xFFFF
        (gsm-tex-active-mask m) 0
        (gsm-tex-dirty-mask m) #xFFFFFFFF
        (gsm-smp-active-mask m) 0
        (gsm-smp-dirty-mask m) #xFFFFFFFF
        (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-desc-all+))
  nil)

(defun gsm-invalidate-dynamic (m &optional (mask +gsm-dirty-dyn-all+))
  "Invalidate dynamic-state groups selected by MASK (subset of +gsm-dirty-dyn-all+) on M."
  (declare (type gfx-state-memo m) (type u32 mask))
  (let ((dm (logand mask +gsm-dirty-dyn-all+)))
    (declare (type u32 dm))
    (when (/= dm 0)
      (setf (gsm-dyn-valid-mask m) (logand (gsm-dyn-valid-mask m) (logxor #xFFFFFFFF dm))
            (gsm-dirty-flags m) (logior (gsm-dirty-flags m) dm))))
  nil)

(defun gsm-reset (m)
  "Full frame/command-stream reset of M (preserves cumulative telemetry counters)."
  (declare (type gfx-state-memo m))
  (gsm-invalidate-program m)
  (gsm-invalidate-descriptors m)
  (setf (gsm-layout m) 0
        (gsm-dyn-valid-mask m) 0
        (gsm-cmd-id m) 0
        (gsm-pass-serial m) 0
        (gsm-rt-key m) 0
        (gsm-valid m) 0
        (gsm-dirty-flags m) +gsm-dirty-all+
        (gsm-frame-resets m) (+ (gsm-frame-resets m) 1))
  nil)

(defun gsm-reset-stats (m)
  "Zero all telemetry counters on M."
  (declare (type gfx-state-memo m))
  (setf (gsm-commits m) 0 (gsm-fast-hits m) 0 (gsm-dirty-commits m) 0
        (gsm-program-hits m) 0 (gsm-program-misses m) 0
        (gsm-ubo-hits m) 0 (gsm-ubo-misses m) 0
        (gsm-ssbo-hits m) 0 (gsm-ssbo-misses m) 0
        (gsm-tex-hits m) 0 (gsm-tex-misses m) 0
        (gsm-smp-hits m) 0 (gsm-smp-misses m) 0
        (gsm-dyn-hits m) 0 (gsm-dyn-misses m) 0
        (gsm-res-invalidations m) 0 (gsm-range-invalidations m) 0
        (gsm-frame-resets m) 0 (gsm-pass-resets m) 0)
  nil)

(defun gsm-reset-pass (m &optional (pass-serial 0) (rt-key 0) (drop-descriptors 0))
  "Reset pass-scoped state (target signature, bound program, and dynamic state) on M.
   When DROP-DESCRIPTORS is non-zero (e.g. Metal pass end destroys the encoder), also
   invalidates all memoized descriptor bindings and clears the bound layout."
  (declare (type gfx-state-memo m) (type u64 pass-serial rt-key) (type u8 drop-descriptors))
  (gsm-invalidate-program m)
  (gsm-invalidate-dynamic m +gsm-dirty-dyn-all+)
  (when (/= drop-descriptors 0)
    (gsm-invalidate-descriptors m)
    (setf (gsm-layout m) 0))
  (setf (gsm-pass-serial m) pass-serial
        (gsm-rt-key m) rt-key
        (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-target+)
        (gsm-pass-resets m) (+ (gsm-pass-resets m) 1))
  nil)

(defun gsm-begin-cmd (m cmd-id &optional (pass-serial 0) (rt-key 0))
  "Synchronize M with command stream CMD-ID and pass (PASS-SERIAL, RT-KEY).
   Returns 2 on full command-stream reset, 1 on pass/target change, 0 when unchanged."
  (declare (type gfx-state-memo m) (type u64 cmd-id pass-serial rt-key))
  (when (or (= cmd-id 0) (/= cmd-id (gsm-cmd-id m)))
    (gsm-reset m)
    (setf (gsm-cmd-id m) cmd-id
          (gsm-pass-serial m) pass-serial
          (gsm-rt-key m) rt-key)
    (return-from gsm-begin-cmd 2))
  (when (or (/= pass-serial (gsm-pass-serial m))
            (/= rt-key (gsm-rt-key m)))
    (gsm-reset-pass m pass-serial rt-key)
    (return-from gsm-begin-cmd 1))
  0)

(defun gsm-invalidate-resource (m res-id)
  "Surgically invalidate any bound texture, UBO, or SSBO slot referencing handle/ID RES-ID -> count invalidated.
   Strictly matches handle/resource IDs (ubo-buf, ssbo-buf, tex-res) and never matches VA-only bindings."
  (declare (type gfx-state-memo m) (type u64 res-id))
  (when (= res-id 0)
    (return-from gsm-invalidate-resource 0))
  (let ((hits 0)
        (uv (gsm-ubo-valid m)) (ub (gsm-ubo-buf m))
        (sv (gsm-ssbo-valid m)) (sb (gsm-ssbo-buf m))
        (tv (gsm-tex-valid m)) (tr (gsm-tex-res m)))
    (declare (type u32 hits))
    (dotimes (i +gsm-max-ubos+)
      (when (and (/= (aref uv i) 0) (/= (aref ub i) 0) (= (aref ub i) res-id))
        (setf (aref uv i) 0
              (gsm-ubo-dirty-mask m) (logior (gsm-ubo-dirty-mask m) (ash 1 i))
              (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-ubo+))
        (setq hits (+ hits 1))))
    (dotimes (i +gsm-max-ssbos+)
      (when (and (/= (aref sv i) 0) (/= (aref sb i) 0) (= (aref sb i) res-id))
        (setf (aref sv i) 0
              (gsm-ssbo-dirty-mask m) (logior (gsm-ssbo-dirty-mask m) (ash 1 i))
              (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-ssbo+))
        (setq hits (+ hits 1))))
    (dotimes (i +gsm-max-tex+)
      (when (and (/= (aref tv i) 0) (/= (aref tr i) 0) (= (the u64 (aref tr i)) res-id))
        (setf (aref tv i) 0
              (gsm-tex-dirty-mask m) (logior (gsm-tex-dirty-mask m) (ash 1 i))
              (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-tex+))
        (setq hits (+ hits 1))))
    (when (/= hits 0)
      (setf (gsm-res-invalidations m) (+ (gsm-res-invalidations m) hits)))
    hits))

(defun gsm-u64-sat-add (a b)
  "Saturating u64 addition A + B clamped at #xFFFFFFFFFFFFFFFF."
  (declare (type u64 a b))
  (let ((rem (- #xFFFFFFFFFFFFFFFF a)))
    (declare (type u64 rem))
    (if (> b rem) #xFFFFFFFFFFFFFFFF (+ a b))))

(defun gsm-ranges-overlap-p (a-base a-size b-base b-size)
  "1 when half-open address ranges [A-BASE, A-BASE + A-SIZE) and [B-BASE, B-BASE + B-SIZE) overlap (overflow-safe in u64)."
  (declare (type u64 a-base a-size b-base b-size))
  (if (or (= a-size 0) (= b-size 0))
      0
      (if (<= a-base b-base)
          (if (< (- b-base a-base) a-size) 1 0)
          (if (< (- a-base b-base) b-size) 1 0))))

(defun gsm-invalidate-range (m base size)
  "Surgically invalidate any VA-backed UBO or SSBO overlapping [BASE, BASE + SIZE) -> count invalidated.
   Strictly matches slots bound with a non-zero VA (ubo-va, ssbo-va) and never matches handle-only bindings."
  (declare (type gfx-state-memo m) (type u64 base size))
  (when (= size 0)
    (return-from gsm-invalidate-range 0))
  (let ((hits 0)
        (uv (gsm-ubo-valid m)) (uva (gsm-ubo-va m)) (uo (gsm-ubo-off m)) (us (gsm-ubo-size m))
        (sv (gsm-ssbo-valid m)) (sva (gsm-ssbo-va m)) (so (gsm-ssbo-off m)) (ss (gsm-ssbo-size m)))
    (declare (type u32 hits))
    (dotimes (i +gsm-max-ubos+)
      (when (and (/= (aref uv i) 0) (/= (aref uva i) 0))
        (let ((addr (gsm-u64-sat-add (aref uva i) (aref uo i)))
              (sz (the u64 (aref us i))))
          (declare (type u64 addr sz))
          (when (= (gsm-ranges-overlap-p addr sz base size) 1)
            (setf (aref uv i) 0
                  (gsm-ubo-dirty-mask m) (logior (gsm-ubo-dirty-mask m) (ash 1 i))
                  (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-ubo+))
            (setq hits (+ hits 1))))))
    (dotimes (i +gsm-max-ssbos+)
      (when (and (/= (aref sv i) 0) (/= (aref sva i) 0))
        (let ((addr (gsm-u64-sat-add (aref sva i) (aref so i)))
              (sz (the u64 (aref ss i))))
          (declare (type u64 addr sz))
          (when (= (gsm-ranges-overlap-p addr sz base size) 1)
            (setf (aref sv i) 0
                  (gsm-ssbo-dirty-mask m) (logior (gsm-ssbo-dirty-mask m) (ash 1 i))
                  (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-ssbo+))
            (setq hits (+ hits 1))))))
    (when (/= hits 0)
      (setf (gsm-range-invalidations m) (+ (gsm-range-invalidations m) hits)))
    hits))

;;; ---- Program / pipeline binding memoization ----------------------------------------------------

(defun gsm-bind-program (m pipeline layout vs fs gs tcs tes cs)
  "Memoize bound pipeline/layout/shader tuple -> 0 on cache hit, 1 when dirty and host must rebind.
   Invalidates incompatible descriptor state whenever LAYOUT changes."
  (declare (type gfx-state-memo m) (type u64 pipeline layout vs fs gs tcs tes cs))
  (if (and (= (gsm-program-valid m) 1)
           (= (gsm-pipeline m) pipeline)
           (= (gsm-layout m) layout)
           (= (gsm-vs m) vs)
           (= (gsm-fs m) fs)
           (= (gsm-gs m) gs)
           (= (gsm-tcs m) tcs)
           (= (gsm-tes m) tes)
           (= (gsm-cs m) cs))
      (progn
        (setf (gsm-program-hits m) (+ (gsm-program-hits m) 1))
        0)
      (progn
        (when (/= (gsm-layout m) layout)
          (gsm-invalidate-descriptors m))
        (setf (gsm-program-valid m) 1
              (gsm-pipeline m) pipeline
              (gsm-layout m) layout
              (gsm-vs m) vs (gsm-fs m) fs (gsm-gs m) gs
              (gsm-tcs m) tcs (gsm-tes m) tes (gsm-cs m) cs
              (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-program+)
              (gsm-program-misses m) (+ (gsm-program-misses m) 1))
        1)))

(defun gsm-bind-compute-program (m pipeline layout cs)
  "Memoize bound compute pipeline/layout/shader -> 0 on cache hit, 1 when dirty."
  (declare (type gfx-state-memo m) (type u64 pipeline layout cs))
  (gsm-bind-program m pipeline layout 0 0 0 0 0 cs))

;;; ---- Descriptor binding memoization (UBO / SSBO / Texture / Sampler) ---------------------------

(defun gsm-bind-ubo (m slot buf-id offset size gen &optional (va 0))
  "Memoize UBO binding at SLOT -> 0 on cache hit, 1 when dirty.
   BUF-ID tracks resource handle/ID invalidation; VA tracks address-range invalidation (0 = none)."
  (declare (type gfx-state-memo m) (type u32 slot size gen) (type u64 buf-id offset va))
  (when (>= slot +gsm-max-ubos+)
    (setf (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-ubo+)
          (gsm-ubo-misses m) (+ (gsm-ubo-misses m) 1))
    (return-from gsm-bind-ubo 1))
  (let ((uv (gsm-ubo-valid m))
        (ub (gsm-ubo-buf m))
        (uva (gsm-ubo-va m))
        (uo (gsm-ubo-off m))
        (us (gsm-ubo-size m))
        (ug (gsm-ubo-gen m))
        (bit (ash 1 slot)))
    (declare (type u32 bit))
    (if (and (= (aref uv slot) 1)
             (= (aref ub slot) buf-id)
             (= (aref uva slot) va)
             (= (aref uo slot) offset)
             (= (aref us slot) size)
             (= (aref ug slot) gen))
        (progn
          (setf (gsm-ubo-hits m) (+ (gsm-ubo-hits m) 1))
          0)
        (progn
          (setf (aref uv slot) 1
                (aref ub slot) buf-id
                (aref uva slot) va
                (aref uo slot) offset
                (aref us slot) size
                (aref ug slot) gen
                (gsm-ubo-active-mask m) (logior (gsm-ubo-active-mask m) bit)
                (gsm-ubo-dirty-mask m) (logior (gsm-ubo-dirty-mask m) bit)
                (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-ubo+)
                (gsm-ubo-misses m) (+ (gsm-ubo-misses m) 1))
          1))))

(defun gsm-bind-ubo-mask (m active-mask)
  "Synchronize active UBO slot mask; clears any deactivated slots -> 1 if mask changed, 0 if unchanged."
  (declare (type gfx-state-memo m) (type u32 active-mask))
  (let ((prev (gsm-ubo-active-mask m)))
    (declare (type u32 prev))
    (when (= prev active-mask)
      (return-from gsm-bind-ubo-mask 0))
    (let ((dropped (logand prev (logxor #xFFFFFFFF active-mask)))
          (uv (gsm-ubo-valid m)))
      (declare (type u32 dropped))
      (when (/= dropped 0)
        (dotimes (i +gsm-max-ubos+)
          (when (/= (logand dropped (ash 1 i)) 0)
            (setf (aref uv i) 0))))
      (setf (gsm-ubo-active-mask m) active-mask
            (gsm-ubo-dirty-mask m) (logior (gsm-ubo-dirty-mask m) (logxor prev active-mask))
            (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-ubo+)))
    1))

(defun gsm-bind-ssbo (m slot buf-id offset size write-p gen &optional (va 0))
  "Memoize SSBO binding at SLOT -> 0 on cache hit, 1 when dirty.
   BUF-ID tracks resource handle/ID invalidation; VA tracks address-range invalidation (0 = none)."
  (declare (type gfx-state-memo m) (type u32 slot size gen) (type u64 buf-id offset va) (type u8 write-p))
  (when (>= slot +gsm-max-ssbos+)
    (setf (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-ssbo+)
          (gsm-ssbo-misses m) (+ (gsm-ssbo-misses m) 1))
    (return-from gsm-bind-ssbo 1))
  (let ((sv (gsm-ssbo-valid m))
        (sb (gsm-ssbo-buf m))
        (sva (gsm-ssbo-va m))
        (so (gsm-ssbo-off m))
        (ss (gsm-ssbo-size m))
        (sw (gsm-ssbo-write m))
        (sg (gsm-ssbo-gen m))
        (bit (ash 1 slot)))
    (declare (type u32 bit))
    (if (and (= (aref sv slot) 1)
             (= (aref sb slot) buf-id)
             (= (aref sva slot) va)
             (= (aref so slot) offset)
             (= (aref ss slot) size)
             (= (aref sw slot) write-p)
             (= (aref sg slot) gen))
        (progn
          (setf (gsm-ssbo-hits m) (+ (gsm-ssbo-hits m) 1))
          0)
        (progn
          (setf (aref sv slot) 1
                (aref sb slot) buf-id
                (aref sva slot) va
                (aref so slot) offset
                (aref ss slot) size
                (aref sw slot) write-p
                (aref sg slot) gen
                (gsm-ssbo-active-mask m) (logior (gsm-ssbo-active-mask m) bit)
                (gsm-ssbo-dirty-mask m) (logior (gsm-ssbo-dirty-mask m) bit)
                (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-ssbo+)
                (gsm-ssbo-misses m) (+ (gsm-ssbo-misses m) 1))
          1))))

(defun gsm-bind-ssbo-mask (m active-mask)
  "Synchronize active SSBO slot mask; clears any deactivated slots -> 1 if mask changed, 0 if unchanged."
  (declare (type gfx-state-memo m) (type u32 active-mask))
  (let ((prev (gsm-ssbo-active-mask m))
        (am (logand active-mask #xFFFF)))
    (declare (type u32 prev am))
    (when (= prev am)
      (return-from gsm-bind-ssbo-mask 0))
    (let ((dropped (logand prev (logxor #xFFFF am)))
          (sv (gsm-ssbo-valid m)))
      (declare (type u32 dropped))
      (when (/= dropped 0)
        (dotimes (i +gsm-max-ssbos+)
          (when (/= (logand dropped (ash 1 i)) 0)
            (setf (aref sv i) 0))))
      (setf (gsm-ssbo-active-mask m) am
            (gsm-ssbo-dirty-mask m) (logior (gsm-ssbo-dirty-mask m) (logxor prev am))
            (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-ssbo+)))
    1))

(defun gsm-bind-tex (m slot view-handle res-id layout gen)
  "Memoize sampled texture / view binding at SLOT -> 0 on cache hit, 1 when dirty."
  (declare (type gfx-state-memo m) (type u32 slot res-id layout gen) (type u64 view-handle))
  (when (>= slot +gsm-max-tex+)
    (setf (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-tex+)
          (gsm-tex-misses m) (+ (gsm-tex-misses m) 1))
    (return-from gsm-bind-tex 1))
  (let ((tv (gsm-tex-valid m))
        (tview (gsm-tex-view m))
        (tr (gsm-tex-res m))
        (tl (gsm-tex-layout m))
        (tg (gsm-tex-gen m))
        (bit (ash 1 slot)))
    (declare (type u32 bit))
    (if (and (= (aref tv slot) 1)
             (= (aref tview slot) view-handle)
             (= (aref tr slot) res-id)
             (= (aref tl slot) layout)
             (= (aref tg slot) gen))
        (progn
          (setf (gsm-tex-hits m) (+ (gsm-tex-hits m) 1))
          0)
        (progn
          (setf (aref tv slot) 1
                (aref tview slot) view-handle
                (aref tr slot) res-id
                (aref tl slot) layout
                (aref tg slot) gen
                (gsm-tex-active-mask m) (logior (gsm-tex-active-mask m) bit)
                (gsm-tex-dirty-mask m) (logior (gsm-tex-dirty-mask m) bit)
                (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-tex+)
                (gsm-tex-misses m) (+ (gsm-tex-misses m) 1))
          1))))

(defun gsm-bind-tex-mask (m active-mask)
  "Synchronize active texture unit mask; clears any deactivated slots -> 1 if mask changed, 0 if unchanged."
  (declare (type gfx-state-memo m) (type u32 active-mask))
  (let ((prev (gsm-tex-active-mask m)))
    (declare (type u32 prev))
    (when (= prev active-mask)
      (return-from gsm-bind-tex-mask 0))
    (let ((dropped (logand prev (logxor #xFFFFFFFF active-mask)))
          (tv (gsm-tex-valid m)))
      (declare (type u32 dropped))
      (when (/= dropped 0)
        (dotimes (i +gsm-max-tex+)
          (when (/= (logand dropped (ash 1 i)) 0)
            (setf (aref tv i) 0))))
      (setf (gsm-tex-active-mask m) active-mask
            (gsm-tex-dirty-mask m) (logior (gsm-tex-dirty-mask m) (logxor prev active-mask))
            (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-tex+)))
    1))

(defun gsm-bind-sampler (m slot sampler-key)
  "Memoize sampler binding at SLOT -> 0 on cache hit, 1 when dirty."
  (declare (type gfx-state-memo m) (type u32 slot) (type u64 sampler-key))
  (when (>= slot +gsm-max-samplers+)
    (setf (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-sampler+)
          (gsm-smp-misses m) (+ (gsm-smp-misses m) 1))
    (return-from gsm-bind-sampler 1))
  (let ((mv (gsm-smp-valid m))
        (mk (gsm-smp-key m))
        (bit (ash 1 slot)))
    (declare (type u32 bit))
    (if (and (= (aref mv slot) 1)
             (= (aref mk slot) sampler-key))
        (progn
          (setf (gsm-smp-hits m) (+ (gsm-smp-hits m) 1))
          0)
        (progn
          (setf (aref mv slot) 1
                (aref mk slot) sampler-key
                (gsm-smp-active-mask m) (logior (gsm-smp-active-mask m) bit)
                (gsm-smp-dirty-mask m) (logior (gsm-smp-dirty-mask m) bit)
                (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-sampler+)
                (gsm-smp-misses m) (+ (gsm-smp-misses m) 1))
          1))))

(defun gsm-bind-sampler-mask (m active-mask)
  "Synchronize active sampler unit mask; clears any deactivated slots -> 1 if mask changed, 0 if unchanged."
  (declare (type gfx-state-memo m) (type u32 active-mask))
  (let ((prev (gsm-smp-active-mask m)))
    (declare (type u32 prev))
    (when (= prev active-mask)
      (return-from gsm-bind-sampler-mask 0))
    (let ((dropped (logand prev (logxor #xFFFFFFFF active-mask)))
          (mv (gsm-smp-valid m)))
      (declare (type u32 dropped))
      (when (/= dropped 0)
        (dotimes (i +gsm-max-samplers+)
          (when (/= (logand dropped (ash 1 i)) 0)
            (setf (aref mv i) 0))))
      (setf (gsm-smp-active-mask m) active-mask
            (gsm-smp-dirty-mask m) (logior (gsm-smp-dirty-mask m) (logxor prev active-mask))
            (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-sampler+)))
    1))

;;; ---- Dynamic state memoization -----------------------------------------------------------------

(defun gsm-set-viewport (m x y w h min-d max-d)
  "Memoize viewport parameters (bit-encoded IEEE-754 u32) -> 0 on cache hit, 1 when dirty."
  (declare (type gfx-state-memo m) (type u32 x y w h min-d max-d))
  (if (and (/= (logand (gsm-dyn-valid-mask m) +gsm-dirty-dyn-vp+) 0)
           (= (gsm-vp-x m) x) (= (gsm-vp-y m) y)
           (= (gsm-vp-w m) w) (= (gsm-vp-h m) h)
           (= (gsm-vp-min m) min-d) (= (gsm-vp-max m) max-d))
      (progn
        (setf (gsm-dyn-hits m) (+ (gsm-dyn-hits m) 1))
        0)
      (progn
        (setf (gsm-vp-x m) x (gsm-vp-y m) y
              (gsm-vp-w m) w (gsm-vp-h m) h
              (gsm-vp-min m) min-d (gsm-vp-max m) max-d
              (gsm-dyn-valid-mask m) (logior (gsm-dyn-valid-mask m) +gsm-dirty-dyn-vp+)
              (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-dyn-vp+)
              (gsm-dyn-misses m) (+ (gsm-dyn-misses m) 1))
        1)))

(defun gsm-set-scissor (m x y w h)
  "Memoize scissor rectangle -> 0 on cache hit, 1 when dirty."
  (declare (type gfx-state-memo m) (type s32 x y) (type u32 w h))
  (if (and (/= (logand (gsm-dyn-valid-mask m) +gsm-dirty-dyn-sc+) 0)
           (= (gsm-sc-x m) x) (= (gsm-sc-y m) y)
           (= (gsm-sc-w m) w) (= (gsm-sc-h m) h))
      (progn
        (setf (gsm-dyn-hits m) (+ (gsm-dyn-hits m) 1))
        0)
      (progn
        (setf (gsm-sc-x m) x (gsm-sc-y m) y
              (gsm-sc-w m) w (gsm-sc-h m) h
              (gsm-dyn-valid-mask m) (logior (gsm-dyn-valid-mask m) +gsm-dirty-dyn-sc+)
              (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-dyn-sc+)
              (gsm-dyn-misses m) (+ (gsm-dyn-misses m) 1))
        1)))

(defun gsm-set-depth (m test write cmp bounds-en bounds-min bounds-max bias-en bias-c bias-s bias-cl)
  "Memoize dynamic depth test/write/compare, depth bounds, and depth bias -> 0 on hit, 1 when dirty."
  (declare (type gfx-state-memo m) (type u8 test write cmp bounds-en bias-en)
           (type u32 bounds-min bounds-max bias-c bias-s bias-cl))
  (if (and (/= (logand (gsm-dyn-valid-mask m) +gsm-dirty-dyn-depth+) 0)
           (= (gsm-d-test m) test) (= (gsm-d-write m) write) (= (gsm-d-cmp m) cmp)
           (= (gsm-d-bounds-en m) bounds-en)
           (= (gsm-d-bounds-min m) bounds-min) (= (gsm-d-bounds-max m) bounds-max)
           (= (gsm-d-bias-en m) bias-en)
           (= (gsm-d-bias-const m) bias-c) (= (gsm-d-bias-slope m) bias-s)
           (= (gsm-d-bias-clamp m) bias-cl))
      (progn
        (setf (gsm-dyn-hits m) (+ (gsm-dyn-hits m) 1))
        0)
      (progn
        (setf (gsm-d-test m) test (gsm-d-write m) write (gsm-d-cmp m) cmp
              (gsm-d-bounds-en m) bounds-en
              (gsm-d-bounds-min m) bounds-min (gsm-d-bounds-max m) bounds-max
              (gsm-d-bias-en m) bias-en
              (gsm-d-bias-const m) bias-c (gsm-d-bias-slope m) bias-s
              (gsm-d-bias-clamp m) bias-cl
              (gsm-dyn-valid-mask m) (logior (gsm-dyn-valid-mask m) +gsm-dirty-dyn-depth+)
              (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-dyn-depth+)
              (gsm-dyn-misses m) (+ (gsm-dyn-misses m) 1))
        1)))

(defun gsm-set-raster (m cull front fill depth-clip topo)
  "Memoize dynamic rasterizer & primitive topology state -> 0 on cache hit, 1 when dirty."
  (declare (type gfx-state-memo m) (type u8 cull front fill depth-clip) (type u32 topo))
  (if (and (/= (logand (gsm-dyn-valid-mask m) +gsm-dirty-dyn-raster+) 0)
           (= (gsm-r-cull m) cull) (= (gsm-r-front m) front)
           (= (gsm-r-fill m) fill) (= (gsm-r-depth-clip m) depth-clip)
           (= (gsm-r-topo m) topo))
      (progn
        (setf (gsm-dyn-hits m) (+ (gsm-dyn-hits m) 1))
        0)
      (progn
        (setf (gsm-r-cull m) cull (gsm-r-front m) front
              (gsm-r-fill m) fill (gsm-r-depth-clip m) depth-clip
              (gsm-r-topo m) topo
              (gsm-dyn-valid-mask m) (logior (gsm-dyn-valid-mask m) +gsm-dirty-dyn-raster+)
              (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-dyn-raster+)
              (gsm-dyn-misses m) (+ (gsm-dyn-misses m) 1))
        1)))

(defun gsm-set-stencil-ref (m ref0 ref1)
  "Memoize dynamic front/back stencil references -> 0 on cache hit, 1 when dirty."
  (declare (type gfx-state-memo m) (type u32 ref0 ref1))
  (if (and (/= (logand (gsm-dyn-valid-mask m) +gsm-dirty-dyn-stencil+) 0)
           (= (gsm-st-ref0 m) ref0) (= (gsm-st-ref1 m) ref1))
      (progn
        (setf (gsm-dyn-hits m) (+ (gsm-dyn-hits m) 1))
        0)
      (progn
        (setf (gsm-st-ref0 m) ref0 (gsm-st-ref1 m) ref1
              (gsm-dyn-valid-mask m) (logior (gsm-dyn-valid-mask m) +gsm-dirty-dyn-stencil+)
              (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-dyn-stencil+)
              (gsm-dyn-misses m) (+ (gsm-dyn-misses m) 1))
        1)))

(defun gsm-set-blend-const (m r g b a)
  "Memoize dynamic blend constants (bit-encoded IEEE-754 u32) -> 0 on cache hit, 1 when dirty."
  (declare (type gfx-state-memo m) (type u32 r g b a))
  (if (and (/= (logand (gsm-dyn-valid-mask m) +gsm-dirty-dyn-blend+) 0)
           (= (gsm-bc-r m) r) (= (gsm-bc-g m) g)
           (= (gsm-bc-b m) b) (= (gsm-bc-a m) a))
      (progn
        (setf (gsm-dyn-hits m) (+ (gsm-dyn-hits m) 1))
        0)
      (progn
        (setf (gsm-bc-r m) r (gsm-bc-g m) g (gsm-bc-b m) b (gsm-bc-a m) a
              (gsm-dyn-valid-mask m) (logior (gsm-dyn-valid-mask m) +gsm-dirty-dyn-blend+)
              (gsm-dirty-flags m) (logior (gsm-dirty-flags m) +gsm-dirty-dyn-blend+)
              (gsm-dyn-misses m) (+ (gsm-dyn-misses m) 1))
        1)))

;;; ---- Whole-draw / whole-dispatch commit --------------------------------------------------------

(defun gsm-peek-dirty (m)
  "Return the current dirty-group bitmask on M without clearing it."
  (declare (type gfx-state-memo m))
  (gsm-dirty-flags m))

(defun gsm-desc-dirty-p (m)
  "1 when any descriptor group (UBO, SSBO, texture, sampler) is dirty on M, else 0."
  (declare (type gfx-state-memo m))
  (if (/= (logand (gsm-dirty-flags m) +gsm-dirty-desc-all+) 0) 1 0))

(defun gsm-commit (m)
  "Finalize the current draw/dispatch state check on M.
   Returns 0 on a complete cache hit (no groups dirty and M was already valid),
   or the non-zero dirty-group bitmask that must be validated/emitted, then clears dirty flags."
  (declare (type gfx-state-memo m))
  (let ((dirty (gsm-dirty-flags m)))
    (declare (type u32 dirty))
    (setf (gsm-commits m) (+ (gsm-commits m) 1))
    (when (and (= (gsm-valid m) 1) (= dirty 0))
      (setf (gsm-fast-hits m) (+ (gsm-fast-hits m) 1))
      (return-from gsm-commit 0))
    (let ((out (if (= (gsm-valid m) 1) dirty (logior dirty +gsm-dirty-all+))))
      (declare (type u32 out))
      (setf (gsm-valid m) 1
            (gsm-dirty-flags m) 0
            (gsm-ubo-dirty-mask m) 0
            (gsm-ssbo-dirty-mask m) 0
            (gsm-tex-dirty-mask m) 0
            (gsm-smp-dirty-mask m) 0
            (gsm-dirty-commits m) (+ (gsm-dirty-commits m) 1))
      out)))
