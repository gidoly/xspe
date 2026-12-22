;;;; psolib.lisp - backend-neutral two-tier split-stage pipeline library tracker.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tracks composable pipeline stage fragments (vertex-input, pre-rasterization,
;;;; fragment, blend/output) and two-tier PSO lifecycle state across any host
;;;; graphics backend (Vulkan VK_EXT_graphics_pipeline_library, DX12
;;;; ID3D12StateObject, Metal MTLBinaryArchive, and raw amdgpu shader
;;;; prolog/epilog linking) through one abstract contract.
;;;;
;;;; Tier lifecycle:
;;;;   0 (+GFX-PSO-TIER-NONE+)      : empty / unregistered slot
;;;;   1 (+GFX-PSO-TIER-FAST-LINK+) : fast-linked placeholder PSO; needs async opt
;;;;   2 (+GFX-PSO-TIER-OPTIMIZED+) : fully optimized PSO swapped in atomically
;;;;
;;;; Zero-allocation open-addressed SoA table (+GFX-PSOLIB-CAP+ = 1024).

(in-package :core)

(defconstant +gfx-pso-tier-none+      0 "Unregistered or empty pipeline slot.")
(defconstant +gfx-pso-tier-fast-link+ 1 "Fast-linked placeholder PSO awaiting async optimization.")
(defconstant +gfx-pso-tier-optimized+ 2 "Fully optimized PSO promoted from fast-link tier.")
(defconstant +gfx-psolib-cap+         1024 "Fixed power-of-two capacity of the pipeline library table.")
(defconstant +gfx-psolib-mask+        1023 "Bitmask for +GFX-PSOLIB-CAP+.")
(defconstant +gfx-psolib-none+        #xFFFFFFFF "Sentinel indicating missing or full slot.")

(defvar *gfx-psolib-vi*
  (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *gfx-psolib-pre*
  (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *gfx-psolib-frag*
  (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *gfx-psolib-blend*
  (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *gfx-psolib-handle*
  (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *gfx-psolib-tier*
  (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *gfx-psolib-needs-opt*
  (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))

(defvar *gfx-psolib-fast-count* 0)
(defvar *gfx-psolib-opt-count*  0)

(defun gfx-psolib-mix64 (x)
  "64-bit SplitMix-style avalanche helper (masked to u64)."
  (let* ((z (logand x #xFFFFFFFFFFFFFFFF))
         (z (logand (logxor z (ash z -30)) #xFFFFFFFFFFFFFFFF))
         (z (logand (* z #xBF58476D1CE4E5B9) #xFFFFFFFFFFFFFFFF))
         (z (logand (logxor z (ash z -27)) #xFFFFFFFFFFFFFFFF))
         (z (logand (* z #x94D049BB133111EB) #xFFFFFFFFFFFFFFFF)))
    (logand (logxor z (ash z -31)) #xFFFFFFFFFFFFFFFF)))

(defun gfx-psolib-key-hash (vi pre frag blend)
  "Combine four stage fragment hashes into a table probe index."
  (let* ((h (gfx-psolib-mix64 (logand vi #xFFFFFFFFFFFFFFFF)))
         (h (gfx-psolib-mix64 (logxor h (logand pre #xFFFFFFFFFFFFFFFF))))
         (h (gfx-psolib-mix64 (logxor h (logand frag #xFFFFFFFFFFFFFFFF))))
         (h (gfx-psolib-mix64 (logxor h (logand blend #xFFFFFFFFFFFFFFFF)))))
    (logand h +gfx-psolib-mask+)))

(defun gfx-psolib-reset ()
  "Clear all pipeline library slots and reset tier counters."
  (dotimes (i +gfx-psolib-cap+)
    (setf (aref *gfx-psolib-vi* i)        0
          (aref *gfx-psolib-pre* i)       0
          (aref *gfx-psolib-frag* i)      0
          (aref *gfx-psolib-blend* i)     0
          (aref *gfx-psolib-handle* i)    0
          (aref *gfx-psolib-tier* i)      +gfx-pso-tier-none+
          (aref *gfx-psolib-needs-opt* i) 0))
  (setf *gfx-psolib-fast-count* 0
        *gfx-psolib-opt-count*  0)
  0)

(defun gfx-psolib-lookup (vi pre frag blend)
  "Look up (VI, PRE, FRAG, BLEND) in the pipeline library table.
Returns slot index [0, +GFX-PSOLIB-CAP+) or +GFX-PSOLIB-NONE+ (#xFFFFFFFF)."
  (let ((vi64    (logand vi #xFFFFFFFFFFFFFFFF))
        (pre64   (logand pre #xFFFFFFFFFFFFFFFF))
        (frag64  (logand frag #xFFFFFFFFFFFFFFFF))
        (blend64 (logand blend #xFFFFFFFFFFFFFFFF))
        (start   (gfx-psolib-key-hash vi pre frag blend)))
    (dotimes (probe +gfx-psolib-cap+ +gfx-psolib-none+)
      (let* ((slot (logand (+ start probe) +gfx-psolib-mask+))
             (tier (aref *gfx-psolib-tier* slot)))
        (when (= tier +gfx-pso-tier-none+)
          (return +gfx-psolib-none+))
        (when (and (= (aref *gfx-psolib-vi* slot) vi64)
                   (= (aref *gfx-psolib-pre* slot) pre64)
                   (= (aref *gfx-psolib-frag* slot) frag64)
                   (= (aref *gfx-psolib-blend* slot) blend64))
          (return slot))))))

(defun gfx-psolib-tier (slot)
  "Return the tier of SLOT (+GFX-PSO-TIER-NONE+/FAST-LINK+/OPTIMIZED+)."
  (if (and (>= slot 0) (< slot +gfx-psolib-cap+))
      (aref *gfx-psolib-tier* slot)
      +gfx-pso-tier-none+))

(defun gfx-psolib-handle (slot)
  "Return the current backend-opaque PSO handle for SLOT (0 if invalid/empty)."
  (if (and (>= slot 0) (< slot +gfx-psolib-cap+)
           (/= (aref *gfx-psolib-tier* slot) +gfx-pso-tier-none+))
      (aref *gfx-psolib-handle* slot)
      0))

(defun gfx-psolib-needs-opt-p (slot)
  "Return T if SLOT holds a fast-linked PSO awaiting async optimization."
  (and (>= slot 0)
       (< slot +gfx-psolib-cap+)
       (= (aref *gfx-psolib-tier* slot) +gfx-pso-tier-fast-link+)
       (/= (aref *gfx-psolib-needs-opt* slot) 0)))

(defun gfx-psolib-fast-count ()
  "Return the number of slots currently at tier 1 (fast-link)."
  *gfx-psolib-fast-count*)

(defun gfx-psolib-opt-count ()
  "Return the number of slots currently at tier 2 (optimized)."
  *gfx-psolib-opt-count*)

(defun gfx-psolib-register-fast (vi pre frag blend handle)
  "Register a fast-linked placeholder PSO (tier 1) for (VI, PRE, FRAG, BLEND)
and mark it as needing async optimization. If already registered, returns the
existing slot without downgrading tier 2 back to tier 1. Returns slot index or
+GFX-PSOLIB-NONE+ (#xFFFFFFFF) when the table is full."
  (let ((vi64    (logand vi #xFFFFFFFFFFFFFFFF))
        (pre64   (logand pre #xFFFFFFFFFFFFFFFF))
        (frag64  (logand frag #xFFFFFFFFFFFFFFFF))
        (blend64 (logand blend #xFFFFFFFFFFFFFFFF))
        (h64     (logand handle #xFFFFFFFFFFFFFFFF))
        (start   (gfx-psolib-key-hash vi pre frag blend)))
    (dotimes (probe +gfx-psolib-cap+ +gfx-psolib-none+)
      (let* ((slot (logand (+ start probe) +gfx-psolib-mask+))
             (tier (aref *gfx-psolib-tier* slot)))
        (cond
          ((= tier +gfx-pso-tier-none+)
           (setf (aref *gfx-psolib-vi* slot)        vi64
                 (aref *gfx-psolib-pre* slot)       pre64
                 (aref *gfx-psolib-frag* slot)      frag64
                 (aref *gfx-psolib-blend* slot)     blend64
                 (aref *gfx-psolib-handle* slot)    h64
                 (aref *gfx-psolib-tier* slot)      +gfx-pso-tier-fast-link+
                 (aref *gfx-psolib-needs-opt* slot) 1)
           (incf *gfx-psolib-fast-count*)
           (return slot))
          ((and (= (aref *gfx-psolib-vi* slot) vi64)
                (= (aref *gfx-psolib-pre* slot) pre64)
                (= (aref *gfx-psolib-frag* slot) frag64)
                (= (aref *gfx-psolib-blend* slot) blend64))
           (return slot)))))))

(defun gfx-psolib-promote-opt (slot opt-handle)
  "Atomically upgrade SLOT from tier 1 (fast-link) to tier 2 (optimized) and
swap in OPT-HANDLE. Returns T if promoted, NIL if SLOT is invalid or not tier 1."
  (if (and (>= slot 0)
           (< slot +gfx-psolib-cap+)
           (= (aref *gfx-psolib-tier* slot) +gfx-pso-tier-fast-link+))
      (progn
        (setf (aref *gfx-psolib-handle* slot)    (logand opt-handle #xFFFFFFFFFFFFFFFF)
              (aref *gfx-psolib-tier* slot)      +gfx-pso-tier-optimized+
              (aref *gfx-psolib-needs-opt* slot) 0)
        (when (> *gfx-psolib-fast-count* 0)
          (decf *gfx-psolib-fast-count*))
        (incf *gfx-psolib-opt-count*)
        t)
      nil))
