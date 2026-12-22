;;;; cachepolicy.lisp - content-hash GRV shader deduplication table and
;;;; loading-screen-only cache compaction policy.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Backend-neutral cache policies shared across all host graphics backends:
;;;;   1. Fixed-capacity content-hash table keyed by (stage, ir-hash) so
;;;;      identical lowered GRV effects share a single compiled artifact.
;;;;   2. Loading-screen-only compaction gate ensuring cache compaction never
;;;;      stalls mid-frame rendering.

(in-package :core)

(defconstant +gfx-shdedup-cap+           1024 "Fixed power-of-two capacity of the GRV dedup table.")
(defconstant +gfx-shdedup-mask+          1023 "Bitmask for +GFX-SHDEDUP-CAP+.")
(defconstant +gfx-shdedup-none+          #xFFFFFFFF "Sentinel indicating missing artifact or full table.")
(defconstant +gfx-cache-min-idle-frames+ 8 "Minimum consecutive idle frames before compaction may run.")

(defvar *gfx-shdedup-used*
  (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *gfx-shdedup-stage*
  (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *gfx-shdedup-hash*
  (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *gfx-shdedup-artifact*
  (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))

(defvar *gfx-shdedup-hits*  0)
(defvar *gfx-shdedup-count* 0)

(defun gfx-shdedup-probe-index (stage ir-hash)
  "Compute starting table index for (STAGE, IR-HASH)."
  (let* ((s (logand stage #xFFFFFFFF))
         (h (logand ir-hash #xFFFFFFFFFFFFFFFF))
         (z (logand (logxor h (* s #x9E3779B97F4A7C15)) #xFFFFFFFFFFFFFFFF))
         (z (logand (logxor z (ash z -30)) #xFFFFFFFFFFFFFFFF))
         (z (logand (* z #xBF58476D1CE4E5B9) #xFFFFFFFFFFFFFFFF))
         (z (logand (logxor z (ash z -27)) #xFFFFFFFFFFFFFFFF)))
    (logand (logxor z (ash z -31)) +gfx-shdedup-mask+)))

(defun gfx-shdedup-reset ()
  "Clear all GRV shader deduplication entries and counters."
  (dotimes (i +gfx-shdedup-cap+)
    (setf (aref *gfx-shdedup-used* i)     0
          (aref *gfx-shdedup-stage* i)    0
          (aref *gfx-shdedup-hash* i)     0
          (aref *gfx-shdedup-artifact* i) 0))
  (setf *gfx-shdedup-hits*  0
        *gfx-shdedup-count* 0)
  0)

(defun gfx-shdedup-hits ()
  "Return the cumulative number of content-hash dedup hits."
  *gfx-shdedup-hits*)

(defun gfx-shdedup-count ()
  "Return the number of unique lowered GRV artifacts currently tracked."
  *gfx-shdedup-count*)

(defun gfx-shdedup-find (stage ir-hash)
  "Look up (STAGE, IR-HASH) in the dedup table.
Returns the shared ARTIFACT-ID on hit (incrementing hit count), or
+GFX-SHDEDUP-NONE+ (#xFFFFFFFF) on miss."
  (let ((s   (logand stage #xFFFFFFFF))
        (h64 (logand ir-hash #xFFFFFFFFFFFFFFFF))
        (idx (gfx-shdedup-probe-index stage ir-hash)))
    (dotimes (probe +gfx-shdedup-cap+ +gfx-shdedup-none+)
      (let ((slot (logand (+ idx probe) +gfx-shdedup-mask+)))
        (when (= (aref *gfx-shdedup-used* slot) 0)
          (return +gfx-shdedup-none+))
        (when (and (= (aref *gfx-shdedup-stage* slot) s)
                   (= (aref *gfx-shdedup-hash* slot) h64))
          (incf *gfx-shdedup-hits*)
          (return (aref *gfx-shdedup-artifact* slot)))))))

(defun gfx-shdedup-insert (stage ir-hash artifact-id)
  "Insert (STAGE, IR-HASH) -> ARTIFACT-ID into the dedup table.
If an identical (STAGE, IR-HASH) already exists, increments hit count and
returns the existing shared ARTIFACT-ID. Returns +GFX-SHDEDUP-NONE+ if full."
  (let ((s   (logand stage #xFFFFFFFF))
        (h64 (logand ir-hash #xFFFFFFFFFFFFFFFF))
        (a64 (logand artifact-id #xFFFFFFFFFFFFFFFF))
        (idx (gfx-shdedup-probe-index stage ir-hash)))
    (dotimes (probe +gfx-shdedup-cap+ +gfx-shdedup-none+)
      (let ((slot (logand (+ idx probe) +gfx-shdedup-mask+)))
        (cond
          ((= (aref *gfx-shdedup-used* slot) 0)
           (setf (aref *gfx-shdedup-used* slot)     1
                 (aref *gfx-shdedup-stage* slot)    s
                 (aref *gfx-shdedup-hash* slot)     h64
                 (aref *gfx-shdedup-artifact* slot) a64)
           (incf *gfx-shdedup-count*)
           (return a64))
          ((and (= (aref *gfx-shdedup-stage* slot) s)
                (= (aref *gfx-shdedup-hash* slot) h64))
           (incf *gfx-shdedup-hits*)
           (return (aref *gfx-shdedup-artifact* slot))))))))

(defun gfx-cache-may-compact-p (idle-frames dirty-entries min-dirty draw-count-this-frame)
  "Return T ONLY when cache compaction is safe off the active rendering path:
DRAW-COUNT-THIS-FRAME is 0, IDLE-FRAMES >= +GFX-CACHE-MIN-IDLE-FRAMES+ (8),
and DIRTY-ENTRIES >= MIN-DIRTY."
  (and (= draw-count-this-frame 0)
       (>= idle-frames +gfx-cache-min-idle-frames+)
       (>= dirty-entries min-dirty)))
