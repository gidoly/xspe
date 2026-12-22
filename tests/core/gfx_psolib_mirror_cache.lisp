;;;; gfx_psolib_mirror_cache.lisp - tests for src/core/gfx/psolib.lisp,
;;;; src/core/gfx/mirror.lisp, and src/core/gfx/cachepolicy.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun gpmc-assert (cond msg &rest args)
  (unless cond
    (error "gfx_psolib_mirror_cache test failed: ~?" msg args)))

;;; 1. Two-tier split-stage pipeline library tracker
(format t "=== 1. Two-tier PSO library ===~%")
(gfx-psolib-reset)
(gpmc-assert (= (gfx-psolib-fast-count) 0) "reset fast-count")
(gpmc-assert (= (gfx-psolib-opt-count) 0) "reset opt-count")
(gpmc-assert (= (gfx-psolib-lookup #x11 #x22 #x33 #x44) #xFFFFFFFF) "empty lookup miss")

(let ((s0 (gfx-psolib-register-fast #x11 #x22 #x33 #x44 #x1001))
      (s1 (gfx-psolib-register-fast #xAA #xBB #xCC #xDD #x2002)))
  (gpmc-assert (/= s0 #xFFFFFFFF) "s0 allocated")
  (gpmc-assert (/= s1 #xFFFFFFFF) "s1 allocated")
  (gpmc-assert (/= s0 s1) "distinct slots")
  (gpmc-assert (= (gfx-psolib-lookup #x11 #x22 #x33 #x44) s0) "lookup s0")
  (gpmc-assert (= (gfx-psolib-tier s0) +gfx-pso-tier-fast-link+) "s0 tier 1")
  (gpmc-assert (= (gfx-psolib-handle s0) #x1001) "s0 fast handle")
  (gpmc-assert (gfx-psolib-needs-opt-p s0) "s0 needs opt")
  (gpmc-assert (= (gfx-psolib-fast-count) 2) "fast count 2")
  (gpmc-assert (= (gfx-psolib-opt-count) 0) "opt count 0")
  ;; Duplicate register returns existing slot without incrementing counts
  (gpmc-assert (= (gfx-psolib-register-fast #x11 #x22 #x33 #x44 #x9999) s0) "dup returns s0")
  (gpmc-assert (= (gfx-psolib-handle s0) #x1001) "dup does not overwrite handle")
  (gpmc-assert (= (gfx-psolib-fast-count) 2) "dup keeps fast count 2")
  ;; Promote s0 from tier 1 -> tier 2
  (gpmc-assert (gfx-psolib-promote-opt s0 #xF001) "promote s0")
  (gpmc-assert (= (gfx-psolib-tier s0) +gfx-pso-tier-optimized+) "s0 tier 2")
  (gpmc-assert (= (gfx-psolib-handle s0) #xF001) "s0 opt handle")
  (gpmc-assert (not (gfx-psolib-needs-opt-p s0)) "s0 no longer needs opt")
  (gpmc-assert (= (gfx-psolib-fast-count) 1) "fast count 1")
  (gpmc-assert (= (gfx-psolib-opt-count) 1) "opt count 1")
  ;; Re-promote is a no-op; re-register does not downgrade tier 2 -> tier 1
  (gpmc-assert (not (gfx-psolib-promote-opt s0 #xF002)) "cannot re-promote tier 2")
  (gpmc-assert (= (gfx-psolib-register-fast #x11 #x22 #x33 #x44 #x1002) s0) "rereg keeps s0")
  (gpmc-assert (= (gfx-psolib-tier s0) +gfx-pso-tier-optimized+) "tier 2 preserved")
  (format t "psolib: fast=~D opt=~D tier0=~D tier1=~D~%"
          (gfx-psolib-fast-count) (gfx-psolib-opt-count)
          (gfx-psolib-tier s0) (gfx-psolib-tier s1)))

;;; 2. 64 KiB coarse-granule VRAM mirror dirty tracker & descriptor page policy
(format t "=== 2. 64 KiB VRAM mirror & desc page policy ===~%")
(gfx-mirror-reset)
(gpmc-assert (= (gfx-mirror-dirty-count) 0) "empty dirty count")
(gpmc-assert (= (gfx-mirror-next-dirty-run 0) 0) "empty next run")

;; Mark granules 2..4 (partial span crossing granule boundaries)
(gfx-mirror-mark-dirty (+ (* 2 +gfx-mirror-granule+) 100) (* 2 +gfx-mirror-granule+))
;; Mark a run spanning the 64-granule word boundary (granules 62..66 = 5 granules)
(gfx-mirror-mark-dirty (* 62 +gfx-mirror-granule+) (* 5 +gfx-mirror-granule+))
;; Mark a single granule near the end of the 256 MiB window (4095)
(gfx-mirror-mark-dirty (* 4095 +gfx-mirror-granule+) 16)
;; Out-of-window write is safely clamped
(gfx-mirror-mark-dirty (* 4095 +gfx-mirror-granule+) (* 10 +gfx-mirror-granule+))
(gpmc-assert (= (gfx-mirror-dirty-count) 9) "dirty count = 3 + 5 + 1 = 9")

(let ((r1 (gfx-mirror-next-dirty-run 0)))
  (gpmc-assert (and (= r1 3) (= (gfx-mirror-run-start) 2) (= (gfx-mirror-run-len) 3)) "run1 2..4")
  (gfx-mirror-clear-run (gfx-mirror-run-start) (gfx-mirror-run-len)))
(let ((r2 (gfx-mirror-next-dirty-run 0)))
  (gpmc-assert (and (= r2 5) (= (gfx-mirror-run-start) 62) (= (gfx-mirror-run-len) 5)) "run2 62..66")
  (gfx-mirror-clear-run (gfx-mirror-run-start) (gfx-mirror-run-len)))
(let ((r3 (gfx-mirror-next-dirty-run 0)))
  (gpmc-assert (and (= r3 1) (= (gfx-mirror-run-start) 4095) (= (gfx-mirror-run-len) 1)) "run3 4095")
  (gfx-mirror-clear-run (gfx-mirror-run-start) (gfx-mirror-run-len)))
(gpmc-assert (= (gfx-mirror-dirty-count) 0) "all runs cleared")
(gpmc-assert (= (gfx-mirror-next-dirty-run 0) 0) "no runs remain")

;; Descriptor-table page release policy
(gpmc-assert (not (gfx-desc-page-release-p 3 4)) "below threshold")
(gpmc-assert (gfx-desc-page-release-p 4 4) "at threshold")
(gpmc-assert (gfx-desc-page-release-p 12 4) "above threshold")
(gpmc-assert (not (gfx-desc-page-release-p 10 0)) "disabled threshold")
(format t "mirror: runs=3 cleared=9 desc-release=(~A ~A)~%"
        (gfx-desc-page-release-p 3 4)
        (gfx-desc-page-release-p 4 4))

;;; 3. Content-hash GRV shader dedup & loading-screen-only compaction policy
(format t "=== 3. GRV shader dedup & compaction policy ===~%")
(gfx-shdedup-reset)
(gpmc-assert (= (gfx-shdedup-count) 0) "dedup reset count")
(gpmc-assert (= (gfx-shdedup-hits) 0) "dedup reset hits")
(gpmc-assert (= (gfx-shdedup-find 1 #xDEADBEEF) #xFFFFFFFF) "dedup miss")

(gpmc-assert (= (gfx-shdedup-insert 1 #xDEADBEEF 101) 101) "insert vs")
(gpmc-assert (= (gfx-shdedup-insert 2 #xDEADBEEF 202) 202) "insert fs same hash diff stage")
(gpmc-assert (= (gfx-shdedup-insert 1 #xDEADBEEF 999) 101) "dedup insert returns existing")
(gpmc-assert (= (gfx-shdedup-find 1 #xDEADBEEF) 101) "dedup find hits")
(gpmc-assert (= (gfx-shdedup-count) 2) "unique count 2")
(gpmc-assert (= (gfx-shdedup-hits) 2) "hits 2")

;; Compaction only allowed when draw-count==0, idle-frames>=8, dirty>=min-dirty
(gpmc-assert (not (gfx-cache-may-compact-p 8 100 32 1)) "blocked by active draw")
(gpmc-assert (not (gfx-cache-may-compact-p 7 100 32 0)) "blocked by low idle")
(gpmc-assert (not (gfx-cache-may-compact-p 8 31 32 0)) "blocked by low dirty")
(gpmc-assert (gfx-cache-may-compact-p 8 32 32 0) "allowed at threshold")
(gpmc-assert (gfx-cache-may-compact-p 12 64 32 0) "allowed above threshold")
(format t "cachepolicy: unique=~D hits=~D compact=(~A ~A)~%"
        (gfx-shdedup-count) (gfx-shdedup-hits)
        (gfx-cache-may-compact-p 8 100 32 1)
        (gfx-cache-may-compact-p 8 32 32 0))

(format t "PASS core_gfx_psolib_mirror_cache~%")
