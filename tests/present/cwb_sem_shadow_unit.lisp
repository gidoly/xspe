;;;; cwb_sem_shadow_unit.lisp - Unit test for Commit 1:
;;;;   1. NX core:*gpuown* 4 KiB granule (shift 12) + tight cooldown (30 asked / 15 wrote frames),
;;;;      verifying adjacent 4 KiB pages do not share cooldown (unlike the old 64 KiB granule).
;;;;   2. Maxwell GPU semaphore shadow table: EQ & wrapping ACQ_GEQ hits, plus strict invalidation on
;;;;      mx-wrote, mx-before-cb-write, PA range (gpuown/CPU write), GMMU remap/unmap, and maxwell-reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *csu-fail* 0)

(defun csu-check (name ok)
  (unless ok
    (setq *csu-fail* (+ *csu-fail* 1))
    (format t "FAIL: ~A~%" name))
  nil)

(defun run-cwb-sem-shadow-unit ()
  ;; 1. 4 KiB gpuown granule & tight cooldown (30 asked / 15 wrote)
  (core:gpuown-reset core:*gpuown*)
  (mx-gpuown-init-page-size)
  (csu-check "granule-shift=12" (= (core:go-granule-shift core:*gpuown*) 12))
  (csu-check "asked-cooldown=30" (= (core:go-asked-cooldown core:*gpuown*) 30))
  (csu-check "wrote-cooldown=15" (= (core:go-wrote-cooldown core:*gpuown*) 15))
  ;; Touch page 0x100000 (4 KiB): page 0x100000 enters cooldown, adjacent 4 KiB page 0x101000 does NOT.
  (core:gpuown-begin core:*gpuown* #x100000 #x1000 1 0 1)
  (core:gpuown-touch core:*gpuown* #x100000 #x1000 0)
  (csu-check "page0-in-cooldown" (= (core:gpuown-granule-cooldown-p core:*gpuown* #x100000 #x1000) 1))
  (csu-check "page1-not-in-cooldown" (= (core:gpuown-granule-cooldown-p core:*gpuown* #x101000 #x1000) 0))
  ;; Advance 31 presents -> asked cooldown (30 frames) expires.
  (dotimes (k 31) (core:gpuown-advance-present core:*gpuown*))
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

  (format t "PASS: present_cwb_sem_shadow_unit fails=~D~%" *csu-fail*)
  (assert (= *csu-fail* 0)))

(run-cwb-sem-shadow-unit)
