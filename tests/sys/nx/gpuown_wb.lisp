;;;; gpuown_wb.lisp - test Switch gpuwb.lisp + core:gpuown ownership wiring over real GMMU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *test-wb-calls* 0)
(defvar *test-wb-gva* 0)
(defvar *test-wb-span* 0)

(defun mx-before-read (gva span)
  (declare (type (unsigned-byte 64) gva span))
  (setq *test-wb-calls* (+ *test-wb-calls* 1)
        *test-wb-gva* gva
        *test-wb-span* span)
  ;; Simulate reentrant mx-wrote -> mx-gpuown-touch-range during writeback to verify snapshot safety.
  (mx-gpuown-touch-range gva span 1)
  nil)

(defun test-gpuown-wb ()
  (gmmu-reset)
  ;; Contiguous 64 KiB region at GVA #x10000000 -> PA #x100010000
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  ;; Scattered region at GVA #x20000000: page 0 -> #x100020000, page 1 -> #x100090000
  (gmmu-map #x20000000 #x100020000 #x1000 0)
  (gmmu-map #x20001000 #x100090000 #x1000 0)
  (core:gpuown-reset core:*gpuown*)

  ;; 1. Contiguous vs scattered PA detection, including unaligned tail-page crossing
  (format t "contig #x~X scattered #x~X unmapped #x~X tail-ok #x~X tail-scat #x~X~%"
          (mx-gpuown-contiguous-pa #x10000000 #x4000)
          (mx-gpuown-contiguous-pa #x20000000 #x2000)
          (mx-gpuown-contiguous-pa #x30000000 #x1000)
          (mx-gpuown-contiguous-pa #x10000F00 #x200)
          (mx-gpuown-contiguous-pa #x20000F00 #x200))

  ;; 2. Guard failure rollback: arm must NOT displace an existing overlapping owner when host-wmem-guard fails
  (core:gpuown-begin core:*gpuown* #x100010000 #x4000 4 0 1)
  (setf (aref *mx-gpuown-gva* 4) #x10000000
        (aref *mx-gpuown-span* 4) #x4000
        (aref *mx-gpuown-pa* 4) #x100010000)
  (let ((a0 (mx-gpuown-arm 5 #x10000000 #x4000)))
    (setq *mx-gpuown-trap-enabled* 1)
    (let ((a1 (mx-gpuown-arm 5 #x10000000 #x4000)))
      (setq *mx-gpuown-trap-enabled* 0)
      (format t "arm-fallback ~D ~D owners=~D keep4=~D owned5=~D~%"
              a0 a1
              (core:go-owners-active core:*gpuown*)
              (mx-gpuown-owned-p 4 #x10000000)
              (mx-gpuown-owned-p 5 #x10000000))))
  (mx-gpuown-release-slot 4)

  ;; 3a. Shared 4 KiB boundary page: releasing owner A keeps sibling owner B's shared page trapped
  (core:gpuown-reset core:*gpuown*)
  (core:gpuown-begin core:*gpuown* #x100010000 #x800 10 0 2)
  (setf (aref *mx-gpuown-gva* 10) #x10000000
        (aref *mx-gpuown-span* 10) #x800
        (aref *mx-gpuown-pa* 10) #x100010000)
  (core:gpuown-begin core:*gpuown* #x100010800 #x800 11 0 3)
  (setf (aref *mx-gpuown-gva* 11) #x10000800
        (aref *mx-gpuown-span* 11) #x800
        (aref *mx-gpuown-pa* 11) #x100010800)
  (mx-gpuown-release-slot 10)
  (let ((trap-mid (core:gpuown-trapped-p core:*gpuown* #x100010000 #x1000))
        (own-b (mx-gpuown-owned-p 11 #x10000800)))
    (mx-gpuown-release-slot 11)
    (let ((trap-end (core:gpuown-trapped-p core:*gpuown* #x100010000 #x1000)))
      (format t "shared-pg trap-mid=~D own-b=~D trap-end=~D~%"
              trap-mid own-b trap-end)))

  ;; 3b. Multi-owner landing (lc=2) with reentrant mx-before-read -> snapshot preserves both writebacks
  (core:gpuown-reset core:*gpuown*)
  (core:gpuown-begin core:*gpuown* #x100010000 #x800 10 0 2)
  (setf (aref *mx-gpuown-gva* 10) #x10000000
        (aref *mx-gpuown-span* 10) #x800
        (aref *mx-gpuown-pa* 10) #x100010000)
  (core:gpuown-begin core:*gpuown* #x100010800 #x800 11 0 3)
  (setf (aref *mx-gpuown-gva* 11) #x10000800
        (aref *mx-gpuown-span* 11) #x800
        (aref *mx-gpuown-pa* 11) #x100010800)
  (let ((land2 (mx-gpuown-land #x100010100 0))
        (cool (core:gpuown-granule-cooldown-p core:*gpuown* #x100010000 #x1000)))
    (format t "land-reent land=~D wb=~D cool=~D owners=~D~%"
            land2 *test-wb-calls* cool (core:go-owners-active core:*gpuown*)))

  ;; 4. Multi-page touch-range across scattered GVA pages lands both owners and clears slot tables
  (core:gpuown-reset core:*gpuown*)
  (core:gpuown-begin core:*gpuown* #x100020000 #x1000 12 0 4)
  (setf (aref *mx-gpuown-gva* 12) #x20000000
        (aref *mx-gpuown-span* 12) #x1000
        (aref *mx-gpuown-pa* 12) #x100020000)
  (core:gpuown-begin core:*gpuown* #x100090000 #x1000 13 0 5)
  (setf (aref *mx-gpuown-gva* 13) #x20001000
        (aref *mx-gpuown-span* 13) #x1000
        (aref *mx-gpuown-pa* 13) #x100090000)
  (mx-gpuown-touch-range #x20000000 #x2000 1)
  (format t "touch-multi owners=~D gva12=~D pa12=~D gva13=~D pa13=~D~%"
          (core:go-owners-active core:*gpuown*)
          (aref *mx-gpuown-gva* 12) (aref *mx-gpuown-pa* 12)
          (aref *mx-gpuown-gva* 13) (aref *mx-gpuown-pa* 13))

  ;; 5. Release-slot after GMMU unmap uses saved PA cleanly
  (core:gpuown-reset core:*gpuown*)
  (core:gpuown-begin core:*gpuown* #x100010000 #x4000 7 0 6)
  (setf (aref *mx-gpuown-gva* 7) #x10000000
        (aref *mx-gpuown-span* 7) #x4000
        (aref *mx-gpuown-pa* 7) #x100010000)
  (gmmu-reset)
  (mx-gpuown-release-slot 7)
  (format t "release-unmapped owners=~D pa7=~D unowned-land=~D~%"
          (core:go-owners-active core:*gpuown*)
          (aref *mx-gpuown-pa* 7)
          (mx-gpuown-land #x100050000 0))

  ;; 6. Release-all resets active owners cleanly
  (core:gpuown-begin core:*gpuown* #x100010000 #x4000 8 0 7)
  (setf (aref *mx-gpuown-gva* 8) #x10000000
        (aref *mx-gpuown-span* 8) #x4000
        (aref *mx-gpuown-pa* 8) #x100010000)
  (mx-gpuown-release-all)
  (format t "release-all owners=~D gva=~D pa=~D~%"
          (core:go-owners-active core:*gpuown*)
          (aref *mx-gpuown-gva* 8)
          (aref *mx-gpuown-pa* 8)))

(test-gpuown-wb)
