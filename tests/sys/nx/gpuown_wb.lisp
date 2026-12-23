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
  nil)

(defun test-gpuown-wb ()
  (gmmu-reset)
  ;; Contiguous 64 KiB region at GVA #x10000000 -> PA #x100010000
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  ;; Scattered region at GVA #x20000000: page 0 -> #x100020000, page 1 -> #x100090000
  (gmmu-map #x20000000 #x100020000 #x1000 0)
  (gmmu-map #x20001000 #x100090000 #x1000 0)
  (core:gpuown-reset core:*gpuown*)

  ;; 1. Contiguous vs scattered PA detection
  (format t "contig #x~X scattered #x~X unmapped #x~X~%"
          (mx-gpuown-contiguous-pa #x10000000 #x4000)
          (mx-gpuown-contiguous-pa #x20000000 #x2000)
          (mx-gpuown-contiguous-pa #x30000000 #x1000))

  ;; 2. In eval mode host-wmem-guard returns -1: mx-gpuown-arm must roll back cleanly
  (let ((a1 (mx-gpuown-arm 5 #x10000000 #x4000)))
    (format t "arm-fallback ~D owners=~D owned=~D~%"
            a1
            (core:go-owners-active core:*gpuown*)
            (mx-gpuown-owned-p 5 #x10000000)))

  ;; 3. Simulate armed ownership directly via core:gpuown-begin -> owned-p -> land-on-touch -> cooldown
  (core:gpuown-begin core:*gpuown* #x100010000 #x4000 5 0 1)
  (setf (aref *mx-gpuown-gva* 5) #x10000000
        (aref *mx-gpuown-span* 5) #x4000)
  (let ((own-before (mx-gpuown-owned-p 5 #x10000000))
        (own-other (mx-gpuown-owned-p 6 #x10000000))
        (landed (mx-gpuown-land #x100010800 0))
        (own-after (mx-gpuown-owned-p 5 #x10000000))
        (cool (core:gpuown-granule-cooldown-p core:*gpuown* #x100010000 #x4000)))
    (format t "own ~D ~D land=~D after=~D cool=~D wb=~D #x~X #x~X~%"
            own-before own-other landed own-after cool
            *test-wb-calls* *test-wb-gva* *test-wb-span*))

  ;; 4. Fault on unowned PA returns 0 cleanly
  (format t "unowned-land ~D~%" (mx-gpuown-land #x100050000 0))

  ;; 5. Release-all resets active owners cleanly
  (core:gpuown-begin core:*gpuown* #x100010000 #x4000 7 0 2)
  (setf (aref *mx-gpuown-gva* 7) #x10000000
        (aref *mx-gpuown-span* 7) #x4000)
  (mx-gpuown-release-all)
  (format t "release-all owners=~D gva=~D~%"
          (core:go-owners-active core:*gpuown*)
          (aref *mx-gpuown-gva* 7)))

(test-gpuown-wb)
