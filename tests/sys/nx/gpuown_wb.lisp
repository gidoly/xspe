;;;; gpuown_wb.lisp - test Switch gpuwb.lisp + core:gpuown ownership wiring over real GMMU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *test-wb-calls* 0)
(defvar *test-wb-gva* 0)
(defvar *test-wb-span* 0)
(defvar *test-single-wbs* 0)
(defvar *test-single-mask* 0)
(defvar *test-batch-enq* 0)
(defvar *test-u16-bulk-calls* 0)
(defvar *test-u16-bulk-bytes* 0)
(defun test-wb-to-wmem (wb-off pa bytes)
  (declare (type (unsigned-byte 32) wb-off bytes) (type (unsigned-byte 64) pa) (ignore wb-off pa))
  (setq *test-u16-bulk-calls* (+ *test-u16-bulk-calls* 1)
        *test-u16-bulk-bytes* (+ *test-u16-bulk-bytes* bytes))
  nil)

(defun present::pr-open (p) (declare (ignore p)) 1)
(defun present::present-read-rect-enqueue (p img x y w h off bpp f)
  (declare (ignore p img x y w h off bpp f))
  (setq *test-batch-enq* (+ *test-batch-enq* 1))
  0)
(defun present::present-read-flush-wait (p) (declare (ignore p)) nil)
(defun test-get-u32 (off bytes) (declare (ignore off bytes)) #x11223344)
(defun test-clear-dirty (slot)
  (declare (type (unsigned-byte 32) slot))
  (setf (aref (present:rtc-dirty present:*rtcache*) slot) 0)
  (core::rtcache-dirty-remove present:*rtcache* slot)
  nil)
(defun test-single-wb (p slot)
  (declare (ignore p))
  (setq *test-single-wbs* (+ *test-single-wbs* 1)
        *test-single-mask* (logior *test-single-mask* (ash 1 slot)))
  (test-clear-dirty slot)
  nil)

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

  ;; 5. GMMU reset automatically releases active owners cleanly
  (core:gpuown-reset core:*gpuown*)
  (core:gpuown-begin core:*gpuown* #x100010000 #x4000 7 0 6)
  (setf (aref *mx-gpuown-gva* 7) #x10000000
        (aref *mx-gpuown-span* 7) #x4000
        (aref *mx-gpuown-pa* 7) #x100010000)
  (gmmu-reset)
  (format t "gmmu-reset-rel owners=~D pa7=~D unowned-land=~D~%"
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
          (aref *mx-gpuown-pa* 8))

  ;; 7. Transitive multi-page boundary landing: A [#x100010000, #x100011800) + B [#x100011800, #x100012000)
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  (core:gpuown-reset core:*gpuown*)
  (let ((wb0 *test-wb-calls*))
    (core:gpuown-begin core:*gpuown* #x100010000 #x1800 14 0 8)
    (setf (aref *mx-gpuown-gva* 14) #x10000000
          (aref *mx-gpuown-span* 14) #x1800
          (aref *mx-gpuown-pa* 14) #x100010000)
    (core:gpuown-begin core:*gpuown* #x100011800 #x800 15 0 9)
    (setf (aref *mx-gpuown-gva* 15) #x10001800
          (aref *mx-gpuown-span* 15) #x800
          (aref *mx-gpuown-pa* 15) #x100011800)
    (let ((landt (mx-gpuown-land #x100010100 0)))
      (format t "transitive land=~D wb=~D owners=~D trapped=~D~%"
              landt (- *test-wb-calls* wb0)
              (core:go-owners-active core:*gpuown*)
              (core:gpuown-trapped-p core:*gpuown* #x100010000 #x2000))))

  ;; 8. GMMU unmap releases overlapping owners before unmapping
  (core:gpuown-reset core:*gpuown*)
  (core:gpuown-begin core:*gpuown* #x100010000 #x4000 16 0 10)
  (setf (aref *mx-gpuown-gva* 16) #x10000000
        (aref *mx-gpuown-span* 16) #x4000
        (aref *mx-gpuown-pa* 16) #x100010000)
  (gmmu-unmap #x10000000 #x10000 0 0)
  (format t "gmmu-unmap-rel owners=~D pa16=~D~%"
          (core:go-owners-active core:*gpuown*)
          (aref *mx-gpuown-pa* 16))

  ;; 9. Split-owner release-slot + prepare-writeback shared-boundary landing
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  (core:gpuown-reset core:*gpuown*)
  (core:gpuown-begin core:*gpuown* #x100010000 #x1000 17 0 11)
  (core:gpuown-begin core:*gpuown* #x100014000 #x1000 17 0 12)
  (setf (aref *mx-gpuown-gva* 17) #x10000000
        (aref *mx-gpuown-span* 17) #x1000
        (aref *mx-gpuown-pa* 17) #x100010000)
  (mx-gpuown-release-slot 17)
  (let ((split-owners (core:go-owners-active core:*gpuown*))
        (split-trap (core:gpuown-trapped-p core:*gpuown* #x100010000 #x5000))
        (wb1 *test-wb-calls*))
    (core:gpuown-begin core:*gpuown* #x100010000 #x1800 18 0 13)
    (setf (aref *mx-gpuown-gva* 18) #x10000000
          (aref *mx-gpuown-span* 18) #x1800
          (aref *mx-gpuown-pa* 18) #x100010000)
    (core:gpuown-begin core:*gpuown* #x100011800 #x800 19 0 14)
    (setf (aref *mx-gpuown-gva* 19) #x10001800
          (aref *mx-gpuown-span* 19) #x800
          (aref *mx-gpuown-pa* 19) #x100011800)
    (mx-gpuown-prepare-writeback 18)
    (format t "split-and-prep split=(~D ~D) prep=(~D ~D ~D)~%"
            split-owners split-trap
            (core:go-owners-active core:*gpuown*)
            (core:gpuown-trapped-p core:*gpuown* #x100010000 #x2000)
            (- *test-wb-calls* wb1)))

  ;; 10. Split-owner mx-gpuown-land: intervening owner + second split piece both landed & unguarded
  (core:gpuown-reset core:*gpuown*)
  (let ((wb2 *test-wb-calls*))
    (core:gpuown-begin core:*gpuown* #x100010000 #x1000 20 0 15)
    (core:gpuown-begin core:*gpuown* #x100012000 #x1000 20 0 16)
    (setf (aref *mx-gpuown-gva* 20) #x10000000
          (aref *mx-gpuown-span* 20) #x3000
          (aref *mx-gpuown-pa* 20) #x100010000)
    (core:gpuown-begin core:*gpuown* #x100011000 #x1000 21 0 17)
    (setf (aref *mx-gpuown-gva* 21) #x10001000
          (aref *mx-gpuown-span* 21) #x1000
          (aref *mx-gpuown-pa* 21) #x100011000)
    (let ((land-sp (mx-gpuown-land #x100010100 0)))
      (format t "split-land land=~D wb=~D owners=~D trapped=~D~%"
              land-sp (- *test-wb-calls* wb2)
              (core:go-owners-active core:*gpuown*)
              (core:gpuown-trapped-p core:*gpuown* #x100010000 #x3000))))

  ;; 11. Interior-overlap & unowned mx-gpuown-prepare-writeback
  (core:gpuown-reset core:*gpuown*)
  (let ((wb3 *test-wb-calls*))
    (core:gpuown-begin core:*gpuown* #x100011000 #x1000 23 0 18)
    (setf (aref *mx-gpuown-gva* 23) #x10001000
          (aref *mx-gpuown-span* 23) #x1000
          (aref *mx-gpuown-pa* 23) #x100011000)
    (mx-gpuown-prepare-writeback 22 #x10000000 #x3000)
    (format t "unowned-interior wb=~D owners=~D trapped=~D~%"
            (- *test-wb-calls* wb3)
            (core:go-owners-active core:*gpuown*)
            (core:gpuown-trapped-p core:*gpuown* #x100010000 #x3000)))

  ;; 12. gmmu-unmap own=1 (non-matching vs matching cpu) + gmmu-map remap without cooldown poisoning
  (core:gpuown-reset core:*gpuown*)
  (let ((traps0 (core:go-cpu-traps core:*gpuown*)))
    (core:gpuown-begin core:*gpuown* #x100010000 #x1000 24 0 19)
    (core:gpuown-begin core:*gpuown* #x100013000 #x1000 24 0 20)
    (setf (aref *mx-gpuown-gva* 24) #x10000000
          (aref *mx-gpuown-span* 24) #x4000
          (aref *mx-gpuown-pa* 24) #x100010000)
    (gmmu-unmap #x10000000 #x10000 1 #x100090000)
    (let ((keep-n (core:go-owners-active core:*gpuown*)))
      (gmmu-unmap #x10000000 #x10000 1 #x100010000)
      (let ((drop-n (core:go-owners-active core:*gpuown*))
            (cool1 (core:gpuown-granule-cooldown-p core:*gpuown* #x100010000 #x4000)))
        (gmmu-map #x10000000 #x100010000 #x10000 0)
        (core:gpuown-begin core:*gpuown* #x100010000 #x2000 25 0 21)
        (setf (aref *mx-gpuown-gva* 25) #x10000000
              (aref *mx-gpuown-span* 25) #x2000
              (aref *mx-gpuown-pa* 25) #x100010000)
        (gmmu-map #x10000000 #x100020000 #x10000 0)
        (format t "gmmu-own keep=~D drop=~D remap=~D traps-eq=~D cool=(~D ~D)~%"
                keep-n drop-n
                (core:go-owners-active core:*gpuown*)
                (if (= (core:go-cpu-traps core:*gpuown*) traps0) 1 0)
                cool1
                (core:gpuown-granule-cooldown-p core:*gpuown* #x100010000 #x2000)))))

  ;; 13. mx-sync-targets-batched: force=0 skips owned slot & flushes unowned + sibling; force=1 batches multi-slot + sibling
  (gmmu-reset)
  (gmmu-map #x10000000 #x100010000 #x20000 0)
  (core:gpuown-reset core:*gpuown*)
  (present:rtcache-reset)
  (setq *test-single-wbs* 0 *test-single-mask* 0 *test-batch-enq* 0)
  ;; Slot 1: owned at GVA #x10000000 (PA #x100010000, 16x16x4 = #x400)
  ;; Slot 2: unowned at GVA #x10004000 (PA #x100014000, span #x1800)
  ;; Slot 3: owned sibling sharing page #x100015000 boundary at GVA #x10005800 (PA #x100015800, span #x800)
  (present:rtcache-record 1 1 1 #x10000000 16 16 0 0 1 64 0 #x400 0)
  (present:rtcache-record 2 2 1 #x10004000 16 16 0 0 1 64 0 #x1800 0)
  (present:rtcache-record 3 3 1 #x10005800 16 16 0 0 1 64 0 #x800 0)
  (present:rtcache-mark-dirty 1)
  (present:rtcache-mark-dirty 2)
  (present:rtcache-mark-dirty 3)
  (core:gpuown-begin core:*gpuown* #x100010000 #x400 1 0 30)
  (setf (aref *mx-gpuown-gva* 1) #x10000000 (aref *mx-gpuown-span* 1) #x400 (aref *mx-gpuown-pa* 1) #x100010000)
  (core:gpuown-begin core:*gpuown* #x100015800 #x800 3 0 31)
  (setf (aref *mx-gpuown-gva* 3) #x10005800 (aref *mx-gpuown-span* 3) #x800 (aref *mx-gpuown-pa* 3) #x100015800)
  ;; force=0 over all: slot 1 skipped (owned!), slot 2 written & lands sibling slot 3 on shared page #x100015000
  (let ((n0 (mx-sync-targets-batched nil 0 0 0 rc sl gv sp
                                     #x400 test-single-wb test-get-u32
                                     (test-clear-dirty sl))))
    (let ((own1-after-f0 (mx-gpuown-owned-p 1 #x10000000))
          (own3-after-f0 (mx-gpuown-owned-p 3 #x10005800))
          (mask0 *test-single-mask*))
      ;; Now re-mark slots 1 & 2 dirty + arm slot 1 & sibling slot 4 on page #x100015000; force=1 batches slots 1+2 and flushes sibling 4
      (present:rtcache-mark-dirty 1)
      (present:rtcache-mark-dirty 2)
      (present:rtcache-record 4 4 1 #x10005800 16 16 0 0 1 64 0 #x800 0)
      (present:rtcache-mark-dirty 4)
      (core:gpuown-begin core:*gpuown* #x100015800 #x800 4 0 32)
      (setf (aref *mx-gpuown-gva* 4) #x10005800 (aref *mx-gpuown-span* 4) #x800 (aref *mx-gpuown-pa* 4) #x100015800)
      (setq *test-single-mask* 0 *test-batch-enq* 0)
      (let ((n1 (mx-sync-targets-batched nil 0 0 1 rc sl gv sp
                                         #x400 test-single-wb test-get-u32
                                         (test-clear-dirty sl))))
        (format t "sync-batched f0=(~D own1=~D own3=~D mask=#x~X) f1=(~D enq=~D sibmask=#x~X owners=~D)~%"
                n0 own1-after-f0 own3-after-f0 mask0
                n1 *test-batch-enq* *test-single-mask*
                (core:go-owners-active core:*gpuown*)))))

  ;; 14. Multi-page owner sharing only its tail page: release sets go-lower-trap=1 so unshared head page unguards
  (gmmu-reset)
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  (core:gpuown-reset core:*gpuown*)
  (core:gpuown-begin core:*gpuown* #x100010000 #x1800 26 0 40)
  (setf (aref *mx-gpuown-gva* 26) #x10000000 (aref *mx-gpuown-span* 26) #x1800 (aref *mx-gpuown-pa* 26) #x100010000)
  (core:gpuown-begin core:*gpuown* #x100011800 #x800 27 0 41)
  (setf (aref *mx-gpuown-gva* 27) #x10001800 (aref *mx-gpuown-span* 27) #x800 (aref *mx-gpuown-pa* 27) #x100011800)
  (mx-gpuown-release-slot 26)
  (format t "multipage-tail lower=~D head-trap=~D tail-trap=~D own27=~D~%"
          (core:go-lower-trap core:*gpuown*)
          (core:gpuown-trapped-p core:*gpuown* #x100010000 #x1000)
          (core:gpuown-trapped-p core:*gpuown* #x100011000 #x1000)
          (mx-gpuown-owned-p 27 #x10001800))
  (mx-gpuown-release-slot 27)

  ;; 15. Runtime host page size init + 16 KiB & 64 KiB host page alignment (shared release, transitive land, prepare-wb)
  (let ((ps (mx-gpuown-init-page-size)))
    (declare (type (unsigned-byte 64) ps))
    (let ((init-ok (if (and (>= ps 4096) (= (logand ps (- ps 1)) 0)
                            (= (core:go-page-size core:*gpuown*) (core:host-page-size)))
                       1 0)))
      ;; 16 KiB host page: shared-page release keeps trap until second owner releases
      (gmmu-reset)
      (gmmu-map #x10000000 #x100010000 #x40000 0)
      (core:gpuown-configure core:*gpuown* 16 1200 120 #x4000)
      (core:gpuown-reset core:*gpuown*)
      (core:gpuown-begin core:*gpuown* #x100010000 #x1000 28 0 50)
      (setf (aref *mx-gpuown-gva* 28) #x10000000 (aref *mx-gpuown-span* 28) #x1000 (aref *mx-gpuown-pa* 28) #x100010000)
      (core:gpuown-begin core:*gpuown* #x100012000 #x1000 29 0 51)
      (setf (aref *mx-gpuown-gva* 29) #x10002000 (aref *mx-gpuown-span* 29) #x1000 (aref *mx-gpuown-pa* 29) #x100012000)
      (mx-gpuown-release-slot 28)
      (let ((k16-mid-trap (core:gpuown-trapped-p core:*gpuown* #x100010000 #x4000)))
        (mx-gpuown-release-slot 29)
        (let ((k16-end-trap (core:gpuown-trapped-p core:*gpuown* #x100010000 #x4000))
              (wb16 *test-wb-calls*))
          ;; 16 KiB transitive boundary: [#x100010000, #x100014800) + [#x100014800, #x100016000), fault at #x100010100
          (core:gpuown-reset core:*gpuown*)
          (core:gpuown-begin core:*gpuown* #x100010000 #x4800 30 0 52)
          (setf (aref *mx-gpuown-gva* 30) #x10000000 (aref *mx-gpuown-span* 30) #x4800 (aref *mx-gpuown-pa* 30) #x100010000)
          (core:gpuown-begin core:*gpuown* #x100014800 #x1800 31 0 53)
          (setf (aref *mx-gpuown-gva* 31) #x10004800 (aref *mx-gpuown-span* 31) #x1800 (aref *mx-gpuown-pa* 31) #x100014800)
          (let ((land16 (mx-gpuown-land #x100010100 0))
                (wb16-d (- *test-wb-calls* wb16))
                (trap16 (core:gpuown-trapped-p core:*gpuown* #x100010000 #x8000))
                (wb64 *test-wb-calls*))
            ;; 64 KiB host page: prepare-writeback on slot 32 lands sibling 33 sharing same 64 KiB page
            (core:gpuown-configure core:*gpuown* 16 1200 120 #x10000)
            (core:gpuown-reset core:*gpuown*)
            (core:gpuown-begin core:*gpuown* #x100010000 #x1000 32 0 54)
            (setf (aref *mx-gpuown-gva* 32) #x10000000 (aref *mx-gpuown-span* 32) #x1000 (aref *mx-gpuown-pa* 32) #x100010000)
            (core:gpuown-begin core:*gpuown* #x100018000 #x1000 33 0 55)
            (setf (aref *mx-gpuown-gva* 33) #x10008000 (aref *mx-gpuown-span* 33) #x1000 (aref *mx-gpuown-pa* 33) #x100018000)
            (mx-gpuown-prepare-writeback 32)
            (format t "host-ps init=~D k16=(~D ~D land=~D wb=~D trap=~D) k64=(wb=~D owners=~D trap=~D)~%"
                    init-ok k16-mid-trap k16-end-trap land16 wb16-d trap16
                    (- *test-wb-calls* wb64)
                    (core:go-owners-active core:*gpuown*)
                    (core:gpuown-trapped-p core:*gpuown* #x100010000 #x10000))
            (mx-gpuown-init-page-size)))))
  ;; 16. GOB-unrolled block-linear detiler edge-tile equivalence (full 64B GOB + <64B tail widths)
  (dolist (wb '(48 64 80 112))
    (dolist (bh '(0 1 2))
      (let ((x16 (mx-bl-x 16 bh 0))
            (x32 (mx-bl-x 32 bh 0))
            (x48 (mx-bl-x 48 bh 0))
            (bstep (ash 512 bh)))
        (dotimes (y 10)
          (let ((yz (mx-bl-yz y 0 wb 10 bh 0))
                (gob 0)
                (x 0))
            (setq gob yz)
            (loop while (<= (+ x 64) wb) do
              (unless (and (= gob (mx-bl-offset x y 0 wb 10 bh 0))
                           (= (+ gob x16) (mx-bl-offset (+ x 16) y 0 wb 10 bh 0))
                           (= (+ gob x32) (mx-bl-offset (+ x 32) y 0 wb 10 bh 0))
                           (= (+ gob x48) (mx-bl-offset (+ x 48) y 0 wb 10 bh 0)))
                (error "nx_gpuown_wb: GOB-unrolled offset mismatch wb=~D bh=~D x=~D y=~D" wb bh x y))
              (setq x (+ x 64) gob (+ gob bstep)))
            (loop while (< x wb) do
              (unless (= (+ yz (mx-bl-x x bh 0)) (mx-bl-offset x y 0 wb 10 bh 0))
                (error "nx_gpuown_wb: GOB tail offset mismatch wb=~D bh=~D x=~D y=~D" wb bh x y))
              (setq x (+ x 16))))))))

  ;; 16. mx-gpuown-try-arm fast-path (exact owner skips guard syscall) & fallback on size mismatch
  (gmmu-reset)
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  (core:gpuown-reset core:*gpuown*)
  (core:gpuown-begin core:*gpuown* #x100010000 #x4000 6 0 60)
  (setf (aref *mx-gpuown-gva* 6) #x10000000
        (aref *mx-gpuown-span* 6) #x4000
        (aref *mx-gpuown-pa* 6) #x100010000)
  (setq *mx-gpuown-trap-enabled* 1)
  (let ((hit (mx-gpuown-try-arm 6 #x10000000 #x4000))
        (miss (mx-gpuown-try-arm 6 #x10000000 #x8000)))
    (setq *mx-gpuown-trap-enabled* 0)
    (format t "try-arm hit=~D miss=~D owners=~D~%"
            hit miss (core:go-owners-active core:*gpuown*)))

  ;; 17. mx-do-copy-u16-tile 16B GOB bulk writeback
  (gmmu-reset)
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  (setq *test-u16-bulk-calls* 0 *test-u16-bulk-bytes* 0)
  (mx-do-copy-u16-tile (0 0 16 8 8 #x10000000 32 1 1 0 0) test-get-u32 test-wb-to-wmem)
  (format t "u16-bulk calls=~D bytes=~D~%" *test-u16-bulk-calls* *test-u16-bulk-bytes*)

  ;; 18. Compute-WB gpuown: fallback (disabled/unmapped/guard-fail), fast-path hit, CPU fault land, gmmu-unmap, range/all release
  (gmmu-reset)
  (gmmu-map #x10000000 #x100010000 #x20000 0)
  (core:gpuown-reset core:*gpuown*)
  (mx-gpuown-cwb-release-all)
  (let ((saved-cwb *mx-gpuown-cwb-enabled*))
    (setq *mx-gpuown-cwb-enabled* 0)
    (let ((dis (mx-gpuown-cwb-try-arm #x10000000 #x4000)))
      (setq *mx-gpuown-cwb-enabled* saved-cwb
            *mx-gpuown-trap-enabled* 1)
    (let ((unm (mx-gpuown-cwb-try-arm #x30000000 #x1000))
          (gfail (mx-gpuown-cwb-try-arm #x10000000 #x4000)))
      ;; Seed CWB slot 0 (#x10000) covering [#x10000000, #x10004000) -> PA #x100010000
      (core:gpuown-begin core:*gpuown* #x100010000 #x4000 +mx-gpuown-cwb-base+ 0 70)
      (setf (aref *mx-gpuown-cwb-gva* 0) #x10000000
            (aref *mx-gpuown-cwb-span* 0) #x4000
            (aref *mx-gpuown-cwb-pa* 0) #x100010000)
      (let ((hit-exact (mx-gpuown-cwb-try-arm #x10000000 #x4000))
            (hit-sub (mx-gpuown-cwb-try-arm #x10001000 #x1000))
            (wb0 *test-wb-calls*))
        ;; CPU fault on CWB page lands, calls mx-before-read with exact (gva, span), sets cooldown, clears slot
        (let ((landed (mx-gpuown-land #x100010200 0))
              (wb-d (- *test-wb-calls* wb0))
              (wb-g *test-wb-gva*)
              (wb-s *test-wb-span*)
              (cool (core:gpuown-granule-cooldown-p core:*gpuown* #x100010000 #x4000))
              (pa-after (aref *mx-gpuown-cwb-pa* 0)))
          ;; Range release drops overlapping CWB slot 0 + co-resident RT slot 8, keeps non-overlapping CWB slot 1 + RT slot 9
          (core:gpuown-reset core:*gpuown*)
          (core:gpuown-begin core:*gpuown* #x100010000 #x2000 +mx-gpuown-cwb-base+ 0 71)
          (setf (aref *mx-gpuown-cwb-gva* 0) #x10000000 (aref *mx-gpuown-cwb-span* 0) #x2000 (aref *mx-gpuown-cwb-pa* 0) #x100010000)
          (core:gpuown-begin core:*gpuown* #x100018000 #x2000 (+ +mx-gpuown-cwb-base+ 1) 0 72)
          (setf (aref *mx-gpuown-cwb-gva* 1) #x10008000 (aref *mx-gpuown-cwb-span* 1) #x2000 (aref *mx-gpuown-cwb-pa* 1) #x100018000)
          (core:gpuown-begin core:*gpuown* #x10001C000 #x2000 9 0 73)
          (setf (aref *mx-gpuown-gva* 9) #x1000C000 (aref *mx-gpuown-span* 9) #x2000 (aref *mx-gpuown-pa* 9) #x10001C000)
          (mx-gpuown-cwb-release-range #x10000000 #x2000)
          (let ((pa0-rng (aref *mx-gpuown-cwb-pa* 0))
                (pa1-rng (aref *mx-gpuown-cwb-pa* 1)))
            ;; release-all drops remaining CWB slot 1 while keeping RT slot 9
            (mx-gpuown-cwb-release-all)
            (let ((pa1-all (aref *mx-gpuown-cwb-pa* 1))
                  (rt9-keep (mx-gpuown-owned-p 9 #x1000C000)))
              ;; gmmu-unmap drops active CWB owner cleanly
              (core:gpuown-begin core:*gpuown* #x100010000 #x2000 +mx-gpuown-cwb-base+ 0 74)
              (setf (aref *mx-gpuown-cwb-gva* 0) #x10000000 (aref *mx-gpuown-cwb-span* 0) #x2000 (aref *mx-gpuown-cwb-pa* 0) #x100010000)
              (gmmu-unmap #x10000000 #x4000 0 0)
              (setq *mx-gpuown-trap-enabled* 0)
              (format t "cwb-gpuown fb=(~D ~D ~D) hit=(~D ~D) land=(~D wb=~D #x~X #x~X cool=~D pa=~D) rel=(~D ~D ~D rt9=~D unmap=~D)~%"
                      dis unm gfail hit-exact hit-sub
                      landed wb-d wb-g wb-s cool pa-after
                      pa0-rng (if (/= pa1-rng 0) 1 0) pa1-all rt9-keep
                      (aref *mx-gpuown-cwb-pa* 0)))))))))
  ;; 19. mx-gpuown-cwb-release-range: (a) sub-page co-resident RT on same host page, (b) non-contiguous GVA (pa=0)
  (gmmu-reset)
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  (gmmu-map #x20000000 #x100020000 #x1000 0)
  (gmmu-map #x20001000 #x100040000 #x1000 0)
  (core:gpuown-reset core:*gpuown*)
  (let ((wb-a *test-wb-calls*))
    ;; (a) RT slot 10 at [PA #x100010000, +0x200), unaligned compute buffer at [PA #x100010800, +0x400) on same page
    (core:gpuown-begin core:*gpuown* #x100010000 #x200 10 0 80)
    (setf (aref *mx-gpuown-gva* 10) #x10000000 (aref *mx-gpuown-span* 10) #x200 (aref *mx-gpuown-pa* 10) #x100010000)
    (mx-gpuown-cwb-release-range #x10000800 #x400)
    (let ((sub-wb (- *test-wb-calls* wb-a))
          (sub-own (core:go-owners-active core:*gpuown*))
          (sub-trap (core:gpuown-trapped-p core:*gpuown* #x100010000 #x1000))
          (wb-b *test-wb-calls*))
      ;; (b) Non-contiguous GVA [#x20000000, #x20002000) (pa=0) with RT slot 11 on second page (#x20001000 -> PA #x100040000)
      (core:gpuown-begin core:*gpuown* #x100040000 #x1000 11 0 81)
      (setf (aref *mx-gpuown-gva* 11) #x20001000 (aref *mx-gpuown-span* 11) #x1000 (aref *mx-gpuown-pa* 11) #x100040000)
      (mx-gpuown-cwb-release-range #x20000000 #x2000)
      (format t "cwb-rel-edge sub=(wb=~D own=~D trap=~D) noncontig=(wb=~D own=~D trap=~D)~%"
              sub-wb sub-own sub-trap
              (- *test-wb-calls* wb-b)
              (core:go-owners-active core:*gpuown*)
              (core:gpuown-trapped-p core:*gpuown* #x100040000 #x1000))))
  ;; 20. mx-wmem-fault -> host-gpuown-mbox-submit -> mx-gpuown-land (disabled, unowned, RT fault, CWB fault)
  (gmmu-reset)
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  (core:gpuown-reset core:*gpuown*)
  (core:gpuown-begin core:*gpuown* #x100010000 #x4000 12 0 90)
  (setf (aref *mx-gpuown-gva* 12) #x10000000
        (aref *mx-gpuown-span* 12) #x4000
        (aref *mx-gpuown-pa* 12) #x100010000)
  (core:gpuown-begin core:*gpuown* #x100018000 #x2000 +mx-gpuown-cwb-base+ 0 91)
  (setf (aref *mx-gpuown-cwb-gva* 0) #x10008000
        (aref *mx-gpuown-cwb-span* 0) #x2000
        (aref *mx-gpuown-cwb-pa* 0) #x100018000)
  (let ((saved-cwb *mx-gpuown-cwb-enabled*))
    (setq *mx-gpuown-trap-enabled* 0 *mx-gpuown-cwb-enabled* 0)
    (let* ((wb0 *test-wb-calls*)
           (f-dis (mx-wmem-fault #x100010100)))
      (setq *mx-gpuown-trap-enabled* 1 *mx-gpuown-cwb-enabled* saved-cwb)
      (let* ((f-miss (mx-wmem-fault #x10001F000))
             (f-rt (mx-wmem-fault #x100010100))
             (wb-rt (- *test-wb-calls* wb0))
             (own-mid (core:go-owners-active core:*gpuown*))
             (f-cwb (mx-wmem-fault #x100018200))
             (wb-cwb (- *test-wb-calls* wb0 wb-rt))
             (own-end (core:go-owners-active core:*gpuown*)))
        (setq *mx-gpuown-trap-enabled* 0)
        (format t "wmem-fault dis=~D miss=~D rt=(~D wb=~D own=~D) cwb=(~D wb=~D own=~D)~%"
                f-dis f-miss f-rt wb-rt own-mid f-cwb wb-cwb own-end))))
  ;; 21. present-wpg-guest-dirty-span & present-wpg-arm-guest: 1025-page unaligned 4 MiB cap & top-of-u64 saturation (silent on pass)
  (let ((orig-clk (symbol-function 'core:host-wmem-watch-clock))
        (orig-ws (symbol-function 'core:host-wmem-watch-written-since-p))
        (orig-arm (symbol-function 'core:host-wmem-watch-arm)))
    (unwind-protect
         (progn
           (gmmu-reset)
           ;; Map 1026 pages (4 MiB + 8 KiB) at #x40000000 and top u64 page #xFFFFFFFFFFFFF000
           (gmmu-map #x40000000 #x100100000 (* 1026 #x1000) 0)
           (gmmu-map #xFFFFFFFFFFFFF000 #x100800000 #x1000 0)
           (setf (symbol-function 'core:host-wmem-watch-clock) (lambda () 10)
                 (symbol-function 'core:host-wmem-watch-arm) (lambda (pa sz) (declare (ignore pa sz)) 1)
                 (symbol-function 'core:host-wmem-watch-written-since-p)
                 (lambda (pa sz wseen)
                   (declare (ignore wseen))
                   (let ((end (+ pa sz)))
                     (if (or (and (< pa #x100103000) (> end #x100102000))
                             (and (< pa #x100801000) (> end #x100800000)))
                         1 0))))
           ;; Unaligned 4 MiB spans 1025 pages -> accepted by both arm-guest and guest-dirty-span (cap = 4096)
           (unless (= (present::present-wpg-arm-guest (+ #x40000000 #x800) (* 4 1024 1024)) 1)
             (error "nx_gpuown_wb: present-wpg-arm-guest rejected unaligned 4 MiB (1025 pages)"))
           (unless (= (present::present-wpg-arm-guest #x40000000 (* 4097 #x1000)) 0)
             (error "nx_gpuown_wb: present-wpg-arm-guest accepted 4097 pages"))
           (multiple-value-bind (dlo dhi dp tp)
               (present::present-wpg-guest-dirty-span (+ #x40000000 #x800) (* 4 1024 1024) 5)
             (unless (and (= dlo #x40002000) (= dhi #x40003000) (= dp 1) (= tp 1025))
               (error "nx_gpuown_wb: dirty-span unaligned 4 MiB mismatch (~X ~X ~D ~D)" dlo dhi dp tp)))
           (multiple-value-bind (dlo dhi dp tp)
               (present::present-wpg-guest-dirty-span #x40000000 (* 4097 #x1000) 5)
             (declare (ignore dlo dhi dp))
             (unless (= tp 0)
               (error "nx_gpuown_wb: dirty-span accepted 4097 pages (tp=~D)" tp)))
           ;; Real gmmu-translate-run rejects >= +gmmu-va-limit+ cleanly without u64 wrap
           (multiple-value-bind (dlo dhi dp tp)
               (present::present-wpg-guest-dirty-span #xFFFFFFFFFFFFF000 #x1000 5)
             (unless (and (= dlo 0) (= dhi #xFFFFFFFFFFFFFFFF) (= dp 0) (= tp 0))
               (error "nx_gpuown_wb: dirty-span above-limit rejection failed (~X ~X ~D ~D)" dlo dhi dp tp)))
           ;; Top page #xFFFFFFFFFFFFF000 must saturate chi to #xFFFFFFFFFFFFFFFF (never wrap to 0)
           (let ((orig-tr (symbol-function 'gmmu-translate-run)))
             (unwind-protect
                  (progn
                    (setf (symbol-function 'gmmu-translate-run)
                          (lambda (gva max-bytes)
                            (if (and (= gva #xFFFFFFFFFFFFF000) (>= max-bytes #x1000))
                                (logior (ash #x1000 64) #x100800000)
                                (funcall orig-tr gva max-bytes))))
                    (multiple-value-bind (dlo dhi dp tp)
                        (present::present-wpg-guest-dirty-span #xFFFFFFFFFFFFF000 #x1000 5)
                      (unless (and (= dlo #xFFFFFFFFFFFFF000) (= dhi #xFFFFFFFFFFFFFFFF) (= dp 1) (= tp 1))
                        (error "nx_gpuown_wb: dirty-span top-u64 saturation failed (~X ~X ~D ~D)" dlo dhi dp tp))))
               (setf (symbol-function 'gmmu-translate-run) orig-tr)))
           ;; present-wpg-guest-dirty-runs: clean, partial, unaligned (>1 MiB = 257 pages), overflow, unmapped, intrajob
           (let ((offs (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
                 (lens (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)))
             (gmmu-map #x50000000 #x100200000 (* 260 #x1000) 0)
             ;; Clean: clock == wseen -> (0, 0)
             (multiple-value-bind (nr db)
                 (present::present-wpg-guest-dirty-runs #x50000000 #x10000 10 offs lens 64)
               (unless (and (= nr 0) (= db 0))
                 (error "nx_gpuown_wb: dirty-runs clean clock==wseen got (~D ~D)" nr db)))
             ;; Clean: clock > wseen, no dirty pages -> (0, 0)
             (multiple-value-bind (nr db)
                 (present::present-wpg-guest-dirty-runs #x50000000 #x10000 5 offs lens 64)
               (unless (and (= nr 0) (= db 0))
                 (error "nx_gpuown_wb: dirty-runs clean no-dirty got (~D ~D)" nr db)))
             ;; Partial: pages 1,2 (coalesced 8 KiB) + page 10 (4 KiB) -> 2 runs, 12288 B
             (setf (symbol-function 'core:host-wmem-watch-written-since-p)
                   (lambda (pa sz wseen)
                     (declare (ignore wseen))
                     (let ((end (+ pa sz)))
                       (if (or (and (< pa #x100202000) (> end #x100201000))
                               (and (< pa #x100203000) (> end #x100202000))
                               (and (< pa #x10020B000) (> end #x10020A000)))
                           1 0))))
             (multiple-value-bind (nr db)
                 (present::present-wpg-guest-dirty-runs #x50000000 #x10000 5 offs lens 64)
               (unless (and (= nr 2) (= db 12288)
                            (= (aref offs 0) #x1000) (= (aref lens 0) 8192)
                            (= (aref offs 1) #xA000) (= (aref lens 1) 4096))
                 (error "nx_gpuown_wb: dirty-runs partial mismatch (~D ~D ~X/~D ~X/~D)"
                        nr db (aref offs 0) (aref lens 0) (aref offs 1) (aref lens 1))))
             ;; Overflow (max-runs = 1 with 2 dirty runs) -> collapses to (1, #x10000)
             (multiple-value-bind (nr db)
                 (present::present-wpg-guest-dirty-runs #x50000000 #x10000 5 offs lens 1)
               (unless (and (= nr 1) (= db #x10000) (= (aref offs 0) 0) (= (aref lens 0) #x10000))
                 (error "nx_gpuown_wb: dirty-runs run-cap overflow mismatch (~D ~D ~X/~D)"
                        nr db (aref offs 0) (aref lens 0))))
             ;; Unaligned > 1 MiB (257 pages: gva=#x50000800, bytes=1 MiB + 100): dirty page 0 and page 256
             (setf (symbol-function 'core:host-wmem-watch-written-since-p)
                   (lambda (pa sz wseen)
                     (declare (ignore wseen))
                     (let ((end (+ pa sz)))
                       (if (or (and (< pa #x100201000) (> end #x100200000))
                               (and (< pa #x100301000) (> end #x100300000)))
                           1 0))))
             (let ((span-bytes (+ (* 256 #x1000) 100)))
               (multiple-value-bind (nr db)
                   (present::present-wpg-guest-dirty-runs (+ #x50000000 #x800) span-bytes 5 offs lens 64)
                 (unless (and (= nr 2)
                              (= (aref offs 0) 0) (= (aref lens 0) #x800)
                              (= (aref offs 1) (- #x100000 #x800)) (= (aref lens 1) (+ #x800 100))
                              (= db (+ #x1000 100)))
                   (error "nx_gpuown_wb: dirty-runs unaligned 257-page mismatch (~D ~D ~X/~D ~X/~D)"
                          nr db (aref offs 0) (aref lens 0) (aref offs 1) (aref lens 1)))))
             ;; Page-cap overflow (> 4096 pages) -> collapses to (1, bytes32)
             (let ((big (* 4097 #x1000)))
               (multiple-value-bind (nr db)
                   (present::present-wpg-guest-dirty-runs #x50000000 big 5 offs lens 64)
                 (unless (and (= nr 1) (= db big) (= (aref offs 0) 0) (= (aref lens 0) big))
                   (error "nx_gpuown_wb: dirty-runs page-cap overflow mismatch (~D ~D)" nr db))))
             ;; Unmapped tail (maps 260 pages; ask for 264 pages) -> collapses to (1, bytes32)
             (let ((ub (* 264 #x1000)))
               (multiple-value-bind (nr db)
                   (present::present-wpg-guest-dirty-runs #x50000000 ub 5 offs lens 64)
                 (unless (and (= nr 1) (= db ub) (= (aref offs 0) 0) (= (aref lens 0) ub))
                   (error "nx_gpuown_wb: dirty-runs unmapped mismatch (~D ~D)" nr db))))
             ;; Intra-job token (bit 63 set) -> treated as unwatched, collapses to (1, #x10000)
             (multiple-value-bind (nr db)
                 (present::present-wpg-guest-dirty-runs #x50000000 #x10000
                   (logior (present::+present-wseen-intrajob+) 10) offs lens 64)
               (unless (and (= nr 1) (= db #x10000) (= (aref offs 0) 0) (= (aref lens 0) #x10000))
                 (error "nx_gpuown_wb: dirty-runs intrajob token mismatch (~D ~D)" nr db)))))
      (setf (symbol-function 'core:host-wmem-watch-clock) orig-clk
            (symbol-function 'core:host-wmem-watch-written-since-p) orig-ws
            (symbol-function 'core:host-wmem-watch-arm) orig-arm)))
  ;; 22. Silent assertions: CWB displacing owned dirty RT clears rtc-owned; try-arm fast-path restores rtc-owned;
  ;;     4096-page WPG cap; mx-park wait-gen advances.
  (let ((orig-guard (symbol-function 'core:host-wmem-guard))
        (orig-arm   (symbol-function 'core:host-wmem-watch-arm))
        (rc present:*rtcache*))
    (unwind-protect
        (progn
          (setf (symbol-function 'core:host-wmem-guard) (lambda (a s on) (declare (ignore a s on)) 0)
                (symbol-function 'core:host-wmem-watch-arm) (lambda (pa sz) (declare (ignore pa sz)) 0))
          (gmmu-reset)
          (gmmu-map #x10000000 #x100010000 #x10000 0)
          (core:gpuown-reset core:*gpuown*)
          (core:rtcache-reset-of rc)
          (mx-gpuown-cwb-release-all)
          (setq *mx-gpuown-trap-enabled* 1)
          ;; Dirty RT slot 3 owned at [#x10000000, +0x4000)
          (core:rtcache-record-of rc 3 301 1 #x10000000 64 64 37 0 0 256 0 #x4000 0)
          (core:rtcache-mark-dirty 301)
          (unless (= (mx-gpuown-arm 3 #x10000000 #x4000) 1)
            (error "gpuown_wb: (22) mx-gpuown-arm failed"))
          (unless (= (core:rtc-unowned-dirty rc) 0)
            (error "gpuown_wb: (22) rtc-unowned-dirty expected 0 after arm"))
          ;; Fast-path hit in mx-gpuown-try-arm MUST restore rtc-owned=1
          (core:rtcache-set-owned rc 3 0)
          (unless (and (= (mx-gpuown-try-arm 3 #x10000000 #x4000) 1)
                       (= (core:rtc-unowned-dirty rc) 0))
            (error "gpuown_wb: (22) mx-gpuown-try-arm fast-path did not restore rtc-owned=1"))
          ;; A target in two pieces of memory: both are owned and guarded; a piece that cannot be guarded leaves none; a fault in
          ;; either brings the target back and takes both guards away
          (let ((guards nil) (refuse 0))
            (setf (symbol-function 'core:host-wmem-guard)
                  (lambda (a s on)
                    (cond ((and (= on 1) (= a refuse)) -1)
                          (t (loop for p from a below (+ a s) by #x1000 do
                               (setq guards (if (= on 1) (adjoin p guards) (remove p guards))))
                             0))))
            (flet ((fresh ()
                     (gmmu-reset)
                     (gmmu-map #x10000000 #x100010000 #x3000 0)
                     (gmmu-map #x10003000 #x100090000 #x1000 0)
                     (core:gpuown-reset core:*gpuown*)
                     (core:rtcache-reset-of rc)
                     (core:rtcache-record-of rc 3 301 1 #x10000000 64 64 37 0 0 256 0 #x4000 0)
                     (core:rtcache-mark-dirty 301)))
              (dolist (fault '(#x100011000 #x100090004))
                (fresh)
                (let* ((armed (mx-gpuown-arm 3 #x10000000 #x4000)) (n (length guards)) (owners (core:go-owners-active core:*gpuown*))
                       (again (mx-gpuown-try-arm 3 #x10000000 #x4000)) (wb *test-wb-calls*) (land (mx-gpuown-land fault 0)))
                  (format t "two pieces: armed ~D, ~D pages guarded, ~D owners, again ~D; a fault in #x~X lands ~D with ~D written back, ~D guarded and ~D owned after it~%"
                          armed n owners again fault land (- *test-wb-calls* wb) (length guards) (core:go-owners-active core:*gpuown*))))
              (fresh)
              (setq refuse #x100090000)
              (format t "the second one refused: armed ~D, ~D pages guarded, ~D owners~%"
                      (mx-gpuown-arm 3 #x10000000 #x4000) (length guards) (core:go-owners-active core:*gpuown*)))
            (setf (symbol-function 'core:host-wmem-guard) (lambda (a s on) (declare (ignore a s on)) 0))
            (gmmu-reset)
            (gmmu-map #x10000000 #x100010000 #x10000 0)
            (core:gpuown-reset core:*gpuown*)
            (core:rtcache-reset-of rc)
            (core:rtcache-record-of rc 3 301 1 #x10000000 64 64 37 0 0 256 0 #x4000 0)
            (core:rtcache-mark-dirty 301)
            (mx-gpuown-arm 3 #x10000000 #x4000))
          ;; CWB displacing RT slot 3 MUST clear rtc-owned[3]=0 and restore rtc-unowned-dirty=1
          (unless (= (mx-gpuown-cwb-try-arm #x10000000 #x2000) 1)
            (error "gpuown_wb: (22) mx-gpuown-cwb-try-arm fresh failed"))
          (unless (= (core:rtc-unowned-dirty rc) 1)
            (error "gpuown_wb: (22) CWB displacement did not clear RT rtc-owned (unowned=~D)"
                   (core:rtc-unowned-dirty rc)))
          ;; 4096-page WPG cap: 4096 pages (16 MiB) allowed, 4097 pages refused (0)
          (gmmu-reset)
          (gmmu-map #x20000000 #x100000000 (* 4097 #x1000) 0)
          (unless (= (present::present-wpg-arm-guest #x20000000 (* 4096 #x1000)) 1)
            (error "gpuown_wb: (22) 4096-page WPG arm unexpectedly failed"))
          (unless (= (present::present-wpg-arm-guest #x20000000 (* 4097 #x1000)) 0)
            (error "gpuown_wb: (22) 4097-page WPG arm unexpectedly succeeded"))
          ;; mx-park and mx-park-over both advance *mx-wait-gen*
          (let ((wg0 *mx-wait-gen*))
            (mx-park 0 +park-syncpoint+ 0 0 1 0)
            (unless (> *mx-wait-gen* wg0)
              (error "gpuown_wb: (22) mx-park did not advance *mx-wait-gen*"))
            (let ((wg1 *mx-wait-gen*))
              (setf (aref *mx-park* 0) +park-syncpoint+
                    (aref *mx-park-addr* 0) 0
                    (aref *mx-park-val* 0) 0
                    (aref *mx-park-geq* 0) 1)
              (unless (and (mx-park-over 0 0) (> *mx-wait-gen* wg1))
                (error "gpuown_wb: (22) mx-park-over did not advance *mx-wait-gen*"))))
          ;; Full owner table: failed core:gpuown-begin in mx-gpuown-arm MUST preserve rtc-owned=1 on overlapping RT
          (gmmu-reset)
          (gmmu-map #x10000000 #x100010000 #x10000 0)
          (core:gpuown-reset core:*gpuown*)
          (core:rtcache-reset-of rc)
          (core:rtcache-record-of rc 3 301 1 #x10000000 64 64 37 0 0 256 0 #x4000 0)
          (core:rtcache-mark-dirty 301)
          (unless (and (= (mx-gpuown-arm 3 #x10000000 #x4000) 1)
                       (= (core:rtc-unowned-dirty rc) 0))
            (error "gpuown_wb: (22) pre-fill arm failed"))
          ;; Fill remaining (+gpuown-max+ - 1) owner slots with disjoint PAs so gpuown-begin fails on full table
          ;; Synthetic slot IDs sit strictly above +gpuown-max+ so they never collide with valid 0..1023 RT slots.
          (dotimes (k (1- core:+gpuown-max+))
            (let ((pa (+ #x200000000 (* (the (unsigned-byte 64) (+ k 1)) #x1000))))
              (core:gpuown-begin core:*gpuown* pa #x1000 (+ core:+gpuown-max+ 1000 k) 0 (+ 200 k))))
          (unless (and (= (mx-gpuown-arm 4 #x10000000 #x2000) 0)
                       (= (core:rtc-unowned-dirty rc) 0))
            (error "gpuown_wb: (22) failed mx-gpuown-arm clobbered overlapping RT rtc-owned (unowned=~D)"
                   (core:rtc-unowned-dirty rc)))
          ;; :rt-targets 1024 high-slot check: exercise a valid RT slot index >= 512 through rtcache + mx-gpuown-arm
          (unless (= (present:+rtcache-entries+) 1024)
            (error "gpuown_wb: (22) expected :rt-targets 1024, got ~D" (present:+rtcache-entries+)))
          (let ((hi-slot 600))
            (gmmu-reset)
            (gmmu-map #x10000000 #x100010000 #x10000 0)
            (core:gpuown-reset core:*gpuown*)
            (core:rtcache-reset-of rc)
            (core:rtcache-record-of rc hi-slot 901 1 #x10000000 64 64 37 0 0 256 0 #x4000 0)
            (core:rtcache-mark-dirty 901)
            (unless (and (= (mx-gpuown-arm hi-slot #x10000000 #x4000) 1)
                         (= (core:rtc-unowned-dirty rc) 0)
                         (= (mx-gpuown-owned-p hi-slot #x10000000) 1))
              (error "gpuown_wb: (22) high RT slot ~D arm failed (unowned=~D)"
                     hi-slot (core:rtc-unowned-dirty rc)))
            (mx-gpuown-release-slot hi-slot)))
      (setf (symbol-function 'core:host-wmem-guard) orig-guard
            (symbol-function 'core:host-wmem-watch-arm) orig-arm)
      (setq *mx-gpuown-trap-enabled* 0)
      (mx-gpuown-cwb-release-all)
      (core:rtcache-reset-of rc)))
  ;; Declarative table-capacity invariants: *mx-wb-order* matches rtcache capacity,
  ;; *mx-gpuown-* arrays match core:+gpuown-max+ (>= rtcache capacity), and evict cap >= 2x +gpuown-max+.
  (unless (= (length *mx-wb-order*) (present:+rtcache-entries+))
    (error "nx_gpuown_wb: *mx-wb-order* length ~D /= rtcache-entries ~D"
           (length *mx-wb-order*) (present:+rtcache-entries+)))
  (unless (and (= (length *mx-gpuown-gva*) core:+gpuown-max+)
               (= (length *mx-gpuown-disp-slots*) core:+gpuown-max+)
               (>= core:+gpuown-max+ (present:+rtcache-entries+))
               (>= +mx-gpuown-evict-cap+ (* 2 core:+gpuown-max+)))
    (error "nx_gpuown_wb: gpuown table sizing mismatch (gva=~D disp=~D max=~D rt=~D evict=~D)"
           (length *mx-gpuown-gva*) (length *mx-gpuown-disp-slots*) core:+gpuown-max+ (present:+rtcache-entries+) +mx-gpuown-evict-cap+))
  ;; Multi-run non-contiguous GMMU PA arming, atomic rollback, and GMMU remap cleanup
  (mx-gpuown-release-all)
  (let ((orig-trap *mx-gpuown-trap-enabled*)
        (orig-cwb *mx-gpuown-cwb-enabled*)
        (orig-tr (symbol-function 'gmmu-translate))
        (orig-guard (symbol-function 'core:host-wmem-guard))
        (orig-wbn (symbol-function 'present:gfx-win-wb-count))
        (guard-fail-pa 0)
        (unmap-mid 0))
    (unwind-protect
         (progn
           (setq *mx-gpuown-trap-enabled* 1
                 *mx-gpuown-cwb-enabled* 1
                 *mx-gpuown-page-inited* 1)
           (core:gpuown-configure core:*gpuown* 16 1200 120 #x1000)
           (setf (symbol-function 'gmmu-translate)
                 (lambda (gva)
                   (let ((pg (logand gva #xFFFFFFFFFFFFF000))
                         (off (logand gva #xFFF)))
                     (cond
                       ;; 3-run non-contiguous virtual span at #x50000000 (3 x 4 KiB -> disjoint PAs)
                       ((= pg #x50000000) (+ #x210000000 off))
                       ((= pg #x50001000) (if (= unmap-mid 1) 0 (+ #x220000000 off)))
                       ((= pg #x50002000) (+ #x230000000 off))
                       ;; Pre-existing contiguous CWB span at #x51000000 -> #x240000000..#x240002000
                       ((= pg #x51000000) (+ #x240000000 off))
                       ((= pg #x51001000) (+ #x240001000 off))
                       ;; Partial-overlap multi-run at #x52000000 (run 0 overlaps #x240000000, run 1 -> #x250000000)
                       ((= pg #x52000000) (+ #x240001000 off))
                       ((= pg #x52001000) (+ #x250000000 off))
                       ;; Duplicate-PA multi-run at #x53000000 (run 0 and run 1 map to same PA #x260000000)
                       ((= pg #x53000000) (+ #x260000000 off))
                       ((= pg #x53001000) (+ #x260000000 off))
                       ;; 40-run (>32, <=128) non-contiguous span at #x60000000 (each 4 KiB page -> disjoint 64 KiB-spaced PA)
                       ((and (>= pg #x60000000) (< pg #x60028000))
                        (+ #x300000000 (* (ash (- pg #x60000000) -12) #x10000) off))
                       ;; 129-run (> +mx-gpuown-cwb-max-runs+) non-contiguous span at #x70000000
                       ((and (>= pg #x70000000) (< pg #x70081000))
                        (+ #x500000000 (* (ash (- pg #x70000000) -12) #x10000) off))
                       ;; Multi-run overlap/superset test span at #x54000000..#x54004000:
                       ;; pages 0..2 contiguous at #x280000000..#x280003000, page 3 disjoint at #x290000000
                       ((and (>= pg #x54000000) (< pg #x54003000))
                        (+ #x280000000 (- pg #x54000000) off))
                       ((= pg #x54003000) (+ #x290000000 off))
                       (t 0))))
                 (symbol-function 'core:host-wmem-guard)
                 (lambda (pa span on)
                   (declare (ignore span))
                   (if (and (= on 1) (/= guard-fail-pa 0) (= pa guard-fail-pa)) -1 0)))
           ;; (a) 3-run non-contiguous span arms all 3 runs cleanly
           (unless (= (mx-gpuown-cwb-try-arm #x50000000 #x3000) 1)
             (error "nx_gpuown_wb: multi-run 3-page arm failed"))
           (unless (and (< (core:gpuown-lookup core:*gpuown* #x210000000 #x1000) core:+gpuown-max+)
                        (< (core:gpuown-lookup core:*gpuown* #x220000000 #x1000) core:+gpuown-max+)
                        (< (core:gpuown-lookup core:*gpuown* #x230000000 #x1000) core:+gpuown-max+))
             (error "nx_gpuown_wb: multi-run PA owners missing"))
           ;; (b) GMMU remap on middle page releases middle run cleanly without breaking siblings
           (mx-gpuown-on-gmmu-change #x50001000 #x1000 0 0)
           (unless (and (= (core:gpuown-lookup core:*gpuown* #x220000000 #x1000) core:+gpuown-max+)
                        (< (core:gpuown-lookup core:*gpuown* #x210000000 #x1000) core:+gpuown-max+)
                        (< (core:gpuown-lookup core:*gpuown* #x230000000 #x1000) core:+gpuown-max+))
             (error "nx_gpuown_wb: multi-run partial GMMU remap cleanup failed"))
           ;; (c) mx-gpuown-cwb-release-range releases remaining runs
           (mx-gpuown-cwb-release-range #x50000000 #x3000)
           (unless (and (= (core:gpuown-lookup core:*gpuown* #x210000000 #x1000) core:+gpuown-max+)
                        (= (core:gpuown-lookup core:*gpuown* #x230000000 #x1000) core:+gpuown-max+))
             (error "nx_gpuown_wb: multi-run release-range left stale owners"))
           ;; (d) Unmapped middle page rejected atomically (0 runs armed)
           (setq unmap-mid 1)
           (unless (and (= (mx-gpuown-cwb-try-arm #x50000000 #x3000) 0)
                        (= (core:go-owners-active core:*gpuown*) 0))
             (error "nx_gpuown_wb: unmapped middle page was not rejected atomically"))
           (setq unmap-mid 0)
           ;; (e) Mid-way host-wmem-guard failure on run #2 rolls back run #1 atomically while preserving pre-existing CWB slot
           (unless (= (mx-gpuown-cwb-try-arm #x51000000 #x1000) 1)
             (error "nx_gpuown_wb: pre-existing CWB seed failed"))
           (setq guard-fail-pa #x220000000)
           (unless (= (mx-gpuown-cwb-try-arm #x50000000 #x3000) 0)
             (error "nx_gpuown_wb: mid-way guard failure did not return 0"))
           (setq guard-fail-pa 0)
           (unless (and (= (core:gpuown-lookup core:*gpuown* #x210000000 #x1000) core:+gpuown-max+)
                        (= (core:gpuown-lookup core:*gpuown* #x220000000 #x1000) core:+gpuown-max+)
                        (= (core:gpuown-lookup core:*gpuown* #x230000000 #x1000) core:+gpuown-max+)
                        (< (core:gpuown-lookup core:*gpuown* #x240000000 #x1000) core:+gpuown-max+))
             (error "nx_gpuown_wb: mid-way rollback leaked run #1 or clobbered pre-existing CWB slot"))
           ;; (f) Cooldown on run #2 rejects whole multi-run atomically (0 runs armed)
           (mx-gpuown-release-all)
           (core:gpuown-begin core:*gpuown* #x220000000 #x1000 1 0 1)
           (core:gpuown-touch core:*gpuown* #x220000000 #x1000 0)
           (unless (and (= (mx-gpuown-cwb-try-arm #x50000000 #x3000) 0)
                        (= (core:go-owners-active core:*gpuown*) 0))
             (error "nx_gpuown_wb: cooldown on run #2 did not reject atomically"))
           ;; (g) Mid-way guard failure when run 0 overlaps a pre-existing dirty RT owner leaves RT owner & rtc-owned intact
           (mx-gpuown-release-all)
           (let ((rc present:*rtcache*))
             (core:rtcache-reset-of rc)
             (core:rtcache-record-of rc 0 77 1 #x50000000 64 64 37 1 0 256 0 #x1000 0)
             (setf (aref (core:rtc-dirty rc) 0) 1)
             (unless (= (mx-gpuown-try-arm 0 #x50000000 #x1000) 1)
               (error "nx_gpuown_wb: (g) RT seed arm failed"))
             (setq guard-fail-pa #x220000000)
             (unless (= (mx-gpuown-cwb-try-arm #x50000000 #x3000) 0)
               (error "nx_gpuown_wb: (g) mid-way guard failure over RT did not return 0"))
             (setq guard-fail-pa 0)
             (unless (and (= (aref (core::rtc-owned rc) 0) 1)
                          (< (core:gpuown-lookup core:*gpuown* #x210000000 #x1000) core:+gpuown-max+)
                          (= (aref (core:go-resource core:*gpuown*)
                                   (core:gpuown-lookup core:*gpuown* #x210000000 #x1000)) 0))
               (error "nx_gpuown_wb: (g) mid-way guard failure displaced pre-existing RT owner"))
             (core:rtcache-reset-of rc))
           ;; (h) Partial-overlap CWB & duplicate-PA multi-run rejected cleanly without zombie CWB slots
           (mx-gpuown-release-all)
           (unless (= (mx-gpuown-cwb-try-arm #x51000000 #x2000) 1)
             (error "nx_gpuown_wb: (h) CWB seed failed"))
           (unless (and (= (mx-gpuown-cwb-try-arm #x52000000 #x2000) 0)
                        (= (core:gpuown-lookup core:*gpuown* #x250000000 #x1000) core:+gpuown-max+)
                        (< (core:gpuown-lookup core:*gpuown* #x240000000 #x2000) core:+gpuown-max+))
             (error "nx_gpuown_wb: (h) partial-overlap CWB was not rejected cleanly"))
           (unless (and (= (mx-gpuown-cwb-try-arm #x53000000 #x2000) 0)
                        (= (core:gpuown-lookup core:*gpuown* #x260000000 #x1000) core:+gpuown-max+))
             (error "nx_gpuown_wb: (h) duplicate-PA multi-run was not rejected cleanly"))
           ;; (i) core:*gpuown* full mid-way (only 1 free slot left for a 3-run span) rejected with 0 mutations
           (mx-gpuown-release-all)
           (dotimes (fi (- core:+gpuown-max+ 1))
             (core:gpuown-begin core:*gpuown* (+ #x400000000 (* fi #x2000)) #x1000 (+ fi 1) 0 (+ fi 1)))
           (unless (and (= (mx-gpuown-cwb-try-arm #x50000000 #x3000) 0)
                        (= (core:go-owners-active core:*gpuown*) (- core:+gpuown-max+ 1))
                        (= (core:gpuown-lookup core:*gpuown* #x210000000 #x1000) core:+gpuown-max+))
             (error "nx_gpuown_wb: (i) core:*gpuown* capacity shortfall was not rejected atomically"))
           ;; (j) 40-run (>32, <=128) succeeds cleanly; 129-run (> +mx-gpuown-cwb-max-runs+) & wrapping 64-bit rejected atomically
           (mx-gpuown-release-all)
           (mx-gpuown-cwb-fail-reset)
           (unless (and (= (mx-gpuown-cwb-try-arm #x60000000 #x28000) 1)
                        (= (core:go-owners-active core:*gpuown*) 40)
                        (< (core:gpuown-lookup core:*gpuown* #x300000000 #x1000) core:+gpuown-max+)
                        (< (core:gpuown-lookup core:*gpuown* (+ #x300000000 (* 39 #x10000)) #x1000) core:+gpuown-max+))
             (error "nx_gpuown_wb: (j) 40-run multi-run span failed to arm"))
           (mx-gpuown-release-all)
           (unless (and (= (mx-gpuown-cwb-try-arm #x70000000 #x81000) 0)
                        (= (core:go-owners-active core:*gpuown*) 0)
                        (= *mx-gpuown-cwb-fail-runs* 1))
             (error "nx_gpuown_wb: (j) 129-run span was not rejected atomically (fail-runs=~D)"
                    *mx-gpuown-cwb-fail-runs*))
           (unless (and (= (mx-gpuown-cwb-try-arm #xFFFFFFFFFFFFF000 #x2000) 0)
                        (= *mx-gpuown-cwb-fail-disabled* 1))
             (error "nx_gpuown_wb: (j) wrapping 64-bit (gva, span) was not rejected"))
           ;; (k) Consistent multi-run overlap/superset/multi-slot re-arm succeeds without zombie slots;
           ;;     different-GVA aliasing still rejected and counted in *mx-gpuown-cwb-fail-overlap*.
           (mx-gpuown-release-all)
           (mx-gpuown-cwb-fail-reset)
           ;; Seed middle page #x54001000 -> #x280001000, then arm superset #x54000000..#x54004000
           (unless (= (mx-gpuown-cwb-try-arm #x54001000 #x1000) 1)
             (error "nx_gpuown_wb: (k) middle CWB seed failed"))
           (unless (and (= (mx-gpuown-cwb-try-arm #x54000000 #x4000) 1)
                        (< (core:gpuown-lookup core:*gpuown* #x280000000 #x1000) core:+gpuown-max+)
                        (< (core:gpuown-lookup core:*gpuown* #x280001000 #x1000) core:+gpuown-max+)
                        (< (core:gpuown-lookup core:*gpuown* #x280002000 #x1000) core:+gpuown-max+)
                        (< (core:gpuown-lookup core:*gpuown* #x290000000 #x1000) core:+gpuown-max+))
             (error "nx_gpuown_wb: (k) superset multi-run over consistent middle CWB slot failed"))
           ;; Re-arming the same multi-run span is a 100% multi-slot coverage hit (0 new slots)
           (let ((own-before (core:go-owners-active core:*gpuown*)))
             (unless (and (= (mx-gpuown-cwb-try-arm #x54000000 #x4000) 1)
                          (= (core:go-owners-active core:*gpuown*) own-before))
               (error "nx_gpuown_wb: (k) multi-slot re-arm allocated extra owners")))
           ;; Verify per-reason counters on overlap, cooldown, guard, and cap rejections
           (mx-gpuown-release-all)
           (mx-gpuown-cwb-fail-reset)
           (mx-gpuown-cwb-try-arm #x51000000 #x2000)
           (mx-gpuown-cwb-try-arm #x52000000 #x2000) ; aliasing overlap
           (setq guard-fail-pa #x220000000)
           (mx-gpuown-cwb-try-arm #x50000000 #x3000) ; guard failure
           (setq guard-fail-pa 0)
           (core:gpuown-begin core:*gpuown* #x220000000 #x1000 1 0 1)
           (core:gpuown-touch core:*gpuown* #x220000000 #x1000 0)
           (mx-gpuown-cwb-try-arm #x50000000 #x3000) ; cooldown failure
           (mx-gpuown-release-all)
           (dotimes (fi (- core:+gpuown-max+ 1))
             (core:gpuown-begin core:*gpuown* (+ #x400000000 (* fi #x2000)) #x1000 (+ fi 1) 0 (+ fi 1)))
           (mx-gpuown-cwb-try-arm #x50000000 #x3000) ; cap failure
           (unless (and (= *mx-gpuown-cwb-fail-overlap* 1)
                        (= *mx-gpuown-cwb-fail-guard* 1)
                        (= *mx-gpuown-cwb-fail-cooldown* 1)
                        (= *mx-gpuown-cwb-fail-cap* 1))
             (error "nx_gpuown_wb: (k) fail counters mismatch ov=~D gd=~D cd=~D cap=~D"
                    *mx-gpuown-cwb-fail-overlap* *mx-gpuown-cwb-fail-guard*
                    *mx-gpuown-cwb-fail-cooldown* *mx-gpuown-cwb-fail-cap*))
           ;; (l) Zero cooldown poison on GPU-side flushes (prepare-writeback, cwb-release-range, invalidate-range)
           (mx-gpuown-release-all)
           (let ((traps0 (core:go-cpu-traps core:*gpuown*)))
             ;; Arm 3-run CWB span, flush via cwb-release-range (non-contiguous -> calls prepare-writeback)
             ;; and mx-gpuown-invalidate-range; cooldown MUST stay 0 so immediate re-arm succeeds.
             (unless (= (mx-gpuown-cwb-try-arm #x50000000 #x3000) 1)
               (error "nx_gpuown_wb: (l) initial multi-run CWB arm failed"))
             (mx-gpuown-cwb-release-range #x50000000 #x3000)
             (mx-gpuown-invalidate-range #x50000000 #x3000)
             (unless (and (= (core:gpuown-granule-cooldown-p core:*gpuown* #x210000000 #x1000) 0)
                          (= (core:gpuown-granule-cooldown-p core:*gpuown* #x220000000 #x1000) 0)
                          (= (core:gpuown-granule-cooldown-p core:*gpuown* #x230000000 #x1000) 0)
                          (= (core:go-cpu-traps core:*gpuown*) traps0)
                          (= (mx-gpuown-cwb-try-arm #x50000000 #x3000) 1))
               (error "nx_gpuown_wb: (l) GPU-side flush poisoned CWB granule cooldown"))
             ;; Real CPU fault via mx-gpuown-land MUST still enter cooldown
             (mx-gpuown-land #x210000100 0)
             (unless (= (core:gpuown-granule-cooldown-p core:*gpuown* #x210000000 #x1000) 1)
               (error "nx_gpuown_wb: (l) real CPU fault did not enter granule cooldown")))
           ;; (m) Full-RT clear CWB prune via mx-reconcile-comp-wb-for-clear (0 fence waits)
           ;;     vs scissored / masked / partial-overlap / depth-only-on-D24S8 fallback
           (mx-gpuown-release-all)
           (let ((wb-addrs (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
                 (wb-sizes (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
                 (wb-cnt 0)
                 (flush-waits 0)
                 (gfx (core:make-gfx)))
             (setf (symbol-function 'present:gfx-win-wb-count)
                   (lambda () wb-cnt)
                   (symbol-function 'present:gfx-win-wb-overlaps-p)
                   (lambda (addr span)
                     (let ((hit 0))
                       (dotimes (i wb-cnt hit)
                         (let ((wa (aref wb-addrs i)) (ws (aref wb-sizes i)))
                           (when (and (> ws 0)
                                      (if (>= addr wa) (< (- addr wa) ws) (< (- wa addr) span)))
                             (setq hit 1))))))
                   (symbol-function 'present:gfx-win-wb-prune-covered)
                   (lambda (addr size)
                     (let ((keep 0) (end (+ addr size)))
                       (dotimes (i wb-cnt)
                         (let ((wa (aref wb-addrs i)) (ws (aref wb-sizes i)))
                           (unless (and (>= wa addr) (<= (+ wa ws) end))
                             (setf (aref wb-addrs keep) wa (aref wb-sizes keep) ws)
                             (setq keep (+ keep 1)))))
                       (let ((rem (- wb-cnt keep)))
                         (setq wb-cnt keep)
                         rem))))
             ;; Configure 64x64 4-bpp tightly-packed linear color target at #x54000000 (span #x4000)
             (let ((cfmt (mx-color-texfmt #xD5))
                   (dfmt (mx-zeta-texfmt #x14)))
               (unless (and (= (isel:mxgfx-texfmt-bytes cfmt) 4)
                            (= (isel:mxgfx-texfmt-bytes dfmt) 4))
                 (error "nx_gpuown_wb: (m) unexpected texfmt bytes c=~D d=~D"
                        (isel:mxgfx-texfmt-bytes cfmt) (isel:mxgfx-texfmt-bytes dfmt)))
               (setf (core:gfx-ref gfx pass width) 64
                     (core:gfx-ref gfx pass height) 64
                     (core:gfx-ref gfx pass layers) 1
                     (core:gfx-ref gfx color-target count) 1
                     (core:gfx-ref gfx attachment 0 address) #x54000000
                     (core:gfx-ref gfx attachment 0 layout) (core:gfx-code texture-layout linear)
                     (core:gfx-ref gfx attachment 0 pitch) 256
                     (core:gfx-ref gfx attachment 0 tile-mode) 0
                     (core:gfx-ref gfx color-target 0 format) cfmt
                     (core:gfx-ref gfx depth-attachment address) 0
                     (core:gfx-ref gfx depth-target format) 0
                     (core:gfx-ref gfx depth-target stencil-format) 0
                     (core:gfx-ref gfx clear attachment) 0
                     (core:gfx-ref gfx clear aspects) 1
                     (core:gfx-ref gfx clear write-mask) #xF
                     (core:gfx-ref gfx clear stencil-mask) #xFF
                     (core:gfx-ref gfx clear x) 0
                     (core:gfx-ref gfx clear y) 0
                     (core:gfx-ref gfx clear width) 64
                     (core:gfx-ref gfx clear height) 64)
               ;; (m1) Unscissored full color clear prunes strictly-covered window + releases CWB slot with 0 fence waits
               (unless (= (mx-gpuown-cwb-try-arm #x54001000 #x2000) 1)
                 (error "nx_gpuown_wb: (m1) CWB arm failed"))
               (setf (aref wb-addrs 0) #x54001000 (aref wb-sizes 0) #x2000 wb-cnt 1 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 0) (= flush-waits 0)
                            (= (core:gpuown-lookup core:*gpuown* #x280001000 #x1000) core:+gpuown-max+))
                 (error "nx_gpuown_wb: (m1) full color clear failed prune wb=~D waits=~D" wb-cnt flush-waits))
               ;; (m2) Scissored clear (width 32 < 64) must NOT prune; falls back to flush-range
               (setf (core:gfx-ref gfx clear width) 32
                     (aref wb-addrs 0) #x54001000 (aref wb-sizes 0) #x2000 wb-cnt 1 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 1) (= flush-waits 1))
                 (error "nx_gpuown_wb: (m2) scissored clear did not fall back wb=~D waits=~D" wb-cnt flush-waits))
               ;; (m3) Masked color clear (write-mask #x7 /= #xF) must NOT prune; falls back to flush-range
               (setf (core:gfx-ref gfx clear width) 64
                     (core:gfx-ref gfx clear write-mask) #x7
                     (aref wb-addrs 0) #x54001000 (aref wb-sizes 0) #x2000 wb-cnt 1 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 1) (= flush-waits 1))
                 (error "nx_gpuown_wb: (m3) masked clear did not fall back wb=~D waits=~D" wb-cnt flush-waits))
               ;; (m4) Full color clear with partial-overlap window extending past RT end falls back to flush-range
               (setf (core:gfx-ref gfx clear write-mask) #xF
                     (aref wb-addrs 0) #x54003000 (aref wb-sizes 0) #x2000 wb-cnt 1 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 1) (= flush-waits 1))
                 (error "nx_gpuown_wb: (m4) partial-overlap window did not fall back wb=~D waits=~D" wb-cnt flush-waits))
               ;; (m5) Full depth+stencil clear on D24S8 prunes with 0 waits; depth-only clear on D24S8 falls back
               (setf (core:gfx-ref gfx color-target count) 0
                     (core:gfx-ref gfx depth-attachment address) #x54000000
                     (core:gfx-ref gfx depth-attachment layout) (core:gfx-code texture-layout linear)
                     (core:gfx-ref gfx depth-attachment pitch) 256
                     (core:gfx-ref gfx depth-attachment tile-mode) 0
                     (core:gfx-ref gfx depth-target format) dfmt
                     (core:gfx-ref gfx depth-target stencil-format) dfmt
                     (core:gfx-ref gfx clear aspects) 6
                     (core:gfx-ref gfx clear stencil-mask) #xFF
                     (aref wb-addrs 0) #x54000000 (aref wb-sizes 0) #x4000 wb-cnt 1 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 0) (= flush-waits 0))
                 (error "nx_gpuown_wb: (m5) full depth+stencil clear failed prune wb=~D waits=~D" wb-cnt flush-waits))
               (setf (core:gfx-ref gfx clear aspects) 2
                     (aref wb-addrs 0) #x54000000 (aref wb-sizes 0) #x4000 wb-cnt 1 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 1) (= flush-waits 1))
                 (error "nx_gpuown_wb: (m5) depth-only clear on D24S8 did not fall back wb=~D waits=~D" wb-cnt flush-waits))
               ;; (m6) Shared-host-page and merged CWB slot clear prune must NOT release CWB slot
               ;;      when an unpruned sibling gfx-win-wb window shares the slot's rounded host page(s).
               ;; (m6a) Shared 4 KiB page: clear covers [#x54000000, #x54000400), W1 pruned, W2 at [#x54000800, #x54000C00)
               (mx-gpuown-release-all)
               (unless (and (= (mx-gpuown-cwb-try-arm #x54000000 #x400) 1)
                            (= (mx-gpuown-cwb-try-arm #x54000800 #x400) 1))
                 (error "nx_gpuown_wb: (m6a) shared-page CWB arm failed"))
               (setf (core:gfx-ref gfx pass width) 64
                     (core:gfx-ref gfx pass height) 4
                     (core:gfx-ref gfx pass layers) 1
                     (core:gfx-ref gfx color-target count) 1
                     (core:gfx-ref gfx attachment 0 address) #x54000000
                     (core:gfx-ref gfx attachment 0 layout) (core:gfx-code texture-layout linear)
                     (core:gfx-ref gfx attachment 0 pitch) 256
                     (core:gfx-ref gfx attachment 0 tile-mode) 0
                     (core:gfx-ref gfx color-target 0 format) cfmt
                     (core:gfx-ref gfx depth-attachment address) 0
                     (core:gfx-ref gfx depth-target format) 0
                     (core:gfx-ref gfx depth-target stencil-format) 0
                     (core:gfx-ref gfx clear attachment) 0
                     (core:gfx-ref gfx clear layer) 0
                     (core:gfx-ref gfx clear aspects) 1
                     (core:gfx-ref gfx clear write-mask) #xF
                     (core:gfx-ref gfx clear x) 0
                     (core:gfx-ref gfx clear y) 0
                     (core:gfx-ref gfx clear width) 64
                     (core:gfx-ref gfx clear height) 4
                     (aref wb-addrs 0) #x54000000 (aref wb-sizes 0) #x400
                     (aref wb-addrs 1) #x54000800 (aref wb-sizes 1) #x400
                     wb-cnt 2 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 1) (= (aref wb-addrs 0) #x54000800) (= flush-waits 0)
                            (< (core:gpuown-lookup core:*gpuown* #x280000000 #x400) core:+gpuown-max+)
                            (< (core:gpuown-lookup core:*gpuown* #x280000800 #x400) core:+gpuown-max+))
                 (error "nx_gpuown_wb: (m6a) shared-page clear prune released CWB slot wb=~D waits=~D" wb-cnt flush-waits))
               ;; (m6b) Merged CWB slot [#x54000000, #x54002000): clear covers [#x54000000, #x54001000), W1 pruned, W2 remains
               (mx-gpuown-release-all)
               (unless (= (mx-gpuown-cwb-try-arm #x54000000 #x2000) 1)
                 (error "nx_gpuown_wb: (m6b) merged CWB arm failed"))
               (setf (core:gfx-ref gfx pass height) 16
                     (core:gfx-ref gfx clear height) 16
                     (aref wb-addrs 0) #x54000000 (aref wb-sizes 0) #x1000
                     (aref wb-addrs 1) #x54001000 (aref wb-sizes 1) #x1000
                     wb-cnt 2 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 1) (= (aref wb-addrs 0) #x54001000) (= flush-waits 0)
                            (< (core:gpuown-lookup core:*gpuown* #x280000000 #x1000) core:+gpuown-max+)
                            (< (core:gpuown-lookup core:*gpuown* #x280001000 #x1000) core:+gpuown-max+))
                 (error "nx_gpuown_wb: (m6b) merged CWB slot was released while sibling W2 remained wb=~D waits=~D"
                        wb-cnt flush-waits))
               ;; (m7) block-linear pitch > row-bytes must return 0 covered span and NOT prune
               (let ((bl-code (core:gfx-code texture-layout block-linear)))
                 (unless (and (= (mx-clear-covered-span 64 64 4 bl-code 512 0 #x8000) 0)
                              (= (mx-clear-covered-span 64 64 4 bl-code 0 0 #x4000) #x4000)
                              (= (mx-clear-covered-span 64 64 4 bl-code 256 0 #x4000) #x4000))
                   (error "nx_gpuown_wb: (m7) block-linear pitch guard mismatch"))
                 (setf (core:gfx-ref gfx pass width) 64
                       (core:gfx-ref gfx pass height) 64
                       (core:gfx-ref gfx attachment 0 layout) bl-code
                       (core:gfx-ref gfx attachment 0 pitch) 512
                       (core:gfx-ref gfx attachment 0 tile-mode) 0
                       (core:gfx-ref gfx clear width) 64
                       (core:gfx-ref gfx clear height) 64
                       (aref wb-addrs 0) #x54001000 (aref wb-sizes 0) #x1000
                       wb-cnt 1 flush-waits 0)
                 (mx-reconcile-comp-wb-for-clear gfx
                   :addr-sym fa :span-sym fs
                   :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
                 (unless (and (= wb-cnt 1) (= flush-waits 1))
                   (error "nx_gpuown_wb: (m7) block-linear pitch > row-bytes pruned wb=~D waits=~D" wb-cnt flush-waits)))
               ;; (m8) Negative clear x/y reduces effective cw/ch before full-rect check
               (setf (core:gfx-ref gfx attachment 0 layout) (core:gfx-code texture-layout linear)
                     (core:gfx-ref gfx attachment 0 pitch) 256
                     (core:gfx-ref gfx clear x) -8
                     (core:gfx-ref gfx clear y) 0
                     (core:gfx-ref gfx clear width) 64
                     (core:gfx-ref gfx clear height) 64
                     (aref wb-addrs 0) #x54001000 (aref wb-sizes 0) #x1000
                     wb-cnt 1 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 1) (= flush-waits 1))
                 (error "nx_gpuown_wb: (m8) negative clear x did not reduce cw wb=~D waits=~D" wb-cnt flush-waits))
               (setf (core:gfx-ref gfx clear x) 0
                     (core:gfx-ref gfx clear y) -8
                     (aref wb-addrs 0) #x54001000 (aref wb-sizes 0) #x1000
                     wb-cnt 1 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 1) (= flush-waits 1))
                 (error "nx_gpuown_wb: (m8) negative clear y did not reduce ch wb=~D waits=~D" wb-cnt flush-waits))
               (setf (core:gfx-ref gfx clear x) -8
                     (core:gfx-ref gfx clear y) -8
                     (core:gfx-ref gfx clear width) 72
                     (core:gfx-ref gfx clear height) 72
                     (aref wb-addrs 0) #x54001000 (aref wb-sizes 0) #x1000
                     wb-cnt 1 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 0) (= flush-waits 0))
                 (error "nx_gpuown_wb: (m8) negative clear x/y covering full RT failed prune wb=~D waits=~D"
                        wb-cnt flush-waits))
               ;; (m9) clear layer != 0 must NOT prune
               (setf (core:gfx-ref gfx clear x) 0
                     (core:gfx-ref gfx clear y) 0
                     (core:gfx-ref gfx clear width) 64
                     (core:gfx-ref gfx clear height) 64
                     (core:gfx-ref gfx clear layer) 1
                     (aref wb-addrs 0) #x54001000 (aref wb-sizes 0) #x1000
                     wb-cnt 1 flush-waits 0)
               (mx-reconcile-comp-wb-for-clear gfx
                 :addr-sym fa :span-sym fs
                 :flush-range-form (when (and (> fa 0) (> fs 0)) (setq flush-waits (+ flush-waits 1))))
               (unless (and (= wb-cnt 1) (= flush-waits 1))
                 (error "nx_gpuown_wb: (m9) non-zero clear layer pruned wb=~D waits=~D" wb-cnt flush-waits))
               (setf (core:gfx-ref gfx clear layer) 0)))
           ;; (n) Slice B: whole-window cooldown on multi-run CWB fault + burst-fault batch-drain guard
           ;; (n1) Multi-run CWB fault on run 0 cools ALL sibling runs of parent window via core:gpuown-touch
           ;;      and flushes parent [win-gva, win-span) once; re-arm on run 1 returns 0 during cooldown.
           (mx-gpuown-release-all)
           (core:gpuown-reset core:*gpuown*)
           (mx-gpuown-on-present)
           (unless (= (mx-gpuown-cwb-try-arm #x50000000 #x3000) 1)
             (error "nx_gpuown_wb: (n1) 3-run CWB arm failed"))
           (let ((wb0 *test-wb-calls*))
             (unless (= (mx-gpuown-land #x210000100 0) 1)
               (error "nx_gpuown_wb: (n1) mx-gpuown-land on run 0 returned 0"))
             (unless (and (= (- *test-wb-calls* wb0) 1)
                          (= *test-wb-gva* #x50000000)
                          (= *test-wb-span* #x3000)
                          (= (core:go-owners-active core:*gpuown*) 0)
                          (= (core:gpuown-granule-cooldown-p core:*gpuown* #x210000000 #x1000) 1)
                          (= (core:gpuown-granule-cooldown-p core:*gpuown* #x220000000 #x1000) 1)
                          (= (core:gpuown-granule-cooldown-p core:*gpuown* #x230000000 #x1000) 1)
                          (= (mx-gpuown-cwb-try-arm #x50001000 #x1000) 0))
               (error "nx_gpuown_wb: (n1) multi-run CWB fault did not cool all sibling runs / flush parent once (wb=~D gva=#x~X span=#x~X cool=(~D ~D ~D))"
                      (- *test-wb-calls* wb0) *test-wb-gva* *test-wb-span*
                      (core:gpuown-granule-cooldown-p core:*gpuown* #x210000000 #x1000)
                      (core:gpuown-granule-cooldown-p core:*gpuown* #x220000000 #x1000)
                      (core:gpuown-granule-cooldown-p core:*gpuown* #x230000000 #x1000))))
           ;; (n2) Burst-fault batch-drain guard: >=2 CWB faults in one frame batch-drains all remaining
           ;;      armed CWB slots in 1 flush without poisoning innocent windows' cooldowns.
           (mx-gpuown-release-all)
           (core:gpuown-reset core:*gpuown*)
           (mx-gpuown-on-present)
           (unless (and (= (mx-gpuown-cwb-try-arm #x50000000 #x3000) 1)
                        (= (mx-gpuown-cwb-try-arm #x51000000 #x2000) 1)
                        (= (mx-gpuown-cwb-try-arm #x54000000 #x4000) 1))
             (error "nx_gpuown_wb: (n2) seeding 3 CWB windows failed"))
           ;; Fault #1 on window A: drains only A; B and C remain armed
           (let ((wb1 *test-wb-calls*))
             (mx-gpuown-land #x210000100 0)
             (unless (and (= (- *test-wb-calls* wb1) 1)
                          (= *mx-gpuown-cwb-faults-this-frame* 1)
                          (< (core:gpuown-lookup core:*gpuown* #x240000000 #x1000) core:+gpuown-max+)
                          (< (core:gpuown-lookup core:*gpuown* #x280000000 #x1000) core:+gpuown-max+))
               (error "nx_gpuown_wb: (n2) fault #1 unexpectedly drained sibling windows")))
           ;; Fault #2 on window B: >=2 faults triggers batch-drain of C in 1 flush; B cooled, C not poisoned
           (let ((wb2 *test-wb-calls*)
                 (saw-batch 0)
                 (orig-br (symbol-function 'mx-before-read)))
             (unwind-protect
                  (progn
                    (setf (symbol-function 'mx-before-read)
                          (lambda (g s)
                            (when (/= *mx-gpuown-cwb-batch-drain* 0)
                              (setq saw-batch (+ saw-batch 1)))
                            (funcall orig-br g s)))
                    (mx-gpuown-land #x240000100 0))
               (setf (symbol-function 'mx-before-read) orig-br))
             (unless (and (= (- *test-wb-calls* wb2) 1)
                          (= saw-batch 1)
                          (= *mx-gpuown-cwb-faults-this-frame* 2)
                          (= *mx-gpuown-cwb-batch-drain* 0)
                          (= (core:go-owners-active core:*gpuown*) 0)
                          (= (core:gpuown-granule-cooldown-p core:*gpuown* #x240000000 #x1000) 1)
                          (= (core:gpuown-granule-cooldown-p core:*gpuown* #x280000000 #x1000) 0))
               (error "nx_gpuown_wb: (n2) burst-fault batch-drain mismatch wb=~D batch=~D own=~D coolB=~D coolC=~D"
                      (- *test-wb-calls* wb2) saw-batch (core:go-owners-active core:*gpuown*)
                      (core:gpuown-granule-cooldown-p core:*gpuown* #x240000000 #x1000)
                      (core:gpuown-granule-cooldown-p core:*gpuown* #x280000000 #x1000))))
           (mx-gpuown-on-present)
           (unless (= *mx-gpuown-cwb-faults-this-frame* 0)
             (error "nx_gpuown_wb: (n2) mx-gpuown-on-present did not reset fault counter")))
      (setf (symbol-function 'gmmu-translate) orig-tr
            (symbol-function 'core:host-wmem-guard) orig-guard
            (symbol-function 'present:gfx-win-wb-count) orig-wbn
            *mx-gpuown-trap-enabled* orig-trap
            *mx-gpuown-cwb-enabled* orig-cwb)))
  (mx-gpuown-release-all)
  ;; (k) mx-cpu-mem-will-write / mx-cpu-mem-wrote: multi-page non-contiguous GMMU walk with unmapped hole,
  ;;     *texcache* scan, multi-window compacting gfx-win-wb, saturating span, and pre-write WMEM preservation
  (let ((orig-wrote (symbol-function 'mx-wrote))
        (orig-bread (symbol-function 'mx-before-read))
        (rc present:*rtcache*)
        (tc present::*texcache*)
        (hits nil)
        (bhits nil))
    (flet ((stub-wb-reset ()
             (setq present::*stub-gfx-win-wb-count* 0)
             (dotimes (j 8)
               (setf (aref present::*stub-gfx-win-wb-addr* j) 0
                     (aref present::*stub-gfx-win-wb-size* j) 0)))
           (stub-wb-push (addr size)
             (let ((idx present::*stub-gfx-win-wb-count*))
               (setf (aref present::*stub-gfx-win-wb-addr* idx) addr
                     (aref present::*stub-gfx-win-wb-size* idx) size
                     present::*stub-gfx-win-wb-count* (+ idx 1))))
           (stub-wb-compact-overlap (gva bytes)
             ;; Mimic present:gfx-win-wb-extract-range in-place compaction leaving stale tail slots intact.
             (let ((end (+ gva bytes))
                   (n present::*stub-gfx-win-wb-count*)
                   (w 0)
                   (removed 0))
               (dotimes (r n)
                 (let* ((wa (aref present::*stub-gfx-win-wb-addr* r))
                        (ws (aref present::*stub-gfx-win-wb-size* r))
                        (we (+ wa ws)))
                   (if (and (< gva we) (< wa end))
                       (incf removed)
                       (progn
                         (when (/= w r)
                           (setf (aref present::*stub-gfx-win-wb-addr* w) wa
                                 (aref present::*stub-gfx-win-wb-size* w) ws))
                         (incf w)))))
               (setq present::*stub-gfx-win-wb-count* w)
               removed)))
      (unwind-protect
           (progn
             (gmmu-reset)
             (core:rtcache-reset-of rc)
             (present::texcache-reset)
             (stub-wb-reset)
             (stub-wb-push #x71000000 #x1000)
             (gmmu-map #x70000000 #x30000000 #x1000 0)
             ;; #x70001000 intentionally unmapped (hole)
             (gmmu-map #x70002000 #x30005000 #x1000 0)
             (gmmu-map #x70003000 #x30002000 #x1000 0)
             (gmmu-map #x71000000 #x30005000 #x3000 0)
             (gmmu-map #x72000000 #x30002000 #x1000 0)
             (gmmu-map #x72001000 #x30005000 #x1000 0)
             (gmmu-map #x73000000 #x30009000 #x1000 0)
             (setf (symbol-function 'mx-wrote)
                   (lambda (gva bytes)
                     (push (list gva bytes) hits)
                     nil))
             (setf (aref (present:rtc-image rc) 0) 1
                   (aref (present:rtc-address rc) 0) #x70000000
                   (aref (present:rtc-span-bytes rc) 0) #x4000)
             ;; CPU write [0x30001800, 0x30005800) hits RT page 2 (0x70002000 + 0x800), RT page 3 (0x70003000 + 0x1000),
             ;; and CWB window (0x71000000 + 0x800), while skipping unmapped hole at 0x70001000.
             (mx-cpu-mem-wrote #x30001800 #x4000)
             (let ((noncontig (nreverse hits)))
               (setq hits nil)
               ;; Huge saturating span must not wrap around and miss PA >= 0x30005000.
               (mx-cpu-mem-wrote #x30005000 #xFFFFFFFFFFFF0000)
               (let ((sat (nreverse hits)))
                 (format t "cpu-mem-wrote nc=(~{~{#x~X:#x~X~}~^ ~}) sat=(~{~{#x~X:#x~X~}~^ ~})~%"
                         noncontig sat)))
             ;; (k1) *texcache* scan branch: active overlapping entry hits; inactive (image=0) and disjoint entries do not
             (core:rtcache-reset-of rc)
             (stub-wb-reset)
             (present::texcache-reset)
             (setf (present::tcx-count tc) 3
                   (aref (present::tcx-image tc) 0) 1
                   (aref (present::tcx-address tc) 0) #x72000000
                   (aref (present::tcx-bytes tc) 0) #x1000
                   (aref (present::tcx-image tc) 1) 0
                   (aref (present::tcx-address tc) 1) #x72000000
                   (aref (present::tcx-bytes tc) 1) #x1000
                   (aref (present::tcx-image tc) 2) 1
                   (aref (present::tcx-address tc) 2) #x73000000
                   (aref (present::tcx-bytes tc) 2) #x1000)
             (setq hits nil)
             (mx-cpu-mem-wrote #x30002400 #x400)
             (let ((tc-hits (nreverse hits)))
               (unless (equal tc-hits '((#x72000400 #x400)))
                 (error "nx_gpuown_wb: (k1) texcache scan mismatch ~S" tc-hits))
               ;; (k2) Multi-window (wn=4) compacting gfx-win-wb: 3 overlapping + 1 disjoint; stale tail untouched
               (present::texcache-reset)
               (stub-wb-reset)
               (stub-wb-push #x71000000 #x1000)
               (stub-wb-push #x73000000 #x1000)
               (stub-wb-push #x71001000 #x1000)
               (stub-wb-push #x71002000 #x1000)
               (setq bhits nil)
               (setf (symbol-function 'mx-before-read)
                     (lambda (gva bytes)
                       (push (list gva bytes) bhits)
                       (stub-wb-compact-overlap gva bytes)
                       nil))
               (mx-cpu-mem-will-write #x30005000 #x3000)
               (let ((compact-hits (nreverse bhits))
                     (rem-count (present:gfx-win-wb-count))
                     (rem-addr0 (present:gfx-win-wb-addr 0)))
                 (unless (and (equal compact-hits '((#x71000000 #x1000) (#x71001000 #x1000) (#x71002000 #x1000)))
                              (= rem-count 1) (= rem-addr0 #x73000000))
                   (error "nx_gpuown_wb: (k2) compacting gfx-win-wb mismatch hits=~S rem=~D addr0=#x~X"
                          compact-hits rem-count rem-addr0))
                 ;; (k3) Pre-write flush vs post-write invalidation: newly written NVDEC/VIC WMEM byte (#x55)
                 ;;      must NOT be clobbered by a stale pending gfx-win-wb (#xAA)
                 (stub-wb-reset)
                 (stub-wb-push #x71000000 #x1000)
                 (setf (present::tcx-count tc) 1
                       (aref (present::tcx-image tc) 0) 1
                       (aref (present::tcx-address tc) 0) #x72001000
                       (aref (present::tcx-bytes tc) 0) #x1000)
                 (let ((wmem-byte #x11)
                       (pre-byte 0))
                   (setq hits nil)
                   (setf (symbol-function 'mx-before-read)
                         (lambda (gva bytes)
                           (when (> (stub-wb-compact-overlap gva bytes) 0)
                             (setq wmem-byte #xAA))
                           nil)
                         (symbol-function 'mx-wrote)
                         (lambda (gva bytes)
                           (when (> (stub-wb-compact-overlap gva bytes) 0)
                             (setq wmem-byte #xAA))
                           (push (list gva bytes) hits)
                           nil))
                   (mx-cpu-mem-will-write #x30005000 #x1000)
                   (setq pre-byte wmem-byte)
                   ;; Host1x (NVDEC/VIC) writes new frame byte #x55 to guest WMEM
                   (setq wmem-byte #x55)
                   (mx-cpu-mem-wrote #x30005000 #x1000)
                   (let ((post-hits (nreverse hits)))
                     (unless (and (= pre-byte #xAA) (= wmem-byte #x55)
                                  (= (present:gfx-win-wb-count) 0)
                                  (equal post-hits '((#x72001000 #x1000))))
                       (error "nx_gpuown_wb: (k3) WMEM preservation failed pre=#x~X post=#x~X wb=~D hits=~S"
                              pre-byte wmem-byte (present:gfx-win-wb-count) post-hits))
                     (format t "cpu-mem-v4 tc=(~{~{#x~X:#x~X~}~^ ~}) compact=(~D #x~X) wmem=(#x~X->#x~X wb=~D)~%"
                             tc-hits rem-count rem-addr0 pre-byte wmem-byte (present:gfx-win-wb-count)))))))
        (core:rtcache-reset-of rc)
        (present::texcache-reset)
        (stub-wb-reset)
        (setf (symbol-function 'mx-wrote) orig-wrote
              (symbol-function 'mx-before-read) orig-bread)
        (gmmu-reset))))))

(test-gpuown-wb)
