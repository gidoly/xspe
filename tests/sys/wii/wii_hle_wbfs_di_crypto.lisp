;;;; wii_hle_wbfs_di_crypto.lisp - Wii HLE batch 2 Slice 2: multi-partition table, unaligned cluster read, and DI error/cover edge cases.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(defun put-be32 (vec off v)
  (setf (aref vec off) (ldb (byte 8 24) v)
        (aref vec (+ off 1)) (ldb (byte 8 16) v)
        (aref vec (+ off 2)) (ldb (byte 8 8) v)
        (aref vec (+ off 3)) (ldb (byte 8 0) v)))

(defun make-multipart-disc ()
  ;; 512 KiB synthetic Wii disc image with 3 partitions:
  ;;   group 0: UPDATE (type 1) at #x48000, GAME (type 0) at #x50000
  ;;   group 1: CHANNEL (type 2) at #x70000
  (let ((iso (make-array #x80000 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; Wii disc header magic at 18h, no-crypt flag at 61h
    (put-be32 iso #x18 #x5D1C9EA3)
    (setf (aref iso #x61) 1)
    ;; Partition table at #x40000
    (put-be32 iso #x40000 2)               ; group 0 count = 2
    (put-be32 iso #x40004 (ash #x40020 -2))
    (put-be32 iso #x40008 1)               ; group 1 count = 1
    (put-be32 iso #x4000C (ash #x40040 -2))
    ;; Group 0 entries at #x40020
    (put-be32 iso #x40020 (ash #x48000 -2))
    (put-be32 iso #x40024 1)               ; UPDATE
    (put-be32 iso #x40028 (ash #x50000 -2))
    (put-be32 iso #x4002C 0)               ; GAME / DATA
    ;; Group 1 entry at #x40040
    (put-be32 iso #x40040 (ash #x70000 -2))
    (put-be32 iso #x40044 2)               ; CHANNEL
    ;; Minimal GAME partition header at #x50000:
    ;;   tmd_size = 0x100, tmd_rel = 0x300, data_rel = 0x1000, data_size = 0x10000 (2 raw clusters)
    (put-be32 iso (+ #x50000 #x2A4) #x100)
    (put-be32 iso (+ #x50000 #x2A8) (ash #x300 -2))
    (put-be32 iso (+ #x50000 #x2B8) (ash #x1000 -2))
    (put-be32 iso (+ #x50000 #x2BC) (ash #x10000 -2))
    ;; Cluster 0 data starts at #x51400; write marker at end of cluster 0 (#x7BF0 -> +0x7BF0)
    ;; Cluster 1 data starts at #x59400; write marker at start of cluster 1 (#x7C00 -> +0x0)
    (put-be32 iso (+ #x51400 #x7BF0) #x11223344)
    (put-be32 iso (+ #x51400 #x7BFC) #x55667788)
    (put-be32 iso (+ #x59400 #x0000) #x99AABBCC)
    (put-be32 iso (+ #x59400 #x0004) #xDDEEFF00)
    iso))

(gc-reset)
(let ((name "multi-part.iso")
      (buf (stage-alloc 64)))
  (ref-host-file-put name (make-multipart-disc))
  (dotimes (i (length name))
    (mem-write 8 (+ buf i) (char-code (char name i))))
  (let ((h (host-file-open buf (length name))))
    (di-mount-handle h #x80000)))

;; 1. Multi-partition lookup (GAME=0, UPDATE=1, CHANNEL=2, absent=3)
(let ((p-game (wii-find-partition-by-type 0))
      (p-upd (wii-find-partition-by-type 1))
      (p-chan (wii-find-partition-by-type 2))
      (p-none (wii-find-partition-by-type 3))
      (p-data (wii-find-data-partition)))
  (format t "parts: game ~X upd ~X chan ~X none ~X data ~X~%"
          p-game p-upd p-chan p-none p-data))

;; 2. Open GAME partition, test NULL dst guard, cross-cluster unaligned DMA read, and OOB cluster
(let* ((op (wii-open-partition #x50000))
       (r-null (wii-part-read 0 0 4))
       (r-dma (wii-part-dma-read #x7BF0 #x10002000 #x18))
       (r-oob (wii-fetch-cluster 99)))
  (format t "part-io: open ~D null ~D dma ~D oob ~D d0 ~8,'0X d3 ~8,'0X d4 ~8,'0X d5 ~8,'0X~%"
          op r-null r-dma r-oob
          (gc-read32 #x10002000) (gc-read32 #x1000200C)
          (gc-read32 #x10002010) (gc-read32 #x10002014)))

;; 3. DI cover-state & error-code edge cases (invalid cmd E0/E2, out-of-range seek)
(let ((cvr-mounted (logand (di-read32 #x04) 1)))
  ;; Invalid command #xFF000000 -> latches #x052000
  (di-write32 #x08 #xFF000000)
  (di-write32 #x0C 0)
  (di-write32 #x10 0)
  (di-write32 #x1C 1)
  ;; REQUEST_ERROR (#xE0)
  (di-write32 #x08 #xE0000000)
  (di-write32 #x1C 1)
  (let ((err-inv (di-read32 #x20)))
    ;; Clear error (#xE2)
    (di-write32 #x08 #xE2000000)
    (di-write32 #x1C 1)
    (let ((err-clr (di-read32 #x20)))
      ;; Out-of-range SEEK (#xAB)
      (di-write32 #x08 #xAB000000)
      (di-write32 #x0C (ash #x90000 -2))
      (di-write32 #x1C 1)
      (di-write32 #x08 #xE0000000)
      (di-write32 #x1C 1)
      (let ((err-oor (di-read32 #x20)))
        ;; Unmount and verify cover bit stays 1 even if guest writes 0 to DICVR
        (di-unmount)
        (di-write32 #x04 0)
        (let ((cvr-open (logand (di-read32 #x04) 1)))
          (format t "di-err: cvr ~D/~D inv ~6,'0X clr ~6,'0X oor ~6,'0X~%"
                  cvr-mounted cvr-open err-inv err-clr err-oor))))))

(format t "hle-batch2-s2: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
