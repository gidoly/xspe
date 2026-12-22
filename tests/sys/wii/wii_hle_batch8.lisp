;;;; wii_hle_batch8.lisp - Wii HLE batch 8: partition header, part-read bounds, and DOL/FST overflow guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(defun put-be32 (vec off v)
  (setf (aref vec off) (ldb (byte 8 24) v)
        (aref vec (+ off 1)) (ldb (byte 8 16) v)
        (aref vec (+ off 2)) (ldb (byte 8 8) v)
        (aref vec (+ off 3)) (ldb (byte 8 0) v)))

(defun make-batch8-disc ()
  ;; 512 KiB synthetic Wii disc image (unencrypted, no-crypt flag at #x61):
  ;;   #x50000: valid DATA partition (tmd_size=#x100, tmd_rel=#x300, data_rel=#x1000, data_size=#x10000 = 2 clusters)
  ;;   #x64000: corrupt partition with data_size = #x4000 (< +wii-cluster-raw+)
  ;;   #x68000: corrupt partition with data_rel = #x200 (< #x2C0 header)
  ;;   #x6C000: corrupt partition with tmd_rel = #x280 (< #x2C0 header)
  (let ((iso (make-array #x80000 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-be32 iso #x18 #x5D1C9EA3)
    (setf (aref iso #x61) 1)
    ;; Partition table at #x40000: 1 DATA partition at #x50000
    (put-be32 iso #x40000 1)
    (put-be32 iso #x40004 (ash #x40020 -2))
    (put-be32 iso #x40020 (ash #x50000 -2))
    (put-be32 iso #x40024 0)
    ;; Valid DATA partition header at #x50000
    (put-be32 iso (+ #x50000 #x2A4) #x100)
    (put-be32 iso (+ #x50000 #x2A8) (ash #x300 -2))
    (put-be32 iso (+ #x50000 #x2B8) (ash #x1000 -2))
    (put-be32 iso (+ #x50000 #x2BC) (ash #x10000 -2))
    ;; Cluster 0 data at #x51400, Cluster 1 data at #x59400
    ;; boot.bin at logical 0: dol_off=#x500, fst_off=#x600, fst_size=#x40000001 (<< 2 wraps u32 to 4!)
    (put-be32 iso (+ #x51400 #x420) (ash #x500 -2))
    (put-be32 iso (+ #x51400 #x424) (ash #x600 -2))
    (put-be32 iso (+ #x51400 #x428) #x40000001)
    (put-be32 iso (+ #x51400 #x42C) #x40000001)
    ;; Minimal valid DOL header at logical #x500 (empty sections, entry #x80003100)
    (put-be32 iso (+ #x51400 #x5E0) #x80003100)
    ;; Markers across cluster 0 -> cluster 1 boundary
    (put-be32 iso (+ #x51400 #x7BFC) #x55667788)
    (put-be32 iso (+ #x59400 #x0000) #x99AABBCC)
    ;; Corrupt partition: data_size < +wii-cluster-raw+
    (put-be32 iso (+ #x64000 #x2B8) (ash #x1000 -2))
    (put-be32 iso (+ #x64000 #x2BC) (ash #x4000 -2))
    ;; Corrupt partition: data_rel < #x2C0
    (put-be32 iso (+ #x68000 #x2B8) (ash #x200 -2))
    (put-be32 iso (+ #x68000 #x2BC) (ash #x10000 -2))
    ;; Corrupt partition: tmd_rel < #x2C0 with tmd_size > 0
    (put-be32 iso (+ #x6C000 #x2A4) #x100)
    (put-be32 iso (+ #x6C000 #x2A8) (ash #x280 -2))
    (put-be32 iso (+ #x6C000 #x2B8) (ash #x1000 -2))
    (put-be32 iso (+ #x6C000 #x2BC) (ash #x10000 -2))
    iso))

(gc-reset)
(let ((name "batch8.iso")
      (buf (stage-alloc 64))
      (h -1))
  (ref-host-file-put name (make-batch8-disc))
  (dotimes (i (length name))
    (mem-write 8 (+ buf i) (char-code (char name i))))
  (setq h (host-file-open buf (length name)))
  (di-mount-handle h #x80000)

  ;; 1. wii-open-partition header/size guards
  (format t "open-part: small ~D data-ovl ~D tmd-ovl ~D ok ~D~%"
          (wii-open-partition #x64000)
          (wii-open-partition #x68000)
          (wii-open-partition #x6C000)
          (wii-open-partition #x50000))

  ;; 2. wii-part-read / wii-part-dma-read u64 wraparound & partial-clobber bounds
  (let ((dst (stage-alloc 32))
        (ram #x10002000))
    (mem-write 32 dst #xCAFEBABE)
    (gc-write32 ram #xCAFEBABE)
    (let ((r-wrap (wii-part-read #xFFFFFFFFFFFFFFF0 dst 32))
          (r-oob (wii-part-read #x7BF0 dst #x8000))
          (d-wrap (wii-part-dma-read #xFFFFFFFFFFFFFFF0 ram 32))
          (d-oob (wii-part-dma-read #x7BF0 ram #x8000))
          (r-eof0 (wii-part-read #xF800 dst 0))
          (r-past0 (wii-part-read #xF801 dst 0))
          (dst-keep (= (mem-read 32 dst) #xCAFEBABE))
          (ram-keep (= (gc-read32 ram) #xCAFEBABE))
          (r-ok (wii-part-read #x7BFC dst 8)))
      (format t "part-bounds: wrap ~D/~D oob ~D/~D eof0 ~D past0 ~D keep ~A/~A ok ~D m0 ~8,'0X m1 ~8,'0X~%"
              r-wrap d-wrap r-oob d-oob r-eof0 r-past0 dst-keep ram-keep r-ok
              (mem-read 32 dst) (mem-read 32 (+ dst 4)))))

  ;; 3. dol-ram-ok / dol-section-ok u32 wraparound guards
  (format t "dol-bounds: ram-wrap ~A ram-mem1-wrap ~A ram-mem2 ~A sec-wrap ~A sec-ok ~A~%"
          (dol-ram-ok #x10000000 #xF0001000)
          (dol-ram-ok #x01000000 #xFF001000)
          (dol-ram-ok #x10000000 #x00001000)
          (dol-section-ok #xFFFFFFF0 #x00003000 #x20 #x1000)
          (dol-section-ok #x100 #x00003000 #x200 #x1000))

  ;; 4. wii-disc-load-handle shifted u32 fst_size overflow guard
  (setq h (host-file-open buf (length name)))
  (let ((rc (wii-disc-load-handle h #x80000)))
    (format t "fst-overflow: rejected ~A~%" (= rc fmt-e-format))))

(format t "hle-batch8: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
