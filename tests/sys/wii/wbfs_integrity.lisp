;;;; wbfs_integrity.lisp - WBFS container integrity validation tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that valid trimmed/scrubbed WBFS images pass with 0 integrity errors
;;;; while corrupt magic, bad sector shifts, empty disc slot table, missing Wii
;;;; disc magic (5D1C9EA3h), truncated images, out-of-range WLBA entries, and
;;;; scrubbed partition tables / DATA partition headers / first clusters are
;;;; cleanly detected and reported.

(in-package :sys.gc)

(defun put-be16 (vec off v)
  (setf (aref vec off) (ldb (byte 8 8) v)
        (aref vec (+ off 1)) (ldb (byte 8 0) v)))

(defun put-be32 (vec off v)
  (setf (aref vec off) (ldb (byte 8 24) v)
        (aref vec (+ off 1)) (ldb (byte 8 16) v)
        (aref vec (+ off 2)) (ldb (byte 8 8) v)
        (aref vec (+ off 3)) (ldb (byte 8 0) v)))

(defun copy-bytes (vec &optional (new-len (length vec)))
  (let ((out (make-array new-len :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i (min new-len (length vec)))
      (setf (aref out i) (aref vec i)))
    out))

(defun make-minimal-wbfs ()
  "build a valid 320 KiB (#x50000) synthetic WBFS container with sparse unused blocks 1..3"
  (let ((wbfs (make-array #x50000 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; WBFS header: magic "WBFS", n_hd_sec=640, hd_sec_sz_s=9 (512B), wbfs_sec_sz_s=16 (64 KiB)
    (put-be32 wbfs #x0000 +wbfs-magic+)
    (put-be32 wbfs #x0004 (ash #x50000 -9))
    (setf (aref wbfs #x0008) 9
          (aref wbfs #x0009) 16
          (aref wbfs #x000C) 1)                        ; disc_table[0] = 1
    ;; Disc info block at 0200h: Wii disc header copy + WLBA table at 0300h
    (put-be32 wbfs #x0200 #x524D4745)
    (put-be32 wbfs #x0218 +wii-magic+)
    ;; WLBA: 0->2 (disc hdr), 1..3->0 (scrubbed padding), 4->1 (part tbl), 5->4 (part hdr/TMD/c0), 6->3 (c1)
    (put-be16 wbfs (+ #x300 (* 0 2)) 2)
    (put-be16 wbfs (+ #x300 (* 4 2)) 1)
    (put-be16 wbfs (+ #x300 (* 5 2)) 4)
    (put-be16 wbfs (+ #x300 (* 6 2)) 3)
    ;; Physical block 2 (logical 00000h): Wii disc header
    (put-be32 wbfs #x20000 #x524D4745)
    (put-be32 wbfs #x20018 +wii-magic+)
    ;; Physical block 1 (logical 40000h): partition table with 1 DATA partition at 50000h
    (put-be32 wbfs #x10000 1)
    (put-be32 wbfs #x10004 (ash #x40020 -2))
    (put-be32 wbfs #x10020 (ash #x50000 -2))
    (put-be32 wbfs #x10024 0)
    ;; Physical block 4 (logical 50000h): DATA partition header, TMD at +2C0h (200h), data at +8000h (10000h)
    (put-be32 wbfs #x402A4 #x200)
    (put-be32 wbfs #x402A8 (ash #x2C0 -2))
    (put-be32 wbfs #x402B8 (ash #x8000 -2))
    (put-be32 wbfs #x402BC (ash #x10000 -2))
    wbfs))

(defun check-wbfs (name bytes)
  (ref-host-file-put name bytes)
  (let ((buf (stage-alloc 128)))
    (dotimes (i (length name))
      (mem-write 8 (+ buf i) (char-code (char name i))))
    (let* ((h (host-file-open buf (length name)))
           (hu (wrap 32 h))
           (sz (host-file-size hu))
           (flags (wbfs-check-integrity hu (the u64 sz)))
           (oob *wbfs-oob-blocks*))
      (host-file-close hu)
      (format t "~A: flags ~4,'0X oob ~D~%" name flags oob))))

(gc-reset)
(let ((base (make-minimal-wbfs)))
  ;; 1. Valid minimal WBFS with scrubbed unused padding blocks 1..3
  (check-wbfs "valid" base)

  ;; 2. Bad WBFS magic
  (let ((b (copy-bytes base)))
    (setf (aref b 0) #x58)
    (check-wbfs "bad-magic" b))

  ;; 3. Bad hd_sector_size_shift (< 9)
  (let ((b (copy-bytes base)))
    (setf (aref b 8) 8)
    (check-wbfs "bad-hd-shift" b))

  ;; 4. Bad wbfs_sector_size_shift (< 16)
  (let ((b (copy-bytes base)))
    (setf (aref b 9) 15)
    (check-wbfs "bad-wbfs-shift-lo" b))

  ;; 5. Bad wbfs_sector_size_shift (> 27)
  (let ((b (copy-bytes base)))
    (setf (aref b 9) 28)
    (check-wbfs "bad-wbfs-shift-hi" b))

  ;; 6. Empty disc slot table
  (let ((b (copy-bytes base)))
    (setf (aref b #x000C) 0)
    (check-wbfs "no-slot" b))

  ;; 7. Missing Wii disc magic 5D1C9EA3h
  (let ((b (copy-bytes base)))
    (put-be32 b #x0218 0)
    (check-wbfs "bad-wii-magic" b))

  ;; 8. Truncated WBFS image (file 256 KiB < header 320 KiB; WLBA 5->4 past EOF)
  (check-wbfs "truncated" (copy-bytes base #x40000))

  ;; 9. Out-of-range WLBA entries (2 entries pointing past 5 physical blocks)
  (let ((b (copy-bytes base)))
    (put-be16 b (+ #x300 (* 7 2)) 5)
    (put-be16 b (+ #x300 (* 8 2)) 99)
    (check-wbfs "wlba-oob" b))

  ;; 10. Scrubbed partition table (logical block 4 at 40000h unmapped)
  (let ((b (copy-bytes base)))
    (put-be16 b (+ #x300 (* 4 2)) 0)
    (check-wbfs "scrubbed-part-table" b))

  ;; 11. Scrubbed DATA partition header (logical block 5 at 50000h unmapped)
  (let ((b (copy-bytes base)))
    (put-be16 b (+ #x300 (* 5 2)) 0)
    (check-wbfs "scrubbed-part-header" b))

  ;; 12. Scrubbed DATA partition first cluster (header/TMD mapped in blk 5, cluster 0 in unmapped blk 6)
  (let ((b (copy-bytes base)))
    (put-be32 b #x402B8 (ash #x10000 -2))
    (put-be32 b #x402BC (ash #x8000 -2))
    (put-be16 b (+ #x300 (* 6 2)) 0)
    (put-be16 b (+ #x300 (* 7 2)) 1)
    (check-wbfs "scrubbed-first-cluster" b)))
