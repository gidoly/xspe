;;;; lz4.lisp - the wide space's accesses for the loader, and LZ4 blocks decoded into it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A loader reads its file into the staging area of the flat space
;;;; (lib's stage-alloc, host-file-read) and writes the program into the wide
;;;; space (src/core/mem.lisp), where A64 code runs: WR8 ... WW64 are its
;;;; little-endian accesses at an address taken to +ASPACE-BITS+ bits.
;;;;
;;;; LZ4's block format ([LZ4BLOCK], lz4_Block_format.md): a sequence is a
;;;; token, its high nibble the count of literals and its low nibble the
;;;; match length less 4 (15 in either: more bytes follow, each added, until
;;;; one below 255), the literals, then a 2-byte little-endian offset back
;;;; into what is decoded; the match is copied a byte at a time, so it may
;;;; overlap what it writes. The last sequence has literals only. An NSO's
;;;; compressed segment is one block (Switchbrew "NSO").

(in-package :sys.horizon)

(defmacro wa (a) `(ldb (byte +aspace-bits+ 0) ,a))
(defmacro wr8 (a) `(wmem-read 8 (wa ,a)))
(defmacro wr16 (a) `(wmem-read 16 (wa ,a)))
(defmacro wr32 (a) `(wmem-read 32 (wa ,a)))
(defmacro wr64 (a) `(wmem-read 64 (wa ,a)))
(defmacro ww8 (a v) `(wmem-write 8 (wa ,a) ,v))
(defmacro ww16 (a v) `(wmem-write 16 (wa ,a) ,v))
(defmacro ww32 (a v) `(wmem-write 32 (wa ,a) ,v))
(defmacro ww64 (a v) `(wmem-write 64 (wa ,a) ,v))

(defun lz4-decode (src size dst max)
  "decode the LZ4 block of SIZE bytes at SRC (flat) to DST (wide), at most MAX
   bytes -> the bytes written, or -1 when the block is corrupt"
  (declare (type u32 src size) (type u64 dst max))
  (let ((in 0) (out 0) (bad 0))
    (declare (type u64 in out) (type u8 bad))
    (loop
      (when (or (>= in size) (= bad 1)) (return))
      (let* ((token (mem-read 8 (+ src in))) (lits (ash token -4)) (b 255))
        (declare (type u64 lits) (type u8 b))
        (setq in (+ in 1))
        (when (= lits 15)
          (loop while (and (= b 255) (< in size))
                do (setq b (mem-read 8 (+ src in)) lits (+ lits b) in (+ in 1))))
        (if (or (> (+ in lits) size) (> (+ out lits) max))
            (setq bad 1)
            (progn
              (dotimes (i lits) (ww8 (+ dst out i) (mem-read 8 (+ src in i))))
              (setq in (+ in lits) out (+ out lits))
              (when (< in size)
                (if (> (+ in 2) size)
                    (setq bad 1)
                    (let ((off (logior (mem-read 8 (+ src in)) (ash (mem-read 8 (+ src in 1)) 8)))
                          (len (+ (logand token 15) 4))
                          (c 255))
                      (declare (type u64 off len) (type u8 c))
                      (setq in (+ in 2))
                      (when (= (logand token 15) 15)
                        (loop while (and (= c 255) (< in size))
                              do (setq c (mem-read 8 (+ src in)) len (+ len c) in (+ in 1))))
                      (if (or (= off 0) (> off out) (> (+ out len) max))
                          (setq bad 1)
                          (progn
                            (dotimes (i len) (ww8 (+ dst out i) (wr8 (- (+ dst out i) off))))
                            (setq out (+ out len)))))))))))
    (if (= bad 1) -1 out)))
