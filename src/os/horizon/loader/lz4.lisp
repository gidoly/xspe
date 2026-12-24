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
;;;; into what is decoded; the match may overlap what it writes. The last
;;;; sequence has literals only.
;;;;
;;;; One text for every host (core/step.lisp), in two loops. LZ4-SPANS runs where the block and the room are each one piece
;;;; of the host's memory (core/span.lisp), while a sequence without length bytes can neither read past the input nor write
;;;; past the room, whatever it says: one question for many of them, then copies of a fixed size that may write too much,
;;;; which the next sequences write over (lib/match.lisp). What does not fit into that, a damaged sequence too, is left as
;;;; it stands to the second loop, which asks before each step and copies exactly.

(in-package :os.horizon)

(defmacro wa (a) `(ldb (byte +aspace-bits+ 0) ,a))
(defmacro wr8 (a) `(wmem-read 8 (wa ,a)))
(defmacro wr16 (a) `(wmem-read 16 (wa ,a)))
(defmacro wr32 (a) `(wmem-read 32 (wa ,a)))
(defmacro wr64 (a) `(wmem-read 64 (wa ,a)))
(defmacro ww8 (a v) `(wmem-write 8 (wa ,a) ,v))
(defmacro ww16 (a v) `(wmem-write 16 (wa ,a) ,v))
(defmacro ww32 (a v) `(wmem-write 32 (wa ,a) ,v))
(defmacro ww64 (a v) `(wmem-write 64 (wa ,a) ,v))

(define-kernel lz4-spans (src size dst max)
  "the LZ4 block of SIZE bytes at SRC to DST, at most MAX bytes, both the host's addresses, 64 bytes or more: as far as no
   sequence comes near an end or is damaged -> where the next one begins, bytes read * 2^32 + bytes written"
  (declare (type u64 src size dst max))
  (let ((s src) (s-safe (wrap 64 (- (+ src size) 56))) (d dst) (d-safe (wrap 64 (- (+ dst max) 48))))
    (declare (type u64 s s-safe d d-safe))
    (loop while (and (<= s s-safe) (<= d d-safe)) do
      ;; so many sequences without length bytes need not ask for the ends: one reads 17 bytes at most and writes 32
      (let ((free (wrap 64 (+ 1 (min (ash (wrap 64 (- s-safe s)) -5) (ash (wrap 64 (- d-safe d)) -5))))))
        (declare (type u64 free))
        ;; the common ones: no length bytes and a match 8 bytes back or more. Any other leaves this loop, as it stands, so
        ;; that a compiler lays these out in one line, with no jump taken but the loop's
        (loop while (> free 0) do
          (let* ((token (span-read 8 s)) (lits (ash token -4)) (len (logand token 15)) (o (wrap 64 (+ d lits)))
                 (off (span-read 16 (wrap 64 (+ s lits 1)))) (from (wrap 64 (- o off))))
            (declare (type u64 token lits len o off from))
            (when (or (= lits 15) (= len 15) (< off 8) (> off (wrap 64 (- o dst)))) (return))
            (span-write 128 d (span-read 128 (wrap 64 (+ s 1))))
            (span-write 64 o (span-read 64 from)) ; as COPY-MATCH-WIDE does, 18 bytes
            (span-write 64 (wrap 64 (+ o 8)) (span-read 64 (wrap 64 (+ from 8))))
            (span-write 16 (wrap 64 (+ o 16)) (span-read 16 (wrap 64 (+ from 16))))
            (setq s (wrap 64 (+ s lits 3)) d (wrap 64 (+ o len 4)) free (wrap 64 (- free 1)))))
        ;; the other one. What it writes past D-SAFE stays within 48 bytes: after fewer than 15 literals its match is one of 18
        ;; bytes at most from fewer than 8 back, 32 bytes written, or a longer one, whose end is asked for
        (when (> free 0)
          (let* ((token (span-read 8 s)) (lits (ash token -4)) (len (+ (logand token 15) 4)) (p (wrap 64 (+ s 1)))
                 (o d) (off 0))
            (declare (type u64 token lits len p o off))
            (macrolet ((more (n)            ; the bytes that follow a length of 15
                         `(let ((b 255))
                            (declare (type u64 b))
                            (loop while (and (= b 255) (<= p s-safe)) do
                              (setq b (span-read 8 p) ,n (wrap 64 (+ ,n b)) p (wrap 64 (+ p 1))))
                            (when (= b 255) (return)))))
              (if (< lits 15)
                  (span-write 128 o (span-read 128 p))
                  (progn
                    (more lits)
                    (when (or (> (wrap 64 (+ p lits)) s-safe) (> (wrap 64 (+ o lits)) d-safe)) (return))
                    (copy-strides o p 0 lits)))
              (setq p (wrap 64 (+ p lits)) o (wrap 64 (+ o lits)) off (span-read 16 p) p (wrap 64 (+ p 2)))
              (when (>= (wrap 64 (- off 1)) (wrap 64 (- o dst))) (return)) ; 0, or before the output
              (when (= len 19)
                (more len)
                (when (> (wrap 64 (+ o len)) d-safe) (return)))
              (copy-match-wide o off len bytes-pick)
              (setq s p d (wrap 64 (+ o len))))))))
    (logior (ash (wrap 32 (- s src)) 32) (wrap 32 (- d dst)))))

(defmacro define-lz4-decoder (name doc bits span rd8 rd64 wr8 wr64)
  "the decoder NAME into a space of BITS-bit addresses, whose span is SPAN's and accesses are RD8 ... WR64 (little-endian)"
  (labels ((s+ (x y) `(wrap 32 (+ ,x ,y)))
           (d+ (x y) `(wrap ,bits (+ ,x ,y)))
           (d- (x y) `(wrap ,bits (- ,x ,y))))
    `(defun ,name (src size dst max)
       ,doc
       (declare (type u32 src size) (type (unsigned-byte ,bits) dst max))
       (let ((s src) (end ,(s+ 'src 'size)) (d dst) (room-end ,(d+ 'dst 'max)) (bad 0))
         (declare (type u32 s end) (type (unsigned-byte ,bits) d room-end) (type u8 bad))
         (when (and (>= size 64) (>= max 64))
           (let* ((room (min max #xFFFFFFFF)) (from (host-mem-span src size)) (to (,span dst room)))
             (declare (type u32 room) (type u64 from to))
             (when (and (/= from 0) (/= to 0))
               (let ((done (lz4-spans from size to room)))
                 (declare (type u64 done))
                 (setq s ,(s+ 'src '(ash done -32)) d ,(d+ 'dst '(ldb (byte 32 0) done)))))))
         ;; exactly, a sequence that is damaged or near an end
         (macrolet ((more (len)            ; the bytes that follow a length of 15
                      `(let ((b 255))
                         (declare (type u32 b))
                         (loop while (and (= b 255) (/= s end)) do
                           (setq b (mem-read 8 s) ,len (wrap 32 (+ ,len b)) s (wrap 32 (+ s 1))))
                         (when (= b 255) (setq bad 1)))))
           (loop while (and (/= s end) (= bad 0)) do
             (let* ((token (mem-read 8 s)) (lits (ash token -4)) (len (logand token 15)) (i 0))
               (declare (type u32 token lits len i))
               (setq s ,(s+ 's 1))
               (when (= lits 15) (more lits))
               (if (or (= bad 1) (> lits (wrap 32 (- end s))) (> lits ,(d- 'room-end 'd)))
                   (setq bad 1)
                   (progn
                     (loop while (<= ,(s+ 'i 32) lits) do
                       (let ((from ,(s+ 's 'i)) (to ,(d+ 'd 'i)))
                         (declare (type u32 from) (type (unsigned-byte ,bits) to))
                         ,@(loop for k below 32 by 8 collect `(,wr64 ,(d+ 'to k) (lz4-src64 ,(s+ 'from k)))))
                       (setq i ,(s+ 'i 32)))
                     (loop while (< i lits) do
                       (,wr8 ,(d+ 'd 'i) (mem-read 8 ,(s+ 's 'i)))
                       (setq i ,(s+ 'i 1)))
                     (setq s ,(s+ 's 'lits) d ,(d+ 'd 'lits))
                     (when (/= s end)
                       (if (= ,(s+ 's 1) end)
                           (setq bad 1)
                           (let ((off (lz4-src16 s)))
                             (declare (type u32 off))
                             (setq s ,(s+ 's 2))
                             (when (= len 15) (more len))
                             (setq len ,(s+ 'len 4) i 0)
                             (if (or (= bad 1) (= off 0) (> off ,(d- 'd 'dst)) (> len ,(d- 'room-end 'd)))
                                 (setq bad 1)
                                 ;; bytes until 8 at once, or a whole number of the match's patterns, lie behind
                                 (let ((far (if (< off 8) (aref *match-whole* off) off)))
                                   (declare (type u32 far))
                                   (loop while (< i len) do
                                     (let ((to ,(d+ 'd 'i)))
                                       (declare (type (unsigned-byte ,bits) to))
                                       (if (and (<= far ,(s+ 'i 'off)) (<= ,(s+ 'i 8) len))
                                           (progn (,wr64 to (,rd64 ,(d- 'to 'far))) (setq i ,(s+ 'i 8)))
                                           (progn (,wr8 to (,rd8 ,(d- 'to 'off))) (setq i ,(s+ 'i 1))))))
                                   (setq d ,(d+ 'd 'len))))))))))))
         (if (= bad 1) -1 ,(d- 'd 'dst))))))

(defmacro lz4-src16 (a) `(mem-read 16 ,a :le))
(defmacro lz4-src64 (a) `(mem-read 64 ,a :le))
(define-lz4-decoder lz4-decode
  "decode the LZ4 block of SIZE bytes at SRC (flat) to DST (wide), at most MAX
   bytes -> the bytes written, or -1 when the block is corrupt"
  64 host-wmem-span wr8 wr64 ww8 ww64)

(defmacro lz4-flat-w8 (a v) `(mem-write 8 ,a ,v))
(defmacro lz4-flat-r8 (a) `(mem-read 8 ,a))
(defmacro lz4-flat-w64 (a v) `(mem-write 64 ,a ,v :le))
(define-lz4-decoder lz4-decode-flat
  "decode the LZ4 block of SIZE bytes at SRC (flat) to DST (flat), at most MAX
   bytes -> the bytes written, or -1 when the block is corrupt"
  32 host-mem-span lz4-flat-r8 lz4-src64 lz4-flat-w8 lz4-flat-w64)
