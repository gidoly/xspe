;;;; zstd.lisp - lib's Zstandard decoder (src/lib/zstd.lisp) on frames of zstd 1.5.7 and frames written by hand.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluated (lib_zstd) and lowered to C (lower_lib_zstd); both print the same. Each frame is unpacked and its
;;;; size and SHA-256 held to its content's: zstd 1.5.7's -1 and -19 of inputs made for the test (text, runs, a
;;;; skewed alphabet, zeros), and two frames written by hand, each one zstd 1.5.7 unpacks, for what the CLI's frames
;;;; do not use (the last block's tables repeated, RLE literals, a Huffman tree given by its weights directly, a
;;;; block that takes the tree again). What each covers:
;;;;   0: a raw block, checksum (zstd -19), 16 bytes, 3 unpacked
;;;;   1: raw literals, predefined and RLE tables (zstd -1), 25 bytes, 3510 unpacked
;;;;   2: raw literals, predefined tables, checksum (zstd -19), 29 bytes, 3510 unpacked
;;;;   3: Huffman literals in 1 stream, FSE tables (zstd -19), 1004 bytes, 5373 unpacked
;;;;   4: Huffman literals in 4 streams, no sequence (zstd -19), 3271 bytes, 6000 unpacked
;;;;   5: 4 streams, predefined tables (zstd -19), 545 bytes, 4000 unpacked
;;;;   6: an RLE block between two (zstd -19), 43 bytes, 300003 unpacked
;;;;   7: raw literals, 182 sequences (zstd -1), 1056 bytes, 2824 unpacked
;;;;   8: by hand, RLE tables then the same tables repeated, 31 bytes, 14 unpacked
;;;;   9: by hand, RLE literals, a tree of direct weights, then the tree again, 93 bytes, 129 unpacked
;;;;   zbic1: ZBIC frame (Huffman FSE weights, FSE tables, checksum), 1007 bytes, 5373 unpacked
;;;;   zbic2: by hand ZBIC frame (all three FSE sequence tables with -1 counts), 32 bytes, 8 unpacked
;;;; Then XXH64 against xxh64sum's answers ([XXHASH]), a skippable frame, and the refusals: a frame whose checksum
;;;; is not its content's, one that names a dictionary, one cut short, and ZBIC/Zstd magic and header refusals. Each line: what, then ok or WRONG.
;;;; The frames are in zstdframes.lisp; zstdfuzz.lisp has them damaged.

(in-package :lib)

(defun zv-hex-out (ea n)
  (declare (type u32 ea n))
  (dotimes (i n) (host-write-hex (mem-read 8 (+ ea i)) 2)))

(defmacro zv-check-fn (fn what vec n size sha)
  "VEC (N bytes) unpacked via FN: SIZE bytes whose SHA-256 is SHA, all its bytes taken"
  (let ((sha-bytes (zv-hex sha)))
    `(let* ((src (zv-stage ,vec)) (dst (stage-alloc #x80000)) (sum (stage-alloc 32)) (r (,fn src ,n dst #x80000)))
       (declare (type u32 src dst sum) (type (signed-byte 32) r))
       (host-write-string ,(concatenate 'string what ": "))
       (if (< r 0)
           (progn (host-write-string "refused ") (host-write-dec r) (zv-ok nil))
           (progn
             (sha256-message dst (wrap 32 r) sum)
             (host-write-udec (wrap 32 r)) (host-write-string " bytes, ") (host-write-udec *zstd-used*)
             (host-write-string " taken, SHA-256 ") (zv-hex-out sum 32)
             (zv-ok (and (= r ,size) (= *zstd-used* ,n)
                         ,@(loop for b in sha-bytes for i from 0 collect `(= (mem-read 8 (+ sum ,i)) ,b)))))))))

(defmacro zv-check (what vec n size sha)
  `(zv-check-fn zstd-frame ,what ,vec ,n ,size ,sha))

(defmacro zv-refused-fn (fn what vec code)
  "VEC refused via FN with CODE"
  `(let* ((src (zv-stage ,vec)) (dst (stage-alloc #x80000)) (r (,fn src ,(length (symbol-value vec)) dst #x80000)))
     (declare (type u32 src dst) (type (signed-byte 32) r))
     (host-write-string ,(concatenate 'string what ": "))
     (host-write-dec r)
     (zv-ok (= r ,code))))

(defmacro zv-refused (what vec code)
  `(zv-refused-fn zstd-frame ,what ,vec ,code))

(define-entry main "main" ()
  (stage-reset)
  (let ((buf (stage-alloc 128)))
    (declare (type u32 buf))
    (host-write-string "XXH64 of 0 bytes: ") (host-write-hex (xxh64 buf 0) 16)
    (zv-ok (= (xxh64 buf 0) #xEF46DB3751D8E999))
    (put-literal buf "abc")
    (host-write-string "XXH64 of abc: ") (host-write-hex (xxh64 buf 3) 16)
    (zv-ok (= (xxh64 buf 3) #x44BC2CF5AD770999))
    ;; 100 bytes: the 32-byte rounds, then 8, 4 and single bytes
    (let ((x (zv-stage *zv-x100*)))
      (declare (type u32 x))
      (host-write-string "XXH64 of 100 bytes: ") (host-write-hex (xxh64 x 100) 16)
      (zv-ok (= (xxh64 x 100) #x6525380034ABEF2A))))
    (zv-check "a raw block, checksum (zstd -19)" *zv0* 16 3 "BA7816BF8F01CFEA414140DE5DAE2223B00361A396177A9CB410FF61F20015AD")
    (zv-check "raw literals, predefined and RLE tables (zstd -1)" *zv1* 25 3510 "1FBE4155CA931EAD5260AD63A73BFFE00F7EFE4C56744B52AF86EABB4E4EF2B4")
    (zv-check "raw literals, predefined tables, checksum (zstd -19)" *zv2* 29 3510 "1FBE4155CA931EAD5260AD63A73BFFE00F7EFE4C56744B52AF86EABB4E4EF2B4")
    (zv-check "Huffman literals in 1 stream, FSE tables (zstd -19)" *zv3* 1004 5373 "80C22A070CE73BB07499BAAC09CEA1C4839D47356D6E2E9469EDE7DA0BA65706")
    (zv-check "Huffman literals in 4 streams, no sequence (zstd -19)" *zv4* 3271 6000 "DCB0E7A06DB8E97B69623AAFE7173602C4E8EF4BF625B19C86F1F72E34BEFF70")
    (zv-check "4 streams, predefined tables (zstd -19)" *zv5* 545 4000 "8506DD11DC83F6FEAB982EA122719728491C407F4C9A82877724D32497B93031")
    (zv-check "an RLE block between two (zstd -19)" *zv6* 43 300003 "1D1FF45D31A31B16026EF3E2EBF9C7CEE815F38C44DBA9F34ECE1A2146FF4EBF")
    (zv-check "raw literals, 182 sequences (zstd -1)" *zv7* 1056 2824 "A6A01DE555AE26471A1A433989F654E09557EB2C3E4B4E8B877803789215AD84")
    (zv-check "by hand: RLE tables, then the same tables repeated" *zv8* 31 14 "AFDC35C0C91F89D9B137AB216769B7D7FC1CA0A274E23C182D8FAAB25024B2D2")
    (zv-check "by hand: RLE literals, a tree of direct weights, then the tree again" *zv9* 93 129 "B24F02727BA7E758464617050B4A2B65B99A623F9F7D05737E023C4EC1C14DF0")
    (zv-check "the repeated offset less 1 (zstd -19)" *zv-rep-less* 262 365 "42F008116ABBEC440A7DF0C2C7A25B24767B3CC4CA0677F104DC0AC894A4B9C0")
    (zv-check "by hand: a match from the output's start" *zv-off-start* 21 8 "00F1A2E44FC1479A2A1C82D65C86FB5118B1C05E064DBD04248CF849398A08F6")
  (let* ((src (zv-stage *zv-skip*)) (r (zstd-frame src 12 (stage-alloc 64) 64)))
    (declare (type u32 src) (type (signed-byte 32) r))
    (host-write-string "a skippable frame: ") (host-write-dec r) (host-write-string " bytes, ")
    (host-write-udec *zstd-used*) (host-write-string " taken")
    (zv-ok (and (= r 0) (= *zstd-used* 12))))
  (zv-check-fn zbic-frame "ZBIC Huffman literals in 1 stream, FSE tables, checksum" *zv-zbic1* 1007 5373 "80C22A070CE73BB07499BAAC09CEA1C4839D47356D6E2E9469EDE7DA0BA65706")
  (zv-check-fn zbic-frame "ZBIC FSE sequence tables with -1 counts" *zv-zbic2* 32 8 "3D425D6AD0489BBDD31171AAC99096520BC5AF415A493EF6C8274953F3144BD1")
  (zv-refused "by hand: a table whose accuracy log is 20" *zv-big-log* zstd-e-format)
  (zv-refused "by hand: a match one byte before the output's start" *zv-off-before* zstd-e-format)
  (zv-refused "a checksum that is not the content's" *zv-badcheck* zstd-e-check)
  (zv-refused "a dictionary" *zv-dict* zstd-e-dict)
  (zv-refused "a frame cut short" *zv-cut* zstd-e-format)
  (zv-refused "a ZBIC magic given to zstd-frame" *zv-zbic2* zstd-e-format)
  (zv-refused-fn zbic-frame "a Zstd magic given to zbic-frame" *zv0* zstd-e-format)
  (zv-refused-fn zbic-frame "a ZBIC checksum that is not the content's" *zv-zbic-badcheck* zstd-e-check)
  (zv-refused-fn zbic-frame "a ZBIC FSE header with wrong remaining" *zv-zbic-badhdr* zstd-e-format)
  (zv-refused "a compressed block missing Sequences_Section" *zv-trunc-seq* zstd-e-format)
  (zv-refused "an RLE literals block missing its byte" *zv-trunc-rle* zstd-e-format)
  (if (= *zv-fails* 0)
      (host-write-string "all ok")
      (progn (host-write-udec *zv-fails*) (host-write-string " WRONG")))
  (host-newline))
