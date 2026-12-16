;;;; se_sha512.lisp - Tegra SE SHA-384 and SHA-512 tests (FIPS 180-4 vectors, multi-block, streaming).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.soc.tegra)

(defparameter *se512-fails* 0)

(defun se512-check (label got want)
  (let ((ok (equal got want)))
    (format t "~:[FAIL~;ok~] ~A~:[ (got ~S, want ~S)~;~2*~]~%" ok label ok got want)
    (unless ok (incf *se512-fails*))))

(defconstant +all+ #xFFFFFFFF)

(defun se512-put (pa bytes)
  (loop for b in bytes for i from 0 do (dev-dma-write8 (+ pa i) b)))

(defun se512-ll (pa addr size)
  (dev-dma-write32 pa 0)
  (dev-dma-write32 (+ pa 4) addr)
  (dev-dma-write32 (+ pa 8) size))

(defun se512-run (s mode bytes total-bytes left-bytes init)
  (let ((n (length bytes)))
    (when (> n 0) (se512-put #x80030000 bytes))
    (se512-ll #x80032000 (if (> n 0) #x80030000 0) n)
    (tse-write s #x14 (logior (ash mode 24) (ash 3 12) (ash 1 2)) +all+)
    (tse-write s #x204 (* 8 total-bytes) +all+)
    (tse-write s #x208 0 +all+)
    (tse-write s #x20C 0 +all+)
    (tse-write s #x210 0 +all+)
    (tse-write s #x214 (* 8 left-bytes) +all+)
    (tse-write s #x218 0 +all+)
    (tse-write s #x21C 0 +all+)
    (tse-write s #x220 0 +all+)
    (tse-write s #x200 init +all+)
    (tse-write s #x18 #x80032000 +all+)
    (tse-write s #x08 1 +all+)))

(defun se512-hex (s words)
  (format nil "~{~(~8,'0x~)~}" (loop for i below words collect (tse-read s (+ #x30 (* 4 i))))))

(defun test-se-sha512 ()
  (host-wmem-reserve 39)
  (let ((s (make-tegra-se)))
    (tse-attach s)
    ;; 1. FIPS 180-4 SHA-512("abc")
    (se512-run s 7 (map 'list #'char-code "abc") 3 3 1)
    (se512-check "se SHA-512 abc"
                 (se512-hex s 16)
                 "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f")
    ;; 2. FIPS 180-4 SHA-384("abc") and zeroed trailing HASH_RESULT[12..15]
    (se512-run s 6 (map 'list #'char-code "abc") 3 3 1)
    (se512-check "se SHA-384 abc"
                 (se512-hex s 12)
                 "cb00753f45a35e8bb5a03d699ac65007272c32ab0eded1631a8b605a43ff5bed8086072ba1e7cc2358baeca134c825a7")
    (se512-check "se SHA-384 trailing HASH_RESULT[12..15] cleared"
                 (loop for i from 12 below 16 collect (tse-read s (+ #x30 (* 4 i))))
                 '(0 0 0 0))
    ;; 3. FIPS 180-4 SHA-512("")
    (se512-run s 7 nil 0 0 1)
    (se512-check "se SHA-512 empty"
                 (se512-hex s 16)
                 "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e")
    ;; 4. FIPS 180-4 SHA-512 two-block boundary (112 bytes: r > 111 requires second compression block)
    (let ((m112 (map 'list #'char-code
                     "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu")))
      (se512-run s 7 m112 112 112 1)
      (se512-check "se SHA-512 112-byte two-block boundary"
                   (se512-hex s 16)
                   "8e959b75dae313da8cf4f72814fc143f8f7779c6eb9f7fa17299aeadb6889018501d289e4900f7e4331b99dec4b5433ac7d329eeb6dd26545e96e55b874be909"))
    ;; 5. Multi-part streaming SHA-512 (128-byte chunk with SHA_CONFIG=1, then 12-byte tail with SHA_CONFIG=0)
    (let* ((part1 (loop for i below 128 collect (char-code (aref "0123456789abcdef" (logand i 15)))))
           (part2 (map 'list #'char-code "hello_tegra!")))
      (se512-run s 7 part1 140 140 1)
      (se512-check "se SHA-512 part 1 updates MSG_LEFT"
                   (list (tse-read s #x214) (tse-read s #x218))
                   (list (* 8 12) 0))
      (se512-run s 7 part2 140 12 0)
      (se512-check "se SHA-512 part 2 final digest + clears MSG_LEFT"
                   (list (se512-hex s 16) (tse-read s #x214))
                   (list "c8c87742af857359ec53d89f07cd66adda7503fc5d24f6e0cdf6e915aa8a52d5d679b3ed67cadf3e8a9210f057ac1fadb9e69db728920218c6aa99854384d13f" 0)))
    ;; 6. Arbitrary non-block-aligned multi-part SHA-256 (17 + 31 + 29 = 77 bytes)
    (let ((m77 (loop for i below 77 collect (mod (+ (* i 17) 3) 256))))
      (se512-run s 5 m77 77 77 1)
      (let ((want256 (se512-hex s 8)))
        (se512-run s 5 (subseq m77 0 17) 77 77 1)
        (se512-run s 5 (subseq m77 17 48) 77 60 0)
        (se512-run s 5 (subseq m77 48 77) 77 29 0)
        (se512-check "se SHA-256 non-block multi-part matches single-shot"
                     (list (se512-hex s 8) (dev-refused s))
                     (list want256 0))))
    ;; 7. Arbitrary non-block-aligned multi-part SHA-512 (50 + 90 + 10 = 150 bytes)
    (let ((m150 (loop for i below 150 collect (mod (+ (* i 23) 9) 256))))
      (se512-run s 7 m150 150 150 1)
      (let ((want512 (se512-hex s 16)))
        (se512-run s 7 (subseq m150 0 50) 150 150 1)
        (se512-run s 7 (subseq m150 50 140) 150 100 0)
        (se512-run s 7 (subseq m150 140 150) 150 10 0)
        (se512-check "se SHA-512 non-block multi-part matches single-shot"
                     (list (se512-hex s 16) (dev-refused s))
                     (list want512 0))))))

(test-se-sha512)
(format t "~:[FAIL~;PASS~]~%" (= *se512-fails* 0))
