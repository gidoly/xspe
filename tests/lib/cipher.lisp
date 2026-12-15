;;;; cipher.lisp - lib's XTS-AES-128 and a whole message's SHA-256 (src/core/crypto/aes-modes.lisp, sha256.lisp) against known answers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluated (lib_cipher) and lowered to C (lower_lib_cipher); both print the same. Each line is what was computed,
;;;; then ok, or WRONG with the answer it should be:
;;;;   * XTS, the tweak little-endian: IEEE 1619's vector 2 ([IEEE1619]: keys 11h.. and 22h.., the data unit
;;;;     3333333333h, 32 bytes of 44h), as OpenSSL 3.5.9's EVP_aes_128_xts gives it too; decrypted again.
;;;;   * XTS, the tweak big-endian (the Switch's NCA headers): key 00h..1Fh, sectors 5 and 6 of 200h bytes, the bytes
;;;;     00h..FFh four times; the first and last block of each sector as OpenSSL 3.5.9 gives them with the IV the
;;;;     sector's number big-endian (the whole is the SHA-256 that tools_emummc's test holds pyca/cryptography's
;;;;     answer to); decrypted again.
;;;;   * CTR: SP 800-38A F.5.1's first two blocks ([SP800-38A]), which lib's AES-CTR gave already.
;;;;   * SHA-256 of a message of 0, 3, 56 and 64 bytes: FIPS 180-4's examples ([FIPS180]) and sha256sum's answers,
;;;;     the padding in one block and in two.
(in-package :lib)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cipher-hex (s)
    (loop for i from 0 below (length s) by 2 collect (parse-integer s :start i :end (+ i 2) :radix 16))))

(defmacro cipher-bytes (hex)
  `(make-array ,(floor (length hex) 2) :element-type '(unsigned-byte 8) :initial-contents ',(cipher-hex hex)))

(declaim (type (simple-array (unsigned-byte 8) (32)) *xts-v2* *ctr-pt* *ctr-f51* *sha-0* *sha-abc* *sha-56* *sha-64*)
         (type (simple-array (unsigned-byte 8) (64)) *xts-be*)
         (type (simple-array (unsigned-byte 8) (16)) *ctr-key* *ctr-iv*)
         (type (simple-array (unsigned-byte 8) (56)) *sha-56-text*)
         (type u32 *cipher-fails*))
(defparameter *xts-v2* (cipher-bytes "c454185e6a16936e39334038acef838bfb186fff7480adc4289382ecd6d394f0"))
;; sector 5's first and last block, then sector 6's
(defparameter *xts-be* (cipher-bytes "bb6282966bcde70df1f603e50a5a4ebab0a21ca2e4475ac002a5275b18f3ab6985887e76f59f011ac015da6e87514eb1bf7575660a5eb2ef0d710eba864d89b7"))
(defparameter *ctr-key* (cipher-bytes "2b7e151628aed2a6abf7158809cf4f3c"))
(defparameter *ctr-iv* (cipher-bytes "f0f1f2f3f4f5f6f7f8f9fafbfcfdfeff"))
(defparameter *ctr-pt* (cipher-bytes "6bc1bee22e409f96e93d7e117393172aae2d8a571e03ac9c9eb76fac45af8e51"))
(defparameter *ctr-f51* (cipher-bytes "874d6191b620e3261bef6864990db6ce9806f66b7970fdff8617187bb9fffdff"))
(defparameter *sha-0* (cipher-bytes "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"))
(defparameter *sha-abc* (cipher-bytes "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"))
(defparameter *sha-56* (cipher-bytes "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"))
(defparameter *sha-64* (cipher-bytes "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb"))
(defparameter *sha-56-text* (make-array 56 :element-type '(unsigned-byte 8)
                                           :initial-contents (map 'list #'char-code "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")))
(defparameter *cipher-fails* 0)

(defun say-bytes (ea n)
  (declare (type u32 ea n))
  (dotimes (i n) (host-write-hex (mem-read 8 (+ ea i)) 2)))

(defmacro expect (what ea n table off)
  "the N bytes at EA said after WHAT, then ok, or WRONG and the N bytes of TABLE from OFF"
  `(progn
     (host-write-string ,what)
     (say-bytes ,ea ,n)
     (let ((same 1))
       (declare (type u32 same))
       (dotimes (i ,n) (when (/= (mem-read 8 (+ ,ea i)) (aref ,table (+ ,off i))) (setq same 0)))
       (if (= same 1)
           (host-write-string " ok")
           (progn (setq *cipher-fails* (+ *cipher-fails* 1))
                  (host-write-string " WRONG, want ")
                  (dotimes (i ,n) (host-write-hex (aref ,table (+ ,off i)) 2)))))
     (host-newline)))

(defun check-plain (what ea n seed)
  "WHAT, then ok when the N bytes at EA are (SEED + i) mod 256 each, else WRONG"
  (declare (type u32 ea n seed))
  (let ((same 1))
    (declare (type u32 same))
    (dotimes (i n) (when (/= (mem-read 8 (+ ea i)) (logand (+ seed i) #xFF)) (setq same 0)))
    (host-write-string what)
    (if (= same 1)
        (host-write-string " ok")
        (progn (setq *cipher-fails* (+ *cipher-fails* 1)) (host-write-string " WRONG")))
    (host-newline)))

(defun fill-same (ea n b)
  (declare (type u32 ea n b))
  (dotimes (i n) (mem-write 8 (+ ea i) b)))

(define-entry main "main" ()
  (stage-reset)
  (let ((key (stage-alloc 32)) (buf (stage-alloc #x400)) (out (stage-alloc 32)))
    (declare (type u32 key buf out))
    ;; XTS, IEEE 1619 vector 2
    (fill-same key 16 #x11)
    (fill-same (+ key 16) 16 #x22)
    (fill-same buf 32 #x44)
    (aes-xts key buf 32 #x3333333333 32 0 0)
    (expect "XTS, IEEE 1619 vector 2: " buf 32 *xts-v2* 0)
    (aes-xts key buf 32 #x3333333333 32 0 1)
    (let ((same 1))
      (declare (type u32 same))
      (dotimes (i 32) (when (/= (mem-read 8 (+ buf i)) #x44) (setq same 0)))
      (if (= same 1)
          (host-write-string "  decrypted again ok")
          (progn (setq *cipher-fails* (+ *cipher-fails* 1)) (host-write-string "  decrypted again WRONG")))
      (host-newline))
    ;; XTS, the big-endian tweak
    (dotimes (i 32) (mem-write 8 (+ key i) i))
    (dotimes (i #x400) (mem-write 8 (+ buf i) (logand i #xFF)))
    (aes-xts key buf #x400 5 #x200 1 0)
    (expect "XTS, the big-endian tweak, sector 5's first block: " buf 16 *xts-be* 0)
    (expect "  its last: " (+ buf #x1F0) 16 *xts-be* 16)
    (expect "  sector 6's first: " (+ buf #x200) 16 *xts-be* 32)
    (expect "  its last: " (+ buf #x3F0) 16 *xts-be* 48)
    (aes-xts key buf #x400 5 #x200 1 1)
    (check-plain "  decrypted again" buf #x400 0)
    ;; CTR, SP 800-38A F.5.1
    (dotimes (i 16) (mem-write 8 (+ key i) (aref *ctr-key* i)) (mem-write 8 (+ key 16 i) (aref *ctr-iv* i)))
    (dotimes (i 32) (mem-write 8 (+ buf i) (aref *ctr-pt* i)))
    (aes-set-key key 128)
    (aes-set-iv (+ key 16))
    (aes-ctr buf 32)
    (expect "CTR, SP 800-38A F.5.1: " buf 32 *ctr-f51* 0)
    ;; SHA-256
    (sha256-message buf 0 out)
    (expect "SHA-256 of 0 bytes: " out 32 *sha-0* 0)
    (put-literal buf "abc")
    (sha256-message buf 3 out)
    (expect "SHA-256 of abc: " out 32 *sha-abc* 0)
    (dotimes (i 56) (mem-write 8 (+ buf i) (aref *sha-56-text* i)))
    (sha256-message buf 56 out)
    (expect "SHA-256 of 56 bytes (two blocks of padding): " out 32 *sha-56* 0)
    (fill-same buf 64 97)
    (sha256-message buf 64 out)
    (expect "SHA-256 of 64 bytes of a: " out 32 *sha-64* 0)
    (if (= *cipher-fails* 0)
        (host-write-string "all ok")
        (progn (host-write-udec *cipher-fails*) (host-write-string " WRONG")))
    (host-newline)))
