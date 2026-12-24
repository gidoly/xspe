;;;; sha1.lisp - SHA-1 (FIPS 180-4) at compile time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SHA1-BYTES, STRING-OCTETS and SHA1-HEX derive names from digests (src/sys/ps3/lv2/nid.lisp). What hashes guest
;;;; memory at run time is sha1blocks.lisp.

(in-package :lib)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun sha1-rotl (x k)
    (logand #xFFFFFFFF (logior (ash x k) (ash x (- k 32)))))

  (defun sha1-bytes (bytes)
    "The SHA-1 digest of BYTES (a list of octets), as a list of 20 octets."
    (let* ((len (length bytes))
           (bits (* 8 len))
           (pad (mod (- 55 len) 64))
           (msg (append bytes (list #x80) (make-list pad :initial-element 0)
                        (loop for i from 7 downto 0 collect (ldb (byte 8 (* 8 i)) bits))))
           (h0 #x67452301) (h1 #xEFCDAB89) (h2 #x98BADCFE) (h3 #x10325476) (h4 #xC3D2E1F0)
           (w (make-array 80 :initial-element 0)))
      (loop while msg do
        (dotimes (i 16)
          (setf (aref w i) (logior (ash (pop msg) 24) (ash (pop msg) 16) (ash (pop msg) 8) (pop msg))))
        (loop for i from 16 below 80 do
          (setf (aref w i) (sha1-rotl (logxor (aref w (- i 3)) (aref w (- i 8))
                                              (aref w (- i 14)) (aref w (- i 16)))
                                      1)))
        (let ((a h0) (b h1) (c h2) (d h3) (e h4))
          (dotimes (i 80)
            (multiple-value-bind (f k)
                (cond ((< i 20) (values (logior (logand b c) (logand (logxor b #xFFFFFFFF) d)) #x5A827999))
                      ((< i 40) (values (logxor b c d) #x6ED9EBA1))
                      ((< i 60) (values (logior (logand b c) (logand b d) (logand c d)) #x8F1BBCDC))
                      (t (values (logxor b c d) #xCA62C1D6)))
              (let ((tmp (logand #xFFFFFFFF (+ (sha1-rotl a 5) f e k (aref w i)))))
                (setq e d d c c (sha1-rotl b 30) b a a tmp))))
          (setq h0 (logand #xFFFFFFFF (+ h0 a)) h1 (logand #xFFFFFFFF (+ h1 b))
                h2 (logand #xFFFFFFFF (+ h2 c)) h3 (logand #xFFFFFFFF (+ h3 d))
                h4 (logand #xFFFFFFFF (+ h4 e)))))
      (loop for h in (list h0 h1 h2 h3 h4)
            append (loop for s from 24 downto 0 by 8 collect (ldb (byte 8 s) h)))))

  (defun string-octets (string)
    "The octets of an ASCII STRING, as a list."
    (map 'list #'char-code string))

  (defun sha1-hex (string)
    "The SHA-1 digest of the ASCII STRING as 40 lower-case hex digits."
    (format nil "~(~{~2,'0X~}~)" (sha1-bytes (string-octets string)))))
