;;;; nid.lisp - NIDs, library names and the ids of an imported symbol's name.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An Orbis module names its exported and imported symbols "NID#L#M": the
;;;; NID, eleven characters, is the first 8 bytes of SHA-1(name ++ salt)
;;;; read as a little-endian 64-bit number and written in a base-64
;;;; alphabet (A-Z a-z 0-9 + -), six bits a character from bit 63 down, the
;;;; last character holding the low four bits times four; L and M are the
;;;; library's and the module's ids in the same alphabet (one to three
;;;; characters, the most significant first), resolved through the
;;;; module's import or export tables. The salt and the encoding are as
;;;; shadPS4's src/core/module.cpp (StringToNid, EncodeId) has them
;;;; [SHADPS4]; SHA-1 is [FIPS180] (src/core/crypto/sha1.lisp).
;;;;
;;;; Here a NID is that 64-bit number. (orbis-nid "sceKernelUsleep") is it
;;;; at compile time; (nid-decode ea) reads one from the eleven characters at
;;;; EA. A library is known by the 64-bit FNV-1a hash of its name
;;;; ((lib-hash "libkernel") at compile time, (name-hash ea len) at run time).

(in-package :os.orbis)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *nid-salt*
    '(#x51 #x8D #x64 #xA6 #x35 #xDE #xD8 #xC1 #xE6 #xB0 #x39 #xB1 #xC3 #xE5 #x52 #x30)
    "the 16 octets appended to a symbol's name before hashing it")

  (defun compute-orbis-nid (name)
    "the NID of NAME (a string), as a 64-bit number"
    (let ((d (sha1-bytes (append (string-octets name) *nid-salt*))) (v 0))
      (dotimes (i 8 v) (setq v (logior v (ash (nth i d) (* 8 i)))))))

  (defparameter *nid-alphabet* "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+-")

  (defun nid-string (nid)
    "the eleven characters of NID (for tables and tests)"
    (let ((s (make-string 11)))
      (dotimes (i 10) (setf (char s i) (char *nid-alphabet* (ldb (byte 6 (- 58 (* 6 i))) nid))))
      (setf (char s 10) (char *nid-alphabet* (* 4 (ldb (byte 4 0) nid))))
      s))

  (defun nid-of-string (s)
    "the NID whose eleven characters are S (NID-STRING's inverse): a function known only by its NID"
    (let ((v 0))
      (dotimes (i 10) (setq v (logior (ash v 6) (position (char s i) *nid-alphabet*))))
      (logior (ash v 4) (floor (position (char s 10) *nid-alphabet*) 4))))

  (defun compute-lib-hash (name)
    (let ((h #xCBF29CE484222325))
      (loop for c across name
            do (setq h (ldb (byte 64 0) (* (logxor h (char-code c)) #x100000001B3))))
      h)))

(defmacro orbis-nid (name) (compute-orbis-nid name))
(defmacro lib-hash (name) (compute-lib-hash name))

(defun nid-char (c)
  "the value of the alphabet's character C, or 64 for another byte"
  (declare (type u8 c))
  (cond ((and (>= c 65) (<= c 90)) (- c 65))
        ((and (>= c 97) (<= c 122)) (+ 26 (- c 97)))
        ((and (>= c 48) (<= c 57)) (+ 52 (- c 48)))
        ((= c 43) 62)
        ((= c 45) 63)
        (t 64)))

(defun nid-decode (ea)
  "the NID written in the eleven characters at EA"
  (declare (type u64 ea))
  (let ((v 0))
    (declare (type u64 v))
    (dotimes (i 10)
      (setq v (logior v (ash (wrap 6 (nid-char (mem-read 8 (+ ea i)))) (- 58 (* 6 i))))))
    (logior v (wrap 4 (ash (nid-char (mem-read 8 (+ ea 10))) -2)))))

(defun id-decode (ea len)
  "a library or module id written in the LEN (1-3) characters at EA"
  (declare (type u64 ea) (type u32 len))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (i len v)
      (setq v (logior (ash v 6) (wrap 6 (nid-char (mem-read 8 (+ ea i)))))))))

(defun name-hash (ea len)
  "the FNV-1a hash of the LEN bytes at EA (a library's name)"
  (declare (type u64 ea) (type u32 len))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (dotimes (i len h)
      (setq h (wrap 64 (* (logxor h (mem-read 8 (+ ea i))) #x100000001B3))))))

;;; ---- the NID of a name at run time (sceKernelDlsym's): SHA-1 [FIPS180] of the LEN bytes at EA
;;; and the salt, its first 8 bytes read little-endian (as compute-orbis-nid at compile time)

(declaim (type (simple-array u8 (320)) *nid-msg*) (type (simple-array u32 (80)) *nid-w*))
(defparameter *nid-msg* (make-array 320 :element-type 'u8 :initial-element 0))
(defparameter *nid-w* (make-array 80 :element-type 'u32 :initial-element 0))

(defmacro nid-salt-bytes ()
  `(progn ,@(loop for b in *nid-salt* for i from 0 collect `(setf (aref *nid-msg* (+ n ,i)) ,b))))

(defun nid-of (ea len)
  "the NID of the name in the LEN (at most 240) bytes at EA"
  (declare (type u64 ea) (type u32 len))
  (let* ((n (min len 240)) (total (+ n 16)) (blocks (floor (+ total 8 64) 64))
         (h0 #x67452301) (h1 #xEFCDAB89) (h2 #x98BADCFE) (h3 #x10325476) (h4 #xC3D2E1F0))
    (declare (type u32 n total blocks h0 h1 h2 h3 h4))
    (dotimes (i 320) (setf (aref *nid-msg* i) 0))
    (dotimes (i n) (setf (aref *nid-msg* i) (mem-read 8 (+ ea i))))
    (nid-salt-bytes)
    (setf (aref *nid-msg* total) #x80)
    (let ((bits (* total 8)) (end (* blocks 64)))
      (dotimes (i 8) (setf (aref *nid-msg* (- end 1 i)) (ldb (byte 8 (* 8 i)) bits))))
    (dotimes (b blocks)
      (dotimes (i 16)
        (let ((o (+ (* b 64) (* 4 i))))
          (setf (aref *nid-w* i) (logior (ash (aref *nid-msg* o) 24) (ash (aref *nid-msg* (+ o 1)) 16)
                                         (ash (aref *nid-msg* (+ o 2)) 8) (aref *nid-msg* (+ o 3))))))
      (loop for i from 16 below 80
            do (let ((x (logxor (aref *nid-w* (- i 3)) (aref *nid-w* (- i 8)) (aref *nid-w* (- i 14)) (aref *nid-w* (- i 16)))))
                 (setf (aref *nid-w* i) (wrap 32 (logior (ash x 1) (ash x -31))))))
      (let ((a h0) (bb h1) (c h2) (d h3) (e h4))
        (declare (type u32 a bb c d e))
        (dotimes (i 80)
          (let* ((f (cond ((< i 20) (logior (logand bb c) (logand (wrap 32 (lognot bb)) d)))
                          ((< i 40) (logxor bb c d))
                          ((< i 60) (logior (logand bb c) (logand bb d) (logand c d)))
                          (t (logxor bb c d))))
                 (k (cond ((< i 20) #x5A827999) ((< i 40) #x6ED9EBA1) ((< i 60) #x8F1BBCDC) (t #xCA62C1D6)))
                 (tmp (wrap 32 (+ (wrap 32 (logior (ash a 5) (ash a -27))) f e k (aref *nid-w* i)))))
            (setq e d d c c (wrap 32 (logior (ash bb 30) (ash bb -2))) bb a a tmp)))
        (setq h0 (wrap 32 (+ h0 a)) h1 (wrap 32 (+ h1 bb)) h2 (wrap 32 (+ h2 c)) h3 (wrap 32 (+ h3 d))
              h4 (wrap 32 (+ h4 e)))))
    ;; the digest's bytes 0-7 (h0, h1 big-endian) read little-endian
    (logior (bswap 32 h0) (ash (bswap 32 h1) 32))))
