;;;; deflate.lisp - lib's DEFLATE and zlib compression (src/lib/deflate.lisp), held to lib's own inflate.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluated (lib_deflate) and lowered to C (lower_lib_deflate); both print the same. Each input is compressed
;;;; with ZLIB-DEFLATE and inflated back with ZLIB-INFLATE (inflate.lisp, which checks the Adler-32): the bytes the
;;;; same, and the stream's size, which a change of the matcher moves. The inputs: nothing, one byte, 64 KiB of
;;;; zeros (matches of 258 bytes), a run of a counting pattern (a match that overlaps itself), xorshift bytes with no
;;;; repeat (literals, the 9-bit codes too), 20000 of them twice (each match 20000 back, a distance with 13 extra
;;;; bits), and a room too small (0, the caller stores the bytes).
(in-package :lib)

(declaim (type u32 *dt-fails*))
(defparameter *dt-fails* 0)

(defun dt-round (what src n room)
  "SRC's N bytes compressed into ROOM bytes and inflated back: said, with the stream's size"
  (declare (type u32 src n room))
  (let* ((z (stage-alloc (max room 1))) (back (stage-alloc (max n 1))) (zn (zlib-deflate src n z room)) (ok 1))
    (declare (type u32 z back zn ok))
    (host-write-string what) (host-write-string ": ") (host-write-udec n) (host-write-string " bytes, the stream ")
    (host-write-udec zn)
    (if (= zn 0)
        (setq ok 0)
        (let ((got (zlib-inflate z zn back n)))
          (declare (type (signed-byte 32) got))
          (if (/= got n)
              (setq ok 0)
              (dotimes (i n) (when (/= (mem-read 8 (+ src i)) (mem-read 8 (+ back i))) (setq ok 0))))))
    (if (= ok 1)
        (host-write-string ", inflated back the same: ok")
        (progn (setq *dt-fails* (+ *dt-fails* 1)) (host-write-string ": WRONG")))
    (host-newline)))

(defun dt-xorshift (a n)
  "N bytes of xorshift32 from 2463534242 at A"
  (declare (type u32 a n))
  (let ((x 2463534242))
    (declare (type u32 x))
    (dotimes (i n)
      (setq x (logxor x (wrap 32 (ash x 13))))
      (setq x (logxor x (ash x -17)))
      (setq x (logxor x (wrap 32 (ash x 5))))
      (mem-write 8 (+ a i) (logand x #xFF)))))

(defun dt-short (src n)
  "SRC's N bytes compressed, then inflated into rooms that end inside its last run: refused, and nothing written past the room"
  (declare (type u32 src n))
  (let* ((z (stage-alloc #x4000)) (back (stage-alloc (+ n 64))) (zn (zlib-deflate src n z #x4000)) (ok 1))
    (declare (type u32 z back zn ok))
    (dotimes (j 100)
      (let ((room (- n 200 (* 4 j))))
        (declare (type u32 room))
        (dotimes (i 64) (mem-write 8 (+ back room i) #xA5))
        (when (>= (zlib-inflate z zn back room) 0) (setq ok 0))
        (dotimes (i 64) (unless (= (mem-read 8 (+ back room i)) #xA5) (setq ok 0)))))
    (host-write-string "rooms that end in a long run, noise after it: ")
    (if (= ok 1)
        (host-write-string "refused, nothing past the room: ok")
        (progn (setq *dt-fails* (+ *dt-fails* 1)) (host-write-string "WRONG")))
    (host-newline)))

(define-entry main "main" ()
  (stage-reset)
  (let ((a (stage-alloc #x30000)))
    (declare (type u32 a))
    (dotimes (i #x30000) (mem-write 8 (+ a i) 0))
    (dt-round "nothing" a 0 64)
    (mem-write 8 a 65)
    (dt-round "one byte" a 1 64)
    (mem-write 8 a 0)
    (dt-round "64 KiB of zeros" a #x10000 #x10000)
    (dotimes (i 3000) (mem-write 8 (+ a i) (mod i 7)))
    (dt-round "a pattern of 7, 3000 bytes" a 3000 3000)
    (dotimes (i #x10000) (mem-write 8 (+ a i) (mod i 7)))
    (dt-xorshift (+ a 7800) 200)          ; the stream goes on: the fast loop reaches the run's end
    (dt-short a 8000)
    (dt-xorshift a 4096)
    (dt-round "4096 xorshift bytes" a 4096 8192)
    (dt-xorshift a 20000)
    (dotimes (i 20000) (mem-write 8 (+ a 20000 i) (mem-read 8 (+ a i))))
    (dt-round "20000 xorshift bytes twice" a 40000 40000)
    (host-write-string "a room of 10 for 4096 xorshift bytes: ")
    (let ((z (stage-alloc 16)))
      (declare (type u32 z))
      (if (= (zlib-deflate a 4096 z 10) 0)
          (host-write-string "0, ok")
          (progn (setq *dt-fails* (+ *dt-fails* 1)) (host-write-string "WRONG"))))
    (host-newline))
  (if (= *dt-fails* 0)
      (host-write-string "all ok")
      (progn (host-write-udec *dt-fails*) (host-write-string " WRONG")))
  (host-newline))
