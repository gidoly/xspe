;;;; match.lisp - a decompressor's match, copied 16 bytes at a time (LZ4, DEFLATE, Zstandard).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A match is LEN bytes from OFF bytes back, and may overlap what it writes. Where a decoder knows that there is room for
;;;; more than LEN, it need not ask how much of the last 16 bytes the match has: what follows writes over the rest. A match
;;;; nearer than 8 bytes is its own first OFF bytes over and over: 16 bytes of that are made at once (BYTES-PICK,
;;;; core/bytestep.lisp: a byte shuffle where the host has one), and stand again a whole number of patterns on.
;;;;
;;;; The addresses are the host's (core/span.lisp).

(in-package :lib)

;; BYTES-PICK's indices for a match OFF back, 1 to 7: the pattern of OFF bytes over 16 (I mod OFF), and how many of
;; these 16 bytes are whole patterns, 12 or more
(declaim (type (simple-array (unsigned-byte 8) (128)) *match-pattern*) (type (simple-array (unsigned-byte 8) (8)) *match-whole*))
(macrolet ((table (n byte)
             `(make-array ,n :element-type '(unsigned-byte 8)
                             :initial-contents ',(loop for at below n collect (funcall (eval byte) at)))))
  (defparameter *match-pattern* (table 128 (lambda (at) (if (< at 16) 0 (mod (logand at 15) (ash at -4))))))
  (defparameter *match-whole* (table 8 (lambda (at) (if (= at 0) 0 (* at (floor 16 at)))))))

(defmacro copy-strides (to from at n &optional (w 128))
  "N bytes to TO from FROM, W bits after W bits, 32 bytes at a time, the first AT of them there already: 31 more may be read
and written"
  (let ((i (gensym "I")))
    `(let ((,i ,at))
       (declare (type u64 ,i))
       (loop while (< ,i ,n) do
         ,@(loop for k below 32 by (floor w 8)
                 collect `(span-write ,w (wrap 64 (+ ,to ,i ,k)) (span-read ,w (wrap 64 (+ ,from ,i ,k)))))
         (setq ,i (wrap 64 (+ ,i 32)))))))

(defmacro copy-match-wide (to off len pick)
  "LEN bytes to TO from OFF before it, 1 or more. Up to LEN + 47 bytes may be written. PICK is BYTES-PICK: DEFINE-KERNEL looks
for the steps that its body names"
  (let ((from (gensym "FROM")) (row (gensym "ROW")) (whole (gensym "WHOLE")) (p0 (gensym "P")) (p1 (gensym "P")) (i (gensym "I")))
    `(let ((,from (wrap 64 (- ,to ,off))))
       (declare (type u64 ,from))
       (if (>= ,off 8)
           ;; 8 bytes after 8, not 16: what a match reads was mostly just written, and a CPU hands a load no bytes of two
           ;; stores that it still has
           (progn
             (span-write 64 ,to (span-read 64 ,from))
             (span-write 64 (wrap 64 (+ ,to 8)) (span-read 64 (wrap 64 (+ ,from 8))))
             (when (> ,len 16)
               (if (>= ,off 16) (copy-strides ,to ,from 16 ,len) (copy-strides ,to ,from 16 ,len 64))))
           (let ((,row (wrap 32 (ash (logand ,off 7) 4))) (,whole (aref *match-whole* (logand ,off 7))))
             (declare (type u32 ,row) (type u64 ,whole))
             (multiple-value-bind (,p0 ,p1)
                 (,pick (span-read 64 ,from) 0 ,@(loop for k below 16 collect `(aref *match-pattern* (+ ,row ,k))))
               (declare (type u64 ,p0 ,p1))
               (span-write 128 ,to (logior ,p0 (ash ,p1 64)))
               ;; again, a whole number of patterns on: these are 28 bytes or more, and none of them is read back
               (span-write 128 (wrap 64 (+ ,to ,whole)) (logior ,p0 (ash ,p1 64)))
               (when (> ,len 28)
                 (let ((,i (wrap 64 (+ ,whole ,whole))))
                   (declare (type u64 ,i))
                   (loop while (< ,i ,len) do
                     (span-write 128 (wrap 64 (+ ,to ,i)) (logior ,p0 (ash ,p1 64)))
                     (setq ,i (wrap 64 (+ ,i ,whole))))))))))))
