;;;; irmem.lisp - the shared IR: blocks of memory and the frame
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An aggregate of any language is a block: a size and an alignment. A function's frame is r255's; an object in
;;;; it has a place that ir-frame-alloc gives, at the offset ir-frame-off says.

(in-package :xcc)

(defun wcode (bytes)
  (declare (type (unsigned-byte 32) bytes))
  (case bytes (1 0) (2 1) (4 2) (8 3) (t -1)))

(defun ir-disp (off d)
  "R(d) plus OFF, as an offset a load or a store takes: OFF, or 0 with OFF added to R(d) when it is past 16
   bits"
  (declare (type (signed-byte 64) off) (type (unsigned-byte 32) d))
  (if (and (>= off -32768) (<= off 32767))
      off
      (progn (ir-const (rr (+ d 1)) (u64 off))
             (ir-add (ptrw) (rr d) (rr d) (rr (+ d 1)))
             0)))

(defun ir-copy (dst src size align d)
  "SIZE bytes from the address in SRC to the address in DST, in the widest accesses ALIGN allows; DST and SRC
   are read only, R(d) to R(d + 4) are free. A copy above 128 bytes is a loop."
  (declare (type (unsigned-byte 32) dst src size align d))
  (let* ((w (cond ((>= align 8) 3) ((>= align 4) 2) ((>= align 2) 1) (t 0)))
         (stp (ash 1 w)) (at 0) (n (ash size (- w))))
    (declare (type (signed-byte 32) w) (type (unsigned-byte 32) stp at n))
    (deep (+ d 5))
    (unless (lw-ok) (return-from ir-copy 0))
    (when (> size 128)
      (let ((top (ir-new-label)))
        (declare (type (unsigned-byte 32) top))
        (ir-move (rr (+ d 2)) dst)
        (ir-move (rr (+ d 3)) src)
        (ir-const (rr (+ d 1)) n)
        (ir-const32 (rr (+ d 4)) 1)
        (ir-label top)
        (ir-load w (rr d) (rr (+ d 3)) 0)
        (ir-store w (rr d) (rr (+ d 2)) 0)
        (ir-lea (rr (+ d 2)) (rr (+ d 2)) stp)
        (ir-lea (rr (+ d 3)) (rr (+ d 3)) stp)
        (ir-sub 3 (rr (+ d 1)) (rr (+ d 1)) (rr (+ d 4)))
        (ir-br-nz (rr (+ d 1)) top)
        (setq at (ash n w) dst (rr (+ d 2)) src (rr (+ d 3)) size (- size at) at 0)))
    (loop while (< at size)
          do (loop while (> (ash 1 w) (- size at)) do (setq w (- w 1)))
             (ir-load w (rr d) src at)
             (ir-store w (rr d) dst at)
             (setq at (+ at (ash 1 w)))))
  0)

(defun ir-zero (off size align d)
  "SIZE zero bytes at frame offset OFF, in the widest accesses ALIGN allows; R(d) to R(d + 3) are free. Above
   128 bytes, a loop."
  (declare (type (signed-byte 64) off) (type (unsigned-byte 32) size align d))
  (let ((w (cond ((>= align 8) 3) ((>= align 4) 2) ((>= align 2) 1) (t 0))) (at 0) (n 0) (base +r-sp+))
    (declare (type (signed-byte 32) w) (type (unsigned-byte 32) at n base))
    (setq n (ash size (- w)))
    (deep (+ d 4))
    (unless (lw-ok) (return-from ir-zero 0))
    (ir-const32 (rr d) 0)
    (when (> size 128)
      (let ((top (ir-new-label)))
        (declare (type (unsigned-byte 32) top))
        (ir-lea (rr (+ d 1)) +r-sp+ off)
        (ir-const (rr (+ d 2)) n)
        (ir-const32 (rr (+ d 3)) 1)
        (ir-label top)
        (ir-store w (rr d) (rr (+ d 1)) 0)
        (ir-lea (rr (+ d 1)) (rr (+ d 1)) (ash 1 w))
        (ir-sub 3 (rr (+ d 2)) (rr (+ d 2)) (rr (+ d 3)))
        (ir-br-nz (rr (+ d 2)) top)
        (setq base (rr (+ d 1)) off 0 size (- size (ash n w)))))
    (loop while (< at size)
          do (loop while (> (ash 1 w) (- size at)) do (setq w (- w 1)))
             (ir-store w (rr d) base (+ off at))
             (setq at (+ at (ash 1 w)))))
  0)

(defun ir-frame-alloc (size align)
  (declare (type (unsigned-byte 32) size align))
  (let ((at (round-up (lw floc) (if (= align 0) 1 align))))
    (declare (type (unsigned-byte 32) at))
    (setf (lw floc) (+ at size))
    (when (> (lw floc) (lw fhigh)) (setf (lw fhigh) (lw floc)))
    (fval-object at size)
    at))

(defun ir-frame-off (at)
  "the frame offset, from r255, of an object placed at ir-frame-alloc's AT"
  (declare (type (unsigned-byte 32) at))
  (+ 8 (* 8 (if (= (lw pass) 2) (lw saves (lw fi)) 0)) at))
