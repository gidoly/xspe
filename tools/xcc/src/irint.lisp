;;;; irint.lisp - the shared IR: the scalar operations the target has no instruction for
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Byte swap, the bit counts, checked arithmetic, the absolute value and a float's sign, on the value or values in R(d) and up: C's built-ins,
;;;; Rust's and C++'s intrinsics. Each uses the registers above its operands.

(in-package :xcc)

;; DONE is the caller's label: it numbers its labels in the order it meets them
(defun ir-iabs (w d done)
  "R(d), a signed integer of width W, without its sign (the least value stays). DONE: a new label. R(d + 1)
   and R(d + 2) are free."
  (declare (type (signed-byte 32) w) (type (unsigned-byte 32) d done))
  (let ((x (rr d)) (y (rr (+ d 1))) (z (rr (+ d 2))))
    (declare (type (unsigned-byte 32) x y z))
    (ir-const32 y 0)
    (ir-lt t w z x y)
    (ir-br-z z done)
    (ir-sub w x y x)
    (ir-label done))
  0)

(defun ir-fabs (w d)
  "R(d), a float of width W, with the sign bit clear; R(d + 1) is free"
  (declare (type (signed-byte 32) w) (type (unsigned-byte 32) d))
  (ir-const (rr (+ d 1)) (if (= w 2) #x7FFFFFFF #x7FFFFFFFFFFFFFFF))
  (ir-and w (rr d) (rr d) (rr (+ d 1)))
  0)

(defun ir-fcopysign (w d)
  "R(d), a float of width W, with the sign of R(d + 1); R(d + 2) is free, R(d + 1) is left as its sign bit"
  (declare (type (signed-byte 32) w) (type (unsigned-byte 32) d))
  (ir-const (rr (+ d 2)) (if (= w 2) #x7FFFFFFF #x7FFFFFFFFFFFFFFF))
  (ir-and w (rr d) (rr d) (rr (+ d 2)))
  (ir-const (rr (+ d 2)) (if (= w 2) #x80000000 #x8000000000000000))
  (ir-and w (rr (+ d 1)) (rr (+ d 1)) (rr (+ d 2)))
  (ir-or w (rr d) (rr d) (rr (+ d 1)))
  0)

(defun ir-bswap (bits d)
  "R(d)'s BITS bits (16, 32 or 64), bytes in the other order; R(d + 1) to R(d + 3) are free"
  (declare (type (unsigned-byte 32) bits d))
  (let ((x (rr d)) (tt (rr (+ d 1))) (m (rr (+ d 2))) (sh (rr (+ d 3))))
    (declare (type (unsigned-byte 32) x tt m sh))
    ;; step s: x = (x >> s & M) | (x & M) << s, M every other s bits
    (let ((s 8))
      (declare (type (unsigned-byte 32) s))
      (loop while (< s bits)
            do (let ((mask 0))
                 (declare (type (unsigned-byte 64) mask))
                 (loop for i from 0 below bits by (* 2 s)
                       do (setq mask (logior mask (ash (- (ash 1 s) 1) i))))
                 (ir-const m mask)
                 (ir-const sh s)
                 (ir-shr nil 3 tt x sh)
                 (ir-and 3 tt tt m)
                 (ir-and 3 x x m)
                 (ir-shl 3 x x sh)
                 (ir-or 3 x x tt))
               (setq s (* s 2)))))
  0)

(defun ir-bits (k bits d)
  "of R(d)'s BITS bits (32 or 64): K 0 the count of ones, 1 their parity, 2 the leading zeros, 3 the trailing
   zeros (2 and 3 give BITS for 0), 4 the first one's place from 1 (0 for 0); R(d + 1) to R(d + 3) are free"
  (declare (type (unsigned-byte 32) k bits d))
  (let ((x (rr d)) (r1 (rr (+ d 1))) (r2 (rr (+ d 2))) (r3 (rr (+ d 3))))
    (declare (type (unsigned-byte 32) x r1 r2 r3))
    (let ((w (if (= bits 64) 3 2)))
      (declare (type (signed-byte 32) w))
      (when (= bits 32) (ir-zext 2 x x))
      (cond
        ((= k 0)
         ;; SWAR popcount: 2-bit, 4-bit, 8-bit sums, then horizontal byte sum by multiplication
         (ir-const32 r2 1)
         (ir-shr nil w r1 x r2)
         (ir-const r2 (if (= bits 64) #x5555555555555555 #x55555555))
         (ir-and w r1 r1 r2)
         (ir-sub w x x r1)
         (ir-const32 r2 2)
         (ir-shr nil w r1 x r2)
         (ir-const r2 (if (= bits 64) #x3333333333333333 #x33333333))
         (ir-and w r1 r1 r2)
         (ir-and w x x r2)
         (ir-add w x x r1)
         (ir-const32 r2 4)
         (ir-shr nil w r1 x r2)
         (ir-add w x x r1)
         (ir-const r2 (if (= bits 64) #x0F0F0F0F0F0F0F0F #x0F0F0F0F))
         (ir-and w x x r2)
         (ir-const r2 (if (= bits 64) #x0101010101010101 #x01010101))
         (ir-mul w x x r2)
         (ir-const32 r2 (- bits 8))
         (ir-shr nil w x x r2))
        ((= k 1)
         ;; parity: fold to one nibble and index 0x6996
         (when (= bits 64)
           (ir-const32 r2 32)
           (ir-shr nil 3 r1 x r2)
           (ir-xor 3 x x r1))
         (let ((s 16))
           (declare (type (unsigned-byte 32) s))
           (loop while (>= s 4)
                 do (ir-const32 r2 s)
                    (ir-shr nil 2 r1 x r2)
                    (ir-xor 2 x x r1)
                    (setq s (ash s -1))))
         (ir-const32 r2 15)
         (ir-and 2 x x r2)
         (ir-const32 r1 #x6996)
         (ir-shr nil 2 x r1 x)
         (ir-const32 r2 1)
         (ir-and 2 x x r2))
        ((= k 2)
         ;; clz: binary search over halves (clz(0) gives bits)
         (let ((zero (ir-new-label)) (done (ir-new-label)) (s (if (= bits 64) 32 16)))
           (declare (type (unsigned-byte 32) zero done s))
           (ir-br-z x zero)
           (ir-const32 r1 0)
           (loop while (>= s 1)
                 do (let ((keep (ir-new-label)) (skip (ir-new-label)))
                      (declare (type (unsigned-byte 32) keep skip))
                      (ir-const32 r2 s)
                      (ir-shr nil w r3 x r2)
                      (ir-br-nz r3 keep)
                      (ir-lea r1 r1 s)
                      (ir-br skip)
                      (ir-label keep)
                      (ir-move x r3)
                      (ir-label skip))
                    (setq s (ash s -1)))
           (ir-move x r1)
           (ir-br done)
           (ir-label zero)
           (ir-const32 x bits)
           (ir-label done)))
        (t
         ;; ctz (k 3) and ffs (k 4: 0 for 0, else ctz + 1)
         (let ((zero (ir-new-label)) (done (ir-new-label)) (s (if (= bits 64) 32 16)))
           (declare (type (unsigned-byte 32) zero done s))
           (ir-br-z x zero)
           (ir-const32 r1 (if (= k 4) 1 0))
           (loop while (>= s 1)
                 do (let* ((skip (ir-new-label)) (one 1) (mask (- (ash one s) 1)))
                      (declare (type (unsigned-byte 32) skip) (type (unsigned-byte 64) one mask))
                      (ir-const r2 mask)
                      (ir-and w r3 x r2)
                      (ir-br-nz r3 skip)
                      (ir-lea r1 r1 s)
                      (ir-const32 r2 s)
                      (ir-shr nil w x x r2)
                      (ir-label skip))
                    (setq s (ash s -1)))
           (ir-move x r1)
           (ir-br done)
           (ir-label zero)
           (ir-const32 x (if (= k 4) 0 bits))
           (ir-label done))))))
  0)

(defun ir-overflow (op wa sa wb sb wr sr d)
  "OP 0 add, 1 sub, 2 mul of R(d) (width WA, signed SA) and R(d + 1) (WB, SB) with no bound on the result; its
   low bits of width WR go to the address in R(d + 2); R(d) is then 1 if they are not the result (signed SR),
   else 0. R(d + 3) to R(d + 10) are free."
  (declare (type (unsigned-byte 32) op d) (type (signed-byte 32) wa wb wr))
  (let ((r0 (rr d)) (r1 (rr (+ d 1))) (r2 (rr (+ d 2))) (r3 (rr (+ d 3))) (r4 (rr (+ d 4)))
        (r5 (rr (+ d 5))) (r6 (rr (+ d 6))) (r7 (rr (+ d 7))) (r8 (rr (+ d 8))) (r9 (rr (+ d 9)))
        (r10 (rr (+ d 10))))
    (declare (type (unsigned-byte 32) r0 r1 r2 r3 r4 r5 r6 r7 r8 r9 r10))
    (if (< op 2)
            ;; add / sub in signed 128-bit (rh, rl)
            (progn
              (if sa
                  (progn (when (< wa 3) (ir-sext wa r0 r0))
                         (ir-const32 r7 63)
                         (ir-shr t 3 r3 r0 r7))
                  (ir-const32 r3 0))
              (if sb
                  (progn (when (< wb 3) (ir-sext wb r1 r1))
                         (ir-const32 r7 63)
                         (ir-shr t 3 r4 r1 r7))
                  (ir-const32 r4 0))
              (if (= op 0)
                  (progn (ir-add 3 r5 r0 r1)
                         (ir-lt nil 3 r7 r5 r0)
                         (ir-add 3 r6 r3 r4)
                         (ir-add 3 r6 r6 r7))
                  (progn (ir-sub 3 r5 r0 r1)
                         (ir-lt nil 3 r7 r0 r1)
                         (ir-sub 3 r6 r3 r4)
                         (ir-sub 3 r6 r6 r7)))
              (ir-store wr r5 r2 0)
              (if sr
                  (progn
                    (if (< wr 3)
                        (progn (ir-sext wr r7 r5) (ir-ne 3 r0 r7 r5))
                        (ir-const32 r0 0))
                    (ir-const32 r7 63)
                    (ir-shr t 3 r7 r5 r7)
                    (ir-ne 3 r7 r6 r7)
                    (ir-or 3 r0 r0 r7))
                  (progn
                    (if (< wr 3)
                        (progn (ir-zext wr r7 r5) (ir-ne 3 r0 r7 r5))
                        (ir-const32 r0 0))
                    (ir-const32 r7 0)
                    (ir-ne 3 r7 r6 r7)
                    (ir-or 3 r0 r0 r7))))
            ;; mul: exact 128-bit unsigned |a| * |b| with sign neg = (a < 0) ^ (b < 0)
            (progn
              (ir-const32 r3 0)
              (when sa
                (when (< wa 3) (ir-sext wa r0 r0))
                (ir-const32 r8 63)
                (ir-shr nil 3 r9 r0 r8)
                (ir-xor 3 r3 r3 r9)
                (ir-const32 r8 0)
                (ir-sub 3 r8 r8 r9)
                (ir-xor 3 r0 r0 r8)
                (ir-sub 3 r0 r0 r8))
              (when sb
                (when (< wb 3) (ir-sext wb r1 r1))
                (ir-const32 r8 63)
                (ir-shr nil 3 r9 r1 r8)
                (ir-xor 3 r3 r3 r9)
                (ir-const32 r8 0)
                (ir-sub 3 r8 r8 r9)
                (ir-xor 3 r1 r1 r8)
                (ir-sub 3 r1 r1 r8))
              ;; schoolbook 64x64 -> 128: (r5 = ph, r4 = pl)
              (ir-const32 r8 32)
              (ir-zext 2 r4 r0)
              (ir-shr nil 3 r5 r0 r8)
              (ir-zext 2 r6 r1)
              (ir-shr nil 3 r7 r1 r8)
              (ir-mul 3 r9 r4 r6)       ; p00
              (ir-mul 3 r10 r4 r7)      ; p01
              (ir-mul 3 r0 r5 r6)       ; p10
              (ir-mul 3 r1 r5 r7)       ; p11
              (ir-shr nil 3 r4 r9 r8)      ; p00 >> 32
              (ir-zext 2 r6 r10)      ; p01_lo
              (ir-add 3 r4 r4 r6)
              (ir-zext 2 r6 r0)       ; p10_lo
              (ir-add 3 r4 r4 r6)       ; mid_lo
              (ir-zext 2 r6 r9)       ; p00_lo
              (ir-shl 3 r7 r4 r8)       ; mid_lo << 32
              (ir-or 3 r6 r6 r7)        ; pl
              (ir-shr nil 3 r5 r4 r8)      ; mid_lo >> 32
              (ir-add 3 r5 r5 r1)       ; + p11
              (ir-shr nil 3 r7 r10 r8)     ; p01 >> 32
              (ir-add 3 r5 r5 r7)
              (ir-shr nil 3 r7 r0 r8)      ; p10 >> 32
              (ir-add 3 r5 r5 r7)       ; ph
              (ir-move r4 r6)                    ; pl
              ;; zero product has sign 0
              (ir-or 3 r6 r4 r5)
              (ir-const32 r7 0)
              (ir-ne 3 r6 r6 r7)
              (ir-and 3 r3 r3 r6)
              ;; truncated result rl = neg ? -pl : pl
              (ir-const32 r8 0)
              (ir-sub 3 r8 r8 r3)
              (ir-xor 3 r6 r4 r8)
              (ir-sub 3 r6 r6 r8)
              (ir-store wr r6 r2 0)
              ;; overflow check from (ph, pl, neg)
              (ir-const32 r8 0)
              (ir-ne 3 r0 r5 r8)
              (if sr
                  (progn
                    (ir-const r7 (case wr (0 #x7F) (1 #x7FFF) (2 #x7FFFFFFF) (t #x7FFFFFFFFFFFFFFF)))
                    (ir-add 3 r7 r7 r3)
                    (ir-lt nil 3 r8 r7 r4)
                    (ir-or 3 r0 r0 r8))
                  (progn
                    (ir-or 3 r0 r0 r3)
                    (when (< wr 3)
                      (ir-const r7 (case wr (0 #xFF) (1 #xFFFF) (t #xFFFFFFFF)))
                      (ir-lt nil 3 r8 r7 r4)
                      (ir-or 3 r0 r0 r8)))))))
  0)
