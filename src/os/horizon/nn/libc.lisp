;;;; libc.lisp - libc: memcpy, memmove and memset on guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/libc.c ([SCARLETNX]).
;;;;
;;;; The C library's memory functions that a module exports: ISO C's, as
;;;; src/lib/libc declares them. memcpy and memmove have one body,
;;;; memmove's: an overlap is undefined for memcpy, and memmove's result is
;;;; what a program that overlaps them by mistake most plausibly meant
;;;; (ScarletNX does the same: this is the Switch's part).

(in-package :os.horizon.nn)

(defun nn-mem-span (a n)
  "host span address for N bytes at guest address A when contiguous within the address space, else 0"
  (declare (type (unsigned-byte 64) a n))
  (if (or (= n 0) (> n #xFFFFFFFF))
      0
      (let ((ea (ldb (byte +aspace-bits+ 0) a)))
        (declare (type (unsigned-byte 64) ea))
        (if (> n (- (ash 1 +aspace-bits+) ea))
            0
            (host-wmem-span ea (wrap 32 n))))))

(defun nn-memcpy-fwd (dst src n)
  "forward bulk 64-bit copy of N bytes from SRC to DST (safe for any overlap where DST <= SRC; weak-lock safe)"
  (declare (type (unsigned-byte 64) dst src n))
  (when (= n 0) (return-from nn-memcpy-fwd nil))
  (let ((d dst) (s src) (rem n))
    (declare (type (unsigned-byte 64) d s rem))
    (loop while (>= rem 32) do
      (let ((v0 (wr64 s))
            (v1 (wr64 (+ s 8)))
            (v2 (wr64 (+ s 16)))
            (v3 (wr64 (+ s 24))))
        (declare (type (unsigned-byte 64) v0 v1 v2 v3))
        (ww64 d v0)
        (ww64 (+ d 8) v1)
        (ww64 (+ d 16) v2)
        (ww64 (+ d 24) v3))
      (setq d (+ d 32) s (+ s 32) rem (- rem 32)))
    (loop while (>= rem 8) do
      (ww64 d (wr64 s))
      (setq d (+ d 8) s (+ s 8) rem (- rem 8)))
    (loop while (> rem 0) do
      (ww8 d (wr8 s))
      (setq d (+ d 1) s (+ s 1) rem (- rem 1))))
  nil)

(defun nn-memcpy-bwd (dst src n)
  "backward bulk 64-bit copy of N bytes from SRC to DST (safe for any overlap where DST > SRC; weak-lock safe)"
  (declare (type (unsigned-byte 64) dst src n))
  (when (= n 0) (return-from nn-memcpy-bwd nil))
  (let ((rem n))
    (declare (type (unsigned-byte 64) rem))
    (loop while (>= rem 32) do
      (setq rem (- rem 32))
      (let ((v3 (wr64 (+ src rem 24)))
            (v2 (wr64 (+ src rem 16)))
            (v1 (wr64 (+ src rem 8)))
            (v0 (wr64 (+ src rem))))
        (declare (type (unsigned-byte 64) v3 v2 v1 v0))
        (ww64 (+ dst rem 24) v3)
        (ww64 (+ dst rem 16) v2)
        (ww64 (+ dst rem 8) v1)
        (ww64 (+ dst rem) v0)))
    (loop while (>= rem 8) do
      (setq rem (- rem 8))
      (ww64 (+ dst rem) (wr64 (+ src rem))))
    (loop while (> rem 0) do
      (setq rem (- rem 1))
      (ww8 (+ dst rem) (wr8 (+ src rem)))))
  nil)

(defun nn-memset (dst value size)
  "bulk 64-bit fill of SIZE bytes at DST with low 8 bits of VALUE -> DST (weak-lock safe)"
  (declare (type (unsigned-byte 64) dst size) (type (signed-byte 32) value))
  (when (= size 0) (return-from nn-memset dst))
  (let* ((b (ldb (byte 8 0) value))
         (w (wrap 64 (* (the (unsigned-byte 64) b) #x0101010101010101)))
         (d dst)
         (rem size))
    (declare (type (unsigned-byte 8) b) (type (unsigned-byte 64) w d rem))
    (loop while (>= rem 32) do
      (ww64 d w)
      (ww64 (+ d 8) w)
      (ww64 (+ d 16) w)
      (ww64 (+ d 24) w)
      (setq d (+ d 32) rem (- rem 32)))
    (loop while (>= rem 8) do
      (ww64 d w)
      (setq d (+ d 8) rem (- rem 8)))
    (loop while (> rem 0) do
      (ww8 d b)
      (setq d (+ d 1) rem (- rem 1))))
  dst)

(defun mem-move (dst src size)
  "memmove -> DST. A copy onto itself touches nothing, as in the SDK's (musl): a SIZE that wrapped below 0 ends at once"
  (declare (type (unsigned-byte 64) dst src size))
  (unless (or (= dst src) (= size 0))
    (if (and (> dst src) (< (- dst src) size))
        (nn-memcpy-bwd dst src size)
        (nn-memcpy-fwd dst src size)))
  dst)

(defhook hook-memmove "memcpy"
  :family libc :ret :addr :args ((dst :addr) (src :addr) (size :u64))
  :effects ((:writes dst size) (:reads src size)) :weak t
  (mem-move dst src size))

(defhook hook-memmove "memmove"
  :family libc :ret :addr :args ((dst :addr) (src :addr) (size :u64))
  :effects ((:writes dst size) (:reads src size)) :weak t)

(defhook hook-memset "memset"
  :family libc :ret :addr :args ((dst :addr) (value :i32) (size :u64))
  :effects ((:writes dst size)) :weak t
  (nn-memset dst value size))
