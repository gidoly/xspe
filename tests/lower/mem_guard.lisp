;;;; mem_guard.lisp - verify host-mem-guard + mem_fault trap-on-read, trap-on-write,
;;;; multi-chunk untouched guards, and fresh uncommitted page commit outside guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(declaim (type u32 *mg-faults* *mg-last-ea*))
(defvar *mg-faults* 0)
(defvar *mg-last-ea* 0)

(define-entry mem-fault "mem_fault" (ea)
  (declare (type u32 ea))
  (setq *mg-faults* (+ *mg-faults* 1)
        *mg-last-ea* ea)
  (cond
    ((and (>= ea #x10000) (< ea #x20000))
     (host-mem-guard #x10000 #x10000 0)
     ;; Simulate GPU landing the authoritative bytes before guest read resumes
     (mem-write 32 #x10000 #x12345678)
     1)
    ((and (>= ea #x20000) (< ea #x30000))
     (host-mem-guard #x20000 #x10000 0)
     1)
    ((and (>= ea #x100000) (< ea #x200000))
     (host-mem-guard #x100000 #x100000 0)
     (mem-write 32 #x180000 #xDEADBEEF)
     1)
    (t 0)))

(define-entry main "main" ()
  (mem-write 32 #x10000 #xAAAAAAAA)
  (mem-write 32 #x20000 #x55555555)
  (let ((g1 (host-mem-guard #x10000 #x10000 1))
        (g2 (host-mem-guard #x20000 #x10000 1))
        ;; Guard a 1 MiB (16 x 64 KiB) completely untouched range
        (g3 (host-mem-guard #x100000 #x100000 1))
        ;; Guard a separate range while accessing a fresh untouched page outside it
        (g4 (host-mem-guard #x300000 #x10000 1)))
    (declare (type s32 g1 g2 g3 g4))
    (let ((v1 (mem-read 32 #x10000)))
      (declare (type u32 v1))
      (mem-write 32 #x20000 #xCAFEBABE)
      (let ((v2 (mem-read 32 #x20000))
            (v3 (mem-read 32 #x180000))
            ;; Fresh untouched page at #x400000 must commit via mem_veh without triggering mem_fault
            (u0 (mem-read 32 #x400000)))
        (declare (type u32 v2 v3 u0))
        (mem-write 32 #x400000 #x13579BDF)
        (let ((u1 (mem-read 32 #x400000)))
          (declare (type u32 u1))
          (host-mem-guard #x300000 #x10000 0)
          (host-write-string "guard ") (host-write-dec g1)
          (host-write-string " ") (host-write-dec g2)
          (host-write-string " ") (host-write-dec g3)
          (host-write-string " ") (host-write-dec g4) (host-newline)
          (host-write-string "read ") (host-write-hex v1 8) (host-newline)
          (host-write-string "write ") (host-write-hex v2 8) (host-newline)
          (host-write-string "read1m ") (host-write-hex v3 8) (host-newline)
          (host-write-string "fresh ") (host-write-hex u0 8)
          (host-write-string " ") (host-write-hex u1 8) (host-newline)
          (host-write-string "faults ") (host-write-udec *mg-faults*) (host-newline))))))
