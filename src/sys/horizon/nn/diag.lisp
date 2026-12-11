;;;; diag.lisp - nn::diag's abort logging before the guest's own VAbortImpl stops the program.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/diag.c and its diag.hook's diag family ([SCARLETNX]).
;;;;
;;;; Logs the condition, function, file, line, Result (when given), and
;;;; format string passed to nn::diag::detail::VAbortImpl, then runs the
;;;; function's own code so the program aborts identically. UNVERIFIED.

(in-package :sys.horizon.nn)

(defun diag-write-digits4 (v)
  (declare (type (unsigned-byte 32) v))
  (let ((n (mod v 10000)))
    (declare (type (unsigned-byte 32) n))
    (host-write-udec (floor n 1000))
    (host-write-udec (mod (floor n 100) 10))
    (host-write-udec (mod (floor n 10) 10))
    (host-write-udec (mod n 10)))
  nil)

(defun diag-write-text (a limit)
  "write printable ASCII from NUL-terminated guest string A (at most LIMIT - 1 bytes), or none for 0"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) limit))
  (if (= a 0)
      (host-write-string "none")
      (let ((top *stage-top*) (n 0) (cap (if (> limit 1) (- limit 1) 0)))
        (declare (type u64 top) (type (unsigned-byte 32) n cap))
        (loop while (and (< n cap) (/= (wr8 (+ a n)) 0)) do (setq n (+ n 1)))
        (let ((buf (stage-alloc (max n 1))))
          (declare (type u64 buf))
          (when (and (/= buf 0) (> n 0))
            (dotimes (i n)
              (let ((b (wr8 (+ a i))))
                (declare (type (unsigned-byte 8) b))
                (mem-write 8 (+ buf i) (if (and (>= b 32) (< b 127)) b 63))))
            (host-write-bytes buf n)))
        (setq *stage-top* top)))
  nil)

(defhook diag-abort "_ZN2nn4diag6detail10VAbortImplEPKcS3_S3_iPKNS_6ResultEPKNS_2os17UserExceptionInfoES3_RSt9__va_list"
  :family diag :ret :void
  :args ((condition :addr) (function :addr) (file :addr) (line :i32) (result :addr) (exception :addr)
         (format :addr) (args :addr))
  (when (>= *fmt-verbose* 1)
    (host-write-string "nn::diag abort: \"")
    (diag-write-text condition 160)
    (host-write-string "\" failed in ")
    (diag-write-text function 160)
    (host-write-string " (")
    (diag-write-text file 200)
    (host-write-string ", line ")
    (host-write-dec line)
    (host-write-string ") with ")
    (if (= result 0)
        (host-write-string "no result")
        (let ((r (wr32 result)))
          (declare (type (unsigned-byte 32) r))
          (host-write-string "result 0x")
          (host-write-hex r 1)
          (host-write-string " (error ")
          (diag-write-digits4 (+ 2000 (logand r #x1FF)))
          (host-write-string "-")
          (diag-write-digits4 (logand (ash r -9) #x1FFF))
          (host-write-string ")")))
    (host-write-string ", message format \"")
    (diag-write-text format 200)
    (host-write-string "\"")
    (host-newline))
  (hook-original cpu))
