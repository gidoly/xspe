;;;; nsd.lisp - nn::nsd without an nsd:u session: retail environment "lp1".
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from Eden's src/core/hle/service/sockets/nsd.cpp via ScarletNX's src/nx/nn/nsd.c ([SCARLETNX]).
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project, GPL-3.0-or-later
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project, GPL-2.0-or-later
;;;; *(UNVERIFIED)*

(in-package :os.horizon.nn)

(defconstant +nsd-fqdn+ #x100)
(defconstant +nsd-identifier+ 8)
(defconstant +nsd-lp+ 1)

(declaim (type (simple-array (unsigned-byte 8) (256)) *nsd-tmp*))
(defparameter *nsd-tmp* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))

(defun nsd-resolve-impl (out in)
  "copy NUL-terminated host name at IN into OUT (0x100 bytes), replacing each '%' with \"lp1\" -> 0"
  (declare (type (unsigned-byte 64) out in))
  (if (or (= out 0) (= in 0))
      0
      (let ((len 0) (n 0))
        (declare (type (unsigned-byte 32) len n))
        (loop while (< len +nsd-fqdn+) do
          (let ((ch (wr8 (+ in len))))
            (declare (type (unsigned-byte 8) ch))
            (when (= ch 0) (return))
            (setf (aref *nsd-tmp* len) ch)
            (setq len (+ len 1))))
        (loop for i below len while (< (+ n 1) +nsd-fqdn+) do
          (let ((ch (aref *nsd-tmp* i)))
            (declare (type (unsigned-byte 8) ch))
            (if (/= ch 37)                                             ; '%'
                (progn (ww8 (+ out n) ch) (setq n (+ n 1)))
                (macrolet ((emit (c)
                             `(when (< (+ n 1) +nsd-fqdn+)
                                (ww8 (+ out n) ,c)
                                (setq n (+ n 1)))))
                  (emit 108) (emit 112) (emit 49)))))                  ; "lp1"
        (loop while (< n +nsd-fqdn+) do
          (ww8 (+ out n) 0)
          (setq n (+ n 1)))
        0)))

(defhook nnnsd-resolve "_ZN2nn3nsd7ResolveEPNS0_4FqdnERKS1_"
  :family nn-nsd :ret :u32 :args ((out :addr) (in :addr))
  (nsd-resolve-impl out in))

(defhook nnnsd-resolve-ex "_ZN2nn3nsd9ResolveExEPNS0_4FqdnERKS1_"
  :family nn-nsd :ret :u32 :args ((out :addr) (in :addr))
  (nsd-resolve-impl out in))

(defhook nnnsd-server-environment-type "_ZN2nn3nsd35GetApplicationServerEnvironmentTypeEv"
  :family nn-nsd :ret :u32 :args ()
  +nsd-lp+)

(defhook nnnsd-get-environment-identifier "_ZN2nn3nsd24GetEnvironmentIdentifierEPNS0_21EnvironmentIdentifierE"
  :family nn-nsd :ret :void :args ((out :addr))
  (when (/= out 0)
    (ww8 out 108) (ww8 (+ out 1) 112) (ww8 (+ out 2) 49)              ; "lp1"
    (loop for i from 3 below +nsd-identifier+ do (ww8 (+ out i) 0)))
  nil)
