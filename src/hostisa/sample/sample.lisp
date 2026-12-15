;;;; sample.lisp - instructional host-only binding: wire layout + DEFHOST thunks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a host-only OS/driver/windowing/submission binding
;;;; in src/hostisa/<binding>/:
;;;;   - STRICT BOUNDARY: src/hostisa/ is ONLY for host-only bindings that are
;;;;     NEVER guest ISAs. Any ISA that can ever act as a guest belongs in src/isa/.
;;;;   - Describe C ABI wire structs declaratively via core's DEFKMD-STRUCT.
;;;;   - Declare host boundary thunks via DEFHOST with a pure-Lisp reference body.
;;;;   - In src/hostisa/<option>/<host>.lisp, pair the host option with DEFHOSTISA /
;;;;     DEFHOSTCMD (see docs/hostisa.md and src/isel/hostisa.lisp) for frame scheduling.

(in-package :hostisa.sample)

;; Host-only C ABI wire struct (LP64 offsets computed by core:kmd)
(defkmd-struct sample_submit_args
  (queue :u32)
  (flags :u32)
  (fence_value :u64))

(defparameter *sample-host-seq* 0)

(defhost host-sample-submit ((queue u32) (flags u32)) u64
  "Reference implementation of a host-only queue submission thunk."
  (declare (ignore queue flags))
  (setq *sample-host-seq* (+ *sample-host-seq* 1))
  *sample-host-seq*)

(defhost host-sample-wait ((seq u64)) u32
  "Reference implementation of a host-only completion wait thunk."
  (if (<= seq *sample-host-seq*) 0 1))

(defun sample-host-submit (queue flags)
  "Submit work to the host-only driver binding and return the fence token."
  (declare (type u32 queue flags))
  (host-sample-submit queue flags))

(defun sample-host-wait (seq)
  "Wait for fence token SEQ on the host-only binding (0 = signaled)."
  (declare (type u64 seq))
  (host-sample-wait seq))

(defun sample-host-last-seq ()
  "Return the latest reference fence sequence number (struct size check via kmd-sizeof)."
  (declare (ignore))
  (let ((sz (kmd-sizeof sample_submit_args)))
    (declare (type u32 sz) (ignore sz))
    *sample-host-seq*))
