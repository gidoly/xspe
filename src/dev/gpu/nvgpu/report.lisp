;;;; report.lisp - the report semaphore of the 3D engine and compute (0x6C0 to 0x6C3), and the samples-passed enable.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/maxwell/engines.c (query_get, report_queue, report_run, counter_report)
;;;; and maxwell_3d_regs.h ([SCARLETNX] commit c2057750a376efca3f983cdadb2c5ad6b060ab1f), which are ported from
;;;; Eden (src/video_core/engines/maxwell_3d.cpp, ProcessQueryGet and StampQueryResult):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; The fields are the class header's ([OPENGPUDOC] clb197.h, clb1c0.h; gen/methods.lisp):
;;;; SET_REPORT_SEMAPHORE_A and _B hold the address (bits 39:32, 31:0), _C the payload, and a write of _D runs
;;;; its OPERATION on them:
;;;;
;;;;   RELEASE      the payload is written: one word with STRUCTURE_SIZE ONE_WORD, else four (the payload as
;;;;                64 bits, then the GPU's timestamp *MAXWELL-TICKS* as 64 bits), as the puller's release
;;;;   ACQUIRE      the channel waits until the word at the address is the payload (COMPARISON EQ), or reaches
;;;;                it in a wrapping compare (GE): the puller's wait (puller.lisp, MX-PARK)
;;;;   REPORT_ONLY  REPORT NONE writes the payload as RELEASE does (the hardware does, Eden finds). Another
;;;;                REPORT is a counter of the pipeline (samples passed, invocations, primitives), which the kit
;;;;                does not count: nothing is written, counted (*MX-REPORTS-UNCOUNTED*) and said once.
;;;;                ScarletNX writes made-up counts there, and samples passed from its renderer
;;;;   TRAP         an interrupt to the host: nothing is done, counted (*MX-SKIPPED*) and said once
;;;;
;;;; REDUCTION_ENABLE applies the atomic reduction operation (RED_ADD,
;;;; RED_MIN, RED_MAX, RED_INC, RED_DEC, RED_AND, RED_OR, RED_XOR) with
;;;; REDUCTION_FORMAT (UNSIGNED_32, SIGNED_32) to the 32-bit word at the
;;;; address instead of overwriting it with the raw payload. RELEASE's and
;;;; ACQUIRE's timing bits and FLUSH_DISABLE order the GPU's work: each
;;;; method here is done before the next, so they change nothing. The
;;;; compute class's _D has the same fields; its header names RELEASE and
;;;; TRAP only, and the other two are run as the 3D engine's, as ScarletNX
;;;; does.
;;;;
;;;; An ACQUIRE that a macro sends waits from the end of the macro: the kit runs each macro to its end,
;;;; where ScarletNX stops it at the wait. Said once.
;;;;
;;;; SET_ZPASS_PIXEL_COUNT (0x545) enables the count of samples passed, and CLEAR_REPORT_VALUE (0x54C) clears a
;;;; counter before a REPORT_ONLY of ZPASS_PIXEL_CNT or another counter reads it. The kit keeps no count, so both
;;;; methods only store their values; the report says what is not done.

(in-package :dev.gpu.nvgpu)

(declaim (type (unsigned-byte 64) *mx-reports* *mx-reports-uncounted*))
(defparameter *mx-reports* 0)              ; report semaphore operations done
(defparameter *mx-reports-uncounted* 0)    ; reports of a counter the kit does not count: nothing written

(declaim (notinline mx-query-zpass-p mx-query-zpass mx-query-zpass-clear))

(defun mx-query-zpass-p ()
  "1 when a GPU presenter backs ZPASS_PIXEL_CNT occlusion queries; redefined by src/sys/nx/gpuvk.lisp"
  0)

(defun mx-query-zpass ()
  "read the accumulated ZPASS_PIXEL_CNT sample count; redefined by src/sys/nx/gpuvk.lisp"
  0)

(defun mx-query-zpass-clear ()
  "clear the ZPASS_PIXEL_CNT sample count; redefined by src/sys/nx/gpuvk.lisp"
  nil)

(defun mx-report-reset ()
  "the counts as at power on"
  (setq *mx-reports* 0 *mx-reports-uncounted* 0)
  nil)

(defun mx-sem-write (a lo hi sz)
  "write semaphore at A: SZ=1 one word LO; SZ=2 two words LO/HI; SZ=0 four words (LO, HI, *MAXWELL-TICKS*)"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) lo hi sz))
  (mx-write32 a lo)
  (unless (= sz 1)
    (mx-write32 (+ a 4) hi)
    (when (= sz 0)
      (mx-write32 (+ a 8) (ldb (byte 32 0) *maxwell-ticks*))
      (mx-write32 (+ a 12) (ldb (byte 32 32) *maxwell-ticks*))))
  nil)

(defun mx-report-write (a payload one)
  "the payload at A: one word when ONE is 1, else the payload as 64 bits and the timestamp"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) payload) (type (unsigned-byte 8) one))
  (mx-sem-write a payload 0 one))

(defun mx-sem-reduce (a payload op signed)
  "atomic 32-bit reduction OP (SIGNED non-nil: signed-32) at A with PAYLOAD"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) payload op))
  (let ((old (mx-read32 a)))
    (declare (type (unsigned-byte 32) old))
    (mx-value-case :3d set-report-semaphore-d reduction-op op
      ((red-add) (wrap 32 (+ old payload)))
      ((red-min) (if signed (if (< (sext 32 old) (sext 32 payload)) old payload) (min old payload)))
      ((red-max) (if signed (if (> (sext 32 old) (sext 32 payload)) old payload) (max old payload)))
      ((red-inc) (if (>= old payload) 0 (wrap 32 (+ old 1))))
      ((red-dec) (if (or (= old 0) (> old payload)) payload (- old 1)))
      ((red-and) (logand old payload))
      ((red-or) (logior old payload))
      ((red-xor) (logxor old payload))
      (otherwise payload))))

(defun mx-report-reduce (a payload v)
  "atomic 32-bit reduction at A with PAYLOAD using SET_REPORT_SEMAPHORE_D's REDUCTION_OP and REDUCTION_FORMAT"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) payload v))
  (mx-sem-reduce a payload (mxf :3d set-report-semaphore-d reduction-op v)
                 (mx-is :3d set-report-semaphore-d reduction-format signed-32 v)))

(defun mx-report-semaphore (ch hi lo payload v)
  "SET_REPORT_SEMAPHORE_D's value V on channel CH: the operation on the address HI:LO with PAYLOAD"
  (declare (type (unsigned-byte 32) ch hi lo payload v))
  (let ((a (logior (ash (logand hi #xFF) 32) lo))
        (one (if (mx-is :3d set-report-semaphore-d structure-size one-word v) 1 0))
        (op (mxf :3d set-report-semaphore-d operation v))
        (reduce (mx-is :3d set-report-semaphore-d reduction-enable true v)))
    (declare (type (unsigned-byte 64) a) (type (unsigned-byte 8) one) (type (unsigned-byte 32) op))
    (mx-value-case :3d set-report-semaphore-d operation op
      ((release)
       (mx-flush-targets)
       (setq *mx-reports* (+ *mx-reports* 1))
       (mx-report-write a (if reduce (mx-report-reduce a payload v) payload) one))
      ((acquire)
       (setq *mx-reports* (+ *mx-reports* 1))
       (when (and (= *mx-in-macro* 1) (mx-say-once 25))
         (say 0 "maxwell: a report semaphore acquire in a macro waits from the end of the macro"))
       (mx-park ch +park-semaphore+ a payload
                (if (mx-is :3d set-report-semaphore-d comparison ge v) 1 0) *mx-now*))
      ((report-only)
       (cond ((mx-is :3d set-report-semaphore-d report none v)
              (mx-flush-targets)
              (setq *mx-reports* (+ *mx-reports* 1))
              (mx-report-write a (if reduce (mx-report-reduce a payload v) payload) one))
             ((and (= (mx-query-zpass-p) 1)
                   (or (mx-is :3d set-report-semaphore-d report zpass-pixel-cnt v)
                       (mx-is :3d set-report-semaphore-d report zpass-pixel-cnt64 v)))
              (let* ((cnt (mx-query-zpass))
                     (rlo (ldb (byte 32 0) cnt))
                     (rhi (ldb (byte 32 32) cnt)))
                (declare (type (unsigned-byte 64) cnt) (type (unsigned-byte 32) rlo rhi))
                (setq *mx-reports* (+ *mx-reports* 1))
                (mx-sem-write a (if reduce (mx-report-reduce a rlo v) rlo) rhi one)))
             (t
              (setq *mx-reports-uncounted* (+ *mx-reports-uncounted* 1))
              (when (mx-say-once 26)
                (say 0 "maxwell: report " (udec (mxf :3d set-report-semaphore-d report v))
                     " is a counter the kit does not count: nothing is written")))))
      ((trap)
       (setq *mx-skipped* (+ *mx-skipped* 1))
       (when (mx-say-once 27)
         (say 0 "maxwell: report semaphore trap 0x" (hex v 8) " is not done: nothing is written")))))
  nil)

(defmethod-mx :3d set-report-semaphore-d (ch v i last)
  (mx-report-semaphore ch (reg-3d ch set-report-semaphore-a) (reg-3d ch set-report-semaphore-b)
                       (reg-3d ch set-report-semaphore-c) v))

(defmethod-mx :3d clear-report-value (ch v i last)
  (when (mx-is :3d clear-report-value type zpass-pixel-cnt v)
    (mx-query-zpass-clear))
  nil)

(defun mx-sem-exec (ch hi lo p-lo p-hi op sz red red-op red-signed p64 rep-none rep-code v)
  "GA10F REPORT_SEMAPHORE_EXECUTE on channel CH: OP (0 release, 1 acquire, 2 report-only, 3 trap),
   SZ (0 four words, 1 one word, 2 two words), optional 64-bit payload (P64 != 0 -> P-HI:P-LO) and reduction"
  (declare (type (unsigned-byte 32) ch hi lo p-lo p-hi op sz red red-op rep-code v))
  (let* ((a (logior (ash (logand hi #xFF) 32) lo))
         (hi-w (if (/= p64 0) p-hi 0))
         (wlo (if (/= red 0) (mx-sem-reduce a p-lo red-op red-signed) p-lo)))
    (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) hi-w wlo))
    (case op
      (0 (mx-flush-targets)
         (setq *mx-reports* (+ *mx-reports* 1))
         (mx-sem-write a wlo hi-w sz))
      (1 (setq *mx-reports* (+ *mx-reports* 1))
         (when (and (= *mx-in-macro* 1) (mx-say-once 25))
           (say 0 "maxwell: a report semaphore acquire in a macro waits from the end of the macro"))
         (mx-park ch +park-semaphore+ a p-lo 0 *mx-now*))
      (2 (cond (rep-none
                (mx-flush-targets)
                (setq *mx-reports* (+ *mx-reports* 1))
                (mx-sem-write a wlo hi-w sz))
               ((and (= (mx-query-zpass-p) 1) (or (= rep-code 2) (= rep-code #x15)))
                (let* ((cnt (mx-query-zpass))
                       (rlo (ldb (byte 32 0) cnt))
                       (rhi (ldb (byte 32 32) cnt)))
                  (declare (type (unsigned-byte 64) cnt) (type (unsigned-byte 32) rlo rhi))
                  (setq *mx-reports* (+ *mx-reports* 1))
                  (mx-sem-write a (if (/= red 0) (mx-sem-reduce a rlo red-op red-signed) rlo) rhi sz)))
               (t
                (setq *mx-reports-uncounted* (+ *mx-reports-uncounted* 1))
                (when (mx-say-once 26)
                  (say 0 "maxwell: report " (udec rep-code)
                       " is a counter the kit does not count: nothing is written")))))
      (3 (setq *mx-skipped* (+ *mx-skipped* 1))
         (when (mx-say-once 27)
           (say 0 "maxwell: report semaphore trap 0x" (hex v 8) " is not done: nothing is written")))))
  nil)

(mx-model-case
 (:ga10f
  (defmethod-mx :3d report-semaphore-execute (ch v i last)
    (mx-sem-exec ch
                 (reg-3d ch set-report-semaphore-address-upper)
                 (reg-3d ch set-report-semaphore-address-lower)
                 (reg-3d ch set-report-semaphore-payload-lower)
                 (reg-3d ch set-report-semaphore-payload-upper)
                 (mxf :3d report-semaphore-execute operation v)
                 (mx-value-case :3d report-semaphore-execute structure-size
                                (mxf :3d report-semaphore-execute structure-size v)
                                ((semaphore-four-words) 0)
                                ((semaphore-one-word) 1)
                                ((semaphore-two-words) 2)
                                (otherwise 0))
                 (mxf :3d report-semaphore-execute reduction-enable v)
                 (mxf :3d report-semaphore-execute reduction-op v)
                 (mx-is :3d report-semaphore-execute reduction-format signed v)
                 (mxf :3d report-semaphore-execute payload-size64 v)
                 (mx-is :3d report-semaphore-execute report none v)
                 (mxf :3d report-semaphore-execute report v)
                 v))))
