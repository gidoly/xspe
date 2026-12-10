;;;; compute.lisp - compute (MAXWELL_COMPUTE_B, AMPERE_COMPUTE_B), the inline-to-memory class and the 2D engine: what they act on so far.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/maxwell/compute.c (compute_method,
;;;; kepler_i2m_method), kepler_compute_regs.h, fermi2d.c (fermi2d_method)
;;;; and fermi2d_regs.h ([SCARLETNX]), which are ported from Eden
;;;; (src/video_core/engines/kepler_compute.cpp, kepler_memory.cpp,
;;;; fermi_2d.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; * Compute (0xB1C0, MAXWELL_COMPUTE_B): the upload block (0x60 to 0x6D,
;;;;   upload.lisp). Its cache invalidations (0x87, 0x5A6) only order work,
;;;;   as the 3D engine's do. SEND_SIGNALING_PCAS_B (0xAF) with SCHEDULE
;;;;   launches the description at SEND_PCAS_A (its address >> 8): the QMD
;;;;   (version 1.7, [OPENGPUDOC] clb1c0qmd.h, its fields gen/qmd.lisp's)
;;;;   is read into *MX-QMD*, the launch made from it and the registers
;;;;   (*MX-LAUNCH-...*), and (MX-EVENT CH +MX-EVENT-LAUNCH+) is called, as a
;;;;   draw is (draw.lisp). Nothing runs: the program, its constant buffers
;;;;   and its pools are given, not read. Without SCHEDULE the write only
;;;;   invalidates the descriptor's cache: no launch (counted, said once).
;;;;   ScarletNX launches at each write of 0xAF.
;;;;   The launch: the program at SET_PROGRAM_REGION_A/B plus PROGRAM_OFFSET;
;;;;   the grid (CTA_RASTER_WIDTH, _HEIGHT, _DEPTH) and the block
;;;;   (CTA_THREAD_DIMENSION0 to 2); SHARED_MEMORY_SIZE; the 8 constant
;;;;   buffers that CONSTANT_BUFFER_VALID(i) enables, their ADDR_LOWER/UPPER
;;;;   and SIZE; the texture and sampler pools (SET_TEX_HEADER_POOL_A to _C,
;;;;   SET_TEX_SAMPLER_POOL_A to _C: the address and the largest index);
;;;;   SAMPLER_INDEX (a handle's own sampler, or the texture's); the constant
;;;;   buffer that bound textures' handles come from (SET_BINDLESS_TEXTURE).
;;;;   ScarletNX reads CTA_RASTER_WIDTH as 31 bits and the pools' address
;;;;   and limit words whole; here each is the header's field. The report
;;;;   semaphore (0x6C0 to 0x6C3) is the 3D engine's (report.lisp).
;;;; * The GA10F's compute (0xC7C0, AMPERE_COMPUTE_B, model/ga10f.lisp): its
;;;;   QMD is version 3.0 ([OPENGPUDOC] clc7c0qmd.h, gen/qmd3.lisp), with the
;;;;   program at its own address (PROGRAM_ADDRESS_LOWER/UPPER: the class has
;;;;   no program region) and each constant buffer's size in units of 16
;;;;   bytes (CONSTANT_BUFFER_SIZE_SHIFTED4). SEND_SIGNALING_PCAS2_B (0xB0)
;;;;   takes an action on the QMD at SEND_PCAS_A ([SCARLETNX]
;;;;   docs/platforms/nx/ounce.md, "Compute QMDs", and [OPENGPUDOC] clc7c0.h):
;;;;   NOP (0) does nothing; SCHEDULE (2), INVALIDATE_COPY_SCHEDULE (3),
;;;;   PREFETCH_SCHEDULE (9) and INVALIDATE_PREFETCH_COPY_SCHEDULE (0xA)
;;;;   launch it as above (no QMD or prefetch cache is kept: each reads the
;;;;   QMD in memory); DECREMENT_DEPENDENCE (7) and INCREMENT_DEPENDENCE (0xC)
;;;;   take one from or add one to its DEPENDENCE_COUNTER (word 4, bits 14 to 29)
;;;;   in memory. A decrement of 0 and an increment of the largest value are
;;;;   refused (counted, said once) and the counter stays: what the hardware
;;;;   does there is not known (HYPOTHESIS). A QMD's counter does not hold
;;;;   its launch back, and no QMD acts on its dependents (DEPENDENT_QMD0 and
;;;;   1) when it ends: the launch runs nothing yet. The other actions are
;;;;   counted and named once (*MX-PCAS-UNRUN*).
;;;; * The inline-to-memory class (0xA140): its 0x80 registers and the
;;;;   upload block.
;;;; * The 2D engine (0x902D): its 0x400 registers. The blit that
;;;;   PIXELS_FROM_MEMORY_SRC_Y0_INT (0x237) starts is blit.lisp's.

(in-package :isa.sm53)

(defmethod-mx :compute launch-dma (ch v i last)
  (mx-i2m-launch ch 1 (reg-comp ch line-length-in) (reg-comp ch line-count) (reg-comp ch offset-out-upper)
                 (reg-comp ch offset-out) (reg-comp ch pitch-out) v))
(defmethod-mx :compute load-inline-data (ch v i last)
  (mx-i2m-data ch v))
(defmethod-mx :compute set-report-semaphore-d (ch v i last)
  (mx-report-semaphore ch (reg-comp ch set-report-semaphore-a) (reg-comp ch set-report-semaphore-b)
                       (reg-comp ch set-report-semaphore-c) v))

;;; ---- the launch ---------------------------------------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 32) (64)) *mx-qmd*)
         (type (simple-array (unsigned-byte 32) (3)) *mx-launch-grid* *mx-launch-block*)
         (type (simple-array (unsigned-byte 64) (8)) *mx-launch-cb-addr*)
         (type (simple-array (unsigned-byte 32) (8)) *mx-launch-cb-size*)
         (type (unsigned-byte 64) *mx-launch-code* *mx-launch-tex-pool* *mx-launch-smp-pool* *mx-launches*
               *mx-launch-unscheduled*)
         (type (unsigned-byte 32) *mx-launch-shared* *mx-launch-cb-on* *mx-launch-tex-max* *mx-launch-smp-max*
               *mx-launch-smp-mode* *mx-launch-tex-bank*))
(defparameter *mx-qmd* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)) ; QMD 1.7, 3.0: 256 bytes
(defparameter *mx-launch-code* 0)       ; the program's GPU address
(defparameter *mx-launch-grid* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0))  ; blocks
(defparameter *mx-launch-block* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0)) ; threads
(defparameter *mx-launch-shared* 0)     ; shared memory bytes
(defparameter *mx-launch-cb-on* 0)      ; bit i: constant buffer i bound
(defparameter *mx-launch-cb-addr* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-launch-cb-size* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-launch-tex-pool* 0)   ; the texture headers' GPU address
(defparameter *mx-launch-smp-pool* 0)   ; the samplers'
(defparameter *mx-launch-tex-max* 0)    ; the largest index of each
(defparameter *mx-launch-smp-max* 0)
(defparameter *mx-launch-smp-mode* 0)   ; SAMPLER_INDEX: 0 a handle's own sampler, 1 the texture's
(defparameter *mx-launch-tex-bank* 0)   ; the constant buffer of bound textures' handles
(defparameter *mx-launches* 0)          ; launches given
(defparameter *mx-launch-unscheduled* 0) ; SEND_SIGNALING_PCAS_B writes without SCHEDULE

(defun mx-launch (ch)
  "the launch of the QMD that channel CH's SEND_PCAS_A names: the launch record, then the event"
  (declare (type (unsigned-byte 32) ch))
  (let ((at (ash (mxf :compute send-pcas-a qmd-address-shifted8 (reg-comp ch send-pcas-a)) 8)) (q *mx-qmd*))
    (declare (type (unsigned-byte 64) at))
    (dotimes (k 64) (setf (aref q k) (mx-read32 (+ at (* 4 k)))))
    (setq *mx-launch-code* (mx-model-case
                            (:ga10f (mx-addr (mxq q program-address-upper) (mxq q program-address-lower)))
                            (t (wrap 64 (+ (mx-addr (reg-comp ch set-program-region-a)
                                                    (reg-comp ch set-program-region-b))
                                           (mxq q program-offset)))))
          *mx-launch-shared* (mxq q shared-memory-size)
          *mx-launch-cb-on* 0
          *mx-launch-tex-pool* (mx-addr (reg-comp ch set-tex-header-pool-a) (reg-comp ch set-tex-header-pool-b))
          *mx-launch-smp-pool* (mx-addr (reg-comp ch set-tex-sampler-pool-a) (reg-comp ch set-tex-sampler-pool-b))
          *mx-launch-tex-max* (mxf :compute set-tex-header-pool-c maximum-index (reg-comp ch set-tex-header-pool-c))
          *mx-launch-smp-max* (mxf :compute set-tex-sampler-pool-c maximum-index (reg-comp ch set-tex-sampler-pool-c))
          *mx-launch-smp-mode* (mxq q sampler-index)
          *mx-launch-tex-bank* (mxf :compute set-bindless-texture constant-buffer-slot-select
                                    (reg-comp ch set-bindless-texture)))
    (setf (aref *mx-launch-grid* 0) (mxq q cta-raster-width) (aref *mx-launch-grid* 1) (mxq q cta-raster-height)
          (aref *mx-launch-grid* 2) (mxq q cta-raster-depth)
          (aref *mx-launch-block* 0) (mxq q cta-thread-dimension0)
          (aref *mx-launch-block* 1) (mxq q cta-thread-dimension1)
          (aref *mx-launch-block* 2) (mxq q cta-thread-dimension2))
    (dotimes (i 8)
      (let ((on (mxq q constant-buffer-valid i)))
        (declare (type (unsigned-byte 32) on))
        (setq *mx-launch-cb-on* (logior *mx-launch-cb-on* (ash on i)))
        (setf (aref *mx-launch-cb-addr* i) (if (= on 1) (mx-addr (mxq q constant-buffer-addr-upper i)
                                                                 (mxq q constant-buffer-addr-lower i))
                                               0)
              (aref *mx-launch-cb-size* i) (if (= on 1)
                                                   (mx-model-case (:ga10f (ash (mxq q constant-buffer-size-shifted4 i) 4))
                                                                  (t (mxq q constant-buffer-size i)))
                                                   0))))
    (setq *mx-launches* (+ *mx-launches* 1))
    (mx-event ch +mx-event-launch+))
  nil)

(defmethod-mx :compute send-signaling-pcas-b (ch v i last)
  (if (mx-is :compute send-signaling-pcas-b schedule true v)
      (mx-launch ch)
      (progn (setq *mx-launch-unscheduled* (+ *mx-launch-unscheduled* 1))
             (when (mx-say-once 45)
               (say 0 "maxwell: a SEND_SIGNALING_PCAS_B without SCHEDULE only invalidates: no launch")))))

;;; SEND_SIGNALING_PCAS2_B (the GA10F's): an action on the QMD at SEND_PCAS_A

(declaim (type (unsigned-byte 64) *mx-pcas-unrun* *mx-dep-refused*))
(defparameter *mx-pcas-unrun* 0)        ; PCAS2 actions not described (each named once)
(defparameter *mx-dep-refused* 0)       ; dependence counter changes refused: a decrement of 0, an increment past it

(mx-model-case
 (:ga10f
  (defun mx-qmd-dependence (ch up)
    "the dependence counter of the QMD at channel CH's SEND_PCAS_A, one up (UP 1) or down (UP 0), in memory"
    (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) up))
    (let* ((at (+ (ash (mxf :compute send-pcas-a qmd-address-shifted8 (reg-comp ch send-pcas-a)) 8)
                  (* 4 (mxq-word dependence-counter))))
           (word (mx-read32 at))
           (n (mxq-in dependence-counter word)))
      (declare (type (unsigned-byte 64) at) (type (unsigned-byte 32) word n))
      (if (if (= up 1) (= n (mxq-max dependence-counter)) (= n 0))
          (progn (setq *mx-dep-refused* (+ *mx-dep-refused* 1))
                 (when (mx-say-once 18)
                   (say 0 "maxwell: a QMD's dependence counter would go past its field: it stays")))
          (mx-write32 at (mxq-with dependence-counter (if (= up 1) (+ n 1) (- n 1)) word))))
    nil)

  (defmethod-mx :compute send-signaling-pcas2-b (ch v i last)
    (mx-value-case :compute send-signaling-pcas2-b pcas-action (mxf :compute send-signaling-pcas2-b pcas-action v)
      ((nop) nil)
      ((schedule invalidate-copy-schedule prefetch-schedule invalidate-prefetch-copy-schedule) (mx-launch ch))
      ((decrement-dependence) (mx-qmd-dependence ch 0))
      ((increment-dependence) (mx-qmd-dependence ch 1))
      (otherwise
       (setq *mx-pcas-unrun* (+ *mx-pcas-unrun* 1))
       (when (mx-say-once 19)
         (say 0 "maxwell: SEND_SIGNALING_PCAS2_B's action " (udec (logand v 15))
              " is not described yet: it and the other such actions are counted")))))))

(defun mx-launch-reset ()
  "the launches' counts as at power on (maxwell-reset)"
  (setq *mx-launches* 0 *mx-launch-unscheduled* 0 *mx-pcas-unrun* 0 *mx-dep-refused* 0)
  nil)

(defmethod-mx :i2m launch-dma (ch v i last)
  (mx-i2m-launch ch 2 (reg-i2m ch line-length-in) (reg-i2m ch line-count) (reg-i2m ch offset-out-upper)
                 (reg-i2m ch offset-out) (reg-i2m ch pitch-out) v))
(defmethod-mx :i2m load-inline-data (ch v i last)
  (mx-i2m-data ch v))

