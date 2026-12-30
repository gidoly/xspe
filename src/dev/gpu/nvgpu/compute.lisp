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
;;;;   does there is not known (HYPOTHESIS). A QMD scheduled with a non-zero
;;;;   DEPENDENCE_COUNTER waits until DECREMENT_DEPENDENCE drops it to 0, then
;;;;   launches and runs its enabled semaphore releases (RELEASE0 to 2) and
;;;;   dependent QMD actions (DEPENDENT_QMD0 and 1 on DEPENDENT_QMD0_POINTER).
;;;;   The launch still runs no shader code yet. The other actions are counted
;;;;   and named once (*MX-PCAS-UNRUN*).
;;;; * The inline-to-memory class (0xA140): its 0x80 registers and the
;;;;   upload block.
;;;; * The 2D engine (0x902D): its 0x400 registers. The blit that
;;;;   PIXELS_FROM_MEMORY_SRC_Y0_INT (0x237) starts is blit.lisp's.

(in-package :dev.gpu.nvgpu)

(defmethod-mx :compute launch-dma (ch v i last)
  (mx-i2m-launch ch 1 (reg-comp ch line-length-in) (reg-comp ch line-count) (reg-comp ch offset-out-upper)
                 (reg-comp ch offset-out) (reg-comp ch pitch-out) v))
(defmethod-mx :compute load-inline-data (ch v i last)
  (mx-i2m-data ch v))
(defmethod-mx :compute set-report-semaphore-d (ch v i last)
  (mx-report-semaphore ch (reg-comp ch set-report-semaphore-a) (reg-comp ch set-report-semaphore-b)
                       (reg-comp ch set-report-semaphore-c) v))
(defmethod-mx :compute invalidate-shader-caches-no-wfi (ch v i last)
  (declare (ignore ch i last))
  (when (/= (mxf :compute invalidate-shader-caches-no-wfi instruction v) 0)
    (mx-invalidate-shader-cache))
  nil)
(defmethod-mx :compute invalidate-shader-caches (ch v i last)
  (declare (ignore ch i last))
  (when (/= (mxf :compute invalidate-shader-caches instruction v) 0)
    (mx-invalidate-shader-cache))
  nil)

(mx-model-case
 (:ga10f
  ;; GA10F compute root-table push constants: clc7c0.h names 0x141/0x142 SET_FALCON01/02 while Ounce NVN
  ;; PushComputeConstants emits SET_ROOT_TABLE_SELECTOR (0x141) and LOAD_ROOT_TABLE (0x142) on compute
  ;; (UNVERIFIED on retail hardware).
  (defmethod-mx :compute set-falcon01 (ch v i last)
    (mx-root-select ch 1 v))
  (defmethod-mx :compute set-falcon02 (ch v i last)
    (mx-root-load ch 1 v))
  (defmethod-mx :compute report-semaphore-execute (ch v i last)
    (mx-sem-exec ch
                 (reg-comp ch set-report-semaphore-address-upper)
                 (reg-comp ch set-report-semaphore-address-lower)
                 (reg-comp ch set-report-semaphore-payload-lower)
                 (reg-comp ch set-report-semaphore-payload-upper)
                 (mxf :compute report-semaphore-execute operation v)
                 (mx-value-case :compute report-semaphore-execute structure-size
                                (mxf :compute report-semaphore-execute structure-size v)
                                ((semaphore-four-words) 0)
                                ((semaphore-one-word) 1)
                                ((semaphore-two-words) 2)
                                (otherwise 0))
                 (mxf :compute report-semaphore-execute reduction-enable v)
                 (mxf :compute report-semaphore-execute reduction-op v)
                 (mx-is :compute report-semaphore-execute reduction-format signed v)
                 (mxf :compute report-semaphore-execute payload-size64 v)
                 t 0 v))))

;;; ---- the launch ---------------------------------------------------------------------------------------------------

(defconstant +mx-qmd-waits+ 256)
;; Ounce 0xC9 compute packed c[0] (kind 1, control section +0xA8..+0xBB; UNVERIFIED on retail hardware,
;; derived from ScarletNX docs/platforms/nx/ounce.md and src/nx/gpu/nvn/nvn_draw.c c0_packed).
(defconstant +mx-c0-rec-bytes+ 20)
(defconstant +mx-c0-max-bytes+ #x870)
(defconstant +mx-c0-max-words+ 540)
(declaim (type (simple-array (unsigned-byte 32) (64)) *mx-qmd*)
         (type (simple-array (unsigned-byte 32) (3)) *mx-launch-grid* *mx-launch-block*)
         (type (simple-array (unsigned-byte 64) (8)) *mx-launch-cb-addr*)
         (type (simple-array (unsigned-byte 32) (8)) *mx-launch-cb-size*)
         (type (simple-array (unsigned-byte 32) (256)) *mx-qmd-wait-ch*)
         (type (simple-array (unsigned-byte 64) (256)) *mx-qmd-wait-at*)
         (type (simple-array (unsigned-byte 8) (2560)) *mx-c0-rec*)
         (type (simple-array (unsigned-byte 64) (128)) *mx-c0-dst*)
         (type (simple-array (unsigned-byte 32) (540)) *mx-launch-c0*)
         (type (unsigned-byte 64) *mx-launch-code* *mx-launch-indirect-addr* *mx-launches* *mx-launch-unscheduled*)
         (type (unsigned-byte 32) *mx-launch-shared* *mx-launch-cb-on* *mx-launch-tex-bank* *mx-qmd-wait-n* *mx-launch-c0-size*))
(defparameter *mx-qmd* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)) ; QMD 1.7, 3.0: 256 bytes
(defparameter *mx-qmd-wait-n* 0)
(defparameter *mx-qmd-wait-ch* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-qmd-wait-at* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-c0-rec* (make-array 2560 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-c0-dst* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-launch-c0* (make-array 540 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-launch-c0-size* 0)
(defparameter *mx-launch-code* 0)       ; the program's GPU address
(defparameter *mx-launch-indirect-addr* 0) ; non-zero: GPU VA of 12-byte {gx, gy, gz} indirect compute args
(defparameter *mx-launch-grid* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0))  ; blocks
(defparameter *mx-launch-block* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0)) ; threads
(defparameter *mx-launch-shared* 0)     ; shared memory bytes
(defparameter *mx-launch-cb-on* 0)      ; bit i: constant buffer i bound
(defparameter *mx-launch-cb-addr* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-launch-cb-size* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-launch-tex-bank* 0)   ; the constant buffer of bound textures' handles
(defparameter *mx-launches* 0)          ; launches given
(defparameter *mx-launch-unscheduled* 0) ; SEND_SIGNALING_PCAS_B writes without SCHEDULE

(defun mx-qmd-wait-find (at)
  "index of pending QMD at GPU address AT, or +MX-QMD-WAITS+ when absent"
  (declare (type (unsigned-byte 64) at))
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop
      (when (>= i *mx-qmd-wait-n*) (return +mx-qmd-waits+))
      (when (= (aref *mx-qmd-wait-at* i) at) (return i))
      (setq i (+ i 1)))))

(defun mx-qmd-wait-drop (idx)
  "remove entry IDX from the pending QMD table, preserving FIFO order"
  (declare (type (unsigned-byte 32) idx))
  (let ((n (- *mx-qmd-wait-n* 1)))
    (declare (type (unsigned-byte 32) n))
    (dotimes (k (- n idx))
      (let ((i (+ idx k)))
        (declare (type (unsigned-byte 32) i))
        (setf (aref *mx-qmd-wait-ch* i) (aref *mx-qmd-wait-ch* (+ i 1))
              (aref *mx-qmd-wait-at* i) (aref *mx-qmd-wait-at* (+ i 1)))))
    (setq *mx-qmd-wait-n* n))
  nil)

(defun mx-qmd-wait-add (ch at)
  "record channel CH's QMD at GPU address AT as waiting on its dependence counter"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) at))
  (when (and (= (mx-qmd-wait-find at) +mx-qmd-waits+) (< *mx-qmd-wait-n* +mx-qmd-waits+))
    (setf (aref *mx-qmd-wait-ch* *mx-qmd-wait-n*) ch
          (aref *mx-qmd-wait-at* *mx-qmd-wait-n*) at)
    (setq *mx-qmd-wait-n* (+ *mx-qmd-wait-n* 1)))
  nil)

(defun mx-compute-clear-c0rec (ch)
  "clear channel CH's Ounce 0xC9 compute c[0] record and packed destination address"
  (declare (type (unsigned-byte 32) ch))
  (when (< ch +channels+)
    (let ((base (* ch +mx-c0-rec-bytes+)))
      (declare (type (unsigned-byte 32) base))
      (dotimes (i +mx-c0-rec-bytes+)
        (setf (aref *mx-c0-rec* (+ base i)) 0)))
    (setf (aref *mx-c0-dst* ch) 0))
  nil)

(defun mx-compute-set-c0rec-byte (ch idx val)
  "set byte IDX (0..19) of channel CH's Ounce 0xC9 compute c[0] record (+0xA8..+0xBB)"
  (declare (type (unsigned-byte 32) ch idx) (type (unsigned-byte 8) val))
  (when (and (< ch +channels+) (< idx +mx-c0-rec-bytes+))
    (setf (aref *mx-c0-rec* (+ (* ch +mx-c0-rec-bytes+) idx)) val))
  nil)

(defun mx-compute-c0rec-byte (ch idx)
  "read byte IDX (0..19) of channel CH's Ounce 0xC9 compute c[0] record (+0xA8..+0xBB)"
  (declare (type (unsigned-byte 32) ch idx))
  (if (and (< ch +channels+) (< idx +mx-c0-rec-bytes+))
      (aref *mx-c0-rec* (+ (* ch +mx-c0-rec-bytes+) idx))
      0))

(defun mx-compute-set-c0-dst (ch dst)
  "set optional GPU destination address DST for channel CH's packed c[0] buffer (0 = staging array only)"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) dst))
  (when (< ch +channels+)
    (setf (aref *mx-c0-dst* ch) dst))
  nil)

(defun mx-launch-c0-word (idx)
  "read u32 word IDX (0..539) of the latest launch's packed c[0] buffer"
  (declare (type (unsigned-byte 32) idx))
  (if (< idx +mx-c0-max-words+)
      (aref *mx-launch-c0* idx)
      0))

(defun mx-pack-c0 (ch gx gy gz bank0-gpu bank2-gpu dst-gpu)
  "pack Ounce 0xC9 kind-1 compute c[0] (+0xA8..+0xBB) for channel CH into *MX-LAUNCH-C0* (and DST-GPU when non-zero) -> bytes (UNVERIFIED)"
  (declare (type (unsigned-byte 32) ch gx gy gz)
           (type (unsigned-byte 64) bank0-gpu bank2-gpu dst-gpu))
  (when (/= (mx-compute-c0rec-byte ch 0) 1)
    (return-from mx-pack-c0 0))
  (dotimes (i +mx-c0-max-words+)
    (setf (aref *mx-launch-c0* i) 0))
  (let* ((lo (the (unsigned-byte 32) (mx-compute-c0rec-byte ch 18)))
         (hi (the (unsigned-byte 32) (mx-compute-c0rec-byte ch 19)))
         (raw-sz (logior lo (ash hi 8)))
         (total (logand (+ raw-sz 15) (lognot 15)))
         (at #x10))
    (declare (type (unsigned-byte 32) lo hi raw-sz total at))
    ;; header: 16-byte-rounded size + grid dimensions (gx, gy, gz)
    (setf (aref *mx-launch-c0* 0) total
          (aref *mx-launch-c0* 1) gx
          (aref *mx-launch-c0* 2) gy
          (aref *mx-launch-c0* 3) gz)
    ;; 8 compute root tables (push constants), each padded to 16 bytes
    (dotimes (k +mx-root-tables+)
      (let ((n (the (unsigned-byte 32) (mx-compute-c0rec-byte ch (+ 1 k)))))
        (declare (type (unsigned-byte 32) n))
        (dotimes (w (min n +mx-root-words+))
          (let ((off (+ at (ash w 2))))
            (declare (type (unsigned-byte 32) off))
            (when (<= (+ off 4) +mx-c0-max-bytes+)
              (setf (aref *mx-launch-c0* (ash off -2)) (mx-root-word ch 1 k w)))))
        (setq at (+ at (logand (+ (ash n 2) 15) (lognot 15))))))
    ;; uniform buffers (bank 0 +0x210), then storage buffers (bank 0 +0x310): {lo, hi, size, 0}
    (dotimes (kind 2)
      (let ((cnt (min (logand (the (unsigned-byte 32) (mx-compute-c0rec-byte ch (+ 9 kind))) #x3F) 16))
            (base (if (= kind 0) #x210 #x310)))
        (declare (type (unsigned-byte 32) cnt base))
        (dotimes (i cnt)
          (when (<= (+ at 16) +mx-c0-max-bytes+)
            (when (/= bank0-gpu 0)
              (let ((src (+ bank0-gpu base (ash i 4)))
                    (wi (ash at -2)))
                (declare (type (unsigned-byte 64) src) (type (unsigned-byte 32) wi))
                (setf (aref *mx-launch-c0* wi) (mx-read32 src)
                      (aref *mx-launch-c0* (+ wi 1)) (mx-read32 (+ src 4))
                      (aref *mx-launch-c0* (+ wi 2)) (mx-read32 (+ src 8))
                      (aref *mx-launch-c0* (+ wi 3)) 0))))
          (setq at (+ at 16)))))
    ;; 5 handle lists: combined tex (#x20), sep tex (#x168), sep samp (#x568), image (#x120), addr (0)
    (dotimes (l 5)
      (let ((cnt (the (unsigned-byte 32) (mx-compute-c0rec-byte ch (+ 11 l))))
            (hbase (case l (0 #x20) (1 #x168) (2 #x568) (3 #x120) (otherwise 0))))
        (declare (type (unsigned-byte 32) cnt hbase))
        (dotimes (i cnt)
          (when (<= (+ at 8) +mx-c0-max-bytes+)
            (when (and (/= hbase 0) (/= bank2-gpu 0) (<= (+ hbase (ash i 3) 4) #xA00))
              (let ((wi (ash at -2)))
                (declare (type (unsigned-byte 32) wi))
                (setf (aref *mx-launch-c0* wi) (mx-read32 (+ bank2-gpu hbase (ash i 3)))
                      (aref *mx-launch-c0* (+ wi 1)) 0))))
          (setq at (+ at 8)))))
    (let* ((bytes (min (max total at) +mx-c0-max-bytes+))
           (words (ash (+ bytes 3) -2)))
      (declare (type (unsigned-byte 32) bytes words))
      (when (/= dst-gpu 0)
        (dotimes (w words)
          (mx-write32 (+ dst-gpu (ash w 2)) (aref *mx-launch-c0* w))))
      bytes)))

(defun mx-launch-channel-reset (ch)
  "drop any pending QMDs and Ounce packed c[0] state belonging to channel CH (mx-channel-reset)"
  (declare (type (unsigned-byte 32) ch))
  (mx-compute-clear-c0rec ch)
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop
      (when (>= i *mx-qmd-wait-n*) (return))
      (if (= (aref *mx-qmd-wait-ch* i) ch)
          (mx-qmd-wait-drop i)
          (setq i (+ i 1)))))
  nil)

(declaim (notinline mx-qmd-schedule mx-qmd-dep-at))

(mx-model-case
 (:ga10f
  (defun mx-qmd-complete (ch q)
    "run QMD Q's enabled semaphore releases (RELEASE0 to 2) and dependent QMD actions (DEPENDENT_QMD0 and 1)"
    (declare (type (unsigned-byte 32) ch) (type (simple-array (unsigned-byte 32) (64)) q))
    (macrolet ((rel (k)
                 (flet ((sym (s) (intern (format nil "RELEASE~D-~A" k s) :dev.gpu.nvgpu)))
                   `(when (= (mxq q ,(sym "ENABLE")) 1)
                      (let* ((a (logior (ash (logand (mxq q ,(sym "ADDRESS-UPPER")) #xFF) 32)
                                        (mxq q ,(sym "ADDRESS-LOWER"))))
                             (lo (mxq q ,(sym "PAYLOAD-LOWER")))
                             (hi (if (= (mxq q ,(sym "PAYLOAD64B")) 1) (mxq q ,(sym "PAYLOAD-UPPER")) 0))
                             (sz (mxq q ,(sym "STRUCTURE-SIZE")))
                             (val (if (= (mxq q ,(sym "REDUCTION-ENABLE")) 1)
                                      (mx-sem-reduce a lo (mxq q ,(sym "REDUCTION-OP"))
                                                     (= (mxq q ,(sym "REDUCTION-FORMAT"))
                                                        (mxqv ,(sym "REDUCTION-FORMAT") signed)))
                                      lo)))
                        (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) lo hi sz val))
                        (mx-zpass-flush)
                        (mx-i2m-flush-all)
                        (unless (and (= (mxq q ,(sym "REDUCTION-ENABLE")) 0)
                                     (or (= sz 0) (= sz 1))
                                     (= (mx-syncpt-shim-find a) +no-syncpt+)
                                     (/= (mx-try-gpu-semaphore a val hi (if (= sz 0) 1 0)) 0))
                          (mx-flush-targets)
                          (mx-sem-write a val hi sz)))))))
      (rel 0) (rel 1) (rel 2))
    ;; Save dependent fields before actions re-enter *mx-qmd*.
    (let ((dep-at (ash (mxq q dependent-qmd0-pointer) 8))
          (en0 (mxq q dependent-qmd0-enable))
          (act0 (mxq q dependent-qmd0-action))
          (en1 (mxq q dependent-qmd1-enable))
          (act1 (mxq q dependent-qmd1-action)))
      (declare (type (unsigned-byte 64) dep-at) (type (unsigned-byte 32) en0 act0 en1 act1))
      (flet ((run-dep (en act)
               (declare (type (unsigned-byte 32) en act))
               (when (= en 1)
                 (cond ((or (= act (mxqv dependent-qmd0-action qmd-schedule))
                            (= act (mxqv dependent-qmd0-action qmd-invalidate-copy-schedule)))
                        (mx-qmd-schedule ch dep-at))
                       ((= act (mxqv dependent-qmd0-action qmd-decrement-dependence))
                        (mx-qmd-dep-at ch dep-at 0))))))
        (run-dep en0 act0)
        (run-dep en1 act1)))
    nil)))

(defun mx-launch-at (ch at)
  "launch the QMD at GPU address AT on channel CH: record, event, and on GA10F completion actions"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) at))
  (let ((q *mx-qmd*))
    (dotimes (k 64) (setf (aref q k) (mx-read32 (+ at (* 4 k)))))
    (let ((old-tp *mx-launch-tex-pool*) (old-sp *mx-launch-smp-pool*)
          (old-tm *mx-launch-tex-max*) (old-sm *mx-launch-smp-max*)
          (old-md *mx-launch-smp-mode*))
      (declare (type (unsigned-byte 64) old-tp old-sp) (type (unsigned-byte 32) old-tm old-sm old-md))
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
      (mx-tic-tsc-pool-note *mx-launch-tex-pool* *mx-launch-tex-max*)
      (mx-tic-tsc-pool-note *mx-launch-smp-pool* *mx-launch-smp-max*)
      (when (or (/= *mx-launch-tex-pool* old-tp) (/= *mx-launch-smp-pool* old-sp)
                (/= *mx-launch-tex-max* old-tm) (/= *mx-launch-smp-max* old-sm)
                (/= *mx-launch-smp-mode* old-md)
                (/= (mxq q invalidate-texture-header-cache) 0)
                (/= (mxq q invalidate-texture-sampler-cache) 0))
        (mx-tex-units-forget 0)))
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
    (setq *mx-launches* (+ *mx-launches* 1)
          *mx-launch-c0-size* 0)
    (mx-model-case
     (:ga10f
      (when (= (mx-compute-c0rec-byte ch 0) 1)
        (let* ((b0 (if (logbitp 0 *mx-launch-cb-on*) (aref *mx-launch-cb-addr* 0) 0))
               (b2 (if (logbitp 2 *mx-launch-cb-on*) (aref *mx-launch-cb-addr* 2) 0))
               (dst (if (< ch +channels+) (aref *mx-c0-dst* ch) 0))
               (packed (mx-pack-c0 ch (aref *mx-launch-grid* 0) (aref *mx-launch-grid* 1)
                                   (aref *mx-launch-grid* 2) b0 b2 dst)))
          (declare (type (unsigned-byte 64) b0 b2 dst) (type (unsigned-byte 32) packed))
          (setq *mx-launch-c0-size* packed)
          (when (and (/= dst 0) (> packed 0))
            (setq *mx-launch-cb-on* (logior *mx-launch-cb-on* 1))
            (setf (aref *mx-launch-cb-addr* 0) dst
                  (aref *mx-launch-cb-size* 0) packed))))))
    (let* ((gx (aref *mx-launch-grid* 0))
           (gy (aref *mx-launch-grid* 1))
           (gz (aref *mx-launch-grid* 2))
           (gitems (* (* (if (> gx 0) gx 1) (if (> gy 0) gy 1)) (if (> gz 0) gz 1))))
      (declare (type u64 gx gy gz gitems))
      (mx-stream-note-compute gitems (mx-stream-res-bit *mx-launch-tex-pool*) (mxs-rt-mask *mx-stream*)))
    (mx-i2m-flush-all)
    (mx-event ch +mx-event-launch+)
    (mx-model-case (:ga10f (mx-qmd-complete ch q))))
  nil)

(defun mx-launch-indirect (ch at ind-gva)
  "Launch QMD at AT on channel CH using GPU-resident 12-byte {gx, gy, gz} indirect args at IND-GVA."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) at ind-gva))
  (let ((prev *mx-launch-indirect-addr*))
    (declare (type (unsigned-byte 64) prev))
    (setq *mx-launch-indirect-addr* ind-gva)
    (mx-launch-at ch at)
    (setq *mx-launch-indirect-addr* prev))
  nil)

(defun mx-qmd-schedule (ch at)
  "schedule the QMD at AT on channel CH: launch now if ready, else park until dependence-counter hits 0"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) at))
  (unless (= at 0)
    (mx-model-case
     (:ga10f
      (let ((dep (mxq-in dependence-counter (mx-read32 (+ at (* 4 (mxq-word dependence-counter)))))))
        (declare (type (unsigned-byte 32) dep))
        (if (= dep 0)
            (let ((idx (mx-qmd-wait-find at)))
              (declare (type (unsigned-byte 32) idx))
              (when (< idx +mx-qmd-waits+) (mx-qmd-wait-drop idx))
              (mx-launch-at ch at))
            (mx-qmd-wait-add ch at))))
     (t (mx-launch-at ch at))))
  nil)

(defun mx-pcas-addr (ch)
  "40-bit QMD GPU address named by channel CH's SEND_PCAS_A"
  (declare (type (unsigned-byte 32) ch))
  (ash (mxf :compute send-pcas-a qmd-address-shifted8 (reg-comp ch send-pcas-a)) 8))

(defmethod-mx :compute send-signaling-pcas-b (ch v i last)
  (if (mx-is :compute send-signaling-pcas-b schedule true v)
      (mx-qmd-schedule ch (mx-pcas-addr ch))
      (progn (setq *mx-launch-unscheduled* (+ *mx-launch-unscheduled* 1))
             (when (mx-say-once 45)
               (say 0 "maxwell: a SEND_SIGNALING_PCAS_B without SCHEDULE only invalidates: no launch")))))

;;; SEND_SIGNALING_PCAS2_B (the GA10F's): an action on the QMD at SEND_PCAS_A

(declaim (type (unsigned-byte 64) *mx-pcas-unrun* *mx-dep-refused*))
(defparameter *mx-pcas-unrun* 0)        ; PCAS2 actions not described (each named once)
(defparameter *mx-dep-refused* 0)       ; dependence counter changes refused: a decrement of 0, an increment past it

(mx-model-case
 (:ga10f
  (defun mx-qmd-dep-at (ch at up)
    "change the dependence counter of the QMD at GPU address AT one up (UP 1) or down (UP 0); launch if scheduled and 0"
    (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) at) (type (unsigned-byte 8) up) (ignorable ch))
    (unless (= at 0)
      (let* ((waddr (+ at (* 4 (mxq-word dependence-counter))))
             (word (mx-read32 waddr))
             (n (mxq-in dependence-counter word)))
        (declare (type (unsigned-byte 64) waddr) (type (unsigned-byte 32) word n))
        (if (if (= up 1) (= n (mxq-max dependence-counter)) (= n 0))
            (progn (setq *mx-dep-refused* (+ *mx-dep-refused* 1))
                   (when (mx-say-once 18)
                     (say 0 "maxwell: a QMD's dependence counter would go past its field: it stays")))
            (let ((next (if (= up 1) (+ n 1) (- n 1))))
              (declare (type (unsigned-byte 32) next))
              (mx-write32 waddr (mxq-with dependence-counter next word))
              (when (and (= up 0) (= next 0))
                (let ((idx (mx-qmd-wait-find at)))
                  (declare (type (unsigned-byte 32) idx))
                  (when (< idx +mx-qmd-waits+)
                    (let ((wch (aref *mx-qmd-wait-ch* idx)))
                      (declare (type (unsigned-byte 32) wch))
                      (mx-qmd-wait-drop idx)
                      (mx-launch-at wch at)))))))))
    nil)

  (defmethod-mx :compute send-signaling-pcas2-b (ch v i last)
    (mx-value-case :compute send-signaling-pcas2-b pcas-action (mxf :compute send-signaling-pcas2-b pcas-action v)
      ((nop) nil)
      ((schedule invalidate-copy-schedule prefetch-schedule invalidate-prefetch-copy-schedule)
       (mx-qmd-schedule ch (mx-pcas-addr ch)))
      ((decrement-dependence) (mx-qmd-dep-at ch (mx-pcas-addr ch) 0))
      ((increment-dependence) (mx-qmd-dep-at ch (mx-pcas-addr ch) 1))
      (otherwise
       (setq *mx-pcas-unrun* (+ *mx-pcas-unrun* 1))
       (when (mx-say-once 19)
         (say 0 "maxwell: SEND_SIGNALING_PCAS2_B's action " (udec (logand v 15))
              " is not described yet: it and the other such actions are counted")))))))

(defun mx-launch-reset ()
  "the launches' counts as at power on (maxwell-reset)"
  (setq *mx-launches* 0 *mx-launch-unscheduled* 0 *mx-pcas-unrun* 0 *mx-dep-refused* 0
        *mx-qmd-wait-n* 0 *mx-launch-c0-size* 0 *mx-launch-indirect-addr* 0)
  nil)

(defmacro define-mx-compute-tex-units-forget (&rest methods)
  `(progn ,@(mapcar (lambda (m) `(defmethod-mx :compute ,m (ch v i last) (declare (ignore ch v i last)) (mx-tex-units-forget 0) nil)) methods)))
(define-mx-compute-tex-units-forget invalidate-texture-header-cache invalidate-texture-header-cache-no-wfi
                                    invalidate-sampler-cache invalidate-sampler-cache-no-wfi)
(mx-model-case (:ga10f nil)
               (t (define-mx-compute-tex-units-forget invalidate-texture-header-cache-all invalidate-sampler-cache-all)))

(defmethod-mx :i2m launch-dma (ch v i last)
  (mx-i2m-launch ch 2 (reg-i2m ch line-length-in) (reg-i2m ch line-count) (reg-i2m ch offset-out-upper)
                 (reg-i2m ch offset-out) (reg-i2m ch pitch-out) v))
(defmethod-mx :i2m load-inline-data (ch v i last)
  (mx-i2m-data ch v))

