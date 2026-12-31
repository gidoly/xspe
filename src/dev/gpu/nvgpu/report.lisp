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
;;;; counter before a REPORT_ONLY of ZPASS_PIXEL_CNT or another counter reads it. The samples passed are counted by a GPU
;;;; presenter alone, from the guest's first clear or report of them on (src/sys/nx/gpudraw.lisp); for every other counter
;;;; both methods only store their values, and the report says what is not done.

(in-package :dev.gpu.nvgpu)

(declaim (type (unsigned-byte 64) *mx-reports* *mx-reports-uncounted*))
(defparameter *mx-reports* 0)              ; report semaphore operations done
(defparameter *mx-reports-uncounted* 0)    ; reports of a counter the kit does not count (nothing written), or of the
                                           ; samples with draws left out (src/sys/nx/gpudraw.lisp, MX-QUERY-ZPASS)

(declaim (notinline mx-query-zpass-p mx-query-zpass mx-query-zpass-clear
                    mx-query-zpass-mark mx-query-zpass-resolve
                    mx-query-zpass-mark-read mx-query-zpass-marks-reset))

(defun mx-query-zpass-p ()
  "1 when a GPU presenter backs ZPASS_PIXEL_CNT occlusion queries; redefined by src/sys/nx/gpudraw.lisp"
  0)

(defun mx-query-zpass ()
  "read the accumulated ZPASS_PIXEL_CNT sample count; redefined by src/sys/nx/gpudraw.lisp"
  0)

(defun mx-query-zpass-clear ()
  "clear the ZPASS_PIXEL_CNT sample count; redefined by src/sys/nx/gpudraw.lisp"
  nil)

(defun mx-query-zpass-mark ()
  "snapshot current ZPASS_PIXEL_CNT query range into a 1-based mark ID without stalling the GPU (0 if unavailable/full)"
  0)

(defun mx-query-zpass-resolve ()
  "flush and wait once so all pending ZPASS_PIXEL_CNT marks are ready to read"
  nil)

(defun mx-query-zpass-mark-read (id)
  "read the resolved 64-bit sample count for 1-based mark ID"
  (declare (type (unsigned-byte 32) id) (ignore id))
  0)

(defun mx-query-zpass-marks-reset ()
  "release all batched ZPASS_PIXEL_CNT marks on the presenter"
  nil)

(defconstant +mx-zpass-cap+ 256)
(declaim (type (simple-array (unsigned-byte 64) (256)) *mx-zpass-addr* *mx-zpass-ticks*)
         (type (simple-array (unsigned-byte 64) (1024)) *mx-zpass-pa*)
         (type (simple-array (unsigned-byte 32) (256)) *mx-zpass-mark*)
         (type (simple-array (unsigned-byte 8) (256))
               *mx-zpass-sz* *mx-zpass-red* *mx-zpass-red-op* *mx-zpass-red-signed* *mx-zpass-pa-ok*))
(defvar *mx-zpass-addr* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *mx-zpass-ticks* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *mx-zpass-pa* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *mx-zpass-mark* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-zpass-sz* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *mx-zpass-red* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *mx-zpass-red-op* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *mx-zpass-red-signed* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *mx-zpass-pa-ok* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))

(defun mx-zpass-pending-overlaps-p (gva bytes)
  "1 when any pending batched ZPASS report overlaps [GVA, GVA + BYTES), else 0"
  (declare (type (unsigned-byte 64) gva bytes))
  (when (or (= *mx-zpass-n* 0) (= bytes 0))
    (return-from mx-zpass-pending-overlaps-p 0))
  (dotimes (i *mx-zpass-n* 0)
    (let* ((ra (aref *mx-zpass-addr* i))
           (sz (aref *mx-zpass-sz* i))
           (rsz (cond ((= sz 1) 4) ((= sz 2) 8) (t 16))))
      (declare (type (unsigned-byte 64) ra rsz) (type (unsigned-byte 8) sz))
      (when (if (>= gva ra) (< (- gva ra) rsz) (< (- ra gva) bytes))
        (return 1)))))

(defun mx-zpass-pending-find-exact (gva)
  "Find latest pending non-reducing 64-bit ZPASS mark covering exact address GVA -> 1-based mark ID,
   0 if no pending ZPASS report overlaps [GVA, GVA + 8), or #xFFFFFFFF if partial/reducing overlap requires CPU flush."
  (declare (type (unsigned-byte 64) gva))
  (when (= *mx-zpass-n* 0)
    (return-from mx-zpass-pending-find-exact 0))
  (let ((found 0))
    (declare (type (unsigned-byte 32) found))
    (dotimes (i *mx-zpass-n*)
      (let* ((ra (aref *mx-zpass-addr* i))
             (sz (aref *mx-zpass-sz* i))
             (rsz (cond ((= sz 1) 4) ((= sz 2) 8) (t 16))))
        (declare (type (unsigned-byte 64) ra rsz) (type (unsigned-byte 8) sz))
        (when (if (>= gva ra) (< (- gva ra) rsz) (< (- ra gva) 8))
          (if (and (= ra gva) (/= sz 1) (= (aref *mx-zpass-red* i) 0))
              (setq found (aref *mx-zpass-mark* i))
              (return-from mx-zpass-pending-find-exact #xFFFFFFFF)))))
    found))

(declaim (notinline mx-query-cond-pred mx-query-cond-cmp))

(defun mx-query-cond-pred (mark-id gfx addr)
  "Host-presenter override hook: evaluate 64-bit occlusion predicate for MARK-ID on GPU
   and program GFX condition state -> 1 on GPU, 0 to fall back cleanly to MX-RENDER-ON-P / MX-ZPASS-FLUSH."
  (declare (type (unsigned-byte 32) mark-id) (type (unsigned-byte 64) addr) (type gfx gfx)
           (ignore mark-id gfx addr))
  0)

(defun mx-query-cond-cmp (mark-a prev-a mark-b prev-b invert gfx addr)
  "Host-presenter override hook: evaluate 64-bit pair comparison (A != B, INVERT=1 for render-if-equal)
   on GPU and program GFX condition state -> 1 on GPU, 0 to fall back cleanly.
   PREV-A/PREV-B are static guest-memory values used only when MARK-A/MARK-B is 0."
  (declare (type (unsigned-byte 32) mark-a mark-b) (type (unsigned-byte 64) prev-a prev-b addr)
           (type (unsigned-byte 8) invert) (type gfx gfx)
           (ignore mark-a prev-a mark-b prev-b invert gfx addr))
  0)

(defun mx-try-gpu-condition (ch gfx)
  "Evaluate Maxwell conditional rendering on GPU when a pending ZPASS mark covers the render-enable address.
   Delegates to MX-QUERY-COND-PRED / MX-QUERY-COND-CMP (gated on host conditional-rendering support);
   returns NIL to fall back cleanly to MX-RENDER-ON-P / MX-ZPASS-FLUSH."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (when (= *mx-zpass-n* 0)
    (return-from mx-try-gpu-condition nil))
  (let ((o (mxf :3d set-render-enable-override mode (reg-3d ch set-render-enable-override))))
    (declare (type (unsigned-byte 32) o))
    (unless (= o (mxv :3d set-render-enable-override mode use-render-enable))
      (return-from mx-try-gpu-condition nil)))
  (let ((mode (mxf :3d set-render-enable-c mode (reg-3d ch set-render-enable-c)))
        (a (mx-addr (reg-3d ch set-render-enable-a) (reg-3d ch set-render-enable-b))))
    (declare (type (unsigned-byte 32) mode) (type (unsigned-byte 64) a))
    (mx-value-case :3d set-render-enable-c mode mode
      ((conditional)
       (let ((mark (mx-zpass-pending-find-exact a)))
         (declare (type (unsigned-byte 32) mark))
         (when (and (> mark 0) (/= mark #xFFFFFFFF))
           (when (= (mx-query-cond-pred mark gfx a) 1)
             (setq *mx-cond-draws-gpu* (+ *mx-cond-draws-gpu* 1))
             (return-from mx-try-gpu-condition t)))))
      ((render-if-equal render-if-not-equal)
       (let ((mark-a (mx-zpass-pending-find-exact a))
             (mark-b (mx-zpass-pending-find-exact (wrap 64 (+ a 16)))))
         (declare (type (unsigned-byte 32) mark-a mark-b))
         (when (and (/= mark-a #xFFFFFFFF) (/= mark-b #xFFFFFFFF)
                    (or (> mark-a 0) (> mark-b 0)))
           (let ((prev-a (if (> mark-a 0)
                             0
                             (logior (the (unsigned-byte 64) (mx-read32 a))
                                     (ash (the (unsigned-byte 64) (mx-read32 (wrap 64 (+ a 4)))) 32))))
                 (prev-b (if (> mark-b 0)
                             0
                             (logior (the (unsigned-byte 64) (mx-read32 (wrap 64 (+ a 16))))
                                     (ash (the (unsigned-byte 64) (mx-read32 (wrap 64 (+ a 20)))) 32))))
                 (inv (if (= mode (mxv :3d set-render-enable-c mode render-if-equal)) 1 0)))
             (declare (type (unsigned-byte 64) prev-a prev-b) (type (unsigned-byte 8) inv))
             (when (= (mx-query-cond-cmp mark-a prev-a mark-b prev-b inv gfx a) 1)
               (setq *mx-cond-draws-gpu* (+ *mx-cond-draws-gpu* 1))
               (return-from mx-try-gpu-condition t)))))))
    nil))

(defun mx-sem-reduce-val (old payload op signed)
  "apply 32-bit reduction OP (SIGNED non-nil: signed-32) to OLD and PAYLOAD"
  (declare (type (unsigned-byte 32) old payload op))
  (mx-value-case :3d set-report-semaphore-d reduction-op op
    ((red-add) (wrap 32 (+ old payload)))
    ((red-min) (if signed (if (< (sext 32 old) (sext 32 payload)) old payload) (min old payload)))
    ((red-max) (if signed (if (> (sext 32 old) (sext 32 payload)) old payload) (max old payload)))
    ((red-inc) (if (>= old payload) 0 (wrap 32 (+ old 1))))
    ((red-dec) (if (or (= old 0) (> old payload)) payload (- old 1)))
    ((red-and) (logand old payload))
    ((red-or) (logior old payload))
    ((red-xor) (logxor old payload))
    (otherwise payload)))

(defun mx-sem-write-at (a lo hi sz ticks)
  "write semaphore at A with explicit timestamp TICKS: SZ=1 one word, SZ=2 two words, SZ=0 four words"
  (declare (type (unsigned-byte 64) a ticks) (type (unsigned-byte 32) lo hi sz))
  ;; Prune covered CWB ranges (or flush partial overlaps/dirty RTs) BEFORE CPU writes so a later flush cannot clobber it.
  (mx-before-sem-write a (if (= sz 1) 4 (if (= sz 2) 8 16)))
  (mx-write32 a lo)
  (unless (= sz 1)
    (mx-write32 (+ a 4) hi)
    (when (= sz 0)
      (mx-write32 (+ a 8) (ldb (byte 32 0) ticks))
      (mx-write32 (+ a 12) (ldb (byte 32 32) ticks))))
  nil)

(defun mx-zpass-publish-resolved ()
  "publish all pending batched ZPASS_PIXEL_CNT reports in FIFO order when the caller has already executed
   a full presenter flush + wait so every queued mark is resolved (zero extra GPU fence wait)"
  (let ((cnt *mx-zpass-n*))
    (declare (type (unsigned-byte 32) cnt))
    (when (> cnt 0)
      (setq *mx-zpass-n* 0)
      (dotimes (i cnt)
        (let* ((a (aref *mx-zpass-addr* i))
               (val (mx-query-zpass-mark-read (aref *mx-zpass-mark* i)))
               (rlo (ldb (byte 32 0) val))
               (rhi (ldb (byte 32 32) val))
               (sz (aref *mx-zpass-sz* i))
               (rsz (cond ((= sz 1) 4) ((= sz 2) 8) (t 16)))
               (red (aref *mx-zpass-red* i))
               (pa-ok (aref *mx-zpass-pa-ok* i))
               (ticks (aref *mx-zpass-ticks* i))
               (pbase (ash i 2)))
          (declare (type (unsigned-byte 64) a val rsz ticks)
                   (type (unsigned-byte 32) rlo rhi pbase)
                   (type (unsigned-byte 8) sz red pa-ok))
          (if (/= pa-ok 0)
              (let ((nwords (cond ((= sz 1) 1) ((= sz 2) 2) (t 4))))
                (declare (type (unsigned-byte 32) nwords))
                (dotimes (w nwords)
                  (when (/= (logand pa-ok (ash 1 w)) 0)
                    (let* ((wa (wrap 64 (+ a (* 4 (the (unsigned-byte 64) w)))))
                           (paw (aref *mx-zpass-pa* (+ pbase w)))
                           (cur (pt-span gmmu wa 4 +pt-write+))
                           (same (and (>= (ldb (byte 64 64) cur) 4)
                                      (= (ldb (byte 39 0) cur) paw))))
                      (declare (type (unsigned-byte 64) wa paw) (type (unsigned-byte 128) cur))
                      (when same (mx-before-read wa 4))
                      (let ((wv (case w
                                  (0 (if (/= red 0)
                                         (mx-sem-reduce-val (wmem-read 32 paw) rlo (aref *mx-zpass-red-op* i)
                                                            (/= (aref *mx-zpass-red-signed* i) 0))
                                         rlo))
                                  (1 rhi)
                                  (2 (ldb (byte 32 0) ticks))
                                  (otherwise (ldb (byte 32 32) ticks)))))
                        (declare (type (unsigned-byte 32) wv))
                        (wmem-write 32 paw wv))
                      (if same
                          (mx-wrote wa 4)
                          (mx-sem-shadow-invalidate-pa-range paw 4))))))
              (progn
                (mx-before-read a rsz)
                (let ((wlo (if (/= red 0)
                               (mx-sem-reduce a rlo (aref *mx-zpass-red-op* i)
                                              (/= (aref *mx-zpass-red-signed* i) 0))
                               rlo)))
                  (declare (type (unsigned-byte 32) wlo))
                  (mx-sem-write-at a wlo rhi sz ticks))))))
      (mx-query-zpass-marks-reset)))
  nil)

(defun mx-zpass-flush ()
  "resolve all pending batched ZPASS_PIXEL_CNT reports in one GPU wait and publish them in FIFO order"
  (when (> *mx-zpass-n* 0)
    (mx-query-zpass-resolve)
    (mx-zpass-publish-resolved))
  nil)

(defun mx-zpass-enqueue (a sz red red-op red-signed)
  "queue a batched ZPASS_PIXEL_CNT report without stalling the GPU -> 1 if queued, 0 to fall back synchronously"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 8) sz red red-op red-signed))
  (let ((nwords (cond ((= sz 1) 1) ((= sz 2) 2) (t 4)))
        (pa0 0) (pa1 0) (pa2 0) (pa3 0)
        (pa-ok 0))
    (declare (type (unsigned-byte 32) nwords)
             (type (unsigned-byte 64) pa0 pa1 pa2 pa3)
             (type (unsigned-byte 8) pa-ok))
    ;; Capture writable word physical addresses at enqueue time so subsequent GMMU unmap/remap
    ;; cannot misdirect or drop the report; flush pending queue and fall back synchronously on
    ;; syncpt shims or unmapped/read-only words to preserve FIFO order.
    (dotimes (w nwords)
      (let ((wa (wrap 64 (+ a (* 4 (the (unsigned-byte 64) w))))))
        (declare (type (unsigned-byte 64) wa))
        (when (/= (mx-syncpt-shim-find wa) +no-syncpt+)
          (when (> *mx-zpass-n* 0) (mx-zpass-flush))
          (return-from mx-zpass-enqueue 0))
        (let* ((perm (if (and (= w 0) (/= red 0)) (logior +pt-read+ +pt-write+) +pt-write+))
               (wsp (pt-span gmmu wa 4 perm)))
          (declare (type (unsigned-byte 8) perm) (type (unsigned-byte 128) wsp))
          (when (< (ldb (byte 64 64) wsp) 4)
            (when (> *mx-zpass-n* 0) (mx-zpass-flush))
            (return-from mx-zpass-enqueue 0))
          (let ((pa (ldb (byte 39 0) wsp)))
            (declare (type (unsigned-byte 64) pa))
            (case w
              (0 (setq pa0 pa))
              (1 (setq pa1 pa))
              (2 (setq pa2 pa))
              (otherwise (setq pa3 pa)))
            (setq pa-ok (logior pa-ok (ash 1 w)))))))
    (when (>= *mx-zpass-n* +mx-zpass-cap+)
      (mx-zpass-flush))
    (let ((mark (mx-query-zpass-mark)))
      (declare (type (unsigned-byte 32) mark))
      (when (and (= mark 0) (> *mx-zpass-n* 0))
        (mx-zpass-flush)
        (setq mark (mx-query-zpass-mark)))
      (when (= mark 0)
        (return-from mx-zpass-enqueue 0))
      (let* ((i *mx-zpass-n*)
             (pbase (ash i 2)))
        (declare (type (unsigned-byte 32) i pbase))
        (setf (aref *mx-zpass-addr* i) a
              (aref *mx-zpass-ticks* i) *maxwell-ticks*
              (aref *mx-zpass-mark* i) mark
              (aref *mx-zpass-sz* i) sz
              (aref *mx-zpass-red* i) red
              (aref *mx-zpass-red-op* i) red-op
              (aref *mx-zpass-red-signed* i) red-signed
              (aref *mx-zpass-pa-ok* i) pa-ok
              (aref *mx-zpass-pa* pbase) pa0
              (aref *mx-zpass-pa* (+ pbase 1)) pa1
              (aref *mx-zpass-pa* (+ pbase 2)) pa2
              (aref *mx-zpass-pa* (+ pbase 3)) pa3)
        (setq *mx-zpass-n* (+ i 1))
        1))))

(defun mx-report-reset ()
  "the counts as at power on"
  (setq *mx-reports* 0 *mx-reports-uncounted* 0 *mx-zpass-n* 0 *mx-sem-gpu-writes* 0)
  (mx-query-zpass-marks-reset)
  nil)

(defun mx-sem-write (a lo hi sz)
  "write semaphore at A: SZ=1 one word LO; SZ=2 two words LO/HI; SZ=0 four words (LO, HI, *MAXWELL-TICKS*)"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) lo hi sz))
  (mx-sem-write-at a lo hi sz *maxwell-ticks*)
  nil)

(defun mx-report-write (a payload one)
  "the payload at A: one word when ONE is 1, else the payload as 64 bits and the timestamp"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) payload) (type (unsigned-byte 8) one))
  (mx-sem-write a payload 0 one))

(defun mx-sem-reduce (a payload op signed)
  "atomic 32-bit reduction OP (SIGNED non-nil: signed-32) at A with PAYLOAD"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) payload op))
  (mx-before-read a 4)
  (mx-sem-reduce-val (mx-read32 a) payload op signed))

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
       (let ((four (if (= one 1) 0 1)))
         (declare (type (unsigned-byte 32) four))
         (mx-zpass-flush)
         (mx-i2m-flush-all)
         (setq *mx-reports* (+ *mx-reports* 1))
         (unless (and (not reduce)
                      (= (mx-syncpt-shim-find a) +no-syncpt+)
                      (/= (mx-try-gpu-semaphore a payload 0 four) 0))
           (mx-flush-targets)
           (mx-report-write a (if reduce (mx-report-reduce a payload v) payload) one))))
      ((acquire)
       (let ((geq (if (mx-is :3d set-report-semaphore-d comparison ge v) 1 0)))
         (declare (type (unsigned-byte 8) geq))
         (when (/= (mx-zpass-pending-overlaps-p a 4) 0)
           (mx-zpass-flush))
         (setq *mx-reports* (+ *mx-reports* 1))
         (when (and (= *mx-in-macro* 1) (mx-say-once 25))
           (say 0 "maxwell: a report semaphore acquire in a macro waits from the end of the macro"))
         (unless (mx-sem-shadow-met-p a payload geq)
           (mx-before-read a 4)
           (mx-park ch +park-semaphore+ a payload geq *mx-now*))))
      ((report-only)
       (cond ((mx-is :3d set-report-semaphore-d report none v)
              (let ((four (if (= one 1) 0 1)))
                (declare (type (unsigned-byte 32) four))
                (mx-zpass-flush)
                (mx-i2m-flush-all)
                (setq *mx-reports* (+ *mx-reports* 1))
                (unless (and (not reduce)
                             (= (mx-syncpt-shim-find a) +no-syncpt+)
                             (/= (mx-try-gpu-semaphore a payload 0 four) 0))
                  (mx-flush-targets)
                  (mx-report-write a (if reduce (mx-report-reduce a payload v) payload) one))))
             ((and (= (mx-query-zpass-p) 1)
                   (or (mx-is :3d set-report-semaphore-d report zpass-pixel-cnt v)
                       (mx-is :3d set-report-semaphore-d report zpass-pixel-cnt64 v)))
              (setq *mx-reports* (+ *mx-reports* 1))
              (when (= (mx-zpass-enqueue a one (if reduce 1 0)
                                         (wrap 8 (mxf :3d set-report-semaphore-d reduction-op v))
                                         (if (mx-is :3d set-report-semaphore-d reduction-format signed-32 v) 1 0))
                       0)
                (let* ((cnt (mx-query-zpass))
                       (rlo (ldb (byte 32 0) cnt))
                       (rhi (ldb (byte 32 32) cnt)))
                  (declare (type (unsigned-byte 64) cnt) (type (unsigned-byte 32) rlo rhi))
                  (mx-sem-write a (if reduce (mx-report-reduce a rlo v) rlo) rhi one))))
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
         (hi-w (if (/= p64 0) p-hi 0)))
    (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) hi-w))
    (case op
      (0 (mx-zpass-flush)
         (mx-i2m-flush-all)
         (setq *mx-reports* (+ *mx-reports* 1))
         (unless (and (= red 0)
                      (or (= sz 0) (= sz 1))
                      (= (mx-syncpt-shim-find a) +no-syncpt+)
                      (/= (mx-try-gpu-semaphore a p-lo hi-w (if (= sz 0) 1 0)) 0))
           (mx-flush-targets)
           (let ((wlo (if (/= red 0) (mx-sem-reduce a p-lo red-op red-signed) p-lo)))
             (declare (type (unsigned-byte 32) wlo))
             (mx-sem-write a wlo hi-w sz))))
      (1 (when (/= (mx-zpass-pending-overlaps-p a 4) 0)
           (mx-zpass-flush))
         (setq *mx-reports* (+ *mx-reports* 1))
         (when (and (= *mx-in-macro* 1) (mx-say-once 25))
           (say 0 "maxwell: a report semaphore acquire in a macro waits from the end of the macro"))
         (unless (mx-sem-shadow-met-p a p-lo 0)
           (mx-before-read a 4)
           (mx-park ch +park-semaphore+ a p-lo 0 *mx-now*)))
      (2 (cond (rep-none
                (mx-zpass-flush)
                (mx-i2m-flush-all)
                (setq *mx-reports* (+ *mx-reports* 1))
                (unless (and (= red 0)
                             (or (= sz 0) (= sz 1))
                             (= (mx-syncpt-shim-find a) +no-syncpt+)
                             (/= (mx-try-gpu-semaphore a p-lo hi-w (if (= sz 0) 1 0)) 0))
                  (mx-flush-targets)
                  (let ((wlo (if (/= red 0) (mx-sem-reduce a p-lo red-op red-signed) p-lo)))
                    (declare (type (unsigned-byte 32) wlo))
                    (mx-sem-write a wlo hi-w sz))))
               ((and (= (mx-query-zpass-p) 1) (or (= rep-code 2) (= rep-code #x15)))
                (setq *mx-reports* (+ *mx-reports* 1))
                (when (= (mx-zpass-enqueue a (wrap 8 sz)
                                           (if (/= red 0) 1 0)
                                           (wrap 8 red-op)
                                           (if red-signed 1 0))
                         0)
                  (let* ((cnt (mx-query-zpass))
                         (rlo (ldb (byte 32 0) cnt))
                         (rhi (ldb (byte 32 32) cnt)))
                    (declare (type (unsigned-byte 64) cnt) (type (unsigned-byte 32) rlo rhi))
                    (mx-sem-write a (if (/= red 0) (mx-sem-reduce a rlo red-op red-signed) rlo) rhi sz))))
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
