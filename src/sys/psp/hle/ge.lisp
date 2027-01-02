;;;; ge.lisp - PSP Graphics Engine (GE) display-list runner and sceGe_user HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Drives display-list execution through the declarative DEFINSN executor
;;;; ISA.GE:GE-EXECUTE (src/isa/ge/cmd.lisp) — no duplicate command decoder.
;;;;
;;;; Implements all 19 sceGe_user functions ([PSPSDK] src/ge/pspge.h and
;;;; src/ge/sceGe_user.S, BSD-3-Clause):
;;;;   eDRAM:    sceGeEdramGetAddr, sceGeEdramGetSize, sceGeEdramSetSize,
;;;;             sceGeEdramSetAddrTranslation
;;;;   State:    sceGeGetCmd, sceGeGetMtx, sceGeGetStack,
;;;;             sceGeSaveContext, sceGeRestoreContext
;;;;   Queue:    sceGeListEnQueue, sceGeListEnQueueHead, sceGeListDeQueue,
;;;;             sceGeListUpdateStallAddr, sceGeListSync, sceGeDrawSync,
;;;;             sceGeBreak, sceGeContinue
;;;;   Callback: sceGeSetCallback, sceGeUnsetCallback
;;;;
;;;; Hardware contracts (queue ID reuse, SDK >= 2.00 duplicate checks, PspGeContext
;;;; 386-word limit and command ranges, SIGNAL/FINISH callback state visibility and
;;;; SDK >= 6.60 $a2 PC argument, EnQueueHead paused start, Break/Continue semantics)
;;;; match [PSPAUTOTESTS] tests/gpu/{ge,callbacks,callstack,displaylist,signals}.
;;;;
;;;; Timing: each executed GE command charges +ge-cmd-est-cycles+ via HLE-EAT.
;;;; This is an explicit placeholder estimate pending hardware timing calibration.

(in-package :sys.psp)

;;; ---- Constants & GE error codes ([PSPSDK] pspge.h, pspkerror.h) -------------------------

;; Estimated Allegrex CPU cycles per GE display-list command (explicit estimate).
(defconstant +ge-cmd-est-cycles+ 32)
;; Safety cap on commands executed in a single runner kick to avoid infinite-loop hangs.
(defconstant +ge-kick-cmd-limit+ 1000000)
;; Safety cap on instructions executed inside a single nested guest GE callback.
(defconstant +ge-cb-insn-limit+ 10000000)
;; Safety cap on runner kicks within a single blocking ListSync/DrawSync call.
(defconstant +ge-sync-max-kicks+ 16)
;; Byte size of the saved PspGeContext payload (383 u32 words; word 386 untouched).
(defconstant +ge-ctx-bytes+ (* 383 4))

(defconstant +ge-max-lists+ 64)
(defconstant +ge-max-cbs+ 16)
(defconstant +ge-max-pend-cbs+ 32)
(defconstant +ge-max-sig-stack+ 256)
(defconstant +ge-default-sig-stack+ 32)
(defconstant +ge-cb-nest-max+ 4)
(defconstant +ge-qid-base+ #x00010000)

;; Internal display-list slot states (0..4 match PspGeListState for sceGeListSync).
(defconstant +dl-free+ 0)
(defconstant +dl-queued+ 1)
(defconstant +dl-drawing+ 2)
(defconstant +dl-stall+ 3)
(defconstant +dl-paused+ 4)
(defconstant +dl-completed+ 5)

;; GE / generic SCE error codes ([PSPSDK] pspkerror.h, verified by [PSPAUTOTESTS] gpu/ge/*)
(defconstant +ge-err-already+ #x80000020)
(defconstant +ge-err-busy+ #x80000021)
(defconstant +ge-err-out-of-memory+ #x80000022)
(defconstant +ge-err-illegal-addr+ #x80000023)
(defconstant +ge-err-invalid-id+ #x80000100)
(defconstant +ge-err-invalid-index+ #x80000102)
(defconstant +ge-err-invalid-pointer+ #x80000103)
(defconstant +ge-err-invalid-size+ #x80000104)
(defconstant +ge-err-invalid-mode+ #x80000107)
(defconstant +ge-err-invalid-value+ #x800001FE)

;;; ---- Architectural GE instance & HLE state (Data-Oriented flat arrays) ------------------

(declaim (type ge *ge*)
         (type u8 *ge-inited* *ge-running* *ge-in-suspend-cb* *ge-in-continue-cb*
               *ge-cb-bad-addr-logged* *ge-cb-nest-logged*)
         (type u32 *ge-edram-size* *ge-edram-trans* *dl-qcount* *dl-free-head* *dl-free-count*
               *ge-cb-insn-limit* *dl-done-seq-next* *ge-break-gen*
               *ge-pend-cb-head* *ge-pend-cb-tail* *ge-pend-cb-count*))

(defparameter *ge* (make-ge))
(defparameter *ge-inited* 0)
(defparameter *ge-running* 0)
(defparameter *ge-in-suspend-cb* 0)
(defparameter *ge-in-continue-cb* 0)
(defparameter *ge-cb-bad-addr-logged* 0)
(defparameter *ge-cb-nest-logged* 0)
(defparameter *ge-edram-size* (- +vram-end+ +vram-base+))
(defparameter *ge-edram-trans* 1024)
(defparameter *ge-cb-insn-limit* +ge-cb-insn-limit+)
(defparameter *dl-done-seq-next* 0)
(defparameter *ge-break-gen* 0)
(defparameter *ge-pend-cb-head* 0)
(defparameter *ge-pend-cb-tail* 0)
(defparameter *ge-pend-cb-count* 0)

;; 64-slot display-list table + FIFO free ring + active execution queue.
(def-th-array *dl-state* (unsigned-byte 8) 64)
(def-th-array *dl-start* (unsigned-byte 32) 64)
(def-th-array *dl-pc* (unsigned-byte 32) 64)
(def-th-array *dl-stall* (unsigned-byte 32) 64)
(def-th-array *dl-cbid* (signed-byte 32) 64)
(def-th-array *dl-ctx* (unsigned-byte 32) 64)
(def-th-array *dl-ctx-saved* (unsigned-byte 8) 64)
(def-th-array *dl-started* (unsigned-byte 8) 64)
(def-th-array *dl-stack-addr* (unsigned-byte 32) 64)
(def-th-array *dl-stack-max* (unsigned-byte 32) 64)
(def-th-array *dl-stack-depth* (unsigned-byte 32) 64)
(def-th-array *dl-pause-pending* (unsigned-byte 8) 64)
(def-th-array *dl-pause-arg* (unsigned-byte 16) 64)
(def-th-array *dl-sync-pending* (unsigned-byte 8) 64)
(def-th-array *dl-cap-logged* (unsigned-byte 8) 64)
(def-th-array *dl-done-seq* (unsigned-byte 32) 64)

(def-th-array *dl-queue* (unsigned-byte 32) 64)
(defparameter *dl-qcount* 0)
(def-th-array *dl-free-ring* (unsigned-byte 32) 64)
(defparameter *dl-free-head* 0)
(defparameter *dl-free-count* 0)

;; Active list's software SIGNAL call stack (up to 256 frames; saved per frame).
(def-th-array *ge-sig-pc* (unsigned-byte 32) 256)
(def-th-array *ge-sig-base* (unsigned-byte 32) 256)
(def-th-array *ge-sig-base-cmd* (unsigned-byte 32) 256)
(def-th-array *ge-sig-offset* (unsigned-byte 32) 256)
(def-th-array *ge-sig-hw-sp* (unsigned-byte 8) 256)
(def-th-array *ge-sig-hw-pc0* (unsigned-byte 32) 256)
(def-th-array *ge-sig-hw-off0* (unsigned-byte 32) 256)
(def-th-array *ge-sig-hw-pc1* (unsigned-byte 32) 256)
(def-th-array *ge-sig-hw-off1* (unsigned-byte 32) 256)

;; 16-slot GE callback table.
(def-th-array *ge-cb-used* (unsigned-byte 8) 16)
(def-th-array *ge-cb-sig-fn* (unsigned-byte 32) 16)
(def-th-array *ge-cb-sig-arg* (unsigned-byte 32) 16)
(def-th-array *ge-cb-fin-fn* (unsigned-byte 32) 16)
(def-th-array *ge-cb-fin-arg* (unsigned-byte 32) 16)

;; Deferred async SIGNAL_HANDLER_CONTINUE callback FIFO (32 slots).
(def-th-array *ge-pend-cb-qid* (unsigned-byte 32) 32)
(def-th-array *ge-pend-cb-fn* (unsigned-byte 32) 32)
(def-th-array *ge-pend-cb-id* (unsigned-byte 32) 32)
(def-th-array *ge-pend-cb-arg* (unsigned-byte 32) 32)
(def-th-array *ge-pend-cb-pc* (unsigned-byte 32) 32)

;; Saved CPU contexts for nested guest callback invocations (up to +ge-cb-nest-max+).
(def-th-array *ge-cb-gpr* (unsigned-byte 64) 128)     ; 32 * 4
(def-th-array *ge-cb-fpr* (unsigned-byte 32) 128)     ; 32 * 4
(def-th-array *ge-cb-vfr* (unsigned-byte 32) 512)     ; 128 * 4
(def-th-array *ge-cb-vfc* (unsigned-byte 32) 64)      ; 16 * 4
(def-th-array *ge-cb-misc* (unsigned-byte 64) 32)     ; 8 * 4

;;; ---- Guest address resolution via PSP-MAP + GUEST-RANGE-P -------------------------------

(defun ge-map-range (addr len)
  "Resolve guest range [ADDR, ADDR+LEN) via PSP-MAP + GUEST-RANGE-P to a contiguous
   physical base address, or return #xFFFFFFFF if unmapped or crossing a mirror boundary."
  (declare (type u32 addr len))
  (if (or (= len 0) (not (guest-range-p addr len)))
      #xFFFFFFFF
      (let ((p0 (psp-map addr))
            (p1 (psp-map (wrap 32 (+ addr len -1)))))
        (if (and (/= p0 #xFFFFFFFF) (/= p1 #xFFFFFFFF)
                 (= (wrap 32 (- p1 p0)) (wrap 32 (1- len))))
            p0
            #xFFFFFFFF))))

(defun ge-phys-addr (addr)
  "Physical address for ADDR via PSP-MAP (collapsing RAM/VRAM mirrors), or masked fallback."
  (declare (type u32 addr))
  (let ((p (psp-map addr)))
    (if (= p #xFFFFFFFF) (logand addr #x1FFFFFFF) p)))

;;; ---- Initialization & FIFO free-pool helpers --------------------------------------------

(defun ge-clear-slot (s)
  "Reset all per-slot metadata for display-list slot S and mark it free."
  (declare (type u32 s))
  (setf (aref *dl-state* s) +dl-free+ (aref *dl-start* s) 0 (aref *dl-pc* s) 0
        (aref *dl-stall* s) 0 (aref *dl-cbid* s) -1 (aref *dl-ctx* s) 0
        (aref *dl-ctx-saved* s) 0 (aref *dl-started* s) 0
        (aref *dl-stack-addr* s) 0 (aref *dl-stack-max* s) 0 (aref *dl-stack-depth* s) 0
        (aref *dl-pause-pending* s) 0 (aref *dl-pause-arg* s) 0 (aref *dl-sync-pending* s) 0
        (aref *dl-cap-logged* s) 0 (aref *dl-done-seq* s) 0)
  nil)

(defun ge-free-ring-reset ()
  "Refill the 64-slot display-list free ring in slot order 0..63."
  (dotimes (i +ge-max-lists+)
    (setf (aref *dl-free-ring* i) i))
  (setq *dl-free-head* 0 *dl-free-count* +ge-max-lists+)
  nil)

(defun ge-hle-reset ()
  "Reset GE architectural state, display-list queue, free pool, callbacks, and eDRAM state."
  (ge-reset *ge*)
  ;; Hardware power-on GE register file holds each command's opcode in bits 31..24 with
  ;; zero 24-bit operand ([PSPAUTOTESTS] tests/gpu/ge/context.expected: 17000000).
  (dotimes (op 256)
    (setf (aref (ge-cmds *ge*) op) (wrap 32 (ash op 24))))
  (dotimes (i +ge-max-lists+)
    (ge-clear-slot i)
    (setf (aref *dl-queue* i) 0))
  (dotimes (i +ge-max-cbs+)
    (setf (aref *ge-cb-used* i) 0 (aref *ge-cb-sig-fn* i) 0 (aref *ge-cb-sig-arg* i) 0
          (aref *ge-cb-fin-fn* i) 0 (aref *ge-cb-fin-arg* i) 0))
  (ge-free-ring-reset)
  (setq *dl-qcount* 0 *ge-running* 0 *ge-in-suspend-cb* 0 *ge-in-continue-cb* 0
        *ge-cb-depth* 0 *ge-intr-pending* 0 *ge-cb-bad-addr-logged* 0 *ge-cb-nest-logged* 0
        *ge-pend-cb-head* 0 *ge-pend-cb-tail* 0 *ge-pend-cb-count* 0
        *dl-done-seq-next* 0 *ge-break-gen* 0
        *ge-edram-size* (- +vram-end+ +vram-base+) *ge-edram-trans* 1024
        *ge-inited* 1)
  nil)

(defun ge-ensure-init ()
  (when (= *ge-inited* 0) (ge-hle-reset))
  nil)

(defun ge-slot->qid (s)
  (declare (type u32 s))
  (+ +ge-qid-base+ s))

(defun ge-qid->slot (qid)
  "Convert QID to slot index 0..63, or -1 if out of range."
  (declare (type u32 qid))
  (if (and (>= qid +ge-qid-base+) (< qid (+ +ge-qid-base+ +ge-max-lists+)))
      (- qid +ge-qid-base+)
      -1))

(defun ge-queue-pos (s)
  "Index of slot S in *DL-QUEUE*, or -1 if not queued."
  (declare (type u32 s))
  (let ((found -1))
    (declare (type (signed-byte 32) found))
    (dotimes (i *dl-qcount*)
      (when (= (aref *dl-queue* i) s) (setq found i)))
    found))

(defun ge-alloc-slot ()
  "Pop the next free display-list slot from the FIFO free ring. When the ring is empty,
   evict the oldest unlinked completed slot in FIFO order so ListSync-only callers do not
   exhaust the 64-slot pool; return -1 only when all 64 slots remain active/queued."
  (if (> *dl-free-count* 0)
      (let ((s (aref *dl-free-ring* *dl-free-head*)))
        (setq *dl-free-head* (mod (+ *dl-free-head* 1) +ge-max-lists+)
              *dl-free-count* (- *dl-free-count* 1))
        s)
      (let ((best -1) (best-seq 0))
        (declare (type (signed-byte 32) best) (type u32 best-seq))
        (dotimes (i +ge-max-lists+)
          (when (and (= (aref *dl-state* i) +dl-completed+)
                     (< (ge-queue-pos i) 0)
                     (or (< best 0) (< (aref *dl-done-seq* i) best-seq)))
            (setq best i best-seq (aref *dl-done-seq* i))))
        (when (>= best 0)
          (ge-clear-slot best))
        best)))

(defun ge-release-slot (s)
  "Return slot S to the tail of the FIFO free ring and mark it free."
  (declare (type u32 s))
  (when (/= (aref *dl-state* s) +dl-free+)
    (ge-clear-slot s)
    (let ((tail (mod (+ *dl-free-head* *dl-free-count*) +ge-max-lists+)))
      (setf (aref *dl-free-ring* tail) s)
      (setq *dl-free-count* (+ *dl-free-count* 1))))
  nil)

(defun ge-free-completed-slots ()
  "Free every unlinked completed display-list slot (called by sceGeDrawSync(0) once queue is idle)."
  (dotimes (i +ge-max-lists+)
    (when (and (= (aref *dl-state* i) +dl-completed+) (< (ge-queue-pos i) 0))
      (ge-release-slot i)))
  nil)

(defun ge-queue-remove-at (pos)
  "Remove entry POS from *DL-QUEUE*, shifting subsequent entries left."
  (declare (type u32 pos))
  (let ((j pos))
    (loop while (< (1+ j) *dl-qcount*) do
      (setf (aref *dl-queue* j) (aref *dl-queue* (1+ j)))
      (setq j (1+ j))))
  (setq *dl-qcount* (- *dl-qcount* 1))
  nil)

(defun ge-queue-push-back (s)
  (declare (type u32 s))
  (setf (aref *dl-queue* *dl-qcount*) s)
  (setq *dl-qcount* (+ *dl-qcount* 1))
  nil)

(defun ge-queue-push-front (s)
  (declare (type u32 s))
  (let ((j *dl-qcount*))
    (loop while (> j 0) do
      (setf (aref *dl-queue* j) (aref *dl-queue* (1- j)))
      (setq j (1- j))))
  (setf (aref *dl-queue* 0) s)
  (setq *dl-qcount* (+ *dl-qcount* 1))
  nil)

;;; ---- PspGeContext save & restore ([PSPAUTOTESTS] tests/gpu/ge/{context,get,break}) ------

;; The exact GE command register ranges persisted in PspGeContext (213 registers starting at
;; word offset 17; LIGHTINGENABLE 0x17 lands at word 26, and total saved words = 383 <= 386
;; so context.context[386] is untouched).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *ge-ctx-cmd-ranges*
    '((#x00 . #x02) (#x10 . #x10) (#x12 . #x28) (#x2C . #x33) (#x36 . #x38)
      (#x42 . #x4D) (#x50 . #x51) (#x53 . #x58) (#x5B . #xB5) (#xB8 . #xC3)
      (#xC5 . #xD0) (#xD2 . #xE9) (#xEB . #xEC) (#xEE . #xEE) (#xF0 . #xF6)
      (#xF8 . #xF9))))

(defmacro do-ge-ctx-cmds ((op-var off-var) &body body)
  (let ((forms nil) (idx 17))
    (dolist (r *ge-ctx-cmd-ranges*)
      (let* ((lo (car r)) (hi (cdr r)) (cnt (+ (- hi lo) 1)))
        (push `(dotimes (k ,cnt)
                 (let ((,op-var (+ ,lo k)) (,off-var (+ ,idx k)))
                   (declare (type u32 ,op-var ,off-var))
                   ,@body))
              forms)
        (setq idx (+ idx cnt))))
    `(progn ,@(nreverse forms))))

(defun ge-busy-p ()
  "1 when the GE is actively executing or stalled (sceGeSaveContext / RestoreContext busy)."
  (cond
    ((= *ge-in-continue-cb* 1) 1)
    ((= *ge-in-suspend-cb* 1) 0)
    ((= *dl-qcount* 0) 0)
    (t (let ((st (aref *dl-state* (aref *dl-queue* 0))))
         (if (or (= st +dl-drawing+) (= st +dl-stall+)) 1 0)))))

(defun ge-save-ctx-to (addr)
  "Write GE context to guest address ADDR (383 u32 words; word 386 untouched) -> 1 ok, 0 invalid ptr."
  (declare (type u32 addr))
  (let ((p (ge-map-range addr +ge-ctx-bytes+)) (g *ge*))
    (if (= p #xFFFFFFFF)
        0
        (progn
          (put32 (+ p 0) 0)
          (put32 (+ p 4) (ge-pc g))
          (put32 (+ p 8) (ge-stall g))
          (put32 (+ p 12) (ge-base g))
          (put32 (+ p 16) 0)
          (put32 (+ p 20) (ge-vaddr g))
          (put32 (+ p 24) (ge-iaddr g))
          (put32 (+ p 28) (ge-offset-addr g))
          (dotimes (i 9) (put32 (+ p (* (+ 8 i) 4)) 0))
          (do-ge-ctx-cmds (op off)
            (put32 (+ p (* off 4)) (aref (ge-cmds g) op)))
          ;; Matrix upload indices (words 230..234) and 148 matrix floats (words 235..382).
          (put32 (+ p (* 230 4)) (ge-bone-idx g))
          (put32 (+ p (* 231 4)) (ge-world-idx g))
          (put32 (+ p (* 232 4)) (ge-view-idx g))
          (put32 (+ p (* 233 4)) (ge-proj-idx g))
          (put32 (+ p (* 234 4)) (ge-tgen-idx g))
          (dotimes (i 96) (put32 (+ p (* (+ 235 i) 4)) (aref (ge-bone-mtx g) i)))
          (dotimes (i 12) (put32 (+ p (* (+ 331 i) 4)) (aref (ge-world-mtx g) i)))
          (dotimes (i 12) (put32 (+ p (* (+ 343 i) 4)) (aref (ge-view-mtx g) i)))
          (dotimes (i 16) (put32 (+ p (* (+ 355 i) 4)) (aref (ge-proj-mtx g) i)))
          (dotimes (i 12) (put32 (+ p (* (+ 371 i) 4)) (aref (ge-tgen-mtx g) i)))
          1))))

(defun ge-restore-ctx-from (addr)
  "Restore GE context from guest address ADDR -> 1 ok, 0 invalid ptr."
  (declare (type u32 addr))
  (let ((p (ge-map-range addr +ge-ctx-bytes+)) (g *ge*))
    (if (= p #xFFFFFFFF)
        0
        (progn
          (setf (ge-vaddr g) (mem-read 32 (+ p 20) :le)
                (ge-iaddr g) (mem-read 32 (+ p 24) :le)
                (ge-offset-addr g) (mem-read 32 (+ p 28) :le))
          (do-ge-ctx-cmds (op off)
            (setf (aref (ge-cmds g) op) (mem-read 32 (+ p (* off 4)) :le)))
          (setf (ge-base g) (wrap 32 (ash (ldb (byte 8 16) (aref (ge-cmds g) +ge-cmd-base+)) 24))
                (ge-bone-idx g) (wrap 8 (mem-read 32 (+ p (* 230 4)) :le))
                (ge-world-idx g) (wrap 8 (mem-read 32 (+ p (* 231 4)) :le))
                (ge-view-idx g) (wrap 8 (mem-read 32 (+ p (* 232 4)) :le))
                (ge-proj-idx g) (wrap 8 (mem-read 32 (+ p (* 233 4)) :le))
                (ge-tgen-idx g) (wrap 8 (mem-read 32 (+ p (* 234 4)) :le)))
          (dotimes (i 96) (setf (aref (ge-bone-mtx g) i) (mem-read 32 (+ p (* (+ 235 i) 4)) :le)))
          (dotimes (i 12) (setf (aref (ge-world-mtx g) i) (mem-read 32 (+ p (* (+ 331 i) 4)) :le)))
          (dotimes (i 12) (setf (aref (ge-view-mtx g) i) (mem-read 32 (+ p (* (+ 343 i) 4)) :le)))
          (dotimes (i 16) (setf (aref (ge-proj-mtx g) i) (mem-read 32 (+ p (* (+ 355 i) 4)) :le)))
          (dotimes (i 12) (setf (aref (ge-tgen-mtx g) i) (mem-read 32 (+ p (* (+ 371 i) 4)) :le)))
          1))))

;;; ---- Guest callback invocation on *CPU* -------------------------------------------------

(defun ge-cb-save-cpu (d)
  (declare (type u32 d))
  (let ((c *cpu*))
    (dotimes (k 32)
      (setf (aref *ge-cb-gpr* (+ (* d 32) k)) (aref (mips-gpr c) k)
            (aref *ge-cb-fpr* (+ (* d 32) k)) (aref (mips-fpr c) k)))
    (dotimes (k 128) (setf (aref *ge-cb-vfr* (+ (* d 128) k)) (aref (mips-vfr c) k)))
    (dotimes (k 16) (setf (aref *ge-cb-vfc* (+ (* d 16) k)) (aref (mips-vfc c) k)))
    (setf (aref *ge-cb-vfc* (* d 16)) (mips-pfxs c)
          (aref *ge-cb-vfc* (+ (* d 16) 1)) (mips-pfxt c)
          (aref *ge-cb-vfc* (+ (* d 16) 2)) (mips-pfxd c)
          (aref *ge-cb-misc* (* d 8)) (mips-hi c)
          (aref *ge-cb-misc* (+ (* d 8) 1)) (mips-lo c)
          (aref *ge-cb-misc* (+ (* d 8) 2)) (mips-pc c)
          (aref *ge-cb-misc* (+ (* d 8) 3)) (mips-npc c)
          (aref *ge-cb-misc* (+ (* d 8) 4)) (mips-fcr31 c)
          (aref *ge-cb-misc* (+ (* d 8) 5)) (mips-llbit c)
          (aref *ge-cb-misc* (+ (* d 8) 6)) (logior (ash (mips-slota c) 8) (mips-slotk c))))
  nil)

(defun ge-cb-load-cpu (d)
  (declare (type u32 d))
  (let ((c *cpu*))
    (dotimes (k 32)
      (setf (aref (mips-gpr c) k) (aref *ge-cb-gpr* (+ (* d 32) k))
            (aref (mips-fpr c) k) (aref *ge-cb-fpr* (+ (* d 32) k))))
    (dotimes (k 128) (setf (aref (mips-vfr c) k) (aref *ge-cb-vfr* (+ (* d 128) k))))
    (dotimes (k 16) (setf (aref (mips-vfc c) k) (aref *ge-cb-vfc* (+ (* d 16) k))))
    (setf (mips-pfxs c) (aref *ge-cb-vfc* (* d 16))
          (mips-pfxt c) (aref *ge-cb-vfc* (+ (* d 16) 1))
          (mips-pfxd c) (aref *ge-cb-vfc* (+ (* d 16) 2))
          (mips-hi c) (aref *ge-cb-misc* (* d 8))
          (mips-lo c) (aref *ge-cb-misc* (+ (* d 8) 1))
          (mips-pc c) (wrap 32 (aref *ge-cb-misc* (+ (* d 8) 2)))
          (mips-npc c) (wrap 32 (aref *ge-cb-misc* (+ (* d 8) 3)))
          (mips-fcr31 c) (wrap 32 (aref *ge-cb-misc* (+ (* d 8) 4)))
          (mips-llbit c) (wrap 8 (aref *ge-cb-misc* (+ (* d 8) 5)))
          (mips-slotk c) (wrap 8 (aref *ge-cb-misc* (+ (* d 8) 6)))
          (mips-slota c) (wrap 32 (ash (aref *ge-cb-misc* (+ (* d 8) 6)) -8))
          (mips-fcch c) 0
          (mips-nnpc c) (wrap 32 (+ (mips-npc c) 4))
          (mips-bd c) 0 (mips-jmp c) 0 (mips-exc c) 0))
  nil)

(defun ge-invoke-cb (qid func id arg pc-after-end)
  "Invoke a guest GE signal/finish callback FUNC(ID, ARG, A2) synchronously on *CPU*."
  (declare (type u32 qid func id arg pc-after-end))
  (when (/= func 0)
    (cond
      ((or (/= (logand func 3) 0) (= (ge-map-range func 4) #xFFFFFFFF))
       (when (= *ge-cb-bad-addr-logged* 0)
         (setq *ge-cb-bad-addr-logged* 1)
         (say 0 "ge: callback " (hex func 8) " (list " (hex qid 8)
              ") is unmapped or misaligned; skipping")))
      ((>= *ge-cb-depth* +ge-cb-nest-max+)
       (when (= *ge-cb-nest-logged* 0)
         (setq *ge-cb-nest-logged* 1)
         (say 0 "ge: callback " (hex func 8) " (list " (hex qid 8)
              ") exceeded max nesting depth " (udec +ge-cb-nest-max+) "; skipping")))
      (t
       (let ((d *ge-cb-depth*)
             (old-ret *ge-cb-ret*)
             (old-sw *hle-switched*)
             (old-rs *hle-resched*)
             (old-hi *hle-hi*)
             (a2 (if (>= *compiled-sdk-version* #x06060000) pc-after-end 0))
             (cur-sp (wrap 32 (aref (mips-gpr *cpu*) (psp-sp-reg)))))
         (ge-cb-save-cpu d)
         (setq *ge-cb-depth* (1+ d) *ge-cb-ret* 0)
         (let ((c *cpu*)
               (cb-sp (if (= cur-sp 0)
                          (wrap 32 (- (aref *th-stack* *th-cur*) 320))
                          (logand (wrap 32 (- cur-sp 64)) #xFFFFFFF0))))
           (setf (aref (mips-gpr c) (psp-arg-reg 0)) id
                 (aref (mips-gpr c) (psp-arg-reg 1)) arg
                 (aref (mips-gpr c) (psp-arg-reg 2)) a2
                 (aref (mips-gpr c) (psp-sp-reg)) cb-sp
                 (aref (mips-gpr c) (psp-gp-reg)) (if (/= (aref *th-gp* *th-cur*) 0)
                                                      (aref *th-gp* *th-cur*)
                                                      *mod-gp*)
                 (aref (mips-gpr c) (psp-link-reg)) (+ +stub-base+ 16)
                 (mips-pc c) func
                 (mips-npc c) (wrap 32 (+ func 4))
                 (mips-nnpc c) (wrap 32 (+ func 8))
                 (mips-bd c) 0 (mips-jmp c) 0 (mips-exc c) 0 (mips-slotk c) 0))
         (cpu-run *ge-cb-insn-limit*)
         (when (and (= *ge-cb-ret* 0) (= *cpu-stopped* 0))
           (say 0 "ge: callback " (hex func 8) " (list " (hex qid 8)
                ") exceeded " (udec *ge-cb-insn-limit*) " instructions without returning; aborting")
           (setq *cpu-stopped* 1 *cpu-faulted* 1))
         (let ((cb-rs *hle-resched*))
           (ge-cb-load-cpu d)
           (setq *ge-cb-depth* d *ge-cb-ret* old-ret
                 *hle-switched* old-sw
                 *hle-resched* (if (or (= old-rs 1) (= cb-rs 1)) 1 0)
                 *hle-hi* old-hi))))))
  nil)

(defun ge-pend-cb-push (qid func id arg pc-after-end)
  "Queue a deferred async SIGNAL_HANDLER_CONTINUE callback in FIFO order."
  (declare (type u32 qid func id arg pc-after-end))
  (when (and (/= func 0) (< *ge-pend-cb-count* +ge-max-pend-cbs+))
    (let ((tail *ge-pend-cb-tail*))
      (setf (aref *ge-pend-cb-qid* tail) qid
            (aref *ge-pend-cb-fn* tail) func
            (aref *ge-pend-cb-id* tail) id
            (aref *ge-pend-cb-arg* tail) arg
            (aref *ge-pend-cb-pc* tail) pc-after-end)
      (setq *ge-pend-cb-tail* (mod (+ tail 1) +ge-max-pend-cbs+)
            *ge-pend-cb-count* (1+ *ge-pend-cb-count*))))
  nil)

(defun ge-flush-pend-cbs ()
  "Deliver queued async SIGNAL_HANDLER_CONTINUE callbacks while CPU interrupts are enabled."
  (loop while (and (> *ge-pend-cb-count* 0) (= *cpu-stopped* 0) (/= (mips-ic *cpu*) 0)) do
    (let* ((h *ge-pend-cb-head*)
           (qid (aref *ge-pend-cb-qid* h))
           (fn (aref *ge-pend-cb-fn* h))
           (id (aref *ge-pend-cb-id* h))
           (arg (aref *ge-pend-cb-arg* h))
           (pc (aref *ge-pend-cb-pc* h)))
      (setq *ge-pend-cb-head* (mod (+ h 1) +ge-max-pend-cbs+)
            *ge-pend-cb-count* (1- *ge-pend-cb-count*))
      (setq *ge-in-continue-cb* 1)
      (ge-invoke-cb qid fn id arg pc)
      (setq *ge-in-continue-cb* 0)))
  nil)

;;; ---- Software SIGNAL call stack & SIGNAL/FINISH handling --------------------------------

(defun ge-sig-push (s ret-pc)
  "Push return PC, BASE, OFFSET_ADDR, and the 2-entry hardware CALL stack onto slot S's signal stack.
   Returns 1 on success, 0 on stack overflow (logged)."
  (declare (type u32 s ret-pc))
  (let ((sp (aref *dl-stack-depth* s))
        (cap (aref *dl-stack-max* s))
        (g *ge*))
    (if (and (< sp cap) (< sp +ge-max-sig-stack+))
        (progn
          (setf (aref *ge-sig-pc* sp) ret-pc
                (aref *ge-sig-base* sp) (ge-base g)
                (aref *ge-sig-base-cmd* sp) (aref (ge-cmds g) +ge-cmd-base+)
                (aref *ge-sig-offset* sp) (ge-offset-addr g)
                (aref *ge-sig-hw-sp* sp) (ge-call-sp g)
                (aref *ge-sig-hw-pc0* sp) (aref (ge-call-pc g) 0)
                (aref *ge-sig-hw-off0* sp) (aref (ge-call-offset g) 0)
                (aref *ge-sig-hw-pc1* sp) (aref (ge-call-pc g) 1)
                (aref *ge-sig-hw-off1* sp) (aref (ge-call-offset g) 1)
                (aref *dl-stack-depth* s) (1+ sp)
                ;; SIGNAL CALL starts with a fresh 2-entry hardware CALL stack ([PSPAUTOTESTS] callstack/depth)
                (ge-call-sp g) 0)
          (let ((saddr (aref *dl-stack-addr* s)))
            (when (/= saddr 0)
              (let ((p (ge-map-range (wrap 32 (+ saddr (* sp 32))) 32)))
                (when (/= p #xFFFFFFFF)
                  (put32 (+ p 0) ret-pc)
                  (put32 (+ p 4) (ge-base g))
                  (put32 (+ p 8) (ge-offset-addr g))
                  (put32 (+ p 12) (aref *ge-sig-hw-sp* sp))
                  (put32 (+ p 16) (aref *ge-sig-hw-pc0* sp))
                  (put32 (+ p 20) (aref *ge-sig-hw-off0* sp))
                  (put32 (+ p 24) (aref *ge-sig-hw-pc1* sp))
                  (put32 (+ p 28) (aref *ge-sig-hw-off1* sp))))))
          1)
        (progn
          (say 0 "ge: SIGNAL CALL stack overflow on list " (hex (ge-slot->qid s) 8)
               " (depth " (udec sp) ", cap " (udec cap) "); skipping call")
          0))))

(defun ge-sig-pop (s)
  "Pop a signal-call frame from slot S, restoring PC, BASE, OFFSET_ADDR, and hardware CALL stack."
  (declare (type u32 s))
  (let ((sp (aref *dl-stack-depth* s)) (g *ge*))
    (when (> sp 0)
      (let ((prev (1- sp)))
        (setf (aref *dl-stack-depth* s) prev
              (ge-pc g) (aref *ge-sig-pc* prev)
              (ge-base g) (aref *ge-sig-base* prev)
              (aref (ge-cmds g) +ge-cmd-base+) (aref *ge-sig-base-cmd* prev)
              (ge-offset-addr g) (aref *ge-sig-offset* prev)
              (ge-call-sp g) (aref *ge-sig-hw-sp* prev)
              (aref (ge-call-pc g) 0) (aref *ge-sig-hw-pc0* prev)
              (aref (ge-call-offset g) 0) (aref *ge-sig-hw-off0* prev)
              (aref (ge-call-pc g) 1) (aref *ge-sig-hw-pc1* prev)
              (aref (ge-call-offset g) 1) (aref *ge-sig-hw-off1* prev)))))
  nil)

(defun ge-set-buf-addr (lo-op hi-op addr)
  "Update a GE low-24 / high-8 buffer register pair (used by SIGNAL RTBP/OTBP/RCBP/OCBP)."
  (declare (type u32 lo-op hi-op addr))
  (let* ((g *ge*)
         (lo (logior (ash lo-op 24) (ldb (byte 24 0) addr)))
         (old-hi (aref (ge-cmds g) hi-op))
         (hi (logior (logand old-hi #xFF00FFFF) (ash (ldb (byte 8 24) addr) 16))))
    (setf (aref (ge-cmds g) lo-op) lo
          (aref (ge-cmds g) hi-op) hi))
  nil)

(defun ge-complete-head (s with-finish fin-arg pc-after-end)
  "Complete head display-list slot S: mark completed, run FINISH cb while still linked,
   then unlink, restore saved context, and wake draw/list waiters."
  (declare (type u32 s with-finish fin-arg pc-after-end))
  (let ((cbid (aref *dl-cbid* s))
        (ctx (aref *dl-ctx* s))
        (ctx-saved (aref *dl-ctx-saved* s))
        (qid (ge-slot->qid s))
        (bgen *ge-break-gen*))
    (setq *dl-done-seq-next* (wrap 32 (+ *dl-done-seq-next* 1)))
    (setf (aref *dl-pc* s) pc-after-end
          (aref *dl-state* s) +dl-completed+
          (aref *dl-done-seq* s) *dl-done-seq-next*
          (aref *dl-pause-pending* s) 0
          (aref *dl-sync-pending* s) 0)
    ;; Deliver any earlier async SIGNAL_HANDLER_CONTINUE callbacks before FINISH.
    (ge-flush-pend-cbs)
    ;; FINISH callback observes list's final GE state BEFORE saved context is restored
    ;; and while slot S is still linked on the queue ([PSPAUTOTESTS] callbackstate, queue2).
    (when (and (= *ge-break-gen* bgen) (= *cpu-stopped* 0)
               (= with-finish 1) (>= cbid 0) (< cbid +ge-max-cbs+) (= (aref *ge-cb-used* cbid) 1))
      (let ((fn (aref *ge-cb-fin-fn* cbid))
            (arg (aref *ge-cb-fin-arg* cbid)))
        (when (/= fn 0)
          (setq *ge-in-suspend-cb* 1)
          (ge-invoke-cb qid fn fin-arg arg pc-after-end)
          (setq *ge-in-suspend-cb* 0))))
    (when (= *ge-break-gen* bgen)
      (when (and (> *dl-qcount* 0) (= (aref *dl-queue* 0) s))
        (ge-queue-remove-at 0))
      (when (and (= ctx-saved 1) (/= ctx 0))
        (ge-restore-ctx-from ctx))
      ;; Wake draw waiters before list waiters ([PSPAUTOTESTS] tests/gpu/ge/breakwait.expected).
      (let ((woke-draw (if (= *dl-qcount* 0) (kcore-release-all +wt-ge-draw+ 0 0) 0)))
        (declare (type u32 woke-draw))
        (kcore-release-all +wt-ge-list+ qid 0)
        (when (> woke-draw 0)
          (ge-free-completed-slots)))))
  nil)

(defun ge-handle-signal (s sig-pc end-word pc-after-end)
  "Process a SIGNAL + END pair on active slot S -> 1 to keep running slot S, 0 to stop kick."
  (declare (type u32 s sig-pc end-word pc-after-end))
  (let* ((g *ge*)
         (beh (ge-signal-behavior g))
         (sig-arg (ge-signal-arg g))
         (end-arg (ldb (byte 16 0) end-word))
         (addr32 (logior (ash sig-arg 16) end-arg))
         (cbid (aref *dl-cbid* s))
         (qid (ge-slot->qid s)))
    (setf (ge-pc g) pc-after-end
          (aref *dl-pc* s) pc-after-end)
    (cond
      ((= beh #x00) 1)
      ((= beh #x08) ; SYNC: swallow the next FINISH + END pair ([PSPAUTOTESTS] signals/sync)
       (setf (aref *dl-sync-pending* s) 1) 1)
      ((= beh #x03) ; HANDLER_PAUSE: mark paused now, deliver callback & pause at next FINISH + END
       (setf (aref *dl-pause-pending* s) 1
             (aref *dl-pause-arg* s) sig-arg
             (aref *dl-state* s) +dl-paused+)
       1)
      ((= beh #x02)
       ;; SIGNAL_HANDLER_CONTINUE queues the callback asynchronously and lets the GE
       ;; keep executing commands without pausing ([PSPAUTOTESTS] signals/continue).
       (when (and (>= cbid 0) (< cbid +ge-max-cbs+) (= (aref *ge-cb-used* cbid) 1))
         (let ((fn (aref *ge-cb-sig-fn* cbid))
               (arg (aref *ge-cb-sig-arg* cbid)))
           (when (/= fn 0)
             (ge-pend-cb-push qid fn sig-arg arg pc-after-end))))
       1)
      ((= beh #x01)
       ;; Under SDK < 2.00, HANDLER_SUSPEND reports list state PAUSED (4) during callback;
       ;; under SDK >= 2.00 it stays DRAWING (2) ([PSPAUTOTESTS] signals/suspend, callbackstate).
       (let ((old-sdk-susp (if (< *compiled-sdk-version* #x02000000) 1 0))
             (bgen *ge-break-gen*))
         (ge-flush-pend-cbs)
         (when (and (= *ge-break-gen* bgen) (= *cpu-stopped* 0))
           (when (= old-sdk-susp 1)
             (setf (aref *dl-state* s) +dl-paused+))
           (when (and (>= cbid 0) (< cbid +ge-max-cbs+) (= (aref *ge-cb-used* cbid) 1))
             (let ((fn (aref *ge-cb-sig-fn* cbid))
                   (arg (aref *ge-cb-sig-arg* cbid)))
               (when (/= fn 0)
                 (setq *ge-in-suspend-cb* 1)
                 (ge-invoke-cb qid fn sig-arg arg pc-after-end)
                 (setq *ge-in-suspend-cb* 0))))
           (when (and (= *ge-break-gen* bgen) (= old-sdk-susp 1)
                      (> *dl-qcount* 0) (= (aref *dl-queue* 0) s)
                      (= (aref *dl-state* s) +dl-paused+))
             (setf (aref *dl-state* s) +dl-drawing+)))
         ;; Callback may have called sceGeBreak / sceGeListUpdateStallAddr.
         (if (and (= *ge-break-gen* bgen) (= *cpu-stopped* 0)
                  (> *dl-qcount* 0) (= (aref *dl-queue* 0) s)
                  (= (aref *dl-state* s) +dl-drawing+))
             1
             0)))
      ((= beh #x10) ; JUMP
       (setf (ge-pc g) (logand addr32 #xFFFFFFFC)) 1)
      ((= beh #x11) ; CALL
       (when (= (ge-sig-push s pc-after-end) 1)
         (setf (ge-pc g) (logand addr32 #xFFFFFFFC)))
       1)
      ((= beh #x12) ; RET
       (ge-sig-pop s) 1)
      ((= beh #x13) ; RJUMP (relative to SIGNAL command PC)
       (setf (ge-pc g) (logand (wrap 32 (+ sig-pc addr32)) #xFFFFFFFC)) 1)
      ((= beh #x14) ; RCALL (relative to SIGNAL command PC)
       (when (= (ge-sig-push s pc-after-end) 1)
         (setf (ge-pc g) (logand (wrap 32 (+ sig-pc addr32)) #xFFFFFFFC)))
       1)
      ((= beh #x15) ; OJUMP (relative to OFFSET_ADDR)
       (setf (ge-pc g) (logand (wrap 32 (+ (ge-offset-addr g) addr32)) #xFFFFFFFC)) 1)
      ((= beh #x16) ; OCALL (relative to OFFSET_ADDR)
       (when (= (ge-sig-push s pc-after-end) 1)
         (setf (ge-pc g) (logand (wrap 32 (+ (ge-offset-addr g) addr32)) #xFFFFFFFC)))
       1)
      ((and (>= beh #x20) (<= beh #x27)) ; RTBP0..7
       (let ((lvl (- beh #x20)))
         (ge-set-buf-addr (+ +ge-cmd-tex-addr0+ lvl) (+ +ge-cmd-tex-buf-width0+ lvl)
                          (wrap 32 (+ sig-pc addr32))))
       1)
      ((and (>= beh #x28) (<= beh #x2F)) ; OTBP0..7
       (let ((lvl (- beh #x28)))
         (ge-set-buf-addr (+ +ge-cmd-tex-addr0+ lvl) (+ +ge-cmd-tex-buf-width0+ lvl)
                          (wrap 32 (+ (ge-offset-addr g) addr32))))
       1)
      ((= beh #x30) ; RCBP
       (ge-set-buf-addr +ge-cmd-clut-buf-ptr+ +ge-cmd-clut-buf-width+ (wrap 32 (+ sig-pc addr32))) 1)
      ((= beh #x38) ; OCBP
       (ge-set-buf-addr +ge-cmd-clut-buf-ptr+ +ge-cmd-clut-buf-width+
                        (wrap 32 (+ (ge-offset-addr g) addr32))) 1)
      ((or (= beh #xF0) (= beh #xFF)) ; BREAK1 / BREAK2
       (setf (aref *dl-state* s) +dl-paused+) 0)
      (t 1))))

;;; ---- Declarative GE display-list runner -------------------------------------------------

(defun ge-run-queue ()
  "Advance queued GE display lists using ISA.GE:GE-EXECUTE until empty, stalled, or paused."
  (ge-ensure-init)
  (when (= *ge-running* 0)
    (setq *ge-running* 1)
    (let ((g *ge*) (steps 0) (keep-going 1))
      (declare (type u32 steps keep-going))
      (loop while (and (= keep-going 1) (= *cpu-stopped* 0) (> *dl-qcount* 0) (< steps +ge-kick-cmd-limit+)) do
        (let ((s (aref *dl-queue* 0)))
          (if (and (= (aref *dl-state* s) +dl-paused+)
                   (= (aref *dl-pause-pending* s) 0))
              (setq keep-going 0)
              (progn
                ;; First time slot S starts executing: snapshot optional context and reset
                ;; per-list addressing/call-stack state ([PSPAUTOTESTS] context.cpp, break.cpp).
                (when (= (aref *dl-started* s) 0)
                  (setf (aref *dl-started* s) 1)
                  (when (and (/= (aref *dl-ctx* s) 0) (= (ge-save-ctx-to (aref *dl-ctx* s)) 1))
                    (setf (aref *dl-ctx-saved* s) 1))
                  (setf (ge-offset-addr g) 0
                        (ge-call-sp g) 0
                        (aref *dl-stack-depth* s) 0))
                (setf (ge-pc g) (aref *dl-pc* s)
                      (ge-stall g) (aref *dl-stall* s))
                (when (= (aref *dl-pause-pending* s) 0)
                  (setf (aref *dl-state* s) +dl-drawing+))
                ;; Inner command loop for head slot S.
                (let ((slot-active 1))
                  (declare (type u8 slot-active))
                  (loop while (and (= slot-active 1) (= *cpu-stopped* 0) (< steps +ge-kick-cmd-limit+)) do
                    (let* ((pc (logand (ge-pc g) #xFFFFFFFC))
                           (stall (logand (aref *dl-stall* s) #xFFFFFFFC))
                           (p (ge-map-range pc 4)))
                      (setf (ge-stall g) stall)
                      (cond
                        ;; Stall check before fetching the command at PC.
                        ((and (/= stall 0) (= (ge-phys-addr pc) (ge-phys-addr stall)))
                         (setf (aref *dl-pc* s) pc)
                         ;; Keep state PAUSED (4) if a PAUSE signal is pending ([PSPAUTOTESTS] queue2).
                         (when (= (aref *dl-pause-pending* s) 0)
                           (setf (aref *dl-state* s) +dl-stall+))
                         (ge-flush-pend-cbs)
                         (setq slot-active 0 keep-going 0))
                        ;; Guard against invalid guest fetch addresses.
                        ((= p #xFFFFFFFF)
                         (say 0 "ge: display list fetch at unmapped address " (hex pc 8) "; halting list")
                         (ge-complete-head s 0 0 pc)
                         (setq slot-active 0))
                        (t
                         (let* ((word (mem-read 32 p :le))
                                (op (ldb (byte 8 24) word)))
                           ;; When CPU interrupts are suspended (mips-ic = 0), defer GE SIGNAL/FINISH/END
                           ;; interrupt delivery until sceKernelCpuResumeIntr re-enables interrupts
                           ;; ([PSPAUTOTESTS] tests/gpu/ge/intrsuspend).
                           (if (and (= (mips-ic *cpu*) 0)
                                    (or (= op +ge-cmd-finish+) (= op +ge-cmd-signal+) (= op +ge-cmd-end+)))
                               (progn
                                 (setf (aref *dl-pc* s) pc)
                                 (setq *ge-intr-pending* 1 slot-active 0 keep-going 0))
                               (progn
                                 (setf (ge-pc g) pc
                                       (ge-signal-pending g) 0
                                       (ge-finish-pending g) 0
                                       (ge-halted g) 0)
                                 (ge-execute g word)
                                 (hle-eat +ge-cmd-est-cycles+)
                                 (setq steps (1+ steps))
                                 (when (= (ge-jump-pending g) 0)
                                   (setf (ge-pc g) (wrap 32 (+ pc 4))))
                                 (cond
                                   ;; SIGNAL is always paired with the immediately following END word.
                                   ((= (ge-signal-pending g) 1)
                                    (let* ((end-pc (logand (ge-pc g) #xFFFFFFFC))
                                           (ep (ge-map-range end-pc 4))
                                           (end-word (if (/= ep #xFFFFFFFF)
                                                         (mem-read 32 ep :le)
                                                         (ash +ge-cmd-end+ 24)))
                                           (pc-after-end (wrap 32 (+ end-pc 4))))
                                      (ge-execute g end-word)
                                      (hle-eat +ge-cmd-est-cycles+)
                                      (setq steps (1+ steps))
                                      (setf (ge-halted g) 0)
                                      (when (= (ge-handle-signal s pc end-word pc-after-end) 0)
                                        (setq slot-active 0 keep-going 0))))
                                   ;; FINISH is paired with the immediately following END word.
                                   ((= (ge-finish-pending g) 1)
                                    (let* ((fin-arg (ge-finish-arg g))
                                           (end-pc (logand (ge-pc g) #xFFFFFFFC))
                                           (ep (ge-map-range end-pc 4))
                                           (end-word (if (/= ep #xFFFFFFFF)
                                                         (mem-read 32 ep :le)
                                                         (ash +ge-cmd-end+ 24)))
                                           (pc-after-end (wrap 32 (+ end-pc 4))))
                                      (ge-execute g end-word)
                                      (hle-eat +ge-cmd-est-cycles+)
                                      (setq steps (1+ steps))
                                      (setf (ge-halted g) 0 (ge-pc g) pc-after-end (aref *dl-pc* s) pc-after-end)
                                      (cond
                                        ;; Pending SIGNAL_SYNC swallows this FINISH + END and keeps running.
                                        ((= (aref *dl-sync-pending* s) 1)
                                         (setf (aref *dl-sync-pending* s) 0))
                                        ;; Pending SIGNAL_HANDLER_PAUSE delivers signal cb here and pauses.
                                        ((= (aref *dl-pause-pending* s) 1)
                                         (let ((parg (aref *dl-pause-arg* s))
                                               (cbid (aref *dl-cbid* s))
                                               (bgen *ge-break-gen*))
                                           (setf (aref *dl-pause-pending* s) 0
                                                 (aref *dl-state* s) +dl-paused+)
                                           (ge-flush-pend-cbs)
                                           (when (and (= *ge-break-gen* bgen) (= *cpu-stopped* 0)
                                                      (>= cbid 0) (< cbid +ge-max-cbs+)
                                                      (= (aref *ge-cb-used* cbid) 1))
                                             (let ((fn (aref *ge-cb-sig-fn* cbid))
                                                   (arg (aref *ge-cb-sig-arg* cbid)))
                                               (when (/= fn 0)
                                                 (setq *ge-in-suspend-cb* 1)
                                                 (ge-invoke-cb (ge-slot->qid s) fn parg arg pc-after-end)
                                                 (setq *ge-in-suspend-cb* 0))))
                                           (unless (and (= *ge-break-gen* bgen) (= *cpu-stopped* 0)
                                                        (> *dl-qcount* 0) (= (aref *dl-queue* 0) s)
                                                        (= (aref *dl-state* s) +dl-drawing+))
                                             (setq slot-active 0 keep-going 0))))
                                        (t
                                         (ge-complete-head s 1 fin-arg pc-after-end)
                                         (setq slot-active 0)))))
                                   ;; Bare END without preceding SIGNAL/FINISH completes the list.
                                   ((= (ge-halted g) 1)
                                    (let ((pc-after-end (ge-pc g)))
                                      (setf (ge-halted g) 0)
                                      (ge-complete-head s 0 0 pc-after-end)
                                      (setq slot-active 0)))))))))))
                  ;; Save PC on kick-cap exit so subsequent Sync calls resume instead of restarting.
                  (when (and (= slot-active 1) (= *cpu-stopped* 0) (>= steps +ge-kick-cmd-limit+))
                    (let ((cur-pc (logand (ge-pc g) #xFFFFFFFC)))
                      (setf (aref *dl-pc* s) cur-pc)
                      (when (= (aref *dl-cap-logged* s) 0)
                        (setf (aref *dl-cap-logged* s) 1)
                        (say 0 "ge: list " (hex (ge-slot->qid s) 8)
                             " hit " (udec +ge-kick-cmd-limit+) " command cap at pc " (hex cur-pc 8))))))))))
      (ge-flush-pend-cbs))
    (setq *ge-running* 0))
  nil)

(defun ge-check-pending-intr ()
  "Deliver deferred GE interrupts and async callbacks once CPU interrupts (mips-ic) are enabled."
  (when (and (/= (mips-ic *cpu*) 0) (= *ge-running* 0))
    (if (= *ge-intr-pending* 1)
        (progn
          (setq *ge-intr-pending* 0)
          (ge-run-queue))
        (when (> *ge-pend-cb-count* 0)
          (ge-flush-pend-cbs))))
  nil)

(defun ge-drain-drawing-head ()
  "Kick the display-list queue while the head list is still actively DRAWING (paused only by
   +ge-kick-cmd-limit+), up to +ge-sync-max-kicks+ kicks, halting runaway infinite loops."
  (when (/= (mips-ic *cpu*) 0)
    (let ((kicks 0))
      (declare (type u32 kicks))
      (loop
        (ge-run-queue)
        (setq kicks (1+ kicks))
        (when (or (= *cpu-stopped* 1) (= (mips-ic *cpu*) 0) (= *dl-qcount* 0)
                  (/= (aref *dl-state* (aref *dl-queue* 0)) +dl-drawing+))
          (return))
        (when (>= kicks +ge-sync-max-kicks+)
          (let ((s (aref *dl-queue* 0)))
            (say 0 "ge: list " (hex (ge-slot->qid s) 8) " exceeded " (udec +ge-sync-max-kicks+)
                 " sync kicks at pc " (hex (aref *dl-pc* s) 8) "; halting runaway list")
            (ge-complete-head s 0 0 (aref *dl-pc* s)))
          (return)))))
  nil)

;;; ---- Enqueue helper shared by sceGeListEnQueue / sceGeListEnQueueHead -------------------

(defun ge-enqueue-common (list-addr stall cbid arg head)
  (declare (type u32 list-addr stall cbid arg head))
  (ge-ensure-init)
  (let ((ctx 0) (num-stacks +ge-default-sig-stack+) (stacks 0) (err 0))
    (declare (type u32 ctx num-stacks stacks err))
    (cond
      ((or (= list-addr 0) (/= (logand list-addr 3) 0) (= (ge-map-range list-addr 4) #xFFFFFFFF)
           (and (/= stall 0) (or (/= (logand stall 3) 0) (= (ge-map-range stall 4) #xFFFFFFFF))))
       (setq err +ge-err-invalid-pointer+))
      ((and (/= cbid #xFFFFFFFF)
            (or (>= cbid +ge-max-cbs+) (= (aref *ge-cb-used* cbid) 0)))
       (setq err +ge-err-invalid-id+))
      ((and (= head 1) (> *dl-qcount* 0)
            (/= (aref *dl-state* (aref *dl-queue* 0)) +dl-paused+))
       (setq err +ge-err-invalid-value+))
      (t
       (when (/= arg 0)
         (let ((ap (ge-map-range arg 8)))
           (if (= ap #xFFFFFFFF)
               (setq err +ge-err-invalid-pointer+)
               (let ((sz (mem-read 32 ap :le)))
                 ;; Hardware always reads context pointer regardless of args.size
                 ;; ([PSPAUTOTESTS] tests/gpu/ge/enqueueparam.expected).
                 (setq ctx (mem-read 32 (+ ap 4) :le))
                 (when (and (/= ctx 0) (= (ge-map-range ctx +ge-ctx-bytes+) #xFFFFFFFF))
                   (setq err +ge-err-invalid-pointer+))
                 (when (and (= err 0) (>= sz 16))
                   (let ((ap16 (ge-map-range arg 16)))
                     (if (= ap16 #xFFFFFFFF)
                         (setq err +ge-err-invalid-pointer+)
                         (let ((ns (mem-read 32 (+ ap16 8) :le))
                               (sp (mem-read 32 (+ ap16 12) :le)))
                           (cond
                             ((>= ns +ge-max-sig-stack+)
                              (setq err +ge-err-invalid-size+))
                             (t
                              (setq num-stacks (if (= ns 0) +ge-default-sig-stack+ ns)
                                    stacks sp)
                              (when (and (/= stacks 0)
                                         (= (ge-map-range stacks (* num-stacks 32)) #xFFFFFFFF))
                                (setq err +ge-err-invalid-pointer+))))))))))))))
    ;; SDK >= 2.00 rejects duplicate active list/context/stack addresses with BUSY,
    ;; comparing physical addresses (mirror bits dropped) and checking stackAddr only
    ;; against started lists ([PSPAUTOTESTS] tests/gpu/ge/queue, queue2).
    (when (and (= err 0) (>= *compiled-sdk-version* #x02000000))
      (let ((lp (ge-phys-addr list-addr))
            (cp (ge-phys-addr ctx))
            (sp (ge-phys-addr stacks)))
        (dotimes (i *dl-qcount*)
          (let ((q (aref *dl-queue* i)))
            (when (or (= (ge-phys-addr (aref *dl-start* q)) lp)
                      (and (/= ctx 0) (= (ge-phys-addr (aref *dl-ctx* q)) cp))
                      (and (/= stacks 0) (= (aref *dl-started* q) 1)
                           (= (ge-phys-addr (aref *dl-stack-addr* q)) sp)))
              (setq err +ge-err-busy+))))))
    (if (/= err 0)
        err
        (let ((s (ge-alloc-slot)))
          (declare (type (signed-byte 32) s))
          (if (< s 0)
              +ge-err-out-of-memory+
              (progn
                (setf (aref *dl-start* s) list-addr
                      (aref *dl-pc* s) list-addr
                      (aref *dl-stall* s) stall
                      (aref *dl-cbid* s) (if (= cbid #xFFFFFFFF) -1 (wrap 32 cbid))
                      (aref *dl-ctx* s) ctx
                      (aref *dl-ctx-saved* s) 0
                      (aref *dl-started* s) 0
                      (aref *dl-stack-addr* s) stacks
                      (aref *dl-stack-max* s) num-stacks
                      (aref *dl-stack-depth* s) 0
                      (aref *dl-cap-logged* s) 0
                      (aref *dl-done-seq* s) 0)
                (if (= head 1)
                    ;; sceGeListEnQueueHead inserts at head in PAUSED state until sceGeContinue;
                    ;; a previously paused head (e.g. from sceGeBreak(0)) transitions to QUEUED
                    ;; so it resumes automatically once the new head finishes
                    ;; ([PSPAUTOTESTS] displaylist/state, callbackstate, displaylist/alignment).
                    (progn
                      (when (> *dl-qcount* 0)
                        (let ((prev (aref *dl-queue* 0)))
                          (when (= (aref *dl-state* prev) +dl-paused+)
                            (setf (aref *dl-state* prev) +dl-queued+))))
                      (setf (aref *dl-state* s) +dl-paused+)
                      (ge-queue-push-front s))
                    (progn
                      (setf (aref *dl-state* s) +dl-queued+)
                      (ge-queue-push-back s)
                      (ge-run-queue)))
                (ge-slot->qid s)))))))

;;; ---- sceGe_user HLE NIDs (19 functions, [PSPSDK] src/ge/sceGe_user.S) -------------------

(defphle #xE47E40E4 "sceGeEdramGetAddr" ()
  (ge-ensure-init)
  +vram-base+)

(defphle #x1F6752AD "sceGeEdramGetSize" ()
  (ge-ensure-init)
  *ge-edram-size*)

(defphle #x5BAA5439 "sceGeEdramSetSize" (size)
  (ge-ensure-init)
  (if (= size (- +vram-end+ +vram-base+))
      (progn (setq *ge-edram-size* size) 0)
      +ge-err-invalid-size+))

;; sceGe_driver kernel/driver eDRAM queries ([PSPAUTOTESTS] tests/gpu/ge/kernel/edramsize)
(defphle #x547EC5F0 "sceGeEdramGetHwSize" ()
  (ge-ensure-init)
  (- +vram-end+ +vram-base+))

(defphle #xD8633888 "sceGeEdramSetSizeDrv" (size)
  (ge-ensure-init)
  (if (= size (- +vram-end+ +vram-base+))
      (progn (setq *ge-edram-size* size) 0)
      +ge-err-invalid-size+))

(defphle #xB77905EA "sceGeEdramSetAddrTranslation" (width)
  (ge-ensure-init)
  (if (or (= width 0) (= width 512) (= width 1024) (= width 2048) (= width 4096))
      (let ((prev *ge-edram-trans*))
        (setq *ge-edram-trans* width)
        prev)
      +ge-err-invalid-value+))

(defphle #xDC93CFEF "sceGeGetCmd" (cmd)
  (ge-ensure-init)
  (if (< cmd 256)
      (aref (ge-cmds *ge*) cmd)
      +ge-err-invalid-index+))

(defphle #x57C8945B "sceGeGetMtx" (type matrix)
  (ge-ensure-init)
  (if (>= type 12)
      +ge-err-invalid-index+
      (let* ((nwords (if (= type +ge-matrix-projection+) 16 12))
             (p (ge-map-range matrix (* nwords 4)))
             (g *ge*))
        (if (= p #xFFFFFFFF)
            +ge-err-invalid-pointer+
            (progn
              (cond
                ((< type 8)
                 (let ((base (* type 12)))
                   (dotimes (i 12) (put32 (+ p (* i 4)) (aref (ge-bone-mtx g) (+ base i))))))
                ((= type +ge-matrix-world+)
                 (dotimes (i 12) (put32 (+ p (* i 4)) (aref (ge-world-mtx g) i))))
                ((= type +ge-matrix-view+)
                 (dotimes (i 12) (put32 (+ p (* i 4)) (aref (ge-view-mtx g) i))))
                ((= type +ge-matrix-projection+)
                 (dotimes (i 16) (put32 (+ p (* i 4)) (aref (ge-proj-mtx g) i))))
                (t ; +ge-matrix-texgen+
                 (dotimes (i 12) (put32 (+ p (* i 4)) (aref (ge-tgen-mtx g) i)))))
              0)))))

(defphle #xE66CB92E "sceGeGetStack" (stack-id stack)
  (ge-ensure-init)
  (let ((depth (if (> *dl-qcount* 0) (aref *dl-stack-depth* (aref *dl-queue* 0)) 0)))
    (declare (type u32 depth))
    (cond
      ((= depth 0) 0)
      ((>= stack-id #x80000000) depth)
      ((>= stack-id depth) +ge-err-invalid-index+)
      ((= stack 0) depth)
      (t (let ((p (ge-map-range stack 32)))
           (if (= p #xFFFFFFFF)
               +ge-err-invalid-pointer+
               (progn
                 (put32 (+ p 0) (aref *ge-sig-pc* stack-id))
                 (put32 (+ p 4) (aref *ge-sig-base* stack-id))
                 (put32 (+ p 8) (aref *ge-sig-offset* stack-id))
                 (put32 (+ p 12) (aref *ge-sig-hw-sp* stack-id))
                 (put32 (+ p 16) (aref *ge-sig-hw-pc0* stack-id))
                 (put32 (+ p 20) (aref *ge-sig-hw-off0* stack-id))
                 (put32 (+ p 24) (aref *ge-sig-hw-pc1* stack-id))
                 (put32 (+ p 28) (aref *ge-sig-hw-off1* stack-id))
                 depth)))))))

(defphle #x438A385A "sceGeSaveContext" (context)
  (ge-ensure-init)
  (cond
    ((= (ge-busy-p) 1) #xFFFFFFFF)
    ((= (ge-save-ctx-to context) 0) +ge-err-invalid-pointer+)
    (t 0)))

(defphle #x0BF608FB "sceGeRestoreContext" (context)
  (ge-ensure-init)
  (cond
    ((= (ge-busy-p) 1) +ge-err-busy+)
    ((= (ge-restore-ctx-from context) 0) +ge-err-invalid-pointer+)
    (t 0)))

(defphle #xAB49E76A "sceGeListEnQueue" (list-addr stall cbid arg)
  (ge-enqueue-common list-addr stall cbid arg 0))

(defphle #x1C0D95A6 "sceGeListEnQueueHead" (list-addr stall cbid arg)
  (ge-enqueue-common list-addr stall cbid arg 1))

(defphle #x5FB86AB0 "sceGeListDeQueue" (qid)
  (ge-ensure-init)
  (let ((s (ge-qid->slot qid)))
    (declare (type (signed-byte 32) s))
    (if (or (< s 0) (= (aref *dl-state* s) +dl-free+))
        +ge-err-invalid-id+
        (let ((st (aref *dl-state* s)))
          (cond
            ;; Active, stalled, or completed lists cannot be dequeued ([PSPAUTOTESTS] queue.expected).
            ((or (= st +dl-drawing+) (= st +dl-stall+) (= st +dl-completed+))
             +ge-err-busy+)
            ;; A list that already started cannot be dequeued (even if broken and pushed behind a head).
            ((= (aref *dl-started* s) 1)
             +ge-err-busy+)
            (t
             (let ((pos (ge-queue-pos s)))
               (when (>= pos 0)
                 (ge-queue-remove-at pos)
                 (when (and (= pos 0) (> *dl-qcount* 0))
                   (let ((next (aref *dl-queue* 0)))
                     (when (= (aref *dl-state* next) +dl-queued+)
                       (setf (aref *dl-state* next) +dl-paused+))))))
             (ge-release-slot s)
             0))))))

(defphle #xE0D68148 "sceGeListUpdateStallAddr" (qid stall)
  (ge-ensure-init)
  (let ((s (ge-qid->slot qid)))
    (declare (type (signed-byte 32) s))
    (cond
      ((and (/= stall 0) (or (/= (logand stall 3) 0) (= (ge-map-range stall 4) #xFFFFFFFF)))
       +ge-err-invalid-pointer+)
      ((or (< s 0) (= (aref *dl-state* s) +dl-free+)) +ge-err-invalid-id+)
      ((= (aref *dl-state* s) +dl-completed+) +ge-err-already+)
      (t
       (setf (aref *dl-stall* s) stall)
       (when (and (> *dl-qcount* 0) (= (aref *dl-queue* 0) s)
                  (or (= (aref *dl-state* s) +dl-stall+)
                      (and (= (aref *dl-state* s) +dl-paused+)
                           (= (aref *dl-pause-pending* s) 1))))
         (when (= (aref *dl-state* s) +dl-stall+)
           (setf (aref *dl-state* s) +dl-drawing+))
         (ge-run-queue))
       0))))

(defphle #x03444EB4 "sceGeListSync" (qid sync-type)
  (ge-ensure-init)
  (let ((s (ge-qid->slot qid)))
    (declare (type (signed-byte 32) s))
    (cond
      ((or (< s 0) (= (aref *dl-state* s) +dl-free+)) +ge-err-invalid-id+)
      ((= sync-type 1)
       (let ((st (aref *dl-state* s)))
         (if (= st +dl-completed+) +ge-list-done+ st)))
      ((= sync-type 0)
       (if (> *ge-cb-depth* 0)
           +sce-error-illegal-context+
           (progn
             (ge-drain-drawing-head)
             (if (= (aref *dl-state* s) +dl-completed+)
                 +ge-list-done+
                 (progn (kcore-wait-until +wt-ge-list+ qid 0) 0)))))
      (t +ge-err-invalid-mode+))))

(defphle #xB287BD61 "sceGeDrawSync" (sync-type)
  (ge-ensure-init)
  (cond
    ((= sync-type 1)
     (cond
       ((= *dl-qcount* 0) +ge-list-done+)
       (t (let* ((s (aref *dl-queue* 0))
                 (st (aref *dl-state* s)))
            (cond
              ;; Completing head inside FINISH callback: DONE if no queued follower, else DRAWING.
              ((= st +dl-completed+)
               (if (> *dl-qcount* 1) +dl-drawing+ +ge-list-done+))
              ;; Hardware reports STALL when paused at stall, else DRAWING (never PAUSED=4)
              ;; ([PSPAUTOTESTS] displaylist/state, ge/queue2, signals/pause).
              ((= st +dl-paused+)
               (let ((stall (logand (aref *dl-stall* s) #xFFFFFFFC))
                     (pc (logand (aref *dl-pc* s) #xFFFFFFFC)))
                 (if (and (= (aref *dl-pause-pending* s) 1) (/= stall 0)
                          (= (ge-phys-addr pc) (ge-phys-addr stall)))
                     +dl-stall+
                     +dl-drawing+)))
              (t st))))))
    ((= sync-type 0)
     (if (> *ge-cb-depth* 0)
         +sce-error-illegal-context+
         (progn
           (ge-drain-drawing-head)
           (if (= *dl-qcount* 0)
               (progn (ge-free-completed-slots) +ge-list-done+)
               (progn (kcore-wait-until +wt-ge-draw+ 0 0) 0)))))
    (t +ge-err-invalid-mode+)))

(defphle #xB448EC0D "sceGeBreak" (mode pparam)
  (ge-ensure-init)
  (cond
    ((and (/= mode 0) (/= mode 1)) +ge-err-invalid-mode+)
    ((and (/= pparam 0) (>= pparam #x7FFFFFF0)) +ge-err-illegal-addr+)
    ((= *dl-qcount* 0) +ge-err-already+)
    ((= mode 0)
     (let ((s (aref *dl-queue* 0)))
       (cond
         ((= (aref *dl-state* s) +dl-paused+) +ge-err-busy+)
         ((and (= (aref *dl-state* s) +dl-completed+) (= *dl-qcount* 1)) +ge-err-already+)
         (t
          ;; Hardware updates the broken list's start address to where it stopped
          ;; ([PSPAUTOTESTS] tests/gpu/ge/queue2.expected).
          (setf (aref *dl-state* s) +dl-paused+
                (aref *dl-start* s) (aref *dl-pc* s))
          (ge-slot->qid s)))))
    (t ; mode 1: cancel all active/queued lists without waking sync waiters ([PSPAUTOTESTS] breakwait)
     (setq *ge-break-gen* (wrap 32 (+ *ge-break-gen* 1))
           *ge-intr-pending* 0
           *ge-pend-cb-head* 0 *ge-pend-cb-tail* 0 *ge-pend-cb-count* 0)
     (dotimes (i +ge-max-lists+)
       (ge-clear-slot i))
     (setq *dl-qcount* 0)
     (ge-free-ring-reset)
     0)))

(defphle #x4C06E472 "sceGeContinue" ()
  (ge-ensure-init)
  (if (= *dl-qcount* 0)
      0
      (let ((s (aref *dl-queue* 0)))
        (cond
          ;; Between SIGNAL(PAUSE) and the FINISH that delivers it, sceGeContinue returns BUSY.
          ((and (= (aref *dl-state* s) +dl-paused+) (= (aref *dl-pause-pending* s) 1))
           +ge-err-busy+)
          ((= (aref *dl-state* s) +dl-paused+)
           (setf (aref *dl-state* s) +dl-drawing+)
           (ge-run-queue)
           0)
          ;; Already running/stalled: SDK >= 2.00 returns ALREADY (80000020), older returns -1.
          (t (if (>= *compiled-sdk-version* #x02000000) +ge-err-already+ #xFFFFFFFF))))))

(defphle #xA4FC06A4 "sceGeSetCallback" (cbdata)
  (ge-ensure-init)
  (let ((p (ge-map-range cbdata 16)))
    (if (= p #xFFFFFFFF)
        +ge-err-invalid-pointer+
        (let ((slot -1))
          (declare (type (signed-byte 32) slot))
          (dotimes (i +ge-max-cbs+)
            (when (and (< slot 0) (= (aref *ge-cb-used* i) 0)) (setq slot i)))
          (if (< slot 0)
              +ge-err-out-of-memory+
              (progn
                (setf (aref *ge-cb-used* slot) 1
                      (aref *ge-cb-sig-fn* slot) (mem-read 32 (+ p 0) :le)
                      (aref *ge-cb-sig-arg* slot) (mem-read 32 (+ p 4) :le)
                      (aref *ge-cb-fin-fn* slot) (mem-read 32 (+ p 8) :le)
                      (aref *ge-cb-fin-arg* slot) (mem-read 32 (+ p 12) :le))
                slot))))))

(defphle #x05DB22CE "sceGeUnsetCallback" (cbid)
  (ge-ensure-init)
  (if (or (>= cbid +ge-max-cbs+) (= (aref *ge-cb-used* cbid) 0))
      +ge-err-invalid-id+
      (progn
        (setf (aref *ge-cb-used* cbid) 0
              (aref *ge-cb-sig-fn* cbid) 0
              (aref *ge-cb-sig-arg* cbid) 0
              (aref *ge-cb-fin-fn* cbid) 0
              (aref *ge-cb-fin-arg* cbid) 0)
        0)))
