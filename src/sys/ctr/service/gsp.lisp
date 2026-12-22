;;;; gsp.lisp - gsp::Gpu: the GPU's registers, the GX command queue, the frame buffers, the interrupts at a vblank.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After ScarletNX's src/3ds/services/gsp.c ([SCARLETNX], from Azahar's
;;;; gsp_gpu.cpp) (unverified). RegisterInterruptRelayQueue gives a thread of
;;;; GSP (up to 4) and the shared block of #x1000 bytes, in which each thread
;;;; has:
;;;;
;;;;   * at thread * #x40 its interrupt queue: index, count, error, flags (bit
;;;;     0: no vblanks), the missed PDC0 and PDC1 counts, #x34 slots from #xC;
;;;;   * at #x200 + thread * #x80 + screen * #x40 a frame buffer update: the
;;;;     slot and the "new" flag (bit 0 of byte 1), two FrameBufferInfo of 7
;;;;     words from 4 (active, left, right, stride, format, shown, unused);
;;;;   * at #x800 + thread * #x200 its GX command queue: index, count,
;;;;     status, stop, the last error at 4, 15 commands of #x20 bytes from
;;;;     #x20.
;;;;
;;;; TriggerCmdReqQueue runs the queue's commands: RequestDma (0) is a copy
;;;; here; the others go to the PICA200's (ctr-gx-run, gpu.lisp), which
;;;; gives the interrupts they raise. Those are queued
;;;; and the thread's event signaled. The GPU's registers (WriteHWRegs and
;;;; ReadHWRegs, at #x1EB00000 + their offset) go to ctr-gpu-io-write and
;;;; -read when they are the GPU's (#x1EF00000-#x1EF01FFF); the others (the
;;;; LCDs', the memory fills' as registers) are counted and said once.
;;;;
;;;; At each vblank the frame buffer updates are latched (ctr-lcd-set-fb, with
;;;; the virtual addresses the program gave, which it turns physical) and every thread gets PDC0 and
;;;; PDC1 and its event.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::gsp" :services ("gsp::Gpu") :commands ())

(defconstant +gsp-first-init+ #x2A07)
(defconstant +gsp-threads+ 4)

(declaim (type u32 *gsp-block* *gsp-mask* *gsp-first* *gsp-other-regs* *gsp-gx* *gsp-dma*
               *gsp-lcd-black* *gsp-prio-hi* *gsp-prio-lo* *gsp-axi-qos*
               *gsp-has-right* *gsp-vram-saved* *gsp-led-off* *gsp-cmdlist-addr* *gsp-cmdlist-size*)
         (type (simple-array u32 (4)) *gsp-event*)
         (type (simple-array u32 (8)) *gsp-capture-info*))
(defparameter *gsp-block* 0)
(defparameter *gsp-event* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *gsp-capture-info* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *gsp-mask* 0)              ; the threads given
(defparameter *gsp-first* 0)
(defparameter *gsp-other-regs* 0)
(defparameter *gsp-gx* 0)
(defparameter *gsp-dma* 0)
(defparameter *gsp-lcd-black* 0)
(defparameter *gsp-prio-hi* 0)
(defparameter *gsp-prio-lo* 0)
(defparameter *gsp-axi-qos* 0)
(defparameter *gsp-has-right* 0)
(defparameter *gsp-vram-saved* 0)
(defparameter *gsp-led-off* 0)
(defparameter *gsp-cmdlist-addr* 0)
(defparameter *gsp-cmdlist-size* 0)

(defun gsp-reset ()
  (setq *gsp-block* 0 *gsp-mask* 0 *gsp-first* 0 *gsp-other-regs* 0 *gsp-gx* 0 *gsp-dma* 0
        *gsp-lcd-black* 0 *gsp-prio-hi* 0 *gsp-prio-lo* 0 *gsp-axi-qos* 0
        *gsp-has-right* 0 *gsp-vram-saved* 0 *gsp-led-off* 0 *gsp-cmdlist-addr* 0 *gsp-cmdlist-size* 0)
  (dotimes (i 4) (setf (aref *gsp-event* i) 0))
  (dotimes (i 8) (setf (aref *gsp-capture-info* i) 0))
  nil)

(defun gsp-va () (if (= *gsp-block* 0) 0 (oa *gsp-block*)))

(defun gsp-session-thread ()
  "the GSP thread of the request's session, 4 for none"
  (if (= (ob *ipc-obj*) 0) 4 (- (ob *ipc-obj*) 1)))

;;; ---- registers ------------------------------------------------------------------------------------

(defun gpu-reg-p (a) (declare (type u32 a)) (and (>= a #x1EF00000) (< a #x1EF02000)))

(defun other-reg ()
  (setq *gsp-other-regs* (+ *gsp-other-regs* 1))
  (when (first-time-p #x10000020)
    (say 0 "ctr: GSP: registers outside the GPU's (the LCDs', the PDC's) are not described yet: counted (once)")))

(defun reg-write (a v mask)
  (declare (type u32 a v mask))
  (if (gpu-reg-p a)
      (ctr-gpu-io-write a (if (= mask #xFFFFFFFF) v
                              (logior (logand v mask) (logand (ctr-gpu-io-read a) (lognot mask)))))
      (other-reg))
  nil)

;; WriteHWRegs(offset, size, the data as static buffer 0); then the interrupts the GPU raised (a
;; memory fill or a transfer started by register)
(defctr-raw-command "xspe::ctr::gsp" #x1 (1 0)
  (let ((base (+ #x1EB00000 (in 1))) (size (in 2)) (data (in 4)))
    (dotimes (k (floor (min size #x80) 4)) (reg-write (+ base (* 4 k)) (rd32 (+ data (* 4 k))) #xFFFFFFFF)))
  (raise-mask (gsp-session-thread) (ctr-gpu-take-irq))
  +ok+)

;; WriteHWRegsWithMask(offset, size, the data as static buffer 0, the mask as 1)
(defctr-raw-command "xspe::ctr::gsp" #x2 (1 0)
  (let ((base (+ #x1EB00000 (in 1))) (size (in 2)) (data (in 4)) (mask (in 6)))
    (dotimes (k (floor (min size #x80) 4))
      (reg-write (+ base (* 4 k)) (rd32 (+ data (* 4 k))) (rd32 (+ mask (* 4 k))))))
  (raise-mask (gsp-session-thread) (ctr-gpu-take-irq))
  +ok+)

;; WriteHWRegRepeat(offset, size, the data): one register written with each word
(defctr-raw-command "xspe::ctr::gsp" #x3 (1 0)
  (let ((a (+ #x1EB00000 (in 1))) (size (in 2)) (data (in 4)))
    (dotimes (k (floor (min size #x80) 4)) (reg-write a (rd32 (+ data (* 4 k))) #xFFFFFFFF)))
  (raise-mask (gsp-session-thread) (ctr-gpu-take-irq))
  +ok+)

;; ReadHWRegs(offset, size) -> the words, in receive buffer 0
(defun ipc-gsp-read-regs ()
  (let ((base (+ #x1EB00000 (in 1))) (size (min (in 2) #x80)) (to (receive-buffer 0)))
    (if (= to 0)
        (ipc-error +r-invalid-combination+)
        (progn
          (dotimes (k (floor size 4))
            (let ((a (+ base (* 4 k))))
              (wr32 (+ to (* 4 k)) (if (gpu-reg-p a) (ctr-gpu-io-read a) (progn (other-reg) 0)))))
          (out 0 #x00040042) (out 1 0) (out 2 (logior (ash size 14) 2)) (out 3 to))))
  nil)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ctr-body-add "xspe::ctr::gsp" #x4 'ipc-gsp-read-regs))

;;; ---- frame buffers -------------------------------------------------------------------------------

(defun fb-set (screen info)
  "SCREEN's frame buffers from the FrameBufferInfo at INFO"
  (declare (type u32 screen info))
  (let ((left (rd32 (+ info 4))) (right (rd32 (+ info 8)))
        (stride (rd32 (+ info 12))) (fmt (rd32 (+ info 16))))
    (declare (type u32 left right stride fmt))
    (when (< screen 2)
      (let ((base (* screen 4)))
        (declare (type u32 base))
        (setf (aref *gsp-capture-info* base) left
              (aref *gsp-capture-info* (+ base 1)) right
              (aref *gsp-capture-info* (+ base 2)) fmt
              (aref *gsp-capture-info* (+ base 3)) stride)))
    (ctr-lcd-set-fb screen left right stride fmt))
  nil)

;; SetBufferSwap(screen, FrameBufferInfo)
(defctr-raw-command "xspe::ctr::gsp" #x5 (1 0)
  (when (<= (in 1) 1) (fb-set (in 1) (+ *cb* 8)))
  +ok+)
;; SetCommandList(addr, size, update_gas_additive_blend, flush_buffer)
(defctr-raw-command "xspe::ctr::gsp" #x6 (1 0)
  (setq *gsp-cmdlist-addr* (in 1) *gsp-cmdlist-size* (in 2))
  +ok+)
;; RequestDma(src, dst, size)
(defctr-raw-command "xspe::ctr::gsp" #x7 (1 0)
  (let ((src (in 1)) (dst (in 2)) (size (in 3)))
    (declare (type u32 src dst size))
    (setq *gsp-dma* (+ *gsp-dma* 1))
    (when (and (> size 0) (ctr-range-mapped-p src size) (ctr-range-mapped-p dst size))
      (dotimes (k size) (wr8 (+ dst k) (rd8 (+ src k)))))
    (raise-mask (gsp-session-thread) #x40))
  +ok+)

;; FlushDataCache, InvalidateDataCache, StoreDataCache(address, size, the process): the host's memory is coherent
(defctr-raw-command "xspe::ctr::gsp" #x8 (1 0) +ok+)
(defctr-raw-command "xspe::ctr::gsp" #x9 (1 0) +ok+)
(defctr-raw-command "xspe::ctr::gsp" #xA (1 0) +ok+)
;; SetLcdForceBlack(on)
(defctr-raw-command "xspe::ctr::gsp" #xB (1 0) (setq *gsp-lcd-black* (logand (in 1) 1)) +ok+)

;;; ---- interrupts ----------------------------------------------------------------------------------

(defun queue-interrupt (thread id)
  "interrupt ID in THREAD's queue, as GSP's ProcessPendingInterrupt: vblanks dropped when the thread asks,
   and counted as missed past #x20 pending"
  (declare (type u32 thread id))
  (let* ((va (gsp-va)) (at (+ va (* thread #x40))) (count (rd8 (+ at 1))))
    (declare (type u32 va at count))
    (unless (= va 0)
      (cond ((and (or (= id 2) (= id 3)) (logbitp 0 (rd8 (+ at 3)))) nil)
            ((and (or (= id 2) (= id 3)) (>= count #x20))
             (let ((c (+ at (if (= id 2) 4 8)))) (wr32 c (wrap 32 (+ (rd32 c) 1)))))
            ((>= count #x34) (wr8 (+ at 2) 1))
            (t (wr8 (+ at #xC (mod (+ (rd8 at) count) #x34)) id)
               (wr8 (+ at 1) (+ count 1))))))
  nil)

(defun raise-mask (thread mask)
  "the interrupts of MASK (bit N: interrupt N) for THREAD, its event signaled"
  (declare (type u32 thread mask))
  (when (and (< thread +gsp-threads+) (/= mask 0))
    (dotimes (k 7) (when (logbitp k mask) (queue-interrupt thread k)))
    (signal-obj (aref *gsp-event* thread)))
  nil)

;; RegisterInterruptRelayQueue(flags, the event as a copied handle) -> the result (#x2A07 the first
;; time), the thread, the shared block as a copied handle
(defun ipc-gsp-register ()
  (let ((ev (handle-of-kind (in 3) +o-event+)) (thread (gsp-session-thread)))
    (declare (type u32 ev thread))
    (when (and (= *gsp-block* 0) (/= ev 0))
      (setq *gsp-block* (block-sys #x1000))
      (unless (= *gsp-block* 0) (obj-ref *gsp-block*)))
    (when (and (= thread 4) (/= ev 0))
      (dotimes (i +gsp-threads+)
        (when (and (= thread 4) (not (logbitp i *gsp-mask*)))
          (setq thread i *gsp-mask* (logior *gsp-mask* (ash 1 i)))
          (setf (ob *ipc-obj*) (+ i 1)))))
    (cond ((= ev 0) (ipc-error +r-invalid-handle+))
          ((or (= *gsp-block* 0) (= thread 4)) (ipc-error +r-out-of-memory+))
          (t (when (= (aref *gsp-event* thread) 0)
               (setf (aref *gsp-event* thread) ev)
               (obj-ref ev))
             (out 0 #x00130082)
             (out 1 (if (= *gsp-first* 0) +gsp-first-init+ 0))
             (setq *gsp-first* 1)
             (out 2 thread)
             (out 3 0)
             (out 4 (copy-handle *gsp-block*)))))
  nil)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ctr-body-add "xspe::ctr::gsp" #x13 'ipc-gsp-register))

;; UnregisterInterruptRelayQueue
(defctr-raw-command "xspe::ctr::gsp" #x14 (1 0)
  (let ((thread (gsp-session-thread)))
    (when (and (< thread 4) (/= (aref *gsp-event* thread) 0))
      (obj-unref (aref *gsp-event* thread))
      (setf (aref *gsp-event* thread) 0)))
  +ok+)

;; TryAcquireRight, AcquireRight(flags, the process), ReleaseRight: one application, tracked
(defctr-raw-command "xspe::ctr::gsp" #x15 (1 0) (setq *gsp-has-right* 1) +ok+)
(defctr-raw-command "xspe::ctr::gsp" #x16 (1 0) (setq *gsp-has-right* 1) +ok+)
(defctr-raw-command "xspe::ctr::gsp" #x17 (1 0) (setq *gsp-has-right* 0) +ok+)
;; ImportDisplayCaptureInfo -> 8 words (top+bottom left, right, format, stride)
(defctr-raw-command "xspe::ctr::gsp" #x18 (9 0)
  (dotimes (i 8) (out (+ i 2) (aref *gsp-capture-info* i)))
  +ok+)
;; SaveVramSysArea, RestoreVramSysArea: tracked
(defctr-raw-command "xspe::ctr::gsp" #x19 (1 0) (setq *gsp-vram-saved* 1) +ok+)
(defctr-raw-command "xspe::ctr::gsp" #x1A (1 0) (setq *gsp-vram-saved* 0) +ok+)
;; SetAxiConfigQoSMode(mode), ResetGpuCore, SetLedForceOff(disable), SetInternalPriorities(high, low)
(defctr-raw-command "xspe::ctr::gsp" #x1B (1 0) (setq *gsp-axi-qos* (in 1)) +ok+)
(defctr-raw-command "xspe::ctr::gsp" #x1C (1 0) +ok+)
(defctr-raw-command "xspe::ctr::gsp" #x1D (1 0) (setq *gsp-led-off* (logand (in 1) 1)) +ok+)
(defctr-raw-command "xspe::ctr::gsp" #x1E (1 0) (setq *gsp-prio-hi* (in 1) *gsp-prio-lo* (in 2)) +ok+)
;; GetFrameBufferInfo(thread_id, screen) -> 7 words of FrameBufferInfo
(defctr-raw-command "xspe::ctr::gsp" #x1F (8 0)
  (let ((screen (in 2)))
    (declare (type u32 screen))
    (if (>= screen 2)
        (progn (dotimes (i 7) (out (+ i 2) 0)) +r-invalid-combination+)
        (let ((base (* screen 4)))
          (declare (type u32 base))
          (out 2 0)
          (out 3 (aref *gsp-capture-info* base))
          (out 4 (aref *gsp-capture-info* (+ base 1)))
          (out 5 (aref *gsp-capture-info* (+ base 3)))
          (out 6 (aref *gsp-capture-info* (+ base 2)))
          (out 7 0)
          (out 8 0)
          +ok+))))

;;; ---- the GX queue ----------------------------------------------------------------------------------

(defconstant +gx-err-unknown-cmd+ #xE0C02BF4)
(defconstant +gx-status-stopped+ 1)
(defconstant +gx-status-failed+ #x80)

(defun gx-one (cmd)
  "the GX command at CMD -> the interrupts it raises"
  (declare (type u32 cmd))
  (setq *gsp-gx* (+ *gsp-gx* 1))
  (if (= (rd8 cmd) 0)
      ;; RequestDma(source, destination, size): a copy, in one address space
      (let ((src (rd32 (+ cmd 4))) (dst (rd32 (+ cmd 8))) (size (rd32 (+ cmd 12))))
        (setq *gsp-dma* (+ *gsp-dma* 1))
        (when (and (> size 0) (ctr-range-mapped-p src size) (ctr-range-mapped-p dst size))
          (dotimes (k size) (wr8 (+ dst k) (rd8 (+ src k)))))
        #x40)
      (ctr-gx-run cmd)))

;; TriggerCmdReqQueue: the session's thread's queue run
(defctr-raw-command "xspe::ctr::gsp" #xC (1 0)
  (let ((thread (gsp-session-thread)) (va (gsp-va)))
    (when (and (< thread 4) (/= va 0))
      (let* ((q (+ va #x800 (* thread #x200))) (index (mod (rd8 q) 15)) (pending (rd8 (+ q 1))) (raised 0) (go t))
        (declare (type u32 q index pending raised))
        (loop while (and go (> pending 0))
              do (if (or (/= (rd8 (+ q 3)) 0) (= (rd8 (+ q 2)) +gx-status-stopped+))
                     (progn (wr8 (+ q 2) +gx-status-stopped+) (setq go nil))
                     (let* ((cmd (+ q #x20 (* index #x20)))
                            (id (rd8 cmd))
                            (irq (if (> id 5)
                                     (progn
                                       (setq *gsp-gx* (+ *gsp-gx* 1))
                                       (wr32 (+ q 4) +gx-err-unknown-cmd+)
                                       (wr8 (+ q 2) +gx-status-failed+)
                                       0)
                                     (gx-one cmd))))
                       (declare (type u32 cmd id irq))
                       (when (/= irq 0)
                         (dotimes (k 7) (when (logbitp k irq) (queue-interrupt thread k)))
                         (setq raised 1))
                       (setq index (mod (+ index 1) 15) pending (- pending 1))
                       (when (/= (rd8 (+ cmd 2)) 0) (wr8 (+ q 2) +gx-status-stopped+)))))
        (wr8 q index)
        (wr8 (+ q 1) pending)
        (when (/= raised 0)
          (signal-obj (aref *gsp-event* thread))))))
  +ok+)

;;; ---- the vblank --------------------------------------------------------------------------------------

(defun gsp-vblank ()
  (let ((va (gsp-va)))
    (unless (= va 0)
      (dotimes (thread +gsp-threads+)
        (when (logbitp thread *gsp-mask*)
          (dotimes (screen 2)
            (let ((base (+ va #x200 (* thread #x80) (* screen #x40))))
              (when (logbitp 0 (rd8 (+ base 1)))
                (fb-set screen (+ base 4 (* 28 (logand (rd8 base) 1))))
                (wr8 (+ base 1) 0))))))
      (dotimes (thread +gsp-threads+)
        (unless (= (aref *gsp-event* thread) 0)
          (queue-interrupt thread 2)
          (queue-interrupt thread 3)
          (signal-obj (aref *gsp-event* thread))))))
  nil)

(defun gsp-gone (o)
  "a GSP session closed: its thread free again"
  (declare (type u32 o))
  (let ((thread (if (= (ob o) 0) 4 (- (ob o) 1))))
    (when (< thread 4)
      (setq *gsp-mask* (logand *gsp-mask* (lognot (ash 1 thread))))
      (unless (= (aref *gsp-event* thread) 0)
        (obj-unref (aref *gsp-event* thread))
        (setf (aref *gsp-event* thread) 0))))
  nil)
