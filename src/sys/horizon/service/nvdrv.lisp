;;;; nvdrv.lisp - nvdrv: the nvhost devices' fds, syncpoints and their events, the GPU channels' submissions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/nvdrv.c, nvdrv.h,
;;;; nvdrv_ctrl.h, nvdrv_ctrl_gpu.h and nvdrv_gpu.h ([SCARLETNX]); see
;;;; nvmem.lisp for Eden's files and copyright lines, which are this file's
;;;; too.
;;;;
;;;; The interface is declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's nvdrv.swipc first declared it (src/sys/horizon/ipc/ifaces.lisp): nvdrv, nvdrv:a, nvdrv:s and
;;;; nvdrv:t serve the same commands.
;;;;
;;;;   * Open: an fd (1 to 255) for /dev/nvmap, nvhost-as-gpu, nvhost-ctrl,
;;;;     nvhost-ctrl-gpu or nvhost-gpu; any other path opens all the same,
;;;;     and its ioctls are answered with success (said once each). Close
;;;;     of an fd that is not open, as an ioctl on one, answers 8.
;;;;   * Ioctl, Ioctl2 (a second input) and Ioctl3 (a second output): the
;;;;     argument through the scratch buffer (nvmem.lisp). Its size is the
;;;;     one the ioctl number gives, else the larger buffer's; as-gpu and a
;;;;     GPU channel read up to the input's size past it.
;;;;   * Syncpoints and channels are the GPU device's
;;;;     (src/isa/sm53/syncpt.lisp): nvdrv keeps no syncpoint state (the
;;;;     maintainer's answer to question 2 of PR #221). An nvhost-gpu fd
;;;;     opens a channel on its first use, and the channel's number is its
;;;;     syncpoint's id, from 20 to 127. None free: the fd gets none.
;;;;   * nvhost-ctrl: each fd has 64 event slots, each with its kernel
;;;;     event at a fixed place (params.lisp, +EV-NV-CTRL+: the maintainer's
;;;;     answer to question 3 of PR #221), and another fd its events 1 to 3
;;;;     (+EV-NV-FD+). A slot is registered with EVENT_REGISTER or
;;;;     QueryEvent, until the fd closes. EVENT_WAIT_ASYNC arms a
;;;;     registered slot for a syncpoint's value and answers Timeout with the event
;;;;     value naming the slot (1 << 28 | the id's 12 bits << 16 | slot);
;;;;     each increment signals and disarms the armed slots whose value is
;;;;     reached. CLEAR_WAIT, UNREGISTER and KILL disarm and clear.
;;;;   * nvhost-ctrl-gpu: what the Tegra X1's GM20B reports.
;;;;   * nvhost-gpu: SUBMIT_GPFIFO (the entries after the header) and
;;;;     SUBMIT_GPFIFO_EX (the entries in Ioctl2's second input) queue a
;;;;     job on the channel (src/isa/sm53/puller.lisp): a fence wait
;;;;     first with FENCE_WAIT, the host's 2 increments after the entries
;;;;     with FENCE_INCREMENT. The fence answered promises every increment:
;;;;     the host's, and with INCREMENT_VALUE the fence value's, which the
;;;;     entries make themselves. The queue then runs, before the reply.
;;;;
;;;; When the GPU runs, the mode decides (the gpu-thread switch, the
;;;; maintainer's answer to question C1):
;;;;
;;;;   * mle (the switch off): on the calling thread, at each submission,
;;;;     at each increment the CPU makes, and at each services tick (a wait
;;;;     that a CPU write ends, or the 2 s that end any wait).
;;;;   * hle (the switch on): on a GPU thread of its own, unit +NV-GPU-UNIT+
;;;;     of the thread machinery (src/sched), which in the host mode has its
;;;;     own host thread, as the PS3's SPUs have. A submission, an increment
;;;;     of the CPU and the services tick wake it; its turn takes the
;;;;     machine lock, as a call does, and runs the queue while the guest
;;;;     threads run their code. With jobs still queued (a stream that waits
;;;;     for memory or a syncpoint) it looks again each +NV-GPU-POLL+
;;;;     microseconds. In the deterministic mode its turn comes before each
;;;;     pick (os-tick), and when no thread is ready.
;;;;
;;;; In both, a wait for a syncpoint and Close run the GPU on the calling
;;;; thread first, and a CPU increment signals the slots it reaches at once.
;;;;
;;;; A wait that blocks: SYNCPT_WAIT, SYNCPT_WAITEX and EVENT_WAIT with a
;;;; timeout (in ms; one past 2^31 has none) block the thread in ScarletNX
;;;; until the value or the time comes. Here the GPU runs first; for a
;;;; value still not reached the mode decides (the nv-short-wait switch,
;;;; the maintainer's answer to question C2):
;;;;
;;;;   * mle (the switch off): the request parks in the kernel (its
;;;;     request-park), on the syncpoint and the value, with the timeout as
;;;;     its deadline. Each check of the armed slots (after each run of the
;;;;     GPU, after each increment of the CPU) lets the requests whose value
;;;;     is reached come again; a deadline that passes does too. The request
;;;;     that comes again is answered: Success with the value, or Timeout
;;;;     when its time ran out first (counted, *NV-LATE-WAITS*).
;;;;   * hle (the switch on): Timeout at once (counted, *NV-SHORT-WAITS*,
;;;;     said once).
;;;;
;;;; The GA10F's (the Switch 2's GPU model, src/isa/sm53/model/ga10f.lisp),
;;;; as [SCARLETNX] answers a Switch 2 program (nvdrv.c; the cases of
;;;; tests/nvdrv_service.c):
;;;;
;;;;   * nvhost-ctrl-gpu: GET_CHARACTERISTICS of 0xE0+ bytes (0xC0E04705,
;;;;     and HOS 22.0.0+'s 0xC0E84705) gives the Ampere's characteristics
;;;;     (0xD0 or 0xD8 bytes) in Ioctl3's second output only
;;;;     (gpu_characteristics_s2), the classes the model's tables'; the
;;;;     request of 0xB0 bytes gives the GM20B's still, as ScarletNX's does.
;;;;     GET_TPC_MASKS gives six TPCs (0x3F); NUM_VSMS in its read and
;;;;     write form the {gpc, tpc} of twelve SMs, two in each TPC (24 bytes);
;;;;     GET_ENGINE_INFO (0x1F) the graphics, the graphics copy and the
;;;;     asynchronous copy engines.
;;;;   * nvhost-gpu: OPEN (0x20) succeeds; SET_PREEMPTION_MODE (0x1F) accepts
;;;;     the graphics and compute preemption modes (8 bytes);
;;;;     GET_USER_SYNCPOINT (0x1E) gives the channel's syncpoint at 8 and a
;;;;     GPU address of 0.
;;;;   * /dev/nvhost-tsg-gpu: a TSG groups channel fds. BIND_CHANNEL (1) and
;;;;     BIND_CHANNEL_EX (0xB, a subcontext below 64 and 16 bytes of 0) bind
;;;;     a GPU fd that no TSG has, UNBIND_CHANNEL (2) frees one this TSG has;
;;;;     another fd, a bound one or a bad subcontext is refused. Command 8
;;;;     takes a word that is not 0. The binding changes nothing here: the
;;;;     channels run in order already. Closing either fd ends it.
;;;;   * the GPU's address space: its GPU addresses below the end of the
;;;;     guest's space kept for fixed maps (nvmem.lisp).
;;;;
;;;; The host1x channels (nvhost-nvdec, nvhost-vic) are not here: they open
;;;; as other paths.

(in-package :sys.horizon.service)

(defconstant nv-fds +nv-fds+)
(defconstant dev-none 0)
(defconstant dev-nvmap 1)
(defconstant dev-as 2)
(defconstant dev-ctrl 3)
(defconstant dev-ctrlgpu 4)
(defconstant dev-gpu 5)
(defconstant dev-other 6)
(defconstant dev-tsg 7)                 ; the GA10F's /dev/nvhost-tsg-gpu
;; UNVERIFIED: ScarletNX host1x channels (nvhost-nvdec, nvhost-vic, nvhost-nvjpg, nvhost-nvenc, nvhost-msenc)
;; and Ounce / Horizon control/profiler paths
(defconstant dev-nvdec 8)
(defconstant dev-vic 9)
(defconstant dev-nvjpg 10)
(defconstant dev-nvenc 11)
(defconstant dev-msenc 12)
(defconstant dev-prof 13)
(defconstant dev-sched 14)
(defconstant dev-nvdisp 15)
(defconstant dev-h1x-ctrl 16)
(defconstant h1x-syncpts 16)
(defconstant +h1x-chans+ 32)
(defconstant +h1x-regs+ #x400)
(defconstant nv-slots +nv-ctrl-slots+)  ; a ctrl fd's event slots
(defconstant nv-chev +nv-fd-events+)    ; another fd's events, ids 1 to 3

(declaim (type (simple-array u8 (256)) *nvf-dev* *nvf-subctx* *nvf-h1x-ch*)
         (type (simple-array u8 (32)) *h1x-used*)
         (type (simple-array u32 (32)) *h1x-cls* *h1x-method* *h1x-payload*)
         (type (simple-array u32 (32768)) *h1x-regs*)
         (type (simple-array u32 (256)) *nvf-tsg*)
         (type (simple-array u32 (256)) *nvf-chan*)
         (type (simple-array u32 (4096)) *nvf-h1x-sp*)
         (type (simple-array u64 (256)) *nvf-user* *nvev-reg* *nvev-armed*)
         (type (simple-array u32 (16384)) *nvev-id* *nvev-thresh*)
         (type (simple-array u8 (128)) *nv-sess-init*)
         (type (simple-array u64 (128)) *nv-sess-aruid*)
         (type u64 *nv-short-waits* *nv-parked-waits* *nv-late-waits*
                   *h1x-vic-jobs* *h1x-nvdec-jobs* *h1x-nvjpg-jobs*))
(defparameter *nvf-dev* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *nvf-chan* (make-array 256 :element-type 'u32 :initial-element 0))     ; a GPU fd's channel
(defparameter *nvf-h1x-ch* (make-array 256 :element-type 'u8 :initial-element 0))    ; 1 + host1x channel slot
(defparameter *h1x-used* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *h1x-cls* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *h1x-method* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *h1x-payload* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *h1x-regs* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *nvf-h1x-sp* (make-array 4096 :element-type 'u32 :initial-element 0)) ; host1x channel syncpoints
(defparameter *nvf-user* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *nvf-tsg* (make-array 256 :element-type 'u32 :initial-element 0))      ; a GPU fd's TSG fd, 0: none
(defparameter *nvf-subctx* (make-array 256 :element-type 'u8 :initial-element 0))    ; and its subcontext
(defparameter *nv-sess-init* (make-array 128 :element-type 'u8 :initial-element 0))
(defparameter *nv-sess-aruid* (make-array 128 :element-type 'u64 :initial-element 0))
(defparameter *h1x-vic-jobs* 0)
(defparameter *h1x-nvdec-jobs* 0)
(defparameter *h1x-nvjpg-jobs* 0)

(defun dev-h1x-p (dev)
  (declare (type u8 dev))
  (and (>= dev dev-nvdec) (<= dev dev-msenc)))
(defparameter *nvev-id* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *nvev-thresh* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *nvev-reg* (make-array 256 :element-type 'u64 :initial-element 0))     ; a ctrl fd's slots registered
(defparameter *nvev-armed* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *nv-short-waits* 0)       ; blocking waits answered Timeout at once (hle)
(defparameter *nv-parked-waits* 0)      ; blocking waits parked in the kernel (mle)
(defparameter *nv-late-waits* 0)        ; of them, waits whose time ran out first: Timeout (mle)

(defmacro nvev (fd slot) `(+ (* ,fd nv-slots) (logand ,slot 63)))
(defmacro nvev-event (fd slot) `(+ +ev-nv-ctrl+ (nvev ,fd ,slot)))          ; the kernel event of a ctrl fd's slot
(defmacro nvfd-event (fd id) `(+ +ev-nv-fd+ (* ,fd nv-chev) ,id))           ; another fd's event ID

;;; ---- the ctrl slots' waits on the GPU's syncpoints --------------------------------------------------------------

(defconstant +nv-park-tag+ 1)           ; the top byte of a parked wait's word: nvdrv's syncpoint wait

(defmacro nv-park-word (id thresh)
  "the word a blocking wait parks on: the tag, the syncpoint's id, the value"
  `(logior (ash +nv-park-tag+ 56) (ash ,id 32) ,thresh))

(declaim (notinline nv-syncpt-hook))
(defun nv-syncpt-hook () nil)

(defun nv-events-check ()
  "the armed slots whose value is reached: signaled and disarmed; in an mle build, the parked waits whose value
   is reached come again"
  (dotimes (fd nv-fds)
    (when (/= (aref *nvev-armed* fd) 0)
      (dotimes (s nv-slots)
        (when (and (logbitp s (aref *nvev-armed* fd))
                   (maxwell-syncpt-reached-p (aref *nvev-id* (nvev fd s)) (aref *nvev-thresh* (nvev fd s))))
          (setf (aref *nvev-armed* fd) (logand (aref *nvev-armed* fd) (lognot (ash 1 s))))
          (event-signal (nvev-event fd s))))))
  (build-case (:nv-short-wait nil)
              (t (do-parked-requests (slot w)
                   (when (and (= (ash w -56) +nv-park-tag+)
                              (maxwell-syncpt-reached-p (ldb (byte 24 32) w) (ldb (byte 32 0) w)))
                     (request-resume slot)))))
  (when (/= *nv-sync-shim-cpu* 0)
    (dotimes (i 192) (ww32 (+ *nv-sync-shim-cpu* (* i 4)) (maxwell-syncpt-read i))))
  (nv-syncpt-hook)
  nil)

;;; ---- the GPU (src/isa/sm53) on the system's clock -----------------------------------------

(defun gpu-ticks-of-ns (ns)
  "384 ticks every 625 ns (ScarletNX's snx_gpu_ticks_of_ns), with no overflow of the product"
  (declare (type u64 ns))
  (+ (* (floor ns 625) 384) (floor (* (mod ns 625) 384) 625)))

(defun gpu-ticks () "the GPU's timestamp at the virtual clock" (gpu-ticks-of-ns (* (clock-now) 1000)))

(defun nv-gpu-run ()
  "the channels' queue runs now, then the ctrl slots whose value it reached are signaled"
  (setq *maxwell-ticks* (gpu-ticks))
  (maxwell-run (clock-now))
  (nv-events-check)
  nil)

;;; ---- the GPU thread (hle: the gpu-thread switch) --------------------------------------------------------------

(defconstant +nv-gpu-unit+ 0)           ; the GPU thread: unit 0 of the thread machinery
(defconstant +nv-gpu-poll+ 1000)        ; microseconds between two looks at jobs still queued

(declaim (type u8 *nv-gpu-kick*) (type u64 *nv-gpu-look* *nv-gpu-turns*))
(defparameter *nv-gpu-kick* 0)          ; 1: the GPU thread has new work
(defparameter *nv-gpu-look* 0)          ; when the GPU thread looks again at jobs still queued
(defparameter *nv-gpu-turns* 0)         ; the GPU thread's turns

(defun nv-gpu-kick ()
  "new work for the GPU: mle runs it now, on the calling thread; hle wakes the GPU thread"
  (build-case (:gpu-thread (setq *nv-gpu-kick* 1) (sched-unit-wake +nv-gpu-unit+))
              (t (nv-gpu-run)))
  nil)

(defun nv-gpu-due-p ()
  "T when the GPU thread has a turn to take now: new work, or jobs still queued whose look is due"
  (or (= *nv-gpu-kick* 1) (and (/= *mx-njobs* 0) (>= (clock-now) *nv-gpu-look*))))

(defun nv-gpu-turn ()
  "a turn of the GPU thread: the queue runs; with jobs still queued, the next look is +NV-GPU-POLL+ later"
  (setq *nv-gpu-kick* 0 *nv-gpu-turns* (+ *nv-gpu-turns* 1))
  (nv-gpu-run)
  (setq *nv-gpu-look* (+ (clock-now) +nv-gpu-poll+))
  nil)

;; the machinery's hooks (src/sched/hooks.lisp) for the GPU thread
(build-case
 (:gpu-thread
  (defun os-unit-ready-p (u) (declare (type u32 u)) (and (= u +nv-gpu-unit+) (nv-gpu-due-p)))
  (defun os-unit-recheck (u)
    (declare (type u32 u))
    (if (and (= u +nv-gpu-unit+) (/= *mx-njobs* 0)) +nv-gpu-poll+ 0))
  (defun os-unit-begin (u) (declare (type u32 u)) (when (= u +nv-gpu-unit+) (nv-gpu-turn)) nil)
  ;; the deterministic mode: the turn before each pick; with no thread ready, new work keeps the run going and
  ;; jobs still queued give a deadline
  (defun os-tick () (when (and (not (sched-host-mode-p)) (nv-gpu-due-p)) (nv-gpu-turn)) nil)
  (defun os-busy-p () (= *nv-gpu-kick* 1))
  (defun os-idle-run () (nv-gpu-turn) 1)
  (defun nv-gpu-next-deadline () (if (= *mx-njobs* 0) no-deadline *nv-gpu-look*)))
 (t
  (defun nv-gpu-next-deadline () no-deadline)))

;;; ---- /dev/nvhost-ctrl -------------------------------------------------------------------------------------------

(defun nvev-register (fd slot)
  "ctrl fd FD's SLOT registered -> the kernel event of the slot"
  (declare (type u32 fd slot))
  (setf (aref *nvev-reg* fd) (logior (aref *nvev-reg* fd) (ash 1 (logand slot 63))))
  (nvev-event fd slot))

(defun nvev-disarm (fd slot)
  "the slot disarmed and its event cleared: the wait was cancelled"
  (declare (type u32 fd slot))
  (when (logbitp (logand slot 63) (aref *nvev-reg* fd))
    (setf (aref *nvev-armed* fd) (logand (aref *nvev-armed* fd) (lognot (ash 1 (logand slot 63)))))
    (event-clear (nvev-event fd slot)))
  nil)

(defun nv-blocking-wait (id thresh timeout)
  "a wait for syncpoint ID to reach THRESH that is not reached now, with TIMEOUT ms (past 2^31: none) -> the
   NvResult. hle: Timeout at once, counted, said once. mle: the request parks until the value or the time comes;
   when it comes again, its time ran out: Timeout, counted"
  (declare (type u32 id thresh timeout) (ignorable id thresh timeout))
  (build-case
   (:nv-short-wait
    (setq *nv-short-waits* (+ *nv-short-waits* 1))
    (when (nv-say-once 6)
      (say 0 "nvdrv: a syncpoint wait with a timeout is answered Timeout at once (hle)"))
    nv-timeout)
   (t
    (if (request-late-p)
        (progn (setq *nv-late-waits* (+ *nv-late-waits* 1)) nv-timeout)
        (progn (setq *nv-parked-waits* (+ *nv-parked-waits* 1))
               (request-park (nv-park-word id thresh) (if (logbitp 31 timeout) 0 (* (the u64 timeout) 1000)))
               nv-ok)))))

(defun ctrl-event-wait (fd async)
  (declare (type u32 fd) (type u8 async))
  (let ((id (d32 0)) (thresh (d32 4)) (slot (logand (d32 12) 63)) (timeout (d32 8)))
    (declare (type u32 id thresh slot timeout))
    (when (and (/= timeout 0) (not (maxwell-syncpt-reached-p id thresh))) (nv-gpu-run))
    (let ((r (cond ((maxwell-syncpt-reached-p id thresh) (sd32 12 (maxwell-syncpt-read id)) nv-ok)
                   ((= timeout 0) nv-timeout)
                   ((= async 0) (nv-blocking-wait id thresh timeout))
                   (t (let ((i (nvev fd slot)))
                        (declare (type u32 i))
                        (when (logbitp slot (aref *nvev-reg* fd))
                          (event-clear (nvev-event fd slot))
                          (setf (aref *nvev-id* i) id (aref *nvev-thresh* i) thresh
                                (aref *nvev-armed* fd) (logior (aref *nvev-armed* fd) (ash 1 slot)))))
                      (nv-events-check)
                      (sd32 12 (logior (ash 1 28) (ash (logand id #xFFF) 16) slot))
                      nv-timeout))))
      (declare (type u32 r))
      (when (= r nv-ok) (mx-flush-targets))
      r)))

(defun ctrl-takes-syncpt-p (c)
  (declare (type u32 c))
  (or (and (>= c #x14) (<= c #x1A) (/= c #x17) (/= c #x18)) (= c #x1D) (= c #x1E)))

(defun ioctl-ctrl (fd cmd n)
  (declare (type u32 fd cmd n))
  (let ((c (nv-ioctl-cmd cmd)) (id (d32 0)))
    (declare (type u32 c id))
    (if (and (ctrl-takes-syncpt-p c) (>= id +syncpt-ids+))
        nv-bad-parameter
        (case c
          (#x14 (sd32 4 (maxwell-syncpt-read id)) nv-ok)                    ; SYNCPT_READ
          (#x15 (when (maxwell-syncpt-incr id) (nv-events-check) (nv-gpu-kick)) nv-ok)    ; SYNCPT_INCR
          ((#x16 #x19)                                                      ; SYNCPT_WAIT, WAITEX
           (when (and (/= (d32 8) 0) (not (maxwell-syncpt-reached-p id (d32 4)))) (nv-gpu-run))
           (let ((r (cond ((maxwell-syncpt-reached-p id (d32 4)) nv-ok)
                          ((= (d32 8) 0) nv-timeout)
                          (t (nv-blocking-wait id (d32 4) (d32 8))))))
             (declare (type u32 r))
             (when (= r nv-ok) (mx-flush-targets))
             (when (>= n 16) (sd32 12 (maxwell-syncpt-read id)))
             r))
          ((#x17 #x18) nv-ok)                                               ; MODULE_MUTEX, MODULE_REGRDWR (UNVERIFIED)
          (#x1A (sd32 4 (maxwell-syncpt-max id)) nv-ok)                     ; SYNCPT_READ_MAX
          (#x1B nv-config-var-not-found)                                    ; GET_CONFIG: a production console's
          (#x1C (nvev-disarm fd id) nv-ok)                                  ; EVENT_CLEAR_WAIT
          (#x1D (ctrl-event-wait fd 0))
          (#x1E (ctrl-event-wait fd 1))
          (#x1F (nvev-register fd id) nv-ok)                               ; EVENT_REGISTER
          (#x20 (nvev-disarm fd id) nv-ok)                                  ; EVENT_UNREGISTER
          (#x21 (let ((mask (d64 0)))                                       ; EVENT_KILL
                  (declare (type u64 mask))
                  (dotimes (s nv-slots) (when (logbitp s mask) (nvev-disarm fd s))))
                nv-ok)
          (otherwise (nv-unknown-ioctl cmd))))))

;;; ---- /dev/nvhost-ctrl-gpu: the GM20B (Eden's nvhost_ctrl_gpu.h, the NVGPU_GPU_* constants of Linux nvgpu) -------
;;; and the GA10F's (ScarletNX's gpu_characteristics_s2)

(defun ctrlgpu-characteristics (at)
  "IoctlGpuCharacteristics, 0xA0 bytes at AT"
  (declare (type u32 at))
  (dotimes (i #xA0) (sd8 (+ at i) 0))
  (sd32 at #x120) (sd32 (+ at 4) #xB) (sd32 (+ at 8) #xA1) (sd32 (+ at 12) 1)       ; GM200, GM20B, A1, one GPC
  (sd64 (+ at 16) #x40000)                                                          ; 256 KiB of L2, no video memory
  (sd32 (+ at 32) 2) (sd32 (+ at 36) #x20) (sd32 (+ at 40) #x20000) (sd32 (+ at 44) #x20000)   ; TPCs, AXI, pages
  (sd32 (+ at 48) #x1B) (sd32 (+ at 52) #x30000) (sd32 (+ at 56) 1)                 ; PDE coverage, 64K|128K, GPCs
  (sd32 (+ at 60) #x503) (sd32 (+ at 64) #x503) (sd32 (+ at 68) #x80) (sd32 (+ at 72) +gmmu-va-bits+)
  (sd64 (+ at 80) #x55)
  ;; FERMI_TWOD_A, MAXWELL_B, MAXWELL_COMPUTE_B, MAXWELL_CHANNEL_GPFIFO_A, KEPLER_INLINE_TO_MEMORY_B,
  ;; MAXWELL_DMA_COPY_A: the GM20B's, also in a build of another GPU model, as ScarletNX answers this request
  (sd32 (+ at 88) #x902D) (sd32 (+ at 92) #xB197) (sd32 (+ at 96) #xB1C0)
  (sd32 (+ at 100) #xB06F) (sd32 (+ at 104) #xA140) (sd32 (+ at 108) #xB0B5)
  (sd32 (+ at 112) 1) (sd32 (+ at 120) 2) (sd32 (+ at 124) 1) (sd32 (+ at 132) 1) (sd32 (+ at 136) #x21D70)
  (sd64 (+ at 144) #x6230326D67)                                                    ; "gm20b"
  nil)

(defconstant +ga10f-chars+ #x100)      ; where the GA10F's answers wait for the second output, past the request

(mx-model-case
 (:ga10f
  (defun ctrlgpu-characteristics-ga10f (at &optional (size #xD0))
    "the GA10F's IoctlGpuCharacteristics, SIZE bytes (>= 0xD0) at AT: the first 0x70 bytes in the GM20B's layout"
    (declare (type u32 at size))
    (dotimes (i (max #xD0 size)) (sd8 (+ at i) 0))
    (sd32 at #x170) (sd32 (+ at 4) #xE) (sd32 (+ at 8) #xA1) (sd32 (+ at 12) 1)    ; arch, impl, rev, one GPC
    (sd64 (+ at 16) #x100000)
    (sd32 (+ at #x20) 6) (sd32 (+ at #x24) #x20) (sd32 (+ at #x2C) #x10000)          ; TPCs a GPC, AXI, compression page
    (sd32 (+ at #x30) #x15) (sd32 (+ at #x38) 1)                                     ; PDE coverage bits, GPC mask
    (sd32 (+ at #x3C) #x808) (sd32 (+ at #x40) #x806) (sd32 (+ at #x44) #x60)       ; SM and SPA versions, warps
    (sd32 (+ at #x48) +gmmu-va-bits+)
    (sd64 (+ at #x50) #x935FAF1EDC0155)
    (sd32 (+ at #x58) +class-2d+) (sd32 (+ at #x5C) +class-3d+) (sd32 (+ at #x60) +class-compute+)
    (sd32 (+ at #x64) (mx-model-value :gpfifo-class)) (sd32 (+ at #x68) +class-i2m+) (sd32 (+ at #x6C) +class-dma+)
    ;; eight 16-bit ioctl limits
    (sd32 (+ at #x70) #x000F001F) (sd32 (+ at #x74) #x0021002B) (sd32 (+ at #x78) #xFFFF000D)
    (sd32 (+ at #x7C) #xFFFFFFFF)
    (sd32 (+ at #x84) 1) (sd32 (+ at #x88) 1) (sd32 (+ at #x8C) 1) (sd32 (+ at #x90) 4) (sd32 (+ at #x98) 1)
    (sd64 (+ at #xA8) #x6761313066)                                                  ; "ga10f"
    (sd32 (+ at #xB4) 2) (sd32 (+ at #xB8) #x40) (sd32 (+ at #xBC) 3) (sd32 (+ at #xC0) 7) (sd32 (+ at #xC4) 1)
    (sd32 (+ at #xC8) 1)
    nil)

  (defun ioctl-ctrlgpu-ga10f (cmd n)
    "the GA10F's answers that the GM20B's have no place for -> the NvResult, or #xFFFFFFFF for the GM20B's"
    (declare (type u32 cmd n))
    (case (nv-ioctl-cmd cmd)
      (5 (if (>= (nv-ioctl-length cmd) #xE0)                        ; GET_CHARACTERISTICS: 0xE0 (0xD0) or 0xE8+ (0xD8, HOS 22+)
             (let ((sz (min (- (nv-ioctl-length cmd) 16) #xD8)))
               (declare (type u32 sz))
               (ctrlgpu-characteristics-ga10f +ga10f-chars+ sz) (sd64 0 sz)
               (setq *nv-x-off* +ga10f-chars+ *nv-x-len* sz) nv-ok)
             #xFFFFFFFF))
      (6 (sd32 16 #x3F) (setq *nv-x-off* 16 *nv-x-len* 4) nv-ok)   ; GET_TPC_MASKS: six TPCs
      (#x13 (cond ((= (nv-ioctl-dir cmd) 3)                            ; NUM_VSMS: {gpc, tpc} of the twelve SMs
                   (dotimes (k 12)
                     (sd8 (+ +ga10f-chars+ (* 2 k)) 0) (sd8 (+ +ga10f-chars+ (* 2 k) 1) (floor k 2)))
                   (dotimes (i (min n 24)) (sd8 i (d8 (+ +ga10f-chars+ i))))
                   (setq *nv-x-off* +ga10f-chars+ *nv-x-len* 24) nv-ok)
                  (t (sd32 0 12) (sd32 4 0) nv-ok)))
      (#x14 (if (= (nv-ioctl-dir cmd) 3)                            ; VSMS_MAPPING on Ounce: 12 SMs across 6 TPCs
                (progn (dotimes (k 12)
                         (sd8 (+ +ga10f-chars+ (* 2 k)) 0) (sd8 (+ +ga10f-chars+ (* 2 k) 1) (floor k 2)))
                       (dotimes (i (min n 24)) (sd8 i (d8 (+ +ga10f-chars+ i))))
                       (setq *nv-x-off* +ga10f-chars+ *nv-x-len* 24) nv-ok)
                #xFFFFFFFF))
      (#x1F (dotimes (e 3)                                          ; GET_ENGINE_INFO: graphics, copy, async copy
              (sd32 (+ +ga10f-chars+ (* 16 e)) e) (sd32 (+ +ga10f-chars+ (* 16 e) 4) 0)
              (sd32 (+ +ga10f-chars+ (* 16 e) 8) e) (sd32 (+ +ga10f-chars+ (* 16 e) 12) 0))
            (sd32 0 48) (setq *nv-x-off* +ga10f-chars+ *nv-x-len* 48) nv-ok)
      (otherwise #xFFFFFFFF)))))

(defun ioctl-ctrlgpu (cmd n)
  (declare (type u32 cmd n) (ignorable n))
  (let ((r (mx-model-case (:ga10f (ioctl-ctrlgpu-ga10f cmd n)) (t #xFFFFFFFF))))
    (declare (type u32 r))
    (if (/= r #xFFFFFFFF) r (ioctl-ctrlgpu-gm20b cmd))))

(defun ioctl-ctrlgpu-gm20b (cmd)
  (declare (type u32 cmd))
  (case (nv-ioctl-cmd cmd)
    (1 (sd32 0 1) nv-ok)                                                    ; ZCULL_GET_CTX_SIZE
    (2 (sd32 0 #x20) (sd32 4 #x20) (sd32 8 #x400) (sd32 12 #x800) (sd32 16 #x20)   ; ZCULL_GET_INFO
       (sd32 20 #x20) (sd32 24 #xC0) (sd32 28 #x20) (sd32 32 #x40) (sd32 36 #x10)
       nv-ok)
    ((3 4) nv-ok)                                                           ; ZBC_SET_TABLE, ZBC_QUERY_TABLE
    (5 (ctrlgpu-characteristics 16) (sd64 0 #xA0) (setq *nv-x-off* 16 *nv-x-len* #xA0) nv-ok)
    (6 (sd32 16 3) (setq *nv-x-off* 16 *nv-x-len* 4) nv-ok)                 ; GET_TPC_MASKS
    (#x13 (sd32 0 2) (sd32 4 0)                                             ; NUM_VSMS, then {gpc, tpc} of each SM
          (sd32 #x100 #x01000000) (setq *nv-x-off* #x100 *nv-x-len* 4) nv-ok)
    (#x14 (if (= (nv-ioctl-dir cmd) 3)                                      ; VSMS_MAPPING, in its own buffer
              (progn (sd32 0 #x01000000) (setq *nv-x-off* 0 *nv-x-len* 4))
              (progn (sd32 0 7) (sd32 4 1)))                                ; ZBC_GET_ACTIVE_SLOT_MASK
          nv-ok)
    (#x15 (sd32 0 100) nv-ok)                                               ; PMU_GET_GPU_LOAD
    (#x1C (sd64 0 (gpu-ticks)) nv-ok)                                       ; GET_GPU_TIME
    (otherwise (nv-unknown-ioctl cmd))))

;;; ---- /dev/nvhost-gpu: a GPU channel ---------------------------------------------------------------------------

(defun nv-syncpt-alloc ()
  "allocate a syncpoint id from nvdrv/GPU's allocator -> id in [+SYNCPT-FIRST+, +CHANNELS+), or 0 when none is free"
  (maxwell-syncpt-alloc))

(defun nv-syncpt-free (id)
  "release syncpoint ID back to nvdrv/GPU's allocator"
  (declare (type u32 id))
  (maxwell-syncpt-free id)
  nil)

(defun nv-tsg-share (fd sp)
  "if FD is bound to a TSG that another channel FD in the same subcontext already joined, share its MME state with SP"
  (declare (type u32 fd sp))
  (let ((tsg (aref *nvf-tsg* fd))
        (shared nil))
    (declare (type u32 tsg))
    (when (and (/= tsg 0) (/= sp 0))
      (dotimes (other nv-fds)
        (when (and (not shared) (/= other fd) (= (aref *nvf-dev* other) dev-gpu)
                   (= (aref *nvf-tsg* other) tsg) (= (aref *nvf-subctx* other) (aref *nvf-subctx* fd))
                   (/= (aref *nvf-chan* other) 0))
          (maxwell-channel-share sp (aref *nvf-chan* other))
          (setq shared t)))))
  nil)

(defun gpu-channel (fd)
  "the fd's channel, opened on first use -> its number, which is its syncpoint's id, or 0 when none is free"
  (declare (type u32 fd))
  (when (= (aref *nvf-chan* fd) 0)
    (let ((sp (maxwell-channel-open)))
      (declare (type u32 sp))
      (setf (aref *nvf-chan* fd) sp)
      (when (/= sp 0) (nv-tsg-share fd sp))))
  (aref *nvf-chan* fd))

(defun gpu-submit (fd cmd n extra extra-size)
  "SUBMIT_GPFIFO (the entries after the 24-byte header) or SUBMIT_GPFIFO_EX (in EXTRA, guest memory)"
  (declare (type u32 fd cmd n) (type u64 extra extra-size))
  (let* ((num (d32 8)) (flags (d32 12)) (fid (d32 16)) (fval (d32 20)) (ex (= (nv-ioctl-cmd cmd) #x1B))
         (room (if ex (if (= extra 0) 0 (floor extra-size 8)) (if (> n 24) (floor (- n 24) 8) 0)))
         (sp (gpu-channel fd))
         (host (if (logbitp 1 flags) 2 0))
         (incs (+ host (if (logbitp 8 flags) fval 0)))
         (wait-id (if (and (logbitp 0 flags) (/= fid +no-syncpt+)) fid +no-syncpt+)))
    (declare (type u32 num flags fid fval room sp host incs wait-id))
    (when (> num room)
      (when (nv-say-once 7) (say 0 "nvdrv: SUBMIT_GPFIFO of " (udec num) " entries in a buffer of " (udec room)))
      (setq num room))
    (if (= sp 0)
        nv-insufficient-memory
        (let ((promised (maxwell-syncpt-promise sp incs)))
          (declare (type u32 promised))
          (when (= (maxwell-submit-begin sp num host wait-id fval) 1)
            (dotimes (i num) (maxwell-submit-entry (if ex (wr64 (+ extra (* 8 i))) (d64 (+ 24 (* 8 i))))))
            (nv-gpu-kick))
          (sd32 16 sp)
          (sd32 20 promised)
          nv-ok))))

(defun ioctl-gpu (fd cmd n extra extra-size)
  (declare (type u32 fd cmd n) (type u64 extra extra-size))
  (case (nv-ioctl-cmd cmd)
    ((1 3 #xA #xB #xC #xD #x17 #x1D) nv-ok)                                ; channel set-up nothing here reads
    ((8 #x1B) (gpu-submit fd cmd n extra extra-size))
    (9 (sd64 8 (d32 0)) nv-ok)                                              ; ALLOC_OBJ_CTX: the class names the object
    (#x14 (setf (aref *nvf-user* fd) (d64 0)) nv-ok)                        ; SET_USER_DATA
    (#x15 (sd64 0 (aref *nvf-user* fd)) nv-ok)                              ; GET_USER_DATA
    (#x16 (dotimes (i n) (sd8 i 0)) nv-ok)                                  ; GET_ERROR_NOTIFICATION: none
    ((#x18 #x1A) (let ((sp (gpu-channel fd)))                         ; ALLOC_GPFIFO_EX / EX2: the fence as it stands
                  (declare (type u32 sp))
                  (sd32 12 sp) (sd32 16 (maxwell-syncpt-read sp)))
                nv-ok)
    (otherwise
     (mx-model-case
      (:ga10f (case (nv-ioctl-cmd cmd)
                (#x20 nv-ok)                                                ; OPEN
                (#x1E (if (< n 16)                                          ; GET_USER_SYNCPOINT: gpu_va, syncpoint_id, max
                          nv-bad-parameter
                          (let* ((sp (gpu-channel fd))
                                 (gva (if (= sp 0) 0 (maxwell-syncpt-gva sp))))
                            (declare (type u32 sp) (type u64 gva))
                            (when (and (/= sp 0) (= gva 0))
                              (setq gva (va-alloc va-unit va-unit))
                              (when (/= gva 0) (maxwell-syncpt-set-gva sp gva)))
                            (if (= gva 0)
                                nv-insufficient-memory
                                (progn (sd64 0 gva) (sd32 8 sp) (sd32 12 (maxwell-syncpt-read sp)) nv-ok)))))
                (#x1F (if (< n 8) nv-bad-parameter nv-ok))                  ; SET_PREEMPTION_MODE
                (otherwise (nv-unknown-ioctl cmd))))
      (t (nv-unknown-ioctl cmd))))))

;;; ---- /dev/nvhost-tsg-gpu: the GA10F's TSG, which groups channel fds -----------------------------------------------

(mx-model-case
 (:ga10f
  (defun ioctl-tsg (fd cmd)
    (declare (type u32 fd cmd))
    (let ((ch (d32 0)) (sub 0) (r nv-ok))
      (declare (type u32 ch sub r))
      (cond
        ((= cmd #xC0045408) (if (/= ch 0) nv-ok nv-bad-parameter))
        ((not (or (= cmd #xC0045401) (= cmd #xC0045402) (= cmd #xC018540B))) nv-not-implemented)
        (t
         (when (= cmd #xC018540B)                                   ; BIND_CHANNEL_EX: the subcontext, 16 bytes of 0
           (setq sub (d32 4))
           (when (>= sub 64) (setq r nv-bad-parameter))
           (dotimes (i 16) (when (/= (d8 (+ 8 i)) 0) (setq r nv-bad-parameter))))
         (cond ((/= r nv-ok) r)
               ((or (>= ch nv-fds) (/= (aref *nvf-dev* ch) dev-gpu)) nv-bad-parameter)
               ((= cmd #xC0045402)                                  ; UNBIND_CHANNEL: one this TSG has
                (if (/= (aref *nvf-tsg* ch) fd)
                    nv-bad-parameter
                    (progn (setf (aref *nvf-tsg* ch) 0 (aref *nvf-subctx* ch) 0) nv-ok)))
               ((/= (aref *nvf-tsg* ch) 0) nv-invalid-state)        ; bound already
               (t (setf (aref *nvf-tsg* ch) fd (aref *nvf-subctx* ch) sub)
                  (when (/= (aref *nvf-chan* ch) 0) (nv-tsg-share ch (aref *nvf-chan* ch)))
                  nv-ok))))))))

;;; ---- host1x channels: /dev/nvhost-nvdec, /dev/nvhost-vic, /dev/nvhost-nvjpg (UNVERIFIED) ------------------------

(defconstant +h1x-cb-words+ #x100000)
(defconstant +h1x-job-words+ (ash 1 24))

(defun h1x-chan-alloc (dev)
  "allocate a host1x channel slot for DEV -> 1 + slot, or 0 when full (UNVERIFIED)"
  (declare (type u8 dev))
  (let ((slot 0))
    (declare (type u8 slot))
    (dotimes (c +h1x-chans+)
      (when (and (= slot 0) (= (aref *h1x-used* c) 0))
        (setf (aref *h1x-used* c) 1
              (aref *h1x-cls* c) (cond ((= dev dev-vic) #x5D)
                                       ((= dev dev-nvdec) #xF0)
                                       (t #xC0))
              (aref *h1x-method* c) 0
              (aref *h1x-payload* c) 0)
        (let ((base (* c +h1x-regs+)))
          (declare (type u32 base))
          (dotimes (r +h1x-regs+) (setf (aref *h1x-regs* (+ base r)) 0)))
        (setq slot (+ c 1))))
    slot))

(defun h1x-chan-free (fd)
  "release host1x channel slot held by FD (UNVERIFIED)"
  (declare (type u32 fd))
  (let ((s (aref *nvf-h1x-ch* fd)))
    (declare (type u8 s))
    (when (/= s 0)
      (setf (aref *h1x-used* (- s 1)) 0
            (aref *nvf-h1x-ch* fd) 0)))
  nil)

(defun h1x-owns-syncpt-p (fd id)
  (declare (type u32 fd id))
  (if (= id 0)
      nil
      (let ((base (* fd h1x-syncpts)) (found nil))
        (declare (type u32 base))
        (dotimes (i h1x-syncpts found)
          (when (= (aref *nvf-h1x-sp* (+ base i)) id) (setq found t))))))

(defun h1x-get-syncpt (fd n)
  (declare (type u32 fd n))
  (if (< n 8)
      nv-bad-parameter
      (let ((idx (d32 0)))
        (declare (type u32 idx))
        (if (>= idx h1x-syncpts)
            nv-bad-parameter
            (let* ((slot (+ (* fd h1x-syncpts) idx))
                   (sp (aref *nvf-h1x-sp* slot)))
              (declare (type u32 slot sp))
              (when (= sp 0)
                (setq sp (nv-syncpt-alloc))
                (setf (aref *nvf-h1x-sp* slot) sp))
              (if (= sp 0)
                  nv-insufficient-memory
                  (progn (sd32 4 sp) nv-ok)))))))

(defun h1x-map-buffer (n)
  (declare (type u32 n))
  (if (< n 12)
      nv-bad-parameter
      (let ((count (min (d32 0) (floor (- n 12) 8)))
            (r nv-ok))
        (declare (type u32 count r))
        (dotimes (i count)
          (let* ((at (+ 12 (* 8 i)))
                 (e (h1x-iova-map (d32 at))))
            (declare (type u32 at e))
            (sd32 (+ at 4) *h1x-iova-out*)
            (when (and (/= e nv-ok) (= r nv-ok)) (setq r e))))
        r)))

(defun h1x-wait-threshold (cur v)
  "resolve 24-bit host1x WaitSyncpt threshold V nearest current CUR (UNVERIFIED)"
  (declare (type u32 cur v))
  (let* ((range (ash 1 24))
         (tval (logior (logand cur (lognot (- range 1))) (logand v #xFFFFFF)))
         (diff (sext 32 (wrap 32 (- tval cur)))))
    (declare (type u32 range tval) (type (signed-byte 32) diff))
    (if (< diff (- (ash range -1))) (wrap 32 (+ tval range)) tval)))

(defun h1x-control-method (ch method v)
  "execute CH_CLASS_CONTROL method METHOD with payload V on channel CH (UNVERIFIED)"
  (declare (type u32 ch method v))
  (case method
    (#x08 (let ((id (ash v -24))
                (th (h1x-wait-threshold (maxwell-syncpt-read (ash v -24)) v)))
            (declare (type u32 id th))
            (when (not (maxwell-syncpt-reached-p id th)) (nv-gpu-run))))
    (#x4E (setf (aref *h1x-payload* ch) v))
    (#x50 (when (not (maxwell-syncpt-reached-p v (aref *h1x-payload* ch))) (nv-gpu-run))))
  nil)

(defun h1x-nvdec-execute (ch)
  "complete an NVDEC Execute trigger by writing nvdec_status_s (UNVERIFIED)"
  (declare (type u32 ch))
  (let* ((base (* ch +h1x-regs+))
         (app (aref *h1x-regs* (+ base #x80)))
         (st-iova (ash (the u64 (aref *h1x-regs* (+ base #x109))) 8))
         (pic-iova (ash (the u64 (aref *h1x-regs* (+ base #x101))) 8))
         (st (h1x-iova-guest st-iova 16))
         (ok (or (= app 3) (= app 5) (= app 7) (= app 9))))
    (declare (type u32 base app) (type u64 st-iova pic-iova st))
    (when (/= st 0)
      (let ((mbs 1))
        (declare (type u32 mbs))
        (when (= app 3)
          (let ((pic (h1x-iova-guest pic-iova #x6C)))
            (declare (type u64 pic))
            (when (/= pic 0)
              (let ((mw (wr32 (+ pic #x64))) (mh (wr32 (+ pic #x68))))
                (declare (type u32 mw mh))
                (when (and (> mw 0) (<= mw 256) (> mh 0) (<= mh 256)) (setq mbs (* mw mh)))))))
        (ww32 st (if ok mbs 0))
        (ww32 (+ st 4) 0)
        (ww32 (+ st 8) 100000)
        (ww32 (+ st 12) (if ok 0 1))))
    (setq *h1x-nvdec-jobs* (+ *h1x-nvdec-jobs* 1)))
  nil)

(defun h1x-vic-execute (ch)
  "complete a VIC Execute trigger and account completed VIC job (UNVERIFIED)"
  (declare (type u32 ch) (ignorable ch))
  (setq *h1x-vic-jobs* (+ *h1x-vic-jobs* 1))
  nil)

(defun h1x-execute-command (dev ch method v)
  "dispatch one host1x word command to CONTROL or engine registers via THI (UNVERIFIED)"
  (declare (type u8 dev) (type u32 ch method v))
  (cond ((= (aref *h1x-cls* ch) #x01) (h1x-control-method ch method v))
        ((= method #x10) (setf (aref *h1x-method* ch) v))
        ((and (= method #x11) (< (aref *h1x-method* ch) +h1x-regs+))
         (let ((m (aref *h1x-method* ch)))
           (declare (type u32 m))
           (setf (aref *h1x-regs* (+ (* ch +h1x-regs+) m)) v)
           (when (= m #xC0)
             (cond ((= dev dev-vic) (h1x-vic-execute ch))
                   ((= dev dev-nvdec) (h1x-nvdec-execute ch))
                   ((= dev dev-nvjpg) (setq *h1x-nvjpg-jobs* (+ *h1x-nvjpg-jobs* 1))))))))
  nil)

(defun h1x-run-words (dev ch addr words)
  "interpret WORDS little-endian host1x opcodes from guest ADDR on DEV channel CH (UNVERIFIED)"
  (declare (type u8 dev) (type u32 ch words) (type u64 addr))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i words) do
      (let* ((c (wr32 (+ addr (* 4 i))))
             (mode (ash c -28))
             (method (ldb (byte 12 16) c))
             (val (logand c #xFFFF)))
        (declare (type u32 c mode method val))
        (setq i (+ i 1))
        (case mode
          (0 (setf (aref *h1x-cls* ch) (ldb (byte 10 6) val))
             (let ((mask (logand val #x3F)))
               (declare (type u32 mask))
               (dotimes (k 6)
                 (when (logbitp k mask)
                   (if (>= i words) (progn (setq i words) (return))
                       (progn (h1x-execute-command dev ch (+ method k) (wr32 (+ addr (* 4 i))))
                              (setq i (+ i 1))))))))
          ((1 2)
           (if (> val (- words i))
               (setq i words)
               (dotimes (k val)
                 (h1x-execute-command dev ch (if (= mode 1) (+ method k) method) (wr32 (+ addr (* 4 i))))
                 (setq i (+ i 1)))))
          (3 (dotimes (k 16)
               (when (logbitp k val)
                 (if (>= i words) (progn (setq i words) (return))
                     (progn (h1x-execute-command dev ch (+ method k) (wr32 (+ addr (* 4 i))))
                            (setq i (+ i 1)))))))
          (4 (h1x-execute-command dev ch method val))
          (otherwise (setq i words))))))
  nil)

(defun h1x-submit (fd n)
  "validate host1x submit buffers/syncpoints, promise fences, run valid command buffers, and advance syncpoints (UNVERIFIED)"
  (declare (type u32 fd n))
  (if (< n #x10)
      nv-bad-parameter
      (let* ((ncb (d32 0)) (nrel (d32 4)) (ninc (d32 8)) (nfe (d32 12))
             (o-inc (+ #x10 (* 16 ncb) (* 20 nrel)))
             (o-fe (+ o-inc (* 20 ninc))))
        (declare (type u64 ncb nrel ninc nfe o-inc o-fe))
        (if (> o-fe n)
            nv-bad-parameter
            (let ((foreign nil) (total (+ 4 ncb (* 2 ninc))) (dev (aref *nvf-dev* fd))
                  (chslot (aref *nvf-h1x-ch* fd)))
              (declare (type u64 total) (type u8 dev chslot))
              (dotimes (i ninc)
                (unless (h1x-owns-syncpt-p fd (d32 (+ o-inc (* 20 i))))
                  (setq foreign t)))
              (if foreign
                  nv-bad-parameter
                  (progn
                    ;; Validate total command buffer size budget first (H1_JOB_WORDS = 1<<24).
                    (dotimes (i ncb)
                      (let* ((at (+ #x10 (* 16 i)))
                             (memid (d32 at))
                             (off (d32 (+ at 4)))
                             (words (d32 (+ at 8)))
                             (addr (nvmap-get-info memid))
                             (sz *nvmap-last-size*))
                        (declare (type u32 at memid off words sz) (type u64 addr))
                        (when (and (/= addr 0) (> words 0) (<= words +h1x-cb-words+) (= (logand off 3) 0)
                                   (<= (+ (the u64 off) (* 4 (the u64 words))) sz))
                          (setq total (+ total words)))))
                    (if (> (- total 4) +h1x-job-words+)
                        nv-bad-parameter
                        (progn
                          ;; Promise fences before execution and fill out fences
                          (dotimes (i ninc)
                            (let* ((id (d32 (+ o-inc (* 20 i))))
                                   (cnt (min (d32 (+ o-inc (* 20 i) 4)) 65536))
                                   (promised (maxwell-syncpt-promise id cnt)))
                              (declare (type u32 id cnt promised))
                              (when (and (< i nfe) (<= (+ o-fe (* 4 (+ i 1))) n))
                                (sd32 (+ o-fe (* 4 i)) promised))))
                          ;; Execute each valid command buffer on this channel's host1x context
                          (when (/= chslot 0)
                            (let ((ch (- chslot 1)))
                              (declare (type u32 ch))
                              (dotimes (i ncb)
                                (let* ((at (+ #x10 (* 16 i)))
                                       (memid (d32 at))
                                       (off (d32 (+ at 4)))
                                       (words (d32 (+ at 8)))
                                       (addr (nvmap-get-info memid))
                                       (sz *nvmap-last-size*))
                                  (declare (type u32 at memid off words sz) (type u64 addr))
                                  (when (and (/= addr 0) (> words 0) (<= words +h1x-cb-words+) (= (logand off 3) 0)
                                             (<= (+ (the u64 off) (* 4 (the u64 words))) sz))
                                    (h1x-run-words dev ch (+ addr off) words))))))
                          ;; Advance syncpoints after command stream completion
                          (dotimes (i ninc)
                            (let* ((id (d32 (+ o-inc (* 20 i))))
                                   (cnt (min (d32 (+ o-inc (* 20 i) 4)) 65536)))
                              (declare (type u32 id cnt))
                              (dotimes (_ cnt) (maxwell-syncpt-incr id))))
                          (when (> ninc 0) (nv-events-check) (nv-gpu-kick))
                          nv-ok)))))))))

(defun ioctl-host1x (fd cmd n)
  (declare (type u32 fd cmd n))
  (let ((grp (nv-ioctl-group cmd))
        (nr (nv-ioctl-cmd cmd)))
    (declare (type u32 grp nr))
    (cond
      ((and (= grp #x48) (= nr 1)) nv-ok)                             ; SET_NVMAP_FD
      ((= grp 0)
       (case nr
         (1 (h1x-submit fd n))                                          ; SUBMIT
         (2 (h1x-get-syncpt fd n))                                      ; GET_SYNCPOINT
         (3 (if (< n 8) nv-bad-parameter (progn (sd32 4 0) nv-ok)))     ; GET_WAITBASE
         ((7 #x0B #x0D) nv-ok)                                          ; SET_SUBMIT_TIMEOUT / PRIORITY
         (9 (h1x-map-buffer n))                                         ; MAP_BUFFER
         (#xA nv-ok)                                                    ; UNMAP_BUFFER
         (#x23 (when (>= n 8) (sd32 0 614400000) (sd32 4 0)) nv-ok)     ; GET_CLK_RATE
         (#x24 nv-ok)                                                   ; SET_CLK_RATE
         (otherwise (nv-unknown-ioctl cmd))))
      (t (nv-unknown-ioctl cmd)))))

;;; ---- the fds and the commands ----------------------------------------------------------------------------------

(defun nv-path-byte (path size i)
  "byte I of the guest's path at PATH, SIZE bytes: 0 past them"
  (declare (type u64 path size i))
  (if (< i size) (wr8 (+ path i)) 0))

;; (nv-path-is path size "literal"): the guest's path is the literal, then a NUL (or its end)
(defmacro nv-path-is (path size s)
  `(and ,@(loop for c across s for i from 0 collect `(= (nv-path-byte ,path ,size ,i) ,(char-code c)))
        (= (nv-path-byte ,path ,size ,(length s)) 0)))

(defun nv-open-dev (path size)
  (declare (type u64 path size))
  (cond ((= path 0) dev-other)
        ((nv-path-is path size "/dev/nvmap") dev-nvmap)
        ((nv-path-is path size "/dev/nvhost-as-gpu") dev-as)
        ((nv-path-is path size "/dev/nvhost-ctrl") dev-ctrl)
        ((nv-path-is path size "/dev/nvhost-ctrl-gpu") dev-ctrlgpu)
        ((nv-path-is path size "/dev/nvhost-gpu") dev-gpu)
        ((and (mx-model-has :tsg) (nv-path-is path size "/dev/nvhost-tsg-gpu")) dev-tsg)
        ((nv-path-is path size "/dev/nvhost-nvdec") dev-nvdec)
        ((nv-path-is path size "/dev/nvhost-vic") dev-vic)
        ((nv-path-is path size "/dev/nvhost-nvjpg") dev-nvjpg)
        ((nv-path-is path size "/dev/nvhost-nvenc") dev-nvenc)
        ((nv-path-is path size "/dev/nvhost-msenc") dev-msenc)
        ((nv-path-is path size "/dev/nvhost-prof-gpu") dev-prof)
        ((nv-path-is path size "/dev/nvhost-sched-gpu") dev-sched)
        ((nv-path-is path size "/dev/nvdisp-ctrl") dev-nvdisp)
        ((or (nv-path-is path size "/dev/nvhost-ctrl-nvdec")
             (nv-path-is path size "/dev/nvhost-ctrl-vic")
             (nv-path-is path size "/dev/nvhost-ctrl-nvjpg")
             (nv-path-is path size "/dev/nvhost-ctrl-isp")
             (nv-path-is path size "/dev/nvhost-isp")
             (nv-path-is path size "/dev/nvhost-vi")
             (nv-path-is path size "/dev/nvhost-tsec"))
         dev-h1x-ctrl)
        (t dev-other)))

(defun nv-close (fd)
  "fd FD's channel (its queue run first) goes, its slots unregistered and its events cleared"
  (declare (type u32 fd))
  (when (and (= (aref *nvf-dev* fd) dev-gpu) (/= (aref *nvf-chan* fd) 0))
    (nv-gpu-run)
    (let* ((sp (aref *nvf-chan* fd))
           (gva (maxwell-syncpt-gva sp)))
      (declare (type u32 sp) (type u64 gva))
      (when (/= gva 0) (va-free gva va-unit))
      (maxwell-channel-close sp)))
  (when (dev-h1x-p (aref *nvf-dev* fd))
    (h1x-chan-free fd)
    (let ((base (* fd h1x-syncpts)))
      (declare (type u32 base))
      (dotimes (i h1x-syncpts)
        (let ((sp (aref *nvf-h1x-sp* (+ base i))))
          (declare (type u32 sp))
          (when (/= sp 0)
            (nv-syncpt-free sp)
            (setf (aref *nvf-h1x-sp* (+ base i)) 0))))))
  (when (= (aref *nvf-dev* fd) dev-tsg)                ; its channels leave it
    (dotimes (c nv-fds) (when (= (aref *nvf-tsg* c) fd) (setf (aref *nvf-tsg* c) 0 (aref *nvf-subctx* c) 0))))
  (dotimes (k nv-chev) (event-clear (nvfd-event fd k)))
  (dotimes (s nv-slots) (event-clear (nvev-event fd s)))
  (as-fd-reset fd)
  (setf (aref *nvev-reg* fd) 0 (aref *nvev-armed* fd) 0 (aref *nvf-dev* fd) dev-none (aref *nvf-chan* fd) 0 (aref *nvf-user* fd) 0
        (aref *nvf-tsg* fd) 0 (aref *nvf-subctx* fd) 0)
  nil)

(defun nv-ioctl (fd cmd in in-size out out-size extra extra-size extra-out)
  "an ioctl on FD -> its NvResult"
  (declare (type u32 fd cmd) (type u64 in in-size out out-size extra extra-size) (type u8 extra-out))
  (if (or (>= fd nv-fds) (= (aref *nvf-dev* fd) dev-none))
      nv-invalid-state
      (let* ((dev (aref *nvf-dev* fd))
             (nin (min in-size nv-scratch)) (nout (min out-size nv-scratch))
             (n (nv-ioctl-length cmd)) (r nv-ok))
        (declare (type u8 dev) (type u64 nin nout) (type u32 n r))
        (when (= n 0) (setq n (min (max in-size out-size) nv-scratch)))
        (when (or (= dev dev-as) (= dev dev-gpu) (dev-h1x-p dev)) (setq n (min (max n in-size) nv-scratch)))
        ;; the scratch zeroed as far as a handler reads or writes it (ScarletNX zeroes the whole of it)
        (dotimes (i (min (max n nout #x200) nv-scratch)) (setf (aref *nv-d* i) 0))
        (when (/= in 0) (dotimes (i nin) (setf (aref *nv-d* i) (wr8 (+ in i)))))
        (setq *nv-x-off* 0 *nv-x-len* 0)
        (setq r (cond ((= dev dev-nvmap) (ioctl-nvmap cmd))
                      ((= dev dev-as) (ioctl-as fd cmd n))
                      ((= dev dev-ctrl) (ioctl-ctrl fd cmd n))
                      ((= dev dev-ctrlgpu) (ioctl-ctrlgpu cmd n))
                      ((= dev dev-gpu)
                       (ioctl-gpu fd cmd n (if (= extra-out 0) extra 0) (if (= extra-out 0) extra-size 0)))
                      ((= dev dev-tsg) (mx-model-case (:ga10f (ioctl-tsg fd cmd)) (t nv-ok)))
                      ((dev-h1x-p dev) (ioctl-host1x fd cmd n))
                      ((= dev dev-h1x-ctrl)
                       (let ((grp (nv-ioctl-group cmd)) (nr (nv-ioctl-cmd cmd)))
                         (declare (type u32 grp nr))
                         (cond ((and (= grp #x48) (= nr 1)) nv-ok)
                               ((and (= grp 0) (= nr #x23)) (when (>= n 8) (sd32 0 614400000) (sd32 4 0)) nv-ok)
                               ((and (= grp 0) (= nr #x24)) nv-ok)
                               (t (nv-unknown-ioctl cmd)))))
                      ((or (= dev dev-prof) (= dev dev-sched) (= dev dev-nvdisp)) nv-ok)
                      (t (nv-unknown-ioctl cmd))))
        ;; a parked request writes nothing: it comes again
        (when (and (/= out 0) (= *k-parked* 0)) (dotimes (i nout) (ww8 (+ out i) (aref *nv-d* i))))
        (when (and (= extra-out 1) (= *k-parked* 0) (/= extra 0)
                   (or (= dev dev-as) (= dev dev-ctrlgpu) (= dev dev-gpu)))
          (dotimes (i (min extra-size *nv-x-len*)) (ww8 (+ extra i) (d8 (+ *nv-x-off* i)))))
        r)))

(defipc-command "nns::nvdrv::INvDrvServices" 0 "Open"
  :buffers ((path #x5))
  :outs ((fd u32) (error u32))
  (let ((slot 0))
    (declare (type u32 slot))
    (dotimes (k (- nv-fds 1))
      (when (and (= slot 0) (= (aref *nvf-dev* (+ k 1)) dev-none)) (setq slot (+ k 1))))
    (if (= slot 0)
        (setq fd #xFFFFFFFF error nv-file-operation-failed)
        (let ((d (nv-open-dev path path-size)) (hch 0))
          (declare (type u8 d hch))
          (if (and (dev-h1x-p d) (= (setq hch (h1x-chan-alloc d)) 0))
              (setq fd #xFFFFFFFF error nv-file-operation-failed)
              (progn (nv-close slot)
                     (setf (aref *nvf-dev* slot) d
                           (aref *nvf-h1x-ch* slot) hch)
                     (setq fd slot error nv-ok))))))
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 1 "Ioctl"
  :args ((fd u32) (request u32))
  :buffers ((in #x21) (out #x22))
  :outs ((error u32))
  (setq error (nv-ioctl fd request in in-size out out-size 0 0 0)) rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 2 "Close"
  :args ((fd u32))
  :outs ((error u32))
  (if (and (< fd nv-fds) (/= (aref *nvf-dev* fd) dev-none))
      (progn (nv-close fd) (setq error nv-ok))
      (setq error nv-invalid-state))
  rc-ok)

;; UNVERIFIED: INvDrvServices session initialization, shared memory, status and aruid management
(defipc-command "nns::nvdrv::INvDrvServices" 3 "Initialize"
  :args ((transfer-memory-size u32))
  :handles ((process copy) (transfer-memory copy))
  :outs ((error u32))
  (when (< self obj-max) (setf (aref *nv-sess-init* self) 1))
  (setq error nv-ok)
  rc-ok)

;; a ctrl fd's ids name its event slots, another device's ids 1 to 3 its own events
(defipc-command "nns::nvdrv::INvDrvServices" 4 "QueryEvent"
  :args ((fd u32) (event-id u32))
  :outs ((error u32))
  :out-handles ((event copy))
  (let ((dev (if (< fd nv-fds) (aref *nvf-dev* fd) dev-none)) (e 0))
    (declare (type u8 dev) (type u32 e))
    (cond ((= dev dev-none) (setq error nv-invalid-state event 0) rc-ok)
          (t
           (cond ((and (/= dev dev-ctrl) (>= event-id 1) (< event-id nv-chev))
                  (setq e (+ (nvfd-event fd event-id) 1)))
                 ((and (= dev dev-ctrl) (or (< event-id nv-slots) (= (ash event-id -28) 1)))
                  (setq e (+ (nvev-register fd (logand event-id 63)) 1))))
           (setq event (if (= e 0) (event-give 0) (event-new-handle (- e 1))) error nv-ok)
           (if (= event 0) rc-out-of-handles rc-ok)))))

(defipc-command "nns::nvdrv::INvDrvServices" 5 "MapSharedMem"
  :args ((fd u32) (nvmap-handle u32))
  :handles ((transfer-memory copy))
  :outs ((error u32))
  (setq error (if (and (< fd nv-fds) (/= (aref *nvf-dev* fd) dev-none)) nv-ok nv-invalid-state))
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 6 "GetStatus"
  :outs ((status "nns::nvdrv::NvDrvStatus") (error u32))
  (dotimes (i 8) (out-put (+ status (* i 4)) 4 0))
  (out-put status 4 #x04000000)
  (out-put (+ status 4) 4 #x04000000)
  (out-put (+ status 8) 4 #x00100000)
  (out-put (+ status 12) 4 #x00100000)
  (setq error nv-ok)
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 7 "SetAruidWithoutCheck"
  :args ((aruid "nn::applet::AppletResourceUserId"))
  :outs ((error u32))
  (when (< self obj-max) (setf (aref *nv-sess-aruid* self) aruid))
  (setq error nv-ok)
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 8 "SetAruid"
  :args ((aruid aruid))
  :outs ((error u32))
  (when (< self obj-max) (setf (aref *nv-sess-aruid* self) aruid))
  (setq error nv-ok)
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 9 "DumpStatus"
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 10 "InitializeDevtools"
  :args ((size u32))
  :handles ((transfer-memory copy))
  :outs ((error u32))
  (setq error nv-ok)
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 11 "Ioctl2"
  :args ((fd u32) (request u32))
  :buffers ((in #x21) (inline-in #x21) (out #x22))
  :outs ((error u32))
  (setq error (nv-ioctl fd request in in-size out out-size inline-in inline-in-size 0)) rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 12 "Ioctl3"
  :args ((fd u32) (request u32))
  :buffers ((in #x21) (out #x22) (inline-out #x22))
  :outs ((error u32))
  (setq error (nv-ioctl fd request in in-size out out-size inline-out inline-out-size 1)) rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 13 "SetGraphicsFirmwareMemoryMarginEnabled"
  :args ((enabled u64))
  rc-ok)

(defun nvdrv-reset ()
  (dotimes (fd nv-fds)
    (setf (aref *nvf-dev* fd) dev-none (aref *nvf-chan* fd) 0 (aref *nvf-h1x-ch* fd) 0
          (aref *nvev-reg* fd) 0 (aref *nvev-armed* fd) 0
          (aref *nvf-tsg* fd) 0 (aref *nvf-subctx* fd) 0))
  (dotimes (c +h1x-chans+) (setf (aref *h1x-used* c) 0 (aref *h1x-cls* c) 0 (aref *h1x-method* c) 0 (aref *h1x-payload* c) 0))
  (dotimes (i 4096) (setf (aref *nvf-h1x-sp* i) 0))
  (dotimes (i obj-max) (setf (aref *nv-sess-init* i) 0 (aref *nv-sess-aruid* i) 0))
  (setq *nv-said* 0 *nv-short-waits* 0 *nv-parked-waits* 0 *nv-late-waits* 0
        *nv-gpu-kick* 0 *nv-gpu-look* 0 *nv-gpu-turns* 0
        *h1x-vic-jobs* 0 *h1x-nvdec-jobs* 0 *h1x-nvjpg-jobs* 0)
  (maxwell-reset)
  (nvmem-reset)
  nil)

(defun nvdrv-tick (now)
  "the GPU looks again at its waits: a CPU write, or the 2 s that end any wait"
  (declare (type u64 now) (ignorable now))
  (nv-gpu-kick)
  nil)

;;; ---- promoted nvdrv family commands [UNVERIFIED] --------------------------------------------

(defipc-interface "nns::nvdrv::INvDrvDebugFSServices" :prefix "si-nns-invdrvdebu" :fallback "stub_ok")

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 0 "DebugFSOpen"
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 1 "DebugFSClose"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 2 "GetDebugFSKeys"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 3 "GetDebugFSValue"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 4 "SetDebugFSValue"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)
