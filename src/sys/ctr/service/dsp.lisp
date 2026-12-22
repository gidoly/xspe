;;;; dsp.lisp - dsp::DSP, the service applications drive the DSP through: pipes, interrupt events, components.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; After ScarletNX's src/3ds/services/dsp.c ([SCARLETNX]), ported from
;;;; Azahar core/hle/service/dsp/dsp_dsp.cpp at a4b335e (Copyright 2014-2026
;;;; Citra Emulator Project / Azahar Emulator Project, GPL-2.0-or-later), its
;;;; wire forms checked there against libctru's dsp.c (unverified).
;;;;
;;;;   LoadComponent        answered as loaded: the DSP here needs no program
;;;;                        (audio/dsp.lisp); UnloadComponent, the caches,
;;;;                        SetSemaphore and its mask, ForceHeadphoneOut: nothing
;;;;   WriteProcessPipe     the audio pipe's state changes, the binary pipe's
;;;;                        requests; another pipe is refused by name
;;;;   ReadPipe(IfPossible) the pipe's bytes into static buffer 0; a ReadPipe
;;;;                        the pipe cannot fill hangs the hardware: refused
;;;;   RegisterInterruptEvents  an event for interrupt 0, 1 or a pipe's (2),
;;;;                        at most six; the DSP signals a pipe's at its answers
;;;;                        and the audio pipe's at each frame
;;;;   GetSemaphoreEventHandle  an event the application signals after it
;;;;                        writes a region; the DSP reads the region at its
;;;;                        frame instead, so nothing waits on it
;;;;   RecvData(0)          whether the DSP is stopped; RecvDataIsReady 1;
;;;;                        GetHeadphoneStatus none; ConvertProcessAddress-
;;;;                        FromDspDram the DSP's word address in DSP RAM
;;;;
;;;; libctru reads its component from sdmc:/3ds/dspfirm.cdc: the SD card
;;;; holds a stand-in there when it has none (DSP-COMPONENT-FILE), the CDC's
;;;; header with no code, as ScarletNX writes it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::dsp" :services ("dsp::DSP") :commands ())

(defconstant +dsp-err-too-many+ #xC860A7FF)

(declaim (type (simple-array u32 (10)) *dsp-irq*)
         (type (simple-array u32 (3)) *dsp-send*)
         (type u32 *dsp-sem* *dsp-sem-val* *dsp-sem-mask* *dsp-loaded* *dsp-force-hp*))
(defparameter *dsp-irq* (make-array 10 :element-type 'u32 :initial-element 0)) ; interrupt 0, 1, then the pipes'
(defparameter *dsp-send* (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *dsp-sem* 0)
(defparameter *dsp-sem-val* 0)
(defparameter *dsp-sem-mask* #xFFFF)
(defparameter *dsp-loaded* 0)
(defparameter *dsp-force-hp* 0)

(defun dsp-interrupt (pipe)
  "the DSP raises pipe PIPE's interrupt: its event signaled"
  (declare (type u32 pipe))
  (signal-obj (aref *dsp-irq* (+ 2 pipe)))
  nil)

(defun dsp-service-reset ()
  (dotimes (k 10) (setf (aref *dsp-irq* k) 0))
  (dotimes (k 3) (setf (aref *dsp-send* k) 0))
  (setq *dsp-sem* 0 *dsp-sem-val* 0 *dsp-sem-mask* #xFFFF *dsp-loaded* 0 *dsp-force-hp* 0
        *dsp-state* 0 *dsp-next* 0 *dsp-frames* 0 *dsp-backup* 0 *dsp-queue-full* 0)
  (dsp-reset)
  nil)

(defun dsp-frames-due (now)
  "the audio frames due by tick NOW, each to the host"
  (declare (type u64 now))
  (loop while (and (/= *dsp-next* 0) (>= now *dsp-next*))
        do (when (= (dsp-tick) 1) (audio-frame *dsp-frame*))
           (setq *dsp-next* (if (= *dsp-state* 1) (+ *dsp-next* +dsp-frame-ticks+) 0)))
  nil)

;; LoadComponent(size, program mask, data mask, the component mapped for reading) -> loaded
(defctr-raw-command "xspe::ctr::dsp" #x11 (2 2)
  (let ((desc (in 4)) (ea (in 5)))
    (declare (type u32 desc ea))
    (setq *dsp-loaded* 1)
    (out 2 1) (out 3 desc) (out 4 ea))
  +ok+)
;; UnloadComponent, SetSemaphore, GetSemaphore, ClearSemaphore, MaskSemaphore, CheckSemaphoreRequest,
;; SetSemaphoreMask, FlushDataCache, InvalidateDataCache, ForceHeadphoneOut, GetIsDspOccupied
(defctr-raw-command "xspe::ctr::dsp" #x12 (1 0) (setq *dsp-loaded* 0) +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x3 (1 0)
  (let ((reg (logand (in 1) #xFFFF)) (val (logand (in 2) #xFFFF)))
    (declare (type u32 reg val))
    (when (< reg 3) (setf (aref *dsp-send* reg) val)))
  +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x4 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x7 (1 0)
  (setq *dsp-sem-val* (logior *dsp-sem-val* (logand (in 1) #xFFFF)))
  +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x8 (2 0) (out 2 *dsp-sem-val*) +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x9 (1 0)
  (setq *dsp-sem-val* (logand *dsp-sem-val* (lognot (logand (in 1) #xFFFF))))
  +ok+)
(defctr-raw-command "xspe::ctr::dsp" #xA (1 0) (setq *dsp-sem-mask* (logand (in 1) #xFFFF)) +ok+)
(defctr-raw-command "xspe::ctr::dsp" #xB (2 0) (out 2 (logand *dsp-sem-val* *dsp-sem-mask*)) +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x17 (1 0) (setq *dsp-sem-mask* (logand (in 1) #xFFFF)) +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x13 (1 0) +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x14 (1 0) +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x20 (1 0)
  (setq *dsp-force-hp* (if (= (logand (in 1) #xFF) 0) 0 1))
  +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x21 (2 0) (out 2 *dsp-loaded*) +ok+)
;; RecvData(register 0) -> whether the DSP is stopped; RecvDataIsReady -> 1; GetHeadphoneStatus -> none
(defctr-raw-command "xspe::ctr::dsp" #x1 (2 0) (out 2 (if (= *dsp-state* 1) 0 1)) +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x2 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::dsp" #x1F (2 0) (out 2 0) +ok+)
;; ConvertProcessAddressFromDspDram(address) -> the DSP's words in DSP RAM's second half
(defctr-raw-command "xspe::ctr::dsp" #xC (2 0) (out 2 (+ #x1FF40000 (* 2 (in 1)))) +ok+)
;; GetPipeReadableSize(pipe, peer) -> its bytes
(defctr-raw-command "xspe::ctr::dsp" #xF (2 0)
  (out 2 (if (< (in 1) +dsp-pipes+) (logand (aref *dsp-pipe-n* (in 1)) #xFFFF) 0))
  +ok+)
;; GetSemaphoreEventHandle -> an event (copied)
(defctr-raw-command "xspe::ctr::dsp" #x16 (1 2)
  (when (= *dsp-sem* 0) (setq *dsp-sem* (event-new 0)))
  (out 2 0) (out 3 (copy-handle *dsp-sem*))
  +ok+)

;; RegisterInterruptEvents(interrupt, pipe, the event copied; 0 unregisters)
(defctr-raw-command "xspe::ctr::dsp" #x15 (1 0)
  (let* ((type (in 1)) (pipe (in 2)) (h (in 4)) (slot (if (< type 2) type (+ 2 pipe))))
    (declare (type u32 type pipe h slot))
    (if (or (> type 2) (>= pipe +dsp-pipes+))
        (progn (say 0 "ctr: dsp: RegisterInterruptEvents names an interrupt or a pipe the DSP does not have")
               (cpu-stop 1) +ok+)
        (if (= h 0)
            (progn (unless (= (aref *dsp-irq* slot) 0) (obj-unref (aref *dsp-irq* slot)))
                   (setf (aref *dsp-irq* slot) 0)
                   +ok+)
            (let ((o (handle-of-kind h +o-event+)) (n 0))
              (declare (type u32 o n))
              (dotimes (k 10) (unless (= (aref *dsp-irq* k) 0) (setq n (+ n 1))))
              (cond ((= o 0) +r-invalid-handle+)
                    ((>= n 6) +dsp-err-too-many+)
                    (t (obj-ref o)
                       (unless (= (aref *dsp-irq* slot) 0) (obj-unref (aref *dsp-irq* slot)))
                       (setf (aref *dsp-irq* slot) o)
                       +ok+)))))))

;; WriteProcessPipe(pipe, size, static buffer (size << 14 | #x402), its address)
(defctr-raw-command "xspe::ctr::dsp" #xD (1 0)
  (let ((pipe (in 1)) (size (ash (in 3) -14)) (ea (in 4)))
    (declare (type u32 pipe size ea))
    (if (= (dsp-pipe-write pipe ea size) 1)
        +ok+
        (progn (say 0 "ctr: dsp: pipe " (udec pipe) " is not described (the audio and binary pipes are): stopped")
               (cpu-stop 1) +ok+))))

(defun dsp-read-pipe (possible)
  "ReadPipe or, POSSIBLE 1, ReadPipeIfPossible(pipe, peer, size): the bytes into static buffer 0 -> a result"
  (declare (type u32 possible))
  (let ((pipe (in 1)) (size (logand (in 3) #xFFFF)) (to (receive-buffer 0)))
    (declare (type u32 pipe size to))
    (when (or (>= pipe +dsp-pipes+) (< (aref *dsp-pipe-n* (min pipe 7)) size))
      (when (= possible 0)
        ;; the hardware hangs
        (say 0 "ctr: dsp: ReadPipe asks for more than the pipe holds: stopped")
        (cpu-stop 1))
      (setq size 0))
    (cond ((= to 0) +r-invalid-address+)
          (t (let ((n (if (= size 0) 0 (dsp-pipe-read pipe to size))))
               (declare (type u32 n))
               (if (= possible 1)
                   (progn (out 2 n) (out 3 (logior (ash n 14) 2)) (out 4 to))
                   (progn (out 2 (logior (ash n 14) 2)) (out 3 to)))
               +ok+)))))
(defctr-raw-command "xspe::ctr::dsp" #xE (1 2) (dsp-read-pipe 0))
(defctr-raw-command "xspe::ctr::dsp" #x10 (2 2) (dsp-read-pipe 1))

(defun dsp-component-file (buf)
  "the SD card's 3ds/dspfirm.cdc made when it has none, with BUF a staging buffer: a CDC's header
   (an RSA signature's place, DSP1, its size #x300) with no code, which LoadComponent takes"
  (declare (type u32 buf))
  (let ((n (put-literal buf "/3ds/sdmc/3ds")))
    (host-fs-mkdir buf n)
    (let ((m (+ n (put-literal (+ buf n) "/dspfirm.cdc"))))
      (when (= (host-fs-stat buf m) -1)
        (let ((h (host-fs-open buf m #o102)) (cdc (stage-alloc #x300)))
          (declare (type s32 h) (type u32 cdc))
          (when (and (>= h 0) (/= cdc 0))
            (dotimes (k #xC0) (wr32 (+ cdc (* 4 k)) 0))
            (put-literal (+ cdc #x100) "DSP1")
            (wr32 (+ cdc #x104) #x300)
            (host-fs-write h cdc #x300))
          (when (>= h 0) (host-fs-close h)))
        (say 1 "ctr: dsp: the SD card's 3ds/dspfirm.cdc is the stand-in's header: the DSP needs no program"))))
  nil)
