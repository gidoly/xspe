;;;; mle.lisp - Verify 3DS MLE mode (CEVA XpertTeak DSP firmware execution + HLE ARM11 kernel/services).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *mle-dsp-prog*
    '((mov_10 12 a0l)
      (mov_2 a0l 32)
      (inc_a0)
      (mov_2 a0l 33)
      (trap))))

(defmacro write-mle-prog (base)
  (let ((bytes (isa.ceva:ceva-assemble *mle-dsp-prog* 0)))
    `(progn
       ,@(loop for b in bytes for i from 0
               collect `(wr8 (+ ,base ,i) ,b))
       ,(length bytes))))

(defun mle-send-ipc (sess hdr &rest words)
  (let ((cb (+ (tls-of *cur*) #x80)) (i 1))
    (wr32 cb hdr)
    (dolist (w words) (wr32 (+ cb (* 4 i)) w) (setq i (1+ i)))
    (ipc-request sess)
    (rd32 (+ cb 4))))

(defun mle-cb-word (idx)
  (rd32 (+ (tls-of *cur*) #x80 (* 4 idx))))

(defun run-mle-tests ()
  (setq *fmt-verbose* 0 *fail* 0)
  (mem-reset)
  (handles-reset)
  (threads-reset)
  (services-reset)
  (setq *cur* 0)

  ;; 1. HLE kernel/services initialized cleanly alongside MLE DSP bridge
  (check-eq 1 (dsp-hw-active-p) 0)
  (check-eq 2 (dsp-hw-recv-data 0) 1)
  (check-eq 3 (dsp-hw-recv-data-ready-p 0) 1)
  (let* ((o-dsp (session-new (iface-of "xspe::ctr::dsp")))
         (h-dsp (obj-handle o-dsp)))
    (check-eq 6 (mle-send-ipc h-dsp #x00040040 0) +ok+)
    (check-eq 7 (mle-cb-word 2) 1)
    (check-eq 8 (mle-send-ipc h-dsp #x00080000) +ok+)
    (check-eq 9 (mle-cb-word 2) 0)

  ;; Register interrupt events + semaphore event in HLE kernel object table
  (let ((ev0 (event-new 0)) (ev1 (event-new 0)) (ev-sem (event-new 0)))
    (declare (type u32 ev0 ev1 ev-sem))
    (setf (aref *dsp-irq* 0) ev0
          (aref *dsp-irq* 1) ev1
          *dsp-sem* ev-sem)

    ;; 2. Empty stand-in DSP1 component (0 segments) keeps HLE fallback active
    (let ((stub #x08000000))
      (declare (type u32 stub))
      (dotimes (k #xC0) (wr32 (+ stub (* 4 k)) 0))
      (wr32 (+ stub #x100) +dsp1-magic+)
      (wr32 (+ stub #x104) #x300)
      (check-eq 4 (dsp-hw-load-component stub #x300 #xFFFF #xFFFF) 1)
      (check-eq 5 (dsp-hw-active-p) 0))

    ;; 3. Real DSP1 component with Program RAM (CEVA code) + Data RAM (APBP reply block)
    (let* ((cdc #x08001000)
           (prog-off #x300)
           (data-off #x340)
           (prog-len (write-mle-prog (+ cdc prog-off))))
      (declare (type u32 cdc prog-off data-off prog-len))
      (dotimes (k #xC0) (wr32 (+ cdc (* 4 k)) 0))
      (wr32 (+ cdc #x100) +dsp1-magic+)
      (wr32 (+ cdc #x104) #x400)
      (wr8  (+ cdc #x10E) 2) ; 2 segments
      ;; Segment 0: Program RAM (kind 0) at word addr 0
      (wr32 (+ cdc #x120) prog-off)
      (wr32 (+ cdc #x124) 0)
      (wr32 (+ cdc #x128) prog-len)
      (wr8  (+ cdc #x12F) 0)
      ;; Segment 1: Data RAM (kind 2) at word addr #xF000 (4 u16 words = 8 bytes)
      (wr32 (+ cdc #x150) data-off)
      (wr32 (+ cdc #x154) #xF000)
      (wr32 (+ cdc #x158) 8)
      (wr8  (+ cdc #x15F) 2)
      (wr16 (+ cdc data-off 0) #x5A5A)
      (wr16 (+ cdc data-off 2) #x7788)
      (wr16 (+ cdc data-off 4) #x1122)
      (wr16 (+ cdc data-off 6) #x3344)

      ;; LoadComponent -> boots CEVA, runs program, mirrors DMEM, posts APBP replies + IRQs
      (check-eq 10 (dsp-hw-load-component cdc #x400 #xFFFF #xFFFF) 1)
      (check-eq 11 (dsp-hw-active-p) 1)
      (check-eq 12 (if (> *mle-dsp-insns* 0) 1 0) 1)
      (check-eq 13 (rd16 (+ +mle-dsp-dram+ 64)) 12)
      (check-eq 14 (rd16 (+ +mle-dsp-dram+ 66)) 13)
      (check-eq 15 (dsp-hw-recv-data-ready-p 0) 1)
      (check-eq 16 (dsp-hw-recv-data 0) #x7788)
      (check-eq 17 (dsp-hw-recv-data-ready-p 0) 0)
      (check-eq 18 (dsp-hw-recv-data 1) #x1122)
      (check-eq 19 (dsp-hw-recv-data 2) #x3344)
      (check-eq 20 (oa ev0) 1)
      (check-eq 21 (oa ev1) 1)
      (check-eq 22 (oa ev-sem) 1)

      ;; 3b. IPC #x03 (SendData), #x04 (SendDataIsEmpty), #x08 (GetSemaphore) live in MLE
      (check-eq 24 (mle-send-ipc h-dsp #x00080000) +ok+)
      (check-eq 25 (mle-cb-word 2) 1)
      (check-eq 26 (mle-send-ipc h-dsp #x00040040 1) +ok+)
      (check-eq 27 (mle-cb-word 2) 1)
      (check-eq 28 (mle-send-ipc h-dsp #x00030080 1 #xBEEF) +ok+)
      (check-eq 29 (aref *mle-dsp-cmd* 1) #xBEEF)
      (check-eq 30 (mle-send-ipc h-dsp #x00040040 1) +ok+)
      (check-eq 31 (mle-cb-word 2) 0)
      (check-eq 32 (mle-send-ipc h-dsp #x00040040 0) +ok+)
      (check-eq 33 (mle-cb-word 2) 1)

      ;; 4. UnloadComponent halts CEVA cleanly and restores HLE defaults
      (dsp-hw-unload-component)
      (check-eq 23 (dsp-hw-active-p) 0)
      (check-eq 34 (mle-send-ipc h-dsp #x00040040 1) +ok+)
      (check-eq 35 (mle-cb-word 2) 1)
      (check-eq 36 (mle-send-ipc h-dsp #x00080000) +ok+)
      (check-eq 37 (mle-cb-word 2) 0))

    ;; 5. Malformed / overflowing DSP1 segment headers are bounded safely
    ;; 5a. Truncated size (#x120) with nseg=2 -> bounded to 0 segments, stays unloaded
    (let ((bad #x08002000))
      (declare (type u32 bad))
      (dotimes (k #x80) (wr32 (+ bad (* 4 k)) 0))
      (wr32 (+ bad #x100) +dsp1-magic+)
      (wr32 (+ bad #x104) #x120)
      (wr8  (+ bad #x10E) 2)
      (check-eq 38 (dsp-hw-load-component bad #x120 #xFFFF #xFFFF) 1)
      (check-eq 39 (dsp-hw-active-p) 0))

    ;; 5b. Overflowing off+bytes (u32 wraparound) and bytes > size-off are skipped safely
    (let ((ovf #x08003000))
      (declare (type u32 ovf))
      (dotimes (k #x80) (wr32 (+ ovf (* 4 k)) 0))
      (wr16 (+ +mle-dsp-dram+ 80) #xCAFE)
      (wr32 (+ ovf #x100) +dsp1-magic+)
      (wr32 (+ ovf #x104) #x180)
      (wr8  (+ ovf #x10E) 2)
      ;; Segment 0: off=#xFFFF0000, bytes=#x00020000 (u32 sum wraps to #x00010000 < size)
      (wr32 (+ ovf #x120) #xFFFF0000)
      (wr32 (+ ovf #x124) 40)
      (wr32 (+ ovf #x128) #x00020000)
      (wr8  (+ ovf #x12F) 2)
      ;; Segment 1: off=#x100, bytes=#xFFFFFF80 (off <= size, bytes > size - off)
      (wr32 (+ ovf #x150) #x100)
      (wr32 (+ ovf #x154) 40)
      (wr32 (+ ovf #x158) #xFFFFFF80)
      (wr8  (+ ovf #x15F) 2)
      (check-eq 40 (dsp-hw-load-component ovf #x180 #xFFFF #xFFFF) 1)
      (check-eq 41 (rd16 (+ +mle-dsp-dram+ 80)) #xCAFE)
      (dsp-hw-unload-component)
      (check-eq 42 (dsp-hw-active-p) 0))))

  (say 0 "ctr_mle: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-mle-tests) 0)
  (error "ctr_mle failed"))
