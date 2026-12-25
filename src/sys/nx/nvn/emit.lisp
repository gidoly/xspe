;;;; emit.lisp - Maxwell pushbuffer word emission and control stream recording for NVNcommandBuffer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Each NVN recording call writes Maxwell pushbuffer command headers and data
;;;; words (src/dev/gpu/nvgpu/host.lisp) into the command buffer's current command
;;;; memory segment in GPU address space (via mx-write32). The control memory
;;;; holds a compact stream of 16-byte segment/call records ended by an 8-byte
;;;; terminator:
;;;;
;;;;   tag 1 (segment): [1, nwords, gpu_va_lo, gpu_va_hi]
;;;;   tag 2 (call):    [2, 0, target_handle_lo, target_handle_hi]
;;;;   tag 0 (end):     [0, 0]
;;;;
;;;; nvnQueueSubmitCommands walks the control stream and submits each segment
;;;; as a GPFIFO entry to dev.gpu.nvgpu's puller (maxwell-submit-begin/entry).

(in-package :sys.nx.nvn)

(defconstant +nvn-ctl-end+ 0)
(defconstant +nvn-ctl-seg+ 1)
(defconstant +nvn-ctl-call+ 2)
(defconstant +nvn-ctl-jump+ 3)
(defconstant +nvn-ctl-ind+ 4)
(defconstant +nvn-ctl-last+ #x80000000)
(defconstant +nvn-ctl-empty-end-cpu+ (+ +nvn-scratch-cpu+ #xFF840)) ; 8-byte terminator for empty 0-byte recordings

(defconstant +nvn-ind-arrays+ 0)
(defconstant +nvn-ind-elements+ 1)
(defconstant +nvn-ind-multi-arrays+ 2)
(defconstant +nvn-ind-multi-elements+ 3)
(defconstant +nvn-ind-compute+ 4)
(defconstant +nvn-ind-tfb+ 5)
(defconstant +nvn-ind-tfb-ctl+ 6)
(defconstant +nvn-ind-bind-handles+ 7)
(defconstant +nvn-ind-bind-ssbo+ 8)
(defconstant +nvn-ind-bind-ubo+ 9)
(defconstant +nvn-ind-mesh+ 10)
(defconstant +nvn-ind-c0-rec+ 11)

(defconstant +nvn-mem-event-cmd+ 0)
(defconstant +nvn-mem-event-ctl+ 1)
(defconstant +nvn-cmd-ask-min+ #x200)
(defconstant +nvn-ctl-ask-min+ #x100)

(defun nvn-cb-free (cb event)
  "free bytes remaining in CB's command (EVENT 0) or control (EVENT 1) memory"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) event))
  (let ((cur (nr64 (+ cb (if (= event +nvn-mem-event-cmd+) +cb-cmd-gpu-cur+ +cb-ctl-cur+))))
        (end (nr64 (+ cb (if (= event +nvn-mem-event-cmd+) +cb-cmd-gpu-end+ +cb-ctl-end+)))))
    (declare (type (unsigned-byte 64) cur end))
    (if (>= end cur) (- end cur) 0)))

(defun nvn-cb-ensure (cb event need)
  "ensure at least NEED bytes free in CB's command (EVENT 0) or control (EVENT 1) memory, invoking the
   guest memory callback when enabled -> 1 when NEED bytes are available, 0 when still short"
  (declare (type (unsigned-byte 64) cb need) (type (unsigned-byte 32) event))
  (let ((free (nvn-cb-free cb event)))
    (declare (type (unsigned-byte 64) free))
    (when (>= free need) (return-from nvn-cb-ensure 1))
    (strongly (machine)
      (let ((fn (nr64 (+ cb +cb-callback+)))
            (on (nr32 (+ cb +cb-callback-on+)))
            (active-bit (+ event 2))
            (ask (max need (if (= event +nvn-mem-event-cmd+) +nvn-cmd-ask-min+ +nvn-ctl-ask-min+))))
        (declare (type (unsigned-byte 64) fn ask) (type (unsigned-byte 32) on active-bit))
        ;; Bits 2..3 of +cb-callback-on+ guard per-command-buffer callback re-entrancy so concurrent
        ;; host threads on distinct command buffers never block each other's memory callbacks.
        (when (and (/= fn 0) (logbitp event on) (not (logbitp active-bit on)))
          (let ((data (nr64 (+ cb +cb-callback-data+)))
                (prev free)
                (active-mask (ash 1 active-bit))
                (prev-depth os.horizon.nn::*hook-depth*)
                (prev-kcpu os.horizon.nn::*hook-on-kcpu*))
            (declare (type (unsigned-byte 64) data prev)
                     (type (unsigned-byte 32) active-mask prev-depth prev-kcpu))
            (nw32 (+ cb +cb-callback-on+) (logior on active-mask))
            (when (= prev-depth 0)
              (setq os.horizon.nn::*hook-depth* 1
                    os.horizon.nn::*hook-on-kcpu* 1))
            (let ((ok (hook-call-guest fn cb event ask data)))
              (declare (type (unsigned-byte 32) ok))
              (when (= ok 1)
                (setq free (nvn-cb-free cb event))
                (when (and (< free need) (> free prev)
                           (= (hook-call-guest fn cb event ask data) 1))
                  (setq free (nvn-cb-free cb event)))))
            (when (= prev-depth 0)
              (setq os.horizon.nn::*hook-depth* prev-depth
                    os.horizon.nn::*hook-on-kcpu* prev-kcpu))
            (nw32 (+ cb +cb-callback-on+) (logand (nr32 (+ cb +cb-callback-on+)) (lognot active-mask))))))
      (if (>= free need) 1 0))))

(defun nvn-emit-word (cb w)
  "write one 32-bit pushbuffer word W into command buffer CB's command memory"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) w))
  (let ((cpu-cur (nr64 (+ cb +cb-cmd-cpu-cur+)))
        (gpu-cur (nr64 (+ cb +cb-cmd-gpu-cur+)))
        (gpu-end (nr64 (+ cb +cb-cmd-gpu-end+))))
    (declare (type (unsigned-byte 64) cpu-cur gpu-cur gpu-end))
    (when (and (/= cpu-cur 0) (>= gpu-end (+ gpu-cur 4)))
      (nw32 cpu-cur w)
      (nw64 (+ cb +cb-cmd-cpu-cur+) (+ cpu-cur 4))
      (nw64 (+ cb +cb-cmd-gpu-cur+) (+ gpu-cur 4))
      (nw32 (+ cb +cb-seg-words+) (+ (nr32 (+ cb +cb-seg-words+)) 1))
      (if (sched:sched-host-mode-p)
          (let ((slot (sched:sched-self)))
            (declare (type (unsigned-byte 32) slot))
            (setf (aref *nvn-weak-words* slot) (+ (aref *nvn-weak-words* slot) 1)))
          (strongly (machine)
            (setq *nvn-words-written* (+ *nvn-words-written* 1))))
      (return-from nvn-emit-word nil)))
  (strongly (machine)
    (if (= (nvn-cb-ensure cb +nvn-mem-event-cmd+ 4) 0)
        (when (nvn-refuse 1)
          (say 0 "nvn: command buffer out of command memory: need 4 bytes, "
               (udec (nvn-cb-free cb +nvn-mem-event-cmd+)) " bytes free"))
        (let ((cpu-cur (nr64 (+ cb +cb-cmd-cpu-cur+)))
              (cur (nr64 (+ cb +cb-cmd-gpu-cur+))))
          (declare (type (unsigned-byte 64) cpu-cur cur))
          (if (/= cpu-cur 0)
              (progn
                (nw32 cpu-cur w)
                (nw64 (+ cb +cb-cmd-cpu-cur+) (+ cpu-cur 4)))
              (mx-write32-raw cur w))
          (nw64 (+ cb +cb-cmd-gpu-cur+) (+ cur 4))
          (nw32 (+ cb +cb-seg-words+) (+ (nr32 (+ cb +cb-seg-words+)) 1))
          (setq *nvn-words-written* (+ *nvn-words-written* 1)))))
  nil)

(defun nvn-emit-inc (cb sub method count)
  "emit an increasing pushbuffer header on subchannel SUB for COUNT words starting at METHOD"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) sub method count))
  (nvn-cb-ensure cb +nvn-mem-event-cmd+ (* 4 (+ 1 count)))
  (nvn-emit-word cb (pb-header +pb-increasing+ sub method count)))

(defun nvn-emit-noninc (cb sub method count)
  "emit a non-increasing pushbuffer header on subchannel SUB for COUNT words to METHOD"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) sub method count))
  (nvn-cb-ensure cb +nvn-mem-event-cmd+ (* 4 (+ 1 count)))
  (nvn-emit-word cb (pb-header +pb-non-increasing+ sub method count)))

(defun nvn-emit-imm (cb sub method val)
  "emit an inline pushbuffer header on subchannel SUB writing 13-bit VAL to METHOD"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) sub method val))
  (nvn-emit-word cb (pb-header +pb-inline+ sub method val)))

(defun nvn-emit-1 (cb sub method val)
  "emit a 1-word method call on subchannel SUB (inline when VAL <= #x1FFF, else 2-word increasing)"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) sub method val))
  (if (<= val #x1FFF)
      (nvn-emit-imm cb sub method val)
      (progn
        (nvn-emit-inc cb sub method 1)
        (nvn-emit-word cb val))))

(defun nvn-emit-2 (cb sub method v0 v1)
  "emit a 2-word increasing method call on subchannel SUB"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) sub method v0 v1))
  (nvn-emit-inc cb sub method 2)
  (nvn-emit-word cb v0)
  (nvn-emit-word cb v1))

(defun nvn-emit-addr (cb sub method-hi addr)
  "emit a 40-bit GPU address (high 8 bits at METHOD-HI, low 32 bits at METHOD-HI + 1)"
  (declare (type (unsigned-byte 64) cb addr) (type (unsigned-byte 32) sub method-hi))
  (nvn-emit-2 cb sub method-hi (ldb (byte 8 32) addr) (ldb (byte 32 0) addr)))

(defun nvn-emit-puller-1 (cb method val)
  "emit a 1-word puller method call (subchannel 0)"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) method val))
  (nvn-emit-1 cb +nvn-sub-3d+ method val))

;;; ---- control stream helpers --------------------------------------------------------------------------------

(defun nvn-ctl-write (cb tag arg val64)
  "append a 16-byte control record (TAG, ARG, VAL64) to CB's control memory, keeping 16 bytes for link/end"
  (declare (type (unsigned-byte 64) cb val64) (type (unsigned-byte 32) tag arg))
  (if (= (nvn-cb-ensure cb +nvn-mem-event-ctl+ 32) 0)
      (strongly (machine)
        (when (nvn-refuse 2)
          (say 0 "nvn: command buffer out of control memory: need 32 bytes, "
               (udec (nvn-cb-free cb +nvn-mem-event-ctl+)) " bytes free")))
      (let ((cur (nr64 (+ cb +cb-ctl-cur+))))
        (declare (type (unsigned-byte 64) cur))
        (nw32 cur tag)
        (nw32 (+ cur 4) arg)
        (nw64 (+ cur 8) val64)
        (nw64 (+ cb +cb-ctl-cur+) (+ cur 16))))
  nil)

(defun nvn-ctl-flush-seg (cb)
  "if the current command memory segment has words, emit a segment record and advance segment start"
  (declare (type (unsigned-byte 64) cb))
  (let ((n (nr32 (+ cb +cb-seg-words+))))
    (declare (type (unsigned-byte 32) n))
    (when (> n 0)
      (nvn-ctl-write cb +nvn-ctl-seg+ n (nr64 (+ cb +cb-seg-gpu+)))
      (nw64 (+ cb +cb-seg-gpu+) (nr64 (+ cb +cb-cmd-gpu-cur+)))
      (nw32 (+ cb +cb-seg-words+) 0)))
  nil)

(defun nvn-ctl-write-ind (cb kind prim idx-type ind ib count-gva max-count stride)
  "flush the current segment and append a 48-byte indirect draw/dispatch record to CB's control memory"
  (declare (type (unsigned-byte 64) cb ind ib count-gva)
           (type (unsigned-byte 32) kind prim idx-type max-count stride))
  (nvn-ctl-flush-seg cb)
  (if (= (nvn-cb-ensure cb +nvn-mem-event-ctl+ 64) 0)
      (strongly (machine)
        (when (nvn-refuse 2)
          (say 0 "nvn: command buffer out of control memory: need 64 bytes, "
               (udec (nvn-cb-free cb +nvn-mem-event-ctl+)) " bytes free")))
      (let ((cur (nr64 (+ cb +cb-ctl-cur+)))
            (meta (logior (logand kind #xF)
                          (ash (logand prim #xFF) 8)
                          (ash (logand idx-type #x3) 16))))
        (declare (type (unsigned-byte 64) cur) (type (unsigned-byte 32) meta))
        (nw32 cur +nvn-ctl-ind+)
        (nw32 (+ cur 4) meta)
        (nw64 (+ cur 8) ind)
        (nw64 (+ cur 16) ib)
        (nw64 (+ cur 24) count-gva)
        (nw32 (+ cur 32) max-count)
        (nw32 (+ cur 36) stride)
        (nw64 (+ cur 40) cb)
        (nw64 (+ cb +cb-ctl-cur+) (+ cur 48))))
  nil)

(defun nvn-ctl-end (cb)
  "terminate CB's control stream without requiring guest control memory -> NVNcommandHandle.
   Uses an inline 8-byte end record when room remains; otherwise flags the last emitted record
   with +NVN-CTL-LAST+ (or returns a reserved scratch end record for empty recordings)."
  (declare (type (unsigned-byte 64) cb))
  (let ((begin (nr64 (+ cb +cb-ctl-begin+)))
        (cur (nr64 (+ cb +cb-ctl-cur+)))
        (free (nvn-cb-free cb +nvn-mem-event-ctl+)))
    (declare (type (unsigned-byte 64) begin cur free))
    (cond ((>= free 8)
           (nw32 cur +nvn-ctl-end+)
           (nw32 (+ cur 4) 0)
           (nw64 (+ cb +cb-ctl-cur+) (+ cur 8))
           begin)
          ((= cur begin)
           (nvn-scratch-ensure)
           (nw32 +nvn-ctl-empty-end-cpu+ +nvn-ctl-end+)
           (nw32 (+ +nvn-ctl-empty-end-cpu+ 4) 0)
           +nvn-ctl-empty-end-cpu+)
          (t
           (let ((p begin) (prev 0) (hit-bound t))
             (declare (type (unsigned-byte 64) p prev))
             (dotimes (step #x100000)
               (declare (ignore step))
               (when (= p 0) (setq hit-bound nil) (return))
               (let* ((raw (nr32 p))
                      (tag (logand raw #x7FFFFFFF)))
                 (declare (type (unsigned-byte 32) raw tag))
                 (cond ((or (= tag +nvn-ctl-seg+) (= tag +nvn-ctl-call+))
                        (let ((next (+ p 16)))
                          (declare (type (unsigned-byte 64) next))
                          (when (= next cur)
                            (nw32 p (logior raw +nvn-ctl-last+))
                            (return-from nvn-ctl-end begin))
                          (setq prev p p next)))
                       ((= tag +nvn-ctl-ind+)
                        (let ((next (+ p 48)))
                          (declare (type (unsigned-byte 64) next))
                          (when (= next cur)
                            (nw32 p (logior raw +nvn-ctl-last+))
                            (return-from nvn-ctl-end begin))
                          (setq prev p p next)))
                       ((= tag +nvn-ctl-jump+)
                        (let ((next (nr64 (+ p 8))))
                          (declare (type (unsigned-byte 64) next))
                          (when (or (= next 0) (= next cur))
                            (if (/= prev 0)
                                (nw32 prev (logior (nr32 prev) +nvn-ctl-last+))
                                (nw32 p (logior raw +nvn-ctl-last+)))
                            (return-from nvn-ctl-end begin))
                          (setq p next)))
                       (t
                        (setq hit-bound nil)
                        (return)))))
             (when hit-bound
               (when (nvn-refuse 2)
                 (say 0 "nvn: command buffer control stream walk exceeded bound at EndRecording")))
             (if (/= prev 0)
                 (progn
                   (nw32 prev (logior (nr32 prev) +nvn-ctl-last+))
                   begin)
                 (progn
                   (nvn-scratch-ensure)
                   (nw32 +nvn-ctl-empty-end-cpu+ +nvn-ctl-end+)
                   (nw32 (+ +nvn-ctl-empty-end-cpu+ 4) 0)
                   +nvn-ctl-empty-end-cpu+)))))))
