;;;; cpu.lisp - the Pentium III's run loop: the guest's time, the kernel's traps, the HLE's hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each guest thread has its own IA-32 state (*CPUS*, src/isa/i386, the
;;;; model XSPE_I386_MODELS with XSPE_I386_FEATURES); the one in *CUR* runs.
;;;; The kernel (sys/xbox/kernel, a service area) picks *CUR*. The guest's
;;;; time is *TICKS*, one per instruction (params.lisp); when no thread is
;;;; ready the kernel sets *CPU-IDLE* and the time jumps to the next event.
;;;;
;;;; A kernel export that is a function is a trap: the loader writes its
;;;; address, +TRAP-BASE+ + 4 * ordinal, into the program's thunk table
;;;; (xbe.lisp, XBOX-EXPORT). The page holds no code. When EIP comes to it,
;;;; the loop calls (xbox-kcall cpu n) with N the trap's number (an ordinal
;;;; below 512; the kernel's own return points from 512 on: a thread's end,
;;;; a DPC's), with the guest's stack as the call left it (the return
;;;; address at ESP). The kernel answers, sets EAX and returns to the
;;;; caller. Without the kernel (XSPE_MODE=lle) the run stops at the first
;;;; trap, with its ordinal.
;;;;
;;;; (cpu-run until) runs until the tick UNTIL -> +CPU-GO+ (reached) or
;;;; +CPU-STOP+ (the program ended or the CPU stopped: said). A stop of the
;;;; IA-32 step is said with its name: a fault (#UD of a form the model has
;;;; not, a #DE ...), bytes no form decodes, a form whose Operation is not
;;;; read (the x87's arithmetic and MMX until src/isa/i386 has them: the
;;;; step's refusal, by the form's name).

(in-package :sys.xbox)

(defconstant +cpu-go+ 0)
(defconstant +cpu-stop+ 2)
(defconstant +max-threads+ 64)
(defconstant +trap-ordinals+ 512)     ; traps below are the kernel's exports, by ordinal

(declaim (type (simple-array i386 (64)) *cpus*)
         (type u32 *cur* *vblanks*)
         (type u64 *cpu-insns* *ticks* *exit-code* *event-at* *next-vblank* *kcalls* *frame-ticks*)
         (type u8 *cpu-stopped* *cpu-faulted* *cpu-idle*))
(defparameter *cpus* (let ((v (make-array 64))) (dotimes (i 64 v) (setf (aref v i) (make-i386)))))
(defparameter *cur* 0)                ; the thread on the CPU
(defparameter *cpu-insns* 0)
(defparameter *ticks* 0)
(defparameter *cpu-stopped* 0)        ; 1 once the program ended or the CPU stopped
(defparameter *cpu-faulted* 0)
(defparameter *cpu-idle* 0)           ; 1 while no thread is ready (the kernel's)
(defparameter *exit-code* 0)
(defparameter *event-at* #xFFFFFFFFFFFFFFFF)   ; the tick of the kernel's next timed event
(defparameter *frame-ticks* +frame-ticks+)     ; the display's frame (AvSetDisplayMode may change it)
(defparameter *next-vblank* +frame-ticks+)
(defparameter *vblanks* 0)
(defparameter *kcalls* 0)

(defmacro cpu () "the state of the thread on the CPU" `(aref *cpus* *cur*))
(defmacro gr (c n) "register N (EAX ECX EDX EBX ESP EBP ESI EDI) of state C" `(aref (i386-gprs ,c) ,n))

;;; ---- the HLE's hooks (sys/xbox/kernel defines them again) ------------------------------------------

(declaim (notinline xbox-export xbox-kcall hle-tick hle-boot hle-vblank hle-say-summary))
(defun xbox-export (ordinal)
  "what the loader writes into a thunk slot of the kernel's export ORDINAL: here its trap"
  (declare (type u32 ordinal))
  (+ +trap-base+ (* 4 (logand ordinal (- +trap-ordinals+ 1)))))
(defun xbox-kcall (c n)
  "the thread on C came to trap N: the kernel's; without it the run stops"
  (declare (type i386 c) (type u32 n) (ignorable c))
  (say 0 "xbox: the program calls the kernel's export " (udec n) ", and there is no kernel (XSPE_MODE=lle)")
  (setq *cpu-stopped* 1)
  nil)
(defun hle-tick ()
  "the time reached *EVENT-AT*: the kernel's timed events, which set it again"
  (setq *event-at* #xFFFFFFFFFFFFFFFF)
  nil)
(defun hle-boot ()
  "the program is loaded: the kernel makes its main thread. Here: the CPU at the entry, a stack below
   the kernel's part of RAM"
  (let ((c (cpu)))
    (setf (gr c 4) (- +kernel-phys+ 16) (i386-eip c) *xbe-entry*))
  nil)
(defun hle-vblank () "a vblank: the kernel's" nil)
(defun hle-say-summary () "at a run's end: the kernel's counts" nil)

;;; ---- what went wrong ---------------------------------------------------------------------------------

(declaim (type (simple-array u32 (16)) *cpu-trail*))
(defparameter *cpu-trail* (make-array 16 :element-type 'u32 :initial-element 0))

(defun say-trail ()
  "the last 16 addresses run, oldest first"
  (host-write-string "cpu: trail")
  (dotimes (i 16)
    (host-write-string " ") (host-write-hex (aref *cpu-trail* (wrap 4 (+ *cpu-insns* i))) 8))
  (host-newline))

(defun say-regs (c)
  (declare (type i386 c))
  (say 0 "cpu: thread " (udec *cur*) " eax=" (hex (gr c 0) 8) " ecx=" (hex (gr c 1) 8) " edx=" (hex (gr c 2) 8)
       " ebx=" (hex (gr c 3) 8) " esp=" (hex (gr c 4) 8) " ebp=" (hex (gr c 5) 8) " esi=" (hex (gr c 6) 8)
       " edi=" (hex (gr c 7) 8) " eflags=" (hex (i386-eflags c) 8) " fs=" (hex (i386-fsbase c) 8)))

(defun say-stop (c st)
  "the IA-32 step stopped with ST: what, where, the bytes"
  (declare (type i386 c) (type u32 st))
  (let ((pc (i386-eip c)))
    (host-write-string "cpu: ")
    (cond ((= st +i386-fault+)
           (say 0 "fault " (udec (i386-fault c)) " (the vector + 1 of the SDM's Table 6-1) at " (hex pc 8)))
          ((= st +i386-undecoded+) (say 0 "no form decodes the bytes at " (hex pc 8)))
          ((= st +i386-unread+)
           (host-write-string "refused: the form ") (i386-say-form *i386-last-form*)
           (say 0 " at " (hex pc 8) " is not described yet (its Operation is not read)"))
          ((= st +i386-hireg+) (say 0 "AH..BH and the same register in one instruction at " (hex pc 8)))
          (t (say 0 "stop " (udec st) " at " (hex pc 8))))
    (say 0 "cpu: bytes " (hex (bswap 32 (rd32 pc)) 8) " " (hex (bswap 32 (rd32 (+ pc 4))) 8) " "
         (hex (bswap 32 (rd32 (+ pc 8))) 8) " (in memory order)"
         " after " (udec *cpu-insns*) " instructions, " (udec *kcalls*) " kernel calls")
    (say-regs c)
    (say-trail)))

(defun cpu-stop (code)
  "the program ends with CODE"
  (declare (type u64 code))
  (setq *cpu-stopped* 1 *exit-code* code)
  nil)

;; the NV2A's clock (bus.lisp): the guest's time in nanoseconds (uses snapshotted ticks on the worker thread)
(defun xbox-clock-ticks () *ticks*)
(defun isa.nv2a:nv2a-clock-ns ()
  (let ((tk (if (xbox-nv2a-side-p) *xbox-nv2a-clock-ticks* *ticks*)))
    (declare (type u64 tk))
    (+ (* (floor tk +cpu-hz+) 1000000000) (floor (* (mod tk +cpu-hz+) 1000000000) +cpu-hz+))))

;; an access that no device has (bus.lisp), said with the instruction's address
(defun bus-none (a write)
  (declare (type u32 a) (type u8 write))
  (setq *bus-none* (+ *bus-none* 1))
  (when (or (= *bus-none* 1) (>= *fmt-verbose* 2))
    (if (= write 1) (say-on 1 "bus: a write") (say-on 1 "bus: a read"))
    (say 1 " at " (hex a 8) " reaches no RAM and no device; the instruction at " (hex (i386-eip (cpu)) 8)
         ", thread " (udec *cur*)))
  nil)

;;; ---- running ---------------------------------------------------------------------------------------

(defmacro trap-p (pc) `(and (>= ,pc +trap-base+) (< ,pc (+ +trap-base+ (* 4 +trap-count+)))))

(defun cpu-run (until)
  "run until the tick UNTIL -> +CPU-GO+ or +CPU-STOP+"
  (declare (type u64 until))
  (let ((r +cpu-go+))
    (declare (type u32 r))
    (loop while (and (< *ticks* until) (= r +cpu-go+))
          do (cond ((>= *ticks* *event-at*) (hle-tick))
                   ((= *cpu-idle* 1)
                    ;; drain pending NV2A work/IRQs before advancing time so a GPU IRQ wakes sleeping threads immediately
                    (xbox-nv2a-sync)
                    (when (= *cpu-idle* 1)
                      ;; no thread is ready: the time goes to the next event
                      (setq *ticks* (min until *event-at*))))
                   (t
                    (let* ((c (cpu)) (pc (i386-eip c)))
                      (declare (type u32 pc))
                      (if (trap-p pc)
                          (progn (setq *kcalls* (+ *kcalls* 1))
                                 (xbox-kcall c (floor (- pc +trap-base+) 4)))
                          (let ((st (i386-step c)))
                            (declare (type u32 st))
                            (setf (aref *cpu-trail* (wrap 4 *cpu-insns*)) pc)
                            (if (= st +i386-ok+)
                                (setq *cpu-insns* (+ *cpu-insns* 1) *ticks* (+ *ticks* 1))
                                (progn (say-stop c st) (setq *cpu-faulted* 1) (cpu-stop 1))))))))
             (when (= *cpu-stopped* 1) (setq r +cpu-stop+)))
    r))

;;; ---- the start ---------------------------------------------------------------------------------------

(defun xbox-start ()
  "the machine's state at the program's start; the kernel makes the main thread (HLE-BOOT)"
  (setq *cur* 0 *cpu-insns* 0 *ticks* 0 *cpu-stopped* 0 *cpu-faulted* 0 *cpu-idle* 0 *exit-code* 0
        *event-at* #xFFFFFFFFFFFFFFFF *frame-ticks* +frame-ticks+ *next-vblank* +frame-ticks+ *vblanks* 0
        *kcalls* 0)
  (i386-cache-flush)
  (gpu-reset)
  (ports-reset)
  (hle-boot)
  nil)
