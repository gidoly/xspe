;;;; cpu.lisp - the ARM11's run loop: the guest's time, the SVC into the kernel, the vblank, the HLE's hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One AArch32 state (*CPU*, src/isa/a32, the model XSPE_A32_MODEL names)
;;;; runs the thread on the CPU; the kernel (sys/ctr/kernel, an HLE area)
;;;; keeps the others' registers. The guest's time is *TICKS*, the system
;;;; tick (params.lisp): one per instruction, and when no thread is ready the
;;;; kernel sets *CPU-IDLE* and the time jumps to the next event.
;;;;
;;;; (cpu-run until) runs until the tick UNTIL -> +CPU-GO+ (reached),
;;;; +CPU-STOP+ (the program exited or faulted: said). On its way:
;;;;
;;;;   * an SVC: the state raises :syscall with the pc at the instruction
;;;;     (src/isa/a32); the loop reads the immediate (A32: the word's low 8
;;;;     bits; Thumb: the halfword's), moves the pc past it (4 or 2 bytes),
;;;;     and calls (ctr-svc cpu n), the kernel's. Without the kernel the run
;;;;     stops with "no kernel" at the first SVC;
;;;;   * the kernel's next timed event (*EVENT-AT*: a timer, a sleep's end, a
;;;;     timed wait, a service's sampling): (hle-tick) when the time reaches it.
;;;;
;;;; The vblank, once a frame (+FRAME-TICKS+), is the machine's
;;;; (machine-run, main.lisp): (hle-vblank), then the GPU's (ctr-gpu-vblank).

(in-package :sys.ctr)

(defconstant +cpu-go+ 0)
(defconstant +cpu-stop+ 2)
(defconstant +cpu-idle+ 3)

(declaim (type arm *cpu*) (type u64 *cpu-insns* *ticks* *exit-code* *event-at* *next-vblank* *svc-count*)
         (type u8 *cpu-stopped* *cpu-faulted* *cpu-idle*) (type u32 *vblanks*))
(defparameter *cpu* (make-arm))
(defparameter *cpu-insns* 0)
(defparameter *ticks* 0)
(defparameter *cpu-stopped* 0)       ; 1 once the program exited or faulted
(defparameter *cpu-faulted* 0)
(defparameter *cpu-idle* 0)          ; 1 while no thread is ready (the kernel's)
(defparameter *exit-code* 0)
(defparameter *event-at* #xFFFFFFFFFFFFFFFF)  ; the tick of the kernel's next timed event
(defparameter *next-vblank* +frame-ticks+)
(defparameter *vblanks* 0)
(defparameter *svc-count* 0)

(defmacro gr (n) "register N of the CPU" `(aref (arm-r *cpu*) ,n))

;;; ---- the HLE's hooks (sys/ctr/kernel defines them again in hle mode) ------------------------------

(declaim (notinline ctr-svc hle-tick hle-boot hle-vblank hle-say-summary cpu-code-changed))
(defun cpu-code-changed ()
  "the kernel changed which code is at an address between the CPU's runs (a CRO shown or taken away): a build
   that keeps translated code drops it (main.lisp defines this again in a build with the recompiler)"
  nil)
(defun ctr-svc (cpu n)
  "the thread on CPU ran SVC N (its pc past it): the kernel's; without it the run stops"
  (declare (type arm cpu) (type u32 n) (ignorable cpu))
  (say 0 "ctr: SVC " (hex n 2) " at " (hex (arm-pc cpu) 8) ", and there is no kernel (XSPE_MODE=lle)")
  (setq *cpu-stopped* 1)
  nil)
(defun hle-tick ()
  "the time reached *EVENT-AT*: the kernel's timed events, which set it again"
  (setq *event-at* #xFFFFFFFFFFFFFFFF)
  nil)
(defun hle-boot ()
  "the program is loaded and the CPU at its entry: the kernel makes the process and its main thread"
  nil)
(defun hle-vblank ()
  "a vblank: the services' (GSP's interrupts, HID's sampling)"
  nil)
(defun hle-say-summary ()
  "at a run's end: the kernel's threads and the services' counts"
  nil)

(declaim (type u8 *lle-active*))
(defparameter *lle-active* 0)
(declaim (notinline ctr-lle-boot ctr-lle-load-nand ctr-lle-load-sd ctr-lle-load-otp ctr-lle-run ctr-lle-peek ctr-lle-summary))
(defun ctr-lle-boot (img n b9 b9n b11 b11n)
  (declare (type u32 img n b9 b9n b11 b11n) (ignore img n b9 b9n b11 b11n))
  0)
(defun ctr-lle-load-nand (path len)
  (declare (type u32 path len) (ignore path len))
  0)
(defun ctr-lle-load-sd (path len)
  (declare (type u32 path len) (ignore path len))
  0)
(defun ctr-lle-load-otp (path len)
  (declare (type u32 path len) (ignore path len))
  0)
(defun ctr-lle-run (until)
  (declare (type u64 until) (ignore until))
  0)
(defun ctr-lle-peek (address)
  (declare (type u32 address) (ignore address))
  0)
(defun ctr-lle-summary (real-us)
  (declare (type u64 real-us) (ignore real-us))
  nil)

;; TPIDRURO (CP15 c13, c0, 3) [ARMARM B4.1.150]: the kernel points it at the thread's TLS slot
(defun cpu-set-tpidruro (cpu v)
  (declare (type arm cpu) (type u32 v))
  (setf (arm-tpidruro cpu) v)
  nil)

;; SCTLR.U (CP15 control, bit 22) [ARMARM B4.1.130]: the 3DS's kernel boots the ARM11 with it 1, so
;; LDR, STR, LDRH and STRH take unaligned addresses (the SDK's code relies on it) [SCARLETNX]
;; (unverified); a model without :cp15 (a9) has no such bit, and always takes them
(defmacro cpu-set-unaligned (cpu)
  (if (a32-has :cp15)
      `(setf (aref (arm-cp15 ,cpu) +cp15-control+) (logior (aref (arm-cp15 ,cpu) +cp15-control+) #x00400000))
      nil))

;;; ---- what went wrong ---------------------------------------------------------------------------------

(declaim (type (simple-array u32 (16)) *cpu-trail*))
(defparameter *cpu-trail* (make-array 16 :element-type 'u32 :initial-element 0))

(defun say-trail ()
  "the last 16 addresses run, oldest first"
  (host-write-string "cpu: trail")
  (dotimes (i 16)
    (host-write-string " ") (host-write-hex (aref *cpu-trail* (wrap 4 (+ *cpu-insns* i))) 8))
  (host-newline))

(defun say-regs ()
  (host-write-string "cpu:")
  (dotimes (i 16) (host-write-string " r") (host-write-udec i) (host-write-string "=") (host-write-hex (gr i) 8))
  (host-write-string " cpsr=") (host-write-hex (arm-cpsr *cpu*) 8)
  (host-newline))

(defun say-stop ()
  "the CPU raised an exception the machine does not take: what, where, the instruction"
  (let* ((c *cpu*) (pc (arm-pc c)) (thumb (logbitp 5 (arm-cpsr c))))
    (host-write-string "cpu: exception ")
    (host-write-string (case (arm-exc c) (1 "undefined instruction") (2 "unpredictable") (4 "bkpt")
                         (5 "alignment") (t "?")))
    (host-write-string (if thumb " at (thumb) " " at (arm) "))
    (host-write-hex pc 8)
    (say 0 ": " (hex (if thumb (logior (ash (rd16 pc) 16) (rd16 (+ pc 2))) (rd32 pc)) 8)
         " after " (udec *cpu-insns*) " instructions")
    (say-regs)
    (say-trail)))

(defun cpu-stop (code)
  "the program ends with CODE"
  (declare (type u64 code))
  (setq *cpu-stopped* 1 *exit-code* code)
  nil)

;;; ---- running ---------------------------------------------------------------------------------------

;; at most MAX (> 0) instructions at the pc -> how many ran (the recompiler, when built, redefines it)
(declaim (notinline cpu-steps))
(defun cpu-steps (c max)
  (declare (type arm c) (type u64 max) (ignore max))
  (arm-step c)
  1)

(defun svc-take (c)
  "the SVC the state stopped at: its number read, the pc past it, the kernel called"
  (declare (type arm c))
  (let* ((pc (arm-pc c)) (thumb (logbitp 5 (arm-cpsr c)))
         (n (if thumb (logand (rd16 pc) #xFF) (logand (rd32 pc) #xFF))))
    (setf (arm-pc c) (wrap 32 (+ pc (if thumb 2 4))) (arm-exc c) 0)
    (setq *svc-count* (+ *svc-count* 1))
    (ctr-svc c n))
  nil)

(defun cpu-run (until)
  "run until the tick UNTIL -> +CPU-GO+ or +CPU-STOP+"
  (declare (type u64 until))
  (let ((c *cpu*) (r +cpu-go+))
    (declare (type u32 r))
    (loop while (and (< *ticks* until) (= r +cpu-go+))
          do (cond ((>= *ticks* *event-at*) (hle-tick))
                   ((= *cpu-idle* 1)
                    ;; no thread is ready: the time goes to the next event
                    (setq *ticks* (min until *event-at*)))
                   (t
                    (let ((pc (arm-pc c)))
                      (setf (aref *cpu-trail* (wrap 4 *cpu-insns*)) pc)
                      (let ((m (cpu-steps c (min (- until *ticks*) (max 1 (- *event-at* *ticks*))))))
                        (setq *cpu-insns* (+ *cpu-insns* m) *ticks* (+ *ticks* m)))
                      (cond ((= (arm-exc c) 0) nil)
                            ((= (arm-exc c) 3) (svc-take c))
                            (t (say-stop) (setq *cpu-faulted* 1) (cpu-stop 1))))))
             (when (= *cpu-stopped* 1) (setq r +cpu-stop+)))
    r))

;;; ---- the start ---------------------------------------------------------------------------------------

(defun ctr-start (entry sp)
  "the CPU at ENTRY in user mode (ARM), its stack at SP; the kernel makes the main thread"
  (declare (type u32 entry sp))
  (let ((c *cpu*))
    (dotimes (i 16) (setf (gr i) 0))
    (setf (gr 13) sp (arm-pc c) entry (arm-cpsr c) #x10 (arm-exc c) 0 (arm-fpscr c) #x03C00000)
    (arm-clear-exclusive c)
    (cpu-set-unaligned c)
    (setq *cpu-insns* 0 *ticks* 0 *cpu-stopped* 0 *cpu-faulted* 0 *cpu-idle* 0 *exit-code* 0
          *event-at* #xFFFFFFFFFFFFFFFF *next-vblank* +frame-ticks+ *vblanks* 0 *svc-count* 0)
    (cpu-set-tpidruro c +tls-base+)
    (hle-boot))
  nil)
