;;;; cpu.lisp - an x86-64 guest's CPU: the interpreter's state, the run loop, HLE thunks, calls into guest code.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One x86 state (*CPU*) runs the guest, interpreted (src/isa/x86/guest.lisp).
;;;; (cpu-run n) runs at most N instructions -> a stop code: +CPU-GO+ (N
;;;; done), +CPU-RETURNED+ (a guest call returned: GUEST-CALL), +CPU-STOP+
;;;; (the program exited, or a fault the operating system does not take, said once: CPU-FAULT).
;;;;
;;;; The thunks: +THUNK-SIZE+ bytes from +THUNK-BASE+ (params.lisp), 16
;;;; bytes each, where no code is fetched. A call that lands on one runs
;;;; THUNK-CALL (the machine's HLE defines it again: an HLE function, or an
;;;; import nothing provides), then returns as RET would, RIP from the
;;;; stack, unless the call set RIP itself (*CPU-RIP-SET* 1: it switched
;;;; threads, or tail-called guest code). The last thunk is the return
;;;; thunk: a guest function called by GUEST-CALL returns there; the one
;;;; before it the exit thunk, which the machine's THUNK-CALL ends the
;;;; program at.
;;;;
;;;; (guest-call addr a0 a1 a2 a3) calls the guest function at ADDR with
;;;; four integer arguments in the machine's ABI (*X64-ABI*, a build-time
;;;; constant: the places are src/core/hook.lisp's HOOK-LAYOUT), and runs
;;;; until it returns -> RAX. :win64 leaves the 32-byte home space above
;;;; the return address [MSX64ABI]; :sysv-x86-64 none [X8664ABI]. The
;;;; registers are the ABI's (src/core/abi.lisp).

(in-package :sys.x64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun x64-reg-of-place (place)
    "the register number (RAX 0 ... R15 15) of an integer argument's PLACE in *X64-ABI*, as abi.lisp gives it"
    (unless (eq (first place) :gpr) (error "x64: the place ~S is not an integer register" place))
    (abi-reg-number *x64-abi* (nth (second place) (abi-args *x64-abi* :int))))

  (defun x64-arg-reg (i)
    "the register of the I-th integer argument (from 0) in *X64-ABI*"
    (x64-reg-of-place (nth i (hook-layout *x64-abi* (loop for k from 0 to i collect (list (gensym) :u64)))))))

(defconstant +x64-home+ (if (eq *x64-abi* :win64) 32 0) "the bytes the caller leaves above the return address")

(defconstant +cpu-go+ 0)
(defconstant +cpu-returned+ 1)
(defconstant +cpu-stop+ 2)
(defconstant +return-thunk+ (+ +thunk-base+ +thunk-size+ -16))
(defconstant +exit-thunk+ (+ +thunk-base+ +thunk-size+ -32) "the program's entry returns here: it exited")

(declaim (type isa.x86:x86 *cpu*) (type u64 *cpu-insns* *exit-code*) (type u8 *cpu-stopped* *cpu-rip-set*)
         (type u32 *cpu-nested*))
(defparameter *cpu* (isa.x86:make-x86))
(defparameter *cpu-insns* 0)
(defparameter *cpu-stopped* 0)       ; 1 once the program exited or faulted
(defparameter *exit-code* 0)
(defparameter *cpu-nested* 0)        ; guest calls running
(defparameter *cpu-rip-set* 0)       ; 1: the thunk's call set RIP itself

(defmacro gpr (n) `(aref (isa.x86:x86-gprs *cpu*) ,n))
(defmacro xmm (n) `(aref (isa.x86:x86-xmm *cpu*) ,n))

(defun cpu-push (v)
  (declare (type u64 v))
  (setf (gpr 4) (wrap 64 (- (gpr 4) 8)))
  (mem-write 64 (gpr 4) v :le))

(defun cpu-pop ()
  (let ((v (mem-read 64 (gpr 4) :le)))
    (setf (gpr 4) (wrap 64 (+ (gpr 4) 8)))
    v))

(defun cpu-clear ()
  "every register 0, the flags and MXCSR as at reset, no fault, no instruction run"
  (let ((c *cpu*))
    (dotimes (i 16) (setf (aref (isa.x86:x86-gprs c) i) 0))
    (dotimes (i 16) (setf (aref (isa.x86:x86-xmm c) i) 0 (aref (isa.x86:x86-ymmh c) i) 0))
    (setf (isa.x86:x86-rflags c) 2 (isa.x86:x86-mxcsr c) #x1F80 (isa.x86:x86-fault c) 0
          (isa.x86:x86-fsbase c) 0 (isa.x86:x86-gsbase c) 0)
    (setq *cpu-insns* 0 *cpu-stopped* 0 *cpu-rip-set* 0 *cpu-nested* 0)
    (isa.x86:x86-cache-flush)))

(declaim (type (simple-array u64 (16)) *cpu-trail*) (type u32 *cpu-trail-n*))
(defparameter *cpu-trail* (make-array 16 :element-type 'u64 :initial-element 0))  ; the last addresses run
(defparameter *cpu-trail-n* 0)  ; the next entry: advanced at each step, so that the trail is in order inside a run too

(defun say-trail ()
  "the last 16 addresses run, oldest first"
  (host-write-string "cpu: trail")
  (dotimes (i 16)
    (host-write-string " ") (host-write-hex (aref *cpu-trail* (wrap 4 (+ *cpu-trail-n* i))) 1))
  (host-newline))

(defun say-stop (code)
  (declare (type u32 code))
  (let ((c *cpu*))
    (say 0 "cpu: stop " (udec code) " at " (hex (isa.x86:x86-rip c) 8) " form " (dec isa.x86:*x86-last-form*)
         " fault " (udec (isa.x86:x86-fault c)) " after " (udec *cpu-insns*) " instructions")
    (host-write-string "cpu: form ") (isa.x86:x86-say-form isa.x86:*x86-last-form*) (host-newline)
    (say 0 "cpu: rax " (hex (gpr 0) 16) " rcx " (hex (gpr 1) 16) " rdx " (hex (gpr 2) 16) " rbx " (hex (gpr 3) 16))
    (say 0 "cpu: rsp " (hex (gpr 4) 16) " rbp " (hex (gpr 5) 16) " rsi " (hex (gpr 6) 16) " rdi " (hex (gpr 7) 16))
    (say-trail)))

;; the machine's operating system defines it again: a fault of the instruction at RIP (X86-FAULT, its kind)
;; given to the program (a Windows exception, a signal) -> 1, RIP and RSP set by it; without one, 0 and the
;; run stops at the fault
(declaim (notinline cpu-fault))
(defun cpu-fault () 0)

;; the machine's HLE defines it again; without one, a thunk is an import nothing provides: said, RAX 0
(declaim (notinline thunk-call))
(defun thunk-call (pc)
  "the guest called the thunk at PC (not the return thunk): run what is bound there"
  (declare (type u64 pc))
  (say 1 "cpu: a call of thunk " (hex pc 8) " with no HLE")
  (setf (gpr 0) 0)
  nil)

(defun thunk-enter (pc)
  (declare (type u64 pc))
  (thunk-call pc)
  (cond ((= *cpu-rip-set* 1) (setq *cpu-rip-set* 0))
        ((= *cpu-stopped* 1) nil)
        (t (setf (isa.x86:x86-rip *cpu*) (cpu-pop)))))

(defun cpu-run (n)
  "run at most N instructions -> +CPU-GO+, +CPU-RETURNED+ or +CPU-STOP+"
  (declare (type u64 n))
  (let ((c *cpu*) (k 0) (r +cpu-go+))
    (declare (type u64 k) (type u32 r))
    (loop while (and (< k n) (= r +cpu-go+))
          do (let ((pc (isa.x86:x86-rip c)))
               (if (and (>= pc +thunk-base+) (< pc (+ +thunk-base+ +thunk-size+)))
                   (if (= pc +return-thunk+)
                       (setq r +cpu-returned+)
                       (progn (thunk-enter pc)
                              (when (= *cpu-stopped* 1) (setq r +cpu-stop+))))
                   (let ((s (isa.x86:x86-step c)))
                     (setf (aref *cpu-trail* (wrap 4 *cpu-trail-n*)) pc
                           *cpu-trail-n* (wrap 32 (+ *cpu-trail-n* 1)))
                     (setq k (+ k 1))
                     (unless (or (= s isa.x86:+x86-ok+) (and (= s isa.x86:+x86-fault+) (= (cpu-fault) 1)))
                       (say-stop s)
                       (when (= *exit-code* 0)
                         (setq *exit-code* (if (/= (isa.x86:x86-fault c) 0) (isa.x86:x86-fault c) 1)))
                       (setq *cpu-stopped* 1 r +cpu-stop+))))))
    (setq *cpu-insns* (+ *cpu-insns* k))
    r))

(defmacro set-call-args (&rest values)
  `(setf ,@(loop for v in values for i from 0 append `((gpr ,(x64-arg-reg i)) ,v))))

;; notinline: a test with no guest code to run defines it again (tests/sys/ps5/agc.lisp)
(declaim (notinline guest-call))
(defun guest-call (addr a0 a1 a2 a3)
  "call the guest function at ADDR with A0-A3, the first four integer arguments of the machine's ABI, and run
   until it returns -> RAX; the registers RIP and RSP as they were"
  (declare (type u64 addr a0 a1 a2 a3))
  (let* ((c *cpu*) (saved-rip (isa.x86:x86-rip c)) (saved-rsp (gpr 4)) (r +cpu-go+))
    (declare (type u32 r))
    (setq *cpu-nested* (+ *cpu-nested* 1))
    (set-call-args a0 a1 a2 a3)
    ;; RSP + 8 a multiple of 16 at the entry, the home space above the return address
    (setf (gpr 4) (wrap 64 (- (logand (gpr 4) (lognot 15)) +x64-home+)))
    (cpu-push +return-thunk+)
    (setf (isa.x86:x86-rip c) addr)
    (loop while (= r +cpu-go+) do (setq r (cpu-run 1000000)))
    (when (= r +cpu-returned+)
      (setf (isa.x86:x86-rip c) saved-rip (gpr 4) saved-rsp))
    (setq *cpu-nested* (- *cpu-nested* 1))
    (gpr 0)))
