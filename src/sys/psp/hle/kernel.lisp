;;;; kernel.lisp - the PSP's standard streams, its exit, caches, time, the display's and the GE's first calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What a program's runtime asks of the system before it draws: its
;;;; standard streams (a write to stdout or stderr is the run's "tty: "
;;;; lines, as a console's debug output is [PSPAUTOTESTS]'s runner reads
;;;; it), its exit, the caches (the description has none: nothing to write
;;;; back), libc's time, the display's mode and frame buffer, the GE's eDRAM.

(in-package :sys.psp)

;;; ---- the standard streams ----------------------------------------------------------------

(defphle #x172D316E "sceKernelStdin" () 0)
(defphle #xA6BAB2E9 "sceKernelStdout" () 1)
(defphle #xF78BA90A "sceKernelStderr" () 2)

;; the text written to stdout or stderr, in "tty: " lines: a line goes out at its newline, the rest waits
(declaim (type (simple-array (unsigned-byte 8) (4096)) *tty-line*) (type u32 *tty-len*))
(defparameter *tty-line* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *tty-len* 0)
(defun tty-flush ()
  (let ((p (stage-alloc (+ *tty-len* 1))))
    (dotimes (i *tty-len*) (hle-write 8 (+ p i) (aref *tty-line* i)))
    (say 0 "tty: " (text p *tty-len*))
    (setq *tty-len* 0)
    nil))
(defun tty-put (c)
  (declare (type (unsigned-byte 8) c))
  (cond ((= c 10) (tty-flush))
        ((>= *tty-len* 4096) (tty-flush) (tty-put c))
        (t (setf (aref *tty-line* *tty-len*) c) (setq *tty-len* (+ *tty-len* 1))))
  nil)

(defphle #x42EC03AC "sceIoWrite" (fd data size)
  (if (or (= fd 1) (= fd 2))
      (let ((a (logand data #x1FFFFFFF)))
        (dotimes (i size) (tty-put (mem-read 8 (+ a i))))
        size)
      (progn (say 0 "hle: sceIoWrite to file " (udec fd) ": files are not described yet") +sce-error-badf+)))
(defphle #x109F50BC "sceIoOpen" (path flags mode)
  (say 0 "hle: sceIoOpen " (text (logand path #x1FFFFFFF) (cstr-len (logand path #x1FFFFFFF) 256))
       ": files are not described yet")
  #x80010002)                         ; ENOENT
(defphle #x810C4BC3 "sceIoClose" (fd) +sce-error-badf+)

;;; ---- the program's end ------------------------------------------------------------------

(defun hle-exit (why)
  (declare (type u32 why) (ignore why))
  (when (> *tty-len* 0) (tty-flush))
  (setq *cpu-stopped* 1 *hle-switched* 1)
  0)
(defphle #x05572A5F "sceKernelExitGame" () (hle-exit 0))
(defphle #xD675EBB8 "sceKernelSelfStopUnloadModule" (unknown argsize argp) (hle-exit 1))
(defphle #xCC1D3699 "sceKernelStopUnloadSelfModule" (argsize argp status opt) (hle-exit 1))
(defphle #x4AC57943 "sceKernelRegisterExitCallback" (cb) 0)

;;; ---- the caches (none in the description), the interrupts, time ----------------------------

;; their costs, and a reschedule after the whole cache's [PPSSPP] sceKernel.cpp
(defphle #x79D1C3FA "sceKernelDcacheWritebackAll" () (hle-eat 3524) (setq *hle-resched* 1) 0)
(defphle #xB435DEC5 "sceKernelDcacheWritebackInvalidateAll" () (hle-eat 1165) (setq *hle-resched* 1) 0)
(defphle #x3EE30821 "sceKernelDcacheWritebackRange" (p size) (hle-eat 165) 0)
(defphle #x34B9FA9E "sceKernelDcacheWritebackInvalidateRange" (p size) (hle-eat 165) 0)
(defphle #x920F104A "sceKernelIcacheInvalidateAll" () 0)
;; the interrupt enable is the CPU's (MFIC/MTIC, mips-ic): suspend gives the old state and clears it
;; 15 cycles each [PPSSPP] sceKernelInterrupt.cpp
(defphle #x092968F4 "sceKernelCpuSuspendIntr" () (hle-eat 15) (let ((f (mips-ic *cpu*))) (setf (mips-ic *cpu*) 0) f))
(defphle #x5F10D406 "sceKernelCpuResumeIntr" (f)
  (hle-eat 15)
  (setf (mips-ic *cpu*) (logand f 1))
  (ge-check-pending-intr)
  0)
;; libc's time: the seconds since the epoch of a clock that starts at 0
(defphle #x27CC57F0 "sceKernelLibcTime" (p)
  (let ((s (wrap 32 (floor (now-usec) 1000000))))
    (when (/= p 0) (hle-write 32 (logand p #x1FFFFFFF) s :le))
    s))
(defphle #x91E4F6A7 "sceKernelLibcClock" () (wrap 32 (now-usec)))
(defphle #x71EC4271 "sceKernelLibcGettimeofday" (tv tz)
  (let ((t0 (now-usec)))
    (when (/= tv 0)
      (hle-write 32 (logand tv #x1FFFFFFF) (wrap 32 (floor t0 1000000)) :le)
      (hle-write 32 (+ (logand tv #x1FFFFFFF) 4) (wrap 32 (mod t0 1000000)) :le))
    0))

;;; ---- the display and the GE's memory ------------------------------------------------------

(declaim (type u32 *dsp-mode* *dsp-fb* *dsp-stride* *dsp-format*))
(defparameter *dsp-mode* 0)
(defparameter *dsp-fb* 0)
(defparameter *dsp-stride* 512)
(defparameter *dsp-format* 3)
(defphle #x0E20F177 "sceDisplaySetMode" (mode width height) (setq *dsp-mode* mode) 0)
(defphle #x289D82FE "sceDisplaySetFrameBuf" (top stride format sync)
  (setq *dsp-fb* top *dsp-stride* stride *dsp-format* format) 0)
(defphle #xEEDA2E54 "sceDisplayGetFrameBuf" (topp stridep formatp sync)
  (when (/= topp 0) (hle-write 32 (logand topp #x1FFFFFFF) *dsp-fb* :le))
  (when (/= stridep 0) (hle-write 32 (logand stridep #x1FFFFFFF) *dsp-stride* :le))
  (when (/= formatp 0) (hle-write 32 (logand formatp #x1FFFFFFF) *dsp-format* :le))
  0)
(defphle #x9C6EAAD7 "sceDisplayGetVcount" () (wrap 32 (floor (now-usec) +vblank-usec+)))
;; the wait ends at the next vblank
(defphle #x984C27E7 "sceDisplayWaitVblankStart" ()
  (kcore-wait-until +wt-vblank+ 0 (* (+ (floor (now-usec) +vblank-usec+) 1) +vblank-usec+)))
(defphle #x46F186C3 "sceDisplayWaitVblankStartCB" ()
  (kcore-wait-until +wt-vblank+ 0 (* (+ (floor (now-usec) +vblank-usec+) 1) +vblank-usec+)))

;;; ---- system parameters --------------------------------------------------------------------

;; sceUtilityGetSystemParamInt: a console's defaults (its language English, 1; the others 0)
(declaim (type u32 *psp-language*))
(defparameter *psp-language* 1)         ; PSP_SYSTEMPARAM_LANGUAGE_ENGLISH
(define-run-variables *psp-language*)

(defphle #xA5DA2406 "sceUtilityGetSystemParamInt" (id p)
  (when (/= p 0) (hle-write 32 (logand p #x1FFFFFFF) (if (= id 8) *psp-language* 0) :le))
  0)

;;; ---- the test suites' emulator device ---------------------------------------------------------
;;; pspautotests' programs [PSPAUTOTESTS] (common/common.c) ask a device "emulator:" (or "kemulator:")
;;; whether they run on an emulator (command 3: 0 when they do), whether it has a display (1: 0 written),
;;; and send their output to it (2: its bytes, the run's "tty: " lines). No console has the device; a
;;; program that does not ask never meets it.

(defun name-is (a text-p n)
  (declare (type u32 a text-p n))
  (let ((same 1))
    (dotimes (i n) (when (/= (mem-read 8 (+ a i)) (mem-read 8 (+ text-p i))) (setq same 0)))
    same))
(defphle #x54F5FB11 "sceIoDevctl" (name cmd in inlen out outlen)
  (let* ((a (logand name #x1FFFFFFF)) (n (cstr-len a 64)))
    (if (or (and (= n 9) (= (name-is a (stage-string "emulator:") 9) 1))
            (and (= n 10) (= (name-is a (stage-string "kemulator:") 10) 1)))
        (case cmd
          (3 0)
          (1 (when (/= out 0) (hle-write 32 (logand out #x1FFFFFFF) 0 :le)) 0)
          (2 (let ((p (logand in #x1FFFFFFF))) (dotimes (i inlen) (tty-put (mem-read 8 (+ p i))))) 0)
          (#x10 0)
          (#x20 0)
          (t (say 0 "hle: emulator device command " (hex cmd 8) " is not described") +sce-error-badf+))
        (progn (say 0 "hle: sceIoDevctl " (text a n) " command " (hex cmd 8) ": devices are not described yet")
               +sce-error-badf+))))
