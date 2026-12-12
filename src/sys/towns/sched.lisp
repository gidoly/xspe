;;;; sched.lisp - FM Towns Marty clocks, frame timing and global machine counters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.towns)

(defconstant +cpu-hz+      16000000)         ; 16 MHz 386SX-class CPU clock
(defconstant +frame-hz+    60)               ; 60 Hz display refresh
(defconstant +frame-ticks+ 266667)           ; ~16,000,000 / 60 ticks per frame

(defconstant +ram-size+    #x00400000)       ; 4 MiB main RAM (00000000h..003FFFFFh)
(defconstant +vram-size+   #x00080000)       ; 512 KiB Graphics VRAM (80000000h..8007FFFFh)
(defconstant +sram-size+   #x00020000)       ; 128 KiB Sprite RAM (81000000h..8101FFFFh)
(defconstant +font-size+   #x00040000)       ; 256 KiB Font ROM (C2000000h..C203FFFFh)
(defconstant +cmos-size+   #x00001000)       ; 4 KiB CMOS NVRAM (C2180000h..C2180FFFh)
(defconstant +sysrom-size+ #x00040000)       ; 256 KiB System ROM (FFFC0000h..FFFFFFFFh)

(defconstant +vram-base+   #x80000000)
(defconstant +sram-base+   #x81000000)
(defconstant +font-base+   #xC2000000)
(defconstant +cmos-base+   #xC2180000)
(defconstant +sysrom-base+ #xFFFC0000)

;; Trap page for IDT HLE interrupt gates (256 vectors x 4 bytes at FFFE0000h)
(defconstant +trap-base+   #xFFFE0000)
(defconstant +trap-count+  256)

(declaim (type i386 *cpu*)
         (type u64 *ticks* *insns* *frames* *vblanks* *int-calls*
               *frame-limit* *insn-limit* *hash-every* *next-vblank*
               *unmapped-reads* *unmapped-writes* *port-unmapped*)
         (type u32 *exit-code* *console-len*)
         (type u8 *towns-stop* *frame-done*)
         (type (simple-array u8 (4096)) *console-buf*))

(defparameter *cpu* (make-i386))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *vblanks* 0)
(defparameter *int-calls* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *hash-every* 0)
(defparameter *next-vblank* +frame-ticks+)
(defparameter *towns-stop* 0)                ; 0=go, 1=frame/insn limit, 2=exit, 3=fault
(defparameter *frame-done* 0)                ; 1=frame slice ended; cleared by run-until-frame-end
(defparameter *exit-code* 0)
(defparameter *unmapped-reads* 0)
(defparameter *unmapped-writes* 0)
(defparameter *port-unmapped* 0)
(defparameter *console-buf* (make-array 4096 :element-type 'u8 :initial-element 0))
(defparameter *console-len* 0)

(defun towns-clock-usec ()
  "Virtual elapsed time in microseconds."
  (floor (* *ticks* 1000000) +cpu-hz+))

(defun sched-reset ()
  (setq *ticks* 0 *insns* 0 *frames* 0 *vblanks* 0 *int-calls* 0
        *next-vblank* +frame-ticks+ *towns-stop* 0 *frame-done* 0 *exit-code* 0
        *unmapped-reads* 0 *unmapped-writes* 0 *port-unmapped* 0
        *console-len* 0)
  (dotimes (i 4096) (setf (aref *console-buf* i) 0))
  nil)
