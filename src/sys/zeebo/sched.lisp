;;;; sched.lisp - Zeebo clocks, memory constants and global machine counters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.zeebo)

(defconstant +cpu-hz+      528000000)        ; 528 MHz ARM1136EJ-S application core
(defconstant +frame-hz+    60)               ; 60 Hz display refresh
(defconstant +frame-ticks+ 8800000)          ; 528,000,000 / 60 ticks per frame

(defconstant +ram-size+    #x02000000)       ; 32 MiB application SDRAM (00000000h..01FFFFFFh)
(defconstant +vram-base+   #x10000000)       ; 2 MiB MDP/framebuffer VRAM (10000000h..101FFFFFh)
(defconstant +vram-size+   #x00200000)
(defconstant +mmio-base+   #xA0000000)       ; 64 KiB MSM7201A / MDP / Adreno 130 MMIO
(defconstant +mmio-size+   #x00010000)

(defconstant +code-base+      #x00100000)    ; Default .MOD / flat binary load base
(defconstant +stack-top+      #x01EF0000)    ; Initial user stack pointer
(defconstant +brew-obj-base+  #x01F00000)    ; In-memory BREW interface instances & vtables
(defconstant +brew-stub-base+ #x01F10000)    ; ARM trampoline stubs (SWI #imm; BX LR)
(defconstant +stage-base+     #x04000000)    ; Host file staging buffer in core memory

;; BREW interface object pointers in SDRAM
(defconstant +ishell-ptr+   #x01F00000)
(defconstant +idisplay-ptr+ #x01F00100)
(defconstant +iheap-ptr+    #x01F00200)
(defconstant +isound-ptr+   #x01F00300)
(defconstant +igles-ptr+    #x01F00400)

;; BREW AEECLSID interface identifiers
(defconstant +clsid-display+ #x01001001)
(defconstant +clsid-heap+    #x01001002)
(defconstant +clsid-sound+   #x01001003)
(defconstant +clsid-gles+    #x01001004)

(defconstant +screen-w+ 320)
(defconstant +screen-h+ 240)

(declaim (type arm *cpu*)
         (type u64 *insns* *frames* *vblanks* *brew-calls*
               *frame-limit* *insn-limit* *hash-every*
               *unmapped-reads* *unmapped-writes*)
         (type u32 *exit-code*)
         (type u8 *zeebo-stop* *frame-done* *frame-presented*))

(defparameter *cpu* (make-arm))
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *vblanks* 0)
(defparameter *brew-calls* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *hash-every* 0)
(defparameter *zeebo-stop* 0)                ; 0=go, 1=limit, 2=exit, 3=fault
(defparameter *frame-done* 0)
(defparameter *frame-presented* 0)
(defparameter *exit-code* 0)
(defparameter *unmapped-reads* 0)
(defparameter *unmapped-writes* 0)

(defconstant ev-vblank 0)
(define-event-slots ev-count 1 run-event)

(defun zeebo-clock-usec ()
  "Virtual elapsed time in microseconds."
  (floor (* *now* 1000000) +cpu-hz+))
