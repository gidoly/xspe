;;;; sched.lisp - the GameCube's clock: the Gekko's cycles, the devices' event slots, the time base and the decrementer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Time is counted in the Gekko's core cycles (486 MHz, [DOLPHIN]
;;;; SystemTimers.cpp m_cpu_core_clock) in *NOW*; each instruction takes
;;;; *CPI* of them (--cpi, 1 by default: the 750's pipeline, caches and
;;;; latencies are not described, a gap). A device that acts at a time of
;;;; its own (the VI's next half-line, the decrementer passing 0, an ARAM
;;;; DMA's end, the AI's sample counter) keeps one slot: the cycle of its
;;;; next event, or none (src/lib/sched.lisp's slots, which the N64 and the
;;;; PS1 share). RUN-EVENTS runs each event once the CPU has reached it,
;;;; with *NOW* at the event's own deadline, then *NOW* back where the CPU
;;;; is; RUN-EVENT (loop.lisp) dispatches it.
;;;;
;;;; The time base counts one tick every 12 core cycles, 40.5 MHz ([DOLPHIN]
;;;; SystemTimers.h TIMER_RATIO): PPU-TIMEBASE (src/isa/ppc, defined again
;;;; here) is *NOW* / 12, which mftb and the decrementer read; what mttbl
;;;; and mttbu write moves the program's view (oea.lisp's tbo). A run is the
;;;; same for the same program and input: the machine has no other clock.

(in-package :sys.gc)

(defconstant +cpu-hz+ (if (= +gc-wii+ 1) 729000000 486000000))
(defconstant +tb-ratio+ 12)

;; the Gekko (src/isa/ppc, model gekko)
(declaim (type ppu *cpu*))
(defvar *cpu* (make-ppu))

(declaim (type u64 *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *cpi*) (type u8 *gc-stop* *frame-done* *dec-pending*))
(defparameter *cpi* 1)                 ; core cycles an instruction
(defparameter *insns* 0)
(defparameter *frames* 0)              ; fields the VI completed
(defparameter *frame-limit* 0)         ; 0: none
(defparameter *insn-limit* 0)          ; 0: none
(defparameter *gc-stop* 0)             ; 1: a limit; 2: the program's end; 3: a fault (said)
(defparameter *frame-done* 0)          ; 1: a field ended (vi-field-done -> run-until-frame-end)
(defparameter *dec-pending* 0)         ; 1: the decrementer's exception waits for MSR[EE]

;;; ---- events --------------------------------------------------------------------------------

(defconstant ev-vi 0)                  ; the VI's next half-line (vi.lisp)
(defconstant ev-dec 1)                 ; the decrementer passes 0
(defconstant ev-aram 2)                ; an ARAM DMA ends (dsp.lisp)
(defconstant ev-ai 3)                  ; the AI's sample counter reaches AIIT (ai.lisp)
(defconstant ev-aid 4)                 ; an audio DMA block completes (dsp.lisp)
(defconstant ev-dsp-mail 5)            ; deferred DSP->CPU mail / DSPINT delivery (dsp.lisp)
(define-event-slots ev-count 6 run-event)

;;; ---- the time base and the decrementer --------------------------------------------------------

;; the machine's time base (src/isa/ppc/branch.lisp's PPU-TIMEBASE, defined again)
(defun ppu-timebase ()
  (floor *now* +tb-ratio+))

;; DEC written (oea.lisp's hook, defined again): its exception when it passes
;; 0 to -1 (bit 0 from 0 to 1, [PPC32PEM] 2.3.13.1), at once when the
;; write itself sets bit 0 from 0 ([DOLPHIN] mtspr SPR_DEC); none while
;; it counts down from a value with bit 0 set (2^31 ticks away)
(defun ppu-dec-written (cpu old new)
  (declare (type ppu cpu) (type u32 old new) (ignore cpu))
  (cond ((and (= (ldb (byte 1 31) old) 0) (= (ldb (byte 1 31) new) 1))
         (setq *dec-pending* 1)
         (sched-cancel ev-dec))
        ((= (ldb (byte 1 31) new) 1) (sched-cancel ev-dec))
        ;; the tick at which DEC reads -1: NEW + 1 ticks after the write's, whose time base is *NOW* / 12
        (t (let ((at (* (+ (ppu-timebase) new 1) +tb-ratio+)))
             (declare (type u64 at))
             (setf (aref *ev-at* ev-dec) at)
             (sched-recompute))))
  nil)

(defun dec-event ()
  (setq *dec-pending* 1)
  nil)

;;; ---- what no device here describes -----------------------------------------------------------

;; the devices by number, for the reports below
(defconstant +dev-cp+ 0)
(defconstant +dev-pe+ 1)
(defconstant +dev-vi+ 2)
(defconstant +dev-pi+ 3)
(defconstant +dev-mi+ 4)
(defconstant +dev-dsp+ 5)
(defconstant +dev-di+ 6)
(defconstant +dev-si+ 7)
(defconstant +dev-exi+ 8)
(defconstant +dev-ai+ 9)
(defconstant +dev-bus+ 10)              ; a physical address no device answers
(defconstant +dev-hw+ 11)               ; Hollywood registers (src/sys/wii)

(declaim (type u32 *io-unknown-count*) (type (simple-array (unsigned-byte 32) (64)) *io-unknown-seen*))
(defparameter *io-unknown-count* 0)
(defparameter *io-unknown-seen* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

(defun dev-name (dev)
  (declare (type u8 dev))
  (case dev
    (0 (host-write-string "cp")) (1 (host-write-string "pe")) (2 (host-write-string "vi"))
    (3 (host-write-string "pi")) (4 (host-write-string "mi")) (5 (host-write-string "dsp"))
    (6 (host-write-string "di")) (7 (host-write-string "si")) (8 (host-write-string "exi"))
    (9 (host-write-string "ai")) (11 (host-write-string "hw")) (t (host-write-string "bus")))
  nil)

(defun io-unknown (dev off width write value)
  "an access to a register (or an address) no device here describes: counted, and said the first
   time for each register and direction (64 of them at most; the summary has the count); a read
   gives 0"
  (declare (type u8 dev width write) (type u32 off value))
  (when (< *io-unknown-count* #xFFFFFFFF)
    (setq *io-unknown-count* (+ *io-unknown-count* 1)))
  (let ((key (logior (ash dev 26) (ash write 25) (logand off #x1FFFFFF) #x80000000)) (seen 0))
    (declare (type u32 key) (type u8 seen))
    (dotimes (i 64)
      (when (= (aref *io-unknown-seen* i) key) (setq seen 1)))
    (when (= seen 0)
      (dotimes (i 64)
        (when (and (= seen 0) (= (aref *io-unknown-seen* i) 0))
          (setf (aref *io-unknown-seen* i) key)
          (setq seen 2)))
      (when (>= *fmt-verbose* 1)
        (host-write-string "gc: ")
        (dev-name dev)
        (if (= write 1)
            (say 1 " +" (hex off 4) ": a " (udec width) "-bit write of " (hex value 8)
                 " is not described, no register holds it (pc " (hex (wrap 32 (ppu-pc *cpu*)) 8) ")")
            (say 1 " +" (hex off 4) ": a " (udec width) "-bit read is not described, it gives 0 (pc "
                 (hex (wrap 32 (ppu-pc *cpu*)) 8) ")")))))
  nil)
