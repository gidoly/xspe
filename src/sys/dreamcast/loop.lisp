;;;; loop.lisp - Dreamcast reset, HLE boot and deterministic SH-4 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

(defun dreamcast-reset ()
  "Reset all Dreamcast state variables and sub-systems."
  (setq *now* 0)
  (setq *insns* 0)
  (setq *frames* 0)
  (setq *dc-stop* 0)
  (setq *frame-done* 0)
  (setq *unmapped* 0)
  (setq *ta-writes* 0)
  (setq *ta-poly-count* 0)
  (setq *scif-bytes* 0)
  (sched-reset)
  (holly-reset)
  (pvr-reset)
  (aica-reset)
  (maple-reset)
  (gdrom-reset)
  nil)

(defun dreamcast-boot ()
  "Start the SH-4 CPU and install HLE BIOS syscall stubs if no real BIOS is loaded."
  (isa.sh::sh4-start *cpu* *entry* #x8CFFFF00)
  (setf (sh-vbr *cpu*) #x8C000000)
  (when (= *bios-size* 0)
    ;; HLE BIOS syscall stub vectors at 0x8C0000B0, C0, D0, E0.
    ;; Each stub: RTS (0x000B) ; NOP (0x0009) in little-endian 16-bit words.
    (let ((base +ram+))
      (declare (type u32 base))
      (mem-write 16 (+ base #xB0) #x000B :le)
      (mem-write 16 (+ base #xB2) #x0009 :le)
      (mem-write 16 (+ base #xC0) #x000B :le)
      (mem-write 16 (+ base #xC2) #x0009 :le)
      (mem-write 16 (+ base #xD0) #x000B :le)
      (mem-write 16 (+ base #xD2) #x0009 :le)
      (mem-write 16 (+ base #xE0) #x000B :le)
      (mem-write 16 (+ base #xE2) #x0009 :le)))
  nil)

(defun dreamcast-step (cpu cpi)
  "Execute one SH-4 instruction and advance simulation time."
  (declare (type sh cpu) (type u32 cpi))
  (isa.sh::sh4-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  (setq *now* (+ *now* cpi))
  (when (= (sh-stop cpu) 1)
    (when (> *next-event* *now*)
      (setq *now* *next-event*)))
  (when (>= *now* *next-event*)
    (run-events))
  nil)

(defun dreamcast-run ()
  "Run the Dreamcast until frame end, CPU stop, or instruction limit."
  (let ((cpu *cpu*)
        (cpi *cpi*))
    (declare (type sh cpu) (type u32 cpi))
    (run-until-frame-end (*dc-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
      (sh-step-or-fault cpu (dreamcast-step cpu cpi) *dc-stop*))))
