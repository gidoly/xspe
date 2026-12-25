;;;; ps2.lisp - the PS2's R5900 and its IOP's R3000A recompiled: their code and RAM in the map, the step entries, the run loops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The machine's part of the EE's recompiler (the MIPS glue is mips.lisp,
;;;; loaded before this). The EE's time is its instructions (sys.ps2's
;;;; run.lisp: a slice of them at +ee-cpi+ cycles each, the events and
;;;; interrupts between two slices), so a block runs when it fits in what is
;;;; left of the slice, and a recompiled run is the interpreted one
;;;; instruction for instruction:
;;;;
;;;;  - Code. A block runs from RAM through the user segment's first 32 MiB
;;;;    (00000000h) or kseg0 (80000000h), never within a block's length of
;;;;    RAM's end (REC-PHYS), and marks the 256-byte lines it read (sys.ps2's
;;;;    *CODE-LINES*): any write into one (the EE's stores, DMA, the IPU, the
;;;;    SIF, the IOP's modules, the kernel: mem.lisp) drops the blocks that
;;;;    may hold it before the next block runs (REC-CODE-CHECK), and a block
;;;;    that stores into one leaves.
;;;;  - Loads. A load whose address is in RAM through the segments 00000000h
;;;;    and 20000000h (any of RAM's mirrors there, sys.ps2's EE bus map) or in the
;;;;    scratchpad reads it natively (REC-MEM-READ); the registers and the
;;;;    other segments are the interpreter's, inside the block.
;;;;  - Stores. A store to the scratchpad or to RAM where a load reads it
;;;;    writes it natively (REC-MEM-WRITE); a store to RAM first tests its
;;;;    code line, and one that a block holds code of is the interpreter's,
;;;;    as a store elsewhere is, inside the block.
;;;;  - The clock in a slice. The step counts each instruction in
;;;;    mips-retired, which the machine's clock reads in the middle of a slice
;;;;    (sys.ps2's EE-NOW: a timer's register, COP0's Count): before each
;;;;    instruction the interpreter runs in a block, and at its end, the
;;;;    count is the run's start's plus the instructions the run ran before
;;;;    it, which the block hands the step (block.lisp's REC-STEP-POS-P): a
;;;;    run goes on from block to block through their links.
;;;;  - VU0. After VCALLMS, the next 32-bit read of the bus runs VU0's
;;;;    program first (sys.ps2's vu.lisp); a block leaves after an interpreted
;;;;    instruction that starts one, and none starts while one waits.
;;;;
;;;; The run loop's steps (sys.ps2's CPU-STEPS, redefined here) run blocks one
;;;; after another while they fit, and step the instructions no block holds.
;;;; The blocks link (block.lisp's header): a block's normal end goes on into
;;;; the next within what is left of the slice, as the run loop would run it
;;;; there, since a normal end leaves what the loop asks of a block's start
;;;; (REC-MAY-RUN-P): no delay slot (the branch's slot ran in the block), no
;;;; VU0 program waiting (an interpreted VCALLMS leaves), a stored line (a
;;;; store into code leaves; its blocks are dropped and unlinked before the
;;;; next run), RAM code (a linked block was made at the loop's pc).
;;;;
;;;; The IOP's R3000A is the machine's second CPU (mips.lisp, "A second CPU of the machine"), in a build whose
;;;; :rec-also names it: its part is the end of this file.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ps2-iop-p ()
    "does this build make blocks of the IOP's code?"
    (and (member 'isa.mips::r3000a (cdr (rec-mips-isas))) t)))

;;; A load from RAM. The machine's map (src/sys/ps2/mem.lisp): an address of
;;; the segments 00000000h and 20000000h (bits 31, 30 and 28 clear) is RAM,
;;; mirrored every 32 MiB, at guest memory's host address + the address AND
;;; 1FFFFFFh (REC-X86-MEM's operand), its bytes in the guest's order, which
;;; is the host's (little-endian). The scratchpad, 16 KiB at 70000000h, is
;;; held in guest memory at that same address (mem.lisp, +SPR-FLAT+): a load
;;; there reads it natively too (the window step). The read is zero-extended,
;;; as the value's plans take it (:reg +LOADED-REG+).
;; The native scratchpad window requires a >=2 GiB flat guest memory window (where +SPR-FLAT+ is 70000000h);
;; on a smaller window (e.g. LV2's 1 GiB window, where +SPR-FLAT+ is 1C300000h), scratchpad accesses go through
;; the EE bus map cleanly instead.
(defmacro define-ps2-ee-ram ()
  (let ((spr (when (>= (build-value :mem-size #x100000000) #x80000000) '((:window #x70000000 #x4000)))))
    `(progn
       (define-rec-ram-read-of ee :align ,@spr (:clear #xD0000000) (:mask #x1FFFFFF))
       (define-rec-lines-at :sys.ps2)
       (define-rec-ram-write-of ee :align ,@spr (:clear #xD0000000) (:mask #x1FFFFFF) (:code :sys.ps2)))))
(define-ps2-ee-ram)

;;; ---- the machine ---------------------------------------------------------------------------------------

(defmacro rec-vu0-waits-p (cpu)
  "is a VU0 program started by VCALLMS waiting for the next read of the bus (sys.ps2's MIPS-BUS-READ32)?"
  `(logbitp 0 (aref (isa.mips::mips-cop2c ,cpu) 29)))

(defun ps2-ee-rec-step (cpu)
  "step one interpreted EE instruction from the recompiler; bill to :step (no-op when already in :step)"
  (declare (type isa.mips::mips cpu))
  (lib:with-time-bucket-void (:step)
    (isa.mips::r5900-step cpu))
  nil)

(define-rec-machine :sys.ps2 isa.mips::r5900 :hooks ee
  :step ps2-ee-rec-step :run isa.mips::r5900-run
  :steps sys.ps2::cpu-steps :insns sys.ps2::*ee-insns*
  :retired (isa.mips::mips-retired cpu) :pending ((rec-vu0-waits-p cpu)))

(defun sys.ps2::ps2-ee-run-bucket ()
  "the time bucket that PS2-RUN bills EE execution to: :cpu when JIT is active, :step under --interp"
  (if (= *rec-enabled* 0) lib:+tb-step+ lib:+tb-cpu+))

;;; ---- the IOP's R3000A --------------------------------------------------------------------------
;;;
;;; The machine runs it between two slices of the EE (sys.ps2's IOP-RUN), a cycle an instruction. A recompiled run is the
;;; interpreter's, instruction for instruction:
;;;
;;;  - Code. A block runs from the IOP's RAM through KUSEG, KSEG0 or KSEG1, above the kernel's own part (its traps are
;;;    addresses there, which the run loop dispatches) and never within a block's length of the RAM's end (IOP-PHYS).
;;;    Its lines are marked in a code memory of their own (SYS.PS2.IOPRAM: mem.lisp), as every writer of guest memory
;;;    may write the IOP's modules (the loader, the SIF, the EE).
;;;  - Loads and stores. Those in the RAM's 2 MiB are native, a store after the test of its code line. The RAM's
;;;    mirrors, the scratchpad and the registers are the interpreter's, inside the block.
;;;  - Time. The IOP's clock is right before each instruction that the interpreter runs in a block (the clock as the
;;;    run started and the instructions the run ran before it), so a register reads what it would. A run is no longer than
;;;    the time to the next thing due (*ICNT-NEXT*: a counter, the SPU2, the USB), and the block leaves after an
;;;    instruction that moved it.
;;;  - Interrupts and exceptions. A block starts with none to take, no load in flight and no delay slot, and leaves after
;;;    an instruction that makes one pending.
;;;  - Links. An exit's cell is filled by a run of a block that comes next with no step between (REC-LINK-FORGET), so
;;;    never where the block's last instruction puts a load in flight: it does so each time, and the run loop steps after
;;;    it. An exit needs no test of its own for that.
;;;
;;; SR.IsC is not asked: the IOP's bus has no cache to isolate (iopcpu.lisp).

(defmacro define-ps2-iop-rec ()
  (when (ps2-iop-p)
    '(progn
       ;; the RAM is #x1C000000 into guest memory (sys.ps2's +IOP-FLAT+): the offset is the physical address and that
       (define-rec-ram-read-of iop :align (:range #x1FFFFFFF #xE4000000 #x1C200000))
       (define-rec-lines-at :sys.ps2.iopram :host host-rec-also-lines-at)
       (define-rec-ram-write-of iop :align (:range #x1FFFFFFF #xE4000000 #x1C200000) (:code :sys.ps2.iopram))

       (defun ps2-iop-rec-step (cpu)
         "step one interpreted IOP instruction from the recompiler; bill to :step (no-op when already in :step)"
         (declare (type isa.mips::mips cpu))
         (lib:with-time-bucket-void (:step)
           (isa.mips::r3000a-step cpu))
         nil)

       (define-rec-machine :sys.ps2.iopram isa.mips::r3000a :second iop
         :step ps2-iop-rec-step :steps sys.ps2::iop-block-steps
         :on sys.ps2::*iop-blocks* :running (= sys.ps2::*iop-bus* 1)
         :retired sys.ps2::*iop-cycles* :moves (sys.ps2::*icnt-next*) :takes isa.mips::r3000a-take-exception
         :pending ((isa.mips::r3000a-interrupt-pending-p cpu))
         ;; its traps are addresses in the kernel's own part, which the run loop dispatches: no block starts there
         :at 0 :from sys.ps2::+iop-trap-end+))))

(define-ps2-iop-rec)

(define-rec-cpus isa.mips::mips ee iop)
