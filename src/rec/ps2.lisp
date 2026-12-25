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

;;; ---- the machine ---------------------------------------------------------------------------------------

(defmacro rec-vu0-waits-p (cpu)
  "is a VU0 program started by VCALLMS waiting for the next read of the bus (sys.ps2's MIPS-BUS-READ32)?"
  `(logbitp 0 (aref (isa.mips::mips-cop2c ,cpu) 29)))

(defun ps2-ee-rec-step (cpu)
  "step one interpreted EE instruction from the recompiler; bill to :step (no-op when already in :step).
   When PC is an aligned EE RAM address (KUSEG 00000000h/20000000h, KSEG0 80000000h, KSEG1 A0000000h)
   and no VU0 VCALLMS program is waiting, fetch directly from flat RAM instead of MIPS-BUS-READ32."
  (declare (type isa.mips::mips cpu))
  (lib:with-time-bucket-void (:step)
    (let ((pc (isa.mips::mips-pc cpu)))
      (declare (type u32 pc))
      (if (and (= (logand pc #x50000003) 0) (not (rec-vu0-waits-p cpu)))
          (isa.mips::r5900-step-word cpu (bswap 32 (mem-read 32 (logand pc #x1FFFFFF))))
          (isa.mips::r5900-step cpu))))
  nil)

(define-rec-machine :sys.ps2 isa.mips::r5900 :hooks ee
  :step ps2-ee-rec-step :run isa.mips::r5900-run
  :steps sys.ps2::cpu-steps :insns sys.ps2::*ee-insns*
  :retired (isa.mips::mips-retired cpu) :pending ((rec-vu0-waits-p cpu)))

(defun sys.ps2::ps2-ee-run-bucket ()
  "the time bucket that PS2-RUN bills EE execution to: :cpu when JIT is active, :step under --interp"
  (if (= *rec-enabled* 0) lib:+tb-step+ lib:+tb-cpu+))

;;; ---- in-block device I/O & memory map ------------------------------------------------------------------
;;; Aligned 8/16/32/64-bit loads and stores outside RAM and the scratchpad (EE MMIO registers, GS privileged
;;; registers, uncached-accelerated RAM, VU and IOP RAM) call the EE bus directly inside the block without
;;; flushing dirty register aliases, reloading hot aliases, or counting an interpreter step. Stores return
;;; true only when a side effect (e.g. DMAC transfer or self-modifying write) dirtied translated code.

(define-entry ee-io-read8 "ee_io_read8" (cpu addr pos)
  (declare (type isa.mips::mips cpu) (type u32 addr pos))
  (setf (isa.mips::mips-retired cpu) (wrap 64 (+ *rec-blk-retired* pos)))
  (the u64 (isa.mips:mips-bus-read8 addr)))

(define-entry ee-io-read16 "ee_io_read16" (cpu addr pos)
  (declare (type isa.mips::mips cpu) (type u32 addr pos))
  (setf (isa.mips::mips-retired cpu) (wrap 64 (+ *rec-blk-retired* pos)))
  (the u64 (isa.mips:mips-bus-read16 addr)))

(define-entry ee-io-read32 "ee_io_read32" (cpu addr pos)
  (declare (type isa.mips::mips cpu) (type u32 addr pos))
  (setf (isa.mips::mips-retired cpu) (wrap 64 (+ *rec-blk-retired* pos)))
  (the u64 (isa.mips:mips-bus-read32 addr)))

(define-entry ee-io-read64 "ee_io_read64" (cpu addr pos)
  (declare (type isa.mips::mips cpu) (type u32 addr pos))
  (setf (isa.mips::mips-retired cpu) (wrap 64 (+ *rec-blk-retired* pos)))
  (isa.mips:mips-bus-read64 addr))

(defun ee-io-read-entry (n)
  (declare (type u32 n))
  (case n
    (8 (entry-address ee-io-read8))
    (16 (entry-address ee-io-read16))
    (32 (entry-address ee-io-read32))
    (64 (entry-address ee-io-read64))
    (t 0)))

(define-entry ee-io-write8 "ee_io_write8" (cpu addr val pos)
  (declare (type isa.mips::mips cpu) (type u32 addr pos) (type u64 val))
  (setf (isa.mips::mips-retired cpu) (wrap 64 (+ *rec-blk-retired* pos)))
  (isa.mips:mips-bus-write8 addr (wrap 32 (ash (ldb (byte 32 0) val) (* 8 (logand addr 3)))))
  (or (/= sys.ps2::*code-ndirty* 0) (/= sys.ps2::*code-overflow* 0)))

(define-entry ee-io-write16 "ee_io_write16" (cpu addr val pos)
  (declare (type isa.mips::mips cpu) (type u32 addr pos) (type u64 val))
  (setf (isa.mips::mips-retired cpu) (wrap 64 (+ *rec-blk-retired* pos)))
  (isa.mips:mips-bus-write16 addr (wrap 32 (ash (ldb (byte 32 0) val) (* 8 (logand addr 2)))))
  (or (/= sys.ps2::*code-ndirty* 0) (/= sys.ps2::*code-overflow* 0)))

(define-entry ee-io-write32 "ee_io_write32" (cpu addr val pos)
  (declare (type isa.mips::mips cpu) (type u32 addr pos) (type u64 val))
  (setf (isa.mips::mips-retired cpu) (wrap 64 (+ *rec-blk-retired* pos)))
  (isa.mips:mips-bus-write32 addr (ldb (byte 32 0) val))
  (or (/= sys.ps2::*code-ndirty* 0) (/= sys.ps2::*code-overflow* 0)))

(define-entry ee-io-write64 "ee_io_write64" (cpu addr val pos)
  (declare (type isa.mips::mips cpu) (type u32 addr pos) (type u64 val))
  (setf (isa.mips::mips-retired cpu) (wrap 64 (+ *rec-blk-retired* pos)))
  (isa.mips:mips-bus-write64 addr val)
  (or (/= sys.ps2::*code-ndirty* 0) (/= sys.ps2::*code-overflow* 0)))

(defun ee-io-write-entry (n)
  (declare (type u32 n))
  (case n
    (8 (entry-address ee-io-write8))
    (16 (entry-address ee-io-write16))
    (32 (entry-address ee-io-write32))
    (64 (entry-address ee-io-write64))
    (t 0)))

;;; A load or store through the EE's map (src/sys/ps2/mem.lisp): segments 00000000h, 20000000h, 80000000h and
;;; A0000000h (bits 30 and 28 clear) are RAM, mirrored every 32 MiB; the 16 KiB scratchpad at 70000000h is held
;;; in guest memory at 70000000h (>= 2 GiB window) or 1C300000h (LV2 1 GiB window, mem.lisp +SPR-FLAT+).
;;; Aligned non-RAM accesses dispatch through the in-block I/O callbacks above.
(defmacro define-ps2-ee-ram ()
  (let ((spr (if (>= (build-value :mem-size #x100000000) #x80000000)
                 '((:window #x70000000 #x4000))
                 '((:window #x70000000 #x4000 :flat #x1C300000)))))
    `(progn
       (define-rec-ram-read-of ee :align ,@spr (:clear #x50000000) (:mask #x1FFFFFF) (:io ee-io-read-entry))
       (define-rec-lines-at :sys.ps2)
       (define-rec-ram-write-of ee :align ,@spr (:clear #x50000000) (:mask #x1FFFFFF) (:code :sys.ps2) (:io ee-io-write-entry)))))
(define-ps2-ee-ram)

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
