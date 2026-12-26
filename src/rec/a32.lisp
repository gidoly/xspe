;;;; a32.lisp - AArch32's recompiler glue: its declaration, and what its machines add to it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A32, T32 and T16 on one state (src/isa/arm/a32). Which set a block is of, how its words are read and decoded, the
;;;; condition an instruction runs under, ITSTATE through an IT block and the flags whose dead writes a block leaves
;;;; out are the state's own declarations (state.lisp: DEFCONTROL's :sets, DEFPREDICATE), and the register map is
;;;; derived (define-auto-regmap): DEFINE-REC-SETS-GUEST (guest.lisp) makes the emitters, the interpreter's entries,
;;;; the translator's hooks and the run of a block of them.
;;;;
;;;; The machine's run loop (src/sys/vita/cpu.lisp, src/sys/ctr/cpu.lisp)
;;;; steps through CPU-STEPS, which this file redefines to run a block
;;;; (CPU-STEPS below): the HLE's thunks (the Vita's) are addresses the loop
;;;; dispatches before it runs anything, and an SVC (the 3DS's) ends the
;;;; block that runs it, so the calls and the thread switches see the state
;;;; exact between blocks.
;;;;
;;;; BY HAND (#4379): the board of the GBA and the DS (src/sys/gbads, the a32-bus switch:
;;;; every access the machine's; the GBA's bus counts each fetch's cycles,
;;;; the DS's ARM9 two instructions a cycle) runs its blocks through
;;;; CPU-BLOCK (below, "The GBA's and the DS's board"): a block holds only
;;;; code the machine's bus says may be held (CODE-BLOCK-P), its code read
;;;; through the bus's PEEK, and ends after an interpreted instruction that
;;;; does more than load; the fetches of its native instructions are counted
;;;; in order by the interpreted ones' steps and when it returns. Wanted: the
;;;; board's own declaration of its block's time (#1283).

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.a32 :rec))

;; (rec-board name): the symbol NAME of the board of the GBA and the DS (src/sys/gbads) in a build of one,
;; else nil: what this glue does differently there is chosen when it is translated
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-board (name) (and (find-package :sys.gbads) (find-symbol name :sys.gbads)))
  (defun rec-a32-watch (name)
    (some (lambda (p) (and (find-package p) (find-symbol name p))) '(:sys.ngage :sys.zeebo))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-board-bus-counts-p ()
    "does the board's bus count the cycles of each fetch (the GBA's), so that a block's are worth keeping?"
    (eql (symbol-value (rec-board "+INSNS-PER-CYCLE+")) 0)))

;; the CPU's internal cycles in a block (the a32-cycles switch, src/isa/arm/a32/cycles.lisp): an interpreted
;; instruction's step counts its own; a native one's least are known here and are part of the block's sum, and what a
;; multiplier adds it leaves in ARM-IDLE
(defmacro define-rec-idle ()
  (when (build-has :a32-cycles)
    `(progn
       (defun rec-insn-idle (insn)
         "the internal cycles INSN, a word of the block's set, takes at the least (bits 0-1); bit 2: a multiplier's too"
         (declare (type u32 insn))
         (let ((set (rec-set-of insn)))
           (case set
             ,@(loop for (isa . keys) in (core::control-sets 'arm)
                     collect `(,(getf keys :code)
                               (case (rec-decode set insn)
                                 ,@(loop for i in (isa-insn-list isa)
                                         for (n extra) = (multiple-value-list (isa.a32::a32-insn-idle i))
                                         unless (= n 0)
                                           collect `(,(insn-index i) ,(+ n (if extra 4 0))))
                                 (t 0))))
             (t 0))))
       (declaim (type u64 *rec-idle-0* *rec-idle-1* *rec-idle-m*))
       (defparameter *rec-idle-0* 0 "of the block being written: bit I the low bit of native instruction I's least")
       (defparameter *rec-idle-1* 0 "the high bit")
       (defparameter *rec-idle-m* 0 "1: a multiply, up to 3 more"))))
(define-rec-idle)
(defmacro rec-idle-begin () (if (build-has :a32-cycles) '(setq *rec-idle-0* 0 *rec-idle-1* 0 *rec-idle-m* 0) nil))
(defmacro rec-idle-note (insn)
  (if (build-has :a32-cycles)
      `(let ((k (rec-insn-idle ,insn)) (b (wrap 64 (ash 1 *rec-insn-index*))))
         (declare (type u32 k) (type u64 b))
         (when (logbitp 0 k) (setq *rec-idle-0* (logior *rec-idle-0* b)))
         (when (logbitp 1 k) (setq *rec-idle-1* (logior *rec-idle-1* b)))
         (when (logbitp 2 k) (setq *rec-idle-m* (logior *rec-idle-m* b))))
      nil))

(defmacro rec-board-multipliers (cpu)
  "what the native multiplies since the last count took beyond their least, two bits each (mul.lisp), counted; those
   cycles pass before the next fetch, which their least already put out of sequence. Where the bus read code ahead
   meanwhile, the segment they are in is counted again"
  `(let ((x (isa.a32::arm-idle ,cpu)))
     (declare (type u32 x))
     (unless (= x 0)
       (let ((at (,(rec-board "FETCH-UNIT-AT"))))
         (declare (type u32 at))
         (if (= at 1)
             (setq ,(rec-board "*CYCLES*") (+ ,(rec-board "*CYCLES*") (logcount (logand x #x55555555)) (* 2 (logcount (logand x #xAAAAAAAA)))))
             (let ((j (floor (wrap 32 (- at (rec-fetch-at *rec-board-pc* *rec-board-bytes*))) *rec-board-bytes*)) (slot *rec-board-slot*))
               (declare (type u32 j slot))
               (,(rec-board "FETCH-UNIT-AGAIN") x (ash (aref *rec-board-idle-0* slot) (- j)) (ash (aref *rec-board-idle-1* slot) (- j))
                (ash (aref *rec-board-idle-m* slot) (- j))))))
       (setf (isa.a32::arm-idle ,cpu) 0))))

(defmacro rec-fetch-at (pc bytes)
  "the address the bus sees of the fetch of the instruction at PC: an ARM7TDMI's pc keeps bit 1 of a BX's target in A32"
  `(wrap 32 (logand ,pc (lognot (- ,bytes 1)))))

(defmacro rec-board-refill (end)
  "the running block ended with no exception, END the address behind the last instruction it ran: when that one went
   on elsewhere, or in the other instruction set, a branch taken, the fetches that fill the pipeline again are counted"
  (if (build-has :a32-cycles)
      `(let ((at (arm-pc ,(rec-board "*CPU*"))) (bytes (if (logbitp 5 (arm-cpsr ,(rec-board "*CPU*"))) 2 4)))
         (declare (type u32 at bytes))
         (unless (and (= at ,end) (= bytes *rec-board-bytes*))
           (,(rec-board "FETCH-REFILL") (rec-fetch-at at bytes) bytes)))
      nil))

(defmacro rec-board-start (slot pc bytes)
  "true when the block in SLOT, at PC, its instructions BYTES bytes each, may start where the board's loop is: its
   first run of native instructions starts, and its first interpreted one, before the loop would act
   (CPU-BLOCK-FITS). It is the running block then. Where the bus counts the fetches, those up to the first
   interpreted instruction, its own with them, are counted as it starts: what is between looks at no clock. A macro:
   every block starts by it, from two places"
  (flet ((g (n) (rec-board n)))
    (if (rec-board-bus-counts-p)
        `(let* ((at ,pc) (from (rec-fetch-at at ,bytes))
                (head (aref *rec-board-heads* (+ (* 2 ,slot) 1))) (cost (aref *rec-board-heads* (* 2 ,slot))))
           (declare (type u32 at from) (type u64 head cost))
           (when (= cost 0)
             (setq cost (,(g "FETCH-COSTS") from (- (floor (rec-head-first head) ,bytes) 1) ,bytes
                         ,@(if (build-has :a32-cycles)
                               `((aref *rec-board-idle-0* ,slot) (aref *rec-board-idle-1* ,slot) (aref *rec-board-idle-m* ,slot))
                               '(0 0 0))))
             (setf (aref *rec-board-heads* (* 2 ,slot)) cost))
           (let ((until 0) (all 0) (unit (logbitp 30 cost))) ; UNIT: the bus reads this code ahead
             (declare (type u32 until all))
             (if unit
                 (setq all (rec-unit-cycles cost from ,bytes ,slot 0) until (+ all (* 3 (ldb (byte 5 7) cost))))
                 (progn (when (,(g "FETCH-FOLLOWS-P") from) (setq cost (ash cost -16)))
                        (setq until (ldb (byte 16 0) cost) all (ldb (byte 15 32) cost))))
             (if (,(g "CPU-BLOCK-FITS") until (rec-head-n head))
               (progn
                 (if unit
                     (,(g "FETCH-UNIT-TOOK") all cost from ,bytes)
                     (,(g "FETCH-TOOK") all
                      (if (logbitp 47 cost) 1 (wrap 32 (+ from (rec-head-first head)))))) ; 1: it ends in an internal cycle
                 (setq *rec-board-pc* at *rec-board-n* (rec-head-n head) *rec-board-end* (wrap 32 (+ at (rec-head-bytes head)))
                       *rec-board-site* (rec-head-site head) *rec-board-acts* (rec-head-acts head)
                       *rec-board-bytes* ,bytes *rec-board-done* 0 *rec-board-slot* ,slot)
                 t)
               nil)))
        `(let* ((at ,pc) (wide ,bytes) (n (aref *rec-len* ,slot)) (mask (aref *rec-mask* ,slot))
                (m (min (- n 1) (ctz 64 (lognot mask)))) (cost (,(g "FETCH-CYCLES") at m wide)))
           (declare (type u32 at wide n m) (type u64 mask cost))
           (if (,(g "CPU-BLOCK-FITS") (wrap 32 cost) n)
               (progn
                 (setq *rec-board-pc* at *rec-board-n* n *rec-board-mask* mask *rec-board-charged* 0
                       *rec-board-end* (wrap 32 (+ at (* n wide))) *rec-board-acts* (if (logbitp (- n 1) mask) 0 1)
                       *rec-board-bytes* wide *rec-board-done* 0)
                 t)
               nil)))))

;; A block's head where the bus counts the fetches, two u64 in a row (*REC-BOARD-HEADS*): what FETCH-COSTS says of its
;; first segment, 0 not asked yet; and from bit 0 its instructions, from 8 its bytes, from 20 the bytes of the first
;; segment (up to the first interpreted instruction, with it, or to the end), at 31 whether its last instruction is an
;; interpreted one, from 32 the index of the site of its first interpreted one
(defmacro rec-head-n (h) `(ldb (byte 8 0) ,h))
(defmacro rec-head-bytes (h) `(ldb (byte 12 8) ,h))
(defmacro rec-head-first (h) `(ldb (byte 11 20) ,h))
(defmacro rec-head-acts (h) `(ldb (byte 1 31) ,h))
(defmacro rec-head-site (h) `(ash ,h -32))

(defmacro rec-code-read (bits addr)
  "BITS of code at ADDR: guest memory's, or on the board of the GBA and the DS its bus's read of them with no
   cycles counted and no device read (PEEK), its line marked (CODE-MARK)"
  (cond ((rec-board "PEEK")
         `(progn (,(rec-board "CODE-MARK") (wrap 32 ,addr)) (,(rec-board "PEEK") ,bits (wrap 32 ,addr))))
        ((rec-a32-watch "CODE-MARK")
         `(progn (,(rec-a32-watch "CODE-MARK") (wrap 32 ,addr)) (mem-read ,bits ,addr :le)))
        (t `(mem-read ,bits ,addr :le))))

;; An interpreted instruction that only loads (REC-PURE-LOAD-P) changes nothing the board's loop looks at between
;; instructions but the clock and what a read of a register brings (REC-BOARD-AFTER looks); any other may (a store
;; of a register, a write of the CPSR, an exception), and ends its block
(defmacro define-pure-loads ()
  (when (rec-board "CODE-BLOCK-P")
    `(defun rec-pure-load-p (set idx)
       "is instruction IDX of SET one that only loads (REC-ONLY-MEMORY-P)?"
       (declare (type u8 set) (type u32 idx))
       (case set
         ,@(loop for (isa . keys) in (core::control-sets 'arm)
                 collect `(,(getf keys :code)
                           (case idx
                             (,(sort (loop for i in (isa-insn-list isa) when (rec-only-memory-p i 'arm '(arm-npc))
                                           collect (insn-index i))
                                     #'<)
                              t)
                             (t nil))))
         (t nil)))))

(define-pure-loads)

(defmacro rec-board-ends-p (insn)
  "on the board of the GBA and the DS: does INSN (at *REC-INSN-PC*), counted, end its block? An interpreted
   instruction does, but one that only loads (REC-PURE-LOAD-P), and so does one before code a block may not hold
   (CODE-BLOCK-P); elsewhere nil"
  (if (rec-board "CODE-BLOCK-P")
      `(or (and (= *rec-last-native* 0)
                (let ((set (rec-set-of ,insn))) (not (rec-pure-load-p set (wrap 32 (rec-decode set ,insn))))))
           (not (,(rec-board "CODE-BLOCK-P") (wrap 32 (+ *rec-insn-pc* (rec-insn-bytes ,insn))))))
      nil))

;;; ---- the board of the GBA and the DS in a block's interpreted instructions ----------------------
;;; Below, "The GBA's and the DS's board": the loop runs a block whose native instructions take no step of their
;;; own, so their fetches are counted by the next interpreted instruction's step, before its own, in their order
;;; (REC-BOARD-BEFORE), and the loop's checks between instructions come after it (REC-BOARD-AFTER). Elsewhere these
;;; are nothing.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-board-sites-max* nil
    "Optional compile-time cap on the A32 board site table (nil: same size as the block table)."))

(defmacro define-board-steps ()
  (when (rec-board "CPU-BLOCK")
    (flet ((g (n) (rec-board n)))
      `(progn
         (declaim (type u32 *rec-board-pc* *rec-board-n* *rec-board-bytes* *rec-board-end*) (type u8 *rec-board-acts*))
         (defparameter *rec-board-pc* 0 "the address of the block the board's loop runs")
         (defparameter *rec-board-n* 0 "its instructions")
         (defparameter *rec-board-bytes* 4 "the bytes of its instructions (2: Thumb)")
         (defparameter *rec-board-end* 0 "the address behind its last one")
         (defparameter *rec-board-acts* 0 "1: its last instruction is an interpreted one")
         ,@(if (rec-board-bus-counts-p)
             (let* ((n (ash 1 (rec-slot-bits)))
                    (nsites (or *rec-board-sites-max* n)))
               `((declaim (type (simple-array u64 (,(* 2 n))) *rec-board-heads*) (type (simple-array u64 (,nsites)) *rec-board-sites*)
                          (type (simple-array u32 (,n)) *rec-board-slot-site* *rec-board-slot-gen*)
                          (type (simple-array u8 (,n)) *rec-board-slot-cap*)
                          (type u32 *rec-board-slot* *rec-board-site* *rec-board-sites-used* *rec-board-sites-gen*
                                *rec-board-sites-reused* *rec-board-sites-missed*))
                 (defparameter *rec-board-slot* 0 "the slot of the running block")
                 (defparameter *rec-board-site* 0 "the site of its next interpreted instruction")
                 (defparameter *rec-board-heads* (make-array ,(* 2 n) :element-type '(unsigned-byte 64) :initial-element 0)
                   "each slot's block's head (REC-HEAD-N)")
                 (defparameter *rec-board-sites* (make-array ,nsites :element-type '(unsigned-byte 64) :initial-element 0)
                   "what follows each interpreted instruction of a block (REC-SITE-FILL), 0: not asked yet")
                 (defparameter *rec-board-slot-site* (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
                   "first site index owned by each block slot for reuse on rewrite (#3979)")
                 (defparameter *rec-board-slot-cap* (make-array ,n :element-type '(unsigned-byte 8) :initial-element 0)
                   "number of sites owned by each block slot")
                 (defparameter *rec-board-slot-gen* (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
                   "the *REC-GEN* in which each slot's site slice was allocated")
                 (defparameter *rec-board-sites-used* 1 "how many are given out; the first is of all blocks that found none")
                 (defparameter *rec-board-sites-gen* 0 "the *REC-GEN* they are of")
                 (defparameter *rec-board-sites-reused* 0 "blocks that reused the dropped block's sites in the same slot")
                 (defparameter *rec-board-sites-missed* 0 "blocks that needed sites when none remained (used site 0)")
                 ,@(when (build-has :a32-cycles)
                     `((declaim (type (simple-array u64 (,n)) *rec-board-idle-0* *rec-board-idle-1* *rec-board-idle-m*))
                       (defparameter *rec-board-idle-0* (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
                         "each slot's block's *REC-IDLE-0*")
                       (defparameter *rec-board-idle-1* (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0))
                       (defparameter *rec-board-idle-m* (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0))))

                 (defun rec-unit-cycles (cost pc bytes slot j)
                   "FETCH-UNIT-CYCLES of the block in SLOT from its instruction J, at PC"
                   (declare (type u64 cost) (type u32 pc bytes slot j) (ignorable slot j))
                   (let ((c (,(g "FETCH-UNIT-CYCLES") cost pc bytes)))
                     (declare (type u32 c))
                     (if (= c 0)
                         (,(g "FETCH-UNIT-WALK") cost bytes
                          ,@(if (build-has :a32-cycles)
                                '((ash (aref *rec-board-idle-0* slot) (- j)) (ash (aref *rec-board-idle-1* slot) (- j)))
                                '(0 0)))
                         c)))

                 (defun rec-site-fill (site pc)
                   "the site SITE of the running block's interpreted instruction that went on to PC: bit 31 when it was
                    the block's last; else, the next fetch not in sequence, from bit 0 the cycles until the last native
                    one of the run behind it starts, or the interpreted one behind that run, each multiply at its
                    longest; from 12 those of that whole segment's fetches and least internal cycles, the interpreted
                    one's fetch with them; at 24 how many fewer when the next fetch is in sequence; from 32 the address
                    the fetch behind it is in sequence at, 1 when the segment ends in an internal cycle. Or bit 30, and
                    FETCH-COSTS' word for a bus that reads the segment ahead"
                   (declare (type u32 site pc))
                   (let* ((bytes *rec-board-bytes*) (slot *rec-board-slot*) (n *rec-board-n*)
                          (j (floor (wrap 32 (- pc *rec-board-pc*)) bytes)) (r (ash 1 31)))
                     (declare (type u32 bytes slot n j) (type u64 r))
                     (when (< j n)
                       (let* ((k (min (- n j) (ctz 64 (lognot (ash (aref *rec-mask* slot) (- j))))))
                              (m (if (< (+ j k) n) k (- k 1))) ; with the interpreted one, or the last native, M + 1
                              (i0 ,(if (build-has :a32-cycles) '(ash (aref *rec-board-idle-0* slot) (- j)) 0))
                              (i1 ,(if (build-has :a32-cycles) '(ash (aref *rec-board-idle-1* slot) (- j)) 0))
                              (im ,(if (build-has :a32-cycles) '(ash (aref *rec-board-idle-m* slot) (- j)) 0))
                              (from (rec-fetch-at pc bytes)) (cost (,(g "FETCH-COSTS") from m bytes i0 i1 im)))
                         (declare (type u32 k m from) (type u64 i0 i1 im cost))
                         (setq r (if (logbitp 30 cost)
                                     cost
                                     (logior (ldb (byte 12 0) cost) (ash (ldb (byte 12 32) cost) 12)
                                             (ash (ldb (byte 6 0) (- (ldb (byte 15 32) cost) (ldb (byte 15 48) cost))) 24)
                                             (ash (if (logbitp 47 cost) 1 (wrap 32 (+ from (* (+ m 1) bytes)))) 32))))))
                     (unless (= site 0) (setf (aref *rec-board-sites* site) r))
                     r))))
             '((declaim (type u32 *rec-board-charged*) (type u64 *rec-board-mask*))
               (defparameter *rec-board-mask* 0 "its native ones (bit i: the i-th)")
               (defparameter *rec-board-charged* 0 "how many of its first instructions have their fetch counted")))

         (defun rec-board-before (cpu bytes)
           "the block's interpreted instruction at CPU's pc, of BYTES bytes, about to run: the fetches of the native ones
            before it not counted yet, then its own, counted; where the bus counts them all are, but for what the
            multiplies before it took beyond their least"
           (declare (type arm cpu) (type u32 bytes))
           ,@(if (rec-board-bus-counts-p)
                 `((declare (ignore bytes))
                   ,@(if (build-has :a32-cycles) '((rec-board-multipliers cpu)) '((declare (ignore cpu)))))
                 `((let ((to (+ (floor (wrap 32 (- (arm-pc cpu) *rec-board-pc*)) bytes) 1)))
                     (declare (type u32 to))
                     (,(g "FETCH-TAKE") (wrap 32 (+ *rec-board-pc* (* *rec-board-charged* bytes))) (- to *rec-board-charged*) bytes)
                     (setq *rec-board-charged* to))))
           nil)

         (defun rec-board-after (cpu bytes)
           "after the block's interpreted instruction (REC-BOARD-BEFORE's), which went on to the next, at CPU's pc: true
            when the block must be left there, as the loop would act before the next instruction runs (a load's read of
            a register runs the events due: CPU-LOOP-ACTS-P), or before the native ones after it all start, or the
            interpreted one after them (CPU-DUE). Else those start, and where the bus counts the fetches theirs are
            counted, as a block's first are (REC-BOARD-START)"
           (declare (type arm cpu) (type u32 bytes))
           ,(if (rec-board-bus-counts-p)
                `(let* ((site *rec-board-site*) (r (aref *rec-board-sites* site)) (pc (arm-pc cpu)) (from (rec-fetch-at pc bytes)))
                   (declare (type u32 site pc from) (type u64 r))
                   (when (= r 0) (setq r (rec-site-fill site pc)))
                   (unless (= site 0) (setq *rec-board-site* (+ site 1)))
                   (cond ((logbitp 31 r) nil)
                         ((,(g "CPU-LOOP-ACTS-P")) t)
                         ((logbitp 30 r)
                          (let ((all (rec-unit-cycles r from bytes *rec-board-slot* (floor (wrap 32 (- pc *rec-board-pc*)) bytes))))
                            (declare (type u32 all))
                            (if (>= (+ ,(g "*CYCLES*") all (* 3 (ldb (byte 5 7) r))) (,(g "CPU-DUE")))
                                t
                                (progn (,(g "FETCH-UNIT-TOOK") all r from bytes) nil))))
                         (t (let ((until (ldb (byte 12 0) r)) (all (ldb (byte 12 12) r)))
                              (declare (type u32 until all))
                              (when (,(g "FETCH-FOLLOWS-P") from)
                                (let ((less (ldb (byte 6 24) r)))
                                  (declare (type u32 less))
                                  (setq all (- all less) until (if (= until 0) 0 (- until less)))))
                              (if (>= (+ ,(g "*CYCLES*") until) (,(g "CPU-DUE")))
                                  t
                                  (progn (,(g "FETCH-TOOK") all (ash r -32)) nil))))))
                `(let ((j *rec-board-charged*) (n *rec-board-n*) (mask *rec-board-mask*) (k 0))
                   (declare (type u32 j n k) (type u64 mask) (ignore cpu))
                   (if (>= j n)
                       nil
                       (or (,(g "CPU-LOOP-ACTS-P"))
                           (progn
                             (setq k (min (- n j) (ctz 64 (lognot (ash mask (- j))))))
                             (>= (+ ,(g "*CYCLES*")
                                    (,(g "FETCH-CYCLES") (wrap 32 (+ *rec-board-pc* (* j bytes))) (if (< (+ j k) n) k (- k 1)) bytes))
                                 (,(g "CPU-DUE")))))))))))))

(define-board-steps)

(defmacro rec-board-step-before (cpu bytes)
  (if (rec-board "CPU-BLOCK") `(rec-board-before ,cpu ,bytes) nil))
(defmacro rec-board-step-after (cpu bytes)
  (cond ((rec-board "CPU-BLOCK") `(rec-board-after ,cpu ,bytes))
        ((rec-a32-watch "*CODE-STORED*") `(/= ,(rec-a32-watch "*CODE-STORED*") 0))
        (t nil)))

(defmacro rec-board-outside-p (insn)
  "on the board of the GBA and the DS: is INSN a word no instruction of the block's set decodes to? Its step
   would fetch it again through the bus (REC-STEP), so the board's loop steps it; elsewhere nil"
  (if (rec-board "CODE-BLOCK-P")
      `(let ((set (rec-set-of ,insn))) (= (wrap 32 (rec-decode set ,insn)) #xFFFFFFFF))
      nil))

(defmacro rec-idle-unknown-p (c insn)
  "INSN has internal cycles and a condition C: whether they pass is known as it runs, so its step counts them"
  (if (build-has :a32-cycles) `(and (< ,c 14) (/= (rec-insn-idle ,insn) 0)) nil))

(defmacro define-a32-rec-idiom ()
  (when (and (not (rec-board "CPU-BLOCK"))
             (not (build-has :a32-bus))
             (macro-function 'define-rec-idiom)
             (macro-function 'define-rec-guest-idiom))
    '(progn
       (define-rec-idiom a32id :isa isa.a32::a32 :decode isa.a32::a32-decode)
       (define-rec-guest-idiom isa.a32::a32 a32id)
       (define-rec-idiom t16id :isa isa.a32::t16 :decode isa.a32::t16-decode)
       (define-rec-guest-idiom isa.a32::t16 t16id))))

(define-a32-rec-idiom)

(defmacro define-a32-guest ()
  `(define-rec-sets-guest :a32
     :read rec-code-read :begin rec-idle-begin :refuse-p rec-idle-unknown-p :done rec-idle-note
     :outside-p rec-board-outside-p :ends-p rec-board-ends-p
     :before rec-board-step-before :after rec-board-step-after :counted isa.a32::a32-counted
     :chain ,(and (not (rec-board "CPU-BLOCK")) (not (rec-a32-watch "*CODE-STORED*")))))

(define-a32-guest)

;;; ---- running --------------------------------------------------------------------------------

(declaim (type u8 *rec-enabled*))
(defparameter *rec-enabled* 1 "0: the machine interprets, as without src/rec")

;; the machine's step (the CPU-STEPS of src/sys/vita/cpu.lisp or src/sys/ctr/cpu.lisp: the ordinary
;; instructions at the pc) runs a block (and the blocks its exits link to)
(defmacro define-cpu-steps ()
  (let ((name (some (lambda (p) (and (find-package p) (find-symbol "CPU-STEPS" p))) '(:sys.vita :sys.ctr))))
    (when name
      `(defun ,name (cpu max)
         (declare (type arm cpu) (type u64 max))
         (if (= *rec-enabled* 0)
             (progn (arm-step cpu) 1)
             (rec-run-chain cpu max))))))

(define-cpu-steps)

;;; ---- the GBA's and the DS's board ----------------------------------------------------------------
;;; src/sys/gbads's loop (cpu.lisp, CPU-STEPS) asks CPU-BLOCK to run the block at the pc. A block there holds native
;;; instructions and interpreted ones that only load, and ends after any other interpreted one (REC-BOARD-ENDS-P).
;;; Its first run of native instructions, and its first interpreted one, must start before the loop would act
;;; (CPU-BLOCK-FITS), each later run is let go on by the interpreted one before it (REC-BOARD-AFTER), and the
;;; fetches of the native ones after its last interpreted one are counted when it returns. Before a block is looked
;;; up, the blocks that may hold code a store reached since are dropped (DEFINE-REC-CODE-CHECK's REC-CODE-CHECK).
;;;
;;; Its blocks link (block.lisp's REC-LINKS-P): a block's normal exit calls the board (REC-BOARD-LINK, from the
;;; code REC-EMIT-LINK-GUARD writes) before it goes on to the block its cell names, so that the fetches of the
;;; block that ended are counted there, and the next one starts only where the loop would have let it, with nothing
;;; for the loop to do first; else the run returns to the loop, its last block counted.

(defmacro define-board-block ()
  (when (rec-board "CPU-BLOCK")
    (flet ((g (n) (rec-board n)))
      `(progn
         (declaim (type u8 *rec-it-keys*) (type u64 *rec-lines-dropped* *rec-code-resets*))
         (defparameter *rec-it-keys* 0
           "1 once a block was translated in an IT block (its key holds ITSTATE): a line of code stored to drops
            every block, as its blocks are not found by their address alone")
         (defparameter *rec-lines-dropped* 0 "lines of code a store reached, their blocks dropped")
         (defparameter *rec-code-resets* 0 "times a store to code dropped every block")

         ;; The GBA and DS run ARM blocks on the main thread alone (stream units never execute recompiled blocks),
         ;; and do not enter SCHED-LOOP; override block.lisp's SCHED-STOP-WORLD hooks so region resets do not
         ;; underflow *SCHED-UNLOCKED* (same pattern as n64.lisp).
         (defun rec-stop-world () nil)
         (defun rec-resume-world () nil)

         ;; the drop of a written line's blocks: a Thumb block's key has bit 32 and starts at any halfword, an A32
         ;; one's at a word. A block in an IT block has ITSTATE in its key besides, which no address gives
         (define-rec-code-check :sys.gbads arm :keys ((#x100000000 2) (0 4)) :unfindable *rec-it-keys*
           :dropped *rec-lines-dropped* :resets *rec-code-resets* :keep-marks t)

         ;; the block the board's loop runs, as REC-BOARD-BEFORE and REC-BOARD-AFTER read it, and what its links took
         (declaim (type u32 *rec-chain-insns*) (type u8 *rec-board-done*))
         (defparameter *rec-board-done* 0 "1: its fetches and count were taken at its normal exit (REC-BOARD-LINK)")
         (defparameter *rec-chain-insns* 0 "the instructions of the blocks a run went through, counted at their exits")

         ,@(when (rec-board-bus-counts-p)
             `((defun rec-slot-filled (slot)
                 "the head of the block that went into SLOT, and sites for its interpreted instructions: none when the
                  table has no room left, and each is then worked out when it comes"
                 (declare (type u32 slot))
                 (let* ((n (aref *rec-len* slot)) (mask (aref *rec-mask* slot)) (bytes (if (= *rec-mode* 0) 4 2))
                        (m (if (= n 0) 0 (min (- n 1) (ctz 64 (lognot mask)))))
                        (sites (- n (logcount (logand mask (if (>= n 64) #xFFFFFFFFFFFFFFFF (- (ash 1 n) 1)))))) (site 0))
                   (declare (type u32 n bytes m sites site) (type u64 mask))
                   (unless (= *rec-board-sites-gen* *rec-gen*) ; every block was dropped (REC-RESET)
                     (setq *rec-board-sites-gen* *rec-gen* *rec-board-sites-used* 1))
                   (when (> sites 0)
                     (let ((have (if (= (aref *rec-board-slot-gen* slot) *rec-gen*)
                                     (aref *rec-board-slot-cap* slot)
                                     0)))
                       (declare (type u8 have))
                       (cond
                         ((>= have sites)
                          ;; Reuse the sites this slot already owns in the current generation (#3979).
                          (setq site (aref *rec-board-slot-site* slot)
                                *rec-board-sites-reused* (wrap 32 (+ *rec-board-sites-reused* 1)))
                          (dotimes (i sites) (setf (aref *rec-board-sites* (+ site i)) 0)))
                         ((<= (+ *rec-board-sites-used* sites) ,(or *rec-board-sites-max* (ash 1 (rec-slot-bits))))
                          (setq site *rec-board-sites-used*
                                *rec-board-sites-used* (+ *rec-board-sites-used* sites))
                          (setf (aref *rec-board-slot-site* slot) site
                                (aref *rec-board-slot-cap* slot) (ldb (byte 8 0) sites)
                                (aref *rec-board-slot-gen* slot) *rec-gen*)
                          (dotimes (i sites) (setf (aref *rec-board-sites* (+ site i)) 0)))
                         (t
                          (setq *rec-board-sites-missed* (wrap 32 (+ *rec-board-sites-missed* 1)))))))
                   (setf (aref *rec-board-heads* (* 2 slot)) 0
                         (aref *rec-board-heads* (+ (* 2 slot) 1))
                         (logior n (ash (* n bytes) 8) (ash (* (+ m 1) bytes) 20)
                                 (if (or (= n 0) (logbitp (- n 1) mask)) 0 (ash 1 31)) (ash site 32)))
                   ,@(when (build-has :a32-cycles)
                       '((setf (aref *rec-board-idle-0* slot) *rec-idle-0* (aref *rec-board-idle-1* slot) *rec-idle-1*
                               (aref *rec-board-idle-m* slot) *rec-idle-m*))))
                 nil)
               (declaim (type u32 *rec-board-repriced*))
               (defparameter *rec-board-repriced* 0 "how often the machine's wait states changed (FETCH-COSTS-GONE)")
               (defun ,(g "FETCH-COSTS-GONE") ()
                 (setq *rec-board-repriced* (+ *rec-board-repriced* 1))
                 (dotimes (i *rec-held*) (setf (aref *rec-board-heads* (* 2 (aref *rec-held-at* i))) 0))
                 (dotimes (i *rec-board-sites-used*) (setf (aref *rec-board-sites* i) 0))
                 nil)))

         (defun rec-board-took (own end)
           "the running block ran its first OWN instructions, up to the address END: their count and trail, as their steps
            would have taken them, and what the loop's step would have counted of their fetches and is not yet"
           (declare (type u32 own end))
           ,@(if (rec-board-bus-counts-p)
                 (when (build-has :a32-cycles) `((rec-board-multipliers ,(g "*CPU*"))))
                 `((,(g "FETCH-TAKE") (wrap 32 (+ *rec-board-pc* (* *rec-board-charged* *rec-board-bytes*)))
                    (- own *rec-board-charged*) *rec-board-bytes*)
                   (setq *rec-board-charged* own)))
           (,(g "CPU-BLOCK-RAN") (wrap 32 (- end *rec-board-bytes*)) own *rec-board-bytes*)
           nil)

         (define-entry rec-board-link "rec_board_link" (cpu cell)
           "the running block ended at its normal exit, whose cell is CELL: counted (REC-BOARD-TOOK); then true when
            the run must return to the loop rather than go on to the block CELL names: the loop would act first
            (CPU-LOOP-ACTS-P), the cell names no block or one of another key than CPU's (the set, the pc), or that
            block's first run of native instructions would not start where the loop lets it (CPU-BLOCK-FITS, false
            too where the clock has reached CPU-DUE). A native instruction changes nothing that CPU-LOOP-ACTS-P
            reads (no access to the bus, of the CPSR the flags and T), and REC-BOARD-AFTER asked after every
            interpreted one but a block's last: only a block that ends in an interpreted one asks here"
           (declare (type arm cpu) (type u32 cell))
           (rec-board-took *rec-board-n* *rec-board-end*)
           (rec-board-refill *rec-board-end*)
           (setq *rec-chain-insns* (+ *rec-chain-insns* *rec-board-n*) *rec-board-done* 1)
           (if (and (= *rec-board-acts* 1) (,(g "CPU-LOOP-ACTS-P")))
               t
               (let ((to (aref *rec-cell-to* cell)))
                 (declare (type u32 to))
                 (if (or (= to 0) (/= (aref *rec-tag* (- to 1)) (wrap 64 (+ (rec-key cpu) 1))))
                     t
                     (let ((slot (- to 1)))
                       (declare (type u32 slot))
                       (not (rec-board-start slot (arm-pc cpu)
                                             (if (= (ldb (byte 1 5) (arm-cpsr cpu)) 1) 2 4))))))))

         (defun rec-board-left ()
           "the instructions a run may take through links: what is left of the run's limit (none: all)"
           (if (= ,(g "*INSN-LIMIT*") 0)
               #xFFFFFFFF
               (wrap 32 (min #xFFFFFFFF (- ,(g "*INSN-LIMIT*") ,(g "*INSNS*"))))))

         (defun ,(g "CPU-BLOCK") (c pc)
           "the block of the code at PC run on C, the first CPU -> the instructions it ran, 0 when none. The other CPUs
            of a board that has them ran just before: what they left for the loop to do (a stop, an interrupt) it does
            after one instruction, so no block starts then"
           (declare (type arm c) (type u32 pc))
           (let ((thumb (ldb (byte 1 5) (arm-cpsr c))))
             (declare (type u32 thumb))
             (if (or (and (= thumb 0) (/= (logand pc 3) 0)) (not (,(g "CODE-BLOCK-P") pc)))
                 0
                 (progn
                   (unless (= ,(g "*CODE-STORED*") 0) (rec-code-check))
                   (let* ((key (rec-key c)) (slot (rec-lookup-key pc key)) (n (aref *rec-len* slot)))
                     (declare (type u64 key) (type u32 slot n))
                     (unless (= (ash key -33) 0) (setq *rec-it-keys* 1))
                     (if (and (> n 0)
                              ,@(when (> (symbol-value (rec-board "+BOARD-CPUS+")) 1) `((not (,(g "CPU-LOOP-ACTS-P")))))
                              (rec-board-start slot pc (if (= thumb 1) 2 4)))
                         (progn
                           ;; the exit the last run returned from goes on to this block next time
                           (rec-link-after key slot n)
                           (setq *rec-chain-insns* 0)
                           (let ((ran (host-code-run-chain (aref *rec-entry* slot) c (rec-board-left))))
                             (declare (type u32 ran))
                             ;; a run that left in a block (an interpreted instruction left it): that block's share
                             (when (= *rec-board-done* 0)
                               (let* ((own (- ran *rec-chain-insns*)) (end (wrap 32 (+ *rec-board-pc* (* own *rec-board-bytes*)))))
                                 (declare (type u32 own end))
                                 (rec-board-took own end)
                                 (when (= (arm-exc c) 0) (rec-board-refill end))))
                             (rec-count-chain n ran (rec-key c))
                             (,(g "CPU-EXCEPTION") c)
                             ran))
                         (progn (rec-link-forget) 0)))))))

         ;; the loop's step again: a run with the recompiler off does not enter CPU-BLOCK at each instruction
         (defun ,(g "CPU-STEPS") (c pc)
           (declare (type arm c) (type u32 pc))
           (if (= *rec-enabled* 0)
               (,(g "CPU-STEP-ONE") c pc)
               (when (= (,(g "CPU-BLOCK") c pc) 0) (,(g "CPU-STEP-ONE") c pc)))
           nil)

         (defun ,(g "CPU-BLOCK-SAY") ()
           (when (>= ,(find-symbol "*FMT-VERBOSE*" :lib) 1)
             (host-write-string "run: code lines stored to with blocks ") (host-write-udec *rec-lines-dropped*)
             (host-write-string ", every block dropped for a store ") (host-write-udec *rec-code-resets*)
             (host-write-string " times; runs that went on through links ") (host-write-udec (rec-linked))
             (host-write-string ", cells emptied for a dropped block ") (host-write-udec *rec-unlinked*)
             (host-newline)
             (host-write-string "run: flag commits made ") (host-write-udec *rec-field-commits*)
             (host-write-string ", left out (overwritten later in their block) ") (host-write-udec *rec-field-dead*)
             (host-newline)
             (host-write-string "run: instructions emitted without their dead flags ")
             (host-write-udec *rec-contract-natives*) (host-newline)
             ,@(when (rec-board-bus-counts-p)
                 '((host-write-string "run: the blocks' cycles were asked for anew ") (host-write-udec *rec-board-repriced*)
                   (host-write-string " times, as the wait states changed") (host-newline)
                   (host-write-string "run: interpreted sites given out ") (host-write-udec (- *rec-board-sites-used* 1))
                   (host-write-string ", reused ") (host-write-udec *rec-board-sites-reused*)
                   (host-write-string ", blocks with none ") (host-write-udec *rec-board-sites-missed*)
                   (host-newline))))
           nil)))))

(define-board-block)

;; the board's links: on, the code of an exit's call of REC-BOARD-LINK, and the run through them
(defmacro define-board-links ()
  (when (rec-board "CPU-BLOCK")
    `(progn
       (defun rec-links-p () t)
       (defun rec-link-pc-only-p () nil)
       (defun rec-self-loop-guest-ok-p () nil)

       (defun rec-emit-link-guard ()
         ;; the exit's call of REC-BOARD-LINK with the state and its cell's index: true goes back to the run loop
         (rec-emit-link-guard-call (entry-address rec-board-link)))

       ;; the block at ENTRY and those its normal exits link to, within LEFT instructions; the reference follows the
       ;; cells as the exits' code does, the board asked first (REC-BOARD-LINK)
       (defhost host-code-run-chain ((entry u32) (cpu arm) (left u32)) u32
         (rec-reference-board-links entry cpu left))

       (defun rec-reference-board-links (entry cpu left)
         (declare (type u32 entry left) (type arm cpu))
         (setq *ref-chain-total* 0 *ref-chain-left* left *ref-chain-last* +code-full+ *ref-chain-native* 0)
         (let ((slot (rec-slot (rec-key cpu))))
           (declare (type u32 slot))
           (unless (= (aref *rec-entry* slot) entry)
             (error "no block at ~X has entry ~D" (arm-pc cpu) entry))
           (loop
             (let ((len (aref *rec-len* slot)) (mask (aref *rec-mask* slot)) (k 0) (early nil))
               (declare (type u32 len k) (type u64 mask))
               (loop
                 (when (or early (>= k len)) (return))
                 (let ((leave (rec-step cpu 0)))
                   (setq k (+ k 1))
                   (when (and leave (or (< k len) (not (logbitp (- k 1) mask))))
                     (setq early t))))
               (if early
                   (progn (setq *ref-chain-native* (+ *ref-chain-native*
                                                      (logcount (logand mask (- (ash 1 (- k 1)) 1)))))
                          (return (+ *ref-chain-total* k)))
                   (setq *ref-chain-native* (+ *ref-chain-native*
                                               (logcount (if (>= k 64) mask (logand mask (- (ash 1 k) 1)))))
                         *ref-chain-total* (+ *ref-chain-total* k) *ref-chain-left* (- *ref-chain-left* k)))
               (let* ((cell (aref *rec-cell* slot)) (e (aref *ref-link-entry* cell)))
                 (declare (type u32 cell e))
                 (if (and (not (rec-board-link cpu cell)) (/= e 0) (= (aref *ref-link-pc* cell) (arm-pc cpu))
                          (<= (aref *ref-link-len* cell) *ref-chain-left*))
                     (setq slot (rec-slot (rec-key cpu)))
                     (progn (setq *ref-chain-last* cell)
                            (return *ref-chain-total*))))))))
       nil)))

(define-board-links)
