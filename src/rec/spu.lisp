;;;; spu.lisp - the SPU guest's host-neutral recompiler glue (shared across x86-64, IA-32 and A64).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by src/rec/files.cmake for spux86, spui386 and spua64 (its register map first: define-auto-regmap
;;;; on x86-64, spui386m.lisp on IA-32, spua64m.lisp on A64). Its code lives in its 256 KiB local store, which
;;;; jobs, DMA, the HLE and its own stores rewrite: its blocks are kept by their words (lcode.lisp), one table
;;;; instance per local store. Every covered instruction emits native code from its host's isel plans
;;;; (rec-host-tilings: isel:spu-x86-tilings, isel:spu-i386-tilings mapped to 32-bit word leaves, or
;;;; isel:spu-a64-tilings) and its local store accesses go through the declared space (space.lisp / spacea64.lisp:
;;;; a store calls spu-mem-wrote, and a hit on a code page leaves the block); every other instruction calls its
;;;; decoded interpreter entry directly.
;;;;
;;;; (spu-rec-run cpu inst limit) is isa.spu:spu-run's contract with blocks: run until the SPU stops, halts or
;;;; blocks on a channel, or LIMIT instructions ran (a SPU blocked on a channel that became ready resumes first)
;;;; -> the number run. INST names its local store's instance. On x86-64 and A64, blocks chain across normal
;;;; exits through per-instance epoch-checked cells; on IA-32 (spui386m.lisp: :chain nil), blocks run one at a
;;;; time and use a smaller table. With *spu-rec-lockstep* 1 every block is checked against the interpreter run
;;;; from the same state: every slot compared (define-state-mirror), the block's words compared on every entry
;;;; (*lcode-check*), a difference said and counted in *spu-rec-mismatches* and the run going on from the
;;;; interpreter's state. A block that ended by a call into the machine (a channel, a stop, a halt) is checked
;;;; up to the call, against the state the call began from: what the MFC does reaches main memory, which the
;;;; check does not copy, so a second run of the call would see the first one's DMA (a putllc over the line the
;;;; first one wrote fails). They are counted in *spu-rec-calls*.

(in-package :rec)

;;; ---- its local code ---------------------------------------------------------------------------

(defun spu-rec-fetch (ls addr)
  "the instruction word at ADDR of the local store LS (big-endian)"
  (declare (type (simple-array (unsigned-byte 8) (262144)) ls) (type u32 addr))
  (logior (ash (aref ls addr) 24) (ash (aref ls (+ addr 1)) 16) (ash (aref ls (+ addr 2)) 8)
          (aref ls (+ addr 3))))

;; one table instance per local store; with the PS3's HLE in the build, its
;; SPU pool must fit (spu.lisp's SPU-MAX), or the build stops
(defmacro define-spu-local-code ()
  (let ((i386 (rec-i386-p)))
    `(define-local-code isa.spu::spu
       :machine (let ((s (and (find-package :sys.ps3.lv2) (find-symbol "SPU-MAX" :sys.ps3.lv2))))
                  (and s (boundp s) (symbol-value s)))
       :fetch spu-rec-fetch :mem-type (simple-array (unsigned-byte 8) (262144))
       :fast-bits ,(if i386 10 16) :slot-bits ,(if i386 16 18) :pool-bits ,(if i386 20 22))))

(define-spu-local-code)

;; an SPU instruction's own write into its local store (a store, the MFC's
;; DMA), through the space's write hook (defmem spu): a write that hits a
;; block of the running instance makes the block leave after it
(defun isa.spu::spu-mem-wrote (cpu addr nbytes)
  (declare (type isa.spu:spu cpu) (type u32 addr nbytes) (ignore cpu))
  (lcode-written addr nbytes))

;;; ---- the guest ---------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spu-machine-call-p (insn)
    "does INSN call into the machine (a channel: an effect of a defined
     function other than a memory write)? Read from its
     semantics, with the SPU's state readers pure (isel's GUEST-READERS).
     What such a call does may reach past the SPU's state (the MFC's DMA
     into main memory)"
    (let ((isel::*pure-fns* (isel::guest-readers 'isa.spu::spu)))
      (some (lambda (p)
              (let ((k (car p)))
                (and (consp k) (eq (car k) :effect) (symbolp (second k)) (fboundp (second k))
                     (not (member (symbol-name (second k)) '("SMEM-WRITE" "WMEM-WRITE" "MEM-WRITE")
                                  :test #'string=)))))
            (isel::guest-writes insn (isel::guest-assumptions insn)))))

  (defun spu-ends-block-p (insn)
    "does INSN end a block: it writes npc (DEFCONTROL) or the status
     (DEFEXCEPTIONS' place: a stop, a halt, which the run loop reads), or it
     calls into the machine (spu-machine-call-p)?"
    (or (spu-machine-call-p insn)
        (let ((ends (list (getf (find-control 'isa.spu::spu) :npc)
                          (core::exct-place (find-exceptions 'isa.spu::spu))))
              (isel::*pure-fns* (isel::guest-readers 'isa.spu::spu)))
          (some (lambda (p) (and (consp (car p)) (eq (caar p) :place) (member (second (car p)) ends :test #'equal)))
                (isel::guest-writes insn (isel::guest-assumptions insn))))))

  (defun spu-no-chain-p (insn)
    "does INSN write a channel (spu-chan-write)? Only channels that can alter the decrementer,
     unmask or raise an event, or drain the MFC queue (0, 1, 2, 7, 21, 26) disable chaining;
     pure state-slot writes (MFC_LSA..TagID, WrTagMask, WrTagUpdate, WrSRR0, mailboxes) chain"
    (let ((isel::*pure-fns* (isel::guest-readers 'isa.spu::spu)))
      (when (some (lambda (p)
                    (let ((k (car p)))
                      (and (consp k) (eq (car k) :effect) (symbolp (second k))
                           (string= (symbol-name (second k)) "SPU-CHAN-WRITE"))))
                  (isel::guest-writes insn (isel::guest-assumptions insn)))
        `(case (ldb (byte 7 7) insn)
           ((,isa.spu::+spu-rdeventstat+ ,isa.spu::+spu-wreventmask+ ,isa.spu::+spu-wreventack+
             ,isa.spu::+spu-wrdec+ ,isa.spu::+mfc-cmd+ ,isa.spu::+mfc-wrliststallack+) t)
           (t nil)))))

  (defun spu-hook-p (insn)
    "no SPU instruction calls the HLE's hooks"
    (declare (ignore insn))
    nil)

  (defun spu-i386-word-form (x)
    "X, a part of an isel variant, with its word leaves and targets in
     gen.lisp's terms: (:reg n) (n a word's number, not a field) is
     (:word n), (:gpr-then n) is (:word-then n)"
    (cond ((atom x) x)
          ((and (eq (car x) :reg) (consp (cdr x)) (not (symbolp (second x)))) (list :word (second x)))
          ((eq (car x) :gpr-then) (list :word-then (second x)))
          (t (cons (spu-i386-word-form (car x)) (spu-i386-word-form (cdr x))))))

  (defun spu-rec-plans ()
    "isel's SPU tiling plans for the active recompiler host, mapping IA-32 32-bit word leaves/targets"
    (let ((plans (rec-host-tilings 'isa.spu::spu)))
      (if (rec-i386-p)
          (mapcar (lambda (x) (cons (car x) (mapcar #'spu-i386-word-form (cdr x)))) plans)
          plans))))

;;; ---- lockstep ----------------------------------------------------------------------------------

(declaim (type u8 *spu-rec-enabled* *spu-rec-lockstep*)
         (type u64 *spu-rec-checked* *spu-rec-mismatches* *spu-rec-calls*)
         (type u8 *spu-rec-pre-taken*) (type u32 *spu-rec-pre-word* *spu-rec-pre-index*)
         (type isa.spu:spu *spu-rec-ref* *spu-rec-pre*))
(defparameter *spu-rec-enabled* 1 "0: SPUs run interpreted")
(defparameter *spu-rec-lockstep* 0 "1: every block checked against the interpreter (spu-rec-set-lockstep)")

(defun spu-rec-set-lockstep (v)
  "lockstep on (V 1) or off, the table's compare on every entry with it: set
   before any SPU runs, so the run loops of several threads only read them"
  (declare (type u8 v))
  (setq *spu-rec-lockstep* v *lcode-check* v)
  nil)
(defparameter *spu-rec-checked* 0 "blocks checked against the interpreter")
(defparameter *spu-rec-mismatches* 0 "blocks whose state differed from the interpreter's")
(defparameter *spu-rec-calls* 0
  "of the blocks checked, those that ended by a call into the machine: checked up to the call")
(defparameter *spu-rec-ref* (isa.spu:make-spu) "the interpreter's state, in lockstep")
(defparameter *spu-rec-pre* (isa.spu:make-spu) "lockstep: the block's state as its call into the machine began")
(defparameter *spu-rec-pre-taken* 0 "1: the block ran a call into the machine, *spu-rec-pre* its state then")
(defparameter *spu-rec-pre-word* 0 "the word the call's entry was given")
(defparameter *spu-rec-pre-index* 0 "the instruction whose entry the call was")

(define-state-mirror spu-mirror-copy spu-mirror-same isa.spu:spu
  ;; the write filter's pages (defmem spu): the run loop's, which an interpreter alone keeps none of; the
  ;; recompiler's spill area
  :unchecked (code-pages written-pages wanted-pages rec-spill))

(defmacro spu-step-body (fn)
  "one SPU instruction (its function FN) as spu-step runs it, the decoding
   done, its count left to the run loop: true when the block must be left
   (the SPU stopped, halted or blocks, it went elsewhere than the next
   instruction, or it wrote into a block of its own). In lockstep, a call
   into the machine keeps the state it began from (spu-rec-check)"
  (let* ((c (find-control 'isa.spu::spu)) (aw (getf c :addr-width)) (ib (getf c :insn-bytes))
         (i (find fn (isa-insn-list 'isa.spu::spu) :key #'insn-fn :test #'equal))
         (call (and i (spu-machine-call-p i))))
    `(with-isa (isa.spu::spu)
       (let ((pc (isa.spu:spu-pc cpu)))
         ,@(when call
             `((unless (= *spu-rec-lockstep* 0)
                 (spu-mirror-copy *spu-rec-pre* cpu)
                 ;; npc is dead here: step-begin below writes it from pc
                 ;; before the instruction runs. Native code leaves it as
                 ;; the block found it; the interpreter, between two
                 ;; instructions, holds it equal to pc (step-end)
                 (setf (isa.spu:spu-npc *spu-rec-pre*) (isa.spu:spu-pc *spu-rec-pre*))
                 (setq *spu-rec-pre-taken* 1 *spu-rec-pre-word* insn *spu-rec-pre-index* ,(insn-index i)))))
         (step-begin)
         (,fn cpu insn)
         (step-end)
         (or (not (logtest (isa.spu:spu-status cpu) isa.spu::+spu-running+))
             (/= (isa.spu:spu-pc cpu) (wrap ,aw (+ pc ,ib)))
             (/= (host-lcode-leave) 0))))))

;; a word that is no instruction: executed (an invalid one halts the SPU)
(define-entry spu-rec-step "spu_rec_step" (cpu insn)
  (declare (type isa.spu:spu cpu) (type u32 insn))
  (spu-step-body isa.spu:spu-execute))

;; its local store in recompiled code: (:smem form) operands and the write
;; hook after a native store (space.lisp / spacea64.lisp)
(define-rec-space isa.spu::spu)

(defmacro define-spu-rec-guest ()
  (let ((chain (not (rec-i386-p))))
    `(progn
       ,@(when chain
           ;; lockstep hook called right before a native machine defcall (channels)
           `((define-entry spu-rec-pre-call "spu_rec_pre_call" (cpu insn)
               (declare (type isa.spu:spu cpu) (type u32 insn))
               (unless (= *spu-rec-lockstep* 0)
                 (spu-mirror-copy *spu-rec-pre* cpu)
                 (setf (isa.spu:spu-npc *spu-rec-pre*) (isa.spu:spu-pc *spu-rec-pre*))
                 (setq *spu-rec-pre-taken* 1 *spu-rec-pre-word* insn *spu-rec-pre-index* (isa.spu:spu-decode insn)))
               nil)))
       (define-rec-guest :spu :isa isa.spu::spu :prefix spu-rec :table :local :decode isa.spu:spu-decode
         :fetch spu-rec-fetch :plans (spu-rec-plans) :ends-block-p spu-ends-block-p :hook-p spu-hook-p
         :step spu-step-body :step-default spu-rec-step :chain ,chain
         ,@(when chain
             '(:no-chain-p spu-no-chain-p
               :call-hook spu-rec-pre-call
               :call-hook-if (/= *spu-rec-lockstep* 0)))))))

(define-spu-rec-guest)

;;; ---- running blocks -----------------------------------------------------------------------------

;; a block of SPU code: uint32_t (*)(spu *cpu, uint8_t *mem) -> the
;; instructions run; the reference interprets the block's words with the
;; block's exit rules, for a Lisp that runs no machine code
(defhost host-code-run-spu ((entry u32) (cpu isa.spu:spu)) u32
  (spu-rec-reference-run entry cpu))

(defun spu-rec-reference-run (entry cpu)
  (let* ((ls (isa.spu:spu-ls cpu)) (pc (isa.spu:spu-pc cpu))
         (slot (lcode-find (host-lcode-unit) ls pc)) (len (aref *lcode-len* slot)) (n 0))
    (unless (= (aref *lcode-entry* slot) entry)
      (error "no SPU block at ~X has entry ~D" pc entry))
    (loop
      (when (>= n len) (return n))
      (setq n (+ n 1))
      (when (spu-rec-step cpu (spu-rec-fetch ls (isa.spu:spu-pc cpu))) (return n)))))

(defun spu-rec-check (cpu k)
  "lockstep: the interpreter runs the K instructions the block ran from the
   state before it; any slot that differs is said and counted, and the run
   goes on from the interpreter's state. A block that ended by a call into
   the machine is checked up to the call: the interpreter runs the
   instructions before it and is compared with the state the call began
   from (*spu-rec-pre*, its npc the pc: dead at an instruction's entry,
   spu-step-body), and the call's entry and word with the word there;
   the call ran once, the interpreter's own function, since what it does
   may reach main memory, which a second run would see changed (a putllc
   over the line the first one wrote fails)"
  (declare (type isa.spu:spu cpu) (type u32 k))
  (let* ((inst (host-lcode-unit)) (call (= *spu-rec-pre-taken* 1))
         (pc (isa.spu:spu-pc *spu-rec-ref*))
         (word (if call (spu-rec-fetch (isa.spu:spu-ls *spu-rec-pre*) (isa.spu:spu-pc *spu-rec-pre*)) 0))
         (same-call (or (not call)
                        (and (= *spu-rec-pre-word* word) (= *spu-rec-pre-index* (isa.spu:spu-decode word))))))
    (declare (type u32 pc word))
    ;; the interpreter's own writes are not the run's: no epoch moves for them
    (host-lcode-arm +lcode-none+)
    (setq *spu-rec-pre-taken* 0)
    (dotimes (j (if call (- k 1) k)) (isa.spu:spu-step *spu-rec-ref*))
    (host-lcode-arm inst)
    (setq *spu-rec-checked* (wrap 64 (+ *spu-rec-checked* 1)))
    (when call
      (setq *spu-rec-calls* (wrap 64 (+ *spu-rec-calls* 1)))
      ;; the block's count is the run loop's, added after it: the K - 1 before the call
      (setf (isa.spu:spu-insn-count *spu-rec-pre*) (wrap 64 (+ (isa.spu:spu-insn-count *spu-rec-pre*) (- k 1)))))
    (unless same-call
      (host-write-string "lockstep: the call at ") (host-write-hex (isa.spu:spu-pc *spu-rec-pre*) 5)
      (host-write-string " ran instruction ") (host-write-udec *spu-rec-pre-index*)
      (host-write-string " with word ") (host-write-hex *spu-rec-pre-word* 8)
      (host-write-string "; the word there is ") (host-write-hex word 8)
      (host-write-string ", instruction ") (host-write-udec (isa.spu:spu-decode word)) (host-newline))
    (unless (and same-call (spu-mirror-same (if call *spu-rec-pre* cpu) *spu-rec-ref*))
      (host-write-string "lockstep: SPU ") (host-write-udec inst)
      (host-write-string ", the block at ") (host-write-hex pc 5)
      (host-write-string ", ") (host-write-udec k) (host-write-string " instructions")
      (when call (host-write-string ", up to its call"))
      (host-newline)
      (setq *spu-rec-mismatches* (wrap 64 (+ *spu-rec-mismatches* 1)))
      ;; after a call the run keeps its own state: the call happened
      (unless call (spu-mirror-copy cpu *spu-rec-ref*))
      (lcode-bump inst)))
  nil)

(defmacro define-spu-run ()
  (let ((chain (not (rec-i386-p))))
    `(progn
       ,@(if chain
             `(;; the blocks' links (hosts.lisp): the block at ENTRY and those its normal exits link to, within LEFT
               ;; instructions, through the cells of the instance the run named (host-code-chain-ctx) whose target
               ;; block's pages are stamped no later than the epoch the cell was filled in; the reference follows
               ;; them as the exits' code does
               (defhost host-code-run-chain-spu ((entry u32) (cpu isa.spu:spu) (left u32)) u32
                 (spu-rec-reference-chain entry cpu left))

               (declaim (type u8 *spu-ref-normal*))
               (defparameter *spu-ref-normal* 0 "reference only: the last block ended normally (its exit may link)")

               (defun spu-rec-reference-block (slot cpu)
                 "the block in SLOT run by the interpreter -> its instructions; *spu-ref-normal* 1 when it ended
                  normally: every instruction the interpreter stood in for went on to the next one"
                 (let ((len (aref *lcode-len* slot)) (mask (aref *lcode-mask* slot)) (ls (isa.spu:spu-ls cpu)) (n 0))
                   (setq *spu-ref-normal* 1)
                   (loop
                     (when (>= n len) (return n))
                     (let ((leave (spu-rec-step cpu (spu-rec-fetch ls (isa.spu:spu-pc cpu)))))
                       (setq n (+ n 1))
                       (when (and leave (not (logbitp (- n 1) mask)))
                         (setq *spu-ref-normal* 0)
                         (return n))))))

               (defun spu-rec-reference-chain (entry cpu left)
                 (setq *ref-chain-total* 0 *ref-chain-left* left *ref-chain-last* +code-full+ *ref-chain-native* 0)
                 (let* ((inst (host-lcode-unit)) (ls (isa.spu:spu-ls cpu)) (slot (lcode-find inst ls (isa.spu:spu-pc cpu))))
                   (unless (= (aref *lcode-entry* slot) entry)
                     (error "no SPU block at ~X has entry ~D" (isa.spu:spu-pc cpu) entry))
                   (loop
                     (let* ((mask (aref *lcode-mask* slot)) (n (spu-rec-reference-block slot cpu))
                            (native (logcount (if (>= n 64) mask (logand mask (- (ash 1 n) 1))))))
                       (when (= *spu-ref-normal* 0)
                         (setq *ref-chain-native* (+ *ref-chain-native* native))
                         (return (+ *ref-chain-total* n)))
                       (setq *ref-chain-total* (+ *ref-chain-total* n) *ref-chain-left* (- *ref-chain-left* n)
                             *ref-chain-native* (+ *ref-chain-native* native))
                       (if (= (aref *lcode-cell* slot) +code-full+)
                           (return *ref-chain-total*)
                           (let* ((cell (+ (aref *lcode-cell* slot) (* 2 *ref-chain-inst*)))
                                  (pc (isa.spu:spu-pc cpu))
                                  (base (* *ref-chain-inst* 64))
                                  (c (if (and (/= (aref *ref-link-entry* cell) 0) (/= (aref *ref-link-pc* cell) pc))
                                         (+ cell 1)
                                         cell))
                                  (e (aref *ref-link-entry* c))
                                  (le (aref *ref-link-epoch* c))
                                  (pages (aref *ref-link-pages* c))
                                  (p0 (logand pages #xFF))
                                  (p1 (ash pages -8)))
                             (if (and (/= e 0)
                                      (= (aref *ref-link-pc* c) pc)
                                      (<= (aref *lcode-stamp* (+ base p0)) le)
                                      (<= (aref *lcode-stamp* (+ base p1)) le)
                                      (<= (aref *ref-link-len* c) *ref-chain-left*))
                                 (progn
                                   (setq slot (lcode-find inst ls pc))
                                   (unless (= (aref *lcode-entry* slot) (- e 1))
                                     (error "the SPU link at ~X names entry ~D, the block there has ~D" pc (- e 1)
                                            (aref *lcode-entry* slot))))
                                 (progn (setq *ref-chain-last* c)
                                        (return *ref-chain-total*)))))))))

               (defun spu-rec-link-pending (inst pc slot)
                 "the run at PC (its block in SLOT) follows the exit the last run returned from: that exit's cell,
                  the instance's own, names this block with the instance's epoch now, unless a drop came in between
                  (host-rec-pending-cell, this host thread's; SPU has no HLE hooks)"
                 (declare (type u32 inst pc slot))
                 (let ((cell (host-rec-pending-cell)))
                   (when (and (/= cell +code-full+) (= pc (host-rec-pending-pc)) (= (host-rec-pending-gen) *rec-gen*))
                     (let* ((len (aref *lcode-len* slot))
                            (end (+ pc (- (* +lcode-insn-bytes+ len) 1)))
                            (p0 (ash (logand pc +lcode-addr-mask+) (- +lcode-page-shift+)))
                            (p1 (ash (logand end +lcode-addr-mask+) (- +lcode-page-shift+))))
                       (declare (type u32 len end p0 p1))
                       (host-code-link-own cell (aref *lcode-entry* slot) pc len (aref *lcode-epoch* inst)
                                           (logior p0 (ash p1 8))))))
                 (host-rec-pending-set +code-full+ 0 0)
                 nil)

               (defun spu-rec-chain-budget (cpu len avail)
                 "instruction budget for a chain starting with a block of LEN instructions within AVAIL
                  (pure read of CPU state; never mutates event-stat or dec-tb):
                  - when an unmasked event is already pending (so ie is 0 after spu-take-interrupt), run a
                    single block so a bie/irete enabling ie returns at once;
                  - when the decrementer event TM is unmasked and running, cap the chain at the remaining
                    ticks before underflow (at least LEN) so TM cannot underflow silently inside a chain;
                  - otherwise chain up to AVAIL even when ie = 1 (event/decrementer/MFC-drain wrch blocks never
                    chain, and no other chained instruction can raise or unmask an event)"
                 (declare (type isa.spu:spu cpu) (type u32 len) (type u64 avail))
                 (let ((cap (min avail #xFFFFFFFF))
                       (mask (isa.spu:spu-event-mask cpu)))
                   (declare (type u32 cap mask))
                   (cond
                     ((/= (logand (isa.spu:spu-event-stat cpu) mask) 0) len)
                     ((and (logtest mask isa.spu:+spu-event-tm+) (= (isa.spu:spu-dec-frozen cpu) 0))
                      (let ((rem (wrap 64 (- (isa.spu:spu-dec cpu)
                                             (wrap 64 (- (isa.spu:spu-timebase cpu) (isa.spu:spu-dec-tb cpu)))))))
                        (declare (type u64 rem))
                        (if (/= (ash rem -32) 0)
                            len
                            (let ((until (if (>= rem #xFFFFFFFE) #xFFFFFFFF (+ (wrap 32 rem) 1))))
                              (declare (type u32 until))
                              (min cap (max len until))))))
                     (t cap)))))
             `((defun spu-rec-native-of (slot k)
                 "of the first K instructions of the block in SLOT, the native ones"
                 (declare (type u32 slot k))
                 (let ((mask (aref *lcode-mask* slot)))
                   (logcount (if (>= k 64) mask (logand mask (- (ash 1 k) 1))))))))

       (defun spu-rec-run (cpu inst limit)
         "isa.spu:spu-run's contract with recompiled blocks, INST its local store's instance"
         (declare (type isa.spu:spu cpu) (type u32 inst) (type u64 limit))
         (isa.spu:spu-resume cpu)
         (host-lcode-arm inst)
         ,@(when chain
             ;; a link is filled by the thread that runs its instance: none carries over from another slice
             '((host-rec-pending-set +code-full+ 0 0)))
         (let ((ran 0) (ls (isa.spu:spu-ls cpu)))
           (declare (type u64 ran))
           (loop while (and (logtest (isa.spu:spu-status cpu) isa.spu::+spu-running+) (< ran limit)) do
             ;; an interrupt is taken between two blocks: every branch and every
             ;; channel instruction ends one (spu-ends-block-p)
             (when (= (isa.spu:spu-ie cpu) 1) (isa.spu:spu-take-interrupt cpu))
             (let* ((pc (isa.spu:spu-pc cpu))
                    (slot (spu-rec-lookup inst ls pc))
                    (len (aref *lcode-len* slot)))
               ;; the stores' write filter reads the instance's code pages from the state (defmem spu): a
               ;; copy of the table's, made after every lookup, which is where they grow
               (setf (isa.spu:spu-code-pages cpu) (aref *lcode-pages* inst))
               (if (<= len (- limit ran))
                   (progn
                     (when (= *spu-rec-lockstep* 1) (spu-mirror-copy *spu-rec-ref* cpu))
                     (let ((k ,(if chain
                                   '(progn
                                      (spu-rec-link-pending inst pc slot)
                                      (host-code-chain-ctx inst *lcode-stamp*)
                                      ;; the block and those its exits link to (hosts.lisp), counted as one entry:
                                      ;; spu-rec-chain-budget allows chaining even with interrupts enabled when no event
                                      ;; is pending (capping at decrementer underflow when TM is unmasked)
                                      (host-code-run-chain-spu (aref *lcode-entry* slot) cpu
                                                                (spu-rec-chain-budget cpu len (- limit ran))))
                                   '(host-code-run-spu (aref *lcode-entry* slot) cpu))))
                       (declare (type u32 k))
                       (host-rec-count-add +lcode-count-entered+ 1)
                       (host-rec-count-add +lcode-count-ran+ k)
                       (host-rec-count-add +lcode-count-ran-native+
                                           ,(if chain '(host-code-chain-native) '(spu-rec-native-of slot k)))
                       ,@(when chain
                           '((when (> k len) (host-rec-count-add +lcode-count-linked+ 1))
                             ;; in lockstep, do not link past a block that ran a machine call: spu-rec-check checks up to the
                             ;; call and must not re-run an earlier call through a chain
                             (host-rec-pending-set (if (and (= *spu-rec-lockstep* 1) (= *spu-rec-pre-taken* 1))
                                                       +code-full+ (host-code-last-cell))
                                                   (isa.spu:spu-pc cpu) *rec-gen*)))
                       (setf (isa.spu:spu-insn-count cpu) (wrap 64 (+ (isa.spu:spu-insn-count cpu) k)))
                       (host-lcode-leave-set 0)
                       (when (= *spu-rec-lockstep* 1) (spu-rec-check cpu k))
                       (setq ran (+ ran k))))
                   ;; less budget than the block: the interpreter, up to the budget
                   ;; (the block at each next address reaches as far: none fits)
                   (let ((n 0))
                     (declare (type u32 n))
                     (loop
                       (let ((p0 (isa.spu:spu-pc cpu)))
                         (isa.spu:spu-step cpu)
                         (setq n (+ n 1) ran (+ ran 1))
                         (when (or (>= n len) (>= ran limit) (/= (host-lcode-leave) 0)
                                   (not (logtest (isa.spu:spu-status cpu) isa.spu::+spu-running+))
                                   (/= (isa.spu:spu-pc cpu) (logand (+ p0 +lcode-insn-bytes+) +lcode-addr-mask+)))
                           (return))))
                     (host-lcode-leave-set 0)))))
           ;; the pages the stores wrote go back to the table's (place.lisp prices them)
           (setf (aref *lcode-touched* inst) (logior (aref *lcode-touched* inst) (isa.spu:spu-written-pages cpu))
                 (isa.spu:spu-written-pages cpu) 0)
           (host-lcode-arm +lcode-none+)
           ran)))))

(define-spu-run)

;;; ---- the PS3 HLE's SPU pool, when it is in the build (spu.lisp) -----------------------------

;; its slice runs the slot's SPU through blocks, and its writes into a
;; slot's local store are told to the table
(defmacro define-spu-hle-hooks ()
  (let ((slice (and (find-package :sys.ps3.lv2) (find-symbol "SPU-EXEC-SLICE" :sys.ps3.lv2)))
        (changed (and (find-package :sys.ps3.lv2) (find-symbol "SPU-LS-CHANGED" :sys.ps3.lv2))))
    `(progn
       ,@(when (and slice (fboundp slice))
           `((defun ,slice (slot cpu budget)
               (declare (type u32 slot) (type isa.spu:spu cpu) (type u64 budget))
               (if (= *spu-rec-enabled* 0)
                   (isa.spu:spu-run cpu budget)
                   (spu-rec-run cpu slot budget)))))
       ,@(when (and changed (fboundp changed))
           `((defun ,changed (slot addr nbytes)
               (declare (type u32 slot addr nbytes))
               (lcode-wrote slot addr nbytes)
               nil))))))

(define-spu-hle-hooks)

;;; ---- a build with no PPU glue on IA-32 ---------------------------------------------------------

;; the PS3's entry (src/sys/ps3/recglue.lisp) sets the PPU's switch,
;; *rec-enabled*, which the PPU's glue defines. A build whose PPU has no
;; glue runs it in its interpreter; the switch is then this one, which
;; nothing reads (the test vehicle of docs/run.md's PS3 on MS-DOS)
(defmacro define-spu-i386-ppu-switch ()
  (when (and (rec-i386-p) (not (boundp '*rec-enabled*)))
    '(defparameter *rec-enabled* 0 "the PPU's switch: no PPU glue in the build, so the PPU is interpreted")))

(define-spu-i386-ppu-switch)
