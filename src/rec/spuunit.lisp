;;;; spuunit.lisp - a machine's unit (core/unit.lisp) written for one of the Cell's SPUs, by a kit while it runs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The unit is the one that the machine declares (DEFUNIT); a kit has one. What is of the unit here is derived:
;;;;
;;;;   its instructions       each DEFINSN's plans and the forms of its accesses; what ends a job is one with neither, or whose
;;;;                          effect is no plain word of a device's
;;;;   where they are         :CODE, whose first word is the one at pc 0: how many there are, and the program's own sizes with them
;;;;   the memory of a job    :MEMORY, the local store's first bytes
;;;;   the registers' words   :REGISTERS and their DEFDEVREGs (UNIT-WORDS), behind the state on its page
;;;;   the state of a job     what the instructions name, and the places of DEFCONTROL (SPU-UNIT-SLOTS)
;;;;   where all that lies    from the size of each (SPU-UNIT-JOBS-GIVEN's section)
;;;;
;;;; Which register of the SPU's holds what is spumap.lisp's. The unit has branches with one delay slot, and a code and a memory
;;;; that the local store has whole.
;;;;
;;;; (spu-unit-write pc to room) -> bytes, entry, words: the block of the WORDS words of the code at PC, written in guest memory
;;;; from TO on and at most ROOM bytes. Without a block bytes and entry are 0, and so are words when none starts there that
;;;; this file can write; with words, it was ROOM that was too little. It ends before a branch, an access to a device that does
;;;; more than read or keep a word, and any instruction with no form here. The code is read when it is written: a caller that keeps a
;;;; block keeps it by its words, and only those of the block count. PC is no delay slot's.
;;;;
;;;; What is written is for +SPU-PROGRAM+ of the local store, to be entered at ENTRY, and keeps to genspu.lisp's contract: the memory
;;;; at 0, the state from +SPU-STATE+, the caller's line at +SPU-LINE+ with `left` in its first word, the way back in r0,
;;;; r1 a multiple of 16 and kept. Where `left` is less than the block's instructions nothing runs: reason
;;;; +SPU-STOP-LEFT+, count 0. Else the state is written back, its pc behind the block: reason +SPU-STOP-CALLER+, and
;;;; the count is the block's instructions. It may change every register but r1, those that the SPU's ABI has a called
;;;; function keep among them.
;;;;
;;;; The emitters are gen.lisp's, from the pair's plans on the host :spu (src/isel/cellvec.lisp), and spurungen.lisp's
;;;; from the forms of the accesses.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spu-unit-name ()
    "the unit that is written here: the one declared"
    (if *units* (first (first *units*)) (error "an SPU runs a unit of the machine's, and none is declared (DEFUNIT)")))
  (defun spu-unit-has (key) (unit-get (spu-unit-name) key))
  (setq *spu-guest* (spu-unit-has :isa))

  (defconstant +spu-unit-code-bytes+ (second (spu-unit-has :code)))
  (defconstant +spu-unit-code-words+ (floor +spu-unit-code-bytes+ 4))
  (defconstant +spu-unit-code-mask+ (- +spu-unit-code-bytes+ 4))
  (defparameter *spu-unit-registers* (unit-words (spu-unit-name)) "((function (number [mask]) ...) ...): UNIT-WORDS")

  (defun spu-unit-model-p (form) "a form over the models of the unit's ISA, T or none" (or (null form) (let ((core::*isa-context* *spu-guest*)) (core::static-value form nil))))
  (defun spu-unit-misfit ()
    "why the unit declared cannot be written here, nil when it can: what the code below takes for granted of it"
    (let ((c (find-control (spu-unit-has :isa))) (memory (spu-unit-has :memory)) (window (+ +spu-window-mask+ 1)))
      (cond ((rest *units*) (format nil "an SPU runs one unit of a kit's, and declared are ~{~A~^, ~}" (mapcar #'first *units*)))
            ((not (and (eql (getf c :delay) 1) (eql (getf c :insn-bytes) 4))) "its branches have not one delay slot, or its instructions not 4 bytes")
            ((and (getf c :load-delay) (spu-unit-model-p (getf (getf c :load-delay) :when))) "its loads have a delay slot")
            ((or (rest memory) (/= (second (first memory)) window))
             (format nil "its :memory is ~{~D~^ and ~} bytes, and its accesses are written for one of ~D (+SPU-WINDOW-MASK+)" (mapcar #'second memory) window)))))
  (let ((why (spu-unit-misfit))) (when why (error "the unit ~A cannot be written for an SPU: ~A" (spu-unit-name) why)))

  (defun spu-unit-place (name)
    "-> where the state has the file or register NAME, and the bytes from one element to the next. One narrower than its slot
     is the slot's last bytes, the state's machine being big-endian, as many as an access to it takes (REC-SLOT-BYTES)"
    (multiple-value-bind (at wide) (spu-slot (core::rf-slot (spu-guest-file (list name))))
      (values (- (+ at wide) (find (ceiling (spu-guest-bits (list name)) 8) '(1 2 4 8 16) :test #'<=) +spu-state+) wide))))

;;; ---- the state of a job ------------------------------------------------------------------------------------------
;;; Each register file that an instruction names, and what DEFCONTROL has between two instructions. A file
;;; that an instruction names which goes to a device or ends the unit's run goes with every job; the others stay on the state's
;;; page until an instruction of the caller's names one of them (SPU-UNIT-KEPT-P), or the run ends.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spu-unit-names (insn)
    "the register files that INSN names, and whether it goes with every job"
    (let ((names nil) (files (core::find-regs *spu-guest*)) (writes (isel::guest-writes insn (isel::guest-assumptions insn))))
      (if (eq writes :unknown)
          (values files t)
          (labels ((note (f) (when f (pushnew f names)))
                   (walk (x)
                     (cond ((consp x)
                            (case (car x)
                              (:reg (note (find :gpr files :key #'core::rf-role)))
                              (:rf (note (core::regs-file *spu-guest* (second x)))))
                            (walk (car x)) (walk (cdr x)))
                           ((and x (symbolp x)) (note (find x files :key #'core::rf-slot))))))
            (walk writes)
            (values names (find-if (lambda (w) (and (consp (car w)) (eq (caar w) :effect) (or (eq (cadar w) 'raise) (member (cadar w) (first (spu-unit-has :registers))))))
                                   writes))))))

  (defun spu-unit-slots ()
    "((accessor offset bytes elements kind) ...) in the state's order, ELEMENTS nil for a single one; KIND :job goes with every job, :kept
     stays on the page until it is named, :flag is the caller's alone, which no program reads or writes, and :next goes with a job but
     is nobody's between two instructions"
    (let ((all nil) (job nil) (c (find-control *spu-guest*)) (out nil))
      (dolist (i (isa-insn-list *spu-guest*))
        (multiple-value-bind (names own) (spu-unit-names i) (setq all (union names all)) (when own (setq job (union names job)))))
      (flet ((slot (accessor n kind)
               (multiple-value-bind (at bytes) (spu-slot accessor) (push (list accessor (- at +spu-state+) bytes n kind) out)))
             (accessor (place) (car place)))
        (dolist (f all) (slot (core::rf-slot f) (core::rf-count f) (if (member f job) :job :kept)))
        (loop for (key kind) in '((:pc :job) (:npc :job) (:nnpc :next) (:taken :flag))
              do (when (getf c key) (slot (accessor (getf c key)) nil kind)))
        (destructuring-bind (&key flag taken-only taken kind target ((:when kinds)) &allow-other-keys) (getf c :delay-state)
          (when flag (slot (accessor flag) nil :flag))
          (when (and taken taken-only (spu-unit-model-p taken-only)) (slot (accessor taken) nil :flag))
          (when (and kind kinds (spu-unit-model-p kinds)) (slot (accessor kind) nil :flag) (slot (accessor target) nil :flag))))
      (sort out #'< :key #'second)))
  (defparameter *spu-unit-slots* (spu-unit-slots))

  ;; the state's page: the slots, the values that have no register (as many as a plan may ask for), the devices' words. The caller's
  ;; line, whose place every program has the same (+SPU-LINE+), ends it
  (defconstant +spu-unit-spill+ (* 16 (ceiling (loop for (nil at bytes n) in *spu-unit-slots* maximize (+ at (* bytes (or n 1)))) 16)))
  (defconstant +spu-unit-registers+ (+ +spu-unit-spill+ (* 16 (rec-gen-spill-slots))))
  (defun spu-unit-registers-end ()
    (+ +spu-unit-registers+ (* 4 (+ 1 (reduce #'max (mapcan (lambda (f) (mapcar #'first (rest f))) (unit-words (spu-unit-name))) :initial-value -1)))))

  (defun spu-unit-reached ()
    "((from . to) ...): what of the state's page the instructions read or write, the registers' words, and the caller's line"
    (append (loop for (nil at bytes n kind) in *spu-unit-slots* unless (eq kind :flag) collect (cons at (+ at (* bytes (or n 1)))))
            (list (cons +spu-unit-registers+ (spu-unit-registers-end))
                  (cons (- +spu-line+ +spu-state+) (+ (- +spu-line+ +spu-state+) 16))))))

(defmacro spu-unit-kept-p (word)
  "may the instruction WORD name a register file that stays on the state's page? By the bits that every instruction of the unit is told by"
  (let* ((insns (isa-insn-list *spu-guest*)) (mask (reduce #'logand (mapcar #'insn-mask insns))) (kept (loop for (accessor nil nil nil kind) in *spu-unit-slots* when (eq kind :kept) collect accessor)))
    `(case (logand ,word ,mask)
       (,(sort (remove-duplicates (loop for i in insns when (some (lambda (f) (member (core::rf-slot f) kept)) (spu-unit-names i)) collect (logand (insn-match i) mask))) #'<) t)
       (t nil))))

;;; ---- the instructions ---------------------------------------------------------------------------------------

;; the guest's glue, as far as a straight block asks for it
(defmacro rec-state-off (slot) (values (spu-unit-place slot)))
(defmacro rec-state-width (slot) (spu-guest-bits (list slot)))
(defmacro rec-file-off (file n) (multiple-value-bind (at step) (spu-unit-place file) `(+ ,at (* ,step ,n))))
(defmacro rec-file-width (file) (spu-guest-bits (list file)))
(defmacro spu-unit-pc (key) (- (spu-slot (car (getf (find-control *spu-guest*) key))) +spu-state+))
;; the slot's start: REC-GPR-OFF adds where the register's own bytes lie in it (SPU-UNIT-PLACE has that already)
(defmacro spu-unit-gpr-base () (- (values (spu-slot (core::rf-slot (spu-guest-file (list (spu-guest-gprs)))))) +spu-state+))
(defmacro spu-unit-gpr-bytes () (find (ceiling (spu-guest-bits (list (spu-guest-gprs))) 8) '(1 2 4 8 16) :test #'<=))
(defmacro spu-unit-gpr-stride () (nth-value 1 (spu-unit-place (spu-guest-gprs))))
(defmacro code-pc (pc) "the guest's PC as the code has it: a word's place" `(logand ,pc +spu-unit-code-mask+))
(defmacro spu-unit-code-at () (first (spu-unit-has :code)))
(defmacro code-word (pc) "and the word's number" `(ash (code-pc ,pc) -2))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *spu-unit-pair* nil "SPU-UNIT-PAIR's answer")
  (defun spu-unit-pair (isa)
    "the plans of ISA on the SPU, ((name variant ...) ...), searched once; those refused are said"
    (or *spu-unit-pair*
        (setq *spu-unit-pair*
              (if *spu-unit-prove*
                  (multiple-value-bind (plans refused) (isel::guest-plans isa (isel::isel-host :spu) :names *spu-unit-names*)
                    (format t "~(~A~) on the SPU: ~D instructions with proved plans; refused, whole or in part: ~{~(~A~)~^ ~}~%" (core::isa-key isa) (length plans) (mapcar #'first refused))
                    plans)
                  (isel::guest-search isa (isel::isel-host :spu) :names *spu-unit-names* :why t :seeds (isel::guest-seeds isa)
                                      :failed (lambda (name why) (list name :refused why)))))))
  (defvar *spu-unit-plain* nil "the instructions of plans alone that have an emitter"))

(defmacro define-spu-unit-plans (&aux (isa *spu-guest*))
  "an emitter for each instruction of ISA that is no branch, has a plan that fits, and writes something or by its
   description nothing at all (VNOP): what only calls a function of the machine is the caller's"
  (let ((out nil))
    (dolist (r (spu-unit-pair isa))
      (let ((vs (and (not (eq (second r) :refused)) (remove-if-not #'consp (rest r)))) (isel::*prove-isa* isa))
        (when (and (or (some #'third vs) (null (isel::guest-writes (find-insn isa (first r)) nil))) (some #'variant-fits-p vs)
                   (notany (lambda (v) (some (lambda (w) (member (car (car w)) '(:branch :jump-reg))) (third v))) vs))
          (push (first r) *spu-unit-plain*)
          (push (gen-emitter (intern (format nil "SPU-UNIT/~A" (symbol-name (first r))) :rec) (find-insn isa (first r)) vs) out))))
    `(progn ,@(reverse out))))
(define-spu-unit-plans)

(defmacro define-spu-unit-branches (&aux (isa *spu-guest*))
  "the branches of ISA, whose plans have a goal: (spu-unit-branch insn emit), their emitter, which leaves the condition or
   a register's target in a register that is kept over the delay slot; (spu-unit-branch-kind insn), 0 no branch, 1 always
   to (spu-unit-branch-target insn), 2 on the condition, 3 to where the register says; (spu-unit-links-p insn), does it
   leave an address in a register beside that, the one that a return comes back to"
  (let ((defs nil) (emits nil) (kinds nil) (targets nil) (links nil))
    (dolist (r (spu-unit-pair isa))
      (let* ((vs (and (not (eq (second r) :refused)) (remove-if-not #'consp (rest r)))) (insn (find-insn isa (first r))) (fn (intern (format nil "SPU-UNIT-BRANCH/~A" (symbol-name (first r))) :rec))
             (isel::*prove-isa* isa) (goal (find-if (lambda (w) (member (car (car w)) '(:branch :jump-reg))) (third (first vs)))))
        (when goal
          (let ((is `(= (logand insn ,(insn-mask insn)) ,(insn-match insn)))
                (always (equal (cdr goal) '(:leaf 1))))
            ;; the goal's value is one that is kept, and gen.lisp writes it as any other
            (push (gen-emitter fn insn (mapcar (lambda (v) (list (first v) (second v) (mapcar (lambda (w) (if (member (car (car w)) '(:branch :jump-reg)) (cons '(:keep 0) (cdr w)) w)) (third v)) (fourth v))) vs)) defs)
            (push `(,is (,fn insn emit)) emits)
            (push `(,is ,(cond ((eq (car (car goal)) :jump-reg) 3) (always 1) (t 2))) kinds)
            (when (some (lambda (v) (find :gpr (third v) :key #'caar)) vs) (push is links))
            (when (eq (car (car goal)) :branch)
              (push `(,is (let ((isel::pc *rec-insn-pc*) ,@(loop for (f pos width) in (insn-fields insn) collect `(,f (ldb (byte ,width ,pos) insn))))
                            (declare (type u64 isel::pc) (ignorable isel::pc ,@(mapcar #'first (insn-fields insn))))
                            (code-pc (wrap 32 ,(second (car goal))))))
                    targets))))))
    `(progn ,@(reverse defs)
            (defun spu-unit-branch (insn emit) (declare (type u32 insn)) (cond ,@emits (t nil)))
            (defun spu-unit-branch-kind (insn) (declare (type u32 insn)) (cond ,@kinds (t 0)))
            (defun spu-unit-branch-target (insn) (declare (type u32 insn)) (cond ,@targets (t 0)))
            (defun spu-unit-links-p (insn) (declare (type u32 insn)) (or ,@links nil)))))
(define-spu-unit-branches)
(defmacro define-spu-unit-steps () `(define-rec-spu-steps spu-unit ,*spu-guest*))
(define-spu-unit-steps)

;;; ---- who runs them ----------------------------------------------------------------------------------------------
;;; The local store: a job's memory at 0, the state's page and the programs from +SPU-PROGRAM+ on (genspu.lisp) up to the shuffle
;;; tables; behind those the program that takes the jobs, and at the end what is its own. Here, as the tables are known now

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +spu-unit-entry+ (+ +spu-program+ +spu-unit-code-bytes+))
  (defun spu-unit-jobs-given (at own &aux (memory (first (spu-unit-has :memory))) (state `(,+spu-state+ state (:ranges ,@(spu-unit-reached)))))
    "the jobs (DEFINE-SPU-JOBS) for a program at AT with its own 512 bytes at OWN. COPY brings code or tables to the local store:
     from, how many bytes, to. RUN brings the memory and the state, enters the program, says that it begins to write, and takes back
     the state and, where the unit writes it, the memory"
    `(:at ,at :own ,own :given (data state line) :wait :line :queue line :mark (line 128)
      :kinds ((copy (:get (:word 3) (:word 1) (:word 2)))
              (run ,@(when (member :read (cddr memory)) `((:get 0 data ,(second memory)))) (:get ,@state) (:enter ,+spu-unit-entry+)
                   (:begin (line 256)) ,@(when (member :write (cddr memory)) `((:put 0 data ,(second memory)))) (:put ,@state))
              (end (:leave #x102)))))
  (defun spu-unit-below (at bytes) "the last line of 128 bytes from which there are BYTES up to AT" (* 128 (floor (- at bytes) 128)))
  (defconstant +spu-unit-jobs-own+ (spu-unit-below (getf (core::costm-props (core::find-cost-model 'isa.spu:cell-spu)) :local-store-bytes) 512))
  ;; the program is as long wherever it lies
  (defconstant +spu-unit-jobs+ (spu-unit-below +spu-unit-jobs-own+ (* 4 (length (spu-jobs-words (spu-unit-jobs-given +spu-program+ +spu-unit-jobs-own+))))))
  (defconstant +spu-unit-tables+ (spu-unit-below +spu-unit-jobs+ +rec-spu-table-bytes+))
  (defun spu-unit-crowded ()
    "what of the unit declared has no room in these places, nil when all has"
    (let ((code (second (spu-unit-has :code))) (end (spu-unit-registers-end)))
      ;; the table of the code's addresses, and at least 64 KiB for what is written of it
      (cond ((> (+ +spu-program+ code 65536) +spu-unit-tables+) (format nil "its :code of ~D bytes leaves less than 64 KiB of the local store for what is written of it" code))
            ((> end (- +spu-line+ +spu-state+)) (format nil "its state and registers end at ~X of their page, behind the caller's line at ~X" end (- +spu-line+ +spu-state+))))))
  (let ((why (spu-unit-crowded))) (when why (error "the unit ~A cannot be written for an SPU: ~A" (spu-unit-name) why))))

(defmacro define-spu-unit-jobs () `(define-spu-jobs spu-unit-jobs ,@(spu-unit-jobs-given +spu-unit-jobs+ +spu-unit-jobs-own+)))
(define-spu-unit-jobs)

;;; ---- the instructions that reach devices, and blocks ---------------------------------------------------------------

;; the caller fills the words of *SPU-UNIT-REGISTERS* before a run, and takes those that are written back after it, of which a write
;; keeps the bits of MASK. Every other access does something, or changes by itself as a clock, and is the caller's
(defmacro define-spu-unit-registers (&aux (isa *spu-guest*))
  "the emitters of ISA's instructions that call a function of *SPU-UNIT-REGISTERS*, for its numbers alone"
  (let ((defs nil))
    (dolist (i (isa-insn-list isa))
      (let ((writes (isel::guest-writes i (isel::guest-assumptions i))))
        (loop for (f . numbers) in *spu-unit-registers*
              do (let ((call (cdr (assoc (list :effect f) writes :test #'equal))) (to (find-if (lambda (w) (and (consp (car w)) (eq (caar w) :reg))) writes)) (fn (intern (format nil "SPU-UNIT/~A" (symbol-name (insn-name i))) :rec)))
                   (when call
                     (push (insn-name i) *spu-unit-plain*)
                     (push `(defun ,fn (insn emit)
                              (declare (type u32 insn))
                              (let ,(loop for (field pos width) in (insn-fields i) collect `(,field (ldb (byte ,width ,pos) insn)))
                                (declare (ignorable ,@(mapcar #'first (insn-fields i))))
                                (let ((n ,(second call)) (g ,(if to (second (car to)) (second (spu-subform :reg (third call))))))
                                  (declare (type u32 n g))
                                  (cond ((not (logbitp n ,(loop for (k) in numbers sum (ash 1 k)))) nil)
                                        (emit
                                         (rec-begin-insn)
                                         ,(if to
                                              `(when (/= g 0)
                                                 (let ((r (rec-gpr-want g)))
                                                   (declare (type u8 r))
                                                   (when (= r +no-reg+) (setq r (rec-temp)))
                                                   (rec-spu-ctx 4 1 r (+ +spu-unit-registers+ (* 4 n)))
                                                   (rec-gpr-out g r)))
                                              `(let ((r (rec-temp)))
                                                 (declare (type u8 r))
                                                 (rec-mov-imm r (case n ,@(loop for (k mask) in numbers collect (list k mask)) (t 0)))
                                                 (rec-spu (spuw and :rt r :ra r :rb (rec-gpr-in g)))
                                                 (rec-spu-ctx 4 0 r (+ +spu-unit-registers+ (* 4 n)))))
                                         t)
                                        (t (rec-need-temps 2) (rec-count g) t)))))
                           defs))))))
    `(progn ,@(reverse defs))))
(define-spu-unit-registers)

(defmacro define-spu-unit-native (&aux (isa *spu-guest*))
  "(spu-unit-native insn emit): the emitter of the word INSN, nil when it has none or that takes it not"
  `(defun spu-unit-native (insn emit)
     (declare (type u32 insn))
     (cond ,@(loop for i in (isa-insn-list isa) for fn = (find (format nil "SPU-UNIT/~A" (symbol-name (insn-name i))) (append (mapcar (lambda (n) (intern (format nil "SPU-UNIT/~A" (symbol-name n)) :rec)) *spu-unit-plain*) *spu-unit-steps*)
                                                               :key #'symbol-name :test #'string=)
                   when fn collect `((= (logand insn ,(insn-mask i)) ,(insn-match i)) (,fn insn emit)))
           (t nil))))
(define-spu-unit-native)

(defmacro define-spu-unit-goes-on (&aux (isa *spu-guest*))
  "(spu-unit-goes-on-p insn): does the instruction after INSN run next, whoever runs INSN: it is no branch and raises nothing"
  `(defun spu-unit-goes-on-p (insn)
     (declare (type u32 insn))
     (and (= (spu-unit-branch-kind insn) 0)
          (not (or ,@(loop for i in (isa-insn-list isa)
                           when (assoc '(:effect raise) (isel::guest-writes i (isel::guest-assumptions i)) :test #'equal)
                             collect `(= (logand insn ,(insn-mask i)) ,(insn-match i))))))))
(define-spu-unit-goes-on)

;;; ---- a block ------------------------------------------------------------------------------------------------

(defconstant +spu-unit-most+ 48 "the instructions of a block")

(defun spu-unit-start ()
  (setq *rec-counting* 1 *rec-temps-max* 0 *rec-blk-feats* 0 *rec-blk-start-pc* 0 *rec-reserved* 0 *rec-gpr-base* (spu-unit-gpr-base) *rec-gpr-bytes* (spu-unit-gpr-bytes) *rec-gpr-stride* (spu-unit-gpr-stride) *rec-spill-base* +spu-unit-spill+ *rec-pc-at* #xFF0 *rec-npc-at* #xFF4
        *rec-spu-at* +spu-program+)
  (dotimes (g *rec-gprs-held*) (setf (aref *rec-uses* g) 0 (aref *rec-gpr-first* g) 0))
  (rec-vbegin-block)
  nil)

(defmacro spu-unit-line (word) `(+ (- +spu-line+ +spu-state+) (* 4 ,word)))

(defun spu-unit-word (pc)
  "the code's word at PC"
  (declare (type u32 pc))
  (mem-read 32 (+ (spu-unit-code-at) (code-pc pc))))

(defun spu-unit-put (off v)
  "the state's or the line's word at OFF = V, through a temporary: no value of the guest is in one here"
  (declare (type u32 off v))
  (let ((r (aref *rec-scratch* 0)))
    (declare (type u8 r))
    (rec-mov-imm r v)
    (rec-spu-ctx 4 0 r off))
  nil)

(defun spu-unit-answer (reason ran)
  "why it stopped and how many ran, and back"
  (declare (type u32 reason ran))
  (spu-unit-put (spu-unit-line 1) reason)
  (spu-unit-put (spu-unit-line 2) ran)
  (rec-spu (spuw bi :ra 0))
  nil)

(defun spu-unit-write (pc to room)
  "-> the bytes written at TO, the address to start at, and the words of the code that it is made of (the head of this file)"
  (declare (type u32 pc to room))
  (let ((n 0) (first (code-pc pc)) (short 0))
    (declare (type u32 n first short))
    (spu-unit-start)
    (loop
      (when (or (>= n +spu-unit-most+) (>= (+ first (* 4 n)) +spu-unit-code-bytes+)) (return))
      (setq *rec-insn-pc* (+ first (* 4 n)) *rec-insn-index* n)
      (unless (spu-unit-native (spu-unit-word (+ first (* 4 n))) nil) (return))
      (setq n (+ n 1)))
    (when (= n 0) (return-from spu-unit-write (values 0 0 0)))
    (setq *rec-pos* 0 *rec-dirty* 0 *rec-npool* 0 *rec-nfix* 0 *rec-spu-ntable* 0)
    ;; is that much left?
    (rec-spu (spuw lqa :rt +spu-own0+ :i16 (ash +spu-line+ -2)))
    (rec-mov-imm +spu-own1+ n)
    (rec-spu (spuw cgt :rt +spu-own1+ :ra +spu-own1+ :rb +spu-own0+))
    (setq short *rec-pos*)
    (rec-spu (spuw brnz :rt +spu-own1+ :i16 0))
    (rec-choose-hot)
    (rec-load-hot-entry)
    (dotimes (i n)
      (setq *rec-insn-pc* (+ first (* 4 i)) *rec-insn-index* i)
      (spu-unit-native (spu-unit-word (+ first (* 4 i))) t))
    (rec-flush-dirty)
    ;; as a step leaves them: the two after the pc are the instruction after it
    (let ((next (code-pc (+ first (* 4 n)))))
      (declare (type u32 next))
      (spu-unit-put (spu-unit-pc :pc) next)
      (spu-unit-put (spu-unit-pc :npc) (code-pc (+ next 4)))
      (spu-unit-put (spu-unit-pc :nnpc) (code-pc (+ next 4))))
    (spu-unit-answer +spu-stop-caller+ n)
    ;; too little: the branch at SHORT comes here
    (rec-pool-patch short *rec-pos* 0)
    (spu-unit-answer +spu-stop-left+ 0)
    (rec-pool-flush)
    (rec-spu-tables-flush)
    (rec-pool-pad)
    (when (> *rec-pos* room) (return-from spu-unit-write (values 0 0 n)))
    (dotimes (i (ash *rec-pos* -2))
      (let ((w 0))
        (declare (type u32 w))
        (dotimes (k 4) (setq w (logior (wrap 32 (ash w 8)) (aref *rec-code* (+ (* 4 i) k)))))
        (mem-write 32 (+ to (* 4 i)) w)))
    (values *rec-pos* +spu-program+ n)))

;;; ---- a program --------------------------------------------------------------------------------------------------
;;;
;;; One content of the code as one program, which grows where the unit goes. It is a piece of guest memory that the caller
;;; gives, at least +SPU-UNIT-HEAD+ bytes and what follows:
;;;
;;;   0      the words of the head: +SPU-UNIT-USED+ ... below; then a bit for each word of the code that the program was made
;;;          from, and one for each 8 bytes of the state that it reaches
;;;   +SPU-UNIT-WORDS+  the code's words, right where that bit is set
;;;   +SPU-UNIT-HEAD+   the image of the local store from +SPU-PROGRAM+ on: the table of where each word of the guest's code is written,
;;;          0 for none, then the code, up to the address that the word +SPU-UNIT-USED+ has
;;;
;;; The program holds as long as each of its words is in the code (SPU-UNIT-HOLDS-P). It runs with all shuffle tables at
;;; +SPU-UNIT-TABLES+ of the local store (SPU-UNIT-TABLES), which are the same for every program, and is entered at
;;; +SPU-UNIT-ENTRY+ wherever the state's pc is. It returns as a block does, for one reason more: +SPU-STOP-NO-CODE+,
;;; nothing is written for the pc yet, and SPU-UNIT-PIECE writes it.
;;;
;;; The hand-over: the way in begins with SYNC, so that nothing which the SPU fetched before the caller's last transfer
;;; is run. A caller has only to be done with the transfer before it enters; that is no one's habit to keep.
;;;
;;; Each block takes its instructions off what is left before it does anything, and where that is too few puts them back
;;; and stops at its begin: so the unit stops at the same instruction whoever runs it, the caller doing the rest.
;;; A branch and its slot are one unit. What runs is what was given less what is left.
;;;
;;; Where the program is full, a pc may stay without code: the caller then makes its steps until there is some again
;;; (SPU-UNIT-CODE), or an instruction is its own anyway.
;;;
;;; A block runs whole or not at all. Where too few are left the caller makes the steps, and is then in the middle of a
;;; block (SPU-UNIT-INSIDE-P): it goes on until it is not, a block's length at most. A piece from there would be the rest of
;;; that block once more, for each instruction where a turn may end. Only where the program itself has jumped into the
;;; middle of a block, reason +SPU-STOP-NO-CODE+ after some instructions, is a piece from there one that comes back.

(defconstant +spu-unit-used+ 0)      ; the local store address behind the code
(defconstant +spu-unit-room+ 4)      ; the local store address that it may reach
(defconstant +spu-unit-pieces+ 8)    ; how often it grew
(defconstant +spu-unit-blocks+ 12)
(defconstant +spu-unit-insns+ 16)    ; the guest's instructions in its blocks
(defconstant +spu-unit-loads+ 20)    ; quadwords of the state that its code loads, and stores: registers kept over blocks
(defconstant +spu-unit-stores+ 24)   ; would take one load and one store for each that is reached (+SPU-UNIT-REACHED+)
(defconstant +spu-unit-full+ 28)     ; blocks left out for want of room
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +spu-unit-made-of+ 64)
  (defconstant +spu-unit-reached+ (+ +spu-unit-made-of+ (* 4 (ceiling +spu-unit-code-words+ 32))))
  (defconstant +spu-unit-words+ (+ +spu-unit-reached+ 64))
  (defconstant +spu-unit-head+ (* 16 (ceiling (+ +spu-unit-words+ +spu-unit-code-bytes+) 16))))

;; registers of the SPU's that the program holds from its way in on; no map gives them a role
(defconstant +spu-unit-left+ 100)
(defconstant +spu-unit-given+ 101)
(defconstant +spu-unit-pc+ 102)
(defconstant +spu-unit-reason+ 103)
(defconstant +spu-unit-t0+ 104)
(defconstant +spu-unit-t1+ 105)

(declaim (type u32 *spu-unit-nfix* *spu-unit-p* *spu-unit-dispatch* *spu-unit-stop*))
(defmacro define-spu-unit-lists ()
  `(progn
     (declaim (type (simple-array u8 (,+spu-unit-code-words+)) *spu-unit-leader*) (type (simple-array u32 (,(* 4 +spu-unit-code-words+))) *spu-unit-fix*))
     (defparameter *spu-unit-leader* (make-array ,+spu-unit-code-words+ :element-type '(unsigned-byte 8) :initial-element 0)
       "of each word of the code in the piece being written: 1 a block begins here, 2 and what follows it is known")
     (defparameter *spu-unit-fix* (make-array ,(* 4 +spu-unit-code-words+) :element-type '(unsigned-byte 32) :initial-element 0)
       "the piece's branches to places of the guest's: the branch's local store address, the place; two at most for a word")))
(define-spu-unit-lists)
(defparameter *spu-unit-nfix* 0)
(defparameter *spu-unit-p* 0 "the program being written")
(defparameter *spu-unit-dispatch* 0 "the local store address of the way to the code for the pc in its register")
(defparameter *spu-unit-stop* 0 "of the way out, the pc and the reason in theirs")

(defmacro spu-unit-head (at) `(mem-read 32 (+ *spu-unit-p* ,at)))
(defun spu-unit-head-set (at v) (declare (type u32 at v)) (mem-write 32 (+ *spu-unit-p* at) v) nil)
(defun spu-unit-head-add (at v) (declare (type u32 at v)) (spu-unit-head-set at (wrap 32 (+ (spu-unit-head at) v))))
(defun spu-unit-image (ls) "where the program has the local store's address LS" (declare (type u32 ls)) (wrap 32 (+ *spu-unit-p* +spu-unit-head+ (- ls +spu-program+))))
(defun spu-unit-code (pc) "the address of what is written for the code's word at PC, 0: none" (declare (type u32 pc)) (mem-read 32 (spu-unit-image (+ +spu-program+ (code-pc pc)))))

(defun spu-unit-made-of (pc)
  "the program is made of the code's word at PC"
  (declare (type u32 pc))
  (let* ((k (code-word pc)) (at (+ +spu-unit-made-of+ (* 4 (ash k -5)))))
    (declare (type u32 k at))
    (spu-unit-head-set at (logior (spu-unit-head at) (wrap 32 (ash 1 (logand k 31)))))
    (spu-unit-head-set (+ +spu-unit-words+ (* 4 k)) (spu-unit-word pc)))
  nil)

(defun spu-unit-inside-p (program pc)
  "is PC in PROGRAM only as a part of a block that begins before it, or the caller's instruction at its end"
  (declare (type u32 program pc))
  (setq *spu-unit-p* program)
  (let ((i (code-word pc)))
    (and (= (spu-unit-code pc) 0) (logbitp (logand i 31) (spu-unit-head (+ +spu-unit-made-of+ (* 4 (ash i -5))))))))

(defun spu-unit-holds-p (program)
  "is each word that PROGRAM was made of in the code as it was"
  (declare (type u32 program))
  (setq *spu-unit-p* program)
  (dotimes (i (ceiling +spu-unit-code-words+ 32) t)
    (let ((bits (spu-unit-head (+ +spu-unit-made-of+ (* 4 i)))))
      (declare (type u32 bits))
      (when (/= bits 0)
        (dotimes (b 32)
          (when (and (logbitp b bits) (/= (spu-unit-head (+ +spu-unit-words+ (* 128 i) (* 4 b))) (spu-unit-word (+ (* 128 i) (* 4 b)))))
            (return-from spu-unit-holds-p nil)))))))

(defun spu-unit-tables (to)
  "the shuffle tables, for +SPU-UNIT-TABLES+ of the local store, to guest memory at TO -> their bytes"
  (declare (type u32 to))
  (dotimes (i (ash (length *rec-spu-tables*) -2))
    (let ((w 0))
      (declare (type u32 w))
      (dotimes (k 4) (setq w (logior (wrap 32 (ash w 8)) (aref *rec-spu-tables* (+ (* 4 i) k)))))
      (mem-write 32 (+ to (* 4 i)) w)))
  (length *rec-spu-tables*))

;;; ---- writing at the program's end

(defun spu-unit-here () "the local store address of the next instruction" (wrap 32 (+ *rec-spu-at* *rec-pos*)))
(defmacro spu-unit-to (ls) "the field of a relative branch from here to LS" `(logand (ash (- (the (signed-byte 32) ,ls) (the (signed-byte 32) (spu-unit-here))) -2) #xFFFF))

(defun spu-unit-open ()
  "code comes, at the program's end"
  (setq *rec-pos* 0 *rec-dirty* 0 *rec-npool* 0 *rec-nfix* 0 *rec-spu-ntable* 0 *rec-spu-at* (spu-unit-head +spu-unit-used+))
  nil)

(defun spu-unit-close ()
  "it stands: a multiple of 16 bytes goes to the program's end"
  (rec-pool-pad)
  (dotimes (i (ash *rec-pos* -2))
    (let ((w 0))
      (declare (type u32 w))
      (dotimes (k 4) (setq w (logior (wrap 32 (ash w 8)) (aref *rec-code* (+ (* 4 i) k)))))
      (mem-write 32 (spu-unit-image (+ *rec-spu-at* (* 4 i))) w)))
  (spu-unit-head-set +spu-unit-used+ (spu-unit-here))
  nil)

(defun spu-unit-go (pc)
  "a branch to the code for PC, or with a register's number in the high half on its not being 0; told where at the piece's end"
  (declare (type u32 pc))
  (let ((r (ash pc -16)))
    (declare (type u32 r))
    (setf (aref *spu-unit-fix* (* 2 *spu-unit-nfix*)) (spu-unit-here) (aref *spu-unit-fix* (+ (* 2 *spu-unit-nfix*) 1)) (code-pc pc))
    (setq *spu-unit-nfix* (+ *spu-unit-nfix* 1))
    (rec-spu (if (= r 0) (spuw br :i16 0) (spuw brnz :rt r :i16 0))))
  nil)

(defun spu-unit-leave-at (pc reason)
  "out, the guest's next instruction at PC, for REASON"
  (declare (type u32 pc reason))
  (rec-spu (spuw ila :rt +spu-unit-pc+ :i18 (code-pc pc)))
  (rec-spu (spuw il :rt +spu-unit-reason+ :i16 reason))
  (rec-spu (spuw br :i16 (spu-unit-to *spu-unit-stop*)))
  nil)

(defun spu-unit-begin (program)
  "PROGRAM is the one being written"
  (declare (type u32 program))
  (setq *spu-unit-p* program *spu-unit-stop* +spu-unit-entry+ *spu-unit-dispatch* 0)
  nil)

(defun spu-unit-ways ()
  "the ways out, to the code for a pc, and in: the program's first code"
  ;; in, at +SPU-UNIT-ENTRY+: a branch, as what it goes to is behind the others
  (spu-unit-open)
  (rec-spu (spuw sync))
  (let ((in *rec-pos*) (none 0))
    (declare (type u32 in none))
    (rec-spu (spuw br :i16 0))
    ;; out
    (setq *spu-unit-stop* (spu-unit-here))
    (rec-spu-ctx 4 0 +spu-unit-pc+ (spu-unit-pc :pc))
    ;; as a step leaves them: the two after the pc are the instruction after it
    (rec-spu (spuw ai :rt +spu-unit-t0+ :ra +spu-unit-pc+ :i10 4))
    (rec-mov-imm +spu-unit-t1+ +spu-unit-code-mask+)
    (rec-spu (spuw and :rt +spu-unit-t0+ :ra +spu-unit-t0+ :rb +spu-unit-t1+))
    (rec-spu-ctx 4 0 +spu-unit-t0+ (spu-unit-pc :npc))
    (rec-spu-ctx 4 0 +spu-unit-t0+ (spu-unit-pc :nnpc))
    (rec-spu-ctx 4 0 +spu-unit-reason+ (spu-unit-line 1))
    (rec-spu (spuw sf :rt +spu-unit-t0+ :ra +spu-unit-left+ :rb +spu-unit-given+))
    (rec-spu-ctx 4 0 +spu-unit-t0+ (spu-unit-line 2))
    (rec-spu (spuw bi :ra 0))
    ;; in: what is left, and the pc
    (let ((w (logior (spuw br :i16 0) (ash (logand (ash (- *rec-pos* in) -2) #xFFFF) 7))))
      (declare (type u32 w))
      (dotimes (k 4) (setf (aref *rec-code* (+ in k)) (ldb (byte 8 (- 24 (* 8 k))) w))))
    (rec-spu-ctx 4 1 +spu-unit-left+ (spu-unit-line 0))
    (rec-mov +spu-unit-given+ +spu-unit-left+)
    (rec-spu-ctx 4 1 +spu-unit-pc+ (spu-unit-pc :pc))
    ;; to the code for the pc
    (setq *spu-unit-dispatch* (spu-unit-here))
    (rec-mov-imm +spu-unit-t1+ +spu-unit-code-mask+)
    (rec-spu (spuw and :rt +spu-unit-pc+ :ra +spu-unit-pc+ :rb +spu-unit-t1+))
    (rec-mov-imm +spu-unit-t0+ +spu-program+)
    (rec-spu (spuw lqx :rt +spu-unit-t1+ :ra +spu-unit-t0+ :rb +spu-unit-pc+))
    (rec-spu (spuw rotqby :rt +spu-unit-t1+ :ra +spu-unit-t1+ :rb +spu-unit-pc+))
    (setq none *rec-pos*)
    (rec-spu (spuw brz :rt +spu-unit-t1+ :i16 2))
    (rec-spu (spuw bi :ra +spu-unit-t1+))
    (rec-spu (spuw il :rt +spu-unit-reason+ :i16 +spu-stop-no-code+))
    (rec-spu (spuw br :i16 (spu-unit-to *spu-unit-stop*))))
  (spu-unit-close)
  nil)

(defun spu-unit-program (at room)
  "an empty program at AT, in ROOM bytes of guest memory -> 1, or 0 when that is too little"
  (declare (type u32 at room))
  (when (< room (+ +spu-unit-head+ 8192)) (return-from spu-unit-program 0))
  (spu-unit-begin at)
  (dotimes (i (ash (+ +spu-unit-head+ +spu-unit-code-bytes+) -2)) (mem-write 32 (+ at (* 4 i)) 0))
  (spu-unit-head-set +spu-unit-used+ +spu-unit-entry+)
  (spu-unit-head-set +spu-unit-room+ (min +spu-unit-tables+ (+ +spu-program+ (- room +spu-unit-head+))))
  (spu-unit-start)
  (spu-unit-ways)
  ;; where they are, for the pieces that follow
  (spu-unit-head-set 32 *spu-unit-dispatch*)
  (spu-unit-head-set 36 *spu-unit-stop*)
  1)

;;; ---- a piece

(defun spu-unit-at (pc)
  "what is at PC: 0 one for the caller, 1 an instruction, else a branch with a slot that can be written: SPU-UNIT-BRANCH-KIND's + 1"
  (declare (type u32 pc))
  (let* ((w (spu-unit-word pc)) (kind 0))
    (declare (type u32 w kind))
    (setq *rec-insn-pc* (code-pc pc) kind (spu-unit-branch-kind w))
    (cond ((= kind 0) (if (spu-unit-native w nil) 1 0))
          ((not (spu-unit-branch w nil)) 0)
          (t (let ((slot (spu-unit-word (+ pc 4))))
               (declare (type u32 slot))
               (setq *rec-insn-pc* (code-pc (+ pc 4)))
               (if (and (= (spu-unit-branch-kind slot) 0) (spu-unit-native slot nil)) (+ kind 1) 0))))))

(defun spu-unit-scan (pc)
  "the piece from PC on: where blocks begin, along what runs next and along the branches"
  (declare (type u32 pc))
  (dotimes (i +spu-unit-code-words+) (setf (aref *spu-unit-leader* i) 0))
  (setf (aref *spu-unit-leader* (code-word pc)) 1)
  (let ((again t))
    (loop
      (setq again nil)
      (dotimes (i +spu-unit-code-words+)
        (when (= (aref *spu-unit-leader* i) 1)
          (setf (aref *spu-unit-leader* i) 2)
          (when (= (spu-unit-code (* 4 i)) 0)
            (setq again t)
            (let ((at (* 4 i)) (n 0))
              (declare (type u32 at n))
              (loop
                (let ((u (spu-unit-at at)))
                  (declare (type u32 u))
                  (when (= u 0)
                    ;; the caller's: it comes back behind it
                    (when (spu-unit-goes-on-p (spu-unit-word at)) (spu-unit-leads (+ at 4)))
                    (return))
                  (when (> u 1)
                    (let ((w (spu-unit-word at)))
                      (declare (type u32 w))
                      (setq *rec-insn-pc* at)
                      (when (< u 4) (spu-unit-leads (spu-unit-branch-target w)))
                      ;; behind it: where a condition does not hold, and where a call comes back to
                      (when (or (= u 3) (spu-unit-links-p w)) (spu-unit-leads (+ at 8))))
                    (return))
                  (setq at (code-pc (+ at 4)) n (+ n 1))
                  (when (spu-unit-begins-p at) (return))
                  ;; one that is long is two
                  (when (>= n (- +spu-unit-most+ 2)) (spu-unit-leads at) (return))))))))
      (unless again (return))))
  nil)

(defun spu-unit-begins-p (pc)
  "does a block begin at PC, in this piece or in the program so far"
  (declare (type u32 pc))
  (or (/= (aref *spu-unit-leader* (code-word pc)) 0) (/= (spu-unit-code pc) 0)))

(defun spu-unit-leads (pc)
  (declare (type u32 pc))
  (let ((i (code-word pc))) (when (= (aref *spu-unit-leader* i) 0) (setf (aref *spu-unit-leader* i) 1)))
  nil)

(defun spu-unit-block (pc)
  "the block at PC to the program's end -> 1, or 0 when there is no room"
  (declare (type u32 pc))
  (let ((at pc) (n 0) (unit 0) (plain 0) (short 0) (kept 0) (branches *spu-unit-nfix*))
    (declare (type u32 at n unit plain short kept branches))
    (spu-unit-start)
    (setq *rec-spu-loads* 0 *rec-spu-stores* 0)
    (loop
      (setq *rec-insn-index* n unit (spu-unit-at at))
      (when (/= unit 1) (return))
      (setq n (+ n 1) at (code-pc (+ at 4)))
      (when (or (spu-unit-begins-p at) (>= n (- +spu-unit-most+ 2))) (return)))
    (setq plain n)
    (when (> unit 1) (setq n (+ n 2)))
    ;; caller-only leader: do not install a 0-insn exit stub in the dispatch table so spu-has-p
    ;; skips it on the PPU without submitting a wasted SPU job (branches reaching it exit in spu-unit-tie)
    (when (= n 0) (return-from spu-unit-block 1))
    (spu-unit-open)
    (when (> n 0)
      (rec-spu (spuw ai :rt +spu-unit-left+ :ra +spu-unit-left+ :i10 (- 1024 n)))
      (rec-spu (spuw cgti :rt +spu-unit-t0+ :ra +spu-unit-left+ :i10 1023))
      (setq short *rec-pos*)
      (rec-spu (spuw brz :rt +spu-unit-t0+ :i16 0))
      (rec-choose-hot)
      (rec-load-hot-entry)
      (dotimes (i plain)
        (setq *rec-insn-pc* (code-pc (+ pc (* 4 i))) *rec-insn-index* i)
        (spu-unit-native (spu-unit-word *rec-insn-pc*) t))
      (when (> unit 1)
        (setq *rec-insn-pc* at *rec-insn-index* plain)
        (spu-unit-branch (spu-unit-word at) t)
        (setq kept (aref *rec-kept* 0) *rec-insn-pc* (code-pc (+ at 4)) *rec-insn-index* (+ plain 1))
        (spu-unit-native (spu-unit-word *rec-insn-pc*) t))
      (setq *rec-reserved* 0)
      (rec-flush-dirty))
    (case unit
      (0 (spu-unit-leave-at at +spu-stop-caller+))
      (1 (spu-unit-go at))
      (2 (setq *rec-insn-pc* at) (spu-unit-go (spu-unit-branch-target (spu-unit-word at))))
      (3 (setq *rec-insn-pc* at)
         (spu-unit-go (logior (ash kept 16) (spu-unit-branch-target (spu-unit-word at))))
         (spu-unit-go (code-pc (+ at 8))))
      (t (rec-mov +spu-unit-pc+ kept)
         (rec-spu (spuw br :i16 (spu-unit-to *spu-unit-dispatch*)))))
    (when (> n 0)
      ;; too few are left: they go back, and nothing has happened
      (rec-pool-patch short *rec-pos* 0)
      (rec-spu (spuw ai :rt +spu-unit-left+ :ra +spu-unit-left+ :i10 n))
      (spu-unit-leave-at pc +spu-stop-left+))
    (rec-pool-flush)
    ;; 16 bytes for each branch of the piece that may need a way of its own, and those behind this block
    (when (> (+ (spu-unit-here) 64 (* 16 (+ *spu-unit-nfix* 2))) (spu-unit-head +spu-unit-room+))
      (setq *spu-unit-nfix* branches)
      (return-from spu-unit-block 0))
    (mem-write 32 (spu-unit-image (+ +spu-program+ pc)) *rec-spu-at*)
    (spu-unit-close)
    (dotimes (i (+ n (if (= unit 0) 1 0))) (spu-unit-made-of (+ pc (* 4 i))))
    ;; (a branch that is the caller's may be so for its slot)
    (when (and (= unit 0) (/= (spu-unit-branch-kind (spu-unit-word at)) 0)) (spu-unit-made-of (+ at 4)))
    (spu-unit-head-add +spu-unit-blocks+ 1) (spu-unit-head-add +spu-unit-insns+ n)
    (spu-unit-head-add +spu-unit-loads+ *rec-spu-loads*) (spu-unit-head-add +spu-unit-stores+ *rec-spu-stores*)
    1))

(defun spu-unit-tie ()
  "each branch of the piece to its code, or where there is none to a way that asks the table when it runs"
  (dotimes (i *spu-unit-nfix*)
    (let* ((from (aref *spu-unit-fix* (* 2 i))) (pc (aref *spu-unit-fix* (+ (* 2 i) 1))) (to (spu-unit-code pc)))
      (declare (type u32 from pc to))
      (when (= to 0)
        (let ((caller (= (spu-unit-at pc) 0)))
          (spu-unit-open)
          (setq to *rec-spu-at*)
          (if caller
              (progn
                (spu-unit-leave-at pc +spu-stop-caller+)
                (spu-unit-made-of pc)
                (when (/= (spu-unit-branch-kind (spu-unit-word pc)) 0) (spu-unit-made-of (+ pc 4))))
              (progn
                (rec-spu (spuw ila :rt +spu-unit-pc+ :i18 pc))
                (rec-spu (spuw br :i16 (spu-unit-to *spu-unit-dispatch*)))))
          (spu-unit-close)))
      (mem-write 32 (spu-unit-image from) (logior (mem-read 32 (spu-unit-image from)) (ash (logand (ash (- (the (signed-byte 32) to) (the (signed-byte 32) from)) -2) #xFFFF) 7)))))
  (setq *spu-unit-nfix* 0)
  nil)

(defun spu-unit-piece (program pc)
  "write what the guest reaches from PC on and PROGRAM does not have yet, behind what it has -> the local store addresses
   that are new, first and past the last; the table before them has changed too. 0 and 0: there was no room, or it is there"
  (declare (type u32 program pc))
  (spu-unit-begin program)
  (setq *spu-unit-dispatch* (spu-unit-head 32) *spu-unit-stop* (spu-unit-head 36) *spu-unit-nfix* 0 *rec-spu-tables-at* +spu-unit-tables+)
  (dotimes (i 8) (setf (aref *rec-spu-reached* i) 0))
  (let ((first (spu-unit-head +spu-unit-used+)))
    (declare (type u32 first))
    (spu-unit-start)
    (spu-unit-scan pc)
    ;; the one asked for before the others: it is the one that runs, whatever room there is
    (when (= (spu-unit-code pc) 0) (when (= (spu-unit-block (code-pc pc)) 0) (spu-unit-head-add +spu-unit-full+ 1)))
    (dotimes (i +spu-unit-code-words+)
      (when (and (/= (aref *spu-unit-leader* i) 0) (= (spu-unit-code (* 4 i)) 0))
        (when (= (spu-unit-block (* 4 i)) 0) (spu-unit-head-add +spu-unit-full+ 1))))
    (spu-unit-tie)
    (setq *rec-spu-tables-at* 0)
    (dotimes (i 8)
      (let ((v (aref *rec-spu-reached* i)) (at (+ +spu-unit-reached+ (* 8 i))))
        (declare (type u64 v) (type u32 at))
        (spu-unit-head-set at (logior (spu-unit-head at) (wrap 32 (ash v -32))))
        (spu-unit-head-set (+ at 4) (logior (spu-unit-head (+ at 4)) (wrap 32 v)))))
    (if (= first (spu-unit-head +spu-unit-used+))
        (values 0 0)
        (progn (spu-unit-head-add +spu-unit-pieces+ 1) (values first (spu-unit-head +spu-unit-used+))))))
