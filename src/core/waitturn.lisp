;;;; waitturn.lisp - a program that only waits: one turn of its loop run and proved to change nothing, the others counted.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program waits by asking again: it reads a device's register, or nothing at all, and branches back. Every turn is the
;;;; same until something from outside happens, which the machine's clock knows. So one turn is run, and when it shows that
;;;; it changes nothing, the turns up to that moment are counted at once: the same instructions, the same time.
;;;;
;;;; No shape of a loop is looked for. A turn is a proof when
;;;;   - each instruction in it only computes in the registers that are compared (DEFINE-WAIT-INSNS: read off its body), so it
;;;;     stores nothing and asks no clock of the CPU's;
;;;;   - each read of a device changes nothing and gives a value that stands still until some cycle X (either a quiet table,
;;;;     DEFINE-QUIET-READS of devreg.lisp, or a declarative quiescence table, DEFINE-WAIT-QUIET below, which records the
;;;;     earliest cycle X across all quiet device reads in *WAIT-QUIET-UNTIL*): any other device access sets *WAIT-BROKEN*;
;;;;   - it comes back to the pc it began at with every compared register as it was at an earlier time there.
;;;; Then what was run since that time is run again and again, and reads what it read. The first time at the pc is not always
;;;; the one that comes back: a call's first turn links, and a loop over a list of functions passes the same pc once for each.
;;;; So the registers are kept again at the first, second, fourth, eighth time at the pc, and each time is compared with the
;;;; last ones kept (R. P. Brent, An improved Monte Carlo factorization algorithm, 1980, finds a cycle so). The caller gives the instructions there are until
;;;; something from outside may happen (BUDGET), and calls it only while nothing else runs beside the CPU that could change what
;;;; it reads. The turn that is run is really run: when it proves nothing, it was the program's own next instructions.
;;;;
;;;;   (define-wait-insns NAME ISA :files (gpr hi lo) :decode FN :expand FN :calls (f ...))
;;;;       (NAME insn) -> 1 for an instruction that may stand in such a turn. A body may read a slot of the ISA's state, (SLOT cpu):
;;;;       another function of the CPU is none of them. FILES are the register files that are compared,
;;;;       EXPAND a function of a body that expands the ISA's own macros, CALLS its functions that read the state and at most
;;;;       raise an exception. Anything that is not known to be harmless refuses the instruction (WAIT-REFUSAL says what).
;;;;   (define-wait-turn NAME (cpu TYPE) ISA :files (...) :slots (FORM ...) :pc FORM :fetch FORM :insns NAME :step FORM
;;;;                     :stop FORM :most N :clock FORM :cpi FORM)
;;;;       (NAME cpu budget) -> the instructions run or counted, 0 when the first may not stand in a turn. SLOTS are the other
;;;;       places that a turn has to leave alone (a delay slot's, the next pc's), PC the pc, FETCH the word there, STEP runs one
;;;;       instruction, STOP says after it that the turn is over (an exception); MOST bounds a turn (128: a boot program waits
;;;;       in 33, most of them NOPs). CLOCK (u64 cycle now) and CPI (cycles per instruction, default 1), when given, convert
;;;;       *WAIT-QUIET-UNTIL* into an instruction cap so the turn waits at most (min budget quiet-cap). *WAIT-COUNTED* is then
;;;;       what was counted and not run.
;;;;   (define-wait-quiet NAME (ADDR) (BASE SIZE [:count N :stride S] :until FORM) ...)
;;;;       defines (NAME addr) for a bus/device read: while *WAIT-PROVING* is 1, an address matching a declared entry records
;;;;       its :until cycle via WAIT-NOTE-QUIET (0 breaks the turn); any other address sets *WAIT-BROKEN* to 1. When
;;;;       *WAIT-PROVING* is 0, does nothing.
;;;;   (wait-worth-p)   may a hint be followed by a turn? A loop that asks a quiet register and yet does something else is hinted
;;;;       again and again, and MOST instructions in the interpreter cost more than the program's own way: after each turn that proved
;;;;       nothing, twice as many hints as before are let pass, up to 1024. One that proved something ends that.
;;;;   (wait-place-worth-p pc) (wait-place-ended pc)
;;;;       the same question for a machine that looks only now and then, once a slice of its CPU's, and has no hint: may a turn
;;;;       begin at PC, where it looks now? Yes at a place where it looked before, as a loop's is. Each place has its own
;;;;       count of what it lets pass, so that a busy loop's misses do not hide a wait elsewhere. A slice shorter than two of
;;;;       the longest turns proves nothing and is not to be asked about.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-wait-insns define-wait-turn define-wait-quiet wait-refusal wait-worth-p wait-place-worth-p wait-place-ended
            wait-note-quiet *wait-broken* *wait-counted* *wait-quiet-until* *wait-proving* *wait-turns-run* *wait-misses*))

  (defparameter *wait-harmless*
    '(let let* progn if when unless cond case and or not declare ignorable type the
      + - * = /= < > <= >= min max abs floor truncate ceiling mod rem ash logand logior logxor logandc2 lognot ldb dpb byte logbitp
      zerop plusp minusp evenp oddp aref wrap sext b2i bit-at bit-field rotl rotr carry-out add-overflow sub-overflow
      ea pc-rel link-address build-case model-case model-choice raise branch-to nullify)
    "the operators that compute, and those whose effect is the pc's or an exception's")

  (defun wait-refusal (body files &key calls slots)
    "why BODY, an instruction's forms with its ISA's macros expanded, may not stand in a turn that proves a wait: the first
     form found that is not known to be harmless; nil when there is none. SLOTS are the readers of the CPU's slots"
    (labels ((file-p (x) (and (symbolp x) (member x files :test #'same-name-p)))
             (walk (x)
               (cond ((or (atom x) (eq (car x) 'quote)) nil)
                     ((member (car x) '(build-case model-case)) (walk (macroexpand-1 x)))
                     ((eq (car x) 'model-choice) (walk (second x)))
                     ((member (car x) '(let let*))
                      (dolist (b (second x)) (when (consp b) (walk (second b))))
                      (mapc #'walk (cddr x)))
                     ((eq (car x) 'declare) nil)
                     ((member (car x) '(cond))
                      (dolist (c (cdr x)) (mapc #'walk c)))
                     ((eq (car x) 'case)
                      (walk (second x))
                      (dolist (c (cddr x)) (mapc #'walk (cdr c))))
                     ;; a register: one of the files compared
                     ((member (car x) '(reg reg0 set-reg set-reg-ext set-reg-load))
                      (unless (file-p (second x)) (return-from wait-refusal x))
                      (mapc #'walk (cddr x)))
                     ((eq (car x) 'reg-field)
                      (unless (file-p (second x)) (return-from wait-refusal x))
                      (when (consp (third x)) (mapc #'walk (cdr (third x))))
                      (mapc #'walk (cdddr x)))
                     ((eq (car x) 'set-reg-field)
                      (unless (file-p (second x)) (return-from wait-refusal x))
                      (when (consp (third x)) (mapc #'walk (cdr (third x))))
                      (mapc #'walk (cdddr x)))
                     ((eq (car x) 'set-reg-fields)
                      (unless (file-p (second x)) (return-from wait-refusal x))
                      (loop for (f v) on (cddr x) by #'cddr do
                            (when (consp f) (mapc #'walk (cdr f)))
                            (walk v)))
                     ;; a load: the bus says what it read
                     ((eq (car x) 'mem) (mapc #'walk (cdr x)))
                     ;; a slot of the state, read: nothing in the turn writes one that is not compared
                     ((and (member (car x) slots) (null (cddr x)) (symbolp (second x)) (second x) (same-name-p (second x) 'cpu)) nil)
                     ((or (member (car x) *wait-harmless*) (member (car x) calls :test #'same-name-p)) (mapc #'walk (cdr x)))
                     (t (return-from wait-refusal x)))
               nil))
      (mapc #'walk body)
      nil))

  (defun wait-insn-list (isa files calls expand)
    "the instructions of ISA that may stand in a turn"
    (let ((*isa-context* isa) (slots (mapcar #'first (cw-accessor-table (isa-state (find-isa isa))))))
      (remove-if (lambda (i) (wait-refusal (funcall expand (insn-body i)) files :calls calls :slots slots)) (isa-insn-list isa)))))

(declaim (type u8 *wait-broken* *wait-proving*) (type u32 *wait-counted*) (type u64 *wait-quiet-until*))
(defparameter *wait-broken* 0 "1: since it was 0, a device was asked for more than a quiet, still value")
(defparameter *wait-proving* 0 "1 while a wait-turn proof is running")
(defparameter *wait-counted* 0 "of the last turn's instructions, those that were counted and not run")
(defparameter *wait-quiet-until* #xFFFFFFFFFFFFFFFF
  "the earliest cycle at which a quiet register read during a turn may change (#xFFFFFFFFFFFFFFFF: unbounded)")

(defun wait-note-quiet (until)
  "record that a device read during a turn is quiet until cycle UNTIL (0: not quiet now, break the turn)"
  (declare (type u64 until))
  (if (= until 0)
      (setq *wait-broken* 1)
      (when (< until *wait-quiet-until*)
        (setq *wait-quiet-until* until)))
  nil)

(defmacro define-wait-quiet (name (addr) &body entries)
  "define (NAME ADDR) for a bus/device read during a wait-turn proof: while *WAIT-PROVING* is 1,
   an address matching a declared entry records its :until cycle via WAIT-NOTE-QUIET (0 breaks the turn);
   any other address sets *WAIT-BROKEN* to 1. Outside a proof (*WAIT-PROVING* = 0), does nothing."
  (let ((i-sym (intern "I" (symbol-package name))))
    `(defun ,name (,addr)
       (declare (type u32 ,addr))
       (when (= *wait-proving* 1)
         (cond ,@(loop for entry in entries
                       collect
                       (destructuring-bind (base size &key (count 1) stride until) entry
                         (unless (and (integerp base) (integerp size) (> size 0))
                           (error "define-wait-quiet ~A: bad range (~S ~S)" name base size))
                         (unless until
                           (error "define-wait-quiet ~A: entry at ~X has no :until" name base))
                         (if (= count 1)
                             `((< (wrap 32 (- ,addr ,base)) ,size)
                               (wait-note-quiet ,until))
                             (progn
                               (unless (and (integerp count) (> count 1) (integerp stride) (>= stride size))
                                 (error "define-wait-quiet ~A: bad :count ~S :stride ~S at ~X" name count stride base))
                               (let ((pow2 (and (> stride 0) (= (logcount stride) 1))))
                                 `((and (< (wrap 32 (- ,addr ,base)) ,(* count stride))
                                        (< ,(if pow2
                                                `(logand (wrap 32 (- ,addr ,base)) ,(1- stride))
                                                `(mod (wrap 32 (- ,addr ,base)) ,stride))
                                           ,size))
                                   (let ((,i-sym ,(if pow2
                                                      `(ash (wrap 32 (- ,addr ,base)) ,(- (integer-length (1- stride))))
                                                      `(floor (wrap 32 (- ,addr ,base)) ,stride))))
                                     (declare (type u32 ,i-sym) (ignorable ,i-sym))
                                     (wait-note-quiet ,until))))))))
               (t (setq *wait-broken* 1))))
       nil)))

(declaim (type u32 *wait-pause* *wait-pass*) (type u64 *wait-turns-run* *wait-misses*))
(defparameter *wait-pause* 0 "the hints let pass after the last turn that proved nothing, 0: the last one proved something")
(defparameter *wait-pass* 0 "of them, those still to pass")
(defparameter *wait-turns-run* 0 "turns begun")
(defparameter *wait-misses* 0 "turns that proved nothing")

(defun wait-worth-p ()
  "may this hint be followed by a turn?"
  (if (= *wait-pass* 0) t (progn (setq *wait-pass* (- *wait-pass* 1)) nil)))

(defun wait-turn-ended ()
  "a turn ended: it proved something (*WAIT-COUNTED*), or the next hints pass"
  (setq *wait-turns-run* (wrap 64 (+ *wait-turns-run* 1)))
  (if (/= *wait-counted* 0)
      (setq *wait-pause* 0)
      (setq *wait-misses* (wrap 64 (+ *wait-misses* 1)) *wait-pause* (min 1024 (max 1 (* 2 *wait-pause*)))))
  (setq *wait-pass* *wait-pause*)
  nil)

;; the places where a machine looked (WAIT-PLACE-WORTH-P), by their pc; two of one entry take turns in it, which only costs a look
(defconstant +wait-places+ 1024)
(declaim (type (simple-array u32 (1024)) *wait-place-pc*) (type (simple-array u16 (1024)) *wait-place-pause* *wait-place-pass*))
(defparameter *wait-place-pc* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF))
(defparameter *wait-place-pause* (make-array 1024 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *wait-place-pass* (make-array 1024 :element-type '(unsigned-byte 16) :initial-element 0))

(declaim (inline wait-place))
(defun wait-place (pc)
  "the entry of PC, an address of 4-byte instructions"
  (declare (type u32 pc))
  (logand (logxor (ash pc -2) (ash pc -12)) (- +wait-places+ 1)))

(defun wait-place-worth-p (pc)
  "may a turn begin at PC, where the machine looks now?"
  (declare (type u32 pc))
  (let ((k (wait-place pc)))
    (declare (type u32 k))
    (cond ((/= (aref *wait-place-pc* k) pc)
           (setf (aref *wait-place-pc* k) pc (aref *wait-place-pause* k) 0 (aref *wait-place-pass* k) 0)
           nil)
          ((= (aref *wait-place-pass* k) 0) t)
          (t (setf (aref *wait-place-pass* k) (- (aref *wait-place-pass* k) 1)) nil))))

(defun wait-place-ended (pc)
  "the turn that began at PC ended: it proved something (*WAIT-COUNTED*), or the next looks there pass"
  (declare (type u32 pc))
  (let* ((k (wait-place pc))
         (was (if (= (aref *wait-place-pc* k) pc) (aref *wait-place-pause* k) 0)) ; another place's is not this one's
         (pause (if (/= *wait-counted* 0) 0 (min 1024 (max 1 (* 2 was))))))
    (declare (type u32 k was pause))
    (setf (aref *wait-place-pc* k) pc (aref *wait-place-pause* k) pause (aref *wait-place-pass* k) pause))
  nil)

(defmacro define-wait-insns (name isa &key files calls expand decode)
  `(defun ,name (insn)
     ,(format nil "1 when INSN, a word of ~(~A~), may stand in a turn that proves a wait (waitturn.lisp)" isa)
     (declare (type u32 insn))
     (case (,decode insn)
       (,(sort (mapcar #'insn-index (wait-insn-list isa files calls expand)) #'<) 1)
       (t 0))))

(defmacro define-wait-turn (name (cpu type) isa &key files slots pc fetch insns step stop (most 128) clock (cpi 1))
  (let* ((saved (intern (format nil "*~A-SAVED*" name))) (at 0) (save nil) (same nil))
    (flet ((one (form) (push `(setf (aref ,saved ,at) (wrap 64 ,form)) save) (push `(= (aref ,saved ,at) (wrap 64 ,form)) same) (incf at)))
      (dolist (f files)
        (let ((n (rf-count (regs-file isa f))))
          (if n
              (progn (push `(dotimes (k ,n) (setf (aref ,saved (+ ,at k)) (wrap 64 (reg ,f k)))) save)
                     (push `(dotimes (k ,n t) (unless (= (aref ,saved (+ ,at k)) (wrap 64 (reg ,f k))) (return nil))) same)
                     (incf at n))
              (one `(reg ,f)))))
      (mapc #'one slots))
    `(progn
       (declaim (type (simple-array u64 (,at)) ,saved))
       (defparameter ,saved (make-array ,at :element-type '(unsigned-byte 64) :initial-element 0))
       (define-run-variables ,saved)
       (defun ,name (,cpu budget)
         ,(format nil "a turn of the loop that ~(~A~) is in, and the turns after it that it proves the same, of at most BUDGET~%~
                       instructions (waitturn.lisp) -> how many; 0: not begun" isa)
         (declare (type ,type ,cpu) (type u32 budget))
         (with-isa (,isa)
           ;; AT the instructions run when the registers were last kept, TIMES at the pc since, up to KEEP
           (let ((pc0 ,pc) (n 0) (at 0) (times 0) (keep 1))
             (declare (type u32 n at times keep))
             (setq *wait-counted* 0 *wait-broken* 0 *wait-quiet-until* #xFFFFFFFFFFFFFFFF *wait-proving* 1)
             ,@(reverse save)
             (let ((ran
                     (loop
                       ;; the budget may end in the middle of a turn: that is no miss
                       (when (>= n budget) (return n))
                       (when (or (>= n ,most) (= (,insns ,fetch) 0)) (wait-turn-ended) (return n))
                       ,step
                       (setq n (+ n 1))
                       (when (or ,stop (/= *wait-broken* 0)) (wait-turn-ended) (return n))
                       (when (= ,pc pc0)
                         (setq times (+ times 1))
                         (when (and ,@(reverse same))
                           (let* ((turn (- n at))
                                  (left (- budget n))
                                  (cap ,(if clock
                                            `(if (= *wait-quiet-until* #xFFFFFFFFFFFFFFFF)
                                                 left
                                                 (let ((now ,clock))
                                                   (declare (type u64 now))
                                                   (if (> *wait-quiet-until* now)
                                                       (let ((rem (floor (- *wait-quiet-until* now) ,cpi)))
                                                         (declare (type u64 rem))
                                                         (if (< rem left) (wrap 32 rem) left))
                                                       0)))
                                            `(if (< *wait-quiet-until* left) (wrap 32 *wait-quiet-until*) left))))
                             (declare (type u32 turn left cap))
                             (setq *wait-counted* (* turn (floor cap turn)))
                             (when (/= *wait-counted* 0) (wait-turn-ended))
                             (return (+ n *wait-counted*))))
                         (when (= times keep)
                           ,@(reverse save)
                           (setq at n times 0 keep (* 2 keep)))))))
               (declare (type u32 ran))
               (setq *wait-proving* 0)
               ran)))))))
