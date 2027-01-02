;;;; stepplan.lisp - which of a host's instructions computes a kernel's step (step.lisp), found by what both do.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Nothing here names an instruction, an algorithm or an ISA. An instruction is a function from the values of its
;;;; registers to its result, read from its DEFINSN (STEP-INSN-FN); a step is a function from words to words. The
;;;; question is which lane holds which word (of a general register, which is one lane, which register). An operand's lanes
;;;; are as wide as some of the step's words. It is answered by asking both functions, not by comparing their texts:
;;;;   1. Every lane and every word the same value C: whatever the order, the instruction that is the step gives the
;;;;      step's results. That names the result lanes (and drops almost every instruction at once).
;;;;   2. The same, with one lane X, and with one word X: a lane that answers as a word does may hold it. A lane that
;;;;      changes nothing is free. Two words that answer alike (what is only added, in the same round) are tried in turn.
;;;;   3. The order that is left is run on random words, all of them different.
;;;; Before 2 the step's lists are tried as they stand, one for each operand, up the lanes and down them: of words that are
;;;; alike this is the order that turns no vector, and of a shuffle, whose one word says which other is read, no single lane
;;;; answers.
;;;; What is free afterwards takes the words that lie beside the others (STEP-BESIDE), for the C compiler's sake.
;;;; A step whose results no one instruction gives is put together from several (STEP-PLAN: A64's SHA256H gives four of
;;;; the eight words, SHA256H2 the others), the fewest instructions and operands to put together first, then the fewest bytes.
;;;;
;;;; Then each instruction of a plan is looked for once more, wider: one that does in each 128 of its 256 or 512 bits what
;;;; that one does (STEP-TWIN), for a kernel that takes several steps side by side. How many it should take is a question of
;;;; price (STEP-SIDES): as many as the CPU can have under way at once.
;;;;
;;;; What is found is a fact of samples, not a proof: a step and an instruction that differ on few values only
;;;; (one in 2^20, say) are the same here. tests/core/steps.lisp says what each host's steps are, on many more samples.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-step-host define-kernel-as step-asks-p step-allowed step-floor step-find step-finds step-plan step-plans
            step-plans-hosts step-plans-insns step-insn-host step-effect-parts step-insn-c step-insn-c-none
            step-write-lisp step-write-c step-random step-sides step-price))

  ;; ---- an instruction as a function ---------------------------------------------------------------

  (defparameter *step-pure*
    '(+ - * logand logior logxor lognot logandc1 logandc2 logeqv ash ldb dpb byte min max abs 1+ 1- = /= < <= > >=
      floor truncate mod rem not evenp oddp zerop plusp minusp eql logbitp logcount integer-length aref)
    "the functions of COMMON-LISP that a body may call")
  (defparameter *step-unread* '("MEM-" "HOST-" "WMEM-" "MODEL" "BRANCH" "LINK-")
    "how the words of core's start that are more than a function of their operands: memory, the platform, the model")
  (defun step-unread-p (f)
    (let ((n (symbol-name f)))
      (some (lambda (s) (and (>= (length n) (length s)) (string= s n :end2 (length s)))) *step-unread*)))

  (defun step-impure (x) (throw 'step-impure (list :impure x)))

  (defmacro step-expansion (x &environment env) `',(macroexpand-1 x env))
  (defun step-expand (x isa)
    "X, a macro's call in a body of ISA's, written out once"
    (eval `(with-isa (,isa) (step-expansion ,x))))

  (defvar *step-registers* nil "what STEP-PURE-FORM met: ((field file read written) ...)")
  (defun step-pure-form (x isa files fields vars)
    "X, a body of a DEFINSN, as a form of VARS alone: its macros written out, a register of one of FILES, ((name . width)
     ...), whose number is one of FIELDS the variable of the field's name (it is noted in *STEP-REGISTERS*), the number
     itself some number that is not 31, an exception a THROW; else thrown to STEP-IMPURE. VARS has (name . field) as well,
     for a variable that is bound to a field's number"
    (labels
        ((all (l vars) (mapcar (lambda (y) (walk y vars)) l))
         (body (l vars) (all (remove-if (lambda (y) (and (consp y) (eq (car y) 'declare))) l) vars))
         (field (n vars) (and n (symbolp n) (if (assoc n (remove-if #'symbolp vars)) (cdr (assoc n (remove-if #'symbolp vars))) (find n fields))))
         (register (x place vars)
           (let ((f (and (assoc (second x) files) (cddr x) (field (third x) vars))))
             (unless f (step-impure x))
             (let ((e (or (assoc f *step-registers*) (car (push (list f (second x) nil nil) *step-registers*)))))
               (setf (nth place e) t))
             f))
         (walk (x vars)
           (cond
             ((null x) nil)
             ((symbolp x)
              (cond ((or (keywordp x) (eq x t) (member x vars)) x)
                    ((field x vars) (+ 1 (position (field x vars) fields)))
                    ((or (constantp x) (and (boundp x) (char= (char (symbol-name x) 0) #\*))) x)
                    (t (step-impure x))))
             ((atom x) x)
             ((not (symbolp (car x))) (step-impure x))
             (t
              (case (car x)
                (quote x)
                (the `(the ,(second x) ,(walk (third x) vars)))
                ((progn if and or when unless) (cons (car x) (body (cdr x) vars)))
                (block (cons 'progn (body (cddr x) vars)))
                (cond `(cond ,@(mapcar (lambda (c) (body c vars)) (cdr x))))
                ;; a clause that is no function of its operands (TBL's of two registers and more, by an immediate) is refused:
                ;; the others are the instruction's
                ((case ecase)
                 (let* ((key (walk (second x) vars)) (why nil)
                        (clauses (loop for c in (cddr x)
                                       collect (let* ((met (copy-tree *step-registers*)) (b (catch 'step-impure (body (cdr c) vars))))
                                                 (cons (car c) (if (eq (car b) :impure)
                                                                   (progn (setq *step-registers* met why b) '((throw 'step-raise nil)))
                                                                   b))))))
                   (when (and why (every (lambda (c) (equal (cdr c) '((throw 'step-raise nil)))) clauses)) (throw 'step-impure why))
                   `(,(car x) ,key ,@clauses)))
                (let (let ((new vars) (binds nil))
                       (dolist (b (second x))
                         (let ((f (and (consp b) (field (second b) vars))))
                           (push (cond
                                   (f (cons (car b) f))
                                   ((consp b) (car b))
                                   (t b)) new)
                           (unless f (push (if (consp b) (list (car b) (walk (second b) vars)) b) binds))))
                       `(let ,(nreverse binds) ,@(body (cddr x) new))))
                (let* (if (null (second x))
                          `(progn ,@(body (cddr x) vars))
                          (let ((b (car (second x))))
                            (walk `(let (,b) (let* ,(cdr (second x)) ,@(cddr x))) vars))))
                (dotimes (destructuring-bind ((v n &optional r) &rest forms) (cdr x)
                           `(dotimes (,v ,(walk n vars) ,(walk r (cons v vars))) ,@(body forms (cons v vars)))))
                ((setq setf) (loop for (p v) on (cdr x) by #'cddr
                                   append (list (if (member p vars) p (step-impure x)) (walk v vars)) into l
                                   finally (return (cons 'setq l))))
                (raise '(throw 'step-raise nil))
                (reg (register x 2 vars))
                (set-reg (let ((v (walk (fourth x) vars))) `(progn (setq ,(register x 3 vars) ,v) nil)))
                (t (cond ((member (car x) *step-pure*) (cons (car x) (all (cdr x) vars)))
                         ((eq (symbol-package (car x)) (find-package "COMMON-LISP")) (step-impure x))
                         ((step-unread-p (car x)) (step-impure x))
                         ((macro-function (car x)) (walk (step-expand x isa) vars))
                         ((not (fboundp (car x))) (step-impure x))
                         (t (cons (car x) (all (cdr x) vars))))))))))
      (walk x vars)))

  (defun step-files (isa)
    "the ISA's files of registers of 128 bits and of 64, ((name . width) ...)"
    (loop for f in (find-regs isa nil)
          when (and (rf-count f) (>= (rf-count f) 8) (member (rf-width f) '(64 128)) (not (rf-view-p f)))
            collect (cons (rf-name f) (rf-width f))))

  (defun step-insn-bits (insn)
    "the bits of INSN's vector registers, 128 where its operands do not say"
    (let ((v (remove-if-not (lambda (o) (same-name-p (third o) 'vec)) (insn-operands insn)))) (if v (reduce #'max (mapcar #'fourth v)) 128)))

  (defun step-insn-parts (insn &optional (bits (step-insn-bits insn)))
    "INSN as a function of its registers: (inputs output immediates form), an input or the output (name . width), BITS (128,
     or 256 or 512) a vector, less a general register; the immediates ((name . values) ...); FORM sets the variable OUTPUT, which is 0 before
     when it is no input. Or (nil why), when it is none"
    (let ((ops (insn-operands insn)) (body (cons 'progn (insn-body insn))) (isa (insn-isa insn)))
      (if ops
          (let* ((regs (remove-if (lambda (o) (same-name-p (third o) 'imm)) ops))
                 (out (remove-if-not (lambda (o) (member (fifth o) '(:w :rw))) regs))
                 (imms (loop for o in ops when (same-name-p (third o) 'imm) collect (cons (first o) (ash 1 (min 8 (fourth o)))))))
            ;; a result in one register whatever the fields say, and an immediate that the CPU extends by its sign, have no
            ;; place in STEP-INSN-C
            (if (and (= (length out) 1) (or (same-name-p (third (car out)) 'vec) (>= (fourth (car out)) 32))
                     (not (getf (cdddr (cddr (car out))) :fixed))
                     (notany (lambda (o) (and (same-name-p (third o) 'imm) (getf (cdddr (cddr o)) :sext))) ops)
                     (every (lambda (o) (or (and (same-name-p (third o) 'vec) (eql (fourth o) bits))
                                            (and (same-name-p (third o) 'gpr) (not (getf (cdddr (cddr o)) :fixed)))))
                            regs))
                (let ((form (catch 'step-impure (step-pure-form body isa nil nil (append (mapcar #'first regs) (mapcar #'car imms))))))
                  (if (eq (car form) :impure)
                      (list nil form)
                      (flet ((part (o) (cons (first o) (fourth o))))
                        (list (loop for o in regs unless (eq (fifth o) :w) collect (part o)) (part (car out)) imms form))))
                (list nil :operands)))
          ;; the registers' numbers are fields of the word: any field of five bits that the body uses as one. Two at least,
          ;; and no more ways of the others than STEP-IMMEDIATES tries: no body is opened for less
          (let* ((files (step-files isa)) (fields (insn-fields insn)) (five (loop for f in fields when (= (third f) 5) collect (first f)))
                 (rest (loop for (n nil w) in fields unless (= w 5) collect (cons n (ash 1 w)))))
            (if (or (null files) (null (cdr five)) (> (reduce #'* (mapcar #'cdr rest)) 256))
                (list nil :operands)
                (flet ((read-as (regs imms)
                         (let ((*step-registers* nil))
                           (let ((form (catch 'step-impure (step-pure-form body isa files regs (mapcar #'car imms)))))
                             (list form (reverse *step-registers*))))))
                  (destructuring-bind (form met) (read-as five rest)
                    (let* ((regs (remove-if-not (lambda (n) (assoc n met)) five)) (more (set-difference five regs))
                           (imms (append rest (mapcar (lambda (n) (cons n 32)) more))))
                      (when more (setq form (car (read-as regs imms))))
                      (let ((out (remove-if-not #'fourth met)) (part (lambda (e) (cons (first e) (cdr (assoc (second e) files))))))
                        (cond ((eq (car form) :impure) (list nil form))
                              ((/= (length out) 1) (list nil :results))
                              (t (list (loop for n in regs for e = (assoc n met) when (third e) collect (funcall part e))
                                       (funcall part (car out)) imms form))))))))))))

  (defun step-effect-parts (insn &optional (bits (step-insn-bits insn)))
    "INSN as a no-result effect or hint instruction: (inputs nil immediates form), an input (name . width),
     supporting zero or more register operands (including fixed general registers on asm-text ISAs and zero
     or one 5-bit register field on word-encoded ISAs). Or (nil why). Kept apart from STEP-INSN-PARTS so
     STEP-FIND never considers effect instructions as value tiles."
    (let ((ops (insn-operands insn)) (body (cons 'progn (insn-body insn))) (isa (insn-isa insn))
          (asm-p (stringp (getf (insn-props insn) :asm))))
      (if asm-p
          (let* ((regs (remove-if (lambda (o) (same-name-p (third o) 'imm)) ops))
                 (out (remove-if-not (lambda (o) (member (fifth o) '(:w :rw))) regs))
                 (imms (loop for o in ops when (same-name-p (third o) 'imm) collect (cons (first o) (ash 1 (min 8 (fourth o)))))))
            (if (and (null out)
                     (notany (lambda (o) (and (same-name-p (third o) 'imm) (getf (cdddr (cddr o)) :sext))) ops)
                     (every (lambda (o) (or (and (same-name-p (third o) 'vec) (eql (fourth o) bits))
                                            (same-name-p (third o) 'gpr)))
                            regs))
                (list (mapcar (lambda (o) (cons (first o) (fourth o))) regs) nil imms body)
                (list nil :operands)))
          (let* ((files (step-files isa)) (fields (insn-fields insn))
                 (five (loop for f in fields when (= (third f) 5) collect (first f)))
                 (rest (loop for (n nil w) in fields unless (= w 5) collect (cons n (ash 1 w)))))
            (cond
              ((or (null files) (cdr five) (> (reduce #'* (mapcar #'cdr rest) :initial-value 1) 256))
               (list nil :operands))
              ((null five)
               (list nil nil rest body))
              (t
               (let* ((*step-registers* nil)
                      (form (catch 'step-impure (step-pure-form body isa files five (mapcar #'car rest))))
                      (met (reverse *step-registers*))
                      (out (remove-if-not #'fourth met)))
                 (if out
                     (list nil :results)
                     (let* ((e (assoc (car five) met))
                            (gpr-rf (find-if (lambda (rf) (eq (rf-role rf) :gpr)) (find-regs isa nil)))
                            (w (or (and e (cdr (assoc (second e) files)))
                                   (and gpr-rf (rf-width gpr-rf))
                                   64)))
                       (list (list (cons (car five) w)) nil rest
                             (if (and (consp form) (eq (car form) :impure)) body form)))))))))))

  (defun step-c-parts (insn)
    "Parts of INSN for STEP-INSN-C: STEP-INSN-PARTS for a value instruction, else STEP-EFFECT-PARTS for a no-result one."
    (let ((p (step-insn-parts insn)))
      (if (and (consp (second p)) (integerp (cdr (second p))))
          p
          (let ((e (step-effect-parts insn)))
            (if (and (= (length e) 4) (null (second e))) e p)))))

  (defun step-insn-fn (insn)
    "INSN as (inputs output immediates (lambda (input ... immediate ...) result)), or nil; the function gives nil for an
     immediate that the instruction refuses"
    (destructuring-bind (ops out &optional imms form) (step-insn-parts insn)
      (when ops
        (list ops out imms
              (eval `(lambda (,@(mapcar #'car ops) ,@(mapcar #'car imms))
                       (let ,(unless (assoc (car out) ops) `((,(car out) 0))) (catch 'step-raise ,form ,(car out)))))))))

  ;; ---- both functions on the same words -----------------------------------------------------------

  (defvar *step-seed* 1)
  (defun step-random (bits)
    "a word of BITS bits, the next of a sequence that is the same in each build"
    (let ((x 0))
      (dotimes (i (ceiling bits 16) (wrap bits x))
        (setq *step-seed* (logand (+ (* *step-seed* 1103515245) 12345) #x7FFFFFFFFFFF))
        (setq x (logior (ash x 16) (logand (ash *step-seed* -20) #xFFFF))))))

  (defun step-run (step words)
    "the step's values for WORDS, as a list, by its text"
    (multiple-value-list (apply (step-name step) words)))

  (defun step-pack (w lanes) (let ((v 0)) (loop for x in (reverse lanes) do (setq v (logior (ash v w) x))) v))
  (defun step-unpack (w n v) (loop for i below n collect (ldb (byte w (* w i)) v)))
  (defun step-bits (step w)
    "how many bits of a lane of W bits STEP's words use that stand in such lanes"
    (loop for b in (step-widths step) when (= w (step-lane-width b)) minimize b))
  (defun step-word (step p x) (wrap (step-bits step (step-lane-width (nth p (step-widths step)))) x))

  ;; an operand's lanes: (width . how many)
  (defun step-lanes-of (op w) (cons w (if (= (cdr op) 128) (floor 128 w) 1)))
  (defun step-shapes (step ops)
    "each way to see the registers OPS as lanes of the widths of STEP's words"
    (let ((widths (remove-duplicates (mapcar #'step-lane-width (step-widths step)))))
      (labels ((ways (ops)
                 (if (null ops)
                     '(())
                     (let ((rest (ways (cdr ops))))
                       (loop for w in widths
                             when (<= w (cdr (car ops))) append (mapcar (lambda (r) (cons (step-lanes-of (car ops) w) r)) rest))))))
        (ways ops))))

  (defun step-subst (list i x) (let ((l (copy-list list))) (setf (nth i l) x) l))

  (defun step-places (step)
    "the lists of STEP's words, each as the numbers of its words"
    (let ((p -1)) (mapcar (lambda (g) (mapcar (lambda (x) (declare (ignore x)) (incf p)) g)) (step-groups step))))
  (defun step-parts (step lanes down)
    "STEP's lists as they fill an operand of LANES, (width . how many), up the lanes or DOWN them: from one's start, or from
     where another operand ends, with nil for each lane behind its end"
    (loop for g in (step-places step)
          when (= (step-lane-width (nth (car g) (step-widths step))) (car lanes))
            append (loop while g
                         collect (let ((part (loop repeat (cdr lanes) collect (pop g)))) (if down (reverse part) part)))))

  (defun step-samples (step)
    "what STEP does: its results that are no copy of a word, those that are ((q . p) ...), and its answers to the probes:
     (probes bases words), PROBES ((c x) ...), BASES the results of all C, WORDS for each word the results with it X"
    (let* ((n (length (step-params step))) (*step-seed* 7)
           ;; first in the sequence, so the same for each step (STEP-ALIKE); the first C is one byte over and over, so that a
           ;; register full of it is the same whatever the width of its lanes
           (probes (loop for k below 4 collect (let ((c (step-random 64))) (list (if (= k 0) #x1B1B1B1B1B1B1B1B c) (step-random 64)))))
           (tests (loop repeat 8 collect (loop for b in (step-widths step) collect (step-random b))))
           (outs (mapcar (lambda (ws) (step-run step ws)) tests))
           (copies (loop for q below (length (car outs))
                         for p = (find-if (lambda (p) (every (lambda (ws os) (eql (nth p ws) (nth q os))) tests outs))
                                          (loop for i below n collect i))
                         when p collect (cons q p))))
      (list (loop for q below (length (car outs)) unless (assoc q copies) collect q)
            copies probes
            (mapcar (lambda (pr) (step-run step (loop for p below n collect (step-word step p (first pr))))) probes)
            (loop for p below n
                  collect (mapcar (lambda (pr) (step-run step (loop for q below n collect (step-word step q (if (= p q) (second pr) (first pr))))))
                                  probes))
            tests outs)))

  (defun step-call (fn shape lanes imms)
    "FN, an instruction, of operands of SHAPE with the words LANES, one for each lane of all, and the immediates IMMS"
    (let ((at lanes))
      (apply fn (append (loop for (w . n) in shape collect (step-pack w (loop repeat n collect (pop at)))) imms))))

  (defvar *step-alike* (make-hash-table :test 'equal) "(isa insn operands) -> STEP-ALIKE's answer")
  (defun step-alike (insn fn shape bits c ways)
    "the results of INSN, FN, with C in each lane of its operands and each of WAYS, lists of immediates: ((result way ...)
     ...). It is the same question for each step, and most are done with an instruction when they have the answer"
    (let* ((values (loop for (w . n) in shape for b in bits collect (step-pack w (make-list n :initial-element (wrap b c)))))
           (key (list (insn-isa insn) (insn-name insn) values)))
      (multiple-value-bind (known found) (gethash key *step-alike*)
        (if found known
            (let ((results nil))
              (dolist (v ways)
                (let* ((r (apply fn (append values v))) (e (and r (assoc r results))))
                  (cond (e (push v (cdr e)))
                        (r (push (list r v) results)))))
              (setf (gethash key *step-alike*) results))))))

  (defun step-candidates (step samples insn ops out imms fn)
    "((immediates shape) ...) with which INSN, whose parts these are, gives some result of STEP when all words are alike: the
     immediates in their order"
    (destructuring-bind (wanted copies probes bases &rest rest) samples
      (declare (ignore copies rest))
      (let ((want (mapcar (lambda (q) (nth q (first bases))) wanted)) (lanes (step-lanes-of out (step-width step))) (found nil))
        (loop for shape in (step-shapes step ops) for k from 0
              do (dolist (e (step-alike insn fn shape (mapcar (lambda (s) (step-bits step (car s))) shape) (first (car probes)) (step-immediates imms)))
                   (when (intersection (step-unpack (car lanes) (cdr lanes) (car e)) want)
                     (dolist (v (cdr e))
                       (push (list (+ (* 256 (reduce (lambda (n x) (+ (* 256 n) x)) v :initial-value 0)) k) v shape) found)))))
        (mapcar #'cdr (sort found #'< :key #'first)))))

  (defun step-fit (step samples fn shape result imms)
    "the lanes of the operands of FN, an instruction, that make its result STEP's: (operand-lanes . ((q . lane) ...)), or nil. SHAPE
     the operands' lanes ((width . how many) ...), RESULT the result's"
    (destructuring-bind (wanted copies probes bases words tests outs) samples
      (declare (ignore copies))
      (let* ((cells (loop for (w . n) in shape append (make-list n :initial-element w)))      ; each lane's width, its operand
             (operand (loop for (nil . n) in shape for k from 0 append (make-list n :initial-element k)))
             (bits (mapcar (lambda (w) (step-bits step w)) cells))
             (all (length cells)) (tries 2000)
             (reach nil) (answers (make-list all :initial-element nil)))
        (labels ((run (at) (let ((r (step-call fn shape at imms))) (and r (step-unpack (car result) (cdr result) r))))
                 (random-lanes () (mapcar #'step-random bits))
                 (alike (c) (mapcar (lambda (b) (wrap b c)) bits))
                 (lane-of (q base) (loop for j from 0 for v in (car base) when (eql v (nth q (car bases))) collect j))
                 (near-first (l to)
                   "L, the numbers next to one of TO first"
                   (flet ((near (x) (some (lambda (y) (= 1 (abs (- x y)))) to)))
                     (append (remove-if-not #'near l) (remove-if #'near l))))
                 (hangs (j)
                   "the lanes that lane J of the result hangs on, found among random others: of an AND's words two that are
                    alike hide each other. Six times: of words of a few bits one is often 0, or the same again"
                   (unless reach
                     (setq reach (loop repeat 6
                                       collect (let ((at (random-lanes)))
                                                 (cons (run at) (loop for b in bits for i from 0 collect (run (step-subst at i (step-random b)))))))))
                   (loop for i below all
                         when (some (lambda (r) (not (eql (nth j (nth i (cdr r))) (nth j (car r))))) reach) collect i))
                 (answer (i)
                   "the results with X in lane I and C in the others"
                   (or (nth i answers)
                       (setf (nth i answers)
                             (mapcar (lambda (pr) (run (step-subst (alike (first pr)) i (wrap (nth i bits) (second pr))))) probes))))
                 (right (out at)
                   "whether the words AT, one for each lane or NIL, give the results OUT on the test words, whatever is in
                    the lanes that have none"
                   (every (lambda (ws os)
                            (let ((r (run (mapcar (lambda (p w) (if p (nth p ws) (step-random w))) at cells))))
                              (and r (every (lambda (o) (eql (nth (cdr o) r) (nth (car o) os))) out))))
                          tests outs))
                 (try (rest out at skip)
                   "a lane of the result for each of REST, ((q lane ...) ...), but SKIP of them that are another instruction's,
                    after those of OUT, whose operands have the words AT"
                   (if (null rest)
                       (when (and out (right out at))
                         (throw 'step-fit (cons (loop for (nil . n) in shape collect (loop repeat n collect (pop at))) (reverse out))))
                       (let ((q (caar rest)))
                         (dolist (j (near-first (cdar rest) (and out (list (cdar out)))))
                           (unless (rassoc j out)
                             (fill (remove-if (lambda (i) (nth i at)) (hangs j)) q j at
                                   (lambda (at) (try (cdr rest) (cons (cons q j) out) at skip)))))
                         (when (> skip 0) (try (cdr rest) out at (1- skip)))))
                   nil)
                 (fill (ls q j at then)
                   "THEN with each choice of words for the lanes LS that makes lane J result Q. The neighbour of the word in
                    the next lane comes first (words lie in a kernel's registers side by side), then a word that stands in
                    no lane yet: the lanes of a sum are all alike"
                   (cond
                     ((<= tries 0))
                     ((null ls) (decf tries) (when (right (list (cons q j)) at) (funcall then at)))
                     (t (let* ((a (answer (car ls))) (w (nth (car ls) cells))
                               (ps (loop for word in words for b in (step-widths step) for p from 0
                                         when (and (= w (step-lane-width b)) (every (lambda (r s) (eql (nth j r) (nth q s))) a word)) collect p)))
                          (dolist (p (near-first (append (remove-if (lambda (p) (member p at)) ps) (remove-if-not (lambda (p) (member p at)) ps))
                                                 (loop for i in (list (- (car ls) 1) (+ (car ls) 1))
                                                       when (and (<= 0 i) (< i all) (= (nth i operand) (nth (car ls) operand)) (nth i at))
                                                         collect (nth i at))))
                            (fill (cdr ls) q j (step-subst at (car ls) p) then))))))
                 (gives (at)
                   "the results that the words AT, one for each lane or NIL, give on the test words: ((q . lane) ...)"
                   (let ((left :all))
                     (loop for ws in tests for os in outs
                           while left
                             do (let ((r (run (mapcar (lambda (p w) (if p (nth p ws) (step-random w))) at cells))))
                                  (flet ((same (q j) (and r (eql (nth j r) (nth q os)))))
                                    (setq left (if (eq left :all)
                                                   (loop for q in wanted append (loop for j below (cdr result) when (same q j) collect (cons q j)))
                                                   (remove-if-not (lambda (e) (same (car e) (cdr e))) left))))))
                     (loop for q in wanted for e = (or (find (cons q q) left :test #'equal) (assoc q left)) when e collect e)))
                 (as-listed (left at best down)
                   "the words AT and the results they give, the most of all ways to take each operand of LEFT as a part of one of
                    the step's lists as it stands, or all of them DOWN their lanes; BEST, one before, when none gives more"
                   (if (null left)
                       (let ((out (gives at))) (if (> (length out) (length (cdr best))) (cons at out) best))
                       (dolist (part (step-parts step (car left) down) best)
                         (unless (some (lambda (p) (and p (member p at))) part)
                           (setq best (as-listed (cdr left) (append at part) best down))))))
                 (fit (at out) (cons (loop for (nil . n) in shape collect (loop repeat n collect (pop at))) out)))
          (let ((base (mapcar (lambda (pr) (run (alike (first pr)))) probes)))
            (when (some (lambda (q) (lane-of q base)) wanted)
              (let ((listed (as-listed shape nil nil nil)))
                (when (< (length (cdr listed)) (length wanted)) (setq listed (as-listed shape nil listed t)))
                (if (= (length (cdr listed)) (length wanted))
                    (fit (car listed) (cdr listed))
                    (let* ((none (make-list all :initial-element nil))
                           ;; each result that some lane can be, by itself
                           (qs (loop for q in wanted
                                     for js = (remove-if-not (lambda (j)
                                                               (and (every (lambda (b s) (eql (nth j b) (nth q s))) base bases)
                                                                    (catch 'fits (fill (hangs j) q j none (lambda (at) (declare (ignore at)) (throw 'fits t))) nil)))
                                                             (lane-of q base))
                                     when js collect (cons q js))))
                      (setq tries 2000)
                      (or (catch 'step-fit
                            (dotimes (skip (- (length qs) (length (cdr listed))) nil) (try qs nil none skip)))
                          (and listed (fit (car listed) (cdr listed)))))))))))))

  (defvar *step-fns* nil "isa -> ((insn inputs output immediates function) ...)")
  (defun step-insn-fns (isa)
    (let ((e (assoc isa *step-fns*)))
      (unless e
        (setq e (cons isa (loop for i in (isa-insn-list isa)
                                for f = (and (= (step-insn-bits i) 128) (step-insn-fn i))
                                when f collect (cons i f))))
        (push e *step-fns*))
      (cdr e)))

  ;; ---- the same, wider -----------------------------------------------------------------------------

  (defvar *step-wide* nil "((isa . bits) (insn inputs output immediates function (imms . answer) ...) ...)")
  (defun step-wide-fns (isa bits)
    (let ((e (assoc (cons isa bits) *step-wide* :test #'equal)))
      (unless e
        (setq e (cons (cons isa bits)
                      (loop for i in (isa-insn-list isa)
                            for f = (and (= (step-insn-bits i) bits) (step-insn-fn i))
                            when (and f (= (cdr (second f)) bits) (every (lambda (o) (= (cdr o) bits)) (first f)))
                              collect (append (list i) f nil))))
        (push e *step-wide*))
      (cdr e)))

  (defun step-twin (isa insn imms k allowed)
    "the name of an instruction of ISA with 128 K bits that does in each 128 what INSN, a name, does, both with the immediates
     IMMS, of those that ALLOWED lets through; or nil"
    (destructuring-bind (ops out n-imms fn) (cdr (find insn (step-insn-fns isa) :key (lambda (f) (insn-name (first f)))))
      (when (and (= (cdr out) 128) (every (lambda (o) (= (cdr o) 128)) ops))
        (let* ((*step-seed* 11)          ; the same words for each instruction, so that a wide one is run once for each IMMS
               (tests (loop repeat 3 collect (loop repeat k collect (loop repeat 4 collect (step-random 128)))))
               (n (length ops))
               (want (mapcar (lambda (groups) (step-pack 128 (mapcar (lambda (g) (or (apply fn (append (subseq g 0 n) imms)) 0)) groups))) tests)))
          (dolist (f (step-wide-fns isa (* 128 k)))
            (destructuring-bind (i w-ops w-out w-imms w-fn &rest known) f
              (declare (ignore w-out))
              (when (and (= (length w-ops) n) (equal (mapcar #'cdr w-imms) (mapcar #'cdr n-imms)) (funcall allowed i))
                (let ((e (assoc imms known :test #'equal)))
                  (unless e
                    (setq e (cons imms (mapcar (lambda (groups)
                                                 (apply w-fn (append (loop for o below n collect (step-pack 128 (mapcar (lambda (g) (nth o g)) groups))) imms)))
                                               tests)))
                    (setf (cdr (last f)) (list e)))
                  (when (equal (cdr e) want) (return (insn-name i)))))))))))

  (defun step-immediates (imms)
    "the values of IMMS, one list for each way, no more than 256 of them"
    (if (> (reduce #'* (mapcar #'cdr imms)) 256)
        nil
        (labels ((ways (l) (if (null l) '(()) (let ((r (ways (cdr l)))) (loop for v below (cdar l) append (mapcar (lambda (x) (cons v x)) r))))))
          (ways imms))))

  (defun step-find (step isa &optional (allowed (constantly t)))
    "the instructions of ISA that give results of STEP: ((insn-name immediates operands ((q . lane) ...)) ...), as a plan has
     them (step.lisp). Those on general registers are for a step whose words stand alone: the words of a list are in
     vectors in the kernel"
    (let* ((samples (step-samples step)) (found nil) (w (step-width step)) (alone (every (lambda (g) (null (cdr g))) (step-groups step))))
      (loop for (i ops out imms fn) in (step-insn-fns isa)
            when (and (<= w (cdr out)) (or alone (every (lambda (o) (= (cdr o) 128)) (cons out ops))) (funcall allowed i))
              do (let ((ways nil))
                   ;; of two immediates that give the same results the one whose operands have the words as they stand in the
                   ;; step's lists, so that the kernel turns no vector; of two alike the first: a bit that is not read
                   (loop for (v shape) in (step-candidates step samples i ops out imms fn)
                         for fit = (step-fit step samples fn shape (step-lanes-of out w) v)
                         when fit
                           do (let ((same (find (cdr fit) ways :key #'cdr :test (lambda (r way) (equal r (cdr (first way)))))))
                                (cond ((null same) (setq ways (append ways (list (list v fit shape)))))
                                      ((< (step-turned step fit shape) (step-turned step (second same) (third same)))
                                       (setf (car same) v (cdr same) (list fit shape))))))
                   (loop for (v fit shape) in ways
                         do (push (list (insn-name i) v
                                        (loop for lanes in (car fit) for (w . nil) in shape for (nil . reg) in ops
                                              collect (if (= reg 128) (cons w lanes) (car lanes)))
                                        (if (= (cdr out) 128) (cdr fit) (list (cons (caadr fit) :all))))
                                  found))))
      (values (nreverse found) samples)))

  ;; ---- the hosts ----------------------------------------------------------------------------------

  (defvar *step-hosts* nil "isa -> (:needs function :has function :probed function :probes alist), of DEFINE-STEP-HOST")

  (defun step-host (isa) (or (cdr (assoc isa *step-hosts*)) (error "no DEFINE-STEP-HOST of ~S" isa)))

  (defun step-asks-p (isa)
    "whether the running program has to ask its CPU what it has: every build but one for the CPU that it is made on. A build
     for a level of its ISA or for no CPU knows what each of its CPUs has, and most of them have more"
    (not (and (eq (host-model-of :cpu) :native) (funcall (getf (step-host isa) :probed)))))

  (defun step-floor (isa)
    "the predicate on the instructions of ISA that every CPU has that this build is for"
    (let ((host (step-host isa))) (lambda (i) (every (getf host :has) (funcall (getf host :needs) i)))))

  (defun step-allowed (isa)
    "the predicate on the instructions of ISA that this build may use: those of STEP-FLOOR, and in one that asks (STEP-ASKS-P)
     those that can be asked for as well"
    (let ((host (step-host isa)) (asks (step-asks-p isa)))
      (lambda (i)
        (every (lambda (f) (or (funcall (getf host :has) f) (and asks (assoc f (getf host :probes))))) (funcall (getf host :needs) i)))))

  (defun step-plan-probes (isa plan)
    "what a running program has to ask of its CPU before it runs PLAN, beyond what the build knows: probes, each once"
    (let ((host (step-host isa)) (out nil))
      (loop for (insn) in (getf plan :calls)
            do (dolist (f (funcall (getf host :needs) (find-insn isa (if (consp insn) (car insn) insn))))
                 (unless (funcall (getf host :has) f) (pushnew (cdr (assoc f (getf host :probes))) out :test #'equal))))
      (nreverse out)))

  ;; ---- a step's plan ------------------------------------------------------------------------------

  (defun step-beside (step operand)
    "OPERAND, a vector's, with its free lanes filled, as far as they can be, from the list of STEP's words that a word in
     another lane is of: the words up the lanes as in the list, or down them"
    (let* ((groups (step-places step))
           (lanes (if (consp operand) (cdr operand) nil))
           (best lanes))
      (loop for p in lanes for i from 0
            when p
              do (dolist (d '(1 -1))
                   (let* ((group (find-if (lambda (g) (member p g)) groups))
                          (try (loop for q in lanes for j from 0
                                     collect (or q (car (member (+ p (* d (- j i))) group)))))
                          (words (remove nil try)))
                     (when (and (= (length words) (length (remove-duplicates words)))
                                (< (count nil try) (count nil best)))
                       (setq best try)))))
      (if (consp operand) (cons (car operand) best) operand)))

  (defun step-moves (step operand)
    "how many lanes of OPERAND, a vector's, do not have the word that comes after their neighbour's in one of STEP's lists"
    (let ((starts (mapcar #'car (step-places step))))
      (loop for (a b) on (cdr operand) count (and a b (or (/= b (1+ a)) (member b starts))))))

  (defun step-turned (step fit shape)
    "the STEP-MOVES of FIT's operands (STEP-FIT), of SHAPE, their free lanes filled"
    (loop for lanes in (car fit) for (w . nil) in shape sum (step-moves step (step-beside step (cons w lanes)))))

  (defun step-given (step isa cover samples)
    "for each of STEP's results the lane (call . lane) of the instructions COVER that holds it, or nil"
    (destructuring-bind (tests outs) (nthcdr 5 samples)
      (let* ((w (step-width step))
             (results (loop for (name imms operands) in cover
                            collect (destructuring-bind (ops out n-imms fn) (cdr (find name (step-insn-fns isa) :key (lambda (f) (insn-name (first f)))))
                                      (declare (ignore ops n-imms))
                                      (let ((n (cdr (step-lanes-of out w))))
                                        (cons (= (cdr out) 128)
                                              (mapcar (lambda (ws)
                                                        (step-unpack w n (apply fn (append (mapcar (lambda (o)
                                                                                                     (if (consp o)
                                                                                                         (step-pack (car o) (mapcar (lambda (p) (if p (nth p ws) 0)) (cdr o)))
                                                                                                         (nth o ws)))
                                                                                                   operands)
                                                                                           imms))))
                                                      tests)))))))
        (loop for q below (length (car outs))
              collect (loop for (vector . r) in results for k from 0
                            for j = (find-if (lambda (j) (every (lambda (v os) (eql (nth j v) (nth q os))) r outs))
                                             (loop for j below (length (car r)) collect j))
                            when j return (cons k (if vector j :all)))))))

  (defun step-lies-p (step operand)
    "whether OPERAND, a vector's, is words of one of STEP's lists as they lie there, up the lanes or down them: then a kernel
     has it in a register. All of a hash's instructions take their words the same way round"
    (let ((words (remove nil (cdr operand))))
      (some (lambda (g)
              (flet ((in (g) (loop for l on g thereis (and (>= (length l) (length words)) (every #'eql words l)))))
                (or (in g) (in (reverse g)))))
            (step-places step))))

  (defun step-insn-cost (step isa f)
    "what F, one of STEP-FIND's, counts in a plan: first itself and each operand that the C compiler has to put together before
     it (STEP-LIES-P), then its bytes, and a move's where it writes over an operand"
    (destructuring-bind (ops out &rest rest) (step-insn-parts (find-insn isa (first f)))
      (declare (ignore rest))
      (+ (* 1000 (+ 1 (count-if (lambda (o) (and (consp o) (not (step-lies-p step (step-beside step o))))) (third f))))
         (or (isa-insn-bytes isa (first f)) 0) (if (assoc (car out) ops) 4 0))))

  (defun step-cover (wanted found cost)
    "the cheapest of FOUND that give every one of WANTED together, or nil"
    (let ((best nil) (best-cost nil))
      (labels ((try (left used sum)
                 (cond ((and best-cost (>= sum best-cost)))
                       ((null left) (setq best (reverse used) best-cost sum))
                       (t (dolist (f found)
                            (when (assoc (car left) (fourth f))
                              (try (remove-if (lambda (q) (assoc q (fourth f))) left) (cons f used) (+ sum (funcall cost f)))))))))
        (try wanted nil 0))
      best))

  (defun step-plan (step isa found samples)
    "STEP's plan on ISA (step.lisp) of the instructions FOUND with SAMPLES (STEP-FIND), or nil"
    (destructuring-bind (wanted copies &rest rest) samples
      (declare (ignore rest))
      (let ((cover (loop for (name imms lanes) in (step-cover wanted found (lambda (f) (step-insn-cost step isa f)))
                         collect (list name imms (mapcar (lambda (o) (step-beside step o)) lanes)))))
        (when cover
          (list :calls (loop for (name imms lanes) in cover
                             collect (cons (if imms (cons name imms) name) lanes))
                ;; a word that is only passed on comes from beside the others where an instruction gives it too
                :outs (loop for given in (step-given step isa cover samples) for q from 0
                            collect (or given (cdr (assoc q copies))
                                        (error "step ~A on ~A: no lane of ~S gives result ~D" (step-name step) isa cover q))))))))

  (defun step-finds (isa &optional (allowed (constantly t)))
    "((step found samples) ...), what STEP-FIND finds for each of the build's steps, in the order they are defined, among the
     instructions of ISA that ALLOWED, a predicate on them, lets through"
    (loop for s in (reverse *steps*) collect (cons s (multiple-value-list (step-find s isa allowed)))))

  (defun step-wide-plan (step isa found samples k allowed)
    "STEP's plan for K steps side by side, of the instructions FOUND as their wider twins do them, or nil"
    (let* ((twins (loop for f in found for (name imms) = f for twin = (step-twin isa name imms k allowed) when twin collect (cons f twin)))
           (plan (and twins (step-plan step isa (mapcar #'car twins) samples))))
      (when plan
        (list :calls (loop for (insn . lanes) in (getf plan :calls)
                           for name = (if (consp insn) (car insn) insn) for imms = (if (consp insn) (cdr insn) nil)
                           for twin = (cdr (find-if (lambda (e) (and (eq (first (car e)) name) (equal (second (car e)) imms))) twins))
                           collect (cons (if imms (cons twin imms) twin) lanes))
              :outs (getf plan :outs)))))

  (defun step-plans (isa finds &optional (allowed (constantly t)))
    "((step . plan) ...) of the steps of FINDS (STEP-FINDS) that have one, of those of their instructions that ALLOWED lets
     through. No cost model is asked: a plan is the fewest instructions and moves, of those the shortest (STEP-INSN-COST), so a
     CPU whose model has no prices for them has its plans too"
    (loop for (s found samples) in finds
          for mine = (remove-if-not (lambda (f) (funcall allowed (find-insn isa (first f)))) found)
          for plan = (step-plan s isa mine samples)
          when plan
            collect (let* ((asked (step-plan-probes isa plan))
                           ;; a wider one is no reason to ask the CPU for more: one that has not that would lose the others
                           (ok (lambda (i) (and (funcall allowed i) (subsetp (step-plan-probes isa `(:calls ((,(insn-name i))))) asked :test #'equal))))
                           (wide (loop for k in '(2 4) for p = (step-wide-plan s isa mine samples k ok) when p collect (cons k p))))
                      (cons (step-name s) (append plan (and wide (list :wide wide)))))))

  (defun step-plans-insns (plans)
    "the instructions that PLANS call, each once: a name, or (name immediate ...)"
    (let ((out nil))
      (dolist (p plans (nreverse out))
        (dolist (q (cons (cdr p) (mapcar #'cdr (getf (cdr p) :wide)))) (dolist (c (getf q :calls)) (pushnew (first c) out :test #'equal))))))

  (defun step-plans-hosts (plans &optional isa)
    "PLANS as *STEP-PLANS* has them: each instruction its DEFHOST; with ISA, that of a portable build, what to ask before"
    (flet ((named (plan) (list :calls (loop for (insn . lanes) in (getf plan :calls) collect (cons (step-insn-name insn) lanes))
                               :outs (getf plan :outs))))
      (loop for (name . plan) in plans
            collect (append (list name) (named plan)
                            (and (getf plan :wide) (list :wide (loop for (k . p) in (getf plan :wide) collect (cons k (named p)))))
                            (and isa (list :probes (step-plan-probes isa plan)))))))

  ;; ---- how many steps side by side ----------------------------------------------------------------

  (defvar *step-ran* nil "the instructions that STEP-DEPTH met")
  (defun step-depth (form env plans price k)
    "the cycles until FORM, a step's text or a part of it, has its values, ENV when the variables have theirs: ((variable . cycles)
     ...). The steps are PLANS' instructions of K times 128 bits, each noted in *STEP-RAN*, a function of words one more cycle"
    (flet ((all (l) (reduce #'max (mapcar (lambda (x) (step-depth x env plans price k)) l) :initial-value 0)))
      (let* ((step (and (consp form) (find (car form) *steps* :key #'step-name))) (plan (and step (cdr (assoc (car form) plans)))))
        (cond ((atom form) (or (cdr (assoc form env)) 0))
              (plan (+ (all (cdr form))
                       (loop for (insn) in (getf (if (= k 1) plan (cdr (assoc k (getf plan :wide)))) :calls)
                             maximize (let ((p (funcall price insn))) (push p *step-ran*) (if p (first p) 0)))))
              (step (let ((at (all (cdr form)))) (step-depth (car (last (step-body step))) (mapcar (lambda (p) (cons p at)) (step-params step)) plans price k)))
              ((member (car form) '(values progn)) (all (cdr form)))
              ((eq (car form) 'multiple-value-bind)
               (let ((at (all (list (third form)))))
                 (step-depth (car (last form)) (append (mapcar (lambda (v) (cons v at)) (second form)) env) plans price k)))
              ((eq (car form) 'let)
               (step-depth (car (last form)) (append (mapcar (lambda (b) (cons (car b) (all (cdr b)))) (second form)) env) plans price k))
              (t (+ 1 (all (cdr form))))))))

  (defun step-price (isa insn)
    "(latency cycles-of-its-units ports) of INSN, a name or (name immediate ...), by the build's cost model, or nil"
    (let ((f (getf (step-host isa) :price))) (and f (funcall f (find-insn isa (if (consp insn) (car insn) insn))))))

  (defun step-side (step isa plans)
    "how many of STEP, whose text or own instructions PLANS runs, ISA's host has under way at once: as many as start before the
     first has ended, which its own instructions hold up as long as they keep their units; a power of two of the widest
     instructions that do the whole step, no more than four; nil without one"
    (let* ((names (mapcar #'car (let ((*step-plans* plans)) (step-plans-of (list (step-name step))))))
           (k (and names (loop for k in '(4 2 1) when (or (= k 1) (every (lambda (n) (assoc k (getf (cdr (assoc n plans)) :wide))) names)) return k))))
      (when k
        (let* ((*step-ran* nil)
               (depth (step-depth (cons (step-name step) (step-params step)) nil plans (lambda (i) (step-price isa i)) k)))
          (* k (if (member nil *step-ran*)
                   4                    ; a model without a price for them
                   (let ((busy (reduce #'+ (mapcar #'second *step-ran*))))
                     (loop for ways in '(1 2 4) when (or (= ways 4) (>= (* ways busy) (+ depth busy))) return ways))))))))

  (defun step-sides (isa plans floor)
    "((step side floor-side) ...) for the build's steps, PLANS and FLOOR as STEP-PLANS gives them"
    (loop for s in (reverse *steps*)
          for a = (step-side s isa plans) for b = (step-side s isa floor)
          when (or a b) collect (list (step-name s) a b)))

  (defun step-insn-host (isa insn)
    "the DEFHOST of INSN, its reference what the DEFINSN of ISA says"
    (destructuring-bind (ops out imms form) (step-insn-parts (find-insn isa (if (consp insn) (car insn) insn)))
      `(defhost ,@(step-insn-head insn ops out)
         (let (,@(unless (assoc (car out) ops) `((,(car out) 0)))
               ,@(loop for (n) in imms for v in (cdr (if (consp insn) insn (list insn))) collect (list n v)))
           (catch 'step-raise ,form ,(car out))))))
  (defun step-insn-head (insn ops out)
    "the name, the parameters and the type of INSN's DEFHOST"
    (flet ((type-of-part (o) `(unsigned-byte ,(if (>= (cdr o) 128) (cdr o) 64))))
      (list (step-insn-name insn) (mapcar (lambda (o) (list (car o) (type-of-part o))) ops)
            (and out (type-of-part out)))))

  ;; ---- an instruction in C ------------------------------------------------------------------------

  (defun step-c-name (insn)
    "the C function of INSN's DEFHOST, as ctil calls it"
    (substitute #\_ #\- (string-downcase (symbol-name (step-insn-name insn)))))

  (defun step-asm-text (i refs values)
    "instruction I in the assembler of an ISA whose DEFINSN has its text (:asm), operands last to first (AT&T's order):
     REFS ((operand . C's reference) ...), VALUES the immediates. Fixed general registers are implicit in the
     constraint list and omitted from the assembly operand list; zero-operand forms emit the mnemonic alone."
    (let* ((text (getf (insn-props i) :asm))
           (space (position #\Space text))
           (mnem (string-downcase (subseq text 0 space)))
           (args (reverse (loop for o in (insn-operands i)
                                unless (and (eq (second o) :fixed) (same-name-p (third o) 'gpr))
                                  collect (if (assoc (first o) values)
                                              (format nil "$~D" (cdr (assoc (first o) values)))
                                              (cdr (assoc (first o) refs)))))))
      (if args
          (format nil "\"~A ~{~A~^, ~}\"" mnem args)
          (format nil "\"~A\"" mnem))))

  (defun step-asm-word (i refs values)
    "instruction I as its word: the numbers of its registers are the assembler's to fill in"
    (let ((word (apply #'isa-encode (insn-isa i) (insn-name i)
                       (loop for (n . v) in values append (list (intern (symbol-name n) :keyword) v)))))
      (format nil "CTIL_STEP_WORD(\"0x~8,'0x~{ | (.Lstep_~A << ~D)~}\")" word
              (loop for (o . r) in refs append (list r (second (find o (insn-fields i) :key #'first)))))))

  (defun step-c-type (o) (if (>= (cdr o) 128) (format nil "CTIL_N(u~D)" (cdr o)) "uint64_t"))
  (defun step-c-vector (o name)
    "the C name for O's bits of NAME (stepv, step_in, step_out), which stands alone for 128"
    (format nil "CTIL_N(~A~[~:;~:*~D~])" name (if (= (cdr o) 128) 0 (cdr o))))
  (defun step-c-letter (o) (cond ((< (cdr o) 128) "\"r\"") ((= (cdr o) 512) "CTIL_STEP_R512") (t "CTIL_STEP_R")))

  (defun step-insn-c (isa insn)
    "the inline C function of INSN's DEFHOST (value-producing or no-result effect/hint)"
    (let* ((l (if (consp insn) insn (list insn))) (i (find-insn isa (car l)))
           (asm-p (stringp (getf (insn-props i) :asm))))
      (destructuring-bind (ops out imms form) (step-c-parts i)
        (declare (ignore form))
        (let* ((values (loop for (n) in imms for v in (cdr l) collect (cons n v)))
               (c (lambda (o) (substitute #\_ #\% (string-downcase (symbol-name (car o))))))
               (value (lambda (o) (if (>= (cdr o) 128) (format nil "~A(~A)" (step-c-vector o "step_in") (funcall c o)) (funcall c o))))
               (params (if ops
                           (format nil "~{~A~^, ~}" (mapcar (lambda (o) (format nil "~A ~A" (step-c-type o) (funcall c o))) ops))
                           "void")))
          (if (null out)
              (let* ((refs (loop for o in ops for k from 0
                                 collect (cons (car o) (format nil "%~A~D" (if (and asm-p (< (cdr o) 128)) (ecase (cdr o) (64 "q") (32 "k") (16 "w") (8 "b")) "")
                                                               k))))
                     (asm (if asm-p (step-asm-text i refs values) (step-asm-word i refs values)))
                     (ins (loop for o in ops
                                for fixed = (getf (cdddr (cddr (find (car o) (insn-operands i) :key #'first))) :fixed)
                                collect (format nil "~A (~A)"
                                                (if fixed (step-fixed-letter fixed (cdr o)) (step-c-letter o))
                                                (funcall value o)))))
                (format nil "CTIL_INLINE void CTIL_N(~A)(~A)~%{~%	__asm__ __volatile__(~A : :~@[ ~{~A~^, ~}~] : \"memory\");~%}~%"
                        (step-c-name insn) params asm ins))
              (let* ((in (assoc (car out) ops))       ; the result's register is an input too
                     (all (cons out (remove (car out) ops :key #'car)))
                     ;; an ISA whose DEFINSN has its text names a general register by the operand's width
                     (refs (loop for o in all for k from 0
                                 collect (cons (car o) (format nil "%~A~D" (if (and asm-p (< (cdr o) 128)) (ecase (cdr o) (64 "q") (32 "k") (16 "w") (8 "b")) "")
                                                               k)))))
                (format nil "CTIL_INLINE ~A CTIL_N(~A)(~A)~%{~%	~A r~A;~%	~
                             __asm__(~A : \"~A\" ~A (r)~{ : ~A~});~%	return ~A;~%}~%"
                        (step-c-type out) (step-c-name insn) params
                        (if (>= (cdr out) 128) (step-c-vector out "stepv") "uint64_t")
                        (if in (format nil " = ~A" (funcall value in)) "")
                        (if asm-p (step-asm-text i refs values) (step-asm-word i refs values))
                        (if in "+" "=") (step-c-letter out)
                        (when (cdr all)
                          (list (format nil "~{~A~^, ~}"
                                        (loop for o in (cdr all)
                                              for fixed = (getf (cdddr (cddr (find (car o) (insn-operands i) :key #'first))) :fixed)
                                              collect (format nil "~A (~A)"
                                                              (if fixed (step-fixed-letter fixed (cdr o)) (step-c-letter o))
                                                              (funcall value o))))))
                        (if (>= (cdr out) 128) (format nil "~A(r)" (step-c-vector out "step_out")) "r"))))))))

  (defun step-fixed-letter (n &optional (bits 128))
    "the C compiler's letters for the one register N that an instruction reads whatever its fields say"
    (if (>= bits 128)
        (if (eql n 0) "\"Yz\"" (error "STEP-INSN-C: no letter for a vector register ~S that is fixed" n))
        (case n
          (0 "\"a\"")
          (1 "\"c\"")
          (2 "\"d\"")
          (3 "\"b\"")
          (otherwise (error "STEP-INSN-C: no letter for a general register ~S that is fixed" n)))))

  (defun step-insn-c-none (isa insn)
    "the same for a C compiler that cannot take it, which never runs it (HOST-STEP-ASM)"
    (destructuring-bind (ops out &rest rest) (step-c-parts (find-insn isa (if (consp insn) (car insn) insn)))
      (declare (ignore rest))
      (let ((params (if ops
                        (format nil "~{~A~^, ~}" (loop for o in ops for i from 0 collect (format nil "~A a~D" (step-c-type o) i)))
                        "void")))
        (if (null out)
            (format nil "CTIL_INLINE void CTIL_N(~A)(~A) { ~{(void)a~D; ~}}~%"
                    (step-c-name insn) params (loop for nil in ops for i from 0 collect i))
            (format nil "CTIL_INLINE ~A CTIL_N(~A)(~A) { ~{(void)a~D; ~}return ~A; }~%"
                    (step-c-type out) (step-c-name insn) params
                    (loop for nil in ops for i from 0 collect i)
                    (if (>= (cdr out) 128)
                        (format nil "CTIL_N(mk~D)(~{~D~^, ~})" (cdr out) (make-list (floor (cdr out) 64) :initial-element 0))
                        "0"))))))

  (defun step-write-c (isa plans)
    "stepgen.h: the C of the instructions of PLANS, to *STANDARD-OUTPUT*"
    (format t "/* stepgen.h - the instructions that this build's kernels run (cmake/stepsc.lisp). */~%#if CTIL_STEP_ASM~%")
    (dolist (i (step-plans-insns plans)) (format t "~A" (step-insn-c isa i)))
    (format t "#else~%")
    (dolist (i (step-plans-insns plans)) (format t "~A" (step-insn-c-none isa i)))
    (format t "#endif~%"))

  (defun step-write-lisp (isa plans floor)
    "stepspl.lisp: PLANS, FLOOR, how many side by side (STEP-SIDES) and their instructions as DEFHOSTs. A kit has no ISA package of its host, so no reference"
    (format t ";;;; stepspl.lisp - what this build's host runs of the kernels' steps (cmake/steps.lisp, core/step.lisp).~%~%")
    (format t "(in-package :core)~%~%(eval-when (:compile-toplevel :load-toplevel :execute)~%  (setq *step-plans* '(~{~S~^~%                       ~})~%        *step-floor* '(~{~S~^~%                       ~})~%        *step-sides* '~S))~%"
            (step-plans-hosts plans (and (step-asks-p isa) isa)) (step-plans-hosts floor)
            (step-sides isa plans floor))
    (dolist (i (step-plans-insns (append plans floor)))
      (destructuring-bind (ops out &rest rest) (step-insn-parts (find-insn isa (if (consp i) (car i) i)))
        (declare (ignore rest))
        (format t "(defhost~{ ~(~A~)~}~%  (error \"~(~A~): only the kit's C runs it\"))~%" (step-insn-head i ops out) (step-insn-name i)))))
  )

;; the kernel KERNEL's text again as NEW, with the plans in the variable PLANS in place of the build's: NEW/HOST and NEW/TEXT
(defmacro define-kernel-as (new kernel plans)
  (let ((*step-plans* (symbol-value plans)) (*kernels* *kernels*))
    (macroexpand-1 `(define-kernel ,new ,@(or (cdr (assoc kernel *kernels*)) (error "no kernel ~S" kernel))))))

;; what the instructions of ISA need of a host: NEEDS a function of a DEFINSN, its features beyond those of every host of
;; the ISA; HAS whether the build knows that each CPU it is for has a feature; PROBED whether it knows them by asking the CPU
;; that it is made on; PROBES how a running program asks for one, ((feature . probe) ...), a probe (:cpuid leaf subleaf
;; register bit) or (:a64 bit) (HOST-STEP-HAS). What needs a feature without a probe is used only where HAS says yes.
;; PRICE a function of a DEFINSN, (latency cycles) by the build's cost model, the cycles that it keeps its units from another
;; one, or nil where the model has none (STEP-SIDES)
(defmacro define-step-host (isa &key needs has probed probes probe-encoders price)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     ,@(loop for (kind . enc) in probe-encoders
             collect `(register-step-probe-encoder ',kind ',enc))
     (setq *step-hosts* (acons ',isa (list :needs ,needs :has ,has :probed ,probed :probes ,probes :price ,price)
                               (remove ',isa *step-hosts* :key #'car)))))
