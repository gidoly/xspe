;;;; handles.lisp - a GPU program's bindless texture handles traced back through its description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A texture instruction of a GPU program can name its texture by a handle in a register (a bindless
;;;; handle: SM53's TEX.B, TLD.B, TXQ.B). The translator (spvxl.lisp, :track-handle) asks where that
;;;; value came from, so that the presenter can read it at the draw: an immediate, a word of a constant
;;;; bank, or the sum (or the OR) of two of these. DEFINE-HANDLE-TRACKER makes that function from the
;;;; ISA's description, not from a decoder written again by hand: at build time, symexec (symexec.lisp)
;;;; gives each instruction's writes of the general registers as expressions over its fields, the
;;;; registers it reads, and the ISA's constant banks; each write's value is compiled into code over the
;;;; tags below. At run time the tracker walks back from the texture instruction, as the hand-written
;;;; trackers did (src/sys/nx/gpuvk.lisp before, src/isa/nvsass/sm86-host.lisp, src/isel/mxdx12.lisp):
;;;;
;;;;   - in a block, from the last instruction before PC to the first: the first one whose description
;;;;     writes the register gives the value; its guard must be 1 (an instruction that may not run
;;;;     stops the walk), and a guard of 0 is an instruction that never runs, which writes nothing;
;;;;   - at the start of a block, each predecessor (the structured CFG of gpuxlf.lisp) is walked, and
;;;;     their tags must agree;
;;;;   - an instruction whose writes the description does not say (a general register by an index that
;;;;     is not a field expression, or a body symexec cannot follow) may write any register: the walk
;;;;     stops with 0. So does a depth past 12, or a value the tags cannot hold.
;;;;
;;;; A value is compiled by its form: an expression of the fields (and of the word INSN) is a number;
;;;; a read of a general register is the walk of that register from the instruction before; WRAP, +,
;;;; LOGIOR, LOGAND, LOGXOR, LOGNOT, * and ASH of immediates are immediates (32 bits); + and LOGIOR of a
;;;; constant word and an immediate or a second word are the combined tags (HTAG-COMBINE); a word of a
;;;; constant bank array (:arrays, (AREF array (+ (* bank words) word))) is a bank tag; an IF on the
;;;; fields chooses at run time. Any other form is 0: the handle is not resolved, and the translator
;;;; refuses the texture, as it said before.
;;;;
;;;; The tags, one 64-bit word each (0: not resolved): bit 63 set; bits 62-60 the mode: 1 the word OFF1
;;;; of bank BANK1, 2 two words combined by OP (bit 59: 0 OR, 1 ADD), 3 the 32-bit immediate IMM, 4 a
;;;; word combined with IMM; bits 4-0 BANK1, 18-5 OFF1, 24-20 BANK2, 38-25 OFF2, or 51-20 IMM.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-handle-tracker
            htag-make htag-mode htag-op htag-bank1 htag-off1 htag-bank2 htag-off2 htag-imm htag-combine)
          :isel))

;;; ---- the tags, at run time --------------------------------------------------------------------------

(defun htag-make (mode op bank1 off1 bank2 off2 imm)
  "the tag of MODE (1 a bank word, 2 two words by OP, 3 the immediate IMM, 4 a word and IMM by OP)"
  (declare (type (unsigned-byte 8) mode op bank1 bank2)
           (type (unsigned-byte 32) off1 off2 imm))
  (logior (ash 1 63)
          (ash (logand mode 7) 60)
          (ash (logand op 1) 59)
          (logand bank1 31)
          (ash (logand off1 #x3FFF) 5)
          (if (or (= mode 3) (= mode 4))
              (ash (logand imm #xFFFFFFFF) 20)
              (logior (ash (logand bank2 31) 20) (ash (logand off2 #x3FFF) 25)))))

(defun htag-mode (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 3 60) tag))
(defun htag-op (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 1 59) tag))
(defun htag-bank1 (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 5 0) tag))
(defun htag-off1 (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 14 5) tag))
(defun htag-bank2 (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 5 20) tag))
(defun htag-off2 (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 14 25) tag))
(defun htag-imm (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 32 20) tag))

(defun htag-of (v)
  "the immediate tag of the value V (its low 32 bits)"
  (declare (type (unsigned-byte 64) v))
  (htag-make 3 0 0 0 0 0 (logand v #xFFFFFFFF)))

(defun htag-imm-p (tag)
  "is TAG an immediate?"
  (declare (type (unsigned-byte 64) tag))
  (and (/= tag 0) (= (htag-mode tag) 3)))

(defun htag-combine (op t1 t2)
  "the tags T1 and T2 combined by OP (0 OR, 1 ADD), 0 when no tag holds the result"
  (declare (type (unsigned-byte 8) op) (type (unsigned-byte 64) t1 t2))
  (when (or (= t1 0) (= t2 0)) (return-from htag-combine 0))
  (let ((m1 (htag-mode t1)) (m2 (htag-mode t2)))
    (declare (type (unsigned-byte 8) m1 m2))
    (when (and (= m1 3) (= m2 3))
      (let* ((a (htag-imm t1)) (b (htag-imm t2))
             (v (logand (if (= op 0) (logior a b) (+ a b)) #xFFFFFFFF)))
        (declare (type (unsigned-byte 32) a b v))
        (return-from htag-combine (htag-make 3 0 0 0 0 0 v))))
    (when (and (= m2 3) (= (htag-imm t2) 0)) (return-from htag-combine t1))
    (when (and (= m1 3) (= (htag-imm t1) 0)) (return-from htag-combine t2))
    (when (and (= m1 3) (/= m2 3))
      (let ((tmp t1)) (setq t1 t2 t2 tmp m1 m2 m2 3)))
    (cond ((and (= m1 1) (= m2 1))
           (htag-make 2 op (htag-bank1 t1) (htag-off1 t1) (htag-bank1 t2) (htag-off1 t2) 0))
          ((and (= m1 1) (= m2 3))
           (htag-make 4 op (htag-bank1 t1) (htag-off1 t1) 0 0 (htag-imm t2)))
          ((and (= m1 4) (= m2 3) (= (htag-op t1) op))
           (let* ((a (htag-imm t1)) (b (htag-imm t2))
                  (v (logand (if (= op 0) (logior a b) (+ a b)) #xFFFFFFFF)))
             (declare (type (unsigned-byte 32) a b v))
             (htag-make 4 op (htag-bank1 t1) (htag-off1 t1) 0 0 v)))
          (t 0))))

(defun htag-imm-op (op t1 t2)
  "the immediate of OP (0 AND, 1 XOR, 2 MUL) on the immediates T1 and T2, else 0"
  (declare (type (unsigned-byte 8) op) (type (unsigned-byte 64) t1 t2))
  (if (and (htag-imm-p t1) (htag-imm-p t2))
      (let ((a (htag-imm t1)) (b (htag-imm t2)))
        (declare (type (unsigned-byte 32) a b))
        (htag-of (case op (0 (logand a b)) (1 (logxor a b)) (t (logand (* a b) #xFFFFFFFF)))))
      0))

(defun htag-shift (t1 n)
  "the immediate T1 shifted by N bits (left where N > 0), else 0"
  (declare (type (unsigned-byte 64) t1) (type (signed-byte 32) n))
  (if (htag-imm-p t1)
      (let ((a (htag-imm t1)))
        (declare (type (unsigned-byte 32) a))
        (cond ((>= n 32) (htag-of 0))
              ((<= n -32) (htag-of 0))
              ((>= n 0) (htag-of (logand (ash a n) #xFFFFFFFF)))
              (t (htag-of (ash a n)))))
      0))

(defun htag-wrap (t1 n)
  "the tag T1 cut to N bits: itself where N is 32 or more, an immediate's low N bits, else 0"
  (declare (type (unsigned-byte 64) t1) (type (unsigned-byte 8) n))
  (cond ((= t1 0) 0)
        ((>= n 32) t1)
        ((htag-imm-p t1) (htag-of (logand (htag-imm t1) (- (ash 1 n) 1))))
        (t 0)))

(defun htag-not (t1)
  "the immediate T1's 32-bit complement, else 0"
  (declare (type (unsigned-byte 64) t1))
  (if (htag-imm-p t1) (htag-of (logand (lognot (htag-imm t1)) #xFFFFFFFF)) 0))

(defun htag-word (ix words)
  "the tag of word IX of a bank array of WORDS words a bank, 0 past bank 31 or past 14 bits"
  (declare (type (unsigned-byte 64) ix) (type (unsigned-byte 32) words))
  (let ((bank (floor ix words)) (off (mod ix words)))
    (if (and (< bank 32) (< off 16384))
        (htag-make 1 0 bank off 0 0 0)
        0)))

;;; ---- the tracker, made at build time -------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun htrack-static-p (x fields)
    "is X known from the instruction's word alone: built of FIELDS, INSN, numbers, constants and quoted
     data by functions of CL and core?"
    (cond ((integerp x) t)
          ((member x '(t nil)) t)
          ((eq x 'insn) t)
          ((symbolp x) (or (and (member x fields) t)
                           (and (not (keywordp x)) (constantp x) (integerp (symbol-value x)))))
          ((atom x) nil)
          ((eq (car x) 'quote) t)
          ((not (symbolp (car x))) nil)
          ((keywordp (car x)) nil)
          ((member (car x) '(aref svref)) nil)
          ;; a choice and the logic of tests, as symexec leaves them (CL's OR and AND expand to IF)
          ((member (car x) '(if and or not)) (every (lambda (a) (htrack-static-p a fields)) (cdr x)))
          ((not (fboundp (car x))) nil)
          (t (every (lambda (a) (htrack-static-p a fields)) (cdr x)))))

  (defun htrack-tag (form kind)
    "FORM (of KIND :int or :tag) as a form of a tag"
    (if (eq kind :int) `(htag-of (logand ,form #xFFFFFFFFFFFFFFFF)) form))

  (defun htrack-compile (x fields arrays walk)
    "-> (values form kind): X (a value symexec gives) as a form of a number (:int, X known from the word)
     or of a tag (:tag); nil when no tag holds it. WALK: a function of a register form -> the form of
     that register's walk from the instruction before; ARRAYS: ((array words) ...), the constant banks"
    (labels ((c (y) (htrack-compile y fields arrays walk))
             (tag (y) (multiple-value-bind (f k) (c y) (and f (htrack-tag f k))))
             (fold (op args)
               ;; + and LOGIOR, two at a time
               (let ((acc nil) (acc-kind nil))
                 (dolist (a args (values acc acc-kind))
                   (multiple-value-bind (f k) (c a)
                     (unless f (return-from fold nil))
                     (cond ((null acc) (setq acc f acc-kind k))
                           ((or (and (eq acc-kind :tag) (eql acc 0))
                                (and (eq k :tag) (eql f 0)))
                            (return-from fold (values 0 :tag)))
                           ((and (eq acc-kind :int) (eq k :int))
                            (setq acc (list (if (= op 0) 'logior '+) acc f)))
                           (t (setq acc `(htag-combine ,op ,(htrack-tag acc acc-kind) ,(htrack-tag f k))
                                    acc-kind :tag))))))))
      (cond
        ((htrack-static-p x fields) (values x :int))
        ((atom x) nil)
        ((and (eq (car x) :reg) (= (length x) 2) (htrack-static-p (second x) fields))
         (values (funcall walk (second x)) :tag))
        ((and (eq (car x) 'wrap) (= (length x) 3) (integerp (second x)))
         (let ((f (tag (third x))))
           (cond ((null f) nil)
                 ((eql f 0) (values 0 :tag))
                 (t (values `(htag-wrap ,f ,(second x)) :tag)))))
        ((and (eq (car x) '+) (cdr x)) (fold 1 (cdr x)))
        ((and (eq (car x) 'logior) (cdr x)) (fold 0 (cdr x)))
        ((and (member (car x) '(logand logxor *)) (= (length x) 3))
         (let ((a (tag (second x))) (b (tag (third x))))
           (cond ((or (null a) (null b)) nil)
                 ((or (eql a 0) (eql b 0)) (values 0 :tag))
                 (t (values `(htag-imm-op ,(case (car x) (logand 0) (logxor 1) (t 2)) ,a ,b) :tag)))))
        ((and (eq (car x) 'lognot) (= (length x) 2))
         (let ((a (tag (second x))))
           (cond ((null a) nil)
                 ((eql a 0) (values 0 :tag))
                 (t (values `(htag-not ,a) :tag)))))
        ((and (eq (car x) 'ash) (= (length x) 3) (htrack-static-p (third x) fields))
         (let ((a (tag (second x))))
           (cond ((null a) nil)
                 ((eql a 0) (values 0 :tag))
                 (t (values `(htag-shift ,a ,(third x)) :tag)))))
        ((and (eq (car x) 'if) (<= 3 (length x) 4) (htrack-static-p (second x) fields))
         (multiple-value-bind (fa ka) (c (third x))
           (multiple-value-bind (fb kb) (c (fourth x))
             (cond ((and (null fa) (null fb)) nil)
                   ((and (eq ka :int) (eq kb :int))
                    (if (equal fa fb)
                        (values fa :int)
                        (values `(if ,(second x) ,fa ,fb) :int)))
                   (t (let ((ta (if fa (htrack-tag fa ka) 0))
                            (tb (if fb (htrack-tag fb kb) 0)))
                        (if (equal ta tb)
                            (values ta :tag)
                            (values `(if ,(second x) ,ta ,tb) :tag))))))))
        ((and (eq (car x) 'aref) (= (length x) 3) (assoc (second x) arrays))
         (let ((ix (tag (third x))) (words (second (assoc (second x) arrays))))
           (and ix (values `(let ((tg ,ix))
                              (if (htag-imm-p tg) (htag-word (htag-imm tg) ,words) 0))
                           :tag))))
        (t nil))))

  (defun htrack-writes (insn)
    "-> ((index-form . value) ...) INSN's writes of the general registers, latest first and each register
     once, or :any when the description does not say which it writes"
    (let ((w (handler-free-guest-writes insn)) (out nil) (seen nil))
      (when (eq w :any) (return-from htrack-writes :any))
      (dolist (p w (nreverse out))
        (cond ((eq (car p) :unsupported) (return-from htrack-writes :any))
              ((and (consp (car p)) (eq (caar p) :reg))
               (let ((ix (second (car p))))
                 (unless (htrack-static-p ix (mapcar #'first (insn-fields insn)))
                   (return-from htrack-writes :any))
                 (unless (member ix seen :test #'equal)
                   (push ix seen)
                   (push (cons ix (cdr p)) out))))))))

  (defun handler-free-guest-writes (insn)
    "GUEST-WRITES of INSN with no field assumed, latest first; :any where symexec cannot follow it"
    (let ((w (guest-writes insn nil)))
      (if (some (lambda (p) (eq (car p) :unsupported)) w) :any w)))

  (defconstant +htrack-value-nodes+ 600
    "the most conses a write's compiled value may have: a larger one (a texture fetch's, a conversion's
     choice of every mode) holds no handle a tag can say, and is read as not resolved")

  (defun htrack-nodes (x)
    "the conses of X as a tree, counted up to +HTRACK-VALUE-NODES+ + 1"
    (let ((n 0))
      (labels ((walk (y)
                 (when (and (consp y) (<= n +htrack-value-nodes+))
                   (incf n)
                   (walk (car y))
                   (walk (cdr y)))))
        (walk x))
      n))

  (defun htrack-clause (insn walk arrays guard-fn)
    "the code of INSN's case in the walk: its fields bound from the word W; where REG is one of the
     registers it writes, the guard (GUARD-FN w): 0 the instruction never runs (the walk goes on), not
     1 the walk stops with 0, 1 the walk's result is the write's value as a tag (0 where no tag holds it)"
    (let* ((fields (insn-fields insn))
           (names (mapcar #'first fields))
           (writes (htrack-writes insn))
           (binds `((insn w) ,@(mapcar (lambda (f) `(,(first f) (ldb (byte ,(third f) ,(second f)) w))) fields))))
      (cond
        ((eq writes :any) '(return-from htrack-walk 0))
        ((null writes) nil)
        (t
         (let ((values (loop for wr in writes
                             for f = (multiple-value-bind (f k) (htrack-compile (cdr wr) names arrays walk)
                                       (and f (htrack-tag f k)))
                             when (and f (not (eql f 0)) (<= (htrack-nodes f) +htrack-value-nodes+))
                               collect (list (car wr) f))))
           `(let ,binds
              (declare (ignorable insn ,@names))
              (when (or ,@(mapcar (lambda (wr) `(= reg ,(car wr))) writes))
                (let ((g (,guard-fn w)))
                  (declare (type (unsigned-byte 64) g))
                  (unless (and (htag-imm-p g) (= (htag-imm g) 0))
                    (return-from htrack-walk
                      ,(if values
                           `(if (and (htag-imm-p g) (= (htag-imm g) 1))
                                (cond ,@(mapcar (lambda (v) `((= reg ,(first v)) ,(second v))) values)
                                      (t 0))
                                0)
                           0)))))))))))

  (defun htrack-guard-tag (isa guard)
    "the form of the tag of the guard (GUARD insn) of ISA's instructions: an immediate 1 where the
     instruction runs, 0 where it never does, else not resolved"
    (if (null guard)
        '(htag-of 1)
        (let* ((*isa-context* isa)
               (v (sx (canon (list guard 'insn)) nil nil)))
          (multiple-value-bind (f k) (htrack-compile v nil nil (lambda (r) (declare (ignore r)) 0))
            (if f (htrack-tag f k) 0))))))

(defmacro define-handle-tracker (name &key isa decode guard skip arrays (code-words 4096) (zero 255))
  "(NAME code i-block b-start b-end i-term i-a exitb pc reg) -> the tag of the value of general register
   REG at the instruction at word PC of the program CODE, 0 when not resolved (the header). ISA: the
   GPU ISA; DECODE: its decoder (word -> instruction index); GUARD: the macro of an instruction's guard
   (1 where it runs); SKIP: the macro (SKIP pc code) of a word that is not an instruction (SM53's
   scheduling words); ARRAYS: ((array words) ...), its constant banks; ZERO: the register that reads 0"
  (let* ((insns (isa-insn-list isa))
         (bytes (floor (core::isa-width (find-isa isa)) 8))
         (guard-tag (htrack-guard-tag isa guard))
         (guard-fn (intern (format nil "~A-GUARD" (symbol-name name)) (symbol-package name)))
         (walk-name (intern (format nil "~A-WALK" (symbol-name name)) (symbol-package name)))
         (walk (lambda (r) `(,walk-name code i-block b-start b-end i-term i-a exitb b prev ,r (+ depth 1) visited)))
         (clauses nil))
    (dolist (i insns)
      (let ((cl (htrack-clause i walk arrays guard-fn)))
        (when cl
          (let ((same (find cl clauses :key #'cdr :test #'equal)))
            (if same
                (push (insn-index i) (car same))
                (push (cons (list (insn-index i)) cl) clauses))))))
    (let ((body (subst walk-name 'htrack-walk
                       `(case idx ,@(mapcar (lambda (c) (list (sort (copy-list (car c)) #'<) (cdr c)))
                                            (reverse clauses))))))
      `(progn
         (defun ,guard-fn (w)
           "the tag of the guard of the instruction word W: an immediate 1 where it runs, 0 where it never does"
           (declare (type (unsigned-byte 64) w))
           (let ((insn w))
             (declare (type (unsigned-byte 64) insn) (ignorable insn))
             ,guard-tag))
         (defun ,walk-name (code i-block b-start b-end i-term i-a exitb b end-pc reg depth visited)
           "the tag of register REG walked back from the word END-PC (#xFFFFFFFF: from the predecessors
            only) in block B, 0 when not resolved"
           (declare (type (simple-array (unsigned-byte 64) (,code-words)) code)
                    (type (simple-array (unsigned-byte 32) (,code-words)) i-block i-a)
                    (type (simple-array (unsigned-byte 8) (,code-words)) i-term)
                    (type (simple-array (unsigned-byte 32) (,+scfg-blocks+)) b-start b-end)
                    (type (unsigned-byte 32) exitb b end-pc reg depth)
                    (type (unsigned-byte 64) visited))
           ;; Keep ctil from cloning walk across constant b/end-pc/reg/depth/visited values.
           (setq b b end-pc end-pc reg reg depth depth visited visited)
           (when (= reg ,zero) (return-from ,walk-name (htag-of 0)))
           (when (> depth 12) (return-from ,walk-name 0))
           (let ((start (aref b-start b)) (i end-pc))
             (declare (type (unsigned-byte 32) start i))
             (unless (= end-pc #xFFFFFFFF)
               (loop
                 (when (and (<= i end-pc) ,(if skip `(= (,skip (* i ,bytes) 0) 0) t))
                   (let* ((w (aref code i)) (idx (,decode w))
                          (prev (if (> i start) (- i 1) #xFFFFFFFF)))
                     (declare (type (unsigned-byte 64) w) (type (signed-byte 32) idx)
                              (type (unsigned-byte 32) prev) (ignorable prev))
                     (when (< idx 0) (return-from ,walk-name 0))
                     ,body))
                 (when (<= i start) (return))
                 (setq i (- i 1))))
             ;; the start of the block: each predecessor's walk, which must agree
             (when (or (= b 0) (>= b 64) (logbitp b visited))
               (return-from ,walk-name 0))
             (let ((next-vis (logior visited (ash 1 b))) (agreed 0) (npreds 0))
               (declare (type (unsigned-byte 32) npreds) (type (unsigned-byte 64) next-vis agreed))
               (dotimes (pb exitb)
                 (let* ((pe (aref b-end pb)) (ptm (aref i-term pe))
                        (edge (or (and (or (= ptm 0) (= ptm 2) (= ptm 5)) (= (+ pe 1) start))
                                  (and (or (= ptm 1) (= ptm 2)) (= (aref i-block (aref i-a pe)) b)))))
                   (declare (type (unsigned-byte 32) pe) (type (unsigned-byte 8) ptm))
                   (when edge
                     (setq npreds (+ npreds 1))
                     (let ((tp (,walk-name code i-block b-start b-end i-term i-a exitb pb pe reg (+ depth 1) next-vis)))
                       (declare (type (unsigned-byte 64) tp))
                       (when (= tp 0) (return-from ,walk-name 0))
                       (if (= agreed 0)
                           (setq agreed tp)
                           (unless (= agreed tp) (return-from ,walk-name 0)))))))
               (if (> npreds 0) agreed 0))))
         (defun ,name (code i-block b-start b-end i-term i-a exitb pc reg)
           "the tag of the bindless handle in register REG at the word PC, 0 when not resolved"
           (declare (type (simple-array (unsigned-byte 64) (,code-words)) code)
                    (type (simple-array (unsigned-byte 32) (,code-words)) i-block i-a)
                    (type (simple-array (unsigned-byte 8) (,code-words)) i-term)
                    (type (simple-array (unsigned-byte 32) (,+scfg-blocks+)) b-start b-end)
                    (type (unsigned-byte 32) exitb pc reg))
           (when (or (= pc 0) (= reg ,zero)) (return-from ,name 0))
           (let* ((b (aref i-block pc)) (start (aref b-start b)))
             (declare (type (unsigned-byte 32) b start))
             (,walk-name code i-block b-start b-end i-term i-a exitb
                         b (if (> pc start) (- pc 1) #xFFFFFFFF) reg 0 0)))))))
