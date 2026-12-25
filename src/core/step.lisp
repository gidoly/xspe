;;;; step.lisp - a kernel's steps: pure functions of words, each run by the host instruction that computes it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A kernel (a hash, a checksum, a cipher over blocks of memory) is one text in Lisp for every host. Its loops
;;;; and its registers are the compiler's. What no compiler finds is that a CPU has an instruction for two rounds
;;;; of a hash: so the text names such parts, as functions of words that give words, one in terms of another:
;;;;   (define-step sha256-round  (32 (a b c d) (e f g h) k) ... (values ...))      ; one round, as the standard has it
;;;;   (define-step sha256-rounds2 (32 (a b c d) (e f g h) (k0 k1 k2 k3)) ... two of SHA256-ROUND)
;;;;   (define-step sha256-rounds4 (32 (a b c d) (e f g h) (k0 k1 k2 k3)) ... two of SHA256-ROUNDS2)
;;;; and the build looks for each among the host's DEFINSNs (stepplan.lisp): an instruction whose lanes hold the
;;;; step's words in some order and whose result is the step's. A64 has four rounds in two instructions, x86 two in
;;;; one, PowerPC none, and none of them is named here or in the kernel. A step that is found is its instructions;
;;;; one that is not is its own text, whose steps are looked at in turn. So a host with nothing has the kernel too.
;;;; Words in one list lie side by side in the kernel. That is no more than advice: a lane that an instruction does not
;;;; read takes the word of the list that stands there, so that a whole register goes in as it is. For this a step can
;;;; have words that its text does not use.
;;;; A list that begins with a number has words of that many bits; the results have the step's own width:
;;;;   (define-step crc32-word8   (32 crc (64 x)) ...)
;;;;   (define-step dot4x4        (32 (a b c d) (8 x0 ... x15) (7 y0 ... y15)) ...)
;;;; A width that no lane has (7) says what the words' values can be: they stand in the next lane that holds them. A step
;;;; whose words all stand alone, as the first, may be an instruction on general registers as well.
;;;;   (define-kernel name (params) body...)   the function NAME, its steps as this build found them
;;;;   (if-step name form other)               in a step: FORM where the build found the step NAME, or one of a list of
;;;;                                           names, else OTHER, for work that the hosts cut in two ways (SHA-1's E, alone
;;;;                                           or summed). It stands in the text itself: a Lisp may read a macro's template
;;;;                                           as calls of LIST, in which no form is seen before it is run
;;;;
;;;; A plan (what the search answers, <build>/gen/stepspl.lisp) is
;;;;   (:calls ((insn operand ...) ...)      each instruction and its operands: (width word ...) the words of a vector's
;;;;                                         lanes, lowest first: the number of one of the step's parameters, or nil for
;;;;                                         a lane that is free and has no word beside it; a number alone the word in a
;;;;                                         general register
;;;;    :outs ((call . lane) or p ...)       each of the step's results: a lane of a call's result, the whole of it
;;;;                                         (:all, a general register), or the number of the parameter that it is
;;;;    :probes (probe ...))                 in a build that asks its CPU, what to ask of it before
;;;;                                         (HOST-STEP-HAS). Such a build has a second list of plans, *STEP-FLOOR*, with
;;;;                                         what every CPU of the build has: for a kernel that is refused
;;;; An instruction is a function of values of 128 bits (a general register: 64), a DEFHOST (STEP-INSN-NAME): its
;;;; reference is the DEFINSN's own semantics, its C the instruction (<build>/gen/stepgen.h, tools/ctil/resolute/step).
;;;; Lanes are put together and taken apart by STEP-LANES and STEP-LANE, which the C compiler sees through: between two
;;;; steps nothing is left of them but the moves that the words need.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-step define-kernel find-step if-step
            with-step-words
            step-name step-width step-params step-widths step-groups step-body step-insn-name step-lanes step-lane
            *steps* *step-plans* *step-floor* *kernels*))

  (defstruct (step-info (:conc-name step-)) name width params widths groups body)

  (defun step-parse (width groups)
    "the parameter GROUPS of a DEFINE-STEP as ((width name ...) ...)"
    (mapcar (lambda (g) (cond ((atom g) (list width g)) ((integerp (car g)) g) (t (cons width g)))) groups))
  (defun step-lane-width (bits) "the lane that holds a word of BITS bits" (find-if (lambda (w) (<= bits w)) '(8 16 32 64)))
  (defun step-declare (step &optional (width #'step-lane-width) (ps (step-params step)))
    "the types of STEP's parameters, or of PS in their place: in a kernel the words are as wide as their lanes, for a width that
     no lane has would be a check of each word; the function of the step's name has it"
    `(declare ,@(mapcar (lambda (p w) `(type (unsigned-byte ,(funcall width w)) ,p)) ps (step-widths step)) (ignorable ,@ps)))

  (defvar *steps* nil "every STEP-INFO of the build, the latest first")
  (defvar *step-plans* nil "((step . plan) ...): the steps that this build's host has instructions for")
  (defvar *step-floor* nil
    "the same with only what every CPU of the build has, for a build that asks: when the answer is no")

  (defvar *kernels* nil "((name params . body) ...): the kernels' texts, for whoever compiles one with other plans")

  (defun find-step (name)
    (or (find name *steps* :key #'step-name) (error "no step ~S" name)))

  (defun step-insn-name (insn)
    "the DEFHOST of an instruction: INSN its name, or (name immediate ...)"
    (intern (format nil "HOST-STEP-~{~A~^-~}"            ; NAME~2, an instruction's other encoding, NAMEV2: it is a C name too
                    (mapcar (lambda (x) (substitute #\V #\~ (substitute-if #\- (lambda (c) (find c "./")) (format nil "~A" x))))
                            (if (consp insn) insn (list insn))))
            :core))

  (defun step-plan-form (step plan args)
    "a call of STEP with ARGS as PLAN's instructions"
    (let* ((w (step-width step))
           (ps (mapcar (lambda (p) (gensym (symbol-name p))) (step-params step)))
           (rs (mapcar (lambda (c) (declare (ignore c)) (gensym "R")) (getf plan :calls))))
      `(let ,(mapcar #'list ps args)
         ,(step-declare step #'step-lane-width ps)
         (let ,(mapcar (lambda (r c)
                         (list r (cons (first c)
                                       (mapcar (lambda (o)
                                                 (if (consp o)
                                                     `(step-lanes ,(car o) ,@(mapcar (lambda (l) (if (integerp l) (nth l ps) 0)) (cdr o)))
                                                     (nth o ps)))
                                               (rest c)))))
                rs (getf plan :calls))
           (declare ,@(loop for r in rs for k from 0
                            collect `(type (unsigned-byte ,(if (find (cons k :all) (getf plan :outs) :test #'equal) 64 128)) ,r)))
           (values ,@(mapcar (lambda (o)
                               (cond ((atom o) (nth o ps))
                                     ((eq (cdr o) :all) `(wrap ,w ,(nth (car o) rs)))
                                     (t `(step-lane ,w ,(nth (car o) rs) ,(cdr o)))))
                             (getf plan :outs)))))))

  (defun step-text-form (step args)
    "a call of STEP with ARGS as its text"
    `(let ,(mapcar #'list (step-params step) args)
       ,(step-declare step)
       ,@(step-body step)))

  (defun step-words-form (wide w ea vars body)
    "BODY with VARS the words of W bits that stand at EA one behind the other, the lowest byte first: each read by itself,
     or, WIDE, 128 bits of them at once"
    (let* ((at (gensym "EA")) (n (/ 128 w)) (many (if wide (* n (floor (length vars) n)) 0))
           (vs (loop for i below many by n for a = `(+ ,at ,(/ (* i w) 8))
                     collect (list (gensym "V") (if (mem-wide-p)
                                                    `(step-lanes 64 (mem-read 64 ,a :le) (mem-read 64 (+ ,a 8) :le))
                                                    `(host-step-read (wrap 32 ,a)))))))
      `(let ((,at ,ea))
         (declare (type (unsigned-byte 32) ,at))
         (let ,vs
           (declare (type (unsigned-byte 128) ,@(mapcar #'car vs)))
           (let ,(loop for v in vars for i from 0
                       collect (list v (if (< i many)
                                           `(step-lane ,w ,(car (nth (floor i n) vs)) ,(mod i n))
                                           `(mem-read ,w (+ ,at ,(/ (* i w) 8)) :le))))
             (declare (type (unsigned-byte ,w) ,@vars))
             ,@body)))))

  (defun step-any-p (names found) "whether one of NAMES, a step's name or a list of them, is in FOUND"
    (if (consp names) (some (lambda (n) (member n found)) names) (member names found)))

  (defun step-macros (plans)
    "MACROLET's definitions of the steps, each as PLANS has it, and with a plan of the words that they are read from. A step
     that the build found and PLANS has not is one that STEP-PLANS-OF did not see"
    (append (when plans
              `((with-step-words ((w ea &rest vars) &body body) (step-words-form t w ea vars body))
                (if-step (names form other) (if (step-any-p names ',(mapcar #'car *step-plans*)) form other))))
            (mapcar (lambda (s)
                      `(,(step-name s) (&rest args)
                        (let ((s (find-step ',(step-name s))) (plan ',(cdr (assoc (step-name s) plans))))
                          ,(if (and plans (assoc (step-name s) *step-plans*) (not (assoc (step-name s) plans)))
                               `(error "step ~A stands in a macro: a kernel names its steps in its own text (or in a step's)" ',(step-name s))
                               `(if plan (step-plan-form s plan args) (step-text-form s args))))))
                    *steps*))))

;; (with-step-words (w ea var ...) body...): the words of W bits at guest EA, as an instruction takes them where there is one
(defmacro with-step-words ((w ea &rest vars) &body body) (step-words-form nil w ea vars body))

;; (if-step names form other): FORM where the build found the step NAMES, or one of them, else OTHER
(defmacro if-step (names form other) (declare (ignore names form)) other)

;; (define-step name (width param ...) body...): a pure function of words of WIDTH bits, its values words of WIDTH bits.
;; A param is a name, or a list of names that lie side by side, before them the bits of each when they are not WIDTH
(defmacro define-step (name (width &rest groups) &body body)
  (let* ((groups (step-parse width groups))
         (step (make-step-info :name name :width width :params (mapcan (lambda (g) (copy-list (cdr g))) groups) :body body
                               :widths (loop for (w . names) in groups append (make-list (length names) :initial-element w))
                               :groups (mapcar #'cdr groups))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (export ',name)
         (setq *steps* (cons (make-step-info :name ',name :width ,width :params ',(step-params step) :widths ',(step-widths step)
                                             :groups ',(step-groups step) :body ',body)
                             (remove ',name *steps* :key #'step-name))))
       (declaim (inline ,name))
       (defun ,name ,(step-params step) ,(step-declare step #'identity) ,@body))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun step-plans-of (form)
    "the plans of the steps that FORM names, and of those in the text of a step that has none"
    (let ((seen nil) (out nil))
      (labels ((walk (x)
                 (cond ((and (consp x) (eq (car x) 'if-step))
                        (unless (= (length x) 4)         ; 'IF-STEP, as a reader has a template that it takes apart
                          (error "an IF-STEP stands in a macro's template: its place is a step's own text"))
                        (destructuring-bind (names form other) (cdr x)
                          (walk (if (step-any-p names (mapcar #'car *step-plans*)) form other))))
                       ((consp x) (walk (car x)) (walk (cdr x)))
                       ((and x (symbolp x) (not (member x seen)) (find x *steps* :key #'step-name))
                        (push x seen)
                        (let ((plan (assoc x *step-plans*)))
                          (if plan (push plan out) (walk (step-body (find-step x)))))))))
        (walk form))
      (nreverse out))))

;; a kernel: the function NAME, of PARAMS, whose steps are this build's (the plans of when it is defined: a body is read
;; when it is compiled, which is later). With instructions it is there twice, NAME/HOST with the steps as they were found
;; and NAME/TEXT without: for a C compiler that cannot take an instruction (tools/xcc), where the choice is a constant,
;; and in a build that asks its CPU, once, for one that lacks something; there NAME/FLOOR is the way with the steps that
;; every CPU has instructions for. (NAME/WAY) says which of them NAME is: 1 HOST, 2 FLOOR, 3 TEXT. NAME/ASKED keeps the
;; answer: threads that ask at the same time write the same one
(defmacro define-kernel (name params &body body)
  (push (list* name params body) *kernels*)
  (let* ((head (loop while (or (stringp (car body)) (and (consp (car body)) (eq (caar body) 'declare))) collect (pop body)))
         (plans (step-plans-of body))
         (probes (remove-duplicates (loop for (nil . plan) in plans append (getf plan :probes)) :test #'equal))
         (floor (and probes (let ((*step-plans* *step-floor*)) (step-plans-of body)))))
    (labels ((kernel (name plans) `(defun ,name ,params ,@head (macrolet ,(step-macros plans) ,@body)))
             (sub (part) (intern (format nil "~A/~A" name part) (symbol-package name)))
             (call (part) `(,(sub part) ,@params))
             (way (&rest form) `(defun ,(sub "WAY") () (the (unsigned-byte 32) (progn ,@form)))))
      (if (null plans)
          `(progn ,(way 3) ,(kernel name nil))
          `(progn
             ,(kernel (sub "HOST") plans) ,(kernel (sub "TEXT") nil)
             ,@(when floor (list (let ((*step-plans* *step-floor*)) (kernel (sub "FLOOR") floor))))
             ,@(if (null probes)
                   (list (way '(if (= (host-step-asm) 1) 1 3)))
                   (let ((asked (sub "ASKED")))
                     `((declaim (type (unsigned-byte 32) ,asked))
                       (defvar ,asked 0)
                       ,(way `(when (= ,asked 0)
                                (setq ,asked (cond ((= (host-step-asm) 0) 3)
                                                   ((and ,@(loop for (how . at) in probes
                                                                 collect `(= 1 (host-step-has ,@(ecase how
                                                                                                  (:cpuid `(1 ,@at))
                                                                                                  (:a64 `(2 0 0 0 ,@at)))))))
                                                    1)
                                                   (t ,(if floor 2 3)))))
                             asked))))
             (defun ,name ,params
               ,@head
               (let ((way (,(sub "WAY"))))
                 (declare (type (unsigned-byte 32) way))
                 (cond ((= way 1) ,(call "HOST")) ,@(when floor `(((= way 2) ,(call "FLOOR")))) (t ,(call "TEXT"))))))))))

;; 1 where the kit's C compiler takes the instructions of <build>/gen/stepgen.h
(defhost host-step-asm () (unsigned-byte 32) 0)

;; whether the CPU that the program runs on has a feature: HOW 1, bit BIT of register REG (0 EAX to 3 EDX) of CPUID leaf
;; LEAF, subleaf SUB; 2, bit BIT of HOST-A64-FEATURES (lib/hosts.lisp), whatever system says them. 0 where it cannot be asked
(defhost host-step-has ((how (unsigned-byte 32)) (leaf (unsigned-byte 32)) (sub (unsigned-byte 32)) (reg (unsigned-byte 32))
                        (bit (unsigned-byte 32)))
    (unsigned-byte 32)
  (progn how leaf sub reg bit 0))

;; the 16 bytes of guest memory at EA, the first the lowest: one question whether they are there in one piece
(defhost host-step-read ((ea (unsigned-byte 32))) (unsigned-byte 128)
  (logior (bswap 64 (host-mem-read64 ea)) (ash (bswap 64 (host-mem-read64 (wrap 32 (+ ea 8)))) 64)))
(storeless-hosts host-step-read)

;; ---- lanes: words into 128 bits, the lowest first, and one out of them (tools/ctil/resolute/step/step.h) ----

(defmacro define-step-lanes (&rest widths)
  `(progn
     ,@(loop for w in widths
             for ps = (loop for i below (floor 128 w) collect (intern (format nil "A~D" i) :core))
             collect `(defhost ,(intern (format nil "HOST-STEP-LANES~D" w) :core) ,(mapcar (lambda (p) `(,p (unsigned-byte ,w))) ps)
                          (unsigned-byte 128)
                        (logior ,@(loop for p in ps for i from 0 collect `(ash ,p ,(* i w)))))
             collect `(defhost ,(intern (format nil "HOST-STEP-LANE~D" w) :core) ((v (unsigned-byte 128)) (i (unsigned-byte 32)))
                          (unsigned-byte ,w)
                        (wrap ,w (ash v (- (* i ,w))))))))
(define-step-lanes 8 16 32 64)
(defmacro step-lanes (w &rest words) `(,(intern (format nil "HOST-STEP-LANES~D" w) :core) ,@words))
(defmacro step-lane (w v i) `(,(intern (format nil "HOST-STEP-LANE~D" w) :core) ,v ,i))
