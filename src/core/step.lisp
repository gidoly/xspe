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
;;;;   (if-step name form other)               in a kernel or a step: FORM where the build found the step NAME, or one of a
;;;;                                           list of names, else OTHER, for work that the hosts cut in two ways (SHA-1's E,
;;;;                                           alone or summed). It stands in the text itself: a Lisp may read a macro's
;;;;                                           template as calls of LIST, in which no form is seen before it is run
;;;; A step called with K times its words, each list K times as long, is K steps side by side, and its values are the first
;;;; one's, then the second's. The build cuts them into the widest instructions that it has: a CPU may do the same in each
;;;; 128 bits of 256 or 512. How many the text takes at once the build says too, from the host's instructions and its prices:
;;;;   (with-step-side (n name) form)          FORM is evaluated when the kernel is read, with N the number of steps NAME that
;;;;                                           this host has under way at once, and its value stands there; 1 in the text alone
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
;;;;    :wide ((k :calls .. :outs ..) ...)   the same for K steps side by side, 2 or 4, where the host has instructions that do
;;;;                                         in each 128 bits what one of 128 does: lanes and results as in one of them
;;;; An instruction is a function of values of 128 bits (a general register: 64), a DEFHOST (STEP-INSN-NAME): its
;;;; reference is the DEFINSN's own semantics, its C the instruction (<build>/gen/stepgen.h, tools/ctil/resolute/step).
;;;; Lanes are put together and taken apart by STEP-LANES and STEP-LANE, which the C compiler sees through: between two
;;;; steps nothing is left of them but the moves that the words need.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-step define-kernel find-step if-step
            with-step-words with-step-side
            step-name step-width step-params step-widths step-groups step-body step-insn-name step-lanes step-lane
            *steps* *step-plans* *step-floor* *step-sides* *kernels*))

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

  (defvar *step-sides* nil
    "((step with-plans with-floor) ...): how many of a step this build's host has under way at once (STEP-SIDES)")

  (defvar *kernels* nil "((name params . body) ...): the kernels' texts, for whoever compiles one with other plans")

  (defun find-step (name)
    (or (find name *steps* :key #'step-name) (error "no step ~S" name)))

  (defun step-insn-name (insn)
    "the DEFHOST of an instruction: INSN its name, or (name immediate ...)"
    (intern (format nil "HOST-STEP-~{~A~^-~}"            ; NAME~2, an instruction's other encoding, NAMEV2: it is a C name too
                    (mapcar (lambda (x) (substitute #\V #\~ (substitute-if #\- (lambda (c) (find c "./")) (format nil "~A" x))))
                            (if (consp insn) insn (list insn))))
            :core))

  (defun step-groups-form (step plan args)
    "steps STEP side by side, ARGS the words of each, by PLAN: the calls and results for as many"
    (let* ((w (step-width step)) (n (length args))
           (ps (mapcar (lambda (a) (declare (ignore a)) (mapcar (lambda (p) (gensym (symbol-name p))) (step-params step))) args))
           (rs (mapcar (lambda (c) (declare (ignore c)) (gensym "R")) (getf plan :calls))))
      `(let ,(loop for p in ps for a in args append (mapcar #'list p a))
         ,@(mapcar (lambda (p) (step-declare step #'step-lane-width p)) ps)
         (let ,(mapcar (lambda (r c)
                         (list r (cons (first c)
                                       (mapcar (lambda (o)
                                                 (if (consp o)
                                                     `(step-group-words ,(car o) ,n
                                                                  ,@(loop for p in ps
                                                                          append (mapcar (lambda (l) (if (integerp l) (nth l p) 0)) (cdr o))))
                                                     (nth o (first ps))))
                                               (rest c)))))
                rs (getf plan :calls))
           (declare ,@(loop for r in rs for k from 0
                            collect `(type (unsigned-byte ,(if (find (cons k :all) (getf plan :outs) :test #'equal) 64 (* 128 n))) ,r)))
           (values ,@(loop for p in ps for g from 0
                           append (mapcar (lambda (o)
                                            (cond ((atom o) (nth o p))
                                                  ((eq (cdr o) :all) `(wrap ,w ,(nth (car o) rs)))
                                                  (t `(step-group-word ,w ,n ,(nth (car o) rs) ,(+ (* g (/ 128 w)) (cdr o))))))
                                          (getf plan :outs))))))))
  (defun step-plan-form (step plan args) "a call of STEP with ARGS as PLAN's instructions" (step-groups-form step plan (list args)))

  (defun step-text-form (step args)
    "a call of STEP with ARGS as its text"
    `(let ,(mapcar #'list (step-params step) args)
       ,(step-declare step)
       ,@(step-body step)))

  ;; ---- steps side by side ----

  (defun step-cut (step k args)
    "ARGS, the words of K steps STEP side by side, each list K times as long, as the words of each"
    (let ((lists (mapcar (lambda (g) (loop repeat (* k (length g)) collect (pop args))) (step-groups step))))
      (loop repeat k collect (loop for l on lists for g in (step-groups step) append (loop repeat (length g) collect (pop (car l)))))))
  (defun step-uncut (step args)
    "the words of steps side by side from ARGS, those of each: STEP-CUT backwards"
    (let ((at 0)) (loop for g in (step-groups step) for n = (length g) append (loop for a in args append (subseq a at (+ at n))) do (incf at n))))

  (defun step-lift (form names)
    "FORM, the text of a step or a part of it, for steps side by side: its values are those of the first, then of the second.
     NAMES has for each its names of the text's variables, ((variable . name) ...)"
    (flet ((each (x) (mapcar (lambda (n) (sublis n x)) names))
           (more (vars) (mapcar (lambda (n) (append (mapcar (lambda (v) (cons v (gensym (symbol-name v)))) vars) n)) names)))
      (let ((step (and (consp form) (find (car form) *steps* :key #'step-name))))
        (cond (step (cons (car form) (step-uncut step (each (cdr form)))))
              ((atom form) `(values ,@(each form)))
              ((eq (car form) 'values) `(values ,@(mapcan #'copy-list (each (cdr form)))))
              ((and (eq (car form) 'multiple-value-bind) (null (nthcdr 4 form)))
               (let ((new (more (second form))))
                 `(multiple-value-bind ,(loop for n in new append (sublis n (second form))) ,(step-lift (third form) names) ,(step-lift (fourth form) new))))
              ((eq (car form) 'let)
               (let ((new (more (mapcar #'car (second form)))) (body (cddr form)))
                 `(let ,(loop for n in new for old in names append (mapcar (lambda (b) (list (sublis n (car b)) (sublis old (second b)))) (second form)))
                    ,@(when (cdr body) (mapcar (lambda (n) (sublis n (car body))) new))
                    ,(step-lift (car (last body)) new))))
              ((and (symbolp (car form)) (macro-function (car form))) (step-lift (macroexpand-1 form) names))
              (t `(values ,@(each form)))))))

  (defun step-call-form (step plan args)
    "a call of STEP with ARGS, the words of one or of more side by side: PLAN's instructions, the widest first, or without a plan
     its text"
    (multiple-value-bind (k more) (floor (length args) (length (step-params step)))
      (unless (and (= more 0) (> k 0))
        (error "step ~A of ~D words: ~D are not those of steps side by side" (step-name step) (length (step-params step)) (length args)))
      (if (= k 1)
          (if plan (step-plan-form step plan args) (step-text-form step args))
          (let* ((vars (mapcar (lambda (a) (declare (ignore a)) (gensym "W")) args)) (cut (step-cut step k vars))
                 (rest cut) (results nil) (pieces nil))
            (when plan
              (loop while rest
                    do (let* ((n (or (loop for w in '(4 2) when (and (>= (length rest) w) (assoc w (getf plan :wide))) return w) 1))
                              (rs (loop repeat (* n (length (getf plan :outs))) collect (gensym "V"))))
                         (push (list rs (step-groups-form step (if (= n 1) plan (cdr (assoc n (getf plan :wide)))) (loop repeat n collect (pop rest)))) pieces)
                         (setq results (append results rs)))))
            `(let ,(mapcar #'list vars args)
               (declare ,@(loop for c in cut append (cdr (butlast (step-declare step #'step-lane-width c)))))
               ,(if plan
                    (let ((form `(values ,@results))) (dolist (p pieces form) (setq form `(multiple-value-bind ,@p ,form))))
                    (step-lift (if (cdr (step-body step)) (error "step ~A: its text is more than one form" (step-name step)) (car (step-body step)))
                               (mapcar (lambda (c) (mapcar #'cons (step-params step) c)) cut))))))))

  (defun step-words-form (wide w ea vars body)
    "BODY with VARS the words of W bits that stand at EA one behind the other, the lowest byte first: each read by itself (WIDE
     0), or 128 bits of them at once, or WIDE times as many"
    (let* ((at (gensym "EA")) (n (/ 128 w)) (reads nil) (words nil))
      ;; READS ((variable parts byte) ...), WORDS ((read . part) ...) of each 128 bits
      (when (> wide 0)
        (loop with left = (floor (length vars) n) with byte = 0
              while (> left 0)
              do (let ((k (if (mem-wide-p) 1 (loop for k in '(4 2 1) when (<= k (min left wide)) return k))) (v (gensym "V")))
                   (push (list v k byte) reads)
                   (dotimes (i k) (push (list v k i) words))
                   (setq left (- left k) byte (+ byte (* 16 k))))))
      (setq reads (reverse reads) words (reverse words))
      `(let ((,at ,ea))
         (declare (type (unsigned-byte 32) ,at))
         (let ,(loop for (v k byte) in reads for a = `(+ ,at ,byte)
                     collect (list v (cond ((mem-wide-p) `(step-lanes 64 (mem-read 64 ,a :le) (mem-read 64 (+ ,a 8) :le)))
                                           (t `(,(ecase k (1 'host-step-read) (2 'host-step-read2) (4 'host-step-read4)) (wrap 32 ,a))))))
           (declare ,@(loop for (v k) in reads collect `(type (unsigned-byte ,(* 128 k)) ,v)))
           (let ,(loop for v in vars for i from 0 for (from k part) = (nth (floor i n) words)
                       collect (list v (if from
                                           `(step-group-word ,w ,k ,from ,(+ (* part n) (mod i n)))
                                           `(mem-read ,w (+ ,at ,(/ (* i w) 8)) :le))))
             (declare (type (unsigned-byte ,w) ,@vars))
             ,@body)))))

  (defun step-any-p (names found) "whether one of NAMES, a step's name or a list of them, is in FOUND"
    (if (consp names) (some (lambda (n) (member n found)) names) (member names found)))
  (defun step-widest (plans) "how many times 128 bits the widest instructions of PLANS have"
    (let ((n 1)) (dolist (p plans n) (dolist (w (getf (cdr p) :wide)) (setq n (max n (car w)))))))
  (defun step-beside-p (form) "whether FORM, a kernel's text or a part of it, takes steps side by side (WITH-STEP-SIDE)"
    (if (consp form) (or (step-beside-p (car form)) (step-beside-p (cdr form))) (eq form 'with-step-side)))

  (defun step-macros (plans beside &optional floor)
    "MACROLET's definitions of the steps, each as PLANS has it, and with a plan of the words that they are read from: BESIDE,
     for steps side by side, as many as the widest of PLANS takes, else 128 bits at once, which need not be cut again. A step
     that the build found and PLANS has not is one that STEP-PLANS-OF did not see. FLOOR: PLANS are *STEP-FLOOR*'s"
    (append (when plans
              `((with-step-words ((w ea &rest vars) &body body)
                  (step-words-form ,(if beside (step-widest plans) 1) w ea vars body))
                (with-step-side ((n name) form)
                  (step-side-form n (or (,(if floor 'third 'second) (assoc name *step-sides*)) ,(* 4 (step-widest plans))) form))
                (if-step (names form other) (if (step-any-p names ',(mapcar #'car *step-plans*)) form other))))
            (mapcar (lambda (s)
                      `(,(step-name s) (&rest args)
                        ,(if (and plans (assoc (step-name s) *step-plans*) (not (assoc (step-name s) plans)))
                             `(error "step ~A stands in a macro: a kernel names its steps in its own text (or in a step's)" ',(step-name s))
                             `(step-call-form (find-step ',(step-name s)) ',(cdr (assoc (step-name s) plans)) args))))
                    *steps*)))
  (defun step-side-form (n side form) (eval `(let ((,n ,side)) ,form))))

;; (with-step-words (w ea var ...) body...): the words of W bits at guest EA, as an instruction takes them where there is one
(defmacro with-step-words ((w ea &rest vars) &body body) (step-words-form 0 w ea vars body))

;; (with-step-side (n name) form): the value of FORM, evaluated with N the number of steps NAME to take side by side
(defmacro with-step-side ((n name) form) (declare (ignore name)) (step-side-form n 1 form))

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
                       ;; the steps of what the text makes, which are the same for each number; its name is a question, no call
                       ((and (consp x) (eq (car x) 'with-step-side))
                        (destructuring-bind ((n name) form) (cdr x) (declare (ignore name)) (walk (step-side-form n 4 form))))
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
    (labels ((kernel (name plans &optional floor) `(defun ,name ,params ,@head (macrolet ,(step-macros plans (step-beside-p body) floor) ,@body)))
             (sub (part) (intern (format nil "~A/~A" name part) (symbol-package name)))
             (call (part) `(,(sub part) ,@params))
             (way (&rest form) `(defun ,(sub "WAY") () (the (unsigned-byte 32) (progn ,@form)))))
      (if (null plans)
          `(progn ,(way 3) ,(kernel name nil))
          `(progn
             ,(kernel (sub "HOST") plans) ,(kernel (sub "TEXT") nil)
             ,@(when floor (list (let ((*step-plans* *step-floor*)) (kernel (sub "FLOOR") floor t))))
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
;; 32 and 64 bytes the same way
(defhost host-step-read2 ((ea (unsigned-byte 32))) (unsigned-byte 256)
  (logior (host-step-read ea) (ash (host-step-read (wrap 32 (+ ea 16))) 128)))
(defhost host-step-read4 ((ea (unsigned-byte 32))) (unsigned-byte 512)
  (logior (host-step-read2 ea) (ash (host-step-read2 (wrap 32 (+ ea 32))) 256)))
(storeless-hosts host-step-read host-step-read2 host-step-read4)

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

;; 128 bits side by side, the first the lowest, and one of them again
(defhost host-step-join2 ((a (unsigned-byte 128)) (b (unsigned-byte 128))) (unsigned-byte 256) (logior a (ash b 128)))
(defhost host-step-join4 ((a (unsigned-byte 128)) (b (unsigned-byte 128)) (c (unsigned-byte 128)) (d (unsigned-byte 128))) (unsigned-byte 512)
  (logior a (ash b 128) (ash c 256) (ash d 384)))
(defhost host-step-part2 ((v (unsigned-byte 256)) (i (unsigned-byte 32))) (unsigned-byte 128) (wrap 128 (ash v (- (* 128 i)))))
(defhost host-step-part4 ((v (unsigned-byte 512)) (i (unsigned-byte 32))) (unsigned-byte 128) (wrap 128 (ash v (- (* 128 i)))))
(defmacro step-join (&rest vs) (ecase (length vs) (1 (car vs)) (2 `(host-step-join2 ,@vs)) (4 `(host-step-join4 ,@vs))))
(defmacro step-part (n v i) (ecase n (1 v) (2 `(host-step-part2 ,v ,i)) (4 `(host-step-part4 ,v ,i))))

;; words of 32 bits into the lanes of 2 or 4 times 128 bits, and one out of them: a loop's state, which so stays one vector
(defmacro define-step-lanes32 (k)
  (let ((ps (loop for i below (* 4 k) collect (intern (format nil "A~D" i) :core))))
    `(progn
       (defhost ,(intern (format nil "HOST-STEP-LANES32X~D" k) :core) ,(mapcar (lambda (p) `(,p (unsigned-byte 32))) ps) (unsigned-byte ,(* 128 k))
         (logior ,@(loop for p in ps for i from 0 collect `(ash ,p ,(* i 32)))))
       (defhost ,(intern (format nil "HOST-STEP-LANE32X~D" k) :core) ((v (unsigned-byte ,(* 128 k))) (i (unsigned-byte 32))) (unsigned-byte 32)
         (wrap 32 (ash v (- (* i 32))))))))
(define-step-lanes32 2)
(define-step-lanes32 4)

;; K times 128 bits of words of W, and word I of them
(defmacro step-group-words (w k &rest words)
  (cond ((= k 1) `(step-lanes ,w ,@words))
        ((= w 32) `(,(if (= k 2) 'host-step-lanes32x2 'host-step-lanes32x4) ,@words))
        (t `(step-join ,@(loop for g on words by (lambda (l) (nthcdr (/ 128 w) l)) collect `(step-lanes ,w ,@(subseq g 0 (/ 128 w))))))))
(defmacro step-group-word (w k v i)
  (let ((n (/ 128 w)))
    (cond ((= k 1) `(step-lane ,w ,v ,i))
          ((= w 32) `(,(if (= k 2) 'host-step-lane32x2 'host-step-lane32x4) ,v ,i))
          (t `(step-lane ,w (step-part ,k ,v ,(floor i n)) ,(mod i n))))))
