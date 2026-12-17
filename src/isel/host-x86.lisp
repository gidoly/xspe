;;;; host-x86.lisp - what the x86 family's host layers share: x86-64 (x86.lisp) and IA-32 (i386.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Both hosts' forms are DEFX86 forms (src/isa/x86/defx86.lisp, one
;;;; description in two modes), so what reads a form, or an operand's view,
;;;; is written once here:
;;;;
;;;;  - flags: their names, an expression's free flags, what a form that
;;;;    sets them leaves in each (X86-FLAG-VALUES);
;;;;  - a producer's flags read by a consumer (SETcc, CMOVcc) as the
;;;;    canonical comparison of the producer's operands they equal
;;;;    (X86-CC-CANON: x86.lisp's header, "flags as tile operands");
;;;;  - an operand's views ((wrap 5 v), (sext 32 v), (logand v 31)) and
;;;;    the subjects they bind (X86-UNIFY-HOOK), and what a tile reads of an
;;;;    operand (MODULAR-WIDTH, SIGNED-ONLY-P);
;;;;  - the stores outside the ordering of ordinary ones, never selected;
;;;;  - a form's operand constraints (fixed registers, the destination, the
;;;;    flags) and a tile's operation as the forms it runs (X86-CONSTRAINTS,
;;;;    X86-TILE-STEPS), which the recompiler's allocator reads on both hosts.
;;;;
;;;; files.cmake loads it before the host layer of each ISA of the family
;;;; (XSPE_ISEL_FAMILY_<isa>, set by src/isa/i386/files.cmake).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun x86-mem-operand-p (o)
    "can operand O be memory: an r/m that may be (:mem w), or memory only"
    (and (eq (second o) :rm)
         (or (eq (third o) 'isa.x86::mem) (getf (nthcdr 5 o) :mem))))

  (defun x86-mem-width (o) (or (getf (nthcdr 5 o) :mem) (fourth o)))

  (defparameter *x86-flag-names* '("CF" "OF" "SF" "ZF" "PF" "AF" "MVAL"))

  (defun x86-flag-p (x)
    (and (symbolp x) (member (symbol-name x) *x86-flag-names* :test #'string=)))

  (defun x86-weakly-ordered-p (f)
    "a non-temporal or direct store (MOVNTI, MOVDIRI, ...): the same value,
     but outside the ordering of ordinary stores, which the semantics do not
     model; never selected"
    (let* ((n (symbol-name (isa.x86:x86f-name f)))
           ;; the VEX forms' names start with V (VMOVNTDQ)
           (n (if (and (> (length n) 5) (char= (char n 0) #\V) (string= (subseq n 1 6) "MOVNT")) (subseq n 1) n)))
      (or (and (>= (length n) 5) (string= (subseq n 0 5) "MOVNT"))
          (and (>= (length n) 7) (string= (subseq n 0 7) "MOVDIRI")))))

  (defun free-flags-p (e)
    (cond ((x86-flag-p e) t)
          ((consp e) (some #'free-flags-p e))
          (t nil)))

  (defun x86-flag-values (f)
    "-> alist flag symbol -> its expression over F's operand names"
    (let ((w (symexec (isa.x86:x86f-body f)
                      (mapcar (lambda (o) (cons (first o) (first o))) (isa.x86:x86f-operands f)))))
      (loop for (k . v) in w
            when (and (x86-flag-p k) (not (eq v :unknown))) collect (cons k v))))

  (defun x86-operand-value-range (o)
    "-> lo, hi of the values operand O's name stands for in a semantics body"
    (destructuring-bind (name role class width access &rest opts) o
      (declare (ignore name role access))
      (if (eq class 'isa.x86::imm)
          (if (member :sext opts)
              (values (- (ash 1 (1- width))) (1- (ash 1 (1- width))))
              (values 0 (1- (ash 1 width))))
          (values 0 (1- (ash 1 (min width 64)))))))

  (defun x86-cc-samples (o)
    "edge and random values for operand O"
    (multiple-value-bind (lo hi) (x86-operand-value-range o)
      (let ((w (fourth o)))
        (remove-if-not (lambda (v) (<= lo v hi))
                       (append (list 0 1 2 hi lo (ash hi -1) (1- (ash 1 (1- w))) (ash 1 (1- w)) (1+ (ash 1 (1- w)))
                                     (1- hi) (max lo -1))
                               (loop repeat 12 collect (+ lo (mod (rnd 64) (1+ (- hi lo))))))))))

  (defun x86-cc-seed (producer consumer)
    "RND's seed for the samples that tell what CONSUMER reads of PRODUCER's flags: from the two
     forms' names alone, so that the pair's tile does not depend on what ran before it, nor what
     runs after it on whether the tiles were made or loaded"
    (let ((s 12345))
      (dolist (n (list (symbol-name (isa.x86:x86f-name producer)) (symbol-name (isa.x86:x86f-name consumer))) s)
        (dotimes (i (length n))
          (setq s (mod (+ (* s 31) (char-code (char n i))) 2147483648))))))

  (defun x86-cc-canon (producer cond)
    "the canonical comparison of PRODUCER's operands that COND (over flag
     symbols) is once the producer's flags are put in, or nil"
    (let* ((ops (isa.x86:x86f-operands producer))
           (x (first (first ops))) (y (first (second ops)))
           (w (fourth (first ops)))
           (flags (x86-flag-values producer))
           (composed (sublis flags cond))
           (xs (x86-cc-samples (first ops))) (ys (x86-cc-samples (second ops)))
           (pairs nil))
      (when (and (not (free-flags-p composed)) (not (mentions-p composed '(:unknown))))
        (multiple-value-bind (lo hi) (x86-operand-value-range (second ops))
          (dolist (a xs)
            (dolist (b (cons a ys))
              (when (<= lo b hi) (push (cons a b) pairs)))))
        ;; the composed condition's value on each pair, once. A flag the producer leaves undefined (BT's OF and SF)
        ;; sets core's *UNDEFINED*, whose value kit.c starts with: the samples keep it as the build had it, whether
        ;; they run in ctil or in a worker
        (let* ((core:*undefined* core:*undefined*)
               (fn (eval `(function (lambda (,x ,y) (if ,composed 1 0)))))
               (want (mapcar (lambda (p) (funcall fn (car p) (cdr p))) pairs)))
          (dolist (c (cc-candidates x y w) nil)
            (let ((g (eval `(function (lambda (,x ,y) (if ,c 1 0))))))
              (when (loop for p in pairs for v in want
                          always (= v (funcall g (car p) (cdr p))))
                (return c))))))))

  (defun signed-64-only-p (var form) (signed-only-p var 64 form))

  (defun view-chain (p vars)
    "-> the views of a variable P is ((wrap k) (sext k) (logand m) ...,
     outermost first) and the variable, or nil"
    (let ((views nil))
      (loop
        (cond ((member p vars) (return (values (nreverse views) p)))
              ((and (consp p) (member (car p) '(wrap sext)) (= (length p) 3) (integerp (second p)))
               (push (list (car p) (second p)) views) (setq p (third p)))
              ((and (consp p) (eq (car p) 'logand) (= (length p) 3) (integerp (third p)) (> (third p) 0)
                    (= (logand (third p) (1+ (third p))) 0))
               (push (list 'logand (third p)) views) (setq p (second p)))
              (t (return nil))))))

  (defun view-maps-p (views l h lo hi)
    "do VIEWS (outermost first), applied to every value of [L, H], give
     exactly [LO, HI] (each one the identity or, for a wrap, a shift by its
     modulus)?"
    (let ((vs (reverse views)))
      (loop
        (when (null vs) (return (and (= l lo) (= h hi))))
        (let ((op (first (car vs))) (k (second (car vs))))
          ;; (sext k (wrap k x)) is x on the signed k-bit range
          (when (and (eq op 'wrap) (equal (second vs) (list 'sext k)))
            (setq op 'sext vs (cdr vs)))
          (case op
            (sext (unless (and (>= l (- (ash 1 (1- k)))) (< h (ash 1 (1- k)))) (return nil)))
            (logand (unless (and (>= l 0) (<= h k)) (return nil)))
            (wrap (cond ((and (>= l 0) (< h (ash 1 k))))
                        ((and (< h 0) (>= l (- (ash 1 k)))) (incf l (ash 1 k)) (incf h (ash 1 k)))
                        (t (return nil)))))
          (setq vs (cdr vs))))))

  (defun x86-unify-hook (pattern subject vars bindings)
    "an operand under views ((sext 32 v), (wrap 5 v), (logand v 31) ...)
     binds a subject that fits them: one known to fit (wrap k v)'s k bits,
     or a static value the views give back (a negative immediate for a
     wrapped one: (wrap 64 (sext 8 v)) binds 2^64 - 4 as -4)"
    (multiple-value-bind (views var) (view-chain pattern vars)
      (cond ((and (consp pattern) (eq (car pattern) '-) (= (length pattern) 2) (static-p subject))
             ;; a negated operand ((- (logand count 31)), a right shift)
             ;; binds the negated value
             (x86-unify-hook (second pattern) (simp `(- ,subject)) vars bindings))
            ((and (consp pattern) (eq (car pattern) '*) (= (length pattern) 3) (integerp subject))
             ;; a scaled immediate ((* (wrap 2 imm) 32), PEXTRD/PINSRD lane index)
             (cond ((and (integerp (third pattern)) (> (third pattern) 0) (zerop (mod subject (third pattern))))
                    (x86-unify-hook (second pattern) (floor subject (third pattern)) vars bindings))
                   ((and (integerp (second pattern)) (> (second pattern) 0) (zerop (mod subject (second pattern))))
                    (x86-unify-hook (third pattern) (floor subject (second pattern)) vars bindings))
                   (t :none)))
            ((and (consp pattern) (eq (car pattern) 'if) (= (length pattern) 4)
                  (consp (second pattern)) (eq (car (second pattern)) '>) (member (second (second pattern)) vars)
                  (eql (third (second pattern)) 15) (eql (third pattern) 16)
                  (eq (fourth pattern) (second (second pattern)))
                  (integerp subject) (<= 0 subject 15))
             ;; byte-shift count clamp ((if (> imm 15) 16 imm), PSLLDQ/PSRLDQ)
             (let* ((v (fourth pattern)) (b (assoc v bindings)))
               (cond ((null b) (acons v subject bindings))
                     ((eql (cdr b) subject) bindings)
                     (t :none))))
            ((and (consp pattern) (eq (car pattern) 'if) (= (length pattern) 4)
                  (consp (second pattern)) (eq (car (second pattern)) '=) (= (length (second pattern)) 3)
                  (consp (second (second pattern))) (eq (car (second (second pattern))) 'bit-at)
                  (= (length (second (second pattern))) 3)
                  (member (second (second (second pattern))) vars)
                  (integerp (third (second (second pattern))))
                  (eql (third (second pattern)) 0))
             ;; imm8 selector bit (PCLMULQDQ/VPCLMULQDQ bit 0 / bit 4): set/preserve bit in imm8
             (let* ((v (second (second (second pattern))))
                    (bit (third (second (second pattern))))
                    (mask (ash 1 bit))
                    (existing (assoc v bindings))
                    (cur (if existing (cdr existing) 0))
                    (b0 (unify (third pattern) subject vars (if existing bindings (acons v 0 bindings)))))
               (cond ((and (not (eq (if existing :ok :new) nil))
                           (not (eq b0 :fail))
                           (= (logand cur mask) 0))
                      b0)
                     (t
                      (let* ((val1 (logior cur mask))
                             (b-init (acons v val1 (remove v bindings :key #'car)))
                             (b1 (unify (fourth pattern) subject vars b-init)))
                        (if (eq b1 :fail) :none b1))))))
            ((and (consp pattern) (eq (car pattern) 'bit-at) (= (length pattern) 3) (eql (third pattern) 0)
                  (member (second pattern) vars) (member subject '(0 1)))
             ;; an immediate read by its bit 0 (PEXTRQ's quadword index) binds the bit itself
             (let ((b (assoc (second pattern) bindings)))
               (cond ((null b) (acons (second pattern) subject bindings))
                     ((eql (cdr b) subject) bindings)
                     (t :none))))
            ((or (null views) (assoc var bindings))
             (dshift-unify-hook pattern subject vars bindings))
            ((and (= (length views) 1) (eq (car (first views)) 'wrap) (not (static-p subject))
                  (or (and (uwidth subject) (<= (uwidth subject) (second (first views))))
                      (modular-wrap-fit-p subject (second (first views)))))
             (acons var subject bindings))
            ;; (logand v 2^k-1) (a shift count read modulo 2^k): a value of k
            ;; bits, or the register whose low k bits the subject is
            ((and (= (length views) 1) (eq (car (first views)) 'logand) (not (static-p subject)))
             (let ((k (integer-length (second (first views)))))
               (cond ((and (consp subject) (eq (car subject) 'wrap) (eql (second subject) k)
                           (uwidth (third subject)) (<= (uwidth (third subject)) 64))
                      (acons var (third subject) bindings))
                     ((and (consp subject) (eq (car subject) 'bit-field) (eql (third subject) 0)
                           (eql (fourth subject) k) (uwidth (second subject)) (<= (uwidth (second subject)) 64))
                      (acons var (second subject) bindings))
                     ((and (uwidth subject) (<= (uwidth subject) k)) (acons var subject bindings))
                     (t :none))))
            ((static-p subject)
             (multiple-value-bind (lo hi) (const-range subject)
               (cond ((null lo) :none)
                     ((view-maps-p views lo hi lo hi) (acons var subject bindings))
                     ((and (eq (car (first views)) 'wrap)
                           (let ((m (ash 1 (second (first views)))))
                             (view-maps-p views (- lo m) (- hi m) lo hi)))
                      (acons var `(- ,subject ,(ash 1 (second (first views)))) bindings))
                     (t :none))))
            (t :none))))

  (defun x86-unify-hook-opens (pattern vars)
    "may X86-UNIFY-HOOK bind PATTERN: a negation, a product, a count's clamp or an imm8 selector bit (an
     IF of four), a bit's read, an operand under views (VIEW-CHAIN), or what DSHIFT-UNIFY-HOOK binds"
    (and (consp pattern)
         (or (and (eq (car pattern) '-) (= (length pattern) 2))
             (and (eq (car pattern) '*) (= (length pattern) 3))
             (and (eq (car pattern) 'if) (= (length pattern) 4))
             (and (eq (car pattern) 'bit-at) (= (length pattern) 3))
             (and (view-chain pattern vars) t)
             (dshift-unify-hook-opens pattern vars))))

  (define-unify-hook-opens x86-unify-hook x86-unify-hook-opens))

;; ---- a declared secondary space, which both hosts address alike -------------------
(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; register x86-smem / x86-sstore as linear 64-bit secondary-space access forms
  (register-host-space-memory 'x86-smem 'x86-sstore :address-width 64)
  ;; attach x86-64's helper call cost hook to its host table
  (define-isel-host-entry :x86 :call-cost 'x86-call-cost)

  ;; A declared secondary space (DEFMEM :space, e.g. A64's 39-bit wide
  ;; space or the SPU's 18-bit local store) is read and written as (x86-smem
  ;; w a space) and (x86-sstore w a v space), little-endian, on both hosts of
  ;; the family: a form's memory operand is then [context + the space + a]
  ;; (src/rec/space.lisp), the address a in a register. Flat guest memory is
  ;; each host's own (x86.lisp, i386.lisp: le-mem and le-store).

  ;; *VERIFY-SPACE-READ* and *VERIFY-SPACE-WRITE*: verify.lisp's

  (defun x86-smem (w a space)
    "the W-bit little-endian value at address A in secondary SPACE (verification)"
    (cond ((eq space :wide)
           (let ((v 0))
             (dotimes (i (floor w 8) v)
               (setq v (logior v (ash (wmem-read 8 (ldb (byte 64 0) (+ a i)) :le) (* 8 i)))))))
          (*verify-space-read* (funcall *verify-space-read* w a space))
          (t (error "no reader for secondary memory space ~S" space))))

  (defun x86-sstore (w a v space)
    "write V's low W bits little-endian at address A in secondary SPACE (verification)"
    (cond ((eq space :wide)
           (dotimes (i (floor w 8) nil)
             (wmem-write 8 (ldb (byte 64 0) (+ a i)) (ldb (byte 8 (* 8 i)) v) :le)))
          (*verify-space-write* (funcall *verify-space-write* w a v space))
          (t (error "no writer for secondary memory space ~S" space))))

  (defun x86-smem-body (e)
    "E with (le-mem w addr) -> (x86-smem w addr space) and (le-store w addr v) -> (x86-sstore w addr v space)"
    (cond ((atom e) e)
          ((eq (car e) 'quote) e)
          ((eq (car e) 'le-mem) (list 'x86-smem (second e) (x86-smem-body (third e)) 'space))
          ((eq (car e) 'le-store)
           (list 'x86-sstore (second e) (x86-smem-body (third e)) (x86-smem-body (fourth e)) 'space))
          (t (cons (car e) (mapcar #'x86-smem-body (cdr e))))))

  (defun x86-smem-tile (mem-tile)
    "the secondary-space counterpart (:smem name) of a flat memory tile (:mem name)"
    (when (and mem-tile (mentions-p (getf mem-tile :body) '(le-mem le-store)))
      (list :op (list :smem (second (getf mem-tile :op)))
            :rkind (getf mem-tile :rkind)
            :params (append (getf mem-tile :params) '(space))
            :okinds (append (getf mem-tile :okinds) '(:space))
            :mem (getf mem-tile :mem)
            :body (x86-smem-body (getf mem-tile :body)))))

  (defun x86-smem-disp-body (e)
    "E with (le-mem w addr) -> (x86-smem w (wrap 64 (+ addr (sext 32 disp))) :wide), and le-store likewise"
    (cond ((atom e) e)
          ((eq (car e) 'quote) e)
          ((member (car e) '(le-mem le-store))
           (list* (if (eq (car e) 'le-mem) 'x86-smem 'x86-sstore) (second e)
                  `(wrap 64 (+ ,(x86-smem-disp-body (third e)) (sext 32 disp)))
                  (append (mapcar #'x86-smem-disp-body (cdddr e)) '(:wide))))
          (t (cons (car e) (mapcar #'x86-smem-disp-body (cdr e))))))

  ;; The wide space's addresses wrap at 64 bits, as an x86-64 effective address does, so its
  ;; [membase + addr + disp32] takes a guest's base-plus-offset address whole: the add that
  ;; would put it in a register first is not made. A space narrower than 64 bits masks the sum,
  ;; which no displacement can do: its tiles stay X86-SMEM-TILE's.
  (defun x86-smem-disp-tile (mem-tile)
    "the wide space's counterpart (:smem name :disp) of a flat memory tile (:mem name) whose
     operand is [membase + addr + disp32]"
    (when (and mem-tile (mentions-p (getf mem-tile :body) '(le-mem le-store)))
      (list :op (list :smem (second (getf mem-tile :op)) :disp)
            :rkind (getf mem-tile :rkind)
            :params (append (getf mem-tile :params) '(disp))
            :okinds (append (getf mem-tile :okinds) '((:imm 32 :sext)))
            :mem (getf mem-tile :mem)
            :body (x86-smem-disp-body (getf mem-tile :body)))))

  ;; ---- operand constraints: what a form asks of the registers around it -------------
  ;; A form's operand list names the registers its encoding holds; its body names the rest. Read
  ;; together they say what an emitter must do around the form, whatever the form is:
  ;;
  ;;  - fixed registers: a :fixed operand (SHL's CL) and each register the body reads without an
  ;;    operand naming it (MUL's RAX, DIV's RDX:RAX) must hold their value before the form; each the
  ;;    body writes that way (MUL's RDX and RAX) is lost after it;
  ;;  - the destination: the register operand the body writes, tied when the body reads it too (a
  ;;    two-address form: ADD, CMOVcc, ADC), an 8-bit one (SETcc) only its low byte;
  ;;  - the flags the body reads and writes.
  ;;
  ;; Both hosts' forms are DEFX86 forms, so the constraints are read here once: IA-32's recompiler
  ;; (genx86.lisp, OP-STEPS) asks them of its (:cc ...) and (:out ...) tiles as x86-64's does.
  ;; X86-TILE-STEPS reads a tile's operation as the forms it runs, each with where its operands come
  ;; from; the recompiler's one allocator (src/rec/gen.lisp, GEN-STEPS) places them by these facts.

  (defparameter *x86-implicit-gprs* '("RAX" "RCX" "RDX" "RBX" "RSI" "RDI")
    "the registers a form may read or write without naming them as operands")

  (defun x86-implicit-gpr-p (x)
    (and (symbolp x) (member (symbol-name x) *x86-implicit-gprs* :test #'string=)))

  (defun x86-cc-condition (f)
    "the condition (over flag symbols) under which consumer F (SETcc r/m8,
     CMOVcc r64, r/m64) sets 1 or moves; nil for other forms"
    (let* ((ops (isa.x86:x86f-operands f)) (dest (first ops)))
      (when (and (null (isa.x86:x86f-unread f)) (isa.x86:x86f-body f) (isa.x86:x86-form-host-p f)
                 (isa.x86::x86-form-cost-units (isa.x86:x86f-name f)))
        (let ((m (isa.x86::x86-mnemonic f)))
          (when (or (and (= (length ops) 1) (eql (fourth dest) 8) (> (length m) 3) (string= (subseq m 0 3) "set"))
                    (and (= (length ops) 2) (eql (fourth dest) 64) (> (length m) 4) (string= (subseq m 0 4) "cmov")))
            (multiple-value-bind (w env)
                (symexec (isa.x86:x86f-body f) (mapcar (lambda (o) (cons (first o) (first o))) ops))
              (declare (ignore w))
              (let ((v (second (assoc (first dest) env))))
                (and (consp v) (eq (car v) 'if) (= (length v) 4) (second v)))))))))

  (defparameter *x86-status-flags* (quote ("CF" "PF" "AF" "ZF" "SF" "OF")) "the status flags a form reads or writes")

  (defun x86-form-mode (f)
    "the x86 description form F is of (x86-64's or IA-32's)"
    (or (find-if (lambda (m) (eq (find-package (isa.x86::x86-mode-package m)) (symbol-package (isa.x86:x86f-name f))))
                 (mapcar #'cdr isa.x86::*x86-modes*))
        ;; a form named in another package (the x87's): the description whose list holds it
        (find-if (lambda (m) (member f (isa.x86::x86-mode-list m))) (mapcar #'cdr isa.x86::*x86-modes*))
        (error "~S: no x86 description has it" (isa.x86:x86f-name f))))

  (defun x86-gpr-number (f x)
    "the number of the general register symbol X names in form F's description, nil for another symbol"
    (and (symbolp x) (position (symbol-name x) (isa.x86::x86-mode-gprs (x86-form-mode f))
                               :key #'symbol-name :test #'string=)))

  (defvar *x86-constraints* (make-hash-table :test 'eq) "form -> X86-CONSTRAINTS of it")

  (defun x86-constraints (f)
    "-> form F's operand constraints (above), a plist:
       :ins       ((reg . source) ...): the registers F reads that its encoding does not name, by number;
                  SOURCE the :fixed operand's name, else the register's symbol
       :outs      (reg ...): those it writes
       :dest      the name of the register operand F writes, nil when none (the first of :dests,
                  every one it writes)
       :tied      t when F reads that operand too
       :byte      t when it is an 8-bit general register
       :select    t when its value is one of two by a condition of the flags alone (CMOVcc's)
       :flags-in  the flags F reads, :flags-out those it writes (their names)"
    (or (gethash f *x86-constraints*)
        (setf (gethash f *x86-constraints*)
              (let* ((ops (isa.x86:x86f-operands f))
                     (env0 (mapcar (lambda (o) (cons (first o) (first o))) ops)))
                (multiple-value-bind (w env) (symexec (split-traps (isa.x86:x86f-body f)) env0)
                  (let* ((dest (find-if (lambda (o)
                                          (and (member (fifth o) '(:w :rw)) (member (second o) '(:reg :rm :opreg))
                                               (eq (third o) 'isa.x86::gpr)
                                               (not (eq (second (assoc (first o) env)) (first o)))))
                                        ops))
                         (dv (and dest (second (assoc (first dest) env))))
                         (written (remove-if-not (lambda (x) (symbolp (car x))) w))
                         (values (append (and dest (list dv)) (mapcar #'cdr written)))
                         (reads (remove-duplicates (flatten-symbols values)))
                         (ins nil) (outs nil) (fin nil) (fout nil))
                    (when (or (assoc :unsupported w) (eq dv :unknown))
                      (error "~S: symexec does not read its body" (isa.x86:x86f-name f)))
                    (dolist (o ops)
                      (when (and (eq (second o) :fixed) (eq (third o) 'isa.x86::gpr))
                        (push (cons (getf (nthcdr 5 o) :fixed) (first o)) ins)))
                    (dolist (x reads)
                      (let ((n (and (not (find x ops :key #'first)) (x86-gpr-number f x))))
                        (when n (pushnew (cons n x) ins :key #'car)))
                      (when (member (symbol-name x) *x86-status-flags* :test #'string=)
                        (pushnew (symbol-name x) fin :test #'string=)))
                    (dolist (x written)
                      (let ((n (x86-gpr-number f (car x))))
                        (when n (pushnew n outs)))
                      (when (member (symbol-name (car x)) *x86-status-flags* :test #'string=)
                        (pushnew (symbol-name (car x)) fout :test #'string=)))
                    (list :ins (sort ins #'< :key #'car) :outs (sort outs #'<)
                          :dest (and dest (first dest))
                          :dests (loop for o in ops
                                       when (and (member (fifth o) '(:w :rw)) (member (second o) '(:reg :rm :opreg))
                                                 (eq (third o) 'isa.x86::gpr)
                                                 (not (eq (second (assoc (first o) env)) (first o))))
                                         collect (first o))
                          :tied (and dest (mentions-p dv (list (first dest))) t)
                          :byte (and dest (eql (fourth dest) 8))
                          :select (and (consp dv) (eq (car dv) 'if) (= (length dv) 4)
                                       (let ((xs (flatten-symbols (second dv))))
                                         (and (some (lambda (x) (member (symbol-name x) *x86-status-flags* :test #'string=)) xs)
                                              (notany (lambda (x) (or (find x ops :key #'first) (x86-gpr-number f x))) xs)))
                                       t)
                          :flags-in (sort fin #'string<) :flags-out (sort fout #'string<))))))))

  (defun x86-symexec-p (f)
    "does symexec read form F's body (X86-CONSTRAINTS may be asked of it)?"
    (and (isa.x86:x86f-body f)
         (not (assoc :unsupported (symexec (split-traps (isa.x86:x86f-body f))
                                           (mapcar (lambda (o) (cons (first o) (first o))) (isa.x86:x86f-operands f)))))))

  (defun x86-same-on-samples-p (a b vars)
    "do expressions A and B over the symbols VARS (one or two: operands, registers, each its 64 bits)
     give the same value on each of *X86-DIV-CHECK-VALUES* (each pair of them)? Nil when either
     mentions another operand, register or flag"
    (let ((leaves (lambda (e) (remove-if-not (lambda (x) (or (x86-flag-p x) (x86-implicit-gpr-p x)
                                                             (member (symbol-name x) '("SRC" "DEST" "SRC1" "SRC2" "SRC3")
                                                                     :test #'string=)))
                                             (flatten-symbols e)))))
      (and (subsetp (funcall leaves a) vars) (subsetp (funcall leaves b) vars)
           (let ((fa (eval `(function (lambda ,vars (declare (ignorable ,@vars)) ,a))))
                 (fb (eval `(function (lambda ,vars (declare (ignorable ,@vars)) ,b))))
                 (xs (mapcar (lambda (x) (ldb (byte 64 0) x)) *x86-div-check-values*)))
             (every (lambda (x)
                      (if (= (length vars) 1)
                          (= (funcall fa x) (funcall fb x))
                          (every (lambda (y) (= (funcall fa x y) (funcall fb x y))) xs)))
                    xs)))))

  (defun x86-fixed-p (f)
    "does form F read or write a register its encoding does not name?"
    (let ((c (x86-constraints f))) (or (getf c :ins) (getf c :outs))))

  (defun x86-form-value (f reg)
    "the value form F leaves in register number REG (its destination's when REG is :dest), over its
     operands and the registers it reads"
    (let ((ops (isa.x86:x86f-operands f)))
      (multiple-value-bind (w env) (symexec (split-traps (isa.x86:x86f-body f))
                                            (mapcar (lambda (o) (cons (first o) (first o))) ops))
        (if (eq reg :dest)
            (second (assoc (getf (x86-constraints f) :dest) env))
            (cdr (find-if (lambda (x) (eql (x86-gpr-number f (car x)) reg)) w))))))

  (defun x86-flag-form (flag &optional (forms (isa.x86:x86-form-list)))
    "the form of FORMS (the build CPU's) that writes 1 into an 8-bit register when FLAG (its name) is
     set, else 0 (SETB for CF, SETO for OF): what gives a flag as a value"
    (or (find-if (lambda (f)
                   (let ((c (x86-cc-condition f)) (ops (isa.x86:x86f-operands f)))
                     (and c (= (length ops) 1) (eql (fourth (first ops)) 8)
                          (equal (getf (x86-constraints f) :flags-in) (list flag))
                          (consp c) (eq (car c) '=) (eql (third c) 1) (symbolp (second c)))))
                 (sort (copy-list forms) #'string< :key (lambda (f) (symbol-name (isa.x86:x86f-name f)))))
        (error "no form gives the flag ~A as a value" flag)))

  (defun x86-widen-form (f)
    "the form of F's description that zero-extends an 8-bit register into a 32-bit one (MOVZX r32,
     r/m8): what makes an 8-bit result (SETcc's) the tile's value"
    (let ((mode (x86-form-mode f)))
      (or (find-if (lambda (g)
                     (let ((ops (isa.x86:x86f-operands g)))
                       (and (= (length ops) 2) (null (isa.x86:x86f-unread g))
                            (equal (mapcar (lambda (o) (list (second o) (third o) (fourth o))) ops)
                                   '((:reg isa.x86::gpr 32) (:rm isa.x86::gpr 8)))
                            (null (getf (x86-constraints g) :flags-out))
                            (let ((v (x86-form-value g :dest)))
                              ;; the operand read as the 8 bits it is
                              (and v (let ((x (first (second ops))))
                                       (equal (simp (subst `(wrap 8 ,x) x v)) (simp `(wrap 8 ,x)))))))))
                   (sort (copy-list (isa.x86::x86-mode-list mode)) #'string<
                         :key (lambda (g) (symbol-name (isa.x86:x86f-name g)))))
          (error "no form of ~S's description zero-extends an 8-bit register" (isa.x86:x86f-name f)))))

  (defun x86-div-signedness (f)
    "division form F (DIV, IDIV) reads its dividend RDX:RAX signed (:signed) or not (:unsigned): the
     body's quotient over the dividend read as RAX sign-extended mentions no RDX for a signed one"
    (if (x86-div-tile-results f :signed t) :signed :unsigned))

  (defun x86-tile-steps (op tile find)
    "tile operation OP (its tile TILE) as the forms it runs, in order, each a plist (:form f :bind ((operand . source)
     ...) :ins ((reg . source) ...) :to target :from reg :setup ((reg . form) ...) :swap ...,
     X86-STEP-SWAPS): FIND gives a form
     of a name. A SOURCE is (:param p), a tile parameter's value, or :mid, the step before's result; a
     register :setup sets is computed by its form from the registers the form reads. TARGET is :out
     (the tile's result), :mid, or nil (the step writes only flags); :from the register the result
     is in when the form's encoding does not name it. Nil for a plain form (no flag pair, no
     register the encoding does not name): the plain emitter's"
    (flet ((params-bind (f params)
             (loop for o in (isa.x86:x86f-operands f)
                   when (member (second o) '(:reg :rm :vvvv :imm :opreg))
                     collect (cons (first o) (if (member (first o) params) (list :param (first o)) :mid))))
           (ins (f params)
             (loop for (n . src) in (getf (x86-constraints f) :ins)
                   collect (cons n (if (member src params)
                                       (list :param src)
                                       (or (let ((p (find (symbol-name src) params :key #'symbol-name :test #'string=)))
                                             (and p (list :param p)))
                                           (error "~S: the register ~S it reads is no operand of the tile" op src)))))))
      (let* ((name (if (consp op) (second op) op))
             (kind (and (consp op) (keywordp (car op)) (car op))))
        (mapcar #'x86-step-swaps
        (case kind
          ((nil)
           (let ((f (funcall find name)) (params (getf tile :params)))
             ;; a vector form's fixed registers are no tile's yet (PCMPESTRI's): the plain emitter's
             (and (notany (lambda (o) (eq (third o) 'isa.x86::vec)) (isa.x86:x86f-operands f))
                  (x86-fixed-p f)
                  (list (list :form f :bind (params-bind f params) :ins (ins f params) :to :out)))))
          (:cc
           (let* ((p (funcall find (second op))) (c (funcall find (third op)))
                  (pops (isa.x86:x86f-operands p)) (cops (isa.x86:x86f-operands c)))
             (list (list :form p :bind (list (cons (first (first pops)) '(:param pa)) (cons (first (second pops)) '(:param pb))))
                   (list :form c :to :out
                         :bind (if (= (length cops) 1)
                                   (list (cons (first (first cops)) :out))
                                   (list (cons (first (first cops)) '(:param dest))
                                         (cons (first (second cops)) '(:param src))))))))
          ((:cf :cfout :ofout)
           (let* ((p (funcall find (second op))) (c (funcall find (third op)))
                  (pops (isa.x86:x86f-operands p)) (params (cddr (getf tile :params))))
             (list* (list :form p :bind (list (cons (first (first pops)) '(:param pa)) (cons (first (second pops)) '(:param pb))))
                    (list :form c :bind (params-bind c params) :to (if (eq kind :cf) :out :mid))
                    (and (not (eq kind :cf))
                         (let ((s (x86-flag-form (if (eq kind :cfout) "CF" "OF") (isa.x86::x86-mode-list (x86-form-mode c)))))
                           (list (list :form s :to :out
                                       :bind (list (cons (first (first (isa.x86:x86f-operands s))) :out)))))))))
          ((:cfout1 :ofout1)
           (let* ((f (funcall find name)) (params (getf tile :params))
                  (s (x86-flag-form (if (eq kind :cfout1) "CF" "OF") (isa.x86::x86-mode-list (x86-form-mode f)))))
             (list (list :form f :bind (params-bind f params) :to (and (getf (x86-constraints f) :dest) :mid))
                   (list :form s :to :out :bind (list (cons (first (first (isa.x86:x86f-operands s))) :out))))))
          (:out
           (let ((f (funcall find name)) (params (getf tile :params)))
             (list (list :form f :bind (params-bind f params) :ins (ins f params) :to :out
                         :from (x86-gpr-number f (third op))))))
          (:div
           ;; the dividend's high half: RAX's sign (a signed division), else 0, each by the form of the
           ;; description that gives it from RAX alone (CQO), or from nothing (a register less itself)
           (let* ((f (funcall find name)) (params (getf tile :params))
                  (fixed (getf (x86-constraints f) :ins))
                  (ins (loop for (n . sym) in fixed
                             for p = (find (symbol-name sym) params :key #'symbol-name :test #'string=)
                             when p collect (cons n (list :param p))))
                  (hi (find-if-not (lambda (i) (assoc (car i) ins)) fixed)))
             (unless (and (= (length ins) 1) hi (= (length fixed) 2))
               (error "~S: not a division of a dividend in two registers, its low half an operand" op))
             (list (list :form f :bind (params-bind f params) :ins ins :to :out
                         :from (x86-gpr-number f (third op))
                         :setup (list (cons (car hi) (x86-high-form f (x86-div-signedness f) (car (first ins)) (car hi))))))))
          ;; another kind (a memory form's, the scalar floats'): no constraint this reads
          (t nil))))))

  (defun x86-step-swaps (step)
    "STEP with :swap ((reg . operand) ...): each fixed register whose value and the operand's may be
     traded, the step's result the same either way (MUL's RAX and r/m): an emitter that finds the
     register's value in the operand's register already names it as the operand instead"
    (let* ((f (getf step :form)) (from (getf step :from))
           (v (and (getf step :ins) (x86-form-value f (or from :dest))))
           (swaps (loop for (n . src) in (getf step :ins)
                        for sym = (cdr (assoc n (getf (x86-constraints f) :ins)))
                        for o = (and v (find-if (lambda (b)
                                                  (and (consp (cdr b)) (eq (car (cdr b)) :param)
                                                       (not (eq (car b) (getf (x86-constraints f) :dest)))
                                                       (not (eq (car b) sym))
                                                       (x86-same-on-samples-p
                                                        v (sublis (list (cons sym (car b)) (cons (car b) sym)) v)
                                                        (list sym (car b)))))
                                                (getf step :bind)))
                        when o collect (cons n (car o)))))
      (if swaps (append step (list :swap swaps)) step)))

  (defun x86-high-form (f signedness lo hi)
    "the form of division F's description that sets register HI to the high half of the dividend whose
     low half is register LO: LO's sign (SIGNEDNESS :signed: a form of no operand that writes only HI,
     from LO: CQO), else 0 (a two-register form that gives 0 when both are one register: XOR); the
     cheapest of those (below for equals)"
    (let* ((mode (x86-form-mode f))
           (rlo (nth lo (isa.x86::x86-mode-gprs mode)))
           (cands
             (remove-if-not
              (lambda (g)
                (let ((ops (isa.x86:x86f-operands g)))
                  (and (null (isa.x86:x86f-unread g)) (isa.x86:x86f-body g) (not (isa.x86:x86f-float g))
                       (if (eq signedness :signed)
                           (null ops)
                           (equal (mapcar (lambda (o) (list (second o) (third o) (fourth o))) ops)
                                  '((:reg isa.x86::gpr 32) (:rm isa.x86::gpr 32))))
                       (or (not (eq mode (isa.x86::x86-mode :x86))) (isa.x86:x86-form-host-p g))
                       (isa.x86::x86-form-cost-units (isa.x86:x86f-name g))
                       (x86-symexec-p g)
                       (let ((c (x86-constraints g)))
                         (if (eq signedness :signed)
                             (and (equal (getf c :outs) (list hi))
                                  (let ((v (x86-form-value g hi)))
                                    ;; the high half of LO sign-extended to the dividend's width
                                    (and v (x86-same-on-samples-p v `(bit-field (wrap 128 (sext 64 ,rlo)) 64 64)
                                                                  (list rlo)))))
                             (and (null (getf c :outs))
                                  (let ((v (x86-form-value g :dest)))
                                    (and v (x86-same-on-samples-p (subst (first (first ops)) (first (second ops)) v) 0
                                                                  (list (first (first ops))))))))))))
              (isa.x86::x86-mode-list mode))))
      ;; of equal cost, the one with the most results that are constants whatever its operands (XOR's CF
      ;; and OF: no carry chain, a result no input's value reaches), then by name
      (flet ((constant-results (g)
               (multiple-value-bind (w env) (symexec (split-traps (isa.x86:x86f-body g))
                                                     (mapcar (lambda (o) (cons (first o) (first o))) (isa.x86:x86f-operands g)))
                 (+ (count-if (lambda (x) (and (symbolp (car x)) (integerp (simp (cdr x))))) w)
                    (count-if (lambda (o) (let ((v (second (assoc (first o) env))))
                                            (and (not (eq v (first o))) (integerp (simp v)))))
                              (isa.x86:x86f-operands g))))))
        (or (first (stable-sort (stable-sort (sort (copy-list cands) #'string< :key (lambda (g) (symbol-name (isa.x86:x86f-name g))))
                                             #'> :key #'constant-results)
                                #'< :key (lambda (g) (isa.x86::x86-form-cost-units (isa.x86:x86f-name g)))))
            (error "~S: no form sets the dividend's high half" (isa.x86:x86f-name f))))))

  (defun x86-div-tile-results (f signedness &optional quiet)
    "-> the quotient's and the remainder's expressions of division form F (above) over RAX and its
     operand, and its trap conditions: the dividend RDX:RAX (EDX:EAX) read as RAX alone, zero-extended (an
     unsigned division, RDX 0) or sign-extended (a signed one, RDX its sign), and an unsigned division's
     FLOOR and MOD of those values that are never negative as TRUNCATE and REM, the guests' spelling;
     QUIET: nil where RDX is read otherwise (the dividend read with the other signedness)"
    (let* ((op (first (isa.x86:x86f-operands f)))
           (w (fourth op))
           (rax (find-symbol "RAX" :isa.x86)) (rdx (find-symbol "RDX" :isa.x86))
           (wide (if (= w 64) `(logior (ash ,rdx 64) ,rax) `(logior (ash (wrap 32 ,rdx) 32) (wrap 32 ,rax))))
           (dividend (if (eq signedness :signed) `(sext 64 ,rax) (if (= w 64) rax `(wrap 32 ,rax))))
           (w-env (symexec (split-traps (isa.x86:x86f-body f))
                           (list (cons (first op) (if (= w 64) (first op) `(wrap ,w ,(first op)))))))
           (q (cdr (assoc rax w-env))) (r (cdr (assoc rdx w-env)))
           (traps (loop for x in (reverse w-env)
                        when (equal (car x) '(:effect trap-cond))
                          collect (if (eq (cdr x) :unknown) :unknown (second (cdr x))))))
      (flet ((read-rax (e)
               (let ((e (subst dividend (if (eq signedness :signed) `(sext 128 ,wide) wide) e :test #'equal)))
                 (cond ((not (mentions-p e (list rdx))) (if (eq signedness :signed) e (sublis '((floor . truncate) (mod . rem)) e)))
                       (quiet (return-from x86-div-tile-results nil))
                       (t (error "the division ~S: RDX read other than as the dividend's high half: ~S"
                                 (isa.x86:x86f-name f) e))))))
        (values (read-rax q) (read-rax r) (mapcar #'read-rax traps)))))

  (defparameter *x86-div-check-values*
    '(0 1 2 3 7 -1 -2 -3 -7 #x7FFFFFFF #x80000000 #xFFFFFFFF #x100000000 #x7FFFFFFFFFFFFFFF #x8000000000000000
      #xFFFFFFFF80000000 #x123456789ABCDEF0 #xFEDCBA9876543210)
    "the operand values X86-DIV-TILES checks a division's trap conditions on, each pair of them (as 64-bit
     patterns)")

  (defun flatten-symbols (x)
    (cond ((symbolp x) (list x))
          ((consp x) (mapcan #'flatten-symbols (copy-list x)))
          (t nil)))

  ;; ---- control forms: what a jump, a call, a return, a push or a pop does -------------------
  ;; glue.lisp's control goals (GLUE-CONTROL-PLAN) read a host's forms as their effects on the next
  ;; instruction's address, the general registers and memory. A DEFX86 body says them itself: it reads and
  ;; writes its description's instruction pointer (RIP, EIP: as it runs, the address after the form) and its
  ;; general registers by name, and memory by MEM and SET-MEM.

  (defvar *x86-control-forms* nil "((mode key . forms) ...): X86-CONTROL-FORMS' answers")

  (defun x86-control-form (f mode)
    "-> (name params effects) of form F of x86 MODE (an X86-MODE) for glue.lisp's control goals, or nil
     where symexec does not read its body"
    (let* ((ops (isa.x86:x86f-operands f))
           (params (mapcar #'first ops))
           (pc (isa.x86::x86-mode-pc mode))
           (gprs (isa.x86::x86-mode-gprs mode))
           (env0 (append (mapcar (lambda (p) (cons p p)) params)
                         (list (cons pc pc))
                         (mapcar (lambda (g) (cons g g)) gprs))))
      (multiple-value-bind (w env) (symexec (split-traps (isa.x86:x86f-body f)) env0)
        (unless (or (assoc :unsupported w) (some (lambda (x) (eq (cdr x) :unknown)) w)
                    (some (lambda (b) (eq (second b) :unknown)) env))
          (labels ((val (e)
                     (cond ((eq e pc) 'next)
                           ((and (symbolp e) (member e gprs)) (list :reg (position e gprs)))
                           ((atom e) e)
                           ((and (eq (car e) 'mem) (= (length e) 3)) (list :mem (second e) (val (third e))))
                           (t (mapcar #'val e))))
                   (place (x)
                     (cond ((eq x pc) :npc)
                           ((member x gprs) (list :reg (position x gprs)))
                           ((member x params) (list :reg x))
                           (t x))))
            (let ((effects nil) (seen nil))
              (dolist (x w)
                (cond ((and (consp (car x)) (eq (first (car x)) :effect) (eq (second (car x)) 'set-mem))
                       (let ((m (cdr x)))
                         (push (cons (list :mem (second m) (val (third m))) (val (fourth m))) effects)))
                      ((and (symbolp (car x)) (not (member (car x) seen)))
                       (push (car x) seen)
                       (push (cons (place (car x)) (val (cdr x))) effects))))
              (dolist (b env)
                (unless (or (member (first b) seen) (eq (second b) (first b)))
                  (push (cons (place (first b)) (val (second b))) effects)))
              (list (isa.x86:x86f-name f) params (nreverse effects))))))))

  (defun x86-control-forms (key)
    "the forms of x86 description KEY (:x86, :i386) that read or write its instruction pointer or a general
     register no operand names (the stack's forms), as (name params effects) (X86-CONTROL-FORM): of x86-64's,
     those the build CPU runs"
    (or (cdr (assoc key *x86-control-forms*))
        (let* ((mode (isa.x86::x86-mode key))
               (watch (cons (isa.x86::x86-mode-pc mode) (isa.x86::x86-mode-gprs mode)))
               (forms (loop for f in (reverse (isa.x86::x86-mode-list mode))
                            when (and (isa.x86:x86f-body f) (null (isa.x86:x86f-unread f)) (not (isa.x86:x86f-float f))
                                      (or (not (eq key :x86)) (isa.x86:x86-form-host-p f))
                                      (mentions-p (isa.x86:x86f-body f) watch))
                              collect (x86-control-form f mode))))
          (setq forms (remove nil forms))
          (push (cons key forms) *x86-control-forms*)
          forms)))

  (defun x86-sample-bytes (key name)
    "the bytes of form NAME of x86 description KEY with its register operands 0, a memory-only operand
     [RAX], and no immediate: what glue.lisp's control and status goals take the fewest of"
    (let ((buf (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
          (f (isa.x86::find-x86-form name (isa.x86::x86-mode key))))
      (cond ((not (eq key :x86))
             (funcall (find-symbol "I386-EMIT" :isa.i386) buf 0 (isa.x86::x86f-index f) 0 0 0))
            ;; a form whose r/m is memory only (LDMXCSR): its memory operand [RAX]
            ((find 'isa.x86::mem (isa.x86:x86f-operands f) :key #'third)
             (funcall (find-symbol "X86-EMIT-MEM" :isa.x86) buf 0 (isa.x86::x86f-index f) 0 0 16 1 0 0 0))
            (t (funcall (find-symbol "X86-EMIT" :isa.x86) buf 0 (isa.x86::x86f-index f) 0 0 0 0)))))

  (defvar *x86-tile-bytes* (make-hash-table :test 'equal) "(key . op) -> X86-TILE-BYTES's answer")

  (defun x86-tile-bytes (key op)
    "the bytes of tile operation OP of x86 description KEY (:x86, :i386) by its encoder (X86-SAMPLE-BYTES):
     of the form OP names, or of each form a compound operation names ((:mem f), (:cc producer
     consumer)); nil when OP names no form"
    (multiple-value-bind (v hit) (gethash (cons key op) *x86-tile-bytes*)
      (if hit
          v
          (setf (gethash (cons key op) *x86-tile-bytes*)
                (let ((forms (isa.x86::x86-mode-forms (isa.x86::x86-mode key))) (n nil))
                  (labels ((walk (x)
                             (cond ((consp x) (walk (car x)) (walk (cdr x)))
                                   ((and x (symbolp x) (not (keywordp x)) (gethash x forms))
                                    (setq n (+ (or n 0) (x86-sample-bytes key x)))))))
                    (walk op))
                  n)))))

  (defun x86-64-control-forms () (x86-control-forms :x86))
  (defun x86-64-form-bytes (name) (x86-sample-bytes :x86 name))
  (defun x86-64-tile-bytes (op) (x86-tile-bytes :x86 op))
  (defun i386-tile-bytes (op) (x86-tile-bytes :i386 op))
  (defun x86-64-abi-host () :x86-64)
  (defun i386-control-forms () (x86-control-forms :i386))
  (defun i386-form-bytes (name) (x86-sample-bytes :i386 name))
  (defun i386-abi-host () :i386)
  (define-isel-host-entry :x86 :control-forms 'x86-64-control-forms)
  (define-isel-host-entry :x86 :form-bytes 'x86-64-form-bytes)
  (define-isel-host-entry :x86 :abi-host 'x86-64-abi-host)
  (define-isel-host-entry :x86 :tile-bytes 'x86-64-tile-bytes)
  (define-isel-host-entry :i386 :control-forms 'i386-control-forms)
  (define-isel-host-entry :i386 :form-bytes 'i386-form-bytes)
  (define-isel-host-entry :i386 :abi-host 'i386-abi-host)
  (define-isel-host-entry :i386 :tile-bytes 'i386-tile-bytes))
