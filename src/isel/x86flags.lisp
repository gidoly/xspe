;;;; x86flags.lisp - x86-64's float flag tiles (scalar :xmm and packed :v128): MXCSR's sticky flags after a float form, read from its description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A scalar or packed 128-bit float form (ADDSD, VSQRTSS, VFMADD213SD, VADDPS, VFMADD213PS) writes its
;;;; IEEE flags into MXCSR (src/isa/x86/fp.lisp: its body's FPX, or-ed into MXCSR's flags by X86-FP-END).
;;;; The kit's code runs under MXCSR's reset value (fpmode.lisp: round to nearest even, no DAZ or FTZ,
;;;; every exception masked), so a form run with the flags cleared leaves in MXCSR the reset value and
;;;; exactly its own flags. A flag tile is that word: its operation (:fpflags FORM), its body MXCSR after
;;;; the form, a function of the form's float operands, its operands either those of the form's scalar tile
;;;; on general registers (x86vec.lisp's X86-SCALAR-GPR-TILES: a single's operand its register's low 32
;;;; bits) or those of its full-width 128-bit packed :v128 tile (4x f32 / 2x f64). The emitter clears the
;;;; flags (direct RIP-relative LDMXCSR from the block's constant pool), runs the form and stores MXCSR
;;;; into the state's scratch word, then loads that word into the tile's register (src/rec/genx86.lisp;
;;;; the loads and stores of MXCSR are glue goals, glue.lisp).
;;;;
;;;; The body is the description's: each of the form's float forms (X86-FP, X86-FP-FMA, VMAP) and their
;;;; helpers expanded, MXCSR bound to its reset value and FPX to 0, then X86-FP-END, whose #XM it checks
;;;; cannot be taken under the reset value (every value of the flags tried) and leaves out.
;;;; X86-MXCSR-FLAGS, the one function in it, is written as the places x86's float mode declares for the
;;;; flags (fpmode.lisp's :exceptions :sticky), checked equal to it on each flag.
;;;;
;;;; Beside the body, the tile says what fpflags.lisp's cover needs: :flags-of the operation (OP FMT RM)
;;;; or (:vec NLANES (OP FMT RM)), :flag-args its operands as the body names them, :flag-layout where each
;;;; of core's flags is in the word ((core-bit . mxcsr-bit) ...), :tininess when the form detects it (x86:
;;;; after rounding); and for the emitter :status-reset, the value it loads MXCSR with. A form with
;;;; embedded rounding (an EVEX {er}) records no flag: it has no flag tile.
;;;;
;;;; The glue's status goals (glue.lisp: MXCSR loaded from a state word, stored into one) take their forms
;;;; from X86-64-STATUS-FORMS: each form whose body reads or writes MXCSR and nothing else, over one 32-bit
;;;; memory operand (LDMXCSR, STMXCSR, their VEX twins), its effects read by symexec. A flag tile's price
;;;; (X86-FP-FLAGS-COST) is its form's, each float operand's move into an XMM register (or :rw :v128 copy),
;;;; MXCSR loaded from the pool, stored to scratch, and the word loaded back.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun x86-flag-mode () (float-mode 'isa.x86::x86))

  (defun x86-flag-layout ()
    "((core-bit . mxcsr-bit) ...) of core's five IEEE flags (fpflags.lisp's *FFLAG-BITS*), from x86's
     declared float mode (:exceptions :sticky), each checked against the description's X86-MXCSR-FLAGS"
    (let ((sticky (getf (getf (x86-flag-mode) :exceptions) :sticky)))
      (loop for (name . b) in *fflag-bits*
            collect (let ((at (second (assoc name sticky))))
                      (unless (and at (eql (isa.x86::x86-mxcsr-flags (ash 1 b)) (ash 1 at)))
                        (error "x86's declared ~S flag at ~S is not X86-MXCSR-FLAGS' ~S" name at
                               (isa.x86::x86-mxcsr-flags (ash 1 b))))
                      (cons b at)))))

  (defun x86-flag-expand (x layout)
    "X, a float form's body, with each macro of x86's description expanded and X86-MXCSR-FLAGS written as
     LAYOUT's places"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          ((eq (car x) 'isa.x86::x86-mxcsr-flags)
           (fflags-moved (x86-flag-expand (second x) layout) layout nil :up t))
          ((and (symbolp (car x))
                (or (eq (car x) 'vmap) (eq (symbol-package (car x)) (find-package :isa.x86)))
                (macro-function (car x)))
           (x86-flag-expand (macroexpand-1 x) layout))
          ((symbolp (car x)) (cons (car x) (mapcar (lambda (y) (x86-flag-expand y layout)) (cdr x))))
          (t (mapcar (lambda (y) (x86-flag-expand y layout)) x))))

  (defun x86-flag-end (mx fpx reset flag-bits)
    "X86-FP-END expanded, with its #XM left out once no value of FPX's FLAG-BITS low bits takes it under
     MXCSR's RESET value; an error where one does"
    (labels ((walk (x)
               (cond ((atom x) x)
                     ((and (eq (car x) 'when)
                           (find-if (lambda (f) (and (consp f) (eq (car f) 'raise))) (cddr x)))
                      (if (loop for k below (ash 1 flag-bits)
                                never (eval `(let ((,mx ,(logior reset k)) (,fpx ,k)) ,(second x))))
                          nil
                          (error "x86's #XM under MXCSR's reset value ~X" reset)))
                     (t (mapcar #'walk x)))))
      (walk (x86-flag-expand '(isa.x86::x86-fp-end) nil))))

  (defun x86-flag-word (f layout)
    "MXCSR after form F under its reset value, its flags cleared (the header), over F's operands; nil where
     symexec does not follow F's body"
    (let* ((mx (find-symbol "MXCSR" :isa.x86)) (fpx (find-symbol "FPX" :isa.x86))
           (reset isa.x86::+mxcsr-reset+)
           (bits (1+ (reduce #'max (mapcar #'second (getf (getf (x86-flag-mode) :exceptions) :sticky)))))
           (out (gensym "MXCSR"))
           (body `((let ((,mx ,reset) (,fpx 0))
                     ,@(x86-flag-expand (isa.x86:x86f-body f) layout)
                     ,(x86-flag-end mx fpx reset bits)
                     (setq ,out ,mx)))))
      (let ((w (symexec body (mapcar (lambda (o) (cons (first o) (first o))) (isa.x86:x86f-operands f)))))
        (unless (or (assoc :unsupported w) (some (lambda (x) (eq (cdr x) :unknown)) w))
          (let ((v (cdr (assoc out w))))
            (and v (simp v)))))))

  (defun x86-flag-tile (tl layout)
    "scalar flag tile (:fpflags FORM) of GPR-hosted float tile TL, or nil"
    (let* ((op (getf tl :op))
           (params (getf tl :params))
           (widths (getf tl :widths))
           (b (getf tl :body))
           (cvt (mentions-p b '(fcvt-to-int int-to-f))))
      (when (and (consp op) (eq (car op) :xmm)
                 (or (and (getf tl :exact) (every #'identity widths) (mentions-p b '(fadd fsub fmul fdiv fsqrt ffma fcvt)))
                     cvt))
        (let* ((f (isa.x86:find-x86-form (second op)))
               (h (and f (x86-flag-word f layout))))
          (when (and h (mentions-p h '(fflags)))
            ;; the form's operands as the scalar tile reads them: a double its register, a single its low 32 bits
            (let* ((h (simp (sublis (loop for p in params for w in widths when (eql w 64) collect (cons `(wrap 64 ,p) p))
                                    h :test #'equal)))
                   (fl (let ((found nil))
                         (labels ((walk (x)
                                    (when (consp x)
                                      (if (eq (car x) 'fflags) (pushnew x found :test #'equal) (mapc #'walk x)))))
                           (walk h))
                         (and (= (length found) 1) (first found))))
                   (parts (and fl (fflags-parts fl))))
              (when (and parts (eq (fifth parts) :after)
                         (every (lambda (a) (or (member a params)
                                                (and (consp a) (eq (car a) 'wrap) (eql (second a) 32) (member (third a) params))
                                                ;; an integer converted, sign-extended from its register's low bits
                                                (and (consp a) (eq (car a) 'sext) (member (second a) '(32 64))
                                                     (member (third a) params))))
                                (third parts))
                         (= (length (remove-duplicates (third parts) :test #'equal)) (length (third parts)))
                         (labels ((ok (x)
                                    (cond ((and (symbolp x) x (not (keywordp x)) (not (eq x t)))
                                           (or (member x params)
                                               (member x '(fadd fsub fmul fdiv fsqrt ffma fcvt fcvt-to-int int-to-f))))
                                          ((and (consp x) (not (eq (car x) 'quote))) (every #'ok (cdr x)))
                                          (t t))))
                           (ok h)))
                (list :op (list :fpflags (second op)) :rkind :i64 :params params
                      :okinds (mapcar (lambda (p) (declare (ignore p)) :i64) params)
                      :widths widths :rwidth 32 :body h :exact t
                      :flags-of (second parts) :flag-args (third parts) :flag-layout layout
                      :tininess (getf (x86-flag-mode) :tininess) :status-reset isa.x86::+mxcsr-reset+))))))))

  (defvar *x86-flag-tiles* nil "(scalar gpr tiles . flag tiles): X86-FLAG-TILES' answer")
  (defvar *x86-vec-flag-tiles* nil "(float v128 tiles . vec flag tiles): X86-VEC-FLAG-TILES' answer")

  (defun x86-flag-tiles ()
    "the flag tiles of the scalar float forms on general registers the build CPU runs"
    (let ((gpr (x86-scalar-gpr-tiles)))
      (unless (eq (car *x86-flag-tiles*) gpr)
        (let ((layout (x86-flag-layout)))
          (setq *x86-flag-tiles* (cons gpr (remove nil (mapcar (lambda (tl) (x86-flag-tile tl layout)) gpr))))))
      (cdr *x86-flag-tiles*)))

  (defun x86-vec-flag-tile (tl layout)
    "packed 128-bit flag tile (:fpflags FORM) for a full-width :v128 float tile TL (4x f32 or 2x f64)"
    (let* ((op (getf tl :op)) (params (getf tl :params)) (okinds (getf tl :okinds)))
      (when (and (symbolp op) (eq (getf tl :rkind) :v128) params
                 (every (lambda (k) (eq k :v128)) okinds))
        (let* ((f (isa.x86:find-x86-form op)) (h (and f (x86-flag-word f layout))) (found nil))
          (when (and h (mentions-p h '(fflags)))
            (labels ((walk (x) (when (consp x) (if (eq (car x) 'fflags) (pushnew x found :test #'equal) (mapc #'walk (cdr x)))))
                     (ok (x)
                       (cond ((and (symbolp x) x (not (keywordp x)) (not (eq x t)))
                              (or (member x params)
                                  (member x '(fadd fsub fmul fdiv fsqrt ffma fcvt fcvt-to-int int-to-f))))
                             ((and (consp x) (not (eq (car x) 'quote))) (every #'ok (cdr x)))
                             (t t))))
              (walk h)
              (multiple-value-bind (key nlanes tiny arg-params) (vec-fflags-lanes found #'fflags-parts params)
                (when (and key (eq tiny :after) (= (length found) nlanes)
                           (= (length arg-params) (length params)) (ok h))
                  (list :op (list :fpflags op) :rkind :i64 :params params :okinds okinds
                        :widths (mapcar (lambda (p) (declare (ignore p)) nil) params) :rwidth 32 :body h :exact t
                        :flags-of (list :vec nlanes key) :flag-args arg-params :flag-layout layout
                        :tininess (getf (x86-flag-mode) :tininess) :status-reset isa.x86::+mxcsr-reset+)))))))))

  (defun x86-vec-flag-tiles ()
    "the packed 128-bit flag tiles of the :v128 float forms the build CPU runs"
    (let ((flt (x86-float-tiles)))
      (unless (eq (car *x86-vec-flag-tiles*) flt)
        (let ((layout (x86-flag-layout)))
          (setq *x86-vec-flag-tiles* (cons flt (remove nil (mapcar (lambda (tl) (x86-vec-flag-tile tl layout)) flt))))))
      (cdr *x86-vec-flag-tiles*)))

  ;; ---- the status forms, a flag tile's price and schedule ------------------------------------------------

  (defvar *x86-status-forms* nil "X86-64-STATUS-FORMS' answer")

  (defun x86-64-status-forms ()
    "(name params effects) of each x86-64 form the build CPU runs whose body reads or writes MXCSR and
     nothing else, over one 32-bit memory operand (glue.lisp's status goals)"
    (or *x86-status-forms*
        (setq *x86-status-forms*
              (let ((mx (find-symbol "MXCSR" :isa.x86)) (out nil))
                (dolist (f (isa.x86:x86-form-list) (nreverse out))
                  (let ((ops (isa.x86:x86f-operands f)) (b (isa.x86:x86f-body f)))
                    (when (and b (null (isa.x86:x86f-float f)) (isa.x86:x86-form-host-p f) (mentions-p b (list mx))
                               (= (length ops) 1) (eq (third (first ops)) 'isa.x86::mem) (eql (fourth (first ops)) 32))
                      (let ((p (first (first ops))))
                        (multiple-value-bind (w env) (symexec b (list (cons p p) (cons mx mx)))
                          (let ((effects nil))
                            (dolist (x w)
                              (cond ((and (eq (car x) mx) (eq (cdr x) p)) (push (cons :status (list :mem 32 p)) effects))
                                    (t (setq effects :other))))
                            (dolist (e env)
                              (unless (or (eq effects :other) (eq (second e) (first e)))
                                (cond ((and (eq (first e) p) (eq (second e) mx))
                                       (push (cons (list :mem 32 p) :status) effects))
                                      ((and (eq (first e) mx) (eq (second e) p))
                                       (push (cons :status (list :mem 32 p)) effects))
                                      (t (setq effects :other)))))
                            (when (and (consp effects) (= (length effects) 1))
                              (push (list (isa.x86:x86f-name f) (list p) effects) out))))))))))))

  (define-isel-host-entry :x86 :status-forms 'x86-64-status-forms)

  (defun x86-fp-flags-parts (op)
    "the forms a flag tile OP, (:fpflags FORM), runs besides FORM: (moves status-load status-store), MOVES
     each float operand's into an XMM register (or :rw :v128 copy; nil for an integer or non-rw :v128 operand)"
    (let* ((tile (x86-tile-of-op op))
           (host (isel-host :x86))
           (v128-rw (and (eq (first (getf tile :okinds)) :v128) (x86-vec-rw-p (second op)))))
      ;; an integer operand (a conversion from one, :widths nil) is read from its general register: no move;
      ;; a destructive :v128 form (:rw operand index V128-RW) copies that operand via rec-vmov before running
      (list (loop for w in (getf tile :widths) for i from 0
                  collect (cond ((eql w 64) 'isa.x86::vmovq.xmm.r64/m64)
                                ((eql w 32) 'isa.x86::vmovd.xmm.r32/m32)
                                ((eql i v128-rw) 'isa.x86::movdqa.xmm.xmm/m128)
                                (t nil)))
            (glue-status-form :status-load host 64)
            (glue-status-form :status-store host 64))))

  (defun x86-fp-flags-cost (op)
    "a flag tile's price (the header): form + operand moves/copies + direct pool LDMXCSR + STMXCSR + load"
    (destructuring-bind (moves load store) (x86-fp-flags-parts op)
      (+ (x86-cost (second op) nil)
         (loop for m in moves when m sum (x86-cost m nil))
         (x86-cost load nil) (x86-cost store nil) (x86-cost 'isa.x86::mov.r32.r/m32 nil))))

  (defun x86-fp-flags-schedule (op deps emit-form)
    "flag tile OP's forms for MCA scheduling via EMIT-FORM"
    (destructuring-bind (moves load store) (x86-fp-flags-parts op)
      (let* ((l (funcall emit-form load nil))
             (q (funcall emit-form (second op) (cons l (loop for m in moves for d in deps
                                                              collect (if m (funcall emit-form m (list d)) d))))))
        (funcall emit-form 'isa.x86::mov.r32.r/m32 (list (funcall emit-form store (list q))))))))
