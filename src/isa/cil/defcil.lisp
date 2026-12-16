;;;; defcil.lisp - DEFCIL: stack-slot bindings, trap wrappers, and 48-bit little-endian encodings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *cil-defined* nil "Mnemonics registered via DEFCIL")

  (defun cil-word-operands (o)
    "Operands fitting inside the 48-bit fetch container (omits 64-bit inline immediates)."
    (let ((bits (if (cil-op-prefix o) 16 8))
          (out nil))
      (dolist (f (cil-op-operands o) (nreverse out))
        (let ((w (second f)))
          (when (<= (+ bits w) 48)
            (push f out)
            (incf bits w))))))

  (defun cil-encoding (o)
    "MSB-to-LSB 48-bit DEFINSN pattern for little-endian byte stream O."
    (let ((low (list (format nil "~8,'0B" (or (cil-op-prefix o) (cil-op-opcode o)))))
          (bits (if (cil-op-prefix o) 16 8)))
      (when (cil-op-prefix o)
        (push (format nil "~8,'0B" (cil-op-opcode o)) low))
      (dolist (f (cil-word-operands o))
        (push (format nil "~(~A~):~D" (first f) (second f)) low)
        (incf bits (second f)))
      (when (< bits 48)
        (push (make-string (- 48 bits) :initial-element #\-) low))
      (format nil "~{~A~^ ~}" low)))

  (defun cil-entry-models (features)
    (remove-if-not (lambda (m) (every (lambda (f) (cil-model-has m f)) features)) (cil-models)))

  (defun cil-pop-bindings (names pops)
    (unless (= (length names) (length pops))
      (error "DEFCIL: ~D names for pops ~S" (length names) pops))
    (let ((at (- (length pops))))
      (loop for n in names for i from at collect `(,n (stack-u64 ,i)))))

  (defun cil-push-form (pops pushes body)
    (let* ((p (length pops))
           (last-form (car (last body))))
      (cond
        ((null pushes) `(progn ,@body (move-sp ,(- p))))
        ((and (consp last-form) (eq (car last-form) 'push-slots))
         (let* ((vals (cdr last-form))
                (gs (loop for v in vals collect (gensym "S"))))
           (unless (= (length vals) (length pushes))
             (error "DEFCIL: push-slots of ~D values for pushes ~S" (length vals) pushes))
           `(progn ,@(butlast body)
                   (let ,(mapcar #'list gs vals)
                     ,@(loop for g in gs for i from (- p) collect `(set-stack-u64 ,i ,g))
                     (move-sp ,(- (length vals) p))))))
        ((= (length pushes) 1)
         (let ((r (gensym "R")))
           `(let ((,r (progn ,@body)))
              (set-stack-u64 ,(- p) ,r)
              (move-sp ,(- 1 p)))))
        (t (error "DEFCIL: multiple pushes ~S require push-slots" pushes)))))

  (defun cil-trap-form (traps effects)
    (if (null traps)
        effects
        (destructuring-bind (test kind &rest args) (first traps)
          `(if ,test (raise ,kind ,@args) ,(cil-trap-form (rest traps) effects)))))

  (defun cil-body-form (o names traps body)
    (let ((pops (cil-op-pops o))
          (pushes (cil-op-pushes o)))
      (cond
        ((eq pops :var)
         (when names (error "DEFCIL ~A: :var pops cannot bind names" (cil-op-mnemonic o)))
         (cil-trap-form traps `(progn ,@body)))
        ((eq pushes :var)
         `(let* ,(cil-pop-bindings names pops)
            (declare (ignorable ,@names))
            ,(cil-trap-form traps `(progn ,@body))))
        (t
         `(let* ,(cil-pop-bindings names pops)
            (declare (ignorable ,@names))
            ,(cil-trap-form traps (cil-push-form pops pushes body))))))))

(defmacro stack-u64 (k) `(reg slot (wrap 16 (+ (reg sp) ,k))))
(defmacro set-stack-u64 (k v) `(set-reg slot (wrap 16 (+ (reg sp) ,k)) (wrap 64 ,v)))
(defmacro move-sp (d) (if (eql d 0) nil `(set-reg sp (wrap 16 (+ (reg sp) ,d)))))
(defmacro local (n) `(reg slot (wrap 16 (+ (reg lp) ,n))))
(defmacro set-local (n v) `(set-reg slot (wrap 16 (+ (reg lp) ,n)) (wrap 64 ,v)))
(defmacro arg (n) `(reg slot (wrap 16 (+ (reg ap) ,n))))
(defmacro set-arg (n v) `(set-reg slot (wrap 16 (+ (reg ap) ,n)) (wrap 64 ,v)))

(defmacro defcil (mnemonic names &rest options-and-body)
  (let ((traps nil) (features nil) (body options-and-body) (forms nil))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (let ((opt (pop body)))
               (ecase (car opt)
                 (:trap (setq traps (append traps (cdr opt))))
                 (:feature (setq features (append features (cdr opt)))))))
    (let ((o (cil-op mnemonic)))
      (pushnew (cil-op-mnemonic o) *cil-defined*)
      (dolist (m (cil-entry-models features))
        (push `(definsn ,(cil-model-isa m) ,(cil-op-name o) ,(cil-encoding o)
                 (:asm ,(string-downcase (symbol-name (cil-op-mnemonic o)))
                       ,@(mapcar #'first (cil-word-operands o)))
                 (:doc ,(format nil "~(~A~) [ECMA-335 III]" (cil-op-mnemonic o)))
                 ,(cil-body-form o names traps body))
              forms)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (pushnew ',(cil-op-mnemonic (cil-op mnemonic)) *cil-defined*))
       ,@(nreverse forms)
       ',mnemonic)))

(defmacro defcil-n (pattern values var names &rest options-and-body)
  `(progn
     ,@(loop for v in values
             collect `(defcil ,(intern (format nil pattern v) :isa.cil) ,names
                        ,@(subst v var options-and-body)))))
