;;;; svc.lisp - DEFSVC: an SVC's body, its registers read from the generated table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (defsvc lisp-name body...)
;;;;
;;;; defines the handler of the SVC that the table (svcdef.lisp, <build>/gen/
;;;; svc.lisp) names LISP-NAME, as (svc-LISP-NAME cpu), in the package of
;;;; LISP-NAME (another area's SVCs, src/os/horizon/ipc). The body sees each
;;;; argument the SVC takes in (an :in one, and Eden's :out-address, which is
;;;; a value in its registers) as a variable of the argument's name, read from
;;;; the 64-bit registers the table gives it: int32_t as a signed 32-bit value,
;;;; int64_t as a signed 64-bit one, every other type unsigned in its size.
;;;; Each :out argument is a variable too, 0 at the start; the body sets it.
;;;; The body's value is the SVC's result (a Result: the kernel's RC-
;;;; codes), which goes to its return register; then each :out argument goes
;;;; to its register, a 32-bit one zero-extended. A void SVC writes nothing.
;;;; No handler names a register by hand.
;;;;
;;;; A body that blocks its thread (sched-block) returns any result: whoever
;;;; ends the wait writes the real one (os-set-result, thread.lisp).
;;;;
;;;; With the trace on (*HORIZON-TRACE*, --log 4), an SVC that returns a
;;;; Result other than Success writes one line: the thread, the SVC's name,
;;;; its address, x30, each argument it takes in, and the result
;;;; (svc-trace-head and svc-trace-result, thread.lisp). A wait that ends
;;;; with a result other than Success writes its line in os-set-result.

(in-package :os.horizon.kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun horizon-has-a32-p ()
    "T when this build includes AArch32 in the wide space for 32-bit Horizon processes"
    (and (find-package :isa.a32) (getf (find-mem (find-symbol "ARM" "ISA.A32") nil) :space)))

  (defun a32sym (name)
    (or (find-symbol name "ISA.A32") (error "missing ISA.A32 symbol ~A" name)))

  (defvar *kernel-svcs* nil "((number . handler) ...): the SVCs with a body, for dispatch.lisp")

  (defun svc-decl-named (name)
    (or (find (symbol-name name) *svc-decls* :key (lambda (d) (symbol-name (second d))) :test #'string=)
        (error "DEFSVC: no SVC named ~A in the table" name)))

  (defun svc-type-bits (type)
    "(values bits signed) of the SVC argument type TYPE in a 64-bit program"
    (let ((e (find type *svc-types* :key #'first :test #'string=)))
      (unless e (error "DEFSVC: unknown argument type ~A" type))
      (values (* 8 (third e)) (and (member type '("int32_t" "int64_t") :test #'string=) t))))

  (defvar *svc-package* nil "while a DEFSVC expands: the package of its name, where its variables go")

  (defun svc-var (arg)
    (intern (symbol-name (first arg)) *svc-package*))

  (defun svc-read-form-64 (arg)
    "the value of argument ARG read from its 64-bit register"
    (multiple-value-bind (bits signed) (svc-type-bits (second arg))
      (let ((x `(aref (a64-x cpu) ,(first (fourth arg)))))
        (cond ((and signed (= bits 64)) `(sext 64 ,x))
              (signed `(sext ,bits (wrap ,bits ,x)))
              ((= bits 64) x)
              (t `(wrap ,bits ,x))))))

  (defun svc-read-form-32 (arg)
    "the value of argument ARG read from its 32-bit register(s) in *K-ARM*"
    (multiple-value-bind (bits signed) (svc-type-bits (second arg))
      (let* ((regs (fifth arg))
             (arm-r (find-symbol "ARM-R" "ISA.A32"))
             (r0 `(aref (,arm-r (aref *k-arm* *thr-current*)) ,(first regs))))
        (if (>= (length regs) 2)
            (let* ((r1 `(aref (,arm-r (aref *k-arm* *thr-current*)) ,(second regs)))
                   (v `(logior (wrap 64 ,r0) (ash (wrap 64 ,r1) 32))))
              (if signed `(sext 64 ,v) v))
            (cond ((and signed (= bits 64)) `(sext 64 (wrap 64 ,r0)))
                  (signed `(sext ,bits (wrap ,bits ,r0)))
                  ((= bits 64) `(wrap 64 ,r0))
                  (t `(wrap ,bits ,r0)))))))

  (defun svc-read-form (arg)
    "the value of argument ARG read from its register(s), 64-bit or 32-bit"
    (if (horizon-has-a32-p)
        `(if (= *npdm-is64* 0) ,(svc-read-form-32 arg) ,(svc-read-form-64 arg))
        (svc-read-form-64 arg)))

  (defun svc-write-form-32 (regs val)
    "write VAL to its 32-bit register(s) REGS in *K-ARM*"
    (let ((arm-r (find-symbol "ARM-R" "ISA.A32")))
      (if (>= (length regs) 2)
          `(setf (aref (,arm-r (aref *k-arm* *thr-current*)) ,(first regs)) (wrap 32 ,val)
                 (aref (,arm-r (aref *k-arm* *thr-current*)) ,(second regs)) (wrap 32 (ash ,val -32)))
          `(setf (aref (,arm-r (aref *k-arm* *thr-current*)) ,(first regs)) (wrap 32 ,val)))))

  (defun svc-var-type (arg)
    (multiple-value-bind (bits signed) (svc-type-bits (second arg))
      (if signed `(signed-byte ,bits) `(unsigned-byte ,bits))))

  (defun svc-clear-regs-64 (number plist outs)
    "64-bit registers among x0..x7 that SVC NUMBER does not return an output in"
    (if (= number #x28) ; ReturnFromException restores x0..x8 from ExceptionInfo
        nil
        (let ((kept (append (getf plist :ret64)
                            (when (member number '(#x20 #x42)) '(1 2 3 4 5 6 7)) ; light IPC payload
                            (mapcan (lambda (a) (copy-list (fourth a))) outs))))
          (loop for r below 8 unless (member r kept) collect r))))

  (defun svc-clear-regs-32 (number plist ins outs)
    "32-bit registers among r0..r3 and those of r4..r7 taken as inputs that SVC NUMBER does not return in"
    (if (= number #x28)
        nil
        (let ((kept (append (getf plist :ret32)
                            (when (member number '(#x20 #x42)) '(1 2 3 4 5 6 7))
                            (mapcan (lambda (a) (copy-list (fifth a))) outs)))
              (taken (mapcan (lambda (a) (copy-list (fifth a))) ins)))
          (loop for r below 8
                when (and (or (< r 4) (member r taken)) (not (member r kept)))
                collect r))))

  (defun svc-clear-forms-64 (regs)
    (mapcar (lambda (r) `(setf (aref (a64-x cpu) ,r) 0)) regs))

  (defun svc-clear-forms-32 (regs)
    (let ((arm-r (find-symbol "ARM-R" "ISA.A32")))
      (mapcar (lambda (r) `(setf (aref (,arm-r (aref *k-arm* *thr-current*)) ,r) 0)) regs))))

(defmacro when-a32 (&body body)
  (when (horizon-has-a32-p) `(progn ,@body)))

(defmacro if-a32 (then else)
  (if (horizon-has-a32-p) then else))

(defmacro defsvc (name &body body)
  (let* ((*svc-package* (if (eq (symbol-package name) (find-package :cl)) *package* (symbol-package name))) ; BREAK
         (decl (svc-decl-named name))
         (number (first decl))
         (plist (fourth decl))
         (args (getf plist :args))
         (ins (remove-if (lambda (a) (eq (third a) :out)) args))
         (outs (remove-if-not (lambda (a) (eq (third a) :out)) args))
         (fn (intern (format nil "SVC-~A" (symbol-name name)) *svc-package*))
         (void (string= (getf plist :ret) "void"))
         (clear64 (svc-clear-regs-64 number plist outs))
         (clear32 (svc-clear-regs-32 number plist ins outs))
         (result (gensym "RESULT")))
    (setq *kernel-svcs* (cons (cons number fn) (remove number *kernel-svcs* :key #'car)))
    `(defun ,fn (cpu)
       (declare (type a64 cpu))
       (let (,@(mapcar (lambda (a) `(,(svc-var a) ,(svc-read-form a))) ins)
             ,@(mapcar (lambda (a) `(,(svc-var a) 0)) outs))
         (declare ,@(mapcar (lambda (a) `(type ,(svc-var-type a) ,(svc-var a))) (append ins outs))
                  (ignorable ,@(mapcar #'svc-var (append ins outs))))
         ,(if void
              (if (or clear64 clear32)
                  `(progn
                     ,@body
                     (unless (= *k-parked* 1)
                       ,(if (horizon-has-a32-p)
                            `(if (= *npdm-is64* 0)
                                 (progn ,@(svc-clear-forms-32 clear32))
                                 (progn ,@(svc-clear-forms-64 clear64)))
                            `(progn ,@(svc-clear-forms-64 clear64))))
                     nil)
                  `(progn ,@body nil))
              ;; a request that the body parked (request-park) writes no register: its SVC runs again
              ;; with the arguments it had, and writes them when it ends
              `(let ((,result (progn ,@body)))
                 (declare (type (unsigned-byte ,(if (= (svc-type-bits (getf plist :ret)) 64) 64 32)) ,result))
                 (unless (= *k-parked* 1)
                   ,(if (horizon-has-a32-p)
                        `(if (= *npdm-is64* 0)
                             (progn
                               ,(svc-write-form-32 (getf plist :ret32) result)
                               ,@(mapcar (lambda (a) (svc-write-form-32 (fifth a) (svc-var a))) outs)
                               ,@(svc-clear-forms-32 clear32))
                             (progn
                               (setf (aref (a64-x cpu) ,(first (getf plist :ret64))) ,result)
                               ,@(mapcar (lambda (a)
                                           `(setf (aref (a64-x cpu) ,(first (fourth a)))
                                                  ,(multiple-value-bind (bits) (svc-type-bits (second a))
                                                     `(wrap ,bits ,(svc-var a)))))
                                         outs)
                               ,@(svc-clear-forms-64 clear64)))
                        `(progn
                           (setf (aref (a64-x cpu) ,(first (getf plist :ret64))) ,result)
                           ,@(mapcar (lambda (a)
                                       `(setf (aref (a64-x cpu) ,(first (fourth a)))
                                              ,(multiple-value-bind (bits) (svc-type-bits (second a))
                                                 `(wrap ,bits ,(svc-var a)))))
                                     outs)
                           ,@(svc-clear-forms-64 clear64)))
                   ,@(when (string= (getf plist :ret) "Result")
                       ;; the trace (*HORIZON-TRACE*, --log 4): a result other than Success, with the arguments in
                       `((when (and (= *horizon-trace* 1) (/= ,result 0))
                           (svc-trace-head cpu ,number)
                           ,@(mapcar (lambda (a)
                                       (let ((bits (svc-type-bits (second a))))
                                         `(progn (host-write-string ,(format nil ", ~(~A~) " (first a)))
                                                 (host-write-hex (wrap ,bits ,(svc-var a))
                                                                 ,(if (= bits 64) 10 (ceiling bits 4))))))
                                     ins)
                           (svc-trace-result ,result)))))
                 nil))))))
