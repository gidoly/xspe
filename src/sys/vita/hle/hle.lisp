;;;; hle.lisp - the HLE of the Vita's system libraries: functions by NID, their arguments where AAPCS32 puts them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (defvhle "sceKernelDelayThread" :ret :i32 :args ((delay :u32)) body...)
;;;;
;;;; declares the system function of that name with its prototype in the
;;;; shared grammar of hooks (src/core/hook.lisp; ABI :aapcs32), and defines
;;;; its HLE. Its NID is the NID table's (nidtab.lisp, generated from
;;;; ScarletNX's .hook specs); the prototypes were written into the forms by
;;;; a script from the same table's types [SCARLETNX] (a function the table
;;;; has only from vita-headers' names, nidmore.lisp, keeps its parameters
;;;; as :u32 and a :u32 result). Each argument is read where the procedure
;;;; call standard puts it [AAPCS32] (a core register, an even pair of them,
;;;; the stack above SP, an S or D register: core's HOOK-LAYOUT), a 32-bit one
;;;; as a u32 and a 64-bit one as a u64; a stack argument only when the body
;;;; names it. The body's value is the result, in R0 (R0 and R1 for 64 bits,
;;;; S0 or D0 for a float; a :void function's in R0 too). CPU is the A32
;;;; state. The older form (defvhle "name" (params) body...) takes the
;;;; types and places from the table, the body naming its first arguments. A
;;;; function the table does not have is declared with its NID:
;;;;
;;;;   (defvhle-nid #xC1727F59 "sceKernelGetStdin" :ret :u32 :args () body...)
;;;;
;;;; The hooks are installed by :import (the NID imports): the default;
;;;; :via :none declares a function and defines no HLE.
;;;;
;;;; (defvhle-todo "name" ...) names functions known to have no HLE yet: each
;;;; logs its first call and returns 0; a name followed by a prototype's
;;;; plist declares it too. Every Vita NID names one function
;;;; wherever it is imported from, so a function is found by its NID alone.
;;;;
;;;; This area is detachable (machine.cmake: an HLE area): the loader and the
;;;; CPU call it through hooks that do nothing without it (link.lisp's
;;;; hle-resolve and hle-variable, cpu.lisp's hle-call and the others), which
;;;; the area's last file defines again (define-vita-dispatch).

(in-package :sys.vita)

;;; ---- the floating-point registers ---------------------------------------------------------------
;;; S[n] is the low (n even) or high (n odd) word of D[n >> 1] (Arm ARM A2.6.1), as src/isa/a32's sreg
(declaim (notinline cpu-vfp-s cpu-vfp-d cpu-set-vfp-s cpu-set-vfp-d))
(defun cpu-vfp-s (cpu n)
  (declare (type arm cpu) (type u32 n))
  (let ((d (aref (arm-d cpu) (ash n -1))))
    (logand (if (logbitp 0 n) (ash d -32) d) #xFFFFFFFF)))
(defun cpu-vfp-d (cpu n) (declare (type arm cpu) (type u32 n)) (aref (arm-d cpu) n))
(defun cpu-set-vfp-s (cpu n v)
  (declare (type arm cpu) (type u32 n v))
  (let ((d (aref (arm-d cpu) (ash n -1))))
    (setf (aref (arm-d cpu) (ash n -1))
          (if (logbitp 0 n)
              (logior (logand d #xFFFFFFFF) (ash (logand v #xFFFFFFFF) 32))
              (logior (logand d #xFFFFFFFF00000000) (logand v #xFFFFFFFF))))
    nil))
(defun cpu-set-vfp-d (cpu n v)
  (declare (type arm cpu) (type u32 n) (type u64 v))
  (setf (aref (arm-d cpu) n) v)
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *vhle-arg-regs*
    (mapcar (lambda (r) (abi-reg-number 'aapcs32 r)) (abi-args 'aapcs32 :int)))
  (defparameter *vhle-arg-sregs*
    (mapcar (lambda (r) (parse-integer r :start 1)) (abi-args 'aapcs32 :float)))
  (defparameter *vhle-res-regs*
    (mapcar (lambda (r) (abi-reg-number 'aapcs32 r)) (abi-results 'aapcs32 :int)))
  (defparameter *vhle-res-sregs*
    (mapcar (lambda (r) (parse-integer r :start 1)) (abi-results 'aapcs32 :float)))
  (defparameter *vhle-sp-reg*
    (abi-reg-number 'aapcs32 (abi 'aapcs32 :sp)))
  (defparameter *vhle-link-reg*
    (abi-reg-number 'aapcs32 (abi 'aapcs32 :link)))

  (defstruct (vhle-def (:conc-name vd-)) name nid index sym todo)
  (defvar *vhle-defs* nil "the HLE functions, newest first")

  (defun register-vhle (name nid todo)
    (let ((old (find nid *vhle-defs* :key #'vd-nid))
          (sym (intern (format nil "VHLE/~A" (string-upcase name)) :sys.vita)))
      (if old
          (progn (setf (vd-todo old) todo) old)
          (let ((d (make-vhle-def :name name :nid nid :sym sym :todo todo :index (length *vhle-defs*))))
            (push d *vhle-defs*)
            d))))

  (defun place-read (place type)
    "the form reading an argument of TYPE at PLACE"
    (let ((wide (member type '(:u64 :i64 :f64))))
      (ecase (first place)
        (:r `(aref (arm-r cpu) ,(nth (second place) *vhle-arg-regs*)))
        (:rr `(logior (aref (arm-r cpu) ,(nth (second place) *vhle-arg-regs*))
                      (ash (aref (arm-r cpu) ,(nth (1+ (second place)) *vhle-arg-regs*)) 32)))
        (:s `(cpu-vfp-s cpu ,(nth (second place) *vhle-arg-sregs*)))
        (:d `(cpu-vfp-d cpu ,(floor (nth (* 2 (second place)) *vhle-arg-sregs*) 2)))
        (:stack (if wide
                    `(mem-read 64 (wrap 32 (+ (aref (arm-r cpu) ,*vhle-sp-reg*) ,(second place))) :le)
                    `(mem-read 32 (wrap 32 (+ (aref (arm-r cpu) ,*vhle-sp-reg*) ,(second place))) :le))))))

  (defun result-write (place type v)
    "the forms writing the result V of TYPE at PLACE"
    (ecase (first place)
      (:r `(setf (aref (arm-r cpu) ,(first *vhle-res-regs*)) (wrap 32 ,v)))
      (:rr `(let ((r (wrap 64 ,v)))
              (setf (aref (arm-r cpu) ,(first *vhle-res-regs*)) (ldb (byte 32 0) r)
                    (aref (arm-r cpu) ,(second *vhle-res-regs*)) (ldb (byte 32 32) r))))
      (:s `(cpu-set-vfp-s cpu ,(first *vhle-res-sregs*) (wrap 32 ,v)))
      (:d (progn type `(cpu-set-vfp-d cpu ,(floor (first *vhle-res-sregs*) 2) (wrap 64 ,v)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *vita-vias* '(:import) "the ways the Vita installs a hook: its NID imports")

  (defun vhle-names-p (sym form)
    (cond ((eq form sym) t) ((consp form) (or (vhle-names-p sym (car form)) (vhle-names-p sym (cdr form)))) (t nil)))

  (defun vhle-proto (name plist)
    "PLIST's prototype checked and declared (*hook-decls*, ABI :aapcs32) -> its :via"
    (hook-check-proto name plist)
    (let ((via (hook-check-via name plist *vita-vias* :import)))
      (hook-declare name (list* :abi :aapcs32 :ret (getf plist :ret) :args (getf plist :args)
                               :variadic (or (getf plist :variadic) 0) :effects (or (getf plist :effects) :any)
                               :via via :install (hook-check-install name plist '(:thunk) :thunk) (hook-clobbers-given plist)))
      via))

  (defun vhle-typed (name nid plist body)
    "the DEFUN of a typed declaration: each argument read at its AAPCS32 place (a stack one only when the body
     names it), the result written at its place"
    (unless (eq (vhle-proto name plist) :none)
      (let* ((args (getf plist :args)) (variadic (eql (getf plist :variadic) 1))
             (ret (if (eq (getf plist :ret) :void) :u32 (getf plist :ret)))
             (bound (loop for a in args for place in (hook-layout :aapcs32 args variadic)
                          unless (and (eq (first place) :stack) (not (vhle-names-p (first a) body)))
                            collect (list (first a) (place-read place (second a)))))
             (d (register-vhle name nid nil)))
        `(defun ,(vd-sym d) (cpu)
           (declare (type arm cpu) (ignorable cpu))
           (let ,bound
             (declare (ignorable ,@(mapcar #'first bound)))
             (let ((v (progn ,@body)))
               ;; a call that switched threads or blocked (thread.lisp) leaves the registers alone
               (when (= *cpu-pc-set* 0) ,(result-write (hook-ret-place :aapcs32 ret variadic) ret 'v))))
           nil)))))

(defmacro defvhle (name &rest proto-and-body)
  (let ((decl (vnid-decl-by-name name)))
    (unless decl (error "defvhle: ~A is not in the NID table (defvhle-nid gives its NID)" name))
    (if (keywordp (first proto-and-body))
        (multiple-value-bind (plist body) (hook-split proto-and-body)
          (vhle-typed name (first decl) plist body))
        (let ((params (first proto-and-body)) (body (rest proto-and-body)))
          (destructuring-bind (nid fname family ret ret-place args variadic) decl
            (declare (ignore fname family variadic))
            ;; a spec that declares fewer arguments than the body names (ScarletNX's "f()" for a function it
            ;; answers without them): the rest are 32-bit, after the declared ones in R0-R3 and on the stack
            (when (> (length params) (length args))
              (unless (loop for a in args for i from 0 always (equal (third a) (list :r i)))
                (error "defvhle ~A: ~D parameters, the function has ~D" name (length params) (length args)))
              (let ((extra (nthcdr (length args)
                                   (hook-layout :aapcs32 (loop for nil below (length params) collect (list "a" :u32))))))
                (setq args (append args (loop for place in extra collect (list "a" :u32 place))))))
            (vhle-proto name (list :ret ret :args (loop for p in params for a in args collect (list p (second a)))))
            (let ((d (register-vhle name nid nil)))
              `(defun ,(vd-sym d) (cpu)
                 (declare (type arm cpu) (ignorable cpu))
                 (let ,(loop for p in params for a in args
                             collect `(,p ,(place-read (third a) (second a))))
                   (declare (ignorable ,@params))
                   (let ((v (progn ,@body)))
                     ;; a call that switched threads or blocked (thread.lisp) leaves the registers alone
                     (when (= *cpu-pc-set* 0) ,(result-write ret-place ret 'v))))
                 nil)))))))

(defmacro defvhle-nid (nid name &rest proto-and-body)
  (if (keywordp (first proto-and-body))
      (multiple-value-bind (plist body) (hook-split proto-and-body)
        (vhle-typed name nid plist body))
      (let* ((params (first proto-and-body)) (body (rest proto-and-body))
             (typed (mapcar (lambda (p) (list p :u32)) params))
             (d (register-vhle name nid nil)))
        (vhle-proto name (list :ret :u32 :args typed))
        `(defun ,(vd-sym d) (cpu)
           (declare (type arm cpu) (ignorable cpu))
           (let ,(loop for p in params for place in (hook-layout :aapcs32 typed)
                       collect `(,p ,(place-read place :u32)))
             (declare (ignorable ,@params))
             (let ((v (progn ,@body)))
               (when (= *cpu-pc-set* 0) ,(result-write (hook-ret-place :aapcs32 :u32) :u32 'v))))
           nil))))

;; each NAME of NAMES may be followed by the plist of its prototype
(defmacro defvhle-todo (&rest names)
  (loop while names
        do (let ((n (pop names)) (plist nil))
             (loop while (and names (keywordp (first names)))
                   do (setq plist (append plist (list (pop names) (pop names)))))
             (let ((decl (vnid-decl-by-name n)))
               (unless decl (error "defvhle-todo: ~A is not in the NID table" n))
               (unless (and plist (eq (vhle-proto n plist) :none))
                 (register-vhle n (first decl) t)))))
  nil)

;;; ---- the dispatch, generated once every defvhle is loaded -------------------------------------------

(declaim (type (simple-array u32 (4096)) *hle-calls*) (type u8 *hle-log*))
(defparameter *hle-calls* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *hle-log* 0)       ; 1: every HLE call

(defmacro define-vita-dispatch ()
  (let ((defs (reverse *vhle-defs*)))
    (when (> (length defs) +hle-max+) (error "more than ~D HLE functions" +hle-max+))
    `(progn
       (defconstant +hle-function-count+ ,(length defs))
       (defun hle-resolve (lib nid)
         (declare (type u32 lib nid) (ignorable lib))
         (case nid
           ,@(mapcar (lambda (d) `(,(vd-nid d) ,(vd-index d))) defs)
           (otherwise -1)))
       (defun hle-name (index)
         (declare (type u32 index))
         (case index
           ,@(mapcar (lambda (d) `(,(vd-index d) (host-write-string ,(vd-name d)))) defs)
           (otherwise (host-write-string "?")))
         nil)
       (defun hle-call (cpu index)
         (declare (type arm cpu) (type u32 index))
         (when (< index 4096) (setf (aref *hle-calls* index) (wrap 32 (+ (aref *hle-calls* index) 1))))
         (when (or (= *hle-log* 1) (>= *fmt-verbose* 3))
           (host-write-string "hle: ") (hle-name index) (host-write-string " (")
           ,@(loop for r in *vhle-arg-regs* for i from 0
                   append `(,@(when (> i 0) `((host-write-string ", ")))
                            (host-write-hex (aref (arm-r cpu) ,r) 1)))
           (host-write-string ") thread ") (host-write-udec *cur-thread*)
           (host-write-string " from ") (host-write-hex (aref (arm-r cpu) ,*vhle-link-reg*) 8)
           (host-newline))
         ;; a call made again after its wait timed out spends the flag (thread.lisp)
         (let ((seq (thread-wait-seq)) (th *cur-thread*))
           (case index
             ,@(mapcar (lambda (d)
                         `(,(vd-index d)
                           ,(if (vd-todo d)
                                `(progn (setq *hle-todo-calls* (+ *hle-todo-calls* 1))
                                        (when (= (aref *hle-calls* ,(vd-index d)) 1)
                                          (say 1 ,(format nil "hle: TODO ~A" (vd-name d))))
                                        ,(result-write (hook-ret-place :aapcs32 :u32) :u32 0))
                                `(,(vd-sym d) cpu))))
                       defs)
             (otherwise nil))
           (thread-call-done seq th))
         nil)
       (defun hle-write-calls ()
         ,@(mapcar (lambda (d)
                     `(let ((n (aref *hle-calls* ,(vd-index d))))
                        (when (> n 0) (say 0 "calls " (udec n) ,(format nil " ~A" (vd-name d))))))
                   defs)
         nil))))
