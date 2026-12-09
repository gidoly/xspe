;;;; hook.lisp - the hooks' forms, the trap at a hooked entry, the waits and the original code.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/hook.c, hook.h and version.c, and its
;;;; docs/platforms/nx/hooks.md ([SCARLETNX]).
;;;;
;;;; The table (gen/hooks.lisp, from ScarletNX's .hook files through
;;;; tools/hookgen) declares each hook: the function's symbol as the
;;;; module's dynamic symbol table spells it, its arguments and result, its
;;;; handler, the versions it holds for and the struct layouts it reads:
;;;;
;;;;   (defhook-family NAME)
;;;;   (defhook-struct "nn::os::X" SYMBOL INDEX :key K :lo LO :hi HI :size N :fields ((NAME TYPE OFFSET) ...))
;;;;   (defhook-decl "SYMBOL" :family F :handler H :ret TYPE :args ((NAME TYPE) ...) :key K :lo LO :hi HI
;;;;                 :layouts ((STRUCT INDEX) ...) ...)
;;;;
;;;; A body describes what the function does:
;;;;
;;;;   (defhook HANDLER (ARG ...) BODY...)
;;;;
;;;; Each argument is the declaration's, in its order, read from the
;;;; registers as AAPCS64 passes it ([AAPCS64]: an integer, a bool or an
;;;; address in the next of X0-X7): a uN zero-extended, an iN sign-extended,
;;;; a bool 0 or 1. The body's value is the result, in X0 (a 32-bit one
;;;; zero-extended); a :void function's value is dropped. Then the function
;;;; returns to X30. In the body, (field STRUCT NAME) is the offset of a
;;;; field of a struct the declaration uses, in the layout of the module's
;;;; version, and (struct-size STRUCT) its size: constants, as the table
;;;; gives one entry for each variant. A declaration with a float argument
;;;; or result, or a pattern ('*' in its symbol), has no entry here yet: the
;;;; A64 description has no FP registers, and a module's names are matched
;;;; whole.
;;;;
;;;; A hook that waits does so as the SDK function would, through the
;;;; kernel's wait (sched-block), with no SVC:
;;;;
;;;;   * (hook-block cpu KIND OBJ USEC): the thread waits; when it is woken
;;;;     it returns to X30, as from the function.
;;;;   * (hook-block-resume cpu KIND OBJ USEC): the thread waits; when it is
;;;;     woken it runs the body again with the same arguments,
;;;;     (hook-resumed) 1 and (hook-woke) the result that ended the wait.
;;;;
;;;; (hook-retry cpu) ends the call with no effect, and the thread calls the
;;;; function again after the others had a turn: for a lock word the SDK's
;;;; own code (a function that is not hooked) holds while it is preempted.
;;;;
;;;; (hook-original cpu) runs the function's own code instead, from its entry
;;;; with the registers as the call left them: a tail call to the original
;;;; first instruction, kept in the site's trampoline, then a jump back past
;;;; the trap.
;;;;
;;;; The hook area (+HOOK-BASE+, params.lisp) holds a resume word (an SVC
;;;; of +HOOK-TRAP+) and a trampoline of 32 bytes for each site: the first
;;;; instruction, `ldr x17, #12`, `br x17`, and the address after the trap.
;;;; X17 (IP1) is the register AAPCS64 gives a veneer, which no caller keeps
;;;; across a call. A first instruction that reads the pc (ADR, ADRP, a
;;;; branch, a literal load) cannot move: that site has no original
;;;; (counted, said once).

(in-package :sys.horizon.nn)

;;; ---- the forms, read at transpile time -----------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *hook-families* nil "the family symbols, in the table's order")
  (defvar *hook-structs* nil "((symbol index plist) ...): each declaration of a struct")
  (defvar *hook-decls* nil "((\"SYMBOL\" plist) ...): the table's entries, newest first")
  (defvar *hook-bodies* nil "((handler params body) ...): the DEFHOOK forms")

  (defun hook-fnv (name)
    "FNV-1a 64 ([FNV]) of the bytes of NAME, as hook-name-hash computes them in guest memory"
    (let ((h #xCBF29CE484222325))
      (loop for c across name
            do (setq h (ldb (byte 64 0) (* (logxor h (char-code c)) #x100000001B3))))
      h))

  (defun hook-struct-fields (sym index)
    (let ((s (find-if (lambda (e) (and (eq (first e) sym) (= (second e) index))) *hook-structs*)))
      (unless s (error "DEFHOOK: no declaration ~A of struct ~A" index sym))
      (third s)))

  (defun hook-subst-fields (form layouts)
    "FORM with each (field STRUCT NAME) and (struct-size STRUCT) the constant of the variant LAYOUTS give"
    (cond ((atom form) form)
          ((and (symbolp (first form)) (string= (symbol-name (first form)) "FIELD"))
           (let* ((sym (second form)) (u (assoc sym layouts)))
             (unless u (error "DEFHOOK: the declaration uses no struct ~A" sym))
             (let ((f (assoc (symbol-name (third form)) (getf (hook-struct-fields sym (second u)) :fields)
                             :key #'symbol-name :test #'string=)))
               (unless f (error "DEFHOOK: struct ~A has no field ~A" sym (third form)))
               (third f))))
          ((and (symbolp (first form)) (string= (symbol-name (first form)) "STRUCT-SIZE"))
           (let ((u (assoc (second form) layouts)))
             (unless u (error "DEFHOOK: the declaration uses no struct ~A" (second form)))
             (getf (hook-struct-fields (second form) (second u)) :size)))
          (t (mapcar (lambda (x) (hook-subst-fields x layouts)) form)))))

(defmacro defhook-family (name)
  (unless (member name *hook-families*) (setq *hook-families* (append *hook-families* (list name))))
  nil)

(defmacro defhook-struct (name sym index &rest plist)
  (declare (ignore name))
  (push (list sym index plist) *hook-structs*)
  nil)

(defmacro defhook-decl (symbol &rest plist)
  (let* ((pkg (find-package "SYS.HORIZON.NN"))
         (copy (copy-list plist)))
    (when (getf copy :handler)
      (setf (getf copy :handler) (intern (symbol-name (getf copy :handler)) pkg)))
    (when (getf copy :family)
      (setf (getf copy :family) (intern (symbol-name (getf copy :family)) pkg)))
    (push (list symbol copy) *hook-decls*))
  nil)

(defmacro defhook (handler params &body body)
  (let ((h (intern (symbol-name handler) (find-package "SYS.HORIZON.NN"))))
    (setq *hook-bodies* (cons (list h params body) (remove h *hook-bodies* :key #'first))))
  nil)

;;; ---- the state of the sites and of the threads in a hook --------------------------------------------------

(defconstant hook-site-max 1024)
(defconstant +hook-call-ret+ (+ +hook-trap+ hook-site-max 1))
(defconstant +hook-call-max+ 4)
(defconstant +hook-depth-max+ 8)

(declaim (type (unsigned-byte 32) *hook-sites* *hook-site* *hook-resumed* *hook-woke* *hook-pc-set*)
         (type (simple-array (unsigned-byte 64) (1024)) *hook-site-addr*)
         (type (simple-array (unsigned-byte 32) (1024)) *hook-site-entry* *hook-site-tramp*)
         (type (simple-array (unsigned-byte 32) (64)) *hook-resume*)
         (type (simple-array (unsigned-byte 64) (512)) *hook-save*))
(defparameter *hook-sites* 0)       ; the functions hooked
(defparameter *hook-site-addr* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *hook-site-entry* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hook-site-tramp* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)) ; 1: it has one
(defparameter *hook-site* 0)        ; the site the running body was entered at
(defparameter *hook-resumed* 0)     ; 1: the body runs again after its wait
(defparameter *hook-woke* 0)        ; then: the result that ended the wait
(defparameter *hook-pc-set* 0)      ; 1: the body chose where the thread goes on
(defparameter *hook-resume* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)) ; site + 1, by thread
(defparameter *hook-save* (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0))  ; X0-X7, by thread

(declaim (type (unsigned-byte 32) *hook-no-original-said*))
(defparameter *hook-no-original-said* 0)

(defun hook-svc-word (imm)
  "the A64 word of `svc #IMM`"
  (declare (type (unsigned-byte 32) imm))
  (logior #xD4000001 (ash (wrap 16 imm) 5)))

(defun hook-tramp-at (site)
  (declare (type (unsigned-byte 32) site))
  (+ +hook-base+ (* 32 (+ site 1))))

(declaim (notinline hook-call-guest))
(defun hook-call-guest (fn a0 a1 a2 a3)
  "call guest A64 function FN(A0, A1, A2, A3) synchronously inside a hook -> 1 if returned, 0 otherwise;
   dispatch.lisp defines this again with A64 state save/restore"
  (declare (type (unsigned-byte 64) fn a0 a1 a2 a3) (ignorable fn a0 a1 a2 a3))
  0)

;;; ---- a body's helpers --------------------------------------------------------------------------------------

(defun hook-tag ()
  "the calling thread's tag: its handle, as the SDK writes it in a lock's word"
  (aref *k-handle* *thr-current*))

(defmacro hook-resumed () '(= *hook-resumed* 1))
(defmacro hook-woke () '*hook-woke*)

(defun hook-block (cpu kind obj usec)
  "the calling thread waits for KIND on OBJ (USEC microseconds at most, 0
   none), and returns from the function when it is woken"
  (declare (type a64 cpu) (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj usec))
  (setf (a64-pc cpu) (aref (a64-x cpu) 30))
  (setq *hook-pc-set* 1)
  (sched-block *thr-current* kind obj usec))

(defun hook-block-resume (cpu kind obj usec)
  "the calling thread waits as in hook-block, and runs the body again with
   its arguments when it is woken"
  (declare (type a64 cpu) (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj usec))
  (let ((slot *thr-current*))
    (dotimes (i 8) (setf (aref *hook-save* (+ (* slot 8) i)) (aref (a64-x cpu) i)))
    (setf (aref *hook-resume* slot) (+ *hook-site* 1)
          (a64-pc cpu) +hook-base+)
    (setq *hook-pc-set* 1)
    (sched-block slot kind obj usec)))

(defun hook-retry (cpu)
  "the call starts again at the function's entry, after the other threads' turn"
  (declare (type a64 cpu))
  (setf (a64-pc cpu) (aref *hook-site-addr* *hook-site*))
  (setq *hook-pc-set* 1 *sched-switch* 1)
  nil)

(defun hook-original (cpu)
  "the function's own code runs for this call -> 1, or 0 when its site has
   none (said once)"
  (declare (type a64 cpu))
  (if (= (aref *hook-site-tramp* *hook-site*) 1)
      (progn (setf (a64-pc cpu) (hook-tramp-at *hook-site*))
             (setq *hook-pc-set* 1)
             1)
      (progn (when (= *hook-no-original-said* 0)
               (setq *hook-no-original-said* 1)
               (say 1 "hooks: a function whose first instruction reads the pc has no original code to run: "
                    "the call returns"))
             0)))
