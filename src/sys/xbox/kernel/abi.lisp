;;;; abi.lisp - the kernel's calls: DEFKERNEL, the arguments by calling convention, the return, the refusal.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (defkernel "Name" (a b c) body...) answers the export of that name
;;;; (gen/exports.lisp): its ordinal, its calling convention and its
;;;; argument bytes come from the table, and the argument names must be one
;;;; for each 4 bytes (a LARGE_INTEGER by value takes two: low, high). The
;;;; body sees the caller's state as C and the arguments as words; its value
;;;; is EAX. Each convention [NXDK] (xboxkrnl.exe.def's decorations):
;;;;
;;;;   :stdcall    the arguments on the stack, from [ESP+4]; the callee pops them
;;;;   :fastcall   the first in ECX, the second in EDX, the rest on the stack; the callee pops those
;;;;   :cdecl      on the stack; the caller pops them (DbgPrint)
;;;;
;;;; DEFINE-KERNEL-DISPATCH (last.lisp, after every body) makes KERNEL-CALL:
;;;; the trap of ordinal N reads the arguments, runs the body, and returns to
;;;; the caller (EAX, EIP from [ESP], ESP past the return address and what
;;;; the callee pops) unless the body set *K-NO-RETURN* (it gave the thread
;;;; other work: a thread's end, a guest routine called). A body that blocks
;;;; its thread sets *K-RESCHED*; the return is made first, and the thread
;;;; that wakes it writes the final EAX into its state. An ordinal with no
;;;; body is refused by its name: the run stops there, said one time.

(in-package :sys.xbox.kernel)

;; NTSTATUS values [NXDK] (ntstatus.h); the ones it has not are *(unverified)*
(defconstant +ok+ 0)
(defconstant +status-abandoned+ #x80)
(defconstant +status-user-apc+ #xC0)
(defconstant +status-alerted+ #x101)
(defconstant +status-timeout+ #x102)
(defconstant +status-pending+ #x103)
(defconstant +status-object-name-exists+ #x40000000)
(defconstant +status-buffer-overflow+ #x80000005)
(defconstant +status-no-more-files+ #x80000006)
(defconstant +status-unsuccessful+ #xC0000001)
(defconstant +status-not-implemented+ #xC0000002)          ; *(unverified)*
(defconstant +status-invalid-info-class+ #xC0000003)       ; *(unverified)*
(defconstant +status-invalid-handle+ #xC0000008)
(defconstant +status-invalid-parameter+ #xC000000D)
(defconstant +status-invalid-device-request+ #xC0000010)
(defconstant +status-end-of-file+ #xC0000011)
(defconstant +status-no-memory+ #xC0000017)
(defconstant +status-conflicting-addresses+ #xC0000018)    ; *(unverified)*
(defconstant +status-access-denied+ #xC0000022)
(defconstant +status-buffer-too-small+ #xC0000023)
(defconstant +status-object-type-mismatch+ #xC0000024)
(defconstant +status-object-name-not-found+ #xC0000034)
(defconstant +status-object-name-collision+ #xC0000035)
(defconstant +status-object-path-not-found+ #xC000003A)
(defconstant +status-mutant-not-owned+ #xC0000046)
(defconstant +status-semaphore-limit-exceeded+ #xC0000047)
(defconstant +status-insufficient-resources+ #xC000009A)
(defconstant +status-memory-not-allocated+ #xC00000A0)     ; *(unverified)*
(defconstant +status-file-is-a-directory+ #xC00000BA)
(defconstant +status-not-a-directory+ #xC0000103)          ; *(unverified)*

(declaim (type u8 *k-no-return* *k-resched*) (type u32 *k-refused*)
         (type (simple-array u64 (512)) *k-calls*)
         (type (simple-array u8 (512)) *k-said*))
(defparameter *k-no-return* 0)     ; 1: the body gave the thread other work, no return to the caller
(defparameter *k-resched* 0)       ; 1: the body changed which threads are ready
(defparameter *k-refused* 0)       ; the ordinal that stopped the run (0: none)
(defparameter *k-calls* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *k-said* (make-array 512 :element-type 'u8 :initial-element 0))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *kernel-data* (make-hash-table) "ordinal -> T: a datum with contents (data.lisp)")
  (defun kernel-export (name)
    (or (find name *kernel-exports* :key #'second :test #'string=)
        (error "DEFKERNEL: no export ~A in gen/exports.lisp" name)))
  (defun kernel-export-of (ord) (find ord *kernel-exports* :key #'first)))

(defmacro defkernel (name args &body body)
  (destructuring-bind (ord nm kind bytes) (kernel-export name)
    (declare (ignore nm))
    (when (eq kind :data) (error "DEFKERNEL ~A: a datum, not a function (DEFKDATA)" name))
    (when (and (member kind '(:stdcall :fastcall)) (/= (length args) (floor bytes 4)))
      (error "DEFKERNEL ~A: ~D argument words, the export has ~D bytes" name (length args) bytes))
    (let ((fn (intern (format nil "K-~A" (string-upcase name))))
          (typed (mapcar (lambda (a) (list a :u32)) args)))
      (hook-declare-syscall (format nil "xboxkrnl::~A (ordinal ~D)" name ord)
                            name :sysv-i386 +trap-base+ (list :imm ord) fn
                            (list :ret :u32 :args typed)
                            :selector-mask #x1FF :outcomes '(:go :blocked :ended))
      `(defun ,fn (c ,@args)
         ,(format nil "xboxkrnl.exe's ~A (ordinal ~D)" name ord)
         (declare (type i386 c) (type u32 ,@args) (ignorable c ,@args))
         (let ((r (progn ,@body)))
           (declare (type u32 r))
           r)))))

;; the argument forms of a call of KIND, at the trap (ESP at the return address), using HOOK-LAYOUT :sysv-i386
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *kernel-sp-reg*
    (abi-reg-number 'sysv-i386 (abi 'sysv-i386 :sp)))
  (defparameter *kernel-res-reg*
    (abi-reg-number 'sysv-i386 (first (abi-results 'sysv-i386 :int))))
  (defparameter *kernel-fastcall-regs*
    (mapcar (lambda (r) (abi-reg-number 'sysv-i386 r)) '("ECX" "EDX")))

  (defun kernel-arg-forms (kind args)
    (if (eq kind :fastcall)
        (append (loop for r in *kernel-fastcall-regs* for nil in args
                      collect `(gr c ,r))
                (loop for place in (hook-layout :sysv-i386 (nthcdr (length *kernel-fastcall-regs*) args))
                      collect `(rd32 (+ sp ,(+ 4 (second place))))))
        (loop for place in (hook-layout :sysv-i386 args)
              collect `(rd32 (+ sp ,(+ 4 (second place)))))))
  (defun kernel-pops (kind bytes)
    (case kind (:stdcall bytes) (:fastcall (max 0 (- bytes (* 4 (length *kernel-fastcall-regs*))))) (t 0))))

(defmacro kernel-sp (c) `(gr ,c ,*kernel-sp-reg*))
(defmacro kernel-res (c) `(gr ,c ,*kernel-res-reg*))

(defun kernel-return (c r ret pops)
  "the caller of the trap gets R in EAX, and goes on at RET with POPS bytes of arguments popped"
  (declare (type i386 c) (type u32 r ret pops))
  (unless (= *k-no-return* 1)
    (setf (kernel-res c) r (i386-eip c) ret (kernel-sp c) (wrap 32 (+ (kernel-sp c) 4 pops))))
  nil)

;; (say-export n): export N's name; (define-kernel-dispatch): KERNEL-CALL, after every body
(defmacro define-say-export ()
  `(defun say-export (n)
     (declare (type u32 n))
     (case n
       ,@(mapcar (lambda (e) `(,(first e) (host-write-string ,(second e)))) *kernel-exports*)
       ;; the kernel's own traps (thread.lisp)
       (512 (host-write-string "(a thread's routine returned)"))
       (513 (host-write-string "(a DPC's routine returned)"))
       (514 (host-write-string "(an interrupt routine returned)"))
       (otherwise (host-write-string "(no export)")))
     nil))
(define-say-export)

(defun kernel-refuse (c n)
  "export N has no body: the run stops, the name said"
  (declare (type i386 c) (type u32 n))
  (host-write-string "kernel: refused: ") (say-export n)
  (say 0 " (ordinal " (udec n) ") is not described yet; called from " (hex (rd32 (kernel-sp c)) 8) ", thread "
       (udec *cur*))
  (setq *k-refused* n)
  (cpu-stop 2)
  nil)

(defmacro define-kernel-dispatch ()
  `(defun kernel-call (c n)
     (declare (type i386 c) (type u32 n))
     (let* ((sp (kernel-sp c)) (ret (rd32 sp)))
       (declare (type u32 sp ret) (ignorable sp ret))
       (setq *k-no-return* 0 *k-resched* 0)
       (when (< n 512) (setf (aref *k-calls* n) (+ (aref *k-calls* n) 1)))
       (when (>= *fmt-verbose* 3)
         (host-write-string "kernel: ") (say-export n)
         (say 3 " from " (hex ret 8) " args " (hex (rd32 (+ sp 4)) 8) " " (hex (rd32 (+ sp 8)) 8) " "
              (hex (rd32 (+ sp 12)) 8) " " (hex (rd32 (+ sp 16)) 8) ", thread " (udec *cur*)))
       (case n
         ,@(loop for (ord nil plist) in (hook-syscalls :sysv-i386 +trap-base+)
                 collect (destructuring-bind (o name kind bytes) (kernel-export-of ord)
                           (declare (ignore o name))
                           `(,ord (kernel-return c (,(getf plist :handler) c ,@(kernel-arg-forms kind (getf plist :args)))
                                                 ret ,(kernel-pops kind bytes)))))
         (otherwise (kernel-own-trap c n)))
       (when (= *k-resched* 1) (schedule))
       nil)))
