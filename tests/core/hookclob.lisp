;;;; hookclob.lisp - a hook's clobber set (src/core/hook.lisp, "Registers"): the ABI's result registers by default.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For each ABI of src/core/abi.lisp with results, the set HOOK-CLOBBERS infers for :void, :u32, :u64 and
;;;; :f64 results; an explicit list and :abi (the caller-saved set). The ABI none's refusal is
;;;; core_hookclob_none (hookclob_none.lisp).

(in-package :core)

(defmacro hookclob-print ()
  `(progn
     ,@(loop for abi in '(:sysv-x86-64 :win64 :aapcs64 :mips-o32 :mips-eabi32 :mips-eabi64 :aapcs32 :sysv-i386 :ppc32-eabi :ppc64-elf :sh-elf)
             collect `(format t "~(~A~): void ~S, u32 ~S, u64 ~S, f64 ~S~%" ,abi
                              ',(hook-clobbers "t" abi '(:ret :void)) ',(hook-clobbers "t" abi '(:ret :u32))
                              ',(hook-clobbers "t" abi '(:ret :u64)) ',(hook-clobbers "t" abi '(:ret :f64))))
     (format t "mips-o32 explicit: ~S~%" ',(hook-clobbers "t" :mips-o32 '(:ret :void :clobbers ("R2" "R8"))))
     (format t "mips-o32 :abi: ~S~%" ',(hook-clobbers "t" :mips-o32 '(:ret :void :clobbers :abi)))
     (format t "sysv-x86-64 :abi: ~S~%" ',(hook-clobbers "t" :sysv-x86-64 '(:ret :void :clobbers :abi)))
     ;; hook-layout & hook-ret-place for :sysv-i386, :ppc32-eabi, :sh-elf
     (format t "layout sysv-i386: ~S~%"
             ',(hook-layout :sysv-i386 '((a :u32) (b :u64) (c :addr) (d :f32) (e :f64))))
     (format t "ret sysv-i386: ~S~%"
             ',(mapcar (lambda (r) (hook-ret-place :sysv-i386 r)) '(:void :u32 :u64 :f32 :f64)))
     (format t "layout ppc32-eabi: ~S~%"
             ',(hook-layout :ppc32-eabi '((a :u32) (b :u64) (c :u32) (d :f32) (e :f64)
                                          (f :u32) (g :u32) (h :u32) (i :u32) (j :u64))))
     (format t "ret ppc32-eabi: ~S~%"
             ',(mapcar (lambda (r) (hook-ret-place :ppc32-eabi r)) '(:void :u32 :u64 :f32 :f64)))
     (format t "layout ppc64-elf: ~S~%"
             ',(hook-layout :ppc64-elf '((a :u32) (b :u64) (c :addr) (d :f32) (e :f64)
                                         (f :u64) (g :u64) (h :u64) (i :u64) (j :u64) (k :u64))))
     (format t "ret ppc64-elf: ~S~%"
             ',(mapcar (lambda (r) (hook-ret-place :ppc64-elf r)) '(:void :u32 :u64 :f32 :f64)))
     (format t "layout mips-eabi32: ~S~%"
             ',(hook-layout :mips-eabi32 '((a :u32) (b :u64) (c :u32) (d :u32) (e :u32) (f :u32) (g :u32) (h :u32)
                                           (f0 :f32) (i :u64))))
     (format t "ret mips-eabi32: ~S~%"
             ',(mapcar (lambda (r) (hook-ret-place :mips-eabi32 r)) '(:void :u32 :u64 :f32 :f64)))
     (format t "layout mips-eabi64: ~S~%"
             ',(hook-layout :mips-eabi64 '((a :u32) (b :u64) (c :u32) (d :u32) (e :u32) (f :u32) (g :u32) (h :u32)
                                           (f0 :f32) (i :u64))))
     (format t "ret mips-eabi64: ~S~%"
             ',(mapcar (lambda (r) (hook-ret-place :mips-eabi64 r)) '(:void :u32 :u64 :f32 :f64)))
     (format t "layout sh-elf: ~S~%"
             ',(hook-layout :sh-elf '((a :u32) (b :u64) (c :u32) (d :u32)
                                      (f0 :f32) (d0 :f64) (f1 :f32) (x :u64))))
     (format t "ret sh-elf: ~S~%"
             ',(mapcar (lambda (r) (hook-ret-place :sh-elf r)) '(:void :u32 :u64 :f32 :f64)))))

(hookclob-print)

;; End-to-end test of DEFINE-SWI-HOOK-MACRO and DEFINE-SWI-DISPATCH on :sh-elf
(defconstant +test-swi-base+ #x0C000100)
(defparameter *test-swi-count* 0)

(define-swi-hook-macro def-test-swi
  :abi :sh-elf
  :at +test-swi-base+
  :selector :imm
  :selector-mask #xFF
  :prefix "TEST/SWI-"
  :package :core
  :outcomes (:go :ended)
  :cpu-sym regs
  :arg-type u32
  :reg-form (lambda (idx) `(aref regs ,(+ 4 idx)))
  :stack-form (lambda (off) `(+ 1000 ,off))
  :ret-form (lambda (place val) `(setf (aref regs ,(second place)) (wrap 32 ,val))))

(def-test-swi (#x01 #x02) "Test::Add" :ret :u32 :args ((x :u32) (y :u32))
  (wrap 32 (+ x y)))

(def-test-swi #x03 "Test::Store" :ret :void :args ((v :u32))
  (setf (aref regs 1) v)
  nil)

(define-swi-dispatch test-swi-dispatch
  :abi :sh-elf
  :at +test-swi-base+
  :mask #xFF
  :cpu-sym regs
  :num-sym num
  :prologue ((setq *test-swi-count* (+ *test-swi-count* 1)))
  :otherwise ((setf (aref regs 0) #xDEAD)))

(let ((regs (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
  (setf (aref regs 4) 10 (aref regs 5) 32)
  (test-swi-dispatch regs #x01)
  (let ((r1 (aref regs 0)))
    (setf (aref regs 4) 7 (aref regs 5) 8)
    (test-swi-dispatch regs #x02)
    (let ((r2 (aref regs 0)))
      (setf (aref regs 4) 99)
      (test-swi-dispatch regs #x03)
      (let ((r3 (aref regs 1)))
        (test-swi-dispatch regs #xFF)
        (format t "swi-dispatch: r1=~D r2=~D r3=~D unk=~X calls=~D~%"
                r1 r2 r3 (aref regs 0) *test-swi-count*)))))

;; End-to-end test of :ppc64-elf with constant-symbol selectors, :selector "R11",
;; :selector-mask nil, :cpu-sym nil, and :return-value t
(defconstant +test-ppc64-base+ #x82000100)
(defconstant +test-ord-a+ 301)
(defconstant +test-ord-b+ 456)
(defparameter *test-ppc64-r* (make-array 12 :element-type '(unsigned-byte 64) :initial-element 0))

(define-swi-hook-macro def-test-ppc64
  :abi :ppc64-elf
  :at +test-ppc64-base+
  :selector "R11"
  :selector-mask nil
  :prefix "TEST/PPC64-"
  :package :core
  :cpu-sym nil
  :arg-type u64
  :return-value t
  :reg-form (lambda (idx) `(aref *test-ppc64-r* ,(+ 3 idx)))
  :stack-form (lambda (off) `(+ 2000 ,off)))

(def-test-ppc64 +test-ord-a+ "Test::OrdA" :ret :u64 :args ((x :u64) (y :u64))
  (wrap 64 (+ x (* y 2))))

(def-test-ppc64 +test-ord-b+ "Test::OrdB" :ret :u64 :args ((x :u64))
  (wrap 64 (+ x 100)))

(define-swi-dispatch test-ppc64-dispatch
  :abi :ppc64-elf
  :at +test-ppc64-base+
  :mask nil
  :cpu-sym nil
  :num-sym ord
  :return-value t
  :otherwise (999))

(setf (aref *test-ppc64-r* 3) 11 (aref *test-ppc64-r* 4) 20)
(format t "ppc64-dispatch: a=~D b=~D unk=~D~%"
        (test-ppc64-dispatch +test-ord-a+)
        (test-ppc64-dispatch +test-ord-b+)
        (test-ppc64-dispatch 777))

;; End-to-end test of :extra-params (ISA-parametric OS dispatchers like src/os/android/svc.lisp)
(defconstant +test-ep-base+ #x00010000)
(define-swi-hook-macro def-test-ep
  :abi :aapcs64
  :at +test-ep-base+
  :selector :imm
  :selector-mask nil
  :prefix "TEST/EP-"
  :package :core
  :cpu-sym nil
  :extra-params ((a0 u64) (a1 u64))
  :arg-type u64
  :return-value t
  :reg-form (lambda (idx) (nth idx '(a0 a1)))
  :stack-form (lambda (off) (declare (ignore off)) 0))

(def-test-ep 10 "Test::EpSum" :ret :u64 :args ((x :u64) (y :u64))
  (wrap 64 (+ x (* y 3))))

(define-swi-dispatch test-ep-dispatch
  :abi :aapcs64
  :at +test-ep-base+
  :mask nil
  :cpu-sym nil
  :num-sym nr
  :num-type u64
  :extra-params ((a0 u64) (a1 u64))
  :return-value t
  :otherwise (404))

(format t "ep-dispatch: hit=~D miss=~D~%"
        (test-ep-dispatch 10 5 7)
        (test-ep-dispatch 99 5 7))
