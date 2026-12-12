;;;; exec.lisp - the 680x0 guest role: per model the executor, decoder, step and run; the illegal and not-described encodings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Per model M (DEFINE-M68K-CPU): M-EXECUTE (cpu insn) runs the instruction
;;;; of INSN (the opcode word in bits 31-16, the next word in 15-0), M-DECODE
;;;; (insn) its index, M-STEP (cpu) one step, M-RUN (cpu n) up to N steps.
;;;;
;;;; A step: an interrupt above the IPL (exc.lisp) is taken, else, unless
;;;; STOP waits, one instruction runs: the opcode word fetched at pc (an odd
;;;; pc is an address error), npc set past it (step-begin 2), the
;;;; semantics run. Then a pending exception is delivered (exc.lisp), else
;;;; pc <- npc and a trace (T1) is taken.
;;;;
;;;; The decoder sees the second word too. It is read without a fault (a
;;;; one-word instruction may end a page): a failed read gives 0, and the
;;;; two-word instructions read it again as part of their execution
;;;; (defm68k.lisp), with the fault.
;;;;
;;;; An encoding of the model's table (gen/opcodes.lisp) that has no
;;;; semantics yet is refused (+refused-fpu+ for the FPU's, +refused-mmu+
;;;; for the MMU's, +refused-undescribed+ else): the step stops with
;;;; stop 3, and m68k-refused names it. An encoding outside the table:
;;;; the A-line (vector 10), the F-line (vector 11; on a 68040 or 68060
;;;; without an FPU, coprocessor ID 1 is the FP disabled exception, format
;;;; 4), else an illegal instruction (vector 4) [M68000PM] 4, 6.
;;;;
;;;; The registers are put back when an instruction faults, on the models
;;;; that continue a faulted instruction (level 1 and 2; exc.lisp).
;;;;
;;;; stop: 0 running, 1 STOP waits for an interrupt, 2 halted (a double
;;;; bus fault), 3 refused (not described yet: m68k-refused).

(in-package :isa.m68k)

(defconstant +refused-undescribed+ 10)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun m68k-refusal-of (name)
    "the refusal of an encoding without semantics: by its unit"
    (let ((s (string-downcase (symbol-name name))))
      (cond ((char= (char s 0) #\f) '+refused-fpu+)
            ((and (char= (char s 0) #\p) (not (member (subseq s 0 (position #\. s)) '("pea" "pack") :test #'string=)))
             '+refused-mmu+)
            (t '+refused-undescribed+)))))

(defmacro define-m68k-cpu (m)
  (let* ((isa (m68k-model-isa m))
         (missing (let ((have (mapcar #'insn-name (isa-insn-list isa)))) (remove-if (lambda (e) (member (first e) have)) (m68k-encodings m))))
         (execute (m68k-sym m 'execute)) (decode (m68k-sym m 'decode))
         (illegal (m68k-sym m 'illegal)) (run (m68k-sym m 'run)))
    `(progn
       ;; the table's encodings without semantics: refused (header)
       ,@(mapcar (lambda (e)
                   `(definsn ,isa ,(first e) ,(second e) (:doc "not described yet: refused")
                      (block m68k-sem (refuse ,(m68k-refusal-of (first e))) 0)))
                 missing)
       (defun ,illegal (cpu insn)
         (declare (type m68k cpu) (type (unsigned-byte 32) insn))
         (with-isa (,isa)
           (block m68k-sem
             (case (bit-field insn 28 4)
               (#xA (raise :line-a))
               (#xF ,(if (and (member (model-prop m :frames) '(:m68040 :m68060))
                              (null (model-prop m :fpu)))
                         `(if (= (bit-field insn 25 3) 1) (raise :fp-disabled) (raise :line-f))
                         `(raise :line-f)))
               (t (raise :illegal)))
             0)))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defm68kfn-1 ,m execute-one ()
         (let ((pc (m68k-pc cpu)))
           (if (= (bit-at pc 0) 1)
               (raise :address-error :address pc :access :fetch)
               (let* ((w0 (rd-fc 16 pc (prog-fc)))
                      (w1 (mcall peek16 (wrap 32 (+ pc 2)) (prog-fc))))
                 (setf (m68k-ir cpu) w0)
                 (step-begin 2)
                 (,execute cpu (logior (ash w0 16) w1))
                 0))))
       (defm68kfn-1 ,m step ()
         (cond
           ((>= (m68k-stop cpu) 2) 0)
           (t
            (let ((lvl (m68k-irq cpu)) (last (m68k-irqlast cpu)))
              (setf (m68k-irqlast cpu) lvl)
              (cond
                ((and (> lvl 0) (or (> lvl (reg-field sr ipl)) (and (= lvl 7) (/= last 7))))
                 (mcall interrupt lvl)
                 (stacking-check 0))
                ((= (m68k-stop cpu) 1) 0)
                ((and (model-has :t0) (= (reg-field sr t0) 1) (= (reg-field sr t1) 0))
                 (refuse +refused-t0+))
                (t
                 (let ((traced (reg-field sr t1)))
                   ,@(when (> (model-prop m :level) 0)
                       '((dotimes (i 8)
                           (setf (aref (m68k-sd cpu) i) (reg d i) (aref (m68k-sa cpu) i) (reg a i)))
                         (setf (m68k-ssr cpu) (reg sr))))
                   (mcall execute-one)
                   (let ((code (m68k-exc cpu)))
                     (cond
                       ((= code 0)
                        (step-end)
                        (when (= traced 1)
                          (mcall exception +exc-trace+)
                          (stacking-check +exc-trace+)))
                       ((= code +exc-refused+)
                        (setf (m68k-stop cpu) 3))
                       (t
                        (setf (m68k-exc cpu) 0)
                        ,@(when (> (model-prop m :level) 0)
                            '((unless (post-insn-p code)
                                (dotimes (i 8)
                                  (set-reg d i (aref (m68k-sd cpu) i))
                                  (set-reg a i (aref (m68k-sa cpu) i)))
                                (set-reg sr (m68k-ssr cpu)))))
                        (mcall exception code)
                        (stacking-check code)
                        (when (and (= traced 1) (post-insn-p code) (< (m68k-stop cpu) 2))
                          ;; the trap's handler address is stacked by the trace
                          (mcall exception +exc-trace+)
                          (stacking-check +exc-trace+))))))))))
           0)
         0)
       (defun ,run (cpu n)
         "up to N steps; -> the steps made (fewer when halted or refused)"
         (declare (type m68k cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (< (m68k-stop cpu) 2))
                 do (,(m68k-sym m 'step) cpu) (setq k (+ k 1)))
           k)))))

;; after an exception's stacking: a fault there halts (a bus or address
;; error, or reset, being processed) or is refused (exc.lisp)
(defmacro stacking-check (code)
  `(when (/= (m68k-exc cpu) 0)
     (let ((c (logand ,code #xFF)))
       (setf (m68k-exc cpu) 0)
       (if (or (= c 0) (= c 2) (= c 3))
           (setf (m68k-stop cpu) 2)
           (progn (setf (m68k-refused cpu) +refused-nested+ (m68k-stop cpu) 3))))))

;; DEFM68KFN for model M alone
(defmacro defm68kfn-1 (m name args &body body)
  `(defun ,(m68k-sym m name) (cpu ,@args)
     (declare (type m68k cpu))
     (with-isa (,(m68k-model-isa m))
       (block m68k-sem ,@body 0))))

;; a 16-bit read that does not fault: 0 when it would (header); with a
;; machine's bus (the m68k-bus switch) its peek, no bus cycle (bus.lisp)
(defmacro peek-body (a fc &environment env)
  (if (null (env-model-prop env :mmu))
      (progn fc (if (build-has :m68k-bus)
                    `(m68k-bus-peek16 (wrap ,(env-model-prop env :addr-bits) ,a))
                    `(bus-rd 16 ,a)))
      `(let ((v (mcall read16 ,a ,fc)))
         (if (= (m68k-exc cpu) 0)
             v
             (progn (setf (m68k-exc cpu) 0 (m68k-refused cpu) 0) 0)))))

(defm68kfn (peek16 (unsigned-byte 16)) ((a (unsigned-byte 32)) (fc (unsigned-byte 3)))
  (peek-body a fc))

(defmacro define-m68k-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-m68k-cpu ,m)) (m68k-models))))
(define-m68k-cpus)

;; start CPU at PC in supervisor mode, interrupts masked (SR #x2700), A7
;; the supervisor stack SP, nothing pending (a test's reset; the
;; processor's own reads its SP and PC from vectors 0 and 1: M-RESET)
(defun m68k-reset (cpu pc sp)
  (declare (type m68k cpu) (type (unsigned-byte 32) pc sp))
  (setf (m68k-pc cpu) pc (m68k-npc cpu) pc (m68k-sr cpu) #x2700 (m68k-exc cpu) 0
        (m68k-stop cpu) 0 (m68k-refused cpu) 0 (m68k-irq cpu) 0 (m68k-irqlast cpu) 0
        (m68k-vbr cpu) 0 (m68k-isp cpu) sp (m68k-msp cpu) sp
        (m68k-tc cpu) 0 (m68k-tt0 cpu) 0 (m68k-tt1 cpu) 0 (m68k-mmusr cpu) 0
        (m68k-pcsr cpu) 0 (m68k-cal cpu) 0 (m68k-val cpu) 0 (m68k-scc cpu) 0
        (m68k-ac cpu) 0 (m68k-pstate cpu) 0)
  (setf (aref (m68k-a cpu) 7) sp)
  cpu)

;; the processor's reset [M68000PM] 6.2.? "Reset": SR #x2700 (T cleared, S
;; set, IPL 7, M cleared), VBR 0, the SSP from vector 0 and the PC from
;; vector 1 (supervisor program space); the FPU null, FPCR FPSR FPIAR 0,
;; FP0-FP7 NaNs (fpu.lisp: the same as FRESTORE of a null frame)
(defm68kfn reset ()
  (setf (m68k-exc cpu) 0 (m68k-stop cpu) 0 (m68k-refused cpu) 0
        (m68k-tc cpu) 0 (m68k-tt0 cpu) 0 (m68k-tt1 cpu) 0 (m68k-mmusr cpu) 0
        (m68k-pcsr cpu) 0 (m68k-cal cpu) 0 (m68k-val cpu) 0 (m68k-scc cpu) 0
        (m68k-ac cpu) 0 (m68k-pstate cpu) 0)
  (fp-reset)
  (set-reg sr #x2700)
  (set-reg vbr 0)
  (let ((sp (rd-fc 32 0 6)) (pc (rd-fc 32 4 6)))
    (set-reg a 7 sp)
    (setf (m68k-pc cpu) pc (m68k-npc cpu) pc))
  0)

(defun m68k-report-stop (cpu opcode)
  "log why CPU stopped (stop 2: double bus fault, stop 3: refused step with OPCODE)"
  (declare (type m68k cpu) (type (unsigned-byte 16) opcode))
  (if (= (m68k-stop cpu) 3)
      (progn
        (host-write-string "run: the 68000 stopped at ")
        (host-write-hex (m68k-pc cpu) 6)
        (host-write-string ": a step the description refuses (opcode ")
        (host-write-hex opcode 4)
        (host-write-string ", refusal ")
        (host-write-udec (m68k-refused cpu))
        (host-write-string ")")
        (host-newline))
      (progn
        (host-write-string "run: the 68000 halted at ")
        (host-write-hex (m68k-pc cpu) 6)
        (host-write-string ": a double bus fault")
        (host-newline)))
  nil)

(defmacro m68k-step-or-fault (cpu step-form peek16-fn stop-var)
  "execute STEP-FORM on CPU; if the 68000 halted or refused (stop >= 2), log why,
   set STOP-VAR to 2, and (return) from the enclosing loop."
  `(progn
     ,step-form
     (when (>= (m68k-stop ,cpu) 2)
       (m68k-report-stop ,cpu (if (= (m68k-stop ,cpu) 3)
                                  (,peek16-fn (logand (m68k-pc ,cpu) #xFFFFFF))
                                  0))
       (setq ,stop-var 2)
       (return))))
