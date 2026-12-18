;;;; sass128-flow.lisp - Unified 128-bit NVSASS control flow, PC capture, and warp barriers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Replaces duplicate sm86-flow.lisp and sm89-flow.lisp. Preserves SM86's
;;;; [SCARLETNX] sm86.decode bra/exit encodings and lane-exit/pc behavior, and
;;;; [DOCUMENTSASS] sm_89_instructions.txt full branch/jump/call/ret/membar set.
;;;;
;;;; UNVERIFIED: BMOV convergence barrier state is not modeled; RZ / B0..B15
;;;; clears succeed cleanly, other GPR/state regs raise :not-described.

(in-package :isa.nvsass)

(defmacro define-sass128-flow (isa)
  "Define control-flow, PC capture, and barrier semantics for 128-bit NVSASS model ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (is-sm89 (eq isa-sym 'sm89))
         (defenc-mac (%sass128-sym "DEF" isa-sym "ENC"))
         (def-mac (%sass128-sym "DEF" isa-sym))
         (done-slot (%sass128-sym isa-sym "-DONE"))
         (killed-slot (%sass128-sym isa-sym "-KILLED"))
         (pc-slot (%sass128-sym isa-sym "-PC"))
         (stub-slot (%sass128-sym isa-sym "-STUB-ACTIVE")))
    `(progn
       ;; ---- shared no-ops, barriers, and geometry stubs ---------------------
       (,def-mac nop (:doc "NOP: no operation") nil)
       (,def-mac depbar (:doc "DEPBAR: scoreboard dependency wait") nil)
       (,def-mac bssy (:doc "BSSY: convergence barrier set") nil)
       (,def-mac bsync (:doc "BSYNC: convergence barrier wait") nil)
       (,def-mac break (:doc "BREAK: convergence barrier break") nil)
       (,def-mac errbar (:doc "ERRBAR: error barrier") nil)
       (,def-mac warpsync-rr (:doc "WARPSYNC_RR: warp barrier") nil)
       (,def-mac warpsync-ir (:doc "WARPSYNC_IR: warp barrier") nil)
       (,def-mac warpsync-cr (:doc "WARPSYNC_CR: warp barrier") nil)
       (,def-mac warpsync-ur (:doc "WARPSYNC_UR: warp barrier") nil)

       (,def-mac bmov-r (:doc "BMOV.32 R, B: no-op into RZ, refused into other GPRs")
         (if (= rd 255) nil (raise :not-described)))
       (,def-mac bmov-bi (:doc "BMOV.32 B, imm: convergence barrier clear (< 16), refused for state regs")
         (if (< ra 16) nil (raise :not-described)))
       (,def-mac bmov-bl (:doc "BMOV.32 B, R/B: convergence barrier move (< 16), refused for state regs")
         (if (< rd 16) nil (raise :not-described)))

       (,def-mac stub-set (:doc "STUB_SET: enter geometry shader output stub region")
         (setf (,stub-slot cpu) 1)
         nil)
       (,def-mac stub-end (:doc "STUB_END: leave geometry shader output stub region")
         (setf (,stub-slot cpu) 0)
         nil)

       (,def-mac bar (:doc "BAR: CTA workgroup barrier (BAR.SYNC 0 only)")
         (if (and (= mode 0) (= bar-hi 0) (= bar-lo 0))
             nil
             (raise :not-described)))

       ,@(if is-sm89
             ;; ---- SM89-specific flow ([DOCUMENTSASS] sm_89_instructions.txt) --
             `((defmacro sm89-reg64-at (r)
                 `(progn
                    (when (and (/= ,r 255) (or (= ,r 254) (= (bit-at ,r 0) 1)))
                      (raise :illegal))
                    (if (= ,r 255)
                        0
                        (logior (reg gpr ,r) (ash (reg gpr (wrap 8 (+ ,r 1))) 32)))))

               (defmacro sm89-ureg64-at (u)
                 `(let ((u0 (wrap 6 ,u)))
                    (when (and (/= u0 63) (or (= u0 62) (= (bit-at u0 0) 1)))
                      (raise :illegal))
                    (if (= u0 63)
                        0
                        (logior (reg ugpr u0) (ash (reg ugpr (wrap 6 (+ u0 1))) 32)))))

               (defmacro sm89-cond-branch (check-cond target-form)
                 `(cond
                    ((= depth 3) (raise :illegal))
                    ,@(when check-cond `(((>= cond 2) (raise :not-described))))
                    (t (when (= (pred-at 0 pp pp-not) 1)
                         (branch-to ,target-form)))))

               (,def-mac bra (:doc "BRA (relative conditional branch)")
                 (sm89-cond-branch t (pc-rel (ash (sext 48 offset) 2))))
               (,def-mac bra-u (:doc "BRA (uniform convergence branch)")
                 (if (or (= depth 3) (< cond 2)) (raise :illegal) (raise :not-described)))
               (,def-mac bra-up (:doc "BRA.U (uniform predicate branch)")
                 (if (or (= depth 3) (/= cond 1))
                     (raise :illegal)
                     (when (and (= (pred-at 0 pp pp-not) 1) (= (pred-at 1 upq upq-not) 1))
                       (branch-to (pc-rel (ash (sext 48 offset) 2))))))

               (,def-mac brx (:doc "BRX (indirect relative branch)")
                 (if (= depth 3)
                     (raise :illegal)
                     (let ((base (sm89-reg64-at ra)))
                       (when (= (pred-at 0 pp pp-not) 1)
                         (branch-to (pc-rel (wrap 64 (+ base (ash (sext 48 offset) 2)))))))))
               (,def-mac brxu (:doc "BRXU (uniform indirect relative branch)")
                 (cond
                   ((= depth 3) (raise :illegal))
                   ((>= cond 2) (raise :not-described))
                   (t (let ((base (sm89-ureg64-at ura)))
                        (when (= (pred-at 0 pp pp-not) 1)
                          (branch-to (pc-rel (wrap 64 (+ base (ash (sext 48 offset) 2))))))))))

               (,def-mac jmp (:doc "JMP (absolute immediate branch)")
                 (sm89-cond-branch t (wrap 64 (ash target 2))))
               (,def-mac jmp-c (:doc "JMP (absolute cbuf branch)")
                 (sm89-cond-branch t (logior (cbuf cbuf-bank cbuf-offset)
                                             (ash (cbuf cbuf-bank (+ cbuf-offset 4)) 32))))
               (,def-mac jmp-u (:doc "JMP (uniform convergence immediate)")
                 (if (or (= depth 3) (< cond 2)) (raise :illegal) (raise :not-described)))
               (,def-mac jmp-cu (:doc "JMP (uniform convergence cbuf)")
                 (if (or (= depth 3) (< cond 2)) (raise :illegal) (raise :not-described)))

               (,def-mac jmx (:doc "JMX (indirect absolute branch)")
                 (if (= depth 3)
                     (raise :illegal)
                     (let ((base (sm89-reg64-at ra)))
                       (when (= (pred-at 0 pp pp-not) 1)
                         (branch-to (wrap 64 (+ base (ash (sext 48 offset) 2))))))))
               (,def-mac jmxu (:doc "JMXU (uniform indirect absolute branch)")
                 (cond
                   ((= depth 3) (raise :illegal))
                   ((>= cond 2) (raise :not-described))
                   (t (let ((base (sm89-ureg64-at ura)))
                        (when (= (pred-at 0 pp pp-not) 1)
                          (branch-to (wrap 64 (+ base (ash (sext 48 offset) 2)))))))))

               (,def-mac call-rel (:doc "CALL.REL (relative immediate)")
                 (when (= (pred-at 0 pp pp-not) 1)
                   (branch-to (pc-rel (ash (sext 48 offset) 2)))))
               (,def-mac call-rel-reg (:doc "CALL.REL (register-indirect)")
                 (let ((base (sm89-reg64-at ra)))
                   (when (= (pred-at 0 pp pp-not) 1)
                     (branch-to (pc-rel (wrap 64 (+ base (ash (sext 48 offset) 2))))))))
               (,def-mac call-rel-ur (:doc "CALL.REL (uniform register)")
                 (let ((base (sm89-ureg64-at ura)))
                   (when (= (pred-at 0 pp pp-not) 1)
                     (branch-to (pc-rel (wrap 64 (+ base (ash (sext 48 offset) 2))))))))

               (,def-mac call-abs (:doc "CALL.ABS (absolute immediate)")
                 (when (= (pred-at 0 pp pp-not) 1)
                   (branch-to (wrap 64 (ash target 2)))))
               (,def-mac call-abs-c (:doc "CALL.ABS (absolute cbuf)")
                 (when (= (pred-at 0 pp pp-not) 1)
                   (branch-to (logior (cbuf cbuf-bank cbuf-offset)
                                      (ash (cbuf cbuf-bank (+ cbuf-offset 4)) 32)))))
               (,def-mac call-abs-reg (:doc "CALL.ABS (register-indirect)")
                 (let ((base (sm89-reg64-at ra)))
                   (when (= (pred-at 0 pp pp-not) 1)
                     (branch-to (wrap 64 (+ base (ash (sext 48 offset) 2)))))))
               (,def-mac call-abs-ur (:doc "CALL.ABS (uniform register)")
                 (let ((base (sm89-ureg64-at ura)))
                   (when (= (pred-at 0 pp pp-not) 1)
                     (branch-to (wrap 64 (+ base (ash (sext 48 offset) 2)))))))

               (,def-mac ret (:doc "RET (register return target)")
                 (let* ((base (sm89-reg64-at ra))
                        (disp (wrap 64 (+ base (ash (sext 48 offset) 2)))))
                   (when (= (pred-at 0 pp pp-not) 1)
                     (branch-to (if (= abs-ret 1) disp (pc-rel disp))))))
               (,def-mac ret-ur (:doc "RET (uniform return target)")
                 (let* ((base (sm89-ureg64-at ura))
                        (disp (wrap 64 (+ base (ash (sext 48 offset) 2)))))
                   (when (= (pred-at 0 pp pp-not) 1)
                     (branch-to (if (= abs-ret 1) disp (pc-rel disp))))))

               (,def-mac lepc (:doc "LEPC: load effective current PC into Rd:Rd+1")
                 (when (and (/= rd 255) (or (= rd 254) (= (bit-at rd 0) 1)))
                   (raise :illegal))
                 (let ((cur (pc-rel -16)))
                   (set-reg gpr rd (wrap 32 cur))
                   (unless (= rd 255)
                     (set-reg gpr (wrap 8 (+ rd 1)) (bit-field cur 32 32)))))

               (,def-mac exit (:doc "EXIT: end lane execution")
                 (cond
                   ((= mode 3) (raise :illegal))
                   ((/= mode 0) (raise :not-described))
                   (t (when (= (pred-at 0 pp pp-not) 1)
                        (setf (,done-slot cpu) 1)))))

               (,def-mac kill (:doc "KILL: discard fragment and halt lane")
                 (when (= (pred-at 0 pp pp-not) 1)
                   (setf (,killed-slot cpu) 1 (,done-slot cpu) 1)))

               (,def-mac membar (:doc "MEMBAR (memory barrier)")
                 (if (or (= sco 4) (>= sco 6))
                     (raise :illegal)
                     nil)))

             ;; ---- SM86-specific flow ([SCARLETNX] sm86.decode/sm86.sail) -------
             `((,defenc-mac bra "..................................... cond-not:1 cond:3 ..... target:48 .................. pred-not:1 pred:3 100101000111")
               (,defenc-mac exit "..................................... cond-not:1 cond:3 ....................................................................... pred-not:1 pred:3 100101001101")

               (,def-mac bra (:doc "BRA: relative branch")
                 (when (= (pred-at 0 cond cond-not) 1)
                   (branch-to (pc-rel (* (sext 48 target) 4)))))

               (,def-mac exit (:doc "EXIT: the lane ends")
                 (when (= (pred-at 0 cond cond-not) 1)
                   (setf (,done-slot cpu) 1)
                   nil))

               (,def-mac kill (:doc "KILL: the fragment is discarded")
                 (setf (,killed-slot cpu) 1)
                 nil)

               ;; UNVERIFIED: PC written for R[rd..rd+1]; Sail uses 16 * InsnIndex(), SM86 stores byte PC.
               (,def-mac lepc (:doc "LEPC: load effective instruction PC into 64-bit register pair")
                 (let ((pc (,pc-slot cpu)))
                   (set-reg gpr rd (wrap 32 pc))
                   (when (< rd 254)
                     (set-reg gpr (wrap 8 (+ rd 1)) (wrap 32 (ash pc -32))))))

               (,def-mac membar (:doc "MEMBAR: device memory ordering barrier") nil))))))

(defmacro define-sass128-flow-for-model ()
  `(define-sass128-flow ,(%sass128-sym (nvsass-model))))

(define-sass128-flow-for-model)
