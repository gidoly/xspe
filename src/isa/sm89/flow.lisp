;;;; flow.lisp - SM89 (Ada Lovelace) control flow, PC capture and warp barriers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Encodings verified against [DOCUMENTSASS] sm_89_instructions.txt.
;;;; Per-lane branches (BRA, BRA.U, BRX, BRXU, JMP, JMP.C, JMX, JMXU),
;;;; calls/returns (CALL, RET), EXIT, KILL, LEPC, and barrier/NOP metadata
;;;; instructions live here. Warp-wide collective instructions (SHFL, VOTE,
;;;; UVOTE, MATCH, REDUX, BMOV) and convergence-query branches (.DIV/.CONV)
;;;; raise :not-described cleanly.

(in-package :isa.sm89)

(defmacro sm89-reg64-at (r)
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

;;; ---- relative and absolute branches ----------------------------------------

(defsm89 bra (:doc "BRA (relative conditional branch)")
  (cond
    ((= depth 3) (raise :illegal))
    ((>= cond 2) (raise :not-described)) ; .DIV / .CONV
    (t (when (= (pred-at 0 pp pp-not) 1)
         (branch-to (pc-rel (ash (sext 48 offset) 2)))))))

(defsm89 bra-u (:doc "BRA (uniform convergence branch)")
  (if (or (= depth 3) (< cond 2))
      (raise :illegal)
      (raise :not-described)))

(defsm89 bra-up (:doc "BRA.U (uniform predicate branch)")
  (cond
    ((or (= depth 3) (/= cond 1)) (raise :illegal))
    (t (when (and (= (pred-at 0 pp pp-not) 1) (= (pred-at 1 upq upq-not) 1))
         (branch-to (pc-rel (ash (sext 48 offset) 2)))))))

(defsm89 brx (:doc "BRX (indirect relative branch)")
  (if (= depth 3)
      (raise :illegal)
      (let ((base (sm89-reg64-at ra)))
        (when (= (pred-at 0 pp pp-not) 1)
          (branch-to (pc-rel (wrap 64 (+ base (ash (sext 48 offset) 2)))))))))

(defsm89 brxu (:doc "BRXU (uniform indirect relative branch)")
  (cond
    ((= depth 3) (raise :illegal))
    ((>= cond 2) (raise :not-described))
    (t (let ((base (sm89-ureg64-at ura)))
         (when (= (pred-at 0 pp pp-not) 1)
           (branch-to (pc-rel (wrap 64 (+ base (ash (sext 48 offset) 2))))))))))

(defsm89 jmp (:doc "JMP (absolute immediate branch)")
  (cond
    ((= depth 3) (raise :illegal))
    ((>= cond 2) (raise :not-described))
    (t (when (= (pred-at 0 pp pp-not) 1)
         (branch-to (wrap 64 (ash target 2)))))))

(defsm89 jmp-c (:doc "JMP (absolute cbuf branch)")
  (cond
    ((= depth 3) (raise :illegal))
    ((>= cond 2) (raise :not-described))
    (t (when (= (pred-at 0 pp pp-not) 1)
         (let ((lo (cbuf cbuf-bank cbuf-offset))
               (hi (cbuf cbuf-bank (+ cbuf-offset 4))))
           (branch-to (logior lo (ash hi 32))))))))

(defsm89 jmp-u (:doc "JMP (uniform convergence immediate)")
  (if (or (= depth 3) (< cond 2)) (raise :illegal) (raise :not-described)))

(defsm89 jmp-cu (:doc "JMP (uniform convergence cbuf)")
  (if (or (= depth 3) (< cond 2)) (raise :illegal) (raise :not-described)))

(defsm89 jmx (:doc "JMX (indirect absolute branch)")
  (if (= depth 3)
      (raise :illegal)
      (let ((base (sm89-reg64-at ra)))
        (when (= (pred-at 0 pp pp-not) 1)
          (branch-to (wrap 64 (+ base (ash (sext 48 offset) 2))))))))

(defsm89 jmxu (:doc "JMXU (uniform indirect absolute branch)")
  (cond
    ((= depth 3) (raise :illegal))
    ((>= cond 2) (raise :not-described))
    (t (let ((base (sm89-ureg64-at ura)))
         (when (= (pred-at 0 pp pp-not) 1)
           (branch-to (wrap 64 (+ base (ash (sext 48 offset) 2)))))))))

;;; ---- calls, returns, exit and PC capture ----------------------------------

(defsm89 call-rel (:doc "CALL.REL (relative immediate)")
  (when (= (pred-at 0 pp pp-not) 1)
    (branch-to (pc-rel (ash (sext 48 offset) 2)))))

(defsm89 call-rel-reg (:doc "CALL.REL (register-indirect)")
  (let ((base (sm89-reg64-at ra)))
    (when (= (pred-at 0 pp pp-not) 1)
      (branch-to (pc-rel (wrap 64 (+ base (ash (sext 48 offset) 2))))))))

(defsm89 call-rel-ur (:doc "CALL.REL (uniform register)")
  (let ((base (sm89-ureg64-at ura)))
    (when (= (pred-at 0 pp pp-not) 1)
      (branch-to (pc-rel (wrap 64 (+ base (ash (sext 48 offset) 2))))))))

(defsm89 call-abs (:doc "CALL.ABS (absolute immediate)")
  (when (= (pred-at 0 pp pp-not) 1)
    (branch-to (wrap 64 (ash target 2)))))

(defsm89 call-abs-c (:doc "CALL.ABS (absolute cbuf)")
  (when (= (pred-at 0 pp pp-not) 1)
    (let ((lo (cbuf cbuf-bank cbuf-offset))
          (hi (cbuf cbuf-bank (+ cbuf-offset 4))))
      (branch-to (logior lo (ash hi 32))))))

(defsm89 call-abs-reg (:doc "CALL.ABS (register-indirect)")
  (let ((base (sm89-reg64-at ra)))
    (when (= (pred-at 0 pp pp-not) 1)
      (branch-to (wrap 64 (+ base (ash (sext 48 offset) 2)))))))

(defsm89 call-abs-ur (:doc "CALL.ABS (uniform register)")
  (let ((base (sm89-ureg64-at ura)))
    (when (= (pred-at 0 pp pp-not) 1)
      (branch-to (wrap 64 (+ base (ash (sext 48 offset) 2)))))))

(defsm89 ret (:doc "RET (register return target)")
  (let* ((base (sm89-reg64-at ra))
         (disp (wrap 64 (+ base (ash (sext 48 offset) 2)))))
    (when (= (pred-at 0 pp pp-not) 1)
      (branch-to (if (= abs-ret 1) disp (pc-rel disp))))))

(defsm89 ret-ur (:doc "RET (uniform return target)")
  (let* ((base (sm89-ureg64-at ura))
         (disp (wrap 64 (+ base (ash (sext 48 offset) 2)))))
    (when (= (pred-at 0 pp pp-not) 1)
      (branch-to (if (= abs-ret 1) disp (pc-rel disp))))))

(defsm89 lepc (:doc "LEPC: load effective current PC into Rd:Rd+1")
  (when (and (/= rd 255) (or (= rd 254) (= (bit-at rd 0) 1)))
    (raise :illegal))
  (let ((cur (pc-rel -16)))
    (set-reg gpr rd (wrap 32 cur))
    (unless (= rd 255)
      (set-reg gpr (wrap 8 (+ rd 1)) (bit-field cur 32 32)))))

(defsm89 exit (:doc "EXIT: end lane execution")
  (cond
    ((= mode 3) (raise :illegal))
    ((/= mode 0) (raise :not-described))
    (t (when (= (pred-at 0 pp pp-not) 1)
         (setf (sm89-done cpu) 1)))))

(defsm89 kill (:doc "KILL: discard fragment and halt lane")
  (when (= (pred-at 0 pp pp-not) 1)
    (setf (sm89-killed cpu) 1 (sm89-done cpu) 1)))

;;; ---- barriers, scheduling hints and refused warp collectives --------------

(defsm89 nop (:doc "NOP") nil)
(defsm89 depbar (:doc "DEPBAR (scoreboard wait)") nil)
(defsm89 errbar (:doc "ERRBAR (error barrier)") nil)
(defsm89 bssy (:doc "BSSY (convergence barrier set)") nil)
(defsm89 bsync (:doc "BSYNC (convergence barrier sync)") nil)
(defsm89 break (:doc "BREAK (convergence barrier break)") nil)
(defsm89 warpsync-rr (:doc "WARPSYNC (register)") nil)
(defsm89 warpsync-ir (:doc "WARPSYNC (immediate)") nil)
(defsm89 warpsync-cr (:doc "WARPSYNC (cbuf)") nil)
(defsm89 warpsync-ur (:doc "WARPSYNC (uniform)") nil)

(defsm89 membar (:doc "MEMBAR (memory barrier)")
  (if (or (= sco 4) (>= sco 6))
      (raise :illegal)
      nil))

(defsm89 shfl-ii (:doc "SHFL (warp shuffle immediate-immediate)") (raise :not-described))
(defsm89 shfl-ri (:doc "SHFL (warp shuffle register-immediate)") (raise :not-described))
(defsm89 shfl-ir (:doc "SHFL (warp shuffle immediate-register)") (raise :not-described))
(defsm89 shfl-rr (:doc "SHFL (warp shuffle register-register)") (raise :not-described))
(defsm89 vote (:doc "VOTE (warp predicate vote)") (raise :not-described))
(defsm89 uvote (:doc "UVOTE (uniform warp vote)") (raise :not-described))
(defsm89 match (:doc "MATCH (warp register match)") (raise :not-described))
(defsm89 redux (:doc "REDUX (warp reduction to uniform register)") (raise :not-described))
(defsm89 bmov-r (:doc "BMOV (convergence state read)") (raise :not-described))
(defsm89 bmov-bi (:doc "BMOV (convergence state write)") (raise :not-described))
(defsm89 bmov-bl (:doc "BMOV (convergence barrier clear)") (raise :not-described))
(defsm89 stub-set (:doc "BMOV.64 (atexit PC set)") (raise :not-described))
(defsm89 stub-end (:doc "BMOV.64 (atexit PC write)") (raise :not-described))
(defsm89 bar (:doc "BAR (CTA barrier)") (raise :not-described))
