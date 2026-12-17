;;;; flow.lisp - SM86 control flow and synchronization: BRA, EXIT, KILL, NOP, barriers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; BRA and EXIT are not in ScarletNX's Sail (sm86_translate.c handles them
;;;; directly), so their encodings from sm86.decode and sm86_decode.c are
;;;; declared here (as NOP and DEPBAR are in src/isa/sm53/flow.lisp):
;;;;
;;;;   BRA   relative signed 48-bit offset in 4-byte units at bits 34-81
;;;;         from the next instruction (pc + 16), optional predicate operand
;;;;         at 87-89 negated by 90 (sm86_branch_target, sm86_has_cond)
;;;;   EXIT  ends the lane (DONE = 1) where its predicate operand holds
;;;;   KILL  marks the fragment discarded (KILLED = 1; sm86.sail Demote)
;;;;   NOP, DEPBAR, BSSY, BSYNC, BREAK, ERRBAR, WARPSYNC
;;;;         no effect on one lane's state (reconvergence is the warp step's)

(in-package :isa.nvsass)

;;; ---- BRA and EXIT ([SCARLETNX] sm86.decode, sm86_decode.c, sm86.h) -----------
(defsm86enc bra "..................................... cond-not:1 cond:3 ..... target:48 .................. pred-not:1 pred:3 100101000111")
(defsm86enc exit "..................................... cond-not:1 cond:3 ....................................................................... pred-not:1 pred:3 100101001101")

(defsm86 bra (:doc "BRA: relative branch")
  (when (= (pred-at 0 cond cond-not) 1)
    (branch-to (pc-rel (* (sext 48 target) 4)))))

(defsm86 exit (:doc "EXIT: the lane ends")
  (when (= (pred-at 0 cond cond-not) 1)
    (setf (sm86-done cpu) 1)
    nil))

;;; ---- KILL ([sm86.sail] execute_KILL) ------------------------------------------
(defsm86 kill (:doc "KILL: the fragment is discarded")
  (setf (sm86-killed cpu) 1)
  nil)

;;; ---- synchronization & no-ops ([sm86.sail] execute_NOP) -----------------------
(defsm86 nop (:doc "NOP: no operation") nil)
(defsm86 depbar (:doc "DEPBAR: scoreboard dependency wait") nil)
(defsm86 bssy (:doc "BSSY: convergence barrier set") nil)
(defsm86 bsync (:doc "BSYNC: convergence barrier wait") nil)
(defsm86 break (:doc "BREAK: convergence barrier break") nil)
(defsm86 errbar (:doc "ERRBAR: error barrier") nil)
(defsm86 warpsync-rr (:doc "WARPSYNC_RR: warp barrier") nil)
(defsm86 warpsync-ir (:doc "WARPSYNC_IR: warp barrier") nil)
(defsm86 warpsync-cr (:doc "WARPSYNC_CR: warp barrier") nil)
(defsm86 warpsync-ur (:doc "WARPSYNC_UR: warp barrier") nil)

;;; ---- LEPC, STUB_SET, STUB_END, BMOV ([sm86.sail] execute_LEPC/STUB/BMOV) -----

;; UNVERIFIED: PC written for R[rd..rd+1]; Sail uses 16 * InsnIndex(), SM86 stores byte PC.
(defsm86 lepc (:doc "LEPC: load effective instruction PC into 64-bit register pair")
  (let ((pc (sm86-pc cpu)))
    (set-reg gpr rd (wrap 32 pc))
    (when (< rd 254) (set-reg gpr (wrap 8 (+ rd 1)) (wrap 32 (ash pc -32))))))

;; Geometry shader stub region markers (enter/leave output stub bracket).
(defsm86 stub-set (:doc "STUB_SET: enter geometry shader output stub region")
  (setf (sm86-stub-active cpu) 1)
  nil)
(defsm86 stub-end (:doc "STUB_END: leave geometry shader output stub region")
  (setf (sm86-stub-active cpu) 0)
  nil)

;; UNVERIFIED: BMOV convergence barrier state is not modeled; RZ / B0..B15 clears succeed cleanly.
(defsm86 bmov-r (:doc "BMOV.32 R, B: no-op into RZ, refused into other GPRs")
  (if (= rd 255) nil (raise :not-described)))

(defsm86 bmov-bi (:doc "BMOV.32 B, imm: convergence barrier clear (< 16), refused for state regs")
  (if (< ra 16) nil (raise :not-described)))

(defsm86 bmov-bl (:doc "BMOV.32 B, R/B: convergence barrier move (< 16), refused for state regs")
  (if (< rd 16) nil (raise :not-described)))
