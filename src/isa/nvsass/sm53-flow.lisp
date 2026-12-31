;;;; flow.lisp - SM53 control flow: branches, calls, the CRS stack's pushes and pops, EXIT and KIL, for one lane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body is one lane's (state.lisp): its pc, its npc and its own copy
;;;; of the reconvergence stack. The warp's reconvergence is the warp
;;;; step's (exec.lisp).
;;;;
;;;; The stack holds tokens of a kind and a target (state.lisp, +CRS-SYNC+
;;;; ...): SSY pushes a SYNC token, PBK a BRK token, PCNT a CONT token,
;;;; PEXIT an EXIT token, CAL and JCAL the address after them and PRET its
;;;; target as a call token. SYNC, BRK, CONT and RET pop to the nearest
;;;; token of their kind, drop the tokens above it, and go to its target.
;;;; A push past +CRS-DEPTH+ or a pop with no token of its kind raises :crs.
;;;; ([SCARLETNX] sm53_flow.sail, shader_dynamic_pop in emit_flow.c: the
;;;; same stack, one for each invocation.)
;;;;
;;;; Fields ([MESAGM107] nv50_ir_emit_gm107.cpp, emitBRA ... emitSYNC, and
;;;; [ENVYGM107] gm107.c; tools/sailscaf/sm53.names): a relative target is
;;;; 24 signed bits at 20, in bytes from the next instruction; an absolute
;;;; one is 32 bits at 20, from the program region (SET_PROGRAM_REGION, the
;;;; lane's REGION); the condition code's test is 5 bits at 0; bit 5 selects
;;;; a target from a constant buffer, which is not described yet (refused,
;;;; :not-described). The test sm53_witness (XSPE_REGEN) checks these places
;;;; against both sources.
;;;;
;;;; The guard: SSY, PBK, PCNT, CAL and PRET have none. Mesa writes their
;;;; bits 16-19 as 0 (emitInsn's second argument), envytools prints no
;;;; predicate for them, and ScarletNX's translator ignores those bits
;;;; (spirv_translate.c). JCAL and PEXIT differ between the sources: Mesa
;;;; writes JCAL with no guard and ScarletNX reads PEXIT with none, but
;;;; envytools prints a predicate for both. HYPOTHESIS: they are guarded, as
;;;; envytools reads the word. *SM53-UNGUARDED* names the five; exec.lisp's
;;;; lane step reads it.
;;;;
;;;; Not described: the BRA, BRX, JMP and CAL forms with a constant buffer
;;;; target (bit 5), the condition code tests 24-29 (CSM_TA ... FCSM_MX,
;;;; [ENVYGM107] tabf0f8_0, which read state outside the lane), and what a
;;;; pending EXIT token changes at EXIT (none of the sources says; EXIT ends
;;;; the lane here, and the token is only dropped by a pop below it).

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *sm53-unguarded* '(ssy pbk pcnt cal pret sam ram)
    "the encodings whose bits 16-19 are no guard (see the header)"))

;;; the condition code's test (cc-test, 5 bits at 0; [ENVYGM107] tabf0f8_0
;;; names them, [SCARLETNX] registers.c shader_cc_test gives each one's
;;; flags): 1 where the test holds. Codes 24-29 are not lane state; the
;;; bodies refuse them before they ask (flow-test-known).
(defmacro flow-test-known (code) `(not (and (>= ,code 24) (<= ,code 29))))
(defmacro flow-test (code)
  (let ((c (gensym "C")))
    `(let ((,c ,code))
       (if (= ,c 15)
           1
           (let ((z (reg-field cc zf)) (s (reg-field cc sf)) (cy (reg-field cc cf)) (o (reg-field cc of)))
             (case ,c
               (0 0)                                       ; F
               (1 (logxor (logand s (logxor z 1)) o))      ; LT
               (2 (logand (logxor s 1) z))                 ; EQ
               (3 (logxor s (logior z o)))                 ; LE
               (4 (logxor (logior (logxor s o) z) 1))      ; GT
               (5 (logxor z 1))                            ; NE
               (6 (logxor (logxor s o) 1))                 ; GE
               (7 (logxor (logand s z) 1))                 ; NUM
               (8 (logand s z))                            ; NAN
               (9 (logxor s o))                            ; LTU
               (10 z)                                      ; EQU
               (11 (logior (logxor s o) z))                ; LEU
               (12 (logxor (logxor s 1) (logior o z)))     ; GTU
               (13 (logior s (logxor z 1)))                ; NEU
               (14 (logxor (logior (logxor s 1) z) o))     ; GEU
               (16 (logxor o 1))                           ; OFF
               (17 (logxor cy 1))                          ; LO
               (18 (logxor s 1))                           ; SFF
               (19 (logior z (logxor cy 1)))               ; LS
               (20 (logand cy (logxor z 1)))               ; HI
               (21 s)                                      ; SFT
               (22 cy)                                     ; HS
               (23 o)                                      ; OFT
               (30 (logior s z))                           ; RLE
               (31 (logxor (logior s z) 1))                ; RGT
               (t 0)))))))

;; BODY where the lane's condition code passes the test CODE; a test that
;; is not lane state is refused (an IF around the raise: a translator reads
;; it as a trap condition, symexec.lisp's SPLIT-TRAPS)
(defmacro when-flow (code &body body)
  `(if (not (flow-test-known ,code))
       (raise :not-described)
       (when (= (flow-test ,code) 1) ,@body)))

;; BODY unless the encoding takes its target from a constant buffer (bit 5)
(defmacro unless-cbuf-form (&body body)
  `(if (= cbuf-form 1) (raise :not-described) (progn ,@body)))

;;; the stack: the core's control stack (state.lisp, DEFSTACK)
(defmacro crs-push (kind target) `(push-token ,kind ,target))
;; to the nearest token of KIND: the tokens from it up dropped, its target the next pc
(defmacro crs-pop (kind) `(pop-token ,kind))

;; a relative target: 24 signed bits from the next instruction
(defmacro rel-target () `(pc-rel (sext 24 target)))
;; an absolute target: from the program region
(defmacro abs-target (offset) `(+ (sm53-region cpu) ,offset))

;;; ---- the pushes ([SCARLETNX] execute_PUSH, execute_CAL) -------------------------
(defsm53 ssy (:doc "SSY: push a SYNC token") (unless-cbuf-form (crs-push +crs-sync+ (rel-target))))
(defsm53 pbk (:doc "PBK: push a BRK token") (unless-cbuf-form (crs-push +crs-brk+ (rel-target))))
(defsm53 pcnt (:doc "PCNT: push a CONT token") (unless-cbuf-form (crs-push +crs-cont+ (rel-target))))
;; PEXIT has no constant buffer form in either source
(defsm53 pexit (:doc "PEXIT: push an EXIT token") (crs-push +crs-exit+ (rel-target)))
(defsm53 pret (:doc "PRET: push a call token of its target, where a later RET goes")
  (unless-cbuf-form (crs-push +crs-call+ (rel-target))))

;; CAL and JCAL: push the next instruction as a call token, then go to the target
(defsm53 cal (:doc "CAL: a call to a relative target")
  (let ((to (pc-rel (if (= cbuf-form 1)
                        ;; UNVERIFIED: derived from ScarletNX sm53_flow.sail (IndirectTarget cbuf-form=1)
                        (sext 32 (cbuf (ldb (byte 5 16) target) (ldb (byte 16 0) target)))
                        (sext 24 target)))))
    (crs-push +crs-call+ (link-address))
    (when (= (sm53-exc cpu) 0) (branch-to to))))
(defsm53 jcal (:doc "JCAL: a call to an absolute target")
  (let ((off (if (= cbuf-form 1)
                 ;; UNVERIFIED: derived from ScarletNX sm53_flow.sail (IndirectTarget cbuf-form=1)
                 (cbuf (ldb (byte 5 16) addr) (ldb (byte 16 0) addr))
                 addr)))
    (crs-push +crs-call+ (link-address))
    (when (= (sm53-exc cpu) 0) (branch-to (abs-target off)))))

;;; ---- the pops ([SCARLETNX] execute_POP, execute_RET) ---------------------------
(defsm53 sync (:doc "SYNC: to the nearest SYNC token") (when-flow cc-test (crs-pop +crs-sync+)))
(defsm53 brk (:doc "BRK: to the nearest BRK token") (when-flow cc-test (crs-pop +crs-brk+)))
(defsm53 cont (:doc "CONT: to the nearest CONT token") (when-flow cc-test (crs-pop +crs-cont+)))
(defsm53 ret (:doc "RET: to the nearest call token") (when-flow cc-test (crs-pop +crs-call+)))

;;; ---- the branches ([SCARLETNX] execute_BRA, execute_JMP, execute_BRX) ------------
(defsm53 bra (:doc "BRA: a relative branch") (unless-cbuf-form (when-flow cc-test (branch-to (rel-target)))))
(defsm53 jmp (:doc "JMP: an absolute branch")
  (when-flow cc-test
    (branch-to (abs-target (if (= cbuf-form 1)
                               ;; UNVERIFIED: derived from ScarletNX sm53_flow.sail (IndirectTarget cbuf-form=1)
                               (cbuf (ldb (byte 5 16) addr) (ldb (byte 16 0) addr))
                               addr)))))
;; JMX: the absolute target plus Ra
(defsm53 jmx (:doc "JMX: an absolute branch by a register")
  (when-flow cc-test
    (branch-to (abs-target
                 (wrap 32
                   (if (= cbuf-form 1)
                       ;; UNVERIFIED: derived from ScarletNX sm53_flow.sail (IndirectTarget cbuf-form=1 jmx adds Ra twice)
                       (+ (cbuf (ldb (byte 5 16) addr) (wrap 32 (+ (ldb (byte 16 0) addr) (reg gpr ra)))) (reg gpr ra))
                       (+ addr (reg gpr ra))))))))
;; BRX: Ra plus the signed offset, from the next instruction; the low 3 bits
;; dropped (an instruction is 8 bytes; HYPOTHESIS: the hardware drops them,
;; [SCARLETNX] divides by 8 toward zero)
(defsm53 brx (:doc "BRX: a relative branch by a register")
  (unless-cbuf-form
    (when-flow cc-test
      (branch-to (logandc2 (pc-rel (+ (sext 32 (reg gpr ra)) (sext 24 target))) 7)))))

;;; ---- the ends ([SCARLETNX] execute_EXIT, execute_KIL) ---------------------------
;; EXIT: to the nearest EXIT token if one is pushed, else the lane ends.
;; EXIT.FCSM_TR (cc-test 28 = #x1C), emitted after VOTE.VTG, is the hardware
;; vertex-cull exit; in single-lane translation/execution it is a no-op so the
;; vertex program continues and writes its position ([SCARLETNX] decode.c:41).
(defsm53 exit (:doc "EXIT: pop an exit token if present, else the lane ends")
  (when (/= cc-test 28)
    (when-flow cc-test
      (crs-pop +crs-exit+)
      (setf (sm53-done cpu) 1)
      nil)))

;; LLE override: EXIT without an enclosing PEXIT ends the lane instead of trapping :crs,
;; while keeping guest-flow's (:pop +crs-exit+) + (:end) summary from DEFSM53 EXIT above.
(defun sm53/exit (cpu insn)
  (declare (type sm53 cpu) (type (unsigned-byte 64) insn))
  (let ((cc-test (ldb (byte 5 0) insn)))
    (declare (type (unsigned-byte 5) cc-test))
    (with-isa (sm53)
      (when (/= cc-test 28)
        (when-flow cc-test
          (let ((at 0) (found 0))
            (declare (type u32 at) (type (unsigned-byte 1) found))
            (dotimes (i (sm53-crs-depth cpu))
              (when (= (aref (sm53-crs-kind cpu) i) +crs-exit+)
                (setf at i found 1)))
            (if (= found 1)
                (progn (setf (sm53-crs-depth cpu) at)
                       (branch-to (aref (sm53-crs-target cpu) at)))
                (setf (sm53-done cpu) 1)))
          nil)))))
;; KIL: the fragment is discarded and the lane ends. The hardware keeps it
;; as a helper lane for its quad's derivatives, which only an instruction
;; that reads other lanes sees (not described yet)
(defsm53 kil (:doc "KIL: the fragment is discarded")
  (when-flow cc-test (setf (sm53-killed cpu) 1 (sm53-done cpu) 1) nil))

;; BPT: a breakpoint, a hint with no result in the shader ([SCARLETNX] execute_HINT)
(defsm53 bpt (:doc "BPT: a breakpoint hint") nil)
;; NOP and DEPBAR have no operation in ScarletNX's Sail, so tools/sailscaf makes no encoding for them: their
;; encodings are here, the opcode bits 63-48 and the guard of the manual's pages NOP and DEPBAR ([SCARLETNX], the
;; manual at commit e6ab9ea239be). NOP has no result. DEPBAR waits until the scoreboard's earlier results are
;; written; the description has no scoreboard (each instruction writes its results when it runs), so the wait has no
;; effect on the lane. ScarletNX's translator takes both as instructions with no result ([SCARLETNX] forms.c,
;; shader_supported)
(nvsass-model-case
 ((:sm60 :sm61) (defsm53enc nop "0101000010110............................... pred-not:1 pred:3 ... cc-test:5 ........"))
 (t (defsm53enc nop "0101000010110............................... pred-not:1 pred:3 ................")))
(defsm53enc depbar "1111000011110............................... pred-not:1 pred:3 ................")
;; VOTE.VTG (0x50E0..0x50E7): vertex/tessellation/geometry lane vote; single-lane
;; translator treats it as a no-op with no register or predicate write ([SCARLETNX] forms.c).
(defsm53enc vote-vtg "0101000011100............................... pred-not:1 pred:3 ................")
;; SAM (0xE37) and RAM (0xE38): Set/Restore Active Mask around quad-derivative / texture regions.
;; Encodings from [DOCUMENTSASS] (nvdisasm 12.9 SIDL tables, gen/sidl-sm60.lisp / sidl-sm61.lisp:
;; SAM #xE370000000000000, RAM #xE380000000000000, unguarded, no operands; also listed in [EDEN]
;; maxwell.inc). Single-lane body is a no-op (SPIR-V/DXIL fragment stages keep 2x2 helper lanes
;; active automatically); sm53-warp-step in sm53-exec.lisp handles the warp active-mask stack.
(defsm53enc sam "111000110111................................ pred-not:1 pred:3 ................")
(defsm53enc ram "111000111000................................ pred-not:1 pred:3 ................")
(defsm53 nop (:doc "NOP: no operation") nil)
(defsm53 depbar (:doc "DEPBAR: wait for the scoreboard's results") nil)
(defsm53 vote-vtg (:doc "VOTE.VTG: lane vote (no result)") nil)
(defsm53 sam (:doc "SAM: push active mask and activate all warp lanes") nil)
(defsm53 ram (:doc "RAM: pop and restore active mask saved by SAM") nil)
