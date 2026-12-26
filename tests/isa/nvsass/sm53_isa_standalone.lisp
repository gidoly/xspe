;; Standalone SM53 shader ISA smoke test: loads ONLY XSPE_CORE, XSPE_LIB, and XSPE_NVSASS_SM53
;; (no nvmme and no XSPE_SM53_ENGINE_<MODEL>). Verifies integer/FP execution, assembly/decode,
;; and default decoupled surface stubs (shade-surf-load, shade-surf-store).
(in-package :isa.nvsass)

(defvar *cpu* (make-sm53))
(defun check (what got want)
  (format t "~A ~A: ~S~@[ (want ~S)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))

;; Integer ALU (IADD_R: r3 = r1 + r2)
(setf (aref (sm53-r *cpu*) 1) 40
      (aref (sm53-r *cpu*) 2) 2
      (sm53-exc *cpu*) 0)
(sm53-execute *cpu* (isa-encode 'sm53 'iadd-r :rd 3 :ra 1 :rb 2 :pred 7 :pred-not 0))
(check "iadd-r" (list (aref (sm53-r *cpu*) 3) (sm53-exc *cpu*)) '(42 0))

;; Floating-point ALU (FADD_R: 1.5 + 2.5 = 4.0)
(setf (aref (sm53-r *cpu*) 4) #x3FC00000
      (aref (sm53-r *cpu*) 5) #x40200000
      (sm53-exc *cpu*) 0)
(sm53-execute *cpu* (isa-encode 'sm53 'fadd-r :rd 6 :ra 4 :rb 5 :pred 7 :pred-not 0))
(check "fadd-r" (list (aref (sm53-r *cpu*) 6) (sm53-exc *cpu*)) '(#x40800000 0))

;; Assembler + decoder roundtrip
(let ((w (sm53-assemble 'exit)))
  (check "assemble/decode exit" (list w (>= (sm53-decode w) 0)) '(#xE30000000007000F t)))

;; Decoupled surface hooks + bound SULD with default stubs
(setf (aref (sm53-r *cpu*) 10) 4
      (aref (sm53-th *cpu*) 7) 123
      (aref (sm53-r *cpu*) 8) #xDEADBEEF
      (sm53-exc *cpu*) 0)
(sm53-execute *cpu* (isa-encode 'sm53 'suld :rd 8 :ra 10 :offset 7 :bound 1 :dim 3 :mask 1 :pred 7 :pred-not 0))
(check "decoupled surf stubs"
       (list (shade-surf-load 0 1 3 0 2 3 0) (shade-surf-store 1 3 1 2 3 0 1 2 3 4)
             (aref (sm53-r *cpu*) 8) (sm53-exc *cpu*))
       '(0 nil 0 0))

;; VOTE.VTG (0x50E2432111170000): decodes and executes as a no-op with no register write
(setf (aref (sm53-r *cpu*) 0) #x12345678
      (sm53-exc *cpu*) 0)
(let ((w #x50E2432111170000))
  (sm53-execute *cpu* w)
  (check "vote-vtg" (list (>= (sm53-decode w) 0) (not (null (member 'vote-vtg *sm53-xl-names*)))
                          (aref (sm53-r *cpu*) 0) (sm53-exc *cpu*))
         '(t t #x12345678 0)))

;; EXIT.FCSM_TR (0xE30000000007001C, cc-test 28): hardware cull exit after VOTE.VTG is a no-op
(setf (sm53-done *cpu*) 0
      (sm53-exc *cpu*) 0)
(let ((w #xE30000000007001C))
  (sm53-execute *cpu* w)
  (check "exit-fcsm-tr" (list (>= (sm53-decode w) 0) (sm53-done *cpu*) (sm53-exc *cpu*))
         '(t 0 0)))

;; #4481: red and atom are not advertised in *sm53-xl-names* while translators refuse them
(check "sm53-xl-no-red-atom"
       (list (null (member 'red *sm53-xl-names*)) (null (member 'atom *sm53-xl-names*)))
       '(t t))
