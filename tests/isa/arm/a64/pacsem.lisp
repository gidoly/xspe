;; A64 pointer authentication with the keys an HLE system gives
;; (src/isa/a64/pauth.lisp), in the a78c model, with tests/isa/a64/pckeys.lisp's
;; build model. Each word is llvm-mc's (LLVM 23.1.5, --triple=aarch64
;; -mattr=+pauth -show-encoding) for the assembly in its label.
;;
;; ComputePAC is checked against [QARMA]'s test vector for QARMA-64 with 5
;; rounds and the S-box sigma2 (the ComputePACQARMA of [SAILARM] with
;; isqarma3 false): P fb623599da6e8127, T 477d469dec0b8762, w0
;; 84be85ce9804e94b, k0 ec2802d4e0a488e9, C c003b93999b33765. Arm's key0 is
;; the whitening key w0 (the Hi register), key1 the core key k0 (the Lo
;; register). The other cases are round trips: a pointer signed and then
;; authenticated with the same key and modifier is the pointer again; with
;; another modifier or key it is not canonical (FEAT_PAuth2, no FPAC).
(in-package :isa.a64)

(defvar *fails* 0)
(defvar *cpu* (make-a64))

(defun want (what got expected)
  (format t "~36A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))
(defun want-not (what got other)
  (format t "~36A ~16,'0X~:[~;  WRONG, the same as ~16,'0X~]~%" what got (= got other) other)
  (when (= got other) (incf *fails*)))

(defun x (n) (aref (a64-x *cpu*) n))
(defun setx (n v) (setf (aref (a64-x *cpu*) n) v))

;; WORD must decode as NAME; run it
(defun run-word (word name)
  (unless (= (a64-decode word) (insn-index (find name (isa-insns (find-isa 'a64)) :key #'insn-name)))
    (format t "~8,'0X does not decode as ~A~%" word name)
    (incf *fails*))
  (setf (a64-exc *cpu*) 0)
  (a64-execute *cpu* word))

(defconstant +p+ #x10000000)
(defun step-at (pc word)
  (with-isa (a64) (set-mem 32 pc word))
  (setf (a64-pc *cpu*) pc (a64-exc *cpu*) 0)
  (a64-step *cpu*)
  (a64-pc *cpu*))

;; canonical in Horizon's 39-bit space: bits 63 .. 39 all equal
(defun canonical (v)
  (let ((top (ash v -39))) (if (or (= top 0) (= top (- (ash 1 25) 1))) 1 0)))

;;; ---- ComputePAC: [QARMA]'s vector -------------------------------------------------------
(want "ComputePAC, QARMA5 (the paper's C)"
      (compute-pac #xFB623599DA6E8127 #x477D469DEC0B8762 #x84BE85CE9804E94B #xEC2802D4E0A488E9)
      #xC003B93999B33765)

;;; ---- PACIA, AUTIA: a round trip with the modifier SP ------------------------------------
(setx 31 #x7FFFF000) (setx 1 #x0000007F12345678)
(run-word #xDAC103E1 'pacia)
(defvar *signed* (x 1))
(want-not "pacia x1, sp: signed" *signed* #x0000007F12345678)
(want "  the address kept" (logand *signed* (- (ash 1 39) 1)) #x7F12345678)
(want "  bit 55 is bit 63 (0)" (ldb (byte 1 55) *signed*) 0)
(run-word #xDAC113E1 'autia) (want "autia x1, sp: the pointer" (x 1) #x0000007F12345678)
;; another modifier: not canonical
(setx 1 *signed*) (setx 2 #x7FFFF010)
(run-word #xDAC11041 'autia) (want "autia x1, x2 (another modifier)" (canonical (x 1)) 0)
;; another key (IB): not canonical
(setx 1 *signed*)
(run-word #xDAC117E1 'autib) (want "autib x1, sp (another key)" (canonical (x 1)) 0)
;; XPACI strips the code
(setx 1 *signed*)
(run-word #xDAC143E1 'xpac) (want "xpaci x1" (x 1) #x0000007F12345678)

;;; ---- a pointer of the upper half (bit 63 1) ------------------------------------------
(setx 1 #xFFFFFF8000401000)
(run-word #xDAC103E1 'pacia)
(want "pacia x1, sp (upper): bit 55" (ldb (byte 1 55) (x 1)) 1)
(run-word #xDAC113E1 'autia) (want "autia x1, sp (upper)" (x 1) #xFFFFFF8000401000)

;;; ---- PACIB, PACDA: their own keys; PACDB: EnDB clear -----------------------------------
(setx 14 #x0000001000002000) (setx 15 77)
(run-word #xDAC105EE 'pacib)
(want-not "pacib x14, x15: signed" (x 14) #x0000001000002000)
(run-word #xDAC115EE 'autib) (want "autib x14, x15" (x 14) #x0000001000002000)
(setx 3 #x0000005000006000) (setx 4 #x1234)
(run-word #xDAC10883 'pacda)
(want-not "pacda x3, x4: signed" (x 3) #x0000005000006000)
(run-word #xDAC11883 'autda) (want "autda x3, x4" (x 3) #x0000005000006000)
(setx 5 #x0000005000006000) (setx 6 9)
(run-word #xDAC10CC5 'pacdb) (want "pacdb x5, x6: EnDB 0, kept" (x 5) #x0000005000006000)
(setx 5 #x00AB005000006000)
(run-word #xDAC11CC5 'autdb) (want "autdb x5, x6: EnDB 0, kept" (x 5) #x00AB005000006000)

;;; ---- the hints: PACIASP, AUTIASP, PACIBSP, AUTIBSP, PACIA1716, AUTIA1716 --------------
(setx 30 #x0000000000401000) (setx 31 #x7FFFE000)
(want "paciasp" (step-at +p+ #xD503233F) (+ +p+ 4))
(defvar *lr* (x 30))
(want-not "  x30 signed" *lr* #x401000)
(want "autiasp" (step-at +p+ #xD50323BF) (+ +p+ 4))
(want "  x30" (x 30) #x401000)
(want "pacibsp" (step-at +p+ #xD503237F) (+ +p+ 4))
(want-not "  x30 signed (B)" (x 30) *lr*)
(want "autibsp" (step-at +p+ #xD50323FF) (+ +p+ 4))
(want "  x30" (x 30) #x401000)
(setx 17 #x0000000000402000) (setx 16 #x55)
(want "pacia1716" (step-at +p+ #xD503211F) (+ +p+ 4))
(want-not "  x17 signed" (x 17) #x402000)
(want "autia1716" (step-at +p+ #xD503219F) (+ +p+ 4))
(want "  x17" (x 17) #x402000)
;; PACIAZ signs X30 with the modifier 0: as PACIA x30, xzr would
(setx 30 #x403000)
(want "paciaz" (step-at +p+ #xD503231F) (+ +p+ 4))
(defvar *z* (x 30))
(setx 30 #x403000)
(run-word #xDAC123FE 'pacia) (want "  the same as paciza x30" (x 30) *z*)
(want "autiaz" (step-at +p+ #xD503239F) (+ +p+ 4))
(want "  x30" (x 30) #x403000)

;;; ---- RETAA, BRAA, LDRAA on signed pointers -------------------------------------------
(setx 30 #x404000) (setx 31 #x7FFFD000)
(step-at +p+ #xD503233F)
(want "retaa after paciasp" (step-at +p+ #xD65F0BFF) #x404000)
(setx 7 #x405000) (setx 8 #x66)
(run-word #xDAC10107 'pacia)
(want "braa x7, x8 (x7 signed with x8)" (step-at +p+ #xD71F08E8) #x405000)
(with-isa (a64) (set-mem 64 #x9008 #x1122334455667788))
(setx 10 #x9000)
(run-word #xDAC12BEA 'pacda) (want-not "pacdza x10: signed" (x 10) #x9000)
(run-word #xF8201549 'ldra) (want "ldraa x9, [x10, #8]" (x 9) #x1122334455667788)

;;; ---- PACGA: APGAKey, ComputePAC's top half -------------------------------------------
(setx 12 #xFB623599DA6E8127) (setx 13 #x477D469DEC0B8762)
(run-word #x9ACD318B 'pacga) (want "pacga x11, x12, x13" (x 11) #xC003B93900000000)

(format t "~:[FAIL~;PASS~]~%" (= *fails* 0))
