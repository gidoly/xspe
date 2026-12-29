;; A64 system instructions at EL0 on sample values: MRS and MSR of the EL0
;; registers, DC ZVA, the cache maintenance EL0 may do, hints and barriers.
;; Each word is llvm-mc's (LLVM 23.1.5, --triple=aarch64 -show-encoding) for
;; the assembly in its label; the values are the Arm ARM's register pages
;; and the Cortex-A57's (sys.lisp). The counter is the reference's: one per
;; read.
(in-package :isa.a64)

(defvar *fails* 0)
(defvar *cpu* (make-a64))

(defun want (what got expected)
  (format t "~36A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun x (n) (aref (a64-x *cpu*) n))
(defun setx (n v) (setf (aref (a64-x *cpu*) n) v))
(defun m64 (a) (with-isa (a64) (mem 64 a)))
(defun sm64 (a v) (with-isa (a64) (set-mem 64 a v)))

(defun run-word (word name)
  (let ((i (a64-decode word)))
    (unless (and (>= i 0) (= i (insn-index (find name (isa-insns (find-isa 'a64)) :key #'insn-name))))
      (format t "~8,'0X does not decode as ~A~%" word name)
      (incf *fails*)))
  (setf (a64-exc *cpu*) 0)
  (a64-execute *cpu* word))

(setx 1 #x0000007F00001000)
(run-word #xD51BD041 'msr-reg) (want "msr tpidr_el0, x1" (a64-tpidr *cpu*) #x0000007F00001000)
(run-word #xD53BD042 'mrs-tpidr-el0) (want "mrs x2, tpidr_el0" (x 2) #x0000007F00001000)
(setf (a64-tpidrro *cpu*) #x0000007F00002000)
(run-word #xD53BD063 'mrs-tpidrro-el0) (want "mrs x3, tpidrro_el0" (x 3) #x0000007F00002000)
;; X31 (XZR) destination must discard the value and leave SP untouched
(setx 31 #x0000000012345678)
(run-word #xD53BD07F 'mrs-tpidrro-el0) (want "mrs xzr, tpidrro_el0: sp kept" (x 31) #x0000000012345678)
(run-word #xD53BE044 'mrs)
(run-word #xD53BE021 'mrs) (want "mrs x4, cntvct_el0; x1, cntpct_el0" (- (x 1) (x 4)) 1)
(run-word #xD53BE005 'mrs-cntfrq-el0) (want "mrs x5, cntfrq_el0" (x 5) 19200000)
(run-word #xD53B00E6 'mrs) (want "mrs x6, dczid_el0" (x 6) 4)
(run-word #xD53B0027 'mrs) (want "mrs x7, ctr_el0" (x 7) #x8444C004)
(setf (a64-nzcv *cpu*) #b1010)
(run-word #xD53B4208 'mrs-nzcv) (want "mrs x8, nzcv" (x 8) #xA0000000)
(setx 9 #xFFFFFFFF6FFFFFFF)
(run-word #xD51B4209 'msr-reg) (want "msr nzcv, x9" (a64-nzcv *cpu*) #b0110)
;; FPCR keeps AHP DN FZ RMode (26-22); FPSR N Z C V QC and the cumulative flags
(setx 10 #xFFFFFFFFFFFFFFFF)
(run-word #xD51B440A 'msr-reg)
(run-word #xD53B440B 'mrs-fpcr) (want "msr fpcr, ones; mrs x11, fpcr" (x 11) #x07C00000)
(setx 12 #xFFFFFFFFFFFFFFFF)
(run-word #xD51B442C 'msr-reg)
(run-word #xD53B442D 'mrs-fpsr) (want "msr fpsr, ones; mrs x13, fpsr" (x 13) #xF800009F)
;; DC ZVA zeroes the 64-byte block holding the address, nothing around it
(dotimes (i 10) (sm64 (+ #x7FF8 (* 8 i)) #x1111111111111111))
(setx 14 #x8013)
(run-word #xD50B742E 'sys) (want "dc zva, x14: the block's first" (m64 #x8000) 0)
(want "  its last" (m64 #x8038) 0)
(want "  before it, kept" (m64 #x7FF8) #x1111111111111111)
(want "  after it, kept" (m64 #x8040) #x1111111111111111)
(run-word #xD50B752F 'sys) (run-word #xD50B7E2F 'sys)
(want "ic ivau, dc civac: no exception" (a64-exc *cpu*) 0)
(run-word #xD503201F 'hint) (run-word #xD503203F 'hint)
(run-word #xD5033BBF 'dmb) (run-word #xD5033F9F 'dsb) (run-word #xD5033FDF 'isb)
(want "nop, yield, dmb, dsb, isb: no exception" (a64-exc *cpu*) 0)
;; undefined at EL0
(run-word #xD51BD061 'msr-reg) (want "msr tpidrro_el0, x1: undefined" (a64-exc *cpu*) +exc-illegal+)
(run-word #xD5380001 'mrs) (want "mrs x1, midr_el1: undefined" (a64-exc *cpu*) +exc-illegal+)
(run-word #xD5087621 'sys) (want "dc ivac, x1: undefined" (a64-exc *cpu*) +exc-illegal+)

(format t "~:[FAIL~;PASS~]~%" (= *fails* 0))
