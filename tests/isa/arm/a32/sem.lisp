;; A32, T32 and T16 on sample values. Each case is a word that llvm-mc
;; (LLVM 23.1.5, --triple=armv8a or thumbv8a -show-encoding) gave for the
;; assembly above it, or the fields of one it refuses (an UNPREDICTABLE
;; encoding), decoded by the description and run by the step at the pc
;; 0x1000 (a Thumb case's halfwords may hold an IT block); the values are
;; the Arm ARM's rules (the Sail of sail-arm's instrs32.sail, which
;; gen/stubs.lisp quotes), worked out by hand. The state carries over from
;; one case to the next, as a program's would.
(in-package :isa.a32)

(defvar *fails* 0)
(defvar *cpu* (make-arm))
(defconstant +p+ #x1000)

(defun want (what got expected)
  (format t "~44A ~8,'0X~:[  WRONG, want ~8,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun rr (n) (aref (arm-r *cpu*) n))
(defun setr (n v) (setf (aref (arm-r *cpu*) n) v))
(defun nzcv () (ldb (byte 4 28) (arm-cpsr *cpu*)))
(defun flags (v) (setf (arm-cpsr *cpu*) (dpb v (byte 4 28) (arm-cpsr *cpu*))))
(defun qbit () (ldb (byte 1 27) (arm-cpsr *cpu*)))
(defun ge () (ldb (byte 4 16) (arm-cpsr *cpu*)))
(defun setr-ge (v) (setf (arm-cpsr *cpu*) (dpb v (byte 4 16) (arm-cpsr *cpu*))))
(defun tbit () (ldb (byte 1 5) (arm-cpsr *cpu*)))
(defun setr-cpsr (v) (setf (arm-cpsr *cpu*) v))
(defun wmem (n a v) (declare (ignore n)) (mem-write 32 a v :le))
(defun rmem (n a) (declare (ignore n)) (mem-read 32 a :le))

;; WORD must decode as NAME; run it at +P+ in A32 by the step
(defun run (word name)
  (let ((i (a32-decode word)))
    (unless (= i (insn-index (find name (isa-insns (find-isa 'a32)) :key #'insn-name)))
      (format t "~8,'0X does not decode as ~A~%" word name)
      (incf *fails*)))
  (setf (arm-cpsr *cpu*) (dpb 0 (byte 1 5) (arm-cpsr *cpu*)))
  (setf (arm-exc *cpu*) 0 (arm-pc *cpu*) +p+)
  (wmem 32 +p+ word)
  (arm-step *cpu*))

(defun itstate-of () (logior (ash (ldb (byte 6 10) (arm-cpsr *cpu*)) 2) (ldb (byte 2 25) (arm-cpsr *cpu*))))

;; HALVES at +P+ in Thumb, outside an IT block, the first instruction
;; decoding as NAME; STEPS steps, none after one that raises
(defun run-t (halves name &optional (steps 1))
  (let* ((h0 (first halves))
         (wide (>= (ash h0 -11) #b11101))
         (set (if wide 't32 't16))
         (i (if wide (t32-decode (logior (ash h0 16) (second halves))) (t16-decode h0))))
    (unless (= i (insn-index (find name (isa-insns (find-isa set)) :key #'insn-name)))
      (format t "~4,'0X does not decode as ~A~%" h0 name)
      (incf *fails*)))
  (setf (arm-cpsr *cpu*) (dpb 1 (byte 1 5) (dpb 0 (byte 6 10) (dpb 0 (byte 2 25) (arm-cpsr *cpu*)))))
  (setf (arm-exc *cpu*) 0 (arm-pc *cpu*) +p+)
  (let ((a +p+))
    (dolist (h halves)
      (mem-write 16 a h :le)
      (setq a (+ a 2))))
  (dotimes (k steps)
    (when (= (arm-exc *cpu*) 0) (arm-step *cpu*))))

;;; ---- data processing
;; add r1, r2, #1
(setr 2 5)
(run #xE2821001 'add-i-a1)
(want "add r1, r2, #1: r1" (rr 1) 6)
;; adds r3, r4, r5, lsl #3
(setr 4 #x7FFFFFF8) (setr 5 1)
(run #xE0943185 'add-r-a1)
(want "adds r3, r4, r5, lsl #3: r3" (rr 3) #x80000000)
(want "  nzcv: N V" (nzcv) #b1001)
;; subs r6, r7, r8, asr r9
(setr 7 5) (setr 8 #x80000000) (setr 9 31)
(run #xE0576958 'sub-rr-a1)
(want "subs r6, r7, r8, asr r9: r6" (rr 6) 6)
(want "  nzcv: 5 - (-1) borrows" (nzcv) #b0000)
;; subs r6, r7, r7
(setr 7 9)
(run #xE0576007 'sub-r-a1)
(want "  nzcv: Z C" (nzcv) #b0110)
;; rsb r0, r1, #0
(setr 1 1)
(run #xE2610000 'rsb-i-a1)
(want "rsb r0, r1, #0: r0 = -1" (rr 0) #xFFFFFFFF)
;; adc r0, r1, r2
(setr 1 1) (setr 2 2) (flags #b0010)
(run #xE0A10002 'adc-r-a1)
(want "adc r0, r1, r2: r0 (C 1)" (rr 0) 4)
;; sbc r0, r1, r2
(setr 1 5) (setr 2 2) (flags #b0000)
(run #xE0C10002 'sbc-r-a1)
(want "sbc r0, r1, r2: r0 (C 0)" (rr 0) 2)
;; rscs r0, r1, r2
(setr 1 1) (setr 2 1) (flags #b0010)
(run #xE0F10002 'rsc-r-a1)
(want "rscs r0, r1, r2: r0" (rr 0) 0)
(want "  nzcv: Z C" (nzcv) #b0110)
;; cmn r1, #1
(setr 1 #xFFFFFFFF)
(run #xE3710001 'cmn-i-a1)
(want "  nzcv: Z C" (nzcv) #b0110)
;; cmp r1, r2, lsl r3
(setr 1 0) (setr 2 1) (setr 3 31)
(run #xE1510312 'cmp-rr-a1)
(want "  nzcv: 0 - 2^31: N V" (nzcv) #b1001)
;; movs r0, r1, lsr #32
(setr 1 #x80000000) (flags #b0001)
(run #xE1B00021 'mov-r-a1)
(want "movs r0, r1, lsr #32: r0" (rr 0) 0)
(want "  nzcv: Z C, V kept" (nzcv) #b0111)
;; movs r0, r1, rrx
(setr 1 2) (flags #b0010)
(run #xE1B00061 'mov-r-a1)
(want "movs r0, r1, rrx: r0" (rr 0) #x80000001)
(want "  nzcv: N, C from bit 0" (nzcv) #b1000)
;; movs r0, r1, asr #32
(setr 1 #x80000000)
(run #xE1B00041 'mov-r-a1)
(want "movs r0, r1, asr #32: r0" (rr 0) #xFFFFFFFF)
(want "  nzcv: N C" (nzcv) #b1010)
;; movs r0, r1, lsl r2
(setr 1 3) (setr 2 32)
(run #xE1B00211 'mov-rr-a1)
(want "movs r0, r1, lsl r2: r0 (by 32)" (rr 0) 0)
(want "  nzcv: Z, C bit 0" (nzcv) #b0110)
;; movs r0, r1, lsl r2
(setr 1 3) (setr 2 33)
(run #xE1B00211 'mov-rr-a1)
(want "movs r0, r1, lsl r2: r0 (by 33)" (rr 0) 0)
(want "  nzcv: Z, C 0" (nzcv) #b0100)
;; movs r0, r1, ror r2
(setr 1 #x80000001) (setr 2 32)
(run #xE1B00271 'mov-rr-a1)
(want "movs r0, r1, ror r2: r0 (by 32)" (rr 0) #x80000001)
(want "  nzcv: N C" (nzcv) #b1010)
;; movs r0, r1, lsr r2
(setr 1 5) (setr 2 256) (flags #b0010)
(run #xE1B00231 'mov-rr-a1)
(want "movs r0, r1, lsr r2: r0 (Rs 256: by 0)" (rr 0) 5)
(want "  nzcv: C kept" (nzcv) #b0010)
;; ands r0, r1, #0xff000000
(setr 1 #xF0000000)
(run #xE21104FF 'and-i-a1)
(want "ands r0, r1, #0xff000000: r0" (rr 0) #xF0000000)
(want "  nzcv: N, C of the rotation" (nzcv) #b1010)
;; ands r0, r1, #0xff
(setr 1 #x100) (flags #b0011)
(run #xE21100FF 'and-i-a1)
(want "ands r0, r1, #0xff: r0" (rr 0) 0)
(want "  nzcv: Z, C V kept" (nzcv) #b0111)
;; bic r0, r1, #15
(setr 1 #xFF)
(run #xE3C1000F 'bic-i-a1)
(want "bic r0, r1, #15: r0" (rr 0) #xF0)
;; mvn r0, #0
(run #xE3E00000 'mvn-i-a1)
(want "mvn r0, #0: r0" (rr 0) #xFFFFFFFF)
;; eor r0, r1, r2, ror #4
(setr 1 #xF0000000) (setr 2 #xF)
(run #xE0210262 'eor-r-a1)
(want "eor r0, r1, r2, ror #4: r0" (rr 0) 0)
;; orr r0, r1, r2
(setr 1 #xF0) (setr 2 #x0F)
(run #xE1810002 'orr-r-a1)
(want "orr r0, r1, r2: r0" (rr 0) #xFF)
;; teq r1, r2
(setr 1 7) (setr 2 7) (flags 0)
(run #xE1310002 'teq-r-a1)
(want "  nzcv: Z" (nzcv) #b0100)
;; tst r1, #0x80000000
(setr 1 #x80000000) (flags #b0001)
(run #xE3110102 'tst-i-a1)
(want "  nzcv: N C, V kept" (nzcv) #b1011)
;; add r0, pc, #4
(run #xE28F0004 'adr-a1)
(want "add r0, pc, #4: r0: pc + 8 + 4" (rr 0) #x100C)
;; adr r0, #-8
(run #xE24F0008 'adr-a2)
(want "adr r0, #-8: r0: pc + 8 - 8" (rr 0) #x1000)
;; add r0, sp, #16
(setr 13 #x8000)
(run #xE28D0010 'add-sp-i-a1)
(want "add r0, sp, #16: r0" (rr 0) #x8010)
;; sub sp, sp, r1, lsl #2
(setr 13 #x8000) (setr 1 4)
(run #xE04DD101 'sub-sp-r-a1)
(want "sub sp, sp, r1, lsl #2: sp" (rr 13) #x7FF0)
;; movw r0, #0xbeef
(setr 0 #x12345678)
(run #xE30B0EEF 'mov-i-a2)
(want "movw r0, #0xbeef: r0" (rr 0) #xBEEF)
;; movt r0, #0xdead
(setr 0 #x12345678)
(run #xE34D0EAD 'movt-a1)
(want "movt r0, #0xdead: r0" (rr 0) #xDEAD5678)
;; mov pc, r1
(setr 1 #x2001)
(run #xE1A0F001 'mov-r-a1)
(want "mov pc, r1: npc: interworking" (arm-pc *cpu*) #x2000)
(want "  T" (tbit) 1)
;; addeq r1, r2, #1
(setr 1 0) (setr 2 5) (flags #b0000)
(run #x02821001 'add-i-a1)
(want "addeq r1, r2, #1: r1: the condition fails" (rr 1) 0)
(want "  pc" (arm-pc *cpu*) #x1004)
;; addhi r1, r2, #1
(setr 2 5) (flags #b0010)
(run #x82821001 'add-i-a1)
(want "addhi r1, r2, #1: r1: C and not Z" (rr 1) 6)
;; addgt r1, r2, #1
(setr 1 0) (setr 2 5) (flags #b1000)
(run #xC2821001 'add-i-a1)
(want "addgt r1, r2, #1: r1: N /= V" (rr 1) 0)
;; add r0, r1, r2, lsl r15
(setr 0 7)
(run #xE0810F12 'add-rr-a1)
(want "add r0, r1, r2, lsl r15: Rs 15: unpredictable" (arm-exc *cpu*) +exc-unpredictable+)
(want "  r0 kept" (rr 0) 7)
;; subs pc, lr, #4
(setr 14 #x2000)
(run #xE25EF004 'sub-i-a1)
(want "subs pc, lr, #4: an exception return at EL0" (arm-exc *cpu*) +exc-unpredictable+)

;;; ---- multiply and divide
;; mul r0, r1, r2
(setr 1 #x10000) (setr 2 #x10001)
(run #xE0000291 'mul-a1)
(want "mul r0, r1, r2: r0" (rr 0) #x10000)
;; muls r0, r1, r2
(setr 1 #x10000) (setr 2 #x10000) (flags #b0011)
(run #xE0100291 'mul-a1)
(want "muls r0, r1, r2: r0" (rr 0) 0)
(want "  nzcv: Z, C V kept" (nzcv) #b0111)
;; mla r0, r1, r2, r3
(setr 1 3) (setr 2 4) (setr 3 #xFFFFFFFF)
(run #xE0203291 'mla-a1)
(want "mla r0, r1, r2, r3: r0" (rr 0) 11)
;; mls r0, r1, r2, r3
(setr 1 3) (setr 2 4) (setr 3 10)
(run #xE0603291 'mls-a1)
(want "mls r0, r1, r2, r3: r0" (rr 0) #xFFFFFFFE)
;; umull r0, r1, r2, r3
(setr 2 #xFFFFFFFF) (setr 3 #xFFFFFFFF)
(run #xE0810392 'umull-a1)
(want "umull r0, r1, r2, r3: lo" (rr 0) 1)
(want "umull r0, r1, r2, r3: hi" (rr 1) #xFFFFFFFE)
;; smulls r0, r1, r2, r3
(setr 2 #xFFFFFFFF) (setr 3 2) (flags 0)
(run #xE0D10392 'smull-a1)
(want "smulls r0, r1, r2, r3: lo" (rr 0) #xFFFFFFFE)
(want "smulls r0, r1, r2, r3: hi" (rr 1) #xFFFFFFFF)
(want "  nzcv: N" (nzcv) #b1000)
;; umlal r0, r1, r2, r3
(setr 0 #xFFFFFFFF) (setr 1 0) (setr 2 1) (setr 3 1)
(run #xE0A10392 'umlal-a1)
(want "umlal r0, r1, r2, r3: lo" (rr 0) 0)
(want "umlal r0, r1, r2, r3: hi" (rr 1) 1)
;; smlal r0, r1, r2, r3
(setr 0 0) (setr 1 0) (setr 2 #xFFFFFFFF) (setr 3 1)
(run #xE0E10392 'smlal-a1)
(want "smlal r0, r1, r2, r3: lo" (rr 0) #xFFFFFFFF)
(want "smlal r0, r1, r2, r3: hi" (rr 1) #xFFFFFFFF)
;; umaal r0, r1, r2, r3
(setr 0 #xFFFFFFFF) (setr 1 #xFFFFFFFF) (setr 2 #xFFFFFFFF) (setr 3 #xFFFFFFFF)
(run #xE0410392 'umaal-a1)
(want "umaal r0, r1, r2, r3: lo" (rr 0) #xFFFFFFFF)
(want "umaal r0, r1, r2, r3: hi" (rr 1) #xFFFFFFFF)
;; umull r0, r0, r2, r3: the assembler refuses it, its fields
(run (isa-encode 'a32 'umull-a1 :cond 14 :rdhi 0 :rdlo 0 :rm 3 :rn 2) 'umull-a1)
(want "umull r0, r0, r2, r3: RdHi = RdLo: unpredictable" (arm-exc *cpu*) +exc-unpredictable+)
;; smlabb r0, r1, r2, r3
(setr 1 #x8000) (setr 2 #x8000) (setr 3 #x7FFFFFFF) (setr-cpsr 0)
(run #xE1003281 'smlabb-a1)
(want "smlabb r0, r1, r2, r3: r0" (rr 0) #xBFFFFFFF)
(want "  Q" (qbit) 1)
;; smultb r0, r1, r2
(setr 1 #xFFFF0000) (setr 2 #x00000003)
(run #xE16002A1 'smulbb-a1)
(want "smultb r0, r1, r2: r0: -1 * 3" (rr 0) #xFFFFFFFD)
;; smulwb r0, r1, r2
(setr 1 #x00020000) (setr 2 #xFFFF)
(run #xE12002A1 'smulwb-a1)
(want "smulwb r0, r1, r2: r0: (2^17 * -1) >> 16" (rr 0) #xFFFFFFFE)
;; smlawt r0, r1, r2, r3
(setr 1 #x10000) (setr 2 #x00030000) (setr 3 5)
(run #xE12032C1 'smlawb-a1)
(want "smlawt r0, r1, r2, r3: r0: (2^16 * 3 + 5 << 16) >> 16" (rr 0) 8)
;; smuad r0, r1, r2
(setr 1 #x80008000) (setr 2 #x80008000) (setr-cpsr 0)
(run #xE700F211 'smuad-a1)
(want "smuad r0, r1, r2: r0: 2^30 + 2^30" (rr 0) #x80000000)
(want "  Q" (qbit) 1)
;; smusdx r0, r1, r2
(setr 1 #x00020003) (setr 2 #x00040005)
(run #xE700F271 'smusd-a1)
(want "smusdx r0, r1, r2: r0: 3*4 - 2*5" (rr 0) 2)
;; smlad r0, r1, r2, r3
(setr 1 #x00020003) (setr 2 #x00040005) (setr 3 100)
(run #xE7003211 'smlad-a1)
(want "smlad r0, r1, r2, r3: r0" (rr 0) 123)
;; smlald r0, r1, r2, r3
(setr 0 #xFFFFFFFF) (setr 1 0) (setr 2 #x00010001) (setr 3 #x00010001)
(run #xE7410312 'smlald-a1)
(want "smlald r0, r1, r2, r3: lo" (rr 0) 1)
(want "smlald r0, r1, r2, r3: hi" (rr 1) 1)
;; smlsld r0, r1, r2, r3
(setr 0 0) (setr 1 0) (setr 2 #x00010000) (setr 3 #x00010000)
(run #xE7410352 'smlsld-a1)
(want "smlsld r0, r1, r2, r3: lo: 0 - 1" (rr 0) #xFFFFFFFF)
(want "smlsld r0, r1, r2, r3: hi" (rr 1) #xFFFFFFFF)
;; smlalbt r0, r1, r2, r3
(setr 0 0) (setr 1 0) (setr 2 #xFFFF) (setr 3 #x00020000)
(run #xE14103C2 'smlalbb-a1)
(want "smlalbt r0, r1, r2, r3: lo: -1 * 2" (rr 0) #xFFFFFFFE)
(want "smlalbt r0, r1, r2, r3: hi" (rr 1) #xFFFFFFFF)
;; smmul r0, r1, r2
(setr 1 #x40000000) (setr 2 4)
(run #xE750F211 'smmul-a1)
(want "smmul r0, r1, r2: r0" (rr 0) 1)
;; smmulr r0, r1, r2
(setr 1 #x80000000) (setr 2 1)
(run #xE750F231 'smmul-a1)
(want "smmulr r0, r1, r2: r0: rounded" (rr 0) 0)
;; smmla r0, r1, r2, r3
(setr 1 #x80000000) (setr 2 1) (setr 3 5)
(run #xE7503211 'smmla-a1)
(want "smmla r0, r1, r2, r3: r0: 5 - 1" (rr 0) 4)
;; smmls r0, r1, r2, r3
(setr 1 #x40000000) (setr 2 4) (setr 3 5)
(run #xE75032D1 'smmls-a1)
(want "smmls r0, r1, r2, r3: r0: 5 - 1" (rr 0) 4)
;; sdiv r0, r1, r2
(setr 1 #x80000000) (setr 2 #xFFFFFFFF)
(run #xE710F211 'sdiv-a1)
(want "sdiv r0, r1, r2: INT_MIN / -1" (rr 0) #x80000000)
;; sdiv r0, r1, r2
(setr 1 #xFFFFFFF9) (setr 2 2)
(run #xE710F211 'sdiv-a1)
(want "sdiv r0, r1, r2: -7 / 2" (rr 0) #xFFFFFFFD)
;; sdiv r0, r1, r2
(setr 0 9) (setr 1 5) (setr 2 0)
(run #xE710F211 'sdiv-a1)
(want "sdiv r0, r1, r2: 5 / 0" (rr 0) 0)
;; udiv r0, r1, r2
(setr 1 #xFFFFFFFF) (setr 2 2)
(run #xE730F211 'udiv-a1)
(want "udiv r0, r1, r2: r0" (rr 0) #x7FFFFFFF)

;;; ---- loads and stores
;; ldr r0, [r1, #4]
(setr 1 #x2000) (wmem 32 #x2004 #x11223344)
(run #xE5910004 'ldr-i-a1)
(want "ldr r0, [r1, #4]: r0" (rr 0) #x11223344)
;; ldr r0, [r1, #-4]!
(setr 1 #x2008) (wmem 32 #x2004 #x55667788)
(run #xE5310004 'ldr-i-a1)
(want "ldr r0, [r1, #-4]!: r0" (rr 0) #x55667788)
(want "  r1 written back" (rr 1) #x2004)
;; ldr r0, [r1], #4
(setr 1 #x2004)
(run #xE4910004 'ldr-i-a1)
(want "ldr r0, [r1], #4: r0" (rr 0) #x55667788)
(want "  r1 post-indexed" (rr 1) #x2008)
;; ldr r0, [r1, r2, lsl #2]
(setr 1 #x2000) (setr 2 1)
(run #xE7910102 'ldr-r-a1)
(want "ldr r0, [r1, r2, lsl #2]: r0" (rr 0) #x55667788)
;; ldr r0, [r1, #1]
(setr 1 #x2000) (wmem 32 #x2000 #x44332211) (wmem 32 #x2004 #x88776655)
(run #xE5910001 'ldr-i-a1)
(want "ldr r0, [r1, #1]: r0: unaligned" (rr 0) #x55443322)
;; ldrb r0, [r1, #3]
(setr 1 #x2000)
(run #xE5D10003 'ldrb-i-a1)
(want "ldrb r0, [r1, #3]: r0" (rr 0) #x44)
;; ldrsb r0, [r1, #7]
(setr 1 #x2000)
(run #xE1D100D7 'ldrsb-i-a1)
(want "ldrsb r0, [r1, #7]: r0" (rr 0) #xFFFFFF88)
;; ldrh r0, [r1, #6]
(setr 1 #x2000)
(run #xE1D100B6 'ldrh-i-a1)
(want "ldrh r0, [r1, #6]: r0" (rr 0) #x8877)
;; ldrsh r0, [r1, r2]
(setr 1 #x2000) (setr 2 6)
(run #xE19100F2 'ldrsh-r-a1)
(want "ldrsh r0, [r1, r2]: r0" (rr 0) #xFFFF8877)
;; ldrd r2, r3, [r1], #8
(setr 1 #x2000)
(run #xE0C120D8 'ldrd-i-a1)
(want "ldrd r2, r3, [r1], #8: r2" (rr 2) #x44332211)
(want "ldrd r2, r3, [r1], #8: r3" (rr 3) #x88776655)
(want "  r1" (rr 1) #x2008)
;; ldrd r2, r3, [r1]
(setr 1 #x2002) (setr 2 0)
(run #xE1C120D0 'ldrd-i-a1)
(want "ldrd r2, r3, [r1]: not word-aligned" (arm-exc *cpu*) +exc-alignment+)
(want "  r2 kept" (rr 2) 0)
;; ldrd r1, r2, [r3]: the assembler refuses it, its fields
(run (isa-encode 'a32 'ldrd-i-a1 :cond 14 :p 1 :u 1 :rt 1 :rn 3) 'ldrd-i-a1)
(want "ldrd r1, r2, [r3]: Rt odd: unpredictable" (arm-exc *cpu*) +exc-unpredictable+)
;; str r0, [r1, #8]
(setr 0 #xCAFEF00D) (setr 1 #x2000)
(run #xE5810008 'str-i-a1)
(want "str r0, [r1, #8]: mem" (rmem 32 #x2008) #xCAFEF00D)
;; strb r0, [r1, #-1]!
(setr 0 #x1AB) (setr 1 #x2009)
(run #xE5610001 'strb-i-a1)
(want "strb r0, [r1, #-1]!: mem" (rmem 32 #x2008) #xCAFEF0AB)
(want "  r1" (rr 1) #x2008)
;; strh r0, [r1], #2
(setr 0 #x12345678) (setr 1 #x200A)
(run #xE0C100B2 'strh-i-a1)
(want "strh r0, [r1], #2: mem" (rmem 32 #x2008) #x5678F0AB)
(want "  r1" (rr 1) #x200C)
;; str pc, [r1]
(setr 1 #x2010)
(run #xE581F000 'str-i-a1)
(want "str pc, [r1]: PCStoreValue: pc + 8" (rmem 32 #x2010) #x1008)
;; strd r2, r3, [r1, #-8]
(setr 1 #x2020) (setr 2 1) (setr 3 2)
(run #xE14120F8 'strd-i-a1)
(want "strd r2, r3, [r1, #-8]: lo" (rmem 32 #x2018) 1)
(want "strd r2, r3, [r1, #-8]: hi" (rmem 32 #x201C) 2)
;; ldr pc, [r1]
(setr 1 #x2000) (wmem 32 #x2000 #x3001)
(run #xE591F000 'ldr-i-a1)
(want "ldr pc, [r1]: npc: LoadWritePC" (arm-pc *cpu*) #x3000)
(want "  T" (tbit) 1)
;; ldr r0, [pc, #8]
(wmem 32 #x1010 #x0BADBEEF)
(run #xE59F0008 'ldr-l-a1)
(want "ldr r0, [pc, #8]: r0: literal" (rr 0) #x0BADBEEF)
;; ldrt r0, [r1], #4
(setr 1 #x2000)
(run #xE4B10004 'ldrt-a1)
(want "ldrt r0, [r1], #4: r0: LDR pc's word" (rr 0) #x3001)
(want "  r1" (rr 1) #x2004)
;; ldr r0, [r0, #4]!: the assembler refuses it, its fields
(setr 0 #x2000)
(run (isa-encode 'a32 'ldr-i-a1 :cond 14 :p 1 :u 1 :w 1 :rt 0 :rn 0 :imm12 4) 'ldr-i-a1)
(want "ldr r0, [r0, #4]!: write-back to Rt" (arm-exc *cpu*) +exc-unpredictable+)

;;; ---- load and store multiple
;; stmdb sp!, {r4, r5, lr}
(setr 13 #x3000) (setr 4 4) (setr 5 5) (setr 14 14)
(run #xE92D4030 'stmdb-a1)
(want "stmdb sp!, {r4, r5, lr}: sp" (rr 13) #x2FF4)
(want "stmdb sp!, {r4, r5, lr}: [sp]" (rmem 32 #x2FF4) 4)
(want "stmdb sp!, {r4, r5, lr}: [sp + 8]" (rmem 32 #x2FFC) 14)
;; ldm sp!, {r4, r5, pc}
(setr 4 0) (setr 5 0) (wmem 32 #x2FFC #x4000)
(run #xE8BD8030 'ldm-a1)
(want "ldm sp!, {r4, r5, pc}: r4" (rr 4) 4)
(want "ldm sp!, {r4, r5, pc}: r5" (rr 5) 5)
(want "ldm sp!, {r4, r5, pc}: sp" (rr 13) #x3000)
(want "ldm sp!, {r4, r5, pc}: npc" (arm-pc *cpu*) #x4000)
(want "  T" (tbit) 0)
;; ldmib r1, {r2, r3}
(setr 1 #x2FF0)
(run #xE991000C 'ldmib-a1)
(want "ldmib r1, {r2, r3}: r2" (rr 2) 4)
(want "ldmib r1, {r2, r3}: r3" (rr 3) 5)
(want "  r1 kept" (rr 1) #x2FF0)
;; ldmda r1!, {r2, r3}
(setr 1 #x2FF8)
(run #xE831000C 'ldmda-a1)
(want "ldmda r1!, {r2, r3}: r2" (rr 2) 4)
(want "ldmda r1!, {r2, r3}: r3" (rr 3) 5)
(want "  r1" (rr 1) #x2FF0)
;; stmib r1, {r1, r2}
(setr 1 #x3000) (setr 2 2)
(run #xE9810006 'stmib-a1)
(want "stmib r1, {r1, r2}: [r1 + 4]" (rmem 32 #x3004) #x3000)
(want "stmib r1, {r1, r2}: [r1 + 8]" (rmem 32 #x3008) 2)
;; stmda r1, {r2, pc}
(setr 1 #x3010) (setr 2 7)
(run #xE8018004 'stmda-a1)
(want "stmda r1, {r2, pc}: [r1 - 4]" (rmem 32 #x300C) 7)
(want "stmda r1, {r2, pc}: [r1]: PCStoreValue" (rmem 32 #x3010) #x1008)
;; ldm r1, {r2}
(setr 1 #x3002) (setr 2 9)
(run #xE8910004 'ldm-a1)
(want "ldm r1, {r2}: not word-aligned" (arm-exc *cpu*) +exc-alignment+)
(want "  r2 kept" (rr 2) 9)
;; ldm r1!, {r1, r2}: the assembler refuses it, its fields
(setr 1 #x3000)
(run (isa-encode 'a32 'ldm-a1 :cond 14 :w 1 :rn 1 :register-list 6) 'ldm-a1)
(want "ldm r1!, {r1, r2}: write-back to the list" (arm-exc *cpu*) +exc-unpredictable+)

;;; ---- branches
;; b #8
(run #xEA000002 'b-a1)
(want "b #8: npc: pc + 8 + 8" (arm-pc *cpu*) #x1010)
;; b #-33554432
(run #xEA800000 'b-a1)
(want "b #-33554432: npc: the farthest back" (arm-pc *cpu*) #xFE001008)
;; bne #8
(flags #b0100)
(run #x1A000002 'b-a1)
(want "bne #8: npc: not taken" (arm-pc *cpu*) #x1004)
;; bl #-8
(run #xEBFFFFFE 'bl-i-a1)
(want "bl #-8: npc" (arm-pc *cpu*) #x1000)
(want "bl #-8: lr" (rr 14) #x1004)
;; blx #10
(run #xFB000002 'bl-i-a2)
(want "blx #10: npc: to Thumb" (arm-pc *cpu*) #x1012)
(want "blx #10: lr" (rr 14) #x1004)
(want "  T" (tbit) 1)
;; bx r1
(setr 1 #x2001)
(run #xE12FFF11 'bx-a1)
(want "bx r1: npc" (arm-pc *cpu*) #x2000)
(want "  T" (tbit) 1)
;; blx r14
(setr 14 #x2004)
(run #xE12FFF3E 'blx-r-a1)
(want "blx r14: npc: LR read first" (arm-pc *cpu*) #x2004)
(want "blx r14: lr" (rr 14) #x1004)
(want "  T" (tbit) 0)

;;; ---- the status register, the system
;; msr APSR_nzcvq, #0xf8000000
(setr-cpsr #x10)
(run #xE328F33E 'msr-i-a1)
(want "msr APSR_nzcvq, #0xf8000000: nzcv" (nzcv) #b1111)
(want "  Q" (qbit) 1)
;; msr APSR_g, r1
(setr 1 #x000A0000)
(run #xE124F001 'msr-r-a1)
(want "msr APSR_g, r1: GE" (ge) #b1010)
(want "  nzcv kept" (nzcv) #b1111)
;; mrs r0, apsr
(run #xE10F0000 'mrs-a1)
(want "mrs r0, apsr: r0" (rr 0) #xF80A0000)
;; svc #0x123456
(run #xEF123456 'svc-a1)
(want "svc #0x123456: a system call" (arm-exc *cpu*) +exc-syscall+)
(want "  pc stays" (arm-pc *cpu*) #x1000)
;; bkpt #1
(run #xE1200071 'bkpt-a1)
(want "bkpt #1: a breakpoint" (arm-exc *cpu*) +exc-breakpoint+)
;; udf #1
(run #xE7F000F1 'udf-a1)
(want "udf #1: undefined" (arm-exc *cpu*) +exc-illegal+)
;; nop
(run #xE320F000 'nop-a1)
(want "nop: nothing" (arm-pc *cpu*) #x1004)
;; pld [r1, #4]
(run #xF5D1F004 'pld-i-a1)
(want "pld [r1, #4]: no access" (arm-exc *cpu*) 0)

;;; ---- saturation, parallel arithmetic, packing
;; ssat r0, #8, r1
(setr 1 300) (setr-cpsr 0)
(run #xE6A70011 'ssat-a1)
(want "ssat r0, #8, r1: r0" (rr 0) 127)
(want "  Q" (qbit) 1)
;; ssat r0, #16, r1, asr #4
(setr 1 #xFFFFFF00) (setr-cpsr 0)
(run #xE6AF0251 'ssat-a1)
(want "ssat r0, #16, r1, asr #4: r0" (rr 0) #xFFFFFFF0)
(want "  Q" (qbit) 0)
;; usat r0, #8, r1
(setr 1 #xFFFFFFFB)
(run #xE6E80011 'usat-a1)
(want "usat r0, #8, r1: r0" (rr 0) 0)
(want "  Q" (qbit) 1)
;; usat r0, #31, r1, lsl #1
(setr 1 #x40000000) (setr-cpsr 0)
(run #xE6FF0091 'usat-a1)
(want "usat r0, #31, r1, lsl #1: r0: -2^31 clamps to 0" (rr 0) 0)
(want "  Q" (qbit) 1)
;; usat r0, #31, r1
(setr 1 #x7FFFFFFF) (setr-cpsr 0)
(run #xE6FF0011 'usat-a1)
(want "usat r0, #31, r1: r0" (rr 0) #x7FFFFFFF)
(want "  Q" (qbit) 0)
;; ssat16 r0, #4, r1
(setr 1 #xFFF00009)
(run #xE6A30F31 'ssat16-a1)
(want "ssat16 r0, #4, r1: r0" (rr 0) #xFFF80007)
;; usat16 r0, #4, r1
(setr 1 #xFFF00009)
(run #xE6E40F31 'usat16-a1)
(want "usat16 r0, #4, r1: r0" (rr 0) #x00000009)
;; qadd r0, r1, r2
(setr 1 #x7FFFFFFF) (setr 2 1) (setr-cpsr 0)
(run #xE1020051 'qadd-a1)
(want "qadd r0, r1, r2: r0" (rr 0) #x7FFFFFFF)
(want "  Q" (qbit) 1)
;; qsub r0, r1, r2
(setr 1 #x80000000) (setr 2 1) (setr-cpsr 0)
(run #xE1220051 'qsub-a1)
(want "qsub r0, r1, r2: r0: Rm - Rn" (rr 0) #x80000000)
(want "  Q" (qbit) 1)
;; qdadd r0, r1, r2
(setr 1 1) (setr 2 #x40000000) (setr-cpsr 0)
(run #xE1420051 'qdadd-a1)
(want "qdadd r0, r1, r2: r0: 1 + sat(2^31)" (rr 0) #x7FFFFFFF)
(want "  Q" (qbit) 1)
;; qdsub r0, r1, r2
(setr 1 10) (setr 2 3) (setr-cpsr 0)
(run #xE1620051 'qdsub-a1)
(want "qdsub r0, r1, r2: r0: 10 - 6" (rr 0) 4)
(want "  Q" (qbit) 0)
;; sadd16 r0, r1, r2
(setr 1 #x7FFF0001) (setr 2 #x0001FFFE)
(run #xE6110F12 'sadd16-a1)
(want "sadd16 r0, r1, r2: r0" (rr 0) #x8000FFFF)
(want "  GE" (ge) #b1100)
;; uadd8 r0, r1, r2
(setr 1 #xFF01FF01) (setr 2 #x01010001)
(run #xE6510F92 'uadd8-a1)
(want "uadd8 r0, r1, r2: r0" (rr 0) #x0002FF02)
(want "  GE" (ge) #b1000)
;; usub16 r0, r1, r2
(setr 1 #x00010005) (setr 2 #x00020003)
(run #xE6510F72 'usub16-a1)
(want "usub16 r0, r1, r2: r0" (rr 0) #xFFFF0002)
(want "  GE" (ge) #b0011)
;; sasx r0, r1, r2
(setr 1 #x00050003) (setr 2 #x00010004)
(run #xE6110F32 'sasx-a1)
(want "sasx r0, r1, r2: r0: (5 + 4):(3 - 1)" (rr 0) #x00090002)
(want "  GE" (ge) #b1111)
;; uqsub8 r0, r1, r2
(setr 1 #x10203040) (setr 2 #x20202020)
(run #xE6610FF2 'uqsub8-a1)
(want "uqsub8 r0, r1, r2: r0" (rr 0) #x00001020)
;; qadd16 r0, r1, r2
(setr 1 #x7FFF8000) (setr 2 #x0001FFFF)
(run #xE6210F12 'qadd16-a1)
(want "qadd16 r0, r1, r2: r0" (rr 0) #x7FFF8000)
;; shadd16 r0, r1, r2
(setr 1 #xFFFF0003) (setr 2 #xFFFF0004)
(run #xE6310F12 'shadd16-a1)
(want "shadd16 r0, r1, r2: r0: -1, 3" (rr 0) #xFFFF0003)
;; uhsax r0, r1, r2
(setr 1 #x00100010) (setr 2 #x00040002)
(run #xE6710F52 'uhsax-a1)
(want "uhsax r0, r1, r2: r0: (16-2)/2:(16+4)/2" (rr 0) #x0007000A)
;; sel r0, r1, r2
(setr 1 #x11223344) (setr 2 #xAABBCCDD) (setr-ge #b0101)
(run #xE6810FB2 'sel-a1)
(want "sel r0, r1, r2: r0" (rr 0) #xAA22CC44)
;; usad8 r0, r1, r2
(setr 1 #x01020304) (setr 2 #x04030201)
(run #xE780F211 'usad8-a1)
(want "usad8 r0, r1, r2: r0" (rr 0) 8)
;; usada8 r0, r1, r2, r3
(setr 1 #xFF000000) (setr 2 0) (setr 3 1)
(run #xE7803211 'usada8-a1)
(want "usada8 r0, r1, r2, r3: r0" (rr 0) 256)
;; pkhbt r0, r1, r2, lsl #16
(setr 1 #x11112222) (setr 2 #x00003333)
(run #xE6810812 'pkh-a1)
(want "pkhbt r0, r1, r2, lsl #16: r0" (rr 0) #x33332222)
;; pkhtb r0, r1, r2, asr #32
(setr 1 #x11112222) (setr 2 #x80000000)
(run #xE6810052 'pkh-a1)
(want "pkhtb r0, r1, r2, asr #32: r0" (rr 0) #x1111FFFF)

;;; ---- extends, reversals, bit fields
;; sxtb r0, r1, ror #8
(setr 1 #x00008000)
(run #xE6AF0471 'sxtb-a1)
(want "sxtb r0, r1, ror #8: r0" (rr 0) #xFFFFFF80)
;; uxth r0, r1, ror #16
(setr 1 #xABCD1234)
(run #xE6FF0871 'uxth-a1)
(want "uxth r0, r1, ror #16: r0" (rr 0) #xABCD)
;; sxtah r0, r1, r2
(setr 1 10) (setr 2 #xFFFF)
(run #xE6B10072 'sxtah-a1)
(want "sxtah r0, r1, r2: r0" (rr 0) 9)
;; uxtab r0, r1, r2, ror #24
(setr 1 #xFFFFFFFF) (setr 2 #x02000000)
(run #xE6E10C72 'uxtab-a1)
(want "uxtab r0, r1, r2, ror #24: r0" (rr 0) 1)
;; sxtb16 r0, r1
(setr 1 #x00800080)
(run #xE68F0071 'sxtb16-a1)
(want "sxtb16 r0, r1: r0" (rr 0) #xFF80FF80)
;; uxtab16 r0, r1, r2
(setr 1 #x0001FFFF) (setr 2 #x00FF0001)
(run #xE6C10072 'uxtab16-a1)
(want "uxtab16 r0, r1, r2: r0" (rr 0) #x01000000)
;; clz r0, r1
(setr 1 #x00010000)
(run #xE16F0F11 'clz-a1)
(want "clz r0, r1: r0" (rr 0) 15)
;; clz r0, r1
(setr 1 0)
(run #xE16F0F11 'clz-a1)
(want "clz r0, r1: r0 (0)" (rr 0) 32)
;; rbit r0, r1
(setr 1 #x00000001)
(run #xE6FF0F31 'rbit-a1)
(want "rbit r0, r1: r0" (rr 0) #x80000000)
;; rev r0, r1
(setr 1 #x11223344)
(run #xE6BF0F31 'rev-a1)
(want "rev r0, r1: r0" (rr 0) #x44332211)
;; rev16 r0, r1
(setr 1 #x11223344)
(run #xE6BF0FB1 'rev16-a1)
(want "rev16 r0, r1: r0" (rr 0) #x22114433)
;; revsh r0, r1
(setr 1 #x11223380)
(run #xE6FF0FB1 'revsh-a1)
(want "revsh r0, r1: r0" (rr 0) #xFFFF8033)
;; bfi r0, r1, #8, #8
(setr 0 #xFFFFFFFF) (setr 1 #x12)
(run #xE7CF0411 'bfi-a1)
(want "bfi r0, r1, #8, #8: r0" (rr 0) #xFFFF12FF)
;; bfc r0, #0, #32
(setr 0 #xFFFFFFFF)
(run #xE7DF001F 'bfc-a1)
(want "bfc r0, #0, #32: r0" (rr 0) 0)
;; ubfx r0, r1, #4, #8
(setr 1 #x12345678)
(run #xE7E70251 'ubfx-a1)
(want "ubfx r0, r1, #4, #8: r0" (rr 0) #x67)
;; sbfx r0, r1, #28, #4
(setr 1 #x80000000)
(run #xE7A30E51 'sbfx-a1)
(want "sbfx r0, r1, #28, #4: r0" (rr 0) #xFFFFFFF8)
;; sbfx r0, r1, #0, #32
(setr 1 #x80000001)
(run #xE7BF0051 'sbfx-a1)
(want "sbfx r0, r1, #0, #32: r0" (rr 0) #x80000001)

;;; ---- Thumb data processing
;; adds r0, r1, #3
(setr 1 5) (flags 0)
(run-t '(#x1CC8) 'add-i-t1)
(want "adds r0, r1, #3: r0" (rr 0) 8)
(want "  nzcv" (nzcv) 0)
;; adds r2, #255
(setr 2 1)
(run-t '(#x32FF) 'add-i-t2)
(want "adds r2, #255: r2" (rr 2) 256)
;; subs r0, r1, r2
(setr 1 3) (setr 2 3)
(run-t '(#x1A88) 'sub-r-t1)
(want "subs r0, r1, r2: r0" (rr 0) 0)
(want "  nzcv: Z C" (nzcv) #b0110)
;; add r8, r9
(setr 8 1) (setr 9 2) (flags 0)
(run-t '(#x44C8) 'add-r-t2)
(want "add r8, r9: r8" (rr 8) 3)
(want "  nzcv kept" (nzcv) 0)
;; add pc, r0
(setr 0 #x11)
(run-t '(#x4487) 'add-r-t2)
(want "add pc, r0: npc: pc + 4 + 0x11, bit 0 cleared" (arm-pc *cpu*) #x1014)
(want "  T kept" (tbit) 1)
;; mov r8, r1
(setr 1 #xABC)
(run-t '(#x4688) 'mov-r-t1)
(want "mov r8, r1: r8" (rr 8) #xABC)
;; movs r0, r1
(setr 1 #x80000000) (flags #b0011)
(run-t '(#x0008) 'mov-r-t2)
(want "movs r0, r1: r0" (rr 0) #x80000000)
(want "  nzcv: N, C V kept" (nzcv) #b1011)
;; lsrs r0, r1, #32
(setr 1 #x80000000) (flags 0)
(run-t '(#x0808) 'lsr-i-t1)
(want "lsrs r0, r1, #32: r0" (rr 0) 0)
(want "  nzcv: Z C" (nzcv) #b0110)
;; lsls r0, r1, #31
(setr 1 3)
(run-t '(#x07C8) 'lsl-i-t1)
(want "lsls r0, r1, #31: r0" (rr 0) #x80000000)
(want "  nzcv: N C" (nzcv) #b1010)
;; asrs r0, r1
(setr 0 #x80000000) (setr 1 40)
(run-t '(#x4108) 'asr-r-t1)
(want "asrs r0, r1: r0: by 40" (rr 0) #xFFFFFFFF)
;; rors r0, r1
(setr 0 1) (setr 1 1)
(run-t '(#x41C8) 'ror-r-t1)
(want "rors r0, r1: r0" (rr 0) #x80000000)
;; cmp r8, r9
(setr 8 1) (setr 9 2)
(run-t '(#x45C8) 'cmp-r-t2)
(want "  nzcv: N" (nzcv) #b1000)
;; rsbs r0, r1, #0
(setr 1 1)
(run-t '(#x4248) 'rsb-i-t1)
(want "rsbs r0, r1, #0: r0" (rr 0) #xFFFFFFFF)
;; mvns r0, r1
(setr 1 0)
(run-t '(#x43C8) 'mvn-r-t1)
(want "mvns r0, r1: r0" (rr 0) #xFFFFFFFF)
;; add r0, sp, #8
(setr 13 #x8000)
(run-t '(#xA802) 'add-sp-i-t1)
(want "add r0, sp, #8: r0" (rr 0) #x8008)
;; sub sp, #16
(setr 13 #x8000)
(run-t '(#xB084) 'sub-sp-i-t1)
(want "sub sp, #16: sp" (rr 13) #x7FF0)
;; add sp, r1
(setr 13 #x8000) (setr 1 #x10)
(run-t '(#x448D) 'add-sp-r-t2)
(want "add sp, r1: sp" (rr 13) #x8010)
;; adr r0, #4
(run-t '(#xA001) 'adr-t1)
(want "adr r0, #4: r0: Align(pc + 4, 4) + 4" (rr 0) #x1008)
;; add.w r0, r1, #0x00ff00ff
(setr 1 1)
(run-t '(#xF101 #x10FF) 'add-i-t3)
(want "add.w r0, r1, #0x00ff00ff: r0" (rr 0) #x00FF0100)
;; ands.w r0, r1, #0x80000000
(setr 1 #xFFFFFFFF) (flags 0)
(run-t '(#xF011 #x4000) 'and-i-t1)
(want "ands.w r0, r1, #0x80000000: r0" (rr 0) #x80000000)
(want "  nzcv: N, C of the rotation" (nzcv) #b1010)
;; ands.w r0, r1, #0xff
(setr 1 #x100) (flags #b0010)
(run-t '(#xF011 #x00FF) 'and-i-t1)
(want "ands.w r0, r1, #0xff: r0" (rr 0) 0)
(want "  nzcv: Z, C kept" (nzcv) #b0110)
;; addw r0, r1, #4095
(setr 1 1)
(run-t '(#xF601 #x70FF) 'add-i-t4)
(want "addw r0, r1, #4095: r0" (rr 0) #x1000)
;; subw r0, sp, #1
(setr 13 #x8000)
(run-t '(#xF2AD #x0001) 'sub-sp-i-t3)
(want "subw r0, sp, #1: r0" (rr 0) #x7FFF)
;; orn r0, r1, #0
(setr 1 5)
(run-t '(#xF061 #x0000) 'orn-i-t1)
(want "orn r0, r1, #0: r0" (rr 0) #xFFFFFFFF)
;; movw r0, #0xbeef
(run-t '(#xF64B #x60EF) 'mov-i-t3)
(want "movw r0, #0xbeef: r0" (rr 0) #xBEEF)
;; movt r0, #0xdead
(run-t '(#xF6CD #x60AD) 'movt-t1)
(want "movt r0, #0xdead: r0" (rr 0) #xDEADBEEF)
;; add.w r0, r1, r2, lsl #3
(setr 1 1) (setr 2 2)
(run-t '(#xEB01 #x00C2) 'add-r-t3)
(want "add.w r0, r1, r2, lsl #3: r0" (rr 0) 17)
;; rsb.w r0, r1, r2, asr #1
(setr 1 1) (setr 2 8)
(run-t '(#xEBC1 #x0062) 'rsb-r-t1)
(want "rsb.w r0, r1, r2, asr #1: r0: 4 - 1" (rr 0) 3)
;; lsl.w r0, r1, r2
(setr 1 1) (setr 2 31)
(run-t '(#xFA01 #xF002) 'lsl-r-t2)
(want "lsl.w r0, r1, r2: r0" (rr 0) #x80000000)
;; asrs.w r0, r1, r2
(setr 1 #x80000000) (setr 2 32) (flags 0)
(run-t '(#xFA51 #xF002) 'mov-rr-t2)
(want "asrs.w r0, r1, r2: r0" (rr 0) #xFFFFFFFF)
(want "  nzcv: N C" (nzcv) #b1010)
;; cmp.w r1, #256
(setr 1 256)
(run-t '(#xF5B1 #x7F80) 'cmp-i-t2)
(want "  nzcv: Z C" (nzcv) #b0110)
;; teq.w r1, r2
(setr 1 3) (setr 2 3)
(run-t '(#xEA91 #x0F02) 'teq-r-t1)
(want "  nzcv: Z" (nzcv) #b0110)
;; subs pc, lr, #4
(run-t '(#xF3DE #x8F04) 'sub-i-t5)
(want "subs pc, lr, #4: an exception return at EL0" (arm-exc *cpu*) +exc-unpredictable+)

;;; ---- Thumb multiplies, saturation, extends, system
;; muls r0, r1, r0
(setr 0 0) (setr 1 5) (flags 0)
(run-t '(#x4348) 'mul-t1)
(want "muls r0, r1, r0: r0" (rr 0) 0)
(want "  nzcv: Z" (nzcv) #b0100)
;; mul r0, r1, r2
(setr 1 3) (setr 2 4)
(run-t '(#xFB01 #xF002) 'mul-t2)
(want "mul r0, r1, r2: r0" (rr 0) 12)
;; mla r0, r1, r2, r3
(setr 1 3) (setr 2 4) (setr 3 1)
(run-t '(#xFB01 #x3002) 'mla-t1)
(want "mla r0, r1, r2, r3: r0" (rr 0) 13)
;; umull r0, r1, r2, r3
(setr 2 #xFFFFFFFF) (setr 3 2)
(run-t '(#xFBA2 #x0103) 'umull-t1)
(want "umull r0, r1, r2, r3: lo" (rr 0) #xFFFFFFFE)
(want "umull r0, r1, r2, r3: hi" (rr 1) 1)
;; smlal r0, r1, r2, r3
(setr 0 1) (setr 1 0) (setr 2 #xFFFFFFFF) (setr 3 1)
(run-t '(#xFBC2 #x0103) 'smlal-t1)
(want "smlal r0, r1, r2, r3: lo" (rr 0) 0)
(want "smlal r0, r1, r2, r3: hi" (rr 1) 0)
;; sdiv r0, r1, r2
(setr 1 #xFFFFFFF6) (setr 2 3)
(run-t '(#xFB91 #xF0F2) 'sdiv-t1)
(want "sdiv r0, r1, r2: r0: -10 / 3" (rr 0) #xFFFFFFFD)
;; udiv r0, r1, r2
(setr 1 10) (setr 2 0)
(run-t '(#xFBB1 #xF0F2) 'udiv-t1)
(want "udiv r0, r1, r2: r0: / 0" (rr 0) 0)
;; ssat r0, #8, r1, asr #4
(setr 1 #x10000) (setr-cpsr #x20)
(run-t '(#xF321 #x1007) 'ssat-t1)
(want "ssat r0, #8, r1, asr #4: r0" (rr 0) 127)
(want "  Q" (qbit) 1)
;; usat16 r0, #8, r1
(setr 1 #xFFFF0100)
(run-t '(#xF3A1 #x0008) 'usat16-t1)
(want "usat16 r0, #8, r1: r0" (rr 0) #x000000FF)
;; qadd r0, r1, r2
(setr 1 #x80000000) (setr 2 #x80000000)
(run-t '(#xFA82 #xF081) 'qadd-t1)
(want "qadd r0, r1, r2: r0" (rr 0) #x80000000)
;; uadd8 r0, r1, r2
(setr 1 #x80808080) (setr 2 #x80010080)
(run-t '(#xFA81 #xF042) 'uadd8-t1)
(want "uadd8 r0, r1, r2: r0" (rr 0) #x00818000)
(want "  GE: bytes 0 and 3 carry" (ge) #b1001)
;; sxtb r0, r1
(setr 1 #xFF80)
(run-t '(#xB248) 'sxtb-t1)
(want "sxtb r0, r1: r0" (rr 0) #xFFFFFF80)
;; uxth r0, r1
(setr 1 #x12345678)
(run-t '(#xB288) 'uxth-t1)
(want "uxth r0, r1: r0" (rr 0) #x5678)
;; sxtab r0, r1, r2, ror #16
(setr 1 1) (setr 2 #x00FF0000)
(run-t '(#xFA41 #xF0A2) 'sxtab-t1)
(want "sxtab r0, r1, r2, ror #16: r0" (rr 0) 0)
;; rev r0, r1
(setr 1 #x11223344)
(run-t '(#xBA08) 'rev-t1)
(want "rev r0, r1: r0" (rr 0) #x44332211)
;; clz r0, r1
(setr 1 1)
(run-t '(#xFAB1 #xF081) 'clz-t1)
(want "clz r0, r1: r0" (rr 0) 31)
;; rbit r0, r1
(setr 1 #x80000000)
(run-t '(#xFA91 #xF0A1) 'rbit-t1)
(want "rbit r0, r1: r0" (rr 0) 1)
;; bfi r0, r1, #4, #4
(setr 0 0) (setr 1 #xF)
(run-t '(#xF361 #x1007) 'bfi-t1)
(want "bfi r0, r1, #4, #4: r0" (rr 0) #xF0)
;; ubfx r0, r1, #28, #4
(setr 1 #xA0000000)
(run-t '(#xF3C1 #x7003) 'ubfx-t1)
(want "ubfx r0, r1, #28, #4: r0" (rr 0) #xA)
;; msr APSR_nzcvq, r1
(setr 1 #x50000000) (setr-cpsr #x20)
(run-t '(#xF381 #x8800) 'msr-r-t1)
(want "msr APSR_nzcvq, r1: nzcv" (nzcv) #b0101)
;; mrs r0, apsr
(run-t '(#xF3EF #x8000) 'mrs-t1)
(want "mrs r0, apsr: r0: T and the mode not read" (rr 0) #x50000000)
;; svc #1
(run-t '(#xDF01) 'svc-t1)
(want "svc #1: a system call" (arm-exc *cpu*) +exc-syscall+)
;; udf.w #1
(run-t '(#xF7F0 #xA001) 'udf-t2)
(want "udf.w #1: undefined" (arm-exc *cpu*) +exc-illegal+)

;;; ---- Thumb loads and stores
;; ldr r0, [r1, #4]
(setr 1 #x2000) (wmem 32 #x2004 #x11223344)
(run-t '(#x6848) 'ldr-i-t1)
(want "ldr r0, [r1, #4]: r0" (rr 0) #x11223344)
;; ldr r0, [sp, #8]
(setr 13 #x2000) (wmem 32 #x2008 #x55667788)
(run-t '(#x9802) 'ldr-i-t2)
(want "ldr r0, [sp, #8]: r0" (rr 0) #x55667788)
;; ldr r0, [pc, #4]
(wmem 32 #x1008 #x0BADF00D)
(run-t '(#x4801) 'ldr-l-t1)
(want "ldr r0, [pc, #4]: r0: Align(pc + 4, 4) + 4" (rr 0) #x0BADF00D)
;; ldrsh r0, [r1, r2]
(setr 1 #x2000) (setr 2 6)
(run-t '(#x5E88) 'ldrsh-r-t1)
(want "ldrsh r0, [r1, r2]: r0: the halfword at 0x2006" (rr 0) #x1122)
;; ldrsb r0, [r1, r2]
(setr 1 #x2000) (setr 2 8)
(run-t '(#x5688) 'ldrsb-r-t1)
(want "ldrsb r0, [r1, r2]: r0" (rr 0) #xFFFFFF88)
;; strh r0, [r1, #2]
(setr 0 #xABCD) (setr 1 #x2000)
(run-t '(#x8048) 'strh-i-t1)
(want "strh r0, [r1, #2]: mem: the low half kept" (rmem 32 #x2000) #xABCD3001)
;; push {r4, lr}
(setr 13 #x3000) (setr 4 4) (setr 14 #x4001)
(run-t '(#xB510) 'push-t1)
(want "push {r4, lr}: sp" (rr 13) #x2FF8)
(want "push {r4, lr}: [sp + 4]" (rmem 32 #x2FFC) #x4001)
;; pop {r4, pc}
(setr 4 0)
(run-t '(#xBD10) 'pop-t1)
(want "pop {r4, pc}: r4" (rr 4) 4)
(want "pop {r4, pc}: npc" (arm-pc *cpu*) #x4000)
(want "  T kept" (tbit) 1)
;; ldm r0!, {r1, r2}
(setr 0 #x2FF8)
(run-t '(#xC806) 'ldm-t1)
(want "ldm r0!, {r1, r2}: r1" (rr 1) 4)
(want "ldm r0!, {r1, r2}: r2" (rr 2) #x4001)
(want "ldm r0!, {r1, r2}: r0" (rr 0) #x3000)
;; ldm r0, {r0, r1}
(setr 0 #x2FF8)
(run-t '(#xC803) 'ldm-t1)
(want "ldm r0, {r0, r1}: r0: no write-back" (rr 0) 4)
(want "ldm r0, {r0, r1}: r1" (rr 1) #x4001)
;; ldr.w r0, [r1, #4092]
(setr 1 #x1004) (wmem 32 #x2000 #x77)
(run-t '(#xF8D1 #x0FFC) 'ldr-i-t3)
(want "ldr.w r0, [r1, #4092]: r0" (rr 0) #x77)
;; ldr r0, [r1, #-4]!
(setr 1 #x2004)
(run-t '(#xF851 #x0D04) 'ldr-i-t4)
(want "ldr r0, [r1, #-4]!: r0" (rr 0) #x77)
(want "  r1" (rr 1) #x2000)
;; ldr r0, [r1], #8
(setr 1 #x2000)
(run-t '(#xF851 #x0B08) 'ldr-i-t4)
(want "ldr r0, [r1], #8: r0" (rr 0) #x77)
(want "  r1" (rr 1) #x2008)
;; ldrsh.w r0, [r1, r2, lsl #1]
(setr 1 #x2000) (setr 2 3) (wmem 32 #x2004 #x80000000)
(run-t '(#xF931 #x0012) 'ldrsh-r-t2)
(want "ldrsh.w r0, [r1, r2, lsl #1]: r0" (rr 0) #xFFFF8000)
;; ldrd r0, r1, [r2, #8]!
(setr 2 #x2FF0)
(run-t '(#xE9F2 #x0102) 'ldrd-i-t1)
(want "ldrd r0, r1, [r2, #8]!: r0" (rr 0) 4)
(want "ldrd r0, r1, [r2, #8]!: r1" (rr 1) #x4001)
(want "ldrd r0, r1, [r2, #8]!: r2" (rr 2) #x2FF8)
;; strd r0, r1, [r2, #-8]
(setr 0 1) (setr 1 2) (setr 2 #x2010)
(run-t '(#xE942 #x0102) 'strd-i-t1)
(want "strd r0, r1, [r2, #-8]: lo" (rmem 32 #x2008) 1)
(want "strd r0, r1, [r2, #-8]: hi" (rmem 32 #x200C) 2)
;; stmdb sp!, {r4-r6, lr}
(setr 13 #x3000) (setr 4 4) (setr 5 5) (setr 6 6) (setr 14 #x5000)
(run-t '(#xE92D #x4070) 'stmdb-t1)
(want "stmdb sp!, {r4-r6, lr}: sp" (rr 13) #x2FF0)
(want "stmdb sp!, {r4-r6, lr}: [sp + 12]" (rmem 32 #x2FFC) #x5000)
;; ldm.w sp!, {r4-r6, pc}
(setr 4 0)
(run-t '(#xE8BD #x8070) 'ldm-t2)
(want "ldm.w sp!, {r4-r6, pc}: r6" (rr 6) 6)
(want "ldm.w sp!, {r4-r6, pc}: npc: to A32" (arm-pc *cpu*) #x5000)
(want "  T" (tbit) 0)
;; ldrt r0, [r1, #4]
(setr 1 #x2004)
(run-t '(#xF851 #x0E04) 'ldrt-t1)
(want "ldrt r0, [r1, #4]: r0: the word at 0x2008, no write-back" (rr 0) 1)
(want "  r1" (rr 1) #x2004)
;; ldrd r0, r1, [r2]
(setr 2 #x2002) (setr 0 9)
(run-t '(#xE9D2 #x0100) 'ldrd-i-t1)
(want "ldrd r0, r1, [r2]: not word-aligned" (arm-exc *cpu*) +exc-alignment+)
(want "  r0 kept" (rr 0) 9)

;;; ---- Thumb branches and IT
;; b #-4
(run-t '(#xE7FE) 'b-t2)
(want "b #-4: npc" (arm-pc *cpu*) #x1000)
;; beq #8
(flags #b0100)
(run-t '(#xD004) 'b-t1)
(want "beq #8: npc: taken" (arm-pc *cpu*) #x100C)
;; bne #8
(flags #b0100)
(run-t '(#xD104) 'b-t1)
(want "bne #8: npc: not taken" (arm-pc *cpu*) #x1002)
;; b.w #-16777216
(run-t '(#xF400 #x9000) 'b-t4)
(want "b.w #-16777216: npc: the farthest back" (arm-pc *cpu*) #xFF001004)
;; bgt.w #1048574
(flags 0)
(run-t '(#xF33F #xAFFF) 'b-t3)
(want "bgt.w #1048574: npc" (arm-pc *cpu*) #x101002)
;; bl #16777214
(run-t '(#xF3FF #xD7FF) 'bl-i-t1)
(want "bl #16777214: npc: the farthest ahead" (arm-pc *cpu*) #x1001002)
(want "bl #16777214: lr" (rr 14) #x1005)
;; blx #8
(run-t '(#xF000 #xE804) 'bl-i-t2)
(want "blx #8: npc: to A32" (arm-pc *cpu*) #x100C)
(want "blx #8: lr" (rr 14) #x1005)
(want "  T" (tbit) 0)
;; bx lr
(setr 14 #x2000)
(run-t '(#x4770) 'bx-t1)
(want "bx lr: npc: to A32" (arm-pc *cpu*) #x2000)
(want "  T" (tbit) 0)
;; blx r1
(setr 1 #x3001)
(run-t '(#x4788) 'blx-r-t1)
(want "blx r1: npc" (arm-pc *cpu*) #x3000)
(want "blx r1: lr" (rr 14) #x1003)
(want "  T" (tbit) 1)
;; cbz r0, #8
(setr 0 0)
(run-t '(#xB120) 'cbnz-t1)
(want "cbz r0, #8: npc: taken" (arm-pc *cpu*) #x100C)
;; cbnz r0, #8
(setr 0 0)
(run-t '(#xB920) 'cbnz-t1)
(want "cbnz r0, #8: npc: not taken" (arm-pc *cpu*) #x1002)
;; tbb [r0, r1]
(setr 0 #x2000) (setr 1 1) (wmem 32 #x2000 #x0300)
(run-t '(#xE8D0 #xF001) 'tbb-t1)
(want "tbb [r0, r1]: npc: pc + 4 + 2 * 3" (arm-pc *cpu*) #x100A)
;; tbh [r0, r1, lsl #1]
(setr 0 #x2000) (setr 1 1) (wmem 32 #x2000 #x01000000)
(run-t '(#xE8D0 #xF011) 'tbb-t1)
(want "tbh [r0, r1, lsl #1]: npc: pc + 4 + 2 * 256" (arm-pc *cpu*) #x1204)
;; itte eq; addeq r0, #1; addeq r1, #1; addne r2, #1
(setr 0 #xFFFFFFFF) (setr 1 0) (setr 2 0) (flags #b0100)
(run-t '(#xBF06 #x3001 #x3101 #x3201) 'it-t1 4)
(want "itte eq; addeq r0, #1; addeq r1, #1; addne r2, #1: r0: in the block, no flags" (rr 0) 0)
(want "itte eq; addeq r0, #1; addeq r1, #1; addne r2, #1: r1" (rr 1) 1)
(want "itte eq; addeq r0, #1; addeq r1, #1; addne r2, #1: r2: the else fails" (rr 2) 0)
(want "  nzcv kept" (nzcv) #b0100)
(want "  ITSTATE: the block ended" (itstate-of) 0)
(want "  pc" (arm-pc *cpu*) #x1008)
;; it ne; addne.w r0, r0, #1; adds r1, #1
(setr 0 0) (setr 1 0) (flags #b0100)
(run-t '(#xBF18 #xF100 #x0001 #x3101) 'it-t1 3)
(want "it ne; addne.w r0, r0, #1; adds r1, #1: r0: a T32 instruction skipped" (rr 0) 0)
(want "it ne; addne.w r0, r0, #1; adds r1, #1: r1: after the block, flags" (rr 1) 1)
(want "  nzcv" (nzcv) 0)
;; it eq; bxeq lr
(setr 14 #x2001) (flags #b0100)
(run-t '(#xBF08 #x4770) 'it-t1 2)
(want "it eq; bxeq lr: npc: the block's last" (arm-pc *cpu*) #x2000)
(want "  ITSTATE" (itstate-of) 0)
;; itt eq; moveq r0, #1; moveq r1, #2
(flags #b0100)
(run-t '(#xBF04 #x2001 #x2102) 'it-t1)
(want "itt eq; moveq r0, #1; moveq r1, #2: ITSTATE after IT" (itstate-of) #x04)
;; it eq, beq: B<c> in a block
(flags #b0100)
(run-t '(#xBF08 #xD000) 'it-t1 2)
(want "it eq, beq: B<c> in a block: unpredictable" (arm-exc *cpu*) +exc-unpredictable+)
;; it eq, it eq: IT in a block
(flags #b0100)
(run-t '(#xBF08 #xBF08) 'it-t1 2)
(want "it eq, it eq: IT in a block: unpredictable" (arm-exc *cpu*) +exc-unpredictable+)
;; it eq, bkpt #0: BKPT in a block whose condition fails
(flags 0)
(run-t '(#xBF08 #xBE00) 'it-t1 2)
(want "it eq, bkpt #0: BKPT in a block whose condition fails: BKPT whatever the condition" (arm-exc *cpu*) +exc-breakpoint+)

(dolist (set '(a32 t32 t16))
  (format t "~D ~A encodings, ~D with semantics~%"
          (count-if (lambda (e) (and (eq (third e) set) (fourth e))) (a32-encodings)) set (length (isa-insns (find-isa set)))))
(format t "~:[FAIL~;PASS~]~%" (= *fails* 0))
