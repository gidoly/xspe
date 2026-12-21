;; AArch32's exclusives, acquire and release accesses, barriers and CP15's
;; registers at EL0 (src/isa/a32/sync.lisp), on the a57 model; tdefs.lisp
;; says how the cases are made.
(in-package :isa.a32)

;;; ---- the exclusives
(setr 1 #x2000) (wmem #x2000 #x11223344)
;; ldrex r0, [r1]
(run #xE1910F9F 'ldrex-a1)
(want "ldrex r0, [r1]: r0" (rr 0) #x11223344)
(want "  the monitor armed" (arm-excl-on *cpu*) 1)
;; strex r2, r3, [r1]
(setr 3 #xAABBCCDD)
(run #xE1812F93 'strex-a1)
(want "strex r2, r3, [r1]: r2 = 0, stored" (rr 2) 0)
(want "  the word" (rmem #x2000) #xAABBCCDD)
(want "  the monitor cleared" (arm-excl-on *cpu*) 0)
;; strex r2, r3, [r1] again: the monitor is clear
(setr 3 #x01020304)
(run #xE1812F93 'strex-a1)
(want "strex r2, r3, [r1] unarmed: r2 = 1" (rr 2) 1)
(want "  the word kept" (rmem #x2000) #xAABBCCDD)
;; ldrexb r4, [r1]; strexb r2, r3, [r1]
(run #xE1D14F9F 'ldrexb-a1)
(want "ldrexb r4, [r1]: r4" (rr 4) #xDD)
(setr 3 #x12345655)
(run #xE1C12F93 'strexb-a1)
(want "strexb r2, r3, [r1]: r2 = 0" (rr 2) 0)
(want "  the byte" (rmem #x2000) #xAABBCC55)
;; ldrexh r4, [r1]; clrex; strexh r2, r3, [r1]
(run #xE1F14F9F 'ldrexh-a1)
(want "ldrexh r4, [r1]: r4" (rr 4) #xCC55)
(run #xF57FF01F 'clrex-a1)
(run #xE1E12F93 'strexh-a1)
(want "clrex; strexh r2, r3, [r1]: r2 = 1" (rr 2) 1)
(want "  the word kept" (rmem #x2000) #xAABBCC55)
;; ldrex r0, [r1]; another writer; strex r2, r3, [r1]: the value changed
(run #xE1910F9F 'ldrex-a1)
(wmem #x2000 #x99999999)
(run #xE1812F93 'strex-a1)
(want "ldrex, a store by another, strex: r2 = 1" (rr 2) 1)
(want "  the other's word kept" (rmem #x2000) #x99999999)
;; ldrex r0, [r1]; strexb r2, r3, [r1]: a narrower store into the armed word
(run #xE1910F9F 'ldrex-a1)
(run #xE1C12F93 'strexb-a1)
(want "ldrex; strexb r2, r3, [r1]: r2 = 0" (rr 2) 0)
(want "  the byte" (rmem #x2000) #x99999955)
;; ldrexb r4, [r1]; strex r2, r3, [r1]: a wider store
(run #xE1D14F9F 'ldrexb-a1)
(run #xE1812F93 'strex-a1)
(want "ldrexb; strex r2, r3, [r1]: r2 = 1" (rr 2) 1)
;; ldrexh r4, [r1] at 0x2001: not aligned
(setr 1 #x2001)
(run #xE1F14F9F 'ldrexh-a1)
(want "ldrexh r4, [r1] at 0x2001: alignment" (exc) +exc-alignment+)
(setr 1 #x2000)
;; ldrexd r4, r5, [r1]; strexd r2, r6, r7, [r1]
(wmem #x2000 #x11111111) (wmem #x2004 #x22222222)
(run #xE1B14F9F 'ldrexd-a1)
(want "ldrexd r4, r5, [r1]: r4" (rr 4) #x11111111)
(want "  r5" (rr 5) #x22222222)
(setr 6 #x33333333) (setr 7 #x44444444)
(run #xE1A12F96 'strexd-a1)
(want "strexd r2, r6, r7, [r1]: r2 = 0" (rr 2) 0)
(want "  the low word" (rmem #x2000) #x33333333)
(want "  the high word" (rmem #x2004) #x44444444)
;; ldrexd r4, r5, [r1] at 0x2004: aligned to 4, not 8
(setr 1 #x2004)
(run #xE1B14F9F 'ldrexd-a1)
(want "ldrexd r4, r5, [r1] at 0x2004: alignment" (exc) +exc-alignment+)
(setr 1 #x2000)
;; ldrexd r5, r6, [r1] (fields): Rt odd
(run #xE1B15F9F 'ldrexd-a1)
(want "ldrexd with Rt 5: unpredictable" (exc) +exc-unpredictable+)
;; strex r1, r3, [r1] (fields): Rd is Rn
(run #xE1811F93 'strex-a1)
(want "strex r1, r3, [r1]: unpredictable" (exc) +exc-unpredictable+)
;; ldrexne r0, [r1] with Z set: the condition fails, the monitor stays clear
(arm-clear-exclusive *cpu*) (flags #b0100)
(run #x11910F9F 'ldrex-a1)
(want "ldrexne r0, [r1], Z: the monitor stays clear" (arm-excl-on *cpu*) 0)
(flags 0)

;;; ---- the acquire and release forms (ARMv8)
(wmem #x2000 #x5A5A5A5A)
;; lda r0, [r1]
(run #xE1910C9F 'lda-a1)
(want "lda r0, [r1]: r0" (rr 0) #x5A5A5A5A)
;; stl r3, [r1]
(setr 3 #x0BADF00D)
(run #xE181FC93 'stl-a1)
(want "stl r3, [r1]: the word" (rmem #x2000) #x0BADF00D)
;; ldaex r0, [r1]; stlex r2, r3, [r1]
(run #xE1910E9F 'ldaex-a1)
(setr 3 #xFEEDFACE)
(run #xE1812E93 'stlex-a1)
(want "ldaex; stlex r2, r3, [r1]: r2 = 0" (rr 2) 0)
(want "  the word" (rmem #x2000) #xFEEDFACE)
;; lda r0, [r1] at 0x2002: an ordered access must be aligned
(setr 1 #x2002)
(run #xE1910C9F 'lda-a1)
(want "lda r0, [r1] at 0x2002: alignment" (exc) +exc-alignment+)
(setr 1 #x2000)

;;; ---- the barriers
;; dmb ish, dsb sy, isb sy: no effect but the next instruction
(run #xF57FF05B 'dmb-a1)
(want "dmb ish: the pc" (arm-pc *cpu*) (+ +p+ 4))
(run #xF57FF04F 'dsb-a1)
(want "dsb sy: the pc" (arm-pc *cpu*) (+ +p+ 4))
(run #xF57FF06F 'isb-a1)
(want "isb sy: the pc" (arm-pc *cpu*) (+ +p+ 4))

;;; ---- CP15 at EL0
(setf (arm-tpidruro *cpu*) #xCAFE0000)
;; mrc p15, 0, r0, c13, c0, 3: TPIDRURO
(run #xEE1D0F70 'mrc-a1)
(want "mrc p15, 0, r0, c13, c0, 3: TPIDRURO" (rr 0) #xCAFE0000)
;; mcr p15, 0, r1, c13, c0, 2; mrc p15, 0, r0, c13, c0, 2: TPIDRURW
(setr 1 #x12345678)
(run #xEE0D1F50 'mcr-a1)
(want "mcr p15, 0, r1, c13, c0, 2: TPIDRURW" (arm-tpidrurw *cpu*) #x12345678)
(setr 0 0)
(run #xEE1D0F50 'mrc-a1)
(want "mrc p15, 0, r0, c13, c0, 2: r0" (rr 0) #x12345678)
;; mcr p15, 0, r1, c13, c0, 3: TPIDRURO is read only at EL0
(run #xEE0D1F70 'mcr-a1)
(want "mcr p15, 0, r1, c13, c0, 3: undefined" (exc) +exc-illegal+)
(want "  TPIDRURO kept" (arm-tpidruro *cpu*) #xCAFE0000)
(setr 1 #x2000)
;; mcr p15, 0, r0, c7, c10, 5: CP15DMB
(run #xEE070FBA 'mcr-a1)
(want "mcr p15, 0, r0, c7, c10, 5: CP15DMB" (exc) 0)
;; mrc p15, 0, r0, c1, c0, 0 (SCTLR): undefined at EL0
(run #xEE110F10 'mrc-a1)
(want "mrc p15, 0, r0, c1, c0, 0: undefined" (exc) +exc-illegal+)
;; mrc p15, 0, r0, c14, c0, 0: CNTFRQ, the a57's 19.2 MHz
(run #xEE1E0F10 'mrc-a1)
(want "mrc p15, 0, r0, c14, c0, 0: CNTFRQ" (rr 0) 19200000)
;; mrrc p15, 1, r0, r1, c14: CNTVCT, the reference counter's first read
(setq *reference-a32-counter* 0)
(run #xEC510F1E 'mrrc-a1)
(want "mrrc p15, 1, r0, r1, c14: CNTVCT low" (rr 0) 1)
(want "  high" (rr 1) 0)
(setr 1 #x2000)

;;; ---- T32
(wmem #x2008 #x76543210)
;; ldrex r0, [r1, #8]
(run-t '(#xE851 #x0F02) 'ldrex-t1)
(want "ldrex r0, [r1, #8]: r0" (rr 0) #x76543210)
;; strex r2, r3, [r1, #8]
(setr 3 #x01234567)
(run-t '(#xE841 #x3202) 'strex-t1)
(want "strex r2, r3, [r1, #8]: r2 = 0" (rr 2) 0)
(want "  the word" (rmem #x2008) #x01234567)
;; ldrexd r4, r5, [r1]; strexd r2, r6, r7, [r1]
(wmem #x2000 #xA0A0A0A0) (wmem #x2004 #xB0B0B0B0)
(run-t '(#xE8D1 #x457F) 'ldrexd-t1)
(want "ldrexd r4, r5, [r1]: r4" (rr 4) #xA0A0A0A0)
(want "  r5" (rr 5) #xB0B0B0B0)
(run-t '(#xE8C1 #x6772) 'strexd-t1)
(want "strexd r2, r6, r7, [r1]: r2 = 0" (rr 2) 0)
(want "  the high word" (rmem #x2004) #x44444444)
;; ldrexh r4, [r1]; clrex; strexh r2, r3, [r1]
(run-t '(#xE8D1 #x4F5F) 'ldrexh-t1)
(run-t '(#xF3BF #x8F2F) 'clrex-t1)
(run-t '(#xE8C1 #x3F52) 'strexh-t1)
(want "ldrexh; clrex; strexh r2, r3, [r1]: r2 = 1" (rr 2) 1)
;; dmb ish; isb sy
(run-t '(#xF3BF #x8F5B) 'dmb-t1)
(want "dmb ish: the pc" (arm-pc *cpu*) (+ +p+ 4))
(run-t '(#xF3BF #x8F6F) 'isb-t1)
(want "isb sy: the pc" (arm-pc *cpu*) (+ +p+ 4))
;; mrc p15, 0, r0, c13, c0, 3
(run-t '(#xEE1D #x0F70) 'mrc-t1)
(want "mrc p15, 0, r0, c13, c0, 3: TPIDRURO" (rr 0) #xCAFE0000)
;; lda r0, [r1]; stl r3, [r1]
(run-t '(#xE8C1 #x3FAF) 'stl-t1)
(run-t '(#xE8D1 #x0FAF) 'lda-t1)
(want "stl r3, [r1]; lda r0, [r1]: r0" (rr 0) #x01234567)

(finish)
