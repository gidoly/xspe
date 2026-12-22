;;;; coldboot_smp4_a64_neon_permute_fp_convert_slice267.lisp - Slice 267:
;;;;   Live 4-Core SMP BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t
;;;;   AArch64 NEON Permute/Table Lookup + FP<->Int Conversions + Horizontal Reductions
;;;;   1) Enable CPTR_EL3=0, CPTR_EL2=0, CPACR_EL1=#x00300000 (FPEN=11).
;;;;   2) On all 4 cores in EL1h (distinct per-core seeded inputs; outputs at
;;;;      +shared+ + #x400 + core_id * #x100, ADDV scalar at +shared+ + #x080 + core_id * 4):
;;;;      - TBL (1-reg and 2-reg 16B with out-of-range zeroing) and TBX (preserve dst)
;;;;      - EXT (16B, imm4=5), ZIP1/ZIP2/UZP1/UZP2/TRN1/TRN2 (4S and 8H)
;;;;      - DUP (GPR->4S, GPR->16B, elt->4S), INS (GPR->lane, elt->elt), UMOV/SMOV (B/H)
;;;;      - SCVTF.4S, UCVTF.4S, FCVTZS.4S, FCVTZU.4S, FCVTNS.4S, FCVTMS.4S, FCVTPS.4S
;;;;      - FADDP.4S, ADDP.4S, ADDV.4S, SMAXV.4S, SMINV.4S, UMAXV.4S, UMINV.4S
;;;;   3) Clean EL0t SVC #0x7F completion, PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2670000,
;;;;      zero unexpected faults, zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-neon-permute-fp-convert-slice267
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-neon-permute-fp-convert-slice267)

(defvar *fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

;; Hardware / SoC physical addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)

;; TZRAM layout (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +data-base+     #x80022000) ; 4 cores x #x100 per-core inputs

;; EL2 / EL0 layout
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050A00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Control register & protocol constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2670004)
(defconstant +done-mark+     #xD2670000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+      #x000)
(defconstant +mb-el2-cur+      #x010)
(defconstant +mb-el1-cur+      #x020)
(defconstant +mb-el0-spsr+     #x030)
(defconstant +mb-done-esr+     #x040)
(defconstant +mb-cpacr-el1+    #x050)
(defconstant +mb-svc-done-cnt+ #x060) ; scalar
(defconstant +mb-done-flag+    #x064) ; scalar
(defconstant +mb-unexp-cnt+    #x068) ; scalar
(defconstant +mb-unexp-esr+    #x06C) ; scalar
(defconstant +mb-unexp-el+     #x070) ; scalar
(defconstant +mb-addv-4s+      #x080) ; 4 cores x 4 bytes

;; Per-core input offsets (+data-base+ + core_id * #x100)
(defconstant +in-v0+           #x00) ; 16B
(defconstant +in-v1+           #x10) ; 16B
(defconstant +in-idx1+         #x20) ; 16B (indices 0..23 -> out-of-range >=16)
(defconstant +in-idx2+         #x30) ; 16B (indices 0..39 -> out-of-range >=32)
(defconstant +in-tbx-dst+      #x40) ; 16B
(defconstant +in-vmov+         #x50) ; 16B (byte[3] >= #x80, half[2] >= #x8000)
(defconstant +in-si+           #x60) ; 16B (signed 4S for SCVTF)
(defconstant +in-ui+           #x70) ; 16B (unsigned 4S for UCVTF)
(defconstant +in-fp-a+         #x80) ; 16B (fp32 4S for FCVT* & FADDP)
(defconstant +in-fp-b+         #x90) ; 16B (fp32 4S for FADDP)
(defconstant +in-red+          #xA0) ; 16B (mixed signed/unsigned 4S for S/U MAXV/MINV)
(defconstant +in-dup-w+        #xB0) ; 4B (GPR for DUP.4S / DUP.16B)
(defconstant +in-ins-w+        #xB4) ; 4B (GPR for INS.S[1])

;; Per-core output offsets (+res-base+ + core_id * #x100)
(defconstant +out-tbl1+        #x00) ; 16B
(defconstant +out-tbl2+        #x10) ; 16B
(defconstant +out-tbx1+        #x20) ; 16B
(defconstant +out-ext5+        #x30) ; 16B
(defconstant +out-perm4s+      #x40) ; 16B digest (ZIP1/ZIP2/UZP1/UZP2/TRN1/TRN2 .4S)
(defconstant +out-perm8h+      #x50) ; 16B digest (ZIP1/ZIP2/UZP1/UZP2/TRN1/TRN2 .8H)
(defconstant +out-dup-ins+     #x60) ; 16B (DUP.4S + INS.S[1] GPR + INS.S[3] elt)
(defconstant +out-dup-b-elt+   #x70) ; 16B digest (DUP.16B + DUP.4S elt)
(defconstant +out-umov-smov+   #x80) ; 16B (umov.b[3], smov.b[3], umov.h[2], smov.h[2])
(defconstant +out-scvtf+       #x90) ; 16B
(defconstant +out-ucvtf+       #xA0) ; 16B
(defconstant +out-fcvtz+       #xB0) ; 16B digest (FCVTZS.4S, FCVTZU.4S)
(defconstant +out-fcvtnmp+     #xC0) ; 16B digest (FCVTNS.4S, FCVTMS.4S, FCVTPS.4S)
(defconstant +out-faddp+       #xD0) ; 16B
(defconstant +out-addp+        #xE0) ; 16B
(defconstant +out-red+         #xF0) ; 16B (SMAXV, SMINV, UMAXV, UMINV)

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun put-u32s (base vals)
  (let ((off 0))
    (dolist (v vals)
      (w32 (+ base off) v)
      (incf off 4))))
(defun put-bytes-as-u32s (base bytes)
  (loop for i from 0 below (length bytes) by 4
        for w = (logior (nth i bytes)
                        (ash (nth (+ i 1) bytes) 8)
                        (ash (nth (+ i 2) bytes) 16)
                        (ash (nth (+ i 3) bytes) 24))
        do (w32 (+ base i) w)))
(defun read-vec4 (base)
  (list (r32 base) (r32 (+ base 4)) (r32 (+ base 8)) (r32 (+ base 12))))

;; ARM7TDMI self-branch
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 core encoders
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-lsr-x-imm (rd rn sh)   (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))

;; AdvSIMD Permute / Table / FP-Convert / Reduction encoders (verified vs gen/enc.lisp)
(defun a64-ldr-q (rt rn off)      (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)      (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-eor-v16b (rd rn rm)    (logior #x6E201C00 (ash rm 16) (ash rn 5) rd))
(defun a64-add-v4s (rd rn rm)     (logior #x4EA08400 (ash rm 16) (ash rn 5) rd))

(defun a64-tbl-16b (rd rn rm nregs)
  (logior #x4E000000 (ash rm 16) (ash (logand (1- nregs) 3) 13) (ash rn 5) rd))
(defun a64-tbx-16b (rd rn rm nregs)
  (logior #x4E001000 (ash rm 16) (ash (logand (1- nregs) 3) 13) (ash rn 5) rd))
(defun a64-ext-16b (rd rn rm imm4)
  (logior #x6E000000 (ash rm 16) (ash (logand imm4 #xF) 11) (ash rn 5) rd))

(defun a64-zip1 (rd rn rm sz)     (logior #x4E003800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-zip2 (rd rn rm sz)     (logior #x4E007800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-uzp1 (rd rn rm sz)     (logior #x4E001800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-uzp2 (rd rn rm sz)     (logior #x4E005800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-trn1 (rd rn rm sz)     (logior #x4E002800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-trn2 (rd rn rm sz)     (logior #x4E006800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))

(defun a64-dup-gen-16b (rd rn imm5)
  (logior #x4E000C00 (ash (logand imm5 #x1F) 16) (ash rn 5) rd))
(defun a64-dup-elt-16b (rd rn imm5)
  (logior #x4E000400 (ash (logand imm5 #x1F) 16) (ash rn 5) rd))
(defun a64-ins-gen (rd rn imm5)
  (logior #x4E001C00 (ash (logand imm5 #x1F) 16) (ash rn 5) rd))
(defun a64-ins-elt (rd rn imm5 imm4)
  (logior #x6E000400 (ash (logand imm5 #x1F) 16) (ash (logand imm4 #xF) 11) (ash rn 5) rd))
(defun a64-umov-w (rd rn imm5)
  (logior #x0E003C00 (ash (logand imm5 #x1F) 16) (ash rn 5) rd))
(defun a64-smov-w (rd rn imm5)
  (logior #x0E002C00 (ash (logand imm5 #x1F) 16) (ash rn 5) rd))

(defun a64-scvtf-4s (rd rn)       (logior #x4E21D800 (ash rn 5) rd))
(defun a64-ucvtf-4s (rd rn)       (logior #x6E21D800 (ash rn 5) rd))
(defun a64-fcvtzs-4s (rd rn)      (logior #x4EA1B800 (ash rn 5) rd))
(defun a64-fcvtzu-4s (rd rn)      (logior #x6EA1B800 (ash rn 5) rd))
(defun a64-fcvtns-4s (rd rn)      (logior #x4E21A800 (ash rn 5) rd))
(defun a64-fcvtms-4s (rd rn)      (logior #x4E21B800 (ash rn 5) rd))
(defun a64-fcvtps-4s (rd rn)      (logior #x4EA1A800 (ash rn 5) rd))

(defun a64-faddp-4s (rd rn rm)    (logior #x6E20D400 (ash rm 16) (ash rn 5) rd))
(defun a64-addp-4s (rd rn rm)     (logior #x4EA0BC00 (ash rm 16) (ash rn 5) rd))
(defun a64-addv-4s (rd rn)        (logior #x4EB1B800 (ash rn 5) rd))
(defun a64-smaxv-4s (rd rn)       (logior #x4EB0A800 (ash rn 5) rd))
(defun a64-sminv-4s (rd rn)       (logior #x4EB1A800 (ash rn 5) rd))
(defun a64-umaxv-4s (rd rn)       (logior #x6EB0A800 (ash rn 5) rd))
(defun a64-uminv-4s (rd rn)       (logior #x6EB1A800 (ash rn 5) rd))

;; Emitter
(defvar *emit-pc* 0)
(defun emit-at (addr) (setq *emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *emit-pc* insn)
  (incf *emit-pc* 4))
(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))
(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *emit-pc*) -2)))))
(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (logior #xE5901000 (logand (* addr-idx 4) #xFFF)))
  (emit (logior #xE5902000 (logand (* val-idx 4) #xFFF)))
  (emit #xE5812000))
(defun put-bpmp-lits (vals)
  (let ((addr +iram-lit+))
    (dolist (v vals)
      (w32 addr v)
      (incf addr 4))))
(defun emit-vec-branch (base off target)
  (let ((va (+ base off)))
    (w32 va (a64-b (ash (- target va) -2)))))
(defun emit-unexp-handler (addr el-tag)
  (emit-at addr)
  (emit-imm32 24 +shared+)
  (emit-imm32 26 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 26 27 28)
  (emit (a64-mrs 3 el-tag 5 2 0 25))
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit-imm32 25 el-tag)
  (emit (a64-strw 25 24 +mb-unexp-el+))
  (emit (a64-b 0)))

;; Seed distinct per-core inputs (4 cores x #x100)
(defun seed-inputs ()
  (let ((fp-a-tbl '((#x40200000 #xC0200000 #x3FE00000 #xBFA00000)   ;  2.5, -2.5, 1.75, -1.25
                    (#x40600000 #xC0600000 #x40300000 #xC0100000)   ;  3.5, -3.5, 2.75, -2.25
                    (#x40900000 #xC0900000 #x40700000 #xC0500000)   ;  4.5, -4.5, 3.75, -3.25
                    (#x40B00000 #xC0B00000 #x40980000 #xC0880000))) ;  5.5, -5.5, 4.75, -4.25
        (fp-b-tbl '((#x3FA00000 #x40300000 #xBF000000 #x40900000)   ;  1.25, 2.75, -0.5, 4.5
                    (#x40100000 #x40300000 #xBF000000 #x40B00000)   ;  2.25, 2.75, -0.5, 5.5
                    (#x40500000 #x40300000 #xBF000000 #x40D00000)   ;  3.25, 2.75, -0.5, 6.5
                    (#x40880000 #x40300000 #xBF000000 #x40F00000)))) ;  4.25, 2.75, -0.5, 7.5
    (dotimes (c 4)
      (let ((base (+ +data-base+ (* c #x100))))
        (put-u32s (+ base +in-v0+)
                  (list (logand (+ #x10203040 (* c #x01010101)) #xFFFFFFFF)
                        (logand (logxor #x55667788 (* c #x11002200)) #xFFFFFFFF)
                        (logand (+ #x9AABBCCD (* c #x00100101)) #xFFFFFFFF)
                        (logand (logxor #xDDEEFF00 (* c #x03050709)) #xFFFFFFFF)))
        (put-u32s (+ base +in-v1+)
                  (list (logand (+ #x01020304 (* c #x02020202)) #xFFFFFFFF)
                        (logand (+ #xA1B2C3D4 (* c #x01000100)) #xFFFFFFFF)
                        (logand (logxor #xF0E0D0C0 (* c #x01030507)) #xFFFFFFFF)
                        (logand (+ #x78563412 (* c #x10203040)) #xFFFFFFFF)))
        (put-bytes-as-u32s (+ base +in-idx1+)
                           (loop for i from 0 below 16 collect (logand (+ (* i 3) c) #x17)))
        (put-bytes-as-u32s (+ base +in-idx2+)
                           (loop for i from 0 below 16 collect (mod (+ (* i 5) c) 40)))
        (put-bytes-as-u32s (+ base +in-tbx-dst+)
                           (loop for i from 0 below 16 collect (logand (+ #xC0 i (* c 7)) #xFF)))
        (put-u32s (+ base +in-vmov+)
                  (list (logior #x00112233 (ash (+ #xB0 c) 24))
                        (+ #xE120 c)
                        #x44556677
                        #x8899AABB))
        (put-u32s (+ base +in-si+)
                  (list (logand (- -7 c) #xFFFFFFFF)
                        0
                        (+ 12 c)
                        (logand (- -100 c) #xFFFFFFFF)))
        (put-u32s (+ base +in-ui+)
                  (list #x80000000 (+ 100 c) 0 (+ 250000 c)))
        (put-u32s (+ base +in-fp-a+) (nth c fp-a-tbl))
        (put-u32s (+ base +in-fp-b+) (nth c fp-b-tbl))
        (put-u32s (+ base +in-red+)
                  (list (logand (- -10 c) #xFFFFFFFF)
                        (+ 55 (* c 3))
                        (+ #x80000100 c)
                        (+ 7 c)))
        (w32 (+ base +in-dup-w+) (logand (+ #x13579BDF (* c #x01010101)) #xFFFFFFFF))
        (w32 (+ base +in-ins-w+) (logand (logxor #xCAFEBABE (* c #x1111)) #xFFFFFFFF))))))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE
                       #x100                            ; 5: CRAIL (0)
                       #x10F                            ; 6: C0NC (15)
                       #x10E                            ; 7: CE0 (14)
                       (+ +sb+ #x30)                    ; 8: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 9: TZRAM | 1
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
  (emit #xE3A00101)
  (emit #xE3800801)
  (emit #xE3800C08)
  (emit-bpmp-store-lit 0 1)
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core CCPLEX EL3
(defun emit-ccplex-el3 ()
  (emit-at +tzram+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))                   ; CurrentEL = 12
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 +scr-el3-ns+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3
  (emit (a64-isb))
  ;; Core 0 wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109) (emit (a64-strw 9 11 0))       ; CE1
    (emit-imm32 9 #x10A) (emit (a64-strw 9 11 0))       ; CE2
    (emit-imm32 9 #x10B) (emit (a64-strw 9 11 0))       ; CE3
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+) (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)       (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+) (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    (patch32 b-sec (a64-b-ne (ash (- *emit-pc* b-sec) -2))))
  ;; Drop EL3 -> NS EL2h
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-unexp-handler +el3-unexp+ 6))

;; Stage 2b: 4-Core NS EL2
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)                                  ; EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 9))
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 2c: 4-Core EL0t (clean SVC #0x7F only; no MPIDR_EL1 read in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 2d: 4-Core EL1h NEON Permute/Table + FP<->Int Convert + Horizontal Reductions
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  ;; Enable FP/SIMD
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))                          ; CPACR_EL1 = #x00300000
  (emit (a64-isb))
  (emit (a64-mrs 3 0 1 0 2 9))
  (emit (a64-strw 9 21 +mb-cpacr-el1+))

  ;; X22 = +res-base+ + core_id * #x100
  (emit-imm32 22 +res-base+)
  (emit (a64-add-x-lsl 22 22 19 8))
  ;; X23 = +data-base+ + core_id * #x100
  (emit-imm32 23 +data-base+)
  (emit (a64-add-x-lsl 23 23 19 8))

  ;; Load per-core vectors
  (emit (a64-ldr-q 0 23 +in-v0+))
  (emit (a64-ldr-q 1 23 +in-v1+))
  (emit (a64-ldr-q 2 23 +in-idx1+))
  (emit (a64-ldr-q 3 23 +in-idx2+))
  (emit (a64-ldr-q 4 23 +in-tbx-dst+))
  (emit (a64-ldr-q 5 23 +in-si+))
  (emit (a64-ldr-q 6 23 +in-ui+))
  (emit (a64-ldr-q 7 23 +in-fp-a+))
  (emit (a64-ldr-q 8 23 +in-fp-b+))
  (emit (a64-ldr-q 9 23 +in-red+))

  ;; 1) TBL (1-reg, 2-reg) & TBX (1-reg) & EXT (imm4=5)
  (emit (a64-tbl-16b 10 0 2 1))                         ; TBL V10.16B, {V0.16B}, V2.16B
  (emit (a64-str-q 10 22 +out-tbl1+))
  (emit (a64-tbl-16b 11 0 3 2))                         ; TBL V11.16B, {V0.16B, V1.16B}, V3.16B
  (emit (a64-str-q 11 22 +out-tbl2+))
  (emit (a64-tbx-16b 4 0 2 1))                          ; TBX V4.16B, {V0.16B}, V2.16B
  (emit (a64-str-q 4 22 +out-tbx1+))
  (emit (a64-ext-16b 12 0 1 5))                         ; EXT V12.16B, V0.16B, V1.16B, #5
  (emit (a64-str-q 12 22 +out-ext5+))

  ;; 2) ZIP1/ZIP2/UZP1/UZP2/TRN1/TRN2 (4S -> order-sensitive digest)
  (emit (a64-eor-v16b 13 13 13))
  (dolist (op (list #'a64-zip1 #'a64-zip2 #'a64-uzp1 #'a64-uzp2 #'a64-trn1 #'a64-trn2))
    (emit (funcall op 14 0 1 2))
    (emit (a64-add-v4s 13 13 13))
    (emit (a64-eor-v16b 13 13 14)))
  (emit (a64-str-q 13 22 +out-perm4s+))

  ;; 3) ZIP1/ZIP2/UZP1/UZP2/TRN1/TRN2 (8H -> order-sensitive digest)
  (emit (a64-eor-v16b 13 13 13))
  (dolist (op (list #'a64-zip1 #'a64-zip2 #'a64-uzp1 #'a64-uzp2 #'a64-trn1 #'a64-trn2))
    (emit (funcall op 14 0 1 1))
    (emit (a64-add-v4s 13 13 13))
    (emit (a64-eor-v16b 13 13 14)))
  (emit (a64-str-q 13 22 +out-perm8h+))

  ;; 4) DUP (GPR->4S, GPR->16B, elt->4S), INS (GPR->lane, elt->elt), UMOV/SMOV (B/H)
  (emit (a64-ldrw 10 23 +in-dup-w+))
  (emit (a64-ldrw 11 23 +in-ins-w+))
  (emit (a64-dup-gen-16b 15 10 #b00100))                ; DUP V15.4S, W10
  (emit (a64-ins-gen 15 11 #b01100))                    ; INS V15.S[1], W11
  (emit (a64-ins-elt 15 1 #b11100 #b0000))              ; INS V15.S[3], V1.S[0]
  (emit (a64-str-q 15 22 +out-dup-ins+))

  (emit (a64-dup-gen-16b 16 10 #b00001))                ; DUP V16.16B, W10
  (emit (a64-dup-elt-16b 17 0 #b10100))                 ; DUP V17.4S, V0.S[2]
  (emit (a64-add-v4s 16 16 16))
  (emit (a64-eor-v16b 16 16 17))
  (emit (a64-str-q 16 22 +out-dup-b-elt+))

  (emit (a64-ldr-q 18 23 +in-vmov+))
  (emit (a64-umov-w 12 18 #b00111))                     ; UMOV W12, V18.B[3]
  (emit (a64-smov-w 13 18 #b00111))                     ; SMOV W13, V18.B[3]
  (emit (a64-umov-w 14 18 #b01010))                     ; UMOV W14, V18.H[2]
  (emit (a64-smov-w 15 18 #b01010))                     ; SMOV W15, V18.H[2]
  (emit (a64-strw 12 22 (+ +out-umov-smov+ 0)))
  (emit (a64-strw 13 22 (+ +out-umov-smov+ 4)))
  (emit (a64-strw 14 22 (+ +out-umov-smov+ 8)))
  (emit (a64-strw 15 22 (+ +out-umov-smov+ 12)))

  ;; 5) Vector FP <-> Int conversions
  (emit (a64-scvtf-4s 19 5))
  (emit (a64-str-q 19 22 +out-scvtf+))
  (emit (a64-ucvtf-4s 20 6))
  (emit (a64-str-q 20 22 +out-ucvtf+))

  (emit (a64-fcvtzs-4s 21 7))
  (emit (a64-fcvtzu-4s 22 7))
  (emit (a64-add-v4s 21 21 21))
  (emit (a64-eor-v16b 21 21 22))
  (emit (a64-str-q 21 22 +out-fcvtz+))

  (emit (a64-fcvtns-4s 23 7))
  (emit (a64-fcvtms-4s 24 7))
  (emit (a64-fcvtps-4s 25 7))
  (emit (a64-add-v4s 23 23 23))
  (emit (a64-eor-v16b 23 23 24))
  (emit (a64-add-v4s 23 23 25))
  (emit (a64-str-q 23 22 +out-fcvtnmp+))

  ;; 6) Horizontal pairwise & across-vector reductions
  (emit (a64-faddp-4s 26 7 8))
  (emit (a64-str-q 26 22 +out-faddp+))
  (emit (a64-addp-4s 27 0 1))
  (emit (a64-str-q 27 22 +out-addp+))

  (emit (a64-addv-4s 28 0))
  (emit (a64-umov-w 12 28 #b00100))
  (emit (a64-strw 12 21 +mb-addv-4s+))

  (emit (a64-smaxv-4s 28 9))
  (emit (a64-umov-w 12 28 #b00100))
  (emit (a64-strw 12 22 (+ +out-red+ 0)))
  (emit (a64-sminv-4s 28 9))
  (emit (a64-umov-w 12 28 #b00100))
  (emit (a64-strw 12 22 (+ +out-red+ 4)))
  (emit (a64-umaxv-4s 28 9))
  (emit (a64-umov-w 12 28 #b00100))
  (emit (a64-strw 12 22 (+ +out-red+ 8)))
  (emit (a64-uminv-4s 28 9))
  (emit (a64-umov-w 12 28 #b00100))
  (emit (a64-strw 12 22 (+ +out-red+ 12)))

  ;; Drop EL1h -> EL0t
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; EL1 Lower-EL AArch64 Sync handler (SVC #0x7F completion)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; safe in EL1
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))
  (emit (a64-mrs 3 0 5 2 0 27))                         ; ESR_EL1
  (emit (a64-lsr-x-imm 28 27 26))                       ; EC
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-unexp *emit-pc*)) (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 28 27 23))
    (emit (a64-cmp-w-imm 28 +svc-imm-done+))
    (let ((b-unexp2 *emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*)) (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2670000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 64)  (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (seed-inputs)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 80000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h with CPACR_EL1 FPEN=11"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-cpacr-el1+ 0)) (r32 (+ +shared+ +mb-cpacr-el1+ 4))
               (r32 (+ +shared+ +mb-cpacr-el1+ 8)) (r32 (+ +shared+ +mb-cpacr-el1+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+))

  ;; 1) TBL (1-reg, 2-reg), TBX (1-reg), EXT (imm4=5)
  (let ((want-tbl1 '((#x30661040 #x00005588 #x30000000 #x77205588)
                     (#x21448831 #x00000055 #x21000000 #x66114155)
                     (#x12423322 #x00000066 #x12420000 #x77883266)
                     (#x88336613 #x00000066 #x88330000 #x00112366)))
        (want-tbl2 '((#xDDAB7740 #x0056D0D4 #xDDAB7740 #x0056D0D4)
                     (#x069A6631 #x0088E3C4 #x069A6631 #x0088E3C4)
                     (#x07127722 #x0000F2B2 #x07127722 #x0000F2B2)
                     (#x08EAD013 #x0000D2A4 #x08EAD013 #x0000D2A4)))
        (want-tbx1 '((#x30661040 #xC7C65588 #x30CAC9C8 #x77205588)
                     (#x21448831 #xCECDCC55 #x21D1D0CF #x66114155)
                     (#x12423322 #xD5D4D366 #x1242D7D6 #x77883266)
                     (#x88336613 #xDCDBDA66 #x8833DEDD #xE4112366)))
        (want-ext5 '((#xCD556677 #x009AABBC #x04DDEEFF #xD4010203)
                     (#xCE446655 #x099ABBBD #x06DEEBF8 #xD4030405)
                     (#xCF776633 #x129ACBBE #x08DBE4F1 #xD4050607)
                     (#xD0666611 #x1B9ADBBF #x0AD4E1EA #xD4070809)))
        (ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ rb +out-tbl1+)) (nth c want-tbl1)))
                  (not (equal (read-vec4 (+ rb +out-tbl2+)) (nth c want-tbl2)))
                  (not (equal (read-vec4 (+ rb +out-tbx1+)) (nth c want-tbx1)))
                  (not (equal (read-vec4 (+ rb +out-ext5+)) (nth c want-ext5))))
          (setq ok nil))))
    (check "4-core NEON TBL (1-reg/2-reg), TBX (dst preserve), and EXT (#5)" ok t))

  ;; 2) ZIP1/ZIP2/UZP1/UZP2/TRN1/TRN2 (4S & 8H) + DUP/INS/UMOV/SMOV
  (let ((want-p4   '((#x0F038FF8 #x2F1DB334 #x144390EA #x4CF2F87A)
                     (#x71291FE2 #x74753C3C #x1B028965 #x14482F0C)
                     (#xF756AF8C #x9EDDB414 #x1A01C3BC #x77065696)
                     (#x897C3E56 #xF0645E3C #xC901560B #x6FC40138)))
        (want-p8   '((#x825E76F0 #x87EE9802 #xF2A8FE19 #xE299144E)
                     (#x486C49EF #xEE42E47A #x29A1F497 #x92BB253D)
                     (#x0722088E #x41B665D2 #x14BAAB2D #x885D76A8)
                     (#xDCD83651 #xF5DA194A #x7F8621BB #xB87FB30B)))
        (want-di   '((#x13579BDF #xCAFEBABE #x13579BDF #x01020304)
                     (#x14589CE0 #xCAFEABAF #x14589CE0 #x03040506)
                     (#x15599DE1 #xCAFE989C #x15599DE1 #x05060708)
                     (#x165A9EE2 #xCAFE898D #x165A9EE2 #x0708090A)))
        (want-dbe  '((#x25140373 #x25140373 #x25140373 #x25140373)
                     (#x5B7A7C0E #x5B7A7C0E #x5B7A7C0E #x5B7A7C0E)
                     (#x59087D0D #x59087D0D #x59087D0D #x59087D0D)
                     (#x5F1E7A14 #x5F1E7A14 #x5F1E7A14 #x5F1E7A14)))
        (want-mov  '((#x000000B0 #xFFFFFFB0 #x0000E120 #xFFFFE120)
                     (#x000000B1 #xFFFFFFB1 #x0000E121 #xFFFFE121)
                     (#x000000B2 #xFFFFFFB2 #x0000E122 #xFFFFE122)
                     (#x000000B3 #xFFFFFFB3 #x0000E123 #xFFFFE123)))
        (ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ rb +out-perm4s+))    (nth c want-p4)))
                  (not (equal (read-vec4 (+ rb +out-perm8h+))    (nth c want-p8)))
                  (not (equal (read-vec4 (+ rb +out-dup-ins+))   (nth c want-di)))
                  (not (equal (read-vec4 (+ rb +out-dup-b-elt+)) (nth c want-dbe)))
                  (not (equal (read-vec4 (+ rb +out-umov-smov+)) (nth c want-mov))))
          (setq ok nil))))
    (check "4-core NEON ZIP/UZP/TRN (4S/8H), DUP/INS, and UMOV/SMOV (B/H)" ok t))

  ;; 3) Vector FP <-> Int conversions & horizontal reductions
  (let ((want-scvtf  '((#xC0E00000 #x00000000 #x41400000 #xC2C80000)
                       (#xC1000000 #x00000000 #x41500000 #xC2CA0000)
                       (#xC1100000 #x00000000 #x41600000 #xC2CC0000)
                       (#xC1200000 #x00000000 #x41700000 #xC2CE0000)))
        (want-ucvtf  '((#x4F000000 #x42C80000 #x00000000 #x48742400)
                       (#x4F000000 #x42CA0000 #x00000000 #x48742440)
                       (#x4F000000 #x42CC0000 #x00000000 #x48742480)
                       (#x4F000000 #x42CE0000 #x00000000 #x487424C0)))
        (want-fcvtz  '((#x00000006 #xFFFFFFFC #x00000003 #xFFFFFFFE)
                       (#x00000005 #xFFFFFFFA #x00000006 #xFFFFFFFC)
                       (#x0000000C #xFFFFFFF8 #x00000005 #xFFFFFFFA)
                       (#x0000000F #xFFFFFFF6 #x0000000C #xFFFFFFF8)))
        (want-fcvtnmp '((#x00000009 #xFFFFFFFF #x00000007 #xFFFFFFFF)
                        (#x0000000F #x00000001 #x00000007 #xFFFFFFFF)
                        (#x00000011 #xFFFFFFFF #x0000000F #x00000003)
                        (#x0000000F #x00000009 #x00000013 #xFFFFFFFF)))
        (want-faddp  '((#x00000000 #x3F000000 #x40800000 #x40800000)
                       (#x00000000 #x3F000000 #x40A00000 #x40A00000)
                       (#x00000000 #x3F000000 #x40C00000 #x40C00000)
                       (#x00000000 #x3F000000 #x40E00000 #x40E00000)))
        (want-addp   '((#x6586A7C8 #x789ABBCD #xA2B4C6D8 #x693704D2)
                       (#x558786C9 #x79A7B5D7 #xA5B6C9DA #x7A5A3A19)
                       (#x898865CA #x76B0AFE1 #xA8B8CCDC #x8B7D6F60)
                       (#x798944CB #x6FBDA9EB #xABBACFDE #x9CA0A4A7)))
        (want-red    '((#x00000037 #x80000100 #xFFFFFFF6 #x00000007)
                       (#x0000003A #x80000101 #xFFFFFFF5 #x00000008)
                       (#x0000003D #x80000102 #xFFFFFFF4 #x00000009)
                       (#x00000040 #x80000103 #xFFFFFFF3 #x0000000A)))
        (want-addv   '(#xDE216395 #xCF2F3CA0 #x003915AB #xE946EEB6))
        (ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ rb +out-scvtf+))   (nth c want-scvtf)))
                  (not (equal (read-vec4 (+ rb +out-ucvtf+))   (nth c want-ucvtf)))
                  (not (equal (read-vec4 (+ rb +out-fcvtz+))   (nth c want-fcvtz)))
                  (not (equal (read-vec4 (+ rb +out-fcvtnmp+)) (nth c want-fcvtnmp)))
                  (not (equal (read-vec4 (+ rb +out-faddp+))   (nth c want-faddp)))
                  (not (equal (read-vec4 (+ rb +out-addp+))    (nth c want-addp)))
                  (not (equal (read-vec4 (+ rb +out-red+))     (nth c want-red)))
                  (/= (r32 (+ +shared+ +mb-addv-4s+ (* c 4))) (nth c want-addv)))
          (setq ok nil))))
    (check "4-core NEON SCVTF/UCVTF/FCVT{Z,N,M,P}S/U and FADDP/ADDP/ADDV/SMAXV/SMINV/UMAXV/UMINV" ok t))

  (check "EL0t SVC #0x7F completion, PMC_SCRATCH3/4 marker, zero faults, no unmapped SoC"
         (list (r32 (+ +shared+ +mb-el0-spsr+ 0)) (r32 (+ +shared+ +mb-el0-spsr+ 4))
               (r32 (+ +shared+ +mb-el0-spsr+ 8)) (r32 (+ +shared+ +mb-el0-spsr+ 12))
               (r32 (+ +shared+ +mb-done-esr+ 0)) (r32 (+ +shared+ +mb-done-esr+ 4))
               (r32 (+ +shared+ +mb-done-esr+ 8)) (r32 (+ +shared+ +mb-done-esr+ 12))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               *soc-unmapped*)
         (list 0 0 0 0
               +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+
               4 1 4 +done-mark+
               0 0 0))

  (when (zerop *fails*)
    (format t "nx_coldboot_smp4_a64_neon_permute_fp_convert_slice267: all passed~%")))

(run-test)
