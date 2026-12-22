;;;; coldboot_smp4_a64_neon_struct_tbl_sat_slice239.lisp - Switch/NX LLE Slice 239:
;;;; Live 4-Core SMP AArch64 AdvSIMD/NEON Structure Loads/Stores, Table Lookup,
;;;; Permutes, Saturating Arithmetic (FPSR.QC), Pairwise/Across-Vector Reductions,
;;;; and Vector FP (FMLA/FMLS/FMAXNM/FMINNM):
;;;;   - Cold-boots all 4 CCPLEX cores from BPMP -> EL3 -> EL2 -> EL1h -> EL0t.
;;;;   - Enables FP/SIMD via CPTR_EL3=0, CPTR_EL2=0, CPACR_EL1.FPEN=3.
;;;;   - Core 0 (EL0t): LD1/ST1 (16B), LD2/ST2 (8H de-interleave & re-interleave),
;;;;     and LD4/ST4 (16B RGBA pixel de-interleave & re-interleave in DRAM).
;;;;   - Core 1 (EL0t): TBL (1-reg & 2-reg), TBX (preserving out-of-range lanes),
;;;;     EXT (16B imm4=5), and REV64 (16B & 4S).
;;;;   - Core 2 (EL0t): ZIP1/ZIP2/UZP1/UZP2/TRN1/TRN2 (4S), ADDP (vector 4S),
;;;;     and ADDV/SMAXV/UMINV (4S across-vector reductions).
;;;;   - Core 3 (EL0t): SQADD/UQADD/SQSUB/UQSUB (4S saturating edges + FPSR.QC
;;;;     sticky bit) and vector FMLA/FMLS/FMAXNM/FMINNM (4S, including qNaN).
;;;;   - Verifies PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2390000, zero unexpected faults,
;;;;     and zero unmapped SoC accesses.
;;;;
;;;; Note: Never reads MPIDR_EL1 from EL0 (core ID is passed in X19 from EL3).
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-coldboot-smp4-a64-neon-struct-tbl-sat-slice239
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-a64-neon-struct-tbl-sat-slice239)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn (format t "FAIL ~a: got ~s want ~s~%" label got want) (fail))))

;; Hardware addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)

;; TZRAM (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +sp3-base+      #x7C013000) ; 4 cores: #x7C013000..#x7C016000

;; DRAM (EL1h, EL2h, EL0t, shared mailbox, NEON inputs/outputs)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el1h+ #x80014800)
(defconstant +el1-sync-el0t+ #x80014900)
(defconstant +el1-unexp+     #x80014D00)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000)
(defconstant +data-base+     #x80021000) ; NEON input vectors
(defconstant +out-base+      #x80022000) ; NEON output buffers
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Input table offsets from +data-base+
(defconstant +in-ld1+        #x000) ; 16 bytes (Core 0)
(defconstant +in-ld2+        #x010) ; 32 bytes (Core 0, 8 halfword pairs)
(defconstant +in-rgba+       #x040) ; 64 bytes (Core 0, 16 RGBA pixels)
(defconstant +in-tbl0+       #x080) ; 16 bytes (Core 1)
(defconstant +in-tbl1+       #x090) ; 16 bytes (Core 1)
(defconstant +in-idx1+       #x0A0) ; 16 bytes (Core 1)
(defconstant +in-idx2+       #x0B0) ; 16 bytes (Core 1)
(defconstant +in-tbx-seed+   #x0C0) ; 16 bytes (Core 1)
(defconstant +in-perm-a+     #x0E0) ; 16 bytes (Core 2)
(defconstant +in-perm-b+     #x0F0) ; 16 bytes (Core 2)
(defconstant +in-red-s+      #x100) ; 16 bytes (Core 2, signed 4S)
(defconstant +in-red-u+      #x110) ; 16 bytes (Core 2, unsigned 4S)
(defconstant +in-sqadd-a+    #x120) ; 16 bytes (Core 3)
(defconstant +in-sqadd-b+    #x130) ; 16 bytes (Core 3)
(defconstant +in-uqadd-a+    #x140) ; 16 bytes (Core 3)
(defconstant +in-uqadd-b+    #x150) ; 16 bytes (Core 3)
(defconstant +in-sqsub-a+    #x160) ; 16 bytes (Core 3)
(defconstant +in-sqsub-b+    #x170) ; 16 bytes (Core 3)
(defconstant +in-uqsub-a+    #x180) ; 16 bytes (Core 3)
(defconstant +in-uqsub-b+    #x190) ; 16 bytes (Core 3)
(defconstant +in-fp-c+       #x1A0) ; 16 bytes (Core 3)
(defconstant +in-fp-x+       #x1B0) ; 16 bytes (Core 3)
(defconstant +in-fp-y+       #x1C0) ; 16 bytes (Core 3)
(defconstant +in-fp-na+      #x1D0) ; 16 bytes (Core 3)
(defconstant +in-fp-nb+      #x1E0) ; 16 bytes (Core 3)

;; Output buffer offsets from +out-base+
(defconstant +out-ld1+       #x000) ; 16 bytes (Core 0)
(defconstant +out-ld2-v2+    #x010) ; 16 bytes (Core 0)
(defconstant +out-ld2-v3+    #x020) ; 16 bytes (Core 0)
(defconstant +out-st2+       #x030) ; 32 bytes (Core 0)
(defconstant +out-rgba-r+    #x050) ; 16 bytes (Core 0)
(defconstant +out-rgba-g+    #x060) ; 16 bytes (Core 0)
(defconstant +out-rgba-b+    #x070) ; 16 bytes (Core 0)
(defconstant +out-rgba-a+    #x080) ; 16 bytes (Core 0)
(defconstant +out-st4+       #x090) ; 64 bytes (Core 0)
(defconstant +out-tbl1+      #x0D0) ; 16 bytes (Core 1)
(defconstant +out-tbl2+      #x0E0) ; 16 bytes (Core 1)
(defconstant +out-tbx1+      #x0F0) ; 16 bytes (Core 1)
(defconstant +out-ext5+      #x100) ; 16 bytes (Core 1)
(defconstant +out-rev64-b+   #x110) ; 16 bytes (Core 1)
(defconstant +out-rev64-s+   #x120) ; 16 bytes (Core 1)
(defconstant +out-zip1+      #x130) ; 16 bytes (Core 2)
(defconstant +out-zip2+      #x140) ; 16 bytes (Core 2)
(defconstant +out-uzp1+      #x150) ; 16 bytes (Core 2)
(defconstant +out-uzp2+      #x160) ; 16 bytes (Core 2)
(defconstant +out-trn1+      #x170) ; 16 bytes (Core 2)
(defconstant +out-trn2+      #x180) ; 16 bytes (Core 2)
(defconstant +out-addp+      #x190) ; 16 bytes (Core 2)
(defconstant +out-addv+      #x1A0) ; 4 bytes  (Core 2)
(defconstant +out-smaxv+     #x1A4) ; 4 bytes  (Core 2)
(defconstant +out-uminv+     #x1A8) ; 4 bytes  (Core 2)
(defconstant +out-sqadd+     #x1B0) ; 16 bytes (Core 3)
(defconstant +out-uqadd+     #x1C0) ; 16 bytes (Core 3)
(defconstant +out-sqsub+     #x1D0) ; 16 bytes (Core 3)
(defconstant +out-uqsub+     #x1E0) ; 16 bytes (Core 3)
(defconstant +out-fmla+      #x1F0) ; 16 bytes (Core 3)
(defconstant +out-fmls+      #x200) ; 16 bytes (Core 3)
(defconstant +out-fmaxnm+    #x210) ; 16 bytes (Core 3)
(defconstant +out-fminnm+    #x220) ; 16 bytes (Core 3)

;; Boot & completion constants
(defconstant +scr-el3-init+  #x501)      ; RW(10) | HCE(8) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2390004)
(defconstant +done-mark+     #xD2390000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, imm16=0x07F
(defconstant +fpsr-qc-bit+   #x08000000) ; FPSR.QC (bit 27)

;; Mailbox offsets from +shared+
(defconstant +mb-el3-cur+      #x000) ; 4 words
(defconstant +mb-el2-cur+      #x010) ; 4 words
(defconstant +mb-el1-cur+      #x020) ; 4 words
(defconstant +mb-el0-seen+     #x030) ; 4 words
(defconstant +mb-el0-spsr+     #x040) ; 4 words
(defconstant +mb-done-esr+     #x050) ; 4 words
(defconstant +mb-c0-done+      #x060)
(defconstant +mb-c1-done+      #x064)
(defconstant +mb-c2-done+      #x068)
(defconstant +mb-c3-done+      #x06C)
(defconstant +mb-c3-fpsr-pre+  #x070)
(defconstant +mb-c3-fpsr-post+ #x074)
(defconstant +mb-svc-done-cnt+ #x1D0)
(defconstant +mb-done-flag+    #x1D4)
(defconstant +mb-unexp-cnt+    #x1D8)
(defconstant +mb-unexp-esr+    #x1DC)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun put-words (base words)
  (let ((off 0))
    (declare (type u64 base) (type u32 off))
    (dolist (w words)
      (w32 (+ base off) w)
      (setq off (+ off 4)))))

;; ARM7TDMI encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 scalar & system encoders
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-x (rd rn sh)       (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

;; AArch64 AdvSIMD/NEON encoders (verified against src/isa/arm/a64/gen/enc.lisp)
(defun a64-ldr-q (rt rn off)      (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)      (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-s (rt rn off)      (logior #xBD000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-orr-v16b (rd rn rm)    (logior #x4EA01C00 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-v16b (rd rn)       (a64-orr-v16b rd rn rn))

(defun a64-ld1-16b (rt rn)        (logior #x4C407000 (ash rn 5) rt))
(defun a64-st1-16b (rt rn)        (logior #x4C007000 (ash rn 5) rt))
(defun a64-ld2-8h (rt rn)         (logior #x4C408400 (ash rn 5) rt))
(defun a64-st2-8h (rt rn)         (logior #x4C008400 (ash rn 5) rt))
(defun a64-ld4-16b (rt rn)        (logior #x4C400000 (ash rn 5) rt))
(defun a64-st4-16b (rt rn)        (logior #x4C000000 (ash rn 5) rt))

(defun a64-tbl-16b (rd rn rm len) (logior #x4E000000 (ash rm 16) (ash (logand len 3) 13) (ash rn 5) rd))
(defun a64-tbx-16b (rd rn rm len) (logior #x4E001000 (ash rm 16) (ash (logand len 3) 13) (ash rn 5) rd))
(defun a64-ext-16b (rd rn rm im4) (logior #x6E000000 (ash rm 16) (ash (logand im4 15) 11) (ash rn 5) rd))
(defun a64-rev64-v (rd rn sz)     (logior #x4E200800 (ash (logand sz 3) 22) (ash rn 5) rd))

(defun a64-zip1-4s (rd rn rm)     (logior #x4E803800 (ash rm 16) (ash rn 5) rd))
(defun a64-zip2-4s (rd rn rm)     (logior #x4E807800 (ash rm 16) (ash rn 5) rd))
(defun a64-uzp1-4s (rd rn rm)     (logior #x4E801800 (ash rm 16) (ash rn 5) rd))
(defun a64-uzp2-4s (rd rn rm)     (logior #x4E805800 (ash rm 16) (ash rn 5) rd))
(defun a64-trn1-4s (rd rn rm)     (logior #x4E802800 (ash rm 16) (ash rn 5) rd))
(defun a64-trn2-4s (rd rn rm)     (logior #x4E806800 (ash rm 16) (ash rn 5) rd))

(defun a64-addp-4s (rd rn rm)     (logior #x4EA0BC00 (ash rm 16) (ash rn 5) rd))
(defun a64-addv-4s (rd rn)        (logior #x4EB1B800 (ash rn 5) rd))
(defun a64-smaxv-4s (rd rn)       (logior #x4EB0A800 (ash rn 5) rd))
(defun a64-uminv-4s (rd rn)       (logior #x6EB1A800 (ash rn 5) rd))

(defun a64-sqadd-4s (rd rn rm)    (logior #x4EA00C00 (ash rm 16) (ash rn 5) rd))
(defun a64-uqadd-4s (rd rn rm)    (logior #x6EA00C00 (ash rm 16) (ash rn 5) rd))
(defun a64-sqsub-4s (rd rn rm)    (logior #x4EA02C00 (ash rm 16) (ash rn 5) rd))
(defun a64-uqsub-4s (rd rn rm)    (logior #x6EA02C00 (ash rm 16) (ash rn 5) rd))

(defun a64-fmla-4s (rd rn rm)     (logior #x4E20CC00 (ash rm 16) (ash rn 5) rd))
(defun a64-fmls-4s (rd rn rm)     (logior #x4EA0CC00 (ash rm 16) (ash rn 5) rd))
(defun a64-fmaxnm-4s (rd rn rm)   (logior #x4E20C400 (ash rm 16) (ash rn 5) rd))
(defun a64-fminnm-4s (rd rn rm)   (logior #x4EA0C400 (ash rm 16) (ash rn 5) rd))

;; Emitters
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u64 addr) (type u32 insn))
  (w32 addr insn))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop-pc *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbz-w status-reg 2))
    (emit (a64-b (ash (- loop-pc *emit-pc*) -2)))))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (arm-ldr 0 12 (* addr-idx 4)))
  (emit (arm-ldr 1 12 (* val-idx 4)))
  (emit (arm-str 1 0 0)))

(defun emit-vec-branch (vbar offset target)
  (let ((pc (+ vbar offset)))
    (w32 pc (a64-b (ash (- target pc) -2)))))

(defun emit-unexp-handler (addr)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit-imm32 24 +shared+)
  (emit (a64-mrs 3 0 5 2 0 27))
  (emit (a64-strw 27 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Populate NEON input vectors in DRAM
(defun init-neon-inputs ()
  ;; Core 0: LD1/ST1, LD2/ST2, LD4/ST4 (RGBA)
  (put-words (+ +data-base+ +in-ld1+)
             '(#xA3A2A1A0 #xA7A6A5A4 #xABAAA9A8 #xAFAEADAC))
  (put-words (+ +data-base+ +in-ld2+)
             '(#x20001000 #x20011001 #x20021002 #x20031003
               #x20041004 #x20051005 #x20061006 #x20071007))
  (put-words (+ +data-base+ +in-rgba+)
             '(#xC0804010 #xC1814111 #xC2824212 #xC3834313
               #xC4844414 #xC5854515 #xC6864616 #xC7874717
               #xC8884818 #xC9894919 #xCA8A4A1A #xCB8B4B1B
               #xCC8C4C1C #xCD8D4D1D #xCE8E4E1E #xCF8F4F1F))
  ;; Core 1: TBL/TBX/EXT/REV64
  (put-words (+ +data-base+ +in-tbl0+)
             '(#xA3A2A1A0 #xA7A6A5A4 #xABAAA9A8 #xAFAEADAC))
  (put-words (+ +data-base+ +in-tbl1+)
             '(#xB3B2B1B0 #xB7B6B5B4 #xBBBAB9B8 #xBFBEBDBC))
  (put-words (+ +data-base+ +in-idx1+)
             '(#x0710000F #x0E0103FF #x080C0511 #x060A1302))
  (put-words (+ +data-base+ +in-idx2+)
             '(#x0F101F00 #xC80B1420 #x051E1101 #x09210C19))
  (put-words (+ +data-base+ +in-tbx-seed+)
             '(#x53525150 #x57565554 #x5B5A5958 #x5F5E5D5C))
  ;; Core 2: ZIP/UZP/TRN/ADDP/ADDV/SMAXV/UMINV (4S)
  (put-words (+ +data-base+ +in-perm-a+)
             '(#x0000000A #x00000014 #x0000001E #x00000028)) ; 10, 20, 30, 40
  (put-words (+ +data-base+ +in-perm-b+)
             '(#x00000064 #x000000C8 #x0000012C #x00000190)) ; 100, 200, 300, 400
  (put-words (+ +data-base+ +in-red-s+)
             '(#xFFFFFFF1 #xFFFFFFFD #xFFFFFFD6 #xFFFFFFF9)) ; -15, -3, -42, -7
  (put-words (+ +data-base+ +in-red-u+)
             '(#x80000001 #x00000019 #xFFFFFFFF #x0000000C)) ; unsigned min = #x0C
  ;; Core 3: SQADD/UQADD/SQSUB/UQSUB + FMLA/FMLS/FMAXNM/FMINNM (4S)
  (put-words (+ +data-base+ +in-sqadd-a+)
             '(#x7FFFFFFF #x80000000 #x7FFFFFFF #xFFFFFFF6)) ; MAX, MIN, MAX, -10
  (put-words (+ +data-base+ +in-sqadd-b+)
             '(#x00000001 #xFFFFFFFF #x00000000 #x00000003)) ; +1, -1, 0, +3
  (put-words (+ +data-base+ +in-uqadd-a+)
             '(#xFFFFFFFF #xFFFFFFFE #x0000000A #x00000000))
  (put-words (+ +data-base+ +in-uqadd-b+)
             '(#x00000001 #x00000001 #x00000014 #x00000000))
  (put-words (+ +data-base+ +in-sqsub-a+)
             '(#x7FFFFFFF #x80000000 #x00000005 #x80000000)) ; MAX, MIN, 5, MIN
  (put-words (+ +data-base+ +in-sqsub-b+)
             '(#xFFFFFFFF #x00000001 #x0000000C #x80000000)) ; -1, +1, 12, MIN
  (put-words (+ +data-base+ +in-uqsub-a+)
             '(#x00000000 #x00000005 #x0000000A #xFFFFFFFF))
  (put-words (+ +data-base+ +in-uqsub-b+)
             '(#x00000001 #x0000000A #x0000000A #x00000001))
  (put-words (+ +data-base+ +in-fp-c+)
             '(#x3F800000 #x40000000 #xC0400000 #x3F000000)) ; 1.0, 2.0, -3.0, 0.5
  (put-words (+ +data-base+ +in-fp-x+)
             '(#x40000000 #x40400000 #x40800000 #x3FC00000)) ; 2.0, 3.0, 4.0, 1.5
  (put-words (+ +data-base+ +in-fp-y+)
             '(#x40A00000 #xBF800000 #x40000000 #x40000000)) ; 5.0, -1.0, 2.0, 2.0
  (put-words (+ +data-base+ +in-fp-na+)
             '(#x3FC00000 #x7FC00000 #xC0200000 #x40400000)) ; 1.5, qNaN, -2.5, 3.0
  (put-words (+ +data-base+ +in-fp-nb+)
             '(#x40200000 #x40800000 #x7FC00000 #xBF800000))) ; 2.5, 4.0, qNaN, -1.0

;; Stage 1: BPMP cold-boot program -> writes boot seed, wakes CCPLEX Core 0, halts
(defun emit-bpmp-program ()
  (put-words +iram-lit+
             (list (+ +pmc+ #x050) +boot-seed+
                   (+ +flow+ #x40) 1
                   (+ +pmc+ #x030) #x100
                   (+ +pmc+ #x030) #x10F
                   (+ +pmc+ #x030) #x10E
                   (+ +sb+ #x30) (logior +tzram+ 1)
                   (+ +sb+ #x34) 0
                   (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))
                   (+ +flow+ #x004) #x40000000))
  (emit-at +iram-code+)
  (emit (logior #xE59FC000 0))
  (let ((lit-ldr-pc (- *emit-pc* 4)))
    (emit-bpmp-store-lit 0 1)
    (emit-bpmp-store-lit 2 3)
    (emit-bpmp-store-lit 4 5)
    (emit-bpmp-store-lit 6 7)
    (emit-bpmp-store-lit 8 9)
    (emit-bpmp-store-lit 10 11)
    (emit-bpmp-store-lit 12 13)
    (emit-bpmp-store-lit 14 15)
    (emit-bpmp-store-lit 16 17)
    (emit +arm-b-self+)
    (let ((pool-pc *emit-pc*))
      (emit +iram-lit+)
      (patch32 lit-ldr-pc (logior #xE59FC000 (- pool-pc lit-ldr-pc 8))))))

;; Stage 2a: 4-Core CCPLEX EL3 (+tzram+) -> EL2h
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
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0 (TFP=0)
  (emit (a64-msr 3 6 1 3 1 9))                          ; MDCR_EL3 = 0
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | NS
  ;; Core 0 releases Cores 1..3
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
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h (+el2-entry+) -> EL1h
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit (a64-movz 9 #x8000 1))                          ; HCR_EL2 = RW(31)
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0 (TFP=0)
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Core 0 (EL0t): LD1/ST1 (16B), LD2/ST2 (8H), LD4/ST4 (16B RGBA)
(defun emit-core0-work ()
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  ;; LD1/ST1.16B
  (emit (a64-add-x-imm 24 22 +in-ld1+))
  (emit (a64-add-x-imm 25 23 +out-ld1+))
  (emit (a64-ld1-16b 0 24))
  (emit (a64-st1-16b 0 25))
  ;; LD2/ST2.8H
  (emit (a64-add-x-imm 24 22 +in-ld2+))
  (emit (a64-add-x-imm 25 23 +out-st2+))
  (emit (a64-ld2-8h 2 24))
  (emit (a64-str-q 2 23 +out-ld2-v2+))
  (emit (a64-str-q 3 23 +out-ld2-v3+))
  (emit (a64-st2-8h 2 25))
  ;; LD4/ST4.16B (RGBA de-interleave & re-interleave)
  (emit (a64-add-x-imm 24 22 +in-rgba+))
  (emit (a64-add-x-imm 25 23 +out-st4+))
  (emit (a64-ld4-16b 4 24))
  (emit (a64-str-q 4 23 +out-rgba-r+))
  (emit (a64-str-q 5 23 +out-rgba-g+))
  (emit (a64-str-q 6 23 +out-rgba-b+))
  (emit (a64-str-q 7 23 +out-rgba-a+))
  (emit (a64-st4-16b 4 25))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c0-done+)))

;; Core 1 (EL0t): TBL (1-reg & 2-reg), TBX (preserve OOR), EXT, REV64
(defun emit-core1-work ()
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  (emit (a64-ldr-q 2 22 +in-tbl0+))
  (emit (a64-ldr-q 3 22 +in-tbl1+))
  (emit (a64-ldr-q 4 22 +in-idx1+))
  (emit (a64-ldr-q 5 22 +in-idx2+))
  (emit (a64-ldr-q 8 22 +in-tbx-seed+))
  (emit (a64-tbl-16b 6 2 4 0))                          ; 1-reg TBL
  (emit (a64-tbl-16b 7 2 5 1))                          ; 2-reg TBL (V2:V3)
  (emit (a64-tbx-16b 8 2 4 0))                          ; 1-reg TBX (preserves V8 OOR lanes)
  (emit (a64-ext-16b 9 2 3 5))                          ; EXT V9, V2, V3, #5
  (emit (a64-rev64-v 10 2 0))                           ; REV64.16B
  (emit (a64-rev64-v 11 2 2))                           ; REV64.4S
  (emit (a64-str-q 6 23 +out-tbl1+))
  (emit (a64-str-q 7 23 +out-tbl2+))
  (emit (a64-str-q 8 23 +out-tbx1+))
  (emit (a64-str-q 9 23 +out-ext5+))
  (emit (a64-str-q 10 23 +out-rev64-b+))
  (emit (a64-str-q 11 23 +out-rev64-s+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c1-done+)))

;; Core 2 (EL0t): ZIP1/2, UZP1/2, TRN1/2, ADDP (4S), ADDV/SMAXV/UMINV (4S)
(defun emit-core2-work ()
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  (emit (a64-ldr-q 0 22 +in-perm-a+))
  (emit (a64-ldr-q 1 22 +in-perm-b+))
  (emit (a64-ldr-q 2 22 +in-red-s+))
  (emit (a64-ldr-q 3 22 +in-red-u+))
  (emit (a64-zip1-4s 4 0 1))
  (emit (a64-zip2-4s 5 0 1))
  (emit (a64-uzp1-4s 6 0 1))
  (emit (a64-uzp2-4s 7 0 1))
  (emit (a64-trn1-4s 8 0 1))
  (emit (a64-trn2-4s 9 0 1))
  (emit (a64-addp-4s 10 0 1))
  (emit (a64-addv-4s 11 0))
  (emit (a64-smaxv-4s 12 2))
  (emit (a64-uminv-4s 13 3))
  (emit (a64-str-q 4 23 +out-zip1+))
  (emit (a64-str-q 5 23 +out-zip2+))
  (emit (a64-str-q 6 23 +out-uzp1+))
  (emit (a64-str-q 7 23 +out-uzp2+))
  (emit (a64-str-q 8 23 +out-trn1+))
  (emit (a64-str-q 9 23 +out-trn2+))
  (emit (a64-str-q 10 23 +out-addp+))
  (emit (a64-str-s 11 23 +out-addv+))
  (emit (a64-str-s 12 23 +out-smaxv+))
  (emit (a64-str-s 13 23 +out-uminv+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c2-done+)))

;; Core 3 (EL0t): SQADD/UQADD/SQSUB/UQSUB + FPSR.QC + FMLA/FMLS/FMAXNM/FMINNM
(defun emit-core3-work ()
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  ;; Clear FPSR and capture pre-saturation value
  (emit (a64-msr 3 3 4 4 1 31))                         ; MSR FPSR, XZR
  (emit (a64-mrs 3 3 4 4 1 9))                          ; MRS X9, FPSR
  (emit (a64-strw 9 20 +mb-c3-fpsr-pre+))
  ;; Saturating integer arithmetic (4S)
  (emit (a64-ldr-q 0 22 +in-sqadd-a+))
  (emit (a64-ldr-q 1 22 +in-sqadd-b+))
  (emit (a64-ldr-q 2 22 +in-uqadd-a+))
  (emit (a64-ldr-q 3 22 +in-uqadd-b+))
  (emit (a64-ldr-q 4 22 +in-sqsub-a+))
  (emit (a64-ldr-q 5 22 +in-sqsub-b+))
  (emit (a64-ldr-q 6 22 +in-uqsub-a+))
  (emit (a64-ldr-q 7 22 +in-uqsub-b+))
  (emit (a64-sqadd-4s 8 0 1))
  (emit (a64-uqadd-4s 9 2 3))
  (emit (a64-sqsub-4s 10 4 5))
  (emit (a64-uqsub-4s 11 6 7))
  (emit (a64-str-q 8 23 +out-sqadd+))
  (emit (a64-str-q 9 23 +out-uqadd+))
  (emit (a64-str-q 10 23 +out-sqsub+))
  (emit (a64-str-q 11 23 +out-uqsub+))
  ;; Capture post-saturation FPSR (QC bit 27 must be 1)
  (emit (a64-mrs 3 3 4 4 1 9))                          ; MRS X9, FPSR
  (emit (a64-strw 9 20 +mb-c3-fpsr-post+))
  ;; Vector FP: FMLA/FMLS/FMAXNM/FMINNM (4S)
  (emit (a64-ldr-q 12 22 +in-fp-c+))
  (emit (a64-ldr-q 13 22 +in-fp-x+))
  (emit (a64-ldr-q 14 22 +in-fp-y+))
  (emit (a64-mov-v16b 16 12))
  (emit (a64-fmla-4s 16 13 14))
  (emit (a64-mov-v16b 17 12))
  (emit (a64-fmls-4s 17 13 14))
  (emit (a64-ldr-q 18 22 +in-fp-na+))
  (emit (a64-ldr-q 19 22 +in-fp-nb+))
  (emit (a64-fmaxnm-4s 20 18 19))
  (emit (a64-fminnm-4s 21 18 19))
  (emit (a64-str-q 16 23 +out-fmla+))
  (emit (a64-str-q 17 23 +out-fmls+))
  (emit (a64-str-q 20 23 +out-fmaxnm+))
  (emit (a64-str-q 21 23 +out-fminnm+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c3-done+)))

;; Stage 3: 4-Core EL0t (+el0-entry+, X19 holds core_id)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))
  ;; Dispatch per core ID (in X19, never reading MPIDR_EL1 at EL0)
  (let ((b0 0) (b1 0) (b2 0) (done-patches nil))
    (emit (a64-cmp-w-imm 19 0))
    (setq b0 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 19 1))
    (setq b1 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 19 2))
    (setq b2 *emit-pc*) (emit 0)
    ;; Core 3 falls through
    (emit-core3-work)
    (push *emit-pc* done-patches) (emit 0)
    ;; Core 0
    (patch32 b0 (a64-b-eq (ash (- *emit-pc* b0) -2)))
    (emit-core0-work)
    (push *emit-pc* done-patches) (emit 0)
    ;; Core 1
    (patch32 b1 (a64-b-eq (ash (- *emit-pc* b1) -2)))
    (emit-core1-work)
    (push *emit-pc* done-patches) (emit 0)
    ;; Core 2
    (patch32 b2 (a64-b-eq (ash (- *emit-pc* b2) -2)))
    (emit-core2-work)
    ;; Common exit barrier
    (let ((exit-lbl *emit-pc*))
      (dolist (p done-patches)
        (patch32 p (a64-b (ash (- exit-lbl p) -2))))))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 4: 4-Core CCPLEX EL1h (+el1-entry+) & VBAR_EL1 (+vbar-el1+)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  ;; Identity Stage-1 MMU so 0x80000000 DRAM is Normal memory
  (emit-imm32 9 #x000000FF)
  (emit (a64-msr 3 0 10 2 0 9))                         ; MAIR_EL1
  (emit-imm32 9 #x00000019)
  (emit (a64-msr 3 0 2 0 2 9))                          ; TCR_EL1: T0SZ=25
  (emit-imm32 9 #x80024000)
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1
  ;; CPACR_EL1.FPEN = 3 (bits 21:20 -> #x300000): enable FP/SIMD at EL1 & EL0
  (emit-imm32 9 #x300000)
  (emit (a64-msr 3 0 1 0 2 9))
  ;; SCTLR_EL1 = nTWE(18) (#x40000, identity physical addressing)
  (emit-imm32 9 #x40000)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))
  ;; Drop to EL0t
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x280 #x300 #x380 #x480 #x500 #x580 #x600 #x680 #x700 #x780))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x200 +el1-sync-el1h+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+)
  (emit-unexp-handler +el1-sync-el1h+)

  ;; EL0t synchronous handler: only expects SVC #0x7F completion barrier
  (emit-at +el1-sync-el0t+)
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 19 2))
  (emit (a64-mrs 3 0 5 2 0 27))                         ; ESR_EL1
  (emit (a64-lsr-x 28 27 26))                           ; EC
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit-imm32 29 #xFFFF)
    (emit (a64-and-x 29 27 29))
    (emit (a64-cmp-w-imm 29 +svc-imm-done+))
    (let ((b-not-done *emit-pc*))
      (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))                     ; SPSR_EL1
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*))
        (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2390000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (let ((lbl *emit-pc*))
          (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
      (emit (a64-b 0))
      (let ((lbl *emit-pc*))
        (patch32 b-not-done (a64-b-ne (ash (- lbl b-not-done) -2)))))
    (let ((lbl *emit-pc*))
      (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit-imm32 24 +shared+)
  (emit (a64-strw 27 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

(defun r32-range (base count)
  (loop for i below count collect (r32 (+ base (* i 4)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  ;; Clear output buffer
  (dotimes (i 160) (w32 (+ +out-base+ (* i 4)) 0))
  ;; Identity Stage-1 page tables at #x80024000
  (w32 #x80024000 #x80025003) (w32 #x80024004 0)
  (w32 #x80024008 #x80025003) (w32 #x8002400C 0)
  (w32 #x80024010 #x80026003) (w32 #x80024014 0)
  (w32 #x80025000 #x00000741) (w32 #x80025004 0)
  (w32 #x80025008 #x40000741) (w32 #x8002500C 0)
  (w32 #x80026000 #x80000741) (w32 #x80026004 0)
  (w32 #x80026008 #x80200741) (w32 #x8002600C 0)
  (init-neon-inputs)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 40000)
  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0))
               (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8))
               (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0))
               (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8))
               (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0))
               (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8))
               (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-el0-seen+ 0))
               (r32 (+ +shared+ +mb-el0-seen+ 4))
               (r32 (+ +shared+ +mb-el0-seen+ 8))
               (r32 (+ +shared+ +mb-el0-seen+ 12)))
         (list 12 12 12 12 8 8 8 8 4 4 4 4 1 1 1 1))
  (check "Core 0 LD1/ST1, LD2/ST2 (8H) and LD4/ST4 (16B RGBA) round-trip"
         (list (r32 (+ +shared+ +mb-c0-done+))
               (r32-range (+ +out-base+ +out-ld1+) 4)
               (r32-range (+ +out-base+ +out-ld2-v2+) 4)
               (r32-range (+ +out-base+ +out-ld2-v3+) 4)
               (r32-range (+ +out-base+ +out-st2+) 8)
               (r32-range (+ +out-base+ +out-rgba-r+) 4)
               (r32-range (+ +out-base+ +out-rgba-g+) 4)
               (r32-range (+ +out-base+ +out-rgba-b+) 4)
               (r32-range (+ +out-base+ +out-rgba-a+) 4)
               (r32-range (+ +out-base+ +out-st4+) 16))
         (list 1
               '(#xA3A2A1A0 #xA7A6A5A4 #xABAAA9A8 #xAFAEADAC)
               '(#x10011000 #x10031002 #x10051004 #x10071006)
               '(#x20012000 #x20032002 #x20052004 #x20072006)
               '(#x20001000 #x20011001 #x20021002 #x20031003
                 #x20041004 #x20051005 #x20061006 #x20071007)
               '(#x13121110 #x17161514 #x1B1A1918 #x1F1E1D1C)
               '(#x43424140 #x47464544 #x4B4A4948 #x4F4E4D4C)
               '(#x83828180 #x87868584 #x8B8A8988 #x8F8E8D8C)
               '(#xC3C2C1C0 #xC7C6C5C4 #xCBCAC9C8 #xCFCECDCC)
               '(#xC0804010 #xC1814111 #xC2824212 #xC3834313
                 #xC4844414 #xC5854515 #xC6864616 #xC7874717
                 #xC8884818 #xC9894919 #xCA8A4A1A #xCB8B4B1B
                 #xCC8C4C1C #xCD8D4D1D #xCE8E4E1E #xCF8F4F1F)))
  (check "Core 1 TBL (1-reg & 2-reg), TBX (OOR preserved), EXT and REV64"
         (list (r32 (+ +shared+ +mb-c1-done+))
               (r32-range (+ +out-base+ +out-tbl1+) 4)
               (r32-range (+ +out-base+ +out-tbl2+) 4)
               (r32-range (+ +out-base+ +out-tbx1+) 4)
               (r32-range (+ +out-base+ +out-ext5+) 4)
               (r32-range (+ +out-base+ +out-rev64-b+) 4)
               (r32-range (+ +out-base+ +out-rev64-s+) 4))
         (list 1
               '(#xA700A0AF #xAEA1A300 #xA8ACA500 #xA6AA00A2)
               '(#xAFB0BFA0 #x00ABB400 #xA5BEB1A1 #xA900ACB9)
               '(#xA752A0AF #xAEA1A354 #xA8ACA558 #xA6AA5DA2)
               '(#xA8A7A6A5 #xACABAAA9 #xB0AFAEAD #xB4B3B2B1)
               '(#xA4A5A6A7 #xA0A1A2A3 #xACADAEAF #xA8A9AAAB)
               '(#xA7A6A5A4 #xA3A2A1A0 #xAFAEADAC #xABAAA9A8)))
  (check "Core 2 ZIP1/2, UZP1/2, TRN1/2, ADDP and ADDV/SMAXV/UMINV (4S)"
         (list (r32 (+ +shared+ +mb-c2-done+))
               (r32-range (+ +out-base+ +out-zip1+) 4)
               (r32-range (+ +out-base+ +out-zip2+) 4)
               (r32-range (+ +out-base+ +out-uzp1+) 4)
               (r32-range (+ +out-base+ +out-uzp2+) 4)
               (r32-range (+ +out-base+ +out-trn1+) 4)
               (r32-range (+ +out-base+ +out-trn2+) 4)
               (r32-range (+ +out-base+ +out-addp+) 4)
               (r32 (+ +out-base+ +out-addv+))
               (r32 (+ +out-base+ +out-smaxv+))
               (r32 (+ +out-base+ +out-uminv+)))
         (list 1
               '(#x0000000A #x00000064 #x00000014 #x000000C8)
               '(#x0000001E #x0000012C #x00000028 #x00000190)
               '(#x0000000A #x0000001E #x00000064 #x0000012C)
               '(#x00000014 #x00000028 #x000000C8 #x00000190)
               '(#x0000000A #x00000064 #x0000001E #x0000012C)
               '(#x00000014 #x000000C8 #x00000028 #x00000190)
               '(#x0000001E #x00000046 #x0000012C #x000002BC)
               #x00000064
               #xFFFFFFFD
               #x0000000C))
  (check "Core 3 SQADD/UQADD/SQSUB/UQSUB, FPSR.QC and FMLA/FMLS/FMAXNM/FMINNM (4S)"
         (list (r32 (+ +shared+ +mb-c3-done+))
               (logand (r32 (+ +shared+ +mb-c3-fpsr-pre+)) +fpsr-qc-bit+)
               (logand (r32 (+ +shared+ +mb-c3-fpsr-post+)) +fpsr-qc-bit+)
               (r32-range (+ +out-base+ +out-sqadd+) 4)
               (r32-range (+ +out-base+ +out-uqadd+) 4)
               (r32-range (+ +out-base+ +out-sqsub+) 4)
               (r32-range (+ +out-base+ +out-uqsub+) 4)
               (r32-range (+ +out-base+ +out-fmla+) 4)
               (r32-range (+ +out-base+ +out-fmls+) 4)
               (r32-range (+ +out-base+ +out-fmaxnm+) 4)
               (r32-range (+ +out-base+ +out-fminnm+) 4))
         (list 1
               0
               +fpsr-qc-bit+
               '(#x7FFFFFFF #x80000000 #x7FFFFFFF #xFFFFFFF9)
               '(#xFFFFFFFF #xFFFFFFFF #x0000001E #x00000000)
               '(#x7FFFFFFF #x80000000 #xFFFFFFF9 #x00000000)
               '(#x00000000 #x00000000 #x00000000 #xFFFFFFFE)
               '(#x41300000 #xBF800000 #x40A00000 #x40600000)
               '(#xC1100000 #x40A00000 #xC1300000 #xC0200000)
               '(#x40200000 #x40800000 #xC0200000 #x40400000)
               '(#x3FC00000 #x40800000 #xC0200000 #xBF800000)))
  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (logand (r32 (+ +shared+ +mb-el0-spsr+ 0)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el0-spsr+ 4)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el0-spsr+ 8)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el0-spsr+ 12)) #x0FFFFFFF)
               (r32 (+ +shared+ +mb-done-esr+ 0))
               (r32 (+ +shared+ +mb-done-esr+ 4))
               (r32 (+ +shared+ +mb-done-esr+ 8))
               (r32 (+ +shared+ +mb-done-esr+ 12))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               sys.nx.soc::*soc-unmapped*)
         (list 0 0 0 0
               +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+
               4 4 +done-mark+ 1 0 0 0))
  (format t "nx_coldboot_smp4_a64_neon_struct_tbl_sat_slice239: all passed~%"))

(run-test)
