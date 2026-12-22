;;;; Switch/NX LLE Slice 251:
;;;; Live 4-Core SMP Cold-Boot AArch64 Exclusives, CLREX & Contended Spinlock/Atomics
;;;; (BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t):
;;;;
;;;;   1) AArch64 Exclusive Load/Store Width & Pair Suite on all 4 cores (EL1h):
;;;;      - LDXRB/STXRB (8-bit): preserves adjacent bytes in word.
;;;;      - LDXRH/STXRH (16-bit): preserves upper halfword in word.
;;;;      - LDAXR/STLXR (32-bit & 64-bit): exact atomic RMW with status 0.
;;;;      - LDAXP/STLXP (128-bit double-register pair, 16-byte aligned): exact pair RMW with status 0.
;;;;      - CLREX cancellation: LDAXR -> CLREX -> STLXR returns status 1 and leaves memory intact.
;;;;      - Note: FEAT_LSE (CAS/LDADD/SWP) is gated on (:feature :lse) and absent on Cortex-A57.
;;;;   2) 4-Core Contended Spinlock & Atomic Accumulator Stress (EL1h):
;;;;      - Synchronized barrier, then 16 iterations per core:
;;;;        * Acquire shared spinlock (LDAXR/STLXR + STLR release)
;;;;        * Increment 32-bit lock_cnt (+1) and 64-bit sum64 (+(core_id + 1))
;;;;        * Atomic 64-bit LDAXR/STLXR fetch-add (+0x100000001)
;;;;      - Verify lock_cnt=64, sum64=160, fetch_add64=0x0000004000000040, spinlock=0.
;;;;   3) Clean EL0t drop (no MPIDR_EL1 read in EL0) -> SVC #0x7F completion,
;;;;      PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2510000, zero unexpected faults, zero unmapped SoC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-atomics-excl-ringbuf-slice251
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-atomics-excl-ringbuf-slice251)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice251 check failed"))))

;; Physical MMIO bases (Tegra X1)
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +tzram+         #x7C010000)

;; CCPLEX layout (TZRAM / DRAM, 4 KiB aligned)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011800)
(defconstant +sp3-base+      #x7C016800)
(defconstant +el1-entry+     #x80012000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Boot / completion constants
(defconstant +scr-el3-init+  #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2510004)
(defconstant +done-mark+     #xD2510000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; Exclusive width & pair test constants
(defconstant +excl-b-init+     #xAA00BB11)
(defconstant +excl-b-want+     #xAA00BB33)
(defconstant +excl-h-init+     #xCCDD1122)
(defconstant +excl-h-want+     #xCCDD3355)
(defconstant +excl-w-init+     #x10203040)
(defconstant +excl-w-delta+    #x1001)
(defconstant +excl-w-want+     #x10204041)
(defconstant +excl-x-init+     #x0000000100000002)
(defconstant +excl-x-delta+    #x0000000200000003)
(defconstant +excl-x-want+     #x0000000300000005)
(defconstant +excl-p-lo-init+  #x1111111122222222)
(defconstant +excl-p-hi-init+  #x3333333344444444)
(defconstant +clrex-init+      #xCAFEBABEDEADBEEF)
(defconstant +clrex-bad+       #xBAD0BAD0BAD0BAD0)

;; Contended stress constants
(defconstant +stress-iters+    16)
(defconstant +fetch-add-delta+ #x0000000100000001)
(defconstant +want-lock-cnt+   64)                  ; 4 * 16
(defconstant +want-sum64+      160)                 ; 16 * (1+2+3+4)
(defconstant +want-fetch-add+  #x0000004000000040)  ; 64 * 0x100000001

;; Shared mailbox offsets relative to +shared+ (#x80020000)
(defconstant +mb-el3-cur+      #x000)
(defconstant +mb-el2-cur+      #x010)
(defconstant +mb-el1-cur+      #x020)
(defconstant +mb-el0-seen+     #x030)
(defconstant +mb-el0-spsr+     #x040)
(defconstant +mb-done-esr+     #x050)
(defconstant +mb-unexp-cnt+    #x060)
(defconstant +mb-unexp-esr+    #x064)
(defconstant +mb-done-cnt+     #x068)
(defconstant +mb-done-flag+    #x06C)
;; Dedicated 128-byte lines for barriers, lock, and accumulators
(defconstant +mb-bar-stress+   #x080)
(defconstant +mb-bar-done+     #x100)
(defconstant +mb-bar-svc+      #x180)
(defconstant +mb-spinlock+     #x200)
(defconstant +mb-lock-cnt+     #x280)
(defconstant +mb-sum64+        #x300)
(defconstant +mb-fetch-add64+  #x380)
;; Per-core exclusive test slots (stride #x80 = 128 bytes per core)
(defconstant +mb-excl-base+    #x400)
(defconstant +mb-excl-stride+  #x080)
(defconstant +slot-b+          #x00)
(defconstant +slot-h+          #x04)
(defconstant +slot-w+          #x08)
(defconstant +slot-x+          #x10)
(defconstant +slot-p+          #x20)
(defconstant +slot-clrex+      #x30)
(defconstant +slot-st-b+       #x38)
(defconstant +slot-st-h+       #x3C)
(defconstant +slot-st-w+       #x40)
(defconstant +slot-st-x+       #x44)
(defconstant +slot-st-p+       #x48)
(defconstant +slot-st-clrex+   #x4C)

;; Low-level SoC helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa (logand v #xFFFFFFFF) +all+))

(defun w64 (pa v)
  (declare (type u64 pa) (type u64 v))
  (w32 pa (logand v #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash v -32) #xFFFFFFFF)))

(defun r32 (pa)
  (declare (type u32 pa))
  (logand (soc-read32 pa) #xFFFFFFFF))

(defun r64 (pa)
  (declare (type u32 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun r32-range (base n)
  (let ((acc nil))
    (dotimes (i n (nreverse acc))
      (push (r32 (+ base (* i 4))) acc))))

;; ARM32 (BPMP) helpers
(defun arm-ldr (rd rn off)
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 helpers (verified against src/isa/arm/a64/gen/enc.lisp)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-clrex ()               #xD5033F5F) ; CLREX (#15)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-reg (rd rn rm)   (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-w-imm (rd rn im)   (logior #x51000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-lsl-x-imm (rd rn s)
  (let ((immr (logand (- 64 s) 63))
        (imms (- 63 s)))
    (logior #xD3400000 (ash immr 16) (ash imms 10) (ash rn 5) rd)))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)       (logior #xF9400000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
;; Exclusive & ordered memory instructions
(defun a64-ldxrb (rt rn)          (logior #x085F7C00 (ash rn 5) rt))
(defun a64-stxrb (rs rt rn)       (logior #x08007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-ldxrh (rt rn)          (logior #x485F7C00 (ash rn 5) rt))
(defun a64-stxrh (rs rt rn)       (logior #x48007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-ldaxr-x (rt rn)        (logior #xC85FFC00 (ash rn 5) rt))
(defun a64-stlxr-x (rs rt rn)     (logior #xC800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-ldaxp-x (rt rt2 rn)    (logior #xC87F8000 (ash rt2 10) (ash rn 5) rt))
(defun a64-stlxp-x (rs rt rt2 rn) (logior #xC8208000 (ash rs 16) (ash rt2 10) (ash rn 5) rt))
(defun a64-stlr-w (rt rn)         (logior #x889FFC00 (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))

(defvar *emit-pc* 0)
(declaim (type u32 *emit-pc*))

(defun emit-at (addr)
  (declare (type u32 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u32 addr insn))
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

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (let ((h0 (logand val #xFFFF))
        (h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd h0 0))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))

(defun emit-wait-eq (base-reg off val)
  (declare (type u32 base-reg off val))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 val))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

(defun emit-barrier (mb-off)
  (emit (a64-dsb-ish))
  (emit-imm32 24 (+ +shared+ mb-off))
  (emit-atomic-inc 24 25 26)
  (emit-wait-eq 20 mb-off 4))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

(defun emit-vec-branch (base off target)
  (let ((pc (+ base off)))
    (w32 pc (a64-b (ash (- target pc) -2)))))

(defun emit-unexp-handler (addr esr-op1)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 esr-op1 5 2 0 25))
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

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

;; Stage 2a: 4-Core CCPLEX EL3 -> EL2h
(defun emit-ccplex-el3 ()
  (emit-unexp-handler +el3-unexp+ 6)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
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
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | FIQ | NS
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
    (let ((lbl *emit-pc*)) (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h -> EL1h
(defun emit-ccplex-el2 ()
  (emit-unexp-handler +el2-unexp+ 4)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  (emit (a64-movz 9 #x8000 1))
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW(31)
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 3: 4-Core EL0t (+el0-entry+, X19 = core_id, never read MPIDR_EL1 in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core EL1h (Exclusives + CLREX -> Contended Spinlock & Fetch-Add -> EL0t)
(defun emit-ccplex-el1 ()
  (emit-unexp-handler +el1-unexp+ 0)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)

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

  ;; X22 = per-core exclusive test base (+shared+ + +mb-excl-base+ + core_id * 128)
  (emit-imm32 22 (+ +shared+ +mb-excl-base+))
  (emit (a64-add-x-lsl 22 22 19 7))

  ;; 1a) LDXRB / STXRB (8-bit): #x11 -> #x33 (adjacent bytes stay #xAA00BB..)
  (emit (a64-add-x-imm 24 22 +slot-b+))
  (emit (a64-ldxrb 10 24))
  (emit (a64-add-w-imm 10 10 #x22))
  (emit (a64-stxrb 12 10 24))
  (emit (a64-strw 12 22 +slot-st-b+))

  ;; 1b) LDXRH / STXRH (16-bit): #x1122 -> #x3355 (upper halfword stays #xCCDD)
  (emit (a64-add-x-imm 24 22 +slot-h+))
  (emit (a64-ldxrh 10 24))
  (emit-imm32 11 #x2233)
  (emit (a64-add-x-reg 10 10 11))
  (emit (a64-stxrh 12 10 24))
  (emit (a64-strw 12 22 +slot-st-h+))

  ;; 1c) LDAXR / STLXR (32-bit): #x10203040 + #x1001 -> #x10204041
  (emit (a64-add-x-imm 24 22 +slot-w+))
  (emit (a64-ldaxr-w 10 24))
  (emit-imm32 11 +excl-w-delta+)
  (emit (a64-add-x-reg 10 10 11))
  (emit (a64-stlxr-w 12 10 24))
  (emit (a64-strw 12 22 +slot-st-w+))

  ;; 1d) LDAXR / STLXR (64-bit)
  (emit (a64-add-x-imm 24 22 +slot-x+))
  (emit (a64-ldaxr-x 10 24))
  (emit-imm64 11 +excl-x-delta+)
  (emit (a64-add-x-reg 10 10 11))
  (emit (a64-stlxr-x 12 10 24))
  (emit (a64-strw 12 22 +slot-st-x+))

  ;; 1e) LDAXP / STLXP (128-bit double-register pair, 16-byte aligned)
  (emit (a64-add-x-imm 24 22 +slot-p+))
  (emit (a64-ldaxp-x 10 11 24))
  (emit (a64-add-w-imm 13 19 1))                        ; X13 = core_id + 1
  (emit (a64-add-x-reg 10 10 13))                       ; lo += (core_id + 1)
  (emit (a64-lsl-x-imm 14 13 32))                       ; X14 = (core_id + 1) << 32
  (emit (a64-add-x-reg 11 11 14))                       ; hi += ((core_id + 1) << 32)
  (emit (a64-stlxp-x 12 10 11 24))
  (emit (a64-strw 12 22 +slot-st-p+))

  ;; 1f) CLREX cancellation check: LDAXR -> CLREX -> STLXR must return 1
  (emit (a64-add-x-imm 24 22 +slot-clrex+))
  (emit (a64-ldaxr-x 10 24))
  (emit (a64-clrex))
  (emit-imm64 11 +clrex-bad+)
  (emit (a64-stlxr-x 12 11 24))
  (emit (a64-strw 12 22 +slot-st-clrex+))

  ;; Barrier before contended 4-core spinlock & fetch-add stress
  (emit-barrier +mb-bar-stress+)

  ;; 2) 16 iterations per core: contended spinlock + critical section + atomic fetch-add64
  (emit-imm32 23 (+ +shared+ +mb-spinlock+))
  (emit-imm32 24 (+ +shared+ +mb-lock-cnt+))
  (emit-imm32 25 (+ +shared+ +mb-sum64+))
  (emit-imm32 26 (+ +shared+ +mb-fetch-add64+))
  (emit-imm64 27 +fetch-add-delta+)
  (emit (a64-add-w-imm 28 19 1))                        ; X28 = core_id + 1
  (emit-imm32 15 +stress-iters+)                        ; W15 = loop counter

  (let ((loop-lbl *emit-pc*))
    ;; Acquire spinlock: LDAXR W9, [X23]; CBNZ W9, retry; MOV W10, #1; STLXR W11, W10, [X23]; CBNZ W11, retry
    (let ((acq-lbl *emit-pc*))
      (emit (a64-ldaxr-w 9 23))
      (emit (a64-cbnz-w 9 (ash (- acq-lbl *emit-pc*) -2)))
      (emit-imm32 10 1)
      (emit (a64-stlxr-w 11 10 23))
      (emit (a64-cbnz-w 11 (ash (- acq-lbl *emit-pc*) -2))))
    ;; Critical section: lock_cnt += 1; sum64 += (core_id + 1)
    (emit (a64-ldrw 9 24 0))
    (emit (a64-add-w-imm 9 9 1))
    (emit (a64-strw 9 24 0))
    (emit (a64-ldrx 9 25 0))
    (emit (a64-add-x-reg 9 9 28))
    (emit (a64-strx 9 25 0))
    ;; Release spinlock: STLR WZR, [X23]
    (emit (a64-stlr-w 31 23))
    ;; Atomic 64-bit fetch-add: fetch_add64 += 0x100000001
    (let ((fa-lbl *emit-pc*))
      (emit (a64-ldaxr-x 9 26))
      (emit (a64-add-x-reg 9 9 27))
      (emit (a64-stlxr-x 11 9 26))
      (emit (a64-cbnz-w 11 (ash (- fa-lbl *emit-pc*) -2))))
    ;; Decrement loop counter: SUB W15, W15, #1; CBNZ W15, loop-lbl
    (emit (a64-sub-w-imm 15 15 1))
    (emit (a64-cbnz-w 15 (ash (- loop-lbl *emit-pc*) -2))))

  ;; Barrier after contended stress before dropping to EL0t
  (emit-barrier +mb-bar-done+)

  ;; Drop cleanly to EL0t (X19 carries core_id; never read MPIDR_EL1 in EL0)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; EL0t Synchronous Handler (VBAR_EL1 + 0x400): expects SVC #0x7F
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 9))                          ; W9 = ESR_EL1
  (emit-imm32 10 +esr-svc-done+)
  (emit (logior #x6B0A001F (ash 9 5)))                  ; CMP W9, W10
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-done-esr+))
    (emit (a64-mrs 3 0 4 0 0 10))                       ; SPSR_EL1
    (emit (a64-strw 10 21 +mb-el0-spsr+))
    (emit (a64-dsb-ish))
    (emit-imm32 24 (+ +shared+ +mb-done-cnt+))
    (emit-atomic-inc 24 25 26)
    (emit-wait-eq 20 +mb-done-cnt+ 4)
    ;; Core 0 stamps PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2510000
    (emit (a64-cmp-w-imm 19 0))
    (let ((b-done-sec *emit-pc*))
      (emit 0)
      (emit-imm32 11 +pmc+)
      (emit-imm32 12 4)
      (emit (a64-strw 12 11 #x05C))                     ; PMC_SCRATCH3 = 4
      (emit-imm32 12 +done-mark+)
      (emit (a64-strw 12 11 #x060))                     ; PMC_SCRATCH4 = #xD2510000
      (emit-imm32 12 1)
      (emit (a64-strw 12 20 +mb-done-flag+))
      (let ((lbl *emit-pc*)) (patch32 b-done-sec (a64-b-ne (ash (- lbl b-done-sec) -2)))))
    (emit (a64-b 0))
    (let ((lbl *emit-pc*)) (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))

  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 512) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (c 4)
    (let ((base (+ +shared+ +mb-excl-base+ (* c +mb-excl-stride+))))
      (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD)
      (w32 (+ base +slot-b+)     +excl-b-init+)
      (w32 (+ base +slot-h+)     +excl-h-init+)
      (w32 (+ base +slot-w+)     +excl-w-init+)
      (w64 (+ base +slot-x+)     +excl-x-init+)
      (w64 (+ base +slot-p+)     +excl-p-lo-init+)
      (w64 (+ base +slot-p+ 8)   +excl-p-hi-init+)
      (w64 (+ base +slot-clrex+) +clrex-init+)
      (w32 (+ base +slot-st-b+)     #xDEAD)
      (w32 (+ base +slot-st-h+)     #xDEAD)
      (w32 (+ base +slot-st-w+)     #xDEAD)
      (w32 (+ base +slot-st-x+)     #xDEAD)
      (w32 (+ base +slot-st-p+)     #xDEAD)
      (w32 (+ base +slot-st-clrex+) #xDEAD)))

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 360000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t and returned via SVC #0x7F"
         (list (r32-range (+ +shared+ +mb-el3-cur+) 4)
               (r32-range (+ +shared+ +mb-el2-cur+) 4)
               (r32-range (+ +shared+ +mb-el1-cur+) 4)
               (r32-range (+ +shared+ +mb-el0-seen+) 4)
               (mapcar (lambda (s) (logand s #x0FFFFFFF))
                       (r32-range (+ +shared+ +mb-el0-spsr+) 4))
               (r32-range (+ +shared+ +mb-done-esr+) 4))
         (list '(12 12 12 12) '(8 8 8 8) '(4 4 4 4) '(1 1 1 1)
               '(0 0 0 0)
               (list +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+)))

  (check "All 4 cores passed LDXRB/STXRB, LDXRH/STXRH, and LDAXR/STLXR 32/64-bit exclusives"
         (loop for c from 0 below 4
               for base = (+ +shared+ +mb-excl-base+ (* c +mb-excl-stride+))
               collect (list (r32 (+ base +slot-b+)) (r32 (+ base +slot-st-b+))
                             (r32 (+ base +slot-h+)) (r32 (+ base +slot-st-h+))
                             (r32 (+ base +slot-w+)) (r32 (+ base +slot-st-w+))
                             (r64 (+ base +slot-x+)) (r32 (+ base +slot-st-x+))))
         (loop repeat 4
               collect (list +excl-b-want+ 0
                             +excl-h-want+ 0
                             +excl-w-want+ 0
                             +excl-x-want+ 0)))

  (check "All 4 cores passed LDAXP/STLXP 128-bit pair exclusives"
         (loop for c from 0 below 4
               for base = (+ +shared+ +mb-excl-base+ (* c +mb-excl-stride+))
               collect (list (r64 (+ base +slot-p+))
                             (r64 (+ base +slot-p+ 8))
                             (r32 (+ base +slot-st-p+))))
         (loop for c from 0 below 4
               collect (list (+ +excl-p-lo-init+ (1+ c))
                             (+ +excl-p-hi-init+ (ash (1+ c) 32))
                             0)))

  (check "All 4 cores cancelled exclusive monitor with CLREX (STLXR status 1, memory intact)"
         (loop for c from 0 below 4
               for base = (+ +shared+ +mb-excl-base+ (* c +mb-excl-stride+))
               collect (list (r64 (+ base +slot-clrex+))
                             (r32 (+ base +slot-st-clrex+))))
         (loop repeat 4
               collect (list +clrex-init+ 1)))

  (check "4-core contended spinlock and atomic 64-bit fetch-add reached exact totals"
         (list (r32 (+ +shared+ +mb-spinlock+))
               (r32 (+ +shared+ +mb-lock-cnt+))
               (r64 (+ +shared+ +mb-sum64+))
               (r64 (+ +shared+ +mb-fetch-add64+)))
         (list 0 +want-lock-cnt+ +want-sum64+ +want-fetch-add+))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_atomics_excl_ringbuf_slice251: all passed~%"))

(run-test)
