;;;; coldboot_smp4_neon_adv_widen_narrow_bsl_slice264.lisp - Slice 264:
;;;;   Live 4-Core SMP BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t
;;;;   AArch64 NEON Widening, Narrowing, Bit-Permute, Bitwise Select & Compare Suite
;;;;   1) Enable FP/SIMD across all exception levels:
;;;;      - CPTR_EL3=0, CPTR_EL2=0, CPACR_EL1=#x00300000 (FPEN=11).
;;;;   2) On all 4 cores in EL1h (writing per-core 16-byte results into
;;;;      +shared+ + #x400 + core_id * #x100 and +shared+ + #x800 + core_id * #x100):
;;;;      - LD3/ST3 3-element RGB structure load/store deinterleave + reinterleave.
;;;;      - SMULL/UMULL widening multiply (4H -> 4S) + SHRN/SQXTN/UQXTN narrowing.
;;;;      - CNT (16B), RBIT (16B), REV32 (16B), REV16 (16B).
;;;;      - BSL / BIT / BIF bitwise vector select (16B).
;;;;      - CMGT / CMEQ (4S signed) and FMAX / FMIN / FCMEQ (4S float32).
;;;;   3) Clean EL0t SVC #0x7F completion (no MPIDR_EL1 read in EL0),
;;;;      PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2640000, zero unexpected faults,
;;;;      and zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-neon-adv-widen-narrow-bsl-slice264
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-neon-adv-widen-narrow-bsl-slice264)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice264 check failed"))))

(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)

;; TZRAM Secure EL3 layout
(defconstant +tzram+         #x7C010000)
(defconstant +sp3-base+      #x7C013000) ; 4 cores: #x7C013000..#x7C016000

;; DRAM layout (NS EL2 / EL1 / EL0 / shared / NEON input vectors)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014C00)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000)
(defconstant +res-base+      #x80020400) ; primary 16B slots: +core_id * #x100
(defconstant +res2-base+     #x80020800) ; secondary 16B slots: +core_id * #x100
(defconstant +data-base+     #x80021000) ; NEON input vectors
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Input vector offsets from +data-base+
(defconstant +in-rgb-base+   #x000) ; 4 cores x 48 bytes (#x30) = #x0C0 bytes
(defconstant +in-mul-a+      #x100) ; 16 bytes (4H signed/unsigned)
(defconstant +in-mul-b+      #x110) ; 16 bytes (4H signed/unsigned)
(defconstant +in-nar+        #x120) ; 16 bytes (4S saturation edges)
(defconstant +in-perm+       #x130) ; 16 bytes (16B bit/byte permute)
(defconstant +in-bsl-d+      #x140) ; 16 bytes
(defconstant +in-bsl-n+      #x150) ; 16 bytes
(defconstant +in-bsl-m+      #x160) ; 16 bytes
(defconstant +in-cmp-a+      #x170) ; 16 bytes (4S signed)
(defconstant +in-cmp-b+      #x180) ; 16 bytes (4S signed)
(defconstant +in-fp-a+       #x190) ; 16 bytes (4S float32)
(defconstant +in-fp-b+       #x1A0) ; 16 bytes (4S float32)

;; Primary per-core result offsets from (+res-base+ + core_id * #x100)
(defconstant +out-ld3-r+     #x00)
(defconstant +out-ld3-g+     #x10)
(defconstant +out-ld3-b+     #x20)
(defconstant +out-st3-0+     #x30)
(defconstant +out-st3-1+     #x40)
(defconstant +out-st3-2+     #x50)
(defconstant +out-smull+     #x60)
(defconstant +out-umull+     #x70)
(defconstant +out-shrn+      #x80) ; low 8 bytes (STR D)
(defconstant +out-sqxtn+     #x88) ; high 8 bytes (STR D)
(defconstant +out-uqxtn+     #x90) ; 16 bytes (STR Q, upper 8 bytes zero)
(defconstant +out-cnt+       #xA0)
(defconstant +out-rbit+      #xB0)
(defconstant +out-rev32+     #xC0)
(defconstant +out-rev16+     #xD0)
(defconstant +out-bsl+       #xE0)
(defconstant +out-bit+       #xF0)

;; Secondary per-core result offsets from (+res2-base+ + core_id * #x100)
(defconstant +out-bif+       #x00)
(defconstant +out-cmgt+      #x10)
(defconstant +out-cmeq+      #x20)
(defconstant +out-fmax+      #x30)
(defconstant +out-fmin+      #x40)
(defconstant +out-fcmeq+     #x50)

;; Control / test protocol constants
(defconstant +scr-el3-init+  #x501)      ; RW(10) | HCE(8) | NS(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN = 11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2640004)
(defconstant +done-mark+     #xD2640000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+      #x000)
(defconstant +mb-el2-cur+      #x010)
(defconstant +mb-el1-cur+      #x020)
(defconstant +mb-el0-seen+     #x030)
(defconstant +mb-el0-spsr+     #x040)
(defconstant +mb-done-esr+     #x050)
(defconstant +mb-cptr-el3+     #x060)
(defconstant +mb-cptr-el2+     #x070)
(defconstant +mb-cpacr-el1+    #x080)
(defconstant +mb-svc-done-cnt+ #x090)
(defconstant +mb-done-flag+    #x094)
(defconstant +mb-unexp-cnt+    #x098)
(defconstant +mb-unexp-esr+    #x09C)

(defun w32 (pa val)
  (declare (type u64 pa) (type u32 val))
  (soc-write32 pa (logand val #xFFFFFFFF) +all+))

(defun w8 (pa val)
  (declare (type u64 pa) (type u32 val))
  (let* ((al (logand pa #xFFFFFFFFFFFFFFFC))
         (sh (* (logand pa 3) 8))
         (cur (logand (soc-read32 al) #xFFFFFFFF))
         (mask (logand (lognot (ash #xFF sh)) #xFFFFFFFF)))
    (soc-write32 al (logior (logand cur mask) (ash (logand val #xFF) sh)) +all+)))

(defun r32 (pa)
  (declare (type u64 pa))
  (logand (soc-read32 pa) #xFFFFFFFF))

(defun put-u32s (base words)
  (let ((off 0))
    (dolist (w words)
      (w32 (+ base off) w)
      (setq off (+ off 4)))))

(defun read-vec4 (base)
  (list (r32 base)
        (r32 (+ base 4))
        (r32 (+ base 8))
        (r32 (+ base 12))))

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
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-lsr-x-imm (rd rn sh)   (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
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

;; AArch64 AdvSIMD/NEON encoders (verified bit-for-bit against src/isa/arm/a64/gen/enc.lisp)
(defun a64-ldr-q (rt rn off)      (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)      (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-d (rt rn off)      (logior #xFD000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-orr-v16b (rd rn rm)    (logior #x4EA01C00 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-v16b (rd rn)       (a64-orr-v16b rd rn rn))
(defun a64-ld3-16b (rt rn)        (logior #x4C404000 (ash rn 5) rt))
(defun a64-st3-16b (rt rn)        (logior #x4C004000 (ash rn 5) rt))
(defun a64-smull-4s (rd rn rm)    (logior #x0E60C000 (ash rm 16) (ash rn 5) rd))
(defun a64-umull-4s (rd rn rm)    (logior #x2E60C000 (ash rm 16) (ash rn 5) rd))
(defun a64-shrn-4h (rd rn sh)
  (let* ((imm (- 32 sh))
         (immh (logand (ash imm -3) #xF))
         (immb (logand imm #x7)))
    (logior #x0F008400 (ash immh 19) (ash immb 16) (ash rn 5) rd)))
(defun a64-sqxtn-4h (rd rn)       (logior #x0E614800 (ash rn 5) rd))
(defun a64-uqxtn-4h (rd rn)       (logior #x2E614800 (ash rn 5) rd))
(defun a64-cnt-16b (rd rn)        (logior #x4E205800 (ash rn 5) rd))
(defun a64-rbit-16b (rd rn)       (logior #x6E605800 (ash rn 5) rd))
(defun a64-rev32-16b (rd rn)      (logior #x6E200800 (ash rn 5) rd))
(defun a64-rev16-16b (rd rn)      (logior #x4E201800 (ash rn 5) rd))
(defun a64-bsl-16b (rd rn rm)     (logior #x6E601C00 (ash rm 16) (ash rn 5) rd))
(defun a64-bit-16b (rd rn rm)     (logior #x6EA01C00 (ash rm 16) (ash rn 5) rd))
(defun a64-bif-16b (rd rn rm)     (logior #x6EE01C00 (ash rm 16) (ash rn 5) rd))
(defun a64-cmgt-4s (rd rn rm)     (logior #x4EA03400 (ash rm 16) (ash rn 5) rd))
(defun a64-cmeq-4s (rd rn rm)     (logior #x6EA08C00 (ash rm 16) (ash rn 5) rd))
(defun a64-fmax-4s (rd rn rm)     (logior #x4E20F400 (ash rm 16) (ash rn 5) rd))
(defun a64-fmin-4s (rd rn rm)     (logior #x4EA0F400 (ash rm 16) (ash rn 5) rd))
(defun a64-fcmeq-4s (rd rn rm)    (logior #x4E20E400 (ash rm 16) (ash rn 5) rd))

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
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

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

(defun emit-unexp-handler (addr)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 0 5 2 0 25))                         ; ESR_EL1
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Seed NEON inputs (per-core 48-byte RGB buffers + shared edge-case vectors)
(defun seed-neon-inputs ()
  (dotimes (c 4)
    (let ((base (+ +data-base+ +in-rgb-base+ (* c #x30))))
      (dotimes (p 16)
        (w8 (+ base (* p 3) 0) (+ #x10 (* c #x10) p))
        (w8 (+ base (* p 3) 1) (+ #x40 (* c #x08) (* p 2)))
        (w8 (+ base (* p 3) 2) (+ #x80 (* c #x04) (* p 3))))))
  ;; SMULL / UMULL (4H): [-1000, 2000, -300, 32767] * [300, -500, -400, 2]
  (put-u32s (+ +data-base+ +in-mul-a+) '(#x07D0FC18 #x7FFFFED4 #x00000000 #x00000000))
  (put-u32s (+ +data-base+ +in-mul-b+) '(#xFE0C012C #x0002FE70 #x00000000 #x00000000))
  ;; SQXTN / UQXTN (4S): [40000, -40000, 1234, -1234]
  (put-u32s (+ +data-base+ +in-nar+)   '(#x00009C40 #xFFFF63C0 #x000004D2 #xFFFFFB2E))
  ;; CNT / RBIT / REV32 / REV16 (16B)
  (put-u32s (+ +data-base+ +in-perm+)  '(#xFF800100 #xAA55F00F #x78563412 #xF1DEBC9A))
  ;; BSL / BIT / BIF (16B)
  (put-u32s (+ +data-base+ +in-bsl-d+) '(#x55AA0FF0 #x33CC00FF #x18244281 #x7EBDDBE7))
  (put-u32s (+ +data-base+ +in-bsl-n+) '(#x44332211 #x88776655 #xCCBBAA99 #x00FFEEDD))
  (put-u32s (+ +data-base+ +in-bsl-m+) '(#xF00F5AA5 #x78563412 #xF0DEBC9A #x67452301))
  ;; CMGT / CMEQ (4S signed): [10, -5, 7, -100] vs [3, -5, 9, -200]
  (put-u32s (+ +data-base+ +in-cmp-a+) '(#x0000000A #xFFFFFFFB #x00000007 #xFFFFFF9C))
  (put-u32s (+ +data-base+ +in-cmp-b+) '(#x00000003 #xFFFFFFFB #x00000009 #xFFFFFF38))
  ;; FMAX / FMIN / FCMEQ (4S float32): [1.5, -2.5, 4.0, 0.25] vs [3.0, -2.5, -1.0, 0.5]
  (put-u32s (+ +data-base+ +in-fp-a+)  '(#x3FC00000 #xC0200000 #x40800000 #x3E800000))
  (put-u32s (+ +data-base+ +in-fp-b+)  '(#x40400000 #xC0200000 #xBF800000 #x3F000000)))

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
  (emit #xE3A00101)                                     ; MOV R0, #0x40000000
  (emit #xE3800801)                                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                     ; ORR R0, R0, #0x00000800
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
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit (a64-msr 3 6 1 3 1 9))                          ; MDCR_EL3 = 0
  (emit (a64-mrs 3 6 1 1 2 9))
  (emit (a64-strw 9 21 +mb-cptr-el3+))
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | NS
  (emit (a64-isb))
  ;; Core 0 wakes secondary CCPLEX cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +pmc-toggle+)
    (dolist (p '(#x109 #x10A #x10B))                    ; CE1, CE2, CE3
      (emit-imm32 9 p)
      (emit (a64-strw 9 8 0)))
    (emit-imm32 8 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+)
    (emit (a64-strw 9 8 0))
    (emit (a64-dsb-ish))
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)                                  ; EL2h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h (+el2-entry+) -> EL1h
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
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 1 9))                          ; MDCR_EL2 = 0
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit (a64-mrs 3 4 1 1 2 9))
  (emit (a64-strw 9 21 +mb-cptr-el2+))
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)                                  ; EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2
  (emit (a64-eret)))

;; Stage 4: 4-Core EL0t (+el0-entry+)
;; Enters with X0 = +shared+, X1 = core_id (no MPIDR_EL1 read in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-lsl 22 0 1 2))                       ; X22 = +shared+ + core_id*4
  (emit-imm32 9 1)
  (emit (a64-strw 9 22 +mb-el0-seen+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 3: 4-Core CCPLEX EL1h (+el1-entry+) & VBAR_EL1 (+vbar-el1+)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  ;; Enable FP/SIMD in EL1/EL0: CPACR_EL1.FPEN = 11 (#x00300000)
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))                          ; CPACR_EL1
  (emit (a64-isb))
  (emit (a64-mrs 3 0 1 0 2 9))
  (emit (a64-strw 9 21 +mb-cpacr-el1+))

  ;; Per-core bases:
  ;;   X22 = +res-base+  + core_id * #x100
  ;;   X23 = +res2-base+ + core_id * #x100
  ;;   X24 = +data-base+
  ;;   X25 = +data-base+ + #x30 * core_id (per-core RGB input)
  (emit-imm32 22 +res-base+)
  (emit (a64-add-x-lsl 22 22 19 8))
  (emit-imm32 23 +res2-base+)
  (emit (a64-add-x-lsl 23 23 19 8))
  (emit-imm32 24 +data-base+)
  (emit (a64-add-x-lsl 25 24 19 5))                     ; +32*core
  (emit (a64-add-x-lsl 25 25 19 4))                     ; +16*core = +48*core

  ;; 1) LD3/ST3 3-element RGB deinterleave & reinterleave
  (emit (a64-ld3-16b 0 25))                             ; V0=R, V1=G, V2=B
  (emit (a64-str-q 0 22 +out-ld3-r+))
  (emit (a64-str-q 1 22 +out-ld3-g+))
  (emit (a64-str-q 2 22 +out-ld3-b+))
  (emit (a64-add-x-imm 26 22 +out-st3-0+))
  (emit (a64-st3-16b 0 26))                             ; 48B reinterleaved

  ;; 2) SMULL / UMULL (4H -> 4S) + SHRN / SQXTN / UQXTN narrowing
  (emit (a64-ldr-q 4 24 +in-mul-a+))
  (emit (a64-ldr-q 5 24 +in-mul-b+))
  (emit (a64-smull-4s 3 4 5))
  (emit (a64-umull-4s 6 4 5))
  (emit (a64-str-q 3 22 +out-smull+))
  (emit (a64-str-q 6 22 +out-umull+))
  (emit (a64-shrn-4h 7 3 8))                            ; SMULL >> 8 -> 4H
  (emit (a64-str-d 7 22 +out-shrn+))
  (emit (a64-ldr-q 9 24 +in-nar+))
  (emit (a64-sqxtn-4h 8 9))
  (emit (a64-uqxtn-4h 10 9))
  (emit (a64-str-d 8 22 +out-sqxtn+))
  (emit (a64-str-q 10 22 +out-uqxtn+))

  ;; 3) CNT / RBIT / REV32 / REV16 (16B)
  (emit (a64-ldr-q 12 24 +in-perm+))
  (emit (a64-cnt-16b 11 12))
  (emit (a64-rbit-16b 13 12))
  (emit (a64-rev32-16b 14 12))
  (emit (a64-rev16-16b 15 12))
  (emit (a64-str-q 11 22 +out-cnt+))
  (emit (a64-str-q 13 22 +out-rbit+))
  (emit (a64-str-q 14 22 +out-rev32+))
  (emit (a64-str-q 15 22 +out-rev16+))

  ;; 4) BSL / BIT / BIF (16B)
  (emit (a64-ldr-q 16 24 +in-bsl-d+))
  (emit (a64-ldr-q 17 24 +in-bsl-n+))
  (emit (a64-ldr-q 18 24 +in-bsl-m+))
  (emit (a64-mov-v16b 19 16))
  (emit (a64-bsl-16b 19 17 18))
  (emit (a64-str-q 19 22 +out-bsl+))
  (emit (a64-mov-v16b 20 16))
  (emit (a64-bit-16b 20 17 18))
  (emit (a64-str-q 20 22 +out-bit+))
  (emit (a64-mov-v16b 21 16))
  (emit (a64-bif-16b 21 17 18))
  (emit (a64-str-q 21 23 +out-bif+))

  ;; 5) CMGT / CMEQ (4S signed) and FMAX / FMIN / FCMEQ (4S float32)
  (emit (a64-ldr-q 22 24 +in-cmp-a+))
  (emit (a64-ldr-q 23 24 +in-cmp-b+))
  (emit (a64-cmgt-4s 24 22 23))
  (emit (a64-cmeq-4s 25 22 23))
  (emit (a64-str-q 24 23 +out-cmgt+))
  (emit (a64-str-q 25 23 +out-cmeq+))
  (emit (a64-ldr-q 26 24 +in-fp-a+))
  (emit (a64-ldr-q 27 24 +in-fp-b+))
  (emit (a64-fmax-4s 28 26 27))
  (emit (a64-fmin-4s 29 26 27))
  (emit (a64-fcmeq-4s 30 26 27))
  (emit (a64-str-q 28 23 +out-fmax+))
  (emit (a64-str-q 29 23 +out-fmin+))
  (emit (a64-str-q 30 23 +out-fcmeq+))

  ;; Drop to EL0t with X0 = +shared+, X1 = core_id
  (emit (a64-add-x-imm 0 20 0))
  (emit (a64-add-x-imm 1 19 0))
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1
  (emit (a64-eret))

  ;; Vector table: unexpected everywhere except Lower EL AArch64 sync (+0x400)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380
                 #x480 #x500 #x580 #x600 #x680 #x700 #x780))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+)

  ;; EL1h handler for Lower EL AArch64 synchronous exceptions (SVC #0x7F)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id (EL1h)
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))                     ; X26 = +shared+ + core_id*4
  (emit (a64-mrs 3 0 5 2 0 27))                         ; X27 = ESR_EL1
  (emit (a64-lsr-x-imm 28 27 26))                       ; X28 = EC
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-not-svc *emit-pc*))
    (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 28 27 23))
    (emit (a64-cmp-w-imm 28 +svc-imm-done+))
    (let ((b-not-7f *emit-pc*))
      (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))                     ; SPSR_EL1
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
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
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2640000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (let ((lbl *emit-pc*))
          (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
      (emit (a64-b 0))
      (let ((lbl *emit-pc*))
        (patch32 b-not-7f (a64-b-ne (ash (- lbl b-not-7f) -2)))))
    (let ((lbl *emit-pc*))
      (patch32 b-not-svc (a64-b-ne (ash (- lbl b-not-svc) -2)))))
  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  ;; Clear shared mailbox and result banks
  (dotimes (i 768)
    (w32 (+ +shared+ (* i 4)) 0))
  ;; Sentinel so 0-valued checks are proven written live
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-cptr-el3+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-cptr-el2+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (seed-neon-inputs)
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
  (check "All 4 cores booted EL3 -> EL2h -> EL1h -> EL0t with FP/SIMD enabled"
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
               (r32 (+ +shared+ +mb-el0-seen+ 12))
               (r32 (+ +shared+ +mb-cptr-el3+ 0))
               (r32 (+ +shared+ +mb-cptr-el3+ 4))
               (r32 (+ +shared+ +mb-cptr-el3+ 8))
               (r32 (+ +shared+ +mb-cptr-el3+ 12))
               (r32 (+ +shared+ +mb-cptr-el2+ 0))
               (r32 (+ +shared+ +mb-cptr-el2+ 4))
               (r32 (+ +shared+ +mb-cptr-el2+ 8))
               (r32 (+ +shared+ +mb-cptr-el2+ 12))
               (r32 (+ +shared+ +mb-cpacr-el1+ 0))
               (r32 (+ +shared+ +mb-cpacr-el1+ 4))
               (r32 (+ +shared+ +mb-cpacr-el1+ 8))
               (r32 (+ +shared+ +mb-cpacr-el1+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 1 1 1
               0 0 0 0
               0 0 0 0
               +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+))
  ;; 1) LD3/ST3 check across all 4 cores
  (let ((ld3-ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100)))
            (ib (+ +data-base+ +in-rgb-base+ (* c #x30))))
        (dotimes (p 16)
          (let* ((want-r (logand (+ #x10 (* c #x10) p) #xFF))
                 (want-g (logand (+ #x40 (* c #x08) (* p 2)) #xFF))
                 (want-b (logand (+ #x80 (* c #x04) (* p 3)) #xFF))
                 (got-r (logand (ash (r32 (+ rb +out-ld3-r+ (logand p #xFC))) (* -8 (logand p 3))) #xFF))
                 (got-g (logand (ash (r32 (+ rb +out-ld3-g+ (logand p #xFC))) (* -8 (logand p 3))) #xFF))
                 (got-b (logand (ash (r32 (+ rb +out-ld3-b+ (logand p #xFC))) (* -8 (logand p 3))) #xFF)))
            (when (or (/= got-r want-r) (/= got-g want-g) (/= got-b want-b))
              (setq ld3-ok nil))))
        (dotimes (w 12)
          (when (/= (r32 (+ rb +out-st3-0+ (* w 4))) (r32 (+ ib (* w 4))))
            (setq ld3-ok nil)))))
    (check "4-core NEON LD3/ST3 3-element RGB deinterleave + reinterleave" ld3-ok t))
  ;; 2) SMULL/UMULL/SHRN/SQXTN/UQXTN check across all 4 cores
  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ rb +out-smull+)) '(#xFFFB6C20 #xFFF0BDC0 #x0001D4C0 #x0000FFFE)))
                  (not (equal (read-vec4 (+ rb +out-umull+)) '(#x01276C20 #x07C0BDC0 #xFD45D4C0 #x0000FFFE)))
                  (not (equal (read-vec4 (+ rb +out-shrn+))  '(#xF0BDFB6C #x00FF01D4 #x80007FFF #xFB2E04D2)))
                  (not (equal (read-vec4 (+ rb +out-uqxtn+)) '(#xFFFF9C40 #xFFFF04D2 #x00000000 #x00000000))))
          (setq ok nil))))
    (check "4-core NEON SMULL/UMULL widening + SHRN/SQXTN/UQXTN narrowing" ok t))
  ;; 3) CNT/RBIT/REV32/REV16 check across all 4 cores
  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ rb +out-cnt+))   '(#x08010100 #x04040404 #x04040302 #x05060504)))
                  (not (equal (read-vec4 (+ rb +out-rbit+))  '(#xFF018000 #x55AA0FF0 #x1E6A2C48 #x8F7B3D59)))
                  (not (equal (read-vec4 (+ rb +out-rev32+)) '(#x000180FF #x0FF055AA #x12345678 #x9ABCDEF1)))
                  (not (equal (read-vec4 (+ rb +out-rev16+)) '(#x80FF0001 #x55AA0FF0 #x56781234 #xDEF19ABC))))
          (setq ok nil))))
    (check "4-core NEON CNT/RBIT/REV32/REV16 bit and byte permutes" ok t))
  ;; 4) BSL/BIT/BIF check across all 4 cores
  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100)))
            (r2 (+ +res2-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ rb +out-bsl+)) '(#xE4275215 #x48563455 #xE8FABE9B #x01FDEAC5)))
                  (not (equal (read-vec4 (+ rb +out-bit+)) '(#x45A30751 #x0BDE24FD #xC8BAEA99 #x18FDFAE7)))
                  (not (equal (read-vec4 (+ r2 +out-bif+)) '(#x543A2AB0 #xB0654257 #x1C250281 #x66BFCFDD))))
          (setq ok nil))))
    (check "4-core NEON BSL/BIT/BIF bitwise vector select" ok t))
  ;; 5) CMGT/CMEQ + FMAX/FMIN/FCMEQ check across all 4 cores
  (let ((ok t))
    (dotimes (c 4)
      (let ((r2 (+ +res2-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ r2 +out-cmgt+))  '(#xFFFFFFFF #x00000000 #x00000000 #xFFFFFFFF)))
                  (not (equal (read-vec4 (+ r2 +out-cmeq+))  '(#x00000000 #xFFFFFFFF #x00000000 #x00000000)))
                  (not (equal (read-vec4 (+ r2 +out-fmax+))  '(#x40400000 #xC0200000 #x40800000 #x3F000000)))
                  (not (equal (read-vec4 (+ r2 +out-fmin+))  '(#x3FC00000 #xC0200000 #xBF800000 #x3E800000)))
                  (not (equal (read-vec4 (+ r2 +out-fcmeq+)) '(#x00000000 #xFFFFFFFF #x00000000 #x00000000))))
          (setq ok nil))))
    (check "4-core NEON CMGT/CMEQ (4S) and FMAX/FMIN/FCMEQ (4S float32)" ok t))
  ;; 6) Clean EL0t SVC #0x7F completion & PMC_SCRATCH3/4 marker
  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-el0-spsr+ 0))
               (r32 (+ +shared+ +mb-el0-spsr+ 4))
               (r32 (+ +shared+ +mb-el0-spsr+ 8))
               (r32 (+ +shared+ +mb-el0-spsr+ 12))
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
  (format t "nx_coldboot_smp4_neon_adv_widen_narrow_bsl_slice264: all passed~%"))

(run-test)
