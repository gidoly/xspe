;;;; ccplex_horizon_el0_svc_smc_se.lisp - Slice 138: Horizon Kernel
;;;;   Live EL0 -> EL1 SVC -> EL3 SecMon SMC Hardware SE AES-128-CBC & SHA-256 Service.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+):
;;;;     - Programs SE keyslot 0 with NIST SP 800-38A AES-128 key + IV and
;;;;       sticky-locks SE_CRYPTO_KEYTABLE_ACCESS[0] to #x7C.
;;;;     - Installs VBAR_EL3 with a live SMC handler (EC == #x17):
;;;;       - SMC #1 (x0=src_pa, x1=dst_pa): runs live SE AES-128-CBC encrypt on
;;;;         the 16-byte block at src_pa -> dst_pa, increments smc-aes-cnt,
;;;;         returns 0 in x0, ERET.
;;;;       - SMC #2 (x0=src_pa, x1=len, x2=dst_pa): runs live SE SHA-256 on
;;;;         src_pa (len bytes), writes the 32-byte digest to dst_pa, increments
;;;;         smc-sha-cnt, returns 0 in x0, ERET.
;;;;     - Sets HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000, ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, collision-free
;;;;       (va >> 12) & #x3F TLB slots) and installs VBAR_EL1 with a live SVC
;;;;       handler (EC == #x15):
;;;;       - SVC #1: translates EL0 buffer VAs to PAs, forwards via SMC #1,
;;;;         increments svc-cnt, returns x0, ERET to EL0.
;;;;       - SVC #2: translates EL0 buffer VAs to PAs, forwards via SMC #2,
;;;;         increments svc-cnt, returns x0, ERET to EL0.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0, TPIDRRO_EL0=#xC0001380).
;;;;   - NS EL0t:
;;;;     - Writes the 16-byte NIST AES-128-CBC plaintext and 3-byte "abc" into
;;;;       its mapped shared buffer.
;;;;     - Issues SVC #1 -> EL1 -> SMC #1 -> EL3 SE AES-128-CBC encrypt, checks
;;;;       first and last ciphertext words.
;;;;     - Issues SVC #2 -> EL1 -> SMC #2 -> EL3 SE SHA-256("abc"), checks first
;;;;       and last digest words.
;;;;     - Writes done marker #xD1380000 and parks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc+             #x7000E400)
(defconstant +se+              #x70012000)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +vbar-el3+        #x7C011000)
(defconstant +el3-smc-handler+ #x7C012000)
(defconstant +sp-el3-c0+       #x7C013000)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-svc-pa+      #x80010800)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)
(defconstant +se-in-ll+        #x80021000)
(defconstant +se-out-ll+       #x80021040)

;; EL0 backing physical pages
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-stk-pa+      #x80034000)

;; Split Stage-1 MMU page tables (4 KiB granule, T0SZ=25, T1SZ=25, AS=0)
(defconstant +pt0-l1+          #x80040000)
(defconstant +pt0-l2-lo+       #x80041000)
(defconstant +pt0-l3-lo+       #x80042000)
(defconstant +pt0-l2-id+       #x80043000)
(defconstant +pt0-l3-id+       #x80044000)
(defconstant +pt1-l1+          #x80060000)
(defconstant +pt1-l2+          #x80061000)
(defconstant +pt1-l3+          #x80062000)
(defconstant +ttbr0-asid1+     #x0001000080040000)

;; Virtual addresses (unique (va >> 12) & #x3F TLB slots:
;;   EL0: #x02 (code), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/svc), #x14 (VBAR_EL1), #x16 (SP_EL1), #x20 (shared))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-svc+      #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el0-rw-ng+   #xF43)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005)
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; SE constants
(defconstant +keyslot+         0)
(defconstant +se-kta0+         #x284) ; SE_CRYPTO_KEYTABLE_ACCESS[0]

;; Test values & sentinels
(defconstant +tpidrro-tag+     #xC0001380)
(defconstant +done-mark+       #xD1380000)
(defconstant +fail-mark+       #xBAD13800)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+     #x00)
(defconstant +off-el1-cur+     #x04)
(defconstant +off-el0-cur+     #x08)
(defconstant +off-svc-cnt+     #x0C)
(defconstant +off-smc-aes-cnt+ #x10)
(defconstant +off-smc-sha-cnt+ #x14)
(defconstant +off-esr-el1+     #x18)
(defconstant +off-esr-el3+     #x1C)
(defconstant +off-kta-init+    #x20)
(defconstant +off-kta-sticky+  #x24)
(defconstant +off-kta-after+   #x28)
(defconstant +off-el0-tpidrro+ #x2C)
(defconstant +off-aes-int+     #x30)
(defconstant +off-aes-err+     #x34)
(defconstant +off-sha-int+     #x38)
(defconstant +off-fault-cnt+   #x3C)
(defconstant +off-fault-esr+   #x40)
(defconstant +off-aes-svc-ret+ #x44)
(defconstant +off-sha-svc-ret+ #x48)
(defconstant +off-done+        #x4C)

;; Shared crypto buffers inside +shared-pa+ page
(defconstant +off-aes-pt+      #x80)
(defconstant +off-aes-ct+      #x90)
(defconstant +off-sha-in+      #xA0)
(defconstant +off-sha-out+     #xB0)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun w64 (pa v)
  (declare (type u64 pa v))
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

(defun read-words (pa count)
  (declare (type u64 pa) (type u32 count))
  (let ((res nil) (i count))
    (declare (type u32 i))
    (loop while (> i 0) do
      (setq i (- i 1))
      (setq res (cons (r32 (+ pa (* i 4))) res)))
    res))

;; NIST SP 800-38A F.2.1 CBC-AES128 (little-endian u32 words, 1 block)
;; and FIPS 180-4 SHA-256("abc").
(defun nist-key ()    '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defun nist-iv  ()    '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
(defun nist-pt  ()    '(#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373))
(defun nist-ct  ()    '(#xACAB4976 #x46B21981 #x9B8EE9CE #x7D19E912))
(defun nist-sha256 () '(#xBA7816BF #x8F01CFEA #x414140DE #x5DAE2223
                        #xB00361A3 #x96177A9C #xB410FF61 #xF20015AD))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-sub-x-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-lsl-w-3 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531D7000 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-svc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-mrs-currentel (rt)   (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))

(defun a64-msr-vbar-el3 (rt)    (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-mrs-esr-el3 (rt)     (declare (type u32 rt)) (logior #xD53E5200 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))

(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-dsb-ish+ #xD5033B9F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (declare (type u32 w1 w2 w3))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 13 val)
  (emit (a64-strw 13 base-reg off)))

(defun emit-se-key-w (base-reg slot word val)
  (declare (type u32 base-reg slot word val))
  (emit-mmio-w32 base-reg #x31C (logior (ash slot 4) word))
  (emit-mmio-w32 base-reg #x320 val))

(defun patch-b (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b (ash (- target-pa branch-pa) -2))))

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-ne (ash (- target-pa branch-pa) -2))))

(defun emit-fault-park (shared-addr is-va esr-insn)
  (declare (type u64 shared-addr) (type boolean is-va) (type u32 esr-insn))
  (if is-va
      (emit-imm64 10 shared-addr)
      (emit-imm32 10 (logand shared-addr +all+)))
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit esr-insn)
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; TTBR0_EL1 (ASID=1): EL0 code/stack/shared + temporary EL1 identity page
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+  +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+  +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+  +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+  +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))
  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+)))

(defun emit-el3 ()
  ;; Secure EL3 entry at +tzram-c0+
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit-imm32 10 +vbar-el3+)
  (emit (a64-msr-vbar-el3 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-strw 10 23 +off-el3-cur+))

  ;; Load NIST AES-128 key & IV into SE keyslot 0, then sticky-lock to #x7C
  (emit-imm32 22 +se+)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (w (nist-key))
      (emit-se-key-w 22 +keyslot+ i w)
      (setq i (+ i 1))))
  (let ((i 0))
    (declare (type u32 i))
    (dolist (w (nist-iv))
      (emit-se-key-w 22 +keyslot+ (+ 8 i) w)
      (setq i (+ i 1))))
  (emit-mmio-w32 22 +se-kta0+ #x7C)
  (emit (a64-ldrw 10 22 +se-kta0+))
  (emit (a64-strw 10 23 +off-kta-init+))
  (emit-mmio-w32 22 +se-kta0+ #x7F)
  (emit (a64-ldrw 10 22 +se-kta0+))
  (emit (a64-strw 10 23 +off-kta-sticky+))

  ;; Configure timer, HCR_EL2.RW=1, SCR_EL3=#x501, and ERET to NS EL1h
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm32 10 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 10))
  (emit-imm32 10 +spsr-el1h+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm32 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL3: slot 8 (+0x400) jumps to +el3-smc-handler+; others fault-park
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el3+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm32 10 +el3-smc-handler+)
          (emit (a64-br 10)))
        (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 11))))

  ;; Live EL3 SMC handler at +el3-smc-handler+ (plenty of space before +sp-el3-c0+)
  (emit-at +el3-smc-handler+)
  (let ((b-bad-ec 0) (b-not-1 0) (b-not-2 0))
    (declare (type u64 b-bad-ec b-not-1 b-not-2))
    (emit (a64-mrs-esr-el3 10))
    (emit-imm32 23 +shared-pa+)
    (emit (a64-strw 10 23 +off-esr-el3+))
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x17))
    (setq b-bad-ec *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Extract ISS = ESR_EL3 & #xFFFF into w11; save caller args x0/x1/x2
    (emit-imm32 13 #xFFFF)
    (emit (a64-and-w-reg 11 10 13))
    (emit (a64-orr-w-reg 19 0 0))
    (emit (a64-orr-w-reg 20 1 1))
    (emit (a64-orr-w-reg 21 2 2))
    (emit-imm32 22 +se+)
    (emit-imm32 24 +se-in-ll+)
    (emit-imm32 25 +se-out-ll+)

    ;; Check SMC #1: SE AES-128-CBC encrypt 16 bytes src_pa(w19) -> dst_pa(w20)
    (emit (a64-cmp-w-imm 11 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-mmio-w32 24 0 0)
    (emit (a64-strw 19 24 4))
    (emit-mmio-w32 24 8 16)
    (emit-mmio-w32 25 0 0)
    (emit (a64-strw 20 25 4))
    (emit-mmio-w32 25 8 16)
    (emit-mmio-w32 22 #x010 #x1001A)     ; W1C INT_STATUS
    (emit-mmio-w32 22 #x804 #x4)         ; W1C ERR_STATUS
    (emit-mmio-w32 22 #x014 (ash 1 12))  ; ALG_AES 128-bit encrypt, dst=memory
    (emit-mmio-w32 22 #x304 (logior (ash +keyslot+ 24) (ash 1 8) (ash 2 5) (ash 2 1)))
    (emit-mmio-w32 22 #x318 0)           ; 1 block (16 bytes)
    (emit-mmio-w32 22 #x018 +se-in-ll+)
    (emit-mmio-w32 22 #x024 +se-out-ll+)
    (emit-mmio-w32 22 #x008 1)           ; START
    (emit (a64-ldrw 13 22 #x010))
    (emit (a64-strw 13 23 +off-aes-int+))
    (emit (a64-ldrw 13 22 #x804))
    (emit (a64-strw 13 23 +off-aes-err+))
    (emit (a64-ldrw 13 23 +off-smc-aes-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 23 +off-smc-aes-cnt+))
    (emit-imm32 0 0)
    (emit +insn-eret+)

    ;; Check SMC #2: SE SHA-256 of len(w20) bytes at src_pa(w19) -> dst_pa(w21)
    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 11 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-mmio-w32 24 0 0)
    (emit (a64-strw 19 24 4))
    (emit (a64-strw 20 24 8))
    (emit-mmio-w32 22 #x010 #x1001A)     ; W1C INT_STATUS
    (emit-mmio-w32 22 #x014 (logior (ash 5 24) (ash 3 12) (ash 1 2))) ; SHA-256 -> HASH_REG
    (emit-mmio-w32 22 #x200 1)           ; HASH_INIT = 1
    (emit (a64-lsl-w-3 14 20))           ; bit_len = byte_len << 3
    (emit (a64-strw 14 22 #x204))        ; MSG_LENGTH[0]
    (emit-mmio-w32 22 #x208 0)
    (emit-mmio-w32 22 #x20C 0)
    (emit-mmio-w32 22 #x210 0)
    (emit (a64-strw 14 22 #x214))        ; MSG_LEFT[0]
    (emit-mmio-w32 22 #x218 0)
    (emit-mmio-w32 22 #x21C 0)
    (emit-mmio-w32 22 #x220 0)
    (emit-mmio-w32 22 #x018 +se-in-ll+)
    (emit-mmio-w32 22 #x008 1)           ; START
    (emit (a64-ldrw 13 22 #x010))
    (emit (a64-strw 13 23 +off-sha-int+))
    ;; Copy 8 digest words (32 bytes) from SE_HASH_RESULT_0..7 to dst_pa (x21)
    (dotimes (i 8)
      (declare (type u32 i))
      (emit (a64-ldrw 13 22 (+ #x030 (* i 4))))
      (emit (a64-strw 13 21 (* i 4))))
    (emit (a64-ldrw 13 23 +off-smc-sha-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 23 +off-smc-sha-cnt+))
    (emit-imm32 0 0)
    (emit +insn-eret+)

    ;; Unexpected EC or SMC immediate
    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-not-2 bad-pa)
      (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 11)))))

(defun emit-el1 ()
  ;; Identity boot stub: record CurrentEL, enable split MMU, jump to high VA
  (emit-at +el1-boot-pa+)
  (emit (a64-mrs-currentel 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +off-el1-cur+))
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +ttbr0-asid1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5))

  ;; High-VA EL1h setup: install VBAR_EL1, SP_EL1, ERET to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit +insn-isb+)
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +tpidrro-tag+)
  (emit (a64-msr-tpidrro-el0 10))
  (emit-imm32 10 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL1: slot 8 (+0x400) dispatches to high-VA SVC handler
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 10 +va-el1-svc+)
          (emit (a64-br 10)))
        (emit-fault-park +va-shared+ t (a64-mrs-esr-el1 11))))

  ;; High-VA EL1 SVC handler: check EC==#x15, translate EL0 VA -> PA, forward to EL3 SMC
  (emit-at +el1-svc-pa+)
  (let ((b-bad-ec 0) (b-not-1 0) (b-not-2 0) (b-done 0))
    (declare (type u64 b-bad-ec b-not-1 b-not-2 b-done))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-strw 10 12 +off-esr-el1+))
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x15))
    (setq b-bad-ec *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Extract ISS into w11; load VA base (x14) and PA base (x15)
    (emit-imm32 13 #xFFFF)
    (emit (a64-and-w-reg 11 10 13))
    (emit-imm64 14 +va-el0-shared+)
    (emit-imm32 15 +shared-pa+)

    ;; SVC #1: translate x0(src_va), x1(dst_va) -> PA, forward via SMC #1
    (emit (a64-cmp-w-imm 11 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-sub-x-reg 0 0 14))
    (emit (a64-add-x-reg 0 0 15))
    (emit (a64-sub-x-reg 1 1 14))
    (emit (a64-add-x-reg 1 1 15))
    (emit (a64-smc 1))
    (setq b-done *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #2: translate x0(src_va), x2(dst_va) -> PA, keep x1(len), forward via SMC #2
    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 11 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-sub-x-reg 0 0 14))
    (emit (a64-add-x-reg 0 0 15))
    (emit (a64-sub-x-reg 2 2 14))
    (emit (a64-add-x-reg 2 2 15))
    (emit (a64-smc 2))

    ;; Increment svc-cnt and ERET to EL0t
    (patch-b b-done *emit-pc*)
    (emit-imm64 12 +va-shared+)
    (emit (a64-ldrw 11 12 +off-svc-cnt+))
    (emit (a64-addw-imm 11 11 1))
    (emit (a64-strw 11 12 +off-svc-cnt+))
    (emit +insn-eret+)

    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-not-2 bad-pa)
      (emit-fault-park +va-shared+ t (a64-mrs-esr-el1 11)))))

(defun emit-el0 ()
  (emit-at +el0-code-pa+)
  (let ((b-f1 0) (b-f2 0) (b-f3 0) (b-f4 0) (b-f5 0) (b-f6 0))
    (declare (type u64 b-f1 b-f2 b-f3 b-f4 b-f5 b-f6))
    (emit-imm64 12 +va-el0-shared+)
    ;; Record EL0 level (0) and TPIDRRO_EL0
    (emit-imm32 10 0)
    (emit (a64-strw 10 12 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 12 +off-el0-tpidrro+))

    ;; Write 16-byte NIST AES-128-CBC plaintext into EL0 shared buffer
    (let ((i 0))
      (declare (type u32 i))
      (dolist (w (nist-pt))
        (emit-imm32 10 w)
        (emit (a64-strw 10 12 (+ +off-aes-pt+ (* i 4))))
        (setq i (+ i 1))))
    ;; Write 3-byte "abc" into EL0 shared buffer
    (emit-imm32 10 #x00636261)
    (emit (a64-strw 10 12 +off-sha-in+))

    ;; SVC #1: EL0 -> EL1 -> SMC #1 -> EL3 SE AES-128-CBC encrypt
    (emit-imm64 0 (+ +va-el0-shared+ +off-aes-pt+))
    (emit-imm64 1 (+ +va-el0-shared+ +off-aes-ct+))
    (emit (a64-svc 1))
    (emit-imm64 12 +va-el0-shared+)
    (emit (a64-strw 0 12 +off-aes-svc-ret+))
    (emit-imm32 8 0)
    (emit (a64-cmp-w-reg 0 8))
    (setq b-f1 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; Verify first and last ciphertext words match NIST SP 800-38A F.2.1
    (emit (a64-ldrw 9 12 +off-aes-ct+))
    (emit-imm32 8 #xACAB4976)
    (emit (a64-cmp-w-reg 9 8))
    (setq b-f2 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 9 12 (+ +off-aes-ct+ 12)))
    (emit-imm32 8 #x7D19E912)
    (emit (a64-cmp-w-reg 9 8))
    (setq b-f3 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; SVC #2: EL0 -> EL1 -> SMC #2 -> EL3 SE SHA-256("abc")
    (emit-imm64 0 (+ +va-el0-shared+ +off-sha-in+))
    (emit-imm32 1 3)
    (emit-imm64 2 (+ +va-el0-shared+ +off-sha-out+))
    (emit (a64-svc 2))
    (emit-imm64 12 +va-el0-shared+)
    (emit (a64-strw 0 12 +off-sha-svc-ret+))
    (emit-imm32 8 0)
    (emit (a64-cmp-w-reg 0 8))
    (setq b-f4 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; Verify first and last SHA-256("abc") words match FIPS 180-4
    (emit (a64-ldrw 9 12 +off-sha-out+))
    (emit-imm32 8 #xBA7816BF)
    (emit (a64-cmp-w-reg 9 8))
    (setq b-f5 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 9 12 (+ +off-sha-out+ 28)))
    (emit-imm32 8 #xF20015AD)
    (emit (a64-cmp-w-reg 9 8))
    (setq b-f6 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Success marker and park
    (emit-imm32 10 +done-mark+)
    (emit (a64-strw 10 12 +off-done+))
    (emit (a64-b 0))

    ;; Failure marker and park
    (let ((fail-pa *emit-pc*))
      (declare (type u64 fail-pa))
      (patch-b-ne b-f1 fail-pa)
      (patch-b-ne b-f2 fail-pa)
      (patch-b-ne b-f3 fail-pa)
      (patch-b-ne b-f4 fail-pa)
      (patch-b-ne b-f5 fail-pa)
      (patch-b-ne b-f6 fail-pa)
      (emit-imm32 10 +fail-mark+)
      (emit (a64-strw 10 12 +off-done+))
      (emit (a64-b 0)))))

(defun test-horizon-el0-svc-smc-se ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-el3)
  (emit-el1)
  (emit-el0)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 8000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  ;; Check sticky lock state after full run (Switch back to Secure view)
  (setq sys.nx.soc:*soc-ns* 0)
  (w32 (+ +se+ #x31C) (logior (ash +keyslot+ 4) 0))
  (let ((key0-readback (r32 (+ +se+ #x320)))
        (kta-after     (r32 (+ +se+ +se-kta0+))))
    (w32 (+ +shared-pa+ +off-kta-after+) kta-after)

    (check "completion marker (+done-mark+)"
           (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
    (check "privilege levels visited (EL3=12, EL1=4, EL0=0)"
           (list (r32 (+ +shared-pa+ +off-el3-cur+))
                 (r32 (+ +shared-pa+ +off-el1-cur+))
                 (r32 (+ +shared-pa+ +off-el0-cur+)))
           '(12 4 0))
    (check "service call counts (svc=2, smc-aes=1, smc-sha=1)"
           (list (r32 (+ +shared-pa+ +off-svc-cnt+))
                 (r32 (+ +shared-pa+ +off-smc-aes-cnt+))
                 (r32 (+ +shared-pa+ +off-smc-sha-cnt+)))
           '(2 1 1))
    (check "trap ESR ECs (SVC=#x15, SMC=#x17)"
           (list (ash (r32 (+ +shared-pa+ +off-esr-el1+)) -26)
                 (ash (r32 (+ +shared-pa+ +off-esr-el3+)) -26))
           '(#x15 #x17))
    (check "SE keyslot 0 sticky lock (#x7C) persisted and key readback is 0"
           (list (r32 (+ +shared-pa+ +off-kta-init+))
                 (r32 (+ +shared-pa+ +off-kta-sticky+))
                 (r32 (+ +shared-pa+ +off-kta-after+))
                 key0-readback)
           '(#x7C #x7C #x7C 0))
    (check "AES-128-CBC ciphertext matches NIST SP 800-38A F.2.1"
           (list (r32 (+ +shared-pa+ +off-aes-svc-ret+))
                 (r32 (+ +shared-pa+ +off-aes-int+))
                 (r32 (+ +shared-pa+ +off-aes-err+))
                 (read-words (+ +shared-pa+ +off-aes-ct+) 4))
           (list 0 #x1A 0 (nist-ct)))
    (check "SHA-256(\"abc\") digest matches FIPS 180-4"
           (list (r32 (+ +shared-pa+ +off-sha-svc-ret+))
                 (r32 (+ +shared-pa+ +off-sha-int+))
                 (read-words (+ +shared-pa+ +off-sha-out+) 8))
           (list 0 #x1A (nist-sha256)))
    (check "TPIDRRO_EL0 preserved in EL0"
           (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
    (check "zero unexpected faults"
           (list (r32 (+ +shared-pa+ +off-fault-cnt+))
                 (r32 (+ +shared-pa+ +off-fault-esr+)))
           '(0 0))
    (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)))

(test-horizon-el0-svc-smc-se)
(format t "nx_ccplex_horizon_el0_svc_smc_se: all passed~%")
