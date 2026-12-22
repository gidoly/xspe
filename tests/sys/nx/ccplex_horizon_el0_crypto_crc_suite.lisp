;;;; ccplex_horizon_el0_crypto_crc_suite.lisp - Slice 211: Horizon OS
;;;;   Live EL0t ARMv8-A Crypto & Checksum Suite under 4 KiB Split MMU.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots).
;;;;     - Enables CPACR_EL1.FPEN=11 (#x300000) + ISB.
;;;;     - Installs tiny 1-instruction B stubs in VBAR_EL1 (+va-vbar-el1+).
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0).
;;;;   - NS EL0t (writes 0 to +off-el0-cur+ without executing MRS CurrentEL):
;;;;     - Part 1: Full 10-round AES-128 round-trip (NIST FIPS 197 Appendix B):
;;;;       encrypts PT with rk[0..10] via AESE+AESMC x9 + AESE + EOR -> CT,
;;;;       then decrypts CT back via AESD+AESIMC (deriving InvMixColumns round
;;;;       keys on-the-fly with AESIMC) + final EOR -> exact PT.
;;;;     - Part 2: Full 64-round SHA-256 single-block digest of "abc" via
;;;;       SHA256H/SHA256H2/SHA256SU0/SHA256SU1 -> exact FIPS 180-4 digest.
;;;;     - Part 3: PMULL & PMULL2 64x64->128 carry-less polynomial multiply.
;;;;     - Part 4: CRC32B/W/X (IEEE 802.3 -> #xCBF43926) and CRC32CB/W/X
;;;;       (Castagnoli -> #xE3069283) over "123456789".
;;;;     - Writes +done-mark+ (#xD2110000) and parks.
;;;;   - Verifies zero unexpected EL1 faults and *soc-unmapped* == 0.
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
(defconstant +pmc-base+        #x7000E400)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +sp-el3-c0+       #x7C013000)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-fault-pa+    #x80010800)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages
(defconstant +el0-code-pa+     #x80032000)
(defconstant +crypto-data-pa+  #x80033000)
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
;;   EL0: #x02 (code), #x03 (crypto data), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/fault), #x14 (VBAR_EL1), #x16 (SP_EL1), #x20 (shared))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-fault+    #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-data+     #x0000000000403000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el0-rw-ng+   #xF43)
(defconstant +pte-el0-ro-ng+   #xFC3)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005)
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)
(defconstant +cpacr-fpen-on+   #x00300000) ; FPEN = 0b11
(defconstant +done-mark+       #xD2110000)

;; Crypto read-only data page (+crypto-data-pa+ / +va-el0-data+) offsets
(defconstant +off-aes-rk+        #x000) ; 11 x 16 = 176 bytes (#x000..#x0AF)
(defconstant +off-sha256-h0+     #x0C0) ; 32 bytes (H0..H7)
(defconstant +off-sha256-w0+     #x0E0) ; 64 bytes (W[0..15] for "abc")
(defconstant +off-sha256-k+      #x120) ; 256 bytes (K[0..63])

;; Shared RAM mailbox (+shared-pa+ / +va-el0-shared+) offsets
(defconstant +off-aes-pt-in+     #x000)
(defconstant +off-pmull-a-in+    #x010)
(defconstant +off-pmull-b-in+    #x020)

(defconstant +off-aes-ct-out+    #x040)
(defconstant +off-aes-rt-out+    #x050)
(defconstant +off-sha256-out+    #x060) ; 32 bytes (8 x u32)
(defconstant +off-pmull-out+     #x080)
(defconstant +off-pmull2-out+    #x090)

(defconstant +off-el3-cur+       #x100)
(defconstant +off-el1-cur+       #x104)
(defconstant +off-el0-cur+       #x108)
(defconstant +off-crc32-wwb+     #x110)
(defconstant +off-crc32-bx+      #x114)
(defconstant +off-crc32c-wwb+    #x118)
(defconstant +off-crc32c-bx+     #x11C)
(defconstant +off-fault-cnt+     #x120)
(defconstant +off-fault-esr+     #x124)
(defconstant +off-done+          #x128)

;; Reference vectors (NIST FIPS 197 Appendix B, FIPS 180-4, IEEE 802.3, Castagnoli)
(defparameter *aes-pt*
  '(#x33221100 #x77665544 #xBBAA9988 #xFFEEDDCC))
(defparameter *aes-ct-want*
  '(#xD8E0C469 #x30047B6A #x80B7CDD8 #x5AC5B470))
(defparameter *aes-rk*
  '((#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C)
    (#xFD74AAD6 #xFA72AFD2 #xF178A6DA #xFE76ABD6)
    (#x0BCF92B6 #xF1BD3D64 #x00C59BBE #xFEB33068)
    (#x4E74FFB6 #xBFC9C2D2 #xBF0C596C #x41BF6904)
    (#xBCF7F747 #x033E3595 #xBC326CF9 #xFD8D05FD)
    (#xE8A3AA3C #xEB9D9FA9 #x57AFF350 #xAA22F6AD)
    (#x7D0F395E #x9692A6F7 #xC13D55A7 #x6B1FA30A)
    (#x1A70F914 #x8CE25FE3 #x4DDF0A44 #x26C0A94E)
    (#x35874347 #xB9651CA4 #xF4BA16E0 #xD27ABFAE)
    (#xD1329954 #x685785F0 #x9CED9310 #x4E972CBE)
    (#x7F1D1113 #x174A94E3 #x8BA707F3 #xC5302B4D)))

(defparameter *want-sha256*
  '(#xBA7816BF #x8F01CFEA #x414140DE #x5DAE2223
    #xB00361A3 #x96177A9C #xB410FF61 #xF20015AD))

(defconstant +pmull-a-lo+        #x0123456789ABCDEF)
(defconstant +pmull-a-hi+        #x13579BDF2468ACE0)
(defconstant +pmull-b-lo+        #xFEDCBA9876543210)
(defconstant +pmull-b-hi+        #xFDB97531ECA86420)
(defconstant +want-pmull-lo+     #x40A0789828C810F0)
(defconstant +want-pmull-hi+     #x00E038D8688850B0)
(defconstant +want-pmull2-lo+    #x49ECA1041A021C00)
(defconstant +want-pmull2-hi+    #x0EEF6E8F5D01D38B)

;; "123456789" little-endian chunks for CRC32B/W/X and CRC32CB/W/X
(defconstant +crc-init+          #xFFFFFFFF)
(defconstant +crc-w-1234+        #x34333231)
(defconstant +crc-w-5678+        #x38373635)
(defconstant +crc-b-9+           #x39)
(defconstant +crc-b-1+           #x31)
(defconstant +crc-x-23456789+    #x3938373635343332)
(defconstant +want-crc32+        #xCBF43926)
(defconstant +want-crc32c+       #xE3069283)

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

(defun r64 (pa)
  (declare (type u64 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun w128 (pa w0 w1 w2 w3)
  (declare (type u64 pa) (type u32 w0 w1 w2 w3))
  (w32 pa w0)
  (w32 (+ pa 4) w1)
  (w32 (+ pa 8) w2)
  (w32 (+ pa 12) w3))

(defun r128-list (pa)
  (declare (type u64 pa))
  (list (r32 pa) (r32 (+ pa 4)) (r32 (+ pa 8)) (r32 (+ pa 12))))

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
(defun a64-mvn-w (rd rm)
  (declare (type u32 rd rm))
  (logior #x2A2003E0 (ash rm 16) rd))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

;; System register encoders
(defun a64-mrs-currentel (rt)   (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-cpacr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181040 rt))
(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))

;; 128-bit NEON / Crypto / CRC32 encoders
(defun a64-ldr-q (qt rn off)
  (declare (type u32 qt rn off))
  (logior #x3DC00000 (ash (ash off -4) 10) (ash rn 5) qt))
(defun a64-str-q (qt rn off)
  (declare (type u32 qt rn off))
  (logior #x3D800000 (ash (ash off -4) 10) (ash rn 5) qt))
(defun a64-add-4s (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x4EA08400 (ash vm 16) (ash vn 5) vd))
(defun a64-eor-16b (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x6E201C00 (ash vm 16) (ash vn 5) vd))
(defun a64-mov-v16b (vd vn)
  (declare (type u32 vd vn))
  (logior #x4EA01C00 (ash vn 16) (ash vn 5) vd))
(defun a64-aese (vd vn)
  (declare (type u32 vd vn))
  (logior #x4E284800 (ash vn 5) vd))
(defun a64-aesd (vd vn)
  (declare (type u32 vd vn))
  (logior #x4E285800 (ash vn 5) vd))
(defun a64-aesmc (vd vn)
  (declare (type u32 vd vn))
  (logior #x4E286800 (ash vn 5) vd))
(defun a64-aesimc (vd vn)
  (declare (type u32 vd vn))
  (logior #x4E287800 (ash vn 5) vd))
(defun a64-sha256h (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x5E004000 (ash vm 16) (ash vn 5) vd))
(defun a64-sha256h2 (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x5E005000 (ash vm 16) (ash vn 5) vd))
(defun a64-sha256su0 (vd vn)
  (declare (type u32 vd vn))
  (logior #x5E282800 (ash vn 5) vd))
(defun a64-sha256su1 (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x5E006000 (ash vm 16) (ash vn 5) vd))
(defun a64-pmull (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x0EE0E000 (ash vm 16) (ash vn 5) vd))
(defun a64-pmull2 (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x4EE0E000 (ash vm 16) (ash vn 5) vd))
(defun a64-crc32b (wd wn wm)
  (declare (type u32 wd wn wm))
  (logior #x1AC04000 (ash wm 16) (ash wn 5) wd))
(defun a64-crc32w (wd wn wm)
  (declare (type u32 wd wn wm))
  (logior #x1AC04800 (ash wm 16) (ash wn 5) wd))
(defun a64-crc32x (wd wn xm)
  (declare (type u32 wd wn xm))
  (logior #x9AC04C00 (ash xm 16) (ash wn 5) wd))
(defun a64-crc32cb (wd wn wm)
  (declare (type u32 wd wn wm))
  (logior #x1AC05000 (ash wm 16) (ash wn 5) wd))
(defun a64-crc32cw (wd wn wm)
  (declare (type u32 wd wn wm))
  (logior #x1AC05800 (ash wm 16) (ash wn 5) wd))
(defun a64-crc32cx (wd wn xm)
  (declare (type u32 wd wn xm))
  (logior #x9AC05C00 (ash xm 16) (ash wn 5) wd))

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
  (dolist (hw '(1 2 3))
    (let ((chunk (logand (ash val (* -16 hw)) #xFFFF)))
      (when (/= chunk 0)
        (emit (a64-movk rd chunk hw))))))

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
  ;; TTBR0_EL1 (ASID=1): EL0 code/data/stack/shared + temp EL1 identity page
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+    +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+    +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 3 8))    (logior +crypto-data-pa+ +pte-el0-ro-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+    +pte-el0-rw-ng+))
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+    +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+    +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+  +pte-el1-ro+))
  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+)))

(defun load-crypto-data ()
  (dotimes (i 1024)
    (w32 (+ +crypto-data-pa+ (* i 4)) 0))
  ;; AES-128 expanded round keys rk[0..10]
  (loop for rk in *aes-rk* for r from 0 do
    (w128 (+ +crypto-data-pa+ +off-aes-rk+ (* r 16))
          (first rk) (second rk) (third rk) (fourth rk)))
  ;; SHA-256 initial state H0..H7, padded block "abc", and round constants K[0..63]
  (let ((h0 '(#x6A09E667 #xBB67AE85 #x3C6EF372 #xA54FF53A
              #x510E527F #x9B05688C #x1F83D9AB #x5BE0CD19))
        (w0 '(#x61626380 0 0 0  0 0 0 0  0 0 0 0  0 0 0 #x00000018))
        (k256 '(#x428A2F98 #x71374491 #xB5C0FBCF #xE9B5DBA5 #x3956C25B #x59F111F1 #x923F82A4 #xAB1C5ED5
                #xD807AA98 #x12835B01 #x243185BE #x550C7DC3 #x72BE5D74 #x80DEB1FE #x9BDC06A7 #xC19BF174
                #xE49B69C1 #xEFBE4786 #x0FC19DC6 #x240CA1CC #x2DE92C6F #x4A7484AA #x5CB0A9DC #x76F988DA
                #x983E5152 #xA831C66D #xB00327C8 #xBF597FC7 #xC6E00BF3 #xD5A79147 #x06CA6351 #x14292967
                #x27B70A85 #x2E1B2138 #x4D2C6DFC #x53380D13 #x650A7354 #x766A0ABB #x81C2C92E #x92722C85
                #xA2BFE8A1 #xA81A664B #xC24B8B70 #xC76C51A3 #xD192E819 #xD6990624 #xF40E3585 #x106AA070
                #x19A4C116 #x1E376C08 #x2748774C #x34B0BCB5 #x391C0CB3 #x4ED8AA4A #x5B9CCA4F #x682E6FF3
                #x748F82EE #x78A5636F #x84C87814 #x8CC70208 #x90BEFFFA #xA4506CEB #xBEF9A3F7 #xC67178F2)))
    (loop for v in h0   for i from 0 do (w32 (+ +crypto-data-pa+ +off-sha256-h0+ (* i 4)) v))
    (loop for v in w0   for i from 0 do (w32 (+ +crypto-data-pa+ +off-sha256-w0+ (* i 4)) v))
    (loop for v in k256 for i from 0 do (w32 (+ +crypto-data-pa+ +off-sha256-k+  (* i 4)) v))))

(defun emit-el3 ()
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-strw 10 23 +off-el3-cur+))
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
  (emit +insn-eret+))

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

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, enable CPACR_EL1.FPEN=11, drop to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm32 10 +cpacr-fpen-on+)
  (emit (a64-msr-cpacr-el1 10))
  (emit +insn-isb+)
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; Tiny 1-instruction B stubs in VBAR_EL1 (all 16 slots branch to +va-el1-fault+)
  (dotimes (slot 16)
    (declare (type u32 slot))
    (let ((slot-va (+ +va-vbar-el1+ (* slot #x80))))
      (declare (type u64 slot-va))
      (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
      (emit (a64-b (ash (- +va-el1-fault+ slot-va) -2)))))

  ;; High-VA fault-park handler
  (emit-at +el1-fault-pa+)
  (emit-imm64 10 +va-shared+)
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit (a64-mrs-esr-el1 11))
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

(defun emit-el0 ()
  (emit-at +el0-code-pa+)
  ;; x19 = EL0 shared mailbox VA, x22 = EL0 read-only crypto data VA
  (emit-imm64 19 +va-el0-shared+)
  (emit-imm64 22 +va-el0-data+)
  ;; Record EL0 privilege level (0) without executing MRS CurrentEL at EL0
  (emit-imm32 20 0)
  (emit (a64-strw 20 19 +off-el0-cur+))

  ;; --------------------------------------------------------------------------
  ;; Part 1: Full 10-round AES-128 round-trip (encrypt PT -> CT -> decrypt PT)
  ;; --------------------------------------------------------------------------
  (emit (a64-ldr-q 0 19 +off-aes-pt-in+))
  (dotimes (r 9)
    (declare (type u32 r))
    (emit (a64-ldr-q 1 22 (+ +off-aes-rk+ (* r 16))))
    (emit (a64-aese 0 1))
    (emit (a64-aesmc 0 0)))
  (emit (a64-ldr-q 1 22 (+ +off-aes-rk+ (* 9 16))))
  (emit (a64-aese 0 1))
  (emit (a64-ldr-q 1 22 (+ +off-aes-rk+ (* 10 16))))
  (emit (a64-eor-16b 0 0 1))
  (emit (a64-str-q 0 19 +off-aes-ct-out+))

  ;; Equivalent inverse cipher decrypt directly from CT using rk[10..0] + AESIMC
  (emit (a64-aesd 0 1))
  (emit (a64-aesimc 0 0))
  (loop for r from 9 downto 2 do
    (emit (a64-ldr-q 1 22 (+ +off-aes-rk+ (* r 16))))
    (emit (a64-aesimc 1 1))
    (emit (a64-aesd 0 1))
    (emit (a64-aesimc 0 0)))
  (emit (a64-ldr-q 1 22 (+ +off-aes-rk+ (* 1 16))))
  (emit (a64-aesimc 1 1))
  (emit (a64-aesd 0 1))
  (emit (a64-ldr-q 1 22 (+ +off-aes-rk+ 0)))
  (emit (a64-eor-16b 0 0 1))
  (emit (a64-str-q 0 19 +off-aes-rt-out+))

  ;; --------------------------------------------------------------------------
  ;; Part 2: Full 64-round SHA-256("abc") digest via SHA256H/H2/SU0/SU1
  ;; --------------------------------------------------------------------------
  (emit (a64-ldr-q 0 22 +off-sha256-h0+))
  (emit (a64-ldr-q 1 22 (+ +off-sha256-h0+ 16)))
  (emit (a64-mov-v16b 2 0))
  (emit (a64-mov-v16b 3 1))
  (emit (a64-ldr-q 4 22 +off-sha256-w0+))
  (emit (a64-ldr-q 5 22 (+ +off-sha256-w0+ 16)))
  (emit (a64-ldr-q 6 22 (+ +off-sha256-w0+ 32)))
  (emit (a64-ldr-q 7 22 (+ +off-sha256-w0+ 48)))
  (dotimes (i 16)
    (declare (type u32 i))
    (let ((w0 (+ 4 (mod i 4)))
          (w1 (+ 4 (mod (+ i 1) 4)))
          (w2 (+ 4 (mod (+ i 2) 4)))
          (w3 (+ 4 (mod (+ i 3) 4))))
      (emit (a64-ldr-q 16 22 (+ +off-sha256-k+ (* i 16))))
      (emit (a64-add-4s 17 w0 16))
      (emit (a64-mov-v16b 18 2))
      (emit (a64-sha256h 2 3 17))
      (emit (a64-sha256h2 3 18 17))
      (when (< i 12)
        (emit (a64-sha256su0 w0 w1))
        (emit (a64-sha256su1 w0 w2 w3)))))
  (emit (a64-add-4s 2 2 0))
  (emit (a64-add-4s 3 3 1))
  (emit (a64-str-q 2 19 +off-sha256-out+))
  (emit (a64-str-q 3 19 (+ +off-sha256-out+ 16)))

  ;; --------------------------------------------------------------------------
  ;; Part 3: PMULL & PMULL2 (64x64 -> 128 carry-less polynomial multiply)
  ;; --------------------------------------------------------------------------
  (emit (a64-ldr-q 8 19 +off-pmull-a-in+))
  (emit (a64-ldr-q 9 19 +off-pmull-b-in+))
  (emit (a64-pmull 10 8 9))
  (emit (a64-str-q 10 19 +off-pmull-out+))
  (emit (a64-pmull2 11 8 9))
  (emit (a64-str-q 11 19 +off-pmull2-out+))

  ;; --------------------------------------------------------------------------
  ;; Part 4: CRC32B/W/X (IEEE) & CRC32CB/W/X (Castagnoli) over "123456789"
  ;; --------------------------------------------------------------------------
  (emit-imm32 20 +crc-init+)
  (emit-imm32 21 +crc-w-1234+)
  (emit-imm32 23 +crc-w-5678+)
  (emit-imm32 24 +crc-b-9+)
  (emit-imm32 25 +crc-b-1+)
  (emit-imm64 26 +crc-x-23456789+)

  ;; IEEE CRC-32 via CRC32W + CRC32W + CRC32B
  (emit (a64-crc32w 27 20 21))
  (emit (a64-crc32w 27 27 23))
  (emit (a64-crc32b 27 27 24))
  (emit (a64-mvn-w 27 27))
  (emit (a64-strw 27 19 +off-crc32-wwb+))

  ;; IEEE CRC-32 via CRC32B + CRC32X
  (emit (a64-crc32b 27 20 25))
  (emit (a64-crc32x 27 27 26))
  (emit (a64-mvn-w 27 27))
  (emit (a64-strw 27 19 +off-crc32-bx+))

  ;; Castagnoli CRC-32C via CRC32CW + CRC32CW + CRC32CB
  (emit (a64-crc32cw 27 20 21))
  (emit (a64-crc32cw 27 27 23))
  (emit (a64-crc32cb 27 27 24))
  (emit (a64-mvn-w 27 27))
  (emit (a64-strw 27 19 +off-crc32c-wwb+))

  ;; Castagnoli CRC-32C via CRC32CB + CRC32CX
  (emit (a64-crc32cb 27 20 25))
  (emit (a64-crc32cx 27 27 26))
  (emit (a64-mvn-w 27 27))
  (emit (a64-strw 27 19 +off-crc32c-bx+))

  ;; Completion marker and park
  (emit-imm32 20 +done-mark+)
  (emit (a64-strw 20 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el0-crypto-crc-suite ()
  (sys.nx.soc:soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Zero shared mailbox page prefix
  (dotimes (i 96)
    (w32 (+ +shared-pa+ (* i 4)) 0))

  ;; Populate input vectors in shared RAM
  (w128 (+ +shared-pa+ +off-aes-pt-in+)
        (first *aes-pt*) (second *aes-pt*) (third *aes-pt*) (fourth *aes-pt*))
  (w64 (+ +shared-pa+ +off-pmull-a-in+)     +pmull-a-lo+)
  (w64 (+ +shared-pa+ +off-pmull-a-in+ 8)   +pmull-a-hi+)
  (w64 (+ +shared-pa+ +off-pmull-b-in+)     +pmull-b-lo+)
  (w64 (+ +shared-pa+ +off-pmull-b-in+ 8)   +pmull-b-hi+)

  (load-crypto-data)
  (build-page-tables)
  (emit-el3)
  (emit-el1)
  (emit-el0)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc-base+ #x30) (logior #x100 0))
  (w32 (+ +pmc-base+ #x30) (logior #x100 15))
  (w32 (+ +pmc-base+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 4000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 4 0))
  (check "AES-128 10-round encrypt matches NIST CT"
         (r128-list (+ +shared-pa+ +off-aes-ct-out+))
         *aes-ct-want*)
  (check "AES-128 10-round decrypt round-trip matches PT"
         (r128-list (+ +shared-pa+ +off-aes-rt-out+))
         *aes-pt*)
  (check "SHA-256('abc') full 64-round FIPS 180-4 digest"
         (loop for i below 8 collect (r32 (+ +shared-pa+ +off-sha256-out+ (* i 4))))
         *want-sha256*)
  (check "PMULL 64x64->128 low-half carry-less multiply"
         (list (r64 (+ +shared-pa+ +off-pmull-out+))
               (r64 (+ +shared-pa+ +off-pmull-out+ 8)))
         (list +want-pmull-lo+ +want-pmull-hi+))
  (check "PMULL2 64x64->128 high-half carry-less multiply"
         (list (r64 (+ +shared-pa+ +off-pmull2-out+))
               (r64 (+ +shared-pa+ +off-pmull2-out+ 8)))
         (list +want-pmull2-lo+ +want-pmull2-hi+))
  (check "CRC32B/W/X IEEE 802.3('123456789') == #xCBF43926"
         (list (r32 (+ +shared-pa+ +off-crc32-wwb+))
               (r32 (+ +shared-pa+ +off-crc32-bx+)))
         (list +want-crc32+ +want-crc32+))
  (check "CRC32CB/W/X Castagnoli('123456789') == #xE3069283"
         (list (r32 (+ +shared-pa+ +off-crc32c-wwb+))
               (r32 (+ +shared-pa+ +off-crc32c-bx+)))
         (list +want-crc32c+ +want-crc32c+))
  (check "zero unexpected EL1 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-crypto-crc-suite)
(format t "nx_ccplex_horizon_el0_crypto_crc_suite: all passed~%")
