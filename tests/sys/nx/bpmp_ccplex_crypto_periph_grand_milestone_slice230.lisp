;;;; bpmp_ccplex_crypto_periph_grand_milestone_slice230.lisp - Grand Milestone Slice 230:
;;;;   Unified Dual-Processor BPMP (ARM7TDMI) + CCPLEX (AArch64) Full Tegra X1 Crypto Ladder
;;;;   & Peripherals Grand Milestone combining Slices 226-229 in a single live cold-boot run:
;;;;   - Pillar 1 (SoC Control — Slice 226):
;;;;     APB_MISC GP_HIDREV RO (#x00022110), CLK_RST PLLC/PLLX lock + CLK_ENB_L_SET/CLR,
;;;;     PINMUX sticky-1 LOCK bit, WDT0 start / locked-disable rejection / unlock+disable.
;;;;   - Pillar 2 (SE CBC + RNG + SB — Slice 227):
;;;;     SE AES-128-CBC 2-block encrypt/decrypt (NIST SP 800-38A F.2.1), deterministic RNG,
;;;;     and sticky-1 SB_CSR = #x12 preserved across BPMP and CCPLEX.
;;;;   - Pillar 3 (SE CTR + CMAC + Key-Unwrap + RSA-512 — Slice 228):
;;;;     SE AES-128-CTR (NIST SP 800-38A F.5.1, counter carry), RFC 4493 CMAC,
;;;;     DST=KEYTABLE key-unwrap (slot 3 -> slot 6, FIPS-197 Appendix B), and RSA-512 modexp;
;;;;     CCPLEX independently verifies CBC & CTR via live AArch64 AESE/AESMC/EOR.
;;;;   - Pillar 4 (Board Peripherals — Slice 229):
;;;;     I2C1 MAX17050 RepSOC/VCELL & BQ24193, UART-A DLL/DLM/SPR/LSR, PWM_CSR_0..2,
;;;;     DSI JDI LAM062M109A panel ID DCS 04h reply, and MSELECT_CONFIG_0.
;;;;   - Verification:
;;;;     BPMP & CCPLEX executed live code, BPMP halted, all 4 pillars bit-exact,
;;;;     IRAM mailbox magic & PMC_SCRATCH0..4 handoff, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-ccplex-crypto-periph-grand-milestone-slice230
  (:use :cl :core :lib :dev.soc.tegra
        :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-ccplex-crypto-periph-grand-milestone-slice230)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+            #xFFFFFFFF)
(defconstant +iram-code+      #x40010000)
(defconstant +iram-lit+       #x40012000)
(defconstant +iram-mbox+      #x4001F000)
(defconstant +mselect+        #x50060000)
(defconstant +dsi+            #x54300000)
(defconstant +tmr+            #x60005000)
(defconstant +car+            #x60006000)
(defconstant +flow+           #x60007000)
(defconstant +sb+             #x6000C200)
(defconstant +apb-misc+       #x70000000)
(defconstant +pinmux+         #x70003000)
(defconstant +uarta+          #x70006000)
(defconstant +pwm+            #x7000A000)
(defconstant +i2c1+           #x7000C000)
(defconstant +pmc+            #x7000E400)
(defconstant +se+             #x70012000)
(defconstant +tzram+          #x7C010000)

;; DRAM layout (all buffers 16-byte / 32-byte aligned)
(defconstant +shared+           #x80020000)
(defconstant +pt-in-ll+         #x80100000)
(defconstant +cbc-ct-out-ll+    #x80100020)
(defconstant +cbc-ct-in-ll+     #x80100040)
(defconstant +cbc-rt-out-ll+    #x80100060)
(defconstant +rng-out-ll+       #x80100080)
(defconstant +ctr-ct-out-ll+    #x801000A0)
(defconstant +ctr-ct-in-ll+     #x801000C0)
(defconstant +ctr-rt-out-ll+    #x801000E0)
(defconstant +cmac-in-ll+       #x80100100)
(defconstant +wrap-in-ll+       #x80100120)
(defconstant +unwrap-pt-in-ll+  #x80100140)
(defconstant +unwrap-ct-out-ll+ #x80100160)
(defconstant +rsa-in-ll+        #x80100180)

(defconstant +iv-buf+           #x80100200)
(defconstant +ctr0-buf+         #x80100210)
(defconstant +ctr1-buf+         #x80100220)
(defconstant +pt-buf+           #x80100240)
(defconstant +cbc-ct-buf+       #x80100280)
(defconstant +cbc-rt-buf+       #x801002C0)
(defconstant +rng-buf+          #x80100300)
(defconstant +ctr-ct-buf+       #x80100320)
(defconstant +ctr-rt-buf+       #x80100360)
(defconstant +cmac-in-buf+      #x801003A0)
(defconstant +cmac-buf+         #x801003C0)
(defconstant +cmac-want-buf+    #x801003E0)
(defconstant +wrap-buf+         #x80100400)
(defconstant +unwrap-pt-buf+    #x80100420)
(defconstant +unwrap-ct-buf+    #x80100440)
(defconstant +unwrap-want-buf+  #x80100460)
(defconstant +rsa-mod-buf+      #x80100480)
(defconstant +rsa-msg-buf+      #x801004C0)
(defconstant +rk-buf+           #x80100500)
(defconstant +a64-cbc-ct-buf+   #x80100600)
(defconstant +a64-ctr-ct-buf+   #x80100640)

(defconstant +keyslot+        3)
(defconstant +dst-slot+       6)
(defconstant +sb-lock+        #x00000012) ; PIROM_DISABLE (bit 4) | NS_RST_VEC_WR_DIS (bit 1)
(defconstant +mbox-magic+     #xB230C0DE)
(defconstant +ack-token+      #xC230ACCA)
(defconstant +done-mark+      #xD2300000)

;; Pillar 1 constants (Slice 226)
(defconstant +hidrev-want+    (logior (ash 2 16) (ash #x21 8) (ash 1 4))) ; #x00022110
(defconstant +pllc-cfg+       #x40001002)
(defconstant +pllc-want+      #x48001002)
(defconstant +pllx-cfg+       #x40002002)
(defconstant +pllx-want+      #x48002002)
(defconstant +clk-enb-set+    #x000000C0)
(defconstant +clk-enb-clr+    #x00000040)
(defconstant +clk-enb-after+  #x00000080)
(defconstant +pinmux-off+     #x004)
(defconstant +pinmux-val+     #x000000D4)
(defconstant +wdt0-cfg-val+   #x00000051)
(defconstant +wdt0-st-on+     #x00000051)
(defconstant +wdt-unlock-key+ #xC45A)

;; Pillar 4 constants (Slice 229)
(defconstant +max17050-w+     #x6C)
(defconstant +max17050-r+     #x6D)
(defconstant +bq24193-w+      #xD6)
(defconstant +bq24193-r+      #xD7)
(defconstant +repsoc-want+    #x00006400)
(defconstant +vcell-want+     #x0000D200)
(defconstant +bq-reg1-val+    #x1B)
(defconstant +bq-write-word+  #x1B01)
(defconstant +uart-dll+       #x0D)
(defconstant +uart-dlm+       #x01)
(defconstant +uart-spr-bpmp+  #x5A)
(defconstant +uart-spr-ccplx+ #xA5)
(defconstant +uart-lsr-idle+  #x260)
(defconstant +pwm0-val+       #x80010080)
(defconstant +pwm1-val+       #x00020040)
(defconstant +pwm2-val+       #x80030020)
(defconstant +dsi-id-hdr+     #x0000031C)
(defconstant +dsi-id-data+    #x00090010)
(defconstant +mselect-cfg+    #x18000001)

;; NIST SP 800-38A F.2.1 / F.5.1 AES-128 test vectors (LE u32 words)
(defun nist-key () '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defun nist-iv  () '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
(defun nist-pt  ()
  '(#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373
    #x578A2DAE #x9CAC031E #xAC6FB79E #x518EAF45))
(defun nist-cbc-ct ()
  '(#xACAB4976 #x46B21981 #x9B8EE9CE #x7D19E912
    #x9BCB8650 #xEE197250 #x3A11DB95 #xB2787691))
(defun rng0-want ()
  '(#xD44BE966 #x3B2C8AEF #x59FA4C88 #x2E2B34CA))
(defun nist-ctr0 () '(#xF3F2F1F0 #xF7F6F5F4 #xFBFAF9F8 #xFFFEFDFC))
(defun nist-ctr1 () '(#xF3F2F1F0 #xF7F6F5F4 #xFBFAF9F8 #x00FFFDFC))
(defun nist-ctr2 () '(#xF3F2F1F0 #xF7F6F5F4 #xFBFAF9F8 #x01FFFDFC))
(defun nist-ctr-ct ()
  '(#x91614D87 #x26E320B6 #x6468EF1B #xCEB60D99
    #x6BF60698 #xFFFD7079 #x7B181786 #xFFFDFFB9))

;; RFC 4493 AES-128-CMAC Example 2 (16-byte message = pt[0..15])
(defun cmac-m-last () '(#xFA682F90 #xF0AC311B #x9E9EB895 #xF4BFA501))
(defun cmac-want   () '(#xB4160A07 #x44414D6B #x9DDD9BF7 #x7C284AD0))

;; Key-Unwrap (DST=KEYTABLE): derived key = FIPS-197 Appendix B key
(defun wrapped-key () '(#xCC67FE50 #xB6326D99 #xE93709DA #x60ECAF9B))
(defun unwrap-pt   () '(#x33221100 #x77665544 #xBBAA9988 #xFFEEDDCC))
(defun unwrap-want () '(#xD8E0C469 #x30047B6A #x80B7CDD8 #x5AC5B470))

;; SE RSA-512 modular exponentiation (e = 65537, odd 512-bit modulus)
(defun rsa-mod-words ()
  '(#xCCDDEEFF #x8899AABB #x44556677 #x00112233
    #x76543210 #xFEDCBA98 #x9ABCDEF0 #x12345678
    #x00000000 #x00000000 #x00000000 #x00000000
    #x00000000 #x00000000 #x00000000 #x80000000))
(defun rsa-msg-words ()
  '(#x45505358 #x494C535F #x32324543 #x45535F38
    #x4153525F #x5F323135 #x45444F4D #x21215058
    #x00000000 #x00000000 #x00000000 #x00000000
    #x00000000 #x00000000 #x00000000 #x00000000))
(defun rsa-out-want ()
  '(#xE7635FE8 #xF6C426BC #x828FBDD7 #x07F8B8E6
    #x79AF1C52 #x7035E205 #xCF5EE1C5 #xC26172A7
    #xF064D891 #xE98A65DF #x9C23AC62 #x89E857F3
    #x3C326AB5 #x6193CCE1 #xC55CA0B9 #x237A2277))

(defun s230-aes-sub-word (w)
  (declare (type u32 w))
  (logior (aref *aes-sbox* (logand w #xFF))
          (ash (aref *aes-sbox* (logand (ash w -8) #xFF)) 8)
          (ash (aref *aes-sbox* (logand (ash w -16) #xFF)) 16)
          (ash (aref *aes-sbox* (logand (ash w -24) #xFF)) 24)))

(defun s230-aes-rot-word (w)
  (declare (type u32 w))
  (logior (logand (ash w -8) #xFFFFFF)
          (ash (logand w #xFF) 24)))

(defun expand-aes128-keys (key-words)
  "Expand 4 LE u32 key words into 44 LE u32 words (11 AES-128 round keys)."
  (let ((w (make-array 44 :initial-element 0))
        (rcon #(#x01 #x02 #x04 #x08 #x10 #x20 #x40 #x80 #x1B #x36)))
    (let ((i 0))
      (dolist (kw key-words)
        (setf (aref w i) kw)
        (setq i (+ i 1))))
    (loop for i from 4 below 44 do
      (let ((tmp (aref w (- i 1))))
        (when (= (logand i 3) 0)
          (setq tmp (logxor (s230-aes-sub-word (s230-aes-rot-word tmp))
                            (aref rcon (- (ash i -2) 1)))))
        (setf (aref w i) (logxor (aref w (- i 4)) tmp))))
    (loop for i below 44 collect (aref w i))))

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun write-words (pa words)
  (declare (type u64 pa))
  (let ((off 0))
    (declare (type u32 off))
    (dolist (w words)
      (w32 (+ pa off) w)
      (setq off (+ off 4)))))

(defun read-words (pa count)
  (declare (type u64 pa) (type u32 count))
  (let ((res nil) (i count))
    (declare (type u32 i))
    (loop while (> i 0) do
      (setq i (- i 1))
      (setq res (cons (r32 (+ pa (* i 4))) res)))
    res))

(defun se-ll (ll-pa buf-pa size)
  (declare (type u64 ll-pa buf-pa) (type u32 size))
  (w32 ll-pa 0)
  (w32 (+ ll-pa 4) (logand buf-pa #xFFFFFFFF))
  (w32 (+ ll-pa 8) size))

;; ARM7TDMI instruction encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-ldr-post4 (rd rn)
  (declare (type u32 rd rn))
  (logior #xE4900004 (ash rn 16) (ash rd 12)))
(defun arm-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (logior #xE2800000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))
(defun arm-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (logior #xE2500000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))
(defun arm-bne-rel (insns-back)
  (declare (type fixnum insns-back))
  (logior #x1A000000 (logand (- 0 insns-back 2) #xFFFFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldr-q (rt rn off)
  (declare (type u32 rt rn off))
  (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)
  (declare (type u32 rt rn off))
  (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-aese (rd rn)
  (declare (type u32 rd rn))
  (logior #x4E284800 (ash rn 5) rd))
(defun a64-aesmc (rd rn)
  (declare (type u32 rd rn))
  (logior #x4E286800 (ash rn 5) rd))
(defun a64-eor-v16b (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x6E201C00 (ash rm 16) (ash rn 5) rd))
(defun a64-msr-cptr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E1140 rt))
(defun a64-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cset-eq (rd)
  (declare (type u32 rd))
  (logior #x1A9F17E0 rd))
(defun a64-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x0B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-b (off)
  (declare (type fixnum off))
  (logior #x14000000 (logand (ash off -2) #x03FFFFFF)))

;; Emitters
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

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

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 9 val)
  (emit (a64-strw 9 base-reg off)))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun emit-bpmp-copy-reg (src-addr-idx dst-base-reg dst-off)
  (declare (type u32 src-addr-idx dst-base-reg dst-off))
  (emit (arm-ldr 1 0 (* 4 src-addr-idx)))
  (emit (arm-ldr 2 1 0))
  (emit (arm-str 2 dst-base-reg dst-off)))

(defun emit-bpmp-mirror-mbox-to-lit (mbox-off dst-addr-idx)
  (declare (type u32 mbox-off dst-addr-idx))
  (emit (arm-ldr 1 0 (* 4 dst-addr-idx)))
  (emit (arm-ldr 2 4 mbox-off))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

;; Stage 1: Unified BPMP ARM7TDMI live code in IRAM (+iram-code+ = #x40010000)
(defun emit-bpmp-program ()
  (let ((key  (nist-key))
        (iv   (nist-iv))
        (ctr0 (nist-ctr0)))
    (put-bpmp-lits
     (list
      ;; 0: IRAM mailbox base
      +iram-mbox+
      ;; --- Pillar 1: SoC Control (1..20) ---
      (+ +apb-misc+ #x804)                                 ; 1: APB_MISC_GP_HIDREV
      #xDEADBEEF                                           ; 2: write test against RO HIDREV
      (+ +pmc+ #x050)                                      ; 3: PMC_SCRATCH0
      (+ +car+ #x080)                                      ; 4: PLLC_BASE
      +pllc-cfg+                                           ; 5: PLLC enable + dividers
      (+ +car+ #x0E0)                                      ; 6: PLLX_BASE
      +pllx-cfg+                                           ; 7: PLLX enable + dividers
      (+ +pmc+ #x054)                                      ; 8: PMC_SCRATCH1
      (+ +car+ #x320)                                      ; 9: CLK_ENB_L_SET
      +clk-enb-set+                                        ; 10: #x000000C0
      (+ +car+ #x010)                                      ; 11: CLK_OUT_ENB_L
      (+ +pinmux+ +pinmux-off+)                            ; 12: PINMUX pad #x70003004
      +pinmux-val+                                         ; 13: #x000000D4 (LOCK bit 7)
      (+ +tmr+ #x100)                                      ; 14: WDT0_CONFIG
      +wdt0-cfg-val+                                       ; 15: #x00000051
      (+ +tmr+ #x108)                                      ; 16: WDT0_COMMAND
      1                                                    ; 17: 1 (START_COUNTER / LAST_BLOCK / START)
      (+ +tmr+ #x104)                                      ; 18: WDT0_STATUS
      (+ +pmc+ #x058)                                      ; 19: PMC_SCRATCH2
      0                                                    ; 20: 0 (1 block / unused)
      ;; --- Pillar 2: SE CBC + RNG + SB (21..56) ---
      (+ +se+ #x31C)                                       ; 21: SE_CRYPTO_KEYTABLE_ADDR
      (+ +se+ #x320)                                       ; 22: SE_CRYPTO_KEYTABLE_DATA
      (logior (ash +keyslot+ 4) 0)                         ; 23: slot 3 key word 0
      (nth 0 key)                                          ; 24: key word 0
      (logior (ash +keyslot+ 4) 1)                         ; 25: slot 3 key word 1
      (nth 1 key)                                          ; 26: key word 1
      (logior (ash +keyslot+ 4) 2)                         ; 27: slot 3 key word 2
      (nth 2 key)                                          ; 28: key word 2
      (logior (ash +keyslot+ 4) 3)                         ; 29: slot 3 key word 3
      (nth 3 key)                                          ; 30: key word 3
      (logior (ash +keyslot+ 4) 8)                         ; 31: slot 3 OIV word 0
      (nth 0 iv)                                           ; 32: IV word 0
      (logior (ash +keyslot+ 4) 9)                         ; 33: slot 3 OIV word 1
      (nth 1 iv)                                           ; 34: IV word 1
      (logior (ash +keyslot+ 4) 10)                        ; 35: slot 3 OIV word 2
      (nth 2 iv)                                           ; 36: IV word 2
      (logior (ash +keyslot+ 4) 11)                        ; 37: slot 3 OIV word 3
      (nth 3 iv)                                           ; 38: IV word 3
      (+ +se+ #x010)                                       ; 39: SE_INT_STATUS
      #x1001A                                              ; 40: W1C INT_STATUS mask
      (+ +se+ #x804)                                       ; 41: SE_ERR_STATUS
      #x4                                                  ; 42: W1C ERR_STATUS mask
      (+ +se+ #x014)                                       ; 43: SE_CONFIG
      #x00001000                                           ; 44: AES-128 enc -> mem
      (+ +se+ #x304)                                       ; 45: SE_CRYPTO_CONFIG
      (logior (ash +keyslot+ 24) (ash 1 8) (ash 2 5) (ash 2 1)) ; 46: CBC enc
      (+ +se+ #x318)                                       ; 47: SE_CRYPTO_LAST_BLOCK
      (+ +se+ #x018)                                       ; 48: SE_IN_LL_ADDR
      +pt-in-ll+                                           ; 49: plaintext IN LL
      (+ +se+ #x024)                                       ; 50: SE_OUT_LL_ADDR
      +cbc-ct-out-ll+                                      ; 51: CBC ct OUT LL
      (+ +se+ #x008)                                       ; 52: SE_OPERATION
      #x00000100                                           ; 53: AES-128 dec -> mem
      (logior (ash +keyslot+ 24) (ash 3 5) (ash 3 1))      ; 54: CBC dec
      +cbc-ct-in-ll+                                       ; 55: CBC ct IN LL
      +cbc-rt-out-ll+                                      ; 56: CBC rt OUT LL
      #x00002000                                           ; 57: RNG -> mem
      +rng-out-ll+                                         ; 58: RNG OUT LL
      +sb+                                                 ; 59: SB_CSR
      +sb-lock+                                            ; 60: PIROM_DISABLE | NS_RST_VEC_WR_DIS
      ;; --- Pillar 3: SE CTR + CMAC + Key-Unwrap + RSA-512 (61..97) ---
      (+ +se+ #x308)                                       ; 61: SE_CRYPTO_LINEAR_CTR[0]
      (nth 0 ctr0)                                         ; 62: CTR0[0]
      (+ +se+ #x30C)                                       ; 63: SE_CRYPTO_LINEAR_CTR[1]
      (nth 1 ctr0)                                         ; 64: CTR0[1]
      (+ +se+ #x310)                                       ; 65: SE_CRYPTO_LINEAR_CTR[2]
      (nth 2 ctr0)                                         ; 66: CTR0[2]
      (+ +se+ #x314)                                       ; 67: SE_CRYPTO_LINEAR_CTR[3]
      (nth 3 ctr0)                                         ; 68: CTR0[3]
      (logior (ash +keyslot+ 24) (ash 1 11) (ash 1 8) (ash 3 3) (ash 3 1)) ; 69: CTR
      +ctr-ct-out-ll+                                      ; 70: CTR ct OUT LL
      +ctr-ct-in-ll+                                       ; 71: CTR ct IN LL
      +ctr-rt-out-ll+                                      ; 72: CTR rt OUT LL
      #x00001004                                           ; 73: AES-128 enc -> HASH_REG
      (logior (ash +keyslot+ 24) (ash 1 8) (ash 2 5) (ash 2 1) 1) ; 74: CMAC
      +cmac-in-ll+                                         ; 75: CMAC IN LL
      (+ +se+ #x030)                                       ; 76: SE_HASH_RESULT[0]
      (+ +se+ #x034)                                       ; 77: SE_HASH_RESULT[1]
      (+ +se+ #x038)                                       ; 78: SE_HASH_RESULT[2]
      (+ +se+ #x03C)                                       ; 79: SE_HASH_RESULT[3]
      +cmac-buf+                                           ; 80: CMAC DRAM buffer
      #x00000108                                           ; 81: AES-128 dec -> KEYTABLE
      (+ +se+ #x330)                                       ; 82: SE_CRYPTO_KEYTABLE_DST
      (ash +dst-slot+ 8)                                   ; 83: dst slot 6, quad 0
      (ash +keyslot+ 24)                                   ; 84: slot 3 ECB dec
      +wrap-in-ll+                                         ; 85: wrapped key IN LL
      (logior (ash +dst-slot+ 24) (ash 1 8))               ; 86: slot 6 ECB enc
      +unwrap-pt-in-ll+                                    ; 87: unwrap test PT IN LL
      +unwrap-ct-out-ll+                                   ; 88: unwrap test CT OUT LL
      (+ +se+ #x420)                                       ; 89: SE_RSA_KEYTABLE_ADDR
      (+ +se+ #x424)                                       ; 90: SE_RSA_KEYTABLE_DATA
      +rsa-mod-buf+                                        ; 91: RSA modulus DRAM buffer
      #x00000040                                           ; 92: RSA slot 0, ty=1 (mod), word 0
      16                                                   ; 93: 16 words (512-bit)
      65537                                                ; 94: RSA exponent e = 65537
      (+ +se+ #x400)                                       ; 95: SE_RSA_CONFIG
      (+ +se+ #x404)                                       ; 96: SE_RSA_KEY_SIZE
      (+ +se+ #x408)                                       ; 97: SE_RSA_EXP_SIZE
      #x00004010                                           ; 98: RSA -> RSA_REG (dst=4)
      +rsa-in-ll+                                          ; 99: RSA msg IN LL
      ;; --- Pillar 4: Board Peripherals (100..136) ---
      (+ +i2c1+ #x04)                                      ; 100: I2C1 CMD_ADDR0
      +max17050-w+                                         ; 101: MAX17050 write addr
      (+ +i2c1+ #x0C)                                      ; 102: I2C1 CMD_DATA1
      #x06                                                 ; 103: MAX17050 RepSOC reg
      (+ +i2c1+ #x00)                                      ; 104: I2C1 CNFG
      #x200                                                ; 105: NORMAL_MODE_GO write 1 byte
      +max17050-r+                                         ; 106: MAX17050 read addr
      #x242                                                ; 107: NORMAL_MODE_GO read 2 bytes
      (+ +i2c1+ #x1C)                                      ; 108: I2C1 STATUS
      +bq24193-w+                                          ; 109: BQ24193 write addr
      +bq-write-word+                                      ; 110: reg #x01, val #x1B
      #x202                                                ; 111: NORMAL_MODE_GO write 2 bytes
      (+ +uarta+ #x0C)                                     ; 112: UART-A LCR
      #x83                                                 ; 113: DLAB=1, 8N1
      (+ +uarta+ #x00)                                     ; 114: UART-A DLL
      +uart-dll+                                           ; 115: #x0D
      (+ +uarta+ #x04)                                     ; 116: UART-A DLM
      +uart-dlm+                                           ; 117: #x01
      #x03                                                 ; 118: DLAB=0, 8N1
      (+ +uarta+ #x1C)                                     ; 119: UART-A SPR
      +uart-spr-bpmp+                                      ; 120: #x5A
      (+ +uarta+ #x14)                                     ; 121: UART-A LSR
      (+ +pwm+ #x00)                                       ; 122: PWM_CSR_0
      +pwm0-val+                                           ; 123: #x80010080
      (+ +pwm+ #x10)                                       ; 124: PWM_CSR_1
      +pwm1-val+                                           ; 125: #x00020040
      (+ +dsi+ #x28)                                       ; 126: DSI WR_DATA
      #x00000337                                           ; 127: SET_MAX_RET_PKT_SIZE(3)
      #x00000406                                           ; 128: DCS read 04h GET_DISPLAY_ID
      (+ +dsi+ #x4C)                                       ; 129: DSI TRIGGER
      2                                                    ; 130: HOST trigger
      (+ +dsi+ #x3C)                                       ; 131: DSI HOST_CONTROL
      8                                                    ; 132: IMM_BTA
      (+ +dsi+ #x54)                                       ; 133: DSI STATUS
      (+ +mselect+ #x00)                                   ; 134: MSELECT_CONFIG_0
      +mselect-cfg+                                        ; 135: #x18000001
      +mbox-magic+                                         ; 136: mailbox magic
      ;; --- CCPLEX Bringup & COP Halt (137..147) ---
      (+ +flow+ #x40)                                      ; 137: FLOW_CTLR_RAM_REPAIR
      (+ +pmc+ #x30)                                       ; 138: PMC_PWRGATE_TOGGLE
      #x100                                                ; 139: CRAIL (0)
      #x10F                                                ; 140: C0NC (15)
      #x10E                                                ; 141: CE0 (14)
      (+ +sb+ #x30)                                        ; 142: SB_AA64_RESET_LOW
      (logior +tzram+ 1)                                   ; 143: TZRAM | 1
      (+ +sb+ #x34)                                        ; 144: SB_AA64_RESET_HIGH
      (+ +car+ #x454)                                      ; 145: RST_CPUG_CMPLX_CLR
      (logior 1 (ash 1 16) (ash 1 29))                     ; 146: release Core 0
      (+ +flow+ #x04)                                      ; 147: FLOW_CTLR_HALT_COP_EVENTS
      #x40000000)))                                        ; 148: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40012000), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)                                        ; MOV R0, #0x40000000
  (emit #xE3800801)                                        ; ORR R0, R0, #0x00010000
  (emit #xE3800C20)                                        ; ORR R0, R0, #0x00002000
  (emit (arm-ldr 4 0 (* 4 0)))                             ; R4 = +iram-mbox+
  ;; ==================== PILLAR 1: SoC Control ====================
  (emit-bpmp-store-lit 1 2)                                ; attempted write to RO GP_HIDREV
  (emit-bpmp-copy-reg 1 4 #x00)                            ; mbox[0x00] = GP_HIDREV
  (emit-bpmp-mirror-mbox-to-lit #x00 3)                    ; PMC_SCRATCH0 = GP_HIDREV
  (emit-bpmp-store-lit 4 5)                                ; PLLC_BASE = +pllc-cfg+
  (emit-bpmp-copy-reg 4 4 #x04)                            ; mbox[0x04] = PLLC_BASE
  (emit-bpmp-store-lit 6 7)                                ; PLLX_BASE = +pllx-cfg+
  (emit-bpmp-copy-reg 6 4 #x08)                            ; mbox[0x08] = PLLX_BASE
  (emit-bpmp-mirror-mbox-to-lit #x08 8)                    ; PMC_SCRATCH1 = PLLX_BASE
  (emit-bpmp-store-lit 9 10)                               ; CLK_ENB_L_SET = #xC0
  (emit-bpmp-copy-reg 11 4 #x0C)                           ; mbox[0x0C] = CLK_OUT_ENB_L
  (emit-bpmp-store-lit 12 13)                              ; PINMUX[0x004] = #xD4 (LOCK=1)
  (emit-bpmp-copy-reg 12 4 #x10)                           ; mbox[0x10] = PINMUX[0x004]
  (emit-bpmp-store-lit 14 15)                              ; WDT0_CONFIG = #x51
  (emit-bpmp-store-lit 16 17)                              ; WDT0_COMMAND = START_COUNTER
  (emit-bpmp-copy-reg 18 4 #x14)                           ; mbox[0x14] = WDT0_STATUS
  (emit-bpmp-mirror-mbox-to-lit #x14 19)                   ; PMC_SCRATCH2 = WDT0_STATUS
  ;; ==================== PILLAR 2: SE CBC + RNG + SB ====================
  ;; Load NIST AES-128 key & IV into SE keyslot 3
  (emit-bpmp-store-lit 21 23) (emit-bpmp-store-lit 22 24)
  (emit-bpmp-store-lit 21 25) (emit-bpmp-store-lit 22 26)
  (emit-bpmp-store-lit 21 27) (emit-bpmp-store-lit 22 28)
  (emit-bpmp-store-lit 21 29) (emit-bpmp-store-lit 22 30)
  (emit-bpmp-store-lit 21 31) (emit-bpmp-store-lit 22 32)
  (emit-bpmp-store-lit 21 33) (emit-bpmp-store-lit 22 34)
  (emit-bpmp-store-lit 21 35) (emit-bpmp-store-lit 22 36)
  (emit-bpmp-store-lit 21 37) (emit-bpmp-store-lit 22 38)
  ;; CBC encrypt (2 blocks)
  (emit-bpmp-store-lit 39 40) (emit-bpmp-store-lit 41 42)
  (emit-bpmp-store-lit 43 44)                              ; SE_CONFIG = AES-128 enc -> mem
  (emit-bpmp-store-lit 45 46)                              ; SE_CRYPTO_CONFIG = slot 3 CBC enc
  (emit-bpmp-store-lit 47 17)                              ; LAST_BLOCK = 1 (2 blocks)
  (emit-bpmp-store-lit 48 49)                              ; IN_LL = +pt-in-ll+
  (emit-bpmp-store-lit 50 51)                              ; OUT_LL = +cbc-ct-out-ll+
  (emit-bpmp-store-lit 52 17)                              ; SE_OPERATION = START
  (emit-bpmp-copy-reg 39 4 #x18)                           ; mbox[0x18] = CBC enc INT_STATUS
  (emit-bpmp-copy-reg 41 4 #x1C)                           ; mbox[0x1C] = CBC enc ERR_STATUS
  ;; CBC decrypt round-trip (2 blocks)
  (emit-bpmp-store-lit 39 40) (emit-bpmp-store-lit 41 42)
  (emit-bpmp-store-lit 43 53)                              ; SE_CONFIG = AES-128 dec -> mem
  (emit-bpmp-store-lit 45 54)                              ; SE_CRYPTO_CONFIG = slot 3 CBC dec
  (emit-bpmp-store-lit 47 17)                              ; LAST_BLOCK = 1
  (emit-bpmp-store-lit 48 55)                              ; IN_LL = +cbc-ct-in-ll+
  (emit-bpmp-store-lit 50 56)                              ; OUT_LL = +cbc-rt-out-ll+
  (emit-bpmp-store-lit 52 17)                              ; SE_OPERATION = START
  (emit-bpmp-copy-reg 39 4 #x20)                           ; mbox[0x20] = CBC dec INT_STATUS
  (emit-bpmp-copy-reg 41 4 #x24)                           ; mbox[0x24] = CBC dec ERR_STATUS
  ;; Deterministic RNG (1 block)
  (emit-bpmp-store-lit 39 40) (emit-bpmp-store-lit 41 42)
  (emit-bpmp-store-lit 43 57)                              ; SE_CONFIG = RNG -> mem
  (emit-bpmp-store-lit 45 20)                              ; SE_CRYPTO_CONFIG = 0
  (emit-bpmp-store-lit 47 20)                              ; LAST_BLOCK = 0 (1 block)
  (emit-bpmp-store-lit 48 20)                              ; IN_LL = 0
  (emit-bpmp-store-lit 50 58)                              ; OUT_LL = +rng-out-ll+
  (emit-bpmp-store-lit 52 17)                              ; SE_OPERATION = START
  (emit-bpmp-copy-reg 39 4 #x28)                           ; mbox[0x28] = RNG INT_STATUS
  (emit-bpmp-copy-reg 41 4 #x2C)                           ; mbox[0x2C] = RNG ERR_STATUS
  ;; Sticky SB_CSR lock
  (emit-bpmp-store-lit 59 60)                              ; SB_CSR = #x12
  (emit-bpmp-copy-reg 59 4 #x30)                           ; mbox[0x30] = SB_CSR
  ;; ==================== PILLAR 3: SE CTR + CMAC + Unwrap + RSA-512 ====================
  ;; CTR encrypt (2 blocks, CTR0 -> CTR1 -> CTR2)
  (emit-bpmp-store-lit 61 62) (emit-bpmp-store-lit 63 64)
  (emit-bpmp-store-lit 65 66) (emit-bpmp-store-lit 67 68)
  (emit-bpmp-store-lit 39 40) (emit-bpmp-store-lit 41 42)
  (emit-bpmp-store-lit 43 44)                              ; SE_CONFIG = AES-128 enc -> mem
  (emit-bpmp-store-lit 45 69)                              ; SE_CRYPTO_CONFIG = CTR
  (emit-bpmp-store-lit 47 17)                              ; LAST_BLOCK = 1 (2 blocks)
  (emit-bpmp-store-lit 48 49)                              ; IN_LL = +pt-in-ll+
  (emit-bpmp-store-lit 50 70)                              ; OUT_LL = +ctr-ct-out-ll+
  (emit-bpmp-store-lit 52 17)                              ; SE_OPERATION = START
  (emit-bpmp-copy-reg 39 4 #x34)                           ; mbox[0x34] = CTR enc INT_STATUS
  (emit-bpmp-copy-reg 41 4 #x38)                           ; mbox[0x38] = CTR enc ERR_STATUS
  (emit-bpmp-copy-reg 67 4 #x3C)                           ; mbox[0x3C] = post-CTR linear_ctr[3]
  ;; CTR decrypt round-trip (reload CTR0)
  (emit-bpmp-store-lit 61 62) (emit-bpmp-store-lit 63 64)
  (emit-bpmp-store-lit 65 66) (emit-bpmp-store-lit 67 68)
  (emit-bpmp-store-lit 39 40) (emit-bpmp-store-lit 41 42)
  (emit-bpmp-store-lit 48 71)                              ; IN_LL = +ctr-ct-in-ll+
  (emit-bpmp-store-lit 50 72)                              ; OUT_LL = +ctr-rt-out-ll+
  (emit-bpmp-store-lit 52 17)                              ; SE_OPERATION = START
  (emit-bpmp-copy-reg 39 4 #x40)                           ; mbox[0x40] = CTR dec INT_STATUS
  (emit-bpmp-copy-reg 41 4 #x44)                           ; mbox[0x44] = CTR dec ERR_STATUS
  ;; Clear keyslot 3 OIV words 8..11 before CMAC so IV starts at 0
  (emit-bpmp-store-lit 21 31) (emit-bpmp-store-lit 22 20)
  (emit-bpmp-store-lit 21 33) (emit-bpmp-store-lit 22 20)
  (emit-bpmp-store-lit 21 35) (emit-bpmp-store-lit 22 20)
  (emit-bpmp-store-lit 21 37) (emit-bpmp-store-lit 22 20)
  ;; CMAC (RFC 4493 Example 2, 1 block, DST=HASH_REG)
  (emit-bpmp-store-lit 39 40) (emit-bpmp-store-lit 41 42)
  (emit-bpmp-store-lit 43 73)                              ; SE_CONFIG = AES-128 enc -> HASH_REG
  (emit-bpmp-store-lit 45 74)                              ; SE_CRYPTO_CONFIG = CMAC
  (emit-bpmp-store-lit 47 20)                              ; LAST_BLOCK = 0 (1 block)
  (emit-bpmp-store-lit 48 75)                              ; IN_LL = +cmac-in-ll+
  (emit-bpmp-store-lit 50 20)                              ; OUT_LL = 0
  (emit-bpmp-store-lit 52 17)                              ; SE_OPERATION = START
  (emit-bpmp-copy-reg 39 4 #x48)                           ; mbox[0x48] = CMAC INT_STATUS
  (emit-bpmp-copy-reg 41 4 #x4C)                           ; mbox[0x4C] = CMAC ERR_STATUS
  (emit (arm-ldr 5 0 (* 4 80)))                            ; R5 = +cmac-buf+
  (emit-bpmp-copy-reg 76 5 #x00)
  (emit-bpmp-copy-reg 77 5 #x04)
  (emit-bpmp-copy-reg 78 5 #x08)
  (emit-bpmp-copy-reg 79 5 #x0C)
  ;; Key-Unwrap (DST=KEYTABLE: slot 3 decrypt -> slot 6 quad 0)
  (emit-bpmp-store-lit 39 40) (emit-bpmp-store-lit 41 42)
  (emit-bpmp-store-lit 43 81)                              ; SE_CONFIG = AES-128 dec -> KEYTABLE
  (emit-bpmp-store-lit 82 83)                              ; SE_CRYPTO_KEYTABLE_DST = slot 6 q0
  (emit-bpmp-store-lit 45 84)                              ; SE_CRYPTO_CONFIG = slot 3 ECB dec
  (emit-bpmp-store-lit 47 20)                              ; LAST_BLOCK = 0
  (emit-bpmp-store-lit 48 85)                              ; IN_LL = +wrap-in-ll+
  (emit-bpmp-store-lit 50 20)                              ; OUT_LL = 0
  (emit-bpmp-store-lit 52 17)                              ; SE_OPERATION = START
  (emit-bpmp-copy-reg 39 4 #x50)                           ; mbox[0x50] = unwrap INT_STATUS
  (emit-bpmp-copy-reg 41 4 #x54)                           ; mbox[0x54] = unwrap ERR_STATUS
  ;; Encrypt test block with derived keyslot 6 (FIPS-197 Appendix B)
  (emit-bpmp-store-lit 39 40) (emit-bpmp-store-lit 41 42)
  (emit-bpmp-store-lit 43 44)                              ; SE_CONFIG = AES-128 enc -> mem
  (emit-bpmp-store-lit 45 86)                              ; SE_CRYPTO_CONFIG = slot 6 ECB enc
  (emit-bpmp-store-lit 47 20)                              ; LAST_BLOCK = 0
  (emit-bpmp-store-lit 48 87)                              ; IN_LL = +unwrap-pt-in-ll+
  (emit-bpmp-store-lit 50 88)                              ; OUT_LL = +unwrap-ct-out-ll+
  (emit-bpmp-store-lit 52 17)                              ; SE_OPERATION = START
  (emit-bpmp-copy-reg 39 4 #x58)                           ; mbox[0x58] = derived enc INT_STATUS
  (emit-bpmp-copy-reg 41 4 #x5C)                           ; mbox[0x5C] = derived enc ERR_STATUS
  ;; RSA-512 modexp -> RSA_REG
  (emit (arm-ldr 1 0 (* 4 89)))                            ; R1 = SE_RSA_KEYTABLE_ADDR
  (emit (arm-ldr 2 0 (* 4 90)))                            ; R2 = SE_RSA_KEYTABLE_DATA
  (emit (arm-ldr 3 0 (* 4 91)))                            ; R3 = +rsa-mod-buf+
  (emit (arm-ldr 5 0 (* 4 92)))                            ; R5 = #x40 (slot 0, mod, w0)
  (emit (arm-ldr 6 0 (* 4 93)))                            ; R6 = 16
  (emit (arm-str 5 1 0))                                   ; STR R5, [R1]
  (emit (arm-ldr-post4 7 3))                               ; LDR R7, [R3], #4
  (emit (arm-str 7 2 0))                                   ; STR R7, [R2]
  (emit (arm-add-imm 5 5 1))                               ; ADD R5, R5, #1
  (emit (arm-subs-imm 6 6 1))                              ; SUBS R6, R6, #1
  (emit (arm-bne-rel 5))                                   ; BNE loop
  (emit-bpmp-store-lit 89 20)                              ; RSA addr = slot 0, exp, w0
  (emit-bpmp-store-lit 90 94)                              ; RSA data = 65537
  (emit-bpmp-store-lit 95 20)                              ; SE_RSA_CONFIG = slot 0
  (emit-bpmp-store-lit 96 20)                              ; SE_RSA_KEY_SIZE = 0 (512-bit)
  (emit-bpmp-store-lit 97 17)                              ; SE_RSA_EXP_SIZE = 1 word
  (emit-bpmp-store-lit 39 40) (emit-bpmp-store-lit 41 42)
  (emit-bpmp-store-lit 43 98)                              ; SE_CONFIG = RSA -> RSA_REG
  (emit-bpmp-store-lit 48 99)                              ; IN_LL = +rsa-in-ll+
  (emit-bpmp-store-lit 50 20)                              ; OUT_LL = 0
  (emit-bpmp-store-lit 52 17)                              ; SE_OPERATION = START
  (emit-bpmp-copy-reg 39 4 #x60)                           ; mbox[0x60] = RSA INT_STATUS
  (emit-bpmp-copy-reg 41 4 #x64)                           ; mbox[0x64] = RSA ERR_STATUS
  ;; ==================== PILLAR 4: Board Peripherals ====================
  ;; I2C1: MAX17050 RepSOC & BQ24193 reg #x01
  (emit-bpmp-store-lit 100 101)
  (emit-bpmp-store-lit 102 103)
  (emit-bpmp-store-lit 104 105)
  (emit-bpmp-store-lit 100 106)
  (emit-bpmp-store-lit 104 107)
  (emit-bpmp-copy-reg 102 4 #x68)                          ; mbox[0x68] = RepSOC
  (emit-bpmp-copy-reg 108 4 #x6C)                          ; mbox[0x6C] = I2C1 STATUS (MAX17050)
  (emit-bpmp-store-lit 100 109)
  (emit-bpmp-store-lit 102 110)
  (emit-bpmp-store-lit 104 111)
  (emit-bpmp-copy-reg 108 4 #x70)                          ; mbox[0x70] = I2C1 STATUS (BQ24193)
  ;; UART-A: DLL/DLM/SPR/LSR
  (emit-bpmp-store-lit 112 113)                            ; LCR = #x83 (DLAB=1)
  (emit-bpmp-store-lit 114 115)                            ; DLL = #x0D
  (emit-bpmp-store-lit 116 117)                            ; DLM = #x01
  (emit-bpmp-store-lit 112 118)                            ; LCR = #x03 (DLAB=0)
  (emit-bpmp-store-lit 119 120)                            ; SPR = #x5A
  (emit-bpmp-copy-reg 119 4 #x74)                          ; mbox[0x74] = SPR
  (emit-bpmp-copy-reg 121 4 #x78)                          ; mbox[0x78] = LSR
  ;; PWM: CSR_0 / CSR_1
  (emit-bpmp-store-lit 122 123)
  (emit-bpmp-store-lit 124 125)
  (emit-bpmp-copy-reg 122 4 #x7C)                          ; mbox[0x7C] = PWM_CSR_0
  ;; DSI: JDI panel ID DCS 04h + IMM_BTA
  (emit-bpmp-store-lit 126 127)
  (emit-bpmp-store-lit 126 128)
  (emit-bpmp-store-lit 129 130)
  (emit-bpmp-store-lit 131 132)
  (emit-bpmp-copy-reg 133 4 #x80)                          ; mbox[0x80] = DSI STATUS (3)
  ;; MSELECT_CONFIG_0 and mailbox magic
  (emit-bpmp-store-lit 134 135)
  (emit (arm-ldr 2 0 (* 4 136)))
  (emit (arm-str 2 4 #x84))                                ; mbox[0x84] = magic
  ;; ==================== Bringup CCPLEX Core 0 & Halt COP ====================
  (emit-bpmp-store-lit 137 17)                             ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 138 139)                            ; power on CRAIL
  (emit-bpmp-store-lit 138 140)                            ; power on C0NC
  (emit-bpmp-store-lit 138 141)                            ; power on CE0
  (emit-bpmp-store-lit 142 143)                            ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 144 20)                             ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 145 146)                            ; CAR RST_CPUG_CMPLX_CLR = release Core 0
  (emit-bpmp-store-lit 147 148)                            ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

;; Stage 2: Unified CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+
(defun emit-core0-el3 ()
  (emit-at +tzram+)
  (emit-imm32 19 +pmc+)
  (emit-imm32 20 +shared+)
  (emit-imm32 28 +iram-mbox+)
  ;; ==================== PILLAR 1: SoC Control ====================
  (emit-imm32 22 +apb-misc+)
  (emit-imm32 23 +car+)
  (emit-imm32 24 +pinmux+)
  (emit-imm32 25 +tmr+)
  (emit (a64-ldrw 2 22 #x804)) (emit (a64-strw 2 20 #x00)) ; shared[0x00] = GP_HIDREV
  (emit (a64-ldrw 2 23 #x080)) (emit (a64-strw 2 20 #x04)) ; shared[0x04] = PLLC_BASE
  (emit (a64-ldrw 2 23 #x0E0)) (emit (a64-strw 2 20 #x08)) ; shared[0x08] = PLLX_BASE
  (emit (a64-ldrw 2 23 #x010)) (emit (a64-strw 2 20 #x0C)) ; shared[0x0C] = CLK_OUT_ENB_L before CLR
  (emit-mmio-w32 23 #x324 +clk-enb-clr+)
  (emit (a64-ldrw 2 23 #x010)) (emit (a64-strw 2 20 #x10)) ; shared[0x10] = CLK_OUT_ENB_L after CLR
  (emit-mmio-w32 24 +pinmux-off+ 0)                        ; locked PINMUX overwrite ignored
  (emit (a64-ldrw 2 24 +pinmux-off+))
  (emit (a64-strw 2 20 #x14))                              ; shared[0x14] = PINMUX[0x004]
  (emit (a64-ldrw 2 25 #x100)) (emit (a64-strw 2 20 #x18)) ; shared[0x18] = WDT0_CONFIG
  (emit (a64-ldrw 2 25 #x104)) (emit (a64-strw 2 20 #x1C)) ; shared[0x1C] = WDT0_STATUS (enabled)
  (emit-mmio-w32 25 #x108 2)                               ; locked disable ignored
  (emit (a64-ldrw 2 25 #x104)) (emit (a64-strw 2 20 #x20)) ; shared[0x20] = WDT0_STATUS (still enabled)
  (emit-mmio-w32 25 #x10C +wdt-unlock-key+)
  (emit-mmio-w32 25 #x108 2)                               ; unlock+disable succeeds
  (emit (a64-ldrw 2 25 #x104)) (emit (a64-strw 2 20 #x24)) ; shared[0x24] = WDT0_STATUS (0)
  ;; ==================== PILLAR 2: AArch64 CBC + SB_CSR ====================
  (emit-imm32 21 +pt-buf+)
  (emit-imm32 22 +rk-buf+)
  (emit-imm32 23 +a64-cbc-ct-buf+)
  (emit-imm32 24 +cbc-ct-buf+)
  (emit-imm32 25 +cbc-rt-buf+)
  (emit-imm32 26 +iv-buf+)
  (emit-imm32 27 +sb+)
  ;; Enable FP/SIMD in EL3 (CPTR_EL3 = 0)
  (emit-imm32 9 0)
  (emit (a64-msr-cptr-el3 9))
  ;; Load IV into v0 and expanded round keys 0..10 into v1..v11
  (emit (a64-ldr-q 0 26 0))
  (loop for r from 0 to 10 do
    (emit (a64-ldr-q (+ 1 r) 22 (* r 16))))
  ;; CBC Block 0: v12 = AES128_ENC(pt[0] ^ IV)
  (emit (a64-ldr-q 12 21 0))
  (emit (a64-eor-v16b 12 12 0))
  (loop for r from 0 to 8 do
    (emit (a64-aese 12 (+ 1 r)))
    (emit (a64-aesmc 12 12)))
  (emit (a64-aese 12 10))
  (emit (a64-eor-v16b 12 12 11))
  (emit (a64-str-q 12 23 0))
  ;; CBC Block 1: v13 = AES128_ENC(pt[1] ^ C0)
  (emit (a64-ldr-q 13 21 16))
  (emit (a64-eor-v16b 13 13 12))
  (loop for r from 0 to 8 do
    (emit (a64-aese 13 (+ 1 r)))
    (emit (a64-aesmc 13 13)))
  (emit (a64-aese 13 10))
  (emit (a64-eor-v16b 13 13 11))
  (emit (a64-str-q 13 23 16))
  ;; Compare AArch64 CBC ct vs SE +cbc-ct-buf+
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12 16 20 24 28) do
    (emit (a64-ldrw 10 23 off))
    (emit (a64-ldrw 11 24 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x28))                             ; shared[0x28] = CBC enc match (want 8)
  ;; Compare SE CBC decrypt round-trip vs +pt-buf+
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12 16 20 24 28) do
    (emit (a64-ldrw 10 25 off))
    (emit (a64-ldrw 11 21 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x2C))                             ; shared[0x2C] = CBC dec match (want 8)
  ;; Attempt to clear sticky SB_CSR (#x6000C200)
  (emit-mmio-w32 27 0 0)
  (emit (a64-ldrw 2 27 0))
  (emit (a64-strw 2 20 #x30))                              ; shared[0x30] = SB_CSR (want #x12)
  ;; ==================== PILLAR 3: AArch64 CTR + CMAC + Key-Unwrap ====================
  (emit-imm32 23 +a64-ctr-ct-buf+)
  (emit-imm32 24 +ctr-ct-buf+)
  (emit-imm32 25 +ctr-rt-buf+)
  (emit-imm32 26 +ctr0-buf+)
  (emit-imm32 27 +cmac-buf+)
  ;; CTR Block 0: v12 = AES128_ENC(CTR0) ^ pt[0]
  (emit (a64-ldr-q 12 26 0))
  (loop for r from 0 to 8 do
    (emit (a64-aese 12 (+ 1 r)))
    (emit (a64-aesmc 12 12)))
  (emit (a64-aese 12 10))
  (emit (a64-eor-v16b 12 12 11))
  (emit (a64-ldr-q 14 21 0))
  (emit (a64-eor-v16b 12 12 14))
  (emit (a64-str-q 12 23 0))
  ;; CTR Block 1: v13 = AES128_ENC(CTR1) ^ pt[1]
  (emit (a64-ldr-q 13 26 16))
  (loop for r from 0 to 8 do
    (emit (a64-aese 13 (+ 1 r)))
    (emit (a64-aesmc 13 13)))
  (emit (a64-aese 13 10))
  (emit (a64-eor-v16b 13 13 11))
  (emit (a64-ldr-q 14 21 16))
  (emit (a64-eor-v16b 13 13 14))
  (emit (a64-str-q 13 23 16))
  ;; Compare AArch64 CTR ct vs SE +ctr-ct-buf+
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12 16 20 24 28) do
    (emit (a64-ldrw 10 23 off))
    (emit (a64-ldrw 11 24 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x34))                             ; shared[0x34] = CTR enc match (want 8)
  ;; Compare SE CTR decrypt round-trip vs +pt-buf+
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12 16 20 24 28) do
    (emit (a64-ldrw 10 25 off))
    (emit (a64-ldrw 11 21 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x38))                             ; shared[0x38] = CTR dec match (want 8)
  ;; Compare SE CMAC vs +cmac-want-buf+
  (emit-imm32 15 +cmac-want-buf+)
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12) do
    (emit (a64-ldrw 10 27 off))
    (emit (a64-ldrw 11 15 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x3C))                             ; shared[0x3C] = CMAC match (want 4)
  ;; Compare SE key-unwrap ct vs +unwrap-want-buf+
  (emit-imm32 14 +unwrap-ct-buf+)
  (emit-imm32 15 +unwrap-want-buf+)
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12) do
    (emit (a64-ldrw 10 14 off))
    (emit (a64-ldrw 11 15 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x40))                             ; shared[0x40] = unwrap match (want 4)
  ;; ==================== PILLAR 4: Board Peripherals ====================
  (emit-imm32 22 +i2c1+)
  (emit-imm32 23 +uarta+)
  (emit-imm32 24 +pwm+)
  (emit-imm32 25 +dsi+)
  (emit-imm32 26 +mselect+)
  ;; I2C1: read MAX17050 VCELL and BQ24193 reg #x01
  (emit-mmio-w32 22 #x04 +max17050-w+)
  (emit-mmio-w32 22 #x0C #x09)
  (emit-mmio-w32 22 #x00 #x200)
  (emit-mmio-w32 22 #x04 +max17050-r+)
  (emit-mmio-w32 22 #x00 #x242)
  (emit (a64-ldrw 2 22 #x0C)) (emit (a64-strw 2 20 #x44)) ; shared[0x44] = VCELL
  (emit (a64-ldrw 2 22 #x1C)) (emit (a64-strw 2 20 #x48)) ; shared[0x48] = I2C1 STATUS
  (emit-mmio-w32 22 #x04 +bq24193-w+)
  (emit-mmio-w32 22 #x0C #x01)
  (emit-mmio-w32 22 #x00 #x200)
  (emit-mmio-w32 22 #x04 +bq24193-r+)
  (emit-mmio-w32 22 #x00 #x240)
  (emit (a64-ldrw 2 22 #x0C)) (emit (a64-strw 2 20 #x4C)) ; shared[0x4C] = BQ24193 reg #x01
  (emit (a64-ldrw 2 22 #x1C)) (emit (a64-strw 2 20 #x50)) ; shared[0x50] = I2C1 STATUS
  ;; UART-A: verify DLL/DLM/LSR and update SPR #x5A -> #xA5
  (emit-mmio-w32 23 #x0C #x83)
  (emit (a64-ldrw 2 23 #x00)) (emit (a64-strw 2 20 #x54)) ; shared[0x54] = DLL
  (emit (a64-ldrw 2 23 #x04)) (emit (a64-strw 2 20 #x58)) ; shared[0x58] = DLM
  (emit-mmio-w32 23 #x0C #x03)
  (emit (a64-ldrw 2 23 #x1C)) (emit (a64-strw 2 20 #x5C)) ; shared[0x5C] = SPR (from BPMP)
  (emit-mmio-w32 23 #x1C +uart-spr-ccplx+)
  (emit (a64-ldrw 2 23 #x1C)) (emit (a64-strw 2 20 #x60)) ; shared[0x60] = SPR (updated)
  (emit (a64-ldrw 2 23 #x14)) (emit (a64-strw 2 20 #x64)) ; shared[0x64] = LSR
  ;; PWM: verify CSR_0/1 and program/read back CSR_2
  (emit (a64-ldrw 2 24 #x00)) (emit (a64-strw 2 20 #x68)) ; shared[0x68] = PWM_CSR_0
  (emit (a64-ldrw 2 24 #x10)) (emit (a64-strw 2 20 #x6C)) ; shared[0x6C] = PWM_CSR_1
  (emit-mmio-w32 24 #x20 +pwm2-val+)
  (emit (a64-ldrw 2 24 #x20)) (emit (a64-strw 2 20 #x70)) ; shared[0x70] = PWM_CSR_2
  ;; DSI: drain 3-word JDI LAM062M109A panel ID reply
  (emit (a64-ldrw 2 25 #x24)) (emit (a64-strw 2 20 #x74)) ; shared[0x74] = #x87
  (emit (a64-ldrw 2 25 #x24)) (emit (a64-strw 2 20 #x78)) ; shared[0x78] = #x031C
  (emit (a64-ldrw 2 25 #x24)) (emit (a64-strw 2 20 #x7C)) ; shared[0x7C] = #x00090010
  (emit (a64-ldrw 2 25 #x54)) (emit (a64-strw 2 20 #x80)) ; shared[0x80] = STATUS (0)
  ;; MSELECT_CONFIG_0
  (emit (a64-ldrw 2 26 #x00)) (emit (a64-strw 2 20 #x84)) ; shared[0x84] = MSELECT_CONFIG_0
  ;; ==================== Handoff & Completion ====================
  (emit (a64-ldrw 2 19 #x50)) (emit (a64-strw 2 20 #x88)) ; shared[0x88] = PMC_SCRATCH0
  (emit (a64-ldrw 2 19 #x54)) (emit (a64-strw 2 20 #x8C)) ; shared[0x8C] = PMC_SCRATCH1
  (emit (a64-ldrw 2 19 #x58)) (emit (a64-strw 2 20 #x90)) ; shared[0x90] = PMC_SCRATCH2
  (emit (a64-ldrw 2 28 #x84)) (emit (a64-strw 2 20 #x94)) ; shared[0x94] = mbox[0x84] (magic)
  (emit-mmio-w32 19 #x5C +ack-token+)                      ; PMC_SCRATCH3 = #xC230ACCA
  (emit-mmio-w32 19 #x60 +done-mark+)                      ; PMC_SCRATCH4 = #xD2300000
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  ;; Stage all crypto vectors, expected digests, and SE DMA linked lists
  (write-words +iv-buf+ (nist-iv))
  (write-words +ctr0-buf+ (nist-ctr0))
  (write-words +ctr1-buf+ (nist-ctr1))
  (write-words +pt-buf+ (nist-pt))
  (write-words +rk-buf+ (expand-aes128-keys (nist-key)))
  (write-words +cbc-ct-buf+ '(0 0 0 0 0 0 0 0))
  (write-words +cbc-rt-buf+ '(0 0 0 0 0 0 0 0))
  (write-words +rng-buf+ '(0 0 0 0))
  (write-words +ctr-ct-buf+ '(0 0 0 0 0 0 0 0))
  (write-words +ctr-rt-buf+ '(0 0 0 0 0 0 0 0))
  (write-words +a64-cbc-ct-buf+ '(0 0 0 0 0 0 0 0))
  (write-words +a64-ctr-ct-buf+ '(0 0 0 0 0 0 0 0))
  (write-words +cmac-in-buf+ (cmac-m-last))
  (write-words +cmac-buf+ '(0 0 0 0))
  (write-words +cmac-want-buf+ (cmac-want))
  (write-words +wrap-buf+ (wrapped-key))
  (write-words +unwrap-pt-buf+ (unwrap-pt))
  (write-words +unwrap-ct-buf+ '(0 0 0 0))
  (write-words +unwrap-want-buf+ (unwrap-want))
  (write-words +rsa-mod-buf+ (rsa-mod-words))
  (write-words +rsa-msg-buf+ (rsa-msg-words))
  (se-ll +pt-in-ll+ +pt-buf+ 32)
  (se-ll +cbc-ct-out-ll+ +cbc-ct-buf+ 32)
  (se-ll +cbc-ct-in-ll+ +cbc-ct-buf+ 32)
  (se-ll +cbc-rt-out-ll+ +cbc-rt-buf+ 32)
  (se-ll +rng-out-ll+ +rng-buf+ 16)
  (se-ll +ctr-ct-out-ll+ +ctr-ct-buf+ 32)
  (se-ll +ctr-ct-in-ll+ +ctr-ct-buf+ 32)
  (se-ll +ctr-rt-out-ll+ +ctr-rt-buf+ 32)
  (se-ll +cmac-in-ll+ +cmac-in-buf+ 16)
  (se-ll +wrap-in-ll+ +wrap-buf+ 16)
  (se-ll +unwrap-pt-in-ll+ +unwrap-pt-buf+ 16)
  (se-ll +unwrap-ct-out-ll+ +unwrap-ct-buf+ 16)
  (se-ll +rsa-in-ll+ +rsa-msg-buf+ 64)
  ;; Emit unified live BPMP ARM7TDMI and CCPLEX AArch64 programs
  (emit-bpmp-program)
  (emit-core0-el3)
  ;; Cold-boot coupled dual-processor execution
  (nx-cpu-direct-reset)
  (bpmp-run-frame 8000)
  (let ((c0 (aref *ccplex* 0))
        (se-cbc-ct (read-words +cbc-ct-buf+ 8))
        (a64-cbc-ct (read-words +a64-cbc-ct-buf+ 8))
        (se-cbc-rt (read-words +cbc-rt-buf+ 8))
        (se-rng (read-words +rng-buf+ 4))
        (se-ctr-ct (read-words +ctr-ct-buf+ 8))
        (a64-ctr-ct (read-words +a64-ctr-ct-buf+ 8))
        (se-ctr-rt (read-words +ctr-rt-buf+ 8))
        (se-cmac (read-words (+ +se+ #x030) 4))
        (se-unwrap-ct (read-words +unwrap-ct-buf+ 4))
        (se-rsa-out (read-words (+ +se+ #x428) 16)))
    (check "BPMP and CCPLEX executed live code and BPMP halted"
           (list (> *bpmp-insns* 0)
                 (> (isa.a64::a64-pc c0) +tzram+)
                 (flow-cop-halted-p))
           '(t t 1))
    (check "Pillar 1: APB_MISC, CLK_RST, PINMUX sticky lock, and WDT0 verified"
           (list (r32 (+ +iram-mbox+ #x00)) (r32 (+ +shared+ #x00)) (r32 (+ +shared+ #x88))
                 (r32 (+ +iram-mbox+ #x04)) (r32 (+ +shared+ #x04))
                 (r32 (+ +iram-mbox+ #x08)) (r32 (+ +shared+ #x08)) (r32 (+ +shared+ #x8C))
                 (r32 (+ +iram-mbox+ #x0C)) (r32 (+ +shared+ #x0C)) (r32 (+ +shared+ #x10))
                 (r32 (+ +iram-mbox+ #x10)) (r32 (+ +shared+ #x14))
                 (r32 (+ +iram-mbox+ #x14)) (r32 (+ +shared+ #x90))
                 (r32 (+ +shared+ #x18)) (r32 (+ +shared+ #x1C))
                 (r32 (+ +shared+ #x20)) (r32 (+ +shared+ #x24))
                 *soc-pmc-reset-req*)
           (list +hidrev-want+ +hidrev-want+ +hidrev-want+
                 +pllc-want+ +pllc-want+
                 +pllx-want+ +pllx-want+ +pllx-want+
                 +clk-enb-set+ +clk-enb-set+ +clk-enb-after+
                 +pinmux-val+ +pinmux-val+
                 +wdt0-st-on+ +wdt0-st-on+
                 +wdt0-cfg-val+ +wdt0-st-on+
                 +wdt0-st-on+ 0 0))
    (check "Pillar 2: SE CBC encrypt/decrypt, RNG, and SB_CSR sticky lock verified"
           (list (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x18))) (r32 (+ +iram-mbox+ #x1C))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x20))) (r32 (+ +iram-mbox+ #x24))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x28))) (r32 (+ +iram-mbox+ #x2C))
                 (equal se-cbc-ct (nist-cbc-ct))
                 (equal a64-cbc-ct (nist-cbc-ct))
                 (r32 (+ +shared+ #x28))
                 (equal se-cbc-rt (nist-pt))
                 (r32 (+ +shared+ #x2C))
                 (equal se-rng (rng0-want))
                 (r32 (+ +iram-mbox+ #x30))
                 (r32 (+ +shared+ #x30))
                 (r32 +sb+))
           (list 1 0 1 0 1 0 t t 8 t 8 t +sb-lock+ +sb-lock+ +sb-lock+))
    (check "Pillar 3: SE CTR, CMAC, key-unwrap, and RSA-512 verified"
           (list (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x34))) (r32 (+ +iram-mbox+ #x38))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x40))) (r32 (+ +iram-mbox+ #x44))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x48))) (r32 (+ +iram-mbox+ #x4C))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x50))) (r32 (+ +iram-mbox+ #x54))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x58))) (r32 (+ +iram-mbox+ #x5C))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x60))) (r32 (+ +iram-mbox+ #x64))
                 (equal se-ctr-ct (nist-ctr-ct))
                 (equal a64-ctr-ct (nist-ctr-ct))
                 (r32 (+ +iram-mbox+ #x3C))
                 (r32 (+ +shared+ #x34))
                 (equal se-ctr-rt (nist-pt))
                 (r32 (+ +shared+ #x38))
                 (equal se-cmac (cmac-want))
                 (equal (read-words +cmac-buf+ 4) (cmac-want))
                 (r32 (+ +shared+ #x3C))
                 (equal se-unwrap-ct (unwrap-want))
                 (r32 (+ +shared+ #x40))
                 (equal se-rsa-out (rsa-out-want)))
           (list 1 0 1 0 1 0 1 0 1 0 1 0
                 t t (nth 3 (nist-ctr2)) 8
                 t 8
                 t t 4
                 t 4
                 t))
    (check "Pillar 4: I2C1, UART-A, PWM, DSI JDI panel ID, and MSELECT verified"
           (list (r32 (+ +iram-mbox+ #x68)) (r32 (+ +iram-mbox+ #x6C)) (r32 (+ +iram-mbox+ #x70))
                 (r32 (+ +shared+ #x44)) (r32 (+ +shared+ #x48))
                 (r32 (+ +shared+ #x4C)) (r32 (+ +shared+ #x50))
                 (r32 (+ +shared+ #x54)) (r32 (+ +shared+ #x58))
                 (r32 (+ +iram-mbox+ #x74)) (r32 (+ +shared+ #x5C)) (r32 (+ +shared+ #x60))
                 (r32 (+ +iram-mbox+ #x78)) (r32 (+ +shared+ #x64))
                 (r32 (+ +iram-mbox+ #x7C)) (r32 (+ +shared+ #x68))
                 (r32 (+ +shared+ #x6C)) (r32 (+ +shared+ #x70))
                 (r32 (+ +iram-mbox+ #x80)) (r32 (+ +shared+ #x74))
                 (r32 (+ +shared+ #x78)) (r32 (+ +shared+ #x7C)) (r32 (+ +shared+ #x80))
                 (r32 (+ +shared+ #x84)))
           (list +repsoc-want+ 0 0
                 +vcell-want+ 0 +bq-reg1-val+ 0
                 +uart-dll+ +uart-dlm+
                 +uart-spr-bpmp+ +uart-spr-bpmp+ +uart-spr-ccplx+
                 +uart-lsr-idle+ +uart-lsr-idle+
                 +pwm0-val+ +pwm0-val+ +pwm1-val+ +pwm2-val+
                 3 #x87 +dsi-id-hdr+ +dsi-id-data+ 0
                 +mselect-cfg+))
    (check "IRAM mailbox magic and PMC_SCRATCH3/4 handoff verified"
           (list (r32 (+ +shared+ #x94))
                 (r32 (+ +pmc+ #x5C))
                 (r32 (+ +pmc+ #x60)))
           (list +mbox-magic+ +ack-token+ +done-mark+))
    (check "no unmapped SoC accesses"
           sys.nx.soc::*soc-unmapped*
           0))
  (format t "nx_bpmp_ccplex_crypto_periph_grand_milestone_slice230: all passed~%"))

(run-test)
