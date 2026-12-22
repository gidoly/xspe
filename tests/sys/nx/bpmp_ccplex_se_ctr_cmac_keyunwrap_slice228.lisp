;;;; bpmp_ccplex_se_ctr_cmac_keyunwrap_slice228.lisp - Slice 228: Dual-Processor BPMP
;;;;   (ARM7TDMI) + CCPLEX (AArch64) Hardware Integration over Tegra X1 SE:
;;;;   - AES-128-CTR (NIST SP 800-38A F.5.1, 2 blocks with big-endian counter carry)
;;;;   - AES-128-CMAC (RFC 4493 Example 2, DST=HASH_REG -> SE_HASH_RESULT[0..3])
;;;;   - Key-Unwrap (DST=KEYTABLE, slot 3 -> slot 6, then FIPS-197 Appendix B encrypt)
;;;;   - RSA-512 modular exponentiation (e = 65537, DST=RSA_REG -> SE_RSA_OUTPUT[0..15])
;;;;   - Stage 1 (BPMP ARM7TDMI live code in IRAM +iram-code+ = #x40010000):
;;;;     1) Loads NIST AES-128 key into SE keyslot 3 (words 0..3) and 0 into OIV (8..11).
;;;;     2) Runs live SE AES-128-CTR encrypt (2 blocks, LAST_BLOCK=1, CTR_CNTN=1) from
;;;;        +pt-buf+ into +ctr-ct-buf+, verifies counter increment, saves status/ctr[3]
;;;;        into IRAM mailbox.
;;;;     3) Reloads initial CTR0 and runs live SE AES-128-CTR decrypt round-trip into
;;;;        +ctr-rt-buf+, saving status into IRAM mailbox.
;;;;     4) Runs live SE AES-128-CMAC (RFC 4493, 1 block, HASH_ENABLE=1, DST=HASH_REG)
;;;;        into SE_HASH_RESULT[0..3], copies digest to IRAM mailbox + +cmac-buf+.
;;;;     5) Runs live SE Key-Unwrap (DST=KEYTABLE, slot 3 decrypt -> slot 6 quad 0), then
;;;;        encrypts +unwrap-pt-buf+ with derived keyslot 6 into +unwrap-ct-buf+.
;;;;     6) Loads 512-bit modulus via BPMP loop + exponent 65537 into SE_RSA_KEYTABLE
;;;;        slot 0 and runs live SE RSA-512 modexp (DST=RSA_REG -> SE_RSA_OUTPUT[0..15]).
;;;;     7) Mirrors ctr_ct[0] -> PMC_SCRATCH0, cmac[0] -> PMC_SCRATCH1, unwrap_ct[0] ->
;;;;        PMC_SCRATCH2, writes mailbox magic #xB228C0DE, wakes CCPLEX Core 0, halts COP.
;;;;   - Stage 2 (CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+ = #x7C010000):
;;;;     1) Enables FP/SIMD in EL3 (CPTR_EL3 = 0) and independently computes 2-block
;;;;        AES-128-CTR encrypt using live AArch64 AESE/AESMC/EOR against CTR0 and CTR1.
;;;;     2) Compares all 8 u32 words of AArch64 CTR ciphertext against SE +ctr-ct-buf+,
;;;;        all 8 u32 words of SE CTR decrypt round-trip +ctr-rt-buf+ against +pt-buf+,
;;;;        all 4 u32 words of SE CMAC digest against expected RFC 4493 tag, and all 4
;;;;        u32 words of SE key-unwrap ciphertext against FIPS-197 Appendix B.
;;;;     3) Mirrors PMC_SCRATCH0..2 and mailbox magic into +shared+, writes ack token
;;;;        #xC228ACCA to PMC_SCRATCH3 and completion marker #xD2280000 to PMC_SCRATCH4.
;;;;   - Stage 3 (Verification):
;;;;     1) Verify BPMP and CCPLEX executed live code and BPMP halted.
;;;;     2) Verify all SE ops completed OP_DONE with ERR_STATUS=0.
;;;;     3) Verify AES-128-CTR ciphertext, counter carry, and decrypt round-trip.
;;;;     4) Verify AES-128-CMAC digest in SE_HASH_RESULT[0..3] matches RFC 4493.
;;;;     5) Verify Key-Unwrap DST=KEYTABLE derived keyslot 6 matches FIPS-197 Appendix B.
;;;;     6) Verify SE RSA-512 modexp output in SE_RSA_OUTPUT[0..15].
;;;;     7) Verify IRAM mailbox magic, PMC_SCRATCH0..4 handoff, and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-ccplex-se-ctr-cmac-keyunwrap-slice228
  (:use :cl :core :lib :dev.soc.tegra
        :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-ccplex-se-ctr-cmac-keyunwrap-slice228)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+        #xFFFFFFFF)
(defconstant +iram-code+  #x40010000)
(defconstant +iram-lit+   #x40010800)
(defconstant +iram-mbox+  #x4001F000)
(defconstant +car+        #x60006000)
(defconstant +flow+       #x60007000)
(defconstant +sb+         #x6000C200)
(defconstant +pmc+        #x7000E400)
(defconstant +se+         #x70012000)
(defconstant +tzram+      #x7C010000)

;; DRAM layout (all buffers 16-byte / 32-byte aligned)
(defconstant +shared+           #x80020000)
(defconstant +pt-in-ll+         #x80100000)
(defconstant +ctr-ct-out-ll+    #x80100020)
(defconstant +ctr-ct-in-ll+     #x80100040)
(defconstant +ctr-rt-out-ll+    #x80100060)
(defconstant +cmac-in-ll+       #x80100080)
(defconstant +wrap-in-ll+       #x801000A0)
(defconstant +unwrap-pt-in-ll+  #x801000C0)
(defconstant +unwrap-ct-out-ll+ #x801000E0)
(defconstant +rsa-in-ll+        #x80100100)

(defconstant +ctr0-buf+         #x80100200)
(defconstant +ctr1-buf+         #x80100210)
(defconstant +pt-buf+           #x80100220)
(defconstant +ctr-ct-buf+       #x80100260)
(defconstant +ctr-rt-buf+       #x801002A0)
(defconstant +cmac-in-buf+      #x801002E0)
(defconstant +cmac-buf+         #x80100300)
(defconstant +cmac-want-buf+    #x80100320)
(defconstant +wrap-buf+         #x80100340)
(defconstant +unwrap-pt-buf+    #x80100360)
(defconstant +unwrap-ct-buf+    #x80100380)
(defconstant +unwrap-want-buf+  #x801003A0)
(defconstant +rsa-mod-buf+      #x80100400)
(defconstant +rsa-msg-buf+      #x80100480)
(defconstant +rk-buf+           #x80100500)
(defconstant +a64-ct-buf+       #x80100600)

(defconstant +keyslot+    3)
(defconstant +dst-slot+   6)
(defconstant +mbox-magic+ #xB228C0DE)
(defconstant +ack-token+  #xC228ACCA)
(defconstant +done-mark+  #xD2280000)

;; NIST SP 800-38A F.5.1 AES-128-CTR 2-block test vector (LE u32 words)
(defun nist-key () '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defun nist-ctr0 () '(#xF3F2F1F0 #xF7F6F5F4 #xFBFAF9F8 #xFFFEFDFC))
(defun nist-ctr1 () '(#xF3F2F1F0 #xF7F6F5F4 #xFBFAF9F8 #x00FFFDFC))
(defun nist-ctr2 () '(#xF3F2F1F0 #xF7F6F5F4 #xFBFAF9F8 #x01FFFDFC))
(defun nist-pt ()
  '(#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373
    #x578A2DAE #x9CAC031E #xAC6FB79E #x518EAF45))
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

(defun s228-aes-sub-word (w)
  (declare (type u32 w))
  (logior (aref *aes-sbox* (logand w #xFF))
          (ash (aref *aes-sbox* (logand (ash w -8) #xFF)) 8)
          (ash (aref *aes-sbox* (logand (ash w -16) #xFF)) 16)
          (ash (aref *aes-sbox* (logand (ash w -24) #xFF)) 24)))

(defun s228-aes-rot-word (w)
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
          (setq tmp (logxor (s228-aes-sub-word (s228-aes-rot-word tmp))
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

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (let ((key  (nist-key))
        (ctr0 (nist-ctr0)))
    (put-bpmp-lits
     (list +iram-mbox+                                    ; 0: IRAM mailbox base
           (+ +se+ #x31C)                                 ; 1: SE_CRYPTO_KEYTABLE_ADDR
           (+ +se+ #x320)                                 ; 2: SE_CRYPTO_KEYTABLE_DATA
           (logior (ash +keyslot+ 4) 0)                   ; 3: slot 3 key word 0
           (nth 0 key)                                    ; 4: key word 0
           (logior (ash +keyslot+ 4) 1)                   ; 5: slot 3 key word 1
           (nth 1 key)                                    ; 6: key word 1
           (logior (ash +keyslot+ 4) 2)                   ; 7: slot 3 key word 2
           (nth 2 key)                                    ; 8: key word 2
           (logior (ash +keyslot+ 4) 3)                   ; 9: slot 3 key word 3
           (nth 3 key)                                    ; 10: key word 3
           (+ +se+ #x308)                                 ; 11: SE_CRYPTO_LINEAR_CTR[0]
           (nth 0 ctr0)                                   ; 12: CTR0[0]
           (+ +se+ #x30C)                                 ; 13: SE_CRYPTO_LINEAR_CTR[1]
           (nth 1 ctr0)                                   ; 14: CTR0[1]
           (+ +se+ #x310)                                 ; 15: SE_CRYPTO_LINEAR_CTR[2]
           (nth 2 ctr0)                                   ; 16: CTR0[2]
           (+ +se+ #x314)                                 ; 17: SE_CRYPTO_LINEAR_CTR[3]
           (nth 3 ctr0)                                   ; 18: CTR0[3]
           (+ +se+ #x010)                                 ; 19: SE_INT_STATUS
           #x1001A                                        ; 20: W1C INT_STATUS mask
           (+ +se+ #x804)                                 ; 21: SE_ERR_STATUS
           #x4                                            ; 22: W1C ERR_STATUS mask
           (+ +se+ #x014)                                 ; 23: SE_CONFIG
           #x00001000                                     ; 24: AES-128 enc -> mem
           (+ +se+ #x304)                                 ; 25: SE_CRYPTO_CONFIG
           (logior (ash +keyslot+ 24) (ash 1 11) (ash 1 8) (ash 3 3) (ash 3 1)) ; 26: CTR
           (+ +se+ #x318)                                 ; 27: SE_CRYPTO_LAST_BLOCK
           1                                              ; 28: 2 blocks (LAST_BLOCK=1) / START
           (+ +se+ #x018)                                 ; 29: SE_IN_LL_ADDR
           +pt-in-ll+                                     ; 30: plaintext IN LL
           (+ +se+ #x024)                                 ; 31: SE_OUT_LL_ADDR
           +ctr-ct-out-ll+                                ; 32: CTR ct OUT LL
           (+ +se+ #x008)                                 ; 33: SE_OPERATION
           +ctr-ct-in-ll+                                 ; 34: CTR ct IN LL
           +ctr-rt-out-ll+                                ; 35: CTR rt OUT LL
           #x00001004                                     ; 36: AES-128 enc -> HASH_REG
           (logior (ash +keyslot+ 24) (ash 1 8) (ash 2 5) (ash 2 1) 1) ; 37: CMAC
           0                                              ; 38: 0 (1 block / unused)
           +cmac-in-ll+                                   ; 39: CMAC IN LL
           (+ +se+ #x030)                                 ; 40: SE_HASH_RESULT[0]
           (+ +se+ #x034)                                 ; 41: SE_HASH_RESULT[1]
           (+ +se+ #x038)                                 ; 42: SE_HASH_RESULT[2]
           (+ +se+ #x03C)                                 ; 43: SE_HASH_RESULT[3]
           +cmac-buf+                                     ; 44: CMAC DRAM buffer
           #x00000108                                     ; 45: AES-128 dec -> KEYTABLE
           (+ +se+ #x330)                                 ; 46: SE_CRYPTO_KEYTABLE_DST
           (ash +dst-slot+ 8)                             ; 47: dst slot 6, quad 0
           (ash +keyslot+ 24)                             ; 48: slot 3 ECB dec
           +wrap-in-ll+                                   ; 49: wrapped key IN LL
           (logior (ash +dst-slot+ 24) (ash 1 8))         ; 50: slot 6 ECB enc
           +unwrap-pt-in-ll+                              ; 51: unwrap test PT IN LL
           +unwrap-ct-out-ll+                             ; 52: unwrap test CT OUT LL
           (+ +se+ #x420)                                 ; 53: SE_RSA_KEYTABLE_ADDR
           (+ +se+ #x424)                                 ; 54: SE_RSA_KEYTABLE_DATA
           +rsa-mod-buf+                                  ; 55: RSA modulus DRAM buffer
           #x00000040                                     ; 56: RSA slot 0, ty=1 (mod), word 0
           16                                             ; 57: 16 words (512-bit)
           65537                                          ; 58: RSA exponent e = 65537
           (+ +se+ #x400)                                 ; 59: SE_RSA_CONFIG
           (+ +se+ #x404)                                 ; 60: SE_RSA_KEY_SIZE
           (+ +se+ #x408)                                 ; 61: SE_RSA_EXP_SIZE
           #x00004010                                     ; 62: RSA -> RSA_REG (dst=4)
           +rsa-in-ll+                                    ; 63: RSA msg IN LL
           +ctr-ct-buf+                                   ; 64: CTR ct DRAM buffer
           (+ +pmc+ #x050)                                ; 65: PMC_SCRATCH0
           (+ +pmc+ #x054)                                ; 66: PMC_SCRATCH1
           +unwrap-ct-buf+                                ; 67: unwrap ct DRAM buffer
           (+ +pmc+ #x058)                                ; 68: PMC_SCRATCH2
           +mbox-magic+                                   ; 69: mailbox magic
           (+ +flow+ #x40)                                ; 70: FLOW_CTLR_RAM_REPAIR
           (+ +pmc+ #x30)                                 ; 71: PMC_PWRGATE_TOGGLE
           #x100                                          ; 72: CRAIL (0)
           #x10F                                          ; 73: C0NC (15)
           #x10E                                          ; 74: CE0 (14)
           (+ +sb+ #x30)                                  ; 75: SB_AA64_RESET_LOW
           (logior +tzram+ 1)                             ; 76: TZRAM | 1
           (+ +sb+ #x34)                                  ; 77: SB_AA64_RESET_HIGH
           (+ +car+ #x454)                                ; 78: RST_CPUG_CMPLX_CLR
           (logior 1 (ash 1 16) (ash 1 29))               ; 79: release Core 0
           (+ +flow+ #x04)                                ; 80: FLOW_CTLR_HALT_COP_EVENTS
           #x40000000)))                                  ; 81: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)                                       ; MOV R0, #0x40000000
  (emit #xE3800801)                                       ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                       ; ORR R0, R0, #0x00000800
  (emit (arm-ldr 4 0 (* 4 0)))                            ; R4 = +iram-mbox+
  ;; 1) Load NIST AES-128 key into SE keyslot 3
  (emit-bpmp-store-lit 1 3)  (emit-bpmp-store-lit 2 4)
  (emit-bpmp-store-lit 1 5)  (emit-bpmp-store-lit 2 6)
  (emit-bpmp-store-lit 1 7)  (emit-bpmp-store-lit 2 8)
  (emit-bpmp-store-lit 1 9)  (emit-bpmp-store-lit 2 10)
  ;; 2) SE AES-128-CTR encrypt (2 blocks, CTR0 -> CTR1 -> CTR2)
  (emit-bpmp-store-lit 11 12) (emit-bpmp-store-lit 13 14)
  (emit-bpmp-store-lit 15 16) (emit-bpmp-store-lit 17 18)
  (emit-bpmp-store-lit 19 20) (emit-bpmp-store-lit 21 22)
  (emit-bpmp-store-lit 23 24)                             ; SE_CONFIG = AES-128 enc -> mem
  (emit-bpmp-store-lit 25 26)                             ; SE_CRYPTO_CONFIG = CTR
  (emit-bpmp-store-lit 27 28)                             ; LAST_BLOCK = 1 (2 blocks)
  (emit-bpmp-store-lit 29 30)                             ; IN_LL = +pt-in-ll+
  (emit-bpmp-store-lit 31 32)                             ; OUT_LL = +ctr-ct-out-ll+
  (emit-bpmp-store-lit 33 28)                             ; SE_OPERATION = START
  (emit-bpmp-copy-reg 19 4 #x00)                          ; mbox[0x00] = ctr enc INT_STATUS
  (emit-bpmp-copy-reg 21 4 #x04)                          ; mbox[0x04] = ctr enc ERR_STATUS
  (emit-bpmp-copy-reg 17 4 #x28)                          ; mbox[0x28] = post-CTR linear_ctr[3]
  ;; 3) SE AES-128-CTR decrypt round-trip (reload CTR0)
  (emit-bpmp-store-lit 11 12) (emit-bpmp-store-lit 13 14)
  (emit-bpmp-store-lit 15 16) (emit-bpmp-store-lit 17 18)
  (emit-bpmp-store-lit 19 20) (emit-bpmp-store-lit 21 22)
  (emit-bpmp-store-lit 29 34)                             ; IN_LL = +ctr-ct-in-ll+
  (emit-bpmp-store-lit 31 35)                             ; OUT_LL = +ctr-rt-out-ll+
  (emit-bpmp-store-lit 33 28)                             ; SE_OPERATION = START
  (emit-bpmp-copy-reg 19 4 #x08)                          ; mbox[0x08] = ctr dec INT_STATUS
  (emit-bpmp-copy-reg 21 4 #x0C)                          ; mbox[0x0C] = ctr dec ERR_STATUS
  ;; 4) SE AES-128-CMAC (RFC 4493, 1 block, DST=HASH_REG)
  (emit-bpmp-store-lit 19 20) (emit-bpmp-store-lit 21 22)
  (emit-bpmp-store-lit 23 36)                             ; SE_CONFIG = AES-128 enc -> HASH_REG
  (emit-bpmp-store-lit 25 37)                             ; SE_CRYPTO_CONFIG = CMAC
  (emit-bpmp-store-lit 27 38)                             ; LAST_BLOCK = 0 (1 block)
  (emit-bpmp-store-lit 29 39)                             ; IN_LL = +cmac-in-ll+
  (emit-bpmp-store-lit 31 38)                             ; OUT_LL = 0
  (emit-bpmp-store-lit 33 28)                             ; SE_OPERATION = START
  (emit-bpmp-copy-reg 19 4 #x10)                          ; mbox[0x10] = cmac INT_STATUS
  (emit-bpmp-copy-reg 21 4 #x14)                          ; mbox[0x14] = cmac ERR_STATUS
  (emit (arm-ldr 5 0 (* 4 44)))                           ; R5 = +cmac-buf+
  (emit-bpmp-copy-reg 40 5 #x00)
  (emit-bpmp-copy-reg 41 5 #x04)
  (emit-bpmp-copy-reg 42 5 #x08)
  (emit-bpmp-copy-reg 43 5 #x0C)
  ;; 5a) SE Key-Unwrap (DST=KEYTABLE: slot 3 decrypt -> slot 6 quad 0)
  (emit-bpmp-store-lit 19 20) (emit-bpmp-store-lit 21 22)
  (emit-bpmp-store-lit 23 45)                             ; SE_CONFIG = AES-128 dec -> KEYTABLE
  (emit-bpmp-store-lit 46 47)                             ; SE_CRYPTO_KEYTABLE_DST = slot 6 q0
  (emit-bpmp-store-lit 25 48)                             ; SE_CRYPTO_CONFIG = slot 3 ECB dec
  (emit-bpmp-store-lit 27 38)                             ; LAST_BLOCK = 0 (1 block)
  (emit-bpmp-store-lit 29 49)                             ; IN_LL = +wrap-in-ll+
  (emit-bpmp-store-lit 31 38)                             ; OUT_LL = 0
  (emit-bpmp-store-lit 33 28)                             ; SE_OPERATION = START
  (emit-bpmp-copy-reg 19 4 #x18)                          ; mbox[0x18] = unwrap INT_STATUS
  (emit-bpmp-copy-reg 21 4 #x1C)                          ; mbox[0x1C] = unwrap ERR_STATUS
  ;; 5b) Encrypt test block with derived keyslot 6 (FIPS-197 Appendix B)
  (emit-bpmp-store-lit 19 20) (emit-bpmp-store-lit 21 22)
  (emit-bpmp-store-lit 23 24)                             ; SE_CONFIG = AES-128 enc -> mem
  (emit-bpmp-store-lit 25 50)                             ; SE_CRYPTO_CONFIG = slot 6 ECB enc
  (emit-bpmp-store-lit 27 38)                             ; LAST_BLOCK = 0 (1 block)
  (emit-bpmp-store-lit 29 51)                             ; IN_LL = +unwrap-pt-in-ll+
  (emit-bpmp-store-lit 31 52)                             ; OUT_LL = +unwrap-ct-out-ll+
  (emit-bpmp-store-lit 33 28)                             ; SE_OPERATION = START
  (emit-bpmp-copy-reg 19 4 #x20)                          ; mbox[0x20] = derived enc INT_STATUS
  (emit-bpmp-copy-reg 21 4 #x24)                          ; mbox[0x24] = derived enc ERR_STATUS
  ;; 6) Load RSA-512 modulus via compact loop + exponent 65537, run RSA modexp -> RSA_REG
  (emit (arm-ldr 1 0 (* 4 53)))                           ; R1 = SE_RSA_KEYTABLE_ADDR
  (emit (arm-ldr 2 0 (* 4 54)))                           ; R2 = SE_RSA_KEYTABLE_DATA
  (emit (arm-ldr 3 0 (* 4 55)))                           ; R3 = +rsa-mod-buf+
  (emit (arm-ldr 5 0 (* 4 56)))                           ; R5 = #x40 (slot 0, mod, w0)
  (emit (arm-ldr 6 0 (* 4 57)))                           ; R6 = 16
  (emit (arm-str 5 1 0))                                  ; STR R5, [R1]
  (emit (arm-ldr-post4 7 3))                              ; LDR R7, [R3], #4
  (emit (arm-str 7 2 0))                                  ; STR R7, [R2]
  (emit (arm-add-imm 5 5 1))                              ; ADD R5, R5, #1
  (emit (arm-subs-imm 6 6 1))                             ; SUBS R6, R6, #1
  (emit (arm-bne-rel 5))                                  ; BNE loop
  (emit-bpmp-store-lit 53 38)                             ; RSA addr = slot 0, exp, w0
  (emit-bpmp-store-lit 54 58)                             ; RSA data = 65537
  (emit-bpmp-store-lit 59 38)                             ; SE_RSA_CONFIG = slot 0
  (emit-bpmp-store-lit 60 38)                             ; SE_RSA_KEY_SIZE = 0 (512-bit)
  (emit-bpmp-store-lit 61 28)                             ; SE_RSA_EXP_SIZE = 1 word
  (emit-bpmp-store-lit 19 20) (emit-bpmp-store-lit 21 22)
  (emit-bpmp-store-lit 23 62)                             ; SE_CONFIG = RSA -> RSA_REG
  (emit-bpmp-store-lit 29 63)                             ; IN_LL = +rsa-in-ll+
  (emit-bpmp-store-lit 31 38)                             ; OUT_LL = 0
  (emit-bpmp-store-lit 33 28)                             ; SE_OPERATION = START
  (emit-bpmp-copy-reg 19 4 #x2C)                          ; mbox[0x2C] = rsa INT_STATUS
  (emit-bpmp-copy-reg 21 4 #x30)                          ; mbox[0x30] = rsa ERR_STATUS
  ;; 7) Mirror handoff values to PMC_SCRATCH0..2 and mailbox magic
  (emit (arm-ldr 1 0 (* 4 64)))                           ; R1 = +ctr-ct-buf+
  (emit (arm-ldr 2 1 0))                                  ; R2 = ctr_ct[0]
  (emit (arm-ldr 3 0 (* 4 65)))                           ; R3 = PMC_SCRATCH0
  (emit (arm-str 2 3 0))                                  ; SCRATCH0 = ctr_ct[0]
  (emit (arm-ldr 1 0 (* 4 44)))                           ; R1 = +cmac-buf+
  (emit (arm-ldr 2 1 0))                                  ; R2 = cmac[0]
  (emit (arm-ldr 3 0 (* 4 66)))                           ; R3 = PMC_SCRATCH1
  (emit (arm-str 2 3 0))                                  ; SCRATCH1 = cmac[0]
  (emit (arm-ldr 1 0 (* 4 67)))                           ; R1 = +unwrap-ct-buf+
  (emit (arm-ldr 2 1 0))                                  ; R2 = unwrap_ct[0]
  (emit (arm-ldr 3 0 (* 4 68)))                           ; R3 = PMC_SCRATCH2
  (emit (arm-str 2 3 0))                                  ; SCRATCH2 = unwrap_ct[0]
  (emit (arm-ldr 2 0 (* 4 69)))                           ; R2 = +mbox-magic+
  (emit (arm-str 2 4 #x34))                               ; mbox[0x34] = magic
  ;; 8) Bring up CCPLEX Core 0 and halt COP
  (emit-bpmp-store-lit 70 28)                             ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 71 72)                             ; power on CRAIL
  (emit-bpmp-store-lit 71 73)                             ; power on C0NC
  (emit-bpmp-store-lit 71 74)                             ; power on CE0
  (emit-bpmp-store-lit 75 76)                             ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 77 38)                             ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 78 79)                             ; CAR RST_CPUG_CMPLX_CLR
  (emit-bpmp-store-lit 80 81)                             ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

;; Stage 2: CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+
(defun emit-core0-el3 ()
  (emit-at +tzram+)
  (emit-imm32 19 +pmc+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +pt-buf+)
  (emit-imm32 22 +rk-buf+)
  (emit-imm32 23 +a64-ct-buf+)
  (emit-imm32 24 +ctr-ct-buf+)
  (emit-imm32 25 +ctr-rt-buf+)
  (emit-imm32 26 +ctr0-buf+)
  (emit-imm32 27 +cmac-buf+)
  (emit-imm32 28 +iram-mbox+)
  ;; Enable FP/SIMD in EL3 (CPTR_EL3 = 0)
  (emit-imm32 9 0)
  (emit (a64-msr-cptr-el3 9))
  ;; Load expanded round keys 0..10 into v1..v11
  (loop for r from 0 to 10 do
    (emit (a64-ldr-q (+ 1 r) 22 (* r 16))))
  ;; Block 0: v12 = AES128_ENC(CTR0) ^ pt[0]
  (emit (a64-ldr-q 12 26 0))
  (loop for r from 0 to 8 do
    (emit (a64-aese 12 (+ 1 r)))
    (emit (a64-aesmc 12 12)))
  (emit (a64-aese 12 10))
  (emit (a64-eor-v16b 12 12 11))
  (emit (a64-ldr-q 14 21 0))
  (emit (a64-eor-v16b 12 12 14))
  (emit (a64-str-q 12 23 0))
  ;; Block 1: v13 = AES128_ENC(CTR1) ^ pt[1]
  (emit (a64-ldr-q 13 26 16))
  (loop for r from 0 to 8 do
    (emit (a64-aese 13 (+ 1 r)))
    (emit (a64-aesmc 13 13)))
  (emit (a64-aese 13 10))
  (emit (a64-eor-v16b 13 13 11))
  (emit (a64-ldr-q 14 21 16))
  (emit (a64-eor-v16b 13 13 14))
  (emit (a64-str-q 13 23 16))
  ;; Compare 8 u32 words of +a64-ct-buf+ (x23) vs SE +ctr-ct-buf+ (x24)
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12 16 20 24 28) do
    (emit (a64-ldrw 10 23 off))
    (emit (a64-ldrw 11 24 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x00))                            ; shared[0x00] = CTR enc match (want 8)
  ;; Compare 8 u32 words of SE CTR decrypt round-trip +ctr-rt-buf+ (x25) vs +pt-buf+ (x21)
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12 16 20 24 28) do
    (emit (a64-ldrw 10 25 off))
    (emit (a64-ldrw 11 21 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x04))                            ; shared[0x04] = CTR dec match (want 8)
  ;; Compare 4 u32 words of SE CMAC +cmac-buf+ (x27) vs +cmac-want-buf+
  (emit-imm32 15 +cmac-want-buf+)
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12) do
    (emit (a64-ldrw 10 27 off))
    (emit (a64-ldrw 11 15 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x08))                            ; shared[0x08] = CMAC match (want 4)
  ;; Compare 4 u32 words of SE key-unwrap ct vs +unwrap-want-buf+
  (emit-imm32 14 +unwrap-ct-buf+)
  (emit-imm32 15 +unwrap-want-buf+)
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12) do
    (emit (a64-ldrw 10 14 off))
    (emit (a64-ldrw 11 15 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x0C))                            ; shared[0x0C] = unwrap match (want 4)
  ;; Copy PMC_SCRATCH0..2 and mailbox magic
  (emit (a64-ldrw 2 19 #x050)) (emit (a64-strw 2 20 #x10)) ; shared[0x10] = SCRATCH0
  (emit (a64-ldrw 2 19 #x054)) (emit (a64-strw 2 20 #x14)) ; shared[0x14] = SCRATCH1
  (emit (a64-ldrw 2 19 #x058)) (emit (a64-strw 2 20 #x18)) ; shared[0x18] = SCRATCH2
  (emit (a64-ldrw 2 28 #x034)) (emit (a64-strw 2 20 #x1C)) ; shared[0x1C] = mbox[0x34] (magic)
  ;; Write ack token and completion marker
  (emit-mmio-w32 19 #x05C +ack-token+)                    ; SCRATCH3 = ack token
  (emit-mmio-w32 19 #x060 +done-mark+)                    ; SCRATCH4 = completion marker
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  ;; Stage test vectors, expected digests, and SE DMA lists
  (write-words +ctr0-buf+ (nist-ctr0))
  (write-words +ctr1-buf+ (nist-ctr1))
  (write-words +pt-buf+ (nist-pt))
  (write-words +rk-buf+ (expand-aes128-keys (nist-key)))
  (write-words +ctr-ct-buf+ '(0 0 0 0 0 0 0 0))
  (write-words +ctr-rt-buf+ '(0 0 0 0 0 0 0 0))
  (write-words +a64-ct-buf+ '(0 0 0 0 0 0 0 0))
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
  (se-ll +ctr-ct-out-ll+ +ctr-ct-buf+ 32)
  (se-ll +ctr-ct-in-ll+ +ctr-ct-buf+ 32)
  (se-ll +ctr-rt-out-ll+ +ctr-rt-buf+ 32)
  (se-ll +cmac-in-ll+ +cmac-in-buf+ 16)
  (se-ll +wrap-in-ll+ +wrap-buf+ 16)
  (se-ll +unwrap-pt-in-ll+ +unwrap-pt-buf+ 16)
  (se-ll +unwrap-ct-out-ll+ +unwrap-ct-buf+ 16)
  (se-ll +rsa-in-ll+ +rsa-msg-buf+ 64)
  ;; Emit live BPMP ARM7TDMI and CCPLEX AArch64 programs
  (emit-bpmp-program)
  (emit-core0-el3)
  ;; Reset CPUs and run coupled lockstep execution
  (nx-cpu-direct-reset)
  (bpmp-run-frame 3600)
  (let ((c0 (aref *ccplex* 0))
        (se-ctr-ct (read-words +ctr-ct-buf+ 8))
        (a64-ct (read-words +a64-ct-buf+ 8))
        (se-ctr-rt (read-words +ctr-rt-buf+ 8))
        (se-cmac (read-words (+ +se+ #x030) 4))
        (se-unwrap-ct (read-words +unwrap-ct-buf+ 4))
        (se-rsa-out (read-words (+ +se+ #x428) 16)))
    (check "BPMP and CCPLEX executed live code and BPMP halted"
           (list (> *bpmp-insns* 0)
                 (> (isa.a64::a64-pc c0) +tzram+)
                 (flow-cop-halted-p))
           '(t t 1))
    (check "SE CTR, CMAC, key-unwrap, and RSA OP_DONE with ERR_STATUS=0"
           (list (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x00)))
                 (r32 (+ +iram-mbox+ #x04))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x08)))
                 (r32 (+ +iram-mbox+ #x0C))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x10)))
                 (r32 (+ +iram-mbox+ #x14))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x18)))
                 (r32 (+ +iram-mbox+ #x1C))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x20)))
                 (r32 (+ +iram-mbox+ #x24))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x2C)))
                 (r32 (+ +iram-mbox+ #x30)))
           '(1 0 1 0 1 0 1 0 1 0 1 0))
    (check "SE AES-128-CTR matches NIST SP 800-38A F.5.1 and AArch64 CTR"
           (list (equal se-ctr-ct (nist-ctr-ct))
                 (equal a64-ct (nist-ctr-ct))
                 (r32 (+ +iram-mbox+ #x28))
                 (r32 (+ +shared+ #x00)))
           (list t t (nth 3 (nist-ctr2)) 8))
    (check "SE CTR decrypt round-trip matches plaintext bit-for-bit"
           (list (equal se-ctr-rt (nist-pt))
                 (r32 (+ +shared+ #x04)))
           '(t 8))
    (check "SE AES-128-CMAC digest matches RFC 4493 Example 2"
           (list (equal se-cmac (cmac-want))
                 (equal (read-words +cmac-buf+ 4) (cmac-want))
                 (r32 (+ +shared+ #x08)))
           '(t t 4))
    (check "SE key-unwrap DST=KEYTABLE derived keyslot 6 matches FIPS-197 Appendix B"
           (list (equal se-unwrap-ct (unwrap-want))
                 (r32 (+ +shared+ #x0C)))
           '(t 4))
    (check "SE RSA-512 modexp output matches expected value"
           (equal se-rsa-out (rsa-out-want))
           t)
    (check "IRAM mailbox magic and PMC_SCRATCH0..4 handoff verified"
           (list (r32 (+ +shared+ #x10))
                 (r32 (+ +shared+ #x14))
                 (r32 (+ +shared+ #x18))
                 (r32 (+ +shared+ #x1C))
                 (r32 (+ +pmc+ #x05C))
                 (r32 (+ +pmc+ #x060)))
           (list (car (nist-ctr-ct)) (car (cmac-want)) (car (unwrap-want))
                 +mbox-magic+ +ack-token+ +done-mark+))
    (check "no unmapped SoC accesses"
           sys.nx.soc::*soc-unmapped*
           0))
  (format t "nx_bpmp_ccplex_se_ctr_cmac_keyunwrap_slice228: all passed~%"))

(run-test)
