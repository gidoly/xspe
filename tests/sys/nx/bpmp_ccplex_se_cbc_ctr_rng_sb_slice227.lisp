;;;; bpmp_ccplex_se_cbc_ctr_rng_sb_slice227.lisp - Slice 227: Dual-Processor BPMP
;;;;   (ARM7TDMI) + CCPLEX (AArch64) Hardware Integration over Tegra X1 SE (AES-128-CBC
;;;;   encrypt/decrypt round-trip + deterministic RNG) and SB (Secure Boot sticky-1 locks):
;;;;   - Stage 1 (BPMP ARM7TDMI live code in IRAM +iram-code+ = #x40010000):
;;;;     1) Loads NIST SP 800-38A F.2.1 AES-128 key and IV into SE keyslot 3 (words 0..3
;;;;        and original IV words 8..11).
;;;;     2) Executes live SE AES-128-CBC encrypt (2 blocks, LAST_BLOCK=1) into +ct-buf+,
;;;;        saving SE_INT_STATUS/SE_ERR_STATUS into IRAM mailbox.
;;;;     3) Executes live SE AES-128-CBC decrypt round-trip (2 blocks, LAST_BLOCK=1) from
;;;;        +ct-buf+ into +rt-buf+, saving SE_INT_STATUS/SE_ERR_STATUS into IRAM mailbox.
;;;;     4) Executes live SE RNG (ENC_ALG=2, 1 block, LAST_BLOCK=0) into +rng-buf+,
;;;;        saving SE_INT_STATUS/SE_ERR_STATUS into IRAM mailbox.
;;;;     5) Writes SB_CSR (#x6000C200) = #x12 (PIROM_DISABLE bit 4 + NS_RST_VEC_WR_DIS
;;;;        bit 1), reads back into mailbox and PMC_SCRATCH0, mirrors ct[0] to
;;;;        PMC_SCRATCH1 and rng[0] to PMC_SCRATCH2, writes mailbox magic #xB227C0DE.
;;;;     6) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH (#x6000C230/#x6000C234) to +tzram+ | 1,
;;;;        releases CCPLEX Core 0 via CAR RST_CPUG_CMPLX_CLR (#x60006454), and halts
;;;;        COP via FLOW_CTLR_HALT_COP_EVENTS (#x60007004).
;;;;   - Stage 2 (CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+ = #x7C010000):
;;;;     1) Enables FP/SIMD in EL3 (CPTR_EL3 = 0) and independently computes 2-block
;;;;        AES-128-CBC encrypt using live AArch64 AESE/AESMC/EOR with CBC chaining.
;;;;     2) Compares all 8 u32 words of AArch64 CBC ciphertext against SE +ct-buf+ and
;;;;        all 8 u32 words of SE decrypt round-trip +rt-buf+ against +pt-buf+.
;;;;     3) Attempts to clear SB_CSR (#x6000C200) to 0 and reads back to confirm sticky-1
;;;;        lock bits remain set (#x12).
;;;;     4) Copies PMC_SCRATCH0..2 and mailbox magic into +shared+, writes ack token
;;;;        #xC227ACCA to PMC_SCRATCH3 and completion marker #xD2270000 to PMC_SCRATCH4.
;;;;   - Stage 3 (Verification):
;;;;     1) Verify BPMP and CCPLEX executed live code and BPMP halted.
;;;;     2) Verify SE AES-128-CBC encrypt, decrypt, and RNG OP_DONE with ERR_STATUS=0.
;;;;     3) Verify SE CBC ciphertext matches NIST SP 800-38A F.2.1 and AArch64 CBC.
;;;;     4) Verify SE CBC decrypt round-trip matches plaintext bit-for-bit.
;;;;     5) Verify SE RNG output matches deterministic AES-128(0, 0) block.
;;;;     6) Verify SB_CSR sticky-1 locks preserved across BPMP and CCPLEX.
;;;;     7) Verify IRAM mailbox magic, PMC_SCRATCH0..4 handoff, and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-ccplex-se-cbc-ctr-rng-sb-slice227
  (:use :cl :core :lib :dev.soc.tegra
        :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-ccplex-se-cbc-ctr-rng-sb-slice227)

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

;; DRAM layout (all buffers 16-byte / 256-byte aligned)
(defconstant +shared+     #x80020000)
(defconstant +pt-in-ll+   #x80100000)
(defconstant +ct-out-ll+  #x80100020)
(defconstant +ct-in-ll+   #x80100040)
(defconstant +rt-out-ll+  #x80100060)
(defconstant +rng-out-ll+ #x80100080)
(defconstant +iv-buf+     #x80100100)
(defconstant +pt-buf+     #x80100200)
(defconstant +ct-buf+     #x80100300)
(defconstant +rt-buf+     #x80100400)
(defconstant +rng-buf+    #x80100500)
(defconstant +rk-buf+     #x80100600)
(defconstant +a64-ct-buf+ #x80100700)

(defconstant +keyslot+    3)
(defconstant +sb-lock+    #x00000012) ; PIROM_DISABLE (bit 4) | NS_RST_VEC_WR_DIS (bit 1)
(defconstant +mbox-magic+ #xB227C0DE)
(defconstant +ack-token+  #xC227ACCA)
(defconstant +done-mark+  #xD2270000)

;; NIST SP 800-38A F.2.1 AES-128-CBC 2-block test vector (little-endian u32 words)
(defun nist-key () '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defun nist-iv  () '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
(defun nist-pt  ()
  '(#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373
    #x578A2DAE #x9CAC031E #xAC6FB79E #x518EAF45))
(defun nist-ct  ()
  '(#xACAB4976 #x46B21981 #x9B8EE9CE #x7D19E912
    #x9BCB8650 #xEE197250 #x3A11DB95 #xB2787691))
;; Deterministic SE RNG block 0: AES-128(key=0, pt=0)
(defun rng0-want ()
  '(#xD44BE966 #x3B2C8AEF #x59FA4C88 #x2E2B34CA))

(defun s227-aes-sub-word (w)
  (declare (type u32 w))
  (logior (aref *aes-sbox* (logand w #xFF))
          (ash (aref *aes-sbox* (logand (ash w -8) #xFF)) 8)
          (ash (aref *aes-sbox* (logand (ash w -16) #xFF)) 16)
          (ash (aref *aes-sbox* (logand (ash w -24) #xFF)) 24)))

(defun s227-aes-rot-word (w)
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
          (setq tmp (logxor (s227-aes-sub-word (s227-aes-rot-word tmp))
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
  (let ((key (nist-key))
        (iv  (nist-iv)))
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
           (logior (ash +keyslot+ 4) 8)                   ; 11: slot 3 OIV word 0
           (nth 0 iv)                                     ; 12: IV word 0
           (logior (ash +keyslot+ 4) 9)                   ; 13: slot 3 OIV word 1
           (nth 1 iv)                                     ; 14: IV word 1
           (logior (ash +keyslot+ 4) 10)                  ; 15: slot 3 OIV word 2
           (nth 2 iv)                                     ; 16: IV word 2
           (logior (ash +keyslot+ 4) 11)                  ; 17: slot 3 OIV word 3
           (nth 3 iv)                                     ; 18: IV word 3
           (+ +se+ #x010)                                 ; 19: SE_INT_STATUS
           #x1001A                                        ; 20: W1C INT_STATUS mask
           (+ +se+ #x804)                                 ; 21: SE_ERR_STATUS
           #x4                                            ; 22: W1C ERR_STATUS mask
           (+ +se+ #x014)                                 ; 23: SE_CONFIG
           #x00001000                                     ; 24: AES-128 enc -> mem
           (+ +se+ #x304)                                 ; 25: SE_CRYPTO_CONFIG
           (logior (ash +keyslot+ 24) (ash 1 8) (ash 2 5) (ash 2 1)) ; 26: CBC enc
           (+ +se+ #x318)                                 ; 27: SE_CRYPTO_LAST_BLOCK
           1                                              ; 28: 2 blocks (LAST_BLOCK=1)
           (+ +se+ #x018)                                 ; 29: SE_IN_LL_ADDR
           +pt-in-ll+                                     ; 30: plaintext IN LL
           (+ +se+ #x024)                                 ; 31: SE_OUT_LL_ADDR
           +ct-out-ll+                                    ; 32: ciphertext OUT LL
           (+ +se+ #x008)                                 ; 33: SE_OPERATION
           #x00000100                                     ; 34: AES-128 dec -> mem
           (logior (ash +keyslot+ 24) (ash 3 5) (ash 3 1)) ; 35: CBC dec
           +ct-in-ll+                                     ; 36: ciphertext IN LL
           +rt-out-ll+                                    ; 37: round-trip OUT LL
           #x00002000                                     ; 38: RNG -> mem
           0                                              ; 39: 0 (1 block / unused)
           +rng-out-ll+                                   ; 40: RNG OUT LL
           +sb+                                           ; 41: SB_CSR (#x6000C200)
           +sb-lock+                                      ; 42: PIROM_DISABLE | NS_RST_VEC_WR_DIS
           (+ +pmc+ #x050)                                ; 43: PMC_SCRATCH0
           +ct-buf+                                       ; 44: SE ciphertext DRAM buffer
           (+ +pmc+ #x054)                                ; 45: PMC_SCRATCH1
           +rng-buf+                                      ; 46: SE RNG DRAM buffer
           (+ +pmc+ #x058)                                ; 47: PMC_SCRATCH2
           +mbox-magic+                                   ; 48: mailbox magic
           (+ +flow+ #x40)                                ; 49: FLOW_CTLR_RAM_REPAIR
           (+ +pmc+ #x30)                                 ; 50: PMC_PWRGATE_TOGGLE
           #x100                                          ; 51: CRAIL (0)
           #x10F                                          ; 52: C0NC (15)
           #x10E                                          ; 53: CE0 (14)
           (+ +sb+ #x30)                                  ; 54: SB_AA64_RESET_LOW
           (logior +tzram+ 1)                             ; 55: TZRAM | 1
           (+ +sb+ #x34)                                  ; 56: SB_AA64_RESET_HIGH
           (+ +car+ #x454)                                ; 57: RST_CPUG_CMPLX_CLR
           (logior 1 (ash 1 16) (ash 1 29))               ; 58: release Core 0
           (+ +flow+ #x04)                                ; 59: FLOW_CTLR_HALT_COP_EVENTS
           #x40000000)))                                  ; 60: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)                                       ; MOV R0, #0x40000000
  (emit #xE3800801)                                       ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                       ; ORR R0, R0, #0x00000800
  (emit (arm-ldr 4 0 (* 4 0)))                            ; R4 = +iram-mbox+
  ;; 1) Load NIST AES-128 key and original IV into SE keyslot 3
  (emit-bpmp-store-lit 1 3)  (emit-bpmp-store-lit 2 4)
  (emit-bpmp-store-lit 1 5)  (emit-bpmp-store-lit 2 6)
  (emit-bpmp-store-lit 1 7)  (emit-bpmp-store-lit 2 8)
  (emit-bpmp-store-lit 1 9)  (emit-bpmp-store-lit 2 10)
  (emit-bpmp-store-lit 1 11) (emit-bpmp-store-lit 2 12)
  (emit-bpmp-store-lit 1 13) (emit-bpmp-store-lit 2 14)
  (emit-bpmp-store-lit 1 15) (emit-bpmp-store-lit 2 16)
  (emit-bpmp-store-lit 1 17) (emit-bpmp-store-lit 2 18)
  ;; 2) Run SE AES-128-CBC encrypt (2 blocks)
  (emit-bpmp-store-lit 19 20)                             ; W1C INT_STATUS
  (emit-bpmp-store-lit 21 22)                             ; W1C ERR_STATUS
  (emit-bpmp-store-lit 23 24)                             ; SE_CONFIG = AES-128 enc -> mem
  (emit-bpmp-store-lit 25 26)                             ; SE_CRYPTO_CONFIG = slot 3 CBC enc
  (emit-bpmp-store-lit 27 28)                             ; LAST_BLOCK = 1 (2 blocks)
  (emit-bpmp-store-lit 29 30)                             ; IN_LL = +pt-in-ll+
  (emit-bpmp-store-lit 31 32)                             ; OUT_LL = +ct-out-ll+
  (emit-bpmp-store-lit 33 28)                             ; SE_OPERATION = START (1)
  (emit-bpmp-copy-reg 19 4 #x00)                          ; mbox[0x00] = enc INT_STATUS
  (emit-bpmp-copy-reg 21 4 #x04)                          ; mbox[0x04] = enc ERR_STATUS
  ;; 3) Run SE AES-128-CBC decrypt round-trip (2 blocks)
  (emit-bpmp-store-lit 19 20)                             ; W1C INT_STATUS
  (emit-bpmp-store-lit 21 22)                             ; W1C ERR_STATUS
  (emit-bpmp-store-lit 23 34)                             ; SE_CONFIG = AES-128 dec -> mem
  (emit-bpmp-store-lit 25 35)                             ; SE_CRYPTO_CONFIG = slot 3 CBC dec
  (emit-bpmp-store-lit 27 28)                             ; LAST_BLOCK = 1 (2 blocks)
  (emit-bpmp-store-lit 29 36)                             ; IN_LL = +ct-in-ll+
  (emit-bpmp-store-lit 31 37)                             ; OUT_LL = +rt-out-ll+
  (emit-bpmp-store-lit 33 28)                             ; SE_OPERATION = START (1)
  (emit-bpmp-copy-reg 19 4 #x08)                          ; mbox[0x08] = dec INT_STATUS
  (emit-bpmp-copy-reg 21 4 #x0C)                          ; mbox[0x0C] = dec ERR_STATUS
  ;; 4) Run SE RNG (1 block)
  (emit-bpmp-store-lit 19 20)                             ; W1C INT_STATUS
  (emit-bpmp-store-lit 21 22)                             ; W1C ERR_STATUS
  (emit-bpmp-store-lit 23 38)                             ; SE_CONFIG = RNG -> mem
  (emit-bpmp-store-lit 25 39)                             ; SE_CRYPTO_CONFIG = 0
  (emit-bpmp-store-lit 27 39)                             ; LAST_BLOCK = 0 (1 block)
  (emit-bpmp-store-lit 29 39)                             ; IN_LL = 0
  (emit-bpmp-store-lit 31 40)                             ; OUT_LL = +rng-out-ll+
  (emit-bpmp-store-lit 33 28)                             ; SE_OPERATION = START (1)
  (emit-bpmp-copy-reg 19 4 #x10)                          ; mbox[0x10] = rng INT_STATUS
  (emit-bpmp-copy-reg 21 4 #x14)                          ; mbox[0x14] = rng ERR_STATUS
  ;; 5) Lock SB_CSR and mirror handoff values to mailbox + PMC_SCRATCH0..2
  (emit-bpmp-store-lit 41 42)                             ; SB_CSR = #x12
  (emit-bpmp-copy-reg 41 4 #x18)                          ; mbox[0x18] = SB_CSR
  (emit (arm-ldr 1 0 (* 4 43)))                           ; R1 = PMC_SCRATCH0
  (emit (arm-ldr 2 4 #x18))
  (emit (arm-str 2 1 0))                                  ; SCRATCH0 = SB_CSR
  (emit (arm-ldr 1 0 (* 4 44)))                           ; R1 = +ct-buf+
  (emit (arm-ldr 2 1 0))                                  ; R2 = ct[0]
  (emit (arm-ldr 3 0 (* 4 45)))                           ; R3 = PMC_SCRATCH1
  (emit (arm-str 2 3 0))                                  ; SCRATCH1 = ct[0]
  (emit (arm-ldr 1 0 (* 4 46)))                           ; R1 = +rng-buf+
  (emit (arm-ldr 2 1 0))                                  ; R2 = rng[0]
  (emit (arm-ldr 3 0 (* 4 47)))                           ; R3 = PMC_SCRATCH2
  (emit (arm-str 2 3 0))                                  ; SCRATCH2 = rng[0]
  (emit (arm-ldr 2 0 (* 4 48)))                           ; R2 = +mbox-magic+
  (emit (arm-str 2 4 #x1C))                               ; mbox[0x1C] = magic
  ;; 6) Bring up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, and CAR
  (emit-bpmp-store-lit 49 28)                             ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 50 51)                             ; power on CRAIL
  (emit-bpmp-store-lit 50 52)                             ; power on C0NC
  (emit-bpmp-store-lit 50 53)                             ; power on CE0
  (emit-bpmp-store-lit 54 55)                             ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 56 39)                             ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 57 58)                             ; CAR RST_CPUG_CMPLX_CLR = release Core 0
  ;; Halt BPMP via FLOW_CTLR_HALT_COP_EVENTS
  (emit-bpmp-store-lit 59 60)                             ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

;; Stage 2: CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+
(defun emit-core0-el3 ()
  (emit-at +tzram+)
  (emit-imm32 19 +pmc+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +pt-buf+)
  (emit-imm32 22 +rk-buf+)
  (emit-imm32 23 +a64-ct-buf+)
  (emit-imm32 24 +ct-buf+)
  (emit-imm32 25 +rt-buf+)
  (emit-imm32 26 +iv-buf+)
  (emit-imm32 27 +sb+)
  (emit-imm32 28 +iram-mbox+)
  ;; Enable FP/SIMD in EL3 (CPTR_EL3 = 0)
  (emit-imm32 9 0)
  (emit (a64-msr-cptr-el3 9))
  ;; Load IV into v0 and expanded round keys 0..10 into v1..v11
  (emit (a64-ldr-q 0 26 0))
  (loop for r from 0 to 10 do
    (emit (a64-ldr-q (+ 1 r) 22 (* r 16))))
  ;; Block 0: v12 = AES128_ENC(pt[0] ^ IV)
  (emit (a64-ldr-q 12 21 0))
  (emit (a64-eor-v16b 12 12 0))
  (loop for r from 0 to 8 do
    (emit (a64-aese 12 (+ 1 r)))
    (emit (a64-aesmc 12 12)))
  (emit (a64-aese 12 10))
  (emit (a64-eor-v16b 12 12 11))
  (emit (a64-str-q 12 23 0))
  ;; Block 1: v13 = AES128_ENC(pt[1] ^ C0)
  (emit (a64-ldr-q 13 21 16))
  (emit (a64-eor-v16b 13 13 12))
  (loop for r from 0 to 8 do
    (emit (a64-aese 13 (+ 1 r)))
    (emit (a64-aesmc 13 13)))
  (emit (a64-aese 13 10))
  (emit (a64-eor-v16b 13 13 11))
  (emit (a64-str-q 13 23 16))
  ;; Compare 8 u32 words of +a64-ct-buf+ (x23) vs SE +ct-buf+ (x24)
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12 16 20 24 28) do
    (emit (a64-ldrw 10 23 off))
    (emit (a64-ldrw 11 24 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x00))                            ; shared[0x00] = CBC encrypt match count (want 8)
  ;; Compare 8 u32 words of SE decrypt round-trip +rt-buf+ (x25) vs +pt-buf+ (x21)
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12 16 20 24 28) do
    (emit (a64-ldrw 10 25 off))
    (emit (a64-ldrw 11 21 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x04))                            ; shared[0x04] = CBC decrypt match count (want 8)
  ;; Attempt to clear SB_CSR (#x6000C200) and confirm sticky-1 locks persist
  (emit-mmio-w32 27 0 0)
  (emit (a64-ldrw 2 27 0))
  (emit (a64-strw 2 20 #x08))                             ; shared[0x08] = SB_CSR after clear attempt
  ;; Copy PMC_SCRATCH0..2 and mailbox magic
  (emit (a64-ldrw 2 19 #x050)) (emit (a64-strw 2 20 #x0C)) ; shared[0x0C] = SCRATCH0
  (emit (a64-ldrw 2 19 #x054)) (emit (a64-strw 2 20 #x10)) ; shared[0x10] = SCRATCH1
  (emit (a64-ldrw 2 19 #x058)) (emit (a64-strw 2 20 #x14)) ; shared[0x14] = SCRATCH2
  (emit (a64-ldrw 2 28 #x01C)) (emit (a64-strw 2 20 #x18)) ; shared[0x18] = mbox[0x1C] (magic)
  ;; Write ack token and completion marker
  (emit-mmio-w32 19 #x05C +ack-token+)                    ; SCRATCH3 = ack token
  (emit-mmio-w32 19 #x060 +done-mark+)                    ; SCRATCH4 = completion marker
  ;; Spin cleanly until test completes
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  ;; Stage NIST SP 800-38A F.2.1 IV, plaintext, expanded round keys, and SE DMA lists
  (write-words +iv-buf+ (nist-iv))
  (write-words +pt-buf+ (nist-pt))
  (write-words +rk-buf+ (expand-aes128-keys (nist-key)))
  (write-words +ct-buf+ '(0 0 0 0 0 0 0 0))
  (write-words +rt-buf+ '(0 0 0 0 0 0 0 0))
  (write-words +rng-buf+ '(0 0 0 0))
  (write-words +a64-ct-buf+ '(0 0 0 0 0 0 0 0))
  (se-ll +pt-in-ll+ +pt-buf+ 32)
  (se-ll +ct-out-ll+ +ct-buf+ 32)
  (se-ll +ct-in-ll+ +ct-buf+ 32)
  (se-ll +rt-out-ll+ +rt-buf+ 32)
  (se-ll +rng-out-ll+ +rng-buf+ 16)
  ;; Emit live BPMP ARM7TDMI and CCPLEX AArch64 programs
  (emit-bpmp-program)
  (emit-core0-el3)
  ;; Reset CPUs and run coupled lockstep execution
  (nx-cpu-direct-reset)
  (bpmp-run-frame 2400)
  (let ((c0 (aref *ccplex* 0))
        (se-ct (read-words +ct-buf+ 8))
        (a64-ct (read-words +a64-ct-buf+ 8))
        (se-rt (read-words +rt-buf+ 8))
        (se-rng (read-words +rng-buf+ 4)))
    (check "BPMP and CCPLEX executed live code and BPMP halted"
           (list (> *bpmp-insns* 0)
                 (> (isa.a64::a64-pc c0) +tzram+)
                 (flow-cop-halted-p))
           '(t t 1))
    (check "SE AES-128-CBC encrypt, decrypt, and RNG OP_DONE with ERR_STATUS=0"
           (list (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x00)))
                 (r32 (+ +iram-mbox+ #x04))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x08)))
                 (r32 (+ +iram-mbox+ #x0C))
                 (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x10)))
                 (r32 (+ +iram-mbox+ #x14)))
           '(1 0 1 0 1 0))
    (check "SE CBC ciphertext matches NIST SP 800-38A F.2.1 and AArch64 CBC"
           (list (equal se-ct (nist-ct))
                 (equal a64-ct (nist-ct))
                 (r32 (+ +shared+ #x00)))
           '(t t 8))
    (check "SE CBC decrypt round-trip matches plaintext bit-for-bit"
           (list (equal se-rt (nist-pt))
                 (r32 (+ +shared+ #x04)))
           '(t 8))
    (check "SE RNG output matches deterministic AES-128(0, 0) block"
           (equal se-rng (rng0-want))
           t)
    (check "SB_CSR sticky-1 locks preserved across BPMP and CCPLEX"
           (list (r32 (+ +iram-mbox+ #x18))
                 (r32 (+ +shared+ #x08))
                 (r32 (+ +shared+ #x0C))
                 (r32 +sb+))
           (list +sb-lock+ +sb-lock+ +sb-lock+ +sb-lock+))
    (check "IRAM mailbox magic and PMC_SCRATCH0..4 handoff verified"
           (list (r32 (+ +shared+ #x10))
                 (r32 (+ +shared+ #x14))
                 (r32 (+ +shared+ #x18))
                 (r32 (+ +pmc+ #x05C))
                 (r32 (+ +pmc+ #x060)))
           (list (car (nist-ct)) (car (rng0-want))
                 +mbox-magic+ +ack-token+ +done-mark+))
    (check "no unmapped SoC accesses"
           sys.nx.soc::*soc-unmapped*
           0))
  (format t "nx_bpmp_ccplex_se_cbc_ctr_rng_sb_slice227: all passed~%"))

(run-test)
