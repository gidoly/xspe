;;;; bpmp_ccplex_se_pmc_tmr_slice216.lisp - Slice 216: Dual-Processor BPMP (ARM7TDMI) +
;;;;   CCPLEX (AArch64) Hardware Integration over Tegra X1 SoC peripherals:
;;;;   - Stage 1 (BPMP ARM7TDMI live code in IRAM +iram-code+ = #x40010000):
;;;;     1) Reads TMRUS_CNTR_1US (#x60005010) start timestamp t0.
;;;;     2) Writes boot handoff parameters into PMC_SCRATCH0..2 (#x7000E450..#x7000E458).
;;;;     3) Configures Tegra X1 SE (Security Engine, #x70012000) keyslot 5 with FIPS-197
;;;;        Appendix B AES-128 key, locks SE_CRYPTO_KEYTABLE_ACCESS[5] (#x298) to #x7C,
;;;;        runs live SE AES-128-ECB hardware encrypt into DRAM (+ct-buf+), and reads
;;;;        INT_STATUS / ERR_STATUS / ciphertext.
;;;;     4) Reads TMRUS_CNTR_1US post-SE timestamp t1 and writes the complete handoff
;;;;        mailbox in IRAM (+iram-mbox+ = #x4001F000).
;;;;     5) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH (#x6000C230/#x6000C234) to +tzram+ | 1,
;;;;        releases CCPLEX Core 0 via CAR RST_CPUG_CMPLX_CLR (#x60006454), and halts
;;;;        COP via FLOW_CTLR_HALT_COP_EVENTS (#x60007004).
;;;;   - Stage 2 (CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+ = #x7C010000):
;;;;     1) Reads PMC_SCRATCH0..2 and IRAM mailbox written by BPMP.
;;;;     2) Enables FP/SIMD at EL3 (CPTR_EL3 = 0) and independently encrypts the same
;;;;        FIPS-197 Appendix B plaintext using live AArch64 crypto instructions
;;;;        (AESE / AESMC / EOR) with the 11 expanded AES-128 round keys.
;;;;     3) Compares the 4-word AArch64 crypto output against the 4-word SE hardware
;;;;        ciphertext written by BPMP, storing the per-word match count in +shared+.
;;;;     4) Reads TMRUS_CNTR_1US timestamp t2, writes acknowledgment token #xC216ACCA
;;;;        to PMC_SCRATCH3, completion marker #xD2160000 to PMC_SCRATCH4, and t2 to
;;;;        PMC_SCRATCH5.
;;;;     5) Arms TMR3 one-shot (#x60005050) and enables LIC1 IRQ 41 (#x60004124) so
;;;;        the hardware timer interrupt routes through LIC1 -> GICD_ISPENDR2.
;;;;   - Stage 3 (Verification):
;;;;     1) Verify BPMP executed live ARM7TDMI instructions and CCPLEX executed live
;;;;        AArch64 instructions.
;;;;     2) Verify SE AES-128-ECB hardware output matches AArch64 AESE/AESMC/EOR output
;;;;        and FIPS-197 Appendix B expected ciphertext bit-for-bit.
;;;;     3) Verify PMC_SCRATCH0..5 handoff, IRAM mailbox, SE keyslot 5 sticky lock,
;;;;        monotonic TMRUS timestamps (t0 <= t1 <= t2), TMR3/LIC1/GICD IRQ routing,
;;;;        and sys.nx.soc::*soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-ccplex-se-pmc-tmr-slice216
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-ccplex-se-pmc-tmr-slice216)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +iram-mbox+     #x4001F000)
(defconstant +gicd-ispendr2+ #x50041208)
(defconstant +lic1+          #x60004100)
(defconstant +tmr+           #x60005000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +se+            #x70012000)
(defconstant +tzram+         #x7C010000)

;; DRAM layout
(defconstant +shared+        #x80020000)
(defconstant +in-ll+         #x80100000)
(defconstant +out-ll+        #x80100040)
(defconstant +pt-buf+        #x80100200)
(defconstant +ct-buf+        #x80100300)
(defconstant +rk-buf+        #x80100400)
(defconstant +a64-ct-buf+    #x80100500)

(defconstant +keyslot+       5)
(defconstant +se-kta5+       #x298) ; SE_CRYPTO_KEYTABLE_ACCESS[5] = #x284 + 5*4
(defconstant +boot-magic+    #xB2160001)
(defconstant +mbox-magic+    #xB216C0DE)
(defconstant +ack-token+     #xC216ACCA)
(defconstant +done-mark+     #xD2160000)

;; FIPS-197 Appendix B AES-128 test vector (little-endian u32 words)
(defun fips-key () '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defun fips-pt  () '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0))
(defun fips-ct  () '(#x1D842539 #xFB09DC02 #x978511DC #x320B6A19))

(defun s216-aes-sub-word (w)
  (declare (type u32 w))
  (logior (aref *aes-sbox* (logand w #xFF))
          (ash (aref *aes-sbox* (logand (ash w -8) #xFF)) 8)
          (ash (aref *aes-sbox* (logand (ash w -16) #xFF)) 16)
          (ash (aref *aes-sbox* (logand (ash w -24) #xFF)) 24)))

(defun s216-aes-rot-word (w)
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
          (setq tmp (logxor (s216-aes-sub-word (s216-aes-rot-word tmp))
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
  (let ((key (fips-key)))
    (put-bpmp-lits (list (+ +tmr+ #x010)                   ; 0: TMRUS_CNTR_1US
                         (+ +pmc+ #x050)                   ; 1: PMC_SCRATCH0
                         +boot-magic+                      ; 2: boot magic
                         (+ +pmc+ #x054)                   ; 3: PMC_SCRATCH1
                         +iram-mbox+                       ; 4: IRAM mailbox base
                         (+ +pmc+ #x058)                   ; 5: PMC_SCRATCH2
                         (+ +se+ #x31C)                    ; 6: SE_CRYPTO_KEYTABLE_ADDR
                         (+ +se+ #x320)                    ; 7: SE_CRYPTO_KEYTABLE_DATA
                         (logior (ash +keyslot+ 4) 0)      ; 8: slot 5 word 0
                         (nth 0 key)                       ; 9: key word 0
                         (logior (ash +keyslot+ 4) 1)      ; 10: slot 5 word 1
                         (nth 1 key)                       ; 11: key word 1
                         (logior (ash +keyslot+ 4) 2)      ; 12: slot 5 word 2
                         (nth 2 key)                       ; 13: key word 2
                         (logior (ash +keyslot+ 4) 3)      ; 14: slot 5 word 3
                         (nth 3 key)                       ; 15: key word 3
                         (+ +se+ +se-kta5+)                ; 16: KEYTABLE_ACCESS[5]
                         #x7C                              ; 17: lock R/W
                         #x7F                              ; 18: sticky verify attempt
                         (+ +se+ #x010)                    ; 19: SE_INT_STATUS
                         #x1001A                           ; 20: W1C INT_STATUS mask
                         (+ +se+ #x804)                    ; 21: SE_ERR_STATUS
                         #x4                               ; 22: W1C ERR_STATUS mask
                         (+ +se+ #x014)                    ; 23: SE_CONFIG
                         #x00001000                        ; 24: AES-128 encrypt -> mem
                         (+ +se+ #x304)                    ; 25: SE_CRYPTO_CONFIG
                         (logior (ash +keyslot+ 24) (ash 1 8)) ; 26: slot 5, enc=1, ECB
                         (+ +se+ #x318)                    ; 27: SE_CRYPTO_LAST_BLOCK
                         0                                 ; 28: 1 block (16 bytes)
                         (+ +se+ #x018)                    ; 29: SE_IN_LL_ADDR
                         +in-ll+                           ; 30: input LL
                         (+ +se+ #x024)                    ; 31: SE_OUT_LL_ADDR
                         +out-ll+                          ; 32: output LL
                         (+ +se+ #x008)                    ; 33: SE_OPERATION
                         1                                 ; 34: START
                         +ct-buf+                          ; 35: SE ciphertext DRAM buffer
                         +mbox-magic+                      ; 36: mailbox magic
                         (+ +flow+ #x40)                   ; 37: FLOW_CTLR_RAM_REPAIR
                         (+ +pmc+ #x30)                    ; 38: PMC_PWRGATE_TOGGLE
                         #x100                             ; 39: CRAIL (0)
                         #x10F                             ; 40: C0NC (15)
                         #x10E                             ; 41: CE0 (14)
                         (+ +sb+ #x30)                     ; 42: SB_AA64_RESET_LOW
                         (logior +tzram+ 1)                ; 43: TZRAM | 1
                         (+ +sb+ #x34)                     ; 44: SB_AA64_RESET_HIGH
                         (+ +car+ #x454)                   ; 45: RST_CPUG_CMPLX_CLR
                         (logior 1 (ash 1 16) (ash 1 29))  ; 46: release Core 0
                         (+ +flow+ #x04)                   ; 47: FLOW_CTLR_HALT_COP_EVENTS
                         #x40000000)))                     ; 48: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)                                        ; MOV R0, #0x40000000
  (emit #xE3800801)                                        ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                        ; ORR R0, R0, #0x00000800
  (emit (arm-ldr 4 0 (* 4 4)))                             ; R4 = +iram-mbox+
  ;; Read t0 = TMRUS_CNTR_1US, store to mailbox+0 and PMC_SCRATCH2
  (emit (arm-ldr 1 0 (* 4 0)))                             ; R1 = TMRUS_CNTR_1US
  (emit (arm-ldr 2 1 0))                                   ; R2 = t0
  (emit (arm-str 2 4 #x00))                                ; mbox[0] = t0
  (emit (arm-ldr 3 0 (* 4 5)))                             ; R3 = PMC_SCRATCH2
  (emit (arm-str 2 3 0))                                   ; SCRATCH2 = t0
  ;; Write PMC_SCRATCH0 = boot magic, PMC_SCRATCH1 = +iram-mbox+
  (emit-bpmp-store-lit 1 2)
  (emit-bpmp-store-lit 3 4)
  ;; Load FIPS-197 AES-128 key into SE keyslot 5
  (emit-bpmp-store-lit 6 8)  (emit-bpmp-store-lit 7 9)
  (emit-bpmp-store-lit 6 10) (emit-bpmp-store-lit 7 11)
  (emit-bpmp-store-lit 6 12) (emit-bpmp-store-lit 7 13)
  (emit-bpmp-store-lit 6 14) (emit-bpmp-store-lit 7 15)
  ;; Lock SE_CRYPTO_KEYTABLE_ACCESS[5] to #x7C and verify sticky write #x7F
  (emit-bpmp-store-lit 16 17)
  (emit-bpmp-store-lit 16 18)
  (emit-bpmp-copy-reg 16 4 #x20)                           ; mbox[0x20] = KEYTABLE_ACCESS[5]
  ;; Execute SE AES-128-ECB hardware encrypt
  (emit-bpmp-store-lit 19 20)                              ; W1C INT_STATUS
  (emit-bpmp-store-lit 21 22)                              ; W1C ERR_STATUS
  (emit-bpmp-store-lit 23 24)                              ; SE_CONFIG = AES-128 enc -> mem
  (emit-bpmp-store-lit 25 26)                              ; SE_CRYPTO_CONFIG = slot 5 ECB enc
  (emit-bpmp-store-lit 27 28)                              ; LAST_BLOCK = 0 (1 block)
  (emit-bpmp-store-lit 29 30)                              ; IN_LL
  (emit-bpmp-store-lit 31 32)                              ; OUT_LL
  (emit-bpmp-store-lit 33 34)                              ; START
  ;; Save SE INT_STATUS, ERR_STATUS, t1, ciphertext, and mailbox magic
  (emit-bpmp-copy-reg 19 4 #x04)                           ; mbox[0x04] = INT_STATUS
  (emit-bpmp-copy-reg 21 4 #x08)                           ; mbox[0x08] = ERR_STATUS
  (emit-bpmp-copy-reg 0 4 #x0C)                            ; mbox[0x0C] = t1
  (emit (arm-ldr 1 0 (* 4 35)))                            ; R1 = +ct-buf+
  (emit (arm-ldr 2 1 #x00)) (emit (arm-str 2 4 #x10))
  (emit (arm-ldr 2 1 #x04)) (emit (arm-str 2 4 #x14))
  (emit (arm-ldr 2 1 #x08)) (emit (arm-str 2 4 #x18))
  (emit (arm-ldr 2 1 #x0C)) (emit (arm-str 2 4 #x1C))
  (emit (arm-ldr 2 0 (* 4 36)))                            ; R2 = +mbox-magic+
  (emit (arm-str 2 4 #x24))                                ; mbox[0x24] = magic
  ;; Bring up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, and CAR
  (emit-bpmp-store-lit 37 34)                              ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 38 39)                              ; power on CRAIL
  (emit-bpmp-store-lit 38 40)                              ; power on C0NC
  (emit-bpmp-store-lit 38 41)                              ; power on CE0
  (emit-bpmp-store-lit 42 43)                              ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 44 28)                              ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 45 46)                              ; CAR RST_CPUG_CMPLX_CLR = release Core 0
  ;; Halt BPMP via FLOW_CTLR_HALT_COP_EVENTS
  (emit-bpmp-store-lit 47 48)                              ; HALT_COP_EVENTS = #x40000000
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
  (emit-imm32 25 +tmr+)
  (emit-imm32 26 +lic1+)
  ;; Enable FP/SIMD in EL3 (CPTR_EL3 = 0)
  (emit-imm32 9 0)
  (emit (a64-msr-cptr-el3 9))
  ;; Read PMC_SCRATCH0..2 into +shared+
  (emit (a64-ldrw 2 19 #x050)) (emit (a64-strw 2 20 #x00))  ; shared[0] = SCRATCH0
  (emit (a64-ldrw 2 19 #x054)) (emit (a64-strw 2 20 #x04))  ; shared[1] = SCRATCH1 (mbox base)
  (emit (a64-ldrw 2 19 #x058)) (emit (a64-strw 2 20 #x08))  ; shared[2] = SCRATCH2 (t0)
  ;; Load plaintext into v0 and round keys 0..10 into v1..v11
  (emit (a64-ldr-q 0 21 0))
  (loop for r from 0 to 10 do
    (emit (a64-ldr-q (+ 1 r) 22 (* r 16))))
  ;; Perform live AArch64 AES-128 encrypt: 9 rounds of AESE+AESMC, final round AESE+EOR
  (loop for r from 0 to 8 do
    (emit (a64-aese 0 (+ 1 r)))
    (emit (a64-aesmc 0 0)))
  (emit (a64-aese 0 10))
  (emit (a64-eor-v16b 0 0 11))
  (emit (a64-str-q 0 23 0))
  ;; Compare 4 u32 words of +a64-ct-buf+ (x23) vs SE +ct-buf+ (x24), accumulate match count in w12
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12) do
    (emit (a64-ldrw 10 23 off))
    (emit (a64-ldrw 11 24 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x0C))                             ; shared[3] = match count (want 4)
  ;; Copy IRAM mailbox magic via PMC_SCRATCH1 pointer (x2 = mbox base)
  (emit (a64-ldrw 2 19 #x054))
  (emit (a64-ldrw 3 2 #x24))
  (emit (a64-strw 3 20 #x10))                              ; shared[4] = mbox[0x24] (magic)
  ;; Read t2 = TMRUS_CNTR_1US and write PMC_SCRATCH3/4/5
  (emit (a64-ldrw 4 25 #x010))
  (emit-mmio-w32 19 #x05C +ack-token+)                     ; SCRATCH3 = ack token
  (emit-mmio-w32 19 #x060 +done-mark+)                     ; SCRATCH4 = completion marker
  (emit (a64-strw 4 19 #x064))                             ; SCRATCH5 = t2
  ;; Enable LIC1 IRQ 41 (bit 9) for TMR3 and arm TMR3 one-shot (EN=1, PTV=4 us)
  (emit-mmio-w32 26 #x24 (ash 1 9))
  (emit-mmio-w32 25 #x050 (logior (ash 1 31) 4))
  ;; Spin cleanly until test completes
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  ;; Stage FIPS-197 Appendix B plaintext, expanded round keys, and SE DMA descriptors
  (write-words +pt-buf+ (fips-pt))
  (write-words +rk-buf+ (expand-aes128-keys (fips-key)))
  (write-words +ct-buf+ '(0 0 0 0))
  (write-words +a64-ct-buf+ '(0 0 0 0))
  (se-ll +in-ll+ +pt-buf+ 16)
  (se-ll +out-ll+ +ct-buf+ 16)
  ;; Emit live BPMP ARM7TDMI and CCPLEX AArch64 programs
  (emit-bpmp-program)
  (emit-core0-el3)
  ;; Reset CPUs and run coupled lockstep execution
  (nx-cpu-direct-reset)
  (bpmp-run-frame 800)
  ;; Advance SoC time so TMR3 one-shot fires through LIC1 -> GICD_ISPENDR2
  (soc-advance 10)
  (let* ((t0 (r32 (+ +pmc+ #x058)))
         (t1 (r32 (+ +iram-mbox+ #x0C)))
         (t2 (r32 (+ +pmc+ #x064)))
         (se-ct (read-words +ct-buf+ 4))
         (a64-ct (read-words +a64-ct-buf+ 4))
         (mbox-ct (read-words (+ +iram-mbox+ #x10) 4))
         (se-int (r32 (+ +iram-mbox+ #x04)))
         (se-err (r32 (+ +iram-mbox+ #x08)))
         (kta5 (r32 (+ +iram-mbox+ #x20)))
         (mbox-magic (r32 (+ +iram-mbox+ #x24)))
         (match-cnt (r32 (+ +shared+ #x0C)))
         (c0 (aref *ccplex* 0)))
    (check "BPMP and CCPLEX executed live code and BPMP halted"
           (list (> *bpmp-insns* 0)
                 (> (isa.a64::a64-pc c0) +tzram+)
                 (flow-cop-halted-p))
           '(t t 1))
    (check "BPMP SE AES-128-ECB keyslot 5 sticky lock #x7C and OP_DONE"
           (list kta5 (ldb (byte 1 4) se-int) se-err)
           '(#x7C 1 0))
    (check "SE hardware ciphertext matches AArch64 AESE/AESMC/EOR and FIPS-197 Appendix B"
           (list (equal se-ct (fips-ct))
                 (equal a64-ct (fips-ct))
                 (equal mbox-ct (fips-ct))
                 match-cnt)
           '(t t t 4))
    (check "PMC_SCRATCH0..4 and IRAM mailbox handoff verified"
           (list (r32 (+ +pmc+ #x050))
                 (r32 (+ +pmc+ #x054))
                 (r32 (+ +shared+ #x10))
                 mbox-magic
                 (r32 (+ +pmc+ #x05C))
                 (r32 (+ +pmc+ #x060)))
           (list +boot-magic+ +iram-mbox+ +mbox-magic+ +mbox-magic+ +ack-token+ +done-mark+))
    (check "TMRUS monotonic advance (t0 <= t1 <= t2) and TMR3 -> LIC1 -> GICD_ISPENDR2 IRQ"
           (list (<= t0 t1)
                 (<= t1 t2)
                 (> t2 t0)
                 (logbitp 30 (r32 (+ +tmr+ #x054)))
                 (logbitp 9 (r32 (+ +lic1+ #x10)))
                 (logbitp 9 (r32 +gicd-ispendr2+)))
           '(t t t t t t))
    (check "no unmapped SoC accesses"
           sys.nx.soc::*soc-unmapped*
           0))
  (format t "nx_bpmp_ccplex_se_pmc_tmr_slice216: all passed~%"))

(run-test)
