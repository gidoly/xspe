;;;; ccplex_se_rsa_kfuse_lock.lisp - T210 CCPLEX A57 EL3 -> NS EL1h verification of:
;;;;   1. SE (0x70012000) RSA-2048 modular exponentiation (e = 0x10001) via both
;;;;      SE_RSA_OUTPUT (DST=4) and OUT_LL DMA (DST=0) against an independent oracle.
;;;;   2. SE RSA sticky lock registers (SE_RSA_KEYTABLE_ACCESS0 read-disable,
;;;;      SE_RSA_SECURITY_PERKEY Secure-only) and NS EL1h isolation failure.
;;;;   3. FUSE (0x7000F800) FUSE_CTRL READ, SBK mirror to FUSE_PRIVATE_KEY0..3 +
;;;;      SE keyslot 14, sticky FUSE_PRIVATEKEYDISABLE and FUSE_DISABLEREGPROGRAM.
;;;;   4. KFUSE (0x7000FC00) STATE (DONE|CRCPASS), ERRCOUNT, and auto-incrementing
;;;;      KFUSE_KEYADDR/KFUSE_KEYS reads from real EL3 AArch64 code.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +se+    #x70012000)
(defconstant +fuse+  #x7000F800)
(defconstant +kfuse+ #x7000FC00)
(defconstant +tzram+ #x7C010000)

;; DRAM layout (identity-mapped PA)
(defconstant +el1-pa+       #x80011000) ; NS EL1h code in DRAM (TZRAM is Secure-only!)
(defconstant +rsa-mod-pa+   #x80010000) ; 64 words LE (input table for EL3 loop)
(defconstant +rsa-in-pa+    #x80010200) ; 256 bytes BE (IN_LL buffer)
(defconstant +rsa-out-pa+   #x80010400) ; 256 bytes BE (OUT_LL buffer)
(defconstant +rsa-in-ll+    #x80010600) ; 12-byte SE linked-list descriptor
(defconstant +rsa-out-ll+   #x80010640) ; 12-byte SE linked-list descriptor
(defconstant +rsa-reg-out+  #x80010800) ; 64 words LE copied from SE_RSA_OUTPUT
(defconstant +kfuse-out-pa+ #x80010A00) ; 8 words read from KFUSE_KEYS
(defconstant +res-pa+       #x80010B00) ; scalar results recorded by EL3 / NS EL1h

;; Scalar result offsets within +res-pa+
(defconstant +r-rsa-int0+     #x00)
(defconstant +r-rsa-int1+     #x04)
(defconstant +r-acc-locked+   #x08)
(defconstant +r-data-locked+  #x0C)
(defconstant +r-perkey-lock+  #x10)
(defconstant +r-kfuse-state+  #x14)
(defconstant +r-kfuse-err+    #x18)
(defconstant +r-kfuse-addr+   #x1C)
(defconstant +r-fuse-rdata+   #x20)
(defconstant +r-sbk0+         #x24)
(defconstant +r-sbk1+         #x28)
(defconstant +r-sbk2+         #x2C)
(defconstant +r-sbk3+         #x30)
(defconstant +r-sbk0-lock+    #x34)
(defconstant +r-sbk1-lock+    #x38)
(defconstant +r-sbk2-lock+    #x3C)
(defconstant +r-sbk3-lock+    #x40)
(defconstant +r-fuse-wacc+    #x44)
(defconstant +r-fuse-after+   #x48)
(defconstant +r-ns-acc+       #x4C)
(defconstant +r-ns-int+       #x50)
(defconstant +r-ns-err+       #x54)
(defconstant +r-ns-done+      #x58)

(defconstant +sku-magic+      #x00000083)
(defconstant +done-marker+    #xCAFE0051)

;; Independent RSA-2048 oracle (little-endian 32-bit words):
;;   want = pow(msg, 0x10001, mod)
(defparameter *rsa-mod*
  (make-array 64 :element-type '(unsigned-byte 32) :initial-contents
    '(#xE79FE2D7 #xE0A3F8FF #xD4A44A3F #x4A9A48C3 #x0176B73B #x77DDB89D #xD43C5C14 #xDA90EB03
      #xE9DA27EB #x46FD912E #x5CD60EDD #x152D54E7 #x74D9AE97 #xF72705C7 #xA005B30C #x6E5DB691
      #x2C530CC7 #xC76AB815 #x275AF513 #x0FDE497B #x24942384 #xE4FAE0FE #x60F33C60 #x15924849
      #xD07077F3 #xB541F698 #x113D39BC #xBABD63F0 #xA4948B0A #x28F5E6A9 #xC775BFEA #x76B1F8CF
      #xDC996929 #xC31CA5F7 #xBD27D91A #xC826E671 #xDEEC16F8 #xC45156DF #x75AB21DF #x34DEF217
      #xE96877B9 #x27BA550C #xC4930057 #xF5DF0A3D #x3314C403 #xA9EEBB00 #x42554262 #x87D0AA1C
      #xC00291B5 #x78B09FD3 #x1389DA1A #xB8ABB02F #x82432AAE #x6425FDC5 #x96F436FA #xEA4B8BDC
      #x2EBFD2DB #x526FAC94 #x87F02525 #xA0DC8C1C #x5DE4BF00 #xA60101D0 #x9AB3FC44 #xA0EC861F)))

(defparameter *rsa-msg*
  (make-array 64 :element-type '(unsigned-byte 32) :initial-contents
    '(#x2F0DA78B #x7998AF74 #x82AF9F3E #xE7699956 #x39759D63 #x46F688B7 #x50CD5D3A #x272121C8
      #x2C1B4FDA #xD6F35155 #x8BEA011D #xE74D420A #xA5C9992B #xC76B7098 #x768F1913 #x285F9221
      #xF0588920 #x75DF7DE2 #x24B6F330 #x47D93DA3 #x66BF351E #x15D9CCB5 #xB24BC579 #xBBD5AD95
      #x94B2E80A #xC1A6DE35 #xE47B0235 #xDD910496 #xEF0D405E #x9216DCBC #x0EB22C91 #x6E09286F
      #xFDD50E5F #x49E2B6C1 #x2B0FF70F #x377D1DCF #xADE53AE1 #x4B31F88E #xEEB18CEA #x660C41D8
      #x10C02838 #xB7983477 #x8DA3EE30 #x87A0D96B #x7BFEC7AC #x7F260A1A #x9F96F2FF #x699D71C9
      #x850AB9BF #x7869ED67 #x79C8921D #x21A26203 #x93B7F721 #x53FA6339 #x7EEB8703 #x05968539
      #xE92DAAA3 #x2989D69D #x6BB9DF39 #x1D968D87 #x69C5836E #xC76AA819 #xB384C408 #x8F8E0871)))

(defparameter *rsa-want*
  (make-array 64 :element-type '(unsigned-byte 32) :initial-contents
    '(#x3529E893 #x2FEA072B #x664B6353 #xCBA223BD #xEB877234 #x3BA375E0 #xBB8499A5 #x953B84BF
      #x2DB30FDE #xF7D5A8AE #xDC0ABB88 #x946D0374 #xD803B860 #x33088601 #x9C9E17F2 #x3BBC9C9B
      #x923053B7 #xA5820E45 #x2BB0DA16 #x7A5EBA68 #xA7592BEA #x70D5CB29 #x8ED3A4D1 #xCC2DD58C
      #xEDF30813 #x8F63D8E9 #x1C6CAAD1 #x9E48969F #x914E01F3 #xA71A9E1A #x8E64F102 #x7C848ED8
      #xE394A480 #x0C138A0C #x82A8ECF5 #x02074507 #xDD9FAE75 #xDD0D7D53 #xDF7B9502 #xD3DB6D71
      #x9627FD68 #x2A4381AD #x0FB65C58 #x3F51594F #xDC5F8B33 #x326A01EA #xF55CF191 #x6A4A6F93
      #xDF0D4F2F #x1F60755B #xC2B9A1EE #xAD1AB734 #xFA3BE34E #xD472610F #x8F9B6DD8 #x8F9E7E98
      #x582CC0CD #x1520E6BC #xC3354971 #xDBA1D6FD #x94981679 #xC366EEBD #x268FD23B #x81941832)))

(defparameter *sbk-words*
  (make-array 4 :element-type '(unsigned-byte 32) :initial-contents
    '(#xA1B2C3D4 #xE5F60718 #x293A4B5C #x6D7E8F90)))

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

;; Minimal AArch64 assembler with label fixups
(defvar *pc* 0)
(defvar *labels* nil)
(defvar *fixups* nil)

(defun asm-begin (pa) (setq *pc* pa *labels* nil *fixups* nil))
(defun emit (insn) (w32 *pc* insn) (setq *pc* (+ *pc* 4)))
(defun label (name) (push (cons name *pc*) *labels*))

(defun emit-bne (name)
  (push (list *pc* :bne name) *fixups*)
  (emit #x54000001))

(defun asm-finish ()
  (dolist (fx *fixups*)
    (let* ((at (first fx))
           (pair (assoc (third fx) *labels*))
           (target (if pair (cdr pair) (error "missing label ~S" (third fx))))
           (off (ash (- target at) -2)))
      (w32 at (logior #x54000001 (ash (logand off #x7FFFF) 5))))))

(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (when (/= (logand (ash val -16) #xFFFF) 0)
    (emit (a64-movk rd (logand (ash val -16) #xFFFF) 1))))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-add-imm (rd rn imm)
  (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-addw-imm (rd rn imm)
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-subsw-imm (rd rn imm)
  (logior #x71000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))

(defun assemble-all ()
  ;; === EL3 code at +tzram+ ===
  (asm-begin +tzram+)
  (a64-mov-imm32 10 +se+)
  (a64-mov-imm32 11 +res-pa+)
  (a64-mov-imm32 12 +rsa-mod-pa+)

  ;; 1) Load 64-word RSA-2048 modulus into SE_RSA_KEYTABLE slot 0 (type=1 -> addr 0x40..0x7F)
  (a64-mov-imm32 13 #x40)
  (a64-mov-imm32 14 64)
  (label 'load-mod)
  (emit (a64-ldrw 15 12 0))
  (emit (a64-strw 13 10 #x420))            ; SE_RSA_KEYTABLE_ADDR
  (emit (a64-strw 15 10 #x424))            ; SE_RSA_KEYTABLE_DATA
  (emit (a64-add-imm 12 12 4))
  (emit (a64-addw-imm 13 13 1))
  (emit (a64-subsw-imm 14 14 1))
  (emit-bne 'load-mod)

  ;; Load exponent e = 0x10001 into slot 0 (type=0 -> addr 0x00)
  (a64-mov-imm32 13 0)
  (emit (a64-strw 13 10 #x420))
  (a64-mov-imm32 15 #x10001)
  (emit (a64-strw 15 10 #x424))

  ;; Configure RSA-2048 slot 0: key_size=3 (64 words), exp_size=1
  (a64-mov-imm32 15 0)
  (emit (a64-strw 15 10 #x400))            ; SE_RSA_CONFIG (slot 0)
  (a64-mov-imm32 15 3)
  (emit (a64-strw 15 10 #x404))            ; SE_RSA_KEY_SIZE = 2048b
  (a64-mov-imm32 15 1)
  (emit (a64-strw 15 10 #x408))            ; SE_RSA_EXP_SIZE = 1 word

  ;; Run ALG_RSA with DST=4 (SE_RSA_OUTPUT)
  (a64-mov-imm32 15 #x1F)
  (emit (a64-strw 15 10 #x010))            ; W1C INT_STATUS
  (a64-mov-imm32 15 +rsa-in-ll+)
  (emit (a64-strw 15 10 #x018))            ; SE_IN_LL_ADDR
  (a64-mov-imm32 15 #x4010)
  (emit (a64-strw 15 10 #x014))            ; SE_CONFIG: ENC_ALG=4 (RSA), DST=4 (SE_RSA_OUTPUT)
  (a64-mov-imm32 15 1)
  (emit (a64-strw 15 10 #x008))            ; SE_OPERATION = START
  (emit (a64-ldrw 15 10 #x010))
  (emit (a64-strw 15 11 +r-rsa-int0+))

  ;; Copy 64 words from SE_RSA_OUTPUT (0x428) to +rsa-reg-out+
  (a64-mov-imm32 12 (+ +se+ #x428))
  (a64-mov-imm32 13 +rsa-reg-out+)
  (a64-mov-imm32 14 64)
  (label 'copy-out)
  (emit (a64-ldrw 15 12 0))
  (emit (a64-strw 15 13 0))
  (emit (a64-add-imm 12 12 4))
  (emit (a64-add-imm 13 13 4))
  (emit (a64-subsw-imm 14 14 1))
  (emit-bne 'copy-out)

  ;; Run ALG_RSA with DST=0 (OUT_LL DMA -> +rsa-out-pa+)
  (a64-mov-imm32 15 #x1F)
  (emit (a64-strw 15 10 #x010))            ; W1C INT_STATUS
  (a64-mov-imm32 15 +rsa-out-ll+)
  (emit (a64-strw 15 10 #x024))            ; SE_OUT_LL_ADDR
  (a64-mov-imm32 15 #x4000)
  (emit (a64-strw 15 10 #x014))            ; SE_CONFIG: ENC_ALG=4 (RSA), DST=0 (OUT_LL)
  (a64-mov-imm32 15 1)
  (emit (a64-strw 15 10 #x008))            ; SE_OPERATION = START
  (emit (a64-ldrw 15 10 #x010))
  (emit (a64-strw 15 11 +r-rsa-int1+))

  ;; 2) Sticky SE RSA locks: disable READ on slot 0 and mark slot 0 Secure-only
  (a64-mov-imm32 15 6)
  (emit (a64-strw 15 10 #x410))            ; SE_RSA_KEYTABLE_ACCESS0 = 6 (clear READ bit 0)
  (a64-mov-imm32 15 7)
  (emit (a64-strw 15 10 #x410))            ; attempt sticky restore -> stays 6
  (emit (a64-ldrw 15 10 #x410))
  (emit (a64-strw 15 11 +r-acc-locked+))
  (a64-mov-imm32 15 #x40)
  (emit (a64-strw 15 10 #x420))
  (emit (a64-ldrw 15 10 #x424))            ; read locked modulus word -> 0
  (emit (a64-strw 15 11 +r-data-locked+))

  (a64-mov-imm32 15 2)
  (emit (a64-strw 15 10 #x40C))            ; SE_RSA_SECURITY_PERKEY = 2 (slot 0 Secure-only)
  (a64-mov-imm32 15 3)
  (emit (a64-strw 15 10 #x40C))            ; attempt sticky restore -> stays 2
  (emit (a64-ldrw 15 10 #x40C))
  (emit (a64-strw 15 11 +r-perkey-lock+))

  ;; 3) KFUSE status + auto-incrementing 8-word read
  (a64-mov-imm32 10 +kfuse+)
  (emit (a64-ldrw 15 10 #x080))            ; KFUSE_STATE
  (emit (a64-strw 15 11 +r-kfuse-state+))
  (emit (a64-ldrw 15 10 #x084))            ; KFUSE_ERRCOUNT
  (emit (a64-strw 15 11 +r-kfuse-err+))
  (a64-mov-imm32 15 #x10000)               ; auto-inc | addr=0
  (emit (a64-strw 15 10 #x088))            ; KFUSE_KEYADDR
  (a64-mov-imm32 13 +kfuse-out-pa+)
  (a64-mov-imm32 14 8)
  (label 'read-kfuse)
  (emit (a64-ldrw 15 10 #x08C))            ; KFUSE_KEYS
  (emit (a64-strw 15 13 0))
  (emit (a64-add-imm 13 13 4))
  (emit (a64-subsw-imm 14 14 1))
  (emit-bne 'read-kfuse)
  (emit (a64-ldrw 15 10 #x088))            ; KFUSE_KEYADDR should be 0x10008
  (emit (a64-strw 15 11 +r-kfuse-addr+))

  ;; 4) FUSE_CTRL READ + SBK mirror + sticky locks
  (a64-mov-imm32 10 +fuse+)
  (a64-mov-imm32 15 4)                     ; idx=4 -> 0x100 + 16 = 0x110 (FUSE_SKU_INFO)
  (emit (a64-strw 15 10 #x004))            ; FUSE_ADDR
  (a64-mov-imm32 15 1)                     ; cmd=1 (READ)
  (emit (a64-strw 15 10 #x000))            ; FUSE_CTRL
  (emit (a64-ldrw 15 10 #x008))            ; FUSE_RDATA
  (emit (a64-strw 15 11 +r-fuse-rdata+))

  ;; Read FUSE_PRIVATE_KEY0..3 before lock
  (emit (a64-ldrw 15 10 #x1A4))
  (emit (a64-strw 15 11 +r-sbk0+))
  (emit (a64-ldrw 15 10 #x1A8))
  (emit (a64-strw 15 11 +r-sbk1+))
  (emit (a64-ldrw 15 10 #x1AC))
  (emit (a64-strw 15 11 +r-sbk2+))
  (emit (a64-ldrw 15 10 #x1B0))
  (emit (a64-strw 15 11 +r-sbk3+))

  ;; Lock private keys (FUSE_PRIVATEKEYDISABLE = 1) and verify all read 0xFFFFFFFF
  (a64-mov-imm32 15 1)
  (emit (a64-strw 15 10 #x028))
  (emit (a64-ldrw 15 10 #x1A4))
  (emit (a64-strw 15 11 +r-sbk0-lock+))
  (emit (a64-ldrw 15 10 #x1A8))
  (emit (a64-strw 15 11 +r-sbk1-lock+))
  (emit (a64-ldrw 15 10 #x1AC))
  (emit (a64-strw 15 11 +r-sbk2-lock+))
  (emit (a64-ldrw 15 10 #x1B0))
  (emit (a64-strw 15 11 +r-sbk3-lock+))

  ;; Lock fuse programming (FUSE_DISABLEREGPROGRAM = 1) and verify WRITE is blocked
  (a64-mov-imm32 15 1)
  (emit (a64-strw 15 10 #x02C))
  (emit (a64-ldrw 15 10 #x030))            ; FUSE_WRITE_ACCESS_SW (expect lock bit 16)
  (emit (a64-strw 15 11 +r-fuse-wacc+))
  (a64-mov-imm32 15 #xFF00)
  (emit (a64-strw 15 10 #x00C))            ; FUSE_WDATA (ignored)
  (a64-mov-imm32 15 2)                     ; FUSE_CTRL cmd=2 (WRITE, blocked)
  (emit (a64-strw 15 10 #x000))
  (emit (a64-ldrw 15 10 #x110))            ; FUSE_SKU_INFO unchanged
  (emit (a64-strw 15 11 +r-fuse-after+))

  ;; 5) Drop to NS EL1h to verify Secure-only RSA slot 0 isolation
  (a64-mov-imm32 15 #x80000000)            ; HCR_EL2.RW = 1
  (emit (logior #xD51C1100 15))            ; MSR HCR_EL2, x15
  (a64-mov-imm32 15 #x401)                 ; SCR_EL3.RW=1 | NS=1
  (emit (logior #xD51E1100 15))            ; MSR SCR_EL3, x15
  (a64-mov-imm32 15 +el1-pa+)
  (emit (logior #xD51E4020 15))            ; MSR ELR_EL3, x15
  (a64-mov-imm32 15 #x3C5)                 ; SPSR_EL3 = EL1h, DAIF masked
  (emit (logior #xD51E4000 15))            ; MSR SPSR_EL3, x15
  (emit #xD5033FDF)                        ; ISB
  (emit #xD69F03E0)                        ; ERET
  (asm-finish)

  ;; === NS EL1h code at +el1-pa+ ===
  (asm-begin +el1-pa+)
  (a64-mov-imm32 10 +se+)
  (a64-mov-imm32 11 +res-pa+)
  (emit (a64-ldrw 15 10 #x410))            ; NS read SE_RSA_KEYTABLE_ACCESS0 -> 0
  (emit (a64-strw 15 11 +r-ns-acc+))
  (a64-mov-imm32 15 #x1001F)
  (emit (a64-strw 15 10 #x010))            ; W1C INT_STATUS
  (emit (a64-strw 15 10 #x804))            ; W1C ERR_STATUS
  (a64-mov-imm32 15 0)
  (emit (a64-strw 15 10 #x400))            ; slot 0
  (a64-mov-imm32 15 #x4010)
  (emit (a64-strw 15 10 #x014))            ; ALG_RSA DST=4
  (a64-mov-imm32 15 1)
  (emit (a64-strw 15 10 #x008))            ; START -> fails (ERR_STAT + ERR_STATUS=4)
  (emit (a64-ldrw 15 10 #x010))
  (emit (a64-strw 15 11 +r-ns-int+))
  (emit (a64-ldrw 15 10 #x804))
  (emit (a64-strw 15 11 +r-ns-err+))
  (a64-mov-imm32 15 +done-marker+)
  (emit (a64-strw 15 11 +r-ns-done+))
  (a64-mov-imm32 20 +done-marker+)         ; signal harness AFTER store completes
  (emit #xD503207F)                        ; WFI
  (asm-finish))

(defun stage-data ()
  ;; Store RSA modulus LE words for EL3 loader loop
  (dotimes (i 64)
    (w32 (+ +rsa-mod-pa+ (* 4 i)) (aref *rsa-mod* i)))
  ;; Store RSA input message in big-endian byte order for IN_LL DMA
  (dotimes (i 64)
    (let ((w (aref *rsa-msg* i))
          (off (+ +rsa-in-pa+ (* 4 (- 63 i)))))
      (dev-dma-write8 off (ldb (byte 8 24) w))
      (dev-dma-write8 (+ off 1) (ldb (byte 8 16) w))
      (dev-dma-write8 (+ off 2) (ldb (byte 8 8) w))
      (dev-dma-write8 (+ off 3) (ldb (byte 8 0) w))))
  ;; Zero OUT_LL buffer and build IN_LL / OUT_LL descriptors (256 bytes each)
  (dotimes (i 64) (w32 (+ +rsa-out-pa+ (* 4 i)) 0))
  (w32 +rsa-in-ll+ 0)
  (w32 (+ +rsa-in-ll+ 4) +rsa-in-pa+)
  (w32 (+ +rsa-in-ll+ 8) 256)
  (w32 +rsa-out-ll+ 0)
  (w32 (+ +rsa-out-ll+ 4) +rsa-out-pa+)
  (w32 (+ +rsa-out-ll+ 8) 256)
  ;; Seed SBK (keyslot 14 + FUSE_PRIVATE_KEY0..3), FUSE_SKU_INFO (0x110), and KFUSE keys
  (dotimes (i 4) (setf (aref *tsec-keys* (+ 8 i)) (aref *sbk-words* i)))
  (soc-sbk)
  (setf (dev-reg sys.nx.soc::*fuse* #x110) +sku-magic+)
  (dotimes (i 8) (setf (aref sys.nx.soc::*kfuse-keys* i) (+ #x10002000 (* i #x01010101)))))

(defun be-word-at (pa)
  (logior (ash (dev-dma-read8 pa) 24)
          (ash (dev-dma-read8 (+ pa 1)) 16)
          (ash (dev-dma-read8 (+ pa 2)) 8)
          (dev-dma-read8 (+ pa 3))))

(defun test-se-rsa-kfuse-lock ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (stage-data)
  (assemble-all)
  ;; Power CRAIL (0), C0NC (15), CE0 (14) and release core 0
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((c (aref *ccplex* 0)))
    (dotimes (i 2500)
      (ccplex-step)
      (when (and (= (aref (a64-x c) 20) +done-marker+)
                 (= (a64-el c) 1))
        (return)))
    ;; Verify RSA-2048 outputs against independent oracle
    (let ((reg-ok t) (dma-ok t))
      (dotimes (i 64)
        (let ((want (aref *rsa-want* i))
              (got-reg (r32 (+ +rsa-reg-out+ (* 4 i))))
              (got-dma (be-word-at (+ +rsa-out-pa+ (* 4 (- 63 i))))))
          (when (/= got-reg want) (setq reg-ok nil))
          (when (/= got-dma want) (setq dma-ok nil))))
      (check "SE RSA-2048 DST=4 SE_RSA_OUTPUT and DST=0 OUT_LL DMA match oracle"
             (list (r32 (+ +res-pa+ +r-rsa-int0+))
                   (r32 (+ +res-pa+ +r-rsa-int1+))
                   reg-ok dma-ok)
             '(#x1A #x1A t t)))
    ;; Verify sticky SE RSA locks and NS EL1h isolation
    (check "SE RSA sticky locks enforced and NS EL1h slot 0 rejected"
           (list (r32 (+ +res-pa+ +r-acc-locked+))
                 (r32 (+ +res-pa+ +r-data-locked+))
                 (r32 (+ +res-pa+ +r-perkey-lock+))
                 (r32 (+ +res-pa+ +r-ns-acc+))
                 (r32 (+ +res-pa+ +r-ns-int+))
                 (r32 (+ +res-pa+ +r-ns-err+))
                 (r32 (+ +res-pa+ +r-ns-done+))
                 (a64-el c))
           (list 6 0 2 0 #x10010 4 +done-marker+ 1))
    ;; Verify KFUSE state and auto-incrementing reads
    (let ((kf-ok t))
      (dotimes (i 8)
        (when (/= (r32 (+ +kfuse-out-pa+ (* 4 i))) (+ #x10002000 (* i #x01010101)))
          (setq kf-ok nil)))
      (check "KFUSE DONE|CRCPASS state and auto-increment reads succeeded"
             (list (r32 (+ +res-pa+ +r-kfuse-state+))
                   (r32 (+ +res-pa+ +r-kfuse-err+))
                   (r32 (+ +res-pa+ +r-kfuse-addr+))
                   kf-ok)
             '(#x30000 0 #x10008 t)))
    ;; Verify FUSE_CTRL READ, SBK mirror into keyslot 14 + FUSE_PRIVATE_KEY, and sticky locks
    (let ((slot14-ok t))
      (dotimes (i 4)
        (when (/= (aref (dev.soc.tegra::tse-keys *se*) (+ (* 16 14) i)) (aref *sbk-words* i))
          (setq slot14-ok nil)))
      (check "FUSE_CTRL READ, SBK mirror, PRIVATEKEYDISABLE and DISABLEREGPROGRAM enforced"
             (list (r32 (+ +res-pa+ +r-fuse-rdata+))
                   slot14-ok
                   (r32 (+ +res-pa+ +r-sbk0+))
                   (r32 (+ +res-pa+ +r-sbk1+))
                   (r32 (+ +res-pa+ +r-sbk2+))
                   (r32 (+ +res-pa+ +r-sbk3+))
                   (r32 (+ +res-pa+ +r-sbk0-lock+))
                   (r32 (+ +res-pa+ +r-sbk1-lock+))
                   (r32 (+ +res-pa+ +r-sbk2-lock+))
                   (r32 (+ +res-pa+ +r-sbk3-lock+))
                   (logbitp 16 (r32 (+ +res-pa+ +r-fuse-wacc+)))
                   (r32 (+ +res-pa+ +r-fuse-after+)))
             (list +sku-magic+ t
                   #xA1B2C3D4 #xE5F60718 #x293A4B5C #x6D7E8F90
                   #xFFFFFFFF #xFFFFFFFF #xFFFFFFFF #xFFFFFFFF
                   t +sku-magic+))))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_se_rsa_kfuse_lock: all passed~%"))

(test-se-rsa-kfuse-lock)
