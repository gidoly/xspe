;;;; ccplex_se_crypto.lisp - T210 CCPLEX A57 Security Engine (0x70012000) crypto bringup test:
;;;; AES-128 keyslot load/lock, ECB/CBC encrypt/decrypt, SHA-256 verification, and OP_DONE GIC SPI 58.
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
(defconstant +tzram+ #x7C010000)
(defconstant +gicd-ispendr2+ #x50041208)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun read-words (pa count)
  (loop for i below count collect (dev-dma-read32 (+ pa (* 4 i)))))

(defun write-words (pa words)
  (loop for w in words for i from 0 do (dev-dma-write32 (+ pa (* 4 i)) w)))

(defun se-ll (ll-pa buf-pa size)
  (dev-dma-write32 ll-pa 0)
  (dev-dma-write32 (+ ll-pa 4) buf-pa)
  (dev-dma-write32 (+ ll-pa 8) size))

;; Minimal AArch64 instruction encoders (matched against ccplex_bpmp_sync / ccplex_mmu_fault).
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defvar *emit-pc* 0)
(defvar *emit-n* 0)

(defun emit-begin ()
  (setq *emit-pc* +tzram+ *emit-n* 0))

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4) *emit-n* (+ *emit-n* 1)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-se-write (off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-se-read (rd off)
  (emit (a64-ldrw rd 0 off)))

(defun emit-se-key-w (slot word val)
  (emit-se-write #x31C (logior (ash slot 4) word))
  (emit-se-write #x320 val))

(defun emit-se-key-r (rd slot word)
  (emit-se-write #x31C (logior (ash slot 4) word))
  (emit-se-read rd #x320))

(defvar *ccplex-powered* nil)

(defun emit-run-a64 ()
  (emit #x14000000) ; b .
  (unless *ccplex-powered*
    (power-on-parts '(0 15 14))
    (w32 (+ +flow+ #x040) 1)     ; FLOW_CTLR_RAM_REPAIR
    (w32 (+ +sb+ #x230) +tzram+) ; SB_AA64_RESET_LOW
    (w32 (+ +sb+ #x234) 0)       ; SB_AA64_RESET_HIGH
    (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
    (setq *ccplex-powered* t))
  (dotimes (i (+ *emit-n* 2)) (ccplex-step)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun reset-for-a64 ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0 *ccplex-powered* nil))

(defun test-ccplex-se-ecb-and-irq ()
  (reset-for-a64)
  (let ((key '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
        (pt  '(#x33221100 #x77665544 #xBBAA9988 #xFFEEDDCC)))
    (write-words #x80100200 pt)
    (se-ll #x80100000 #x80100200 16)
    (se-ll #x80100100 #x80100300 16)
    (emit-begin)
    (emit-imm32 0 +se+)
    (emit-se-write #x00C #x10) ; INT_ENABLE: OP_DONE
    (loop for w in key for i from 0 do (emit-se-key-w 0 i w))
    (emit-se-write #x014 (ash 1 12)) ; ALG_AES 128-bit encrypt, dst=memory
    (emit-se-write #x304 (ash 1 8))  ; slot=0, enc=1, ECB
    (emit-se-write #x318 0)          ; 1 block
    (emit-se-write #x018 #x80100000)
    (emit-se-write #x024 #x80100100)
    (emit-se-write #x008 1)          ; START
    (emit-se-read 2 #x010)           ; x2 = INT_STATUS before W1C
    (emit-run-a64)
    (sys.nx.soc::soc-irqs)
    (let ((ct (read-words #x80100300 4))
          (c0 (aref *ccplex* 0)))
      (check "CCPLEX A57 SE AES-128 ECB encrypt differs from plaintext"
             (not (equal ct pt)) t)
      (check "CCPLEX A57 SE OP_DONE asserts INT_STATUS bit 4 and GIC SPI 58 (IRQ 90)"
             (list (ldb (byte 1 4) (aref (a64-x c0) 2))
                   (ldb (byte 1 26) (r32 +gicd-ispendr2+)))
             '(1 1)))
    ;; W1C clear OP_DONE and run AES-128 ECB decrypt from CCPLEX A57
    (ccplex-reset)
    (setq *soc-cpu* 0 *soc-ns* 0)
    (se-ll #x80100000 #x80100300 16)
    (se-ll #x80100100 #x80100400 16)
    (emit-begin)
    (emit-imm32 0 +se+)
    (emit-se-write #x010 #x1A)       ; W1C IN_DONE | OUT_DONE | OP_DONE
    (emit-se-read 2 #x010)           ; x2 = INT_STATUS after W1C
    (emit-se-write #x014 (ash 1 8))  ; ALG_AES 128-bit decrypt, dst=memory
    (emit-se-write #x304 0)          ; slot=0, enc=0, ECB
    (emit-se-write #x318 0)
    (emit-se-write #x018 #x80100000)
    (emit-se-write #x024 #x80100100)
    (emit-se-write #x008 1)
    (emit-run-a64)
    (sys.nx.soc::soc-irqs)
    (let ((c0 (aref *ccplex* 0)))
      (check "CCPLEX A57 SE W1C clears INT_STATUS bit 4"
             (ldb (byte 1 4) (aref (a64-x c0) 2)) 0)
      (check "CCPLEX A57 SE AES-128 ECB decrypt matches plaintext"
             (read-words #x80100400 4) pt))))

(defun test-ccplex-se-keylock ()
  (reset-for-a64)
  (emit-begin)
  (emit-imm32 0 +se+)
  (emit-se-read 2 #x284)               ; x2 = KEYTABLE_ACCESS[0] reset (#x7F)
  (emit-se-key-w 0 0 #xA5A55A5A)
  (emit-se-key-r 3 0 0)                ; x3 = key[0] before lock (#xA5A55A5A)
  (emit-se-write #x284 #x7C)           ; clear KEYREAD (bit 0) & KEYUPDATE (bit 1)
  (emit-se-read 4 #x284)               ; x4 = KEYTABLE_ACCESS[0] after lock (#x7C)
  (emit-se-key-r 5 0 0)                ; x5 = key[0] after lock (0)
  (emit-se-key-w 0 0 #xDEADBEEF)       ; ignored while KEYUPDATE cleared
  (emit-se-write #x284 #x7F)           ; attempt sticky re-set
  (emit-se-read 6 #x284)               ; x6 = KEYTABLE_ACCESS[0] still #x7C
  (emit-se-key-r 7 0 0)                ; x7 = key[0] still 0
  (emit-run-a64)
  (let ((c0 (aref *ccplex* 0)))
    (check "CCPLEX A57 SE keyslot 0 sticky lock blocks read and re-set"
           (list (aref (a64-x c0) 2) (aref (a64-x c0) 3) (aref (a64-x c0) 4)
                 (aref (a64-x c0) 5) (aref (a64-x c0) 6) (aref (a64-x c0) 7))
           '(#x7F #xA5A55A5A #x7C 0 #x7C 0))))

(defun test-ccplex-se-cbc-and-sha256 ()
  (reset-for-a64)
  (let ((key '(#x13121110 #x17161514 #x1B1A1918 #x1F1E1D1C))
        (iv  '(#x01020304 #x05060708 #x090A0B0C #x0D0E0F10))
        (pt  '(#x11111111 #x22222222 #x33333333 #x44444444
               #x55555555 #x66666666 #x77777777 #x88888888)))
    (write-words #x80100200 pt)
    (se-ll #x80100000 #x80100200 32)
    (se-ll #x80100100 #x80100300 32)
    (emit-begin)
    (emit-imm32 0 +se+)
    (loop for w in key for i from 0 do (emit-se-key-w 1 i w))
    (loop for w in iv  for i from 0 do (emit-se-key-w 1 (+ 8 i) w))
    (emit-se-write #x014 (ash 1 12))
    (emit-se-write #x304 (logior (ash 1 24) (ash 1 8) (ash 2 5) (ash 2 1)))
    (emit-se-write #x318 1)            ; 2 blocks
    (emit-se-write #x018 #x80100000)
    (emit-se-write #x024 #x80100100)
    (emit-se-write #x008 1)
    (emit-run-a64)
    (check "CCPLEX A57 SE AES-128 CBC encrypt differs from plaintext"
           (not (equal (read-words #x80100300 8) pt)) t)
    ;; CBC decrypt + SHA-256("abc") in the next A64 pass
    (ccplex-reset)
    (setq *soc-cpu* 0 *soc-ns* 0)
    (se-ll #x80100000 #x80100300 32)
    (se-ll #x80100100 #x80100400 32)
    (se-ll #x80100500 #x80100600 3)
    (dev-dma-write32 #x80100600 #x00636261) ; "abc"
    (emit-begin)
    (emit-imm32 0 +se+)
    (emit-se-write #x014 (ash 1 8))
    (emit-se-write #x304 (logior (ash 1 24) (ash 3 5) (ash 3 1)))
    (emit-se-write #x318 1)
    (emit-se-write #x018 #x80100000)
    (emit-se-write #x024 #x80100100)
    (emit-se-write #x008 1)
    ;; SHA-256("abc") -> HASH_RESULT[0..7]
    (emit-se-write #x014 (logior (ash 5 24) (ash 3 12) (ash 1 2)))
    (emit-se-write #x200 1)
    (emit-se-write #x204 24) (emit-se-write #x208 0)
    (emit-se-write #x20C 0)  (emit-se-write #x210 0)
    (emit-se-write #x214 24) (emit-se-write #x218 0)
    (emit-se-write #x21C 0)  (emit-se-write #x220 0)
    (emit-se-write #x018 #x80100500)
    (emit-se-write #x008 1)
    (emit-run-a64)
    (check "CCPLEX A57 SE AES-128 CBC decrypt matches plaintext"
           (read-words #x80100400 8) pt)
    (check "CCPLEX A57 SE SHA-256(\"abc\") matches FIPS 180-4"
           (loop for i below 8 collect (r32 (+ +se+ #x030 (* 4 i))))
           '(#xBA7816BF #x8F01CFEA #x414140DE #x5DAE2223
             #xB00361A3 #x96177A9C #xB410FF61 #xF20015AD))
    (check "no unmapped SoC accesses" *soc-unmapped* 0)))

(test-ccplex-se-ecb-and-irq)
(test-ccplex-se-keylock)
(test-ccplex-se-cbc-and-sha256)
(format t "nx_ccplex_se_crypto: all passed~%")
