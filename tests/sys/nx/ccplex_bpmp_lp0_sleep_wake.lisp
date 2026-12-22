;;;; ccplex_bpmp_lp0_sleep_wake.lisp - T210 synthetic LP0/SC7 suspend & warmboot resume:
;;;;   CCPLEX EL3 writes PMC warmboot scratch registers + runs SE CTX_SAVE -> signals suspend & halts in FLOW_CTLR
;;;;   -> BPMP (ARM7TDMI) observes suspend mailbox, clears halt, resets & releases CCPLEX at warmboot vector
;;;;   -> CCPLEX EL3 resumes at warmboot vector, verifies preserved PMC scratch / SE keyslot / saved context ciphertext.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-bpmp-lp0-sleep-wake
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-bpmp-lp0-sleep-wake)

(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +iram-out+      #x40010900)
(defconstant +iram-mbox+     #x40020000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +se+            #x70012000)
(defconstant +tzram+         #x7C010000)
(defconstant +warmboot-vec+  #x7C010400)
(defconstant +se-ll-in+      #x80200000)
(defconstant +se-ll-out+     #x80200040)
(defconstant +se-ctx-buf+    #x80200100)

(defconstant +sc7-sleep-magic+ #x5C7051EE)
(defconstant +sc7-wake-magic+  #xBEEF0001)
(defconstant +sc7-ack-magic+   #x5C70A1CE)
(defconstant +wb-cookie+       #x5EC0CAFE)
(defconstant +slot14-word0+    #x11223344)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun se-ll (ll-pa buf-pa size)
  (dev-dma-write32 ll-pa 0)
  (dev-dma-write32 (+ ll-pa 4) buf-pa)
  (dev-dma-write32 (+ ll-pa 8) size))

(defun read-block (pa)
  (list (dev-dma-read32 pa)
        (dev-dma-read32 (+ pa 4))
        (dev-dma-read32 (+ pa 8))
        (dev-dma-read32 (+ pa 12))))

(defun block-nonzero-p (blk)
  (or (/= (first blk) 0) (/= (second blk) 0) (/= (third blk) 0) (/= (fourth blk) 0)))

;; ---- ARMv4T (BPMP) minimal emitter ----
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) off))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) off))

(defvar *bp-pc* 0)
(defvar *bp-n* 0)

(defun bp-begin ()
  (setq *bp-pc* +iram-code+ *bp-n* 0)
  (w32 *bp-pc* #xE3A00101) (setq *bp-pc* (+ *bp-pc* 4) *bp-n* (+ *bp-n* 1)) ; MOV R0, #0x40000000
  (w32 *bp-pc* #xE3800801) (setq *bp-pc* (+ *bp-pc* 4) *bp-n* (+ *bp-n* 1)) ; ORR R0, R0, #0x00010000
  (w32 *bp-pc* #xE3800C08) (setq *bp-pc* (+ *bp-pc* 4) *bp-n* (+ *bp-n* 1)) ; ORR R0, R0, #0x00000800
  nil)

(defun bp-emit (insn)
  (w32 *bp-pc* insn)
  (setq *bp-pc* (+ *bp-pc* 4) *bp-n* (+ *bp-n* 1))
  nil)

(defun bp-store-lit (addr-idx val-idx)
  (bp-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (bp-emit (arm-ldr 2 0 (* 4 val-idx)))
  (bp-emit (arm-str 2 1 0)))

(defun bp-read-to-out (addr-idx out-idx)
  (bp-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (bp-emit (arm-ldr 2 1 0))
  (bp-emit (arm-str 2 0 (+ #x100 (* 4 out-idx)))))

(defun bp-run ()
  (bp-emit #xEAFFFFFE) ; B .
  (nx-cpu-direct-reset)
  (bpmp-run-frame *bp-n*)
  nil)

(defun put-lits (vals)
  (loop for v in vals for i from 0 do (w32 (+ +iram-lit+ (* 4 i)) v)))

(defun get-out (i) (r32 (+ +iram-out+ (* 4 i))))

;; ---- AArch64 (CCPLEX A57) minimal emitter ----
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defvar *a64-pc* 0)
(defvar *a64-n* 0)

(defun a64-begin (base)
  (setq *a64-pc* base *a64-n* 0))

(defun a64-emit (insn)
  (w32 *a64-pc* insn)
  (setq *a64-pc* (+ *a64-pc* 4) *a64-n* (+ *a64-n* 1)))

(defun a64-imm32 (rd val)
  (a64-emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (a64-emit (a64-movk rd hi 1)))))

(defun a64-w32 (off val)
  (a64-imm32 1 val)
  (a64-emit (a64-strw 1 0 off)))

(defun test-lp0-sleep-wake ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (se-ll +se-ll-in+ +se-ctx-buf+ 16)
  (se-ll +se-ll-out+ +se-ctx-buf+ 16)
  ;; Clear output buffer and shared IRAM mailbox
  (dotimes (i 4) (dev-dma-write32 (+ +se-ctx-buf+ (* 4 i)) 0))
  (dotimes (i 4) (w32 (+ +iram-mbox+ (* 4 i)) 0))
  ;; ---- Stage CCPLEX EL3 suspend routine at +tzram+ (0x7C010000) ----
  (a64-begin +tzram+)
  (a64-imm32 0 +pmc+)
  (a64-w32 #x050 1)                          ; PMC_SCRATCH0 = 1 (LP0/WB0 flag)
  (a64-w32 #x054 +warmboot-vec+)             ; PMC_SCRATCH1 = warmboot entry vector
  (a64-w32 #x0B0 +wb-cookie+)                ; PMC_SECURE_SCRATCH0 = cookie
  ;; Populate SE keyslot 14 word 0, load SRK via RNG, then CTX_SAVE slot 14 quad 0
  (a64-imm32 0 +se+)
  (a64-w32 #x31C (ash 14 4))                 ; KEYTABLE_ADDR = slot 14, word 0
  (a64-w32 #x320 +slot14-word0+)             ; KEYTABLE_DATA
  (a64-w32 #x018 +se-ll-in+)                 ; SE_IN_LL_ADDR
  (a64-w32 #x024 +se-ll-out+)                ; SE_OUT_LL_ADDR
  (a64-w32 #x010 +all+)                      ; clear INT_STATUS
  (a64-w32 #x014 #x200C)                     ; CONFIG = RNG -> SRK
  (a64-w32 #x318 0)                          ; LAST_BLOCK = 0 (1 block)
  (a64-w32 #x008 1)                          ; OPERATION = START
  (a64-w32 #x010 +all+)                      ; clear INT_STATUS
  (a64-w32 #x070 (logior (ash 2 29) (ash 14 24))) ; CTX_SAVE SRC=AES_KEYTABLE, slot 14, quad 0
  (a64-w32 #x008 2)                          ; OPERATION = CTX_SAVE
  (a64-emit (a64-ldrw 10 0 #x010))           ; x10 = INT_STATUS after CTX_SAVE
  (a64-w32 #x010 +all+)                      ; clear INT_STATUS
  ;; Signal suspend in shared IRAM mailbox and halt CPU0 in FLOW_CTLR
  (a64-imm32 0 +iram-mbox+)
  (a64-w32 #x00 +sc7-sleep-magic+)
  (a64-imm32 0 +flow+)
  (a64-w32 #x00 #x40000000)                  ; FLOW_CTLR_HALT_CPU0_EVENTS: mode=2 (STOP_UNTIL_EVENT)
  (a64-emit #x14000000)                      ; b .
  (let ((suspend-steps (+ *a64-n* 2)))
    ;; ---- Stage CCPLEX EL3 warmboot resume routine at +warmboot-vec+ (0x7C010400) ----
    (a64-begin +warmboot-vec+)
    (a64-imm32 0 +pmc+)
    (a64-emit (a64-ldrw 6 0 #x050))          ; x6 = PMC_SCRATCH0 (avoid x1, clobbered by a64-w32)
    (a64-emit (a64-ldrw 2 0 #x054))          ; x2 = PMC_SCRATCH1
    (a64-emit (a64-ldrw 3 0 #x0B0))          ; x3 = PMC_SECURE_SCRATCH0
    (a64-imm32 0 +se+)
    (a64-w32 #x31C (ash 14 4))               ; KEYTABLE_ADDR = slot 14, word 0
    (a64-emit (a64-ldrw 4 0 #x320))          ; x4 = preserved keyslot 14 word 0
    (a64-imm32 0 +se-ctx-buf+)
    (a64-emit (a64-ldrw 5 0 #x00))           ; x5 = saved CTX_SAVE ciphertext word 0
    (a64-imm32 0 +iram-mbox+)
    (a64-w32 #x04 +sc7-ack-magic+)           ; ack warmboot resume
    (a64-emit #x14000000)                    ; b .
    (let ((resume-steps (+ *a64-n* 2)))
      ;; Cold-boot power on CRAIL (0), C0NC (15), CE0 (14) and release CCPLEX core 0 at +tzram+
      (w32 (+ +pmc+ #x030) #x100)
      (w32 (+ +pmc+ #x030) #x10F)
      (w32 (+ +pmc+ #x030) #x10E)
      (w32 (+ +flow+ #x040) 1)
      (w32 (+ +sb+ #x030) (logior +tzram+ 1))
      (w32 (+ +sb+ #x034) 0)
      (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
      ;; Step CCPLEX EL3 suspend sequence
      (dotimes (i suspend-steps) (ccplex-step))
      (let ((c0 (aref *ccplex* 0))
            (ctx-blk (read-block +se-ctx-buf+)))
        (check "CCPLEX EL3 wrote PMC warmboot scratch registers"
               (list (r32 (+ +pmc+ #x050))
                     (r32 (+ +pmc+ #x054))
                     (r32 (+ +pmc+ #x0B0)))
               (list 1 +warmboot-vec+ +wb-cookie+))
        (check "CCPLEX EL3 SE CTX_SAVE completed with non-zero ciphertext"
               (list (ldb (byte 1 4) (aref (isa.a64:a64-x c0) 10))
                     (ldb (byte 1 16) (aref (isa.a64:a64-x c0) 10))
                     (block-nonzero-p ctx-blk))
               '(1 0 t))
        (check "CCPLEX EL3 signaled SC7 suspend and halted in FLOW_CTLR"
               (list (r32 +iram-mbox+)
                     (flow-cpu-halted-p 0)
                     (soc-cpu-running 0))
               (list +sc7-sleep-magic+ 1 0))
        ;; ---- BPMP observes suspend mailbox, clears halt, resets & releases CCPLEX at warmboot vector ----
        (let ((rst-cpu0 (logior 1 (ash 1 16) (ash 1 29))))
          (put-lits (list +iram-mbox+                        ; 0: suspend mailbox
                          (+ +pmc+ #x054)                    ; 1: PMC_SCRATCH1 (warmboot vec)
                          (+ +iram-mbox+ #x08)               ; 2: wake event mailbox
                          +sc7-wake-magic+                   ; 3: wake event cookie
                          (+ +flow+ #x00) 0                  ; 4,5: FLOW_CTLR_HALT_CPU0_EVENTS, 0
                          (+ +sb+ #x030) (logior +warmboot-vec+ 1) ; 6,7: SB_AA64_RESET_LOW
                          (+ +sb+ #x034)                     ; 8: SB_AA64_RESET_HIGH
                          (+ +car+ #x450) rst-cpu0           ; 9,10: RST_CPUG_CMPLX_SET, CPU0
                          (+ +car+ #x454)))                  ; 11: RST_CPUG_CMPLX_CLR
          (bp-begin)
          (bp-read-to-out 0 0)       ; out[0] = suspend magic
          (bp-read-to-out 1 1)       ; out[1] = warmboot vector from PMC_SCRATCH1
          (bp-store-lit 2 3)         ; mailbox[2] = wake cookie
          (bp-store-lit 4 5)         ; clear FLOW_CTLR_HALT_CPU0_EVENTS
          (bp-store-lit 6 7)         ; SB_AA64_RESET_LOW = warmboot-vec | 1
          (bp-store-lit 8 5)         ; SB_AA64_RESET_HIGH = 0
          (bp-store-lit 9 10)        ; assert CPU0 reset
          (bp-store-lit 11 10)       ; release CPU0 reset at warmboot vector
          (bp-run))
        (check "BPMP observed SC7 suspend and released CCPLEX at warmboot vector"
               (list (get-out 0)
                     (get-out 1)
                     (r32 (+ +iram-mbox+ #x08))
                     (flow-cpu-halted-p 0)
                     (soc-cpu-running 0))
               (list +sc7-sleep-magic+ +warmboot-vec+ +sc7-wake-magic+ 0 1))
        ;; ---- CCPLEX EL3 warmboot resume at +warmboot-vec+ ----
        (ccplex-reset)
        (setq *soc-cpu* 0 *soc-ns* 0)
        (dotimes (i resume-steps) (ccplex-step))
        (let ((c0 (aref *ccplex* 0)))
          (check "CCPLEX EL3 warmboot resumed and verified preserved PMC/SE state"
                 (list (aref (isa.a64:a64-x c0) 6)
                       (aref (isa.a64:a64-x c0) 2)
                       (aref (isa.a64:a64-x c0) 3)
                       (aref (isa.a64:a64-x c0) 4)
                       (aref (isa.a64:a64-x c0) 5)
                       (r32 (+ +iram-mbox+ #x04)))
                 (list 1 +warmboot-vec+ +wb-cookie+ +slot14-word0+ (first ctx-blk) +sc7-ack-magic+)))
        (check "no unmapped SoC accesses" *soc-unmapped* 0)))))

(test-lp0-sleep-wake)
(host-write-string "nx_ccplex_bpmp_lp0_sleep_wake: all passed")
(host-newline)
