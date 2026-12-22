;;;; ccplex_bpmp_sync.lisp - BPMP (ARM7TDMI) <-> CCPLEX (Cortex-A57) shared IRAM/DRAM/TZRAM,
;;;; ARB_SEMA/RES_SEMA, and FLOW_CTLR synchronization bringup test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-bpmp-sync
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-bpmp-sync)

(defconstant +all+       #xFFFFFFFF)
(defconstant +iram-code+ #x40010000)
(defconstant +iram-lit+  #x40010800)
(defconstant +iram-out+  #x40010900)
(defconstant +iram-mbox+ #x40020000)
(defconstant +dram-mbox+ #x80001000)
(defconstant +res-sema+  #x60001000)
(defconstant +arb-sema+  #x60002000)
(defconstant +car+       #x60006000)
(defconstant +flow+      #x60007000)
(defconstant +sb+        #x6000C200)
(defconstant +pmc+       #x7000E400)
(defconstant +tzram+     #x7C010000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) off))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) off))

(defvar *emit-pc* 0)
(defvar *emit-n* 0)

(defun emit-begin ()
  (setq *emit-pc* +iram-code+ *emit-n* 0)
  ;; Load R0 = #x40010800 (+iram-lit+)
  (w32 *emit-pc* #xE3A00101) (setq *emit-pc* (+ *emit-pc* 4) *emit-n* (+ *emit-n* 1)) ; MOV R0, #0x40000000
  (w32 *emit-pc* #xE3800801) (setq *emit-pc* (+ *emit-pc* 4) *emit-n* (+ *emit-n* 1)) ; ORR R0, R0, #0x00010000
  (w32 *emit-pc* #xE3800C08) (setq *emit-pc* (+ *emit-pc* 4) *emit-n* (+ *emit-n* 1)) ; ORR R0, R0, #0x00000800
  nil)

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4) *emit-n* (+ *emit-n* 1))
  nil)

(defun emit-store-lit (addr-idx val-idx)
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun emit-read-to-out (addr-idx out-idx)
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 1 0))
  (emit (arm-str 2 0 (+ #x100 (* 4 out-idx)))))

(defun emit-run ()
  (emit #xEAFFFFFE) ; B .
  (nx-cpu-direct-reset)
  (bpmp-run-frame *emit-n*)
  nil)

(defun put-lits (vals)
  (loop for v in vals for i from 0 do (w32 (+ +iram-lit+ (* 4 i)) v)))

(defun get-out (i) (r32 (+ +iram-out+ (* 4 i))))

(defun test-bpmp-ccplex-sync ()
  (soc-reset)
  ;; AArch64 handoff consumer in TZRAM at 0x7C010000:
  ;;   x0 = 0x40020000 (IRAM mbox), w1 = IRAM payload
  ;;   x5 = 0x80001000 (DRAM mbox), w2 = DRAM payload
  ;;   x6 = 0x60002000 (ARB_SEMA),  w3 = GNT_ST before PUT, PUT=1, w4 = GNT_ST after PUT
  ;;   writes ack 0xACCE to IRAM mbox +8, then loops b .
  (let ((prog '(#xD2A80040   ; movz x0, #0x4002, lsl #16
                #xB9400001   ; ldr  w1, [x0]
                #xD2820005   ; movz x5, #0x1000
                #xF2B00005   ; movk x5, #0x8000, lsl #16
                #xB94000A2   ; ldr  w2, [x5]
                #xD2840006   ; movz x6, #0x2000
                #xF2AC0006   ; movk x6, #0x6000, lsl #16
                #xB94000C3   ; ldr  w3, [x6]
                #xD2800027   ; movz x7, #1
                #xB90008C7   ; str  w7, [x6, #8]
                #xB94000C4   ; ldr  w4, [x6]
                #xD29599C8   ; movz x8, #0xACCE
                #xB9000808   ; str  w8, [x0, #8]
                #x14000000))); b .
    (loop for insn in prog for i from 0 do (w32 (+ +tzram+ (* i 4)) insn)))
  (put-lits (list +iram-mbox+           #xCAFE1234  ; 0,1: shared IRAM payload
                  +dram-mbox+           #x5A5AA5A5  ; 2,3: shared DRAM payload
                  (+ +arb-sema+ #x00)               ; 4: ARB_SEMA.SMP_GNT_ST
                  (+ +arb-sema+ #x04)   1           ; 5,6: ARB_SEMA.GET, bit 0
                  (+ +arb-sema+ #x08)               ; 7: ARB_SEMA.PUT
                  (+ +res-sema+ #x00)               ; 8: RES_SEMA.SHRD_SMP_STA
                  (+ +res-sema+ #x04)   2           ; 9,10: RES_SEMA.SHRD_SMP_SET, bit 1
                  (+ +res-sema+ #x10)   #x12345678  ; 11,12: RES_SEMA.INBOX
                  (+ +pmc+ #x030)       #x100       ; 13,14: PMC_PWRGATE_TOGGLE, CRAIL (0)
                  #x10F                             ; 15: C0NC (15)
                  #x10E                             ; 16: CE0 (14)
                  (+ +flow+ #x040)      1           ; 17,18: FLOW_CTLR_RAM_REPAIR
                  (+ +sb+ #x030) (logior +tzram+ 1) ; 19,20: SB_AA64_RESET_LOW
                  (+ +sb+ #x034)        0           ; 21,22: SB_AA64_RESET_HIGH
                  (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))) ; 23,24: RST_CPUG_CMPLX_CLR CPU0
  (emit-begin)
  (emit-store-lit 0 1)        ; IRAM mbox[0] = #xCAFE1234
  (emit-store-lit 2 3)        ; DRAM mbox[0] = #x5A5AA5A5
  (emit-store-lit 5 6)        ; ARB_SEMA.GET = 1 (acquire bit 0)
  (emit-read-to-out 4 0)      ; out[0] = ARB_SEMA.SMP_GNT_ST (1)
  (emit-store-lit 7 6)        ; ARB_SEMA.PUT = 1 (release bit 0)
  (emit-read-to-out 4 1)      ; out[1] = ARB_SEMA.SMP_GNT_ST (0)
  (emit-store-lit 9 10)       ; RES_SEMA.SHRD_SMP_SET = 2 (acquire bit 1)
  (emit-store-lit 11 12)      ; RES_SEMA.INBOX = #x12345678
  (emit-read-to-out 8 2)      ; out[2] = RES_SEMA.SHRD_SMP_STA (2)
  (emit-store-lit 5 6)        ; re-acquire ARB_SEMA bit 0 to signal handoff to CCPLEX
  (emit-store-lit 17 18)      ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-read-to-out 17 3)     ; out[3] = FLOW_CTLR_RAM_REPAIR (3: req|done)
  (emit-store-lit 13 14)      ; power on CRAIL
  (emit-store-lit 13 15)      ; power on C0NC
  (emit-store-lit 13 16)      ; power on CE0
  (emit-store-lit 19 20)      ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-store-lit 21 22)      ; SB_AA64_RESET_HIGH = 0
  (emit-store-lit 23 24)      ; release CPU0 from reset via CAR
  (emit-run)
  (check "BPMP acquired and released ARB_SEMA and RES_SEMA"
         (list (get-out 0) (get-out 1) (get-out 2) (r32 (+ +res-sema+ #x10)))
         '(1 0 2 #x12345678))
  (check "BPMP FLOW_CTLR_RAM_REPAIR completes"
         (get-out 3) 3)
  ;; Step CCPLEX A57 core 0 through its TZRAM handoff consumer (ends at idempotent b .)
  (dotimes (i 24) (ccplex-step))
  (let ((c0 (aref *ccplex* 0)))
    (check "CCPLEX A57 read shared IRAM/DRAM payloads and released ARB_SEMA"
           (list (aref (isa.a64:a64-x c0) 1)
                 (aref (isa.a64:a64-x c0) 2)
                 (aref (isa.a64:a64-x c0) 3)
                 (aref (isa.a64:a64-x c0) 4)
                 (r32 (+ +arb-sema+ #x00))
                 (r32 (+ +iram-mbox+ #x08))
                 (isa.a64:a64-pc c0))
           '(#xCAFE1234 #x5A5AA5A5 1 0 0 #xACCE #x7C010034)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0))

(test-bpmp-ccplex-sync)
(host-write-string "nx_ccplex_bpmp_sync: all passed")
(host-newline)
