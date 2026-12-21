;;;; ccplex_handoff.lisp - BPMP/ARM7TDMI test of T210 SB, MC/EMC boot readback, CAR CCPLEX CPU0 reset release, and A57 wake.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-handoff
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-handoff)

(defconstant +all+   #xFFFFFFFF)
(defconstant +code+  #x40010000)
(defconstant +lit+   #x40010800)
(defconstant +out+   #x40010900)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C200)
(defconstant +pmc+   #x7000E400)
(defconstant +mc+    #x70019000)
(defconstant +emc+   #x7001B000)
(defconstant +tzram+ #x7C010000)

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
  (setq *emit-pc* +code+ *emit-n* 0)
  ;; Load R0 = #x40010800 (+lit+)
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
  (loop for v in vals for i from 0 do (w32 (+ +lit+ (* 4 i)) v)))

(defun get-out (i) (r32 (+ +out+ (* 4 i))))

(defun test-bpmp-mc-emc-boot-readback ()
  (soc-reset)
  (put-lits (list (+ +mc+  #x050)             ; 0: MC_EMEM_CFG
                  (+ +mc+  #x070) #x80000000  ; 1,2: MC_SECURITY_CFG0
                  (+ +mc+  #x074) #x00000001  ; 3,4: MC_SECURITY_CFG1
                  (+ +mc+  #x65C) #x40000000  ; 5,6: MC_IRAM_BOM
                  (+ +mc+  #x660) #x40040000  ; 7,8: MC_IRAM_TOM
                  (+ +emc+ #x2B4)))           ; 9: EMC_STATUS
  (emit-begin)
  (emit-read-to-out 0 0)      ; out[0] = MC_EMEM_CFG (default 4096 MiB)
  (emit-store-lit 1 2)        ; MC_SECURITY_CFG0 = #x80000000
  (emit-store-lit 3 4)        ; MC_SECURITY_CFG1 = #x00000001
  (emit-store-lit 5 6)        ; MC_IRAM_BOM = #x40000000
  (emit-store-lit 7 8)        ; MC_IRAM_TOM = #x40040000
  (emit-read-to-out 1 1)      ; out[1] = MC_SECURITY_CFG0
  (emit-read-to-out 3 2)      ; out[2] = MC_SECURITY_CFG1
  (emit-read-to-out 5 3)      ; out[3] = MC_IRAM_BOM
  (emit-read-to-out 7 4)      ; out[4] = MC_IRAM_TOM
  (emit-read-to-out 9 5)      ; out[5] = EMC_STATUS
  (emit-run)
  (check "BPMP MC_EMEM_CFG default reads 4096 MiB"
         (get-out 0) #x1000)
  (check "BPMP MC_SECURITY_CFG0/1 and MC_IRAM_BOM/TOM read back cleanly"
         (list (get-out 1) (get-out 2) (get-out 3) (get-out 4))
         '(#x80000000 #x00000001 #x40000000 #x40040000))
  (check "BPMP EMC_STATUS reports FIFO empty and idle"
         (get-out 5) 1))

(defun test-bpmp-sb-reset-vector-and-ccplex-wake ()
  (soc-reset)
  ;; AArch64 reset stub in TZRAM: b .
  (w32 +tzram+ #x14000000)
  (put-lits (list (+ +pmc+  #x030) #x100      ; 0,1: PMC_PWRGATE_TOGGLE, CRAIL (0)
                  #x10F                       ; 2: C0NC (15)
                  #x10E                       ; 3: CE0 (14)
                  (+ +flow+ #x040) 1          ; 4,5: FLOW_CTLR_RAM_REPAIR, 1
                  (+ +sb+   #x030) (logior +tzram+ 1) ; 6,7: SB_AA64_RESET_LOW (bit 0 = AA64)
                  (+ +sb+   #x034) 0          ; 8,9: SB_AA64_RESET_HIGH
                  (+ +sb+   #x000) #x12       ; 10,11: SB_CSR (PIROM_DISABLE | NS_RST_VEC_WR_DIS)
                  0                           ; 12: zero (test sticky clear)
                  (+ +car+  #x454) (logior 1 (ash 1 16) (ash 1 29)))) ; 13,14: RST_CPUG_CMPLX_CLR CPU0
  (emit-begin)
  (emit-store-lit 0 1)        ; power on CRAIL
  (emit-store-lit 0 2)        ; power on C0NC
  (emit-store-lit 0 3)        ; power on CE0
  (emit-store-lit 4 5)        ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-store-lit 6 7)        ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-store-lit 8 9)        ; SB_AA64_RESET_HIGH = 0
  (emit-store-lit 10 11)      ; SB_CSR = PIROM_DISABLE | NS_RST_VEC_WR_DIS
  (emit-store-lit 10 12)      ; SB_CSR = 0 (sticky-1 preserves #x12)
  (emit-store-lit 13 14)      ; release CPU0 from reset via CAR
  (emit-read-to-out 6 0)      ; out[0] = SB_AA64_RESET_LOW
  (emit-read-to-out 8 1)      ; out[1] = SB_AA64_RESET_HIGH
  (emit-read-to-out 10 2)     ; out[2] = SB_CSR
  (emit-read-to-out 13 3)     ; out[3] = RST_CPUG_CMPLX_CLR
  (emit-run)
  (check "BPMP SB_AA64_RESET_LOW/HIGH and sticky SB_CSR read back"
         (list (get-out 0) (get-out 1) (get-out 2))
         (list (logior +tzram+ 1) 0 #x12))
  ;; Verify NS write to SB_AA64_RESET_LOW/HIGH is blocked after SB_CSR.NS_RST_VEC_WR_DIS
  (setq *soc-ns* 1)
  (w32 (+ +sb+ #x030) #xDEAD0001)
  (w32 (+ +sb+ #x034) #x0000BEEF)
  (setq *soc-ns* 0)
  (check "NS writes to SB_AA64_RESET_LOW/HIGH blocked after NS_RST_VEC_WR_DIS"
         (list (r32 (+ +sb+ #x030)) (r32 (+ +sb+ #x034)))
         (list (logior +tzram+ 1) 0))
  ;; Verify CPU0 woke in AArch64 EL3 at the programmed reset vector while CPU1 stayed held
  (let ((c0 (aref *ccplex* 0)))
    (check "CCPLEX A57 core 0 wakes at EL3 with MPIDR, RVBAR, and PC matching SB_AA64_RESET"
           (list (soc-cpu-running 0)
                 (isa.a64:a64-mpidr c0)
                 (isa.a64:a64-rvbar c0)
                 (isa.a64:a64-pc c0)
                 (isa.a64:a64-el c0)
                 (if (> (aref *ccplex-insns* 0) 0) 1 0)
                 (aref *ccplex-insns* 1))
           (list 1 #x80000000 +tzram+ +tzram+ 3 1 0)))
  ;; Verify non-zero SB_AA64_RESET_HIGH forms full 64-bit reset vector
  (w32 (+ +sb+ #x034) #x00000001)
  (check "SB_AA64_RESET_HIGH composes 64-bit reset vector"
         (soc-cpu-reset-vector)
         (logior (ash 1 32) +tzram+))
  (check "CCPLEX handoff test unmapped count is 0" *soc-unmapped* 0))

(test-bpmp-mc-emc-boot-readback)
(test-bpmp-sb-reset-vector-and-ccplex-wake)
(host-write-string "nx_ccplex_handoff: all passed")
(host-newline)
