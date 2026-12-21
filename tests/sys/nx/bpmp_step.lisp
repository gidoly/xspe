;;;; bpmp_step.lisp - BPMP ARM7TDMI IRAM execution, FLOW_CTLR COP halt/wake, LIC COP IRQ, and EVP routing tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-step
  (:use :cl :core :lib :isa.a32 :sys.nx.soc :sys.nx.bpmp))
(in-package :test-nx-bpmp-step)

(defconstant +all+ #xFFFFFFFF)
(defconstant +iram-entry+ #x40010000)
(defconstant +iram-irq+ #x40010080)
(defconstant +lic0+ #x60004000)
(defconstant +flow-halt-cop+ #x60007004)
(defconstant +evp-cop-irq+ #x6000F218)

(defun w32 (pa v) (soc-write32 pa v +all+))

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun run-bpmp-step-tests ()
  (soc-reset)
  (bpmp-reset +iram-entry+)
  ;; 3-instruction ARM7TDMI program in IRAM at 4001_0000h:
  ;;   MOV R0, #42       (E3A0002A)
  ;;   ADD R0, R0, #8    (E2800008)
  ;;   MOV R1, #5        (E3A01005)
  (w32 (+ +iram-entry+ 0) #xE3A0002A)
  (w32 (+ +iram-entry+ 4) #xE2800008)
  (w32 (+ +iram-entry+ 8) #xE3A01005)
  (bpmp-run-frame 3)
  (check "bpmp exec: 3 IRAM instructions produce R0=50 R1=5"
         (list (aref (arm-r *bpmp*) 0)
               (aref (arm-r *bpmp*) 1)
               (arm-pc *bpmp*)
               *bpmp-insns*)
         (list 50 5 (+ +iram-entry+ 12) 3))

  ;; FLOW_CTLR_HALT_COP_EVENTS (STOP_UNTIL_IRQ = bit 30): stays halted with no pending LIC COP IRQ
  (w32 +flow-halt-cop+ #x40000000)
  (setq *bpmp-stop* 0)
  (bpmp-run-frame 6)
  (check "bpmp flow: stays halted without pending COP IRQ"
         (list (flow-cop-halted-p) (arm-pc *bpmp*) (arm-irq-line *bpmp*))
         (list 1 (+ +iram-entry+ 12) 0))

  ;; Install IRQ handler at 4001_0080h (MOV R3, #99) in EVP_COP_IRQ_VECTOR and unmask CPSR.I
  (w32 +iram-irq+ #xE3A03063)
  (w32 +evp-cop-irq+ +iram-irq+)
  (setf (arm-cpsr *bpmp*) (logand (arm-cpsr *bpmp*) #xFFFFFF7F))

  ;; Assert LIC ICTLR0 bit 7 via FIR_SET (6000_4018h) and enable COP_IER_SET (6000_4034h)
  (w32 (+ +lic0+ #x18) #x80)
  (w32 (+ +lic0+ #x34) #x80)
  (setq *bpmp-stop* 0)
  (bpmp-run-frame 7)
  (check "bpmp irq: LIC COP IRQ wakes FLOW halt and vectors via EVP"
         (list (flow-cop-halted-p)
               (arm-irq-line *bpmp*)
               (logand (arm-cpsr *bpmp*) #x1F)
               (arm-pc *bpmp*))
         (list 0 1 #x12 +iram-irq+))

  ;; Execute MOV R3, #99 at EVP IRQ vector
  (setq *bpmp-stop* 0)
  (bpmp-run-frame 8)
  (check "bpmp irq: handler instruction executes R3=99"
         (list (aref (arm-r *bpmp*) 3) (arm-pc *bpmp*))
         (list 99 (+ +iram-irq+ 4)))

  ;; Clear FIR bit 7 and resync lines
  (w32 (+ +lic0+ #x1C) #x80)
  (bpmp-sync-lines)
  (check "bpmp irq: FIR_CLR drops arm-irq-line" (arm-irq-line *bpmp*) 0)
  (check "bpmp step: zero unmapped accesses" *soc-unmapped* 0))

(run-bpmp-step-tests)
(host-write-string "nx_bpmp_step: all passed")
(host-newline)
