;;;; bpmp_evp.lisp - tests of T210 BPMP EVP (6000_F000h-6000_F3FFh) and FLOW_CTLR_HALT_COP_EVENTS (6000_7004h).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-evp-vectors ()
  (soc-reset)
  (check "EVP COP vectors zero at reset"
         (list (evp-cop-vector 0) (evp-cop-vector 2) (evp-cop-vector 6))
         '(0 0 0))
  (w32 #x6000F200 #x40010000)
  (w32 #x6000F208 #x40010080)
  (w32 #x6000F218 #x40010180)
  (check "EVP COP RESET/SWI/IRQ read back via MMIO"
         (list (soc-read32 #x6000F200) (soc-read32 #x6000F208) (soc-read32 #x6000F218))
         '(#x40010000 #x40010080 #x40010180))
  (check "evp-cop-vector matches kinds 0, 2, 6"
         (list (evp-cop-vector 0) (evp-cop-vector 2) (evp-cop-vector 6))
         '(#x40010000 #x40010080 #x40010180))
  (check "EVP unmapped count is 0" *soc-unmapped* 0))

(defun test-flow-cop-halt-wake ()
  (soc-reset)
  (check "FLOW COP not halted at reset" (flow-cop-halted-p) 0)
  (w32 #x60007004 #x40000000)
  (check "FLOW_CTLR_HALT_COP_EVENTS STOP mode halts COP" (flow-cop-halted-p) 1)
  (flow-cop-wake)
  (check "flow-cop-wake clears COP halt latch" (flow-cop-halted-p) 0)
  (w32 #x60007004 #x40000000)
  (check "FLOW_CTLR_HALT_COP_EVENTS re-halts COP" (flow-cop-halted-p) 1)
  (w32 #x60007004 0)
  (check "writing 0 to FLOW_CTLR_HALT_COP_EVENTS wakes COP" (flow-cop-halted-p) 0)
  (check "FLOW halt/wake unmapped count is 0" *soc-unmapped* 0))

(test-evp-vectors)
(test-flow-cop-halt-wake)
(format t "nx_bpmp_evp: all passed~%")
