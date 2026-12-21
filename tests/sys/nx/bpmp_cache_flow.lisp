;;;; bpmp_cache_flow.lisp - tests of T210 BPMP_CACHE (5004_0000h) and FLOW_CTLR (6000_7000h).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +bpcache+ #x50040000)
(defconstant +flow+ #x60007000)

(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-bpmp-cache ()
  (soc-reset)
  (check "BPMP_CACHE reset defaults"
         (list (soc-read32 (+ +bpcache+ #x000))
               (soc-read32 (+ +bpcache+ #x028))
               (soc-read32 (+ +bpcache+ #x044))
               (soc-read32 (+ +bpcache+ #x048))
               (soc-read32 (+ +bpcache+ #xFFC)))
         '(0 0 0 0 0))
  ;; Cache config register R/W and byte-lane mask write
  (w32 (+ +bpcache+ #x000) #x12345678)
  (soc-write32 (+ +bpcache+ #x000) #xAABBCCDD #x0000FF00)
  (check "BPMP_CACHE CFG R/W and byte-lane mask"
         (soc-read32 (+ +bpcache+ #x000))
         #x1234CC78)
  ;; MAINT_REQ (028h) sets INT_RAW_EVENT (048h) MAINT_DONE (bit 0) immediately
  (w32 (+ +bpcache+ #x028) #x00000001)
  (check "BPMP_CACHE MAINT_REQ latches INT_RAW_EVENT.MAINT_DONE"
         (list (soc-read32 (+ +bpcache+ #x028))
               (soc-read32 (+ +bpcache+ #x048)))
         '(1 1))
  (w32 (+ +bpcache+ #x028) #x00000000)
  (check "BPMP_CACHE MAINT_DONE stays latched when MAINT_REQ cleared"
         (list (soc-read32 (+ +bpcache+ #x028))
               (soc-read32 (+ +bpcache+ #x048)))
         '(0 1))
  ;; INT_CLEAR (044h) clears masked bits in INT_RAW_EVENT (048h) without storing in 044h
  (soc-write32 (+ +bpcache+ #x044) 1 0)
  (check "BPMP_CACHE INT_CLEAR respects zero mask"
         (list (soc-read32 (+ +bpcache+ #x044))
               (soc-read32 (+ +bpcache+ #x048)))
         '(0 1))
  (w32 (+ +bpcache+ #x044) 1)
  (check "BPMP_CACHE INT_CLEAR W1C clears MAINT_DONE"
         (list (soc-read32 (+ +bpcache+ #x044))
               (soc-read32 (+ +bpcache+ #x048)))
         '(0 0))
  ;; soc-reset restores BPMP_CACHE state cleanly
  (w32 (+ +bpcache+ #x000) #xCAFEBABE)
  (w32 (+ +bpcache+ #x028) #x00000003)
  (soc-reset)
  (check "soc-reset clears BPMP_CACHE state"
         (list (soc-read32 (+ +bpcache+ #x000))
               (soc-read32 (+ +bpcache+ #x028))
               (soc-read32 (+ +bpcache+ #x044))
               (soc-read32 (+ +bpcache+ #x048)))
         '(0 0 0 0))
  (check "BPMP_CACHE zero unmapped accesses" *soc-unmapped* 0))

(defun test-flow-ctlr ()
  (soc-reset)
  (check "FLOW_CTLR reset defaults"
         (list (soc-read32 (+ +flow+ #x000))
               (soc-read32 (+ +flow+ #x004))
               (soc-read32 (+ +flow+ #x008))
               (soc-read32 (+ +flow+ #x00C))
               (soc-read32 (+ +flow+ #x010))
               (soc-read32 (+ +flow+ #x014))
               (soc-read32 (+ +flow+ #x018))
               (soc-read32 (+ +flow+ #x01C))
               (soc-read32 (+ +flow+ #x020))
               (soc-read32 (+ +flow+ #x040))
               (soc-read32 (+ +flow+ #x098))
               *flow-cop-halt-reg*
               (flow-cop-halted-p))
         '(0 0 0 0 0 0 0 0 0 0 0 0 0))
  ;; HALT_CPU0..3_EVENTS, CPU0..3_CSR, and BPMP_CLUSTER_CONTROL R/W retention
  (w32 (+ +flow+ #x000) #x40000001)
  (w32 (+ +flow+ #x018) #x40000002)
  (w32 (+ +flow+ #x01C) #x40000003)
  (w32 (+ +flow+ #x020) #x40000004)
  (w32 (+ +flow+ #x008) #x00000011)
  (w32 (+ +flow+ #x00C) #x00000022)
  (w32 (+ +flow+ #x010) #x00000033)
  (w32 (+ +flow+ #x014) #x00000044)
  (w32 (+ +flow+ #x098) #x00000005)
  (check "FLOW_CTLR CPU event, CSR, and cluster control R/W"
         (list (soc-read32 (+ +flow+ #x000))
               (soc-read32 (+ +flow+ #x018))
               (soc-read32 (+ +flow+ #x01C))
               (soc-read32 (+ +flow+ #x020))
               (soc-read32 (+ +flow+ #x008))
               (soc-read32 (+ +flow+ #x00C))
               (soc-read32 (+ +flow+ #x010))
               (soc-read32 (+ +flow+ #x014))
               (soc-read32 (+ +flow+ #x098)))
         '(#x40000001 #x40000002 #x40000003 #x40000004
           #x00000011 #x00000022 #x00000033 #x00000044 #x00000005))
  ;; HALT_COP_EVENTS (004h) mode bits 31:29 control COP halt latch
  (w32 (+ +flow+ #x004) #x1FFFFFFF)
  (check "FLOW_CTLR HALT_COP_EVENTS mode 0 does not halt BPMP"
         (list (soc-read32 (+ +flow+ #x004)) *flow-cop-halt-reg* (flow-cop-halted-p))
         '(#x1FFFFFFF #x1FFFFFFF 0))
  (w32 (+ +flow+ #x004) #x40000000)
  (check "FLOW_CTLR HALT_COP_EVENTS nonzero mode halts BPMP"
         (list (soc-read32 (+ +flow+ #x004)) *flow-cop-halt-reg* (flow-cop-halted-p))
         '(#x40000000 #x40000000 1))
  (flow-cop-wake)
  (check "flow-cop-wake clears halt latch preserving register"
         (list (soc-read32 (+ +flow+ #x004)) *flow-cop-halt-reg* (flow-cop-halted-p))
         '(#x40000000 #x40000000 0))
  (soc-write32 (+ +flow+ #x004) #x20000000 #xE0000000)
  (check "FLOW_CTLR HALT_COP_EVENTS masked mode write re-halts BPMP"
         (list (soc-read32 (+ +flow+ #x004)) *flow-cop-halt-reg* (flow-cop-halted-p))
         '(#x20000000 #x20000000 1))
  (soc-write32 (+ +flow+ #x004) #x00000000 #xE0000000)
  (check "FLOW_CTLR HALT_COP_EVENTS masked mode clear unhalts BPMP"
         (list (soc-read32 (+ +flow+ #x004)) *flow-cop-halt-reg* (flow-cop-halted-p))
         '(0 0 0))
  ;; RAM_REPAIR (040h) REQ (bit 0) sets STS (bit 1) immediately
  (w32 (+ +flow+ #x040) 0)
  (check "FLOW_CTLR RAM_REPAIR stays 0 without REQ"
         (soc-read32 (+ +flow+ #x040)) 0)
  (w32 (+ +flow+ #x040) 1)
  (check "FLOW_CTLR RAM_REPAIR REQ sets STS bit 1"
         (soc-read32 (+ +flow+ #x040)) 3)
  (w32 (+ +flow+ #x040) 0)
  (check "FLOW_CTLR RAM_REPAIR clears when written 0"
         (soc-read32 (+ +flow+ #x040)) 0)
  ;; soc-reset restores all FLOW_CTLR state and halt latch
  (w32 (+ +flow+ #x004) #x40000000)
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +flow+ #x098) #x00000007)
  (soc-reset)
  (check "soc-reset clears FLOW_CTLR state and COP halt latch"
         (list (soc-read32 (+ +flow+ #x000))
               (soc-read32 (+ +flow+ #x004))
               (soc-read32 (+ +flow+ #x008))
               (soc-read32 (+ +flow+ #x040))
               (soc-read32 (+ +flow+ #x098))
               *flow-cop-halt-reg*
               (flow-cop-halted-p))
         '(0 0 0 0 0 0 0))
  (check "FLOW_CTLR zero unmapped accesses" *soc-unmapped* 0))

(test-bpmp-cache)
(test-flow-ctlr)
(format t "nx_bpmp_cache_flow: all passed~%")
