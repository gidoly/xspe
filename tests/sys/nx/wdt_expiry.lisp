;;;; wdt_expiry.lisp - tests of T210 TMR->WDT countdown, kick/pet, 4-stage escalation, and PMC_RST_STATUS (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +tmr+ #x60005000)
(defconstant +pmc+ #x7000E400)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun test-wdt4-tmr9-escalation-and-reboot ()
  (soc-reset)
  ;; TMR9 (#x80, tmr-index 8, TMR_SRC=9): periodic, PTV=9 (period 10 us)
  (w32 (+ +tmr+ #x80) (logior (ash 3 30) 9))
  ;; WDT4 (#x180): TMR_SRC=9, PERIOD=2, INT_EN|FIQ_EN|SYS_RST_EN|PMC2CAR_RST_EN (#xF029)
  (w32 (+ +tmr+ #x180) #x0000F029)
  (w32 (+ +tmr+ #x188) 1)
  ;; 1st TMR9 expiry: CURRENT_COUNT 2 -> 1
  (soc-advance 10)
  (check "TMR9 + WDT4 countdown decrements CURRENT_COUNT"
         (list (r32 (+ +tmr+ #x184)) *soc-pmc-reset-req*)
         '(#x0011 0))
  ;; 2nd TMR9 expiry: 1st WDT expiry -> exp=1, LOCAL_INT_STATUS (b14), reload count=2
  (soc-advance 10)
  (check "WDT4 1st expiry sets exp=1, LOCAL_INT_STATUS, reloads count"
         (list (r32 (+ +tmr+ #x184)) *soc-pmc-reset-req*)
         '(#x5021 0))
  ;; Kick/pet via WDT_CMD.START_COUNTER clears exp/flags and reloads count=2
  (w32 (+ +tmr+ #x188) 1)
  (check "WDT4 kick via START_COUNTER resets exp/flags and reloads count"
         (r32 (+ +tmr+ #x184))
         #x0021)
  ;; Escalate through stages 1, 2, 3, 4 (2 TMR9 ticks per expiry)
  (soc-advance 20)
  (soc-advance 20)
  (check "WDT4 2nd expiry sets exp=2 and LOCAL_FIQ_STATUS"
         (list (r32 (+ +tmr+ #x184)) *soc-pmc-reset-req*)
         '(#xE021 0))
  (soc-advance 20)
  (check "WDT4 3rd expiry sets exp=3 without reset yet"
         (list (r32 (+ +tmr+ #x184)) *soc-pmc-reset-req*)
         '(#xF021 0))
  ;; Write PMC_SCRATCH0 before 4th expiry, then trigger watchdog reset
  (w32 (+ +pmc+ #x50) #xCAFEBABE)
  (soc-advance 20)
  (check "WDT4 4th expiry latches watchdog reset request"
         (list (r32 (+ +tmr+ #x184)) *soc-pmc-reset-req* *soc-pmc-reset-src*)
         '(#xF021 1 1))
  ;; soc-pmc-reboot sets PMC_RST_STATUS=1 (WATCHDOG), preserves PMC_SCRATCH0, clears latches
  (soc-pmc-reboot)
  (check "soc-pmc-reboot after WDT sets PMC_RST_STATUS=1 and preserves PMC_SCRATCH0"
         (list (r32 (+ +pmc+ #x1B4))
               (r32 (+ +pmc+ #x50))
               *soc-pmc-reset-req*
               *soc-pmc-reset-src*
               (r32 (+ +tmr+ #x184)))
         '(1 #xCAFEBABE 0 0 0)))

(defun test-pmc-sw-main-reset-status ()
  (soc-reset)
  (w32 (+ +pmc+ #x50) #x12345678)
  ;; PMC_CNTRL.MAIN_RST (bit 4) latches SW_MAIN reset source (3)
  (w32 (+ +pmc+ #x00) #x10)
  (check "PMC_CNTRL.MAIN_RST latches SW_MAIN reset source"
         (list *soc-pmc-reset-req* *soc-pmc-reset-src*)
         '(1 3))
  (soc-pmc-reboot)
  (check "soc-pmc-reboot after MAIN_RST sets PMC_RST_STATUS=3 and preserves PMC_SCRATCH0"
         (list (r32 (+ +pmc+ #x1B4))
               (r32 (+ +pmc+ #x50))
               *soc-pmc-reset-req*
               *soc-pmc-reset-src*)
         '(3 #x12345678 0 0)))

(defun test-wdt0-tmr0-no-reset-en ()
  (soc-reset)
  ;; TMR0 (#x88, tmr-index 9, TMR_SRC=0): periodic, PTV=4 (period 5 us)
  (w32 (+ +tmr+ #x88) (logior (ash 3 30) 4))
  ;; WDT0 (#x100): TMR_SRC=0, PERIOD=0 (treated as 1), INT_EN|FIQ_EN only (no SYS_RST_EN/PMC2CAR_RST_EN)
  (w32 (+ +tmr+ #x100) #x00003000)
  (w32 (+ +tmr+ #x108) 1)
  (check "WDT0 period=0 treated as 1 on START_COUNTER"
         (r32 (+ +tmr+ #x104))
         #x0011)
  ;; Advance 5 TMR0 expiries in one step: reaches exp=3 and stays there with no reset request
  (soc-advance 25)
  (check "TMR0 + WDT0 without reset enables stays at exp=3 with reset-req=0"
         (list (r32 (+ +tmr+ #x104)) *soc-pmc-reset-req* *soc-pmc-reset-src*)
         '(#xF011 0 0))
  (check "zero unmapped accesses" *soc-unmapped* 0))

(test-wdt4-tmr9-escalation-and-reboot)
(test-pmc-sw-main-reset-status)
(test-wdt0-tmr0-no-reset-en)
(format t "nx_wdt_expiry: all passed~%")
