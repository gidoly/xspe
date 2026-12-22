;;;; hle_kernel_sync_threads_batch76.lisp - Live ARM11 Guest Execution of 3DS (CTR) Kernel
;;;; Synchronization & Threading SVCs (Batch 76).
;;;;
;;;; Exercises live ARM11 machine-code threads via (ctr-start) + (cpu-run) across:
;;;;   1. Multi-thread preemption, priority get/set, equal-priority yield (ns=0 and ns=-1),
;;;;      and thread join via WaitSynchronization1 (CreateThread #x08, ExitThread #x09,
;;;;      SleepThread #x0A, GetThreadPriority #x0B, SetThreadPriority #x0C).
;;;;   2. Mutex contention, recursive lock, non-owner ReleaseMutex refusal (#xD8E0041F),
;;;;      priority-ordered wakeup, and ownership handoff on owner ExitThread
;;;;      (CreateMutex #x13, ReleaseMutex #x14).
;;;;   3. Semaphore bounds validation, count decrement/timeout, and ReleaseSemaphore
;;;;      priority wakeup (CreateSemaphore #x15, ReleaseSemaphore #x16).
;;;;   4. One-shot vs sticky event behavior and WaitSynchronizationN wait-any / wait-all
;;;;      (CreateEvent #x17, SignalEvent #x18, ClearEvent #x19, WaitSynchronizationN #x25).
;;;;   5. Timer SetTimer, CancelTimer, expiry wakeup, sticky ClearTimer, and timed SleepThread
;;;;      (CreateTimer #x1A, SetTimer #x1B, CancelTimer #x1C, ClearTimer #x1D, SleepThread #x0A).
;;;;   6. Address arbiter timeout=0 immediate timeout, non-blocking >= check,
;;;;      decrement-and-wait, single-waiter signal, and broadcast signal
;;;;      (CreateAddressArbiter #x21, ArbitrateAddress #x22).
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b76-pc* *b76-fail*))
(defparameter *b76-pc* 0)
(defparameter *b76-fail* 0)

(defconstant +b76-code-base+   #x00100000)
(defconstant +b76-state+       #x08000000)
(defconstant +b76-trace+       #x08001000)
(defconstant +b76-res-base+    #x08000040)

(defconstant +b76-fn-preempt+  #x00101000)
(defconstant +b76-fn-yield+    #x00101400)
(defconstant +b76-fn-mtx-hi+   #x00101800)
(defconstant +b76-fn-mtx-lo+   #x00101C00)
(defconstant +b76-fn-sem1+     #x00102000)
(defconstant +b76-fn-sem2+     #x00102400)
(defconstant +b76-fn-ev-any+   #x00102800)
(defconstant +b76-fn-ev-all+   #x00102C00)
(defconstant +b76-fn-arb1+     #x00103000)
(defconstant +b76-fn-arb2+     #x00103400)

;;; ---- ARM11 (ARMv6) Machine-Code Emitter Helpers ------------------------------------------------

(defun b76-org (addr)
  (declare (type u32 addr))
  (setq *b76-pc* addr)
  nil)

(defun b76-emit (w)
  (declare (type u32 w))
  (wr32 *b76-pc* w)
  (setq *b76-pc* (+ *b76-pc* 4))
  nil)

(defun b76-mov-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b76-emit (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF))))

(defun b76-mvn-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b76-emit (logior #xE3E00000 (ash rd 12) (logand imm8 #xFF))))

(defun b76-mov-reg (rd rm)
  (declare (type u32 rd rm))
  (b76-emit (logior #xE1A00000 (ash rd 12) (logand rm #xF))))

(defun b76-orr-imm (rd rn imm8 rot4)
  (declare (type u32 rd rn imm8 rot4))
  (b76-emit (logior #xE3800000 (ash rn 16) (ash rd 12) (ash (logand rot4 #xF) 8) (logand imm8 #xFF))))

(defun b76-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (b76-emit (logior #xE2800000 (ash rn 16) (ash rd 12) (logand imm8 #xFF))))

(defun b76-mov32 (rd val)
  (declare (type u32 rd val))
  (b76-mov-imm rd (logand val #xFF))
  (let ((b1 (logand (ash val -8) #xFF))
        (b2 (logand (ash val -16) #xFF))
        (b3 (logand (ash val -24) #xFF)))
    (declare (type u32 b1 b2 b3))
    (unless (= b1 0) (b76-orr-imm rd rd b1 12))
    (unless (= b2 0) (b76-orr-imm rd rd b2 8))
    (unless (= b3 0) (b76-orr-imm rd rd b3 4)))
  nil)

(defun b76-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (b76-emit (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b76-str (rd rn off)
  (declare (type u32 rd rn off))
  (b76-emit (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b76-str-reg-lsl2 (rd rn rm)
  "STR Rd, [Rn, Rm, LSL #2]"
  (declare (type u32 rd rn rm))
  (b76-emit (logior #xE7800100 (ash rn 16) (ash rd 12) (logand rm #xF))))

(defun b76-svc (n)
  (declare (type u32 n))
  (b76-emit (logior #xEF000000 (logand n #xFF))))

(defun b76-emit-prologue ()
  "Load R10 = +b76-state+, R11 = +b76-trace+."
  (b76-mov32 10 +b76-state+)
  (b76-mov32 11 +b76-trace+)
  nil)

(defun b76-emit-trace (tag)
  "Append TAG to trace[] using R10=state, R11=trace; clobbers R8, R9."
  (declare (type u32 tag))
  (b76-ldr 8 10 0)
  (b76-mov-imm 9 tag)
  (b76-str-reg-lsl2 9 11 8)
  (b76-add-imm 8 8 1)
  (b76-str 8 10 0)
  nil)

(defun b76-emit-save-res (slot reg)
  "Store REG into state res[SLOT] at [R10, #x40 + 4*SLOT]."
  (declare (type u32 slot reg))
  (b76-str reg 10 (+ #x40 (* slot 4)))
  nil)

(defun b76-emit-create-thread (prio entry sp)
  "CreateThread(R0=prio, R1=entry, R2=0, R3=sp, R4=0) -> R0=result, R1=handle."
  (declare (type u32 prio entry sp))
  (b76-mov-imm 0 prio)
  (b76-mov32 1 entry)
  (b76-mov-imm 2 0)
  (b76-mov32 3 sp)
  (b76-mov-imm 4 0)
  (b76-svc #x08)
  nil)

(defun b76-emit-close-r (reg)
  (declare (type u32 reg))
  (unless (= reg 0) (b76-mov-reg 0 reg))
  (b76-svc #x23)
  nil)

(defun b76-emit-wait1-inf (hdl-reg)
  (declare (type u32 hdl-reg))
  (unless (= hdl-reg 0) (b76-mov-reg 0 hdl-reg))
  (b76-mvn-imm 2 0)
  (b76-mvn-imm 3 0)
  (b76-svc #x24)
  nil)

(defun b76-emit-wait1-zero (hdl-reg)
  (declare (type u32 hdl-reg))
  (unless (= hdl-reg 0) (b76-mov-reg 0 hdl-reg))
  (b76-mov-imm 2 0)
  (b76-mov-imm 3 0)
  (b76-svc #x24)
  nil)

;;; ---- Worker Thread Programs --------------------------------------------------------------------

(defun b76-build-workers ()
  ;; 1A: T_PREEMPT (prio #x20 -> lowers self to #x38 -> resumes when Main waits -> ExitThread)
  (b76-org +b76-fn-preempt+)
  (b76-emit-prologue)
  (b76-emit-trace 1)
  (b76-mov32 1 #xFFFF8000)
  (b76-svc #x0B)                        ; GetThreadPriority(self) -> R0=ok, R1=#x20
  (b76-emit-save-res 0 0)
  (b76-emit-save-res 1 1)
  (b76-mov32 0 #xFFFF8000)
  (b76-mov-imm 1 #x38)
  (b76-svc #x0C)                        ; SetThreadPriority(self, #x38) -> Main (#x30) preempts
  (b76-emit-save-res 3 0)
  (b76-emit-trace 3)
  (b76-svc #x09)                        ; ExitThread

  ;; 1B: T_YIELD (prio #x30, equal to Main: trace 11 -> SleepThread(-1) -> trace 13 -> ExitThread)
  (b76-org +b76-fn-yield+)
  (b76-emit-prologue)
  (b76-emit-trace 11)
  (b76-mvn-imm 0 0)
  (b76-mvn-imm 1 0)
  (b76-svc #x0A)                        ; SleepThread(-1): negative yield back to Main
  (b76-emit-save-res 6 0)
  (b76-emit-trace 13)
  (b76-svc #x09)                        ; ExitThread

  ;; 2A: T_MTX_HI (prio #x22: non-owner ReleaseMutex -> Wait1 -> trace 21 -> ExitThread w/o release)
  (b76-org +b76-fn-mtx-hi+)
  (b76-emit-prologue)
  (b76-ldr 6 10 #x04)                   ; R6 = mtx_hdl
  (b76-mov-reg 0 6)
  (b76-svc #x14)                        ; ReleaseMutex (not owner -> #xD8E0041F)
  (b76-emit-save-res 10 0)
  (b76-emit-wait1-inf 6)                ; WaitSynchronization1(mtx, -1) -> blocks
  (b76-emit-save-res 12 0)
  (b76-emit-trace 21)
  (b76-svc #x09)                        ; ExitThread (abandons mutex -> wakes T_MTX_LO)

  ;; 2B: T_MTX_LO (prio #x28: Wait1 -> trace 22 -> ReleaseMutex -> ExitThread)
  (b76-org +b76-fn-mtx-lo+)
  (b76-emit-prologue)
  (b76-ldr 6 10 #x04)                   ; R6 = mtx_hdl
  (b76-emit-wait1-inf 6)                ; WaitSynchronization1(mtx, -1) -> blocks
  (b76-emit-save-res 13 0)
  (b76-emit-trace 22)
  (b76-mov-reg 0 6)
  (b76-svc #x14)                        ; ReleaseMutex (owner -> +ok+)
  (b76-emit-save-res 14 0)
  (b76-svc #x09)                        ; ExitThread

  ;; 3A: T_SEM1 (prio #x24: Wait1(sem, -1) -> trace 30 -> ExitThread)
  (b76-org +b76-fn-sem1+)
  (b76-emit-prologue)
  (b76-ldr 6 10 #x08)                   ; R6 = sem_hdl
  (b76-emit-wait1-inf 6)
  (b76-emit-save-res 22 0)
  (b76-emit-trace 30)
  (b76-svc #x09)

  ;; 3B: T_SEM2 (prio #x26: Wait1(sem, -1) -> trace 32 -> ExitThread)
  (b76-org +b76-fn-sem2+)
  (b76-emit-prologue)
  (b76-ldr 6 10 #x08)                   ; R6 = sem_hdl
  (b76-emit-wait1-inf 6)
  (b76-emit-save-res 25 0)
  (b76-emit-trace 32)
  (b76-svc #x09)

  ;; 4A: T_EV_ANY (prio #x24: WaitSynchronizationN(ev_arr, 2, wait_all=0, -1) -> trace 40 -> ExitThread)
  (b76-org +b76-fn-ev-any+)
  (b76-emit-prologue)
  (b76-mvn-imm 0 0)                     ; R0 = timeout_lo (-1)
  (b76-add-imm 1 10 #x20)               ; R1 = &ev_arr[0]
  (b76-mov-imm 2 2)                     ; R2 = count (2)
  (b76-mov-imm 3 0)                     ; R3 = wait_all (0 = any)
  (b76-mvn-imm 4 0)                     ; R4 = timeout_hi (-1)
  (b76-svc #x25)                        ; WaitSynchronizationN
  (b76-emit-save-res 30 0)
  (b76-emit-save-res 31 1)              ; expected index 1 (ev_sticky)
  (b76-emit-trace 40)
  (b76-svc #x09)

  ;; 4B: T_EV_ALL (prio #x26: WaitSynchronizationN(ev_arr, 2, wait_all=1, -1) -> trace 42 -> ExitThread)
  (b76-org +b76-fn-ev-all+)
  (b76-emit-prologue)
  (b76-mvn-imm 0 0)                     ; R0 = timeout_lo (-1)
  (b76-add-imm 1 10 #x20)               ; R1 = &ev_arr[0]
  (b76-mov-imm 2 2)                     ; R2 = count (2)
  (b76-mov-imm 3 1)                     ; R3 = wait_all (1 = all)
  (b76-mvn-imm 4 0)                     ; R4 = timeout_hi (-1)
  (b76-svc #x25)                        ; WaitSynchronizationN
  (b76-emit-save-res 32 0)
  (b76-emit-save-res 33 1)              ; expected index 0
  (b76-emit-trace 42)
  (b76-svc #x09)

  ;; 6A: T_ARB1 (prio #x24: ArbitrateAddress(arb, &arb_word, DEC_AND_WAIT=2, 5) -> trace 61 -> ExitThread)
  (b76-org +b76-fn-arb1+)
  (b76-emit-prologue)
  (b76-ldr 0 10 #x18)                   ; R0 = arb_hdl
  (b76-add-imm 1 10 #x1C)               ; R1 = &arb_word
  (b76-mov-imm 2 2)                     ; R2 = DECREMENT_AND_WAIT_IF_LESS_THAN
  (b76-mov-imm 3 5)                     ; R3 = 5
  (b76-mov-imm 4 0)
  (b76-mov-imm 5 0)
  (b76-svc #x22)
  (b76-emit-save-res 45 0)
  (b76-emit-trace 61)
  (b76-svc #x09)

  ;; 6B: T_ARB2 (prio #x26: ArbitrateAddress(arb, &arb_word, DEC_AND_WAIT=2, 5) -> trace 63 -> ExitThread)
  (b76-org +b76-fn-arb2+)
  (b76-emit-prologue)
  (b76-ldr 0 10 #x18)                   ; R0 = arb_hdl
  (b76-add-imm 1 10 #x1C)               ; R1 = &arb_word
  (b76-mov-imm 2 2)                     ; R2 = DECREMENT_AND_WAIT_IF_LESS_THAN
  (b76-mov-imm 3 5)                     ; R3 = 5
  (b76-mov-imm 4 0)
  (b76-mov-imm 5 0)
  (b76-svc #x22)
  (b76-emit-save-res 46 0)
  (b76-emit-trace 63)
  (b76-svc #x09)
  nil)

;;; ---- Main Thread Program -----------------------------------------------------------------------

(defun b76-build-main ()
  (b76-org +b76-code-base+)
  (b76-emit-prologue)

  ;; --- Part 1: Preemption, Priority, Join, Equal-Priority Yield ---
  (b76-emit-create-thread #x20 +b76-fn-preempt+ #x0801E000)
  (b76-emit-save-res 2 0)               ; CreateThread result
  (b76-mov-reg 6 1)                     ; R6 = T_PREEMPT handle
  (b76-emit-trace 2)
  (b76-emit-wait1-inf 6)                ; Join T_PREEMPT
  (b76-emit-save-res 4 0)
  (b76-emit-trace 4)
  (b76-emit-close-r 6)

  (b76-emit-create-thread #x30 +b76-fn-yield+ #x0801D000)
  (b76-mov-reg 6 1)                     ; R6 = T_YIELD handle (equal prio: Main keeps CPU)
  (b76-emit-trace 10)
  (b76-mov-imm 0 0)
  (b76-mov-imm 1 0)
  (b76-svc #x0A)                        ; SleepThread(0): yields to T_YIELD
  (b76-emit-save-res 5 0)
  (b76-emit-trace 12)
  (b76-mov-imm 0 0)
  (b76-mov-imm 1 0)
  (b76-svc #x0A)                        ; SleepThread(0): yields to T_YIELD (which exits)
  (b76-emit-wait1-zero 6)               ; Join dead T_YIELD immediately
  (b76-emit-save-res 7 0)
  (b76-emit-close-r 6)

  ;; --- Part 2: Mutex Contention, Recursive Lock & Abandonment Handoff ---
  (b76-mov-imm 1 1)                     ; locked = 1
  (b76-svc #x13)                        ; CreateMutex
  (b76-emit-save-res 8 0)
  (b76-str 1 10 #x04)                   ; state->mtx_hdl = R1
  (b76-mov-reg 6 1)
  (b76-emit-wait1-zero 6)               ; Recursive lock (count 1 -> 2)
  (b76-emit-save-res 9 0)
  (b76-emit-create-thread #x22 +b76-fn-mtx-hi+ #x0801C000)
  (b76-emit-close-r 1)
  (b76-emit-create-thread #x28 +b76-fn-mtx-lo+ #x0801B000)
  (b76-emit-close-r 1)
  (b76-mov-reg 0 6)
  (b76-svc #x14)                        ; First ReleaseMutex (count 2 -> 1, no wakeup)
  (b76-emit-save-res 11 0)
  (b76-emit-trace 20)
  (b76-mov-reg 0 6)
  (b76-svc #x14)                        ; Second ReleaseMutex (count 1 -> 0, wakes T_MTX_HI -> T_MTX_LO)
  (b76-emit-save-res 15 0)
  (b76-emit-trace 23)
  (b76-emit-close-r 6)

  ;; --- Part 3: Semaphore Bounds, Blocking & Priority Wakeup ---
  (b76-mov-imm 1 2)
  (b76-mov-imm 2 1)
  (b76-svc #x15)                        ; CreateSemaphore(2, 1) -> +r-out-of-range+
  (b76-emit-save-res 16 0)
  (b76-mov-imm 1 0)
  (b76-mov-imm 2 0)
  (b76-svc #x15)                        ; CreateSemaphore(0, 0) -> +r-out-of-range+
  (b76-emit-save-res 17 0)
  (b76-mov-imm 1 1)
  (b76-mov-imm 2 3)
  (b76-svc #x15)                        ; CreateSemaphore(1, 3) -> +ok+
  (b76-emit-save-res 18 0)
  (b76-str 1 10 #x08)                   ; state->sem_hdl
  (b76-mov-reg 6 1)
  (b76-emit-wait1-zero 6)               ; count 1 -> 0 (+ok+)
  (b76-emit-save-res 19 0)
  (b76-emit-wait1-zero 6)               ; count 0 -> +r-timed-out+
  (b76-emit-save-res 20 0)
  (b76-emit-create-thread #x24 +b76-fn-sem1+ #x0801A000)
  (b76-emit-close-r 1)
  (b76-emit-create-thread #x26 +b76-fn-sem2+ #x08019000)
  (b76-emit-close-r 1)
  (b76-mov-reg 1 6)
  (b76-mov-imm 2 4)
  (b76-svc #x16)                        ; ReleaseSemaphore(sem, 4) -> +r-out-of-range+
  (b76-emit-save-res 21 0)
  (b76-mov-reg 1 6)
  (b76-mov-imm 2 1)
  (b76-svc #x16)                        ; ReleaseSemaphore(sem, 1) -> wakes T_SEM1
  (b76-emit-save-res 23 0)
  (b76-emit-save-res 24 1)              ; prev count = 0
  (b76-emit-trace 31)
  (b76-mov-reg 1 6)
  (b76-mov-imm 2 2)
  (b76-svc #x16)                        ; ReleaseSemaphore(sem, 2) -> wakes T_SEM2, leaves 1
  (b76-emit-save-res 26 0)
  (b76-emit-save-res 27 1)              ; prev count = 0
  (b76-emit-wait1-zero 6)               ; take remaining 1 -> +ok+
  (b76-emit-save-res 28 0)
  (b76-emit-wait1-zero 6)               ; now 0 -> +r-timed-out+
  (b76-emit-save-res 29 0)
  (b76-emit-trace 33)
  (b76-emit-close-r 6)

  ;; --- Part 4: One-Shot vs Sticky Event & WaitSynchronizationN ---
  (b76-mov-imm 1 0)                     ; reset = 0 (one-shot)
  (b76-svc #x17)                        ; CreateEvent
  (b76-str 1 10 #x0C)
  (b76-str 1 10 #x20)                   ; ev_arr[0] = ev_oneshot
  (b76-mov-reg 6 1)                     ; R6 = ev_oneshot
  (b76-mov-imm 1 1)                     ; reset = 1 (sticky)
  (b76-svc #x17)                        ; CreateEvent
  (b76-str 1 10 #x10)
  (b76-str 1 10 #x24)                   ; ev_arr[1] = ev_sticky
  (b76-mov-reg 7 1)                     ; R7 = ev_sticky
  (b76-emit-create-thread #x24 +b76-fn-ev-any+ #x08018000)
  (b76-emit-close-r 1)
  (b76-emit-create-thread #x26 +b76-fn-ev-all+ #x08017000)
  (b76-emit-close-r 1)
  (b76-mov-reg 0 7)
  (b76-svc #x18)                        ; SignalEvent(ev_sticky) -> wakes T_EV_ANY only
  (b76-emit-trace 41)
  (b76-mov-reg 0 6)
  (b76-svc #x18)                        ; SignalEvent(ev_oneshot) -> wakes T_EV_ALL
  (b76-emit-wait1-zero 6)               ; ev_oneshot auto-cleared -> +r-timed-out+
  (b76-emit-save-res 34 0)
  (b76-emit-wait1-zero 7)               ; ev_sticky stays signaled -> +ok+
  (b76-emit-save-res 35 0)
  (b76-mov-reg 0 7)
  (b76-svc #x19)                        ; ClearEvent(ev_sticky)
  (b76-emit-wait1-zero 7)               ; ev_sticky now cleared -> +r-timed-out+
  (b76-emit-save-res 36 0)
  (b76-emit-trace 43)
  (b76-emit-close-r 6)
  (b76-emit-close-r 7)

  ;; --- Part 5: Timer Set/Cancel/Expiry/Clear & Timed SleepThread ---
  (b76-mov-imm 1 1)                     ; reset = 1 (sticky)
  (b76-svc #x1A)                        ; CreateTimer
  (b76-str 1 10 #x14)
  (b76-mov-reg 6 1)                     ; R6 = tmr_hdl
  (b76-mov-reg 0 6)
  (b76-mov-imm 1 0)                     ; interval_lo = 0
  (b76-mov32 2 10000)                   ; initial_lo = 10000 ns
  (b76-mov-imm 3 0)                     ; initial_hi = 0
  (b76-mov-imm 4 0)                     ; interval_hi = 0
  (b76-svc #x1B)                        ; SetTimer
  (b76-mov-reg 0 6)
  (b76-svc #x1C)                        ; CancelTimer
  (b76-emit-wait1-zero 6)               ; Not signaled -> +r-timed-out+
  (b76-emit-save-res 37 0)
  (b76-mov-reg 0 6)
  (b76-mov-imm 1 0)
  (b76-mov32 2 10000)
  (b76-mov-imm 3 0)
  (b76-mov-imm 4 0)
  (b76-svc #x1B)                        ; SetTimer(10000 ns, 0)
  (b76-emit-wait1-inf 6)                ; Block until timer fires -> +ok+
  (b76-emit-save-res 38 0)
  (b76-emit-wait1-zero 6)               ; Sticky -> still +ok+
  (b76-emit-save-res 39 0)
  (b76-mov-reg 0 6)
  (b76-svc #x1D)                        ; ClearTimer
  (b76-emit-wait1-zero 6)               ; Cleared -> +r-timed-out+
  (b76-emit-save-res 40 0)
  (b76-mov32 0 5000)                    ; SleepThread(5000 ns)
  (b76-mov-imm 1 0)
  (b76-svc #x0A)
  (b76-emit-save-res 41 0)
  (b76-emit-trace 50)
  (b76-emit-close-r 6)

  ;; --- Part 6: Address Arbiter Wait / Decrement / Timeout=0 / Signal ---
  (b76-mov-imm 0 1)
  (b76-str 0 10 #x1C)                   ; arb_word = 1
  (b76-svc #x21)                        ; CreateAddressArbiter -> R1 = arb_hdl
  (b76-str 1 10 #x18)
  (b76-mov-reg 6 1)                     ; R6 = arb_hdl
  (b76-mov-reg 0 6)
  (b76-add-imm 1 10 #x1C)
  (b76-mov-imm 2 3)                     ; WAIT_IF_LESS_THAN_TIMEOUT
  (b76-mov-imm 3 5)                     ; 1 < 5
  (b76-mov-imm 4 0)                     ; timeout = 0 -> immediate +r-timed-out+
  (b76-mov-imm 5 0)
  (b76-svc #x22)
  (b76-emit-save-res 42 0)
  (b76-mov-reg 0 6)
  (b76-add-imm 1 10 #x1C)
  (b76-mov-imm 2 1)                     ; WAIT_IF_LESS_THAN
  (b76-mov-imm 3 1)                     ; 1 < 1 is false -> +ok+ immediately
  (b76-mov-imm 4 0)
  (b76-mov-imm 5 0)
  (b76-svc #x22)
  (b76-emit-save-res 43 0)
  (b76-emit-create-thread #x24 +b76-fn-arb1+ #x08016000)
  (b76-emit-close-r 1)
  (b76-emit-create-thread #x26 +b76-fn-arb2+ #x08015000)
  (b76-emit-close-r 1)
  (b76-ldr 0 10 #x1C)                   ; arb_word after two decrements: 1 -> 0 -> -1 (#xFFFFFFFF)
  (b76-emit-save-res 44 0)
  (b76-emit-trace 60)
  (b76-mov-reg 0 6)
  (b76-add-imm 1 10 #x1C)
  (b76-mov-imm 2 0)                     ; SIGNAL
  (b76-mov-imm 3 1)                     ; wake 1 (T_ARB1)
  (b76-mov-imm 4 0)
  (b76-mov-imm 5 0)
  (b76-svc #x22)
  (b76-emit-trace 62)
  (b76-mov-reg 0 6)
  (b76-add-imm 1 10 #x1C)
  (b76-mov-imm 2 0)                     ; SIGNAL
  (b76-mvn-imm 3 0)                     ; wake all (-1 -> T_ARB2)
  (b76-mov-imm 4 0)
  (b76-mov-imm 5 0)
  (b76-svc #x22)
  (b76-emit-save-res 47 0)
  (b76-emit-close-r 6)
  (b76-svc #x03)                        ; ExitProcess
  nil)

;;; ---- Verification & Entry Point ----------------------------------------------------------------

(defun b76-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b76-fail* (+ *b76-fail* 1)))
  nil)

(defun b76-res (slot)
  (declare (type u32 slot))
  (rd32 (+ +b76-res-base+ (* slot 4))))

(defun b76-tr (idx)
  (declare (type u32 idx))
  (rd32 (+ +b76-trace+ (* idx 4))))

(defun run-hle-kernel-sync-threads-batch76 ()
  (setq *b76-fail* 0 *fmt-verbose* 0 *main-prio* #x30)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  (ctr-map +b76-code-base+ #x10000 +ms-static+ (logior +perm-r+ +perm-x+))
  (ctr-map +b76-state+ #x20000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (host-mem-zero +b76-state+ #x4000)
  (b76-build-workers)
  (b76-build-main)
  (ctr-start +b76-code-base+ #x0801F000)
  (let ((rc (cpu-run 200000000)))
    (declare (type u32 rc))
    ;; Execution health
    (b76-check 1 rc +cpu-stop+)
    (b76-check 2 *cpu-faulted* 0)
    (b76-check 3 (wrap 32 *exit-code*) 0)
    (b76-check 4 (if (> *ticks* 3500) 1 0) 1)
    (b76-check 5 *threads-made* 11)
    ;; Part 1 results: preemption, priority, join, yield
    (b76-check 10 (b76-res 0) +ok+)
    (b76-check 11 (b76-res 1) #x20)
    (b76-check 12 (b76-res 2) +ok+)
    (b76-check 13 (b76-res 3) +ok+)
    (b76-check 14 (b76-res 4) +ok+)
    (b76-check 15 (b76-res 5) +ok+)
    (b76-check 16 (b76-res 6) +ok+)
    (b76-check 17 (b76-res 7) +ok+)
    ;; Part 2 results: mutex recursive lock, non-owner refusal, abandonment handoff
    (b76-check 20 (b76-res 8) +ok+)
    (b76-check 21 (b76-res 9) +ok+)
    (b76-check 22 (b76-res 10) #xD8E0041F)
    (b76-check 23 (b76-res 11) +ok+)
    (b76-check 24 (b76-res 12) +ok+)
    (b76-check 25 (b76-res 13) +ok+)
    (b76-check 26 (b76-res 14) +ok+)
    (b76-check 27 (b76-res 15) +ok+)
    ;; Part 3 results: semaphore bounds, count, priority wakeup
    (b76-check 30 (b76-res 16) +r-out-of-range+)
    (b76-check 31 (b76-res 17) +r-out-of-range+)
    (b76-check 32 (b76-res 18) +ok+)
    (b76-check 33 (b76-res 19) +ok+)
    (b76-check 34 (b76-res 20) +r-timed-out+)
    (b76-check 35 (b76-res 21) +r-out-of-range+)
    (b76-check 36 (b76-res 22) +ok+)
    (b76-check 37 (b76-res 23) +ok+)
    (b76-check 38 (b76-res 24) 0)
    (b76-check 39 (b76-res 25) +ok+)
    (b76-check 40 (b76-res 26) +ok+)
    (b76-check 41 (b76-res 27) 0)
    (b76-check 42 (b76-res 28) +ok+)
    (b76-check 43 (b76-res 29) +r-timed-out+)
    ;; Part 4 results: one-shot vs sticky event & WaitSynchronizationN
    (b76-check 50 (b76-res 30) +ok+)
    (b76-check 51 (b76-res 31) 1)
    (b76-check 52 (b76-res 32) +ok+)
    (b76-check 53 (b76-res 33) 0)
    (b76-check 54 (b76-res 34) +r-timed-out+)
    (b76-check 55 (b76-res 35) +ok+)
    (b76-check 56 (b76-res 36) +r-timed-out+)
    ;; Part 5 results: timer cancel, expiry, sticky, clear, timed sleep
    (b76-check 60 (b76-res 37) +r-timed-out+)
    (b76-check 61 (b76-res 38) +ok+)
    (b76-check 62 (b76-res 39) +ok+)
    (b76-check 63 (b76-res 40) +r-timed-out+)
    (b76-check 64 (b76-res 41) +ok+)
    ;; Part 6 results: address arbiter
    (b76-check 70 (b76-res 42) +r-timed-out+)
    (b76-check 71 (b76-res 43) +ok+)
    (b76-check 72 (b76-res 44) #xFFFFFFFF)
    (b76-check 73 (b76-res 45) +ok+)
    (b76-check 74 (b76-res 46) +ok+)
    (b76-check 75 (b76-res 47) +ok+)
    ;; Exact 25-step live execution trace ordering across all 11 threads
    (b76-check 80 (rd32 +b76-state+) 25)
    (b76-check 81 (b76-tr 0) 1)
    (b76-check 82 (b76-tr 1) 2)
    (b76-check 83 (b76-tr 2) 3)
    (b76-check 84 (b76-tr 3) 4)
    (b76-check 85 (b76-tr 4) 10)
    (b76-check 86 (b76-tr 5) 11)
    (b76-check 87 (b76-tr 6) 12)
    (b76-check 88 (b76-tr 7) 13)
    (b76-check 89 (b76-tr 8) 20)
    (b76-check 90 (b76-tr 9) 21)
    (b76-check 91 (b76-tr 10) 22)
    (b76-check 92 (b76-tr 11) 23)
    (b76-check 93 (b76-tr 12) 30)
    (b76-check 94 (b76-tr 13) 31)
    (b76-check 95 (b76-tr 14) 32)
    (b76-check 96 (b76-tr 15) 33)
    (b76-check 97 (b76-tr 16) 40)
    (b76-check 98 (b76-tr 17) 41)
    (b76-check 99 (b76-tr 18) 42)
    (b76-check 100 (b76-tr 19) 43)
    (b76-check 101 (b76-tr 20) 50)
    (b76-check 102 (b76-tr 21) 60)
    (b76-check 103 (b76-tr 22) 61)
    (b76-check 104 (b76-tr 23) 62)
    (b76-check 105 (b76-tr 24) 63)
    ;; Zero stand-ins, zero unknown SVCs, zero unknown IPCs
    (b76-check 110 *srv-standins* 0)
    (b76-check 111 *svc-unknown* 0)
    (b76-check 112 *ipc-unknown-count* 0))
  (say 0 "ctr_hle_kernel_sync_threads_batch76: " (udec *b76-fail*) " failures")
  (if (= *b76-fail* 0) 0 1))

(unless (= (run-hle-kernel-sync-threads-batch76) 0)
  (error "ctr_hle_kernel_sync_threads_batch76 failed"))
