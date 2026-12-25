;;;; light.lisp - os_light: nn::os's LightEvent, LightSemaphore and LightMessageQueue.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/os_sync.c ([SCARLETNX]).
;;;;
;;;; A light object's threads wait on a word of three states (the SDK's
;;;; LightWaiter): 0 nobody waits, 1 threads wait, 2 signaled. A waiter
;;;; sets 1 and waits while the word is 1, as svcWaitForAddress with
;;;; WaitIfEqual does; a signal sets 2 when nobody waits, else wakes all
;;;; (SignalAndIncrementIfEqual) or one (SignalAndModifyByWaitingCountIfEqual)
;;;; through the kernel's address arbiter (addr-signal), with no SVC. So a
;;;; function of theirs that a module does not export, or that is not
;;;; hooked, works with the same words.
;;;;
;;;;   * LightEventType: its layout is the module's SDK's (the table's two
;;;;     variants: before 13, the waiter word first; from 13, the flags
;;;;     first). An SDK before 13 clears the whole object at its Initialize.
;;;;   * LightSemaphoreType: its count at 4, its spinlock at 0x10, the
;;;;     waiter word at 0x18.
;;;;   * LightMessageQueueType: its buffer of 64-bit messages at 0, their
;;;;     room at 8, how many it holds at 0xC, the first's index at 0x10, its
;;;;     spinlock at 0x18, the waiter words of room at 0x20 (senders wait)
;;;;     and of messages at 0x28.
;;;;
;;;; A spinlock is taken as the SDK takes it, less its preemption counter in
;;;; TLS, which only the console's scheduler reads. One that the SDK's own
;;;; code holds (a thread preempted in a function not hooked) makes the call
;;;; start again after the other threads' turn (hook-retry). A waiter word
;;;; with another value is the SDK's abort: the function's own code runs.

(in-package :os.horizon.nn)

(defconstant lw-signaled 2)

;; (lw-wait cpu a): the thread waits on the waiter word at A while nobody
;; signals it -> 1 when it waits (it runs the body again when woken), 2
;; when the word changed before the wait, 0 when it is signaled already
(defun lw-wait (cpu a)
  (declare (type a64 cpu) (type (unsigned-byte 64) a))
  (let ((r 3))
    (declare (type (unsigned-byte 32) r))
    (loop while (= r 3)
          do (let ((v (wr32 a)))
               (declare (type (unsigned-byte 32) v))
               (cond ((= v lw-signaled) (setq r 0))
                     ((> v 1) (hook-original cpu) (setq r 1))
                     ((and (= v 0) (not (word-cas a 0 1))))
                     ((/= (wr32 a) 1) (setq r 2))                    ; WaitIfEqual: InvalidState
                     (t (hook-block-resume cpu wait-addr a 0) (setq r 1)))))
    r))

(defun lw-signal (cpu a all)
  "the waiter word at A signaled: every waiter woken (ALL 1) or one"
  (declare (type a64 cpu) (type (unsigned-byte 64) a) (type (unsigned-byte 32) all))
  (let ((done nil))
    (loop until done
          do (let ((v (wr32 a)))
               (declare (type (unsigned-byte 32) v))
               (cond ((= v lw-signaled) (setq done t))
                     ((= v 0) (setq done (word-cas a 0 lw-signaled)))
                     ((/= v 1) (hook-original cpu) (setq done t))
                     (t (setq done (/= (addr-signal a (if (= all 1) 1 2) 1 (if (= all 1) -1 1))
                                       rc-invalid-state))))))
    nil))

(defun lw-clear (a)
  (declare (type (unsigned-byte 64) a))
  (word-cas a lw-signaled 0)
  nil)

;;; ---- LightEventType ----------------------------------------------------------------------------------------------

(defun light-event-init (e waiter auto-clear initialized signaled mode)
  (declare (type (unsigned-byte 64) e waiter auto-clear initialized) (type (unsigned-byte 32) signaled mode))
  (ww8 (+ e auto-clear) (if (= mode 1) 1 0))
  (ww8 (+ e initialized) 1)
  (ww32 (+ e waiter) (if (= signaled 1) lw-signaled 0))
  nil)

(defhook os-light-event-init "_ZN2nn2os20InitializeLightEventEPNS0_14LightEventTypeEbNS0_14EventClearModeE"
  :family os-light :ret :void :args ((e :addr) (signaled :bool) (mode :u32))
  :key :sdk :lo #x0D0300 :hi #xFFFFFFFF :layouts ((nn-os-light-event-type 1))
  (light-event-init e (field nn-os-light-event-type waiter) (field nn-os-light-event-type auto-clear)
                    (field nn-os-light-event-type initialized) signaled mode))

(defhook os-light-event-init-old "_ZN2nn2os20InitializeLightEventEPNS0_14LightEventTypeEbNS0_14EventClearModeE"
  :family os-light :ret :void :args ((e :addr) (signaled :bool) (mode :u32))
  :key :sdk :lo #x000000 :hi #x0C0302 :layouts ((nn-os-light-event-type 0))
  (dotimes (i (struct-size nn-os-light-event-type)) (ww8 (+ e i) 0))
  (light-event-init e (field nn-os-light-event-type waiter) (field nn-os-light-event-type auto-clear)
                    (field nn-os-light-event-type initialized) signaled mode))

(defhook os-light-event-signal "_ZN2nn2os16SignalLightEventEPNS0_14LightEventTypeE"
  :family os-light :ret :void :args ((e :addr))
  :key :sdk :lo #x000000 :hi #x0C0302 :layouts ((nn-os-light-event-type 0))
  (lw-signal cpu (+ e (field nn-os-light-event-type waiter))
             (if (= (wr8 (+ e (field nn-os-light-event-type auto-clear))) 0) 1 0)))

(defhook os-light-event-signal "_ZN2nn2os16SignalLightEventEPNS0_14LightEventTypeE"
  :family os-light :ret :void :args ((e :addr))
  :key :sdk :lo #x0D0300 :hi #xFFFFFFFF :layouts ((nn-os-light-event-type 1)))

(defhook os-light-event-clear "_ZN2nn2os15ClearLightEventEPNS0_14LightEventTypeE"
  :family os-light :ret :void :args ((e :addr))
  :key :sdk :lo #x000000 :hi #x0C0302 :layouts ((nn-os-light-event-type 0))
  (lw-clear (+ e (field nn-os-light-event-type waiter))))

(defhook os-light-event-clear "_ZN2nn2os15ClearLightEventEPNS0_14LightEventTypeE"
  :family os-light :ret :void :args ((e :addr))
  :key :sdk :lo #x0D0300 :hi #xFFFFFFFF :layouts ((nn-os-light-event-type 1)))

;; a manual one: a wake, or the word found changed, ends it; an automatic
;; one takes the signal: the word's signaled state cleared, or the wake of
;; this thread, which SignalAndModifyByWaitingCountIfEqual handed it
(defhook os-light-event-wait "_ZN2nn2os14WaitLightEventEPNS0_14LightEventTypeE"
  :family os-light :ret :void :args ((e :addr))
  :key :sdk :lo #x000000 :hi #x0C0302 :layouts ((nn-os-light-event-type 0))
  (let ((a (+ e (field nn-os-light-event-type waiter))))
    (declare (type (unsigned-byte 64) a))
    (cond ((hook-resumed))
          ((= (wr8 (+ e (field nn-os-light-event-type auto-clear))) 0) (lw-wait cpu a))
          (t (loop (when (word-cas a lw-signaled 0) (return))
                   (when (= (lw-wait cpu a) 1) (return)))))))

(defhook os-light-event-wait "_ZN2nn2os14WaitLightEventEPNS0_14LightEventTypeE"
  :family os-light :ret :void :args ((e :addr))
  :key :sdk :lo #x0D0300 :hi #xFFFFFFFF :layouts ((nn-os-light-event-type 1)))

(defhook os-light-event-try-wait "_ZN2nn2os17TryWaitLightEventEPNS0_14LightEventTypeE"
  :family os-light :ret :bool :args ((e :addr))
  :key :sdk :lo #x000000 :hi #x0C0302 :layouts ((nn-os-light-event-type 0))
  (let ((a (+ e (field nn-os-light-event-type waiter))))
    (declare (type (unsigned-byte 64) a))
    (cond ((/= (wr8 (+ e (field nn-os-light-event-type auto-clear))) 0) (if (word-cas a lw-signaled 0) 1 0))
          ((= (wr32 a) lw-signaled) 1)
          (t 0))))

(defhook os-light-event-try-wait "_ZN2nn2os17TryWaitLightEventEPNS0_14LightEventTypeE"
  :family os-light :ret :bool :args ((e :addr))
  :key :sdk :lo #x0D0300 :hi #xFFFFFFFF :layouts ((nn-os-light-event-type 1)))

;;; ---- LightSemaphoreType -------------------------------------------------------------------------------------------

(defun sem-take (s clear)
  "one taken from the semaphore at S -> 1; 0 when its count has none (the
   waiter word's signal cleared, with CLEAR 1); 2 when its spinlock is held"
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) clear))
  (if (not (word-cas (+ s #x10) 0 1))
      2
      (let ((n (sext 32 (wr32 (+ s 4)))))
        (declare (type (signed-byte 32) n))
        (if (> n 0)
            (ww32 (+ s 4) (wrap 32 (- n 1)))
            (when (= clear 1) (lw-clear (+ s #x18))))
        (ww32 (+ s #x10) 0)
        (if (> n 0) 1 0))))

(defhook os-light-sem-acquire "_ZN2nn2os21AcquireLightSemaphoreEPNS0_18LightSemaphoreTypeE"
  :family os-light :ret :void :args ((s :addr))
  (let ((done nil))
    (loop until done
          do (let ((r (sem-take s 1)))
               (declare (type (unsigned-byte 32) r))
               (cond ((= r 1) (setq done t))
                     ((= r 2) (hook-retry cpu) (setq done t))
                     ((= (lw-wait cpu (+ s #x18)) 1) (setq done t)))))))

(defhook os-light-sem-try-acquire "_ZN2nn2os24TryAcquireLightSemaphoreEPNS0_18LightSemaphoreTypeE"
  :family os-light :ret :bool :args ((s :addr))
  (let ((r (sem-take s 0)))
    (declare (type (unsigned-byte 32) r))
    (when (= r 2) (hook-retry cpu))
    (if (= r 1) 1 0)))

(defun sem-release (cpu s k)
  (declare (type a64 cpu) (type (unsigned-byte 64) s) (type (signed-byte 32) k))
  (if (not (word-cas (+ s #x10) 0 1))
      (hook-retry cpu)
      (progn (ww32 (+ s 4) (wrap 32 (+ (wr32 (+ s 4)) k)))
             (ww32 (+ s #x10) 0)
             (lw-signal cpu (+ s #x18) 1)))
  nil)

(defhook os-light-sem-release "_ZN2nn2os21ReleaseLightSemaphoreEPNS0_18LightSemaphoreTypeE"
  :family os-light :ret :void :args ((s :addr))
  (sem-release cpu s 1))
(defhook os-light-sem-release-n "_ZN2nn2os21ReleaseLightSemaphoreEPNS0_18LightSemaphoreTypeEi"
  :family os-light :ret :void :args ((s :addr) (count :i32))
  (sem-release cpu s count))

;;; ---- LightMessageQueueType ----------------------------------------------------------------------------------------

(defun lmq-take (cpu out q)
  "the first message of the queue at Q to OUT -> 1; 0 when it has none (the
   waiter word of messages cleared); 2 when its spinlock is held"
  (declare (type a64 cpu) (type (unsigned-byte 64) out q))
  (if (not (word-cas (+ q #x18) 0 1))
      2
      (let ((n (wr32 (+ q #xC))))
        (declare (type (unsigned-byte 32) n))
        (if (= n 0)
            (lw-clear (+ q #x28))
            (let* ((cap (wr32 (+ q 8))) (head (wr32 (+ q #x10))) (next (+ head 1)))
              (declare (type (unsigned-byte 32) cap head next))
              (ww64 out (wr64 (+ (wr64 q) (* head 8))))
              (ww32 (+ q #xC) (- n 1))
              (ww32 (+ q #x10) (if (>= next cap) (- next cap) next))))
        (ww32 (+ q #x18) 0)
        (if (= n 0) 0 (progn (lw-signal cpu (+ q #x20) 1) 1)))))

(defhook os-lmq-receive "_ZN2nn2os24ReceiveLightMessageQueueEPmPNS0_21LightMessageQueueTypeE"
  :family os-light :ret :void :args ((out :addr) (q :addr))
  (let ((done nil))
    (loop until done
          do (let ((r (lmq-take cpu out q)))
               (declare (type (unsigned-byte 32) r))
               (cond ((= r 1) (setq done t))
                     ((= r 2) (hook-retry cpu) (setq done t))
                     ((= (lw-wait cpu (+ q #x28)) 1) (setq done t)))))))

(defhook os-lmq-try-receive "_ZN2nn2os27TryReceiveLightMessageQueueEPmPNS0_21LightMessageQueueTypeE"
  :family os-light :ret :bool :args ((out :addr) (q :addr))
  (let ((r (lmq-take cpu out q)))
    (declare (type (unsigned-byte 32) r))
    (when (= r 2) (hook-retry cpu))
    (if (= r 1) 1 0)))

(defhook os-lmq-try-send "_ZN2nn2os24TrySendLightMessageQueueEPNS0_21LightMessageQueueTypeEm"
  :family os-light :ret :bool :args ((q :addr) (msg :u64))
  (if (not (word-cas (+ q #x18) 0 1))
      (progn (hook-retry cpu) 0)
      (let* ((cap (wr32 (+ q 8))) (n (wr32 (+ q #xC))) (room (< (sext 32 n) (sext 32 cap))))
        (declare (type (unsigned-byte 32) cap n))
        (when room
          (let ((at (+ (wr32 (+ q #x10)) n)))
            (declare (type (unsigned-byte 32) at))
            (when (>= at cap) (setq at (- at cap)))
            (ww64 (+ (wr64 q) (* at 8)) msg)
            (ww32 (+ q #xC) (+ n 1))))
        (ww32 (+ q #x18) 0)
        (if room (progn (lw-signal cpu (+ q #x28) 1) 1) 0))))
