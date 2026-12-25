;;;; nnlightver.lisp - nn::os::LightEventType SDK version selection across pre-6.5.0, 6.5.0..12.3.1, gap, and >= 13.3.0.
(in-package :os.horizon.nn)

(defun check-eq (what got want)
  (format t "~A: ~:[FAIL (~S /= ~S)~;ok~]~%" what (equal got want) got want))

(defparameter *light-syms*
  '("_ZN2nn2os20InitializeLightEventEPNS0_14LightEventTypeEbNS0_14EventClearModeE"
    "_ZN2nn2os16SignalLightEventEPNS0_14LightEventTypeE"
    "_ZN2nn2os15ClearLightEventEPNS0_14LightEventTypeE"
    "_ZN2nn2os14WaitLightEventEPNS0_14LightEventTypeE"
    "_ZN2nn2os17TryWaitLightEventEPNS0_14LightEventTypeE"))

(defun select-for-sdk (sym sdk)
  (setf (aref *hook-mod-sdk* 0) sdk)
  (let ((first (hook-find (hook-fnv sym) (length sym))))
    (if (< first 0) -2 (hook-select first 0))))

(defun all-match-p (sdk)
  (every (lambda (s) (>= (select-for-sdk s sdk) 0)) *light-syms*))

(defun none-match-p (sdk)
  (every (lambda (s) (= (select-for-sdk s sdk) -1)) *light-syms*))

(defun same-entries-p (sdk-a sdk-b)
  (every (lambda (s) (= (select-for-sdk s sdk-a) (select-for-sdk s sdk-b))) *light-syms*))

(kernel-reset)
(os.horizon.kernel::vm-reset)
(os.horizon.kernel::vm-change #x10000000 #x1000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rw
                              os.horizon.kernel::ma-all 0)
(hook-install)

;; Version range coverage: unknown (0) stays unhooked, pre-6.5.0 matches layout 0,
;; 12.3.2..13.2.x gap stays unhooked, >= 13.3.0 matches layout 1.
(check-eq "unknown SDK 0.0.0 unhooked" (none-match-p #x000000) t)
(check-eq "SDK 1.0.0 matches all 5 LightEvent hooks" (all-match-p #x010000) t)
(check-eq "SDK 3.5.0 matches all 5 LightEvent hooks" (all-match-p #x030500) t)
(check-eq "SDK 4.4.0 matches all 5 LightEvent hooks" (all-match-p #x040400) t)
(check-eq "SDK 3.5.0 uses same layout 0 entries as 6.5.0" (same-entries-p #x030500 #x060500) t)
(check-eq "SDK 12.3.1 matches layout 0" (same-entries-p #x0C0301 #x060500) t)
(check-eq "SDK 12.3.2 gap unhooked" (none-match-p #x0C0302) t)
(check-eq "SDK 13.2.0 gap unhooked" (none-match-p #x0D0200) t)
(check-eq "SDK 13.3.0 matches all 5 LightEvent hooks" (all-match-p #x0D0300) t)
(check-eq "SDK 13.3.0 uses distinct layout 1 entries from 3.5.0"
          (not (same-entries-p #x030500 #x0D0300)) t)

;; Exercise layout 0 init/signal/try-wait/clear via hook-dispatch for SDK 3.5.0.
(let* ((ev #x10000100)
       (cpu (aref *k-cpu* 0))
       (e-init (select-for-sdk (nth 0 *light-syms*) #x030500))
       (e-sig  (select-for-sdk (nth 1 *light-syms*) #x030500))
       (e-clr  (select-for-sdk (nth 2 *light-syms*) #x030500))
       (e-try  (select-for-sdk (nth 4 *light-syms*) #x030500)))
  (setq *thr-current* 0)
  (setf (aref *thr-state* 0) thread-ready)
  ;; Pre-fill 12 bytes with 0xAA to verify pre-13 InitializeLightEvent zeroes the whole 0xC struct.
  (dotimes (i #xC) (ww8 (+ ev i) #xAA))
  (setf (aref (a64-x cpu) 0) ev (aref (a64-x cpu) 1) 0 (aref (a64-x cpu) 2) 0)
  (hook-run cpu e-init)
  (check-eq "SDK 3.5.0 layout 0 init bytes"
            (list (wr32 ev) (wr8 (+ ev 4)) (wr8 (+ ev 5)) (wr8 (+ ev 6)) (wr8 (+ ev 11)))
            '(0 0 1 0 0))
  ;; TryWait before signal -> 0
  (setf (aref (a64-x cpu) 0) ev)
  (hook-run cpu e-try)
  (check-eq "SDK 3.5.0 TryWait unsignaled" (aref (a64-x cpu) 0) 0)
  ;; Signal -> waiter becomes 2, TryWait -> 1
  (setf (aref (a64-x cpu) 0) ev)
  (hook-run cpu e-sig)
  (check-eq "SDK 3.5.0 Signal waiter word" (wr32 ev) 2)
  (setf (aref (a64-x cpu) 0) ev)
  (hook-run cpu e-try)
  (check-eq "SDK 3.5.0 TryWait signaled" (aref (a64-x cpu) 0) 1)
  ;; Clear -> waiter becomes 0
  (setf (aref (a64-x cpu) 0) ev)
  (hook-run cpu e-clr)
  (check-eq "SDK 3.5.0 Clear waiter word" (wr32 ev) 0))
