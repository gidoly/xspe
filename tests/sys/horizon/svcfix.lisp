;; svcfix.lisp - the conditions of InvalidCurrentMemory (D401, Switchbrew "Error codes", module 1, 106) that
;; differed from ScarletNX's, each answer against the value of [SCARLETNX], worked out by hand:
;;  - src/nx/hle/kernel/sync.c, check_word: an address past the space (above 2^39 - 4) is
;;    InvalidCurrentMemory before a misaligned one is InvalidAddress (CC01). ArbitrateLock, ArbitrateUnlock,
;;    WaitProcessWideKeyAtomic, WaitForAddress and SignalToAddress check so;
;;  - sync.c, svc_wait_addr: type 3 (a doubleword) is InvalidCurrentMemory above 2^39 - 8, then InvalidAddress
;;    off 8 bytes;
;;  - src/nx/nn/alloc.c, extent_alloc: malloc's pages are mapped Normal (5) RW (3) (mem_map), so QueryMemory
;;    names them and CreateTransferMemory takes a page-aligned block of them (Success, then the block is
;;    Locked: attribute 1). Before, the map said they were free, and the program got InvalidCurrentMemory.
;; Each line: the call, its answer, and WRONG with the wanted answer when they differ.
(in-package :sys.horizon.kernel)

(defvar *fails* 0)
(defconstant +end+ (ash 1 +aspace-bits+))
(defconstant +info+ #x10000000)
(defun cpu () (aref *k-cpu* *thr-current*))
(defun call (fn &rest args)
  (let ((c (cpu)))
    (loop for a in args for i from 0 do (setf (aref (a64-x c) i) (wrap 64 a)))
    (funcall fn c)
    (aref (a64-x c) 0)))
(defun hexes (v) (if (listp v) (format nil "~{~X~^ ~}" v) (format nil "~X" v)))
(defun check (what got want)
  (format t "~A: ~A~:[  WRONG, want ~A~;~]~%" what (hexes got) (equal got want) (hexes want))
  (unless (equal got want) (incf *fails*)))
(defun query (a)
  "QueryMemory of A -> (result state attr perm)"
  (let ((r (call #'svc-query-memory +info+ 0 a)))
    (list r (wr32 (+ +info+ 16)) (wr32 (+ +info+ 20)) (wr32 (+ +info+ 24)))))

(kernel-reset)
(setq *thr-current* 0)
(vm-reset)
(vm-change +info+ #x1000 7 ms-normal perm-rw ma-all 0)

;;; ---- check_word: the space first ---------------------------------------------------------------

(check "ArbitrateLock, 2 bytes before the end of the space" (call #'svc-arbitrate-lock 0 (- +end+ 2) 0) #xD401)
(check "ArbitrateLock, off 4 bytes in the space" (call #'svc-arbitrate-lock 0 #x10000002 0) #xCC01)
(check "ArbitrateUnlock, 2 bytes before the end" (call #'svc-arbitrate-unlock (- +end+ 2)) #xD401)
(check "SignalToAddress, 2 bytes before the end" (call #'svc-signal-to-address (- +end+ 2) 0 0 1) #xD401)
(check "WaitForAddress type 0, 2 bytes before the end" (call #'svc-wait-for-address (- +end+ 2) 0 0 0) #xD401)

;;; ---- WaitForAddress of a doubleword ------------------------------------------------------------

(check "WaitForAddress type 3, 4 bytes before the end" (call #'svc-wait-for-address (- +end+ 4) 3 0 0) #xD401)
(check "WaitForAddress type 3, at the end" (call #'svc-wait-for-address +end+ 3 0 0) #xD401)
(check "WaitForAddress type 3, off 8 bytes in the space" (call #'svc-wait-for-address #x10000004 3 0 0) #xCC01)
(check "WaitForAddress type 3, a doubleword that differs: InvalidState"
       (progn (ww64 #x10000008 5) (call #'svc-wait-for-address #x10000008 3 0 0)) #xFA01)

;;; ---- the pages of malloc's window --------------------------------------------------------------

(sys.horizon.nn::alloc-reset)
(let ((p (sys.horizon.nn::alloc-take #x2000 #x1000 0)))
  (check "malloc of 0x2000 at a page: in the window, on a page"
         (list (if (and (>= p +alloc-lo+) (< p +alloc-hi+)) 1 0) (logand p #xFFF)) '(1 0))
  (check "QueryMemory of it: Normal, no attribute, RW" (query p) '(0 5 0 3))
  (check "CreateTransferMemory of it, R" (call #'svc-create-transfer-memory 0 p #x2000 1) 0)
  (check "QueryMemory of it: Locked, R" (query p) '(0 5 1 1)))
(check "QueryMemory past the window's pages: free" (query (- +alloc-hi+ #x1000)) '(0 0 0 0))

;;; ---- unmapped pages in sync SVCs ([SCARLETNX] f9f7619a59, kernel_mutex.c / kernel_wait.c) -----

(defconstant +mapped+ #x10000000)
(defconstant +free+ #x10001000)
(let* ((a (thread-new 0 0 0 44 0))
       (b (thread-new 0 0 0 44 0))
       (ha (aref *k-handle* a))
       (hb (aref *k-handle* b))
       (m (+ +mapped+ #x200))
       (cv (+ +mapped+ #x300))
       (w (+ +free+ #x40)))
  (thread-start a)
  (thread-start b)
  (setq *thr-current* b)
  (ww32 w #x55)
  (check "ArbitrateLock on a free page: InvalidCurrentMemory" (call #'svc-arbitrate-lock ha w hb) #xD401)
  (check "ArbitrateLock, unaligned on a free page: InvalidAddress" (call #'svc-arbitrate-lock ha (+ w 2) hb) #xCC01)
  (check "ArbitrateUnlock on a free page: InvalidCurrentMemory and word kept"
         (list (call #'svc-arbitrate-unlock w) (wr32 w)) '(#xD401 #x55))
  (ww32 cv 0)
  (check "WaitProcessWideKeyAtomic with mutex on a free page: D401, key marked, no wait"
         (list (call #'svc-wait-process-wide-key-atomic w cv hb -1) (wr32 cv) (aref *thr-state* b))
         (list #xD401 1 thread-ready))
  (ww32 m 0)
  (check "WaitProcessWideKeyAtomic with key on a free page: ok, key kept, thread waits"
         (list (call #'svc-wait-process-wide-key-atomic m w hb -1) (wr32 w) (aref *thr-state* b))
         (list 0 #x55 thread-waiting))
  (setq *thr-current* a)
  (check "SignalProcessWideKey on a free key: ok, wakes waiter, free key kept"
         (progn (call #'svc-signal-process-wide-key w 1) (list (aref *thr-state* b) (wr32 w)))
         (list thread-ready #x55))
  (check "WaitForAddress type 2 on a free page: InvalidCurrentMemory"
         (call #'svc-wait-for-address w 2 #x55 -1) #xD401)
  (check "WaitForAddress type 3 on a free page: InvalidCurrentMemory"
         (call #'svc-wait-for-address w 3 #x55 -1) #xD401)
  (check "WaitForAddress bad type 9 on a free page: InvalidEnumValue"
         (call #'svc-wait-for-address w 9 0 -1) #xF001)
  (check "SignalToAddress type 0 on a free page: ok" (call #'svc-signal-to-address w 0 0 1) 0)
  (check "SignalToAddress type 1 on a free page: InvalidCurrentMemory and word kept"
         (list (call #'svc-signal-to-address w 1 #x55 1) (wr32 w)) '(#xD401 #x55))
  (check "WaitSynchronization on a free page: InvalidPointer"
         (call #'svc-wait-synchronization 0 +free+ 1 1000) #xE601)
  (ww32 (+ +mapped+ #xFFC) ha)
  (check "WaitSynchronization straddling onto a free page: InvalidPointer"
         (call #'svc-wait-synchronization 0 (+ +mapped+ #xFFC) 2 1000) #xE601)
  ;; waiter whose mutex page is freed while waiting on a condition variable -> woken with D401, key cleared
  (vm-change +free+ #x1000 7 ms-normal perm-rw ma-all 0)
  (ww32 w 0)
  (ww32 cv 0)
  (setq *thr-current* b)
  (call #'svc-wait-process-wide-key-atomic w cv hb -1)
  (vm-change +free+ #x1000 7 ms-free perm-none ma-all 0)
  (setq *thr-current* a)
  (check "SignalProcessWideKey when waiter's mutex was freed: woken with D401, key cleared"
         (progn (call #'svc-signal-process-wide-key cv 1)
                (list (aref *thr-state* b) (wrap 32 (aref (a64-x (aref *k-cpu* b)) 0)) (wr32 cv)))
         (list thread-ready #xD401 0))
  ;; mutex taken mapped, then page freed before ArbitrateUnlock -> D401 and waiter still woken
  (vm-change +free+ #x1000 7 ms-normal perm-rw ma-all 0)
  (ww32 w (logior ha +handle-wait+))
  (setq *thr-current* b)
  (call #'svc-arbitrate-lock ha w hb)
  (vm-change +free+ #x1000 7 ms-free perm-none ma-all 0)
  (setq *thr-current* a)
  (check "ArbitrateUnlock when mutex page was freed: D401 and waiter still woken"
         (list (call #'svc-arbitrate-unlock w) (aref *thr-state* b) (wrap 32 (aref (a64-x (aref *k-cpu* b)) 0)))
         (list #xD401 thread-ready 0)))

(format t "~:[~D WRONG~;all as ScarletNX~]~%" (= *fails* 0) *fails*)
