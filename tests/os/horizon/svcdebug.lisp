;; Horizon Kernel debug session and child-process SVCs test (UNVERIFIED).
;; Exercises all 15 SVCs in src/os/horizon/kernel/svc_debug.lisp:
;;   0x2E GetDebugFutureThreadInfo, 0x2F GetLastThreadInfo,
;;   0x60 DebugActiveProcess, 0x61 BreakDebugProcess, 0x62 TerminateDebugProcess,
;;   0x63 GetDebugEvent, 0x64 ContinueDebugEvent,
;;   0x67 GetDebugThreadContext, 0x68 SetDebugThreadContext,
;;   0x69 QueryDebugProcessMemory, 0x6A ReadDebugProcessMemory, 0x6B WriteDebugProcessMemory,
;;   0x6D GetDebugThreadParam, 0x79 CreateProcess, 0x7A StartProcess.
(in-package :os.horizon.kernel)

(defconstant +buf+     #x06100000)
(defconstant +ctx+     #x06101000)
(defconstant +ev+      #x06102000)
(defconstant +minfo+   #x06103000)
(defconstant +procpar+ #x06104000)
(defconstant +rwsrc+   #x06105000)
(defconstant +rwdst+   #x06106000)

(defun cpu (slot) (aref *k-cpu* slot))
(defun xreg (slot i) (aref (a64-x (cpu slot)) i))
(defun set-xreg (slot i v) (setf (aref (a64-x (cpu slot)) i) (wrap 64 v)))

(defun call-svc (slot fn &rest args)
  (let ((was *thr-current*))
    (setq *thr-current* slot)
    (loop for a in args for i from 0 do (set-xreg slot i a))
    (funcall fn (cpu slot))
    (setq *thr-current* was)
    (wrap 32 (xreg slot 0))))

(kernel-reset)
(vm-reset)
(vm-change +buf+     #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +ctx+     #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +ev+      #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +minfo+   #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +procpar+ #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +rwsrc+   #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +rwdst+   #x1000 7 ms-normal perm-rw ma-all 0)

(defparameter *t0* (thread-new #x10000 0 #x07000000 44 0))
(thread-start *t0*)
(setq *thr-current* *t0*)

;; 1. GetLastThreadInfo (0x2F) & DebugActiveProcess (0x60) & GetDebugFutureThreadInfo (0x2E)
(setf (aref (a64-x (cpu *t0*)) 29) #x7001234
      (aref (a64-x (cpu *t0*)) 30) #x4005678
      (aref (a64-x (cpu *t0*)) 31) #x700FFF0
      (a64-pc (cpu *t0*)) #x200100)
(let ((r-last (call-svc *t0* #'svc-get-last-thread-info))
      (fp (xreg *t0* 1)) (sp (xreg *t0* 2)) (lr (xreg *t0* 3)) (pc (xreg *t0* 4))
      (tls (xreg *t0* 5)) (flags (xreg *t0* 6))
      (r-bad-pid (call-svc *t0* #'svc-debug-active-process 0 #x9999))
      (r-bad-fut (call-svc *t0* #'svc-get-debug-future-thread-info 0 0 #xDEAD 0)))
  (format t "last=~X fp=~X sp=~X lr=~X pc=~X tls-nz=~D flags=~D bad-pid=~X bad-fut=~X~%"
          r-last fp sp lr pc (if (/= tls 0) 1 0) flags r-bad-pid r-bad-fut))

(let* ((r-dbg (call-svc *t0* #'svc-debug-active-process 0 #x51))
       (dh (wrap 32 (xreg *t0* 1)))
       (tid (aref *k-id* *t0*)))
  (let ((r-fut (call-svc *t0* #'svc-get-debug-future-thread-info 0 0 dh 0))
        (ftid (xreg *t0* 5)))
    ;; 2. GetDebugEvent (attach CreateProcess -> empty -> Break -> Exception -> Continue)
    (let* ((re1 (call-svc *t0* #'svc-get-debug-event +ev+ dh))
           (ev1-type (wr32 +ev+)) (ev1-pid (wr64 (+ +ev+ #x10)))
           (re-empty (call-svc *t0* #'svc-get-debug-event +ev+ dh))
           (r-brk (call-svc *t0* #'svc-break-debug-process dh))
           (re2 (call-svc *t0* #'svc-get-debug-event +ev+ dh))
           (ev2-type (wr32 +ev+))
           (r-cont-rng (call-svc *t0* #'svc-continue-debug-event dh 0 0 #x10001))
           (r-cont-ptr (call-svc *t0* #'svc-continue-debug-event dh 0 #xDEADBEEF 1))
           (r-cont (call-svc *t0* #'svc-continue-debug-event dh 0 0 0)))
      (format t "dbg=~X fut=(~X tid-eq=~D) ev1=(~X type=~D pid=~X) empty=~X brk=~X ev2=(~X type=~D) cont=~X bad-cont=(~X ~X)~%"
              r-dbg r-fut (if (= ftid tid) 1 0) re1 ev1-type ev1-pid re-empty r-brk re2 ev2-type r-cont r-cont-rng r-cont-ptr)))

  ;; 3. QueryDebugProcessMemory (0x69), Write/ReadDebugProcessMemory (0x6B, 0x6A)
  (ww64 +rwsrc+ #x1122334455667788)
  (ww64 (+ +rwsrc+ 8) #xAABBCCDDEEFF0011)
  (let ((rq (call-svc *t0* #'svc-query-debug-process-memory +minfo+ 0 dh +rwsrc+))
        (m-base (wr64 +minfo+)) (m-perm (wr32 (+ +minfo+ 24)))
        (rw-w (call-svc *t0* #'svc-write-debug-process-memory dh +rwsrc+ +rwdst+ 16))
        (rw-r (call-svc *t0* #'svc-read-debug-process-memory +buf+ dh +rwdst+ 16))
        (rw-w-wrap (call-svc *t0* #'svc-write-debug-process-memory dh #xFFFFFFFFFFFFFFF8 +rwdst+ 16))
        (rw-r-wrap (call-svc *t0* #'svc-read-debug-process-memory #xFFFFFFFFFFFFFFF8 dh +rwdst+ 16)))
    (format t "dbgmem q=(~X base=~X perm=~D) wr=~X rd=~X wrap=(~X ~X) v0=~X v1=~X~%"
            rq m-base m-perm rw-w rw-r rw-w-wrap rw-r-wrap (wr64 +buf+) (wr64 (+ +buf+ 8))))

  ;; 4. GetDebugThreadContext (0x67), SetDebugThreadContext (0x68), GetDebugThreadParam (0x6D)
  (setf (aref (a64-x (cpu *t0*)) 19) #xCAFEBABE12345678)
  (let ((rg (call-svc *t0* #'svc-get-debug-thread-context +ctx+ dh tid #xF))
        (got-x19 (wr64 (+ +ctx+ (* 8 19)))))
    (ww64 (+ +ctx+ (* 8 19)) #xFEEDFACE87654321)
    (let* ((rs (call-svc *t0* #'svc-set-debug-thread-context dh tid +ctx+ 2))
           (live-x19 (aref (a64-x (cpu *t0*)) 19))
           (rp0 (call-svc *t0* #'svc-get-debug-thread-param 0 0 dh tid 0))
           (prio (xreg *t0* 2))
           (rp4 (call-svc *t0* #'svc-get-debug-thread-param 0 0 dh tid 4))
           (mask (xreg *t0* 1))
           (rp-bad (call-svc *t0* #'svc-get-debug-thread-param 0 0 dh tid 99))
           (rterm (call-svc *t0* #'svc-terminate-debug-process dh)))
      (format t "ctx get=~X got=~X set=~X live=~X param=(~X ~D ~X ~X bad=~X) term=~X~%"
              rg got-x19 rs live-x19 rp0 prio rp4 mask rp-bad rterm)))
  (handle-close dh))

;; 5. CreateProcess (0x79) & StartProcess (0x7A)
(let* ((rcp (call-svc *t0* #'svc-create-process 0 +procpar+ 0 0))
       (ph (wrap 32 (xreg *t0* 1)))
       (rbad-prio (call-svc *t0* #'svc-start-process ph 99 0 #x10000))
       (rbad-core (call-svc *t0* #'svc-start-process ph 44 99 #x10000))
       (rbad-stk (call-svc *t0* #'svc-start-process ph 44 0 #x1234))
       (rok (call-svc *t0* #'svc-start-process ph 44 0 #x10000))
       (rdup (call-svc *t0* #'svc-start-process ph 44 0 #x10000))
       (rdbg2 (call-svc *t0* #'svc-debug-active-process 0 #x52))
       (dh2 (wrap 32 (xreg *t0* 1))))
  (format t "proc create=~X bad-prio=~X bad-core=~X bad-stk=~X start=~X dup=~X dbg-child=~X~%"
          rcp rbad-prio rbad-core rbad-stk rok rdup rdbg2)
  (handle-close dh2)
  (handle-close ph))
