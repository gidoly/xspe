;;;; iopcli.lisp - tests of the IOP kernel's sifrpc as a client: a module's requests to a server on the EE, and sysclib's setjmp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An IRX made here (irx.lisp) starts a thread that binds server #x7777
;;;; on the EE (sceSifBindRpc), calls it twice (sceSifCallRpc: number 5,
;;;; waiting, with an end function; number 6, SIF_RPC_M_NOWAIT, then
;;;; sceSifCheckStatRpc until its end), then tries setjmp and longjmp. The
;;;; test is the EE's side, its packets as [PS2SDK] sifrpc.c sends them:
;;;;  - the bind's packet (#x80000009: cd, sid); the thread waits until the
;;;;    EE's RPC_END, which gives cd its server and buffer;
;;;;  - the call's packet (#x8000000A: number, sizes, receive buffer, rmode,
;;;;    the server), its data already in the server's buffer on the EE; at
;;;;    its RPC_END (the answer sent before it to the receive buffer) the end
;;;;    function runs with its parameter, then the thread goes on;
;;;;  - the call without a wait returns at once, rmode 0, CheckStatRpc 1
;;;;    until its RPC_END, then 0;
;;;;  - longjmp back to setjmp: setjmp returns longjmp's value, s0 as it was.

(in-package :sys.ps2)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun iop-ram (a) (ram-read32 (+ +iop-flat+ a)))

(defparameter *cli-items*
  `(start
    (addiu 29 29 -24) (sw 31 20 29)
    (:la 4 thC) (:call CreateThread) (addu 4 2 0) (addiu 5 0 0) (:call StartThread)
    (lw 31 20 29) (addiu 29 29 24) (jr 31) (addiu 2 0 0)
    ;; the client's thread
    cmain (addiu 29 29 -48) (sw 31 44 29)
    (:la 4 cd) (:li 5 #x7777) (addiu 6 0 0) (:call sceSifBindRpc) (:store 2 r1)
    (:la 4 cd) (:call sceSifCheckStatRpc) (:store 2 st1)
    ;; CallRpc(cd, 5, 0, sendb, 8, recvb, 4, endf, #x55)
    (addiu 8 0 8) (sw 8 16 29) (:la 8 recvb) (sw 8 20 29) (addiu 8 0 4) (sw 8 24 29)
    (:la 8 endf) (sw 8 28 29) (addiu 8 0 #x55) (sw 8 32 29)
    (:la 4 cd) (addiu 5 0 5) (addiu 6 0 0) (:la 7 sendb) (:call sceSifCallRpc) (:store 2 r2)
    (addiu 8 0 1) (:store 8 done)
    ;; CallRpc(cd, 6, NOWAIT, sendb, 8, recvb, 4, 0, 0)
    (addiu 8 0 8) (sw 8 16 29) (:la 8 recvb) (sw 8 20 29) (addiu 8 0 4) (sw 8 24 29)
    (sw 0 28 29) (sw 0 32 29)
    (:la 4 cd) (addiu 5 0 6) (addiu 6 0 1) (:la 7 sendb) (:call sceSifCallRpc) (:store 2 r3)
    (:la 4 cd) (:call sceSifCheckStatRpc) (:store 2 st2)
    poll (addiu 4 0 100) (:call DelayThread)
    (:la 4 cd) (:call sceSifCheckStatRpc) (bne 2 0 poll) (sll 0 0 0)
    (addiu 8 0 1) (:store 8 done2)
    ;; setjmp, then longjmp(jb, 3) with s0 changed
    (addiu 16 0 7)
    (:la 4 jb) (:call setjmp) (bne 2 0 back) (sll 0 0 0)
    (addiu 16 0 99) (:la 4 jb) (addiu 5 0 3) (:call longjmp)
    back (:store 2 sjv) (:store 16 sjs)
    (lw 31 44 29) (addiu 29 29 48) (jr 31) (addiu 2 0 0)
    ;; the end function of call 5
    endf (:store 4 endp) (jr 31) (sll 0 0 0)
    (:import "thbase" #x0101 (4 CreateThread) (6 StartThread) (33 DelayThread))
    (:import "sysclib" #x0101 (4 setjmp) (5 longjmp))
    (:import "sifcmd" #x0101 (15 sceSifBindRpc) (16 sceSifCallRpc) (18 sceSifCheckStatRpc))
    thC #x02000000 0 (:ptr cmain) #x800 30
    cd 0 0 0 0 0 0 0 0 0 0
    sendb #x04030201 #x08070605
    recvb #xDEAD
    r1 #xDEAD r2 #xDEAD r3 #xDEAD st1 #xDEAD st2 #xDEAD done 0 done2 0 endp 0 sjv 0 sjs 0
    jb 0 0 0 0 0 0 0 0 0 0 0 0))

(defun sif-packet (n)
  "the Nth packet queued for the EE from the last (0 the last): its first 14 words"
  (let ((slot (* +sifq-words+ (logand (wrap 32 (- *sifq-tail* 1 n)) 63))))
    (loop for i below 14 collect (aref *sifq* (+ slot i)))))

(defun send-packet (words)
  "a command packet from the EE (flat #x40000)"
  (dotimes (i 16) (ram-write32 (+ #x40000 (* 4 i)) 0))
  (loop for w in words for i from 0 do (ram-write32 (+ #x40000 (* 4 i)) w))
  (sif-command #x40000))

(defun rpc-end (req cid sd buf)
  "the EE's RPC_END for the request packet REQ (its words): pkt_addr and cd echoed, as [PS2SDK] ee sifrpc.c's
   _request_bind and _request_call do; rec_id and rpc_id as its reply packet had them (here #x5555)"
  (send-packet (list 48 0 #x80000008 0 #x5555 (nth 5 req) #x5555 (nth 7 req) cid sd buf 0)))

(defun iopcli-main ()
  (stage-reset)
  (iop-cpu-reset)
  (iop-kernel-reset)
  (setq *kern-log* 0 *sifq-head* 0 *sifq-tail* 0)
  (multiple-value-bind (words relocs labels) (irx-assemble *cli-items*)
    (let* ((v (make-irx words #() (* 4 (length words)) relocs "testC" #x0101))
           (id (iop-load-module #x100000 (put-file v #x100000)))
           (base (aref *iop-mod-base* 0)))
      (flet ((lab (l) (+ base (irx-label labels l))))
        (check "the module loads" id 1)
        (mem-write 8 #x180010 109) (mem-write 8 #x180011 0)
        (iop-start-module 1 #x180010 1 0 0)
        (iop-run 100000)
        (let ((bind (sif-packet 0)))
          (check "the bind's packet: 64 bytes, cid, its cd, the sid" (list (nth 0 bind) (nth 2 bind) (nth 7 bind) (nth 8 bind))
                 (list 64 #x80000009 (lab 'cd) #x7777))
          (check "the thread waits for its end" (iop-ram (lab 'r1)) #xDEAD)
          (check "CheckStatRpc's view meanwhile: cd's packet and rpc_id set" (list (/= (iop-ram (lab 'cd)) 0) (iop-ram (+ (lab 'cd) 4)))
                 (list t (nth 6 bind)))
          (rpc-end bind #x80000009 #x123400 #x150000)
          (iop-run 100000)
          (check "bound: 0, cd's server and buffer, then CheckStatRpc 0"
                 (list (iop-ram (lab 'r1)) (iop-ram (+ (lab 'cd) 36)) (iop-ram (+ (lab 'cd) 20)) (iop-ram (lab 'st1)))
                 (list 0 #x123400 #x150000 0)))
        (let ((call (sif-packet 0)))
          (check "the call's packet: data size 8 to the buffer, number, sizes, receive buffer, rmode 1, sd"
                 (list (nth 0 call) (nth 1 call) (nth 2 call) (subseq call 8 14))
                 (list (logior 64 (ash 8 8)) #x150000 #x8000000A (list 5 8 (lab 'recvb) 4 1 #x123400)))
          (check "its data on the EE" (list (ram-read32 #x150000) (ram-read32 #x150004)) '(#x04030201 #x08070605))
          (check "the thread waits" (iop-ram (lab 'done)) 0)
          ;; the answer to the receive buffer (SIF1's DMA), then the RPC_END
          (ram-write32 #x170000 #xCAFE)
          (sif-dma #x170000 (lab 'recvb) 4 0)
          (rpc-end call #x8000000A 0 0)
          (iop-run 100000)
          (check "called: 0, the answer, the end function with its parameter, then the thread"
                 (list (iop-ram (lab 'r2)) (iop-ram (lab 'recvb)) (iop-ram (lab 'endp)) (iop-ram (lab 'done)))
                 (list 0 #xCAFE #x55 1)))
        (let ((call (sif-packet 0)))
          (check "the call without a wait: 0 at once, rmode 0, CheckStatRpc 1"
                 (list (iop-ram (lab 'r3)) (nth 8 call) (nth 12 call) (iop-ram (lab 'st2)))
                 (list 0 6 0 1))
          (iop-run 100000)
          (check "it polls until the end" (iop-ram (lab 'done2)) 0)
          (rpc-end call #x8000000A 0 0)
          (iop-run 100000)
          (check "after its RPC_END: CheckStatRpc 0" (iop-ram (lab 'done2)) 1))
        (check "longjmp: setjmp returns 3, s0 as at setjmp" (list (iop-ram (lab 'sjv)) (iop-ram (lab 'sjs))) '(3 7)))))
  nil)

(iopcli-main)
