;;;; iopsif.lisp - tests of the IOP kernel's sifcmd and sifman: an RPC server run by an IRX, called from the EE's side.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An IRX made here (irx.lisp) starts a thread (priority 30) that sets an
;;;; RPC queue, registers server #x12345 (func, its buffer) and loops in
;;;; sceSifRpcLoop; func adds the call's number to each byte of the buffer,
;;;; keeps the size, and returns the buffer. Before the loop it sends 16 bytes
;;;; to the EE with sceSifSetDma and a command #x80000020 with sceSifSendCmd.
;;;; The test is the EE's side, through the packets of iop.lisp's
;;;; SIF-COMMAND:
;;;;  - before and after modules run here, a bind of a server no one registered is
;;;;    answered with none, a bind of #x12345 with its sd and buffer, a bind
;;;;    of FILEIO still by the HLE;
;;;;  - calls sent before the IOP runs (one, then three) are answered in order: each one's
;;;;    data, sent to the buffer as the EE's library does, comes back changed
;;;;    in the EE's receive buffer, with an RPC_END each;
;;;;  - a call whose func waits (DelayThread) inside its own frame, and the
;;;;    call after it: both funcs start on the stack the loop calls from;
;;;;  - a call whose func waits on an event flag (another thread sets it)
;;;;    before it answers: the RPC_END is that call's own;
;;;;  - an IOP reset leaves no module, server or thread, and sysmem as it was
;;;;    before the module; a bind of the module's server is then none.

(in-package :sys.ps2)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun iop-ram (a) (ram-read32 (+ +iop-flat+ a)))

(defparameter *sif-items*
  `(start
    (addiu 29 29 -24) (sw 31 20 29)
    (:la 4 thS) (:call CreateThread) (addu 4 2 0) (addiu 5 0 0) (:call StartThread)
    (lw 31 20 29) (addiu 29 29 24) (jr 31) (addiu 2 0 0)
    ;; the server's thread
    srvmain (addiu 29 29 -40) (sw 31 36 29)
    (:la 4 dmat) (addiu 5 0 1) (:call sceSifSetDma)
    (addiu 4 0 #x20) (lui 8 #x8000) (or 4 4 8) (:la 5 pkt) (addiu 6 0 16) (addiu 7 0 0)
    (sw 0 16 29) (sw 0 20 29) (:call sceSifSendCmd)
    (:call GetThreadId) (:la 4 qd) (addu 5 2 0) (:call sceSifSetRpcQueue)
    (sw 0 16 29) (sw 0 20 29) (:la 8 qd) (sw 8 24 29)
    (:la 4 sd) (:li 5 #x12345) (:la 6 func) (:la 7 rbuf) (:call sceSifRegisterRpc)
    (:la 4 qd) (:call sceSifRpcLoop)
    (lw 31 36 29) (addiu 29 29 40) (jr 31) (sll 0 0 0)
    ;; func(number, buffer, size): call 5 first waits in DelayThread inside a frame of its own; call 6 first waits
    ;; on an event flag that thread E sets after a delay
    func (:store 29 fsp) (addiu 8 0 6) (beq 4 8 evwait) (sll 0 0 0) (addiu 8 0 5) (bne 4 8 fbody) (sll 0 0 0)
    (addiu 29 29 -64) (sw 31 60 29) (sw 4 56 29) (sw 5 52 29) (sw 6 48 29)
    (addiu 4 0 200) (:call DelayThread)
    (lw 31 60 29) (lw 4 56 29) (lw 5 52 29) (lw 6 48 29) (addiu 29 29 64)
    (beq 0 0 fbody) (sll 0 0 0)
    evwait (addiu 29 29 -64) (sw 31 60 29) (sw 4 56 29) (sw 5 52 29) (sw 6 48 29)
    (:la 4 efp) (:call CreateEventFlag) (:store 2 efid)
    (:la 4 thE) (:call CreateThread) (addu 4 2 0) (addiu 5 0 0) (:call StartThread)
    (:load 4 efid) (addiu 5 0 1) (addiu 6 0 0) (addiu 7 0 0) (:call WaitEventFlag)
    (lw 31 60 29) (lw 4 56 29) (lw 5 52 29) (lw 6 48 29) (addiu 29 29 64)
    fbody (:store 6 lastsize) (addiu 8 0 0)
    floop (beq 8 6 fdone) (sll 0 0 0)
    (addu 9 5 8) (lbu 10 0 9) (sll 0 0 0) (addu 10 10 4) (sb 10 0 9) (addiu 8 8 1) (beq 0 0 floop) (sll 0 0 0)
    fdone (jr 31) (addu 2 5 0)
    ;; thread E: a delay, then the event flag's bit 1
    emain (addiu 29 29 -24) (sw 31 20 29)
    (addiu 4 0 200) (:call DelayThread)
    (:load 4 efid) (addiu 5 0 1) (:call SetEventFlag)
    (lw 31 20 29) (addiu 29 29 24) (jr 31) (addiu 2 0 0)
    (:import "thevent" #x0101 (4 CreateEventFlag) (6 SetEventFlag) (10 WaitEventFlag))
    (:import "thbase" #x0101 (4 CreateThread) (6 StartThread) (20 GetThreadId) (33 DelayThread))
    (:import "sifman" #x0101 (7 sceSifSetDma))
    (:import "sifcmd" #x0101 (12 sceSifSendCmd) (17 sceSifRegisterRpc) (19 sceSifSetRpcQueue) (22 sceSifRpcLoop))
    thS #x02000000 0 (:ptr srvmain) #x800 30
    thE #x02000000 0 (:ptr emain) #x800 20
    efp 0 0 0
    efid 0
    dmat (:ptr msg) #x00150000 16 0
    msg (:asciz "sent by sifman!")
    pkt 0 0 0 0
    lastsize 0
    fsp 0
    qd 0 0 0 0 0 0
    sd 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
    rbuf 0 0 0 0 0 0 0 0))

(defun sif-packet (n)
  "the Nth packet queued for the EE from the last (0 the last): its first 12 words"
  (let ((slot (* +sifq-words+ (logand (wrap 32 (- *sifq-tail* 1 n)) 63))))
    (loop for i below 12 collect (aref *sifq* (+ slot i)))))

(defun ee-bytes (a n) (loop for i below n collect (ram-read8 (+ a i))))

(defun send-packet (words)
  "a command packet from the EE (flat #x40000)"
  (dotimes (i 16) (ram-write32 (+ #x40000 (* 4 i)) 0))
  (loop for w in words for i from 0 do (ram-write32 (+ #x40000 (* 4 i)) w))
  (sif-command #x40000))

(defparameter *free0* 0)                 ; sysmem's free room before the module

(defun iopsif-main ()
  (stage-reset)
  (iop-cpu-reset)
  (iop-kernel-reset)
  (setq *kern-log* 0 *sifq-head* 0 *sifq-tail* 0 *iop-bind-none* 0)
  (setq *free0* (iop-free-sizes 0))
  (multiple-value-bind (words relocs labels) (irx-assemble *sif-items*)
    (let* ((v (make-irx words #() (* 4 (length words)) relocs "testS" #x0101))
           (id (iop-load-module #x100000 (put-file v #x100000)))
           (base (aref *iop-mod-base* 0)))
      (flet ((lab (l) (+ base (irx-label labels l))))
        (check "the module loads" id 1)
        (mem-write 8 #x180010 109) (mem-write 8 #x180011 0)
        (iop-start-module 1 #x180010 1 0 0)
        (iop-run 100000)
        (check "sifman's DMA reached the EE" (coerce (loop for i below 15 collect (code-char (ram-read8 (+ #x150000 i)))) 'string)
               "sent by sifman!")
        (check "sifcmd's command queued: 16 bytes, its cid" (subseq (sif-packet 0) 0 3) '(16 0 #x80000020))
        (check "the server waits in its loop" (list (iop-server-of-sid #x12345) *iop-idle*) '(0 1))
        ;; binds: (header, packet address, rpc id, client, sid)
        (send-packet (list 36 0 #x80000009 0 #x11 #x40000 #x22 #x33 #x998))
        (check "before LOADFILE ran a module, a bind of no one's server: none" (subseq (sif-packet 0) 8 11)
               '(#x80000009 0 0))
        (setq *iop-lle-on* 1)
        (send-packet (list 36 0 #x80000009 0 #x11 #x40000 #x22 #x33 #x999))
        (check "a bind of no one's server: none" (subseq (sif-packet 0) 8 11) '(#x80000009 0 0))
        (check "counted, the first's server kept for the summary" (list *iop-bind-none* *iop-bind-none-sid*) '(2 #x998))
        (send-packet (list 36 0 #x80000009 0 #x11 #x40000 #x22 #x33 #x12345))
        (check "a bind of the module's: its sd and buffer" (subseq (sif-packet 0) 8 11)
               (list #x80000009 (lab 'sd) (lab 'rbuf)))
        (send-packet (list 36 0 #x80000009 0 #x11 #x40000 #x22 #x33 #x80000001))
        (check "a bind of FILEIO: the HLE's" (nth 9 (sif-packet 0)) (logxor #x80000001 #xACACACAC))
        ;; two calls: their data to the buffer (SifSetDma), then the packet (number, size, receive, its size, sd)
        (let ((tail *sifq-tail*))
          (dotimes (i 8) (ram-write8 (+ #x170000 i) (+ i 1)))
          (sif-dma #x170000 (lab 'rbuf) 8 0)
          (send-packet (list 56 0 #x8000000A 0 #x41 #x40000 #x42 #x43 3 8 #x160000 8 0 (lab 'sd)))
          (check "a call to a module's server waits for the IOP" *sifq-tail* tail)
          (iop-run 100000)
          (check "its answer: each byte + 3, size 8" (list (ee-bytes #x160000 8) (iop-ram (lab 'lastsize)))
                 '((4 5 6 7 8 9 10 11) 8))
          (check "its RPC_END: the call's words, cid #x8000000A" (sif-packet 0)
                 (list 48 0 #x80000008 0 #x41 #x40000 #x42 #x43 #x8000000A 0 0 0))
          ;; three at once: the first wakes the server, the other two wait for it
          (dotimes (i 4) (ram-write8 (+ #x170000 i) 10))
          (sif-dma #x170000 (lab 'rbuf) 4 0)
          (send-packet (list 56 0 #x8000000A 0 #x51 #x40000 #x52 #x53 1 4 #x161000 4 0 (lab 'sd)))
          (send-packet (list 56 0 #x8000000A 0 #x61 #x40000 #x62 #x63 2 4 #x162000 4 0 (lab 'sd)))
          (send-packet (list 56 0 #x8000000A 0 #x71 #x40000 #x72 #x73 4 4 #x163000 4 0 (lab 'sd)))
          (iop-run 100000)
          (check "three calls answered in order" (list (ee-bytes #x161000 4) (ee-bytes #x162000 4) (ee-bytes #x163000 4)
                                                       (nth 4 (sif-packet 2)) (nth 4 (sif-packet 1)) (nth 4 (sif-packet 0)))
                 '((11 11 11 11) (13 13 13 13) (17 17 17 17) #x51 #x61 #x71))
          (check "the server waits again" (list *iop-idle* (- *sifq-tail* tail)) '(1 4))
          ;; call 5's func waits inside its frame, so the thread's saved context holds func's sp, 64 under the
          ;; loop's: each call after it still starts where the loop calls from
          (let ((sp0 (iop-ram (lab 'fsp))))
            (dotimes (i 4) (ram-write8 (+ #x170000 i) 20))
            (sif-dma #x170000 (lab 'rbuf) 4 0)
            (send-packet (list 56 0 #x8000000A 0 #x81 #x40000 #x82 #x83 5 4 #x164000 4 0 (lab 'sd)))
            (iop-run 100000)
            (check "a call whose func waits inside it: answered, func on the loop's stack"
                   (list (ee-bytes #x164000 4) (format nil "~8,'0X" (iop-ram (lab 'fsp))))
                   (list '(25 25 25 25) (format nil "~8,'0X" sp0)))
            (dotimes (i 4) (ram-write8 (+ #x170000 i) 30))
            (sif-dma #x170000 (lab 'rbuf) 4 0)
            (send-packet (list 56 0 #x8000000A 0 #x91 #x40000 #x92 #x93 1 4 #x165000 4 0 (lab 'sd)))
            (iop-run 100000)
            (check "the next call: its func on the same stack, not 64 bytes under it"
                   (list (ee-bytes #x165000 4) (format nil "~8,'0X" (iop-ram (lab 'fsp))))
                   (list '(31 31 31 31) (format nil "~8,'0X" sp0))))
          ;; call 6's func waits on an event flag (WaitEventFlag of bit 1) before it answers: the answer is still
          ;; call 6's, whatever the wait left in the thread's event flag fields
          (dotimes (i 4) (ram-write8 (+ #x170000 i) 40))
          (sif-dma #x170000 (lab 'rbuf) 4 0)
          (send-packet (list 56 0 #x8000000A 0 #xA1 #x40000 #xA2 #xA3 6 4 #x166000 4 0 (lab 'sd)))
          (iop-run 100000)
          (check "a call whose func waits on an event flag: answered, its own RPC_END"
                 (list (ee-bytes #x166000 4) (sif-packet 0))
                 (list '(46 46 46 46) (list 48 0 #x80000008 0 #xA1 #x40000 #xA2 #xA3 #x8000000A 0 0 0))))
        ;; an IOP reset (SifIopReset's command, no image): the IOP starts again, empty
        (dotimes (i 16) (ram-write32 (+ #x41000 (* 4 i)) 0))
        (ram-write32 #x41008 #x80000003)
        (iop-reset #x41000)
        (check "after an IOP reset: no module, no server, no thread, sysmem as at the start"
               (list *iop-mods* (iop-server-of-sid #x12345) (aref *ithr-status* 1) (iop-free-sizes 0))
               (list 0 -1 0 *free0*))
        (send-packet (list 36 0 #x80000009 0 #x11 #x40000 #x22 #x33 #x12345))
        (check "and a bind of the module's server: none" (subseq (sif-packet 0) 8 11) '(#x80000009 0 0))
        ;; SendCmd of 112 bytes (28 words) and 255 bytes (64 words) at slot 63: full packet copied and delivered
        (dotimes (w 64) (iop-mem-write32 (+ #x180000 (* 4 w)) (+ #xA000 w)))
        (iop-mem-write32 #x190010 0) (iop-mem-write32 #x190014 0)
        (iop-set-gpr 5 #x180000) (iop-set-gpr 7 0) (iop-set-gpr 29 #x190000)
        (setq *sif-ee-recv* (ee-addr #x1F0000))
        (dolist (case '((112 28 #x80000055 "SendCmd 112 bytes at slot 63")
                        (255 64 #x80000066 "SendCmd 255 bytes at slot 63")))
          (let ((bytes (first case)) (words (second case)) (cid (third case)) (label (fourth case)))
            (dotimes (i +sifq-words+) (setf (aref *sifq* i) (+ #xCAFE0000 i)))
            (setq *sifq-head* 63 *sifq-tail* 63 *sif-busy* 0)
            (iop-set-gpr 4 cid) (iop-set-gpr 6 bytes)
            (iop-sifcmd 12)
            (sif-deliver)
            (check label
                   (list (ram-read32 *sif-ee-recv*) (ram-read32 (+ *sif-ee-recv* 8))
                         (ram-read32 (+ *sif-ee-recv* (* 4 (- words 1))))
                         (aref *sifq* 0) (aref *sifq* (- +sifq-words+ 1)))
                   (list bytes cid (+ #xA000 (- words 1)) #xCAFE0000 (+ #xCAFE0000 (- +sifq-words+ 1))))))
        (dotimes (i +sifq-words+) (setf (aref *sifq* i) 0))
        (setq *sifq-head* 0 *sifq-tail* 0 *sif-busy* 0 *sif-ee-recv* 0))))
  nil)

(iopsif-main)
