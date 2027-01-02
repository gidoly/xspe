;;;; ge_hle.lisp - standalone tests for PSP GE display-list runner and sceGe_user HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. eDRAM queries and address translation width validation
;;;;   2. Display-list enqueue, stall/resume, queue order, EnQueueHead paused start, DeQueue
;;;;   3. Control flow through ISA.GE:GE-EXECUTE: BASE, OFFSET_ADDR, ORIGIN, JUMP, BJUMP,
;;;;      2-level hardware CALL/RET + overflow, and SIGNAL CALL/RET fresh call stack
;;;;   4. Guest MIPS callback execution for SIGNAL (SUSPEND, CONTINUE, PAUSE) and FINISH,
;;;;      both default SDK ($a2 = 0) and SDK 6.60 ($a2 = pc after END)
;;;;   5. PspGeContext save/restore (386-word boundary, busy checks, PspGeListArgs.context)
;;;;   6. sceGeBreak (mode 0/1, ptr/mode validation) and sceGeContinue
;;;;   7. sceGeGetCmd, sceGeGetMtx, sceGeGetStack, and estimated cycle accounting

(in-package :sys.psp)

(defparameter *fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

(defun w32 (addr val)
  (hle-write 32 (logand addr #x1FFFFFFF) (wrap 32 val) :le))

(defun r32 (addr)
  (mem-read 32 (logand addr #x1FFFFFFF) :le))

(defun gword (name &rest kvs)
  (apply #'isa-encode 'isa.ge:ge (intern (symbol-name name) :isa.ge) kvs))

(defun emit-words (base words)
  (let ((a base))
    (dolist (w words)
      (w32 a w)
      (setq a (+ a 4)))
    a))

;; Initialize guest special stubs, RAM allocator, and a dummy current thread stack so
;; MIPS guest callbacks can execute cleanly on *CPU*.
(write-special-stubs)
(mb-init #x08900000 +ram-end+)
(setf (aref *th-stack* 0) #x09FF0000
      (aref *th-stack-size* 0) #x10000
      (aref *th-gp* 0) #x08900000
      (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000
      (mips-ic *cpu*) 1
      *th-cur* 0)
(ge-hle-reset)

;;; ---- 1. eDRAM queries and address translation -------------------------------------------

(check "sceGeEdramGetAddr" (phle-scegeedramgetaddr) #x04000000)
(check "sceGeEdramGetSize" (phle-scegeedramgetsize) #x00200000)
(check "sceGeEdramSetSize valid" (phle-scegeedramsetsize #x00200000) 0)
(check "sceGeEdramSetSize invalid" (phle-scegeedramsetsize #x00100000) #x80000104)
(check "sceGeEdramSetAddrTranslation initial -> 0" (phle-scegeedramsetaddrtranslation 0) 1024)
(check "sceGeEdramSetAddrTranslation 0 -> 2048" (phle-scegeedramsetaddrtranslation 2048) 0)
(check "sceGeEdramSetAddrTranslation invalid" (phle-scegeedramsetaddrtranslation 100) #x800001FE)
(check "sceGeEdramSetAddrTranslation 2048 -> 1024" (phle-scegeedramsetaddrtranslation 1024) 2048)

;;; ---- 2. List enqueue, stall/resume, EnQueueHead, DeQueue, error checks ------------------

(let ((dl #x08810000))
  (emit-words dl
              (list (gword 'ambient-color :r #x11 :g #x22 :b #x33)
                    (gword 'ambient-alpha :alpha #x44)
                    (gword 'finish :arg #x0001)
                    (gword 'end :arg 0)))
  (check "unaligned list rejected" (phle-scegelistenqueue (+ dl 1) 0 #xFFFFFFFF 0) #x80000103)
  (check "unaligned stall rejected" (phle-scegelistenqueue dl (+ dl 2) #xFFFFFFFF 0) #x80000103)
  (let ((q1 (phle-scegelistenqueue dl (+ dl 4) #xFFFFFFFF 0)))
    (check "enqueued stalled status = STALL (3)" (phle-scegelistsync q1 1) 3)
    (check "drawsync(1) while stalled = 3" (phle-scegedrawsync 1) 3)
    (check "first cmd ran before stall" (phle-scegegetcmd +ge-cmd-ambient-color+)
           (gword 'ambient-color :r #x11 :g #x22 :b #x33))
    (check "second cmd not yet run" (phle-scegegetcmd +ge-cmd-ambient-alpha+) (ash +ge-cmd-ambient-alpha+ 24))
    (check "DeQueue active/stalled list returns BUSY" (phle-scegelistdequeue q1) #x80000021)
    (check "EnQueueHead while stalled returns INVALID_VALUE"
           (phle-scegelistenqueuehead dl 0 #xFFFFFFFF 0) #x800001FE)
    (check "Continue while stalled (not paused) returns -1" (phle-scegecontinue) #xFFFFFFFF)
    ;; Unstall -> runs to completion
    (let ((eaten-before *cpu-eaten*))
      (check "UpdateStallAddr to 0 succeeds" (phle-scegelistupdatestalladdr q1 0) 0)
      (check "second cmd ran after unstall" (phle-scegegetcmd +ge-cmd-ambient-alpha+)
             (gword 'ambient-alpha :alpha #x44))
      (check "estimated command cycles accounted" (> *cpu-eaten* eaten-before) t))
    (check "completed list sync = DONE (0)" (phle-scegelistsync q1 1) 0)
    (check "UpdateStallAddr on completed returns ALREADY" (phle-scegelistupdatestalladdr q1 0) #x80000020)
    (check "DeQueue completed returns BUSY" (phle-scegelistdequeue q1) #x80000021)
    ;; EnQueueHead on empty queue starts PAUSED and can be DeQueued
    (let ((qh (phle-scegelistenqueuehead dl 0 #xFFFFFFFF 0)))
      (check "EnQueueHead starts PAUSED (4)" (phle-scegelistsync qh 1) 4)
      (check "DeQueue unstarted head succeeds" (phle-scegelistdequeue qh) 0)
      (check "sync on dequeued head returns INVALID_ID" (phle-scegelistsync qh 1) #x80000100))
    ;; DrawSync(0) clears completed slots
    (check "DrawSync(0) returns 0" (phle-scegedrawsync 0) 0)
    (check "completed list freed after DrawSync(0)" (phle-scegelistsync q1 1) #x80000100)))

;;; ---- 3. Control flow: BASE/ORIGIN/JUMP/BJUMP, 2-deep CALL/RET, SIGNAL CALL/RET ----------

(let ((dl-main #x08811000)
      (dl-sub1 #x08811100)
      (dl-sub2 #x08811200)
      (dl-sub3 #x08811300)
      (dl-sig  #x08811400)
      (dl-sig-sub #x08811500))
  ;; Main: BASE 0, ORIGIN, BJUMP over marker-skip (after BBOX 0), CALL sub1, FINISH
  (emit-words dl-main
              (list (gword 'base :base 0)
                    (gword 'origin)                                 ; offset = dl-main + 4
                    (gword 'bounding-box :count 0)                  ; outside -> BJUMP taken
                    (gword 'bjump :addr #x10)                       ; -> dl-main + 4 + 0x10 = dl-main + 0x14 (idx 5)
                    (gword 'material-emissive :r #xEE)              ; idx 4: skipped!
                    (gword 'base :base #x08)                        ; idx 5
                    (gword 'offset-addr :offset 0)
                    (gword 'call :addr (logand dl-sub1 #xFFFFFF))   ; depth 1
                    (gword 'finish :arg 0)
                    (gword 'end :arg 0)))
  ;; sub1: CALL sub2, RET
  (emit-words dl-sub1
              (list (gword 'ambient-color :r #x01)
                    (gword 'call :addr (logand dl-sub2 #xFFFFFF))   ; depth 2
                    (gword 'ret)))
  ;; sub2: attempt depth-3 CALL sub3 (overflows hw stack, must NOT jump!), then SIGNAL CALL dl-sig, RET
  (emit-words dl-sub2
              (list (gword 'call :addr (logand dl-sub3 #xFFFFFF))   ; depth 3 overflow -> skipped!
                    (gword 'signal :behavior #x11 :arg (ash dl-sig -16))
                    (gword 'end :arg (logand dl-sig #xFFFF))
                    (gword 'material-diffuse :r #x22)               ; runs after SIGNAL RET
                    (gword 'ret)))
  ;; sub3: poison register (must NEVER execute due to hw stack depth 2)
  (emit-words dl-sub3
              (list (gword 'material-specular :r #xFF)
                    (gword 'ret)))
  ;; dl-sig: inside SIGNAL CALL, hw stack is fresh so CALL dl-sig-sub succeeds, then SIGNAL RET
  (emit-words dl-sig
              (list (gword 'base :base #x08)
                    (gword 'call :addr (logand dl-sig-sub #xFFFFFF))
                    (gword 'signal :behavior #x12 :arg 0)
                    (gword 'end :arg 0)))
  (emit-words dl-sig-sub
              (list (gword 'fog-color :r #x55)
                    (gword 'ret)))
  (ge-hle-reset)
  (let ((q (phle-scegelistenqueue dl-main 0 #xFFFFFFFF 0)))
    (check "control-flow list completed" (phle-scegelistsync q 1) 0)
    (check "BJUMP skipped word 4" (phle-scegegetcmd +ge-cmd-material-emissive+) (ash +ge-cmd-material-emissive+ 24))
    (check "sub1 ran" (phle-scegegetcmd +ge-cmd-ambient-color+) (gword 'ambient-color :r #x01))
    (check "depth-3 hw CALL did not jump" (phle-scegegetcmd +ge-cmd-material-specular+) (ash +ge-cmd-material-specular+ 24))
    (check "depth-3 overflow counted" (ge-call-overflows *ge*) 1)
    (check "SIGNAL CALL got fresh hw CALL stack" (phle-scegegetcmd +ge-cmd-fog-color+)
           (gword 'fog-color :r #x55))
    (check "SIGNAL RET resumed sub2" (phle-scegegetcmd +ge-cmd-material-diffuse+)
           (gword 'material-diffuse :r #x22))
    (phle-scegedrawsync 0)))

;;; ---- 4. Guest MIPS callbacks (SIGNAL SUSPEND/PAUSE & FINISH, SDK 0 vs 6.60 $a2) ---------

;; Tiny MIPS callback at #x08812000:
;;   sw $a0, 0($a1)   ; #xACA40000
;;   sw $a2, 4($a1)   ; #xACA60004
;;   jr $ra           ; #x03E00008
;;   nop              ; #x00000000
(let ((cb-code #x08812000)
      (sig-out #x08812100)
      (fin-out #x08812120)
      (cb-data #x08812140)
      (dl      #x08812200))
  (emit-words cb-code '(#xACA40000 #xACA60004 #x03E00008 #x00000000))
  (emit-words cb-data (list cb-code sig-out cb-code fin-out))
  (emit-words dl
              (list (gword 'signal :behavior #x01 :arg #x1234)      ; +0: SUSPEND
                    (gword 'end :arg 0)                             ; +4: pc-after-end = dl + 8
                    (gword 'signal :behavior #x03 :arg #x5678)      ; +8: PAUSE (delivered at next FINISH+END)
                    (gword 'end :arg 0)                             ; +12
                    (gword 'finish :arg 0)                          ; +16: delivers PAUSE callback
                    (gword 'end :arg 0)                             ; +20: pc-after-end = dl + 24
                    (gword 'finish :arg #xABCD)                     ; +24: FINISH
                    (gword 'end :arg 0)))                           ; +28: pc-after-end = dl + 32
  (ge-hle-reset)
  (let ((cbid (phle-scegesetcallback cb-data)))
    (check "sceGeSetCallback returns slot 0" cbid 0)
    ;; Default SDK (0): $a2 must be 0
    (w32 sig-out 0) (w32 (+ sig-out 4) #xDEAD)
    (w32 fin-out 0) (w32 (+ fin-out 4) #xDEAD)
    (phle-scekernelsetcompiledsdkversion 0)
    (let ((q (phle-scegelistenqueue dl 0 cbid 0)))
      (check "SIGNAL PAUSE stopped list in PAUSED (4)" (phle-scegelistsync q 1) 4)
      (check "SIGNAL PAUSE callback received id 0x5678" (r32 sig-out) #x5678)
      (check "SDK 0 callback $a2 = 0" (r32 (+ sig-out 4)) 0)
      (check "FINISH not yet called while paused" (r32 fin-out) 0)
      (check "sceGeContinue resumes paused list" (phle-scegecontinue) 0)
      (check "list DONE after continue" (phle-scegelistsync q 1) 0)
      (check "FINISH callback received id 0xABCD" (r32 fin-out) #xABCD)
      (check "SDK 0 FINISH $a2 = 0" (r32 (+ fin-out 4)) 0)
      (phle-scegedrawsync 0))
    ;; SDK 6.60 (#x06060010): $a2 must be PC right after END
    (phle-scekernelsetcompiledsdkversion #x06060010)
    (let ((q (phle-scegelistenqueue dl 0 cbid 0)))
      (check "SDK 6.60 SIGNAL PAUSE $a2 = dl+24" (r32 (+ sig-out 4)) (+ dl 24))
      (phle-scegecontinue)
      (check "SDK 6.60 FINISH $a2 = dl+32" (r32 (+ fin-out 4)) (+ dl 32))
      (check "list DONE" (phle-scegelistsync q 1) 0)
      (phle-scegedrawsync 0))
    (phle-scekernelsetcompiledsdkversion 0)
    (check "sceGeUnsetCallback succeeds" (phle-scegeunsetcallback cbid) 0)
    (check "double unset returns INVALID_ID" (phle-scegeunsetcallback cbid) #x80000100)))

;;; ---- 5. PspGeContext save/restore, Break(0/1), and GetMtx -------------------------------

(let ((ctx-buf  #x08813000)
      (ctx2-buf #x08813800)
      (mtx-buf  #x08814000)
      (args-buf #x08814100)
      (dl       #x08814200))
  (ge-hle-reset)
  ;; Sentinel at word 386 must remain untouched by sceGeSaveContext
  (dotimes (i 400) (w32 (+ ctx-buf (* i 4)) #xCCCCCCCC))
  (emit-words dl
              (list (gword 'lighting-enable :enable 1)
                    (gword 'world-matrix-number :index 0)
                    (gword 'world-matrix-data :data #x3F8000)
                    (gword 'finish :arg 0)
                    (gword 'end :arg 0)))
  ;; Run list with PspGeListArgs.context pointing to ctx-buf (saves before list, restores after)
  (emit-words args-buf (list 8 ctx-buf))
  (let ((q (phle-scegelistenqueue dl (+ dl 4) #xFFFFFFFF args-buf)))
    (check "busy SaveContext returns -1" (phle-scegesavecontext ctx2-buf) #xFFFFFFFF)
    (check "busy RestoreContext returns BUSY" (phle-scegerestorecontext ctx2-buf) #x80000021)
    (check "LIGHTINGENABLE set while stalled" (phle-scegegetcmd +ge-cmd-lighting-enable+) #x17000001)
    (check "saved context word 26 = LIGHTINGENABLE (17000000)" (r32 (+ ctx-buf (* 26 4))) #x17000000)
    (check "context word 386 sentinel untouched" (r32 (+ ctx-buf (* 386 4))) #xCCCCCCCC)
    ;; Break(0) pauses stalled list
    (check "sceGeBreak(0) returns qid" (phle-scegebreak 0 0) q)
    (check "second sceGeBreak(0) on paused returns BUSY" (phle-scegebreak 0 0) #x80000021)
    (check "SaveContext succeeds while paused" (phle-scegesavecontext ctx2-buf) 0)
    (check "sceGeContinue unpauses stalled list" (phle-scegecontinue) 0)
    ;; Unstall -> completes & automatically restores ctx-buf (LIGHTINGENABLE returns to 17000000)
    (phle-scegelistupdatestalladdr q 0)
    (check "PspGeListArgs.context restored LIGHTINGENABLE to 17000000"
           (phle-scegegetcmd +ge-cmd-lighting-enable+) #x17000000)
    ;; Manual RestoreContext from ctx2-buf restores LIGHTINGENABLE = 1
    (check "manual RestoreContext succeeds" (phle-scegerestorecontext ctx2-buf) 0)
    (check "manual RestoreContext restored LIGHTINGENABLE to 1"
           (phle-scegegetcmd +ge-cmd-lighting-enable+) #x17000001)
    ;; Run dl without context so WORLD mtx[0] persists for sceGeGetMtx
    (phle-scegelistenqueue dl 0 #xFFFFFFFF 0)
    (check "WORLD mtx[0] readable via sceGeGetMtx"
           (progn (phle-scegegetmtx +ge-matrix-world+ mtx-buf) (r32 mtx-buf))
           #x3F8000)
    (check "sceGeGetMtx invalid index" (phle-scegegetmtx 12 mtx-buf) #x80000102)
    (check "sceGeGetCmd invalid index" (phle-scegegetcmd 256) #x80000102)
    (check "sceGeGetStack idle returns 0" (phle-scegegetstack 0 mtx-buf) 0)
    (check "sceGeBreak invalid mode" (phle-scegebreak 2 0) #x80000107)
    (check "sceGeBreak invalid ptr" (phle-scegebreak 0 #x7FFFFFF0) #x80000023)
    (check "sceGeBreak empty queue returns ALREADY" (phle-scegebreak 1 0) #x80000020)
    (phle-scegedrawsync 0)))

;;; ---- MIPS test-code helpers for multi-threaded / callback HLE tests ---------------------

(defun m-lui (rt imm) (logior #x3C000000 (ash rt 16) (logand imm #xFFFF)))
(defun m-ori (rt rs imm) (logior #x34000000 (ash rs 21) (ash rt 16) (logand imm #xFFFF)))
(defun m-addiu (rt rs imm) (logior #x24000000 (ash rs 21) (ash rt 16) (logand imm #xFFFF)))
(defun m-lw (rt rs off) (logior #x8C000000 (ash rs 21) (ash rt 16) (logand off #xFFFF)))
(defun m-sw (rt rs off) (logior #xAC000000 (ash rs 21) (ash rt 16) (logand off #xFFFF)))
(defun m-sll (rd rt sa) (logior (ash rt 16) (ash rd 11) (ash sa 6)))
(defun m-addu (rd rs rt) (logior (ash rs 21) (ash rt 16) (ash rd 11) #x21))
(defun m-jal (target) (logior #x0C000000 (ldb (byte 26 2) target)))
(defun m-jr (rs) (logior (ash rs 21) #x08))
(defun m-beq (rs rt off) (logior #x10000000 (ash rs 21) (ash rt 16) (logand off #xFFFF)))
(defun m-bne (rs rt off) (logior #x14000000 (ash rs 21) (ash rt 16) (logand off #xFFFF)))
(defun m-bltz (rs off) (logior #x04000000 (ash rs 21) (logand off #xFFFF)))

(defun bind-test-stub (addr nid)
  (let ((idx *imp-count*))
    (setf (aref *imp-nid* idx) nid
          (aref *imp-lib* idx) #x08800000)
    (w32 addr #x03E00008)
    (w32 (+ addr 4) (logior (ash idx 6) #xC))
    (setq *imp-count* (+ idx 1))
    addr))

(defun write-cstr (addr s)
  (dotimes (i (length s))
    (hle-write 8 (logand (+ addr i) #x1FFFFFFF) (char-code (char s i))))
  (hle-write 8 (logand (+ addr (length s)) #x1FFFFFFF) 0)
  addr)

(defun reset-test-env ()
  (dotimes (i +max-threads+)
    (setf (aref *th-state* i) +th-free+ (aref *th-wait* i) +wt-none+
          (aref *th-wake* i) 0 (aref *th-susp* i) 0))
  (dotimes (i +ko-max+)
    (setf (aref *ko-type* i) 0))
  (setq *imp-count* 0 *cpu-stopped* 0 *cpu-faulted* 0
        *hle-resched* 0 *hle-switched* 0 *ge-cb-ret* 0
        *time-skipped* 0 *cpu-insns* 0 *cpu-eaten* 0 *th-cur* 0)
  (write-special-stubs)
  (mb-init #x08F00000 +ram-end+)
  (setf (mips-ic *cpu*) 1)
  (ge-hle-reset)
  nil)

;;; ---- 6. Nested GE callback thread-switch guard & deferred reschedule --------------------

(let* ((base       #x08820000)
       (data       #x08821000)
       (cb-fn      #x08820100)
       (worker-fn  #x08820200)
       (main-fn    #x08820300)
       (cb-data    (+ data 128))
       (dl         (+ data 256)))
  (reset-test-env)
  (let* ((stub-sig  (bind-test-stub (+ base 0)  #x3F53E640)) ; sceKernelSignalSema
         (stub-wait (bind-test-stub (+ base 8)  #x4E3A1105)) ; sceKernelWaitSema
         (stub-enq  (bind-test-stub (+ base 16) #xAB49E76A)) ; sceGeListEnQueue
         (stub-exit (bind-test-stub (+ base 24) #x05572A5F)) ; sceKernelExitGame
         (sem-name  (write-cstr (+ data 64) "gecbsem"))
         (wrk-name  (write-cstr (+ data 80) "gecbwrk"))
         (mai-name  (write-cstr (+ data 96) "gecbmai"))
         (sem-uid   (phle-scekernelcreatesema sem-name 0 0 1 0)))
    (flet ((append-ev (val)
             (list (m-lui 8 #x0882)
                   (m-ori 8 8 #x1000)
                   (m-lw 9 8 0)
                   (m-sll 10 9 2)
                   (m-addu 10 8 10)
                   (m-addiu 11 0 val)
                   (m-sw 11 10 4)
                   (m-addiu 9 9 1)
                   (m-sw 9 8 0))))
      ;; FINISH callback: signals semaphore waking high-prio worker, then logs event 1, returns.
      (emit-words cb-fn
                  (append
                   (list (m-addiu 29 29 -16) (m-sw 31 29 0)
                         (m-lui 8 #x0882) (m-ori 8 8 #x1000)
                         (m-lw 4 8 24) (m-addiu 5 0 1)
                         (m-jal stub-sig) 0)
                   (append-ev 1)
                   (list (m-lw 31 29 0) (m-addiu 29 29 16)
                         (m-addiu 2 0 0) (m-jr 31) 0)))
      ;; Worker (prio 16): waits on sema, clobbers $s0, logs event 2, returns.
      (emit-words worker-fn
                  (append
                   (list (m-addiu 29 29 -16) (m-sw 31 29 0)
                         (m-lui 8 #x0882) (m-ori 8 8 #x1000)
                         (m-lw 4 8 24) (m-addiu 5 0 1) (m-addiu 6 0 0)
                         (m-jal stub-wait) 0
                         (m-lui 16 #xDEAD) (m-ori 16 16 #x9999))
                   (append-ev 2)
                   (list (m-lw 31 29 0) (m-addiu 29 29 16)
                         (m-addiu 2 0 0) (m-jr 31) 0)))
      ;; Main (prio 32): sets $s0=#xCAFE1234, calls sceGeListEnQueue, saves $s0 & $v0, logs event 3, exits.
      (emit-words main-fn
                  (append
                   (list (m-lui 16 #xCAFE) (m-ori 16 16 #x1234)
                         (m-lui 8 #x0882) (m-ori 8 8 #x1000)
                         (m-lw 4 8 28) (m-addiu 5 0 0) (m-lw 6 8 32) (m-addiu 7 0 0)
                         (m-jal stub-enq) 0
                         (m-lui 8 #x0882) (m-ori 8 8 #x1000)
                         (m-sw 16 8 16) (m-sw 2 8 20))
                   (append-ev 3)
                   (list (m-jal stub-exit) 0))))
    (emit-words dl (list (gword 'ambient-color :r #x12 :g #x34 :b #x56)
                         (gword 'finish :arg #x0001)
                         (gword 'end :arg 0)))
    (emit-words cb-data (list 0 0 cb-fn 0))
    (let ((cbid (phle-scegesetcallback cb-data)))
      (w32 (+ data 0) 0)
      (w32 (+ data 4) 0) (w32 (+ data 8) 0) (w32 (+ data 12) 0)
      (w32 (+ data 16) 0) (w32 (+ data 20) 0)
      (w32 (+ data 24) sem-uid)
      (w32 (+ data 28) dl)
      (w32 (+ data 32) cbid)
      (let* ((w-uid (th-create wrk-name worker-fn 16 #x4000 (logior +th-attr-user+ #xFF)))
             (m-uid (th-create mai-name main-fn 32 #x4000 (logior +th-attr-user+ #xFF)))
             (w-slot (th-slot w-uid))
             (m-slot (th-slot m-uid)))
        (th-start w-slot 0 0 +stub-base+)
        (th-start m-slot 0 0 +stub-base+)
        (setq *th-cur* w-slot)
        (ctx-load w-slot)
        (setf (mips-ic *cpu*) 1)
        (cpu-run 200000)
        (check "cb deferred resched: 3 events recorded" (r32 (+ data 0)) 3)
        (check "cb deferred resched: cb finishes before woken thread runs" (r32 (+ data 4)) 1)
        (check "cb deferred resched: woken thread runs after outer HLE returns" (r32 (+ data 8)) 2)
        (check "cb deferred resched: main resumes after woken thread" (r32 (+ data 12)) 3)
        (check "cb deferred resched: main $s0 uncorrupted" (r32 (+ data 16)) #xCAFE1234)
        (check "cb deferred resched: outer EnQueue $v0 = qid" (r32 (+ data 20)) #x00010000)))))

;; 6B: Runaway callback hitting instruction cap fails loud (logs + stops/faults CPU)
(let ((cb-loop #x08820400)
      (cb-data #x08821200)
      (dl      #x08821240))
  (reset-test-env)
  (setf (aref *th-stack* 0) #x09FF0000
        (aref *th-stack-size* 0) #x10000
        (aref *th-gp* 0) #x08900000
        (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000
        *th-cur* 0)
  (emit-words cb-loop (list (m-beq 0 0 -1) 0))
  (emit-words cb-data (list 0 0 cb-loop 0))
  (emit-words dl (list (gword 'finish :arg 0) (gword 'end :arg 0)))
  (let ((cbid (phle-scegesetcallback cb-data))
        (saved-lim *ge-cb-insn-limit*))
    (setq *ge-cb-insn-limit* 1000)
    (phle-scegelistenqueue dl 0 cbid 0)
    (setq *ge-cb-insn-limit* saved-lim)
    (check "runaway cb stops CPU" *cpu-stopped* 1)
    (check "runaway cb faults CPU" *cpu-faulted* 1)
    (check "runaway cb restored cb-depth to 0" *ge-cb-depth* 0)))

;; 6C: SIGNAL CALL stack overflow logs and skips jump instead of corrupting return stack
(let ((args-buf #x08821300)
      (dl-main  #x08821340)
      (dl-sub1  #x08821380)
      (dl-sub2  #x088213C0))
  (reset-test-env)
  (setf (aref *th-stack* 0) #x09FF0000
        (aref *th-stack-size* 0) #x10000
        (aref *th-gp* 0) #x08900000
        (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000
        *th-cur* 0)
  ;; numStacks = 1, stacks = 0
  (emit-words args-buf (list 16 0 1 0))
  (emit-words dl-main (list (gword 'signal :behavior #x11 :arg (ash dl-sub1 -16))
                            (gword 'end :arg (logand dl-sub1 #xFFFF))
                            (gword 'finish :arg 0)
                            (gword 'end :arg 0)))
  (emit-words dl-sub1 (list (gword 'ambient-color :r #x11)
                            ;; 2nd nested SIGNAL CALL overflows cap=1 -> must be skipped
                            (gword 'signal :behavior #x11 :arg (ash dl-sub2 -16))
                            (gword 'end :arg (logand dl-sub2 #xFFFF))
                            (gword 'signal :behavior #x12 :arg 0)
                            (gword 'end :arg 0)))
  (emit-words dl-sub2 (list (gword 'ambient-alpha :alpha #xEE)
                            (gword 'signal :behavior #x12 :arg 0)
                            (gword 'end :arg 0)))
  (let ((q (phle-scegelistenqueue dl-main 0 #xFFFFFFFF args-buf)))
    (check "SIGNAL CALL overflow list completes" (phle-scegelistsync q 1) 0)
    (check "SIGNAL CALL depth 1 ran" (phle-scegegetcmd +ge-cmd-ambient-color+) (gword 'ambient-color :r #x11))
    (check "SIGNAL CALL overflow skipped depth 2"
           (phle-scegegetcmd +ge-cmd-ambient-alpha+) (ash +ge-cmd-ambient-alpha+ 24))
    (phle-scegedrawsync 0)))

;;; ---- 7. 1,000,000 command step cap saves PC, logs once, and resumes on Sync -------------

(let ((dl #x08A00000))
  (reset-test-env)
  (setf (aref *th-stack* 0) #x09FF0000
        (aref *th-stack-size* 0) #x10000
        (aref *th-gp* 0) #x08900000
        (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000
        *th-cur* 0)
  ;; 1,000,010 NOPs followed by ambient-color + FINISH + END
  (guest-zero (logand dl #x1FFFFFFF) (* 1000016 4))
  (let ((tail (+ dl (* 1000010 4))))
    (emit-words tail (list (gword 'ambient-color :r #x77 :g #x88 :b #x99)
                           (gword 'finish :arg 0)
                           (gword 'end :arg 0)))
    (let ((q (phle-scegelistenqueue dl 0 #xFFFFFFFF 0)))
      (check "cap list paused at kick cap (DRAWING=2)" (phle-scegelistsync q 1) 2)
      (check "cap list saved PC at 1,000,000th cmd"
             (aref *dl-pc* (ge-qid->slot q)) (+ dl (* 1000000 4)))
      (check "cap list tail cmd not run before sync"
             (phle-scegegetcmd +ge-cmd-ambient-color+) (ash +ge-cmd-ambient-color+ 24))
      (check "ListSync(q, 0) resumes from saved PC and completes" (phle-scegelistsync q 0) 0)
      (check "cap list tail cmd ran after ListSync"
             (phle-scegegetcmd +ge-cmd-ambient-color+) (gword 'ambient-color :r #x77 :g #x88 :b #x99))
      (check "cap list did not deadlock CPU" *cpu-stopped* 0)
      (phle-scegedrawsync 0))
    ;; Second capped list completed via DrawSync(0)
    (setq *cpu-stopped* 0)
    (emit-words tail (list (gword 'ambient-alpha :alpha #x5A)
                           (gword 'finish :arg 0)
                           (gword 'end :arg 0)))
    (let ((q2 (phle-scegelistenqueue dl 0 #xFFFFFFFF 0)))
      (check "cap list 2 saved PC at 1,000,000th cmd"
             (aref *dl-pc* (ge-qid->slot q2)) (+ dl (* 1000000 4)))
      (check "DrawSync(0) resumes from saved PC and completes" (phle-scegedrawsync 0) 0)
      (check "cap list 2 tail cmd ran after DrawSync"
             (phle-scegegetcmd +ge-cmd-ambient-alpha+) (gword 'ambient-alpha :alpha #x5A))
      (check "cap list 2 did not deadlock CPU" *cpu-stopped* 0))))

;;; ---- 8. VRAM mirror resolution (psp-map) & bounds checks (guest-range-p) ----------------

(let ((dl-phys  #x04001000)
      (dl-mir1  #x04201000)
      (ctx-phys #x04002000)
      (ctx-mir1 #x04202000)
      (ctx-mir2 #x44402000)
      (mtx-phys #x04003000)
      (mtx-mir1 #x04203000))
  (reset-test-env)
  (setf (aref *th-stack* 0) #x09FF0000
        (aref *th-stack-size* 0) #x10000
        (aref *th-gp* 0) #x08900000
        (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000
        *th-cur* 0)
  (emit-words dl-phys
              (list (gword 'lighting-enable :enable 1)
                    (gword 'world-matrix-number :index 0)
                    (gword 'world-matrix-data :data #x3F8000)
                    (gword 'finish :arg 0)
                    (gword 'end :arg 0)))
  (let ((q (phle-scegelistenqueue dl-mir1 (+ dl-mir1 4) #xFFFFFFFF 0)))
    (check "VRAM mirror list stalled after 1st cmd" (phle-scegelistsync q 1) 3)
    (check "VRAM mirror 1st cmd ran" (phle-scegegetcmd +ge-cmd-lighting-enable+) #x17000001)
    (check "VRAM mirror unstall succeeds" (phle-scegelistupdatestalladdr q 0) 0)
    (check "VRAM mirror list completed" (phle-scegelistsync q 1) 0)
    (phle-scegedrawsync 0))
  ;; SaveContext to VRAM mirror 1, verify physical VRAM, restore from uncached VRAM mirror 2
  (check "SaveContext to VRAM mirror 1 succeeds" (phle-scegesavecontext ctx-mir1) 0)
  (check "SaveContext wrote physical VRAM word 26" (r32 (+ ctx-phys (* 26 4))) #x17000001)
  (setf (aref (ge-cmds *ge*) +ge-cmd-lighting-enable+) #x17000000)
  (check "RestoreContext from uncached VRAM mirror 2 succeeds" (phle-scegerestorecontext ctx-mir2) 0)
  (check "RestoreContext restored LIGHTINGENABLE" (phle-scegegetcmd +ge-cmd-lighting-enable+) #x17000001)
  ;; GetMtx to VRAM mirror 1 writes physical VRAM
  (w32 mtx-phys 0)
  (check "GetMtx to VRAM mirror 1 succeeds" (phle-scegegetmtx +ge-matrix-world+ mtx-mir1) 0)
  (check "GetMtx wrote physical VRAM" (r32 mtx-phys) #x3F8000)
  ;; Out-of-range and boundary-crossing pointers return INVALID_POINTER (#x80000103)
  (check "EnQueue unmapped list rejected" (phle-scegelistenqueue #x10000000 0 #xFFFFFFFF 0) #x80000103)
  (check "SaveContext unmapped rejected" (phle-scegesavecontext #x10000000) #x80000103)
  (check "RestoreContext unmapped rejected" (phle-scegerestorecontext #x10000000) #x80000103)
  (check "SaveContext past RAM end rejected" (phle-scegesavecontext #x09FFFE00) #x80000103)
  (check "GetMtx unmapped rejected" (phle-scegegetmtx +ge-matrix-world+ #x10000000) #x80000103)
  (check "GetMtx crossing VRAM mirror boundary rejected"
         (phle-scegegetmtx +ge-matrix-projection+ #x041FFFE0) #x80000103))

;;; ---- 9. 64-slot pool reclamation: 100 ListSync-only + 100 blocking DrawSync(0) ----------

;; 9A: 100 lists using ONLY sceGeListSync(id, 0) (no DrawSync(0))
(let ((dl #x08831100) (ok 0))
  (reset-test-env)
  (setf (aref *th-stack* 0) #x09FF0000
        (aref *th-stack-size* 0) #x10000
        (aref *th-gp* 0) #x08900000
        (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000
        *th-cur* 0)
  (emit-words dl (list (gword 'ambient-color :r #x42)
                       (gword 'finish :arg 0)
                       (gword 'end :arg 0)))
  (dotimes (i 100)
    (let ((q (phle-scegelistenqueue dl 0 #xFFFFFFFF 0)))
      (when (and (>= q #x00010000) (< q #x00010040) (= (phle-scegelistsync q 0) 0))
        (setq ok (+ ok 1)))))
  (check "100 lists using only ListSync(id, 0) succeed" ok 100))

;; 9B: 100 lists with DrawSync(0) blocking while another thread unblocks the stall
(let* ((base       #x08830000)
       (data       #x08831000)
       (draw-fn    #x08830100)
       (unblock-fn #x08830200)
       (dl         #x08831100))
  (reset-test-env)
  (let* ((stub-sig      (bind-test-stub (+ base 0)  #x3F53E640)) ; sceKernelSignalSema
         (stub-wait     (bind-test-stub (+ base 8)  #x4E3A1105)) ; sceKernelWaitSema
         (stub-enq      (bind-test-stub (+ base 16) #xAB49E76A)) ; sceGeListEnQueue
         (stub-drawsync (bind-test-stub (+ base 24) #xB287BD61)) ; sceGeDrawSync
         (stub-unstall  (bind-test-stub (+ base 32) #xE0D68148)) ; sceGeListUpdateStallAddr
         (stub-exit     (bind-test-stub (+ base 40) #x05572A5F)) ; sceKernelExitGame
         (sem-name      (write-cstr (+ data 64) "ds4sem"))
         (ubl-name      (write-cstr (+ data 80) "ds4ubl"))
         (drw-name      (write-cstr (+ data 96) "ds4drw"))
         (sem-uid       (phle-scekernelcreatesema sem-name 0 0 1 0)))
    (emit-words dl (list (gword 'ambient-color :r #x42)
                         (gword 'finish :arg 0)
                         (gword 'end :arg 0)))
    ;; Main (prio 32): loops 100x: EnQueue(stalled) -> SignalSema -> DrawSync(0) [blocks!]
    (emit-words draw-fn
                (list (m-lui 18 #x0883) (m-ori 18 18 #x1000)
                      (m-addiu 16 0 0) (m-addiu 17 0 100)
                      ;; loop (idx 4):
                      (m-lw 4 18 16) (m-lw 5 18 20) (m-addiu 6 0 -1) (m-addiu 7 0 0)
                      (m-jal stub-enq) 0
                      (m-bltz 2 15) 0               ; idx 10 -> fail at idx 26
                      (m-sw 2 18 8)                 ; cur-qid = q
                      (m-lw 4 18 12) (m-addiu 5 0 1)
                      (m-jal stub-sig) 0
                      (m-addiu 4 0 0)
                      (m-jal stub-drawsync) 0       ; blocks until unblocker unstalls
                      (m-addiu 16 16 1) (m-sw 16 18 0)
                      (m-bne 16 17 -19) 0           ; idx 22 -> loop at idx 4
                      (m-jal stub-exit) 0           ; idx 24: done
                      (m-sw 2 18 4)                 ; idx 26: fail: last-err = $v0
                      (m-jal stub-exit) 0))
    ;; Unblocker (prio 40): loops: WaitSema -> UpdateStallAddr(cur-qid, 0)
    (emit-words unblock-fn
                (list (m-lui 16 #x0883) (m-ori 16 16 #x1000)
                      ;; loop (idx 2):
                      (m-lw 4 16 12) (m-addiu 5 0 1) (m-addiu 6 0 0)
                      (m-jal stub-wait) 0
                      (m-lw 4 16 8) (m-addiu 5 0 0)
                      (m-jal stub-unstall) 0
                      (m-beq 0 0 -10) 0))           ; idx 11 -> loop at idx 2
    (w32 (+ data 0) 0) (w32 (+ data 4) 0) (w32 (+ data 8) 0)
    (w32 (+ data 12) sem-uid) (w32 (+ data 16) dl) (w32 (+ data 20) (+ dl 4))
    (let* ((d-uid (th-create drw-name draw-fn 32 #x4000 (logior +th-attr-user+ #xFF)))
           (u-uid (th-create ubl-name unblock-fn 40 #x4000 (logior +th-attr-user+ #xFF)))
           (d-slot (th-slot d-uid))
           (u-slot (th-slot u-uid)))
      (th-start d-slot 0 0 +stub-base+)
      (th-start u-slot 0 0 +stub-base+)
      (setq *th-cur* d-slot)
      (ctx-load d-slot)
      (setf (mips-ic *cpu*) 1)
      (cpu-run 2000000)
      (check "100 blocking DrawSync(0) lists completed" (r32 (+ data 0)) 100)
      (check "100 blocking DrawSync(0) had zero enqueue error" (r32 (+ data 4)) 0)
      (check "blocking DrawSync(0) reclaimed all 64 slots" *dl-free-count* 64))))

;;; ---- 10. ge-invoke-cb logs once on unmapped callback and nesting overflow (#6467) --------

(let* ((data #x08840000)
       (cb-data (+ data 0))
       (dl (+ data 64)))
  (reset-test-env)
  (setf (aref *th-stack* 0) #x09FF0000
        (aref *th-stack-size* 0) #x10000
        (aref *th-gp* 0) #x08900000
        (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000)
  ;; Unmapped callback address: invoke twice, should log only once.
  (w32 (+ cb-data 0) 0) (w32 (+ cb-data 4) 0)
  (w32 (+ cb-data 8) #x12340000) (w32 (+ cb-data 12) 0)
  (let ((cbid (phle-scegesetcallback cb-data)))
    (emit-words dl (list (gword :finish :arg 1) (gword :end :arg 0)))
    (phle-scegelistenqueue dl 0 cbid 0)
    (phle-scegelistenqueue dl 0 cbid 0)
    (check "unmapped cb logged flag set" *ge-cb-bad-addr-logged* 1)
    (phle-scegeunsetcallback cbid))
  ;; Nesting depth > 4: simulate depth 4 and invoke valid callback twice, should log once.
  (let ((cb-fn #x08840200))
    (emit-words cb-fn (list (m-jr 31) 0))
    (w32 (+ cb-data 8) cb-fn)
    (let ((cbid (phle-scegesetcallback cb-data)))
      (setq *ge-cb-depth* +ge-cb-nest-max+)
      (ge-invoke-cb #x00010000 cb-fn 1 0 (+ dl 8))
      (ge-invoke-cb #x00010000 cb-fn 2 0 (+ dl 8))
      (setq *ge-cb-depth* 0)
      (check "nesting overflow logged flag set" *ge-cb-nest-logged* 1)
      (phle-scegeunsetcallback cbid))))

;;; ---- 11. Blocking kernel waits return ILLEGAL_CONTEXT inside GE callbacks (#6467) --------

(let* ((base   #x08841000)
       (data   #x08842000)
       (cb-fn  #x08841200)
       (cb-dat (+ data 0))
       (dl     (+ data 64)))
  (reset-test-env)
  (let* ((stub-wsema  (bind-test-stub (+ base 0)  #x4E3A1105)) ; sceKernelWaitSema
         (stub-delay  (bind-test-stub (+ base 8)  #xCEADEB47)) ; sceKernelDelayThread
         (stub-sleep  (bind-test-stub (+ base 16) #x9ACE131E)) ; sceKernelSleepThread
         (stub-wevf   (bind-test-stub (+ base 24) #x402FCF22)) ; sceKernelWaitEventFlag
         (stub-lmtx   (bind-test-stub (+ base 32) #xB011B11F)) ; sceKernelLockMutex
         (stub-vblank (bind-test-stub (+ base 40) #x984C27E7)) ; sceDisplayWaitVblankStart
         (sem-name    (write-cstr (+ data 256) "cbsem"))
         (evf-name    (write-cstr (+ data 272) "cbevf"))
         (mtx-name    (write-cstr (+ data 288) "cbmtx"))
         (sem-uid     (phle-scekernelcreatesema sem-name 0 1 1 0))
         (evf-uid     (phle-scekernelcreateeventflag evf-name 0 1 0))
         (mtx-uid     (phle-scekernelcreatemutex mtx-name 0 0 0)))
    ;; Dummy current thread 0 with stack + wakeup pending.
    (setf (aref *th-state* 0) +th-ready+ (aref *th-uid* 0) #x100101
          (aref *th-stack* 0) #x09FF0000 (aref *th-stack-size* 0) #x10000
          (aref *th-gp* 0) #x08900000 (aref *th-wakeups* 0) 1
          (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000)
    ;; Callback invokes all 6 blocking waits and stores their $v0 results at data+128..+148.
    (emit-words cb-fn
                (list (m-addiu 29 29 -32) (m-sw 31 29 0) (m-sw 16 29 4)
                      (m-lui 16 #x0884) (m-ori 16 16 #x2000)
                      ;; WaitSema(sem-uid, 1, 0)
                      (m-lw 4 16 160) (m-addiu 5 0 1) (m-addiu 6 0 0)
                      (m-jal stub-wsema) 0
                      (m-sw 2 16 128)
                      ;; DelayThread(1000)
                      (m-addiu 4 0 1000)
                      (m-jal stub-delay) 0
                      (m-sw 2 16 132)
                      ;; SleepThread()
                      (m-jal stub-sleep) 0
                      (m-sw 2 16 136)
                      ;; WaitEventFlag(evf-uid, 1, 0, 0, 0)
                      (m-lw 4 16 164) (m-addiu 5 0 1) (m-addiu 6 0 0) (m-addiu 7 0 0)
                      (m-addiu 8 0 0)
                      (m-jal stub-wevf) 0
                      (m-sw 2 16 140)
                      ;; LockMutex(mtx-uid, 1, 0)
                      (m-lw 4 16 168) (m-addiu 5 0 1) (m-addiu 6 0 0)
                      (m-jal stub-lmtx) 0
                      (m-sw 2 16 144)
                      ;; WaitVblankStart()
                      (m-jal stub-vblank) 0
                      (m-sw 2 16 148)
                      (m-lw 16 29 4) (m-lw 31 29 0) (m-addiu 29 29 32)
                      (m-jr 31) 0))
    (w32 (+ data 160) sem-uid)
    (w32 (+ data 164) evf-uid)
    (w32 (+ data 168) mtx-uid)
    (w32 (+ cb-dat 0) 0) (w32 (+ cb-dat 4) 0)
    (w32 (+ cb-dat 8) cb-fn) (w32 (+ cb-dat 12) 0)
    (let ((cbid (phle-scegesetcallback cb-dat)))
      (emit-words dl (list (gword :finish :arg 1) (gword :end :arg 0)))
      (phle-scegelistenqueue dl 0 cbid 0)
      (check "WaitSema in GE cb -> ILLEGAL_CONTEXT" (r32 (+ data 128)) +sce-error-illegal-context+)
      (check "DelayThread in GE cb -> ILLEGAL_CONTEXT" (r32 (+ data 132)) +sce-error-illegal-context+)
      (check "SleepThread in GE cb -> ILLEGAL_CONTEXT" (r32 (+ data 136)) +sce-error-illegal-context+)
      (check "WaitEventFlag in GE cb -> ILLEGAL_CONTEXT" (r32 (+ data 140)) +sce-error-illegal-context+)
      (check "LockMutex in GE cb -> ILLEGAL_CONTEXT" (r32 (+ data 144)) +sce-error-illegal-context+)
      (check "WaitVblankStart in GE cb -> ILLEGAL_CONTEXT" (r32 (+ data 148)) +sce-error-illegal-context+)
      (phle-scegeunsetcallback cbid))))

;;; ---- 12. sceGeBreak(0) + sceGeListEnQueueHead state transitions (#6467) ------------------

(let* ((dl-a #x08843000)
       (dl-b #x08843100))
  (reset-test-env)
  (emit-words dl-a (list (gword 'ambient-color :r #x11 :g #x22 :b #x33)
                         (gword 'ambient-alpha :alpha #x44)
                         (gword 'finish :arg 0)
                         (gword 'end :arg 0)))
  (emit-words dl-b (list (gword 'material-emissive :r #x55)
                         (gword 'finish :arg 0)
                         (gword 'end :arg 0)))
  ;; Enqueue A stalled after 1st command, then Break(0) -> A is PAUSED (4).
  (let ((qa (phle-scegelistenqueue dl-a (+ dl-a 4) #xFFFFFFFF 0)))
    (check "Break(0) on stalled A returns qa" (phle-scegebreak 0 0) qa)
    (check "A state after Break(0) = PAUSED (4)" (phle-scegelistsync qa 1) 4)
    ;; EnQueueHead(B): B is PAUSED (4), A transitions to QUEUED (1), DeQueue(A) -> BUSY.
    (let ((qb (phle-scegelistenqueuehead dl-b 0 #xFFFFFFFF 0)))
      (check "EnQueueHead B starts PAUSED (4)" (phle-scegelistsync qb 1) 4)
      (check "A behind EnQueueHead B transitions to QUEUED (1)" (phle-scegelistsync qa 1) 1)
      (check "DeQueue started A behind B returns BUSY" (phle-scegelistdequeue qa) +ge-err-busy+)
      ;; Continue: B completes (material-emissive), then A automatically resumes to STALL (3).
      (check "Continue runs B then resumes A" (phle-scegecontinue) 0)
      (check "B completed after Continue" (phle-scegelistsync qb 1) 0)
      (check "B command ran (material-emissive)" (phle-scegegetcmd #x54)
             (gword 'material-emissive :r #x55))
      (check "A resumed to STALL (3) after B finished" (phle-scegelistsync qa 1) 3)
      ;; Unstall A -> A completes (ambient-alpha).
      (check "Unstall A succeeds" (phle-scegelistupdatestalladdr qa 0) 0)
      (check "A completed after unstall" (phle-scegelistsync qa 1) 0)
      (check "A 2nd cmd ran (ambient-alpha)" (phle-scegegetcmd #x58)
             (gword 'ambient-alpha :alpha #x44)))))

;; Also verify Break(0) + EnQueueHead(B) + DeQueue(B) restores A to PAUSED (4).
(let* ((dl-a #x08843200)
       (dl-b #x08843300))
  (reset-test-env)
  (emit-words dl-a (list (gword 'ambient-color :r #x11 :g #x22 :b #x33)
                         (gword 'finish :arg 0) (gword 'end :arg 0)))
  (emit-words dl-b (list (gword 'material-emissive :r #x55)
                         (gword 'finish :arg 0) (gword 'end :arg 0)))
  (let ((qa (phle-scegelistenqueue dl-a (+ dl-a 4) #xFFFFFFFF 0)))
    (phle-scegebreak 0 0)
    (let ((qb (phle-scegelistenqueuehead dl-b 0 #xFFFFFFFF 0)))
      (check "DeQueue unstarted B succeeds" (phle-scegelistdequeue qb) 0)
      (check "A restored to PAUSED (4) after B dequeued" (phle-scegelistsync qa 1) 4)
      (check "Continue resumes A to STALL" (phle-scegecontinue) 0)
      (check "A is STALL (3)" (phle-scegelistsync qa 1) 3)
      (phle-scegelistupdatestalladdr qa 0)
      (check "A completed" (phle-scegelistsync qa 1) 0))))

;;; ---- 13. Async GE interrupt/callback delivery timing (#6467) -----------------------------

;; 13a. ge/intrsuspend: SuspendIntr defers FINISH/callback until ResumeIntr.
(let* ((data   #x08844000)
       (cb-fn  #x08844100)
       (cb-dat (+ data 0))
       (dl     (+ data 64)))
  (reset-test-env)
  (setf (aref *th-stack* 0) #x09FF0000 (aref *th-stack-size* 0) #x10000
        (aref *th-gp* 0) #x08900000 (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000)
  ;; Finish callback writes $a0 to data+128.
  (emit-words cb-fn (list (m-lui 8 #x0884) (m-ori 8 8 #x4000)
                          (m-sw 4 8 128) (m-jr 31) 0))
  (w32 (+ data 128) 0)
  (w32 (+ cb-dat 0) 0) (w32 (+ cb-dat 4) 0)
  (w32 (+ cb-dat 8) cb-fn) (w32 (+ cb-dat 12) 0)
  (let* ((cbid (phle-scegesetcallback cb-dat))
         (intr (phle-scekernelcpususpendintr)))
    (emit-words dl (list (gword 'ambient-color :r #xAA :g #xBB :b #xCC)
                         (gword 'finish :arg #x4242)
                         (gword 'end :arg 0)))
    (let ((q (phle-scegelistenqueue dl 0 cbid 0)))
      (check "intrsuspend: pre-FINISH cmd ran" (phle-scegegetcmd #x55)
             (gword 'ambient-color :r #xAA :g #xBB :b #xCC))
      (check "intrsuspend: list stays DRAWING (2) while intr off" (phle-scegelistsync q 1) 2)
      (check "intrsuspend: callback deferred while intr off" (r32 (+ data 128)) 0)
      (phle-scekernelcpuresumeintr intr)
      (check "intrsuspend: list DONE (0) after ResumeIntr" (phle-scegelistsync q 1) 0)
      (check "intrsuspend: callback ran after ResumeIntr" (r32 (+ data 128)) #x4242))
    (phle-scegeunsetcallback cbid)))

;; 13b. SIGNAL_HANDLER_CONTINUE: GE continues past SIGNAL before callback runs, FIFO before FINISH.
(let* ((base   #x08845000)
       (data   #x08846000)
       (sig-fn #x08845100)
       (fin-fn #x08845200)
       (cb-dat (+ data 0))
       (dl     (+ data 64)))
  (reset-test-env)
  (setf (aref *th-stack* 0) #x09FF0000 (aref *th-stack-size* 0) #x10000
        (aref *th-gp* 0) #x08900000 (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000)
  (let ((stub-getcmd (bind-test-stub (+ base 0) #xDC93CFEF))) ; sceGeGetCmd
    ;; sig-fn: reads GE cmd #x55 (ambient-color), stores at data+128, appends $a0 to log at data+132.
    (emit-words sig-fn (list (m-addiu 29 29 -16) (m-sw 31 29 0) (m-sw 16 29 4) (m-sw 17 29 8)
                             (m-addu 17 4 0)
                             (m-lui 16 #x0884) (m-ori 16 16 #x6000)
                             (m-addiu 4 0 #x55) (m-jal stub-getcmd) 0
                             (m-sw 2 16 128)
                             (m-lw 8 16 132) (m-sll 9 8 2) (m-addu 10 16 9)
                             (m-sw 17 10 136) (m-addiu 8 8 1) (m-sw 8 16 132)
                             (m-lw 17 29 8) (m-lw 16 29 4) (m-lw 31 29 0) (m-addiu 29 29 16)
                             (m-jr 31) 0))
    ;; fin-fn: appends $a0 to log at data+132.
    (emit-words fin-fn (list (m-lui 16 #x0884) (m-ori 16 16 #x6000)
                             (m-lw 8 16 132) (m-sll 9 8 2) (m-addu 10 16 9)
                             (m-sw 4 10 136) (m-addiu 8 8 1) (m-sw 8 16 132)
                             (m-jr 31) 0))
    (w32 (+ data 128) 0) (w32 (+ data 132) 0)
    (w32 (+ cb-dat 0) sig-fn) (w32 (+ cb-dat 4) 0)
    (w32 (+ cb-dat 8) fin-fn) (w32 (+ cb-dat 12) 0)
    (let ((cbid (phle-scegesetcallback cb-dat)))
      (emit-words dl (list (gword 'signal :behavior #x02 :arg #x1111)
                           (gword 'end :arg 0)
                           (gword 'ambient-color :r #x12 :g #x34 :b #x56)
                           (gword 'finish :arg #x2222)
                           (gword 'end :arg 0)))
      (phle-scegelistenqueue dl 0 cbid 0)
      (check "CONTINUE cb saw post-SIGNAL GE cmd (ambient-color)"
             (r32 (+ data 128)) (gword 'ambient-color :r #x12 :g #x34 :b #x56))
      (check "CONTINUE + FINISH delivered 2 callbacks" (r32 (+ data 132)) 2)
      (check "CONTINUE cb ran first (0x1111)" (r32 (+ data 136)) #x1111)
      (check "FINISH cb ran second (0x2222)" (r32 (+ data 140)) #x2222)
      (phle-scegeunsetcallback cbid))))

;; 13c. SIGNAL_HANDLER_PAUSE + stall + UpdateStallAddr resumes to FINISH and delivers PAUSE cb.
(let* ((data   #x08847000)
       (sig-fn #x08847100)
       (cb-dat (+ data 0))
       (dl     (+ data 64)))
  (reset-test-env)
  (setf (aref *th-stack* 0) #x09FF0000 (aref *th-stack-size* 0) #x10000
        (aref *th-gp* 0) #x08900000 (aref (mips-gpr *cpu*) (psp-sp-reg)) #x09FEF000)
  (emit-words sig-fn (list (m-lui 8 #x0884) (m-ori 8 8 #x7000)
                           (m-sw 4 8 128) (m-jr 31) 0))
  (w32 (+ data 128) 0)
  (w32 (+ cb-dat 0) sig-fn) (w32 (+ cb-dat 4) 0)
  (w32 (+ cb-dat 8) 0) (w32 (+ cb-dat 12) 0)
  (let ((cbid (phle-scegesetcallback cb-dat)))
    (emit-words dl (list (gword 'signal :behavior #x03 :arg #x3333)
                         (gword 'end :arg 0)
                         (gword 'finish :arg 0)
                         (gword 'end :arg 0)
                         (gword 'finish :arg 0)
                         (gword 'end :arg 0)))
    (let ((q (phle-scegelistenqueue dl (+ dl 8) cbid 0)))
      (check "PAUSE+stall: list state PAUSED (4)" (phle-scegelistsync q 1) 4)
      (check "PAUSE+stall: DrawSync(1) = STALL (3)" (phle-scegedrawsync 1) 3)
      (check "PAUSE+stall: Continue returns BUSY before FINISH" (phle-scegecontinue) +ge-err-busy+)
      (check "PAUSE+stall: UpdateStallAddr(0) succeeds" (phle-scegelistupdatestalladdr q 0) 0)
      (check "PAUSE+stall: PAUSE cb delivered with 0x3333" (r32 (+ data 128)) #x3333)
      (check "PAUSE+stall: list still PAUSED (4) after PAUSE cb" (phle-scegelistsync q 1) 4)
      (check "PAUSE+stall: Continue finishes list" (phle-scegecontinue) 0)
      (check "PAUSE+stall: list DONE (0)" (phle-scegelistsync q 1) 0))
    (phle-scegeunsetcallback cbid)))

(if (= *fails* 0)
    (format t "all psp_ge_hle checks passed~%")
    (error "~D psp_ge_hle checks FAILED" *fails*))
