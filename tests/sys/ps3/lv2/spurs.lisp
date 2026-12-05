;; cellSpurs: an instance, a taskset, tasks (small SPU ELFs assembled here)
;; run by the SPU pool, the taskset's system calls (exit, wait for a
;; signal), signals from the PPU, SPU events to an LV2 queue, an event flag
;; a PPU thread waits on, and the PPU push of an ANY2ANY LF queue waking
;; the task registered as its waiter.

(in-package :sys.ps3.lv2)

(hle-reset)
(defparameter *m* #x00200000)
(defparameter *spurs* (+ *m* #x1000))
(defparameter *taskset* (+ *m* #x3000))
(defparameter *res* (+ *m* #xC000))       ; what the tasks write back, 0x40 apart

;;; SPU code of the tasks

(defun spu-syscall (n)
  "call the taskset's system call N: its address is the word at 0xC4 of the
   policy module context whose address is at LS 0x2FB8"
  `((lqa 70 #x2FB0) (rotqbyi 70 70 8) (lqd 71 #xC0 70) (rotqbyi 71 71 4) (il 3 ,n) (bisl 0 71)))

(defun spu-exit (code)
  "the task's exit code at LS 0x2FD0, then the EXIT call"
  `((il 72 ,code) (ila 73 #x2FD0) (lqa 74 #x2FD0) (cwd 75 0 73) (shufb 74 72 74 75) (stqa 74 #x2FD0)
    ,@(spu-syscall 0)))

(defun spu-dma (cmd reg ea-reg)
  "16 bytes between LS 0x1000 and the EA in EA-REG (CMD 0x20 put, 0x40 get), tag 1; a put sends REG"
  `(,@(if (= cmd #x20) `((stqa ,reg #x1000)) nil)
    (ila 60 #x1000) (wrch 16 60) (il 61 0) (wrch 17 61) (wrch 18 ,ea-reg) (il 62 16) (wrch 19 62)
    (il 63 1) (wrch 20 63) (il 64 ,cmd) (wrch 21 64) (il 65 2) (wrch 22 65) (il 66 2) (wrch 23 66) (rdch 67 24)
    ,@(if (= cmd #x40) `((lqa ,reg #x1000)) nil)))

(defun spu-sym (x)
  "X, a mnemonic or a label written in this package, as the SPU assembler's symbol"
  (if (and (symbolp x) x (not (keywordp x))) (intern (symbol-name x) :isa.spu) x))

(defun put-spu-elf (ea program)
  "a big-endian SPU executable at EA: PROGRAM loaded and entered at LS 0x3000"
  (let ((words (isa.spu:spu-assemble (mapcar (lambda (x) (if (consp x) (mapcar #'spu-sym x) (spu-sym x))) program)
                                     :origin #x3000)))
    (dotimes (i #x80) (mem-write 8 (+ ea i) 0))
    (mem-write 32 ea #x7F454C46)
    (mem-write 8 (+ ea 4) 1) (mem-write 8 (+ ea 5) 2) (mem-write 8 (+ ea 6) 1)
    (mem-write 16 (+ ea 16) 2) (mem-write 16 (+ ea 18) #x17)          ; ET_EXEC, EM_SPU
    (mem-write 32 (+ ea 24) #x3000) (mem-write 32 (+ ea 28) 52)       ; entry, program headers
    (mem-write 16 (+ ea 42) 32) (mem-write 16 (+ ea 44) 1)
    (mem-write 32 (+ ea 52) 1) (mem-write 32 (+ ea 56) #x80)          ; PT_LOAD from file offset 0x80
    (mem-write 32 (+ ea 60) #x3000) (mem-write 32 (+ ea 64) #x3000)
    (mem-write 32 (+ ea 68) (* 4 (length words))) (mem-write 32 (+ ea 72) (* 4 (length words)))
    (mem-write 32 (+ ea 76) 5)
    (loop for w in words for a from (+ ea #x80) by 4 do (mem-write 32 a w))
    ea))

;; A: writes argument word 0 + 1 and r4 (taskset argument, instance) to argument word 1, exits with 7
(put-spu-elf (+ *m* #x8000)
             `((ai 5 3 1) (rotqbyi 6 3 4) ,@(spu-dma #x20 5 6) (ai 6 6 16) ,@(spu-dma #x20 4 6) ,@(spu-exit 7)))
;; B: waits for a signal, then writes argument word 0 + 100 to argument word 1
(put-spu-elf (+ *m* #x8400)
             `((ori 20 3 0) ,@(spu-syscall 2) (ai 5 20 100) (rotqbyi 6 20 4) ,@(spu-dma #x20 5 6) ,@(spu-exit 0)))
;; C: waits for a signal, then copies 16 bytes from argument word 2 to argument word 1
(put-spu-elf (+ *m* #x8800)
             `((ori 20 3 0) ,@(spu-syscall 2) (rotqbyi 6 20 8) ,@(spu-dma #x40 5 6)
               (rotqbyi 6 20 4) ,@(spu-dma #x20 5 6) ,@(spu-exit 0)))
;; E: sends an event through SPU port (argument word 0) with data 0x42 and argument word 1,
;; then writes the result it reads back to argument word 2
(put-spu-elf (+ *m* #x8C00)
             `((rotqbyi 6 3 4) (wrch 28 6) (shli 7 3 24) (iohl 7 #x42) (wrch 30 7) (rdch 8 29)
               (rotqbyi 6 3 8) ,@(spu-dma #x20 8 6) ,@(spu-exit 0)))

(defun task-arg (n w0 w1 &optional (w2 0))
  (let ((a (+ *m* #xF000 (* 16 n))))
    (mem-write 32 a w0) (mem-write 32 (+ a 4) w1) (mem-write 32 (+ a 8) w2) (mem-write 32 (+ a 12) 0)
    a))

(defun task-state (id &optional (taskset *taskset*))
  "the HLE's state of task ID of TASKSET, TK-FREE once it has exited"
  (let ((tk (spurs-tk-find (spurs-ts-find taskset) id))) (if (= tk spurs-tk-max) tk-free (aref *tk-state* tk))))
(defun run-spus () (dotimes (i 20) (spu-tick 100000)))

(let* ((cpu (make-cpu)) (sp (hle-module "cellSpurs")) (id (+ *m* #x10)))
  ;;; the instance and the taskset
  (call cpu sp (nid "cellSpursInitialize") 0 2 100 2 0)
  (check "instance at 0" (r3 cpu) cell_spurs_core_error_null_pointer)
  (call cpu sp (nid "cellSpursInitialize") (+ *spurs* 8) 2 100 2 0)
  (check "instance not aligned" (r3 cpu) cell_spurs_core_error_align)
  (call cpu sp (nid "cellSpursInitialize") *spurs* 2 100 2 0)
  (check "instance" (r3 cpu) cell_ok)
  (call cpu sp (nid "cellSpursInitialize") *spurs* 2 100 2 0)
  (check "instance twice" (r3 cpu) cell_spurs_core_error_stat)
  (call cpu sp (nid "cellSpursCreateTaskset") *spurs* *taskset* #x1122334455667788 0 1)
  (check "taskset" (list (r3 cpu) (hexs (mem-read 32 (+ *taskset* ts-wid))) (hexs (mem-read 32 (+ *taskset* #x64))))
         (list cell_ok "00000000" (hexs *spurs*)))

  ;;; a task runs and exits
  (call cpu sp (nid "cellSpursCreateTask") *taskset* id (+ *m* #x8000) 0 0 0 (task-arg 0 41 *res*))
  (let ((a (mem-read 32 id)))
    (check "task A created, enabled and ready" (list (r3 cpu) a (ts-bit *taskset* ts-enabled a))
           (list cell_ok 0 t))
    (run-spus)
    (check "task A wrote argument + 1, the taskset argument and the instance"
           (list (mem-read 32 *res*) (hexs (mem-read 32 (+ *res* 16))) (hexs (mem-read 32 (+ *res* 20)))
                 (hexs (mem-read 32 (+ *res* 28))))
           (list 42 "11223344" "55667788" (hexs *spurs*)))
    (check "task A exited, its bits clear" (list (task-state a) (ts-bit *taskset* ts-enabled a)
                                                 (ts-bit *taskset* ts-running a))
           (list tk-free nil nil)))
  (call cpu sp (nid "cellSpursCreateTask") *taskset* id (+ *m* #x8001) 0 0 0 0)
  (check "task ELF not aligned" (r3 cpu) cell_spurs_task_error_align)

  ;;; WAIT_SIGNAL and the PPU's signal
  (call cpu sp (nid "cellSpursCreateTask") *taskset* id (+ *m* #x8400) 0 0 0 (task-arg 1 5 (+ *res* #x40)))
  (let ((b (mem-read 32 id)))
    (run-spus)
    (check "task B waits for its signal" (list (task-state b) (ts-bit *taskset* ts-waiting b) (mem-read 32 (+ *res* #x40)))
           (list tk-waiting t 0))
    (call cpu sp (nid "_cellSpursSendSignal") *taskset* 99)
    (check "signal to no task" (r3 cpu) cell_spurs_task_error_srch)
    (call cpu sp (nid "_cellSpursSendSignal") *taskset* b)
    (check "signal" (r3 cpu) cell_ok)
    (run-spus)
    (check "task B went on and exited" (list (mem-read 32 (+ *res* #x40)) (task-state b)) (list 105 tk-free)))

  ;;; SPU events: send_event through an SPU port of the instance
  (let* ((qid (+ *m* #x20)) (attr (+ *m* #x40)) (port (+ *m* #x30)) (rq (+ *m* #x60)))
    (guest-set sys-event-queue-attribute protocol attr sys_sync_priority)
    (guest-set sys-event-queue-attribute type attr sys_ppu_queue)
    (sc cpu 128 qid attr 0 8)
    (mem-write 8 port 5)
    (call cpu sp (nid "cellSpursAttachLv2EventQueue") *spurs* (mem-read 32 qid) port 0)
    (check "queue on SPU port 5" (list (r3 cpu) (mem-read 8 port)) (list cell_ok 5))
    (call cpu sp (nid "cellSpursAttachLv2EventQueue") *spurs* (mem-read 32 qid) port 0)
    (check "port 5 taken" (r3 cpu) cell_spurs_core_error_busy)
    (call cpu sp (nid "cellSpursCreateTask") *taskset* id (+ *m* #x8C00) 0 0 0 (task-arg 2 5 #x1234 (+ *res* #x80)))
    (run-spus)
    (sc cpu 131 (mem-read 32 qid) rq 4 (+ rq #x80))
    (check "one event: source, the SPU thread, port and value, mailbox word; the task read CELL_OK"
           (list (r3 cpu) (mem-read 32 (+ rq #x80)) (format nil "~16,'0X" (mem-read 64 rq))
                 (format nil "~8,'0X" (logand (mem-read 64 (+ rq 8)) #xFFFFFF00))
                 (format nil "~16,'0X" (mem-read 64 (+ rq 16))) (mem-read 64 (+ rq 24)) (mem-read 32 (+ *res* #x80)))
           (list cell_ok 1 "FFFFFFFF53505501" "02000000" "0000000500000042" #x1234 cell_ok))
    (call cpu sp (nid "cellSpursDetachLv2EventQueue") *spurs* 5)
    (check "detach port 5" (r3 cpu) cell_ok)
    (call cpu sp (nid "cellSpursDetachLv2EventQueue") *spurs* 5)
    (check "port 5 free" (r3 cpu) cell_spurs_core_error_srch))

  ;;; join: every task has exited
  (call cpu sp (nid "cellSpursJoinTaskset") *taskset*)
  (check "join" (r3 cpu) cell_ok)
  (call cpu sp (nid "cellSpursJoinTaskset") *taskset*)
  (check "joined taskset is gone" (r3 cpu) cell_spurs_task_error_srch))

;;; an ANY2ANY LF queue: the PPU's push, and the waiter a push signals
(defparameter *ts2* (+ *m* #x5000))
(let* ((cpu (make-cpu)) (sp (hle-module "cellSpurs")) (id (+ *m* #x10))
       (q (+ *m* #xD000)) (buf (+ *m* #xD080)) (src (+ *m* #xD100)) (q1 (+ *m* #xD200)))
  (call cpu sp (nid "cellSpursCreateTaskset") *spurs* *ts2* 0 0 1)
  (check "second taskset: workload 0, the id of the joined one" (list (r3 cpu) (mem-read 32 (+ *ts2* ts-wid))) (list cell_ok 0))
  (call cpu sp (nid "_cellSpursLFQueueInitialize") (logior *spurs* 1) q buf 16 2 3)
  (check "queue: ANY2ANY, 2 entries of 16 bytes"
         (list (r3 cpu) (hexs (mem-read 32 (+ q #x1C))) (mem-read 32 (+ q #x24)) (hexs (mem-read 16 (+ q #x30))))
         (list cell_ok (hexs (logior buf 1)) 3 "0000FFFF"))
  (call cpu sp (nid "cellSpursLFQueueAttachLv2EventQueue") q)
  (check "attach" (r3 cpu) cell_ok)
  (dotimes (i 16) (mem-write 8 (+ src i) (+ #xA0 i)))
  (call cpu sp (nid "_cellSpursLFQueuePushBody") 0 src 0)
  (check "push to no queue" (r3 cpu) cell_sync_error_null_pointer)
  (call cpu sp (nid "_cellSpursLFQueuePushBody") q (+ src 8) 0)
  (check "push from a buffer not aligned" (r3 cpu) cell_sync_error_align)
  ;; task C waits; the queue holds it as libsync's pop registers a waiter:
  ;; one registered, its id (workload << 8 | task) in slot 0
  (call cpu sp (nid "cellSpursCreateTask") *ts2* id (+ *m* #x8800) 0 0 0 (task-arg 3 0 (+ *res* #xC0) buf))
  (let ((c (mem-read 32 id)))
    (run-spus)
    (check "task C waits" (task-state c *ts2*) tk-waiting)
    (mem-write 16 (+ q 4) 1) (mem-write 16 (+ q #x32) (logior (ash (mem-read 32 (+ *ts2* ts-wid)) 8) c))
    (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 0)
    (check "push 1: entry 0, both push pointers 1, the waiter signalled (signalled 1)"
           (list (r3 cpu) (hexs (mem-read 32 buf)) (mem-read 16 (+ q #xE)) (mem-read 16 (+ q 8))
                 (hexs (mem-read 16 (+ q 4))) (task-state c *ts2*))
           (list cell_ok "A0A1A2A3" 1 1 "00000401" tk-running))
    (run-spus)
    (check "task C read entry 0" (hexs (mem-read 32 (+ *res* #xC0))) "A0A1A2A3"))
  ;; 30 registrations later the count is back at 0: the waiter is in slot 29 mod 15
  (call cpu sp (nid "cellSpursCreateTask") *ts2* id (+ *m* #x8800) 0 0 0 (task-arg 4 0 (+ *res* #x100) (+ buf 16)))
  (let ((d (mem-read 32 id)))
    (run-spus)
    (mem-write 16 (+ q 4) (logior (ash 29 10) (ash 29 5))) (mem-write 16 (+ q #x32 28) (logior (ash (mem-read 32 (+ *ts2* ts-wid)) 8) d))
    (dotimes (i 16) (mem-write 8 (+ src i) (+ #xB0 i)))
    (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 0)
    (check "push 2: entry 1, the waiter of slot 14 signalled, signalled 29 -> 0"
           (list (r3 cpu) (hexs (mem-read 32 (+ buf 16))) (mem-read 16 (+ q #xE)) (hexs (mem-read 16 (+ q 4)))
                 (task-state d *ts2*))
           (list cell_ok "B0B1B2B3" 2 "000003A0" tk-running))
    (run-spus)
    (check "task D read entry 1" (hexs (mem-read 32 (+ *res* #x100))) "B0B1B2B3"))
  (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 0)
  (check "full: AGAIN, nothing written" (list (r3 cpu) (mem-read 16 (+ q #xE))) (list cell_sync_error_again 2))
  ;; blocking: the thread gives its slice up to call again, r3 (the queue) left alone
  (setq *sched-switch* 0)
  (setf (ppu-pc cpu) #x10000)
  (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 1)
  (check "full, blocking: the call retries" (list (r3 cpu) (ppu-npc cpu) *sched-switch* (mem-read 16 (+ q #xE)))
         (list q #x10000 1 2))
  (setq *sched-switch* 0)
  ;; the SPU side popped both: pop pointer and pops completed at 2
  (mem-write 16 (+ q 6) 2) (mem-write 16 q 2)
  (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 0)
  (check "pointer 2 is entry 0; no waiter left to signal" (list (r3 cpu) (mem-read 16 (+ q #xE)) (hexs (mem-read 16 (+ q 4))))
         (list cell_ok 3 "000003A0"))
  (mem-write 16 (+ q 8) 2)
  (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 0)
  (check "another push still open: AGAIN" (r3 cpu) cell_sync_error_again)
  (mem-write 16 (+ q 8) 3)
  (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 0)
  (check "pointer 3 is entry 1, then both wrap to 0" (list (r3 cpu) (mem-read 16 (+ q #xE)) (mem-read 16 (+ q 8)))
         (list cell_ok 0 0))
  (call cpu sp (nid "_cellSpursLFQueueInitialize") (logior *spurs* 1) (+ q1 8) buf 16 2 1)
  (check "queue not aligned: the SPURS task error" (r3 cpu) cell_spurs_task_error_align)
  (call cpu sp (nid "_cellSpursLFQueueInitialize") (logior *spurs* 1) q1 buf 16 2 1)
  (call cpu sp (nid "_cellSpursLFQueueInitialize") (logior *spurs* 1) q1 buf 16 2 1)
  (check "a queue initialized again: its memory is not zero" (r3 cpu) (logior #x80410900 (logand cell_sync_error_stat #xFF)))
  (call cpu sp (nid "_cellSpursLFQueuePushBody") q1 src 0)
  (check "the PPU pushes to no SPU2PPU queue" (list (r3 cpu) (mem-read 16 (+ q1 #xE))) (list cell_sync_error_perm 0))
  (call cpu sp (nid "cellSpursJoinTaskset") *ts2*)
  (check "join the second taskset" (r3 cpu) cell_ok))

;;; an event flag (SPU to PPU) a PPU thread waits on
(defparameter *ts3* (+ *m* #x1A000))       ; a taskset is 0x1900 bytes: clear of the ELFs at 0x8000
(let* ((cpu (make-cpu)) (sp (hle-module "cellSpurs")) (id (+ *m* #x10)) (ef (+ *m* #xE000)) (mask (+ *m* #x70)))
  (call cpu sp (nid "cellSpursCreateTaskset") *spurs* *ts3* 0 0 1)
  (call cpu sp (nid "_cellSpursEventFlagInitialize") 0 *ts3* ef 0 ef-spu2ppu)
  (check "flag, clear mode auto" (list (r3 cpu) (mem-read 8 (+ ef ef-direction)) (hexs (mem-read 8 (+ ef ef-spu-port))))
         (list cell_ok 1 "000000FF"))
  (mem-write 16 mask 1)
  (call cpu sp (nid "cellSpursEventFlagWait") ef mask 0)
  (check "wait before the attach" (r3 cpu) cell_spurs_task_error_stat)
  (call cpu sp (nid "cellSpursEventFlagAttachLv2EventQueue") ef)
  (let ((port (mem-read 8 (+ ef ef-spu-port))))
    (check "attach: a queue on the first dynamic port"
           (list (r3 cpu) port (/= (mem-read 32 (+ ef ef-event-queue-id)) 0)) (list cell_ok 16 t))
    (mem-write 16 (+ ef ef-events) 3)
    (call cpu sp (nid "cellSpursEventFlagWait") ef mask 0)
    (check "met at once (OR): mask 1, bit 0 cleared" (list (r3 cpu) (mem-read 16 mask) (mem-read 16 (+ ef ef-events)))
           (list cell_ok 1 2))
    (mem-write 16 mask 4)
    (setq *sched-switch* 0)
    (setf (ppu-pc cpu) #x10000)
    (call cpu sp (nid "cellSpursEventFlagWait") ef mask 0)
    (check "not met: the thread waits to call again, its mask in the flag"
           (list (r3 cpu) (ppu-npc cpu) *sched-switch* (mem-read 16 (+ ef ef-ppu-wait-mask)))
           (list ef #x10000 1 4))
    (setq *sched-switch* 0)
    ;; what the SPU side's set writes for the waiter, then its event through the flag's port (task E)
    (mem-write 16 (+ ef ef-events) 6) (mem-write 16 (+ ef ef-ppu-wait-mask) 0)
    (mem-write 8 (+ ef ef-ppu-pending-recv) 1) (mem-write 16 (+ ef ef-pending-recv-task-events) 4)
    (call cpu sp (nid "cellSpursCreateTask") *ts3* id (+ *m* #x8C00) 0 0 0 (task-arg 5 port 0 (+ *res* #x140)))
    (run-spus)
    (call cpu sp (nid "cellSpursEventFlagWait") ef mask 0)
    (check "the event ends the wait: mask 4, nothing pending; the task's send got CELL_OK"
           (list (r3 cpu) (mem-read 16 mask) (mem-read 8 (+ ef ef-ppu-pending-recv)) (mem-read 32 (+ *res* #x140)))
           (list cell_ok 4 0 cell_ok))
    (call cpu sp (nid "cellSpursEventFlagClear") ef 2)
    (check "clear bit 1" (list (r3 cpu) (mem-read 16 (+ ef ef-events))) (list cell_ok 4))
    (call cpu sp (nid "cellSpursEventFlagDetachLv2EventQueue") ef)
    (check "detach" (list (r3 cpu) (hexs (mem-read 8 (+ ef ef-spu-port)))) (list cell_ok "000000FF"))))

;;; version 1 queues: the PPU's push to a PPU2SPU LF queue, its pop from an
;;; SPU2PPU SPURS queue, each signalling the other side's next waiter
(defparameter *ts4* (+ *m* #x12000))
(let* ((cpu (make-cpu)) (sp (hle-module "cellSpurs")) (id (+ *m* #x10))
       (q (+ *m* #x14000)) (buf (+ *m* #x14080)) (src (+ *m* #x14100)) (dst (+ *m* #x14180))
       (sq (+ *m* #x14200)) (sbuf (+ *m* #x14280)))
  (call cpu sp (nid "cellSpursCreateTaskset") *spurs* *ts4* 0 0 1)
  (let ((wid (mem-read 32 (+ *ts4* ts-wid))))
    (call cpu sp (nid "_cellSpursLFQueueInitialize") *ts4* q buf 16 2 lfq-ppu2spu)
    (check "PPU2SPU queue" (list (r3 cpu) (hexs (mem-read 32 (+ q #x20)))) (list cell_ok "FFFFFFFF"))
    ;; task F waits, registered as libsync's version 1 pop registers: push2's count 1, its id in slot 0
    (call cpu sp (nid "cellSpursCreateTask") *ts4* id (+ *m* #x8800) 0 0 0 (task-arg 6 0 (+ *res* #x180) buf))
    (let ((f (mem-read 32 id)))
      (run-spus)
      (mem-write 16 (+ q #x30) 1) (mem-write 16 (+ q #x32) (logior (ash wid 8) f))
      (dotimes (i 16) (mem-write 8 (+ src i) (+ #xC0 i)))
      (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 0)
      (check "push: entry 0, push pointer and pushes completed 1, the popper signalled"
             (list (r3 cpu) (hexs (mem-read 32 buf)) (mem-read 16 (+ q #xE)) (mem-read 16 (+ q 8))
                   (hexs (mem-read 16 (+ q #x30))) (task-state f *ts4*))
             (list cell_ok "C0C1C2C3" 1 1 "00000401" tk-running))
      (run-spus)
      (check "task F read entry 0" (hexs (mem-read 32 (+ *res* #x180))) "C0C1C2C3"))
    (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 0)
    (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 0)
    (check "full after 2: AGAIN" (list (r3 cpu) (mem-read 16 (+ q #xE))) (list cell_sync_error_again 2))
    ;; the SPU side popped one: pop pointer and pops completed 1
    (mem-write 16 (+ q 6) 1) (mem-write 16 q 1)
    (call cpu sp (nid "_cellSpursLFQueuePushBody") q src 0)
    (check "pointer 2 is entry 0 again" (list (r3 cpu) (mem-read 16 (+ q #xE)) (mem-read 16 (+ q 8))) (list cell_ok 3 3))
    ;; a SPURS queue: pops counted at 0, pushes at 4 (an open one is its pointer's NOT), size 8, depth 0xC,
    ;; buffer 0x10, direction 0x1C; waiters: their count at 0x30 and 0x50, task ids from 0x31, workloads from 0x51
    (call cpu sp (nid "_cellSpursQueueInitialize") 0 *ts4* sq sbuf 16 2 lfq-spu2ppu)
    (check "SPU2PPU SPURS queue: size, depth, buffer, direction"
           (list (r3 cpu) (mem-read 32 (+ sq 8)) (mem-read 32 (+ sq #xC)) (hexs (mem-read 32 (+ sq #x14)))
                 (mem-read 32 (+ sq #x1C)))
           (list cell_ok 16 2 (hexs sbuf) 1))
    (call cpu sp (nid "cellSpursQueuePopBody") sq dst 0 0)
    (check "empty: AGAIN" (r3 cpu) cell_spurs_task_error_again)
    (setq *sched-switch* 0)
    (setf (ppu-pc cpu) #x10000)
    (call cpu sp (nid "cellSpursQueuePopBody") sq dst 0 1)
    (check "empty, blocking: the call retries" (list (r3 cpu) (ppu-npc cpu) *sched-switch*) (list sq #x10000 1))
    (setq *sched-switch* 0)
    (dotimes (i 16) (mem-write 8 (+ sbuf i) (+ #xD0 i)))
    (mem-write 32 (+ sq 4) #xFFFFFFFF)                 ; a task's push of pointer 0, still open
    (call cpu sp (nid "cellSpursQueuePopBody") sq dst 0 0)
    (check "an open push is not there yet" (r3 cpu) cell_spurs_task_error_again)
    (mem-write 32 (+ sq 4) 1)
    (call cpu sp (nid "cellSpursQueuePopBody") sq dst 1 0)
    (check "peek: the entry, nothing moves" (list (r3 cpu) (hexs (mem-read 32 dst)) (mem-read 32 sq)) (list cell_ok "D0D1D2D3" 0))
    (mem-write 32 dst 0)
    ;; task G waits as a pusher of a full queue
    (call cpu sp (nid "cellSpursCreateTask") *ts4* id (+ *m* #x8800) 0 0 0 (task-arg 7 0 (+ *res* #x1C0) sbuf))
    (let ((g (mem-read 32 id)))
      (run-spus)
      (mem-write 8 (+ sq #x30) 1) (mem-write 8 (+ sq #x31) g) (mem-write 8 (+ sq #x50) 1) (mem-write 8 (+ sq #x51) wid)
      (call cpu sp (nid "cellSpursQueuePopBody") sq dst 0 0)
      (check "pop: entry 0, pops 1, the first waiter signalled"
             (list (r3 cpu) (hexs (mem-read 32 dst)) (mem-read 32 sq) (task-state g *ts4*))
             (list cell_ok "D0D1D2D3" 1 tk-running))
      (run-spus))
    (mem-write 8 (+ sq #x30) 0)
    ;; pointers run over 0..2*depth-1: pops 3, pushes 0 is one entry, at pointer 3 (entry 1)
    (mem-write 32 sq 3) (mem-write 32 (+ sq 4) 0) (mem-write 32 (+ sbuf 16) #xE0E1E2E3)
    (call cpu sp (nid "cellSpursQueuePopBody") sq dst 0 0)
    (check "pop at pointer 3: entry 1, pops wrap to 0" (list (r3 cpu) (hexs (mem-read 32 dst)) (mem-read 32 sq))
           (list cell_ok "E0E1E2E3" 0))
    (call cpu sp (nid "cellSpursQueuePushBody") sq src 0)
    (check "the PPU pushes to no SPU2PPU queue" (r3 cpu) cell_spurs_task_error_perm)
    (let ((sq2 (+ *m* #x14300)) (sbuf2 (+ *m* #x14380)))
      (call cpu sp (nid "_cellSpursQueueInitialize") 0 *ts4* sq2 sbuf2 16 2 lfq-ppu2spu)
      (call cpu sp (nid "cellSpursQueuePushBody") sq2 src 0)
      (call cpu sp (nid "cellSpursQueuePushBody") sq2 src 0)
      (check "PPU2SPU: 2 pushes, entry 0 written, pushes 2" (list (r3 cpu) (hexs (mem-read 32 sbuf2)) (mem-read 32 (+ sq2 4)))
             (list cell_ok "C0C1C2C3" 2))
      (mem-write 32 sq2 #xFFFFFFFF)                    ; a task's pop of pointer 0, still open: its slot is not free
      (call cpu sp (nid "cellSpursQueuePushBody") sq2 src 0)
      (check "full while the pop is open: AGAIN" (r3 cpu) cell_spurs_task_error_again)
      (mem-write 32 sq2 1)
      (call cpu sp (nid "cellSpursQueuePushBody") sq2 src 0)
      (check "the pop done: pushes 3" (list (r3 cpu) (mem-read 32 (+ sq2 4))) (list cell_ok 3))
      (call cpu sp (nid "cellSpursQueuePopBody") sq2 dst 0 0)
      (check "the PPU pops from no PPU2SPU queue" (r3 cpu) cell_spurs_task_error_perm))
    (call cpu sp (nid "cellSpursJoinTaskset") *ts4*)
    (check "join the fourth taskset" (r3 cpu) cell_ok)))

;;; a job chain: JOB, SYNC, GUARD, JOBLIST, END, run by the HLE's job manager

(defun put-spu-code (ea program)
  "PROGRAM assembled at 0 written at EA -> its size in 16-byte units"
  (let ((words (isa.spu:spu-assemble (mapcar (lambda (x) (if (consp x) (mapcar #'spu-sym x) (spu-sym x))) program))))
    (loop for w in words for a from ea by 4 do (mem-write 32 a w))
    (ceiling (length words) 4)))

;; a job binary: 16 bytes of GUID, the entry at 0x10; adds 1 to each word of
;; its one input and DMAs the result from its output buffer to the EA after
;; its DMA list element
(defparameter *job-bin* (+ *m* #x17000))
(defparameter *job-bin-size*
  (put-spu-code *job-bin*
                '((:word #x40800002 #x40800002 #x40800002 #x40800002)
                  (br main) (:word 0 0 0 0 0 0 0)
                  main
                  (lqd 10 0 3) (rotqby 10 10 3)         ; the I/O buffer (context + 0)
                  (lqd 11 0 10) (ai 11 11 1)
                  (lqd 12 16 3) (rotqbyi 14 12 12)      ; the output buffer (context + 0x1C)
                  (stqd 11 0 14)
                  (lqd 12 #x30 4) (rotqbyi 13 12 12)    ; the output EA (descriptor + 0x3C)
                  (lqd 12 #x20 3) (rotqbyi 15 12 4)     ; the DMA tag (context + 0x24)
                  (wrch 16 14) (il 16 0) (wrch 17 16) (wrch 18 13) (il 17 16) (wrch 19 17) (wrch 20 15)
                  (il 18 #x20) (wrch 21 18) (il 19 1) (shl 19 19 15) (wrch 22 19) (il 20 2) (wrch 23 20) (rdch 21 24)
                  (bi 0))))

(defun put-job (d in out first)
  "a 128-byte job descriptor at D: the binary, one input (16 bytes at IN
   holding FIRST, FIRST+1, ...), the output EA OUT after its DMA list"
  (dotimes (i 128) (mem-write 8 (+ d i) 0))
  (mem-write 64 d *job-bin*)
  (mem-write 16 (+ d 8) *job-bin-size*)
  (mem-write 16 (+ d #xA) 8)
  (mem-write 32 (+ d #x14) 16)
  (mem-write 32 (+ d #x18) 16)
  (mem-write 64 (+ d #x30) (logior (ash 16 32) in))
  (mem-write 64 (+ d #x38) out)
  (dotimes (i 4) (mem-write 32 (+ in (* 4 i)) (+ first i)) (mem-write 32 (+ out (* 4 i)) 0))
  d)

(defun call-many (cpu module nid &rest args)
  "an HLE call of more than 8 arguments: the rest in the parameter save area"
  (loop for a in (nthcdr 8 args) for i from 8
        do (mem-write 64 (+ (aref (ppu-gpr cpu) 1) 48 (* 8 i)) (ldb (byte 64 0) a)))
  (apply #'call cpu module nid (subseq args 0 (min 8 (length args)))))

(let* ((cpu (make-cpu :sp (+ *m* #x1F000))) (sp (hle-module "cellSpurs"))
       (chain (+ *m* #x19000)) (chain2 (+ *m* #x19180)) (attr (+ *m* #x19400)) (guard (+ *m* #x19480))
       (jl (+ *m* #x19500)) (prio (+ *m* #x19510)) (l (+ *m* #x19600)) (in (+ *m* #x18000)) (out (+ *m* #x18800))
       (d1 (put-job (+ *m* #x16000) in out 1))
       (d2 (put-job (+ *m* #x16080) (+ in 16) (+ out 16) 11))
       (d3 (put-job (+ *m* #x16100) (+ in 32) (+ out 32) 21))
       (d4 (put-job (+ *m* #x16180) (+ in 48) (+ out 48) 31))
       (wid (wkl-free-id *spurs*)))
  (dotimes (i 8) (mem-write 8 (+ prio i) 1))
  (call-many cpu sp (nid "_cellSpursJobChainAttributeInitialize") 2 #x330000 attr 0 #x80 4 prio 1 0 0 0 0 #x100 1)
  (check "chain entry 0" (r3 cpu) cell_spurs_job_error_null_pointer)
  (call-many cpu sp (nid "_cellSpursJobChainAttributeInitialize") 2 #x330000 attr l #x80 0 prio 1 0 0 0 0 #x100 1)
  (check "no job grabbed" (r3 cpu) cell_spurs_job_error_inval)
  (call-many cpu sp (nid "_cellSpursJobChainAttributeInitialize") 2 #x330000 attr l #x50 4 prio 1 0 0 0 0 #x100 1)
  (check "descriptor size neither 64 nor a multiple of 128" (r3 cpu) cell_spurs_job_error_inval)
  (call-many cpu sp (nid "_cellSpursJobChainAttributeInitialize") 1 #x330000 attr l #x80 4 prio 1 0 0 0 0 #x100 1)
  (call cpu sp (nid "cellSpursCreateJobChainWithAttribute") *spurs* chain2 attr)
  (check "job manager revision 1" (r3 cpu) cell_spurs_job_error_inval)
  (call-many cpu sp (nid "_cellSpursJobChainAttributeInitialize") 2 #x330000 attr l #x80 4 prio 1 0 0 0 0 #x100 1)
  (check "attribute" (r3 cpu) cell_ok)
  (call cpu sp (nid "cellSpursCreateJobChainWithAttribute") *spurs* chain attr)
  (check "chain: its PC the entry, the next workload, the instance"
         (list (r3 cpu) (hexs (mem-read 32 (+ chain 4))) (mem-read 32 (+ chain jc-workload-id))
               (hexs (mem-read 32 (+ chain #x7C))))
         (list cell_ok (hexs l) wid (hexs *spurs*)))
  (call cpu sp (nid "cellSpursJobGuardInitialize") chain guard 1 1 1)
  (check "guard" (list (r3 cpu) (mem-read 32 guard) (hexs (mem-read 32 (+ guard #xC)))) (list cell_ok 1 (hexs chain)))
  (mem-write 32 jl 2) (mem-write 32 (+ jl 4) #x80) (mem-write 64 (+ jl 8) d2)
  (mem-write 64 l d1)                                  ; JOB
  (mem-write 64 (+ l 8) 2)                             ; SYNC
  (mem-write 64 (+ l #x10) (logior guard #xF))         ; GUARD
  (mem-write 64 (+ l #x18) (logior jl 6))              ; JOBLIST
  (mem-write 64 (+ l #x20) #x7F)                       ; END
  (call cpu sp (nid "cellSpursRunJobChain") chain)
  (check "run" (r3 cpu) cell_ok)
  (run-spus)
  (check "job 1 ran; the chain waits on its guard"
         (list (hexs (mem-read 32 out)) (hexs (mem-read 32 (+ out 12))) (hexs (mem-read 32 (+ chain 4)))
               (mem-read 32 (+ out 16)))
         (list "00000002" "00000005" (hexs (+ l #x10)) 0))
  (call cpu sp (nid "cellSpursJobGuardNotify") guard)
  (check "notify" (list (r3 cpu) (mem-read 32 guard)) (list cell_ok 0))
  (run-spus)
  (check "the list's 2 jobs ran; END keeps the PC; the guard reset"
         (list (mem-read 32 (+ out 16)) (mem-read 32 (+ out 32)) (hexs (mem-read 32 (+ chain 4))) (mem-read 32 guard))
         (list 12 22 (hexs (+ l #x20)) 1))
  ;; a job written over the END, then the chain run again
  (mem-write 64 (+ l #x28) #x7F)
  (mem-write 64 (+ l #x20) d4)
  (call cpu sp (nid "cellSpursRunJobChain") chain)
  (run-spus)
  (check "the appended job ran" (list (mem-read 32 (+ out 48)) (hexs (mem-read 32 (+ chain 4)))) (list 32 (hexs (+ l #x28))))
  (mem-write 64 (+ l #x28) #x3F)
  (call cpu sp (nid "cellSpursRunJobChain") chain)
  (run-spus)
  (check "an unknown command halts the chain"
         (list (hexs (mem-read 32 (+ chain jc-error))) (hexs (mem-read 32 (+ chain #x8C))) (mem-read 8 (+ chain jc-is-halted)))
         (list (hexs cell_spurs_job_error_unknown_command) (hexs (+ l #x28)) 1))
  (call cpu sp (nid "cellSpursJobGuardNotify") guard)
  (call cpu sp (nid "cellSpursJobGuardNotify") guard)
  (check "notify a guard at 0" (r3 cpu) cell_spurs_core_error_stat)
  (call cpu sp (nid "cellSpursShutdownJobChain") chain)
  (check "shutdown" (r3 cpu) cell_ok)
  (call cpu sp (nid "cellSpursJoinJobChain") chain)
  (check "join: the chain's error; no workload left"
         (list (hexs (r3 cpu)) (mem-read 32 (+ chain jc-workload-id)))
         (list (hexs cell_spurs_job_error_unknown_command) cell_spurs_max_workload2))
  (call cpu sp (nid "cellSpursRunJobChain") chain)
  (check "run a joined chain" (r3 cpu) cell_spurs_job_error_inval))

;;; LV2: the SPUs a process may use
(let ((cpu (make-cpu)))
  (sc cpu 169 6 6)
  (check "sys_spu_initialize, 6 raw SPUs" (r3 cpu) cell_einval)
  (sc cpu 169 6 1)
  (check "sys_spu_initialize, 1 raw SPU" (r3 cpu) cell_ok))

;;; sysPrxForUser: the SPU printf server's callbacks
(let ((cpu (make-cpu)) (pu (hle-module "sysPrxForUser")))
  (call cpu pu (nid "_sys_spu_printf_initialize") #x10100 #x10200 #x10300 #x10400)
  (check "spu printf callbacks kept" (list (r3 cpu) (hexs (aref *spu-printf-cb* 0)) (hexs (aref *spu-printf-cb* 3)))
         (list cell_ok "00010100" "00010400"))
  (call cpu pu (nid "_sys_spu_printf_finalize"))
  (check "spu printf callbacks cleared" (list (r3 cpu) (aref *spu-printf-cb* 0)) (list cell_ok 0)))

;;; the second kind of taskset (0x2900 bytes) and a barrier of a taskset
(hle-reset)
(let* ((cpu (make-cpu)) (sp (hle-module "cellSpurs")) (spurs (+ *m* #x20000)) (ts (+ *m* #x22000))
       (ts0 (+ *m* #x25000)) (attr (+ *m* #x28000)) (bar (+ *m* #x28200)))
  (call cpu sp (nid "cellSpursInitialize") spurs 2 100 2 0)
  (call cpu sp (nid "_cellSpursTasksetAttribute2Initialize") (+ attr 4) 1)
  (check "attribute 2 not aligned" (r3 cpu) cell_spurs_task_error_align)
  (guest-fill attr 512 #xEE)
  (call cpu sp (nid "_cellSpursTasksetAttribute2Initialize") attr 1)
  (check "attribute 2: revision, priority 1 on each SPU, 8 SPUs, the rest 0"
         (list (r3 cpu) (mem-read 32 attr) (mem-read 64 (+ attr #x10)) (mem-read 32 (+ attr #x18))
               (mem-read 64 (+ attr #x08)) (mem-read 32 (+ attr #x20)) (mem-read 32 (+ attr #x1FC)))
         (list cell_ok 1 #x0101010101010101 8 0 0 0))
  (mem-write 64 (+ attr #x08) #x0102030405060708)
  (mem-write 32 (+ attr #x20) (+ attr #x108))
  (call cpu sp (nid "cellSpursCreateTaskset2") spurs ts attr)
  (check "a task name buffer not aligned to 16" (r3 cpu) cell_spurs_task_error_align)
  (mem-write 32 (+ attr #x20) (+ attr #x100))
  (call cpu sp (nid "cellSpursCreateTaskset2") spurs ts attr)
  (check "taskset 2: the instance, the argument, its size"
         (list (r3 cpu) (hexs (mem-read 32 (+ ts #x64))) (mem-read 64 (+ ts ts-args))
               (hexs (mem-read 32 (+ ts ts-size-field))))
         (list cell_ok (hexs spurs) #x0102030405060708 "00002900"))
  (call cpu sp (nid "cellSpursCreateTaskset2") spurs ts0 0)
  (check "taskset 2 from the defaults: argument 0, the next workload"
         (list (r3 cpu) (mem-read 64 (+ ts0 ts-args)) (mem-read 32 (+ ts0 ts-wid)) (mem-read 32 (+ ts ts-wid)))
         (list cell_ok 0 1 0))
  (call cpu sp (nid "cellSpursBarrierInitialize") ts 0 4)
  (check "barrier at 0" (r3 cpu) cell_spurs_task_error_null_pointer)
  (call cpu sp (nid "cellSpursBarrierInitialize") ts (+ bar 16) 4)
  (check "barrier not aligned" (r3 cpu) cell_spurs_task_error_align)
  (call cpu sp (nid "cellSpursBarrierInitialize") ts bar 129)
  (check "a barrier of 129 tasks" (r3 cpu) cell_spurs_task_error_inval)
  (guest-fill bar 128 #xEE)
  (call cpu sp (nid "cellSpursBarrierInitialize") ts bar 4)
  (check "barrier: 0, 4 to notify, its taskset, the rest 0"
         (list (r3 cpu) (mem-read 32 bar) (mem-read 32 (+ bar 4)) (hexs (mem-read 32 (+ bar #x34)))
               (mem-read 32 (+ bar #x7C)))
         (list cell_ok 0 4 (hexs ts) 0))
  (guest-fill (+ attr #x100) 256 #xEE)
  (call cpu sp (nid "_cellSpursTaskAttribute2Initialize") (+ attr #x108) 1)
  (check "task attribute 2 not aligned" (r3 cpu) cell_spurs_task_error_align)
  (call cpu sp (nid "_cellSpursTaskAttribute2Initialize") (+ attr #x100) 1)
  (check "task attribute 2: revision, no context, LS pattern 0, no name; the reserved bytes as they were"
         (list (r3 cpu) (mem-read 32 (+ attr #x100)) (mem-read 32 (+ attr #x104)) (mem-read 64 (+ attr #x108))
               (mem-read 64 (+ attr #x110)) (mem-read 64 (+ attr #x118)) (mem-read 32 (+ attr #x120))
               (hexs (mem-read 32 (+ attr #x124))))
         (list cell_ok 1 0 0 0 0 0 "EEEEEEEE")))
