;;;; hle_kernel_ipc_shm_batch77.lisp - Live ARM11 Guest Execution of 3DS (CTR) User-to-User
;;;; Kernel IPC Sessions & Ports + Shared Memory Blocks + Handle Refcounting (Batch 77).
;;;;
;;;; Exercises live ARM11 machine-code threads via (ctr-start) + (cpu-run) across:
;;;;   1. Named user port creation, validation, duplicate-name refusal, empty-accept refusal,
;;;;      multi-thread server accept & message loop, ConnectToPort + CreateSessionToPort,
;;;;      maxSessions enforcement, IPC normal words + PID (#x20) + CopyHandle (#x00) +
;;;;      StaticBuffer (#x02) translation, and client/server disconnect (+R-SESSION-CLOSED+)
;;;;      (CreatePort #x47, ConnectToPort #x2D, CreateSessionToPort #x48, AcceptSession #x4A,
;;;;      ReplyAndReceive #x4F, SendSyncRequest #x32).
;;;;   2. Direct CreateSession (#x49) pair with MoveHandle (#x10) transfer & sender-handle
;;;;      invalidation, plus reply-only ReplyAndReceive (handleCount=0).
;;;;   3. Shared memory block creation, permission checks, app-backed alias coherence,
;;;;      QueryMemory state/perm verification, system-backed block (addr=0), and unmap
;;;;      (CreateMemoryBlock #x1E, MapMemoryBlock #x1F, UnmapMemoryBlock #x20, QueryMemory #x02).
;;;;   4. Handle duplication & refcount lifecycle (DuplicateHandle #x27, CloseHandle #x23).
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b77-pc* *b77-fail*))
(defparameter *b77-pc* 0)
(defparameter *b77-fail* 0)

(defconstant +b77-code-base+    #x00100000)
(defconstant +b77-fn-port-srv+  #x00101000)
(defconstant +b77-fn-sess-srv+  #x00101800)

(defconstant +b77-state+        #x08000000)
(defconstant +b77-res-base+     #x08000080)
(defconstant +b77-port-name+    #x08000200)
(defconstant +b77-harr+         #x08000240)
(defconstant +b77-harr2+        #x08000280)
(defconstant +b77-sbuf-send+    #x08000300)
(defconstant +b77-sbuf-recv+    #x08000380)
(defconstant +b77-trace+        #x08001000)

;; Shared memory test regions:
;;   #x08004000: 1 FCRAM-backed private page (source for app-backed CreateMemoryBlock)
;;   #x08008000: unmapped VA for second alias mapping of app-backed block
;;   #x0800C000: unmapped VA for system-backed (addr=0) block mapping
;;   #x0801C000..#x08020000: thread stacks
(defconstant +b77-shm-src+      #x08004000)
(defconstant +b77-shm-alias+    #x08008000)
(defconstant +b77-shm-sys+      #x0800C000)
(defconstant +b77-stacks-base+  #x0801C000)

;;; ---- State Offsets (relative to R10 = +b77-state+) ---------------------------------------------
;;   +0x00: trace_count
;;   +0x04: hServerPort
;;   +0x08: hClientPort
;;   +0x0C: hClient1
;;   +0x10: hClient2
;;   +0x14: hEvCopy
;;   +0x18: hDirectSrv
;;   +0x1C: hDirectCli
;;   +0x20: hMoveEv
;;   +0x24: hBlkApp
;;   +0x28: hBlkSys
;;   +0x2C: hBlkDup
;;   +0x30: hThrPortSrv
;;   +0x34: hThrSessSrv

;;; ---- ARM11 (ARMv6) Machine-Code Emitter Helpers ------------------------------------------------

(defun b77-org (addr)
  (declare (type u32 addr))
  (setq *b77-pc* addr)
  nil)

(defun b77-emit (w)
  (declare (type u32 w))
  (wr32 *b77-pc* w)
  (setq *b77-pc* (+ *b77-pc* 4))
  nil)

(defun b77-mov-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b77-emit (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF))))

(defun b77-mvn-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b77-emit (logior #xE3E00000 (ash rd 12) (logand imm8 #xFF))))

(defun b77-mov-reg (rd rm)
  (declare (type u32 rd rm))
  (b77-emit (logior #xE1A00000 (ash rd 12) (logand rm #xF))))

(defun b77-orr-imm (rd rn imm8 rot4)
  (declare (type u32 rd rn imm8 rot4))
  (b77-emit (logior #xE3800000 (ash rn 16) (ash rd 12) (ash (logand rot4 #xF) 8) (logand imm8 #xFF))))

(defun b77-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (b77-emit (logior #xE2800000 (ash rn 16) (ash rd 12) (logand imm8 #xFF))))

(defun b77-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (b77-emit (logior #xE0800000 (ash rn 16) (ash rd 12) (logand rm #xF))))

(defun b77-mov32 (rd val)
  (declare (type u32 rd val))
  (b77-mov-imm rd (logand val #xFF))
  (let ((b1 (logand (ash val -8) #xFF))
        (b2 (logand (ash val -16) #xFF))
        (b3 (logand (ash val -24) #xFF)))
    (declare (type u32 b1 b2 b3))
    (unless (= b1 0) (b77-orr-imm rd rd b1 12))
    (unless (= b2 0) (b77-orr-imm rd rd b2 8))
    (unless (= b3 0) (b77-orr-imm rd rd b3 4)))
  nil)

(defun b77-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (b77-emit (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b77-str (rd rn off)
  (declare (type u32 rd rn off))
  (b77-emit (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b77-str-reg-lsl2 (rd rn rm)
  "STR Rd, [Rn, Rm, LSL #2]"
  (declare (type u32 rd rn rm))
  (b77-emit (logior #xE7800100 (ash rn 16) (ash rd 12) (logand rm #xF))))

(defun b77-mrc-tls (rd)
  "MRC p15, 0, Rd, c13, c0, 3 (read TPIDRURO = TLS base)"
  (declare (type u32 rd))
  (b77-emit (logior #xEE1D0F70 (ash rd 12))))

(defun b77-svc (n)
  (declare (type u32 n))
  (b77-emit (logior #xEF000000 (logand n #xFF))))

(defun b77-emit-prologue ()
  "Load R10 = +b77-state+, R11 = +b77-trace+."
  (b77-mov32 10 +b77-state+)
  (b77-mov32 11 +b77-trace+)
  nil)

(defun b77-emit-trace (tag)
  "Append TAG to trace[] using R10=state, R11=trace; clobbers R8, R9."
  (declare (type u32 tag))
  (b77-ldr 8 10 0)
  (b77-mov-imm 9 tag)
  (b77-str-reg-lsl2 9 11 8)
  (b77-add-imm 8 8 1)
  (b77-str 8 10 0)
  nil)

(defun b77-emit-save-res (slot reg)
  "Store REG into results[SLOT] at +b77-res-base+ + SLOT*4; clobbers R9."
  (declare (type u32 slot reg))
  (b77-str reg 10 (+ #x80 (* slot 4)))
  nil)

(defun b77-emit-spawn (entry stack-top prio arg state-off)
  "CreateThread(R0=prio, R1=entry, R2=arg, R3=stack, R4=0) -> save handle at [R10 + state-off]."
  (declare (type u32 entry stack-top prio arg state-off))
  (b77-mov-imm 0 prio)
  (b77-mov32 1 entry)
  (b77-mov-imm 2 arg)
  (b77-mov32 3 stack-top)
  (b77-mov-imm 4 0)
  (b77-svc #x08)
  (b77-str 1 10 state-off)
  nil)

(defun b77-emit-join (state-off)
  "WaitSynchronization1(handle=[R10 + state-off], infinite) + CloseHandle."
  (declare (type u32 state-off))
  (b77-ldr 0 10 state-off)
  (b77-mvn-imm 2 0)
  (b77-mvn-imm 3 0)
  (b77-svc #x24)
  (b77-ldr 0 10 state-off)
  (b77-svc #x23)
  nil)

;;; ---- Server Thread 1: Named Port Server (Priority #x28) ----------------------------------------

(defun b77-build-port-server ()
  (b77-org +b77-fn-port-srv+)
  (b77-emit-prologue)
  (b77-emit-trace 1)
  ;; R12 = TLS base, R5 = +b77-harr+
  (b77-mrc-tls 12)
  ;; Configure static receive buffer 0 in TLS+#x180: desc=(16<<14)|2=#x00040002, ptr=+b77-sbuf-recv+
  (b77-mov32 0 #x00040002)
  (b77-str 0 12 #x180)
  (b77-mov32 0 +b77-sbuf-recv+)
  (b77-str 0 12 #x184)
  ;; handles[0] = hServerPort
  (b77-mov32 5 +b77-harr+)
  (b77-ldr 0 10 #x04)
  (b77-str 0 5 0)
  ;; 1) ReplyAndReceive(handles, 1, 0) -> blocks until client 1 connects
  (b77-mov-reg 1 5)
  (b77-mov-imm 2 1)
  (b77-mov-imm 3 0)
  (b77-svc #x4F)
  (b77-emit-save-res 5 0)               ; R0 = +ok+
  (b77-emit-save-res 6 1)               ; R1 = 0 (port index)
  (b77-emit-trace 3)
  ;; AcceptSession(hServerPort) -> hServerSess1 (R6)
  (b77-ldr 1 10 #x04)
  (b77-svc #x4A)
  (b77-emit-save-res 7 0)               ; +ok+
  (b77-mov-reg 6 1)
  (b77-str 6 5 4)                       ; handles[1] = hServerSess1
  ;; 2) ReplyAndReceive(handles, 2, 0) -> blocks until client 2 connects
  (b77-mov-reg 1 5)
  (b77-mov-imm 2 2)
  (b77-mov-imm 3 0)
  (b77-svc #x4F)
  (b77-emit-trace 5)
  ;; AcceptSession(hServerPort) -> hServerSess2 (R7)
  (b77-ldr 1 10 #x04)
  (b77-svc #x4A)
  (b77-emit-save-res 9 0)               ; +ok+
  (b77-mov-reg 7 1)
  (b77-str 7 5 8)                       ; handles[2] = hServerSess2
  ;; 3) ReplyAndReceive(handles, 3, 0) -> blocks until client 1 sends IPC request
  (b77-mov-reg 1 5)
  (b77-mov-imm 2 3)
  (b77-mov-imm 3 0)
  (b77-svc #x4F)
  (b77-emit-trace 7)
  ;; Inspect received IPC command buffer at TLS+#x80:
  ;;   word 0 (+0x80): header #x00010086 (cmd 1, 2 normal words, 6 translate words)
  ;;   word 1 (+0x84): 0x11112222
  ;;   word 2 (+0x88): 0x33334444
  ;;   word 3 (+0x8C): 0x00000020 (PID desc)
  ;;   word 4 (+0x90): 0x00000010 (translated PID)
  ;;   word 5 (+0x94): 0x00000000 (CopyHandle desc, 1 handle)
  ;;   word 6 (+0x98): copied Event handle
  ;;   word 7 (+0x9C): StaticBuffer desc
  ;;   word 8 (+0xA0): translated StaticBuffer ptr (+b77-sbuf-recv+)
  (b77-ldr 2 12 #x84)
  (b77-ldr 3 12 #x88)
  (b77-emit-save-res 11 2)              ; 0x11112222
  (b77-emit-save-res 12 3)              ; 0x33334444
  (b77-ldr 4 12 #x90)
  (b77-emit-save-res 13 4)              ; 0x10 (PID)
  ;; Signal copied Event handle and close our copy
  (b77-ldr 0 12 #x98)
  (b77-mov-reg 4 0)
  (b77-svc #x18)                        ; SignalEvent
  (b77-emit-save-res 14 0)              ; +ok+
  (b77-mov-reg 0 4)
  (b77-svc #x23)                        ; CloseHandle(copied event)
  ;; Read first word of received static buffer
  (b77-ldr 4 12 #xA0)
  (b77-ldr 0 4 0)
  (b77-emit-save-res 15 0)              ; "HELL" = #x4C4C4548
  ;; Write reply to TLS+#x80: header #x00010080 (2 normal words), word1=+ok+, word2=0x11112222+0x33334444
  (b77-mov32 0 #x00010080)
  (b77-str 0 12 #x80)
  (b77-mov-imm 0 0)
  (b77-str 0 12 #x84)
  (b77-add-reg 0 2 3)
  (b77-str 0 12 #x88)
  ;; 4) ReplyAndReceive(handles, 3, hServerSess1) -> replies to client 1, waits for client 1 close
  (b77-mov-reg 1 5)
  (b77-mov-imm 2 3)
  (b77-mov-reg 3 6)
  (b77-svc #x4F)
  (b77-emit-save-res 21 0)              ; +r-session-closed+
  (b77-emit-save-res 22 1)              ; 1 (index of hServerSess1)
  (b77-emit-trace 9)
  ;; Close hServerSess1, hServerSess2, hServerPort and exit
  (b77-mov-reg 0 6)
  (b77-svc #x23)
  (b77-mov-reg 0 7)
  (b77-svc #x23)
  (b77-ldr 0 10 #x04)
  (b77-svc #x23)
  (b77-svc #x09)                        ; ExitThread
  nil)

;;; ---- Server Thread 2: Direct CreateSession Server (Priority #x28) ------------------------------

(defun b77-build-sess-server ()
  (b77-org +b77-fn-sess-srv+)
  (b77-emit-prologue)
  (b77-emit-trace 11)
  (b77-mrc-tls 12)
  (b77-mov32 5 +b77-harr2+)
  (b77-ldr 6 10 #x18)                   ; hDirectSrv
  (b77-str 6 5 0)
  ;; ReplyAndReceive([hDirectSrv], 1, 0)
  (b77-mov-reg 1 5)
  (b77-mov-imm 2 1)
  (b77-mov-imm 3 0)
  (b77-svc #x4F)
  (b77-emit-trace 13)
  ;; Receive MoveHandle at TLS+#x8C (hdr=#x00020002, desc=#x10 at +0x84, handle at +0x88)
  (b77-ldr 4 12 #x88)
  (b77-mov-reg 0 4)
  (b77-svc #x18)                        ; SignalEvent(moved handle)
  (b77-emit-save-res 25 0)              ; +ok+
  (b77-mov-reg 0 4)
  (b77-svc #x23)                        ; CloseHandle(moved handle)
  ;; Reply-only ReplyAndReceive(0, 0, hDirectSrv)
  (b77-mov32 0 #x00020040)
  (b77-str 0 12 #x80)
  (b77-mov-imm 0 0)
  (b77-str 0 12 #x84)
  (b77-mov-imm 1 0)
  (b77-mov-imm 2 0)
  (b77-mov-reg 3 6)
  (b77-svc #x4F)
  (b77-emit-save-res 26 0)              ; +ok+
  (b77-mov-reg 0 6)
  (b77-svc #x23)                        ; CloseHandle(hDirectSrv)
  (b77-svc #x09)                        ; ExitThread
  nil)

;;; ---- Main Thread (Priority #x30) ---------------------------------------------------------------

(defun b77-build-main ()
  (b77-org +b77-code-base+)
  (b77-emit-prologue)
  (b77-mrc-tls 12)

  ;; === Part 1: Named Port + Multi-Thread IPC ===
  ;; CreatePort(name="ipc:t77", maxSessions=0) -> +r-out-of-range+
  (b77-mov32 2 +b77-port-name+)
  (b77-mov-imm 3 0)
  (b77-svc #x47)
  (b77-emit-save-res 0 0)
  ;; CreatePort(name="ipc:t77", maxSessions=2) -> +ok+, R1=hServerPort, R2=hClientPort
  (b77-mov32 2 +b77-port-name+)
  (b77-mov-imm 3 2)
  (b77-svc #x47)
  (b77-emit-save-res 1 0)
  (b77-str 1 10 #x04)
  (b77-str 2 10 #x08)
  ;; Duplicate port name -> +r-invalid-state+
  (b77-mov32 2 +b77-port-name+)
  (b77-mov-imm 3 1)
  (b77-svc #x47)
  (b77-emit-save-res 2 0)
  ;; AcceptSession on empty port -> +r-not-found+
  (b77-ldr 1 10 #x04)
  (b77-svc #x4A)
  (b77-emit-save-res 3 0)
  ;; Spawn Port Server (prio #x28 -> runs immediately, Trace 1, blocks in ReplyAndReceive)
  (b77-emit-spawn +b77-fn-port-srv+ #x0801E000 #x28 0 #x30)
  (b77-emit-trace 2)
  ;; ConnectToPort("ipc:t77") -> wakes Port Server (Trace 3) -> hClient1
  (b77-mov32 1 +b77-port-name+)
  (b77-svc #x2D)
  (b77-emit-save-res 4 0)
  (b77-str 1 10 #x0C)
  (b77-emit-trace 4)
  ;; CreateSessionToPort(hClientPort) -> wakes Port Server (Trace 5) -> hClient2
  (b77-ldr 1 10 #x08)
  (b77-svc #x48)
  (b77-emit-save-res 8 0)
  (b77-str 1 10 #x10)
  (b77-emit-trace 6)
  ;; 3rd connection exceeds maxSessions=2 -> +r-max-connections+
  (b77-mov32 1 +b77-port-name+)
  (b77-svc #x2D)
  (b77-emit-save-res 10 0)
  ;; Create sticky event hEvCopy for CopyHandle test
  (b77-mov-imm 1 1)
  (b77-svc #x17)
  (b77-str 1 10 #x14)
  ;; Build IPC request in main TLS+#x80:
  ;;   word0: #x00010086 (cmd=1, 2 normal words, 6 translate words)
  ;;   word1: #x11112222, word2: #x33334444
  ;;   word3: #x00000020 (PID), word4: 0
  ;;   word5: #x00000000 (CopyHandle, 1 handle), word6: hEvCopy
  ;;   word7: #x00020002 (StaticBuffer id=0, size=8), word8: +b77-sbuf-send+
  (b77-mov32 0 #x00010086)
  (b77-str 0 12 #x80)
  (b77-mov32 0 #x11112222)
  (b77-str 0 12 #x84)
  (b77-mov32 0 #x33334444)
  (b77-str 0 12 #x88)
  (b77-mov-imm 0 #x20)
  (b77-str 0 12 #x8C)
  (b77-mov-imm 0 0)
  (b77-str 0 12 #x90)
  (b77-str 0 12 #x94)
  (b77-ldr 0 10 #x14)
  (b77-str 0 12 #x98)
  (b77-mov32 0 #x00020002)
  (b77-str 0 12 #x9C)
  (b77-mov32 0 +b77-sbuf-send+)
  (b77-str 0 12 #xA0)
  ;; SendSyncRequest(hClient1) -> Port Server runs (Trace 7) and replies
  (b77-ldr 0 10 #x0C)
  (b77-svc #x32)
  (b77-emit-trace 8)
  (b77-emit-save-res 16 0)              ; +ok+
  (b77-ldr 0 12 #x84)
  (b77-emit-save-res 17 0)              ; reply word1 = +ok+
  (b77-ldr 0 12 #x88)
  (b77-emit-save-res 18 0)              ; reply word2 = 0x44446666
  ;; Verify hEvCopy was signaled by server's copied handle
  (b77-ldr 0 10 #x14)
  (b77-mov-imm 2 0)
  (b77-mov-imm 3 0)
  (b77-svc #x24)
  (b77-emit-save-res 19 0)              ; +ok+
  ;; Close hClient1 -> wakes Port Server with +r-session-closed+ (Trace 9), server closes all & exits
  (b77-ldr 0 10 #x0C)
  (b77-svc #x23)
  (b77-emit-save-res 20 0)              ; +ok+
  (b77-emit-trace 10)
  ;; SendSyncRequest(hClient2) after server closed hServerSess2 -> +r-session-closed+
  (b77-ldr 0 10 #x10)
  (b77-svc #x32)
  (b77-emit-save-res 23 0)
  ;; Cleanup Part 1 handles & join Port Server
  (b77-ldr 0 10 #x10)
  (b77-svc #x23)
  (b77-ldr 0 10 #x08)
  (b77-svc #x23)
  (b77-ldr 0 10 #x14)
  (b77-svc #x23)
  (b77-emit-join #x30)

  ;; === Part 2: Direct CreateSession + MoveHandle ===
  (b77-svc #x49)                        ; CreateSession -> R1=hDirectSrv, R2=hDirectCli
  (b77-emit-save-res 24 0)
  (b77-str 1 10 #x18)
  (b77-str 2 10 #x1C)
  (b77-emit-spawn +b77-fn-sess-srv+ #x0801D000 #x28 0 #x34)
  (b77-emit-trace 12)
  ;; Create event hMoveEv and move it to Direct Session Server
  (b77-mov-imm 1 0)
  (b77-svc #x17)
  (b77-str 1 10 #x20)
  (b77-mov32 0 #x00020002)              ; cmd=2, 0 normal, 2 translate
  (b77-str 0 12 #x80)
  (b77-mov-imm 0 #x10)                  ; MoveHandle, 1 handle
  (b77-str 0 12 #x84)
  (b77-ldr 0 10 #x20)
  (b77-str 0 12 #x88)
  (b77-ldr 0 10 #x1C)
  (b77-svc #x32)                        ; SendSyncRequest(hDirectCli) -> Trace 13
  (b77-emit-trace 14)
  (b77-emit-save-res 27 0)              ; +ok+
  ;; Closing original hMoveEv must fail with +r-invalid-handle+ (moved!)
  (b77-ldr 0 10 #x20)
  (b77-svc #x23)
  (b77-emit-save-res 28 0)
  (b77-ldr 0 10 #x1C)
  (b77-svc #x23)
  (b77-emit-join #x34)

  ;; === Part 3: Shared Memory Blocks + Permission Checks ===
  ;; CreateMemoryBlock(other=3, addr=0, size=0, my=3) -> +r-misaligned-size+
  (b77-mov-imm 0 3)
  (b77-mov-imm 1 0)
  (b77-mov-imm 2 0)
  (b77-mov-imm 3 3)
  (b77-svc #x1E)
  (b77-emit-save-res 29 0)
  ;; Misaligned addr -> +r-misaligned-address+
  (b77-mov-imm 0 3)
  (b77-mov32 1 (+ +b77-shm-src+ 1))
  (b77-mov32 2 #x1000)
  (b77-mov-imm 3 3)
  (b77-svc #x1E)
  (b77-emit-save-res 30 0)
  ;; Invalid my_perm=4 (execute) -> +r-invalid-combination+
  (b77-mov-imm 0 3)
  (b77-mov32 1 +b77-shm-src+)
  (b77-mov32 2 #x1000)
  (b77-mov-imm 3 4)
  (b77-svc #x1E)
  (b77-emit-save-res 31 0)
  ;; Invalid my_perm=DONTCARE -> +r-invalid-combination+
  (b77-mov-imm 0 3)
  (b77-mov32 1 +b77-shm-src+)
  (b77-mov32 2 #x1000)
  (b77-mov32 3 #x10000000)
  (b77-svc #x1E)
  (b77-emit-save-res 32 0)
  ;; Write sentinel #xCAFEBABE to +b77-shm-src+, create app-backed block (other=1 RO, my=3 RW)
  (b77-mov32 4 +b77-shm-src+)
  (b77-mov32 0 #xCAFEBABE)
  (b77-str 0 4 0)
  (b77-mov-imm 0 1)                     ; other_perm = 1 (RO)
  (b77-mov-reg 1 4)
  (b77-mov32 2 #x1000)
  (b77-mov-imm 3 3)                     ; my_perm = 3 (RW)
  (b77-svc #x1E)
  (b77-emit-save-res 33 0)
  (b77-str 1 10 #x24)                   ; hBlkApp
  ;; MapMemoryBlock with invalid my_perm=4 -> +r-invalid-combination+
  (b77-ldr 0 10 #x24)
  (b77-mov32 1 +b77-shm-alias+)
  (b77-mov-imm 2 4)
  (b77-mov32 3 #x10000000)
  (b77-svc #x1F)
  (b77-emit-save-res 34 0)
  ;; MapMemoryBlock with mismatched other_perm=3 (block has 1) -> +r-invalid-combination+
  (b77-ldr 0 10 #x24)
  (b77-mov32 1 +b77-shm-alias+)
  (b77-mov-imm 2 1)
  (b77-mov-imm 3 3)
  (b77-svc #x1F)
  (b77-emit-save-res 35 0)
  ;; MapMemoryBlock valid (my=1 R, other=DONTCARE) -> +ok+
  (b77-ldr 0 10 #x24)
  (b77-mov32 1 +b77-shm-alias+)
  (b77-mov-imm 2 1)
  (b77-mov32 3 #x10000000)
  (b77-svc #x1F)
  (b77-emit-save-res 36 0)
  ;; Read alias word 0 -> #xCAFEBABE
  (b77-mov32 5 +b77-shm-alias+)
  (b77-ldr 0 5 0)
  (b77-emit-save-res 37 0)
  ;; Write word 1 via source, read via alias -> #x12345678
  (b77-mov32 0 #x12345678)
  (b77-str 0 4 4)
  (b77-ldr 0 5 4)
  (b77-emit-save-res 38 0)
  ;; QueryMemory(+b77-shm-alias+) -> R3=perm (1), R4=state (+ms-shared+=6)
  (b77-mov-reg 2 5)
  (b77-svc #x02)
  (b77-emit-save-res 39 4)              ; state = 6
  (b77-emit-save-res 40 3)              ; perm = 1
  ;; UnmapMemoryBlock(hBlkApp, +b77-shm-alias+) -> +ok+, second unmap -> +r-invalid-address+
  (b77-ldr 0 10 #x24)
  (b77-mov-reg 1 5)
  (b77-svc #x20)
  (b77-emit-save-res 41 0)
  (b77-ldr 0 10 #x24)
  (b77-mov-reg 1 5)
  (b77-svc #x20)
  (b77-emit-save-res 42 0)
  ;; System-backed CreateMemoryBlock(addr=0, size=#x1000)
  (b77-mov-imm 0 3)
  (b77-mov-imm 1 0)
  (b77-mov32 2 #x1000)
  (b77-mov-imm 3 3)
  (b77-svc #x1E)
  (b77-emit-save-res 43 0)
  (b77-str 1 10 #x28)                   ; hBlkSys
  (b77-ldr 0 10 #x28)
  (b77-mov32 1 +b77-shm-sys+)
  (b77-mov-imm 2 3)
  (b77-mov32 3 #x10000000)
  (b77-svc #x1F)
  (b77-emit-save-res 44 0)
  (b77-mov32 6 +b77-shm-sys+)
  (b77-mov32 0 #xDEADBEEF)
  (b77-str 0 6 0)
  (b77-ldr 0 6 0)
  (b77-emit-save-res 45 0)
  (b77-ldr 0 10 #x28)
  (b77-mov-reg 1 6)
  (b77-svc #x20)
  (b77-emit-save-res 46 0)

  ;; === Part 4: DuplicateHandle + CloseHandle Refcount Lifecycle ===
  ;; DuplicateHandle(0) -> +r-invalid-handle+
  (b77-mov-imm 1 0)
  (b77-svc #x27)
  (b77-emit-save-res 47 0)
  ;; DuplicateHandle(hBlkSys) -> hBlkDup
  (b77-ldr 1 10 #x28)
  (b77-svc #x27)
  (b77-emit-save-res 48 0)
  (b77-str 1 10 #x2C)
  ;; CloseHandle(hBlkSys) -> +ok+; second close -> +r-invalid-handle+
  (b77-ldr 0 10 #x28)
  (b77-svc #x23)
  (b77-emit-save-res 49 0)
  (b77-ldr 0 10 #x28)
  (b77-svc #x23)
  (b77-emit-save-res 50 0)
  ;; MapMemoryBlock(hBlkDup, +b77-shm-sys+) -> +ok+, data #xDEADBEEF preserved!
  (b77-ldr 0 10 #x2C)
  (b77-mov-reg 1 6)
  (b77-mov-imm 2 3)
  (b77-mov32 3 #x10000000)
  (b77-svc #x1F)
  (b77-emit-save-res 51 0)
  (b77-ldr 0 6 0)
  (b77-emit-save-res 52 0)
  ;; Unmap and close remaining block handles
  (b77-ldr 0 10 #x2C)
  (b77-mov-reg 1 6)
  (b77-svc #x20)
  (b77-emit-save-res 53 0)
  (b77-ldr 0 10 #x2C)
  (b77-svc #x23)
  (b77-emit-save-res 54 0)
  (b77-ldr 0 10 #x24)
  (b77-svc #x23)
  (b77-emit-save-res 55 0)

  (b77-svc #x03)                        ; ExitProcess
  nil)

;;; ---- Verification & Entry Point ----------------------------------------------------------------

(defun b77-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b77-fail* (+ *b77-fail* 1)))
  nil)

(defun b77-res (slot)
  (declare (type u32 slot))
  (rd32 (+ +b77-res-base+ (* slot 4))))

(defun b77-tr (idx)
  (declare (type u32 idx))
  (rd32 (+ +b77-trace+ (* idx 4))))

(defun run-hle-kernel-ipc-shm-batch77 ()
  (setq *b77-fail* 0 *fmt-verbose* 0 *main-prio* #x30)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  (ctr-map +b77-code-base+ #x10000 +ms-static+ (logior +perm-r+ +perm-x+))
  (ctr-map +b77-state+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  ;; FCRAM-backed private page at +b77-shm-src+ so MapMemoryBlock can mirror it at +b77-shm-alias+
  (fc-alloc +b77-shm-src+ #x1000 1)
  (ctr-map +b77-shm-src+ #x1000 +ms-private+ (logior +perm-r+ +perm-w+))
  ;; Thread stacks (leaving +b77-shm-alias+ and +b77-shm-sys+ free for MapMemoryBlock)
  (ctr-map +b77-stacks-base+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (host-mem-zero +b77-state+ #x4000)
  ;; "ipc:t77\0"
  (wr32 +b77-port-name+ #x3A637069)
  (wr32 (+ +b77-port-name+ 4) #x00373774)
  ;; "HELLO77!\0"
  (wr32 +b77-sbuf-send+ #x4C4C4548)
  (wr32 (+ +b77-sbuf-send+ 4) #x2137374F)
  (wr8 (+ +b77-sbuf-send+ 8) 0)
  (b77-build-port-server)
  (b77-build-sess-server)
  (b77-build-main)
  (ctr-start +b77-code-base+ #x0801F000)
  (let ((rc (cpu-run 200000000)))
    (declare (type u32 rc))
    ;; Execution health
    (b77-check 1 rc +cpu-stop+)
    (b77-check 2 *cpu-faulted* 0)
    (b77-check 3 (wrap 32 *exit-code*) 0)
    (b77-check 4 *threads-made* 3)
    ;; Part 1: Named port + multi-thread IPC + CopyHandle + StaticBuffer + disconnect
    (b77-check 10 (b77-res 0) +r-out-of-range+)
    (b77-check 11 (b77-res 1) +ok+)
    (b77-check 12 (b77-res 2) +r-invalid-state+)
    (b77-check 13 (b77-res 3) +r-not-found+)
    (b77-check 14 (b77-res 4) +ok+)
    (b77-check 15 (b77-res 5) +ok+)
    (b77-check 16 (b77-res 6) 0)
    (b77-check 17 (b77-res 7) +ok+)
    (b77-check 18 (b77-res 8) +ok+)
    (b77-check 19 (b77-res 9) +ok+)
    (b77-check 20 (b77-res 10) +r-max-connections+)
    (b77-check 21 (b77-res 11) #x11112222)
    (b77-check 22 (b77-res 12) #x33334444)
    (b77-check 23 (b77-res 13) #x10)
    (b77-check 24 (b77-res 14) +ok+)
    (b77-check 25 (b77-res 15) #x4C4C4548)
    (b77-check 26 (b77-res 16) +ok+)
    (b77-check 27 (b77-res 17) +ok+)
    (b77-check 28 (b77-res 18) #x44446666)
    (b77-check 29 (b77-res 19) +ok+)
    (b77-check 30 (b77-res 20) +ok+)
    (b77-check 31 (b77-res 21) +r-session-closed+)
    (b77-check 32 (b77-res 22) 1)
    (b77-check 33 (b77-res 23) +r-session-closed+)
    ;; Part 2: Direct CreateSession + MoveHandle + reply-only ReplyAndReceive
    (b77-check 40 (b77-res 24) +ok+)
    (b77-check 41 (b77-res 25) +ok+)
    (b77-check 42 (b77-res 26) +ok+)
    (b77-check 43 (b77-res 27) +ok+)
    (b77-check 44 (b77-res 28) +r-invalid-handle+)
    ;; Part 3: Shared memory blocks + permission checks + alias coherence + QueryMemory
    (b77-check 50 (b77-res 29) +r-misaligned-size+)
    (b77-check 51 (b77-res 30) +r-misaligned-address+)
    (b77-check 52 (b77-res 31) +r-invalid-combination+)
    (b77-check 53 (b77-res 32) +r-invalid-combination+)
    (b77-check 54 (b77-res 33) +ok+)
    (b77-check 55 (b77-res 34) +r-invalid-combination+)
    (b77-check 56 (b77-res 35) +r-invalid-combination+)
    (b77-check 57 (b77-res 36) +ok+)
    (b77-check 58 (b77-res 37) #xCAFEBABE)
    (b77-check 59 (b77-res 38) #x12345678)
    (b77-check 60 (b77-res 39) +ms-shared+)
    (b77-check 61 (b77-res 40) 1)
    (b77-check 62 (b77-res 41) +ok+)
    (b77-check 63 (b77-res 42) +r-invalid-address+)
    (b77-check 64 (b77-res 43) +ok+)
    (b77-check 65 (b77-res 44) +ok+)
    (b77-check 66 (b77-res 45) #xDEADBEEF)
    (b77-check 67 (b77-res 46) +ok+)
    ;; Part 4: DuplicateHandle + CloseHandle refcount lifecycle
    (b77-check 70 (b77-res 47) +r-invalid-handle+)
    (b77-check 71 (b77-res 48) +ok+)
    (b77-check 72 (b77-res 49) +ok+)
    (b77-check 73 (b77-res 50) +r-invalid-handle+)
    (b77-check 74 (b77-res 51) +ok+)
    (b77-check 75 (b77-res 52) #xDEADBEEF)
    (b77-check 76 (b77-res 53) +ok+)
    (b77-check 77 (b77-res 54) +ok+)
    (b77-check 78 (b77-res 55) +ok+)
    ;; Exact 14-step live multi-thread IPC trace ordering
    (b77-check 80 (rd32 +b77-state+) 14)
    (dotimes (i 14)
      (b77-check (+ 81 i) (b77-tr i) (+ 1 i)))
    ;; Zero stand-ins, zero unknown SVCs, zero unknown IPCs
    (b77-check 100 *srv-standins* 0)
    (b77-check 101 *svc-unknown* 0)
    (b77-check 102 *ipc-unknown-count* 0))
  (say 0 "ctr_hle_kernel_ipc_shm_batch77: " (udec *b77-fail*) " failures")
  (if (= *b77-fail* 0) 0 1))

(unless (= (run-hle-kernel-ipc-shm-batch77) 0)
  (error "ctr_hle_kernel_ipc_shm_batch77 failed"))
