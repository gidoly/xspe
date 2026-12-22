;;;; hle_live_arm11_net_media_ext_services_batch82.lisp - Live ARM11 Guest Machine Code Driving
;;;; System/Process/Thread/Handle Info SVCs (#x28-#x2C) + Extended Commercial-Game Network,
;;;; Media, and Hardware Services (boss:U, cecd:u, nfc:u, ir:USER, cam:u, soc:U, http:C,
;;;; ssl:C, nwm::UDS, mvd:STD) (Batch 82).
;;;;
;;;; Exercises live ARM11 machine code via (ctr-start) + (cpu-run) using real ARMv6 SVC
;;;; instructions (#x1E CreateMemoryBlock, #x1F MapMemoryBlock, #x20 UnmapMemoryBlock,
;;;; #x23 CloseHandle, #x28 GetSystemTick, #x29 GetHandleInfo, #x2A GetSystemInfo,
;;;; #x2B GetProcessInfo, #x2C GetThreadInfo, #x2D ConnectToPort, #x32 SendSyncRequest,
;;;; #x03 ExitProcess) and TLS IPC command buffers (MRC p15, c13, c0, 3):
;;;;   1. Info SVCs:
;;;;      - GetSystemTick (#x28) monotonic advance across live ARM11 loop.
;;;;      - GetSystemInfo (#x2A: process count=5, Luma3DS app-size, app memory used).
;;;;      - GetProcessInfo (#x2B on #xFFFF8001: memory used, linear phys-virt offset).
;;;;      - GetThreadInfo (#x2C on #xFFFF8000: TLS address matching CP15 TPIDRURO).
;;;;      - GetHandleInfo (#x29 on #xFFFF8001 type 0 and on srv: session handle type 1).
;;;;   2. srv: ConnectToPort -> RegisterClient -> GetServiceHandle for 10 services.
;;;;   3. boss:U (InitializeSession, RegisterTask, GetTaskIdList, UnregisterTask, GetTaskIdList).
;;;;   4. cecd:u (GetCecdState / GetCecStateAbbreviated, GetCecInfoEventHandle).
;;;;   5. nfc:u (Initialize, GetTagState, Shutdown, GetTagState).
;;;;   6. ir:USER (CreateMemoryBlock, MapMemoryBlock/UnmapMemoryBlock, InitializeIrNopShared,
;;;;      GetConnectionStatusEvent, FinalizeIrNop).
;;;;   7. cam:u (IsBusy, GetMaxBytes, SetSize).
;;;;   8. soc:U (InitializeSockets, GetHostId, ShutdownSockets).
;;;;   9. http:C (Initialize, CreateContext, CloseContext, Finalize).
;;;;  10. ssl:C (Initialize, CreateRootCertChain, DestroyRootCertChain).
;;;;  11. nwm::UDS (CreateMemoryBlock, InitializeWithVersion, GetConnectionStatus, Shutdown).
;;;;  12. mvd:STD (Initialize, GetStatus, Shutdown, GetStatus).
;;;;  13. Clean CloseHandle for all opened handles + ExitProcess.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b82-pc* *b82-fail*))
(defparameter *b82-pc* 0)
(defparameter *b82-fail* 0)

(defconstant +b82-code-base+    #x00100000)
(defconstant +b82-state+        #x08000000)
(defconstant +b82-res-base+     #x08000100)
(defconstant +b82-str-srv+      #x08000400)
(defconstant +b82-boss-task+    #x08000500)
(defconstant +b82-boss-list+    #x08000540)
(defconstant +b82-http-url+     #x08000600)
(defconstant +b82-stacks-base+  #x0801C000)

(defconstant +b82-ir-buf+       #x08300000)
(defconstant +b82-ir-alias+     #x08310000)
(defconstant +b82-uds-buf+      #x08400000)

;;; ---- State Offsets (relative to R10 = +b82-state+) ---------------------------------------------
;;   +0x04: hSrv        +0x08: hBoss       +0x0C: hCecd       +0x10: hNfc
;;   +0x14: hIr         +0x18: hCam        +0x1C: hSoc        +0x20: hHttp
;;   +0x24: hSsl        +0x28: hUds        +0x2C: hMvd        +0x30: hCecdEvt
;;   +0x34: hIrBlk      +0x38: hIrEvt      +0x3C: hUdsBlk     +0x40: hUdsEvt
;;   +0x44: httpCtxId   +0x48: sslChainId

;;; ---- ARM11 (ARMv6) Machine-Code Emitter Helpers ------------------------------------------------

(defun b82-org (addr)
  (declare (type u32 addr))
  (setq *b82-pc* addr)
  nil)

(defun b82-emit (w)
  (declare (type u32 w))
  (wr32 *b82-pc* w)
  (setq *b82-pc* (+ *b82-pc* 4))
  nil)

(defun b82-mov-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b82-emit (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF))))

(defun b82-orr-imm (rd rn imm8 rot4)
  (declare (type u32 rd rn imm8 rot4))
  (b82-emit (logior #xE3800000 (ash rn 16) (ash rd 12) (ash (logand rot4 #xF) 8) (logand imm8 #xFF))))

(defun b82-mov32 (rd val)
  (declare (type u32 rd val))
  (b82-mov-imm rd (logand val #xFF))
  (let ((b1 (logand (ash val -8) #xFF))
        (b2 (logand (ash val -16) #xFF))
        (b3 (logand (ash val -24) #xFF)))
    (declare (type u32 b1 b2 b3))
    (unless (= b1 0) (b82-orr-imm rd rd b1 12))
    (unless (= b2 0) (b82-orr-imm rd rd b2 8))
    (unless (= b3 0) (b82-orr-imm rd rd b3 4)))
  nil)

(defun b82-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (b82-emit (logior #xE2500000 (ash rn 16) (ash rd 12) (logand imm8 #xFF))))

(defun b82-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (b82-emit (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b82-str (rd rn off)
  (declare (type u32 rd rn off))
  (b82-emit (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b82-mrc-tls (rd)
  "MRC p15, 0, Rd, c13, c0, 3 (read TPIDRURO = TLS base)"
  (declare (type u32 rd))
  (b82-emit (logior #xEE1D0F70 (ash rd 12))))

(defun b82-svc (n)
  (declare (type u32 n))
  (b82-emit (logior #xEF000000 (logand n #xFF))))

(defun b82-save-res (slot reg)
  "Store REG into results[SLOT] at +b82-res-base+ + SLOT*4."
  (declare (type u32 slot reg))
  (b82-str reg 10 (+ #x100 (* slot 4)))
  nil)

(defun b82-cb-wr (word val)
  "Write immediate VAL into TLS command buffer word WORD (R12 = TLS base); clobbers R0."
  (declare (type u32 word val))
  (b82-mov32 0 val)
  (b82-str 0 12 (+ #x80 (* word 4)))
  nil)

(defun b82-send-sync (state-off)
  "SendSyncRequest on handle at [R10 + state-off]."
  (declare (type u32 state-off))
  (b82-ldr 0 10 state-off)
  (b82-svc #x32)
  nil)

(defun b82-get-service (w0 w1 len dst-off res-rc-slot res-h-slot)
  "Call srv:GetServiceHandle(w0, w1, len, 0), save reply rc & moved session handle."
  (declare (type u32 w0 w1 len dst-off res-rc-slot res-h-slot))
  (b82-cb-wr 0 #x00050100)
  (b82-cb-wr 1 w0)
  (b82-cb-wr 2 w1)
  (b82-cb-wr 3 len)
  (b82-cb-wr 4 0)
  (b82-send-sync #x04)
  (b82-ldr 1 12 #x84)
  (b82-save-res res-rc-slot 1)
  (b82-ldr 1 12 #x8C)
  (b82-str 1 10 dst-off)
  (b82-save-res res-h-slot 1)
  nil)

(defun b82-close-state-handle (state-off)
  "CloseHandle([R10 + state-off])."
  (declare (type u32 state-off))
  (b82-ldr 0 10 state-off)
  (b82-svc #x23)
  nil)

;;; ---- Main ARM11 Guest Program ------------------------------------------------------------------

(defun b82-build-main ()
  (b82-org +b82-code-base+)
  ;; R10 = +b82-state+, R12 = TLS base (via CP15 TPIDRURO)
  (b82-mov32 10 +b82-state+)
  (b82-mrc-tls 12)

  ;; === Part 1: Info SVCs (GetSystemTick #x28, GetHandleInfo #x29, GetSystemInfo #x2A,
  ;;                        GetProcessInfo #x2B, GetThreadInfo #x2C) ===
  ;; 1a. GetSystemTick (#x28) -> R0:R1 = t0, spin 16 iterations, GetSystemTick -> R0:R1 = t1
  (b82-svc #x28)
  (b82-save-res 0 0)                    ; t0_lo
  (b82-save-res 1 1)                    ; t0_hi
  (b82-mov-imm 6 16)
  (b82-subs-imm 6 6 1)                  ; loop: SUBS R6, R6, #1
  (b82-emit #x1AFFFFFD)                 ; BNE loop (target - (pc+8) = -12 = -3 words)
  (b82-svc #x28)
  (b82-save-res 2 0)                    ; t1_lo
  (b82-save-res 3 1)                    ; t1_hi

  ;; 1b. GetSystemInfo (#x2A): type=26 (system process count = 5)
  (b82-mov-imm 1 26)
  (b82-mov-imm 2 0)
  (b82-svc #x2A)
  (b82-save-res 4 0)                    ; +ok+
  (b82-save-res 5 1)                    ; 5
  (b82-save-res 6 2)                    ; 0
  ;; GetSystemInfo (#x2A): type=#x10000, param=#x80 (app region size = *app-size*)
  (b82-mov32 1 #x00010000)
  (b82-mov-imm 2 #x80)
  (b82-svc #x2A)
  (b82-save-res 7 0)                    ; +ok+
  (b82-save-res 8 1)                    ; *app-size*
  ;; GetSystemInfo (#x2A): type=0, param=1 (app memory used = fc-used)
  (b82-mov-imm 1 0)
  (b82-mov-imm 2 1)
  (b82-svc #x2A)
  (b82-save-res 9 0)                    ; +ok+
  (b82-save-res 10 1)                   ; fc-used (>= #x3000)

  ;; 1c. GetProcessInfo (#x2B) on current process (#xFFFF8001): type=0 (memory used)
  (b82-mov32 1 #xFFFF8001)
  (b82-mov-imm 2 0)
  (b82-svc #x2B)
  (b82-save-res 11 0)                   ; +ok+
  (b82-save-res 12 1)                   ; matches fc-used (res 10)
  ;; GetProcessInfo (#x2B) on #xFFFF8001: type=20 (linear phys - virt)
  (b82-mov32 1 #xFFFF8001)
  (b82-mov-imm 2 20)
  (b82-svc #x2B)
  (b82-save-res 13 0)                   ; +ok+
  (b82-save-res 14 1)                   ; (wrap 32 (- +fcram-phys+ *linear-base*))

  ;; 1d. GetThreadInfo (#x2C) on current thread (#xFFFF8000): type=#x10000 (TLS address)
  (b82-mov32 1 #xFFFF8000)
  (b82-mov32 2 #x00010000)
  (b82-svc #x2C)
  (b82-save-res 15 0)                   ; +ok+
  (b82-save-res 16 1)                   ; TLS base
  (b82-save-res 17 12)                  ; R12 (TPIDRURO)

  ;; 1e. GetHandleInfo (#x29) on current process (#xFFFF8001): type=0 (creation tick = 0)
  (b82-mov32 1 #xFFFF8001)
  (b82-mov-imm 2 0)
  (b82-svc #x29)
  (b82-save-res 18 0)                   ; +ok+
  (b82-save-res 19 1)                   ; 0
  (b82-save-res 20 2)                   ; 0

  ;; === Part 2: srv: ConnectToPort -> RegisterClient -> GetHandleInfo(hSrv, 1) -> 10 Services ===
  (b82-mov32 1 +b82-str-srv+)
  (b82-svc #x2D)                        ; ConnectToPort("srv:")
  (b82-save-res 23 0)                   ; +ok+
  (b82-str 1 10 #x04)                   ; hSrv
  (b82-save-res 24 1)
  ;; GetHandleInfo(hSrv, type=1) -> refcount - 1 = 0
  (b82-ldr 1 10 #x04)
  (b82-mov-imm 2 1)
  (b82-svc #x29)
  (b82-save-res 21 0)                   ; +ok+
  (b82-save-res 22 1)                   ; 0
  ;; RegisterClient (#x00010002, PID desc #x20, 0)
  (b82-cb-wr 0 #x00010002)
  (b82-cb-wr 1 #x20)
  (b82-cb-wr 2 0)
  (b82-send-sync #x04)
  (b82-save-res 25 0)                   ; SVC rc = +ok+
  (b82-ldr 1 12 #x84)
  (b82-save-res 26 1)                   ; IPC rc = +ok+
  ;; Open boss:U, cecd:u, nfc:u, ir:USER, cam:u, soc:U, http:C, ssl:C, nwm::UDS, mvd:STD
  (b82-get-service #x73736F62 #x0000553A 6 #x08 27 28) ; "boss:U"
  (b82-get-service #x64636563 #x0000753A 6 #x0C 29 30) ; "cecd:u"
  (b82-get-service #x3A63666E #x00000075 5 #x10 31 32) ; "nfc:u"
  (b82-get-service #x553A7269 #x00524553 7 #x14 33 34) ; "ir:USER"
  (b82-get-service #x3A6D6163 #x00000075 5 #x18 35 36) ; "cam:u"
  (b82-get-service #x3A636F73 #x00000055 5 #x1C 37 38) ; "soc:U"
  (b82-get-service #x70747468 #x0000433A 6 #x20 39 40) ; "http:C"
  (b82-get-service #x3A6C7373 #x00000043 5 #x24 41 42) ; "ssl:C"
  (b82-get-service #x3A6D776E #x5344553A 8 #x28 43 44) ; "nwm::UDS"
  (b82-get-service #x3A64766D #x00445453 7 #x2C 45 46) ; "mvd:STD"

  ;; === Part 3: boss:U ===
  ;; InitializeSession (#x01: prog_id lo/hi)
  (b82-cb-wr 0 #x00010082)
  (b82-cb-wr 1 #x00040000)
  (b82-cb-wr 2 #x00030800)
  (b82-send-sync #x08)
  (b82-ldr 1 12 #x84)
  (b82-save-res 47 1)                   ; +ok+
  ;; RegisterTask (#x0B: task_id_size=8, unk1=0, unk2=0, desc=#x8A, addr=+b82-boss-task+)
  (b82-cb-wr 0 #x000B00C2)
  (b82-cb-wr 1 8)
  (b82-cb-wr 2 0)
  (b82-cb-wr 3 0)
  (b82-cb-wr 4 #x0000008A)
  (b82-cb-wr 5 +b82-boss-task+)
  (b82-send-sync #x08)
  (b82-ldr 1 12 #x84)
  (b82-save-res 48 1)                   ; +ok+
  ;; Set TLS static receive buffer 0 (TLS + #x180) to +b82-boss-list+ (32 bytes)
  (b82-mov32 0 #x00080002)
  (b82-str 0 12 #x180)
  (b82-mov32 0 +b82-boss-list+)
  (b82-str 0 12 #x184)
  ;; GetTaskIdList (#x0E) -> count = 1, task ID written to +b82-boss-list+
  (b82-cb-wr 0 #x000E0000)
  (b82-send-sync #x08)
  (b82-ldr 1 12 #x84)
  (b82-save-res 49 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 50 1)                   ; 1
  (b82-mov32 6 +b82-boss-list+)
  (b82-ldr 0 6 0)
  (b82-save-res 51 0)                   ; #x54323842 ("B82T")
  (b82-ldr 0 6 4)
  (b82-save-res 52 0)                   ; #x314B5341 ("ASK1")
  ;; UnregisterTask (#x0C: size=8, unk=0, desc=#x8A, addr=+b82-boss-task+)
  (b82-cb-wr 0 #x000C0082)
  (b82-cb-wr 1 8)
  (b82-cb-wr 2 0)
  (b82-cb-wr 3 #x0000008A)
  (b82-cb-wr 4 +b82-boss-task+)
  (b82-send-sync #x08)
  (b82-ldr 1 12 #x84)
  (b82-save-res 53 1)                   ; +ok+
  ;; GetTaskIdList (#x0E) after unregister -> count = 0
  (b82-cb-wr 0 #x000E0000)
  (b82-send-sync #x08)
  (b82-ldr 1 12 #x84)
  (b82-save-res 54 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 55 1)                   ; 0

  ;; === Part 4: cecd:u ===
  ;; GetCecdState / GetCecStateAbbreviated (#x0E) -> 1 (idle)
  (b82-cb-wr 0 #x000E0000)
  (b82-send-sync #x0C)
  (b82-ldr 1 12 #x84)
  (b82-save-res 56 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 57 1)                   ; 1 (+cecd-state-idle+)
  ;; GetCecInfoEventHandle (#x0F) -> copied event handle
  (b82-cb-wr 0 #x000F0000)
  (b82-send-sync #x0C)
  (b82-ldr 1 12 #x84)
  (b82-save-res 58 1)                   ; +ok+
  (b82-ldr 1 12 #x8C)
  (b82-str 1 10 #x30)                   ; hCecdEvt
  (b82-save-res 59 1)                   ; non-zero

  ;; === Part 5: nfc:u ===
  ;; Initialize (#x01, op_type=2)
  (b82-cb-wr 0 #x00010040)
  (b82-cb-wr 1 2)
  (b82-send-sync #x10)
  (b82-ldr 1 12 #x84)
  (b82-save-res 60 1)                   ; +ok+
  ;; GetTagState (#x0D) -> 1 (+nfc-state-idle+)
  (b82-cb-wr 0 #x000D0000)
  (b82-send-sync #x10)
  (b82-ldr 1 12 #x84)
  (b82-save-res 61 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 62 1)                   ; 1
  ;; Shutdown (#x02, op_type=2)
  (b82-cb-wr 0 #x00020040)
  (b82-cb-wr 1 2)
  (b82-send-sync #x10)
  (b82-ldr 1 12 #x84)
  (b82-save-res 63 1)                   ; +ok+
  ;; GetTagState (#x0D) after Shutdown -> 0 (+nfc-state-uninit+)
  (b82-cb-wr 0 #x000D0000)
  (b82-send-sync #x10)
  (b82-ldr 1 12 #x84)
  (b82-save-res 64 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 65 1)                   ; 0

  ;; === Part 6: ir:USER ===
  ;; CreateMemoryBlock (SVC #x1E: other=3 RW, addr=+b82-ir-buf+, size=#x1000, my=3 RW)
  (b82-mov-imm 0 3)
  (b82-mov32 1 +b82-ir-buf+)
  (b82-mov32 2 #x1000)
  (b82-mov-imm 3 3)
  (b82-svc #x1E)
  (b82-save-res 66 0)                   ; +ok+
  (b82-str 1 10 #x34)                   ; hIrBlk
  (b82-save-res 67 1)                   ; non-zero
  ;; Exercise MapMemoryBlock (#x1F) + UnmapMemoryBlock (#x20) on hIrBlk
  (b82-ldr 0 10 #x34)
  (b82-mov32 1 +b82-ir-alias+)
  (b82-mov-imm 2 3)
  (b82-mov-imm 3 3)
  (b82-svc #x1F)
  (b82-save-res 68 0)                   ; +ok+
  (b82-ldr 0 10 #x34)
  (b82-mov32 1 +b82-ir-alias+)
  (b82-svc #x20)
  (b82-save-res 69 0)                   ; +ok+
  ;; InitializeIrNopShared (#x18: size=#x1000, recv=#x400/4, send=#x400/4, baud=4, copy hIrBlk)
  (b82-cb-wr 0 #x00180182)
  (b82-cb-wr 1 #x1000)
  (b82-cb-wr 2 #x0400)
  (b82-cb-wr 3 4)
  (b82-cb-wr 4 #x0400)
  (b82-cb-wr 5 4)
  (b82-cb-wr 6 4)
  (b82-cb-wr 7 0)
  (b82-ldr 0 10 #x34)
  (b82-str 0 12 #xA0)                   ; cmdbuf[8] = hIrBlk
  (b82-send-sync #x14)
  (b82-ldr 1 12 #x84)
  (b82-save-res 70 1)                   ; +ok+
  ;; Verify shared header byte 14 == 1 (word at +b82-ir-buf+ + 12 == #x00010000)
  (b82-mov32 6 +b82-ir-buf+)
  (b82-ldr 0 6 12)
  (b82-save-res 71 0)                   ; #x00010000
  ;; GetConnectionStatusEvent (#x0C) -> copied event handle
  (b82-cb-wr 0 #x000C0000)
  (b82-send-sync #x14)
  (b82-ldr 1 12 #x84)
  (b82-save-res 72 1)                   ; +ok+
  (b82-ldr 1 12 #x8C)
  (b82-str 1 10 #x38)                   ; hIrEvt
  (b82-save-res 73 1)                   ; non-zero
  ;; FinalizeIrNop (#x02)
  (b82-cb-wr 0 #x00020000)
  (b82-send-sync #x14)
  (b82-ldr 1 12 #x84)
  (b82-save-res 74 1)                   ; +ok+

  ;; === Part 7: cam:u ===
  ;; IsBusy (#x03: port 1) -> 0
  (b82-cb-wr 0 #x00030040)
  (b82-cb-wr 1 1)
  (b82-send-sync #x18)
  (b82-ldr 1 12 #x84)
  (b82-save-res 75 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 76 1)                   ; 0
  ;; GetMaxBytes (#x0D: width=320, height=240) -> 2560
  (b82-cb-wr 0 #x000D0080)
  (b82-cb-wr 1 320)
  (b82-cb-wr 2 240)
  (b82-send-sync #x18)
  (b82-ldr 1 12 #x84)
  (b82-save-res 77 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 78 1)                   ; 2560
  ;; SetSize (#x1F: cameras=1, preset=1 QVGA, contexts=1)
  (b82-cb-wr 0 #x001F00C0)
  (b82-cb-wr 1 1)
  (b82-cb-wr 2 1)
  (b82-cb-wr 3 1)
  (b82-send-sync #x18)
  (b82-ldr 1 12 #x84)
  (b82-save-res 79 1)                   ; +ok+

  ;; === Part 8: soc:U ===
  ;; InitializeSockets (#x01)
  (b82-cb-wr 0 #x00010044)
  (b82-cb-wr 1 #x10000)
  (b82-cb-wr 2 #x20)
  (b82-cb-wr 3 0)
  (b82-cb-wr 4 0)
  (b82-cb-wr 5 0)
  (b82-send-sync #x1C)
  (b82-ldr 1 12 #x84)
  (b82-save-res 80 1)                   ; +ok+
  ;; GetHostId (#x16) -> 0 (offline)
  (b82-cb-wr 0 #x00160000)
  (b82-send-sync #x1C)
  (b82-ldr 1 12 #x84)
  (b82-save-res 81 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 82 1)                   ; 0
  ;; ShutdownSockets (#x19)
  (b82-cb-wr 0 #x00190000)
  (b82-send-sync #x1C)
  (b82-ldr 1 12 #x84)
  (b82-save-res 83 1)                   ; +ok+

  ;; === Part 9: http:C ===
  ;; Initialize (#x01)
  (b82-cb-wr 0 #x00010044)
  (b82-cb-wr 1 #x1000)
  (b82-send-sync #x20)
  (b82-ldr 1 12 #x84)
  (b82-save-res 84 1)                   ; +ok+
  ;; CreateContext (#x02: url_len=17, method=1 GET, desc=#x11A, url=+b82-http-url+)
  (b82-cb-wr 0 #x00020082)
  (b82-cb-wr 1 17)
  (b82-cb-wr 2 1)
  (b82-cb-wr 3 #x0000011A)
  (b82-cb-wr 4 +b82-http-url+)
  (b82-send-sync #x20)
  (b82-ldr 1 12 #x84)
  (b82-save-res 85 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-str 1 10 #x44)                   ; httpCtxId
  (b82-save-res 86 1)                   ; 1
  ;; CloseContext (#x03: ctx_id=httpCtxId)
  (b82-cb-wr 0 #x00030040)
  (b82-ldr 0 10 #x44)
  (b82-str 0 12 #x84)
  (b82-send-sync #x20)
  (b82-ldr 1 12 #x84)
  (b82-save-res 87 1)                   ; +ok+
  ;; Finalize / Shutdown (#x39)
  (b82-cb-wr 0 #x00390000)
  (b82-send-sync #x20)
  (b82-ldr 1 12 #x84)
  (b82-save-res 88 1)                   ; +ok+

  ;; === Part 10: ssl:C ===
  ;; Initialize (#x01: PID desc #x20, 0)
  (b82-cb-wr 0 #x00010002)
  (b82-cb-wr 1 #x20)
  (b82-cb-wr 2 0)
  (b82-send-sync #x24)
  (b82-ldr 1 12 #x84)
  (b82-save-res 89 1)                   ; +ok+
  ;; CreateRootCertChain (#x03) -> chain ID = 1
  (b82-cb-wr 0 #x00030000)
  (b82-send-sync #x24)
  (b82-ldr 1 12 #x84)
  (b82-save-res 90 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-str 1 10 #x48)                   ; sslChainId
  (b82-save-res 91 1)                   ; 1
  ;; DestroyRootCertChain (#x04: chain_id=sslChainId)
  (b82-cb-wr 0 #x00040040)
  (b82-ldr 0 10 #x48)
  (b82-str 0 12 #x84)
  (b82-send-sync #x24)
  (b82-ldr 1 12 #x84)
  (b82-save-res 92 1)                   ; +ok+

  ;; === Part 11: nwm::UDS ===
  ;; CreateMemoryBlock (SVC #x1E: other=3 RW, addr=+b82-uds-buf+, size=#x2000, my=3 RW)
  (b82-mov-imm 0 3)
  (b82-mov32 1 +b82-uds-buf+)
  (b82-mov32 2 #x2000)
  (b82-mov-imm 3 3)
  (b82-svc #x1E)
  (b82-save-res 93 0)                   ; +ok+
  (b82-str 1 10 #x3C)                   ; hUdsBlk
  (b82-save-res 94 1)                   ; non-zero
  ;; InitializeWithVersion (#x1B: size=#x2000, NodeInfo words 2..11, version=#x400, copy hUdsBlk at word 14)
  (b82-cb-wr 0 #x001B0302)
  (b82-cb-wr 1 #x2000)
  (b82-cb-wr 2 1)
  (b82-cb-wr 3 0)
  (b82-cb-wr 4 0)
  (b82-cb-wr 5 0)
  (b82-cb-wr 6 0)
  (b82-cb-wr 7 0)
  (b82-cb-wr 8 0)
  (b82-cb-wr 9 0)
  (b82-cb-wr 10 0)
  (b82-cb-wr 11 0)
  (b82-cb-wr 12 #x0400)
  (b82-cb-wr 13 0)
  (b82-ldr 0 10 #x3C)
  (b82-str 0 12 #xB8)                   ; cmdbuf[14] = hUdsBlk
  (b82-send-sync #x28)
  (b82-ldr 1 12 #x84)
  (b82-save-res 95 1)                   ; +ok+
  (b82-ldr 1 12 #x8C)
  (b82-str 1 10 #x40)                   ; hUdsEvt
  (b82-save-res 96 1)                   ; non-zero
  ;; GetConnectionStatus (#x0B) -> status = 3 (NotConnected), reason = 0
  (b82-cb-wr 0 #x000B0000)
  (b82-send-sync #x28)
  (b82-ldr 1 12 #x84)
  (b82-save-res 97 1)                   ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 98 1)                   ; 3 (NotConnected)
  (b82-ldr 1 12 #x8C)
  (b82-save-res 99 1)                   ; 0 (reason)
  ;; Shutdown (#x03)
  (b82-cb-wr 0 #x00030000)
  (b82-send-sync #x28)
  (b82-ldr 1 12 #x84)
  (b82-save-res 100 1)                  ; +ok+

  ;; === Part 12: mvd:STD ===
  ;; Initialize (#x01: mode=1, in_type=0, out_type=0, workbuf=#x100000)
  (b82-cb-wr 0 #x00010100)
  (b82-cb-wr 1 1)
  (b82-cb-wr 2 0)
  (b82-cb-wr 3 0)
  (b82-cb-wr 4 #x00100000)
  (b82-send-sync #x2C)
  (b82-ldr 1 12 #x84)
  (b82-save-res 101 1)                  ; +ok+
  ;; GetStatus (#x0A) -> 1 (+mvd-status-idle+)
  (b82-cb-wr 0 #x000A0000)
  (b82-send-sync #x2C)
  (b82-ldr 1 12 #x84)
  (b82-save-res 102 1)                  ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 103 1)                  ; 1
  ;; Shutdown (#x02)
  (b82-cb-wr 0 #x00020000)
  (b82-send-sync #x2C)
  (b82-ldr 1 12 #x84)
  (b82-save-res 104 1)                  ; +ok+
  ;; GetStatus (#x0A) after Shutdown -> 0 (+mvd-status-uninit+)
  (b82-cb-wr 0 #x000A0000)
  (b82-send-sync #x2C)
  (b82-ldr 1 12 #x84)
  (b82-save-res 105 1)                  ; +ok+
  (b82-ldr 1 12 #x88)
  (b82-save-res 106 1)                  ; 0

  ;; === Part 13: Clean Handle Close & ExitProcess ===
  (b82-close-state-handle #x40)
  (b82-close-state-handle #x3C)
  (b82-close-state-handle #x38)
  (b82-close-state-handle #x34)
  (b82-close-state-handle #x30)
  (b82-close-state-handle #x2C)
  (b82-close-state-handle #x28)
  (b82-close-state-handle #x24)
  (b82-close-state-handle #x20)
  (b82-close-state-handle #x1C)
  (b82-close-state-handle #x18)
  (b82-close-state-handle #x14)
  (b82-close-state-handle #x10)
  (b82-close-state-handle #x0C)
  (b82-close-state-handle #x08)
  (b82-close-state-handle #x04)

  (b82-svc #x03)                        ; ExitProcess
  nil)

;;; ---- Verification & Entry Point ----------------------------------------------------------------

(defun b82-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b82-fail* (+ *b82-fail* 1)))
  nil)

(defun b82-check-nz (code got)
  (declare (type u32 code got))
  (when (= got 0)
    (say 0 "FAIL #" (udec code) ": expected non-zero, got 0")
    (setq *b82-fail* (+ *b82-fail* 1)))
  nil)

(defun b82-res (slot)
  (declare (type u32 slot))
  (rd32 (+ +b82-res-base+ (* slot 4))))

(defun run-hle-live-arm11-net-media-ext-services-batch82 ()
  (setq *b82-fail* 0 *fmt-verbose* 0 *main-prio* #x30)
  (stage-reset)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  ;; Map code, state, stacks, TLS, shared page, and fc-alloc-backed IR & UDS shared buffers
  (ctr-map +b82-code-base+ #x10000 +ms-static+ (logior +perm-r+ +perm-x+))
  (ctr-map +b82-state+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +b82-stacks-base+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +shared-page+ #x1000 +ms-static+ +perm-r+)
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (fc-alloc +b82-ir-buf+ #x1000 0)
  (ctr-map +b82-ir-buf+ #x1000 +ms-private+ (logior +perm-r+ +perm-w+))
  (fc-alloc +b82-uds-buf+ #x2000 0)
  (ctr-map +b82-uds-buf+ #x2000 +ms-private+ (logior +perm-r+ +perm-w+))
  (host-mem-zero +b82-state+ #x4000)
  (host-mem-zero +b82-ir-buf+ #x1000)
  (host-mem-zero +b82-uds-buf+ #x2000)
  ;; Populate "srv:\0", BOSS task ID "B82TASK1", and HTTP URL "http://127.0.0.1/\0"
  (wr32 +b82-str-srv+ #x3A767273)
  (wr8 (+ +b82-str-srv+ 4) 0)
  (wr32 +b82-boss-task+ #x54323842)
  (wr32 (+ +b82-boss-task+ 4) #x314B5341)
  (wr32 +b82-http-url+ #x70747468)
  (wr32 (+ +b82-http-url+ 4) #x312F2F3A)
  (wr32 (+ +b82-http-url+ 8) #x302E3732)
  (wr32 (+ +b82-http-url+ 12) #x312E302E)
  (wr8 (+ +b82-http-url+ 16) #x2F)
  (wr8 (+ +b82-http-url+ 17) 0)
  ;; Emit live ARM11 program & run to ExitProcess
  (b82-build-main)
  (ctr-start +b82-code-base+ #x0801F000)
  (let* ((rc (cpu-run *next-vblank*))
         (t0-lo (b82-res 0)) (t0-hi (b82-res 1))
         (t1-lo (b82-res 2)) (t1-hi (b82-res 3))
         (tick-adv (if (or (> t1-hi t0-hi) (and (= t1-hi t0-hi) (> t1-lo t0-lo))) 1 0))
         (exp-lin-off (wrap 32 (- +fcram-phys+ *linear-base*))))
    (declare (type u32 rc t0-lo t0-hi t1-lo t1-hi tick-adv exp-lin-off))
    ;; Execution health
    (b82-check 1 rc +cpu-stop+)
    (b82-check 2 *cpu-faulted* 0)
    (b82-check 3 (wrap 32 *exit-code*) 0)
    ;; Part 1: Info SVCs (#x28-#x2C)
    (b82-check 10 tick-adv 1)
    (b82-check 11 (b82-res 4) +ok+)
    (b82-check 12 (b82-res 5) 5)
    (b82-check 13 (b82-res 6) 0)
    (b82-check 14 (b82-res 7) +ok+)
    (b82-check 15 (b82-res 8) *app-size*)
    (b82-check 16 (b82-res 9) +ok+)
    (b82-check 17 (if (>= (b82-res 10) #x3000) 1 0) 1)
    (b82-check 18 (b82-res 11) +ok+)
    (b82-check 19 (b82-res 12) (b82-res 10))
    (b82-check 20 (b82-res 13) +ok+)
    (b82-check 21 (b82-res 14) exp-lin-off)
    (b82-check 22 (b82-res 15) +ok+)
    (b82-check 23 (b82-res 16) (b82-res 17))
    (b82-check 24 (b82-res 16) +tls-base+)
    (b82-check 25 (b82-res 18) +ok+)
    (b82-check 26 (b82-res 19) 0)
    (b82-check 27 (b82-res 20) 0)
    (b82-check 28 (b82-res 21) +ok+)
    (b82-check 29 (b82-res 22) 0)
    ;; Part 2: srv: + 10 services
    (b82-check 30 (b82-res 23) +ok+)
    (b82-check-nz 31 (b82-res 24))
    (b82-check 32 (b82-res 25) +ok+)
    (b82-check 33 (b82-res 26) +ok+)
    (b82-check 34 (b82-res 27) +ok+)
    (b82-check-nz 35 (b82-res 28))
    (b82-check 36 (b82-res 29) +ok+)
    (b82-check-nz 37 (b82-res 30))
    (b82-check 38 (b82-res 31) +ok+)
    (b82-check-nz 39 (b82-res 32))
    (b82-check 40 (b82-res 33) +ok+)
    (b82-check-nz 41 (b82-res 34))
    (b82-check 42 (b82-res 35) +ok+)
    (b82-check-nz 43 (b82-res 36))
    (b82-check 44 (b82-res 37) +ok+)
    (b82-check-nz 45 (b82-res 38))
    (b82-check 46 (b82-res 39) +ok+)
    (b82-check-nz 47 (b82-res 40))
    (b82-check 48 (b82-res 41) +ok+)
    (b82-check-nz 49 (b82-res 42))
    (b82-check 50 (b82-res 43) +ok+)
    (b82-check-nz 51 (b82-res 44))
    (b82-check 52 (b82-res 45) +ok+)
    (b82-check-nz 53 (b82-res 46))
    ;; Part 3: boss:U
    (b82-check 60 (b82-res 47) +ok+)
    (b82-check 61 (b82-res 48) +ok+)
    (b82-check 62 (b82-res 49) +ok+)
    (b82-check 63 (b82-res 50) 1)
    (b82-check 64 (b82-res 51) #x54323842)
    (b82-check 65 (b82-res 52) #x314B5341)
    (b82-check 66 (b82-res 53) +ok+)
    (b82-check 67 (b82-res 54) +ok+)
    (b82-check 68 (b82-res 55) 0)
    ;; Part 4: cecd:u
    (b82-check 70 (b82-res 56) +ok+)
    (b82-check 71 (b82-res 57) 1)
    (b82-check 72 (b82-res 58) +ok+)
    (b82-check-nz 73 (b82-res 59))
    ;; Part 5: nfc:u
    (b82-check 75 (b82-res 60) +ok+)
    (b82-check 76 (b82-res 61) +ok+)
    (b82-check 77 (b82-res 62) 1)
    (b82-check 78 (b82-res 63) +ok+)
    (b82-check 79 (b82-res 64) +ok+)
    (b82-check 80 (b82-res 65) 0)
    ;; Part 6: ir:USER
    (b82-check 85 (b82-res 66) +ok+)
    (b82-check-nz 86 (b82-res 67))
    (b82-check 87 (b82-res 68) +ok+)
    (b82-check 88 (b82-res 69) +ok+)
    (b82-check 89 (b82-res 70) +ok+)
    (b82-check 90 (b82-res 71) #x00010000)
    (b82-check 91 (b82-res 72) +ok+)
    (b82-check-nz 92 (b82-res 73))
    (b82-check 93 (b82-res 74) +ok+)
    ;; Part 7: cam:u
    (b82-check 95 (b82-res 75) +ok+)
    (b82-check 96 (b82-res 76) 0)
    (b82-check 97 (b82-res 77) +ok+)
    (b82-check 98 (b82-res 78) 2560)
    (b82-check 99 (b82-res 79) +ok+)
    ;; Part 8: soc:U
    (b82-check 100 (b82-res 80) +ok+)
    (b82-check 101 (b82-res 81) +ok+)
    (b82-check 102 (b82-res 82) 0)
    (b82-check 103 (b82-res 83) +ok+)
    ;; Part 9: http:C
    (b82-check 105 (b82-res 84) +ok+)
    (b82-check 106 (b82-res 85) +ok+)
    (b82-check 107 (b82-res 86) 1)
    (b82-check 108 (b82-res 87) +ok+)
    (b82-check 109 (b82-res 88) +ok+)
    ;; Part 10: ssl:C
    (b82-check 110 (b82-res 89) +ok+)
    (b82-check 111 (b82-res 90) +ok+)
    (b82-check 112 (b82-res 91) 1)
    (b82-check 113 (b82-res 92) +ok+)
    ;; Part 11: nwm::UDS
    (b82-check 115 (b82-res 93) +ok+)
    (b82-check-nz 116 (b82-res 94))
    (b82-check 117 (b82-res 95) +ok+)
    (b82-check-nz 118 (b82-res 96))
    (b82-check 119 (b82-res 97) +ok+)
    (b82-check 120 (b82-res 98) 3)
    (b82-check 121 (b82-res 99) 0)
    (b82-check 122 (b82-res 100) +ok+)
    ;; Part 12: mvd:STD
    (b82-check 125 (b82-res 101) +ok+)
    (b82-check 126 (b82-res 102) +ok+)
    (b82-check 127 (b82-res 103) 1)
    (b82-check 128 (b82-res 104) +ok+)
    (b82-check 129 (b82-res 105) +ok+)
    (b82-check 130 (b82-res 106) 0)
    ;; Zero-Unknown Health
    (b82-check 140 *srv-standins* 0)
    (b82-check 141 *svc-unknown* 0)
    (b82-check 142 *ipc-unknown-count* 0)
    (b82-check 143 *ipc-todo-count* 0))
  (say 0 "ctr_hle_live_arm11_net_media_ext_services_batch82: " (udec *b82-fail*) " failures")
  (if (= *b82-fail* 0) 0 1))

(unless (= (run-hle-live-arm11-net-media-ext-services-batch82) 0)
  (error "ctr_hle_live_arm11_net_media_ext_services_batch82 failed"))
