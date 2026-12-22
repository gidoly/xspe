;;;; hle_live_arm11_mem_sys_services_batch81.lisp - Live ARM11 Guest Machine Code Driving
;;;; ControlMemory (COMMIT/MAP/UNMAP/PROTECT/FREE/LINEAR) + QueryMemory + Commercial-Game
;;;; System Services (cfg:u, ptm:u, ac:u, ndm:u, frd:u, am:u, mic:u) (Batch 81).
;;;;
;;;; Exercises live ARM11 machine code via (ctr-start) + (cpu-run) using real ARMv6 SVC
;;;; instructions (#x01 ControlMemory, #x02 QueryMemory, #x1E CreateMemoryBlock,
;;;; #x1F MapMemoryBlock, #x20 UnmapMemoryBlock, #x23 CloseHandle, #x2D ConnectToPort,
;;;; #x32 SendSyncRequest, #x03 ExitProcess) and TLS IPC command buffers (MRC p15, c13, c0, 3):
;;;;   1. ControlMemory + QueryMemory:
;;;;      - Heap COMMIT (#x2000, RW), write/read #xB810A11C, QueryMemory (base, size, RW, PRIVATE).
;;;;      - Heap MAP alias + cross-view read/write + QueryMemory (ALIAS, ALIASED) + UNMAP.
;;;;      - Heap PROTECT (RO) + QueryMemory (R, PRIVATE), then FREE + QueryMemory (FREE).
;;;;      - LINEAR COMMIT (#x10003) >= *linear-base*, write/read, QueryMemory (CONTINUOUS), FREE.
;;;;   2. srv: ConnectToPort -> RegisterClient -> GetServiceHandle for 7 system services.
;;;;   3. cfg:u (GetConfigInfoBlk2 lang/username/birthday, SecureInfoGetRegion, GenHashConsoleUnique).
;;;;   4. ptm:u (GetAdapterState, GetBatteryLevel, GetBatteryChargeState, GetPedometerState,
;;;;      GetTotalStepCount).
;;;;   5. ac:u (CreateDefaultConfig, GetWifiStatus, GetStatus).
;;;;   6. ndm:u (EnterExclusiveState, QueryExclusiveMode, LeaveExclusiveState, SuspendDaemons,
;;;;      QueryStatus, ResumeDaemons).
;;;;   7. frd:u (GetMyFriendKey, GetMyScreenName, GetFriendKeyList, IsOnline).
;;;;   8. am:u (GetTitleCount, GetTitleList).
;;;;   9. mic:u (CreateMemoryBlock over fc-alloc backing, MapMemoryBlock/UnmapMemoryBlock,
;;;;      MapSharedMem, SetGain, GetGain, StartSampling, IsSampling, StopSampling, UnmapSharedMem).
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b81-pc* *b81-fail*))
(defparameter *b81-pc* 0)
(defparameter *b81-fail* 0)

(defconstant +b81-code-base+    #x00100000)
(defconstant +b81-state+        #x08000000)
(defconstant +b81-res-base+     #x08000100)
(defconstant +b81-str-srv+      #x08000400)
(defconstant +b81-cfg-buf+      #x08000500)
(defconstant +b81-ac-buf+       #x08000600)
(defconstant +b81-frd-buf+      #x08000900)
(defconstant +b81-am-buf+       #x08000A00)
(defconstant +b81-stacks-base+  #x0801C000)

(defconstant +b81-heap-alloc+   #x08100000)
(defconstant +b81-heap-alias+   #x08200000)
(defconstant +b81-mic-buf+      #x08300000)
(defconstant +b81-mic-alias+    #x08400000)

;;; ---- State Offsets (relative to R10 = +b81-state+) ---------------------------------------------
;;   +0x04: hSrv        +0x08: hCfg        +0x0C: hPtm        +0x10: hAc
;;   +0x14: hNdm        +0x18: hFrd        +0x1C: hAm         +0x20: hMic
;;   +0x24: hMicBlk     +0x28: linearAddr

;;; ---- ARM11 (ARMv6) Machine-Code Emitter Helpers ------------------------------------------------

(defun b81-org (addr)
  (declare (type u32 addr))
  (setq *b81-pc* addr)
  nil)

(defun b81-emit (w)
  (declare (type u32 w))
  (wr32 *b81-pc* w)
  (setq *b81-pc* (+ *b81-pc* 4))
  nil)

(defun b81-mov-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b81-emit (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF))))

(defun b81-orr-imm (rd rn imm8 rot4)
  (declare (type u32 rd rn imm8 rot4))
  (b81-emit (logior #xE3800000 (ash rn 16) (ash rd 12) (ash (logand rot4 #xF) 8) (logand imm8 #xFF))))

(defun b81-mov32 (rd val)
  (declare (type u32 rd val))
  (b81-mov-imm rd (logand val #xFF))
  (let ((b1 (logand (ash val -8) #xFF))
        (b2 (logand (ash val -16) #xFF))
        (b3 (logand (ash val -24) #xFF)))
    (declare (type u32 b1 b2 b3))
    (unless (= b1 0) (b81-orr-imm rd rd b1 12))
    (unless (= b2 0) (b81-orr-imm rd rd b2 8))
    (unless (= b3 0) (b81-orr-imm rd rd b3 4)))
  nil)

(defun b81-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (b81-emit (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b81-str (rd rn off)
  (declare (type u32 rd rn off))
  (b81-emit (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b81-mrc-tls (rd)
  "MRC p15, 0, Rd, c13, c0, 3 (read TPIDRURO = TLS base)"
  (declare (type u32 rd))
  (b81-emit (logior #xEE1D0F70 (ash rd 12))))

(defun b81-svc (n)
  (declare (type u32 n))
  (b81-emit (logior #xEF000000 (logand n #xFF))))

(defun b81-save-res (slot reg)
  "Store REG into results[SLOT] at +b81-res-base+ + SLOT*4."
  (declare (type u32 slot reg))
  (b81-str reg 10 (+ #x100 (* slot 4)))
  nil)

(defun b81-cb-wr (word val)
  "Write immediate VAL into TLS command buffer word WORD (R12 = TLS base); clobbers R0."
  (declare (type u32 word val))
  (b81-mov32 0 val)
  (b81-str 0 12 (+ #x80 (* word 4)))
  nil)

(defun b81-send-sync (state-off)
  "SendSyncRequest on handle at [R10 + state-off]."
  (declare (type u32 state-off))
  (b81-ldr 0 10 state-off)
  (b81-svc #x32)
  nil)

(defun b81-get-service (w0 w1 len dst-off res-rc-slot res-h-slot)
  "Call srv:GetServiceHandle(w0, w1, len, 0), save reply rc & moved session handle."
  (declare (type u32 w0 w1 len dst-off res-rc-slot res-h-slot))
  (b81-cb-wr 0 #x00050100)
  (b81-cb-wr 1 w0)
  (b81-cb-wr 2 w1)
  (b81-cb-wr 3 len)
  (b81-cb-wr 4 0)
  (b81-send-sync #x04)
  (b81-ldr 1 12 #x84)
  (b81-save-res res-rc-slot 1)
  (b81-ldr 1 12 #x8C)
  (b81-str 1 10 dst-off)
  (b81-save-res res-h-slot 1)
  nil)

(defun b81-close-state-handle (state-off)
  "CloseHandle([R10 + state-off])."
  (declare (type u32 state-off))
  (b81-ldr 0 10 state-off)
  (b81-svc #x23)
  nil)

;;; ---- Main ARM11 Guest Program ------------------------------------------------------------------

(defun b81-build-main ()
  (b81-org +b81-code-base+)
  ;; R10 = +b81-state+, R12 = TLS base (via CP15 TPIDRURO)
  (b81-mov32 10 +b81-state+)
  (b81-mrc-tls 12)

  ;; === Part 1: ControlMemory (SVC #x01) + QueryMemory (SVC #x02) ===
  ;; 1a. COMMIT 2 pages (#x2000) in heap at +b81-heap-alloc+ with RW (perm=3)
  (b81-mov-imm 0 +mem-commit+)
  (b81-mov32 1 +b81-heap-alloc+)
  (b81-mov-imm 2 0)
  (b81-mov32 3 #x2000)
  (b81-mov-imm 4 3)
  (b81-svc #x01)
  (b81-save-res 0 0)                    ; +ok+
  (b81-save-res 1 1)                    ; +b81-heap-alloc+
  ;; Write & read back pattern #xB810A11C
  (b81-mov32 6 +b81-heap-alloc+)
  (b81-mov32 7 #xB810A11C)
  (b81-str 7 6 0)
  (b81-ldr 0 6 0)
  (b81-save-res 2 0)                    ; #xB810A11C
  ;; QueryMemory(+b81-heap-alloc+) -> base, size, perm=RW, state=PRIVATE
  (b81-mov32 2 +b81-heap-alloc+)
  (b81-svc #x02)
  (b81-save-res 3 0)                    ; +ok+
  (b81-save-res 4 1)                    ; base = +b81-heap-alloc+
  (b81-save-res 5 2)                    ; size = #x2000
  (b81-save-res 6 3)                    ; perm = 3 (RW)
  (b81-save-res 7 4)                    ; state = 5 (+ms-private+)

  ;; 1b. MAP alias: target=+b81-heap-alias+, source=+b81-heap-alloc+, size=#x2000, perm=RW
  (b81-mov-imm 0 +mem-map+)
  (b81-mov32 1 +b81-heap-alias+)
  (b81-mov32 2 +b81-heap-alloc+)
  (b81-mov32 3 #x2000)
  (b81-mov-imm 4 3)
  (b81-svc #x01)
  (b81-save-res 8 0)                    ; +ok+
  ;; Read #xB810A11C via alias, write #xCAFE8101 via alias+4, read back via source+4
  (b81-mov32 6 +b81-heap-alias+)
  (b81-ldr 0 6 0)
  (b81-save-res 9 0)                    ; #xB810A11C
  (b81-mov32 7 #xCAFE8101)
  (b81-str 7 6 4)
  (b81-mov32 6 +b81-heap-alloc+)
  (b81-ldr 0 6 4)
  (b81-save-res 10 0)                   ; #xCAFE8101
  ;; QueryMemory on alias (+ms-alias+=9) and source (+ms-aliased+=8)
  (b81-mov32 2 +b81-heap-alias+)
  (b81-svc #x02)
  (b81-save-res 11 4)                   ; +ms-alias+ (9)
  (b81-mov32 2 +b81-heap-alloc+)
  (b81-svc #x02)
  (b81-save-res 12 4)                   ; +ms-aliased+ (8)
  ;; UNMAP alias: target=+b81-heap-alias+, source=+b81-heap-alloc+, size=#x2000, perm=RW
  (b81-mov-imm 0 +mem-unmap+)
  (b81-mov32 1 +b81-heap-alias+)
  (b81-mov32 2 +b81-heap-alloc+)
  (b81-mov32 3 #x2000)
  (b81-mov-imm 4 3)
  (b81-svc #x01)
  (b81-save-res 13 0)                   ; +ok+
  (b81-mov32 2 +b81-heap-alias+)
  (b81-svc #x02)
  (b81-save-res 14 4)                   ; +ms-free+ (0)
  (b81-mov32 2 +b81-heap-alloc+)
  (b81-svc #x02)
  (b81-save-res 15 4)                   ; +ms-private+ (5)

  ;; 1c. PROTECT (+b81-heap-alloc+, #x2000) to RO (perm=1) + QueryMemory
  (b81-mov-imm 0 +mem-protect+)
  (b81-mov32 1 +b81-heap-alloc+)
  (b81-mov-imm 2 0)
  (b81-mov32 3 #x2000)
  (b81-mov-imm 4 1)
  (b81-svc #x01)
  (b81-save-res 16 0)                   ; +ok+
  (b81-mov32 2 +b81-heap-alloc+)
  (b81-svc #x02)
  (b81-save-res 17 0)                   ; +ok+
  (b81-save-res 18 3)                   ; perm = 1 (RO)
  (b81-save-res 19 4)                   ; state = 5 (+ms-private+)

  ;; 1d. FREE (+b81-heap-alloc+, #x2000) + QueryMemory -> state=FREE
  (b81-mov-imm 0 +mem-free+)
  (b81-mov32 1 +b81-heap-alloc+)
  (b81-mov-imm 2 0)
  (b81-mov32 3 #x2000)
  (b81-mov-imm 4 0)
  (b81-svc #x01)
  (b81-save-res 20 0)                   ; +ok+
  (b81-mov32 2 +b81-heap-alloc+)
  (b81-svc #x02)
  (b81-save-res 21 0)                   ; +ok+
  (b81-save-res 22 3)                   ; perm = 0
  (b81-save-res 23 4)                   ; state = 0 (+ms-free+)

  ;; 1e. LINEAR COMMIT (#x10003, addr=0 auto, size=#x2000, perm=RW) -> >= *linear-base*, write/read, FREE
  (b81-mov32 0 #x00010003)
  (b81-mov-imm 1 0)
  (b81-mov-imm 2 0)
  (b81-mov32 3 #x2000)
  (b81-mov-imm 4 3)
  (b81-svc #x01)
  (b81-save-res 24 0)                   ; +ok+
  (b81-str 1 10 #x28)                   ; save linearAddr
  (b81-save-res 25 1)                   ; linearAddr >= *linear-base*
  ;; Write/read #x11EA8181 in linear heap
  (b81-mov32 7 #x11EA8181)
  (b81-str 7 1 0)
  (b81-ldr 0 1 0)
  (b81-save-res 26 0)                   ; #x11EA8181
  ;; QueryMemory(linearAddr) -> state=CONTINUOUS (7), perm=RW (3)
  (b81-ldr 2 10 #x28)
  (b81-svc #x02)
  (b81-save-res 27 4)                   ; +ms-continuous+ (7)
  (b81-save-res 28 3)                   ; perm = 3 (RW)
  ;; FREE linear heap block + QueryMemory -> state=FREE (0)
  (b81-mov-imm 0 +mem-free+)
  (b81-ldr 1 10 #x28)
  (b81-mov-imm 2 0)
  (b81-mov32 3 #x2000)
  (b81-mov-imm 4 0)
  (b81-svc #x01)
  (b81-save-res 29 0)                   ; +ok+
  (b81-ldr 2 10 #x28)
  (b81-svc #x02)
  (b81-save-res 30 4)                   ; +ms-free+ (0)

  ;; === Part 2: srv: ConnectToPort -> RegisterClient -> GetServiceHandle (7 services) ===
  (b81-mov32 1 +b81-str-srv+)
  (b81-svc #x2D)                        ; ConnectToPort("srv:")
  (b81-save-res 31 0)                   ; +ok+
  (b81-str 1 10 #x04)                   ; hSrv
  (b81-save-res 32 1)
  ;; RegisterClient (#x00010002, PID desc #x20, 0)
  (b81-cb-wr 0 #x00010002)
  (b81-cb-wr 1 #x20)
  (b81-cb-wr 2 0)
  (b81-send-sync #x04)
  (b81-save-res 33 0)                   ; SVC rc = +ok+
  (b81-ldr 1 12 #x84)
  (b81-save-res 34 1)                   ; IPC rc = +ok+
  ;; Open cfg:u, ptm:u, ac:u, ndm:u, frd:u, am:u, mic:u
  (b81-get-service #x3A676663 #x00000075 5 #x08 35 36) ; "cfg:u"
  (b81-get-service #x3A6D7470 #x00000075 5 #x0C 37 38) ; "ptm:u"
  (b81-get-service #x753A6361 #x00000000 4 #x10 39 40) ; "ac:u"
  (b81-get-service #x3A6D646E #x00000075 5 #x14 41 42) ; "ndm:u"
  (b81-get-service #x3A647266 #x00000075 5 #x18 43 44) ; "frd:u"
  (b81-get-service #x753A6D61 #x00000000 4 #x1C 45 46) ; "am:u"
  (b81-get-service #x3A63696D #x00000075 5 #x20 47 48) ; "mic:u"

  ;; === Part 3: cfg:u ===
  ;; GetConfigInfoBlk2 (#x00010082): language (#x000A0002, size=4) -> +b81-cfg-buf+
  (b81-cb-wr 0 #x00010082)
  (b81-cb-wr 1 4)
  (b81-cb-wr 2 #x000A0002)
  (b81-cb-wr 3 #x0000004C)              ; mapped buf write desc (4<<4)|#xC
  (b81-cb-wr 4 +b81-cfg-buf+)
  (b81-send-sync #x08)
  (b81-ldr 1 12 #x84)
  (b81-save-res 49 1)                   ; +ok+
  (b81-mov32 6 +b81-cfg-buf+)
  (b81-ldr 0 6 0)
  (b81-save-res 50 0)                   ; 1 (English)
  ;; GetConfigInfoBlk2: username (#x000A0000, size=#x1C) -> +b81-cfg-buf+ + #x10
  (b81-cb-wr 0 #x00010082)
  (b81-cb-wr 1 #x1C)
  (b81-cb-wr 2 #x000A0000)
  (b81-cb-wr 3 #x000001CC)
  (b81-cb-wr 4 (+ +b81-cfg-buf+ #x10))
  (b81-send-sync #x08)
  (b81-ldr 1 12 #x84)
  (b81-save-res 51 1)                   ; +ok+
  (b81-ldr 0 6 #x10)
  (b81-save-res 52 0)                   ; #x00730078 ("xs" UTF-16)
  (b81-ldr 0 6 #x14)
  (b81-save-res 53 0)                   ; #x00650070 ("pe" UTF-16)
  ;; GetConfigInfoBlk2: birthday (#x000A0001, size=4) -> +b81-cfg-buf+ + #x30
  (b81-cb-wr 0 #x00010082)
  (b81-cb-wr 1 4)
  (b81-cb-wr 2 #x000A0001)
  (b81-cb-wr 3 #x0000004C)
  (b81-cb-wr 4 (+ +b81-cfg-buf+ #x30))
  (b81-send-sync #x08)
  (b81-ldr 1 12 #x84)
  (b81-save-res 54 1)                   ; +ok+
  (b81-ldr 0 6 #x30)
  (b81-save-res 55 0)                   ; #x0000070B (Nov 7)
  ;; SecureInfoGetRegion (#x04060000) -> 1 (Americas)
  (b81-cb-wr 0 #x04060000)
  (b81-send-sync #x08)
  (b81-ldr 1 12 #x84)
  (b81-save-res 56 1)                   ; +ok+
  (b81-ldr 1 12 #x88)
  (b81-save-res 57 1)                   ; 1
  ;; GenHashConsoleUnique (#x04070040, salt=#x1234) -> hash lo, hi
  (b81-cb-wr 0 #x04070040)
  (b81-cb-wr 1 #x00001234)
  (b81-send-sync #x08)
  (b81-ldr 1 12 #x84)
  (b81-save-res 58 1)                   ; +ok+
  (b81-ldr 1 12 #x88)
  (b81-save-res 59 1)                   ; hash lo
  (b81-ldr 1 12 #x8C)
  (b81-save-res 60 1)                   ; hash hi

  ;; === Part 4: ptm:u ===
  ;; GetAdapterState (#x00050000) -> 1
  (b81-cb-wr 0 #x00050000)
  (b81-send-sync #x0C)
  (b81-ldr 1 12 #x84)
  (b81-save-res 61 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 62 1)                   ; 1
  ;; GetBatteryLevel (#x00070000) -> 5
  (b81-cb-wr 0 #x00070000)
  (b81-send-sync #x0C)
  (b81-ldr 1 12 #x84)
  (b81-save-res 63 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 64 1)                   ; 5
  ;; GetBatteryChargeState (#x00080000) -> 0
  (b81-cb-wr 0 #x00080000)
  (b81-send-sync #x0C)
  (b81-ldr 1 12 #x84)
  (b81-save-res 65 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 66 1)                   ; 0
  ;; GetPedometerState (#x00090000) -> 0
  (b81-cb-wr 0 #x00090000)
  (b81-send-sync #x0C)
  (b81-ldr 1 12 #x84)
  (b81-save-res 67 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 68 1)                   ; 0
  ;; GetTotalStepCount (#x000C0000) -> 0
  (b81-cb-wr 0 #x000C0000)
  (b81-send-sync #x0C)
  (b81-ldr 1 12 #x84)
  (b81-save-res 69 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 70 1)                   ; 0

  ;; === Part 5: ac:u ===
  ;; Configure TLS static receive buffer 0 for CreateDefaultConfig (#x200 bytes): (#x200<<14)|2 = #x00800002
  (b81-mov32 0 #x00800002)
  (b81-str 0 12 #x180)
  (b81-mov32 0 +b81-ac-buf+)
  (b81-str 0 12 #x184)
  ;; CreateDefaultConfig (#x00010000) -> zeros +b81-ac-buf+
  (b81-cb-wr 0 #x00010000)
  (b81-send-sync #x10)
  (b81-ldr 1 12 #x84)
  (b81-save-res 71 1)                   ; +ok+
  (b81-mov32 6 +b81-ac-buf+)
  (b81-ldr 0 6 0)
  (b81-save-res 72 0)                   ; 0 (zeroed from #xDEADBEEF)
  ;; GetWifiStatus (#x000D0000) -> 0
  (b81-cb-wr 0 #x000D0000)
  (b81-send-sync #x10)
  (b81-ldr 1 12 #x84)
  (b81-save-res 73 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 74 1)                   ; 0
  ;; GetStatus (#x000C0000) -> 0
  (b81-cb-wr 0 #x000C0000)
  (b81-send-sync #x10)
  (b81-ldr 1 12 #x84)
  (b81-save-res 75 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 76 1)                   ; 0

  ;; === Part 6: ndm:u ===
  ;; EnterExclusiveState (#x00010042, state=2, PID desc #x20, 0)
  (b81-cb-wr 0 #x00010042)
  (b81-cb-wr 1 2)
  (b81-cb-wr 2 #x20)
  (b81-cb-wr 3 0)
  (b81-send-sync #x14)
  (b81-ldr 1 12 #x84)
  (b81-save-res 77 1)                   ; +ok+
  ;; QueryExclusiveMode (#x00030000) -> 2
  (b81-cb-wr 0 #x00030000)
  (b81-send-sync #x14)
  (b81-ldr 1 12 #x84)
  (b81-save-res 78 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 79 1)                   ; 2
  ;; LeaveExclusiveState (#x00020002, PID desc #x20, 0)
  (b81-cb-wr 0 #x00020002)
  (b81-cb-wr 1 #x20)
  (b81-cb-wr 2 0)
  (b81-send-sync #x14)
  (b81-ldr 1 12 #x84)
  (b81-save-res 80 1)                   ; +ok+
  ;; QueryExclusiveMode (#x00030000) -> 0
  (b81-cb-wr 0 #x00030000)
  (b81-send-sync #x14)
  (b81-ldr 1 12 #x84)
  (b81-save-res 81 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 82 1)                   ; 0
  ;; SuspendDaemons (#x00060040, mask=5) + QueryStatus(0) -> 3 (suspended)
  (b81-cb-wr 0 #x00060040)
  (b81-cb-wr 1 5)
  (b81-send-sync #x14)
  (b81-ldr 1 12 #x84)
  (b81-save-res 83 1)                   ; +ok+
  (b81-cb-wr 0 #x000D0040)
  (b81-cb-wr 1 0)
  (b81-send-sync #x14)
  (b81-ldr 1 12 #x84)
  (b81-save-res 84 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 85 1)                   ; 3 (suspended)
  ;; ResumeDaemons (#x00070040, mask=5) + QueryStatus(0) -> 1 (running)
  (b81-cb-wr 0 #x00070040)
  (b81-cb-wr 1 5)
  (b81-send-sync #x14)
  (b81-ldr 1 12 #x84)
  (b81-save-res 86 1)                   ; +ok+
  (b81-cb-wr 0 #x000D0040)
  (b81-cb-wr 1 0)
  (b81-send-sync #x14)
  (b81-ldr 1 12 #x84)
  (b81-save-res 87 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 88 1)                   ; 1 (running)

  ;; === Part 7: frd:u ===
  ;; GetMyFriendKey (#x00050000) -> all zeros
  (b81-cb-wr 0 #x00050000)
  (b81-send-sync #x18)
  (b81-ldr 1 12 #x84)
  (b81-save-res 89 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 90 1)                   ; 0
  ;; GetMyScreenName (#x00090000) -> "xspe" UTF-16
  (b81-cb-wr 0 #x00090000)
  (b81-send-sync #x18)
  (b81-ldr 1 12 #x84)
  (b81-save-res 91 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 92 1)                   ; #x00730078 ("xs")
  (b81-ldr 1 12 #x8C)
  (b81-save-res 93 1)                   ; #x00650070 ("pe")
  ;; GetFriendKeyList (#x00110080, offset=0, count=4) -> 0 friends
  (b81-mov32 0 #x00100002)              ; static recv buf 0: size #x40 -> (#x40<<14)|2
  (b81-str 0 12 #x180)
  (b81-mov32 0 +b81-frd-buf+)
  (b81-str 0 12 #x184)
  (b81-cb-wr 0 #x00110080)
  (b81-cb-wr 1 0)
  (b81-cb-wr 2 4)
  (b81-send-sync #x18)
  (b81-ldr 1 12 #x84)
  (b81-save-res 94 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 95 1)                   ; 0
  ;; IsOnline (#x00020000) -> 0 (offline)
  (b81-cb-wr 0 #x00020000)
  (b81-send-sync #x18)
  (b81-ldr 1 12 #x84)
  (b81-save-res 96 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 97 1)                   ; 0

  ;; === Part 8: am:u ===
  ;; GetTitleCount (#x00010040, media=1 SD) -> 1
  (b81-cb-wr 0 #x00010040)
  (b81-cb-wr 1 1)
  (b81-send-sync #x1C)
  (b81-ldr 1 12 #x84)
  (b81-save-res 98 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 99 1)                   ; 1
  ;; GetTitleList (#x00020082, max=4, media=1, desc=(32<<4)|#xC, out=+b81-am-buf+) -> 1
  (b81-cb-wr 0 #x00020082)
  (b81-cb-wr 1 4)
  (b81-cb-wr 2 1)
  (b81-cb-wr 3 #x0000020C)
  (b81-cb-wr 4 +b81-am-buf+)
  (b81-send-sync #x1C)
  (b81-ldr 1 12 #x84)
  (b81-save-res 100 1)
  (b81-ldr 1 12 #x88)
  (b81-save-res 101 1)                  ; 1
  (b81-mov32 6 +b81-am-buf+)
  (b81-ldr 0 6 0)
  (b81-save-res 102 0)                  ; #x00030800
  (b81-ldr 0 6 4)
  (b81-save-res 103 0)                  ; #x00040000

  ;; === Part 9: mic:u ===
  ;; CreateMemoryBlock (SVC #x1E: R0 other=3 RW, R1 addr=+b81-mic-buf+, R2 size=#x2000, R3 my=3 RW)
  (b81-mov-imm 0 3)
  (b81-mov32 1 +b81-mic-buf+)
  (b81-mov32 2 #x2000)
  (b81-mov-imm 3 3)
  (b81-svc #x1E)
  (b81-save-res 104 0)                  ; +ok+
  (b81-str 1 10 #x24)                   ; hMicBlk
  (b81-save-res 105 1)                  ; non-zero
  ;; Exercise MapMemoryBlock (SVC #x1F) + UnmapMemoryBlock (SVC #x20) on hMicBlk
  (b81-ldr 0 10 #x24)
  (b81-mov32 1 +b81-mic-alias+)
  (b81-mov-imm 2 3)
  (b81-mov-imm 3 3)
  (b81-svc #x1F)
  (b81-save-res 106 0)                  ; +ok+
  (b81-ldr 0 10 #x24)
  (b81-mov32 1 +b81-mic-alias+)
  (b81-svc #x20)
  (b81-save-res 107 0)                  ; +ok+
  ;; MapSharedMem (#x00010042, size=#x2000, CopyHandle desc 0, hMicBlk)
  (b81-cb-wr 0 #x00010042)
  (b81-cb-wr 1 #x2000)
  (b81-cb-wr 2 0)
  (b81-ldr 0 10 #x24)
  (b81-str 0 12 #x8C)
  (b81-send-sync #x20)
  (b81-ldr 1 12 #x84)
  (b81-save-res 108 1)                  ; +ok+
  ;; SetGain (#x00080040, gain=#x5A)
  (b81-cb-wr 0 #x00080040)
  (b81-cb-wr 1 #x5A)
  (b81-send-sync #x20)
  (b81-ldr 1 12 #x84)
  (b81-save-res 109 1)                  ; +ok+
  ;; GetGain (#x00090000) -> #x5A
  (b81-cb-wr 0 #x00090000)
  (b81-send-sync #x20)
  (b81-ldr 1 12 #x84)
  (b81-save-res 110 1)                  ; +ok+
  (b81-ldr 1 12 #x88)
  (b81-save-res 111 1)                  ; #x5A
  ;; StartSampling (#x00030140, enc=0, rate=0, offset=0, size=#x1000, loop=1)
  (b81-cb-wr 0 #x00030140)
  (b81-cb-wr 1 0)
  (b81-cb-wr 2 0)
  (b81-cb-wr 3 0)
  (b81-cb-wr 4 #x1000)
  (b81-cb-wr 5 1)
  (b81-send-sync #x20)
  (b81-ldr 1 12 #x84)
  (b81-save-res 112 1)                  ; +ok+
  ;; IsSampling (#x00060000) -> 1
  (b81-cb-wr 0 #x00060000)
  (b81-send-sync #x20)
  (b81-ldr 1 12 #x84)
  (b81-save-res 113 1)                  ; +ok+
  (b81-ldr 1 12 #x88)
  (b81-save-res 114 1)                  ; 1
  ;; StopSampling (#x00050000)
  (b81-cb-wr 0 #x00050000)
  (b81-send-sync #x20)
  (b81-ldr 1 12 #x84)
  (b81-save-res 115 1)                  ; +ok+
  ;; IsSampling (#x00060000) -> 0
  (b81-cb-wr 0 #x00060000)
  (b81-send-sync #x20)
  (b81-ldr 1 12 #x84)
  (b81-save-res 116 1)                  ; +ok+
  (b81-ldr 1 12 #x88)
  (b81-save-res 117 1)                  ; 0
  ;; UnmapSharedMem (#x00020000)
  (b81-cb-wr 0 #x00020000)
  (b81-send-sync #x20)
  (b81-ldr 1 12 #x84)
  (b81-save-res 118 1)                  ; +ok+

  ;; === Part 10: Clean Handle Close & ExitProcess ===
  (b81-close-state-handle #x24)
  (b81-close-state-handle #x20)
  (b81-close-state-handle #x1C)
  (b81-close-state-handle #x18)
  (b81-close-state-handle #x14)
  (b81-close-state-handle #x10)
  (b81-close-state-handle #x0C)
  (b81-close-state-handle #x08)
  (b81-close-state-handle #x04)

  (b81-svc #x03)                        ; ExitProcess
  nil)

;;; ---- Verification & Entry Point ----------------------------------------------------------------

(defun b81-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b81-fail* (+ *b81-fail* 1)))
  nil)

(defun b81-check-nz (code got)
  (declare (type u32 code got))
  (when (= got 0)
    (say 0 "FAIL #" (udec code) ": expected non-zero, got 0")
    (setq *b81-fail* (+ *b81-fail* 1)))
  nil)

(defun b81-res (slot)
  (declare (type u32 slot))
  (rd32 (+ +b81-res-base+ (* slot 4))))

(defun run-hle-live-arm11-mem-sys-services-batch81 ()
  (setq *b81-fail* 0 *fmt-verbose* 0 *main-prio* #x30)
  (stage-reset)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  ;; Map code, state, stacks, TLS, shared page, and fc-alloc-backed mic shared buffer
  (ctr-map +b81-code-base+ #x10000 +ms-static+ (logior +perm-r+ +perm-x+))
  (ctr-map +b81-state+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +b81-stacks-base+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +shared-page+ #x1000 +ms-static+ +perm-r+)
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (fc-alloc +b81-mic-buf+ #x2000 0)
  (ctr-map +b81-mic-buf+ #x2000 +ms-private+ (logior +perm-r+ +perm-w+))
  (host-mem-zero +b81-state+ #x4000)
  (host-mem-zero +b81-mic-buf+ #x2000)
  ;; Populate "srv:\0" and sentinel in +b81-ac-buf+
  (wr32 +b81-str-srv+ #x3A767273)
  (wr8 (+ +b81-str-srv+ 4) 0)
  (wr32 +b81-ac-buf+ #xDEADBEEF)
  ;; Emit live ARM11 program & run to ExitProcess
  (b81-build-main)
  (ctr-start +b81-code-base+ #x0801F000)
  (let ((rc (cpu-run *next-vblank*))
        (exp-hash-lo (wrap 32 (logxor #xE1234567 (wrap 32 (* #x1234 #x7F4A7C15)))))
        (exp-hash-hi (wrap 32 (logxor #x3D5C0FFE (wrap 32 (* #x1234 #x9E3779B9))))))
    (declare (type u32 rc exp-hash-lo exp-hash-hi))
    ;; Execution health
    (b81-check 1 rc +cpu-stop+)
    (b81-check 2 *cpu-faulted* 0)
    (b81-check 3 (wrap 32 *exit-code*) 0)
    ;; Part 1: ControlMemory + QueryMemory
    (b81-check 10 (b81-res 0) +ok+)
    (b81-check 11 (b81-res 1) +b81-heap-alloc+)
    (b81-check 12 (b81-res 2) #xB810A11C)
    (b81-check 13 (b81-res 3) +ok+)
    (b81-check 14 (b81-res 4) +b81-heap-alloc+)
    (b81-check 15 (b81-res 5) #x2000)
    (b81-check 16 (b81-res 6) 3)
    (b81-check 17 (b81-res 7) +ms-private+)
    (b81-check 18 (b81-res 8) +ok+)
    (b81-check 19 (b81-res 9) #xB810A11C)
    (b81-check 20 (b81-res 10) #xCAFE8101)
    (b81-check 21 (b81-res 11) +ms-alias+)
    (b81-check 22 (b81-res 12) +ms-aliased+)
    (b81-check 23 (b81-res 13) +ok+)
    (b81-check 24 (b81-res 14) +ms-free+)
    (b81-check 25 (b81-res 15) +ms-private+)
    (b81-check 26 (b81-res 16) +ok+)
    (b81-check 27 (b81-res 17) +ok+)
    (b81-check 28 (b81-res 18) 1)
    (b81-check 29 (b81-res 19) +ms-private+)
    (b81-check 30 (b81-res 20) +ok+)
    (b81-check 31 (b81-res 21) +ok+)
    (b81-check 32 (b81-res 22) 0)
    (b81-check 33 (b81-res 23) +ms-free+)
    (b81-check 34 (b81-res 24) +ok+)
    (b81-check 35 (if (>= (b81-res 25) *linear-base*) 1 0) 1)
    (b81-check 36 (b81-res 26) #x11EA8181)
    (b81-check 37 (b81-res 27) +ms-continuous+)
    (b81-check 38 (b81-res 28) 3)
    (b81-check 39 (b81-res 29) +ok+)
    (b81-check 40 (b81-res 30) +ms-free+)
    ;; Part 2: srv:
    (b81-check 45 (b81-res 31) +ok+)
    (b81-check-nz 46 (b81-res 32))
    (b81-check 47 (b81-res 33) +ok+)
    (b81-check 48 (b81-res 34) +ok+)
    (b81-check 49 (b81-res 35) +ok+)
    (b81-check-nz 50 (b81-res 36))
    (b81-check 51 (b81-res 37) +ok+)
    (b81-check-nz 52 (b81-res 38))
    (b81-check 53 (b81-res 39) +ok+)
    (b81-check-nz 54 (b81-res 40))
    (b81-check 55 (b81-res 41) +ok+)
    (b81-check-nz 56 (b81-res 42))
    (b81-check 57 (b81-res 43) +ok+)
    (b81-check-nz 58 (b81-res 44))
    (b81-check 59 (b81-res 45) +ok+)
    (b81-check-nz 60 (b81-res 46))
    (b81-check 61 (b81-res 47) +ok+)
    (b81-check-nz 62 (b81-res 48))
    ;; Part 3: cfg:u
    (b81-check 65 (b81-res 49) +ok+)
    (b81-check 66 (b81-res 50) 1)
    (b81-check 67 (b81-res 51) +ok+)
    (b81-check 68 (b81-res 52) #x00730078)
    (b81-check 69 (b81-res 53) #x00650070)
    (b81-check 70 (b81-res 54) +ok+)
    (b81-check 71 (b81-res 55) #x0000070B)
    (b81-check 72 (b81-res 56) +ok+)
    (b81-check 73 (b81-res 57) 1)
    (b81-check 74 (b81-res 58) +ok+)
    (b81-check 75 (b81-res 59) exp-hash-lo)
    (b81-check 76 (b81-res 60) exp-hash-hi)
    ;; Part 4: ptm:u
    (b81-check 80 (b81-res 61) +ok+)
    (b81-check 81 (b81-res 62) 1)
    (b81-check 82 (b81-res 63) +ok+)
    (b81-check 83 (b81-res 64) 5)
    (b81-check 84 (b81-res 65) +ok+)
    (b81-check 85 (b81-res 66) 0)
    (b81-check 86 (b81-res 67) +ok+)
    (b81-check 87 (b81-res 68) 0)
    (b81-check 88 (b81-res 69) +ok+)
    (b81-check 89 (b81-res 70) 0)
    ;; Part 5: ac:u
    (b81-check 90 (b81-res 71) +ok+)
    (b81-check 91 (b81-res 72) 0)
    (b81-check 92 (b81-res 73) +ok+)
    (b81-check 93 (b81-res 74) 0)
    (b81-check 94 (b81-res 75) +ok+)
    (b81-check 95 (b81-res 76) 0)
    ;; Part 6: ndm:u
    (b81-check 100 (b81-res 77) +ok+)
    (b81-check 101 (b81-res 78) +ok+)
    (b81-check 102 (b81-res 79) 2)
    (b81-check 103 (b81-res 80) +ok+)
    (b81-check 104 (b81-res 81) +ok+)
    (b81-check 105 (b81-res 82) 0)
    (b81-check 106 (b81-res 83) +ok+)
    (b81-check 107 (b81-res 84) +ok+)
    (b81-check 108 (b81-res 85) 3)
    (b81-check 109 (b81-res 86) +ok+)
    (b81-check 110 (b81-res 87) +ok+)
    (b81-check 111 (b81-res 88) 1)
    ;; Part 7: frd:u
    (b81-check 115 (b81-res 89) +ok+)
    (b81-check 116 (b81-res 90) 0)
    (b81-check 117 (b81-res 91) +ok+)
    (b81-check 118 (b81-res 92) #x00730078)
    (b81-check 119 (b81-res 93) #x00650070)
    (b81-check 120 (b81-res 94) +ok+)
    (b81-check 121 (b81-res 95) 0)
    (b81-check 122 (b81-res 96) +ok+)
    (b81-check 123 (b81-res 97) 0)
    ;; Part 8: am:u
    (b81-check 125 (b81-res 98) +ok+)
    (b81-check 126 (b81-res 99) 1)
    (b81-check 127 (b81-res 100) +ok+)
    (b81-check 128 (b81-res 101) 1)
    (b81-check 129 (b81-res 102) #x00030800)
    (b81-check 130 (b81-res 103) #x00040000)
    ;; Part 9: mic:u
    (b81-check 135 (b81-res 104) +ok+)
    (b81-check-nz 136 (b81-res 105))
    (b81-check 137 (b81-res 106) +ok+)
    (b81-check 138 (b81-res 107) +ok+)
    (b81-check 139 (b81-res 108) +ok+)
    (b81-check 140 (b81-res 109) +ok+)
    (b81-check 141 (b81-res 110) +ok+)
    (b81-check 142 (b81-res 111) #x5A)
    (b81-check 143 (b81-res 112) +ok+)
    (b81-check 144 (b81-res 113) +ok+)
    (b81-check 145 (b81-res 114) 1)
    (b81-check 146 (b81-res 115) +ok+)
    (b81-check 147 (b81-res 116) +ok+)
    (b81-check 148 (b81-res 117) 0)
    (b81-check 149 (b81-res 118) +ok+)
    ;; Zero-Unknown Health
    (b81-check 160 *srv-standins* 0)
    (b81-check 161 *svc-unknown* 0)
    (b81-check 162 *ipc-unknown-count* 0)
    (b81-check 163 *ipc-todo-count* 0))
  (say 0 "ctr_hle_live_arm11_mem_sys_services_batch81: " (udec *b81-fail*) " failures")
  (if (= *b81-fail* 0) 0 1))

(unless (= (run-hle-live-arm11-mem-sys-services-batch81) 0)
  (error "ctr_hle_live_arm11_mem_sys_services_batch81 failed"))
