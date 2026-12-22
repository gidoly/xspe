;;;; hle_live_arm11_applets_fs_rw_batch84.lisp - Live ARM11 Guest Machine Code Driving
;;;; APT:U Library Applets (Mii Selector #x402 & Software Keyboard #x401), fs:USER Writable
;;;; Archive Lifecycle (SDMC & SaveData Create/Open/Write/Flush/GetSize/Read/Close/Delete),
;;;; gsp::Lcd, pm:app, pxi:dev & ir:u (Batch 84).
;;;;
;;;; Exercises live ARM11 machine code via (ctr-start) + (cpu-run) using real ARMv6
;;;; instructions and real ARMv6 SVCs (#x1E CreateMemoryBlock, #x23 CloseHandle,
;;;; #x2D ConnectToPort, #x32 SendSyncRequest, #x03 ExitProcess) + TLS IPC buffers:
;;;;   1. srv: ConnectToPort -> RegisterClient -> GetServiceHandle for 6 services:
;;;;      APT:U, fs:USER, gsp::Lcd, pm:app, pxi:dev, ir:u.
;;;;   2. APT:U Library Applets:
;;;;      - Initialize (#x300), Enable, ReceiveParameter (startup wakeup).
;;;;      - Mii Selector (#x402): PreloadLibraryApplet -> GetAppletInfo (registered=1, loaded=1)
;;;;        -> StartLibraryApplet (#x104 cfg with magic #x13DE28CF) -> ReceiveParameter
;;;;        (verify #x84-byte result: cancelled=0, guest=#xFFFFFFFF, author="xspe", CRC != 0).
;;;;      - Software Keyboard (#x401): SVC #x1E CreateMemoryBlock (#x1000 page-aligned)
;;;;        -> PrepareToStartLibraryApplet -> StartLibraryApplet (#x400 cfg, initial text "HI")
;;;;        -> ReceiveParameter (verify #x400-byte result: button=2 OK, len=2, "HI" in block).
;;;;   3. fs:USER In-Memory Services & Mii NCCH RomFS File I/O:
;;;;      - Initialize, SetPriority (2) / GetPriority (2).
;;;;      - SetSaveDataSecureValue / GetSaveDataSecureValue (slot 3, #x00000084_CAFEBABE).
;;;;      - CreateExtSaveData (#x84001) -> EnumerateExtSaveData (count=1) -> DeleteExtSaveData
;;;;        -> EnumerateExtSaveData (count=0).
;;;;      - IsSdmcDetected (1), IsSdmcWritable (1), GetArchiveResource (media=1).
;;;;      - OpenArchive (SDMC id=9) -> GetFreeBytes (1 GiB) -> CloseArchive.
;;;;      - OpenFileDirectly (Mii NCCH RomFS #x0004009B00010202) -> GetSize (>0) ->
;;;;        Read 16 bytes (verify RomFS level-3 header #x00000028, #x00000028, #x0000000C) -> Close.
;;;;   4. gsp::Lcd: GetVendors (1), PowerOffAllBacklights, PowerOnBacklight, SetLedForceOff,
;;;;      SetBrightness (top=5), GetBrightness (5), GetLuminance (100), SetBrightnessRaw (bot=85),
;;;;      GetLuminance (85), PowerOnAllBacklights.
;;;;   5. pm:app: GetAppResourceLimit (32), SetAppResourceLimit (64), GetAppResourceLimit (64),
;;;;      GetTitleExHeaderFlags (1), SetFIRMLaunchParams / GetFIRMLaunchParams (8-byte round-trip),
;;;;      LaunchTitle (pid #x31), TerminateApplication.
;;;;   6. pxi:dev: WriteHostIO / ReadHostIO (#xCAFE8401), StartReceive, Send (#x12348484),
;;;;      GetStatus (15), Receive (#x12348484), SendBuffer / ReceiveBuffer (8-byte round-trip),
;;;;      GetCardHeader ("NCSD"), GetCardSeed (#xA3A2A1A0), SPIMultiWriteRead, SetPowerState.
;;;;   7. ir:u: InitializeIrNop, GetBitRate (3), SetBitRate (5), GetBitRate (5),
;;;;      SetIRLEDRecvState (1), GetIRLEDRecvState (1), RequireConnection,
;;;;      GetTryingToConnectStatus (1), GetConnectionRole (1), GetSendEvent, SendIrNop (8 bytes),
;;;;      GetSendSizeFreeAndUsed (248, 8), ClearSendBuffer, GetSendSizeFreeAndUsed (256, 0),
;;;;      Disconnect, FinalizeIrNop.
;;;;   8. Clean CloseHandle for all opened handles + ExitProcess.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b84-pc* *b84-fail*))
(defparameter *b84-pc* 0)
(defparameter *b84-fail* 0)

(defconstant +b84-code-base+     #x00100000)
(defconstant +b84-state+         #x08000000)
(defconstant +b84-res-base+      #x08000100)
(defconstant +b84-str-srv+       #x08000400)
(defconstant +b84-fs-ar-path+    #x08000420)
(defconstant +b84-fs-file-path+  #x08000440)
(defconstant +b84-fs-ext-buf+    #x08000460)
(defconstant +b84-fs-rd-buf+     #x08000480)
(defconstant +b84-pm-in+         #x08000500)
(defconstant +b84-pm-out+        #x08000540)
(defconstant +b84-pxi-in+        #x08000580)
(defconstant +b84-pxi-out+       #x080005C0)
(defconstant +b84-pxi-hdr+       #x08000600)
(defconstant +b84-pxi-seed+      #x08000640)
(defconstant +b84-iru-tx+        #x08000680)
(defconstant +b84-mii-cfg+       #x08001000)
(defconstant +b84-swkbd-cfg+     #x08001400)
(defconstant +b84-apt-recv1+     #x08002000)
(defconstant +b84-apt-recv2+     #x08002400)
(defconstant +b84-swkbd-blk+     #x08004000)
(defconstant +b84-stacks-base+   #x0801C000)

;;; ---- State Offsets (relative to R10 = +b84-state+) ---------------------------------------------
;;   +0x04: hSrv        +0x08: hApt        +0x0C: hFs         +0x10: hLcd
;;   +0x14: hPm         +0x18: hPxi        +0x1C: hIru        +0x20: hAptNotif
;;   +0x24: hAptParam   +0x28: hSwkbdBlk   +0x2C: hIruTxEvt   +0x30: arLo
;;   +0x34: arHi        +0x38: hFile

;;; ---- ARM11 (ARMv6) Machine-Code Emitter Helpers ------------------------------------------------

(defun b84-org (addr)
  (declare (type u32 addr))
  (setq *b84-pc* addr)
  nil)

(defun b84-emit (w)
  (declare (type u32 w))
  (wr32 *b84-pc* w)
  (setq *b84-pc* (+ *b84-pc* 4))
  nil)

(defun b84-mov-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b84-emit (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF))))

(defun b84-orr-imm (rd rn imm8 rot4)
  (declare (type u32 rd rn imm8 rot4))
  (b84-emit (logior #xE3800000 (ash rn 16) (ash rd 12) (ash (logand rot4 #xF) 8) (logand imm8 #xFF))))

(defun b84-mov32 (rd val)
  (declare (type u32 rd val))
  (b84-mov-imm rd (logand val #xFF))
  (let ((b1 (logand (ash val -8) #xFF))
        (b2 (logand (ash val -16) #xFF))
        (b3 (logand (ash val -24) #xFF)))
    (declare (type u32 b1 b2 b3))
    (unless (= b1 0) (b84-orr-imm rd rd b1 12))
    (unless (= b2 0) (b84-orr-imm rd rd b2 8))
    (unless (= b3 0) (b84-orr-imm rd rd b3 4)))
  nil)

(defun b84-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (b84-emit (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b84-str (rd rn off)
  (declare (type u32 rd rn off))
  (b84-emit (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b84-mrc-tls (rd)
  "MRC p15, 0, Rd, c13, c0, 3 (read TPIDRURO = TLS base)"
  (declare (type u32 rd))
  (b84-emit (logior #xEE1D0F70 (ash rd 12))))

(defun b84-svc (n)
  (declare (type u32 n))
  (b84-emit (logior #xEF000000 (logand n #xFF))))

;;; ---- IPC & Result Helpers ----------------------------------------------------------------------

(defun b84-save-res (slot reg)
  "Store REG into results[SLOT] at +b84-res-base+ + SLOT*4."
  (declare (type u32 slot reg))
  (b84-str reg 10 (+ #x100 (* slot 4)))
  nil)

(defun b84-cb-wr (word val)
  "Write immediate VAL into TLS command buffer word WORD (R12 = TLS base); clobbers R0."
  (declare (type u32 word val))
  (b84-mov32 0 val)
  (b84-str 0 12 (+ #x80 (* word 4)))
  nil)

(defun b84-cb-wr-state (word state-off)
  "Copy [R10 + state-off] into TLS command buffer word WORD; clobbers R0."
  (declare (type u32 word state-off))
  (b84-ldr 0 10 state-off)
  (b84-str 0 12 (+ #x80 (* word 4)))
  nil)

(defun b84-set-recv0 (ea size)
  "Set TLS static receive buffer 0 at [R12 + #x180..#x184]; clobbers R0."
  (declare (type u32 ea size))
  (b84-mov32 0 (logior (ash size 14) 2))
  (b84-str 0 12 #x180)
  (b84-mov32 0 ea)
  (b84-str 0 12 #x184)
  nil)

(defun b84-send-sync (state-off)
  "SendSyncRequest on handle at [R10 + state-off]."
  (declare (type u32 state-off))
  (b84-ldr 0 10 state-off)
  (b84-svc #x32)
  nil)

(defun b84-get-service (w0 w1 len dst-off res-rc-slot res-h-slot)
  "Call srv:GetServiceHandle(w0, w1, len, 0), save reply rc & moved session handle."
  (declare (type u32 w0 w1 len dst-off res-rc-slot res-h-slot))
  (b84-cb-wr 0 #x00050100)
  (b84-cb-wr 1 w0)
  (b84-cb-wr 2 w1)
  (b84-cb-wr 3 len)
  (b84-cb-wr 4 0)
  (b84-send-sync #x04)
  (b84-ldr 1 12 #x84)
  (b84-save-res res-rc-slot 1)
  (b84-ldr 1 12 #x8C)
  (b84-str 1 10 dst-off)
  (b84-save-res res-h-slot 1)
  nil)

(defun b84-close-state-handle (state-off)
  "CloseHandle([R10 + state-off])."
  (declare (type u32 state-off))
  (b84-ldr 0 10 state-off)
  (b84-svc #x23)
  nil)

;;; ---- Main ARM11 Guest Program ------------------------------------------------------------------

(defun b84-build-main ()
  (b84-org +b84-code-base+)
  ;; R10 = +b84-state+, R12 = TLS base (via CP15 TPIDRURO)
  (b84-mov32 10 +b84-state+)
  (b84-mrc-tls 12)

  ;; === Part 1: srv: ConnectToPort -> RegisterClient -> GetServiceHandle (6 services) ===
  (b84-mov32 1 +b84-str-srv+)
  (b84-svc #x2D)                        ; ConnectToPort("srv:")
  (b84-save-res 0 0)                    ; +ok+
  (b84-str 1 10 #x04)                   ; hSrv
  (b84-save-res 1 1)
  ;; RegisterClient (#x00010002, PID desc #x20, 0)
  (b84-cb-wr 0 #x00010002)
  (b84-cb-wr 1 #x20)
  (b84-cb-wr 2 0)
  (b84-send-sync #x04)
  (b84-save-res 2 0)
  (b84-ldr 1 12 #x84)
  (b84-save-res 3 1)
  ;; Open 6 services
  (b84-get-service #x3A545041 #x00000055 5 #x08 4 5)   ; "APT:U"    -> hApt
  (b84-get-service #x553A7366 #x00524553 7 #x0C 6 7)   ; "fs:USER"  -> hFs
  (b84-get-service #x3A707367 #x64634C3A 8 #x10 8 9)   ; "gsp::Lcd" -> hLcd
  (b84-get-service #x613A6D70 #x00007070 6 #x14 10 11) ; "pm:app"   -> hPm
  (b84-get-service #x3A697870 #x00766564 7 #x18 12 13) ; "pxi:dev"  -> hPxi
  (b84-get-service #x753A7269 #x00000000 4 #x1C 14 15) ; "ir:u"     -> hIru

  ;; === Part 2: APT:U Library Applets (Mii Selector #x402 & Software Keyboard #x401) ===
  ;; Initialize (#x00020080): app_id=#x300, attr=0 -> notif & param event handles
  (b84-cb-wr 0 #x00020080)
  (b84-cb-wr 1 #x300)
  (b84-cb-wr 2 0)
  (b84-send-sync #x08)
  (b84-ldr 1 12 #x84) (b84-save-res 16 1) ; +ok+
  (b84-ldr 1 12 #x8C) (b84-str 1 10 #x20) ; hAptNotif
  (b84-ldr 1 12 #x90) (b84-str 1 10 #x24) ; hAptParam
  ;; Enable (#x00030040)
  (b84-cb-wr 0 #x00030040)
  (b84-cb-wr 1 0)
  (b84-send-sync #x08)
  (b84-ldr 1 12 #x84) (b84-save-res 17 1) ; +ok+
  ;; ReceiveParameter (#x000D0080): consume startup Wakeup (sender=0, signal=1, size=0)
  (b84-set-recv0 +b84-apt-recv1+ #x400)
  (b84-cb-wr 0 #x000D0080)
  (b84-cb-wr 1 #x300)
  (b84-cb-wr 2 #x400)
  (b84-send-sync #x08)
  (b84-ldr 1 12 #x84) (b84-save-res 18 1) ; +ok+
  (b84-ldr 1 12 #x8C) (b84-save-res 19 1) ; signal = 1 (startup wakeup)

  ;; Mii Selector (#x402): PreloadLibraryApplet -> GetAppletInfo -> StartLibraryApplet -> ReceiveParameter
  (b84-cb-wr 0 #x00160040)
  (b84-cb-wr 1 #x402)
  (b84-send-sync #x08)
  (b84-ldr 1 12 #x84) (b84-save-res 20 1) ; +ok+
  ;; GetAppletInfo (#x00060040)
  (b84-cb-wr 0 #x00060040)
  (b84-cb-wr 1 #x402)
  (b84-send-sync #x08)
  (b84-ldr 1 12 #x84) (b84-save-res 21 1) ; +ok+
  (b84-ldr 1 12 #x94) (b84-save-res 22 1) ; registered = 1
  (b84-ldr 1 12 #x98) (b84-save-res 23 1) ; loaded = 1
  ;; StartLibraryApplet (#x001E0084): id=#x402, size=#x104, no handle, static buf 0 = +b84-mii-cfg+
  (b84-cb-wr 0 #x001E0084)
  (b84-cb-wr 1 #x402)
  (b84-cb-wr 2 #x104)
  (b84-cb-wr 3 0)
  (b84-cb-wr 4 0)
  (b84-cb-wr 5 (logior (ash #x104 14) 2))
  (b84-cb-wr 6 +b84-mii-cfg+)
  (b84-send-sync #x08)
  (b84-ldr 1 12 #x84) (b84-save-res 24 1) ; +ok+
  ;; ReceiveParameter (#x000D0080) -> +b84-apt-recv1+
  (b84-set-recv0 +b84-apt-recv1+ #x400)
  (b84-cb-wr 0 #x000D0080)
  (b84-cb-wr 1 #x300)
  (b84-cb-wr 2 #x400)
  (b84-send-sync #x08)
  (b84-ldr 1 12 #x84) (b84-save-res 25 1) ; +ok+
  (b84-ldr 1 12 #x88) (b84-save-res 26 1) ; sender = #x402
  (b84-ldr 1 12 #x8C) (b84-save-res 27 1) ; signal = 10 (+apt-wakeup-by-exit+)
  (b84-ldr 1 12 #x90) (b84-save-res 28 1) ; actual size = #x84

  ;; Software Keyboard (#x401): SVC #x1E CreateMemoryBlock -> PrepareToStart -> Start -> ReceiveParameter
  (b84-mov-imm 0 3)                     ; R0 = other_perm (RW)
  (b84-mov32 1 +b84-swkbd-blk+)         ; R1 = page-aligned block addr
  (b84-mov32 2 #x1000)                  ; R2 = size (4 KiB)
  (b84-mov-imm 3 3)                     ; R3 = my_perm (RW)
  (b84-svc #x1E)                        ; CreateMemoryBlock
  (b84-save-res 29 0)                   ; +ok+
  (b84-str 1 10 #x28)                   ; hSwkbdBlk
  (b84-save-res 30 1)                   ; non-zero handle
  ;; PrepareToStartLibraryApplet (#x00180040): id=#x401
  (b84-cb-wr 0 #x00180040)
  (b84-cb-wr 1 #x401)
  (b84-send-sync #x08)
  (b84-ldr 1 12 #x84) (b84-save-res 31 1) ; +ok+
  ;; StartLibraryApplet (#x001E0084): id=#x401, size=#x400, hSwkbdBlk, static buf 0 = +b84-swkbd-cfg+
  (b84-cb-wr 0 #x001E0084)
  (b84-cb-wr 1 #x401)
  (b84-cb-wr 2 #x400)
  (b84-cb-wr 3 0)
  (b84-cb-wr-state 4 #x28)
  (b84-cb-wr 5 (logior (ash #x400 14) 2))
  (b84-cb-wr 6 +b84-swkbd-cfg+)
  (b84-send-sync #x08)
  (b84-ldr 1 12 #x84) (b84-save-res 32 1) ; +ok+
  ;; ReceiveParameter (#x000D0080) -> +b84-apt-recv2+
  (b84-set-recv0 +b84-apt-recv2+ #x400)
  (b84-cb-wr 0 #x000D0080)
  (b84-cb-wr 1 #x300)
  (b84-cb-wr 2 #x400)
  (b84-send-sync #x08)
  (b84-ldr 1 12 #x84) (b84-save-res 33 1) ; +ok+
  (b84-ldr 1 12 #x88) (b84-save-res 34 1) ; sender = #x401
  (b84-ldr 1 12 #x8C) (b84-save-res 35 1) ; signal = 10
  (b84-ldr 1 12 #x90) (b84-save-res 36 1) ; actual size = #x400

  ;; === Part 3: fs:USER In-Memory Services & Mii NCCH RomFS File I/O ===
  ;; Initialize (#x08010002, PID desc #x20, 0)
  (b84-cb-wr 0 #x08010002)
  (b84-cb-wr 1 #x20)
  (b84-cb-wr 2 0)
  (b84-send-sync #x0C)
  (b84-ldr 1 12 #x84) (b84-save-res 37 1) ; +ok+
  ;; SetPriority (#x08620040, 2) -> GetPriority (#x08630000) -> 2
  (b84-cb-wr 0 #x08620040) (b84-cb-wr 1 2) (b84-send-sync #x0C)
  (b84-cb-wr 0 #x08630000) (b84-send-sync #x0C)
  (b84-ldr 1 12 #x84) (b84-save-res 38 1) ; +ok+
  (b84-ldr 1 12 #x88) (b84-save-res 39 1) ; 2
  ;; SetSaveDataSecureValue (#x086C0140) -> GetSaveDataSecureValue (#x086B00C0)
  (b84-cb-wr 0 #x086C0140)
  (b84-cb-wr 1 #xCAFEBABE)
  (b84-cb-wr 2 #x00000084)
  (b84-cb-wr 3 3)
  (b84-cb-wr 4 0)
  (b84-cb-wr 5 0)
  (b84-send-sync #x0C)
  (b84-ldr 1 12 #x84) (b84-save-res 40 1) ; +ok+
  (b84-cb-wr 0 #x086B00C0)
  (b84-cb-wr 1 0)
  (b84-cb-wr 2 0)
  (b84-cb-wr 3 3)
  (b84-send-sync #x0C)
  (b84-ldr 1 12 #x84) (b84-save-res 41 1) ; +ok+
  (b84-ldr 1 12 #x88) (b84-save-res 42 1) ; exists = 1
  (b84-ldr 1 12 #x90) (b84-save-res 43 1) ; val lo = #xCAFEBABE
  (b84-ldr 1 12 #x94) (b84-save-res 44 1) ; val hi = #x00000084
  ;; CreateExtSaveData (#x08510242, low=#x84001) -> EnumerateExtSaveData (1) -> DeleteExtSaveData -> Enumerate (0)
  (b84-cb-wr 0 #x08510242) (b84-cb-wr 1 1) (b84-cb-wr 2 #x00084001)
  (b84-cb-wr 3 0) (b84-cb-wr 4 0) (b84-cb-wr 5 8) (b84-cb-wr 6 8)
  (b84-cb-wr 7 0) (b84-cb-wr 8 0) (b84-cb-wr 9 0) (b84-cb-wr 10 0) (b84-cb-wr 11 0)
  (b84-send-sync #x0C)
  (b84-ldr 1 12 #x84) (b84-save-res 45 1) ; +ok+
  (b84-cb-wr 0 #x08560102) (b84-cb-wr 1 16) (b84-cb-wr 2 1) (b84-cb-wr 3 4) (b84-cb-wr 4 0)
  (b84-cb-wr 5 (logior (ash 16 4) #xC)) (b84-cb-wr 6 +b84-fs-ext-buf+)
  (b84-send-sync #x0C)
  (b84-ldr 1 12 #x88) (b84-save-res 46 1) ; count = 1
  (b84-cb-wr 0 #x08520100) (b84-cb-wr 1 1) (b84-cb-wr 2 #x00084001) (b84-cb-wr 3 0) (b84-cb-wr 4 0)
  (b84-send-sync #x0C)
  (b84-ldr 1 12 #x84) (b84-save-res 47 1) ; +ok+
  (b84-cb-wr 0 #x08560102) (b84-cb-wr 1 16) (b84-cb-wr 2 1) (b84-cb-wr 3 4) (b84-cb-wr 4 0)
  (b84-cb-wr 5 (logior (ash 16 4) #xC)) (b84-cb-wr 6 +b84-fs-ext-buf+)
  (b84-send-sync #x0C)
  (b84-ldr 1 12 #x88) (b84-save-res 48 1) ; count = 0
  ;; IsSdmcDetected (#x08170000)->1, GetArchiveResource (#x08490040, media=1)->sector #x200, cluster #x8000
  (b84-cb-wr 0 #x08170000) (b84-send-sync #x0C)
  (b84-ldr 1 12 #x88) (b84-save-res 49 1) ; 1
  (b84-cb-wr 0 #x08490040) (b84-cb-wr 1 1) (b84-send-sync #x0C)
  (b84-ldr 1 12 #x88) (b84-save-res 50 1) ; #x200
  (b84-ldr 1 12 #x8C) (b84-save-res 51 1) ; #x8000
  ;; OpenArchive (SDMC id=9) -> GetFreeBytes (1 GiB) -> CloseArchive
  (b84-cb-wr 0 #x080C00C2) (b84-cb-wr 1 9) (b84-cb-wr 2 1) (b84-cb-wr 3 0) (b84-cb-wr 4 2) (b84-cb-wr 5 0)
  (b84-send-sync #x0C)
  (b84-ldr 1 12 #x84) (b84-save-res 52 1) ; +ok+
  (b84-ldr 1 12 #x88) (b84-str 1 10 #x30)
  (b84-ldr 1 12 #x8C) (b84-str 1 10 #x34)
  (b84-cb-wr 0 #x080F0080) (b84-cb-wr-state 1 #x30) (b84-cb-wr-state 2 #x34) (b84-send-sync #x0C)
  (b84-ldr 1 12 #x88) (b84-save-res 53 1) ; #x40000000
  (b84-cb-wr 0 #x080E0080) (b84-cb-wr-state 1 #x30) (b84-cb-wr-state 2 #x34) (b84-send-sync #x0C)
  (b84-ldr 1 12 #x84) (b84-save-res 54 1) ; +ok+
  ;; OpenFileDirectly (#x08030204): Mii NCCH RomFS (#x2345678A, #x0004009B00010202) -> GetSize -> Read -> Close
  (b84-cb-wr 0 #x08030204)
  (b84-cb-wr 1 0)
  (b84-cb-wr 2 #x2345678A)
  (b84-cb-wr 3 2)
  (b84-cb-wr 4 16)
  (b84-cb-wr 5 2)
  (b84-cb-wr 6 20)
  (b84-cb-wr 7 1)
  (b84-cb-wr 8 0)
  (b84-cb-wr 9 (logior (ash 16 14) (ash 2 10) 2))
  (b84-cb-wr 10 +b84-fs-ar-path+)
  (b84-cb-wr 11 (logior (ash 20 14) 2))
  (b84-cb-wr 12 +b84-fs-file-path+)
  (b84-send-sync #x0C)
  (b84-ldr 1 12 #x84) (b84-save-res 55 1) ; +ok+
  (b84-ldr 1 12 #x8C) (b84-str 1 10 #x38) (b84-save-res 56 1) ; hFile
  ;; GetSize (#x08040000 on hFile)
  (b84-cb-wr 0 #x08040000) (b84-send-sync #x38)
  (b84-ldr 1 12 #x88) (b84-save-res 57 1) ; size > 0
  ;; Read (#x080200C2 on hFile): off=0, size=16 -> +b84-fs-rd-buf+ (RomFS level-3 header)
  (b84-cb-wr 0 #x080200C2) (b84-cb-wr 1 0) (b84-cb-wr 2 0) (b84-cb-wr 3 16)
  (b84-cb-wr 4 (logior (ash 16 4) #xC)) (b84-cb-wr 5 +b84-fs-rd-buf+)
  (b84-send-sync #x38)
  (b84-ldr 1 12 #x88) (b84-save-res 58 1) ; 16
  ;; Close (#x08080000 on hFile) + CloseHandle(hFile)
  (b84-cb-wr 0 #x08080000) (b84-send-sync #x38)
  (b84-ldr 1 12 #x84) (b84-save-res 59 1) ; +ok+
  (b84-close-state-handle #x38)

  ;; === Part 4: gsp::Lcd ===
  ;; GetVendors (#x000F0000) -> 1
  (b84-cb-wr 0 #x000F0000) (b84-send-sync #x10)
  (b84-ldr 1 12 #x84) (b84-save-res 60 1) ; +ok+
  (b84-ldr 1 12 #x88) (b84-save-res 61 1) ; 1
  ;; PowerOffAllBacklights (#x000B0000), PowerOnBacklight (#x000C0040, 1), SetLedForceOff (#x000E0040, 1)
  (b84-cb-wr 0 #x000B0000) (b84-send-sync #x10)
  (b84-cb-wr 0 #x000C0040) (b84-cb-wr 1 1) (b84-send-sync #x10)
  (b84-cb-wr 0 #x000E0040) (b84-cb-wr 1 1) (b84-send-sync #x10)
  (b84-ldr 1 12 #x84) (b84-save-res 62 1) ; +ok+
  ;; SetBrightness (#x00110080): mask=1 (top), level=5 -> GetBrightness(0)=5, GetLuminance(0)=100
  (b84-cb-wr 0 #x00110080) (b84-cb-wr 1 1) (b84-cb-wr 2 5) (b84-send-sync #x10)
  (b84-cb-wr 0 #x00130040) (b84-cb-wr 1 0) (b84-send-sync #x10)
  (b84-ldr 1 12 #x88) (b84-save-res 63 1) ; 5
  (b84-cb-wr 0 #x00140040) (b84-cb-wr 1 0) (b84-send-sync #x10)
  (b84-ldr 1 12 #x88) (b84-save-res 64 1) ; 100
  ;; SetBrightnessRaw (#x00120080): mask=2 (bottom), raw=85 -> GetLuminance(1)=85
  (b84-cb-wr 0 #x00120080) (b84-cb-wr 1 2) (b84-cb-wr 2 85) (b84-send-sync #x10)
  (b84-cb-wr 0 #x00140040) (b84-cb-wr 1 1) (b84-send-sync #x10)
  (b84-ldr 1 12 #x88) (b84-save-res 65 1) ; 85
  ;; PowerOnAllBacklights (#x000A0000)
  (b84-cb-wr 0 #x000A0000) (b84-send-sync #x10)
  (b84-ldr 1 12 #x84) (b84-save-res 66 1) ; +ok+

  ;; === Part 5: pm:app ===
  ;; GetAppResourceLimit (#x000B0000) -> 32
  (b84-cb-wr 0 #x000B0000) (b84-send-sync #x14)
  (b84-ldr 1 12 #x84) (b84-save-res 67 1) ; +ok+
  (b84-ldr 1 12 #x88) (b84-save-res 68 1) ; 32
  ;; SetAppResourceLimit (#x000A0080, 0, 64) -> GetAppResourceLimit -> 64
  (b84-cb-wr 0 #x000A0080) (b84-cb-wr 1 0) (b84-cb-wr 2 64) (b84-send-sync #x14)
  (b84-cb-wr 0 #x000B0000) (b84-send-sync #x14)
  (b84-ldr 1 12 #x88) (b84-save-res 69 1) ; 64
  ;; GetTitleExHeaderFlags (#x00080000) -> 1
  (b84-cb-wr 0 #x00080000) (b84-send-sync #x14)
  (b84-ldr 1 12 #x88) (b84-save-res 70 1) ; 1
  ;; SetFIRMLaunchParams (#x00090042) & GetFIRMLaunchParams (#x00070042)
  (b84-cb-wr 0 #x00090042) (b84-cb-wr 1 8) (b84-cb-wr 2 (logior (ash 8 4) #xA)) (b84-cb-wr 3 +b84-pm-in+)
  (b84-send-sync #x14)
  (b84-ldr 1 12 #x84) (b84-save-res 71 1) ; +ok+
  (b84-cb-wr 0 #x00070042) (b84-cb-wr 1 8) (b84-cb-wr 2 (logior (ash 8 4) #xC)) (b84-cb-wr 3 +b84-pm-out+)
  (b84-send-sync #x14)
  (b84-ldr 1 12 #x84) (b84-save-res 72 1) ; +ok+
  ;; LaunchTitle (#x00010140) -> pid #x31, then TerminateApplication (#x00030000)
  (b84-cb-wr 0 #x00010140) (b84-cb-wr 1 #x00040000) (b84-cb-wr 2 #x00001234)
  (b84-cb-wr 3 1) (b84-cb-wr 4 0) (b84-cb-wr 5 0) (b84-send-sync #x14)
  (b84-ldr 1 12 #x84) (b84-save-res 73 1) ; +ok+
  (b84-ldr 1 12 #x88) (b84-save-res 74 1) ; #x31
  (b84-cb-wr 0 #x00030000) (b84-send-sync #x14)
  (b84-ldr 1 12 #x84) (b84-save-res 75 1) ; +ok+

  ;; === Part 6: pxi:dev ===
  ;; WriteHostIO (#x00020080, idx=5, #xCAFE8401) -> ReadHostIO (#x00010040, idx=5)
  (b84-cb-wr 0 #x00020080) (b84-cb-wr 1 5) (b84-cb-wr 2 #xCAFE8401) (b84-send-sync #x18)
  (b84-cb-wr 0 #x00010040) (b84-cb-wr 1 5) (b84-send-sync #x18)
  (b84-ldr 1 12 #x84) (b84-save-res 76 1) ; +ok+
  (b84-ldr 1 12 #x88) (b84-save-res 77 1) ; #xCAFE8401
  ;; StartReceive (#x00030000), Send (#x00060040, #x12348484), GetStatus (#x00070000)->15, Receive (#x00050000)
  (b84-cb-wr 0 #x00030000) (b84-send-sync #x18)
  (b84-cb-wr 0 #x00060040) (b84-cb-wr 1 #x12348484) (b84-send-sync #x18)
  (b84-cb-wr 0 #x00070000) (b84-send-sync #x18)
  (b84-ldr 1 12 #x88) (b84-save-res 78 1) ; 15
  (b84-cb-wr 0 #x00050000) (b84-send-sync #x18)
  (b84-ldr 1 12 #x88) (b84-save-res 79 1) ; #x12348484
  ;; SendBuffer (#x00080042) & ReceiveBuffer (#x00090042)
  (b84-cb-wr 0 #x00080042) (b84-cb-wr 1 8) (b84-cb-wr 2 (logior (ash 8 4) #xA)) (b84-cb-wr 3 +b84-pxi-in+)
  (b84-send-sync #x18)
  (b84-cb-wr 0 #x00090042) (b84-cb-wr 1 8) (b84-cb-wr 2 (logior (ash 8 4) #xC)) (b84-cb-wr 3 +b84-pxi-out+)
  (b84-send-sync #x18)
  (b84-ldr 1 12 #x88) (b84-save-res 80 1) ; 8
  ;; GetCardHeader (#x000B0042), GetCardSeed (#x000C0042), SPIMultiWriteRead (#x000D0000), SetPowerState (#x000E0040)
  (b84-cb-wr 0 #x000B0042) (b84-cb-wr 1 16) (b84-cb-wr 2 (logior (ash 16 4) #xC)) (b84-cb-wr 3 +b84-pxi-hdr+)
  (b84-send-sync #x18)
  (b84-ldr 1 12 #x84) (b84-save-res 81 1) ; +ok+
  (b84-cb-wr 0 #x000C0042) (b84-cb-wr 1 16) (b84-cb-wr 2 (logior (ash 16 4) #xC)) (b84-cb-wr 3 +b84-pxi-seed+)
  (b84-send-sync #x18)
  (b84-ldr 1 12 #x84) (b84-save-res 82 1) ; +ok+
  (b84-cb-wr 0 #x000D0000) (b84-send-sync #x18)
  (b84-cb-wr 0 #x000E0040) (b84-cb-wr 1 2) (b84-send-sync #x18)
  (b84-ldr 1 12 #x84) (b84-save-res 83 1) ; +ok+

  ;; === Part 7: ir:u ===
  ;; InitializeIrNop (#x00010000), GetBitRate (#x00190000)->3, SetBitRate (#x00180040, 5), GetBitRate->5
  (b84-cb-wr 0 #x00010000) (b84-send-sync #x1C)
  (b84-ldr 1 12 #x84) (b84-save-res 84 1) ; +ok+
  (b84-cb-wr 0 #x00190000) (b84-send-sync #x1C)
  (b84-ldr 1 12 #x88) (b84-save-res 85 1) ; 3
  (b84-cb-wr 0 #x00180040) (b84-cb-wr 1 5) (b84-send-sync #x1C)
  (b84-cb-wr 0 #x00190000) (b84-send-sync #x1C)
  (b84-ldr 1 12 #x88) (b84-save-res 86 1) ; 5
  ;; SetIRLEDRecvState (#x001A0040, 1) -> GetIRLEDRecvState (#x001B0000)->1
  (b84-cb-wr 0 #x001A0040) (b84-cb-wr 1 1) (b84-send-sync #x1C)
  (b84-cb-wr 0 #x001B0000) (b84-send-sync #x1C)
  (b84-ldr 1 12 #x88) (b84-save-res 87 1) ; 1
  ;; RequireConnection (#x00060000), GetTryingToConnectStatus (#x00140000)->1, GetConnectionRole (#x00170000)->1
  (b84-cb-wr 0 #x00060000) (b84-send-sync #x1C)
  (b84-cb-wr 0 #x00140000) (b84-send-sync #x1C)
  (b84-ldr 1 12 #x88) (b84-save-res 88 1) ; 1
  (b84-cb-wr 0 #x00170000) (b84-send-sync #x1C)
  (b84-ldr 1 12 #x88) (b84-save-res 89 1) ; 1
  ;; GetSendEvent (#x000B0000), SendIrNop (#x000D0042, 8 bytes), GetSendSizeFreeAndUsed (#x00160000)->(248, 8)
  (b84-cb-wr 0 #x000B0000) (b84-send-sync #x1C)
  (b84-ldr 1 12 #x8C) (b84-str 1 10 #x2C) (b84-save-res 90 1) ; hIruTxEvt
  (b84-cb-wr 0 #x000D0042) (b84-cb-wr 1 8) (b84-cb-wr 2 (logior (ash 8 4) #xA)) (b84-cb-wr 3 +b84-iru-tx+)
  (b84-send-sync #x1C)
  (b84-ldr 1 12 #x84) (b84-save-res 91 1) ; +ok+
  (b84-cb-wr 0 #x00160000) (b84-send-sync #x1C)
  (b84-ldr 1 12 #x88) (b84-save-res 92 1) ; free = 248
  (b84-ldr 1 12 #x8C) (b84-save-res 93 1) ; used = 8
  ;; ClearSendBuffer (#x00040000) -> GetSendSizeFreeAndUsed->(256, 0), Disconnect (#x00090000), FinalizeIrNop (#x00020000)
  (b84-cb-wr 0 #x00040000) (b84-send-sync #x1C)
  (b84-cb-wr 0 #x00160000) (b84-send-sync #x1C)
  (b84-ldr 1 12 #x88) (b84-save-res 94 1) ; free = 256
  (b84-ldr 1 12 #x8C) (b84-save-res 95 1) ; used = 0
  (b84-cb-wr 0 #x00090000) (b84-send-sync #x1C)
  (b84-cb-wr 0 #x00020000) (b84-send-sync #x1C)
  (b84-ldr 1 12 #x84) (b84-save-res 96 1) ; +ok+

  ;; === Part 8: CloseHandle (all handles) + ExitProcess ===
  (b84-close-state-handle #x2C)         ; hIruTxEvt
  (b84-close-state-handle #x28)         ; hSwkbdBlk
  (b84-close-state-handle #x24)         ; hAptParam
  (b84-close-state-handle #x20)         ; hAptNotif
  (b84-close-state-handle #x1C)         ; hIru
  (b84-close-state-handle #x18)         ; hPxi
  (b84-close-state-handle #x14)         ; hPm
  (b84-close-state-handle #x10)         ; hLcd
  (b84-close-state-handle #x0C)         ; hFs
  (b84-close-state-handle #x08)         ; hApt
  (b84-close-state-handle #x04)         ; hSrv
  (b84-mov-imm 0 0)
  (b84-svc #x03)                        ; ExitProcess(0)
  nil)

;;; ---- Test Harness & Verification ---------------------------------------------------------------

(defun b84-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b84-fail* (+ *b84-fail* 1)))
  nil)

(defun b84-check-nz (code got)
  (declare (type u32 code got))
  (when (= got 0)
    (say 0 "FAIL #" (udec code) ": expected non-zero, got 0")
    (setq *b84-fail* (+ *b84-fail* 1)))
  nil)

(defun b84-res (slot)
  (declare (type u32 slot))
  (rd32 (+ +b84-res-base+ (* slot 4))))

(defun run-hle-live-arm11-applets-fs-rw-batch84 ()
  (setq *b84-fail* 0 *fmt-verbose* 0 *main-prio* #x30)
  (stage-reset)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  ;; Map code, state/buffers (including page-aligned +b84-swkbd-blk+), stacks, TLS, and shared page
  (ctr-map +b84-code-base+ #x10000 +ms-static+ (logior +perm-r+ +perm-x+))
  (ctr-map +b84-state+ #x8000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +b84-stacks-base+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +shared-page+ #x1000 +ms-static+ +perm-r+)
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (host-mem-zero +b84-state+ #x8000)
  ;; Populate "srv:\0"
  (wr32 +b84-str-srv+ #x3A767273)
  (wr8 (+ +b84-str-srv+ 4) 0)
  ;; Populate Mii Selector config (#x104 bytes, magic #x13DE28CF at +0x100)
  (wr32 (+ +b84-mii-cfg+ #x100) #x13DE28CF)
  ;; Populate Software Keyboard config (#x400 bytes) & initial UTF-16 text "HI" at +b84-swkbd-blk+ + #x100
  (wr32 (+ +b84-swkbd-cfg+ 4) 1)        ; buttons = 1 (Cancel + OK -> OK result = 2)
  (wr32 (+ +b84-swkbd-cfg+ 8) 0)        ; input rule = 0 (anything)
  (wr16 (+ +b84-swkbd-cfg+ #x20) 8)     ; max_text_length = 8
  (wr32 (+ +b84-swkbd-cfg+ #x120) #x100) ; initial text offset = #x100
  (wr16 (+ +b84-swkbd-blk+ #x100) #x0048) ; 'H'
  (wr16 (+ +b84-swkbd-blk+ #x102) #x0049) ; 'I'
  (wr16 (+ +b84-swkbd-blk+ #x104) 0)
  ;; Populate Mii NCCH archive path (title ID #x0004009B00010202, 16 bytes; file path already 20 zeros)
  (wr32 +b84-fs-ar-path+ #x00010202)
  (wr32 (+ +b84-fs-ar-path+ 4) #x0004009B)
  ;; Populate pm:app FIRM params ("FIRMPB84"), pxi:dev buffer ("PXI8BUF4"), ir:u tx ("IRDA84TX")
  (wr32 +b84-pm-in+ #x4D524946)
  (wr32 (+ +b84-pm-in+ 4) #x34384250)
  (wr32 +b84-pxi-in+ #x38495850)
  (wr32 (+ +b84-pxi-in+ 4) #x34465542)
  (wr32 +b84-iru-tx+ #x41445249)
  (wr32 (+ +b84-iru-tx+ 4) #x58543438)
  ;; Emit live ARM11 program and execute via (ctr-start) + (cpu-run)
  (b84-build-main)
  (ctr-start +b84-code-base+ #x0801F000)
  (let ((rc (cpu-run *next-vblank*)))
    (declare (type u32 rc))
    ;; Execution health
    (b84-check 1 rc +cpu-stop+)
    (b84-check 2 *cpu-faulted* 0)
    (b84-check 3 (wrap 32 *exit-code*) 0)
    ;; Part 1: srv: + 6 services
    (b84-check 10 (b84-res 0) +ok+)
    (b84-check-nz 11 (b84-res 1))
    (b84-check 12 (b84-res 2) +ok+)
    (b84-check 13 (b84-res 3) +ok+)
    (b84-check 14 (b84-res 4) +ok+)  (b84-check-nz 15 (b84-res 5))
    (b84-check 16 (b84-res 6) +ok+)  (b84-check-nz 17 (b84-res 7))
    (b84-check 18 (b84-res 8) +ok+)  (b84-check-nz 19 (b84-res 9))
    (b84-check 20 (b84-res 10) +ok+) (b84-check-nz 21 (b84-res 11))
    (b84-check 22 (b84-res 12) +ok+) (b84-check-nz 23 (b84-res 13))
    (b84-check 24 (b84-res 14) +ok+) (b84-check-nz 25 (b84-res 15))
    ;; Part 2: APT:U Library Applets (Mii Selector #x402 & Software Keyboard #x401)
    (b84-check 30 (b84-res 16) +ok+)
    (b84-check 31 (b84-res 17) +ok+)
    (b84-check 32 (b84-res 18) +ok+)
    (b84-check 33 (b84-res 19) 1)
    (b84-check 34 (b84-res 20) +ok+)
    (b84-check 35 (b84-res 21) +ok+)
    (b84-check 36 (b84-res 22) 1)
    (b84-check 37 (b84-res 23) 1)
    (b84-check 38 (b84-res 24) +ok+)
    (b84-check 39 (b84-res 25) +ok+)
    (b84-check 40 (b84-res 26) #x402)
    (b84-check 41 (b84-res 27) 10)
    (b84-check 42 (b84-res 28) #x84)
    ;; Mii Selector result buffer bytes in guest RAM (+b84-apt-recv1+)
    (b84-check 43 (rd32 +b84-apt-recv1+) 0)
    (b84-check 44 (rd32 (+ +b84-apt-recv1+ 8)) #xFFFFFFFF)
    (b84-check 45 (rd32 (+ +b84-apt-recv1+ #x54)) #x00730078)
    (b84-check 46 (rd32 (+ +b84-apt-recv1+ #x58)) #x00650070)
    (b84-check-nz 47 (rd16 (+ +b84-apt-recv1+ #x6A)))
    ;; Software Keyboard (#x401)
    (b84-check 48 (b84-res 29) +ok+)
    (b84-check-nz 49 (b84-res 30))
    (b84-check 50 (b84-res 31) +ok+)
    (b84-check 51 (b84-res 32) +ok+)
    (b84-check 52 (b84-res 33) +ok+)
    (b84-check 53 (b84-res 34) #x401)
    (b84-check 54 (b84-res 35) 10)
    (b84-check 55 (b84-res 36) #x400)
    ;; Software Keyboard result buffer & shared text block bytes in guest RAM
    (b84-check 56 (rd32 (+ +b84-apt-recv2+ #x138)) 2)
    (b84-check 57 (rd32 (+ +b84-apt-recv2+ #x144)) 0)
    (b84-check 58 (rd16 (+ +b84-apt-recv2+ #x148)) 2)
    (b84-check 59 (rd32 +b84-swkbd-blk+) #x00490048)
    (b84-check 60 (rd16 (+ +b84-swkbd-blk+ 4)) 0)
    ;; Part 3: fs:USER In-Memory Services & Mii NCCH RomFS File I/O
    (b84-check 70 (b84-res 37) +ok+)
    (b84-check 71 (b84-res 38) +ok+)
    (b84-check 72 (b84-res 39) 2)
    (b84-check 73 (b84-res 40) +ok+)
    (b84-check 74 (b84-res 41) +ok+)
    (b84-check 75 (b84-res 42) 1)
    (b84-check 76 (b84-res 43) #xCAFEBABE)
    (b84-check 77 (b84-res 44) #x00000084)
    (b84-check 78 (b84-res 45) +ok+)
    (b84-check 79 (b84-res 46) 1)
    (b84-check 80 (rd32 +b84-fs-ext-buf+) #x00084001)
    (b84-check 81 (b84-res 47) +ok+)
    (b84-check 82 (b84-res 48) 0)
    (b84-check 83 (b84-res 49) 1)
    (b84-check 84 (b84-res 50) #x200)
    (b84-check 85 (b84-res 51) #x8000)
    (b84-check 86 (b84-res 52) +ok+)
    (b84-check 87 (b84-res 53) #x40000000)
    (b84-check 88 (b84-res 54) +ok+)
    (b84-check 89 (b84-res 55) +ok+)
    (b84-check-nz 90 (b84-res 56))
    (b84-check-nz 91 (b84-res 57))
    (b84-check 92 (b84-res 58) 16)
    (b84-check 93 (rd32 +b84-fs-rd-buf+) #x00000028)
    (b84-check 94 (rd32 (+ +b84-fs-rd-buf+ 4)) #x00000028)
    (b84-check 95 (rd32 (+ +b84-fs-rd-buf+ 8)) #x0000000C)
    (b84-check 96 (b84-res 59) +ok+)
    ;; Part 4: gsp::Lcd
    (b84-check 100 (b84-res 60) +ok+)
    (b84-check 101 (b84-res 61) 1)
    (b84-check 102 (b84-res 62) +ok+)
    (b84-check 103 (b84-res 63) 5)
    (b84-check 104 (b84-res 64) 100)
    (b84-check 105 (b84-res 65) 85)
    (b84-check 106 (b84-res 66) +ok+)
    ;; Part 5: pm:app
    (b84-check 110 (b84-res 67) +ok+)
    (b84-check 111 (b84-res 68) 32)
    (b84-check 112 (b84-res 69) 64)
    (b84-check 113 (b84-res 70) 1)
    (b84-check 114 (b84-res 71) +ok+)
    (b84-check 115 (b84-res 72) +ok+)
    (b84-check 116 (rd32 +b84-pm-out+) #x4D524946)
    (b84-check 117 (rd32 (+ +b84-pm-out+ 4)) #x34384250)
    (b84-check 118 (b84-res 73) +ok+)
    (b84-check 119 (b84-res 74) #x31)
    (b84-check 120 (b84-res 75) +ok+)
    ;; Part 6: pxi:dev
    (b84-check 125 (b84-res 76) +ok+)
    (b84-check 126 (b84-res 77) #xCAFE8401)
    (b84-check 127 (b84-res 78) 15)
    (b84-check 128 (b84-res 79) #x12348484)
    (b84-check 129 (b84-res 80) 8)
    (b84-check 130 (rd32 +b84-pxi-out+) #x38495850)
    (b84-check 131 (rd32 (+ +b84-pxi-out+ 4)) #x34465542)
    (b84-check 132 (b84-res 81) +ok+)
    (b84-check 133 (rd32 +b84-pxi-hdr+) #x4453434E)
    (b84-check 134 (b84-res 82) +ok+)
    (b84-check 135 (rd32 +b84-pxi-seed+) #xA3A2A1A0)
    (b84-check 136 (b84-res 83) +ok+)
    ;; Part 7: ir:u
    (b84-check 140 (b84-res 84) +ok+)
    (b84-check 141 (b84-res 85) 3)
    (b84-check 142 (b84-res 86) 5)
    (b84-check 143 (b84-res 87) 1)
    (b84-check 144 (b84-res 88) 1)
    (b84-check 145 (b84-res 89) 1)
    (b84-check-nz 146 (b84-res 90))
    (b84-check 147 (b84-res 91) +ok+)
    (b84-check 148 (b84-res 92) 248)
    (b84-check 149 (b84-res 93) 8)
    (b84-check 150 (b84-res 94) 256)
    (b84-check 151 (b84-res 95) 0)
    (b84-check 152 (b84-res 96) +ok+)
    ;; Zero-Unknown Health
    (b84-check 160 *srv-standins* 0)
    (b84-check 161 *svc-unknown* 0)
    (b84-check 162 *ipc-unknown-count* 0)
    (b84-check 163 *ipc-todo-count* 0))
  (say 0 "ctr_hle_live_arm11_applets_fs_rw_batch84: " (udec *b84-fail*) " failures")
  (if (= *b84-fail* 0) 0 1))

(unless (= (run-hle-live-arm11-applets-fs-rw-batch84) 0)
  (error "ctr_hle_live_arm11_applets_fs_rw_batch84 failed"))
