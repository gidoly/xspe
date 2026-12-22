;;;; hle_live_arm11_services_batch78.lisp - Live ARM11 Guest Machine Code Driving End-to-End
;;;; 3DS Service IPC (srv:, APT:U, gsp::Gpu, hid:USER, fs:USER, dsp::DSP) + VBlank/GX Events (Batch 78).
;;;;
;;;; Exercises live ARM11 machine code via (ctr-start) + (cpu-run) + VBlank loop across the real
;;;; commercial-game startup sequence using actual SVC instructions (#x17, #x1F, #x20, #x23, #x24,
;;;; #x2D, #x32, #x03) and TLS IPC command buffers (MRC p15, 0, Rd, c13, c0, 3):
;;;;   1. srv: (ConnectToPort -> RegisterClient -> GetServiceHandle for APT:U, gsp::Gpu, hid:USER,
;;;;      fs:USER, dsp::DSP).
;;;;   2. APT:U (GetLockHandle, Initialize, Enable, ReceiveParameter wakeup signal, InquireNotification).
;;;;   3. gsp::Gpu (AcquireRight, RegisterInterruptRelayQueue, MapMemoryBlock, SetLcdForceBlack,
;;;;      GX SetMemoryFill into VRAM + RequestDma into FCRAM, TriggerCmdReqQueue, WaitSynchronization1
;;;;      on GX completion + live VBlank PDC0/PDC1 interrupt delivery).
;;;;   4. hid:USER (GetIPCHandles, MapMemoryBlock RO, live pad state & button bitmask after host
;;;;      button injection at VBlank, pad1 event signaled).
;;;;   5. fs:USER (Initialize, OpenArchive/CloseArchive SDMC, OpenFileDirectly on Mii NCCH RomFS,
;;;;      GetSize, Read into ARM11-side mapped buffer, Close).
;;;;   6. dsp::DSP (LoadComponent, RegisterInterruptEvents, GetSemaphoreEventHandle, UnloadComponent).
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b78-pc* *b78-fail*))
(defparameter *b78-pc* 0)
(defparameter *b78-fail* 0)

(defconstant +b78-code-base+    #x00100000)
(defconstant +b78-state+        #x08000000)
(defconstant +b78-res-base+     #x08000100)
(defconstant +b78-str-srv+      #x08000400)
(defconstant +b78-apt-recv+     #x08000440)
(defconstant +b78-fs-arpath+    #x08000480)
(defconstant +b78-fs-fpath+     #x080004A0)
(defconstant +b78-fs-buf+       #x08000500)
(defconstant +b78-dsp-buf+      #x08000600)
(defconstant +b78-stacks-base+  #x0801C000)

(defconstant +b78-gsp-shm+      #x10000000)
(defconstant +b78-hid-shm+      #x10004000)
(defconstant +b78-vram-fill+    #x1F000000)
(defconstant +b78-fcram-dma+    #x30000000)

;;; ---- State Offsets (relative to R10 = +b78-state+) ---------------------------------------------
;;   +0x04: hSrv        +0x08: hApt        +0x0C: hGsp        +0x10: hHid
;;   +0x14: hFs         +0x18: hDsp        +0x1C: hAptLock    +0x20: hAptNotif
;;   +0x24: hAptParam   +0x28: hGspEv      +0x2C: hGspShm     +0x30: hHidShm
;;   +0x34: hHidPad1    +0x38: hHidPad2    +0x3C: hHidAccel   +0x40: hHidGyro
;;   +0x44: hHidDbg     +0x48: arLo        +0x4C: arHi        +0x50: hFile
;;   +0x54: hDspEv      +0x58: hDspSem

;;; ---- ARM11 (ARMv6) Machine-Code Emitter Helpers ------------------------------------------------

(defun b78-org (addr)
  (declare (type u32 addr))
  (setq *b78-pc* addr)
  nil)

(defun b78-emit (w)
  (declare (type u32 w))
  (wr32 *b78-pc* w)
  (setq *b78-pc* (+ *b78-pc* 4))
  nil)

(defun b78-mov-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b78-emit (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF))))

(defun b78-mvn-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b78-emit (logior #xE3E00000 (ash rd 12) (logand imm8 #xFF))))

(defun b78-orr-imm (rd rn imm8 rot4)
  (declare (type u32 rd rn imm8 rot4))
  (b78-emit (logior #xE3800000 (ash rn 16) (ash rd 12) (ash (logand rot4 #xF) 8) (logand imm8 #xFF))))

(defun b78-mov32 (rd val)
  (declare (type u32 rd val))
  (b78-mov-imm rd (logand val #xFF))
  (let ((b1 (logand (ash val -8) #xFF))
        (b2 (logand (ash val -16) #xFF))
        (b3 (logand (ash val -24) #xFF)))
    (declare (type u32 b1 b2 b3))
    (unless (= b1 0) (b78-orr-imm rd rd b1 12))
    (unless (= b2 0) (b78-orr-imm rd rd b2 8))
    (unless (= b3 0) (b78-orr-imm rd rd b3 4)))
  nil)

(defun b78-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (b78-emit (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b78-str (rd rn off)
  (declare (type u32 rd rn off))
  (b78-emit (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b78-mrc-tls (rd)
  "MRC p15, 0, Rd, c13, c0, 3 (read TPIDRURO = TLS base)"
  (declare (type u32 rd))
  (b78-emit (logior #xEE1D0F70 (ash rd 12))))

(defun b78-svc (n)
  (declare (type u32 n))
  (b78-emit (logior #xEF000000 (logand n #xFF))))

(defun b78-save-res (slot reg)
  "Store REG into results[SLOT] at +b78-res-base+ + SLOT*4."
  (declare (type u32 slot reg))
  (b78-str reg 10 (+ #x100 (* slot 4)))
  nil)

(defun b78-cb-wr (word val)
  "Write immediate VAL into TLS command buffer word WORD (R12 = TLS base); clobbers R0."
  (declare (type u32 word val))
  (b78-mov32 0 val)
  (b78-str 0 12 (+ #x80 (* word 4)))
  nil)

(defun b78-send-sync (state-off)
  "SendSyncRequest on handle at [R10 + state-off]."
  (declare (type u32 state-off))
  (b78-ldr 0 10 state-off)
  (b78-svc #x32)
  nil)

(defun b78-get-service (w0 w1 len dst-off res-rc-slot res-h-slot)
  "Call srv:GetServiceHandle(w0, w1, len, 0), save reply rc & moved session handle."
  (declare (type u32 w0 w1 len dst-off res-rc-slot res-h-slot))
  (b78-cb-wr 0 #x00050100)
  (b78-cb-wr 1 w0)
  (b78-cb-wr 2 w1)
  (b78-cb-wr 3 len)
  (b78-cb-wr 4 0)
  (b78-send-sync #x04)
  (b78-ldr 1 12 #x84)
  (b78-save-res res-rc-slot 1)
  (b78-ldr 1 12 #x8C)
  (b78-str 1 10 dst-off)
  (b78-save-res res-h-slot 1)
  nil)

(defun b78-close-state-handle (state-off)
  "CloseHandle([R10 + state-off])."
  (declare (type u32 state-off))
  (b78-ldr 0 10 state-off)
  (b78-svc #x23)
  nil)

;;; ---- Main ARM11 Guest Program ------------------------------------------------------------------

(defun b78-build-main ()
  (b78-org +b78-code-base+)
  ;; R10 = +b78-state+, R12 = TLS base (via CP15 TPIDRURO)
  (b78-mov32 10 +b78-state+)
  (b78-mrc-tls 12)

  ;; === Part 1: srv: ConnectToPort -> RegisterClient -> GetServiceHandle ===
  (b78-mov32 1 +b78-str-srv+)
  (b78-svc #x2D)                        ; ConnectToPort("srv:")
  (b78-save-res 0 0)                    ; +ok+
  (b78-str 1 10 #x04)                   ; hSrv
  (b78-save-res 1 1)
  ;; RegisterClient (#x00010002, PID desc #x20, 0)
  (b78-cb-wr 0 #x00010002)
  (b78-cb-wr 1 #x20)
  (b78-cb-wr 2 0)
  (b78-send-sync #x04)
  (b78-save-res 2 0)                    ; SVC rc = +ok+
  (b78-ldr 1 12 #x84)
  (b78-save-res 3 1)                    ; IPC rc = +ok+
  ;; Open 5 commercial-game services via srv:GetServiceHandle
  (b78-get-service #x3A545041 #x00000055 5 #x08 4 5)   ; "APT:U"
  (b78-get-service #x3A707367 #x7570473A 8 #x0C 6 7)   ; "gsp::Gpu"
  (b78-get-service #x3A646968 #x52455355 8 #x10 8 9)   ; "hid:USER"
  (b78-get-service #x553A7366 #x00524553 7 #x14 10 11) ; "fs:USER"
  (b78-get-service #x3A707364 #x5053443A 8 #x18 12 13) ; "dsp::DSP"

  ;; === Part 2: APT:U Startup Sequence ===
  ;; GetLockHandle (#x00010040, attributes=0) -> lock mutex at TLS+#x94
  (b78-cb-wr 0 #x00010040)
  (b78-cb-wr 1 0)
  (b78-send-sync #x08)
  (b78-ldr 1 12 #x84)
  (b78-save-res 14 1)                   ; +ok+
  (b78-ldr 1 12 #x94)
  (b78-str 1 10 #x1C)                   ; hAptLock
  (b78-save-res 15 1)
  ;; Initialize (#x00020080, appId=#x300, attributes=0) -> notif at TLS+#x8C, param at TLS+#x90
  (b78-cb-wr 0 #x00020080)
  (b78-cb-wr 1 #x300)
  (b78-cb-wr 2 0)
  (b78-send-sync #x08)
  (b78-ldr 1 12 #x84)
  (b78-save-res 16 1)                   ; +ok+
  (b78-ldr 1 12 #x8C)
  (b78-str 1 10 #x20)                   ; hAptNotif
  (b78-save-res 17 1)
  (b78-ldr 1 12 #x90)
  (b78-str 1 10 #x24)                   ; hAptParam
  (b78-save-res 18 1)
  ;; Verify startup Wakeup event (hAptParam) is signaled via WaitSynchronization1(hAptParam, 0)
  (b78-ldr 0 10 #x24)
  (b78-mov-imm 2 0)
  (b78-mov-imm 3 0)
  (b78-svc #x24)
  (b78-save-res 19 0)                   ; +ok+
  ;; Enable (#x00030040, attributes=0)
  (b78-cb-wr 0 #x00030040)
  (b78-cb-wr 1 0)
  (b78-send-sync #x08)
  (b78-ldr 1 12 #x84)
  (b78-save-res 20 1)                   ; +ok+
  ;; Configure TLS static receive buffer 0 for ReceiveParameter: size=32 -> (32<<14)|2 = #x00080002
  (b78-mov32 0 #x00080002)
  (b78-str 0 12 #x180)
  (b78-mov32 0 +b78-apt-recv+)
  (b78-str 0 12 #x184)
  ;; ReceiveParameter (#x000D0080, appId=#x300, bufSize=32) -> signal=1 (Wakeup) at TLS+#x8C
  (b78-cb-wr 0 #x000D0080)
  (b78-cb-wr 1 #x300)
  (b78-cb-wr 2 32)
  (b78-send-sync #x08)
  (b78-ldr 1 12 #x84)
  (b78-save-res 21 1)                   ; +ok+
  (b78-ldr 1 12 #x8C)
  (b78-save-res 22 1)                   ; signal = 1 (Wakeup)
  ;; InquireNotification (#x000B0040, appId=#x300) -> 0 (none)
  (b78-cb-wr 0 #x000B0040)
  (b78-cb-wr 1 #x300)
  (b78-send-sync #x08)
  (b78-ldr 1 12 #x84)
  (b78-save-res 23 1)                   ; +ok+
  (b78-ldr 1 12 #x88)
  (b78-save-res 24 1)                   ; 0

  ;; === Part 3: gsp::Gpu + GX SetMemoryFill & RequestDma ===
  ;; AcquireRight (#x00160042, flags=0, PID desc #x20, 0)
  (b78-cb-wr 0 #x00160042)
  (b78-cb-wr 1 0)
  (b78-cb-wr 2 #x20)
  (b78-cb-wr 3 0)
  (b78-send-sync #x0C)
  (b78-ldr 1 12 #x84)
  (b78-save-res 25 1)                   ; +ok+
  ;; CreateEvent(reset_type=0 one-shot) -> hGspEv
  (b78-mov-imm 1 0)
  (b78-svc #x17)
  (b78-save-res 26 0)                   ; +ok+
  (b78-str 1 10 #x28)                   ; hGspEv
  ;; RegisterInterruptRelayQueue (#x00130042, flags=1, CopyHandle desc=0, hGspEv)
  (b78-cb-wr 0 #x00130042)
  (b78-cb-wr 1 1)
  (b78-cb-wr 2 0)
  (b78-ldr 0 10 #x28)
  (b78-str 0 12 #x8C)
  (b78-send-sync #x0C)
  (b78-ldr 1 12 #x84)
  (b78-save-res 27 1)                   ; +gsp-first-init+ (#x2A07)
  (b78-ldr 1 12 #x88)
  (b78-save-res 28 1)                   ; thread = 0
  (b78-ldr 1 12 #x90)
  (b78-str 1 10 #x2C)                   ; hGspShm
  (b78-save-res 29 1)
  ;; MapMemoryBlock(hGspShm, +b78-gsp-shm+, my=3 RW, other=DONTCARE)
  (b78-ldr 0 10 #x2C)
  (b78-mov32 1 +b78-gsp-shm+)
  (b78-mov-imm 2 3)
  (b78-mov32 3 #x10000000)
  (b78-svc #x1F)
  (b78-save-res 30 0)                   ; +ok+
  ;; SetLcdForceBlack (#x000B0040, on=0)
  (b78-cb-wr 0 #x000B0040)
  (b78-cb-wr 1 0)
  (b78-send-sync #x0C)
  (b78-ldr 1 12 #x84)
  (b78-save-res 31 1)                   ; +ok+
  ;; Enqueue 2 GX commands in mapped GSP shared memory (R5 = +b78-gsp-shm+ + #x800):
  ;;   Cmd 0 (+0x20): SetMemoryFill (id=2) VRAM #x1F000000..#x1F000040 with #x11223344 (32-bit, trigger)
  ;;   Cmd 1 (+0x40): RequestDma (id=0) VRAM #x1F000000 -> FCRAM #x30000000, size #x40
  (b78-mov32 5 (+ +b78-gsp-shm+ #x800))
  (b78-mov-imm 0 2)
  (b78-str 0 5 #x20)                    ; cmd0.id = 2 (SetMemoryFill)
  (b78-mov32 0 +b78-vram-fill+)
  (b78-str 0 5 #x24)                    ; start1 = #x1F000000
  (b78-mov32 0 #x11223344)
  (b78-str 0 5 #x28)                    ; value1 = #x11223344
  (b78-mov32 0 (+ +b78-vram-fill+ #x40))
  (b78-str 0 5 #x2C)                    ; end1 = #x1F000040
  (b78-mov-imm 0 0)
  (b78-str 0 5 #x30)                    ; start2 = 0
  (b78-str 0 5 #x34)                    ; value2 = 0
  (b78-str 0 5 #x38)                    ; end2 = 0
  (b78-mov32 0 #x00000201)
  (b78-str 0 5 #x3C)                    ; control = trigger(bit 0) | 32-bit(bit 9)
  ;; Cmd 1 (+0x40): RequestDma (id=0)
  (b78-mov-imm 0 0)
  (b78-str 0 5 #x40)                    ; cmd1.id = 0 (RequestDma)
  (b78-mov32 0 +b78-vram-fill+)
  (b78-str 0 5 #x44)                    ; src = #x1F000000
  (b78-mov32 0 +b78-fcram-dma+)
  (b78-str 0 5 #x48)                    ; dst = #x30000000
  (b78-mov-imm 0 #x40)
  (b78-str 0 5 #x4C)                    ; size = #x40
  ;; Commit queue header: index=0, pending=2, status=0, stop=0
  (b78-mov32 0 #x00000200)
  (b78-str 0 5 0)
  ;; TriggerCmdReqQueue (#x000C0000)
  (b78-cb-wr 0 #x000C0000)
  (b78-send-sync #x0C)
  (b78-ldr 1 12 #x84)
  (b78-save-res 32 1)                   ; +ok+
  ;; WaitSynchronization1(hGspEv, infinite) -> returns immediately (GX raised PSC0 + DMA)
  (b78-ldr 0 10 #x28)
  (b78-mvn-imm 2 0)
  (b78-mvn-imm 3 0)
  (b78-svc #x24)
  (b78-save-res 33 0)                   ; +ok+
  ;; Inspect GSP interrupt queue at +b78-gsp-shm+ (R6)
  (b78-mov32 6 +b78-gsp-shm+)
  (b78-ldr 0 6 0)
  (b78-save-res 34 0)                   ; #x00000200 (index=0, count=2)
  (b78-ldr 0 6 #x0C)
  (b78-save-res 35 0)                   ; #x00000600 (PSC0=0, DMA=6)
  ;; Consume GX interrupts before waiting for VBlank
  (b78-mov-imm 0 0)
  (b78-str 0 6 0)
  (b78-str 0 6 #x0C)
  ;; Verify filled VRAM and DMA-copied FCRAM words directly from ARM11
  (b78-mov32 4 +b78-vram-fill+)
  (b78-ldr 0 4 0)
  (b78-save-res 36 0)                   ; #x11223344
  (b78-mov32 4 +b78-fcram-dma+)
  (b78-ldr 0 4 0)
  (b78-save-res 37 0)                   ; #x11223344
  (b78-ldr 0 4 #x3C)
  (b78-save-res 38 0)                   ; #x11223344

  ;; === Part 4: hid:USER + Live VBlank Event Delivery ===
  ;; GetIPCHandles (#x000A0000) -> shm at TLS+#x8C, pad1..dbg at TLS+#x90..#xA0
  (b78-cb-wr 0 #x000A0000)
  (b78-send-sync #x10)
  (b78-ldr 1 12 #x84)
  (b78-save-res 39 1)                   ; +ok+
  (b78-ldr 1 12 #x8C)
  (b78-str 1 10 #x30)                   ; hHidShm
  (b78-save-res 40 1)
  (b78-ldr 1 12 #x90)
  (b78-str 1 10 #x34)                   ; hHidPad1
  (b78-save-res 41 1)
  (b78-ldr 1 12 #x94)
  (b78-str 1 10 #x38)                   ; hHidPad2
  (b78-ldr 1 12 #x98)
  (b78-str 1 10 #x3C)                   ; hHidAccel
  (b78-ldr 1 12 #x9C)
  (b78-str 1 10 #x40)                   ; hHidGyro
  (b78-ldr 1 12 #xA0)
  (b78-str 1 10 #x44)                   ; hHidDbg
  ;; MapMemoryBlock(hHidShm, +b78-hid-shm+, my=1 RO, other=DONTCARE)
  (b78-ldr 0 10 #x30)
  (b78-mov32 1 +b78-hid-shm+)
  (b78-mov-imm 2 1)
  (b78-mov32 3 #x10000000)
  (b78-svc #x1F)
  (b78-save-res 42 0)                   ; +ok+
  ;; Block on WaitSynchronization1(hGspEv, infinite) until host VBlank delivers PDC0/PDC1 + HID sample
  (b78-ldr 0 10 #x28)
  (b78-mvn-imm 2 0)
  (b78-mvn-imm 3 0)
  (b78-svc #x24)
  (b78-save-res 43 0)                   ; +ok+
  ;; Verify VBlank interrupts PDC0(2) and PDC1(3) in GSP shared memory
  (b78-ldr 0 6 0)
  (b78-save-res 44 0)                   ; #x00000200 (count=2)
  (b78-ldr 0 6 #x0C)
  (b78-save-res 45 0)                   ; #x00000302 (PDC0=2, PDC1=3)
  ;; Verify HID pad1 event was signaled by VBlank hid-sample
  (b78-ldr 0 10 #x34)
  (b78-mov-imm 2 0)
  (b78-mov-imm 3 0)
  (b78-svc #x24)
  (b78-save-res 46 0)                   ; +ok+
  ;; Read live HID pad state & entry 0 from mapped HID shared memory (+b78-hid-shm+)
  (b78-mov32 7 +b78-hid-shm+)
  (b78-ldr 0 7 #x1C)
  (b78-save-res 47 0)                   ; current pad state = #x00000519
  (b78-ldr 0 7 #x28)
  (b78-save-res 48 0)                   ; entry 0 held = #x00000519
  (b78-ldr 0 7 #x2C)
  (b78-save-res 49 0)                   ; entry 0 pressed = #x00000519
  (b78-ldr 0 7 #x30)
  (b78-save-res 50 0)                   ; entry 0 released = 0

  ;; === Part 5: fs:USER (Initialize, OpenArchive SDMC, OpenFileDirectly RomFS, GetSize, Read, Close) ===
  ;; Initialize (#x08010002, PID desc #x20, 0)
  (b78-cb-wr 0 #x08010002)
  (b78-cb-wr 1 #x20)
  (b78-cb-wr 2 0)
  (b78-send-sync #x14)
  (b78-ldr 1 12 #x84)
  (b78-save-res 51 1)                   ; +ok+
  ;; OpenArchive (#x080C00C2): SDMC (id=9, empty path type=1, size=0)
  (b78-cb-wr 0 #x080C00C2)
  (b78-cb-wr 1 9)
  (b78-cb-wr 2 1)
  (b78-cb-wr 3 0)
  (b78-cb-wr 4 2)
  (b78-cb-wr 5 0)
  (b78-send-sync #x14)
  (b78-ldr 1 12 #x84)
  (b78-save-res 52 1)                   ; +ok+
  (b78-ldr 1 12 #x88)
  (b78-str 1 10 #x48)                   ; arLo
  (b78-save-res 53 1)
  (b78-ldr 1 12 #x8C)
  (b78-str 1 10 #x4C)                   ; arHi
  ;; CloseArchive (#x080E0080)
  (b78-cb-wr 0 #x080E0080)
  (b78-ldr 0 10 #x48)
  (b78-str 0 12 #x84)
  (b78-ldr 0 10 #x4C)
  (b78-str 0 12 #x88)
  (b78-send-sync #x14)
  (b78-ldr 1 12 #x84)
  (b78-save-res 54 1)                   ; +ok+
  ;; OpenFileDirectly (#x08030204): NCCH archive (#x2345678A) for Mii data RomFS (+mii-archive+)
  (b78-cb-wr 0 #x08030204)
  (b78-cb-wr 1 0)                       ; transaction = 0
  (b78-cb-wr 2 +ncch-archive+)          ; archive ID = #x2345678A
  (b78-cb-wr 3 2)                       ; archive path type = 2 (binary)
  (b78-cb-wr 4 16)                      ; archive path size = 16
  (b78-cb-wr 5 2)                       ; file path type = 2 (binary)
  (b78-cb-wr 6 20)                      ; file path size = 20
  (b78-cb-wr 7 1)                       ; flags = 1 (read)
  (b78-cb-wr 8 0)                       ; attributes = 0
  (b78-cb-wr 9 #x00040802)              ; static buf 2 desc (size=16)
  (b78-cb-wr 10 +b78-fs-arpath+)        ; archive path addr
  (b78-cb-wr 11 #x00050002)             ; static buf 0 desc (size=20)
  (b78-cb-wr 12 +b78-fs-fpath+)         ; file path addr
  (b78-send-sync #x14)
  (b78-ldr 1 12 #x84)
  (b78-save-res 55 1)                   ; +ok+
  (b78-ldr 1 12 #x8C)
  (b78-str 1 10 #x50)                   ; hFile
  (b78-save-res 56 1)
  ;; file:GetSize (#x08040000)
  (b78-cb-wr 0 #x08040000)
  (b78-send-sync #x50)
  (b78-ldr 1 12 #x84)
  (b78-save-res 57 1)                   ; +ok+
  (b78-ldr 1 12 #x88)
  (b78-save-res 58 1)                   ; size_lo
  ;; file:Read (#x080200C2, offset=0, size=16, mapped buf writable at +b78-fs-buf+)
  (b78-cb-wr 0 #x080200C2)
  (b78-cb-wr 1 0)                       ; off_lo = 0
  (b78-cb-wr 2 0)                       ; off_hi = 0
  (b78-cb-wr 3 16)                      ; size = 16
  (b78-cb-wr 4 #x0000010C)              ; mapped buf writable (16<<4 | #xC)
  (b78-cb-wr 5 +b78-fs-buf+)            ; ARM11 mapped buffer
  (b78-send-sync #x50)
  (b78-ldr 1 12 #x84)
  (b78-save-res 59 1)                   ; +ok+
  (b78-ldr 1 12 #x88)
  (b78-save-res 60 1)                   ; bytes read = 16
  ;; Read 4 RomFS header words from +b78-fs-buf+
  (b78-mov32 4 +b78-fs-buf+)
  (b78-ldr 0 4 0)
  (b78-save-res 61 0)                   ; #x00000028 (RomFS header size)
  (b78-ldr 0 4 4)
  (b78-save-res 62 0)                   ; #x00000028 (dirhash offset)
  (b78-ldr 0 4 8)
  (b78-save-res 63 0)                   ; #x0000000C (dirhash size = 12)
  (b78-ldr 0 4 12)
  (b78-save-res 64 0)                   ; #x00000034 (dirmeta offset)
  ;; file:Close (#x08080000) + CloseHandle(hFile)
  (b78-cb-wr 0 #x08080000)
  (b78-send-sync #x50)
  (b78-ldr 1 12 #x84)
  (b78-save-res 65 1)                   ; +ok+
  (b78-close-state-handle #x50)
  (b78-save-res 66 0)                   ; +ok+

  ;; === Part 6: dsp::DSP (LoadComponent, RegisterInterruptEvents, GetSemaphoreHandle, Unload) ===
  ;; LoadComponent (#x001100C2, size=#x300, prog=#xFF, data=#xFF, mapped buf readable at +b78-dsp-buf+)
  (b78-cb-wr 0 #x001100C2)
  (b78-cb-wr 1 #x300)
  (b78-cb-wr 2 #xFF)
  (b78-cb-wr 3 #xFF)
  (b78-cb-wr 4 #x0000300A)              ; mapped buf readable (#x300<<4 | #xA)
  (b78-cb-wr 5 +b78-dsp-buf+)
  (b78-send-sync #x18)
  (b78-ldr 1 12 #x84)
  (b78-save-res 67 1)                   ; +ok+
  (b78-ldr 1 12 #x88)
  (b78-save-res 68 1)                   ; loaded = 1
  ;; CreateEvent(0) -> hDspEv, RegisterInterruptEvents(type=2 pipe, pipe=2 audio, hDspEv)
  (b78-mov-imm 1 0)
  (b78-svc #x17)
  (b78-str 1 10 #x54)                   ; hDspEv
  (b78-cb-wr 0 #x00150082)
  (b78-cb-wr 1 2)
  (b78-cb-wr 2 2)
  (b78-cb-wr 3 0)
  (b78-ldr 0 10 #x54)
  (b78-str 0 12 #x90)
  (b78-send-sync #x18)
  (b78-ldr 1 12 #x84)
  (b78-save-res 69 1)                   ; +ok+
  ;; GetSemaphoreEventHandle (#x00160000) -> handle at TLS+#x8C
  (b78-cb-wr 0 #x00160000)
  (b78-send-sync #x18)
  (b78-ldr 1 12 #x84)
  (b78-save-res 70 1)                   ; +ok+
  (b78-ldr 1 12 #x8C)
  (b78-str 1 10 #x58)                   ; hDspSem
  (b78-save-res 71 1)
  ;; Unregister interrupt event (h=0)
  (b78-cb-wr 0 #x00150082)
  (b78-cb-wr 1 2)
  (b78-cb-wr 2 2)
  (b78-cb-wr 3 0)
  (b78-cb-wr 4 0)
  (b78-send-sync #x18)
  (b78-ldr 1 12 #x84)
  (b78-save-res 72 1)                   ; +ok+
  ;; UnloadComponent (#x00120000)
  (b78-cb-wr 0 #x00120000)
  (b78-send-sync #x18)
  (b78-ldr 1 12 #x84)
  (b78-save-res 73 1)                   ; +ok+

  ;; === Part 7: Clean Unmap, Handle Teardown & ExitProcess ===
  (b78-ldr 0 10 #x2C)
  (b78-mov32 1 +b78-gsp-shm+)
  (b78-svc #x20)                        ; UnmapMemoryBlock(hGspShm)
  (b78-save-res 74 0)                   ; +ok+
  (b78-ldr 0 10 #x30)
  (b78-mov32 1 +b78-hid-shm+)
  (b78-svc #x20)                        ; UnmapMemoryBlock(hHidShm)
  (b78-save-res 75 0)                   ; +ok+
  (b78-close-state-handle #x58)
  (b78-close-state-handle #x54)
  (b78-close-state-handle #x44)
  (b78-close-state-handle #x40)
  (b78-close-state-handle #x3C)
  (b78-close-state-handle #x38)
  (b78-close-state-handle #x34)
  (b78-close-state-handle #x30)
  (b78-close-state-handle #x2C)
  (b78-close-state-handle #x28)
  (b78-close-state-handle #x24)
  (b78-close-state-handle #x20)
  (b78-close-state-handle #x1C)
  (b78-close-state-handle #x18)
  (b78-close-state-handle #x14)
  (b78-close-state-handle #x10)
  (b78-close-state-handle #x0C)
  (b78-close-state-handle #x08)
  (b78-close-state-handle #x04)

  (b78-svc #x03)                        ; ExitProcess
  nil)

;;; ---- Verification & Entry Point ----------------------------------------------------------------

(defun b78-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b78-fail* (+ *b78-fail* 1)))
  nil)

(defun b78-check-nz (code got)
  (declare (type u32 code got))
  (when (= got 0)
    (say 0 "FAIL #" (udec code) ": expected non-zero, got 0")
    (setq *b78-fail* (+ *b78-fail* 1)))
  nil)

(defun b78-res (slot)
  (declare (type u32 slot))
  (rd32 (+ +b78-res-base+ (* slot 4))))

(defun run-hle-live-arm11-services-batch78 ()
  (setq *b78-fail* 0 *fmt-verbose* 0 *main-prio* #x30)
  (stage-reset)
  (lib:ref-hid-reset)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  ;; Map code, state, stacks, TLS, shared page, VRAM, and linear FCRAM (leave +b78-gsp-shm+ & +b78-hid-shm+ free)
  (ctr-map +b78-code-base+ #x10000 +ms-static+ (logior +perm-r+ +perm-x+))
  (ctr-map +b78-state+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +b78-stacks-base+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +shared-page+ #x1000 +ms-static+ +perm-r+)
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (ctr-map +b78-vram-fill+ #x10000 +ms-static+ (logior +perm-r+ +perm-w+))
  (ctr-map +b78-fcram-dma+ #x10000 +ms-continuous+ (logior +perm-r+ +perm-w+))
  (host-mem-zero +b78-state+ #x4000)
  (host-mem-zero +b78-vram-fill+ #x100)
  (host-mem-zero +b78-fcram-dma+ #x100)
  ;; Populate "srv:\0"
  (wr32 +b78-str-srv+ #x3A767273)
  (wr8 (+ +b78-str-srv+ 4) 0)
  ;; Populate NCCH archive path (16 bytes: +mii-archive+ = #x0004009B00010202, media=0, pad=0)
  (wr32 +b78-fs-arpath+ #x00010202)
  (wr32 (+ +b78-fs-arpath+ 4) #x0004009B)
  ;; Populate minimal DSP1 CDC header at +b78-dsp-buf+
  (wr32 (+ +b78-dsp-buf+ #x100) #x31505344) ; "DSP1"
  (wr32 (+ +b78-dsp-buf+ #x104) #x300)
  ;; Emit live ARM11 program & start CPU
  (b78-build-main)
  (ctr-start +b78-code-base+ #x0801F000)
  ;; Run live ARM11 + VBlank frame loop (max 5 frames)
  (let ((rc +cpu-go+) (frames 0))
    (declare (type u32 rc frames))
    (loop while (and (= *cpu-stopped* 0) (< frames 5))
          do (setq rc (cpu-run *next-vblank*))
             (when (= rc +cpu-go+)
               (setq frames (+ frames 1))
               ;; Inject 3DS A(east=13) + START(3) + RIGHT(5) + R(r1=11) + X(north=12) = #x3828 -> 3DS #x0519
               (when (= frames 1)
                 (lib:ref-hid-set 0 #x3828))
               (setq *vblanks* (+ *vblanks* 1)
                     *next-vblank* (+ *next-vblank* +frame-ticks+))
               (hle-vblank)
               (ctr-gpu-vblank)))
    ;; Execution health
    (b78-check 1 rc +cpu-stop+)
    (b78-check 2 *cpu-faulted* 0)
    (b78-check 3 (wrap 32 *exit-code*) 0)
    (b78-check 4 frames 1)
    (b78-check 5 *vblanks* 1)
    ;; Part 1: srv:
    (b78-check 10 (b78-res 0) +ok+)
    (b78-check-nz 11 (b78-res 1))
    (b78-check 12 (b78-res 2) +ok+)
    (b78-check 13 (b78-res 3) +ok+)
    (b78-check 14 (b78-res 4) +ok+)
    (b78-check-nz 15 (b78-res 5))
    (b78-check 16 (b78-res 6) +ok+)
    (b78-check-nz 17 (b78-res 7))
    (b78-check 18 (b78-res 8) +ok+)
    (b78-check-nz 19 (b78-res 9))
    (b78-check 20 (b78-res 10) +ok+)
    (b78-check-nz 21 (b78-res 11))
    (b78-check 22 (b78-res 12) +ok+)
    (b78-check-nz 23 (b78-res 13))
    ;; Part 2: APT:U
    (b78-check 30 (b78-res 14) +ok+)
    (b78-check-nz 31 (b78-res 15))
    (b78-check 32 (b78-res 16) +ok+)
    (b78-check-nz 33 (b78-res 17))
    (b78-check-nz 34 (b78-res 18))
    (b78-check 35 (b78-res 19) +ok+)
    (b78-check 36 (b78-res 20) +ok+)
    (b78-check 37 (b78-res 21) +ok+)
    (b78-check 38 (b78-res 22) 1)
    (b78-check 39 (b78-res 23) +ok+)
    (b78-check 40 (b78-res 24) 0)
    ;; Part 3: gsp::Gpu + GX SetMemoryFill & RequestDma
    (b78-check 45 (b78-res 25) +ok+)
    (b78-check 46 (b78-res 26) +ok+)
    (b78-check 47 (b78-res 27) +gsp-first-init+)
    (b78-check 48 (b78-res 28) 0)
    (b78-check-nz 49 (b78-res 29))
    (b78-check 50 (b78-res 30) +ok+)
    (b78-check 51 (b78-res 31) +ok+)
    (b78-check 52 (b78-res 32) +ok+)
    (b78-check 53 (b78-res 33) +ok+)
    (b78-check 54 (b78-res 34) #x00000200)
    (b78-check 55 (b78-res 35) #x00000600)
    (b78-check 56 (b78-res 36) #x11223344)
    (b78-check 57 (b78-res 37) #x11223344)
    (b78-check 58 (b78-res 38) #x11223344)
    (b78-check 59 *gsp-gx* 2)
    (b78-check 60 *gsp-dma* 1)
    (b78-check 61 sys.ctr::*gx-fills* 1)
    ;; Part 4: hid:USER + VBlank Event Delivery
    (b78-check 65 (b78-res 39) +ok+)
    (b78-check-nz 66 (b78-res 40))
    (b78-check-nz 67 (b78-res 41))
    (b78-check 68 (b78-res 42) +ok+)
    (b78-check 69 (b78-res 43) +ok+)
    (b78-check 70 (b78-res 44) #x00000200)
    (b78-check 71 (b78-res 45) #x00000302)
    (b78-check 72 (b78-res 46) +ok+)
    (b78-check 73 (b78-res 47) #x00000519)
    (b78-check 74 (b78-res 48) #x00000519)
    (b78-check 75 (b78-res 49) #x00000519)
    (b78-check 76 (b78-res 50) 0)
    (b78-check 77 *hid-samples* 1)
    ;; Part 5: fs:USER
    (b78-check 80 (b78-res 51) +ok+)
    (b78-check 81 (b78-res 52) +ok+)
    (b78-check-nz 82 (b78-res 53))
    (b78-check 83 (b78-res 54) +ok+)
    (b78-check 84 (b78-res 55) +ok+)
    (b78-check-nz 85 (b78-res 56))
    (b78-check 86 (b78-res 57) +ok+)
    (b78-check-nz 87 (b78-res 58))
    (b78-check 88 (b78-res 58) *mii-rom-size*)
    (b78-check 89 (b78-res 59) +ok+)
    (b78-check 90 (b78-res 60) 16)
    (b78-check 91 (b78-res 61) #x00000028)
    (b78-check 92 (b78-res 62) #x00000028)
    (b78-check 93 (b78-res 63) #x0000000C)
    (b78-check 94 (b78-res 64) #x00000034)
    (b78-check 95 (b78-res 65) +ok+)
    (b78-check 96 (b78-res 66) +ok+)
    (b78-check 97 *fs-opens* 1)
    (b78-check 98 *fs-reads* 1)
    ;; Part 6: dsp::DSP
    (b78-check 100 (b78-res 67) +ok+)
    (b78-check 101 (b78-res 68) 1)
    (b78-check 102 (b78-res 69) +ok+)
    (b78-check 103 (b78-res 70) +ok+)
    (b78-check-nz 104 (b78-res 71))
    (b78-check 105 (b78-res 72) +ok+)
    (b78-check 106 (b78-res 73) +ok+)
    ;; Part 7: Unmap & Zero-Unknown Health
    (b78-check 110 (b78-res 74) +ok+)
    (b78-check 111 (b78-res 75) +ok+)
    (b78-check 120 *srv-standins* 0)
    (b78-check 121 *svc-unknown* 0)
    (b78-check 122 *ipc-unknown-count* 0)
    (b78-check 123 *ipc-todo-count* 0))
  (say 0 "ctr_hle_live_arm11_services_batch78: " (udec *b78-fail*) " failures")
  (if (= *b78-fail* 0) 0 1))

(unless (= (run-hle-live-arm11-services-batch78) 0)
  (error "ctr_hle_live_arm11_services_batch78 failed"))
