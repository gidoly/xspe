;;;; hle_live_arm11_ps_aux_vfp_thumb_batch83.lisp - Live ARM11 Guest Machine Code Driving
;;;; VFPv2 Single/Double-Precision FP + ARM<->Thumb-1 Interworking (BLX/BX) +
;;;; Remaining 3DS Services (ps:ps, news:u, act:u, qtm:u, dlp:SRVR, nim:s, mcu::HWC,
;;;; ns:s, err:f) (Batch 83).
;;;;
;;;; Exercises live ARM11 machine code via (ctr-start) + (cpu-run) using real ARMv6/Thumb-1/VFPv2
;;;; instructions and real ARMv6 SVCs (#x23 CloseHandle, #x2D ConnectToPort, #x32 SendSyncRequest,
;;;; #x03 ExitProcess) + TLS IPC command buffers (MRC p15, c13, c0, 3):
;;;;   1. Live ARM11 ARM<->Thumb-1 Interworking & VFPv2:
;;;;      - BLX Rm (addr | 1) into a Thumb-1 subroutine computing an integer checksum loop and
;;;;        returning via Thumb-1 BX LR back to ARM mode.
;;;;      - VFPv2 single-precision FMSR/FMRS/FADDS/FMULS/FMACS/FSQRTS (exact IEEE-754 f32).
;;;;      - VFPv2 double-precision FMDRR/FMRRD/FADDD/FMULD (exact IEEE-754 f64, non-zero lo & hi).
;;;;   2. srv: ConnectToPort -> RegisterClient -> GetServiceHandle for 8 services:
;;;;      ps:ps, news:u, act:u, qtm:u, dlp:SRVR, nim:s, mcu::HWC, ns:s.
;;;;   3. ps:ps: GetDeviceId, GetLocalFriendCodeSeed, SeedRng, GenerateRandomBytes,
;;;;      EncryptDecryptAes round-trip (encrypt -> verify cipher != plain -> decrypt == plain).
;;;;   4. news:u: GetTotalNotifications (0), AddNotification, GetTotalNotifications (1),
;;;;      GetNotificationHeader readback.
;;;;   5. act:u: Initialize, GetAccountCount (1), GetAccountDataBlock (PersistentId),
;;;;      IsNetworkAccount (0).
;;;;   6. qtm:u: IsInitialized (1), CalibrateBarrier, SetBarrierPosition (42),
;;;;      GetBarrierPosition (42), GetHeadtrackingInfo (default distance 350.0f).
;;;;   7. dlp:SRVR: IsChild (0), Initialize, GetServerState (1), StartAccepting, GetServerState (2),
;;;;      AcceptClient, GetClientState (2), Finalize, GetServerState (0).
;;;;   8. nim:s: Initialize, CheckSysUpdateAvailable (0), StartDownload, GetProgress,
;;;;      CancelDownload, GetTitleDownloadState (3).
;;;;   9. mcu::HWC: GetFwVerHigh (3), GetBatteryLevel (100), SetSoundVolume (48),
;;;;      GetSoundVolume (48), ReadRegister (#x09..#x0A).
;;;;  10. ns:s: LaunchTitle (pid #x21), CardUpdateInitialize, CardUpdateShutdown,
;;;;      TerminateApplication.
;;;;  11. err:f: direct ConnectToPort("err:f") -> SetUserString("B83ERR") -> CloseHandle.
;;;;  12. Clean CloseHandle for all opened handles + ExitProcess.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b83-pc* *b83-fail*))
(defparameter *b83-pc* 0)
(defparameter *b83-fail* 0)

(defconstant +b83-code-base+    #x00100000)
(defconstant +b83-thumb-fn+     #x00108000)
(defconstant +b83-state+        #x08000000)
(defconstant +b83-res-base+     #x08000100)
(defconstant +b83-str-srv+      #x08000400)
(defconstant +b83-str-err+      #x08000410)
(defconstant +b83-ps-rand+      #x08000440)
(defconstant +b83-ps-plain+     #x08000460)
(defconstant +b83-ps-cipher+    #x08000480)
(defconstant +b83-ps-dec+       #x080004A0)
(defconstant +b83-news-hdr+     #x08000500)
(defconstant +b83-news-msg+     #x08000540)
(defconstant +b83-news-out+     #x08000580)
(defconstant +b83-act-out+      #x08000600)
(defconstant +b83-mcu-buf+      #x08000640)
(defconstant +b83-err-str+      #x08000680)
(defconstant +b83-stacks-base+  #x0801C000)

;;; ---- State Offsets (relative to R10 = +b83-state+) ---------------------------------------------
;;   +0x04: hSrv        +0x08: hPs         +0x0C: hNews       +0x10: hAct
;;   +0x14: hQtm        +0x18: hDlp        +0x1C: hNim        +0x20: hMcu
;;   +0x24: hNs         +0x28: hErr

;;; ---- ARM11 (ARMv6 / Thumb-1 / VFPv2) Machine-Code Emitter Helpers ------------------------------

(defun b83-org (addr)
  (declare (type u32 addr))
  (setq *b83-pc* addr)
  nil)

(defun b83-emit (w)
  (declare (type u32 w))
  (wr32 *b83-pc* w)
  (setq *b83-pc* (+ *b83-pc* 4))
  nil)

(defun b83-emit16 (h)
  (declare (type u32 h))
  (wr16 *b83-pc* (logand h #xFFFF))
  (setq *b83-pc* (+ *b83-pc* 2))
  nil)

(defun b83-mov-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b83-emit (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF))))

(defun b83-orr-imm (rd rn imm8 rot4)
  (declare (type u32 rd rn imm8 rot4))
  (b83-emit (logior #xE3800000 (ash rn 16) (ash rd 12) (ash (logand rot4 #xF) 8) (logand imm8 #xFF))))

(defun b83-mov32 (rd val)
  (declare (type u32 rd val))
  (b83-mov-imm rd (logand val #xFF))
  (let ((b1 (logand (ash val -8) #xFF))
        (b2 (logand (ash val -16) #xFF))
        (b3 (logand (ash val -24) #xFF)))
    (declare (type u32 b1 b2 b3))
    (unless (= b1 0) (b83-orr-imm rd rd b1 12))
    (unless (= b2 0) (b83-orr-imm rd rd b2 8))
    (unless (= b3 0) (b83-orr-imm rd rd b3 4)))
  nil)

(defun b83-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (b83-emit (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b83-str (rd rn off)
  (declare (type u32 rd rn off))
  (b83-emit (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b83-blx-reg (rm)
  "ARM BLX Rm (interworking call to ARM or Thumb target in Rm)"
  (declare (type u32 rm))
  (b83-emit (logior #xE12FFF30 (logand rm #xF))))

(defun b83-mrc-tls (rd)
  "MRC p15, 0, Rd, c13, c0, 3 (read TPIDRURO = TLS base)"
  (declare (type u32 rd))
  (b83-emit (logior #xEE1D0F70 (ash rd 12))))

(defun b83-svc (n)
  (declare (type u32 n))
  (b83-emit (logior #xEF000000 (logand n #xFF))))

;;; ---- VFPv2 Instruction Emitters ----------------------------------------------------------------

(defun b83-fmsr (sn rt)
  "FMSR Sn, Rt (VMOV Sn, Rt)"
  (declare (type u32 sn rt))
  (b83-emit (logior #xEE000A10
                    (ash (ash sn -1) 16)
                    (ash rt 12)
                    (ash (logand sn 1) 7))))

(defun b83-fmrs (rt sn)
  "FMRS Rt, Sn (VMOV Rt, Sn)"
  (declare (type u32 rt sn))
  (b83-emit (logior #xEE100A10
                    (ash (ash sn -1) 16)
                    (ash rt 12)
                    (ash (logand sn 1) 7))))

(defun b83-fadds (sd sn sm)
  "FADDS Sd, Sn, Sm (VADD.F32)"
  (declare (type u32 sd sn sm))
  (b83-emit (logior #xEE300A00
                    (ash (logand sd 1) 22)
                    (ash (ash sn -1) 16)
                    (ash (ash sd -1) 12)
                    (ash (logand sn 1) 7)
                    (ash (logand sm 1) 5)
                    (ash sm -1))))

(defun b83-fmuls (sd sn sm)
  "FMULS Sd, Sn, Sm (VMUL.F32)"
  (declare (type u32 sd sn sm))
  (b83-emit (logior #xEE200A00
                    (ash (logand sd 1) 22)
                    (ash (ash sn -1) 16)
                    (ash (ash sd -1) 12)
                    (ash (logand sn 1) 7)
                    (ash (logand sm 1) 5)
                    (ash sm -1))))

(defun b83-fmacs (sd sn sm)
  "FMACS Sd, Sn, Sm (VMLA.F32: Sd = Sd + Sn * Sm)"
  (declare (type u32 sd sn sm))
  (b83-emit (logior #xEE000A00
                    (ash (logand sd 1) 22)
                    (ash (ash sn -1) 16)
                    (ash (ash sd -1) 12)
                    (ash (logand sn 1) 7)
                    (ash (logand sm 1) 5)
                    (ash sm -1))))

(defun b83-fsqrts (sd sm)
  "FSQRTS Sd, Sm (VSQRT.F32)"
  (declare (type u32 sd sm))
  (b83-emit (logior #xEEB10AC0
                    (ash (logand sd 1) 22)
                    (ash (ash sd -1) 12)
                    (ash (logand sm 1) 5)
                    (ash sm -1))))

(defun b83-fmdrr (dm rt rt2)
  "FMDRR Dm, Rt, Rt2 (VMOV Dm, Rt, Rt2; D0..D15; Rt=lo, Rt2=hi)"
  (declare (type u32 dm rt rt2))
  (b83-emit (logior #xEC400B10
                    (ash rt2 16)
                    (ash rt 12)
                    (logand dm #xF))))

(defun b83-fmrrd (rt rt2 dm)
  "FMRRD Rt, Rt2, Dm (VMOV Rt, Rt2, Dm; D0..D15; Rt=lo, Rt2=hi)"
  (declare (type u32 rt rt2 dm))
  (b83-emit (logior #xEC500B10
                    (ash rt2 16)
                    (ash rt 12)
                    (logand dm #xF))))

(defun b83-faddd (dd dn dm)
  "FADDD Dd, Dn, Dm (VADD.F64; D0..D15)"
  (declare (type u32 dd dn dm))
  (b83-emit (logior #xEE300B00
                    (ash (logand dn #xF) 16)
                    (ash (logand dd #xF) 12)
                    (logand dm #xF))))

(defun b83-fmuld (dd dn dm)
  "FMULD Dd, Dn, Dm (VMUL.F64; D0..D15)"
  (declare (type u32 dd dn dm))
  (b83-emit (logior #xEE200B00
                    (ash (logand dn #xF) 16)
                    (ash (logand dd #xF) 12)
                    (logand dm #xF))))

;;; ---- IPC & Result Helpers ----------------------------------------------------------------------

(defun b83-save-res (slot reg)
  "Store REG into results[SLOT] at +b83-res-base+ + SLOT*4."
  (declare (type u32 slot reg))
  (b83-str reg 10 (+ #x100 (* slot 4)))
  nil)

(defun b83-cb-wr (word val)
  "Write immediate VAL into TLS command buffer word WORD (R12 = TLS base); clobbers R0."
  (declare (type u32 word val))
  (b83-mov32 0 val)
  (b83-str 0 12 (+ #x80 (* word 4)))
  nil)

(defun b83-send-sync (state-off)
  "SendSyncRequest on handle at [R10 + state-off]."
  (declare (type u32 state-off))
  (b83-ldr 0 10 state-off)
  (b83-svc #x32)
  nil)

(defun b83-get-service (w0 w1 len dst-off res-rc-slot res-h-slot)
  "Call srv:GetServiceHandle(w0, w1, len, 0), save reply rc & moved session handle."
  (declare (type u32 w0 w1 len dst-off res-rc-slot res-h-slot))
  (b83-cb-wr 0 #x00050100)
  (b83-cb-wr 1 w0)
  (b83-cb-wr 2 w1)
  (b83-cb-wr 3 len)
  (b83-cb-wr 4 0)
  (b83-send-sync #x04)
  (b83-ldr 1 12 #x84)
  (b83-save-res res-rc-slot 1)
  (b83-ldr 1 12 #x8C)
  (b83-str 1 10 dst-off)
  (b83-save-res res-h-slot 1)
  nil)

(defun b83-close-state-handle (state-off)
  "CloseHandle([R10 + state-off])."
  (declare (type u32 state-off))
  (b83-ldr 0 10 state-off)
  (b83-svc #x23)
  nil)

;;; ---- Thumb-1 Subroutine (+b83-thumb-fn+) -------------------------------------------------------

(defun b83-build-thumb-fn ()
  "Emit Thumb-1 checksum routine at +b83-thumb-fn+:
   in: R0=base (10), R1=count (8) -> out: R0=checksum (#x000050D4), returns via BX LR."
  (b83-org +b83-thumb-fn+)
  (b83-emit16 #x2200)                   ; +00: MOVS R2, #0
  (b83-emit16 #x1812)                   ; +02: loop: ADDS R2, R2, R0
  (b83-emit16 #x0053)                   ; +04: LSLS R3, R2, #1
  (b83-emit16 #x405A)                   ; +06: EORS R2, R3
  (b83-emit16 #x1CC0)                   ; +08: ADDS R0, R0, #3
  (b83-emit16 #x1E49)                   ; +0A: SUBS R1, R1, #1
  (b83-emit16 #xD1F9)                   ; +0C: BNE loop (-7 halfwords: (+0C+4)-14 = +02)
  (b83-emit16 #x0010)                   ; +0E: LSLS R0, R2, #0 (MOVS R0, R2)
  (b83-emit16 #x4770)                   ; +10: BX LR (return to ARM mode)
  nil)

;;; ---- Main ARM11 Guest Program ------------------------------------------------------------------

(defun b83-build-main ()
  (b83-org +b83-code-base+)
  ;; R10 = +b83-state+, R12 = TLS base (via CP15 TPIDRURO)
  (b83-mov32 10 +b83-state+)
  (b83-mrc-tls 12)

  ;; === Part 1a: Live ARM -> Thumb-1 (BLX) -> ARM (BX LR) Interworking ===
  (b83-mov-imm 0 10)                    ; base = 10
  (b83-mov-imm 1 8)                     ; count = 8
  (b83-mov32 4 (logior +b83-thumb-fn+ 1)) ; bit 0 = 1 -> Thumb state
  (b83-blx-reg 4)                       ; BLX R4 -> Thumb-1 checksum -> BX LR back to ARM
  (b83-save-res 0 0)                    ; #x000050D4

  ;; === Part 1b: Live ARM11 VFPv2 Single & Double Precision ===
  ;; Single-precision: S0=3.5f (#x40600000), S1=2.25f (#x40100000)
  (b83-mov32 0 #x40600000)
  (b83-fmsr 0 0)                        ; S0 = 3.5f
  (b83-mov32 1 #x40100000)
  (b83-fmsr 1 1)                        ; S1 = 2.25f
  (b83-fadds 2 0 1)                     ; S2 = 3.5 + 2.25 = 5.75f (#x40B80000)
  (b83-fmrs 0 2)
  (b83-save-res 1 0)
  (b83-fmuls 3 0 1)                     ; S3 = 3.5 * 2.25 = 7.875f (#x40FC0000)
  (b83-fmrs 0 3)
  (b83-save-res 2 0)
  (b83-mov32 0 #x3F900000)              ; 1.125f
  (b83-fmsr 4 0)                        ; S4 = 1.125f
  (b83-fmacs 4 0 1)                     ; S4 = 1.125 + 3.5 * 2.25 = 9.0f (#x41100000)
  (b83-fmrs 0 4)
  (b83-save-res 3 0)
  (b83-fsqrts 5 4)                      ; S5 = sqrt(9.0) = 3.0f (#x40400000)
  (b83-fmrs 0 5)
  (b83-save-res 4 0)

  ;; Double-precision (D4..D7): D4=1.5 (#x3FF80000_00000000), D5=1.0+2^-33 (#x3FF00000_00080000)
  (b83-mov32 0 #x00000000)
  (b83-mov32 1 #x3FF80000)
  (b83-fmdrr 4 0 1)                     ; D4 = 1.5
  (b83-mov32 0 #x00080000)
  (b83-mov32 1 #x3FF00000)
  (b83-fmdrr 5 0 1)                     ; D5 = 1.0 + 2^-33
  (b83-faddd 6 4 5)                     ; D6 = 2.5 + 2^-33 (#x40040000_00040000)
  (b83-fmrrd 0 1 6)
  (b83-save-res 5 0)                    ; lo = #x00040000
  (b83-save-res 6 1)                    ; hi = #x40040000
  (b83-fmuld 7 4 5)                     ; D7 = 1.5 + 1.5*2^-33 (#x3FF80000_000C0000)
  (b83-fmrrd 0 1 7)
  (b83-save-res 7 0)                    ; lo = #x000C0000
  (b83-save-res 8 1)                    ; hi = #x3FF80000

  ;; === Part 2: srv: ConnectToPort -> RegisterClient -> GetServiceHandle (8 services) ===
  (b83-mov32 1 +b83-str-srv+)
  (b83-svc #x2D)                        ; ConnectToPort("srv:")
  (b83-save-res 10 0)                   ; +ok+
  (b83-str 1 10 #x04)                   ; hSrv
  (b83-save-res 11 1)
  ;; RegisterClient (#x00010002, PID desc #x20, 0)
  (b83-cb-wr 0 #x00010002)
  (b83-cb-wr 1 #x20)
  (b83-cb-wr 2 0)
  (b83-send-sync #x04)
  (b83-save-res 12 0)                   ; SVC rc = +ok+
  (b83-ldr 1 12 #x84)
  (b83-save-res 13 1)                   ; IPC rc = +ok+
  ;; Open ps:ps, news:u, act:u, qtm:u, dlp:SRVR, nim:s, mcu::HWC, ns:s
  (b83-get-service #x703A7370 #x00000073 5 #x08 14 15) ; "ps:ps"
  (b83-get-service #x7377656E #x0000753A 6 #x0C 16 17) ; "news:u"
  (b83-get-service #x3A746361 #x00000075 5 #x10 18 19) ; "act:u"
  (b83-get-service #x3A6D7471 #x00000075 5 #x14 20 21) ; "qtm:u"
  (b83-get-service #x3A706C64 #x52565253 8 #x18 22 23) ; "dlp:SRVR"
  (b83-get-service #x3A6D696E #x00000073 5 #x1C 24 25) ; "nim:s"
  (b83-get-service #x3A75636D #x4357483A 8 #x20 26 27) ; "mcu::HWC"
  (b83-get-service #x733A736E #x00000000 4 #x24 28 29) ; "ns:s"

  ;; === Part 3: ps:ps (DeviceId, LFCS, SeedRng, GenerateRandomBytes, EncryptDecryptAes) ===
  ;; GetDeviceId (#x0B)
  (b83-cb-wr 0 #x000B0000)
  (b83-send-sync #x08)
  (b83-ldr 1 12 #x84)
  (b83-save-res 30 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 31 1)                   ; #x1337C0DE
  ;; GetLocalFriendCodeSeed (#x0A)
  (b83-cb-wr 0 #x000A0000)
  (b83-send-sync #x08)
  (b83-ldr 1 12 #x84)
  (b83-save-res 32 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 33 1)                   ; #x01234567
  (b83-ldr 1 12 #x8C)
  (b83-save-res 34 1)                   ; #x00000001
  ;; SeedRng (#x0C)
  (b83-cb-wr 0 #x000C0080)
  (b83-cb-wr 1 #xCAFEBABE)
  (b83-cb-wr 2 #x12345678)
  (b83-send-sync #x08)
  (b83-ldr 1 12 #x84)
  (b83-save-res 35 1)                   ; +ok+
  ;; GenerateRandomBytes (#x0D: size=16, desc=#x10C, ea=+b83-ps-rand+)
  (b83-cb-wr 0 #x000D0042)
  (b83-cb-wr 1 16)
  (b83-cb-wr 2 #x0000010C)
  (b83-cb-wr 3 +b83-ps-rand+)
  (b83-send-sync #x08)
  (b83-ldr 1 12 #x84)
  (b83-save-res 36 1)                   ; +ok+
  (b83-mov32 6 +b83-ps-rand+)
  (b83-ldr 0 6 0)
  (b83-save-res 37 0)                   ; rand w0 != 0
  (b83-ldr 0 6 4)
  (b83-save-res 38 0)                   ; rand w1 != 0
  ;; EncryptDecryptAes (#x04) Encrypt: 16 bytes plain -> cipher
  (b83-cb-wr 0 #x000401C4)
  (b83-cb-wr 1 16)
  (b83-cb-wr 2 0)
  (b83-cb-wr 3 0)
  (b83-cb-wr 4 #x11223344)
  (b83-cb-wr 5 #x55667788)
  (b83-cb-wr 6 #x99AABBCC)
  (b83-cb-wr 7 #xDDEEFF00)
  (b83-cb-wr 8 #x0000010A)
  (b83-cb-wr 9 +b83-ps-plain+)
  (b83-cb-wr 10 #x0000010C)
  (b83-cb-wr 11 +b83-ps-cipher+)
  (b83-send-sync #x08)
  (b83-ldr 1 12 #x84)
  (b83-save-res 39 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 40 1)                   ; updated IV0 = #x11223345
  ;; EncryptDecryptAes (#x04) Decrypt: 16 bytes cipher -> dec (same IV & key_type)
  (b83-cb-wr 0 #x000401C4)
  (b83-cb-wr 1 16)
  (b83-cb-wr 2 1)
  (b83-cb-wr 3 0)
  (b83-cb-wr 4 #x11223344)
  (b83-cb-wr 5 #x55667788)
  (b83-cb-wr 6 #x99AABBCC)
  (b83-cb-wr 7 #xDDEEFF00)
  (b83-cb-wr 8 #x0000010A)
  (b83-cb-wr 9 +b83-ps-cipher+)
  (b83-cb-wr 10 #x0000010C)
  (b83-cb-wr 11 +b83-ps-dec+)
  (b83-send-sync #x08)
  (b83-ldr 1 12 #x84)
  (b83-save-res 41 1)                   ; +ok+

  ;; === Part 4: news:u ===
  ;; GetTotalNotifications (#x05) -> 0
  (b83-cb-wr 0 #x00050000)
  (b83-send-sync #x0C)
  (b83-ldr 1 12 #x84)
  (b83-save-res 42 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 43 1)                   ; 0
  ;; AddNotification (#x01: hdr=16, msg=16, img=0)
  (b83-cb-wr 0 #x000100C6)
  (b83-cb-wr 1 16)
  (b83-cb-wr 2 16)
  (b83-cb-wr 3 0)
  (b83-cb-wr 4 #x0000010A)
  (b83-cb-wr 5 +b83-news-hdr+)
  (b83-cb-wr 6 #x0000010A)
  (b83-cb-wr 7 +b83-news-msg+)
  (b83-cb-wr 8 0)
  (b83-cb-wr 9 0)
  (b83-send-sync #x0C)
  (b83-ldr 1 12 #x84)
  (b83-save-res 44 1)                   ; +ok+
  ;; GetTotalNotifications (#x05) -> 1
  (b83-cb-wr 0 #x00050000)
  (b83-send-sync #x0C)
  (b83-ldr 1 12 #x84)
  (b83-save-res 45 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 46 1)                   ; 1
  ;; GetNotificationHeader (#x0B: idx=0, size=16, out=+b83-news-out+)
  (b83-cb-wr 0 #x000B0082)
  (b83-cb-wr 1 0)
  (b83-cb-wr 2 16)
  (b83-cb-wr 3 #x0000010C)
  (b83-cb-wr 4 +b83-news-out+)
  (b83-send-sync #x0C)
  (b83-ldr 1 12 #x84)
  (b83-save-res 47 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 48 1)                   ; copied = 16

  ;; === Part 5: act:u ===
  ;; Initialize (#x01)
  (b83-cb-wr 0 #x00010084)
  (b83-cb-wr 1 #x000B0400)
  (b83-send-sync #x10)
  (b83-ldr 1 12 #x84)
  (b83-save-res 49 1)                   ; +ok+
  ;; GetAccountCount (#x05) -> 1
  (b83-cb-wr 0 #x00050000)
  (b83-send-sync #x10)
  (b83-ldr 1 12 #x84)
  (b83-save-res 50 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 51 1)                   ; 1
  ;; GetAccountDataBlock (#x06: slot=#xFE, size=4, blk=#x05 PersistentId)
  (b83-cb-wr 0 #x000600C2)
  (b83-cb-wr 1 #xFE)
  (b83-cb-wr 2 4)
  (b83-cb-wr 3 #x05)
  (b83-cb-wr 4 #x0000004C)
  (b83-cb-wr 5 +b83-act-out+)
  (b83-send-sync #x10)
  (b83-ldr 1 12 #x84)
  (b83-save-res 52 1)                   ; +ok+
  (b83-mov32 6 +b83-act-out+)
  (b83-ldr 0 6 0)
  (b83-save-res 53 0)                   ; #x80000001 (+act-persistent-id+)
  ;; IsNetworkAccount (#x12) -> 0
  (b83-cb-wr 0 #x00120040)
  (b83-cb-wr 1 #xFE)
  (b83-send-sync #x10)
  (b83-ldr 1 12 #x84)
  (b83-save-res 54 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 55 1)                   ; 0

  ;; === Part 6: qtm:u ===
  ;; IsInitialized (#x07) -> 1
  (b83-cb-wr 0 #x00070000)
  (b83-send-sync #x14)
  (b83-ldr 1 12 #x84)
  (b83-save-res 56 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 57 1)                   ; 1
  ;; CalibrateBarrier (#x05)
  (b83-cb-wr 0 #x00050000)
  (b83-send-sync #x14)
  (b83-ldr 1 12 #x84)
  (b83-save-res 58 1)                   ; +ok+
  ;; SetBarrierPosition (#x06: pos=42)
  (b83-cb-wr 0 #x00060040)
  (b83-cb-wr 1 42)
  (b83-send-sync #x14)
  (b83-ldr 1 12 #x84)
  (b83-save-res 59 1)                   ; +ok+
  ;; GetBarrierPosition (#x08) -> 42
  (b83-cb-wr 0 #x00080000)
  (b83-send-sync #x14)
  (b83-ldr 1 12 #x84)
  (b83-save-res 60 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 61 1)                   ; 42
  ;; GetHeadtrackingInfo (#x02) -> word 10 (TLS + #xA8) = #x43AF0000 (350.0f)
  (b83-cb-wr 0 #x00020000)
  (b83-send-sync #x14)
  (b83-ldr 1 12 #x84)
  (b83-save-res 62 1)                   ; +ok+
  (b83-ldr 1 12 #xA8)
  (b83-save-res 63 1)                   ; #x43AF0000

  ;; === Part 7: dlp:SRVR ===
  ;; IsChild (#x01) -> 0
  (b83-cb-wr 0 #x00010000)
  (b83-send-sync #x18)
  (b83-ldr 1 12 #x84)
  (b83-save-res 64 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 65 1)                   ; 0
  ;; Initialize (#x02)
  (b83-cb-wr 0 #x00020000)
  (b83-send-sync #x18)
  (b83-ldr 1 12 #x84)
  (b83-save-res 66 1)                   ; +ok+
  ;; GetServerState (#x04) -> 1 (NotAccepting)
  (b83-cb-wr 0 #x00040000)
  (b83-send-sync #x18)
  (b83-ldr 1 12 #x84)
  (b83-save-res 67 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 68 1)                   ; 1
  ;; StartAccepting (#x06: max_clients=4)
  (b83-cb-wr 0 #x00060040)
  (b83-cb-wr 1 4)
  (b83-send-sync #x18)
  (b83-ldr 1 12 #x84)
  (b83-save-res 69 1)                   ; +ok+
  ;; GetServerState (#x04) -> 2 (Accepting)
  (b83-cb-wr 0 #x00040000)
  (b83-send-sync #x18)
  (b83-ldr 1 12 #x88)
  (b83-save-res 70 1)                   ; 2
  ;; AcceptClient (#x0A: node_id=7)
  (b83-cb-wr 0 #x000A0040)
  (b83-cb-wr 1 7)
  (b83-send-sync #x18)
  (b83-ldr 1 12 #x84)
  (b83-save-res 71 1)                   ; +ok+
  ;; GetClientState (#x0D: node_id=7) -> 2
  (b83-cb-wr 0 #x000D0040)
  (b83-cb-wr 1 7)
  (b83-send-sync #x18)
  (b83-ldr 1 12 #x84)
  (b83-save-res 72 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 73 1)                   ; 2
  ;; Finalize (#x03) -> GetServerState (#x04) = 0
  (b83-cb-wr 0 #x00030000)
  (b83-send-sync #x18)
  (b83-ldr 1 12 #x84)
  (b83-save-res 74 1)                   ; +ok+
  (b83-cb-wr 0 #x00040000)
  (b83-send-sync #x18)
  (b83-ldr 1 12 #x88)
  (b83-save-res 75 1)                   ; 0

  ;; === Part 8: nim:s ===
  ;; Initialize (#x29)
  (b83-cb-wr 0 #x00290000)
  (b83-send-sync #x1C)
  (b83-ldr 1 12 #x84)
  (b83-save-res 76 1)                   ; +ok+
  ;; CheckSysUpdateAvailable (#x02) -> 0
  (b83-cb-wr 0 #x00020000)
  (b83-send-sync #x1C)
  (b83-ldr 1 12 #x84)
  (b83-save-res 77 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 78 1)                   ; 0
  ;; StartDownload (#x0B: tid_lo=#x00030800, tid_hi=#x00040000, total=#x00100000)
  (b83-cb-wr 0 #x000B00C0)
  (b83-cb-wr 1 #x00030800)
  (b83-cb-wr 2 #x00040000)
  (b83-cb-wr 3 #x00100000)
  (b83-send-sync #x1C)
  (b83-ldr 1 12 #x84)
  (b83-save-res 79 1)                   ; +ok+
  ;; GetProgress (#x0C) -> state=1, done=0, total=#x00100000
  (b83-cb-wr 0 #x000C0000)
  (b83-send-sync #x1C)
  (b83-ldr 1 12 #x84)
  (b83-save-res 80 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 81 1)                   ; 1 (+nim-dl-active+)
  (b83-ldr 1 12 #x90)
  (b83-save-res 82 1)                   ; #x00100000
  ;; CancelDownload (#x0D)
  (b83-cb-wr 0 #x000D0000)
  (b83-send-sync #x1C)
  (b83-ldr 1 12 #x84)
  (b83-save-res 83 1)                   ; +ok+
  ;; GetTitleDownloadState (#x13) -> 3 (+nim-dl-cancelled+)
  (b83-cb-wr 0 #x00130080)
  (b83-cb-wr 1 #x00030800)
  (b83-cb-wr 2 #x00040000)
  (b83-send-sync #x1C)
  (b83-ldr 1 12 #x84)
  (b83-save-res 84 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 85 1)                   ; 3

  ;; === Part 9: mcu::HWC ===
  ;; GetFwVerHigh (#x0F) -> 3
  (b83-cb-wr 0 #x000F0000)
  (b83-send-sync #x20)
  (b83-ldr 1 12 #x84)
  (b83-save-res 86 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 87 1)                   ; 3
  ;; GetBatteryLevel (#x05) -> 100
  (b83-cb-wr 0 #x00050000)
  (b83-send-sync #x20)
  (b83-ldr 1 12 #x84)
  (b83-save-res 88 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 89 1)                   ; 100
  ;; SetSoundVolume (#x0C: 48) -> GetSoundVolume (#x0B) = 48
  (b83-cb-wr 0 #x000C0040)
  (b83-cb-wr 1 48)
  (b83-send-sync #x20)
  (b83-ldr 1 12 #x84)
  (b83-save-res 90 1)                   ; +ok+
  (b83-cb-wr 0 #x000B0000)
  (b83-send-sync #x20)
  (b83-ldr 1 12 #x84)
  (b83-save-res 91 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 92 1)                   ; 48
  ;; ReadRegister (#x01: reg=#x09, size=2, out=+b83-mcu-buf+) -> byte0=48 (#x30), byte1=#x29
  (b83-cb-wr 0 #x00010082)
  (b83-cb-wr 1 #x09)
  (b83-cb-wr 2 2)
  (b83-cb-wr 3 #x0000002C)
  (b83-cb-wr 4 +b83-mcu-buf+)
  (b83-send-sync #x20)
  (b83-ldr 1 12 #x84)
  (b83-save-res 93 1)                   ; +ok+

  ;; === Part 10: ns:s ===
  ;; LaunchTitle (#x02: tid_lo=#x00030800, tid_hi=#x00040000, media=1) -> pid #x21
  (b83-cb-wr 0 #x000200C0)
  (b83-cb-wr 1 #x00030800)
  (b83-cb-wr 2 #x00040000)
  (b83-cb-wr 3 1)
  (b83-send-sync #x24)
  (b83-ldr 1 12 #x84)
  (b83-save-res 94 1)                   ; +ok+
  (b83-ldr 1 12 #x88)
  (b83-save-res 95 1)                   ; #x21
  ;; CardUpdateInitialize (#x07) -> CardUpdateShutdown (#x08) -> TerminateApplication (#x03)
  (b83-cb-wr 0 #x00070000)
  (b83-send-sync #x24)
  (b83-ldr 1 12 #x84)
  (b83-save-res 96 1)                   ; +ok+
  (b83-cb-wr 0 #x00080000)
  (b83-send-sync #x24)
  (b83-ldr 1 12 #x84)
  (b83-save-res 97 1)                   ; +ok+
  (b83-cb-wr 0 #x00030000)
  (b83-send-sync #x24)
  (b83-ldr 1 12 #x84)
  (b83-save-res 98 1)                   ; +ok+

  ;; === Part 11: err:f (Direct ConnectToPort("err:f") -> SetUserString -> CloseHandle) ===
  (b83-mov32 1 +b83-str-err+)
  (b83-svc #x2D)                        ; ConnectToPort("err:f")
  (b83-save-res 99 0)                   ; +ok+
  (b83-str 1 10 #x28)                   ; hErr
  (b83-save-res 100 1)                  ; non-zero handle
  ;; SetUserString (#x02: len=6, desc=#x6A, ea=+b83-err-str+)
  (b83-cb-wr 0 #x00020042)
  (b83-cb-wr 1 6)
  (b83-cb-wr 2 #x0000006A)
  (b83-cb-wr 3 +b83-err-str+)
  (b83-send-sync #x28)
  (b83-ldr 1 12 #x84)
  (b83-save-res 101 1)                  ; +ok+
  ;; CloseHandle(hErr)
  (b83-ldr 0 10 #x28)
  (b83-svc #x23)
  (b83-save-res 102 0)                  ; +ok+

  ;; === Part 12: Clean Handle Close & ExitProcess ===
  (b83-close-state-handle #x24)
  (b83-close-state-handle #x20)
  (b83-close-state-handle #x1C)
  (b83-close-state-handle #x18)
  (b83-close-state-handle #x14)
  (b83-close-state-handle #x10)
  (b83-close-state-handle #x0C)
  (b83-close-state-handle #x08)
  (b83-close-state-handle #x04)

  (b83-svc #x03)                        ; ExitProcess
  nil)

;;; ---- Verification & Entry Point ----------------------------------------------------------------

(defun b83-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b83-fail* (+ *b83-fail* 1)))
  nil)

(defun b83-check-nz (code got)
  (declare (type u32 code got))
  (when (= got 0)
    (say 0 "FAIL #" (udec code) ": expected non-zero, got 0")
    (setq *b83-fail* (+ *b83-fail* 1)))
  nil)

(defun b83-check-ne (code got bad)
  (declare (type u32 code got bad))
  (when (= got bad)
    (say 0 "FAIL #" (udec code) ": expected != " (hex bad 8) ", got equal")
    (setq *b83-fail* (+ *b83-fail* 1)))
  nil)

(defun b83-res (slot)
  (declare (type u32 slot))
  (rd32 (+ +b83-res-base+ (* slot 4))))

(defun run-hle-live-arm11-ps-aux-vfp-thumb-batch83 ()
  (setq *b83-fail* 0 *fmt-verbose* 0 *main-prio* #x30)
  (stage-reset)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  ;; Map code, state, stacks, TLS, and shared page
  (ctr-map +b83-code-base+ #x10000 +ms-static+ (logior +perm-r+ +perm-x+))
  (ctr-map +b83-state+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +b83-stacks-base+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +shared-page+ #x1000 +ms-static+ +perm-r+)
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (host-mem-zero +b83-state+ #x4000)
  ;; Populate "srv:\0" and "err:f\0"
  (wr32 +b83-str-srv+ #x3A767273)
  (wr8 (+ +b83-str-srv+ 4) 0)
  (wr32 +b83-str-err+ #x3A727265)
  (wr8 (+ +b83-str-err+ 4) #x66)
  (wr8 (+ +b83-str-err+ 5) 0)
  ;; Populate ps:ps AES plaintext ("XSPE-B83-AES-OK!")
  (wr32 +b83-ps-plain+ #x45505358)
  (wr32 (+ +b83-ps-plain+ 4) #x3338422D)
  (wr32 (+ +b83-ps-plain+ 8) #x5345412D)
  (wr32 (+ +b83-ps-plain+ 12) #x214B4F2D)
  ;; Populate news:u header & message
  (wr32 +b83-news-hdr+ #x3338424E)
  (wr32 (+ +b83-news-hdr+ 4) #x5244485F)
  (wr32 +b83-news-msg+ #x3338424E)
  (wr32 (+ +b83-news-msg+ 4) #x47534D5F)
  ;; Populate err:f user string ("B83ERR\0")
  (wr32 +b83-err-str+ #x45333842)
  (wr16 (+ +b83-err-str+ 4) #x5252)
  (wr8 (+ +b83-err-str+ 6) 0)
  ;; Emit Thumb-1 subroutine & main ARM11 program, then run to ExitProcess
  (b83-build-thumb-fn)
  (b83-build-main)
  (ctr-start +b83-code-base+ #x0801F000)
  (let ((rc (cpu-run *next-vblank*)))
    (declare (type u32 rc))
    ;; Execution health
    (b83-check 1 rc +cpu-stop+)
    (b83-check 2 *cpu-faulted* 0)
    (b83-check 3 (wrap 32 *exit-code*) 0)
    ;; Part 1a: ARM<->Thumb-1 interworking checksum
    (b83-check 10 (b83-res 0) #x000050D4)
    ;; Part 1b: VFPv2 single-precision & double-precision
    (b83-check 11 (b83-res 1) #x40B80000) ; 5.75f
    (b83-check 12 (b83-res 2) #x40FC0000) ; 7.875f
    (b83-check 13 (b83-res 3) #x41100000) ; 9.0f
    (b83-check 14 (b83-res 4) #x40400000) ; 3.0f
    (b83-check 15 (b83-res 5) #x00040000) ; f64 add lo
    (b83-check 16 (b83-res 6) #x40040000) ; f64 add hi
    (b83-check 17 (b83-res 7) #x000C0000) ; f64 mul lo
    (b83-check 18 (b83-res 8) #x3FF80000) ; f64 mul hi
    ;; Part 2: srv: + 8 services
    (b83-check 20 (b83-res 10) +ok+)
    (b83-check-nz 21 (b83-res 11))
    (b83-check 22 (b83-res 12) +ok+)
    (b83-check 23 (b83-res 13) +ok+)
    (b83-check 24 (b83-res 14) +ok+)
    (b83-check-nz 25 (b83-res 15))
    (b83-check 26 (b83-res 16) +ok+)
    (b83-check-nz 27 (b83-res 17))
    (b83-check 28 (b83-res 18) +ok+)
    (b83-check-nz 29 (b83-res 19))
    (b83-check 30 (b83-res 20) +ok+)
    (b83-check-nz 31 (b83-res 21))
    (b83-check 32 (b83-res 22) +ok+)
    (b83-check-nz 33 (b83-res 23))
    (b83-check 34 (b83-res 24) +ok+)
    (b83-check-nz 35 (b83-res 25))
    (b83-check 36 (b83-res 26) +ok+)
    (b83-check-nz 37 (b83-res 27))
    (b83-check 38 (b83-res 28) +ok+)
    (b83-check-nz 39 (b83-res 29))
    ;; Part 3: ps:ps
    (b83-check 40 (b83-res 30) +ok+)
    (b83-check 41 (b83-res 31) #x1337C0DE)
    (b83-check 42 (b83-res 32) +ok+)
    (b83-check 43 (b83-res 33) #x01234567)
    (b83-check 44 (b83-res 34) #x00000001)
    (b83-check 45 (b83-res 35) +ok+)
    (b83-check 46 (b83-res 36) +ok+)
    (b83-check-nz 47 (b83-res 37))
    (b83-check-nz 48 (b83-res 38))
    (b83-check 49 (b83-res 39) +ok+)
    (b83-check 50 (b83-res 40) #x11223345)
    (b83-check-ne 51 (rd32 +b83-ps-cipher+) #x45505358)
    (b83-check 52 (b83-res 41) +ok+)
    (b83-check 53 (rd32 +b83-ps-dec+) #x45505358)
    (b83-check 54 (rd32 (+ +b83-ps-dec+ 4)) #x3338422D)
    (b83-check 55 (rd32 (+ +b83-ps-dec+ 8)) #x5345412D)
    (b83-check 56 (rd32 (+ +b83-ps-dec+ 12)) #x214B4F2D)
    ;; Part 4: news:u
    (b83-check 60 (b83-res 42) +ok+)
    (b83-check 61 (b83-res 43) 0)
    (b83-check 62 (b83-res 44) +ok+)
    (b83-check 63 (b83-res 45) +ok+)
    (b83-check 64 (b83-res 46) 1)
    (b83-check 65 (b83-res 47) +ok+)
    (b83-check 66 (b83-res 48) 16)
    (b83-check 67 (rd32 +b83-news-out+) #x3338424E)
    (b83-check 68 (rd32 (+ +b83-news-out+ 4)) #x5244485F)
    ;; Part 5: act:u
    (b83-check 70 (b83-res 49) +ok+)
    (b83-check 71 (b83-res 50) +ok+)
    (b83-check 72 (b83-res 51) 1)
    (b83-check 73 (b83-res 52) +ok+)
    (b83-check 74 (b83-res 53) #x80000001)
    (b83-check 75 (b83-res 54) +ok+)
    (b83-check 76 (b83-res 55) 0)
    ;; Part 6: qtm:u
    (b83-check 80 (b83-res 56) +ok+)
    (b83-check 81 (b83-res 57) 1)
    (b83-check 82 (b83-res 58) +ok+)
    (b83-check 83 (b83-res 59) +ok+)
    (b83-check 84 (b83-res 60) +ok+)
    (b83-check 85 (b83-res 61) 42)
    (b83-check 86 (b83-res 62) +ok+)
    (b83-check 87 (b83-res 63) #x43AF0000)
    ;; Part 7: dlp:SRVR
    (b83-check 90 (b83-res 64) +ok+)
    (b83-check 91 (b83-res 65) 0)
    (b83-check 92 (b83-res 66) +ok+)
    (b83-check 93 (b83-res 67) +ok+)
    (b83-check 94 (b83-res 68) 1)
    (b83-check 95 (b83-res 69) +ok+)
    (b83-check 96 (b83-res 70) 2)
    (b83-check 97 (b83-res 71) +ok+)
    (b83-check 98 (b83-res 72) +ok+)
    (b83-check 99 (b83-res 73) 2)
    (b83-check 100 (b83-res 74) +ok+)
    (b83-check 101 (b83-res 75) 0)
    ;; Part 8: nim:s
    (b83-check 105 (b83-res 76) +ok+)
    (b83-check 106 (b83-res 77) +ok+)
    (b83-check 107 (b83-res 78) 0)
    (b83-check 108 (b83-res 79) +ok+)
    (b83-check 109 (b83-res 80) +ok+)
    (b83-check 110 (b83-res 81) 1)
    (b83-check 111 (b83-res 82) #x00100000)
    (b83-check 112 (b83-res 83) +ok+)
    (b83-check 113 (b83-res 84) +ok+)
    (b83-check 114 (b83-res 85) 3)
    ;; Part 9: mcu::HWC
    (b83-check 120 (b83-res 86) +ok+)
    (b83-check 121 (b83-res 87) 3)
    (b83-check 122 (b83-res 88) +ok+)
    (b83-check 123 (b83-res 89) 100)
    (b83-check 124 (b83-res 90) +ok+)
    (b83-check 125 (b83-res 91) +ok+)
    (b83-check 126 (b83-res 92) 48)
    (b83-check 127 (b83-res 93) +ok+)
    (b83-check 128 (rd8 +b83-mcu-buf+) 48)
    (b83-check 129 (rd8 (+ +b83-mcu-buf+ 1)) #x29)
    ;; Part 10: ns:s
    (b83-check 130 (b83-res 94) +ok+)
    (b83-check 131 (b83-res 95) #x21)
    (b83-check 132 (b83-res 96) +ok+)
    (b83-check 133 (b83-res 97) +ok+)
    (b83-check 134 (b83-res 98) +ok+)
    ;; Part 11: err:f
    (b83-check 135 (b83-res 99) +ok+)
    (b83-check-nz 136 (b83-res 100))
    (b83-check 137 (b83-res 101) +ok+)
    (b83-check 138 (b83-res 102) +ok+)
    (b83-check 139 *err-user-str-len* 6)
    (b83-check 140 *err-user-str-w0* #x45333842)
    (b83-check 141 *err-user-str-w1* #x00005252)
    ;; Zero-Unknown Health
    (b83-check 150 *srv-standins* 0)
    (b83-check 151 *svc-unknown* 0)
    (b83-check 152 *ipc-unknown-count* 0)
    (b83-check 153 *ipc-todo-count* 0))
  (say 0 "ctr_hle_live_arm11_ps_aux_vfp_thumb_batch83: " (udec *b83-fail*) " failures")
  (if (= *b83-fail* 0) 0 1))

(unless (= (run-hle-live-arm11-ps-aux-vfp-thumb-batch83) 0)
  (error "ctr_hle_live_arm11_ps_aux_vfp_thumb_batch83 failed"))
