;;;; hle_live_arm11_full_os_grand_milestone_batch85.lisp - Unified Live ARM11 Full-3DS-OS
;;;; Grand Milestone combining Batches 81-84 in one continuous ARM11 execution (Batch 85).
;;;;
;;;; Exercises live ARM11 machine code via (ctr-start) + (cpu-run) across all 4 pillars:
;;;;   Pillar 1 (Memory, Info SVCs & ISA):
;;;;     - ControlMemory (COMMIT/PROTECT/FREE/LINEAR) + QueryMemory.
;;;;     - GetSystemTick (#x28) monotonic advance, GetProcessInfo (#x2B), GetThreadInfo (#x2C).
;;;;     - ARM<->Thumb-1 BLX/BX interworking checksum (#x000050D4).
;;;;     - VFPv2 single/double-precision arithmetic (FADDS, FMULS, FSQRTS, FADDD).
;;;;   Pillar 2 (System & User Services):
;;;;     - cfg:u, ptm:u, ac:u, ndm:u, frd:u, am:u, mic:u (with fc-alloc shared block).
;;;;   Pillar 3 (Network, Media & Crypto Services):
;;;;     - ps:ps (AES encrypt/decrypt round-trip), boss:U, cecd:u, nfc:u, cam:u, soc:U, http:C,
;;;;       ssl:C, mvd:STD, news:u, act:u, qtm:u, dlp:SRVR, nim:s, mcu::HWC, ns:s, err:f.
;;;;   Pillar 4 (Applets, FS & Hardware Services):
;;;;     - APT:U Mii Selector (#x402) + Software Keyboard (#x401).
;;;;     - fs:USER (SetPriority/GetPriority, SetSaveDataSecureValue/GetSaveDataSecureValue,
;;;;       OpenFileDirectly Mii NCCH RomFS Read).
;;;;     - gsp::Lcd, pm:app, pxi:dev, ir:u.
;;;;   Clean CloseHandle for all handles + ExitProcess(0) + zero-unknown health verification.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b85-pc* *b85-fail*))
(defparameter *b85-pc* 0)
(defparameter *b85-fail* 0)

(defconstant +b85-code-base+     #x00100000)
(defconstant +b85-thumb-fn+      #x00118000)
(defconstant +b85-state+         #x08000000)
(defconstant +b85-res-base+      #x08000100)
(defconstant +b85-str-srv+       #x08000600)
(defconstant +b85-str-err+       #x08000610)
(defconstant +b85-cfg-buf+       #x08000640)
(defconstant +b85-ac-buf+        #x08000700)
(defconstant +b85-frd-buf+       #x08000900)
(defconstant +b85-am-buf+        #x08000940)
(defconstant +b85-ps-plain+      #x080009A0)
(defconstant +b85-ps-cipher+     #x080009C0)
(defconstant +b85-ps-dec+        #x080009E0)
(defconstant +b85-boss-task+     #x08000A00)
(defconstant +b85-boss-list+     #x08000A40)
(defconstant +b85-http-url+      #x08000A80)
(defconstant +b85-news-hdr+      #x08000AC0)
(defconstant +b85-news-msg+      #x08000B00)
(defconstant +b85-news-out+      #x08000B40)
(defconstant +b85-act-out+       #x08000B80)
(defconstant +b85-mcu-buf+       #x08000BC0)
(defconstant +b85-err-str+       #x08000C00)
(defconstant +b85-fs-ar-path+    #x08000C40)
(defconstant +b85-fs-file-path+  #x08000C60)
(defconstant +b85-fs-rd-buf+     #x08000C80)
(defconstant +b85-pm-in+         #x08000CC0)
(defconstant +b85-pm-out+        #x08000CE0)
(defconstant +b85-pxi-in+        #x08000D00)
(defconstant +b85-pxi-out+       #x08000D20)
(defconstant +b85-pxi-hdr+       #x08000D40)
(defconstant +b85-iru-tx+        #x08000D80)
(defconstant +b85-mii-cfg+       #x08001000)
(defconstant +b85-swkbd-cfg+     #x08001400)
(defconstant +b85-apt-recv1+     #x08002000)
(defconstant +b85-apt-recv2+     #x08002400)
(defconstant +b85-swkbd-blk+     #x08004000)
(defconstant +b85-stacks-base+   #x0801C000)

(defconstant +b85-heap-alloc+    #x08100000)
(defconstant +b85-mic-buf+       #x08300000)

;;; ---- State Offsets (relative to R10 = +b85-state+) ---------------------------------------------
;;   +0x04: hSrv        +0x08: linearAddr
;;   Pillar 2: +0x10 hCfg, +0x14 hPtm, +0x18 hAc, +0x1C hNdm, +0x20 hFrd, +0x24 hAm,
;;             +0x28 hMic, +0x2C hMicBlk
;;   Pillar 3: +0x30 hPs, +0x34 hBoss, +0x38 hCecd, +0x3C hCecdEvt, +0x40 hNfc, +0x44 hCam,
;;             +0x48 hSoc, +0x4C hHttp, +0x50 httpCtxId, +0x54 hSsl, +0x58 sslChainId,
;;             +0x5C hMvd, +0x60 hNews, +0x64 hAct, +0x68 hQtm, +0x6C hDlp, +0x70 hNim,
;;             +0x74 hMcu, +0x78 hNs, +0x7C hErr
;;   Pillar 4: +0x80 hApt, +0x84 hAptNotif, +0x88 hAptParam, +0x8C hSwkbdBlk, +0x90 hFs,
;;             +0x94 hFile, +0x98 hLcd, +0x9C hPm, +0xA0 hPxi, +0xA4 hIru, +0xA8 hIruTxEvt

;;; ---- ARM11 (ARMv6 / Thumb-1 / VFPv2) Machine-Code Emitter Helpers ------------------------------

(defun b85-org (addr)
  (declare (type u32 addr))
  (setq *b85-pc* addr)
  nil)

(defun b85-emit (w)
  (declare (type u32 w))
  (wr32 *b85-pc* w)
  (setq *b85-pc* (+ *b85-pc* 4))
  nil)

(defun b85-emit16 (h)
  (declare (type u32 h))
  (wr16 *b85-pc* (logand h #xFFFF))
  (setq *b85-pc* (+ *b85-pc* 2))
  nil)

(defun b85-mov-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b85-emit (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF))))

(defun b85-orr-imm (rd rn imm8 rot4)
  (declare (type u32 rd rn imm8 rot4))
  (b85-emit (logior #xE3800000 (ash rn 16) (ash rd 12) (ash (logand rot4 #xF) 8) (logand imm8 #xFF))))

(defun b85-mov32 (rd val)
  (declare (type u32 rd val))
  (b85-mov-imm rd (logand val #xFF))
  (let ((b1 (logand (ash val -8) #xFF))
        (b2 (logand (ash val -16) #xFF))
        (b3 (logand (ash val -24) #xFF)))
    (declare (type u32 b1 b2 b3))
    (unless (= b1 0) (b85-orr-imm rd rd b1 12))
    (unless (= b2 0) (b85-orr-imm rd rd b2 8))
    (unless (= b3 0) (b85-orr-imm rd rd b3 4)))
  nil)

(defun b85-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (b85-emit (logior #xE2500000 (ash rn 16) (ash rd 12) (logand imm8 #xFF))))

(defun b85-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (b85-emit (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b85-str (rd rn off)
  (declare (type u32 rd rn off))
  (b85-emit (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b85-blx-reg (rm)
  "ARM BLX Rm (interworking call to ARM or Thumb target in Rm)"
  (declare (type u32 rm))
  (b85-emit (logior #xE12FFF30 (logand rm #xF))))

(defun b85-mrc-tls (rd)
  "MRC p15, 0, Rd, c13, c0, 3 (read TPIDRURO = TLS base)"
  (declare (type u32 rd))
  (b85-emit (logior #xEE1D0F70 (ash rd 12))))

(defun b85-svc (n)
  (declare (type u32 n))
  (b85-emit (logior #xEF000000 (logand n #xFF))))

;;; ---- VFPv2 Instruction Emitters ----------------------------------------------------------------

(defun b85-fmsr (sn rt)
  (declare (type u32 sn rt))
  (b85-emit (logior #xEE000A10 (ash (ash sn -1) 16) (ash rt 12) (ash (logand sn 1) 7))))

(defun b85-fmrs (rt sn)
  (declare (type u32 rt sn))
  (b85-emit (logior #xEE100A10 (ash (ash sn -1) 16) (ash rt 12) (ash (logand sn 1) 7))))

(defun b85-fadds (sd sn sm)
  (declare (type u32 sd sn sm))
  (b85-emit (logior #xEE300A00 (ash (logand sd 1) 22) (ash (ash sn -1) 16)
                    (ash (ash sd -1) 12) (ash (logand sn 1) 7) (ash (logand sm 1) 5) (ash sm -1))))

(defun b85-fmuls (sd sn sm)
  (declare (type u32 sd sn sm))
  (b85-emit (logior #xEE200A00 (ash (logand sd 1) 22) (ash (ash sn -1) 16)
                    (ash (ash sd -1) 12) (ash (logand sn 1) 7) (ash (logand sm 1) 5) (ash sm -1))))

(defun b85-fsqrts (sd sm)
  (declare (type u32 sd sm))
  (b85-emit (logior #xEEB10AC0 (ash (logand sd 1) 22) (ash (ash sd -1) 12)
                    (ash (logand sm 1) 5) (ash sm -1))))

(defun b85-fmdrr (dm rt rt2)
  (declare (type u32 dm rt rt2))
  (b85-emit (logior #xEC400B10 (ash rt2 16) (ash rt 12) (logand dm #xF))))

(defun b85-fmrrd (rt rt2 dm)
  (declare (type u32 rt rt2 dm))
  (b85-emit (logior #xEC500B10 (ash rt2 16) (ash rt 12) (logand dm #xF))))

(defun b85-faddd (dd dn dm)
  (declare (type u32 dd dn dm))
  (b85-emit (logior #xEE300B00 (ash (logand dn #xF) 16) (ash (logand dd #xF) 12) (logand dm #xF))))

;;; ---- IPC & Result Helpers ----------------------------------------------------------------------

(defun b85-save-res (slot reg)
  "Store REG into results[SLOT] at +b85-res-base+ + SLOT*4."
  (declare (type u32 slot reg))
  (b85-str reg 10 (+ #x100 (* slot 4)))
  nil)

(defun b85-cb-wr (word val)
  "Write immediate VAL into TLS command buffer word WORD (R12 = TLS base); clobbers R0."
  (declare (type u32 word val))
  (b85-mov32 0 val)
  (b85-str 0 12 (+ #x80 (* word 4)))
  nil)

(defun b85-cb-wr-state (word state-off)
  "Copy [R10 + state-off] into TLS command buffer word WORD; clobbers R0."
  (declare (type u32 word state-off))
  (b85-ldr 0 10 state-off)
  (b85-str 0 12 (+ #x80 (* word 4)))
  nil)

(defun b85-set-recv0 (ea size)
  "Set TLS static receive buffer 0 at [R12 + #x180..#x184]; clobbers R0."
  (declare (type u32 ea size))
  (b85-mov32 0 (logior (ash size 14) 2))
  (b85-str 0 12 #x180)
  (b85-mov32 0 ea)
  (b85-str 0 12 #x184)
  nil)

(defun b85-send-sync (state-off)
  "SendSyncRequest on handle at [R10 + state-off]."
  (declare (type u32 state-off))
  (b85-ldr 0 10 state-off)
  (b85-svc #x32)
  nil)

(defun b85-get-service (w0 w1 len dst-off res-rc-slot res-h-slot)
  "Call srv:GetServiceHandle(w0, w1, len, 0), save reply rc & moved session handle."
  (declare (type u32 w0 w1 len dst-off res-rc-slot res-h-slot))
  (b85-cb-wr 0 #x00050100)
  (b85-cb-wr 1 w0)
  (b85-cb-wr 2 w1)
  (b85-cb-wr 3 len)
  (b85-cb-wr 4 0)
  (b85-send-sync #x04)
  (b85-ldr 1 12 #x84)
  (b85-save-res res-rc-slot 1)
  (b85-ldr 1 12 #x8C)
  (b85-str 1 10 dst-off)
  (b85-save-res res-h-slot 1)
  nil)

(defun b85-close-state-handle (state-off)
  "CloseHandle([R10 + state-off])."
  (declare (type u32 state-off))
  (b85-ldr 0 10 state-off)
  (b85-svc #x23)
  nil)

;;; ---- Thumb-1 Subroutine (+b85-thumb-fn+) -------------------------------------------------------

(defun b85-build-thumb-fn ()
  "Emit Thumb-1 checksum routine at +b85-thumb-fn+:
   in: R0=base (10), R1=count (8) -> out: R0=checksum (#x000050D4), returns via BX LR."
  (b85-org +b85-thumb-fn+)
  (b85-emit16 #x2200)                   ; +00: MOVS R2, #0
  (b85-emit16 #x1812)                   ; +02: loop: ADDS R2, R2, R0
  (b85-emit16 #x0053)                   ; +04: LSLS R3, R2, #1
  (b85-emit16 #x405A)                   ; +06: EORS R2, R3
  (b85-emit16 #x1CC0)                   ; +08: ADDS R0, R0, #3
  (b85-emit16 #x1E49)                   ; +0A: SUBS R1, R1, #1
  (b85-emit16 #xD1F9)                   ; +0C: BNE loop
  (b85-emit16 #x0010)                   ; +0E: MOVS R0, R2
  (b85-emit16 #x4770)                   ; +10: BX LR
  nil)

;;; ---- Pillar 1 Emitter: Memory, Info SVCs & ISA (ARM<->Thumb-1 + VFPv2) -------------------------

(defun b85-emit-pillar1 ()
  ;; 1a. ControlMemory COMMIT (#x2000, RW) + write/read + QueryMemory
  (b85-mov-imm 0 +mem-commit+)
  (b85-mov32 1 +b85-heap-alloc+)
  (b85-mov-imm 2 0)
  (b85-mov32 3 #x2000)
  (b85-mov-imm 4 3)
  (b85-svc #x01)
  (b85-save-res 0 0)                    ; +ok+
  (b85-save-res 1 1)                    ; +b85-heap-alloc+
  (b85-mov32 6 +b85-heap-alloc+)
  (b85-mov32 7 #xB850A11C)
  (b85-str 7 6 0)
  (b85-ldr 0 6 0)
  (b85-save-res 2 0)                    ; #xB850A11C
  (b85-mov32 2 +b85-heap-alloc+)
  (b85-svc #x02)
  (b85-save-res 3 0)                    ; +ok+
  (b85-save-res 4 3)                    ; perm = 3 (RW)
  (b85-save-res 5 4)                    ; state = +ms-private+ (5)

  ;; 1b. ControlMemory PROTECT (RO) + QueryMemory
  (b85-mov-imm 0 +mem-protect+)
  (b85-mov32 1 +b85-heap-alloc+)
  (b85-mov-imm 2 0)
  (b85-mov32 3 #x2000)
  (b85-mov-imm 4 1)
  (b85-svc #x01)
  (b85-save-res 6 0)                    ; +ok+
  (b85-mov32 2 +b85-heap-alloc+)
  (b85-svc #x02)
  (b85-save-res 7 3)                    ; perm = 1 (RO)
  (b85-save-res 8 4)                    ; state = +ms-private+ (5)

  ;; 1c. ControlMemory FREE + QueryMemory
  (b85-mov-imm 0 +mem-free+)
  (b85-mov32 1 +b85-heap-alloc+)
  (b85-mov-imm 2 0)
  (b85-mov32 3 #x2000)
  (b85-mov-imm 4 0)
  (b85-svc #x01)
  (b85-save-res 9 0)                    ; +ok+
  (b85-mov32 2 +b85-heap-alloc+)
  (b85-svc #x02)
  (b85-save-res 10 4)                   ; state = +ms-free+ (0)

  ;; 1d. ControlMemory LINEAR COMMIT (#x10003) + write/read + QueryMemory + FREE + QueryMemory
  (b85-mov32 0 #x00010003)
  (b85-mov-imm 1 0)
  (b85-mov-imm 2 0)
  (b85-mov32 3 #x2000)
  (b85-mov-imm 4 3)
  (b85-svc #x01)
  (b85-save-res 11 0)                   ; +ok+
  (b85-str 1 10 #x08)                   ; linearAddr
  (b85-save-res 12 1)                   ; >= *linear-base*
  (b85-mov32 7 #x11EA8585)
  (b85-str 7 1 0)
  (b85-ldr 0 1 0)
  (b85-save-res 13 0)                   ; #x11EA8585
  (b85-ldr 2 10 #x08)
  (b85-svc #x02)
  (b85-save-res 14 4)                   ; +ms-continuous+ (7)
  (b85-mov-imm 0 +mem-free+)
  (b85-ldr 1 10 #x08)
  (b85-mov-imm 2 0)
  (b85-mov32 3 #x2000)
  (b85-mov-imm 4 0)
  (b85-svc #x01)
  (b85-save-res 15 0)                   ; +ok+
  (b85-ldr 2 10 #x08)
  (b85-svc #x02)
  (b85-save-res 16 4)                   ; +ms-free+ (0)

  ;; 1e. GetSystemTick (#x28) monotonic advance
  (b85-svc #x28)
  (b85-save-res 17 0)                   ; t0_lo
  (b85-save-res 18 1)                   ; t0_hi
  (b85-mov-imm 6 16)
  (b85-subs-imm 6 6 1)
  (b85-emit #x1AFFFFFD)                 ; BNE loop
  (b85-svc #x28)
  (b85-save-res 19 0)                   ; t1_lo
  (b85-save-res 20 1)                   ; t1_hi

  ;; 1f. GetProcessInfo (#x2B: type=0 mem used, type=20 linear phys-virt) & GetThreadInfo (#x2C: TLS)
  (b85-mov32 1 #xFFFF8001)
  (b85-mov-imm 2 0)
  (b85-svc #x2B)
  (b85-save-res 21 0)                   ; +ok+
  (b85-save-res 22 1)                   ; fc-used (>= #x2000)
  (b85-mov32 1 #xFFFF8001)
  (b85-mov-imm 2 20)
  (b85-svc #x2B)
  (b85-save-res 23 0)                   ; +ok+
  (b85-save-res 24 1)                   ; (wrap 32 (- +fcram-phys+ *linear-base*))
  (b85-mov32 1 #xFFFF8000)
  (b85-mov32 2 #x00010000)
  (b85-svc #x2C)
  (b85-save-res 25 0)                   ; +ok+
  (b85-save-res 26 1)                   ; TLS base
  (b85-save-res 27 12)                  ; R12 (TPIDRURO)

  ;; 1g. ARM<->Thumb-1 BLX/BX interworking checksum
  (b85-mov-imm 0 10)
  (b85-mov-imm 1 8)
  (b85-mov32 4 (logior +b85-thumb-fn+ 1))
  (b85-blx-reg 4)
  (b85-save-res 28 0)                   ; #x000050D4

  ;; 1h. VFPv2 single-precision (FADDS, FMULS, FSQRTS) & double-precision (FADDD)
  (b85-mov32 0 #x40600000) (b85-fmsr 0 0) ; S0 = 3.5f
  (b85-mov32 1 #x40100000) (b85-fmsr 1 1) ; S1 = 2.25f
  (b85-fadds 2 0 1) (b85-fmrs 0 2) (b85-save-res 29 0) ; 5.75f (#x40B80000)
  (b85-fmuls 3 0 1) (b85-fmrs 0 3) (b85-save-res 30 0) ; 7.875f (#x40FC0000)
  (b85-mov32 0 #x41100000) (b85-fmsr 4 0) ; S4 = 9.0f
  (b85-fsqrts 5 4) (b85-fmrs 0 5) (b85-save-res 31 0)  ; 3.0f (#x40400000)
  (b85-mov32 0 #x00000000) (b85-mov32 1 #x3FF80000) (b85-fmdrr 4 0 1) ; D4 = 1.5
  (b85-mov32 0 #x00080000) (b85-mov32 1 #x3FF00000) (b85-fmdrr 5 0 1) ; D5 = 1.0 + 2^-33
  (b85-faddd 6 4 5) (b85-fmrrd 0 1 6)
  (b85-save-res 32 0)                   ; lo = #x00040000
  (b85-save-res 33 1)                   ; hi = #x40040000
  nil)

;;; ---- Pillar 2 Emitter: System & User Services (cfg:u, ptm:u, ac:u, ndm:u, frd:u, am:u, mic:u) --

(defun b85-emit-pillar2 ()
  ;; Open Pillar 2 services
  (b85-get-service #x3A676663 #x00000075 5 #x10 40 41) ; "cfg:u"
  (b85-get-service #x3A6D7470 #x00000075 5 #x14 46 47) ; "ptm:u"
  (b85-get-service #x753A6361 #x00000000 4 #x18 50 51) ; "ac:u"
  (b85-get-service #x3A6D646E #x00000075 5 #x1C 55 56) ; "ndm:u"
  (b85-get-service #x3A647266 #x00000075 5 #x20 61 62) ; "frd:u"
  (b85-get-service #x753A6D61 #x00000000 4 #x24 66 67) ; "am:u"
  (b85-get-service #x3A63696D #x00000075 5 #x28 71 72) ; "mic:u"

  ;; cfg:u: GetConfigInfoBlk2 (lang, username) + SecureInfoGetRegion
  (b85-cb-wr 0 #x00010082) (b85-cb-wr 1 4) (b85-cb-wr 2 #x000A0002)
  (b85-cb-wr 3 #x0000004C) (b85-cb-wr 4 +b85-cfg-buf+) (b85-send-sync #x10)
  (b85-ldr 1 12 #x84) (b85-save-res 42 1)
  (b85-mov32 6 +b85-cfg-buf+) (b85-ldr 0 6 0) (b85-save-res 43 0) ; 1 (English)
  (b85-cb-wr 0 #x00010082) (b85-cb-wr 1 #x1C) (b85-cb-wr 2 #x000A0000)
  (b85-cb-wr 3 #x000001CC) (b85-cb-wr 4 (+ +b85-cfg-buf+ #x10)) (b85-send-sync #x10)
  (b85-ldr 0 6 #x10) (b85-save-res 44 0) ; #x00730078 ("xs")
  (b85-cb-wr 0 #x04060000) (b85-send-sync #x10)
  (b85-ldr 1 12 #x88) (b85-save-res 45 1) ; 1 (Americas)

  ;; ptm:u: GetAdapterState (1), GetBatteryLevel (5)
  (b85-cb-wr 0 #x00050000) (b85-send-sync #x14)
  (b85-ldr 1 12 #x88) (b85-save-res 48 1) ; 1
  (b85-cb-wr 0 #x00070000) (b85-send-sync #x14)
  (b85-ldr 1 12 #x88) (b85-save-res 49 1) ; 5

  ;; ac:u: CreateDefaultConfig (zeros sentinel) + GetWifiStatus (0)
  (b85-set-recv0 +b85-ac-buf+ #x200)
  (b85-cb-wr 0 #x00010000) (b85-send-sync #x18)
  (b85-ldr 1 12 #x84) (b85-save-res 52 1) ; +ok+
  (b85-mov32 6 +b85-ac-buf+) (b85-ldr 0 6 0) (b85-save-res 53 0) ; 0
  (b85-cb-wr 0 #x000D0000) (b85-send-sync #x18)
  (b85-ldr 1 12 #x88) (b85-save-res 54 1) ; 0

  ;; ndm:u: EnterExclusiveState(2) -> QueryExclusiveMode(2) -> LeaveExclusiveState -> QueryExclusiveMode(0)
  (b85-cb-wr 0 #x00010042) (b85-cb-wr 1 2) (b85-cb-wr 2 #x20) (b85-cb-wr 3 0) (b85-send-sync #x1C)
  (b85-ldr 1 12 #x84) (b85-save-res 57 1) ; +ok+
  (b85-cb-wr 0 #x00030000) (b85-send-sync #x1C)
  (b85-ldr 1 12 #x88) (b85-save-res 58 1) ; 2
  (b85-cb-wr 0 #x00020002) (b85-cb-wr 1 #x20) (b85-cb-wr 2 0) (b85-send-sync #x1C)
  (b85-ldr 1 12 #x84) (b85-save-res 59 1) ; +ok+
  (b85-cb-wr 0 #x00030000) (b85-send-sync #x1C)
  (b85-ldr 1 12 #x88) (b85-save-res 60 1) ; 0

  ;; frd:u: GetMyScreenName ("xspe" UTF-16) + IsOnline (0)
  (b85-cb-wr 0 #x00090000) (b85-send-sync #x20)
  (b85-ldr 1 12 #x88) (b85-save-res 63 1) ; #x00730078
  (b85-ldr 1 12 #x8C) (b85-save-res 64 1) ; #x00650070
  (b85-cb-wr 0 #x00020000) (b85-send-sync #x20)
  (b85-ldr 1 12 #x88) (b85-save-res 65 1) ; 0

  ;; am:u: GetTitleCount (1) + GetTitleList (1, #x00030800)
  (b85-cb-wr 0 #x00010040) (b85-cb-wr 1 1) (b85-send-sync #x24)
  (b85-ldr 1 12 #x88) (b85-save-res 68 1) ; 1
  (b85-cb-wr 0 #x00020082) (b85-cb-wr 1 4) (b85-cb-wr 2 1)
  (b85-cb-wr 3 #x0000020C) (b85-cb-wr 4 +b85-am-buf+) (b85-send-sync #x24)
  (b85-ldr 1 12 #x88) (b85-save-res 69 1) ; 1
  (b85-mov32 6 +b85-am-buf+) (b85-ldr 0 6 0) (b85-save-res 70 0) ; #x00030800

  ;; mic:u: CreateMemoryBlock (fc-alloc backing), MapSharedMem, SetGain/GetGain, Start/Is/StopSampling, UnmapSharedMem
  (b85-mov-imm 0 3) (b85-mov32 1 +b85-mic-buf+) (b85-mov32 2 #x2000) (b85-mov-imm 3 3)
  (b85-svc #x1E)
  (b85-save-res 73 0)                   ; +ok+
  (b85-str 1 10 #x2C)                   ; hMicBlk
  (b85-save-res 74 1)                   ; non-zero
  (b85-cb-wr 0 #x00010042) (b85-cb-wr 1 #x2000) (b85-cb-wr 2 0) (b85-cb-wr-state 3 #x2C)
  (b85-send-sync #x28)
  (b85-ldr 1 12 #x84) (b85-save-res 75 1) ; +ok+
  (b85-cb-wr 0 #x00080040) (b85-cb-wr 1 #x5A) (b85-send-sync #x28)
  (b85-cb-wr 0 #x00090000) (b85-send-sync #x28)
  (b85-ldr 1 12 #x88) (b85-save-res 76 1) ; #x5A
  (b85-cb-wr 0 #x00030140) (b85-cb-wr 1 0) (b85-cb-wr 2 0) (b85-cb-wr 3 0)
  (b85-cb-wr 4 #x1000) (b85-cb-wr 5 1) (b85-send-sync #x28)
  (b85-cb-wr 0 #x00060000) (b85-send-sync #x28)
  (b85-ldr 1 12 #x88) (b85-save-res 77 1) ; 1
  (b85-cb-wr 0 #x00050000) (b85-send-sync #x28)
  (b85-cb-wr 0 #x00060000) (b85-send-sync #x28)
  (b85-ldr 1 12 #x88) (b85-save-res 78 1) ; 0
  (b85-cb-wr 0 #x00020000) (b85-send-sync #x28)
  (b85-ldr 1 12 #x84) (b85-save-res 79 1) ; +ok+

  ;; Close Pillar 2 handles
  (b85-close-state-handle #x2C) (b85-close-state-handle #x28) (b85-close-state-handle #x24)
  (b85-close-state-handle #x20) (b85-close-state-handle #x1C) (b85-close-state-handle #x18)
  (b85-close-state-handle #x14) (b85-close-state-handle #x10)
  nil)

;;; ---- Pillar 3 Emitter: Network, Media & Crypto Services (17 services) --------------------------

(defun b85-emit-pillar3 ()
  ;; Open Pillar 3 services via srv:
  (b85-get-service #x703A7370 #x00000073 5 #x30 80 81)   ; "ps:ps"
  (b85-get-service #x73736F62 #x0000553A 6 #x34 86 87)   ; "boss:U"
  (b85-get-service #x64636563 #x0000753A 6 #x38 92 93)   ; "cecd:u"
  (b85-get-service #x3A63666E #x00000075 5 #x40 96 97)   ; "nfc:u"
  (b85-get-service #x3A6D6163 #x00000075 5 #x44 100 101) ; "cam:u"
  (b85-get-service #x3A636F73 #x00000055 5 #x48 105 106) ; "soc:U"
  (b85-get-service #x70747468 #x0000433A 6 #x4C 110 111) ; "http:C"
  (b85-get-service #x3A6C7373 #x00000043 5 #x54 116 117) ; "ssl:C"
  (b85-get-service #x3A64766D #x00445453 7 #x5C 121 122) ; "mvd:STD"
  (b85-get-service #x7377656E #x0000753A 6 #x60 125 126) ; "news:u"
  (b85-get-service #x3A746361 #x00000075 5 #x64 131 132) ; "act:u"
  (b85-get-service #x3A6D7471 #x00000075 5 #x68 136 137) ; "qtm:u"
  (b85-get-service #x3A706C64 #x52565253 8 #x6C 141 142) ; "dlp:SRVR"
  (b85-get-service #x3A6D696E #x00000073 5 #x70 147 148) ; "nim:s"
  (b85-get-service #x3A75636D #x4357483A 8 #x74 153 154) ; "mcu::HWC"
  (b85-get-service #x733A736E #x00000000 4 #x78 159 160) ; "ns:s"

  ;; ps:ps: GetDeviceId + EncryptDecryptAes encrypt/decrypt round-trip
  (b85-cb-wr 0 #x000B0000) (b85-send-sync #x30)
  (b85-ldr 1 12 #x88) (b85-save-res 82 1) ; #x1337C0DE
  (b85-cb-wr 0 #x000401C4) (b85-cb-wr 1 16) (b85-cb-wr 2 0) (b85-cb-wr 3 0)
  (b85-cb-wr 4 #x11223344) (b85-cb-wr 5 #x55667788) (b85-cb-wr 6 #x99AABBCC) (b85-cb-wr 7 #xDDEEFF00)
  (b85-cb-wr 8 #x0000010A) (b85-cb-wr 9 +b85-ps-plain+) (b85-cb-wr 10 #x0000010C) (b85-cb-wr 11 +b85-ps-cipher+)
  (b85-send-sync #x30)
  (b85-ldr 1 12 #x84) (b85-save-res 83 1) ; +ok+
  (b85-ldr 1 12 #x88) (b85-save-res 84 1) ; #x11223345
  (b85-cb-wr 0 #x000401C4) (b85-cb-wr 1 16) (b85-cb-wr 2 1) (b85-cb-wr 3 0)
  (b85-cb-wr 4 #x11223344) (b85-cb-wr 5 #x55667788) (b85-cb-wr 6 #x99AABBCC) (b85-cb-wr 7 #xDDEEFF00)
  (b85-cb-wr 8 #x0000010A) (b85-cb-wr 9 +b85-ps-cipher+) (b85-cb-wr 10 #x0000010C) (b85-cb-wr 11 +b85-ps-dec+)
  (b85-send-sync #x30)
  (b85-ldr 1 12 #x84) (b85-save-res 85 1) ; +ok+

  ;; boss:U: InitializeSession -> RegisterTask -> GetTaskIdList (1) -> UnregisterTask -> GetTaskIdList (0)
  (b85-cb-wr 0 #x00010082) (b85-cb-wr 1 #x00040000) (b85-cb-wr 2 #x00030800) (b85-send-sync #x34)
  (b85-ldr 1 12 #x84) (b85-save-res 88 1) ; +ok+
  (b85-cb-wr 0 #x000B00C2) (b85-cb-wr 1 8) (b85-cb-wr 2 0) (b85-cb-wr 3 0)
  (b85-cb-wr 4 #x0000008A) (b85-cb-wr 5 +b85-boss-task+) (b85-send-sync #x34)
  (b85-ldr 1 12 #x84) (b85-save-res 89 1) ; +ok+
  (b85-set-recv0 +b85-boss-list+ 32)
  (b85-cb-wr 0 #x000E0000) (b85-send-sync #x34)
  (b85-ldr 1 12 #x88) (b85-save-res 90 1) ; 1
  (b85-cb-wr 0 #x000C0082) (b85-cb-wr 1 8) (b85-cb-wr 2 0)
  (b85-cb-wr 3 #x0000008A) (b85-cb-wr 4 +b85-boss-task+) (b85-send-sync #x34)
  (b85-cb-wr 0 #x000E0000) (b85-send-sync #x34)
  (b85-ldr 1 12 #x88) (b85-save-res 91 1) ; 0

  ;; cecd:u: GetCecdState (1) + GetCecInfoEventHandle (non-zero)
  (b85-cb-wr 0 #x000E0000) (b85-send-sync #x38)
  (b85-ldr 1 12 #x88) (b85-save-res 94 1) ; 1
  (b85-cb-wr 0 #x000F0000) (b85-send-sync #x38)
  (b85-ldr 1 12 #x8C) (b85-str 1 10 #x3C) (b85-save-res 95 1) ; hCecdEvt

  ;; nfc:u: Initialize -> GetTagState (1) -> Shutdown -> GetTagState (0)
  (b85-cb-wr 0 #x00010040) (b85-cb-wr 1 2) (b85-send-sync #x40)
  (b85-cb-wr 0 #x000D0000) (b85-send-sync #x40)
  (b85-ldr 1 12 #x88) (b85-save-res 98 1) ; 1
  (b85-cb-wr 0 #x00020040) (b85-cb-wr 1 2) (b85-send-sync #x40)
  (b85-cb-wr 0 #x000D0000) (b85-send-sync #x40)
  (b85-ldr 1 12 #x88) (b85-save-res 99 1) ; 0

  ;; cam:u: IsBusy (0), GetMaxBytes (2560), SetSize
  (b85-cb-wr 0 #x00030040) (b85-cb-wr 1 1) (b85-send-sync #x44)
  (b85-ldr 1 12 #x88) (b85-save-res 102 1) ; 0
  (b85-cb-wr 0 #x000D0080) (b85-cb-wr 1 320) (b85-cb-wr 2 240) (b85-send-sync #x44)
  (b85-ldr 1 12 #x88) (b85-save-res 103 1) ; 2560
  (b85-cb-wr 0 #x001F00C0) (b85-cb-wr 1 1) (b85-cb-wr 2 1) (b85-cb-wr 3 1) (b85-send-sync #x44)
  (b85-ldr 1 12 #x84) (b85-save-res 104 1) ; +ok+

  ;; soc:U: InitializeSockets -> GetHostId (0) -> ShutdownSockets
  (b85-cb-wr 0 #x00010044) (b85-cb-wr 1 #x10000) (b85-cb-wr 2 #x20)
  (b85-cb-wr 3 0) (b85-cb-wr 4 0) (b85-cb-wr 5 0) (b85-send-sync #x48)
  (b85-ldr 1 12 #x84) (b85-save-res 107 1) ; +ok+
  (b85-cb-wr 0 #x00160000) (b85-send-sync #x48)
  (b85-ldr 1 12 #x88) (b85-save-res 108 1) ; 0
  (b85-cb-wr 0 #x00190000) (b85-send-sync #x48)
  (b85-ldr 1 12 #x84) (b85-save-res 109 1) ; +ok+

  ;; http:C: Initialize -> CreateContext (1) -> CloseContext -> Finalize
  (b85-cb-wr 0 #x00010044) (b85-cb-wr 1 #x1000) (b85-send-sync #x4C)
  (b85-ldr 1 12 #x84) (b85-save-res 112 1) ; +ok+
  (b85-cb-wr 0 #x00020082) (b85-cb-wr 1 17) (b85-cb-wr 2 1)
  (b85-cb-wr 3 #x0000011A) (b85-cb-wr 4 +b85-http-url+) (b85-send-sync #x4C)
  (b85-ldr 1 12 #x88) (b85-str 1 10 #x50) (b85-save-res 113 1) ; 1
  (b85-cb-wr 0 #x00030040) (b85-cb-wr-state 1 #x50) (b85-send-sync #x4C)
  (b85-ldr 1 12 #x84) (b85-save-res 114 1) ; +ok+
  (b85-cb-wr 0 #x00390000) (b85-send-sync #x4C)
  (b85-ldr 1 12 #x84) (b85-save-res 115 1) ; +ok+

  ;; ssl:C: Initialize -> CreateRootCertChain (1) -> DestroyRootCertChain
  (b85-cb-wr 0 #x00010002) (b85-cb-wr 1 #x20) (b85-cb-wr 2 0) (b85-send-sync #x54)
  (b85-ldr 1 12 #x84) (b85-save-res 118 1) ; +ok+
  (b85-cb-wr 0 #x00030000) (b85-send-sync #x54)
  (b85-ldr 1 12 #x88) (b85-str 1 10 #x58) (b85-save-res 119 1) ; 1
  (b85-cb-wr 0 #x00040040) (b85-cb-wr-state 1 #x58) (b85-send-sync #x54)
  (b85-ldr 1 12 #x84) (b85-save-res 120 1) ; +ok+

  ;; mvd:STD: Initialize -> GetStatus (1) -> Shutdown -> GetStatus (0)
  (b85-cb-wr 0 #x00010100) (b85-cb-wr 1 1) (b85-cb-wr 2 0) (b85-cb-wr 3 0)
  (b85-cb-wr 4 #x00100000) (b85-send-sync #x5C)
  (b85-cb-wr 0 #x000A0000) (b85-send-sync #x5C)
  (b85-ldr 1 12 #x88) (b85-save-res 123 1) ; 1
  (b85-cb-wr 0 #x00020000) (b85-send-sync #x5C)
  (b85-cb-wr 0 #x000A0000) (b85-send-sync #x5C)
  (b85-ldr 1 12 #x88) (b85-save-res 124 1) ; 0

  ;; news:u: GetTotalNotifications (0) -> AddNotification -> GetTotal (1) -> GetNotificationHeader (16)
  (b85-cb-wr 0 #x00050000) (b85-send-sync #x60)
  (b85-ldr 1 12 #x88) (b85-save-res 127 1) ; 0
  (b85-cb-wr 0 #x000100C6) (b85-cb-wr 1 16) (b85-cb-wr 2 16) (b85-cb-wr 3 0)
  (b85-cb-wr 4 #x0000010A) (b85-cb-wr 5 +b85-news-hdr+)
  (b85-cb-wr 6 #x0000010A) (b85-cb-wr 7 +b85-news-msg+)
  (b85-cb-wr 8 0) (b85-cb-wr 9 0) (b85-send-sync #x60)
  (b85-ldr 1 12 #x84) (b85-save-res 128 1) ; +ok+
  (b85-cb-wr 0 #x00050000) (b85-send-sync #x60)
  (b85-ldr 1 12 #x88) (b85-save-res 129 1) ; 1
  (b85-cb-wr 0 #x000B0082) (b85-cb-wr 1 0) (b85-cb-wr 2 16)
  (b85-cb-wr 3 #x0000010C) (b85-cb-wr 4 +b85-news-out+) (b85-send-sync #x60)
  (b85-ldr 1 12 #x88) (b85-save-res 130 1) ; 16

  ;; act:u: Initialize -> GetAccountCount (1) -> GetAccountDataBlock (PersistentId #x80000001)
  (b85-cb-wr 0 #x00010084) (b85-cb-wr 1 #x000B0400) (b85-send-sync #x64)
  (b85-ldr 1 12 #x84) (b85-save-res 133 1) ; +ok+
  (b85-cb-wr 0 #x00050000) (b85-send-sync #x64)
  (b85-ldr 1 12 #x88) (b85-save-res 134 1) ; 1
  (b85-cb-wr 0 #x000600C2) (b85-cb-wr 1 #xFE) (b85-cb-wr 2 4) (b85-cb-wr 3 #x05)
  (b85-cb-wr 4 #x0000004C) (b85-cb-wr 5 +b85-act-out+) (b85-send-sync #x64)
  (b85-mov32 6 +b85-act-out+) (b85-ldr 0 6 0) (b85-save-res 135 0) ; #x80000001

  ;; qtm:u: IsInitialized (1) -> SetBarrierPosition(42) -> GetBarrierPosition (42) -> GetHeadtrackingInfo
  (b85-cb-wr 0 #x00070000) (b85-send-sync #x68)
  (b85-ldr 1 12 #x88) (b85-save-res 138 1) ; 1
  (b85-cb-wr 0 #x00060040) (b85-cb-wr 1 42) (b85-send-sync #x68)
  (b85-cb-wr 0 #x00080000) (b85-send-sync #x68)
  (b85-ldr 1 12 #x88) (b85-save-res 139 1) ; 42
  (b85-cb-wr 0 #x00020000) (b85-send-sync #x68)
  (b85-ldr 1 12 #xA8) (b85-save-res 140 1) ; #x43AF0000

  ;; dlp:SRVR: IsChild (0) -> Initialize -> State (1) -> StartAccepting -> State (2) -> Finalize -> State (0)
  (b85-cb-wr 0 #x00010000) (b85-send-sync #x6C)
  (b85-ldr 1 12 #x88) (b85-save-res 143 1) ; 0
  (b85-cb-wr 0 #x00020000) (b85-send-sync #x6C)
  (b85-cb-wr 0 #x00040000) (b85-send-sync #x6C)
  (b85-ldr 1 12 #x88) (b85-save-res 144 1) ; 1
  (b85-cb-wr 0 #x00060040) (b85-cb-wr 1 4) (b85-send-sync #x6C)
  (b85-cb-wr 0 #x00040000) (b85-send-sync #x6C)
  (b85-ldr 1 12 #x88) (b85-save-res 145 1) ; 2
  (b85-cb-wr 0 #x00030000) (b85-send-sync #x6C)
  (b85-cb-wr 0 #x00040000) (b85-send-sync #x6C)
  (b85-ldr 1 12 #x88) (b85-save-res 146 1) ; 0

  ;; nim:s: Initialize -> CheckSysUpdateAvailable (0) -> StartDownload -> GetProgress -> Cancel -> State (3)
  (b85-cb-wr 0 #x00290000) (b85-send-sync #x70)
  (b85-cb-wr 0 #x00020000) (b85-send-sync #x70)
  (b85-ldr 1 12 #x88) (b85-save-res 149 1) ; 0
  (b85-cb-wr 0 #x000B00C0) (b85-cb-wr 1 #x00030800) (b85-cb-wr 2 #x00040000)
  (b85-cb-wr 3 #x00100000) (b85-send-sync #x70)
  (b85-cb-wr 0 #x000C0000) (b85-send-sync #x70)
  (b85-ldr 1 12 #x88) (b85-save-res 150 1) ; 1
  (b85-ldr 1 12 #x90) (b85-save-res 151 1) ; #x00100000
  (b85-cb-wr 0 #x000D0000) (b85-send-sync #x70)
  (b85-cb-wr 0 #x00130080) (b85-cb-wr 1 #x00030800) (b85-cb-wr 2 #x00040000) (b85-send-sync #x70)
  (b85-ldr 1 12 #x88) (b85-save-res 152 1) ; 3

  ;; mcu::HWC: GetFwVerHigh (3), GetBatteryLevel (100), SetSoundVolume(48)->GetSoundVolume(48), ReadRegister
  (b85-cb-wr 0 #x000F0000) (b85-send-sync #x74)
  (b85-ldr 1 12 #x88) (b85-save-res 155 1) ; 3
  (b85-cb-wr 0 #x00050000) (b85-send-sync #x74)
  (b85-ldr 1 12 #x88) (b85-save-res 156 1) ; 100
  (b85-cb-wr 0 #x000C0040) (b85-cb-wr 1 48) (b85-send-sync #x74)
  (b85-cb-wr 0 #x000B0000) (b85-send-sync #x74)
  (b85-ldr 1 12 #x88) (b85-save-res 157 1) ; 48
  (b85-cb-wr 0 #x00010082) (b85-cb-wr 1 #x09) (b85-cb-wr 2 2)
  (b85-cb-wr 3 #x0000002C) (b85-cb-wr 4 +b85-mcu-buf+) (b85-send-sync #x74)
  (b85-ldr 1 12 #x84) (b85-save-res 158 1) ; +ok+

  ;; ns:s: LaunchTitle (pid #x21) -> TerminateApplication
  (b85-cb-wr 0 #x000200C0) (b85-cb-wr 1 #x00030800) (b85-cb-wr 2 #x00040000)
  (b85-cb-wr 3 1) (b85-send-sync #x78)
  (b85-ldr 1 12 #x88) (b85-save-res 161 1) ; #x21
  (b85-cb-wr 0 #x00030000) (b85-send-sync #x78)
  (b85-ldr 1 12 #x84) (b85-save-res 162 1) ; +ok+

  ;; err:f: direct ConnectToPort("err:f") -> SetUserString("B85ERR") -> CloseHandle
  (b85-mov32 1 +b85-str-err+)
  (b85-svc #x2D)
  (b85-save-res 163 0)                  ; +ok+
  (b85-str 1 10 #x7C)                   ; hErr
  (b85-save-res 164 1)                  ; non-zero
  (b85-cb-wr 0 #x00020042) (b85-cb-wr 1 6) (b85-cb-wr 2 #x0000006A)
  (b85-cb-wr 3 +b85-err-str+) (b85-send-sync #x7C)
  (b85-ldr 1 12 #x84) (b85-save-res 165 1) ; +ok+
  (b85-ldr 0 10 #x7C) (b85-svc #x23) (b85-save-res 166 0) ; +ok+

  ;; Close Pillar 3 handles
  (b85-close-state-handle #x78) (b85-close-state-handle #x74) (b85-close-state-handle #x70)
  (b85-close-state-handle #x6C) (b85-close-state-handle #x68) (b85-close-state-handle #x64)
  (b85-close-state-handle #x60) (b85-close-state-handle #x5C) (b85-close-state-handle #x54)
  (b85-close-state-handle #x4C) (b85-close-state-handle #x48) (b85-close-state-handle #x44)
  (b85-close-state-handle #x40) (b85-close-state-handle #x3C) (b85-close-state-handle #x38)
  (b85-close-state-handle #x34) (b85-close-state-handle #x30)
  nil)

;;; ---- Pillar 4 Emitter: Applets, FS & Hardware Services (APT:U, fs:USER, Lcd, pm, pxi, ir:u) ----

(defun b85-emit-pillar4 ()
  ;; Open Pillar 4 services via srv:
  (b85-get-service #x3A545041 #x00000055 5 #x80 170 171) ; "APT:U"
  (b85-get-service #x553A7366 #x00524553 7 #x90 186 187) ; "fs:USER"
  (b85-get-service #x3A707367 #x64634C3A 8 #x98 198 199) ; "gsp::Lcd"
  (b85-get-service #x613A6D70 #x00007070 6 #x9C 204 205) ; "pm:app"
  (b85-get-service #x3A697870 #x00766564 7 #xA0 211 212) ; "pxi:dev"
  (b85-get-service #x753A7269 #x00000000 4 #xA4 217 218) ; "ir:u"

  ;; APT:U: Initialize (#x300) -> Enable -> ReceiveParameter (startup wakeup)
  (b85-cb-wr 0 #x00020080) (b85-cb-wr 1 #x300) (b85-cb-wr 2 0) (b85-send-sync #x80)
  (b85-ldr 1 12 #x84) (b85-save-res 172 1) ; +ok+
  (b85-ldr 1 12 #x8C) (b85-str 1 10 #x84)  ; hAptNotif
  (b85-ldr 1 12 #x90) (b85-str 1 10 #x88)  ; hAptParam
  (b85-cb-wr 0 #x00030040) (b85-cb-wr 1 0) (b85-send-sync #x80)
  (b85-ldr 1 12 #x84) (b85-save-res 173 1) ; +ok+
  (b85-set-recv0 +b85-apt-recv1+ #x400)
  (b85-cb-wr 0 #x000D0080) (b85-cb-wr 1 #x300) (b85-cb-wr 2 #x400) (b85-send-sync #x80)
  (b85-ldr 1 12 #x8C) (b85-save-res 174 1) ; signal = 1

  ;; Mii Selector (#x402): Preload -> GetAppletInfo -> StartLibraryApplet -> ReceiveParameter
  (b85-cb-wr 0 #x00160040) (b85-cb-wr 1 #x402) (b85-send-sync #x80)
  (b85-ldr 1 12 #x84) (b85-save-res 175 1) ; +ok+
  (b85-cb-wr 0 #x00060040) (b85-cb-wr 1 #x402) (b85-send-sync #x80)
  (b85-ldr 1 12 #x98) (b85-save-res 176 1) ; loaded = 1
  (b85-cb-wr 0 #x001E0084) (b85-cb-wr 1 #x402) (b85-cb-wr 2 #x104)
  (b85-cb-wr 3 0) (b85-cb-wr 4 0) (b85-cb-wr 5 (logior (ash #x104 14) 2))
  (b85-cb-wr 6 +b85-mii-cfg+) (b85-send-sync #x80)
  (b85-ldr 1 12 #x84) (b85-save-res 177 1) ; +ok+
  (b85-set-recv0 +b85-apt-recv1+ #x400)
  (b85-cb-wr 0 #x000D0080) (b85-cb-wr 1 #x300) (b85-cb-wr 2 #x400) (b85-send-sync #x80)
  (b85-ldr 1 12 #x88) (b85-save-res 178 1) ; sender = #x402
  (b85-ldr 1 12 #x90) (b85-save-res 179 1) ; size = #x84

  ;; Software Keyboard (#x401): CreateMemoryBlock -> Prepare -> Start -> ReceiveParameter
  (b85-mov-imm 0 3) (b85-mov32 1 +b85-swkbd-blk+) (b85-mov32 2 #x1000) (b85-mov-imm 3 3)
  (b85-svc #x1E)
  (b85-save-res 180 0)                  ; +ok+
  (b85-str 1 10 #x8C) (b85-save-res 181 1) ; hSwkbdBlk
  (b85-cb-wr 0 #x00180040) (b85-cb-wr 1 #x401) (b85-send-sync #x80)
  (b85-ldr 1 12 #x84) (b85-save-res 182 1) ; +ok+
  (b85-cb-wr 0 #x001E0084) (b85-cb-wr 1 #x401) (b85-cb-wr 2 #x400)
  (b85-cb-wr 3 0) (b85-cb-wr-state 4 #x8C) (b85-cb-wr 5 (logior (ash #x400 14) 2))
  (b85-cb-wr 6 +b85-swkbd-cfg+) (b85-send-sync #x80)
  (b85-ldr 1 12 #x84) (b85-save-res 183 1) ; +ok+
  (b85-set-recv0 +b85-apt-recv2+ #x400)
  (b85-cb-wr 0 #x000D0080) (b85-cb-wr 1 #x300) (b85-cb-wr 2 #x400) (b85-send-sync #x80)
  (b85-ldr 1 12 #x88) (b85-save-res 184 1) ; sender = #x401
  (b85-ldr 1 12 #x90) (b85-save-res 185 1) ; size = #x400

  ;; fs:USER: Initialize, SetPriority/GetPriority, Set/GetSaveDataSecureValue, OpenFileDirectly Mii RomFS Read
  (b85-cb-wr 0 #x08010002) (b85-cb-wr 1 #x20) (b85-cb-wr 2 0) (b85-send-sync #x90)
  (b85-ldr 1 12 #x84) (b85-save-res 188 1) ; +ok+
  (b85-cb-wr 0 #x08620040) (b85-cb-wr 1 2) (b85-send-sync #x90)
  (b85-cb-wr 0 #x08630000) (b85-send-sync #x90)
  (b85-ldr 1 12 #x88) (b85-save-res 189 1) ; 2
  (b85-cb-wr 0 #x086C0140) (b85-cb-wr 1 #xCAFEBABE) (b85-cb-wr 2 #x00000085)
  (b85-cb-wr 3 3) (b85-cb-wr 4 0) (b85-cb-wr 5 0) (b85-send-sync #x90)
  (b85-cb-wr 0 #x086B00C0) (b85-cb-wr 1 0) (b85-cb-wr 2 0) (b85-cb-wr 3 3) (b85-send-sync #x90)
  (b85-ldr 1 12 #x88) (b85-save-res 190 1) ; exists = 1
  (b85-ldr 1 12 #x90) (b85-save-res 191 1) ; lo = #xCAFEBABE
  (b85-ldr 1 12 #x94) (b85-save-res 192 1) ; hi = #x00000085
  (b85-cb-wr 0 #x08030204) (b85-cb-wr 1 0) (b85-cb-wr 2 #x2345678A)
  (b85-cb-wr 3 2) (b85-cb-wr 4 16) (b85-cb-wr 5 2) (b85-cb-wr 6 20)
  (b85-cb-wr 7 1) (b85-cb-wr 8 0)
  (b85-cb-wr 9 (logior (ash 16 14) (ash 2 10) 2)) (b85-cb-wr 10 +b85-fs-ar-path+)
  (b85-cb-wr 11 (logior (ash 20 14) 2)) (b85-cb-wr 12 +b85-fs-file-path+)
  (b85-send-sync #x90)
  (b85-ldr 1 12 #x84) (b85-save-res 193 1) ; +ok+
  (b85-ldr 1 12 #x8C) (b85-str 1 10 #x94) (b85-save-res 194 1) ; hFile
  (b85-cb-wr 0 #x08040000) (b85-send-sync #x94)
  (b85-ldr 1 12 #x88) (b85-save-res 195 1) ; size > 0
  (b85-cb-wr 0 #x080200C2) (b85-cb-wr 1 0) (b85-cb-wr 2 0) (b85-cb-wr 3 16)
  (b85-cb-wr 4 (logior (ash 16 4) #xC)) (b85-cb-wr 5 +b85-fs-rd-buf+) (b85-send-sync #x94)
  (b85-ldr 1 12 #x88) (b85-save-res 196 1) ; 16
  (b85-cb-wr 0 #x08080000) (b85-send-sync #x94)
  (b85-ldr 1 12 #x84) (b85-save-res 197 1) ; +ok+
  (b85-close-state-handle #x94)

  ;; gsp::Lcd: GetVendors (1), SetBrightness(top=5)->GetBrightness(5), GetLuminance(100), PowerOnAllBacklights
  (b85-cb-wr 0 #x000F0000) (b85-send-sync #x98)
  (b85-ldr 1 12 #x88) (b85-save-res 200 1) ; 1
  (b85-cb-wr 0 #x00110080) (b85-cb-wr 1 1) (b85-cb-wr 2 5) (b85-send-sync #x98)
  (b85-cb-wr 0 #x00130040) (b85-cb-wr 1 0) (b85-send-sync #x98)
  (b85-ldr 1 12 #x88) (b85-save-res 201 1) ; 5
  (b85-cb-wr 0 #x00140040) (b85-cb-wr 1 0) (b85-send-sync #x98)
  (b85-ldr 1 12 #x88) (b85-save-res 202 1) ; 100
  (b85-cb-wr 0 #x000A0000) (b85-send-sync #x98)
  (b85-ldr 1 12 #x84) (b85-save-res 203 1) ; +ok+

  ;; pm:app: Get/SetAppResourceLimit (32->64), Set/GetFIRMLaunchParams, LaunchTitle (#x31), TerminateApplication
  (b85-cb-wr 0 #x000B0000) (b85-send-sync #x9C)
  (b85-ldr 1 12 #x88) (b85-save-res 206 1) ; 32
  (b85-cb-wr 0 #x000A0080) (b85-cb-wr 1 0) (b85-cb-wr 2 64) (b85-send-sync #x9C)
  (b85-cb-wr 0 #x000B0000) (b85-send-sync #x9C)
  (b85-ldr 1 12 #x88) (b85-save-res 207 1) ; 64
  (b85-cb-wr 0 #x00090042) (b85-cb-wr 1 8) (b85-cb-wr 2 (logior (ash 8 4) #xA))
  (b85-cb-wr 3 +b85-pm-in+) (b85-send-sync #x9C)
  (b85-cb-wr 0 #x00070042) (b85-cb-wr 1 8) (b85-cb-wr 2 (logior (ash 8 4) #xC))
  (b85-cb-wr 3 +b85-pm-out+) (b85-send-sync #x9C)
  (b85-ldr 1 12 #x84) (b85-save-res 208 1) ; +ok+
  (b85-cb-wr 0 #x00010140) (b85-cb-wr 1 #x00040000) (b85-cb-wr 2 #x00001234)
  (b85-cb-wr 3 1) (b85-cb-wr 4 0) (b85-cb-wr 5 0) (b85-send-sync #x9C)
  (b85-ldr 1 12 #x88) (b85-save-res 209 1) ; #x31
  (b85-cb-wr 0 #x00030000) (b85-send-sync #x9C)
  (b85-ldr 1 12 #x84) (b85-save-res 210 1) ; +ok+

  ;; pxi:dev: Write/ReadHostIO, StartReceive/Send/Receive, SendBuffer/ReceiveBuffer, GetCardHeader
  (b85-cb-wr 0 #x00020080) (b85-cb-wr 1 5) (b85-cb-wr 2 #xCAFE8501) (b85-send-sync #xA0)
  (b85-cb-wr 0 #x00010040) (b85-cb-wr 1 5) (b85-send-sync #xA0)
  (b85-ldr 1 12 #x88) (b85-save-res 213 1) ; #xCAFE8501
  (b85-cb-wr 0 #x00030000) (b85-send-sync #xA0)
  (b85-cb-wr 0 #x00060040) (b85-cb-wr 1 #x12348585) (b85-send-sync #xA0)
  (b85-cb-wr 0 #x00050000) (b85-send-sync #xA0)
  (b85-ldr 1 12 #x88) (b85-save-res 214 1) ; #x12348585
  (b85-cb-wr 0 #x00080042) (b85-cb-wr 1 8) (b85-cb-wr 2 (logior (ash 8 4) #xA))
  (b85-cb-wr 3 +b85-pxi-in+) (b85-send-sync #xA0)
  (b85-cb-wr 0 #x00090042) (b85-cb-wr 1 8) (b85-cb-wr 2 (logior (ash 8 4) #xC))
  (b85-cb-wr 3 +b85-pxi-out+) (b85-send-sync #xA0)
  (b85-ldr 1 12 #x88) (b85-save-res 215 1) ; 8
  (b85-cb-wr 0 #x000B0042) (b85-cb-wr 1 16) (b85-cb-wr 2 (logior (ash 16 4) #xC))
  (b85-cb-wr 3 +b85-pxi-hdr+) (b85-send-sync #xA0)
  (b85-ldr 1 12 #x84) (b85-save-res 216 1) ; +ok+

  ;; ir:u: InitializeIrNop, Get/SetBitRate (3->5), GetSendEvent, SendIrNop, GetSendSizeFreeAndUsed, Clear, Finalize
  (b85-cb-wr 0 #x00010000) (b85-send-sync #xA4)
  (b85-cb-wr 0 #x00190000) (b85-send-sync #xA4)
  (b85-ldr 1 12 #x88) (b85-save-res 219 1) ; 3
  (b85-cb-wr 0 #x00180040) (b85-cb-wr 1 5) (b85-send-sync #xA4)
  (b85-cb-wr 0 #x00190000) (b85-send-sync #xA4)
  (b85-ldr 1 12 #x88) (b85-save-res 220 1) ; 5
  (b85-cb-wr 0 #x000B0000) (b85-send-sync #xA4)
  (b85-ldr 1 12 #x8C) (b85-str 1 10 #xA8) (b85-save-res 221 1) ; hIruTxEvt
  (b85-cb-wr 0 #x000D0042) (b85-cb-wr 1 8) (b85-cb-wr 2 (logior (ash 8 4) #xA))
  (b85-cb-wr 3 +b85-iru-tx+) (b85-send-sync #xA4)
  (b85-ldr 1 12 #x84) (b85-save-res 222 1) ; +ok+
  (b85-cb-wr 0 #x00160000) (b85-send-sync #xA4)
  (b85-ldr 1 12 #x88) (b85-save-res 223 1) ; 248
  (b85-ldr 1 12 #x8C) (b85-save-res 224 1) ; 8
  (b85-cb-wr 0 #x00040000) (b85-send-sync #xA4)
  (b85-cb-wr 0 #x00160000) (b85-send-sync #xA4)
  (b85-ldr 1 12 #x88) (b85-save-res 225 1) ; 256
  (b85-cb-wr 0 #x00020000) (b85-send-sync #xA4)
  (b85-ldr 1 12 #x84) (b85-save-res 226 1) ; +ok+

  ;; Close Pillar 4 handles
  (b85-close-state-handle #xA8) (b85-close-state-handle #xA4) (b85-close-state-handle #xA0)
  (b85-close-state-handle #x9C) (b85-close-state-handle #x98) (b85-close-state-handle #x90)
  (b85-close-state-handle #x8C) (b85-close-state-handle #x88) (b85-close-state-handle #x84)
  (b85-close-state-handle #x80)
  nil)

;;; ---- Main ARM11 Guest Program ------------------------------------------------------------------

(defun b85-build-main ()
  (b85-org +b85-code-base+)
  ;; R10 = +b85-state+, R12 = TLS base (via CP15 TPIDRURO)
  (b85-mov32 10 +b85-state+)
  (b85-mrc-tls 12)

  ;; Pillar 1: Memory, Info SVCs & ISA
  (b85-emit-pillar1)

  ;; ConnectToPort("srv:") + RegisterClient
  (b85-mov32 1 +b85-str-srv+)
  (b85-svc #x2D)
  (b85-save-res 35 0)                   ; +ok+
  (b85-str 1 10 #x04)                   ; hSrv
  (b85-save-res 36 1)
  (b85-cb-wr 0 #x00010002) (b85-cb-wr 1 #x20) (b85-cb-wr 2 0) (b85-send-sync #x04)
  (b85-save-res 37 0)                   ; SVC rc = +ok+
  (b85-ldr 1 12 #x84) (b85-save-res 38 1) ; IPC rc = +ok+

  ;; Pillars 2, 3, 4
  (b85-emit-pillar2)
  (b85-emit-pillar3)
  (b85-emit-pillar4)

  ;; Close srv: handle & ExitProcess(0)
  (b85-close-state-handle #x04)
  (b85-mov-imm 0 0)
  (b85-svc #x03)
  nil)

;;; ---- Test Harness & Verification ---------------------------------------------------------------

(defun b85-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b85-fail* (+ *b85-fail* 1)))
  nil)

(defun b85-check-nz (code got)
  (declare (type u32 code got))
  (when (= got 0)
    (say 0 "FAIL #" (udec code) ": expected non-zero, got 0")
    (setq *b85-fail* (+ *b85-fail* 1)))
  nil)

(defun b85-check-ne (code got bad)
  (declare (type u32 code got bad))
  (when (= got bad)
    (say 0 "FAIL #" (udec code) ": expected != " (hex bad 8) ", got equal")
    (setq *b85-fail* (+ *b85-fail* 1)))
  nil)

(defun b85-res (slot)
  (declare (type u32 slot))
  (rd32 (+ +b85-res-base+ (* slot 4))))

(defun run-hle-live-arm11-full-os-grand-milestone-batch85 ()
  (setq *b85-fail* 0 *fmt-verbose* 0 *main-prio* #x30)
  (stage-reset)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  ;; Map code, state/buffers, stacks, TLS, shared page, and fc-alloc-backed mic shared buffer
  (ctr-map +b85-code-base+ #x20000 +ms-static+ (logior +perm-r+ +perm-x+))
  (ctr-map +b85-state+ #x8000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +b85-stacks-base+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +shared-page+ #x1000 +ms-static+ +perm-r+)
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (fc-alloc +b85-mic-buf+ #x2000 0)
  (ctr-map +b85-mic-buf+ #x2000 +ms-private+ (logior +perm-r+ +perm-w+))
  (host-mem-zero +b85-state+ #x8000)
  (host-mem-zero +b85-mic-buf+ #x2000)
  ;; Populate "srv:\0", "err:f\0", and sentinel in +b85-ac-buf+
  (wr32 +b85-str-srv+ #x3A767273) (wr8 (+ +b85-str-srv+ 4) 0)
  (wr32 +b85-str-err+ #x3A727265) (wr8 (+ +b85-str-err+ 4) #x66) (wr8 (+ +b85-str-err+ 5) 0)
  (wr32 +b85-ac-buf+ #xDEADBEEF)
  ;; Populate ps:ps AES plaintext ("XSPE-B85-AES-OK!")
  (wr32 +b85-ps-plain+ #x45505358)
  (wr32 (+ +b85-ps-plain+ 4) #x3538422D)
  (wr32 (+ +b85-ps-plain+ 8) #x5345412D)
  (wr32 (+ +b85-ps-plain+ 12) #x214B4F2D)
  ;; Populate boss:U task ID ("B85TASK1"), HTTP URL ("http://127.0.0.1/\0")
  (wr32 +b85-boss-task+ #x54353842) (wr32 (+ +b85-boss-task+ 4) #x314B5341)
  (wr32 +b85-http-url+ #x70747468) (wr32 (+ +b85-http-url+ 4) #x312F2F3A)
  (wr32 (+ +b85-http-url+ 8) #x302E3732) (wr32 (+ +b85-http-url+ 12) #x312E302E)
  (wr8 (+ +b85-http-url+ 16) #x2F) (wr8 (+ +b85-http-url+ 17) 0)
  ;; Populate news:u header/message & err:f user string ("B85ERR\0")
  (wr32 +b85-news-hdr+ #x3538424E) (wr32 (+ +b85-news-hdr+ 4) #x5244485F)
  (wr32 +b85-news-msg+ #x3538424E) (wr32 (+ +b85-news-msg+ 4) #x47534D5F)
  (wr32 +b85-err-str+ #x45353842) (wr16 (+ +b85-err-str+ 4) #x5252) (wr8 (+ +b85-err-str+ 6) 0)
  ;; Populate Mii Selector config (#x104 bytes, magic #x13DE28CF at +0x100) & swkbd config ("HI")
  (wr32 (+ +b85-mii-cfg+ #x100) #x13DE28CF)
  (wr32 (+ +b85-swkbd-cfg+ 4) 1) (wr32 (+ +b85-swkbd-cfg+ 8) 0)
  (wr16 (+ +b85-swkbd-cfg+ #x20) 8) (wr32 (+ +b85-swkbd-cfg+ #x120) #x100)
  (wr16 (+ +b85-swkbd-blk+ #x100) #x0048) (wr16 (+ +b85-swkbd-blk+ #x102) #x0049)
  (wr16 (+ +b85-swkbd-blk+ #x104) 0)
  ;; Populate Mii NCCH archive path (#x0004009B00010202), pm:app/pxi:dev/ir:u buffers
  (wr32 +b85-fs-ar-path+ #x00010202) (wr32 (+ +b85-fs-ar-path+ 4) #x0004009B)
  (wr32 +b85-pm-in+ #x4D524946) (wr32 (+ +b85-pm-in+ 4) #x35384250)
  (wr32 +b85-pxi-in+ #x38495850) (wr32 (+ +b85-pxi-in+ 4) #x35465542)
  (wr32 +b85-iru-tx+ #x41445249) (wr32 (+ +b85-iru-tx+ 4) #x58543538)

  ;; Emit Thumb-1 subroutine & unified live ARM11 program, then run to ExitProcess(0)
  (b85-build-thumb-fn)
  (b85-build-main)
  (b85-check 0 (if (< *b85-pc* +b85-thumb-fn+) 1 0) 1)
  (ctr-start +b85-code-base+ #x0801F000)
  (let* ((rc (cpu-run *next-vblank*))
         (t0-lo (b85-res 17)) (t0-hi (b85-res 18))
         (t1-lo (b85-res 19)) (t1-hi (b85-res 20))
         (tick-adv (if (or (> t1-hi t0-hi) (and (= t1-hi t0-hi) (> t1-lo t0-lo))) 1 0))
         (exp-lin-off (wrap 32 (- +fcram-phys+ *linear-base*))))
    (declare (type u32 rc t0-lo t0-hi t1-lo t1-hi tick-adv exp-lin-off))
    ;; Execution health
    (b85-check 1 rc +cpu-stop+)
    (b85-check 2 *cpu-faulted* 0)
    (b85-check 3 (wrap 32 *exit-code*) 0)

    ;; Pillar 1: Memory, Info SVCs & ISA
    (b85-check 10 (b85-res 0) +ok+)
    (b85-check 11 (b85-res 1) +b85-heap-alloc+)
    (b85-check 12 (b85-res 2) #xB850A11C)
    (b85-check 13 (b85-res 3) +ok+)
    (b85-check 14 (b85-res 4) 3)
    (b85-check 15 (b85-res 5) +ms-private+)
    (b85-check 16 (b85-res 6) +ok+)
    (b85-check 17 (b85-res 7) 1)
    (b85-check 18 (b85-res 8) +ms-private+)
    (b85-check 19 (b85-res 9) +ok+)
    (b85-check 20 (b85-res 10) +ms-free+)
    (b85-check 21 (b85-res 11) +ok+)
    (b85-check 22 (if (>= (b85-res 12) *linear-base*) 1 0) 1)
    (b85-check 23 (b85-res 13) #x11EA8585)
    (b85-check 24 (b85-res 14) +ms-continuous+)
    (b85-check 25 (b85-res 15) +ok+)
    (b85-check 26 (b85-res 16) +ms-free+)
    (b85-check 27 tick-adv 1)
    (b85-check 28 (b85-res 21) +ok+)
    (b85-check 29 (if (>= (b85-res 22) #x2000) 1 0) 1)
    (b85-check 30 (b85-res 23) +ok+)
    (b85-check 31 (b85-res 24) exp-lin-off)
    (b85-check 32 (b85-res 25) +ok+)
    (b85-check 33 (b85-res 26) (b85-res 27))
    (b85-check 34 (b85-res 26) +tls-base+)
    (b85-check 35 (b85-res 28) #x000050D4)
    (b85-check 36 (b85-res 29) #x40B80000)
    (b85-check 37 (b85-res 30) #x40FC0000)
    (b85-check 38 (b85-res 31) #x40400000)
    (b85-check 39 (b85-res 32) #x00040000)
    (b85-check 40 (b85-res 33) #x40040000)

    ;; srv: init
    (b85-check 45 (b85-res 35) +ok+)
    (b85-check-nz 46 (b85-res 36))
    (b85-check 47 (b85-res 37) +ok+)
    (b85-check 48 (b85-res 38) +ok+)

    ;; Pillar 2: System & User Services
    (b85-check 50 (b85-res 40) +ok+) (b85-check-nz 51 (b85-res 41))
    (b85-check 52 (b85-res 42) +ok+) (b85-check 53 (b85-res 43) 1)
    (b85-check 54 (b85-res 44) #x00730078) (b85-check 55 (b85-res 45) 1)
    (b85-check 56 (b85-res 46) +ok+) (b85-check-nz 57 (b85-res 47))
    (b85-check 58 (b85-res 48) 1) (b85-check 59 (b85-res 49) 5)
    (b85-check 60 (b85-res 50) +ok+) (b85-check-nz 61 (b85-res 51))
    (b85-check 62 (b85-res 52) +ok+) (b85-check 63 (b85-res 53) 0) (b85-check 64 (b85-res 54) 0)
    (b85-check 65 (b85-res 55) +ok+) (b85-check-nz 66 (b85-res 56))
    (b85-check 67 (b85-res 57) +ok+) (b85-check 68 (b85-res 58) 2)
    (b85-check 69 (b85-res 59) +ok+) (b85-check 70 (b85-res 60) 0)
    (b85-check 71 (b85-res 61) +ok+) (b85-check-nz 72 (b85-res 62))
    (b85-check 73 (b85-res 63) #x00730078) (b85-check 74 (b85-res 64) #x00650070)
    (b85-check 75 (b85-res 65) 0)
    (b85-check 76 (b85-res 66) +ok+) (b85-check-nz 77 (b85-res 67))
    (b85-check 78 (b85-res 68) 1) (b85-check 79 (b85-res 69) 1) (b85-check 80 (b85-res 70) #x00030800)
    (b85-check 81 (b85-res 71) +ok+) (b85-check-nz 82 (b85-res 72))
    (b85-check 83 (b85-res 73) +ok+) (b85-check-nz 84 (b85-res 74))
    (b85-check 85 (b85-res 75) +ok+) (b85-check 86 (b85-res 76) #x5A)
    (b85-check 87 (b85-res 77) 1) (b85-check 88 (b85-res 78) 0) (b85-check 89 (b85-res 79) +ok+)

    ;; Pillar 3: Network, Media & Crypto Services
    (b85-check 100 (b85-res 80) +ok+) (b85-check-nz 101 (b85-res 81))
    (b85-check 102 (b85-res 82) #x1337C0DE) (b85-check 103 (b85-res 83) +ok+)
    (b85-check 104 (b85-res 84) #x11223345) (b85-check-ne 105 (rd32 +b85-ps-cipher+) #x45505358)
    (b85-check 106 (b85-res 85) +ok+)
    (b85-check 107 (rd32 +b85-ps-dec+) #x45505358)
    (b85-check 108 (rd32 (+ +b85-ps-dec+ 4)) #x3538422D)
    (b85-check 109 (rd32 (+ +b85-ps-dec+ 8)) #x5345412D)
    (b85-check 110 (rd32 (+ +b85-ps-dec+ 12)) #x214B4F2D)
    (b85-check 111 (b85-res 86) +ok+) (b85-check-nz 112 (b85-res 87))
    (b85-check 113 (b85-res 88) +ok+) (b85-check 114 (b85-res 89) +ok+)
    (b85-check 115 (b85-res 90) 1) (b85-check 116 (rd32 +b85-boss-list+) #x54353842)
    (b85-check 117 (b85-res 91) 0)
    (b85-check 118 (b85-res 92) +ok+) (b85-check-nz 119 (b85-res 93))
    (b85-check 120 (b85-res 94) 1) (b85-check-nz 121 (b85-res 95))
    (b85-check 122 (b85-res 96) +ok+) (b85-check-nz 123 (b85-res 97))
    (b85-check 124 (b85-res 98) 1) (b85-check 125 (b85-res 99) 0)
    (b85-check 126 (b85-res 100) +ok+) (b85-check-nz 127 (b85-res 101))
    (b85-check 128 (b85-res 102) 0) (b85-check 129 (b85-res 103) 2560) (b85-check 130 (b85-res 104) +ok+)
    (b85-check 131 (b85-res 105) +ok+) (b85-check-nz 132 (b85-res 106))
    (b85-check 133 (b85-res 107) +ok+) (b85-check 134 (b85-res 108) 0) (b85-check 135 (b85-res 109) +ok+)
    (b85-check 136 (b85-res 110) +ok+) (b85-check-nz 137 (b85-res 111))
    (b85-check 138 (b85-res 112) +ok+) (b85-check 139 (b85-res 113) 1)
    (b85-check 140 (b85-res 114) +ok+) (b85-check 141 (b85-res 115) +ok+)
    (b85-check 142 (b85-res 116) +ok+) (b85-check-nz 143 (b85-res 117))
    (b85-check 144 (b85-res 118) +ok+) (b85-check 145 (b85-res 119) 1) (b85-check 146 (b85-res 120) +ok+)
    (b85-check 147 (b85-res 121) +ok+) (b85-check-nz 148 (b85-res 122))
    (b85-check 149 (b85-res 123) 1) (b85-check 150 (b85-res 124) 0)
    (b85-check 151 (b85-res 125) +ok+) (b85-check-nz 152 (b85-res 126))
    (b85-check 153 (b85-res 127) 0) (b85-check 154 (b85-res 128) +ok+)
    (b85-check 155 (b85-res 129) 1) (b85-check 156 (b85-res 130) 16)
    (b85-check 157 (rd32 +b85-news-out+) #x3538424E)
    (b85-check 158 (b85-res 131) +ok+) (b85-check-nz 159 (b85-res 132))
    (b85-check 160 (b85-res 133) +ok+) (b85-check 161 (b85-res 134) 1) (b85-check 162 (b85-res 135) #x80000001)
    (b85-check 163 (b85-res 136) +ok+) (b85-check-nz 164 (b85-res 137))
    (b85-check 165 (b85-res 138) 1) (b85-check 166 (b85-res 139) 42) (b85-check 167 (b85-res 140) #x43AF0000)
    (b85-check 168 (b85-res 141) +ok+) (b85-check-nz 169 (b85-res 142))
    (b85-check 170 (b85-res 143) 0) (b85-check 171 (b85-res 144) 1)
    (b85-check 172 (b85-res 145) 2) (b85-check 173 (b85-res 146) 0)
    (b85-check 174 (b85-res 147) +ok+) (b85-check-nz 175 (b85-res 148))
    (b85-check 176 (b85-res 149) 0) (b85-check 177 (b85-res 150) 1)
    (b85-check 178 (b85-res 151) #x00100000) (b85-check 179 (b85-res 152) 3)
    (b85-check 180 (b85-res 153) +ok+) (b85-check-nz 181 (b85-res 154))
    (b85-check 182 (b85-res 155) 3) (b85-check 183 (b85-res 156) 100)
    (b85-check 184 (b85-res 157) 48) (b85-check 185 (b85-res 158) +ok+)
    (b85-check 186 (rd8 +b85-mcu-buf+) 48) (b85-check 187 (rd8 (+ +b85-mcu-buf+ 1)) #x29)
    (b85-check 188 (b85-res 159) +ok+) (b85-check-nz 189 (b85-res 160))
    (b85-check 190 (b85-res 161) #x21) (b85-check 191 (b85-res 162) +ok+)
    (b85-check 192 (b85-res 163) +ok+) (b85-check-nz 193 (b85-res 164))
    (b85-check 194 (b85-res 165) +ok+) (b85-check 195 (b85-res 166) +ok+)
    (b85-check 196 *err-user-str-len* 6)
    (b85-check 197 *err-user-str-w0* #x45353842)
    (b85-check 198 *err-user-str-w1* #x00005252)

    ;; Pillar 4: Applets, FS & Hardware Services
    (b85-check 200 (b85-res 170) +ok+) (b85-check-nz 201 (b85-res 171))
    (b85-check 202 (b85-res 172) +ok+) (b85-check 203 (b85-res 173) +ok+) (b85-check 204 (b85-res 174) 1)
    (b85-check 205 (b85-res 175) +ok+) (b85-check 206 (b85-res 176) 1) (b85-check 207 (b85-res 177) +ok+)
    (b85-check 208 (b85-res 178) #x402) (b85-check 209 (b85-res 179) #x84)
    (b85-check 210 (rd32 +b85-apt-recv1+) 0)
    (b85-check 211 (rd32 (+ +b85-apt-recv1+ #x54)) #x00730078)
    (b85-check 212 (rd32 (+ +b85-apt-recv1+ #x58)) #x00650070)
    (b85-check-nz 213 (rd16 (+ +b85-apt-recv1+ #x6A)))
    (b85-check 214 (b85-res 180) +ok+) (b85-check-nz 215 (b85-res 181))
    (b85-check 216 (b85-res 182) +ok+) (b85-check 217 (b85-res 183) +ok+)
    (b85-check 218 (b85-res 184) #x401) (b85-check 219 (b85-res 185) #x400)
    (b85-check 220 (rd32 (+ +b85-apt-recv2+ #x138)) 2)
    (b85-check 221 (rd16 (+ +b85-apt-recv2+ #x148)) 2)
    (b85-check 222 (rd32 +b85-swkbd-blk+) #x00490048)
    (b85-check 223 (b85-res 186) +ok+) (b85-check-nz 224 (b85-res 187))
    (b85-check 225 (b85-res 188) +ok+) (b85-check 226 (b85-res 189) 2)
    (b85-check 227 (b85-res 190) 1) (b85-check 228 (b85-res 191) #xCAFEBABE)
    (b85-check 229 (b85-res 192) #x00000085)
    (b85-check 230 (b85-res 193) +ok+) (b85-check-nz 231 (b85-res 194))
    (b85-check-nz 232 (b85-res 195)) (b85-check 233 (b85-res 196) 16)
    (b85-check 234 (rd32 +b85-fs-rd-buf+) #x00000028)
    (b85-check 235 (rd32 (+ +b85-fs-rd-buf+ 4)) #x00000028)
    (b85-check 236 (rd32 (+ +b85-fs-rd-buf+ 8)) #x0000000C)
    (b85-check 237 (b85-res 197) +ok+)
    (b85-check 238 (b85-res 198) +ok+) (b85-check-nz 239 (b85-res 199))
    (b85-check 240 (b85-res 200) 1) (b85-check 241 (b85-res 201) 5)
    (b85-check 242 (b85-res 202) 100) (b85-check 243 (b85-res 203) +ok+)
    (b85-check 244 (b85-res 204) +ok+) (b85-check-nz 245 (b85-res 205))
    (b85-check 246 (b85-res 206) 32) (b85-check 247 (b85-res 207) 64)
    (b85-check 248 (b85-res 208) +ok+)
    (b85-check 249 (rd32 +b85-pm-out+) #x4D524946)
    (b85-check 250 (rd32 (+ +b85-pm-out+ 4)) #x35384250)
    (b85-check 251 (b85-res 209) #x31) (b85-check 252 (b85-res 210) +ok+)
    (b85-check 253 (b85-res 211) +ok+) (b85-check-nz 254 (b85-res 212))
    (b85-check 255 (b85-res 213) #xCAFE8501) (b85-check 256 (b85-res 214) #x12348585)
    (b85-check 257 (b85-res 215) 8)
    (b85-check 258 (rd32 +b85-pxi-out+) #x38495850)
    (b85-check 259 (rd32 (+ +b85-pxi-out+ 4)) #x35465542)
    (b85-check 260 (b85-res 216) +ok+) (b85-check 261 (rd32 +b85-pxi-hdr+) #x4453434E)
    (b85-check 262 (b85-res 217) +ok+) (b85-check-nz 263 (b85-res 218))
    (b85-check 264 (b85-res 219) 3) (b85-check 265 (b85-res 220) 5)
    (b85-check-nz 266 (b85-res 221)) (b85-check 267 (b85-res 222) +ok+)
    (b85-check 268 (b85-res 223) 248) (b85-check 269 (b85-res 224) 8)
    (b85-check 270 (b85-res 225) 256) (b85-check 271 (b85-res 226) +ok+)

    ;; Zero-Unknown Health
    (b85-check 280 *srv-standins* 0)
    (b85-check 281 *svc-unknown* 0)
    (b85-check 282 *ipc-unknown-count* 0)
    (b85-check 283 *ipc-todo-count* 0))
  (say 0 "ctr_hle_live_arm11_full_os_grand_milestone_batch85: " (udec *b85-fail*) " failures")
  (if (= *b85-fail* 0) 0 1))

(unless (= (run-hle-live-arm11-full-os-grand-milestone-batch85) 0)
  (error "ctr_hle_live_arm11_full_os_grand_milestone_batch85 failed"))
