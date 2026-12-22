;;;; wii_hle_ppc_wiimote_acl_crypto_batch193.lisp - Wii/GC HLE/MLE Batch 193:
;;;;   Live Broadway PPC32 guest execution driving Hollywood IPC (0xCD000000/0xCD000004)
;;;;   and Hollywood MMIO (0xCD000034..0xCD000214):
;;;;     1) /dev/usb/oh1/57e/305 (Wii Bluetooth ACL/L2CAP + Wiimote HID input report):
;;;;        HCI_Create_Connection (0x0405), L2CAP Connection Request on PSM 0x0011 (HID Ctrl)
;;;;        and PSM 0x0013 (HID Intr), host-injected Wiimote button report 0x30 (0x0808),
;;;;        verify live PPC32 reads exact ACL/L2CAP/HID bytes, IOS_Close.
;;;;     2) /dev/aes & /dev/sha (Hollywood crypto IPC):
;;;;        AES-128-CBC encrypt/decrypt round-trip (NIST SP 800-38A F.2.1, 32 bytes),
;;;;        SHA-1("abc") streaming init/final digest verification.
;;;;     3) /dev/es (Ticket / Title / View / Device Cert lifecycle):
;;;;        ES_GETDEVICEID, ES_GETDEVICE_CERT, ES_GETVIEWCNT, ES_GETVIEWS,
;;;;        ES_ADDTICKET, ES_ADDTITLESTART, ES_ADDTITLEFINISH, ES_GETTITLESCNT,
;;;;        ES_DELETETITLE, IOS_Close.
;;;;     4) Hollywood MMIO (0xCD000034..0xCD000214):
;;;;        HW_PPCIRQMASK, HW_ARMIRQMASK, HW_AHBPROT, HW_GPIOB_OUT, HW_GPIOB_IN, HW_VERSION.
;;;;     5) Write done marker B193D00E, verify unk=0 and unmap=0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun ppc-lis (rd imm)
  (logior (ash 15 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-li (rd imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-addi (rd ra imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-ori (ra rs imm)
  (logior (ash 24 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))

;; Helper: emit synchronous Hollywood IPC submit of req-pa in r22, result loaded into r4
(defun emit-ipc-call ()
  (emit (ppc-stw 22 #x00 21))  ; HW_IPC_PPCMSG = PA 0x00400000
  (emit (ppc-li 4 #x01))       ; X1 = submit request
  (emit (ppc-stw 4 #x04 21))   ; HW_IPC_PPCCTRL = X1
  (emit (ppc-lwz 4 #x04 23))   ; read reply result at VA 0x80400004
  (emit (ppc-li 5 #x06))       ; W1C Y2 (bit 1) | Y1 (bit 2)
  (emit (ppc-stw 5 #x04 21)))  ; HW_IPC_PPCCTRL = Y2 | Y1

;; Helper: emit IOS_Open(path-pa, mode) -> result in r4
(defun emit-ipc-open (path-pa mode)
  (emit (ppc-li 4 1))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x08 23))
  (emit-li32 4 path-pa)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 mode))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call))

;; Helper: emit IOS_Close(fd in r24) -> result in r4
(defun emit-ipc-close ()
  (emit (ppc-li 4 2))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit-ipc-call))

;; Helper: emit IOS_Ioctlv(fd in r24, ioctl, in-cnt, out-cnt, vec-pa) -> result in r4
(defun emit-ipc-ioctlv (ioctl in-cnt out-cnt vec-pa)
  (emit (ppc-li 4 7))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit (ppc-li 4 ioctl))
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 in-cnt))
  (emit (ppc-stw 4 #x10 23))
  (emit (ppc-li 4 out-cnt))
  (emit (ppc-stw 4 #x14 23))
  (emit-li32 4 vec-pa)
  (emit (ppc-stw 4 #x18 23))
  (emit-ipc-call))

;; Helper: emit set-vec(idx, ptr-pa, len) at vec base 0x400300 (r23 + 0x300)
(defun emit-set-vec (idx ptr-pa len)
  (let ((off (+ #x300 (* idx 8))))
    (emit-li32 4 ptr-pa)
    (emit (ppc-stw 4 off 23))
    (emit (ppc-li 4 len))
    (emit (ppc-stw 4 (+ off 4) 23))))

;; Helper: emit BT INTRMSG pop into 0x400280 (len 32) -> bytes read in r4
(defun emit-bt-intr-pop ()
  (emit-set-vec 0 #x00400211 1)
  (emit-set-vec 1 #x00400214 2)
  (emit-set-vec 2 #x00400280 32)
  (emit-ipc-ioctlv 2 2 1 #x00400300))

;; Helper: emit BT BLKMSG OUT (ep 0x02) of pkt-pa, pkt-len
(defun emit-bt-blk-out (pkt-pa pkt-len)
  (emit-set-vec 0 #x00400210 1)
  (emit-set-vec 1 #x00400214 2)
  (emit-set-vec 2 pkt-pa pkt-len)
  (emit-ipc-ioctlv 1 3 0 #x00400300))

;; Helper: emit BT BLKMSG IN (ep 0x82) into 0x400280 (max 32) -> bytes read in r4
(defun emit-bt-blk-in ()
  (emit-set-vec 0 #x00400211 1)
  (emit-set-vec 1 #x00400214 2)
  (emit-set-vec 2 #x00400280 32)
  (emit-ipc-ioctlv 1 2 1 #x00400300))

(defun write-cstr (pa s)
  (let ((n (length s)))
    (dotimes (i n)
      (gc-write8 (+ pa i) (char-code (char s i))))
    (gc-write8 (+ pa n) 0))
  nil)

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80004000)
(dol-boot)

;; Zero result buffer (0x5000..0x50FF) and IPC workspace (0x400000..0x400FFF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 1024)
  (gc-write32 (+ #x00400000 (ash i 2)) 0))

;; Device path strings
(write-cstr #x00400100 "/dev/usb/oh1/57e/305")
(write-cstr #x00400120 "/dev/aes")
(write-cstr #x00400140 "/dev/sha")
(write-cstr #x00400160 "/dev/es")

;; BT endpoint bytes and L2CAP Connection Request packets
(gc-write8 #x00400210 #x02)       ; EP OUT 0x02
(gc-write8 #x00400211 #x82)       ; EP IN  0x82
;; L2CAP Conn Req for HID Control (PSM=0x0011, SCID=0x0080, ident=0x01)
(gc-write32 #x00400220 #x0B200C00)
(gc-write32 #x00400224 #x08000100)
(gc-write32 #x00400228 #x02010400)
(gc-write32 #x0040022C #x11008000)
;; L2CAP Conn Req for HID Interrupt (PSM=0x0013, SCID=0x0081, ident=0x02)
(gc-write32 #x00400240 #x0B200C00)
(gc-write32 #x00400244 #x08000100)
(gc-write32 #x00400248 #x02020400)
(gc-write32 #x0040024C #x13008100)

;; AES-128-CBC NIST SP 800-38A F.2.1 key, IV, plaintext (32 bytes)
(gc-write32 #x00400400 #x2B7E1516)
(gc-write32 #x00400404 #x28AED2A6)
(gc-write32 #x00400408 #xABF71588)
(gc-write32 #x0040040C #x09CF4F3C)
(gc-write32 #x00400420 #x00010203)
(gc-write32 #x00400424 #x04050607)
(gc-write32 #x00400428 #x08090A0B)
(gc-write32 #x0040042C #x0C0D0E0F)
(gc-write32 #x00400440 #x6BC1BEE2)
(gc-write32 #x00400444 #x2E409F96)
(gc-write32 #x00400448 #xE93D7E11)
(gc-write32 #x0040044C #x7393172A)
(gc-write32 #x00400450 #xAE2D8A57)
(gc-write32 #x00400454 #x1E03AC9C)
(gc-write32 #x00400458 #x9EB76FAC)
(gc-write32 #x0040045C #x45AF8E51)

;; SHA-1 input "abc"
(gc-write8 #x00400500 #x61)
(gc-write8 #x00400501 #x62)
(gc-write8 #x00400502 #x63)

;; ES test title ID 00010001-42313933 ("B193") in TID buffer, Ticket (+0x1DC), and TMD (+0x18C)
(gc-write32 #x00400600 #x00010001)
(gc-write32 #x00400604 #x42313933)
(gc-write32 #x00400BDC #x00010001)
(gc-write32 #x00400BE0 #x42313933)
(gc-write32 #x00400E8C #x00010001)
(gc-write32 #x00400E90 #x42313933)

;; Assemble live Broadway PPC32 guest program at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit-li32 14 #x80005000)         ; r14 = result buffer VA 0x80005000
(emit-li32 21 #xCD000000)         ; r21 = Hollywood MMIO VA 0xCD000000
(emit-li32 22 #x00400000)         ; r22 = IPC req block PA 0x00400000
(emit-li32 23 #x80400000)         ; r23 = IPC req block VA 0x80400000

;; ============================================================================
;; Part 1: Live PPC32 /dev/usb/oh1/57e/305 (ACL/L2CAP + Wiimote HID 0x30)
;; ============================================================================
(emit-ipc-open #x00400100 0)
(emit (ppc-addi 24 4 0))          ; r24 = bt-fd

;; 1a. HCI_Create_Connection (0x0405 -> 05 04 00)
(emit-li32 4 #x05040000)
(emit (ppc-stw 4 #x200 23))
(emit-set-vec 0 #x00400200 3)
(emit-ipc-ioctlv 0 1 0 #x00400300)
;; Pop Command Status (6 bytes)
(emit-bt-intr-pop)
;; Pop Connection Complete (13 bytes)
(emit-bt-intr-pop)
(emit (ppc-stw 4 #x00 14))        ; len = 13
(emit (ppc-lwz 4 #x280 23))
(emit (ppc-stw 4 #x04 14))        ; 030B000B

;; 1b. Open L2CAP HID Control (PSM 0x0011, SCID 0x0080)
(emit-bt-blk-out #x00400220 16)
(emit-bt-blk-in)
(emit (ppc-stw 4 #x08 14))        ; len = 20
(emit (ppc-lwz 4 #x28C 23))
(emit (ppc-stw 4 #x0C 14))        ; 40008000 (dcid=0x0040, scid=0x0080)

;; 1c. Open L2CAP HID Interrupt (PSM 0x0013, SCID 0x0081)
(emit-bt-blk-out #x00400240 16)
(emit-bt-blk-in)
(emit (ppc-stw 4 #x10 14))        ; len = 20
(emit (ppc-lwz 4 #x28C 23))
(emit (ppc-stw 4 #x14 14))        ; 41008100 (dcid=0x0041, scid=0x0081)

;; 1d. Receive host-injected Wiimote HID Input Report 0x30 (buttons 0x0808)
(emit-bt-blk-in)
(emit (ppc-stw 4 #x18 14))        ; len = 12
(emit (ppc-lwz 4 #x280 23))
(emit (ppc-stw 4 #x1C 14))        ; 0B200800
(emit (ppc-lwz 4 #x284 23))
(emit (ppc-stw 4 #x20 14))        ; 04008100
(emit (ppc-lwz 4 #x288 23))
(emit (ppc-stw 4 #x24 14))        ; A1300808

(emit-ipc-close)
(emit (ppc-stw 4 #x28 14))        ; bt close = 0

;; ============================================================================
;; Part 2: Live PPC32 /dev/aes (AES-128-CBC) & /dev/sha (SHA-1)
;; ============================================================================
(emit-ipc-open #x00400120 0)
(emit (ppc-addi 24 4 0))          ; r24 = aes-fd

;; Encrypt (#x02): in=[pt, key], out=[ct, iv]
(emit-set-vec 0 #x00400440 32)
(emit-set-vec 1 #x00400400 16)
(emit-set-vec 2 #x00400460 32)
(emit-set-vec 3 #x00400420 16)
(emit-ipc-ioctlv #x02 2 2 #x00400300)
(emit (ppc-stw 4 #x30 14))        ; enc res = 0
(emit (ppc-lwz 4 #x460 23))
(emit (ppc-stw 4 #x34 14))        ; 7649ABAC
(emit (ppc-lwz 4 #x464 23))
(emit (ppc-stw 4 #x38 14))        ; 8119B246
(emit (ppc-lwz 4 #x470 23))
(emit (ppc-stw 4 #x3C 14))        ; 5086CB9B
(emit (ppc-lwz 4 #x47C 23))
(emit (ppc-stw 4 #x40 14))        ; 917678B2

;; Restore original IV and decrypt (#x03): in=[ct, key], out=[dec, iv]
(emit-li32 4 #x00010203)
(emit (ppc-stw 4 #x420 23))
(emit-li32 4 #x04050607)
(emit (ppc-stw 4 #x424 23))
(emit-li32 4 #x08090A0B)
(emit (ppc-stw 4 #x428 23))
(emit-li32 4 #x0C0D0E0F)
(emit (ppc-stw 4 #x42C 23))
(emit-set-vec 0 #x00400460 32)
(emit-set-vec 1 #x00400400 16)
(emit-set-vec 2 #x00400480 32)
(emit-set-vec 3 #x00400420 16)
(emit-ipc-ioctlv #x03 2 2 #x00400300)
(emit (ppc-stw 4 #x44 14))        ; dec res = 0
(emit (ppc-lwz 4 #x480 23))
(emit (ppc-stw 4 #x48 14))        ; 6BC1BEE2
(emit (ppc-lwz 4 #x49C 23))
(emit (ppc-stw 4 #x4C 14))        ; 45AF8E51

(emit-ipc-close)
(emit (ppc-stw 4 #x50 14))        ; aes close = 0

;; /dev/sha: SHA_INIT (#x00) + SHA_FINAL (#x02) on "abc"
(emit-ipc-open #x00400140 0)
(emit (ppc-addi 24 4 0))          ; r24 = sha-fd

(emit-set-vec 0 #x00400520 28)
(emit-ipc-ioctlv #x00 0 1 #x00400300)
(emit (ppc-stw 4 #x54 14))        ; sha init = 0

(emit-set-vec 0 #x00400500 3)
(emit-set-vec 1 #x00400520 28)
(emit-set-vec 2 #x00400540 20)
(emit-ipc-ioctlv #x02 1 2 #x00400300)
(emit (ppc-stw 4 #x58 14))        ; sha fin = 0
(emit (ppc-lwz 4 #x540 23))
(emit (ppc-stw 4 #x5C 14))        ; A9993E36
(emit (ppc-lwz 4 #x544 23))
(emit (ppc-stw 4 #x60 14))        ; 4706816A
(emit (ppc-lwz 4 #x548 23))
(emit (ppc-stw 4 #x64 14))        ; BA3E2571
(emit (ppc-lwz 4 #x54C 23))
(emit (ppc-stw 4 #x68 14))        ; 7850C26C
(emit (ppc-lwz 4 #x550 23))
(emit (ppc-stw 4 #x6C 14))        ; 9CD0D89D

(emit-ipc-close)
(emit (ppc-stw 4 #x70 14))        ; sha close = 0

;; ============================================================================
;; Part 3: Live PPC32 /dev/es (DeviceID / Cert / Views / Ticket / Title Lifecycle)
;; ============================================================================
(emit-ipc-open #x00400160 0)
(emit (ppc-addi 24 4 0))          ; r24 = es-fd

;; 3a. ES_GETDEVICEID (#x07)
(emit-set-vec 0 #x00400610 4)
(emit-ipc-ioctlv #x07 0 1 #x00400300)
(emit (ppc-stw 4 #x74 14))
(emit (ppc-lwz 4 #x610 23))
(emit (ppc-stw 4 #x78 14))        ; 04000001

;; 3b. ES_GETDEVICE_CERT (#x1E)
(emit-set-vec 0 #x00400800 384)
(emit-ipc-ioctlv #x1E 0 1 #x00400300)
(emit (ppc-stw 4 #x7C 14))
(emit (ppc-lwz 4 #x800 23))
(emit (ppc-stw 4 #x80 14))        ; 00010001

;; 3c. ES_GETVIEWCNT (#x12) + ES_GETVIEWS (#x13)
(emit-set-vec 0 #x00400610 4)
(emit-ipc-ioctlv #x12 0 1 #x00400300)
(emit (ppc-stw 4 #x84 14))
(emit (ppc-lwz 4 #x610 23))
(emit (ppc-stw 4 #x88 14))        ; 1

(emit-set-vec 0 #x00400700 216)
(emit-ipc-ioctlv #x13 0 1 #x00400300)
(emit (ppc-stw 4 #x8C 14))        ; 0

;; 3d. ES_ADDTICKET (#x01) + ES_ADDTITLESTART (#x02) + ES_ADDTITLEFINISH (#x06)
(emit-set-vec 0 #x00400A00 676)
(emit-ipc-ioctlv #x01 1 0 #x00400300)
(emit (ppc-stw 4 #x90 14))        ; 0

(emit-set-vec 0 #x00400D00 520)
(emit-ipc-ioctlv #x02 1 0 #x00400300)
(emit (ppc-stw 4 #x94 14))        ; 0

(emit-ipc-ioctlv #x06 0 0 #x00400300)
(emit (ppc-stw 4 #x98 14))        ; 0

;; 3e. ES_GETTITLESCNT (#x0E) -> 1, ES_DELETETITLE (#x22) -> 0
(emit-set-vec 0 #x00400610 4)
(emit-ipc-ioctlv #x0E 0 1 #x00400300)
(emit (ppc-lwz 4 #x610 23))
(emit (ppc-stw 4 #x9C 14))        ; 1

(emit-set-vec 0 #x00400600 8)
(emit-ipc-ioctlv #x22 1 0 #x00400300)
(emit (ppc-stw 4 #xA0 14))        ; 0

(emit-ipc-close)
(emit (ppc-stw 4 #xA4 14))        ; es close = 0

;; ============================================================================
;; Part 4: Live PPC32 Hollywood MMIO (0xCD000034..0xCD000214)
;; ============================================================================
(emit (ppc-lwz 4 #x034 21))       ; HW_PPCIRQMASK
(emit (ppc-stw 4 #xA8 14))
(emit (ppc-lwz 4 #x03C 21))       ; HW_ARMIRQMASK
(emit (ppc-stw 4 #xAC 14))
(emit (ppc-lwz 4 #x064 21))       ; HW_AHBPROT
(emit (ppc-stw 4 #xB0 14))
(emit (ppc-lwz 4 #x0C0 21))       ; HW_GPIOB_OUT
(emit (ppc-stw 4 #xB4 14))
(emit (ppc-lwz 4 #x0C8 21))       ; HW_GPIOB_IN
(emit (ppc-stw 4 #xB8 14))
(emit (ppc-lwz 4 #x214 21))       ; HW_VERSION
(emit (ppc-stw 4 #xBC 14))

;; Completion marker + spin
(emit-li32 4 #xB193D00E)
(emit (ppc-stw 4 #xC0 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 guest and inject Wiimote HID report once L2CAP intr is open
(let ((steps 0)
      (injected 0))
  (declare (type u32 steps injected))
  (loop while (and (< steps 8000)
                   (/= (gc-read32 #x000050C0) #xB193D00E))
        do (gc-step-one *cpu* 1)
           (when (and (= injected 0) (/= *bt-intr-scid* 0))
             (ios-bt-push-input-report #x0808)
             (setq injected 1))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (format t "bt-wm: cc=~D/~A ctrl=~D/~A intr=~D/~A rpt=~D/~A~A~A close=~D~%"
          (gc-read32 #x00005000)
          (hex (gc-read32 #x00005004) 8)
          (gc-read32 #x00005008)
          (hex (gc-read32 #x0000500C) 8)
          (gc-read32 #x00005010)
          (hex (gc-read32 #x00005014) 8)
          (gc-read32 #x00005018)
          (hex (gc-read32 #x0000501C) 8)
          (hex (gc-read32 #x00005020) 8)
          (hex (gc-read32 #x00005024) 8)
          (gc-read32 #x00005028))
  (format t "aes: enc=~D ct=~A~A..~A~A dec=~D rt=~A~A close=~D~%"
          (gc-read32 #x00005030)
          (hex (gc-read32 #x00005034) 8)
          (hex (gc-read32 #x00005038) 8)
          (hex (gc-read32 #x0000503C) 8)
          (hex (gc-read32 #x00005040) 8)
          (gc-read32 #x00005044)
          (hex (gc-read32 #x00005048) 8)
          (hex (gc-read32 #x0000504C) 8)
          (gc-read32 #x00005050))
  (format t "sha: init=~D fin=~D dig=~A~A~A~A~A close=~D~%"
          (gc-read32 #x00005054)
          (gc-read32 #x00005058)
          (hex (gc-read32 #x0000505C) 8)
          (hex (gc-read32 #x00005060) 8)
          (hex (gc-read32 #x00005064) 8)
          (hex (gc-read32 #x00005068) 8)
          (hex (gc-read32 #x0000506C) 8)
          (gc-read32 #x00005070))
  (format t "es: id=~D/~A cert=~D/~A view=~D/~D/~D add=~D/~D/~D cnt=~D del=~D close=~D~%"
          (gc-read32 #x00005074)
          (hex (gc-read32 #x00005078) 8)
          (gc-read32 #x0000507C)
          (hex (gc-read32 #x00005080) 8)
          (gc-read32 #x00005084)
          (gc-read32 #x00005088)
          (gc-read32 #x0000508C)
          (gc-read32 #x00005090)
          (gc-read32 #x00005094)
          (gc-read32 #x00005098)
          (gc-read32 #x0000509C)
          (gc-read32 #x000050A0)
          (gc-read32 #x000050A4))
  (format t "hw: ppcmsk=~A armmsk=~A ahb=~A gbo=~A gbi=~A ver=~A~%"
          (hex (gc-read32 #x000050A8) 8)
          (hex (gc-read32 #x000050AC) 8)
          (hex (gc-read32 #x000050B0) 8)
          (hex (gc-read32 #x000050B4) 8)
          (hex (gc-read32 #x000050B8) 8)
          (hex (gc-read32 #x000050BC) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x000050C0) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch193: done~%"))
