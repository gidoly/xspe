;;;; wii_hle_ppc_bt_stm_fs_di_batch192.lisp - Wii/GC HLE/MLE Batch 192:
;;;;   Live Broadway PPC32 guest execution driving Hollywood IPC (0xCD000000/0xCD000004)
;;;;   and GameCube/Wii DVD Hardware DI MMIO (0xCC006000):
;;;;     1) /dev/usb/oh1/57e/305 (Wii Bluetooth): IOS_Open, USBV0 CTRLMSG (ioctlv 0) +
;;;;        INTRMSG (ioctlv 2) for HCI_Reset (0x0C03), HCI_Read_BD_ADDR (0x1009),
;;;;        HCI_Read_Buffer_Size (0x1005), verify deterministic HCI Command Complete
;;;;        event bytes, IOS_Close.
;;;;     2) /dev/stm/immediate: IOS_Open, GET_IDLEMODE (#x3001), SET_IDLEMODE (#x4001),
;;;;        VIDIMMING (#x5001), GET_VIDIMMING (#x5002), SET_LEDMODE (#x2005),
;;;;        LEDFLASH (#x6001), READVER (#x7001), IOS_Close.
;;;;     3) /dev/fs: ISFS_CREATEFILE (#x09) /tmp/b192_a.bin, IOS_Open, IOS_Write (8 bytes),
;;;;        ISFS_GETFILESTATS (#x0B), IOS_Close, ISFS_RENAME (#x08) -> /tmp/b192_b.bin,
;;;;        IOS_Open, IOS_Read back verifying exact bytes, IOS_Close, ISFS_DELETE (#x07),
;;;;        verify IOS_Open returns -106 (FFFFFF96 ENOENT).
;;;;     4) DI MMIO (0xCC006000): live PPC32 reads of DISR (+0x00), DICVR (+0x04),
;;;;        DICFG (+0x24) with zero unknown/unmapped MMIO accesses.
;;;;     5) Write done marker B192D00E, verify unk=0 and unmap=0.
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
(defun ppc-lhz (rd d ra)
  (logior (ash 40 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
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

;; Helper: emit IOS_Read(fd in r24, buf-pa, len) -> result in r4
(defun emit-ipc-read (buf-pa len)
  (emit (ppc-li 4 3))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit-li32 4 buf-pa)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 len))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call))

;; Helper: emit IOS_Write(fd in r24, buf-pa, len) -> result in r4
(defun emit-ipc-write (buf-pa len)
  (emit (ppc-li 4 4))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit-li32 4 buf-pa)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 len))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call))

;; Helper: emit IOS_Ioctl(fd in r24, ioctl, in-pa, in-len, out-pa, out-len) -> result in r4
(defun emit-ipc-ioctl (ioctl in-pa in-len out-pa out-len)
  (emit (ppc-li 4 6))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit (ppc-li 4 ioctl))
  (emit (ppc-stw 4 #x0C 23))
  (emit-li32 4 in-pa)
  (emit (ppc-stw 4 #x10 23))
  (emit (ppc-li 4 in-len))
  (emit (ppc-stw 4 #x14 23))
  (emit-li32 4 out-pa)
  (emit (ppc-stw 4 #x18 23))
  (emit (ppc-li 4 out-len))
  (emit (ppc-stw 4 #x1C 23))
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

;; Helper: emit BT CTRLMSG (3-byte HCI cmd word in cmd-be) + INTRMSG pop into 0x400280
(defun emit-bt-hci-cmd (cmd-be)
  (emit-li32 4 cmd-be)
  (emit (ppc-stw 4 #x200 23))
  (emit-li32 4 #x00400200)
  (emit (ppc-stw 4 #x300 23))
  (emit (ppc-li 4 3))
  (emit (ppc-stw 4 #x304 23))
  (emit-ipc-ioctlv 0 1 0 #x00400300)
  ;; Clear output buffer first 16 bytes for clean event verification
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x280 23))
  (emit (ppc-stw 4 #x284 23))
  (emit (ppc-stw 4 #x288 23))
  (emit (ppc-stw 4 #x28C 23))
  ;; INTRMSG (ioctlv 2, in=2, out=1): vec[2] = (0x00400280, 32)
  (emit-li32 4 #x00400280)
  (emit (ppc-stw 4 #x310 23))
  (emit (ppc-li 4 32))
  (emit (ppc-stw 4 #x314 23))
  (emit-ipc-ioctlv 2 2 1 #x00400300))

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

;; Zero result buffer (0x5000..0x50FF) and IPC workspace (0x400000..0x4007FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 512)
  (gc-write32 (+ #x00400000 (ash i 2)) 0))

;; Write device and NAND path strings in IPC workspace
(write-cstr #x00400100 "/dev/usb/oh1/57e/305")
(write-cstr #x00400120 "/dev/stm/immediate")
(write-cstr #x00400140 "/dev/fs")
(write-cstr #x00400160 "/tmp/b192_a.bin")
(write-cstr #x00400180 "/tmp/b192_b.bin")

;; Pre-populate FSAttr struct (76 bytes) at 0x00400400 for ISFS_CREATEFILE
(gc-write32 #x00400400 0)        ; uid = 0
(gc-write16 #x00400404 0)        ; gid = 0
(write-cstr #x00400406 "/tmp/b192_a.bin")
(gc-write8  #x00400446 3)        ; owner_perm = RW
(gc-write8  #x00400447 3)        ; group_perm = RW
(gc-write8  #x00400448 3)        ; other_perm = RW
(gc-write8  #x00400449 0)        ; attr = 0

;; Pre-populate ISFS_RENAME pair (128 bytes) at 0x00400480: src -> dst
(write-cstr #x00400480 "/tmp/b192_a.bin")
(write-cstr #x004004C0 "/tmp/b192_b.bin")

;; Assemble live Broadway PPC32 guest program at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit-li32 14 #x80005000)         ; r14 = result buffer VA 0x80005000
(emit-li32 20 #xCC006000)         ; r20 = DI regs VA 0xCC006000
(emit-li32 21 #xCD000000)         ; r21 = Hollywood IPC regs VA 0xCD000000
(emit-li32 22 #x00400000)         ; r22 = IPC req block PA 0x00400000
(emit-li32 23 #x80400000)         ; r23 = IPC req block VA 0x80400000

;; ============================================================================
;; Part 1: Live PPC32 /dev/usb/oh1/57e/305 (Wii Bluetooth HCI Reset/BD_ADDR/BufSz)
;; ============================================================================
(emit-ipc-open #x00400100 0)
(emit (ppc-addi 24 4 0))          ; r24 = bt-fd

;; 1a. HCI_Reset (0x0C03) -> 03 0C 00 -> evt (6): 0E 04 01 03 0C 00
(emit-bt-hci-cmd #x030C0000)
(emit (ppc-stw 4 #x00 14))        ; evt len = 6
(emit (ppc-lwz 4 #x280 23))
(emit (ppc-stw 4 #x04 14))        ; 0E040103
(emit (ppc-lhz 4 #x284 23))
(emit (ppc-stw 4 #x08 14))        ; 00000C00

;; 1b. HCI_Read_BD_ADDR (0x1009) -> 09 10 00 -> evt (12): 0E 0A 01 09 10 00 01 00 00 1D 19 00
(emit-bt-hci-cmd #x09100000)
(emit (ppc-stw 4 #x0C 14))        ; evt len = 12
(emit (ppc-lwz 4 #x280 23))
(emit (ppc-stw 4 #x10 14))        ; 0E0A0109
(emit (ppc-lwz 4 #x284 23))
(emit (ppc-stw 4 #x14 14))        ; 10000100
(emit (ppc-lwz 4 #x288 23))
(emit (ppc-stw 4 #x18 14))        ; 001D1900

;; 1c. HCI_Read_Buffer_Size (0x1005) -> 05 10 00 -> evt (13): 0E 0B 01 05 10 00 53 01 40 0A 00 00 00
(emit-bt-hci-cmd #x05100000)
(emit (ppc-stw 4 #x1C 14))        ; evt len = 13
(emit (ppc-lwz 4 #x280 23))
(emit (ppc-stw 4 #x20 14))        ; 0E0B0105
(emit (ppc-lwz 4 #x284 23))
(emit (ppc-stw 4 #x24 14))        ; 10005301
(emit (ppc-lwz 4 #x288 23))
(emit (ppc-stw 4 #x28 14))        ; 400A0000

(emit-ipc-close)
(emit (ppc-stw 4 #x2C 14))        ; bt close = 0

;; ============================================================================
;; Part 2: Live PPC32 /dev/stm/immediate
;; ============================================================================
(emit-ipc-open #x00400120 0)
(emit (ppc-addi 24 4 0))          ; r24 = stm-fd

;; 2a. IOCTL_STM_GET_IDLEMODE (#x3001) -> 0
(emit-ipc-ioctl #x3001 0 0 #x00400280 4)
(emit (ppc-stw 4 #x30 14))
(emit (ppc-lwz 4 #x280 23))
(emit (ppc-stw 4 #x34 14))

;; 2b. IOCTL_STM_SET_IDLEMODE (#x4001, 1) -> 0, read back -> 1
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x200 23))
(emit-ipc-ioctl #x4001 #x00400200 4 #x00400280 4)
(emit (ppc-stw 4 #x38 14))
(emit-ipc-ioctl #x3001 0 0 #x00400280 4)
(emit (ppc-lwz 4 #x280 23))
(emit (ppc-stw 4 #x3C 14))

;; 2c. IOCTL_STM_VIDIMMING (#x5001, 1) -> 0, GET_VIDIMMING (#x5002) -> 1
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x200 23))
(emit-ipc-ioctl #x5001 #x00400200 4 #x00400280 4)
(emit (ppc-stw 4 #x40 14))
(emit-ipc-ioctl #x5002 0 0 #x00400280 4)
(emit (ppc-lwz 4 #x280 23))
(emit (ppc-stw 4 #x44 14))

;; 2d. IOCTL_STM_SET_LEDMODE (#x2005, 1) & LEDFLASH (#x6001, 1) & READVER (#x7001)
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x200 23))
(emit-ipc-ioctl #x2005 #x00400200 4 #x00400280 4)
(emit (ppc-stw 4 #x48 14))
(emit-ipc-ioctl #x6001 #x00400200 4 #x00400280 4)
(emit (ppc-stw 4 #x4C 14))
(emit-ipc-ioctl #x7001 0 0 #x00400280 4)
(emit (ppc-stw 4 #x50 14))
(emit (ppc-lwz 4 #x280 23))
(emit (ppc-stw 4 #x54 14))

(emit-ipc-close)
(emit (ppc-stw 4 #x58 14))        ; stm close = 0

;; ============================================================================
;; Part 3: Live PPC32 /dev/fs (Create / Write / GetFileStats / Rename / Read / Delete / ENOENT)
;; ============================================================================
(emit-ipc-open #x00400140 0)
(emit (ppc-addi 25 4 0))          ; r25 = fs-fd
(emit (ppc-addi 24 4 0))          ; r24 = fs-fd

;; 3a. ISFS_CREATEFILE (#x09) /tmp/b192_a.bin
(emit-ipc-ioctl #x09 #x00400400 76 0 0)
(emit (ppc-stw 4 #x5C 14))

;; 3b. Open /tmp/b192_a.bin, write 8-byte payload DEADBEEF 12345678
(emit-ipc-open #x00400160 3)
(emit (ppc-addi 24 4 0))          ; r24 = file-fd
(emit-li32 4 #xDEADBEEF)
(emit (ppc-stw 4 #x500 23))
(emit-li32 4 #x12345678)
(emit (ppc-stw 4 #x504 23))
(emit-ipc-write #x00400500 8)
(emit (ppc-stw 4 #x60 14))        ; written = 8

;; 3c. ISFS_GETFILESTATS (#x0B) on open file FD -> size=8, pos=8
(emit-ipc-ioctl #x0B 0 0 #x00400280 8)
(emit (ppc-stw 4 #x64 14))        ; res = 0
(emit (ppc-lwz 4 #x280 23))
(emit (ppc-stw 4 #x68 14))        ; size = 8
(emit (ppc-lwz 4 #x284 23))
(emit (ppc-stw 4 #x6C 14))        ; pos = 8
(emit-ipc-close)
(emit (ppc-stw 4 #x70 14))        ; file close = 0

;; 3d. ISFS_RENAME (#x08) /tmp/b192_a.bin -> /tmp/b192_b.bin
(emit (ppc-addi 24 25 0))         ; r24 = fs-fd
(emit-ipc-ioctl #x08 #x00400480 128 0 0)
(emit (ppc-stw 4 #x74 14))        ; rename = 0

;; 3e. Open /tmp/b192_b.bin, read back 8 bytes and verify exact payload
(emit-ipc-open #x00400180 1)
(emit (ppc-addi 24 4 0))          ; r24 = file-fd
(emit-ipc-read #x00400520 8)
(emit (ppc-stw 4 #x78 14))        ; read = 8
(emit (ppc-lwz 4 #x520 23))
(emit (ppc-stw 4 #x7C 14))        ; DEADBEEF
(emit (ppc-lwz 4 #x524 23))
(emit (ppc-stw 4 #x80 14))        ; 12345678
(emit-ipc-close)

;; 3f. ISFS_DELETE (#x07) /tmp/b192_b.bin, close /dev/fs
(emit (ppc-addi 24 25 0))         ; r24 = fs-fd
(emit-ipc-ioctl #x07 #x00400180 64 0 0)
(emit (ppc-stw 4 #x84 14))        ; delete = 0
(emit-ipc-close)
(emit (ppc-stw 4 #x88 14))        ; fs close = 0

;; 3g. Re-open deleted /tmp/b192_b.bin -> FFFFFF96 (-106 ENOENT)
(emit-ipc-open #x00400180 1)
(emit (ppc-stw 4 #x8C 14))

;; ============================================================================
;; Part 4: Live PPC32 DI MMIO (0xCC006000)
;; ============================================================================
(emit (ppc-lwz 4 #x00 20))        ; DISR
(emit (ppc-stw 4 #x90 14))
(emit (ppc-lwz 4 #x04 20))        ; DICVR
(emit (ppc-stw 4 #x94 14))
(emit (ppc-lwz 4 #x24 20))        ; DICFG
(emit (ppc-stw 4 #x98 14))

;; Completion marker + spin
(emit-li32 4 #xB192D00E)
(emit (ppc-stw 4 #x9C 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 guest
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 4000)
                   (/= (gc-read32 #x0000509C) #xB192D00E))
        do (gc-step-one *cpu* 1)
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (format t "bt: rst=~D/~A~A bda=~D/~A~A~A bufsz=~D/~A~A~A close=~D~%"
          (gc-read32 #x00005000)
          (hex (gc-read32 #x00005004) 8)
          (hex (gc-read32 #x00005008) 4)
          (gc-read32 #x0000500C)
          (hex (gc-read32 #x00005010) 8)
          (hex (gc-read32 #x00005014) 8)
          (hex (gc-read32 #x00005018) 8)
          (gc-read32 #x0000501C)
          (hex (gc-read32 #x00005020) 8)
          (hex (gc-read32 #x00005024) 8)
          (hex (gc-read32 #x00005028) 8)
          (gc-read32 #x0000502C))
  (format t "stm: idle=~D/~D->~D/~D dim=~D/~D led=~D flash=~D ver=~D/~D close=~D~%"
          (gc-read32 #x00005030)
          (gc-read32 #x00005034)
          (gc-read32 #x00005038)
          (gc-read32 #x0000503C)
          (gc-read32 #x00005040)
          (gc-read32 #x00005044)
          (gc-read32 #x00005048)
          (gc-read32 #x0000504C)
          (gc-read32 #x00005050)
          (gc-read32 #x00005054)
          (gc-read32 #x00005058))
  (format t "fs: create=~D wr=~D stat=~D/~D/~D close=~D ren=~D rd=~D/~A~A del=~D/~D enoent=~A~%"
          (gc-read32 #x0000505C)
          (gc-read32 #x00005060)
          (gc-read32 #x00005064)
          (gc-read32 #x00005068)
          (gc-read32 #x0000506C)
          (gc-read32 #x00005070)
          (gc-read32 #x00005074)
          (gc-read32 #x00005078)
          (hex (gc-read32 #x0000507C) 8)
          (hex (gc-read32 #x00005080) 8)
          (gc-read32 #x00005084)
          (gc-read32 #x00005088)
          (hex (gc-read32 #x0000508C) 8))
  (format t "di: disr=~A dicvr=~A dicfg=~A~%"
          (hex (gc-read32 #x00005090) 8)
          (hex (gc-read32 #x00005094) 8)
          (hex (gc-read32 #x00005098) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x0000509C) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch192: done~%"))
