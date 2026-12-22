;;;; wii_hle_ppc_di_es_kbd_batch181.lisp - Wii/GC HLE/MLE Batch 181:
;;;;   Live Broadway PPC32 guest execution driving Hollywood IPC (0xCD000000/0xCD000004):
;;;;     1) /dev/di (WBFS 2-disc container, slot 1 = RMGP): IOS_Open,
;;;;        DVDLowInquiry (#x12), DVDLowReadDiskID (#x70 -> 524D4750),
;;;;        DVDLowUnencryptedRead (#x8D, 32 bytes @ 0 -> 524D4750), IOS_Close.
;;;;     2) /dev/es: IOS_Open, ES_GETDEVICEID (#x07 via ioctlv),
;;;;        ES_DIGETTICKETVIEW (#x1B via ioctlv), IOS_Close.
;;;;     3) /dev/usb/kbd: IOS_Open, IOS_Read attach (type 0) and key press
;;;;        (type 2, mod 02, keys 04/05), IOS_Ioctl #x00 set LED 05,
;;;;        IOS_Ioctl #x01 get LED (05), IOS_Close.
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
(defun ppc-lbz (rd d ra)
  (logior (ash 34 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stb (rs d ra)
  (logior (ash 38 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))

;; Helper: emit Hollywood IPC submit of req-pa in r22, result loaded into r4
(defun emit-ipc-call ()
  (emit (ppc-stw 22 #x00 21))  ; HW_IPC_PPCMSG = PA 0x00400000
  (emit (ppc-li 4 #x01))       ; X1 = submit request
  (emit (ppc-stw 4 #x04 21))   ; HW_IPC_PPCCTRL = X1
  (emit (ppc-lwz 4 #x04 23))   ; read reply result at VA 0x80400004
  (emit (ppc-li 5 #x06))       ; W1C Y2 (bit 1) | Y1 (bit 2)
  (emit (ppc-stw 5 #x04 21)))  ; HW_IPC_PPCCTRL = Y2 | Y1

(defun put-be16 (vec off v)
  (setf (aref vec off) (ldb (byte 8 8) v)
        (aref vec (+ off 1)) (ldb (byte 8 0) v)))
(defun put-be32 (vec off v)
  (setf (aref vec off) (ldb (byte 8 24) v)
        (aref vec (+ off 1)) (ldb (byte 8 16) v)
        (aref vec (+ off 2)) (ldb (byte 8 8) v)
        (aref vec (+ off 3)) (ldb (byte 8 0) v)))

(defun make-batch181-wbfs ()
  "build a valid 384 KiB (#x60000) 2-disc WBFS container: slot 0 = RMGE, slot 1 = RMGP"
  (let ((wbfs (make-array #x60000 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-be32 wbfs #x0000 +wbfs-magic+)
    (put-be32 wbfs #x0004 (ash #x60000 -9))
    (setf (aref wbfs #x0008) 9
          (aref wbfs #x0009) 16
          (aref wbfs #x000C) 1
          (aref wbfs #x000D) 1)
    ;; Slot 0 (disc_info_off = #x0200, wlba_off = #x0300)
    (put-be32 wbfs #x0200 #x524D4745)
    (put-be32 wbfs #x0218 +wii-magic+)
    (put-be16 wbfs (+ #x0300 (* 0 2)) 2)
    (put-be16 wbfs (+ #x0300 (* 4 2)) 1)
    (put-be16 wbfs (+ #x0300 (* 5 2)) 4)
    (put-be16 wbfs (+ #x0300 (* 6 2)) 5)
    ;; Slot 1 (disc_info_off = #x2800, wlba_off = #x2900)
    (put-be32 wbfs #x2800 #x524D4750)
    (put-be32 wbfs #x2818 +wii-magic+)
    (put-be16 wbfs (+ #x2900 (* 0 2)) 3)
    (put-be16 wbfs (+ #x2900 (* 4 2)) 1)
    (put-be16 wbfs (+ #x2900 (* 5 2)) 4)
    (put-be16 wbfs (+ #x2900 (* 6 2)) 5)
    ;; Physical block 2 (#x20000): Disc 0 header (RMGE)
    (put-be32 wbfs #x20000 #x524D4745)
    (put-be32 wbfs #x20018 +wii-magic+)
    ;; Physical block 3 (#x30000): Disc 1 header (RMGP)
    (put-be32 wbfs #x30000 #x524D4750)
    (put-be32 wbfs #x30018 +wii-magic+)
    ;; Physical block 1 (#x10000): shared partition table
    (put-be32 wbfs #x10000 1)
    (put-be32 wbfs #x10004 (ash #x40020 -2))
    (put-be32 wbfs #x10020 (ash #x50000 -2))
    (put-be32 wbfs #x10024 0)
    ;; Physical block 4 (#x40000): DATA partition header at logical 50000h
    (put-be32 wbfs #x401DC #x00010000)
    (put-be32 wbfs #x401E0 #x524D4745)
    (put-be32 wbfs #x402A4 #x200)
    (put-be32 wbfs #x402A8 (ash #x2C0 -2))
    (put-be32 wbfs #x402B8 (ash #x8000 -2))
    (put-be32 wbfs #x402BC (ash #x10000 -2))
    wbfs))

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80004000)
(dol-boot)

;; Zero result buffer (0x5000..0x50FF) and IPC workspace (0x400000..0x4007FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 512)
  (gc-write32 (+ #x00400000 (ash i 2)) 0))

;; Mount 2-disc WBFS container and open slot 1 (RMGP)
(let ((name "b181_multi"))
  (ref-host-file-put name (make-batch181-wbfs))
  (let ((nbuf (stage-alloc 128)))
    (dotimes (i (length name))
      (mem-write 8 (+ nbuf i) (char-code (char name i))))
    (let* ((h (host-file-open nbuf (length name)))
           (hu (wrap 32 h))
           (sz (the u64 (host-file-size hu))))
      (di-mount-handle hu sz)
      (wbfs-open-slot hu sz 1))))

;; Queue 2 /dev/usb/kbd events: attach (type 0) and key press (type 2, mod 02, keys 04/05)
(ios-kbd-push-event 0 0 0 0)
(ios-kbd-push-event 2 #x02 #x04 #x05)

;; Assemble live Broadway PPC32 guest program at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit-li32 14 #x80005000)         ; r14 = result buffer VA 0x80005000
(emit-li32 21 #xCD000000)         ; r21 = Hollywood IPC regs VA 0xCD000000
(emit-li32 22 #x00400000)         ; r22 = IPC req block PA 0x00400000
(emit-li32 23 #x80400000)         ; r23 = IPC req block VA 0x80400000

;; Populate device path strings in IPC workspace
;; "/dev/di\0" at +0x100
(emit-li32 4 #x2F646576) (emit (ppc-stw 4 #x100 23))
(emit-li32 4 #x2F646900) (emit (ppc-stw 4 #x104 23))
;; "/dev/es\0" at +0x120
(emit-li32 4 #x2F646576) (emit (ppc-stw 4 #x120 23))
(emit-li32 4 #x2F657300) (emit (ppc-stw 4 #x124 23))
;; "/dev/usb/kbd\0" at +0x140
(emit-li32 4 #x2F646576) (emit (ppc-stw 4 #x140 23))
(emit-li32 4 #x2F757362) (emit (ppc-stw 4 #x144 23))
(emit-li32 4 #x2F6B6264) (emit (ppc-stw 4 #x148 23))
(emit (ppc-li 4 0))      (emit (ppc-stw 4 #x14C 23))

;; ============================================================================
;; Part 1: Live PPC32 /dev/di (WBFS slot 1 = RMGP)
;; ============================================================================

;; 1a. IOS_Open("/dev/di", 0) -> r24 = di-fd
(emit (ppc-li 4 1))               ; cmd = IOS_Open
(emit (ppc-stw 4 #x00 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x08 23))
(emit-li32 4 #x00400100)
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit-ipc-call)
(emit (ppc-addi 24 4 0))          ; r24 = di-fd

;; 1b. DVDLowInquiry (#x12, out=0x00400220, len=32)
(emit (ppc-li 4 6))               ; cmd = IOS_Ioctl
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x12))
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit-li32 4 #x00400220)
(emit (ppc-stw 4 #x18 23))
(emit (ppc-li 4 32))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x00 14))        ; save inq rc at +0x00
(emit (ppc-lwz 4 #x220 23))
(emit (ppc-stw 4 #x04 14))        ; save inq word 0 at +0x04
(emit (ppc-lwz 4 #x224 23))
(emit (ppc-stw 4 #x08 14))        ; save inq word 1 at +0x08

;; 1c. DVDLowReadDiskID (#x70, out=0x00400220, len=32)
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x70))
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit-li32 4 #x00400220)
(emit (ppc-stw 4 #x18 23))
(emit (ppc-li 4 32))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x0C 14))        ; save id rc at +0x0C
(emit (ppc-lwz 4 #x220 23))
(emit (ppc-stw 4 #x10 14))        ; save disk ID at +0x10

;; 1d. DVDLowUnencryptedRead (#x8D, in=0x00400200 len=12, out=0x00400220 len=32)
(emit-li32 4 #x8D000000) (emit (ppc-stw 4 #x200 23))
(emit (ppc-li 4 32))     (emit (ppc-stw 4 #x204 23))
(emit (ppc-li 4 0))      (emit (ppc-stw 4 #x208 23))
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x8D))
(emit (ppc-stw 4 #x0C 23))
(emit-li32 4 #x00400200)
(emit (ppc-stw 4 #x10 23))
(emit (ppc-li 4 12))
(emit (ppc-stw 4 #x14 23))
(emit-li32 4 #x00400220)
(emit (ppc-stw 4 #x18 23))
(emit (ppc-li 4 32))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x14 14))        ; save unenc rc at +0x14
(emit (ppc-lwz 4 #x220 23))
(emit (ppc-stw 4 #x18 14))        ; save unenc word 0 at +0x18

;; 1e. IOS_Close(di-fd)
(emit (ppc-li 4 2))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x1C 14))        ; save di close rc at +0x1C

;; ============================================================================
;; Part 2: Live PPC32 /dev/es (ES_GETDEVICEID & ES_DIGETTICKETVIEW via ioctlv)
;; ============================================================================

;; 2a. IOS_Open("/dev/es", 0) -> r24 = es-fd
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x08 23))
(emit-li32 4 #x00400120)
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit-ipc-call)
(emit (ppc-addi 24 4 0))          ; r24 = es-fd

;; 2b. ES_GETDEVICEID (#x07, in_cnt=0, out_cnt=1, vec=0x00400300 -> 0x00400320 len=4)
(emit-li32 4 #x00400320) (emit (ppc-stw 4 #x300 23))
(emit (ppc-li 4 4))      (emit (ppc-stw 4 #x304 23))
(emit (ppc-li 4 7))               ; cmd = IOS_Ioctlv
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x07))
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))        ; in_cnt = 0
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x14 23))        ; out_cnt = 1
(emit-li32 4 #x00400300)
(emit (ppc-stw 4 #x18 23))        ; vec_pa
(emit-ipc-call)
(emit (ppc-stw 4 #x20 14))        ; save devid rc at +0x20
(emit (ppc-lwz 4 #x320 23))
(emit (ppc-stw 4 #x24 14))        ; save device id at +0x24

;; 2c. ES_DIGETTICKETVIEW (#x1B, in_cnt=0, out_cnt=1, vec=0x00400300 -> 0x00400340 len=216)
(emit-li32 4 #x00400340) (emit (ppc-stw 4 #x300 23))
(emit (ppc-li 4 216))    (emit (ppc-stw 4 #x304 23))
(emit (ppc-li 4 7))               ; cmd = IOS_Ioctlv
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x1B))
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))        ; in_cnt = 0
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x14 23))        ; out_cnt = 1
(emit-li32 4 #x00400300)
(emit (ppc-stw 4 #x18 23))        ; vec_pa
(emit-ipc-call)
(emit (ppc-stw 4 #x28 14))        ; save tikview rc at +0x28
(emit (ppc-lwz 4 #x350 23))       ; out0 + #x10 = tid-hi
(emit (ppc-stw 4 #x2C 14))
(emit (ppc-lwz 4 #x354 23))       ; out0 + #x14 = tid-lo
(emit (ppc-stw 4 #x30 14))
(emit (ppc-lwz 4 #x414 23))       ; out0 + #xD4 = mask
(emit (ppc-stw 4 #x34 14))

;; 2d. IOS_Close(es-fd)
(emit (ppc-li 4 2))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x38 14))        ; save es close rc at +0x38

;; ============================================================================
;; Part 3: Live PPC32 /dev/usb/kbd (attach, key press, LED set/get, close)
;; ============================================================================

;; 3a. IOS_Open("/dev/usb/kbd", 0) -> r24 = kbd-fd
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x08 23))
(emit-li32 4 #x00400140)
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit-ipc-call)
(emit (ppc-addi 24 4 0))          ; r24 = kbd-fd

;; 3b. IOS_Read(kbd-fd, 0x00400500, 16) -> attach (type 0)
(emit (ppc-li 4 3))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit-li32 4 #x00400500)
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 16))
(emit (ppc-stw 4 #x10 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x3C 14))        ; save r0 rc at +0x3C
(emit (ppc-lwz 4 #x500 23))
(emit (ppc-stw 4 #x40 14))        ; save r0 type at +0x40

;; 3c. IOS_Read(kbd-fd, 0x00400500, 16) -> key press (type 2, mod 02, keys 04/05)
(emit (ppc-li 4 3))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit-li32 4 #x00400500)
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 16))
(emit (ppc-stw 4 #x10 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x44 14))        ; save r1 rc at +0x44
(emit (ppc-lwz 4 #x500 23))
(emit (ppc-stw 4 #x48 14))        ; save r1 type at +0x48
(emit (ppc-lbz 4 #x508 23))       ; mod
(emit (ppc-stb 4 #x4C 14))
(emit (ppc-lbz 4 #x50A 23))       ; key 0
(emit (ppc-stb 4 #x4D 14))
(emit (ppc-lbz 4 #x50B 23))       ; key 1
(emit (ppc-stb 4 #x4E 14))

;; 3d. IOS_Ioctl(kbd-fd, #x00, 0x00400520, 1, 0, 0) set LED 0x05
(emit (ppc-li 4 #x05))
(emit (ppc-stb 4 #x520 23))
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x00))
(emit (ppc-stw 4 #x0C 23))
(emit-li32 4 #x00400520)
(emit (ppc-stw 4 #x10 23))
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x14 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x18 23))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x50 14))        ; save led set rc at +0x50

;; 3e. IOS_Ioctl(kbd-fd, #x01, 0, 0, 0x00400540, 1) get LED
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x01))
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit-li32 4 #x00400540)
(emit (ppc-stw 4 #x18 23))
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x1C 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x54 14))        ; save led get rc at +0x54
(emit (ppc-lbz 4 #x540 23))
(emit (ppc-stb 4 #x58 14))        ; save led value at +0x58

;; 3f. IOS_Close(kbd-fd)
(emit (ppc-li 4 2))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit-ipc-call)
(emit (ppc-stw 4 #x5C 14))        ; save kbd close rc at +0x5C

;; Completion marker + spin
(emit-li32 4 #xB181D00E)
(emit (ppc-stw 4 #x60 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 with take-interrupt + run-events until done
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 2000)
                   (/= (gc-read32 #x00005060) #xB181D00E))
        do (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (di-unmount)
  (wii-disc-reset)
  (format t "di: inq=~D/~A/~A id=~D/~A unenc=~D/~A close=~D~%"
          (gc-read32 #x00005000)
          (hex (gc-read32 #x00005004) 8)
          (hex (gc-read32 #x00005008) 8)
          (gc-read32 #x0000500C)
          (hex (gc-read32 #x00005010) 8)
          (gc-read32 #x00005014)
          (hex (gc-read32 #x00005018) 8)
          (gc-read32 #x0000501C))
  (format t "es: devid=~D/~A tikview=~D/~A/~A/~A close=~D~%"
          (gc-read32 #x00005020)
          (hex (gc-read32 #x00005024) 8)
          (gc-read32 #x00005028)
          (hex (gc-read32 #x0000502C) 8)
          (hex (gc-read32 #x00005030) 8)
          (hex (gc-read32 #x00005034) 8)
          (gc-read32 #x00005038))
  (format t "kbd: r0=~D/~D r1=~D/~D/~A/~A/~A led=~D/~D/~A close=~D~%"
          (gc-read32 #x0000503C)
          (gc-read32 #x00005040)
          (gc-read32 #x00005044)
          (gc-read32 #x00005048)
          (hex (gc-read8 #x0000504C) 2)
          (hex (gc-read8 #x0000504D) 2)
          (hex (gc-read8 #x0000504E) 2)
          (gc-read32 #x00005050)
          (gc-read32 #x00005054)
          (hex (gc-read8 #x00005058) 2)
          (gc-read32 #x0000505C))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005060) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch181: done~%"))
