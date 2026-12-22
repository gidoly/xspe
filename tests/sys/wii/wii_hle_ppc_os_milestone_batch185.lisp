;;;; wii_hle_ppc_os_milestone_batch185.lisp - Wii/GC HLE/MLE Grand Milestone Batch 185:
;;;;   Unified Live Broadway PPC32 Full-OS Milestone (Batches 181-184) in ONE session:
;;;;     Stage 1 (Batch 184 - PPC32 Exception Suite):
;;;;       Real-mode handlers at 0x300 (DSI), 0x400 (ISI), 0x500 (External IRQ),
;;;;       0x700 (Program), 0x800 (FPU Unavailable), 0xC00 (sc), and 0xD00 (Trace).
;;;;       Verifies live FPU 0x800 retry (3F800000), Program 0x700 twi,
;;;;       Trace 0xD00 MSR.SE=1 single-step, and ISI 0x400 SR[2].N=1 recovery.
;;;;     Stage 2 (Batch 183 + Batch 181 - MMU + User Mode + sc -> Hollywood IPC):
;;;;       Supervisor configures SDR1=#x00100000, SR[1]=#x20000001, drops to
;;;;       User Mode (VA 0x10000000) -> live DSI 0x300 on VA 0x10001000
;;;;       (supervisor installs PTE, rfi retries -> #xD5101850), user stores
;;;;       #x55551850 (PTE R=1, C=1), invokes sc -> supervisor calls Hollywood IPC
;;;;       /dev/di (DVDLowReadDiskID on WBFS slot 1 RMGP -> 524D4750),
;;;;       /dev/es (ES_GETDEVICEID -> 04000001), /dev/usb/kbd (queued key-press),
;;;;       and /dev/net/ip/top (SO_STARTUP/SO_GETHOSTID/SO_CLEANUP), returning
;;;;       clean status to User Mode; second sc returns to Supervisor Stage 3.
;;;;     Stage 3 (Batch 182 - /dev/stm/eventhook Async Reset via Live 0x500 IRQ):
;;;;       Supervisor registers /dev/stm/eventhook #x1000, enables MSR.EE=1 +
;;;;       PI_INTMR=#x4000 + HW_PPCIRQMASK=#x40000000 + IY1, sets arm-eh-flag=1;
;;;;       step loop fires (ios-stm-fire-event +stm-event-reset+) -> live 0x500
;;;;       IPC IRQ delivers #x00020000.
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
(defun ppc-andi-dot (ra rs imm)
  (logior (ash 28 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-andis-dot (ra rs imm)
  (logior (ash 29 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-andc (ra rs rb)
  (logior #x7C000078
          (ash (logand rs 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-or (ra rs rb)
  (logior #x7C000378
          (ash (logand rs 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lbz (rd d ra)
  (logior (ash 34 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stb (rs d ra)
  (logior (ash 38 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lfs (fd d ra)
  (logior (ash 48 26) (ash (logand fd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stfs (fs d ra)
  (logior (ash 52 26) (ash (logand fs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-twi (to ra si)
  (logior (ash 3 26) (ash (logand to 31) 21) (ash (logand ra 31) 16) (logand si #xFFFF)))
(defun ppc-cmpwi (ra imm)
  (logior #x2C000000 (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-cmpw (ra rb)
  (logior #x7C000000 (ash (logand ra 31) 16) (ash (logand rb 31) 11)))
(defun ppc-mfmsr (rd)
  (logior #x7C0000A6 (ash (logand rd 31) 21)))
(defun ppc-mtmsr (rs)
  (logior #x7C000124 (ash (logand rs 31) 21)))
(defun ppc-mfspr (rd spr)
  (logior #x7C0002A6
          (ash (logand rd 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-mtspr (spr rs)
  (logior #x7C0003A6
          (ash (logand rs 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-mtsr (sr rs)
  (logior #x7C0001A4
          (ash (logand rs 31) 21)
          (ash (logand sr 15) 16)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))
(defun emit-beq ()
  (let ((at *asm-pc*))
    (emit (logior (ash 16 26) (ash 12 21) (ash 2 16)))
    at))
(defun emit-bne ()
  (let ((at *asm-pc*))
    (emit (logior (ash 16 26) (ash 4 21) (ash 2 16)))
    at))
(defun emit-bne-to (target)
  (let ((rel (logand (- target *asm-pc*) #xFFFC)))
    (emit (logior (ash 16 26) (ash 4 21) (ash 2 16) rel))))
(defun patch-bc (at target)
  (let ((old (gc-read32 at))
        (rel (logand (- target at) #xFFFC)))
    (gc-write32 at (logior (logand old #xFFFF0000) rel))
    nil))

;; Real-mode IPC call helper (r11 = req_pa, r10 = 0x0D000000, result -> r8)
(defun emit-ipc-call-pa ()
  (emit (ppc-stw 11 #x00 10))
  (emit (ppc-li 8 #x01))
  (emit (ppc-stw 8 #x04 10))
  (emit (ppc-lwz 8 #x04 11))
  (emit (ppc-li 9 #x06))
  (emit (ppc-stw 9 #x04 10)))

;; Real-mode IPC helpers for Stage 2 sc handler
(defun emit-open-pa (path-pa)
  (emit (ppc-li 8 1))
  (emit (ppc-stw 8 #x00 11))
  (emit (ppc-li 8 0))
  (emit (ppc-stw 8 #x08 11))
  (emit-li32 8 path-pa)
  (emit (ppc-stw 8 #x0C 11))
  (emit (ppc-li 8 0))
  (emit (ppc-stw 8 #x10 11))
  (emit-ipc-call-pa)
  (emit (ppc-addi 13 8 0)))

(defun emit-close-pa ()
  (emit (ppc-li 8 2))
  (emit (ppc-stw 8 #x00 11))
  (emit (ppc-stw 13 #x08 11))
  (emit-ipc-call-pa))

(defun emit-ioctl-pa (ioctl in-pa in-len out-pa out-len)
  (emit (ppc-li 8 6))
  (emit (ppc-stw 8 #x00 11))
  (emit (ppc-stw 13 #x08 11))
  (emit (ppc-li 8 ioctl))
  (emit (ppc-stw 8 #x0C 11))
  (if (= in-pa 0) (emit (ppc-li 8 0)) (emit-li32 8 in-pa))
  (emit (ppc-stw 8 #x10 11))
  (emit (ppc-li 8 in-len))
  (emit (ppc-stw 8 #x14 11))
  (if (= out-pa 0) (emit (ppc-li 8 0)) (emit-li32 8 out-pa))
  (emit (ppc-stw 8 #x18 11))
  (emit (ppc-li 8 out-len))
  (emit (ppc-stw 8 #x1C 11))
  (emit-ipc-call-pa))

;; Virtual-mode IPC call helper (r22 = req_pa, r21 = 0xCD000000, r23 = req_va, result -> r4)
(defun emit-ipc-call-va ()
  (emit (ppc-stw 22 #x00 21))
  (emit (ppc-li 4 #x01))
  (emit (ppc-stw 4 #x04 21))
  (emit (ppc-lwz 4 #x04 23))
  (emit (ppc-li 5 #x06))
  (emit (ppc-stw 5 #x04 21)))

(defun write-cstr (pa s)
  (let ((n (length s)))
    (dotimes (i n)
      (gc-write8 (+ pa i) (char-code (char s i))))
    (gc-write8 (+ pa n) 0))
  nil)

(defun put-be16 (vec off v)
  (setf (aref vec off) (ldb (byte 8 8) v)
        (aref vec (+ off 1)) (ldb (byte 8 0) v)))
(defun put-be32 (vec off v)
  (setf (aref vec off) (ldb (byte 8 24) v)
        (aref vec (+ off 1)) (ldb (byte 8 16) v)
        (aref vec (+ off 2)) (ldb (byte 8 8) v)
        (aref vec (+ off 3)) (ldb (byte 8 0) v)))

(defun make-batch185-wbfs ()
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

;; Zero result buffer (0x5000..0x50FF), 64 KiB HTAB (0x100000..0x10FFFF),
;; user pages (0x120000..0x121FFF), and IPC workspace (0x400000..0x4007FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 512)
  (gc-write32 (+ #x00400000 (ash i 2)) 0))
(dotimes (i 16384)
  (gc-write32 (+ #x00100000 (ash i 2)) 0))
(dotimes (i 2048)
  (gc-write32 (+ #x00120000 (ash i 2)) 0))

;; Pre-seed Stage 1 float 1.0f (#x3F800000) and Stage 2 demand page word (#xD5101850)
(gc-write32 #x00005030 #x3F800000)
(gc-write32 #x00121000 #xD5101850)

;; Write device path strings in IPC workspace
(write-cstr #x00400100 "/dev/di")
(write-cstr #x00400120 "/dev/es")
(write-cstr #x00400140 "/dev/usb/kbd")
(write-cstr #x00400160 "/dev/net/ip/top")
(write-cstr #x00400180 "/dev/stm/eventhook")

;; Mount 2-disc WBFS container and open slot 1 (RMGP)
(let ((name "b185_multi"))
  (ref-host-file-put name (make-batch185-wbfs))
  (let ((nbuf (stage-alloc 128)))
    (dotimes (i (length name))
      (mem-write 8 (+ nbuf i) (char-code (char name i))))
    (let* ((h (host-file-open nbuf (length name)))
           (hu (wrap 32 h))
           (sz (the u64 (host-file-size hu))))
      (di-mount-handle hu sz)
      (wbfs-open-slot hu sz 1))))

;; Queue 1 /dev/usb/kbd key-press event (type 2, mod 02, keys 04/05)
(ios-kbd-push-event 2 #x02 #x04 #x05)

;; ============================================================================
;; Real-Mode Exception Vectors (0x300, 0x400, 0x500, 0x700, 0x800, 0xC00, 0xD00)
;; ============================================================================

;; 0x300 DSI demand-page handler (maps VA 0x10001000 -> PA 0x00121000, PP=10)
(setq *asm-pc* #x00000300)
(emit (ppc-li 12 #x5000))
(emit (ppc-lwz 9 #x3C 12))         ; dsi-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x3C 12))
(emit (ppc-mfspr 10 19))           ; DAR
(emit (ppc-stw 10 #x40 12))
(emit (ppc-mfspr 10 18))           ; DSISR
(emit (ppc-stw 10 #x44 12))
(emit (ppc-lis 11 #x0010))         ; PTEG PA 0x00100000
(emit-li32 8 #x80000080)           ; PTE w0: V=1, VSID=1, H=0, API=0
(emit (ppc-stw 8 #x00 11))
(emit-li32 8 #x00121002)           ; PTE w1: RPN=0x00121000, PP=10
(emit (ppc-stw 8 #x04 11))
(emit #x4C000064)                  ; rfi

;; 0x400 ISI (No-Execute SR[2].N=1) handler
(setq *asm-pc* #x00000400)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x24 11))         ; isi-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x24 11))
(emit (ppc-mfspr 10 26))           ; SRR0
(emit (ppc-stw 10 #x28 11))
(emit (ppc-mfspr 10 27))           ; SRR1
(emit (ppc-stw 10 #x2C 11))
(emit (ppc-mfspr 10 8))            ; LR
(emit (ppc-mtspr 26 10))           ; SRR0 := LR
(emit #x4C000064)                  ; rfi

;; 0x500 External Interrupt handler (Hollywood IPC IRQ)
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))      ; PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))        ; PI_INTSR
(emit (ppc-andi-dot 9 10 #x4000))  ; HOLLYWOOD bit 14
(let ((skip-hw (emit-beq)))
  (emit (ppc-lis 8 #x0D80))
  (emit (ppc-lwz 9 #x30 8))        ; HW_PPCIRQFLAG
  (emit (ppc-andis-dot 9 9 #x4000))
  (let ((skip-ipc (emit-beq)))
    (emit (ppc-lis 9 #x0D00))
    (emit (ppc-lwz 8 #x08 9))      ; HW_IPC_ARMMSG
    (emit (ppc-stw 8 #x98 12))     ; save ipc-armmsg at +0x98
    (emit (ppc-li 8 #x16))         ; W1C Y2|Y1, keep IY1
    (emit (ppc-stw 8 #x04 9))      ; HW_IPC_PPCCTRL
    (emit (ppc-lis 8 #x0D80))
    (emit (ppc-lis 9 #x4000))
    (emit (ppc-stw 9 #x30 8))      ; W1C HW_PPCIRQFLAG.IPC
    (emit (ppc-lwz 9 #x9C 12))     ; ipc-irq-cnt++ at +0x9C
    (emit (ppc-addi 9 9 1))
    (emit (ppc-stw 9 #x9C 12))
    (patch-bc skip-ipc *asm-pc*))
  (patch-bc skip-hw *asm-pc*))
(emit #x4C000064)                  ; rfi

;; 0x700 Program (twi trap) handler
(setq *asm-pc* #x00000700)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x0C 11))         ; prog-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x0C 11))
(emit (ppc-mfspr 10 26))           ; SRR0
(emit (ppc-stw 10 #x10 11))
(emit (ppc-addi 10 10 4))          ; advance SRR0 += 4
(emit (ppc-mtspr 26 10))
(emit (ppc-mfspr 10 27))           ; SRR1
(emit (ppc-stw 10 #x14 11))
(emit #x4C000064)                  ; rfi

;; 0x800 FPU Unavailable handler (lazy FP enable)
(setq *asm-pc* #x00000800)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x00 11))         ; fpu-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x00 11))
(emit (ppc-mfspr 10 26))           ; SRR0
(emit (ppc-stw 10 #x04 11))
(emit (ppc-mfspr 10 27))           ; SRR1
(emit (ppc-stw 10 #x08 11))
(emit (ppc-ori 10 10 #x2000))      ; SRR1 |= MSR.FP
(emit (ppc-mtspr 27 10))
(emit #x4C000064)                  ; rfi

;; 0xC00 System Call trampoline -> PA 0x00004600
(setq *asm-pc* #x00000C00)
(emit-li32 12 #x00004600)
(emit (ppc-mtspr 9 12))            ; CTR = #x00004600
(emit #x4E800420)                  ; bctr

;; 0xD00 Trace (MSR.SE single-step) handler
(setq *asm-pc* #x00000D00)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x18 11))         ; trace-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x18 11))
(emit (ppc-mfspr 10 26))           ; SRR0
(emit (ppc-stw 10 #x1C 11))
(emit (ppc-mfspr 10 27))           ; SRR1
(emit (ppc-stw 10 #x20 11))
(emit (ppc-li 9 #x0400))           ; clear SRR1.SE
(emit (ppc-andc 10 10 9))
(emit (ppc-mtspr 27 10))
(emit #x4C000064)                  ; rfi

;; ============================================================================
;; Full Real-Mode sc Handler at PA 0x00004600
;;   r3 == #x1853: return to Supervisor Stage 3 (VA 0x80004300)
;;   otherwise:    run Hollywood IPC (/dev/di, /dev/es, /dev/usb/kbd, /dev/net/ip/top)
;; ============================================================================
(setq *asm-pc* #x00004600)
(emit (ppc-li 12 #x5000))          ; r12 = result buffer PA 0x00005000
(emit (ppc-lwz 9 #x48 12))         ; sc-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x48 12))
(emit (ppc-cmpwi 3 #x1853))
(let ((do-ipc (emit-bne)))
  ;; Return to Supervisor Stage 3 at VA 0x80004300 (MSR.FP=1, IR=1, DR=1, PR=0)
  (emit-li32 8 #x80004300)
  (emit (ppc-mtspr 26 8))
  (emit-li32 8 #x00002032)
  (emit (ppc-mtspr 27 8))
  (emit #x4C000064)                ; rfi
  (patch-bc do-ipc *asm-pc*))

(emit (ppc-stw 3 #x4C 12))         ; save incoming r3 (#x1850) at +0x4C
(emit (ppc-li 3 0))                ; accumulate status in r3 (0 = clean)
(emit (ppc-lis 11 #x0040))         ; r11 = IPC req block PA 0x00400000
(emit (ppc-lis 10 #x0D00))         ; r10 = Hollywood IPC MMIO PA 0x0D000000

;; 2a. /dev/di: DVDLowReadDiskID (#x70) on WBFS slot 1 RMGP -> 524D4750
(emit-open-pa #x00400100)
(emit-ioctl-pa #x70 0 0 #x00400220 32)
(emit (ppc-stw 8 #x50 12))         ; di-id-rc (+0x50)
(emit (ppc-lwz 9 #x220 11))
(emit (ppc-stw 9 #x54 12))         ; di-id (+0x54)
(emit-close-pa)
(emit (ppc-stw 8 #x58 12))         ; di-close (+0x58)
(emit (ppc-or 3 3 8))

;; 2b. /dev/es: ES_GETDEVICEID (#x07 via ioctlv) -> 04000001
(emit-open-pa #x00400120)
(emit-li32 8 #x00400320) (emit (ppc-stw 8 #x300 11))
(emit (ppc-li 8 4))      (emit (ppc-stw 8 #x304 11))
(emit (ppc-li 8 7))      (emit (ppc-stw 8 #x00 11))
(emit (ppc-stw 13 #x08 11))
(emit (ppc-li 8 #x07))   (emit (ppc-stw 8 #x0C 11))
(emit (ppc-li 8 0))      (emit (ppc-stw 8 #x10 11))
(emit (ppc-li 8 1))      (emit (ppc-stw 8 #x14 11))
(emit-li32 8 #x00400300) (emit (ppc-stw 8 #x18 11))
(emit-ipc-call-pa)
(emit (ppc-stw 8 #x5C 12))         ; es-devid-rc (+0x5C)
(emit (ppc-or 3 3 8))
(emit (ppc-lwz 9 #x320 11))
(emit (ppc-stw 9 #x60 12))         ; es-devid (+0x60)
(emit-close-pa)
(emit (ppc-stw 8 #x64 12))         ; es-close (+0x64)
(emit (ppc-or 3 3 8))

;; 2c. /dev/usb/kbd: read queued key-press event (type 2, mod 02, keys 04/05)
(emit-open-pa #x00400140)
(emit (ppc-li 8 3))      (emit (ppc-stw 8 #x00 11))
(emit (ppc-stw 13 #x08 11))
(emit-li32 8 #x00400500) (emit (ppc-stw 8 #x0C 11))
(emit (ppc-li 8 16))     (emit (ppc-stw 8 #x10 11))
(emit-ipc-call-pa)
(emit (ppc-stw 8 #x68 12))         ; kbd-read-rc (+0x68)
(emit (ppc-lwz 9 #x500 11))
(emit (ppc-stw 9 #x6C 12))         ; kbd-type (+0x6C)
(emit (ppc-lbz 9 #x508 11)) (emit (ppc-stb 9 #x70 12))
(emit (ppc-lbz 9 #x50A 11)) (emit (ppc-stb 9 #x71 12))
(emit (ppc-lbz 9 #x50B 11)) (emit (ppc-stb 9 #x72 12))
(emit-close-pa)
(emit (ppc-stw 8 #x74 12))         ; kbd-close (+0x74)
(emit (ppc-or 3 3 8))

;; 2d. /dev/net/ip/top: SO_STARTUP (#x0F), SO_GETHOSTID (#x14), SO_CLEANUP (#x10)
(emit-open-pa #x00400160)
(emit-ioctl-pa #x0F 0 0 0 0)
(emit (ppc-stw 8 #x78 12))         ; net-startup-rc (+0x78)
(emit (ppc-or 3 3 8))
(emit-ioctl-pa #x14 0 0 #x00400240 4)
(emit (ppc-stw 8 #x7C 12))         ; net-hostid-rc (+0x7C)
(emit (ppc-or 3 3 8))
(emit (ppc-lwz 9 #x240 11))
(emit (ppc-stw 9 #x80 12))         ; net-hostid (+0x80)
(emit-ioctl-pa #x10 0 0 0 0)
(emit (ppc-stw 8 #x84 12))         ; net-cleanup-rc (+0x84)
(emit (ppc-or 3 3 8))
(emit-close-pa)
(emit (ppc-stw 8 #x88 12))         ; net-close (+0x88)
(emit (ppc-or 3 3 8))

(emit #x4C000064)                  ; rfi back to User Mode with status in r3

;; ============================================================================
;; User Mode Program at PA 0x00120000 (mapped to VA 0x10000000)
;; ============================================================================
(setq *asm-pc* #x00120000)
(emit-li32 14 #x10001000)          ; demand data page VA 0x10001000
(emit (ppc-lwz 15 #x00 14))        ; triggers DSI 0x300, retries -> #xD5101850
(emit (ppc-stw 15 #x10 14))        ; VA 0x10001010 = #xD5101850
(emit-li32 16 #x55551850)
(emit (ppc-stw 16 #x04 14))        ; VA 0x10001004 = #x55551850 (sets PTE R=1, C=1)
(emit (ppc-li 3 #x1850))           ; syscall arg r3 = #x1850
(emit #x44000002)                  ; sc -> Hollywood IPC suite
(emit (ppc-stw 3 #x08 14))         ; VA 0x10001008 = returned status (0)
(emit (ppc-li 3 #x1853))           ; return-to-supervisor request
(emit #x44000002)                  ; sc -> jumps to Stage 3 (VA 0x80004300)

;; ============================================================================
;; Supervisor Entry at VA 0x80004000: Stage 1 (PPC32 Exception Suite)
;; ============================================================================
(setq *asm-pc* #x00004000)
(emit-li32 12 #x80005000)          ; r12 = result buffer VA 0x80005000

;; 1a. FPU Unavailable (0x800): clear MSR.FP, execute lfs -> retries lfs + stfs
(emit (ppc-mfmsr 4))
(emit (ppc-li 5 #x2000))
(emit (ppc-andc 4 4 5))
(emit (ppc-mtmsr 4))
(emit (ppc-lfs 1 #x30 12))
(emit (ppc-stfs 1 #x34 12))

;; 1b. Program (0x700): unconditional twi 31, r0, 0
(emit (ppc-twi 31 0 0))

;; 1c. Trace (0xD00): set MSR.SE=1 via rfi into 0x80004100
(emit (ppc-li 14 0))
(emit-li32 4 #x80004100)
(emit (ppc-mtspr 26 4))
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x0400))
(emit (ppc-mtspr 27 4))
(emit #x4C000064)                  ; rfi

;; Trace target, ISI test, and Stage 2 MMU setup at VA 0x80004100
(setq *asm-pc* #x00004100)
(emit (ppc-addi 14 14 #x100))      ; insn 1 (traced -> 0xD00, SRR0=0x80004104)
(emit (ppc-addi 14 14 #x85))       ; insn 2 (after SE cleared -> r14=0x185)
(emit (ppc-stw 14 #x38 12))        ; store #x00000185 at +0x38

;; 1d. ISI (0x400): SR[2].N=1, bctrl to 0x20000000
(emit-li32 4 #x10000002)
(emit (ppc-mtsr 2 4))
(emit-li32 4 #x20000000)
(emit (ppc-mtspr 9 4))
(emit #x4E800421)                  ; bctrl -> ISI 0x400 recovers via LR

;; Stage 2 setup: SDR1, SR[1], user code PTE (VA 0x10000000 -> PA 0x00120000), drop to User Mode
(emit-li32 4 #x00100000)
(emit (ppc-mtspr 25 4))            ; SDR1 = 0x00100000
(emit-li32 4 #x20000001)
(emit (ppc-mtsr 1 4))              ; SR[1]: Kp=1, Ks=0, VSID=1
(emit-li32 5 #x80100040)           ; PTEG PA 0x00100040
(emit-li32 4 #x80000080)           ; PTE w0: V=1, VSID=1, H=0, API=0
(emit (ppc-stw 4 #x00 5))
(emit-li32 4 #x00120002)           ; PTE w1: RPN=0x00120000, PP=10
(emit (ppc-stw 4 #x04 5))
(emit-li32 4 #x10000000)
(emit (ppc-mtspr 26 4))            ; SRR0 = User VA 0x10000000
(emit-li32 4 #x00004030)           ; MSR.PR=1 | IR=1 | DR=1
(emit (ppc-mtspr 27 4))            ; SRR1
(emit #x4C000064)                  ; rfi -> User Mode

;; ============================================================================
;; Stage 3 at VA 0x80004300: /dev/stm/eventhook Async Reset via Live 0x500 IRQ
;; ============================================================================
(setq *asm-pc* #x00004300)
(emit-li32 14 #x80005000)          ; result buffer VA
(emit-li32 19 #xCC003000)          ; PI regs VA
(emit-li32 20 #xCD800000)          ; Hollywood IRQ regs VA
(emit-li32 21 #xCD000000)          ; Hollywood IPC regs VA
(emit-li32 22 #x00400000)          ; IPC req block PA
(emit-li32 23 #x80400000)          ; IPC req block VA

;; 3a. IOS_Open("/dev/stm/eventhook", 0) -> r24 = eh-fd
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x08 23))
(emit-li32 4 #x00400180)
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit-ipc-call-va)
(emit (ppc-addi 24 4 0))

;; 3b. Register async IOCTL #x1000 with eh-out at PA 0x00400600 (len=4)
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x600 23))
(emit (ppc-li 4 6))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit (ppc-li 4 #x1000))
(emit (ppc-stw 4 #x0C 23))
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x10 23))
(emit (ppc-stw 4 #x14 23))
(emit-li32 4 #x00400600)
(emit (ppc-stw 4 #x18 23))
(emit (ppc-li 4 4))
(emit (ppc-stw 4 #x1C 23))
(emit (ppc-stw 22 #x00 21))        ; HW_IPC_PPCMSG = req_pa
(emit (ppc-li 4 #x01))
(emit (ppc-stw 4 #x04 21))         ; X1 submit async
(emit (ppc-li 4 #x06))
(emit (ppc-stw 4 #x04 21))         ; W1C Y2|Y1

;; 3c. Arm Hollywood IPC 0x500 IRQ + MSR.EE=1, set arm-eh-flag=1
(emit (ppc-lis 4 #x4000))
(emit (ppc-stw 4 #x34 20))         ; HW_PPCIRQMASK = #x40000000
(emit (ppc-li 4 #x4000))
(emit (ppc-stw 4 #x04 19))         ; PI_INTMR = #x4000
(emit (ppc-li 4 #x10))
(emit (ppc-stw 4 #x04 21))         ; HW_IPC_PPCCTRL = IY1
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))        ; MSR.EE = 1
(emit (ppc-mtmsr 4))
(emit (ppc-li 4 1))
(emit (ppc-stw 4 #x8C 14))         ; arm-eh-flag = 1 at +0x8C

;; 3d. Wait for eh-out == +stm-event-reset+ (#x00020000)
(emit (ppc-lis 26 #x0002))
(let ((wait-loop *asm-pc*))
  (emit (ppc-lwz 4 #x600 23))
  (emit (ppc-cmpw 4 26))
  (emit-bne-to wait-loop))
(emit (ppc-stw 4 #x90 14))         ; save eh-out at +0x90

;; 3e. IOS_Close(eh-fd)
(emit (ppc-li 4 2))
(emit (ppc-stw 4 #x00 23))
(emit (ppc-stw 24 #x08 23))
(emit-ipc-call-va)
(emit (ppc-stw 4 #x94 14))         ; save eh-close at +0x94

;; Done marker + spin
(emit-li32 4 #xB185D00E)
(emit (ppc-stw 4 #xA0 14))
(emit #x48000000)                  ; b 0

;; ============================================================================
;; Step live Broadway PPC32 across all 3 stages
;; ============================================================================
(let ((steps 0)
      (fired 0)
      (fire-rc 0))
  (declare (type u32 steps fired fire-rc))
  (loop while (and (< steps 3000)
                   (/= (gc-read32 #x000050A0) #xB185D00E))
        do (when (and (= fired 0)
                      (= (gc-read32 #x0000508C) 1))
             (setq fire-rc (ios-stm-fire-event +stm-event-reset+))
             (setq fired 1))
           (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (di-unmount)
  (wii-disc-reset)
  (let* ((data-pte-w1 (gc-read32 #x00100004))
         (r-bit (logand (ash data-pte-w1 -8) 1))
         (c-bit (logand (ash data-pte-w1 -7) 1)))
    (format t "s1-fpu: cnt=~D srr1=~A val=~A~%"
            (gc-read32 #x00005000)
            (hex (gc-read32 #x00005008) 8)
            (hex (gc-read32 #x00005034) 8))
    (format t "s1-prog: cnt=~D srr1=~A~%"
            (gc-read32 #x0000500C)
            (hex (gc-read32 #x00005014) 8))
    (format t "s1-trace: cnt=~D srr0=~A srr1=~A val=~A~%"
            (gc-read32 #x00005018)
            (hex (gc-read32 #x0000501C) 8)
            (hex (gc-read32 #x00005020) 8)
            (hex (gc-read32 #x00005038) 8))
    (format t "s1-isi: cnt=~D srr0=~A srr1=~A~%"
            (gc-read32 #x00005024)
            (hex (gc-read32 #x00005028) 8)
            (hex (gc-read32 #x0000502C) 8))
    (format t "s2-mmu: dsi-cnt=~D dar=~A dsisr=~A r=~D c=~D demand=~A user-w=~A~%"
            (gc-read32 #x0000503C)
            (hex (gc-read32 #x00005040) 8)
            (hex (gc-read32 #x00005044) 8)
            r-bit
            c-bit
            (hex (gc-read32 #x00121010) 8)
            (hex (gc-read32 #x00121004) 8))
    (format t "s2-ipc: sc-cnt=~D arg=~A rc=~D di=~D/~A/~D es=~D/~A/~D kbd=~D/~D/~A/~A/~A/~D net=~D/~D/~A/~D/~D~%"
            (gc-read32 #x00005048)
            (hex (gc-read32 #x0000504C) 8)
            (gc-read32 #x00121008)
            (gc-read32 #x00005050)
            (hex (gc-read32 #x00005054) 8)
            (gc-read32 #x00005058)
            (gc-read32 #x0000505C)
            (hex (gc-read32 #x00005060) 8)
            (gc-read32 #x00005064)
            (gc-read32 #x00005068)
            (gc-read32 #x0000506C)
            (hex (gc-read8 #x00005070) 2)
            (hex (gc-read8 #x00005071) 2)
            (hex (gc-read8 #x00005072) 2)
            (gc-read32 #x00005074)
            (gc-read32 #x00005078)
            (gc-read32 #x0000507C)
            (hex (gc-read32 #x00005080) 8)
            (gc-read32 #x00005084)
            (gc-read32 #x00005088))
    (format t "s3-stm: fire=~D eh=~A armmsg=~A irq=~D close=~D~%"
            fire-rc
            (hex (gc-read32 #x00005090) 8)
            (hex (gc-read32 #x00005098) 8)
            (gc-read32 #x0000509C)
            (gc-read32 #x00005094))
    (format t "done=~A unk=~D unmap=~D~%"
            (hex (gc-read32 #x000050A0) 8)
            *io-unknown-count*
            *gc-unmapped*)
    (format t "batch185: done~%")))
