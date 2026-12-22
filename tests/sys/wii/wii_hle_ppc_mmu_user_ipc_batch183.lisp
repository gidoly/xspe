;;;; wii_hle_ppc_mmu_user_ipc_batch183.lisp - Wii/GC HLE/MLE Batch 183:
;;;;   Live Broadway PPC32 Hashed Page Table MMU (SDR1/SR/PTE), DSI 0x300
;;;;   demand-paging recovery, User Mode (MSR.PR=1 | IR=1 | DR=1), and
;;;;   sc 0xC00 syscall into Hollywood IPC /dev/stm/immediate.
;;;;   Supervisor (VA 0x80004000, BAT-mapped):
;;;;     - Configures 64 KiB Hashed Page Table (SDR1 = #x00100000) and SR[1]
;;;;       (Kp=1, Ks=0, VSID=1 -> #x20000001).
;;;;     - Maps user code page VA 0x10000000 -> PA 0x00120000 (PP=10 user RW).
;;;;     - Leaves user demand data page VA 0x10001000 initially unmapped (V=0).
;;;;     - Installs real-mode 0x300 (DSI) and 0xC00 (sc) handlers.
;;;;     - Drops to User Mode (MSR.PR=1 | IR=1 | DR=1 = #x00004030) via rfi.
;;;;   User Mode (VA 0x10000000):
;;;;     1. Reads VA 0x10001000 -> live DSI 0x300 (DAR=0x10001000, DSISR=0x40000000);
;;;;        supervisor handler installs PTE -> PA 0x00121000 (pre-seeded #xD5101830)
;;;;        and rfi's back to retry the lwz cleanly.
;;;;     2. Stores #x55551830 to VA 0x10001004 (verifying PTE R and C bits set)
;;;;        and executes sc (r3 = #x1830) -> supervisor 0xC00 handler calls
;;;;        IOS_Open("/dev/stm/immediate") + IOCTL_STM_READVER (#x7001) +
;;;;        IOS_Close, returns result in r3, and rfi's back to User Mode.
;;;;     3. Stores syscall result to VA 0x10001008, writes done marker
;;;;        #xB183D00E to VA 0x1000100C, and spins.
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

;; Zero result buffer (0x5000..0x50FF), 64 KiB Hashed Page Table (0x100000..0x10FFFF),
;; user pages (0x120000..0x121FFF), and IPC workspace (0x400000..0x4000FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0)
  (gc-write32 (+ #x00400000 (ash i 2)) 0))
(dotimes (i 16384)
  (gc-write32 (+ #x00100000 (ash i 2)) 0))
(dotimes (i 2048)
  (gc-write32 (+ #x00120000 (ash i 2)) 0))

;; Pre-seed demand data page PA 0x00121000 with sentinel word #xD5101830
(gc-write32 #x00121000 #xD5101830)

;; Write "/dev/stm/immediate" at PA 0x00400040 and seed outbuf at PA 0x00400080
(write-cstr #x00400040 "/dev/stm/immediate")
(gc-write32 #x00400080 #xDEADBEEF)

;; Install real-mode 0x300 DSI demand-page handler (uses r8..r12)
;; For VA 0x10001000 with SR[1] VSID=1, page-idx=1, API=0:
;;   h1 = 1 xor 1 = 0 -> PTEG PA = 0x00100000
;;   w0 = V(1)<<31 | VSID(1)<<7 | H(0)<<6 | API(0) = #x80000080
;;   w1 = RPN(0x00121000) | PP(2 user RW)         = #x00121002
(setq *asm-pc* #x00000300)
(emit (ppc-li 12 #x5000))          ; r12 = result buffer PA 0x00005000
(emit (ppc-lwz 9 #x00 12))         ; dsi-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x00 12))
(emit (ppc-mfspr 10 19))           ; r10 = DAR (SPR 19)
(emit (ppc-stw 10 #x04 12))        ; save DAR at +0x04
(emit (ppc-mfspr 10 18))           ; r10 = DSISR (SPR 18)
(emit (ppc-stw 10 #x08 12))        ; save DSISR at +0x08
(emit (ppc-lis 11 #x0010))         ; r11 = PTEG PA 0x00100000
(emit-li32 8 #x80000080)           ; PTE w0: V=1, VSID=1, H=0, API=0
(emit (ppc-stw 8 #x00 11))
(emit-li32 8 #x00121002)           ; PTE w1: RPN=0x00121000, PP=10 (user RW)
(emit (ppc-stw 8 #x04 11))
(emit #x4C000064)                  ; rfi (retry faulting lwz in User Mode)

;; Install real-mode 0xC00 System Call handler (uses r8..r12, returns rc in r3)
(setq *asm-pc* #x00000C00)
(emit (ppc-li 12 #x5000))          ; r12 = result buffer PA 0x00005000
(emit (ppc-lwz 9 #x0C 12))         ; sc-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x0C 12))
(emit (ppc-stw 3 #x10 12))         ; save incoming r3 at +0x10

(emit (ppc-lis 11 #x0040))         ; r11 = IPC req block PA 0x00400000
(emit (ppc-lis 10 #x0D00))         ; r10 = Hollywood IPC MMIO PA 0x0D000000

;; IOS_Open("/dev/stm/immediate", 0)
(emit (ppc-li 9 0))
(emit (ppc-li 8 1))                ; cmd = IOS_Open (1)
(emit (ppc-stw 8 #x00 11))
(emit (ppc-stw 9 #x08 11))         ; fd = 0
(emit-li32 8 #x00400040)           ; path PA
(emit (ppc-stw 8 #x0C 11))
(emit (ppc-stw 9 #x10 11))         ; mode = 0
(emit (ppc-stw 11 #x00 10))        ; HW_IPC_PPCMSG = req_pa
(emit (ppc-li 8 1))                ; X1 doorbell
(emit (ppc-stw 8 #x04 10))         ; HW_IPC_PPCCTRL = X1
(emit (ppc-lwz 8 #x04 11))         ; r8 = open fd
(emit (ppc-stw 8 #x14 12))         ; save open fd at +0x14
(emit (ppc-li 9 6))                ; W1C Y1 | Y2
(emit (ppc-stw 9 #x04 10))

;; IOCTL_STM_READVER (0x7001) -> outbuf PA 0x00400080
(emit (ppc-li 9 6))                ; cmd = IOS_Ioctl (6)
(emit (ppc-stw 9 #x00 11))
(emit (ppc-stw 8 #x08 11))         ; fd
(emit (ppc-li 9 #x7001))            ; ioctl = IOCTL_STM_READVER
(emit (ppc-stw 9 #x0C 11))
(emit (ppc-li 9 0))
(emit (ppc-stw 9 #x10 11))         ; in_pa = 0
(emit (ppc-stw 9 #x14 11))         ; in_len = 0
(emit-li32 9 #x00400080)           ; out_pa
(emit (ppc-stw 9 #x18 11))
(emit (ppc-li 9 4))                ; out_len = 4
(emit (ppc-stw 9 #x1C 11))
(emit (ppc-stw 11 #x00 10))        ; HW_IPC_PPCMSG = req_pa
(emit (ppc-li 9 1))                ; X1 doorbell
(emit (ppc-stw 9 #x04 10))         ; HW_IPC_PPCCTRL = X1
(emit (ppc-lwz 3 #x04 11))         ; r3 = ioctl rc (returned to User Mode)
(emit (ppc-lwz 9 #x80 11))         ; r9 = outbuf stm_ver
(emit (ppc-stw 9 #x18 12))         ; save stm_ver at +0x18
(emit (ppc-li 9 6))                ; W1C Y1 | Y2
(emit (ppc-stw 9 #x04 10))

;; IOS_Close(fd)
(emit (ppc-li 9 2))                ; cmd = IOS_Close (2)
(emit (ppc-stw 9 #x00 11))
(emit (ppc-stw 8 #x08 11))         ; fd
(emit (ppc-stw 11 #x00 10))        ; HW_IPC_PPCMSG = req_pa
(emit (ppc-li 9 1))                ; X1 doorbell
(emit (ppc-stw 9 #x04 10))         ; HW_IPC_PPCCTRL = X1
(emit (ppc-lwz 9 #x04 11))         ; r9 = close rc
(emit (ppc-stw 9 #x1C 12))         ; save close rc at +0x1C
(emit (ppc-li 9 6))                ; W1C Y1 | Y2
(emit (ppc-stw 9 #x04 10))

(emit #x4C000064)                  ; rfi back to User Mode

;; Assemble User Mode program at PA 0x00120000 (mapped to VA 0x10000000)
(setq *asm-pc* #x00120000)
(emit-li32 14 #x10001000)          ; r14 = demand data page VA 0x10001000
;; 1. Read VA 0x10001000 -> triggers DSI 0x300, handler maps page, rfi retries lwz
(emit (ppc-lwz 15 #x00 14))        ; r15 = #xD5101830 (demand-loaded after DSI)
(emit (ppc-stw 15 #x10 14))        ; echo loaded value to VA 0x10001010
;; 2. Store #x55551830 to VA 0x10001004 (sets PTE R and C bits) and invoke sc
(emit-li32 16 #x55551830)
(emit (ppc-stw 16 #x04 14))        ; VA 0x10001004 = #x55551830
(emit (ppc-li 3 #x1830))           ; syscall arg r3 = #x1830
(emit #x44000002)                  ; sc -> supervisor 0xC00 Hollywood IPC
;; 3. Store syscall return value r3, store done marker #xB183D00E, spin
(emit (ppc-stw 3 #x08 14))         ; VA 0x10001008 = stm-rc
(emit-li32 17 #xB183D00E)
(emit (ppc-stw 17 #x0C 14))        ; VA 0x1000100C = done marker
(emit #x48000000)                  ; b 0

;; Assemble Supervisor entry at VA 0x80004000 (PA 0x00004000)
;; Maps user code page VA 0x10000000 -> PA 0x00120000:
;;   h1 = 1 xor 0 = 1 -> PTEG PA = 0x00100040
;;   w0 = #x80000080 (V=1, VSID=1, H=0, API=0)
;;   w1 = #x00120002 (RPN=0x00120000, PP=10 user RW)
(setq *asm-pc* #x00004000)
(emit-li32 4 #x00100000)           ; SDR1 = 0x00100000 (64 KiB HTAB)
(emit (ppc-mtspr 25 4))            ; mtspr SDR1, r4
(emit-li32 4 #x20000001)           ; SR[1]: Kp=1, Ks=0, T=0, N=0, VSID=1
(emit (ppc-mtsr 1 4))              ; mtsr 1, r4
(emit-li32 5 #x80100040)           ; PTEG PA 0x00100040 via BAT-mapped VA 0x80100040
(emit-li32 4 #x80000080)           ; PTE w0: V=1, VSID=1, H=0, API=0
(emit (ppc-stw 4 #x00 5))
(emit-li32 4 #x00120002)           ; PTE w1: RPN=0x00120000, PP=10 (user RW)
(emit (ppc-stw 4 #x04 5))
;; Drop to User Mode (MSR.PR=1 | IR=1 | DR=1 = #x00004030) at VA 0x10000000
(emit-li32 4 #x10000000)
(emit (ppc-mtspr 26 4))            ; mtspr SRR0, r4
(emit-li32 4 #x00004030)
(emit (ppc-mtspr 27 4))            ; mtspr SRR1, r4
(emit #x4C000064)                  ; rfi

;; Step live Broadway PPC32 until done marker #xB183D00E or step cap
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 400)
                   (/= (gc-read32 #x0012100C) #xB183D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (let* ((data-pte-w1 (gc-read32 #x00100004))
         (r-bit (logand (ash data-pte-w1 -8) 1))
         (c-bit (logand (ash data-pte-w1 -7) 1)))
    (format t "mmu: dsi-cnt=~D dar=~A dsisr=~A r=~D c=~D~%"
            (gc-read32 #x00005000)
            (hex (gc-read32 #x00005004) 8)
            (hex (gc-read32 #x00005008) 8)
            r-bit
            c-bit)
    (format t "user: demand=~A user-w=~A~%"
            (hex (gc-read32 #x00121010) 8)
            (hex (gc-read32 #x00121004) 8))
    (format t "sc: sc-cnt=~D arg=~A open=~A stm-rc=~D ver=~A close=~A~%"
            (gc-read32 #x0000500C)
            (hex (gc-read32 #x00005010) 8)
            (hex (gc-read32 #x00005014) 8)
            (gc-read32 #x00121008)
            (hex (gc-read32 #x00005018) 8)
            (hex (gc-read32 #x0000501C) 8))
    (format t "done=~A unk=~D unmap=~D~%"
            (hex (gc-read32 #x0012100C) 8)
            *io-unknown-count*
            *gc-unmapped*)
    (format t "batch183: done~%")))
