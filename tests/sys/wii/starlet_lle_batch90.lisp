;;;; starlet_lle_batch90.lisp - Wii LLE Batch 90: Coupled Broadway PowerPC + Live Starlet ARM926EJ-S
;;;; IOS Server (IOS_Open / IOS_Ioctl / IOS_Close / invalid cmd -> -4) over HW_IPC with MMU + IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (declare (type u32 pa))
  (let ((a pa)
        (rest words))
    (declare (type u32 a))
    (tagbody
     lp
       (when (consp rest)
         (sys.gc::gc-write32 a (car rest))
         (setq a (wrap 32 (+ a 4))
               rest (cdr rest))
         (go lp)))))

(defun read-le32-mem2 (pa)
  (declare (type u32 pa))
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (wrap 32 (+ pa 1))) 8)
          (ash (sys.gc::gc-read8 (wrap 32 (+ pa 2))) 16)
          (ash (sys.gc::gc-read8 (wrap 32 (+ pa 3))) 24)))

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable boot0 ROM so FFFF0000h exposes Starlet internal SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)

;; Starlet runs little-endian (CP15 SCTLR.B = 0) with MMU enabled (SCTLR.M = 1),
;; byte-swapping Broadway big-endian MEM2 IPC request/reply words in software (UNVERIFIED live).
;; L1 translation table in MEM2 at 10000000h (16 KiB aligned):
;;   L1[0x0D8]: VA 0D800000h -> PA 0D800000h (1 MiB section, dom 0, Hollywood MMIO)
;;   L1[0x100]: VA 10000000h -> PA 10000000h (1 MiB section, dom 0, MEM2 IOS server + IPC buffers)
;;   L1[0xFFF]: VA FFF00000h -> PA FFF00000h (1 MiB section, dom 0, SRAM high vectors)
(mem-write 32 #x10000360 #x0D800C02 :le)
(mem-write 32 #x10000400 #x10000C02 :le)
(mem-write 32 #x10003FFC #xFFF00C02 :le)

;; Zero Starlet IOS server state block at 10005000h (9 LE words).
(dotimes (i 9)
  (mem-write 32 (+ #x10005000 (ash i 2)) 0 :le))

;; Seed "/dev/es\0" at 10010140h.
(sys.gc::gc-write8 #x10010140 #x2F)
(sys.gc::gc-write8 #x10010141 #x64)
(sys.gc::gc-write8 #x10010142 #x65)
(sys.gc::gc-write8 #x10010143 #x76)
(sys.gc::gc-write8 #x10010144 #x2F)
(sys.gc::gc-write8 #x10010145 #x65)
(sys.gc::gc-write8 #x10010146 #x73)
(sys.gc::gc-write8 #x10010147 #x00)

;; Starlet high vector table + reset/MMU init + IRQ trampoline at FFFF0000h (SRAM offset 0).
(starlet-sram-write32 #x00 #xEA00000E) ; Reset -> FFFF0040h
(starlet-sram-write32 #x04 #xEAFFFFFE) ; UND -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE) ; SVC -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE) ; PABT -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE) ; DABT -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE) ; rsvd -> B .
(starlet-sram-write32 #x18 #xEA000018) ; IRQ -> FFFF0080h
(starlet-sram-write32 #x1C #xEAFFFFFE) ; FIQ -> B .

;; Reset handler: configure TTBR0=10000000h, DACR=3, SCTLR.M=1 (LE),
;; enable HW_IPC_ARMCTRL.IY1 (#x10) and HW_ARMIRQMASK = +hw-irq-ipc+ BEFORE Broadway rings X1.
(starlet-sram-write32 #x40 #xE59F002C) ; LDR R0, [PC, #0x2C] -> 10000000h
(starlet-sram-write32 #x44 #xEE020F10) ; MCR p15,0,R0,c2,c0,0 (TTBR0)
(starlet-sram-write32 #x48 #xE3A00003) ; MOV R0, #3 (dom0 manager)
(starlet-sram-write32 #x4C #xEE030F10) ; MCR p15,0,R0,c3,c0,0 (DACR)
(starlet-sram-write32 #x50 #xEE110F10) ; MRC p15,0,R0,c1,c0,0 (SCTLR)
(starlet-sram-write32 #x54 #xE3800001) ; ORR R0, R0, #1 (SCTLR.M=1, SCTLR.B=0 LE)
(starlet-sram-write32 #x58 #xEE010F10) ; MCR p15,0,R0,c1,c0,0 (enable MMU)
(starlet-sram-write32 #x5C #xE59F0014) ; LDR R0, [PC, #0x14] -> 0D800000h
(starlet-sram-write32 #x60 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x64 #xE580100C) ; STR R1, [R0, #0x0C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x68 #xE3A01101) ; MOV R1, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x6C #xE580103C) ; STR R1, [R0, #0x3C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x70 #xEA00000A) ; B FFFF00A0h
(starlet-sram-write32 #x74 #x10000000) ; L1 page table PA
(starlet-sram-write32 #x78 #x0D800000) ; Hollywood MMIO base

;; IRQ trampoline -> live Starlet ARM926EJ-S IOS server in MEM2 at 10004000h.
(starlet-sram-write32 #x80 #xE59F0000) ; LDR R0, [PC, #0] -> 10004000h
(starlet-sram-write32 #x84 #xE12FFF10) ; BX R0
(starlet-sram-write32 #x88 #x10004000) ; MEM2 IOS server entry

;; Enable IRQs (SVC mode, I=0, F=1) and enter WFI loop.
(starlet-sram-write32 #xA0 #xE321F053) ; MSR CPSR_c, #0x53
(starlet-sram-write32 #xA4 #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #xA8 #xEE070F90) ; MCR p15,0,R0,c7,c0,4 (WFI)
(starlet-sram-write32 #xAC #xEAFFFFFD) ; B FFFF00A8h

;; Live Starlet ARM926EJ-S IOS Server in MEM2 at 10004000h..100041C0h (LE ARMv5TEJ).
;; Dispatches BE IPC command blocks at HW_IPC_PPCMSG with branchless bswap32:
;;   cmd 1 (IOS_Open)  -> alloc fd, record path_ptr/mode, reply = fd
;;   cmd 6 (IOS_Ioctl) -> check fd, transform [in_ptr] ^ 5A5A0000h + ioctl_num -> [out_ptr], reply = 0
;;   cmd 2 (IOS_Close) -> check fd, clear active_fd, reply = 0
;;   other             -> invalid_count++, reply = -4 (FFFFFFFCh, IOS_EINVAL)
;; Sends reply via HW_IPC_ARMMSG, HW_IPC_ARMCTRL = 15h (IY1|Y1|X1), W1C HW_ARMIRQFLAG.
(mem-write 32 #x10004000 #xE59F01B0 :le) ; LDR R0, =0D800000h
(mem-write 32 #x10004004 #xE59F41B0 :le) ; LDR R4, =10005000h
(mem-write 32 #x10004008 #xE5901000 :le) ; LDR R1, [R0, #0x00] ; HW_IPC_PPCMSG
(mem-write 32 #x1000400C #xE5942020 :le) ; LDR R2, [R4, #0x20] ; dispatch_count++
(mem-write 32 #x10004010 #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x10004014 #xE5842020 :le) ; STR R2, [R4, #0x20]
(mem-write 32 #x10004018 #xE5912000 :le) ; LDR R2, [R1, #0x00] ; BE cmd
(mem-write 32 #x1000401C #xE022C862 :le) ; EOR R12, R2, R2, ROR #16 ; bswap32(cmd)
(mem-write 32 #x10004020 #xE3CCC8FF :le) ; BIC R12, R12, #0x00FF0000
(mem-write 32 #x10004024 #xE1A02462 :le) ; MOV R2, R2, ROR #8
(mem-write 32 #x10004028 #xE022242C :le) ; EOR R2, R2, R12, LSR #8
(mem-write 32 #x1000402C #xE3520001 :le) ; CMP R2, #1 ; IOS_Open
(mem-write 32 #x10004030 #x0A000008 :le) ; BEQ do_open
(mem-write 32 #x10004034 #xE3520006 :le) ; CMP R2, #6 ; IOS_Ioctl
(mem-write 32 #x10004038 #x0A000017 :le) ; BEQ do_ioctl
(mem-write 32 #x1000403C #xE3520002 :le) ; CMP R2, #2 ; IOS_Close
(mem-write 32 #x10004040 #x0A000041 :le) ; BEQ do_close
(mem-write 32 #x10004044 #xE594201C :le) ; LDR R2, [R4, #0x1C] ; invalid_count++
(mem-write 32 #x10004048 #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x1000404C #xE584201C :le) ; STR R2, [R4, #0x1C]
(mem-write 32 #x10004050 #xE3E03003 :le) ; MVN R3, #3 ; -4 (IOS_EINVAL)
(mem-write 32 #x10004054 #xEA00004C :le) ; B send_reply
;; do_open (10004058h):
(mem-write 32 #x10004058 #xE5943000 :le) ; LDR R3, [R4, #0x00] ; open_count++
(mem-write 32 #x1000405C #xE2833001 :le) ; ADD R3, R3, #1 ; new fd
(mem-write 32 #x10004060 #xE5843000 :le) ; STR R3, [R4, #0x00]
(mem-write 32 #x10004064 #xE5843004 :le) ; STR R3, [R4, #0x04] ; active_fd
(mem-write 32 #x10004068 #xE591200C :le) ; LDR R2, [R1, #0x0C] ; BE path_ptr
(mem-write 32 #x1000406C #xE022C862 :le) ; bswap32(path_ptr)
(mem-write 32 #x10004070 #xE3CCC8FF :le)
(mem-write 32 #x10004074 #xE1A02462 :le)
(mem-write 32 #x10004078 #xE022242C :le)
(mem-write 32 #x1000407C #xE5842008 :le) ; STR R2, [R4, #0x08] ; last_path_ptr
(mem-write 32 #x10004080 #xE5912010 :le) ; LDR R2, [R1, #0x10] ; BE mode
(mem-write 32 #x10004084 #xE022C862 :le) ; bswap32(mode)
(mem-write 32 #x10004088 #xE3CCC8FF :le)
(mem-write 32 #x1000408C #xE1A02462 :le)
(mem-write 32 #x10004090 #xE022242C :le)
(mem-write 32 #x10004094 #xE584200C :le) ; STR R2, [R4, #0x0C] ; last_open_mode
(mem-write 32 #x10004098 #xEA00003B :le) ; B send_reply
;; do_ioctl (1000409Ch):
(mem-write 32 #x1000409C #xE5912008 :le) ; LDR R2, [R1, #0x08] ; BE fd
(mem-write 32 #x100040A0 #xE022C862 :le) ; bswap32(fd)
(mem-write 32 #x100040A4 #xE3CCC8FF :le)
(mem-write 32 #x100040A8 #xE1A02462 :le)
(mem-write 32 #x100040AC #xE022242C :le)
(mem-write 32 #x100040B0 #xE5945004 :le) ; LDR R5, [R4, #0x04] ; active_fd
(mem-write 32 #x100040B4 #xE1520005 :le) ; CMP R2, R5
(mem-write 32 #x100040B8 #x0A000001 :le) ; BEQ ioctl_ok
(mem-write 32 #x100040BC #xE3E03005 :le) ; MVN R3, #5 ; -6 (bad fd)
(mem-write 32 #x100040C0 #xEA000031 :le) ; B send_reply
;; ioctl_ok (100040C4h):
(mem-write 32 #x100040C4 #xE5942010 :le) ; LDR R2, [R4, #0x10] ; ioctl_count++
(mem-write 32 #x100040C8 #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x100040CC #xE5842010 :le) ; STR R2, [R4, #0x10]
(mem-write 32 #x100040D0 #xE591500C :le) ; LDR R5, [R1, #0x0C] ; BE ioctl_num
(mem-write 32 #x100040D4 #xE025C865 :le) ; bswap32(ioctl_num)
(mem-write 32 #x100040D8 #xE3CCC8FF :le)
(mem-write 32 #x100040DC #xE1A05465 :le)
(mem-write 32 #x100040E0 #xE025542C :le)
(mem-write 32 #x100040E4 #xE5845014 :le) ; STR R5, [R4, #0x14] ; last_ioctl_num
(mem-write 32 #x100040E8 #xE5916010 :le) ; LDR R6, [R1, #0x10] ; BE in_ptr
(mem-write 32 #x100040EC #xE026C866 :le) ; bswap32(in_ptr)
(mem-write 32 #x100040F0 #xE3CCC8FF :le)
(mem-write 32 #x100040F4 #xE1A06466 :le)
(mem-write 32 #x100040F8 #xE026642C :le)
(mem-write 32 #x100040FC #xE5917018 :le) ; LDR R7, [R1, #0x18] ; BE out_ptr
(mem-write 32 #x10004100 #xE027C867 :le) ; bswap32(out_ptr)
(mem-write 32 #x10004104 #xE3CCC8FF :le)
(mem-write 32 #x10004108 #xE1A07467 :le)
(mem-write 32 #x1000410C #xE027742C :le)
(mem-write 32 #x10004110 #xE5962000 :le) ; LDR R2, [R6, #0x00] ; BE in_val
(mem-write 32 #x10004114 #xE022C862 :le) ; bswap32(in_val)
(mem-write 32 #x10004118 #xE3CCC8FF :le)
(mem-write 32 #x1000411C #xE1A02462 :le)
(mem-write 32 #x10004120 #xE022242C :le)
(mem-write 32 #x10004124 #xE59F8094 :le) ; LDR R8, =5A5A0000h
(mem-write 32 #x10004128 #xE0222008 :le) ; EOR R2, R2, R8
(mem-write 32 #x1000412C #xE0822005 :le) ; ADD R2, R2, R5 ; + ioctl_num
(mem-write 32 #x10004130 #xE022C862 :le) ; bswap32(out_val)
(mem-write 32 #x10004134 #xE3CCC8FF :le)
(mem-write 32 #x10004138 #xE1A02462 :le)
(mem-write 32 #x1000413C #xE022242C :le)
(mem-write 32 #x10004140 #xE5872000 :le) ; STR R2, [R7, #0x00] ; BE out_val
(mem-write 32 #x10004144 #xE3A03000 :le) ; MOV R3, #0 ; IOS_OK
(mem-write 32 #x10004148 #xEA00000F :le) ; B send_reply
;; do_close (1000414Ch):
(mem-write 32 #x1000414C #xE5912008 :le) ; LDR R2, [R1, #0x08] ; BE fd
(mem-write 32 #x10004150 #xE022C862 :le) ; bswap32(fd)
(mem-write 32 #x10004154 #xE3CCC8FF :le)
(mem-write 32 #x10004158 #xE1A02462 :le)
(mem-write 32 #x1000415C #xE022242C :le)
(mem-write 32 #x10004160 #xE5945004 :le) ; LDR R5, [R4, #0x04] ; active_fd
(mem-write 32 #x10004164 #xE1520005 :le) ; CMP R2, R5
(mem-write 32 #x10004168 #x0A000001 :le) ; BEQ close_ok
(mem-write 32 #x1000416C #xE3E03005 :le) ; MVN R3, #5 ; -6 (bad fd)
(mem-write 32 #x10004170 #xEA000005 :le) ; B send_reply
;; close_ok (10004174h):
(mem-write 32 #x10004174 #xE3A02000 :le) ; MOV R2, #0
(mem-write 32 #x10004178 #xE5842004 :le) ; STR R2, [R4, #0x04] ; active_fd = 0
(mem-write 32 #x1000417C #xE5942018 :le) ; LDR R2, [R4, #0x18] ; close_count++
(mem-write 32 #x10004180 #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x10004184 #xE5842018 :le) ; STR R2, [R4, #0x18]
(mem-write 32 #x10004188 #xE3A03000 :le) ; MOV R3, #0 ; IOS_OK
;; send_reply (1000418Ch):
(mem-write 32 #x1000418C #xE023C863 :le) ; bswap32(reply)
(mem-write 32 #x10004190 #xE3CCC8FF :le)
(mem-write 32 #x10004194 #xE1A03463 :le)
(mem-write 32 #x10004198 #xE023342C :le)
(mem-write 32 #x1000419C #xE5813004 :le) ; STR R3, [R1, #0x04] ; BE req->reply
(mem-write 32 #x100041A0 #xE5801008 :le) ; STR R1, [R0, #0x08] ; HW_IPC_ARMMSG
(mem-write 32 #x100041A4 #xE3A03015 :le) ; MOV R3, #0x15 ; IY1|Y1|X1
(mem-write 32 #x100041A8 #xE580300C :le) ; STR R3, [R0, #0x0C] ; HW_IPC_ARMCTRL
(mem-write 32 #x100041AC #xE3A03101 :le) ; MOV R3, #0x40000000 ; +hw-irq-ipc+
(mem-write 32 #x100041B0 #xE5803038 :le) ; STR R3, [R0, #0x38] ; W1C HW_ARMIRQFLAG
(mem-write 32 #x100041B4 #xE25EF004 :le) ; SUBS PC, LR, #4
;; Literal pool:
(mem-write 32 #x100041B8 #x0D800000 :le) ; Hollywood MMIO base
(mem-write 32 #x100041BC #x10005000 :le) ; IOS server state base
(mem-write 32 #x100041C0 #x5A5A0000 :le) ; ioctl XOR mask

;; Broadway external interrupt handler at physical 00000500h (MSR.DR=0 real mode):
;; reads physical 0D000000h HW_IPC_ARMMSG, logs BE reply at 10010200h[done], acks Y1/IRQ.
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                      ; HW_IPC_ARMMSG (10010000h)
    (lwz 12 4 11)                         ; BE reply = [req_pa + 4]
    (lis 9 #x1001) (ori 9 9 #x0200)
    (lwz 8 #x20 9)                        ; idx = irq_done_count
    (add 7 8 8)
    (add 7 7 7)                           ; idx * 4
    (stwx 12 9 7)                         ; reply_log[idx] = reply
    (addi 8 8 1)
    (stw 8 #x20 9)                        ; irq_done_count++
    (li 9 #x14)
    (stw 9 #x04 10)                       ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                       ; W1C HW_PPCIRQFLAG (+hw-irq-ipc+)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                          ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; Broadway main at physical 00004000h (EA 80004000h):
;; issues IOS_Open(1), IOS_Ioctl(6), IOS_Close(2), invalid cmd(0x63) over HW_IPC.
(write-ppc-words
 #x00004000
 (sys.gc::ppu-assemble
  '((lis 3 #xCC00) (ori 3 3 #x3000)
    (li 4 -1) (stw 4 0 3)                ; clear PI_INTSR
    (li 4 #x4000) (stw 4 4 3)            ; PI_INTMR = +int-acr+
    (lis 3 #xCD00)
    (lis 4 #x4000) (stw 4 #x34 3)        ; HW_PPCIRQMASK = +hw-irq-ipc+
    (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR.EE = 1
    (lis 5 #xD001)                        ; MEM2 10010000h via Broadway BAT
    (li 6 0) (stw 6 #x220 5)             ; irq_done_count = 0
    (lis 6 #x1001)                        ; physical req_pa = 10010000h
    (lis 8 #xDEAD) (ori 8 8 #xBEEF)      ; reply sentinel
    ;; 1. IOS_Open("/dev/es", 3) -> fd=1
    (li 7 1) (stw 7 0 5)                 ; cmd = 1 (IOS_Open)
    (stw 8 4 5)                          ; reply sentinel
    (li 7 0) (stw 7 8 5)                 ; fd = 0
    (lis 7 #x1001) (ori 7 7 #x0140) (stw 7 #x0C 5) ; path_ptr
    (li 7 3) (stw 7 #x10 5)              ; mode = 3
    (stw 6 0 3)                          ; HW_IPC_PPCMSG = 10010000h
    (li 7 #x11) (stw 7 4 3)              ; HW_IPC_PPCCTRL = IY1|X1
    wait1
    (lwz 9 #x220 5) (cmpwi 9 1) (bne wait1)
    ;; 2. IOS_Ioctl(fd, 7, in=10010100h, 4, out=10010120h, 4) -> 0
    (lis 7 #x1234) (ori 7 7 #x5678) (stw 7 #x100 5) ; in_val
    (li 7 0) (stw 7 #x120 5)             ; clear out_val
    (li 7 6) (stw 7 0 5)                 ; cmd = 6 (IOS_Ioctl)
    (stw 8 4 5)                          ; reply sentinel
    (lwz 7 #x200 5) (stw 7 8 5)          ; fd from IOS_Open reply
    (li 7 7) (stw 7 #x0C 5)              ; ioctl_num = 7
    (lis 7 #x1001) (ori 7 7 #x0100) (stw 7 #x10 5) ; in_ptr
    (li 7 4) (stw 7 #x14 5)              ; in_len
    (lis 7 #x1001) (ori 7 7 #x0120) (stw 7 #x18 5) ; out_ptr
    (li 7 4) (stw 7 #x1C 5)              ; out_len
    (stw 6 0 3)                          ; HW_IPC_PPCMSG
    (li 7 #x11) (stw 7 4 3)              ; HW_IPC_PPCCTRL = IY1|X1
    wait2
    (lwz 9 #x220 5) (cmpwi 9 2) (bne wait2)
    ;; 3. IOS_Close(fd) -> 0
    (li 7 2) (stw 7 0 5)                 ; cmd = 2 (IOS_Close)
    (stw 8 4 5)                          ; reply sentinel
    (lwz 7 #x200 5) (stw 7 8 5)          ; fd
    (stw 6 0 3)                          ; HW_IPC_PPCMSG
    (li 7 #x11) (stw 7 4 3)              ; HW_IPC_PPCCTRL = IY1|X1
    wait3
    (lwz 9 #x220 5) (cmpwi 9 3) (bne wait3)
    ;; 4. Invalid command 0x63 -> -4 (FFFFFFFCh)
    (li 7 #x63) (stw 7 0 5)              ; cmd = 0x63 (invalid)
    (stw 8 4 5)                          ; reply sentinel
    (li 7 0) (stw 7 8 5)                 ; fd = 0
    (stw 6 0 3)                          ; HW_IPC_PPCMSG
    (li 7 #x11) (stw 7 4 3)              ; HW_IPC_PPCCTRL = IY1|X1
    wait4
    (lwz 9 #x220 5) (cmpwi 9 4) (bne wait4)
    done
    (b done))
  #x80004000))

;; Start Broadway at 80004000h.
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)

;; Step Starlet first so MMU, IY1/HW_ARMIRQMASK, and CPSR.I=0 are live before Broadway rings X1.
(starlet-step 20)
(let ((halted-pre (arm-halted *starlet*))
      (sctlr (aref (arm-cp15 *starlet*) +cp15-control+)))
  (starlet-step-dual 1024 4)
  (format t "starlet-init: halted=~D mmu=~D be=~D faults=~D~%"
          halted-pre
          (logand sctlr 1)
          (if (/= (logand sctlr #x80) 0) 1 0)
          *starlet-mmu-faults*)
  (format t "ipc-replies: done=~D open=~D ioctl=~D close=~D invalid=~8,'0X ioctl-out=~8,'0X~%"
          (sys.gc::gc-read32 #x10010220)
          (sys.gc::gc-read32 #x10010200)
          (sys.gc::gc-read32 #x10010204)
          (sys.gc::gc-read32 #x10010208)
          (sys.gc::gc-read32 #x1001020C)
          (sys.gc::gc-read32 #x10010120))
  (format t "ios-state: open=~D active=~D path=~8,'0X mode=~D ioctl=~D num=~D close=~D inv=~D disp=~D~%"
          (read-le32-mem2 #x10005000)
          (read-le32-mem2 #x10005004)
          (read-le32-mem2 #x10005008)
          (read-le32-mem2 #x1000500C)
          (read-le32-mem2 #x10005010)
          (read-le32-mem2 #x10005014)
          (read-le32-mem2 #x10005018)
          (read-le32-mem2 #x1000501C)
          (read-le32-mem2 #x10005020))
  (format t "irq-verify: armirq=~8,'0X ppcirq=~8,'0X arm-unmap=~D gc-unmap=~D unk=~D~%"
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030)
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
