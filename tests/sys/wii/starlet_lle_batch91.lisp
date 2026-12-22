;;;; starlet_lle_batch91.lisp - Wii LLE Batch 91: Coupled Broadway PowerPC + Live Starlet ARM926EJ-S
;;;; IOS Server (IOS_Open / IOS_Ioctlv scatter-gather HW AES-128-CBC & HW SHA-1 / IOS_Write /
;;;; IOS_Seek / IOS_Read / IOS_Close) over HW_IPC with MMU + IRQ.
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
;; byte-swapping Broadway big-endian MEM2 IPC request/reply/ioctlv words in software (UNVERIFIED live).
;; L1 translation table in MEM2 at 10000000h (16 KiB aligned):
;;   L1[0x0D8]: VA 0D800000h -> PA 0D800000h (1 MiB section, dom 0, Hollywood MMIO)
;;   L1[0x100]: VA 10000000h -> PA 10000000h (1 MiB section, dom 0, MEM2 IOS server + IPC buffers)
;;   L1[0xFFF]: VA FFF00000h -> PA FFF00000h (1 MiB section, dom 0, SRAM high vectors)
(mem-write 32 #x10000360 #x0D800C02 :le)
(mem-write 32 #x10000400 #x10000C02 :le)
(mem-write 32 #x10003FFC #xFFF00C02 :le)

;; Zero Starlet IOS server state block at 10005000h (16 LE words).
(dotimes (i 16)
  (mem-write 32 (+ #x10005000 (ash i 2)) 0 :le))

;; Seed "/dev/aes\0" at 10010140h.
(sys.gc::gc-write8 #x10010140 #x2F)
(sys.gc::gc-write8 #x10010141 #x64)
(sys.gc::gc-write8 #x10010142 #x65)
(sys.gc::gc-write8 #x10010143 #x76)
(sys.gc::gc-write8 #x10010144 #x2F)
(sys.gc::gc-write8 #x10010145 #x61)
(sys.gc::gc-write8 #x10010146 #x65)
(sys.gc::gc-write8 #x10010147 #x73)
(sys.gc::gc-write8 #x10010148 #x00)

;; Seed NIST SP 800-38A F.2.1 AES-128-CBC test vector in MEM2 (big-endian bytes):
;;   10010400h: plaintext (32 bytes = 2 blocks)
;;   10010440h: key       (16 bytes)
;;   10010480h: ciphertext dst (32 bytes, cleared)
;;   100104C0h: IV        (16 bytes)
;;   10010500h: decrypted plaintext dst (32 bytes, cleared)
(sys.gc::gc-write32 #x10010400 #x6BC1BEE2)
(sys.gc::gc-write32 #x10010404 #x2E409F96)
(sys.gc::gc-write32 #x10010408 #xE93D7E11)
(sys.gc::gc-write32 #x1001040C #x7393172A)
(sys.gc::gc-write32 #x10010410 #xAE2D8A57)
(sys.gc::gc-write32 #x10010414 #x1E03AC9C)
(sys.gc::gc-write32 #x10010418 #x9EB76FAC)
(sys.gc::gc-write32 #x1001041C #x45AF8E51)
(sys.gc::gc-write32 #x10010440 #x2B7E1516)
(sys.gc::gc-write32 #x10010444 #x28AED2A6)
(sys.gc::gc-write32 #x10010448 #xABF71588)
(sys.gc::gc-write32 #x1001044C #x09CF4F3C)
(sys.gc::gc-write32 #x100104C0 #x00010203)
(sys.gc::gc-write32 #x100104C4 #x04050607)
(sys.gc::gc-write32 #x100104C8 #x08090A0B)
(sys.gc::gc-write32 #x100104CC #x0C0D0E0F)
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x10010480 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10010500 (ash i 2)) 0))

;; Seed 64-byte raw SHA-1 message block (00..3Fh) at 10010540h and clear digest dst at 10010580h.
(dotimes (i 64)
  (sys.gc::gc-write8 (+ #x10010540 i) i))
(dotimes (i 5)
  (sys.gc::gc-write32 (+ #x10010580 (ash i 2)) 0))

;; Seed IOS_Write payload at 10010600h (16 bytes) and clear IOS_Read dst at 10010640h.
(sys.gc::gc-write32 #x10010600 #xA1B2C3D4)
(sys.gc::gc-write32 #x10010604 #x11223344)
(sys.gc::gc-write32 #x10010608 #x55667788)
(sys.gc::gc-write32 #x1001060C #x99AABBCC)
(sys.gc::gc-write32 #x10010640 0)
(sys.gc::gc-write32 #x10010644 0)

;; Seed IOS_Ioctlv scatter-gather {ptr, len} vector arrays in MEM2 (big-endian):
;;   10010300h: AES-128-CBC encrypt (in0=plain, in1=key, out0=cipher, out1=iv)
(sys.gc::gc-write32 #x10010300 #x10010400) (sys.gc::gc-write32 #x10010304 #x20)
(sys.gc::gc-write32 #x10010308 #x10010440) (sys.gc::gc-write32 #x1001030C #x10)
(sys.gc::gc-write32 #x10010310 #x10010480) (sys.gc::gc-write32 #x10010314 #x20)
(sys.gc::gc-write32 #x10010318 #x100104C0) (sys.gc::gc-write32 #x1001031C #x10)
;;   10010320h: AES-128-CBC decrypt (in0=cipher, in1=key, out0=decrypted, out1=iv)
(sys.gc::gc-write32 #x10010320 #x10010480) (sys.gc::gc-write32 #x10010324 #x20)
(sys.gc::gc-write32 #x10010328 #x10010440) (sys.gc::gc-write32 #x1001032C #x10)
(sys.gc::gc-write32 #x10010330 #x10010500) (sys.gc::gc-write32 #x10010334 #x20)
(sys.gc::gc-write32 #x10010338 #x100104C0) (sys.gc::gc-write32 #x1001033C #x10)
;;   10010340h: SHA-1 1-block compress (in0=msg64, out0=digest20)
(sys.gc::gc-write32 #x10010340 #x10010540) (sys.gc::gc-write32 #x10010344 #x40)
(sys.gc::gc-write32 #x10010348 #x10010580) (sys.gc::gc-write32 #x1001034C #x14)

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

;; Live Starlet ARM926EJ-S IOS Server in MEM2 at 10004000h (LE ARMv5TEJ).
(mem-write 32 #x10004000 #xE59F0550 :le) ; LDR R0, =0D800000h
(mem-write 32 #x10004004 #xE59F4550 :le) ; LDR R4, =10005000h
(mem-write 32 #x10004008 #xE5901000 :le) ; LDR R1, [R0, #0x00] ; HW_IPC_PPCMSG
(mem-write 32 #x1000400C #xE5942020 :le) ; dispatch_count++
(mem-write 32 #x10004010 #xE2822001 :le)
(mem-write 32 #x10004014 #xE5842020 :le)
(mem-write 32 #x10004018 #xE5912000 :le) ; LDR R2, [R1, #0x00] ; BE cmd
(mem-write 32 #x1000401C #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x10004020 #xE3CCC8FF :le)
(mem-write 32 #x10004024 #xE1A02462 :le)
(mem-write 32 #x10004028 #xE022242C :le)
(mem-write 32 #x1000402C #xE3520001 :le) ; CMP R2, #1 ; IOS_Open
(mem-write 32 #x10004030 #x0A00000E :le) ; BEQ do_open
(mem-write 32 #x10004034 #xE3520002 :le) ; CMP R2, #2 ; IOS_Close
(mem-write 32 #x10004038 #x0A00001D :le) ; BEQ do_close
(mem-write 32 #x1000403C #xE3520003 :le) ; CMP R2, #3 ; IOS_Read
(mem-write 32 #x10004040 #x0A000066 :le) ; BEQ do_read
(mem-write 32 #x10004044 #xE3520004 :le) ; CMP R2, #4 ; IOS_Write
(mem-write 32 #x10004048 #x0A00002A :le) ; BEQ do_write
(mem-write 32 #x1000404C #xE3520005 :le) ; CMP R2, #5 ; IOS_Seek
(mem-write 32 #x10004050 #x0A00004E :le) ; BEQ do_seek
(mem-write 32 #x10004054 #xE3520007 :le) ; CMP R2, #7 ; IOS_Ioctlv
(mem-write 32 #x10004058 #x0A000086 :le) ; BEQ do_ioctlv
(mem-write 32 #x1000405C #xE594201C :le) ; invalid_count++
(mem-write 32 #x10004060 #xE2822001 :le)
(mem-write 32 #x10004064 #xE584201C :le)
(mem-write 32 #x10004068 #xE3E03003 :le) ; MVN R3, #3 ; -4 IOS_EINVAL
(mem-write 32 #x1000406C #xEA00012E :le) ; B send_reply
;; do_open (10004070h):
(mem-write 32 #x10004070 #xE5943000 :le) ; open_count++ -> new fd
(mem-write 32 #x10004074 #xE2833001 :le)
(mem-write 32 #x10004078 #xE5843000 :le)
(mem-write 32 #x1000407C #xE5843004 :le) ; active_fd = fd
(mem-write 32 #x10004080 #xE591200C :le) ; BE path_ptr
(mem-write 32 #x10004084 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x10004088 #xE3CCC8FF :le)
(mem-write 32 #x1000408C #xE1A02462 :le)
(mem-write 32 #x10004090 #xE022242C :le)
(mem-write 32 #x10004094 #xE5842008 :le)
(mem-write 32 #x10004098 #xE5912010 :le) ; BE mode
(mem-write 32 #x1000409C #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x100040A0 #xE3CCC8FF :le)
(mem-write 32 #x100040A4 #xE1A02462 :le)
(mem-write 32 #x100040A8 #xE022242C :le)
(mem-write 32 #x100040AC #xE584200C :le)
(mem-write 32 #x100040B0 #xEA00011D :le) ; B send_reply
;; do_close (100040B4h):
(mem-write 32 #x100040B4 #xE5912008 :le) ; BE fd
(mem-write 32 #x100040B8 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x100040BC #xE3CCC8FF :le)
(mem-write 32 #x100040C0 #xE1A02462 :le)
(mem-write 32 #x100040C4 #xE022242C :le)
(mem-write 32 #x100040C8 #xE5945004 :le) ; active_fd
(mem-write 32 #x100040CC #xE1520005 :le)
(mem-write 32 #x100040D0 #x0A000001 :le) ; BEQ close_ok
(mem-write 32 #x100040D4 #xE3E03005 :le) ; -6 bad fd
(mem-write 32 #x100040D8 #xEA000113 :le) ; B send_reply
;; close_ok (100040DCh):
(mem-write 32 #x100040DC #xE3A02000 :le)
(mem-write 32 #x100040E0 #xE5842004 :le) ; active_fd = 0
(mem-write 32 #x100040E4 #xE5942018 :le) ; close_count++
(mem-write 32 #x100040E8 #xE2822001 :le)
(mem-write 32 #x100040EC #xE5842018 :le)
(mem-write 32 #x100040F0 #xE3A03000 :le) ; IOS_OK
(mem-write 32 #x100040F4 #xEA00010C :le) ; B send_reply
;; do_write (100040F8h):
(mem-write 32 #x100040F8 #xE5912008 :le) ; BE fd
(mem-write 32 #x100040FC #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x10004100 #xE3CCC8FF :le)
(mem-write 32 #x10004104 #xE1A02462 :le)
(mem-write 32 #x10004108 #xE022242C :le)
(mem-write 32 #x1000410C #xE5945004 :le)
(mem-write 32 #x10004110 #xE1520005 :le)
(mem-write 32 #x10004114 #x0A000001 :le) ; BEQ write_ok
(mem-write 32 #x10004118 #xE3E03005 :le)
(mem-write 32 #x1000411C #xEA000102 :le) ; B send_reply
;; write_ok (10004120h):
(mem-write 32 #x10004120 #xE5942028 :le) ; write_count++
(mem-write 32 #x10004124 #xE2822001 :le)
(mem-write 32 #x10004128 #xE5842028 :le)
(mem-write 32 #x1000412C #xE591600C :le) ; BE buf_pa
(mem-write 32 #x10004130 #xE026C866 :le) ; bswap32 R6
(mem-write 32 #x10004134 #xE3CCC8FF :le)
(mem-write 32 #x10004138 #xE1A06466 :le)
(mem-write 32 #x1000413C #xE026642C :le)
(mem-write 32 #x10004140 #xE5917010 :le) ; BE len
(mem-write 32 #x10004144 #xE027C867 :le) ; bswap32 R7
(mem-write 32 #x10004148 #xE3CCC8FF :le)
(mem-write 32 #x1000414C #xE1A07467 :le)
(mem-write 32 #x10004150 #xE027742C :le)
(mem-write 32 #x10004154 #xE5945030 :le) ; cursor
(mem-write 32 #x10004158 #xE2848C01 :le) ; R8 = 10005100h staging buf
(mem-write 32 #x1000415C #xE0888005 :le) ; R8 = staging + cursor
(mem-write 32 #x10004160 #xE3A09000 :le) ; i = 0
;; write_lp (10004164h):
(mem-write 32 #x10004164 #xE1590007 :le)
(mem-write 32 #x10004168 #x2A000003 :le) ; BCS write_done
(mem-write 32 #x1000416C #xE7D62009 :le)
(mem-write 32 #x10004170 #xE7C82009 :le)
(mem-write 32 #x10004174 #xE2899001 :le)
(mem-write 32 #x10004178 #xEAFFFFF9 :le) ; B write_lp
;; write_done (1000417Ch):
(mem-write 32 #x1000417C #xE0855007 :le)
(mem-write 32 #x10004180 #xE5845030 :le) ; cursor += len
(mem-write 32 #x10004184 #xE3A03000 :le)
(mem-write 32 #x10004188 #xE0833007 :le) ; reply = len
(mem-write 32 #x1000418C #xEA0000E6 :le) ; B send_reply
;; do_seek (10004190h):
(mem-write 32 #x10004190 #xE5912008 :le) ; BE fd
(mem-write 32 #x10004194 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x10004198 #xE3CCC8FF :le)
(mem-write 32 #x1000419C #xE1A02462 :le)
(mem-write 32 #x100041A0 #xE022242C :le)
(mem-write 32 #x100041A4 #xE5945004 :le)
(mem-write 32 #x100041A8 #xE1520005 :le)
(mem-write 32 #x100041AC #x0A000001 :le) ; BEQ seek_ok
(mem-write 32 #x100041B0 #xE3E03005 :le)
(mem-write 32 #x100041B4 #xEA0000DC :le) ; B send_reply
;; seek_ok (100041B8h):
(mem-write 32 #x100041B8 #xE594202C :le) ; seek_count++
(mem-write 32 #x100041BC #xE2822001 :le)
(mem-write 32 #x100041C0 #xE584202C :le)
(mem-write 32 #x100041C4 #xE591300C :le) ; BE where
(mem-write 32 #x100041C8 #xE023C863 :le) ; bswap32 R3
(mem-write 32 #x100041CC #xE3CCC8FF :le)
(mem-write 32 #x100041D0 #xE1A03463 :le)
(mem-write 32 #x100041D4 #xE023342C :le)
(mem-write 32 #x100041D8 #xE5843030 :le) ; cursor = where
(mem-write 32 #x100041DC #xEA0000D2 :le) ; B send_reply
;; do_read (100041E0h):
(mem-write 32 #x100041E0 #xE5912008 :le) ; BE fd
(mem-write 32 #x100041E4 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x100041E8 #xE3CCC8FF :le)
(mem-write 32 #x100041EC #xE1A02462 :le)
(mem-write 32 #x100041F0 #xE022242C :le)
(mem-write 32 #x100041F4 #xE5945004 :le)
(mem-write 32 #x100041F8 #xE1520005 :le)
(mem-write 32 #x100041FC #x0A000001 :le) ; BEQ read_ok
(mem-write 32 #x10004200 #xE3E03005 :le)
(mem-write 32 #x10004204 #xEA0000C8 :le) ; B send_reply
;; read_ok (10004208h):
(mem-write 32 #x10004208 #xE5942024 :le) ; read_count++
(mem-write 32 #x1000420C #xE2822001 :le)
(mem-write 32 #x10004210 #xE5842024 :le)
(mem-write 32 #x10004214 #xE591600C :le) ; BE buf_pa
(mem-write 32 #x10004218 #xE026C866 :le) ; bswap32 R6
(mem-write 32 #x1000421C #xE3CCC8FF :le)
(mem-write 32 #x10004220 #xE1A06466 :le)
(mem-write 32 #x10004224 #xE026642C :le)
(mem-write 32 #x10004228 #xE5917010 :le) ; BE len
(mem-write 32 #x1000422C #xE027C867 :le) ; bswap32 R7
(mem-write 32 #x10004230 #xE3CCC8FF :le)
(mem-write 32 #x10004234 #xE1A07467 :le)
(mem-write 32 #x10004238 #xE027742C :le)
(mem-write 32 #x1000423C #xE5945030 :le) ; cursor
(mem-write 32 #x10004240 #xE2848C01 :le) ; R8 = 10005100h staging buf
(mem-write 32 #x10004244 #xE0888005 :le) ; R8 = staging + cursor
(mem-write 32 #x10004248 #xE3A09000 :le) ; i = 0
;; read_lp (1000424Ch):
(mem-write 32 #x1000424C #xE1590007 :le)
(mem-write 32 #x10004250 #x2A000003 :le) ; BCS read_done
(mem-write 32 #x10004254 #xE7D82009 :le)
(mem-write 32 #x10004258 #xE7C62009 :le)
(mem-write 32 #x1000425C #xE2899001 :le)
(mem-write 32 #x10004260 #xEAFFFFF9 :le) ; B read_lp
;; read_done (10004264h):
(mem-write 32 #x10004264 #xE0855007 :le)
(mem-write 32 #x10004268 #xE5845030 :le) ; cursor += len
(mem-write 32 #x1000426C #xE3A03000 :le)
(mem-write 32 #x10004270 #xE0833007 :le) ; reply = len
(mem-write 32 #x10004274 #xEA0000AC :le) ; B send_reply
;; do_ioctlv (10004278h):
(mem-write 32 #x10004278 #xE5912008 :le) ; BE fd
(mem-write 32 #x1000427C #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x10004280 #xE3CCC8FF :le)
(mem-write 32 #x10004284 #xE1A02462 :le)
(mem-write 32 #x10004288 #xE022242C :le)
(mem-write 32 #x1000428C #xE5945004 :le)
(mem-write 32 #x10004290 #xE1520005 :le)
(mem-write 32 #x10004294 #x0A000001 :le) ; BEQ ioctlv_ok
(mem-write 32 #x10004298 #xE3E03005 :le)
(mem-write 32 #x1000429C #xEA0000A2 :le) ; B send_reply
;; ioctlv_ok (100042A0h):
(mem-write 32 #x100042A0 #xE5942010 :le) ; ioctlv_count++
(mem-write 32 #x100042A4 #xE2822001 :le)
(mem-write 32 #x100042A8 #xE5842010 :le)
(mem-write 32 #x100042AC #xE591500C :le) ; BE ioctl_num
(mem-write 32 #x100042B0 #xE025C865 :le) ; bswap32 R5
(mem-write 32 #x100042B4 #xE3CCC8FF :le)
(mem-write 32 #x100042B8 #xE1A05465 :le)
(mem-write 32 #x100042BC #xE025542C :le)
(mem-write 32 #x100042C0 #xE5845014 :le)
(mem-write 32 #x100042C4 #xE5916018 :le) ; BE vec_pa
(mem-write 32 #x100042C8 #xE026C866 :le) ; bswap32 R6
(mem-write 32 #x100042CC #xE3CCC8FF :le)
(mem-write 32 #x100042D0 #xE1A06466 :le)
(mem-write 32 #x100042D4 #xE026642C :le)
(mem-write 32 #x100042D8 #xE3550002 :le) ; AES_ENCRYPT?
(mem-write 32 #x100042DC #x0A000005 :le) ; BEQ do_aes_enc
(mem-write 32 #x100042E0 #xE3550003 :le) ; AES_DECRYPT?
(mem-write 32 #x100042E4 #x0A000008 :le) ; BEQ do_aes_dec
(mem-write 32 #x100042E8 #xE3550001 :le) ; SHA1_COMPRESS?
(mem-write 32 #x100042EC #x0A000054 :le) ; BEQ do_sha
(mem-write 32 #x100042F0 #xE3E03003 :le) ; -4 IOS_EINVAL
(mem-write 32 #x100042F4 #xEA00008C :le) ; B send_reply
;; do_aes_enc (100042F8h):
(mem-write 32 #x100042F8 #xE5942034 :le) ; aes_enc_count++
(mem-write 32 #x100042FC #xE2822001 :le)
(mem-write 32 #x10004300 #xE5842034 :le)
(mem-write 32 #x10004304 #xE59FA25C :le) ; R10 = 98000001h (EXEC|AES|ENC|2blks)
(mem-write 32 #x10004308 #xEA000003 :le) ; B aes_common
;; do_aes_dec (1000430Ch):
(mem-write 32 #x1000430C #xE5942038 :le) ; aes_dec_count++
(mem-write 32 #x10004310 #xE2822001 :le)
(mem-write 32 #x10004314 #xE5842038 :le)
(mem-write 32 #x10004318 #xE59FA24C :le) ; R10 = 90000001h (EXEC|AES|DEC|2blks)
;; aes_common (1000431Ch):
(mem-write 32 #x1000431C #xE59FB23C :le) ; R11 = 0D820000h (HW_AES base)
(mem-write 32 #x10004320 #xE5967000 :le) ; src_pa
(mem-write 32 #x10004324 #xE027C867 :le) ; bswap32 R7
(mem-write 32 #x10004328 #xE3CCC8FF :le)
(mem-write 32 #x1000432C #xE1A07467 :le)
(mem-write 32 #x10004330 #xE027742C :le)
(mem-write 32 #x10004334 #xE58B7004 :le) ; HW_AES_SRC
(mem-write 32 #x10004338 #xE5967010 :le) ; dst_pa
(mem-write 32 #x1000433C #xE027C867 :le) ; bswap32 R7
(mem-write 32 #x10004340 #xE3CCC8FF :le)
(mem-write 32 #x10004344 #xE1A07467 :le)
(mem-write 32 #x10004348 #xE027742C :le)
(mem-write 32 #x1000434C #xE58B7008 :le) ; HW_AES_DST
(mem-write 32 #x10004350 #xE5968008 :le) ; key_pa
(mem-write 32 #x10004354 #xE028C868 :le) ; bswap32 R8
(mem-write 32 #x10004358 #xE3CCC8FF :le)
(mem-write 32 #x1000435C #xE1A08468 :le)
(mem-write 32 #x10004360 #xE028842C :le)
(mem-write 32 #x10004364 #xE5982000 :le)
(mem-write 32 #x10004368 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x1000436C #xE3CCC8FF :le)
(mem-write 32 #x10004370 #xE1A02462 :le)
(mem-write 32 #x10004374 #xE022242C :le)
(mem-write 32 #x10004378 #xE58B200C :le) ; HW_AES_KEY[0]
(mem-write 32 #x1000437C #xE5982004 :le)
(mem-write 32 #x10004380 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x10004384 #xE3CCC8FF :le)
(mem-write 32 #x10004388 #xE1A02462 :le)
(mem-write 32 #x1000438C #xE022242C :le)
(mem-write 32 #x10004390 #xE58B200C :le) ; HW_AES_KEY[1]
(mem-write 32 #x10004394 #xE5982008 :le)
(mem-write 32 #x10004398 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x1000439C #xE3CCC8FF :le)
(mem-write 32 #x100043A0 #xE1A02462 :le)
(mem-write 32 #x100043A4 #xE022242C :le)
(mem-write 32 #x100043A8 #xE58B200C :le) ; HW_AES_KEY[2]
(mem-write 32 #x100043AC #xE598200C :le)
(mem-write 32 #x100043B0 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x100043B4 #xE3CCC8FF :le)
(mem-write 32 #x100043B8 #xE1A02462 :le)
(mem-write 32 #x100043BC #xE022242C :le)
(mem-write 32 #x100043C0 #xE58B200C :le) ; HW_AES_KEY[3]
(mem-write 32 #x100043C4 #xE5968018 :le) ; iv_pa
(mem-write 32 #x100043C8 #xE028C868 :le) ; bswap32 R8
(mem-write 32 #x100043CC #xE3CCC8FF :le)
(mem-write 32 #x100043D0 #xE1A08468 :le)
(mem-write 32 #x100043D4 #xE028842C :le)
(mem-write 32 #x100043D8 #xE5982000 :le)
(mem-write 32 #x100043DC #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x100043E0 #xE3CCC8FF :le)
(mem-write 32 #x100043E4 #xE1A02462 :le)
(mem-write 32 #x100043E8 #xE022242C :le)
(mem-write 32 #x100043EC #xE58B2010 :le) ; HW_AES_IV[0]
(mem-write 32 #x100043F0 #xE5982004 :le)
(mem-write 32 #x100043F4 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x100043F8 #xE3CCC8FF :le)
(mem-write 32 #x100043FC #xE1A02462 :le)
(mem-write 32 #x10004400 #xE022242C :le)
(mem-write 32 #x10004404 #xE58B2010 :le) ; HW_AES_IV[1]
(mem-write 32 #x10004408 #xE5982008 :le)
(mem-write 32 #x1000440C #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x10004410 #xE3CCC8FF :le)
(mem-write 32 #x10004414 #xE1A02462 :le)
(mem-write 32 #x10004418 #xE022242C :le)
(mem-write 32 #x1000441C #xE58B2010 :le) ; HW_AES_IV[2]
(mem-write 32 #x10004420 #xE598200C :le)
(mem-write 32 #x10004424 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x10004428 #xE3CCC8FF :le)
(mem-write 32 #x1000442C #xE1A02462 :le)
(mem-write 32 #x10004430 #xE022242C :le)
(mem-write 32 #x10004434 #xE58B2010 :le) ; HW_AES_IV[3]
(mem-write 32 #x10004438 #xE58BA000 :le) ; HW_AES_CTRL = EXEC
(mem-write 32 #x1000443C #xE3A03000 :le) ; IOS_OK
(mem-write 32 #x10004440 #xEA000039 :le) ; B send_reply
;; do_sha (10004444h):
(mem-write 32 #x10004444 #xE594203C :le) ; sha_count++
(mem-write 32 #x10004448 #xE2822001 :le)
(mem-write 32 #x1000444C #xE584203C :le)
(mem-write 32 #x10004450 #xE59FB10C :le) ; R11 = 0D830000h (HW_SHA base)
(mem-write 32 #x10004454 #xE59F2114 :le) ; LDR R2, =lit_sha_h0
(mem-write 32 #x10004458 #xE58B2008 :le) ; HW_SHA_H[0]
(mem-write 32 #x1000445C #xE59F2110 :le) ; LDR R2, =lit_sha_h1
(mem-write 32 #x10004460 #xE58B200C :le) ; HW_SHA_H[1]
(mem-write 32 #x10004464 #xE59F210C :le) ; LDR R2, =lit_sha_h2
(mem-write 32 #x10004468 #xE58B2010 :le) ; HW_SHA_H[2]
(mem-write 32 #x1000446C #xE59F2108 :le) ; LDR R2, =lit_sha_h3
(mem-write 32 #x10004470 #xE58B2014 :le) ; HW_SHA_H[3]
(mem-write 32 #x10004474 #xE59F2104 :le) ; LDR R2, =lit_sha_h4
(mem-write 32 #x10004478 #xE58B2018 :le) ; HW_SHA_H[4]
(mem-write 32 #x1000447C #xE5967000 :le) ; src_pa
(mem-write 32 #x10004480 #xE027C867 :le) ; bswap32 R7
(mem-write 32 #x10004484 #xE3CCC8FF :le)
(mem-write 32 #x10004488 #xE1A07467 :le)
(mem-write 32 #x1000448C #xE027742C :le)
(mem-write 32 #x10004490 #xE58B7004 :le) ; HW_SHA_SRC
(mem-write 32 #x10004494 #xE3A02480 :le) ; MOV R2, #80000000h (EXEC, 1 block)
(mem-write 32 #x10004498 #xE58B2000 :le) ; HW_SHA_CTRL = 80000000h
(mem-write 32 #x1000449C #xE5968008 :le) ; digest_dst_pa
(mem-write 32 #x100044A0 #xE028C868 :le) ; bswap32 R8
(mem-write 32 #x100044A4 #xE3CCC8FF :le)
(mem-write 32 #x100044A8 #xE1A08468 :le)
(mem-write 32 #x100044AC #xE028842C :le)
(mem-write 32 #x100044B0 #xE59B2008 :le)
(mem-write 32 #x100044B4 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x100044B8 #xE3CCC8FF :le)
(mem-write 32 #x100044BC #xE1A02462 :le)
(mem-write 32 #x100044C0 #xE022242C :le)
(mem-write 32 #x100044C4 #xE5882000 :le) ; digest[0]
(mem-write 32 #x100044C8 #xE59B200C :le)
(mem-write 32 #x100044CC #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x100044D0 #xE3CCC8FF :le)
(mem-write 32 #x100044D4 #xE1A02462 :le)
(mem-write 32 #x100044D8 #xE022242C :le)
(mem-write 32 #x100044DC #xE5882004 :le) ; digest[1]
(mem-write 32 #x100044E0 #xE59B2010 :le)
(mem-write 32 #x100044E4 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x100044E8 #xE3CCC8FF :le)
(mem-write 32 #x100044EC #xE1A02462 :le)
(mem-write 32 #x100044F0 #xE022242C :le)
(mem-write 32 #x100044F4 #xE5882008 :le) ; digest[2]
(mem-write 32 #x100044F8 #xE59B2014 :le)
(mem-write 32 #x100044FC #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x10004500 #xE3CCC8FF :le)
(mem-write 32 #x10004504 #xE1A02462 :le)
(mem-write 32 #x10004508 #xE022242C :le)
(mem-write 32 #x1000450C #xE588200C :le) ; digest[3]
(mem-write 32 #x10004510 #xE59B2018 :le)
(mem-write 32 #x10004514 #xE022C862 :le) ; bswap32 R2
(mem-write 32 #x10004518 #xE3CCC8FF :le)
(mem-write 32 #x1000451C #xE1A02462 :le)
(mem-write 32 #x10004520 #xE022242C :le)
(mem-write 32 #x10004524 #xE5882010 :le) ; digest[4]
(mem-write 32 #x10004528 #xE3A03000 :le) ; IOS_OK
;; send_reply (1000452Ch):
(mem-write 32 #x1000452C #xE023C863 :le) ; bswap32 R3
(mem-write 32 #x10004530 #xE3CCC8FF :le)
(mem-write 32 #x10004534 #xE1A03463 :le)
(mem-write 32 #x10004538 #xE023342C :le)
(mem-write 32 #x1000453C #xE5813004 :le) ; BE req->reply
(mem-write 32 #x10004540 #xE5801008 :le) ; HW_IPC_ARMMSG
(mem-write 32 #x10004544 #xE3A03015 :le) ; IY1|Y1|X1
(mem-write 32 #x10004548 #xE580300C :le) ; HW_IPC_ARMCTRL
(mem-write 32 #x1000454C #xE3A03101 :le) ; MOV R3, #40000000h (+hw-irq-ipc+)
(mem-write 32 #x10004550 #xE5803038 :le) ; W1C HW_ARMIRQFLAG
(mem-write 32 #x10004554 #xE25EF004 :le) ; SUBS PC, LR, #4
;; lit_hw (10004558h):
(mem-write 32 #x10004558 #x0D800000 :le) ; lit_hw = 0D800000h
;; lit_st (1000455Ch):
(mem-write 32 #x1000455C #x10005000 :le) ; lit_st = 10005000h
;; lit_aes (10004560h):
(mem-write 32 #x10004560 #x0D820000 :le) ; lit_aes = 0D820000h
;; lit_sha (10004564h):
(mem-write 32 #x10004564 #x0D830000 :le) ; lit_sha = 0D830000h
;; lit_aes_enc (10004568h):
(mem-write 32 #x10004568 #x98000001 :le) ; lit_aes_enc = 98000001h
;; lit_aes_dec (1000456Ch):
(mem-write 32 #x1000456C #x90000001 :le) ; lit_aes_dec = 90000001h
;; lit_sha_h0 (10004570h):
(mem-write 32 #x10004570 #x67452301 :le) ; lit_sha_h0 = 67452301h
;; lit_sha_h1 (10004574h):
(mem-write 32 #x10004574 #xEFCDAB89 :le) ; lit_sha_h1 = EFCDAB89h
;; lit_sha_h2 (10004578h):
(mem-write 32 #x10004578 #x98BADCFE :le) ; lit_sha_h2 = 98BADCFEh
;; lit_sha_h3 (1000457Ch):
(mem-write 32 #x1000457C #x10325476 :le) ; lit_sha_h3 = 10325476h
;; lit_sha_h4 (10004580h):
(mem-write 32 #x10004580 #xC3D2E1F0 :le) ; lit_sha_h4 = C3D2E1F0h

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
;; 1. IOS_Open("/dev/aes", 3) -> fd=1
;; 2. IOS_Ioctlv(fd, 2, 2, 2, 10010300h) -> HW AES-128-CBC encrypt (32B)
;; 3. IOS_Ioctlv(fd, 3, 2, 2, 10010320h) -> HW AES-128-CBC decrypt (32B)
;; 4. IOS_Ioctlv(fd, 1, 1, 1, 10010340h) -> HW SHA-1 compress (64B)
;; 5. IOS_Write(fd, 10010600h, 16) -> 16
;; 6. IOS_Seek(fd, 4, 0) -> 4
;; 7. IOS_Read(fd, 10010640h, 8) -> 8
;; 8. IOS_Close(fd) -> 0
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
    ;; 1. IOS_Open("/dev/aes", 3) -> fd=1
    (li 7 1) (stw 7 0 5)
    (stw 8 4 5)
    (li 7 0) (stw 7 8 5)
    (lis 7 #x1001) (ori 7 7 #x0140) (stw 7 #x0C 5)
    (li 7 3) (stw 7 #x10 5)
    (stw 6 0 3) (li 7 #x11) (stw 7 4 3)
    wait1 (lwz 9 #x220 5) (cmpwi 9 1) (bne wait1)
    ;; 2. IOS_Ioctlv AES-128-CBC encrypt
    (li 7 7) (stw 7 0 5)
    (stw 8 4 5)
    (lwz 7 #x200 5) (stw 7 8 5)
    (li 7 2) (stw 7 #x0C 5)
    (li 7 2) (stw 7 #x10 5)
    (li 7 2) (stw 7 #x14 5)
    (lis 7 #x1001) (ori 7 7 #x0300) (stw 7 #x18 5)
    (stw 6 0 3) (li 7 #x11) (stw 7 4 3)
    wait2 (lwz 9 #x220 5) (cmpwi 9 2) (bne wait2)
    ;; 3. IOS_Ioctlv AES-128-CBC decrypt
    (li 7 7) (stw 7 0 5)
    (stw 8 4 5)
    (lwz 7 #x200 5) (stw 7 8 5)
    (li 7 3) (stw 7 #x0C 5)
    (li 7 2) (stw 7 #x10 5)
    (li 7 2) (stw 7 #x14 5)
    (lis 7 #x1001) (ori 7 7 #x0320) (stw 7 #x18 5)
    (stw 6 0 3) (li 7 #x11) (stw 7 4 3)
    wait3 (lwz 9 #x220 5) (cmpwi 9 3) (bne wait3)
    ;; 4. IOS_Ioctlv SHA-1 1-block compress
    (li 7 7) (stw 7 0 5)
    (stw 8 4 5)
    (lwz 7 #x200 5) (stw 7 8 5)
    (li 7 1) (stw 7 #x0C 5)
    (li 7 1) (stw 7 #x10 5)
    (li 7 1) (stw 7 #x14 5)
    (lis 7 #x1001) (ori 7 7 #x0340) (stw 7 #x18 5)
    (stw 6 0 3) (li 7 #x11) (stw 7 4 3)
    wait4 (lwz 9 #x220 5) (cmpwi 9 4) (bne wait4)
    ;; 5. IOS_Write(fd, 10010600h, 16)
    (li 7 4) (stw 7 0 5)
    (stw 8 4 5)
    (lwz 7 #x200 5) (stw 7 8 5)
    (lis 7 #x1001) (ori 7 7 #x0600) (stw 7 #x0C 5)
    (li 7 16) (stw 7 #x10 5)
    (stw 6 0 3) (li 7 #x11) (stw 7 4 3)
    wait5 (lwz 9 #x220 5) (cmpwi 9 5) (bne wait5)
    ;; 6. IOS_Seek(fd, 4, 0)
    (li 7 5) (stw 7 0 5)
    (stw 8 4 5)
    (lwz 7 #x200 5) (stw 7 8 5)
    (li 7 4) (stw 7 #x0C 5)
    (li 7 0) (stw 7 #x10 5)
    (stw 6 0 3) (li 7 #x11) (stw 7 4 3)
    wait6 (lwz 9 #x220 5) (cmpwi 9 6) (bne wait6)
    ;; 7. IOS_Read(fd, 10010640h, 8)
    (li 7 3) (stw 7 0 5)
    (stw 8 4 5)
    (lwz 7 #x200 5) (stw 7 8 5)
    (lis 7 #x1001) (ori 7 7 #x0640) (stw 7 #x0C 5)
    (li 7 8) (stw 7 #x10 5)
    (stw 6 0 3) (li 7 #x11) (stw 7 4 3)
    wait7 (lwz 9 #x220 5) (cmpwi 9 7) (bne wait7)
    ;; 8. IOS_Close(fd)
    (li 7 2) (stw 7 0 5)
    (stw 8 4 5)
    (lwz 7 #x200 5) (stw 7 8 5)
    (stw 6 0 3) (li 7 #x11) (stw 7 4 3)
    wait8 (lwz 9 #x220 5) (cmpwi 9 8) (bne wait8)
    done (b done))
  #x80004000))

;; Start Broadway at 80004000h.
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)

;; Step Starlet first so MMU, IY1/HW_ARMIRQMASK, and CPSR.I=0 are live before Broadway rings X1.
(starlet-step 20)
(let ((halted-pre (arm-halted *starlet*))
      (sctlr (aref (arm-cp15 *starlet*) +cp15-control+)))
  (starlet-step-dual 4096 8)
  (format t "starlet-init: halted=~D mmu=~D be=~D faults=~D~%"
          halted-pre
          (logand sctlr 1)
          (if (/= (logand sctlr #x80) 0) 1 0)
          *starlet-mmu-faults*)
  (format t "ipc-replies: done=~D open=~D enc=~D dec=~D sha=~D wr=~D sk=~D rd=~D close=~D~%"
          (sys.gc::gc-read32 #x10010220)
          (sys.gc::gc-read32 #x10010200)
          (sys.gc::gc-read32 #x10010204)
          (sys.gc::gc-read32 #x10010208)
          (sys.gc::gc-read32 #x1001020C)
          (sys.gc::gc-read32 #x10010210)
          (sys.gc::gc-read32 #x10010214)
          (sys.gc::gc-read32 #x10010218)
          (sys.gc::gc-read32 #x1001021C))
  (format t "aes-ct: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          (sys.gc::gc-read32 #x10010480)
          (sys.gc::gc-read32 #x10010484)
          (sys.gc::gc-read32 #x10010488)
          (sys.gc::gc-read32 #x1001048C)
          (sys.gc::gc-read32 #x10010490)
          (sys.gc::gc-read32 #x10010494)
          (sys.gc::gc-read32 #x10010498)
          (sys.gc::gc-read32 #x1001049C))
  (let ((match 1))
    (declare (type u32 match))
    (dotimes (i 8)
      (when (/= (sys.gc::gc-read32 (+ #x10010500 (ash i 2)))
                (sys.gc::gc-read32 (+ #x10010400 (ash i 2))))
        (setq match 0)))
    (format t "aes-rt-match: ~D~%" match))
  (format t "sha1-raw: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          (sys.gc::gc-read32 #x10010580)
          (sys.gc::gc-read32 #x10010584)
          (sys.gc::gc-read32 #x10010588)
          (sys.gc::gc-read32 #x1001058C)
          (sys.gc::gc-read32 #x10010590))
  (format t "rw-seek: ~8,'0X ~8,'0X cursor=~D~%"
          (sys.gc::gc-read32 #x10010640)
          (sys.gc::gc-read32 #x10010644)
          (read-le32-mem2 #x10005030))
  (format t "ios-state: open=~D active=~D ioctlv=~D close=~D disp=~D rd=~D wr=~D sk=~D enc=~D dec=~D sha=~D~%"
          (read-le32-mem2 #x10005000)
          (read-le32-mem2 #x10005004)
          (read-le32-mem2 #x10005010)
          (read-le32-mem2 #x10005018)
          (read-le32-mem2 #x10005020)
          (read-le32-mem2 #x10005024)
          (read-le32-mem2 #x10005028)
          (read-le32-mem2 #x1000502C)
          (read-le32-mem2 #x10005034)
          (read-le32-mem2 #x10005038)
          (read-le32-mem2 #x1000503C))
  (format t "irq-verify: armirq=~8,'0X ppcirq=~8,'0X arm-unmap=~D gc-unmap=~D unk=~D~%"
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030)
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
