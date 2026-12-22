;;;; starlet_lle_batch76.lisp - Wii LLE Batch 76: Starlet ARM926EJ-S MMU AP=0
;;;; SCTLR.S/R (System/ROM read-only protection, all 4 S/R combinations),
;;;; SVC STMIA/LDMIA {SP, LR}^ (user-bank register transfer without clobbering
;;;; SVC banked regs), LDMFD SP!, {R4, PC}^ exception return to Thumb state,
;;;; and Thumb+USR -> SWI -> SVC -> USR (Thumb) syscall round-trip with MMU on.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; UNVERIFIED against live Hollywood silicon timing and exception behavior.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)

(let ((l1-pa    #x10010000) ; 16 KiB L1 translation table (4096 entries)
      (l2v-pa   #x10014000) ; 1 KiB Coarse L2 for FFF00000h..FFFFFFFFh (high vectors)
      (l2r-pa   #x10015000) ; 1 KiB Coarse L2 for 26000000h..260FFFFFh (AP=0 ROM/System)
      (vec-pa   #x10020000) ; High exception vectors (mapped at FFFF0000h)
      (main-pa  #x10020100) ; SVC setup + AP=0 SVC tests + STM/LDM ^ -> USR
      (usr-pa   #x10020400) ; USR AP=0 tests -> BX thumb-pa+1
      (thumb-pa #x10020600) ; Thumb USR -> SWI #33h -> SWI #7Fh -> spin
      (swi-pa   #x10020800) ; SWI handler (ARM & Thumb callers)
      (dabt-pa  #x10021000) ; Data Abort handler (ABT mode)
      (data-pa  #x10022000) ; Log buffer (32 words)
      (ctx-pa   #x10023000) ; STM/LDM ^ scratch buffer
      (rom-pa   #x10030000) ; 4 KiB backing for AP=0 page
      (usr-sp   #x10038000) ; USR/SYS stack top
      (svc-sp   #x10039000) ; Banked SVC stack top
      (abt-sp   #x1003A000)) ; Banked ABT stack top
  (declare (type u32 l1-pa l2v-pa l2r-pa vec-pa main-pa usr-pa thumb-pa swi-pa
                     dabt-pa data-pa ctx-pa rom-pa usr-sp svc-sp abt-sp))

  ;; Explicitly zero L1, L2 tables, log buffer, and ctx buffer (gc-reset does not clear MEM2).
  (dotimes (i 4096)
    (arm-bus-write32 (+ l1-pa (ash i 2)) 0))
  (dotimes (i 256)
    (arm-bus-write32 (+ l2v-pa (ash i 2)) 0)
    (arm-bus-write32 (+ l2r-pa (ash i 2)) 0))
  (dotimes (i 32)
    (arm-bus-write32 (+ data-pa (ash i 2)) 0))
  (dotimes (i 4)
    (arm-bus-write32 (+ ctx-pa (ash i 2)) 0))

  ;; Seed AP=0 backing page (little-endian for Starlet).
  (arm-bus-write32 rom-pa #x5A5AA5A5)

  ;; Identity 1 MiB sections (AP=3 RW, domain 0 client, type 2; LE page tables for Starlet):
  (arm-bus-write32 (+ l1-pa (ash #x000 2)) #x00000C12)
  (arm-bus-write32 (+ l1-pa (ash #x0D0 2)) #x0D000C12)
  (arm-bus-write32 (+ l1-pa (ash #x0D4 2)) #x0D400C12)
  (arm-bus-write32 (+ l1-pa (ash #x100 2)) #x10000C12)

  ;; 26000000h: Coarse L2, domain 0 client, type 1.
  ;;   26000000h (l2r[0]): 4 KiB Small page, uniform AP=0 (#x002) -> SCTLR.S/R controlled
  (arm-bus-write32 (+ l1-pa (ash #x260 2)) (logior l2r-pa #x001))
  (arm-bus-write32 (+ l2r-pa #x00) (logior rom-pa #x002))

  ;; Coarse L2 for FFF00000h..FFFFFFFFh: map FFFF0000h (l2v[F0h]) -> vec-pa (4 KiB Small, AP=3).
  (arm-bus-write32 (+ l1-pa (ash #xFFF 2)) (logior l2v-pa #x001))
  (arm-bus-write32 (+ l2v-pa (ash #xF0 2)) (logior vec-pa #xFF2))

  ;; High exception vectors at FFFF0000h (PA vec-pa).
  (arm-bus-write32 (+ vec-pa #x00) #xEAFFFFFE) ; Reset
  (arm-bus-write32 (+ vec-pa #x04) #xEAFFFFFE) ; UND
  (arm-bus-write32 (+ vec-pa #x08) #xE59FF018) ; SVC (SWI) -> [vec+28h]
  (arm-bus-write32 (+ vec-pa #x0C) #xEAFFFFFE) ; PABT
  (arm-bus-write32 (+ vec-pa #x10) #xE59FF018) ; DABT -> [vec+30h]
  (arm-bus-write32 (+ vec-pa #x14) #xEAFFFFFE) ; Reserved
  (arm-bus-write32 (+ vec-pa #x18) #xEAFFFFFE) ; IRQ
  (arm-bus-write32 (+ vec-pa #x1C) #xEAFFFFFE) ; FIQ
  (arm-bus-write32 (+ vec-pa #x28) swi-pa)
  (arm-bus-write32 (+ vec-pa #x30) dabt-pa)

  ;; main-pa (SVC setup + AP=0 SVC S/R tests + STMIA/LDMIA ^ -> enter USR):
  (arm-bus-write32 (+ main-pa #x00) #xE59F00DC) ; LDR R0, =l1-pa
  (arm-bus-write32 (+ main-pa #x04) #xEE020F10) ; MCR c2, c0, 0 (TTBR0)
  (arm-bus-write32 (+ main-pa #x08) #xE3A00055) ; MOV R0, #0x55 (domains 0..3 client)
  (arm-bus-write32 (+ main-pa #x0C) #xEE030F10) ; MCR c3, c0, 0 (DACR)
  (arm-bus-write32 (+ main-pa #x10) #xEE110F10) ; MRC c1, c0, 0 (SCTLR)
  (arm-bus-write32 (+ main-pa #x14) #xE3800A02) ; ORR R0, R0, #0x2000 (HIVECS)
  (arm-bus-write32 (+ main-pa #x18) #xE3800001) ; ORR R0, R0, #1 (MMU enable, S=0 R=0)
  (arm-bus-write32 (+ main-pa #x1C) #xEE010F10) ; MCR c1, c0, 0 (SCTLR)
  (arm-bus-write32 (+ main-pa #x20) #xE59FD0C0) ; LDR SP, =svc-sp
  (arm-bus-write32 (+ main-pa #x24) #xE321F0D7) ; MSR CPSR_c, #0xD7 (ABT, I/F masked)
  (arm-bus-write32 (+ main-pa #x28) #xE59FD0BC) ; LDR SP, =abt-sp
  (arm-bus-write32 (+ main-pa #x2C) #xE321F0D3) ; MSR CPSR_c, #0xD3 (SVC, I/F masked)
  (arm-bus-write32 (+ main-pa #x30) #xE59F80B8) ; LDR R8, =R8_SENT
  (arm-bus-write32 (+ main-pa #x34) #xE59F40B8) ; LDR R4, =data-pa
  (arm-bus-write32 (+ main-pa #x38) #xE59F50B8) ; LDR R5, =26000000h (AP=0)
  (arm-bus-write32 (+ main-pa #x3C) #xE59F00B8) ; LDR R0, =DEAD0001h
  (arm-bus-write32 (+ main-pa #x40) #xE5950000) ; LDR R0, [R5] (faults: S=0 R=0)
  (arm-bus-write32 (+ main-pa #x44) #xE5840000) ; log[0] = R0
  (arm-bus-write32 (+ main-pa #x48) #xEE110F10) ; MRC SCTLR
  (arm-bus-write32 (+ main-pa #x4C) #xE3C00C03) ; BIC R0, R0, #0x300 (clear S,R)
  (arm-bus-write32 (+ main-pa #x50) #xE3800C01) ; ORR R0, R0, #0x100 (S=1, R=0)
  (arm-bus-write32 (+ main-pa #x54) #xEE010F10) ; MCR SCTLR (flushes TLB)
  (arm-bus-write32 (+ main-pa #x58) #xE5950000) ; LDR R0, [R5] (OK: S=1 R=0 priv RO)
  (arm-bus-write32 (+ main-pa #x5C) #xE5840004) ; log[1] = R0 (5A5AA5A5h)
  (arm-bus-write32 (+ main-pa #x60) #xE59F0098) ; LDR R0, =BAD00001h
  (arm-bus-write32 (+ main-pa #x64) #xE5850000) ; STR R0, [R5] (faults: priv RO)
  (arm-bus-write32 (+ main-pa #x68) #xE5950000) ; LDR R0, [R5] (still 5A5AA5A5h)
  (arm-bus-write32 (+ main-pa #x6C) #xE5840008) ; log[2] = R0
  (arm-bus-write32 (+ main-pa #x70) #xEE110F10) ; MRC SCTLR
  (arm-bus-write32 (+ main-pa #x74) #xE3800C03) ; ORR R0, R0, #0x300 (S=1, R=1)
  (arm-bus-write32 (+ main-pa #x78) #xEE010F10) ; MCR SCTLR (flushes TLB)
  (arm-bus-write32 (+ main-pa #x7C) #xE59F0080) ; LDR R0, =DEAD0002h
  (arm-bus-write32 (+ main-pa #x80) #xE5950000) ; LDR R0, [R5] (faults: S=1 R=1)
  (arm-bus-write32 (+ main-pa #x84) #xE584000C) ; log[3] = R0
  (arm-bus-write32 (+ main-pa #x88) #xEE110F10) ; MRC SCTLR
  (arm-bus-write32 (+ main-pa #x8C) #xE3C00C02) ; BIC R0, R0, #0x200 (S=1, R=0)
  (arm-bus-write32 (+ main-pa #x90) #xEE010F10) ; MCR SCTLR (flushes TLB)
  (arm-bus-write32 (+ main-pa #x94) #xE321F0DF) ; MSR CPSR_c, #0xDF (SYS to seed USR SP/LR)
  (arm-bus-write32 (+ main-pa #x98) #xE59FD068) ; LDR SP, =usr-sp
  (arm-bus-write32 (+ main-pa #x9C) #xE59FE068) ; LDR LR, =DEAD1234h
  (arm-bus-write32 (+ main-pa #xA0) #xE321F0D3) ; MSR CPSR_c, #0xD3 (back to SVC)
  (arm-bus-write32 (+ main-pa #xA4) #xE59FE064) ; LDR LR, =CAFEBABEh (SVC LR)
  (arm-bus-write32 (+ main-pa #xA8) #xE59F0064) ; LDR R0, =ctx-pa
  (arm-bus-write32 (+ main-pa #xAC) #xE8C06000) ; STMIA R0, {SP, LR}^
  (arm-bus-write32 (+ main-pa #xB0) #xE5901000) ; LDR R1, [R0, #0] (saved SP_usr)
  (arm-bus-write32 (+ main-pa #xB4) #xE5841010) ; log[4] = saved SP_usr
  (arm-bus-write32 (+ main-pa #xB8) #xE5901004) ; LDR R1, [R0, #4] (saved LR_usr)
  (arm-bus-write32 (+ main-pa #xBC) #xE5841014) ; log[5] = saved LR_usr
  (arm-bus-write32 (+ main-pa #xC0) #xE59F1050) ; LDR R1, =10038100h
  (arm-bus-write32 (+ main-pa #xC4) #xE5801000) ; ctx[0] = new SP_usr
  (arm-bus-write32 (+ main-pa #xC8) #xE59F104C) ; LDR R1, =BEEF5678h
  (arm-bus-write32 (+ main-pa #xCC) #xE5801004) ; ctx[1] = new LR_usr
  (arm-bus-write32 (+ main-pa #xD0) #xE8D06000) ; LDMIA R0, {SP, LR}^
  (arm-bus-write32 (+ main-pa #xD4) #xE584D018) ; log[6] = SP_svc (unchanged)
  (arm-bus-write32 (+ main-pa #xD8) #xE584E01C) ; log[7] = LR_svc (unchanged)
  (arm-bus-write32 (+ main-pa #xDC) #xE321F0D0) ; MSR CPSR_c, #0xD0 (USR, I/F masked)
  (arm-bus-write32 (+ main-pa #xE0) #xE59FF038) ; LDR PC, =usr-pa
  (arm-bus-write32 (+ main-pa #xE4) #x10010000) ; l1-pa
  (arm-bus-write32 (+ main-pa #xE8) #x10039000) ; svc-sp
  (arm-bus-write32 (+ main-pa #xEC) #x1003A000) ; abt-sp
  (arm-bus-write32 (+ main-pa #xF0) #x88887777) ; R8 sentinel
  (arm-bus-write32 (+ main-pa #xF4) #x10022000) ; data-pa
  (arm-bus-write32 (+ main-pa #xF8) #x26000000) ; AP=0 VA
  (arm-bus-write32 (+ main-pa #xFC) #xDEAD0001) ; sentinel 1
  (arm-bus-write32 (+ main-pa #x100) #xBAD00001) ; bad write 1
  (arm-bus-write32 (+ main-pa #x104) #xDEAD0002) ; sentinel 2
  (arm-bus-write32 (+ main-pa #x108) #x10038000) ; usr-sp
  (arm-bus-write32 (+ main-pa #x10C) #xDEAD1234) ; usr-lr
  (arm-bus-write32 (+ main-pa #x110) #xCAFEBABE) ; svc-lr
  (arm-bus-write32 (+ main-pa #x114) #x10023000) ; ctx-pa
  (arm-bus-write32 (+ main-pa #x118) #x10038100) ; new usr-sp
  (arm-bus-write32 (+ main-pa #x11C) #xBEEF5678) ; new usr-lr
  (arm-bus-write32 (+ main-pa #x120) #x10020400) ; usr-pa

  ;; usr-pa (USR verifies LDMIA ^, AP=0 S=1/R=0 & S=0/R=1, BX to Thumb):
  (arm-bus-write32 (+ usr-pa #x00) #xE59F4050) ; LDR R4, =data-pa
  (arm-bus-write32 (+ usr-pa #x04) #xE59F5050) ; LDR R5, =26000000h (AP=0)
  (arm-bus-write32 (+ usr-pa #x08) #xE584D020) ; log[8] = SP_usr (10038100h)
  (arm-bus-write32 (+ usr-pa #x0C) #xE584E024) ; log[9] = LR_usr (BEEF5678h)
  (arm-bus-write32 (+ usr-pa #x10) #xE59F0048) ; LDR R0, =DEAD0003h
  (arm-bus-write32 (+ usr-pa #x14) #xE5950000) ; LDR R0, [R5] (faults: USR under S=1 R=0)
  (arm-bus-write32 (+ usr-pa #x18) #xE5840028) ; log[10] = R0
  (arm-bus-write32 (+ usr-pa #x1C) #xEF000001) ; SWI #1 (set S=0, R=1)
  (arm-bus-write32 (+ usr-pa #x20) #xE5950000) ; LDR R0, [R5] (OK: USR RO under S=0 R=1)
  (arm-bus-write32 (+ usr-pa #x24) #xE584002C) ; log[11] = R0 (5A5AA5A5h)
  (arm-bus-write32 (+ usr-pa #x28) #xE59F0034) ; LDR R0, =BAD00002h
  (arm-bus-write32 (+ usr-pa #x2C) #xE5850000) ; STR R0, [R5] (faults: USR write RO)
  (arm-bus-write32 (+ usr-pa #x30) #xE5950000) ; LDR R0, [R5] (still 5A5AA5A5h)
  (arm-bus-write32 (+ usr-pa #x34) #xE5840030) ; log[12] = R0
  (arm-bus-write32 (+ usr-pa #x38) #xE59F0028) ; LDR R0, =BAD00003h
  (arm-bus-write32 (+ usr-pa #x3C) #xEF000002) ; SWI #2 (SVC write RO -> DABT #6)
  (arm-bus-write32 (+ usr-pa #x40) #xE5950000) ; LDR R0, [R5] (still 5A5AA5A5h)
  (arm-bus-write32 (+ usr-pa #x44) #xE5840034) ; log[13] = R0
  (arm-bus-write32 (+ usr-pa #x48) #xE1A06004) ; MOV R6, R4 (data-pa for Thumb)
  (arm-bus-write32 (+ usr-pa #x4C) #xE59F4018) ; LDR R4, =44445555h (R4 sentinel)
  (arm-bus-write32 (+ usr-pa #x50) #xE59F0018) ; LDR R0, =thumb-pa+1
  (arm-bus-write32 (+ usr-pa #x54) #xE12FFF10) ; BX R0 (enter Thumb USR)
  (arm-bus-write32 (+ usr-pa #x58) #x10022000) ; data-pa
  (arm-bus-write32 (+ usr-pa #x5C) #x26000000) ; AP=0 VA
  (arm-bus-write32 (+ usr-pa #x60) #xDEAD0003) ; sentinel 3
  (arm-bus-write32 (+ usr-pa #x64) #xBAD00002) ; bad write 2
  (arm-bus-write32 (+ usr-pa #x68) #xBAD00003) ; bad write 3
  (arm-bus-write32 (+ usr-pa #x6C) #x44445555) ; R4 sentinel
  (arm-bus-write32 (+ usr-pa #x70) #x10020601) ; thumb-pa + 1

  ;; thumb-pa (Thumb USR -> SWI #33h -> SWI #7Fh -> spin):
  (arm-bus-write32 (+ thumb-pa #x00) #xDF332042) ; MOV R0, #0x42 | SWI #0x33 (Thumb->SVC->LDMFD^->Thumb)
  (arm-bus-write32 (+ thumb-pa #x04) #x462163F0) ; STR R0, [R6, #0x3C] (log[15] = 0x53) | MOV R1, R4 (restored R4 sentinel)
  (arm-bus-write32 (+ thumb-pa #x08) #x466A6431) ; STR R1, [R6, #0x40] (log[16] = 44445555h) | MOV R2, SP (SP_usr)
  (arm-bus-write32 (+ thumb-pa #x0C) #x46436572) ; STR R2, [R6, #0x54] (log[21] = 10038100h) | MOV R3, R8 (shared sentinel)
  (arm-bus-write32 (+ thumb-pa #x10) #xDF7F6533) ; STR R3, [R6, #0x50] (log[20] = 88887777h) | SWI #0x7F (done syscall)
  (arm-bus-write32 (+ thumb-pa #x14) #x0000E7FE) ; B . (spin) | pad

  ;; swi-pa (ARM SVC handler, supports ARM & Thumb callers + LDMFD SP!, {R4, PC}^):
  (arm-bus-write32 (+ swi-pa #x00) #xE92D000E) ; STMDB SP!, {R1-R3}
  (arm-bus-write32 (+ swi-pa #x04) #xE59F2084) ; LDR R2, =data-pa
  (arm-bus-write32 (+ swi-pa #x08) #xE592304C) ; LDR R3, [R2, #0x4C] (swi_cnt)
  (arm-bus-write32 (+ swi-pa #x0C) #xE2833001) ; ADD R3, R3, #1
  (arm-bus-write32 (+ swi-pa #x10) #xE582304C) ; STR R3, [R2, #0x4C]
  (arm-bus-write32 (+ swi-pa #x14) #xE14F3000) ; MRS R3, SPSR
  (arm-bus-write32 (+ swi-pa #x18) #xE3130020) ; TST R3, #0x20 (Thumb?)
  (arm-bus-write32 (+ swi-pa #x1C) #x055E1004) ; LDREQB R1, [LR, #-4] (ARM SWI imm)
  (arm-bus-write32 (+ swi-pa #x20) #x155E1002) ; LDRNEB R1, [LR, #-2] (Thumb SWI imm)
  (arm-bus-write32 (+ swi-pa #x24) #xE3510001) ; CMP R1, #1
  (arm-bus-write32 (+ swi-pa #x28) #x1A000004) ; BNE chk2
  (arm-bus-write32 (+ swi-pa #x2C) #xEE113F10) ; MRC SCTLR
  (arm-bus-write32 (+ swi-pa #x30) #xE3C33C01) ; BIC R3, R3, #0x100 (S=0)
  (arm-bus-write32 (+ swi-pa #x34) #xE3833C02) ; ORR R3, R3, #0x200 (R=1)
  (arm-bus-write32 (+ swi-pa #x38) #xEE013F10) ; MCR SCTLR (flushes TLB)
  (arm-bus-write32 (+ swi-pa #x3C) #xEA000011) ; B ret
  (arm-bus-write32 (+ swi-pa #x40) #xE3510002) ; CMP R1, #2
  (arm-bus-write32 (+ swi-pa #x44) #x1A000002) ; BNE chk33
  (arm-bus-write32 (+ swi-pa #x48) #xE59F3044) ; LDR R3, =26000000h
  (arm-bus-write32 (+ swi-pa #x4C) #xE5830000) ; STR R0, [R3] (faults: DABT #6)
  (arm-bus-write32 (+ swi-pa #x50) #xEA00000C) ; B ret
  (arm-bus-write32 (+ swi-pa #x54) #xE3510033) ; CMP R1, #0x33
  (arm-bus-write32 (+ swi-pa #x58) #x1A000006) ; BNE chk7f
  (arm-bus-write32 (+ swi-pa #x5C) #xE14F3000) ; MRS R3, SPSR
  (arm-bus-write32 (+ swi-pa #x60) #xE5823038) ; log[14] = SPSR_svc (0xF0)
  (arm-bus-write32 (+ swi-pa #x64) #xE2800011) ; ADD R0, R0, #0x11 (0x42->0x53)
  (arm-bus-write32 (+ swi-pa #x68) #xE8BD000E) ; LDMIA SP!, {R1-R3}
  (arm-bus-write32 (+ swi-pa #x6C) #xE92D4010) ; STMDB SP!, {R4, LR}
  (arm-bus-write32 (+ swi-pa #x70) #xE59F4020) ; LDR R4, =99999999h (clobber test)
  (arm-bus-write32 (+ swi-pa #x74) #xE8FD8010) ; LDMFD SP!, {R4, PC}^ (exc ret to Thumb)
  (arm-bus-write32 (+ swi-pa #x78) #xE351007F) ; CMP R1, #0x7F
  (arm-bus-write32 (+ swi-pa #x7C) #x1A000001) ; BNE ret
  (arm-bus-write32 (+ swi-pa #x80) #xE28D300C) ; ADD R3, SP, #12 (orig SP_svc)
  (arm-bus-write32 (+ swi-pa #x84) #xE5823058) ; log[22] = SP_svc (10039000h)
  (arm-bus-write32 (+ swi-pa #x88) #xE8BD000E) ; LDMIA SP!, {R1-R3}
  (arm-bus-write32 (+ swi-pa #x8C) #xE1B0F00E) ; MOVS PC, LR
  (arm-bus-write32 (+ swi-pa #x90) #x10022000) ; data-pa
  (arm-bus-write32 (+ swi-pa #x94) #x26000000) ; AP=0 VA
  (arm-bus-write32 (+ swi-pa #x98) #x99999999) ; clobber R4

  ;; dabt-pa (ABT handler, saves R0-R3 on SP_abt, never clobbers shared R8..R12):
  (arm-bus-write32 (+ dabt-pa #x00) #xE92D000F) ; STMDB SP!, {R0-R3}
  (arm-bus-write32 (+ dabt-pa #x04) #xE59F2018) ; LDR R2, =data-pa
  (arm-bus-write32 (+ dabt-pa #x08) #xEE150F10) ; MRC DFSR -> R0
  (arm-bus-write32 (+ dabt-pa #x0C) #xE582005C) ; log[23] = last_dfsr
  (arm-bus-write32 (+ dabt-pa #x10) #xE5923048) ; LDR R3, [R2, #0x48] (dabt_cnt)
  (arm-bus-write32 (+ dabt-pa #x14) #xE2833001) ; ADD R3, R3, #1
  (arm-bus-write32 (+ dabt-pa #x18) #xE5823048) ; STR R3, [R2, #0x48] (dabt_cnt++)
  (arm-bus-write32 (+ dabt-pa #x1C) #xE8BD000F) ; LDMIA SP!, {R0-R3}
  (arm-bus-write32 (+ dabt-pa #x20) #xE25EF004) ; SUBS PC, LR, #4 (skip faulting insn)
  (arm-bus-write32 (+ dabt-pa #x24) #x10022000) ; data-pa

  (setf (arm-pc *starlet*) main-pa
        (arm-npc *starlet*) (+ main-pa 4))
  (starlet-step 600)

  (format t "ap0-svc: sr00 ~8,'0X sr10 ~8,'0X sr10w ~8,'0X sr11 ~8,'0X~%"
          (arm-bus-read32 (+ data-pa #x00))
          (arm-bus-read32 (+ data-pa #x04))
          (arm-bus-read32 (+ data-pa #x08))
          (arm-bus-read32 (+ data-pa #x0C)))
  (format t "ubank: svsp ~8,'0X svlr ~8,'0X sp_s ~8,'0X lr_s ~8,'0X sp_u ~8,'0X lr_u ~8,'0X~%"
          (arm-bus-read32 (+ data-pa #x10))
          (arm-bus-read32 (+ data-pa #x14))
          (arm-bus-read32 (+ data-pa #x18))
          (arm-bus-read32 (+ data-pa #x1C))
          (arm-bus-read32 (+ data-pa #x20))
          (arm-bus-read32 (+ data-pa #x24)))
  (format t "ap0-usr: sr10 ~8,'0X sr01 ~8,'0X sr01uw ~8,'0X sr01sw ~8,'0X~%"
          (arm-bus-read32 (+ data-pa #x28))
          (arm-bus-read32 (+ data-pa #x2C))
          (arm-bus-read32 (+ data-pa #x30))
          (arm-bus-read32 (+ data-pa #x34)))
  (format t "thumb-swi: spsr ~X r0 ~X r4 ~8,'0X spu ~8,'0X sps ~8,'0X r8 ~8,'0X scnt ~D dcnt ~D dfsr ~X faults ~D unmapped ~D exc ~D~%"
          (arm-bus-read32 (+ data-pa #x38))
          (arm-bus-read32 (+ data-pa #x3C))
          (arm-bus-read32 (+ data-pa #x40))
          (arm-bus-read32 (+ data-pa #x54))
          (arm-bus-read32 (+ data-pa #x58))
          (arm-bus-read32 (+ data-pa #x50))
          (arm-bus-read32 (+ data-pa #x4C))
          (arm-bus-read32 (+ data-pa #x48))
          (arm-bus-read32 (+ data-pa #x5C))
          *starlet-mmu-faults*
          *starlet-unmapped*
          (arm-exc *starlet*)))
