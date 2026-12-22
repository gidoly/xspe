;;;; starlet_lle_batch75.lisp - Wii LLE Batch 75: Starlet ARM926EJ-S User-Mode
;;;; (USR, 10h) + System-Mode (SYS, 1Fh) + MMU User/Privileged AP enforcement
;;;; (AP=1 priv-only faults from USR, AP=2 user-RO read succeeds & write faults
;;;; from USR, AP=3 user-RW succeeds), MSR privilege-escalation guard in USR,
;;;; SWI syscall privilege escalation & return (SPSR_svc, banked SP_svc vs
;;;; shared SP_usr/sys), SYS privileged MMU access, and R8 preservation across
;;;; USR Data Aborts and SWIs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; UNVERIFIED against live Hollywood silicon timing and exception behavior.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)

(let ((l1-pa   #x10010000) ; 16 KiB L1 translation table (4096 entries)
      (l2v-pa  #x10014000) ; 1 KiB Coarse L2 for FFF00000h..FFFFFFFFh (high vectors)
      (l2p-pa  #x10015000) ; 1 KiB Coarse L2 for 25000000h..250FFFFFh (AP=1/2/3 pages)
      (vec-pa  #x10020000) ; High exception vectors (mapped at FFFF0000h)
      (main-pa #x10020100) ; SVC setup program (MMU + HIVECS + mode stacks -> USR)
      (usr-pa  #x10020400) ; USR -> SYS test program
      (swi-pa  #x10020800) ; SWI handler (SVC mode)
      (dabt-pa #x10021000) ; Data Abort handler (ABT mode)
      (data-pa #x10022000) ; Log buffer (32 words)
      (priv-pa #x10030000) ; 4 KiB backing for AP=1 (priv RW, user none)
      (uro-pa  #x10031000) ; 4 KiB backing for AP=2 (priv RW, user RO)
      (urw-pa  #x10032000) ; 4 KiB backing for AP=3 (priv RW, user RW)
      (usr-sp  #x10038000) ; Shared USR/SYS stack top
      (svc-sp  #x10039000) ; Banked SVC stack top
      (abt-sp  #x1003A000)) ; Banked ABT stack top
  (declare (type u32 l1-pa l2v-pa l2p-pa vec-pa main-pa usr-pa swi-pa dabt-pa
                     data-pa priv-pa uro-pa urw-pa usr-sp svc-sp abt-sp))

  ;; Explicitly zero L1, L2 tables, and log buffer (gc-reset does not clear MEM2).
  (dotimes (i 4096)
    (arm-bus-write32 (+ l1-pa (ash i 2)) 0))
  (dotimes (i 256)
    (arm-bus-write32 (+ l2v-pa (ash i 2)) 0)
    (arm-bus-write32 (+ l2p-pa (ash i 2)) 0))
  (dotimes (i 32)
    (arm-bus-write32 (+ data-pa (ash i 2)) 0))

  ;; Seed test backing words (little-endian for Starlet).
  (arm-bus-write32 priv-pa #x1111AAAA)
  (arm-bus-write32 uro-pa  #x2222BBBB)
  (arm-bus-write32 urw-pa  #x3333CCCC)

  ;; Identity 1 MiB sections (AP=3 RW, domain 0 client, type 2; LE page tables for Starlet):
  (arm-bus-write32 (+ l1-pa (ash #x000 2)) #x00000C12)
  (arm-bus-write32 (+ l1-pa (ash #x0D0 2)) #x0D000C12)
  (arm-bus-write32 (+ l1-pa (ash #x0D4 2)) #x0D400C12)
  (arm-bus-write32 (+ l1-pa (ash #x100 2)) #x10000C12)

  ;; 25000000h: Coarse L2, domain 0 client, type 1.
  ;;   25000000h (l2p[0]): 4 KiB Small page, uniform AP=1 (#x552) -> priv RW, user no access
  ;;   25001000h (l2p[1]): 4 KiB Small page, uniform AP=2 (#xAA2) -> priv RW, user RO
  ;;   25002000h (l2p[2]): 4 KiB Small page, uniform AP=3 (#xFF2) -> priv RW, user RW
  (arm-bus-write32 (+ l1-pa (ash #x250 2)) (logior l2p-pa #x001))
  (arm-bus-write32 (+ l2p-pa #x00) (logior priv-pa #x552))
  (arm-bus-write32 (+ l2p-pa #x04) (logior uro-pa  #xAA2))
  (arm-bus-write32 (+ l2p-pa #x08) (logior urw-pa  #xFF2))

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

  ;; main-pa (SVC setup): TTBR0, DACR, SCTLR.V|M, SP_svc, SP_abt, R8 sentinel, enter USR -> usr-pa
  (arm-bus-write32 (+ main-pa #x00) #xE59F0034) ; LDR R0, =l1-pa
  (arm-bus-write32 (+ main-pa #x04) #xEE020F10) ; MCR c2, c0, 0 (TTBR0)
  (arm-bus-write32 (+ main-pa #x08) #xE3A00055) ; MOV R0, #0x55 (domains 0..3 client)
  (arm-bus-write32 (+ main-pa #x0C) #xEE030F10) ; MCR c3, c0, 0 (DACR)
  (arm-bus-write32 (+ main-pa #x10) #xEE110F10) ; MRC c1, c0, 0 (SCTLR)
  (arm-bus-write32 (+ main-pa #x14) #xE3800A02) ; ORR R0, R0, #0x2000 (HIVECS)
  (arm-bus-write32 (+ main-pa #x18) #xE3800001) ; ORR R0, R0, #1 (MMU enable)
  (arm-bus-write32 (+ main-pa #x1C) #xEE010F10) ; MCR c1, c0, 0 (SCTLR)
  (arm-bus-write32 (+ main-pa #x20) #xE59FD018) ; LDR SP, =svc-sp
  (arm-bus-write32 (+ main-pa #x24) #xE321F0D7) ; MSR CPSR_c, #0xD7 (ABT, I/F masked)
  (arm-bus-write32 (+ main-pa #x28) #xE59FD014) ; LDR SP, =abt-sp
  (arm-bus-write32 (+ main-pa #x2C) #xE59F8014) ; LDR R8, =0x88887777 (shared sentinel)
  (arm-bus-write32 (+ main-pa #x30) #xE321F0D0) ; MSR CPSR_c, #0xD0 (USR, I/F masked)
  (arm-bus-write32 (+ main-pa #x34) #xE59FD010) ; LDR SP, =usr-sp
  (arm-bus-write32 (+ main-pa #x38) #xE59FF010) ; LDR PC, =usr-pa
  (arm-bus-write32 (+ main-pa #x3C) l1-pa)
  (arm-bus-write32 (+ main-pa #x40) svc-sp)
  (arm-bus-write32 (+ main-pa #x44) abt-sp)
  (arm-bus-write32 (+ main-pa #x48) #x88887777)
  (arm-bus-write32 (+ main-pa #x4C) usr-sp)
  (arm-bus-write32 (+ main-pa #x50) usr-pa)

  ;; usr-pa (USR -> SYS test program):
  ;;   log[0]  (+00): USR CPSR (D0h)
  ;;   log[1]  (+04): USR CPSR after ignored MSR CPSR_c, #0xD3 (D0h)
  ;;   log[2]  (+08): AP=3 read from USR (3333CCCCh)
  ;;   log[3]  (+0C): AP=3 read back after USR write (4444DDDDh)
  ;;   log[4]  (+10): AP=2 read from USR (2222BBBBh)
  ;;   log[5]  (+14): AP=2 read back after faulted USR write (2222BBBBh)
  ;;   log[6]  (+18): SWI #1 return R0 (SVC read of AP=1 = 1111AAAAh)
  ;;   log[7]  (+1C): SWI #1 SPSR_svc (D0h)
  ;;   log[8]  (+20): USR read back of AP=2 after SWI #2 write (5555EEEEh)
  ;;   log[9]  (+24): SYS CPSR after SWI #3 transition (DFh)
  ;;   log[10] (+28): SYS SP (10038000h, shared with USR)
  ;;   log[11] (+2C): SYS write+read AP=1 (6666FFFFh)
  ;;   log[12] (+30): dabt_cnt (3)
  ;;   log[13] (+34): R8 sentinel (88887777h)
  ;;   log[14..19] (+38..+4C): DFSR/FAR pairs for DABT 0..2
  ;;   log[20] (+50): SP_svc observed in SWI #1 (10039000h)
  ;;   log[21] (+54): swi_cnt (3)
  ;;   log[22] (+58): SP_usr observed in USR (10038000h)
  ;;   log[23] (+5C): SYS write+read AP=2 (77770001h)
  (arm-bus-write32 (+ usr-pa #x00) #xE59F40AC) ; LDR R4, =data-pa
  (arm-bus-write32 (+ usr-pa #x04) #xE59F50AC) ; LDR R5, =25000000h (AP=1)
  (arm-bus-write32 (+ usr-pa #x08) #xE59F60AC) ; LDR R6, =25001000h (AP=2)
  (arm-bus-write32 (+ usr-pa #x0C) #xE59F70AC) ; LDR R7, =25002000h (AP=3)
  (arm-bus-write32 (+ usr-pa #x10) #xE10F0000) ; MRS R0, CPSR
  (arm-bus-write32 (+ usr-pa #x14) #xE5840000) ; log[0]
  (arm-bus-write32 (+ usr-pa #x18) #xE321F0D3) ; MSR CPSR_c, #0xD3 (ignored in USR)
  (arm-bus-write32 (+ usr-pa #x1C) #xE10F0000) ; MRS R0, CPSR
  (arm-bus-write32 (+ usr-pa #x20) #xE5840004) ; log[1]
  (arm-bus-write32 (+ usr-pa #x24) #xE584D058) ; log[22] = SP_usr
  (arm-bus-write32 (+ usr-pa #x28) #xE5970000) ; LDR R0, [R7] (AP=3 read)
  (arm-bus-write32 (+ usr-pa #x2C) #xE5840008) ; log[2]
  (arm-bus-write32 (+ usr-pa #x30) #xE59F008C) ; LDR R0, =4444DDDDh
  (arm-bus-write32 (+ usr-pa #x34) #xE5870000) ; STR R0, [R7] (AP=3 write)
  (arm-bus-write32 (+ usr-pa #x38) #xE5970000) ; LDR R0, [R7] (AP=3 read back)
  (arm-bus-write32 (+ usr-pa #x3C) #xE584000C) ; log[3]
  (arm-bus-write32 (+ usr-pa #x40) #xE5950000) ; LDR R0, [R5] (AP=1 read -> DABT #0)
  (arm-bus-write32 (+ usr-pa #x44) #xE59F007C) ; LDR R0, =BAD00001h
  (arm-bus-write32 (+ usr-pa #x48) #xE5850000) ; STR R0, [R5] (AP=1 write -> DABT #1)
  (arm-bus-write32 (+ usr-pa #x4C) #xE5960000) ; LDR R0, [R6] (AP=2 read OK)
  (arm-bus-write32 (+ usr-pa #x50) #xE5840010) ; log[4]
  (arm-bus-write32 (+ usr-pa #x54) #xE59F0070) ; LDR R0, =BAD00002h
  (arm-bus-write32 (+ usr-pa #x58) #xE5860000) ; STR R0, [R6] (AP=2 write -> DABT #2)
  (arm-bus-write32 (+ usr-pa #x5C) #xE5960000) ; LDR R0, [R6] (AP=2 read back)
  (arm-bus-write32 (+ usr-pa #x60) #xE5840014) ; log[5]
  (arm-bus-write32 (+ usr-pa #x64) #xEF000001) ; SWI #1 (SVC read AP=1 -> R0)
  (arm-bus-write32 (+ usr-pa #x68) #xE5840018) ; log[6]
  (arm-bus-write32 (+ usr-pa #x6C) #xE59F005C) ; LDR R0, =5555EEEEh
  (arm-bus-write32 (+ usr-pa #x70) #xEF000002) ; SWI #2 (SVC write R0 -> AP=2)
  (arm-bus-write32 (+ usr-pa #x74) #xE5960000) ; LDR R0, [R6] (USR read AP=2)
  (arm-bus-write32 (+ usr-pa #x78) #xE5840020) ; log[8]
  (arm-bus-write32 (+ usr-pa #x7C) #xEF000003) ; SWI #3 (transition caller to SYS)
  (arm-bus-write32 (+ usr-pa #x80) #xE10F0000) ; MRS R0, CPSR (in SYS)
  (arm-bus-write32 (+ usr-pa #x84) #xE5840024) ; log[9]
  (arm-bus-write32 (+ usr-pa #x88) #xE584D028) ; log[10] = SP_sys
  (arm-bus-write32 (+ usr-pa #x8C) #xE59F0040) ; LDR R0, =6666FFFFh
  (arm-bus-write32 (+ usr-pa #x90) #xE5850000) ; STR R0, [R5] (SYS write AP=1 OK)
  (arm-bus-write32 (+ usr-pa #x94) #xE5950000) ; LDR R0, [R5] (SYS read AP=1 OK)
  (arm-bus-write32 (+ usr-pa #x98) #xE584002C) ; log[11]
  (arm-bus-write32 (+ usr-pa #x9C) #xE59F0034) ; LDR R0, =77770001h
  (arm-bus-write32 (+ usr-pa #xA0) #xE5860000) ; STR R0, [R6] (SYS write AP=2 OK)
  (arm-bus-write32 (+ usr-pa #xA4) #xE5960000) ; LDR R0, [R6] (SYS read AP=2 OK)
  (arm-bus-write32 (+ usr-pa #xA8) #xE584005C) ; log[23]
  (arm-bus-write32 (+ usr-pa #xAC) #xE5848034) ; log[13] = R8 sentinel
  (arm-bus-write32 (+ usr-pa #xB0) #xEAFFFFFE) ; B spin
  (arm-bus-write32 (+ usr-pa #xB4) data-pa)
  (arm-bus-write32 (+ usr-pa #xB8) #x25000000)
  (arm-bus-write32 (+ usr-pa #xBC) #x25001000)
  (arm-bus-write32 (+ usr-pa #xC0) #x25002000)
  (arm-bus-write32 (+ usr-pa #xC4) #x4444DDDD)
  (arm-bus-write32 (+ usr-pa #xC8) #xBAD00001)
  (arm-bus-write32 (+ usr-pa #xCC) #xBAD00002)
  (arm-bus-write32 (+ usr-pa #xD0) #x5555EEEE)
  (arm-bus-write32 (+ usr-pa #xD4) #x6666FFFF)
  (arm-bus-write32 (+ usr-pa #xD8) #x77770001)

  ;; swi-pa (SVC handler): saves {R1-R3} on SP_svc, preserves shared R8..R12
  (arm-bus-write32 (+ swi-pa #x00) #xE92D000E) ; STMDB SP!, {R1-R3}
  (arm-bus-write32 (+ swi-pa #x04) #xE59F2064) ; LDR R2, =data-pa
  (arm-bus-write32 (+ swi-pa #x08) #xE5923054) ; LDR R3, [R2, #0x54] (swi_cnt)
  (arm-bus-write32 (+ swi-pa #x0C) #xE2833001) ; ADD R3, R3, #1
  (arm-bus-write32 (+ swi-pa #x10) #xE5823054) ; STR R3, [R2, #0x54]
  (arm-bus-write32 (+ swi-pa #x14) #xE51E1004) ; LDR R1, [LR, #-4] (SWI insn)
  (arm-bus-write32 (+ swi-pa #x18) #xE3C114FF) ; BIC R1, R1, #0xFF000000
  (arm-bus-write32 (+ swi-pa #x1C) #xE3510001) ; CMP R1, #1
  (arm-bus-write32 (+ swi-pa #x20) #x1A000006) ; BNE chk2 (+40h)
  (arm-bus-write32 (+ swi-pa #x24) #xE14F3000) ; MRS R3, SPSR
  (arm-bus-write32 (+ swi-pa #x28) #xE582301C) ; log[7] = SPSR_svc
  (arm-bus-write32 (+ swi-pa #x2C) #xE28D300C) ; ADD R3, SP, #12 (orig SP_svc)
  (arm-bus-write32 (+ swi-pa #x30) #xE5823050) ; log[20] = SP_svc
  (arm-bus-write32 (+ swi-pa #x34) #xE59F3038) ; LDR R3, =25000000h (AP=1)
  (arm-bus-write32 (+ swi-pa #x38) #xE5930000) ; LDR R0, [R3]
  (arm-bus-write32 (+ swi-pa #x3C) #xEA000009) ; B ret (+68h)
  (arm-bus-write32 (+ swi-pa #x40) #xE3510002) ; chk2: CMP R1, #2
  (arm-bus-write32 (+ swi-pa #x44) #x1A000002) ; BNE chk3 (+54h)
  (arm-bus-write32 (+ swi-pa #x48) #xE59F3028) ; LDR R3, =25001000h (AP=2)
  (arm-bus-write32 (+ swi-pa #x4C) #xE5830000) ; STR R0, [R3]
  (arm-bus-write32 (+ swi-pa #x50) #xEA000004) ; B ret (+68h)
  (arm-bus-write32 (+ swi-pa #x54) #xE3510003) ; chk3: CMP R1, #3
  (arm-bus-write32 (+ swi-pa #x58) #x1A000002) ; BNE ret (+68h)
  (arm-bus-write32 (+ swi-pa #x5C) #xE14F3000) ; MRS R3, SPSR
  (arm-bus-write32 (+ swi-pa #x60) #xE383301F) ; ORR R3, R3, #0x1F (USR -> SYS)
  (arm-bus-write32 (+ swi-pa #x64) #xE16FF003) ; MSR SPSR_cxsf, R3
  (arm-bus-write32 (+ swi-pa #x68) #xE8BD000E) ; ret: LDMIA SP!, {R1-R3}
  (arm-bus-write32 (+ swi-pa #x6C) #xE1B0F00E) ; MOVS PC, LR
  (arm-bus-write32 (+ swi-pa #x70) data-pa)
  (arm-bus-write32 (+ swi-pa #x74) #x25000000)
  (arm-bus-write32 (+ swi-pa #x78) #x25001000)

  ;; dabt-pa (ABT handler): saves {R0-R3} on SP_abt, never clobbers shared R8..R12
  (arm-bus-write32 (+ dabt-pa #x00) #xE92D000F) ; STMDB SP!, {R0-R3}
  (arm-bus-write32 (+ dabt-pa #x04) #xE59F202C) ; LDR R2, =data-pa
  (arm-bus-write32 (+ dabt-pa #x08) #xEE150F10) ; MRC DFSR -> R0
  (arm-bus-write32 (+ dabt-pa #x0C) #xEE161F10) ; MRC FAR -> R1
  (arm-bus-write32 (+ dabt-pa #x10) #xE5923030) ; LDR R3, [R2, #0x30] (dabt_cnt)
  (arm-bus-write32 (+ dabt-pa #x14) #xE2822038) ; ADD R2, R2, #0x38 (&log[14])
  (arm-bus-write32 (+ dabt-pa #x18) #xE7820183) ; STR R0, [R2, R3, LSL #3]
  (arm-bus-write32 (+ dabt-pa #x1C) #xE2822004) ; ADD R2, R2, #4 (&log[15])
  (arm-bus-write32 (+ dabt-pa #x20) #xE7821183) ; STR R1, [R2, R3, LSL #3]
  (arm-bus-write32 (+ dabt-pa #x24) #xE2833001) ; ADD R3, R3, #1
  (arm-bus-write32 (+ dabt-pa #x28) #xE59F2008) ; LDR R2, =data-pa
  (arm-bus-write32 (+ dabt-pa #x2C) #xE5823030) ; STR R3, [R2, #0x30] (dabt_cnt++)
  (arm-bus-write32 (+ dabt-pa #x30) #xE8BD000F) ; LDMIA SP!, {R0-R3}
  (arm-bus-write32 (+ dabt-pa #x34) #xE25EF004) ; SUBS PC, LR, #4 (skip faulting insn)
  (arm-bus-write32 (+ dabt-pa #x38) data-pa)

  (setf (arm-pc *starlet*) main-pa
        (arm-npc *starlet*) (+ main-pa 4))
  (starlet-step 400)

  (format t "usr-ap: c0 ~X c1 ~X rw0 ~8,'0X rw1 ~8,'0X ro0 ~8,'0X ro1 ~8,'0X spu ~8,'0X~%"
          (arm-bus-read32 (+ data-pa #x00))
          (arm-bus-read32 (+ data-pa #x04))
          (arm-bus-read32 (+ data-pa #x08))
          (arm-bus-read32 (+ data-pa #x0C))
          (arm-bus-read32 (+ data-pa #x10))
          (arm-bus-read32 (+ data-pa #x14))
          (arm-bus-read32 (+ data-pa #x58)))
  (format t "swi-sys: ap1 ~8,'0X spsr ~X sps ~8,'0X ap2w ~8,'0X sys ~X spf ~8,'0X s1 ~8,'0X s2 ~8,'0X scnt ~D~%"
          (arm-bus-read32 (+ data-pa #x18))
          (arm-bus-read32 (+ data-pa #x1C))
          (arm-bus-read32 (+ data-pa #x50))
          (arm-bus-read32 (+ data-pa #x20))
          (arm-bus-read32 (+ data-pa #x24))
          (arm-bus-read32 (+ data-pa #x28))
          (arm-bus-read32 (+ data-pa #x2C))
          (arm-bus-read32 (+ data-pa #x5C))
          (arm-bus-read32 (+ data-pa #x54)))
  (format t "dabt: cnt ~D d0 ~X f0 ~8,'0X d1 ~X f1 ~8,'0X d2 ~X f2 ~8,'0X r8 ~8,'0X faults ~D unmapped ~D exc ~D~%"
          (arm-bus-read32 (+ data-pa #x30))
          (arm-bus-read32 (+ data-pa #x38))
          (arm-bus-read32 (+ data-pa #x3C))
          (arm-bus-read32 (+ data-pa #x40))
          (arm-bus-read32 (+ data-pa #x44))
          (arm-bus-read32 (+ data-pa #x48))
          (arm-bus-read32 (+ data-pa #x4C))
          (arm-bus-read32 (+ data-pa #x34))
          *starlet-mmu-faults*
          *starlet-unmapped*
          (arm-exc *starlet*)))
