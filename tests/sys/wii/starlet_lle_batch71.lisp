;;;; starlet_lle_batch71.lisp - Wii LLE Batch 71: Starlet ARM926EJ-S MMU-enabled
;;;; high-vector Data Abort (SUBS PC, LR, #8) & Prefetch Abort (SUBS PC, LR, #4)
;;;; page-table repair recovery, Thumb-mode SWI #2Ah & IRQ arrival/return (T=1),
;;;; and IRQ -> FIQ exception nesting with banked register preservation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; UNVERIFIED against live Hollywood silicon timing and exception behavior.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(arm-bus-write32 #x0D000030 #xFFFFFFFF)
(arm-bus-write32 #x0D000038 #xFFFFFFFF)

(let ((l1-pa   #x10010000) ; 16 KiB L1 translation table (4096 entries)
      (l2v-pa  #x10014000) ; 1 KiB Coarse L2 for FFF00000h..FFFFFFFFh (high vectors)
      (l2d-pa  #x10015000) ; 1 KiB Coarse L2 for 20000000h..200FFFFFh (fault/repair test)
      (vec-pa  #x10020000) ; High exception vectors (mapped at FFFF0000h)
      (main-pa #x10020100) ; Main ARM test program
      (thm-pa  #x10020200) ; Thumb test stub (SWI #2Ah + Thumb IRQ)
      (svc-pa  #x10021000) ; SVC handler
      (pabt-pa #x10021100) ; Prefetch Abort handler
      (dabt-pa #x10021200) ; Data Abort handler
      (irq-pa  #x10021300) ; IRQ handler
      (fiq-pa  #x10021400) ; FIQ handler
      (data-pa #x10022000) ; Log + test data page (mapped on demand at 20000000h)
      (code-pa #x10023000)) ; Code page (mapped on demand at 20001000h)
  (declare (type u32 l1-pa l2v-pa l2d-pa vec-pa main-pa thm-pa
                     svc-pa pabt-pa dabt-pa irq-pa fiq-pa data-pa code-pa))

  ;; Explicitly zero L1, L2 tables, and log buffer (gc-reset does not clear MEM2).
  (dotimes (i 4096)
    (sys.gc::gc-write32 (+ l1-pa (ash i 2)) 0))
  (dotimes (i 256)
    (sys.gc::gc-write32 (+ l2v-pa (ash i 2)) 0)
    (sys.gc::gc-write32 (+ l2d-pa (ash i 2)) 0))
  (dotimes (i 32)
    (sys.gc::gc-write32 (+ data-pa (ash i 2)) 0))
  ;; Test word at 20000040h once mapped by Data Abort handler (LE for Starlet).
  (arm-bus-write32 (+ data-pa #x40) #xCAFEBABE)

  ;; Identity 1 MiB sections (AP=3 RW, domain 0 client, type 2; LE page tables for Starlet):
  ;;   00000000h (MEM1), 0D000000h (HW MMIO), 0D400000h (SRAM), 10000000h (MEM2).
  (arm-bus-write32 (+ l1-pa (ash #x000 2)) #x00000C12)
  (arm-bus-write32 (+ l1-pa (ash #x0D0 2)) #x0D000C12)
  (arm-bus-write32 (+ l1-pa (ash #x0D4 2)) #x0D400C12)
  (arm-bus-write32 (+ l1-pa (ash #x100 2)) #x10000C12)

  ;; Coarse L2 for 20000000h..200FFFFFh (l2d[0] and l2d[1] intentionally unmapped!).
  (arm-bus-write32 (+ l1-pa (ash #x200 2)) (logior l2d-pa #x01))

  ;; Coarse L2 for FFF00000h..FFFFFFFFh: map FFFF0000h (l2v[F0h]) -> vec-pa (4 KiB Small, AP=3).
  (arm-bus-write32 (+ l1-pa (ash #xFFF 2)) (logior l2v-pa #x01))
  (arm-bus-write32 (+ l2v-pa (ash #xF0 2)) (logior vec-pa #xFF2))

  ;; High exception vectors at FFFF0000h (PA vec-pa).
  (arm-bus-write32 (+ vec-pa #x00) #xEAFFFFFE) ; Reset
  (arm-bus-write32 (+ vec-pa #x04) #xEAFFFFFE) ; Undef
  (arm-bus-write32 (+ vec-pa #x08) #xE59FF018) ; SVC -> [vec+28h]
  (arm-bus-write32 (+ vec-pa #x0C) #xE59FF018) ; PABT -> [vec+2Ch]
  (arm-bus-write32 (+ vec-pa #x10) #xE59FF018) ; DABT -> [vec+30h]
  (arm-bus-write32 (+ vec-pa #x14) #xEAFFFFFE) ; Reserved
  (arm-bus-write32 (+ vec-pa #x18) #xE59FF018) ; IRQ -> [vec+38h]
  (arm-bus-write32 (+ vec-pa #x1C) #xE59FF018) ; FIQ -> [vec+3Ch]
  (arm-bus-write32 (+ vec-pa #x28) svc-pa)
  (arm-bus-write32 (+ vec-pa #x2C) pabt-pa)
  (arm-bus-write32 (+ vec-pa #x30) dabt-pa)
  (arm-bus-write32 (+ vec-pa #x38) irq-pa)
  (arm-bus-write32 (+ vec-pa #x3C) fiq-pa)

  ;; Demand-mapped code page at 20001000h (PA code-pa).
  (arm-bus-write32 (+ code-pa #x00) #xE3A03042) ; MOV R3, #42h
  (arm-bus-write32 (+ code-pa #x04) #xE12FFF1E) ; BX LR

  ;; Data Abort handler (preserves R0-R7): logs DFSR/FAR/cnt, maps l2d[0], TLBI MVA, SUBS PC, LR, #8.
  (arm-bus-write32 (+ dabt-pa #x00) #xEE159F10) ; MRC DFSR -> R9
  (arm-bus-write32 (+ dabt-pa #x04) #xEE16AF10) ; MRC FAR -> R10
  (arm-bus-write32 (+ dabt-pa #x08) #xE59F8024) ; LDR R8, =log
  (arm-bus-write32 (+ dabt-pa #x0C) #xE5889000) ; log[0] = DFSR
  (arm-bus-write32 (+ dabt-pa #x10) #xE588A004) ; log[1] = FAR
  (arm-bus-write32 (+ dabt-pa #x14) #xE5989008) ; R9 = dabt_cnt
  (arm-bus-write32 (+ dabt-pa #x18) #xE2899001) ; R9++
  (arm-bus-write32 (+ dabt-pa #x1C) #xE5889008) ; log[2] = dabt_cnt
  (arm-bus-write32 (+ dabt-pa #x20) #xE59F8010) ; LDR R8, =l2d[0]
  (arm-bus-write32 (+ dabt-pa #x24) #xE59F9010) ; LDR R9, =data-pa|FF2h
  (arm-bus-write32 (+ dabt-pa #x28) #xE5889000) ; l2d[0] = data-pa|FF2h
  (arm-bus-write32 (+ dabt-pa #x2C) #xEE08AF37) ; MCR c8, c7, 1 (TLBI MVA R10)
  (arm-bus-write32 (+ dabt-pa #x30) #xE25EF008) ; SUBS PC, LR, #8
  (arm-bus-write32 (+ dabt-pa #x34) data-pa)
  (arm-bus-write32 (+ dabt-pa #x38) l2d-pa)
  (arm-bus-write32 (+ dabt-pa #x3C) (logior data-pa #xFF2))

  ;; Prefetch Abort handler (preserves R0-R7): logs IFSR/FAR/cnt, maps l2d[1], TLBI MVA, SUBS PC, LR, #4.
  (arm-bus-write32 (+ pabt-pa #x00) #xEE159F30) ; MRC IFSR -> R9
  (arm-bus-write32 (+ pabt-pa #x04) #xEE16AF10) ; MRC FAR -> R10
  (arm-bus-write32 (+ pabt-pa #x08) #xE59F8024) ; LDR R8, =log
  (arm-bus-write32 (+ pabt-pa #x0C) #xE588900C) ; log[3] = IFSR
  (arm-bus-write32 (+ pabt-pa #x10) #xE588A010) ; log[4] = FAR
  (arm-bus-write32 (+ pabt-pa #x14) #xE5989014) ; R9 = pabt_cnt
  (arm-bus-write32 (+ pabt-pa #x18) #xE2899001) ; R9++
  (arm-bus-write32 (+ pabt-pa #x1C) #xE5889014) ; log[5] = pabt_cnt
  (arm-bus-write32 (+ pabt-pa #x20) #xE59F8010) ; LDR R8, =l2d[1]
  (arm-bus-write32 (+ pabt-pa #x24) #xE59F9010) ; LDR R9, =code-pa|FF2h
  (arm-bus-write32 (+ pabt-pa #x28) #xE5889000) ; l2d[1] = code-pa|FF2h
  (arm-bus-write32 (+ pabt-pa #x2C) #xEE08AF37) ; MCR c8, c7, 1 (TLBI MVA R10)
  (arm-bus-write32 (+ pabt-pa #x30) #xE25EF004) ; SUBS PC, LR, #4
  (arm-bus-write32 (+ pabt-pa #x34) data-pa)
  (arm-bus-write32 (+ pabt-pa #x38) (+ l2d-pa 4))
  (arm-bus-write32 (+ pabt-pa #x3C) (logior code-pa #xFF2))

  ;; SVC handler (preserves R0-R7): logs SPSR_svc, Thumb SWI imm [LR,-2], svc_cnt, MOVS PC, LR.
  (arm-bus-write32 (+ svc-pa #x00) #xE59F801C) ; LDR R8, =log
  (arm-bus-write32 (+ svc-pa #x04) #xE14F9000) ; MRS R9, SPSR
  (arm-bus-write32 (+ svc-pa #x08) #xE5889018) ; log[6] = SPSR_svc
  (arm-bus-write32 (+ svc-pa #x0C) #xE55EA002) ; LDRB R10, [LR, #-2]
  (arm-bus-write32 (+ svc-pa #x10) #xE588A01C) ; log[7] = swi_imm
  (arm-bus-write32 (+ svc-pa #x14) #xE5989020) ; R9 = svc_cnt
  (arm-bus-write32 (+ svc-pa #x18) #xE2899001) ; R9++
  (arm-bus-write32 (+ svc-pa #x1C) #xE5889020) ; log[8] = svc_cnt
  (arm-bus-write32 (+ svc-pa #x20) #xE1B0F00E) ; MOVS PC, LR
  (arm-bus-write32 (+ svc-pa #x24) data-pa)

  ;; IRQ handler (preserves R0-R7): 1st call logs Thumb SPSR_irq; 2nd call triggers FIQ nesting.
  (arm-bus-write32 (+ irq-pa #x00) #xE59F8044) ; LDR R8, =log
  (arm-bus-write32 (+ irq-pa #x04) #xE5989024) ; R9 = irq_cnt
  (arm-bus-write32 (+ irq-pa #x08) #xE3590000) ; CMP R9, #0
  (arm-bus-write32 (+ irq-pa #x0C) #x1A000002) ; BNE nest
  (arm-bus-write32 (+ irq-pa #x10) #xE14FA000) ; MRS R10, SPSR
  (arm-bus-write32 (+ irq-pa #x14) #xE588A028) ; log[10] = SPSR_irq
  (arm-bus-write32 (+ irq-pa #x18) #xEA000003) ; B done
  (arm-bus-write32 (+ irq-pa #x1C) #xE59FA02C) ; LDR R10, =hw_base
  (arm-bus-write32 (+ irq-pa #x20) #xE3A0B101) ; MOV R11, #40000000h (IPC)
  (arm-bus-write32 (+ irq-pa #x24) #xE58AB040) ; HW_ARMFIQMASK = IPC
  (arm-bus-write32 (+ irq-pa #x28) #xE1A00000) ; NOP (FIQ preempts here)
  (arm-bus-write32 (+ irq-pa #x2C) #xE2899001) ; irq_cnt++
  (arm-bus-write32 (+ irq-pa #x30) #xE5889024) ; log[9] = irq_cnt
  (arm-bus-write32 (+ irq-pa #x34) #xE59FA014) ; LDR R10, =hw_base
  (arm-bus-write32 (+ irq-pa #x38) #xE3A0B035) ; MOV R11, #35h (IY1|IY2|Y1|W1C X1)
  (arm-bus-write32 (+ irq-pa #x3C) #xE58AB00C) ; HW_IPC_ARMCTRL = 35h
  (arm-bus-write32 (+ irq-pa #x40) #xE3A0B101) ; MOV R11, #40000000h (IPC)
  (arm-bus-write32 (+ irq-pa #x44) #xE58AB038) ; W1C HW_ARMIRQFLAG
  (arm-bus-write32 (+ irq-pa #x48) #xE25EF004) ; SUBS PC, LR, #4
  (arm-bus-write32 (+ irq-pa #x4C) data-pa)
  (arm-bus-write32 (+ irq-pa #x50) #x0D000000)

  ;; FIQ handler (uses FIQ-banked R8-R10): logs SPSR_fiq, fiq_cnt, clears HW_ARMFIQMASK.
  (arm-bus-write32 (+ fiq-pa #x00) #xE59F8020) ; LDR R8, =log
  (arm-bus-write32 (+ fiq-pa #x04) #xE14F9000) ; MRS R9, SPSR_fiq
  (arm-bus-write32 (+ fiq-pa #x08) #xE588902C) ; log[11] = SPSR_fiq
  (arm-bus-write32 (+ fiq-pa #x0C) #xE5989030) ; R9 = fiq_cnt
  (arm-bus-write32 (+ fiq-pa #x10) #xE2899001) ; fiq_cnt++
  (arm-bus-write32 (+ fiq-pa #x14) #xE5889030) ; log[12] = fiq_cnt
  (arm-bus-write32 (+ fiq-pa #x18) #xE59F900C) ; LDR R9, =hw_base
  (arm-bus-write32 (+ fiq-pa #x1C) #xE3A0A000) ; MOV R10, #0
  (arm-bus-write32 (+ fiq-pa #x20) #xE589A040) ; HW_ARMFIQMASK = 0
  (arm-bus-write32 (+ fiq-pa #x24) #xE25EF004) ; SUBS PC, LR, #4
  (arm-bus-write32 (+ fiq-pa #x28) data-pa)
  (arm-bus-write32 (+ fiq-pa #x2C) #x0D000000)

  ;; Thumb stub at thm-pa (10020200h): SWI #2Ah, ADD R7,#7, trigger IPC IRQ, NOP, ADD R7,#9, BX R6.
  (arm-bus-write32 (+ thm-pa #x00) #x3707DF2A) ; SWI #2Ah ; ADD R7, #7
  (arm-bus-write32 (+ thm-pa #x04) #x46C06065) ; STR R5, [R4, #4] ; NOP
  (arm-bus-write32 (+ thm-pa #x08) #x47303709) ; ADD R7, #9 ; BX R6

  ;; Main ARM program at main-pa (10020100h).
  (arm-bus-write32 (+ main-pa #x00) #xE59F0078) ; LDR R0, =l1-pa
  (arm-bus-write32 (+ main-pa #x04) #xEE020F10) ; MCR TTBR0
  (arm-bus-write32 (+ main-pa #x08) #xE3A00001) ; MOV R0, #1 (dom0 client)
  (arm-bus-write32 (+ main-pa #x0C) #xEE030F10) ; MCR DACR
  (arm-bus-write32 (+ main-pa #x10) #xEE110F10) ; MRC SCTLR
  (arm-bus-write32 (+ main-pa #x14) #xE3800001) ; ORR R0, R0, #1 (M=1, keep HIVECS=1)
  (arm-bus-write32 (+ main-pa #x18) #xEE010F10) ; MCR SCTLR
  (arm-bus-write32 (+ main-pa #x1C) #xE59F0060) ; LDR R0, =20000040h
  (arm-bus-write32 (+ main-pa #x20) #xE5901000) ; LDR R1, [R0] (Data Abort -> CAFEBABEh)
  (arm-bus-write32 (+ main-pa #x24) #xE59F205C) ; LDR R2, =20001000h
  (arm-bus-write32 (+ main-pa #x28) #xE12FFF32) ; BLX R2 (Prefetch Abort -> R3=42h)
  (arm-bus-write32 (+ main-pa #x2C) #xE59F4058) ; LDR R4, =0D000000h
  (arm-bus-write32 (+ main-pa #x30) #xE3A05030) ; MOV R5, #30h (IY1|IY2)
  (arm-bus-write32 (+ main-pa #x34) #xE584500C) ; HW_IPC_ARMCTRL = 30h
  (arm-bus-write32 (+ main-pa #x38) #xE3A05101) ; MOV R5, #40000000h (IPC)
  (arm-bus-write32 (+ main-pa #x3C) #xE584503C) ; HW_ARMIRQMASK = IPC
  (arm-bus-write32 (+ main-pa #x40) #xE10F8000) ; MRS R8, CPSR
  (arm-bus-write32 (+ main-pa #x44) #xE3C880C0) ; BIC R8, R8, #C0h (unmask I and F)
  (arm-bus-write32 (+ main-pa #x48) #xE121F008) ; MSR CPSR_c, R8
  (arm-bus-write32 (+ main-pa #x4C) #xE3A05001) ; MOV R5, #1 (X1 doorbell)
  (arm-bus-write32 (+ main-pa #x50) #xE3A07000) ; MOV R7, #0
  (arm-bus-write32 (+ main-pa #x54) #xE59F6034) ; LDR R6, =main-pa+60h
  (arm-bus-write32 (+ main-pa #x58) #xE59FA034) ; LDR R10, =thm-pa+1
  (arm-bus-write32 (+ main-pa #x5C) #xE12FFF1A) ; BX R10 (enter Thumb)
  (arm-bus-write32 (+ main-pa #x60) #xE5845004) ; HW_IPC_PPCCTRL = 1 (2nd IRQ -> FIQ nest)
  (arm-bus-write32 (+ main-pa #x64) #xE1A00000) ; NOP
  (arm-bus-write32 (+ main-pa #x68) #xE1A00000) ; NOP
  (arm-bus-write32 (+ main-pa #x6C) #xE59F8024) ; LDR R8, =log
  (arm-bus-write32 (+ main-pa #x70) #xE5881034) ; log[13] = R1
  (arm-bus-write32 (+ main-pa #x74) #xE5883038) ; log[14] = R3
  (arm-bus-write32 (+ main-pa #x78) #xE588703C) ; log[15] = R7
  (arm-bus-write32 (+ main-pa #x7C) #xEAFFFFFE) ; B spin
  (arm-bus-write32 (+ main-pa #x80) l1-pa)
  (arm-bus-write32 (+ main-pa #x84) #x20000040)
  (arm-bus-write32 (+ main-pa #x88) #x20001000)
  (arm-bus-write32 (+ main-pa #x8C) #x0D000000)
  (arm-bus-write32 (+ main-pa #x90) (+ main-pa #x60))
  (arm-bus-write32 (+ main-pa #x94) (+ thm-pa 1))
  (arm-bus-write32 (+ main-pa #x98) data-pa)

  (setf (arm-pc *starlet*) main-pa
        (arm-npc *starlet*) (+ main-pa 4))
  (starlet-step 200)

  (format t "dabt-pabt: r1 ~8,'0X dfsr ~X far ~8,'0X cnt ~D r3 ~X ifsr ~X pfar ~8,'0X pcnt ~D~%"
          (arm-bus-read32 (+ data-pa 52))
          (arm-bus-read32 (+ data-pa 0))
          (arm-bus-read32 (+ data-pa 4))
          (arm-bus-read32 (+ data-pa 8))
          (arm-bus-read32 (+ data-pa 56))
          (arm-bus-read32 (+ data-pa 12))
          (arm-bus-read32 (+ data-pa 16))
          (arm-bus-read32 (+ data-pa 20)))
  (format t "thumb: r7 ~X swi ~X spsr ~X scnt ~D ispsr ~X icnt ~D~%"
          (arm-bus-read32 (+ data-pa 60))
          (arm-bus-read32 (+ data-pa 28))
          (logand (arm-bus-read32 (+ data-pa 24)) #xFF)
          (arm-bus-read32 (+ data-pa 32))
          (logand (arm-bus-read32 (+ data-pa 40)) #xFF)
          (arm-bus-read32 (+ data-pa 36)))
  (format t "nest: fspsr ~X fcnt ~D faults ~D unmapped ~D exc ~D~%"
          (logand (arm-bus-read32 (+ data-pa 44)) #xFF)
          (arm-bus-read32 (+ data-pa 48))
          *starlet-mmu-faults*
          *starlet-unmapped*
          (arm-exc *starlet*)))
