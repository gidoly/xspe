;;;; starlet_lle_batch72.lisp - Wii LLE Batch 72: Starlet ARM926EJ-S MMU-enabled
;;;; high-vector Section & Coarse L2 Domain Fault recovery (DFSR=29h/2Bh),
;;;; Section & Coarse L2 Permission Fault recovery (DFSR=2Dh/2Fh) with TLBI MVA,
;;;; and Undefined Instruction (UND) exception recovery (MOVS PC, LR).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; UNVERIFIED against live Hollywood silicon timing and exception behavior.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)

(let ((l1-pa   #x10010000) ; 16 KiB L1 translation table (4096 entries)
      (l2v-pa  #x10014000) ; 1 KiB Coarse L2 for FFF00000h..FFFFFFFFh (high vectors)
      (l2d-pa  #x10015000) ; 1 KiB Coarse L2 for 20000000h..200FFFFFh (domain/perm test)
      (vec-pa  #x10020000) ; High exception vectors (mapped at FFFF0000h)
      (main-pa #x10020100) ; Main ARM test program
      (und-pa  #x10021000) ; UND handler
      (dabt-pa #x10021100) ; Data Abort handler
      (data-pa #x10022000) ; Log + test data page
      (sec-pa  #x10100000)) ; 1 MiB section physical base for VA 21000000h
  (declare (type u32 l1-pa l2v-pa l2d-pa vec-pa main-pa
                     und-pa dabt-pa data-pa sec-pa))

  ;; Explicitly zero L1, L2 tables, and log buffer (gc-reset does not clear MEM2).
  (dotimes (i 4096)
    (arm-bus-write32 (+ l1-pa (ash i 2)) 0))
  (dotimes (i 256)
    (arm-bus-write32 (+ l2v-pa (ash i 2)) 0)
    (arm-bus-write32 (+ l2d-pa (ash i 2)) 0))
  (dotimes (i 32)
    (arm-bus-write32 (+ data-pa (ash i 2)) 0))

  ;; Initial test words (little-endian for Starlet).
  (arm-bus-write32 (+ sec-pa #x40) #x11223344)
  (arm-bus-write32 (+ data-pa #x40) #x55667788)

  ;; Identity 1 MiB sections (AP=3 RW, domain 0 client, type 2; LE page tables for Starlet):
  ;;   00000000h (MEM1), 0D000000h (HW MMIO), 0D400000h (SRAM),
  ;;   10000000h (MEM2), 10100000h (MEM2 +1 MiB).
  (arm-bus-write32 (+ l1-pa (ash #x000 2)) #x00000C12)
  (arm-bus-write32 (+ l1-pa (ash #x0D0 2)) #x0D000C12)
  (arm-bus-write32 (+ l1-pa (ash #x0D4 2)) #x0D400C12)
  (arm-bus-write32 (+ l1-pa (ash #x100 2)) #x10000C12)
  (arm-bus-write32 (+ l1-pa (ash #x101 2)) #x10100C12)

  ;; Domain 2 fault/recovery targets:
  ;;   VA 21000000h -> 1 MiB section sec-pa, domain 2, AP=0 (S=0,R=0 -> no access)
  ;;   VA 20000000h -> Coarse L2 l2d-pa, domain 2; l2d[0] -> data-pa, AP=0 (no access)
  (arm-bus-write32 (+ l1-pa (ash #x210 2)) (logior sec-pa #x042))
  (arm-bus-write32 (+ l1-pa (ash #x200 2)) (logior l2d-pa #x041))
  (arm-bus-write32 (+ l2d-pa 0) (logior data-pa #x002))

  ;; Coarse L2 for FFF00000h..FFFFFFFFh: map FFFF0000h (l2v[F0h]) -> vec-pa (4 KiB Small, AP=3).
  (arm-bus-write32 (+ l1-pa (ash #xFFF 2)) (logior l2v-pa #x01))
  (arm-bus-write32 (+ l2v-pa (ash #xF0 2)) (logior vec-pa #xFF2))

  ;; High exception vectors at FFFF0000h (PA vec-pa).
  (arm-bus-write32 (+ vec-pa #x00) #xEAFFFFFE) ; Reset
  (arm-bus-write32 (+ vec-pa #x04) #xE59FF018) ; UND  -> [vec+24h]
  (arm-bus-write32 (+ vec-pa #x08) #xEAFFFFFE) ; SVC
  (arm-bus-write32 (+ vec-pa #x0C) #xEAFFFFFE) ; PABT
  (arm-bus-write32 (+ vec-pa #x10) #xE59FF018) ; DABT -> [vec+30h]
  (arm-bus-write32 (+ vec-pa #x14) #xEAFFFFFE) ; Reserved
  (arm-bus-write32 (+ vec-pa #x18) #xEAFFFFFE) ; IRQ
  (arm-bus-write32 (+ vec-pa #x1C) #xEAFFFFFE) ; FIQ
  (arm-bus-write32 (+ vec-pa #x24) und-pa)
  (arm-bus-write32 (+ vec-pa #x30) dabt-pa)

  ;; UND handler (preserves R0-R7 except R3=#x99): logs SPSR_und, und_cnt, MOVS PC, LR.
  (arm-bus-write32 (+ und-pa #x00) #xE59F801C) ; LDR R8, =log (lit at +24h)
  (arm-bus-write32 (+ und-pa #x04) #xE14F9000) ; MRS R9, SPSR
  (arm-bus-write32 (+ und-pa #x08) #xE5889024) ; log[9] = SPSR_und
  (arm-bus-write32 (+ und-pa #x0C) #xE5989028) ; R9 = und_cnt
  (arm-bus-write32 (+ und-pa #x10) #xE2899001) ; und_cnt++
  (arm-bus-write32 (+ und-pa #x14) #xE5889028) ; log[10] = und_cnt
  (arm-bus-write32 (+ und-pa #x18) #xE3A03099) ; MOV R3, #99h
  (arm-bus-write32 (+ und-pa #x1C) #xE1B0F00E) ; MOVS PC, LR
  (arm-bus-write32 (+ und-pa #x20) #xE1A00000) ; NOP
  (arm-bus-write32 (+ und-pa #x24) data-pa)

  ;; Data Abort handler:
  ;;   cnt=0: DFSR=29h (sec domain) -> DACR=11h (dom0/dom2 client), SUBS PC, LR, #8
  ;;   cnt=1: DFSR=2Dh (sec perm)   -> L1[210h]=sec-pa|C42h, TLBI MVA, SUBS PC, LR, #8
  ;;   cnt=2: DFSR=2Bh (L2 domain)  -> DACR=11h (dom0/dom2 client), SUBS PC, LR, #8
  ;;   cnt=3: DFSR=2Fh (L2 perm)    -> L2d[0]=data-pa|FF2h, TLBI MVA, SUBS PC, LR, #8
  (arm-bus-write32 (+ dabt-pa #x00) #xEE159F10) ; MRC DFSR -> R9
  (arm-bus-write32 (+ dabt-pa #x04) #xEE16AF10) ; MRC FAR -> R10
  (arm-bus-write32 (+ dabt-pa #x08) #xE59F8060) ; LDR R8, =log (lit at +70h)
  (arm-bus-write32 (+ dabt-pa #x0C) #xE598B020) ; R11 = dabt_cnt
  (arm-bus-write32 (+ dabt-pa #x10) #xE788918B) ; STR R9, [R8, R11, LSL #3]
  (arm-bus-write32 (+ dabt-pa #x14) #xE088C18B) ; ADD R12, R8, R11, LSL #3
  (arm-bus-write32 (+ dabt-pa #x18) #xE58CA004) ; STR R10, [R12, #4]
  (arm-bus-write32 (+ dabt-pa #x1C) #xE28BC001) ; ADD R12, R11, #1
  (arm-bus-write32 (+ dabt-pa #x20) #xE588C020) ; dabt_cnt++
  (arm-bus-write32 (+ dabt-pa #x24) #xE35B0000) ; CMP R11, #0
  (arm-bus-write32 (+ dabt-pa #x28) #x0A000002) ; BEQ fix_dacr (+38h)
  (arm-bus-write32 (+ dabt-pa #x2C) #xE35B0002) ; CMP R11, #2
  (arm-bus-write32 (+ dabt-pa #x30) #x0A000000) ; BEQ fix_dacr (+38h)
  (arm-bus-write32 (+ dabt-pa #x34) #xEA000002) ; B fix_ap (+44h)
  (arm-bus-write32 (+ dabt-pa #x38) #xE3A0B011) ; MOV R11, #11h (dom0/dom2 client)
  (arm-bus-write32 (+ dabt-pa #x3C) #xEE03BF10) ; MCR DACR (flushes TLB)
  (arm-bus-write32 (+ dabt-pa #x40) #xE25EF008) ; SUBS PC, LR, #8
  (arm-bus-write32 (+ dabt-pa #x44) #xE35B0001) ; CMP R11, #1
  (arm-bus-write32 (+ dabt-pa #x48) #x0A000002) ; BEQ fix_sec (+58h)
  (arm-bus-write32 (+ dabt-pa #x4C) #xE59F8020) ; LDR R8, =l2d-pa (lit at +74h)
  (arm-bus-write32 (+ dabt-pa #x50) #xE59FB020) ; LDR R11, =data-pa|FF2h (lit at +78h)
  (arm-bus-write32 (+ dabt-pa #x54) #xEA000001) ; B write_pte (+60h)
  (arm-bus-write32 (+ dabt-pa #x58) #xE59F801C) ; LDR R8, =l1[210h] (lit at +7Ch)
  (arm-bus-write32 (+ dabt-pa #x5C) #xE59FB01C) ; LDR R11, =sec-pa|C42h (lit at +80h)
  (arm-bus-write32 (+ dabt-pa #x60) #xE588B000) ; STR R11, [R8]
  (arm-bus-write32 (+ dabt-pa #x64) #xEE08AF37) ; MCR c8, c7, 1 (TLBI MVA R10)
  (arm-bus-write32 (+ dabt-pa #x68) #xE25EF008) ; SUBS PC, LR, #8
  (arm-bus-write32 (+ dabt-pa #x6C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ dabt-pa #x70) data-pa)
  (arm-bus-write32 (+ dabt-pa #x74) l2d-pa)
  (arm-bus-write32 (+ dabt-pa #x78) (logior data-pa #xFF2))
  (arm-bus-write32 (+ dabt-pa #x7C) (+ l1-pa (ash #x210 2)))
  (arm-bus-write32 (+ dabt-pa #x80) (logior sec-pa #xC42))

  ;; Main ARM program at main-pa (10020100h).
  (arm-bus-write32 (+ main-pa #x00) #xE59F0068) ; LDR R0, =l1-pa (lit at +70h)
  (arm-bus-write32 (+ main-pa #x04) #xEE020F10) ; MCR TTBR0
  (arm-bus-write32 (+ main-pa #x08) #xE3A00001) ; MOV R0, #1 (dom0 client, dom2 no-access)
  (arm-bus-write32 (+ main-pa #x0C) #xEE030F10) ; MCR DACR
  (arm-bus-write32 (+ main-pa #x10) #xEE110F10) ; MRC SCTLR
  (arm-bus-write32 (+ main-pa #x14) #xE3C00C03) ; BIC R0, R0, #300h (S=0, R=0)
  (arm-bus-write32 (+ main-pa #x18) #xE3800001) ; ORR R0, R0, #1 (M=1, keep HIVECS=1)
  (arm-bus-write32 (+ main-pa #x1C) #xEE010F10) ; MCR SCTLR
  (arm-bus-write32 (+ main-pa #x20) #xE59F004C) ; LDR R0, =21000040h (lit at +74h)
  (arm-bus-write32 (+ main-pa #x24) #xE5901000) ; LDR R1, [R0] (29h -> 2Dh -> 11223344h)
  (arm-bus-write32 (+ main-pa #x28) #xE3A00001) ; MOV R0, #1 (dom2 no-access again)
  (arm-bus-write32 (+ main-pa #x2C) #xEE030F10) ; MCR DACR
  (arm-bus-write32 (+ main-pa #x30) #xE59F0040) ; LDR R0, =20000040h (lit at +78h)
  (arm-bus-write32 (+ main-pa #x34) #xE5902000) ; LDR R2, [R0] (2Bh -> 2Fh -> 55667788h)
  (arm-bus-write32 (+ main-pa #x38) #xE3A03000) ; MOV R3, #0
  (arm-bus-write32 (+ main-pa #x3C) #xE7F000F0) ; Permanently undefined instruction -> UND
  (arm-bus-write32 (+ main-pa #x40) #xE2833001) ; ADD R3, R3, #1 (99h + 1 = 9Ah)
  (arm-bus-write32 (+ main-pa #x44) #xE1A00000) ; NOP
  (arm-bus-write32 (+ main-pa #x48) #xE1A00000) ; NOP
  (arm-bus-write32 (+ main-pa #x4C) #xE59F8028) ; LDR R8, =log (lit at +7Ch)
  (arm-bus-write32 (+ main-pa #x50) #xE588102C) ; log[11] = R1
  (arm-bus-write32 (+ main-pa #x54) #xE5882030) ; log[12] = R2
  (arm-bus-write32 (+ main-pa #x58) #xE5883034) ; log[13] = R3
  (arm-bus-write32 (+ main-pa #x5C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ main-pa #x60) #xEAFFFFFE) ; B spin
  (arm-bus-write32 (+ main-pa #x64) #xE1A00000) ; NOP
  (arm-bus-write32 (+ main-pa #x68) #xE1A00000) ; NOP
  (arm-bus-write32 (+ main-pa #x6C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ main-pa #x70) l1-pa)
  (arm-bus-write32 (+ main-pa #x74) #x21000040)
  (arm-bus-write32 (+ main-pa #x78) #x20000040)
  (arm-bus-write32 (+ main-pa #x7C) data-pa)

  (setf (arm-pc *starlet*) main-pa
        (arm-npc *starlet*) (+ main-pa 4))
  (starlet-step 160)

  (format t "sec-dom-perm: r1 ~8,'0X d0 ~X f0 ~8,'0X d1 ~X f1 ~8,'0X~%"
          (arm-bus-read32 (+ data-pa #x2C))
          (arm-bus-read32 (+ data-pa #x00))
          (arm-bus-read32 (+ data-pa #x04))
          (arm-bus-read32 (+ data-pa #x08))
          (arm-bus-read32 (+ data-pa #x0C)))
  (format t "pg-dom-perm: r2 ~8,'0X d2 ~X f2 ~8,'0X d3 ~X f3 ~8,'0X dcnt ~D~%"
          (arm-bus-read32 (+ data-pa #x30))
          (arm-bus-read32 (+ data-pa #x10))
          (arm-bus-read32 (+ data-pa #x14))
          (arm-bus-read32 (+ data-pa #x18))
          (arm-bus-read32 (+ data-pa #x1C))
          (arm-bus-read32 (+ data-pa #x20)))
  (format t "und: r3 ~X spsr ~X ucnt ~D faults ~D unmapped ~D exc ~D~%"
          (arm-bus-read32 (+ data-pa #x34))
          (logand (arm-bus-read32 (+ data-pa #x24)) #xFF)
          (arm-bus-read32 (+ data-pa #x28))
          *starlet-mmu-faults*
          *starlet-unmapped*
          (arm-exc *starlet*)))
