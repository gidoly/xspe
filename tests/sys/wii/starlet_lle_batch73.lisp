;;;; starlet_lle_batch73.lisp - Wii LLE Batch 73: Starlet ARM926EJ-S MMU-enabled
;;;; 64 KiB Coarse L2 Large Page non-uniform subpage AP0..AP3 permissions &
;;;; uniform TLBI MVA invalidation from an interior 4 KiB offset, Fine L2 1 KiB
;;;; Tiny Page non-aliasing + Data Abort recovery, and CP15 c13 FCSE PID remapping.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; UNVERIFIED against live Hollywood silicon timing and exception behavior.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)

(let ((l1-pa    #x10010000) ; 16 KiB L1 translation table (4096 entries)
      (l2v-pa   #x10014000) ; 1 KiB Coarse L2 for FFF00000h..FFFFFFFFh (high vectors)
      (l2lp-pa  #x10015000) ; 1 KiB Coarse L2 for 22000000h..220FFFFFh (64 KiB non-uniform)
      (l2lpu-pa #x10015400) ; 1 KiB Coarse L2 for 23000000h..230FFFFFh (64 KiB uniform TLBI)
      (l2f-pa   #x10016000) ; 4 KiB Fine L2 for 24000000h..240FFFFFh (1 KiB tiny pages)
      (vec-pa   #x10020000) ; High exception vectors (mapped at FFFF0000h)
      (main-pa  #x10020100) ; Main ARM test program
      (dabt-pa  #x10021000) ; Data Abort handler
      (data-pa  #x10022000) ; Log buffer
      (lp-pa    #x10030000) ; 64 KiB backing for non-uniform large page
      (lpu1-pa  #x10040000) ; 64 KiB backing #1 for uniform large page
      (lpu2-pa  #x10050000) ; 64 KiB backing #2 for uniform large page remap
      (tiny0-pa #x10060000) ; 1 KiB tiny page 0 backing
      (tiny1-pa #x10061000) ; 1 KiB tiny page 1 backing
      (tiny2-pa #x10062000) ; 1 KiB tiny page 2 backing
      (fcse1-pa #x10100000) ; 1 MiB section for FCSE PID 1 (MVA 02000000h)
      (fcse2-pa #x10200000)) ; 1 MiB section for FCSE PID 2 (MVA 04000000h)
  (declare (type u32 l1-pa l2v-pa l2lp-pa l2lpu-pa l2f-pa vec-pa main-pa
                     dabt-pa data-pa lp-pa lpu1-pa lpu2-pa
                     tiny0-pa tiny1-pa tiny2-pa fcse1-pa fcse2-pa))

  ;; Explicitly zero L1, L2 tables, and log buffer (gc-reset does not clear MEM2).
  (dotimes (i 4096)
    (arm-bus-write32 (+ l1-pa (ash i 2)) 0))
  (dotimes (i 256)
    (arm-bus-write32 (+ l2v-pa (ash i 2)) 0)
    (arm-bus-write32 (+ l2lp-pa (ash i 2)) 0)
    (arm-bus-write32 (+ l2lpu-pa (ash i 2)) 0))
  (dotimes (i 1024)
    (arm-bus-write32 (+ l2f-pa (ash i 2)) 0))
  (dotimes (i 32)
    (arm-bus-write32 (+ data-pa (ash i 2)) 0))

  ;; Seed test backing words (little-endian for Starlet).
  (arm-bus-write32 (+ lp-pa #x0040) #x11223344) ; subpage 0
  (arm-bus-write32 (+ lp-pa #x4040) #x55667788) ; subpage 1
  (arm-bus-write32 (+ lp-pa #x8040) #x778899AA) ; subpage 2
  (arm-bus-write32 (+ lp-pa #xC040) #x99AABBCC) ; subpage 3
  (arm-bus-write32 (+ lpu1-pa #x0040) #x1111AAAA)
  (arm-bus-write32 (+ lpu2-pa #x0040) #x2222BBBB)
  (arm-bus-write32 (+ tiny0-pa #x0040) #xAABBCCDD)
  (arm-bus-write32 (+ tiny1-pa #x0040) #xCAFEBABE)
  (arm-bus-write32 (+ tiny2-pa #x0040) #xDDCCBBAA)
  (arm-bus-write32 (+ fcse1-pa #x0040) #xF1F10001)
  (arm-bus-write32 (+ fcse2-pa #x0040) #xF2F20002)

  ;; Identity 1 MiB sections (AP=3 RW, domain 0 client, type 2; LE page tables for Starlet):
  (arm-bus-write32 (+ l1-pa (ash #x000 2)) #x00000C12)
  (arm-bus-write32 (+ l1-pa (ash #x0D0 2)) #x0D000C12)
  (arm-bus-write32 (+ l1-pa (ash #x0D4 2)) #x0D400C12)
  (arm-bus-write32 (+ l1-pa (ash #x100 2)) #x10000C12)
  (arm-bus-write32 (+ l1-pa (ash #x101 2)) #x10100C12)
  (arm-bus-write32 (+ l1-pa (ash #x102 2)) #x10200C12)

  ;; FCSE PID 1 (MVA 02000000h) and PID 2 (MVA 04000000h) 1 MiB sections (AP=3, domain 0).
  (arm-bus-write32 (+ l1-pa (ash #x020 2)) (logior fcse1-pa #xC12))
  (arm-bus-write32 (+ l1-pa (ash #x040 2)) (logior fcse2-pa #xC12))

  ;; 22000000h: Coarse L2, domain 3 client (bits [8:5]=3 -> #x60), type 1 -> #x061.
  ;; 64 KiB non-uniform Large page: AP0=3 (RW), AP1=0 (none), AP2=1 (priv RW), AP3=0 (none).
  ;; Bits [11:4] = (0<<10)|(1<<8)|(0<<6)|(3<<4) = #x130; type 1 -> #x131 (replicated x16).
  (arm-bus-write32 (+ l1-pa (ash #x220 2)) (logior l2lp-pa #x061))
  (dotimes (i 16)
    (arm-bus-write32 (+ l2lp-pa (ash i 2)) (logior lp-pa #x131)))

  ;; 23000000h: Coarse L2, domain 0 client, type 1.
  ;; 64 KiB uniform Large page: AP0..AP3=3 -> #xFF1 (cached in TLB; replicated x16).
  (arm-bus-write32 (+ l1-pa (ash #x230 2)) (logior l2lpu-pa #x001))
  (dotimes (i 16)
    (arm-bus-write32 (+ l2lpu-pa (ash i 2)) (logior lpu1-pa #xFF1)))

  ;; 24000000h: Fine L2 (type 3), domain 0 client.
  ;; Three adjacent 1 KiB Tiny pages (type 3): tiny0 AP=3, tiny1 AP=0, tiny2 AP=3.
  (arm-bus-write32 (+ l1-pa (ash #x240 2)) (logior l2f-pa #x003))
  (arm-bus-write32 (+ l2f-pa #x00) (logior tiny0-pa #x033))
  (arm-bus-write32 (+ l2f-pa #x04) (logior tiny1-pa #x003))
  (arm-bus-write32 (+ l2f-pa #x08) (logior tiny2-pa #x033))

  ;; Coarse L2 for FFF00000h..FFFFFFFFh: map FFFF0000h (l2v[F0h]) -> vec-pa (4 KiB Small, AP=3).
  (arm-bus-write32 (+ l1-pa (ash #xFFF 2)) (logior l2v-pa #x001))
  (arm-bus-write32 (+ l2v-pa (ash #xF0 2)) (logior vec-pa #xFF2))

  ;; High exception vectors at FFFF0000h (PA vec-pa).
  (arm-bus-write32 (+ vec-pa #x00) #xEAFFFFFE) ; Reset
  (arm-bus-write32 (+ vec-pa #x04) #xEAFFFFFE) ; UND
  (arm-bus-write32 (+ vec-pa #x08) #xEAFFFFFE) ; SVC
  (arm-bus-write32 (+ vec-pa #x0C) #xEAFFFFFE) ; PABT
  (arm-bus-write32 (+ vec-pa #x10) #xE59FF018) ; DABT -> [vec+30h]
  (arm-bus-write32 (+ vec-pa #x14) #xEAFFFFFE) ; Reserved
  (arm-bus-write32 (+ vec-pa #x18) #xEAFFFFFE) ; IRQ
  (arm-bus-write32 (+ vec-pa #x1C) #xEAFFFFFE) ; FIQ
  (arm-bus-write32 (+ vec-pa #x30) dabt-pa)

  ;; Data Abort handler:
  ;;   cnt=0: DFSR=3Fh (subpage 1, dom 3) -> update l2lp[0..15] to lp-pa|1F1h (AP1=3)
  ;;   cnt=1: DFSR=3Fh (subpage 3, dom 3) -> update l2lp[0..15] to lp-pa|DF1h (AP3=3)
  ;;   cnt=2: DFSR=0Fh (tiny1, dom 0)     -> update l2f[1] to tiny1-pa|033h (AP=3)
  (arm-bus-write32 (+ dabt-pa #x00) #xEE159F10) ; MRC DFSR -> R9
  (arm-bus-write32 (+ dabt-pa #x04) #xEE16AF10) ; MRC FAR -> R10
  (arm-bus-write32 (+ dabt-pa #x08) #xE59F8058) ; LDR R8, =data-pa (lit +68h)
  (arm-bus-write32 (+ dabt-pa #x0C) #xE598B020) ; R11 = dabt_cnt
  (arm-bus-write32 (+ dabt-pa #x10) #xE788918B) ; log[cnt*2] = DFSR
  (arm-bus-write32 (+ dabt-pa #x14) #xE088C18B) ; R12 = &log[cnt*2]
  (arm-bus-write32 (+ dabt-pa #x18) #xE58CA004) ; log[cnt*2+1] = FAR
  (arm-bus-write32 (+ dabt-pa #x1C) #xE28BC001) ; R12 = cnt + 1
  (arm-bus-write32 (+ dabt-pa #x20) #xE588C020) ; dabt_cnt++
  (arm-bus-write32 (+ dabt-pa #x24) #xE35B0002) ; CMP R11, #2
  (arm-bus-write32 (+ dabt-pa #x28) #x0A000009) ; BEQ fix_tiny1 (+54h)
  (arm-bus-write32 (+ dabt-pa #x2C) #xE59F9038) ; LDR R9, =l2lp-pa (lit +6Ch)
  (arm-bus-write32 (+ dabt-pa #x30) #xE35B0000) ; CMP R11, #0
  (arm-bus-write32 (+ dabt-pa #x34) #xE59FB034) ; LDR R11, =lp-pa|1F1h (lit +70h)
  (arm-bus-write32 (+ dabt-pa #x38) #x0A000000) ; BEQ lp_loop_init (+40h)
  (arm-bus-write32 (+ dabt-pa #x3C) #xE59FB030) ; LDR R11, =lp-pa|DF1h (lit +74h)
  (arm-bus-write32 (+ dabt-pa #x40) #xE3A0C010) ; lp_loop_init: MOV R12, #16
  (arm-bus-write32 (+ dabt-pa #x44) #xE489B004) ; lp_loop: STR R11, [R9], #4
  (arm-bus-write32 (+ dabt-pa #x48) #xE25CC001) ; SUBS R12, R12, #1
  (arm-bus-write32 (+ dabt-pa #x4C) #x1AFFFFFC) ; BNE lp_loop (+44h)
  (arm-bus-write32 (+ dabt-pa #x50) #xE25EF008) ; SUBS PC, LR, #8
  (arm-bus-write32 (+ dabt-pa #x54) #xE59F901C) ; fix_tiny1: LDR R9, =l2f[1] (lit +78h)
  (arm-bus-write32 (+ dabt-pa #x58) #xE59FB01C) ; LDR R11, =tiny1-pa|033h (lit +7Ch)
  (arm-bus-write32 (+ dabt-pa #x5C) #xE589B000) ; STR R11, [R9]
  (arm-bus-write32 (+ dabt-pa #x60) #xE25EF008) ; SUBS PC, LR, #8
  (arm-bus-write32 (+ dabt-pa #x64) #xE1A00000) ; NOP
  (arm-bus-write32 (+ dabt-pa #x68) data-pa)
  (arm-bus-write32 (+ dabt-pa #x6C) l2lp-pa)
  (arm-bus-write32 (+ dabt-pa #x70) (logior lp-pa #x1F1))
  (arm-bus-write32 (+ dabt-pa #x74) (logior lp-pa #xDF1))
  (arm-bus-write32 (+ dabt-pa #x78) (+ l2f-pa #x04))
  (arm-bus-write32 (+ dabt-pa #x7C) (logior tiny1-pa #x033))

  ;; Main ARM program at main-pa (10020100h).
  (arm-bus-write32 (+ main-pa #x00) #xE59F00E0) ; LDR R0, =l1-pa (lit +E8h)
  (arm-bus-write32 (+ main-pa #x04) #xEE020F10) ; MCR TTBR0
  (arm-bus-write32 (+ main-pa #x08) #xE3A00041) ; MOV R0, #41h (dom0/dom3 client)
  (arm-bus-write32 (+ main-pa #x0C) #xEE030F10) ; MCR DACR
  (arm-bus-write32 (+ main-pa #x10) #xEE110F10) ; MRC SCTLR
  (arm-bus-write32 (+ main-pa #x14) #xE3C00C03) ; BIC R0, R0, #300h (S=0, R=0)
  (arm-bus-write32 (+ main-pa #x18) #xE3800001) ; ORR R0, R0, #1 (M=1, HIVECS=1)
  (arm-bus-write32 (+ main-pa #x1C) #xEE010F10) ; MCR SCTLR
  (arm-bus-write32 (+ main-pa #x20) #xE59F80C4) ; LDR R8, =data-pa (lit +ECh)
  ;; 1. 64 KiB non-uniform Large page subpage AP0..AP3 tests
  (arm-bus-write32 (+ main-pa #x24) #xE59F00C4) ; LDR R0, =22000040h (lit +F0h)
  (arm-bus-write32 (+ main-pa #x28) #xE5901000) ; sub0 -> R1 (AP0=3 ok)
  (arm-bus-write32 (+ main-pa #x2C) #xE5881024) ; log r_sub0
  (arm-bus-write32 (+ main-pa #x30) #xE2800901) ; ADD R0, R0, #4000h (sub1)
  (arm-bus-write32 (+ main-pa #x34) #xE5901000) ; sub1 -> R1 (DABT 0 -> AP1=3)
  (arm-bus-write32 (+ main-pa #x38) #xE5881028) ; log r_sub1
  (arm-bus-write32 (+ main-pa #x3C) #xE2800901) ; ADD R0, R0, #4000h (sub2)
  (arm-bus-write32 (+ main-pa #x40) #xE5901000) ; sub2 -> R1 (AP2=1 priv ok)
  (arm-bus-write32 (+ main-pa #x44) #xE588102C) ; log r_sub2
  (arm-bus-write32 (+ main-pa #x48) #xE2800901) ; ADD R0, R0, #4000h (sub3)
  (arm-bus-write32 (+ main-pa #x4C) #xE5901000) ; sub3 -> R1 (DABT 1 -> AP3=3)
  (arm-bus-write32 (+ main-pa #x50) #xE5881030) ; log r_sub3
  ;; 2. 64 KiB uniform Large page + TLBI MVA from offset +F000h
  (arm-bus-write32 (+ main-pa #x54) #xE59F0098) ; LDR R0, =23000040h (lit +F4h)
  (arm-bus-write32 (+ main-pa #x58) #xE5901000) ; lpu1 -> R1 (populates TLB)
  (arm-bus-write32 (+ main-pa #x5C) #xE5881034) ; log r_lpu1
  (arm-bus-write32 (+ main-pa #x60) #xE59F2090) ; LDR R2, =l2lpu-pa (lit +F8h)
  (arm-bus-write32 (+ main-pa #x64) #xE59F3090) ; LDR R3, =lpu2-pa|FF1h (lit +FCh)
  (arm-bus-write32 (+ main-pa #x68) #xE3A04010) ; MOV R4, #16
  (arm-bus-write32 (+ main-pa #x6C) #xE4823004) ; remap_lp: STR R3, [R2], #4
  (arm-bus-write32 (+ main-pa #x70) #xE2544001) ; SUBS R4, R4, #1
  (arm-bus-write32 (+ main-pa #x74) #x1AFFFFFC) ; BNE remap_lp (+6Ch)
  (arm-bus-write32 (+ main-pa #x78) #xE59F2080) ; LDR R2, =2300F000h (lit +100h)
  (arm-bus-write32 (+ main-pa #x7C) #xEE082F37) ; MCR c8, c7, 1 (TLBI MVA R2)
  (arm-bus-write32 (+ main-pa #x80) #xE5901000) ; lpu2 -> R1 (re-walked after TLBI)
  (arm-bus-write32 (+ main-pa #x84) #xE5881038) ; log r_lpu2
  ;; 3. Fine L2 1 KiB Tiny Pages (no 4 KiB TLB aliasing + DABT 2 recovery)
  (arm-bus-write32 (+ main-pa #x88) #xE59F0074) ; LDR R0, =24000040h (lit +104h)
  (arm-bus-write32 (+ main-pa #x8C) #xE5901000) ; tiny0 -> R1
  (arm-bus-write32 (+ main-pa #x90) #xE588103C) ; log r_tiny0
  (arm-bus-write32 (+ main-pa #x94) #xE5901800) ; tiny2 (24000840h) -> R1
  (arm-bus-write32 (+ main-pa #x98) #xE5881044) ; log r_tiny2
  (arm-bus-write32 (+ main-pa #x9C) #xE5901400) ; tiny1 (24000440h) -> R1 (DABT 2 -> AP=3)
  (arm-bus-write32 (+ main-pa #xA0) #xE5881040) ; log r_tiny1
  ;; 4. FCSE PID (CP15 c13, c0, 0) live remapping without TLB flush
  (arm-bus-write32 (+ main-pa #xA4) #xE3A02402) ; MOV R2, #02000000h (PID 1)
  (arm-bus-write32 (+ main-pa #xA8) #xEE0D2F10) ; MCR c13, c0, 0 (FCSE PID 1)
  (arm-bus-write32 (+ main-pa #xAC) #xE3A00040) ; MOV R0, #40h (VA < 32 MiB)
  (arm-bus-write32 (+ main-pa #xB0) #xE5901000) ; fcse1 -> R1
  (arm-bus-write32 (+ main-pa #xB4) #xE5881048) ; log r_fcse1
  (arm-bus-write32 (+ main-pa #xB8) #xE59F3044) ; LDR R3, =24000040h (>= 32 MiB bypass)
  (arm-bus-write32 (+ main-pa #xBC) #xE5931000) ; tiny0 -> R1 (FCSE bypassed)
  (arm-bus-write32 (+ main-pa #xC0) #xE5881050) ; log r_fcse_hi
  (arm-bus-write32 (+ main-pa #xC4) #xE3A02404) ; MOV R2, #04000000h (PID 2)
  (arm-bus-write32 (+ main-pa #xC8) #xEE0D2F10) ; MCR c13, c0, 0 (FCSE PID 2, no flush)
  (arm-bus-write32 (+ main-pa #xCC) #xE5901000) ; fcse2 -> R1
  (arm-bus-write32 (+ main-pa #xD0) #xE588104C) ; log r_fcse2
  (arm-bus-write32 (+ main-pa #xD4) #xE3A02000) ; MOV R2, #0 (PID 0)
  (arm-bus-write32 (+ main-pa #xD8) #xEE0D2F10) ; MCR c13, c0, 0 (reset PID 0)
  (arm-bus-write32 (+ main-pa #xDC) #xEE1D1F10) ; MRC c13, c0, 0 -> R1
  (arm-bus-write32 (+ main-pa #xE0) #xE5881054) ; log r_pid
  (arm-bus-write32 (+ main-pa #xE4) #xEAFFFFFE) ; B spin
  (arm-bus-write32 (+ main-pa #xE8) l1-pa)
  (arm-bus-write32 (+ main-pa #xEC) data-pa)
  (arm-bus-write32 (+ main-pa #xF0) #x22000040)
  (arm-bus-write32 (+ main-pa #xF4) #x23000040)
  (arm-bus-write32 (+ main-pa #xF8) l2lpu-pa)
  (arm-bus-write32 (+ main-pa #xFC) (logior lpu2-pa #xFF1))
  (arm-bus-write32 (+ main-pa #x100) #x2300F000)
  (arm-bus-write32 (+ main-pa #x104) #x24000040)

  (setf (arm-pc *starlet*) main-pa
        (arm-npc *starlet*) (+ main-pa 4))
  (starlet-step 400)

  (format t "lp-sub: s0 ~8,'0X s1 ~8,'0X s2 ~8,'0X s3 ~8,'0X d0 ~X f0 ~8,'0X d1 ~X f1 ~8,'0X~%"
          (arm-bus-read32 (+ data-pa #x24))
          (arm-bus-read32 (+ data-pa #x28))
          (arm-bus-read32 (+ data-pa #x2C))
          (arm-bus-read32 (+ data-pa #x30))
          (arm-bus-read32 (+ data-pa #x00))
          (arm-bus-read32 (+ data-pa #x04))
          (arm-bus-read32 (+ data-pa #x08))
          (arm-bus-read32 (+ data-pa #x0C)))
  (format t "lp-tlbi: u1 ~8,'0X u2 ~8,'0X tiny: t0 ~8,'0X t1 ~8,'0X t2 ~8,'0X d2 ~X f2 ~8,'0X~%"
          (arm-bus-read32 (+ data-pa #x34))
          (arm-bus-read32 (+ data-pa #x38))
          (arm-bus-read32 (+ data-pa #x3C))
          (arm-bus-read32 (+ data-pa #x40))
          (arm-bus-read32 (+ data-pa #x44))
          (arm-bus-read32 (+ data-pa #x10))
          (arm-bus-read32 (+ data-pa #x14)))
  (format t "fcse: p1 ~8,'0X p2 ~8,'0X hi ~8,'0X pid ~8,'0X dcnt ~D faults ~D unmapped ~D exc ~D~%"
          (arm-bus-read32 (+ data-pa #x48))
          (arm-bus-read32 (+ data-pa #x4C))
          (arm-bus-read32 (+ data-pa #x50))
          (arm-bus-read32 (+ data-pa #x54))
          (arm-bus-read32 (+ data-pa #x20))
          *starlet-mmu-faults*
          *starlet-unmapped*
          (arm-exc *starlet*)))
