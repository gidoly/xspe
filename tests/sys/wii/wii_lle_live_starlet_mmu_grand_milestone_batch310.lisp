;;;; wii_lle_live_starlet_mmu_grand_milestone_batch310.lisp - Wii LLE Batch 310:
;;;; Grand Milestone Starlet ARM926EJ-S MMU & IOS Privilege-Separation Suite.
;;;; Unifies Batches 306-309 in a single live Starlet + Broadway dual-CPU execution:
;;;;   1. B306: L1 non-identity section alias VA 20000000h -> PA 13E00000h & live ARM exec.
;;;;   2. B307: L2 4 KiB small-page table (Dom 0), unmapped L2[1] -> DABT (DFSR=07h, FAR=20101000h).
;;;;   3. B308: Multi-domain DACR isolation (Dom 1) -> DABT (DFSR=1Bh, FAR=20200000h),
;;;;            DACR=5 + TLBIALL recovery, plus live PABT on unmapped VA 20300000h (IFSR=05h).
;;;;   4. B309: Live USR mode (CPSR=50h) + AP=2 permission fault (DFSR=0Fh, FAR=20400000h)
;;;;            + SWI #1 privileged write (C0DE0310h) + SWI #2 clean elevation back to SVC.
;;;;   5. 4-round /dev/stm/immediate IPC with Broadway PPC32 (MMU LIVE & ENABLED).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

(defun mem1-read32-le (pa)
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (+ pa 1)) 8)
          (ash (sys.gc::gc-read8 (+ pa 2)) 16)
          (ash (sys.gc::gc-read8 (+ pa 3)) 24)))

;;; Shared MEM1 / MEM2 layout (Broadway EA = PA | 80000000h for MEM1):
;;;   00004000h: IPC mailbox & verify
;;;     +00h: reply_ptr    (LE, #x60C0)
;;;     +04h: ipc_done     (LE)
;;;     +08h: round_count  (LE -> 4)
;;;     +10h: verify       (BE, 600D0310h pass / DEAD0310h fail)
;;;   00005000h..000050FFh: Starlet telemetry block (LE)
;;;     +00h: ios_boot      (B0070310h)   +4Ch: b307_dfsr     (00000007h)
;;;     +04h: rst_post      (FFFFFFFFh)   +50h: b307_far      (20101000h)
;;;     +08h: ahbprot_pre   (00000000h)   +54h: dacr_post     (00000005h)
;;;     +0Ch: ahbprot_post  (FFFFFFFFh)   +58h: b308_dfsr     (0000001Bh)
;;;     +10h: open_count    (1)           +5Ch: b308_far      (20200000h)
;;;     +14h: ioctl_count   (2)           +60h: b308_pa_rw    (10500310h)
;;;     +18h: close_count   (1)           +64h: pabt_ifsr     (00000005h)
;;;     +1Ch: fd_open       (0)           +68h: pabt_far      (20300000h)
;;;     +20h: last_cmd      (2)           +6Ch: pabt_lr       (20300004h)
;;;     +24h: b306_pa_read  (10500310h)   +70h: pabt_cnt      (00000001h)
;;;     +28h: b306_va_exec  (10510310h)   +74h: b309_usr_pre  (10500310h)
;;;     +2Ch: b307_pa_read  (10500310h)   +78h: b309_pa_pre   (10500310h)
;;;     +30h: ack_token     (5A5A0310h)   +7Ch: b309_dfsr     (0000000Fh)
;;;     +34h: sctlr_saved   (00002079h)   +80h: b309_far      (20400000h)
;;;     +38h: ttbr0_saved   (13F00000h)   +84h: b309_usr_post (C0DE0310h)
;;;     +3Ch: dacr_init     (00000001h)   +88h: swi_cnt       (00000002h)
;;;     +40h: dabt_cnt      (00000003h)   +8Ch: swi_last_imm  (00000002h)
;;;     +44h: dabt_last_dfsr(0000000Fh)   +90h: cpsr_usr      (00000050h)
;;;     +48h: dabt_last_far (20400000h)   +94h: cpsr_svc_post (00000053h)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006403h: Broadway input buffer (LE: C0DE0310h)
;;;   00006480h..0000648Bh: Starlet ACK output buffer (LE)
;;;     Round 2 out: [5A5A0310h, dabt_cnt (3), pabt_cnt (1)]
;;;     Round 3 out: [5A5A0310h, swi_cnt (2), b309_usr_post (C0DE0310h)]
;;;   MEM2 backing pages: 13E00000h (B306), 13E10000h (B307), 13E20000h (B308), 13E40000h (B309)
;;;   MEM2 page tables:   13F00000h (L1, 16 KiB), 13F10000h (L2 B307), 13F11000h (L2 B308), 13F12000h (L2 B309)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h..50FFh), IPC/IO buffers (6000h..64FFh),
;; MEM2 target pages, L1 table (13F00000h..13F03FFFh), and L2 tables (13F10000h..13F123FFh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(sys.gc::gc-write32 #x13E00000 0)
(sys.gc::gc-write32 #x13E10000 0)
(sys.gc::gc-write32 #x13E20000 0)
(sys.gc::gc-write32 #x13E40000 0)
(dotimes (i 4096)
  (sys.gc::gc-write32 (+ #x13F00000 (ash i 2)) 0))
(dotimes (i 256)
  (sys.gc::gc-write32 (+ #x13F10000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x13F11000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x13F12000 (ash i 2)) 0))

;; Place ARM subroutine at PA 13E00100h (executed by Starlet via VA 20000100h with MMU ON):
;;   ADD R0, R0, #0x00010000  (E2800801h)
;;   BX  LR                   (E12FFF1Eh)
(mem-write 32 #x13E00100 #xE2800801 :le)
(mem-write 32 #x13E00104 #xE12FFF1E :le)

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT = 0, and hold Broadway in reset.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA0000BE) ; Reset -> main (300h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEA00009C) ; SVC   -> svc  (280h)
(starlet-sram-write32 #x00C #xEA00008B) ; PABT  -> pabt (240h)
(starlet-sram-write32 #x010 #xEA00007A) ; DABT  -> dabt (200h)
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq  (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS /dev/stm/immediate IRQ handler @ SRAM 080h (80 words).
;;    Preserves R10 = 0D800000h. Serves 4 rounds (OPEN, IOCTL, IOCTL, CLOSE) with MMU ON.
(let ((irq-words
       '(#xE59FA124 #xE59F7124 #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A00000D #xE3510002 #x0A00002C #xEA000036 #xE598200C #xE59F30F8 #xE1520003 #x1A000032
         #xE3A02008 #xE5882004 #xE587201C #xE5972010 #xE2822001 #xE5872010 #xEA00002D #xE5982008
         #xE3520008 #x1A000028 #xE598200C #xE59F30C4 #xE1520003 #x1A000024 #xE5984010 #xE5985018
         #xE5946000 #xE5972014 #xE3520000 #x1A000007 #xE5979040 #xE597C070 #xE59FB09C #xE585B000
         #xE5859004 #xE585C008 #xE587B030 #xEA000005 #xE5979088 #xE597C084 #xE59FB07C #xE585B000
         #xE5859004 #xE585C008 #xE3A02000 #xE5882004 #xE5972014 #xE2822001 #xE5872014 #xEA00000C
         #xE5982008 #xE597301C #xE1520003 #x1A000006 #xE3A02000 #xE587201C #xE5882004 #xE5972018
         #xE2822001 #xE5872018 #xEA000001 #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C
         #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x53544D30 #x00006002 #x5A5A0310))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet Data Abort handler @ SRAM 200h (10 words, V=1 -> FFFF0010h).
;;    Records DFSR -> +44h, FAR -> +48h, dabt_cnt++ -> +40h; preserves R10; returns via SUBS PC, LR, #4.
(let ((dabt-words
       '(#xE59F801C #xEE159F10 #xE5889044 #xEE169F10 #xE5889048 #xE5989040 #xE2899001 #xE5889040
         #xE25EF004 #x00005000))
      (off #x200))
  (dolist (w dabt-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Install Starlet Prefetch Abort handler @ SRAM 240h (11 words, V=1 -> FFFF000Ch).
;;    Records IFSR -> +64h, FAR -> +68h, LR_abt -> +6Ch, pabt_cnt++ -> +70h; preserves R10; returns via MOVS PC, R11.
(let ((pabt-words
       '(#xE59F8020 #xEE159F30 #xE5889064 #xEE169F10 #xE5889068 #xE588E06C #xE5989070 #xE2899001
         #xE5889070 #xE1B0F00B #x00005000))
      (off #x240))
  (dolist (w pabt-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 5. Install Starlet SVC (SWI) handler @ SRAM 280h (24 words, V=1 -> FFFF0008h).
;;    Preserves R10. SWI #1 writes C0DE0310h to VA 20400000h; SWI #2 elevates back to SVC.
(let ((svc-words
       '(#xE59F804C #xE51E9004 #xE3C994FF #xE588908C #xE598C088 #xE28CC001 #xE588C088 #xE3590001
         #x0A000002 #xE3590002 #x0A000006 #xE1B0F00E #xE14FC000 #xE588C090 #xE59FC018 #xE59FB018
         #xE58CB000 #xE1B0F00E #xE3A0C0D3 #xE16FF00C #xE1B0F00E #x00005000 #x20400000 #xC0DE0310))
      (off #x280))
  (dolist (w svc-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 6. Install Starlet Grand Milestone main @ SRAM 300h (172 words).
(let ((main-words
       '(#xE59FA224 #xE59F7224 #xE59F1224 #xE5871000 #xE59F0220 #xE3A01002 #xE3811B03 #xE3A03000
         #xE7801103 #xE2811601 #xE2833001 #xE3530018 #x1AFFFFFA #xE59F2200 #xE5802340 #xE59F21FC
         #xE5802350 #xE59F21F8 #xE5802360 #xE59F11F4 #xE3A03C01 #xE7801103 #xE2811601 #xE2833001
         #xE3530D05 #x1AFFFFFA #xE59F21DC #xE5802800 #xE59F21D8 #xE5802804 #xE59F21D4 #xE5802808
         #xE59F21D0 #xE5802810 #xE59F21CC #xE59F31CC #xE7802003 #xE59F41C8 #xE59F21C8 #xE5842000
         #xE59F41C4 #xE59F21C4 #xE5842000 #xE59F41C0 #xE59F21C0 #xE5842000 #xE59F41BC #xE59F61BC
         #xE5846000 #xEE020F10 #xE5870038 #xE3A02001 #xEE032F10 #xE587203C #xE3A02000 #xEE082F17
         #xEE112F10 #xE3822001 #xEE012F10 #xEE112F10 #xE5872034 #xE59F4188 #xE59F5188 #xE59F617C
         #xE5846000 #xE5950000 #xE5870024 #xE59FC178 #xE1A0E00F #xE12FFF1C #xE5870028 #xE59F416C
         #xE59F516C #xE5846000 #xE5950000 #xE587002C #xE59F4160 #xE5846000 #xE5972044 #xE587204C
         #xE5972048 #xE5872050 #xE59F414C #xE59F514C #xE5846000 #xE5972044 #xE5872058 #xE5972048
         #xE587205C #xE3A02005 #xEE032F10 #xE5872054 #xE3A02000 #xEE082F17 #xE5846000 #xE5950000
         #xE5870060 #xE28FB004 #xE59F4114 #xE12FFF14 #xE59F4110 #xE59F50E0 #xE59F610C #xE3A02050
         #xE16FF002 #xE28FE000 #xE1B0F00E #xE5940000 #xE5870074 #xE5846000 #xE5950000 #xE5870078
         #xE5972044 #xE587207C #xE5972048 #xE5872080 #xEF000001 #xE5940000 #xE5870084 #xEF000002
         #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C #xE321F053 #xE10F2000 #xE5872094 #xE59A2194
         #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000 #xE58A2064 #xE59A3064
         #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070310 #x13F00000 #x0D000C02
         #x0D400C02 #x0D800C02 #x10000C02 #x13E00C02 #x13F10001 #x13F11021 #x13F12001 #xFFF00C02
         #x00003FFC #x13F10000 #x13E10FF2 #x13F11000 #x13E20FF2 #x13F12000 #x13E40AA2 #x13E40000
         #x10500310 #x20000000 #x13E00000 #x20000100 #x20100000 #x13E10000 #x20101000 #x20200000
         #x13E20000 #x20300000 #x20400000 #xDEAD0310))
      (off #x300))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 7. Install Broadway real-mode External IRQ (#x500) handler (MSR[DR]=0, PA 00004000h).
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG = reply struct PA
    (lis 12 #x0000) (ori 12 12 #x4000)   ; physical PA 00004000h (MSR[DR]=0)
    (li 8 #x00) (stwbrx 11 12 8)         ; mailbox.reply_ptr = reply_ptr (LE)
    (li 8 #x08) (lwbrx 9 12 8)           ; mailbox.round_count++
    (addi 9 9 1)
    (stwbrx 9 12 8)
    (li 9 1)
    (li 8 #x04) (stwbrx 9 12 8)          ; mailbox.ipc_done = 1 (LE)
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG.IPC
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 8. Broadway main at physical 00010000h (EA 80010000h).
(let ((prog
       '((mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
         (lis 15 #x8000) (ori 15 15 #x4000)     ; r15 = mailbox (80004000h)
         (lis 16 #x8000) (ori 16 16 #x6000)     ; r16 = ipc_base (80006000h)
         (lis 17 #x8000) (ori 17 17 #x6400)     ; r17 = in_buf (80006400h)
         (lis 19 #x8000) (ori 19 19 #x6480)     ; r19 = out_buf (80006480h)
         (lis 20 #x8000) (ori 20 20 #x5000)     ; r20 = starlet telem (80005000h)
         ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)
         (li 4 #x4000) (stw 4 4 3)
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)

         ;; === Round 1: IOS_OPEN "/dev/stm/immediate" (53544D30h) @ 6000h ===
         (li 6 1) (li 8 #x00) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x08) (stwbrx 6 16 8)
         (lis 6 #x5354) (ori 6 6 #x4D30) (li 8 #x0C) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (lis 6 #x0000) (ori 6 6 #x6000) (stw 6 0 3)
         (li 6 #x11) (stw 6 4 3)
         wait_r1
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r1)
         (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 8) (bne fail)

         ;; === Round 2: IOS_IOCTL (fd=8, ioctl=6002h) @ 6040h ===
         ;; Starlet returns [5A5A0310h, dabt_cnt (3), pabt_cnt (1)].
         (li 6 6) (li 8 #x40) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x44) (stwbrx 6 16 8)
         (li 6 8) (li 8 #x48) (stwbrx 6 16 8)
         (li 6 #x6002) (li 8 #x4C) (stwbrx 6 16 8)
         (lis 6 #x0000) (ori 6 6 #x6400) (li 8 #x50) (stwbrx 6 16 8)
         (li 6 4) (li 8 #x54) (stwbrx 6 16 8)
         (lis 6 #x0000) (ori 6 6 #x6480) (li 8 #x58) (stwbrx 6 16 8)
         (li 6 12) (li 8 #x5C) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (lis 6 #x0000) (ori 6 6 #x6040) (stw 6 0 3)
         (li 6 #x11) (stw 6 4 3)
         wait_r2
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r2)
         (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
         (li 8 #x44) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
         (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0310) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (li 9 3) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (li 9 1) (cmpw 7 9) (bne fail)

         ;; === Round 3: IOS_IOCTL (fd=8, ioctl=6002h) @ 6080h ===
         ;; Starlet returns [5A5A0310h, swi_cnt (2), b309_usr_post (C0DE0310h)].
         (lis 6 #xC0DE) (ori 6 6 #x0310) (li 8 #x00) (stwbrx 6 17 8)
         (li 6 6) (li 8 #x80) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x84) (stwbrx 6 16 8)
         (li 6 8) (li 8 #x88) (stwbrx 6 16 8)
         (li 6 #x6002) (li 8 #x8C) (stwbrx 6 16 8)
         (lis 6 #x0000) (ori 6 6 #x6400) (li 8 #x90) (stwbrx 6 16 8)
         (li 6 4) (li 8 #x94) (stwbrx 6 16 8)
         (lis 6 #x0000) (ori 6 6 #x6480) (li 8 #x98) (stwbrx 6 16 8)
         (li 6 12) (li 8 #x9C) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (lis 6 #x0000) (ori 6 6 #x6080) (stw 6 0 3)
         (li 6 #x11) (stw 6 4 3)
         wait_r3
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r3)
         (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
         (li 8 #x84) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
         (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0310) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (li 9 2) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (lis 9 #xC0DE) (ori 9 9 #x0310) (cmpw 7 9) (bne fail)

         ;; === Round 4: IOS_CLOSE (fd=8) @ 60C0h ===
         (li 6 2) (li 8 #xC0) (stwbrx 6 16 8)
         (li 6 0) (li 8 #xC4) (stwbrx 6 16 8)
         (li 6 8) (li 8 #xC8) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (lis 6 #x0000) (ori 6 6 #x60C0) (stw 6 0 3)
         (li 6 #x11) (stw 6 4 3)
         wait_r4
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r4)
         (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x60C0) (cmpw 7 9) (bne fail)
         (li 8 #xC4) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)

         ;; Verify full unified telemetry block (B306..B309)
         (li 8 #x24) (lwbrx 7 20 8) (lis 9 #x1050) (ori 9 9 #x0310) (cmpw 7 9) (bne fail)
         (li 8 #x28) (lwbrx 7 20 8) (lis 9 #x1051) (ori 9 9 #x0310) (cmpw 7 9) (bne fail)
         (li 8 #x2C) (lwbrx 7 20 8) (lis 9 #x1050) (ori 9 9 #x0310) (cmpw 7 9) (bne fail)
         (li 8 #x34) (lwbrx 7 20 8) (li 9 #x2079) (cmpw 7 9) (bne fail)
         (li 8 #x38) (lwbrx 7 20 8) (lis 9 #x13F0) (cmpw 7 9) (bne fail)
         (li 8 #x3C) (lwbrx 7 20 8) (li 9 #x0001) (cmpw 7 9) (bne fail)
         (li 8 #x40) (lwbrx 7 20 8) (li 9 #x0003) (cmpw 7 9) (bne fail)
         (li 8 #x4C) (lwbrx 7 20 8) (li 9 #x0007) (cmpw 7 9) (bne fail)
         (li 8 #x50) (lwbrx 7 20 8) (lis 9 #x2010) (ori 9 9 #x1000) (cmpw 7 9) (bne fail)
         (li 8 #x54) (lwbrx 7 20 8) (li 9 #x0005) (cmpw 7 9) (bne fail)
         (li 8 #x58) (lwbrx 7 20 8) (li 9 #x001B) (cmpw 7 9) (bne fail)
         (li 8 #x5C) (lwbrx 7 20 8) (lis 9 #x2020) (cmpw 7 9) (bne fail)
         (li 8 #x60) (lwbrx 7 20 8) (lis 9 #x1050) (ori 9 9 #x0310) (cmpw 7 9) (bne fail)
         (li 8 #x64) (lwbrx 7 20 8) (li 9 #x0005) (cmpw 7 9) (bne fail)
         (li 8 #x68) (lwbrx 7 20 8) (lis 9 #x2030) (cmpw 7 9) (bne fail)
         (li 8 #x6C) (lwbrx 7 20 8) (lis 9 #x2030) (ori 9 9 #x0004) (cmpw 7 9) (bne fail)
         (li 8 #x70) (lwbrx 7 20 8) (li 9 #x0001) (cmpw 7 9) (bne fail)
         (li 8 #x74) (lwbrx 7 20 8) (lis 9 #x1050) (ori 9 9 #x0310) (cmpw 7 9) (bne fail)
         (li 8 #x78) (lwbrx 7 20 8) (lis 9 #x1050) (ori 9 9 #x0310) (cmpw 7 9) (bne fail)
         (li 8 #x7C) (lwbrx 7 20 8) (li 9 #x000F) (cmpw 7 9) (bne fail)
         (li 8 #x80) (lwbrx 7 20 8) (lis 9 #x2040) (cmpw 7 9) (bne fail)
         (li 8 #x84) (lwbrx 7 20 8) (lis 9 #xC0DE) (ori 9 9 #x0310) (cmpw 7 9) (bne fail)
         (li 8 #x88) (lwbrx 7 20 8) (li 9 #x0002) (cmpw 7 9) (bne fail)
         (li 8 #x8C) (lwbrx 7 20 8) (li 9 #x0002) (cmpw 7 9) (bne fail)
         (li 8 #x90) (lwbrx 7 20 8) (li 9 #x0050) (cmpw 7 9) (bne fail)
         (li 8 #x94) (lwbrx 7 20 8) (li 9 #x0053) (cmpw 7 9) (bne fail)

         (lis 9 #x600D) (ori 9 9 #x0310)
         (stw 9 #x10 15)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0310)
         (stw 9 #x10 15)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 9. Start Broadway PC at 80010000h (held in reset until Starlet completes B306-B309 bring-up).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 4096 4)

(let ((sctlr (mem1-read32-le #x00005034)))
  (format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
          (mem1-read32-le #x00005000)
          (mem1-read32-le #x00005004)
          (mem1-read32-le #x00005008)
          (mem1-read32-le #x0000500C))
  (format t "mmu-cfg: ttbr0 ~8,'0X dacr-init ~8,'0X dacr-post ~8,'0X sctlr ~8,'0X sctlr-m ~D sctlr-v ~D mmu-faults ~D~%"
          (mem1-read32-le #x00005038)
          (mem1-read32-le #x0000503C)
          (mem1-read32-le #x00005054)
          sctlr
          (logand sctlr 1)
          (logand (ash sctlr -13) 1)
          *starlet-mmu-faults*)
  (format t "b306-va-alias: l1-200 ~8,'0X pa-read ~8,'0X va-exec ~8,'0X xor ~8,'0X~%"
          (mem1-read32-le #x13F00800)
          (mem1-read32-le #x00005024)
          (mem1-read32-le #x00005028)
          (logxor (mem1-read32-le #x00005024) (mem1-read32-le #x00005028)))
  (format t "b307-l2-dabt: l1-201 ~8,'0X l2-0 ~8,'0X l2-1 ~8,'0X pa-read ~8,'0X dfsr ~8,'0X far ~8,'0X~%"
          (mem1-read32-le #x13F00804)
          (mem1-read32-le #x13F10000)
          (mem1-read32-le #x13F10004)
          (mem1-read32-le #x0000502C)
          (mem1-read32-le #x0000504C)
          (mem1-read32-le #x00005050))
  (format t "b308-dom-pabt: l1-202 ~8,'0X l2-0 ~8,'0X dfsr ~8,'0X far ~8,'0X pa-rw ~8,'0X l1-203 ~8,'0X ifsr ~8,'0X pfar ~8,'0X lr-abt ~8,'0X~%"
          (mem1-read32-le #x13F00808)
          (mem1-read32-le #x13F11000)
          (mem1-read32-le #x00005058)
          (mem1-read32-le #x0000505C)
          (mem1-read32-le #x00005060)
          (mem1-read32-le #x13F0080C)
          (mem1-read32-le #x00005064)
          (mem1-read32-le #x00005068)
          (mem1-read32-le #x0000506C))
  (format t "b309-usr-svc: l1-204 ~8,'0X l2-0 ~8,'0X usr-pre ~8,'0X pa-pre ~8,'0X dfsr ~8,'0X far ~8,'0X cpsr-usr ~8,'0X cpsr-svc ~8,'0X usr-post ~8,'0X pa-post ~8,'0X swi-last ~D swi-cnt ~D~%"
          (mem1-read32-le #x13F00810)
          (mem1-read32-le #x13F12000)
          (mem1-read32-le #x00005074)
          (mem1-read32-le #x00005078)
          (mem1-read32-le #x0000507C)
          (mem1-read32-le #x00005080)
          (mem1-read32-le #x00005090)
          (mem1-read32-le #x00005094)
          (mem1-read32-le #x00005084)
          (mem1-read32-le #x13E40000)
          (mem1-read32-le #x0000508C)
          (mem1-read32-le #x00005088))
  (format t "counters: dabt-cnt ~D pabt-cnt ~D swi-cnt ~D~%"
          (mem1-read32-le #x00005040)
          (mem1-read32-le #x00005070)
          (mem1-read32-le #x00005088))
  (format t "ipc-summary: rounds ~D open ~D ioctl ~D close ~D last ~D reply ~8,'0X fd-open ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
          (mem1-read32-le #x00004008)
          (mem1-read32-le #x00005010)
          (mem1-read32-le #x00005014)
          (mem1-read32-le #x00005018)
          (mem1-read32-le #x00005020)
          (mem1-read32-le #x00004000)
          (mem1-read32-le #x0000501C)
          (sys.gc::gc-read32 #x00004010)
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030))
  (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
