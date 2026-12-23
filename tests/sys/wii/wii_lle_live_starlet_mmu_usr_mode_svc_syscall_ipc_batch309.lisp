;;;; wii_lle_live_starlet_mmu_usr_mode_svc_syscall_ipc_batch309.lisp - Wii LLE Batch 309:
;;;; Live Starlet ARM926EJ-S IOS USR <-> SVC privilege separation + MMU AP=2 (USR-RO, SVC-RW)
;;;; 4 KiB Small-Page Permission Fault Data Abort (#xFFFF0010, DFSR=0000000Fh, FAR=20400000h)
;;;; + Live SWI Syscall Gate (#xFFFF0008, V=1) with SVC write & clean USR <-> SVC return
;;;; + 4-Round /dev/stm/immediate IPC with Broadway PPC32 (MMU LIVE & ENABLED).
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
;;;     +10h: verify       (BE, 600D0309h pass / DEAD0309h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot      (B0070309h)   +30h: ack_token     (5A5A0309h)
;;;     +04h: rst_post      (FFFFFFFFh)   +34h: sctlr_saved   (00002079h)
;;;     +08h: ahbprot_pre   (00000000h)   +38h: ttbr0_saved   (13F00000h)
;;;     +0Ch: ahbprot_post  (FFFFFFFFh)   +3Ch: dacr_saved    (00000001h)
;;;     +10h: open_count    (1)           +40h: dabt_cnt      (00000001h)
;;;     +14h: ioctl_count   (2)           +44h: usr_read_post (C0DE0309h)
;;;     +18h: close_count   (1)           +48h: swi_cnt       (00000002h)
;;;     +1Ch: fd_open       (0)           +4Ch: swi_last_imm  (00000002h)
;;;     +20h: last_cmd      (2)           +50h: cpsr_usr      (00000050h)
;;;     +24h: usr_read_pre  (10500309h)   +54h: cpsr_svc_post (00000053h)
;;;     +28h: dabt_dfsr     (0000000Fh)   +58h: usr_pa_pre    (10500309h)
;;;     +2Ch: dabt_far      (20400000h)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006403h: Broadway input buffer (LE: C0DE0309h)
;;;   00006480h..0000648Bh: Starlet ACK output buffer (LE)
;;;     Round 2 out: [5A5A0309h, C0DE0309h (usr_read_after_swi), 0000000Fh (dabt_dfsr)]
;;;     Round 3 out: [5A5A0309h, 00000002h (swi_cnt), 00000001h (dabt_cnt)]
;;;   13E40000h: Physical backing of AP=2 L2 4 KiB small page VA 20400000h (10500309h -> C0DE0309h)
;;;   13F00000h..13F03FFFh: Starlet L1 page table (16 KiB aligned, L1[204h] = 13F10001h)
;;;   13F10000h..13F103FFh: Starlet L2 coarse page table (1 KiB, L2[0] = 13E40AA2h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h..507Fh), IPC/IO buffers (6000h..64FFh),
;; MEM2 AP=2 target page (13E40000h), L1 table (13F00000h..13F03FFFh), and L2 table (13F10000h..13F103FFh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(sys.gc::gc-write32 #x13E40000 0)
(dotimes (i 4096)
  (sys.gc::gc-write32 (+ #x13F00000 (ash i 2)) 0))
(dotimes (i 256)
  (sys.gc::gc-write32 (+ #x13F10000 (ash i 2)) 0))

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT = 0, and hold Broadway in reset.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA0000BE) ; Reset -> main (300h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEA00008C) ; SVC   -> svc (240h)
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEA00007A) ; DABT  -> dabt (200h)
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS /dev/stm/immediate IRQ handler @ SRAM 080h..1C7h (82 words).
;;    Serves 4 rounds (OPEN, IOCTL, IOCTL, CLOSE) while CP15 MMU remains LIVE & ENABLED:
;;      - Round 1 (OPEN, tag=53544D30h): assigns fd=8.
;;      - Round 2 (IOCTL, 6002h): reads AP=2 VA 20400000h (C0DE0309h),
;;                writes [5A5A0309h, C0DE0309h, dabt_dfsr] to out_ptr.
;;      - Round 3 (IOCTL, 6002h): reads recorded swi_cnt & dabt_cnt,
;;                writes [5A5A0309h, swi_cnt, dabt_cnt] to out_ptr.
;;      - Round 4 (CLOSE, fd=8): closes fd=8, clears fd_open=0.
(let ((irq-words
       '(#xE59FA128 #xE59F7128 #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A00000D #xE3510002 #x0A00002D #xEA000037 #xE598200C #xE59F30FC #xE1520003 #x1A000033
         #xE3A02008 #xE5882004 #xE587201C #xE5972010 #xE2822001 #xE5872010 #xEA00002E #xE5982008
         #xE3520008 #x1A000029 #xE598200C #xE59F30C8 #xE1520003 #x1A000025 #xE5984010 #xE5985018
         #xE5946000 #xE5972014 #xE3520000 #x1A000008 #xE59F90A8 #xE5999000 #xE59FB0A4 #xE585B000
         #xE5859004 #xE5979028 #xE5859008 #xE587B030 #xEA000005 #xE5979048 #xE597C040 #xE59FB080
         #xE585B000 #xE5859004 #xE585C008 #xE3A02000 #xE5882004 #xE5972014 #xE2822001 #xE5872014
         #xEA00000C #xE5982008 #xE597301C #xE1520003 #x1A000006 #xE3A02000 #xE587201C #xE5882004
         #xE5972018 #xE2822001 #xE5872018 #xEA000001 #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015
         #xE58A400C #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x53544D30 #x00006002
         #x20400000 #x5A5A0309))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet Data Abort handler @ SRAM 200h..227h (10 words, reached via FFFF0010h, V=1):
;;    Records DFSR (c5,c0,0) -> +28h, FAR (c6,c0,0) -> +2Ch, dabt_cnt++ -> +40h,
;;    returns cleanly to USR mode via SUBS PC, LR, #4.
(let ((dabt-words
       '(#xE59F801C #xEE159F10 #xE5889028 #xEE169F10 #xE588902C #xE5989040 #xE2899001 #xE5889040
         #xE25EF004 #x00005000))
      (off #x200))
  (dolist (w dabt-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Install Starlet SVC (SWI) handler @ SRAM 240h..29Fh (24 words, reached via FFFF0008h, V=1):
;;    Extracts 24-bit SWI immediate from [LR_svc, #-4], records swi_last_imm -> +4Ch, swi_cnt++ -> +48h.
;;      - SWI #1: records SPSR_svc (USR CPSR=00000050h) -> +50h, writes C0DE0309h to VA 20400000h
;;                (succeeds in SVC under AP=2!), returns to USR via MOVS PC, LR.
;;      - SWI #2: sets SPSR_svc = 000000D3h (SVC, I=1, F=1) and executes MOVS PC, LR
;;                to elevate cleanly back into SVC mode.
(let ((svc-words
       '(#xE59F804C #xE51E9004 #xE3C994FF #xE588904C #xE598C048 #xE28CC001 #xE588C048 #xE3590001
         #x0A000002 #xE3590002 #x0A000006 #xE1B0F00E #xE14FC000 #xE588C050 #xE59FC018 #xE59FB018
         #xE58CB000 #xE1B0F00E #xE3A0C0D3 #xE16FF00C #xE1B0F00E #x00005000 #x20400000 #xC0DE0309))
      (off #x240))
  (dolist (w svc-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 5. Install Starlet main @ SRAM 300h..49Bh (103 words):
;;    - Records ios_boot = B0070309h.
;;    - Builds ARMv5TE L1 page table @ PA 13F00000h:
;;        MEM1 identity  00000000h..01700000h (24 sections, Domain 0, AP=3, type=2)
;;        MMIO identity  0D000000h, 0D400000h, 0D800000h (Domain 0, AP=3, type=2)
;;        MEM2 identity  10000000h..13F00000h (64 sections, Domain 0, AP=3, type=2)
;;        L1[204h]       Coarse L2 table @ PA 13F10000h (Domain 0, type=1 -> 13F10001h)
;;        SRAM high vec  FFF00000h identity (Domain 0, AP=3, type=2)
;;    - Builds L2 coarse table @ PA 13F10000h:
;;        L2[0] = 13E40AA2h (4 KiB small page VA 20400000h -> PA 13E40000h, all 4 subpages AP=2, type=2)
;;    - Pre-seeds PA 13E40000h from SVC with 10500309h.
;;    - Programs CP15: TTBR0=13F00000h, DACR=00000001h (Dom0=Client), TLBIALL, SCTLR.M=1.
;;    - Drops Starlet from SVC -> USR (CPSR = 00000050h: USR, F=1, I=0) via SPSR_svc + MOVS PC, LR.
;;    - Live USR mode:
;;        1) LDR VA 20400000h -> observes 10500309h (+24h).
;;        2) STR DEAD0309h to VA 20400000h -> traps with L2 Page Permission Fault
;;           (DFSR=0000000Fh, FAR=20400000h, dabt_cnt=1), recovers cleanly back to USR.
;;        3) LDR PA 13E40000h -> confirms PA untouched at 10500309h (+58h).
;;        4) SWI #1 -> SVC writes C0DE0309h to VA 20400000h, returns to USR via MOVS PC, LR.
;;        5) LDR VA 20400000h -> observes C0DE0309h (+44h).
;;        6) SWI #2 -> elevates cleanly back into SVC mode.
;;    - Back in SVC mode: enables IPC IRQ, unmasks CPSR_c = #x53 (+54h), releases Broadway via
;;      HW_RESETS BEFORE unlocking HW_AHBPROT, then enters WFI loop.
(let ((main-words
       '(#xE59FA14C #xE59F714C #xE59F114C #xE5871000 #xE59F0148 #xE3A01002 #xE3811C0C #xE3A03000
         #xE7801103 #xE2811601 #xE2833001 #xE3530018 #x1AFFFFFA #xE59F2128 #xE5802340 #xE59F2124
         #xE5802350 #xE59F2120 #xE5802360 #xE59F111C #xE3A03E10 #xE7801103 #xE2811601 #xE2833001
         #xE3530E14 #x1AFFFFFA #xE59F2104 #xE59F3104 #xE7802003 #xE59F2100 #xE59F3100 #xE7802003
         #xE59F40FC #xE59F20FC #xE5842000 #xE59F50F8 #xE59F60F8 #xE5856000 #xEE020F10 #xE5870038
         #xE3A02001 #xEE032F10 #xE587203C #xE3A02000 #xEE082F17 #xEE112F10 #xE3822001 #xEE012F10
         #xEE112F10 #xE5872034 #xE59F40C4 #xE59F50B8 #xE59F60C0 #xE3A02050 #xE16FF002 #xE28FE000
         #xE1B0F00E #xE5940000 #xE5870024 #xE5846000 #xE5950000 #xE5870058 #xEF000001 #xE5940000
         #xE5870044 #xEF000002 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C #xE321F053 #xE10F2000
         #xE5872054 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070309
         #x13F00000 #x0D000C02 #x0D400C02 #x0D800C02 #x10000C02 #x13F10001 #x00000810 #xFFF00C02
         #x00003FFC #x13F10000 #x13E40AA2 #x13E40000 #x10500309 #x20400000 #xDEAD0309))
      (off #x300))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 6. Install Broadway real-mode External IRQ (#x500) handler (MSR[DR]=0, PA 00004000h).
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

;; 7. Broadway main at physical 00010000h (EA 80010000h).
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
         ;; Starlet reads AP=2 VA 20400000h (C0DE0309h) & returns [ACK, usr_read_after_swi, dabt_dfsr].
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
         ;; Verify Round 2 outputs: ACK=5A5A0309h, usr_read_after_swi=C0DE0309h, dabt_dfsr=0000000Fh
         (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0309) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (lis 9 #xC0DE) (ori 9 9 #x0309) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (li 9 #x000F) (cmpw 7 9) (bne fail)

         ;; === Round 3: IOS_IOCTL (fd=8, ioctl=6002h) @ 6080h ===
         ;; Starlet returns [ACK, swi_cnt, dabt_cnt].
         (lis 6 #xC0DE) (ori 6 6 #x0309) (li 8 #x00) (stwbrx 6 17 8)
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
         ;; Verify Round 3 outputs: ACK=5A5A0309h, swi_cnt=2, dabt_cnt=1
         (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0309) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (li 9 #x0002) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (li 9 #x0001) (cmpw 7 9) (bne fail)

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

         ;; Verify Starlet telemetry block (USR/SVC transition, AP=2 DABT, SWI gate, MMU)
         (li 8 #x24) (lwbrx 7 20 8) (lis 9 #x1050) (ori 9 9 #x0309) (cmpw 7 9) (bne fail)
         (li 8 #x28) (lwbrx 7 20 8) (li 9 #x000F) (cmpw 7 9) (bne fail)
         (li 8 #x2C) (lwbrx 7 20 8) (lis 9 #x2040) (cmpw 7 9) (bne fail)
         (li 8 #x30) (lwbrx 7 20 8) (lis 9 #x5A5A) (ori 9 9 #x0309) (cmpw 7 9) (bne fail)
         (li 8 #x34) (lwbrx 7 20 8) (li 9 #x2079) (cmpw 7 9) (bne fail)
         (li 8 #x38) (lwbrx 7 20 8) (lis 9 #x13F0) (cmpw 7 9) (bne fail)
         (li 8 #x3C) (lwbrx 7 20 8) (li 9 #x0001) (cmpw 7 9) (bne fail)
         (li 8 #x40) (lwbrx 7 20 8) (li 9 #x0001) (cmpw 7 9) (bne fail)
         (li 8 #x44) (lwbrx 7 20 8) (lis 9 #xC0DE) (ori 9 9 #x0309) (cmpw 7 9) (bne fail)
         (li 8 #x48) (lwbrx 7 20 8) (li 9 #x0002) (cmpw 7 9) (bne fail)
         (li 8 #x4C) (lwbrx 7 20 8) (li 9 #x0002) (cmpw 7 9) (bne fail)
         (li 8 #x50) (lwbrx 7 20 8) (li 9 #x0050) (cmpw 7 9) (bne fail)
         (li 8 #x54) (lwbrx 7 20 8) (li 9 #x0053) (cmpw 7 9) (bne fail)
         (li 8 #x58) (lwbrx 7 20 8) (lis 9 #x1050) (ori 9 9 #x0309) (cmpw 7 9) (bne fail)

         (lis 9 #x600D) (ori 9 9 #x0309)
         (stw 9 #x10 15)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0309)
         (stw 9 #x10 15)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 8. Start Broadway PC at 80010000h (held in reset until Starlet finishes USR/SVC + AP=2 DABT + SWI bring-up).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 4096 4)

(let ((sctlr (mem1-read32-le #x00005034)))
  (format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
          (mem1-read32-le #x00005000)
          (mem1-read32-le #x00005004)
          (mem1-read32-le #x00005008)
          (mem1-read32-le #x0000500C))
  (format t "mmu-cfg: ttbr0 ~8,'0X dacr ~8,'0X sctlr ~8,'0X sctlr-m ~D sctlr-v ~D mmu-faults ~D~%"
          (mem1-read32-le #x00005038)
          (mem1-read32-le #x0000503C)
          sctlr
          (logand sctlr 1)
          (logand (ash sctlr -13) 1)
          *starlet-mmu-faults*)
  (format t "ap2-dabt: l1-204 ~8,'0X l2-0 ~8,'0X usr-pre ~8,'0X pa-pre ~8,'0X dfsr ~8,'0X far ~8,'0X cnt ~D~%"
          (mem1-read32-le #x13F00810)
          (mem1-read32-le #x13F10000)
          (mem1-read32-le #x00005024)
          (mem1-read32-le #x00005058)
          (mem1-read32-le #x00005028)
          (mem1-read32-le #x0000502C)
          (mem1-read32-le #x00005040))
  (format t "usr-svc: cpsr-usr ~8,'0X cpsr-svc ~8,'0X usr-post ~8,'0X pa-post ~8,'0X swi-last ~D swi-cnt ~D~%"
          (mem1-read32-le #x00005050)
          (mem1-read32-le #x00005054)
          (mem1-read32-le #x00005044)
          (mem1-read32-le #x13E40000)
          (mem1-read32-le #x0000504C)
          (mem1-read32-le #x00005048))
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
