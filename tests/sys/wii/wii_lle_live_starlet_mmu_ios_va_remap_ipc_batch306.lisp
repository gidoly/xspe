;;;; wii_lle_live_starlet_mmu_ios_va_remap_ipc_batch306.lisp - Wii LLE Batch 306:
;;;; Live Starlet ARM926EJ-S CP15 MMU Virtual Memory Translation (TTBR0/DACR/TLBIALL/SCTLR.M=1)
;;;; + Non-Identity IOS Module VA Alias (VA 20000000h -> PA 13E00000h in MEM2)
;;;; + Executing Code via Remapped VA (20000100h -> PA 13E00100h)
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
;;;     +00h: reply_ptr    (LE, #x500)
;;;     +04h: ipc_done     (LE, #x500)
;;;     +08h: round_count  (LE, #x500 -> 4)
;;;     +10h: verify       (BE, 600D0306h pass / DEAD0306h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070306h)   +20h: last_cmd     (2)
;;;     +04h: rst_post     (FFFFFFFFh)   +24h: va_readback  (10500306h)
;;;     +08h: ahbprot_pre  (00000000h)   +28h: va_exec_res  (10510306h)
;;;     +0Ch: ahbprot_post (FFFFFFFFh)   +2Ch: combined_xor (00010000h)
;;;     +10h: open_count   (1)           +30h: ack_token    (5A5A0306h)
;;;     +14h: ioctl_count  (2)           +34h: sctlr_saved  (00002079h)
;;;     +18h: close_count  (1)           +38h: ttbr0_saved  (13F00000h)
;;;     +1Ch: fd_open      (0)           +3Ch: dacr_saved   (55555555h)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006403h: Broadway input buffer (LE: 10500306h)
;;;   00006480h..0000648Bh: Starlet ACK output buffer (LE)
;;;     Round 2 out: [5A5A0306h, 10500306h (from VA 20000000h), 10510306h (from VA 20000100h exec)]
;;;     Round 3 out: [5A5A0306h, 00010000h (in_val ^ va_exec_res), 00002079h (live SCTLR)]
;;;   13E00000h: Physical target of non-identity IOS virtual alias VA 20000000h
;;;     +000h: data word written via VA 20000000h (10500306h)
;;;     +100h: ARM subroutine executed via VA 20000100h (ADD R0, R0, #0x10000; BX LR)
;;;   13F00000h..13F03FFFh: Starlet L1 1 MiB Section page table (16 KiB aligned, built by Starlet)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), IPC/IO buffers (6000h..64FFh),
;; and MEM2 target page (13E00000h) + L1 table region (13F00000h..13F03FFFh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(sys.gc::gc-write32 #x13E00000 0)
(dotimes (i 4096)
  (sys.gc::gc-write32 (+ #x13F00000 (ash i 2)) 0))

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
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS /dev/stm/immediate IRQ handler @ SRAM 080h..1CFh (84 words).
;;    Serves 4 rounds (OPEN, IOCTL, IOCTL, CLOSE) while CP15 MMU remains LIVE & ENABLED:
;;      - Round 1 (OPEN, tag=53544D30h): assigns fd=8.
;;      - Round 2 (IOCTL, 6002h): reads MMU-translated word via VA 20000000h (10500306h),
;;                writes [5A5A0306h, 10500306h, va_exec_res] to out_ptr.
;;      - Round 3 (IOCTL, 6002h): computes in_val ^ va_exec_res (00010000h), reads live SCTLR,
;;                writes [5A5A0306h, combined_xor, live_sctlr] to out_ptr.
;;      - Round 4 (CLOSE, fd=8): closes fd=8, clears fd_open=0.
(let ((irq-words
       '(#xE59FA130 #xE59F7130 #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A00000D #xE3510002 #x0A00002F #xEA000039 #xE598200C #xE59F3104 #xE1520003 #x1A000035
         #xE3A02008 #xE5882004 #xE587201C #xE5972010 #xE2822001 #xE5872010 #xEA000030 #xE5982008
         #xE3520008 #x1A00002B #xE598200C #xE59F30D0 #xE1520003 #x1A000027 #xE5984010 #xE5985018
         #xE5946000 #xE5972014 #xE3520000 #x1A000008 #xE59F90B4 #xE5999000 #xE59FB0A8 #xE585B000
         #xE5859004 #xE5979028 #xE5859008 #xE587B030 #xEA000007 #xE5979028 #xE0299006 #xE587902C
         #xE59FB080 #xE585B000 #xE5859004 #xEE11CF10 #xE585C008 #xE3A02000 #xE5882004 #xE5972014
         #xE2822001 #xE5872014 #xEA00000C #xE5982008 #xE597301C #xE1520003 #x1A000006 #xE3A02000
         #xE587201C #xE5882004 #xE5972018 #xE2822001 #xE5872018 #xEA000001 #xE3E02000 #xE5882004
         #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000
         #x53544D30 #x00006002 #x5A5A0306 #x20000000))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 300h..457h (86 words):
;;    - Records ios_boot = B0070306h.
;;    - Builds ARMv5TE L1 1 MiB Section page table in MEM2 @ PA 13F00000h:
;;        MEM1 identity  00000000h..01700000h (24 sections, AP=3, type=2)
;;        MMIO identity  0D000000h, 0D400000h, 0D800000h (AP=3, type=2)
;;        MEM2 identity  10000000h..13F00000h (64 sections, AP=3, type=2)
;;        IOS VA alias   20000000h -> PA 13E00000h (AP=3, type=2)
;;        SRAM high vec  FFF00000h identity (AP=3, type=2)
;;    - Programs CP15:
;;        TTBR0   = 13F00000h (MCR p15, 0, R0, c2, c0, 0)
;;        DACR    = 55555555h (MCR p15, 0, R2, c3, c0, 0; all domains Client)
;;        TLBIALL             (MCR p15, 0, R2, c8, c7, 0)
;;        SCTLR.M = 1         (MCR p15, 0, R2, c1, c0, 0 -> 00002079h)
;;    - Writes 10500306h via VA 20000000h, reads back via identity PA 13E00000h.
;;    - Calls ARM subroutine at VA 20000100h -> returns 10510306h.
;;    - Enables IPC IRQ, unmasks CPSR (0x53), releases Broadway via HW_RESETS
;;      BEFORE unlocking HW_AHBPROT, then enters WFI loop.
(let ((main-words
       '(#xE59FA110 #xE59F7110 #xE59F1110 #xE5871000 #xE59F010C #xE3A01002 #xE3811C0C #xE3A03000
         #xE7801103 #xE2811601 #xE2833001 #xE3530018 #x1AFFFFFA #xE59F20EC #xE5802340 #xE59F20E8
         #xE5802350 #xE59F20E4 #xE5802360 #xE59F10E0 #xE3A03E10 #xE7801103 #xE2811601 #xE2833001
         #xE3530E14 #x1AFFFFFA #xE59F20C8 #xE5802800 #xE59F20C4 #xE59F30D8 #xE7802003 #xEE020F10
         #xE5870038 #xE59F20B4 #xEE032F10 #xE587203C #xE3A02000 #xEE082F17 #xEE112F10 #xE3822001
         #xEE012F10 #xEE112F10 #xE5872034 #xE59F4090 #xE59F5090 #xE59F6094 #xE5846000 #xE5950000
         #xE5870024 #xE59FC080 #xE1A0E00F #xE12FFF1C #xE5870028 #xE3A02010 #xE58A200C #xE3A02101
         #xE58A203C #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008
         #xE3E02000 #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000
         #xB0070306 #x13F00000 #x0D000C02 #x0D400C02 #x0D800C02 #x10000C02 #x13E00C02 #xFFF00C02
         #x55555555 #x20000000 #x13E00000 #x20000100 #x10500306 #x00003FFC))
      (off #x300))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Install Broadway real-mode External IRQ (#x500) handler (MSR[DR]=0, PA 00004000h).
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

;; 5. Broadway main at physical 00010000h (EA 80010000h).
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
         ;; Starlet reads VA 20000000h (10500306h) & returns [ACK, va_val, va_exec_res].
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
         ;; Verify Round 2 outputs from Starlet MMU-mapped VA
         (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0306) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (lis 9 #x1050) (ori 9 9 #x0306) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (lis 9 #x1051) (ori 9 9 #x0306) (cmpw 7 9) (bne fail)

         ;; === Round 3: IOS_IOCTL (fd=8, ioctl=6002h) @ 6080h ===
         ;; Broadway sends translated value (10500306h); Starlet returns XOR & live SCTLR.
         (lis 6 #x1050) (ori 6 6 #x0306) (li 8 #x00) (stwbrx 6 17 8)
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
         ;; Verify Round 3 outputs: ACK=5A5A0306h, XOR=00010000h, live SCTLR=00002079h
         (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0306) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (lis 9 #x0001) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (li 9 #x2079) (cmpw 7 9) (bne fail)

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

         ;; Verify Starlet telemetry block (va_readback, va_exec_res, sctlr, ttbr0, dacr, ack)
         (li 8 #x24) (lwbrx 7 20 8) (lis 9 #x1050) (ori 9 9 #x0306) (cmpw 7 9) (bne fail)
         (li 8 #x28) (lwbrx 7 20 8) (lis 9 #x1051) (ori 9 9 #x0306) (cmpw 7 9) (bne fail)
         (li 8 #x2C) (lwbrx 7 20 8) (lis 9 #x0001) (cmpw 7 9) (bne fail)
         (li 8 #x30) (lwbrx 7 20 8) (lis 9 #x5A5A) (ori 9 9 #x0306) (cmpw 7 9) (bne fail)
         (li 8 #x34) (lwbrx 7 20 8) (li 9 #x2079) (cmpw 7 9) (bne fail)
         (li 8 #x38) (lwbrx 7 20 8) (lis 9 #x13F0) (cmpw 7 9) (bne fail)
         (li 8 #x3C) (lwbrx 7 20 8) (lis 9 #x5555) (ori 9 9 #x5555) (cmpw 7 9) (bne fail)

         (lis 9 #x600D) (ori 9 9 #x0306)
         (stw 9 #x10 15)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0306)
         (stw 9 #x10 15)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Start Broadway PC at 80010000h (held in reset until Starlet finishes MMU bring-up).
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
  (format t "va-remap: pa-read ~8,'0X va-exec ~8,'0X xor ~8,'0X ack ~8,'0X l1-200 ~8,'0X~%"
          (mem1-read32-le #x00005024)
          (mem1-read32-le #x00005028)
          (mem1-read32-le #x0000502C)
          (mem1-read32-le #x00005030)
          (mem1-read32-le #x13F00800))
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
