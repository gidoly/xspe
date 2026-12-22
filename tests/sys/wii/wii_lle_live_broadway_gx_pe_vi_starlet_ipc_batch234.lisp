;;;; wii_lle_live_broadway_gx_pe_vi_starlet_ipc_batch234.lisp - Wii LLE Batch 234:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 GX Pipeline (CP, PE, VI,
;;;; Write Gather Pipe CC008000h, Triangle Draw, EFB-to-XFB YUYV Copy into MEM1,
;;;; PE_TOKEN / PE_FINISH status & PI_INTSR bits) and Hollywood IPC Ping/ACK
;;;; Verification via starlet-step-dual.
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

(defun gx-bp-insns (reg val)
  (let ((hi (logior (ash (logand reg #xFF) 8) (logand (ash val -16) #xFF)))
        (lo (logand val #xFFFF)))
    `((li 4 #x61) (stb 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

(defun gx-xf-insns (addr val)
  (let ((hi (logand (ash val -16) #xFFFF))
        (lo (logand val #xFFFF)))
    `((li 4 #x10) (stb 4 0 18)
      (li 4 0) (sth 4 0 18)
      (li 4 ,(logand addr #xFFFF)) (sth 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

(defun gx-cp-insns (reg val)
  (let ((hi (logand (ash val -16) #xFFFF))
        (lo (logand val #xFFFF)))
    `((li 4 #x08) (stb 4 0 18)
      (li 4 ,(logand reg #xFF)) (stb 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

(defun gx-vtx-r20-insns (x y z)
  `((li 4 ,x) (sth 4 0 18)
    (li 4 ,y) (sth 4 0 18)
    (li 4 ,z) (sth 4 0 18)
    (stw 20 0 18)))

;;; Shared MEM1 IPC mailbox (PA 00004000h, Starlet 00004000h, Broadway EA 80004000h):
;;;   +00h: ack_status  (A5A50234h LE from Starlet IRQ handler)
;;;   +04h: ipc_done    (00000001h LE from Broadway IRQ handler)
;;;   +08h: status_irq  (A5A50234h LE copied from ack_status by Broadway IRQ handler)
;;;   +0Ch: verify (BE) (600D0234h if all checks pass, DEAD0234h on failure)
;;;
;;; GX / PE / VI readback buffer (PA 00005100h, Broadway EA 80005100h):
;;;   +00h: VI_TFBL readback      = 00100000h
;;;   +04h: VI_DCR readback       = 00000005h (ENB | NIN)
;;;   +08h: PE_SR (token+finish)  = 0000000Fh (bits 0..1 enabled, bits 2..3 set)
;;;   +0Ch: PE_TOKEN readback     = 00000234h (BP 48h = 48000234h)
;;;   +10h: PE_SR (after W1C)     = 00000003h (enables preserved, status cleared)
;;;   +14h: EFB pixel (5, 5)      = FF2080E0h
;;;   +18h: XFB YUYV pair @100000 = 6FB86F4Fh
;;;   +1Ch: CP_SR readback        = 0000000Ch (ReadIdle | CommandIdle)
;;;   +20h: PI_INTSR & 0600h      = 00000600h (+int-pe-token+ | +int-pe-finish+)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox, readback buffer, and MEM1 XFB target.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005100 (* i 4)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00100000 (* i 4)) 0))

;; Enable GX CP linked FIFO and PE alpha read mode 2; clear EFB [0..15]x[0..15].
(sys.gc::gc-write16 #x0C000002 #x0011)
(sys.gc::gc-write16 #x0C001008 #x0002)
(dotimes (y 16)
  (dotimes (x 16)
    (sys.gc::gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #x00000000)
    (sys.gc::gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet enables IPC.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..0B0h), main (200h..244h).
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; IRQ handler (080h): straight-line, NO BL so LR_irq is never clobbered.
(starlet-sram-write32 #x080 #xE59FA024) ; 080: LDR R10, =0D800000h (0ACh)
(starlet-sram-write32 #x084 #xE59A8000) ; 084: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50234h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50234) ; 0B0: LIT ack_status

;; Main entry (200h..244h): disable Boot0, enable IPC IRQ, release Broadway, WFI.
(starlet-sram-write32 #x200 #xE59F0038) ; 200: LDR R0, =0D800000h (240h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59FD030) ; 20C: LDR SP, =FFFF0E00h (244h)
(starlet-sram-write32 #x210 #xE3A02010) ; 210: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x214 #xE580200C) ; 214: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x218 #xE3A02101) ; 218: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x21C #xE580203C) ; 21C: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x220 #xE3E02000) ; 220: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x224 #xE5802194) ; 224: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x228 #xE321F053) ; 228: MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(starlet-sram-write32 #x22C #xE3A02000) ; 22C: MOV R2, #0
(starlet-sram-write32 #x230 #xEE072F90) ; 230: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x234 #xEAFFFFFC) ; 234: B wfi_loop (22Ch)
(starlet-sram-write32 #x240 #x0D800000) ; 240: LIT hw_base
(starlet-sram-write32 #x244 #xFFFF0E00) ; 244: LIT sp_top

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x00)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50234h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50234h
    (li 9 1)
    (li 8 #x04) (stwbrx 9 11 8)          ; ipc_done = 1
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG.IPC
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 3. Broadway main at physical 00010000h (EA 80010000h):
;;    Configures VI (TFBL=00100000h, DCR=0005h), enables PE_TOKEN/PE_FINISH in PE_SR,
;;    draws a GX triangle through WGP (CC008000h), copies EFB->XFB (MEM1 00100000h),
;;    emits BP 48h PE_TOKEN (0234h) and BP 45h PE_FINISH, verifies PE_SR/PI_INTSR/CP_SR,
;;    exchanges IPC ping/ACK with Starlet, reloads r11/r12, verifies every word, and
;;    stamps verify = 600D0234h.
(let ((prog
       (append
        '(;; Enable MSR.EE (0x8000)
          (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
          ;; r11 = readback buffer EA (80005100h)
          (lis 11 #x8000) (ori 11 11 #x5100)
          ;; --- VI configuration (CC002000h) ---
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)    ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)   ; VI_TFBL = 00100000h (POFF=0, FBB=00100000h)
          (lwz 7 #x1C 22) (stw 7 #x00 11)  ; [5100h] = VI_TFBL
          (lhz 7 #x02 22) (stw 7 #x04 11)  ; [5104h] = VI_DCR
          ;; --- Clear PI_INTSR and enable PE_TOKEN/PE_FINISH in PE_SR (CC00100Ah) ---
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)            ; clear PI_INTSR
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (li 4 #x0003) (sth 4 #x0A 22)    ; PE_SR: enable TOKEN (bit 0) & FINISH (bit 1)
          ;; --- Load vertex color RGBA8 = 2080E0FFh into r20; WGP base in r18 ---
          (lis 20 #x2080) (ori 20 20 #xE0FF)
          (lis 18 #xCC00) (ori 18 18 #x8000))
        ;; Identity position matrix 0 (XF 0..11) + pos mtx index 0
        (gx-xf-insns 0 #x3F800000)
        (gx-xf-insns 1 0) (gx-xf-insns 2 0) (gx-xf-insns 3 0)
        (gx-xf-insns 4 0) (gx-xf-insns 5 #x3F800000) (gx-xf-insns 6 0) (gx-xf-insns 7 0)
        (gx-xf-insns 8 0) (gx-xf-insns 9 0) (gx-xf-insns 10 #x3F800000) (gx-xf-insns 11 0)
        (gx-xf-insns #x1018 0)
        ;; Ortho projection
        (gx-xf-insns #x1020 #x3F800000) (gx-xf-insns #x1021 0)
        (gx-xf-insns #x1022 #x3F800000) (gx-xf-insns #x1023 0)
        (gx-xf-insns #x1024 #x3F800000) (gx-xf-insns #x1025 0)
        (gx-xf-insns #x1026 1)
        ;; Viewport
        (gx-xf-insns #x101A #x3F800000) (gx-xf-insns #x101B #x3F800000)
        (gx-xf-insns #x101C #x3F800000) (gx-xf-insns #x101D #x43AB0000)
        (gx-xf-insns #x101E #x43AB0000) (gx-xf-insns #x101F 0)
        ;; Color channel 0: unlit vertex color
        (gx-xf-insns #x1009 1) (gx-xf-insns #x100E 1) (gx-xf-insns #x1010 1)
        ;; BP scissor, genmode, PE_CONTROL, ZMODE, blend, alpha compare, TEV0
        (gx-bp-insns #x59 #x02ACAB)
        (gx-bp-insns #x20 #x156156)
        (gx-bp-insns #x21 #x165165)
        (gx-bp-insns #x00 #x000000)
        (gx-bp-insns #x43 #x000000)
        (gx-bp-insns #x40 #x000017)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xF3 #x3F0000)
        (gx-bp-insns #x28 #x000000)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        ;; CP VCD_LO/HI, VAT0 A/B/C (pos s16 XYZ, col0 RGBA8)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000000)
        (gx-cp-insns #x70 #x00014007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)
        ;; Draw 0x90 TRIANGLES count=3: (0,0)-(15,0)-(0,15) at z=100 with color r20
        '((li 4 #x90) (stb 4 0 18)
          (li 4 3) (sth 4 0 18))
        (gx-vtx-r20-insns 0 0 100)
        (gx-vtx-r20-insns 15 0 100)
        (gx-vtx-r20-insns 0 15 100)
        ;; EFB-to-XFB copy (8x8 starting at (2, 2)) into MEM1 XFB PA 00100000h (00100000h >> 5 = 008000h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x008000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN (BP 48h = 0234h) and PE_FINISH (BP 45h = 0002h)
        (gx-bp-insns #x48 #x000234)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, then W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 11)  ; [5108h] = PE_SR (expect 000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 11)  ; [510Ch] = PE_TOKEN (expect 0234h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x20 11)                  ; [5120h] = PI_INTSR & 0600h (expect 0600h)
          (li 4 #x000F) (sth 4 #x0A 22)    ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x10 11)  ; [5110h] = PE_SR after W1C (expect 0003h)
          ;; Read CP_SR (CC000000h)
          (lis 22 #xCC00)
          (lhz 7 #x00 22) (stw 7 #x1C 11)  ; [511Ch] = CP_SR (expect 000Ch)
          ;; Peek EFB color pixel (5, 5) at C8005014h
          (lis 22 #xC800)
          (lwz 21 #x5014 22) (stw 21 #x14 11) ; [5114h] = FF2080E0h
          ;; Read copied YUYV XFB pixel pair at EA 80100000h
          (lis 22 #x8010)
          (lwz 23 0 22) (stw 23 #x18 11)   ; [5118h] = 6FB86F4Fh
          ;; --- Set up PI & Hollywood IPC interrupts ---
          (li 4 -1) (stw 4 0 3)            ; clear PI_INTSR
          (li 4 #x4000) (stw 4 4 3)        ; PI_INTMR = +int-acr+
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)    ; HW_PPCIRQMASK = +hw-irq-ipc+
          (lis 5 #x8000) (ori 5 5 #x4000)  ; r5 = IPC mailbox EA (80004000h)
          ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
          (lis 6 #x0000) (ori 6 6 #x4000)
          (stw 6 0 3)                      ; HW_IPC_PPCMSG = 00004000h
          (li 6 #x11) (stw 6 4 3)          ; HW_IPC_PPCCTRL = IY1|X1
          wait_ipc
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0)
          (beq wait_ipc)
          ;; Verify IPC ACK status
          (li 8 #x08) (lwbrx 7 5 8)
          (lis 9 #xA5A5) (ori 9 9 #x0234)
          (cmpw 7 9) (bne fail)
          ;; Reload r11 (readback buffer EA) and r12 (XFB EA) after IPC IRQ clobbered r8..r12
          (lis 11 #x8000) (ori 11 11 #x5100)
          (lis 12 #x8010)
          ;; Verify VI_TFBL, VI_DCR, PE_SR, PE_TOKEN, PI_INTSR, CP_SR, EFB, XFB
          (lwz 7 #x00 11) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 11) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 11) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x0C 11) (cmpwi 7 #x0234) (bne fail)
          (lwz 7 #x10 11) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x20 11) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x1C 11) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x14 11) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x18 11) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          ;; Also verify live MEM1 XFB word directly via reloaded r12 (non-zero YUYV pixel)
          (lwz 7 0 12) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          (lis 9 #x600D) (ori 9 9 #x0234)
          (stw 9 #x0C 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0234)
          (stw 9 #x0C 5)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 4096 4)

(format t "cp: sr ~8,'0X~%"
        (sys.gc::gc-read32 #x0000511C))
(format t "vi: tfbl ~8,'0X dcr ~8,'0X xfb-addr ~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x00005104)
        (sys.gc::vi-xfb-address 0))
(format t "pe: sr-set ~8,'0X token ~8,'0X sr-clr ~8,'0X pi-pe ~8,'0X~%"
        (sys.gc::gc-read32 #x00005108)
        (sys.gc::gc-read32 #x0000510C)
        (sys.gc::gc-read32 #x00005110)
        (sys.gc::gc-read32 #x00005120))
(format t "gx-xfb: color ~8,'0X efb ~8,'0X xfb ~8,'0X~%"
        #x2080E0FF
        (sys.gc::gc-read32 #x00005114)
        (sys.gc::gc-read32 #x00005118))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
