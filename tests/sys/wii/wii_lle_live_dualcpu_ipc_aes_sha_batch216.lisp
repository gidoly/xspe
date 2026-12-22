;;;; wii_lle_live_dualcpu_ipc_aes_sha_batch216.lisp - Wii LLE Batch 216:
;;;; Live dual-CPU Broadway PPC32 + Starlet ARM926EJ-S Hollywood IPC round-trip
;;;; driving chained Hollywood AES-128-CBC DMA (#x0D020000) and SHA-1 DMA (#x0D030000).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

;;; ==== Live Dual-CPU Broadway <-> Starlet IPC + AES-128-CBC + SHA-1 Round-Trip ====
;;; Memory map (MEM2 shared between Broadway EA D0004000h / PA 10004000h and Starlet PA 10004000h):
;;;   10004000h: cmd          (Broadway -> Starlet: 00000001h)
;;;   10004004h: status       (Starlet  -> Broadway: A5A50001h)
;;;   10004008h: aes-irq-seen (Starlet captures HW_ARMIRQFLAG after AES EXEC: 40000004h)
;;;   1000400Ch: sha-irq-seen (Starlet captures HW_ARMIRQFLAG after SHA EXEC: 40000008h)
;;;   10004010h: status-irq   (Broadway IRQ handler saves status)
;;;   10004014h: done         (Broadway IRQ handler sets 1)
;;;   10004018h: sha-h0-irq   (Broadway IRQ handler saves SHA H0)
;;;   1000401Ch: verify-ok    (Broadway main writes 600D0216h on pass, DEAD0216h on mismatch)
;;;   10004020h..10004030h:   SHA-1 digest H0..H4 written by Starlet
;;;   10004100h..1000413Fh:   64B plaintext written by Broadway (57494900h + i)
;;;   10004200h..1000423Fh:   64B AES-128-CBC ciphertext written by Starlet DMA

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
;; Disable boot0 ROM so Starlet executes internal SRAM at FFFF0000h.
(sys.gc::hw-write32 #x18C #x1000)
;; Enable Starlet big-endian mode (CP15 SCTLR.B = 1) to match Broadway MEM2 word order.
(setf (aref (arm-cp15 *starlet*) +cp15-control+)
      (logior (aref (arm-cp15 *starlet*) +cp15-control+) #x80))

;; Starlet vector table at FFFF0000h (SRAM offset 0):
(starlet-sram-write32 #x00 #xEA00000E)  ; Reset -> FFFF0040h
(starlet-sram-write32 #x04 #xEAFFFFFE)  ; UND   -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE)  ; SVC   -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE)  ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE)  ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)  ; rsvd  -> B .
(starlet-sram-write32 #x18 #xEA000018)  ; IRQ   -> FFFF0080h
(starlet-sram-write32 #x1C #xEAFFFFFE)  ; FIQ   -> B .

;; Starlet reset handler at FFFF0040h:
;;   enable HW_IPC_ARMCTRL.IY1 (#x10), HW_ARMIRQMASK = +hw-irq-ipc+, clear CPSR.I, enter WFI loop
(starlet-sram-write32 #x40 #xE59F0020)  ; LDR R0, [PC, #0x20]   ; -> 0D800000h
(starlet-sram-write32 #x44 #xE3A01010)  ; MOV R1, #0x10         ; IY1
(starlet-sram-write32 #x48 #xE580100C)  ; STR R1, [R0, #0x0C]   ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x4C #xE3A01101)  ; MOV R1, #0x40000000   ; +hw-irq-ipc+
(starlet-sram-write32 #x50 #xE580103C)  ; STR R1, [R0, #0x3C]   ; HW_ARMIRQMASK
(starlet-sram-write32 #x54 #xE321F053)  ; MSR CPSR_c, #0x53     ; SVC, IRQ enabled
(starlet-sram-write32 #x58 #xE3A00000)  ; MOV R0, #0
(starlet-sram-write32 #x5C #xEE070F90)  ; MCR p15,0,R0,c7,c0,4  ; WFI
(starlet-sram-write32 #x60 #xEAFFFFFD)  ; B FFFF005Ch
(starlet-sram-write32 #x68 #x0D800000)  ; Hollywood MMIO base

;; Starlet IRQ handler at FFFF0080h:
;;   read req_pa = HW_IPC_PPCMSG, load AES-128 key + zero IV, run AES-128-CBC DMA
;;   (req_pa+100h -> req_pa+200h, 64B), capture & W1C AES IRQ, init SHA-1 IVs,
;;   run SHA-1 DMA on ciphertext (req_pa+200h, 64B), capture & W1C SHA IRQ,
;;   copy SHA H0..H4 to req_pa+20h..30h, write status = cmd ^ A5A50000h,
;;   reply via HW_IPC_ARMMSG/ARMCTRL (IY1|Y1|X1), W1C IPC IRQ, SUBS PC, LR, #4.
(starlet-sram-write32 #x080 #xE59F00F8) ; LDR R0, =0D800000h (HW_BASE)
(starlet-sram-write32 #x084 #xE5901000) ; LDR R1, [R0, #0x00] (HW_IPC_PPCMSG = REQ_PA)
(starlet-sram-write32 #x088 #xE59F40F4) ; LDR R4, =0D020000h (AES_BASE)
(starlet-sram-write32 #x08C #xE59F50F4) ; LDR R5, =0D030000h (SHA_BASE)
(starlet-sram-write32 #x090 #xE59F6100) ; LDR R6, =KEY0
(starlet-sram-write32 #x094 #xE584600C) ; STR R6, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x098 #xE59F60FC) ; LDR R6, =KEY1
(starlet-sram-write32 #x09C #xE584600C) ; STR R6, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0A0 #xE59F60F8) ; LDR R6, =KEY2
(starlet-sram-write32 #x0A4 #xE584600C) ; STR R6, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0A8 #xE59F60F4) ; LDR R6, =KEY3
(starlet-sram-write32 #x0AC #xE584600C) ; STR R6, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0B0 #xE3A06000) ; MOV R6, #0
(starlet-sram-write32 #x0B4 #xE5846010) ; STR R6, [R4, #0x10] (HW_AES_IV 0)
(starlet-sram-write32 #x0B8 #xE5846010) ; STR R6, [R4, #0x10] (HW_AES_IV 1)
(starlet-sram-write32 #x0BC #xE5846010) ; STR R6, [R4, #0x10] (HW_AES_IV 2)
(starlet-sram-write32 #x0C0 #xE5846010) ; STR R6, [R4, #0x10] (HW_AES_IV 3)
(starlet-sram-write32 #x0C4 #xE2812C01) ; ADD R2, R1, #0x100 (SRC_PA)
(starlet-sram-write32 #x0C8 #xE5842004) ; STR R2, [R4, #0x04] (HW_AES_SRC)
(starlet-sram-write32 #x0CC #xE2813C02) ; ADD R3, R1, #0x200 (DST_PA)
(starlet-sram-write32 #x0D0 #xE5843008) ; STR R3, [R4, #0x08] (HW_AES_DST)
(starlet-sram-write32 #x0D4 #xE59F60B0) ; LDR R6, =D0000003h (EXEC|IRQ|ENABLE|ENC|3)
(starlet-sram-write32 #x0D8 #xE5846000) ; STR R6, [R4, #0x00] (HW_AES_CTRL)
(starlet-sram-write32 #x0DC #xE5906038) ; LDR R6, [R0, #0x38] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x0E0 #xE5816008) ; STR R6, [R1, #0x08] (save aes_irq_seen)
(starlet-sram-write32 #x0E4 #xE3A06004) ; MOV R6, #0x04 (+hw-irq-aes+)
(starlet-sram-write32 #x0E8 #xE5806038) ; STR R6, [R0, #0x38] (W1C AES IRQ)
(starlet-sram-write32 #x0EC #xE59F60B4) ; LDR R6, =SHA_H0
(starlet-sram-write32 #x0F0 #xE5856008) ; STR R6, [R5, #0x08] (HW_SHA_H0)
(starlet-sram-write32 #x0F4 #xE59F60B0) ; LDR R6, =SHA_H1
(starlet-sram-write32 #x0F8 #xE585600C) ; STR R6, [R5, #0x0C] (HW_SHA_H1)
(starlet-sram-write32 #x0FC #xE59F60AC) ; LDR R6, =SHA_H2
(starlet-sram-write32 #x100 #xE5856010) ; STR R6, [R5, #0x10] (HW_SHA_H2)
(starlet-sram-write32 #x104 #xE59F60A8) ; LDR R6, =SHA_H3
(starlet-sram-write32 #x108 #xE5856014) ; STR R6, [R5, #0x14] (HW_SHA_H3)
(starlet-sram-write32 #x10C #xE59F60A4) ; LDR R6, =SHA_H4
(starlet-sram-write32 #x110 #xE5856018) ; STR R6, [R5, #0x18] (HW_SHA_H4)
(starlet-sram-write32 #x114 #xE5853004) ; STR R3, [R5, #0x04] (HW_SHA_SRC = DST_PA)
(starlet-sram-write32 #x118 #xE59F6070) ; LDR R6, =C0000000h (EXEC|IRQ|0)
(starlet-sram-write32 #x11C #xE5856000) ; STR R6, [R5, #0x00] (HW_SHA_CTRL)
(starlet-sram-write32 #x120 #xE5906038) ; LDR R6, [R0, #0x38] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x124 #xE581600C) ; STR R6, [R1, #0x0C] (save sha_irq_seen)
(starlet-sram-write32 #x128 #xE3A06008) ; MOV R6, #0x08 (+hw-irq-sha+)
(starlet-sram-write32 #x12C #xE5806038) ; STR R6, [R0, #0x38] (W1C SHA IRQ)
(starlet-sram-write32 #x130 #xE5956008) ; LDR R6, [R5, #0x08] (HW_SHA_H0)
(starlet-sram-write32 #x134 #xE5816020) ; STR R6, [R1, #0x20] (save sha_h0)
(starlet-sram-write32 #x138 #xE595600C) ; LDR R6, [R5, #0x0C] (HW_SHA_H1)
(starlet-sram-write32 #x13C #xE5816024) ; STR R6, [R1, #0x24] (save sha_h1)
(starlet-sram-write32 #x140 #xE5956010) ; LDR R6, [R5, #0x10] (HW_SHA_H2)
(starlet-sram-write32 #x144 #xE5816028) ; STR R6, [R1, #0x28] (save sha_h2)
(starlet-sram-write32 #x148 #xE5956014) ; LDR R6, [R5, #0x14] (HW_SHA_H3)
(starlet-sram-write32 #x14C #xE581602C) ; STR R6, [R1, #0x2C] (save sha_h3)
(starlet-sram-write32 #x150 #xE5956018) ; LDR R6, [R5, #0x18] (HW_SHA_H4)
(starlet-sram-write32 #x154 #xE5816030) ; STR R6, [R1, #0x30] (save sha_h4)
(starlet-sram-write32 #x158 #xE5912000) ; LDR R2, [R1, #0x00] (cmd)
(starlet-sram-write32 #x15C #xE59F6030) ; LDR R6, =A5A50000h
(starlet-sram-write32 #x160 #xE0222006) ; EOR R2, R2, R6
(starlet-sram-write32 #x164 #xE5812004) ; STR R2, [R1, #0x04] (status)
(starlet-sram-write32 #x168 #xE5801008) ; STR R1, [R0, #0x08] (HW_IPC_ARMMSG = REQ_PA)
(starlet-sram-write32 #x16C #xE3A06015) ; MOV R6, #0x15 (IY1|Y1|X1)
(starlet-sram-write32 #x170 #xE580600C) ; STR R6, [R0, #0x0C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x174 #xE3A06101) ; MOV R6, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x178 #xE5806038) ; STR R6, [R0, #0x38] (W1C HW_ARMIRQFLAG.IPC)
(starlet-sram-write32 #x17C #xE25EF004) ; SUBS PC, LR, #4
;; Literal pool at FFFF0180h:
(starlet-sram-write32 #x180 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x184 #x0D020000) ; AES_BASE
(starlet-sram-write32 #x188 #x0D030000) ; SHA_BASE
(starlet-sram-write32 #x18C #xD0000003) ; AES_CMD (EXEC|IRQ|ENABLE|ENC|3 => 4 blocks = 64B)
(starlet-sram-write32 #x190 #xC0000000) ; SHA_CMD (EXEC|IRQ|0 => 1 block = 64B)
(starlet-sram-write32 #x194 #xA5A50000) ; STAT_MASK
(starlet-sram-write32 #x198 #x2B7E1516) ; KEY0 (FIPS-197 AES-128 test key)
(starlet-sram-write32 #x19C #x28AED2A6) ; KEY1
(starlet-sram-write32 #x1A0 #xABF71588) ; KEY2
(starlet-sram-write32 #x1A4 #x09CF4F3C) ; KEY3
(starlet-sram-write32 #x1A8 #x67452301) ; SHA_H0
(starlet-sram-write32 #x1AC #xEFCDAB89) ; SHA_H1
(starlet-sram-write32 #x1B0 #x98BADCFE) ; SHA_H2
(starlet-sram-write32 #x1B4 #x10325476) ; SHA_H3
(starlet-sram-write32 #x1B8 #xC3D2E1F0) ; SHA_H4

;; Broadway external interrupt handler at physical 00000500h (runs in real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (lwz 12 4 11)                        ; status = [req_pa + 4]
    (stw 12 #x10 11)                     ; save status at 10004010h
    (lwz 12 #x20 11)                     ; sha_h0 = [req_pa + 20h]
    (stw 12 #x18 11)                     ; save sha_h0 at 10004018h
    (li 9 1)
    (stw 9 #x14 11)                      ; done flag at 10004014h
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG (+hw-irq-ipc+)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; Broadway main at physical 00004000h (EA 80004000h):
(write-ppc-words
 #x00004000
 (sys.gc::ppu-assemble
  '((lis 3 #xCC00) (ori 3 3 #x3000)
    (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
    (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
    (lis 3 #xCD00)
    (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
    (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
    (lis 5 #xD000) (ori 5 5 #x4000)     ; r5 = REQ_EA (D0004000h)
    (lis 8 #xD000) (ori 8 8 #x4100)     ; r8 = SRC_EA (D0004100h)
    (lis 6 #x5749) (ori 6 6 #x4900)     ; r6 = 57494900h ("WII\0")
    (li 7 16) (mtctr 7)
    fill_loop
    (stw 6 0 8)
    (addi 6 6 1)
    (addi 8 8 4)
    (bdnz fill_loop)
    (li 6 1) (stw 6 0 5)                ; cmd = 00000001h
    (li 6 -1) (stw 6 4 5)               ; status sentinel
    (li 6 0)
    (stw 6 #x08 5)                      ; aes_irq_seen = 0
    (stw 6 #x0C 5)                      ; sha_irq_seen = 0
    (stw 6 #x10 5)                      ; status_irq = 0
    (stw 6 #x14 5)                      ; done = 0
    (stw 6 #x18 5)                      ; sha_h0_irq = 0
    (stw 6 #x1C 5)                      ; verify_ok = 0
    (lis 6 #x1000) (ori 6 6 #x4000)
    (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
    (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
    wait
    (lwz 7 #x14 5)
    (cmpwi 7 0)
    (beq wait)
    ;; Verify status == A5A50001h, ct[0] == 5C627DB8h, sha_h0 == B38677F5h
    (lwz 7 #x10 5)
    (lis 9 #xA5A5) (ori 9 9 #x0001)
    (cmpw 7 9)
    (bne fail)
    (lwz 7 #x200 5)
    (lis 9 #x5C62) (ori 9 9 #x7DB8)
    (cmpw 7 9)
    (bne fail)
    (lwz 7 #x18 5)
    (lis 9 #xB386) (ori 9 9 #x77F5)
    (cmpw 7 9)
    (bne fail)
    (lis 9 #x600D) (ori 9 9 #x0216)
    (stw 9 #x1C 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0216)
    (stw 9 #x1C 5)
    spin
    (b spin))
  #x80004000))

;; Start Broadway at 80004000h.
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)

;; Step Starlet first so it enables IY1/HW_ARMIRQMASK, clears CPSR.I, and enters WFI.
(starlet-step 10)
(let ((halted-pre (arm-halted *starlet*)))
  ;; Run live dual-CPU interleaved execution.
  (starlet-step-dual 512 2)
  (format t "dual-ipc-crypto: halted-pre ~D status ~8,'0X status-irq ~8,'0X done ~D verify ~8,'0X~%"
          halted-pre
          (sys.gc::gc-read32 #x10004004)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x1000401C))
  (format t "hw-irqs: aes-seen ~8,'0X sha-seen ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030))
  (format t "aes-ct0-3: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          (sys.gc::gc-read32 #x10004200)
          (sys.gc::gc-read32 #x10004204)
          (sys.gc::gc-read32 #x10004208)
          (sys.gc::gc-read32 #x1000420C))
  (format t "aes-ct12-15: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          (sys.gc::gc-read32 #x10004230)
          (sys.gc::gc-read32 #x10004234)
          (sys.gc::gc-read32 #x10004238)
          (sys.gc::gc-read32 #x1000423C))
  (format t "sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X irq-h0 ~8,'0X~%"
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004030)
          (sys.gc::gc-read32 #x10004018))
  (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
