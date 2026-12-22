;;;; coupled_arm11_gpu_pdc_csnd_hid.lisp - Batch 51 live coupled ARM11 LLE integration test:
;;;;   Live ARM11 Core 0 execution via lle-step driving:
;;;;   - PDC0/PDC1 framebuffer addresses, strides, formats, and PDC_FB_SIZE (#x1040045C/#x1040055C)
;;;;   - PICA200 PSC0 VRAM memory fill (#x10400010..#x1040001C) + GIC SPI #x2C ack
;;;;   - PICA200 PPF texture copy (#x10400C00..#x10400C28) + GIC SPI #x2E ack
;;;;   - PICA200 GPU command list DMA (#x104018E0..#x104018F0) + P3D IRQ GIC SPI #x2F ack
;;;;   - CSND Channel 0 (#x10103400..#x1010340C) + mirror (#x10203400) + channel stepping
;;;;   - HID_PAD (#x10146000) + HID_PADIRQ (#x10146002) + GIC SPI #x68 ack
;;;;   - WFI halt + PDC0/PDC1 VBlank IRQ wake (GIC SPIs #x2A/#x2B) + framebuffer swap
;;;;   Verifies zero faults (*lle-fault* == 0) and zero unmapped accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit*))
(defparameter *fail* 0)
(defparameter *emit-pc* 0)
(defparameter *emit-lit* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-core-id (id core)
  (declare (type u32 id) (type u8 core))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8))
         (tmask (ash 1 core)))
    (declare (type u32 word bit tw tb tmask))
    (setq *bus-master* (arm11-core-master core))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (when (>= id 32)
      (lle-write32 0 (+ #x17E01800 tw)
                   (logior (lle-read32 0 (+ #x17E01800 tw)) (ash tmask tb))))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1)
    (setq *bus-master* 0))
  nil)

(defun pica-hdr (id mask extra group)
  (declare (type u32 id mask extra group))
  (logior (logand id #xFFFF)
          (ash (logand mask #xF) 16)
          (ash (logand extra #xFF) 20)
          (ash (logand group 1) 31)))

(defun pica-emit (base idx val hdr)
  (declare (type u32 base idx val hdr))
  (lle-write32 0 (+ base (* idx 8)) val)
  (lle-write32 0 (+ base (* idx 8) 4) hdr)
  (+ idx 1))

(defun emit-w (word)
  (declare (type u32 word))
  (lle-write32 0 *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type u32 off))
    (lle-write32 0 *emit-lit* val)
    (setq *emit-lit* (+ *emit-lit* 4))
    (emit-w (logior #xE59F0000 (ash (logand rd #xF) 12) (logand off #xFFF))))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1C000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-coupled-arm11-gpu-pdc-csnd-hid ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (cmdlist #x20004000)
        (ppf-src #x20006000)
        (ppf-dst #x20006100)
        (res-base #x1FF80400)
        (park-pc 0))
    (declare (type u64 u0) (type u32 cmdlist ppf-src ppf-dst res-base park-pc))

    ;; Enable GIC SPIs on ARM11 Core 0: PDC0 (#x2A), PDC1 (#x2B), PSC0 (#x2C), PPF (#x2E), P3D (#x2F), HID (#x68)
    (gic-enable-core-id #x2A 0)
    (gic-enable-core-id #x2B 0)
    (gic-enable-core-id #x2C 0)
    (gic-enable-core-id #x2E 0)
    (gic-enable-core-id #x2F 0)
    (gic-enable-core-id #x68 0)

    ;; Seed VRAM target (zeroed), PPF source/dest buffers, and results buffer
    (lle-write32 0 #x185FFE00 0)
    (lle-write32 0 #x185FFE1C 0)
    (dotimes (i 8)
      (lle-write32 0 (+ ppf-src (* i 4)) (+ #x12340000 i))
      (lle-write32 0 (+ ppf-dst (* i 4)) 0)
      (lle-write32 0 (+ res-base (* i 4)) 0))

    ;; Seed PICA200 command list (4 commands = 32 bytes): viewport, scissor, IRQ_COMPARE=#x51, IRQ_REQUEST=#x51
    (let ((n 0))
      (declare (type u32 n))
      (setq n (pica-emit cmdlist n #x0032F000 (pica-hdr #x041 #xF 0 0)))
      (setq n (pica-emit cmdlist n #x00000003 (pica-hdr #x065 #xF 0 0)))
      (setq n (pica-emit cmdlist n #x00000051 (pica-hdr #x020 #xF 0 0)))
      (setq n (pica-emit cmdlist n #x00000051 (pica-hdr #x010 #xF 0 0)))
      (check-eq 1 n 4))

    ;; Inject active-low HID buttons A | START | UP (#x0049 -> HID_PAD = #x0FB6)
    (hid-set-buttons #x0049)

    ;; Assemble live ARM11 Core 0 program at #x1FF80100 with literal pool at #x1FF80300
    (setq *emit-pc* #x1FF80100
          *emit-lit* #x1FF80300)

    ;; r10 = GICC (#x17E00100), r11 = results buffer (#x1FF80400)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 res-base)

    ;; 1) Configure PDC0 (#x10400400) & PDC1 (#x10400500) framebuffers, PDC_FB_SIZE, stride, format, and unmask VBlank
    (emit-lit 0 #x10400400)
    (emit-lit 1 #x019000F0) ; PDC0_FB_SIZE (400 x 240)
    (emit-str 1 0 #x05C)
    (emit-lit 1 #x18000000) ; PDC0_FB_A_ADDR_1
    (emit-str 1 0 #x068)
    (emit-lit 1 #x18046500) ; PDC0_FB_A_ADDR_2
    (emit-str 1 0 #x06C)
    (emit-lit 1 720)        ; PDC0_FB_STRIDE
    (emit-str 1 0 #x090)
    (emit-mov 1 1)          ; PDC0_FB_FMT = RGB8
    (emit-str 1 0 #x070)
    (emit-mov 1 0)          ; PDC0_IRQ_MASK = 0 (unmask VBlank)
    (emit-str 1 0 #x074)

    (emit-lit 1 #x014000F0) ; PDC1_FB_SIZE (320 x 240)
    (emit-str 1 0 #x15C)
    (emit-lit 1 #x18119400) ; PDC1_FB_A_ADDR_1
    (emit-str 1 0 #x168)
    (emit-lit 1 #x1813EC00) ; PDC1_FB_A_ADDR_2
    (emit-str 1 0 #x16C)
    (emit-lit 1 480)        ; PDC1_FB_STRIDE
    (emit-str 1 0 #x190)
    (emit-mov 1 2)          ; PDC1_FB_FMT = RGB565
    (emit-str 1 0 #x170)
    (emit-mov 1 0)          ; PDC1_IRQ_MASK = 0 (unmask VBlank)
    (emit-str 1 0 #x174)

    ;; 2) Trigger PICA200 PSC0 VRAM fill (#x10400010..#x1040001C) & handle GIC SPI #x2C
    (emit-lit 0 #x10400000)
    (emit-lit 1 (ash #x185FFE00 -3))
    (emit-str 1 0 #x010)
    (emit-lit 1 (ash #x185FFE20 -3))
    (emit-str 1 0 #x014)
    (emit-lit 1 #xCAFE4200)
    (emit-str 1 0 #x018)
    (emit-lit 1 #x00000201) ; 32-bit fill + trigger
    (emit-str 1 0 #x01C)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2C
    (emit-str 3 11 #x000)   ; log[0] = #x2C
    (emit-mov 1 0)
    (emit-str 1 0 #x01C)    ; ack PSC0
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 3) Trigger PICA200 PPF texture copy (#x10400C00..#x10400C28) & handle GIC SPI #x2E
    (emit-lit 1 (ash ppf-src -3))
    (emit-str 1 0 #xC00)
    (emit-lit 1 (ash ppf-dst -3))
    (emit-str 1 0 #xC04)
    (emit-mov 1 #x08)       ; PPF_FLAGS = texture copy (bit 3)
    (emit-str 1 0 #xC10)
    (emit-mov 1 32)         ; PPF_SIZE = 32 bytes
    (emit-str 1 0 #xC20)
    (emit-mov 1 0)
    (emit-str 1 0 #xC24)
    (emit-str 1 0 #xC28)
    (emit-mov 1 1)          ; PPF_TRIGGER = 1
    (emit-str 1 0 #xC18)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2E
    (emit-str 3 11 #x004)   ; log[1] = #x2E
    (emit-mov 1 0)
    (emit-str 1 0 #xC18)    ; ack PPF
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 4) Submit PICA200 GPU command list (#x104018E0..#x104018F0) & handle P3D GIC SPI #x2F
    (emit-lit 0 #x10401800)
    (emit-mov 1 4)          ; CMDBUF_SIZE0 = 4 (32 bytes)
    (emit-str 1 0 #x0E0)
    (emit-lit 1 (ash cmdlist -3))
    (emit-str 1 0 #x0E8)    ; CMDBUF_ADDR0
    (emit-mov 1 1)
    (emit-str 1 0 #x0F0)    ; CMDBUF_TRIGGER0 = 1
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2F
    (emit-str 3 11 #x008)   ; log[2] = #x2F
    (emit-lit 2 #x10401000)
    (emit-mov 1 1)
    (emit-str 1 2 #x044)    ; PICA_IRQ_ACK = 1
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 5) Drive CSND channel 0 (#x10103400..#x1010340C) and read mirror (#x10203400)
    (emit-lit 0 #x10103400)
    (emit-lit 1 #x80008000) ; CSND_CH0_VOL = unity L/R
    (emit-str 1 0 #x004)
    (emit-lit 1 #x20010000) ; CSND_CH0_SAD
    (emit-str 1 0 #x008)
    (emit-mov 1 #x80)       ; CSND_CH0_SIZE = 128 bytes
    (emit-str 1 0 #x00C)
    (emit-lit 1 #x80000800) ; CSND_CH0_CNT = PLAY | one-shot (mode 2)
    (emit-str 1 0 #x000)
    (emit-lit 2 #x10203400) ; CSND mirror base
    (emit-ldr 3 2 #x000)
    (emit-str 3 11 #x00C)   ; log[3] = #x80000800

    ;; 6) Configure HID_PADIRQ (#x10146002), read HID_PAD|HID_PADIRQ (#x10146000), & handle GIC SPI #x68
    (emit-lit 0 #x10146000)
    (emit-lit 1 #x00004001) ; EN | OR | button A (bit 0)
    (emit-strh 1 0 #x002)
    (emit-ldr 2 0 #x000)    ; HID_PAD (low16 = #x0FB6) | HID_PADIRQ (high16 = #x4001)
    (emit-str 2 11 #x010)   ; log[4] = #x40010FB6
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x68
    (emit-str 3 11 #x014)   ; log[5] = #x68
    (emit-mov 1 0)
    (emit-strh 1 0 #x002)   ; disable HID_PADIRQ -> deassert SPI #x68
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 7) Halt on WFI until PDC VBlank IRQ wakes Core 0, then ack PDC0 (#x2A) + PDC1 (#x2B) & swap FBs
    (emit-wfi)
    (emit-lit 0 #x10400400)
    (emit-lit 4 #x00020001) ; ack VBlank (bit 17) + select FB 1 (bit 0)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2A (PDC0)
    (emit-str 3 11 #x018)   ; log[6] = #x2A
    (emit-str 4 0 #x078)    ; PDC0_FB_SEL
    (emit-str 3 10 #x010)   ; GICC_EOIR
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2B (PDC1)
    (emit-str 3 11 #x01C)   ; log[7] = #x2B
    (emit-str 4 0 #x178)    ; PDC1_FB_SEL
    (emit-str 3 10 #x010)   ; GICC_EOIR
    (setq park-pc *emit-pc*)
    (emit-park)

    ;; Launch ARM11 Core 0 in Supervisor mode (IRQ/FIQ masked so WFI wakes inline); keep ARM9 parked
    (setf (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-halted *arm9*) 1)

    ;; Step until Core 0 completes PDC/GPU/CSND/HID sequence and halts in WFI
    (dotimes (i 120) (lle-step))
    (check-eq 2 (arm-halted *arm11-0*) 1)

    ;; Fire PDC VBlank -> wakes ARM11 Core 0 via GIC SPIs #x2A/#x2B
    (pdc-on-vblank)
    (check-eq 3 (arm-halted *arm11-0*) 0)
    (dotimes (i 40) (lle-step))

    ;; Verify Core 0 reached park loop with all IRQs cleared
    (check-eq 4  (arm-pc *arm11-0*) park-pc)
    (check-eq 5  (arm-irq-line *arm11-0*) 0)
    (check-eq 6  (lle-read32 0 #x17E0010C) 1023)

    ;; Verify logged GIC IARs, CSND mirror, and HID_PAD/HID_PADIRQ word
    (check-eq 7  (lle-read32 0 (+ res-base #x00)) #x0000002C) ; PSC0
    (check-eq 8  (lle-read32 0 (+ res-base #x04)) #x0000002E) ; PPF
    (check-eq 9  (lle-read32 0 (+ res-base #x08)) #x0000002F) ; P3D
    (check-eq 10 (lle-read32 0 (+ res-base #x0C)) #x80000800) ; CSND mirror ch0 CNT
    (check-eq 11 (lle-read32 0 (+ res-base #x10)) #x40010FB6) ; HID_PAD | HID_PADIRQ
    (check-eq 12 (lle-read32 0 (+ res-base #x14)) #x00000068) ; HID_PADIRQ SPI
    (check-eq 13 (lle-read32 0 (+ res-base #x18)) #x0000002A) ; PDC0 VBlank
    (check-eq 14 (lle-read32 0 (+ res-base #x1C)) #x0000002B) ; PDC1 VBlank

    ;; Verify PSC0 VRAM fill, PPF copy, PICA200 regs, and GPU IRQ latch cleared
    (check-eq 15 (lle-read32 0 #x185FFE00) #xCAFE4200)
    (check-eq 16 (lle-read32 0 #x185FFE1C) #xCAFE4200)
    (check-eq 17 (lle-read32 0 ppf-dst) #x12340000)
    (check-eq 18 (lle-read32 0 (+ ppf-dst 28)) #x12340007)
    (check-eq 19 (lle-read32 0 (+ #x10401000 (* #x041 4))) #x0032F000)
    (check-eq 20 (lle-read32 0 (+ #x10401000 (* #x065 4))) #x00000003)
    (check-eq 21 (lle-read32 0 (+ #x10401000 (* #x020 4))) #x00000051)
    (check-eq 22 *gpu-irq-latch* 0)

    ;; Verify PDC0/PDC1 FB_SIZE & swapped FB_SEL (mirror bit 4 follows bit 0)
    (check-eq 23 (lle-read32 0 #x1040045C) #x019000F0)
    (check-eq 24 (lle-read32 0 #x1040055C) #x014000F0)
    (check-eq 25 (lle-read32 0 #x10400478) #x00000011)
    (check-eq 26 (lle-read32 0 #x10400578) #x00000011)

    ;; Step CSND channel 0 one-shot to completion and verify PLAY clears on primary & mirror
    (check-eq 27 (aref *csnd-ch-pos* 0) #x20010000)
    (check-eq 28 (aref *csnd-ch-rem* 0) #x00000080)
    (csnd-step-channels #x80)
    (check-eq 29 (aref *csnd-ch-pos* 0) #x20010080)
    (check-eq 30 (aref *csnd-ch-rem* 0) 0)
    (check-eq 31 (lle-read32 0 #x10103400) #x00000800)
    (check-eq 32 (lle-read32 0 #x10203400) #x00000800)

    ;; Verify zero faults and zero unmapped accesses across the entire live run
    (check-eq 33 *lle-fault* 0)
    (check-eq 34 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-coupled-arm11-gpu-pdc-csnd-hid)
  (when (/= *fail* 0)
    (error "ctr_lle_coupled_arm11_gpu_pdc_csnd_hid failed"))
  (say 0 "ctr_lle_coupled_arm11_gpu_pdc_csnd_hid: PASS")
  nil)

(main)
