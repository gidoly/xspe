;;;; coupled_arm11_y2r_cam_mic_i2c_mvd.lisp - Batch 52 live coupled ARM11 LLE integration test:
;;;;   Live ARM11 Core 0 execution via lle-step (ARM9 parked) driving:
;;;;   - I2C bus 1 MCU (#x10144000, addr #x4A): firmware version, battery %, RTC (#x30/#x34) + GIC SPI #x55 ack
;;;;   - Y2R (#x10102000, mirror #x10111000): BT.601 YUV->RGBA8888 conversion + GIC SPI #x4B ack
;;;;   - CAM (#x10205000): MCNT/CNT/TRIM config, WFI wake on capture FIFO + GIC SPI #x4E ack
;;;;   - MIC (#x10162000): enable, full-FIFO GIC SPI #x5A ack + sample pop
;;;;   - New3DS MVD (#x10208000): YUYV->RGBA8888 job + GIC SPI #x7B ack
;;;;   Verifies zero faults (*lle-fault* == 0), clean GIC (arm-irq-line == 0, GICC_IAR == 1023),
;;;;   and zero unmapped accesses (*lle-unmapped* == u0).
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

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1C000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-ldrh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1D000B0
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

(defun emit-mcu-read (reg irq-en dst-reg)
  (declare (type u32 reg dst-reg) (type u8 irq-en))
  ;; Assumes r0 = #x10144000 (I2C bus 1); clobbers r1.
  (emit-mov 1 #x94) ; (ash #x4A 1) write address
  (emit-strb 1 0 0)
  (emit-mov 1 #x82) ; ENABLE | START
  (emit-strb 1 0 1)
  (emit-mov 1 reg)  ; select MCU register
  (emit-strb 1 0 0)
  (emit-mov 1 #x80) ; ENABLE
  (emit-strb 1 0 1)
  (emit-mov 1 #x95) ; (logior (ash #x4A 1) 1) read address
  (emit-strb 1 0 0)
  (emit-mov 1 #x82) ; ENABLE | START (repeated start)
  (emit-strb 1 0 1)
  (emit-mov 1 (if (/= irq-en 0) #xE1 #xA1)) ; ENABLE | [IRQ_EN] | DIR_READ | STOP
  (emit-strb 1 0 1)
  (emit-ldrb dst-reg 0 0)
  nil)

(defun test-coupled-arm11-y2r-cam-mic-i2c-mvd ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (mvd-in #x20020000)
        (mvd-out #x20020100)
        (res-base #x1FF80700)
        (park-pc 0))
    (declare (type u64 u0) (type u32 mvd-in mvd-out res-base park-pc))

    ;; Enable GIC SPIs on ARM11 Core 0: Y2R (#x4B), CAM (#x4E), I2C1/MCU (#x55), MIC (#x5A), MVD (#x7B)
    (gic-enable-core-id #x4B 0)
    (gic-enable-core-id #x4E 0)
    (gic-enable-core-id #x55 0)
    (gic-enable-core-id #x5A 0)
    (gic-enable-core-id #x7B 0)

    ;; Seed deterministic RTC BCD values for MCU #x30 (sec=#x42) and #x34 (hr=#x14)
    (rtc-write *rtc* #x0B #x82)
    (rtc-write *rtc* #x00 #x42)
    (rtc-write *rtc* #x01 #x35)
    (rtc-write *rtc* #x04 #x14)
    (rtc-write *rtc* #x0B #x02)

    ;; Seed MVD input buffer (2x1 YUYV red: Y=81, U=90, Y=81, V=240) and zero output + results buffers
    (lle-write8 0 (+ mvd-in 0) 81)
    (lle-write8 0 (+ mvd-in 1) 90)
    (lle-write8 0 (+ mvd-in 2) 81)
    (lle-write8 0 (+ mvd-in 3) 240)
    (lle-write32 0 (+ mvd-out 0) 0)
    (lle-write32 0 (+ mvd-out 4) 0)
    (dotimes (i 18)
      (lle-write32 0 (+ res-base (* i 4)) 0))

    ;; Assemble live ARM11 Core 0 program at #x1FF80100 with literal pool at #x1FF80500
    (setq *emit-pc* #x1FF80100
          *emit-lit* #x1FF80500)

    ;; r10 = GICC (#x17E00100), r11 = results buffer (#x1FF80700)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 res-base)

    ;; 1) I2C bus 1 MCU (#x10144000): read version (#x00), battery (#x0B), RTC (#x30, #x34 + IRQ) & ack SPI #x55
    (emit-lit 0 #x10144000)
    (emit-mcu-read #x00 0 2)
    (emit-str 2 11 #x000)   ; log[0] = #x01 (MCU fw major)
    (emit-mcu-read #x0B 0 2)
    (emit-str 2 11 #x004)   ; log[1] = #x50 (MCU battery %)
    (emit-mcu-read #x30 0 2)
    (emit-str 2 11 #x008)   ; log[2] = #x42 (RTC sec)
    (emit-mcu-read #x34 1 2) ; pulses GIC SPI #x55 via I2C_CNT bit 6
    (emit-str 2 11 #x00C)   ; log[3] = #x14 (RTC hr)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x55
    (emit-str 3 11 #x010)   ; log[4] = #x55
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 2) Y2R (#x10102000, mirror #x10111000): BT.601 YUV->RGBA8888 + GIC SPI #x4B ack
    (emit-lit 0 #x10102000)
    (emit-mov 1 #xFF)
    (emit-str 1 0 #x008)    ; Y2R_ALPHA = #xFF
    (emit-lit 1 #x0100) (emit-str 1 0 #x010)
    (emit-lit 1 #x0166) (emit-str 1 0 #x014)
    (emit-lit 1 #x00B6) (emit-str 1 0 #x018)
    (emit-lit 1 #x0058) (emit-str 1 0 #x01C)
    (emit-lit 1 #x01C5) (emit-str 1 0 #x020)
    (emit-lit 1 #xE991) (emit-str 1 0 #x024)
    (emit-lit 1 #x10EE) (emit-str 1 0 #x028)
    (emit-lit 1 #xE3A5) (emit-str 1 0 #x02C)
    ;; Push white (255,128,128) and black (0,128,128)
    (emit-mov 1 255) (emit-str 1 0 #x030)
    (emit-mov 1 128) (emit-str 1 0 #x034)
    (emit-mov 1 128) (emit-str 1 0 #x038)
    (emit-mov 1 0)   (emit-str 1 0 #x030)
    (emit-mov 1 128) (emit-str 1 0 #x034)
    (emit-mov 1 128) (emit-str 1 0 #x038)
    ;; Trigger START | IRQ_EN -> asserts SPI #x4B
    (emit-lit 1 #xA0000000)
    (emit-str 1 0 #x000)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x4B
    (emit-str 3 11 #x014)   ; log[5] = #x4B
    (emit-ldr 2 0 #x040)    ; pop pixel 0 via primary #x10102040 -> #xFFFFFFFF
    (emit-str 2 11 #x018)   ; log[6] = #xFFFFFFFF
    (emit-lit 4 #x10111000) ; Y2R mirror base
    (emit-ldr 2 4 #x040)    ; pop pixel 1 via mirror #x10111040 -> #x000100FF
    (emit-str 2 11 #x01C)   ; log[7] = #x000100FF
    (emit-lit 1 #x20000000) ; clear IRQ_FLAG (bit 30), keep IRQ_EN (bit 29)
    (emit-str 1 0 #x000)
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 3) Configure CAM (#x10205000) and MIC (#x10162000), then halt on WFI
    (emit-lit 0 #x10205000)
    (emit-mov 1 #x02)       ; CAM_MCNT power on, reset=0 -> ready #x0022
    (emit-strh 1 0 #x000)
    (emit-lit 1 #x00008105) ; CAM_CNT enable | IRQ_EN | mode 5
    (emit-strh 1 0 #x002)
    (emit-lit 1 #x00100020) ; CAM_TRIM_START
    (emit-str 1 0 #x010)
    (emit-lit 1 #x00F00140) ; CAM_TRIM_END
    (emit-str 1 0 #x014)
    (emit-ldrh 2 0 #x000)   ; CAM_MCNT -> #x0022
    (emit-str 2 11 #x020)   ; log[8] = #x00000022

    (emit-lit 0 #x10162000)
    (emit-lit 1 #x00008000) ; MIC_CNT enable sampling
    (emit-strh 1 0 #x000)
    (emit-ldrh 2 0 #x000)   ; MIC_CNT -> #xC000 (enabled + empty)
    (emit-str 2 11 #x024)   ; log[9] = #x0000C000

    ;; Halt on WFI until CAM + MIC FIFO IRQs wake Core 0
    (emit-wfi)

    ;; Handle CAM SPI #x4E (lower ID delivered first), drain 2 words from CAM_DAT (#x10205004)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x4E
    (emit-str 3 11 #x028)   ; log[10] = #x4E
    (emit-lit 0 #x10205000)
    (emit-ldr 2 0 #x004)    ; CAM_DAT word 0 -> #x11223344
    (emit-str 2 11 #x02C)   ; log[11] = #x11223344
    (emit-ldr 2 0 #x004)    ; CAM_DAT word 1 -> #xAABBCCDD (empties FIFO -> deasserts SPI #x4E)
    (emit-str 2 11 #x030)   ; log[12] = #xAABBCCDD
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; Handle MIC SPI #x5A, pop 1 sample from MIC_DATA (#x10162004) -> drops FIFO to 15 & deasserts SPI #x5A
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x5A
    (emit-str 3 11 #x034)   ; log[13] = #x5A
    (emit-lit 0 #x10162000)
    (emit-ldr 2 0 #x004)    ; MIC_DATA -> #x00003000
    (emit-str 2 11 #x038)   ; log[14] = #x00003000
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 4) New3DS MVD (#x10208000): YUYV->RGBA8888 2x1 job + GIC SPI #x7B ack
    (emit-lit 0 #x10208000)
    (emit-ldr 2 0 #x000)    ; MVD_ID -> #x67310000
    (emit-str 2 11 #x03C)   ; log[15] = #x67310000
    (emit-mov 1 2)          ; swreg2 = mode 2 (YUYV -> RGBA8888)
    (emit-str 1 0 #x008)
    (emit-lit 1 #x00010002) ; swreg3 = 2x1
    (emit-str 1 0 #x00C)
    (emit-lit 1 mvd-in)     ; swreg12 = in YUYV PA
    (emit-str 1 0 #x030)
    (emit-lit 1 mvd-out)    ; swreg13 = out RGBA8888 PA
    (emit-str 1 0 #x034)
    (emit-mov 1 1)          ; swreg1 = start -> #x1100 + asserts SPI #x7B
    (emit-str 1 0 #x004)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x7B
    (emit-str 3 11 #x040)   ; log[16] = #x7B
    (emit-ldr 2 0 #x004)    ; swreg1 status -> #x00001100
    (emit-str 2 11 #x044)   ; log[17] = #x00001100
    (emit-mov 1 0)          ; clear byte 1 of swreg1 (#x10208005) -> clears #x1100 & deasserts SPI #x7B
    (emit-strb 1 0 #x005)
    (emit-str 3 10 #x010)   ; GICC_EOIR

    (setq park-pc *emit-pc*)
    (emit-park)

    ;; Launch ARM11 Core 0 in Supervisor mode (IRQ/FIQ masked so WFI wakes inline); keep ARM9 parked
    (setf (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-halted *arm9*) 1)

    ;; Step until Core 0 finishes I2C/Y2R/CAM/MIC setup and halts in WFI
    (dotimes (i 220) (lle-step))
    (check-eq 1 (arm-halted *arm11-0*) 1)

    ;; Push 2 CAM words (wakes Core 0 via SPI #x4E) and 16 MIC samples (asserts SPI #x5A)
    (cam-push-word #x11223344)
    (cam-push-word #xAABBCCDD)
    (dotimes (i 16)
      (mic-push-sample (+ #x3000 i)))
    (check-eq 2 (arm-halted *arm11-0*) 0)

    ;; Step until Core 0 drains CAM/MIC, runs MVD job, acks all IRQs, and parks
    (dotimes (i 80) (lle-step))

    ;; Verify Core 0 reached park loop with all IRQs cleared
    (check-eq 3  (arm-pc *arm11-0*) park-pc)
    (check-eq 4  (arm-irq-line *arm11-0*) 0)
    (check-eq 5  (lle-read32 0 #x17E0010C) 1023)

    ;; Verify logged MCU/RTC, Y2R, CAM, MIC, MVD values and GIC IARs
    (check-eq 6  (lle-read32 0 (+ res-base #x00)) #x00000001) ; MCU fw major
    (check-eq 7  (lle-read32 0 (+ res-base #x04)) #x00000050) ; MCU battery %
    (check-eq 8  (lle-read32 0 (+ res-base #x08)) #x00000042) ; MCU RTC sec
    (check-eq 9  (lle-read32 0 (+ res-base #x0C)) #x00000014) ; MCU RTC hr
    (check-eq 10 (lle-read32 0 (+ res-base #x10)) #x00000055) ; I2C1 SPI
    (check-eq 11 (lle-read32 0 (+ res-base #x14)) #x0000004B) ; Y2R SPI
    (check-eq 12 (lle-read32 0 (+ res-base #x18)) #xFFFFFFFF) ; Y2R white pixel
    (check-eq 13 (lle-read32 0 (+ res-base #x1C)) #x000100FF) ; Y2R black pixel (mirror)
    (check-eq 14 (lle-read32 0 (+ res-base #x20)) #x00000022) ; CAM_MCNT ready
    (check-eq 15 (lle-read32 0 (+ res-base #x24)) #x0000C000) ; MIC_CNT enabled + empty
    (check-eq 16 (lle-read32 0 (+ res-base #x28)) #x0000004E) ; CAM SPI
    (check-eq 17 (lle-read32 0 (+ res-base #x2C)) #x11223344) ; CAM_DAT word 0
    (check-eq 18 (lle-read32 0 (+ res-base #x30)) #xAABBCCDD) ; CAM_DAT word 1
    (check-eq 19 (lle-read32 0 (+ res-base #x34)) #x0000005A) ; MIC SPI
    (check-eq 20 (lle-read32 0 (+ res-base #x38)) #x00003000) ; MIC_DATA sample 0
    (check-eq 21 (lle-read32 0 (+ res-base #x3C)) #x67310000) ; MVD_ID
    (check-eq 22 (lle-read32 0 (+ res-base #x40)) #x0000007B) ; MVD SPI
    (check-eq 23 (lle-read32 0 (+ res-base #x44)) #x00001100) ; MVD swreg1 rdy+irq

    ;; Verify final hardware state for Y2R, CAM, MIC, and MVD output buffer
    (check-eq 24 (lle-read32 0 #x10102000) #x20000000)
    (check-eq 25 (lle-read32 0 #x10102040) 0)
    (check-eq 26 (lle-read16 0 #x10205002) #x8105)
    (check-eq 27 (lle-read32 0 #x10205010) #x00100020)
    (check-eq 28 (lle-read32 0 #x10205014) #x00F00140)
    (check-eq 29 (lle-read16 0 #x10162000) #x8000)
    (check-eq 30 (lle-read32 0 #x10162004) #x00003001)
    (check-eq 31 (lle-read32 0 #x10208004) 0)
    (check-eq 32 (lle-read32 0 (+ mvd-out 0)) #xFF0000FF)
    (check-eq 33 (lle-read32 0 (+ mvd-out 4)) #xFF0000FF)

    ;; Verify zero faults and zero unmapped accesses across the entire live run
    (check-eq 34 *lle-fault* 0)
    (check-eq 35 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-coupled-arm11-y2r-cam-mic-i2c-mvd)
  (when (/= *fail* 0)
    (error "ctr_lle_coupled_arm11_y2r_cam_mic_i2c_mvd failed"))
  (say 0 "ctr_lle_coupled_arm11_y2r_cam_mic_i2c_mvd: PASS")
  nil)

(main)
