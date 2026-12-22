;;;; wdt_mvd_csnd_firm_gx.lisp - Unit tests for 3DS LLE Batch 22:
;;;;   - ARM11 MPCore Watchdog mode (WDT_CTL bit 3) per-core CPU reset (pc=vbase, cpsr=#xD3, wakes WFI)
;;;;   - New3DS MVD (#x10208000) hardware YUYV->RGB565/RGBA8888 & YUV420p/NV12->RGBA8888 + bus-err IRQ
;;;;   - CSND stereo channel volume/panning (CSND_CHn_VOL +0x04) & CAP0(L)/CAP1(R) stereo capture
;;;;   - FIRM section SHA-256 verification (lle-verify-firm-hashes) across single- & multi-block sections
;;;;   - PICA200 GX command 3 (DisplayTransfer) TEXTURE_COPY flag (bit 3) fix
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-spi0 (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8)))
    (declare (type u32 word bit tw tb))
    (setq *bus-master* 0)
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 tw)
                 (logior (lle-read32 0 (+ #x17E01800 tw)) (ash 1 tb)))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
  nil)

(defun test-mpcore-wdt-core-reset ()
  (lle-reset)
  ;; Park ARM9 in B . at #x00000000
  (lle-write32 1 #x00000000 #xEAFFFFFE)
  (setf (arm-pc *arm9*) #x00000000
        (arm-cpsr *arm9*) #xD3)
  ;; Boot11 reset vector at #xFFFF0000: mov r6, #0x5A (#xE3A0605A); b . (#xEAFFFFFE)
  (mem-write 32 (+ +boot11+ #x00) #xE3A0605A :le)
  (mem-write 32 (+ +boot11+ #x04) #xEAFFFFFE :le)
  ;; Place Core 0 in WFI at #x1FF80100 in System mode (#x1F: privileged, distinct from #xD3 SVC) with HIVECS vbase = #xFFFF0000
  (lle-write32 0 #x1FF80100 #xEE070F90) ; mcr p15, 0, r0, c7, c0, 4 (WFI)
  (lle-write32 0 #x1FF80104 #xEAFFFFFE) ; b .
  (setf (arm-vbase *arm11-0*) #xFFFF0000
        (arm-pc *arm11-0*) #x1FF80100
        (arm-cpsr *arm11-0*) #x1F
        (aref (arm-r *arm11-0*) 6) 0)
  ;; Step 1: Core 0 executes WFI and halts
  (lle-step)
  (check-eq 1 (arm-halted *arm11-0*) 1)
  (check-eq 2 (arm-pc *arm11-0*) #x1FF80104)
  ;; Arm Core 0 Watchdog in Watchdog mode (bit 3 | bit 0 = #x09), load = 2
  (setq *bus-master* 0)
  (lle-write32 0 #x17E00620 2)
  (lle-write32 0 #x17E00628 #x09)
  ;; Step 2: priv-timer ticks by +lle-cpi+ (> 2) -> WDT expires, resets Core 0 to #xFFFF0000
  (lle-step)
  (check-eq 3 (lle-read32 0 #x17E00630) 1)         ; WDT_RST latched
  (check-eq 4 (lle-read32 0 #x17E00628) #x08)      ; enable bit 0 cleared, watchdog mode bit 3 sticky
  (check-eq 5 (arm-pc *arm11-0*) #xFFFF0000)      ; reset to HIVECS vbase
  (check-eq 6 (arm-cpsr *arm11-0*) #xD3)          ; SVC, IRQ+FIQ masked
  (check-eq 7 (arm-halted *arm11-0*) 0)           ; WFI halt cleared
  ;; Step 3: Core 0 runs the reset vector instruction mov r6, #0x5A
  (lle-step)
  (check-eq 8 (aref (arm-r *arm11-0*) 6) #x5A)
  ;; Now test independent Watchdog reset on New3DS Core 2 (vbase = #x1FF80300)
  (lle-write32 0 #x1FF80200 #xEAFFFFFE)
  (lle-wake-arm11-core 2 #x1FF80200)
  (setf (arm-vbase *arm11-2*) #x1FF80300
        (arm-cpsr *arm11-2*) #x1F)
  (setq *bus-master* 3)
  (lle-write32 0 #x17E00620 1)
  (lle-write32 0 #x17E00628 #x09)
  (lle-priv-timer-tick 4)
  (check-eq 9  (lle-read32 0 #x17E00630) 1)
  (check-eq 10 (arm-pc *arm11-2*) #x1FF80300)
  (check-eq 11 (arm-cpsr *arm11-2*) #xD3)
  ;; Core 0 remained undisturbed at #xFFFF0004
  (setq *bus-master* 0)
  (check-eq 12 (arm-pc *arm11-0*) #xFFFF0004)
  nil)

(defun test-mvd-yuv-color-convert-and-bus-err ()
  (lle-reset)
  (gic-enable-spi0 #x7B)
  ;; Mode 1: YUYV -> RGB565 (2x1: white Y=235,U=128,V=128 + black Y=16,U=128,V=128)
  (lle-write8 0 #x20020000 235)
  (lle-write8 0 #x20020001 128)
  (lle-write8 0 #x20020002 16)
  (lle-write8 0 #x20020003 128)
  (lle-write32 0 #x10208008 1)               ; swreg2 = mode 1 (YUYV -> RGB565)
  (lle-write32 0 #x1020800C #x00010002)      ; swreg3 = 2x1
  (lle-write32 0 #x10208030 #x20020000)      ; swreg12 = in YUYV
  (lle-write32 0 #x10208034 #x20020100)      ; swreg13 = out RGB565
  (lle-write32 0 #x10208004 1)               ; swreg1 = start
  (check-eq 20 (lle-read32 0 #x10208004) #x00001100)
  (check-eq 21 (gic-irq *gic* 0) 1)
  (check-eq 22 (lle-read16 0 #x20020100) #xFFFF)
  (check-eq 23 (lle-read16 0 #x20020102) #x0000)
  ;; Clear IRQ
  (lle-write8 0 #x10208005 0)
  (check-eq 24 (lle-read32 0 #x10208004) 0)
  (check-eq 25 (gic-irq *gic* 0) 0)

  ;; Mode 2: YUYV -> RGBA8888 (2x1 red: Y=81, U=90, V=240)
  (lle-write8 0 #x20020000 81)
  (lle-write8 0 #x20020001 90)
  (lle-write8 0 #x20020002 81)
  (lle-write8 0 #x20020003 240)
  (lle-write32 0 #x10208008 2)
  (lle-write32 0 #x1020800C #x00010002)
  (lle-write32 0 #x10208030 #x20020000)
  (lle-write32 0 #x10208034 #x20020200)
  (lle-write32 0 #x10208004 1)
  (check-eq 26 (lle-read32 0 #x10208004) #x00001100)
  (check-eq 27 (lle-read32 0 #x20020200) #xFF0000FF)
  (check-eq 28 (lle-read32 0 #x20020204) #xFF0000FF)
  (lle-write8 0 #x10208005 0)

  ;; Mode 3: YUV420p -> RGBA8888 (2x2 blue: Y=41, U=240, V=110)
  (dotimes (i 4) (lle-write8 0 (+ #x20020300 i) 41))
  (lle-write8 0 #x20020310 240)
  (lle-write8 0 #x20020320 110)
  (lle-write32 0 #x10208008 3)
  (lle-write32 0 #x1020800C #x00020002)      ; 2x2
  (lle-write32 0 #x10208030 #x20020300)      ; Y
  (lle-write32 0 #x10208034 #x20020400)      ; out RGBA8888
  (lle-write32 0 #x10208038 #x20020310)      ; U
  (lle-write32 0 #x1020803C #x20020320)      ; V
  (lle-write32 0 #x10208004 1)
  (check-eq 29 (lle-read32 0 #x10208004) #x00001100)
  (check-eq 30 (lle-read32 0 #x20020400) #x0000FFFF)
  (check-eq 31 (lle-read32 0 #x2002040C) #x0000FFFF)
  (lle-write8 0 #x10208005 0)

  ;; Mode 3 NV12 interleaved UV (swreg15 = 0, 2x2 red: Y=81, UV=[90, 240])
  (dotimes (i 4) (lle-write8 0 (+ #x20020300 i) 81))
  (lle-write8 0 #x20020310 90)
  (lle-write8 0 #x20020311 240)
  (lle-write32 0 #x1020803C 0)               ; NV12 interleaved UV
  (lle-write32 0 #x10208034 #x20020440)
  (lle-write32 0 #x10208004 1)
  (check-eq 32 (lle-read32 0 #x10208004) #x00001100)
  (check-eq 33 (lle-read32 0 #x20020440) #xFF0000FF)
  (lle-write8 0 #x10208005 0)

  ;; Bus error on unmapped output PA (#x50000000) -> sw_dec_bus_int (#x2000) | sw_dec_irq (#x0100)
  (lle-write32 0 #x10208034 #x50000000)
  (lle-write32 0 #x10208004 1)
  (check-eq 34 (lle-read32 0 #x10208004) #x00002100)
  (check-eq 35 (gic-irq *gic* 0) 1)
  (lle-write8 0 #x10208005 0)
  (check-eq 36 (lle-read32 0 #x10208004) 0)
  (check-eq 37 (gic-irq *gic* 0) 0)
  nil)

(defun test-csnd-stereo-panning-and-capture ()
  (lle-reset)
  ;; Sample buffers (4x PCM16 samples each)
  (dotimes (i 4)
    (lle-write16 0 (+ #x20025000 (* i 2)) #x4000) ; ch0 = +16384
    (lle-write16 0 (+ #x20025020 (* i 2)) #x2000) ; ch1 = +8192
    (lle-write16 0 (+ #x20025040 (* i 2)) #x1000) ; ch2 = +4096
    (lle-write16 0 (+ #x20025060 (* i 2)) #x0400)) ; ch3 = +1024
  ;; Ch0: hard-left (L=#x8000, R=0)
  (lle-write32 0 #x10103404 #x00008000)
  (lle-write32 0 #x10103408 #x20025000)
  (lle-write32 0 #x1010340C 8)
  (lle-write32 0 #x10103400 #x80001800) ; PLAY | PCM16 | one-shot
  ;; Ch1: hard-right (L=0, R=#x8000)
  (lle-write32 0 #x10103414 #x80000000)
  (lle-write32 0 #x10103418 #x20025020)
  (lle-write32 0 #x1010341C 8)
  (lle-write32 0 #x10103410 #x80001800)
  ;; Ch2: centered half-gain (L=#x4000, R=#x4000 -> +0x0800 each)
  (lle-write32 0 #x10103424 #x40004000)
  (lle-write32 0 #x10103428 #x20025040)
  (lle-write32 0 #x1010342C 8)
  (lle-write32 0 #x10103420 #x80001800)
  ;; Capture Left via CAP0 -> #x4000 + #x0800 = #x4800
  (lle-write32 0 #x10103804 #x20025100)
  (lle-write32 0 #x10103808 8)
  (lle-write32 0 #x10103800 #x80000000)
  (check-eq 40 (lle-read16 0 #x20025100) #x4800)
  (check-eq 41 (lle-read16 0 #x20025106) #x4800)
  ;; Capture Right via CAP1 -> #x2000 + #x0800 = #x2800
  (lle-write32 0 #x10103814 #x20025200)
  (lle-write32 0 #x10103818 8)
  (lle-write32 0 #x10103810 #x80000000)
  (check-eq 42 (lle-read16 0 #x20025200) #x2800)
  (check-eq 43 (lle-read16 0 #x20025206) #x2800)
  ;; Enable Ch3 with VOL=0 (unity fallback): adds +0x0400 to both L and R
  (lle-write32 0 #x10103434 0)
  (lle-write32 0 #x10103438 #x20025060)
  (lle-write32 0 #x1010343C 8)
  (lle-write32 0 #x10103430 #x80001800)
  (lle-write32 0 #x10103800 #x80000000)
  (lle-write32 0 #x10103810 #x80000000)
  (check-eq 44 (lle-read16 0 #x20025100) #x4C00)
  (check-eq 45 (lle-read16 0 #x20025200) #x2C00)
  nil)

(defun test-firm-sha256-verification ()
  (lle-reset)
  (let ((ea #x20030000)
        (sz #x300))
    (declare (type u32 ea sz))
    ;; Zero FIRM staging buffer
    (dotimes (i (ash sz -2))
      (mem-write 32 (+ ea (* i 4)) 0 :le))
    ;; Header: "FIRM", ARM11 entry #x1FF80000, ARM9 entry #x08006000
    (mem-write 32 (+ ea #x00) #x4D524946 :le)
    (mem-write 32 (+ ea #x08) #x1FF80000 :le)
    (mem-write 32 (+ ea #x0C) #x08006000 :le)
    ;; Section 0 (ARM11): off=#x200, addr=#x1FF80000, size=16, copy-method=2
    (mem-write 32 (+ ea #x40) #x00000200 :le)
    (mem-write 32 (+ ea #x44) #x1FF80000 :le)
    (mem-write 32 (+ ea #x48) 16 :le)
    (mem-write 32 (+ ea #x4C) 2 :le)
    ;; Section 1 (ARM9): off=#x210, addr=#x08006000, size=80 (multi-block > 64B), copy-method=1
    (mem-write 32 (+ ea #x70) #x00000210 :le)
    (mem-write 32 (+ ea #x74) #x08006000 :le)
    (mem-write 32 (+ ea #x78) 80 :le)
    (mem-write 32 (+ ea #x7C) 1 :le)
    ;; Populate section 0 payload (16 bytes) and hash via ARM9 SHA1 hardware engine (BE)
    (lle-write32 1 #x1000A000 #x00000009)
    (dotimes (i 4)
      (let ((w (logior #x11223300 i)))
        (declare (type u32 w))
        (mem-write 32 (+ ea #x200 (* i 4)) w :le)
        (lle-write32 1 #x1000A080 w)))
    (lle-write32 1 #x1000A000 #x0000000A)
    (dotimes (wi 8)
      (mem-write 32 (+ ea #x50 (* wi 4)) (lle-read32 1 (+ #x1000A040 (* wi 4))) :be))
    ;; Populate section 1 payload (80 bytes = 20 words) and hash via ARM9 SHA1 hardware engine (BE)
    (lle-write32 1 #x1000A000 #x00000009)
    (dotimes (i 20)
      (let ((w (logior #xA55A0000 (* i #x0101))))
        (declare (type u32 w))
        (mem-write 32 (+ ea #x210 (* i 4)) w :le)
        (lle-write32 1 #x1000A080 w)))
    (lle-write32 1 #x1000A000 #x0000000A)
    (let ((saved-h0 (lle-read32 1 #x1000A040)))
      (declare (type u32 saved-h0))
      (dotimes (wi 8)
        (mem-write 32 (+ ea #x80 (* wi 4)) (lle-read32 1 (+ #x1000A040 (* wi 4))) :be))
      ;; Valid FIRM passes SHA-256 verification and leaves HW SHA1 digest intact
      (check-eq 50 (lle-verify-firm-hashes ea sz) 1)
      (check-eq 51 (lle-read32 1 #x1000A040) saved-h0)
      ;; Tamper 1 byte in section 1 payload -> fails
      (mem-write 8 (+ ea #x255) (logxor (mem-read 8 (+ ea #x255)) 1))
      (check-eq 52 (lle-verify-firm-hashes ea sz) 0)
      ;; Restore payload -> passes again
      (mem-write 8 (+ ea #x255) (logxor (mem-read 8 (+ ea #x255)) 1))
      (check-eq 53 (lle-verify-firm-hashes ea sz) 1)
      ;; Tamper 1 byte in section 0 header hash -> fails
      (mem-write 8 (+ ea #x53) (logxor (mem-read 8 (+ ea #x53)) #x80))
      (check-eq 54 (lle-verify-firm-hashes ea sz) 0)
      ;; Restore hash, corrupt FIRM magic -> fails
      (mem-write 8 (+ ea #x53) (logxor (mem-read 8 (+ ea #x53)) #x80))
      (mem-write 32 ea #x42414421 :le)
      (check-eq 55 (lle-verify-firm-hashes ea sz) 0)
      ;; Restore magic, test out-of-bounds section -> fails
      (mem-write 32 ea #x4D524946 :le)
      (mem-write 32 (+ ea #x78) #x1000 :le)
      (check-eq 56 (lle-verify-firm-hashes ea sz) 0)))
  nil)

(defun test-gx-cmd3-texture-copy-fix ()
  (lle-reset)
  ;; 4x4 RGBA8888 = 64 bytes at #x20040000 -> #x20040100 via GX cmd 3 with TEXTURE_COPY bit 3 set
  (dotimes (i 16)
    (mem-write 32 (+ #x20040000 (* i 4)) (logior #xC0DE0000 i) :le)
    (mem-write 32 (+ #x20040100 (* i 4)) 0 :le))
  (let ((cmd #x20040200)
        (c0 sys.ctr::*gx-copies*))
    (declare (type u32 cmd c0))
    (mem-write 32 (+ cmd  0) 3 :le)           ; GX command 3: DisplayTransfer
    (mem-write 32 (+ cmd  4) #x20040000 :le)  ; a1 = in
    (mem-write 32 (+ cmd  8) #x20040100 :le)  ; a2 = out
    (mem-write 32 (+ cmd 12) #x00040004 :le)  ; a3 = insize (4x4)
    (mem-write 32 (+ cmd 16) #x00040004 :le)  ; a4 = outsize (4x4)
    (mem-write 32 (+ cmd 20) #x00000008 :le)  ; a5 = flags (bit 3 = TEXTURE_COPY, in-fmt=0 RGBA8888)
    (mem-write 32 (+ cmd 24) 0 :le)
    (mem-write 32 (+ cmd 28) 0 :le)
    (check-eq 60 (ctr-gx-run cmd) #x10)
    (check-eq 61 (- sys.ctr::*gx-copies* c0) 1)
    (check-eq 62 (mem-read 32 #x20040100 :le) #xC0DE0000)
    (check-eq 63 (mem-read 32 #x2004013C :le) #xC0DE000F))
  nil)

(defun main ()
  (setq *fail* 0)
  (test-mpcore-wdt-core-reset)
  (test-mvd-yuv-color-convert-and-bus-err)
  (test-csnd-stereo-panning-and-capture)
  (test-firm-sha256-verification)
  (test-gx-cmd3-texture-copy-fix)
  (say 0 "ctr_lle_wdt_mvd_csnd_firm_gx: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_wdt_mvd_csnd_firm_gx failed"))
