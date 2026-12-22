;;;; starlet.lisp - Starlet (ARM926EJ-S) CPU state, memory map, IRQ line, and IPC for Wii LLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded only in XSPE_MODE=lle (XSPE_DEVICES=ON, XSPE_A32_BUS=ON, XSPE_A32_MODELS=arm926ej).
;;;; XSPE_MODE=hle builds do not load this file and reference no ARM symbols.
;;;;
;;;; Starlet physical memory map (UNVERIFIED live):
;;;;   00000000-017FFFFF  MEM1 (24 MiB, shared with Broadway)
;;;;   0D000000-0D0FFFFF  Hollywood MMIO (shared mirror)
;;;;   0D400000-0D417FFF  Starlet internal SRAM (96 KiB)
;;;;   0D800000-0D8FFFFF  Hollywood MMIO (primary)
;;;;   10000000-13FFFFFF  MEM2 (64 MiB, shared with Broadway)
;;;;   FFFF0000-FFFF0FFF  boot0 ROM (4 KiB, read-only) while HW_BOOT0 bit 12 is clear
;;;;   FFFF0000-FFFF7FFF  Starlet internal SRAM mirror (32 KiB; HW_SRNPROT bit 5 selects low/high)

(in-package :sys.wii.lle)

(defconstant +starlet-sram-size+  #x18000)    ; 96 KiB internal SRAM
(defconstant +starlet-sram-base+  #x0D400000)
(defconstant +starlet-high-base+  #xFFFF0000)
(defconstant +starlet-hw-base+    #x0D800000)
(defconstant +starlet-hw-mirror+  #x0D000000)

(declaim (type arm *starlet*)
         (type (simple-array u8 (#x18000)) *starlet-sram*)
         (type u8 *starlet-fetch-pending* *starlet-ppc-was-reset*)
         (type u64 *starlet-insns* *starlet-unmapped*))

(defparameter *starlet* (make-arm))
(defparameter *starlet-sram* (make-array #x18000 :element-type 'u8 :initial-element 0))
(defparameter *starlet-fetch-pending* 0)
(defparameter *starlet-insns* 0)
(defparameter *starlet-unmapped* 0)
(defparameter *starlet-ppc-was-reset* 0)

(defun starlet-boot0-active-p ()
  "1 if HW_BOOT0 bit 12 (boot0 disable) is clear, else 0."
  (if (= (logand sys.gc::*hw-boot0* #x1000) 0) 1 0))

(defun starlet-be-p ()
  "1 if CP15 SCTLR bit 7 (B, big-endian) is set, else 0.
Note: isa.a32 cp15.lisp currently refuses guest MCR writes to B (returns :unpredictable)
and executes LE instructions only; this hook selects BE/LE bus data byte order."
  (if (/= (logand (aref (arm-cp15 *starlet*) +cp15-control+) #x80) 0)
      1
      0))

(defun starlet-bswap16 (v)
  (declare (type u16 v))
  (logior (ash (logand v #xFF) 8)
          (logand (ash v -8) #xFF)))

(defun starlet-bswap32 (v)
  (declare (type u32 v))
  (logior (ash (logand v #xFF) 24)
          (ash (logand (ash v -8) #xFF) 16)
          (ash (logand (ash v -16) #xFF) 8)
          (logand (ash v -24) #xFF)))

(defun starlet-high-sram-offset (addr)
  "Offset inside *STARLET-SRAM* for high mirror FFFF0000h-FFFF7FFFh (HW_SRNPROT bit 5, SRAM_MIRROR)."
  (declare (type u32 addr))
  (let ((off (logand addr #x7FFF)))
    (declare (type u32 off))
    (if (/= (logand sys.gc::*hw-srnprot* #x20) 0)
        off
        (+ #x10000 off))))

(defun starlet-mmio-p (addr)
  "1 if ADDR lies in Hollywood MMIO (0D000000h-0D0FFFFFh or 0D800000h-0D8FFFFFh)."
  (declare (type u32 addr))
  (if (or (and (>= addr #x0D000000) (< addr #x0D100000))
          (and (>= addr #x0D800000) (< addr #x0D900000)))
      1
      0))

(defun starlet-update-irqs ()
  "Drive Starlet ARM926EJ-S IRQ/FIQ lines from (HW_ARMIRQFLAG & HW_ARMIRQMASK/HW_ARMFIQMASK)."
  (setf (arm-irq-line *starlet*)
        (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::*hw-arm-irq-mask*) 0)
            1
            0)
        (arm-fiq-line *starlet*)
        (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::*hw-arm-fiq-mask*) 0)
            1
            0))
  nil)

(defun starlet-sram-read8 (off)
  (declare (type u32 off))
  (if (< off +starlet-sram-size+)
      (aref *starlet-sram* off)
      0))

(defun starlet-sram-write8 (off val)
  (declare (type u32 off) (type u8 val))
  (when (< off +starlet-sram-size+)
    (setf (aref *starlet-sram* off) val))
  nil)

(defun starlet-sram-read32 (off)
  "Read 32-bit word from Starlet internal SRAM at OFF (honors CP15 SCTLR.B)."
  (declare (type u32 off))
  (if (<= off (- +starlet-sram-size+ 4))
      (let ((w (logior (aref *starlet-sram* off)
                       (ash (aref *starlet-sram* (+ off 1)) 8)
                       (ash (aref *starlet-sram* (+ off 2)) 16)
                       (ash (aref *starlet-sram* (+ off 3)) 24))))
        (declare (type u32 w))
        (if (= (starlet-be-p) 1) (starlet-bswap32 w) w))
      0))

(defun starlet-sram-write32 (off val)
  "Write 32-bit word VAL to Starlet internal SRAM at OFF (honors CP15 SCTLR.B)."
  (declare (type u32 off val))
  (when (<= off (- +starlet-sram-size+ 4))
    (let ((w (if (= (starlet-be-p) 1) (starlet-bswap32 val) val)))
      (declare (type u32 w))
      (setf (aref *starlet-sram* off)       (logand w #xFF)
            (aref *starlet-sram* (+ off 1)) (logand (ash w -8) #xFF)
            (aref *starlet-sram* (+ off 2)) (logand (ash w -16) #xFF)
            (aref *starlet-sram* (+ off 3)) (logand (ash w -24) #xFF))))
  nil)

(defun starlet-boot0-read8 (off)
  (declare (type u32 off))
  (if (< off +starlet-boot0-size+)
      (aref *starlet-boot0* off)
      0))

(defun starlet-boot0-write32 (off val)
  "Write little-endian 32-bit word VAL into boot0 ROM image at OFF."
  (declare (type u32 off val))
  (when (<= off (- +starlet-boot0-size+ 4))
    (setf (aref *starlet-boot0* off)       (logand val #xFF)
          (aref *starlet-boot0* (+ off 1)) (logand (ash val -8) #xFF)
          (aref *starlet-boot0* (+ off 2)) (logand (ash val -16) #xFF)
          (aref *starlet-boot0* (+ off 3)) (logand (ash val -24) #xFF)))
  nil)

(defun starlet-load-boot0 (src len)
  "Copy up to 4 KiB from flat guest memory address SRC (length LEN) into boot0 ROM."
  (declare (type u32 src len))
  (let ((n (if (< len +starlet-boot0-size+) len +starlet-boot0-size+)))
    (declare (type u32 n))
    (dotimes (i n)
      (setf (aref *starlet-boot0* i) (mem-read 8 (wrap 32 (+ src i))))))
  nil)

(defun starlet-set-otp-word (idx val)
  "Write 32-bit word VAL into Hollywood OTP slot IDX (0..31)."
  (declare (type u32 idx val))
  (when (< idx 32)
    (setf (aref sys.gc::*hw-otp* idx) val))
  nil)

(defun starlet-set-seeprom-word (idx val)
  "Write 16-bit word VAL into Hollywood 93C56 SEEPROM slot IDX (0..127)."
  (declare (type u32 idx) (type u16 val))
  (sys.gc::hw-set-seeprom-word idx val)
  nil)

(defun starlet-nand-poke8 (page off val)
  "Write byte VAL into Hollywood NAND backing PAGE (mod 64) at byte offset OFF (0..2047)."
  (declare (type u32 page off) (type u8 val))
  (when (< off sys.gc::+hw-nand-page-size+)
    (setf (aref sys.gc::*hw-nand-data* (+ (ash (logand page 63) 11) off)) val))
  nil)

(defun starlet-sdhc-poke8 (ch off val)
  "Write byte VAL into Hollywood SDHC0/SDHC1 backing buffer at byte offset OFF (0..8191)."
  (declare (type u32 ch off) (type u8 val))
  (when (and (< ch 2) (< off sys.gc::+hw-sdhc-data-size+))
    (setf (aref sys.gc::*hw-sdhc-data*
                (+ (if (= ch 0) 0 sys.gc::+hw-sdhc-data-size+) off))
          val))
  nil)

;;; ---- SRAM-Capable Hollywood DMA Hooks (NAND / AES / SHA) --------------------------------

(defun starlet-sram-addr-p (pa)
  "true if PA points to Starlet internal SRAM (0D400000h-0D417FFFh or FFFF0000h-FFFF7FFFh mirror)."
  (declare (type u32 pa))
  (or (and (>= pa +starlet-sram-base+) (< pa (+ +starlet-sram-base+ +starlet-sram-size+)))
      (and (>= pa +starlet-high-base+) (< pa (+ +starlet-high-base+ #x8000)))))

(defun sys.gc::hw-dma-ram-p (pa)
  "true if PA points to MEM1, MEM2, or Starlet internal SRAM."
  (declare (type u32 pa))
  (or (sys.gc::mem1-p pa 8)
      (sys.gc::mem2-p pa 8)
      (starlet-sram-addr-p pa)))

(defun sys.gc::hw-dma-read8 (pa)
  "read 1 byte from MEM1, MEM2, or Starlet internal SRAM for Hollywood DMA engines."
  (declare (type u32 pa))
  (cond
    ((and (>= pa +starlet-sram-base+) (< pa (+ +starlet-sram-base+ +starlet-sram-size+)))
     (starlet-sram-read8 (- pa +starlet-sram-base+)))
    ((and (>= pa +starlet-high-base+) (< pa (+ +starlet-high-base+ #x8000)))
     (if (and (< pa (+ +starlet-high-base+ +starlet-boot0-size+))
              (= (starlet-boot0-active-p) 1))
         (starlet-boot0-read8 (- pa +starlet-high-base+))
         (starlet-sram-read8 (starlet-high-sram-offset pa))))
    (t (sys.gc::gc-read8 pa))))

(defun sys.gc::hw-dma-write8 (pa val)
  "write 1 byte VAL to MEM1, MEM2, or Starlet internal SRAM for Hollywood DMA engines."
  (declare (type u32 pa) (type u8 val))
  (cond
    ((and (>= pa +starlet-sram-base+) (< pa (+ +starlet-sram-base+ +starlet-sram-size+)))
     (starlet-sram-write8 (- pa +starlet-sram-base+) val))
    ((and (>= pa +starlet-high-base+) (< pa (+ +starlet-high-base+ #x8000)))
     (unless (and (< pa (+ +starlet-high-base+ +starlet-boot0-size+))
                  (= (starlet-boot0-active-p) 1))
       (starlet-sram-write8 (starlet-high-sram-offset pa) val)))
    (t (sys.gc::gc-write8 pa val)))
  nil)

(defun starlet-mmio-read32 (addr)
  (declare (type u32 addr))
  (sys.gc::hw-read32-raw (logand addr #xFFFFF)))

(defun starlet-reassert-level-irqs ()
  "Re-assert Hollywood level-sensitive IRQ bits in HW_ARMIRQFLAG while their sources remain active.
Delegates to sys.gc::hw-reassert-arm-level-irqs so Broadway and Starlet W1C paths stay symmetric.
UNVERIFIED against live Hollywood hardware."
  (sys.gc::hw-reassert-arm-level-irqs))

(defun starlet-mmio-write32 (addr val)
  "Starlet-side Hollywood MMIO write with bidirectional IPC control and ARM IRQ update."
  (declare (type u32 addr val))
  (let ((off (logand addr #xFFFFF)))
    (declare (type u32 off))
    (cond
      ((= off #x00C)
       ;; HW_IPC_ARMCTRL:
       ;;   bit 0 X1  (W1C by ARM) -> clears X1 in ARMCTRL/PPCCTRL
       ;;   bit 1 Y2  (W1S by ARM) -> sets Y2 in ARMCTRL/PPCCTRL; IRQs PPC if PPCCTRL.IY2 (bit 5)
       ;;   bit 2 Y1  (W1S by ARM) -> sets Y1 in ARMCTRL/PPCCTRL; IRQs PPC if PPCCTRL.IY1 (bit 4)
       ;;   bit 3 X2  (W1C by ARM) -> clears X2 in ARMCTRL/PPCCTRL
       ;;   bit 4 IY1 (R/W ARM IRQ enable on X1)
       ;;   bit 5 IY2 (R/W ARM IRQ enable on X2)
       (let* ((clr (logand val #x09))
              (set (logand val #x06))
              (arm-ctrl (logior (logandc2 (logand sys.gc::*ipc-armctrl* #x0F) clr)
                                set
                                (logand val #x30)))
              (ppc-ctrl (logior (logandc2 (logand sys.gc::*ipc-ppcctrl* #x0F) clr)
                                set
                                (logand sys.gc::*ipc-ppcctrl* #x30))))
         (declare (type u32 clr set arm-ctrl ppc-ctrl))
         (setq sys.gc::*ipc-armctrl* arm-ctrl
               sys.gc::*ipc-ppcctrl* ppc-ctrl)
         (when (or (and (/= (logand set #x04) 0) (/= (logand ppc-ctrl #x10) 0))
                   (and (/= (logand set #x02) 0) (/= (logand ppc-ctrl #x20) 0)))
           (setq sys.gc::*hw-ppc-irq-flag*
                 (logior sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-ipc+)))
         ;; UNVERIFIED live: level-assert HW_ARMIRQFLAG.IPC when IY1/IY2 is enabled while X1/X2 is latched.
         (when (or (and (/= (logand arm-ctrl #x01) 0) (/= (logand arm-ctrl #x10) 0))
                   (and (/= (logand arm-ctrl #x08) 0) (/= (logand arm-ctrl #x20) 0)))
           (setq sys.gc::*hw-arm-irq-flag*
                 (logior sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-ipc+)))
         (sys.gc::hw-update-irqs)
         (starlet-update-irqs)))
      ((= off #x038)
       (setq sys.gc::*hw-arm-irq-flag* (logandc2 sys.gc::*hw-arm-irq-flag* val))
       ;; UNVERIFIED live: re-assert level-sensitive Hollywood IRQs while their sources remain active.
       (starlet-reassert-level-irqs)
       (starlet-update-irqs))
      ((= off #x03C)
       (setq sys.gc::*hw-arm-irq-mask* val)
       (starlet-update-irqs))
      ((= off #x040)
       (setq sys.gc::*hw-arm-fiq-mask* val)
       (starlet-update-irqs))
      (t (sys.gc::hw-write32-raw off val)
         (starlet-update-irqs))))
  nil)

(defun starlet-mmio-write-subword (aligned mask shifted)
  "Write a subword (byte/halfword) to Hollywood MMIO without RMW-clobbering W1C/W1S/latch bits.
Pure W1C/W1S IRQ, GPIO, USB, SI, and SDHC flag/enable regs (#x030/#x038/#x0D0/#x0F0/#x6438/
#x40014/#x5000C/#x50010/#x50014/#x6000C/#x60010/#x60014/#x70030/#x80030) and write-only AES
KEY/IV FIFO push regs (#x2000C/#x20010) pass SHIFTED directly.
IPC control regs (#x004/#x00C) preserve R/W enable bits (#x30) outside MASK while
masking out W1C/W1S doorbell bits (#x0F) so sibling writes do not clear X1/X2 or re-fire Y1/Y2.
HW_OTP_CMD (#x1EC) and NAND/AES/SHA control regs (#x10000/#x20000/#x30000) mask out bit 31
from the RMW base so sibling writes do not spuriously re-latch OTP data or re-trigger EXEC.
EHCI USBCMD (#x40010) masks bit 1 (HCRESET) and OHCI HcCommandStatus (#x50008/#x60008)
masks bit 0 (HCR) from the RMW base so sibling writes do not spuriously reset the controller.
SDHC0/1 TRANSFER_MODE/COMMAND (#x7000C/#x8000C) updates TRANSFER_MODE (bits 15:0) in place
without re-executing COMMAND (bits 31:16); SDHC0/1 CLOCK_CTRL/TIMEOUT_CTRL/SW_RESET
(#x7002C/#x8002C) masks bits 26:24 (SW_RESET) from the RMW base.
DI DISR (#x6000) preserves R/W mask bits (#x2A) while masking out W1C/BRK bits (#x55);
DI DICVR (#x6004) preserves CVRINTMASK (#x02) while masking out RO/W1C bits;
DI DICR (#x601C) preserves DMA/RW (#x06) while masking out TSTART (bit 0).
SI SICOMCSR (#x6434) preserves R/W channel/length/mask bits (#x487F7F06) while masking out
TSTART (bit 0), RDSTINT/COMERR (bits 29:28), and TCINT (bit 31).
EXI CSR (#x6800/#x6814/#x6828) preserves per-channel R/W mask/config bits (#x27F5/#x07F5/#x03F5)
while masking out W1C status bits (#x080A) and RO EXT (bit 12);
EXI CR (#x680C/#x6820/#x6834) preserves DMA/RW/TLEN (#x3E) while masking out TSTART (bit 0).
AI AICR (#x6C00) preserves R/W config/mask bits (#x57) while masking out AIINT (bit 3) and
SCRESET (bit 5).
EHCI PORTSC (#x40054-#x40060) preserves non-W1C bits (#xFFFFFFD5) while masking out CSC/PEC/OCC (#x2A);
OHCI HcRhStatus (#x50050/#x60050) masks out OCIC/DRWE/CRWE (#x80028000);
OHCI HcRhPortStatus (#x50054/#x50058/#x60054/#x60058) masks out change bits 20:16 (#x001F0000).
UNVERIFIED against live Hollywood subword bus behavior."
  (declare (type u32 aligned mask shifted))
  (let ((off (logand aligned #xFFFFF)))
    (declare (type u32 off))
    (cond
      ((or (= off #x030) (= off #x038) (= off #x0D0) (= off #x0F0) (= off #x6438)
           (= off #x2000C) (= off #x20010)
           (= off #x40014)
           (= off #x5000C) (= off #x50010) (= off #x50014)
           (= off #x6000C) (= off #x60010) (= off #x60014)
           (= off #x70030) (= off #x80030))
       (starlet-mmio-write32 aligned shifted))
      ((or (= off #x004) (= off #x00C))
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x30)
                                       shifted))))
      ((or (= off #x1EC) (= off #x10000) (= off #x20000) (= off #x30000))
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x7FFFFFFF)
                                       shifted))))
      ((= off #x40010)
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #xFFFFFFFD)
                                       shifted))))
      ((or (= off #x50008) (= off #x60008))
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #xFFFFFFFE)
                                       shifted))))
      ((and (>= off #x40054) (<= off #x40060))
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #xFFFFFFD5)
                                       shifted))))
      ((or (= off #x50050) (= off #x60050))
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x7FFD7FFF)
                                       shifted))))
      ((or (= off #x50054) (= off #x50058) (= off #x60054) (= off #x60058))
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #xFFE0FFFF)
                                       shifted))))
      ((= off #x6000)
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x2A)
                                       shifted))))
      ((= off #x6004)
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x02)
                                       shifted))))
      ((= off #x601C)
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x06)
                                       shifted))))
      ((= off #x6434)
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x487F7F06)
                                       shifted))))
      ((= off #x6800)
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x27F5)
                                       shifted))))
      ((= off #x6814)
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x07F5)
                                       shifted))))
      ((= off #x6828)
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x03F5)
                                       shifted))))
      ((or (= off #x680C) (= off #x6820) (= off #x6834))
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x3E)
                                       shifted))))
      ((= off #x6C00)
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #x57)
                                       shifted))))
      ((or (= off #x7000C) (= off #x8000C))
       (let ((base (if (= off #x7000C) 0 16)))
         (declare (type u32 base))
         (if (= (logand mask #xFFFF0000) 0)
             ;; TRANSFER_MODE (bits 15:0) only: update in place without re-executing COMMAND.
             (setf (aref sys.gc::*hw-sdhc* (+ base 3))
                   (logior (logandc2 (aref sys.gc::*hw-sdhc* (+ base 3)) mask) shifted))
             (let ((cur (starlet-mmio-read32 aligned)))
               (declare (type u32 cur))
               (starlet-mmio-write32 aligned (logior (logandc2 cur mask) shifted))))))
      ((or (= off #x7002C) (= off #x8002C))
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned
                               (logior (logand (logandc2 cur mask) #xF8FFFFFF)
                                       shifted))))
      (t
       (let ((cur (starlet-mmio-read32 aligned)))
         (declare (type u32 cur))
         (starlet-mmio-write32 aligned (logior (logandc2 cur mask) shifted))))))
  nil)

(defun starlet-phys-read8 (addr)
  (declare (type u32 addr))
  (cond
    ((< addr +mem1-size+)
     (sys.gc::gc-read8 addr))
    ((and (>= addr +mem2-base+) (< addr (+ +mem2-base+ +mem2-size+)))
     (sys.gc::gc-read8 addr))
    ((and (>= addr +starlet-sram-base+) (< addr (+ +starlet-sram-base+ +starlet-sram-size+)))
     (starlet-sram-read8 (- addr +starlet-sram-base+)))
    ((and (>= addr +starlet-high-base+) (< addr (+ +starlet-high-base+ #x8000)))
     (if (and (< addr (+ +starlet-high-base+ +starlet-boot0-size+))
              (= (starlet-boot0-active-p) 1))
         (starlet-boot0-read8 (- addr +starlet-high-base+))
         (starlet-sram-read8 (starlet-high-sram-offset addr))))
    ((= (starlet-mmio-p addr) 1)
     (let ((shift (ash (logand addr 3) 3)))
       (declare (type u32 shift))
       (logand (ash (starlet-mmio-read32 (logand addr #xFFFFFFFC)) (- shift)) #xFF)))
    (t (setq *starlet-unmapped* (+ *starlet-unmapped* 1)) 0)))

(defun starlet-phys-write8 (addr val)
  (declare (type u32 addr) (type u8 val))
  (cond
    ((< addr +mem1-size+)
     (sys.gc::gc-write8 addr val))
    ((and (>= addr +mem2-base+) (< addr (+ +mem2-base+ +mem2-size+)))
     (sys.gc::gc-write8 addr val))
    ((and (>= addr +starlet-sram-base+) (< addr (+ +starlet-sram-base+ +starlet-sram-size+)))
     (starlet-sram-write8 (- addr +starlet-sram-base+) val))
    ((and (>= addr +starlet-high-base+) (< addr (+ +starlet-high-base+ #x8000)))
     (unless (and (< addr (+ +starlet-high-base+ +starlet-boot0-size+))
                  (= (starlet-boot0-active-p) 1))
       (starlet-sram-write8 (starlet-high-sram-offset addr) val)))
    ((= (starlet-mmio-p addr) 1)
     (let* ((aligned (logand addr #xFFFFFFFC))
            (shift (ash (logand addr 3) 3))
            (mask (logand (ash #xFF shift) #xFFFFFFFF))
            (shifted (ash (logand val #xFF) shift)))
       (declare (type u32 aligned shift mask shifted))
       (starlet-mmio-write-subword aligned mask shifted)))
    (t (setq *starlet-unmapped* (+ *starlet-unmapped* 1))))
  nil)

(defun starlet-phys-read16 (addr)
  (declare (type u32 addr))
  (let ((a (logand addr #xFFFFFFFE)))
    (declare (type u32 a))
    (cond
      ((or (<= a (- +mem1-size+ 2))
           (and (>= a +mem2-base+) (<= a (- (+ +mem2-base+ +mem2-size+) 2))))
       (let ((h (logior (sys.gc::gc-read8 a)
                        (ash (sys.gc::gc-read8 (wrap 32 (+ a 1))) 8))))
         (declare (type u16 h))
         (if (= (starlet-be-p) 1) (starlet-bswap16 h) h)))
      ((= (starlet-mmio-p a) 1)
       (let ((shift (ash (logand a 2) 3)))
         (declare (type u32 shift))
         (logand (ash (starlet-mmio-read32 (logand a #xFFFFFFFC)) (- shift)) #xFFFF)))
      ((and (>= a +starlet-sram-base+) (<= a (- (+ +starlet-sram-base+ +starlet-sram-size+) 2)))
       (let* ((o (- a +starlet-sram-base+))
              (h (logior (starlet-sram-read8 o)
                         (ash (starlet-sram-read8 (+ o 1)) 8))))
         (declare (type u32 o) (type u16 h))
         (if (= (starlet-be-p) 1) (starlet-bswap16 h) h)))
      ((and (>= a +starlet-high-base+) (<= a (- (+ +starlet-high-base+ #x8000) 2)))
       (let ((h (if (and (< a (+ +starlet-high-base+ +starlet-boot0-size+))
                         (= (starlet-boot0-active-p) 1))
                    (let ((o (- a +starlet-high-base+)))
                      (declare (type u32 o))
                      (logior (starlet-boot0-read8 o)
                              (ash (starlet-boot0-read8 (+ o 1)) 8)))
                    (let ((o (starlet-high-sram-offset a)))
                      (declare (type u32 o))
                      (logior (starlet-sram-read8 o)
                              (ash (starlet-sram-read8 (+ o 1)) 8))))))
         (declare (type u16 h))
         (if (= (starlet-be-p) 1) (starlet-bswap16 h) h)))
      (t (setq *starlet-unmapped* (+ *starlet-unmapped* 1)) 0))))

(defun starlet-phys-write16 (addr val)
  (declare (type u32 addr) (type u16 val))
  (let ((a (logand addr #xFFFFFFFE)))
    (declare (type u32 a))
    (cond
      ((or (<= a (- +mem1-size+ 2))
           (and (>= a +mem2-base+) (<= a (- (+ +mem2-base+ +mem2-size+) 2))))
       (let ((h (if (= (starlet-be-p) 1) (starlet-bswap16 val) val)))
         (declare (type u16 h))
         (sys.gc::gc-write8 a (logand h #xFF))
         (sys.gc::gc-write8 (wrap 32 (+ a 1)) (logand (ash h -8) #xFF))))
      ((= (starlet-mmio-p a) 1)
       (let* ((aligned (logand a #xFFFFFFFC))
              (shift (ash (logand a 2) 3))
              (mask (logand (ash #xFFFF shift) #xFFFFFFFF))
              (shifted (ash (logand val #xFFFF) shift)))
         (declare (type u32 aligned shift mask shifted))
         (starlet-mmio-write-subword aligned mask shifted)))
      ((and (>= a +starlet-sram-base+) (<= a (- (+ +starlet-sram-base+ +starlet-sram-size+) 2)))
       (let ((o (- a +starlet-sram-base+))
             (h (if (= (starlet-be-p) 1) (starlet-bswap16 val) val)))
         (declare (type u32 o) (type u16 h))
         (starlet-sram-write8 o (logand h #xFF))
         (starlet-sram-write8 (+ o 1) (logand (ash h -8) #xFF))))
      ((and (>= a +starlet-high-base+) (<= a (- (+ +starlet-high-base+ #x8000) 2)))
       (unless (and (< a (+ +starlet-high-base+ +starlet-boot0-size+))
                    (= (starlet-boot0-active-p) 1))
         (let ((o (starlet-high-sram-offset a))
               (h (if (= (starlet-be-p) 1) (starlet-bswap16 val) val)))
           (declare (type u32 o) (type u16 h))
           (starlet-sram-write8 o (logand h #xFF))
           (starlet-sram-write8 (+ o 1) (logand (ash h -8) #xFF)))))
      (t (setq *starlet-unmapped* (+ *starlet-unmapped* 1)))))
  nil)

(defun starlet-phys-read32 (addr)
  (declare (type u32 addr))
  (let ((a (logand addr #xFFFFFFFC)))
    (declare (type u32 a))
    (cond
      ((= (starlet-mmio-p a) 1)
       (starlet-mmio-read32 a))
      ((and (>= a +starlet-sram-base+) (<= a (- (+ +starlet-sram-base+ +starlet-sram-size+) 4)))
       (starlet-sram-read32 (- a +starlet-sram-base+)))
      ((and (>= a +starlet-high-base+) (<= a (- (+ +starlet-high-base+ #x8000) 4)))
       (if (and (< a (+ +starlet-high-base+ +starlet-boot0-size+))
                (= (starlet-boot0-active-p) 1))
           (let* ((o (- a +starlet-high-base+))
                  (w (logior (aref *starlet-boot0* o)
                             (ash (aref *starlet-boot0* (+ o 1)) 8)
                             (ash (aref *starlet-boot0* (+ o 2)) 16)
                             (ash (aref *starlet-boot0* (+ o 3)) 24))))
             (declare (type u32 o w))
             (if (= (starlet-be-p) 1) (starlet-bswap32 w) w))
           (starlet-sram-read32 (starlet-high-sram-offset a))))
      ((or (<= a (- +mem1-size+ 4))
           (and (>= a +mem2-base+) (<= a (- (+ +mem2-base+ +mem2-size+) 4))))
       (let ((w (logior (sys.gc::gc-read8 a)
                        (ash (sys.gc::gc-read8 (wrap 32 (+ a 1))) 8)
                        (ash (sys.gc::gc-read8 (wrap 32 (+ a 2))) 16)
                        (ash (sys.gc::gc-read8 (wrap 32 (+ a 3))) 24))))
         (declare (type u32 w))
         (if (= (starlet-be-p) 1) (starlet-bswap32 w) w)))
      (t (setq *starlet-unmapped* (+ *starlet-unmapped* 1)) 0))))

(defun starlet-phys-write32 (addr val)
  (declare (type u32 addr val))
  (let ((a (logand addr #xFFFFFFFC)))
    (declare (type u32 a))
    (cond
      ((= (starlet-mmio-p a) 1)
       (starlet-mmio-write32 a val))
      ((and (>= a +starlet-sram-base+) (<= a (- (+ +starlet-sram-base+ +starlet-sram-size+) 4)))
       (starlet-sram-write32 (- a +starlet-sram-base+) val))
      ((and (>= a +starlet-high-base+) (<= a (- (+ +starlet-high-base+ #x8000) 4)))
       (unless (and (< a (+ +starlet-high-base+ +starlet-boot0-size+))
                    (= (starlet-boot0-active-p) 1))
         (starlet-sram-write32 (starlet-high-sram-offset a) val)))
      ((or (<= a (- +mem1-size+ 4))
           (and (>= a +mem2-base+) (<= a (- (+ +mem2-base+ +mem2-size+) 4))))
       (let ((w (if (= (starlet-be-p) 1) (starlet-bswap32 val) val)))
         (declare (type u32 w))
         (sys.gc::gc-write8 a (logand w #xFF))
         (sys.gc::gc-write8 (wrap 32 (+ a 1)) (logand (ash w -8) #xFF))
         (sys.gc::gc-write8 (wrap 32 (+ a 2)) (logand (ash w -16) #xFF))
         (sys.gc::gc-write8 (wrap 32 (+ a 3)) (logand (ash w -24) #xFF))))
      (t (setq *starlet-unmapped* (+ *starlet-unmapped* 1)))))
  nil)

(defun starlet-read8 (addr)
  (declare (type u32 addr))
  (let ((pa (starlet-mmu-translate-access *starlet* *starlet-sram* addr 0 0)))
    (declare (type s64 pa))
    (if (< pa 0) 0 (starlet-phys-read8 (wrap 32 pa)))))

(defun starlet-write8 (addr val)
  (declare (type u32 addr) (type u8 val))
  (let ((pa (starlet-mmu-translate-access *starlet* *starlet-sram* addr 0 1)))
    (declare (type s64 pa))
    (when (>= pa 0)
      (starlet-phys-write8 (wrap 32 pa) val)))
  nil)

(defun starlet-read16 (addr)
  (declare (type u32 addr))
  (let ((fetch-p *starlet-fetch-pending*))
    (declare (type u8 fetch-p))
    (setq *starlet-fetch-pending* 0)
    (if (and (= fetch-p 0) (= (starlet-align-check *starlet* addr 2) 0))
        0
        (let ((pa (starlet-mmu-translate-access *starlet* *starlet-sram* addr fetch-p 0)))
          (declare (type s64 pa))
          (if (< pa 0)
              (if (= fetch-p 1) #x46C0 0)
              (starlet-phys-read16 (wrap 32 pa)))))))

(defun starlet-write16 (addr val)
  (declare (type u32 addr) (type u16 val))
  (when (= (starlet-align-check *starlet* addr 2) 1)
    (let ((pa (starlet-mmu-translate-access *starlet* *starlet-sram* addr 0 1)))
      (declare (type s64 pa))
      (when (>= pa 0)
        (starlet-phys-write16 (wrap 32 pa) val))))
  nil)

(defun starlet-read32 (addr)
  (declare (type u32 addr))
  (let ((fetch-p *starlet-fetch-pending*))
    (declare (type u8 fetch-p))
    (setq *starlet-fetch-pending* 0)
    (if (and (= fetch-p 0) (= (starlet-align-check *starlet* addr 4) 0))
        0
        (let ((pa (starlet-mmu-translate-access *starlet* *starlet-sram* addr fetch-p 0)))
          (declare (type s64 pa))
          (if (< pa 0)
              (if (= fetch-p 1) #xE1A00000 0)
              (starlet-phys-read32 (wrap 32 pa)))))))

(defun starlet-write32 (addr val)
  (declare (type u32 addr val))
  (when (= (starlet-align-check *starlet* addr 4) 1)
    (let ((pa (starlet-mmu-translate-access *starlet* *starlet-sram* addr 0 1)))
      (declare (type s64 pa))
      (when (>= pa 0)
        (starlet-phys-write32 (wrap 32 pa) val))))
  nil)

(defun starlet-reset ()
  "Reset Starlet ARM926EJ-S, clear internal SRAM/boot0, and start at high vector FFFF0000h."
  (dotimes (i +starlet-sram-size+)
    (setf (aref *starlet-sram* i) 0))
  (dotimes (i +starlet-boot0-size+)
    (setf (aref *starlet-boot0* i) 0))
  (arm-reset *starlet*)
  (dotimes (i (length (arm-cp15 *starlet*)))
    (setf (aref (arm-cp15 *starlet*) i) 0))
  (setf (arm-cpsr *starlet*) #xD3
        (arm-pc *starlet*) +starlet-high-base+
        (arm-npc *starlet*) (+ +starlet-high-base+ 4)
        (arm-halted *starlet*) 0
        (arm-vbase *starlet*) +starlet-high-base+
        (aref (arm-cp15 *starlet*) +cp15-control+) #x2000)
  (setq *starlet-insns* 0
        *starlet-unmapped* 0
        *starlet-ppc-was-reset* 0
        *starlet-mmu-faults* 0
        *starlet-fetch-pending* 0
        sys.gc::*starlet-ipc-lle* 0
        ;; UNVERIFIED live: clear HW_BOOT0 sticky bit 12 on Starlet reset so FFFF0000h re-exposes boot0 ROM.
        sys.gc::*hw-boot0* 0
        ;; UNVERIFIED live: clear Starlet ARM IRQ/FIQ flags and masks on reset so stale IRQs do not leak across IOS reload.
        sys.gc::*hw-arm-irq-flag* 0
        sys.gc::*hw-arm-irq-mask* 0
        sys.gc::*hw-arm-fiq-mask* 0
        sys.gc::*hw-iop-int-sts* 0)
  ;; UNVERIFIED live: disable HW_MEM_PROT (0D8B420Ah bit 0) on Starlet reset so IOS A protection does not leak into IOS B.
  (setf (aref sys.gc::*hw-mem-ddr* #x82)
        (logand (aref sys.gc::*hw-mem-ddr* #x82) #xFFFEFFFF))
  (starlet-tlb-flush)
  (starlet-update-irqs)
  nil)

(defun starlet-set-ipc-lle (on)
  "Enable (1) or disable (0) dual-CPU Hollywood IPC LLE mode (disables HLE IOS dispatch)."
  (declare (type u8 on))
  (setq sys.gc::*starlet-ipc-lle* on)
  nil)

(defun starlet-step (n)
  "Step Starlet (ARM926EJ-S) for N instructions (stalled WFI cycles do not increment *STARLET-INSNS*)."
  (declare (type u32 n))
  (dotimes (i n)
    (sys.gc::hw-check-alarm)
    (starlet-update-irqs)
    (let ((stalled (and (= (arm-halted *starlet*) 1)
                        (= (logior (arm-irq-line *starlet*) (arm-fiq-line *starlet*)) 0))))
      (setq *starlet-fetch-pending* 1)
      (arm-step-of arm926ej *starlet*)
      (setq *starlet-fetch-pending* 0)
      (when (/= (arm-exc *starlet*) 0)
        (arm-take-exception *starlet*))
      (unless stalled
        (setq *starlet-insns* (+ *starlet-insns* 1)))))
  nil)

(defun starlet-step-dual (ppc-steps arm-per-ppc)
  "Interleave Broadway and Starlet execution: PPC-STEPS Broadway steps, each followed by ARM-PER-PPC Starlet steps."
  (declare (type u32 ppc-steps arm-per-ppc))
  (let ((cpu sys.gc::*cpu*)
        (cpi sys.gc::*cpi*))
    (declare (type u32 cpi))
    (dotimes (i ppc-steps)
      (if (sys.gc::hw-ppc-in-reset-p)
          (setq *starlet-ppc-was-reset* 1
                sys.gc::*now* (+ sys.gc::*now* cpi))
          (progn
            (when (/= *starlet-ppc-was-reset* 0)
              (setq *starlet-ppc-was-reset* 0))
            (if (= (sys.gc::take-interrupt cpu) 0)
                (sys.gc::gc-step-one cpu cpi)
                (setq sys.gc::*now* (+ sys.gc::*now* cpi)))))
      (when (>= sys.gc::*now* sys.gc::*next-event*)
        (sys.gc::run-events))
      (starlet-step arm-per-ppc)))
  nil)

;;; ---- isa.a32 Bus Callbacks (XSPE_A32_BUS) ----------------------------------------------

(defun arm-bus-read8 (addr)
  (declare (type u32 addr))
  (starlet-read8 addr))

(defun arm-bus-read16 (addr)
  (declare (type u32 addr))
  (starlet-read16 addr))

(defun arm-bus-read32 (addr)
  (declare (type u32 addr))
  (starlet-read32 addr))

(defun arm-bus-read64 (addr)
  (declare (type u32 addr))
  (let* ((lo (starlet-read32 addr))
         (hi (if (= (arm-exc *starlet*) 0) (starlet-read32 (wrap 32 (+ addr 4))) 0)))
    (declare (type u32 lo hi))
    (logior lo (ash hi 32))))

(defun arm-bus-write8 (addr val)
  (declare (type u32 addr) (type u8 val))
  (starlet-write8 addr val)
  nil)

(defun arm-bus-write16 (addr val)
  (declare (type u32 addr) (type u16 val))
  (starlet-write16 addr val)
  nil)

(defun arm-bus-write32 (addr val)
  (declare (type u32 addr val))
  (starlet-write32 addr val)
  nil)

(defun arm-bus-write64 (addr val)
  (declare (type u32 addr) (type u64 val))
  (starlet-write32 addr (logand val #xFFFFFFFF))
  (when (= (arm-exc *starlet*) 0)
    (starlet-write32 (wrap 32 (+ addr 4)) (logand (ash val -32) #xFFFFFFFF)))
  nil)

(defun arm-cp15-written (c key v)
  (declare (type arm c) (type u32 key v))
  (cond
    ((= key #x0100) ; SCTLR: sync HIVECS (bit 13) vector base and flush TLB (UNVERIFIED live)
     (setf (arm-vbase c) (if (/= (logand v #x2000) 0) +starlet-high-base+ 0))
     (starlet-tlb-flush))
    ((or (= key #x0200) ; TTBR0
         (= key #x0300)) ; DACR
     (starlet-tlb-flush))
    ((or (= key #x0851) (= key #x0861) (= key #x0871)) ; c8, c5/c6/c7, 1: invalidate TLB entry by MVA (UNVERIFIED live)
     (starlet-tlb-flush-mva v))
    ((= key #x0D00) ; c13, c0, 0: FCSE PID; TLB entries are MVA-tagged so no flush is needed
     nil)
    ((= (logand key #x0F00) #x0800) ; c8, c5/c6/c7, 0 (and other c8 ops): invalidate entire TLB
     (starlet-tlb-flush)))
  nil)
