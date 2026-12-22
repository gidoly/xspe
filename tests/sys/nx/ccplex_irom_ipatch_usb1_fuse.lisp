;;;; ccplex_irom_ipatch_usb1_fuse.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying three uncovered Tegra X1 coldboot/security/USB1 paths from guest code:
;;;;   1. iROM (0010_0000h and 0000_0000h vector alias), IPATCH (6001_DC00h) live
;;;;      halfword patching (slots 0/1/2/11, IPATCH_SELECT 12-bit mask, disable
;;;;      restore, read-only write drop), and sticky-1 SB_CSR.PIROM_DISABLE
;;;;      (6000_C200h bit 4) lockout.
;;;;   2. USB1/USBD (7D00_0000h) coldboot RCM mode entry (USBCMD.RUN=1 while iROM
;;;;      is loaded), RST self-clear, USB_SUSP_CTRL bit 7 = ~bit 11, ENDPTSTAT RO,
;;;;      ENDPTPRIME/ENDPTFLUSH auto-clear, USBSTS W1C, and PORTSC1 mixed W1C/RW.
;;;;   3. FUSE_CTRL (7000_F800h) synchronous READ/WRITE OR-burn, FUSE_FUSEDATA RO,
;;;;      soc-sbk mirroring into SE key slot 14 and FUSE_PRIVATE_KEY0..3, and
;;;;      sticky-1 FUSE_PRIVATEKEYDISABLE (028h) masking 1A4h..1B4h to FFFFFFFFh.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+    #xFFFFFFFF)
(defconstant +car+    #x60006000)
(defconstant +flow+   #x60007000)
(defconstant +sb+     #x6000C000)
(defconstant +ipatch+ #x6001DC00)
(defconstant +pmc+    #x7000E400)
(defconstant +fuse+   #x7000F800)
(defconstant +usb1+   #x7D000000)
(defconstant +tzram+  #x7C010000)

;; DRAM layout (NS EL1h code, shared mailbox)
(defconstant +el1-code+ #x80010000)
(defconstant +shared+   #x80020000)
(defconstant +done-mark+ #xBEEF0085)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))

(defun irom-put32 (off v)
  (setf (aref sys.nx.soc::*soc-irom* off) (logand v #xFF)
        (aref sys.nx.soc::*soc-irom* (+ off 1)) (logand (ash v -8) #xFF)
        (aref sys.nx.soc::*soc-irom* (+ off 2)) (logand (ash v -16) #xFF)
        (aref sys.nx.soc::*soc-irom* (+ off 3)) (logand (ash v -24) #xFF)))

;; Minimal AArch64 encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))

(defconstant +insn-isb+  #xD5033FDF)
(defconstant +insn-eret+ #xD69F03E0)
(defconstant +insn-wfi+  #xD503207F)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32-mmio *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base off val)
  (emit-imm32 0 base)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-mmio-r32-save (base off slot)
  (emit-imm32 0 base)
  (emit (a64-ldrw 1 0 off))
  (emit (a64-strw 1 19 slot)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  (emit-imm32 0 #x80000000)         ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x00000401)         ; SCR_EL3.RW | SCR_EL3.NS
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x000003C5)         ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el1-main ()
  (emit-at +el1-code+ t)
  (emit-imm32 19 +shared+)

  ;; 1. iROM (0010_0000h + 0000_0000h alias), IPATCH (6001_DC00h), SB_CSR.PIROM_DISABLE
  (emit-mmio-r32-save #x00100000 #x000 #x04)         ; unpatched iROM +000h
  (emit-mmio-r32-save #x00100000 #x100 #x08)         ; unpatched iROM +100h
  (emit-mmio-r32-save #x00000000 #x000 #x0C)         ; vector alias +000h
  (emit-mmio-w32 +ipatch+ #x04 #x00801234)           ; slot 0: hw0=080h (+100h lo) = 1234h
  (emit-mmio-r32-save #x00100000 #x100 #x10)         ; disabled slot does not patch
  (emit-mmio-w32 +ipatch+ #x00 #x00000001)           ; enable slot 0
  (emit-mmio-r32-save #x00100000 #x100 #x14)         ; low halfword patched: AABB1234h
  (emit-mmio-w32 +ipatch+ #x30 #x00815678)           ; slot 11: hw1=081h (+100h hi) = 5678h
  (emit-mmio-w32 +ipatch+ #x08 #x0000DEAD)           ; slot 1: hw0=000h (alias lo) = DEADh
  (emit-mmio-w32 +ipatch+ #x0C #x8000BEEF)           ; slot 2: hw0=8000h (+10000h lo) = BEEFh
  (emit-mmio-w32 +ipatch+ #x00 #xFFFF0807)           ; upper bits masked to 12-bit 0807h
  (emit-mmio-r32-save +ipatch+ #x00 #x18)            ; readback 00000807h
  (emit-mmio-r32-save #x00100000 #x100 #x1C)         ; both halfwords patched: 56781234h
  (emit-mmio-r32-save #x00000000 #x000 #x20)         ; alias patched: 1122DEADh
  (emit-mmio-r32-save #x00110000 #x000 #x24)         ; upper 32 KiB patched: 5566BEEFh
  (emit-mmio-w32 #x00100000 #x000 #xDEADBEEF)        ; RO write dropped
  (emit-mmio-w32 +ipatch+ #x00 #x00000000)           ; disable all slots
  (emit-mmio-r32-save #x00100000 #x000 #x28)         ; still 11223344h
  (emit-mmio-r32-save #x00100000 #x100 #x2C)         ; restored AABBCCDDh
  (emit-mmio-r32-save #x00000000 #x000 #x30)         ; alias restored 11223344h
  (emit-mmio-w32 +sb+ #x200 #x00000010)               ; SB_CSR.PIROM_DISABLE = 1 (sticky-1)
  (emit-mmio-r32-save #x00100000 #x000 #x34)         ; iROM locked out -> 0
  (emit-mmio-r32-save #x00000000 #x000 #x38)         ; vector alias locked out -> 0
  (emit-mmio-w32 +sb+ #x200 #x00000000)               ; cannot clear sticky-1 bit 4
  (emit-mmio-r32-save +sb+ #x200 #x3C)               ; still 00000010h

  ;; 2. USB1/USBD (7D00_0000h) RCM entry & register semantics
  (emit-mmio-r32-save +usb1+ #x400 #x40)             ; USB_SUSP_CTRL bit 7 = ~bit 11 -> 80h
  (emit-mmio-w32 +usb1+ #x400 #x00000880)            ; set bit 11, ignore bit 7
  (emit-mmio-r32-save +usb1+ #x400 #x44)             ; bit 7 now 0 -> 800h
  (emit-mmio-w32 +usb1+ #x1B8 #x12345678)            ; ENDPTSTAT RO
  (emit-mmio-r32-save +usb1+ #x1B8 #x48)             ; still 0
  (emit-mmio-w32 +usb1+ #x1B0 #x000000FF)            ; ENDPTPRIME auto-clears
  (emit-mmio-w32 +usb1+ #x1B4 #x000000FF)            ; ENDPTFLUSH auto-clears
  (emit-mmio-r32-save +usb1+ #x1B0 #x4C)             ; 0
  (emit-mmio-r32-save +usb1+ #x1B4 #x50)             ; 0
  (emit-mmio-w32 +usb1+ #x140 #x00000003)            ; USBCMD RUN=1 | RST=1 -> RCM entered
  (emit-mmio-r32-save +usb1+ #x140 #x54)             ; RST self-cleared -> 1
  (emit-mmio-w32 +usb1+ #x144 #x00000011)            ; USBSTS W1C (55h -> 44h)
  (emit-mmio-r32-save +usb1+ #x144 #x58)             ; 44h
  (emit-mmio-w32 +usb1+ #x174 #x00000123)            ; PORTSC1 mixed RW/W1C (12Ah -> 09h)
  (emit-mmio-r32-save +usb1+ #x174 #x5C)             ; 09h

  ;; 3. FUSE_CTRL (7000_F800h) sync READ/WRITE & PRIVATEKEYDISABLE sticky-1
  (emit-mmio-r32-save +fuse+ #x000 #x60)             ; FUSECTRL STATE_IDLE = 00040000h
  (emit-mmio-w32 +fuse+ #x004 #x00000000)            ; FUSEADDR = 0 (word 100h)
  (emit-mmio-w32 +fuse+ #x000 #x00000001)            ; cmd = READ
  (emit-mmio-r32-save +fuse+ #x008 #x64)             ; FUSEDATA = 11223344h
  (emit-mmio-w32 +fuse+ #x008 #xDEADBEEF)            ; FUSEDATA RO drop
  (emit-mmio-r32-save +fuse+ #x008 #x68)             ; still 11223344h
  (emit-mmio-w32 +fuse+ #x00C #x00004400)            ; FUSEWDATA = 00004400h
  (emit-mmio-w32 +fuse+ #x000 #x00000002)            ; cmd = WRITE (OR-burn)
  (emit-mmio-w32 +fuse+ #x000 #x00000001)            ; cmd = READ back
  (emit-mmio-r32-save +fuse+ #x008 #x6C)             ; 11227744h
  (emit-mmio-r32-save +fuse+ #x1A4 #x70)             ; PRIVATE_KEY0 readable before lockout
  (emit-mmio-w32 +fuse+ #x028 #x00000001)            ; PRIVATEKEYDISABLE sticky-1
  (emit-mmio-w32 +fuse+ #x028 #x00000000)            ; cannot clear
  (emit-mmio-r32-save +fuse+ #x028 #x74)             ; still 1
  (emit-mmio-r32-save +fuse+ #x1A4 #x78)             ; masked -> FFFFFFFFh
  (emit-mmio-r32-save +fuse+ #x1B0 #x7C)             ; masked -> FFFFFFFFh

  ;; Completion marker + WFI
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 19 0))
  (emit +insn-wfi+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  ;; Seed synthetic iROM
  (setq sys.nx.soc::*soc-irom-loaded* 1)
  (irom-put32 #x00000 #x11223344)
  (irom-put32 #x00100 #xAABBCCDD)
  (irom-put32 #x10000 #x55667788)
  ;; Seed USB1 W1C status registers
  (setf (dev-reg sys.nx.soc::*usb1* #x144) #x00000055
        (dev-reg sys.nx.soc::*usb1* #x174) #x0000012A)
  ;; Seed FUSE word 0 (100h) and SBK words 8..11 -> soc-sbk mirrors into SE slot 14 and FUSE 1A4h..1B0h
  (setf (dev-reg sys.nx.soc::*fuse* #x100) #x11223344
        (aref sys.nx.soc::*tsec-keys* 8)  #xA1B2C3D4
        (aref sys.nx.soc::*tsec-keys* 9)  #xE5F60718
        (aref sys.nx.soc::*tsec-keys* 10) #x192A3B4C
        (aref sys.nx.soc::*tsec-keys* 11) #x5D6E7F80)
  (sys.nx.soc::soc-sbk)

  (emit-el3-stub)
  (emit-el1-main)

  ;; Power on CCPLEX Core 0 via PMC/FLOW/SB/CAR
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (dotimes (i 2000)
    (ccplex-step)
    (when (= (dev-dma-read32 +shared+) +done-mark+)
      (return)))

  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "iROM unpatched reads and vector alias"
         (list (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x0C)))
         '(#x11223344 #xAABBCCDD #x11223344))
  (check "IPATCH live halfword patching, 12-bit mask, and vector/upper-iROM alias"
         (list (dev-dma-read32 (+ +shared+ #x10))
               (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18))
               (dev-dma-read32 (+ +shared+ #x1C))
               (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24)))
         '(#xAABBCCDD #xAABB1234 #x00000807 #x56781234 #x1122DEAD #x5566BEEF))
  (check "iROM RO write drop and IPATCH disable restore"
         (list (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C))
               (dev-dma-read32 (+ +shared+ #x30)))
         '(#x11223344 #xAABBCCDD #x11223344))
  (check "SB_CSR.PIROM_DISABLE sticky-1 locks out iROM and vector alias"
         (list (dev-dma-read32 (+ +shared+ #x34))
               (dev-dma-read32 (+ +shared+ #x38))
               (dev-dma-read32 (+ +shared+ #x3C)))
         '(0 0 #x00000010))
  (check "USB1 USB_SUSP_CTRL bit 7, ENDPTSTAT RO, ENDPTPRIME/FLUSH auto-clear"
         (list (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 (+ +shared+ #x44))
               (dev-dma-read32 (+ +shared+ #x48))
               (dev-dma-read32 (+ +shared+ #x4C))
               (dev-dma-read32 (+ +shared+ #x50)))
         '(#x00000080 #x00000800 0 0 0))
  (check "USB1 coldboot RCM entry, USBCMD RST self-clear, USBSTS/PORTSC1 W1C"
         (list (dev-dma-read32 (+ +shared+ #x54))
               sys.nx.soc::*usb1-rcm-entered*
               (dev-dma-read32 (+ +shared+ #x58))
               (dev-dma-read32 (+ +shared+ #x5C)))
         '(#x00000001 1 #x00000044 #x00000009))
  (check "FUSE_CTRL sync READ/WRITE OR-burn and FUSEDATA RO"
         (list (dev-dma-read32 (+ +shared+ #x60))
               (dev-dma-read32 (+ +shared+ #x64))
               (dev-dma-read32 (+ +shared+ #x68))
               (dev-dma-read32 (+ +shared+ #x6C)))
         '(#x00040000 #x11223344 #x11223344 #x11227744))
  (check "soc-sbk SE slot 14 mirror and FUSE_PRIVATEKEYDISABLE sticky-1 lockout"
         (list (aref (dev.soc.tegra::tse-keys sys.nx.soc::*se*) (+ (* 16 14) 0))
               (aref (dev.soc.tegra::tse-keys sys.nx.soc::*se*) (+ (* 16 14) 3))
               (dev-dma-read32 (+ +shared+ #x70))
               (dev-dma-read32 (+ +shared+ #x74))
               (dev-dma-read32 (+ +shared+ #x78))
               (dev-dma-read32 (+ +shared+ #x7C)))
         '(#xA1B2C3D4 #x5D6E7F80 #xA1B2C3D4 1 #xFFFFFFFF #xFFFFFFFF))
  (check "unmapped MMIO count" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_irom_ipatch_usb1_fuse: all passed~%"))

(run-test)
