;;;; adsp.lisp - the T210 APE (AMISC, AMC, ARAM, AGIC) and its Cortex-A9 ADSP (lle): reset, mailboxes,
;;;; semaphores, TSC, execution, WFI, and timers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-adsp
  (:use :cl :core :lib :dev :dev.irq.gic :isa.a32 :sys.nx.soc :sys.nx.adsp))
(in-package :test-nx-adsp)

(defun isa.a32:arm-bus-read8 (a) (declare (type u32 a)) (adsp-read-any a 1))
(defun isa.a32:arm-bus-read16 (a) (declare (type u32 a)) (adsp-read-any a 2))
(defun isa.a32:arm-bus-read32 (a) (declare (type u32 a)) (adsp-read-any a 4))
(defun isa.a32:arm-bus-read64 (a)
  (declare (type u32 a))
  (logior (adsp-read-any a 4) (ash (adsp-read-any (wrap 32 (+ a 4)) 4) 32)))
(defun isa.a32:arm-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (adsp-write-any a 1 v) nil)
(defun isa.a32:arm-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (adsp-write-any a 2 v) nil)
(defun isa.a32:arm-bus-write32 (a v) (declare (type u32 a v)) (adsp-write-any a 4 v) nil)
(defun isa.a32:arm-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (adsp-write-any a 4 (ldb (byte 32 0) v))
  (adsp-write-any (wrap 32 (+ a 4)) 4 (ldb (byte 32 32) v))
  nil)

(defconstant +all+ #xFFFFFFFF)
(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(soc-reset)

;; 1. Reset state: empty mailbox SPIs (36..39 -> IDs 68..71 -> GICD_ISPENDR2 bits 7:4), WFI clear, PL310 ID
(check "ape reset: mailbox empty SPIs raised in AGIC"
       (logand (gic-dist-read *agic* 0 0 #x208) #xFF) #xF0)
(check "ape reset: ADSP_STATUS not in WFI"
       (soc-read32 #x702EC014) #x80000000)
(check "adsp pl310: ID and cache type"
       (list (sys.nx.adsp::pl310-read #x00) (sys.nx.adsp::pl310-read #x04))
       '(#x410000C9 #x9E440440))

;; 2. Shared mailboxes + AGIC -> CCPLEX GIC SPI 102 (ID 134 -> GICD_ISPENDR4 bit 6)
(soc-write32 #x702F9000 3 +all+)                                 ; AGIC GICD_CTLR
(soc-write32 #x702F9108 #x01 +all+)                               ; enable AGIC ID 64 (mailbox 0 full)
(soc-write32 #x702F9840 #x01 +all+)                               ; target AGIC ID 64 -> CPU 0 (CCPLEX)
(soc-write32 #x702FA000 3 +all+)                                 ; AGIC CPU0 GICC_CTLR
(soc-write32 #x702FA004 #xF8 +all+)                               ; AGIC CPU0 GICC_PMR
(soc-write32 #x702EC058 #x80000001 +all+)                         ; MBOX0 TAG=1 (full)
(check "ape mailbox: TAG=1 sets full SPI and forwards AGIC -> CCPLEX SPI 102"
       (list (logand (gic-dist-read *agic* 0 0 #x208) #xFF)
             (logbitp 6 (gic-dist-read *gic* 0 0 #x210)))
       '(#xE1 t))
(soc-write32 #x702EC058 0 +all+)                                  ; clear MBOX0 TAG
(check "ape mailbox: TAG=0 restores empty SPI and clears CCPLEX SPI 102"
       (list (logand (gic-dist-read *agic* 0 0 #x208) #xFF)
             (logbitp 6 (gic-dist-read *gic* 0 0 #x210)))
       '(#xF0 nil))

;; 3. Arbitrated hardware semaphores + 56-bit TSC latch
(soc-write32 #x702EC02C 1 +all+)                                  ; CPU requests semaphore 0
(soc-write32 #x702EC038 1 +all+)                                  ; ADSP requests semaphore 0 (contended)
(check "ape sema: CPU owns sem 0, ADSP request queued"
       (list (soc-read32 #x702EC028) (soc-read32 #x702EC034) (soc-read32 #x702EC040))
       '(1 0 1))
(soc-write32 #x702EC030 1 +all+)                                  ; CPU releases semaphore 0
(check "ape sema: release passes ownership to waiting ADSP"
       (list (soc-read32 #x702EC028) (soc-read32 #x702EC034) (soc-read32 #x702EC040))
       '(0 1 0))

(soc-write32 #x700F0000 1 +all+)                                  ; SysCtr0 enable
(soc-advance 1000)                                                ; 19200 counts
(let ((hi (soc-read32 #x702EC048))
      (latched (logbitp 31 (soc-read32 #x702EC04C)))
      (lo (soc-read32 #x702EC048))
      (cleared (logbitp 31 (soc-read32 #x702EC04C))))
  (check "ape TSC: high-then-low latch sequence" (list hi latched lo cleared) '(0 t 19200 nil)))

;; 4. AMC EVP + ARAM aperture + ADSP A32 execution + WFI + CAR hold-in-reset
(soc-write32 #x702EF700 #xE59FF018 +all+)                         ; EVP reset: LDR PC, [PC, #0x18] -> 0x20
(soc-write32 #x702EF720 #x00401000 +all+)                         ; RESET_VEC -> ARAM 0x1000
(soc-write32 #x702EF028 #x00401000 +all+)                         ; APERTURE_BASE -> ARAM 0x1000
(soc-write32 #x702EF800 #xE3010234 +all+)                         ; MOVW R0, #0x1234
(soc-write32 #x702EF804 #xE34A0BCD +all+)                         ; MOVT R0, #0xABCD
(soc-write32 #x702EF808 #xE58F0010 +all+)                         ; STR  R0, [PC, #0x10] -> #x00401020
(soc-write32 #x702EF80C #xE320F003 +all+)                         ; WFI
(soc-write32 #x702EF810 #xEAFFFFFE +all+)                         ; B .

;; Release ADSP from CAR: hold RST_DEV_Y_SET bit 7 while stepping once, enable CLK_OUT_ENB_Y_SET bit 7, clear RST_DEV_Y_CLR
(soc-write32 #x600062A8 #x80 +all+)
(adsp-step)
(soc-write32 #x6000629C #x80 +all+)
(soc-write32 #x600062AC #x80 +all+)
(dotimes (i 5) (adsp-step))
(check "adsp exec: ARAM store via MOVW/MOVT/STR + WFI raises ADSP_STATUS and AGIC SPI 84"
       (list (soc-read32 #x702EF820)
             (arm-halted *adsp*)
             (soc-read32 #x702EC014)
             (logbitp 20 (gic-dist-read *agic* 0 0 #x20C)))
       '(#xABCD1234 1 #xC0000000 t))

;; Private timer tick while halted: triggers PPI 29 on ADSP GIC
(adsp-write-any #x00C00600 4 0)                                   ; counter = 0 (expires on first tick)
(adsp-write-any #x00C00608 4 5)                                   ; enable + IRQ enable
(adsp-step)                                                       ; tick -> status=1, lines raised next step
(sys.nx.adsp::adsp-lines)
(check "adsp ptmr: expires and asserts ADSP GIC PPI 29"
       (list (adsp-read-any #x00C0060C 4)
             (logbitp 29 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(1 t))

;; ADSP can read/write AMISC mailboxes (702C_0000h..702F_FFFFh); Private Watchdog triggers PPI 30
(adsp-write-any #x702EC058 4 #x80001234)
(adsp-write-any #x00C00620 4 0)                                   ; watchdog counter = 0
(adsp-write-any #x00C00628 4 5)                                   ; enable + IRQ enable
(adsp-step)
(sys.nx.adsp::adsp-lines)
(check "adsp AMISC mailbox + private watchdog PPI 30"
       (list (adsp-read-any #x702EC058 4)
             (adsp-read-any #x00C0062C 4)
             (logbitp 30 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(#x80001234 1 t))

;; Holding ADSP back in reset clears ADSP_STATUS WFI bit and AGIC SPI 84
(soc-write32 #x600062A8 #x80 +all+)
(adsp-step)
(check "adsp hold in reset: clears ADSP_STATUS WFI bit and AGIC SPI 84"
       (list (soc-read32 #x702EC014)
             (logbitp 20 (gic-dist-read *agic* 0 0 #x20C)))
       '(#x80000000 nil))

(adsp-power-reset)
(check "adsp-power-reset resets instruction count and watchdog status"
       (list *adsp-insns* (adsp-read-any #x00C0062C 4)) '(0 0))

;; 5. ARMv7-A short-descriptor MMU walk (sections, supersections, L2 4K/64K pages, TTBCR split, DACR/AP faults, AT/PAR)
(soc-reset)
(adsp-power-reset)
(let ((cp (arm-cp15 *adsp*))
      (l1-0 #x80100000)
      (l1-1 #x80104000)
      (l2   #x80108000))
  ;; Clear page tables
  (dotimes (i 4096)
    (dev-dma-write32 (+ l1-0 (* 4 i)) 0)
    (dev-dma-write32 (+ l1-1 (* 4 i)) 0))
  (dotimes (i 256)
    (dev-dma-write32 (+ l2 (* 4 i)) 0))
  ;; TTBR0 L1:
  ;;   VA 0x0000_0000..0x000F_FFFF -> Section PA 0x0000_0000 (EVP/AROM, domain 0, AP=011 full)
  ;;   VA 0x1000_0000..0x100F_FFFF -> Section PA 0x8020_0000 (domain 0, AP=011)
  ;;   VA 0x1010_0000..0x101F_FFFF -> Section PA 0x8030_0000 (domain 1, AP=011 - domain 1 will be no-access)
  ;;   VA 0x1020_0000..0x102F_FFFF -> Section PA 0x8040_0000 (domain 0, AP=101 priv RO)
  ;;   VA 0x2000_0000..0x200F_FFFF -> Page Table at L2 (domain 0)
  ;;     L2[0x01] (VA 0x2000_1000..0x2000_1FFF): 4 KiB Small Page -> PA 0x8021_0000 (AP=011)
  ;;     L2[0x10..0x1F] (VA 0x2001_0000..0x2001_FFFF): 64 KiB Large Page -> PA 0x8022_0000 (AP=011)
  ;;   VA 0x3000_0000..0x30FF_FFFF -> 16 MiB Supersection -> PA 0x8100_0000 (AP=011)
  (dev-dma-write32 (+ l1-0 (* 4 #x000)) (logior #x00000000 (ash 3 10) 2))
  (dev-dma-write32 (+ l1-0 (* 4 #x100)) (logior #x80200000 (ash 3 10) 2))
  (dev-dma-write32 (+ l1-0 (* 4 #x101)) (logior #x80300000 (ash 1 5) (ash 3 10) 2))
  (dev-dma-write32 (+ l1-0 (* 4 #x102)) (logior #x80400000 (ash 1 15) (ash 1 10) 2))
  (dev-dma-write32 (+ l1-0 (* 4 #x200)) (logior l2 1))
  (dev-dma-write32 (+ l2   (* 4 #x01))  (logior #x80210000 (ash 3 4) 2))
  (loop for k from #x10 below #x20 do
    (dev-dma-write32 (+ l2 (* 4 k)) (logior #x80220000 (ash 3 4) 1)))
  (loop for k from #x300 below #x310 do
    (dev-dma-write32 (+ l1-0 (* 4 k)) (logior #x81000000 (ash 1 18) (ash 3 10) 2)))
  ;; TTBR1 L1 (with TTBCR.N = 1, VAs >= 0x8000_0000 use TTBR1):
  ;;   VA 0x9000_0000 -> Section PA 0x8050_0000 (domain 0, AP=011)
  (dev-dma-write32 (+ l1-1 (* 4 #x900)) (logior #x80500000 (ash 3 10) 2))

  ;; Populate distinct sentinel words at each target PA
  (dev-dma-write32 #x80200040 #x11110001)
  (dev-dma-write32 #x80300040 #x22220002)
  (dev-dma-write32 #x80400040 #x33330003)
  (dev-dma-write32 #x80210040 #x44440004)
  (dev-dma-write32 #x8022ABCD #x55550005)
  (dev-dma-write32 #x81560040 #x66660006)
  (dev-dma-write32 #x80500040 #x77770007)

  ;; Configure CP15: TTBR0, TTBR1, TTBCR.N=1, DACR (domain 0=client, domain 1=no-access), SCTLR.M=1
  (setf (aref cp +cp15-ttbr0+) l1-0
        (aref cp +cp15-ttbr1+) l1-1
        (aref cp +cp15-ttbcr+) 1
        (aref cp +cp15-dacr+)  #x1
        (aref cp +cp15-control+) (logior (aref cp +cp15-control+) 1))

  (check "adsp mmu: section, 4K small page, 64K large page, supersection, TTBR1 split"
         (list (adsp-read-any #x10000040 4)
               (adsp-read-any #x20001040 4)
               (adsp-read-any #x2001ABCD 4)
               (adsp-read-any #x30560040 4)
               (adsp-read-any #x90000040 4))
         '(#x11110001 #x44440004 #x55550005 #x66660006 #x77770007))

  ;; Write through 4K Small Page VA and observe at PA
  (adsp-write-any #x20001080 4 #xCAFEBABE)
  (check "adsp mmu: write through 4K small page hits PA"
         (dev-dma-read32 #x80210080) #xCAFEBABE)

  ;; Fault checks: unmapped VA, domain fault, read-only write permission fault
  (check "adsp mmu: unmapped read sets DFSR=5 and DFAR"
         (list (adsp-read-any #x40000040 4) (aref cp +cp15-dfsr+) (aref cp +cp15-far+))
         '(0 5 #x40000040))
  (check "adsp mmu: domain no-access read sets DFSR=9 and DFAR"
         (list (adsp-read-any #x10100040 4) (aref cp +cp15-dfsr+) (aref cp +cp15-far+))
         '(0 9 #x10100040))
  (adsp-write-any #x10200040 4 #xDEADBEEF)
  (check "adsp mmu: write to priv-RO section sets DFSR=0x80D and keeps PA intact"
         (list (aref cp +cp15-dfsr+) (aref cp +cp15-far+) (dev-dma-read32 #x80400040))
         '(#x80D #x10200040 #x33330003))

  ;; CP15 AT (c7, c8, 0..1) populates PAR
  (arm-cp15-write *adsp* #x0780 #x20015000)
  (let ((par-ok (aref cp isa.a32::+cp15-par+)))
    (arm-cp15-write *adsp* #x0781 #x10200000)
    (check "adsp mmu: CP15 AT updates PAR for mapped and faulted VAs"
           (list par-ok (aref cp isa.a32::+cp15-par+))
           '(#x80225000 #x1B)))

  ;; Execute Cortex-A9 instructions from mapped VA 0x1000_0100 (PA 0x8020_0100) with MMU enabled
  (soc-write32 #x702EF700 #xE59FF018 +all+)
  (soc-write32 #x702EF720 #x10000100 +all+)                       ; RESET_VEC -> VA 0x1000_0100
  (dev-dma-write32 #x80200100 #xE30505AA)                          ; MOVW R0, #0x55AA
  (dev-dma-write32 #x80200104 #xE58F0004)                          ; STR R0, [PC, #4] -> VA 0x1000_0110
  (dev-dma-write32 #x80200108 #xE320F003)                          ; WFI
  (dev-dma-write32 #x8020010C #xEAFFFFFE)                          ; B .
  (setf (arm-pc *adsp*) 0 (arm-halted *adsp*) 0)
  (dotimes (i 4)
    (setq sys.nx.soc::*ape-master* 1)
    (arm-step *adsp*)
    (setq sys.nx.soc::*ape-master* 0))
  (check "adsp mmu: A9 executes instructions and stores via mapped VA"
         (list (dev-dma-read32 #x80200110) (arm-halted *adsp*))
         '(#x000055AA 1)))
