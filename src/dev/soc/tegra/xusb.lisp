;;;; xusb.lisp - Tegra X1's XUSB complex: the pad controller, the host's and the device's IPFS, PCI config and controller windows.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [T210TRM] 22 (the USB complex) and its register chapters 22.16.7-22.16.15, whose reset values and writable
;;;; bits are generated (gen/xusb.lisp, tools/isagen/t210gen.lisp): a register reads its reset value until written, and a write
;;;; changes only its writable bits; a register the TRM's tables leave out holds what is written. The windows, each
;;;; a block of the table:
;;;;
;;;;   0  XUSB_PADCTL        7009_F000h   the pads, their UPHY PLLs (22.16.7)
;;;;   1  host IPFS          7009_9000h   the host's AXI-FPCI bridge (22.16.8)
;;;;   2  host PCI config    7009_8000h   its config space, the firmware mailbox (E0h-F0h, 22.16.10) and the
;;;;                                       Falcon's CSB through a 512-byte page (below)
;;;;   3  host xHCI          7009_0000h   the xHCI registers (22.16.11), which the host's firmware provides
;;;;   4  device IPFS        700D_9000h   (22.16.13)
;;;;   5  device PCI config  700D_8000h   (22.16.14): its ID 0FADh:10DEh
;;;;   6  device controller  700D_0000h   (22.16.15)
;;;;
;;;; What a status bit says, where the TRM leaves it to the hardware:
;;;;
;;;;   * a UPHY PLL (P0 at 360h, S0 at 860h, 22.16.7.42-49, .116-123) locks as soon as it is enabled: CTL_1's
;;;;     LOCKDET_STATUS (15) follows ENABLE (3); a calibration is done as soon as it is asked: CTL_2's CAL_DONE
;;;;     (1) follows CAL_EN (0), CTL_8's RCAL_DONE (31) follows RCAL_EN (12). The driver's order (enable, wait
;;;;     for the bit, clear, wait for it clear) is [LINUXXUSBPHY]'s tegra210_pex_uphy_enable;
;;;;   * the device controller's endpoint changes complete at once ([LINUXXUDC]'s ep_reload, ep_pause,
;;;;     ep_halt: the order it waits in): EP_RELOAD (58h) reads 0, a bit of EP_HALT (50h) or EP_PAUSE (54h)
;;;;     changed sets its EP_STCHG (5Ch) bit;
;;;;   * an IPFS's CONFIGURATION (180h, 22.16.8.32 and 22.16.13.32) reads idle: INITIATOR_READ_IDLE (18),
;;;;     INITIATOR_WRITE_IDLE (17), TARGET_READ_IDLE (11), TARGET_WRITE_IDLE (10) and MSI_VEC_EMPTY (9) 1:
;;;;     nothing is outstanding on a bus no transfer crosses here.
;;;;
;;;; The host's Falcon and its firmware ([LINUXXHCITEGRA] tegra_xusb_load_firmware_rom): the CSB is reached
;;;; through the PCI config window, ARU_C11_CSBRANGE (41Ch) the page (an address's bits 31:9) and 800h-9FFh
;;;; the page's 512 bytes (csb_readl). The driver gives the firmware's place (MP_ILOAD_BASE_LO/HI, 101A04h,
;;;; 101A08h) and size (ILOAD_ATTR, 101A00h), asks the L2IMEM's load (L2IMEMOP_TRIG, 101A14h: its RESULT,
;;;; 101A18h, VLD (31) set at once), and starts the Falcon (FALCON_CPUCTL, 100h: STARTCPU (1)). The firmware
;;;; is not run: its start is answered in HLE, as the TSEC's and the GPU's Falcons are (the Falcon HLE notes,
;;;; src/sys/nx/README.md): CPUCTL reads 0 (neither HALTED (4) nor STOPPED (5): running) and the xHCI's
;;;; USBSTS (24h) drops CNR (11), the controller ready; the capability registers the firmware would set are
;;;; this model's (TXUSB-FIRMWARE-UP). The mailbox (E4h-F0h) is not answered yet: a message is said, once.

(in-package :dev.soc.tegra)

(defconstant +xusb-blocks+ 7)

(defstruct (tegra-xusb (:conc-name txusb-))
  (padctl (make-dev) :type dev)
  (hipfs (make-dev) :type dev)
  (hcfg (make-dev) :type dev)
  (xhci (make-dev) :type dev)
  (dipfs (make-dev) :type dev)
  (dcfg (make-dev) :type dev)
  (dctl (make-dev) :type dev)
  (csb (make-dev) :type dev)              ; the Falcon's CSB, by its address's bits 13:0
  ;; the writable bits of each block's registers, by word (0: the table names none: writable whole)
  (wm (make-array (* +xusb-blocks+ +dev-words+) :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF)
   :type (simple-array (unsigned-byte 32) (28672)))
  (fw 0 :type (unsigned-byte 8))          ; 1: the host's firmware started (HLE)
  (said 0 :type (unsigned-byte 32)))

(defun txusb-block (x b)
  (declare (type tegra-xusb x) (type u32 b))
  (cond ((= b 0) (txusb-padctl x)) ((= b 1) (txusb-hipfs x)) ((= b 2) (txusb-hcfg x)) ((= b 3) (txusb-xhci x))
        ((= b 4) (txusb-dipfs x)) ((= b 5) (txusb-dcfg x)) (t (txusb-dctl x))))

(defun txusb-reset (x)
  "every block's registers at their reset values ([T210TRM] 22.16, gen/xusb.lisp); the firmware stopped"
  (declare (type tegra-xusb x))
  (dotimes (b +xusb-blocks+) (dev-reset (txusb-block x b)))
  (dev-reset (txusb-csb x))
  (dotimes (i (* +xusb-blocks+ +dev-words+)) (setf (aref (txusb-wm x) i) #xFFFFFFFF))
  (dotimes (k +xusb-rows+)
      (let ((b (aref *xusb-regs* (* 4 k))) (off (aref *xusb-regs* (+ (* 4 k) 1))))
        (setf (dev-reg (txusb-block x b) off) (aref *xusb-regs* (+ (* 4 k) 2))
              (aref (txusb-wm x) (+ (* b +dev-words+) (logand (ash off -2) (- +dev-words+ 1))))
              (aref *xusb-regs* (+ (* 4 k) 3)))))
  ;; gen/xusb.lisp omits port arrays after port 0: copy port 0's PORTSC..PORTHLPMC template (#x420..#x42C)
  ;; to ports 1..8 ([XHCI] 5.4.8 PORTSC.PP=1; UNVERIFIED: Tegra-specific reset bits beyond port 0 assumed identical)
  (let ((xhci (txusb-xhci x)))
    (loop for p from 1 below 9 do
      (dotimes (r 4)
        (let ((src (+ #x420 (* 4 r))) (dst (+ #x420 (* 16 p) (* 4 r))))
          (setf (dev-reg xhci dst) (dev-reg xhci src)
                (aref (txusb-wm x) (+ (* 3 +dev-words+) (logand (ash dst -2) (- +dev-words+ 1))))
                (aref (txusb-wm x) (+ (* 3 +dev-words+) (logand (ash src -2) (- +dev-words+ 1)))))))))
  (setf (txusb-fw x) 0 (txusb-said x) 0)
  nil)

(defun txusb-csb-addr (x off)
  "the CSB address the PCI config window's byte OFF (800h-9FFh) reaches: the page ARU_C11_CSBRANGE (41Ch) names"
  (declare (type tegra-xusb x) (type u32 off))
  (logior (ash (logand (dev-reg (txusb-hcfg x) #x41C) #x7FFFFF) 9) (logand off #x1FF)))

(defun txusb-csb-read (x a)
  (declare (type tegra-xusb x) (type u32 a))
  (cond ((= a #x100) (if (= (txusb-fw x) 1) 0 (dev-reg (txusb-csb x) #x100)))   ; FALCON_CPUCTL: running
        (t (dev-reg (txusb-csb x) (logand a #x3FFF)))))

(defun txusb-firmware-up (x)
  "the host's firmware started (HLE): the xHCI ready, its capability registers as the firmware leaves them.
   CAPLENGTH 20h and HCIVERSION 100h, RTSOFF 800h and DBOFF C00h from where [T210TRM] 22.16.11 places the
   operational, runtime and doorbell registers; HCSPARAMS1's slots, interrupters and ports *(unverified: a
   model's choice)*: 32 slots, 1 interrupter (one IMAN at 820h), 9 ports"
  (declare (type tegra-xusb x))
  (let ((h (txusb-xhci x)))
    (setf (txusb-fw x) 1
          (dev-reg h #x00) #x01000020
          (dev-reg h #x04) (logior 32 (ash 1 8) (ash 9 24))
          (dev-reg h #x14) #xC00
          (dev-reg h #x18) #x800)
    (dev-clear-bits h #x24 #x800))
  (say 1 "tegra xusb: the host's Falcon started at boot vector " (hex (dev-reg (txusb-csb x) #x104) 8)
       ", firmware at " (hex (dev-reg (txusb-csb x) #x1A08) 8) (hex (dev-reg (txusb-csb x) #x1A04) 8)
       " size " (hex (dev-reg (txusb-csb x) #x1A00) 8) " (HLE: not run; the xHCI made ready)")
  nil)

(defun txusb-csb-write (x a v)
  (declare (type tegra-xusb x) (type u32 a v))
  (setf (dev-reg (txusb-csb x) (logand a #x3FFF)) v)
  (cond ((= a #x101A14) (setf (dev-reg (txusb-csb x) #x1A18) (logior #x80000000 v)))   ; L2IMEMOP_RESULT VLD
        ((and (= a #x100) (logbitp 1 v) (= (txusb-fw x) 0)) (txusb-firmware-up x)))
  nil)

(defun txusb-read (x b off)
  "the word at byte OFF of block B"
  (declare (type tegra-xusb x) (type u32 b off))
  (if (or (>= b +xusb-blocks+) (>= off #x4000))
      0
      (let ((v (dev-reg (txusb-block x b) off)))
        (cond ((and (= b 0) (or (= off #x360) (= off #x860)))
               (logior (logand v (lognot #x8000)) (ash (ldb (byte 1 3) v) 15)))
              ((and (= b 0) (or (= off #x364) (= off #x864)))
               (logior (logand v (lognot 2)) (ash (ldb (byte 1 0) v) 1)))
              ((and (= b 0) (or (= off #x37C) (= off #x87C)))
               (logior (logand v #x7FFFFFFF) (ash (ldb (byte 1 12) v) 31)))
              ((and (or (= b 1) (= b 4)) (= off #x180)) (logior v #x60E00))
              ((and (= b 2) (>= off #x800) (< off #xA00)) (txusb-csb-read x (txusb-csb-addr x off)))
              ((and (= b 6) (= off #x58)) 0)
              (t v)))))

(defun txusb-xhci-hcrst (x)
  "xHCI Host Controller Reset ([XHCI] 5.4.1): reset operational and runtime registers, clear HCRST, keep CNR ready if firmware is up"
  (declare (type tegra-xusb x))
  (let ((h (txusb-xhci x)))
    (loop for off from #x20 to #x58 by 4 do (setf (dev-reg h off) 0))
    (setf (dev-reg h #x24) (if (= (txusb-fw x) 1) 1 #x801)
          (dev-reg h #x28) 1)
    (loop for p from 0 below 9 do
      (setf (dev-reg h (+ #x420 (* 16 p))) #x200
            (dev-reg h (+ #x424 (* 16 p))) 0
            (dev-reg h (+ #x428 (* 16 p))) 0
            (dev-reg h (+ #x42C (* 16 p))) 0))
    (setf (dev-reg h #x820) 0 (dev-reg h #x824) #xFA0 (dev-reg h #x828) 0
          (dev-reg h #x830) 0 (dev-reg h #x834) 0 (dev-reg h #x838) 0 (dev-reg h #x83C) 0)
    (loop for off from #xC00 to #xC80 by 4 do (setf (dev-reg h off) 0)))
  nil)

(defun txusb-write (x b off v mask)
  "the lanes MASK selects of V to the word at byte OFF of block B: its writable bits"
  (declare (type tegra-xusb x) (type u32 b off v mask))
  (when (and (< b +xusb-blocks+) (< off #x4000))
    (let ((d (txusb-block x b)))
    (cond ((and (= b 2) (>= off #x800) (< off #xA00))
           (let ((a (txusb-csb-addr x off)))
             (txusb-csb-write x a (dev-merge (txusb-csb-read x a) v mask))))
          ;; the device controller's endpoints: a reload (EP_RELOAD, 58h) done at once; a halt or a pause
          ;; changed (EP_HALT 50h, EP_PAUSE 54h) sets the endpoint's EP_STCHG (5Ch) bit, which a 1 clears
          ((and (= b 6) (= off #x58)) nil)
          ((and (= b 6) (= off #x5C)) (dev-clear-bits d #x5C (logand v mask)))
          ((and (= b 6) (or (= off #x50) (= off #x54)))
           (let* ((old (dev-reg d off)) (new (dev-merge old v mask)))
             (setf (dev-reg d off) new)
             (dev-set-bits d #x5C (logxor old new))))
          ;; xHCI USBCMD (20h): HCRST (1) completes at once and clears itself; RS (0) controls USBSTS.HCH (0)
          ((and (= b 3) (= off #x20))
           (let* ((wm (logand mask (aref (txusb-wm x) (+ (* 3 +dev-words+) (ash #x20 -2)))))
                  (cmd (dev-merge (dev-reg d #x20) v wm)))
             (if (logbitp 1 cmd)
                 (txusb-xhci-hcrst x)
                 (progn
                   (setf (dev-reg d #x20) cmd)
                   (if (logbitp 0 cmd) (dev-clear-bits d #x24 1) (dev-set-bits d #x24 1))))))
          ;; xHCI USBSTS (24h): HSE (2), EINT (3), PCD (4), SRE (10) are RW1C
          ((and (= b 3) (= off #x24))
           (dev-clear-bits d #x24 (logand v mask #x41C)))
          ;; xHCI IMAN0 (820h): IP (0) is RW1C, IE (1) is RW ([XHCI] 5.5.2.1)
          ((and (= b 3) (= off #x820))
           (dev-clear-bits d #x820 (logand v mask 1))
           (let ((wm (logand mask (aref (txusb-wm x) (+ (* 3 +dev-words+) (ash #x820 -2))) (lognot 1))))
             (setf (dev-reg d #x820) (dev-merge (dev-reg d #x820) v wm))))
          ;; xHCI ERDP0 (838h): EHB (3) is RW1C ([XHCI] 5.5.2.3.3)
          ((and (= b 3) (= off #x838))
           (dev-clear-bits d #x838 (logand v mask 8))
           (let ((wm (logand mask (aref (txusb-wm x) (+ (* 3 +dev-words+) (ash #x838 -2))) (lognot 8))))
             (setf (dev-reg d #x838) (dev-merge (dev-reg d #x838) v wm))))
          ;; xHCI PORTSC (420h + 16*p, 0 <= p < 9): PED (1) and CSC..CEC (23:17) are RW1C ([XHCI] 5.4.8);
          ;; PR (4) and WPR (31) clear at once when no device is attached (CCS 0 = 0; UNVERIFIED)
          ((and (= b 3) (>= off #x420) (< off #x4B0) (= (logand off #xF) 0))
           (dev-clear-bits d off (logand v mask #x00FE0002))
           (let* ((wm (logand mask (aref (txusb-wm x) (+ (* 3 +dev-words+) (logand (ash off -2) (- +dev-words+ 1))))))
                  (cur (dev-reg d off))
                  (nxt (dev-merge cur v (logand wm (lognot #x00FE0002)))))
             (when (= (logand nxt 1) 0)
               (setq nxt (logand nxt (lognot #x80000010))))
             (setf (dev-reg d off) nxt)))
          (t
           (let ((wm (logand mask (aref (txusb-wm x) (+ (* b +dev-words+) (logand (ash off -2) (- +dev-words+ 1)))))))
             (setf (dev-reg d off) (dev-merge (dev-reg d off) v wm)))
           ;; ARU firmware mailbox (E4h CMD, E8h DATA_IN, ECh DATA_OUT, F0h OWNER): HLE answer when firmware is up
           ;; ([LINUXXHCITEGRA] tegra_xusb_mbox_handle; UNVERIFIED against live XUSB firmware)
           (when (and (= b 2) (= off #xE4))
             (let ((cmd-reg (dev-reg d #xE4)))
               (cond ((and (= (txusb-fw x) 1) (logbitp 30 cmd-reg))
                      (let* ((msg (dev-reg d #xE8))
                             (mcmd (ldb (byte 8 24) msg))
                             (mdata (ldb (byte 24 0) msg))
                             (ack (if (and (>= mcmd 1) (<= mcmd 12)) #x80 #x81)))
                        (setf (dev-reg d #xEC) (logior (ash ack 24) (if (= ack #x80) mdata 0))
                              (dev-reg d #xE4) (logior (logand cmd-reg (lognot (ash 1 30))) (ash 1 29))
                              (dev-reg d #xF0) 1)))
                     ((logbitp 29 (logand v mask))
                      (dev-clear-bits d #xE4 (ash 1 29)))
                     ((= (logand (txusb-said x) 1) 0)
                      (setf (txusb-said x) (logior (txusb-said x) 1))
                      (say 0 "tegra xusb: a message to the host's firmware, " (hex v 8) " (firmware not started: said once)")))))))))
  nil)
