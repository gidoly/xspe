;;;; holly.lisp - Holly System Bus ASIC (005F6800h-005F7FFFh): IRQs, Ch2/Sort/PVR/G1/G2/Maple DMAs and FIFOs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [KOS-PVR], [MAME-PVR2], and *(unverified: from [WASHDC])*:
;;;;   - 005F6800h..005F68FFh: Ch2 DMA, Sort-DMA, LMMODE0/1, SB_FFST, SB_SBRESET, SB_SBREV, SB_RBSPLT
;;;;   - 005F6900h..005F6954h: SB_ISTNRM (bits 30/31 reflect ISTEXT/ISTERR), SB_ISTEXT, SB_ISTERR,
;;;;     SB_IML2/4/6 masks, and DMA interrupt-trigger masks SB_PDTNRM/PDTEXT/G2DTNRM/G2DTEXT
;;;;   - 005F6C00h..005F6CFFh: Maple Bus DMA and status/protection registers
;;;;   - 005F7400h..005F74FFh: G1 Bus (GD-ROM / ROM / Flash timing, SB_G1GDAPRO, SB_GDUNLOCK, SB_GDSTARD/LEND)
;;;;   - 005F7800h..005F78FFh: G2 Bus 4-channel DMA (AD/AICA, E1/Ext1, E2/Ext2, DD/Dev), SB_G2ID, SB_G2APRO
;;;;   - 005F7C00h..005F7CFFh: PVR-DMA (RAM <-> VRAM) and status/protection registers.

(in-package :sys.dreamcast)

;;; ---------------------------------------------------------------------------
;;; 1. Interrupt status bits (SB_ISTNRM / SB_ISTEXT / SB_ISTERR) [KOS-PVR] [MAME-PVR2]
;;; ---------------------------------------------------------------------------

;; SB_ISTNRM (0x005F6900)
(defconstant +ist-render-done-vd+  #x00000001) ; bit 0:  End of video render
(defconstant +ist-render-done-isp+ #x00000002) ; bit 1:  End of ISP render
(defconstant +ist-render-done+     #x00000004) ; bit 2:  End of TSP render
(defconstant +ist-vblank-in+       #x00000008) ; bit 3:  VBlank-in
(defconstant +ist-vblank-out+      #x00000010) ; bit 4:  VBlank-out
(defconstant +ist-hblank-in+       #x00000020) ; bit 5:  HBlank-in
(defconstant +ist-yuv-done+        #x00000040) ; bit 6:  End of YUV transfer
(defconstant +ist-opaque+          #x00000080) ; bit 7:  End of Opaque list
(defconstant +ist-opaquemod+       #x00000100) ; bit 8:  End of Opaque Modifier list
(defconstant +ist-trans+           #x00000200) ; bit 9:  End of Translucent list
(defconstant +ist-transmod+        #x00000400) ; bit 10: End of Translucent Modifier list
(defconstant +ist-pvr-dma+         #x00000800) ; bit 11: End of PVR-DMA
(defconstant +ist-maple-dma+       #x00001000) ; bit 12: End of Maple DMA
(defconstant +ist-maple-vbl+       #x00002000) ; bit 13: Maple VBlank overrun
(defconstant +ist-gdrom-dma+       #x00004000) ; bit 14: End of GD-ROM G1 DMA
(defconstant +ist-spu-dma+         #x00008000) ; bit 15: End of AICA G2 DMA
(defconstant +ist-ext1-dma+        #x00010000) ; bit 16: End of Ext1 G2 DMA
(defconstant +ist-ext2-dma+        #x00020000) ; bit 17: End of Ext2 G2 DMA
(defconstant +ist-dev-dma+         #x00040000) ; bit 18: End of Dev G2 DMA
(defconstant +ist-ch2-dma+         #x00080000) ; bit 19: End of Ch2 DMA
(defconstant +ist-sort-dma+        #x00100000) ; bit 20: End of Sort-DMA
(defconstant +ist-punchthru+       #x00200000) ; bit 21: End of Punch-Through list

;; SB_ISTEXT (0x005F6904)
(defconstant +ist-ext-gdrom+       #x00000001) ; bit 0: GD-ROM drive IRQ
(defconstant +ist-ext-spu+         #x00000002) ; bit 1: AICA sound IRQ
(defconstant +ist-ext-modem+       #x00000004) ; bit 2: Modem IRQ
(defconstant +ist-ext-ext+         #x00000008) ; bit 3: External expansion IRQ

;; SB_ISTERR (0x005F6908) *(unverified: from [WASHDC])* [KOS-PVR]
(defconstant +ist-err-isp-cache+   #x00000001) ; bit 0:  ISP out of cache
(defconstant +ist-err-hazard+      #x00000002) ; bit 1:  Render hazard
(defconstant +ist-err-isp-limit+   #x00000004) ; bit 2:  TA ISP/TSP parameter overflow
(defconstant +ist-err-opb-limit+   #x00000008) ; bit 3:  TA OPB overflow
(defconstant +ist-err-ta-fifo+     #x00000010) ; bit 4:  TA FIFO overflow
(defconstant +ist-err-ta-input+    #x00000020) ; bit 5:  TA illegal parameter
(defconstant +ist-err-maple-addr+  #x00001000) ; bit 12: Maple DMA illegal address
(defconstant +ist-err-gdrom-addr+  #x00002000) ; bit 13: GD-ROM DMA illegal address
(defconstant +ist-err-gdrom-over+  #x00004000) ; bit 14: GD-ROM DMA overrun
(defconstant +ist-err-g2-addr+     #x00008000) ; bit 15: G2 DMA illegal address
(defconstant +ist-err-pvr-addr+    #x00100000) ; bit 20: PVR DMA illegal address

;;; ---------------------------------------------------------------------------
;;; 2. Forward notinline stubs for subsystem entry points
;;; ---------------------------------------------------------------------------

(declaim (notinline ta-fifo-write32 ta-yuv-write32 maple-dma-start gdrom-dma-start))

(defun ta-fifo-write32 (pa v)
  (declare (type u32 pa v) (ignore pa v))
  nil)

(defun ta-yuv-write32 (pa v)
  (declare (type u32 pa v) (ignore pa v))
  nil)

(defun maple-dma-start ()
  nil)

(defun gdrom-dma-start ()
  nil)

;;; ---------------------------------------------------------------------------
;;; 3. Macro for G2 4-channel DMA register blocks (avoiding repetitive MMIO boilerplate)
;;; ---------------------------------------------------------------------------

(defmacro def-g2-dma-regs (prefix base ch)
  (let ((stag  (intern (format nil "~ASTAG"  prefix) :sys.dreamcast))
        (star  (intern (format nil "~ASTAR"  prefix) :sys.dreamcast))
        (len   (intern (format nil "~ALEN"   prefix) :sys.dreamcast))
        (dir   (intern (format nil "~ADIR"   prefix) :sys.dreamcast))
        (tsel  (intern (format nil "~ATSEL"  prefix) :sys.dreamcast))
        (en    (intern (format nil "~AEN"    prefix) :sys.dreamcast))
        (start (intern (format nil "~A-START" prefix) :sys.dreamcast))
        (susp  (intern (format nil "~ASUSP"  prefix) :sys.dreamcast))
        (stagd (intern (format nil "~ASTAGD" prefix) :sys.dreamcast))
        (stard (intern (format nil "~ASTARD" prefix) :sys.dreamcast))
        (lend  (intern (format nil "~ALEND"  prefix) :sys.dreamcast))
        (dbase (+ #x18C0 (* ch #x10))))
    `(progn
       (defdevreg sb ,stag  ,(+ base #x00))
       (defdevreg sb ,star  ,(+ base #x04))
       (defdevreg sb ,len   ,(+ base #x08))
       (defdevreg sb ,dir   ,(+ base #x0C) :keep 1)
       (defdevreg sb ,tsel  ,(+ base #x10) :keep 7)
       (defdevreg sb ,en    ,(+ base #x14) :keep 1)
       (defdevreg sb ,start ,(+ base #x18) :access :wo :keep 0
         :write ((when (logbitp 0 v) (holly-g2-dma ,ch))))
       (defdevreg sb ,susp  ,(+ base #x1C) :keep 1)
       (defdevreg sb ,stagd ,(+ dbase #x00) :access :ro :place (aref *sb-g2-stagd* ,ch))
       (defdevreg sb ,stard ,(+ dbase #x04) :access :ro :place (aref *sb-g2-stard* ,ch))
       (defdevreg sb ,lend  ,(+ dbase #x08) :access :ro :place (aref *sb-g2-lend*  ,ch)))))

;;; ---------------------------------------------------------------------------
;;; 4. Holly system-bus registers, 005F6800h-005F7FFFh (offsets from 005F6000h)
;;; ---------------------------------------------------------------------------

(declaim (type u32 *sb-c2dst* *sb-gdst* *sb-gdstard* *sb-gdlend*
                   *sb-pdstapd* *sb-pdstard* *sb-pdlend*
                   *sb-mtxdad* *sb-mrxdad* *sb-gd-unlocked*)
         (type (simple-array u32 (4)) *sb-g2-stagd* *sb-g2-stard* *sb-g2-lend*))
(defparameter *sb-c2dst* 0)
(defparameter *sb-gdst* 0)
(defparameter *sb-gdstard* 0)
(defparameter *sb-gdlend* 0)
(defparameter *sb-pdstapd* 0)
(defparameter *sb-pdstard* 0)
(defparameter *sb-pdlend* 0)
(defparameter *sb-mtxdad* 0)
(defparameter *sb-mrxdad* 0)
(defparameter *sb-gd-unlocked* 0)
(defparameter *sb-g2-stagd* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *sb-g2-stard* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *sb-g2-lend*  (make-array 4 :element-type 'u32 :initial-element 0))

(defdevice sb :size #x2000)

;; ---- Ch2 DMA, Sort-DMA, System Control (0x005F6800..0x005F68FF) ----
(defdevreg sb c2dstat   #x0800)
(defdevreg sb c2dlen    #x0804)
(defdevreg sb c2d-start #x0808 :access :wo :keep 0 :write ((when (logbitp 0 v) (holly-ch2-dma))))
;; Sort-DMA *(unverified: from [WASHDC])*
(defdevreg sb sdstaw    #x0810)
(defdevreg sb sdbaaw    #x0814)
(defdevreg sb sdwlt     #x0818 :keep 1)
(defdevreg sb sdlas     #x081C :keep 1)
(defdevreg sb sdst      #x0820 :access :wo :keep 0 :write ((when (logbitp 0 v) (holly-sort-dma))))
(defdevreg sb dbreqm    #x0840 :keep 1)
(defdevreg sb bavlwc    #x0844 :keep #x1F)
(defdevreg sb c2dpryc   #x0848 :keep #xF)
(defdevreg sb c2dmaxl   #x084C :keep 3)
(defdevreg sb lmmode0   #x0884 :keep 1)
(defdevreg sb lmmode1   #x0888 :keep 1)
;; SB_FFST: FIFO status (bits 0=AICA, 4=Ext, 5=SH4; 0 = all FIFOs empty/ready) *(unverified: from [WASHDC])*
(defdevreg sb ffst      #x088C :access :ro :read 0)
(defdevreg sb sbreset   #x0890 :access :wo :keep 0)
(defdevreg sb revision  #x089C :access :ro :read (machine-model-value dreamcast :sb-rev))
(defdevreg sb rbsplt    #x08A0 :keep #x80000000)

;; ---- Interrupt Controller (0x005F6900..0x005F6954) [KOS-PVR] [MAME-PVR2] ----
;; Reading SB_ISTNRM reflects SB_ISTEXT != 0 in bit 30 and SB_ISTERR != 0 in bit 31
(defdevreg sb istnrm  #x0900
  :fields ((pending 0 30 :w1c)
           (ext-any 30 1 :is (if (/= *sb-istext* 0) 1 0))
           (err-any 31 1 :is (if (/= *sb-isterr* 0) 1 0)))
  :write ((holly-update-irqs)))
(defdevreg sb istext  #x0904 :access :ro)
(defdevreg sb isterr  #x0908 :fields ((pending 0 32 :w1c)) :write ((holly-update-irqs)))
(defdevreg sb iml2nrm #x0910 :write ((holly-update-irqs)))
(defdevreg sb iml2ext #x0914 :write ((holly-update-irqs)))
(defdevreg sb iml2err #x0918 :write ((holly-update-irqs)))
(defdevreg sb iml4nrm #x0920 :write ((holly-update-irqs)))
(defdevreg sb iml4ext #x0924 :write ((holly-update-irqs)))
(defdevreg sb iml4err #x0928 :write ((holly-update-irqs)))
(defdevreg sb iml6nrm #x0930 :write ((holly-update-irqs)))
(defdevreg sb iml6ext #x0934 :write ((holly-update-irqs)))
(defdevreg sb iml6err #x0938 :write ((holly-update-irqs)))
;; Interrupt-driven DMA trigger masks *(unverified: from [WASHDC])*
(defdevreg sb pdtnrm  #x0940)
(defdevreg sb pdtext  #x0944)
(defdevreg sb g2dtnrm #x0950)
(defdevreg sb g2dtext #x0954)

;; ---- Maple Bus System Registers (0x005F6C00..0x005F6CFF) ----
(defdevreg sb mdstar  #x0C04)
(defdevreg sb mdtsel  #x0C10 :keep 1)
(defdevreg sb mden    #x0C14 :keep 1)
(defdevreg sb mdst    #x0C18 :access :ro :write ((when (logbitp 0 v) (maple-dma-start))))
(defdevreg sb msys    #x0C80 :reset #xC3500000)
(defdevreg sb mst     #x0C84 :access :ro :read 0)
(defdevreg sb mshtcl  #x0C88 :access :wo :keep 0)
(defdevreg sb mdapro  #x0C8C :reset #x00007F00)
(defdevreg sb mmsel   #x0CE8 :keep 1)
(defdevreg sb mtxdad  #x0CF4 :access :ro :place *sb-mtxdad*)
(defdevreg sb mrxdad  #x0CF8 :access :ro :place *sb-mrxdad*)
(defdevreg sb mrxdbd  #x0CFC :access :ro :read 0)

;; ---- G1 Bus / GD-ROM / BIOS / Flash Registers (0x005F7400..0x005F74FF) ----
(defdevreg sb gdstar  #x1404)
(defdevreg sb gdlen   #x1408)
(defdevreg sb gddir   #x140C :keep 1)
(defdevreg sb gden    #x1414 :keep 1)
(defdevreg sb gd-start #x1418 :access :wo :keep 0 :write ((when (logbitp 0 v) (gdrom-dma-start))))
(defdevreg sb g1rrc   #x1480 :keep #xFFFF)
(defdevreg sb g1rwc   #x1484 :keep #xFFFF)
(defdevreg sb g1frc   #x1488 :keep #xFFFF)
(defdevreg sb g1fwc   #x148C :keep #xFFFF)
(defdevreg sb g1crc   #x1490 :keep #xFFFF)
(defdevreg sb g1cwc   #x1494 :keep #xFFFF)
(defdevreg sb g1gdrc  #x14A0 :keep #xFFFF)
(defdevreg sb g1gdwc  #x14A4 :keep #xFFFF)
(defdevreg sb g1sysm  #x14B0 :access :ro :read 0)
(defdevreg sb g1crdyc #x14B4 :keep #xFF)
(defdevreg sb g1gdapro #x14B8 :reset #x00007F00)
;; Dreamcast Boot ROM / KOS GD-ROM security unlock write (0x005F74E4)
(defdevreg sb gdunlock #x14E4 :access :wo :keep 0 :write ((setq *sb-gd-unlocked* v)))
(defdevreg sb gdstard #x14F4 :access :ro :place *sb-gdstard*)
(defdevreg sb gdlend  #x14F8 :access :ro :place *sb-gdlend*)

;; ---- G2 Bus 4-Channel DMA (AICA, Ext1, Ext2, Dev) & Control (0x005F7800..0x005F78FF) ----
(def-g2-dma-regs ad #x1800 0)
(def-g2-dma-regs e1 #x1820 1)
(def-g2-dma-regs e2 #x1840 2)
(def-g2-dma-regs dd #x1860 3)
(defdevreg sb g2-revision #x1880 :access :ro :read #x00000012)
(defdevreg sb g2dsto  #x1890)
(defdevreg sb g2trto  #x1894)
(defdevreg sb g2mdmto #x1898 :keep #xFFFF)
(defdevreg sb g2mdmw  #x189C :keep #xFFFF)
(defdevreg sb g2apro  #x18BC :reset #x00007F00)
(defdevreg sb g2dstat #x18FC :access :ro :read 0)

;; ---- PVR-DMA Registers (0x005F7C00..0x005F7CFF) [MAME-PVR2] ----
(defdevreg sb pdstap   #x1C00)
(defdevreg sb pdstar   #x1C04)
(defdevreg sb pdlen    #x1C08)
(defdevreg sb pddir    #x1C0C :keep 1)
(defdevreg sb pdtsel   #x1C10 :keep 1)
(defdevreg sb pden     #x1C14 :keep 1)
(defdevreg sb pd-start #x1C18 :access :wo :keep 0 :write ((when (logbitp 0 v) (holly-pvr-dma))))
(defdevreg sb pdapro   #x1C80 :reset #x00007F00)
(defdevreg sb pdstapd  #x1CF0 :access :ro :place *sb-pdstapd*)
(defdevreg sb pdstard  #x1CF4 :access :ro :place *sb-pdstard*)
(defdevreg sb pdlend   #x1CF8 :access :ro :place *sb-pdlend*)

(define-device-access sb :read sb-word-read :write sb-word-write)

;;; ---------------------------------------------------------------------------
;;; 5. Holly IRQ aggregation -> SH-4 INTC IRL arbitration
;;; ---------------------------------------------------------------------------

(defun holly-update-irqs ()
  (let ((nrm *sb-istnrm*)
        (ext *sb-istext*)
        (err *sb-isterr*)
        (lvl 0))
    (declare (type u32 nrm ext err) (type u8 lvl))
    (cond
      ((or (/= (logand nrm *sb-iml6nrm*) 0)
           (/= (logand ext *sb-iml6ext*) 0)
           (/= (logand err *sb-iml6err*) 0))
       (setq lvl 6))
      ((or (/= (logand nrm *sb-iml4nrm*) 0)
           (/= (logand ext *sb-iml4ext*) 0)
           (/= (logand err *sb-iml4err*) 0))
       (setq lvl 4))
      ((or (/= (logand nrm *sb-iml2nrm*) 0)
           (/= (logand ext *sb-iml2ext*) 0)
           (/= (logand err *sb-iml2err*) 0))
       (setq lvl 2)))
    (sh4-intc-set-holly-irl lvl))
  nil)

(defun holly-raise-nrm (bits)
  (declare (type u32 bits))
  (setq *sb-istnrm* (logior *sb-istnrm* (logand bits #x3FFFFFFF)))
  (holly-update-irqs)
  ;; Interrupt-driven PVR-DMA trigger (SB_PDTSEL=1 & SB_PDEN=1 & matching SB_PDTNRM)
  (when (and (= *sb-pdtsel* 1) (= *sb-pden* 1) (/= (logand bits *sb-pdtnrm*) 0))
    (holly-pvr-dma))
  nil)

(defun holly-raise-ext (bits)
  (declare (type u32 bits))
  (setq *sb-istext* (logior *sb-istext* bits))
  (holly-update-irqs)
  (when (and (= *sb-pdtsel* 1) (= *sb-pden* 1) (/= (logand bits *sb-pdtext*) 0))
    (holly-pvr-dma))
  nil)

(defun holly-clear-ext (bits)
  (declare (type u32 bits))
  (setq *sb-istext* (logandc2 *sb-istext* bits))
  (holly-update-irqs)
  nil)

(defun holly-apply-spu-irq (val)
  "Apply deferred DC-AICA SPU external IRQ state transition on the main thread (2=raise, 1=clear)."
  (declare (type u8 val))
  (cond ((= val 2) (holly-raise-ext +ist-ext-spu+))
        ((= val 1) (holly-clear-ext +ist-ext-spu+)))
  nil)

(defun holly-raise-err (bits)
  (declare (type u32 bits))
  (setq *sb-isterr* (logior *sb-isterr* bits))
  (holly-update-irqs)
  nil)

(defun holly-apro-ok-p (apro addr)
  "Check Holly DMA address protection register APRO (key=0x4659 in [31:16], top=[14:8], bot=[6:0])."
  (declare (type u32 apro addr))
  (let* ((bot (ash (logand apro #x7F) 20))
         (top (logior (ash (ldb (byte 7 8) apro) 20) #xFFFFF))
         (pa (logand addr #x07FFFFFF)))
    (declare (type u32 bot top pa))
    (if (or (< top bot) (and (>= pa bot) (<= pa top))) 1 0)))

;;; ---------------------------------------------------------------------------
;;; 6. Cold reset of Holly System Bus
;;; ---------------------------------------------------------------------------

(defun holly-reset ()
  (sb-registers-reset)
  (setq *sb-c2dst* 0 *sb-gdst* 0 *sb-gdstard* 0 *sb-gdlend* 0
        *sb-pdstapd* 0 *sb-pdstard* 0 *sb-pdlend* 0
        *sb-mtxdad* 0 *sb-mrxdad* 0 *sb-gd-unlocked* 0)
  (dotimes (ch 4)
    (setf (aref *sb-g2-stagd* ch) 0
          (aref *sb-g2-stard* ch) 0
          (aref *sb-g2-lend*  ch) 0))
  (holly-update-irqs)
  nil)

;;; ---------------------------------------------------------------------------
;;; 7. CH2 (SH-4 DMAC Ch2 DDT -> TA / YUV / VRAM) and Sort-DMA
;;; ---------------------------------------------------------------------------

(defun holly-ch2-word (da val)
  "Deliver one 32-bit word VAL to Holly Ch2 DMA destination physical address DA."
  (declare (type u32 da val))
  (cond
    ((and (>= da #x10000000) (< da #x10800000))
     (ta-fifo-write32 da val))
    ((and (>= da #x10800000) (< da #x11000000))
     (ta-yuv-write32 da val))
    ((and (>= da #x11000000) (< da #x12000000))
     (let* ((lm (if (< da #x11800000) (logand *sb-lmmode0* 1) (logand *sb-lmmode1* 1)))
            (voff (if (= lm 1)
                      (logior (ash (logand da #x3FFFFC) 1) (ash (logand da #x400000) -20))
                      (logand da #x007FFFFF))))
       (declare (type u32 lm voff))
       (mem-write 32 (+ +vram+ voff) val :le)))
    (t
     (mem-write 32 (+ +vram+ (logand da #x007FFFFF)) val :le)))
  nil)

(defun holly-ch2-dma ()
  (dc-pvr-sync-all)
  (let* ((src (logand *dmac-sar2* #x00FFFFE0))
         (dst (logand *sb-c2dstat* #x1FFFFFFF))
         (len (logand *sb-c2dlen* #x00FFFFE0)))
    (declare (type u32 src dst len))
    (when (> len 0)
      (let ((words (ash len -2)))
        (declare (type u32 words))
        (dotimes (w words)
          (let* ((sa  (logand (+ src (* 4 w)) #x00FFFFFF))
                 (da  (logand (+ dst (* 4 w)) #x1FFFFFFF))
                 (val (mem-read 32 (+ +ram+ sa) :le)))
            (declare (type u32 sa da val))
            (holly-ch2-word da val)))))
    (setq *sb-c2dstat* (wrap 32 (+ *sb-c2dstat* len))
          *sb-c2dst* 0)
    (dmac-complete-ch2 len)
    (holly-raise-nrm +ist-ch2-dma+))
  nil)

(defun holly-sort-dma ()
  "Execute Holly Sort-DMA linked-list transfer from Main RAM to TA FIFO *(unverified: from [WASHDC])*."
  (dc-pvr-sync-all)
  (let* ((wlt *sb-sdwlt*)
         (las *sb-sdlas*)
         (link-mask (if (= wlt 1) #x00FFFFFC #x00FFFFFE))
         (link-step (if (= wlt 1) 4 2))
         (link-addr (logand *sb-sdstaw* link-mask))
         (base-addr (logand *sb-sdbaaw* #x00FFFFFF))
         (done 0))
    (declare (type u32 wlt las link-mask link-step link-addr base-addr) (type u8 done))
    (dotimes (iter 4096)
      (when (= done 0)
        (let* ((entry (if (= wlt 1)
                          (mem-read 32 (+ +ram+ (logand link-addr #x00FFFFFC)) :le)
                          (mem-read 16 (+ +ram+ (logand link-addr #x00FFFFFE)) :le)))
               (stop-p (or (= entry 0) (= entry 1) (= entry 2))))
          (declare (type u32 entry))
          (if stop-p
              (setq done 1)
              (let* ((src-off (logand (+ base-addr (if (= las 1) (ash entry 5) entry)) #x00FFFFE0))
                     (cnt (mem-read 32 (+ +ram+ (logand (+ src-off 28) #x00FFFFFC)) :le))
                     (n32 (max 1 (min 64 (logand cnt #xFF)))))
                (declare (type u32 src-off cnt n32))
                (dotimes (b n32)
                  (dotimes (w 8)
                    (let ((a (logand (+ src-off (* b 32) (* w 4)) #x00FFFFFC)))
                      (declare (type u32 a))
                      (ta-fifo-write32 #x10000000 (mem-read 32 (+ +ram+ a) :le)))))
                (setq link-addr (logand (+ link-addr link-step) link-mask)))))))
    (holly-raise-nrm +ist-sort-dma+))
  nil)

;;; ---------------------------------------------------------------------------
;;; 8. PVR-DMA burst (RAM <-> VRAM), direction from *sb-pddir*
;;; ---------------------------------------------------------------------------

(defun holly-pvr-dma ()
  (dc-pvr-sync-all)
  (let* ((src (logand *sb-pdstar* #x00FFFFE0))
         (dst (logand *sb-pdstap* #x1FFFFFE0))
         (len (logand *sb-pdlen* #x00FFFFE0))
         (dir *sb-pddir*))
    (declare (type u32 src dst len dir))
    (when (and (= *sb-pden* 1) (> len 0))
      (let ((words (ash len -2)))
        (declare (type u32 words))
        (dotimes (w words)
          (let* ((sa  (logand (+ src (* 4 w)) #x00FFFFFF))
                 (da  (logand (+ dst (* 4 w)) #x1FFFFFFF))
                 (voff (cond
                         ((and (>= da #x11000000) (< da #x12000000))
                          (vram-off-ta da))
                         ((or (and (>= da #x05000000) (< da #x05800000))
                              (and (>= da #x07000000) (< da #x07800000)))
                          (logand da #x007FFFFF))
                         (t (vram-off-32 (logand da #x007FFFFF))))))
            (declare (type u32 sa da voff))
            (cond
              ((and (= dir 0) (>= da #x10000000) (< da #x10800000))
               (ta-fifo-write32 da (mem-read 32 (+ +ram+ sa) :le)))
              ((= dir 0)
               (mem-write 32 (+ +vram+ voff) (mem-read 32 (+ +ram+ sa) :le) :le))
              (t
               (mem-write 32 (+ +ram+ sa) (mem-read 32 (+ +vram+ voff) :le) :le)
               (dc-note-ram-write sa))))))
      (setq *sb-pdstar*  (wrap 32 (+ *sb-pdstar* len))
            *sb-pdstap*  (wrap 32 (+ *sb-pdstap* len))
            *sb-pdstard* *sb-pdstar*
            *sb-pdstapd* *sb-pdstap*
            *sb-pdlend*  len
            ;; Clear SB_PDEN before raising completion IRQ so SB_PDTSEL/SB_PDTNRM cannot recurse
            *sb-pden*    0)
      (holly-raise-nrm +ist-pvr-dma+)))
  nil)

;;; ---------------------------------------------------------------------------
;;; 9. G2 4-channel DMA (Ch0=AICA, Ch1=Ext1, Ch2=Ext2, Ch3=Dev)
;;; ---------------------------------------------------------------------------

(defun holly-g2-dma (ch)
  "Execute Holly G2 DMA channel CH (0=AICA, 1=Ext1, 2=Ext2, 3=Dev) [MAME-PVR2] *(unverified: from [WASHDC])*."
  (declare (type u8 ch))
  (dc-aica-sync-all)
  (let ((stag (case ch (0 *sb-adstag*) (1 *sb-e1stag*) (2 *sb-e2stag*) (t *sb-ddstag*)))
        (star (case ch (0 *sb-adstar*) (1 *sb-e1star*) (2 *sb-e2star*) (t *sb-ddstar*)))
        (rlen (case ch (0 *sb-adlen*)  (1 *sb-e1len*)  (2 *sb-e2len*)  (t *sb-ddlen*)))
        (dir  (case ch (0 *sb-addir*)  (1 *sb-e1dir*)  (2 *sb-e2dir*)  (t *sb-dddir*)))
        (en   (case ch (0 *sb-aden*)   (1 *sb-e1en*)   (2 *sb-e2en*)   (t *sb-dden*))))
    (declare (type u32 stag star rlen dir en))
    (let* ((src (logand star #x00FFFFE0))
           (dst (logand stag #x1FFFFFE0))
           (len (logand rlen #x00FFFFE0))
           (disable-after (logbitp 31 rlen)))
      (declare (type u32 src dst len))
      (when (and (= en 1) (> len 0))
        (let ((words (ash len -2)))
          (declare (type u32 words))
          (dotimes (w words)
            (let* ((sa (logand (+ src (* 4 w)) #x00FFFFFF))
                   (da (logand (+ dst (* 4 w)) #x1FFFFFFF)))
              (declare (type u32 sa da))
              (if (or (= ch 0) (and (>= da #x00800000) (< da #x00A00000)))
                  (let* ((aoff (logand da #x001FFFFF))
                         (val (if (= dir 0)
                                  (mem-read 32 (+ +ram+ sa) :le)
                                  (mem-read 32 (+ +aica-ram+ aoff) :le))))
                    (declare (type u32 aoff val))
                    (if (= dir 0)
                        (mem-write 32 (+ +aica-ram+ aoff) val :le)
                        (progn
                          (mem-write 32 (+ +ram+ sa) val :le)
                          (dc-note-ram-write sa))))
                  ;; External/Dev G2 channels route through the full bus
                  (if (= dir 0)
                      (dc-write32 da (mem-read 32 (+ +ram+ sa) :le))
                      (progn
                        (mem-write 32 (+ +ram+ sa) (dc-read32 da) :le)
                        (dc-note-ram-write sa)))))))
        (let ((new-star (wrap 32 (+ star len)))
              (new-stag (wrap 32 (+ stag len))))
          (declare (type u32 new-star new-stag))
          (case ch
            (0 (setq *sb-adstar* new-star *sb-adstag* new-stag)
               (when disable-after (setq *sb-aden* 0)))
            (1 (setq *sb-e1star* new-star *sb-e1stag* new-stag)
               (when disable-after (setq *sb-e1en* 0)))
            (2 (setq *sb-e2star* new-star *sb-e2stag* new-stag)
               (when disable-after (setq *sb-e2en* 0)))
            (t (setq *sb-ddstar* new-star *sb-ddstag* new-stag)
               (when disable-after (setq *sb-dden* 0))))
          (setf (aref *sb-g2-stard* ch) new-star
                (aref *sb-g2-stagd* ch) new-stag
                (aref *sb-g2-lend*  ch) len))
        (holly-raise-nrm (case ch
                           (0 +ist-spu-dma+)
                           (1 +ist-ext1-dma+)
                           (2 +ist-ext2-dma+)
                           (t +ist-dev-dma+))))))
  nil)

(defun holly-aica-dma ()
  (holly-g2-dma 0))

;;; ---------------------------------------------------------------------------
;;; 10. System Bus access entry points (32-bit aligned)
;;; ---------------------------------------------------------------------------

(defun sb-read32 (pa)
  (declare (type u32 pa))
  (let ((off (logand pa #x1FFF)))
    (declare (type u32 off))
    (when (or (= off #x0900) (= off #x0904))
      (dc-aica-sync-all)))
  (if (= (logand pa 3) 0) (sb-word-read pa) 0))

(defun sb-write32 (pa v)
  (declare (type u32 pa v))
  (let ((off (logand pa #x1FFF)))
    (declare (type u32 off))
    (when (or (and (or (= off #x0914) (= off #x0924) (= off #x0934) (= off #x0944))
                   (logbitp 1 v))
              (and (or (= off #x1C10) (= off #x1C14))
                   (logbitp 1 *sb-pdtext*)))
      (dc-aica-sync-all)))
  (when (= (logand pa 3) 0) (sb-word-write pa v))
  nil)
