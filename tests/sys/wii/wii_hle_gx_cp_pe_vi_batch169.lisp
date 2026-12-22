;;;; wii_hle_gx_cp_pe_vi_batch169.lisp - Wii/GC HLE/MLE Batch 169:
;;;;   - CP FIFO unlinked ring wrap, CP_FIFO_BP breakpoint IRQ, CP_SR/CP_CR,
;;;;     0x40 CALL_DL display list with BP 0x47 token + XF load, and 0x08 CP reg write.
;;;;   - PE Token (BP 0x48) and Finish (BP 0x45) PI IRQs via WGP linked mode,
;;;;     plus PE_INTRCTL W1C clearing and PE_TOKEN readback.
;;;;   - VI DI0..DI3 line/half-line matching, beam counters (DPV/DPH), and
;;;;     VI_TFBL/VI_BFBL XFB base address readback with POFF shift.
;;;;   - EFB peek/poke (color alpha-read modes 0/1/2 and depth), BP 0x52
;;;;     EFB-to-XFB copy, and BP 0x52 EFB-to-texture (RGBA8) copy with clear.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun w8 (pa v) (gc-write8 pa v))
(defun w16 (pa v) (gc-write16 pa v))
(defun r16 (pa) (gc-read16 pa))
(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun hex (v w) (format nil "~V,'0X" w v))

(defun bp-wgp (reg val)
  (w8 #x0C008000 #x61)
  (w32 #x0C008000 (logior (ash (logand reg #xFF) 24) (logand val #xFFFFFF)))
  nil)

(defun cp-rd32 (lo) (logior (ash (r16 (+ lo 2)) 16) (r16 lo)))

(defun cp-wr32 (lo v)
  (w16 lo (logand v #xFFFF))
  (w16 (+ lo 2) (logand (ash v -16) #xFFFF))
  nil)

(defun pi-bit (mask) (if (/= (logand *pi-cause* mask) 0) 1 0))

(gc-reset)
(dol-boot)
(w32 #x0C003000 #xFFFFFFFF)

;; 1. CP FIFO unlinked ring wrap + BP breakpoint IRQ + 0x40 CALL_DL (BP 0x47 + XF write) + 0x08 CP write
(w16 #x0C00100A #x0003) ; enable PE token & finish IRQs so we can prove BP 0x47 does NOT interrupt

;; Display list at 00101000h (16 bytes):
;;   0x61 0x4700ABCD          (5B: PE_TOKEN=ABCDh without IRQ)
;;   0x10 0x0000 0x0005 11223344 (9B: XF[5] = 11223344h)
;;   0x00 0x00                (2B: NOP, NOP)
(w8  #x00101000 #x61)
(w32 #x00101001 #x4700ABCD)
(w8  #x00101005 #x10)
(w16 #x00101006 #x0000)
(w16 #x00101008 #x0005)
(w32 #x0010100A #x11223344)
(w8  #x0010100E #x00)
(w8  #x0010100F #x00)

;; Fill 64-byte ring [00100000h..0010003Fh] with NOPs
(dotimes (i 64) (w8 (+ #x00100000 i) #x00))

;; At 00100020h (second half): 0x40 CALL_DL addr=00101000h size=16
(w8  #x00100020 #x40)
(w32 #x00100021 #x00101000)
(w32 #x00100025 #x00000010)

;; At 00100000h (wrapped start): 0x08 LOAD_CP_REG reg=50h val=0000002Ah
(w8  #x00100000 #x08)
(w8  #x00100001 #x50)
(w32 #x00100002 #x0000002A)

;; Configure CP ring (BASE=00100000h, END=00100020h, RP=00100020h, WP=00100000h, DIST=32, BP=00100000h)
(cp-wr32 #x0C000020 #x00100000)
(cp-wr32 #x0C000024 #x00100020)
(cp-wr32 #x0C000038 #x00100020)
(cp-wr32 #x0C000034 #x00100000)
(cp-wr32 #x0C000030 #x00000020)
(cp-wr32 #x0C00003C #x00100000)

;; Enable GPReadEnable | GPBPEnable | BPIntEnable -> drains 32B, runs CALL_DL, wraps RP to 00100000h, hits BP
(w16 #x0C000002 #x0023)
(let ((sr-bp (r16 #x0C000000))
      (cp-irq1 (pi-bit +int-cp+))
      (rp1 (cp-rd32 #x0C000038))
      (dist1 (cp-rd32 #x0C000030))
      (tok1 (r16 #x0C00100E))
      (pe1 (r16 #x0C00100A))
      (xf5 (aref (isa.gx:fl-xf *gx*) 5)))
  ;; Disable GPBPEnable -> clears BPInt and lowers +int-cp+; advance WP to 00100020h with DIST=32 -> drains 0x08
  (w16 #x0C000002 #x0021)
  (let ((sr-clr (r16 #x0C000000))
        (cp-irq2 (pi-bit +int-cp+)))
    (cp-wr32 #x0C000030 #x00000020)
    (w16 #x0C000034 #x0020)
    (format t "cp-dl: sr=~A/~A irq=~D/~D rp=~A/~A dist=~D/~D tok=~A pe=~A xf5=~A cp50=~A~%"
            (hex sr-bp 4) (hex sr-clr 4) cp-irq1 cp-irq2
            (hex rp1 8) (hex (cp-rd32 #x0C000038) 8)
            dist1 (cp-rd32 #x0C000030)
            (hex tok1 4) (hex pe1 4) (hex xf5 8)
            (hex (aref (isa.gx:fl-cp *gx*) #x50) 8))))

;; 2. PE Token (BP 0x48) and Finish (BP 0x45) IRQs via WGP linked mode
(w16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(bp-wgp #x48 #x005678)
(let ((tok-r (r16 #x0C00100E))
      (pe-t (r16 #x0C00100A))
      (irq-t (pi-bit +int-pe-token+)))
  (w16 #x0C00100A #x0007) ; W1C token status
  (let ((irq-t0 (pi-bit +int-pe-token+)))
    (bp-wgp #x45 #x000002)
    (let ((pe-f (r16 #x0C00100A))
          (irq-f (pi-bit +int-pe-finish+)))
      (w16 #x0C00100A #x000B) ; W1C finish status
      (format t "pe-irq: tok=~A pe=~A/~A tirq=~D/~D firq=~D/~D~%"
              (hex tok-r 4) (hex pe-t 4) (hex pe-f 4)
              irq-t irq-t0 irq-f (pi-bit +int-pe-finish+)))))

;; 3. VI DI0..DI3 line/half-line matching + beam counter + TFBL/BFBL XFB readback
(let ((t54 (vi-ticks-per-half-line)))
  (w16 #x0C002030 (logior #x1000 1)) (w16 #x0C002032 430) ; DI0: hl=1
  (w16 #x0C002034 (logior #x1000 2)) (w16 #x0C002036 1)   ; DI1: hl=2
  (w16 #x0C002038 (logior #x1000 2)) (w16 #x0C00203A 430) ; DI2: hl=3
  (w16 #x0C00203C (logior #x1000 3)) (w16 #x0C00203E 1)   ; DI3: hl=4
  (w32 #x0C003000 +int-vi+)
  (flet ((step-vi (off base-val)
           (incf *now* t54)
           (run-events)
           (let ((reg (r16 off))
                 (vct (r16 #x0C00202C))
                 (on (pi-bit +int-vi+)))
             (w16 off base-val)
             (list reg vct on (pi-bit +int-vi+)))))
    (let ((d0 (step-vi #x0C002030 (logior #x1000 1)))
          (d1 (step-vi #x0C002034 (logior #x1000 2)))
          (d2 (step-vi #x0C002038 (logior #x1000 2)))
          (d3 (step-vi #x0C00203C (logior #x1000 3))))
      (w32 #x0C00201C #x10002000) ; TFBL POFF=1 -> 00040000h
      (w32 #x0C002024 #x00040500) ; BFBL POFF=0 -> 00040500h
      (format t "vi-di: d0=~A/~D/~D/~D d1=~A/~D/~D/~D d2=~A/~D/~D/~D d3=~A/~D/~D/~D xfb=~A/~A~%"
              (hex (first d0) 4) (second d0) (third d0) (fourth d0)
              (hex (first d1) 4) (second d1) (third d1) (fourth d1)
              (hex (first d2) 4) (second d2) (third d2) (fourth d2)
              (hex (first d3) 4) (second d3) (third d3) (fourth d3)
              (hex (vi-xfb-address 0) 8) (hex (vi-xfb-address 1) 8)))))

;; 4. EFB poke/peek (color alpha-read 0/1/2 + depth), BP 0x52 EFB->XFB, BP 0x52 EFB->Tex (RGBA8) + clear
(bp-wgp #x43 #x000001) ; pixel format RGBA6 (preserves alpha in efb-rgba)
(bp-wgp #x4E #x000100) ; copy Y-scale = 256 (1.0)
(bp-wgp #x41 #x000018) ; color + alpha update enable
(bp-wgp #x4F #x000000) ; clear R/A = 0
(bp-wgp #x50 #x000000) ; clear B/G = 0
(bp-wgp #x53 #x000000) ; vfilter identity
(bp-wgp #x54 #x000000)
(w32 #x08000000 #x7F804020) ; (0,0) = A:7F R:80 G:40 B:20
(w32 #x08000004 #x7F804020) ; (1,0) = A:7F R:80 G:40 B:20
(w32 #x08400000 #x00123456) ; depth(0,0) = 123456h
(w16 #x0C001008 0)
(let ((a0 (r32 #x08000000)))
  (w16 #x0C001008 1)
  (let ((a1 (r32 #x08000000)))
    (w16 #x0C001008 2)
    (let ((a2 (r32 #x08000000))
          (z0 (r32 #x08400000)))
      ;; EFB -> XFB copy: 2x1 from (0,0) to 00200000h, stride=1
      (bp-wgp #x49 #x000000)
      (bp-wgp #x4A #x000001)
      (bp-wgp #x4B #x010000)
      (bp-wgp #x4D #x000001)
      (bp-wgp #x52 #x004003)
      (let ((xfb0 (r32 #x00200000)))
        ;; EFB -> Texture copy (RGBA8, fmt=6) with clear (bit 11): 2x1 to 00201000h, stride=2
        (bp-wgp #x4B #x010080)
        (bp-wgp #x4D #x000002)
        (bp-wgp #x52 #x000863)
        (format t "efb-copy: a=~A/~A/~A z=~A xfb=~A tex=~A/~A post=~A~%"
                (hex a0 8) (hex a1 8) (hex a2 8) (hex z0 8)
                (hex xfb0 8) (hex (r16 #x00201000) 4) (hex (r16 #x00201020) 4)
                (hex (r32 #x08000000) 8))))))

(format t "batch169-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
