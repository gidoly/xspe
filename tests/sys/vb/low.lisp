;;;; low.lisp - Virtual Boy evaluated & lowered to C: V810 ROM booted from reset vector FFFFFFF0h
;;;;            configuring VIP CHR/BGMap/World31 stereo parallax, Timer/VIP IRQs, and 3-frame scan-out.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.vb)

(defconstant +rom-org+   #xFFFFF800)
(defconstant +isr-vip+   #xFFFFFC00)
(defconstant +vec-lvl4+  #xFFFFFE40)
(defconstant +vec-reset+ #xFFFFFFF0)

(defparameter *vb-main-prog*
  (coerce
   (v810-assemble
    '(;; r10 = 0x05000000 (WRAM), r11 = 0x0005F800 (VIP regs), r12 = 0x00078000 (CHR_RAM), r13 = 0x00020000 (DRAM)
      (movhi #x0500 0 10)
      (movhi #x0006 0 11) (movea -2048 11 11)   ; r11 = 0x0005F800
      (movhi #x0008 0 12) (movea -32768 12 12)  ; r12 = 0x00078000
      (movhi #x0002 0 13)                      ; r13 = 0x00020000

      ;; Fill CHR Tile 1 (offset 0x10..0x1E): 8 rows x 0xFFFF
      (movi 8 3) (movea #x10 12 4) (movea -1 0 5)
      loop-chr
      (sth 5 0 4) (add5 2 4) (add5 -1 3) (bne loop-chr)

      ;; VIP: BRTA=32, BRTB=64, BRTC=128, GPLT0=0x00E4, XPCTRL=2
      (movea 32 0 2)  (sth 2 #x24 11)
      (movea 64 0 2)  (sth 2 #x26 11)
      (ori #x80 0 2)  (sth 2 #x28 11)
      (ori #xE4 0 2)  (sth 2 #x60 11)
      (movi 2 2)      (sth 2 #x42 11)

      ;; BGMap0[0] = Tile 1
      (movi 1 2)      (sth 2 0 13)

      ;; World 31 at DRAM 0x1DBE0 (= r13 + 0x10000 + 0xDBE0) -> use r14 = 0x00040000 - 0x2420 = 0x0003DBE0
      (movhi #x0004 0 14)
      (ori #xC000 0 2) (sth 2 -9248 14)        ; 0x3DBE0: LON|RON, BGM=0, BGMap=0
      (movi 8 2)       (sth 2 -9246 14)        ; gx = 8
      (movi 2 2)       (sth 2 -9244 14)        ; gp = 2
      (movi 8 2)       (sth 2 -9242 14)        ; gy = 8
      (sth 0 -9240 14) (sth 0 -9238 14) (sth 0 -9236 14)
      (movi 15 2)      (sth 2 -9234 14) (sth 2 -9232 14) ; ww=15, wh=15
      ;; World 30 at 0x3DBC0 = END (0x40)
      (ori #x0040 0 2) (sth 2 -9280 14)

      ;; Unmask VIP INTENB = 0x4000 (XP_END -> IRQ level 4)
      (ori #x4000 0 2) (sth 2 #x02 11)

      ;; Write sentinel 'VBOY' (0x56424F59) to WRAM[0] and zero IRQ count WRAM[4]
      (movhi #x5642 0 2) (ori #x4F59 2 2)
      (stw 2 0 10)
      (stw 0 4 10)

      ;; Enable interrupts and loop on HALT
      (ei)
      wait-loop
      (halt)
      (br wait-loop))
    +rom-org+)
   '(simple-array u16 (*))))

(defparameter *vb-isr-vip*
  (coerce
   (v810-assemble
    '((movhi #x0006 0 20) (movea -2048 20 20)
      (ldh #x00 20 21)
      (sth 21 #x04 20)                  ; INTCLR = INTPND
      (movhi #x0500 0 20)
      (ldw 4 20 21)
      (add5 1 21)
      (stw 21 4 20)
      (reti))
    +isr-vip+)
   '(simple-array u16 (*))))

(defparameter *vb-vec-lvl4*
  (coerce (v810-assemble `((jr ,(- +isr-vip+ +vec-lvl4+))) +vec-lvl4+)
          '(simple-array u16 (*))))

(defparameter *vb-vec-reset*
  (coerce (v810-assemble `((jr ,(- +rom-org+ +vec-reset+))) +vec-reset+)
          '(simple-array u16 (*))))

(declaim (type (simple-array u16 (89)) *vb-main-prog*)
         (type (simple-array u16 (16)) *vb-isr-vip*)
         (type (simple-array u16 (2)) *vb-vec-lvl4* *vb-vec-reset*))

(defun vb-write-rom16-at (vaddr h)
  (declare (type u32 vaddr) (type u16 h))
  (let ((off (logand vaddr #x7FE)))
    (declare (type u32 off))
    (mem-write 16 (+ +rom+ off) h :le))
  nil)

(defmacro load-vb-rom (base arr)
  `(dotimes (i (length ,arr))
     (vb-write-rom16-at (wrap 32 (+ ,base (* i 2))) (aref ,arr i))))

(define-entry main "main" ()
  (dotimes (i 2048) (mem-write 8 (+ +rom+ i) 0))
  (setq *rom-size* 2048 *rom-mask* #x7FF *entry-pc* #xFFFFFFF0)
  (load-vb-rom +rom-org+ *vb-main-prog*)
  (load-vb-rom +isr-vip+ *vb-isr-vip*)
  (load-vb-rom +vec-lvl4+ *vb-vec-lvl4*)
  (load-vb-rom +vec-reset+ *vb-vec-reset*)
  (vb-reset)
  (setq *hash-every* 1 *stereo-mode* 1)
  (dotimes (f 3)
    (setq *frame-limit* (+ *frames* 1) *vb-stop* 0)
    (vb-run))
  (let ((sz (vb-size))
        (h (vb-frame-hash)))
    (declare (type u32 sz) (type u64 h))
    (say 0 "frames " (udec *frames*)
         " size " (udec (ldb (byte 16 0) sz)) "x" (udec (ldb (byte 16 16) sz))
         " hash " (hex h 16)
         " sentinel " (hex (vb-peek32 #x05000000) 8)
         " irqcnt " (udec (vb-peek32 #x05000004)))
    (say 0 "pixels " (hex (screen-pixel 7 10) 6)
         " " (hex (screen-pixel 11 10) 6)
         " " (hex (screen-pixel 15 10) 6)
         ", unmapped " (udec *unmapped*)))
  0)
