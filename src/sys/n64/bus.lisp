;;;; bus.lisp - the N64's physical memory map: RDRAM, the RCP's devices, the cartridge, the PIF; the CPU's and RSP's accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [AETHER64] src/memory/bus.c, include/aether64/bus.h and
;;;; src/cpu/r4300.c (the cartridge bus's narrow loads, the ebus test
;;;; mode's reads) ([N64BREW] "Memory map"). Physical addresses:
;;;;
;;;;   0000_0000h  RDRAM (4 or 8 MiB; past it, up to 03EF_FFFFh, reads 0)
;;;;   03F0_0000h  the RDRAM chips' registers (rdram.lisp)
;;;;   0400_0000h  SP DMEM, IMEM, mirrored to 0403_FFFFh; 0404_0000h the SP
;;;;               registers, 0408_0000h SP_PC (sp.lisp)
;;;;   0410_0000h  the DP's command registers, 0420_0000h its span
;;;;               registers (dp.lisp)
;;;;   0430_0000h  MI, 0440_0000h VI, 0450_0000h AI, 0460_0000h PI,
;;;;               0470_0000h RI, 0480_0000h SI: 1 MiB windows, mirrored
;;;;   0500_0000h  the cartridge: domain 2 address 1 (64DD registers),
;;;;               0600_0000h domain 1 address 1 (64DD IPL), 0800_0000h
;;;;               domain 2 address 2 (SRAM, FlashRAM), 1000_0000h domain
;;;;               1 address 2 (the ROM) (interfaces.lisp)
;;;;   1FC0_0000h  the PIF's ROM and, at 1FC0_07C0h, its RAM (interfaces.lisp)
;;;;   1FD0_0000h  the cartridge: domain 1 address 3
;;;;
;;;; Anything else reads 0; writes there are dropped. The RCP's side is word
;;;; oriented: a device sees an aligned 32-bit word (big-endian: byte 0 is
;;;; the most significant). A CPU's SB or SH drives its register on all 32
;;;; data lines: RDRAM takes the access's lanes, the devices the whole word.
;;;; RDRAM is read and written directly in the core's guest memory
;;;; (big-endian, at the physical address). The cartridge bus is 16 bits
;;;; wide and the PI fetches two halfwords from the even address it is given:
;;;; a byte or halfword load at offset 2 or 3 of a word returns data of the
;;;; next halfword pair.
;;;;
;;;; The functions of src/isa/mips/bus.lisp are defined again here: every
;;;; load, store and fetch of the VR4300 comes here with a PHYSICAL address
;;;; (the model translates, the contract in README.md), and the value as
;;;; the CPU sees it. The RSP reaches DMEM and IMEM directly; its COP0 is
;;;; the SP and DP registers (RSP-COP0-READ, -WRITE).
;;;;
;;;; LLE only: the hidden ninth bits a CPU write drives, and the ebus test
;;;; mode's reads of them (MI_MODE bit 8): only the boot ROM and test
;;;; programs use them.

(in-package :sys.n64)

;;; ---- a program that asks a device again and again (core/waitturn.lisp; waits.lisp and loop.lisp take it from here) ----------

;; where each declared device is; the others (the cartridge, SP memory, the RDRAM chips) are not quiet. What the RSP shares
;; (0400_0000h to 043F_FFFFh) is quiet while the RSP stands still, or runs on its own thread, whose window RSP-SYNC ends
;; before the first read: an RSP that takes turns, or runs in step, may change it before each
(define-quiet-reads quiet-read-p
  (sp #x04040000 #x40000) (sp-pc #x04080000 #x80000) (dpc #x04100000 #x100000) (mi #x04300000 #x100000) (vi #x04400000 #x100000)
  (ai #x04500000 #x100000) (pi #x04600000 #x100000) (ri #x04700000 #x100000) (si #x04800000 #x100000))

(declaim (type u8 *wait-hint*) (type u32 *wait-at*))
(defparameter *wait-hint* 0 "1: a quiet register was just read at a pc at or a little before the last device's read, as a loop does")
(defparameter *wait-at* 0 "the pc of the last read of a device")

(defun device-read-noted (p)
  "the CPU reads the device at P"
  (declare (type u32 p))
  (let ((at (mips-pc *cpu*)))
    (if (or (= (quiet-read-p p) 0)
            (and (< p #x04400000) (= (logand *sp-status* sp-halt) 0) (not (rsp-threaded-p))))
        (setq *wait-broken* 1)
        (when (<= (wrap 32 (- *wait-at* at)) 64) (setq *wait-hint* 1)))
    (setq *wait-at* at))
  nil)

;;; ---- the CPU's accesses ----------------------------------------------------------------------------

(defmacro ebus-test-p ()
  "MI_MODE's ebus test mode is on: a read of RDRAM answers with the hidden bits"
  '(build-case (:hle nil) (t (= 1 (devfield mi mode ebus-test)))))

(defun ebus-read (p size)
  "the hidden bits as a SIZE-byte read at P sees them in the ebus test mode"
  (declare (type u32 p size))
  (rsp-sync)
  (let ((bits (rdp-hidden-read32 *rdp* p)))
    (cond ((= size 4) bits)
          ((= size 8) (logior (ash bits 32) (rdp-hidden-read32 *rdp* (+ p 4))))
          (t (logand (ash bits (- (* 8 (- 4 size (logand p 3))))) (- (ash 1 (* 8 size)) 1))))))

(defmacro hidden-write (a word mask)
  ;; LLE: the ninth bits a CPU write drives (only the boot ROM and test programs read them back)
  `(build-case (:hle nil) (t (rdp-hidden-write32 *rdp* ,a ,word ,mask))))

;; MI_MODE's init (repeat) mode, armed by MI_MODE bit 8 (mi.lisp: *MI-MODE* bit 7): the next CPU
;; store to RDRAM writes its pattern over INIT_LENGTH + 1 bytes from the store's address, within its
;; 2 KiB row, then disarms ([AETHER64] r4300.c rdram_repeat_write). libdragon's IPL3 and its
;; sys_hw_memset use it; it refuses to run without it.
(defmacro repeat-armed-p () '(= 1 (devfield mi mode init-mode)))

(defun rdram-repeat (pa pattern wide)
  "the repeat write of PATTERN (32 bits, or 64 when WIDE is 1) from PA"
  (declare (type u32 pa) (type u64 pattern) (type u8 wide))
  (let ((end (+ (logand pa #xFFFFFFF8) (devfield mi mode init-length) 1)) (row (logand pa #xFFFFF800)))
    (declare (type u32 end row))
    (loop for a of-type u32 from pa below end do
      (let ((at (logior row (logand a #x7FF)))
            (byte (if (= wide 1)
                      (ldb (byte 8 (* 8 (- 7 (logand a 7)))) pattern)
                      (ldb (byte 8 (* 8 (- 3 (logand a 3)))) pattern))))
        (when (< at *rdram-size*)
          (rdram-before-write at 1)
          (mem-write 8 at byte)
          (code-write at)
          ;; LLE: the byte's ninth bit, the lowest bit of its 16-bit lane
          (build-case
            (:hle nil)
            (t (let ((low (if (= wide 1)
                              (ldb (byte 8 (* 8 (- 6 (logand a 6)))) pattern)
                              (ldb (byte 8 (* 8 (- 2 (logand a 2)))) pattern))))
                 (rdp-hidden-write32 *rdp* at (ash (logand low 1) (* 8 (- 2 (logand at 2))))
                                     (ash #xFF (* 8 (- 3 (logand at 3)))))))))))
    (set-devfield mi mode init-mode 0))
  nil)

(defmacro rdram-written (a bytes lines)
  "a store of BYTES at A of RDRAM, LINES on the data lines: the ninth bits of its lanes, and the recompiler's code"
  (case bytes
    (8 `(progn (code-write ,a)
               (hidden-write ,a (wrap 32 (ash ,lines -32)) #xFFFFFFFF)
               (hidden-write (+ ,a 4) (wrap 32 ,lines) #xFFFFFFFF)))
    (4 `(progn (hidden-write ,a ,lines #xFFFFFFFF) (code-write ,a)))
    (t (let ((m (- 4 bytes)))
         `(progn (hidden-write ,a ,lines (ash ,(1- (ash 1 (* 8 bytes))) (* 8 (- ,m (logand ,a ,m)))))
                 (code-write ,a))))))

;; the CPU's accesses. SB and SH drive the register, shifted to the access's lanes, on the 32 data lines (LINES,
;; src/isa/mips/bus.lisp): RDRAM writes only those lanes (and their ninth bits), a repeat write repeats the whole word, and
;; every other device latches all 32 lines, so an SB or SH to SP memory, PIF RAM, the cartridge or a register writes the
;; whole word ([AETHER64] r4300.c phys_store8, phys_store16: "outside RDRAM the bus cannot write part of a word";
;; [N64SYSTEMTEST] pif_memory, sp_memory, cart_memory/write.rs, mi/repeat.rs, measured on the console). A read notes the
;; device for a program that waits (DEVICE-READ-NOTED); what the RSP shares waits for its window (rspunit.lisp, RSP-SYNC)
(defmacro dev-read (form)
  `(with-time-bucket (:dev-exit) ,form))
(defmacro dev-write (form)
  `(with-time-bucket-void (:dev-exit) ,form))

(defbusmap isa.mips::mips-bus (:bits 32 :sizes (8 16 32 64) :order :be :aligned t :open 0)
  (repeat-64  #x00000000 #x03F00000 :sizes (64) :write (rdram-repeat a v 1) :when (repeat-armed-p))
  (repeat     #x00000000 #x03F00000 :write (rdram-repeat a lines 0) :when (repeat-armed-p))
  (ebus       #x00000000 #x00800000 :window (0 *rdram-size*) :read (ebus-read a bytes) :when (ebus-test-p))
  (rdram      #x00000000 #x00800000 :ram 0 :limit *rdram-size*
              :before-write (rdram-before-write a bytes) :after-write (rdram-written a bytes lines))
  ;; a device sees one 32-bit write of a 64-bit one, the upper word ([AETHER64] r4300.c phys_store64)
  (upper      #x03F00000 #xFC100000 :sizes (64) :write (mips-bus-write32 a (ldb (byte 32 32) v)))
  (rdram-regs #x03F00000 #x00100000 :width 32 :part :lines :before-read (device-read-noted a)
              :read (dev-read (rdram-reg-read a)) :write (dev-write (rdram-reg-write a v #xFFFFFFFF)))
  (sp-mem     #x04000000 #x00040000 :width 32 :part :lines :before-read (device-read-noted a) :before (rsp-sync)
              :read (dev-read (sp-mem-read a)) :write (dev-write (sp-mem-write a v #xFFFFFFFF)))
  (sp         #x04040000 #x00040000 :width 32 :part :lines :before-read (device-read-noted a) :before (rsp-sync)
              :read (dev-read (sp-read a)) :write (dev-write (sp-write a v)))
  (sp-pc      #x04080000 #x00080000 :width 32 :part :lines :before-read (device-read-noted a) :before (rsp-sync)
              :read (dev-read (sp-pc-read a)) :write (dev-write (sp-pc-write a v)))
  (dpc        #x04100000 #x00100000 :width 32 :part :lines :before-read (device-read-noted a) :before (rsp-sync)
              :read (dev-read (dpc-read a)) :write (dev-write (dpc-write a v)))
  (dp-span    #x04200000 #x00100000 :width 32 :part :lines :before-read (device-read-noted a) :before (rsp-sync)
              :read (dev-read (dp-span-read a)) :write (dev-write (dp-span-write a v)))
  (mi         #x04300000 #x00100000 :width 32 :part :lines :before-read (device-read-noted a) :before (rsp-sync)
              :read (dev-read (mi-read a)) :write (dev-write (mi-write a v)))
  (vi         #x04400000 #x00100000 :width 32 :part :lines :before-read (device-read-noted a)
              :read (dev-read (vi-read a)) :write (dev-write (vi-write a v #xFFFFFFFF)))
  (ai         #x04500000 #x00100000 :width 32 :part :lines :before-read (device-read-noted a)
              :read (dev-read (ai-read a)) :write (dev-write (ai-write a v)))
  (pi         #x04600000 #x00100000 :width 32 :part :lines :before-read (device-read-noted a)
              :read (dev-read (pi-read a)) :write (dev-write (pi-write a v)))
  (ri         #x04700000 #x00100000 :width 32 :part :lines :before-read (device-read-noted a)
              :read (dev-read (ri-read a)) :write (dev-write (ri-write a v #xFFFFFFFF)))
  (si         #x04800000 #x00100000 :width 32 :part :lines :before-read (device-read-noted a)
              :read (dev-read (si-read a)) :write (dev-write (si-write a v)))
  (nothing    #x04900000 #x00700000 :width 32 :part :lines :before-read (device-read-noted a) :read 0 :write :ignored)
  (pif        #x1FC00000 #x00000800 :width 32 :part :lines :before-read (device-read-noted a)
              :read (dev-read (pif-read a)) :write (dev-write (pif-write a v #xFFFFFFFF)))
  ;; the cartridge's bus is 16 bits wide: a narrow read has the two halfwords from the even address on, and takes its bytes
  ;; where a word's would be
  (cart-8     #x05000000 #x1AC00000 :sizes (8)
              :read (dev-read (ash (pi-cart-read (logand a #xFFFFFFFE)) (- (* 8 (- 3 (logand a 3)))))))
  (cart-16    #x05000000 #x1AC00000 :sizes (16)
              :read (dev-read (ash (pi-cart-read a) (- (* 8 (- 2 (logand a 2)))))))
  (cart       #x05000000 #xFB000000 :width 32 :part :lines :before-read (device-read-noted a)
              :read (dev-read (pi-cart-read a)) :write (dev-write (pi-cart-write a v #xFFFFFFFF))))

;; the VR4300 has no 128-bit accesses
(defun mips-bus-read128 (a) (declare (type u32 a) (ignore a)) 0)
(defun mips-bus-write128 (a v) (declare (type u32 a) (type u128 v) (ignore a v)) nil)

;;; ---- the RSP's COP0: the SP and DP registers -------------------------------------------------------

;; src/isa/mips declares them notinline for the RSP model (a store of 16
;; registers there, for its tests); these are the machine's: 0-7 the SP's
;; registers, 8-15 the DP's command registers ([AETHER64] rsp_core.c)
(defun rsp-cop0-read (n)
  (declare (type u32 n))
  (let ((r (logand n 15)))
    (if (< r 8)
        (sp-read (* 4 r))
        (dpc-read (* 4 (- r 8))))))

(defun rsp-cop0-write (n v)
  (declare (type u32 n v))
  (let ((r (logand n 15)) (mi0 *mi-intr*) (ev0 *next-event*) (dma0 *sp-rdram-writes*))
    (declare (type u32 r dma0) (type u8 mi0) (type u64 ev0))
    (if (< r 8)
        (sp-write (* 4 r) v)
        (dpc-write (* 4 (- r 8)) v))
    ;; a write that halted the RSP ends its run after this instruction; while the CPU idles ahead,
    ;; also yield out of any recompiled RSP block on MI interrupt, RDRAM DMA or event change
    (when (or (and (= r 4) (/= (logand *sp-status* sp-halt) 0))
              (and (= *rsp-yield-on-obs* 1)
                   (or (/= *mi-intr* mi0) (/= *sp-rdram-writes* dma0) (/= *next-event* ev0))))
      (setf (mips-exc *rsp*) +rsp-halt+)))
  nil)
