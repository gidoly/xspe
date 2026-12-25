;;;; mem.lisp - the EE's memory map: RAM and its mirrors, the scratchpad, VU memories, the IOP's RAM, the I/O ranges; the bus the R5900 sees.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [EEUM] "Memory Map", ps2tek "EE Memory Map" [PS2TEK]. Physical:
;;;;
;;;;   #x00000000  32 MiB main RAM (mirrored up to #x0FFFFFFF)
;;;;   #x10000000  EE registers: timers, IPU, GIF, VIF0/1, the FIFOs, DMAC,
;;;;               INTC, SIF (io.lisp)
;;;;   #x11000000  VU0 micro (4 KiB), #x11004000 VU0 data (4 KiB),
;;;;   #x11008000  VU1 micro (16 KiB), #x1100C000 VU1 data (16 KiB)
;;;;   #x12000000  the GS's privileged registers (src/isa/gs/priv.lisp)
;;;;   #x1C000000  the IOP's 2 MiB RAM
;;;;   #x1FC00000  the boot ROM (absent: reads 0)
;;;;
;;;; Virtual: kseg0 (#x80000000) and kseg1 (#xA0000000) are the physical
;;;; space; kuseg is translated by the TLB, which the kernel fills at
;;;; boot with fixed mappings that games keep [PS2TEK] "TLB": RAM at 0,
;;;; its uncached mirror at #x20000000 and uncached accelerated one at
;;;; #x30000000, the registers, VU memories and GS at #x10000000-#x1FFFFFFF
;;;; one to one, and the 16 KiB scratchpad (SPR) at #x70000000. Those
;;;; mappings are applied here directly (the EE kernel is HLE, and games
;;;; do not write the TLB); a TLB miss is not raised (TODO).
;;;;
;;;; The core's flat guest memory (big-endian words, src/core/mem.lisp)
;;;; holds each of them at its physical address, the scratchpad at
;;;; #x70000000; the loader's staging (src/lib) is at #x60000000, out of
;;;; the EE's reach. The EE is little-endian: a value read is the byte
;;;; swap of the core's.

(in-package :sys.ps2)

;;; ---- code lines (the recompiler) -------------------------------------------------------------
;; A recompiler (src/rec/ps2.lisp) translates the EE's code from RAM; what it translated must not change under it.
;; It marks the 256-byte lines of RAM it read code from (*CODE-LINES*); a write into a marked line unmarks it and
;; queues it (*CODE-DIRTY*), and the recompiler drops the blocks that may hold its code before it runs another (all
;; of them when more lines were written than the queue holds: *CODE-OVERFLOW*), as the PS1's (src/sys/ps1/sched.lisp).
;; Every writer of guest memory in this package is this file's: MEM-WRITE, GUEST-MOVE, GUEST-ZERO and ISO-READ-RAW
;; shadow core's and lib's (package.lisp) and check the lines they write, so the EE's stores, the DMA channels, the
;; IPU, the SIF, the IOP's modules and the kernel's calls all count; a write elsewhere than the two RAMs costs two
;; compares. A build whose CPU runs in its interpreter only (the interp switch) has none of this. The IOP's RAM is a
;; code memory of its own (SYS.PS2.IOPRAM), +IOP-FLAT+ into guest memory: its CPU has it at 0 in each segment.
;; Two devices write it past this file: the sound chip's DMA, whose lines spu2io.lisp tells, and the USB controller,
;; which writes its own lists there.
;; the lines, the queue, CODE-MARK, CODE-LINE-CHECK and CODE-RANGE-CHECK (core, DEFINE-CODE-WATCH)
(define-code-watch :base 0 :bytes #x2000000 :views (0 #x80000000)) ; the EE's RAM: 00000000h, kseg0

(in-package :sys.ps2.iopram)
(define-code-watch :base #x1C000000 :bytes #x200000 :views (0 #x80000000 #xA0000000)) ; the IOP's: KUSEG, KSEG0, KSEG1
(in-package :sys.ps2)

(defmacro code-write (p)
  "flat P was written (above)"
  `(build-case (:interp nil) (t (code-line-check ,p) (sys.ps2.iopram:code-line-check ,p))))

(defun code-written (p n)
  "the N bytes from flat P are written (above)"
  (declare (type (unsigned-byte 32) p) (type (unsigned-byte 64) n) (ignorable p n))
  (build-case (:interp nil) (t (code-range-check p n) (sys.ps2.iopram:code-range-check p n)))
  nil)

(defmacro mem-write (n ea value &optional (order :be))
  "core's MEM-WRITE, its first and last byte's lines checked (above)"
  (let ((a (gensym "EA")))
    `(let ((,a (ldb (byte 32 0) ,ea)))
       (code-write ,a)
       ,@(when (> n 8) `((code-write (ldb (byte 32 0) (+ ,a ,(1- (ash n -3)))))))
       (core:mem-write ,n ,a ,value ,order))))

(defun guest-move (dst src n)
  "lib's GUEST-MOVE, the lines it writes checked (above)"
  (declare (type (unsigned-byte 32) dst src) (type (unsigned-byte 64) n))
  (code-written dst n)
  (lib:guest-move dst src n))

(defun guest-zero (ea n)
  "lib's GUEST-ZERO, the lines it writes checked (above)"
  (declare (type (unsigned-byte 32) ea) (type (unsigned-byte 64) n))
  (code-written ea n)
  (lib:guest-zero ea n))

(defun iso-read-raw (lba n ea)
  "lib's ISO-READ-RAW, the lines it writes checked (above)"
  (declare (type (unsigned-byte 32) lba n ea))
  (code-written ea n)
  (lib:iso-read-raw lba n ea))

(declaim (type mips *ee*))
(defvar *ee* (make-mips) "the EE's R5900 core")

(defconstant +ram-size+ #x2000000)
;; EE 16 KiB scratchpad in flat guest memory: at its virtual address 70000000h in a 4 GiB window,
;; or at 1C300000h (after IOP RAM and IOP scratchpad) when the host's window is smaller (LV2: 1 GiB)
(defconstant +spr-flat+ (if (< (build-value :mem-size #x100000000) #x80000000) #x1C300000 #x70000000))
(defconstant +iop-flat+ #x1C000000)
(defconstant +iop-size+ #x200000)
(defconstant +vu0-micro+ #x11000000)
(defconstant +vu0-data+ #x11004000)
(defconstant +vu1-micro+ #x11008000)
(defconstant +vu1-data+ #x1100C000)

;;; ---- RAM as the EE sees it (little-endian), at physical addresses ---------------------------

(defun ram-read8 (pa) (declare (type (unsigned-byte 32) pa)) (mem-read 8 pa))
(defun ram-read16 (pa) (declare (type (unsigned-byte 32) pa)) (bswap 16 (mem-read 16 pa)))
(defun ram-read32 (pa) (declare (type (unsigned-byte 32) pa)) (bswap 32 (mem-read 32 pa)))
(defun ram-read64 (pa) (declare (type (unsigned-byte 32) pa)) (bswap 64 (mem-read 64 pa)))
(defun ram-write8 (pa v) (declare (type (unsigned-byte 32) pa) (type (unsigned-byte 8) v)) (mem-write 8 pa v))
(defun ram-write16 (pa v) (declare (type (unsigned-byte 32) pa) (type (unsigned-byte 16) v)) (mem-write 16 pa (bswap 16 v)))
(defun ram-write32 (pa v) (declare (type (unsigned-byte 32) pa) (type (unsigned-byte 32) v)) (mem-write 32 pa (bswap 32 v)))
(defun ram-write64 (pa v) (declare (type (unsigned-byte 32) pa) (type (unsigned-byte 64) v)) (mem-write 64 pa (bswap 64 v)))

;;; ---- the EE's map ------------------------------------------------------------------------------

;; a device's answer may move with time, or the read change it: it proves no turn of a loop that waits (waits.lisp)
(defun ee-nothing-read () (setq *wait-broken* 1) 0)

;; the EE's registers, by physical address. They are words; the FIFOs take a quadword at once, and VIF1's gives doublewords
(defbusmap io (:bits 29 :order :le :sizes (8 16 32 64 128) :aligned t :open 0)
  (vif0-fifo #x10004000 #x1000 :sizes (128)
             :write (with-time-bucket-void (:draw) (vif-fifo-qword 0 (ldb (byte 64 0) v) (ldb (byte 64 64) v))))
  (vif1-fifo #x10005000 #x1000 :sizes (128)
             :write (with-time-bucket-void (:draw) (vif-fifo-qword 1 (ldb (byte 64 0) v) (ldb (byte 64 64) v)))
             :after-write (with-time-bucket-void (:draw) (path3-flush)))
  (vif1-out  #x10005000 #x1000 :sizes (64) :width 64 :read (with-time-bucket (:draw) (vif1-fifo-read64)))
  (gif-fifo  #x10006000 #x1000 :sizes (128)
             :write (with-time-bucket-void (:draw) (gif-path-qword 3 (ldb (byte 64 0) v) (ldb (byte 64 64) v))))
  (ipu-fifo  #x10007010 #x10 :sizes (128)
             :write (with-time-bucket-void (:media) (ipu-fifo-write (ldb (byte 64 0) v) (ldb (byte 64 64) v))))
  (ipu-page  #x10007000 #x1000 :sizes (128) :write :ignored)
  (timers    #x10000000 #x2000 :width 32 :part t
             :read (with-time-bucket (:dev-exit) (tm-reg-read (logand off #x1FF0)))
             :write (with-time-bucket-void (:dev-exit) (tm-reg-write (logand off #x1FF0) v)))
  (ipu       #x10002000 #x100 :width 32 :part t
             :read (with-time-bucket (:dev-exit) (ipu-read32 a))
             :write (with-time-bucket-void (:dev-exit) (ipu-write32 a v)))
  (gif       #x10003000 #x800 :width 32 :part t
             :read (with-time-bucket (:dev-exit) (ee-read a))
             :write (with-time-bucket-void (:dev-exit) (gif-reg-write a v)))
  (vif       #x10003800 #x800 :width 32 :part t
             :read (with-time-bucket (:dev-exit) (vif-reg-read a))
             :write (with-time-bucket-void (:dev-exit) (vif-reg-write a v)))
  (dmac      #x10008000 #x6000 :width 32 :part t
             :read (with-time-bucket (:dev-exit) (dmac-reg-read a))
             :write (with-time-bucket-void (:dev-exit) (dmac-reg-write a v)))
  (dmac-ctrl #x1000E000 #x1000 :width 32 :part t
             :read (with-time-bucket (:dev-exit) (ee-read a))
             :write (with-time-bucket-void (:dev-exit) (dmac-reg-write a v)))
  (others    #x10000000 #x10000 :width 32 :part t
             :read (with-time-bucket (:dev-exit) (ee-read a))
             :write (with-time-bucket-void (:dev-exit) (ee-write a v))))

(defun ee-gs-read (off bytes)
  (declare (type (unsigned-byte 32) off bytes))
  (ee-gs-wait-quiet off)
  (with-time-bucket (:dev-exit)
    (let ((v (gs-priv-read *gsm* off)))
      (declare (type (unsigned-byte 64) v))
      (if (>= bytes 8) v (ash v (- (* 8 (logand off 7))))))))

;; by virtual address, the kernel's mappings in place (above). Physical 10000000h-1FFFFFFFh is there in kuseg, kseg0 and
;; kseg1; the mask leaves 30000000h in, which is RAM and stands before. The CPU's accesses are aligned
(defbusmap ee (:order :le :sizes (8 16 32 64 128) :aligned t :flat (ee-flat #xFFFFFFFF)
               :default (:read (ee-nothing-read) :write nil))
  (ram      #x00000000 #x10000000 :mirror #x2000000 :ram 0 :share 900000)
  (ram-uc   #x20000000 #x20000000 :mirror #x2000000 :ram 0)
  (ram-kseg (:decode #xD0000000 #x80000000) :mirror #x2000000 :ram 0)
  (spr      #x70000000 #x00004000 :ram +spr-flat+)
  (io       (:decode #x5F000000 #x10000000) :map io :before-read (ee-io-wait-quiet (logand a #x1FFFFFFF)))
  (vu       (:decode #x5FFF0000 #x11000000) :mirror #x10000 :ram +vu0-micro+)
  (gs       (:decode #x5FFFE000 #x12000000)
            :mirror #x2000 :read ee-gs-read
            :write (with-time-bucket-void (:dev-exit)
                     (gs-priv-write *gsm* off (ldb (byte 64 0) v) (* 8 (max 4 (min 8 bytes))))))
  (iop-ram  (:decode #x5FE00000 #x1C000000)
            :mirror #x200000 :ram +iop-flat+))

(defun ee-addr (va)
  "the flat address of the EE's virtual address VA when it is memory, else 0 (HLE arguments)"
  (declare (type (unsigned-byte 32) va))
  (let ((f (ee-flat va)))
    (if (= f #xFFFFFFFF) 0 f)))

;;; ---- the bus (src/isa/mips/state.lisp, "A machine's bus") -------------------------------------

;; 1 while the IOP's R3000A runs: the bus is then its memory map (iopcpu.lisp, RUNNING-CPU)
(declaim (type (unsigned-byte 8) *iop-bus*))
(defparameter *iop-bus* 0)

(defun mips-bus-read32-peek (va)
  "a word of memory at VA without touching a device (--peek)"
  (declare (type (unsigned-byte 32) va))
  (let ((a (ee-addr va))) (if (= a 0) 0 (ram-read32 a))))
