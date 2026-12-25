;;;; bus.lisp - the GameCube's memory map: the 750's BATs in front, MEM1, the locked cache, the devices' registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Gekko's loads, stores and fetches come here (src/isa/ppc/bus.lisp,
;;;; the ppc-bus switch) with an effective address, which the 750's BATs
;;;; translate (src/isa/ppc/oea.lisp PPC-TRANSLATE: data through the
;;;; DBATs, fetches through the IBATs, the address as it is in real mode).
;;;; An address no BAT maps is not described (the page table walk is not):
;;;; it is said and the run stops; the access reads 0. The physical map
;;;; ([DOLPHIN] Source/Core/Core/HW/Memmap.cpp, MMIO registration of each
;;;; device):
;;;;
;;;;   00000000-017FFFFF  MEM1, 24 MiB, big-endian (guest memory at the
;;;;                      same address)
;;;;   0C000000  CP, 0C001000 PE, 0C002000 VI, 0C004000 MI, 0C005000 DSP:
;;;;             16-bit registers (a 32-bit access is two, the high one first)
;;;;   0C003000  PI, 0C006000 DI, 0C006400 SI, 0C006800 EXI, 0C006C00 AI:
;;;;             32-bit registers (a narrower read takes its part of the
;;;;             word; a narrower write is not described but the SI's buffer's)
;;;;   0C008000  the graphics FIFO's write-gather pipe (writes, gx.lisp)
;;;;   08000000-0BFFFFFF  the EFB as the CPU reads and writes it (words, gx.lisp)
;;;;   E0000000-E0003FFF  the locked cache's 16 KiB (guest memory at +LC-MEM+: all
;;;;             the machine's memory lies below 512 MiB, a window a 32-bit host
;;;;             can give; HID2[LCE] is not checked)
;;;;
;;;; Any other physical address is not described: counted, said the first
;;;; time (64 places at most), a read gives 0. The MI's registers
;;;; (0C004000h) are kept as written, with MI_IMR (1Ch) and MI_ICR (1Eh,
;;;; W1C) routed to PI +INT-MI+ (bit 7); protection faults are not
;;;; enforced yet (a gap).
;;;;
;;;; Every access to MEM1 here, the CPU's loads, stores and fetches and the
;;;; DMAs', first checks the 4 KiB pages it lands on for copies GX keeps on
;;;; the GPU (ISA.GX:GX-TOUCH, src/isa/gx/state.lisp): one there that the
;;;; access overlaps is written back before it, as the console's copy would
;;;; have been in memory all along.

(in-package :sys.gc)

(defconstant +mem1-size+ #x01800000)
(defconstant +mem2-base+ #x10000000)
(defconstant +mem2-size+ #x04000000)
(defconstant +lc-base+ #xE0000000)
(defconstant +lc-size+ #x4000)
(defconstant +lc-mem+ #x03000000)       ; behind ARAM (dsp.lisp)
(own-memory (+lc-mem+ +lc-size+))

(declaim (type (simple-array (unsigned-byte 16) (64)) *mi-regs*) (type u64 *gc-unmapped*) (type u8 *bat-said*))
(defparameter *mi-regs* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *gc-unmapped* 0)         ; accesses no device answered
(defparameter *bat-said* 0)

;; the memory interface (no offset wraps: the ones past its registers are counted). Only the interrupts' mask and causes
;; do something; narrow writes mask W1C lanes so untouched bits stay latched ([DOLPHIN])
(defdevice mi :size #x100000000 :width 16 :aligned t :order :be :lanes t
  :rest (progn (io-unknown +dev-mi+ off 16 0 0) 0)
  :rest-write ((io-unknown +dev-mi+ off 16 1 v)))
(defdevreg mi kept (#x00 :count 14 :stride 2) :place (aref *mi-regs* i) :reset 0)
(defdevreg mi imr #x1C :place (aref *mi-regs* #x0E) :reset 0 :write ((mi-update-irq)))
(defdevreg mi icr #x1E :place (aref *mi-regs* #x0F) :reset 0 :fields ((causes 0 16 :w1c))
  :write ((mi-update-irq)))
(defdevreg mi more (#x20 :count 48 :stride 2) :place (aref *mi-regs* (+ i #x10)) :reset 0)
(define-device-access mi :read mi-read16 :write mi-write-masked :parts (mi-part-read mi-part-write))
(defun mi-write16 (off v) (declare (type u32 off) (type u16 v)) (mi-write-masked off v #xFFFF))

(defun mi-update-irq ()
  "drive PI +INT-MI+ (bit 7) from MI_IMR (1Ch) & MI_ICR (1Eh)"
  (pi-set +int-mi+ (if (/= (logand (devreg mi imr) (devreg mi icr)) 0) 1 0))
  nil)

(defun mi-raise-irq (bits)
  "latch BITS into MI_ICR (1Eh) and update PI +INT-MI+"
  (declare (type u16 bits))
  (setf (devreg mi icr) (logior (devreg mi icr) bits))
  (mi-update-irq)
  nil)

(defun bus-reset ()
  (mi-registers-reset)
  (mi-update-irq)
  (setq *gc-unmapped* 0 *bat-said* 0)
  nil)

(defun unmapped (pa width write value)
  (declare (type u32 pa value) (type u8 width write))
  (setq *gc-unmapped* (+ *gc-unmapped* 1) *wait-broken* 1)
  (io-unknown +dev-bus+ pa width write value)
  nil)

;; Hollywood register hooks (0D000000h / 0D800000h): src/sys/wii/hollywood.lisp defines them again
(declaim (notinline hw-reset hw-read32 hw-write32 hw-update-irqs hw-di-irq))
(defun hw-reset () nil)
(defun hw-update-irqs () nil)
(defun hw-di-irq (on) (declare (type u8 on) (ignore on)) nil)
(defun hw-read32 (off) (declare (type u32 off)) (unmapped (logior #x0D000000 off) 32 0 0) 0)
(defun hw-write32 (off v) (declare (type u32 off v)) (unmapped (logior #x0D000000 off) 32 1 v) nil)

(defmacro mem1-p (pa n) `(<= (+ ,pa ,(floor n 8)) +mem1-size+))
(defmacro mem2-p (pa n)
  `(and (= +gc-wii+ 1) (>= ,pa +mem2-base+) (<= (+ ,pa ,(floor n 8)) (+ +mem2-base+ +mem2-size+))))
;;; ---- code for the recompiler's blocks (src/rec/gc.lisp) -----------------------------------------------------
;;; A block holds the Gekko's code where its fetch is translated as the IPL leaves the BATs, MEM1 at 80000000h
;;; (cached) and C0000000h (uncached): an effective address whose physical one is its low 30 bits, in MEM1, so a block
;;; keyed by its effective address holds the same code whatever BATs map it so; code in real mode or mapped otherwise
;;; is interpreted. A store to a line that a block holds code of (the CPU, a DSP or EXI DMA, all through the bus's MEM1)
;;; queues it. GX's copies into MEM1, which a GPU host may keep in its own images, say the memory they cover when they
;;; run (ISA.GX:GX-COPIED, below). A build whose CPU runs in its interpreter only (the interp switch) marks and drops
;;; nothing.
(define-code-watch :base 0 :bytes #x01800000 :views (#x80000000 #xC0000000)) ; +MEM1-SIZE+

(defun isa.gx:gx-copied (g pa bytes)
  "GX copied BYTES from PA (src/isa/gx/copy.lisp): the lines of code there stored to"
  (declare (type isa.gx:flipper g) (type u32 pa bytes) (ignorable g pa bytes))
  (build-case
    (:interp nil)
    (t (code-range-check pa bytes)))
  nil)

;; a store to a line of code is queued for the recompiler (above)
(defmacro code-store (pa) `(build-case (:interp nil) (t (code-line-check ,pa))))

(defun gc-ram-span-p (pa len)
  "return 1 if [PA, PA+LEN) lies wholly inside MEM1, 2 if wholly inside Wii MEM2, else 0"
  (declare (type u32 pa len))
  (let ((end (+ (the u64 pa) len)))
    (declare (type u64 end))
    (cond ((= len 0) 0)
          ((<= end +mem1-size+) 1)
          ((and (= +gc-wii+ 1) (>= pa +mem2-base+) (<= end (+ +mem2-base+ +mem2-size+))) 2)
          (t 0))))

(defun gc-gx-touch-range (pa len)
  "write back any GPU-kept GX copies overlapping [PA, PA+LEN) in MEM1 or Wii MEM2"
  (declare (type u32 pa len))
  (when (> len 0)
    (let* ((pages (isa.gx:fl-host-pages *gx*))
           (last (+ pa (- len 1)))
           (i0 (if (< pa +mem1-size+)
                   (ash pa -12)
                   (+ (ash +mem1-size+ -12) (ash (- pa +mem2-base+) -12))))
           (i1 (if (< last +mem1-size+)
                   (ash last -12)
                   (+ (ash +mem1-size+ -12) (ash (- last +mem2-base+) -12))))
           (i i0)
           (hit 0))
      (declare (type u32 last i0 i1 i) (type u8 hit))
      (loop while (<= i i1) do
        (when (/= (aref pages i) 0)
          (setq hit 1)
          (return))
        (setq i (+ i 1)))
      (when (/= hit 0)
        (isa.gx:gx-host-write-back *gx* pa len))))
  nil)

(defun gc-code-range (pa len)
  "invalidate recompiled code lines overlapping [PA, PA+LEN) in MEM1"
  (declare (type u32 pa len) (ignorable pa len))
  (build-case
    (:interp nil)
    (t (when (> len 0) (code-range-check pa len))))
  nil)

;;; physical accesses (the DMAs' too). GX's copies of MEM1 and MEM2 kept on the GPU are written back before an access to
;;; them. A memory answers an access that lies in it whole; no other one is cut at a line's end. The CPU's own come through
;;; the BATs (DATA-PA, below); one that misses them reads 0, and a write goes nowhere
(defconstant +no-pa+ #xFFFFFFFF)
(defbusmap gc (:order :be :sizes (8 16 32 64) :aligned t :flat (gc-flat #xFFFFFFFF)
               :for ((isa.ppc::ppc-bus :translate ((data-pa a) +no-pa+)))
               :default (:read (progn (unmapped a (* 8 bytes) 0 0) 0) :write (unmapped a (* 8 bytes) 1 v)))
  (mem1 #x00000000 #x01800000 :ram 0 :limit +mem1-size+ :share 900000
        :before (isa.gx:gx-touch *gx* a bytes) :after-write (code-store a))
  (mem2 #x10000000 #x04000000 :when (= +gc-wii+ 1) :ram +mem2-base+ :limit +mem2-size+ :share 50000
        :before (isa.gx:gx-touch *gx* a bytes))
  (lc   #xE0000000 #x00004000 :ram +lc-mem+ :limit +lc-size+)
  (efb  #x08000000 #x04000000 :sizes (32) :before-read (setq *wait-broken* 1) :read (efb-read32 a) :write (efb-write32 a v))
  (cp   #x0C000000 #x1000 :width 16 :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (cp-part-read off bytes))
        :write (with-time-bucket-void (:dev-exit) (cp-part-write off bytes v)))
  (pe   #x0C001000 #x1000 :width 16 :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (pe-part-read off bytes))
        :write (with-time-bucket-void (:dev-exit) (pe-part-write off bytes v)))
  (vi   #x0C002000 #x1000 :width 16 :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (vi-part-read off bytes))
        :write (with-time-bucket-void (:dev-exit) (vi-part-write off bytes v)))
  (pint #x0C003000 #x1000 :width 32 :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (pi-part-read off bytes))
        :write (with-time-bucket-void (:dev-exit) (pi-part-write off bytes v)))
  (mi   #x0C004000 #x1000 :width 16 :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (mi-part-read off bytes))
        :write (with-time-bucket-void (:dev-exit) (mi-part-write off bytes v)))
  (dsp  #x0C005000 #x1000 :width 16 :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (dsp-part-read off bytes))
        :write (with-time-bucket-void (:dev-exit) (dsp-part-write off bytes v)))
  (pipe #x0C008000 #x1000 :write (gx-fifo-write bytes v)) ; an access of any size is so many bytes
  ;; the Wii has these four at 0D006000h too
  (di   #x0C006000 #x400 :count 2 :stride #x1000000 :when (<= i +gc-wii+)
        :width 32 :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (di-part-read off bytes))
        :write (with-time-bucket-void (:dev-exit) (di-part-write off bytes v)))
  (si   #x0C006400 #x400 :count 2 :stride #x1000000 :when (<= i +gc-wii+)
        :width 32 :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (si-part-read off bytes))
        :write (with-time-bucket-void (:dev-exit) (si-part-write off bytes v)))
  (exi  #x0C006800 #x400 :count 2 :stride #x1000000 :when (<= i +gc-wii+)
        :width 32 :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (exi-part-read off bytes))
        :write (with-time-bucket-void (:dev-exit) (exi-part-write off bytes v)))
  (ai   #x0C006C00 #x400 :count 2 :stride #x1000000 :when (<= i +gc-wii+)
        :width 32 :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (ai-part-read off bytes))
        :write (with-time-bucket-void (:dev-exit) (ai-part-write off bytes v)))
  ;; Hollywood's nine pages, and again for the processor in it
  (hw   #x0D000000 #x1000 :count 9 :stride #x10000 :when (= +gc-wii+ 1)
        :width 32 :part t :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (hw-read32 (logand a #xFFFFC)))
        :write (with-time-bucket-void (:dev-exit) (hw-write32 (logand a #xFFFFC) v)))
  (hw-2 #x0D800000 #x1000 :count 9 :stride #x10000 :when (= +gc-wii+ 1)
        :width 32 :part t :before-read (setq *wait-broken* 1)
        :read (with-time-bucket (:dev-exit) (hw-read32 (logand a #xFFFFC)))
        :write (with-time-bucket-void (:dev-exit) (hw-write32 (logand a #xFFFFC) v)))
  ;; 64 bits elsewhere are two words, each decoded again
  (wide #x00000000 #x100000000 :sizes (64) :width 32 :read 0 :write :ignored))

;; a physical read that says its result's type at the call. The Wii's drivers (src/sys/wii) use these: a write to its
;; IPC runs a driver inside the bus, whose reads are lowered before the bus's own type is known
(defmacro pa-read8 (pa) `(the u8 (gc-read8 ,pa)))
(defmacro pa-read16 (pa) `(the u16 (gc-read16 ,pa)))
(defmacro pa-read32 (pa) `(the u32 (gc-read32 ,pa)))

;;; locked cache DMA (oea.lisp's PPU-LOCKED-DMA hook, defined again)
;;;
;;; Gekko / Broadway transfer 1..128 32-byte cache lines between physical main
;;; memory (DMAU[MEM_ADDR], bits 31..5) and the 16 KiB locked cache
;;; (DMAL[LC_ADDR], bits 31..5) when DMAL[DMA_T] (bit 1) is written 1
;;; ([DOLPHIN] Interpreter_SystemRegisters.cpp mtspr SPR_DMAL):
;;;   DMA_LEN = (DMAU[4:0] << 2) | DMAL[3:2]; 0 encodes 128 lines (4096 bytes)
;;;   DMAL[4] (DMA_LD): 1 = memory -> locked cache, 0 = locked cache -> memory
;;; Going through GC-READ32 / GC-WRITE32 preserves GX EFB write-back and code
;;; cache invalidation on MEM1/MEM2.
(defun ppu-locked-dma (cpu)
  (declare (type ppu cpu))
  (let* ((dmau (aref (ppu-spr cpu) isa.ppc::+spr-dmau+))
         (dmal (aref (ppu-spr cpu) isa.ppc::+spr-dmal+))
         (mem-addr (logand dmau #xFFFFFFE0))
         (lc-off (logand dmal #x3FE0))
         (raw-len (logior (ash (ldb (byte 5 0) dmau) 2) (ldb (byte 2 2) dmal)))
         (lines (if (= raw-len 0) 128 raw-len))
         (words (ash lines 3))
         (load-p (= (ldb (byte 1 4) dmal) 1)))
    (declare (type u32 dmau dmal mem-addr lc-off raw-len lines words))
    (dotimes (i words)
      (let* ((off (ash i 2))
             (lc-pa (+ +lc-base+ (logand (+ lc-off off) (- +lc-size+ 1))))
             (mem-pa (wrap 32 (+ mem-addr off))))
        (declare (type u32 off lc-pa mem-pa))
        (if load-p
            (gc-write32 lc-pa (gc-read32 mem-pa))
            (gc-write32 mem-pa (gc-read32 lc-pa))))))
  nil)

;;; the CPU's accesses: translated first

(defun bat-miss (ea fetch)
  "EA maps through no BAT: said once, the run stops"
  (declare (type u32 ea) (type u8 fetch))
  (when (= *bat-said* 0)
    (setq *bat-said* 1)
    (if (= fetch 1)
        (say 0 "gc: the fetch at " (hex ea 8) " maps through no IBAT (MSR " (hex (ppu-msr *cpu*) 8)
             "): the page table walk is not described, the run stops")
        (say 0 "gc: the access at " (hex ea 8) " maps through no DBAT (MSR " (hex (ppu-msr *cpu*) 8) ", pc "
             (hex (wrap 32 (ppu-pc *cpu*)) 8) "): the page table walk is not described, the run stops")))
  (setq *gc-stop* 3 *wait-broken* 1)
  +no-pa+)

(defun data-pa (ea)
  (declare (type u32 ea))
  (let ((pa (ppc-translate *cpu* ea 0)))
    (declare (type u64 pa))
    (if (= pa +ppc-no-bat+) (bat-miss ea 0) pa)))

;; a machine's own memory that code is fetched from, beside the ones below: the word at PA, or 100000000h for none
(declaim (notinline gc-fetch-other))
(defun gc-fetch-other (pa)
  (declare (type u32 pa) (ignore pa))
  (the u64 #x100000000))

;; a fetch: through the IBATs, from MEM1, MEM2 (on Wii), the locked cache or what GC-FETCH-OTHER has
(defun ppc-bus-fetch32 (a)
  (declare (type u32 a))
  (let ((pa (ppc-translate *cpu* a 1)))
    (declare (type u64 pa))
    (cond ((= pa +ppc-no-bat+) (bat-miss a 1) 0)
          ((/= (gc-flat (wrap 32 pa)) #xFFFFFFFF) (gc-read32 (wrap 32 pa)))
          ((< (gc-fetch-other (wrap 32 pa)) #x100000000) (wrap 32 (gc-fetch-other (wrap 32 pa))))
          (t (when (= (logand *bat-said* 2) 0)
               (setq *bat-said* (logior *bat-said* 2))
               (say 0 "gc: a fetch at " (hex a 8) " reads physical " (hex pa 8)
                    ", which holds no code (not MEM1): the run stops"))
             (setq *gc-stop* 3)
             0))))
