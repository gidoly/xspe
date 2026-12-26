;;;; bus.lisp - the Xbox's bus: RAM, the NV2A's register blocks, the APU's, by address.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The machine owns the bus (the contract of src/isa/nv2a/README.md): an
;;;; access of the CPU at an address goes to RAM (either view, params.lisp),
;;;; to the NV2A's MMIO BAR at FD000000h (16 MiB), to the APU's at FE800000h,
;;;; or to nothing.
;;;;
;;;;   (i386-bus-read8 a) .. (i386-bus-write64 a v)    little-endian, from the table below (XBOX-BUS)
;;;;
;;;; The NV2A is *GPU* (src/isa/nv2a, package ISA.NV2A). Its reads and writes
;;;; of RAM are physical addresses (the hooks NV2A-RAM-READ32 and -WRITE32,
;;;; defined again below over RAM), its clock is the guest's (NV2A-CLOCK-NS).
;;;; After a write of a channel's DMA_PUT (USER, 800040h + 10000h * channel),
;;;; and of PFIFO or PGRAPH (a write there can end a stall of the pusher: an
;;;; interrupt acknowledged, a context switch done), the pusher runs while it
;;;; takes words (GPU-RUN); at each vblank too (GPU-VBLANK, which first sets
;;;; PCRTC's VBLANK). After each, when the GPU's line is up (NV2A-IRQ), the
;;;; machine raises its interrupt level, 3 ([NXDK] lib/pbkit/pbkit.c
;;;; GPU_IRQ), through HLE-INTERRUPT: the kernel runs the routine connected
;;;; there (sys/xbox/kernel, obj.lisp). The APU is not described yet: its
;;;; accesses are counted, the first read and the first write said; reads
;;;; give 0 but the voice processor's PIO_FREE (20010h), the free entries of
;;;; its method queue: 80h, the queue empty, as [XEMU] hw/xbox/mcpx/apu/vp/vp.c
;;;; gives it (DirectSound waits for 20h free before it writes methods,
;;;; which are counted, not run).
;;;;
;;;; The IA-32 guest reaches the bus through src/isa/i386/bus.lisp (the
;;;; i386-bus switch, which machine.cmake sets): the CPU's fetches, loads
;;;; and stores are I386-BUS-READ8 .. I386-BUS-WRITE64, made by the table
;;;; at the end of this file (an access of 8 bytes is two of 4, low first).

(in-package :sys.xbox)

(declaim (type isa.nv2a:nv2a *gpu*)
         (type u64 *apu-reads* *apu-writes* *bus-none* *gpu-runs-cut*))
(defparameter *gpu* (isa.nv2a:make-nv2a))
(defparameter *apu-reads* 0)
(defparameter *apu-writes* 0)
(declaim (type u32 *apu-said*))
(defparameter *apu-said* 0)        ; bit 0: a read said, bit 1: a write
(defparameter *bus-none* 0)
(defparameter *gpu-runs-cut* 0)     ; pusher runs cut at +GPU-RUN-WORDS+ (the rest at the next one)

(defconstant +gpu-irq-level+ 3)            ; [NXDK] lib/pbkit/pbkit.c: GPU_IRQ
(defconstant +gpu-run-words+ #x100000)     ; the words one pusher run takes at most

;;; ---- the GPU's hooks: RAM by physical address, the guest's clock -----------------------------------

(defun isa.nv2a:nv2a-ram-read32 (address)
  (declare (type u32 address))
  (if (< address +ram-size+) (rd32 address) 0))

(defun isa.nv2a:nv2a-ram-write32 (address value)
  (declare (type u32 address value))
  (when (< address +ram-size+) (wr32 address value))
  nil)

(defun isa.nv2a:nv2a-ram-size () +ram-size+)

;; NV2A-CLOCK-NS is cpu.lisp's: the guest's time is there

(declaim (notinline bus-none))
(defun bus-none (a write)
  "an access at A that no device has (WRITE 1: a store): counted; the first said at --log 1, each at
   --log 2. cpu.lisp defines it again with the instruction's address"
  (declare (type u32 a) (type u8 write) (ignorable write))
  (setq *bus-none* (+ *bus-none* 1))
  (when (or (= *bus-none* 1) (>= *fmt-verbose* 2))
    (say 1 "bus: an access at " (hex a 8) " reaches no RAM and no device"))
  nil)

;;; ---- the GPU on the bus -------------------------------------------------------------------------------

(declaim (notinline hle-interrupt))
(defun hle-interrupt (level)
  "a device's interrupt line at LEVEL is up: the kernel's (it runs the routine connected there); without
   the kernel nothing"
  (declare (type u32 level) (ignorable level))
  nil)

(declaim (type u64 *xbox-nv2a-clock-ticks*)
         (type u8 *xbox-nv2a-apart* *xbox-nv2a-suppress-irq*)
         (type (simple-array u8 (16)) *xbox-nv2a-hex-dig*)
         (type (simple-array u64 (16)) *xbox-nv2a-hex-val*)
         (type (simple-array u32 (32)) *xbox-nv2a-kel-meth*)
         (type u32 *xbox-nv2a-hex-n* *xbox-nv2a-kel-n*))
(defparameter *xbox-nv2a-apart* 0
  "1: XBOX-NV2A may run on its own worker thread; 0: inline on main thread (default until measured to win; #5288)")
(defparameter *xbox-nv2a-clock-ticks* 0)
(defparameter *xbox-nv2a-suppress-irq* 0)
(defparameter *xbox-nv2a-hex-dig* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *xbox-nv2a-hex-val* (make-array 16 :element-type 'u64 :initial-element 0))
(defparameter *xbox-nv2a-hex-n* 0)
(defparameter *xbox-nv2a-kel-meth* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *xbox-nv2a-kel-n* 0)
(define-run-variables *xbox-nv2a-apart* *xbox-nv2a-clock-ticks* *xbox-nv2a-suppress-irq*
                      *xbox-nv2a-hex-dig* *xbox-nv2a-hex-val* *xbox-nv2a-hex-n*
                      *xbox-nv2a-kel-meth* *xbox-nv2a-kel-n*)

(declaim (notinline xbox-clock-ticks))
(defun xbox-clock-ticks ()
  "current guest tick counter (defined again in cpu.lisp)"
  0)

(defunit xbox-nv2a
  :body xbox-nv2a-item :items 64 :batch 8 :arity 1
  :apart (= *xbox-nv2a-apart* 1)
  :role :compute :work-ns 160000 :switches 1
  :reads (ram) :writes (fb) :pass-op :gfx-raster
  :syncs ((nv2a-sync :wait-ns 15000 :late-weight 3))
  :leaves ((xbox-gpu-irq :once () (when (= *xbox-nv2a-suppress-irq* 0) (hle-interrupt +gpu-irq-level+)))
           (xbox-nv2a-log-flush :once () (xbox-nv2a-log-flush-now))))
(sched:define-unit-stream xbox-nv2a)

(defun xbox-nv2a-log-flush-now ()
  "flush deferred NV2A refusal messages on the main thread"
  (let ((hn *xbox-nv2a-hex-n*) (kn *xbox-nv2a-kel-n*))
    (declare (type u32 hn kn))
    (setq *xbox-nv2a-hex-n* 0 *xbox-nv2a-kel-n* 0)
    (dotimes (i hn)
      (let ((d (aref *xbox-nv2a-hex-dig* i)) (x (aref *xbox-nv2a-hex-val* i)))
        (declare (type u8 d) (type u64 x))
        (case d
          (8 (host-write-string "nv2a: handle 0x") (host-write-hex x 8)
             (host-write-string " has no valid RAMHT entry: counted") (host-newline))
          (2 (host-write-string "nv2a: the methods of class 0x") (host-write-hex x 2)
             (host-write-string " are not described: counted") (host-newline))
          (3 (host-write-string "nv2a: PFIFO method 0x") (host-write-hex x 3)
             (host-write-string " (below 0x100, not SET_OBJECT) is not described: counted") (host-newline))
          (otherwise (host-write-string "nv2a: Kelvin method 0x") (host-write-hex x 4)
             (host-write-string " is not a method of the class: counted") (host-newline)))))
    (dotimes (i kn)
      (host-write-string "nv2a: Kelvin method 0x")
      (host-write-hex (aref *xbox-nv2a-kel-meth* i) 4)
      (host-write-string " is refused: counted")
      (host-newline)))
  nil)

(defun isa.nv2a:nv2a-log-hex (prefix x digits suffix)
  (declare (type string prefix suffix) (type u64 x) (type u8 digits))
  (if (xbox-nv2a-side-p)
      (when (< *xbox-nv2a-hex-n* 16)
        (let ((i *xbox-nv2a-hex-n*))
          (declare (type u32 i))
          (setf (aref *xbox-nv2a-hex-dig* i) digits
                (aref *xbox-nv2a-hex-val* i) x
                *xbox-nv2a-hex-n* (+ i 1))
          (xbox-nv2a-log-flush)))
      (progn (host-write-string prefix) (host-write-hex x digits) (host-write-string suffix) (host-newline)))
  nil)

(defun isa.nv2a:nv2a-log-kel-refuse (method what)
  (declare (type u32 method) (type string what))
  (if (xbox-nv2a-side-p)
      (when (< *xbox-nv2a-kel-n* 32)
        (let ((i *xbox-nv2a-kel-n*))
          (declare (type u32 i))
          (setf (aref *xbox-nv2a-kel-meth* i) method
                *xbox-nv2a-kel-n* (+ i 1))
          (xbox-nv2a-log-flush)))
      (progn (host-write-string "nv2a: ") (host-write-string what) (host-write-string " is refused: counted")
             (host-newline)))
  nil)

(defun xbox-nv2a-reset-state ()
  "reset XBOX-NV2A stream ring and non-persisted run state after sync or state load"
  (xbox-nv2a-stream-reset)
  (setq *xbox-nv2a-clock-ticks* 0 *xbox-nv2a-suppress-irq* 0
        *xbox-nv2a-hex-n* 0 *xbox-nv2a-kel-n* 0)
  nil)

(defun xbox-nv2a-discard ()
  "drain XBOX-NV2A while suppressing deferred GPU IRQ delivery (for reset and shutdown)"
  (setq *xbox-nv2a-suppress-irq* 1)
  (xbox-nv2a-sync)
  (setq *xbox-nv2a-suppress-irq* 0)
  nil)

(defun gpu-line ()
  "the GPU's line up: its interrupt level raised (deferred via :LEAVES when on the worker thread)"
  (when (= (isa.nv2a:nv2a-irq *gpu*) 1) (xbox-gpu-irq))
  nil)

(defun gpu-run-now ()
  "the pusher while it takes words, at most +GPU-RUN-WORDS+ (the rest at the next run), then the line"
  (let ((n 0))
    (declare (type u32 n))
    (loop
      (let ((k (isa.nv2a:nv2a-pusher-step *gpu* 4096)))
        (declare (type u32 k))
        (setq n (+ n k))
        (when (= k 0) (return))
        (when (>= n +gpu-run-words+) (setq *gpu-runs-cut* (+ *gpu-runs-cut* 1)) (return)))))
  (gpu-line))

(defun xbox-nv2a-item (ticks)
  (declare (type u64 ticks))
  (setq *xbox-nv2a-clock-ticks* ticks)
  (gpu-run-now)
  nil)

(defun gpu-run ()
  "enqueue a pusher run onto the XBOX-NV2A stream with a snapshot of guest ticks (inline when deterministic / single-core)"
  (xbox-nv2a-push (xbox-clock-ticks))
  nil)

(defun gpu-vblank ()
  "the display's vblank: drain in-flight pusher work, set PCRTC's VBLANK, run the pusher, then sync"
  (xbox-nv2a-sync)
  (isa.nv2a:nv2a-vblank *gpu*)
  (gpu-run)
  (xbox-nv2a-sync)
  nil)

(defun gpu-mmio-read (off size)
  "a read of the NV2A's BAR at OFF, SIZE bytes"
  (declare (type u32 off size))
  (xbox-nv2a-sync)
  (isa.nv2a:nv2a-mmio-read *gpu* off size))

(defun gpu-mmio-write (off size v)
  "a write of the NV2A's BAR at OFF; after DMA_PUT, PFIFO or PGRAPH the pusher runs, after any the line"
  (declare (type u32 off size v))
  (xbox-nv2a-sync)
  (isa.nv2a:nv2a-mmio-write *gpu* off size v)
  (if (or (and (>= off #x800000) (= (logand off #xFFFC) #x40))           ; a channel's DMA_PUT
          (and (>= off #x002000) (< off #x004000))                         ; PFIFO
          (and (>= off #x400000) (< off #x402000)))                        ; PGRAPH
      (gpu-run)
      (gpu-line))
  nil)

(defun gpu-reset ()
  (xbox-nv2a-discard)
  (xbox-nv2a-reset-state)
  (isa.nv2a:nv2a-reset *gpu*)
  (setq *gpu-runs-cut* 0 *apu-reads* 0 *apu-writes* 0 *apu-said* 0)
  nil)

(sched:define-unit-runs)

(defconstant +apu-vp-pio-free+ #x20010)   ; [XEMU] apu_regs.h NV1BA0_PIO_FREE, in the VP at 20000h

(defun apu-read (off)
  (declare (type u32 off))
  (setq *apu-reads* (+ *apu-reads* 1))
  (if (= off +apu-vp-pio-free+)
      #x80
      (progn (when (= (logand *apu-said* 1) 0)
               (setq *apu-said* (logior *apu-said* 1))
               (say 1 "apu: a read at " (hex off 5) " of the APU, which is not described: reads give 0 (counted)"))
             0)))

(defun apu-write (off v)
  (declare (type u32 off v) (ignorable v))
  (setq *apu-writes* (+ *apu-writes* 1))
  (when (= (logand *apu-said* 2) 0)
    (setq *apu-said* (logior *apu-said* 2))
    (say 1 "apu: a write at " (hex off 5) " of the APU, which is not described: writes are dropped (counted)"))
  nil)

(defun bus-say-summary ()
  (let ((g *gpu*))
    (say 0 "run: NV2A push buffer words " (udec (isa.nv2a:nv2a-words g)) ", methods " (udec (isa.nv2a:nv2a-methods g))
         ", clears " (udec (isa.nv2a:nv2a-clears g)) ", draws " (udec (isa.nv2a:nv2a-draws g)) ", flips "
         (udec (isa.nv2a:nv2a-flips g)) ", refusals " (udec (isa.nv2a:nv2a-refused g)) "; pusher runs cut "
         (udec *gpu-runs-cut*)))
  (unless (= (+ *apu-reads* *apu-writes* *bus-none*) 0)
    (say 0 "run: APU reads " (udec *apu-reads*) ", writes " (udec *apu-writes*) "; accesses of nothing "
         (udec *bus-none*)))
  nil)

;; the IA-32 guest's accesses (src/isa/x86/ia32/bus.lisp): this machine's map, RAM in both its views
;; (params.lisp) and the two register blocks
(defbusmap xbox-bus (:bits 32 :sizes (8 16 32) :order :le :aligned t
                     :default (:read (progn (bus-none a 0) 0) :write (bus-none a 1))
                     :for ((isa.i386::i386-bus :width 32 :sizes (8 16 32 64))))
  (ram        #x00000000 #x4000000 :ram 0)
  (ram-mirror #x80000000 #x4000000 :ram +ram-mirror+)
  (nv2a       #xFD000000 #x1000000 :read gpu-mmio-read :write gpu-mmio-write)
  (apu        #xFE800000 #x0080000 :read (apu-read off) :write (apu-write off v)))
