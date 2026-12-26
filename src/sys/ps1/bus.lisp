;;;; bus.lisp - the PS1's memory map: RAM mirrors, the scratchpad, I/O ports, the BIOS ROM, bus errors.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PSXSPX] "Memory Map": KUSEG (0000_0000h), KSEG0 (8000_0000h) and KSEG1
;;;; (A000_0000h) all see the same 512 MiB of physical addresses (the PS1's
;;;; R3000A has no TLB); KSEG2 holds only the cache control register
;;;; (FFFE0130h). Physical:
;;;;
;;;;   0000_0000h  2 MiB main RAM, mirrored 4 times up to 8 MiB (RAM_SIZE's default)
;;;;   1F00_0000h  expansion region 1 (none: reads FFh)
;;;;   1F80_0000h  1 KiB scratchpad (the data cache as RAM; not in KSEG1)
;;;;   1F80_1000h  the I/O ports ("I/O Map")
;;;;   1F80_2000h  expansion region 2 (the dev board's ports: writes ignored)
;;;;   1FC0_0000h  512 KiB BIOS ROM
;;;;
;;;; Anything else is a bus error, as is the scratchpad through KSEG1: DBE
;;;; ("Bus error on Data load/store") for a load or a store, IBE ("Bus error
;;;; on Instruction fetch") for a fetch. The scratchpad "is NOT executable.
;;;; Attempts to jump to this region will cause a bus error on the first
;;;; instruction fetch" ("Memory Map", "Scratchpad"; a console's log of the
;;;; cpu/code-in-io program of [PS1TESTS], testCodeInScratchpad, has that
;;;; exception). A fetch from an I/O port gives what the port reads. With
;;;; SR.Isc (cache isolation, bit 16) stores
;;;; reach the cache, not memory: they are dropped, and clear their line's
;;;; valid bits in the instruction cache (the BIOS flushes it that way). Memory here is the core's flat guest
;;;; memory (src/core/mem.lisp) at the physical address: RAM at 0, the
;;;; scratchpad at 1F800000h, the ROM at 1FC00000h, the bytes in the PS1's
;;;; order. Three tables (DEFBUSMAP): BUS, what the CPU's loads and stores see, whose functions are the CPU's bus
;;;; (src/isa/mips/bus.lisp); FETCH, what its fetches see; IO, the ports, which the HLE BIOS uses too.
;;;;
;;;; I/O ports are 32, 16 or 8 bits wide ([PSXSPX] "Unpredictable Things", I/O Write Datasize). A narrower load takes
;;;; its part of the port's word. A narrower store is one of four: the whole word, V in its byte lanes and 0 in the
;;;; others (:part :lines), as the document's (w32) ports take it; just the bytes stored (a DMA channel's LEN); the whole
;;;; word from its first byte alone (the GPU's and the MDEC's); or the port's own (the CD-ROM's 8 bits, the SPU's 16,
;;;; SIO's). The hardware puts the rest of the CPU's register on the bus too, which is not modelled: the bus passes
;;;; the bytes stored.

(in-package :sys.ps1)

;; the GPU's port words recorded for a replay (--gpu-record FILE, the unix resolute): port
;; 0 GP0, 1 GP1, 2 a frame's end (the word: the frame), as Lisp forms (w PORT WORD), so that a
;; GPU host's reference replays them (tests/sys/ps1/vdreplay.lisp). Off: nothing is written
(defhost host-ps1-gpu-record ((port u32) (w u32)) nil nil)

;;; ---- control registers -----------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 32) (16)) *memctl*) (type u32 *ram-size* *cache-ctl*))
(defparameter *memctl* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ram-size* #x00000B88)
(defparameter *cache-ctl* 0)

;; [PSXSPX] "Memory Control"; 1F801024h-1F80103Fh have no register there and keep what is written
(defdevice memctl :size #x40 :width 32
  :rest (aref *memctl* (logand (ash off -2) 15)) :rest-write ((setf (aref *memctl* (logand (ash off -2) 15)) v)))
(defdevreg memctl exp1-base #x00 :place (aref *memctl* 0))
(defdevreg memctl exp2-base #x04 :place (aref *memctl* 1))
(defdevreg memctl delay (#x08 :count 6 :stride 4) :place (aref *memctl* (+ i 2))        ; Delay/Size
  :fields ((write-delay 0 4) (read-delay 4 4) (recovery 8) (hold 9) (floating 10) (pre-strobe 11) (bits-16 12) (increment 13)
           (bits-14 14 2) (window 16 5) (bits-21 21 3) (dma-timing 24 4) (address-error 28) (dma-select 29) (bits-32 30) (wait 31)))
(defdevreg memctl com-delay #x20 :place (aref *memctl* 8)
  :fields ((recovery 0 4) (hold 4 4) (floating 8 4) (strobe 12 4) (bits-16 16 16)))
(define-device-access memctl)
;; whose Delay/Size the DELAYs are; the second is expansion region 3's
(defconstant +dev-exp1+ 0)
(defconstant +dev-bios+ 2)
(defconstant +dev-spu+ 3)
(defconstant +dev-cdrom+ 4)
(defconstant +dev-exp2+ 5)

;;; ---- the time an instruction takes -----------------------------------------------------------
;;; [PSXSPX]: the R3000A runs an instruction a cycle from its instruction cache (src/isa/mips/icache3k.lisp, the
;;; tags here), which serves KUSEG and KSEG0 while FFFE0130h's bit 11 (IS1) has it on; a miss refills its words
;;; from RAM at a word a cycle (the DRAM's hyper page mode: "1 clock cycle per word", "DMA Channels") or from
;;; the ROM at its access time. An uncached fetch (KSEG1, the cache off, I/O) is a bus access: RAM's "1 opcode
;;; cycle plus 6 waitstates", the BIOS ROM's and expansion 1's from their Delay/Size registers and COM_DELAY
;;; (DEV-WORD-CYCLES, without the DMA override). Loads, stores and the multiplier cost nothing more here.
(declaim (type (simple-array (unsigned-byte 32) (256)) *itag*))
(defparameter *itag* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))

(defun dev-access-cycles (dev dma to-dev bytes)
  "the cycles an access of BYTES (1, 2 or 4) takes through the device DEV (+DEV-BIOS+ ...), by its Delay/Size register
   and COM_DELAY ([PSXSPX] \"Memory Control\"): its access time is the DMA timing field when the register selects it
   (a DMA alone, DMA 1), else the write (TO-DEV 1) or the read delay, each one more than its field; the first and the
   sequential access come from 1F801020h's formula, and BYTES take the first and then a sequential access for each more
   bus width they need: 16 bits, 32, else 8"
  (declare (type u32 dev) (type u8 dma to-dev bytes))
  (let ((at (+ 1 (cond ((and (= dma 1) (= (devfield memctl delay dma-select dev) 1)) (devfield memctl delay dma-timing dev))
                       ((= to-dev 1) (devfield memctl delay write-delay dev))
                       (t (devfield memctl delay read-delay dev)))))
        (first 0) (seq 0) (least 0))
    (declare (type s32 at first seq least))
    (when (= (devfield memctl delay recovery dev) 1)      ; COM0
      (setq first (+ first (devfield memctl com-delay recovery) -1) seq (+ seq (devfield memctl com-delay recovery) -1)))
    (when (= (devfield memctl delay floating dev) 1)      ; COM2
      (setq first (+ first (devfield memctl com-delay floating)) seq (+ seq (devfield memctl com-delay floating))))
    (when (= (devfield memctl delay pre-strobe dev) 1)    ; COM3
      (setq least (devfield memctl com-delay strobe)))
    (when (< first 6) (setq first (+ first 1)))
    (setq first (+ first at 2) seq (+ seq at 2))
    (when (< first (+ least 6)) (setq first (+ least 6)))
    (when (< seq (+ least 2)) (setq seq (+ least 2)))
    (+ first (* seq (- (cond ((= (devfield memctl delay bits-32 dev) 1) 1)
                             ((= (devfield memctl delay bits-16 dev) 1) (ash (+ bytes 1) -1))
                             (t bytes))
                       1)))))

(defun dev-word-cycles (dev)
  "the cycles the CPU's fetch of a word takes through DEV"
  (declare (type u32 dev))
  (dev-access-cycles dev 0 0 4))

(defun dev-load-cycles (dev bytes)
  "the cycles a CPU load of BYTES waits beyond its instruction's through DEV: its access time less that cycle"
  (declare (type u32 dev) (type u8 bytes))
  (- (dev-access-cycles dev 0 0 bytes) 1))

(defun dma-word-cycles (ch to-dev)
  "the cycles a word of channel CH's transfer takes: the SPU's (DEV4, 1F801014h) by its access time; [PSXSPX]
   \"DMA Transfer Rates\" gives it 4 and doubts it, and a console moves 100h words in more than 666h cycles
   ([PS1TESTS] spu/memory-transfer, testDMAWriteTiming); the MDEC's output by the decoder's (mdec.lisp); every other
   channel one"
  (declare (type u8 ch to-dev))
  (case ch
    (1 *mdec-word-cycles*)
    (4 (dev-access-cycles +dev-spu+ 1 to-dev 4))
    (t 1)))

(defun fetch-cycles (a p)
  "the cycles to fetch and run the instruction at virtual A, physical P: uncached, RAM's 7 (1 and 6 waitstates), the
   ROM's and expansion region 1's access time, which holds the instruction's cycle as a load's does (DEV-LOAD-CYCLES),
   a port's 2; through the cache, 1 and each refilled word at a cycle from RAM, at the access time from the ROM"
  (declare (type u32 a p))
  (let ((word (cond ((< p #x800000) 6)
                    ((>= p #x1FC00000) (dev-word-cycles +dev-bios+))
                    ((< p #x1F800000) (dev-word-cycles +dev-exp1+))
                    (t 1))))
    (declare (type u32 word))
    (if (and (< a #xA0000000) (logbitp 11 *cache-ctl*) (or (< p #x800000) (>= p #x1FC00000)))
        (let ((n (r3k-icache-fetch *itag* p (if (= (bit-field *cache-ctl* 8 2) 0) 1 0))))
          (declare (type u32 n))
          (+ 1 (* n (if (< p #x800000) 1 word))))
        (if (or (< p #x800000) (and (>= p #x1F801000) (< p #x1F803000))) (+ 1 word) word))))

(defun fetch-run-cycles (a p n)
  "the cycles each of the N instructions from virtual A, physical P in RAM, costs to fetch and run when that is
   one value known with no fetch made (FETCH-CYCLES's): 1 through the cache when every fetch hits (the tags then
   stay as they are), 7 uncached; 0 when a fetch would refill (the caller fetches them one by one)"
  (declare (type u32 a p n))
  (cond ((not (< p #x800000)) 0)
        ((and (< a #xA0000000) (logbitp 11 *cache-ctl*))
         (if (r3k-icache-hits-p *itag* p n) 1 0))
        (t 7)))

(defun fetch-line-cycles (a p n)
  "single-pass 4-word I-cache line fetch for N aligned RAM instructions starting at virtual A, physical P:
   returns 0 for non-RAM or a 2 MiB boundary crossing (caller falls back to FETCH-CYCLES per instruction),
   else packs (total << 9) | (clean << 8) | last-f where TOTAL is the exact sum of FETCH-CYCLES across the
   N words, CLEAN is 1 when no *ITAG* entry changed, and LAST-F is FETCH-CYCLES of the last word. Updating
   *ITAG* per 16-byte line matches R3K-ICACHE-FETCH bit-for-bit while reading *CACHE-CTL* once."
  (declare (type u32 a p n))
  (when (or (= n 0) (>= p #x800000) (> (+ (logand p #x1FFFFF) (* 4 n)) #x200000))
    (return-from fetch-line-cycles 0))
  (let ((ctl *cache-ctl*))
    (declare (type u32 ctl))
    (unless (and (< a #xA0000000) (logbitp 11 ctl))
      (return-from fetch-line-cycles (logior (ash (* 7 n) 9) 256 7)))
    (let ((two (if (= (bit-field ctl 8 2) 0) 1 0))
          (q p) (left n) (total n) (clean 1) (last-f 1))
      (declare (type u8 two clean) (type u32 q left total last-f))
      (loop
        (when (= left 0)
          (return (logior (ash total 9) (if (= clean 1) 256 0) last-f)))
        (let* ((w (logand (ash q -2) 3))
               (k (min left (- 4 w)))
               (idx (logand (ash q -4) #xFF))
               (line (logand q #xFFFFFFF0))
               (e (aref *itag* idx))
               (want (logand (ash (- (ash 1 k) 1) w) #xF)))
          (declare (type u32 w k idx line e want))
          (cond
            ((= (logand e (logior #xFFFFFFF0 want)) (logior line want))
             (if (= left k)
                 (return (logior (ash total 9) (if (= clean 1) 256 0) 1))
                 (setq last-f 1)))
            ((= (logand e #xFFFFFFF0) line)
             (let ((prev (logand want (lognot (ash 1 (+ w k -1))))))
               (declare (type u32 prev))
               (setf (aref *itag* idx) (logior line #xF))
               (setq total (+ total 4) clean 0
                     last-f (if (= (logand e prev) prev) 5 1))))
            ((and (= w 0) (= two 1))
             (setq clean 0)
             (if (<= k 2)
                 (progn
                   (setf (aref *itag* idx) (logior line 3))
                   (setq total (+ total 2) last-f (if (= k 1) 3 1)))
                 (progn
                   (setf (aref *itag* idx) (logior line #xF))
                   (setq total (+ total 6) last-f (if (= k 3) 5 1)))))
            (t
             (let ((refill (- 4 w)))
               (declare (type u32 refill))
               (setf (aref *itag* idx) (logior line (logand #xF (ash #xF w))))
               (setq total (+ total refill) clean 0
                     last-f (if (= k 1) (+ 1 refill) 1)))))
          (setq q (wrap 32 (+ q (* 4 k))) left (- left k)))))))

(defun bus-error ()
  "a bus error on a data access of the CPU"
  (setf (mips-exc *cpu*) +exc-dbe+)
  0)

(defun fetch-error ()
  "a bus error on an instruction fetch of the CPU"
  (setf (mips-exc *cpu*) +exc-ibe+)
  0)

;;; ---- the devices that are kept here ------------------------------------------------------------

(defun gpu-stat-read ()
  "GPUSTAT with the beam's bits: 31 the odd line, 13 the interlace field; 26 low while the GPU draws (dma.lisp).
   When PS1-GPU items are queued/in-flight (*GPU-SH-DIRTY* = 1), reads the main-thread shadow without stalling the worker."
  (video-sync)
  (let ((status (if (= *gpu-sh-dirty* 1) (ps1-gpu-shadow-status) (gpu-status *gpu*)))
        (busy (if (= *gpu-sh-dirty* 1) *gpu-sh-busy-until* *gpu-busy-until*)))
    (declare (type u32 status) (type u64 busy))
    (logior (logand status (if (< *now* busy) #x7BFFDFFF #x7FFFDFFF))
            (ash *odd-line* 31) (ash *field* 13))))

(defun gp1-command (v)
  "GP1's command V: a reset ends the drawing, and a new display mode moves the beam's clock.
   Non-syncing GP1(02h..09h) commands queue onto the PS1-GPU stream when async work is in-flight."
  (declare (type u32 v))
  (let ((op8 (ash v -24)))
    (declare (type u32 op8))
    (host-ps1-gpu-record 1 v)
    (cond
      ((and (ps1-gpu-threaded-p) (= *gpu-sh-dirty* 1))
       (cond
         ;; GP1(02h..09h): update main-thread shadow and queue tagged GP1 in FIFO order (no worker stall)
         ((and (>= op8 2) (<= op8 9))
          (when (= op8 8) (video-rebase))
          (if (= *gpu-sh-dirty* 1)
              (progn
                (ps1-gpu-shadow-gp1 v op8)
                (ps1-gpu-stage (logior #x100000000 (the u64 v)) *now*))
              (gp1-write *gpu* v))
          (when (= op8 8) (video-schedule)))
         ;; GP1(00h) reset, GP1(01h) reset FIFO, GP1(10h..1Fh) get GPU info: drain worker first
         ((or (< op8 2) (and (>= op8 #x10) (<= op8 #x1F)))
          (ps1-gpu-sync-all)
          (when (< op8 2) (setq *gpu-busy-until* (min *gpu-busy-until* *now*)))
          (gp1-write *gpu* v))
         ;; GP1(0Ah..0Fh, 20h..FFh): NOP on PS1 GPU
         (t nil)))
      (t
       (when (< op8 2) (setq *gpu-busy-until* (min *gpu-busy-until* *now*)))
       (when (= op8 8) (video-rebase))
       (gp1-write *gpu* v)
       (when (= op8 8) (video-schedule)))))
  nil)

(defdevice gpu-port :size 8 :width 32)
(defdevreg gpu-port gp0     0 :access :wo :write ((with-time-bucket-void (:draw) (host-ps1-gpu-record 0 v) (ps1-gp0-write v) (gpu-drawing-time))))
(defdevreg gpu-port gpuread 0 :access :ro :read (with-time-bucket (:draw) (ps1-gpu-read)) :read-acts t)
(defdevreg gpu-port gp1     4 :access :wo :write ((with-time-bucket-void (:draw) (gp1-command v))))
(defdevreg gpu-port gpustat 4 :access :ro :read (gpu-stat-read) :moves t)
(define-device-access gpu-port)

;; the interrupt controller: a line each (sched.lisp, +IRQ-VBLANK+ ...); a 0 written to I_STAT acknowledges
(defdevice intc :size 8 :width 32)
(defdevreg intc i-stat 0 :place *i-stat* :fields ((lines 0 11 :w0c)) :read (irq-stat-read) :read-acts t :write ((irq-update)))
(defdevreg intc i-mask 4 :place *i-mask* :keep #x7FF :write ((irq-update)))
(define-device-access intc)

;;; ---- the I/O ports ----------------------------------------------------------------------------

(declaim (type u8 *io-trace*))
(defparameter *io-trace* 0)            ; 1: every store to a port but GP0 is logged, and the CPU's narrow loads

(defun io-log-store (a bytes v)
  (declare (type u32 a bytes v))
  (say 0 "io: w" (dec (* 8 bytes)) " " (hex a 8) " " (hex v (* 2 bytes)) " pc " (hex (mips-pc *cpu*) 8))
  nil)

(defun io-log-load (a bytes v)
  (declare (type u32 a bytes v))
  (when (and (= *io-trace* 1) (< bytes 4))
    (say 0 "io: r" (dec (* 8 bytes)) " " (hex a 8) " -> " (hex v (* 2 bytes)) " pc " (hex (mips-pc *cpu*) 8)))
  nil)

;; the devices know their ports by the offset from 1F801000h
(defbusmap io (:bits 29 :order :le :sizes (8 16 32) :aligned t :open 0)
  (gp0            #x1F801810 1 :write (gpu-port-write 0 v))
  (log            #x1F801000 #x2000 :access :wo :when (= *io-trace* 1) :write (io-log-store a bytes v) :also t)
  (memory-control #x1F801000 #x24 :width 32 :part :lines :read (memctl-read off) :write (memctl-write off v))
  (no-register    (:decode #x1FFFFFE3 #x1F801020) :access :wo :write (memctl-write (logand a #x3F) v))
  (no-register    #x1F801024 #x1C :width 32 :part :read :read (memctl-read (+ #x24 off)))
  (sio0           #x1F801040 #x10 :width 32 :part :read :read (sio-read (logand a #xFFF)) :write (sio-write (logand a #xFFF) v))
  (ram-size       #x1F801060 4 :width 32 :part :lines :value *ram-size*)
  (interrupts     #x1F801070 8 :width 32 :part :lines :read (intc-read off) :write (intc-write off v))
  (dma-length     #x1F801084 4 :count 7 :stride #x10 :sizes (8 16) :access :wo :width 32 :part t
                  :read (dma-read (logand a #xFFF)) :write (dma-write (logand a #xFFF) v))
  (dma            #x1F801080 #x80 :width 32 :part :lines
                  :read (dma-read (logand a #xFFF)) :write (dma-write (logand a #xFFF) v))
  (timers         #x1F801100 #x30 :width 32 :part :lines
                  :read (rcnt-read (logand a #xFFF)) :write (rcnt-write (logand a #xFFF) v))
  (cdrom          #x1F801800 4 :sizes (8) :read (cdrom-read8 a) :write (cdrom-write8 a v))
  ;; two bytes of its FIFO
  (cdrom-data     #x1F801802 2 :sizes (16) :access :ro :read (logior (cdrom-read8 a) (ash (cdrom-read8 a) 8)))
  (cdrom-16       #x1F801800 4 :sizes (16) :read (cdrom-read8 a) :write (cdrom-write8 a (logand v #xFF)))
  (cdrom-32       #x1F801800 4 :read (* (cdrom-read8 a) #x01010101) :write (cdrom-write8 a (logand v #xFF)))
  (gp1            #x1F801814 1 :write (gpu-port-write 4 v))
  (gpu            #x1F801810 8 :width 32 :part :read :read (gpu-port-read off))
  (mdec-first     (:decode #x1FFFFFFB #x1F801820) :write (mdec-write (logand a #xFFF) v))
  (mdec           #x1F801820 8 :width 32 :part :read :read (mdec-read (logand a #xFFF)))
  (spu-byte       #x1F801C00 #x400 :sizes (8) :access :wo :write :ignored)
  (spu            #x1F801C00 #x400 :width 16 :part :read
                  :read (spu-read16 (logand a #xFFF)) :write (spu-write16 (logand a #xFFF) v)))

;;; ---- the CPU's accesses -----------------------------------------------------------------------

(defun dma-wait ()
  "a CPU read of RAM or a port, or a fetch that misses the instruction cache, during a DMA burst: the clock moves to
   the burst's end and the transfer completes first ([PSXSPX] \"CPU Operation during DMA\": \"Any read access from
   RAM or I/O registers ... will stall the CPU until the DMA is finished\")"
  (when (> *dma-busy-until* *now*)
    (setq *now* *dma-busy-until*)
    (dma-event))
  nil)

(defun isolated-p ()
  (logbitp 16 (aref (mips-cop0 *cpu*) 12)))

(defun load-wait (cycles)
  "a CPU load waits CYCLES beyond its instruction's one. A store waits for nothing: the write queue takes four words, and
   how fast it empties, which a run of more would wait for, no document gives"
  (declare (type u32 cycles))
  (setq *data-cycles* (+ *data-cycles* cycles))
  nil)

(defun load-wait-dma (cycles)
  "the same of RAM or a port, which a DMA burst keeps from the CPU"
  (declare (type u32 cycles))
  (dma-wait)
  (load-wait cycles))

(defun fetch-wait (a)
  "the time the fetch at virtual A takes; one that is no cache hit reads memory, so it waits for a DMA burst"
  (declare (type u32 a))
  (setq *fetch-cycles* (fetch-cycles a (logand a #x1FFFFFFF)))
  (when (> *fetch-cycles* 1) (dma-wait))
  nil)

(defmacro port-read (bytes a)
  `(with-time-bucket (:dev-exit)
     ,(list (ecase bytes (1 'io-read8) (2 'io-read16) (4 'io-read32)) a)))
(defmacro port-write (bytes a v)
  `(with-time-bucket-void (:dev-exit)
     ,(list (ecase bytes (1 'io-write8) (2 'io-write16) (4 'io-write32)) a v)))

;; What a load waits: RAM's "1 opcode cycle plus 6 waitstates" ([PSXSPX] "DMA Channels"), which no data cache serves;
;; nothing at the scratchpad, the data cache as fast RAM ("Memory Map"); the ROM, the expansion regions, the CD-ROM and
;; the SPU their access time less the instruction's cycle; every other port 2 *(unverified)*: no document gives one; it
;; is DuckStation's (its bus.cpp, "BUS_CYCLES(2)"), and Amberlith's ps1cycles measures I_STAT's
(defbusmap bus (:bits 32 :order :le :sizes (8 16 32) :aligned t :default (:read (bus-error) :write (bus-error))
                :for ((isa.mips::mips-bus :none ((64 128) (bus-error))))) ; accesses that the R3000A has not
  (cache-control  #xFFFE0130 4 :sizes (32) :value *cache-ctl*)
  (kseg2          #xC0000000 #x40000000 :read (bus-error) :write (bus-error))
  (isolated       #x00000000 #xA0000000 :access :wo :when (isolated-p)
                  :write (r3k-icache-invalidate *itag* (logand a #x1FFFFFFF)))
  (isolated-kseg1 #xA0000000 #x20000000 :access :wo :when (isolated-p) :write :ignored)
  (ram            (:decode #x1F800000 #x00000000) :ram 0 :mirror #x200000
                  :before-read (load-wait-dma 6) :after-write (code-write off))
  (no-scratchpad  #xBF800000 #x400 :read (bus-error) :write (bus-error))
  (scratchpad     (:decode #x1FFFFC00 #x1F800000) :ram #x1F800000 :mirror #x400 :after-write nil) ; no code there: FETCH
  (cdrom          (:decode #x1FFFFFF0 #x1F801800) :read (port-read bytes a) :write (port-write bytes a v)
                  :before-read (load-wait-dma (dev-load-cycles +dev-cdrom+ bytes)) :after-read (io-log-load a bytes v))
  (spu            (:decode #x1FFFFC00 #x1F801C00) :read (port-read bytes a) :write (port-write bytes a v)
                  :before-read (load-wait-dma (dev-load-cycles +dev-spu+ bytes)) :after-read (io-log-load a bytes v))
  (ports          (:decode #x1FFFF000 #x1F801000) :read (port-read bytes a) :write (port-write bytes a v)
                  :before-read (load-wait-dma 2) :after-read (io-log-load a bytes v))
  (expansion-2    (:decode #x1FFFF000 #x1F802000) :read (port-read bytes a) :write (port-write bytes a v)
                  :before-read (load-wait-dma (dev-load-cycles +dev-exp2+ bytes)) :after-read (io-log-load a bytes v))
  (rom            (:decode #x1FF80000 #x1FC00000) :rom #x1FC00000 :mirror #x80000
                  :before-read (load-wait (dev-load-cycles +dev-bios+ bytes)))
  (rom-store      (:decode #x1FF80000 #x1FC00000) :write :ignored)
  (expansion-1    (:decode #x1F800000 #x1F000000) :read #xFFFFFFFF :write :ignored
                  :before-read (load-wait (dev-load-cycles +dev-exp1+ bytes))))

;; an instruction fetch: neither the scratchpad nor the cache control register, and its bus error is IBE
(defbusmap fetch (:bits 32 :order :le :sizes (32) :aligned t :access :ro :default (:read (fetch-error)))
  (kseg2       #xC0000000 #x40000000 :read (fetch-error))       ; *(unverified)*: nothing there is known to be code
  (ram         (:decode #x1F800000 #x00000000) :rom 0 :mirror #x200000
               :before-read (fetch-wait a) :after-read (setq *fetch-word* v))
  (ports       (:decode #x1FFFF000 #x1F801000) :read (io-read32 a)
               :before-read (fetch-wait a) :after-read (setq *fetch-word* v))
  (expansion-2 (:decode #x1FFFF000 #x1F802000) :read (io-read32 a)
               :before-read (fetch-wait a) :after-read (setq *fetch-word* v))
  (rom         (:decode #x1FF80000 #x1FC00000) :rom #x1FC00000 :mirror #x80000
               :before-read (fetch-wait a) :after-read (setq *fetch-word* v))
  (expansion-1 (:decode #x1F800000 #x1F000000) :read #xFFFFFFFF
               :before-read (fetch-wait a) :after-read (setq *fetch-word* v))
  (nothing     #x00000000 #xC0000000 :read (fetch-error)
               :before-read (fetch-wait a) :after-read (setq *fetch-word* v)))

(defun mips-bus-fetch32 (a) (declare (type u32 a)) (fetch-read32 a))

;;; ---- the machine's reset ----------------------------------------------------------------------

(defun ps1-load-rom (i)
  "a BIOS image (512 KiB, command-line argument I) into the ROM; the HLE off -> 0 or an error"
  (declare (type u32 i))
  (arg-file-load (size i #x1FC00000 #x80000 #x80000) "bios" "the BIOS image"
    (setq *hle-on* 0)
    0))

(defun ps1-reset ()
  "power on: the CPU at the reset vector, the devices in their reset state"
  (units-rest)
  (r3000a-reset *cpu*)
  (r3k-icache-flush *itag*)
  (gpu-reset *gpu*)
  (setq *gpu-busy-until* 0 *gpu-work-seen* (gpu-work *gpu*) *gpu-sh-dirty* 0)
  (setq *now* 0 *insns* 0 *vblanks* 0 *frames* 0 *ps1-stop* 0 *muldiv-free* 0 *gte-free* 0 *dma-busy-until* 0
        *i-stat* 0 *i-mask* 0 *irq-due* 0 *line* 0 *in-hblank* 0 *odd-line* 0 *field* 0
        *video-gclk* 2560 *video-base-gclk* 0 *video-base-cycle* 0 *dpcr* #x07654321 *dicr* 0)
  (sched-reset)
  (dotimes (i 7) (setf (aref *dma-done-at* i) ev-never (aref *dma-chcr* i) 0))
  (rc-reset)
  (video-schedule)
  (cdrom-init)
  (spu-reset)
  (sio-reset)
  (pad-reset)
  (mdec-reset)
  nil)
