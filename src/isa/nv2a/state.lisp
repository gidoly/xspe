;;;; state.lisp - the NV2A machine: the MMIO blocks' registers, PRAMIN, the Kelvin registers, the hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The NV2A's MMIO BAR is 16 MiB of blocks ([XEMU] nv2a_regs.h, nv2a.c). The
;;;; blocks this area describes keep their registers in REGS, one word for each
;;;; register; DEFINE-NV2A-BLOCKS gives each block its slots, and
;;;; DEFINE-NV2A-REGISTERS names the registers:
;;;;
;;;;   (define-nv2a-registers (pfifo-intr-0 pfifo #x100) ...)
;;;;   (nreg pfifo-intr-0)                  ; the word, a place
;;;;
;;;; PRAMIN, the 1 MiB of instance memory (RAMHT, RAMFC, the DMA and graphics
;;;; objects), is RAMIN: a store of this area ([XEMU] nv2a.c keeps it apart from
;;;; RAM; on the hardware it is the top of video memory, *unverified*).
;;;;
;;;; The Kelvin class's method registers are KELVIN (2048 words, method / 4): each
;;;; write is stored before its method's body runs (defkel.lisp). The transform
;;;; program (136 slots of 4 words) and the constants (192 of 4 words) are apart,
;;;; as their methods upload them through load pointers ([XEMU] pgraph.c).

(in-package :isa.nv2a)

;;; ---- the blocks --------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *nv2a-blocks* nil "((name base size slot) ...): the described blocks, SLOT their first word in REGS")
  (defvar *nv2a-other-blocks* nil "((name base size) ...): blocks named but not described")
  (defvar *nv2a-registers* nil "((name block offset) ...)")

  (defun nv2a-block (name)
    (or (find (symbol-name name) *nv2a-blocks* :key (lambda (b) (symbol-name (first b))) :test #'string=)
        (error "the NV2A has no described block ~A" name)))

  (defun nv2a-register-slot (name)
    "the word of register NAME in REGS"
    (let ((r (or (find (symbol-name name) *nv2a-registers* :key (lambda (r) (symbol-name (first r)))
                       :test #'string=)
                 (error "the NV2A has no register ~A" name))))
      (+ (fourth (nv2a-block (second r))) (ash (third r) -2))))

  (defun nv2a-register-offset (name)
    "the byte offset of register NAME in its block"
    (third (find (symbol-name name) *nv2a-registers* :key (lambda (r) (symbol-name (first r))) :test #'string=))))

(defmacro define-nv2a-blocks (&rest blocks)
  "BLOCKS ((name base size) ...): the described blocks, in order, each SIZE bytes of registers at BASE"
  (let ((slot 0) (out nil))
    (dolist (b blocks)
      (push (list (first b) (second b) (third b) slot) out)
      (incf slot (ash (third b) -2)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *nv2a-blocks* ',(nreverse out))
       (defconstant +nv2a-reg-words+ ,slot))))

(defmacro define-nv2a-other-blocks (&rest blocks)
  "BLOCKS ((name base size) ...): blocks of the BAR that this area does not describe"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *nv2a-other-blocks* ',blocks)))

(defmacro define-nv2a-registers (&rest regs)
  "REGS ((name block offset) ...): named registers of the described blocks"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dolist (r ',regs)
       (setq *nv2a-registers* (cons r (remove (symbol-name (first r)) *nv2a-registers*
                                              :key (lambda (x) (symbol-name (first x))) :test #'string=))))))

(defmacro nreg (name)
  "register NAME of the machine NV2A: a place"
  `(aref (nv2a-regs nv2a) ,(nv2a-register-slot name)))

(defmacro nv2a-register-slot* (name)
  "the word of register NAME in REGS: a constant"
  (nv2a-register-slot name))

;; [XEMU] nv2a_regs.h: the BAR's blocks
(define-nv2a-blocks
  (pmc     #x000000 #x1000)
  (pbus    #x001000 #x1000)
  (pfifo   #x002000 #x2000)
  (ptimer  #x009000 #x1000)
  (pfb     #x100000 #x1000)
  (pgraph  #x400000 #x2000)
  (pcrtc   #x600000 #x1000)
  (pramdac #x680000 #x1000))

(define-nv2a-other-blocks
  (prma     #x007000 #x1000)
  (pvideo   #x008000 #x1000)
  (pcounter #x00A000 #x1000)
  (pvpe     #x00B000 #x1000)
  (ptv      #x00D000 #x1000)
  (prmfb    #x0A0000 #x20000)
  (prmvio   #x0C0000 #x1000)
  (pstraps  #x101000 #x1000)
  (prmcio   #x601000 #x1000)
  (prmdio   #x681000 #x1000))

(defconstant +nv2a-pramin+ #x700000)   ; 1 MiB of instance memory
(defconstant +nv2a-user+ #x800000)     ; the channels' windows, #x10000 bytes each
(defconstant +nv2a-ramin-words+ 262144)

;; [XEMU] nv2a_regs.h: the registers with an effect or read by name
(define-nv2a-registers
  (pmc-boot-0 pmc #x000) (pmc-intr-0 pmc #x100) (pmc-intr-en-0 pmc #x140) (pmc-enable pmc #x200)
  (pbus-pci-nv-0 pbus #x800) (pbus-pci-nv-1 pbus #x804) (pbus-pci-nv-2 pbus #x808)
  (pfifo-intr-0 pfifo #x100) (pfifo-intr-en-0 pfifo #x140)
  (pfifo-ramht pfifo #x210) (pfifo-ramfc pfifo #x214) (pfifo-ramro pfifo #x218)
  (pfifo-runout-status pfifo #x400) (pfifo-mode pfifo #x504) (pfifo-dma pfifo #x508)
  (pfifo-push0 pfifo #x1200) (pfifo-push1 pfifo #x1204) (pfifo-put pfifo #x1210) (pfifo-status pfifo #x1214)
  (pfifo-dma-push pfifo #x1220) (pfifo-dma-fetch pfifo #x1224) (pfifo-dma-state pfifo #x1228)
  (pfifo-dma-instance pfifo #x122C) (pfifo-dma-ctl pfifo #x1230)
  (pfifo-dma-put pfifo #x1240) (pfifo-dma-get pfifo #x1244) (pfifo-ref pfifo #x1248)
  (pfifo-dma-subroutine pfifo #x124C) (pfifo-pull0 pfifo #x1250) (pfifo-pull1 pfifo #x1254)
  (pfifo-get pfifo #x1270) (pfifo-engine pfifo #x1280) (pfifo-dma-dcount pfifo #x12A0)
  (pfifo-get-jmp-shadow pfifo #x12A4) (pfifo-rsvd-shadow pfifo #x12A8) (pfifo-data-shadow pfifo #x12AC)
  (ptimer-intr-0 ptimer #x100) (ptimer-intr-en-0 ptimer #x140) (ptimer-numerator ptimer #x200)
  (ptimer-denominator ptimer #x210) (ptimer-time-0 ptimer #x400) (ptimer-time-1 ptimer #x410)
  (ptimer-alarm-0 ptimer #x420)
  (pfb-cfg0 pfb #x200) (pfb-cstatus pfb #x20C) (pfb-wbc pfb #x410)
  (pgraph-intr pgraph #x100) (pgraph-nsource pgraph #x108) (pgraph-intr-en pgraph #x140)
  (pgraph-ctx-control pgraph #x144) (pgraph-ctx-user pgraph #x148)
  (pgraph-ctx-switch1 pgraph #x14C) (pgraph-ctx-switch2 pgraph #x150) (pgraph-ctx-switch3 pgraph #x154)
  (pgraph-ctx-switch4 pgraph #x158) (pgraph-ctx-switch5 pgraph #x15C)
  (pgraph-ctx-cache1 pgraph #x160) (pgraph-ctx-cache2 pgraph #x180) (pgraph-ctx-cache3 pgraph #x1A0)
  (pgraph-ctx-cache4 pgraph #x1C0) (pgraph-ctx-cache5 pgraph #x1E0)
  (pgraph-trapped-addr pgraph #x704) (pgraph-trapped-data-low pgraph #x708)
  (pgraph-surface pgraph #x710) (pgraph-increment pgraph #x71C) (pgraph-fifo pgraph #x720)
  (pgraph-rdi-index pgraph #x750) (pgraph-rdi-data pgraph #x754)
  (pgraph-channel-ctx-table pgraph #x780) (pgraph-channel-ctx-pointer pgraph #x784)
  (pgraph-channel-ctx-trigger pgraph #x788)
  (pcrtc-intr-0 pcrtc #x100) (pcrtc-intr-en-0 pcrtc #x140) (pcrtc-start pcrtc #x800)
  (pcrtc-config pcrtc #x804) (pcrtc-raster pcrtc #x808)
  (pramdac-nvpll-coeff pramdac #x500) (pramdac-mpll-coeff pramdac #x504) (pramdac-vpll-coeff pramdac #x508)
  (pramdac-pll-test-counter pramdac #x514) (pramdac-general-control pramdac #x600))

;;; ---- the machine -------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (= +nv2a-reg-words+ 10240) (error "the NV2A's REGS have ~D words, not 10240" +nv2a-reg-words+)))

(defmacro nv2a-program-words () 544)     ; 136 transform slots of 4 words
(defmacro nv2a-constant-words () 768)    ; 192 transform constants of 4 words
(defmacro nv2a-inline-words () 65536)    ; the words of the draw being collected (inline arrays, elements)

(defstruct (nv2a (:conc-name nv2a-))
  (gfx (make-gfx) :type gfx)
  (regs (make-array 10240 :element-type '(unsigned-byte 32) :initial-element 0)    ; +NV2A-REG-WORDS+
   :type (simple-array (unsigned-byte 32) (10240)))
  (ramin (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (262144)))
  (kelvin (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2048)))
  (program (make-array 544 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (544)))
  (constants (make-array 768 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (768)))
  ;; the draw being collected between BEGIN_END methods: inline array words, or element indices
  (inline (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (65536)))
  (inline-count 0 :type u32)
  ;; the current value of each of the 16 vertex attributes (4 single-float bits each), as the
  ;; immediate methods set them ([XEMU] pgraph.c: 0 position ... 9-12 texture coordinates)
  (attr (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (begin 0 :type u8)                   ; the topology of BEGIN_END while a draw is open, 0 none
  (elements 0 :type u32)               ; element indices collected (in INLINE when ELEMENT-MODE is 1)
  (element-mode 0 :type u8)            ; 0 none, 1 elements, 2 inline array, 3 arrays
  (array-first 0 :type u32) (array-count 0 :type u32)
  ;; z-pass occlusion query pixel counter (CLEAR_REPORT_VALUE / GET_REPORT) and reusable shade state
  ;; for vertex state programs (LAUNCH_TRANSFORM_PROGRAM)
  (zpass-count 0 :type u32)
  (vsh (make-shade) :type shade)
  ;; smooth rasterization bitmask (bit 0 point, bit 1 line, bit 2 polygon), current vertex edge flag,
  ;; and bound state context DMA instance (SET_CONTEXT_DMA_STATE)
  (smooth-flags 0 :type u8)
  (edge-flag 1 :type u8)
  (state-dma 0 :type u32)
  ;; the pusher's stalls ([XEMU] pfifo.c): a flip, a NO_OPERATION trap, a context switch
  (wait-flip 0 :type u8) (wait-nop 0 :type u8) (wait-switch 0 :type u8)
  (core-clock 233333324 :type u32)     ; Hz: [XEMU] nv2a.c's NVPLL at reset
  ;; counts
  (words 0 :type u64) (methods 0 :type u64) (draws 0 :type u64) (clears 0 :type u64) (flips 0 :type u64)
  (refused 0 :type u64) (raster 0 :type u32)
  (said (make-array 2048 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (2048)))
  (said-block (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (said-class (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (256))))

(defmacro nv2a-fill (array n value)
  (let ((a (gensym "A")))
    `(let ((,a ,array)) (dotimes (i ,n) (setf (aref ,a i) ,value)))))

(defmacro nv2a-fill8 (array n) `(nv2a-fill ,array ,n 0))

;;; ---- the hooks: the machine defines them again (README.md) ---------------------------------------

(declaim (notinline nv2a-ram-read32 nv2a-ram-write32 nv2a-ram-size nv2a-event nv2a-clock-ns))

(defun nv2a-ram-read32 (address)
  "the little-endian word at guest physical ADDRESS: the machine defines this again"
  (declare (type u32 address) (ignorable address))
  0)

(defun nv2a-ram-write32 (address value)
  "store VALUE at guest physical ADDRESS: the machine defines this again"
  (declare (type u32 address value) (ignorable address value))
  nil)

(defun nv2a-ram-size ()
  "the RAM's size in bytes: the machine defines this again"
  #x4000000)

(defun nv2a-clock-ns ()
  "the machine's time in nanoseconds, for PTIMER: the machine defines this again"
  0)

(defconstant +nv2a-event-clear+ 1)     ; (gs clear ...) holds the clear
(defconstant +nv2a-event-draw+ 2)      ; (gs draw ...) holds the draw, the state is the draw's
(defconstant +nv2a-event-flip+ 3)      ; (gs flip ...) holds the image shown

(defun nv2a-event (nv2a kind)
  "the event sink: called after each clear, draw and flip. A presenter defines it again."
  (declare (type nv2a nv2a) (type u8 kind) (ignorable nv2a kind))
  nil)

;;; ---- what is not described: counted, named once ---------------------------------------------------

(declaim (notinline nv2a-log-hex))
(defun nv2a-log-hex (prefix x digits suffix)
  "sink for NV2A-SAY-HEX (a machine with a worker thread may defer this to the main thread)"
  (declare (type string prefix suffix) (type u64 x) (type u8 digits))
  (host-write-string prefix) (host-write-hex x digits) (host-write-string suffix) (host-newline)
  nil)

(defun nv2a-say-hex (prefix x digits suffix)
  (declare (type string prefix suffix) (type u64 x) (type u8 digits))
  (nv2a-log-hex prefix x digits suffix)
  nil)
