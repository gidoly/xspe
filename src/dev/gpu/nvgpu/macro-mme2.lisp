;;;; macro-mme2.lisp - the 3D and compute engines' macro unit on the GA10F (model :macro :mme2): a call on src/isa/nvmme (model mme2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Switch 2's 3D (AMPERE_B, 0xC797) and compute (AMPERE_COMPUTE_B,
;;;; 0xC7C0) engines run macros on the Turing macro unit (src/isa/nvmme, model mme2):
;;;; the driver uploads Turing macros through 0x45 to 0x48 (in 96-bit
;;;; instruction group units on GA10F, shared across channels of a TSG)
;;;; and calls them with 0xE00 + 2 n on either engine ([SCARLETNX]
;;;; docs/platforms/nx/ounce.md). This file runs calls on both :3d and
;;;; :compute, routing sends, STATE, and DMA/FIFO methods to the calling
;;;; engine. What the unit reaches, as Mesa's simulator of the unit gives
;;;; it ([MESAMME] mme_tu104_sim.c, its state ops and mme_tu104_state_sim,
;;;; which Mesa's hardware tests check on a Turing):
;;;;
;;;;   * the code: the channel's code RAM (regs.lisp), from the word that
;;;;     LOAD_MME_START_ADDRESS_RAM gave the macro (exec.lisp of mme2)
;;;;   * the parameters: LOAD0 and LOAD1 take the call's words in order,
;;;;     from the first. One past the last reads 0, counted in
;;;;     *MME2-PAST-PARAMS* (said once): Mesa's simulator asserts there
;;;;     (HYPOTHESIS)
;;;;   * a send: methods below 0xE00 go to this engine as a method call;
;;;;     from 0xE00 to 0xFFF only the register is set, as on the GM20B (no
;;;;     call starts inside a call; HYPOTHESIS for the Turing unit); from
;;;;     0x1000 up (an increment can take the method past 0xFFF, 14 bits)
;;;;     the send is dropped, counted in *MX-SKIPPED* and said once
;;;;   * STATE reads this engine's register; past 0xFFF it reads 0
;;;;   * the data RAM: 0xC00 words for each channel (HYPOTHESIS: the unit's
;;;;     own RAM, kept with the channel's other state), 0 when the channel
;;;;     opens. DREAD and DWRITE reach it (insn.lisp of mme2 keeps the
;;;;     index below 0xC00). The 3D engine's methods reach it too:
;;;;       SET_MME_DATA_RAM_ADDRESS (0x156) the word that the next ones use
;;;;       MME_DMA_READ (0x157) copies its value's count of words from the
;;;;         GPU address SET_MME_MEM_ADDRESS_A (0x154, bits 16:0 the high
;;;;         word) and _B (0x155) to the data RAM from that word; words past
;;;;         the RAM's end are dropped (counted, said once)
;;;;       MME_DMA_SYNC (0x15C) writes its value to that word (Mesa: the
;;;;         sentinel that says the reads before it are done; each read
;;;;         here is done when its method is)
;;;;       MME_DMA_READ_FIFOED (0x158) the count of words for the barrier
;;;;   * the barrier (EXTENDED 0x1000 1): when MME_DMA_READ_FIFOED's count is
;;;;     not 0, the count's words from SET_MME_MEM_ADDRESS become the call's
;;;;     parameters in place of the ones left (Mesa's
;;;;     mme_tu104_state_sim_barrier, and its hardware test
;;;;     dma_read_fifoed: the call's own parameter is not read). At most
;;;;     1024 words (4 KiB, the FIFO that NVK sets with SET_MME_DATA_FIFO_
;;;;     CONFIG); the rest are dropped (counted, said once)
;;;;
;;;; MME_DMA_WRITE (0x159) and MME_DMA_REDUCTION (0x15A) write memory from
;;;; the data RAM; no source gives their operands yet, so they are counted
;;;; as not described (DEFINE-MX-UNRUN). MME_DMA_SYSMEMBAR (0x15B), MME_DMA_
;;;; WRITE_METHOD_BARRIER (0x37B) and SET_MME_DATA_FIFO_CONFIG (0x15D) order
;;;; work or size the FIFO: every method here is done before the next, so
;;;; they only store their value.
;;;;
;;;; The package names isa.nvmme's symbols in full: the GM20B loads
;;;; model mme and not model mme2.

(in-package :dev.gpu.nvgpu)

(defconstant +mme2-fifo-words+ 4096)    ; SET_MME_DATA_FIFO_CONFIG SIZE_16KB
(defconstant +mme2-depth+ 4)            ; max nested MME2 macro executions

(declaim (type (simple-array isa.nvmme:mme2 (4)) *mx-mme2-pool*)
         (type isa.nvmme:mme2 *mx-mme2*)
         (type (unsigned-byte 32) *mx-mme2-ch* *mx-mme2-next* *mx-mme2-n* *mx-mme2-fifo-idx* *mx-mme2-fifo-n*
               *mx-mme2-depth* *mx-mme2-fifo-slot*)
         (type (simple-array (unsigned-byte 32) (128)) *mx-mme2-fifo-qn*)
         (type (simple-array (unsigned-byte 32) (16384)) *mx-mme2-fifo-pool*)
         (type (simple-array (unsigned-byte 32) (524288)) *mx-mme2-fifo-q*)
         (type (simple-array (unsigned-byte 32) (393216)) *mx-mme2-dram*))
(defparameter *mx-mme2-pool* (let ((v (make-array 4))) (dotimes (i 4 v) (setf (aref v i) (isa.nvmme:make-mme2)))))
(defparameter *mx-mme2* (aref *mx-mme2-pool* 0)) ; active unit (top-level slot 0 when idle)
(defparameter *mx-mme2-ch* 0)           ; the channel of the call that runs
(defparameter *mx-mme2-next* 0)         ; its next parameter
(defparameter *mx-mme2-n* 0)            ; its parameters
(defparameter *mx-mme2-fifo-idx* 0)     ; next word to drain from active FIFO slot
(defparameter *mx-mme2-fifo-n* 0)       ; the barrier's words
(defparameter *mx-mme2-depth* 0)        ; active macro nesting depth (0 when idle)
(defparameter *mx-mme2-fifo-slot* 0)    ; active FIFO slice in *mx-mme2-fifo-pool*
(defparameter *mx-mme2-fifo-qn* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-mme2-fifo-pool* (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-mme2-fifo-q* (make-array 524288 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-mme2-dram* (make-array 393216 :element-type '(unsigned-byte 32) :initial-element 0))

(defmacro mx-mme2-dram (ch i) `(aref *mx-mme2-dram* (+ (* ,ch isa.nvmme:+mme2-dram-words+) ,i)))
(defmacro mx-mme2-fifo-word (i) `(aref *mx-mme2-fifo-pool* (+ (* *mx-mme2-fifo-slot* +mme2-fifo-words+) ,i)))
(defmacro mx-mme2-fifo-q (ch i) `(aref *mx-mme2-fifo-q* (+ (* ,ch +mme2-fifo-words+) ,i)))

(declaim (type (unsigned-byte 8) *mx-mme2-comp*))
(defparameter *mx-mme2-comp* 0)          ; 0: :3d engine, 1: :compute engine
(defun mx-mme2-mem-address (ch comp)
  "SET_MME_MEM_ADDRESS_A and _B of channel CH on engine COMP (0 :3d, 1 :compute): a GPU address"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) comp))
  (if (= comp 1)
      (logior (ash (mxf :compute set-mme-mem-address-a upper (reg-comp ch set-mme-mem-address-a)) 32)
              (reg-comp ch set-mme-mem-address-b))
      (logior (ash (mxf :3d set-mme-mem-address-a upper (reg-3d ch set-mme-mem-address-a)) 32)
              (reg-3d ch set-mme-mem-address-b))))

(defun mx-mme2-skip (bit)
  "a word that the unit drops: counted in *MX-SKIPPED*, said once"
  (declare (type (unsigned-byte 8) bit))
  (setq *mx-skipped* (+ *mx-skipped* 1))
  (when (mx-say-once bit)
    (case bit
      (20 (say 0 "maxwell: a macro sends to a method past 0xFFF: the send is dropped"))
      (21 (say 0 "maxwell: MME_DMA_READ past the end of the macro data RAM: those words are dropped"))
      (otherwise (say 0 "maxwell: a macro barrier of more than " (udec +mme2-fifo-words+)
                      " FIFO words: the words past them are dropped"))))
  nil)

;;; ---- what a macro reaches ---------------------------------------------------------------------------------------

(defun isa.nvmme:mme2-fetch (word)
  (declare (type (unsigned-byte 32) word))
  (mx-mme-code *mx-mme2-ch* word))

(defun isa.nvmme:mme2-param ()
  (cond ((< *mx-mme2-fifo-idx* *mx-mme2-fifo-n*)
         (prog1 (mx-mme2-fifo-word *mx-mme2-fifo-idx*)
           (setq *mx-mme2-fifo-idx* (+ *mx-mme2-fifo-idx* 1))))
        ((< *mx-mme2-next* *mx-mme2-n*)
         (prog1 (mx-mme-param *mx-mme2-ch* *mx-mme2-next*) (setq *mx-mme2-next* (+ *mx-mme2-next* 1))))
        (t (setq isa.nvmme:*mme2-past-params* (+ isa.nvmme:*mme2-past-params* 1))
           (when (mx-say-once 23)
             (say 0 "maxwell: a macro reads a parameter past its call's last: it reads 0"))
           0)))

(defun isa.nvmme:mme2-send (method value)
  (declare (type (unsigned-byte 32) method value))
  (if (= *mx-mme2-comp* 1)
      (cond ((>= method +compute-regs+) (mx-mme2-skip 20))
            ((>= method (mxr :compute call-mme-macro)) (setf (mx-rcomp *mx-mme2-ch* method) value))
            (t (mx-compute-method *mx-mme2-ch* method value 1)))
      (cond ((>= method +m3d-regs+) (mx-mme2-skip 20))
            ((>= method (mxr :3d call-mme-macro)) (setf (mx-r3d *mx-mme2-ch* method) value))
            (t (mx-3d-method *mx-mme2-ch* method value 1))))
  nil)

(defun isa.nvmme:mme2-state (method)
  (declare (type (unsigned-byte 32) method))
  (if (= *mx-mme2-comp* 1)
      (if (< method +compute-regs+) (mx-rcomp *mx-mme2-ch* method) 0)
      (if (< method +m3d-regs+) (mx-r3d *mx-mme2-ch* method) 0)))

(defun isa.nvmme:mme2-dread (index)
  (declare (type (unsigned-byte 32) index))
  (mx-mme2-dram *mx-mme2-ch* index))

(defun isa.nvmme:mme2-dwrite (index value)
  (declare (type (unsigned-byte 32) index value))
  (setf (mx-mme2-dram *mx-mme2-ch* index) value)
  nil)

(defun isa.nvmme:mme2-barrier ()
  (let* ((ch *mx-mme2-ch*)
         (qn (aref *mx-mme2-fifo-qn* ch)))
    (declare (type (unsigned-byte 32) ch qn))
    (if (> qn 0)
        (progn
          (if (= *mx-mme2-comp* 1)
              (setf (reg-comp ch mme-dma-read-fifoed) 0)
              (setf (reg-3d ch mme-dma-read-fifoed) 0))
          (dotimes (i qn) (setf (mx-mme2-fifo-word i) (mx-mme2-fifo-q ch i)))
          (setf (aref *mx-mme2-fifo-qn* ch) 0)
          (setq *mx-mme2-fifo-idx* 0 *mx-mme2-fifo-n* qn))
        (let ((n (if (= *mx-mme2-comp* 1)
                     (reg-comp ch mme-dma-read-fifoed)
                     (reg-3d ch mme-dma-read-fifoed)))
              (a (mx-mme2-mem-address ch *mx-mme2-comp*)))
          (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) a))
          (when (> n 0)
            (if (= *mx-mme2-comp* 1)
                (setf (reg-comp ch mme-dma-read-fifoed) 0)
                (setf (reg-3d ch mme-dma-read-fifoed) 0))
            (when (> n +mme2-fifo-words+)
              (mx-mme2-skip 22)
              (setq n +mme2-fifo-words+))
            (dotimes (i n) (setf (mx-mme2-fifo-word i) (mx-read32 (+ a (* i 4)))))
            (setq *mx-mme2-fifo-idx* 0 *mx-mme2-fifo-n* n)))))
  nil)

;;; ---- the data RAM's methods -------------------------------------------------------------------------------------

(defun mx-mme2-dma-read (ch w a v)
  "copy V words from GPU address A to channel CH's data RAM starting at word W"
  (declare (type (unsigned-byte 32) ch w v) (type (unsigned-byte 64) a))
  (dotimes (k v)
    (if (< (+ w k) isa.nvmme:+mme2-dram-words+)
        (setf (mx-mme2-dram ch (+ w k)) (mx-read32 (+ a (* k 4))))
        (progn (mx-mme2-skip 21) (return))))
  nil)

(defun mx-mme2-dma-read-fifoed (ch comp v)
  "append V words from SET_MME_MEM_ADDRESS of channel CH on engine COMP into channel CH's queued FIFO buffer"
  (declare (type (unsigned-byte 32) ch v) (type (unsigned-byte 8) comp))
  (when (> v 0)
    (let* ((a (mx-mme2-mem-address ch comp))
           (q (aref *mx-mme2-fifo-qn* ch))
           (room (- +mme2-fifo-words+ q))
           (n v))
      (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) q room n))
      (when (> n room)
        (mx-mme2-skip 22)
        (setq n room))
      (dotimes (i n)
        (setf (mx-mme2-fifo-q ch (+ q i)) (mx-read32 (+ a (* i 4)))))
      (setf (aref *mx-mme2-fifo-qn* ch) (+ q n))))
  nil)

(defun mx-mme2-dma-sync (ch w v)
  "write sentinel V to channel CH's data RAM at word W"
  (declare (type (unsigned-byte 32) ch w v))
  (if (< w isa.nvmme:+mme2-dram-words+)
      (setf (mx-mme2-dram ch w) v)
      (mx-mme2-skip 21))
  nil)

(defmethod-mx :3d mme-dma-read (ch v i last)
  (mx-mme2-dma-read ch (reg-3d ch set-mme-data-ram-address) (mx-mme2-mem-address ch 0) v))

(defmethod-mx :3d mme-dma-read-fifoed (ch v i last)
  (mx-mme2-dma-read-fifoed ch 0 v))

(defmethod-mx :3d mme-dma-sync (ch v i last)
  (mx-mme2-dma-sync ch (reg-3d ch set-mme-data-ram-address) v))

(define-mx-unrun :3d mme-dma-write mme-dma-reduction)

(defmethod-mx :compute mme-dma-read (ch v i last)
  (mx-mme2-dma-read ch (reg-comp ch set-mme-data-ram-address) (mx-mme2-mem-address ch 1) v))

(defmethod-mx :compute mme-dma-read-fifoed (ch v i last)
  (mx-mme2-dma-read-fifoed ch 1 v))

(defmethod-mx :compute mme-dma-sync (ch v i last)
  (mx-mme2-dma-sync ch (reg-comp ch set-mme-data-ram-address) v))

(defmethod-mx :compute load-mme-instruction-ram-pointer (ch v i last) (mx-mme-set-ptr ch v))
(defmethod-mx :compute load-mme-instruction-ram (ch v i last) (mx-mme-load-code ch v))
(defmethod-mx :compute load-mme-start-address-ram-pointer (ch v i last) (mx-mme-set-start-ptr ch v))
(defmethod-mx :compute load-mme-start-address-ram (ch v i last) (mx-mme-load-start ch v))

(defmethod-mx :compute (call-mme-macro 512) (ch v i last)
  (mx-mme-collect-param ch v i 1))

(define-mx-unrun :compute mme-dma-write mme-dma-reduction)

;;; ---- a call -----------------------------------------------------------------------------------------------------

(defun mx-macro-run-in (ch index n comp)
  "macro INDEX of channel CH over its N parameters on engine COMP (0 3D, 1 compute), re-entrancy safe"
  (declare (type (unsigned-byte 32) ch index n) (type (unsigned-byte 8) comp))
  (when (>= *mx-mme2-depth* +mme2-depth+)
    (setq *mx-skipped* (+ *mx-skipped* 1))
    (return-from mx-macro-run-in nil))
  (let* ((d *mx-mme2-depth*)
         (cpu (aref *mx-mme2-pool* d))
         (prev-cpu *mx-mme2*)
         (prev-ch *mx-mme2-ch*)
         (prev-comp *mx-mme2-comp*)
         (prev-next *mx-mme2-next*)
         (prev-n *mx-mme2-n*)
         (prev-fidx *mx-mme2-fifo-idx*)
         (prev-fn *mx-mme2-fifo-n*)
         (prev-fslot *mx-mme2-fifo-slot*)
         (prev-steps isa.nvmme:*mme2-steps*))
    (declare (type (unsigned-byte 32) d prev-ch prev-next prev-n prev-fidx prev-fn prev-fslot prev-steps)
             (type (unsigned-byte 8) prev-comp)
             (type isa.nvmme:mme2 cpu prev-cpu))
    (setq *mx-mme2-depth* (+ d 1)
          *mx-mme2* cpu
          *mx-mme2-fifo-slot* d
          *mx-mme2-ch* ch
          *mx-mme2-comp* comp
          *mx-mme2-next* 0
          *mx-mme2-n* n
          *mx-mme2-fifo-idx* 0
          *mx-mme2-fifo-n* 0
          *mx-macros* (+ *mx-macros* 1))
    (isa.nvmme:mme2-start cpu (mx-mme-start ch index))
    (isa.nvmme:mme2-run cpu)
    (setq *mx-mme2* prev-cpu
          *mx-mme2-ch* prev-ch
          *mx-mme2-comp* (if (> d 0) prev-comp 0)
          *mx-mme2-next* prev-next
          *mx-mme2-n* prev-n
          *mx-mme2-fifo-idx* prev-fidx
          *mx-mme2-fifo-n* prev-fn
          *mx-mme2-fifo-slot* prev-fslot
          *mx-mme2-depth* d)
    (when (> d 0)
      (setq isa.nvmme:*mme2-steps* prev-steps)))
  nil)

(defun mx-macro-run (ch index n)
  "macro INDEX of channel CH over its N parameters"
  (declare (type (unsigned-byte 32) ch index n))
  (mx-macro-run-in ch index n 0))

(defun mx-macro-channel-reset (ch)
  "channel CH's data RAM and queued FIFO: 0"
  (declare (type (unsigned-byte 32) ch))
  (setf (aref *mx-mme2-fifo-qn* ch) 0)
  (dotimes (i isa.nvmme:+mme2-dram-words+) (setf (mx-mme2-dram ch i) 0))
  nil)

(defun mx-macro-counts-reset ()
  "the unit's counts as at power on"
  (setq *mx-mme2-depth* 0 *mx-mme2-fifo-slot* 0 *mx-mme2* (aref *mx-mme2-pool* 0))
  (dotimes (ch +channels+) (setf (aref *mx-mme2-fifo-qn* ch) 0))
  (isa.nvmme:mme2-counts-reset)
  nil)
