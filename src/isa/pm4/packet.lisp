;;;; packet.lisp - PM4 packets: the command processor's instructions, and the processor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A command buffer is a sequence of PM4 packets, little-endian dwords. The
;;;; header's bits 31:30 give the type:
;;;;
;;;;   type 0  [15:0] a register, [29:16] count - 1: that many registers from it
;;;;   type 2  a one-dword filler
;;;;   type 3  [15:8] the opcode (IT_*), [29:16] the body's dwords - 1, [1] the
;;;;           shader type (compute), [0] predicated; a NOP of count #x3FFF is
;;;;           one dword
;;;;
;;;; Each type-3 opcode is a (defpm4 NAME OPCODE body): BODY runs with LVP,
;;;; A (the body's address) and N (its dwords) bound; (arg i) reads the
;;;; body's dword I. PM4-RUN runs a buffer to its end; INDIRECT_BUFFER runs
;;;; another (a stack of 4, not recursion: the command processor's own
;;;; nesting, the graphics ring calling an IB which may call one more).
;;;;
;;;; Memory written by packets (WRITE_DATA, EOP fences, DMA_DATA) is the
;;;; guest's. Waits (WAIT_REG_MEM) are not waited for: the processor runs a
;;;; submission whole, at once, so a condition that does not hold now never
;;;; will in it; it is counted (lvp-waits-failed) and the buffer goes on.
;;;;
;;;; Sources: the packet formats of AMD's "Sea Islands" PM4 programming
;;;; (the CP's IT_* opcodes and fields as Mesa's src/amd/common/sid.h
;;;; spells them, MIT) and shadPS4's src/video_core/amdgpu/pm4_cmds.h,
;;;; pm4_opcodes.h and liverpool.cpp [SHADPS4] (facts only, no code).

(in-package :isa.pm4)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *pm4-ops* nil "(name opcode), newest first")
  (defun pm4-op-encoding (opcode)
    (format nil "11 count:14 ~8,'0B r:6 compute:1 pred:1" (logand opcode #xFF))))

(defmacro defpm4 (name opcode &body body)
  (let ((enc (pm4-op-encoding opcode)))
    (setq *pm4-ops* (cons (list name opcode) (remove opcode *pm4-ops* :key #'second)))
    `(definsn pm4 ,name ,enc
       (:asm ,(string-downcase (symbol-name name)) count r compute pred)
       (let ((lvp cpu) (a (lvp-pkt-a cpu)) (n (lvp-pkt-n cpu)))
         (declare (type lvp lvp) (type u32 a n) (ignorable lvp a n))
         (macrolet ((arg (i) `(mem-read 32 (wrap 32 (+ a (* 4 ,i))) :le)))
           ,@body)
         1))))

;; Type-0 (register write), Type-2 (filler), and Type-3 control-flow packets
(definsn pm4 type-0 "00 count:14 reg:16"
  (:asm "type0" reg count)
  (let ((a (lvp-pkt-a cpu)) (n (+ count 1)))
    (declare (type u32 a n))
    (dotimes (i n)
      (when (< (+ reg i) 65536)
        (setf (aref (lvp-regs cpu) (+ reg i)) (mem-read 32 (wrap 32 (+ a (* 4 i))) :le)))))
  1)

(definsn pm4 type-2 "10 pad:30"
  (:asm "type2")
  1)

(definsn pm4 indirect-buffer "11 count:14 00111111 r:6 compute:1 pred:1"
  (:asm "indirect-buffer" count r compute pred)
  1)

(definsn pm4 indirect-buffer-const "11 count:14 00110011 r:6 compute:1 pred:1"
  (:asm "indirect-buffer-const" count r compute pred)
  1)

(definsn pm4 cond-exec "11 count:14 00100010 r:6 compute:1 pred:1"
  (:asm "cond-exec" count r compute pred)
  1)

(defmacro pm4-header (opcode body-dwords &optional (compute 0))
  "a type-3 header"
  `(logior #xC0000000 (ash (- ,body-dwords 1) 16) (ash ,opcode 8) (ash ,compute 1)))

(defmacro pm4-nop-header (body-dwords) `(pm4-header #x10 ,body-dwords))

(defmacro addr64 (lo hi) `(wrap 32 (logior (logand ,lo #xFFFFFFFC) (ash (logand ,hi #xFFFF) 32))))

(defun gpu-write (addr v bytes)
  (declare (type u32 addr bytes) (type u64 v))
  (if (= bytes 8)
      (mem-write 64 addr v :le)
      (mem-write 32 addr (wrap 32 v) :le))
  nil)

(defun eop-signal (lvp addr data-sel int-sel data)
  "an end-of-pipe fence: DATA-SEL says what is written at ADDR, INT-SEL whether the interrupt is raised"
  (declare (type lvp lvp) (type u32 addr data-sel int-sel) (type u64 data))
  (case data-sel
    (1 (gpu-write addr data 4))
    (2 (gpu-write addr data 8))
    ((3 4) (gpu-write addr (lvp-clock lvp) 8)))
  (setf (lvp-eop-count lvp) (+ (lvp-eop-count lvp) 1))
  (unless (= int-sel 0)
    (setf (lvp-irq lvp) (logior (lvp-irq lvp) +irq-eop+) (lvp-irq-count lvp) (+ (lvp-irq-count lvp) 1)))
  (pm4-event lvp +pm4-event-eop+)
  nil)

;;; ---- registers ------------------------------------------------------------------------------

(defun set-regs (lvp base a n)
  "SET_*_REG: the body's first dword is the offset from BASE, the rest the values"
  (declare (type lvp lvp) (type u32 base a n))
  (let ((r (+ base (logand (mem-read 32 a :le) #xFFFF))))
    (declare (type u32 r))
    (loop for i from 1 below n do
      (when (< (+ r i -1) 65536)
        (setf (aref (lvp-regs lvp) (+ r i -1)) (mem-read 32 (wrap 32 (+ a (* 4 i))) :le)))))
  nil)

(defpm4 set-config-reg #x68 (set-regs lvp +reg-config+ a n))
(defpm4 set-context-reg #x69 (set-regs lvp +reg-context+ a n))
(defpm4 set-sh-reg #x76 (set-regs lvp +reg-sh+ a n))
;; SQ_THREAD_TRACE_USERDATA_2 (UCONFIG #x342, Mesa's gfx103.json [MESAREGS]): a register a driver writes
;; its markers to (the PS5's libSceAgc its flips: gfx10.lisp); a write of it is an event
(defpm4 set-uconfig-reg #x79
  (set-regs lvp +reg-uconfig+ a n)
  (let ((r (logand (arg 0) #xFFFF)))
    (when (and (<= r +uconfig-userdata-2+) (< +uconfig-userdata-2+ (+ r n -1)))
      (pm4-event lvp +pm4-event-userdata+))))
(defpm4 clear-state #x12 (pm4-clear-state lvp))
(defpm4 context-control #x28)

;;; ---- draws and dispatches -------------------------------------------------------------------

(defun draw (lvp count indexed &optional (start 0))
  (declare (type lvp lvp) (type u32 count start) (type u1 indexed))
  (setf (lvp-draw-count lvp) count (lvp-draw-index lvp) indexed (lvp-draw-first lvp) start
        (lvp-draws lvp) (+ (lvp-draws lvp) 1))
  (pm4-derive lvp)
  (gfx-draw (lvp-gfx lvp) (if (= indexed 1) (gfx-code draw-kind indexed) (gfx-code draw-kind direct))
            count (lvp-instances lvp) 0 0 0)
  (pm4-trace-draw lvp)
  (pm4-event lvp +pm4-event-draw+)
  nil)

(defpm4 index-base #x26 (setf (lvp-index-base lvp) (addr64 (arg 0) (arg 1))))
(defpm4 index-buffer-size #x13 (setf (lvp-index-size lvp) (arg 0)))
(defpm4 index-type #x2A
  (setf (lvp-index-type lvp) (logand (arg 0) 3) (pm4-reg lvp +vgt-index-type+) (logand (arg 0) 3)))
(defpm4 num-instances #x2F (setf (lvp-instances lvp) (max 1 (arg 0))))
;; max_size, base lo, base hi, count, initiator
(defpm4 draw-index-2 #x27
  (setf (lvp-index-base lvp) (addr64 (arg 1) (arg 2)) (lvp-index-size lvp) (arg 0))
  (draw lvp (arg 3) 1))
;; max_size, offset (indices), count, initiator
(defpm4 draw-index-offset-2 #x35
  (draw lvp (arg 2) 1 (arg 1)))
;; count, initiator
(defpm4 draw-index-auto #x2D (draw lvp (arg 0) 0))
;; x, y, z, initiator. The initiator goes to COMPUTE_DISPATCH_INITIATOR (SH #x2E00: Mesa's gfx103.json
;; [MESAREGS]; RADV writes the register's value into the packet, radv_cmd_buffer.c [MESARADV]), where gfx10's
;; CS_W32_EN [15] is read (src/isel/rdnavk.lisp)
(defpm4 dispatch-direct #x15
  (setf (lvp-dispatch-x lvp) (arg 0) (lvp-dispatch-y lvp) (arg 1) (lvp-dispatch-z lvp) (arg 2)
        (pm4-reg lvp #x2E00) (arg 3) (lvp-dispatches lvp) (+ (lvp-dispatches lvp) 1))
  (pm4-event lvp +pm4-event-dispatch+))
;; base index (1: the draw/dispatch indirect arguments), address lo, hi [SHADPS4] (pm4_cmds.h
;; PM4CmdSetBase, liverpool.cpp SetBase). One base for the draws and the dispatches, whatever the
;; header's shader type: the drivers write it just before the packet that reads it, and not always
;; with that packet's shader type (KytyPS5's agc.cpp [KYTYPS5]: the PS5's DCB sets a dispatch's base
;; with type 1 and dispatches with type 0; RADV sets and dispatches with type 1, radv_cmd_buffer.c
;; [MESAPKT3]; shadPS4's liverpool.cpp keeps one base). KytyPS5's own processor keeps two by type,
;; which a game that sets both and then uses the older would need: *unverified*, not done
(defpm4 set-base #x11
  (when (= (ldb (byte 4 0) (arg 0)) 1)
    (setf (lvp-indirect-base lvp) (addr64 (arg 1) (logand (arg 2) #xFFFF)))))
;; a graphics queue's: data offset (bytes from SET_BASE's address: x, y, z dwords there), initiator
;; [SHADPS4] (pm4_cmds.h PM4CmdDispatchIndirect); a compute queue's (3 dwords): the arguments' address
;; lo, hi, the initiator (KytyPS5's pm4Handlers.cpp, CpOpDispatchIndirect [KYTYPS5])
(defpm4 dispatch-indirect #x16
  (let ((at (if (= n 3) (addr64 (arg 0) (arg 1)) (wrap 32 (+ (lvp-indirect-base lvp) (arg 0))))))
    (setf (lvp-dispatch-x lvp) (mem-read 32 at :le) (lvp-dispatch-y lvp) (mem-read 32 (+ at 4) :le)
          (lvp-dispatch-z lvp) (mem-read 32 (+ at 8) :le) (pm4-reg lvp #x2E00) (arg (- n 1))
          (lvp-dispatches lvp) (+ (lvp-dispatches lvp) 1))
    (pm4-event lvp +pm4-event-dispatch+)))

;; DRAW_INDIRECT (#x24) and DRAW_INDEX_INDIRECT (#x25): data offset (bytes from SET_BASE's
;; address), the base vertex's user-data register (SH offset, 15:0) and for an indexed draw with dword
;; 2's bit 28 the first index's (31:16), the start instance's (dword 2, 15:0), the initiator. The
;; arguments there: vertex count, instance count, first vertex, first instance; or index count,
;; instance count, first index, base vertex, first instance ([SHADPS4] pm4_cmds.h PM4CmdDrawIndirect,
;; DrawIndirectArgs, DrawIndexedIndirectArgs; KytyPS5's CpOpDrawIndirect [KYTYPS5]). The command
;; processor writes the base vertex (an indexed draw's, a draw's first vertex), the first index and the
;; first instance into their registers, register #x280 none (KytyPS5's SH_NOP), then draws with the
;; arguments' instance count. A first vertex is only in its register (DRAW-FIRST is an index's)
(defconstant +sh-none+ #x280)

(defun draw-indirect-reg (lvp loc v)
  (declare (type lvp lvp) (type u32 loc v))
  (unless (or (= loc +sh-none+) (= loc 0)) (setf (pm4-reg lvp (+ +reg-sh+ loc)) v))
  nil)

(defun draw-indirect-at (lvp at w1 w2 indexed)
  "the indirect draw of the arguments at AT, W1 and W2 the packet's register dwords"
  (declare (type lvp lvp) (type u32 at w1 w2) (type u1 indexed))
  (let* ((count (mem-read 32 at :le)) (inst (mem-read 32 (wrap 32 (+ at 4)) :le))
         (fst (mem-read 32 (wrap 32 (+ at 8)) :le))
         (vtx (if (= indexed 1) (mem-read 32 (wrap 32 (+ at 12)) :le) fst))
         (start-inst (mem-read 32 (wrap 32 (+ at (if (= indexed 1) 16 12))) :le))
         (saved (lvp-instances lvp)))
    (draw-indirect-reg lvp (logand w1 #xFFFF) vtx)
    (draw-indirect-reg lvp (logand w2 #xFFFF) start-inst)
    (when (and (= indexed 1) (logbitp 28 w2)) (draw-indirect-reg lvp (ldb (byte 16 16) w1) fst))
    (setf (lvp-instances lvp) (max 1 inst))
    (unless (= inst 0) (draw lvp count indexed (if (= indexed 1) fst 0)))
    (setf (lvp-instances lvp) saved))
  nil)

(defun draw-indirect (lvp a indexed)
  (declare (type lvp lvp) (type u32 a) (type u1 indexed))
  (draw-indirect-at lvp (wrap 32 (+ (lvp-indirect-base lvp) (mem-read 32 a :le)))
                    (mem-read 32 (wrap 32 (+ a 4)) :le) (mem-read 32 (wrap 32 (+ a 8)) :le) indexed))
(defpm4 draw-indirect #x24 (draw-indirect lvp a 0))
(defpm4 draw-index-indirect #x25 (draw-indirect lvp a 1))

;;; ---- memory and synchronisation -------------------------------------------------------------

;; control (dst_sel [11:8]: 0 register, 1/2/5 memory; wr_one_addr [16]), address lo, hi, data...
(defpm4 write-data #x37
  (let* ((c (arg 0)) (dst (ldb (byte 4 8) c)) (one (ldb (byte 1 16) c)))
    (if (= dst 0)
        (progn
          (loop for i from 3 below n do
            (let ((r (+ (logand (arg 1) #xFFFF) (if (= one 1) 0 (- i 3)))))
              (when (< r 65536) (setf (aref (lvp-regs lvp) r) (arg i)))))
          (when (and (= one 1) (= n 5) (= (logand (arg 1) #xFFFF) +reg-userdata-3+))
            (setf (lvp-userdata lvp) (logior (arg 3) (ash (arg 4) 32)))))
        (let ((at (addr64 (arg 1) (arg 2))))
          (loop for i from 3 below n do
            (gpu-write (if (= one 1) at (wrap 32 (+ at (* 4 (- i 3))))) (arg i) 4))))))

;; control (function [2:0], mem_space [4]), address lo, hi, reference, mask, interval
(defpm4 wait-reg-mem #x3C
  (let* ((c (arg 0)) (f (ldb (byte 3 0) c))
         (v (logand (if (= (ldb (byte 1 4) c) 1)
                        (mem-read 32 (addr64 (arg 1) (arg 2)) :le)
                        (aref (lvp-regs lvp) (logand (arg 1) #xFFFF)))
                    (arg 4)))
         (ref (arg 3))
         (ok (case f (0 t) (1 (< v ref)) (2 (<= v ref)) (3 (= v ref)) (4 (/= v ref))
               (5 (>= v ref)) (6 (> v ref)) (otherwise t))))
    (unless ok (setf (lvp-waits-failed lvp) (+ (lvp-waits-failed lvp) 1)))))

;; event control, address lo, (address hi [15:0], int_sel [25:24], data_sel [31:29]), data lo, hi
(defpm4 event-write-eop #x47
  (let ((c (arg 2)))
    (eop-signal lvp (addr64 (arg 1) c) (ldb (byte 3 29) c) (ldb (byte 2 24) c)
                (logior (arg 3) (ash (arg 4) 32)))))

;; event, (dst_sel [17:16], int_sel [26:24], data_sel [31:29]), address lo, hi, data lo, hi
(defpm4 release-mem #x49
  ;; gfx10's has a seventh dword, the interrupt's context (the PS5's: KytyPS5's agc.cpp [KYTYPS5])
  (when (>= n 7) (setf (lvp-eop-context lvp) (arg 6)))
  (let ((c (arg 1)))
    (eop-signal lvp (addr64 (arg 2) (arg 3)) (ldb (byte 3 29) c) (ldb (byte 3 24) c)
                (logior (arg 4) (ash (arg 5) 32)))))

;; event control, address lo, (address hi [15:0], command [31:29]: 2 store the data), data
(defpm4 event-write-eos #x48
  (when (= (ldb (byte 3 29) (arg 2)) 2)
    (gpu-write (addr64 (arg 1) (arg 2)) (arg 3) 4)))

(defpm4 event-write #x46 (setf (lvp-event-count lvp) (+ (lvp-event-count lvp) 1)))

;; control (dst_sel [21:20], src_sel [30:29]: 0 and 3 an address, 1 GDS, 2 the data dword; dst_sel 2
;; nowhere, a prefetch of the source), src lo or data, src hi, dst lo, dst hi, command (byte count
;; [25:0] on gfx9 and later, [20:0] before; the register space SAS [26] and DAS [27]: Mesa's
;; gfx103.json CP_DMA_ME_COMMAND [MESAREGS]). A register's or GDS's end is refused (counted, said)
(defpm4 dma-data #x50
  (let* ((c (arg 0)) (cmd (arg 5)) (src (ldb (byte 2 29) c)) (dst (ldb (byte 2 20) c))
         (count (ldb (byte 26 0) cmd)) (to (addr64 (arg 3) (arg 4))))
    (cond ((and (= dst 2) (= src 3)) nil)
          ((or (= dst 1) (= dst 2) (= src 1) (logtest cmd #x0C000000))
           (setf (lvp-refused lvp) (+ (lvp-refused lvp) 1))
           (say 2 "pm4: dma_data of src " (udec src) " dst " (udec dst) " command " (hex cmd 8) " refused"))
          ((= src 2)
           (say 2 "pm4: fill " (hex to 8) " bytes " (udec count) " with " (hex (arg 1) 8))
           (pm4-meta-cleared lvp to)
           (loop for i from 0 below (floor count 4) do (gpu-write (wrap 32 (+ to (* 4 i))) (arg 1) 4)))
          (t (guest-move to (addr64 (arg 1) (arg 2)) count)))))

;; COPY_DATA (#x40): control (src_sel [3:0]: 0 a register, 1 and 2 memory, 3 GDS, 4 a counter, 5 the
;; immediate, 9 the timestamp; dst_sel [11:8]: 0 a register, 1, 2, 5 memory, 3 GDS; 64 bits [16]),
;; source (address, register or immediate) lo, hi, destination lo, hi (Mesa's sid.h [MESAPKT3]). A
;; counter (4) and the timestamp are the GPU's clock, as the PS5's libSceAgc reads its reference clock
;; by the counter (KytyPS5's CpOpCopyData [KYTYPS5]). GDS is refused (counted, said)
(defpm4 copy-data #x40
  (let* ((c (arg 0)) (src (ldb (byte 4 0) c)) (dst (ldb (byte 4 8) c)) (bytes (if (logbitp 16 c) 8 4))
         (from (addr64 (arg 1) (arg 2))) (to (addr64 (arg 3) (arg 4))))
    (if (or (= (case src ((0 1 2 4 5 9) 1) (otherwise 0)) 0) (= (case dst ((0 1 2 5) 1) (otherwise 0)) 0))
        (progn (setf (lvp-refused lvp) (+ (lvp-refused lvp) 1))
               (say 2 "pm4: copy_data of src " (udec src) " dst " (udec dst) " refused"))
        (let ((v (case src
                   (0 (logior (pm4-reg lvp (logand (arg 1) #xFFFF))
                              (if (= bytes 8) (ash (pm4-reg lvp (logand (+ (arg 1) 1) #xFFFF)) 32) 0)))
                   ((1 2) (if (= bytes 8) (mem-read 64 from :le) (mem-read 32 from :le)))
                   (5 (logior (arg 1) (if (= bytes 8) (ash (arg 2) 32) 0)))
                   (otherwise (lvp-clock lvp)))))
          (if (= dst 0)
              (progn (setf (pm4-reg lvp (logand (arg 3) #xFFFF)) (wrap 32 v))
                     (when (= bytes 8) (setf (pm4-reg lvp (logand (+ (arg 3) 1) #xFFFF)) (wrap 32 (ash v -32)))))
              (gpu-write to v bytes))))))

(defpm4 acquire-mem #x58)
(defpm4 surface-sync #x43)
(defpm4 pfp-sync-me #x42)
;; the context-state operations (KytyPS5's ApplyContextStateOperation [KYTYPS5]): 0 clear (CLEAR_STATE's),
;; 1 push (the context registers saved, one level), 2 pop (restored), 3 push then clear. A push over a
;; push or a pop with none is refused (counted, said)
(defun pm4-context-state (lvp op)
  (declare (type lvp lvp) (type u32 op))
  (let ((r (lvp-regs lvp)) (saved (lvp-cx-saved lvp)))
    (cond ((= op 0) (pm4-clear-state lvp))
          ((or (and (or (= op 1) (= op 3)) (= (lvp-cx-pushed lvp) 1)) (and (= op 2) (= (lvp-cx-pushed lvp) 0)) (> op 3))
           (setf (lvp-refused lvp) (+ (lvp-refused lvp) 1))
           (say 2 "pm4: context state op " (udec op) " refused"))
          ((= op 2)
           (dotimes (i 1024) (setf (aref r (+ +reg-context+ i)) (aref saved i)))
           (setf (lvp-cx-pushed lvp) 0))
          (t
           (dotimes (i 1024) (setf (aref saved i) (aref r (+ +reg-context+ i))))
           (setf (lvp-cx-pushed lvp) 1)
           (when (= op 3) (pm4-clear-state lvp)))))
  nil)

;; A NOP's R (header bits 7:2) of #x1A carries a context-state operation in its first dword (the
;; PS5's libSceAgc, KytyPS5's CpOpContextState [KYTYPS5]): gfx10.lisp's PM4-CONTEXT-STATE
(defpm4 nop #x10
  (when (and (> n 0) (= (ldb (byte 6 2) (mem-read 32 (wrap 32 (- a 4)) :le)) #x1A))
    (pm4-context-state lvp (arg 0))))

