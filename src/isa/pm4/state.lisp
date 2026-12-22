;;;; state.lisp - the Liverpool machine: its registers, the command processor's own state, its events.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The GPU reads its command buffers and every resource straight from the
;;;; guest's memory (the PS4 has one memory for the CPU and the GPU; its
;;;; addresses are the guest's own, below 2^32 here: src/sys/ps4/params.lisp).
;;;; The state is:
;;;;
;;;;   regs    the last value written to each register of the 64 Ki dword
;;;;           space (regs.lisp names the spaces)
;;;;   gfx     the abstract graphics state the registers derive (docs/gfx.md)
;;;;   draw    what the draw packets set that no register holds (the index
;;;;           buffer's base and size, the instance count) and the last draw
;;;;   irq     interrupts raised and not yet taken by the machine (bit 0: end
;;;;           of pipe, EVENT_WRITE_EOP/RELEASE_MEM with an interrupt); the
;;;;           machine (src/sys/ps4) takes them after each submission
;;;;
;;;; Events. Each draw and dispatch calls (PM4-EVENT lvp kind) once the
;;;; state is that of the draw. Here it does nothing; a consumer (the
;;;; presenter's pair, src/isel/pm4vk*.lisp) defines it again, as the RSX's
;;;; rsx-event (src/isa/rsx/state.lisp).

(in-package :isa.pm4)

(defconstant +lvp-ok+ 0)
(defconstant +lvp-error+ 1)            ; a malformed packet: the buffer's rest is skipped

(defconstant +pm4-event-draw+ 1)
(defconstant +pm4-event-dispatch+ 2)
(defconstant +pm4-event-eop+ 3)
(defconstant +pm4-event-userdata+ 4)    ; SQ_THREAD_TRACE_USERDATA_2 written (packet.lisp)

(defconstant +irq-eop+ 1)              ; the graphics end-of-pipe interrupt (Gnm event #x40)
(defconstant +irq-flip+ 2)

(defstruct (lvp (:conc-name lvp-))
  (regs (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (65536)))
  (gfx (make-gfx) :type gfx)
  (status 0 :type u8)
  (ib-depth 0 :type u8)                  ; indirect buffers being run
  (ib-at (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)   ; the callers' places
   :type (simple-array (unsigned-byte 32) (4)))
  (ib-end (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  ;; draws
  (index-base 0 :type u64)
  (index-size 0 :type u32)
  (index-type 0 :type u32)               ; 0 16-bit, 1 32-bit (VGT_INDEX_TYPE)
  (instances 1 :type u32)
  (draw-count 0 :type u32)               ; the last draw's vertex or index count
  (draw-index 0 :type u1)                ; 1: the last draw was indexed
  (draw-first 0 :type u32)               ; its first index (DRAW_INDEX_OFFSET_2's offset)
  (dispatch-x 0 :type u32) (dispatch-y 0 :type u32) (dispatch-z 0 :type u32)
  (indirect-base 0 :type u64)            ; SET_BASE's (base index 1): the indirect draws' and dispatches' arguments
  ;; the 64 bits one WRITE_DATA last wrote to SQ_THREAD_TRACE_USERDATA_3 at one address (packet.lisp:
  ;; the PS5's flip argument, whose register keeps only the second dword)
  (userdata 0 :type u64)
  (eop-context 0 :type u32)              ; the last RELEASE_MEM's interrupt context (gfx10's dword 7)
  ;; the context registers a context-state push saved (gfx10.lisp), restored by the pop; one level
  (cx-saved (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (1024)))
  (cx-pushed 0 :type u8)
  ;; metadata surfaces (a depth buffer's HTILE) cleared: the addresses a DMA_DATA fill or a compute
  ;; program's buffer store wrote last (pm4-meta-cleared), taken by the next draw whose HTILE is there
  (meta (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8)))
  (meta-next 0 :type u8)
  ;; interrupts not yet taken
  (irq 0 :type u32)
  ;; the GPU's clock (EOP timestamps): the machine sets it before a submission
  (clock 0 :type u64)
  ;; counters
  (packets 0 :type u64)
  (draws 0 :type u64)
  (dispatches 0 :type u64)
  (unknown 0 :type u64)                  ; packets of an opcode the processor does not run
  (refused 0 :type u64)                  ; packets of a known opcode in a form it does not run (skipped)
  (irq-count 0 :type u64)
  (eop-count 0 :type u64)
  (event-count 0 :type u64)
  (waits-failed 0 :type u64)             ; WAIT_REG_MEM whose condition did not hold (not waited for)
  (last-op 0 :type u32)
  (pkt-a 0 :type u32)                    ; current packet body address (definsn executor)
  (pkt-n 0 :type u32))                   ; current packet body dword count (definsn executor)

(declaim (type lvp *lvp*))
(defvar *lvp* (make-lvp))

(defmacro pm4-reg (lvp r) `(aref (lvp-regs ,lvp) ,r))

;;; The context registers' clear state: what CLEAR_STATE loads (and the power-on state here). Not all
;;; zero: the scissors' bottom right corners are 16384 (#x40004000), their WINDOW_OFFSET_DISABLE set,
;;; the viewports' depth range [0, 1], the masks all ones. The values of Sea Islands' clear state as
;;; AMD's clearstate_ci.h (Linux amdgpu, MIT) gives them, from #xA080 on, and shadPS4's
;;; src/video_core/amdgpu/regs.cpp (Regs::SetDefaults, REG_ARRAY_DEFAULT) restates them [SHADPS4].
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *pm4-clear-state-a080*
    '(#x00000000 #x80000000 #x40004000 #xdeadbeef #x00000000 #x40004000 #x00000000
      #x40004000 #x00000000 #x40004000 #x00000000 #x40004000 #xaa99aaaa #x00000000
      #xdeadbeef #xdeadbeef #x80000000 #x40004000 #x00000000 #x00000000 #x80000000
      #x40004000 #x80000000 #x40004000 #x80000000 #x40004000 #x80000000 #x40004000
      #x80000000 #x40004000 #x80000000 #x40004000 #x80000000 #x40004000 #x80000000
      #x40004000 #x80000000 #x40004000 #x80000000 #x40004000 #x80000000 #x40004000
      #x80000000 #x40004000 #x80000000 #x40004000 #x80000000 #x40004000 #x80000000
      #x40004000 #x80000000 #x40004000 #x00000000 #x3f800000 #x00000000 #x3f800000
      #x00000000 #x3f800000 #x00000000 #x3f800000 #x00000000 #x3f800000 #x00000000
      #x3f800000 #x00000000 #x3f800000 #x00000000 #x3f800000 #x00000000 #x3f800000
      #x00000000 #x3f800000 #x00000000 #x3f800000 #x00000000 #x3f800000 #x00000000
      #x3f800000 #x00000000 #x3f800000 #x00000000 #x3f800000 #x00000000 #x3f800000
      #x2a00161a))
  ;; single registers (context offsets)
  (defparameter *pm4-clear-state-singles*
    '((#x000d #x40004000) (#x0083 #x0000ffff) (#x008e #xffffffff) (#x008f #xffffffff) (#x01b6 #x00000002)
      (#x0204 #x00090000) (#x0205 #x00000004) (#x0295 #x00000100) (#x0296 #x00000080) (#x0297 #x00000002)
      (#x02aa #x000000ff) (#x02f7 #x00001000) (#x02f9 #x00000005) (#x02fa #x3f800000) (#x02fb #x3f800000)
      (#x02fc #x3f800000) (#x02fd #x3f800000) (#x030e #xffffffff) (#x030f #xffffffff) (#x0316 #x0000000e)
      (#x0317 #x00000010))))

(defmacro define-pm4-clear-state ()
  `(defun pm4-clear-state (lvp)
     "CLEAR_STATE: the context registers back to their clear state (above)"
     (declare (type lvp lvp))
     (let ((r (lvp-regs lvp)))
       (loop for i from +reg-context+ below (+ +reg-context+ 1024) do (setf (aref r i) 0))
       ,@(loop for v in *pm4-clear-state-a080* for i from #xA080
               collect `(setf (aref r ,i) ,v))
       ,@(mapcar (lambda (s) `(setf (aref r ,(+ #xA000 (first s))) ,(second s))) *pm4-clear-state-singles*))
     nil))
(define-pm4-clear-state)

;;; HTILE fast clears. A depth buffer with an HTILE (DB_Z_INFO.TILE_SURFACE_ENABLE) is cleared by
;;; writing its HTILE words (zmask 0: the tile holds the clear value DB_DEPTH_CLEAR), by a DMA_DATA
;;; fill or a compute program; the depth image is not written. As shadPS4 does (texture_cache.h
;;; IsMetaCleared/TouchMeta/ClearMeta, vk_rasterizer.cpp FillBuffer and IsMetaUpdate [SHADPS4]), a fill or
;;; a buffer store to an address is taken to clear the metadata surface there, and the next draw with
;;; that surface as its HTILE clears its depth (and stencil) attachment to the clear values first.

(defun pm4-meta-cleared (lvp address)
  "the memory at ADDRESS was filled (it may be an HTILE: its surface cleared)"
  (declare (type lvp lvp) (type u64 address))
  (let ((m (lvp-meta lvp)))
    (dotimes (i 8)
      (when (= (aref m i) address) (return-from pm4-meta-cleared nil)))
    (setf (aref m (lvp-meta-next lvp)) address (lvp-meta-next lvp) (mod (+ (lvp-meta-next lvp) 1) 8)))
  nil)

(defun pm4-meta-take (lvp address)
  "1 when the surface whose metadata is at ADDRESS was cleared since its last draw (forgotten now), else 0"
  (declare (type lvp lvp) (type u64 address))
  (let ((m (lvp-meta lvp)))
    (unless (= address 0)
      (dotimes (i 8)
        (when (= (aref m i) address)
          (setf (aref m i) 0)
          (return-from pm4-meta-take 1)))))
  0)

(defun pm4-reset (lvp)
  (declare (type lvp lvp))
  (let ((r (lvp-regs lvp)))
    (dotimes (i 65536) (setf (aref r i) 0)))
  (pm4-clear-state lvp)
  (setf (lvp-status lvp) +lvp-ok+ (lvp-ib-depth lvp) 0 (lvp-index-base lvp) 0 (lvp-index-size lvp) 0
        (lvp-index-type lvp) 0 (lvp-instances lvp) 1 (lvp-irq lvp) 0 (lvp-indirect-base lvp) 0)
  nil)

(declaim (notinline pm4-event))
(defun pm4-event (lvp kind)
  "a draw, dispatch, end-of-pipe or user-data event while the state is that of the event (a consumer defines it again)"
  (declare (type lvp lvp) (type u8 kind) (ignorable lvp kind))
  nil)

(defisa pm4 :width 32 :endian :little :state lvp :insn-bytes :variable
  :doc "AMD PM4 command processor packets (Liverpool gfx7 / gfx10)")
