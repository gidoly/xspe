;; a hand-built command buffer through the command processor (src/isa/pm4/packet.lisp):
;; registers by SET_*_REG and type 0, memory by WRITE_DATA and DMA_DATA, an
;; indirect buffer, draws and a dispatch, fences and the end-of-pipe interrupt,
;; waits that hold and one that does not, NOP forms, an opcode it does not run.

(in-package :isa.pm4)

(defconstant +cb+ #x100000)     ; the command buffer
(defconstant +ib+ #x101000)     ; an indirect buffer
(defconstant +mem+ #x200000)    ; memory the packets write

(defvar *words* nil)
(defun put (&rest ws) (setq *words* (append *words* ws)))
(defun t3 (op &rest body) (apply #'put (pm4-header op (length body)) body))

(defun load-words (at words)
  (loop for w in words for i from 0 do (mem-write 32 (+ at (* 4 i)) w :le))
  (length words))

;; the indirect buffer: a context register and an auto draw
(setq *words* nil)
(t3 #x69 #x08E #xF)                                 ; CB_TARGET_MASK
(t3 #x2D 3 2)                                       ; DRAW_INDEX_AUTO 3
(defparameter *ib-dwords* (load-words +ib+ *words*))

(setq *words* nil)
(t3 #x12 0)                                         ; CLEAR_STATE
(t3 #x69 #x318 #x00012345 #x0000001F #x7FF 0 #x28) ; CB_COLOR0_BASE, PITCH, SLICE, VIEW, INFO (8_8_8_8)
(t3 #x76 #x48 #x00ABCDE0 0)                         ; SPI_SHADER_PGM_LO_VS, HI
(t3 #x79 #x242 4)                                   ; VGT_PRIMITIVE_TYPE: triangle list
(put (logior (ash 1 16) #xA2AA) 7 8)                ; type 0: IA_MULTI_VGT_PARAM and the next
(put #x80000000)                                    ; type 2 filler
(put #xFFFF1000)                                    ; the one-dword NOP
(t3 #x10 #x68750001 0 0)                            ; a NOP with a marker payload
(t3 #x37 #x500 +mem+ 0 #x11111111 #x22222222)       ; WRITE_DATA memory, two dwords
(t3 #x37 #x10500 (+ +mem+ #x10) 0 #xA #xB)          ; WRITE_DATA, one address
(t3 #x37 #x000 #xA08F 0 #x55)                       ; WRITE_DATA register CB_SHADER_MASK
(t3 #x50 (ash 2 29) #xC0C0C0C0 0 (+ +mem+ #x100) 0 32)          ; DMA_DATA fill 32 bytes
(t3 #x50 0 +mem+ 0 (+ +mem+ #x200) 0 8)                         ; DMA_DATA copy 8 bytes
(t3 #x3F +ib+ 0 *ib-dwords*)                        ; INDIRECT_BUFFER
(t3 #x2A 1)                                         ; INDEX_TYPE 32-bit
(t3 #x2F 2)                                         ; NUM_INSTANCES 2
(t3 #x27 36 #x300000 0 36 0)                        ; DRAW_INDEX_2 36 at 300000
(put (pm4-header #x15 4 1) 4 2 1 1)                 ; DISPATCH_DIRECT 4 x 2 x 1 (compute)
(t3 #x3C #x13 (+ +mem+ #x300) 0 0 #xFFFFFFFF 10)    ; WAIT_REG_MEM mem = 0: holds
(t3 #x3C #x13 +mem+ 0 0 #xFFFFFFFF 10)              ; mem = 0: does not hold
(t3 #x3C #x06 #xA08F 0 #x40 #xF0 10)                ; reg & F0 > 40: holds
(t3 #x47 #x504 (+ +mem+ #x400) (logior (ash 1 29) (ash 2 24)) #xF00D 0)   ; EOP: data 32, interrupt
(t3 #x49 #x504 (ash 2 29) (+ +mem+ #x408) 0 #x1 #x2)  ; RELEASE_MEM: data 64, no interrupt
(t3 #x48 #x506 (+ +mem+ #x410) (ash 2 29) #x77)     ; EVENT_WRITE_EOS: store the data
(t3 #x46 #x16)                                      ; EVENT_WRITE
(t3 #x9C 0 0)                                       ; an opcode the processor does not run
(defparameter *cb-dwords* (load-words +cb+ *words*))

(defvar *g* (make-lvp))
(format t "status ~D~%" (pm4-run *g* +cb+ *cb-dwords*))
(format t "packets ~D draws ~D (last ~D indexed ~D, instances ~D, index base ~X type ~D) dispatches ~D (~D ~D ~D)~%"
        (lvp-packets *g*) (lvp-draws *g*) (lvp-draw-count *g*) (lvp-draw-index *g*) (lvp-instances *g*)
        (lvp-index-base *g*) (lvp-index-type *g*) (lvp-dispatches *g*)
        (lvp-dispatch-x *g*) (lvp-dispatch-y *g*) (lvp-dispatch-z *g*))
(format t "unknown ~D waits failed ~D eop ~D irq ~D (pending ~D) events ~D last op ~X~%"
        (lvp-unknown *g*) (lvp-waits-failed *g*) (lvp-eop-count *g*) (lvp-irq-count *g*) (lvp-irq *g*)
        (lvp-event-count *g*) (lvp-last-op *g*))
(format t "regs: CB_COLOR0_BASE ~X PITCH ~X PGM_LO_VS ~X PRIM ~X IA_MULTI ~X ~X CB_TARGET_MASK ~X CB_SHADER_MASK ~X~%"
        (pm4-reg *g* #xA318) (pm4-reg *g* #xA319) (pm4-reg *g* #x2C48) (pm4-reg *g* #xC242)
        (pm4-reg *g* #xA2AA) (pm4-reg *g* #xA2AB) (pm4-reg *g* #xA08E) (pm4-reg *g* #xA08F))
(format t "memory: ~X ~X | ~X | fill ~X ~X ~X | copy ~X ~X | eop ~X | release ~X | eos ~X~%"
        (mem-read 32 +mem+ :le) (mem-read 32 (+ +mem+ 4) :le) (mem-read 32 (+ +mem+ #x10) :le)
        (mem-read 32 (+ +mem+ #x100) :le) (mem-read 32 (+ +mem+ #x11C) :le) (mem-read 32 (+ +mem+ #x120) :le)
        (mem-read 32 (+ +mem+ #x200) :le) (mem-read 32 (+ +mem+ #x204) :le)
        (mem-read 32 (+ +mem+ #x400) :le) (mem-read 64 (+ +mem+ #x408) :le) (mem-read 32 (+ +mem+ #x410) :le))
;; a buffer whose last packet runs past its end
(format t "truncated: status ~D~%" (pm4-run *g* +cb+ 3))
(pm4-clear-state *g*)
(format t "after CLEAR_STATE: CB_COLOR0_BASE ~X PGM_LO_VS ~X~%" (pm4-reg *g* #xA318) (pm4-reg *g* #x2C48))
;; the abstract state derived at the last draw (derive.lisp): target 0, the viewport, the programs
(let ((gfx (lvp-gfx *g*)))
  (format t "derived: rt0 ~X pitch ~D format ~X count ~D, topology ~D, vs ~X ps ~X, index ~X type ~D, draw serial ~D~%"
          (gs attachment 0 address) (gs attachment 0 pitch) (gs color-target 0 format) (gs color-target count)
          (gs primitive topology) (gs program (gfx-code shade-stage vertex) identity) (gs program (gfx-code shade-stage fragment) identity) (gs index address) (gs index type)
          (gs draw serial)))
;; gfx10's packets (gfx10.lisp): VGT_INDEX_TYPE by SET_UCONFIG_REG_INDEX, two context registers from a
;; list by SET_CONTEXT_REG_INDIRECT, a 64-bit wait that holds and one that does not, the user-data
;; register by SET_UCONFIG_REG
(load-words (+ +mem+ #x600) (list #x08E #xC #x08F #x33))
(mem-write 64 (+ +mem+ #x700) #x123456789 :le)
(setq *words* nil)
(t3 #x7A (logior #x20000000 #x243) #x401)                       ; SET_UCONFIG_REG_INDEX: 16-bit indices
(t3 #x9F (+ +mem+ #x600) 0 #x80000000 2)                        ; SET_CONTEXT_REG_INDIRECT, 2 registers
(t3 #x93 #x13 (+ +mem+ #x700) 0 #x23456789 1 #xFFFFFFFF #xFFFFFFFF 10)   ; = #x123456789: holds
(t3 #x93 #x13 (+ +mem+ #x700) 0 0 0 #xFFFFFFFF #xFFFFFFFF 10)            ; = 0: does not hold
(t3 #x79 #x342 #xC7010007)                                      ; SQ_THREAD_TRACE_USERDATA_2
(defparameter *g10-dwords* (load-words +cb+ *words*))
(let ((g (make-lvp)))
  (format t "gfx10: status ~D unknown ~D, index type ~D, CB_TARGET_MASK ~X CB_SHADER_MASK ~X, waits failed ~D, user data ~X~%"
          (pm4-run g +cb+ *g10-dwords*) (lvp-unknown g) (lvp-index-type g) (pm4-reg g #xA08E) (pm4-reg g #xA08F)
          (lvp-waits-failed g) (pm4-reg g +reg-userdata-2+)))

;; core:definsn decoder sanity (type-0, type-2, type-3 NOP/DRAW_INDEX_AUTO/IB, illegal type-1 & unknown op #x9C)
(unless (and (>= (pm4-decode (logior (ash 1 16) #xA2AA)) 0)
             (>= (pm4-decode #x80000000) 0)
             (>= (pm4-decode #xFFFF1000) 0)
             (>= (pm4-decode (pm4-header #x2D 2)) 0)
             (>= (pm4-decode (pm4-header #x3F 3)) 0)
             (/= (pm4-decode #xFFFF1000) (pm4-decode (pm4-header #x2D 2)))
             (= (pm4-decode #x40000000) -1)
             (= (pm4-decode (pm4-header #x9C 2)) -1))
  (error "pm4-decode sanity failed"))
