;;;; agcdcb.lisp - libSceAgc's draw command buffer: the packets its Dcb and Cb functions write, the submission.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each function writes into a command buffer (agc.lisp's AGC-ALLOC) the
;;;; packets KytyPS5's src/libs/agc.cpp writes for it [KYTYPS5], whose
;;;; dwords are the PS5 driver's as KytyPS5 has reconstructed them: their
;;;; layouts rest on it alone (*unverified* where Mesa's sid.h [MESADEV] has
;;;; no such packet: the indirect register sets #x63, #x64, #x9F, the
;;;; markers' NOPs with their kind in the header's bits 7:2, the driver's
;;;; tags in SQ_THREAD_TRACE_USERDATA_2). The command processor that runs
;;;; them is src/isa/pm4's; a submission runs at once (src/sys/ps5/gpu.lisp),
;;;; then its end-of-pipe interrupt is the graphics event of the queues that
;;;; added it (sceAgcDriverAddEqEvent). Each function returns the packet's
;;;; address, or 0 when the buffer has no room.

(in-package :sys.ps5)

(defconstant +agc-r-push-marker+ #x0B)
(defconstant +agc-r-pop-marker+ #x0C)
(defconstant +userdata-2+ #x342)                    ; SQ_THREAD_TRACE_USERDATA_2 (UCONFIG)
(defconstant +tag-wait-flip-done+ #xCB000000)
(defconstant +tag-reset-queue+ #xCE000000)
(defconstant +agc-filter-graphics+ #xFFF2)          ; EVFILT_GRAPHICS, -14 (the PS4's Gnm's too)
(defconstant +agc-error-invalid-packet+ #x8A6C000C)  ; AGC_ERROR_INVALID_PACKET (agc.cpp)

;;; ---- registers ----------------------------------------------------------------------------------

;; (buffer, ShaderRegister *regs, count): the registers from the list, by the indirect set of their
;; space: context #x9F, SH #x63, UCONFIG #x64
(defun agc-regs-indirect (buf regs n op)
  (declare (type u64 buf regs n op))
  (let ((p (agc-alloc buf 5)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 5 op)) (agc-w p 1 (logand regs #xFFFFFFFC)) (agc-w p 2 (ash regs -32))
      (agc-w p 3 #x80000000) (agc-w p 4 (logand n #x3FFF)))
    p))
(defhle "libSceAgc" "sceAgcDcbSetCxRegistersIndirect" :ret :addr :args ((buf :addr) (regs :addr) (n :u32)) (agc-regs-indirect buf regs n #x9F))
(defhle "libSceAgc" "sceAgcDcbSetShRegistersIndirect" :ret :addr :args ((buf :addr) (regs :addr) (n :u32)) (agc-regs-indirect buf regs n #x63))
(defhle "libSceAgc" "sceAgcDcbSetUcRegistersIndirect" :ret :addr :args ((buf :addr) (regs :addr) (n :u32)) (agc-regs-indirect buf regs n #x64))

;; their patches (packet, ...) -> 0, or a packet not of that set: invalid packet. The address: dword 1's
;; bits 1:0 kept; the count: N more registers, in dword 4's 13:0
(defun agc-indirect-patch-address (cmd regs op)
  (declare (type u64 cmd regs op))
  (if (/= (ldb (byte 8 8) (mem-read 32 cmd :le)) op)
      +agc-error-invalid-packet+
      (progn
        (mem-write 32 (+ cmd 4) (logior (logand (mem-read 32 (+ cmd 4) :le) 3) (logand regs #xFFFFFFFC)) :le)
        (mem-write 32 (+ cmd 8) (ldb (byte 32 32) regs) :le)
        0)))
(defun agc-indirect-patch-add (cmd n op)
  (declare (type u64 cmd n op))
  (if (/= (ldb (byte 8 8) (mem-read 32 cmd :le)) op)
      +agc-error-invalid-packet+
      (let ((w (mem-read 32 (+ cmd 16) :le)))
        (mem-write 32 (+ cmd 16) (logior (logand w #xFFFFC000) (logand (+ w n) #x3FFF)) :le)
        0)))
(defhle "libSceAgc" "sceAgcSetCxRegIndirectPatchSetAddress" :ret :i32 :args ((cmd :addr) (regs :addr)) (agc-indirect-patch-address cmd regs #x9F))
(defhle "libSceAgc" "sceAgcSetShRegIndirectPatchSetAddress" :ret :i32 :args ((cmd :addr) (regs :addr)) (agc-indirect-patch-address cmd regs #x63))
(defhle "libSceAgc" "sceAgcSetUcRegIndirectPatchSetAddress" :ret :i32 :args ((cmd :addr) (regs :addr)) (agc-indirect-patch-address cmd regs #x64))
(defhle "libSceAgc" "sceAgcSetCxRegIndirectPatchAddRegisters" :ret :i32 :args ((cmd :addr) (n :u32)) (agc-indirect-patch-add cmd (logand n #xFFFFFFFF) #x9F))
(defhle "libSceAgc" "sceAgcSetShRegIndirectPatchAddRegisters" :ret :i32 :args ((cmd :addr) (n :u32)) (agc-indirect-patch-add cmd (logand n #xFFFFFFFF) #x63))
(defhle "libSceAgc" "sceAgcSetUcRegIndirectPatchAddRegisters" :ret :i32 :args ((cmd :addr) (n :u32)) (agc-indirect-patch-add cmd (logand n #xFFFFFFFF) #x64))

;; (buffer, offset, *values, count): SET_SH_REG of the values
(defhle "libSceAgc" "sceAgcCbSetShRegisterRangeDirect" :ret :addr :args ((buf :addr) (off :u32) (values :addr) (n :u32))
  (let ((p (agc-alloc buf (+ n 2))))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 (+ n 2) #x76)) (agc-w p 1 (logand off #xFFFF))
      (dotimes (i n)
        (mem-write 32 (+ p 8 (* 4 i)) (if (= values 0) 0 (mem-read 32 (+ values (* 4 i)) :le)) :le)))
    p))

;;; ---- markers and events -------------------------------------------------------------------------

;; (buffer, string, colour): a NOP of the marker kind holding the string and its NUL; the pop a NOP
;; of the other kind. The ACB's (agcacb.lisp) the same packets
(defun agc-push-marker (buf str)
  (declare (type u64 buf str))
  (let* ((len (if (= str 0) 1 (+ 1 (os.orbis::c-strlen str)))) (dw (+ 1 (max 1 (floor (+ len 3) 4))))
         (p (agc-alloc buf dw)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 dw #x10 +agc-r-push-marker+))
      (dotimes (i (1- dw)) (mem-write 32 (+ p 4 (* 4 i)) 0 :le))
      (unless (= str 0) (dotimes (i len) (mem-write 8 (+ p 4 i) (mem-read 8 (+ str i) :le) :le))))
    p))
(defun agc-pop-marker (buf)
  (declare (type u64 buf))
  (let ((p (agc-alloc buf 2)))
    (unless (= p 0) (agc-w p 0 (agc-pm4 2 #x10 +agc-r-pop-marker+)) (agc-w p 1 0))
    p))
(defhle "libSceAgc" "sceAgcDcbPushMarker" :ret :addr :args ((buf :addr) (str :addr) (color :u32)) (agc-push-marker buf str))
(defhle "libSceAgc" "sceAgcDcbPopMarker" :ret :addr :args ((buf :addr)) (agc-pop-marker buf))

;; (buffer, event type, address): EVENT_WRITE; types 7, 15, 16 with event index 4, #x38 and #x39 with an
;; address (event index 1)
(defhle "libSceAgc" "sceAgcDcbEventWrite" :ret :addr :args ((buf :addr) (type :u8) (addr :addr))
  (let* ((t6 (logand type #x3F)) (addressed (= (logand type #xFE) #x38)) (p (agc-alloc buf (if addressed 4 2))))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 (if addressed 4 2) #x46))
      (cond ((or (= t6 7) (= t6 15) (= t6 16)) (agc-w p 1 (logior #x400 t6)))
            (addressed (agc-w p 1 (logior #x100 t6)) (agc-w p 2 (logand addr #xFFFFFFF8)) (agc-w p 3 (ash addr -32)))
            (t (agc-w p 1 t6))))
    p))

;; (buffer, engine, cb_db_op, gcr_cntl, base, size in bytes, poll cycles): ACQUIRE_MEM, 8 dwords; a DB
;; flush (cb_db_op bit 26) over the whole address space. The ACB's (engine 0, cb_db_op 0) the same
(defun agc-acquire-mem (buf engine op gcr base size poll)
  (declare (type u64 buf engine op gcr base size poll))
  (let ((p (agc-alloc buf 8)))
    (unless (= p 0)
      (let* ((db (logbitp 26 op)) (op2 (if db (logior op #x4000) op)) (va (if db #x100 base))
             (sz (if db #xFFFFFFFFFFFF size)) (g (if db (logior (logand gcr #xFFFFEFF4) (min (logand gcr 3) 1)) gcr))
             (units (ash (min (+ (logand (+ (logand va #xFF) sz) #xFFFFFFFFFFFF) #xFF)
                              (- #xFFFFFFFFFF00 va))
                         -8))
             (g2 (logior g (ash (logand g #x4000) 1))))
        (agc-w p 0 (agc-pm4 8 #x58)) (agc-w p 1 (logior (ash (logand engine 1) 31) (logand op2 #x06007FC0)))
        (agc-w p 2 units) (agc-w p 3 (logand (ash units -32) #xFF)) (agc-w p 4 (ash va -8)) (agc-w p 5 (ash va -40))
        (agc-w p 6 (min (ash (logand poll #xFFFFFFFF) -4) #xFFFF)) (agc-w p 7 (logand g2 #x7FFFF))))
    p))
(defhle "libSceAgc" "sceAgcDcbAcquireMem" :ret :addr :args ((buf :addr) (engine :u8) (op :u32) (gcr :u32) (base :addr) (size :u64) (poll-cycles :u32))
  (agc-acquire-mem buf (logand engine #xFF) (logand op #xFFFFFFFF) (logand gcr #xFFFFFFFF) base size (stack-arg 0)))

;;; ---- draws and dispatches -----------------------------------------------------------------------

;; (buffer, index size, cache policy): VGT_INDEX_TYPE by SET_UCONFIG_REG_INDEX
(defun agc-index-size (buf size policy)
  (declare (type u64 buf size policy))
  (let ((p (agc-alloc buf 3)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 3 #x7A)) (agc-w p 1 (logior #x20000000 #x243))
      (agc-w p 2 (logior #x400 (logand size 3) (ash (logand policy 3) 6))))
    p))
(defhle "libSceAgc" "sceAgcDcbSetIndexSize" :ret :addr :args ((buf :addr) (size :u8) (policy :u8)) (agc-index-size buf size policy))
;; KytyPS5's AgcDcbSetIndexSize_0600, NID -KRzWekV120 [KYTYPS5]: the same packet, a fourth argument's bit 0
;; in the word's bit 14 (*unverified*)
(defhle "libSceAgc" "#-KRzWekV120" :ret :addr :args ((buf :addr) (size :u8) (policy :u8) (extra :u8))
  (let ((p (agc-index-size buf size policy)))
    (unless (= p 0) (agc-w p 2 (logior (mem-read 32 (+ p 8) :le) (ash (logand extra 1) 14))))
    p))
(defhle "libSceAgc" "sceAgcDcbSetNumInstances" :ret :addr :args ((buf :addr) (n :u32))
  (let ((p (agc-alloc buf 2)))
    (unless (= p 0) (agc-w p 0 (agc-pm4 2 #x2F)) (agc-w p 1 n))
    p))
;; (buffer, index count, index address, modifier): DRAW_INDEX_2; the initiator's bit 5 from the
;; modifier's bit 8 unless its bit 32 is set
(defhle "libSceAgc" "sceAgcDcbDrawIndex" :ret :addr :args ((buf :addr) (count :u32) (addr :addr) (modifier :u64))
  (let ((p (agc-alloc buf 6)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 6 #x27)) (agc-w p 1 (if (= count 0) 1 count)) (agc-w p 2 addr) (agc-w p 3 (ash addr -32))
      (agc-w p 4 count) (agc-w p 5 (if (logbitp 32 modifier) 0 (logand (ash (wrap 32 modifier) -3) #x20))))
    p))
;; (buffer, x, y, z, modifier): DISPATCH_DIRECT
(defhle "libSceAgc" "sceAgcCbDispatch" :ret :addr :args ((buf :addr) (x :u32) (y :u32) (z :u32) (modifier :u32))
  (let ((p (agc-alloc buf 5)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 5 #x15)) (agc-w p 1 x) (agc-w p 2 y) (agc-w p 3 z)
      (agc-w p 4 (logior (logand modifier #xA038) #x41)))
    p))

;; A draw modifier (u64). The initiator of an indexed draw: 0 with bit 32, else the modifier's bit 8
;; at bit 5; of an indirect draw the same with bit 1 (SOURCE_SELECT auto index) set. An indirect draw's
;; two user-data registers (SH offsets) where the command processor writes the arguments it reads:
;; base vertex (dword 1, 15:0) from bit 0, the SGPR base + bits 13:9 (else #x280: none), and for an
;; indexed draw with bit 1 the first index's (dword 1, 31:16) from bits 18:14; start instance (dword
;; 2, 15:0) from bit 2, bits 23:19. The SGPR base is #x8C, #x10C for the stages 3 and 5 of bits 31:29
(defconstant +agc-sh-none+ #x280)

(defun agc-draw-initiator (modifier)
  (declare (type u64 modifier))
  (if (logbitp 32 modifier) 0 (logand (ash (logand modifier #xFFFFFFFF) -3) #x20)))

(defun agc-sgpr-base (modifier)
  (declare (type u64 modifier))
  (let ((stage (ldb (byte 3 29) modifier)))
    (if (or (= stage 3) (= stage 5)) #x10C #x8C)))

(defun agc-indirect-locations (modifier indexed)
  "the indirect draw's dwords 1 and 2 (base vertex, first index, start instance registers) as one u64"
  (declare (type u64 modifier indexed))
  (let* ((base (agc-sgpr-base modifier))
         (vtx (if (logbitp 0 modifier) (+ base (ldb (byte 5 9) modifier)) +agc-sh-none+))
         (inst (if (logbitp 2 modifier) (+ base (ldb (byte 5 19) modifier)) +agc-sh-none+))
         (idx (if (and (= indexed 1) (logbitp 1 modifier)) (ash (+ base (ldb (byte 5 14) modifier)) 16) 0)))
    (logior vtx idx (ash inst 32))))

;; (buffer, data offset, modifier): DRAW_INDIRECT (#x24); its arguments at the draw base of SET_BASE
;; + the offset
(defhle "libSceAgc" "sceAgcDcbDrawIndirect" :ret :addr :args ((buf :addr) (off :u32) (modifier :u64))
  (let ((p (agc-alloc buf 5)) (loc (agc-indirect-locations modifier 0)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 5 #x24)) (agc-w p 1 off) (agc-w p 2 loc) (agc-w p 3 (ash loc -32))
      (agc-w p 4 (logior (agc-draw-initiator modifier) 2)))
    p))
;; (buffer, data offset, modifier): DRAW_INDEX_INDIRECT (#x25); the first index's register enabled by
;; dword 2's bit 28 (the modifier's bit 1)
(defhle "libSceAgc" "sceAgcDcbDrawIndexIndirect" :ret :addr :args ((buf :addr) (off :u32) (modifier :u64))
  (let ((p (agc-alloc buf 5)) (loc (logior (agc-indirect-locations modifier 1) (ash (logand modifier 2) 59))))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 5 #x25)) (agc-w p 1 off) (agc-w p 2 loc) (agc-w p 3 (ash loc -32))
      (agc-w p 4 (agc-draw-initiator modifier)))
    p))
;; (buffer, vertex count, modifier): DRAW_INDEX_AUTO (#x2D), the initiator's SOURCE_SELECT 2 (auto index)
(defhle "libSceAgc" "sceAgcDcbDrawIndexAuto" :ret :addr :args ((buf :addr) (count :u32) (modifier :u64))
  (let ((p (agc-alloc buf 3)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 3 #x2D)) (agc-w p 1 count) (agc-w p 2 (logior (agc-draw-initiator modifier) 2)))
    p))
;; (buffer, index address): INDEX_BASE (#x26); (buffer, count): INDEX_BUFFER_SIZE (#x13), at least 1
(defhle "libSceAgc" "sceAgcDcbSetIndexBuffer" :ret :addr :args ((buf :addr) (addr :u64))
  (let ((p (agc-alloc buf 3)))
    (unless (= p 0) (agc-w p 0 (agc-pm4 3 #x26)) (agc-w p 1 addr) (agc-w p 2 (ash addr -32)))
    p))
(defhle "libSceAgc" "sceAgcDcbSetIndexCount" :ret :addr :args ((buf :addr) (n :u32))
  (let ((p (agc-alloc buf 2)))
    (unless (= p 0) (agc-w p 0 (agc-pm4 2 #x13)) (agc-w p 1 (max (logand n #xFFFFFFFF) 1)))
    p))
;; (buffer, shader type, address): SET_BASE (#x11) of base index 1, the indirect arguments, for the
;; draws (type 0) or the dispatches (1, the header's bit 1); the address 8-byte aligned
(defhle "libSceAgc" "sceAgcDcbSetBaseIndirectArgs" :ret :addr :args ((buf :addr) (type :u32) (addr :addr))
  (let ((p (agc-alloc buf 4)))
    (unless (= p 0)
      (agc-w p 0 (logior (agc-pm4 4 #x11) (ash (logand type #xFFFFFFFF) 1))) (agc-w p 1 1)
      (agc-w p 2 (logand addr #xFFFFFFF8)) (agc-w p 3 (ash addr -32)))
    p))
;; (buffer, data offset, modifier): DISPATCH_INDIRECT (#x16), the offset from the dispatch base
(defhle "libSceAgc" "sceAgcDcbDispatchIndirect" :ret :addr :args ((buf :addr) (off :u32) (modifier :u32))
  (let ((p (agc-alloc buf 3)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 3 #x16)) (agc-w p 1 off) (agc-w p 2 (logior (logand modifier #xA038) #x41)))
    p))

;; the packets' sizes in bytes
(defhle "libSceAgc" "sceAgcCbDispatchGetSize" :ret :u32 :args () 20)
(defhle "libSceAgc" "sceAgcCbNopGetSize" :ret :u32 :args ((n :u32)) (* 4 (logand n #xFFFFFFFF)))
(defhle "libSceAgc" "sceAgcCbSetShRegisterRangeDirectGetSize" :ret :u32 :args ((n :u32)) (logand (+ (* 4 n) 8) #xFFFFFFFF))

;; (buffer, ShaderRegister *regs, count): SET_SH_REG (#x76) or SET_UCONFIG_REG (#x79), one packet for
;; each run of consecutive offsets -> the first packet (0: none, or a count of 0). A run with no room is
;; left out, the next ones still written
(defun agc-regs-direct (buf regs n op)
  (declare (type u64 buf regs n op))
  (let ((head 0) (i 0))
    (when (and (/= buf 0) (/= regs 0))
      (loop while (< i n) do
        (let ((start i) (off (mem-read 32 (+ regs (* 8 i)) :le)))
          (setq i (1+ i))
          (loop while (and (< i n) (= (mem-read 32 (+ regs (* 8 i)) :le) (+ off (- i start)))) do (setq i (1+ i)))
          (let* ((run (- i start)) (p (agc-alloc buf (+ run 2))))
            (unless (= p 0)
              (when (= head 0) (setq head p))
              (agc-w p 0 (agc-pm4 (+ run 2) op)) (agc-w p 1 (logand off #xFFFF))
              (dotimes (k run)
                (mem-write 32 (+ p 8 (* 4 k)) (mem-read 32 (+ regs (* 8 (+ start k)) 4) :le) :le)))))))
    head))
(defhle "libSceAgc" "sceAgcCbSetShRegistersDirect" :ret :addr :args ((buf :addr) (regs :addr) (n :u32)) (agc-regs-direct buf regs (logand n #xFFFFFFFF) #x76))
(defhle "libSceAgc" "sceAgcCbSetUcRegistersDirect" :ret :addr :args ((buf :addr) (regs :addr) (n :u32)) (agc-regs-direct buf regs (logand n #xFFFFFFFF) #x79))

;;; ---- memory -------------------------------------------------------------------------------------

;; COPY_DATA (#x40), 6 dwords: control (src_sel 3:0, dst_sel 11:8, src cache policy 14:13, 64 bits 16,
;; write confirm 20, dst cache policy 26:25, engine 30), source address or immediate, destination. The
;; DCB's selectors are the ACB's (agcacb.lisp) shifted left by one, their bit 0 the engine (PFP) bit
(defun agc-copy-data (buf ctl src dst)
  (declare (type u64 buf ctl src dst))
  (let ((p (agc-alloc buf 6)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 6 #x40)) (agc-w p 1 ctl) (agc-w p 2 src) (agc-w p 3 (ash src -32))
      (agc-w p 4 dst) (agc-w p 5 (ash dst -32)))
    p))
(defun agc-copy-ctl (src-sel dst-sel spol dpol item confirm)
  (declare (type u64 src-sel dst-sel spol dpol item confirm))
  (logior (logand src-sel #xF) (ash (logand dst-sel #xF) 8) (ash (logand spol 3) 13) (ash (logand item 1) 16)
          (ash (logand confirm 1) 20) (ash (logand dpol 3) 25)))
;; (buffer, dst, dst cache policy, dst address, src, src cache policy | src address or immediate, item
;; size, write confirm)
(defhle "libSceAgc" "sceAgcDcbCopyData" :ret :addr :args ((buf :addr) (dst :u8) (dpol :u8) (daddr :u64) (src :u8) (spol :u8) (src-address-or-immediate :u64) (item-size :u8) (write-confirm :u8))
  (agc-copy-data buf (logior (agc-copy-ctl (ash (logand src #xFF) -1) (ash (logand dst #xFF) -1) spol dpol
                                           (stack-arg 1) (stack-arg 2))
                             (ash (logand src 1) 30))
                 (stack-arg 0) daddr))

;; DMA_DATA (#x50), 7 dwords: control (engine 0, src cache policy 14:13, dst_sel 21:20, dst cache
;; policy 26:25, src_sel 30:29, CP_SYNC 31), source, destination, command (bytes 25:0, the selectors'
;; bit 2 at 26 (src) and 27 (dst), bit 3 at 28 and 29, RAW_WAIT 30, DIS_WC 31). Three sources name a
;; register (the source's bit 2: the register space): the GPU's clocks and counter, at addresses by
;; the source and the engine
(defun agc-dma-data (buf engine dst dpol daddr src spol saddr n wait confirm block)
  (declare (type u64 buf engine dst dpol daddr src spol saddr n wait confirm block))
  (let ((p (agc-alloc buf 7)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 7 #x50))
      (agc-w p 1 (logior (logand engine 1) (ash (logand spol 3) 13) (ash (logand dst 3) 20) (ash (logand dpol 3) 25)
                         (ash (logand src 3) 29) (ash (logand block 1) 31)))
      (agc-w p 2 saddr) (agc-w p 3 (ash saddr -32)) (agc-w p 4 daddr) (agc-w p 5 (ash daddr -32))
      (agc-w p 6 (logior (logand n #x03FFFFFF) (ash (logand src 4) 24) (ash (logand dst 4) 25) (ash (logand src 8) 25)
                         (ash (logand dst 8) 26) (ash (logand wait 1) 30) (ash (logand confirm 1) 31))))
    p))
;; (buffer, engine, dst, dst cache policy, dst address, src | src cache policy, src address or
;; immediate, bytes, wait for previous, write confirm, block engine)
(defhle "libSceAgc" "sceAgcDcbDmaData" :ret :addr :args ((buf :addr) (engine :u8) (dst :u8) (dpol :u8) (daddr :u64) (src :u8) (src-cache-policy :u8) (src-address :u64) (num-bytes :u32) (wait-for-previous :u8) (write-confirm :u8) (block-engine :u8))
  (let* ((e (logand engine #xFF)) (s (logand src #xFF)) (me (= e 1))
         (saddr (case s (#x14 (if me #x30148 #x30174)) (#x24 (if me #x30150 #x3017C)) (#x64 (if me #x30158 #x30184))
                  (otherwise (stack-arg 1)))))
    (agc-dma-data buf e (logand dst #xFF) dpol daddr s (stack-arg 0) saddr (stack-arg 2) (stack-arg 3) (stack-arg 4)
                  (stack-arg 5))))

;;; ---- flow ---------------------------------------------------------------------------------------

;; INDIRECT_BUFFER (#x3F), 4 dwords: the target, 4-byte aligned; control (dwords 19:0, CHAIN 20,
;; VALID 23 and bits 27:24 and 21 set, cache policy 29:28). A DCB's jump: CHAIN from the mode's bit 0
;; (1: the buffer goes on there, 0: it is called and returns)
(defhle "libSceAgc" "sceAgcDcbJump" :ret :addr :args ((buf :addr) (mode :u8) (policy :u8) (target :addr) (size :u32))
  (let ((p (agc-alloc buf 4)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 4 #x3F)) (agc-w p 1 (logand target #xFFFFFFFC)) (agc-w p 2 (ash target -32))
      (agc-w p 3 (logior #x0F200000 (ash (logand policy 3) 28) (ash (logand mode 1) 20) (logand size #xFFFFF))))
    p))
;; (jump packet, cache policy, target, dwords, -, -) -> 0, or not an INDIRECT_BUFFER: invalid packet;
;; the rest of the control kept
(defhle "libSceAgc" "sceAgcJumpPatchSetTarget_0300" :ret :i32 :args ((cmd :addr) (policy :u64) (target :addr) (size :u32))
  (if (/= (ldb (byte 8 8) (mem-read 32 cmd :le)) #x3F)
      +agc-error-invalid-packet+
      (progn
        (mem-write 32 (+ cmd 4) (logior (logand (mem-read 32 (+ cmd 4) :le) 3) (logand target #xFFFFFFFC)) :le)
        (mem-write 32 (+ cmd 8) (ldb (byte 32 32) target) :le)
        (mem-write 32 (+ cmd 12) (logior (logand (mem-read 32 (+ cmd 12) :le) #xCFF00000) (ash (logand policy 3) 28)
                                         (logand size #xFFFFF)) :le)
        0)))
;; (buffer): PFP_SYNC_ME (#x42): the prefetch parser waits for the micro engine
(defhle "libSceAgc" "sceAgcDcbStallCommandBufferParser" :ret :addr :args ((buf :addr))
  (let ((p (agc-alloc buf 2)))
    (unless (= p 0) (agc-w p 0 (agc-pm4 2 #x42)) (agc-w p 1 0))
    p))
;; (packet) -> 0: its opcode NOP, the length and bits 1:0 kept (the R field cleared)
(defhle "libSceAgc" "sceAgcSetNop" :ret :addr :args ((cmd :addr) (size-dw :u32))
  (mem-write 32 cmd (logior (logand (mem-read 32 cmd :le) #xFFFF0003) (ash #x10 8)) :le)
  0)

;;; ---- the queue and flips ------------------------------------------------------------------------

;; a tag in SQ_THREAD_TRACE_USERDATA_2: SET_UCONFIG_REG, 3 dwords
(defun agc-tag (p tag)
  (declare (type u64 p tag))
  (agc-w p 0 (agc-pm4 3 #x79 1)) (agc-w p 1 +userdata-2+) (agc-w p 2 tag)
  nil)

;; (buffer, op, state): the tag, then by OP's bits: NUM_INSTANCES 1 (bit 3); the index type, base and
;; size (bit 4); SET_BASE 2 and 1 cleared (bit 5); ACQUIRE_MEM of every cache (bit 6)
(defhle "libSceAgc" "sceAgcDcbResetQueue" :ret :addr :args ((buf :addr) (op :u32) (state :u32))
  (let* ((dw (+ 3 (if (logbitp 3 op) 2 0) (if (logbitp 4 op) 8 0) (if (logbitp 5 op) 8 0) (if (logbitp 6 op) 8 0)))
         (p (agc-alloc buf dw)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 3 #x79 1)) (agc-w p 1 +userdata-2+) (agc-w p 2 (logior +tag-reset-queue+ (logand op #xFFF)))
      (let ((q (+ p 12)))
        (when (logbitp 3 op)
          (mem-write 32 q (agc-pm4 2 #x2F) :le) (mem-write 32 (+ q 4) 1 :le) (setq q (+ q 8)))
        (when (logbitp 4 op)
          (agc-w q 0 (agc-pm4 3 #x7A)) (agc-w q 1 (logior #x20000000 #x243)) (agc-w q 2 #x480)
          (agc-w q 3 (agc-pm4 3 #x26)) (agc-w q 4 0) (agc-w q 5 0)
          (agc-w q 6 (agc-pm4 2 #x13)) (agc-w q 7 #xFFFFFFFF) (setq q (+ q 32)))
        (when (logbitp 5 op)
          (agc-w q 0 (logior (agc-pm4 4 #x11) 2)) (agc-w q 1 1) (agc-w q 2 0) (agc-w q 3 0)
          (agc-w q 4 (agc-pm4 4 #x11)) (agc-w q 5 1) (agc-w q 6 0) (agc-w q 7 0) (setq q (+ q 32)))
        (when (logbitp 6 op)
          (agc-w q 0 (agc-pm4 8 #x58)) (agc-w q 1 #x86007FC0) (agc-w q 2 #xFFFFFFFE) (agc-w q 3 #xFF)
          (agc-w q 4 1) (agc-w q 5 0) (agc-w q 6 #x19) (agc-w q 7 #xC3E1))))
    p))

;; (buffer, video out handle, buffer index): 32 dwords: the wait-flip-done tag, a WAIT_REG_MEM_64 until
;; the buffer's label is 0 (none for an index < 0: a NOP), the tag again with bit 5, a NOP to the end
(defhle "libSceAgc" "sceAgcDcbWaitUntilSafeForRendering" :ret :addr :args ((buf :addr) (handle :u32) (index :u32))
  (let ((i (wrap 32 index)))
    (if (and (> i 15) (< i #xFFFFFFFE))
        0
        (let ((p (agc-alloc buf 32)) (shown (< i 16)))
          (unless (= p 0)
            (agc-tag p (logior +tag-wait-flip-done+ (logand i #x1F)))
            (if shown
                (let ((label (+ +display-labels+ (* 8 i))))
                  (agc-w p 3 (agc-pm4 9 #x93)) (agc-w p 4 (logior #x10 3 (ash 1 8) (ash 3 25)))
                  (agc-w p 5 (logand label #xFFFFFFF8)) (agc-w p 6 (logand (ash label -32) #x3FFFF))
                  (agc-w p 7 0) (agc-w p 8 0) (agc-w p 9 #xFFFFFFFF) (agc-w p 10 #xFFFFFFFF) (agc-w p 11 #x40))
                (agc-w p 3 (agc-pm4 9 #x10)))
            (agc-w (+ p 48) 0 (agc-pm4 3 #x79 1)) (agc-w (+ p 48) 1 +userdata-2+)
            (agc-w (+ p 48) 2 (logior +tag-wait-flip-done+ #x20 (logand i #x1F)))
            (agc-w p 15 (agc-pm4 17 #x10)))
          p))))

;; (buffer, video out handle, buffer index, flip mode, flip argument): 64 dwords: the flip tag (mode
;; 11:8, buffer 7:3, bits 16 and 2:0 set) and the bus; WRITE_DATA of the argument's two dwords into
;; SQ_THREAD_TRACE_USERDATA_3; RELEASE_MEM: end of pipe (a compute queue's: end of shader), 1 into a
;; shown buffer's label (64 bits), the interrupt, the handle as its context; a NOP to the end. The
;; tag's and WRITE_DATA's R is 1 in a DCB, 0 in an ACB (agccmd.lisp's sceAgcAcbSetFlip: COMPUTE 1)
(defun agc-set-flip (buf handle index mode arg compute)
  (declare (type u64 buf handle index mode arg compute))
  (let ((i (wrap 32 index)) (r (- 1 compute)))
    (if (and (> i 15) (< i #xFFFFFFFE))
        0
        (let ((p (agc-alloc buf 64)) (shown (< i 16)))
          (unless (= p 0)
            (let ((label (if shown (+ +display-labels+ (* 8 i)) 0)))
              (agc-w p 0 (agc-pm4 4 #x79 r)) (agc-w p 1 +userdata-2+)
              (agc-w p 2 (logior #xC7000000 #x10000 (ash (logand mode #xF) 8) (ash (logand i #x1F) 3) 7))
              (agc-w p 3 0)
              (agc-w p 4 (agc-pm4 6 #x37 r)) (agc-w p 5 #x06010000) (agc-w p 6 #xC343) (agc-w p 7 0)
              (agc-w p 8 arg) (agc-w p 9 (ash arg -32))
              (agc-w p 10 (agc-pm4 8 #x49)) (agc-w p 11 (if (= compute 1) #x0620062F #x06200504))
              (agc-w p 12 (if shown #x42010000 #x02010000))
              (agc-w p 13 (logand label #xFFFFFFFC)) (agc-w p 14 (ash label -32))
              (agc-w p 15 (if shown 1 0)) (agc-w p 16 0) (agc-w p 17 (logand handle #x0FFFFFFF))
              (agc-w p 18 (agc-pm4 46 #x10))))
          p))))
(defhle "libSceAgc" "sceAgcDcbSetFlip" :ret :addr :args ((buf :addr) (handle :u32) (index :i32) (mode :u32) (arg :i64)) (agc-set-flip buf handle index mode arg 0))

;;; ---- the GPU and the CPU in step ----------------------------------------------------------------

;; KytyPS5's names with the sce prefix give the NIDs a game imports (src/libs/libAgcDriver.cpp's table
;; [KYTYPS5]; AgcGetDataPacketPayloadAddress's does not: bound by NID); the packets are agc.cpp's. The wait's tags in SQ_THREAD_TRACE_USERDATA_2: #xC8010000 (32 bits) or #xC8020000 (64)
;; with the address's bits 47:32 before it, #xC8000000 after (*unverified*, as the rest of the file).
(defconstant +tag-wait-32+ #xC8010000)
(defconstant +tag-wait-64+ #xC8020000)
(defconstant +tag-wait-end+ #xC8000000)

;; AgcCbNop (buffer, dwords): a NOP of that many dwords (1 to #x4001; others refused, 0). One dword is
;; the one-dword NOP (#xFFFF1000), and the body is zeros, as [ANYPS5] sceAgcCbNop_nid_postfix writes
;; it (KytyPS5 writes the header alone, of a count that does not fit one dword)
(defhle "libSceAgc" "sceAgcCbNop" :ret :addr :args ((buf :addr) (n :u32))
  (if (or (= n 0) (> n #x4001))
      0
      (let ((p (agc-alloc buf n)))
        (unless (= p 0)
          (dotimes (i n) (mem-write 32 (+ p (* 4 i)) 0 :le))
          (agc-w p 0 (if (= n 1) #xFFFF1000 (agc-pm4 n #x10))))
        p)))

;; AgcDcbWriteData (buffer, dst, cache policy, address or offset, data, dwords | increment,
;; write confirm): WRITE_DATA: control dst bit 0 at 30 and bits 4:1 at 11:8 (DST_SEL), increment at 16
;; (WR_ONE_ADDR), the confirm at 20 (none to a register, dst 0), the policy at 26:25; the address with
;; bits 1:0 clear; the data
(defhle "libSceAgc" "sceAgcDcbWriteData" :ret :addr :args ((buf :addr) (dst :u8) (policy :u8) (addr :u64) (data :addr) (n :u32) (increment :u8) (write-confirm :u8))
  (if (or (= buf 0) (= data 0) (> (+ n 2) #x3FFF))
      0
      (let ((p (agc-alloc buf (+ n 4))) (inc (logand (stack-arg 0) 1)) (confirm (logand (stack-arg 1) 1)))
        (unless (= p 0)
          (agc-w p 0 (agc-pm4 (+ n 4) #x37))
          (agc-w p 1 (logior (ash (logand dst 1) 30) (ash (logand dst #x1E) 7) (ash inc 16)
                             (ash (if (= (logand dst #xFF) 0) 0 confirm) 20) (ash (logand policy 3) 25)))
          (agc-w p 2 (logand addr #xFFFFFFFC)) (agc-w p 3 (ash addr -32))
          (dotimes (i n) (mem-write 32 (+ p 16 (* 4 i)) (mem-read 32 (+ data (* 4 i)) :le) :le)))
        p)))

;; AgcDcbWaitRegMem (buffer, size, compare function, op, cache policy, address | reference, mask, poll
;; cycles): the begin tag (4 dwords), WAIT_REG_MEM (size 0: 7 dwords) or WAIT_REG_MEM_64 (size 1: 9),
;; the end tag (3). Control: function 2:0, MEM_SPACE 4, the op's bits at 9:8 and 7:6 (32: op 1:0 and
;; 3:2; 64: op 0 and 2:1), the policy at 26:25; the poll cycles / 16 (at most #xFFFF). The tags' R
;; is 1 in a DCB, 0 in an ACB (agcacb.lisp: op 0)
(defun agc-wait-reg-mem (buf size f op policy addr ref mask poll-cycles r)
  (declare (type u64 buf size f op policy addr ref mask poll-cycles r))
  (if (> size 1)
      0
      (let* ((w32 (= size 0)) (wd (if w32 7 9)) (p (agc-alloc buf (+ 4 wd 3)))
             (poll (min (ash (logand poll-cycles #xFFFFFFFF) -4) #xFFFF)))
        (unless (= p 0)
          (agc-w p 0 (agc-pm4 4 #x79 r)) (agc-w p 1 +userdata-2+)
          (agc-w p 2 (logior (if w32 +tag-wait-32+ +tag-wait-64+) (ldb (byte 16 32) addr)))
          (agc-w p 3 addr)
          (let ((w (+ p 16)) (e (+ p 16 (* 4 wd))))
            (agc-w w 0 (agc-pm4 wd (if w32 #x3C #x93)))
            (agc-w w 1 (logior #x10 (logand f 7) (ash (logand policy 3) 25)
                               (if w32
                                   (logior (ash (logand op 3) 8) (ash (logand op #xC) 4))
                                   (logior (ash (logand op 1) 8) (ash (logand op 6) 5)))))
            (agc-w w 2 (logand addr (if w32 #xFFFFFFFC #xFFFFFFF8))) (agc-w w 3 (ldb (byte 18 32) addr))
            (if w32
                (progn (agc-w w 4 ref) (agc-w w 5 mask) (agc-w w 6 poll))
                (progn (agc-w w 4 ref) (agc-w w 5 (ash ref -32)) (agc-w w 6 mask) (agc-w w 7 (ash mask -32))
                       (agc-w w 8 poll)))
            (agc-w e 0 (agc-pm4 3 #x79 r)) (agc-w e 1 +userdata-2+) (agc-w e 2 +tag-wait-end+)))
        p)))
(defhle "libSceAgc" "sceAgcDcbWaitRegMem" :ret :addr :args ((buf :addr) (size :u8) (f :u8) (op :u8) (policy :u8) (addr :addr) (reference :u64) (mask :u64) (poll-cycles :u32))
  (agc-wait-reg-mem buf (logand size #xFF) (logand f #xFF) (logand op #xFF) (logand policy #xFF) addr
                    (stack-arg 0) (stack-arg 1) (stack-arg 2) 1))

;; AgcGetDataPacketPayloadAddress (u32 **addr, packet, type) -> 0: the payload of a data packet (a NOP
;; carrying data): type /= 0 past the header and its first dword; type 0 past the header, or 0 when
;; the header's count is all ones (also sceAgcGetDataPacketPayloadAddress, agcpatch.lisp)
(defun agc-payload-address (out cmd type)
  (declare (type u64 out cmd type))
  (unless (= out 0)
    (mem-write 64 out (cond ((/= (logand type #xFFFFFFFF) 0) (+ cmd 8))
                            ((/= (logand (lognot (mem-read 32 cmd :le)) #x3FFF0000) 0) (+ cmd 4))
                            (t 0))
               :le))
  0)
(defhle "libSceAgc" "#V++UgBtQhn0" :ret :i32 :args ((out :addr) (cmd :addr) (type :i32)) (agc-payload-address out cmd type))

;; AgcWriteDataPatchSetAddressOrOffset (WRITE_DATA packet, address or offset)
(defhle "libSceAgc" "sceAgcWriteDataPatchSetAddressOrOffset" :ret :i32 :args ((cmd :addr) (addr :u64))
  (if (= (ldb (byte 8 8) (mem-read 32 cmd :le)) #x37)
      (progn (mem-write 32 (+ cmd 8) (ldb (byte 32 0) addr) :le) (mem-write 32 (+ cmd 12) (ldb (byte 32 32) addr) :le) 0)
      +agc-error-invalid-packet+))

;; the WAIT_REG_MEM (32-bit, 7 dwords) or WAIT_REG_MEM_64 (9) of the packets AGC-WAIT-REG-MEM wrote at
;; CMD, past their begin tag (a 4-dword SET_UCONFIG_REG of USERDATA_2 whose tag says which), or 0 when
;; CMD is not such a wait
(defun agc-wait-of (cmd)
  (declare (type u64 cmd))
  (let* ((h (mem-read 32 cmd :le)) (tag (logand (mem-read 32 (+ cmd 8) :le) #xFFFF0000))
         (w (+ cmd 16)) (wh (mem-read 32 w :le)) (op (ldb (byte 8 8) wh)) (len (+ 2 (ldb (byte 14 16) wh))))
    (if (and (= (ldb (byte 8 8) h) #x79) (= (+ 2 (ldb (byte 14 16) h)) 4) (= (mem-read 32 (+ cmd 4) :le) +userdata-2+)
             (= (ldb (byte 6 2) wh) 0)
             (or (and (= op #x3C) (= len 7) (= tag +tag-wait-32+)) (and (= op #x93) (= len 9) (= tag +tag-wait-64+))))
        w
        0)))

;; AgcWaitRegMemPatchAddress (the wait's packets, address): the begin tag's address and the wait's
(defhle "libSceAgc" "sceAgcWaitRegMemPatchAddress" :ret :i32 :args ((cmd :addr) (addr :addr))
  (let ((w (agc-wait-of cmd)))
    (if (= w 0)
        +agc-error-invalid-packet+
        (let ((m (if (= (ldb (byte 8 8) (mem-read 32 w :le)) #x3C) 3 7)))
          (mem-write 32 (+ cmd 8) (logior (logand (mem-read 32 (+ cmd 8) :le) #xFFFF0000) (ldb (byte 16 32) addr)) :le)
          (mem-write 32 (+ cmd 12) (ldb (byte 32 0) addr) :le)
          (mem-write 32 (+ w 8) (logior (logand (mem-read 32 (+ w 8) :le) m) (logand addr (logand (lognot m) #xFFFFFFFF))) :le)
          (mem-write 32 (+ w 12) (logior (logand (mem-read 32 (+ w 12) :le) #xFFFC0000) (ldb (byte 18 32) addr)) :le)
          0))))

;; AgcQueueEndOfPipeActionPatchAddress (RELEASE_MEM packet, label): its address, unless the interrupt
;; field (dword 2, 26:24) is 4 (an interrupt only)
(defhle "libSceAgc" "sceAgcQueueEndOfPipeActionPatchAddress" :ret :i32 :args ((cmd :addr) (addr :addr))
  (if (/= (ldb (byte 8 8) (mem-read 32 cmd :le)) #x49)
      +agc-error-invalid-packet+
      (progn
        (unless (= (ldb (byte 3 24) (mem-read 32 (+ cmd 8) :le)) 4)
          (mem-write 32 (+ cmd 12) (logior (logand (mem-read 32 (+ cmd 12) :le) 3) (logand addr #xFFFFFFFC)) :le)
          (mem-write 32 (+ cmd 16) (ldb (byte 32 32) addr) :le))
        0)))

;;; ---- submission and events ----------------------------------------------------------------------

(defun agc-take-irqs ()
  "the GPU's end-of-pipe interrupt as the graphics event 0 of the queues that added it (data: the
   interrupt's context in 31:16, the event in 15:0)"
  (when (logtest (gpu-take-irq) +irq-eop+)
    (os.orbis::equeue-trigger 0 +agc-filter-graphics+ (ash (logand (lvp-eop-context *lvp*) #xFFFF) 16)))
  nil)

;; (struct {u32 *addr; u32 dwords; u8 flags} *): run it
(defhle "libSceAgcDriver" "sceAgcDriverSubmitDcb" :ret :i32 :args ((packet :addr))
  (if (= packet 0)
      #x80020016
      (progn (gpu-submit (mem-read 64 packet :le) (mem-read 32 (+ packet 8) :le))
             (agc-take-irqs)
             0)))
;; sceAgcDriverAgrSubmitDcb (the same struct *): a submission as the one above (AnyPS5's
;; libSceAgcDriver/Submit/src/Dcb.cpp [ANYPS5]: the queue 0's, result 0; KytyPS5 has no queue for it and
;; fails it)
(defhle "libSceAgcDriver" "sceAgcDriverAgrSubmitDcb" :ret :i32 :args ((packet :addr))
  (if (= packet 0)
      #x80020016
      (progn (gpu-submit (mem-read 64 packet :le) (mem-read 32 (+ packet 8) :le))
             (agc-take-irqs)
             0)))

;; The resource registry (owners and their resources, named for the debugger) is not on a retail
;; console: sceAgcDriverRegisterOwner (u32 *owner, name) and sceAgcDriverRegisterResource (u32
;; *resource, owner, memory, size, name, type, user data) answer SCE_AGC_ERROR_RESOURCE_REGISTRATION_
;; UNAVAILABLE and write no handle (KytyPS5's agc.cpp, AnyPS5's Resource/src/Registration.cpp: both)
(defconstant +agc-registration-unavailable+ #x8A6C9018)
(defhle "libSceAgcDriver" "sceAgcDriverRegisterOwner" :ret :i32 :args ((owner :addr) (name :addr)) +agc-registration-unavailable+)
(defhle "libSceAgcDriver" "sceAgcDriverRegisterResource" :ret :i32 :args ((res :addr) (owner :u32) (mem :addr) (size :usize) (name :addr) (type :u32) (user-data :u64)) +agc-registration-unavailable+)

;; (u32 **addresses, u32 *sizes, count)
(defhle "libSceAgcDriver" "sceAgcDriverSubmitMultiDcbs" :ret :i32 :args ((addrs :addr) (sizes :addr) (n :u32))
  (cond ((= n 0) #x8A6D0109)
        ((or (= addrs 0) (= sizes 0)) #x80020016)
        (t (dotimes (i n)
             (gpu-submit (mem-read 64 (+ addrs (* 8 i)) :le) (mem-read 32 (+ sizes (* 4 i)) :le)))
           (agc-take-irqs)
           0)))

;; AgcDriverSubmitAcb (queue, struct {u32 *addr; u32 dwords; u8 flags} *): an asynchronous compute
;; buffer, run at once as a submission is
(defhle "libSceAgcDriver" "sceAgcDriverSubmitAcb" :ret :i32 :args ((queue :u32) (packet :addr))
  (if (= packet 0)
      #x80020016
      (progn (gpu-submit (mem-read 64 packet :le) (mem-read 32 (+ packet 8) :le))
             (agc-take-irqs)
             0)))

;; AgcDriverGetEqContextId (const struct kevent *): the event's data (at 16) >> 16, the interrupt's
;; context
(defhle "libSceAgcDriver" "sceAgcDriverGetEqContextId" :ret :u32 :args ((ev :addr))
  (if (= ev 0) #x80020016 (ldb (byte 32 16) (mem-read 64 (+ ev 16) :le))))

;; (queue, id, udata): the graphics event ID (filter -14), its data the id
(defhle "libSceAgcDriver" "sceAgcDriverAddEqEvent" :ret :i32 :args ((eq :i64) (id :i32) (udata :addr))
  (os.orbis::equeue-add eq id +agc-filter-graphics+ #x21 udata))
(defhle "libSceAgcDriver" "sceAgcDriverDeleteEqEvent" :ret :i32 :args ((eq :i64) (id :i32))
  (os.orbis::equeue-delete eq id +agc-filter-graphics+))

;;; ---- interpolants -------------------------------------------------------------------------------

;; (ShaderRegister regs[32], const Shader *gs, const Shader *ps) -> 0: SPI_PS_INPUT_CNTL_0..31
;; (context #x191 + i). Input i of the pixel shader reads the parameter the geometry shader's output of
;; the same semantic (bits 7:0 of a ShaderSemantic word) is mapped to (its bits 15:8); an input with no
;; such output, and the slots past the inputs, read parameter i. KytyPS5's AgcCreateInterpolantMapping2
;; sets more of the register (flat shading, 16-bit and default values): not done, *unverified* as the
;; driver's
(defun agc-interpolant-mapping (regs gs ps)
  (declare (type u64 regs gs ps))
  (let ((nin (if (= ps 0) 0 (mem-read 32 (+ ps #x50) :le))) (pin (if (= ps 0) 0 (mem-read 64 (+ ps #x30) :le)))
        (nout (if (= gs 0) 0 (mem-read 16 (+ gs #x56) :le))) (gout (if (= gs 0) 0 (mem-read 64 (+ gs #x38) :le))))
    (dotimes (i 32)
      (let ((v i))
        (when (and (< i nin) (/= pin 0))
          (let ((sem (mem-read 8 (+ pin (* 4 i)) :le)))
            (dotimes (j nout)
              (when (= (mem-read 8 (+ gout (* 4 j)) :le) sem)
                (setq v (mem-read 8 (+ gout (* 4 j) 1) :le))))))
        (mem-write 32 (+ regs (* 8 i)) (+ #x191 i) :le)
        (mem-write 32 (+ regs (* 8 i) 4) v :le)))
    0))
(defhle "libSceAgc" "sceAgcCreateInterpolantMapping2" :ret :u64 :args ((regs :u64) (gs :u64) (ps :u64)) (agc-interpolant-mapping regs gs ps))
;; the NID a game imports it by: KytyPS5's libAgcDriver.cpp names dbOlWdppb4o AgcCreateInterpolantMapping2
;; [KYTYPS5]; the name above hashes to another NID, so which name is the export's is *unverified*
(defhle "libSceAgc" "#dbOlWdppb4o" :ret :i32 :args ((regs :addr) (gs :addr) (ps :addr)) (agc-interpolant-mapping regs gs ps))

;;; ---- primitive state ----------------------------------------------------------------------------

;; KytyPS5's AgcCreatePrimState [KYTYPS5] (sceAgcCreatePrimState's NID is the D9sr1xGUriE games import):
;; (ShaderRegister cx[2], ShaderRegister uc[3], const Shader *hs, const Shader *gs, primitive type) -> 0.
;; A Shader's specials at #x28 (agc.lisp): ge_cntl at 0, vgt_shader_stages_en at 8,
;; vgt_gs_out_prim_type at #x20, ge_user_vgpr_en at #x28, each {offset, value}. cx: the GS's
;; VGT_SHADER_STAGES_EN (with the HS's bits), then its VGT_GS_OUT_PRIM_TYPE when the stages' bit 5 is set,
;; else the output type of the primitive type (points 0 for 1, lines 1 for 2, 3, 10, 11, 18, a 2D
;; rectangle 3 for 7, a rectangle list 4 for 17, else triangles 2), or with an HS the HS's. uc: the GS's
;; GE_CNTL, the HS's or the GS's GE_USER_VGPR_EN, VGT_PRIMITIVE_TYPE (#x242) the type. All *unverified*.
(defun agc-reg-copy (dst src)
  (declare (type u64 dst src))
  (mem-write 32 dst (mem-read 32 src :le) :le)
  (mem-write 32 (+ dst 4) (mem-read 32 (+ src 4) :le) :le)
  nil)

(defun agc-prim-state (cx uc hs gs prim)
  (declare (type u64 cx uc hs gs prim))
  (unless (= gs 0)
    (let ((gsp (mem-read 64 (+ gs #x28) :le)) (hsp (if (= hs 0) 0 (mem-read 64 (+ hs #x28) :le))))
      (unless (= cx 0)
        (agc-reg-copy cx (+ gsp 8))
        (if (logbitp 5 (mem-read 32 (+ cx 4) :le))
            (agc-reg-copy (+ cx 8) (+ gsp #x20))
            (progn (mem-write 32 (+ cx 8) #x29B :le)
                   (mem-write 32 (+ cx 12) (case (logand prim #xFFFFFFFF)
                                             (1 0) ((2 3 10 11 18) 1) (7 3) (17 4) (otherwise 2)) :le)))
        (unless (= hsp 0)
          (mem-write 32 (+ cx 4) (logior (mem-read 32 (+ cx 4) :le) (mem-read 32 (+ hsp 12) :le)) :le)
          (unless (logbitp 5 (mem-read 32 (+ cx 4) :le)) (agc-reg-copy (+ cx 8) (+ hsp #x20)))))
      (unless (= uc 0)
        (agc-reg-copy uc gsp)
        (agc-reg-copy (+ uc 8) (+ (if (= hsp 0) gsp hsp) #x28))
        (mem-write 32 (+ uc 16) #x242 :le)
        (mem-write 32 (+ uc 20) prim :le))))
  0)
(defhle "libSceAgc" "sceAgcCreatePrimState" :ret :i32 :args ((cx :addr) (uc :addr) (hs :addr) (gs :addr) (prim :u32)) (agc-prim-state cx uc hs gs prim))
