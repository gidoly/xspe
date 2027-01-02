;;;; agccmd.lisp - the rest of libSceAgc's packet writers: registers, flow, memory, sync, multi-draws.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As agcdcb.lisp: each writer puts into a command buffer (agc.lisp's AGC-ALLOC) the packets the
;;;; PS5's driver writes as KytyPS5's src/libs/agc.cpp [KYTYPS5] or, where KytyPS5 has no such
;;;; function, AnyPS5's core/libs/prx/libSceAgc [ANYPS5] reconstruct them, and returns the first
;;;; packet's address, or 0 when the buffer has no room or the arguments are refused (where AnyPS5
;;;; raises a guest exception). The command processor (src/isa/pm4: packet.lisp, gfx10.lisp, run.lisp)
;;;; runs each of them, or refuses it by name and counts it (ATOMIC_MEM, ATOMIC_GDS, a predication
;;;; other than a clear, INDEX_ATTRIBUTES_INDIRECT #x91). A ShaderRegister {u32 offset, u32 value}
;;;; passed by value is one u64 argument: the offset in bits 31:0, the value in 63:32.

(in-package :sys.ps5)

(defconstant +tag-draw-end+ #xC6000000)
(defconstant +tag-draw-index-indirect-multi+ #xC6000005)
(defconstant +tag-draw-index-multi-inst+ #xC6000006)
(defconstant +tag-draw-indirect-multi+ #xC6000008)
(defconstant +tag-sem-signal+ #xC9010000)
(defconstant +tag-sem-wait+ #xC9020000)
(defconstant +tag-sem-end+ #xC9000000)
(defconstant +agc-r-context-state+ #x1A)            ; a NOP carrying a context-state operation

;;; ---- registers -----------------------------------------------------------------------------------

;; (buffer, ShaderRegister): SET_CONFIG_REG #x68, SET_CONTEXT_REG #x69, SET_SH_REG #x76,
;; SET_UCONFIG_REG #x79 of the one register, 3 dwords
(defun agc-reg-direct (buf reg op)
  (declare (type u64 buf reg op))
  (let ((p (agc-alloc buf 3)))
    (unless (= p 0) (agc-w p 0 (agc-pm4 3 op)) (agc-w p 1 (logand reg #xFFFF)) (agc-w p 2 (ash reg -32)))
    p))
(defhle "libSceAgc" "sceAgcDcbSetCfRegisterDirect" :ret :u64 :args ((buf :u64) (reg :u64)) (agc-reg-direct buf reg #x68))
(defhle "libSceAgc" "sceAgcDcbSetCxRegisterDirect" :ret :u64 :args ((buf :u64) (reg :u64)) (agc-reg-direct buf reg #x69))
(defhle "libSceAgc" "sceAgcDcbSetShRegisterDirect" :ret :u64 :args ((buf :u64) (reg :u64)) (agc-reg-direct buf reg #x76))
(defhle "libSceAgc" "sceAgcDcbSetUcRegisterDirect" :ret :u64 :args ((buf :u64) (reg :u64)) (agc-reg-direct buf reg #x79))

;; (buffer, offset, *values, count): one SET_*_REG of COUNT values (1 to #x3FFF, not past offset
;; #xFFFF), the values 0 when there are none [ANYPS5]
(defun agc-reg-range (buf op off values n)
  (declare (type u64 buf op off values n))
  (if (or (= n 0) (> n #x3FFF) (> off #xFFFF) (> (+ off n) #x10000))
      0
      (let ((p (agc-alloc buf (+ n 2))))
        (unless (= p 0)
          (agc-w p 0 (agc-pm4 (+ n 2) op)) (agc-w p 1 off)
          (dotimes (i n)
            (mem-write 32 (+ p 8 (* 4 i)) (if (= values 0) 0 (mem-read 32 (+ values (* 4 i)) :le)) :le)))
        p)))
(defhle "libSceAgc" "sceAgcDcbSetCfRegisterRangeDirect" :ret :addr :args ((buf :addr) (off :u32) (values :addr) (n :u32))
  (agc-reg-range buf #x68 (logand off #xFFFFFFFF) values (logand n #xFFFFFFFF)))
;; the UCONFIG one; a count of 0 is a 2-dword packet of the offset alone
(defhle "libSceAgc" "sceAgcCbSetUcRegisterRangeDirect" :ret :addr :args ((buf :addr) (off :u32) (values :addr) (n :u32))
  (if (= (logand n #xFFFFFFFF) 0)
      (let ((p (agc-alloc buf 2)))
        (unless (= p 0) (agc-w p 0 (agc-pm4 2 #x79)) (agc-w p 1 (logand off #xFFFF)))
        p)
      (agc-reg-range buf #x79 (logand off #xFFFFFFFF) values (logand n #xFFFFFFFF))))

;; (buffer, command): CLEAR_STATE (#x12), the command's bits 3:0 [ANYPS5]
(defhle "libSceAgc" "sceAgcDcbClearState" :ret :addr :args ((buf :addr) (cmd :u32))
  (let ((p (agc-alloc buf 2)))
    (unless (= p 0) (agc-w p 0 (agc-pm4 2 #x12)) (agc-w p 1 (logand cmd #xF)))
    p))

;; (buffer, operation): the context's registers saved, restored, cleared. 0 clear: one 5-dword NOP;
;; 1 push: NOPs of 5, 8, 9, 3, 2 dwords; 2 pop: 3, 5, 8, 9, 2; 3 push and clear: 5, 8, 9, 3, 2, 5;
;; the first NOP's R is the context-state kind (#x1A) and its dword 1 the operation, the rest zeros
;; (the PS5's own packets there name the driver's save areas). Others: 0
(defun agc-nops (p sizes op)
  "NOPs at P of the sizes packed 4 bits each in SIZES (first in the low bits), the first the op's"
  (declare (type u64 p sizes op))
  (let ((q p) (s sizes) (fst 1))
    (loop while (/= s 0) do
      (let ((dw (logand s #xF)))
        (dotimes (i dw) (mem-write 32 (+ q (* 4 i)) 0 :le))
        (if (= fst 1)
            (progn (agc-w q 0 (agc-pm4 dw #x10 +agc-r-context-state+)) (agc-w q 1 op) (setq fst 0))
            (agc-w q 0 (agc-pm4 dw #x10)))
        (setq q (+ q (* 4 dw)) s (ash s -4))))
    p))
(defun agc-context-state-op (buf op)
  (declare (type u64 buf op))
  (let ((sizes (case op (0 #x5) (1 #x23985) (2 #x29853) (3 #x523985) (t 0)))
        (dw (case op (0 5) ((1 2) 27) (3 32) (t 0))))
    (if (= dw 0)
        0
        (let ((p (agc-alloc buf dw)))
          (if (= p 0) 0 (agc-nops p sizes op))))))
(defhle "libSceAgc" "sceAgcDcbContextStateOp_0100" :ret :addr :args ((buf :addr) (op :u32)) (agc-context-state-op buf (logand op #xFFFFFFFF)))
;; the older entry: a push (1) is CONTEXT_CONTROL (load and shadow enables #x80018001) then CLEAR_STATE
;; of 1 [ANYPS5]; the others as above
(defhle "libSceAgc" "sceAgcDcbContextStateOp" :ret :addr :args ((buf :addr) (op :u32))
  (if (= (logand op #xFFFFFFFF) 1)
      (let ((p (agc-alloc buf 5)))
        (unless (= p 0)
          (agc-w p 0 (agc-pm4 3 #x28)) (agc-w p 1 0) (agc-w p 2 #x80018001)
          (agc-w p 3 (agc-pm4 2 #x12)) (agc-w p 4 1))
        p)
      (agc-context-state-op buf (logand op #xFFFFFFFF))))

;;; ---- flow ----------------------------------------------------------------------------------------

;; (buffer, address, dwords): COND_EXEC (#x22), 5 dwords: the next DWORDS run when the dword at the
;; address is not 0. A null address: refused [ANYPS5]
(defun agc-cond-exec (buf addr n)
  (declare (type u64 buf addr n))
  (if (= addr 0)
      0
      (let ((p (agc-alloc buf 5)))
        (unless (= p 0)
          (agc-w p 0 (agc-pm4 5 #x22)) (agc-w p 1 (logand addr #xFFFFFFFC)) (agc-w p 2 (ash addr -32))
          (agc-w p 3 0) (agc-w p 4 (logand n #x3FFF)))
        p)))
(defhle "libSceAgc" "sceAgcDcbCondExec" :ret :addr :args ((buf :addr) (addr :addr) (n :u32)) (agc-cond-exec buf addr n))
(defhle "libSceAgc" "sceAgcAcbCondExec" :ret :addr :args ((buf :addr) (addr :addr) (n :u32)) (agc-cond-exec buf addr n))

;; (buffer, initial state [, offload]): REWIND (#x59), 2 dwords: the valid bit 31 from the state's bit
;; 0; the ACB's offload bit at 24 (KytyPS5; AnyPS5's ACB entry takes no offload)
(defun agc-rewind (buf state offload)
  (declare (type u64 buf state offload))
  (let ((p (agc-alloc buf 2)))
    (unless (= p 0) (agc-w p 0 (agc-pm4 2 #x59)) (agc-w p 1 (logior (ash (logand state 1) 31) (ash (logand offload 1) 24))))
    p))
(defhle "libSceAgc" "sceAgcDcbRewind" :ret :addr :args ((buf :addr) (state :u32)) (agc-rewind buf state 0))
(defhle "libSceAgc" "sceAgcAcbRewind" :ret :addr :args ((buf :addr) (state :u32) (offload :u64)) (agc-rewind buf state offload))

;; (buffer, mode, compare function, *compare (u64), mask, reference, policy 1, buffer 1, dwords 1,
;; policy 2, buffer 2, dwords 2): the branch, a 14-dword INDIRECT_BUFFER: mode 1:0 and the function
;; 10:8, the compare address (8-byte aligned), mask, reference, then the then and else targets
;; (address, count 19:0 with the policy 29:28; a null target leaves its three dwords 0). The command
;; processor calls the then buffer when (*compare & mask) FUNCTION reference holds, else (mode 2) the
;; else buffer
(defhle "libSceAgc" "sceAgcCbBranch" :ret :addr :args ((buf :addr) (mode :u8) (f :u8) (cmp :addr) (mask :u64) (ref :u64) (cache-policy1 :u8) (buffer1 :addr) (size-in-dwords1 :u32) (cache-policy2 :u8) (buffer2 :addr) (size-in-dwords2 :u32))
  (let ((p (agc-alloc buf 14)) (b1 (stack-arg 1)) (b2 (stack-arg 4)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 14 #x3F)) (agc-w p 1 (logior (logand mode 3) (ash (logand f 7) 8)))
      (agc-w p 2 (logand cmp #xFFFFFFF8)) (agc-w p 3 (ash cmp -32))
      (agc-w p 4 mask) (agc-w p 5 (ash mask -32)) (agc-w p 6 ref) (agc-w p 7 (ash ref -32))
      (dotimes (i 6) (mem-write 32 (+ p 32 (* 4 i)) 0 :le))
      (unless (= b1 0)
        (agc-w p 8 (logand b1 #xFFFFFFFC)) (agc-w p 9 (ash b1 -32))
        (agc-w p 10 (logior (logand (stack-arg 2) #xFFFFF) (ash (logand (stack-arg 0) 3) 28))))
      (unless (= b2 0)
        (agc-w p 11 (logand b2 #xFFFFFFFC)) (agc-w p 12 (ash b2 -32))
        (agc-w p 13 (logior (logand (stack-arg 5) #xFFFFF) (ash (logand (stack-arg 3) 3) 28)))))
    p))

;;; ---- memory --------------------------------------------------------------------------------------

;; (buffer, cache permission, mode, address, 4K pages): PRIME_UTCL2 (#x5D), 5 dwords: permission
;; 2:0, mode 3, the prefetch parser's engine 30 (the DCB's; the ACB's 0), the address 16K-aligned,
;; the pages (13:0). The command processor has no translation cache to prime: it runs as a NOP
(defun agc-prime-utcl2 (buf perm mode addr pages pfp)
  (declare (type u64 buf perm mode addr pages pfp))
  (let ((p (agc-alloc buf 5)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 5 #x5D)) (agc-w p 1 (logior (logand perm 7) (ash (logand mode 1) 3) (ash pfp 30)))
      (agc-w p 2 (logand addr #xFFFFC000)) (agc-w p 3 (ash addr -32)) (agc-w p 4 (logand pages #x3FFF)))
    p))
(defhle "libSceAgc" "sceAgcDcbPrimeUtcl2" :ret :addr :args ((buf :addr) (perm :u32) (mode :u32) (addr :addr) (pages :u32)) (agc-prime-utcl2 buf perm mode addr pages 1))
(defhle "libSceAgc" "sceAgcAcbPrimeUtcl2" :ret :addr :args ((buf :addr) (perm :u32) (mode :u32) (addr :addr) (pages :u32)) (agc-prime-utcl2 buf perm mode addr pages 0))

;; (buffer, engine, atomic op, command, cache policy, address, source, compare, loop interval):
;; ATOMIC_MEM (#x1E), 9 dwords: the op 6:0, command 11:8, policy 26:25, engine 31:30; the address,
;; source and compare data (64 bits each), the loop interval / 64 (9:0) [ANYPS5]. The ACB's (no
;; engine) has the address before the policy
(defun agc-atomic-mem (buf engine op cmd policy addr src cmp loop)
  (declare (type u64 buf engine op cmd policy addr src cmp loop))
  (let ((p (agc-alloc buf 9)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 9 #x1E))
      (agc-w p 1 (logior (logand op #x7F) (ash (logand cmd #xF) 8) (ash (logand policy 3) 25) (ash (logand engine 3) 30)))
      (agc-w p 2 addr) (agc-w p 3 (ash addr -32)) (agc-w p 4 src) (agc-w p 5 (ash src -32))
      (agc-w p 6 cmp) (agc-w p 7 (ash cmp -32)) (agc-w p 8 (logand (ash (logand loop #xFFFF) -6) #x3FF)))
    p))
(defhle "libSceAgc" "sceAgcDcbAtomicMem" :ret :addr :args ((buf :addr) (engine :u8) (op :u8) (cmd :u8) (policy :u8) (addr :addr) (src-data :u64) (compare-data :u64) (loop-interval :u16))
  (agc-atomic-mem buf (logand engine #xFF) (logand op #xFF) (logand cmd #xFF) (logand policy #xFF) addr
                  (stack-arg 0) (stack-arg 1) (stack-arg 2)))
(defhle "libSceAgc" "sceAgcAcbAtomicMem" :ret :addr :args ((buf :addr) (op :u8) (cmd :u8) (addr :addr) (policy :u8) (src :u64) (compare-data :u64) (loop-interval :u16))
  (agc-atomic-mem buf 0 (logand op #xFF) (logand cmd #xFF) (logand policy #xFF) addr src (stack-arg 0) (stack-arg 1)))

;; (buffer, [engine,] control, mode, GDS op, source, offset, index, mask, data, compare, extra):
;; ATOMIC_GDS (#x1D), 11 dwords [ANYPS5]: the operation (control 7:0, its bit 9 at 16, bit 5 at 18,
;; bit 6 at 20, 17 set for mode 1 without bit 5, the engine 31:30); the GDS op's bit 0 at 8 and the
;; source 5:0; offset, index; the mask's bytes 0 and 2; data; compare and extra data (64 bits each).
;; The entries without _0900 clear the control's bit 7
(defun agc-atomic-gds (buf engine ctl mode gop src off index mask data cmp extra)
  (declare (type u64 buf engine ctl mode gop src off index mask data cmp extra))
  (let ((p (agc-alloc buf 11)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 11 #x1D))
      (agc-w p 1 (logior (logand ctl #xFF) (ash (logand ctl #x200) 7) (ash (logand ctl #x20) 13) (ash (logand ctl #x40) 14)
                         (if (and (= (logand ctl #x20) 0) (= mode 1)) #x20000 0) (ash (logand engine 3) 30)))
      (agc-w p 2 (logior (ash (logand gop 1) 8) (logand src #x3F))) (agc-w p 3 (logand off #xFFFF))
      (agc-w p 4 (logand index #xFFFF)) (agc-w p 5 (logand mask #x00FF00FF)) (agc-w p 6 data)
      (agc-w p 7 cmp) (agc-w p 8 (ash cmp -32)) (agc-w p 9 extra) (agc-w p 10 (ash extra -32)))
    p))
(defhle "libSceAgc" "sceAgcDcbAtomicGds_0900" :ret :addr :args ((buf :addr) (engine :u32) (ctl :u32) (mode :u32) (gop :u32) (src :u32) (offset :u16) (index :u16) (mask :u32) (data :u32) (compare-data :u64) (extra-data :u64))
  (agc-atomic-gds buf engine (logand ctl #xFFFFFFFF) (logand mode #xFFFFFFFF) gop src (stack-arg 0) (stack-arg 1)
                  (stack-arg 2) (stack-arg 3) (stack-arg 4) (stack-arg 5)))
(defhle "libSceAgc" "sceAgcDcbAtomicGds" :ret :addr :args ((buf :addr) (engine :u32) (ctl :u32) (mode :u32) (gop :u32) (src :u32) (offset :u16) (index :u16) (mask :u32) (data :u32) (compare-data :u64) (extra-data :u64))
  (agc-atomic-gds buf engine (logand ctl #xFFFFFF7F) (logand mode #xFFFFFFFF) gop src (stack-arg 0) (stack-arg 1)
                  (stack-arg 2) (stack-arg 3) (stack-arg 4) (stack-arg 5)))
(defhle "libSceAgc" "sceAgcAcbAtomicGds_0900" :ret :addr :args ((buf :addr) (ctl :u32) (mode :u32) (gop :u32) (src :u32) (off :u16) (index :u16) (mask :u32) (data :u32) (compare-data :u64) (extra-data :u64))
  (agc-atomic-gds buf 0 (logand ctl #xFFFFFFFF) (logand mode #xFFFFFFFF) gop src off (stack-arg 0) (stack-arg 1)
                  (stack-arg 2) (stack-arg 3) (stack-arg 4)))
(defhle "libSceAgc" "sceAgcAcbAtomicGds" :ret :addr :args ((buf :addr) (ctl :u32) (mode :u32) (gop :u32) (src :u32) (off :u16) (index :u16) (mask :u32) (data :u32) (compare-data :u64) (extra-data :u64))
  (agc-atomic-gds buf 0 (logand ctl #xFFFFFF7F) (logand mode #xFFFFFFFF) gop src off (stack-arg 0) (stack-arg 1)
                  (stack-arg 2) (stack-arg 3) (stack-arg 4)))

;; (buffer, destination, *pattern (16 bytes), bytes): the destination filled with the pattern, size / 16
;; copies. The PS5's driver runs a compute program of its own for it [ANYPS5]; here WRITE_DATA puts
;; the pattern once and DMA_DATA copies double it to the end (*approximate*: other packets than the
;; PS5's, the same memory after). A size below 16: a 2-dword NOP, nothing written
(defhle "libSceAgc" "sceAgcCbMemsetExclusive" :ret :addr :args ((buf :addr) (dst :addr) (pattern :addr) (size :u64))
  (let ((n (ash size -4)))
    (if (= n 0)
        (let ((p (agc-alloc buf 2)))
          (unless (= p 0) (agc-w p 0 (agc-pm4 2 #x10)) (agc-w p 1 0))
          p)
        (let ((p (agc-alloc buf 8)))
          (unless (= p 0)
            (agc-w p 0 (agc-pm4 8 #x37)) (agc-w p 1 #x40000200) (agc-w p 2 (logand dst #xFFFFFFFC)) (agc-w p 3 (ash dst -32))
            (dotimes (i 4) (mem-write 32 (+ p 16 (* 4 i)) (mem-read 32 (+ pattern (* 4 i)) :le) :le))
            (let ((done 1))
              (loop while (< done n) do
                (let ((k (min done (- n done))))
                  (agc-dma-data buf 0 0 0 (+ dst (* 16 done)) 0 0 dst (* 16 k) 1 0 0)
                  (setq done (+ done k))))))
          p))))

;;; ---- synchronisation -----------------------------------------------------------------------------

;; (buffer, address, wait for mailbox, signal type, op): the DCB's and ACB's MEM_SEMAPHORE between
;; the driver's tags, 11 dwords: the begin tag (a 4-dword SET_UCONFIG_REG of USERDATA_2: #xC9010000
;; signal / #xC9020000 wait | the address's 47:32, then its low dword); a signal: a 3-dword NOP then
;; MEM_SEMAPHORE; a wait: MEM_SEMAPHORE then the end tag (#xC9000000, R 1 in a DCB, 0 in an ACB).
;; MEM_SEMAPHORE (#x39): the address 8-byte aligned, control: mailbox 16, signal type 20, the op
;; 31:29 (6 signal, 7 wait; others refused)
(defun agc-mem-semaphore (buf addr mailbox signal op r)
  (declare (type u64 buf addr mailbox signal op r))
  (if (or (< op 6) (> op 7))
      0
      (let ((p (agc-alloc buf 11)))
        (unless (= p 0)
          (agc-w p 0 (agc-pm4 4 #x79)) (agc-w p 1 +userdata-2+)
          (agc-w p 2 (logior (if (= op 6) +tag-sem-signal+ +tag-sem-wait+) (ldb (byte 16 32) addr))) (agc-w p 3 addr)
          (let ((s (if (= op 6) (+ p 28) (+ p 16))))
            (when (= op 6) (agc-w p 4 (agc-pm4 3 #x10)) (agc-w p 5 0) (agc-w p 6 0))
            (agc-w s 0 (agc-pm4 4 #x39)) (agc-w s 1 (logand addr #xFFFFFFF8)) (agc-w s 2 (ash addr -32))
            (agc-w s 3 (logior (ash op 29) (ash (logand signal 1) 20) (ash (logand mailbox 1) 16)))
            (when (= op 7) (agc-w s 4 (agc-pm4 3 #x79 r)) (agc-w s 5 +userdata-2+) (agc-w s 6 +tag-sem-end+))))
        p)))
(defhle "libSceAgc" "sceAgcDcbMemSemaphore" :ret :addr :args ((buf :addr) (addr :addr) (mailbox :u8) (signal :u8) (op :u8))
  (agc-mem-semaphore buf addr (logand mailbox #xFF) (logand signal #xFF) (logand op #xFF) 1))
(defhle "libSceAgc" "sceAgcAcbMemSemaphore" :ret :addr :args ((buf :addr) (addr :addr) (mailbox :u8) (signal :u8) (op :u8))
  (agc-mem-semaphore buf addr (logand mailbox #xFF) (logand signal #xFF) (logand op #xFF) 0))
;; the Cb one: MEM_SEMAPHORE alone, the op unchecked [ANYPS5]
(defhle "libSceAgc" "sceAgcCbMemSemaphore" :ret :addr :args ((buf :addr) (addr :addr) (mailbox :u32) (signal :u32) (op :u32))
  (let ((p (agc-alloc buf 4)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 4 #x39)) (agc-w p 1 (logand addr #xFFFFFFF8)) (agc-w p 2 (ash addr -32))
      (agc-w p 3 (logior (ash (logand mailbox 1) 16) (ash (logand signal 1) 20) (ash op 29))))
    p))

;; (buffer, compare function, write space, *write, data, *poll, reference, mask): COND_WRITE (#x45),
;; 9 dwords [ANYPS5]: control (the function 2:0, the poll in memory 4, the write space 9:8: 0 a
;; register, 1 memory), the poll address, reference, mask, the write address, the data
(defhle "libSceAgc" "sceAgcCbCondWrite" :ret :addr :args ((buf :addr) (f :u32) (space :u32) (waddr :addr) (data :u32) (paddr :addr) (reference :u32) (mask :u32))
  (let ((p (agc-alloc buf 9)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 9 #x45)) (agc-w p 1 (logior #x10 (logand f 7) (ash (logand space 3) 8)))
      (agc-w p 2 paddr) (agc-w p 3 (ash paddr -32)) (agc-w p 4 (stack-arg 0)) (agc-w p 5 (stack-arg 1))
      (agc-w p 6 waddr) (agc-w p 7 (ash waddr -32)) (agc-w p 8 data))
    p))

;; (buffer, condition, op, wait op, address, -): SET_PREDICATION (#x20), 4 dwords: the condition 8,
;; wait 12, the op 18:16; the address 16-byte aligned
(defhle "libSceAgc" "sceAgcDcbSetPredication" :ret :addr :args ((buf :addr) (cnd :u8) (op :u8) (wait :u8) (addr :addr) (count :u32))
  (let ((p (agc-alloc buf 4)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 4 #x20))
      (agc-w p 1 (logior (ash (logand cnd 1) 8) (ash (logand wait 1) 12) (ash (logand op 7) 16)))
      (agc-w p 2 (logand addr #xFFFFFFF0)) (agc-w p 3 (ash addr -32)))
    (progn count p)))

;; (buffer, policy, *buffer, bytes, reset count, force reset, report and reset, interval in 100K
;; clocks): GET_LOD_STATS (#x8E), 5 dwords: the size, the address 64-byte aligned, control (policy
;; 29:28, report and reset 19, force 18, reset count 17:10, interval 9:2)
(defhle "libSceAgc" "sceAgcDcbGetLodStats" :ret :addr :args ((buf :addr) (policy :u8) (addr :addr) (size :u32) (reset :u32) (force :u8) (report-and-reset :u8) (reporting-interval-in100k-clocks :u32))
  (let ((p (agc-alloc buf 5)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 5 #x8E)) (agc-w p 1 size) (agc-w p 2 (logand addr #xFFFFFFC0)) (agc-w p 3 (ash addr -32))
      (agc-w p 4 (logior (ash (logand policy 3) 28) (ash (logand (stack-arg 0) 1) 19) (ash (logand force 1) 18)
                         (ash (logand reset #xFF) 10) (ash (logand (stack-arg 1) #xFF) 2))))
    p))

;; (dst u32 *, packet) -> 0: a type-3 packet of 3 dwords or more carries the software version in its
;; dword 1 [ANYPS5]; another packet: invalid packet
(defhle "libSceAgc" "sceAgcDcbGetSystemSoftwareVersion" :ret :i32 :args ((dst :addr) (cmd :addr))
  (let ((h (mem-read 32 cmd :le)))
    (if (and (= (ldb (byte 2 30) h) 3) (>= (+ (ldb (byte 14 16) h) 2) 3))
        (progn (mem-write 32 dst (mem-read 32 (+ cmd 4) :le) :le) 0)
        +agc-error-invalid-packet+)))

;;; ---- markers -------------------------------------------------------------------------------------

;; (buffer, text, length, colour): the push marker's NOP holding LENGTH bytes of the text and a NUL
;; (zero-padded to dwords), with POP the pop marker's 2-dword NOP after it [ANYPS5]. The colour is
;; for capture tools, not written. A length of #x10000 or more: refused
(defun agc-marker (buf str len pop)
  (declare (type u64 buf str len pop))
  (if (or (>= len #x10000) (and (= str 0) (/= len 0)))
      0
      (let* ((payload (floor (+ len 4) 4)) (push (1+ payload)) (p (agc-alloc buf (+ push (* 2 pop)))))
        (unless (= p 0)
          (agc-w p 0 (agc-pm4 push #x10 +agc-r-push-marker+))
          (dotimes (i payload) (mem-write 32 (+ p 4 (* 4 i)) 0 :le))
          (dotimes (i len) (mem-write 8 (+ p 4 i) (mem-read 8 (+ str i) :le) :le))
          (when (= pop 1)
            (mem-write 32 (+ p (* 4 push)) (agc-pm4 2 #x10 +agc-r-pop-marker+) :le) (mem-write 32 (+ p (* 4 push) 4) 0 :le)))
        p)))
(defun agc-strlen (str)
  (declare (type u64 str))
  (if (= str 0) 0 (os.orbis::c-strlen str)))
(defhle "libSceAgc" "sceAgcDcbSetMarker" :ret :addr :args ((buf :addr) (str :addr) (color :u32)) (progn color (agc-marker buf str (agc-strlen str) 1)))
(defhle "libSceAgc" "sceAgcAcbSetMarker" :ret :addr :args ((buf :addr) (str :addr) (color :u32)) (progn color (agc-marker buf str (agc-strlen str) 1)))
(defhle "libSceAgc" "sceAgcDcbSetMarkerSpan" :ret :addr :args ((buf :addr) (str :addr) (len :u32) (color :u32)) (progn color (agc-marker buf str (logand len #xFFFFFFFF) 1)))
(defhle "libSceAgc" "sceAgcAcbSetMarkerSpan" :ret :addr :args ((buf :addr) (str :addr) (len :u32) (color :u32)) (progn color (agc-marker buf str (logand len #xFFFFFFFF) 1)))
(defhle "libSceAgc" "sceAgcDcbPushMarkerSpan" :ret :addr :args ((buf :addr) (str :addr) (len :u32) (color :u32)) (progn color (agc-marker buf str (logand len #xFFFFFFFF) 0)))
(defhle "libSceAgc" "sceAgcAcbPushMarkerSpan" :ret :addr :args ((buf :addr) (str :addr) (len :u32) (color :u32)) (progn color (agc-marker buf str (logand len #xFFFFFFFF) 0)))

;;; ---- draws ---------------------------------------------------------------------------------------

;; (buffer, index offset, index count, modifier): DRAW_INDEX_OFFSET_2 (#x35): the maximum (the count,
;; at least 1), the offset, the count, the initiator
(defhle "libSceAgc" "sceAgcDcbDrawIndexOffset" :ret :addr :args ((buf :addr) (off :u32) (count :u32) (modifier :u64))
  (let ((p (agc-alloc buf 5)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 5 #x35)) (agc-w p 1 (max (logand count #xFFFFFFFF) 1)) (agc-w p 2 off) (agc-w p 3 count)
      (agc-w p 4 (agc-draw-initiator modifier)))
    p))

;; (buffer, attribute address, attribute index): INDEX_ATTRIBUTES_INDIRECT (#x91), 4 dwords: the
;; address 16-byte aligned, the index 15:0 [ANYPS5]
(defhle "libSceAgc" "sceAgcDcbSetIndexIndirectArgs" :ret :addr :args ((buf :addr) (addr :u64) (index :u32))
  (let ((p (agc-alloc buf 4)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 4 #x91)) (agc-w p 1 (logand addr #xFFFFFFF0)) (agc-w p 2 (ash addr -32))
      (agc-w p 3 (logand index #xFFFF)))
    p))

;; (buffer, data offset, count indirect, max count or count, *count, stride, modifier): the multi
;; indirect draws, 16 dwords: the begin tag, DRAW_INDIRECT_MULTI (#x2C) or DRAW_INDEX_INDIRECT_MULTI
;; (#x38) of 10 dwords, the end tag. The packet: the offset from SET_BASE's address; the base vertex,
;; first index and start instance registers (agcdcb.lisp's AGC-INDIRECT-LOCATIONS); control: the draw
;; index's register (the modifier's bit 3: SGPR base + bits 28:24 at 15:0 and the enable 31, else
;; #x280), the modifier's bit 4 at 27, an indexed draw's bit 1 at 28 (the first index's enable), the
;; count from memory 30; the count (or the maximum), its address, the stride, the initiator
(defun agc-draw-multi (buf off ci count caddr stride modifier indexed)
  (declare (type u64 buf off ci count caddr stride modifier indexed))
  (let ((p (agc-alloc buf 16)) (loc (agc-indirect-locations modifier indexed)) (low (logand modifier #xFFFFFFFF)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 3 #x79 1)) (agc-w p 1 +userdata-2+)
      (agc-w p 2 (if (= indexed 1) +tag-draw-index-indirect-multi+ +tag-draw-indirect-multi+))
      (let ((d (+ p 12)))
        (agc-w d 0 (agc-pm4 10 (if (= indexed 1) #x38 #x2C))) (agc-w d 1 off) (agc-w d 2 loc) (agc-w d 3 (ash loc -32))
        (agc-w d 4 (logior (if (logbitp 3 low) (+ (agc-sgpr-base modifier) (ldb (byte 5 24) low)) +agc-sh-none+)
                           (ash (logand low #x10) 23) (if (= indexed 1) (ash (logand low 2) 27) 0)
                           (ash (logand ci 1) 30) (ash (logand low 8) 28)))
        (agc-w d 5 count) (agc-w d 6 (logand caddr #xFFFFFFFC)) (agc-w d 7 (ash caddr -32)) (agc-w d 8 stride)
        (agc-w d 9 (if (= indexed 1) (agc-draw-initiator modifier) (logior (agc-draw-initiator modifier) 2))))
      (agc-w (+ p 52) 0 (agc-pm4 3 #x79 1)) (agc-w (+ p 52) 1 +userdata-2+) (agc-w (+ p 52) 2 +tag-draw-end+))
    p))
(defhle "libSceAgc" "sceAgcDcbDrawIndirectMulti" :ret :addr :args ((buf :addr) (off :u32) (ci :u32) (count :u32) (caddr :addr) (stride :u32) (modifier :u64))
  (agc-draw-multi buf (logand off #xFFFFFFFF) ci count caddr stride (stack-arg 0) 0))
(defhle "libSceAgc" "sceAgcDcbDrawIndexIndirectMulti" :ret :addr :args ((buf :addr) (off :u32) (ci :u32) (count :u32) (caddr :addr) (stride :u32) (modifier :u64))
  (agc-draw-multi buf (logand off #xFFFFFFFF) ci count caddr stride (stack-arg 0) 1))

;; (buffer, instance count, *object ids, *indices, index count, modifier): 15 dwords: the begin tag,
;; DRAW_INDEX_MULTI_INST (#x3A) of 9 dwords (the instances, the object ids' address, the maximum
;; index count (at least 1), the indices' address, the count, the initiator with bit 7), the end tag.
;; KytyPS5's argument order and body, which its command processor reads; AnyPS5 has the index count
;; first and the two halves swapped
(defhle "libSceAgc" "sceAgcDcbDrawIndexMultiInstanced" :ret :addr :args ((buf :addr) (inst :u32) (objs :addr) (idx :addr) (count :u32) (modifier :u64))
  (let ((p (agc-alloc buf 15)))
    (unless (= p 0)
      (agc-w p 0 (agc-pm4 3 #x79 1)) (agc-w p 1 +userdata-2+) (agc-w p 2 +tag-draw-index-multi-inst+)
      (let ((d (+ p 12)))
        (agc-w d 0 (agc-pm4 9 #x3A)) (agc-w d 1 inst) (agc-w d 2 objs) (agc-w d 3 (ash objs -32))
        (agc-w d 4 (max (logand count #xFFFFFFFF) 1)) (agc-w d 5 idx) (agc-w d 6 (ash idx -32)) (agc-w d 7 count)
        (agc-w d 8 (logior (agc-draw-initiator modifier) #x80)))
      (agc-w (+ p 48) 0 (agc-pm4 3 #x79 1)) (agc-w (+ p 48) 1 +userdata-2+) (agc-w (+ p 48) 2 +tag-draw-end+))
    p))

;;; ---- flips ---------------------------------------------------------------------------------------

;; (buffer, video out handle, buffer index, flip mode, flip argument): the ACB's flip, agcdcb.lisp's
;; with the compute queue's tags (R 0) and its end-of-shader release
(defhle "libSceAgc" "sceAgcAcbSetFlip" :ret :addr :args ((buf :addr) (handle :u32) (index :i32) (mode :u32) (arg :i64)) (agc-set-flip buf handle index mode arg 1))

;;; ---- no known behaviour ----------------------------------------------------------------------------

;; the suspend point check: no suspend pending (as agc.lisp's sceAgcSuspendPoint)
(defhle "libSceAgc" "sceAgcSuspendPointAndCheckStatus" :ret :i32 :args () 0)

;; No known behaviour in either source (AnyPS5 names it NotImplemented; KytyPS5 lacks it)
(defhle-todo "libSceAgc"
  "sceAgcAcbInitializeDefaultHardwareState" :ret :i32 :args ())
