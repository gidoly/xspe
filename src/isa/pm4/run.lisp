;;;; run.lisp - the command processor: a type-3 opcode's dispatch, a buffer run with its indirect buffers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After every file that defines packets (packet.lisp, gfx10.lisp): the dispatch is made from
;;;; *PM4-OPS* as they left it.

(in-package :isa.pm4)

;;; ---- the processor ------------------------------------------------------------------------

(defun pm4-illegal (cpu insn)
  (declare (type lvp cpu) (type (unsigned-byte 32) insn) (ignore cpu insn))
  0)

(define-decoder pm4-decode pm4)
(define-executor pm4-execute pm4 :illegal pm4-illegal)

(defun pm4-op (lvp op a n)
  "run type-3 opcode OP -> 1, or 0 when the processor does not have it"
  (declare (type lvp lvp) (type u32 op a n))
  (setf (lvp-pkt-a lvp) a (lvp-pkt-n lvp) n)
  (pm4-execute lvp (logior #xC0000000 (ash (logand op #xFF) 8))))

(defmacro define-pm4-dispatch ()
  (let ((ops (reverse *pm4-ops*)))
    `(defun pm4-op-name (op)
       (declare (type u32 op))
       (case op
         ,@(mapcar (lambda (o) `(,(second o) (host-write-string ,(string-downcase (symbol-name (first o))))))
                   ops)
         (otherwise (host-write-string "op ") (host-write-hex op 2)))
       nil)))
(define-pm4-dispatch)

(defun pm4-run (lvp addr dwords)
  "run the command buffer of DWORDS dwords at ADDR, and the indirect buffers it calls -> +lvp-ok+ or +lvp-error+"
  (declare (type lvp lvp) (type u32 addr dwords))
  (let ((at-stack (lvp-ib-at lvp)) (end-stack (lvp-ib-end lvp))
        (depth 0) (at addr) (end (wrap 32 (+ addr (* 4 dwords)))) (status +lvp-ok+))
    (declare (type u32 depth at end) (type u8 status))
    (loop
      (when (>= at end)
        (when (= depth 0) (return))
        (setq depth (- depth 1) at (aref at-stack depth) end (aref end-stack depth)))
      (when (< at end)
        (let* ((h (mem-read 32 at :le)) (type (ldb (byte 2 30) h)))
          (setf (lvp-packets lvp) (+ (lvp-packets lvp) 1))
          (cond
            ((= type 3)
             (let* ((op (ldb (byte 8 8) h)) (count (ldb (byte 14 16) h))
                    (n (if (and (= op #x10) (= count #x3FFF)) 0 (+ count 1)))
                    (a (wrap 32 (+ at 4))))
               (setf (lvp-last-op lvp) op)
               (setq at (wrap 32 (+ a (* 4 n))))
               (cond ((> at end) (setq status +lvp-error+ at end))
                     ;; INDIRECT_BUFFER (_CONST: the CE's, skipped): control (dwords [19:0], CHAIN [20]:
                     ;; Mesa's pkt3.json IB_CONTROL [MESAPKT3]). A chained buffer takes the place of the
                     ;; rest of this one (no return); else it is called. Only the 3-dword form
                     ((or (= op #x3F) (= op #x33))
                      (when (= op #x3F)
                        (let* ((c (mem-read 32 (+ a 8) :le)) (chain (logbitp 20 c))
                               (ib (addr64 (mem-read 32 a :le) (mem-read 32 (+ a 4) :le))))
                          (cond ((= n 13)
                                 ;; the PS5's branch (agccmd.lisp's sceAgcCbBranch, KytyPS5's CpOpBranch
                                 ;; [KYTYPS5]): mode [1:0], function [10:8]; compare address, mask,
                                 ;; reference (64 bits each); then and else buffers (address, count
                                 ;; [19:0]). The then buffer is called when (*compare & mask) FUNCTION
                                 ;; reference holds, else in mode 2 the else buffer
                                 (let* ((c0 (mem-read 32 a :le))
                                        (v (logand (mem-read 64 (addr64 (logand (mem-read 32 (+ a 4) :le) #xFFFFFFF8) (mem-read 32 (+ a 8) :le)) :le)
                                                   (logior (mem-read 32 (+ a 12) :le) (ash (mem-read 32 (+ a 16) :le) 32))))
                                        (ok (pm4-compare (ldb (byte 3 8) c0) v
                                                         (logior (mem-read 32 (+ a 20) :le) (ash (mem-read 32 (+ a 24) :le) 32))))
                                        (slot (if ok 28 (if (= (ldb (byte 2 0) c0) 2) 40 0))))
                                   (unless (or (= slot 0) (>= depth 4)
                                               (= (ldb (byte 20 0) (mem-read 32 (+ a slot 8) :le)) 0))
                                     (setf (aref at-stack depth) at (aref end-stack depth) end)
                                     (setq depth (+ depth 1))
                                     (let ((b (addr64 (mem-read 32 (+ a slot) :le) (mem-read 32 (+ a slot 4) :le))))
                                       (setq at b end (wrap 32 (+ b (* 4 (ldb (byte 20 0) (mem-read 32 (+ a slot 8) :le))))))))))
                                ((/= n 3)
                                 (setf (lvp-refused lvp) (+ (lvp-refused lvp) 1))
                                 (say 2 "pm4: indirect_buffer of " (udec n) " dwords refused"))
                                (chain (setq at ib end (wrap 32 (+ ib (* 4 (ldb (byte 20 0) c))))))
                                ((< depth 4)
                                 (setf (aref at-stack depth) at (aref end-stack depth) end)
                                 (setq depth (+ depth 1))
                                 (setq at ib end (wrap 32 (+ ib (* 4 (ldb (byte 20 0) c))))))))))
                     ;; COND_EXEC (#x22): address lo, hi, 0, count [13:0]: the next COUNT dwords
                     ;; skipped when the dword at the address is 0 (KytyPS5's CpOpCondExec [KYTYPS5])
                     ((= op #x22)
                      (when (and (= n 4) (= (mem-read 32 (addr64 (mem-read 32 a :le) (mem-read 32 (+ a 4) :le)) :le) 0))
                        (setq at (min end (wrap 32 (+ at (* 4 (logand (mem-read 32 (+ a 12) :le) #x3FFF))))))))
                     ((= (pm4-op lvp op a n) 0)
                      (setf (lvp-unknown lvp) (+ (lvp-unknown lvp) 1))
                      (when (>= *fmt-verbose* 2)
                        (host-write-string "pm4: ") (pm4-op-name op) (host-write-string " skipped") (host-newline))))))
            ((= type 0)
             (let ((n (+ (ldb (byte 14 16) h) 1)))
               (setf (lvp-pkt-a lvp) (wrap 32 (+ at 4)) (lvp-pkt-n lvp) n)
               (pm4-execute lvp h)
               (setq at (wrap 32 (+ at 4 (* 4 n))))))
            ((= type 2)
             (pm4-execute lvp h)
             (setq at (wrap 32 (+ at 4))))
            (t (setq status +lvp-error+ at end))))))
    (setf (lvp-status lvp) status)
    status))
