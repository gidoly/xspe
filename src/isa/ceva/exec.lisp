;;;; exec.lisp - CEVA XpertTeak guest executor, decoder, length, fetch, step, run, start, reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

;;; Define any remaining decoded patterns from opcodes.lisp not yet modeled in
;;; alu.lisp/mul.lisp/move.lisp/flow.lisp as explicit :undescribed refusals.
(defmacro define-ceva-undescribed ()
  (let ((have (mapcar #'insn-name (isa-insn-list 'ceva))))
    `(progn
       ,@(loop for e in (ceva-encodings)
               unless (member (first e) have)
                 collect `(defceva ,(first e) (:doc "not described yet: refused")
                            (raise :undescribed))))))
(define-ceva-undescribed)

(defun ceva-illegal (cpu insn)
  (declare (type ceva cpu) (type (unsigned-byte 16) insn) (ignore insn))
  (with-isa (ceva)
    (block ceva-sem (raise :illegal) 0)))

(define-executor ceva-execute ceva :illegal ceva-illegal)
(define-decoder ceva-decode ceva)

(defmacro define-ceva-length ()
  (let ((two (loop for insn in (isa-insn-list 'ceva)
                   when (third (assoc (insn-name insn) *ceva-encodings*))
                     collect (insn-index insn))))
    `(defun ceva-length (w)
       "Return instruction length in 16-bit words (1 or 2) from primary word W."
       (declare (type (unsigned-byte 16) w))
       (case (ceva-decode w) (,two 2) (t 1)))))
(define-ceva-length)

(defun ceva-fetch (cpu addr)
  "Fetch 16-bit little-endian instruction word at word address ADDR (byte (* 2 addr))."
  (declare (type ceva cpu) (type (unsigned-byte 32) addr) (ignore cpu))
  (with-isa (ceva)
    (mem 16 (ash (logand addr #x3FFFF) 1))))

(defun ceva-step (cpu)
  "Execute one CEVA XpertTeak instruction with REP and 4-level BKREP hardware loops."
  (declare (type ceva cpu))
  (if (/= (ceva-stop cpu) 0)
      0
      (let* ((pc0 (ceva-pc cpu))
             (insn (ceva-fetch cpu pc0))
             (len (ceva-length insn))
             (seq-npc (logand (+ pc0 len) #x3FFFF))
             (target-npc seq-npc))
        (declare (type (unsigned-byte 16) insn)
                 (type (unsigned-byte 32) pc0 seq-npc target-npc))
        ;; Single-instruction REP repeat hardware (teakra Interpreter::Run lines 93-100)
        (when (/= (ceva-rep cpu) 0)
          (if (= (ceva-repc cpu) 0)
              (setf (ceva-rep cpu) 0)
              (setf (ceva-repc cpu) (- (ceva-repc cpu) 1)
                    target-npc pc0)))
        ;; 4-level block repeat hardware (teakra Interpreter::Run lines 102-110)
        (when (and (/= (ceva-lp cpu) 0) (> (ceva-bcn cpu) 0))
          (let ((top (logand (- (ceva-bcn cpu) 1) 3)))
            (when (= seq-npc (logand (+ (aref (ceva-bkrep-end cpu) top) 1) #x3FFFF))
              (if (= (aref (ceva-bkrep-cnt cpu) top) 0)
                  (let ((nb (- (ceva-bcn cpu) 1)))
                    (setf (ceva-bcn cpu) nb
                          (ceva-lp cpu) (if (/= nb 0) 1 0)))
                  (setf (aref (ceva-bkrep-cnt cpu) top)
                        (- (aref (ceva-bkrep-cnt cpu) top) 1)
                        target-npc (aref (ceva-bkrep-start cpu) top))))))
        (setf (ceva-npc cpu) (logand (+ pc0 1) #x3FFFF))
        (ceva-execute cpu insn)
        (if (/= (ceva-exc cpu) 0)
            (setf (ceva-stop cpu) 2)
            (setf (ceva-pc cpu)
                  (if (= (ceva-npc cpu) seq-npc)
                      target-npc
                      (logand (ceva-npc cpu) #x3FFFF))))
        0)))

(defun ceva-run (cpu n)
  "Run up to N steps on CPU, returning steps taken."
  (declare (type ceva cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (ceva-stop cpu) 0))
          do (ceva-step cpu) (setq k (+ k 1)))
    k))

(defun ceva-start (cpu &optional (pc 0))
  "Initialize CPU state and begin execution at word address PC."
  (declare (type ceva cpu) (type (unsigned-byte 32) pc))
  (setf (ceva-a0 cpu) 0 (ceva-a1 cpu) 0
        (ceva-b0 cpu) 0 (ceva-b1 cpu) 0
        (ceva-a1s cpu) 0 (ceva-b1s cpu) 0
        (ceva-x0 cpu) 0 (ceva-x1 cpu) 0
        (ceva-y0 cpu) 0 (ceva-y1 cpu) 0
        (ceva-p0 cpu) 0 (ceva-p1 cpu) 0
        (ceva-pe0 cpu) 0 (ceva-pe1 cpu) 0
        (ceva-sp cpu) 0 (ceva-sv cpu) 0
        (ceva-repc cpu) 0 (ceva-repcs cpu) 0 (ceva-rep cpu) 0
        (ceva-page cpu) 0 (ceva-pcmhi cpu) 0
        (ceva-mixp cpu) 0 (ceva-vtr0 cpu) 0 (ceva-vtr1 cpu) 0
        (ceva-prpage cpu) 0
        (ceva-st0 cpu) #x0800 ; fz=1
        (ceva-stt0 cpu) #x0080
        (ceva-stt1 cpu) 0 (ceva-stt2 cpu) 0
        (ceva-mod0 cpu) #x0006 ; sata=1
        (ceva-mod1 cpu) #x2000 ; cmd=1
        (ceva-mod2 cpu) 0
        (ceva-mod3 cpu) #xE000 ; ccnta=1, cpc=1, crep=1
        (ceva-cfgi cpu) 0 (ceva-cfgj cpu) 0
        (ceva-stepi0 cpu) 0 (ceva-stepj0 cpu) 0
        (ceva-bcn cpu) 0 (ceva-lp cpu) 0
        (ceva-pc cpu) (logand pc #x3FFFF)
        (ceva-npc cpu) (logand pc #x3FFFF)
        (ceva-exc cpu) 0 (ceva-stop cpu) 0)
  (dotimes (i 8) (setf (aref (ceva-r cpu) i) 0))
  (dotimes (i 4)
    (setf (aref (ceva-ext cpu) i) 0
          (aref (ceva-arp cpu) i) 0
          (aref (ceva-arpb cpu) i) 0
          (aref (ceva-bkrep-cnt cpu) i) 0
          (aref (ceva-bkrep-start cpu) i) 0
          (aref (ceva-bkrep-end cpu) i) 0))
  (setf (aref (ceva-ar cpu) 0) #x44A0  ; r0/+1, r4/+2
        (aref (ceva-ar cpu) 1) #x9CC3) ; r2/-2, r6/+s
  (dotimes (i 2) (setf (aref (ceva-arb cpu) i) (aref (ceva-ar cpu) i)))
  (dotimes (i 65536) (setf (aref (ceva-dmem cpu) i) 0))
  0)

(defun ceva-reset (cpu)
  "Reset CPU state to PC = 0."
  (declare (type ceva cpu))
  (ceva-start cpu 0))
