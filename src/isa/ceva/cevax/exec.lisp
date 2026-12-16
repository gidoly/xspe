;;;; src/isa/ceva/cevax/exec.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun cevax-illegal (cpu insn)
  (declare (type cevax cpu) (type (unsigned-byte 16) insn))
  (if (= insn #xFFFF)
      (setf (cevax-stop cpu) 2)
      (setf (cevax-exc cpu) 1
            (cevax-stop cpu) 2))
  0)

(define-executor cevax-execute ceva :illegal cevax-illegal)
(define-decoder cevax-decode ceva)

(defun cevax-step (cpu)
  "Execute one CEVA-X instruction on CPU (handles F8xx cells and SQ.bkrep loop)."
  (declare (type cevax cpu))
  (if (/= (cevax-stop cpu) 0)
      0
      (let* ((pc0 (cevax-pc cpu))
             (insn (cevax-fetch-cell cpu pc0)))
        (declare (type (unsigned-byte 16) insn)
                 (type (unsigned-byte 32) pc0))
        (setf (cevax-npc cpu) (logand (+ pc0 2) #x3FFFF))
        (cevax-execute cpu insn)
        (if (/= (cevax-exc cpu) 0)
            (setf (cevax-stop cpu) 2)
            (let ((next (logand (cevax-npc cpu) #x3FFFF)))
              (when (and (= (cevax-bkrep-active cpu) 1)
                         (= next (cevax-bkrep-end cpu)))
                (if (> (cevax-bkrep-cnt cpu) 0)
                    (setf (cevax-bkrep-cnt cpu) (- (cevax-bkrep-cnt cpu) 1)
                          next (cevax-bkrep-start cpu))
                    (setf (cevax-bkrep-active cpu) 0)))
              (setf (cevax-pc cpu) next)))
        0)))

(defun cevax-run (cpu n)
  "Run up to N instructions on CPU while stop = 0."
  (declare (type cevax cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (cevax-stop cpu) 0))
          do (cevax-step cpu) (setq k (+ k 1)))
    k))

(defun cevax-reset (cpu &optional (pc 0))
  "Reset CPU architectural state and set PC to byte address PC."
  (declare (type cevax cpu) (type (unsigned-byte 32) pc))
  (dotimes (i 8)
    (setf (aref (cevax-r cpu) i) 0
          (aref (cevax-g cpu) i) 0))
  (dotimes (i 16) (setf (aref (cevax-a cpu) i) 0))
  (dotimes (i 4)
    (setf (aref (cevax-modu cpu) i) 0
          (aref (cevax-s cpu) i) 0
          (aref (cevax-vc cpu) i) 0))
  (dotimes (i 3) (setf (aref (cevax-vpr cpu) i) 0))
  (dotimes (i 192) (setf (aref (cevax-vi cpu) i) 0))
  (dotimes (i 64) (setf (aref (cevax-vo cpu) i) 0))
  (setf (cevax-pr cpu) 0 (cevax-prs cpu) 0 (cevax-prg cpu) 0
        (cevax-bkrep-active cpu) 0 (cevax-line-rev cpu) 1 (cevax-ien cpu) 0
        (cevax-lci0 cpu) 0 (cevax-bkrep-start cpu) 0 (cevax-bkrep-end cpu) 0 (cevax-bkrep-cnt cpu) 0
        (cevax-modg cpu) 0 (cevax-mod0 cpu) 0 (cevax-mod1 cpu) 0 (cevax-mod2 cpu) 0
        (cevax-mod3 cpu) 0 (cevax-mod4 cpu) 0 (cevax-modp cpu) 0 (cevax-modpb cpu) 0
        (cevax-imask cpu) 0 (cevax-ipendt cpu) 0
        (cevax-vsatmod cpu) 0 (cevax-vrndx cpu) 0 (cevax-vrndv cpu) 0
        (cevax-vps0 cpu) 0 (cevax-vmsn0 cpu) 0 (cevax-vux cpu) 0
        (cevax-stride0 cpu) 0 (cevax-stride1 cpu) 0
        (cevax-pdma-ext cpu) 0 (cevax-pdma-int cpu) 0 (cevax-pdma-ctrl cpu) 0
        (cevax-ddma-ext cpu) 0 (cevax-ddma-int cpu) 0 (cevax-ddma-ctrl cpu) 0
        (cevax-sp cpu) 0 (cevax-lr cpu) 0
        (cevax-pc cpu) (logand pc #x3FFFF)
        (cevax-npc cpu) (logand pc #x3FFFF)
        (cevax-exc cpu) 0 (cevax-stop cpu) 0)
  0)

(defun cevax-start (cpu &optional (pc 0))
  (declare (type cevax cpu) (type (unsigned-byte 32) pc))
  (cevax-reset cpu pc))
