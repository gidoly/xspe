;;;; flow.lisp - NEC uCOM-4 branches, calls, returns, skips, and timer/interrupt control.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isa.ucom)

(defmacro uc-mask-pc (addr) `(logand ,addr ,(uc-prop :prg-mask)))

(defuc nop (:b1 0 0)
  (:asm "nop")
  0)

(defuc di (:b1 0 1)
  (:asm "di")
  (:feature :ucom43)
  (setf (ucom-inte-f cpu) 0))

(defuc tit (:b1 0 3)
  (:asm "tit")
  (setf (ucom-skip cpu) (if (/= (ucom-int-f cpu) 0) 1 0)
        (ucom-int-f cpu) 0))

(defuc tc (:b1 0 4)
  (:asm "tc")
  (setf (ucom-skip cpu) (if (/= (ucom-carry cpu) 0) 1 0)))

(defuc ttm (:b1 0 5)
  (:asm "ttm")
  (:feature :ucom43)
  (setf (ucom-skip cpu) (if (/= (ucom-timer-f cpu) 0) 1 0)))

(defuc ded (:b1 1 3)
  (:asm "ded")
  (let ((v (logand (- (ucom-dpl cpu) 1) #xF)))
    (setf (ucom-dpl cpu) v
          (ucom-skip cpu) (if (= v #xF) 1 0))))

(defuc stm (:b2 1 4 arg)
  (:asm "stm" arg)
  (:feature :ucom43)
  (setf (ucom-timer-f cpu) 0))

(defuc cli (:b2 1 6 arg)
  (:asm "cli" arg)
  (setf (ucom-skip cpu) (if (= (ucom-dpl cpu) (logand arg #xF)) 1 0)))

(defuc ei (:b1 3 1)
  (:asm "ei")
  (:feature :ucom43)
  (setf (ucom-inte-f cpu) 1))

(defuc ind (:b1 3 3)
  (:asm "ind")
  (let ((v (logand (+ (ucom-dpl cpu) 1) #xF)))
    (setf (ucom-dpl cpu) v
          (ucom-skip cpu) (if (= v 0) 1 0))))

(defuc jpa (:b1 4 1)
  (:asm "jpa")
  (branch-to (uc-mask-pc (logior (logandc2 (ucom-npc cpu) #x3F)
                                  (ash (logand (ucom-acc cpu) #xF) 2)))))

(defuc rt (:b1 4 8)
  (:asm "rt")
  (branch-to (uc-pop-stack)))

(defuc rts (:b1 4 9)
  (:asm "rts")
  (branch-to (uc-pop-stack))
  (setf (ucom-skip cpu) 1))

(defuc jmp (:b2 10 ((0 1) (hi 3)) lo)
  (:asm "jmp" (:addr11 hi lo))
  (branch-to (uc-mask-pc (logior (ash hi 8) lo))))

(defuc cal (:b2 10 ((1 1) (hi 3)) lo)
  (:asm "cal" (:addr11 hi lo))
  (uc-push-stack (ucom-npc cpu))
  (branch-to (uc-mask-pc (logior (ash hi 8) lo))))

(defuc czp (:b1 11 imm4)
  (:asm "czp" imm4)
  (uc-push-stack (ucom-npc cpu))
  (branch-to (uc-mask-pc (ash imm4 2))))

(defuc jcp (:b1 ((3 2) (hi2 2)) lo4)
  (:asm "jcp" (:jcp hi2 lo4))
  (branch-to (uc-mask-pc (logior (logandc2 (ucom-npc cpu) #x3F)
                                  (ash hi2 4)
                                  lo4))))
