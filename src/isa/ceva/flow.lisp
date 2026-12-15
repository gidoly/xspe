;;;; flow.lisp - CEVA XpertTeak branches, calls, returns, repeat, and block-repeat instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun ceva-block-repeat (cpu lc end-addr)
  (declare (type ceva cpu) (type (unsigned-byte 16) lc) (type (unsigned-byte 32) end-addr))
  (let ((bcn (logand (ceva-bcn cpu) 3)))
    (setf (aref (ceva-bkrep-start cpu) bcn) (ceva-npc cpu)
          (aref (ceva-bkrep-end cpu) bcn) (logand end-addr #x3FFFF)
          (aref (ceva-bkrep-cnt cpu) bcn) lc
          (ceva-lp cpu) 1
          (ceva-bcn cpu) (+ bcn 1))))

(defun ceva-block-break (cpu)
  (declare (type ceva cpu))
  (let ((bcn (ceva-bcn cpu)))
    (when (> bcn 0)
      (let ((n (- bcn 1)))
        (setf (ceva-bcn cpu) n)
        (when (= n 0) (setf (ceva-lp cpu) 0))))))

(defceva nop (:asm) 
  (progn))

(defceva trap (:asm) 
  (setf (ceva-stop cpu) 1))

(defceva bkrep (:asm imm8 word2) 
  (ceva-block-repeat cpu imm8 (logior word2 (logand (ceva-npc cpu) #x30000))))

(defceva bkrep_1 (:asm register word2 address18_2) 
  (ceva-block-repeat cpu (ceva-read-reg5 cpu register) (logior word2 (ash address18_2 16))))

(defceva bkrep_r6 (:asm word2 address18_2) 
  (ceva-block-repeat cpu (aref (ceva-r cpu) 6) (logior word2 (ash address18_2 16))))

(defceva br (:asm word2 address18_2 cond) 
  (when (ceva-cond-p cpu cond) (setf (ceva-npc cpu) (logior word2 (ash address18_2 16)))))

(defceva brr (:asm reladdr7 cond) 
  (when (ceva-cond-p cpu cond) (if (= reladdr7 #x7F) (setf (ceva-stop cpu) 1) (setf (ceva-npc cpu) (logand (+ (ceva-npc cpu) (ceva-sext7-16 reladdr7)) #x3FFFF)))))

(defceva break (:asm) 
  (ceva-block-break cpu))

(defceva call (:asm word2 address18_2 cond) 
  (when (ceva-cond-p cpu cond) (ceva-push-pc cpu (ceva-npc cpu)) (setf (ceva-npc cpu) (logior word2 (ash address18_2 16)))))

(defceva calla (:asm axl) 
  (progn (ceva-push-pc cpu (ceva-npc cpu)) (setf (ceva-npc cpu) (logior (logand (ceva-get-ax cpu axl) #xFFFF) (ash (ceva-pcmhi cpu) 16)))))

(defceva calla_1 (:asm ax) 
  (progn (ceva-push-pc cpu (ceva-npc cpu)) (setf (ceva-npc cpu) (logand (ceva-get-ax cpu ax) #x3FFFF))))

(defceva callr (:asm reladdr7 cond) 
  (when (ceva-cond-p cpu cond) (ceva-push-pc cpu (ceva-npc cpu)) (setf (ceva-npc cpu) (logand (+ (ceva-npc cpu) (ceva-sext7-16 reladdr7)) #x3FFFF))))

(defceva ret (:asm cond) 
  (when (ceva-cond-p cpu cond) (setf (ceva-npc cpu) (ceva-pop-pc cpu))))

(defceva reti (:asm cond) 
  (when (ceva-cond-p cpu cond) (setf (ceva-npc cpu) (ceva-pop-pc cpu)) (ceva-set-st0-bit cpu 1 1)))

(defceva retic (:asm cond) 
  (when (ceva-cond-p cpu cond) (setf (ceva-npc cpu) (ceva-pop-pc cpu)) (ceva-set-st0-bit cpu 1 1) (ceva-context-restore cpu)))

(defceva rets (:asm imm8) 
  (progn (setf (ceva-npc cpu) (ceva-pop-pc cpu)) (setf (ceva-sp cpu) (logand (+ (ceva-sp cpu) imm8) #xFFFF))))

(defceva rep (:asm imm8) 
  (setf (ceva-repc cpu) imm8 (ceva-rep cpu) 1))

(defceva rep_1 (:asm register) 
  (setf (ceva-repc cpu) (ceva-read-reg5 cpu register) (ceva-rep cpu) 1))

(defceva rep_r6 (:asm) 
  (setf (ceva-repc cpu) (aref (ceva-r cpu) 6) (ceva-rep cpu) 1))

(defceva dint (:asm) 
  (ceva-set-st0-bit cpu 1 0))

(defceva eint (:asm) 
  (ceva-set-st0-bit cpu 1 1))
