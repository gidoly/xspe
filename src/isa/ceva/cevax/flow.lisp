;;;; src/isa/ceva/cevax/flow.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defcevax sq_halt "0011 0000 0000 0111"
  (:doc "halt")
  (setf (cevax-stop cpu) 1))

(defcevax sq_ret "0011 1100 0001 1111"
  (:doc "SQ.ret")
  (setf (cevax-npc cpu) (cevax-lr cpu)))

(defcevax sq_trap3 "0011 1100 1000 0011"
  (:doc "SQ.trap3")
  (setf (cevax-exc cpu) 3
        (cevax-stop cpu) 3))

(defcevax sq_modlci "0011 1100 1000 0100"
  (:doc "SQ.modlci lci0<<1+1")
  (setf (cevax-lci0 cpu) (logand (+ (ash (cevax-lci0 cpu) 1) 1) #xFFFF)))

(defcevax sq_nop "0011 1100 1010 0000"
  (:doc "nop")
  0)

(defcevax sq_brr_short "1-01 1010 10 tflag:1 00000"
  (:doc "SQ.brr{nt|t} disp[,?pred] (2-cell)")
  (let* ((c1 (cevax-next-word cpu))
         (disp (ash (ldb (byte 9 7) c1) 1))
         (pred (logand c1 #x1F))
         (taken-p (= (cevax-pred-get cpu pred) 1)))
    (when (if (= tflag 1) taken-p taken-p)
      (setf (cevax-npc cpu) (logand (+ (- (cevax-npc cpu) 4) disp) #x3FFFF)))))

(defcevax sq_callr_short "1-01 1010 1110 0000"
  (:doc "SQ.callr{t} disp (2-cell)")
  (let* ((c1 (cevax-next-word cpu))
         (disp (ash (ldb (byte 9 7) c1) 1)))
    (setf (cevax-lr cpu) (cevax-npc cpu)
          (cevax-npc cpu) (logand (+ (- (cevax-npc cpu) 4) disp) #x3FFFF))))

(defcevax sq_bkrep "1-01 1100 0100 0 dhi:3"
  (:doc "SQ.bkrep lci0,end (runs lci0 + 1 passes)")
  (let* ((c1 (cevax-next-word cpu))
         (dlo (ldb (byte 9 7) c1))
         (disp (ash (logior dlo (ash dhi 9)) 1))
         (pc0 (wrap 32 (- (cevax-npc cpu) 4))))
    (setf (cevax-bkrep-active cpu) 1
          (cevax-bkrep-start cpu) (cevax-npc cpu)
          (cevax-bkrep-end cpu) (logand (+ pc0 disp) #x3FFFF)
          (cevax-bkrep-cnt cpu) (logand (cevax-lci0 cpu) #xFFFF))))

(defcevax sq_dint_eint "1-01 1100 1000 0000"
  (:doc "SQ.dint / SQ.eint")
  (let ((c1 (cevax-next-word cpu)))
    (setf (cevax-ien cpu) (logand c1 1))))

(defcevax sq_rst_set_irq "1-01 1110 0000 0000"
  (:doc "SQ.rst #imm,ipendt / SQ.set #imm,imask")
  (let* ((c1 (cevax-next-word cpu))
         (imm (logand c1 #xFF))
         (op (ldb (byte 8 8) c1)))
    (cond ((= op #x61)
           (setf (cevax-ipendt cpu) (logand (cevax-ipendt cpu) (lognot imm))))
          ((= op #x08)
           (setf (cevax-imask cpu) (logior (cevax-imask cpu) imm))))))

(defcevax sq_mov_lci0 "1-01 1110 1000 0000"
  (:doc "SQ.mov aN,lci0")
  (let* ((c1 (cevax-next-word cpu))
         (ai (ldb (byte 4 10) c1)))
    (setf (cevax-lci0 cpu) (cevax-a-store32 cpu ai))))

(defcevax op_f8xx "1111 1000 ext:8"
  (:doc "4-cell F8xx prefix: 32-bit SC.mov/S.mov/SQ.br/SQ.call/SQ.brr{ext}")
  (let* ((hi (cevax-next-word cpu))
         (op (cevax-next-word cpu))
         (lo (cevax-next-word cpu))
         (op-b (logand op #xBFFF)))
    (cond
      ((= (logand op-b #xFFFE) #xB3B4)
       (let ((val (logior (ash (logand ext #xF) 28)
                          (ash hi 12)
                          (if (= op-b #xB3B5) #x800 0)
                          (ldb (byte 11 5) lo)))
             (reg (logand lo #x1F)))
         (cevax-vu-reg-set cpu reg val)))
      ((= (logand op-b #xFFFE) #x8DEC)
       (let* ((val (logior (ash (logand ext #x1F) 27)
                           (ash hi 11)
                           (ash (logand op-b 1) 10)
                           (ash (ldb (byte 2 14) lo) 8)
                           (logand lo #xFF)))
              (n (ldb (byte 4 8) lo))
              (u (logbitp 13 lo)))
         (cevax-a-set cpu n (wrap 40 (if u val (sext 32 val))))))
      ((= (logand op-b #xFFC0) #x9B00)
       (let ((addr (logior (ash hi 15)
                           (ash (logand op-b #x1F) 10)
                           (ash (ldb (byte 9 7) lo) 1)))
             (pred (logand lo #x1F)))
         (when (= (cevax-pred-get cpu pred) 1)
           (setf (cevax-npc cpu) (logand addr #x3FFFF)))))
      ((= (logand op-b #xFFE0) #x9B60)
       (let ((addr (logior (ash hi 15)
                           (ash (logand op-b #x1F) 10)
                           (ash (ldb (byte 9 7) lo) 1))))
         (setf (cevax-lr cpu) (cevax-npc cpu)
               (cevax-npc cpu) (logand addr #x3FFFF))))
      ((= (logand op-b #xFF80) #x9A80)
       (let* ((ext24 (logior (ash ext 16) hi))
              (lo14 (logior (ash (logand op-b #x1F) 9) (ldb (byte 9 7) lo)))
              (disp38 (sext 38 (logior (ash ext24 14) lo14)))
              (sub (ldb (byte 2 5) op-b))
              (pred (logand lo #x1F))
              (base (- (cevax-npc cpu) 8))
              (tgt (logand (+ base (* disp38 2)) #x3FFFF)))
         (if (= sub 3)
             (setf (cevax-lr cpu) (cevax-npc cpu)
                   (cevax-npc cpu) tgt)
             (when (= (cevax-pred-get cpu pred) 1)
               (setf (cevax-npc cpu) tgt))))))))
