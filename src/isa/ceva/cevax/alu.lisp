;;;; src/isa/ceva/cevax/alu.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun cevax-vu-reg-get (cpu reg)
  "Read 32-bit VU scalar/control register REG (0..31)."
  (declare (type cevax cpu) (type (unsigned-byte 32) reg))
  (let ((r (logand reg #x1F)))
    (cond ((< r 8) (aref (cevax-r cpu) r))
          ((< r 16) (aref (cevax-g cpu) (- r 8)))
          ((< r 20) (aref (cevax-modu cpu) (- r 16)))
          ((= r 22) (cevax-mod4 cpu))
          ((= r 23) (cevax-mod3 cpu))
          ((< r 28) (aref (cevax-s cpu) (- r 24)))
          ((= r 28) (cevax-mod0 cpu))
          ((= r 29) (cevax-mod1 cpu))
          ((= r 30) (cevax-mod2 cpu))
          ((= r 31) (cevax-sp cpu))
          (t 0))))

(defun cevax-vu-reg-set (cpu reg val)
  "Write 32-bit VU scalar/control register REG (0..31)."
  (declare (type cevax cpu) (type (unsigned-byte 32) reg val))
  (let ((r (logand reg #x1F))
        (w (logand val #xFFFFFFFF)))
    (cond ((< r 8) (setf (aref (cevax-r cpu) r) w))
          ((< r 16) (setf (aref (cevax-g cpu) (- r 8)) w))
          ((< r 20) (setf (aref (cevax-modu cpu) (- r 16)) w))
          ((= r 22) (setf (cevax-mod4 cpu) w))
          ((= r 23) (setf (cevax-mod3 cpu) w))
          ((< r 28) (setf (aref (cevax-s cpu) (- r 24)) w))
          ((= r 28) (setf (cevax-mod0 cpu) w))
          ((= r 29) (setf (cevax-mod1 cpu) w))
          ((= r 30) (setf (cevax-mod2 cpu) w))
          ((= r 31) (setf (cevax-sp cpu) w)))
    0))

(defun cevax-store-pred-set (cpu spred bit)
  "Write store/compare predicate SPRED (0..3 prs0..3, 4..6 prg0..2)."
  (declare (type cevax cpu) (type (unsigned-byte 32) spred bit))
  (cond ((< spred 4) (cevax-pred-set cpu (+ #x10 spred) bit))
        ((< spred 7) (cevax-pred-set cpu (+ #x14 (- spred 4)) bit)))
  0)

;;; ---- 1-cell scalar / accumulator ALU & move ----

(defcevax sc_adds_1 "0000 0 imm:3 0 d:3 0 a:3"
  (:doc "SC.adds rA,#imm3,rD")
  (setf (aref (cevax-r cpu) d)
        (wrap 32 (+ (aref (cevax-r cpu) a) imm))))

(defcevax sc_cmpzs_1 "0000 1001 neq:1 p:3 0 a:3"
  (:doc "SC.cmpzs{eq|neq} rA,pred")
  (let* ((val (aref (cevax-r cpu) a))
         (hit (if (= neq 1) (/= val 0) (= val 0))))
    (cevax-store-pred-set cpu p (if hit 1 0))))

(defcevax sc_mov_rg "0000 1110 gd:1 d:3 gs:1 a:3"
  (:doc "SC.mov rA/gA,rD/gD")
  (let ((src (if (= gs 1) (aref (cevax-g cpu) a) (aref (cevax-r cpu) a))))
    (if (= gd 1)
        (setf (aref (cevax-g cpu) d) src)
        (setf (aref (cevax-r cpu) d) src))))

(defcevax sc_mov_arg "0000 1111 gd:1 d:3 a:4"
  (:doc "SC.mov aA,rD/gD")
  (let ((val (cevax-a-store32 cpu a)))
    (if (= gd 1)
        (setf (aref (cevax-g cpu) d) val)
        (setf (aref (cevax-r cpu) d) val))))

(defcevax s_mov_aa "0001 0011 d:4 s:4"
  (:doc "S.mov aS,aD")
  (cevax-a-set cpu d (cevax-a-get cpu s)))

(defcevax s_and_aa "0001 0111 d:4 s:4"
  (:doc "S.and aS,aD")
  (cevax-a-set cpu d (logand (cevax-a-get cpu s) (cevax-a-get cpu d))))

(defcevax s_or_aa "0001 1001 d:4 s:4"
  (:doc "S.or aS,aD")
  (cevax-a-set cpu d (logior (cevax-a-get cpu s) (cevax-a-get cpu d))))

(defcevax s_shift_ar_1 "0001 1010 imm:4 a:4"
  (:doc "S.shift{dw,ar} aA,#imm4,aA")
  (let ((sh (sext 4 imm))
        (x (sext 32 (logand (cevax-a-get cpu a) #xFFFFFFFF))))
    (cevax-a-set cpu a (wrap 40 (ash x sh)))))

(defcevax s_shift_lg_1 "0001 1011 imm:4 a:4"
  (:doc "S.shift{dw,lg} aA,#imm4,aA")
  (let ((sh (sext 4 imm))
        (x (logand (cevax-a-get cpu a) #xFFFFFFFF)))
    (cevax-a-set cpu a (wrap 40 (if (>= sh 0)
                                   (logand (ash x sh) #xFFFFFFFF)
                                   (ash x sh))))))

(defcevax s_xor_aa "0001 1110 d:4 s:4"
  (:doc "S.xor aS,aD")
  (cevax-a-set cpu d (logxor (cevax-a-get cpu s) (cevax-a-get cpu d))))

;;; ---- 2-cell M0/M1/S/SC ALU & control moves ----

(defcevax m0_mac "1-00 1001 1100 1100"
  (:doc "M0.mac aNh/l,aNh/l,aD")
  (let* ((c1 (cevax-next-word cpu))
         (ai (ldb (byte 4 0) c1))
         (bi (ldb (byte 4 4) c1))
         (di (ldb (byte 4 8) c1))
         (aw (if (logbitp 14 c1)
                 (ldb (byte 16 0) (cevax-a-get cpu ai))
                 (ldb (byte 16 16) (cevax-a-get cpu ai))))
         (bw (if (logbitp 15 c1)
                 (ldb (byte 16 0) (cevax-a-get cpu bi))
                 (ldb (byte 16 16) (cevax-a-get cpu bi))))
         (prod (* (sext 16 aw) (sext 16 bw))))
    (cevax-a-set cpu di (wrap 40 (+ (sext 40 (cevax-a-get cpu di)) prod)))))

(defcevax m0_mpy "1-00 1001 1101 1000"
  (:doc "M0.mpy aNh/l,aNh/l,aD")
  (let* ((c1 (cevax-next-word cpu))
         (ai (ldb (byte 4 0) c1))
         (bi (ldb (byte 4 4) c1))
         (di (ldb (byte 4 8) c1))
         (aw (if (logbitp 14 c1)
                 (ldb (byte 16 0) (cevax-a-get cpu ai))
                 (ldb (byte 16 16) (cevax-a-get cpu ai))))
         (bw (if (logbitp 15 c1)
                 (ldb (byte 16 0) (cevax-a-get cpu bi))
                 (ldb (byte 16 16) (cevax-a-get cpu bi)))))
    (cevax-a-set cpu di (wrap 40 (* (sext 16 aw) (sext 16 bw))))))

(defcevax m0_mpy2b "1-00 1001 1110 0100"
  (:doc "M0.mpy{2b} aNh/l,aNh/l,aD")
  (let* ((c1 (cevax-next-word cpu))
         (ai (ldb (byte 4 0) c1))
         (bi (ldb (byte 4 4) c1))
         (di (ldb (byte 4 8) c1))
         (aw (if (logbitp 14 c1)
                 (ldb (byte 16 0) (cevax-a-get cpu ai))
                 (ldb (byte 16 16) (cevax-a-get cpu ai))))
         (bw (if (logbitp 15 c1)
                 (ldb (byte 16 0) (cevax-a-get cpu bi))
                 (ldb (byte 16 16) (cevax-a-get cpu bi)))))
    (cevax-a-set cpu di (wrap 40 (* 2 (* (sext 16 aw) (sext 16 bw)))))))

(defcevax m_addsub "1-00 10-1 1110 0110"
  (:doc "M0/M1.add/sub aA,aB,aD")
  (let* ((c1 (cevax-next-word cpu))
         (ai (ldb (byte 4 0) c1))
         (bi (ldb (byte 4 4) c1))
         (di (ldb (byte 4 8) c1))
         (av (sext 32 (logand (cevax-a-get cpu ai) #xFFFFFFFF)))
         (bv (sext 32 (logand (cevax-a-get cpu bi) #xFFFFFFFF))))
    (cevax-a-set cpu di (wrap 40 (if (logbitp 14 c1) (+ av bv) (- av bv))))))

(defcevax m0_addsub_i "1-00 1001 1110 100 addp:1"
  (:doc "M0.add/sub aA,#imm8,aD")
  (let* ((c1 (cevax-next-word cpu))
         (ai (ldb (byte 4 0) c1))
         (di (ldb (byte 4 8) c1))
         (imm8 (logior (ldb (byte 4 4) c1) (ash (ldb (byte 4 12) c1) 4)))
         (av (sext 32 (logand (cevax-a-get cpu ai) #xFFFFFFFF))))
    (cevax-a-set cpu di (wrap 40 (if (= addp 1) (+ av imm8) (- av imm8))))))

(defcevax m0_abs_neg "1-00 1001 1110 1010"
  (:doc "M0.abs/neg aA,aD")
  (let* ((c1 (cevax-next-word cpu))
         (kind (ldb (byte 4 12) c1))
         (ai (ldb (byte 4 4) c1))
         (di (ldb (byte 4 8) c1))
         (av (sext 32 (logand (cevax-a-get cpu ai) #xFFFFFFFF))))
    (cevax-a-set cpu di (wrap 40 (if (= kind #xC) (abs av) (- av))))))

(defcevax s_cmp_eq0 "1-00 1101 1100 0110"
  (:doc "S.cmp{eq} aA,#0,prP")
  (let* ((c1 (cevax-next-word cpu))
         (ai (ldb (byte 4 0) c1))
         (pi (ldb (byte 2 8) c1)))
    (cevax-pred-set cpu pi (if (= (logand (cevax-a-get cpu ai) #xFFFFFFFF) 0) 1 0))))

(defcevax s_shift_2 "1-00 1101 1100 1110"
  (:doc "S.shift{dw,ar|lg} aA,#imm7,aD")
  (let* ((c1 (cevax-next-word cpu))
         (ai (ldb (byte 4 0) c1))
         (di (ldb (byte 4 8) c1))
         (imm7 (logior (ldb (byte 4 4) c1) (ash (ldb (byte 3 12) c1) 4)))
         (sh (sext 7 imm7))
         (raw (logand (cevax-a-get cpu ai) #xFFFFFFFF)))
    (cevax-a-set cpu di
                 (wrap 40 (cond ((logbitp 15 c1)
                                 (if (>= sh 0) (logand (ash raw sh) #xFFFFFFFF) (ash raw sh)))
                                (t (ash (sext 32 raw) sh)))))))

(defcevax s_mov_modg "1-00 1101 1110 0010"
  (:doc "S.mov #imm16,modg")
  (setf (cevax-modg cpu) (cevax-next-word cpu)))

(defcevax sc_adds_2 "1-11 0011 1001 0000"
  (:doc "SC.adds rA,#imm6,rD (2-cell)")
  (let* ((c1 (cevax-next-word cpu))
         (ai (ldb (byte 3 0) c1))
         (di (ldb (byte 3 5) c1))
         (imm6 (ldb (byte 6 10) c1)))
    (setf (aref (cevax-r cpu) di)
          (wrap 32 (+ (aref (cevax-r cpu) ai) imm6)))))

(defcevax sc_mov12 "1-11 0011 1011 010 b11:1"
  (:doc "SC.mov{12} #imm12,vu_reg")
  (let* ((c1 (cevax-next-word cpu))
         (reg (ldb (byte 5 0) c1))
         (val (logior (ldb (byte 11 5) c1) (ash b11 11))))
    (cevax-vu-reg-set cpu reg val)))

(defcevax sc_tsts "1-11 0011 1101 0100"
  (:doc "SC.tsts{bit} r/g,#bit,prs0")
  (let* ((c1 (cevax-next-word cpu))
         (reg (ldb (byte 4 0) c1))
         (bit (ldb (byte 5 4) c1))
         (val (cevax-vu-reg-get cpu reg)))
    (cevax-pred-set cpu #x10 (if (logbitp bit val) 1 0))))

(defcevax sc_mov_acc_vu "1-11 0011 1101 1000"
  (:doc "SC.mov aA,vu_reg (2-cell)")
  (let* ((c1 (cevax-next-word cpu))
         (reg (ldb (byte 5 0) c1))
         (ai (ldb (byte 4 5) c1)))
    (cevax-vu-reg-set cpu reg (cevax-a-store32 cpu ai))))

(defcevax sc_lbf "1-11 0011 1110 0000"
  (:doc "SC.lbf #imm8,stride0/stride1/vux")
  (let* ((c1 (cevax-next-word cpu))
         (val (ldb (byte 8 4) c1))
         (fld (logand c1 #xF)))
    (cond ((= fld 8) (setf (cevax-stride0 cpu) val))
          ((= fld #xA) (setf (cevax-stride1 cpu) val))
          ((= fld #xC) (setf (cevax-vux cpu) val)))))

(defcevax sc_mov_modp_r "1-11 0011 1110 1100"
  (:doc "SC.mov modp/modpb,rD")
  (let ((c1 (cevax-next-word cpu)))
    (cond ((= c1 #x000D) (setf (aref (cevax-r cpu) 0) (cevax-modp cpu)))
          ((= c1 #x0031) (setf (aref (cevax-r cpu) 1) (cevax-modpb cpu))))))
