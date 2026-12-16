;;;; src/isa/ceva/cevax/mem.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun cevax-cpm-write (cpu addr val)
  "Write CPM DMA/control register at ADDR (0x08/0x0C/0x10 PDMA, 0x1C/0x20/0x24 DDMA)."
  (declare (type cevax cpu) (type (unsigned-byte 32) addr val))
  (cond ((= addr #x08) (setf (cevax-pdma-ext cpu) val))
        ((= addr #x0C) (setf (cevax-pdma-int cpu) val))
        ((= addr #x10)
         (let ((n (logand val #xFFFF))
               (ea (cevax-pdma-ext cpu))
               (ia (cevax-pdma-int cpu)))
           (dotimes (i n)
             (mem-write 8 (+ ia i) (mem-read 8 (+ ea i))))
           (setf (cevax-pdma-ctrl cpu) (logand val (lognot (ash 1 29))))))
        ((= addr #x1C) (setf (cevax-ddma-ext cpu) val))
        ((= addr #x20) (setf (cevax-ddma-int cpu) val))
        ((= addr #x24)
         (let ((n (logand val #xFFFF))
               (ea (cevax-ddma-ext cpu))
               (ia (cevax-ddma-int cpu))
               (dmem (cevax-dmem cpu)))
           (if (logbitp 30 val)
               (dotimes (i n)
                 (mem-write 8 (+ ea i) (aref dmem (logand (+ ia i) #x7FFFF))))
               (dotimes (i n)
                 (setf (aref dmem (logand (+ ia i) #x7FFFF)) (mem-read 8 (+ ea i)))))
           (setf (cevax-ddma-ctrl cpu) (logand val (lognot (ash 1 29)))))))
  0)

(defun cevax-cpm-read (cpu addr)
  "Read CPM DMA/control register at ADDR (bit 29 busy clear)."
  (declare (type cevax cpu) (type (unsigned-byte 32) addr))
  (logand (cond ((= addr #x08) (cevax-pdma-ext cpu))
                ((= addr #x0C) (cevax-pdma-int cpu))
                ((= addr #x10) (cevax-pdma-ctrl cpu))
                ((= addr #x1C) (cevax-ddma-ext cpu))
                ((= addr #x20) (cevax-ddma-int cpu))
                ((= addr #x24) (cevax-ddma-ctrl cpu))
                (t 0))
          (lognot (ash 1 29))))

;;; ---- Scalar load / store / stack ----

(defcevax ls0_ld_1 "0100 001 d3:1 0 inc:1 p:3 d20:3"
  (:doc "LS0.ld{dw} (rP)[+],aD (1-cell)")
  (let* ((d (logior d20 (ash d3 3)))
         (ea (aref (cevax-r cpu) p))
         (val (sext 32 (mem 32 ea))))
    (cevax-a-set cpu d (wrap 40 val))
    (when (= inc 1)
      (setf (aref (cevax-r cpu) p) (wrap 32 (+ ea 4))))))

(defcevax ls0_st_1 "0100 100 s3:1 0 inc:1 p:3 s20:3"
  (:doc "LS0.st{dw} aS,(rP)[+] (1-cell)")
  (let* ((s (logior s20 (ash s3 3)))
         (ea (aref (cevax-r cpu) p))
         (val (cevax-a-store32 cpu s)))
    (mem-write 32 ea val :little)
    (when (= inc 1)
      (setf (aref (cevax-r cpu) p) (wrap 32 (+ ea 4))))))

(defcevax ls0_st_rg_1 "0101 111 gs:1 0 inc:1 p:3 s:3"
  (:doc "LS0.st{dw} rS/gS,(rP)[+] (1-cell)")
  (let* ((ea (aref (cevax-r cpu) p))
         (val (if (= gs 1) (aref (cevax-g cpu) s) (aref (cevax-r cpu) s))))
    (mem-write 32 ea val :little)
    (when (= inc 1)
      (setf (aref (cevax-r cpu) p) (wrap 32 (+ ea 4))))))

(defcevax ls0_pop_lr "0101 1100 0001 0000"
  (:doc "LS0.pop lr")
  (let ((sp (cevax-sp cpu)))
    (setf (cevax-lr cpu) (mem 32 sp)
          (cevax-sp cpu) (wrap 32 (+ sp 4)))))

(defcevax ls0_push_lr "0101 1100 1001 0000"
  (:doc "LS0.push lr")
  (let ((sp (wrap 32 (- (cevax-sp cpu) 4))))
    (setf (cevax-sp cpu) sp)
    (mem-write 32 sp (cevax-lr cpu) :little)))

(defcevax ls0_ld_2 "1-00 0111 0010 0000"
  (:doc "LS0.ld{dw[,u]} (rP)[+],dst (2-cell)")
  (let* ((c1 (cevax-next-word cpu))
         (u (logbitp 15 c1))
         (d (ldb (byte 5 9) c1))
         (inc (logbitp 6 c1))
         (p (ldb (byte 3 3) c1))
         (ea (aref (cevax-r cpu) p))
         (raw (mem 32 ea))
         (val (if u raw (wrap 40 (sext 32 raw)))))
    (if (< d 16)
        (cevax-a-set cpu d val)
        (cevax-vu-reg-set cpu (- d 16) raw))
    (when inc
      (setf (aref (cevax-r cpu) p) (wrap 32 (+ ea 4))))))

(defcevax ls0_st_2 "1-00 0 pred:3 0011 1000"
  (:doc "LS0.st{dw} src,(rP)[+][,?pred] (2-cell)")
  (let* ((c1 (cevax-next-word cpu))
         (inc (logbitp 6 c1))
         (p (ldb (byte 3 3) c1))
         (ea (aref (cevax-r cpu) p)))
    (when (= (cevax-store-pred-p cpu pred) 1)
      (let* ((kind (ldb (byte 4 12) c1))
             (val (cond ((= kind #x0) (cevax-a-store32 cpu (ldb (byte 4 9) c1)))
                        ((= kind #x8) (aref (cevax-r cpu) (ldb (byte 3 9) c1)))
                        ((= kind #x9) (aref (cevax-g cpu) (ldb (byte 3 9) c1)))
                        (t 0))))
        (mem-write 32 ea val :little)
        (when inc
          (setf (aref (cevax-r cpu) p) (wrap 32 (+ ea 4))))))))

(defcevax sc_in_cpm "1-11 0011 1011 1000"
  (:doc "SC.in{dw,cpm} (rP),reg")
  (let* ((c1 (cevax-next-word cpu))
         (p (ldb (byte 3 5) c1))
         (reg (logior (if (logbitp 8 c1) 8 0) (logand c1 7)))
         (val (cevax-cpm-read cpu (aref (cevax-r cpu) p))))
    (cevax-vu-reg-set cpu reg val)))

(defcevax sc_out_cpm "1-11 0011 1011 1001"
  (:doc "SC.out{dw,cpm} reg,(rP)")
  (let* ((c1 (cevax-next-word cpu))
         (p (ldb (byte 3 5) c1))
         (reg (ldb (byte 5 0) c1)))
    (cevax-cpm-write cpu (aref (cevax-r cpu) p) (cevax-vu-reg-get cpu reg))))
