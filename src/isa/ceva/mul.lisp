;;;; mul.lisp - CEVA XpertTeak multiply, MAC, MSU, APP, and MMA instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun ceva-set-px (cpu unit val33)
  (declare (type ceva cpu) (type (unsigned-byte 8) unit) (type (unsigned-byte 64) val33))
  (let ((lo (logand val33 #xFFFFFFFF))
        (pe (logand (ash val33 -32) 1)))
    (if (= unit 0)
        (setf (ceva-p0 cpu) lo (ceva-pe0 cpu) pe)
        (setf (ceva-p1 cpu) lo (ceva-pe1 cpu) pe))))

(defun ceva-do-mul-op (cpu op ax)
  (declare (type ceva cpu) (type (unsigned-byte 8) op ax))
  (unless (or (= op 0) (= op 1))
    (let* ((acc (ceva-get-ax cpu ax))
           (prod (ceva-product-bus40 cpu 0))
           (p (if (or (= op 4) (= op 7)) (ceva-sext32-40 (ash prod -16)) prod))
           (r (ceva-addsub40 cpu acc p 0)))
      (ceva-sat-and-set-ax cpu ax r)))
  (case (logand op 7)
    ((0 2 4) (ceva-do-mul cpu 0 1 1))
    ((1 6 7) (ceva-do-mul cpu 0 1 0))
    (3       (ceva-do-mul cpu 0 0 1))
    (t       (ceva-do-mul cpu 0 0 0))))

(defun ceva-do-mul-y0 (cpu op val16 ax)
  (declare (type ceva cpu) (type (unsigned-byte 8) op ax) (type (unsigned-byte 16) val16))
  (setf (ceva-x0 cpu) val16)
  (ceva-do-mul-op cpu op ax))

(defun ceva-product-sum (cpu base ab sub0 al0 sub1 al1)
  "Sum p0 and p1 into accumulator AB with optional >>16 alignment and negation (teakra ProductSum)."
  (declare (type ceva cpu) (type (unsigned-byte 8) base ab sub0 al0 sub1 al1))
  (let* ((pa0 (ceva-product-bus40 cpu 0))
         (pa (if (/= al0 0) (ceva-sext32-40 (logand (ash pa0 -16) #xFFFFFF)) pa0))
         (pb0 (ceva-product-bus40 cpu 1))
         (pb (if (/= al1 0) (ceva-sext32-40 (logand (ash pb0 -16) #xFFFFFF)) pb0))
         (vc (case base
               (0 0)
               (1 (ceva-get-ab cpu ab))
               (2 (ceva-sext32-40 (ash (ceva-sv cpu) 16)))
               (t (logior (ceva-sext32-40 (ash (ceva-sv cpu) 16)) #x8000))))
         (r1 (ceva-addsub40 cpu vc pa sub0))
         (r2 (ceva-addsub40 cpu r1 pb sub1)))
    (ceva-sat-and-set-ab cpu ab r2)))

(defun ceva-do-mma-noswap (cpu ab x0s y0s x1s y1s base sub0 al0 sub1 al1)
  (ceva-product-sum cpu base ab sub0 al0 sub1 al1)
  (rotatef (ceva-x0 cpu) (ceva-x1 cpu))
  (ceva-do-mul cpu 0 x0s y0s)
  (ceva-do-mul cpu 1 x1s y1s))

(defun ceva-do-mma-arp (cpu ap si sj ab x0s y0s x1s y1s base sub0 al0 sub1 al1)
  (multiple-value-bind (ai aj) (ceva-arp-addr-pair cpu ap si sj)
    (let ((vx0 (ceva-dmem-read cpu ai))
          (vy0 (ceva-dmem-read cpu aj))
          (vy1 (ceva-y0 cpu)))
      (ceva-product-sum cpu base ab sub0 al0 sub1 al1)
      (setf (ceva-x1 cpu) (ceva-x0 cpu)
            (ceva-x0 cpu) vx0
            (ceva-y0 cpu) vy0
            (ceva-y1 cpu) vy1)
      (ceva-do-mul cpu 0 x0s y0s)
      (ceva-do-mul cpu 1 x1s y1s))))

(defceva app (:asm ab) 
  (ceva-product-sum cpu 0 ab 0 0 0 0))

(defceva app_1 (:asm ab) 
  (ceva-product-sum cpu 0 ab 0 0 0 1))

(defceva app_2 (:asm ab) 
  (ceva-product-sum cpu 1 ab 0 0 0 0))

(defceva app_3 (:asm ab) 
  (ceva-product-sum cpu 1 ab 0 0 0 1))

(defceva app_4 (:asm ab) 
  (ceva-product-sum cpu 1 ab 0 1 0 1))

(defceva app_5 (:asm ab) 
  (ceva-product-sum cpu 0 ab 0 0 1 0))

(defceva app_6 (:asm ab) 
  (ceva-product-sum cpu 0 ab 0 0 1 1))

(defceva app_7 (:asm ab) 
  (ceva-product-sum cpu 1 ab 1 0 1 0))

(defceva app_8 (:asm ab) 
  (ceva-product-sum cpu 1 ab 1 0 1 1))

(defceva app_9 (:asm ab) 
  (ceva-product-sum cpu 1 ab 1 1 1 1))

(defceva app_10 (:asm ab) 
  (ceva-product-sum cpu 1 ab 0 0 1 0))

(defceva app_11 (:asm ab) 
  (ceva-product-sum cpu 1 ab 1 0 0 0))

(defceva app_12 (:asm ab) 
  (ceva-product-sum cpu 1 ab 0 0 1 1))

(defceva app_13 (:asm ab) 
  (ceva-product-sum cpu 1 ab 1 0 0 1))

(defceva mul (:asm mul3 rn stepzids word2 ax) 
  (let ((vy (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)))) (setf (ceva-y0 cpu) vy (ceva-x0 cpu) word2) (ceva-do-mul-op cpu mul3 ax)))

(defceva mul_y0 (:asm mul3 rn stepzids ax) 
  (ceva-do-mul-y0 cpu mul3 (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)) ax))

(defceva mul_y0_1 (:asm mul3 register ax) 
  (ceva-do-mul-y0 cpu mul3 (ceva-read-reg5 cpu register) ax))

(defceva mul_1 (:asm mul3 r45 stepzids r0123 stepzids1 ax) 
  (let ((vy (ceva-dmem-read cpu (ceva-rn-step cpu (+ 4 r45) stepzids))) (vx (ceva-dmem-read cpu (ceva-rn-step cpu r0123 stepzids1)))) (setf (ceva-y0 cpu) vy (ceva-x0 cpu) vx) (ceva-do-mul-op cpu mul3 ax)))

(defceva mul_y0_r6 (:asm mul3 ax) 
  (ceva-do-mul-y0 cpu mul3 (aref (ceva-r cpu) 6) ax))

(defceva mul_y0_2 (:asm mul2 memimm8 ax) 
  (ceva-do-mul-y0 cpu mul2 (ceva-read-memimm8 cpu memimm8) ax))

(defceva mpyi (:asm imm8s) 
  (progn (setf (ceva-x0 cpu) (ceva-sext8-16 imm8s)) (ceva-do-mul cpu 0 1 1)))

(defceva msu (:asm r45 stepzids r0123 stepzids1 ax) 
  (let ((vy (ceva-dmem-read cpu (ceva-rn-step cpu (+ 4 r45) stepzids))) (vx (ceva-dmem-read cpu (ceva-rn-step cpu r0123 stepzids1)))) (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 0) 1)) (setf (ceva-y0 cpu) vy (ceva-x0 cpu) vx) (ceva-do-mul cpu 0 1 1)))

(defceva msu_1 (:asm rn stepzids word2 ax) 
  (let ((vy (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)))) (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 0) 1)) (setf (ceva-y0 cpu) vy (ceva-x0 cpu) word2) (ceva-do-mul cpu 0 1 1)))

(defceva msusu (:asm arrn2 arstep2 ax) 
  (let ((v (ceva-dmem-read cpu (ceva-arrn-addr cpu arrn2 arstep2)))) (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 0) 1)) (setf (ceva-y0 cpu) v) (ceva-do-mul cpu 0 1 0)))

(defceva mac_x1to0 (:asm ax) 
  (progn (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 0) 0)) (setf (ceva-x0 cpu) (ceva-x1 cpu)) (ceva-do-mul cpu 0 1 1)))

(defceva mac1 (:asm arprn1 arpstep11 arpstep1 ax) 
  (multiple-value-bind (ai aj) (ceva-arp-addr-pair cpu arprn1 arpstep11 arpstep1) (let ((vx (ceva-dmem-read cpu ai)) (vy (ceva-dmem-read cpu aj))) (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 1) 0)) (setf (ceva-x1 cpu) vx (ceva-y1 cpu) vy) (ceva-do-mul cpu 1 1 1))))

(defceva pacr1 (:asm ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-product-bus40 cpu 1) #x8000 0)))

(defceva clrp0 (:asm) 
  (setf (ceva-p0 cpu) 0 (ceva-pe0 cpu) 0))

(defceva clrp1 (:asm) 
  (setf (ceva-p1 cpu) 0 (ceva-pe1 cpu) 0))

(defceva clrp (:asm) 
  (setf (ceva-p0 cpu) 0 (ceva-pe0 cpu) 0 (ceva-p1 cpu) 0 (ceva-pe1 cpu) 0))

(defceva mma (:asm ax) 
  (ceva-do-mma-noswap cpu (+ 2 ax) 1 1 1 1 0 0 0 1 0))

(defceva mma_1 (:asm bx) 
  (ceva-do-mma-noswap cpu bx 1 1 1 1 0 0 0 1 0))

(defceva mma_2 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 0 0 0 0 0))

(defceva mma_3 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 0 0 0 0))

(defceva mma_4 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 0 0 0 1))

(defceva mma_5 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 1 0 1 0))

(defceva mma_6 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 1 0 1 1))

(defceva mma_7 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 0 1 0 1))

(defceva mma_8 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 1 1 0 0 1 0))

(defceva mma_9 (:asm ax) 
  (ceva-do-mma-noswap cpu (+ 2 ax) 1 1 1 0 0 0 0 1 0))

(defceva mma_10 (:asm bx) 
  (ceva-do-mma-noswap cpu bx 1 1 1 0 0 0 0 1 0))

(defceva mma_11 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 0 0 0 0 0))

(defceva mma_12 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 0 0 0 0))

(defceva mma_13 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 0 0 0 1))

(defceva mma_14 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 1 0 1 0))

(defceva mma_15 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 1 0 1 1))

(defceva mma_16 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 0 1 0 1))

(defceva mma_17 (:asm ab) 
  (ceva-do-mma-noswap cpu ab 1 1 1 0 1 0 0 1 0))

(defceva mma_18 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 0 1 1 1 0 1 1))

(defceva mma_19 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 1 0 1 1 0 1 1))

(defceva mma_20 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 0 1 1 1 1 1 1))

(defceva mma_21 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 1 0 1 1 1 1 1))

(defceva mma_22 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 0 1 1 0 0 0 1))

(defceva mma_23 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 1 0 1 0 0 0 1))

(defceva mma_24 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 0 1 1 0 1 0 1))

(defceva mma_25 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 0 1 1 0 1 0 1 0 1))

(defceva mma_26 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 0 1 1 1 0 1 0))

(defceva mma_27 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 0 1 1 0 1 0))

(defceva mma_28 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 0 1 1 1 0 1 1))

(defceva mma_29 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 0 1 1 0 1 1))

(defceva mma_30 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 0 1 1 0 0 0 0))

(defceva mma_31 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 0 1 0 0 0 0))

(defceva mma_32 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 0 1 1 0 0 0 1))

(defceva mma_33 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 0 1 0 0 0 1))

(defceva mma_34 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 0 1 0 0 0 1))

(defceva mma_35 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 0 1 0 0 0 1))

(defceva mma_36 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 0 1 0 0 0 1))

(defceva mma_37 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 0))

(defceva mma_38 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 0))

(defceva mma_39 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 0))

(defceva mma_40 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 1))

(defceva mma_41 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 1))

(defceva mma_42 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 1 0 0 0 1))

(defceva mma_43 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 1 0 0 1 0))

(defceva mma_44 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 1 0 0 1 1))

(defceva mma_45 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 0 0 0 0 0))

(defceva mma_46 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 0 0 0 0 1))

(defceva mma_47 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 1 0 0 0 1))

(defceva mma_48 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 1 1 0 1 1))

(defceva mma_49 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 0 0 0 1 0))

(defceva mma_50 (:asm arprn1 arpstep11 arpstep1 ab) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 ab 1 1 1 1 0 0 0 1 1))

(defceva mma_51 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 2 0 0 0 0))

(defceva mma_52 (:asm arprn1 arpstep11 arpstep1 ax) 
  (ceva-do-mma-arp cpu arprn1 arpstep11 arpstep1 (+ 2 ax) 1 1 1 1 3 0 0 0 0))

(defceva mma_53 (:asm arprn2 arpstep21 arpstep2 ab) 
  (ceva-do-mma-arp cpu arprn2 arpstep21 arpstep2 ab 1 1 1 1 1 0 0 0 0))

(defceva mma_54 (:asm arprn2 arpstep21 arpstep2 ab) 
  (ceva-do-mma-arp cpu arprn2 arpstep21 arpstep2 ab 1 1 1 1 1 1 0 1 0))
