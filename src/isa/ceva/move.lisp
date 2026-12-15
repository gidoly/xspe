;;;; move.lisp - CEVA XpertTeak register/memory moves, push/pop, swap, and bank switching.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defun ceva-read-rnold (cpu idx)
  (declare (type ceva cpu) (type (unsigned-byte 8) idx))
  (let ((i (logand idx 7)))
    (cond ((< i 6) (aref (ceva-r cpu) i))
          ((= i 6) (aref (ceva-r cpu) 7))
          (t (ceva-y0 cpu)))))

(defun ceva-write-rnold (cpu idx val)
  (declare (type ceva cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 16) val))
  (let ((i (logand idx 7)))
    (cond ((< i 6) (setf (aref (ceva-r cpu) i) val))
          ((= i 6) (setf (aref (ceva-r cpu) 7) val))
          (t (setf (ceva-y0 cpu) val)))))

(defun ceva-do-banke (cpu flags)
  (declare (type ceva cpu) (type (unsigned-byte 8) flags))
  (when (/= (logand flags 1) 0)
    (rotatef (ceva-cfgi cpu) (ceva-cfgib cpu))
    (when (/= (logand (ash (ceva-mod1 cpu) -12) 1) 0)
      (rotatef (ceva-stepi0 cpu) (ceva-stepi0b cpu))))
  (when (/= (logand flags 2) 0) (rotatef (aref (ceva-r cpu) 4) (ceva-r4b cpu)))
  (when (/= (logand flags 4) 0) (rotatef (aref (ceva-r cpu) 1) (ceva-r1b cpu)))
  (when (/= (logand flags 8) 0) (rotatef (aref (ceva-r cpu) 0) (ceva-r0b cpu)))
  (when (/= (logand flags 16) 0) (rotatef (aref (ceva-r cpu) 7) (ceva-r7b cpu)))
  (when (/= (logand flags 32) 0)
    (rotatef (ceva-cfgj cpu) (ceva-cfgjb cpu))
    (when (/= (logand (ash (ceva-mod1 cpu) -12) 1) 0)
      (rotatef (ceva-stepj0 cpu) (ceva-stepj0b cpu)))))

(defun ceva-do-bankr-all (cpu)
  (declare (type ceva cpu))
  (dotimes (i 2) (rotatef (aref (ceva-ar cpu) i) (aref (ceva-arb cpu) i)))
  (dotimes (i 4) (rotatef (aref (ceva-arp cpu) i) (aref (ceva-arpb cpu) i))))

(defun ceva-do-swap (cpu st)
  (declare (type ceva cpu) (type (unsigned-byte 8) st))
  (let ((a0 (ceva-a0 cpu)) (a1 (ceva-a1 cpu))
        (b0 (ceva-b0 cpu)) (b1 (ceva-b1 cpu)))
    (case (logand st #xF)
      (0 (ceva-sat-and-set-ab cpu 2 b0) (ceva-sat-and-set-ab cpu 0 a0))
      (1 (ceva-sat-and-set-ab cpu 2 b1) (ceva-sat-and-set-ab cpu 1 a0))
      (2 (ceva-sat-and-set-ab cpu 3 b0) (ceva-sat-and-set-ab cpu 0 a1))
      (3 (ceva-sat-and-set-ab cpu 3 b1) (ceva-sat-and-set-ab cpu 1 a1))
      (4 (ceva-sat-and-set-ab cpu 2 b0) (ceva-sat-and-set-ab cpu 0 a0)
         (ceva-sat-and-set-ab cpu 3 b1) (ceva-sat-and-set-ab cpu 1 a1))
      (5 (ceva-sat-and-set-ab cpu 2 b1) (ceva-sat-and-set-ab cpu 1 a0)
         (ceva-sat-and-set-ab cpu 3 b0) (ceva-sat-and-set-ab cpu 0 a1))
      (t 0))))

(defun ceva-context-store (cpu)
  (declare (type ceva cpu))
  (setf (ceva-st0s cpu) (ceva-st0 cpu)
        (ceva-stt0s cpu) (ceva-stt0 cpu)
        (ceva-mod0s cpu) (ceva-mod0 cpu)
        (ceva-mod1s cpu) (ceva-mod1 cpu)
        (ceva-mod2s cpu) (ceva-mod2 cpu)
        (ceva-mod3s cpu) (ceva-mod3 cpu))
  (ceva-do-bankr-all cpu)
  (when (= (logand (ash (ceva-mod3 cpu) -15) 1) 0)
    (rotatef (ceva-repc cpu) (ceva-repcs cpu)))
  (when (= (logand (ash (ceva-mod3 cpu) -13) 1) 0)
    (rotatef (ceva-a1 cpu) (ceva-a1s cpu))
    (rotatef (ceva-b1 cpu) (ceva-b1s cpu))))

(defun ceva-context-restore (cpu)
  (declare (type ceva cpu))
  (setf (ceva-st0 cpu) (ceva-st0s cpu)
        (ceva-stt0 cpu) (ceva-stt0s cpu)
        (ceva-mod0 cpu) (ceva-mod0s cpu)
        (ceva-mod1 cpu) (ceva-mod1s cpu)
        (ceva-mod2 cpu) (ceva-mod2s cpu)
        (ceva-mod3 cpu) (ceva-mod3s cpu))
  (ceva-do-bankr-all cpu)
  (when (= (logand (ash (ceva-mod3 cpu) -15) 1) 0)
    (rotatef (ceva-repc cpu) (ceva-repcs cpu)))
  (when (= (logand (ash (ceva-mod3 cpu) -13) 1) 0)
    (rotatef (ceva-a1 cpu) (ceva-a1s cpu))
    (rotatef (ceva-b1 cpu) (ceva-b1s cpu))))

(defceva swap (:asm swaptype) 
  (ceva-do-swap cpu swaptype))

(defceva banke (:asm bankflags) 
  (ceva-do-banke cpu bankflags))

(defceva bankr (:asm) 
  (ceva-do-bankr-all cpu))

(defceva bankr_1 (:asm ar) 
  (rotatef (aref (ceva-ar cpu) ar) (aref (ceva-arb cpu) ar)))

(defceva bankr_2 (:asm ar arp) 
  (progn (rotatef (aref (ceva-ar cpu) ar) (aref (ceva-arb cpu) ar)) (rotatef (aref (ceva-arp cpu) arp) (aref (ceva-arpb cpu) arp))))

(defceva bankr_3 (:asm arp) 
  (rotatef (aref (ceva-arp cpu) arp) (aref (ceva-arpb cpu) arp)))

(defceva cntx_s (:asm) 
  (ceva-context-store cpu))

(defceva cntx_r (:asm) 
  (ceva-context-restore cpu))

(defceva load_ps (:asm imm2) 
  (setf (ceva-mod0 cpu) (logior (logand (ceva-mod0 cpu) #xF3FF) (ash imm2 10))))

(defceva load_stepi (:asm imm7s) 
  (setf (ceva-cfgi cpu) (logior (logand (ceva-cfgi cpu) #xFF80) imm7s)))

(defceva load_stepj (:asm imm7s) 
  (setf (ceva-cfgj cpu) (logior (logand (ceva-cfgj cpu) #xFF80) imm7s)))

(defceva load_page (:asm imm8) 
  (setf (ceva-page cpu) imm8))

(defceva load_modi (:asm imm9) 
  (setf (ceva-cfgi cpu) (logior (logand (ceva-cfgi cpu) #x007F) (ash imm9 7))))

(defceva load_modj (:asm imm9) 
  (setf (ceva-cfgj cpu) (logior (logand (ceva-cfgj cpu) #x007F) (ash imm9 7))))

(defceva load_movpd (:asm imm2) 
  (setf (ceva-pcmhi cpu) imm2))

(defceva load_ps01 (:asm imm4) 
  (setf (ceva-mod0 cpu) (logior (logand (ceva-mod0 cpu) #x93FF) (ash (logand imm4 3) 10) (ash (logand (ash imm4 -2) 3) 13))))

(defceva push (:asm word2) 
  (ceva-push16 cpu word2))

(defceva push_1 (:asm register) 
  (ceva-push16 cpu (ceva-read-reg5 cpu register)))

(defceva push_2 (:asm abe) 
  (ceva-push16 cpu (logand (ash (ceva-get-sat-ab cpu abe) -32) #xFFFF)))

(defceva push_3 (:asm ararpsttmod) 
  (ceva-push16 cpu (ceva-read-ararpsttmod cpu ararpsttmod)))

(defceva push_prpage (:asm) 
  (ceva-push16 cpu (ceva-prpage cpu)))

(defceva push_4 (:asm px) 
  (let ((pv (ceva-product-bus40 cpu px))) (ceva-push16 cpu (logand pv #xFFFF)) (ceva-push16 cpu (logand (ash pv -16) #xFFFF))))

(defceva push_r6 (:asm) 
  (ceva-push16 cpu (aref (ceva-r cpu) 6)))

(defceva push_repc (:asm) 
  (ceva-push16 cpu (ceva-repc cpu)))

(defceva push_x0 (:asm) 
  (ceva-push16 cpu (ceva-x0 cpu)))

(defceva push_x1 (:asm) 
  (ceva-push16 cpu (ceva-x1 cpu)))

(defceva push_y1 (:asm) 
  (ceva-push16 cpu (ceva-y1 cpu)))

(defceva pusha (:asm ax) 
  (let ((v (ceva-get-sat-ab cpu (+ 2 ax)))) (ceva-push16 cpu (logand v #xFFFF)) (ceva-push16 cpu (logand (ash v -16) #xFFFF))))

(defceva pusha_1 (:asm bx) 
  (let ((v (ceva-get-sat-ab cpu bx))) (ceva-push16 cpu (logand v #xFFFF)) (ceva-push16 cpu (logand (ash v -16) #xFFFF))))

(defceva pop (:asm register) 
  (ceva-write-reg5 cpu register (ceva-pop16 cpu)))

(defceva pop_1 (:asm abe) 
  (let* ((e (ceva-sext8-16 (logand (ceva-pop16 cpu) #xFF))) (acc (ceva-get-ab cpu abe)) (nv (logior (logand acc #xFFFFFFFF) (ash (logand e #xFF) 32)))) (ceva-set-acc-flags cpu nv) (ceva-set-ab cpu abe nv)))

(defceva pop_2 (:asm ararpsttmod) 
  (ceva-write-ararpsttmod cpu ararpsttmod (ceva-pop16 cpu)))

(defceva pop_3 (:asm bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-sext16-40 (ceva-pop16 cpu))))

(defceva pop_prpage (:asm) 
  (setf (ceva-prpage cpu) (logand (ceva-pop16 cpu) #xF)))

(defceva pop_4 (:asm px) 
  (let ((hi (ceva-pop16 cpu)) (lo (ceva-pop16 cpu))) (ceva-set-px cpu px (logior lo (ash hi 16)))))

(defceva pop_r6 (:asm) 
  (setf (aref (ceva-r cpu) 6) (ceva-pop16 cpu)))

(defceva pop_repc (:asm) 
  (setf (ceva-repc cpu) (ceva-pop16 cpu)))

(defceva pop_x0 (:asm) 
  (setf (ceva-x0 cpu) (ceva-pop16 cpu)))

(defceva pop_x1 (:asm) 
  (setf (ceva-x1 cpu) (ceva-pop16 cpu)))

(defceva pop_y1 (:asm) 
  (setf (ceva-y1 cpu) (ceva-pop16 cpu)))

(defceva popa (:asm ab) 
  (let* ((hi (ceva-pop16 cpu)) (lo (ceva-pop16 cpu)) (v (ceva-sext32-40 (logior lo (ash hi 16))))) (ceva-set-acc-flags cpu v) (ceva-set-ab cpu ab v)))

(defceva modr (:asm rn stepzids) 
  (progn (ceva-rn-step cpu rn stepzids) (ceva-set-st0-bit cpu 4 (if (= (aref (ceva-r cpu) rn) 0) 1 0))))

(defceva modr_i2 (:asm rn) 
  (progn (ceva-rn-step-ex cpu rn 4) (ceva-set-st0-bit cpu 4 (if (= (aref (ceva-r cpu) rn) 0) 1 0))))

(defceva modr_i2_dmod (:asm rn) 
  (progn (ceva-rn-step-ex cpu rn 4) (ceva-set-st0-bit cpu 4 (if (= (aref (ceva-r cpu) rn) 0) 1 0))))

(defceva modr_d2 (:asm rn) 
  (progn (ceva-rn-step-ex cpu rn 5) (ceva-set-st0-bit cpu 4 (if (= (aref (ceva-r cpu) rn) 0) 1 0))))

(defceva modr_d2_dmod (:asm rn) 
  (progn (ceva-rn-step-ex cpu rn 5) (ceva-set-st0-bit cpu 4 (if (= (aref (ceva-r cpu) rn) 0) 1 0))))

(defceva mov (:asm ab ab1) 
  (ceva-sat-and-set-ab cpu ab1 (ceva-get-sat-ab cpu ab)))

(defceva mov_x0 (:asm abl) 
  (setf (ceva-x0 cpu) (logand (ceva-get-sat-ab cpu abl) #xFFFF)))

(defceva mov_x1 (:asm abl) 
  (setf (ceva-x1 cpu) (logand (ceva-get-sat-ab cpu abl) #xFFFF)))

(defceva mov_y1 (:asm abl) 
  (setf (ceva-y1 cpu) (logand (ceva-get-sat-ab cpu abl) #xFFFF)))

(defceva mov_1 (:asm ablh memimm8) 
  (ceva-write-memimm8 cpu memimm8 (ceva-read-ablh cpu ablh)))

(defceva mov_2 (:asm axl word2) 
  (ceva-dmem-write cpu word2 (logand (ceva-get-sat-ab cpu (+ 2 axl)) #xFFFF)))

(defceva mov_3 (:asm axl word2) 
  (ceva-write-memr7imm16 cpu word2 (logand (ceva-get-sat-ab cpu (+ 2 axl)) #xFFFF)))

(defceva mov_4 (:asm axl memr7imm7s) 
  (ceva-write-memr7imm7s cpu memr7imm7s (logand (ceva-get-sat-ab cpu (+ 2 axl)) #xFFFF)))

(defceva mov_5 (:asm word2 ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-sext16-40 (ceva-dmem-read cpu word2))))

(defceva mov_6 (:asm memimm8 ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 (ceva-read-memimm8 cpu memimm8))))

(defceva mov_7 (:asm memimm8 ablh) 
  (ceva-write-ablh cpu ablh (ceva-read-memimm8 cpu memimm8)))

(defceva mov_8 (:asm memimm8 rnold) 
  (ceva-write-rnold cpu rnold (ceva-read-memimm8 cpu memimm8)))

(defceva mov_sv (:asm memimm8) 
  (setf (ceva-sv cpu) (ceva-read-memimm8 cpu memimm8)))

(defceva mov_9 (:asm word2 bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-sext16-40 word2)))

(defceva mov_10 (:asm word2 register) 
  (ceva-write-reg5 cpu register word2))

(defceva mov_11 (:asm imm8s axh) 
  (ceva-sat-and-set-ax cpu axh (ceva-sext32-40 (ash (ceva-sext8-16 imm8s) 16))))

(defceva mov_12 (:asm imm8s rnold) 
  (ceva-write-rnold cpu rnold (ceva-sext8-16 imm8s)))

(defceva mov_sv_1 (:asm imm8s) 
  (setf (ceva-sv cpu) (ceva-sext8-16 imm8s)))

(defceva mov_13 (:asm word2 ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-sext16-40 (ceva-read-memr7imm16 cpu word2))))

(defceva mov_14 (:asm memr7imm7s ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-sext16-40 (ceva-read-memr7imm7s cpu memr7imm7s))))

(defceva mov_15 (:asm rn stepzids bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-sext16-40 (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)))))

(defceva mov_16 (:asm rn stepzids register) 
  (ceva-write-reg5 cpu register (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids))))

(defceva mov_17 (:asm rnold memimm8) 
  (ceva-write-memimm8 cpu memimm8 (ceva-read-rnold cpu rnold)))

(defceva mov_18 (:asm register rn stepzids) 
  (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) (ceva-read-reg5 cpu register)))

(defceva mov_19 (:asm register rn stepzids) 
  (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) (ceva-read-reg5 cpu (logior 16 register))))

(defceva mov_20 (:asm register rn stepzids) 
  (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) (ceva-read-reg5 cpu (logior 26 register))))

(defceva mov_21 (:asm register rn stepzids) 
  (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) (ceva-read-reg5 cpu (logior 28 register))))

(defceva mov_22 (:asm register bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-sext16-40 (ceva-read-reg5 cpu register))))

(defceva mov_23 (:asm register1 register) 
  (ceva-write-reg5 cpu register (ceva-read-reg5 cpu register1)))

(defceva mov_24 (:asm register1 register) 
  (ceva-write-reg5 cpu register (ceva-read-reg5 cpu (logior 16 register1))))

(defceva mov_25 (:asm register1 register) 
  (ceva-write-reg5 cpu register (ceva-read-reg5 cpu (logior 26 register1))))

(defceva mov_26 (:asm register1 register) 
  (ceva-write-reg5 cpu register (ceva-read-reg5 cpu (logior 28 register1))))

(defceva mov_repc_to (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 (ceva-repc cpu))))

(defceva mov_sv_to (:asm memimm8) 
  (ceva-write-memimm8 cpu memimm8 (ceva-sv cpu)))

(defceva mov_x0_to (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 (ceva-x0 cpu))))

(defceva mov_x1_to (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 (ceva-x1 cpu))))

(defceva mov_y1_to (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-sext16-40 (ceva-y1 cpu))))

(defceva mov_27 (:asm word2 ararp) 
  (ceva-write-ararp cpu ararp word2))

(defceva mov_r6 (:asm word2) 
  (setf (aref (ceva-r cpu) 6) word2))

(defceva mov_repc (:asm word2) 
  (setf (ceva-repc cpu) word2))

(defceva mov_stepi0 (:asm word2) 
  (setf (ceva-stepi0 cpu) word2))

(defceva mov_stepj0 (:asm word2) 
  (setf (ceva-stepj0 cpu) word2))

(defceva mov_28 (:asm word2 sttmod) 
  (ceva-write-sttmod cpu sttmod word2))

(defceva movp (:asm axl register) 
  (let* ((addr (logior (logand (ceva-get-sat-ab cpu (+ 2 axl)) #xFFFF) (ash (ceva-pcmhi cpu) 16))) (pv (with-isa (ceva) (mem 16 (ash addr 1))))) (ceva-write-reg5 cpu register pv)))

(defceva movp_1 (:asm ax register) 
  (let* ((addr (logand (ceva-get-ax cpu ax) #x3FFFF)) (pv (with-isa (ceva) (mem 16 (ash addr 1))))) (ceva-write-reg5 cpu register pv)))

(defceva movp_2 (:asm rn stepzids1 r0123 stepzids) 
  (let* ((pa (logior (ceva-rn-step cpu rn stepzids1) (ash (ceva-pcmhi cpu) 16))) (da (ceva-rn-step cpu r0123 stepzids)) (pv (with-isa (ceva) (mem 16 (ash pa 1))))) (ceva-dmem-write cpu da pv)))

(defceva mov_a0h_stepi0 (:asm) 
  (ceva-sat-and-set-ax cpu 0 (ceva-sext32-40 (ash (ceva-stepi0 cpu) 16))))

(defceva mov_a0h_stepj0 (:asm) 
  (ceva-sat-and-set-ax cpu 0 (ceva-sext32-40 (ash (ceva-stepj0 cpu) 16))))

(defceva mov_stepi0_a0h (:asm) 
  (setf (ceva-stepi0 cpu) (logand (ash (ceva-a0 cpu) -16) #xFFFF)))

(defceva mov_stepj0_a0h (:asm) 
  (setf (ceva-stepj0 cpu) (logand (ash (ceva-a0 cpu) -16) #xFFFF)))

(defceva mov_repc_1 (:asm abl) 
  (setf (ceva-repc cpu) (logand (ceva-get-sat-ab cpu abl) #xFFFF)))

(defceva mov_37 (:asm ararpsttmod word2) 
  (ceva-write-memr7imm16 cpu word2 (ceva-read-ararpsttmod cpu ararpsttmod)))

(defceva mov_38 (:asm word2 ararpsttmod) 
  (ceva-write-ararpsttmod cpu ararpsttmod (ceva-read-memr7imm16 cpu word2)))

(defceva mov_pc (:asm ax) 
  (ceva-set-ax cpu ax (ceva-npc cpu)))

(defceva mov_pc_1 (:asm bx) 
  (ceva-set-ab cpu bx (ceva-npc cpu)))

(defceva mov_p0 (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-product-bus40 cpu 0)))

(defceva mov_p1_to (:asm ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-product-bus40 cpu 1)))

(defceva mov_r6_to (:asm bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-sext16-40 (aref (ceva-r cpu) 6))))

(defceva mov_r6_to_1 (:asm register) 
  (ceva-write-reg5 cpu register (aref (ceva-r cpu) 6)))

(defceva mov_r6_1 (:asm register) 
  (setf (aref (ceva-r cpu) 6) (ceva-read-reg5 cpu register)))

(defceva mov_r6_to_2 (:asm rn stepzids) 
  (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) (aref (ceva-r cpu) 6)))

(defceva mov_r6_2 (:asm rn stepzids) 
  (setf (aref (ceva-r cpu) 6) (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids))))

(defceva movs (:asm memimm8 ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-shift40 cpu (ceva-sext16-40 (ceva-read-memimm8 cpu memimm8)) (ceva-sv cpu))))

(defceva movs_1 (:asm rn stepzids ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-shift40 cpu (ceva-sext16-40 (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids))) (ceva-sv cpu))))

(defceva movs_2 (:asm register ab) 
  (ceva-sat-and-set-ab cpu ab (ceva-shift40 cpu (ceva-sext16-40 (ceva-read-reg5 cpu register)) (ceva-sv cpu))))

(defceva movsi (:asm rnold ab imm5s) 
  (ceva-sat-and-set-ab cpu ab (ceva-shift40 cpu (ceva-sext16-40 (ceva-read-rnold cpu rnold)) (ceva-sext5-16 imm5s))))

(defceva movr (:asm arrn2 arstep2 abh) 
  (ceva-dmem-write cpu (ceva-arrn-addr cpu arrn2 arstep2) (logand (ash (ceva-addsub40 cpu (ceva-get-ab cpu abh) #x8000 0) -16) #xFFFF)))

(defceva movr_1 (:asm rn stepzids ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-sext32-40 (ash (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)) 16)) #x8000 0)))

(defceva movr_2 (:asm register ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-sext32-40 (ash (ceva-read-reg5 cpu register) 16)) #x8000 0)))

(defceva movr_3 (:asm bx ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ab cpu bx) #x8000 0)))
