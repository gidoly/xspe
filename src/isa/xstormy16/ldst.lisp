;;;; ldst.lisp - Xstormy16 moves, loads, stores, far memory accesses, push and pop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.xstormy16)

;;; ---- Helpers ----

(defmacro st-load-mem (ws addr)
  "Read 16-bit aligned word (WS/=0) or 8-bit byte (WS=0) from 24-bit ADDR."
  `(if (/= ,ws 0)
       (with-ea (a 16 ,addr) (mem 16 a))
       (with-ea (a 8 ,addr) (mem 8 a))))

(defmacro st-store-mem (ws addr val)
  "Write 16-bit aligned word (WS/=0) or 8-bit byte (WS=0) VAL to 24-bit ADDR."
  `(let ((v (wrap 16 ,val)))
     (if (/= ,ws 0)
         (with-ea (a 16 ,addr) (set-mem 16 a v))
         (with-ea (a 8 ,addr) (set-mem 8 a (wrap 8 v))))))

(defmacro st-store-mem-psw (ws addr val)
  "Write 8/16-bit VAL to ADDR and update PSW Z8/Z16/PT/S keeping Rpsw."
  `(let ((v (wrap 16 ,val))
         (w ,ws)
         (ea ,addr))
     (set-reg gr 14 (logior (logand (reg gr 14) #xFF9C) (st-basic-psw v w)))
     (st-store-mem w ea v)))

(defmacro st-far-addr (rb rs disp)
  "24-bit far address ((GR[RB] << 16) | GR[RS]) + SEXT12(DISP)."
  `(wrap 24 (+ (logior (ash (reg gr ,rb) 16) (reg gr ,rs)) (sext 12 ,disp))))

(defmacro st-step-postinc (rs ws)
  `(set-reg gr ,rs (wrap 16 (+ (reg gr ,rs) (if (/= ,ws 0) 2 1)))))

(defmacro st-step-predec (rs ws)
  `(set-reg gr ,rs (wrap 16 (- (reg gr ,rs) (if (/= ,ws 0) 2 1)))))

;;; ---- Direct Low/High Memory <-> Immediate / Rm ----

(defst movlmemimm (:w32 7 ((4 3) (ws2 1)) immhi immlo imm16)
  (:asm "mov" ws2 (:split immhi immlo) imm16)
  (let ((a (logior (ash immhi 4) immlo)))
    (st-store-mem-psw ws2 a (if (/= ws2 0) imm16 (logand imm16 #xFF)))))

(defst movhmemimm (:w32 7 ((5 3) (ws2 1)) immhi immlo imm16)
  (:asm "mov" ws2 (:hmem immhi immlo) imm16)
  (let ((a (+ #x7F00 (logior (ash immhi 4) immlo))))
    (st-store-mem-psw ws2 a (if (/= ws2 0) imm16 (logand imm16 #xFF)))))

(defst movlgrmem (:w16 8 ((rm 3) (ws2 1)) immhi immlo)
  (:asm "mov" ws2 rm (:split immhi immlo))
  (let ((a (logior (ash immhi 4) immlo)))
    (set-psw-basic rm (st-load-mem ws2 a) ws2)))

(defst movhgrmem (:w16 10 ((rm 3) (ws2 1)) immhi immlo)
  (:asm "mov" ws2 rm (:hmem immhi immlo))
  (let ((a (+ #x7F00 (logior (ash immhi 4) immlo))))
    (set-psw-basic rm (st-load-mem ws2 a) ws2)))

(defst movlmemgr (:w16 9 ((rm 3) (ws2 1)) immhi immlo)
  (:asm "mov" ws2 (:split immhi immlo) rm)
  (let ((a (logior (ash immhi 4) immlo)))
    (st-store-mem-psw ws2 a (reg gr rm))))

(defst movhmemgr (:w16 11 ((rm 3) (ws2 1)) immhi immlo)
  (:asm "mov" ws2 (:hmem immhi immlo) rm)
  (let ((a (+ #x7F00 (logior (ash immhi 4) immlo))))
    (st-store-mem-psw ws2 a (reg gr rm))))

;;; ---- Register-Indirect Near Memory ----

(defmacro def-near-ld (name op1 op2a preinc decp asm-pat)
  `(defst ,name (:w16 ,op1 ((,op2a 3) (ws2 1)) rs ((0 1) (rdm 3)))
     (:asm "mov" ws2 rdm ,asm-pat)
     ,@(when decp `((st-step-predec rs ws2)))
     (set-psw-basic rdm (st-load-mem ws2 (reg gr rs)) ws2)
     ,@(when preinc `((st-step-postinc rs ws2)))))

(defmacro def-near-st (name op1 op2a postinc decp asm-pat)
  `(defst ,name (:w16 ,op1 ((,op2a 3) (ws2 1)) rs ((0 1) (rdm 3)))
     (:asm "mov" ws2 ,asm-pat rdm)
     ,@(when decp `((st-step-predec rs ws2)))
     ,@(if decp
           `((set-psw-nowrite rdm (reg gr rdm) ws2)
             (st-store-mem ws2 (reg gr rs) (reg gr rdm)))
           `((st-store-mem ws2 (reg gr rs) (reg gr rdm))
             (set-psw-nowrite rdm (reg gr rdm) ws2)))
     ,@(when postinc `((st-step-postinc rs ws2)))))

(def-near-ld movgrgri        7 0 nil nil (rs))
(def-near-ld movgrgripostinc 6 0 t   nil (rs++))
(def-near-ld movgrgripredec  6 4 nil t   (--rs))

(def-near-st movgrigr        7 1 nil nil (rs))
(def-near-st movgripostincgr 6 1 t   nil (rs++))
(def-near-st movgripredecgr  6 5 nil t   (--rs))

(defmacro def-near-idx-ld (name op1 op2a postinc decp asm-pat)
  `(defst ,name (:w32 ,op1 ((,op2a 3) (ws2 1)) rs ((1 1) (rdm 3)) ((0 4) (imm12 12)))
     (:asm "mov" ws2 rdm ,asm-pat)
     ,@(when decp `((st-step-predec rs ws2)))
     (let ((ea (wrap 24 (+ (reg gr rs) (sext 12 imm12)))))
       (set-psw-basic rdm (st-load-mem ws2 ea) ws2))
     ,@(when postinc `((st-step-postinc rs ws2)))))

(defmacro def-near-idx-st (name op1 op2a postinc decp asm-pat)
  `(defst ,name (:w32 ,op1 ((,op2a 3) (ws2 1)) rs ((1 1) (rdm 3)) ((0 4) (imm12 12)))
     (:asm "mov" ws2 ,asm-pat rdm)
     ,@(when decp `((st-step-predec rs ws2)))
     ,@(if decp
           `((set-psw-nowrite rdm (reg gr rdm) ws2)
             (let ((ea (wrap 24 (+ (reg gr rs) (sext 12 imm12)))))
               (st-store-mem ws2 ea (reg gr rdm))))
           `((let ((ea (wrap 24 (+ (reg gr rs) (sext 12 imm12)))))
               (st-store-mem ws2 ea (reg gr rdm)))
             (set-psw-nowrite rdm (reg gr rdm) ws2)))
     ,@(when postinc `((st-step-postinc rs ws2)))))

(def-near-idx-ld movgrgrii        7 0 nil nil (rs imm12))
(def-near-idx-ld movgrgriipostinc 6 0 t   nil (rs++ imm12))
(def-near-idx-ld movgrgriipredec  6 4 nil t   (--rs imm12))

(def-near-idx-st movgriigr        7 1 nil nil (rs imm12))
(def-near-idx-st movgriipostincgr 6 1 t   nil (rs++ imm12))
(def-near-idx-st movgriipredecgr  6 5 nil t   (--rs imm12))

;;; ---- Register / Immediate Moves ----

(defst movgrgr (:w16 4 6 rs rd)
  (:asm "mov" rd rs)
  (set-psw-basic rd (reg gr rs) 1))

(defst movwimm8 (:w16 4 7 immhi immlo)
  (:asm "mov" :rx (:split immhi immlo))
  (let ((rx (rpsw-num))
        (imm8 (logior (ash immhi 4) immlo)))
    (set-psw-basic rx imm8 1)))

(defst movwgrimm8 (:w16 2 ((rm 3) (1 1)) immhi immlo)
  (:asm "mov" rm (:split immhi immlo))
  (let ((imm8 (logior (ash immhi 4) immlo)))
    (set-psw-basic rm imm8 1)))

(defst movwgrimm16 (:w32 3 1 3 rd imm16)
  (:asm "mov" rd imm16)
  (set-psw-basic rd imm16 1))

(defst movlowgr (:w16 3 0 12 rd)
  (:asm "mov.b" rd :rxl)
  (set-psw-basic rd
    (logior (logand (reg gr rd) #xFF00) (logand (reg gr (rpsw-num)) #xFF))
    0))

(defst movhighgr (:w16 3 0 13 rd)
  (:asm "mov.b" rd :rxh)
  (set-psw-basic rd
    (logior (logand (reg gr rd) #x00FF) (logand (reg gr (rpsw-num)) #xFF00))
    1))

;;; ---- Far Memory Moves ----

(defmacro def-far-ld (name op1 op2a postinc decp asm-pat)
  `(defst ,name (:w16 ,op1 ((,op2a 3) (ws2 1)) rs ((0 1) (rdm 3)))
     (:asm "movf" ws2 rdm ,asm-pat)
     ,@(when decp `((st-step-predec rs ws2)))
     (let ((ea (st-far-addr 8 rs 0)))
       (set-psw-basic rdm (st-load-mem ws2 ea) ws2))
     ,@(when postinc `((st-step-postinc rs ws2)))))

(defmacro def-far-st (name op1 op2a postinc decp asm-pat)
  `(defst ,name (:w16 ,op1 ((,op2a 3) (ws2 1)) rs ((0 1) (rdm 3)))
     (:asm "movf" ws2 ,asm-pat rdm)
     ,@(when decp
         `((set-psw-nowrite rdm (reg gr rdm) ws2)
           (st-step-predec rs ws2)))
     (let ((ea (st-far-addr 8 rs 0)))
       (st-store-mem ws2 ea (reg gr rdm)))
     ,@(unless decp `((set-psw-nowrite rdm (reg gr rdm) ws2)))
     ,@(when postinc `((st-step-postinc rs ws2)))))

(def-far-ld movfgrgri        7 2 nil nil (rs))
(def-far-ld movfgrgripostinc 6 2 t   nil (rs++))
(def-far-ld movfgrgripredec  6 6 nil t   (--rs))

(def-far-st movfgrigr        7 3 nil nil (rs))
(def-far-st movfgripostincgr 6 3 t   nil (rs++))
(def-far-st movfgripredecgr  6 7 nil t   (--rs))

(defmacro def-far-idx-ld (name op1 op2a postinc decp asm-pat)
  `(defst ,name (:w32 ,op1 ((,op2a 3) (ws2 1)) rs ((1 1) (rdm 3)) ((0 1) (rb 3) (imm12 12)))
     (:asm "movf" ws2 rdm ,asm-pat)
     ,@(when decp
         `((when (= (reg gr rs) 0)
             (set-reg gr (+ 8 rb) (wrap 16 (- (reg gr (+ 8 rb)) 1))))
           (st-step-predec rs ws2)))
     (let ((ea (st-far-addr (+ 8 rb) rs imm12)))
       (set-psw-basic rdm (st-load-mem ws2 ea) ws2))
     ,@(when postinc
         `((st-step-postinc rs ws2)
           (when (= (reg gr rs) 0)
             (set-reg gr (+ 8 rb) (wrap 16 (+ (reg gr (+ 8 rb)) 1))))))))

(defmacro def-far-idx-st (name op1 op2a postinc decp asm-pat)
  `(defst ,name (:w32 ,op1 ((,op2a 3) (ws2 1)) rs ((1 1) (rdm 3)) ((0 1) (rb 3) (imm12 12)))
     (:asm "movf" ws2 ,asm-pat rdm)
     ,@(when decp
         `((when (= (reg gr rs) 0)
             (set-reg gr (+ 8 rb) (wrap 16 (- (reg gr (+ 8 rb)) 1))))
           (st-step-predec rs ws2)
           (set-psw-nowrite rdm (reg gr rdm) ws2)))
     (let ((ea (st-far-addr (+ 8 rb) rs imm12)))
       (st-store-mem ws2 ea (reg gr rdm)))
     ,@(unless decp `((set-psw-nowrite rdm (reg gr rdm) ws2)))
     ,@(when postinc
         `((st-step-postinc rs ws2)
           (when (= (reg gr rs) 0)
             (set-reg gr (+ 8 rb) (wrap 16 (+ (reg gr (+ 8 rb)) 1))))))))

(def-far-idx-ld movfgrgrii        7 2 nil nil (rb rs imm12))
(def-far-idx-ld movfgrgriipostinc 6 2 t   nil (rb rs++ imm12))
(def-far-idx-ld movfgrgriipredec  6 6 nil t   (rb --rs imm12))

(def-far-idx-st movfgriigr        7 3 nil nil (rb rs imm12))
(def-far-idx-st movfgriipostincgr 6 3 t   nil (rb rs++ imm12))
(def-far-idx-st movfgriipredecgr  6 7 nil t   (rb --rs imm12))

;;; ---- Stack (upward-growing) ----

(defst pushgr (:w16 0 0 8 rd)
  (:asm "push" rd) (:doc "PUSH Rd: mem16[SP] <- Rd; SP += 2")
  (with-ea (a 16 (sp-reg))
    (set-mem 16 a (reg gr rd)))
  (set-reg gr 15 (wrap 16 (+ (sp-reg) 2))))

(defst popgr (:w16 0 0 9 rd)
  (:asm "pop" rd) (:doc "POP Rd: SP -= 2; Rd <- mem16[SP]")
  (let ((nsp (wrap 16 (- (sp-reg) 2))))
    (set-reg gr 15 nsp)
    (with-ea (a 16 nsp)
      (set-reg gr rd (mem 16 a)))))
