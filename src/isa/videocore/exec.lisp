;;;; exec.lisp - Broadcom VideoCore IV 16/32/48-bit core:definsn decoder, executor, step, run, start, reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.videocore)

(defun vc4-raise (cpu code)
  (declare (type vc4-cpu cpu) (type u8 code))
  (setf (vc4-cpu-exc cpu) code
        (vc4-cpu-stop cpu) (if (= code +exc-bkpt+) 1 2))
  0)

(defun vc4-exec-ldm-stm (cpu link-p is-st bb m)
  "Execute 16-bit LDM/STM multiple-register stack transfer."
  (declare (type vc4-cpu cpu) (type u8 bb m))
  (let* ((rb (case bb (0 0) (1 6) (2 16) (t 24)))
         (sp (vc4-reg cpu 25)))
    (declare (type u8 rb) (type u32 sp))
    (if is-st
        (progn
          (when link-p
            (setq sp (wrap 32 (- sp 4)))
            (vc4-wr32 sp (vc4-reg cpu 26)))
          (when (/= m 31)
            (let ((k m))
              (declare (type (signed-byte 16) k))
              (loop while (>= k 0) do
                (setq sp (wrap 32 (- sp 4)))
                (vc4-wr32 sp (vc4-reg cpu (logand (+ rb k) 31)))
                (setq k (1- k)))))
          (vc4-set-reg cpu 25 sp))
        (progn
          (when (/= m 31)
            (let ((k 0))
              (declare (type u16 k))
              (loop while (<= k m) do
                (vc4-set-reg cpu (logand (+ rb k) 31) (vc4-rd32 sp))
                (setq sp (wrap 32 (+ sp 4)))
                (setq k (1+ k)))))
          (when link-p
            (vc4-set-reg cpu 31 (vc4-rd32 sp))
            (setq sp (wrap 32 (+ sp 4))))
          (vc4-set-reg cpu 25 sp))))
  0)

(defun vc4-cbadd (cpu delta)
  "Advance circular-buffer counter bits [5:4] of SR by DELTA mod 4."
  (declare (type vc4-cpu cpu) (type u8 delta))
  (let* ((cb (logand (ash (vc4-sr cpu) -4) 3))
         (ncb (logand (+ cb delta) 3)))
    (declare (type u8 cb ncb))
    (vc4-set-sr cpu (logior (logand (vc4-sr cpu) #xFFFFFFCF) (ash (the u32 ncb) 4))))
  0)

;;; ---- 16-bit Scalar Instructions (h0 < #x8000) -------------------------------------------

(definsn videocore bkpt "0000 0000 0000 0000"
  (:asm "bkpt")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-raise cpu +exc-bkpt+))

(definsn videocore nop "0000 0000 0000 0001"
  (:asm "nop")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  0)

(definsn videocore sleep "0000 0000 0000 0010"
  (:asm "sleep")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2))
        (vc4-cpu-exc cpu) +exc-sleep+
        (vc4-cpu-stop cpu) 4)
  0)

(definsn videocore user "0000 0000 0000 0011"
  (:asm "user")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-set-sr cpu (logand (logior (vc4-sr cpu) (ash (the u32 1) +sr-u+))
                          (logxor #xFFFFFFFF (ash (the u32 1) +sr-s+))))
  0)

(definsn videocore ei "0000 0000 0000 0100"
  (:asm "ei")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-set-sr cpu (logior (vc4-sr cpu) (ash (the u32 1) +sr-i+)))
  0)

(definsn videocore di "0000 0000 0000 0101"
  (:asm "di")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-set-sr cpu (logand (vc4-sr cpu) (logxor #xFFFFFFFF (ash (the u32 1) +sr-i+))))
  0)

(definsn videocore cbclr "0000 0000 0000 0110"
  (:asm "cbclr")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-set-sr cpu (logand (vc4-sr cpu) #xFFFFFFCF))
  0)

(definsn videocore cbadd1 "0000 0000 0000 0111"
  (:asm "cbadd1")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-cbadd cpu 1))

(definsn videocore cbadd2 "0000 0000 0000 1000"
  (:asm "cbadd2")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-cbadd cpu 2))

(definsn videocore cbadd3 "0000 0000 0000 1001"
  (:asm "cbadd3")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-cbadd cpu 3))

(definsn videocore rti "0000 0000 0000 1010"
  (:asm "rti")
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (let ((sp (vc4-reg cpu 25)))
    (declare (type u32 sp))
    (vc4-set-sr cpu (vc4-rd32 sp))
    (vc4-set-reg cpu 31 (vc4-rd32 (wrap 32 (+ sp 4))))
    (vc4-set-reg cpu 25 (wrap 32 (+ sp 8))))
  0)

(definsn videocore swi-reg "0000 0000 001 r:5"
  (:asm "swi" r)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2))
        (vc4-cpu-exc cpu) +exc-swi+
        (vc4-cpu-exc-vec cpu) (logand (+ #x20 r) #xFF)
        (vc4-cpu-stop cpu) 3)
  0)

(definsn videocore b-reg "0000 0000 010 r:5"
  (:asm "b" r)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-set-reg cpu 31 (vc4-reg cpu r))
  0)

(definsn videocore bl-reg "0000 0000 011 r:5"
  (:asm "bl" r)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (let ((target (vc4-reg cpu r)))
    (declare (type u32 target))
    (vc4-set-reg cpu 26 (vc4-cpu-npc cpu))
    (vc4-set-reg cpu 31 target))
  0)

(definsn videocore tbb "0000 0000 1000 r:4"
  (:asm "tbb" r)
  (let* ((pc (vc4-cpu-pc cpu))
         (off (sext 8 (vc4-rd8 (wrap 32 (+ pc (vc4-reg cpu r)))))))
    (declare (type u32 pc) (type (signed-byte 32) off))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 2)))
    (vc4-set-reg cpu 31 (wrap 32 (+ pc (* 2 off)))))
  0)

(definsn videocore tbh "0000 0000 1010 r:4"
  (:asm "tbh" r)
  (let* ((pc (vc4-cpu-pc cpu))
         (off (sext 16 (vc4-rd16 (wrap 32 (+ pc (vc4-reg cpu r)))))))
    (declare (type u32 pc) (type (signed-byte 32) off))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 2)))
    (vc4-set-reg cpu 31 (wrap 32 (+ pc (* 2 off)))))
  0)

(definsn videocore version "0000 0000 111 d:5"
  (:asm "version" d)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-set-reg cpu d #x04000000)
  0)

(definsn videocore swi-imm "0000 0001 11 imm:6"
  (:asm "swi" imm)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2))
        (vc4-cpu-exc cpu) +exc-swi+
        (vc4-cpu-exc-vec cpu) (logand (+ #x20 (logand imm 31)) #xFF)
        (vc4-cpu-stop cpu) 3)
  0)

(definsn videocore ldm-stm "0000 001 link:1 st:1 bb:2 m:5"
  (:asm "ldm-stm" link st bb m)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-exec-ldm-stm cpu (/= link 0) (/= st 0) bb m))

(definsn videocore ld-sp16 "0000 010 o:5 d:4"
  (:asm "ldsp" d o)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (let ((addr (wrap 32 (+ (vc4-reg cpu 25) (* 4 o)))))
    (declare (type u32 addr))
    (vc4-set-reg cpu d (vc4-rd32 addr)))
  0)

(definsn videocore st-sp16 "0000 011 o:5 d:4"
  (:asm "stsp" d o)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (let ((addr (wrap 32 (+ (vc4-reg cpu 25) (* 4 o)))))
    (declare (type u32 addr))
    (vc4-wr32 addr (vc4-reg cpu d)))
  0)

(definsn videocore ld-w16 "0000 1 ww:2 0 s:4 d:4"
  (:asm "ldw" d s ww)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-set-reg cpu d (vc4-load-w ww (vc4-reg cpu s)))
  0)

(definsn videocore st-w16 "0000 1 ww:2 1 s:4 d:4"
  (:asm "stw" d s ww)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-store-w cpu d ww (vc4-reg cpu s))
  0)

(definsn videocore add-sp16 "0001 0 o:6 d:5"
  (:asm "addsp" d o)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-set-reg cpu d (wrap 32 (+ (vc4-reg cpu 25) (* 4 o))))
  0)

(definsn videocore bcc16 "0001 1 cc:4 o:7"
  (:asm "bcc" cc o)
  (let ((pc (vc4-cpu-pc cpu)))
    (declare (type u32 pc))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 2)))
    (when (vc4-cond-p (vc4-sr cpu) cc)
      (vc4-set-reg cpu 31 (wrap 32 (+ pc (* 2 (sext 7 o)))))))
  0)

(definsn videocore ld-off16 "0010 u:4 s:4 d:4"
  (:asm "ldu" d s u)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-set-reg cpu d (vc4-rd32 (wrap 32 (+ (vc4-reg cpu s) (* 4 u)))))
  0)

(definsn videocore st-off16 "0011 u:4 s:4 d:4"
  (:asm "stu" d s u)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-wr32 (wrap 32 (+ (vc4-reg cpu s) (* 4 u))) (vc4-reg cpu d))
  0)

(definsn videocore alu16 "010 op:5 s:4 d:4"
  (:asm "alu16" op d s)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-alu-exec cpu op d (vc4-reg cpu d) (vc4-reg cpu s))
  0)

(definsn videocore imm16 "011 op:4 u:5 d:4"
  (:asm "imm16" op d u)
  (setf (vc4-cpu-npc cpu) (wrap 32 (+ (vc4-cpu-pc cpu) 2)))
  (vc4-alu-exec cpu (ash op 1) d (vc4-reg cpu d) u)
  0)

;;; ---- 32-bit Scalar Instructions (#x8000 <= h0 < #xE000) ---------------------------------

(definsn videocore addcmpb32 "1000 cc:4 a:4 d:4"
  (:asm "addcmpb" cc d a)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2))))
         (lhs-imm (/= (logand (ash h1 -14) 1) 0))
         (rhs-imm (/= (logand (ash h1 -15) 1) 0))
         (addend (if lhs-imm (wrap 32 (sext 4 a)) (vc4-reg cpu a)))
         (new-rd (wrap 32 (+ (vc4-reg cpu d) addend))))
    (declare (type u32 pc addend new-rd) (type u16 h1))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (vc4-set-reg cpu d new-rd)
    (let* ((rhs (if rhs-imm
                    (logand (ash h1 -8) 63)
                    (vc4-reg cpu (logand (ash h1 -10) 15))))
           (off (if rhs-imm
                    (sext 8 (logand h1 #xFF))
                    (sext 10 (logand h1 #x3FF)))))
      (declare (type u32 rhs) (type (signed-byte 32) off))
      (when (vc4-cond-p (vc4-cmp-sr new-rd rhs) cc)
        (vc4-set-reg cpu 31 (wrap 32 (+ pc (* 2 off)))))))
  0)

(definsn videocore b-bl32 "1001 hi:12"
  (:asm "b32" hi)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc) (type u16 h1))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (if (= (logand (ash h1 -15) 1) 0)
        (let ((cc (logand (ash hi -8) 15))
              (off (sext 23 (logior (ash (the u32 (logand hi #xFF)) 15) (logand h1 #x7FFF)))))
          (declare (type u8 cc) (type (signed-byte 32) off))
          (when (vc4-cond-p (vc4-sr cpu) cc)
            (vc4-set-reg cpu 31 (wrap 32 (+ pc (* 2 off))))))
        (let ((off (sext 27 (logior (ash (the u32 hi) 15) (logand h1 #x7FFF)))))
          (declare (type (signed-byte 32) off))
          (vc4-set-reg cpu 26 (vc4-cpu-npc cpu))
          (vc4-set-reg cpu 31 (wrap 32 (+ pc (* 2 off)))))))
  0)

(definsn videocore ld-st-idx32 "1010 0000 ww:2 st:1 d:5"
  (:asm "ld-st-idx32" ww st d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2))))
         (a  (logand (ash h1 -11) 31))
         (cc (logand (ash h1 -7) 15))
         (b  (logand h1 31)))
    (declare (type u32 pc) (type u16 h1) (type u8 a cc b))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (when (vc4-cond-p (vc4-sr cpu) cc)
      (let ((addr (wrap 32 (+ (vc4-reg cpu a)
                              (wrap 32 (ash (vc4-reg cpu b) (vc4-width-shift ww)))))))
        (declare (type u32 addr))
        (if (/= st 0)
            (vc4-store-w cpu d ww addr)
            (vc4-set-reg cpu d (vc4-load-w ww addr))))))
  0)

(definsn videocore ld-st-disp12 "1010 001 ohi:1 ww:2 st:1 d:5"
  (:asm "ld-st-disp12" ww st d ohi)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2))))
         (a  (logand (ash h1 -11) 31))
         (o  (sext 12 (logior (ash (the u32 ohi) 11) (logand h1 #x7FF))))
         (addr (wrap 32 (+ (vc4-reg cpu a) o))))
    (declare (type u32 pc addr) (type u16 h1) (type u8 a) (type (signed-byte 32) o))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (if (/= st 0)
        (vc4-store-w cpu d ww addr)
        (vc4-set-reg cpu d (vc4-load-w ww addr))))
  0)

(definsn videocore ld-st-predec "1010 0100 ww:2 st:1 d:5"
  (:asm "ld-st-predec" ww st d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2))))
         (a  (logand (ash h1 -11) 31))
         (cc (logand (ash h1 -7) 15)))
    (declare (type u32 pc) (type u16 h1) (type u8 a cc))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (when (vc4-cond-p (vc4-sr cpu) cc)
      (let* ((step (ash (the u32 1) (vc4-width-shift ww)))
             (cur  (vc4-reg cpu a))
             (addr (wrap 32 (- (the (signed-byte 64) cur) step))))
        (declare (type u32 step cur addr))
        (vc4-set-reg cpu a addr)
        (if (/= st 0)
            (vc4-store-w cpu d ww addr)
            (vc4-set-reg cpu d (vc4-load-w ww addr))))))
  0)

(definsn videocore ld-st-postinc "1010 0101 ww:2 st:1 d:5"
  (:asm "ld-st-postinc" ww st d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2))))
         (a  (logand (ash h1 -11) 31))
         (cc (logand (ash h1 -7) 15)))
    (declare (type u32 pc) (type u16 h1) (type u8 a cc))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (when (vc4-cond-p (vc4-sr cpu) cc)
      (let ((step (ash (the u32 1) (vc4-width-shift ww)))
            (cur  (vc4-reg cpu a)))
        (declare (type u32 step cur))
        (if (/= st 0)
            (vc4-store-w cpu d ww cur)
            (vc4-set-reg cpu d (vc4-load-w ww cur)))
        (vc4-set-reg cpu a (wrap 32 (+ cur step))))))
  0)

(definsn videocore ld-st-base16 "1010 1 b1:1 .. ww:2 st:1 d:5"
  (:asm "ld-st-base16" b1 ww st d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2))))
         (base (if (= b1 0) pc (vc4-reg cpu 0)))
         (addr (wrap 32 (+ base (sext 16 h1)))))
    (declare (type u32 pc base addr) (type u16 h1))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (if (/= st 0)
        (vc4-store-w cpu d ww addr)
        (vc4-set-reg cpu d (vc4-load-w ww addr))))
  0)

(definsn videocore alu32-imm16 "1011 00 op:5 d:5"
  (:asm "alu32" op d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc) (type u16 h1))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (vc4-alu-exec cpu op d (vc4-reg cpu d) (wrap 32 (sext 16 h1))))
  0)

(definsn videocore add32-imm16 "1011 01 s:5 d:5"
  (:asm "add32" d s)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc) (type u16 h1))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (vc4-set-reg cpu d (wrap 32 (+ (vc4-reg cpu s) (sext 16 h1)))))
  0)

(definsn videocore lea-pc32 "1011 1111 111 d:5"
  (:asm "lea32" d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc) (type u16 h1))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (vc4-set-reg cpu d (wrap 32 (+ pc (sext 16 h1)))))
  0)

(definsn videocore cond32-alu "1100 0 op:6 d:5"
  (:asm "cond32" op d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2))))
         (a  (logand (ash h1 -11) 31))
         (cc (logand (ash h1 -7) 15))
         (is-imm (/= (logand (ash h1 -6) 1) 0)))
    (declare (type u32 pc) (type u16 h1) (type u8 a cc))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (when (vc4-cond-p (vc4-sr cpu) cc)
      (let ((rhs (if is-imm (wrap 32 (sext 6 (logand h1 63))) (vc4-reg cpu (logand h1 31)))))
        (declare (type u32 rhs))
        (vc4-alu-exec cpu op d (vc4-reg cpu a) rhs))))
  0)

(definsn videocore cond32-fpu "1100 100 fop:4 d:5"
  (:asm "fpu32" fop d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2))))
         (a  (logand (ash h1 -11) 31))
         (cc (logand (ash h1 -7) 15))
         (is-imm (/= (logand (ash h1 -6) 1) 0)))
    (declare (type u32 pc) (type u16 h1) (type u8 a cc))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (when (vc4-cond-p (vc4-sr cpu) cc)
      (let ((rhs (if is-imm (vc4-float6 (logand h1 63)) (vc4-reg cpu (logand h1 31)))))
        (declare (type u32 rhs))
        (vc4-fpu-exec cpu fop d (vc4-reg cpu a) rhs))))
  0)

(definsn videocore cond32-fcvt "1100 1010 0 sub:2 d:5"
  (:asm "fcvt32" sub d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2))))
         (a  (logand (ash h1 -11) 31))
         (cc (logand (ash h1 -7) 15))
         (is-imm (/= (logand (ash h1 -6) 1) 0)))
    (declare (type u32 pc) (type u16 h1) (type u8 a cc))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (when (vc4-cond-p (vc4-sr cpu) cc)
      (let ((sh (if is-imm (sext 6 (logand h1 63)) (sext 32 (vc4-reg cpu (logand h1 31))))))
        (declare (type (signed-byte 32) sh))
        (vc4-fcvt-exec cpu sub d (vc4-reg cpu a) sh))))
  0)

(definsn videocore mov-pr "1100 1100 000 d:5"
  (:asm "movp" d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc) (type u16 h1))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (setf (aref (vc4-cpu-preg cpu) d) (vc4-reg cpu (logand h1 31))))
  0)

(definsn videocore mov-rp "1100 1100 001 d:5"
  (:asm "movrp" d)
  (let* ((pc (vc4-cpu-pc cpu))
         (h1 (vc4-rd16 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc) (type u16 h1))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4)))
    (vc4-set-reg cpu d (aref (vc4-cpu-preg cpu) (logand h1 31))))
  0)

;;; ---- 48-bit Scalar Instructions (#xE000 <= h0 < #xF000) ---------------------------------

(definsn videocore j48 "1110 0000 0000 0000"
  (:asm "j48")
  (let* ((pc (vc4-cpu-pc cpu))
         (w32 (vc4-rd32 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc w32))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 6)))
    (vc4-set-reg cpu 31 w32))
  0)

(definsn videocore b48 "1110 0001 0000 0000"
  (:asm "b48")
  (let* ((pc (vc4-cpu-pc cpu))
         (w32 (vc4-rd32 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc w32))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 6)))
    (vc4-set-reg cpu 31 (wrap 32 (+ pc w32))))
  0)

(definsn videocore jl48 "1110 0010 0000 0000"
  (:asm "jl48")
  (let* ((pc (vc4-cpu-pc cpu))
         (w32 (vc4-rd32 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc w32))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 6)))
    (vc4-set-reg cpu 26 (vc4-cpu-npc cpu))
    (vc4-set-reg cpu 31 w32))
  0)

(definsn videocore bl48 "1110 0011 0000 0000"
  (:asm "bl48")
  (let* ((pc (vc4-cpu-pc cpu))
         (w32 (vc4-rd32 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc w32))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 6)))
    (vc4-set-reg cpu 26 (vc4-cpu-npc cpu))
    (vc4-set-reg cpu 31 (wrap 32 (+ pc w32))))
  0)

(definsn videocore lea-pc48 "1110 0101 000 d:5"
  (:asm "lea48" d)
  (let* ((pc (vc4-cpu-pc cpu))
         (w32 (vc4-rd32 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc w32))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 6)))
    (vc4-set-reg cpu d (wrap 32 (+ pc w32))))
  0)

(definsn videocore ld-st-off27-r "1110 0110 ww:2 st:1 d:5"
  (:asm "ld-st48-r" ww st d)
  (let* ((pc (vc4-cpu-pc cpu))
         (w32 (vc4-rd32 (wrap 32 (+ pc 2))))
         (s (logand (ash w32 -27) 31))
         (off27 (sext 27 (logand w32 #x07FFFFFF)))
         (addr (wrap 32 (+ (vc4-reg cpu s) off27))))
    (declare (type u32 pc w32 addr) (type u8 s) (type (signed-byte 32) off27))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 6)))
    (if (/= st 0)
        (vc4-store-w cpu d ww addr)
        (vc4-set-reg cpu d (vc4-load-w ww addr))))
  0)

(definsn videocore ld-st-off27-pc "1110 0111 ww:2 st:1 d:5"
  (:asm "ld-st48-pc" ww st d)
  (let* ((pc (vc4-cpu-pc cpu))
         (w32 (vc4-rd32 (wrap 32 (+ pc 2))))
         (off27 (sext 27 (logand w32 #x07FFFFFF)))
         (addr (wrap 32 (+ pc off27))))
    (declare (type u32 pc w32 addr) (type (signed-byte 32) off27))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 6)))
    (if (/= st 0)
        (vc4-store-w cpu d ww addr)
        (vc4-set-reg cpu d (vc4-load-w ww addr))))
  0)

(definsn videocore alu48 "1110 10 op:5 d:5"
  (:asm "alu48" op d)
  (let* ((pc (vc4-cpu-pc cpu))
         (w32 (vc4-rd32 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc w32))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 6)))
    (vc4-alu-exec cpu op d (vc4-reg cpu d) w32))
  0)

(definsn videocore add48 "1110 11 s:5 d:5"
  (:asm "add48" d s)
  (let* ((pc (vc4-cpu-pc cpu))
         (w32 (vc4-rd32 (wrap 32 (+ pc 2)))))
    (declare (type u32 pc w32))
    (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 6)))
    (vc4-set-reg cpu d (wrap 32 (+ (vc4-reg cpu s) w32))))
  0)

;;; ---- Decoder, Executor, Step, Run, Start & Reset ----------------------------------------

(defun vc4-illegal (cpu insn)
  (declare (type vc4-cpu cpu) (type u16 insn))
  (let ((pc (vc4-cpu-pc cpu)))
    (declare (type u32 pc))
    (cond
      ((< insn #x8000) (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 2))))
      ((< insn #xE000) (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 4))))
      ((< insn #xF000) (setf (vc4-cpu-npc cpu) (wrap 32 (+ pc 6))))))
  (vc4-raise cpu +exc-illegal+))

(define-decoder vc4-decode videocore)
(define-executor vc4-execute videocore :illegal vc4-illegal)

(defun vc4-step (cpu)
  "Execute one VideoCore IV scalar instruction (16, 32, or 48 bits)."
  (declare (type vc4-cpu cpu))
  (if (/= (vc4-cpu-stop cpu) 0)
      0
      (let* ((pc (vc4-cpu-pc cpu))
             (h0 (vc4-rd16 pc)))
        (declare (type u32 pc) (type u16 h0))
        (setf (vc4-cpu-exc cpu) 0)
        (vc4-execute cpu h0)
        (when (= (vc4-cpu-exc cpu) 0)
          (setf (vc4-cpu-pc cpu) (vc4-cpu-npc cpu)))
        0)))

(defun vc4-run (cpu n)
  "Run up to N scalar instructions on CPU, returning steps executed."
  (declare (type vc4-cpu cpu) (type u32 n))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k n) (= (vc4-cpu-stop cpu) 0))
          do (vc4-step cpu) (setq k (1+ k)))
    k))

(defun vc4-start (cpu &optional (pc 0))
  "Reset CPU state and begin execution at PC."
  (declare (type vc4-cpu cpu) (type u32 pc))
  (vc4-reset cpu)
  (setf (vc4-cpu-pc cpu) (wrap 32 pc)
        (vc4-cpu-npc cpu) (wrap 32 pc))
  0)

(defun vc4-reset (cpu)
  "Zero all VideoCore IV registers, SR, P registers, and execution state."
  (declare (type vc4-cpu cpu))
  (dotimes (i 32)
    (setf (aref (vc4-cpu-r cpu) i) 0
          (aref (vc4-cpu-preg cpu) i) 0))
  (setf (vc4-cpu-pc cpu) 0
        (vc4-cpu-npc cpu) 0
        (vc4-cpu-exc cpu) 0
        (vc4-cpu-exc-vec cpu) 0
        (vc4-cpu-stop cpu) 0)
  0)
