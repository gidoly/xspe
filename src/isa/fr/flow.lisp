;;;; src/isa/fr/flow.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.fr)

;; ---------------------------------------------------------------------------
;; Non-delayed branches, calls, interrupts
;; ---------------------------------------------------------------------------

(definsn fr jmp "10010111 0000 ri:4"
    (:asm "jmp")
    (:doc "Non-delayed jump to address in register.")
    (setf (fr-npc cpu) (logand (reg gpr ri) #xFFFFFFFE)))

(definsn fr call12 "11010 rel11:11"
    (:asm "call12")
    (:doc "Non-delayed call with 11-bit signed relative displacement.")
    (setf (fr-rp cpu) (fr-npc cpu))
    (setf (fr-npc cpu)
          (logand (+ (fr-npc cpu) (* 2 (sext 11 rel11))) #xFFFFFFFE)))

(definsn fr callr "10010111 0001 ri:4"
    (:asm "callr")
    (:doc "Non-delayed call to address in register.")
    (setf (fr-rp cpu) (fr-npc cpu))
    (setf (fr-npc cpu) (logand (reg gpr ri) #xFFFFFFFE)))

(definsn fr ret "10010111 0010 0000"
    (:asm "ret")
    (:doc "Non-delayed return from subroutine.")
    (setf (fr-npc cpu) (logand (fr-rp cpu) #xFFFFFFFE)))

(definsn fr int_u8 "00011111 u8:8"
    (:asm "int_u8")
    (:doc "Software interrupt with 8-bit vector index.")
    (let ((vec (mem 32 (wrap 32 (+ (fr-tbr cpu) #x3FC (- (* 4 u8)))))))
      (if (and (= u8 #xFF) (= vec 0))
          (setf (fr-stop cpu) 1)
          (progn
            (fr-push-ssp cpu (fr-ps cpu))
            (fr-push-ssp cpu (fr-npc cpu))
            (fr-set-ps cpu (logand (fr-ps cpu) (lognot #x30)))
            (setf (fr-npc cpu) (logand vec #xFFFFFFFE))))))

(definsn fr inte "10011111 0011 0000"
    (:asm "inte")
    (:doc "Enable interrupts: push state, set interrupt level to 4.")
    (fr-push-ssp cpu (fr-ps cpu))
    (fr-push-ssp cpu (fr-npc cpu))
    (fr-set-ps cpu (logand (fr-ps cpu) (lognot #x20)))
    (fr-set-ilm cpu 4)
    (setf (fr-npc cpu)
          (logand (mem 32 (wrap 32 (+ (fr-tbr cpu) #x3D8))) #xFFFFFFFE)))

(definsn fr reti "10010111 0011 0000"
    (:asm "reti")
    (:doc "Return from interrupt: pop PS and PC from shadow stack.")
    (let ((ret-pc (fr-pop-ssp cpu))
          (ret-ps (fr-pop-ssp cpu)))
      (fr-set-ps cpu ret-ps)
      (setf (fr-npc cpu) (logand ret-pc #xFFFFFFFE))))

(definsn fr bcc "1110 cc:4 rel8:8"
    (:asm "bcc")
    (:doc "Non-delayed conditional branch with 8-bit signed displacement.")
    (when (fr-cond-p cpu cc)
      (setf (fr-npc cpu)
            (logand (+ (fr-npc cpu) (* 2 (sext 8 rel8))) #xFFFFFFFE))))

;; ---------------------------------------------------------------------------
;; Delayed branches, calls
;; ---------------------------------------------------------------------------

(definsn fr jmp_d "10011111 0000 ri:4"
    (:asm "jmp_d")
    (:doc "Delayed jump to address in register.")
    (setf (fr-ds-active cpu) 1)
    (setf (fr-ds-target cpu) (logand (reg gpr ri) #xFFFFFFFE)))

(definsn fr call12_d "11011 rel11:11"
    (:asm "call12_d")
    (:doc "Delayed call with 11-bit signed relative displacement.")
    (setf (fr-rp cpu) (wrap 32 (+ (fr-npc cpu) 2)))
    (setf (fr-ds-active cpu) 1)
    (setf (fr-ds-target cpu)
          (logand (+ (fr-npc cpu) (* 2 (sext 11 rel11))) #xFFFFFFFE)))

(definsn fr callr_d "10011111 0001 ri:4"
    (:asm "callr_d")
    (:doc "Delayed call to address in register.")
    (setf (fr-rp cpu) (wrap 32 (+ (fr-npc cpu) 2)))
    (setf (fr-ds-active cpu) 1)
    (setf (fr-ds-target cpu) (logand (reg gpr ri) #xFFFFFFFE)))

(definsn fr ret_d "10011111 0010 0000"
    (:asm "ret_d")
    (:doc "Delayed return from subroutine.")
    (setf (fr-ds-active cpu) 1)
    (setf (fr-ds-target cpu) (logand (fr-rp cpu) #xFFFFFFFE)))

(definsn fr bcc_d "1111 cc:4 rel8:8"
    (:asm "bcc_d")
    (:doc "Delayed conditional branch with 8-bit signed displacement.")
    (when (fr-cond-p cpu cc)
      (setf (fr-ds-active cpu) 1)
      (setf (fr-ds-target cpu)
            (logand (+ (fr-npc cpu) (* 2 (sext 8 rel8))) #xFFFFFFFE))))

;; ---------------------------------------------------------------------------
;; NOP & Resource/Coprocessor stubs
;; ---------------------------------------------------------------------------

(definsn fr nop "10011111 1010 0000"
    (:asm "nop")
    (:doc "No operation.")
    nil)

(definsn fr ldres "10111100 ---- ----"
    (:asm "ldres")
    (:doc "Load from resource register (undescribed).")
    (raise :undescribed))

(definsn fr stres "10111101 ---- ----"
    (:asm "stres")
    (:doc "Store to resource register (undescribed).")
    (raise :undescribed))

(definsn fr copop "10011111 11-- ----"
    (:asm "copop")
    (:doc "Coprocessor operation (32-bit instruction, undescribed).")
    (fr-next-u16 cpu)
    (raise :undescribed))
