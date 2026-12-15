;;;; state.lisp - NEC uCOM-4 architectural state, RAM/ports, stack, control and exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ucom4)

(defstruct (ucom4 (:conc-name ucom4-))
  (acc 0 :type (unsigned-byte 8))
  (dpl 0 :type (unsigned-byte 8))
  (dph 0 :type (unsigned-byte 8))
  (carry 0 :type (unsigned-byte 8))
  (carry-s 0 :type (unsigned-byte 8))
  (timer-f 0 :type (unsigned-byte 8))
  (int-f 0 :type (unsigned-byte 8))
  (inte-f 0 :type (unsigned-byte 8))
  (skip 0 :type (unsigned-byte 8))
  (pc 0 :type (unsigned-byte 16))
  (npc 0 :type (unsigned-byte 16))
  (prev-op 0 :type (unsigned-byte 8))
  (stack (make-array 3 :element-type '(unsigned-byte 16) :initial-element 0)
         :type (simple-array (unsigned-byte 16) (3)))
  (ram (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
       :type (simple-array (unsigned-byte 8) (128)))
  (port-in (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
           :type (simple-array (unsigned-byte 8) (16)))
  (port-out (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
            :type (simple-array (unsigned-byte 8) (16)))
  (exc 0 :type (unsigned-byte 8))
  (stop 0 :type (unsigned-byte 8)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun uc-prop (key)
    (model-prop (isa-model 'ucom4) key))
  (defun uc-model-has (feature)
    (model-has-all (isa-model 'ucom4) (list feature)))
  (defun uc-model-value (key)
    (uc-prop key)))

(defcontrol ucom4
  :pc (ucom4-pc cpu)
  :npc (ucom4-npc cpu)
  :addr-width 16
  :insn-bytes :variable
  :rel-base :pc)

(defexceptions ucom4
  :place (ucom4-exc cpu)
  :exit (return-from uc-sem 0)
  :kinds ((:illegal 1)))

(defmem ucom4 :order :little :addr-width 16)

(defconstant +uc-reg-x+ 0)
(defconstant +uc-reg-y+ 1)
(defconstant +uc-reg-r+ 2)
(defconstant +uc-reg-s+ 3)
(defconstant +uc-reg-w+ 4)
(defconstant +uc-reg-z+ 5)
(defconstant +uc-reg-f+ 6)

(defconstant +uc-port-a+ 0)
(defconstant +uc-port-b+ 1)
(defconstant +uc-port-c+ 2)
(defconstant +uc-port-d+ 3)
(defconstant +uc-port-e+ 4)

(defmacro uc-dp-addr ()
  `(logand (logior (ash (logand (ucom4-dph cpu) ,(uc-prop :dph-mask)) 4)
                   (logand (ucom4-dpl cpu) #xF))
           ,(uc-prop :data-mask)))

(defmacro uc-ram-r ()
  `(logand (aref (ucom4-ram cpu) (uc-dp-addr)) #xF))

(defmacro uc-ram-w (val)
  `(setf (aref (ucom4-ram cpu) (uc-dp-addr)) (logand ,val #xF)))

(defmacro uc-push-stack (val)
  (let ((levels (uc-prop :stack-levels)))
    (if (> levels 1)
        `(progn
           (setf (aref (ucom4-stack cpu) 2) (aref (ucom4-stack cpu) 1))
           (setf (aref (ucom4-stack cpu) 1) (aref (ucom4-stack cpu) 0))
           (setf (aref (ucom4-stack cpu) 0) (logand ,val ,(uc-prop :prg-mask))))
        `(setf (aref (ucom4-stack cpu) 0) (logand ,val ,(uc-prop :prg-mask))))))

(defmacro uc-pop-stack ()
  (let ((levels (uc-prop :stack-levels)))
    (if (> levels 1)
        `(let ((r (logand (aref (ucom4-stack cpu) 0) ,(uc-prop :prg-mask))))
           (setf (aref (ucom4-stack cpu) 0) (aref (ucom4-stack cpu) 1))
           (setf (aref (ucom4-stack cpu) 1) (aref (ucom4-stack cpu) 2))
           (setf (aref (ucom4-stack cpu) 2) 0)
           r)
        `(let ((r (logand (aref (ucom4-stack cpu) 0) ,(uc-prop :prg-mask))))
           (setf (aref (ucom4-stack cpu) 0) 0)
           r))))

(defmacro uc43-reg-r (idx)
  `(logand (aref (ucom4-ram cpu) (- ,(uc-prop :data-mask) ,idx)) #xF))

(defmacro uc43-reg-w (idx val)
  `(setf (aref (ucom4-ram cpu) (- ,(uc-prop :data-mask) ,idx)) (logand ,val #xF)))
