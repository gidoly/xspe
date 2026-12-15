;;;; state.lisp - the Xstormy16 state: 16-bit GPRs (r14=PSW, r15=SP), 24-bit PC, PSW flags, exceptions, memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.xstormy16)

(defstruct (xstormy16 (:conc-name xstormy16-))
  (gr (make-array 16 :element-type '(unsigned-byte 16) :initial-element 0)
      :type (simple-array (unsigned-byte 16) (16)))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8))
  (faddr 0 :type (unsigned-byte 32))
  (stop 0 :type (unsigned-byte 8)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun st-prop (key)
    "The build's model's property KEY."
    (model-prop (isa-model 'xstormy16) key))

  (defun st-model-has (feature)
    "Does the build's configuration have option FEATURE?"
    (model-has-all (isa-model 'xstormy16) (list feature)))

  (defun st-model-value (key) (st-prop key)))

(defun xstormy16-psw (cpu)
  (declare (type xstormy16 cpu))
  (aref (xstormy16-gr cpu) 14))

(defregs xstormy16
  (gr :count 16 :width 16 :role :gpr))

(defconstant +psw-z8+  0)
(defconstant +psw-z16+ 1)
(defconstant +psw-cy+  2)
(defconstant +psw-hc+  3)
(defconstant +psw-ov+  4)
(defconstant +psw-pt+  5)
(defconstant +psw-s+   6)

(defmacro psw-reg () `(reg gr 14))
(defmacro sp-reg () `(reg gr 15))
(defmacro psw-flag (bit) `(logand (ash (psw-reg) (- ,bit)) 1))
(defmacro rpsw-num () `(logand (ash (psw-reg) -12) #xF))

(defun st-parity8 (v)
  "Even parity bit (0/1) of low 16 bits of V (matching xstormy16.cpu parity)."
  (declare (type (unsigned-byte 32) v))
  (let ((x (logxor (logand v #xFF) (logand (ash v -8) #xFF))))
    (setq x (logxor x (ash x -4)))
    (setq x (logxor x (ash x -2)))
    (setq x (logxor x (ash x -1)))
    (logand (logxor x 1) 1)))

(defun st-basic-psw (val ws)
  (declare (type (unsigned-byte 16) val) (type (unsigned-byte 8) ws))
  (let* ((z8 (if (= (logand val #xFF) 0) 1 0))
         (z16 (if (= val 0) 2 0))
         (pt (ash (st-parity8 val) 5))
         (sbit (if (/= ws 0) (ash (logand (ash val -15) 1) 6) (ash (logand (ash val -7) 1) 6))))
    (declare (type (unsigned-byte 16) z8 z16 pt sbit))
    (logior z8 z16 pt sbit)))

(defmacro set-psw-basic (idx val ws)
  `(let ((v (wrap 16 ,val)) (i ,idx))
     (set-reg gr i v)
     (set-reg gr 14 (logior (logand (reg gr 14) #x0F9C) (ash i 12) (st-basic-psw v ,ws)))))

(defmacro set-psw-nowrite (idx val ws)
  `(let ((v (wrap 16 ,val)) (i ,idx))
     (set-reg gr 14 (logior (logand (reg gr 14) #x0F9C) (ash i 12) (st-basic-psw v ,ws)))))

(defmacro set-psw-carry (idx val carry ws)
  `(let ((v (wrap 16 ,val)) (c (logand ,carry 1)) (i ,idx))
     (set-reg gr i v)
     (set-reg gr 14 (logior (logand (reg gr 14) #x0F98) (ash c 2) (ash i 12) (st-basic-psw v ,ws)))))

(defmacro set-psw-add (idx a b c)
  `(let* ((aa (wrap 16 ,a))
          (bb (wrap 16 ,b))
          (cc (logand ,c 1))
          (sum (+ aa bb cc))
          (v (wrap 16 sum))
          (cy (if (> sum #xFFFF) 4 0))
          (ov (if (and (= (logand aa #x8000) (logand bb #x8000))
                       (/= (logand aa #x8000) (logand v #x8000)))
                  16 0))
          (hc (if (> (+ (logand aa #xF) (logand bb #xF) cc) #xF) 8 0))
          (i ,idx))
     (set-reg gr i v)
     (set-reg gr 14 (logior (logand (reg gr 14) #x0F80) (st-basic-psw v 1) ov cy hc (ash i 12)))))

(defmacro set-psw-sub (idx a b c &optional (write t))
  `(let* ((aa (wrap 16 ,a))
          (bb (wrap 16 ,b))
          (cc (logand ,c 1))
          (sub (+ bb cc))
          (v (wrap 16 (- aa sub)))
          (cy (if (< aa sub) 4 0))
          (ov (if (and (/= (logand aa #x8000) (logand bb #x8000))
                       (/= (logand aa #x8000) (logand v #x8000)))
                  16 0))
          (hc (if (< (logand aa #xF) (+ (logand bb #xF) cc)) 8 0))
          (i ,idx))
     ,@(when write `((set-reg gr i v)))
     (set-reg gr 14 (logior (logand (reg gr 14) #x0F80) (st-basic-psw v 1) ov cy hc (ash i 12)))))

(defun st-cond-p (cond4 psw)
  "Evaluate Xstormy16 4-bit branch condition COND4 against 16-bit PSW."
  (declare (type (unsigned-byte 4) cond4) (type (unsigned-byte 16) psw))
  (let ((z8 (logand psw 1))
        (z16 (logand (ash psw -1) 1))
        (cy (logand (ash psw -2) 1))
        (ov (logand (ash psw -4) 1))
        (s (logand (ash psw -6) 1)))
    (declare (type (unsigned-byte 1) z8 z16 cy ov s))
    (case cond4
      (0 (= (logxor s ov) 0))
      (1 (= cy 0))
      (2 (/= (logxor s ov) 0))
      (3 (/= cy 0))
      (4 (and (= (logxor s ov) 0) (= z16 0)))
      (5 (and (= cy 0) (= z16 0)))
      (6 (or (/= (logxor s ov) 0) (/= z16 0)))
      (7 (or (/= cy 0) (/= z16 0)))
      (8 (= s 0))
      (9 (= ov 0))
      (10 (/= s 0))
      (11 (/= ov 0))
      (12 (= z8 0))
      (13 (= z16 0))
      (14 (/= z8 0))
      (t (/= z16 0)))))

(defcontrol xstormy16
  :pc (xstormy16-pc cpu)
  :npc (xstormy16-npc cpu)
  :addr-width 32
  :insn-bytes :variable
  :rel-base :pc)

(defexceptions xstormy16
  :place (xstormy16-exc cpu)
  :record ((:address (xstormy16-faddr cpu) 32))
  :exit (return-from st-sem 0)
  :kinds ((:illegal 1) (:syscall 2) (:break 3) (:divide-error 4)))

(defmem xstormy16 :order :little :addr-width 32)

(defmacro with-ea ((a n addr) &body body)
  "Bind A to effective 24-bit address from ADDR (word-aligned for 16/32-bit)."
  (if (= n 8)
      `(let ((,a (wrap 24 ,addr))) ,@body)
      `(let ((,a (logandc2 (wrap 24 ,addr) 1))) ,@body)))
