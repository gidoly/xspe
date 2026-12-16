;;;; hw.lisp - Virtual Boy 5-source IRQ mux, hardware timer, wait control and dual-D-pad gamepad.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :sys.vb)

;;; ---------------------------------------------------------------------------
;;; Interrupt controller (bit 0=input, 1=timer, 2=exp, 3=comm, 4=vip)
;;; ---------------------------------------------------------------------------

(defun vb-irq-set (src val)
  (declare (type u8 src val))
  (if (/= val 0)
      (setq *irq-pend* (logior *irq-pend* (ash 1 src)))
      (setq *irq-pend* (logandc2 *irq-pend* (ash 1 src))))
  nil)

(defun vb-pending-irq-level ()
  (cond ((logbitp 4 *irq-pend*) 4)
        ((logbitp 3 *irq-pend*) 3)
        ((logbitp 2 *irq-pend*) 2)
        ((logbitp 1 *irq-pend*) 1)
        ((logbitp 0 *irq-pend*) 0)
        (t #xFF)))

;;; ---------------------------------------------------------------------------
;;; Hardware Timer & Wait Control globals
;;; ---------------------------------------------------------------------------

(declaim (type u16 *tmr-reload*))
(defparameter *tmr-reload* 0)

(declaim (type u16 *tmr-count*))
(defparameter *tmr-count* 0)

(declaim (type u8 *tmr-ctrl*))
(defparameter *tmr-ctrl* 0)

(declaim (type u8 *tmr-zstat*))
(defparameter *tmr-zstat* 0)

(declaim (type u8 *wcr*))
(defparameter *wcr* 0)

;;; ---------------------------------------------------------------------------
;;; Timer helpers
;;; ---------------------------------------------------------------------------

(defun timer-period ()
  (if (logbitp 4 *tmr-ctrl*) 400 2000))

(defun timer-update-irq ()
  (vb-irq-set 1 (if (and (/= *tmr-zstat* 0) (logbitp 3 *tmr-ctrl*)) 1 0))
  nil)

(defun timer-event ()
  (when (logbitp 0 *tmr-ctrl*)
    (when (> *tmr-count* 0)
      (setq *tmr-count* (- *tmr-count* 1)))
    (when (= *tmr-count* 0)
      (setq *tmr-zstat* 1)
      (setq *tmr-count* *tmr-reload*)
      (timer-update-irq))
    (sched-in +ev-timer+ (timer-period)))
  nil)

;;; ---------------------------------------------------------------------------
;;; Gamepad HID mapping
;;; ---------------------------------------------------------------------------

(defhid-pad vb-pad
  (b       :button :place (30 10)   :bit 13)
  (a       :button :place (40 0)    :bit 14)
  (select  :button :place (-10 10)  :bit 3  :role :select)
  (start   :button :place (10 10)   :bit 4  :role :start)
  (up      :button :place (-30 -10) :bit 5)
  (down    :button :place (-30 10)  :bit 6)
  (left    :button :place (-40 0)   :bit 7)
  (right   :button :place (-20 0)   :bit 8)
  (l       :button :place (-30 -30) :bit 11)
  (r       :button :place (30 -30)  :bit 12)
  (rup     :button :place (15 10)  :bit 10)
  (rdown   :button :place (15 30)  :bit 0)
  (rleft   :button :place (5 20)   :bit 2)
  (rright  :button :place (25 20)  :bit 9))

(declaim (type u8 *pad-scr*))
(defparameter *pad-scr* 0)

(declaim (type u8 *pad-sdlr*))
(defparameter *pad-sdlr* 2)

(declaim (type u8 *pad-sdhr*))
(defparameter *pad-sdhr* 0)

(defun pad-latch ()
  (let ((s (host-hid-sample 0)))
    (declare (type u64 s))
    (let ((w (logior (hid-pad-buttons vb-pad s 0) 2)))
      (declare (type u32 w))
      (setq *pad-sdlr* (logand w #xFF))
      (setq *pad-sdhr* (logand (ash w -8) #xFF))))
  nil)

;;; ---------------------------------------------------------------------------
;;; Hardware reset / read / write
;;; ---------------------------------------------------------------------------

(defun hw-reset ()
  (setq *tmr-reload* 0)
  (setq *tmr-count* 0)
  (setq *tmr-ctrl* 0)
  (setq *tmr-zstat* 0)
  (setq *wcr* 0)
  (setq *pad-scr* 0)
  (setq *pad-sdlr* 2)
  (setq *pad-sdhr* 0)
  (vb-irq-set 1 0)
  nil)

(defun hw-read8 (pa)
  (declare (type u32 pa))
  (if (/= (logand pa 3) 0)
      0
      (case (logand pa #xFF)
        (#x10 *pad-sdlr*)
        (#x14 *pad-sdhr*)
        (#x18 (logand *tmr-count* #xFF))
        (#x1C (logand (ash *tmr-count* -8) #xFF))
        (#x20 (logior (logand *tmr-ctrl* #x19)
                      (if (/= *tmr-zstat* 0) 2 0)
                      #xE0))
        (#x24 (logior *wcr* #xFC))
        (#x28 (logior *pad-scr* #x4C))
        (t 0))))

(defun hw-write8 (pa v)
  (declare (type u32 pa) (type u8 v))
  (when (= (logand pa 3) 0)
    (case (logand pa #xFF)
      (#x18
       (setq *tmr-reload* (logior (logand *tmr-reload* #xFF00) v))
       (setq *tmr-count* *tmr-reload*))
      (#x1C
       (setq *tmr-reload* (logior (logand *tmr-reload* #x00FF) (ash v 8)))
       (setq *tmr-count* *tmr-reload*))
      (#x20
       (when (logbitp 2 v)
         (setq *tmr-zstat* 0))
       (let ((was-en (logand *tmr-ctrl* 1)))
         (declare (type u8 was-en))
         (setq *tmr-ctrl* (logand v #x19))
         (when (and (= was-en 0) (logbitp 0 *tmr-ctrl*))
           (sched-in +ev-timer+ (timer-period)))
         (timer-update-irq)))
      (#x24
       (setq *wcr* (logand v 3)))
      (#x28
       (setq *pad-scr* (logand v #xB1))
       (when (or (logbitp 2 v) (logbitp 7 v))
         (pad-latch)))))
  nil)
