;;;; mem.lisp - Apple II soft-switches (C000h-C0FFh), Language Card, and 6502 bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.apple2)

(declaim (type u8 *kbd-latch* *pb0* *pb1* *pb2* *lc-read-ram* *lc-write-ram*))

(defparameter *kbd-latch* 0)
(defparameter *pb0* 0)
(defparameter *pb1* 0)
(defparameter *pb2* 0)
(defparameter *lc-read-ram* 1)
(defparameter *lc-write-ram* 1)

(defun apple2-io-power-on ()
  (setq *kbd-latch* 0 *pb0* 0 *pb1* 0 *pb2* 0
        *lc-read-ram* (if (> *rom-size* 0) 0 1)
        *lc-write-ram* 1)
  nil)

(defun apple2-key-push (ascii)
  "latch 7-bit ASCII key with bit 7 strobe set for C000h readback"
  (declare (type u8 ascii))
  (setq *kbd-latch* (logior #x80 (logand ascii #x7F)))
  nil)

(defun apple2-pad-set (player mask)
  "map abstract host pad MASK buttons A/B to Apple II pushbuttons PB0/PB1 (C061h/C062h)"
  (declare (type u8 player) (type u16 mask))
  (when (= player 0)
    (setq *pb0* (if (logbitp 0 mask) #x80 0)
          *pb1* (if (logbitp 1 mask) #x80 0)
          *pb2* (if (logbitp 2 mask) #x80 0)))
  nil)

(defun a2-softswitch (off is-write)
  "handle C000h-C0FFh soft-switch access at offset OFF"
  (declare (type u8 off is-write))
  (cond
    ((<= off #x0F) *kbd-latch*)
    ((<= off #x1F) (setq *kbd-latch* (logand *kbd-latch* #x7F)) *kbd-latch*)
    ((and (>= off #x30) (<= off #x3F)) (apple2-speaker-toggle) 0)
    ((= off #x50) (setq *sw-text* 0) 0)
    ((= off #x51) (setq *sw-text* 1) 0)
    ((= off #x52) (setq *sw-mixed* 0) 0)
    ((= off #x53) (setq *sw-mixed* 1) 0)
    ((= off #x54) (setq *sw-page2* 0) 0)
    ((= off #x55) (setq *sw-page2* 1) 0)
    ((= off #x56) (setq *sw-hires* 0) 0)
    ((= off #x57) (setq *sw-hires* 1) 0)
    ((= off #x61) *pb0*)
    ((= off #x62) *pb1*)
    ((= off #x63) *pb2*)
    ((and (>= off #x80) (<= off #x8F))
     ;; Language Card soft-switches (bits 1..0 select read/write RAM)
     (let ((mode (logand off 3)))
       (declare (type u8 mode))
       (setq *lc-read-ram* (if (or (= mode 0) (= mode 3)) 1 0)
             *lc-write-ram* (if (and (= is-write 0) (or (= mode 1) (= mode 3))) 1 0)))
     0)
    (t #xFF)))

(declaim (notinline apple2-tick-cycle))
(defun apple2-tick-cycle () nil)
;;; ---- the 6502 bus -----------------------------------------------------------------------------

(defbusmap apple2 (:bits 16 :sizes (8) :open #xFF :peek ((8 apple2-peek8) (8 isa.m6502::m6502-bus-peek8))
                   :for ((isa.m6502::m6502-bus :before (apple2-tick-cycle))))
  ;; what a line of the picture reads lies below 6000h
  (marks #x0000 #x6000 :write (mark-picture-page *vram-marks* 256 a) :also t)
  (ram   #x0000 #xC000 :ram +ram+)
  ;; C000h apart: the keyboard latch is read without effect, so a peek may
  (kbd   #xC000 1      :value *kbd-latch* :write :ignored)
  (io    #xC000 #x100  :read (a2-softswitch off 0) :write (a2-softswitch off 1))
  ;; the Language Card: what a read and what a write reach are two switches
  (rom   #xD000 #x3000 :rom +rom+ :wraps *rom-size* :when (and (= *lc-read-ram* 0) (> *rom-size* 0)))
  (lc-wr #xD000 #x3000 :ram (+ +ram+ #xD000) :access :wo :when (= *lc-write-ram* 1))
  (lc-rd #xD000 #x3000 :ram (+ +ram+ #xD000) :access :ro))
