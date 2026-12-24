;;;; mem.lisp - ZX Spectrum 48K memory map, ULA port FEh, keyboard matrix & Kempston joystick.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map:
;;;;   0000h-3FFFh   16 KiB ROM (read-only; writes ignored)
;;;;   4000h-57FFh   6 KiB screen bitmap RAM
;;;;   5800h-5AFFh   768 bytes colour attribute RAM
;;;;   5B00h-FFFFh   41.25 KiB Work RAM
;;;;
;;;; I/O ports:
;;;;   even ports (A0=0, standard FEh):
;;;;     W: border (bits 2..0), MIC (bit 3), EAR beeper (bit 4)
;;;;     R: 8x5 keyboard matrix selected by active-low A15..A8 (bits 4..0)
;;;;   port 1Fh (Kempston joystick):
;;;;     R: active-high bit 0=Right, 1=Left, 2=Down, 3=Up, 4=Fire

(in-package :sys.zxspec)

(declaim (type (simple-array u8 (8)) *zx-keys*)
         (type u8 *kempston*))

;; 8 keyboard half-rows (active-low bits 4..0; 1Fh = all released)
(defparameter *zx-keys* (make-array 8 :element-type 'u8 :initial-element #x1F))
(defparameter *kempston* 0)

(defun zx-io-power-on ()
  (dotimes (i 8) (setf (aref *zx-keys* i) #x1F))
  (setq *kempston* 0)
  nil)

(defun zx-key-row-set (row mask)
  "set active-low 5-bit key state MASK for half-row ROW (0..7)"
  (declare (type u8 row mask))
  (setf (aref *zx-keys* (logand row 7)) (logand mask #x1F))
  nil)

(defun zx-kempston-set (mask)
  "map generic host pad MASK (0=Fire, 4=Up, 5=Down, 6=Left, 7=Right) to Kempston byte"
  (declare (type u16 mask))
  (let ((k 0))
    (declare (type u8 k))
    (when (logbitp 7 mask) (setq k (logior k #x01))) ; Right
    (when (logbitp 6 mask) (setq k (logior k #x02))) ; Left
    (when (logbitp 5 mask) (setq k (logior k #x04))) ; Down
    (when (logbitp 4 mask) (setq k (logior k #x08))) ; Up
    (when (logbitp 0 mask) (setq k (logior k #x10))) ; Fire
    (setq *kempston* k))
  nil)

;; the ULA's read: each 0 bit of the port's high byte selects a half-row of the keyboard
(defun zx-ula-read (hi)
  (declare (type u8 hi))
  (let ((res #x1F))
    (declare (type u8 res))
    (dotimes (row 8)
      (when (not (logbitp row hi))
        (setq res (logand res (aref *zx-keys* row)))))
    (logior #xA0 (if (= *ula-ear* 1) #x40 0) res)))

;;; ---- Z80 bus (src/isa/z80/bus.lisp): 64 KiB of memory, and the ports ------------------------------

(defbusmap zx (:bits 16 :sizes (8) :open #xFF :peek (8 (8 isa.z80::z80-rec-peek8))
               :rom-p isa.z80::z80-rec-code-p :for ((isa.z80::z80-bus)))
  (rom #x0000 #x4000 :rom +rom+)
  (marks #x4000 #x1B00 :write (mark-picture-page *vram-marks* 256 off) :also t)   ; isa.zxula:+screen-bytes+
  (ram #x4000 #xC000 :ram (+ +ram+ #x4000)))

;; the ULA answers every even port, the Kempston joystick an odd one with its five low bits set
(defbusmap isa.z80::z80-io (:bits 16 :sizes (8) :open #xFF)
  (ula (:decode #x01 #x00) :read (zx-ula-read (ash a -8))
       :write (setq *ula-border* (logand v 7) *ula-mic* (ldb (byte 1 3) v) *ula-ear* (ldb (byte 1 4) v)))
  (kempston (:decode #x1F #x1F) :value *kempston* :access :ro))
