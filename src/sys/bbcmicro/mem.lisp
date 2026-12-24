;;;; mem.lisp - BBC Micro SHEILA I/O, IC32 slow bus (SN76489), dual 6522 VIAs & 6502 bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map:
;;;;   0000h-7FFFh  32 KiB Main RAM
;;;;   8000h-BFFFh  16 KiB Sideways ROM bank (FE30h ROMSEL; falls back to RAM when absent)
;;;;   C000h-FBFFh  MOS OS ROM (or HLE RAM when --os not loaded)
;;;;   FC00h-FEFFh  FRED / JIM / SHEILA I/O:
;;;;                  FE00h-FE07h  MC6845 CRTC
;;;;                  FE20h-FE2Fh  Video ULA
;;;;                  FE30h-FE3Fh  Sideways ROMSEL
;;;;                  FE40h-FE5Fh  System 6522 VIA (VSync CA1 IRQ, IC32 slow bus -> SN76489)
;;;;                  FE60h-FE7Fh  User 6522 VIA
;;;;   FF00h-FFFFh  MOS OS vectors (or HLE RAM vectors)

(in-package :sys.bbcmicro)

(defun bbc-update-irq ()
  "drive 6502 IRQ from System VIA and User VIA"
  (setf (m6502-irq *cpu*)
        (if (or (= (via-irq-p *sys-via*) 1) (= (via-irq-p *usr-via*) 1)) 1 0))
  nil)

(defun bbc-ic32-write (pb)
  "update IC32 addressable latch from System VIA Port B (bit 3=value, bits 2..0=bit index)"
  (declare (type u8 pb))
  (let* ((bit (logand pb 7))
         (val (if (logbitp 3 pb) 1 0))
         (mask (ash 1 bit))
         (prev *ic32*))
    (declare (type u8 bit val mask prev))
    (if (= val 1)
        (setq *ic32* (logior *ic32* mask))
        (setq *ic32* (logand *ic32* (logxor #xFF mask))))
    ;; Bit 0 active-low strobe writes System VIA Port A output to SN76489 PSG
    (when (and (= bit 0) (= val 0) (logbitp 0 prev))
      (sn-write (via-out-a *sys-via*))))
  nil)

;;; ---- the 6502 bus -----------------------------------------------------------------------------

(declaim (notinline bbc-tick-cycle))
(defun bbc-tick-cycle () nil)

(defbusmap bbc (:bits 16 :sizes (8) :open #xFF :peek ((8 bbc-peek8) (8 isa.m6502::m6502-bus-peek8))
                :for ((isa.m6502::m6502-bus :before (bbc-tick-cycle))))
  (marks     #x0000 #x8000 :write (mark-picture-page *vram-marks* 256 a) :also t)   ; the picture reads this half
  (ram       #x0000 #x8000 :ram +ram+)
  (srom      #x8000 #x4000 :rom +srom+ :wraps *srom-size* :when (and (= *romsel* 15) (> *srom-size* 0)))
  ;; SHEILA.  The CRTC: the register's number at the even addresses (reads 0), its value at the odd ones
  (crtc-data (:decode #xFFF9 #xFE01) :read (crtc-read-data) :write (crtc-write-data v))
  (crtc-addr #xFE00 #x08   :read 0 :write (crtc-write-addr v))
  (vula      #xFE20 #x10   :mirror 2 :write (vula-write off v))
  (romsel    #xFE30 #x10   :value *romsel* :store-mask #x0F :access :wo)
  ;; a write of the System VIA's port B goes on to the IC32 latch
  (sys-orb   (:decode #xFFEF #xFE40) :read (via-read *sys-via* 0) :write (via-write *sys-via* 0 v)
                           :after-write (bbc-ic32-write (via-out-b *sys-via*)) :after (bbc-update-irq))
  (sys-via   #xFE40 #x20   :mirror #x10 :read (via-read *sys-via* off) :write (via-write *sys-via* off v)
                           :after (bbc-update-irq))
  (usr-via   #xFE60 #x20   :mirror #x10 :read (via-read *usr-via* off) :write (via-write *usr-via* off v)
                           :after (bbc-update-irq))
  ;; FRED, JIM and the rest of SHEILA
  (io-gap    #xFC00 #x300  :read #xFF :write :ignored)
  (under-os  #x8000 #x8000 :ram (+ +ram+ #x8000) :access :wo :when (= *os-size* 0))
  (os        #xC000 #x4000 :rom +osrom+ :wraps *os-size* :when (> *os-size* 0))
  (high      #x8000 #x8000 :ram (+ +ram+ #x8000) :access :ro))
