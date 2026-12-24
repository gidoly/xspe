;;;; mem.lisp - Amstrad CPC 128 KiB RAM/ROM banking, PPI/PSG bridge, and Z80 I/O decode.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Z80 I/O decode (high-byte address lines):
;;;;   A15=0, A14=1 (7Fxx): Gate Array write
;;;;   A14=0 (BCxx-BFxx):   MC6845 CRTC (BCxx addr W, BDxx data W, BExx/BFxx data R)
;;;;   A13=0 (DFxx):        Upper ROM select
;;;;   A11=0 (F4xx-F7xx):   Intel 8255A PPI (F4=Port A PSG, F5=Port B VSync, F6=Port C PSG ctrl/kbd, F7=Ctrl)

(in-package :sys.cpc)

(declaim (type (simple-array u8 (16)) *cpc-keys*)
         (type u8 *cpc-urom-sel*))

(defparameter *cpc-keys* (make-array 16 :element-type 'u8 :initial-element #xFF))
(defparameter *cpc-urom-sel* 0)

(defun cpc-io-power-on ()
  (dotimes (i 16) (setf (aref *cpc-keys* i) #xFF))
  (setq *cpc-urom-sel* 0)
  ;; PPI Port B: bit 0 = VSync, bits 3..1 = 111 (Amstrad), bit 4 = 1 (50 Hz), bits 7..5 = 1
  (ppi-set-in 1 #xFE)
  (ppi-set-in 0 #xFF)
  (ay-set-port-a #xFF)
  nil)

(defun cpc-key-row-set (row mask)
  (declare (type u8 row mask))
  (setf (aref *cpc-keys* (logand row #x0F)) mask)
  nil)

(defun cpc-pad-set (player mask)
  "map abstract host pad MASK to CPC joystick row 9 (active-low: 0=Up,1=Down,2=Left,3=Right,4=Fire1,5=Fire2)"
  (declare (type u8 player) (type u16 mask))
  (when (= player 0)
    (let ((j #xFF))
      (declare (type u8 j))
      (when (logbitp 4 mask) (setq j (logand j #xFE)))
      (when (logbitp 5 mask) (setq j (logand j #xFD)))
      (when (logbitp 6 mask) (setq j (logand j #xFB)))
      (when (logbitp 7 mask) (setq j (logand j #xF7)))
      (when (logbitp 0 mask) (setq j (logand j #xEF)))
      (when (logbitp 1 mask) (setq j (logand j #xDF)))
      (setf (aref *cpc-keys* 9) j)))
  nil)

(defun cpc-ram-mark (page off)
  "byte OFF of the RAM's 16 KiB page PAGE is written: a line of the picture may read it"
  (declare (type u8 page) (type u32 off))
  (when (< page 4) (mark-picture-page *vram-marks* 256 (+ (* page #x4000) off)))
  nil)

;;; ---- the Gate Array's RAM banking --------------------------------------------------------------

(defun cpc-ram-page (bank)
  "the 16 KiB page of the 128 KiB RAM that the CPU's window BANK (0..3) shows, under *GA-MMR* bits 2..0"
  (declare (type u8 bank))
  (let ((cfg (logand *ga-mmr* 7)))
    (declare (type u8 cfg))
    (case cfg
      (0 bank)
      (1 (if (= bank 3) 7 bank))
      (2 (+ 4 bank))
      (3 (case bank (1 3) (3 7) (t bank)))
      (4 (if (= bank 1) 4 bank))
      (5 (if (= bank 1) 5 bank))
      (6 (if (= bank 1) 6 bank))
      (t (if (= bank 1) 7 bank)))))

(defun cpc-psg-bus-update ()
  "service AY-3-8912 bus control driven by PPI Port C bits 7..6 (BDIR, BC1)"
  (let* ((pc (ppi-out-c))
         (op (ash pc -6))
         (krow (logand pc #x0F)))
    (declare (type u8 pc op krow))
    (ay-set-port-a (aref *cpc-keys* krow))
    (case op
      (3 (ay-write-addr (ppi-out-a)))
      (2 (ay-write-data (ppi-out-a)))
      (1 (ppi-set-in 0 (ay-read-data)))
      (t nil)))
  nil)

(defun cpc-update-irq ()
  (setf (z80-irq *cpu*) *ga-irq-req*)
  nil)

;;; ---- the memory map: CPC-READ8, -WRITE8, the Z80's bus, the recompiler's view ------------------

;; a ROM lies over the RAM for reads only: a write goes to the RAM under it
(defbusmap cpc (:bits 16 :sizes (8) :open #xFF :peek ((8 isa.z80::z80-rec-peek8)) :rom-p isa.z80::z80-rec-code-p
                :for ((isa.z80::z80-bus)))
  (lower #x0000 #x4000 :rom +lrom+ :wraps *lrom-size* :when (and (not (logbitp 2 *ga-rmr*)) (> *lrom-size* 0)))
  (upper #xC000 #x4000 :rom +urom+ :wraps *urom-size*
         :when (and (not (logbitp 3 *ga-rmr*)) (= *cpc-urom-sel* 0) (> *urom-size* 0)))
  ;; the picture reads the base 64 KiB, pages 0 to 3
  (marks #x0000 #x4000 :count 4 :also t :write (cpc-ram-mark (cpc-ram-page i) off))
  (ram0  #x0000 #x4000 :ram +ram+ :from (* (cpc-ram-page 0) #x4000))
  (ram1  #x4000 #x4000 :ram +ram+ :from (* (cpc-ram-page 1) #x4000))
  (ram2  #x8000 #x4000 :ram +ram+ :from (* (cpc-ram-page 2) #x4000))
  (ram3  #xC000 #x4000 :ram +ram+ :from (* (cpc-ram-page 3) #x4000)))

;;; ---- the Z80's ports, decoded by the high address lines ----------------------------------------

(defun cpc-ga-write (v)
  (declare (type u8 v))
  (ga-write v)
  (when (logbitp 7 v) (isa.z80::z80-rec-invalidate))
  nil)

(defun cpc-urom-select (v)
  (declare (type u8 v))
  (setq *cpc-urom-sel* v)
  (isa.z80::z80-rec-invalidate)
  nil)

(defun cpc-ppi-a-read ()
  (cpc-psg-bus-update)
  (ppi-read 0))

(defun cpc-ppi-b-read ()
  (ppi-set-in 1 (logior #xFE (crtc-vsync-p)))
  (ppi-read 1))

(defun cpc-ppi-write (port v)
  "a write of the PPI's port A, C or control: the sound chip's bus is served after it"
  (declare (type u32 port) (type u8 v))
  (ppi-write port v)
  (cpc-psg-bus-update))

;; one port can select several chips: a write reaches each (:also), a read the first
(defbusmap isa.z80::z80-io (:bits 16 :sizes (8) :open #xFF)
  (gate-array (:decode #xC000 #x4000) :write (cpc-ga-write v) :also t)
  (crtc-addr  (:decode #x4300 #x0000) :write (crtc-write-addr v) :also t)
  (crtc-data  (:decode #x4300 #x0100) :write (crtc-write-data v) :also t)
  (crtc-read  (:decode #x4200 #x0200) :read (crtc-read-data))
  (upper-rom  (:decode #x2000 #x0000) :write (cpc-urom-select v) :also t)
  (ppi-b      (:decode #x0B00 #x0100) :read (cpc-ppi-b-read) :write (ppi-write 1 v))
  (ppi-a      (:decode #x0B00 #x0000) :read (cpc-ppi-a-read) :write (cpc-ppi-write 0 v))
  (ppi-c-ctl  (:decode #x0800 #x0000) :read (ppi-read (logand (ash a -8) 3))
              :write (cpc-ppi-write (logand (ash a -8) 3) v)))
