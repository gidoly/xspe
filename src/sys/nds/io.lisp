;;;; io.lisp - the ARM9's registers at 04000000h: the keys, the interrupts, the divider, the square root, the IPC port, and where each other one goes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GBATEK's "DS I/O Map" *(unverified)*, as [SCARLETNX-NDS] src/nds/board/io.c
;;;; has it (the divider's and the FIFO's corner cases are melonDS's NDS.cpp
;;;; there). A register is a halfword here: a byte's write merges into it and
;;;; a word's is two halfwords, but for the ports that take a whole word (the
;;;; IPC send FIFO 04000188h, ROMCTRL 040001A4h, IME 04000208h) and the two
;;;; read ports (the IPC receive FIFO 04100000h, the card's data 04100010h).
;;;; The GPU's registers (04000000h-0400006Fh but DISPSTAT and VCOUNT,
;;;; 04001000h-0400106Fh, POWCNT1 04000304h, 04000320h-040006A3h) go to the
;;;; GPU's NDS-GPU-IO-READ and -WRITE as they come, at their width.
;;;;
;;;; The divider (DIVCNT 04000280h: bits 0-1 the mode, 32/32, 64/32, 64/64;
;;;; bit 14 a zero denominator; the operands at 04000290h and 04000298h, the
;;;; quotient and remainder at 040002A0h and 040002A8h) and the square root
;;;; (SQRTCNT 040002B0h: bit 0 a 64-bit operand; the result at 040002B4h, the
;;;; operand at 040002B8h) answer at once, never busy. A division by zero
;;;; gives what the hardware gives, as melonDS has it: the remainder is the
;;;; numerator, the quotient -1 (or +1 for a negative numerator), in the
;;;; 32-bit mode with its high word the other way round.
;;;;
;;;; The IPC port to the ARM7 (IPCSYNC 04000180h: bits 0-3 what the ARM7
;;;; shows, 8-11 what the ARM9 shows, 14 its interrupt on; IPCFIFOCNT
;;;; 04000184h: bit 0 the send FIFO empty, 1 full, 2 its interrupt, 3 its
;;;; clear, 8 the receive FIFO empty, 9 full, 10 its interrupt, 14 an error,
;;;; 15 the FIFOs on; its high half, 04000186h, reads 0 and keeps nothing: a
;;;; word's access reaches it). A word the ARM9 sends waits in the send FIFO (16
;;;; words) until the ARM7's side takes it (ARM7-SEND), +IPC-LATENCY+ bus
;;;; cycles after the one before it: the ARM7 is a CPU of its own that takes
;;;; an interrupt and serves the word, never in the same instant. A program's
;;;; thread that sends a request goes to sleep for its answer and lets the
;;;; others run, as on the console; an answer at once let none run (Animal
;;;; Crossing: Wild World's save reads, each done before the call that
;;;; started it looked, began again for ever). The words the ARM7 sends back
;;;; (NDS-IPC-REPLY) wait in the receive FIFO, 16 words and 48 more that the
;;;; console would hold on the ARM7's side.

(in-package :sys.nds)

;;; ---- the keys --------------------------------------------------------------------------------------

;; KEYINPUT (04000130h): 0 A, 1 B, 2 Select, 3 Start, 4 Right, 5 Left, 6 Up, 7 Down, 8 R, 9 L, a 0 bit
;; a key held; KEYCNT (04000132h): the keys of the keypad's interrupt, bit 14 on, bit 15 all of them (AND)
;; else any (OR). The ARM7's EXTKEYIN: 0 X, 1 Y, 6 the pen up, 7 the hinge closed (arm7/ reads it).
(declaim (type u16 *keyinput* *keycnt* *extkeyin* *touch-x* *touch-y*) (type u8 *touching*))
(defparameter *keyinput* #x3FF)
(defparameter *keycnt* 0)
(defparameter *extkeyin* #x7F)
(defparameter *touch-x* 0)               ; the pen on the lower screen, in its pixels
(defparameter *touch-y* 0)
(defparameter *touching* 0)

(defun keypad-irq-check ()
  (when (logbitp 14 *keycnt*)
    (let ((held (logand (logxor *keyinput* #x3FF) *keycnt* #x3FF)) (want (logand *keycnt* #x3FF)))
      (when (if (logbitp 15 *keycnt*) (and (/= want 0) (= held want)) (/= held 0))
        (board-irq-raise +irq-keypad+))))
  nil)

;; the DS's twelve buttons (KEYINPUT 4000130h bits 0-9, EXTKEYIN 4000136h bits 0-1 as bits 10-11,
;; active low) solved onto *HID-CONTROLS* (src/lib/hid.lisp)
(defhid-pad nds-pad
  (a      :button :place (40 0)    :bit 0 :low t)
  (b      :button :place (30 10)   :bit 1 :low t)
  (select :button :place (-10 -5)  :bit 2 :low t :role :select)
  (start  :button :place (10 -5)   :bit 3 :low t :role :start)
  (right  :button :place (-20 0)   :bit 4 :low t)
  (left   :button :place (-40 0)   :bit 5 :low t)
  (up     :button :place (-30 -10) :bit 6 :low t)
  (down   :button :place (-30 10)  :bit 7 :low t)
  (r      :button :place (30 -30)  :bit 8 :low t)
  (l      :button :place (-30 -30) :bit 9 :low t)
  (x      :button :place (30 -10)  :bit 10 :low t)
  (y      :button :place (20 0)    :bit 11 :low t))

(defun board-keys-update ()
  "the keys from the abstract HID state (slot 0) and the pen from HOST-POINTER, once a frame"
  (let* ((before *keyinput*) (s (host-hid-sample 0)) (p (host-pointer 0)) (k (hid-pad-buttons nds-pad s 0))
         (py (ldb (byte 16 0) p)) (px (ldb (byte 16 16) p)))
    (declare (type u16 before) (type u64 s p) (type u32 k py px))
    (setq *keyinput* (logand k #x3FF))
    (if (and (logbitp 32 p) (>= py #x8000))
        (setq *touching* 1 *touch-x* (min 255 (ash (* px 256) -16)) *touch-y* (min 191 (ash (* (- py #x8000) 384) -16)))
        (setq *touching* 0))
    (setq *extkeyin* (logior (ash (logand k #xC00) -10) #x3C (if (= *touching* 1) 0 #x40)))
    (keypad7-irq-check before))
  (keypad-irq-check)
  nil)

;;; ---- the divider and the square root -----------------------------------------------------------------

(declaim (type u16 *divcnt* *sqrtcnt*) (type u64 *div-numer* *div-denom* *div-quot* *div-rem* *sqrt-param*)
         (type u32 *sqrt-result*))
(defparameter *divcnt* 0)
(defparameter *sqrtcnt* 0)
(defparameter *div-numer* 0)
(defparameter *div-denom* 0)
(defparameter *div-quot* 0)
(defparameter *div-rem* 0)
(defparameter *sqrt-param* 0)
(defparameter *sqrt-result* 0)

(defun divide ()
  (setq *divcnt* (if (= *div-denom* 0) (logior *divcnt* #x4000) (logand *divcnt* (lognot #x4000))))
  (if (= (logand *divcnt* 3) 0)
      (let ((num (sext 32 (ldb (byte 32 0) *div-numer*))) (den (sext 32 (ldb (byte 32 0) *div-denom*))))
        (cond ((= den 0)
               (setq *div-quot* (if (< num 0) #xFFFFFFFF00000001 #x00000000FFFFFFFF) *div-rem* (wrap 64 num)))
              ((and (= num -2147483648) (= den -1)) (setq *div-quot* #x80000000 *div-rem* 0))
              (t (setq *div-quot* (wrap 64 (truncate num den)) *div-rem* (wrap 64 (rem num den))))))
      (let ((num (sext 64 *div-numer*))
            (den (if (= (logand *divcnt* 3) 2) (sext 64 *div-denom*) (sext 32 (ldb (byte 32 0) *div-denom*)))))
        (cond ((= den 0) (setq *div-quot* (if (< num 0) 1 #xFFFFFFFFFFFFFFFF) *div-rem* (wrap 64 num)))
              ((and (= num -9223372036854775808) (= den -1)) (setq *div-quot* #x8000000000000000 *div-rem* 0))
              (t (setq *div-quot* (wrap 64 (truncate num den)) *div-rem* (wrap 64 (rem num den)))))))
  nil)

(defun square-root ()
  "the integer square root, a bit at a time"
  (let ((v (if (logbitp 0 *sqrtcnt*) *sqrt-param* (ldb (byte 32 0) *sqrt-param*))) (root 0) (bit (ash 1 62)))
    (declare (type u64 v root bit))
    (loop while (> bit v) do (setq bit (ash bit -2)))
    (loop while (/= bit 0)
          do (if (>= v (+ root bit))
                 (setq v (- v (+ root bit)) root (+ (ash root -1) bit))
                 (setq root (ash root -1)))
             (setq bit (ash bit -2)))
    (setq *sqrt-result* (ldb (byte 32 0) root)))
  nil)

;;; ---- the IPC port ------------------------------------------------------------------------------------

(declaim (type u16 *ipcsync* *ipcfifocnt*) (type (simple-array u32 (64)) *ipc-recv*)
         (type u32 *ipc-at* *ipc-count* *ipc-last*) (type u64 *ipc-sent* *ipc-replied*))
(defparameter *ipcsync* 0)
(defparameter *ipcfifocnt* 0)
(defparameter *ipc-recv* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *ipc-at* 0)
(defparameter *ipc-count* 0)
(defparameter *ipc-last* 0)              ; what a read of the empty FIFO gives again
(defparameter *ipc-sent* 0)
(defparameter *ipc-replied* 0)

;; the bus cycles the ARM7 takes for a word the ARM9 sends: its interrupt's entry and its server's dispatch,
;; a guess *(unverified)* ([SCARLETNX-NDS] hle/pxi.c answers at once); the requests' own work (the save
;; memory's bus, the firmware's flash) is not timed
(defconstant +ipc-latency+ 512)
(declaim (type (simple-array u32 (16)) *ipc-send-q*) (type u32 *ipc-sq-at* *ipc-sq-count*))
(defparameter *ipc-send-q* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *ipc-sq-at* 0)
(defparameter *ipc-sq-count* 0)

(defun nds-ipc-reply (word)
  "a word from the ARM7 into the FIFO the ARM9 reads"
  (declare (type u32 word))
  (if (>= *ipc-count* 64)
      (when (once 2) (say 0 "nds: the ARM9 reads no answers of the ARM7: one is lost"))
      (progn
        (say 3 "ipc: the ARM7 answers " (hex word 8))
        (setf (aref *ipc-recv* (logand (+ *ipc-at* *ipc-count*) 63)) word)
        (setq *ipc-count* (+ *ipc-count* 1) *ipc-replied* (+ *ipc-replied* 1))
        (when (and (= *ipc-count* 1) (logbitp 10 *ipcfifocnt*)) (board-irq-raise +irq-ipc-recv+))))
  nil)

(defun nds-ipc-sync-in (v)
  "what the ARM7 shows in IPCSYNC's bits 0-3"
  (declare (type u16 v))
  (setq *ipcsync* (logior (logand *ipcsync* #xFFF0) (logand v 15)))
  nil)

(defun ipc-status ()
  (logior *ipcfifocnt* (cond ((= *ipc-sq-count* 0) 1) ((>= *ipc-sq-count* 16) 2) (t 0))
          (cond ((= *ipc-count* 0) #x100) ((>= *ipc-count* 16) #x200) (t 0))))

(defun ipc-recv-read ()
  (cond ((not (logbitp 15 *ipcfifocnt*)) *ipc-last*)
        ((= *ipc-count* 0) (setq *ipcfifocnt* (logior *ipcfifocnt* #x4000)) *ipc-last*)
        (t (setq *ipc-last* (aref *ipc-recv* *ipc-at*) *ipc-at* (logand (+ *ipc-at* 1) 63)
                 *ipc-count* (- *ipc-count* 1))
           *ipc-last*)))

(defun ipc-send (word)
  "a word into the send FIFO: the ARM7 takes it +IPC-LATENCY+ later (IPC-EVENT); a full FIFO's error"
  (declare (type u32 word))
  (when (logbitp 15 *ipcfifocnt*)
    (if (>= *ipc-sq-count* 16)
        (setq *ipcfifocnt* (logior *ipcfifocnt* #x4000))
        (progn
          (setq *ipc-sent* (+ *ipc-sent* 1))
          (say 3 "ipc: the ARM9 sends " (hex word 8) " at frame " (udec *frames*))
          (setf (aref *ipc-send-q* (logand (+ *ipc-sq-at* *ipc-sq-count*) 15)) word)
          (setq *ipc-sq-count* (+ *ipc-sq-count* 1))
          (when (= *ipc-sq-count* 1) (board-schedule +ev-ipc+ (+ *cycles* +ipc-latency+))))))
  nil)

(defun ipc-event ()
  "the ARM7 takes the oldest word of the send FIFO; the FIFO's interrupt when it is empty"
  (unless (= *ipc-sq-count* 0)
    (let ((w (aref *ipc-send-q* *ipc-sq-at*)))
      (setq *ipc-sq-at* (logand (+ *ipc-sq-at* 1) 15) *ipc-sq-count* (- *ipc-sq-count* 1))
      (arm7-send w)))
  (if (= *ipc-sq-count* 0)
      (when (logbitp 2 *ipcfifocnt*) (board-irq-raise +irq-ipc-send-empty+))
      (board-schedule +ev-ipc+ (+ *cycles* +ipc-latency+)))
  nil)

(defun ipcsync-say (v)
  (declare (type u16 v))
  (say 3 "ipc: IPCSYNC " (hex v 4) " at frame " (udec *frames*))
  nil)

(defun ipcfifocnt-write (nv)
  (declare (type u16 nv))
  (let* ((old *ipcfifocnt*) (err (logand old #x4000)))
    (declare (type u16 old err))
    (when (logbitp 3 nv) (setq *ipc-sq-at* 0 *ipc-sq-count* 0) (board-schedule +ev-ipc+ +ev-never+))
    (when (and (logbitp 2 nv) (not (logbitp 2 old)) (= *ipc-sq-count* 0)) (board-irq-raise +irq-ipc-send-empty+))
    (when (and (logbitp 10 nv) (not (logbitp 10 old)) (/= *ipc-count* 0)) (board-irq-raise +irq-ipc-recv+))
    (when (logbitp 14 nv) (setq err 0))
    (setq *ipcfifocnt* (logior (logand nv #x8404) err)))
  nil)

;;; ---- the rest -----------------------------------------------------------------------------------------

(declaim (type u8 *postflg*) (type u64 *io-unknown*))
(defparameter *postflg* 1)
(defparameter *io-unknown* 0)

(defun io-say-unknown (what off v)
  (declare (type u8 what) (type u32 off v))
  (setq *io-unknown* (+ *io-unknown* 1))
  (when (and (>= *fmt-verbose* 2) (< *io-unknown* 32))
    (if (= what 0)
        (say 2 "nds io: a read of the unknown register " (hex (+ #x04000000 off) 8))
        (say 2 "nds io: a write of " (hex v 4) " to the unknown register " (hex (+ #x04000000 off) 8))))
  nil)

;;; ---- the registers by their offsets ----------------------------------------------------------------
;;; READ16 and WRITE16 are the halfword registers: OFF even, a write's bits MASK of V. The ARM7's side (io7.lisp) reaches
;;; the card slot's by them while the slot is its own.

(defdevice nds-io :size #x2000 :width 16 :order :le :lanes t
  :rest (progn (io-say-unknown 0 off 0) 0)
  :rest-write ((io-say-unknown 1 off v)))

;; the lines' (lcd.lisp)
(defdevreg nds-io dispstat #x004 :place *dispstat*
  :fields ((flags 0 3 :ro) (irqs 3 3) (nothing 6 1 :ro) (match 7 9)))
(defdevreg nds-io vcount   #x006 :access :ro :read *vcount*)

;; the DMA channels' (dma.lisp) and their fill words
(defdevreg nds-io dma-src-l (#x0B0 :count 4 :stride 12) :place (ldb (byte 16 0) (aref *dma-src* i)))
(defdevreg nds-io dma-src-h (#x0B2 :count 4 :stride 12) :place (ldb (byte 16 16) (aref *dma-src* i)))
(defdevreg nds-io dma-dst-l (#x0B4 :count 4 :stride 12) :place (ldb (byte 16 0) (aref *dma-dst* i)))
(defdevreg nds-io dma-dst-h (#x0B6 :count 4 :stride 12) :place (ldb (byte 16 16) (aref *dma-dst* i)))
(defdevreg nds-io dma-cnt-l (#x0B8 :count 4 :stride 12) :place (ldb (byte 16 0) (aref *dma-cnt* i)))
(defdevreg nds-io dma-cnt-h (#x0BA :count 4 :stride 12) :access :ro :place (ldb (byte 16 16) (aref *dma-cnt* i))
  :write ((dma-control-write i (logior (ash v 16) (ldb (byte 16 0) (aref *dma-cnt* i))))))
(defdevreg nds-io dma-fill-l (#x0E0 :count 4 :stride 4) :place (ldb (byte 16 0) (aref *dma-fill* i)))
(defdevreg nds-io dma-fill-h (#x0E2 :count 4 :stride 4) :place (ldb (byte 16 16) (aref *dma-fill* i)))

;; the timers': the count is read, the reload written
(defdevreg nds-io timers (#x100 :count 8) :access :ro :place (timer-written (+ #x100 (* 2 i)))
  :read (timer-read (+ #x100 (* 2 i))) :moves t :write ((timer-write (+ #x100 (* 2 i)) v)))

;; the keypad
(defdevreg nds-io keyinput #x130 :access :ro :read *keyinput*)
(defdevreg nds-io keycnt   #x132 :place *keycnt* :write ((keypad-irq-check)))

;; the IPC port, to an ARM7 that runs its program (ipc.lisp) or to this file's
(defdevreg nds-io ipcsync-lle #x180 :when (= *arm7-lle* 1) :access :ro :place (ipc2-sync-read 0)
  :write ((ipcsync-say written) (ipc2-sync-write 0 v)))
(defdevreg nds-io ipcsync #x180 :access :ro :read *ipcsync*
  :write ((ipcsync-say written)
          (when (/= (logand mask #xFF00) 0)
            (setq *ipcsync* (logior (logand *ipcsync* #x000F) (logand v #x4F00)))
            (arm7-sync))))
;; the error bit (4000h) kept is no 1 written: a write to the other byte leaves it
(defdevreg nds-io ipcfifocnt-lle #x184 :when (= *arm7-lle* 1) :access :ro :place (aref *ipc2-cnt* 0) :read (ipc2-cnt-read 0)
  :write ((ipc2-cnt-write 0 (logior (logand v #xBFFF) (logand written #x4000)))))
(defdevreg nds-io ipcfifocnt #x184 :access :ro :place *ipcfifocnt* :read (ipc-status) :write ((ipcfifocnt-write v)))
(defdevreg nds-io ipcfifocnt-h #x186 :access :ro :read 0)

;; the card slot's: AUXSPI, ROMCTRL (its high half starts a command), the command's eight bytes (card.lisp, save.lisp)
(defdevreg nds-io auxspicnt  #x1A0 :access :ro :place *auxspicnt* :read (auxspicnt-read) :moves t :write ((auxspicnt-write v)))
(defdevreg nds-io auxspidata #x1A2 :access :ro :read (auxspidata-read) :moves t
  :write ((when (/= (logand mask #xFF) 0) (auxspidata-write (logand v #xFF)))))
(defdevreg nds-io romctrl-l  #x1A4 :place (ldb (byte 16 0) *romctrl*))
;; the start and the data flag kept (8080h) are no 1 written
(defdevreg nds-io romctrl-h  #x1A6 :access :ro :place (ldb (byte 16 16) *romctrl*)
  :write ((card-romctrl-write (logior (ldb (byte 16 0) *romctrl*) (ash (logand v (logior mask #x7F7F)) 16)))))
(defdevreg nds-io card-cmd   (#x1A8 :count 4) :access :ro
  :read (logior (aref *card-cmd* (* 2 i)) (ash (aref *card-cmd* (+ (* 2 i) 1)) 8))
  :write ((when (/= (logand mask #xFF) 0) (setf (aref *card-cmd* (* 2 i)) (ldb (byte 8 0) v)))
          (when (/= (logand mask #xFF00) 0) (setf (aref *card-cmd* (+ (* 2 i) 1)) (ldb (byte 8 8) v)))))
;; written only: the console's hardware does KEY2 on both ways, so nothing sees them
(defdevreg nds-io key2-seeds (#x1B0 :count 6) :access :ro :read 0)

;; the memories' and the interrupts'
(defdevreg nds-io exmemcnt #x204 :place *exmemcnt*)
(defdevreg nds-io ime      #x208 :place *ime* :keep 1)
(defdevreg nds-io ime-h    #x20A :access :ro :read 0)
(defdevreg nds-io ie-l     #x210 :place (ldb (byte 16 0) *ie*))
(defdevreg nds-io ie-h     #x212 :place (ldb (byte 16 16) *ie*))
(defdevreg nds-io if-l     #x214 :place (ldb (byte 16 0) *if*) :fields ((raised 0 16 :w1c)))
(defdevreg nds-io if-h     #x216 :place (ldb (byte 16 16) *if*) :fields ((raised 0 16 :w1c)))

;; the divider and the square root (their operands: NDS-OPERANDS); a write to a result is one to no register
(defdevreg nds-io divcnt     #x280 :place *divcnt* :fields ((mode 0 2) (by-zero 14 2 :ro)) :write ((divide)))
(defdevreg nds-io div-quot   (#x2A0 :count 4) :access :ro :read (ldb (byte 16 (* 16 i)) *div-quot*) :write ((io-say-unknown 1 off v)))
(defdevreg nds-io div-rem    (#x2A8 :count 4) :access :ro :read (ldb (byte 16 (* 16 i)) *div-rem*) :write ((io-say-unknown 1 off v)))
(defdevreg nds-io sqrtcnt    #x2B0 :place *sqrtcnt* :keep 1 :write ((square-root)))
(defdevreg nds-io sqrt-result (#x2B4 :count 2) :access :ro :read (ldb (byte 16 (* 16 i)) *sqrt-result*)
  :write ((io-say-unknown 1 off v)))

;; bit 0 stays once set
(defdevreg nds-io postflg #x300 :access :ro :place *postflg*
  :write ((setq *postflg* (logior (logand *postflg* 1) (logand v 3)))))

(define-device-access nds-io :read read16 :write write16 :parts (nds-io-part-read nds-io-part-write))

;; the operands, 64 bits each: OFF is the address's low six bits
(defdevice nds-operands :size #x40 :width 64 :order :le :lanes t)
(defdevreg nds-operands div-numer  #x10 :place *div-numer* :write ((divide)))
(defdevreg nds-operands div-denom  #x18 :place *div-denom* :write ((divide)))
(defdevreg nds-operands sqrt-param #x38 :place *sqrt-param* :write ((square-root)))
(define-device-access nds-operands :parts (nds-operands-part-read nds-operands-part-write))

;; 04000240h, a byte each: VRAMCNT_A..G, WRAMCNT, VRAMCNT_H, I
(defdevice nds-vramcnt :size 16 :width 8)
(defdevreg nds-vramcnt banks-ag (0 :count 7) :access :ro :read (aref *vramcnt* i) :write ((vramcnt-write i v)))
(defdevreg nds-vramcnt wramcnt  7 :place *wramcnt* :keep 3)
(defdevreg nds-vramcnt banks-hi (8 :count 2) :access :ro :read (aref *vramcnt* (+ 7 i)) :write ((vramcnt-write (+ 7 i) v)))
(define-device-access nds-vramcnt :parts (nds-vramcnt-part-read nds-vramcnt-part-write))

;;; ---- the window ------------------------------------------------------------------------------------------

(defmacro lle-p () "does the ARM7 run its program?" '(= *arm7-lle* 1))

(defun nds-gpu-reg-write (width addr value)
  "sync NDS-GX before rendering-engine register writes, then forward to NDS-GPU-IO-WRITE"
  (declare (type u8 width) (type u32 addr value))
  (let ((a (logand addr #xFFFFFF)))
    (declare (type u32 a))
    (when (or (and (>= a #x60) (< a #x64))
              (and (>= a #x304) (< a #x308))
              (and (>= a #x320) (< a #x3C0)))
      (nds-gx-sync)))
  (nds-gpu-io-write width addr value))

(defbusmap nds-io-map (:bits 24 :order :le :sizes (8 16 32) :aligned t :default (:read 0 :write nil))
  ;; the GPU's go to it at their width
  (engine-a-disp #x0000 4     :read (nds-gpu-io-read (* 8 bytes) (+ #x04000000 a)) :write (nds-gpu-io-write (* 8 bytes) (+ #x04000000 a) v))
  (engine-a      #x0008 #x68  :read (nds-gpu-io-read (* 8 bytes) (+ #x04000000 a)) :write (nds-gpu-reg-write (* 8 bytes) (+ #x04000000 a) v))
  (engine-b      #x1000 #x70  :read (nds-gpu-io-read (* 8 bytes) (+ #x04000000 a)) :write (nds-gpu-io-write (* 8 bytes) (+ #x04000000 a) v))
  (powcnt1       #x0304 2     :read (nds-gpu-io-read (* 8 bytes) (+ #x04000000 a)) :write (nds-gpu-reg-write (* 8 bytes) (+ #x04000000 a) v))
  (engine-3d     #x0320 #x384 :read (nds-gpu-io-read (* 8 bytes) (+ #x04000000 a)) :write (nds-gpu-reg-write (* 8 bytes) (+ #x04000000 a) v))
  ;; the card slot the ARM7's: the ARM9 reads 0 there and writes nothing (as [MELONDS] src/NDS.cpp's ARM9IORead)
  (card-shut      #x0001A0 16 :when (= (card-cpu) 1) :value 0 :write :ignored)
  (card-data-shut #x100010 1  :when (= (card-cpu) 1) :value 0 :write :ignored)
  ;; the ports that take a whole word
  (ipc-send-lle  #x000188 4 :sizes (32) :when (lle-p) :write (ipc2-send 0 v))
  (ipc-send      #x000188 4 :sizes (32) :write (ipc-send v))
  (romctrl       #x0001A4 4 :sizes (32) :write (card-romctrl-write v))
  (vramcnt       #x000240 10 :width 8 :read nds-vramcnt-part-read :write nds-vramcnt-part-write)
  (div-operands  #x000290 16 :width 16 :read (nds-operands-part-read a bytes) :write (nds-operands-part-write a bytes v))
  (sqrt-operand  #x0002B8 8  :width 16 :read (nds-operands-part-read a bytes) :write (nds-operands-part-write a bytes v))
  (registers     #x000000 #x2000 :width 16 :read nds-io-part-read :write nds-io-part-write)
  (ipc-recv-lle  #x100000 1 :when (lle-p) :read (ipc2-recv 0))
  (ipc-recv      #x100000 1 :read (ipc-recv-read))
  (card-data     #x100010 1 :read (card-data-read))
  (debug-port    #xFFFA1C 1 :write (debug-char 0 (logand v #xFF))))

(defun io-read (width a)
  "WIDTH bits of the register at A (04xxxxxxh)"
  (declare (type u8 width) (type u32 a))
  (case width (8 (nds-io-map-read8 a)) (16 (nds-io-map-read16 a)) (t (nds-io-map-read32 a))))

(defun io-write (width a v)
  "WIDTH bits of V to the register at A"
  (declare (type u8 width) (type u32 a v))
  (case width (8 (nds-io-map-write8 a (logand v #xFF))) (16 (nds-io-map-write16 a (logand v #xFFFF))) (t (nds-io-map-write32 a v)))
  nil)

;;; ---- no$gba's debug port --------------------------------------------------------------------------------
;;; A character a write at 04FFFA1Ch, its low byte (no$gba's "Char Out", GBATEK "Debug Messages"
;;; *(unverified)*): homebrew's log (calico's and libnds' nocashWrite), which no$gba prints and a console
;;; ignores. The board says it a line at a time, "nds: debug: " and the line, at its line feed or at 4095
;;; characters (+DEBUG-STORE+ holds it): a report's line (Amberlith's longest, about 460) stays whole. Each CPU
;;; keeps its own line (CPU 0 the ARM9; 1 the ARM7, said as "nds: arm7 debug: "), so the two never mix.

(declaim (type (simple-array u32 (2)) *debug-len*))
(defparameter *debug-len* (make-array 2 :element-type 'u32 :initial-element 0))

(defun debug-say (cpu)
  (declare (type u8 cpu))
  (let ((n (aref *debug-len* cpu)))
    (if (= cpu 0)
        (say 0 "nds: debug: " (text +debug-store+ n))
        (say 0 "nds: arm7 debug: " (text (+ +debug-store+ #x1000) n))))
  (setf (aref *debug-len* cpu) 0)
  nil)

(defun debug-char (cpu c)
  "CPU writes the character C to the debug port"
  (declare (type u8 cpu) (type u32 c))
  (if (= c 10)
      (debug-say cpu)
      (let ((n (aref *debug-len* cpu)))
        (mem-write 8 (+ +debug-store+ (* cpu #x1000) n) c)
        (setf (aref *debug-len* cpu) (+ n 1))
        (when (= n 4094) (debug-say cpu))))
  nil)

(defun io-reset ()
  (setq *keyinput* #x3FF *keycnt* 0 *extkeyin* #x7F *touching* 0 *divcnt* 0 *sqrtcnt* 0 *div-numer* 0
        *div-denom* 0 *div-quot* 0 *div-rem* 0 *sqrt-param* 0 *sqrt-result* 0 *ipcsync* 0 *ipcfifocnt* 0
        *ipc-at* 0 *ipc-count* 0 *ipc-last* 0 *ipc-sq-at* 0 *ipc-sq-count* 0 *exmemcnt* #xE880 *exmemcnt7* 0 *postflg* 1 *ime* 0 *ie* 0 *if* 0 *wramcnt* 3)
  (dotimes (c 2) (setf (aref *debug-len* c) 0))
  nil)
