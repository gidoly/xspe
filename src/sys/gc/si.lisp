;;;; si.lisp - the serial interface: four channels, their poll, the communication buffer, and the controllers on them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DOLPHIN] Source/Core/Core/HW/SI/SI.cpp and .h, SI_Device.cpp and
;;;; .h, SI_DeviceGCController.cpp and .h, InputCommon/GCPadStatus.h. The
;;;; registers at 0C006400h, 32 bits each:
;;;;
;;;;   00 + 0Ch n  SICnOUTBUF: the poll command (bits 16-23) and its two
;;;;               bytes, the first the analog mode
;;;;   04, 08 + 0Ch n  SICnINBUFH, SICnINBUFL: the last poll's 8 bytes; a
;;;;               read clears the channel's RDST
;;;;   30 SIPOLL   ENn (bits 7-4, channel 0 first), X and Y
;;;;   34 SICOMCSR TSTART (0), CHANNEL (1-2), INLNGTH (8-14), OUTLNGTH
;;;;               (16-22, 0 meaning 128), RDSTINTMSK (27), RDSTINT (28),
;;;;               COMERR (29), TCINTMSK (30), TCINT (31); RDSTINT and TCINT
;;;;               are cleared by a write of 1
;;;;   38 SISR     per channel (n = 0 in bits 24-29, 3 in bits 0-5): NOREP,
;;;;               COLL, OVRUN, UNRUN (cleared by a write of 1), WRST, RDST;
;;;;               WR (31)
;;;;   3C SIEXILK  kept as written
;;;;   80-FF       the communication buffer, 128 bytes
;;;;
;;;; A transfer (TSTART) sends OUTLNGTH bytes of the buffer to CHANNEL's
;;;; device, writes its answer at the buffer's start and is done at once
;;;; (TCINT; COMERR and the channel's NOREP when no device answers). The
;;;; poll runs at each field's end (vi.lisp): each channel whose EN is set
;;;; reads its controller into INBUFH and INBUFL and sets RDST, or NOREP
;;;; and ERRSTAT/ERRLATCH when none is there. The line to the PI is
;;;; RDSTINT (any RDST) with its mask, or TCINT with its mask. Not
;;;; described (a gap): the poll's X and Y (it is once a field), the
;;;; transfers' time, WR's copy of the output buffers on a vertical blank.
;;;;
;;;; A standard controller is on each channel whose HID slot is connected
;;;; (src/lib/hid.lisp: slot n for channel n), sampled at the poll and at a
;;;; transfer (HOST-HID-SAMPLE): its type #x0900 00, its origin (the sticks
;;;; centred), its state as SI_DeviceGCController.cpp packs it (INBUFH: the
;;;; buttons with PAD_USE_ORIGIN, then the stick's X and Y; INBUFL by the
;;;; analog mode). Which abstract control serves each of its controls is the
;;;; build's solve (GC-PAD below, DEFHID-PAD): A the south face button, B the
;;;; west, X the east, Y the north, START start, L and R the triggers (their
;;;; pressure the analog bytes), Z the right shoulder, the d-pad the d-pad, the
;;;; stick the left stick and the C stick the right, each Y up larger (256 -
;;;; the byte, at most 255: the centre #x80 stays #x80). The mapping is ours,
;;;; not the console's.

(in-package :sys.gc)

(declaim (type (simple-array (unsigned-byte 32) (12)) *si-chan*)
         (type (simple-array (unsigned-byte 32) (4)) *si-out-shadow*)
         (type (simple-array (unsigned-byte 8) (4)) *si-rumble*)
         (type (simple-array (unsigned-byte 8) (128)) *si-buffer*)
         (type u32 *si-poll* *si-csr* *si-sr* *si-exilk* *si-said*))
(defparameter *si-chan* (make-array 12 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *si-out-shadow* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *si-rumble* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *si-buffer* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *si-poll* 0)
(defparameter *si-csr* 0)
(defparameter *si-sr* 0)
(defparameter *si-exilk* 0)
(defparameter *si-said* 0)

(defun si-reset ()
  (dotimes (i 12) (setf (aref *si-chan* i) 0))
  (dotimes (i 4) (setf (aref *si-out-shadow* i) 0) (setf (aref *si-rumble* i) 0))
  (dotimes (i 128) (setf (aref *si-buffer* i) 0))
  (setq *si-poll* 0 *si-csr* 0 *si-sr* 0 *si-exilk* 0 *si-said* 0)
  nil)

;; channel n's bit k of SISR (k 0 UNRUN .. 5 RDST)
(defmacro si-sr-bit (n k) `(ash 1 (+ (* 8 (- 3 ,n)) ,k)))

(defun si-update-interrupts ()
  (let ((rdst 0))
    (declare (type u8 rdst))
    (dotimes (n 4) (when (/= (logand *si-sr* (si-sr-bit n 5)) 0) (setq rdst 1)))
    (setq *si-csr* (if (= rdst 1) (logior *si-csr* (ash 1 28)) (logandc2 *si-csr* (ash 1 28))))
    (pi-set +int-si+ (if (or (and (logbitp 28 *si-csr*) (logbitp 27 *si-csr*))
                             (and (logbitp 31 *si-csr*) (logbitp 30 *si-csr*)))
                         1 0)))
  nil)

;;; the controller on channel n

;; the standard controller's controls ([DOLPHIN] GCPadStatus.h's PAD_BUTTON_* and PAD_TRIGGER_* bits) at the
;; places of the controls of a dual-stick pad that a player's thumbs take for them (the frame of
;; *HID-CONTROLS*): A the large face button, B below and left of it, X to its right, Y above it
;; (*unverified*: the distances are the shape of the body, not measured); Z on the right shoulder, L and R the
;; analog triggers; the main stick the left stick, the C stick the right one
(defhid-pad gc-pad
  (left   :button  :place (-40 0)   :bit 0)
  (right  :button  :place (-20 0)   :bit 1)
  (down   :button  :place (-30 10)  :bit 2)
  (up     :button  :place (-30 -10) :bit 3)
  (z      :button  :place (30 -30)  :bit 4)
  (r      :trigger :place (30 -40)  :bit 5 :form :u8)
  (l      :trigger :place (-30 -40) :bit 6 :form :u8)
  (a      :button  :place (30 2)    :bit 8)
  (b      :button  :place (20 5)    :bit 9)
  (x      :button  :place (39 -2)   :bit 10)
  (y      :button  :place (28 -9)   :bit 11)
  (start  :button  :place (0 -5)    :bit 12 :role :start)
  (sx     :axis    :axis :x :place (-15 20) :form :u8)
  (sy     :axis    :axis :y :place (-15 20) :form :u8-up)
  (cx     :axis    :axis :x :place (15 20)  :form :u8)
  (cy     :axis    :axis :y :place (15 20)  :form :u8-up))

(defun pad-hi (n s)
  "INBUFH from channel N's sample S: the buttons with PAD_USE_ORIGIN, the stick's X and Y (up larger)"
  (declare (type u32 n) (type u64 s))
  (logior (ash (logior (hid-pad-buttons gc-pad s n) #x80) 16) (ash (hid-pad-axis gc-pad sx n s) 8)
          (hid-pad-axis gc-pad sy n s)))

(defun pad-lo (n s mode)
  "INBUFL in analog MODE from channel N's sample S: the C stick, the triggers, A and B's analog 0"
  (declare (type u32 n mode) (type u64 s))
  (let ((cx (hid-pad-axis gc-pad cx n s)) (cy (hid-pad-axis gc-pad cy n s))
        (tl (hid-pad-axis gc-pad l n s)) (tr (hid-pad-axis gc-pad r n s)))
    (declare (type u32 cx cy tl tr))
    (case mode
      (1 (logior (ash tr 8) (ash tl 16) (ash (ash cy -4) 24) (ash (ash cx -4) 28)))
      (2 (logior (ash (ash tr -4) 16) (ash (ash tl -4) 20) (ash (ash cy -4) 24) (ash (ash cx -4) 28)))
      (3 (logior tr (ash tl 8) (ash cy 16) (ash cx 24)))
      (4 (logior (ash cy 16) (ash cx 24)))
      (t (logior (ash (ash tr -4) 8) (ash (ash tl -4) 12) (ash cy 16) (ash cx 24))))))

(defun si-command (n len)
  "the command in the buffer's first LEN bytes to channel N's device, its answer at the buffer's start
   -> the answer's length, or 0 for none and -1 when no device answers"
  (declare (type u32 n len))
  (let ((s (host-hid-sample n)))
    (declare (type u64 s))
    (if (not (logbitp 32 s))
        -1
        (let ((cmd (aref *si-buffer* 0)))
          (cond ((or (= cmd #x00) (= cmd #xFF))
                 ;; the type, SI_GC_CONTROLLER's first 3 bytes; reset clears rumble state
                 (when (= cmd #xFF) (setf (aref *si-rumble* n) 0))
                 (setf (aref *si-buffer* 0) #x09 (aref *si-buffer* 1) 0 (aref *si-buffer* 2) 0)
                 3)
                ((= cmd #x40)
                 (let* ((mode (if (>= len 2) (logand (aref *si-buffer* 1) 7) 0))
                        (hi (pad-hi n s))
                        (lo (pad-lo n s mode)))
                   (declare (type u32 mode hi lo))
                   (when (>= len 3)
                     (setf (aref *si-rumble* n) (logand (aref *si-buffer* 2) 3)))
                   (dotimes (i 4)
                     (setf (aref *si-buffer* i) (ldb (byte 8 (- 24 (* 8 i))) hi)
                           (aref *si-buffer* (+ i 4)) (ldb (byte 8 (- 24 (* 8 i))) lo))))
                 8)
                ((or (= cmd #x41) (= cmd #x42))
                 ;; the origin: no buttons, both sticks centred, the triggers and the rest 0
                 (dotimes (i 10) (setf (aref *si-buffer* i) 0))
                 (setf (aref *si-buffer* 2) #x80 (aref *si-buffer* 3) #x80
                       (aref *si-buffer* 4) #x80 (aref *si-buffer* 5) #x80)
                 10)
                ((= cmd #x1D) 0)                    ; the game's ID: no answer
                (t (when (= (logand *si-said* 1) 0)
                     (setq *si-said* (logior *si-said* 1))
                     (say 1 "si: the controller's command " (hex cmd 2) " is not described: no answer"))
                   -1))))))

(declaim (type (simple-array (unsigned-byte 8) (10)) *si-saved*))
(defparameter *si-saved* (make-array 10 :element-type '(unsigned-byte 8) :initial-element 0))

(defun si-transfer ()
  (let* ((ch (logand (ash *si-csr* -1) 3))
         (in-len (+ 1 (logand (- (logand (ash *si-csr* -8) #x7F) 1) #x7F)))
         (out (+ 1 (logand (- (logand (ash *si-csr* -16) #x7F) 1) #x7F))))
    (declare (type u32 ch in-len out))
    ;; UNVERIFIED exact hardware partial-reply behavior: preserve SI_IOBUF bytes past INLNGTH
    (when (< in-len 10)
      (dotimes (i (- 10 in-len))
        (let ((idx (+ in-len i)))
          (declare (type u32 idx))
          (setf (aref *si-saved* idx) (aref *si-buffer* idx)))))
    (let ((r (si-command ch out)))
      (declare (type (signed-byte 32) r))
      (when (< in-len 10)
        (dotimes (i (- 10 in-len))
          (let ((idx (+ in-len i)))
            (declare (type u32 idx))
            (setf (aref *si-buffer* idx) (aref *si-saved* idx)))))
      (setq *si-csr* (logandc2 *si-csr* 1))
      (if (< r 0)
          (setq *si-csr* (logior *si-csr* (ash 1 29)) *si-sr* (logior *si-sr* (si-sr-bit ch 3)))
          (setq *si-csr* (logandc2 *si-csr* (ash 1 29))))
      (setq *si-csr* (logior *si-csr* (ash 1 31)))
      (si-update-interrupts)))
  nil)

(defun si-poll-field ()
  "the poll at a field's end: commit pending WRST output buffers to shadow, then each enabled channel read"
  ;; UNVERIFIED against live games: commit pending WRST output buffers on vblank poll
  (dotimes (n 4)
    (when (/= (logand *si-sr* (si-sr-bit n 4)) 0)
      (setf (aref *si-out-shadow* n) (aref *si-chan* (* 3 n)))
      (setq *si-sr* (logandc2 *si-sr* (si-sr-bit n 4)))))
  (dotimes (n 4)
    (when (logbitp (- 7 n) *si-poll*)
      ;; the latest the console reads the controller: its slot sampled here
      (let ((s (host-hid-sample n)))
        (declare (type u64 s))
        (if (logbitp 32 s)
            (setf (aref *si-rumble* n) (logand (aref *si-chan* (* 3 n)) 3)
                  (aref *si-chan* (+ 1 (* 3 n))) (pad-hi n s)
                  (aref *si-chan* (+ 2 (* 3 n))) (pad-lo n s (logand (ash (aref *si-chan* (* 3 n)) -8) 7))
                  *si-sr* (logior *si-sr* (si-sr-bit n 5)))
            (setf (aref *si-chan* (+ 1 (* 3 n))) (logior (aref *si-chan* (+ 1 (* 3 n))) #xC0000000)
                  *si-sr* (logior *si-sr* (si-sr-bit n 3)))))))
  (si-update-interrupts)
  nil)

(defun si-read32 (off)
  (declare (type u32 off))
  (cond ((and (< off #x30) (= (mod off 4) 0))
         (let ((n (floor off #x0C)) (r (floor (mod off #x0C) 4)))
           (declare (type u32 n r))
           (when (> r 0)
             (setq *si-sr* (logandc2 *si-sr* (si-sr-bit n 5)))
             (si-update-interrupts))
           (aref *si-chan* (+ (* 3 n) r))))
        ((= off #x30) *si-poll*)
        ((= off #x34) *si-csr*)
        ((= off #x38) *si-sr*)
        ((= off #x3C) *si-exilk*)
        ((and (>= off #x80) (< off #x100) (= (mod off 4) 0))
         (let ((i (- off #x80)))
           (declare (type u32 i))
           (logior (ash (aref *si-buffer* i) 24) (ash (aref *si-buffer* (+ i 1)) 16)
                   (ash (aref *si-buffer* (+ i 2)) 8) (aref *si-buffer* (+ i 3)))))
        (t (io-unknown +dev-si+ off 32 0 0) 0)))

(defun si-write32 (off v)
  (declare (type u32 off v))
  (cond ((and (< off #x30) (= (mod off 4) 0))
         (let ((n (floor off #x0C)) (r (floor (mod off #x0C) 4)))
           (declare (type u32 n r))
           (setf (aref *si-chan* (+ (* 3 n) r)) v)
           (when (= r 0)
             (setq *si-sr* (logior *si-sr* (si-sr-bit n 4))))))
        ((= off #x30) (setq *si-poll* v))
        ((= off #x34)
         ;; CHANNEL, the lengths and the masks as written; RDSTINT and TCINT written 1 cleared
         (setq *si-csr* (logior (logand v (logior #x6 (ash #x7F 8) (ash #x7F 16) (ash 1 27) (ash 1 30)))
                                (logand *si-csr* (logior 1 (ash 1 28) (ash 1 29) (ash 1 31)))))
         (when (logbitp 31 v) (setq *si-csr* (logandc2 *si-csr* (ash 1 31))))
         (when (logbitp 0 v) (setq *si-csr* (logior *si-csr* 1)) (si-transfer))
         (si-update-interrupts))
        ((= off #x38)
         ;; the error bits written 1 cleared; WR (bit 31): copy each channel's output buffer to shadow, WRST 0
         ;; (UNVERIFIED against live games)
         (dotimes (n 4)
           (setq *si-sr* (logandc2 *si-sr* (logand v (* (si-sr-bit n 0) #xF)))))
         (when (logbitp 31 v)
           (dotimes (n 4)
             (setf (aref *si-out-shadow* n) (aref *si-chan* (* 3 n))))
           (setq *si-sr* (logandc2 *si-sr* (logior (si-sr-bit 0 4) (si-sr-bit 1 4) (si-sr-bit 2 4)
                                                   (si-sr-bit 3 4)))))
         (setq *si-sr* (logandc2 *si-sr* (ash 1 31))))
        ((= off #x3C) (setq *si-exilk* v))
        ((and (>= off #x80) (< off #x100) (= (mod off 4) 0))
         (let ((i (- off #x80)))
           (declare (type u32 i))
           (setf (aref *si-buffer* i) (ldb (byte 8 24) v) (aref *si-buffer* (+ i 1)) (ldb (byte 8 16) v)
                 (aref *si-buffer* (+ i 2)) (ldb (byte 8 8) v) (aref *si-buffer* (+ i 3)) (ldb (byte 8 0) v))))
        (t (io-unknown +dev-si+ off 32 1 v)))
  nil)
