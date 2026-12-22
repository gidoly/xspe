;;;; y2r.lisp - y2r:u, the Y2R engine's service: its configuration, its streams, its conversions and their end.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After ScarletNX's src/3ds/services/y2r.c ([SCARLETNX], ported from
;;;; Azahar's core/hle/service/cam/y2r_u.cpp at a4b335e, Copyright 2015-2024
;;;; Citra Emulator Project / Azahar Emulator Project, GPL-2.0-or-later):
;;;; its answers and its checks. The engine (../y2r.lisp) converts at
;;;; StartConversion, at once; the end event is signaled Azahar's least
;;;; time later (MinY2RDelay, 50000 ARM11 cycles: one game's intro needs
;;;; it), whether the application asked for the interrupt or not. A
;;;; conversion the engine does not take, or whose streams are not mapped,
;;;; is not done: said once, the end never comes. The dithering weights are
;;;; kept and not used, as in Azahar.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::y2r" :services ("y2r:u") :commands ())

(defconstant +y2r-out-of-range+ #xE0E053FD)   ; OutOfRange, CAM, InvalidArgument, Usage
(defconstant +y2r-invalid-enum+ #xE0E053ED)   ; InvalidEnumValue
(defconstant +y2r-delay-ticks+ 50000)          ; MinY2RDelay

(declaim (type u32 *y2r-event* *y2r-spacial* *y2r-temporal* *y2r-interrupt* *y2r-refused*)
         (type u64 *y2r-done*)
         (type (simple-array u32 (4)) *y2r-yuyv*)
         (type (simple-array u32 (16)) *y2r-dither*))
(defparameter *y2r-event* 0)
(defparameter *y2r-spacial* 0)
(defparameter *y2r-temporal* 0)
(defparameter *y2r-interrupt* 0)
(defparameter *y2r-refused* 0)
(defparameter *y2r-done* 0)                      ; the tick the running conversion ends at, 0 for none
(defparameter *y2r-yuyv* (make-array 4 :element-type 'u32 :initial-element 0)) ; the YUYV stream's address, unit, gap
(defparameter *y2r-dither* (make-array 16 :element-type 'u32 :initial-element 0))

(defun y2r-reset ()
  (setq *y2r-event* 0 *y2r-spacial* 0 *y2r-temporal* 0 *y2r-interrupt* 0 *y2r-refused* 0 *y2r-done* 0
        *y2r-in* 0 *y2r-out* 0 *y2r-rotation* 0 *y2r-block* 0 *y2r-width* 1024 *y2r-lines* 1024 *y2r-alpha* 0)
  (dotimes (k 4) (setf (aref *y2r-addr* k) 0 (aref *y2r-unit* k) 0 (aref *y2r-gap* k) 0 (aref *y2r-yuyv* k) 0))
  (dotimes (k 8) (setf (aref *y2r-coef* k) 0))
  (dotimes (k 16) (setf (aref *y2r-dither* k) 0))
  nil)

(defun y2r-event ()
  (when (= *y2r-event* 0) (setq *y2r-event* (event-new 0)))
  *y2r-event*)

;; SetInputLineWidth and SetInputLines as Azahar checks them (1024 lines is "keep the last")
(defun y2r-set-width (w)
  (declare (type u32 w))
  (if (or (= w 0) (> w 1024) (/= (mod w 8) 0)) +y2r-out-of-range+ (progn (setq *y2r-width* w) +ok+)))
(defun y2r-set-lines (n)
  (declare (type u32 n))
  (if (or (= n 0) (> n 1024)) +y2r-out-of-range+ (progn (unless (= n 1024) (setq *y2r-lines* n)) +ok+)))
(defun y2r-set-standard (k)
  (declare (type u32 k))
  (if (>= k 4) +y2r-invalid-enum+ (progn (dotimes (i 8) (setf (aref *y2r-coef* i) (y2r-standard k i))) +ok+)))

;; the one-word settings and their getters: input format, output format, rotation, block alignment,
;; spacial dithering, temporal dithering, the transfer-end interrupt (odd: set, even: get)
(defun y2r-field (k)
  (declare (type u32 k))
  (case k (0 *y2r-in*) (1 *y2r-out*) (2 *y2r-rotation*) (3 *y2r-block*) (4 *y2r-spacial*) (5 *y2r-temporal*)
    (otherwise *y2r-interrupt*)))
(defun y2r-set-field (k v)
  (declare (type u32 k v))
  (let ((b (logand v #xFF)))
    (case k (0 (setq *y2r-in* b)) (1 (setq *y2r-out* b)) (2 (setq *y2r-rotation* b)) (3 (setq *y2r-block* b))
      (4 (setq *y2r-spacial* b)) (5 (setq *y2r-temporal* b)) (otherwise (setq *y2r-interrupt* b))))
  nil)
(defctr-raw-command "xspe::ctr::y2r" #x1 (1 0) (y2r-set-field 0 (in 1)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x2 (2 0) (out 2 (y2r-field 0)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x3 (1 0) (y2r-set-field 1 (in 1)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x4 (2 0) (out 2 (y2r-field 1)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x5 (1 0) (y2r-set-field 2 (in 1)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x6 (2 0) (out 2 (y2r-field 2)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x7 (1 0) (y2r-set-field 3 (in 1)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x8 (2 0) (out 2 (y2r-field 3)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x9 (1 0) (y2r-set-field 4 (in 1)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #xA (2 0) (out 2 (y2r-field 4)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #xB (1 0) (y2r-set-field 5 (in 1)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #xC (2 0) (out 2 (y2r-field 5)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #xD (1 0) (y2r-set-field 6 (in 1)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #xE (2 0) (out 2 (y2r-field 6)) +ok+)

;; GetTransferEndEvent -> the event (copied)
(defctr-raw-command "xspe::ctr::y2r" #xF (1 2)
  (out 2 0) (out 3 (copy-handle (y2r-event)))
  +ok+)

;; SetSendingY, U, V, YUYV, SetReceiving: address, image size, transfer unit, gap, then the process
(defun y2r-set-stream (s)
  (declare (type u32 s))
  (if (= s 4)
      (setf (aref *y2r-yuyv* 0) (in 1) (aref *y2r-yuyv* 1) (logand (in 3) #xFFFF) (aref *y2r-yuyv* 2) (logand (in 4) #xFFFF))
      (setf (aref *y2r-addr* s) (in 1) (aref *y2r-unit* s) (logand (in 3) #xFFFF) (aref *y2r-gap* s) (logand (in 4) #xFFFF)))
  +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x10 (1 0) (y2r-set-stream 0))
(defctr-raw-command "xspe::ctr::y2r" #x11 (1 0) (y2r-set-stream 1))
(defctr-raw-command "xspe::ctr::y2r" #x12 (1 0) (y2r-set-stream 2))
(defctr-raw-command "xspe::ctr::y2r" #x13 (1 0) (y2r-set-stream 4))
(defctr-raw-command "xspe::ctr::y2r" #x18 (1 0) (y2r-set-stream 3))
;; IsFinishedSendingYuv, Y, U, V, IsFinishedReceiving: the DMA is done when the conversion is
(defctr-raw-command "xspe::ctr::y2r" #x14 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x15 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x16 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x17 (2 0) (out 2 1) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x19 (2 0) (out 2 1) +ok+)
;; SetInputLineWidth, GetInputLineWidth, SetInputLines, GetInputLines
(defctr-raw-command "xspe::ctr::y2r" #x1A (1 0) (y2r-set-width (logand (in 1) #xFFFF)))
(defctr-raw-command "xspe::ctr::y2r" #x1B (2 0) (out 2 *y2r-width*) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x1C (1 0) (y2r-set-lines (logand (in 1) #xFFFF)))
(defctr-raw-command "xspe::ctr::y2r" #x1D (2 0) (out 2 *y2r-lines*) +ok+)
;; SetCoefficient: eight 16-bit coefficients, two a word
(defctr-raw-command "xspe::ctr::y2r" #x1E (1 0)
  (dotimes (i 8) (setf (aref *y2r-coef* i) (ldb (byte 16 (* 16 (mod i 2))) (in (+ 1 (floor i 2))))))
  +ok+)
;; GetCoefficient -> the eight
(defctr-raw-command "xspe::ctr::y2r" #x1F (5 0)
  (dotimes (i 4) (out (+ 2 i) (logior (aref *y2r-coef* (* 2 i)) (ash (aref *y2r-coef* (+ 1 (* 2 i))) 16))))
  +ok+)
;; SetStandardCoefficient(k); GetStandardCoefficient(k) -> set k's eight
(defctr-raw-command "xspe::ctr::y2r" #x20 (1 0) (y2r-set-standard (in 1)))
(defctr-raw-command "xspe::ctr::y2r" #x21 (5 0)
  (let ((k (in 1)))
    (if (>= k 4)
        +y2r-invalid-enum+
        (progn (dotimes (i 4) (out (+ 2 i) (logior (y2r-standard k (* 2 i)) (ash (y2r-standard k (+ 1 (* 2 i))) 16))))
               +ok+))))
;; SetAlpha, GetAlpha
(defctr-raw-command "xspe::ctr::y2r" #x22 (1 0) (setq *y2r-alpha* (logand (in 1) #xFFFF)) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x23 (2 0) (out 2 *y2r-alpha*) +ok+)
;; SetDitheringWeightParams (sixteen 16-bit weights), GetDitheringWeightParams
(defctr-raw-command "xspe::ctr::y2r" #x24 (1 0)
  (dotimes (i 16) (setf (aref *y2r-dither* i) (ldb (byte 16 (* 16 (mod i 2))) (in (+ 1 (floor i 2))))))
  +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x25 (9 0)
  (dotimes (i 8) (out (+ 2 i) (logior (aref *y2r-dither* (* 2 i)) (ash (aref *y2r-dither* (+ 1 (* 2 i))) 16))))
  +ok+)

(defun y2r-start ()
  "StartConversion: the engine converts now (the YUYV stream as stream 0 for that input); the end at the engine's
   least time"
  (let ((addr0 (aref *y2r-addr* 0)) (unit0 (aref *y2r-unit* 0)) (gap0 (aref *y2r-gap* 0)) (ok 1))
    (declare (type u32 addr0 unit0 gap0 ok))
    (when (= *y2r-in* 4)
      (setf (aref *y2r-addr* 0) (aref *y2r-yuyv* 0) (aref *y2r-unit* 0) (aref *y2r-yuyv* 1)
            (aref *y2r-gap* 0) (aref *y2r-yuyv* 2)))
    (if (= (y2r-check) 0)
        (setq ok 0)
        (dotimes (s 4)
          (unless (or (= (aref *y2r-span* s) 0) (ctr-range-mapped-p (aref *y2r-addr* s) (aref *y2r-span* s)))
            (setq ok 0))))
    (if (= ok 1)
        (progn (y2r-convert) (setq *y2r-done* (+ *ticks* +y2r-delay-ticks+)))
        (progn
          (setq *y2r-refused* (wrap 32 (+ *y2r-refused* 1)))
          (when (first-time-p #x59325200)
            (say 0 "ctr: y2r: a conversion the engine does not take, or whose streams are not mapped: not done "
                 "(once; src/sys/ctr/y2r.lisp)"))))
    (setf (aref *y2r-addr* 0) addr0 (aref *y2r-unit* 0) unit0 (aref *y2r-gap* 0) gap0))
  nil)

(defun y2r-due (now)
  "the running conversion's end at tick NOW: the event signaled"
  (declare (type u64 now))
  (when (and (/= *y2r-done* 0) (>= now *y2r-done*))
    (setq *y2r-done* 0)
    (signal-obj (y2r-event)))
  nil)

;; StartConversion; StopConversion (the running one's end never comes); IsBusyConversion
(defctr-raw-command "xspe::ctr::y2r" #x26 (1 0) (y2r-start) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x27 (1 0) (setq *y2r-done* 0) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x28 (2 0) (out 2 (if (= *y2r-done* 0) 0 1)) +ok+)
;; SetPackageParameter: the four modes, width, lines, standard coefficient, padding, alpha
(defctr-raw-command "xspe::ctr::y2r" #x29 (1 0)
  (let ((w1 (in 1)) (w2 (in 2)) (w3 (in 3)) (r 0))
    (declare (type u32 w1 w2 w3 r))
    (setq *y2r-in* (ldb (byte 8 0) w1) *y2r-out* (ldb (byte 8 8) w1) *y2r-rotation* (ldb (byte 8 16) w1)
          *y2r-block* (ldb (byte 8 24) w1))
    (setq r (y2r-set-width (ldb (byte 16 0) w2)))
    (when (= r 0) (setq r (y2r-set-lines (ldb (byte 16 16) w2))))
    (when (= r 0) (setq r (y2r-set-standard (ldb (byte 8 0) w3))))
    (when (= r 0) (setq *y2r-alpha* (ldb (byte 16 16) w3)))
    r))
;; PingProcess -> 0; DriverInitialize; DriverFinalize
(defctr-raw-command "xspe::ctr::y2r" #x2A (2 0) (out 2 0) +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x2B (1 0)
  (let ((e (y2r-event)))
    (setq *y2r-in* 0 *y2r-out* 0 *y2r-rotation* 0 *y2r-block* 0 *y2r-width* 1024 *y2r-lines* 1024 *y2r-alpha* 0
          *y2r-done* 0)
    (dotimes (k 8) (setf (aref *y2r-coef* k) 0))
    (dotimes (k 4) (setf (aref *y2r-addr* k) 0 (aref *y2r-unit* k) 0 (aref *y2r-gap* k) 0 (aref *y2r-yuyv* k) 0))
    (unless (= e 0) (setf (oa e) 0)))
  +ok+)
(defctr-raw-command "xspe::ctr::y2r" #x2C (1 0) +ok+)
;; GetPackageParameter: the configuration's first twelve bytes, as Azahar pushes them
(defctr-raw-command "xspe::ctr::y2r" #x2D (4 0)
  (out 2 (logior *y2r-in* (ash *y2r-out* 8) (ash *y2r-rotation* 16) (ash *y2r-block* 24)))
  (out 3 (logior *y2r-width* (ash *y2r-lines* 16)))
  (out 4 (logior (aref *y2r-coef* 0) (ash (aref *y2r-coef* 1) 16)))
  +ok+)
