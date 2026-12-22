;;;; cam.lisp - cam:u, the cameras, pointed at nothing: black frames at each camera's frame rate.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Azahar's core/hle/service/cam/cam.cpp with its blank camera [AZAHAR], as
;;;; ScarletNX's src/3ds/services/cam.c ports it [SCARLETNX] (unverified on a
;;;; console): the commands, the settings a game keeps, the ports' states and
;;;; the transfer arithmetic are Azahar's; a frame received is black (8000h a
;;;; pixel in YUV422, 0 in RGB565).
;;;;
;;;;   * Three cameras (outer right 1, inner 2, outer left 4 in a select), two
;;;;     contexts each (A 1, B 2), two ports (1, 2). Activate: the outer left
;;;;     camera feeds the second port, the outer right or the inner one the
;;;;     first; the outer right and the inner at once are refused.
;;;;   * An activated port's vsync event fires, and a receiving completes, its
;;;;     camera's frame rate's latency later (67 ms at 15 fps, 33 at 30, ...);
;;;;     the five newest vsyncs' times are kept (GetLatestVsyncTiming, in us).
;;;;   * A receiving writes the camera's current context's frame, trimmed to the
;;;;     port's rectangle when trimming is on, as much as the destination holds,
;;;;     then signals its completion event (sticky, cleared by SetReceiving).
;;;;   * A select past its bits, a size preset past the eight or a frame rate
;;;;     past the thirteen: InvalidEnumValue (E0E053ED); GetMaxLines and
;;;;     GetMaxBytes of a size no transfer fits: OutOfRange (E0E053FD).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::cam" :services ("cam:u") :commands ())

(defconstant +cam-invalid-enum+ #xE0E053ED)
(defconstant +cam-out-of-range+ #xE0E053FD)

;; each camera's: the context it uses, its frame rate's number, and image-processing settings
(declaim (type (simple-array u32 (3)) *cam-context* *cam-rate*))
(defparameter *cam-context* (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *cam-rate* (make-array 3 :element-type 'u32 :initial-element 0))
;; each camera's two contexts (camera * 2 + context): the size, the crop, flip, effect and output format
(defmacro define-cam-table (n &rest names)
  `(progn (declaim (type (simple-array u32 (,n)) ,@names))
          ,@(mapcar (lambda (x) `(defparameter ,x (make-array ,n :element-type 'u32 :initial-element 0))) names)))
(define-cam-table 3 *cam-exposure* *cam-wb* *cam-sharpness* *cam-auto-exp* *cam-auto-wb*
  *cam-photo-mode* *cam-contrast* *cam-lens-corr* *cam-noise-filter*)
(define-cam-table 6 *cx-width* *cx-height* *cx-x0* *cx-y0* *cx-x1* *cx-y1* *cx-flip* *cx-effect* *cx-format*)
;; each port's: busy (capturing), active, its camera, receiving, a receiving waiting for StartCapture, where and how
;; much, its transfer unit, trimming and the rectangle, its three events, the vsyncs kept
(define-cam-table 2 *cp-busy* *cp-active* *cp-camera* *cp-receiving* *cp-pending* *cp-dest* *cp-dest-size*
  *cp-transfer* *cp-trimming* *cp-x0* *cp-y0* *cp-x1* *cp-y1* *cp-done-event* *cp-error-event* *cp-vsync-event*
  *cp-vsyncs*)
(declaim (type (simple-array u64 (2)) *cp-done-at* *cp-vsync-at*) (type (simple-array u64 (10)) *cp-vsync-us*)
         (type u32 *cam-frames*))
(defparameter *cp-done-at* (make-array 2 :element-type 'u64 :initial-element 0))     ; 0: none due
(defparameter *cp-vsync-at* (make-array 2 :element-type 'u64 :initial-element 0))
(defparameter *cp-vsync-us* (make-array 10 :element-type 'u64 :initial-element 0))   ; port * 5, the newest first
(defparameter *cam-frames* 0)                                                          ; frames received, all ports

(defun cam-preset (k preset)
  "context K to the size preset PRESET (Azahar's PRESET_RESOLUTION): VGA, QVGA, QQVGA, CIF, QCIF, DS_LCD,
   DS_LCDx4, CTR_TOP_LCD"
  (declare (type u32 k preset))
  (let ((w 640) (h 480) (x0 0) (y0 0) (x1 639) (y1 479))
    (declare (type u32 w h x0 y0 x1 y1))
    (case preset
      (1 (setq w 320 h 240)) (2 (setq w 160 h 120)) (3 (setq w 352 h 288 x0 26 x1 613))
      (4 (setq w 176 h 144 x0 26 x1 613)) (5 (setq w 256 h 192)) (6 (setq w 512 h 384))
      (7 (setq w 400 h 240 y0 48 y1 431)))
    (setf (aref *cx-width* k) w (aref *cx-height* k) h (aref *cx-x0* k) x0 (aref *cx-y0* k) y0
          (aref *cx-x1* k) x1 (aref *cx-y1* k) y1))
  nil)

(defun cam-reset ()
  (dotimes (i 3)
    (setf (aref *cam-context* i) 0 (aref *cam-rate* i) 0
          (aref *cam-exposure* i) 0 (aref *cam-wb* i) 0 (aref *cam-sharpness* i) 0
          (aref *cam-auto-exp* i) 1 (aref *cam-auto-wb* i) 1 (aref *cam-photo-mode* i) 0
          (aref *cam-contrast* i) 5 (aref *cam-lens-corr* i) 0 (aref *cam-noise-filter* i) 1))
  (dotimes (k 6) (cam-preset k (if (= (logand k 1) 0) 5 0))
    (setf (aref *cx-flip* k) 0 (aref *cx-effect* k) 0 (aref *cx-format* k) 0))
  (dotimes (p 2)
    (setf (aref *cp-busy* p) 0 (aref *cp-active* p) 0 (aref *cp-camera* p) 0 (aref *cp-receiving* p) 0
          (aref *cp-pending* p) 0 (aref *cp-transfer* p) 256 (aref *cp-trimming* p) 0 (aref *cp-done-event* p) 0
          (aref *cp-error-event* p) 0 (aref *cp-vsync-event* p) 0 (aref *cp-vsyncs* p) 0 (aref *cp-done-at* p) 0
          (aref *cp-vsync-at* p) 0))
  (setq *cam-frames* 0)
  nil)

(defun cam-latency (camera)
  "the ticks from a capture or a vsync to the next, by CAMERA's frame rate (Azahar's LATENCY_BY_FRAME_RATE, ms)"
  (declare (type u32 camera))
  (let ((ms (case (aref *cam-rate* camera) ((0 1 2 10) 67) (3 100) (4 118) (5 200) ((6 7 11) 50) (t 33))))
    (declare (type u32 ms))
    (floor (* ms +cpu-hz+) 1000)))

(defun cam-valid-p (word bits) (declare (type u32 word bits)) (< (logand word #xFF) (ash 1 bits)))
(defun cam-single-p (word bits)
  (declare (type u32 word bits))
  (let ((v (logand word #xFF))) (declare (type u32 v)) (and (cam-valid-p word bits) (/= v 0) (= (logand v (- v 1)) 0))))
(defun cam-first (word) (declare (type u32 word)) (if (logbitp 0 word) 0 (if (logbitp 1 word) 1 2)))

(defun cam-half (v)
  "V / 2 rounded toward 0, as C's int division (V may be negative)"
  (if (< v 0) (- 0 (floor (- 0 v) 2)) (floor v 2)))

(defun cam-start-receiving (p)
  (declare (type u32 p))
  (setf (aref *cp-receiving* p) 1 (aref *cp-done-at* p) (+ *ticks* (cam-latency (aref *cp-camera* p))))
  nil)

(defun cam-cancel (p)
  (declare (type u32 p))
  (setf (aref *cp-receiving* p) 0 (aref *cp-done-at* p) 0)
  nil)

(defun cam-activate-port (p camera)
  (declare (type u32 p camera))
  (when (and (= (aref *cp-busy* p) 1) (/= (aref *cp-camera* p) camera)) (cam-cancel p) (setf (aref *cp-busy* p) 0))
  (setf (aref *cp-active* p) 1 (aref *cp-camera* p) camera (aref *cp-vsync-at* p) (+ *ticks* (cam-latency camera)))
  nil)

(defun cam-complete (p)
  "port P's receiving ends: the black frame written (trimmed, as much as the destination holds), its event"
  (declare (type u32 p))
  (let* ((camera (aref *cp-camera* p)) (k (+ (* 2 camera) (aref *cam-context* camera)))
         (w (aref *cx-width* k)) (h (aref *cx-height* k)) (frame (* w h 2)) (bytes 0)
         (black (if (= (aref *cx-format* k) 1) 0 #x8000)) (dest (aref *cp-dest* p)))
    (declare (type u32 camera k w h frame bytes black dest))
    (if (= (aref *cp-trimming* p) 1)
        (let* ((x0 (aref *cp-x0* p)) (y0 (aref *cp-y0* p)) (x1 (aref *cp-x1* p)) (y1 (aref *cp-y1* p))
               (inside (and (> x1 x0) (> y1 y0) (<= x1 w) (<= y1 h)))
               (line (if inside (* 2 (- x1 x0)) 0)) (rows (if inside (- y1 y0) 0))
               (source (- frame (* 2 (+ (* y0 w) x0)))) (left (aref *cp-dest-size* p)))
          (declare (type u32 x0 y0 x1 y1 line rows left))
          (dotimes (y rows)
            (let ((n (min line left source)))
              (when (> n 0) (setq bytes (+ bytes n) left (- left n))))
            (setq source (- source (* 2 w)))))
        (setq bytes (min (aref *cp-dest-size* p) frame)))
    (dotimes (i (floor bytes 2)) (wr16 (+ dest (* 2 i)) black))
    (setq *cam-frames* (+ *cam-frames* 1))
    (cam-cancel p)
    (signal-obj (aref *cp-done-event* p)))
  nil)

(defun cam-due (now)
  "each port's vsync and receiving due by the tick NOW"
  (declare (type u64 now))
  (dotimes (p 2)
    (when (and (/= (aref *cp-vsync-at* p) 0) (>= now (aref *cp-vsync-at* p)))
      (if (= (aref *cp-active* p) 0)
          (setf (aref *cp-vsync-at* p) 0)
          (progn
            (dotimes (j 4)
              (let ((i (- 4 j)))
                (declare (type u32 i))
                (setf (aref *cp-vsync-us* (+ (* 5 p) i)) (aref *cp-vsync-us* (+ (* 5 p) i -1)))))
            (setf (aref *cp-vsync-us* (* 5 p)) (floor (* now 1000000) +cpu-hz+)
                  (aref *cp-vsyncs* p) (min 5 (+ (aref *cp-vsyncs* p) 1))
                  (aref *cp-vsync-at* p) (+ now (cam-latency (aref *cp-camera* p))))
            (signal-obj (aref *cp-vsync-event* p)))))
    (when (and (/= (aref *cp-done-at* p) 0) (>= now (aref *cp-done-at* p))) (cam-complete p)))
  nil)

(defun cam-next-event ()
  (let ((at #xFFFFFFFFFFFFFFFF))
    (declare (type u64 at))
    (dotimes (p 2)
      (unless (= (aref *cp-vsync-at* p) 0) (setq at (min at (aref *cp-vsync-at* p))))
      (unless (= (aref *cp-done-at* p) 0) (setq at (min at (aref *cp-done-at* p)))))
    at))

;;; ---- the commands --------------------------------------------------------------------------------

(defun cam-reply (normal translate result)
  "the reply's header, RESULT, and its other NORMAL and TRANSLATE words zeros"
  (declare (type u32 normal translate result))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 result)
  (dotimes (k (+ normal translate -1)) (out (+ k 2) 0))
  nil)

(defun cam-event-reply (p which reset ok)
  "the reply of a result and a copied handle to port P's event WHICH (0 completion, 1 error, 2 vsync), made at
   its first request with RESET; with OK nil, InvalidEnumValue and no handle"
  (declare (type u32 p which reset))
  (if (not ok)
      (cam-reply 1 2 +cam-invalid-enum+)
      (let ((o (case which (0 (aref *cp-done-event* p)) (1 (aref *cp-error-event* p)) (t (aref *cp-vsync-event* p)))))
        (declare (type u32 o))
        (when (= o 0)
          (setq o (event-new reset))
          (case which (0 (setf (aref *cp-done-event* p) o)) (1 (setf (aref *cp-error-event* p) o))
            (t (setf (aref *cp-vsync-event* p) o))))
        (let ((h (copy-handle o)))
          (declare (type u32 h))
          (if (= h 0) (ipc-error +r-out-of-handles+) (progn (cam-reply 1 2 +ok+) (out 3 h))))))
  nil)

(defun cam-max-lines (w h)
  "GetMaxLines of a W x H picture of two bytes a pixel, 0 for none"
  (declare (type u32 w h))
  (if (or (= w 0) (= h 0) (/= (mod (* w h 2) 256) 0))
      0
      (let ((lines (min h (floor 2560 w))))
        (declare (type u32 lines))
        (loop while (and (> lines 0) (or (/= (mod h lines) 0) (/= (mod (* lines w 2) 256) 0)))
              do (setq lines (- lines 1)))
        lines)))

(defun cam-max-bytes (w h)
  "GetMaxBytes of a W x H picture, 0 for none"
  (declare (type u32 w h))
  (if (/= (mod (* w h 2) 256) 0)
      0
      (let ((bytes 2560))
        (declare (type u32 bytes))
        (loop while (/= (mod (* w h 2) bytes) 0) do (setq bytes (- bytes 256)))
        bytes)))

(defun cam-contexts (field cameras value contexts)
  "FIELD (0 flip, 1 effect, 2 format, 3 size preset, 4 the detail size of words 2 to 7) set to VALUE in each
   camera and context the selects name"
  (declare (type u32 field cameras value contexts))
  (if (or (not (cam-valid-p cameras 3)) (not (cam-valid-p contexts 2)) (and (= field 3) (>= (logand value #xFF) 8)))
      (cam-reply 1 0 +cam-invalid-enum+)
      (let ((w (in 2)) (h (in 3)) (x0 (in 4)) (y0 (in 5)) (x1 (in 6)) (y1 (in 7)))
        (declare (type u32 w h x0 y0 x1 y1))
        (dotimes (i 3)
          (dotimes (j 2)
            (when (and (logbitp i cameras) (logbitp j contexts))
              (let ((k (+ (* 2 i) j)))
                (declare (type u32 k))
                (case field
                  (0 (setf (aref *cx-flip* k) (logand value #xFF)))
                  (1 (setf (aref *cx-effect* k) (logand value #xFF)))
                  (2 (setf (aref *cx-format* k) (logand value #xFF)))
                  (3 (cam-preset k (logand value #xFF)))
                  (t (setf (aref *cx-width* k) (logand w #xFFFF) (aref *cx-height* k) (logand h #xFFFF)
                           (aref *cx-x0* k) (logand x0 #xFFFF) (aref *cx-y0* k) (logand y0 #xFFFF)
                           (aref *cx-x1* k) (logand x1 #xFFFF) (aref *cx-y1* k) (logand y1 #xFFFF))))))))
        (cam-reply 1 0 +ok+)))
  nil)

(defun cam-package (detail)
  "SetPackageParameterWithContext (DETAIL 0: 20 bytes) and WithContextDetail (1: 28): the camera and context
   selects, flip and effect, then the size preset or the detail size; the format kept"
  (declare (type u32 detail))
  (let* ((w1 (in 1)) (w2 (in 2)) (w3 (in 3)) (w4 (in 4)) (w5 (in 5))
         (cameras (logand w1 #xFF)) (contexts (logand (ash w1 -8) #xFF)) (flip (logand (ash w1 -16) #xFF))
         (effect (logand (ash w1 -24) #xFF)) (preset (logand w2 #xFF)))
    (declare (type u32 w1 w2 w3 w4 w5 cameras contexts flip effect preset))
    (if (or (not (cam-valid-p cameras 3)) (not (cam-valid-p contexts 2)) (and (= detail 0) (>= preset 8)))
        (cam-reply 1 0 +cam-invalid-enum+)
        (progn
          (dotimes (i 3)
            (dotimes (j 2)
              (when (and (logbitp i cameras) (logbitp j contexts))
                (let ((k (+ (* 2 i) j)))
                  (declare (type u32 k))
                  (if (= detail 1)
                      (setf (aref *cx-width* k) (logand w2 #xFFFF) (aref *cx-height* k) (ash w2 -16)
                            (aref *cx-x0* k) (logand w3 #xFFFF) (aref *cx-y0* k) (ash w3 -16)
                            (aref *cx-x1* k) (logand w4 #xFFFF) (aref *cx-y1* k) (ash w4 -16))
                      (cam-preset k preset))
                  (setf (aref *cx-flip* k) flip (aref *cx-effect* k) effect)))))
          (cam-reply 1 0 +ok+))))
  nil)

(defun cam-latest-vsyncs ()
  "GetLatestVsyncTiming(port, count): the newest COUNT vsyncs' times (s64, us) into static buffer 0"
  (let ((port (in 1)) (count (in 2)) (to (receive-buffer 0)))
    (declare (type u32 port count to))
    (if (or (not (cam-single-p port 2)) (> count 5))
        (progn (cam-reply 1 2 +cam-out-of-range+) (out 2 2) (out 3 to))
        (let ((p (cam-first port)))
          (declare (type u32 p))
          (dotimes (i count)
            (wr64 (+ to (* 8 i)) (if (< i (aref *cp-vsyncs* p)) (aref *cp-vsync-us* (+ (* 5 p) i)) 0)))
          (cam-reply 1 2 +ok+)
          (out 2 (logior (ash (* 8 count) 14) 2))
          (out 3 to))))
  nil)

(defun cam-run ()
  (let ((w1 (in 1)) (w2 (in 2)) (w3 (in 3)) (w4 (in 4)) (w5 (in 5)))
    (declare (type u32 w1 w2 w3 w4 w5))
    (case *ipc-cmd*
      (#x01 (when (cam-valid-p w1 2)                       ; StartCapture(ports)
              (dotimes (p 2)
                (when (and (logbitp p w1) (= (aref *cp-busy* p) 0) (= (aref *cp-active* p) 1))
                  (setf (aref *cp-busy* p) 1)
                  (when (= (aref *cp-pending* p) 1) (setf (aref *cp-pending* p) 0) (cam-start-receiving p)))))
            (cam-reply 1 0 (if (cam-valid-p w1 2) +ok+ +cam-invalid-enum+)))
      (#x02 (when (cam-valid-p w1 2)                       ; StopCapture(ports)
              (dotimes (p 2) (when (and (logbitp p w1) (= (aref *cp-busy* p) 1)) (cam-cancel p) (setf (aref *cp-busy* p) 0))))
            (cam-reply 1 0 (if (cam-valid-p w1 2) +ok+ +cam-invalid-enum+)))
      (#x03 (if (cam-valid-p w1 2)                         ; IsBusy(ports): every port named busy
                (let ((busy 1)) (declare (type u32 busy))
                  (dotimes (p 2) (when (and (logbitp p w1) (= (aref *cp-busy* p) 0)) (setq busy 0)))
                  (cam-reply 2 0 +ok+) (out 2 busy))
                (cam-reply 2 0 +cam-invalid-enum+)))
      (#x04 (cam-reply 1 0 +ok+))                         ; ClearBuffer
      (#x05 (cam-event-reply (if (cam-single-p w1 2) (cam-first w1) 0) 2 0 (cam-single-p w1 2)))   ; vsync, one-shot
      (#x06 (cam-event-reply (if (cam-single-p w1 2) (cam-first w1) 0) 1 0 (cam-single-p w1 2)))   ; buffer error
      (#x07 (let ((ok (cam-single-p w2 2)) (p (if (cam-single-p w2 2) (cam-first w2) 0)))  ; SetReceiving(dest, port,
              (declare (type u32 p))                                                          ; size, unit; process)
              (when ok
                (cam-cancel p)
                (setf (aref *cp-dest* p) w1 (aref *cp-dest-size* p) w3)
                (if (= (aref *cp-busy* p) 1) (cam-start-receiving p) (setf (aref *cp-pending* p) 1)))
              (cam-event-reply p 0 1 ok)                   ; the completion event: sticky, cleared here
              (when (and ok (/= (aref *cp-done-event* p) 0)) (setf (oa (aref *cp-done-event* p)) 0))))
      (#x08 (if (cam-single-p w1 2)                        ; IsFinishedReceiving(port)
                (let ((p (cam-first w1))) (declare (type u32 p))
                  (cam-reply 2 0 +ok+)
                  (out 2 (if (or (= (aref *cp-receiving* p) 1) (= (aref *cp-pending* p) 1)) 0 1)))
                (cam-reply 2 0 +cam-invalid-enum+)))
      ((#x09 #x0B) (when (cam-valid-p w1 2)                ; SetTransferLines, SetTransferBytes(ports, n, w, h)
                     (dotimes (p 2)
                       (when (logbitp p w1)
                         (setf (aref *cp-transfer* p)
                               (logand (if (= *ipc-cmd* 9) (* (logand w2 #xFFFF) (logand w3 #xFFFF) 2) w2) #xFFFF)))))
                   (cam-reply 1 0 (if (cam-valid-p w1 2) +ok+ +cam-invalid-enum+)))
      ((#x0A #x0D) (let ((v (if (= *ipc-cmd* #x0A) (cam-max-lines (logand w1 #xFFFF) (logand w2 #xFFFF))
                                (cam-max-bytes (logand w1 #xFFFF) (logand w2 #xFFFF)))))
                     (declare (type u32 v))
                     (cam-reply 2 0 (if (= v 0) +cam-out-of-range+ +ok+)) (out 2 v)))
      (#x0C (if (cam-single-p w1 2)                        ; GetTransferBytes(port)
                (progn (cam-reply 2 0 +ok+) (out 2 (aref *cp-transfer* (cam-first w1))))
                (cam-reply 2 0 +cam-invalid-enum+)))
      (#x0E (when (cam-valid-p w1 2)                       ; SetTrimming(ports, on)
              (dotimes (p 2) (when (logbitp p w1) (setf (aref *cp-trimming* p) (if (= (logand w2 #xFF) 0) 0 1)))))
            (cam-reply 1 0 (if (cam-valid-p w1 2) +ok+ +cam-invalid-enum+)))
      (#x0F (if (cam-single-p w1 2)                        ; IsTrimming(port)
                (progn (cam-reply 2 0 +ok+) (out 2 (aref *cp-trimming* (cam-first w1))))
                (cam-reply 2 0 +cam-invalid-enum+)))
      ((#x10 #x12) (when (cam-valid-p w1 2)                ; SetTrimmingParams(ports, x0, y0, x1, y1), ...Center
                     (dotimes (p 2)                        ; (ports, trim w, trim h, camera w, camera h)
                       (when (logbitp p w1)
                         (let ((a (logand w2 #xFFFF)) (b (logand w3 #xFFFF)) (e (logand w4 #xFFFF)) (f (logand w5 #xFFFF)))
                           (declare (type u32 a b e f))
                           (if (= *ipc-cmd* #x10)
                               (setf (aref *cp-x0* p) a (aref *cp-y0* p) b (aref *cp-x1* p) e (aref *cp-y1* p) f)
                               ;; centred, in Azahar's int arithmetic stored to u16
                               (let ((x0 (logand (cam-half (- e a)) #xFFFF)) (y0 (logand (cam-half (- f b)) #xFFFF)))
                                 (declare (type u32 x0 y0))
                                 (setf (aref *cp-x0* p) x0 (aref *cp-y0* p) y0 (aref *cp-x1* p) (logand (+ x0 a) #xFFFF)
                                       (aref *cp-y1* p) (logand (+ y0 b) #xFFFF))))))))
                   (cam-reply 1 0 (if (cam-valid-p w1 2) +ok+ +cam-invalid-enum+)))
      (#x11 (if (cam-single-p w1 2)                        ; GetTrimmingParams(port)
                (let ((p (cam-first w1))) (declare (type u32 p))
                  (cam-reply 5 0 +ok+)
                  (out 2 (aref *cp-x0* p)) (out 3 (aref *cp-y0* p)) (out 4 (aref *cp-x1* p)) (out 5 (aref *cp-y1* p)))
                (cam-reply 5 0 +cam-invalid-enum+)))
      (#x13 (let ((s (logand w1 #xFF)))                    ; Activate(cameras)
              (declare (type u32 s))
              (if (or (not (cam-valid-p s 3)) (= (logand s 3) 3))
                  (cam-reply 1 0 +cam-invalid-enum+)
                  (progn
                    (when (= s 0)
                      (dotimes (p 2)
                        (when (= (aref *cp-busy* p) 1) (cam-cancel p) (setf (aref *cp-busy* p) 0))
                        (setf (aref *cp-active* p) 0 (aref *cp-vsync-at* p) 0)))
                    (unless (= (logand s 3) 0) (cam-activate-port 0 (if (logbitp 0 s) 0 1)))
                    (when (logbitp 2 s) (cam-activate-port 1 2))
                    (cam-reply 1 0 +ok+)))))
      (#x14 (if (and (cam-valid-p w1 3) (cam-single-p w2 2))   ; SwitchContext(cameras, context)
                (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-context* i) (cam-first w2))))
                       (cam-reply 1 0 +ok+))
                (cam-reply 1 0 +cam-invalid-enum+)))
      (#x15 (if (cam-valid-p w1 3)                         ; SetExposure(cameras, exposure)
                (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-exposure* i) (logand w2 #xFF))))
                       (cam-reply 1 0 +ok+))
                (cam-reply 1 0 +cam-invalid-enum+)))
      ((#x16 #x17) (if (cam-valid-p w1 3)                  ; SetWhiteBalance, SetWhiteBalanceWithoutBaseUp
                       (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-wb* i) (logand w2 #xFF))))
                              (cam-reply 1 0 +ok+))
                       (cam-reply 1 0 +cam-invalid-enum+)))
      (#x18 (if (cam-valid-p w1 3)                         ; SetSharpness(cameras, sharpness)
                (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-sharpness* i) (logand w2 #xFF))))
                       (cam-reply 1 0 +ok+))
                (cam-reply 1 0 +cam-invalid-enum+)))
      (#x19 (if (cam-valid-p w1 3)                         ; SetAutoExposure(cameras, on)
                (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-auto-exp* i) (if (= (logand w2 #xFF) 0) 0 1))))
                       (cam-reply 1 0 +ok+))
                (cam-reply 1 0 +cam-invalid-enum+)))
      (#x1A (if (cam-single-p w1 3)                        ; IsAutoExposure(camera)
                (progn (cam-reply 2 0 +ok+) (out 2 (aref *cam-auto-exp* (cam-first w1))))
                (cam-reply 2 0 +cam-invalid-enum+)))
      (#x1B (if (cam-valid-p w1 3)                         ; SetAutoWhiteBalance(cameras, on)
                (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-auto-wb* i) (if (= (logand w2 #xFF) 0) 0 1))))
                       (cam-reply 1 0 +ok+))
                (cam-reply 1 0 +cam-invalid-enum+)))
      (#x1C (if (cam-single-p w1 3)                        ; IsAutoWhiteBalance(camera)
                (progn (cam-reply 2 0 +ok+) (out 2 (aref *cam-auto-wb* (cam-first w1))))
                (cam-reply 2 0 +cam-invalid-enum+)))
      (#x1D (cam-contexts 0 w1 w2 w3))                     ; FlipImage(cameras, flip, contexts)
      (#x1E (cam-contexts 4 w1 0 (in 8)))                  ; SetDetailSize(cameras, w, h, x0, y0, x1, y1, contexts)
      (#x1F (cam-contexts 3 w1 w2 w3))                     ; SetSize(cameras, preset, contexts)
      (#x20 (if (or (not (cam-valid-p w1 3)) (>= (logand w2 #xFF) 13))   ; SetFrameRate(cameras, rate)
                (cam-reply 1 0 +cam-invalid-enum+)
                (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-rate* i) (logand w2 #xFF))))
                       (cam-reply 1 0 +ok+))))
      (#x21 (if (cam-valid-p w1 3)                         ; SetPhotoMode(cameras, mode)
                (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-photo-mode* i) (logand w2 #xFF))))
                       (cam-reply 1 0 +ok+))
                (cam-reply 1 0 +cam-invalid-enum+)))
      (#x22 (cam-contexts 1 w1 w2 w3))                     ; SetEffect(cameras, effect, contexts)
      (#x23 (if (cam-valid-p w1 3)                         ; SetContrast(cameras, contrast)
                (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-contrast* i) (logand w2 #xFF))))
                       (cam-reply 1 0 +ok+))
                (cam-reply 1 0 +cam-invalid-enum+)))
      (#x24 (if (cam-valid-p w1 3)                         ; SetLensCorrection(cameras, mode)
                (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-lens-corr* i) (logand w2 #xFF))))
                       (cam-reply 1 0 +ok+))
                (cam-reply 1 0 +cam-invalid-enum+)))
      (#x25 (cam-contexts 2 w1 w2 w3))                     ; SetOutputFormat(cameras, format, contexts)
      ((#x26 #x27) (cam-reply 1 0 (if (cam-valid-p w1 3) +ok+ +cam-invalid-enum+))) ; SetAutoExposure/WhiteBalanceWindow
      (#x28 (if (cam-valid-p w1 3)                         ; SetNoiseFilter(cameras, on)
                (progn (dotimes (i 3) (when (logbitp i w1) (setf (aref *cam-noise-filter* i) (if (= (logand w2 #xFF) 0) 0 1))))
                       (cam-reply 1 0 +ok+))
                (cam-reply 1 0 +cam-invalid-enum+)))
      (#x29 (cam-reply 1 0 +ok+))                          ; SynchronizeVsyncTiming
      (#x2A (cam-latest-vsyncs))
      (#x2B (cam-reply 17 0 +ok+)                          ; GetStereoCameraCalibrationData: Azahar's values
            ;; 1.001776, 0.008322907, -87.70484, -7.640977, 0, 0, 64.66875, 64.76067, 250, 35 as floats, then the
            ;; image's width and height (640, 480)
            (out 3 #x3F803A32) (out 4 #x3C085CCD) (out 5 #xC2AF68E1) (out 6 #xC0F482E2) (out 7 #x00000000) (out 8 #x00000000)
            (out 9 #x42815666) (out 10 #x42818577) (out 11 #x437A0000) (out 12 #x420C0000) (out 13 #x01E00280))
      (#x33 (cam-reply 1 0 +ok+))                          ; SetPackageParameterWithoutContext: none kept
      (#x34 (cam-package 0))
      (#x35 (cam-package 1))
      (#x36 (cam-reply 2 0 +ok+))                          ; GetSuitableY2rStandardCoefficient: BT.601, 8-bit scaling
      (#x38 (cam-reply 1 0 +ok+))                          ; PlayShutterSound
      (#x39 (progn                                        ; DriverInitialize: the events kept, cleared
              (dotimes (p 2)
                (unless (= (aref *cp-done-event* p) 0) (setf (oa (aref *cp-done-event* p)) 0))
                (unless (= (aref *cp-error-event* p) 0) (setf (oa (aref *cp-error-event* p)) 0))
                (unless (= (aref *cp-vsync-event* p) 0) (setf (oa (aref *cp-vsync-event* p)) 0)))
              (dotimes (i 3)
                (setf (aref *cam-context* i) 0 (aref *cam-exposure* i) 0 (aref *cam-wb* i) 0
                      (aref *cam-sharpness* i) 0 (aref *cam-auto-exp* i) 1 (aref *cam-auto-wb* i) 1
                      (aref *cam-photo-mode* i) 0 (aref *cam-contrast* i) 5 (aref *cam-lens-corr* i) 0
                      (aref *cam-noise-filter* i) 1)
                (dotimes (j 2)
                  (let ((k (+ (* 2 i) j)))
                    (cam-preset k (if (= j 0) 5 0))
                    (setf (aref *cx-flip* k) (if (= i 1) 1 0) (aref *cx-effect* k) 0 (aref *cx-format* k) 0))))
              (dotimes (p 2)
                (setf (aref *cp-busy* p) 0 (aref *cp-active* p) 0 (aref *cp-receiving* p) 0 (aref *cp-pending* p) 0
                      (aref *cp-dest* p) 0 (aref *cp-dest-size* p) 0 (aref *cp-transfer* p) 256
                      (aref *cp-trimming* p) 0 (aref *cp-x0* p) 0 (aref *cp-y0* p) 0 (aref *cp-x1* p) 0 (aref *cp-y1* p) 0
                      (aref *cp-done-at* p) 0 (aref *cp-vsync-at* p) 0 (aref *cp-vsyncs* p) 0))
              (cam-reply 1 0 +ok+)))
      (#x3A (cam-cancel 0) (cam-cancel 1) (cam-reply 1 0 +ok+))   ; DriverFinalize
      (t (ipc-unknown (iface-of "xspe::ctr::cam") *ipc-cmd*))))
  nil)

(defun ipc-cam () (cam-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E #x0F #x10 #x11 #x12 #x13 #x14
               #x15 #x16 #x17 #x18 #x19 #x1A #x1B #x1C #x1D #x1E #x1F #x20 #x21 #x22 #x23 #x24 #x25 #x26 #x27 #x28
               #x29 #x2A #x2B #x33 #x34 #x35 #x36 #x38 #x39 #x3A))
    (ctr-body-add "xspe::ctr::cam" c 'ipc-cam)))
