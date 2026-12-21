;;;; time.lisp - nn::time: clocks, timezone rules, calendars and clock snapshots without time:u (UNVERIFIED).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/nn/time.c and src/nx/nn/time.hook ([SCARLETNX]).
;;;; Self-contained in OS.HORIZON.NN (zero dependency on OS.HORIZON service IPC files). *(UNVERIFIED)*

(in-package :os.horizon.nn)

(defconstant +nntime-no-capability+    #x274)      ; 116-1
(defconstant +nntime-not-initialized+  #x74)       ; module 116 uninitialized sentinel
(defconstant +nntime-offset-invalid+   #xCC74)     ; 116-102
(defconstant +nntime-not-comparable+   #x19074)    ; 116-200
(defconstant +nntime-overflowed+       #x19274)    ; 116-201
(defconstant +nntime-invalid-pointer+  #x70A74)    ; 116-901
(defconstant +nntime-out-of-range+     #x70C74)    ; 116-902
(defconstant +nntime-not-found+        #x7BA74)    ; 116-989

(defconstant +nntime-ns+               1000000000)
(defconstant +nntime-initial-year+     2019)
(defconstant +nntime-zones+            28)
(defconstant +nntime-source-lo+        #x4E4C2A5F0B31C977)
(defconstant +nntime-source-hi+        #x6D1F0E54A9B3D284)
(defconstant +nntime-rule-magic+       #x5A584E53) ; "SNXZ"
(defconstant +nntime-rule-size+        #x4000)
(defconstant +nntime-utc+              #x435455)   ; "UTC"
(defconstant +nntime-no-rule+          #x7FFFFFFF)
(defconstant +nntime-loc-size+         #x24)

;; nn::time::ClockSnapshot offsets (0xD0 bytes)
(defconstant +snap-user-context+       #x00)
(defconstant +snap-network-context+    #x20)
(defconstant +snap-user-time+          #x40)
(defconstant +snap-network-time+       #x48)
(defconstant +snap-user-calendar+      #x50)
(defconstant +snap-network-calendar+   #x58)
(defconstant +snap-user-info+          #x60)
(defconstant +snap-network-info+       #x78)
(defconstant +snap-steady+             #x90)
(defconstant +snap-location+           #xA8)
(defconstant +snap-automatic+          #xCC)
(defconstant +snap-type+               #xCD)
(defconstant +snap-size+               #xD0)

(declaim (type (unsigned-byte 32) *nntime-count* *nntime-mode*)
         (type (unsigned-byte 8)  *nntime-adjusted* *nntime-auto-correct* *nntime-range*)
         (type (unsigned-byte 32) *nntime-dow* *nntime-doy*)
         (type (signed-byte 64)   *nntime-base-ns* *nntime-context-offset* *nntime-context-start*
                                  *nntime-adj-user-off* *nntime-adj-user-val*
                                  *nntime-adj-net-off* *nntime-adj-net-val* *nntime-tz-offset*))

(defparameter *nntime-count*          0)
(defparameter *nntime-mode*           0)
(defparameter *nntime-adjusted*       0)
(defparameter *nntime-auto-correct*   1)
(defparameter *nntime-range*          0)
(defparameter *nntime-dow*            0)
(defparameter *nntime-doy*            0)
(defparameter *nntime-base-ns*        0)
(defparameter *nntime-context-offset* 0)
(defparameter *nntime-context-start*  0)
(defparameter *nntime-adj-user-off*   0)
(defparameter *nntime-adj-user-val*   0)
(defparameter *nntime-adj-net-off*    0)
(defparameter *nntime-adj-net-val*    0)
(defparameter *nntime-tz-offset*      0)

(defmacro def-nntime-arrays ()
  `(progn
     (declaim (type (simple-array (unsigned-byte 8) (,+nntime-loc-size+)) *nntime-loc*))
     (defparameter *nntime-loc* (make-array ,+nntime-loc-size+ :element-type '(unsigned-byte 8) :initial-element 0))))
(def-nntime-arrays)

(defun nntime-set-utc-loc ()
  (dotimes (i +nntime-loc-size+) (setf (aref *nntime-loc* i) 0))
  (setf (aref *nntime-loc* 0) 85 (aref *nntime-loc* 1) 84 (aref *nntime-loc* 2) 67) ; "UTC"
  nil)

(defun nntime-reset ()
  "clear nn::time hook state on install"
  (setq *nntime-count* 0 *nntime-mode* 0 *nntime-adjusted* 0 *nntime-auto-correct* 1
        *nntime-range* 0 *nntime-dow* 0 *nntime-doy* 0
        *nntime-base-ns* 0 *nntime-context-offset* 0 *nntime-context-start* 0
        *nntime-adj-user-off* 0 *nntime-adj-user-val* 0
        *nntime-adj-net-off* 0 *nntime-adj-net-val* 0
        *nntime-tz-offset* 0)
  (nntime-set-utc-loc)
  nil)

;;; ---- clocks ---------------------------------------------------------------------------------------

(defun nntime-steady-ns ()
  "monotonic nanoseconds since boot: host A64 counter in host mode, virtual clock in deterministic runs"
  (if (sched-host-mode-p)
      (let* ((ticks (host-a64-counter +a64-cntfrq+))
             (secs (floor ticks +a64-cntfrq+))
             (rem (mod ticks +a64-cntfrq+)))
        (declare (type (unsigned-byte 64) ticks secs rem))
        (+ (* secs +nntime-ns+) (floor (* rem +nntime-ns+) +a64-cntfrq+)))
      (* (clock-now) 1000)))

(defun nntime-steady-sec ()
  "steady clock value in whole seconds"
  (floor (- (nntime-steady-ns) *nntime-base-ns*) +nntime-ns+))

(defun nntime-wall-sec ()
  "host wall clock seconds in host mode, or deterministic epoch in deterministic runs"
  (if (sched-host-mode-p)
      (floor (host-time-usec 1) 1000000)
      (+ +time-deterministic-epoch+ (floor (clock-now) 1000000))))

(defun nntime-system-now ()
  (+ *nntime-context-offset* (nntime-steady-sec)))

(defun nntime-put-point (p value)
  "write SteadyClockTimePoint (value:i64, source_id:16B) to guest address P"
  (declare (type (unsigned-byte 64) p) (type (signed-byte 64) value))
  (ww64 p (ldb (byte 64 0) value))
  (ww64 (+ p 8) +nntime-source-lo+)
  (ww64 (+ p 16) +nntime-source-hi+)
  nil)

(defun nntime-put-context (p offset value)
  "write SystemClockContext (offset:i64, SteadyClockTimePoint) to guest address P"
  (declare (type (unsigned-byte 64) p) (type (signed-byte 64) offset value))
  (ww64 p (ldb (byte 64 0) offset))
  (nntime-put-point (+ p 8) value)
  nil)

(defun nntime-put-timespec (p offset ns)
  "write struct timespec (tv_sec:i64, tv_nsec:i64) to guest address P"
  (declare (type (unsigned-byte 64) p) (type (signed-byte 64) offset ns))
  (let* ((q (truncate ns +nntime-ns+))
         (r (- ns (* q +nntime-ns+))))
    (declare (type (signed-byte 64) q r))
    (ww64 p (ldb (byte 64 0) (+ offset q)))
    (ww64 (+ p 8) (ldb (byte 64 0) r)))
  nil)

(defun nntime-init (mode)
  "Initialize* helper for modes 1..5 -> result"
  (declare (type (unsigned-byte 32) mode))
  (if (/= *nntime-count* 0)
      (if (/= *nntime-mode* mode)
          (progn
            (say 0 "hooks: nn::time::Initialize mode " (udec mode) " after mode " (udec *nntime-mode*))
            +nntime-not-initialized+)
          (progn (setq *nntime-count* (+ *nntime-count* 1)) 0))
      (progn
        (when (= *nntime-adjusted* 0)
          (setq *nntime-base-ns* (nntime-steady-ns))
          (let ((s (nntime-steady-sec))
                (w (nntime-wall-sec)))
            (declare (type (signed-byte 64) s w))
            (setq *nntime-context-offset* (- w s)
                  *nntime-context-start* s
                  *nntime-adj-user-off* *nntime-context-offset*
                  *nntime-adj-user-val* s
                  *nntime-adj-net-off* *nntime-context-offset*
                  *nntime-adj-net-val* s
                  *nntime-adjusted* 1)))
        (setq *nntime-mode* mode *nntime-count* 1)
        0)))

;;; ---- calendar & time zones ------------------------------------------------------------------------

(defun nntime-days-from-civil (y m d)
  (declare (type (signed-byte 64) y m d))
  (let* ((yy (if (<= m 2) (- y 1) y))
         (era (floor yy 400))
         (yoe (- yy (* era 400)))
         (doy (+ (floor (+ (* 153 (if (> m 2) (- m 3) (+ m 9))) 2) 5) (- d 1)))
         (doe (+ (* yoe 365) (floor yoe 4) (- (floor yoe 100)) doy)))
    (declare (type (signed-byte 64) yy era yoe doy doe))
    (+ (* era 146097) doe -719468)))

(defun nntime-to-calendar-word (tm offset)
  "compute packed 8-byte CalendarTime word for posix TM at OFFSET east of UTC; updates *NNTIME-RANGE*/*DOW*/*DOY*"
  (declare (type (signed-byte 64) tm offset))
  (let* ((s (+ tm offset)) (days (floor s 86400)) (secs (- s (* days 86400)))
         (z (+ days 719468)) (era (floor z 146097)) (doe (- z (* era 146097)))
         (yoe (floor (- doe (floor doe 1460) (- (floor doe 36524)) (floor doe 146096)) 365))
         (doy (- doe (- (+ (* 365 yoe) (floor yoe 4)) (floor yoe 100))))
         (mp (floor (+ (* 5 doy) 2) 153))
         (d (+ (- doy (floor (+ (* 153 mp) 2) 5)) 1))
         (m (if (< mp 10) (+ mp 3) (- mp 9)))
         (y (+ yoe (* era 400) (if (<= m 2) 1 0))))
    (declare (type (signed-byte 64) s days secs z era doe yoe doy mp d m y))
    (setq *nntime-range* (if (or (< y -32768) (> y 32767)) 1 0)
          *nntime-dow* (wrap 32 (+ (- days (* (floor (+ days 4) 7) 7)) 4))
          *nntime-doy* (wrap 32 (- days (nntime-days-from-civil y 1 1))))
    (logior (ldb (byte 16 0) y) (ash m 16) (ash d 24) (ash (floor secs 3600) 32)
            (ash (mod (floor secs 60) 60) 40) (ash (mod secs 60) 48))))

(defun nntime-rule-abbrev (offset)
  "8-byte abbreviation word for UTC offset in seconds"
  (declare (type (signed-byte 64) offset))
  (if (= offset 0)
      +nntime-utc+
      (let* ((neg (< offset 0))
             (secs (if neg (- offset) offset))
             (hh (mod (floor secs 3600) 100))
             (mm (mod (floor secs 60) 60))
             (sign (if neg 45 43))
             (w (logior sign (ash (+ 48 (floor hh 10)) 8) (ash (+ 48 (mod hh 10)) 16))))
        (declare (type (unsigned-byte 64) secs hh mm sign w))
        (if (/= (mod offset 3600) 0)
            (logior w (ash (+ 48 (floor mm 10)) 24) (ash (+ 48 (mod mm 10)) 32))
            w))))

(defmacro nntime-name-is (a s)
  (let ((e (gensym "A")))
    `(let ((,e ,a))
       (and ,@(loop for c across s for k from 0 collect `(= (wr8 (+ ,e ,k)) ,(char-code c)))
            (= (wr8 (+ ,e ,(length s))) 0)))))

(defun nntime-find-rule-offset (a)
  "UTC offset in seconds for location name at guest A, or +NNTIME-NO-RULE+"
  (declare (type (unsigned-byte 64) a))
  (cond ((or (nntime-name-is a "UTC") (nntime-name-is a "Etc/UTC")
             (nntime-name-is a "GMT") (nntime-name-is a "Etc/GMT"))
         0)
        ((and (= (wr8 a) 69) (= (wr8 (+ a 1)) 116) (= (wr8 (+ a 2)) 99) (= (wr8 (+ a 3)) 47)
              (= (wr8 (+ a 4)) 71) (= (wr8 (+ a 5)) 77) (= (wr8 (+ a 6)) 84)) ; "Etc/GMT"
         (let ((sgn (wr8 (+ a 7))) (d0 (wr8 (+ a 8))) (d1 (wr8 (+ a 9))))
           (declare (type (unsigned-byte 8) sgn d0 d1))
           (if (and (or (= sgn 43) (= sgn 45)) (>= d0 48) (<= d0 57))
               (let ((val (cond ((= d1 0) (- d0 48))
                                ((and (> d0 48) (>= d1 48) (<= d1 57) (= (wr8 (+ a 10)) 0))
                                 (+ (* (- d0 48) 10) (- d1 48)))
                                (t 99))))
                 (declare (type (signed-byte 64) val))
                 (cond ((and (= sgn 43) (<= val 12)) (* (- val) 3600))
                       ((and (= sgn 45) (>= val 1) (<= val 14)) (* val 3600))
                       (t +nntime-no-rule+)))
               +nntime-no-rule+)))
        (t +nntime-no-rule+)))

(defun nntime-to-calendar-impl (cal info tm-addr offset abbrev)
  (declare (type (unsigned-byte 64) cal info tm-addr abbrev) (type (signed-byte 64) offset))
  (let* ((tm (sext 64 (wr64 tm-addr)))
         (w (nntime-to-calendar-word tm offset)))
    (declare (type (signed-byte 64) tm) (type (unsigned-byte 64) w))
    (if (= *nntime-range* 1)
        +nntime-out-of-range+
        (progn
          (ww64 cal w)
          (when (/= info 0)
            (ww32 info *nntime-dow*)
            (ww32 (+ info 4) *nntime-doy*)
            (ww64 (+ info 8) abbrev)
            (ww32 (+ info 16) 0)
            (ww32 (+ info 20) (ldb (byte 32 0) offset)))
          0))))

(defun nntime-s8 (a) (declare (type (unsigned-byte 64) a)) (sext 8 (wr8 a)))

(defun nntime-days-in-month (y m)
  "days in Gregorian month M (1..12) of year Y"
  (declare (type (signed-byte 64) y m))
  (case m
    (2 (if (and (= (mod y 4) 0) (or (/= (mod y 100) 0) (= (mod y 400) 0))) 29 28))
    ((4 6 9 11) 30)
    (otherwise 31)))

(defun nntime-to-posix-impl (count out max cal offset)
  (declare (type (unsigned-byte 64) count out cal) (type (signed-byte 32) max) (type (signed-byte 64) offset))
  (if (or (= count 0) (= out 0) (= cal 0) (< max 1))
      +nntime-invalid-pointer+
      (let ((y (sext 16 (wr16 cal)))
            (m (nntime-s8 (+ cal 2))) (d (nntime-s8 (+ cal 3)))
            (h (nntime-s8 (+ cal 4))) (mi (nntime-s8 (+ cal 5))) (s (nntime-s8 (+ cal 6))))
        (declare (type (signed-byte 64) y m d h mi s))
        (if (or (< m 1) (> m 12) (< d 1) (> d (nntime-days-in-month y m))
                (< h 0) (> h 23) (< mi 0) (> mi 59) (< s 0) (> s 59))
            +nntime-invalid-pointer+
            (let ((tm (- (+ (* (nntime-days-from-civil y m d) 86400) (* h 3600) (* mi 60) s) offset)))
              (declare (type (signed-byte 64) tm))
              (ww64 out (ldb (byte 64 0) tm))
              (ww32 count 1)
              0)))))

(defun nntime-write-zone-name (idx dst)
  "write zone IDX (0..27) NUL-padded into 0x24 bytes at guest DST"
  (declare (type (signed-byte 32) idx) (type (unsigned-byte 64) dst))
  (dotimes (k +nntime-loc-size+) (ww8 (+ dst k) 0))
  (if (= idx 0)
      (progn (ww8 dst 85) (ww8 (+ dst 1) 84) (ww8 (+ dst 2) 67)) ; "UTC"
      (let* ((h (- 13 idx))
             (neg (< h 0))
             (ah (if neg (- h) h)))
        (declare (type (signed-byte 32) h ah))
        ;; "Etc/GMT"
        (ww8 dst 69) (ww8 (+ dst 1) 116) (ww8 (+ dst 2) 99) (ww8 (+ dst 3) 47)
        (ww8 (+ dst 4) 71) (ww8 (+ dst 5) 77) (ww8 (+ dst 6) 84)
        (ww8 (+ dst 7) (if neg 45 43))
        (if (>= ah 10)
            (progn (ww8 (+ dst 8) (+ 48 (floor ah 10))) (ww8 (+ dst 9) (+ 48 (mod ah 10))))
            (ww8 (+ dst 8) (+ 48 ah)))))
  nil)

;;; ---- snapshots ------------------------------------------------------------------------------------

(defun nntime-put-snapshot (s kind uoff uval noff nval)
  "fill 0xD0-byte ClockSnapshot at guest S"
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 8) kind)
           (type (signed-byte 64) uoff uval noff nval))
  (let* ((now (nntime-steady-sec))
         (utime (+ uoff now))
         (ntime (+ noff now))
         (tz *nntime-tz-offset*)
         (ab (nntime-rule-abbrev tz))
         (ucal (nntime-to-calendar-word utime tz))
         (udow *nntime-dow*) (udoy *nntime-doy*) (ubad *nntime-range*)
         (ncal (nntime-to-calendar-word ntime tz))
         (ndow *nntime-dow*) (ndoy *nntime-doy*) (nbad *nntime-range*))
    (declare (type (signed-byte 64) now utime ntime tz) (type (unsigned-byte 64) ab ucal ncal)
             (type (unsigned-byte 32) udow udoy ndow ndoy) (type (unsigned-byte 8) ubad nbad))
    (when (or (= ubad 1) (= nbad 1)) (return-from nntime-put-snapshot +nntime-out-of-range+))
    (dotimes (i +snap-size+) (ww8 (+ s i) 0))
    (nntime-put-context (+ s +snap-user-context+) uoff uval)
    (nntime-put-context (+ s +snap-network-context+) noff nval)
    (ww64 (+ s +snap-user-time+) (ldb (byte 64 0) utime))
    (ww64 (+ s +snap-network-time+) (ldb (byte 64 0) ntime))
    (ww64 (+ s +snap-user-calendar+) ucal)
    (ww32 (+ s +snap-user-info+) udow)
    (ww32 (+ s (+ +snap-user-info+ 4)) udoy)
    (ww64 (+ s (+ +snap-user-info+ 8)) ab)
    (ww32 (+ s (+ +snap-user-info+ 20)) (ldb (byte 32 0) tz))
    (ww64 (+ s +snap-network-calendar+) ncal)
    (ww32 (+ s +snap-network-info+) ndow)
    (ww32 (+ s (+ +snap-network-info+ 4)) ndoy)
    (ww64 (+ s (+ +snap-network-info+ 8)) ab)
    (ww32 (+ s (+ +snap-network-info+ 20)) (ldb (byte 32 0) tz))
    (nntime-put-point (+ s +snap-steady+) now)
    (dotimes (i +nntime-loc-size+) (ww8 (+ s +snap-location+ i) (aref *nntime-loc* i)))
    (ww8 (+ s +snap-automatic+) *nntime-auto-correct*)
    (ww8 (+ s +snap-type+) kind)
    0))

(defun nntime-same-source (a aoff b boff)
  (declare (type (unsigned-byte 64) a b) (type (unsigned-byte 32) aoff boff))
  (and (= (wr64 (+ a aoff 8)) (wr64 (+ b boff 8)))
       (= (wr64 (+ a aoff 16)) (wr64 (+ b boff 16)))))

;;; ---- defhook declarations (56 64-bit hooks of time.hook) -----------------------------------------

(defhook nntime-initialize "_ZN2nn4time10InitializeEv"
  :family nn-time :ret :u32 :args () (nntime-init 1))

(defhook nntime-initialize-for-menu "_ZN2nn4time17InitializeForMenuEv"
  :family nn-time :ret :u32 :args () (nntime-init 2))

(defhook nntime-initialize-for-system "_ZN2nn4time19InitializeForSystemEv"
  :family nn-time :ret :u32 :args () (nntime-init 3))

(defhook nntime-initialize-for-repair "_ZN2nn4time19InitializeForRepairEv"
  :family nn-time :ret :u32 :args () (nntime-init 4))

(defhook nntime-initialize-for-system-user "_ZN2nn4time23InitializeForSystemUserEv"
  :family nn-time :ret :u32 :args () (nntime-init 5))

(defhook nntime-finalize "_ZN2nn4time8FinalizeEv"
  :family nn-time :ret :u32 :args ()
  (when (/= *nntime-count* 0) (setq *nntime-count* (- *nntime-count* 1)))
  0)

(defhook nntime-is-initialized "_ZN2nn4time13IsInitializedEv"
  :family nn-time :ret :bool :args ()
  (if (/= *nntime-count* 0) 1 0))

(defhook nntime-user-get-current-time "_ZN2nn4time23StandardUserSystemClock14GetCurrentTimeEPNS0_9PosixTimeE"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (ww64 out (ldb (byte 64 0) (nntime-system-now))) 0)))

(defhook nntime-user-now "_ZN2nn4time23StandardUserSystemClock3nowEv"
  :family nn-time :ret :i64 :args ()
  (if (= *nntime-count* 0) 0 (nntime-system-now)))

(defhook nntime-user-get-context "_ZN2nn4time23StandardUserSystemClock21GetSystemClockContextEPNS0_18SystemClockContextE"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (nntime-put-context out *nntime-context-offset* *nntime-context-start*) 0)))

(defhook nntime-network-get-current-time "_ZN2nn4time26StandardNetworkSystemClock14GetCurrentTimeEPNS0_9PosixTimeE"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (ww64 out (ldb (byte 64 0) (nntime-system-now))) 0)))

(defhook nntime-network-now "_ZN2nn4time26StandardNetworkSystemClock3nowEv"
  :family nn-time :ret :i64 :args ()
  (if (= *nntime-count* 0) 0 (nntime-system-now)))

(defhook nntime-network-get-context "_ZN2nn4time26StandardNetworkSystemClock21GetSystemClockContextEPNS0_18SystemClockContextE"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (nntime-put-context out *nntime-context-offset* *nntime-context-start*) 0)))

(defhook nntime-steady-now "_ZN2nn4time19StandardSteadyClock3nowEv"
  :family nn-time :ret :i64 :args ()
  (if (= *nntime-count* 0) 0 (nntime-steady-sec)))

(defhook nntime-steady-get-current-time-point "_ZN2nn4time19StandardSteadyClock19GetCurrentTimePointEPNS0_20SteadyClockTimePointE"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (nntime-put-point out (nntime-steady-sec)) 0)))

(defhook nntime-steady-get-current-time-point-free "_ZN2nn4time38GetStandardSteadyClockCurrentTimePointEPNS0_20SteadyClockTimePointE"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (nntime-put-point out (nntime-steady-sec)) 0)))

(defhook nntime-get-device-location-name "_ZN2nn4time21GetDeviceLocationNameEPNS0_12LocationNameE"
  :family nn-time :ret :void :args ((out :addr))
  (when (and (/= out 0) (/= *nntime-count* 0))
    (dotimes (i +nntime-loc-size+) (ww8 (+ out i) (aref *nntime-loc* i))))
  nil)

(defhook nntime-load-time-zone-rule "_ZN2nn4time16LoadTimeZoneRuleEPNS0_12TimeZoneRuleERKNS0_12LocationNameE"
  :family nn-time :ret :u32 :args ((rule :addr) (name :addr))
  (if (= *nntime-count* 0)
      +nntime-not-initialized+
      (let ((off (nntime-find-rule-offset name)))
        (declare (type (signed-byte 64) off))
        (if (= off +nntime-no-rule+)
            +nntime-not-found+
            (progn
              (dotimes (i +nntime-rule-size+) (ww8 (+ rule i) 0))
              (ww32 rule +nntime-rule-magic+)
              (ww32 (+ rule 4) (ldb (byte 32 0) off))
              (ww64 (+ rule 8) (nntime-rule-abbrev off))
              0)))))

(defhook nntime-to-calendar-time "_ZN2nn4time14ToCalendarTimeEPNS0_12CalendarTimeEPNS0_22CalendarAdditionalInfoERKNS0_9PosixTimeE"
  :family nn-time :ret :u32 :args ((cal :addr) (info :addr) (tm :addr))
  (if (= *nntime-count* 0)
      +nntime-not-initialized+
      (nntime-to-calendar-impl cal info tm *nntime-tz-offset* (nntime-rule-abbrev *nntime-tz-offset*))))

(defhook nntime-to-calendar-time-rule "_ZN2nn4time14ToCalendarTimeEPNS0_12CalendarTimeEPNS0_22CalendarAdditionalInfoERKNS0_9PosixTimeERKNS0_12TimeZoneRuleE"
  :family nn-time :ret :u32 :args ((cal :addr) (info :addr) (tm :addr) (rule :addr))
  (if (= *nntime-count* 0)
      +nntime-not-initialized+
      (if (/= (wr32 rule) +nntime-rule-magic+)
          +nntime-invalid-pointer+
          (nntime-to-calendar-impl cal info tm (sext 32 (wr32 (+ rule 4))) (wr64 (+ rule 8))))))

(defhook nntime-snapshot-create-standard "_ZN2nn4time13ClockSnapshot29CreateWithStandardSystemClockEPS1_"
  :family nn-time :ret :void :args ((snapshot :addr))
  (when (/= *nntime-count* 0)
    (nntime-put-snapshot snapshot 1 *nntime-context-offset* *nntime-context-start*
                         *nntime-context-offset* *nntime-context-start*))
  nil)

(defhook nntime-user-difference "_ZN2nn4time48CalculateStandardUserSystemClockDifferenceByUserERKNS0_13ClockSnapshotES3_"
  :family nn-time :ret :i64 :args ((a :addr) (b :addr))
  (if (= *nntime-count* 0)
      0
      (let ((oa (sext 64 (wr64 (+ a +snap-user-context+))))
            (ob (sext 64 (wr64 (+ b +snap-user-context+))))
            (same 1))
        (declare (type (signed-byte 64) oa ob) (type (unsigned-byte 8) same))
        (dotimes (i 4)
          (unless (= (wr64 (+ a +snap-user-context+ (* 8 i))) (wr64 (+ b +snap-user-context+ (* 8 i))))
            (setq same 0)))
        (cond ((or (= same 1) (not (nntime-same-source a (+ +snap-user-context+ 8) b (+ +snap-user-context+ 8)))) 0)
              ((or (= (wr8 (+ a +snap-automatic+)) 0) (= (wr8 (+ b +snap-automatic+)) 0))
               (* (- ob oa) +nntime-ns+))
              ((or (nntime-same-source a (+ +snap-network-context+ 8) a +snap-steady+)
                   (nntime-same-source b (+ +snap-network-context+ 8) b +snap-steady+))
               0)
              (t (* (- ob oa) +nntime-ns+))))))

(defhook nntime-span-between "_ZN2nn4time20CalculateSpanBetweenEPNS_8TimeSpanERKNS0_13ClockSnapshotES5_"
  :family nn-time :ret :bool :args ((out :addr) (a :addr) (b :addr))
  (if (= *nntime-count* 0)
      0
      (let ((ta 0) (tb 0) (ok 1))
        (declare (type (signed-byte 64) ta tb) (type (unsigned-byte 8) ok))
        (if (nntime-same-source a +snap-steady+ b +snap-steady+)
            (setq ta (sext 64 (wr64 (+ a +snap-steady+))) tb (sext 64 (wr64 (+ b +snap-steady+))))
            (progn (setq ta (sext 64 (wr64 (+ a +snap-network-time+))) tb (sext 64 (wr64 (+ b +snap-network-time+))))
                   (when (or (= ta 0) (= tb 0)) (setq ok 0))))
        (if (or (= ok 0)
                (and (> tb 0) (< ta (- tb #x7FFFFFFFFFFFFFFF)))
                (and (< tb 0) (> ta (+ tb #x7FFFFFFFFFFFFFFF))))
            0
            (let ((d (- tb ta)) (lim (floor #x7FFFFFFFFFFFFFFF +nntime-ns+)))
              (declare (type (signed-byte 64) d lim))
              (if (or (> d lim) (< d (- lim)))
                  0
                  (progn (ww64 out (ldb (byte 64 0) (* d +nntime-ns+))) 1)))))))

(defhook nntime-snapshot-create-adjustable "_ZN2nn4time13ClockSnapshot31CreateWithAdjustableSystemClockEPS1_"
  :family nn-time :ret :void :args ((snapshot :addr))
  (when (/= *nntime-count* 0)
    (nntime-put-snapshot snapshot 2 *nntime-adj-user-off* *nntime-adj-user-val*
                         *nntime-adj-net-off* *nntime-adj-net-val*))
  nil)

(defhook nntime-steady-get-current-timespec "_ZN2nn4time37GetStandardSteadyClockCurrentTimespecEP8timespec"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (nntime-put-timespec out 0 (- (nntime-steady-ns) *nntime-base-ns*)) 0)))

(defhook nntime-user-get-current-timespec "_ZN2nn4time41GetStandardUserSystemClockCurrentTimespecEP8timespec"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (nntime-put-timespec out *nntime-context-offset* (- (nntime-steady-ns) *nntime-base-ns*)) 0)))

(defhook nntime-adjustable-user-get-current-timespec "_ZN2nn4time43GetAdjustableUserSystemClockCurrentTimespecEP8timespec"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (nntime-put-timespec out *nntime-adj-user-off* (- (nntime-steady-ns) *nntime-base-ns*)) 0)))

(defhook nntime-adjustable-user-adjust "_ZN2nn4time25AdjustableUserSystemClock6AdjustEv"
  :family nn-time :ret :void :args ()
  (when (/= *nntime-count* 0)
    (setq *nntime-adj-user-off* *nntime-context-offset* *nntime-adj-user-val* *nntime-context-start*))
  nil)

(defhook nntime-adjustable-user-get-current-time "_ZN2nn4time25AdjustableUserSystemClock14GetCurrentTimeEPNS0_9PosixTimeE"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0)
      +nntime-not-initialized+
      (progn (ww64 out (ldb (byte 64 0) (+ *nntime-adj-user-off* (nntime-steady-sec)))) 0)))

(defhook nntime-adjustable-user-get-context "_ZN2nn4time25AdjustableUserSystemClock21GetSystemClockContextEPNS0_18SystemClockContextE"
  :family nn-time :ret :void :args ((out :addr))
  (nntime-put-context out *nntime-adj-user-off* *nntime-adj-user-val*)
  nil)

(defhook nntime-adjustable-user-now "_ZN2nn4time25AdjustableUserSystemClock3nowEv"
  :family nn-time :ret :i64 :args ()
  (if (= *nntime-count* 0) 0 (+ *nntime-adj-user-off* (nntime-steady-sec))))

(defhook nntime-adjustable-network-adjust "_ZN2nn4time28AdjustableNetworkSystemClock6AdjustEv"
  :family nn-time :ret :void :args ()
  (when (/= *nntime-count* 0)
    (setq *nntime-adj-net-off* *nntime-context-offset* *nntime-adj-net-val* *nntime-context-start*))
  nil)

(defhook nntime-adjustable-network-get-current-time "_ZN2nn4time28AdjustableNetworkSystemClock14GetCurrentTimeEPNS0_9PosixTimeE"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0)
      +nntime-not-initialized+
      (progn (ww64 out (ldb (byte 64 0) (+ *nntime-adj-net-off* (nntime-steady-sec)))) 0)))

(defhook nntime-adjustable-network-get-context "_ZN2nn4time28AdjustableNetworkSystemClock21GetSystemClockContextEPNS0_18SystemClockContextE"
  :family nn-time :ret :void :args ((out :addr))
  (when (/= *nntime-count* 0)
    (nntime-put-context out *nntime-adj-net-off* *nntime-adj-net-val*))
  nil)

(defhook nntime-adjustable-network-now "_ZN2nn4time28AdjustableNetworkSystemClock3nowEv"
  :family nn-time :ret :i64 :args ()
  (if (= *nntime-count* 0) 0 (+ *nntime-adj-net-off* (nntime-steady-sec))))

(defhook nntime-ephemeral-get-current-time "_ZN2nn4time27EphemeralNetworkSystemClock14GetCurrentTimeEPNS0_9PosixTimeE"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (ww64 out (ldb (byte 64 0) (nntime-system-now))) 0)))

(defhook nntime-ephemeral-now "_ZN2nn4time27EphemeralNetworkSystemClock3nowEv"
  :family nn-time :ret :i64 :args ()
  (if (= *nntime-count* 0) 0 (nntime-system-now)))

(defhook nntime-ephemeral-get-context "_ZN2nn4time37GetEphemeralNetworkSystemClockContextEPNS0_18SystemClockContextE"
  :family nn-time :ret :u32 :args ((out :addr))
  (if (= *nntime-count* 0) +nntime-not-initialized+ (progn (nntime-put-context out *nntime-context-offset* *nntime-context-start*) 0)))

(defhook nntime-set-ephemeral-time "_ZN2nn4time41SetEphemeralNetworkSystemClockCurrentTimeERKNS0_9PosixTimeE"
  :family nn-time :ret :u32 :args ((value :addr)) (declare (ignore value))
  (if (= *nntime-count* 0) +nntime-not-initialized+ +nntime-no-capability+))

(defhook nntime-set-ephemeral-ctx "_ZN2nn4time37SetEphemeralNetworkSystemClockContextERKNS0_18SystemClockContextE"
  :family nn-time :ret :u32 :args ((value :addr)) (declare (ignore value))
  (if (= *nntime-count* 0) +nntime-not-initialized+ +nntime-no-capability+))

(defhook nntime-set-local-time "_ZN2nn4time38SetStandardLocalSystemClockCurrentTimeERKNS0_9PosixTimeE"
  :family nn-time :ret :u32 :args ((value :addr)) (declare (ignore value))
  (if (= *nntime-count* 0) +nntime-not-initialized+ +nntime-no-capability+))

(defhook nntime-set-local-ctx "_ZN2nn4time34SetStandardLocalSystemClockContextERKNS0_18SystemClockContextE"
  :family nn-time :ret :u32 :args ((value :addr)) (declare (ignore value))
  (if (= *nntime-count* 0) +nntime-not-initialized+ +nntime-no-capability+))

(defhook nntime-set-network-time "_ZN2nn4time40SetStandardNetworkSystemClockCurrentTimeERKNS0_9PosixTimeE"
  :family nn-time :ret :u32 :args ((value :addr)) (declare (ignore value))
  (if (= *nntime-count* 0) +nntime-not-initialized+ +nntime-no-capability+))

(defhook nntime-set-network-ctx "_ZN2nn4time36SetStandardNetworkSystemClockContextERKNS0_18SystemClockContextE"
  :family nn-time :ret :u32 :args ((value :addr)) (declare (ignore value))
  (if (= *nntime-count* 0) +nntime-not-initialized+ +nntime-no-capability+))

(defhook nntime-is-automatic-correction-enabled "_ZN2nn4time51IsStandardUserSystemClockAutomaticCorrectionEnabledEv"
  :family nn-time :ret :bool :args ()
  (if (= *nntime-count* 0) 0 *nntime-auto-correct*))

(defhook nntime-set-automatic-correction-enabled "_ZN2nn4time52SetStandardUserSystemClockAutomaticCorrectionEnabledEb"
  :family nn-time :ret :void :args ((enabled :bool))
  (declare (ignore enabled))
  nil)

(defhook nntime-automatic-correction-updated-time "_ZN2nn4time6detail56GetStandardUserSystemClockAutomaticCorrectionUpdatedTimeEPNS0_20SteadyClockTimePointE"
  :family nn-time :ret :void :args ((out :addr))
  (when (/= *nntime-count* 0) (nntime-put-point out *nntime-context-start*))
  nil)

(defhook nntime-is-accuracy-sufficient "_ZN2nn4time26StandardNetworkSystemClock20IsAccuracySufficientEv"
  :family nn-time :ret :bool :args ()
  (if (= *nntime-count* 0) 0 1))

(defhook nntime-initial-year "_ZN2nn4time37GetStandardUserSystemClockInitialYearEv"
  :family nn-time :ret :i32 :args ()
  +nntime-initial-year+)

(defhook nntime-total-location-name-count "_ZN2nn4time25GetTotalLocationNameCountEv"
  :family nn-time :ret :i32 :args ()
  +nntime-zones+)

(defhook nntime-load-location-name-list "_ZN2nn4time20LoadLocationNameListEPiPNS0_12LocationNameEii"
  :family nn-time :ret :void :args ((count :addr) (out :addr) (max :i32) (index :i32))
  (let ((n 0))
    (declare (type (signed-byte 32) n))
    (when (and (/= *nntime-count* 0) (>= index 0))
      (loop while (and (< n max) (< (+ index n) +nntime-zones+)) do
        (nntime-write-zone-name (+ index n) (+ out (* n +nntime-loc-size+)))
        (setq n (+ n 1))))
    (ww32 count (ldb (byte 32 0) n)))
  nil)

(defhook nntime-get-time-zone-rule-version "_ZN2nn4time22GetTimeZoneRuleVersionEPNS0_19TimeZoneRuleVersionE"
  :family nn-time :ret :void :args ((out :addr))
  (ww64 out #x6131323032) ; "2021a"
  (ww64 (+ out 8) 0)
  nil)

(defhook nntime-get-device-location-name-and-updated-time "_ZN2nn4time6detail35GetDeviceLocationNameAndUpdatedTimeEPNS0_12LocationNameEPNS0_20SteadyClockTimePointE"
  :family nn-time :ret :void :args ((name :addr) (point :addr))
  (when (/= *nntime-count* 0)
    (dotimes (i +nntime-loc-size+) (ww8 (+ name i) (aref *nntime-loc* i)))
    (nntime-put-point point *nntime-context-start*))
  nil)

(defhook nntime-set-device-location-name "_ZN2nn4time21SetDeviceLocationNameERKNS0_12LocationNameE"
  :family nn-time :ret :void :args ((name :addr))
  (declare (ignore name))
  nil)

(defhook nntime-to-posix-time "_ZN2nn4time11ToPosixTimeEPiPNS0_9PosixTimeEiRKNS0_12CalendarTimeE"
  :family nn-time :ret :u32 :args ((count :addr) (out :addr) (max :i32) (cal :addr))
  (if (= *nntime-count* 0)
      +nntime-not-initialized+
      (nntime-to-posix-impl count out max cal *nntime-tz-offset*)))

(defhook nntime-to-posix-time-rule "_ZN2nn4time11ToPosixTimeEPiPNS0_9PosixTimeEiRKNS0_12CalendarTimeERKNS0_12TimeZoneRuleE"
  :family nn-time :ret :u32 :args ((count :addr) (out :addr) (max :i32) (cal :addr) (rule :addr))
  (if (= *nntime-count* 0)
      +nntime-not-initialized+
      (if (/= (wr32 rule) +nntime-rule-magic+)
          +nntime-invalid-pointer+
          (nntime-to-posix-impl count out max cal (sext 32 (wr32 (+ rule 4)))))))
