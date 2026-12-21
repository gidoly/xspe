;;;; time.lisp - time:u, time:a and time:s: the steady clock, the system clocks, their shared memory, the UTC zone.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/time.c at d0e7cedb^, the
;;;; last commit that has it ([SCARLETNX]: ScarletNX answers nn::time
;;;; natively since, src/nx/nn/time.c), which is ported from Eden
;;;; (src/core/hle/service/psc/time/static.cpp, shared_memory.h,
;;;; shared_memory.cpp, common.h, errors.h,
;;;; clocks/standard_steady_clock_core.cpp,
;;;; src/core/hle/service/glue/time/manager.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2023 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's time.swipc first declared them (src/os/horizon/ipc/ifaces.lisp). time:u, an application's, is the
;;;; same interface as time:a and time:s (defipc-alias, as ScarletNX's
;;;; services.c registers it), with every write refused: NoCapability. Its
;;;; clocks and its time zone service are read-only too (each object keeps
;;;; the name of the service it came from, *OBJ-NAME*).
;;;;
;;;;   * The steady clock counts the system counter's seconds (the host's
;;;;     monotonic counter on host threads, the virtual clock from 0 at
;;;;     boot in a deterministic run), with a source id of its own (fixed:
;;;;     the console makes a new one when its RTC resets). Because shared
;;;;     memory carries steady base 0 and libnx adds armTicksToNs(CNTPCT_EL0),
;;;;     IPC and shared memory agree in both modes.
;;;;   * Every system clock (the user's, the network's, the local and the
;;;;     ephemeral network one) has one context, taken at the boot on the
;;;;     steady clock: the time then is the host's (the Unix epoch's
;;;;     seconds), or 2026-01-01 00:00:00 UTC in a deterministic run, as
;;;;     the nds machine takes it. A write that time:a or time:s may make is
;;;;     not kept (said once): the clocks are the run's.
;;;;   * The time zone is UTC, the only rule here: the device's location is
;;;;     "UTC", the list of locations has it alone, and LoadTimeZoneRule
;;;;     knows "UTC", "Etc/UTC", "GMT" and "Etc/GMT" (NotFound for another).
;;;;     A rule is ScarletNX's own form, which the SDK only hands back: the
;;;;     magic "SNXZ", the offset east of UTC in seconds (0) and the
;;;;     abbreviation ("UTC"), then zeros; a buffer without the magic is
;;;;     InvalidPointer. A calendar time is the proleptic Gregorian calendar
;;;;     (H. Hinnant's days_from_civil and civil_from_days, as ScarletNX's);
;;;;     a year out of i16, OutOfRange; a field out of its range,
;;;;     InvalidPointer. ToPosixTime gives one time (no daylight saving).
;;;;   * The shared memory (0x1000 bytes, the program maps it read-only),
;;;;     each value as a counter and two copies the counter's parity picks:
;;;;     the steady clock's base in ns and its source at 0x00, the user's
;;;;     and the network's contexts at 0x38 and 0x80, the automatic
;;;;     correction (on) at 0xC8, and at 0xD0 the continuous adjustment that
;;;;     newer SDKs compute the steady clock from (no drift: the uptime it
;;;;     was set at, the base as both bounds, the source).
;;;;   * The snapshots (nn::time::sf::ClockSnapshot, 0xD0 bytes), the span
;;;;     between two and the user's change between two: ScarletNX's.
;;;;
;;;; Results: Switchbrew "Error codes", module 116.

(in-package :os.horizon.service)

(defipc-alias "time:u" "nn::timesrv::detail::service::IStaticService")

(defconstant rc-time-no-capability #x274)      ; 116-1 NoCapability
(defconstant rc-time-offset-invalid #xCC74)    ; 116-102 OffsetInvalid
(defconstant rc-time-not-comparable #x19074)   ; 116-200 NotComparable
(defconstant rc-time-overflowed #x19274)       ; 116-201 Overflowed
(defconstant rc-time-invalid-pointer #x70A74)  ; 116-901 InvalidPointer
(defconstant rc-time-out-of-range #x70C74)     ; 116-902 OutOfRange
(defconstant rc-time-not-found #x7BA74)        ; 116-989 NotFound

(defconstant +time-u+ #x753A656D6974)          ; "time:u" as sm reads it
(defconstant +time-ns+ 1000000000)
(defconstant +time-initial-year+ 2019)         ; set:sys's standard_user_clock_initial_year on 12.1.0
(defconstant +time-source-lo+ #x4E4C2A5F0B31C977) ; the steady clock's source id: a version 4 UUID, fixed
(defconstant +time-source-hi+ #x6D1F0E54A9B3D284)
(defconstant +time-rule-magic+ #x5A584E53)     ; "SNXZ"
(defconstant +time-utc+ #x435455)              ; "UTC"
(defconstant +time-no-rule+ #x7FFFFFFF)
(defconstant +time-shm-size+ #x1000)

(declaim (type (signed-byte 64) *time-context-offset* *time-internal-offset*)
         (type (unsigned-byte 32) *time-shm* *time-said*))
(defparameter *time-context-offset* 0)   ; every system clock's: the posix time when the steady clock was 0
(defparameter *time-internal-offset* 0)  ; ISteadyClock internal offset (promoted from stubs/timesrv.lisp, UNVERIFIED)
(defparameter *time-shm* 0)
(defparameter *time-said* 0)             ; bit 0: a write not kept said

;;; ---- the clocks ----------------------------------------------------------------------------------

(declaim (notinline time-counter-ticks time-host-usec)) ; a test gives its own host clock (timehost.lisp)

(defun time-counter-ticks ()
  "the host's A64 system counter ticks"
  (host-a64-counter +a64-cntfrq+))

(defun time-host-usec ()
  "the host's wall clock, microseconds since the Unix epoch"
  (host-time-usec 1))

(defun time-uptime-ns ()
  "the system counter in nanoseconds (what armTicksToNs(CNTPCT_EL0) computes):
   the host's monotonic counter on host threads, the virtual clock in a deterministic run"
  (if (sched-host-mode-p)
      (let* ((ticks (time-counter-ticks))
             (secs (floor ticks +a64-cntfrq+))
             (rem (mod ticks +a64-cntfrq+)))
        (declare (type (unsigned-byte 64) ticks secs rem))
        (+ (* secs +time-ns+) (floor (* rem +time-ns+) +a64-cntfrq+)))
      (* (clock-now) 1000)))

(defun time-steady ()
  "the steady clock's value: whole seconds of the system counter"
  (if (sched-host-mode-p)
      (floor (time-counter-ticks) +a64-cntfrq+)
      (floor (clock-now) 1000000)))

(defun time-wall-seconds ()
  "the posix time now: the host's, or the deterministic epoch and the virtual clock"
  (if (sched-host-mode-p)
      (floor (time-host-usec) 1000000)
      (+ +time-deterministic-epoch+ (time-steady))))

(defun time-guest-date (host-date)
  "HOST-DATE (a file's, seconds since 1970 on the host's clock) on the guest's clock: the guest's now less
   the date's age on the host, never before 0. A file keeps its order, and it is never in the guest's future.
   On host threads the two clocks are the same, and the date stays"
  (declare (type (unsigned-byte 64) host-date))
  (if (sched-host-mode-p)
      host-date
      (let* ((host (floor (time-host-usec) 1000000))
             (age (if (> host host-date) (- host host-date) 0))
             (now (time-wall-seconds)))
        (declare (type (unsigned-byte 64) host age now))
        (if (> now age) (- now age) 0))))

;;; ---- the calendar --------------------------------------------------------------------------------

(defun days-from-civil (y m d)
  "the days since 1970-01-01 of the proleptic Gregorian date Y-M-D"
  (declare (type (signed-byte 64) y m d))
  (let* ((yy (if (<= m 2) (- y 1) y))
         (era (floor yy 400))
         (yoe (- yy (* era 400)))
         (doy (+ (floor (+ (* 153 (if (> m 2) (- m 3) (+ m 9))) 2) 5) (- d 1)))
         (doe (+ (* yoe 365) (floor yoe 4) (- (floor yoe 100)) doy)))
    (declare (type (signed-byte 64) yy era yoe doy doe))
    (+ (* era 146097) doe -719468)))

;; the calendar time of posix time T at OFFSET seconds east of UTC, as the word CalendarTime's 8 bytes make,
;; and the day of the week and of the year -> the word; *TIME-DOW* and *TIME-DOY*; 0 for a year past i16
(declaim (type (unsigned-byte 32) *time-dow* *time-doy*) (type (unsigned-byte 8) *time-range*))
(defparameter *time-dow* 0)
(defparameter *time-doy* 0)
(defparameter *time-range* 0)             ; 1: the last calendar's year is out of i16

(defun time-calendar (tm offset)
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
    (setq *time-range* (if (or (< y -32768) (> y 32767)) 1 0))
    (setq *time-dow* (wrap 32 (+ (- days (* (floor (+ days 4) 7) 7)) 4))
          *time-doy* (wrap 32 (- days (days-from-civil y 1 1))))
    (logior (ldb (byte 16 0) y) (ash m 16) (ash d 24) (ash (floor secs 3600) 32)
            (ash (mod (floor secs 60) 60) 40) (ash (mod secs 60) 48))))

(defun time-put-calendar (calendar info tm offset &optional (abbrev +time-utc+))
  "the CalendarTime and CalendarAdditionalInfo of posix time TM at the reply's offsets -> the result"
  (declare (type (unsigned-byte 32) calendar info) (type (signed-byte 64) tm offset)
           (type (unsigned-byte 64) abbrev))
  (let ((w (time-calendar tm offset)))
    (declare (type (unsigned-byte 64) w))
    (if (= *time-range* 1)
        rc-time-out-of-range
        (progn (out-put calendar 8 w)
               (out-put info 4 *time-dow*)
               (out-put (+ info 4) 4 *time-doy*)
               (out-put (+ info 8) 8 abbrev)
               (out-put (+ info 16) 1 0)
               (out-put (+ info 20) 4 (ldb (byte 32 0) offset))
               rc-ok))))

(defun s8 (a) (declare (type (unsigned-byte 64) a)) (sext 8 (wr8 a)))

(defun time-days-in-month (y m)
  "days in Gregorian month M (1..12) of year Y"
  (declare (type (signed-byte 64) y m))
  (case m
    (2 (if (and (= (mod y 4) 0) (or (/= (mod y 100) 0) (= (mod y 400) 0))) 29 28))
    ((4 6 9 11) 30)
    (otherwise 31)))

(defun time-from-calendar (cal offset)
  "the posix time of the CalendarTime at guest address CAL; *TIME-RANGE* 1 for a field out of its range"
  (declare (type (unsigned-byte 64) cal) (type (signed-byte 64) offset))
  (let ((y (sext 16 (logior (wr8 cal) (ash (wr8 (+ cal 1)) 8))))
        (m (s8 (+ cal 2))) (d (s8 (+ cal 3))) (h (s8 (+ cal 4))) (mi (s8 (+ cal 5))) (s (s8 (+ cal 6))))
    (declare (type (signed-byte 64) y m d h mi s))
    (if (or (< m 1) (> m 12) (< d 1) (> d (time-days-in-month y m))
            (< h 0) (> h 23) (< mi 0) (> mi 59) (< s 0) (> s 59))
        (progn (setq *time-range* 1) 0)
        (progn (setq *time-range* 0)
               (- (+ (* (days-from-civil y m d) 86400) (* h 3600) (* mi 60) s) offset)))))

;;; ---- the rules -----------------------------------------------------------------------------------

(defmacro time-name-is (a s)
  "the location name at A is the string literal S, NUL-terminated"
  (let ((e (gensym "A")))
    `(let ((,e ,a))
       (and ,@(loop for c across s for k from 0 collect `(= (wr8 (+ ,e ,k)) ,(char-code c)))
            (= (wr8 (+ ,e ,(length s))) 0)))))

(defun time-rule-abbrev (offset)
  "the 8-byte zone abbreviation word for OFFSET seconds east of UTC, signed by OFFSET's sign ([SCARLETNX] f07da5d61)"
  (declare (type (signed-byte 64) offset))
  (if (= offset 0)
      +time-utc+
      (let* ((neg (< offset 0))
             (secs (if neg (- offset) offset))
             (hh (mod (floor secs 3600) 100))
             (mm (mod (floor secs 60) 60))
             (sign (if neg 45 43))
             (w (logior sign
                        (ash (+ 48 (floor hh 10)) 8)
                        (ash (+ 48 (mod hh 10)) 16))))
        (declare (type (unsigned-byte 64) secs hh mm sign w))
        (if (/= (mod offset 3600) 0)
            (logior w (ash (+ 48 (floor mm 10)) 24) (ash (+ 48 (mod mm 10)) 32))
            w))))

(defun time-find-rule-offset (a)
  "UTC offset in seconds for the location name at A, or +TIME-NO-RULE+ when unknown"
  (declare (type (unsigned-byte 64) a))
  (cond ((or (time-name-is a "UTC") (time-name-is a "Etc/UTC") (time-name-is a "GMT") (time-name-is a "Etc/GMT"))
         0)
        ((and (= (wr8 a) 69) (= (wr8 (+ a 1)) 116) (= (wr8 (+ a 2)) 99) (= (wr8 (+ a 3)) 47) ; "Etc/"
              (= (wr8 (+ a 4)) 71) (= (wr8 (+ a 5)) 77) (= (wr8 (+ a 6)) 84))                ; "GMT"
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
                       (t +time-no-rule+)))
               +time-no-rule+)))
        (t +time-no-rule+)))

(defun time-put-name (off)
  "the location \"UTC\" at offset OFF of the reply's data, NUL-padded to 0x24 bytes"
  (declare (type (unsigned-byte 32) off))
  (out-put off 8 +time-utc+)
  (dotimes (i 7) (out-put (+ off 8 (* 4 i)) 4 0))
  nil)

(defun time-rule-ok (rule size)
  (declare (type (unsigned-byte 64) rule size))
  (and (>= size 16) (/= rule 0) (= (wr32 rule) +time-rule-magic+)))

;;; ---- the writes, the objects ---------------------------------------------------------------------

(defun time-write (self)
  "a write of a clock or a setting: refused to time:u, not kept for time:a and time:s"
  (declare (type (unsigned-byte 32) self))
  (if (= (aref *obj-name* self) +time-u+)
      rc-time-no-capability
      (progn (when (= (logand *time-said* 1) 0)
               (setq *time-said* (logior *time-said* 1))
               (ipc-say 1 "time: a clock or a setting is written: not kept, the clocks are the run's"))
             rc-ok)))

;; an object of IFACE out into VAR, with the name of SELF's service -> the result
(defmacro time-give (var iface)
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) (aref *obj-name* self))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max) rc-out-of-handles (progn (setq ,var (+ ,o 1)) rc-ok)))))

(defmacro time-event (var)
  `(progn (setq ,var (event-give 0)) (if (= ,var 0) rc-out-of-handles rc-ok)))

;; a time point (value, source) and a context (offset, time point) at offset OFF of the reply's data
(defun time-put-point (off value)
  (declare (type (unsigned-byte 32) off) (type (signed-byte 64) value))
  (out-put off 8 (ldb (byte 64 0) value))
  (out-put (+ off 8) 8 +time-source-lo+)
  (out-put (+ off 16) 8 +time-source-hi+)
  nil)

(defun time-put-context (off)
  (declare (type (unsigned-byte 32) off))
  (out-put off 8 (ldb (byte 64 0) *time-context-offset*))
  (time-put-point (+ off 8) 0)
  nil)

(defun time-source-at-p (a)
  "the source id at guest address A is the steady clock's"
  (declare (type (unsigned-byte 64) a))
  (and (= (wr64 a) +time-source-lo+) (= (wr64 (+ a 8)) +time-source-hi+)))

;;; ---- the shared memory ---------------------------------------------------------------------------

(defun time-shm-word (at value size i v)
  "word I (8 bytes) of a value of SIZE bytes at AT, whose copies start VALUE bytes in, in the copy the
   next counter picks"
  (declare (type (unsigned-byte 32) at value size i) (type (unsigned-byte 64) v))
  (let* ((p (+ (shm-at *time-shm*) at)) (c (wrap 32 (+ (wr32 p) 1))))
    (declare (type (unsigned-byte 64) p) (type (unsigned-byte 32) c))
    (ww64 (+ p value (* (logand c 1) size) (* 8 i)) v)
    nil))

(defun time-shm-bump (at)
  (declare (type (unsigned-byte 32) at))
  (let ((p (+ (shm-at *time-shm*) at)))
    (declare (type (unsigned-byte 64) p))
    (ww32 p (wrap 32 (+ (wr32 p) 1)))
    nil))

(defun time-shm-context (at)
  (declare (type (unsigned-byte 32) at))
  (time-shm-word at 8 #x20 0 (ldb (byte 64 0) *time-context-offset*))
  (time-shm-word at 8 #x20 1 0)
  (time-shm-word at 8 #x20 2 +time-source-lo+)
  (time-shm-word at 8 #x20 3 +time-source-hi+)
  (time-shm-bump at))

(defun time-shm-init ()
  ;; the steady clock's base: 0 ns, its source
  (time-shm-word 0 8 #x18 0 0)
  (time-shm-word 0 8 #x18 1 +time-source-lo+)
  (time-shm-word 0 8 #x18 2 +time-source-hi+)
  (time-shm-bump 0)
  ;; the user's and the network's contexts
  (time-shm-context #x38)
  (time-shm-context #x80)
  ;; automatic correction: a byte at 4 + (counter & 1)
  (let ((p (+ (shm-at *time-shm*) #xC8)))
    (declare (type (unsigned-byte 64) p))
    (ww8 (+ p 4 (logand (+ (wr32 p) 1) 1)) 1)
    (time-shm-bump #xC8))
  ;; the continuous adjustment (0x38 bytes): the uptime it was set at, no drift, the base as both bounds, the source
  (time-shm-word #xD0 8 #x38 0 (time-uptime-ns))
  (dotimes (i 4) (time-shm-word #xD0 8 #x38 (+ i 1) 0))
  (time-shm-word #xD0 8 #x38 5 +time-source-lo+)
  (time-shm-word #xD0 8 #x38 6 +time-source-hi+)
  (time-shm-bump #xD0)
  nil)

;; time's part of SERVICES-RESET (hooks.lisp): the clocks taken, the shared memory written
(defun time-reset ()
  (setq *time-said* 0 *time-internal-offset* 0)
  (setq *time-context-offset* (- (time-wall-seconds) (time-steady)))
  (setq *time-shm* (shm-new +time-shm-size+ 1))
  (if (= *time-shm* shm-max)
      (ipc-say 0 "time: no shared memory is free")
      (time-shm-init))
  nil)

;;; ---- the snapshots -------------------------------------------------------------------------------

;; nn::time::sf::ClockSnapshot's fields
(defconstant snap-user-context #x00)
(defconstant snap-network-context #x20)
(defconstant snap-user-time #x40)
(defconstant snap-network-time #x48)
(defconstant snap-user-calendar #x50)
(defconstant snap-network-calendar #x58)
(defconstant snap-user-info #x60)
(defconstant snap-network-info #x78)
(defconstant snap-steady #x90)
(defconstant snap-location #xA8)
(defconstant snap-automatic #xCC)
(defconstant snap-type #xCD)
(defconstant snap-size #xD0)

(defun snap-put (buf size off n v)
  "N bytes of V at OFF of the snapshot buffer BUF of SIZE bytes, little-endian, the bytes past it dropped"
  (declare (type (unsigned-byte 64) buf size v) (type (unsigned-byte 32) off n))
  (dotimes (i n)
    (when (< (+ off i) size) (ww8 (+ buf off i) (ldb (byte 8 (* 8 i)) v))))
  nil)

(defun snap-get (buf size off n)
  "N bytes at OFF of the snapshot buffer BUF of SIZE bytes; 0 past it"
  (declare (type (unsigned-byte 64) buf size) (type (unsigned-byte 32) off n))
  (let ((v 0))
    (declare (type (unsigned-byte 64) v))
    (dotimes (i n v)
      (when (< (+ off i) size) (setq v (logior v (ash (wr8 (+ buf off i)) (* 8 i))))))))

(defun snap-put-calendar (buf size coff ioff tm)
  (declare (type (unsigned-byte 64) buf size) (type (unsigned-byte 32) coff ioff) (type (signed-byte 64) tm))
  (snap-put buf size coff 8 (time-calendar tm 0))
  (snap-put buf size ioff 4 *time-dow*)
  (snap-put buf size (+ ioff 4) 4 *time-doy*)
  (snap-put buf size (+ ioff 8) 8 +time-utc+)
  nil)

(defun snap-put-context (buf size off ctx)
  "the context at guest address CTX (0: the clocks' own) into the snapshot at OFF"
  (declare (type (unsigned-byte 64) buf size ctx) (type (unsigned-byte 32) off))
  (if (= ctx 0)
      (progn (snap-put buf size off 8 (ldb (byte 64 0) *time-context-offset*))
             (snap-put buf size (+ off 8) 8 0)
             (snap-put buf size (+ off 16) 8 +time-source-lo+)
             (snap-put buf size (+ off 24) 8 +time-source-hi+))
      (dotimes (i 4) (snap-put buf size (+ off (* 8 i)) 8 (wr64 (+ ctx (* 8 i))))))
  nil)

(defun snapshot (kind user network buf size)
  "a snapshot of KIND from the contexts at USER and NETWORK (0: the clocks' own) into BUF -> the result"
  (declare (type (unsigned-byte 64) user network buf size) (type (unsigned-byte 8) kind))
  (let ((now (time-steady)))
    (declare (type (signed-byte 64) now))
    (if (not (or (= user 0) (time-source-at-p (+ user 16))))
        rc-time-offset-invalid
        (let* ((uoff (if (= user 0) *time-context-offset* (sext 64 (wr64 user))))
               (utime (+ uoff now))
               (ntime (cond ((= network 0) (+ *time-context-offset* now))
                            ((time-source-at-p (+ network 16)) (+ (sext 64 (wr64 network)) now))
                            (t 0))))
          (declare (type (signed-byte 64) uoff utime ntime))
          (if (or (= (progn (time-calendar utime 0) *time-range*) 1) (= (progn (time-calendar ntime 0) *time-range*) 1))
              rc-time-out-of-range
              (progn
                (dotimes (i snap-size) (when (< i size) (ww8 (+ buf i) 0)))
                (snap-put-context buf size snap-user-context user)
                (snap-put-context buf size snap-network-context network)
                (snap-put buf size snap-user-time 8 (ldb (byte 64 0) utime))
                (snap-put buf size snap-network-time 8 (ldb (byte 64 0) ntime))
                (snap-put-calendar buf size snap-user-calendar snap-user-info utime)
                (snap-put-calendar buf size snap-network-calendar snap-network-info ntime)
                (snap-put buf size snap-steady 8 (ldb (byte 64 0) now))
                (snap-put buf size (+ snap-steady 8) 8 +time-source-lo+)
                (snap-put buf size (+ snap-steady 16) 8 +time-source-hi+)
                (snap-put buf size snap-location 8 +time-utc+)
                (snap-put buf size snap-automatic 1 1)
                (snap-put buf size snap-type 1 kind)
                rc-ok))))))

(defun snap-same-source (a asize aoff b bsize boff)
  "the source ids of the time points at AOFF of snapshot A and BOFF of B are the same"
  (declare (type (unsigned-byte 64) a asize b bsize) (type (unsigned-byte 32) aoff boff))
  (and (= (snap-get a asize (+ aoff 8) 8) (snap-get b bsize (+ boff 8) 8))
       (= (snap-get a asize (+ aoff 16) 8) (snap-get b bsize (+ boff 16) 8))))

;;; ---- the interfaces ------------------------------------------------------------------------------

(defipc-command "nn::timesrv::detail::service::ISystemClock" 0 "GetCurrentTime"
  :outs ((time "nn::time::PosixTime"))
  (setq time (+ *time-context-offset* (time-steady))) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISystemClock" 1 "SetCurrentTime"
  :args ((time "nn::time::PosixTime"))
  (time-write self))

(defipc-command "nn::timesrv::detail::service::ISystemClock" 2 "GetSystemClockContext"
  :outs ((context "nn::time::SystemClockContext"))
  (time-put-context context) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISystemClock" 3 "SetSystemClockContext"
  :args ((context "nn::time::SystemClockContext"))
  (time-write self))

(defipc-command "nn::timesrv::detail::service::ISystemClock" 4 "GetOperationEventReadableHandle"
  :out-handles ((event copy))
  (time-event event))

(defipc-command "nn::timesrv::detail::service::ISteadyClock" 0 "GetCurrentTimePoint"
  :outs ((time-point "nn::time::SteadyClockTimePoint"))
  (time-put-point time-point (time-steady)) rc-ok)

;; UNVERIFIED: steady clock test/internal/RTC query implementations + promoted time handlers
(defipc-command "nn::timesrv::detail::service::ISteadyClock" 2 "GetTestOffset"
  :outs ((offset "nn::TimeSpanType"))
  (setq offset 0) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISteadyClock" 3 "SetTestOffset"
  :args ((offset "nn::TimeSpanType"))
  (time-write self))

(defipc-command "nn::timesrv::detail::service::ISteadyClock" 100 "GetRtcValue"
  :outs ((value i64))
  (setq value (time-wall-seconds)) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISteadyClock" 101 "IsRtcResetDetected"
  :outs ((detected b8))
  (setq detected 0) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISteadyClock" 102 "GetSetupResultValue"
  :outs ((result u32))
  (setq result 0) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISteadyClock" 200 "GetInternalOffset"
  :outs ((offset "nn::TimeSpanType"))
  (setq offset *time-internal-offset*) rc-ok)

;; UNVERIFIED: promoted from stubs/timesrv.lisp
(defipc-command "nn::timesrv::detail::service::ISteadyClock" 201 "SetInternalOffset"
  :args ((offset "nn::TimeSpanType"))
  (let ((rc (time-write self)))
    (when (= rc rc-ok) (setq *time-internal-offset* offset))
    rc))

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 0 "GetDeviceLocationName"
  :outs ((name "nn::time::LocationName"))
  (time-put-name name) rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 1 "SetDeviceLocationName"
  :args ((name "nn::time::LocationName"))
  (time-write self))

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 2 "GetTotalLocationNameCount"
  :outs ((count i32))
  (setq count 1) rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 3 "LoadLocationNameList"
  :args ((index i32))
  :buffers ((names #x6 (bytes #x24)))
  :outs ((count i32))
  (cond ((< index 0) rc-time-invalid-pointer)
        ((or (> index 0) (< names-size #x24)) (setq count 0) rc-ok)
        (t (dotimes (i #x24) (ww8 (+ names i) 0))
           (ww8 names 85) (ww8 (+ names 1) 84) (ww8 (+ names 2) 67)   ; "UTC"
           (setq count 1)
           rc-ok)))

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 4 "LoadTimeZoneRule"
  :args ((name "nn::time::LocationName"))
  :buffers ((rule #x16 (bytes #x4000)))
  (let ((off (time-find-rule-offset name)))
    (declare (type (signed-byte 64) off))
    (cond ((= off +time-no-rule+) rc-time-not-found)
          ((< rule-size 16) rc-time-invalid-pointer)
          (t (dotimes (i rule-size) (ww8 (+ rule i) 0))
             (ww32 rule +time-rule-magic+)
             (ww32 (+ rule 4) (ldb (byte 32 0) off))
             (ww64 (+ rule 8) (time-rule-abbrev off))
             rc-ok))))

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 5 "GetTimeZoneRuleVersion"
  :outs ((version "nn::time::TimeZoneRuleVersion"))
  (out-put version 8 #x613132303232)       ; "2021a"
  (out-put (+ version 8) 8 0)
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 6 "GetDeviceLocationNameAndUpdatedTime"
  :outs ((name "nn::time::LocationName") (time-point "nn::time::SteadyClockTimePoint"))
  (time-put-name name)
  (time-put-point time-point 0)
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 20 "GetDeviceLocationNameOperationEventReadableHandle"
  :out-handles ((event copy))
  (time-event event))

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 100 "ToCalendarTime"
  :args ((time "nn::time::PosixTime"))
  :buffers ((rule #x15 (bytes #x4000)))
  :outs ((calendar "nn::time::CalendarTime") (info "nn::time::sf::CalendarAdditionalInfo"))
  (if (time-rule-ok rule rule-size)
      (time-put-calendar calendar info time (sext 32 (wr32 (+ rule 4))) (wr64 (+ rule 8)))
      rc-time-invalid-pointer))

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 101 "ToCalendarTimeWithMyRule"
  :args ((time "nn::time::PosixTime"))
  :outs ((calendar "nn::time::CalendarTime") (info "nn::time::sf::CalendarAdditionalInfo"))
  (time-put-calendar calendar info time 0))

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 201 "ToPosixTime"
  :args ((calendar "nn::time::CalendarTime"))
  :buffers ((rule #x15 (bytes #x4000)) (times #xA (bytes 8)))
  :outs ((count i32))
  (if (not (time-rule-ok rule rule-size))
      rc-time-invalid-pointer
      (let ((tm (time-from-calendar calendar (sext 32 (wr32 (+ rule 4))))))
        (cond ((= *time-range* 1) rc-time-invalid-pointer)
              ((< times-size 8) rc-time-invalid-pointer)
              (t (ww64 times (ldb (byte 64 0) tm)) (setq count 1) rc-ok)))))

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 202 "ToPosixTimeWithMyRule"
  :args ((calendar "nn::time::CalendarTime"))
  :buffers ((times #xA (bytes 8)))
  :outs ((count i32))
  (let ((tm (time-from-calendar calendar 0)))
    (cond ((= *time-range* 1) rc-time-invalid-pointer)
          ((< times-size 8) rc-time-invalid-pointer)
          (t (ww64 times (ldb (byte 64 0) tm)) (setq count 1) rc-ok))))

(defipc-command "nn::timesrv::detail::service::IStaticService" 0 "GetStandardUserSystemClock"
  :out-objects ((clock "nn::timesrv::detail::service::ISystemClock"))
  (time-give clock "nn::timesrv::detail::service::ISystemClock"))

(defipc-command "nn::timesrv::detail::service::IStaticService" 1 "GetStandardNetworkSystemClock"
  :out-objects ((clock "nn::timesrv::detail::service::ISystemClock"))
  (time-give clock "nn::timesrv::detail::service::ISystemClock"))

(defipc-command "nn::timesrv::detail::service::IStaticService" 2 "GetStandardSteadyClock"
  :out-objects ((clock "nn::timesrv::detail::service::ISteadyClock"))
  (time-give clock "nn::timesrv::detail::service::ISteadyClock"))

(defipc-command "nn::timesrv::detail::service::IStaticService" 3 "GetTimeZoneService"
  :out-objects ((service "nn::timesrv::detail::service::ITimeZoneService"))
  (time-give service "nn::timesrv::detail::service::ITimeZoneService"))

(defipc-command "nn::timesrv::detail::service::IStaticService" 4 "GetStandardLocalSystemClock"
  :out-objects ((clock "nn::timesrv::detail::service::ISystemClock"))
  (time-give clock "nn::timesrv::detail::service::ISystemClock"))

(defipc-command "nn::timesrv::detail::service::IStaticService" 5 "GetEphemeralNetworkSystemClock"
  :out-objects ((clock "nn::timesrv::detail::service::ISystemClock"))
  (time-give clock "nn::timesrv::detail::service::ISystemClock"))

(defipc-command "nn::timesrv::detail::service::IStaticService" 20 "GetSharedMemoryNativeHandle"
  :out-handles ((shared-memory copy))
  (setq shared-memory (if (= *time-shm* shm-max) 0 (shm-new-handle *time-shm*)))
  (if (= shared-memory 0) rc-out-of-handles rc-ok))

(defipc-command "nn::timesrv::detail::service::IStaticService" 30 "GetStandardNetworkClockOperationEventReadableHandle"
  :out-handles ((event copy))
  (time-event event))

(defipc-command "nn::timesrv::detail::service::IStaticService" 31 "GetEphemeralNetworkClockOperationEventReadableHandle"
  :out-handles ((event copy))
  (time-event event))

(defipc-command "nn::timesrv::detail::service::IStaticService" 50 "SetStandardSteadyClockInternalOffset"
  :args ((offset "nn::TimeSpanType"))
  (let ((rc (time-write self)))
    (when (= rc rc-ok) (setq *time-internal-offset* offset))
    rc))

(defipc-command "nn::timesrv::detail::service::IStaticService" 100 "IsStandardUserSystemClockAutomaticCorrectionEnabled"
  :outs ((enabled b8))
  (setq enabled 1) rc-ok)

(defipc-command "nn::timesrv::detail::service::IStaticService" 101 "SetStandardUserSystemClockAutomaticCorrectionEnabled"
  :args ((enabled b8))
  (time-write self))

(defipc-command "nn::timesrv::detail::service::IStaticService" 102 "GetStandardUserSystemClockInitialYear"
  :outs ((year i32))
  (setq year +time-initial-year+) rc-ok)

;; the network clock was set at the boot, well within the accuracy the console asks of it (30 days)
(defipc-command "nn::timesrv::detail::service::IStaticService" 200 "IsStandardNetworkSystemClockAccuracySufficient"
  :outs ((sufficient b8))
  (setq sufficient 1) rc-ok)

;; UNVERIFIED: last automatic correction update time (steady clock time point at boot)
(defipc-command "nn::timesrv::detail::service::IStaticService" 201 "GetStandardUserSystemClockAutomaticCorrectionUpdatedTime"
  :outs ((time-point "nn::time::SteadyClockTimePoint"))
  (time-put-point time-point 0) rc-ok)

;; the context's time when the steady clock started counting (uptime 0)
(defipc-command "nn::timesrv::detail::service::IStaticService" 300 "CalculateMonotonicSystemClockBaseTimePoint"
  :args ((context "nn::time::SystemClockContext"))
  :outs ((time i64))
  (if (time-source-at-p (+ context 16))
      (progn (setq time (sext 64 (wr64 context))) rc-ok)
      rc-time-offset-invalid))

(defipc-command "nn::timesrv::detail::service::IStaticService" 400 "GetClockSnapshot"
  :args ((type u8))
  :buffers ((snapshot #x1A (bytes #xD0)))
  (snapshot type 0 0 snapshot snapshot-size))

(defipc-command "nn::timesrv::detail::service::IStaticService" 401 "GetClockSnapshotFromSystemClockContext"
  :args ((type u8) (user-context "nn::time::SystemClockContext") (network-context "nn::time::SystemClockContext"))
  :buffers ((snapshot #x1A (bytes #xD0)))
  (snapshot type user-context network-context snapshot snapshot-size))

;; how far the user moved the user clock between two snapshots: none when the network corrected it
(defipc-command "nn::timesrv::detail::service::IStaticService" 500 "CalculateStandardUserSystemClockDifferenceByUser"
  :buffers ((a #x19 (bytes #xD0)) (b #x19 (bytes #xD0)))
  :outs ((difference "nn::TimeSpanType"))
  (let ((oa (sext 64 (snap-get a a-size snap-user-context 8))) (ob (sext 64 (snap-get b b-size snap-user-context 8)))
        (same 1))
    (declare (type (signed-byte 64) oa ob) (type (unsigned-byte 8) same))
    (dotimes (i 4)
      (unless (= (snap-get a a-size (+ snap-user-context (* 8 i)) 8) (snap-get b b-size (+ snap-user-context (* 8 i)) 8))
        (setq same 0)))
    (setq difference
          (cond ((or (= same 1) (not (snap-same-source a a-size (+ snap-user-context 8) b b-size (+ snap-user-context 8))))
                 0)
                ((or (= (snap-get a a-size snap-automatic 1) 0) (= (snap-get b b-size snap-automatic 1) 0))
                 (* (- ob oa) +time-ns+))
                ((or (snap-same-source a a-size (+ snap-network-context 8) a a-size snap-steady)
                     (snap-same-source b b-size (+ snap-network-context 8) b b-size snap-steady))
                 0)
                (t (* (- ob oa) +time-ns+))))
    rc-ok))

;; the time between two snapshots, by the steady clock when it counted both, else by the network clock
(defipc-command "nn::timesrv::detail::service::IStaticService" 501 "CalculateSpanBetween"
  :buffers ((a #x19 (bytes #xD0)) (b #x19 (bytes #xD0)))
  :outs ((span "nn::TimeSpanType"))
  (let ((ta 0) (tb 0) (r rc-ok))
    (declare (type (signed-byte 64) ta tb) (type (unsigned-byte 32) r))
    (if (snap-same-source a a-size snap-steady b b-size snap-steady)
        (setq ta (sext 64 (snap-get a a-size snap-steady 8)) tb (sext 64 (snap-get b b-size snap-steady 8)))
        (progn (setq ta (sext 64 (snap-get a a-size snap-network-time 8))
                     tb (sext 64 (snap-get b b-size snap-network-time 8)))
               (when (or (= ta 0) (= tb 0)) (setq r rc-time-not-comparable))))
    (cond ((/= r rc-ok) r)
          ((or (and (> tb 0) (< ta (- tb #x7FFFFFFFFFFFFFFF))) (and (< tb 0) (> ta (+ tb #x7FFFFFFFFFFFFFFF))))
           rc-time-overflowed)
          ((or (> (- tb ta) (floor #x7FFFFFFFFFFFFFFF +time-ns+)) (< (- tb ta) (- (floor #x7FFFFFFFFFFFFFFF +time-ns+))))
           rc-time-overflowed)
          (t (setq span (* (- tb ta) +time-ns+)) rc-ok))))

;;; ---- promoted time family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 8) *timeal-enabled*)
  (type (unsigned-byte 32)
        *time-mgr-local-ev* *time-mgr-net-ev* *time-mgr-eph-net-ev*
        *time-mgr-auto-corr-ev* *time-mgr-alarm-upd-ev*
        *time-alarm-ev* *time-pwr-req-ev*)
)

(defparameter *timeal-enabled* 0)
(defparameter *time-mgr-local-ev* event-max)
(defparameter *time-mgr-net-ev* event-max)
(defparameter *time-mgr-eph-net-ev* event-max)
(defparameter *time-mgr-auto-corr-ev* event-max)
(defparameter *time-mgr-alarm-upd-ev* event-max)
(defparameter *time-alarm-ev* event-max)
(defparameter *time-pwr-req-ev* event-max)

(defun time-extra-reset ()
  "reset time batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *timeal-enabled* 0
        *time-mgr-local-ev* event-max *time-mgr-net-ev* event-max
        *time-mgr-eph-net-ev* event-max *time-mgr-auto-corr-ev* event-max
        *time-mgr-alarm-upd-ev* event-max *time-alarm-ev* event-max
        *time-pwr-req-ev* event-max)
  nil)

(defmacro time-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 0 "GetStaticServiceAsUser"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::IStaticService"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::IStaticService" +time-u+))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 5 "GetStaticServiceAsAdmin"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::IStaticService"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::IStaticService"))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 6 "GetStaticServiceAsRepair"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::IStaticService"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::IStaticService"))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 9 "GetStaticServiceAsServiceManager"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::IStaticService"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::IStaticService"))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 20 "GetStandardSteadyClockCurrentTimePoint"
  :outs ((out-raw (bytes #x18 8)))
  (time-put-point out-raw (time-steady)) rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 50 "GetStandardLocalClockOperationEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (time-give-event *time-mgr-local-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 51 "GetStandardNetworkClockOperationEventForServiceManager"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (time-give-event *time-mgr-net-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 52 "GetEphemeralNetworkClockOperationEventForServiceManager"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (time-give-event *time-mgr-eph-net-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 60 "GetStandardUserSystemClockAutomaticCorrectionUpdatedEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (time-give-event *time-mgr-auto-corr-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 100 "SetStandardSteadyClockBaseTime"
  :args ((in-raw (bytes #x8 8)))
  (time-write self))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 200 "GetClosestAlarmUpdatedEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (time-give-event *time-mgr-alarm-upd-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 201 "CheckAndSignalAlarms"
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 202 "GetClosestAlarmInfo"
  :outs ((out-raw (bytes #x20 8)))
  (dotimes (i 4) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::timesrv::detail::service::IAlarmService" 0 "CreateWakeupAlarm"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::ISteadyClockAlarm"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::ISteadyClockAlarm"))

(defipc-command "nn::timesrv::detail::service::IAlarmService" 1 "CreateBackgroundTaskAlarm"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::ISteadyClockAlarm"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::ISteadyClockAlarm"))

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 0 "GetAlarmEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (time-give-event *time-alarm-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 1 "Enable"
  :args ((in-raw (bytes #x8 8)))
  (setq *timeal-enabled* 1) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 2 "Disable"
  (setq *timeal-enabled* 0) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 3 "IsEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *timeal-enabled*) rc-ok)

(defipc-command "nn::timesrv::detail::service::IPowerStateRequestHandler" 0 "GetPowerStateRequestEventReadableHandle"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (time-give-event *time-pwr-req-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::timesrv::detail::service::IPowerStateRequestHandler" 1 "GetAndClearPowerStateRequest"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 10 "CreateWakeLock"
  :out-objects ((out-obj0 "nn::psc::sf::IPmStateLock"))
  (sysmisc-give out-obj0 "nn::psc::sf::IPmStateLock"))

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 11 "DestroyWakeLock"
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 10 "SetupStandardSteadyClockCore"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 11 "SetupStandardLocalSystemClockCore"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 12 "SetupStandardNetworkSystemClockCore"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 13 "SetupStandardUserSystemClockCore"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 14 "SetupTimeZoneServiceCore"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 15 "SetupEphemeralNetworkSystemClockCore"
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 7 "SetDeviceLocationNameWithTimeZoneRule"
  :args ((in-raw (bytes #x24 4)))
  :buffers ((buf0 #x21))
  (time-write self))

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 8 "ParseTimeZoneBinary"
  :buffers ((buf0 #x16) (buf1 #x21))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)
