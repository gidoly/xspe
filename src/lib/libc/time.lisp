;;;; time.lisp - <time.h> ([C23] 7.29): the calendar. The clocks are the system's (tools/xcc/libc/sys.c).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; time_t counts seconds from 1970-01-01 00:00:00 UTC without leap seconds ([POSIX]), a choice C leaves open.
;;;; Which time zone is local is the system's (7.29.3): no system gives one here, so local time is UTC.
;;;; struct tm is, in ints from 0: sec, min, hour, mday, mon, year (from 1900), wday, yday, isdst; then, after
;;;; them, POSIX's long tm_gmtoff and char *tm_zone (the header of the layer).
;;;;
;;;; The calendar is the Gregorian one carried back: 400 years are 146097 days.

(in-package :libc)

(deflibc "difftime" ((a :long) (b :long)) :double (:clause "7.29.2.2")
  (- (conv :double a) (conv :double b)))

;; A divided by B (above 0), to the next integer down
(deflibc "__lc_floordiv" ((a :llong) (b :llong)) :llong (:clause "7.29.3")
  (if (< a 0)
      (- (truncate (- (+ a (conv :llong 1)) b) b) (conv :llong 0))
      (truncate a b)))

(deflibc "__lc_leap" ((y :llong)) :int (:clause "7.29.3")
  (if (and (= (rem y (conv :llong 4)) 0)
           (or (/= (rem y (conv :llong 100)) 0) (= (rem y (conv :llong 400)) 0)))
      1 0))

;; the days from 1970-01-01 to the first of January of year Y
(deflibc "__lc_year_start" ((y :llong)) :llong (:clause "7.29.3")
  (let ((p (- y (conv :llong 1))))
    (declare (type libc-llong p))
    (- (+ (* (conv :llong 365) (- y (conv :llong 1970)))
          (- (lc-__lc_floordiv p 4) (conv :llong 492))
          (- (lc-__lc_floordiv p 400) (conv :llong 4)))
       (- (lc-__lc_floordiv p 100) (conv :llong 19)))))

;; the days of the year before month M (0 to 12) begins
(deflibc "__lc_month_start" ((m :int) (leap :int)) :int (:clause "7.29.3")
  (let ((i 0) (d 0))
    (declare (type libc-int i d))
    (loop while (< i m) do
      (setq d (+ d (cond ((= i 1) (+ 28 leap))
                         ((or (= i 3) (= i 5) (= i 8) (= i 10)) 30)
                         (t 31))))
      (setq i (+ i 1)))
    d))

;; the broken-down time of T in UTC into TM; a year that no int holds is EOVERFLOW ([POSIX])
(deflibc "__lc_breakdown" ((tm :obj) (time :llong)) :obj (:clause "7.29.3.3")
  (let ((days (lc-__lc_floordiv time 86400)) (s 0) (y (conv :llong 0)) (yday 0) (leap 0) (m 0)
        (gmtoff (truncate (+ (* 9 (size-of :int)) (- (size-of :long) 1)) (size-of :long))))
    (declare (type libc-llong days y) (type libc-int s yday leap m) (type libc-size gmtoff))
    (setq s (conv :int (- time (* days (conv :llong 86400)))))
    ;; the year: a first estimate from the mean length, then stepped to the one that holds the day
    (setq y (+ (conv :llong 1970) (lc-__lc_floordiv (* days 400) 146097)))
    (loop while (< days (lc-__lc_year_start y)) do (setq y (- y (conv :llong 1))))
    (loop while (>= days (lc-__lc_year_start (+ y (conv :llong 1)))) do (setq y (+ y (conv :llong 1))))
    (unless (= (conv :llong (conv :int (- y (conv :llong 1900)))) (- y (conv :llong 1900)))
      (set-errno (errno-number :eoverflow))
      (ret (null-ptr)))
    (setq yday (conv :int (- days (lc-__lc_year_start y))))
    (setq leap (lc-__lc_leap y))
    (loop while (>= yday (lc-__lc_month_start (+ m 1) leap)) do (setq m (+ m 1)))
    (set-ref :int tm 0 (rem s 60))
    (set-ref :int tm 1 (rem (truncate s 60) 60))
    (set-ref :int tm 2 (truncate s 3600))
    (set-ref :int tm 3 (+ 1 (- yday (lc-__lc_month_start m leap))))
    (set-ref :int tm 4 m)
    (set-ref :int tm 5 (conv :int (- y (conv :llong 1900))))
    ;; 1970-01-01 was a Thursday
    (set-ref :int tm 6 (conv :int (- (+ days 4) (* (lc-__lc_floordiv (+ days 4) 7) (conv :llong 7)))))
    (set-ref :int tm 7 yday)
    (set-ref :int tm 8 0)
    (set-ref :long tm gmtoff 0)
    (set-ref :str tm
             (truncate (+ (* (+ gmtoff 1) (size-of :long)) (- (size-of :str) 1)) (size-of :str))
             (lit "GMT"))
    tm))

(deflibc "gmtime_r" ((time :obj) (tm :obj)) :obj (:clause "7.29.3.3")
  (lc-__lc_breakdown tm (conv :llong (ref :long time 0))))

(deflibc "gmtime" ((time :obj)) :obj (:clause "7.29.3.3")
  (lc-gmtime_r time (static-array tm-object :llong 8)))

(deflibc "localtime_r" ((time :obj) (tm :obj)) :obj (:clause "7.29.3.4")
  (lc-gmtime_r time tm))

(deflibc "localtime" ((time :obj)) :obj (:clause "7.29.3.4")
  (lc-gmtime time))

;; the members out of their ranges are carried into the next ones up (7.29.2.3), then all are set again
(deflibc "timegm" ((tm :obj)) :long (:clause "7.29.2.4")
  (let ((mon (conv :llong (ref :int tm 4)))
        (year (+ (conv :llong (ref :int tm 5)) (conv :llong 1900)))
        (carry (conv :llong 0))
        (time (conv :llong 0))
        (result 0))
    (declare (type libc-llong mon year carry time) (type libc-long result))
    (setq carry (lc-__lc_floordiv mon 12))
    (setq year (+ year carry))
    (setq mon (- mon (* carry (conv :llong 12))))
    (setq time (+ (lc-__lc_year_start year)
                  (conv :llong (lc-__lc_month_start (conv :int mon) (lc-__lc_leap year)))
                  (- (conv :llong (ref :int tm 3)) (conv :llong 1))))
    (setq time (+ (* time (conv :llong 86400))
                  (* (conv :llong (ref :int tm 2)) (conv :llong 3600))
                  (* (conv :llong (ref :int tm 1)) (conv :llong 60))
                  (conv :llong (ref :int tm 0))))
    (setq result (conv :long time))
    (unless (and (= (conv :llong result) time) (not (nullp (lc-__lc_breakdown tm time))))
      (set-errno (errno-number :eoverflow))
      (ret (- 0 1)))
    result))

(deflibc "mktime" ((tm :obj)) :long (:clause "7.29.2.3")
  (lc-timegm tm))

;;; ---- text (7.29.3) --------------------------------------------------------------------------------------------

;; C at D[POS] where it is inside the N characters; the next position either way
(deflibc "__lc_put" ((d :str) (n :size) (pos :size) (c :int)) :size (:clause "7.29.3.5")
  (when (< pos n) (set-uc d pos c))
  (+ pos 1))

;; V in decimal, at least WIDTH characters, filled with FILL (0: nothing) after a minus sign where FILL is "0"
(deflibc "__lc_number" ((d :str) (n :size) (pos :size) (v :llong) (width :int) (fill :int)) :size
    (:clause "7.29.3.5")
  (let ((digits (static-chars number-digits 24)) (k 0) (neg (if (< v 0) 1 0)) (r 0))
    (declare (type libc-str digits) (type libc-int k neg r))
    (loop while (or (= k 0) (/= v 0)) do
      (setq r (conv :int (rem v (conv :llong 10))))
      (setq v (truncate v (conv :llong 10)))
      (set-uc digits k (+ (cc #\0) (if (< r 0) (- 0 r) r)))
      (setq k (+ k 1)))
    (when (and (/= neg 0) (= fill (cc #\0))) (setq pos (lc-__lc_put d n pos (cc #\-))))
    (when (/= fill 0)
      (loop while (< (+ k neg) width) do
        (setq pos (lc-__lc_put d n pos fill))
        (setq width (- width 1))))
    (when (and (/= neg 0) (/= fill (cc #\0))) (setq pos (lc-__lc_put d n pos (cc #\-))))
    (loop while (> k 0) do
      (setq k (- k 1))
      (setq pos (lc-__lc_put d n pos (uc digits k))))
    pos))

;; the name number K of NAMES, names ended by ":"; its first LIMIT characters; "?" for a K out of COUNT
(deflibc "__lc_name" ((d :str) (n :size) (pos :size) (names :str) (k :int) (count :int) (limit :int)) :size
    (:clause "7.29.3.5")
  (let ((i 0))
    (declare (type libc-size i))
    (when (or (< k 0) (>= k count)) (ret (lc-__lc_put d n pos (cc #\?))))
    (loop while (> k 0) do
      (when (= (uc names i) (cc #\:)) (setq k (- k 1)))
      (setq i (+ i 1)))
    (loop while (and (> limit 0) (/= (uc names i) (cc #\:))) do
      (setq pos (lc-__lc_put d n pos (uc names i)))
      (setq i (+ i 1))
      (setq limit (- limit 1)))
    pos))

;; ISO 8601's week number of TM, or with YEAR 1 the year that week belongs to
(deflibc "__lc_iso_week" ((tm :obj) (year :int)) :llong (:clause "7.29.3.5")
  (let ((y (+ (conv :llong (ref :int tm 5)) (conv :llong 1900)))
        (monday (rem (+ (ref :int tm 6) 6) 7))
        (day 0) (length 0))
    (declare (type libc-llong y) (type libc-int monday day length))
    ;; a week belongs to the year of its Thursday, day DAY of it
    (setq day (+ (- (ref :int tm 7) monday) 3))
    (if (< day 0)
        (progn (setq y (- y (conv :llong 1)))
               (setq day (+ day 365 (lc-__lc_leap y))))
        (progn (setq length (+ 365 (lc-__lc_leap y)))
               (when (>= day length)
                 (setq day (- day length))
                 (setq y (+ y (conv :llong 1))))))
    (if (/= year 0) y (conv :llong (+ 1 (truncate day 7))))))

;; FORMAT's text for TM into D from POS; the position after it, also past N
(deflibc "__lc_format" ((d :str) (n :size) (pos :size) (format :str) (tm :obj)) :size (:clause "7.29.3.5")
  (let ((i 0) (c 0) (hour 0) (year (conv :llong 0)))
    (declare (type libc-size i) (type libc-uchar c) (type libc-int hour) (type libc-llong year))
    (setq year (+ (conv :llong (ref :int tm 5)) (conv :llong 1900)))
    (setq hour (ref :int tm 2))
    (loop while (/= (uc format i) 0) do
      (setq c (uc format i))
      (setq i (+ i 1))
      (if (/= c (cc #\%))
          (setq pos (lc-__lc_put d n pos c))
          (progn
            (setq c (uc format i))
            ;; the "C" locale has no alternative forms: %E and %O are the plain conversions
            (when (or (= c (cc #\E)) (= c (cc #\O)))
              (setq i (+ i 1))
              (setq c (uc format i)))
            (when (/= c 0) (setq i (+ i 1)))
            (cond
              ((or (= c (cc #\a)) (= c (cc #\A)))
               (setq pos (lc-__lc_name d n pos (lit "Sunday:Monday:Tuesday:Wednesday:Thursday:Friday:Saturday:")
                                       (ref :int tm 6) 7 (if (= c (cc #\a)) 3 99))))
              ((or (= c (cc #\b)) (= c (cc #\h)) (= c (cc #\B)))
               (setq pos (lc-__lc_name d n pos
                                       (lit "January:February:March:April:May:June:July:August:September:October:November:December:")
                                       (ref :int tm 4) 12 (if (= c (cc #\B)) 99 3))))
              ((= c (cc #\c)) (setq pos (lc-__lc_format d n pos (lit "%a %b %e %H:%M:%S %Y") tm)))
              ;; at least one digit, as glibc writes a year below 1000
              ((= c (cc #\C)) (setq pos (lc-__lc_number d n pos (lc-__lc_floordiv year 100) 0 0)))
              ((= c (cc #\d)) (setq pos (lc-__lc_number d n pos (conv :llong (ref :int tm 3)) 2 (cc #\0))))
              ((or (= c (cc #\D)) (= c (cc #\x))) (setq pos (lc-__lc_format d n pos (lit "%m/%d/%y") tm)))
              ((= c (cc #\e)) (setq pos (lc-__lc_number d n pos (conv :llong (ref :int tm 3)) 2 (cc #\Space))))
              ((= c (cc #\F)) (setq pos (lc-__lc_format d n pos (lit "%Y-%m-%d") tm)))
              ((= c (cc #\g))
               (setq pos (lc-__lc_number d n pos
                                         (rem (+ (rem (lc-__lc_iso_week tm 1) (conv :llong 100)) 100)
                                              (conv :llong 100))
                                         2 (cc #\0))))
              ((= c (cc #\G)) (setq pos (lc-__lc_number d n pos (lc-__lc_iso_week tm 1) 0 0)))
              ((= c (cc #\H)) (setq pos (lc-__lc_number d n pos (conv :llong hour) 2 (cc #\0))))
              ((= c (cc #\I))
               (setq pos (lc-__lc_number d n pos (conv :llong (+ 1 (rem (+ hour 11) 12))) 2 (cc #\0))))
              ((= c (cc #\j)) (setq pos (lc-__lc_number d n pos (conv :llong (+ (ref :int tm 7) 1)) 3 (cc #\0))))
              ((= c (cc #\m)) (setq pos (lc-__lc_number d n pos (conv :llong (+ (ref :int tm 4) 1)) 2 (cc #\0))))
              ((= c (cc #\M)) (setq pos (lc-__lc_number d n pos (conv :llong (ref :int tm 1)) 2 (cc #\0))))
              ((= c (cc #\n)) (setq pos (lc-__lc_put d n pos (cc #\Newline))))
              ((= c (cc #\p))
               (setq pos (lc-__lc_name d n pos (lit "AM:PM:") (if (< hour 12) 0 1) 2 2)))
              ((= c (cc #\r)) (setq pos (lc-__lc_format d n pos (lit "%I:%M:%S %p") tm)))
              ((= c (cc #\R)) (setq pos (lc-__lc_format d n pos (lit "%H:%M") tm)))
              ((= c (cc #\S)) (setq pos (lc-__lc_number d n pos (conv :llong (ref :int tm 0)) 2 (cc #\0))))
              ((= c (cc #\t)) (setq pos (lc-__lc_put d n pos (cc #\Tab))))
              ((or (= c (cc #\T)) (= c (cc #\X))) (setq pos (lc-__lc_format d n pos (lit "%H:%M:%S") tm)))
              ((= c (cc #\u))
               (setq pos (lc-__lc_number d n pos (conv :llong (+ 1 (rem (+ (ref :int tm 6) 6) 7))) 0 0)))
              ((= c (cc #\U))
               (setq pos (lc-__lc_number d n pos
                                         (conv :llong (truncate (+ (ref :int tm 7) (- 7 (ref :int tm 6))) 7))
                                         2 (cc #\0))))
              ((= c (cc #\V)) (setq pos (lc-__lc_number d n pos (lc-__lc_iso_week tm 0) 2 (cc #\0))))
              ((= c (cc #\w)) (setq pos (lc-__lc_number d n pos (conv :llong (ref :int tm 6)) 0 0)))
              ((= c (cc #\W))
               (setq pos (lc-__lc_number d n pos
                                         (conv :llong (truncate (+ (ref :int tm 7)
                                                                   (- 7 (rem (+ (ref :int tm 6) 6) 7)))
                                                                7))
                                         2 (cc #\0))))
              ((= c (cc #\y))
               (setq pos (lc-__lc_number d n pos
                                         (rem (+ (rem year (conv :llong 100)) 100) (conv :llong 100)) 2 (cc #\0))))
              ((= c (cc #\Y)) (setq pos (lc-__lc_number d n pos year 0 0)))
              ((= c (cc #\z)) (setq pos (lc-__lc_format d n pos (lit "+0000") tm)))
              ((= c (cc #\Z)) (setq pos (lc-__lc_format d n pos (lit "GMT") tm)))
              ((= c (cc #\%)) (setq pos (lc-__lc_put d n pos c)))
              ;; an unknown conversion is undefined (7.29.3.5): its characters, as they stand
              (t (setq pos (lc-__lc_put d n pos (cc #\%)))
                 (when (/= c 0) (setq pos (lc-__lc_put d n pos c))))))))
    pos))

(deflibc "strftime" ((d :str) (n :size) (format :str) (tm :obj)) :size (:clause "7.29.3.5")
  (let ((len (lc-__lc_format d n 0 format tm)))
    (declare (type libc-size len))
    (when (>= len n) (ret 0))
    (set-uc d len 0)
    len))

(deflibc "asctime_r" ((tm :obj) (d :str)) :str (:clause "7.29.3.1")
  (let ((len (lc-__lc_format d 25 0 (lit "%a %b %e %H:%M:%S %Y") tm)))
    (declare (type libc-size len))
    ;; a year past 9999 does not fit the 26 characters: undefined there
    (when (> len 24) (ret (null-ptr)))
    (set-uc d len (cc #\Newline))
    (set-uc d (+ len 1) 0)
    d))

(deflibc "asctime" ((tm :obj)) :str (:clause "7.29.3.1")
  (lc-asctime_r tm (static-chars asctime-text 26)))

(deflibc "ctime" ((time :obj)) :str (:clause "7.29.3.2")
  (let ((tm (lc-localtime time)))
    (declare (type libc-obj tm))
    (if (nullp tm) (null-ptr) (lc-asctime tm))))
