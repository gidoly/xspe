;;;; printf.lisp - formatted output ([C23] 7.23.6.1, 7.31.2.1): one formatter for bytes and wide characters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A floating value is written out exactly, as a decimal number with limbs of nine digits (or in hexadecimal),
;;;; then rounded once, to nearest with ties to even, to the digits asked; so every conversion is correctly
;;;; rounded. The value is taken apart by exact scaling by powers of two, not by its representation. long
;;;; double has no value on xcc's targets yet: its conversions write <long double>.

(in-package :libc)

(defcdecl "__lc_printf_limits" :enum
  ;; limbs that hold every digit of every double, and the digits
  ("__lc_limbs" (+ (/ (- "DBL_MANT_DIG" "DBL_MIN_EXP") 9) 3))
  ("__lc_digits" (+ (* "__lc_limbs" 9) 2)))

(defcdecl "__lc_formats" :enum
  ("__lc_left" 1) ("__lc_plus" 2) ("__lc_space" 4) ("__lc_alt" 8) ("__lc_zero" 16))

;; where the text goes: a stream, or an array of chars or of wide chars with room for ROOM of them (what does
;; not fit is counted and not written)
(defcdecl "__lc_out"
  (f (* "FILE")) (s (* :char)) (ws (* "wchar_t")) (room "size_t") (n "size_t") (err :int) (wide :int))

(defcfun "__lc_emit" ((o (* (struct "__lc_out"))) (s (const (* :char))) (k "size_t")) :void (:static t)
  (unless k (return))
  (cond ((-> o f)
         (when (= (__lc-put (-> o f) s k) "EOF") (setf (-> o err) 1)))
        (t
         (when (< (+ (-> o n) 1) (-> o room))
           (let ((fit "size_t" (- (-> o room) (-> o n) 1)))
             (when (> fit k) (setf fit k))
             (if (-> o ws)
                 (for ((i "size_t" 0) (< i fit) (post++ i))
                   (setf (aref (-> o ws) (+ (-> o n) i)) (cast :uchar (aref s i))))
                 (memcpy (+ (-> o s) (-> o n)) s fit))))))
  (incf (-> o n) k))

;; K wide characters; 0, or -1 when one has no byte in the output
(defcfun "__lc_emit_wide" ((o (* (struct "__lc_out"))) (s (const (* "wchar_t"))) (k "size_t")) :int (:static t)
  (when (-> o ws)
    (for ((i "size_t" 0) (< i k) (post++ i))
      (when (< (+ (-> o n) 1) (-> o room))
        (setf (aref (-> o ws) (-> o n)) (aref s i)))
      (post++ (-> o n)))
    (return 0))
  (for ((i "size_t" 0) (< i k) (post++ i))
    (let ((c :char (cast :char (aref s i))))
      (when (> (cast "uint_least32_t" (aref s i)) 127)
        (setf errno "EILSEQ")
        (return -1))
      (__lc-emit o (addr c) 1)))
  (return 0))

(defcfun "__lc_pad" ((o (* (struct "__lc_out"))) (c :char) (n :llong)) :void (:static t)
  (when (<= n 0) (return))
  (let ((b (array :char 32)))
    (memset b c (sizeof b))
    (while (> n 0)
      (let ((k :llong (? (< n (cast :llong (sizeof b))) n (cast :llong (sizeof b)))))
        (__lc-emit o b (cast "size_t" k))
        (decf n k)))))

;; before a field of LEN characters: the padding on the left, the sign or prefix, the zeros
(defcfun "__lc_open" ((o (* (struct "__lc_out"))) (fl :int) (width :llong) (pre (const (* :char))) (zeros :llong)
                      (len :llong)) :void (:static t)
  (let ((head "size_t" (strlen pre)) (all :llong (+ (cast :llong head) zeros len)))
    (unless (logand fl (logior "__lc_left" "__lc_zero")) (__lc-pad o #\Space (- width all)))
    (__lc-emit o pre head)
    (when (and (logand fl "__lc_zero") (not (logand fl "__lc_left"))) (__lc-pad o #\0 (- width all)))
    (__lc-pad o #\0 zeros)))

;; after it: the padding on the right
(defcfun "__lc_close" ((o (* (struct "__lc_out"))) (fl :int) (width :llong) (pre (const (* :char))) (zeros :llong)
                       (len :llong)) :void (:static t)
  (when (logand fl "__lc_left")
    (__lc-pad o #\Space (- width (cast :llong (strlen pre)) zeros len))))

(defcfun "__lc_field" ((o (* (struct "__lc_out"))) (fl :int) (width :llong) (pre (const (* :char))) (zeros :llong)
                       (s (const (* :char))) (n "size_t")) :void (:static t)
  (__lc-open o fl width pre zeros (cast :llong n))
  (__lc-emit o s n)
  (__lc-close o fl width pre zeros (cast :llong n)))

;;; ---- the exact digits of a double ------------------------------------------------------------------------------

(defcdecl "__lc_big" (l (array "uint32_t" "__lc_limbs")) (n :int))   ; base 10^9, least significant first

(defcfun "__lc_big_mul" ((b (* (struct "__lc_big"))) (m "uint32_t")) :void (:static t)
  (let ((carry "uint64_t" 0))
    (for ((i :int 0) (< i (-> b n)) (post++ i))
      (let ((v "uint64_t" (+ (* (cast "uint64_t" (aref (-> b l) i)) m) carry)))
        (setf (aref (-> b l) i) (cast "uint32_t" (mod v 1000000000)))
        (setf carry (/ v 1000000000))))
    (while carry
      (setf (aref (-> b l) (post++ (-> b n))) (cast "uint32_t" (mod carry 1000000000)))
      (setf carry (/ carry 1000000000)))))

;; the digits, most significant first, no leading zero
(defcfun "__lc_big_digits" ((b (const (* (struct "__lc_big")))) (d (* :char))) :int (:static t)
  (let ((n :int 0))
    (for ((i :int (- (-> b n) 1)) (>= i 0) (post-- i))
      (let ((v "uint32_t" (aref (-> b l) i)) (tens (array :char 9)))
        (for ((k :int 8) (>= k 0) (post-- k))
          (setf (aref tens k) (cast :char (+ #\0 (mod v 10))))
          (setf v (/ v 10)))
        (for ((k :int 0) (< k 9) (post++ k))
          (when (or (> n 0) (/= (aref tens k) #\0))
            (setf (aref d (post++ n)) (aref tens k))))))
    (return n)))

;; a finite V > 0 is M * 2^E with M in [2^63, 2^64), an integer because a double has fewer than 63 digits of
;; its radix, 2 -> M, E stored. Every step is exact
(defcfun "__lc_split" ((v :double) (e (* :int))) "uint64_t" (:static t)
  (let ((x :int 0))
    (while (>= v 18446744073709551616d0)              ; 2^64
      (setf v (/ v 4294967296d0))
      (incf x 32))
    (while (< v 2147483648d0)                         ; 2^31
      (setf v (* v 4294967296d0))
      (decf x 32))
    (when (< v 140737488355328d0) (setf v (* v 65536d0)) (decf x 16))             ; 2^47
    (when (< v 36028797018963968d0) (setf v (* v 256d0)) (decf x 8))              ; 2^55
    (when (< v 576460752303423488d0) (setf v (* v 16d0)) (decf x 4))              ; 2^59
    (when (< v 2305843009213693952d0) (setf v (* v 4d0)) (decf x 2))              ; 2^61
    (when (< v 4611686018427387904d0) (setf v (* v 2d0)) (decf x 1))              ; 2^62
    (when (< v 9223372036854775808d0) (setf v (* v 2d0)) (decf x 1))              ; 2^63
    (setf (deref e) x)
    (return (cast "uint64_t" v))))

;; V >= 0, finite, as digits D (no leading or trailing zero) and the place of the point: V = 0.d * 10^point
(defcfun "__lc_decimal" ((v :double) (d (* :char)) (point (* :int))) :int (:static t)
  (when (= v 0d0)
    (setf (deref point) 1)
    (return 0))
  (let ((e :int) (m "uint64_t" (__lc-split v (addr e))) (b (struct "__lc_big")) (n :int))
    (while (and (< e 0) (not (logand m 1)))
      (setf m (>> m 1))
      (incf e))
    (setf (dot b n) 0)
    (while m
      (setf (aref (dot b l) (post++ (dot b n))) (cast "uint32_t" (mod m 1000000000)))
      (setf m (/ m 1000000000)))
    (if (>= e 0)
        (progn
          (for ((i :int e) (> i 0) (decf i 29))
            (__lc-big-mul (addr b) (<< (cast "uint32_t" 1) (? (> i 29) 29 i))))
          (setf n (__lc-big-digits (addr b) d))
          (setf (deref point) n))
        (progn
          (for ((i :int (- e)) (> i 0) (decf i 13))
            (let ((five "uint32_t" 1))
              (for ((k :int 0) (< k (? (> i 13) 13 i)) (post++ k))
                (setf five (* five 5)))
              (__lc-big-mul (addr b) five)))
          (setf n (__lc-big-digits (addr b) d))
          (setf (deref point) (+ n e))))
    (while (and (> n 0) (= (aref d (- n 1)) #\0)) (decf n))
    (return n)))

;; the N digits D rounded to KEEP of them, to nearest, ties to even; the point moves when nines carry out;
;; -> the digits kept
(defcfun "__lc_round" ((d (* :char)) (n :int) (point (* :int)) (keep :llong)) :int (:static t)
  (when (>= keep n) (return n))
  (when (< keep 0) (return 0))
  (let ((k :int (cast :int keep)) (up :int 0) (i :int))
    (cond ((> (aref d k) #\5) (setf up 1))
          ((= (aref d k) #\5)
           (for ((setf i (+ k 1)) (< i n) (post++ i))
             (when (/= (aref d i) #\0) (setf up 1)))
           (unless up                                 ; a tie: to the even digit
             (setf up (? (> k 0) (logand (- (aref d (- k 1)) #\0) 1) 0)))))
    (when up
      (for ((setf i (- k 1)) (and (>= i 0) (= (aref d i) #\9)) (post-- i))
        (setf (aref d i) #\0))
      (if (>= i 0)
          (post++ (aref d i))
          (progn                                      ; all nines: 1, and the point one place on
            (memmove (+ d 1) d (cast "size_t" k))
            (setf (aref d 0) #\1)
            (post++ (deref point)))))
    (return k)))

;; COUNT digits from place FROM of the N digits at D, zeros outside them
(defcfun "__lc_run" ((o (* (struct "__lc_out"))) (d (const (* :char))) (n :int) (from :llong) (count :llong))
    :void (:static t)
  (let ((before :llong (? (< from 0) (- from) 0)))
    (when (> before count) (setf before count))
    (__lc-pad o #\0 before)
    (incf from before)
    (decf count before)
    (let ((have :llong (? (< from n) (- n from) 0)))
      (when (> have count) (setf have count))
      (when (> have 0) (__lc-emit o (+ d from) (cast "size_t" have)))
      (__lc-pad o #\0 (- count have)))))

(defcfun "__lc_hex_float" ((o (* (struct "__lc_out"))) (v :double) (upper :int) (fl :int) (width :llong)
                           (prec :int) (sign (const (* :char)))) :void (:static t)
  (let ((m "uint64_t" 0) (e :int 0) (x :int 0)
        (frac-bits :int (- "DBL_MANT_DIG" 1))
        (hexes :int (/ (+ (- "DBL_MANT_DIG" 1) 3) 4))
        (digits (const (* :char)) (? upper (str "0123456789ABCDEF") (str "0123456789abcdef"))))
    (when (/= v 0d0)
      (setf m (__lc-split v (addr e)))
      (while (< m (<< (cast "uint64_t" 1) frac-bits))
        (setf m (<< m 1))
        (decf e))
      (while (>= m (<< (cast "uint64_t" 1) (+ frac-bits 1)))
        (setf m (>> m 1))
        (incf e))
      (setf x (+ e frac-bits))
      (when (< x (- "DBL_MIN_EXP" 1))                 ; subnormal
        (setf m (>> m (- "DBL_MIN_EXP" 1 x)))
        (setf x (- "DBL_MIN_EXP" 1))))
    (let ((lead :int (cast :int (>> m frac-bits)))
          (f "uint64_t" (<< (logand m (- (<< (cast "uint64_t" 1) frac-bits) 1)) (- (* 4 hexes) frac-bits)))
          (k :int (? (>= prec 0) prec hexes)))
      (when (and (>= prec 0) (< prec hexes))
        (let ((drop :int (* 4 (- hexes prec)))
              (rest "uint64_t" (logand f (- (<< (cast "uint64_t" 1) drop) 1)))
              (half "uint64_t" (<< (cast "uint64_t" 1) (- drop 1))))
          (setf f (>> f drop))
          (when (or (> rest half) (and (= rest half) (logand (? (> prec 0) (cast :int (logand f 1)) lead) 1)))
            (post++ f))
          (when (>> f (* 4 prec))                     ; carried into the leading digit
            (post++ lead)
            (setf f (logand f (- (<< (cast "uint64_t" 1) (* 4 prec)) 1))))
          (setf f (<< f drop))))
      (when (< prec 0)
        (while (and (> k 0) (not (logand (>> f (* 4 (- hexes k))) 15))) (decf k)))
      (let ((pre (array :char 4)) (body (array :char 32)) (tail (array :char 16))
            (len :int 0) (t-len :int 0) (i :int))
        (strcpy pre sign)
        (strcat pre (? upper (str "0X") (str "0x")))
        (setf (aref body (post++ len)) (cast :char (+ #\0 lead)))
        (when (or (> k 0) (logand fl "__lc_alt")) (setf (aref body (post++ len)) #\.))
        (for ((setf i 0) (and (< i k) (< i hexes)) (post++ i))
          (setf (aref body (post++ len)) (aref digits (logand (>> f (* 4 (- hexes 1 i))) 15))))
        (setf t-len (snprintf tail (sizeof tail) (str "%c%+d") (? upper #\P #\p) x))
        (let ((zeros :llong (? (> k hexes) (- k hexes) 0))
              (all :llong (+ len zeros t-len)))
          (__lc-open o fl width pre 0 all)
          (__lc-emit o body (cast "size_t" len))
          (__lc-pad o #\0 zeros)
          (__lc-emit o tail (cast "size_t" t-len))
          (__lc-close o fl width pre 0 all))))))

;; a floating conversion of V: C one of e E f F g G a A
(defcfun "__lc_float" ((o (* (struct "__lc_out"))) (v :double) (c :int) (fl :int) (width :llong) (prec :int))
    :void (:static t)
  (let ((upper :int (or (= c #\E) (= c #\F) (= c #\G) (= c #\A)))
        (pre (const (* :char)) (str "")))
    (cond ((< (__builtin-copysign 1d0 v) 0d0) (setf pre (str "-")) (setf v (- v)))
          ((logand fl "__lc_plus") (setf pre (str "+")))
          ((logand fl "__lc_space") (setf pre (str " "))))
    (when (or (/= v v) (> v "DBL_MAX"))
      (__lc-field o (logand fl (lognot "__lc_zero")) width pre 0
                  (? (/= v v) (? upper (str "NAN") (str "nan")) (? upper (str "INF") (str "inf"))) 3)
      (return))
    (when (or (= c #\a) (= c #\A))
      (__lc-hex-float o v upper fl width prec pre)
      (return))
    (when (< prec 0) (setf prec 6))
    (let ((d (array :char "__lc_digits")) (point :int) (n :int (__lc-decimal v d (addr point)))
          (alt :int (/= (logand fl "__lc_alt") 0)) (x :int 0) (fp :llong prec) (exponential :int 0))
      (cond
        ((or (= c #\e) (= c #\E))
         (setf n (__lc-round d n (addr point) (+ (cast :llong prec) 1)))
         (setf exponential 1))
        ((or (= c #\f) (= c #\F))
         (let ((keep :llong (+ (cast :llong point) prec)))
           (cond ((< keep 0) (setf n 0))
                 ((and (= keep 0) (> n 0))            ; below one unit of the last place: 0 or 1 of it
                  (let ((p0 :int point))
                    (memmove (+ d 1) d (cast "size_t" n))
                    (setf (aref d 0) #\0)
                    (post++ n)
                    (post++ point)
                    (setf n (__lc-round d n (addr point) 1))
                    (when (= (aref d 0) #\0)
                      (setf n 0)
                      (setf point p0))))
                 (t (setf n (__lc-round d n (addr point) keep))))))
        (t                                            ; %g: P significant digits, as %e or %f by the exponent
         (let ((p :int (? (= prec 0) 1 prec)))
           (setf n (__lc-round d n (addr point) p))
           (let ((g :int (? n (- point 1) 0)))
             (if (and (< g p) (>= g -4))
                 (setf fp (- (cast :llong p) 1 g))
                 (progn (setf exponential 1) (setf fp (- (cast :llong p) 1))))
             (unless alt
               (let ((base :llong (? exponential 1 point)))
                 (while (and (> fp 0)
                             (or (< (+ base fp -1) 0) (>= (+ base fp -1) n) (= (aref d (+ base fp -1)) #\0)))
                   (decf fp))))))))
      (let ((dot :int (or (> fp 0) alt)))
        (if exponential
            (let ((tail (array :char 16)) (t-len :int) (all :llong))
              (setf x (? n (- point 1) 0))
              (setf t-len (snprintf tail (sizeof tail) (str "%c%+.2d")
                                    (? (or (= c #\E) (= c #\G)) #\E #\e) x))
              (setf all (+ 1 dot fp t-len))
              (__lc-open o fl width pre 0 all)
              (__lc-run o d n 0 1)
              (when dot (__lc-emit o (str ".") 1))
              (__lc-run o d n 1 fp)
              (__lc-emit o tail (cast "size_t" t-len))
              (__lc-close o fl width pre 0 all))
            (let ((ip :llong (? (> point 0) point 1)) (all :llong (+ ip dot fp)))
              (__lc-open o fl width pre 0 all)
              (if (> point 0) (__lc-run o d n 0 point) (__lc-emit o (str "0") 1))
              (when dot (__lc-emit o (str ".") 1))
              (__lc-run o d n point fp)
              (__lc-close o fl width pre 0 all)))))))

;;; ---- the integers ----------------------------------------------------------------------------------------------

(defcfun "__lc_integer" ((o (* (struct "__lc_out"))) (v "uintmax_t") (negative :int) (c :int) (fl :int)
                         (width :llong) (prec :int)) :void (:static t)
  (let ((s (array :char (+ (* (sizeof "uintmax_t") "CHAR_BIT") 1)))
        (pre (const (* :char)) (str ""))
        (n :int 0) (end :int (cast :int (sizeof s)))
        (base :uint (? (= c #\o) 8 (? (or (= c #\x) (= c #\X) (= c #\p)) 16 (? (or (= c #\b) (= c #\B)) 2 10))))
        (digits (const (* :char)) (? (= c #\X) (str "0123456789ABCDEF") (str "0123456789abcdef"))))
    (cond (negative (setf pre (str "-")))
          ((and (logand fl "__lc_plus") (or (= c #\d) (= c #\i))) (setf pre (str "+")))
          ((and (logand fl "__lc_space") (or (= c #\d) (= c #\i))) (setf pre (str " "))))
    (when (or (= c #\p) (and (logand fl "__lc_alt") v))
      (cond ((or (= c #\x) (= c #\p)) (setf pre (str "0x")))
            ((= c #\X) (setf pre (str "0X")))
            ((= c #\b) (setf pre (str "0b")))
            ((= c #\B) (setf pre (str "0B")))))
    (while v
      (setf (aref s (- end 1 (post++ n))) (aref digits (mod v base)))
      (setf v (/ v base)))
    (when (and (logand fl "__lc_alt") (= c #\o) (or (= n 0) (<= prec n)))
      (setf prec (+ n 1)))                            ; a leading 0
    (if (< prec 0)
        (setf prec 1)
        (setf fl (logand fl (lognot "__lc_zero"))))   ; a precision takes the place of 0
    (__lc-field o fl width pre (? (> prec n) (- prec n) 0) (+ s (- end n)) (cast "size_t" n))))

;;; ---- the format ------------------------------------------------------------------------------------------------

;; the character I of the format, which is F's or WF's
(defcfun "__lc_at" ((f (const (* :char))) (wf (const (* "wchar_t"))) (i "size_t")) :int (:static t)
  (if f
      (return (cast :uchar (aref f i)))
      (return (cast :int (aref wf i)))))

(defcfun "__lc_vformat" ((o (* (struct "__lc_out"))) (f (const (* :char))) (wf (const (* "wchar_t")))
                         (ap "va_list")) :int (:static t)
  (let ((i "size_t" 0) (c :int))
    (while (and (setf c (__lc-at f wf i)) (not (-> o err)))
      (when (/= c #\%)
        (if f
            (let ((e (const (* :char)) (strchr (+ f i) #\%))
                  (k "size_t" (? e (cast "size_t" (- e (+ f i))) (strlen (+ f i)))))
              (__lc-emit o (+ f i) k)
              (incf i k))
            (progn
              (when (< (__lc-emit-wide o (+ wf i) 1) 0) (return -1))
              (post++ i)))
        (continue))
      (let ((start "size_t" i) (fl :int 0) (width :llong 0) (prec :int -1) (len :int 0) (bits :int 0) (fast :int 0))
        (post++ i)
        (while 1
          (setf c (__lc-at f wf i))
          (cond ((= c #\-) (setf fl (logior fl "__lc_left")))
                ((= c #\+) (setf fl (logior fl "__lc_plus")))
                ((= c #\Space) (setf fl (logior fl "__lc_space")))
                ((= c #\#) (setf fl (logior fl "__lc_alt")))
                ((= c #\0) (setf fl (logior fl "__lc_zero")))
                (t (break)))
          (post++ i))
        (if (= c #\*)
            (progn
              (setf width (va-arg ap :int))
              (when (< width 0)
                (setf fl (logior fl "__lc_left"))
                (setf width (- width)))
              (setf c (__lc-at f wf (pre++ i))))
            (while (and (>= c #\0) (<= c #\9))
              (when (< width "INT_MAX") (setf width (+ (* width 10) (- c #\0))))
              (setf c (__lc-at f wf (pre++ i)))))
        (when (= c #\.)
          (setf prec 0)
          (setf c (__lc-at f wf (pre++ i)))
          (if (= c #\*)
              (progn
                (setf prec (va-arg ap :int))
                (when (< prec 0) (setf prec -1))
                (setf c (__lc-at f wf (pre++ i))))
              (while (and (>= c #\0) (<= c #\9))
                (when (< prec (/ "INT_MAX" 10)) (setf prec (+ (* prec 10) (- c #\0))))
                (setf c (__lc-at f wf (pre++ i))))))
        ;; the length: 1 hh, 2 h, 3 l, 4 ll, 5 j, 6 z, 7 t, 8 L, 9 wN and wfN
        (switch c
          (#\h (if (= (__lc-at f wf (+ i 1)) #\h) (progn (setf len 1) (incf i 2)) (progn (setf len 2) (incf i 1))))
          (#\l (if (= (__lc-at f wf (+ i 1)) #\l) (progn (setf len 4) (incf i 2)) (progn (setf len 3) (incf i 1))))
          (#\j (setf len 5) (incf i))
          (#\z (setf len 6) (incf i))
          (#\t (setf len 7) (incf i))
          (#\L (setf len 8) (incf i))
          (#\w (setf len 9)
               (setf c (__lc-at f wf (pre++ i)))
               (when (= c #\f) (setf fast 1) (setf c (__lc-at f wf (pre++ i))))
               (while (and (>= c #\0) (<= c #\9) (< bits 1000))
                 (setf bits (+ (* bits 10) (- c #\0)))
                 (setf c (__lc-at f wf (pre++ i))))))
        (when (logand fl "__lc_left") (setf fl (logand fl (lognot "__lc_zero"))))
        (setf c (__lc-at f wf i))
        (when (and (= len 9) (/= bits 8) (/= bits 16) (/= bits 32) (/= bits 64))
          (setf c -1))                                ; no such width: not a conversion
        (switch c
          ((#\d #\i)
           (let ((v "intmax_t"))
             (cond ((= len 3) (setf v (va-arg ap :long)))
                   ((= len 4) (setf v (va-arg ap :llong)))
                   ((= len 5) (setf v (va-arg ap "intmax_t")))
                   ((or (= len 6) (= len 7)) (setf v (va-arg ap "ptrdiff_t")))
                   ((and (= len 9) (= bits 64)) (setf v (va-arg ap "int64_t")))
                   ((and (= len 9) fast (> bits 8)) (setf v (va-arg ap "int_fast16_t")))
                   ((and (= len 9) (= bits 32)) (setf v (va-arg ap "int32_t")))
                   (t (setf v (va-arg ap :int))))
             (cond ((or (= len 1) (and (= len 9) (= bits 8) (not fast))) (setf v (cast :schar v)))
                   ((or (= len 2) (and (= len 9) (= bits 16) (not fast))) (setf v (cast :short v))))
             (__lc-integer o (? (< v 0) (- (cast "uintmax_t" 0) (cast "uintmax_t" v)) (cast "uintmax_t" v))
                           (< v 0) c fl width prec)))
          ((#\u #\o #\x #\X #\b #\B)
           (let ((v "uintmax_t"))
             (cond ((= len 3) (setf v (va-arg ap :ulong)))
                   ((= len 4) (setf v (va-arg ap :ullong)))
                   ((= len 5) (setf v (va-arg ap "uintmax_t")))
                   ((or (= len 6) (= len 7)) (setf v (va-arg ap "size_t")))
                   ((and (= len 9) (= bits 64)) (setf v (va-arg ap "uint64_t")))
                   ((and (= len 9) fast (> bits 8)) (setf v (va-arg ap "uint_fast16_t")))
                   ((and (= len 9) (= bits 32)) (setf v (va-arg ap "uint32_t")))
                   (t (setf v (va-arg ap :uint))))
             (cond ((or (= len 1) (and (= len 9) (= bits 8) (not fast))) (setf v (cast :uchar v)))
                   ((or (= len 2) (and (= len 9) (= bits 16) (not fast))) (setf v (cast :ushort v))))
             (__lc-integer o v 0 c fl width prec)))
          (#\p
           (let ((p (* :void) (va-arg ap (* :void))))
             (if (= p 0)
                 (__lc-field o (logand fl (lognot "__lc_zero")) width (str "") 0 (str "(nil)") 5)
                 (__lc-integer o (cast "uintptr_t" p) 0 #\p (logand fl (lognot "__lc_alt")) width -1))))
          (#\c
           (let ((ch :char))
             (if (= len 3)
                 (let ((w "wint_t" (va-arg ap "wint_t")) (wc "wchar_t" (cast "wchar_t" w)))
                   (__lc-open o (logand fl (lognot "__lc_zero")) width (str "") 0 1)
                   (when (< (__lc-emit-wide o (addr wc) 1) 0) (return -1))
                   (__lc-close o fl width (str "") 0 1))
                 (progn
                   (setf ch (cast :char (va-arg ap :int)))
                   (when (and (-> o wide) (> (cast :uchar ch) 127))
                     (setf errno "EILSEQ")
                     (return -1))
                   (__lc-field o (logand fl (lognot "__lc_zero")) width (str "") 0 (addr ch) 1)))))
          (#\s
           (if (= len 3)
               (let ((s (const (* "wchar_t")) (va-arg ap (const (* "wchar_t")))) (k "size_t" 0))
                 (if (= s 0)
                     (let ((nil-text (const (* :char)) (? (or (< prec 0) (>= prec 6)) (str "(null)") (str ""))))
                       (__lc-field o (logand fl (lognot "__lc_zero")) width (str "") 0 nil-text (strlen nil-text)))
                     (progn
                       (while (and (or (< prec 0) (< k (cast "size_t" prec))) (aref s k)) (post++ k))
                       (unless (-> o ws)              ; every character has a byte, or none is written
                         (for ((j "size_t" 0) (< j k) (post++ j))
                           (when (> (cast "uint_least32_t" (aref s j)) 127)
                             (setf errno "EILSEQ")
                             (return -1))))
                       (__lc-open o (logand fl (lognot "__lc_zero")) width (str "") 0 k)
                       (when (< (__lc-emit-wide o s k) 0) (return -1))
                       (__lc-close o fl width (str "") 0 k))))
               (let ((s (const (* :char)) (va-arg ap (const (* :char)))) (k "size_t" 0))
                 (when (= s 0)
                   (setf s (? (or (< prec 0) (>= prec 6)) (str "(null)") (str ""))))
                 (if (< prec 0)
                     (setf k (strlen s))
                     (while (and (< k (cast "size_t" prec)) (aref s k)) (post++ k)))
                 (when (-> o wide)
                   (for ((j "size_t" 0) (< j k) (post++ j))
                     (when (> (cast :uchar (aref s j)) 127)
                       (setf errno "EILSEQ")
                       (return -1))))
                 (__lc-field o (logand fl (lognot "__lc_zero")) width (str "") 0 s k))))
          ((#\e #\E #\f #\F #\g #\G #\a #\A)
           (if (= len 8)
               (progn
                 ;; taken and not read: xcc's variable arguments are each in a multiple of 8 bytes (<stdarg.h>)
                 (incf ap (__xcc-va-slot "long double"))
                 (__lc-emit o (str "<long double>") 13))
               (__lc-float o (va-arg ap :double) c fl width prec)))
          (#\n
           (switch len
             (1 (setf (deref (va-arg ap (* :schar))) (cast :schar (-> o n))))
             (2 (setf (deref (va-arg ap (* :short))) (cast :short (-> o n))))
             (3 (setf (deref (va-arg ap (* :long))) (cast :long (-> o n))))
             (4 (setf (deref (va-arg ap (* :llong))) (cast :llong (-> o n))))
             (5 (setf (deref (va-arg ap (* "intmax_t"))) (cast "intmax_t" (-> o n))))
             ((6 7) (setf (deref (va-arg ap (* "ptrdiff_t"))) (cast "ptrdiff_t" (-> o n))))
             (9 (cond ((and (= bits 8) (not fast)) (setf (deref (va-arg ap (* "int8_t"))) (cast "int8_t" (-> o n))))
                      ((= bits 8) (setf (deref (va-arg ap (* "int_fast8_t"))) (cast "int_fast8_t" (-> o n))))
                      ((and (= bits 16) (not fast)) (setf (deref (va-arg ap (* "int16_t"))) (cast "int16_t" (-> o n))))
                      ((= bits 16) (setf (deref (va-arg ap (* "int_fast16_t"))) (cast "int_fast16_t" (-> o n))))
                      ((and (= bits 32) (not fast)) (setf (deref (va-arg ap (* "int32_t"))) (cast "int32_t" (-> o n))))
                      ((= bits 32) (setf (deref (va-arg ap (* "int_fast32_t"))) (cast "int_fast32_t" (-> o n))))
                      ((not fast) (setf (deref (va-arg ap (* "int64_t"))) (cast "int64_t" (-> o n))))
                      (t (setf (deref (va-arg ap (* "int_fast64_t"))) (cast "int_fast64_t" (-> o n))))))
             (t (setf (deref (va-arg ap (* :int))) (cast :int (-> o n))))))
          (#\% (__lc-emit o (str "%") 1))
          (t
           ;; not a conversion: written as it is
           (let ((end "size_t" (? (__lc-at f wf i) (+ i 1) i)))
             (while (< start end)
               (let ((ch :char (cast :char (__lc-at f wf start))))
                 (__lc-emit o (addr ch) 1)
                 (post++ start)))
             (setf i (- end 1)))))
        (if (__lc-at f wf i) (post++ i) (break))))
    (when (> (-> o n) "INT_MAX")
      (setf errno "EOVERFLOW")
      (return -1))
    (return (? (-> o err) -1 (cast :int (-> o n))))))

;;; ---- the functions ---------------------------------------------------------------------------------------------

(defcfun "vfprintf" ((s (* "FILE")) (f (const (* :char))) (ap "va_list")) :int (:clause "7.23.6.8")
  (let ((o (struct "__lc_out") (list s 0 0 0 0 0 0)))
    (return (__lc-vformat (addr o) f 0 ap))))

(defcfun "vsnprintf" ((d (* :char)) (n "size_t") (f (const (* :char))) (ap "va_list")) :int (:clause "7.23.6.12")
  (let ((o (struct "__lc_out") (list 0 d 0 n 0 0 0)) (r :int (__lc-vformat (addr o) f 0 ap)))
    (when (> n 0) (setf (aref d (? (< (dot o n) n) (dot o n) (- n 1))) 0))
    (return r)))

(defcfun "vsprintf" ((d (* :char)) (f (const (* :char))) (ap "va_list")) :int (:clause "7.23.6.13")
  (return (vsnprintf d "SIZE_MAX" f ap)))

(defcfun "vprintf" ((f (const (* :char))) (ap "va_list")) :int (:clause "7.23.6.10")
  (return (vfprintf "stdout" f ap)))

(defcfun "printf" ((f (const (* :char))) :variadic) :int (:clause "7.23.6.3")
  (let ((ap "va_list") (r :int))
    (va-start ap f)
    (setf r (vfprintf "stdout" f ap))
    (va-end ap)
    (return r)))

(defcfun "fprintf" ((s (* "FILE")) (f (const (* :char))) :variadic) :int (:clause "7.23.6.1")
  (let ((ap "va_list") (r :int))
    (va-start ap f)
    (setf r (vfprintf s f ap))
    (va-end ap)
    (return r)))

(defcfun "sprintf" ((d (* :char)) (f (const (* :char))) :variadic) :int (:clause "7.23.6.6")
  (let ((ap "va_list") (r :int))
    (va-start ap f)
    (setf r (vsnprintf d "SIZE_MAX" f ap))
    (va-end ap)
    (return r)))

(defcfun "snprintf" ((d (* :char)) (n "size_t") (f (const (* :char))) :variadic) :int (:clause "7.23.6.5")
  (let ((ap "va_list") (r :int))
    (va-start ap f)
    (setf r (vsnprintf d n f ap))
    (va-end ap)
    (return r)))

;;; ---- wide (7.31.2) ---------------------------------------------------------------------------------------------

(defcfun "vfwprintf" ((s (* "FILE")) (f (const (* "wchar_t"))) (ap "va_list")) :int (:clause "7.31.2.5")
  (let ((o (struct "__lc_out") (list s 0 0 0 0 0 1)))
    (fwide s 1)
    (return (__lc-vformat (addr o) 0 f ap))))

(defcfun "vswprintf" ((d (* "wchar_t")) (n "size_t") (f (const (* "wchar_t"))) (ap "va_list")) :int
    (:clause "7.31.2.7")
  (let ((o (struct "__lc_out") (list 0 0 d n 0 0 1)) (r :int (__lc-vformat (addr o) 0 f ap)))
    (when (> n 0) (setf (aref d (? (< (dot o n) n) (dot o n) (- n 1))) 0))
    ;; a result that does not fit is a failure
    (return (? (< (dot o n) n) r -1))))

(defcfun "vwprintf" ((f (const (* "wchar_t"))) (ap "va_list")) :int (:clause "7.31.2.9")
  (return (vfwprintf "stdout" f ap)))

(defcfun "wprintf" ((f (const (* "wchar_t"))) :variadic) :int (:clause "7.31.2.11")
  (let ((ap "va_list") (r :int))
    (va-start ap f)
    (setf r (vfwprintf "stdout" f ap))
    (va-end ap)
    (return r)))

(defcfun "fwprintf" ((s (* "FILE")) (f (const (* "wchar_t"))) :variadic) :int (:clause "7.31.2.1")
  (let ((ap "va_list") (r :int))
    (va-start ap f)
    (setf r (vfwprintf s f ap))
    (va-end ap)
    (return r)))

(defcfun "swprintf" ((d (* "wchar_t")) (n "size_t") (f (const (* "wchar_t"))) :variadic) :int (:clause "7.31.2.3")
  (let ((ap "va_list") (r :int))
    (va-start ap f)
    (setf r (vswprintf d n f ap))
    (va-end ap)
    (return r)))
