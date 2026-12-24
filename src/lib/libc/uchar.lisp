;;;; uchar.lisp - <uchar.h> ([C23] 7.30) and the multibyte conversions of <wchar.h> ([C23] 7.31.6).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The "C" locale, the only one: a multibyte character is one byte of the basic set, a code up to 127, and any
;;;; other is an encoding error. UTF-8 and UTF-16 are still read as such ([C23] 7.30.1): a whole sequence is taken,
;;;; unit by unit in the state, and then has no multibyte character.

(in-package :libc)

(defcfun "__lc_ilseq" () "size_t" (:static t)
  (setf errno "EILSEQ")
  (return (cast "size_t" -1)))

;; the one character at S into C: 1, 0 for the null one, (size_t)-2 for no byte to read
(defcfun "__lc_mbrtoc" ((c (* "uint32_t")) (s (const (* :char))) (n "size_t")) "size_t" (:static t)
  (when (= s 0) (return 0))
  (when (= n 0) (return (cast "size_t" -2)))
  (let ((b :uchar (cast :uchar (aref s 0))))
    (when (> b 127) (return (__lc-ilseq)))
    (when c (setf (deref c) b))
    (return (? b 1 0))))

(defcfun "mbsinit" ((ps (const (* "mbstate_t")))) :int (:clause "7.31.6.2.1")
  (return (or (= ps 0) (= (-> ps __n) 0))))

(defcfun "mbrtowc" ((w (* "wchar_t")) (s (const (* :char))) (n "size_t") (ps (* "mbstate_t"))) "size_t"
    (:clause "7.31.6.3.2")
  (let ((c "uint32_t" 0) (r "size_t" (__lc-mbrtoc (addr c) s n)))
    (when (and w s (<= r 1)) (setf (deref w) (cast "wchar_t" c)))
    (return r)))

(defcfun "mbrlen" ((s (const (* :char))) (n "size_t") (ps (* "mbstate_t"))) "size_t" (:clause "7.31.6.3.1")
  (return (mbrtowc 0 s n ps)))

(defcfun "mbrtoc8" ((c (* "char8_t")) (s (const (* :char))) (n "size_t") (ps (* "mbstate_t"))) "size_t"
    (:clause "7.30.1.1")
  (let ((u "uint32_t" 0) (r "size_t" (__lc-mbrtoc (addr u) s n)))
    (when (and c s (<= r 1)) (setf (deref c) (cast "char8_t" u)))
    (return r)))

(defcfun "mbrtoc16" ((c (* "char16_t")) (s (const (* :char))) (n "size_t") (ps (* "mbstate_t"))) "size_t"
    (:clause "7.30.1.3")
  (let ((u "uint32_t" 0) (r "size_t" (__lc-mbrtoc (addr u) s n)))
    (when (and c s (<= r 1)) (setf (deref c) (cast "char16_t" u)))
    (return r)))

(defcfun "mbrtoc32" ((c (* "char32_t")) (s (const (* :char))) (n "size_t") (ps (* "mbstate_t"))) "size_t"
    (:clause "7.30.1.5")
  (let ((u "uint32_t" 0) (r "size_t" (__lc-mbrtoc (addr u) s n)))
    (when (and c s (<= r 1)) (setf (deref c) (cast "char32_t" u)))
    (return r)))

(defcfun "c32rtomb" ((s (* :char)) (c "char32_t") (ps (* "mbstate_t"))) "size_t" (:clause "7.30.1.6")
  (when (= s 0) (return 1))                           ; as if the null character were converted
  (when (> c 127) (return (__lc-ilseq)))
  (setf (aref s 0) (cast :char c))
  (return 1))

(defcfun "wcrtomb" ((s (* :char)) (c "wchar_t") (ps (* "mbstate_t"))) "size_t" (:clause "7.31.6.3.3")
  (return (c32rtomb s (cast "char32_t" c) ps)))

;; the state: __n is the units still to come of the sequence begun
(defcfun "c16rtomb" ((s (* :char)) (c "char16_t") (ps (* "mbstate_t"))) "size_t" (:clause "7.30.1.4")
  (let ((own (static "mbstate_t")))
    (when (= ps 0) (setf ps (addr own)))
    (when (= s 0)
      (setf (-> ps __n) 0)
      (return 1))
    (when (-> ps __n)
      ;; the pair's second unit: a character beyond the basic set, or no pair at all
      (setf (-> ps __n) 0)
      (return (__lc-ilseq)))
    (when (and (>= c 55296) (<= c 56319))             ; D800..DBFF
      (setf (-> ps __n) 1)
      (return 0))
    (return (c32rtomb s c ps))))

(defcfun "c8rtomb" ((s (* :char)) (c "char8_t") (ps (* "mbstate_t"))) "size_t" (:clause "7.30.1.2")
  (let ((own (static "mbstate_t")))
    (when (= ps 0) (setf ps (addr own)))
    (when (= s 0)
      (setf (-> ps __n) 0)
      (return 1))
    (when (-> ps __n)
      (when (and (>= c 128) (< c 192) (> (-> ps __n) 1))
        (post-- (-> ps __n))
        (return 0))
      (setf (-> ps __n) 0)
      (return (__lc-ilseq)))
    (when (and (>= c 194) (<= c 244))                 ; a UTF-8 sequence's first unit
      (setf (-> ps __n) (? (>= c 240) 3 (? (>= c 224) 2 1)))
      (return 0))
    (return (c32rtomb s c ps))))

(defcfun "btowc" ((c :int)) "wint_t" (:clause "7.31.6.1.1")
  (return (? (and (>= c 0) (<= c 127)) (cast "wint_t" c) "WEOF")))

(defcfun "wctob" ((c "wint_t")) :int (:clause "7.31.6.1.2")
  (return (? (<= c 127) (cast :int c) "EOF")))

(defcfun "mbsrtowcs" ((d (* "wchar_t")) (s (* (const (* :char)))) (n "size_t") (ps (* "mbstate_t"))) "size_t"
    (:clause "7.31.6.4.1")
  (let ((p (const (* :char)) (deref s)) (k "size_t" 0))
    (while (or (= d 0) (< k n))
      (let ((b :uchar (cast :uchar (aref p k))))
        (when (> b 127)
          (when d (setf (deref s) (+ p k)))
          (return (__lc-ilseq)))
        (when d (setf (aref d k) (cast "wchar_t" b)))
        (unless b
          (when d (setf (deref s) 0))
          (return k))
        (post++ k)))
    (setf (deref s) (+ p k))
    (return k)))

(defcfun "wcsrtombs" ((d (* :char)) (s (* (const (* "wchar_t")))) (n "size_t") (ps (* "mbstate_t"))) "size_t"
    (:clause "7.31.6.4.2")
  (let ((p (const (* "wchar_t")) (deref s)) (k "size_t" 0))
    (while (or (= d 0) (< k n))
      (let ((c "uint32_t" (cast "uint32_t" (aref p k))))
        (when (> c 127)
          (when d (setf (deref s) (+ p k)))
          (return (__lc-ilseq)))
        (when d (setf (aref d k) (cast :char c)))
        (unless c
          (when d (setf (deref s) 0))
          (return k))
        (post++ k)))
    (setf (deref s) (+ p k))
    (return k)))
