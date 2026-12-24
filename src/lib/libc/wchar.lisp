;;;; wchar.lisp - <wchar.h>'s strings, numbers and streams ([C23] 7.31); formatted: printf.lisp, scanf.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wide characters compare as the values of wchar_t ([C23] 7.31.4); a comparison answers -1, 0 or 1. wcsftime
;;;; is not here (the library has no strftime), nor wcstold (long double has no value on xcc's targets yet).

(in-package :libc)

;;; ---- copying and concatenation (7.31.4.2, 7.31.4.3) ------------------------------------------------------------

(defcfun "wcslen" ((s (const (* "wchar_t")))) "size_t" (:clause "7.31.4.6.1")
  (let ((i "size_t" 0))
    (while (aref s i) (post++ i))
    (return i)))

(defcfun "wmemcpy" ((d (* "wchar_t")) (s (const (* "wchar_t"))) (n "size_t")) (* "wchar_t") (:clause "7.31.4.2.3")
  (for ((i "size_t" 0) (< i n) (post++ i))
    (setf (aref d i) (aref s i)))
  (return d))

(defcfun "wmemmove" ((d (* "wchar_t")) (s (const (* "wchar_t"))) (n "size_t")) (* "wchar_t") (:clause "7.31.4.2.4")
  (memmove d s (* n (sizeof "wchar_t")))
  (return d))

(defcfun "wcscpy" ((d (* "wchar_t")) (s (const (* "wchar_t")))) (* "wchar_t") (:clause "7.31.4.2.1")
  (let ((i "size_t" 0))
    (while (setf (aref d i) (aref s i)) (post++ i))
    (return d)))

(defcfun "wcsncpy" ((d (* "wchar_t")) (s (const (* "wchar_t"))) (n "size_t")) (* "wchar_t") (:clause "7.31.4.2.2")
  (let ((i "size_t" 0))
    (while (and (< i n) (aref s i))
      (setf (aref d i) (aref s i))
      (post++ i))
    (while (< i n)
      (setf (aref d (post++ i)) 0))
    (return d)))

(defcfun "wcscat" ((d (* "wchar_t")) (s (const (* "wchar_t")))) (* "wchar_t") (:clause "7.31.4.3.1")
  (wcscpy (+ d (wcslen d)) s)
  (return d))

(defcfun "wcsncat" ((d (* "wchar_t")) (s (const (* "wchar_t"))) (n "size_t")) (* "wchar_t") (:clause "7.31.4.3.2")
  (let ((e (* "wchar_t") (+ d (wcslen d))) (i "size_t" 0))
    (while (and (< i n) (aref s i))
      (setf (aref e i) (aref s i))
      (post++ i))
    (setf (aref e i) 0)
    (return d)))

;;; ---- comparison (7.31.4.4) -------------------------------------------------------------------------------------

(defcfun "wmemcmp" ((a (const (* "wchar_t"))) (b (const (* "wchar_t"))) (n "size_t")) :int (:clause "7.31.4.4.5")
  (for ((i "size_t" 0) (< i n) (post++ i))
    (when (/= (aref a i) (aref b i))
      (return (? (< (aref a i) (aref b i)) -1 1))))
  (return 0))

(defcfun "wcsncmp" ((a (const (* "wchar_t"))) (b (const (* "wchar_t"))) (n "size_t")) :int (:clause "7.31.4.4.3")
  (for ((i "size_t" 0) (< i n) (post++ i))
    (when (/= (aref a i) (aref b i))
      (return (? (< (aref a i) (aref b i)) -1 1)))
    (unless (aref a i) (return 0)))
  (return 0))

(defcfun "wcscmp" ((a (const (* "wchar_t"))) (b (const (* "wchar_t")))) :int (:clause "7.31.4.4.1")
  (return (wcsncmp a b "SIZE_MAX")))

;; the "C" locale collates by the values and transforms nothing
(defcfun "wcscoll" ((a (const (* "wchar_t"))) (b (const (* "wchar_t")))) :int (:clause "7.31.4.4.2")
  (return (wcscmp a b)))

(defcfun "wcsxfrm" ((d (* "wchar_t")) (s (const (* "wchar_t"))) (n "size_t")) "size_t" (:clause "7.31.4.4.4")
  (let ((len "size_t" (wcslen s)))
    (when (< len n) (wcscpy d s))
    (return len)))

;;; ---- search (7.31.4.5) -----------------------------------------------------------------------------------------

(defcfun "wmemchr" ((s (const (* "wchar_t"))) (c "wchar_t") (n "size_t")) (* "wchar_t") (:clause "7.31.4.5.8")
  (for ((i "size_t" 0) (< i n) (post++ i))
    (when (= (aref s i) c) (return (cast (* "wchar_t") (+ s i)))))
  (return 0))

(defcfun "wcschr" ((s (const (* "wchar_t"))) (c "wchar_t")) (* "wchar_t") (:clause "7.31.4.5.1")
  (for (() 1 (post++ s))
    (when (= (deref s) c) (return (cast (* "wchar_t") s)))
    (unless (deref s) (return 0)))
  (return 0))

(defcfun "wcsrchr" ((s (const (* "wchar_t"))) (c "wchar_t")) (* "wchar_t") (:clause "7.31.4.5.4")
  (let ((last (* "wchar_t") 0))
    (while 1
      (when (= (deref s) c) (setf last (cast (* "wchar_t") s)))
      (unless (deref s) (return last))
      (post++ s))
    (return last)))

(defcfun "wcsspn" ((s (const (* "wchar_t"))) (set (const (* "wchar_t")))) "size_t" (:clause "7.31.4.5.5")
  (let ((i "size_t" 0))
    (while (and (aref s i) (wcschr set (aref s i))) (post++ i))
    (return i)))

(defcfun "wcscspn" ((s (const (* "wchar_t"))) (set (const (* "wchar_t")))) "size_t" (:clause "7.31.4.5.2")
  (let ((i "size_t" 0))
    (while (and (aref s i) (not (wcschr set (aref s i)))) (post++ i))
    (return i)))

(defcfun "wcspbrk" ((s (const (* "wchar_t"))) (set (const (* "wchar_t")))) (* "wchar_t") (:clause "7.31.4.5.3")
  (incf s (wcscspn s set))
  (return (? (deref s) (cast (* "wchar_t") s) 0)))

(defcfun "wcsstr" ((hay (const (* "wchar_t"))) (needle (const (* "wchar_t")))) (* "wchar_t")
    (:clause "7.31.4.5.6")
  (let ((n "size_t" (wcslen needle)))
    (while (wcsncmp hay needle n)
      (unless (deref hay) (return 0))
      (post++ hay))
    (return (cast (* "wchar_t") hay))))

(defcfun "wcstok" ((s (* "wchar_t")) (set (const (* "wchar_t"))) (place (* (* "wchar_t")))) (* "wchar_t")
    (:clause "7.31.4.5.7")
  (unless s (setf s (deref place)))
  (unless s (return 0))
  (incf s (wcsspn s set))
  (unless (deref s)
    (setf (deref place) 0)
    (return 0))
  (let ((e (* "wchar_t") (+ s (wcscspn s set))))
    (if (deref e)
        (progn (setf (deref e) 0) (setf (deref place) (+ e 1)))
        (setf (deref place) 0))
    (return s)))

(defcfun "wmemset" ((s (* "wchar_t")) (c "wchar_t") (n "size_t")) (* "wchar_t") (:clause "7.31.4.7.1")
  (for ((i "size_t" 0) (< i n) (post++ i))
    (setf (aref s i) c))
  (return s))

;;; ---- numbers (7.31.4.1): the narrow functions, over the string's leading basic characters ----------------------

;; the leading white space skipped and then the basic characters, copied into OWN's ROOM or a block
(defcfun "__lc_narrow" ((s (const (* "wchar_t"))) (skip (* "size_t")) (own (* :char)) (room "size_t")) (* :char)
    (:static t)
  (let ((k "size_t" 0) (n "size_t" 0) (p (* :char) own))
    (while (iswspace (cast "wint_t" (aref s k))) (post++ k))
    (while (and (> (aref s (+ k n)) 0) (< (aref s (+ k n)) 128) (not (iswspace (cast "wint_t" (aref s (+ k n))))))
      (post++ n))
    (when (>= n room)
      (setf p (malloc (+ n 1)))
      (when (= p 0)
        (setf p own)
        (setf n (- room 1))))
    (for ((i "size_t" 0) (< i n) (post++ i))
      (setf (aref p i) (cast :char (aref s (+ k i)))))
    (setf (aref p n) 0)
    (setf (deref skip) k)
    (return p)))

(macrolet ((numbers (&rest entries)
             `(progn
                ,@(loop for (wide narrow type based clause) in entries
                        collect `(defcfun ,wide ((s (const (* "wchar_t"))) (end (* (* "wchar_t")))
                                                 ,@(when based '((base :int))))
                                     ,type (:clause ,clause)
                                   (let ((own (array :char 128)) (skip "size_t") (stop (* :char))
                                         (p (* :char) (__lc-narrow s (addr skip) own (sizeof own)))
                                         (r ,type (,narrow p (addr stop) ,@(when based '(base)))))
                                     (when end
                                       (setf (deref end)
                                             (cast (* "wchar_t") (? (= stop p) s (+ s skip (- stop p))))))
                                     (when (/= p own) (free p))
                                     (return r)))))))
  (numbers ("wcstod" "strtod" :double nil "7.31.4.1.1") ("wcstof" "strtof" :float nil "7.31.4.1.1")
           ("wcstol" "strtol" :long t "7.31.4.1.4") ("wcstoll" "strtoll" :llong t "7.31.4.1.4")
           ("wcstoul" "strtoul" :ulong t "7.31.4.1.4") ("wcstoull" "strtoull" :ullong t "7.31.4.1.4")))

;;; ---- streams (7.31.3) ------------------------------------------------------------------------------------------

(defcfun "fwide" ((f (* "FILE")) (mode :int)) :int (:clause "7.31.3.10")
  (when (and (= (-> f orient) 0) mode)
    (setf (-> f orient) (? (> mode 0) 1 -1)))
  (return (-> f orient)))

(defcfun "fgetwc" ((f (* "FILE"))) "wint_t" (:clause "7.31.3.1")
  (fwide f 1)
  (let ((c :int (fgetc f)))
    (when (= c "EOF") (return "WEOF"))
    (when (> c 127)
      (setf errno "EILSEQ")
      (setf (-> f flags) (logior (-> f flags) "__lc_error"))
      (return "WEOF"))
    (return (cast "wint_t" c))))

(defcfun "fputwc" ((c "wchar_t") (f (* "FILE"))) "wint_t" (:clause "7.31.3.3")
  (fwide f 1)
  (when (> (cast "uint32_t" c) 127)
    (setf errno "EILSEQ")
    (setf (-> f flags) (logior (-> f flags) "__lc_error"))
    (return "WEOF"))
  (return (? (= (fputc (cast :int c) f) "EOF") "WEOF" (cast "wint_t" c))))

(defcfun "getwc" ((f (* "FILE"))) "wint_t" (:clause "7.31.3.6")
  (return (fgetwc f)))

(defcfun "getwchar" () "wint_t" (:clause "7.31.3.7")
  (return (fgetwc "stdin")))

(defcfun "putwc" ((c "wchar_t") (f (* "FILE"))) "wint_t" (:clause "7.31.3.8")
  (return (fputwc c f)))

(defcfun "putwchar" ((c "wchar_t")) "wint_t" (:clause "7.31.3.9")
  (return (fputwc c "stdout")))

(defcfun "ungetwc" ((c "wint_t") (f (* "FILE"))) "wint_t" (:clause "7.31.3.11")
  (when (or (= c "WEOF") (> c 127)) (return "WEOF"))
  (fwide f 1)
  (return (? (= (ungetc (cast :int c) f) "EOF") "WEOF" c)))

(defcfun "fgetws" ((s (* "wchar_t")) (n :int) (f (* "FILE"))) (* "wchar_t") (:clause "7.31.3.2")
  (let ((i :int 0) (c "wint_t" 0))
    (when (<= n 0) (return 0))
    (while (< (+ i 1) n)
      (setf c (fgetwc f))
      (when (= c "WEOF") (break))
      (setf (aref s (post++ i)) (cast "wchar_t" c))
      (when (= c #\Newline) (break)))
    (when (or (and (= i 0) (> n 1)) (and (= c "WEOF") (ferror f))) (return 0))
    (setf (aref s i) 0)
    (return s)))

(defcfun "fputws" ((s (const (* "wchar_t"))) (f (* "FILE"))) :int (:clause "7.31.3.4")
  (for (() (deref s) (post++ s))
    (when (= (fputwc (deref s) f) "WEOF") (return "EOF")))
  (return 0))
