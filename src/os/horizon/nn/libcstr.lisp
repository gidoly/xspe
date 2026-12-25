;;;; libcstr.lisp - libc_str: the C library's string and memory functions on guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/libc_std.c ([SCARLETNX]).
;;;;
;;;; The functions of string.h that a module exports ([C23] 7.26
;;;; *(unverified)*), strcasecmp and its kin (POSIX strings.h), and BSD's
;;;; strlcpy and strlcat, as the SDK's C library does them: that library is
;;;; musl's (ScarletNX's libc_std.c), and only its C locale exists.
;;;;
;;;; What a function does is declared once, in src/lib/libc (ISO C's, and
;;;; POSIX's over it): a hook here is its prototype and a call of it, with
;;;; libcbind.lisp's guest memory and the SDK's choices. Only what the SDK has
;;;; beyond those is written here.
;;;;
;;;; memset_s is C11's (annex K): the bytes set up to the destination's
;;;; size, and EINVAL (22) when more were asked or the destination is NULL,
;;;; as ScarletNX does it.

(in-package :os.horizon.nn)

(defconstant +libc-einval+ 22)

(defun libc-reset ()
  (setq *libc-strtok* 0)
  nil)

;;; ---- memory ------------------------------------------------------------------------------------------------------

(defun nn-memcmp (a b n)
  "bulk 64-bit memcmp -> signed difference of first differing unsigned bytes, or 0"
  (declare (type (unsigned-byte 64) a b n))
  (when (or (= n 0) (= a b)) (return-from nn-memcmp 0))
  (let ((pa (nn-mem-span a n))
        (pb (nn-mem-span b n)))
    (declare (type (unsigned-byte 64) pa pb))
    (if (and (/= pa 0) (/= pb 0))
        (let ((rem n))
          (declare (type (unsigned-byte 64) rem))
          (loop while (>= rem 8) do
            (let ((va (span-read 64 pa))
                  (vb (span-read 64 pb)))
              (declare (type (unsigned-byte 64) va vb))
              (when (/= va vb)
                (let* ((off (ash (ctz 64 (logxor va vb)) -3))
                       (xa (span-read 8 (+ pa off)))
                       (xb (span-read 8 (+ pb off))))
                  (declare (type (unsigned-byte 64) off) (type (signed-byte 32) xa xb))
                  (return-from nn-memcmp (- xa xb)))))
            (setq pa (+ pa 8) pb (+ pb 8) rem (- rem 8)))
          (loop while (> rem 0) do
            (let ((xa (span-read 8 pa))
                  (xb (span-read 8 pb)))
              (declare (type (signed-byte 32) xa xb))
              (when (/= xa xb) (return-from nn-memcmp (- xa xb))))
            (setq pa (+ pa 1) pb (+ pb 1) rem (- rem 1))))
        (let ((aa a) (bb b) (rem n))
          (declare (type (unsigned-byte 64) aa bb rem))
          (loop while (>= rem 8) do
            (let ((va (wr64 aa))
                  (vb (wr64 bb)))
              (declare (type (unsigned-byte 64) va vb))
              (when (/= va vb)
                (let* ((off (ash (ctz 64 (logxor va vb)) -3))
                       (xa (wr8 (+ aa off)))
                       (xb (wr8 (+ bb off))))
                  (declare (type (unsigned-byte 64) off) (type (signed-byte 32) xa xb))
                  (return-from nn-memcmp (- xa xb)))))
            (setq aa (+ aa 8) bb (+ bb 8) rem (- rem 8)))
          (loop while (> rem 0) do
            (let ((xa (wr8 aa))
                  (xb (wr8 bb)))
              (declare (type (signed-byte 32) xa xb))
              (when (/= xa xb) (return-from nn-memcmp (- xa xb))))
            (setq aa (+ aa 1) bb (+ bb 1) rem (- rem 1))))))
  0)

(defun nn-memchr (s ch n)
  "bulk 64-bit SWAR memchr -> guest address of first matching byte, or 0"
  (declare (type (unsigned-byte 64) s n) (type (signed-byte 32) ch))
  (when (= n 0) (return-from nn-memchr 0))
  (let* ((want (ldb (byte 8 0) ch))
         (mask (wrap 64 (* (the (unsigned-byte 64) want) #x0101010101010101)))
         (sp (nn-mem-span s n)))
    (declare (type (unsigned-byte 8) want) (type (unsigned-byte 64) mask sp))
    (if (/= sp 0)
        (let ((off 0) (rem n))
          (declare (type (unsigned-byte 64) off rem))
          (loop while (>= rem 8) do
            (let* ((x (logxor (span-read 64 (+ sp off)) mask))
                   (z (logand (wrap 64 (- x #x0101010101010101))
                              (logand (lognot x) #x8080808080808080))))
              (declare (type (unsigned-byte 64) x z))
              (when (/= z 0)
                (return-from nn-memchr (wrap 64 (+ s off (ash (ctz 64 z) -3))))))
            (setq off (+ off 8) rem (- rem 8)))
          (loop while (> rem 0) do
            (when (= (span-read 8 (+ sp off)) want)
              (return-from nn-memchr (wrap 64 (+ s off))))
            (setq off (+ off 1) rem (- rem 1))))
        (let ((p s) (rem n))
          (declare (type (unsigned-byte 64) p rem))
          (loop while (>= rem 8) do
            (let* ((x (logxor (wr64 p) mask))
                   (z (logand (wrap 64 (- x #x0101010101010101))
                              (logand (lognot x) #x8080808080808080))))
              (declare (type (unsigned-byte 64) x z))
              (when (/= z 0)
                (return-from nn-memchr (wrap 64 (+ p (ash (ctz 64 z) -3))))))
            (setq p (+ p 8) rem (- rem 8)))
          (loop while (> rem 0) do
            (when (= (wr8 p) want) (return-from nn-memchr p))
            (setq p (+ p 1) rem (- rem 1))))))
  0)

(defun nn-strlen (s)
  "8-byte aligned SWAR strlen -> byte length before first NUL"
  (declare (type (unsigned-byte 64) s))
  (let ((p s))
    (declare (type (unsigned-byte 64) p))
    (loop while (/= (logand p 7) 0) do
      (when (= (wr8 p) 0) (return-from nn-strlen (- p s)))
      (setq p (+ p 1)))
    (loop
      (let* ((page-rem (- 4096 (logand p 4095)))
             (sp (nn-mem-span p page-rem)))
        (declare (type (unsigned-byte 64) page-rem sp))
        (if (/= sp 0)
            (let ((off 0))
              (declare (type (unsigned-byte 64) off))
              (loop while (< off page-rem) do
                (let* ((w (span-read 64 (+ sp off)))
                       (z (logand (wrap 64 (- w #x0101010101010101))
                                  (logand (lognot w) #x8080808080808080))))
                  (declare (type (unsigned-byte 64) w z))
                  (when (/= z 0)
                    (return-from nn-strlen (wrap 64 (+ (- p s) off (ash (ctz 64 z) -3))))))
                (setq off (+ off 8)))
              (setq p (+ p page-rem)))
            (let ((off 0))
              (declare (type (unsigned-byte 64) off))
              (loop while (< off page-rem) do
                (let* ((w (wr64 (+ p off)))
                       (z (logand (wrap 64 (- w #x0101010101010101))
                                  (logand (lognot w) #x8080808080808080))))
                  (declare (type (unsigned-byte 64) w z))
                  (when (/= z 0)
                    (return-from nn-strlen (wrap 64 (+ (- p s) off (ash (ctz 64 z) -3))))))
                (setq off (+ off 8)))
              (setq p (+ p page-rem))))))))

(defun nn-strnlen (s n)
  "8-byte aligned SWAR strnlen -> byte length before first NUL, capped at N"
  (declare (type (unsigned-byte 64) s n))
  (when (= n 0) (return-from nn-strnlen 0))
  (let ((p s) (rem n))
    (declare (type (unsigned-byte 64) p rem))
    (loop while (and (> rem 0) (/= (logand p 7) 0)) do
      (when (= (wr8 p) 0) (return-from nn-strnlen (- p s)))
      (setq p (+ p 1) rem (- rem 1)))
    (loop while (>= rem 8) do
      (let* ((page-rem (- 4096 (logand p 4095)))
             (chunk (logand (if (< rem page-rem) rem page-rem) (lognot 7)))
             (sp (nn-mem-span p chunk)))
        (declare (type (unsigned-byte 64) page-rem chunk sp))
        (if (/= sp 0)
            (let ((off 0))
              (declare (type (unsigned-byte 64) off))
              (loop while (< off chunk) do
                (let* ((w (span-read 64 (+ sp off)))
                       (z (logand (wrap 64 (- w #x0101010101010101))
                                  (logand (lognot w) #x8080808080808080))))
                  (declare (type (unsigned-byte 64) w z))
                  (when (/= z 0)
                    (return-from nn-strnlen (wrap 64 (+ (- p s) off (ash (ctz 64 z) -3))))))
                (setq off (+ off 8))))
            (let ((off 0))
              (declare (type (unsigned-byte 64) off))
              (loop while (< off chunk) do
                (let* ((w (wr64 (+ p off)))
                       (z (logand (wrap 64 (- w #x0101010101010101))
                                  (logand (lognot w) #x8080808080808080))))
                  (declare (type (unsigned-byte 64) w z))
                  (when (/= z 0)
                    (return-from nn-strnlen (wrap 64 (+ (- p s) off (ash (ctz 64 z) -3))))))
                (setq off (+ off 8)))))
        (setq p (+ p chunk) rem (- rem chunk))))
    (loop while (> rem 0) do
      (when (= (wr8 p) 0) (return-from nn-strnlen (- p s)))
      (setq p (+ p 1) rem (- rem 1))))
  n)

(defhook libc-memcmp "memcmp"
  :family libc-str :ret :i32 :args ((a :addr) (b :addr) (n :u64))
  :effects :none
  (nn-memcmp a b n))

(defhook libc-memchr "memchr"
  :family libc-str :ret :addr :args ((s :addr) (ch :i32) (n :u64))
  :effects :none
  (nn-memchr s ch n))

(defhook libc-memset-s "memset_s"
  :family libc-str :ret :i32 :args ((dst :addr) (size :u64) (ch :i32) (n :u64))
  :effects ((:writes dst size))
  (if (= dst 0)
      +libc-einval+
      (progn (nn-memset dst ch (if (< n size) n size))
             (if (> n size) +libc-einval+ 0))))

;;; ---- lengths and comparisons ------------------------------------------------------------------------------------

(defhook libc-strlen "strlen"
  :family libc-str :ret :u64 :args ((s :addr))
  :effects :none
  (nn-strlen s))
(defhook libc-strnlen "strnlen"
  :family libc-str :ret :u64 :args ((s :addr) (n :u64))
  :effects :none
  (nn-strnlen s n))
(defhook libc-strcmp "strcmp"
  :family libc-str :ret :i32 :args ((a :addr) (b :addr))
  :effects :none
  (libc:lc-strcmp a b))
(defhook libc-strcoll "strcoll"
  :family libc-str :ret :i32 :args ((a :addr) (b :addr))
  :effects :none
  (libc:lc-strcoll a b))
(defhook libc-strncmp "strncmp"
  :family libc-str :ret :i32 :args ((a :addr) (b :addr) (n :u64))
  :effects :none
  (libc:lc-strncmp a b n))
(defhook libc-strcasecmp "strcasecmp"
  :family libc-str :ret :i32 :args ((a :addr) (b :addr))
  :effects :none
  (libc:lc-strcasecmp a b))
(defhook libc-strncasecmp "strncasecmp"
  :family libc-str :ret :i32 :args ((a :addr) (b :addr) (n :u64))
  :effects :none
  (libc:lc-strncasecmp a b n))
(defhook libc-strncasecmp-l "strncasecmp_l"
  :family libc-str :ret :i32 :args ((a :addr) (b :addr) (n :u64) (locale :addr))
  :effects :none
  (libc:lc-strncasecmp a b n))

;;; ---- copies ------------------------------------------------------------------------------------------------------

(defhook libc-strcpy "strcpy"
  :family libc-str :ret :addr :args ((dst :addr) (src :addr))
  :effects ((:writes dst (:text src)) (:reads src (:text src)))
  (libc:lc-strcpy dst src))

(defhook libc-stpcpy "stpcpy"
  :family libc-str :ret :addr :args ((dst :addr) (src :addr))
  :effects ((:writes dst (:text src)) (:reads src (:text src)))
  (let ((n (nn-strlen src)))
    (declare (type (unsigned-byte 64) n))
    (nn-memcpy-fwd dst src (+ n 1))
    (+ dst n)))

(defhook libc-strncpy "strncpy"
  :family libc-str :ret :addr :args ((dst :addr) (src :addr) (n :u64))
  :effects ((:writes dst n) (:reads src n))
  (libc:lc-strncpy dst src n))

(defhook libc-strcat "strcat"
  :family libc-str :ret :addr :args ((dst :addr) (src :addr))
  :effects ((:writes dst (:text dst src)) (:reads dst (:text dst)) (:reads src (:text src)))
  (libc:lc-strcat dst src))

(defhook libc-strncat "strncat"
  :family libc-str :ret :addr :args ((dst :addr) (src :addr) (n :u64))
  :effects ((:writes dst (:text dst src)) (:reads dst (:text dst)) (:reads src (:text src)))
  (libc:lc-strncat dst src n))

;; the length of the string they tried to make
(defun str-lcpy (dst src n)
  (declare (type (unsigned-byte 64) dst src n))
  (let ((len (nn-strlen src)))
    (declare (type (unsigned-byte 64) len))
    (when (/= n 0)
      (let ((k (if (< len (- n 1)) len (- n 1))))
        (declare (type (unsigned-byte 64) k))
        (nn-memcpy-fwd dst src k)
        (ww8 (+ dst k) 0)))
    len))

(defhook libc-strlcpy "strlcpy"
  :family libc-str :ret :u64 :args ((dst :addr) (src :addr) (n :u64))
  :effects ((:writes dst n) (:reads src (:text src)))
  (str-lcpy dst src n))

(defhook libc-strlcat "strlcat"
  :family libc-str :ret :u64 :args ((dst :addr) (src :addr) (n :u64))
  :effects ((:writes dst n) (:reads dst n) (:reads src (:text src)))
  (let ((had (nn-strnlen dst n)))
    (declare (type (unsigned-byte 64) had))
    (if (= had n)
        (+ n (nn-strlen src))
        (+ had (str-lcpy (+ dst had) src (- n had))))))

;;; ---- searches ----------------------------------------------------------------------------------------------------

;; the byte CH (as a char) in S, its terminator too
(defhook libc-strchr "strchr"
  :family libc-str :ret :addr :args ((s :addr) (ch :i32))
  :effects :none
  (libc:lc-strchr s ch))

(defhook libc-strrchr "strrchr"
  :family libc-str :ret :addr :args ((s :addr) (ch :i32))
  :effects :none
  (libc:lc-strrchr s ch))

(defhook libc-strstr "strstr"
  :family libc-str :ret :addr :args ((s :addr) (sub :addr))
  :effects :none
  (libc:lc-strstr s sub))
(defhook libc-strcasestr "strcasestr"
  :family libc-str :ret :addr :args ((s :addr) (sub :addr))
  :effects :none
  (libc:lc-strcasestr s sub))

(defhook libc-strpbrk "strpbrk"
  :family libc-str :ret :addr :args ((s :addr) (set :addr))
  :effects :none
  (libc:lc-strpbrk s set))

(defhook libc-strspn "strspn"
  :family libc-str :ret :u64 :args ((s :addr) (set :addr))
  :effects :none
  (libc:lc-strspn s set))
(defhook libc-strcspn "strcspn"
  :family libc-str :ret :u64 :args ((s :addr) (set :addr))
  :effects :none
  (libc:lc-strcspn s set))

(defhook libc-strtok "strtok"
  :family libc-str :ret :addr :args ((s :addr) (delim :addr))
  (libc:lc-strtok s delim))

(defhook libc-strtok-r "strtok_r"
  :family libc-str :ret :addr :args ((s :addr) (delim :addr) (save :addr))
  (libc:lc-strtok_r s delim save))
