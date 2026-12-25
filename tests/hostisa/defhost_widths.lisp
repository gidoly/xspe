;;;; defhost_widths.lisp - native-friendly DEFHOST word widths, DEFHOST-32/-64, DEFHOST-ABI, and DEFOS-CALL (#3408).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(declaim (type (simple-array u8 (32)) *dw-buf*))
(defvar *dw-buf* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))

;; 1. Native-width DEFHOST using semantic roles (:addr, :count, :uword, :sword, :scount, :time) and uword/sword.
(defhost host-wnative-add ((addr :addr) (cnt :count) (delta :sword)) :uword
  (+ addr cnt delta))

(defhost host-wnative-diff ((a uword) (b uword)) sword
  (- a b))

;; 2. Explicit fixed-width DEFHOST-32 and DEFHOST-64 variants.
(defhost-32 host-wfixed-32 ((a :addr) (b :sword)) :scount
  (+ a b))

(defhost-64 host-wfixed-64 ((a :time) (b :uword)) :uword
  (+ a b))

;; 3. Moldable DEFHOST: declared wide (u64/s64) for callers, molded by host layer to 32-bit C ABI via DEFHOST-ABI.
(defhost host-wmold-read ((ea u64) (n u64)) s64
  (+ ea n))

(defhost-abi host-wmold-read :params (u32 u32) :result s32 :c-name "host_wmold_read_32")

;; 4. Native-width DEFHOST answered in Lisp via DEFHOST-BODY (src/hostisa/body.lisp).
(defhost host-wbody-scale ((x :uword) (y :count)) :uword
  0)

(defhost-body host-wbody-scale (x y)
  (* x y))

;; 5. Direct OS call using native pointer/size widths.
(defos-call os-wtest-memcmp "memcmp" ((a :cptr) (b :cptr) (n :size)) s32
  :effects (:reads t)
  :body ((dotimes (i n 0)
           (let ((x (host-peek8 (+ a i))) (y (host-peek8 (+ b i))))
             (unless (= x y) (return (- x y)))))))

(defun dw-main ()
  (let* ((a (the uword 1000))
         (b (the uword 234))
         (d (the sword -34))
         (r-nat (host-wnative-add a b d))
         (r-diff (host-wnative-diff a b))
         (r-32 (host-wfixed-32 40000 -500))
         (r-64 (host-wfixed-64 #x100000000 42))
         (r-mold (host-wmold-read 4096 64))
         (r-body (host-wbody-scale 12 9))
         (p0 (host-buf-addr *dw-buf* 0))
         (p1 (host-buf-addr *dw-buf* 8)))
    (declare (type uword a b r-nat p0 p1) (type sword d r-diff)
             (type s32 r-32) (type u64 r-64))
    (host-poke32 p0 #x11223344)
    (host-poke32 p1 #x11223344)
    (let ((cmp (os-wtest-memcmp p0 p1 4))
          (ld (host-peek32 p0)))
      (declare (type s32 cmp) (type u32 ld))
      (host-write-string "nat=") (host-write-udec r-nat)
      (host-write-string " diff=") (host-write-dec r-diff)
      (host-write-string " f32=") (host-write-dec r-32)
      (host-write-string " f64=") (host-write-hex r-64 10)
      (host-write-string " mold=") (host-write-dec r-mold)
      (host-write-string " body=") (host-write-udec r-body)
      (host-write-string " os=") (host-write-dec cmp)
      (host-write-string " ld=") (host-write-hex ld 8)
      (host-newline)))
  nil)

(define-entry dw-entry "main" () (dw-main))
