;;;; non2crt.lisp - static-subset C99 lowering parity test for non2c.lisp & gf.lisp runtime macros.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun rt-oc60-add (a b)
  (declare (type u64 a b))
  (oc-add 60 a b))

(defun rt-oc60-sub (a b)
  (declare (type u64 a b))
  (oc-sub 60 a b))

(defun rt-oc60-canon (x)
  (declare (type u64 x))
  (oc-canon 60 x))

(defun rt-sm16-add (a b)
  (declare (type u16 a b))
  (sm-add 16 a b))

(defun rt-bias8-add (a b)
  (declare (type u8 a b))
  (bias-add 8 127 a b))

(defun rt-bcd4-add (a b)
  (declare (type u16 a b))
  (bcd-packed-add-val 4 a b 0))

(defun rt-bcd4-sub (a b)
  (declare (type u16 a b))
  (bcd-packed-sub-val 4 a b 0))

(defun rt-bcd-daa (v hc c)
  (declare (type u8 v hc c))
  (bcd-daa-val v hc c))

(defun rt-gf28-mul (a b)
  (declare (type u8 a b))
  (gf2n-mul-rt 8 #x11B a b))

(defun rt-gf28-barrett (tval)
  (declare (type u16 tval))
  (gf2n-barrett-reduce-rt 8 #x11B tval))

(define-entry main "main" ()
  (host-write-hex (rt-oc60-add 42 (oc-neg 60 17)) 16)
  (host-newline)
  (host-write-hex (rt-oc60-canon (rt-oc60-sub 99 99)) 16)
  (host-newline)
  (host-write-hex (rt-sm16-add #x8010 #x0025) 4)
  (host-newline)
  (host-write-hex (rt-bias8-add 152 117) 2)
  (host-newline)
  (host-write-hex (rt-bcd4-add #x1999 #x2001) 4)
  (host-newline)
  (host-write-hex (rt-bcd4-sub #x2000 #x0001) 4)
  (host-newline)
  (host-write-hex (rt-bcd-daa #x9A 0 0) 2)
  (host-newline)
  (host-write-hex (rt-gf28-mul #x57 #x83) 2)
  (host-newline)
  (host-write-hex (rt-gf28-barrett #x2B79) 2)
  (host-newline))

#-ctil (main)
