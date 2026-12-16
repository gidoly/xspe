;;;; enc.lisp - STM8 state, big-endian memory/stack, and branch condition tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.stm8)

(check-true "model-stm8" (stm8-cpu-p (make-stm8-cpu)))

;; Big-endian 16/24-bit memory helpers
(stm8-wr16 #x1200 #xBEEF)
(check-eq "be-hi"   (stm8-rd8 #x1200) #xBE)
(check-eq "be-lo"   (stm8-rd8 #x1201) #xEF)
(check-eq "be-rd16" (stm8-rd16 #x1200) #xBEEF)

(stm8-wr8 #x021000 #x12)
(stm8-wr8 #x021001 #x34)
(stm8-wr8 #x021002 #x56)
(check-eq "be-rd24" (stm8-rd24 #x021000) #x123456)

;; Base & 0x90 condition evaluations
(check-eq "cond-jra"   (stm8-cond-p 0 #x20 0) t)
(check-eq "cond-jrf"   (stm8-cond-p 0 #x21 #xFF) nil)
(check-eq "cond-jrugt" (stm8-cond-p 0 #x22 0) t)
(check-eq "cond-jrule" (stm8-cond-p 0 #x23 +cc-z+) t)
(check-eq "cond-jreq"  (stm8-cond-p 0 #x27 +cc-z+) t)
(check-eq "cond-jrsgt" (stm8-cond-p 0 #x2C 0) t)
(check-eq "cond-jrslt" (stm8-cond-p 0 #x2F +cc-n+) t)
(check-eq "cond-jrh"   (stm8-cond-p #x90 #x29 +cc-h+) t)
(check-eq "cond-jrnh"  (stm8-cond-p #x90 #x28 0) t)
(check-eq "cond-jrm"   (stm8-cond-p #x90 #x2D (logior +cc-i1+ +cc-i0+)) t)
(check-eq "cond-jrnm"  (stm8-cond-p #x90 #x2C +cc-i1+) t)

(finish-suite "stm8_enc")
