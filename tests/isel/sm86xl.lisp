;;;; sm86xl.lisp - SM86 run-time SPIR-V translators for tests (isel_sm86spv_val, isel_sm86spv_gpu).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Generates run-time SPIR-V translators via DEFINE-SPV-TRANSLATOR (src/isel/spvxl.lisp)
;;;; from SM86's ISA description and SPIR-V scalar/float tiles:
;;;;   SM86XL   :exact float policy (:spv-float-flush, :spv-float), integer, uniform, flow, kill
;;;;   SM86XLA  :any-nan float policy (:spv-float-any) for MUFU and unfused FFMA
;;;;   SM86XLF  fused hosts (:spv-float-flush-fma, :spv-float-fma) for OpFmaKHR FFMA
;;;;   SM86IO   stage I/O (ain/aout) and storage-table constant banks (ldc, uldc-idx)

(in-package :isel)

(define-spv-translator sm86xl :isa isa.sm86::sm86 :hosts (:spv-float-flush :spv-float)
  :combine isa.sm86:*sm86-modifier-sets*
  :decode isa.sm86::sm86-decode :guard isa.sm86::sm86-guard
  :arrays ((isa.sm86::*sm86-cb* :bank-words 16384 :set 1))
  :names (isa.sm86::exit isa.sm86::bra isa.sm86::kill
          isa.sm86::nop isa.sm86::depbar isa.sm86::bssy isa.sm86::bsync isa.sm86::break isa.sm86::errbar
          isa.sm86::bmov-r isa.sm86::bmov-bi isa.sm86::bmov-bl
          isa.sm86::mov-rr isa.sm86::mov-ir isa.sm86::mov-cr isa.sm86::mov-ur
          isa.sm86::umov-ir isa.sm86::umov-ur
          isa.sm86::iadd3-rr isa.sm86::iadd3-ri isa.sm86::iadd3-ir isa.sm86::iadd3-cr isa.sm86::iadd3-ur isa.sm86::iadd3-ru
          isa.sm86::uiadd3-rr isa.sm86::uiadd3-ri isa.sm86::uiadd3-ir
          isa.sm86::imad-rr isa.sm86::imad-ri isa.sm86::imad-ir isa.sm86::imad-ur
          isa.sm86::uimad-rr isa.sm86::uimad-ri
          isa.sm86::imad-wide-rr isa.sm86::imad-wide-ur isa.sm86::uimad-wide-rr
          isa.sm86::imad-hi-rr isa.sm86::imad-hi-ir isa.sm86::imad-hi-ur
          isa.sm86::imnmx-rr isa.sm86::imnmx-ir isa.sm86::uimnmx-rr
          isa.sm86::sel-rr isa.sm86::sel-ir isa.sm86::sel-ur isa.sm86::usel-rr isa.sm86::usel-ri isa.sm86::usel-ir
          isa.sm86::flo-rr isa.sm86::flo-ur isa.sm86::uflo-rr isa.sm86::popc-rr isa.sm86::upopc-rr
          isa.sm86::brev-rr isa.sm86::ubrev-rr isa.sm86::ubrev-ri isa.sm86::iabs-rr
          isa.sm86::sgxt-rr isa.sm86::sgxt-ir isa.sm86::sgxt-ur isa.sm86::usgxt-rr
          isa.sm86::lea-rr isa.sm86::lea-ri isa.sm86::lea-ir isa.sm86::ulea-rr isa.sm86::ulea-ri
          isa.sm86::lop3-rr isa.sm86::lop3-ri isa.sm86::lop3-ir isa.sm86::ulop3-rr isa.sm86::ulop3-ri
          isa.sm86::shf-rr isa.sm86::shf-ri isa.sm86::shf-ir isa.sm86::ushf-rr isa.sm86::ushf-ri
          isa.sm86::prmt-rr isa.sm86::prmt-ir isa.sm86::prmt-ur isa.sm86::uprmt-rr
          isa.sm86::isetp-rr isa.sm86::isetp-ir isa.sm86::uisetp-rr
          isa.sm86::plop3 isa.sm86::uplop3 isa.sm86::psetp isa.sm86::p2r-ir isa.sm86::r2p-ir isa.sm86::cs2r
          isa.sm86::s2r isa.sm86::s2ur
          isa.sm86::uldc
          isa.sm86::fadd-rr isa.sm86::fadd-ri isa.sm86::fadd-ir isa.sm86::fadd-cr isa.sm86::fadd-ur isa.sm86::fadd-ru
          isa.sm86::fmul-rr isa.sm86::fmul-ir isa.sm86::fmul-cr isa.sm86::fmul-ur
          isa.sm86::fmnmx-rr isa.sm86::fmnmx-ir
          isa.sm86::fset-rr isa.sm86::fset-ir
          isa.sm86::fsetp-rr isa.sm86::fsetp-ir
          isa.sm86::hsetp2-rr
          isa.sm86::fsel-rr isa.sm86::fsel-ir
          isa.sm86::f2i-rr isa.sm86::f2ip isa.sm86::i2f-rr isa.sm86::i2fp-rr isa.sm86::i2fp-ur isa.sm86::frnd-rr isa.sm86::frnd-ir
          isa.sm86::dadd-rr isa.sm86::dmul-rr isa.sm86::f2f64-rr
          isa.sm86::f2i64-rr isa.sm86::f2i64-ir isa.sm86::f2i64-cr isa.sm86::f2i64-ur
          isa.sm86::i2f64-rr
          isa.sm86::bar isa.sm86::membar isa.sm86::ldg isa.sm86::ldg-nou))

(define-spv-translator sm86xla :isa isa.sm86::sm86 :hosts (:spv-float-any)
  :combine ((isa.sm86::b78 isa.sm86::b77))
  :decode isa.sm86::sm86-decode :guard isa.sm86::sm86-guard
  :arrays ((isa.sm86::*sm86-cb* :bank-words 16384 :set 1))
  :names (isa.sm86::exit isa.sm86::mov-ir isa.sm86::umov-ir isa.sm86::lop3-ri isa.sm86::i2f-rr isa.sm86::fadd-rr isa.sm86::mufu-rr isa.sm86::ffma-rr
          isa.sm86::f2f-ir isa.sm86::f2fp-rr
          isa.sm86::hadd2-rr isa.sm86::hmul2-rr isa.sm86::hmnmx2-rr
          isa.sm86::hfma2-mma-rr isa.sm86::hfma2-mma-ri
          isa.sm86::hfma2-rr isa.sm86::hfma2-ur isa.sm86::hfma2-ru))

(define-spv-translator sm86xlf :isa isa.sm86::sm86 :hosts (:spv-float-flush-fma :spv-float-fma)
  :device-modes (:nan-preserve :denorm-preserve :denorm-flush :fma)
  :decode isa.sm86::sm86-decode :guard isa.sm86::sm86-guard
  :arrays ((isa.sm86::*sm86-cb* :bank-words 16384 :set 1))
  :names (isa.sm86::exit isa.sm86::mov-ir isa.sm86::i2f-rr isa.sm86::ffma-rr isa.sm86::ffma-ri isa.sm86::ffma-cr isa.sm86::ffma-ir))

(define-spv-translator sm86io :isa isa.sm86::sm86 :hosts (:spv-float-flush :spv-float)
  :decode isa.sm86::sm86-decode :guard isa.sm86::sm86-guard
  :io (:in isa.sm86::ain :out isa.sm86::aout)
  :arrays ((isa.sm86::*sm86-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
  :names (isa.sm86::exit isa.sm86::mov-ir isa.sm86::mov-ur isa.sm86::umov-ir
          isa.sm86::fadd-rr isa.sm86::fadd-cr isa.sm86::fmul-rr
          isa.sm86::lop3-ri isa.sm86::ldc isa.sm86::uldc isa.sm86::uldc-idx
          isa.sm86::ald isa.sm86::ast isa.sm86::ipa isa.sm86::ipa-u))

(define-spv-translator sm86tex :isa isa.sm86::sm86 :hosts (:spv-float)
  :decode isa.sm86::sm86-decode :guard isa.sm86::sm86-guard
  :io (:in isa.sm86::ain :out isa.sm86::aout)
  :arrays ((isa.sm86::*sm86-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
  :names (isa.sm86::exit isa.sm86::mov-ir isa.sm86::ipa
          isa.sm86::txq isa.sm86::txq-b isa.sm86::txq-u
          isa.sm86::tex isa.sm86::tex-u isa.sm86::tld isa.sm86::tld-u isa.sm86::tld4 isa.sm86::tld4-u))

(defun x86l-program (items)
  "assemble ITEMS into a list of 128-bit instruction words starting at byte address 0"
  (coerce (isa.sm86::sm86-program
           (mapcar (lambda (it)
                     (if (symbolp it) it (cons (intern (symbol-name (car it)) :isa.sm86) (cdr it))))
                   items)
           :code 0)
          'list))

(defun x86l-programs ()
  (list
   (cons "int"
         '((iadd3-rr :rd 10 :ra 1 :rb 2 :rc 255 :p 0)
           (iadd3-rr :rd 11 :ra 1 :rb 2 :rc 3 :b-neg 1)
           (imad-rr :rd 12 :ra 1 :rb 2 :rc 3)
           (imnmx-rr :rd 13 :ra 1 :rb 2 :signed 1)
           (sel-rr :rd 14 :ra 1 :rb 2 :pred-s 0)
           (popc-rr :rd 16 :rb 2)
           (iabs-rr :rd 18 :rb 1)
           (lea-rr :rd 20 :ra 1 :rb 2 :shift 3)
           (lop3-rr :rd 21 :ra 1 :rb 2 :rc 3 :lut #x96)
           (shf-ir :rd 22 :ra 1 :imm 4 :rc 2 :right 1 :dtype 3)
           (isetp-rr :ra 1 :rb 2 :cmp 1 :signed 1 :pred-d 1 :pred-dn 2)
           (cs2r :rd 24 :sr 255)
           (exit)))
   (cons "int-w2"
         '((imad-wide-rr :rd 10 :ra 1 :rb 2 :rc 3 :p 0 :signed 0)
           (imad-wide-rr :rd 12 :ra 1 :rb 2 :rc 3 :p 1 :signed 1 :x 1 :carry-1 0 :carry-1-not 0)
           (uimad-wide-rr :rd 12 :ra 5 :rb 6 :rc 8 :p 0)
           (imad-hi-rr :rd 14 :ra 1 :rb 2 :rc 3 :p 2 :signed 0 :x 1 :carry-1 1 :carry-1-not 0)
           (imad-hi-rr :rd 15 :ra 1 :rb 2 :rc 3 :p 3 :signed 1 :c-neg 1)
           (flo-rr :rd 16 :rb 1 :signed 0)
           (flo-rr :rd 17 :rb 1 :signed 1 :sh 1)
           (flo-rr :rd 18 :rb 255 :signed 0 :sh 1)
           (uflo-rr :rd 14 :rb 5 :signed 1)
           (sgxt-rr :rd 19 :ra 1 :rb 2 :signed 0)
           (sgxt-rr :rd 20 :ra 1 :rb 2 :signed 1)
           (sgxt-rr :rd 21 :ra 1 :rb 255 :signed 1)
           (sgxt-ir :rd 22 :ra 1 :imm 12 :signed 0)
           (prmt-rr :rd 23 :ra 1 :rb 2 :rc 3 :mode 0)
           (prmt-ur :rd 24 :ra 1 :ub 5 :rc 3 :mode 0)
           (uprmt-rr :rd 15 :ra 5 :rb 6 :rc 7 :mode 0)
           (i2fp-rr :rd 25 :rb 1 :f75w2 2 :f84w2 2 :b74 1 :f78w2 0)
           (i2fp-rr :rd 26 :rb 1 :f75w2 2 :f84w2 1 :b74 1 :f60w2 2 :f78w2 0)
           (i2fp-rr :rd 27 :rb 2 :f75w2 2 :f84w2 0 :b74 0 :f60w2 1 :f78w2 0)
           (exit)))
   (cons "uni"
         '((umov-ir :rd 5 :imm 17)
           (uldc :urd 6 :bank 0 :offset 4 :type 4)
           (uiadd3-rr :rd 7 :ra 5 :rb 6 :rc 63 :p 0)
           (uimad-rr :rd 8 :ra 5 :rb 6 :rc 7)
           (ulop3-rr :rd 9 :ra 7 :rb 8 :rc 63 :lut #xC0)
           (uisetp-rr :ra 7 :rb 8 :cmp 1 :pred-d 1 :pred-dn 2)
           (usel-rr :rd 10 :ra 7 :rb 8 :pred-s 1)
           (usel-ri :rd 12 :ra 7 :rb #x55 :pred-s 1)
           (ubrev-ri :rd 13 :rb #x5A)
           (uldc :urd 11 :bank 0 :offset 8 :type 4 :pred 1)
           (iadd3-ur :rd 25 :ra 1 :ub 10 :rc 255)
           (mov-ur :rd 26 :ub 11)
           (iadd3-ur :rd 27 :ra 26 :ub 12 :rc 255)
           (iadd3-ur :rd 28 :ra 27 :ub 13 :rc 255)
           (exit)))
   (cons "flt"
         '((i2f-rr :rd 20 :rb 1 :f84w2 2 :f75w2 2 :f78w2 0 :b74 1)
           (i2f-rr :rd 21 :rb 2 :f84w2 2 :f75w2 2 :f78w2 0)
           (fadd-rr :rd 22 :ra 20 :rb 21)
           (fmul-rr :rd 23 :ra 20 :rb 21)
           (fadd-ri :rd 24 :ra 22 :rb 255 :imm #x3F800000)
           (fadd-cr :rd 25 :ra 22 :cbuf-bank 0 :cbuf-offset 12 :rc 255)
           (fmnmx-rr :rd 26 :ra 20 :rb 21)
           (fset-rr :rd 27 :ra 20 :rb 21 :f76w4 1)
           (fsetp-rr :ra 20 :rb 21 :cmp 1 :pred-d 3 :pred-dn 4)
           (mov-ir :rd 30 :imm #x3C008400)
           (mov-ir :rd 31 :imm #x38000400)
           (hsetp2-rr :ra 30 :rb 31 :f76w4 1 :f69w2 0 :f87w3 7 :b90 0 :pred-d 5 :pred-dn 6)
           (fsel-rr :rd 28 :ra 20 :rb 21 :f87w3 3)
           (frnd-rr :rd 29 :rb 24 :f84w2 2 :f75w2 2 :f78w2 3)
           (mov-ir :rd 32 :imm #x437F0000)
           (mov-ir :rd 33 :imm #xC0A00000)
           (mov-ir :rd 34 :imm #x0000CAFE)
           (f2ip :rd 35 :ra 32 :f32w8 33 :f64w8 34 :f72w8 #x04)
           (f2ip :rd 36 :ra 33 :f32w8 32 :f64w8 34 :f72w8 #x14)
           (f2ip :rd 37 :ra 33 :f32w8 32 :f64w8 34 :f72w8 #x1C)
           (psetp :pred-d 1 :pred-dn 2 :pred-a 3 :pred-b 4 :pred-c 7 :bop-ab 1 :bop 0)
           (p2r-ir :rd 38 :ra 255 :imm #x7F :byte-sel 0)
           (bmov-r :rd 255)
           (bmov-bi :ra 3)
           (bmov-bl :rd 7)
           (exit)))
   (cons "fp64"
         '((i2f-rr :rd 20 :rb 1 :f84w2 2 :f75w2 2 :f78w2 0 :b74 1)
           (i2f-rr :rd 21 :rb 2 :f84w2 2 :f75w2 2 :f78w2 0 :b74 1)
           (f2f64-rr :rd 22 :rb 20 :f75w2 3 :f84w2 2 :f78w2 0 :b80 0)
           (f2f64-rr :rd 24 :rb 21 :f75w2 3 :f84w2 2 :f78w2 0 :b80 0)
           (dadd-rr :rd 26 :ra 22 :rc 24 :a-neg 1)
           (dmul-rr :rd 28 :ra 26 :rb 24 :b-abs 1)
           (f2f64-rr :rd 30 :rb 28 :f75w2 2 :f84w2 3 :f78w2 0 :b80 0)
           (exit)))
   (cons "w6-i64-sr"
         '((umov-ir :rd 2 :imm #x4F800001)
           (s2r :rd 14 :sr 255)
           (s2ur :urd 3 :sr 255)
           (i2f-rr :rd 15 :rb 1 :f84w2 2 :f75w2 2 :f78w2 0 :b74 1)
           (fadd-rr :rd 16 :ra 15 :rb 255)
           (f2i64-rr :rd 18 :rb 16 :f75w2 3 :f84w2 2 :f78w2 3 :b72 0)
           (f2i64-ir :rd 20 :imm #x4F800001 :f75w2 3 :f84w2 2 :f78w2 0 :b72 0)
           (f2i64-cr :rd 22 :cbuf-bank 0 :cbuf-offset 12 :f75w2 3 :f84w2 2 :f78w2 0 :b72 0)
           (f2i64-ur :rd 24 :ub 2 :f75w2 3 :f84w2 2 :f78w2 2 :b72 0)
           (i2f64-rr :rd 26 :rb 18 :f75w2 2 :f84w2 3 :f78w2 0 :b74 0)
           (i2f64-rr :rd 27 :rb 20 :f75w2 2 :f84w2 3 :f78w2 2 :b74 0)
           (i2f64-rr :rd 28 :rb 22 :f75w2 2 :f84w2 3 :f78w2 3 :b74 0)
           (exit)))
   (cons "flow"
         '((mov-ir :rd 10 :imm 0)
           (lop3-ri :rd 11 :ra 1 :rb 255 :imm 7 :lut #xA0)
           (isetp-rr :ra 11 :rb 255 :cmp 4 :pred-d 0)
           loop
           (bra :pred 0 :pred-not 1 :target (:to done))
           (iadd3-ri :rd 10 :ra 10 :rb 11 :imm 0)
           (iadd3-ri :rd 11 :ra 11 :rb 255 :imm #xFFFFFFFF)
           (isetp-rr :ra 11 :rb 255 :cmp 4 :pred-d 0)
           (bra :target (:to loop))
           done
           (nop)
           (depbar)
           (exit)))
   (cons "cond-exit"
         '((isetp-rr :ra 1 :rb 2 :cmp 1 :signed 1 :pred-d 0)
           (mov-ir :rd 10 :imm 111)
           (exit :cond 0)
           (mov-ir :rd 10 :imm 222)
           (exit)))
   (cons "bar"
         '((iadd3-rr :rd 10 :ra 1 :rb 2 :rc 255 :p 0)
           (bar :mode 0 :bar-hi 0 :bar-lo 0)
           (membar)
           (iadd3-rr :rd 11 :ra 10 :rb 2 :rc 255 :p 0)
           (exit)))))

(defun x86lk-programs ()
  (list
   (cons "kill-mid"
         '((isetp-rr :ra 1 :rb 2 :cmp 1 :signed 1 :pred-d 0)
           (kill :pred 0)
           (mov-ir :rd 10 :imm 77)
           (exit :cond 0)
           (mov-ir :rd 10 :imm 88)
           (exit)))))

(defun x86la-programs ()
  (list
   (cons "mufu"
         '((mov-ir :rd 20 :imm #x3F800000)
           (mufu-rr :rd 21 :rb 20 :f74w6 4)   ; RCP(1.0)
           (mufu-rr :rd 22 :rb 20 :f74w6 3)   ; LG2(1.0)
           (mufu-rr :rd 23 :rb 20 :f74w6 2)   ; EX2(1.0)
           (mufu-rr :rd 24 :rb 20 :f74w6 8)   ; SQRT(1.0)
           (exit)))
   (cons "fp16"
         '((lop3-ri :rd 16 :ra 1 :rb 255 :imm #x7F :lut #xC0)
           (lop3-ri :rd 17 :ra 2 :rb 255 :imm #x7F :lut #xC0)
           (i2f-rr :rd 20 :rb 16 :f84w2 2 :f75w2 2 :f78w2 0 :b74 1)
           (i2f-rr :rd 21 :rb 17 :f84w2 2 :f75w2 2 :f78w2 0)
           (mov-ir :rd 18 :imm #x40400000)
           (mov-ir :rd 19 :imm #xC0A00000)
           (f2fp-rr :rd 22 :ra 20 :rb 21 :b78 0 :b76 0)
           (f2fp-rr :rd 23 :ra 20 :rb 21 :b78 0 :b76 0 :a-abs 1)
           (f2fp-rr :rd 24 :ra 18 :rb 19 :b78 0 :b76 0 :b-neg 1)
           (f2fp-rr :rd 25 :ra 18 :rb 19 :rc 24 :b78 1 :b72 0)
           (f2fp-rr :rd 26 :ra 18 :rb 19 :rc 24 :b78 1 :b72 1)
           (hmul2-rr :rd 27 :ra 22 :rb 24 :f74w2 0 :f60w2 0 :b77 0)
           (hmul2-rr :rd 28 :ra 22 :rb 24 :f74w2 2 :f60w2 3 :b77 1)
           (hmnmx2-rr :rd 29 :ra 22 :rb 24 :f87w3 7 :b90 0 :f74w2 0 :f60w2 0)
           (hmnmx2-rr :rd 30 :ra 22 :rb 24 :f87w3 7 :b90 1 :f74w2 2 :f60w2 3)
           (f2f-ir :rd 31 :imm #x40400000 :f75w2 1 :f84w2 2)
           (hadd2-rr :rd 32 :ra 22 :rb 24 :f74w2 0 :f60w2 0 :b77 0)
           (hadd2-rr :rd 33 :ra 22 :rb 24 :f74w2 2 :f60w2 3 :b77 1 :b78 1)
           (hfma2-mma-rr :rd 34 :ra 255 :rb 255 :rc 24 :a-neg 1 :f73w19 4)
           (hfma2-mma-ri :rd 35 :ra 255 :rb 255 :imm #x40003C00 :a-neg 1)
           (umov-ir :rd 2 :imm #x3C003800)
           (mov-ir :rd 36 :imm #x0C010C01)
           (mov-ir :rd 37 :imm #x08000800)
           (mov-ir :rd 38 :imm #x04000400)
           (hfma2-rr :rd 39 :ra 22 :rb 24 :rc 36 :f74w2 0 :f60w2 0 :f81w2 0)
           (hfma2-rr :rd 40 :ra 36 :rb 37 :rc 38 :f74w2 0 :f60w2 0 :f81w2 0)
           (hfma2-rr :rd 41 :ra 22 :rb 24 :rc 36 :f74w2 2 :f60w2 3 :f81w2 2 :b77 1)
           (hfma2-rr :rd 42 :ra 22 :rb 24 :rc 36 :f74w2 0 :f60w2 0 :f81w2 0 :b79 1)
           (hfma2-rr :rd 43 :ra 22 :rb 24 :rc 36 :f74w2 0 :f60w2 0 :f81w2 0 :b86 1)
           (hfma2-ur :rd 44 :ra 22 :ub 2 :rc 36 :f74w2 0 :f60w2 0 :f81w2 0)
           (hfma2-ru :rd 45 :ra 22 :rb 24 :uc 2 :f74w2 0 :f60w2 0 :f81w2 0)
           (exit)))))

(defun x86lf-programs ()
  (list
   (cons "ffma"
         '((i2f-rr :rd 20 :rb 1 :f84w2 2 :f75w2 2 :f78w2 0 :b74 1)
           (i2f-rr :rd 21 :rb 2 :f84w2 2 :f75w2 2 :f78w2 0 :b74 1)
           (i2f-rr :rd 22 :rb 3 :f84w2 2 :f75w2 2 :f78w2 0 :b74 1)
           (ffma-rr :rd 23 :ra 20 :rb 21 :rc 22)
           (ffma-ri :rd 24 :ra 20 :rb 21 :imm #x40000000)
           (exit)))))

(defun x86l-ldc-programs ()
  (list
   (cons "ldc-dyn"
         '((lop3-ri :rd 1 :ra 1 :rb 255 :imm #x7FFC :lut #xA0)
           (ldc :rd 20 :ra 1 :f54w5 3 :f38w16 16 :f73w3 4)
           (ldc :rd 21 :ra 1 :f54w5 17 :f38w16 #xFFFC :f73w3 4)
           (umov-ir :rd 5 :imm 16)
           (uldc-idx :urd 12 :ua 5 :bank 3 :offset 8 :type 4)
           (mov-ur :rd 22 :ub 12)
           (exit)))))

(defun x86l-io-setup (x stage)
  (declare (type sm86io-xl x) (type u32 stage))
  (let ((f (sm86io-iface x)))
    (shade-iface-reset f (if (= stage 0) (gfx-code shade-stage vertex) (gfx-code shade-stage fragment)))
    (dotimes (i 256) (setf (aref (sm86io-in-map x) i) 0 (aref (sm86io-in-scale x) i) 0))
    (dotimes (i 128) (setf (aref (sm86io-out-word x) i) 0 (aref (sm86io-out-reg x) i) 0))
    (setf (sm86io-stage x) (sif-stage f) (sm86io-parts x) 1)
    (if (= stage 0)
        (progn
          (setf (aref (sif-in-kind f) 0) (gfx-code shade-slot attribute) (aref (sif-in-index f) 0) 0)
          (dotimes (k 4) (setf (aref (sm86io-in-map x) (+ 32 k)) (+ 1 k)))
          (setf (aref (sif-out-kind f) 0) (gfx-code shade-slot position)
                (aref (sif-out-kind f) 1) (gfx-code shade-slot varying) (aref (sif-out-index f) 1) 0)
          (dotimes (k 4)
            (setf (aref (sm86io-out-word x) k) (+ 29 k)
                  (aref (sm86io-out-word x) (+ 4 k)) (+ 33 k))))
        (progn
          (setf (aref (sif-in-kind f) 0) (gfx-code shade-slot position)
                (aref (sif-in-kind f) 1) (gfx-code shade-slot varying) (aref (sif-in-index f) 1) 0
                (aref (sif-in-interp f) 1) (gfx-code shade-interp smooth))
          (dotimes (k 4)
            (setf (aref (sm86io-in-map x) (+ 28 k)) (+ 1 k)
                  (aref (sm86io-in-map x) (+ 32 k)) (+ 5 k)))
          (setf (aref (sif-out-kind f) 0) (gfx-code shade-slot color) (aref (sif-out-index f) 0) 0)
          (dotimes (k 4) (setf (aref (sm86io-out-reg x) k) (+ 1 k)))))))

(defun x86l-io-programs ()
  (list
   (list "vs-stage" 0
         '((ald :rd 4 :ra 255 :vtx 255 :addr #x80 :size 3)
           (ast :ra 255 :data 4 :vtx 255 :addr #x70 :size 3)
           (ast :ra 255 :data 4 :vtx 255 :addr #x80 :size 3)
           (exit)))
   (list "fs-stage" 1
         '((ipa :rd 0 :ra 0 :roff 255 :attr #x20)
           (ipa :rd 1 :ra 0 :roff 255 :attr #x21)
           (ipa :rd 2 :ra 0 :roff 255 :attr #x22)
           (mov-ir :rd 3 :imm #x3F800000)
           (exit)))
   (list "fs-ipau" 1
         '((ipa-u :rd 0 :ua 63 :attr #x20 :uidx 1 :roff 255 :pred-d 7)
           (ipa-u :rd 1 :ua 63 :attr #x21 :uidx 1 :roff 255 :pred-d 7)
           (ipa-u :rd 2 :ua 63 :attr #x22 :uidx 1 :roff 255 :pred-d 7)
           (mov-ir :rd 3 :imm #x3F800000)
           (exit)))))

(defun x86l-tex-programs ()
  (list
   (list "io-txq" 1
         '((txq :rd 0 :ra 255 :rd2 2 :query 0 :mask 15 :handle 4)
           (exit)))
   (list "io-tex" 1
         '((ipa :rd 4 :ra 0 :roff 255 :attr #x20)
           (ipa :rd 5 :ra 0 :roff 255 :attr #x21)
           (tex :rd 0 :ra 4 :rb 5 :rd2 2 :mask 15 :dim 1 :lod 0 :f16 0 :dc 0 :aoffi 0 :scr 0 :handle 0)
           (exit)))
   (list "io-tld" 1
         '((mov-ir :rd 6 :imm 1)
           (mov-ir :rd 7 :imm 2)
           (tld :rd 0 :ra 6 :rb 7 :rd2 2 :mask 15 :dim 1 :lod 1 :f16 0 :ms 0 :aoffi 0 :scr 0 :handle 4)
           (exit)))
   (list "io-tld4" 1
         '((ipa :rd 4 :ra 0 :roff 255 :attr #x20)
           (ipa :rd 5 :ra 0 :roff 255 :attr #x21)
           (tld4 :rd 0 :ra 4 :rb 5 :rd2 2 :mask 15 :dim 1 :comp 1 :f16 0 :dc 0 :aoffi 0 :scr 0 :handle 0)
           (exit)))))
