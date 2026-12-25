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

(define-spv-translator sm86xl :isa isa.nvsass::sm86 :hosts (:spv-float-flush :spv-float)
  :combine isa.nvsass:*sm86-modifier-sets*
  :decode isa.nvsass::sm86-decode :guard isa.nvsass::sm86-guard
  :arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::bra isa.nvsass::kill
          isa.nvsass::nop isa.nvsass::depbar isa.nvsass::bssy isa.nvsass::bsync isa.nvsass::break isa.nvsass::errbar
          isa.nvsass::bmov-r isa.nvsass::bmov-bi isa.nvsass::bmov-bl
          isa.nvsass::mov-rr isa.nvsass::mov-ir isa.nvsass::mov-cr isa.nvsass::mov-ur
          isa.nvsass::umov-ir isa.nvsass::umov-ur
          isa.nvsass::iadd3-rr isa.nvsass::iadd3-ri isa.nvsass::iadd3-ir isa.nvsass::iadd3-cr isa.nvsass::iadd3-ur isa.nvsass::iadd3-ru
          isa.nvsass::uiadd3-rr isa.nvsass::uiadd3-ri isa.nvsass::uiadd3-ir
          isa.nvsass::imad-rr isa.nvsass::imad-ri isa.nvsass::imad-ir isa.nvsass::imad-ur
          isa.nvsass::uimad-rr isa.nvsass::uimad-ri
          isa.nvsass::imad-wide-rr isa.nvsass::imad-wide-ur isa.nvsass::uimad-wide-rr
          isa.nvsass::imad-hi-rr isa.nvsass::imad-hi-ir isa.nvsass::imad-hi-ur
          isa.nvsass::imnmx-rr isa.nvsass::imnmx-ir isa.nvsass::uimnmx-rr
          isa.nvsass::sel-rr isa.nvsass::sel-ir isa.nvsass::sel-ur isa.nvsass::usel-rr isa.nvsass::usel-ri isa.nvsass::usel-ir
          isa.nvsass::flo-rr isa.nvsass::flo-ur isa.nvsass::uflo-rr isa.nvsass::popc-rr isa.nvsass::upopc-rr
          isa.nvsass::brev-rr isa.nvsass::ubrev-rr isa.nvsass::ubrev-ri isa.nvsass::iabs-rr
          isa.nvsass::sgxt-rr isa.nvsass::sgxt-ir isa.nvsass::sgxt-ur isa.nvsass::usgxt-rr
          isa.nvsass::lea-rr isa.nvsass::lea-ri isa.nvsass::lea-ir isa.nvsass::ulea-rr isa.nvsass::ulea-ri
          isa.nvsass::lop3-rr isa.nvsass::lop3-ri isa.nvsass::lop3-ir isa.nvsass::ulop3-rr isa.nvsass::ulop3-ri
          isa.nvsass::shf-rr isa.nvsass::shf-ri isa.nvsass::shf-ir isa.nvsass::ushf-rr isa.nvsass::ushf-ri
          isa.nvsass::prmt-rr isa.nvsass::prmt-ir isa.nvsass::prmt-ur isa.nvsass::uprmt-rr
          isa.nvsass::isetp-rr isa.nvsass::isetp-ir isa.nvsass::uisetp-rr
          isa.nvsass::plop3 isa.nvsass::uplop3 isa.nvsass::psetp isa.nvsass::p2r-ir isa.nvsass::r2p-ir isa.nvsass::cs2r
          isa.nvsass::s2r isa.nvsass::s2ur
          isa.nvsass::uldc
          isa.nvsass::fadd-rr isa.nvsass::fadd-ri isa.nvsass::fadd-ir isa.nvsass::fadd-cr isa.nvsass::fadd-ur isa.nvsass::fadd-ru
          isa.nvsass::fmul-rr isa.nvsass::fmul-ir isa.nvsass::fmul-cr isa.nvsass::fmul-ur
          isa.nvsass::fmnmx-rr isa.nvsass::fmnmx-ir
          isa.nvsass::fset-rr isa.nvsass::fset-ir
          isa.nvsass::fsetp-rr isa.nvsass::fsetp-ir
          isa.nvsass::hsetp2-rr
          isa.nvsass::fsel-rr isa.nvsass::fsel-ir
          isa.nvsass::f2i-rr isa.nvsass::f2ip isa.nvsass::i2f-rr isa.nvsass::i2fp-rr isa.nvsass::i2fp-ur isa.nvsass::frnd-rr isa.nvsass::frnd-ir
          isa.nvsass::dadd-rr isa.nvsass::dmul-rr isa.nvsass::f2f64-rr
          isa.nvsass::f2i64-rr isa.nvsass::f2i64-ir isa.nvsass::f2i64-cr isa.nvsass::f2i64-ur
          isa.nvsass::i2f64-rr
          isa.nvsass::bar isa.nvsass::membar isa.nvsass::ldg isa.nvsass::ldg-nou))

(define-spv-translator sm86xla :isa isa.nvsass::sm86 :hosts (:spv-float-any)
  :combine ((isa.nvsass::b78 isa.nvsass::b77))
  :decode isa.nvsass::sm86-decode :guard isa.nvsass::sm86-guard
  :arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::mov-ir isa.nvsass::umov-ir isa.nvsass::lop3-ri isa.nvsass::i2f-rr isa.nvsass::fadd-rr isa.nvsass::mufu-rr isa.nvsass::ffma-rr
          isa.nvsass::f2f-ir isa.nvsass::f2fp-rr
          isa.nvsass::hadd2-rr isa.nvsass::hmul2-rr isa.nvsass::hmnmx2-rr
          isa.nvsass::hfma2-mma-rr isa.nvsass::hfma2-mma-ri
          isa.nvsass::hfma2-rr isa.nvsass::hfma2-ur isa.nvsass::hfma2-ru))

(define-spv-translator sm86xlf :isa isa.nvsass::sm86 :hosts (:spv-float-flush-fma :spv-float-fma)
  :device-modes (:nan-preserve :denorm-preserve :denorm-flush :fma :fma64)
  :decode isa.nvsass::sm86-decode :guard isa.nvsass::sm86-guard
  :arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::mov-ir isa.nvsass::i2f-rr isa.nvsass::ffma-rr isa.nvsass::ffma-ri isa.nvsass::ffma-cr isa.nvsass::ffma-ir))

(define-spv-translator sm86io :isa isa.nvsass::sm86 :hosts (:spv-float-flush :spv-float)
  :decode isa.nvsass::sm86-decode :guard isa.nvsass::sm86-guard
  :io (:in isa.nvsass::ain :out isa.nvsass::aout)
  :arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
  :names (isa.nvsass::exit isa.nvsass::mov-ir isa.nvsass::mov-ur isa.nvsass::umov-ir
          isa.nvsass::fadd-rr isa.nvsass::fadd-cr isa.nvsass::fmul-rr
          isa.nvsass::lop3-ri isa.nvsass::ldc isa.nvsass::uldc isa.nvsass::uldc-idx
          isa.nvsass::ald isa.nvsass::ast isa.nvsass::ipa isa.nvsass::ipa-u))

(define-spv-translator sm86tex :isa isa.nvsass::sm86 :hosts (:spv-float)
  :decode isa.nvsass::sm86-decode :guard isa.nvsass::sm86-guard
  :io (:in isa.nvsass::ain :out isa.nvsass::aout)
  :arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
  :names (isa.nvsass::exit isa.nvsass::mov-ir isa.nvsass::ipa
          isa.nvsass::txq isa.nvsass::txq-b isa.nvsass::txq-u
          isa.nvsass::tex isa.nvsass::tex-u isa.nvsass::tld isa.nvsass::tld-u isa.nvsass::tld4 isa.nvsass::tld4-u))

(defun x86l-program (items)
  "assemble ITEMS into a list of 128-bit instruction words starting at byte address 0"
  (coerce (isa.nvsass::sm86-program
           (mapcar (lambda (it)
                     (if (symbolp it) it (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))))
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
           (bra :pred 0 :pred-not 1 :offset (:to done))
           (iadd3-ri :rd 10 :ra 10 :rb 11 :imm 0)
           (iadd3-ri :rd 11 :ra 11 :rb 255 :imm #xFFFFFFFF)
           (isetp-rr :ra 11 :rb 255 :cmp 4 :pred-d 0)
           (bra :offset (:to loop))
           done
           (nop)
           (depbar)
           (exit)))
   (cons "cond-exit"
         '((isetp-rr :ra 1 :rb 2 :cmp 1 :signed 1 :pred-d 0)
           (mov-ir :rd 10 :imm 111)
           (exit :pp 0)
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
           (exit :pp 0)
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
