;;;; sm53xl.lisp - SM53's straight-line run-time translator onto SPIR-V, made for the tests (lower_sm53spv, isel_sm53spv_*).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFINE-SPV-TRANSLATOR (src/isel/spvxl.lisp) on SM53 and the scalar
;;;; SPIR-V tiles, with the integer instructions that step 9c's programs
;;;; use, the float ones of step 9e's and EXIT. The ISA gives the rest: its
;;;; decoder (DEFINE-DECODER), its guard (SM53-GUARD: PT, or a predicate of
;;;; PR), its scheduling words (SM53-SCHED-P), its constant buffers
;;;; (*SM53-CB*, 32 banks of 16384 words). Step 9f makes the build's own
;;;; translator from all the instructions; these are smaller, so that a test
;;;; builds them in seconds.
;;;;
;;;; SM53IO (step 9f) reads and writes a stage's interface: the attribute
;;;; spaces AIN and AOUT as files (:io), each word mapped onto a slot of
;;;; the stage's SHADE-IFACE by XL-IO-SETUP as the SPH would map it
;;;; (src/dev/gpu/nvgpu/sph.lisp MX-SPH-IFACE), the constant banks through the
;;;; storage table of the draw (:storage 2, 18 banks as a stage's). LDC
;;;; reads a bank at an index read at run time through the array's tile
;;;; (gpuxl.lisp). Its programs (XL-IO-PROGRAMS):
;;;; a vertex stage, a fragment stage with perspective IPA and its colour
;;;; from registers, a dual vertex program (VertexA, then VertexB, two
;;;; parts), and a read of a word that the interface does not map. Step
;;;; 9g's texture programs sample, fetch and gather by the handle words
;;;; TH (:io :handles): each handle word is a texture unit of the module.
;;;;
;;;; Three translators, whatever the build's mode: SM53XL under mle's float
;;;; policy (:exact), which tries DenormFlushToZero first, then
;;;; DenormPreserve (step 9's G9); SM53XLA under hle's (:any-nan), for MUFU
;;;; and FFMA, which :exact refuses with no OpFmaKHR; SM53XLF on the fused
;;;; hosts (:exact with OpFmaKHR, [SPVFMA]), for a device that has
;;;; shaderFmaFloat32. SM53XL also takes KIL (XLK-PROGRAMS): its KILLED
;;;; register (:role :discard) is a slot of the harness, and a fragment
;;;; stage discards at the end.

(in-package :isel)

(define-spv-translator sm53xl :isa isa.nvsass::sm53 :hosts (:spv-float-flush :spv-float)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p :combine isa.nvsass::*sm53-modifier-sets*
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit
          isa.nvsass::mov-r isa.nvsass::mov-c isa.nvsass::mov-i isa.nvsass::mov32i
          isa.nvsass::iadd-r isa.nvsass::iadd-c isa.nvsass::iadd-i isa.nvsass::iadd32i isa.nvsass::iadd3-r
          isa.nvsass::lop-r isa.nvsass::lop-c isa.nvsass::lop32i
          isa.nvsass::sel-r isa.nvsass::sel-c
          isa.nvsass::isetp-r isa.nvsass::isetp-c isa.nvsass::isetp-i isa.nvsass::iset-r isa.nvsass::iset-i isa.nvsass::imnmx-r
          isa.nvsass::shl-i isa.nvsass::shr-i isa.nvsass::shl-r
          isa.nvsass::iscadd-r isa.nvsass::iscadd-c isa.nvsass::iscadd32i isa.nvsass::popc-r
          isa.nvsass::imul-r isa.nvsass::imad-r isa.nvsass::xmad-r isa.nvsass::lea-lr isa.nvsass::shf-lr
          isa.nvsass::icmp-r isa.nvsass::i2i-r
          isa.nvsass::pset isa.nvsass::psetp isa.nvsass::r2p-i
          isa.nvsass::bra isa.nvsass::brx isa.nvsass::jmp isa.nvsass::ssy isa.nvsass::sync isa.nvsass::pbk isa.nvsass::brk
          isa.nvsass::pcnt isa.nvsass::cont isa.nvsass::cal isa.nvsass::ret isa.nvsass::pret isa.nvsass::pexit isa.nvsass::kil
          isa.nvsass::fadd-r isa.nvsass::fadd-c isa.nvsass::fmul-r isa.nvsass::ffma-r isa.nvsass::fmnmx-r
          isa.nvsass::fsetp-r isa.nvsass::fset-r isa.nvsass::fcmp-r isa.nvsass::rro-r isa.nvsass::fchk-r isa.nvsass::mufu
          isa.nvsass::f2f-r isa.nvsass::f2f-c isa.nvsass::f2i-r isa.nvsass::f2i-c
          isa.nvsass::nop isa.nvsass::depbar isa.nvsass::sam isa.nvsass::ram))

(define-spv-translator sm53xla :isa isa.nvsass::sm53 :hosts (:spv-float-any)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p :combine isa.nvsass::*sm53-modifier-sets*
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::mov32i isa.nvsass::fadd-r isa.nvsass::mufu isa.nvsass::ffma-r))

(define-spv-translator sm53xlf :isa isa.nvsass::sm53 :hosts (:spv-float-flush-fma :spv-float-fma)
  :device-modes (:nan-preserve :denorm-preserve :denorm-flush :fma :fma64)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p :combine isa.nvsass::*sm53-modifier-sets*
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::mov32i isa.nvsass::ffma-r isa.nvsass::ffma-cr isa.nvsass::ffma-i))

(define-spv-translator sm53io :isa isa.nvsass::sm53 :hosts (:spv-float-flush :spv-float)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p :combine isa.nvsass::*sm53-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th :sv isa.nvsass::sv)
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
  :names (isa.nvsass::exit isa.nvsass::mov32i isa.nvsass::mov-c isa.nvsass::fadd-r isa.nvsass::fadd-c isa.nvsass::fmul-r
          isa.nvsass::lop32i isa.nvsass::ldc
          isa.nvsass::s2r isa.nvsass::shl-i isa.nvsass::sts isa.nvsass::lds isa.nvsass::bar isa.nvsass::stg
          isa.nvsass::ald isa.nvsass::ast isa.nvsass::ipa
          isa.nvsass::texs isa.nvsass::tlds isa.nvsass::tld4s isa.nvsass::tex isa.nvsass::tld))

(defun xl-io-setup (x stage)
  "SM53IO's interface for STAGE (0 vertex, 1 fragment), as an SPH that names these words maps it: the vertex
   stage reads attribute 0 (words 0x80-0x8c) and writes the position (0x70-0x7c) and varying 0 (0x80-0x8c); the
   fragment stage reads the fragment's coordinates (0x70-0x7c) and varying 0, perspective (times the word at
   0x7c), and writes colour target 0 from R0-R3"
  (declare (type sm53io-xl x) (type u32 stage))
  (let ((f (sm53io-iface x)))
    (shade-iface-reset f (if (= stage 0) (gfx-code shade-stage vertex) (gfx-code shade-stage fragment)))
    (dotimes (i 256) (setf (aref (sm53io-in-map x) i) 0 (aref (sm53io-in-scale x) i) 0))
    (dotimes (i 128) (setf (aref (sm53io-out-word x) i) 0 (aref (sm53io-out-reg x) i) 0))
    (setf (sm53io-stage x) (sif-stage f) (sm53io-parts x) 1)
    (if (= stage 0)
        (progn
          (shade-iface-input f 0 (gfx-code shade-slot attribute) 0 0)
          (shade-iface-output f 0 (gfx-code shade-slot position) 0)
          (shade-iface-output f 1 (gfx-code shade-slot varying) 0)
          (dotimes (c 4)
            (setf (aref (sm53io-in-map x) (+ 32 c)) (+ 1 c)
                  (aref (sm53io-out-word x) c) (+ 1 28 c)
                  (aref (sm53io-out-word x) (+ 4 c)) (+ 1 32 c))))
        (progn
          (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
          (shade-iface-input f 1 (gfx-code shade-slot varying) 0 (gfx-code shade-interp smooth))
          (shade-iface-output f 0 (gfx-code shade-slot color) 0)
          (dotimes (c 4)
            (setf (aref (sm53io-in-map x) (+ 28 c)) (+ 1 c)
                  (aref (sm53io-in-map x) (+ 32 c)) (+ 1 4 c)
                  (aref (sm53io-in-scale x) (+ 32 c)) (+ 1 31)
                  (aref (sm53io-out-reg x) c) (+ 1 c))))))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; SM53IO's programs: (name stage part-a-items part-b-items); part B nil for one part
  (defun xl-io-programs ()
    (list
     ;; attribute 0 to the position; a constant bank's word plus its x, and its y, to varying 0
     (list "io-vertex" 0
           '((ald :rd 0 :ra 255 :offset #x80 :size 3 :rc 255)
             (ast :rd 0 :ra 255 :offset #x70 :size 3 :rc 255)
             (fadd-c :rd 4 :ra 0 :cbuf-bank 0 :cbuf-offset 8)
             (mov-c :rd 5 :cbuf-bank 1 :cbuf-offset 0 :mask 15)
             (ast :rd 4 :ra 255 :offset #x80 :size 1 :rc 255)
             (exit))
           nil)
     ;; w (the word at 0x7c, 1/w), varying 0 times it (IPA's multiply: x, its perspective correction), y passed;
     ;; R0-R3 the colour
     (list "io-fragment" 1
           '((ipa :rd 4 :ra 255 :attr #x7c :mode 0 :pred-d 7)
             (ipa :rd 0 :ra 255 :attr #x80 :mode 1 :rb 4 :pred-d 7)
             (ipa :rd 1 :ra 255 :attr #x84 :mode 0 :pred-d 7)
             (mov32i :rd 2 :imm32 0)
             (mov32i :rd 3 :imm32 #x3F800000)
             (exit))
           nil)
     ;; VertexA writes the position, VertexB varying 0 (ScarletNX's lesson: A the position, B the varyings)
     (list "io-dual" 0
           '((ald :rd 0 :ra 255 :offset #x80 :size 3 :rc 255)
             (ast :rd 0 :ra 255 :offset #x70 :size 3 :rc 255)
             (exit))
           '((mov32i :rd 8 :imm32 #x3F000000)
             (ast :rd 8 :ra 255 :offset #x80 :size 0 :rc 255)
             (exit)))
     ;; varying 0's x and y (passed) as a 2D sample's coordinates (TEXS 2D, handle word 2), RGBA to R0-R3
     (list "io-texs" 1
           '((ipa :rd 4 :ra 255 :attr #x80 :mode 0 :pred-d 7)
             (ipa :rd 5 :ra 255 :attr #x84 :mode 0 :pred-d 7)
             (texs :rd 0 :ra 4 :rb 5 :rd2 2 :offset 2 :swz 4 :ttype 1 :fp32 1)
             (exit))
           nil)
     ;; TEX 2D with its mask (all four), two units: handle words 0 and 1 (R0-R3 the second, its sum with the
     ;; first's x in R0)
     (list "io-tex" 1
           '((ipa :rd 4 :ra 255 :attr #x80 :mode 0 :pred-d 7)
             (ipa :rd 5 :ra 255 :attr #x84 :mode 0 :pred-d 7)
             (tex :rd 8 :ra 4 :rb 255 :offset 0 :ttype 1 :mask 15)
             (tex :rd 0 :ra 4 :rb 255 :offset 1 :ttype 1 :mask 15)
             (fadd-r :rd 0 :ra 0 :rb 8)
             (exit))
           nil)
     ;; a 2D fetch of texel (1, 2) at level 0 (TLDS 2D.LZ) and a gather of component 1 (TLD4S), as words
     (list "io-tlds" 1
           '((mov32i :rd 6 :imm32 1)
             (mov32i :rd 7 :imm32 2)
             (tlds :rd 0 :ra 6 :rb 7 :rd2 2 :offset 0 :swz 4 :ttype 2 :fp32 1)
             (exit))
           nil)
     (list "io-tld4s" 1
           '((ipa :rd 4 :ra 255 :attr #x80 :mode 0 :pred-d 7)
             (ipa :rd 5 :ra 255 :attr #x84 :mode 0 :pred-d 7)
             (tld4s :rd 0 :ra 4 :rb 5 :rd2 2 :offset 0 :comp 1)
             (exit))
           nil)
     ;; LDC from a register (the attribute's bits): a word of bank 3 at R1 + 16, and with DYN a bank and a word
     ;; both from R0 (bank 0 plus R0's high half, which can pass the 18 banks), to varying 0's x and y
     (list "io-ldc" 0
           '((ald :rd 0 :ra 255 :offset #x80 :size 0 :rc 255)
             (lop32i :rd 1 :ra 0 :imm32 #xFFFC :op 0)
             (ldc :rd 4 :ra 1 :bank 3 :offset 16 :size 4)
             (ldc :rd 5 :ra 0 :bank 0 :offset 0 :size 4 :dyn 1)
             (ast :rd 4 :ra 255 :offset #x80 :size 1 :rc 255)
             (exit))
           nil)
     ;; the vertex's number (0x2fc): no slot of the interface
     (list "io-unmapped" 0
           '((ald :rd 0 :ra 255 :offset #x2FC :size 0 :rc 255)
             (ast :rd 0 :ra 255 :offset #x70 :size 0 :rc 255)
             (exit))
           nil)))

  (defun xl-asm (name &rest fields)
    "the word of SM53 instruction NAME (a symbol of any package) with FIELDS (SM53-ASSEMBLE)"
    (apply #'isa.nvsass::sm53-assemble (intern (symbol-name name) :isa.nvsass) fields))

  (defun xl-program (items)
    "ITEMS ((name field value ...) or a label ...) laid out from word 0, a scheduling word before
     each three (SM53-PROGRAM; a field (:to label) is the label's target) -> the words"
    (coerce (isa.nvsass::sm53-program (mapcar (lambda (it)
                                              (if (symbolp it) it (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))))
                                            items))
            'list))

  ;; the programs of the tests: straight-line integer code, its predicates and the constant banks
  (defun xl-programs ()
    (list
     ;; the adds, the logic, the moves, the shifts, the multiplies, LEA, ICMP, IMNMX, a write of RZ
     (cons "alu"
           '((mov32i :rd 3 :imm32 #x12345678)
             (iadd-r :rd 4 :ra 1 :rb 2)
             (iadd32i :rd 5 :ra 4 :imm32 #xFFFFFF00)
             (iadd-r :rd 6 :ra 1 :rb 2 :avg 1)
             (iadd3-r :rd 7 :ra 1 :rb 2 :rc 3)
             (lop-r :rd 8 :ra 1 :rb 2 :op 1 :inv-b 1 :pred-d 7)
             (lop32i :rd 9 :ra 2 :imm32 #x00FF00FF :op 0)
             (lop-r :rd 10 :ra 1 :rb 4 :op 2 :pred-d 7)
             (mov-r :rd 11 :rb 10 :mask 15)
             (shl-i :rd 12 :ra 1 :imm 7 :w 1)
             (shr-i :rd 13 :ra 2 :imm 3 :w 1)
             (shr-i :rd 14 :ra 2 :imm 29 :w 0)
             (shr-i :rd 15 :ra 2 :imm 31 :w 0 :signed 1)
             (shr-i :rd 16 :ra 2 :imm 33 :w 0 :signed 1)
             (iscadd-r :rd 17 :ra 1 :rb 2 :shift 4)
             (popc-r :rd 18 :rb 1)
             (imul-r :rd 22 :ra 1 :rb 2)
             (imad-r :rd 23 :ra 1 :rb 2 :rc 3)
             (xmad-r :rd 24 :ra 1 :rb 2 :rc 3)
             (lea-lr :rd 25 :ra 1 :rb 2 :shift 3 :pred-d 7)
             (icmp-r :rd 27 :ra 1 :rb 2 :rc 3 :cmp 2)
             (imnmx-r :rd 28 :ra 1 :rb 2 :signed 1 :pred-s 7)
             (iadd32i :rd 255 :ra 1 :imm32 5)
             (exit)))
     ;; NOP and DEPBAR between two writes, one of them under @P0: neither has a result, so the module is the
     ;; MOV32I and the IADD32I alone
     (cons "nop"
           '((mov32i :rd 3 :imm32 #x12345678)
             (nop)
             (depbar :pred 0)
             (sam)
             (iadd32i :rd 4 :ra 3 :imm32 1)
             (ram)
             (depbar)
             (exit)))
     ;; the predicates: ISETP and PSETP into P0-P3, instructions under @P0, @!P1 and @!PT, SEL, PSET
     (cons "pred"
           '((isetp-r :pred-d 0 :pred-dn 7 :ra 1 :rb 2 :cmp 1 :signed 1 :pred-s 7)
             (isetp-r :pred-d 1 :pred-dn 7 :ra 1 :rb 2 :cmp 2 :pred-s 7)
             (psetp :pred-d 2 :pred-dn 7 :pred-a 0 :pred-b 1 :bop-ab 1 :pred-c 7 :bop 0)
             (iadd32i :rd 3 :ra 1 :imm32 1 :pred 0)
             (iadd32i :rd 4 :ra 2 :imm32 2 :pred 1 :pred-not 1)
             (mov32i :rd 5 :imm32 7 :pred 7 :pred-not 1)
             (sel-r :rd 6 :ra 1 :rb 2 :pred-s 2)
             (sel-r :rd 7 :ra 1 :rb 2 :pred-s 0 :pred-s-not 1)
             (pset :rd 11 :pred-a 0 :pred-b 1 :bop-ab 0 :pred-c 7 :bop 0 :bf 0)
             (isetp-i :pred-d 3 :pred-dn 7 :ra 1 :imm 100 :cmp 1 :pred-s 7)
             (iset-r :rd 12 :ra 1 :rb 2 :cmp 0 :pred-s 7)
             (iset-r :rd 13 :ra 1 :rb 2 :cmp 5 :pred-s 7)
             (iset-r :rd 14 :ra 1 :rb 255 :cmp 5 :pred-s 7)
             (iset-i :rd 15 :ra 1 :imm 0 :cmp 5 :pred-s 7)
             (isetp-r :pred-d 4 :pred-dn 7 :ra 1 :rb 2 :cmp 5 :pred-s 7)
             (exit :pred 7)))
     ;; the constant banks: words of banks 0 and 1 read by MOV, IADD, LOP, SEL and ISETP
     (cons "cbuf"
           '((mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 0 :mask 15)
             (mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 100 :mask 15)
             (iadd-c :rd 5 :ra 1 :cbuf-bank 1 :cbuf-offset 8)
             (lop-c :rd 6 :ra 2 :cbuf-bank 1 :cbuf-offset 4000 :op 2 :pred-d 7)
             (isetp-c :pred-d 0 :pred-dn 7 :ra 1 :cbuf-bank 0 :cbuf-offset 12 :cmp 1 :pred-s 7)
             (sel-c :rd 7 :ra 2 :cbuf-bank 1 :cbuf-offset 16 :pred-s 0)
             (exit)))
     ;; the condition codes of the adds: IADD.CC and ISCADD.CC with no negation
     ;; (avg 0, a carry in of 0), IADD.X that adds the carry, and IADD.CC
     ;; with b negated (avg 1, a carry in of 1). CC is a slot of the harness.
     (cons "cc"
           '((iadd-r :rd 4 :ra 1 :rb 2 :cc 1)
             (iadd-r :rd 5 :ra 2 :rb 3 :x 1)
             (iscadd-c :rd 6 :ra 1 :cbuf-bank 1 :cbuf-offset 8 :shift 2 :cc 1)
             (iadd-r :rd 7 :ra 1 :rb 2 :avg 1 :cc 1)
             (iadd-r :rd 8 :ra 3 :rb 1 :x 1)
             (exit)))
     ;; IADD3 carry/CC + operand negation combinations (verified bit-for-bit on GPU for rd and CC)
     (cons "iadd3-cc"
           '((iadd3-r :rd 4 :ra 1 :rb 2 :rc 3 :neg-a 1 :cc 1)
             (iadd3-r :rd 5 :ra 1 :rb 2 :rc 3 :neg-a 1 :x 1)
             (iadd3-r :rd 6 :ra 1 :rb 2 :rc 3 :neg-b 1 :cc 1)
             (iadd3-r :rd 7 :ra 1 :rb 2 :rc 3 :neg-b 1 :x 1)
             (iadd3-r :rd 8 :ra 1 :rb 2 :rc 3 :neg-c 1 :cc 1)
             (iadd3-r :rd 9 :ra 1 :rb 2 :rc 3 :neg-c 1 :x 1)
             (iadd3-r :rd 10 :ra 1 :rb 2 :rc 3 :x 1 :cc 1)
             (iadd3-r :rd 11 :ra 1 :rb 2 :rc 3 :neg-c 1 :x 1 :cc 1)
             (exit)))
     ;; floats (step 9e) under DenormPreserve: FADD in the four roundings (the
     ;; directed ones as TwoSum's step), FTZ, .SAT and a modifier; FMUL;
     ;; FMNMX; FSETP, FSET, FCMP; RRO; FCHK; a constant buffer's word
     (cons "float"
           '((fadd-r :rd 4 :ra 1 :rb 2)
             (fadd-r :rd 5 :ra 1 :rb 2 :rnd 3)
             (fadd-r :rd 6 :ra 1 :rb 2 :rnd 1)
             (fadd-r :rd 7 :ra 1 :rb 2 :rnd 2)
             (fadd-r :rd 8 :ra 1 :rb 2 :ftz 1)
             (fadd-r :rd 9 :ra 1 :rb 3 :sat 1)
             (fadd-r :rd 10 :ra 1 :rb 2 :neg-b 1)
             (fadd-c :rd 11 :ra 1 :cbuf-bank 0 :cbuf-offset 4)
             (fmul-r :rd 12 :ra 1 :rb 2)
             (fmnmx-r :rd 13 :ra 1 :rb 2 :pred-s 7)
             (fsetp-r :pred-d 0 :pred-dn 7 :ra 1 :rb 2 :cmp 1 :pred-s 7)
             (fset-r :rd 14 :ra 1 :rb 2 :cmp 2 :bf 1 :pred-s 7)
             (fcmp-r :rd 15 :ra 1 :rb 2 :rc 3 :cmp 1)
             (rro-r :rd 16 :rb 1)
             (fchk-r :pred-d 1 :rb 2)
             (exit)))
     ;; every float instruction with FTZ: the module flushes (DenormFlushToZero)
     (cons "ftz"
           '((fadd-r :rd 4 :ra 1 :rb 2 :ftz 1)
             (fmul-r :rd 5 :ra 1 :rb 2 :fmz 1)
             (fadd-r :rd 6 :ra 4 :rb 5 :ftz 1)
             (exit)))
     ;; a negated B with FTZ, two modifiers at once (*SM53-MODIFIER-SETS*)
     (cons "ftz-neg"
           '((fadd-r :rd 4 :ra 1 :rb 2 :neg-b 1 :ftz 1)
             (exit)))
     ;; F2F with FTZ and integer rounding in all four modes (RoundEven, Floor, Ceil, Trunc), plus FTZ + neg-b
     (cons "f2f-ftz"
           '((f2f-r :rd 4 :rb 1 :src-fmt 2 :dst-fmt 2 :ftz 1 :int-rnd 1 :rnd 0)
             (f2f-r :rd 5 :rb 1 :src-fmt 2 :dst-fmt 2 :ftz 1 :int-rnd 1 :rnd 1)
             (f2f-r :rd 6 :rb 1 :src-fmt 2 :dst-fmt 2 :ftz 1 :int-rnd 1 :rnd 2)
             (f2f-r :rd 7 :rb 1 :src-fmt 2 :dst-fmt 2 :ftz 1 :int-rnd 1 :rnd 3)
             (f2f-c :rd 8 :cbuf-bank 0 :cbuf-offset 4 :src-fmt 2 :dst-fmt 2 :ftz 1 :int-rnd 1 :rnd 3)
             (f2f-r :rd 9 :rb 2 :src-fmt 2 :dst-fmt 2 :ftz 1 :neg-b 1)
             (exit)))
     ;; FSETP with FTZ + neg-b across NE/NUM/NAN/EQU/NEU and both pred-d/pred-dn, plus FMUL neg-b under FTZ
     (cons "fsetp-ftz"
           '((fsetp-r :pred-d 0 :pred-dn 1 :ra 1 :rb 2 :cmp 2 :ftz 1 :neg-b 1 :pred-s 7)
             (fsetp-r :pred-d 2 :pred-dn 3 :ra 1 :rb 2 :cmp 5 :ftz 1 :neg-b 1 :pred-s 7)
             (fsetp-r :pred-d 4 :pred-dn 5 :ra 1 :rb 2 :cmp 7 :ftz 1 :neg-b 1 :pred-s 7)
             (fsetp-r :pred-d 0 :pred-dn 7 :ra 1 :rb 2 :cmp 8 :ftz 1 :neg-b 1 :pred-s 7)
             (fsetp-r :pred-d 1 :pred-dn 7 :ra 1 :rb 2 :cmp 10 :ftz 1 :neg-b 1 :pred-s 7)
             (fsetp-r :pred-d 2 :pred-dn 7 :ra 1 :rb 2 :cmp 13 :ftz 1 :neg-b 1 :pred-s 7)
             (fmul-r :rd 10 :ra 1 :rb 2 :neg-b 1 :fmz 1)
             (fmul-r :rd 11 :ra 1 :rb 2 :sat 1 :neg-b 1 :fmz 1)
             (exit)))
     ;; the control flow (step 9d), each lane on its own path from its inputs. An if and an else that
     ;; join at an SSY's SYNC, under a predicate that each lane computes
     (cons "ifelse"
           '((isetp-r :pred-d 0 :pred-dn 7 :ra 1 :rb 2 :cmp 1 :signed 1 :pred-s 7)
             (ssy :target (:to :join))
             (bra :target (:to :else) :pred 0)
             (iadd32i :rd 3 :ra 1 :imm32 5)
             (sync)
             :else
             (iadd32i :rd 3 :ra 2 :imm32 7)
             (sync)
             :join
             (iadd-r :rd 4 :ra 3 :rb 1)
             (exit)))
     ;; a loop of 0 to 7 rounds (R1's low bits) that a BRK under a predicate leaves (PBK)
     (cons "loopbrk"
           '((lop32i :rd 5 :ra 1 :imm32 7 :op 0)
             (mov32i :rd 6 :imm32 0)
             (pbk :target (:to :out))
             :head
             (isetp-r :pred-d 0 :pred-dn 7 :ra 6 :rb 5 :cmp 6 :pred-s 7)
             (brk :pred 0)
             (iadd32i :rd 6 :ra 6 :imm32 1)
             (iadd-r :rd 7 :ra 7 :rb 6)
             (bra :target (:to :head))
             :out
             (exit)))
     ;; a loop whose odd rounds CONT to its latch (PCNT in the loop, as compilers write it), left by BRK
     (cons "loopcont"
           '((lop32i :rd 5 :ra 1 :imm32 7 :op 0)
             (mov32i :rd 6 :imm32 0)
             (pbk :target (:to :out))
             :head
             (pcnt :target (:to :next))
             (iadd32i :rd 6 :ra 6 :imm32 1)
             (lop32i :rd 8 :ra 6 :imm32 1 :op 0)
             (isetp-i :pred-d 1 :pred-dn 7 :ra 8 :imm 1 :cmp 2 :pred-s 7)
             (cont :pred 1)
             (iadd-r :rd 7 :ra 7 :rb 6)
             (cont)
             :next
             (isetp-r :pred-d 0 :pred-dn 7 :ra 6 :rb 5 :cmp 6 :pred-s 7)
             (brk :pred 0)
             (bra :target (:to :head))
             :out
             (exit)))
     ;; an EXIT under a predicate: the lanes where it holds end there with their registers
     (cons "exitcond"
           '((isetp-r :pred-d 0 :pred-dn 7 :ra 1 :rb 2 :cmp 1 :pred-s 7)
             (iadd32i :rd 3 :ra 1 :imm32 1)
             (exit :pred 0)
             (iadd32i :rd 4 :ra 2 :imm32 2)
             (exit)))
     ;; BRX on a register that MOV32I writes, the second under a predicate: a switch over both targets
     (cons "brx"
           '(:start
             (isetp-r :pred-d 0 :pred-dn 7 :ra 1 :rb 2 :cmp 1 :pred-s 7)
             (mov32i :rd 9 :imm32 (:to :c0))
             (mov32i :rd 9 :imm32 (:to :c1) :pred 0)
             (brx :ra 9 :target (:to :start))
             :c0
             (iadd32i :rd 3 :ra 1 :imm32 11)
             (bra :target (:to :end))
             :c1
             (iadd32i :rd 3 :ra 2 :imm32 13)
             :end
             (exit)))
     ;; a loop with two entries (irreducible): the fallback, a switch on the block in a loop
     (cons "irred"
           '((isetp-r :pred-d 0 :pred-dn 7 :ra 1 :rb 2 :cmp 1 :pred-s 7)
             (lop32i :rd 5 :ra 1 :imm32 3 :op 0)
             (iadd32i :rd 5 :ra 5 :imm32 1)
             (bra :target (:to :b) :pred 0)
             :a
             (iadd32i :rd 6 :ra 6 :imm32 1)
             :b
             (iadd32i :rd 5 :ra 5 :imm32 #xFFFFFFFF)
             (isetp-i :pred-d 1 :pred-dn 7 :ra 5 :imm 1 :cmp 6 :pred-s 7)
             (bra :target (:to :a) :pred 1)
             (exit)))
     ;; F2I_R and F2I_C: f32 -> u32/s32/u16/s16 across all 4 rounding modes, NaN/Inf/boundary clamping,
     ;; subnormals under DenormPreserve, abs-b/neg-b, and constant-buffer operands
     (cons "f2i"
           '((mov32i :rd 20 :imm32 #x7FC00000) ; qNaN
             (mov32i :rd 21 :imm32 #x7F800000) ; +Inf
             (mov32i :rd 22 :imm32 #xFF800000) ; -Inf
             (mov32i :rd 23 :imm32 #x00400000) ; +subnormal (Ceil -> 1 under DenormPreserve)
             (mov32i :rd 24 :imm32 #x47800000) ; 65536.0f (u16 clamp)
             (mov32i :rd 25 :imm32 #xC7000100) ; -32769.0f (s16 clamp)
             (mov32i :rd 26 :imm32 #xCF000000) ; -2^31 (-2147483648.0f)
             (mov32i :rd 27 :imm32 #x4F000000) ; +2^31 (+2147483648.0f)
             (mov32i :rd 28 :imm32 #xBF000000) ; -0.5f
             (mov32i :rd 29 :imm32 #x4F800000) ; +2^32 (4294967296.0f)
             (mov32i :rd 30 :imm32 #x3FC00000) ; +1.5f
             (mov32i :rd 31 :imm32 #xBFC00000) ; -1.5f
             (f2i-r :rd 3 :rb 1 :src-fmt 2 :dst-fmt 2 :signed 0 :rnd 0)
             (f2i-r :rd 4 :rb 1 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 1)
             (f2i-r :rd 5 :rb 2 :src-fmt 2 :dst-fmt 1 :signed 0 :rnd 2)
             (f2i-r :rd 6 :rb 2 :src-fmt 2 :dst-fmt 1 :signed 1 :rnd 3 :abs-b 1)
             (f2i-r :rd 35 :rb 2 :src-fmt 2 :dst-fmt 1 :signed 1 :rnd 3 :neg-b 1)
             (f2i-c :rd 7 :cbuf-bank 0 :cbuf-offset 4 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 0)
             (f2i-c :rd 8 :cbuf-bank 0 :cbuf-offset 4 :src-fmt 2 :dst-fmt 1 :signed 0 :rnd 3)
             (f2i-r :rd 9  :rb 20 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 0)
             (f2i-r :rd 10 :rb 20 :src-fmt 2 :dst-fmt 1 :signed 1 :rnd 0)
             (f2i-r :rd 11 :rb 21 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 0)
             (f2i-r :rd 12 :rb 22 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 0)
             (f2i-r :rd 13 :rb 23 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 1)
             (f2i-r :rd 14 :rb 23 :src-fmt 2 :dst-fmt 2 :signed 0 :rnd 1)
             (f2i-r :rd 15 :rb 24 :src-fmt 2 :dst-fmt 1 :signed 0 :rnd 3)
             (f2i-r :rd 16 :rb 25 :src-fmt 2 :dst-fmt 1 :signed 1 :rnd 3)
             (f2i-r :rd 17 :rb 26 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 0)
             (f2i-r :rd 18 :rb 27 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 0)
             (f2i-r :rd 19 :rb 28 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 0)
             (f2i-r :rd 32 :rb 29 :src-fmt 2 :dst-fmt 2 :signed 0 :rnd 0)
             (f2i-r :rd 33 :rb 30 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 2)
             (f2i-r :rd 34 :rb 31 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 1)
             (exit)))
     ;; F2I with FTZ: plans under DenormFlushToZero (env 0), flushing subnormals before rounding
     (cons "f2i-ftz"
           '((mov32i :rd 20 :imm32 #x00400000) ; +subnormal -> +0 -> 0 in Ceil
             (mov32i :rd 21 :imm32 #x80400000) ; -subnormal -> -0 -> 0 in Floor
             (f2i-r :rd 3 :rb 1 :src-fmt 2 :dst-fmt 2 :signed 1 :ftz 1 :rnd 0)
             (f2i-r :rd 4 :rb 2 :src-fmt 2 :dst-fmt 2 :signed 0 :ftz 1 :rnd 1)
             (f2i-r :rd 5 :rb 1 :src-fmt 2 :dst-fmt 1 :signed 1 :ftz 1 :rnd 2)
             (f2i-r :rd 6 :rb 2 :src-fmt 2 :dst-fmt 1 :signed 0 :ftz 1 :rnd 3)
             (f2i-c :rd 7 :cbuf-bank 0 :cbuf-offset 4 :src-fmt 2 :dst-fmt 2 :signed 1 :ftz 1 :rnd 0)
             (f2i-r :rd 8 :rb 20 :src-fmt 2 :dst-fmt 2 :signed 1 :ftz 1 :rnd 2)
             (f2i-r :rd 9 :rb 21 :src-fmt 2 :dst-fmt 2 :signed 1 :ftz 1 :rnd 1)
             (f2i-r :rd 10 :rb 1 :src-fmt 2 :dst-fmt 2 :signed 1 :ftz 1 :neg-b 1 :rnd 0)
             (f2i-r :rd 11 :rb 2 :src-fmt 2 :dst-fmt 2 :signed 1 :ftz 1 :abs-b 1 :rnd 3)
             (exit)))
     ;; one function that CAL calls from two places, with a RET under a predicate: the stack differs
     ;; between the calls, so it is the stack of each invocation at run time (the fallback)
     (cons "call"
           '((isetp-r :pred-d 0 :pred-dn 7 :ra 1 :rb 2 :cmp 1 :pred-s 7)
             (mov32i :rd 7 :imm32 0)
             (cal :target (:to :fn))
             (cal :target (:to :fn))
             (exit)
             :fn
             (iadd-r :rd 7 :ra 7 :rb 1)
             (ret :pred 0)
             (iadd32i :rd 7 :ra 7 :imm32 100)
             (ret)))))

  ;; KIL's programs (XLK-PROGRAMS): the fragment is discarded and the lane ends. In the harness the lane
  ;; writes its registers and KILLED (the register of :role :discard) out, as the interpreter leaves them; as
  ;; a fragment stage the end discards the fragment (OpKill); as a vertex stage KIL is refused (flow). One KIL
  ;; under a predicate that the lanes' inputs set, and one that always runs, on a branch's path
  (defun xlk-programs ()
    (list
     (cons "kil"
           '((isetp-r :pred-d 0 :pred-dn 7 :ra 1 :rb 2 :cmp 1 :pred-s 7)
             (iadd32i :rd 3 :ra 1 :imm32 1)
             (kil :pred 0)
             (iadd32i :rd 4 :ra 2 :imm32 2)
             (exit)))
     (cons "kil-branch"
           '((isetp-r :pred-d 1 :pred-dn 7 :ra 2 :rb 1 :cmp 2 :pred-s 7)
             (bra :target (:to :k) :pred 1)
             (iadd32i :rd 5 :ra 1 :imm32 3)
             (exit)
             :k
             (iadd32i :rd 6 :ra 2 :imm32 4)
             (kil)))))

  ;; SM53XLA's program: MUFU at its special values (on the device: exact,
  ;; the GLSL.std.450 functions' special values [GLSL450R17] under
  ;; SignedZeroInfNanPreserve), LG2(0) among them
  (defun xla-programs ()
    (list
     (cons "mufu"
           '((mov32i :rd 1 :imm32 0)
             (mov32i :rd 2 :imm32 #x80000000)
             (mov32i :rd 3 :imm32 #x7F800000)
             (mov32i :rd 4 :imm32 #xFF800000)
             (mufu :rd 10 :ra 1 :fn 3)
             (mufu :rd 11 :ra 2 :fn 3)
             (mufu :rd 12 :ra 3 :fn 3)
             (mufu :rd 13 :ra 1 :fn 4)
             (mufu :rd 14 :ra 2 :fn 4)
             (mufu :rd 15 :ra 4 :fn 2)
             (mufu :rd 16 :ra 1 :fn 5)
             (mufu :rd 17 :ra 3 :fn 4)
             (exit)))
     ;; FFMA with no OpFmaKHR: the product rounded, then the sum rounded. These products are exact in
     ;; single precision (1.5 * 2.0 = 3.0, 0.75 * 0.5 = 0.375), so the fused and the unfused value are the
     ;; same, the device's and the interpreter's: 3.0 + 0.25 = 3.25 (#x40500000) and 0.375 - 3.0 = -2.625
     ;; (#xC0280000)
     (cons "ffma-split"
           '((mov32i :rd 1 :imm32 #x3FC00000)
             (mov32i :rd 2 :imm32 #x40000000)
             (mov32i :rd 3 :imm32 #x3E800000)
             (mov32i :rd 4 :imm32 #x3F400000)
             (mov32i :rd 5 :imm32 #x3F000000)
             (ffma-r :rd 10 :ra 1 :rb 2 :rc 3)
             (ffma-r :rd 11 :ra 4 :rb 5 :rc 10 :neg-c 1)
             (exit)))))

  ;; SM53XLF's programs: FFMA on the lanes' random inputs, with one rounding (OpFmaKHR), bit for bit as the
  ;; interpreter's: B from a register, a constant bank (FFMA_CR) and an immediate, C negated, and FTZ; then
  ;; two modifiers at once (GUEST-FRONT's COMBINE, *SM53-MODIFIER-SETS*): B or C negated with SAT
  (defun xlf-programs ()
    (list
     (cons "ffma-fused"
           '((ffma-r :rd 4 :ra 1 :rb 2 :rc 3)
             (ffma-r :rd 5 :ra 1 :rb 2 :rc 3 :neg-c 1)
             (ffma-cr :rd 6 :ra 1 :cbuf-bank 0 :cbuf-offset 8 :rc 3)
             (ffma-i :rd 7 :ra 2 :imm #x3F000 :rc 1)
             (exit)))
     (cons "ffma-fused-ftz"
           '((ffma-r :rd 4 :ra 1 :rb 2 :rc 3 :fmz 1)
             (ffma-i :rd 5 :ra 2 :imm #x3F000 :rc 1 :fmz 1)
             (exit)))
     (cons "ffma-fused-two"
           '((ffma-r :rd 5 :ra 1 :rb 2 :rc 3 :neg-b 1 :sat 1)
             (ffma-r :rd 6 :ra 1 :rb 2 :rc 3 :neg-c 1 :sat 1)
             (ffma-cr :rd 7 :ra 1 :cbuf-bank 0 :cbuf-offset 8 :rc 3 :neg-b 1 :sat 1)
             (exit))))))

(defmacro xl-array (form)
  "FORM's list of 64-bit words, evaluated at build time, as an array"
  (let ((w (eval form)))
    `(make-array ,(length w) :element-type '(unsigned-byte 64) :initial-contents ',w)))
