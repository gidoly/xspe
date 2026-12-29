;; Units and slots (src/core/regs.lisp, REGS-UNITS and REGS-SLOTS), register reach (DEFREACH, REGS-REACHED) and
;; the vector lists the recompiler derives from them (src/rec/regmap.lisp, HOST-VECTOR-SPLIT), on three hosts,
;; against values from the manuals:
;;
;;   x86-64 ([SDM] Vol. 1, 15.1; Vol. 2A, 2.1.5, 2.3.5, 2.7.1), with AVX-512 (hostall.lisp's model has every
;;   feature): 32 vector registers of 512 bits, each XMMn (bits 127-0), YMMHn (255-128) and ZMMHn (511-256);
;;   YMMn and ZMMn views of them; MMn the low 64 bits of the x87's Rn. REX and VEX name 16, EVEX 32.
;;   A64 (Arm ARM A1.4, C4.1): V0-V31 of 128 bits; Qn, Dn, Sn, Hn, Bn its low 128, 64, 32, 16, 8 bits; every
;;   register field 5 bits. AAPCS64 6.1.2: the low 64 bits of V8-V15 kept across a call.
;;   SPU ([SPUISA]): 128 registers of 128 bits, no views; every register field 7 bits.
;;
;; Then the weighted preferences of a derived map (REGMAP-CONSTRAIN): none and a weight the rule outweighs leave
;; the rule's map; a heavier one moves a register; a hard constraint replaces the role; a weight that is not a
;; non-negative integer is refused.
(in-package :rec)

(defvar *bad* 0)

(defun check (what got want)
  (if (equal got want)
      (format t "~A: ~S~%" what got)
      (progn (incf *bad*) (format t "~A: ~S, MISMATCH: the manual gives ~S~%" what got want))))

(defun span (from below) (loop for i from from below below collect i))

(defun file-units (state)
  "-> ((file first count bits) ...): STATE's units as runs of one file"
  (let ((out nil) (i 0))
    (loop for u across (regs-units state)
          do (let ((f (getf u :file)) (b (getf u :bits)))
               (if (and out (core::same-name-p (first (first out)) f))
                   (incf (third (first out)))
                   (push (list f i 1 b) out))
               (incf i)))
    (mapcar (lambda (e) (cons (intern (symbol-name (first e)) :keyword) (rest e))) (nreverse out))))

;; ---- x86-64 with AVX-512 ----------------------------------------------------------------------------------
(defparameter *x86* 'isa.x86::x86)
(check "x86 units (file first count bits)" (file-units *x86*)
       '((:gpr 0 16 64) (:xmm 16 32 128) (:ymmh 48 32 128) (:zmmh 80 32 256) (:k 112 8 64)
         (:rflags 120 1 64) (:mxcsr 121 1 32) (:fcw 122 1 16) (:fsw 123 1 16) (:ftw 124 1 16) (:st 125 8 128)))
(check "x86 xmm5" (regs-slots *x86* 'isa.x86::xmm 5) '((21 0 128)))
(check "x86 ymm5" (regs-slots *x86* 'isa.x86::ymm 5) '((21 0 128) (53 0 128)))
(check "x86 ymm20" (regs-slots *x86* 'isa.x86::ymm 20) '((36 0 128) (68 0 128)))
(check "x86 zmm31" (regs-slots *x86* 'isa.x86::zmm 31) '((47 0 128) (79 0 128) (111 0 256)))
(check "x86 mm3" (regs-slots *x86* 'isa.x86::mm 3) '((128 0 64)))
(check "x86 st3" (regs-slots *x86* 'isa.x86::st 3) '((128 0 80)))
(check "x86 rflags" (regs-slots *x86* 'isa.x86::rflags) '((120 0 64)))
(check "x86 xmm reach, every encoding" (regs-reached *x86* 'isa.x86::xmm :model 'isa.x86::host :every t) (span 0 16))
(check "x86 xmm reach, some encoding" (regs-reached *x86* 'isa.x86::xmm :model 'isa.x86::host) (span 0 32))
(check "x86 xmm reach, a model without AVX-512" (regs-reached *x86* 'isa.x86::xmm :model nil) (span 0 16))
(check "x86 gpr reach" (regs-reached *x86* 'isa.x86::gpr) (span 0 16))
(multiple-value-bind (every wide alias) (host-vector-split :x86-64)
  (check "x86-64 vector scratch" every (span 0 16))
  (check "x86-64 vectors only EVEX names" wide (span 16 32))
  (check "x86-64 the layer's own aliases" alias nil))

;; ---- A64 --------------------------------------------------------------------------------------------------
(defparameter *a64* 'isa.a64::a64)
(check "a64 units (file first count bits)" (file-units *a64*)
       '((:gpr 0 32 64) (:nzcv 32 1 4) (:vreg 33 32 128) (:fpcr 65 1 32) (:fpsr 66 1 32)
         (:tpidr 67 1 64) (:tpidrro 68 1 64)
         (:excl-on 69 1 1) (:excl-addr 70 1 64) (:excl-size 71 1 8) (:excl-lo 72 1 64) (:excl-hi 73 1 64)))
(check "a64 q7" (regs-slots *a64* 'isa.a64::q 7) '((40 0 128)))
(check "a64 d7" (regs-slots *a64* 'isa.a64::d 7) '((40 0 64)))
(check "a64 s7" (regs-slots *a64* 'isa.a64::s 7) '((40 0 32)))
(check "a64 h7" (regs-slots *a64* 'isa.a64::h 7) '((40 0 16)))
(check "a64 b31" (regs-slots *a64* 'isa.a64::b 31) '((64 0 8)))
(check "a64 vreg reach" (regs-reached *a64* 'isa.a64::vreg :every t) (span 0 32))
(check "aapcs64 callee-saved slots" (abi-callee-saved-slots (abi-of-host :a64) *a64*)
       (mapcar (lambda (n) (list (+ 33 n) 0 64)) (span 8 16)))
(multiple-value-bind (every wide alias) (host-vector-split :a64)
  (check "a64 vector scratch" every (append (span 0 8) (span 16 24)))
  (check "a64 vectors only a wider encoding names" wide nil)
  (check "a64 vector aliases" alias (span 24 32)))
(check "veca64's tables (+rec-nvscratch+ +rec-nvalias-extra+)" (multiple-value-bind (s w a) (host-vector-split :a64)
                                                                  (declare (ignore w))
                                                                  (list (length s) (length a)))
       '(16 8))

;; ---- SPU --------------------------------------------------------------------------------------------------
(defparameter *spu* 'isa.spu::spu)
(check "spu units (file first count bits)" (file-units *spu*)
       '((:gpr 0 128 128) (:fpscr 128 1 128) (:srr0 129 1 32) (:ie 130 1 8) (:status 131 1 32) (:stop-code 132 1 32)
         (:code-pages 133 1 64) (:written-pages 134 1 64) (:wanted-pages 135 1 64)))
(check "spu views" (regs-views *spu*) nil)
(check "spu r127" (regs-slots *spu* 'isa.spu::gpr 127) '((127 0 128)))
(check "spu reach" (regs-reached *spu* 'isa.spu::gpr :every t) (span 0 128))

;; ---- weighted preferences ---------------------------------------------------------------------------------
(defun vec-roles (map) (list (cdr (assoc :vec-scratch map)) (cdr (assoc :vec-alias map))))
(defparameter *rule* (regmap-derive :x86-64 :gpr-alias nil :vec-alias t :wide-vectors t))
(check "no constraint: the rule's map" (equal (regmap-derive :x86-64 :gpr-alias nil :vec-alias t :wide-vectors t
                                                             :constraints nil)
                                              *rule*)
       t)
(check "xmm15 preferred as an alias, weight 1: a tie keeps the rule's"
       (equal (regmap-derive :x86-64 :gpr-alias nil :vec-alias t :wide-vectors t
                                     :constraints '((:prefer :vec-alias (xmm15) 1 "a tie")))
              *rule*)
       t)
(check "xmm15 preferred as an alias, weight 2: moved"
       (mapcar #'length (vec-roles (regmap-derive :x86-64 :gpr-alias nil :vec-alias t :wide-vectors t
                                                  :constraints '((:prefer :vec-alias (xmm15) 2 "heavier")))))
       '(15 17))
(check "a hard constraint after a preference: the hard one"
       (vec-roles (regmap-derive :x86-64 :gpr-alias nil :vec-alias t :wide-vectors t
                                 :constraints '((:prefer :vec-alias (xmm15) 2 "heavier")
                                                (:hard :vec-alias (xmm1) "only this one"))))
       (list (remove 'xmm15 (cdr (assoc :vec-scratch *rule*))) '(xmm1)))
(check "the pins as hard constraints" (equal (regmap-derive :x86-64 :pins '((:vec-alias (xmm2) "a pin")))
                                             (regmap-derive :x86-64 :constraints '((:hard :vec-alias (xmm2) "a pin"))))
       t)
(format t "~D mismatches~%" *bad*)
(when (> *bad* 0) (error "rec_slots: ~D values differ from the manuals'" *bad*))

;; a weight is finite, a non-negative integer: an infinite one is refused (a pin is :hard)
(regmap-derive :x86-64 :constraints '((:prefer :vec-alias (xmm15) :infinity "no")))
(format t "not reached~%")
