;;;; uxn.lisp - Uxn as a host: an emitter of Uxntal text and the 64-bit operations as Uxntal routines.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Uxn (src/isa/uxn) has 8- and 16-bit operations on two stacks and 64 KiB
;;;; of memory. A 64-bit host value is a cell: 8 bytes in memory, big-endian
;;;; as Uxn's shorts are. Each operation on cells is a routine of the runtime
;;;; below, called with the cells' addresses on the working stack, for
;;;; example `;a ;b ;d add-64` for d := a + b mod 2^64. A routine first reads
;;;; its operands into cells of the zero page, so the destination may be an
;;;; operand. The routines are written from the definitions of the operations
;;;; ([UXNTAL7] for the opcodes, docs/refs.md), a byte at a time:
;;;;
;;;;  - a sum: the bytes from the low one, each sum of two bytes and the carry
;;;;    a short, its high byte the next carry; a difference: the sum with the
;;;;    complement and a carry in of 1;
;;;;  - a product: the bytes of the schoolbook product whose weight is below
;;;;    2^64, each partial product a MUL2 of two bytes;
;;;;  - a quotient: restoring division, a bit of the dividend a pass, the
;;;;    remainder and the dividend shifted as one 128-bit number and the
;;;;    quotient's bits put into the dividend's low bit ([MK2011] 4.5's
;;;;    method); signed: the magnitudes divided, the signs put back;
;;;;  - a shift: by whole bytes, then by the bits left, each byte the high or
;;;;    the low byte of a SFT2 of two neighbouring bytes;
;;;;  - a compare: the bytes from the high one; signed: both top bits
;;;;    flipped, then the unsigned compare;
;;;;  - a load and a store: the bytes of memory little-endian, at the low 16
;;;;    bits of an address cell (the bitcode's memory is Uxn's memory).
;;;;
;;;; The emitter (UX-*) collects Uxntal lines; UX-TEXT gives the program's
;;;; text with its data. The Uxn host is used by cbcuxn.lisp (the C bitcode
;;;; to Uxn). The generic isel host model (DEFINE-ISEL-HOST :UXN) derives
;;;; host tiles, dual-stack (wst/rst) 8-bit/16-bit short semantics, stack-op
;;;; descriptors, and costs directly from ISA.UXN::UXN DEFINSN semantics.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(ux-reset ux-line ux-comment ux-call ux-label ux-mark ux-jmp ux-jz ux-jnz ux-const ux-temp
            ux-temps-free ux-cell ux-text ux-size-guess *ux-runtime*
            uxn-insn-effect uxn-why-not uxn-tiles uxn-tile-of uxn-stack-ops uxn-stack-op
            uxn-tile-cost uxn-tile-bytes uxn-leaf-p uxn-operand-value uxn-bind-target
            uxn-write-kind uxn-alternatives uxn-host uxn-plan-ops))

  (defvar *ux-lines* nil "the code's lines, last first")
  (defvar *ux-cells* nil "the data cells, last first: (label . initial value)")
  (defvar *ux-consts* nil "value mod 2^64 -> its cell's label")
  (defvar *ux-pool* nil "the temporaries' labels, first made first")
  (defvar *ux-pool-next* 0)
  (defvar *ux-labels* 0)

  (defun ux-reset ()
    (setq *ux-lines* nil *ux-cells* nil *ux-consts* (make-hash-table) *ux-pool* nil *ux-pool-next* 0
          *ux-labels* 0))

  (defun ux-line (fmt &rest args) (push (apply #'format nil fmt args) *ux-lines*) nil)
  (defun ux-comment (text)
    "TEXT as a Uxntal comment line: its parentheses changed to brackets"
    (ux-line "	( ~A )" (substitute #\] #\) (substitute #\[ #\( text))))

  (defun ux-operand (x)
    (cond ((stringp x) (format nil ";~A" x))
          ((integerp x) (format nil "#~(~2,'0X~)" (logand x #xff)))
          (t (error "ux-operand: ~S" x))))
  (defun ux-call (routine &rest operands)
    "a call of ROUTINE with OPERANDS: a cell's label (its address) or a byte"
    (ux-line "	~{~A ~}~A" (mapcar #'ux-operand operands) routine))

  (defun ux-label (&optional (prefix "L")) (format nil "~A~D" prefix (incf *ux-labels*)))
  (defun ux-mark (l) (ux-line "@~A" l))
  (defun ux-jmp (l) (ux-line "	!~A" l))
  (defun ux-jz (l) "to L when the byte on the stack is 0" (ux-line "	#00 EQU ?~A" l))
  (defun ux-jnz (l) "to L when the byte on the stack is not 0" (ux-line "	?~A" l))

  (defun ux-cell (label init)
    "a cell LABEL holding INIT -> LABEL"
    (push (cons label (wrap 64 init)) *ux-cells*)
    label)
  (defun ux-const (n)
    "the cell of the constant N mod 2^64 (never written)"
    (let ((k (wrap 64 n)))
      (or (gethash k *ux-consts*)
          (setf (gethash k *ux-consts*) (ux-cell (format nil "k~(~X~)" k) k)))))
  (defun ux-temp ()
    "a temporary cell of the pool (UX-TEMPS-FREE gives them all back)"
    (when (= *ux-pool-next* (length *ux-pool*))
      (setq *ux-pool* (append *ux-pool* (list (ux-cell (format nil "t~D" (length *ux-pool*)) 0)))))
    (prog1 (nth *ux-pool-next* *ux-pool*) (incf *ux-pool-next*)))
  (defun ux-temps-free () (setq *ux-pool-next* 0))

  (defun ux-cell-text (c)
    (let ((v (cdr c)))
      (format nil "@~A ~{~(~4,'0X~)~^ ~}" (car c)
              (loop for s from 48 downto 0 by 16 collect (ldb (byte 16 s) v)))))

  (defun ux-text (head)
    "the program: HEAD's lines, the code, the runtime, the cells (the constants, the registers, the
     temporaries in the order made)"
    (format nil "~{~A~%~}~{~A~%~}~%~A~%( the cells: 8 bytes each, big-endian )~%~{~A~%~}"
            head (reverse *ux-lines*) *ux-runtime* (mapcar #'ux-cell-text (reverse *ux-cells*))))

  (defparameter *ux-runtime* "( the runtime: 64-bit cells, a routine's operands their addresses; src/isel/uxn.lisp )

( -- moves between a cell and the zero page's cells -- )
@ld-zp ( a* z -- ) .rt/z STZ .rt/p STZ2
	#08 &l #01 SUB
		DUP #00 SWP .rt/p LDZ2 ADD2 LDA
		OVR .rt/z LDZ ADD STZ
		DUP ?&l
	POP JMP2r
@st-zp ( z d* -- ) .rt/p STZ2 .rt/z STZ
	#08 &l #01 SUB
		DUP .rt/z LDZ ADD LDZ
		OVR #00 SWP .rt/p LDZ2 ADD2 STA
		DUP ?&l
	POP JMP2r
@ld-xy ( a* b* -- ) .rt/y ld-zp .rt/x !ld-zp
@zero-z ( z -- )
	#08 &l #01 SUB
		OVR OVR ADD #00 SWP STZ
		DUP ?&l
	POP2 JMP2r
@not-z ( s d -- ) .rt/zn STZ .rt/zs STZ
	#08 &l #01 SUB
		DUP .rt/zs LDZ ADD LDZ #ff EOR
		OVR .rt/zn LDZ ADD STZ
		DUP ?&l
	POP JMP2r

( -- sums, differences, negation: zero-page cells p q d -- )
@add-z ( p q d -- ) .rt/zd STZ .rt/zb STZ .rt/za STZ #00 .rt/cy STZ
@add-zc ( -- ) #08 .rt/i STZ
	&l .rt/i LDZ #01 SUB .rt/i STZ
		#00 .rt/i LDZ .rt/za LDZ ADD LDZ
		#00 .rt/i LDZ .rt/zb LDZ ADD LDZ ADD2
		#00 .rt/cy LDZ ADD2
		SWP .rt/cy STZ
		.rt/i LDZ .rt/zd LDZ ADD STZ
		.rt/i LDZ ?&l
	JMP2r
@sub-z ( p q d -- ) .rt/zd STZ .rt/ny not-z .rt/za STZ .rt/ny .rt/zb STZ #01 .rt/cy STZ !add-zc
@neg-z ( z -- ) DUP DUP not-z DUP .rt/za STZ .rt/zd STZ .rt/zero .rt/zb STZ #01 .rt/cy STZ !add-zc

( -- the bitwise operations -- )
@and-z ( p q d -- ) .rt/zd STZ .rt/zb STZ .rt/za STZ
	#08 &l #01 SUB
		DUP .rt/za LDZ ADD LDZ OVR .rt/zb LDZ ADD LDZ AND
		OVR .rt/zd LDZ ADD STZ
		DUP ?&l
	POP JMP2r
@or-z ( p q d -- ) .rt/zd STZ .rt/zb STZ .rt/za STZ
	#08 &l #01 SUB
		DUP .rt/za LDZ ADD LDZ OVR .rt/zb LDZ ADD LDZ ORA
		OVR .rt/zd LDZ ADD STZ
		DUP ?&l
	POP JMP2r
@xor-z ( p q d -- ) .rt/zd STZ .rt/zb STZ .rt/za STZ
	#08 &l #01 SUB
		DUP .rt/za LDZ ADD LDZ OVR .rt/zb LDZ ADD LDZ EOR
		OVR .rt/zd LDZ ADD STZ
		DUP ?&l
	POP JMP2r

( -- the product of x and y into acc, mod 2^64 -- )
@mul-xy ( -- )
	.rt/acc zero-z
	#08 .rt/ia STZ
	&a .rt/ia LDZ #01 SUB .rt/ia STZ
		#00 .rt/cy STZ
		#08 .rt/ib STZ
		&b .rt/ib LDZ #01 SUB .rt/ib STZ
			.rt/ia LDZ .rt/ib LDZ ADD #07 SUB .rt/pos STZ
			#00 .rt/ia LDZ .rt/x ADD LDZ
			#00 .rt/ib LDZ .rt/y ADD LDZ MUL2
			#00 .rt/pos LDZ .rt/acc ADD LDZ ADD2
			#00 .rt/cy LDZ ADD2
			SWP .rt/cy STZ
			.rt/pos LDZ .rt/acc ADD STZ
			.rt/ib LDZ #07 .rt/ia LDZ SUB GTH ?&b
		.rt/ia LDZ ?&a
	JMP2r

( -- quotients: x / y into x, x mod y into rem (rem and x are one 128-bit number) -- )
@shl1-rx ( -- ) #00 .rt/cy STZ #10 .rt/i STZ
	&l .rt/i LDZ #01 SUB .rt/i STZ
		.rt/i LDZ .rt/rem ADD LDZ DUP #07 SFT .rt/t STZ
		#10 SFT .rt/cy LDZ ORA
		.rt/i LDZ .rt/rem ADD STZ
		.rt/t LDZ .rt/cy STZ
		.rt/i LDZ ?&l
	JMP2r
@divu-xy ( -- )
	.rt/rem zero-z
	#40 .rt/n STZ
	&l shl1-rx
		.rt/rem .rt/y ltu-z ?&skip
		.rt/rem .rt/y .rt/rem sub-z
		.rt/x #07 ADD LDZk #01 ORA SWP STZ
		&skip
		.rt/n LDZ #01 SUB DUP .rt/n STZ ?&l
	JMP2r
@divs-xy ( -- )
	.rt/x LDZ #80 AND .rt/sa STZ .rt/y LDZ #80 AND .rt/sb STZ
	.rt/sa LDZ #00 EQU ?&a .rt/x neg-z &a
	.rt/sb LDZ #00 EQU ?&b .rt/y neg-z &b
	divu-xy
	.rt/sa LDZ .rt/sb LDZ EQU ?&q .rt/x neg-z &q
	.rt/sa LDZ #00 EQU ?&r .rt/rem neg-z &r
	JMP2r

( -- shifts of x by n bits: left, right with fill's bytes -- )
@shl-x ( n -- ) DUP #03 SFT .rt/sq STZ #07 AND .rt/sr STZ
	#00 .rt/i STZ
	&b .rt/i LDZ .rt/sq LDZ ADD
		DUP #08 LTH ?&in
		POP #00 !&put
		&in .rt/x ADD LDZ
		&put .rt/i LDZ .rt/x ADD STZ
		.rt/i LDZ INC DUP .rt/i STZ #08 NEQ ?&b
	.rt/sr LDZ #00 EQU ?&done
	#00 .rt/i STZ
	&t .rt/i LDZ .rt/x ADD LDZ
		.rt/i LDZ #07 EQU ?&last
		.rt/i LDZ INC .rt/x ADD LDZ !&sh
		&last #00
		&sh .rt/sr LDZ #40 SFT SFT2 POP
		.rt/i LDZ .rt/x ADD STZ
		.rt/i LDZ INC DUP .rt/i STZ #08 NEQ ?&t
	&done JMP2r
@shr-x ( n -- ) DUP #03 SFT .rt/sq STZ #07 AND .rt/sr STZ
	#08 .rt/i STZ
	&b .rt/i LDZ #01 SUB DUP .rt/i STZ
		DUP .rt/sq LDZ LTH ?&fill
		.rt/sq LDZ SUB .rt/x ADD LDZ !&put
		&fill POP .rt/fl LDZ
		&put .rt/i LDZ .rt/x ADD STZ
		.rt/i LDZ ?&b
	.rt/sr LDZ #00 EQU ?&done
	#08 .rt/i STZ
	&t .rt/i LDZ #01 SUB DUP .rt/i STZ
		?&mid
		.rt/fl LDZ !&lo
		&mid .rt/i LDZ #01 SUB .rt/x ADD LDZ
		&lo .rt/i LDZ .rt/x ADD LDZ
		.rt/sr LDZ SFT2 NIP
		.rt/i LDZ .rt/x ADD STZ
		.rt/i LDZ ?&t
	&done JMP2r
@set-fl ( -- ) .rt/x LDZ #80 AND #00 NEQ #00 SWP SUB .rt/fl STZ JMP2r

( -- compares of zero-page cells: a byte, 1 or 0 -- )
@ltu-z ( p q -- f ) .rt/zq STZ .rt/zp STZ #00 .rt/i STZ
	&l .rt/i LDZ .rt/zp LDZ ADD LDZ
		.rt/i LDZ .rt/zq LDZ ADD LDZ
		NEQk ?&ne POP2
		.rt/i LDZ INC DUP .rt/i STZ #08 NEQ ?&l
	#00 JMP2r
	&ne LTH JMP2r
@eq-z ( p q -- f ) .rt/zq STZ .rt/zp STZ
	#08 &l #01 SUB
		DUP .rt/zp LDZ ADD LDZ OVR .rt/zq LDZ ADD LDZ NEQ ?&ne
		DUP ?&l
	POP #01 JMP2r
	&ne POP #00 JMP2r
@flip-z ( z -- ) LDZk #80 EOR SWP STZ JMP2r

( -- the operations on cells, for the generated code -- )
@mov-64 ( a* d* -- ) STH2 .rt/x ld-zp .rt/x STH2r !st-zp
@add-64 ( a* b* d* -- ) STH2 ld-xy .rt/x .rt/y .rt/acc add-z .rt/acc STH2r !st-zp
@sub-64 ( a* b* d* -- ) STH2 ld-xy .rt/x .rt/y .rt/acc sub-z .rt/acc STH2r !st-zp
@neg-64 ( a* d* -- ) STH2 .rt/x ld-zp .rt/x neg-z .rt/x STH2r !st-zp
@and-64 ( a* b* d* -- ) STH2 ld-xy .rt/x .rt/y .rt/acc and-z .rt/acc STH2r !st-zp
@or-64 ( a* b* d* -- ) STH2 ld-xy .rt/x .rt/y .rt/acc or-z .rt/acc STH2r !st-zp
@xor-64 ( a* b* d* -- ) STH2 ld-xy .rt/x .rt/y .rt/acc xor-z .rt/acc STH2r !st-zp
@mul-64 ( a* b* d* -- ) STH2 ld-xy mul-xy .rt/acc STH2r !st-zp
@divu-64 ( a* b* d* -- ) STH2 ld-xy divu-xy .rt/x STH2r !st-zp
@remu-64 ( a* b* d* -- ) STH2 ld-xy divu-xy .rt/rem STH2r !st-zp
@divs-64 ( a* b* d* -- ) STH2 ld-xy divs-xy .rt/x STH2r !st-zp
@rems-64 ( a* b* d* -- ) STH2 ld-xy divs-xy .rt/rem STH2r !st-zp
@shl-64 ( a* n d* -- ) STH2 STH .rt/x ld-zp STHr shl-x .rt/x STH2r !st-zp
@shr-64 ( a* n d* -- ) STH2 STH .rt/x ld-zp #00 .rt/fl STZ STHr shr-x .rt/x STH2r !st-zp
@sar-64 ( a* n d* -- ) STH2 STH .rt/x ld-zp set-fl STHr shr-x .rt/x STH2r !st-zp
@shlv-64 ( a* c* d* -- ) STH2 #0007 ADD2 LDA STH2r !shl-64
@shrv-64 ( a* c* d* -- ) STH2 #0007 ADD2 LDA STH2r !shr-64
@sarv-64 ( a* c* d* -- ) STH2 #0007 ADD2 LDA STH2r !sar-64
@zext-64 ( a* k d* -- ) STH2 #40 SWP SUB STH .rt/x ld-zp
	STHkr shl-x #00 .rt/fl STZ STHr shr-x .rt/x STH2r !st-zp
@sext-64 ( a* k d* -- ) STH2 #40 SWP SUB STH .rt/x ld-zp
	STHkr shl-x set-fl STHr shr-x .rt/x STH2r !st-zp
@eq-64 ( a* b* -- f ) ld-xy .rt/x .rt/y !eq-z
@ltu-64 ( a* b* -- f ) ld-xy .rt/x .rt/y !ltu-z
@lts-64 ( a* b* -- f ) ld-xy .rt/x flip-z .rt/y flip-z .rt/x .rt/y !ltu-z
@setb-64 ( f d* -- ) STH2 .rt/x zero-z .rt/x #07 ADD STZ .rt/x STH2r !st-zp
@load-64 ( a* n d* -- ) STH2 .rt/n STZ #0006 ADD2 LDA2 .rt/p2 STZ2
	.rt/acc zero-z
	#00 .rt/i STZ
	&l #00 .rt/i LDZ .rt/p2 LDZ2 ADD2 LDA
		#07 .rt/i LDZ SUB .rt/acc ADD STZ
		.rt/i LDZ INC DUP .rt/i STZ .rt/n LDZ NEQ ?&l
	.rt/acc STH2r !st-zp
@store-64 ( a* v* n -- ) .rt/n STZ .rt/pv STZ2 #0006 ADD2 LDA2 .rt/p2 STZ2
	#00 .rt/i STZ
	&l #00 #07 .rt/i LDZ SUB .rt/pv LDZ2 ADD2 LDA
		#00 .rt/i LDZ .rt/p2 LDZ2 ADD2 STA
		.rt/i LDZ INC DUP .rt/i STZ .rt/n LDZ NEQ ?&l
	JMP2r
")

  (defun ux-zero-page ()
    "the runtime's zero page"
    '("|0000 @rt ( the runtime's zero page )"
      "	&p $2 &p2 $2 &pv $2 &z $1 &zs $1 &zn $1 &za $1 &zb $1 &zd $1 &zp $1 &zq $1"
      "	&i $1 &ia $1 &ib $1 &pos $1 &cy $1 &t $1 &n $1 &sq $1 &sr $1 &fl $1 &sa $1 &sb $1 &cnt $2 &port $1"
      "	&zero $8 &acc $8 &y $8 &ny $8 &rem $8 &x $8"))

  ;;; ---- Uxn as a generic isel host (DEFINE-ISEL-HOST :UXN) ---------------------------------
  ;;; Derived directly from ISA.UXN::UXN DEFINSN semantics (src/isa/uxn/sem.lisp) without
  ;;; hardcoding opcode tables. Models Uxn's two 256-byte circular stacks (:wst / :rst),
  ;;; 8-bit byte (:u8) and 16-bit big-endian short (:u16) operand/result widths, keep (k)
  ;;; mode, zero-page/absolute RAM loads and stores, and literals.
  ;;;
  ;;; Note: the shared stack/cell allocator for cbc -> sq / cbc -> uxn lives outside this
  ;;; file; it consumes (isel-host :uxn), UXN-TILES, UXN-TILE-OF, UXN-STACK-OPS, UXN-STACK-OP,
  ;;; and UXN-PLAN-OPS alongside the existing UX-* emitter/cell primitives above.

  (defun uxn-sp-offset (expr sp-sym)
    "Constant integer offset from (:rf SP-SYM) in EXPR (unwrapping 8-bit wraps), or nil."
    (cond ((and (consp expr) (eq (car expr) :rf) (= (length expr) 2) (eq (second expr) sp-sym))
           0)
          ((and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 8) (= (length expr) 3))
           (uxn-sp-offset (third expr) sp-sym))
          ((and (consp expr) (eq (car expr) '+) (= (length expr) 3))
           (let ((d2 (uxn-sp-offset (second expr) sp-sym))
                 (d3 (uxn-sp-offset (third expr) sp-sym)))
             (cond ((and d2 (integerp (third expr))) (+ d2 (third expr)))
                   ((and d3 (integerp (second expr))) (+ (second expr) d3))
                   (t nil))))
          ((and (consp expr) (eq (car expr) '-) (= (length expr) 3))
           (let ((d2 (uxn-sp-offset (second expr) sp-sym)))
             (when (and d2 (integerp (third expr))) (- d2 (third expr)))))
          (t nil)))

  (defun uxn-mem-region (addr)
    "Classify Uxn memory address ADDR -> (values region index), where region is :wst, :rst, :dev, or :ram."
    (let ((a (if (and (consp addr) (eq (car addr) 'wrap) (eql (second addr) 32) (= (length addr) 3))
                 (third addr)
                 addr)))
      (if (and (consp a) (eq (car a) '+) (= (length a) 3))
          (let ((b (second a)) (i (third a)))
            (cond ((or (eq b 'isa.uxn:+uxn-wst+) (eql b isa.uxn:+uxn-wst+)) (values :wst i))
                  ((or (eq i 'isa.uxn:+uxn-wst+) (eql i isa.uxn:+uxn-wst+)) (values :wst b))
                  ((or (eq b 'isa.uxn:+uxn-rst+) (eql b isa.uxn:+uxn-rst+)) (values :rst i))
                  ((or (eq i 'isa.uxn:+uxn-rst+) (eql i isa.uxn:+uxn-rst+)) (values :rst b))
                  ((or (eq b 'isa.uxn:+uxn-dev+) (eql b isa.uxn:+uxn-dev+)) (values :dev i))
                  ((or (eq i 'isa.uxn:+uxn-dev+) (eql i isa.uxn:+uxn-dev+)) (values :dev b))
                  ((or (eq b 'isa.uxn:+uxn-ram+) (eql b isa.uxn:+uxn-ram+)) (values :ram i))
                  ((or (eq i 'isa.uxn:+uxn-ram+) (eql i isa.uxn:+uxn-ram+)) (values :ram b))
                  (t (values :ram a))))
          (values :ram a))))

  (defun uxn-unwrap-wrap (w expr)
    "Unwrap (wrap W inner) when present, returning inner; else expr."
    (if (and (consp expr) (eq (car expr) 'wrap) (eql (second expr) w) (= (length expr) 3))
        (third expr)
        expr))

  (defun uxn-normalize-reads (expr)
    "Rewrite Uxn stack byte reads and big-endian short pairs in EXPR into (:uxn-byte S d) and
     (:uxn-short S d). Throws UXN-REJECT on disallowed state or device reads."
    (labels ((norm-bytes (x)
               (cond ((atom x) x)
                     ((eq (car x) 'quote) x)
                     ((and (eq (car x) 'mem-read) (eql (second x) 8))
                      (multiple-value-bind (reg idx) (uxn-mem-region (third x))
                        (case reg
                          ((:wst :rst)
                           (let* ((sp-sym (if (eq reg :wst) 'isa.uxn::wsp 'isa.uxn::rsp))
                                  (off (uxn-sp-offset idx sp-sym)))
                             (unless (and off (< off 0))
                               (throw 'uxn-reject :state))
                             (list :uxn-byte reg (- off))))
                          (:dev (throw 'uxn-reject :io))
                          (t (list 'mem-read 8 (norm-bytes idx) (fourth x))))))
                     ((member (car x) '(isa.uxn:uxn-pc isa.uxn:uxn-npc isa.uxn:uxn-exc))
                      (throw 'uxn-reject :state))
                     ((eq (car x) :slot) (throw 'uxn-reject :state))
                     ((and (eq (car x) :rf) (not (member (second x) '(isa.uxn::wsp isa.uxn::rsp))))
                      (throw 'uxn-reject :state))
                     (t (cons (car x) (mapcar #'norm-bytes (cdr x))))))
             (norm-shorts (x)
               (cond ((atom x) x)
                     ((eq (car x) 'quote) x)
                     (t (let ((y (cons (car x) (mapcar #'norm-shorts (cdr x)))))
                          (if (and (eq (car y) 'logior) (= (length y) 3)
                                   (consp (second y)) (eq (car (second y)) 'ash) (= (length (second y)) 3)
                                   (eql (third (second y)) 8))
                              (let ((hi (second (second y)))
                                    (lo (third y)))
                                (if (and (consp hi) (eq (car hi) :uxn-byte)
                                         (consp lo) (eq (car lo) :uxn-byte)
                                         (eq (second hi) (second lo))
                                         (= (third lo) (1- (third hi))))
                                    (list :uxn-short (second hi) (third hi))
                                    y))
                              y)))))
             (check-clean (x)
               (when (consp x)
                 (unless (eq (car x) 'quote)
                   (when (and (eq (car x) :rf) (member (second x) '(isa.uxn::wsp isa.uxn::rsp)))
                     (throw 'uxn-reject :state))
                   (dolist (sub (cdr x)) (check-clean sub))))))
      (let ((res (norm-shorts (norm-bytes expr))))
        (check-clean res)
        res)))

  (defun uxn-collect-stack-leaves (x)
    "Collect distinct (:uxn-byte S d) and (:uxn-short S d) leaves in X, sorted deepest first."
    (let ((leaves nil))
      (labels ((walk (y)
                 (cond ((atom y) nil)
                       ((eq (car y) 'quote) nil)
                       ((member (car y) '(:uxn-byte :uxn-short))
                        (pushnew y leaves :test #'equal))
                       (t (walk (car y)) (walk (cdr y))))))
        (walk x))
      (sort leaves #'> :key #'third)))

  (defun uxn-leaf-param-sym (leaf)
    "Canonical parameter symbol in :isel for stack leaf LEAF: w<depth> or r<depth>."
    (intern (format nil "~A~D" (if (eq (second leaf) :wst) "W" "R") (third leaf)) :isel))

  (defun uxn-short-pair-expr (v1 v2)
    "If byte values V1 and V2 encode the big-endian high and low bytes of one expression E, return E."
    (let ((a (uxn-unwrap-wrap 8 v1))
          (b (uxn-unwrap-wrap 8 v2)))
      (when (and (consp a) (eq (car a) 'ash) (= (length a) 3) (eql (third a) -8)
                 (equal (second a) b))
        b)))

  (defun uxn-ram-load-p (v)
    "True when V is a byte read from RAM (optionally wrapped to 8 bits)."
    (let ((u (uxn-unwrap-wrap 8 v)))
      (and (consp u) (eq (car u) 'mem-read) (eql (second u) 8))))

  (defun uxn-group-pushes (stk-writes)
    "Group chronological stack byte writes ((stack off val) ...) into pushed items
     ((stack width expr) ...), recombining big-endian short pairs and 16-bit RAM loads."
    (let ((out nil) (tail stk-writes))
      (loop while tail
            do (let* ((a (first tail))
                      (b (second tail))
                      (pair (and b
                                 (eq (first a) (first b))
                                 (= (second b) (1+ (second a)))
                                 (or (uxn-short-pair-expr (third a) (third b))
                                     (and (uxn-ram-load-p (third a)) (uxn-ram-load-p (third b))
                                          `(wrap 16 (logior (ash ,(third a) 8) ,(third b))))))))
                 (if pair
                     (progn (push (list (first a) 16 `(wrap 16 ,(uxn-unwrap-wrap 16 pair))) out)
                            (setf tail (cddr tail)))
                     (progn (push (list (first a) 8 `(wrap 8 ,(uxn-unwrap-wrap 8 (third a)))) out)
                            (setf tail (cdr tail))))))
      (nreverse out)))

  (defun uxn-group-ram-stores (ram-writes)
    "Group chronological RAM byte writes ((addr val) ...) into one 8- or 16-bit store
     (:store width addr expr)."
    (cond ((= (length ram-writes) 1)
           (let ((a (first ram-writes)))
             (list :store 8 (first a) `(wrap 8 ,(uxn-unwrap-wrap 8 (second a))))))
          ((= (length ram-writes) 2)
           (let* ((a (first ram-writes))
                  (b (second ram-writes))
                  (pair (uxn-short-pair-expr (second a) (second b))))
             (unless pair (throw 'uxn-reject :writes))
             (list :store 16 (first a) `(wrap 16 ,(uxn-unwrap-wrap 16 pair)))))
          (t (throw 'uxn-reject :writes))))

  (defun uxn-zero-page-addr-p (addr)
    "True when RAM address ADDR wraps at 8 bits (LDZ/STZ zero-page)."
    (let ((w (uxn-unwrap-wrap 16 addr)))
      (and (consp w) (eq (car w) 'wrap) (eql (second w) 8))))

  (defun uxn-stack-leaf-only-p (expr)
    "If EXPR (unwrapping outer wrap forms) is a bare (:uxn-byte ...) or (:uxn-short ...), return it."
    (let ((u expr))
      (loop while (and (consp u) (eq (car u) 'wrap) (= (length u) 3))
            do (setq u (third u)))
      (when (and (consp u) (member (car u) '(:uxn-byte :uxn-short)))
        u)))

  (defun uxn-analyze-insn (insn)
    "Analyze Uxn DEFINSN INSN from its GUEST-WRITES semantics.
     Returns (values kind data), where KIND is :tile, :stack-op, or a rejection keyword."
    (catch 'uxn-reject
      (multiple-value-bind (w0 traps) (guest-writes insn (guest-assumptions insn) :traps t)
        (when (member :unknown traps) (throw 'uxn-reject :unknown))
        (dolist (p w0)
          (when (and (consp (car p)) (eq (caar p) :effect)
                     (member (second (car p)) '(branch-to isa.uxn:uxn-pc isa.uxn:uxn-npc)))
            (throw 'uxn-reject :control))
          (when (or (eq (car p) :unsupported) (eq (cdr p) :unknown))
            (throw 'uxn-reject :unknown))
          (when (and (consp (car p)) (eq (caar p) :effect))
            (case (second (car p))
              (mem-write nil)
              (raise (throw 'uxn-reject :trap))
              (branch-to (throw 'uxn-reject :control))
              (t (throw 'uxn-reject :io))))
          (when (and (consp (car p)) (eq (caar p) :place)
                     (not (and (consp (second (car p)))
                               (eq (car (second (car p))) :rf)
                               (member (second (second (car p))) '(isa.uxn::wsp isa.uxn::rsp)))))
            (throw 'uxn-reject :control)))
        (let* ((wsp-write (find-if (lambda (p) (equal (car p) '(:place (:rf isa.uxn::wsp)))) w0))
               (rsp-write (find-if (lambda (p) (equal (car p) '(:place (:rf isa.uxn::rsp)))) w0))
               (wst-delta (if wsp-write (or (uxn-sp-offset (cdr wsp-write) 'isa.uxn::wsp)
                                            (throw 'uxn-reject :sp))
                              0))
               (rst-delta (if rsp-write (or (uxn-sp-offset (cdr rsp-write) 'isa.uxn::rsp)
                                            (throw 'uxn-reject :sp))
                              0))
               (stk-writes nil)
               (ram-writes nil))
          (dolist (p (reverse w0))
            (when (equal (car p) '(:effect mem-write))
              (let ((mw (cdr p)))
                (unless (and (consp mw) (eq (car mw) 'mem-write) (eql (second mw) 8))
                  (throw 'uxn-reject :writes))
                (multiple-value-bind (reg idx) (uxn-mem-region (third mw))
                  (case reg
                    ((:wst :rst)
                     (let* ((sp-sym (if (eq reg :wst) 'isa.uxn::wsp 'isa.uxn::rsp))
                            (off (uxn-sp-offset idx sp-sym))
                            (val (uxn-normalize-reads (fourth mw))))
                       (unless off (throw 'uxn-reject :sp))
                       (push (list reg off val) stk-writes)))
                    (:dev (throw 'uxn-reject :io))
                    (:ram (push (list (uxn-normalize-reads idx) (uxn-normalize-reads (fourth mw)))
                                ram-writes)))))))
          (setq stk-writes (nreverse stk-writes)
                ram-writes (nreverse ram-writes))
          (when (and stk-writes ram-writes) (throw 'uxn-reject :writes))
          (let* ((pushes (uxn-group-pushes stk-writes))
                 (ram-store (when ram-writes (uxn-group-ram-stores ram-writes)))
                 (opc (logand (insn-match insn) #xff))
                 (asm (first (insn-asm insn)))
                 (keep (logbitp 7 opc)))
            (cond
              ;; Pure stack pop / no-op (POP*)
              ((and (null pushes) (null ram-store))
               (let* ((ret (logbitp 6 opc))
                      (short (logbitp 5 opc))
                      (src-stack (if ret :rst :wst))
                      (width (if short 16 8)))
                 (values :stack-op
                         (list :op (insn-name insn) :insn (insn-name insn) :asm asm
                               :kind :pop :stack src-stack :dst-stack src-stack
                               :width width :keep keep :pops (if keep 0 1) :pushes 0
                               :wst-delta wst-delta :rst-delta rst-delta
                               :input-widths (list width) :output-widths nil :outputs nil))))
              ;; RAM store tile (STA*, STZ*)
              (ram-store
               (destructuring-bind (tag sw addr val) ram-store
                 (declare (ignore tag))
                 (let* ((raw-body `(mem-write ,sw ,addr ,val :be))
                        (leaves (uxn-collect-stack-leaves raw-body))
                        (params (mapcar #'uxn-leaf-param-sym leaves))
                        (okinds (mapcar (lambda (lf) (if (eq (car lf) :uxn-byte) :u8 :u16)) leaves))
                        (iwidths (mapcar (lambda (k) (if (eq k :u8) 8 16)) okinds))
                        (subs (mapcar #'cons leaves params))
                        (raw (sublis subs raw-body :test #'equal))
                        (src-stack (if leaves (second (first leaves)) (if (logbitp 6 opc) :rst :wst)))
                        (*uwidth-leaf* (lambda (x)
                                         (let ((pos (position x params)))
                                           (cond (pos (nth pos iwidths))
                                                 ((symbolp x) (third (find x (insn-fields insn) :key #'first)))
                                                 (t nil)))))
                        (body (list 'mem-write sw (simp (sublis subs addr :test #'equal))
                                    (simp (sublis subs val :test #'equal)) :be))
                        (zp (uxn-zero-page-addr-p addr)))
                   (values :tile
                           (list :op (insn-name insn) :insn (insn-name insn) :asm asm
                                 :rkind :effect :params params :fields nil :okinds okinds
                                 :body body :raw raw :traps nil
                                 :stack src-stack :width sw :input-widths iwidths :keep keep
                                 :pops (if keep 0 (length params)) :pushes 0
                                 :wst-delta wst-delta :rst-delta rst-delta
                                 :zero-page zp)))))
              ;; Multi-push stack shuffle (DUP*, SWP*, ROT*, OVR*)
              ((> (length pushes) 1)
               (let* ((all-exprs (mapcar #'third pushes))
                      (leaves (uxn-collect-stack-leaves all-exprs))
                      (src-stack (first (first pushes)))
                      (width (second (first pushes)))
                      (iwidths (mapcar (lambda (lf) (if (eq (car lf) :uxn-byte) 8 16)) leaves))
                      (owidths (mapcar #'second pushes))
                      (outputs (mapcar (lambda (p)
                                         (let ((lf (uxn-stack-leaf-only-p (third p))))
                                           (position lf leaves :test #'equal)))
                                       pushes))
                      (kind (cond ((and (= (length leaves) 1) (= (length pushes) 2)) :dup)
                                  ((and (= (length leaves) 2) (= (length pushes) 2)) :swp)
                                  ((and (= (length leaves) 2) (= (length pushes) 3)) :ovr)
                                  ((and (= (length leaves) 3) (= (length pushes) 3)) :rot)
                                  (t (throw 'uxn-reject :writes)))))
                 (values :stack-op
                         (list :op (insn-name insn) :insn (insn-name insn) :asm asm
                               :kind kind :stack src-stack :dst-stack src-stack
                               :width width :keep keep :pops (if keep 0 (length leaves))
                               :pushes (length pushes)
                               :wst-delta wst-delta :rst-delta rst-delta
                               :input-widths iwidths :output-widths owidths :outputs outputs))))
              ;; Single-push: either NIP/STH stack op, or value/load/literal tile
              (t
               (destructuring-bind (dst-stack rw expr) (first pushes)
                 (let ((bare (uxn-stack-leaf-only-p expr)))
                   (if bare
                       ;; Pure stack transfer / drop (NIP*, STH*)
                       (let* ((src-stack (second bare))
                              (cross (not (eq src-stack dst-stack)))
                              (width (if (eq (car bare) :uxn-byte) 8 16)))
                         (values :stack-op
                                 (list :op (insn-name insn) :insn (insn-name insn) :asm asm
                                       :kind (if cross :sth :nip)
                                       :stack src-stack :dst-stack dst-stack
                                       :width width :keep keep
                                       :pops (if keep 0 (if cross 1 2)) :pushes 1
                                       :wst-delta wst-delta :rst-delta rst-delta
                                       :input-widths (if cross (list width) (list width width))
                                       :output-widths (list width)
                                       :outputs (if cross '(0) '(1)))))
                       ;; Value, RAM load, or literal tile
                       (let* ((leaves (uxn-collect-stack-leaves expr))
                              (stk-params (mapcar #'uxn-leaf-param-sym leaves))
                              (stk-kinds (mapcar (lambda (lf) (if (eq (car lf) :uxn-byte) :u8 :u16)) leaves))
                              (stk-widths (mapcar (lambda (k) (if (eq k :u8) 8 16)) stk-kinds))
                              (subs (mapcar #'cons leaves stk-params))
                              (raw-stk (sublis subs expr :test #'equal))
                              (imms (loop for f in (insn-fields insn)
                                          when (tree-has (first f) raw-stk) collect f))
                              (params (append stk-params (mapcar #'first imms)))
                              (okinds (append stk-kinds (mapcar (lambda (f) (list :field (third f))) imms)))
                              (pwidths (append stk-widths (mapcar #'third imms)))
                              (*uwidth-leaf* (lambda (x)
                                               (let ((pos (position x params)))
                                                 (and pos (nth pos pwidths)))))
                              (body (simp raw-stk)))
                         (values :tile
                                 (list :op (insn-name insn) :insn (insn-name insn) :asm asm
                                       :rkind (if (= rw 8) :u8 :u16)
                                       :params params :fields (mapcar #'first imms) :okinds okinds
                                       :body body :raw raw-stk :traps nil
                                       :stack dst-stack :width rw :input-widths stk-widths
                                       :keep (and (not (null leaves)) keep)
                                       :pops (if (or (null leaves) keep) 0 (length stk-params))
                                       :pushes 1
                                       :wst-delta wst-delta :rst-delta rst-delta
                                       :zero-page (and (mentions-p expr '(mem-read))
                                                       (null imms)
                                                       (let ((has-zp nil))
                                                         (labels ((walk (y)
                                                                    (when (consp y)
                                                                      (when (and (eq (car y) 'mem-read)
                                                                                 (uxn-zero-page-addr-p (third y)))
                                                                        (setq has-zp t))
                                                                      (unless (eq (car y) 'quote)
                                                                        (mapc #'walk (cdr y))))))
                                                           (walk expr))
                                                         has-zp)))))))))))))))

  (defun uxn-why-not (insn)
    "Return nil when Uxn instruction INSN is a value/store tile or stack op, else rejection keyword."
    (multiple-value-bind (kind data) (uxn-analyze-insn insn)
      (declare (ignore data))
      (if (member kind '(:tile :stack-op)) nil kind)))

  (defun uxn-insn-effect (insn)
    "Return (values kind descriptor) for Uxn instruction INSN (:tile or :stack-op), or nil."
    (multiple-value-bind (kind data) (uxn-analyze-insn insn)
      (when (member kind '(:tile :stack-op))
        (values kind data))))

  (defvar *uxn-tiles* nil "Cached auto-extracted Uxn host tiles.")
  (defvar *uxn-tile-index* nil "O(1) hash table mapping tile :op -> tile.")
  (defvar *uxn-stack-ops* nil "Cached auto-extracted Uxn stack-manipulation / cross-stack ops.")
  (defvar *uxn-stack-op-index* nil "O(1) hash table mapping stack-op :op -> descriptor.")

  (defun uxn-ensure-tables ()
    (unless *uxn-tiles*
      (let ((tiles nil) (sops nil)
            (tidx (make-hash-table :test 'eq))
            (sidx (make-hash-table :test 'eq)))
        (dolist (insn (isa-insn-list 'isa.uxn:uxn))
          (multiple-value-bind (kind data) (uxn-analyze-insn insn)
            (case kind
              (:tile (push data tiles) (setf (gethash (getf data :op) tidx) data))
              (:stack-op (push data sops) (setf (gethash (getf data :op) sidx) data)))))
        (setq *uxn-tiles* (nreverse tiles)
              *uxn-tile-index* tidx
              *uxn-stack-ops* (nreverse sops)
              *uxn-stack-op-index* sidx))))

  (defun uxn-tiles ()
    "Auto-extracted Uxn host tiles (value, literal, load, and RAM store instructions)."
    (uxn-ensure-tables)
    *uxn-tiles*)

  (defun uxn-tile-of (op)
    "O(1) tile lookup for Uxn tile OP."
    (uxn-ensure-tables)
    (gethash op *uxn-tile-index*))

  (defun uxn-stack-ops ()
    "Auto-extracted Uxn dual-stack manipulation and cross-stack transfer descriptors."
    (uxn-ensure-tables)
    *uxn-stack-ops*)

  (defun uxn-stack-op (op)
    "O(1) lookup for Uxn stack-op OP."
    (uxn-ensure-tables)
    (gethash op *uxn-stack-op-index*))

  (defun uxn-tile-bytes (op)
    "Encoded byte length of Uxn instruction OP (1, 2 for LIT/LITr, 3 for LIT2/LIT2r)."
    (let ((insn (find-insn 'isa.uxn:uxn op)))
      (and insn (isa.uxn:uxn-length (logand (insn-match insn) #xff)))))

  (defun uxn-tile-cost (op kind)
    "Cost of Uxn tile OP: encoded byte length (1/2/3), +1 for return stack (:rst), +2 for keep (:keep)."
    (declare (ignore kind))
    (let ((tl (or (uxn-tile-of op) (uxn-stack-op op))))
      (if tl
          (+ (or (uxn-tile-bytes op) 1)
             (if (eq (getf tl :stack) :rst) 1 0)
             (if (getf tl :keep) 2 0))
          1)))

  (defun uxn-leaf-p (expr kind leaves)
    "True when EXPR is a free Uxn operand of KIND (:u8, :u16, :i64, or (:field w)).
     Integers are not free stack leaves: they are materialized by LIT / LIT2."
    (flet ((base-leaf-p (e w)
             (let ((uw (uwidth e)))
               (and (consp e)
                    (or (member (car e) '(:reg :slot))
                        (and (eq (car e) :uxn-byte) (<= 8 w))
                        (and (eq (car e) :uxn-short) (<= 16 w))
                        (member e leaves :test #'equal))
                    (or (null uw) (<= uw w))))))
      (cond ((eq kind :u8)
             (or (base-leaf-p expr 8)
                 (and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 8)
                      (= (length expr) 3) (base-leaf-p (third expr) 64))))
            ((eq kind :u16)
             (or (base-leaf-p expr 16)
                 (and (consp expr) (eq (car expr) 'wrap) (member (second expr) '(8 16))
                      (= (length expr) 3) (base-leaf-p (third expr) 64))))
            ((eq kind :i64)
             (or (base-leaf-p expr 64)
                 (and (consp expr) (eq (car expr) 'wrap) (integerp (second expr))
                      (= (length expr) 3) (base-leaf-p (third expr) 64))))
            ((and (consp kind) (eq (car kind) :field))
             (or (and (integerp expr) (<= 0 expr) (< expr (ash 1 (second kind))))
                 (and (symbolp expr)
                      (let ((hit (assoc expr leaves)))
                        (and hit (integerp (cdr hit)) (<= (cdr hit) (second kind)))))
                 (and *field-widths* (static-field-expr-p expr *field-widths*)
                      (multiple-value-bind (lo hi) (const-range expr)
                        (and lo (>= lo 0) hi (< hi (ash 1 (second kind))))))))
            (t nil))))

  (defun uxn-operand-value (kind x)
    "Operand X as an Uxn host tile sees it for KIND."
    (cond ((eq kind :u8) `(wrap 8 ,x))
          ((eq kind :u16) `(wrap 16 ,x))
          ((eq kind :i64) `(wrap 16 ,x))
          ((and (consp kind) (eq (car kind) :field)) `(wrap ,(second kind) ,x))
          (t x)))

  (defvar *uxn-wbt8* nil)
  (defvar *uxn-wbt16* nil)

  (defun uxn-bind-target (tile var kind sub)
    "Width-enforcing bind target for Uxn (:u8 and :u16 stack values)."
    (case kind
      (:u8 (cond ((and (consp sub) (eq (car sub) :uxn-byte)) sub)
                 ((and (consp sub) (eq (car sub) :uxn-short)) :reject)
                 (t (funcall (or *uxn-wbt8* (setq *uxn-wbt8* (width-bind-target 8)))
                             tile var :i64 sub))))
      (:u16 (cond ((and (consp sub) (eq (car sub) :uxn-short)) sub)
                  ((and (consp sub) (eq (car sub) :uxn-byte)) :reject)
                  (t (funcall (or *uxn-wbt16* (setq *uxn-wbt16* (width-bind-target 16)))
                              tile var :i64 sub))))
      (t sub)))

  (defun uxn-write-kind (target)
    "Cover kind for TARGET on Uxn: :effect for stores, :u8 / :u16 by target width."
    (cond ((member (car target) '(:store :sstore)) :effect)
          ((eq (car target) :u8) :u8)
          ((eq (car target) :u16) :u16)
          ((eq (car target) :uxn-byte) :u8)
          ((eq (car target) :uxn-short) :u16)
          ((and (consp target) (integerp (third target)) (<= (third target) 8)) :u8)
          (t :u16)))

  (defun uxn-shift-neg-const (x)
    "Extract positive shift count C from (- C) or negative integer -C, else nil."
    (cond ((and (integerp x) (< x 0)) (- x))
          ((and (consp x) (eq (car x) '-) (= (length x) 2) (integerp (second x)) (> (second x) 0))
           (second x))
          (t nil)))

  (defun uxn-alternatives (expr kind)
    "Uxn algebraic alternatives connecting core forms to LIT/LIT2, SFT/SFT2, LDA2, and comparisons."
    (let ((out nil))
      (case kind
        (:u8
         (when (and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 8) (= (length expr) 3))
           (let ((inner (third expr)))
             (cond ((integerp inner) (push (logand inner #xff) out))
                   ((and (consp inner) (eq (car inner) 'b2i) (= (length inner) 2))
                    (push `(if ,(second inner) 1 0) out))
                   ((and (consp inner) (member (car inner) '(logand logior logxor)) (= (length inner) 3))
                    (push `(,(car inner) (wrap 8 ,(second inner)) (wrap 8 ,(third inner))) out))
                   ((and (consp inner) (eq (car inner) 'lognot) (= (length inner) 2))
                    (push `(logxor ,(second inner) 255) out))
                   ((and (consp inner) (eq (car inner) '-) (= (length inner) 2))
                    (push `(wrap 8 (- 0 ,(second inner))) out))
                   ((and (consp inner) (eq (car inner) 'ash) (= (length inner) 3))
                    (let ((y (second inner)) (c (third inner)))
                      (cond ((and (integerp c) (<= 0 c 7))
                             (let ((s (ash c 4)))
                               (push `(wrap 8 (ash (ash ,y (- (logand ,s 15))) (ash ,s -4))) out)))
                            ((let ((rc (uxn-shift-neg-const c)))
                               (when (and rc (<= 0 rc 7))
                                 (push `(wrap 8 (ash (ash ,y (- (logand ,rc 15))) (ash ,rc -4))) out))))))))))
         (when (consp expr)
           (case (car expr)
             (b2i (when (= (length expr) 2) (push `(if ,(second expr) 1 0) out)))
             (truncate (when (and (= (length expr) 3) (integerp (third expr)) (/= (third expr) 0))
                         (push `(if (= ,(third expr) 0) 0 (truncate ,(second expr) ,(third expr))) out)))
             (if (when (and (= (length expr) 4) (eql (third expr) 1) (eql (fourth expr) 0)
                            (consp (second expr)) (= (length (second expr)) 3))
                   (case (car (second expr))
                     (<= (push `(logxor (if (> ,(second (second expr)) ,(third (second expr))) 1 0) 1) out))
                     (>= (push `(logxor (if (< ,(second (second expr)) ,(third (second expr))) 1 0) 1) out)))))
             (ash (when (= (length expr) 3)
                    (let ((rc (uxn-shift-neg-const (third expr))))
                      (when (and rc (<= 1 rc 7))
                        (push `(wrap 8 (ash (ash ,(second expr) (- (logand ,rc 15))) (ash ,rc -4))) out))))))))
        (:u16
         (cond ((and (integerp expr) (<= 0 expr #xffff))
                (push `(logior (ash ,(ash expr -8) 8) ,(logand expr #xff)) out))
               ((and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 16) (= (length expr) 3))
                (let ((inner (third expr)))
                  (cond ((integerp inner)
                         (let ((v (logand inner #xffff)))
                           (push `(logior (ash ,(ash v -8) 8) ,(logand v #xff)) out)))
                        ((and (consp inner) (member (car inner) '(logand logior logxor)) (= (length inner) 3))
                         (push `(,(car inner) (wrap 16 ,(second inner)) (wrap 16 ,(third inner))) out))
                        ((and (consp inner) (eq (car inner) 'lognot) (= (length inner) 2))
                         (push `(logxor ,(second inner) #xffff) out))
                        ((and (consp inner) (eq (car inner) '-) (= (length inner) 2))
                         (push `(wrap 16 (- 0 ,(second inner))) out))
                        ((and (consp inner) (eq (car inner) 'ash) (= (length inner) 3))
                         (let ((y (second inner)) (c (third inner)))
                           (cond ((and (integerp c) (<= 0 c 15))
                                  (let ((s (ash c 4)))
                                    (push `(wrap 16 (ash (ash ,y (- (logand ,s 15))) (ash ,s -4))) out)))
                                 ((let ((rc (uxn-shift-neg-const c)))
                                    (when (and rc (<= 0 rc 15))
                                      (push `(wrap 16 (ash (ash ,y (- (logand ,rc 15))) (ash ,rc -4))) out))))))))))
               ((and (consp expr) (eq (car expr) 'mem-read) (eql (second expr) 16)
                     (member (fourth expr) '(:be :big nil)))
                (let ((a (third expr)))
                  (push `(logior (ash (mem-read 8 ,a nil) 8) (mem-read 8 (wrap 16 (+ ,a 1)) nil)) out)))
               ((and (consp expr) (eq (car expr) 'truncate) (= (length expr) 3)
                     (integerp (third expr)) (/= (third expr) 0))
                (push `(if (= ,(third expr) 0) 0 (truncate ,(second expr) ,(third expr))) out))
               ((and (consp expr) (eq (car expr) 'ash) (= (length expr) 3))
                (let ((rc (uxn-shift-neg-const (third expr))))
                  (when (and rc (<= 1 rc 15))
                    (push `(wrap 16 (ash (ash ,(second expr) (- (logand ,rc 15))) (ash ,rc -4))) out)))))))
      (nreverse out)))

  (defun uxn-plan-ops (plan &optional kind)
    "Flatten a covered Uxn PLAN in left-to-right stack push order:
     ((:push leaf kind) ... (op field-val ...) ...)."
    (if (eq (car plan) :leaf)
        (list (list :push (second plan) kind))
        (let ((code nil) (imms nil))
          (loop for k in (fourth plan) for sp in (nthcdr 4 plan)
                do (if (and (consp k) (eq (car k) :field))
                       (push (second sp) imms)
                       (setq code (append code
                                          (if (eq (car sp) :leaf)
                                              (list (list :push (second sp) k))
                                              (uxn-plan-ops sp k))))))
          (append code (list (cons (second plan) (nreverse imms)))))))

  (defun uxn-host ()
    "Host table plist (tile.lisp) for Uxn."
    (list :tiles #'uxn-tiles
          :leaf-p #'uxn-leaf-p
          :cost #'uxn-tile-cost
          :operand #'uxn-operand-value
          :bind-target #'uxn-bind-target
          :write-kind #'uxn-write-kind
          :alternatives #'uxn-alternatives
          :tile-bytes #'uxn-tile-bytes
          :stack-ops #'uxn-stack-ops
          :stacks '((:wst :sp isa.uxn::wsp :base #x100000 :bytes 256)
                    (:rst :sp isa.uxn::rsp :base #x100100 :bytes 256))
          :memory '(:order :be :read mem-read :write mem-write :address-width 16)))

  (define-isel-host :uxn
    :tiles uxn-tiles
    :leaf-p uxn-leaf-p
    :cost uxn-tile-cost
    :operand uxn-operand-value
    :bind-target uxn-bind-target
    :write-kind uxn-write-kind
    :alternatives uxn-alternatives
    :tile-bytes uxn-tile-bytes
    :stack-ops uxn-stack-ops
    :stacks ((:wst :sp isa.uxn::wsp :base #x100000 :bytes 256)
             (:rst :sp isa.uxn::rsp :base #x100100 :bytes 256))
    :memory (:order :be :read mem-read :write mem-write :address-width 16)))
