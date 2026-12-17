;;;; The A64 emitter's composite forms (src/rec/emita64.lisp), word by word: a linked exit and epilogue, a byte-swapped halfword store (REV16 into
;;;; X17, STRH) and the shifts by a 7-bit amount (LSLV or LSRV into X17, UBFX X16 of the amount's bit 6, SUB 1, AND).
;;;; The words were read back with llvm-mc -disassemble -triple=aarch64 when this golden was made.
(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((*rec-regmap* (guest-regmap :ppu)))
    (check-regmap)
    (unless (and (rec-a64-p)
                 (equal (regmap-numbers :membase) '(20))
                 (equal (regmap-numbers :context) '(19))
                 (equal (regmap-numbers :gpr-alias) '(21 22 23 24 25 26 27 28))
                 (equal (regmap-numbers :scratch) '(8 9 10 11 12 13 14 15 1 2 3 4 5 6 7)))
      (error "unexpected derived ppca64m regmap: ~S" *rec-regmap*))
    (dolist (role '(:membase :context :gpr-alias :scratch))
      (dolist (n (regmap-numbers-opt role))
        (when (member n '(0 16 17 18 29 30 31))
          (error "ppca64m placed fixed/reserved/own A64 register ~D in ~S" n role))))))

(defun a64emit-words (from)
  (loop for p from from below *rec-pos* by 4
        do (format t "~8,'0X~%" (logior (aref *rec-code* p) (ash (aref *rec-code* (+ p 1)) 8)
                                        (ash (aref *rec-code* (+ p 2)) 16) (ash (aref *rec-code* (+ p 3)) 24)))))
(rec-begin-insn)
(let ((p *rec-pos*))
  (format t "sth: REV16 W17, W9; STRH W17, [X20, W10, UXTW]~%")
  (rec-a64-rev16 17 9)
  (rec-a64-mem 0 16 17 10)
  (a64emit-words p))
(let ((p *rec-pos*))
  (format t "sld X11 = X9 << X10's low 7 bits~%")
  (rec-a64-shift7 1 11 9 10)
  (a64emit-words p))
(let ((p *rec-pos*))
  (format t "srd X9 = X9 >> X10's low 7 bits (the result over its source)~%")
  (rec-a64-shift7 0 9 9 10)
  (a64emit-words p))
(setq *rec-pc-bytes* 8 *rec-pc-at* 512 *rec-npc-at* 520 *rec-chain* 1 *rec-cell-now* 0 *rec-native-before* 3
      *rec-chain-guard* -1 *rec-cell-per-inst* 0 *rec-exit* 0)
(let ((p *rec-pos*))
  (format t "a linked block's exit, 5 instructions, 3 native: the record's sums, the cell, its tests, the jump on~%")
  (rec-emit-link 5 5)
  (a64emit-words p))
(let ((p *rec-pos*))
  (format t "the linked epilogue: W0 += the record's total~%")
  (rec-emit-epilogue)
  (a64emit-words p))

;; Expected words checked with llvm-mc -triple=aarch64 -show-encoding (23.1.6).
;; Check the actual generator path too. Give the two leaves known aliases, so only CMP and CSET remain.
(defmacro a64emit-compare (name width)
  (let* ((tile (a64-comparison name width))
         (plan `(:op ,(getf tile :op) :i64 (:i64 :i64) (:leaf (:reg 0)) (:leaf (:reg 1)))))
    (multiple-value-bind (forms result vars) (gen-plan plan :i64 11)
      (declare (ignore result))
      `(let ,(loop for binding in vars collect (list (car binding) 0))
         ,@forms))))

(defun a64emit-check (from expected)
  (unless (= *rec-pos* (+ from (* 4 (length expected)))) (error "wrong A64 word count"))
  (loop for p from from by 4 for word in expected
        do (dotimes (j 4)
             (unless (= (aref *rec-code* (+ p j)) (ldb (byte 8 (* 8 j)) word))
               (error "expected A64 word ~X at ~D" word p)))))

(let ((p *rec-pos*))
  (rec-mov 4 4)
  (rec-mov 4 3)
  (rec-mov-imm 4 0)
  (rec-mov-imm 4 #xffffffffffffffff)
  (rec-mov-imm 4 #xffff1234fffffffe)
  (a64emit-check p '(#xaa0303e4 #xd2e00004 #x92e00004 #x92800024 #xf2c24684)))

;; X16 holds the value. Neither a far nor an unaligned store can also use X16 for the offset.
(let ((p *rec-pos*))
  (rec-a64-ctx 8 0 16 65536)
  (rec-state-out 3 9 9)
  (a64emit-check p '(#xd2a00031 #xf8316a70 #xd3402130 #xd2800071 #x78316a70)))

(setf (aref *rec-alias* 0) 9 (aref *rec-alias* 1) 10)
(let ((p *rec-pos*))
  (a64emit-compare :lt 32)
  (a64emit-compare :ltu 64)
  (a64emit-compare :eq 64)
  (a64emit-check p '(#x6b0a013f #x9a9fa7eb #xeb0a013f #x9a9f27eb #xeb0a013f #x9a9f17eb)))

;; The length of a tile as the cover sees it (isel::a64-tile-bytes, the last rule of a tie: its forms times
;; A64's fixed length, the :insn-bytes of src/isa/a64's DEFCONTROL) is the length gen-plan writes for it: a form,
;; a comparison and its CSET, a load, a byte-swapped store (REV16, STRH) and a shift by 7 bits (4 forms).
(defmacro a64emit-tile-bytes ()
  `(progn
     ,@(loop for (op kind okinds) in `(("add-addsub-shift-64" :i64 (:i64 :i64))
                                       (,(getf (a64-comparison :ltu 64) :op) :i64 (:i64 :i64))
                                       ((:mem :load 32) :i64 (:i64))
                                       ((:mem :store-swap 16) :effect (:i64 :i64))
                                       ((:shift7 :left) :i64 (:i64 :i64)))
             collect (let ((plan `(:op ,op ,kind ,okinds ,@(loop for i below (length okinds) collect `(:leaf (:reg ,i)))))
                           (n (isel::a64-tile-bytes op)))
                       (multiple-value-bind (forms result vars) (gen-plan plan kind (if (eq kind :effect) 255 11))
                         (declare (ignore result))
                         `(let ((p *rec-pos*))
                            (rec-begin-insn)
                            (let ,(loop for b in vars collect (list (car b) 0)) ,@forms)
                            (unless (= (- *rec-pos* p) ,n)
                              (error ,(format nil "A64 tile ~S: gen-plan wrote ~~D bytes, its :tile-bytes ~D" op n)
                                     (- *rec-pos* p)))))))))
(setf (aref *rec-alias* 0) 9 (aref *rec-alias* 1) 10)
(a64emit-tile-bytes)

;; Vector and scalar-FP A64 glue & derived NEON/FP forms: verify exact encoding words and decode round-trip.
(let ((p *rec-pos*))
  (rec-vmov 3 3)                             ; no-op
  (rec-vmov 3 5)                             ; ORR V3.16B, V5.16B, V5.16B
  (rec-g2v 4 9)                              ; FMOV D4, X9 (proved :gpr-to-v128)
  (rec-f2g 32 10 2)                          ; FMOV W10, S2
  (rec-f2g 64 11 6)                          ; FMOV X11, D6
  (rec-a64-vctx 1 2 64)                      ; LDR Q2, [X19, #64]
  (rec-a64-vctx 0 7 80)                      ; STR Q7, [X19, #80]
  (rec-a64-vmem 1 1 12)                      ; LDR Q1, [X20, W12, UXTW]
  (rec-a64-vmem 0 1 12)                      ; STR Q1, [X20, W12, UXTW]
  (a64emit-check p '(#x4ea51ca3 #x9e670124 #x1e26004a #x9e6600cb
                     #x3dc01262 #x3d801667 #x3cec4a81 #x3cac4a81)))

;; Verify gen-plan on derived NEON 3-address, NEON tied (MLA), scalar FP, and scalar FP compare (:fcc).
(defmacro a64emit-vec-plans ()
  (let* ((p-add '(:op "add-advsimd-single-simd/q1-s2" :v128 (:v128 :v128)
                  (:leaf (:reg 0)) (:leaf (:reg 1))))
         (p-mla '(:op "mla-advsimd-vec/q1-s2" :v128 (:v128 :v128 :v128)
                  (:leaf (:reg 0)) (:leaf (:reg 1)) (:leaf (:reg 2))))
         (p-fadd '(:op "fadd-float/ft1" :f64 (:f64 :f64)
                   (:leaf (:fpr 0)) (:leaf (:fpr 1))))
         (p-fcmp '(:op (:fcc :f64 eq :cset) :i64 (:f64 :f64)
                   (:leaf (:fpr 0)) (:leaf (:fpr 1)))))
    (multiple-value-bind (f1 r1 v1) (gen-plan p-add :v128 24)
      (declare (ignore r1))
      (multiple-value-bind (f2 r2 v2) (gen-plan p-mla :v128 25)
        (declare (ignore r2))
        (multiple-value-bind (f3 r3 v3) (gen-plan p-fadd :f64 9)
          (declare (ignore r3))
          (multiple-value-bind (f4 r4 v4) (gen-plan p-fcmp :i64 10)
            (declare (ignore r4))
            `(progn
               (rec-begin-insn) (rec-vec-begin)
               (let ,(loop for b in v1 collect (list (car b) 0)) ,@f1)
               (rec-begin-insn) (rec-vec-begin)
               (let ,(loop for b in v2 collect (list (car b) 0)) ,@f2)
               (rec-begin-insn) (rec-vec-begin)
               (let ,(loop for b in v3 collect (list (car b) 0)) ,@f3)
               (rec-begin-insn) (rec-vec-begin)
               (let ,(loop for b in v4 collect (list (car b) 0)) ,@f4))))))))

;; Pin SPU-like 128-bit aliases V24=g0, V25=g1, V26=g2 and verify every emitted word decodes in isa.a64.
(setq *rec-gpr-bytes* 16 *rec-gpr-base* 0 *rec-fpr-base* 256)
(setf (aref *rec-valias* 0) 24 (aref *rec-valias* 1) 25 (aref *rec-valias* 2) 26
      *rec-valias-mask* (logior (ash 1 24) (ash 1 25) (ash 1 26)))
(let ((p *rec-pos*))
  (a64emit-vec-plans)
  (let ((n (floor (- *rec-pos* p) 4)) (bad 0))
    (loop for off from p below *rec-pos* by 4
          do (let ((w (logior (aref *rec-code* off) (ash (aref *rec-code* (+ off 1)) 8)
                              (ash (aref *rec-code* (+ off 2)) 16) (ash (aref *rec-code* (+ off 3)) 24))))
               (when (< (isa.a64::a64-decode w) 0) (incf bad))))
    (unless (and (> n 0) (= bad 0))
      (error "a64emit vec/fp plans: ~D words, ~D failed decode" n bad))))

;; Verify PC-relative 128-bit literal pool (LDR Qt, #imm19 + NOP alignment + pool flush) executes bit-exact in isa.a64.
(setq *rec-chain* 0 *rec-valias-n* 0 *rec-valias-slots* 0 *rec-valias-mask* 0)
(dotimes (g *rec-gprs-held*) (setf (aref *rec-alias* g) +no-reg+))
(let* ((entry (rec-emit-prologue))
       (r (progn (rec-begin-insn) (rec-vec-begin)
                 (rec-vconst-in #x1122334455667788 #x99AABBCCDDEEFF00))))
  (rec-a64-vctx 0 r 0)
  (rec-emit-end 0 1 t)
  (let* ((a64 (isa.a64:make-a64))
         (code-base #x10000) (ctx-base #x20000) (sp-base #x40000) (ret-pc #x80000))
    (host-wmem-reserve 39)
    (dotimes (i *rec-pos*)
      (with-isa (isa.a64::a64) (set-mem 8 (+ code-base i) (aref *rec-code* i))))
    (setf (aref (isa.a64:a64-x a64) 0) ctx-base
          (aref (isa.a64:a64-x a64) 30) ret-pc
          (aref (isa.a64:a64-x a64) 31) sp-base
          (isa.a64:a64-pc a64) (+ code-base entry))
    (isa.a64:a64-run a64 ret-pc 1000)
    (unless (= (isa.a64:a64-pc a64) ret-pc)
      (error "literal pool block did not return (pc=~X exc=~D)" (isa.a64:a64-pc a64) (isa.a64:a64-exc a64)))
    (let ((got (with-isa (isa.a64::a64) (mem 128 ctx-base))))
      (unless (= got (logior (ash #x1122334455667788 64) #x99AABBCCDDEEFF00))
        (error "literal pool mismatch: got ~32,'0X" got)))))

;; The price of each A64 tile as the cover sees it (isel::a64-cost) is the price of the words that gen-plan
;; writes for it: each word decoded, priced by A64's cost model (isel::a64-form-units). The length
;; (isel::a64-tile-bytes) is the length written. The operands are registers that hold their values (GPR and V
;; aliases, a tied V operand in a temporary) or an immediate, and the words count from the tile's first form, so a
;; copy or a load of an operand is not the tile's. Not checked: a call and an :smem access (no known length), the
;; carry-chain and EXTR search tiles (gen-plan writes no such node), and the V-hosted scalar FP tiles (their
;; operands are loaded from state; their :xmm forms are checked).
(defun a64emit-written-units (from)
  "the price of the A64 words written from FROM: each word decoded, priced by A64's cost model"
  (let ((sum 0) (insns (core::isa-insn-list 'isa.a64::a64)))
    (loop for p from from below *rec-pos* by 4
          do (let* ((w (logior (aref *rec-code* p) (ash (aref *rec-code* (+ p 1)) 8)
                               (ash (aref *rec-code* (+ p 2)) 16) (ash (aref *rec-code* (+ p 3)) 24)))
                    (i (isa.a64::a64-decode w)))
               (when (< i 0) (error "A64 word ~8,'0X does not decode" w))
               (incf sum (isel::a64-form-units (core::insn-name (nth i insns))))))
    sum))

(defun a64emit-checked-tile-p (tl)
  (let ((op (getf tl :op)))
    (and (not (and (consp op) (member (car op) '(:smem :call :cf-chain :dshift))))
         (not (member (getf tl :rkind) '(:f32 :f64 :space)))
         (notany (lambda (k) (member k '(:f32 :f64 :space))) (getf tl :okinds)))))

(defmacro a64emit-tile-prices ()
  (let ((n 0) (skip 0))
    `(progn
       ,@(loop for tl in (isel::a64-tiles)
               when (a64emit-checked-tile-p tl)
                 collect (let* ((op (getf tl :op)) (kind (getf tl :rkind)) (okinds (getf tl :okinds))
                                (plan `(:op ,op ,kind ,okinds
                                            ,@(loop for k in okinds for i from 0
                                                    collect (cond ((consp k) '(:leaf 1))
                                                                  ((and (= i 0) (getf tl :tied) (eq k :v128))
                                                                   '(:leaf (:reg 3)))
                                                                  (t `(:leaf (:reg ,i)))))))
                                (units (isel::a64-cost op kind))
                                (bytes (isel::a64-tile-bytes op)))
                           (incf n)
                           (multiple-value-bind (forms result vars) (gen-plan plan kind 255)
                             (declare (ignore result))
                             ;; each operand leaf is one form, and gen-plan writes the operands first
                             `(let ((p0 *rec-pos*) (p 0))
                                (rec-begin-insn) (rec-vec-begin)
                                (let ,(loop for b in vars collect (list (car b) 0))
                                  ,@(subseq forms 0 (length okinds))
                                  (setq p *rec-pos*)
                                  ,@(nthcdr (length okinds) forms))
                                (let ((u (a64emit-written-units p)) (b (- *rec-pos* p)))
                                  (unless (and (= u ,units) (= b ,bytes))
                                    (error ,(format nil "A64 tile ~S: gen-plan wrote ~~D bytes, ~~D units; the cover ~
                                                         counts ~D bytes, ~D units" op bytes units)
                                           b u)))
                                (setq *rec-pos* p0))))
               else do (incf skip))
       (format t "A64 tiles priced as written: ~D, not checked: ~D~%" ,n ,skip))))

(setq *rec-gpr-bytes* 16 *rec-gpr-base* 0 *rec-fpr-base* 256)
(setf (aref *rec-alias* 0) 9 (aref *rec-alias* 1) 10 (aref *rec-alias* 2) 12 (aref *rec-alias* 3) 13)
(setf (aref *rec-valias* 0) 24 (aref *rec-valias* 1) 25 (aref *rec-valias* 2) 26
      *rec-valias-mask* (logior (ash 1 24) (ash 1 25) (ash 1 26)))
(a64emit-tile-prices)

;; The copy of a tied operand is a price of where the operand lives (gen.lisp, "tied copies"), not of the tile.
;; Each tied V tile again, its tied operand now the alias of a guest register that lives on after it (guest
;; register 0, V24; the result in no alias): gen-plan copies the alias into the result's register before the
;; form, so what it writes is the tile's price and one copy at the host's price of it (COPY-UNITS), the
;; price that the placement uses.
(defmacro a64emit-tied-copies ()
  (let ((n 0) (copy (copy-units :v128)))
    `(progn
       ,@(loop for tl in (isel::a64-tiles)
               when (and (a64emit-checked-tile-p tl) (getf tl :tied) (eq (first (getf tl :okinds)) :v128))
                 collect (let* ((op (getf tl :op)) (kind (getf tl :rkind)) (okinds (getf tl :okinds))
                                (plan `(:op ,op ,kind ,okinds
                                            ,@(loop for k in okinds for i from 0
                                                    collect (if (consp k) '(:leaf 1) `(:leaf (:reg ,i))))))
                                (units (+ (isel::a64-cost op kind) copy))
                                (bytes (+ (isel::a64-tile-bytes op) 4)))
                           (unless (eql (tied-operand plan) 0)
                             (error "A64 tile ~S is :tied, and TIED-OPERAND does not name its first operand" op))
                           (incf n)
                           (multiple-value-bind (forms result vars) (gen-plan plan kind 255)
                             (declare (ignore result))
                             `(let ((p0 *rec-pos*) (p 0))
                                (rec-begin-insn) (rec-vec-begin)
                                (let ,(loop for b in vars collect (list (car b) 0))
                                  ,@(subseq forms 0 (length okinds))
                                  (setq p *rec-pos*)
                                  ,@(nthcdr (length okinds) forms))
                                (let ((u (a64emit-written-units p)) (b (- *rec-pos* p)))
                                  (unless (and (= u ,units) (= b ,bytes))
                                    (error ,(format nil "A64 tile ~S, tied operand in a live alias: gen-plan wrote ~~D ~
                                                         bytes, ~~D units; the tile and its copy count ~D bytes, ~D units"
                                                    op bytes units)
                                           b u)))
                                (setq *rec-pos* p0)))))
       (format t "A64 tied V tiles with the operand in a live alias, priced as written with one copy of ~D units: ~D~%"
               ,copy ,n))))

(a64emit-tied-copies)
