;;;; sm6x-emit.lisp - scheduled run-time emitter of Pascal SASS (SM60/SM61) over sasssch.lisp's scoreboard.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The SASS-* functions of sm89-emit.lisp, for the 64-bit words of SM53's encodings (SM6X-W): three to a 32-byte
;;;; bundle behind a scheduling word (SASS-WORD lays them out). What Pascal has no instruction for is a short sequence here: a 32-bit product is
;;;; three XMADs, a compare of high words joins the low ones' through the predicate combine, FRND is an F2F.
;;;;
;;;; Latencies: 6 cycles for a register, 13 for a predicate or the carry flag, and at least 2 before an instruction
;;;; that waits for a barrier (as nouveau schedules GM107, from memory: unverified). nvrm_exec_hw's kernels run with
;;;; them on a GTX 1050. Everything else (S2R, IMUL, POPC, FLO, RRO, conversions, MUFU, F64, memory) is of variable
;;;; latency: it writes under barrier 0 and reads its sources under barrier 1.

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+sass-max-scope+ sass-mov-i sass-mov-c sass-mov-r sass-s2r sass-iadd3 sass-imad sass-imul-hi sass-lop3
            sass-shf sass-isetp sass-isetp-imm sass-sel sass-plop3 sass-popc sass-flo
            sass-fadd sass-fmul sass-ffma sass-fmnmx sass-fsetp sass-dsetp sass-mufu sass-sincos sass-ex2 sass-frnd
            sass-f2f sass-f2i sass-i2f sass-dadd sass-dmul sass-dfma sass-ldg sass-stg sass-atomg sass-barrier sass-exit
            sass-scope-open sass-scope-close sass-branch sass-patch-scope sass-patch-branch sass-loop-close
            sass-dwords sass-word)
          :isa.nvsass)

  (defun %sm6x-field-default (name)
    "a field no caller names: PT for a predicate, a move's four bytes, the condition code's \"true\""
    (let ((s (symbol-name name)))
      (cond ((member s '("PRED" "PRED-D" "PRED-DN" "PRED-S" "PRED-A" "PRED-B" "PRED-C") :test #'string=) 7)
            ((member s '("MASK" "CC-TEST") :test #'string=) #xF)
            (t 0)))))

(defmacro sm6x-w (name &rest fields)
  "The 64-bit word of instruction NAME with FIELDS, a plist by the names of its encoding (gen/sm53-enc.lisp)."
  (let* ((i (or (find name (isa-insn-list 'sm53) :key #'insn-name) (error "sm6x-w: no instruction ~S" name)))
         (given (loop for (k v) on fields by #'cddr collect (cons (symbol-name k) v)))
         (fixed (insn-match i))
         (terms nil))
    (dolist (g given)
      (unless (sm53-field-p name (car g)) (error "sm6x-w: ~S has no field ~A" name (car g))))
    (dolist (f (insn-fields i))
      (let* ((g (assoc (symbol-name (first f)) given :test #'string=))
             (v (if g (cdr g) (if (and (member name *sm53-unguarded*) (string= (symbol-name (first f)) "PRED"))
                                  0
                                  (%sm6x-field-default (first f)))))
             (mask (1- (ash 1 (third f)))))
        (if (integerp v)
            (setq fixed (logior fixed (ash (logand v mask) (second f))))
            (push `(ash (the u64 (logand (the u64 ,v) ,mask)) ,(second f)) terms))))
    `(the u64 (logior ,fixed ,@(nreverse terms)))))

(defconstant +sm6x-nop+ (sm6x-w nop))
(defconstant +sm6x-idle+ #x007EF "the scheduling of a NOP that fills a bundle: stall 15, no barrier")

(defun sm6x-ctrl21 (stall wr-bar rd-bar wait-mask)
  "An instruction's 21 bits of the scheduling word: the stall, the barriers it sets and those it waits for"
  (declare (type u32 stall wr-bar rd-bar wait-mask))
  (logior (logand stall #xF) (ash (logand wr-bar 7) 5) (ash (logand rd-bar 7) 8) (ash (logand wait-mask #x3F) 11)))

(defconstant +sass-max-scope+ 8 "nested scopes: each takes an SSY and a divergence entry of the warp's 16-entry stack")

(defun sass-emit64 (w stall wr-bar rd-bar wait-mask)
  "Append instruction W with its scheduling control -> instruction index."
  (declare (type u64 w) (type u32 stall wr-bar rd-bar wait-mask))
  (sass-put w (wrap 64 (sm6x-ctrl21 stall wr-bar rd-bar wait-mask))))

(defun sass-emit-reg (rd w wide-d r1 r2 r3 r1-w r2-w r3-w bar-p)
  "Append W, which writes RD from R1, R2 and R3, with a variable latency when BAR-P."
  (declare (type u32 rd wide-d r1 r2 r3 r1-w r2-w r3-w bar-p) (type u64 w))
  (let ((wt (sass-wait-regs r1 r2 r3 r1-w r2-w r3-w 1 rd wide-d 7 7)))
    (declare (type u32 wt))
    (sass-touch-gpr rd wide-d)
    (if (= bar-p 0)
        (sass-emit64 w 6 7 7 wt)
        (progn (sass-emit64 w 2 0 1 wt)
               (sass-note-wr rd wide-d)
               (setq *sass-wr-pending* 1)
               (sass-note-rd))))
  1)

(defmacro sm6x-reg-op (rd (name &rest fields) &key (wide-d 0) (r1 +sass-rz+) (r2 +sass-rz+) (r3 +sass-rz+)
                                                 (r1-w 0) (r2-w 0) (r3-w 0) (bar-p 0))
  `(sass-emit-reg ,rd (sm6x-w ,name ,@fields) ,wide-d ,r1 ,r2 ,r3 ,r1-w ,r2-w ,r3-w ,bar-p))

;;; ---- Moves and system registers ---------------------------------------------

(defun sass-mov-i (rd imm32)
  (declare (type u32 rd imm32))
  (sm6x-reg-op rd (mov32i :rd rd :imm32 imm32)))

(defun sass-mov-c (rd bank byte-off)
  "RD = c[BANK][BYTE-OFF]"
  (declare (type u32 rd bank byte-off))
  (sm6x-reg-op rd (mov-c :rd rd :cbuf-bank bank :cbuf-offset (ash byte-off -2))))

(defun sass-mov-r (rd rs)
  (declare (type u32 rd rs))
  (when (= rd rs) (return-from sass-mov-r 0))
  (sm6x-reg-op rd (mov-r :rd rd :rb rs) :r1 rs))

(defun sass-s2r (rd sr)
  (declare (type u32 rd sr))
  (sm6x-reg-op rd (s2r :rd rd :sr sr) :bar-p 1))

;;; ---- Integers -----------------------------------------------------------------

(defun sass-iadd3-raw (rd ra rb b-neg carry-out-p carry-in-p)
  (declare (type u32 rd ra rb b-neg carry-out-p carry-in-p))
  (sass-touch-gpr rd 0)
  (let ((wt (sass-wait-regs ra rb +sass-rz+ 0 0 0 1 rd 0 7 7)))
    (declare (type u32 wt))
    (sass-emit64 (sm6x-w iadd-r :rd rd :ra ra :rb rb :avg b-neg :cc carry-out-p :x carry-in-p)
                 (if (/= carry-out-p 0) 13 6) 7 7 wt)))

(defmacro sass-iadd3 (rd ra rb &key (b-neg 0) (carry-out 0) (carry-in 0))
  "RD = RA + RB, or RA - RB with B-NEG; CARRY-OUT writes and CARRY-IN adds the carry between two halves."
  `(sass-iadd3-raw ,rd ,ra ,rb ,b-neg ,carry-out ,carry-in))

(defun sass-imad (rd ra rb rc)
  "RD = RA * RB + RC, the low word. RD is none of RA and RB."
  (declare (type u32 rd ra rb rc))
  (when (and (/= rd +sass-rz+) (or (= rd ra) (= rd rb)))
    (return-from sass-imad (sass-refuse 2)))
  (sm6x-reg-op rd (xmad-r :rd rd :ra ra :rb rb :rc rc) :r1 ra :r2 rb :r3 rc)
  (sm6x-reg-op rd (xmad-r :rd rd :ra ra :rb rb :rc rd :half-a 1 :psl 1) :r1 ra :r2 rb :r3 rd)
  (sm6x-reg-op rd (xmad-r :rd rd :ra ra :rb rb :rc rd :half-b 1 :psl 1) :r1 ra :r2 rb :r3 rd))

(defun sass-imul-hi (rd ra rb)
  "RD = the high word of the unsigned RA * RB"
  (declare (type u32 rd ra rb))
  (sm6x-reg-op rd (imul-r :rd rd :ra ra :rb rb :hi 1) :r1 ra :r2 rb :bar-p 1))

(defun sass-lop3 (rd ra rb rc lut)
  (declare (type u32 rd ra rb rc lut))
  (sm6x-reg-op rd (lop3-r :rd rd :ra ra :rb rb :rc rc :lut lut) :r1 ra :r2 rb :r3 rc))

(defun sass-shf-raw (rd ra rb rc right dtype hi w)
  (declare (type u32 rd ra rb rc right dtype hi w))
  (let ((sgn (if (= dtype 2) 1 0)))
    (declare (type u32 sgn))
    (cond
      ((and (= right 0) (= rc +sass-rz+) (= hi 0))
       (sm6x-reg-op rd (shl-r :rd rd :ra ra :rb rb :w w) :r1 ra :r2 rb))
      ((and (= right 0) (= hi 1))
       (sm6x-reg-op rd (shf-lr :rd rd :ra ra :rb rb :rc rc :w w) :r1 ra :r2 rb :r3 rc))
      ((and (= right 1) (= hi 1))
       (sm6x-reg-op rd (shr-r :rd rd :ra rc :rb rb :w w :signed sgn) :r1 rc :r2 rb))
      ((and (= right 1) (= rc +sass-rz+))
       (sm6x-reg-op rd (shr-r :rd rd :ra ra :rb rb :w w :signed sgn) :r1 ra :r2 rb))
      ((= right 1)
       (sm6x-reg-op rd (shf-rr :rd rd :ra ra :rb rb :rc rc :w w) :r1 ra :r2 rb :r3 rc))
      (t (sass-refuse 2)))))

(defmacro sass-shf (rd ra rb rc right dtype &key (hi 0) (w 0))
  "The pair RC:RA shifted by RB: RIGHT, DTYPE (2 S32, 3 U32), the HI word of the result, W the count modulo 32."
  `(sass-shf-raw ,rd ,ra ,rb ,rc ,right ,dtype ,hi ,w))

(defun sass-isetp-op (pd cmp signed ra rb bop pa)
  "PD = (RA CMP RB) and (BOP 0) or or (BOP 1) PA"
  (declare (type u32 pd cmp signed ra rb bop pa))
  (let ((wt (sass-wait-regs ra rb +sass-rz+ 0 0 0 0 +sass-rz+ 0 pa pd)))
    (declare (type u32 wt))
    (sass-emit64 (sm6x-w isetp-r :pred-d pd :cmp cmp :signed signed :ra ra :rb rb :bop bop :pred-s pa) 13 7 7 wt)))

(defun sass-isetp-raw (pd cmp signed ra rb ex plo)
  (declare (type u32 pd cmp signed ra rb ex plo))
  (cond ((= ex 0) (sass-isetp-op pd cmp signed ra rb 0 +sass-pt+))
        ((= cmp 2) (sass-isetp-op pd 2 0 ra rb 0 plo))
        ((= cmp 5) (sass-isetp-op pd 5 0 ra rb 1 plo))
        ;; less: the high words are less, or they are equal and the low compare holds
        (t (sass-isetp-op +sass-p0+ 2 0 ra rb 0 plo)
           (sass-isetp-op pd 1 signed ra rb 1 +sass-p0+))))

(defmacro sass-isetp (pd cmp signed ra rb &key (ex 0) (plo 7))
  "PD = RA CMP RB (1 lt, 2 eq, 3 le, 5 ne). EX compares high words, PLO the compare of the low ones."
  `(sass-isetp-raw ,pd ,cmp ,signed ,ra ,rb ,ex ,plo))

(defun sass-isetp-imm (pd cmp signed ra imm32)
  "PD = RA CMP IMM32, which fits 20 signed bits"
  (declare (type u32 pd cmp signed ra imm32))
  (when (/= (wrap 32 (sext 20 (logand imm32 #xFFFFF))) imm32)
    (return-from sass-isetp-imm (sass-refuse 2)))
  (let ((wt (sass-wait-regs ra +sass-rz+ +sass-rz+ 0 0 0 0 +sass-rz+ 0 7 pd)))
    (declare (type u32 wt))
    (sass-emit64 (sm6x-w isetp-i :pred-d pd :cmp cmp :signed signed :ra ra :imm-sign (bit-at imm32 19)
                         :imm (logand imm32 #x7FFFF))
                 13 7 7 wt)))

(defun sass-sel (rd ra rb pred-s)
  "RD = PRED-S ? RA : RB"
  (declare (type u32 rd ra rb pred-s))
  (sass-touch-gpr rd 0)
  (let ((wt (sass-wait-regs ra rb +sass-rz+ 0 0 0 1 rd 0 pred-s 7)))
    (declare (type u32 wt))
    (sass-emit64 (sm6x-w sel-r :rd rd :ra ra :rb rb :pred-s pred-s) 6 7 7 wt)))

(defun sass-plop3 (pd pa pb lut8)
  "PD = the truth table LUT8 of PA and PB (#xF0 PA, #x0F not PA, #xC0 and, #xFC or, #x3C xor)"
  (declare (type u32 pd pa pb lut8))
  (let ((op (case lut8 (#xFC 1) (#x3C 2) (t 0)))
        (pb2 (if (or (= lut8 #xF0) (= lut8 #x0F)) +sass-pt+ pb))
        (inv (if (= lut8 #x0F) 1 0))
        (wt (sass-wait-regs +sass-rz+ +sass-rz+ +sass-rz+ 0 0 0 0 +sass-rz+ 0 pa pd)))
    (declare (type u32 op pb2 inv wt))
    (unless (or (= lut8 #xF0) (= lut8 #x0F) (= lut8 #xC0) (= lut8 #xFC) (= lut8 #x3C))
      (return-from sass-plop3 (sass-refuse 2)))
    (when (= (sass-pred-waits-p pb) 1)
      (setq wt (sass-flush)))
    (sass-emit64 (sm6x-w psetp :pred-d pd :pred-a pa :pred-a-not inv :pred-b pb2 :bop-ab op) 13 7 7 wt)))

(defun sass-popc (rd rb)
  (declare (type u32 rd rb))
  (sm6x-reg-op rd (popc-r :rd rd :rb rb) :r1 rb :bar-p 1))

(defun sass-flo (rd rb)
  "RD = the leading zeros of RB, or -1 for 0"
  (declare (type u32 rd rb))
  (sm6x-reg-op rd (flo-r :rd rd :rb rb :sh 1) :r1 rb :bar-p 1))

;;; ---- Floats (a size code: 1 F16, 2 F32 or a word, 3 F64 or a pair) --------------

(defun sass-fadd (rd ra rb b-neg)
  (declare (type u32 rd ra rb b-neg))
  (sm6x-reg-op rd (fadd-r :rd rd :ra ra :rb rb :neg-b b-neg) :r1 ra :r2 rb))

(defun sass-fmul (rd ra rb stall)
  (declare (type u32 rd ra rb stall) (ignore stall))
  (sm6x-reg-op rd (fmul-r :rd rd :ra ra :rb rb) :r1 ra :r2 rb))

(defun sass-ffma (rd ra rb rc)
  (declare (type u32 rd ra rb rc))
  (sm6x-reg-op rd (ffma-r :rd rd :ra ra :rb rb :rc rc) :r1 ra :r2 rb :r3 rc))

(defun sass-fmnmx (rd ra rb min-p)
  (declare (type u32 rd ra rb min-p))
  (sm6x-reg-op rd (fmnmx-r :rd rd :ra ra :rb rb :pred-s-not (- 1 min-p)) :r1 ra :r2 rb))

(defun sass-fsetp (pd cmp ra rb)
  "PD = RA CMP RB (1 lt, 2 eq, 3 le, 5 ne, all ordered)"
  (declare (type u32 pd cmp ra rb))
  (let ((wt (sass-wait-regs ra rb +sass-rz+ 0 0 0 0 +sass-rz+ 0 7 pd)))
    (declare (type u32 wt))
    (sass-emit64 (sm6x-w fsetp-r :pred-d pd :cmp cmp :ra ra :rb rb) 13 7 7 wt)))

(defun sass-dsetp (pd cmp ra rb)
  (declare (type u32 pd cmp ra rb))
  (let ((wt (sass-wait-regs ra rb +sass-rz+ 1 1 0 0 +sass-rz+ 0 7 pd)))
    (declare (type u32 wt))
    (sass-emit64 (sm6x-w dsetp-r :pred-d pd :cmp cmp :ra ra :rb rb) 2 0 1 wt)
    (sass-note-rd)
    (sass-note-pred pd)))

(defun sass-mufu (op rd rb)
  "RD = function OP of RB (0 COS, 1 SIN, 2 EX2, 3 LG2, 4 RCP, 5 RSQ, 8 SQRT), its argument in MUFU's own form"
  (declare (type u32 op rd rb))
  (sm6x-reg-op rd (mufu :rd rd :ra rb :fn op) :r1 rb :bar-p 1))

(defun sass-rro (rd rb ex2-p)
  "RD = RB in the reduced form MUFU's SIN and COS read, or EX2 with EX2-P"
  (declare (type u32 rd rb ex2-p))
  (sm6x-reg-op rd (rro-r :rd rd :rb rb :ex2 ex2-p) :r1 rb :bar-p 1))

(defun sass-sincos (op rd rb tmp)
  "RD = the cosine (OP 0) or sine (OP 1) of RB radians, by way of TMP"
  (declare (type u32 op rd rb tmp))
  (sass-rro tmp rb 0)
  (sass-mufu op rd tmp))

(defun sass-ex2 (rd rb tmp)
  "RD = 2 to the power RB, by way of TMP"
  (declare (type u32 rd rb tmp))
  (sass-rro tmp rb 1)
  (sass-mufu 2 rd tmp))

(defun sass-f2f-op (rd rb dst src int-p rnd)
  (declare (type u32 rd rb dst src int-p rnd))
  (sm6x-reg-op rd (f2f-r :rd rd :rb rb :dst-fmt dst :src-fmt src :int-rnd int-p :rnd rnd)
               :wide-d (if (= dst 3) 1 0) :r1 rb :r1-w (if (= src 3) 1 0) :bar-p 1))

(defun sass-frnd (rd rb rnd size)
  "RD = RB rounded to an integral float: RND 0 to even, 1 down, 3 towards zero"
  (declare (type u32 rd rb rnd size))
  (sass-f2f-op rd rb size size 1 rnd))

(defun sass-f2f (rd rb dst src)
  (declare (type u32 rd rb dst src))
  (sass-f2f-op rd rb dst src 0 0))

(defun sass-f2i (rd rb dst src signed)
  "RD = RB (a float of SRC) towards zero, as an integer of DST"
  (declare (type u32 rd rb dst src signed))
  (sm6x-reg-op rd (f2i-r :rd rd :rb rb :signed signed :dst-fmt dst :src-fmt src :rnd 3)
               :wide-d (if (= dst 3) 1 0) :r1 rb :r1-w (if (= src 3) 1 0) :bar-p 1))

(defun sass-i2f (rd rb dst src signed)
  (declare (type u32 rd rb dst src signed))
  (sm6x-reg-op rd (i2f-r :rd rd :rb rb :signed signed :src-fmt src :dst-fmt dst)
               :wide-d (if (= dst 3) 1 0) :r1 rb :r1-w (if (= src 3) 1 0) :bar-p 1))

(defun sass-dadd (rd ra rb b-neg)
  (declare (type u32 rd ra rb b-neg))
  (sm6x-reg-op rd (dadd-r :rd rd :ra ra :rb rb :neg-b b-neg) :wide-d 1 :r1 ra :r2 rb :r1-w 1 :r2-w 1 :bar-p 1))

(defun sass-dmul (rd ra rb)
  (declare (type u32 rd ra rb))
  (sm6x-reg-op rd (dmul-r :rd rd :ra ra :rb rb) :wide-d 1 :r1 ra :r2 rb :r1-w 1 :r2-w 1 :bar-p 1))

(defun sass-dfma (rd ra rb rc)
  (declare (type u32 rd ra rb rc))
  (sm6x-reg-op rd (dfma-r :rd rd :ra ra :rb rb :rc rc)
               :wide-d 1 :r1 ra :r2 rb :r3 rc :r1-w 1 :r2-w 1 :r3-w 1 :bar-p 1))

;;; ---- Memory and synchronisation (an address is the pair RA:RA + 1) ----------------

(defun sass-ldg (rd ra)
  (declare (type u32 rd ra))
  (sm6x-reg-op rd (ldg :rd rd :ra ra :e 1 :size 4) :r1 ra :r1-w 1 :bar-p 1))

(defun sass-stg (ra rb)
  (declare (type u32 ra rb))
  (let ((wt (sass-wait-regs ra rb +sass-rz+ 1 0 0 0 +sass-rz+ 0 7 7)))
    (declare (type u32 wt))
    (sass-emit64 (sm6x-w stg :ra ra :rd rb :e 1 :size 4) 2 7 1 wt)
    (sass-note-rd)))

(defun sass-atomg (how rd ra rb)
  "RD = the word at RA, which becomes its HOW (0 add, 5 and, 6 or) with RB"
  (declare (type u32 how rd ra rb))
  (sm6x-reg-op rd (atom :rd rd :ra ra :rb rb :e 1 :f52w4 how) :r1 ra :r2 rb :r1-w 1 :bar-p 1)
  0)

(defun sass-barrier ()
  "The workgroup's lanes meet, and each one's stores are visible to the others."
  (let ((wt (sass-flush)))
    (declare (type u32 wt))
    (sass-emit64 (sm6x-w membar :f8w2 2) 15 7 7 wt)
    (sass-emit64 (sm6x-w bar :pa 7 :bop-hi 0 :bop-lo 0 :rop 0 :count-imm 1 :bar-imm 1) 15 7 7 0)))

(defun sass-exit ()
  (let ((wt (sass-flush)))
    (declare (type u32 wt))
    (sass-emit64 (sm6x-w exit) 15 7 7 wt)))

;;; ---- Divergence: SSY pushes where a scope's lanes meet, and each lane's SYNC pops it ------

(defun sass-insn-addr (idx)
  "Byte offset of instruction IDX: a control word goes before each three."
  (declare (type u32 idx))
  (the u32 (wrap 32 (* 8 (+ idx (floor idx 3) 1)))))

(defun sass-rel24 (idx target-idx)
  "The branch offset field from instruction IDX to TARGET-IDX"
  (declare (type u32 idx target-idx))
  (the u32 (logand #xFFFFFF (wrap 32 (- (the s64 (sass-insn-addr target-idx)) (the s64 (+ (sass-insn-addr idx) 8)))))))

(defun sass-scope-open (wt)
  "Append the instruction that opens a scope, for SASS-PATCH-SCOPE -> its index"
  (declare (type u32 wt))
  (sass-emit64 (sm6x-w ssy) 15 7 7 wt))

(defun sass-scope-close (bar wt)
  "Append the instruction at which the innermost scope's lanes meet."
  (declare (type u32 bar wt) (ignore bar))
  (sass-emit64 (sm6x-w sync) 15 7 7 wt))

(defun sass-branch (wt stall)
  "Append a branch, for SASS-PATCH-BRANCH -> its index"
  (declare (type u32 wt stall) (ignore stall))
  (sass-emit64 (sm6x-w bra) 15 7 7 wt))

(defun sass-patch-scope (idx close-idx bar)
  "The scope opened at IDX closes at CLOSE-IDX: its lanes go on after that instruction."
  (declare (type u32 idx close-idx bar) (ignore bar))
  (setf (aref *sass-code-lo* idx) (sm6x-w ssy :target (sass-rel24 idx (+ close-idx 1))))
  0)

(defun sass-patch-branch (idx target-idx pp pp-not)
  "The branch at IDX goes to TARGET-IDX where PP (or its negation) holds."
  (declare (type u32 idx target-idx pp pp-not))
  (setf (aref *sass-code-lo* idx) (sm6x-w bra :pred pp :pred-not pp-not :target (sass-rel24 idx target-idx)))
  0)

(defun sass-loop-close (idx-open top pcond bar wt)
  "End the loop that starts at TOP, in the scope opened at IDX-OPEN: go round where PCOND holds.
The lanes that are done leave by a SYNC of their own, so a turn pushes no divergence entry."
  (declare (type u32 idx-open top pcond bar wt))
  (sass-emit64 (sm6x-w sync :pred pcond :pred-not 1) 15 7 7 wt)
  (let ((idx-back (sass-branch 0 15)))
    (declare (type u32 idx-back))
    (sass-patch-branch idx-back top +sass-pt+ 0)
    (sass-patch-scope idx-open idx-back bar)))

;;; ---- The finished code -------------------------------------------------------------

(defun sass-dwords ()
  "32-bit words of the code in the buffer, whole bundles"
  (the u32 (* 8 (floor (+ *sass-pc* 2) 3))))

(defun sass-ctrl-of (idx)
  (declare (type u32 idx))
  (the u32 (if (< idx *sass-pc*) (wrap 32 (aref *sass-code-hi* idx)) +sm6x-idle+)))

(defun sass-word (idx)
  "32-bit word IDX of the code: a bundle is its control word, then three instructions (NOP past the end)"
  (declare (type u32 idx))
  (let* ((first (* 3 (ash idx -3)))
         (slot (logand (ash idx -1) 3))
         (insn (wrap 32 (- (+ first slot) 1)))
         (q (cond ((= slot 0)
                   (logior (the u64 (sass-ctrl-of first)) (ash (the u64 (sass-ctrl-of (+ first 1))) 21)
                           (ash (the u64 (sass-ctrl-of (+ first 2))) 42)))
                  ((< insn *sass-pc*) (aref *sass-code-lo* insn))
                  (t +sm6x-nop+))))
    (declare (type u32 first slot insn) (type u64 q))
    (wrap 32 (if (= (logand idx 1) 0) q (ash q -32)))))
