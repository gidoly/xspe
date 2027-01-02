;;;; mips.lisp - the MIPS opcode table of GNU binutils as src/isa/mips/gen/opcodes.lisp (was tools/mipsgen)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: in (opcodes/mips-opc.c, the opcode table of the GNU assembler and disassembler, binutils,
;;;; GPL-3.0-or-later; pspdev's, with the VFPU), header (include/opcode/vfpu.h of pspdev's binutils: the VFPU's
;;;; field widths and positions), version, targets (NAME:LEVEL[:CPUFLAG] apart by '/'). It writes one
;;;;
;;;;   (defmipsenc add "000000 rs:5 rt:5 rd:5 00000 100000" :in (:r3000a :r5900)
;;;;               :args "d,v,t" :pinfo (:wr-1 :rd-2 :rd-3))
;;;;
;;;; per instruction of the targets, ENCODING being the word MSB first in the notation of definsn
;;;; (src/core/isa.lisp): runs of 0/1 for the bits of the entry's mask, name:width for an operand field, '.' for
;;;; bits neither fixed nor an operand. Everything comes from the file:
;;;;
;;;; - the operand fields from decode_mips_operand(), the size and least significant bit of each operand letter
;;;;   (REG (5, 21, GP) ...); a field is named by its position and its kind (rs rt rd sa for registers, ft fs fd
;;;;   fr for floating-point and VU0 float registers, it is id for VU0 integer registers, imm, offset, target,
;;;;   code ...); the VFPU's ('?' operands, pspdev's table) by the name of their width's #define (VF_BITCNT_VS
;;;;   -> vs, VF_BITCNT_OFFSET -> voffset), a register split in two fields (lv.s's: VML and VMH) named for each
;;;;   part;
;;;; - membership from the table's membership and exclusion columns, the shorthand #defines (G1, MMI, EE ...)
;;;;   resolved to binutils' flags. A target is an ISA level (1 = MIPS I ... 5) and optionally a CPU flag
;;;;   (INSN_5900 for the R5900): an entry is in it if a membership ISA level is at most the target's, or it
;;;;   names the target's CPU flag, and no exclusion does the same. An entry's ASE column is another way in (an
;;;;   ASE the targets never enable), not a way out: "ror d,w,<" is the Allegrex's as well as SmartMIPS'. Macros
;;;;   (INSN_MACRO) and aliases (INSN2_ALIAS) are left out.
;;;;
;;;; One encoding per instruction and target: of the entries a target keeps under one name, a special case of
;;;; another (its mask a superset, its match agreeing: "break" beside "break c,q") is dropped; of entries with
;;;; the same match and mask under two names, the name with one form is kept ("jr s" over "j s"). An instruction
;;;; with two unrelated encodings left under one name in one target is an error. Entries the targets keep alike
;;;; are written once with every target in :in; the same name may appear twice with different encodings for
;;;; different targets (c.lt.s).
;;;;
;;;; The output depends only on the input, so a rerun gives identical bytes.

(in-package :isagen)

(defun mips-space-p (c) (find c '(#\Space #\Tab #\Newline #\Return #\Page #.(code-char 11))))
(defun mips-word-p (c) (and c (or (and (alphanumericp c) (< (char-code c) 128)) (char= c #\_))))

(defun mips-ch (s i)
  "the character of S at I, NIL past its end"
  (and (< -1 i (length s)) (char s i)))

;;; ---- the shorthand #defines: NAME -> its expression, the first of a name counting

(defun mips-read-defines (src defs)
  "DEFS (a hash table) with each object-like \"\\n#define NAME value\" of SRC not yet in it"
  (let ((p 0) (n (length src)))
    (loop
      (let ((at (search (format nil "~%#define ") src :start2 p)))
        (unless at (return))
        (setq p (+ at 9))
        (loop while (member (mips-ch src p) '(#\Space #\Tab)) do (incf p))
        (let ((s p))
          (loop while (mips-word-p (mips-ch src p)) do (incf p))
          (let ((name (subseq src s p)))
            (unless (eql (mips-ch src p) #\()
              ;; the value, joined over backslash continuations, comments cut
              (let ((e p))
                (loop
                  (let ((nl (or (position #\Newline src :start e) n)))
                    (if (and (> nl e) (char= (char src (1- nl)) #\\))
                        (setq e (1+ nl))
                        (progn (setq e nl) (return)))))
                (let* ((val (map 'string (lambda (c) (if (or (char= c #\\) (char= c #\Newline)) #\Space c))
                                 (subseq src p e)))
                       (cut (search "/*" val)))
                  (when cut (setq val (subseq val 0 cut)))
                  (multiple-value-bind (v found) (gethash name defs)
                    (declare (ignore v))
                    (unless found (setf (gethash name defs) val))))))))))))

(defun mips-resolve (expr defs &optional (out nil) (depth 0))
  "the base tokens (names with no #define) of an expression of names, appended to OUT once each"
  (when (> depth 16) (die "#define loop at ~A" expr))
  (let ((p 0) (n (length expr)))
    (loop
      (loop while (and (< p n) (not (mips-word-p (char expr p)))) do (incf p))
      (when (>= p n) (return out))
      (let ((s p))
        (loop while (mips-word-p (mips-ch expr p)) do (incf p))
        (let ((name (subseq expr s p)))
          (unless (string= name "0")
            (let ((v (gethash name defs)))
              (if v
                  (setq out (mips-resolve v defs out (1+ depth)))
                  (unless (member name out :test #'string=)
                    (setq out (append out (list name))))))))))))

(defun mips-strtol (s)
  "S as strtol in base 0 reads its start: the value and the index after it (the start when no number)"
  (let ((p 0) (n (length s)) (neg nil) (radix 10))
    (loop while (and (< p n) (mips-space-p (char s p))) do (incf p))
    (when (and (< p n) (find (char s p) "+-")) (setq neg (char= (char s p) #\-)) (incf p))
    (cond ((and (< (1+ p) n) (char= (char s p) #\0) (char-equal (char s (1+ p)) #\x)
                (< (+ p 2) n) (digit-char-p (char s (+ p 2)) 16))
           (setq radix 16 p (+ p 2)))
          ((and (< p n) (char= (char s p) #\0)) (setq radix 8)))
    (let ((start p))
      (loop while (and (< p n) (digit-char-p (char s p) radix)) do (incf p))
      (if (= p start)
          (values 0 0)
          (let ((v (parse-integer s :start start :end p :radix radix)))
            (values (if neg (- v) v) p))))))

(defun mips-number (s defs)
  "a number, or a #define whose value is one (VF_SH_VS)"
  (let ((name (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) s)))
    (when (zerop (length name)) (die "no number in '~A'" s))
    (multiple-value-bind (x end) (mips-strtol name)
      (if (and (plusp end) (= end (length name)))
          x
          (let ((v (gethash name defs)))
            (unless v (die "~A: no #define (give its header)" name))
            (mips-number v defs))))))

(defun mips-vfpu-name (s)
  "the field name of a VFPU width #define: VF_BITCNT_VS -> vs, VF_BITCNT_CC -> vcc"
  (let ((s (string-left-trim '(#\Space #\Tab #\Newline #\Return #\Page) s)))
    (unless (and (>= (length s) 11) (prefixp "VF_BITCNT_" s))
      (die "a VFPU operand's width is not a VF_BITCNT_ name: ~A" s))
    (let ((s (subseq s 10)) (out (make-string-output-stream)) (k 0))
      (unless (char-equal (char s 0) #\v) (write-char #\v out) (incf k))
      (loop for c across s while (and (mips-word-p c) (< k 15))
            do (write-char (char-downcase c) out) (incf k))
      (get-output-stream-string out))))

;;; ---- operands: decode_mips_operand()
;;; an operand: (letter macro type size lsb name0 name1 size2 lsb2)

(defun mips-char-lit (s p)
  "the character of the C literal at P ('x', '\\''), and the index after it; NIL when none"
  (cond ((not (eql (mips-ch s p) #\')) nil)
        ((eql (mips-ch s (1+ p)) #\\)
         (and (eql (mips-ch s (+ p 3)) #\') (values (char s (+ p 2)) (+ p 4))))
        (t (and (eql (mips-ch s (+ p 2)) #\') (values (char s (1+ p)) (+ p 3))))))

(defun mips-read-vfpu-operands (src p stop defs)
  "the VFPU's operands, the block \"case '?':\" of pspdev's decode_mips_operand(): each \"case 'x': MACRO
   (WIDTH, SHIFT, ...)\" of it, VFPU_FULL's second part its 6th and 7th arguments; a case with no field ('[',
   ']', 'y') is left out"
  (let ((ops nil))
    (loop while (< p stop)
          do (let ((c (search "case '" src :start2 p)))
               (when (or (null c) (>= c stop)) (return))
               (let ((letter (char src (+ c 6))))
                 (setq p (+ c 8))
                 (when (and (eql (mips-ch src (+ c 7)) #\') (eql (mips-ch src (+ c 8)) #\:))
                   (setq p (+ c 9))
                   (loop while (member (mips-ch src p) '(#\Space #\Tab)) do (incf p))
                   (let ((m p))
                     (loop while (and (mips-word-p (mips-ch src p)) (< (- p m) 15)) do (incf p))
                     (let ((macro (subseq src m p)))
                       (loop while (eql (mips-ch src p) #\Space) do (incf p))
                       (when (and (plusp (length macro)) (eql (mips-ch src p) #\() (string/= macro "break"))
                         (let* ((open (1+ p))
                                (close (search ");" src :start2 open))
                                (a (list open)))
                           (when (or (null close) (> close stop)) (die "VFPU operand '~C': no end" letter))
                           (loop for q from open below close
                                 do (when (and (char= (char src q) #\,) (< (length a) 8)) (setq a (append a (list (1+ q))))))
                           (when (< (length a) 2) (die "VFPU operand '~C': ~A with ~D arguments" letter macro (length a)))
                           (flet ((arg (k end) (subseq src (nth k a) end)))
                             (let* ((a0 (arg 0 (1- (nth 1 a))))
                                    (op (list (format nil "?~C" letter) macro "" (mips-number a0 defs)
                                              (mips-number (arg 1 (if (> (length a) 2) (1- (nth 2 a)) close)) defs)
                                              (mips-vfpu-name a0) nil 0 0)))
                               (when (string= macro "VFPU_FULL")
                                 (when (< (length a) 7) (die "VFPU operand '~C': VFPU_FULL with ~D arguments" letter (length a)))
                                 (let ((a5 (arg 5 (1- (nth 6 a)))))
                                   (setf (nth 7 op) (mips-number a5 defs)
                                         (nth 8 op) (mips-number (arg 6 close) defs)
                                         (nth 6 op) (mips-vfpu-name a5))))
                               (push op ops)))
                           (setq p (+ close 2))))))))))
    (nreverse ops)))

(defun mips-read-operands (src defs)
  (let* ((p (or (search "decode_mips_operand (const char *p)" src) (die "no decode_mips_operand() in the input")))
         (stop (or (search (format nil "~%}~%") src :start2 p) (die "decode_mips_operand() has no end")))
         (prefix nil) (ops nil))
    (loop while (< p stop)
          do (let* ((eol (or (position #\Newline src :start p) stop)) (q p))
               (loop while (and (< q eol) (mips-space-p (char src q))) do (incf q))
               (block line
                 (cond
                   ((and (<= (+ q 5) (length src)) (string= "case " src :start2 q :end2 (+ q 5)))
                    (multiple-value-bind (c after) (mips-char-lit src (+ q 5))
                      (unless c (die "cannot read case at ~A" (subseq src q (min eol (+ q 40)))))
                      (when (eql (mips-ch src after) #\:) (incf after))
                      (loop while (and (< after eol) (mips-space-p (char src after))) do (incf after))
                      (cond
                        ((and (char= c #\?) (not prefix) (= after eol))
                         ;; pspdev's VFPU operands: their own block, up to its default
                         (let ((end (search "Bad operand type" src :start2 eol)))
                           (when (or (null end) (> end stop)) (die "the VFPU operands' block has no end"))
                           (setq ops (append ops (mips-read-vfpu-operands src eol end defs)))
                           (let ((b (search (format nil "~%    break;~%") src :start2 end)))
                             (when (or (null b) (> b stop)) (die "the VFPU operands' block has no break"))
                             (setq p (1+ b))
                             (return-from line))))
                        ((= after eol) (setq prefix c)) ; case '+': followed by switch (p[1])
                        (t
                         (let ((m after))
                           (loop while (let ((x (mips-ch src after))) (and x (or (and (alpha-char-p x) (< (char-code x) 128)) (char= x #\_))))
                                 do (incf after))
                           (let ((macro (subseq src m (min after (+ m 15)))))
                             (loop while (eql (mips-ch src after) #\Space) do (incf after))
                             (when (eql (mips-ch src after) #\()
                               ;; sscanf "(%d, %d"
                               (multiple-value-bind (size e1) (mips-strtol (subseq src (1+ after) eol))
                                 (let* ((rest1 (subseq src (+ 1 after e1) eol))
                                        (r (string-left-trim '(#\Space #\Tab #\Newline) rest1)))
                                   (unless (and (plusp e1) (plusp (length rest1)) (char= (char rest1 0) #\,))
                                     (die "cannot read operand ~A~C" (or prefix "") c))
                                   (multiple-value-bind (lsb e2) (mips-strtol (subseq rest1 1))
                                     (declare (ignore r))
                                     (when (zerop e2) (die "cannot read operand ~A~C" (or prefix "") c))
                                     (let ((type ""))
                                       (when (member macro '("REG" "OPTIONAL_REG" "MAPPED_REG") :test #'string=)
                                         (let* ((c1 (position #\, src :start after))
                                                (c2 (and c1 (position #\, src :start (1+ c1)))))
                                           (unless c2 (die "no register type at ~A" (subseq src q (min eol (+ q 40)))))
                                           (let ((t0 (1+ c2)))
                                             (loop while (eql (mips-ch src t0) #\Space) do (incf t0))
                                             (let ((k t0))
                                               (loop while (and (< (- k t0) 15) (mips-word-p (mips-ch src k))) do (incf k))
                                               (setq type (subseq src t0 k))))))
                                       (setq ops (append ops (list (list (format nil "~@[~C~]~C" prefix c) macro type
                                                                         size lsb nil nil 0 0)))))))))))))))
                   ((and (<= (+ q 6) (length src)) (string= "break;" src :start2 q :end2 (+ q 6)))
                    (setq prefix nil)))
                 (setq p (1+ eol)))))
    (when (< (length ops) 100) (die "only ~D operands read from decode_mips_operand()" (length ops)))
    (coerce ops 'simple-vector)))

(defun mips-field-name (op part)
  "a field's name, from the operand's position, size and kind"
  (destructuring-bind (letter m ty size lsb name0 name1 size2 lsb2) op
    (declare (ignore size2 lsb2))
    (if (char= (char letter 0) #\?)
        (if (zerop part) name0 name1)
        (let ((fp (member ty '("FP" "VF" "VEC" "MSA") :test #'string=))
              (vi (string= ty "VI")))
          (or (and (plusp (length ty)) (= size 5)
                   (case lsb
                     (21 (cond (fp "fr") (vi "ir") (t "rs")))
                     (16 (cond (fp "ft") (vi "it") (t "rt")))
                     (11 (cond (fp "fs") (vi "is") (t "rd")))
                     (6 (cond (fp "fd") (vi "id") (t "re")))
                     (0 (if fp "fz" "rz"))))
              (cond ((and (string= m "BRANCH") (= size 16) (= lsb 0)) "offset")
                    ((and (or (string= m "JUMP") (string= m "JALX")) (= size 26) (= lsb 0)) "target")
                    ((and (= size 16) (= lsb 0)) "imm")
                    ((and (= size 5) (= lsb 6)) "sa")
                    ((and (= size 25) (= lsb 0)) "cofun")
                    ((and (= size 4) (= lsb 21)) "dest")
                    ((and (or (= size 20) (= size 19)) (= lsb 6)) "code")
                    ((and (= size 10) (= lsb 16)) "code")
                    ((and (= size 10) (= lsb 6)) "code2")
                    ((and (= size 5) (= lsb 16)) "op")
                    ((and (= size 15) (= lsb 6)) "imm15")
                    ((and (= size 5) (= lsb 11)) "rd")
                    ((and (= size 5) (= lsb 21)) "rs")
                    ((and (= size 2) (= lsb 21)) "bc")
                    ((and (= size 2) (= lsb 23)) "fsf")
                    ((and (= size 2) (= lsb 0)) "ftf")
                    (t (format nil "f~D_~D" lsb size))))))))

;;; ---- the table

(defstruct (mips-entry (:constructor make-mips-entry (name args match mask pinfo-raw pinfo pinfo2 member ase excl line)))
  name args match mask pinfo-raw pinfo pinfo2 member ase excl line in)

(defun mips-str-lit (s p)
  "the C string literal at P: its contents and the index after it"
  (unless (eql (mips-ch s p) #\") (die "expected a string at ~A" (subseq s p (min (length s) (+ p 40)))))
  (incf p)
  (let ((out (make-string-output-stream)))
    (loop while (and (< p (length s)) (char/= (char s p) #\"))
          do (when (char= (char s p) #\\) (incf p))
             (write-char (char s p) out)
             (incf p))
    (values (get-output-stream-string out) (1+ p))))

(defun mips-column (s p)
  "the next comma-separated column of an entry, up to ',' or '}': its text and the index after it"
  (let ((depth 0) (n (length s)))
    (loop while (member (mips-ch s p) '(#\Space #\Tab)) do (incf p))
    (let ((start p))
      (loop while (and (< p n) (not (and (zerop depth) (find (char s p) ",}"))))
            do (case (char s p) (#\( (incf depth)) (#\) (decf depth)))
               (incf p))
      (let ((next (if (eql (mips-ch s p) #\,) (1+ p) p)))
        (loop while (and (> p start) (member (char s (1- p)) '(#\Space #\Tab))) do (decf p))
        (values (subseq s start p) next)))))

(defun mips-read-table (src defs)
  (let* ((p (or (search "mips_builtin_opcodes[] =" src) (die "no mips_builtin_opcodes[] in the input")))
         (stop (search (format nil "~%};") src :start2 p))
         (key (format nil "~%{\""))
         (line 1) (line-at 0) (out nil))
    (loop
      (setq p (search key src :start2 p))
      (unless (and p (< p stop)) (return))
      (incf line (count #\Newline src :start line-at :end (1+ p)))
      (setq line-at (1+ p))
      (let ((q (+ p 2)) name args c match mask praw p2raw)
        (multiple-value-setq (name q) (mips-str-lit src q))
        (loop while (member (mips-ch src q) '(#\, #\Space #\Tab)) do (incf q))
        (multiple-value-setq (args q) (mips-str-lit src q))
        (loop while (member (mips-ch src q) '(#\, #\Space #\Tab)) do (incf q))
        (multiple-value-setq (c q) (mips-column src q))
        (setq match (ldb (byte 64 0) (mips-strtol c)))
        (multiple-value-setq (c q) (mips-column src q))
        (setq mask (if (search "(int)" c) 0 (ldb (byte 64 0) (mips-strtol c))))
        (multiple-value-setq (praw q) (mips-column src q))
        (multiple-value-setq (p2raw q) (mips-column src q))
        (let (mem ase excl)
          (multiple-value-setq (mem q) (mips-column src q))
          (multiple-value-setq (ase q) (mips-column src q))
          (multiple-value-setq (excl q) (mips-column src q))
          (push (make-mips-entry name args match mask praw (mips-resolve praw defs) (mips-resolve p2raw defs)
                                 (mips-resolve mem defs) (mips-resolve ase defs) (mips-resolve excl defs) line)
                out)))
      (incf p 2))
    (when (< (length out) 1000) (die "only ~D entries read" (length out)))
    (coerce (nreverse out) 'simple-vector)))

;;; ---- membership

(defun mips-isa-level (tok)
  "the ISA level of an INSN_ISA* flag that a MIPS I-V CPU can have, else 0 (MIPS32/64 and their releases are no
   level of ours)"
  (let ((x (assoc tok '(("INSN_ISA1" . 1) ("INSN_ISA2" . 2) ("INSN_ISA3" . 3) ("INSN_ISA4" . 4) ("INSN_ISA5" . 5)
                        ("INSN_ISA3_32" . 3) ("INSN_ISA3_32R2" . 3) ("INSN_ISA4_32" . 4) ("INSN_ISA4_32R2" . 4)
                        ("INSN_ISA5_32R2" . 5))
                  :test #'string=)))
    (if x (cdr x) 0)))

(defun mips-matches-target (toks tg)
  (some (lambda (tok)
          (let ((l (mips-isa-level tok)))
            (or (and (plusp l) (<= l (second tg)))
                (and (third tg) (string= tok (third tg))))))
        toks))

(defun mips-choose (ents ti tg)
  "set (aref (mips-entry-in E) TI) for each entry: kept by the target TG"
  (let* ((ne (length ents))
         (in (make-array ne))
         (by-name (make-hash-table :test #'equal))
         (by-key (make-hash-table :test #'equal))
         (masks nil)
         (forms (make-hash-table :test #'equal)))
    (dotimes (i ne)
      (let ((e (aref ents i)))
        (setf (aref in i) (and (not (member "INSN_MACRO" (mips-entry-pinfo e) :test #'string=))
                               (not (member "INSN2_ALIAS" (mips-entry-pinfo2 e) :test #'string=))
                               (mips-matches-target (mips-entry-member e) tg)
                               (not (mips-matches-target (mips-entry-excl e) tg))))))
    (loop for i from (1- ne) downto 0
          do (let ((e (aref ents i)))
               (push i (gethash (mips-entry-name e) by-name))
               (push i (gethash (cons (mips-entry-mask e) (mips-entry-match e)) by-key))
               (pushnew (mips-entry-mask e) masks)))
    (labels ((e (i) (aref ents i))
             (same-key (a b) (and (= (mips-entry-mask (e a)) (mips-entry-mask (e b)))
                                  (= (mips-entry-match (e a)) (mips-entry-match (e b)))))
             ;; is A a special case of B: B's fixed bits a subset of A's, and A agreeing on them
             (special (a b) (and (zerop (logandc2 (mips-entry-mask (e b)) (mips-entry-mask (e a))))
                                 (= (logand (mips-entry-match (e a)) (mips-entry-mask (e b))) (mips-entry-match (e b)))
                                 (not (same-key a b))))
             (holders (a)
               ;; the entries B whose fixed bits are a subset of A's and that A agrees with
               (loop for m in masks
                     when (zerop (logandc2 m (mips-entry-mask (e a))))
                       append (gethash (cons m (logand (mips-entry-match (e a)) m)) by-key)))
             (same-name (i) (gethash (mips-entry-name (e i)) by-name)))
      ;; special cases of another form of the same name
      (dotimes (i ne)
        (when (and (aref in i) (some (lambda (j) (and (/= j i) (aref in j) (special i j))) (same-name i)))
          (setf (aref in i) nil)))
      ;; a special case of another instruction under another name is an assembler idiom ("dli t,j", addiu with
      ;; rs = 0), except under the coprocessor catch-alls "c0 C" ... "c3 C" (di, ei, rfe are real)
      (dotimes (i ne)
        (when (and (aref in i)
                   (some (lambda (j) (and (/= j i) (aref in j) (string/= (mips-entry-name (e i)) (mips-entry-name (e j)))
                                          (string/= (mips-entry-args (e j)) "C") (special i j)))
                         (holders i)))
          (setf (aref in i) nil)))
      ;; the same encoding twice under one name: the first
      (dotimes (i ne)
        (when (and (aref in i) (some (lambda (j) (and (< j i) (aref in j) (same-key i j))) (same-name i)))
          (setf (aref in i) nil)))
      ;; the same encoding under two names: the name with one form (else the first)
      (dotimes (i ne)
        (when (aref in i) (incf (gethash (mips-entry-name (e i)) forms 0))))
      (dotimes (i ne)
        (when (aref in i)
          (let ((fi (gethash (mips-entry-name (e i)) forms)))
            (when (some (lambda (j)
                          (and (/= j i) (aref in j)
                               (let ((fj (gethash (mips-entry-name (e j)) forms)))
                                 (or (> fi fj) (and (= fi fj) (< j i))))))
                        (gethash (cons (mips-entry-mask (e i)) (mips-entry-match (e i))) by-key))
              (setf (aref in i) nil)
              (decf (gethash (mips-entry-name (e i)) forms))))))
      (maphash (lambda (name is)
                 (let ((kept (remove-if-not (lambda (i) (aref in i)) is)))
                   (when (rest kept)
                     (die "~A has two encodings in ~A (lines ~D and ~D)" name (first tg)
                          (mips-entry-line (e (first kept))) (mips-entry-line (e (second kept)))))))
               by-name)
      (dotimes (i ne) (setf (aref (mips-entry-in (e i)) ti) (aref in i))))))

;;; ---- output

(defun mips-encoding (e ops)
  "the encoding string of E"
  (let ((owner (make-array 32)) (a (mips-entry-args e)) (k 0) (names nil) (parts nil))
    (dotimes (bit 32) (setf (aref owner bit) (if (logbitp bit (mips-entry-mask e)) -2 -1)))
    (loop while (< k (length a))
          do (let ((ch (char a k)))
               (cond ((find ch ",()") (incf k))
                     ((and (char= ch #\#) (< (1+ k) (length a))) (incf k 2)) ; '#' quotes the next character
                     (t
                      (let ((letter (string ch)))
                        (incf k)
                        (when (and (find ch "+-?") (< k (length a)))
                          (setq letter (format nil "~C~C" ch (char a k)))
                          (incf k))
                        (when (char= ch #\?)
                          ;; "?s3a": the element count and the prefixes allowed
                          (loop while (and (< k (length a)) (not (find (char a k) ",()"))) do (incf k)))
                        (let ((op (or (position letter ops :key #'first :test #'string=)
                                      (die "~A: no operand '~A' (line ~D)" (mips-entry-name e) letter (mips-entry-line e)))))
                          (destructuring-bind (l m ty size lsb n0 n1 size2 lsb2) (aref ops op)
                            (declare (ignore l m ty n0 n1))
                            (unless (or (zerop size)
                                        ;; fixed by the mask, or a second name for bits already named
                                        (loop for b from lsb below (+ lsb size) thereis (/= (aref owner b) -1))
                                        (loop for b from lsb2 below (+ lsb2 size2) thereis (/= (aref owner b) -1)))
                              (loop for b from lsb below (+ lsb size) do (setf (aref owner b) (* 2 op)))
                              (loop for b from lsb2 below (+ lsb2 size2) do (setf (aref owner b) (1+ (* 2 op))))))))))))
    (let ((bit 31))
      (loop while (>= bit 0)
            do (let ((o (aref owner bit)))
                 (case o
                   (-2
                     (push (with-output-to-string (s)
                             (loop while (and (>= bit 0) (= (aref owner bit) -2))
                                   do (write-char (if (logbitp bit (mips-entry-match e)) #\1 #\0) s) (decf bit)))
                           parts))
                   (-1
                     (push (with-output-to-string (s)
                             (loop while (and (>= bit 0) (= (aref owner bit) -1)) do (write-char #\. s) (decf bit)))
                           parts))
                   (t
                     (let ((w 0) (nm (mips-field-name (aref ops (floor o 2)) (mod o 2))))
                       (loop while (and (>= bit 0) (= (aref owner bit) o)) do (incf w) (decf bit))
                       (loop while (member nm names :test #'string=) do (setq nm (format nil "~A2" nm)))
                       (push nm names)
                       (push (format nil "~A:~D" nm w) parts)))))))
    (format nil "~{~A~^ ~}" (nreverse parts))))

(defun mips ()
  (let* ((version (need-setting "version"))
         (defs (make-hash-table :test #'equal))
         (targets (mapcar (lambda (spec)
                            (let* ((c1 (or (position #\: spec) (die "bad target ~A" spec)))
                                   (c2 (position #\: spec :start (1+ c1))))
                              (list (subseq spec 0 c1) (or (parse-integer spec :start (1+ c1) :end c2 :junk-allowed t) 0)
                                    (and c2 (subseq spec (1+ c2))))))
                          (split (need-setting "targets") "/")))
         (src (progn (mips-read-defines (file-string (need-setting "header")) defs)
                     (file-string (need-setting "in")))))
    (when (null targets) (die "no target"))
    (mips-read-defines src defs)
    (let* ((ops (mips-read-operands src defs))
           (ents (mips-read-table src defs)))
      (loop for e across ents do (setf (mips-entry-in e) (make-array (length targets) :initial-element nil)))
      (loop for tg in targets for ti from 0 do (mips-choose ents ti tg))
      (emit-line ";;;; opcodes.lisp - MIPS instruction encodings (generated, do not edit).")
      (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
      (emit-line ";;;;")
      (emit ";;;; GENERATED by tools/isagen (mips.lisp) from GNU binutils ~A, opcodes/mips-opc.c~%" version)
      (emit ";;;; (GPL-3.0-or-later), for the targets")
      (dolist (tg targets)
        (emit " ~A (MIPS ~A~A~A)" (first tg) (case (second tg) (1 "I") (2 "II") (3 "III") (4 "IV") (t "V"))
              (if (third tg) " + " "") (or (third tg) "")))
      (emit-line ".")
      (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target mips-regen")
      (emit-line ";;;; (src/isa/mips/README.md). Macros and aliases are left out.")
      (emit-line)
      (emit-line "(in-package :isa.mips)")
      (emit-line)
      (loop for e across ents
            do (when (some #'identity (mips-entry-in e))
                 (emit "(defmipsenc ~A \"~A\" :in (~{:~A~^ ~})~%  :args \"" (mips-entry-name e) (mips-encoding e ops)
                       (loop for tg in targets for ti from 0 when (aref (mips-entry-in e) ti) collect (first tg)))
                 (loop for ch across (mips-entry-args e) do (when (find ch "\"\\") (emit "\\")) (emit "~C" ch))
                 ;; the flags as the table writes them (WR_1, CBD ...), not resolved
                 (let ((raw nil) (p 0) (s (mips-entry-pinfo-raw e)))
                   (loop while (< p (length s))
                         do (loop while (and (< p (length s)) (not (mips-word-p (char s p)))) do (incf p))
                            (let ((st p))
                              (loop while (mips-word-p (mips-ch s p)) do (incf p))
                              (when (and (> p st) (not (and (= (- p st) 1) (char= (char s st) #\0))))
                                (push (subseq s st p) raw))))
                   (emit "\" :pinfo (~{:~A~^ ~}))~%"
                         (mapcar (lambda (x) (map 'string (lambda (c) (if (char= c #\_) #\- (char-downcase c))) x))
                                 (nreverse raw)))))))))

(mips)
