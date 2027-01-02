;;;; nvsass.lisp - DocumentSASS SIDL instruction encodings to src/isa/nvsass/gen/sidl-sm*.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: in (path to DocumentSASS sm_<N>_instructions.txt), sm (sm75, sm80, sm86, sm89, sm90,
;;;; sm100, sm103, sm110, or sm120).
;;;; Reads CLASS / OPCODES / ENCODING blocks (ignoring ALTERNATE blocks and scheduling/control bits
;;;; at >= 102) and writes one (defnvsass-sidl :SM "CLASS" "MNEMONIC" #xOP #xMLO #xMHI #xVLO #xVHI FIELDS)
;;;; form per instruction class. The output depends only on the input, so a rerun gives identical bytes.

(in-package :isagen)

(defun nvsass-parse-int (str what)
  "Parse STR supporting 0b (with '_' separators), 0x, or decimal."
  (let* ((s (remove #\_ (trim str)))
         (radix (cond ((and (> (length s) 2) (char= (char s 0) #\0) (char-equal (char s 1) #\b)) 2)
                      ((and (> (length s) 2) (char= (char s 0) #\0) (char-equal (char s 1) #\x)) 16)
                      (t 10)))
         (digits (if (= radix 10) s (subseq s 2))))
    (when (or (zerop (length digits))
              (notevery (lambda (c) (digit-char-p c radix)) digits))
      (die "nvsass: bad ~A: ~A" what str))
    (parse-integer digits :radix radix)))

(defun nvsass-int-literal-p (s)
  "Return T if S is a non-empty unsigned 0b/0x/decimal literal."
  (let* ((clean (remove #\_ s))
         (n (length clean)))
    (and (plusp n)
         (cond ((and (> n 2) (char= (char clean 0) #\0) (char-equal (char clean 1) #\b))
                (every (lambda (c) (or (char= c #\0) (char= c #\1))) (subseq clean 2)))
               ((and (> n 2) (char= (char clean 0) #\0) (char-equal (char clean 1) #\x))
                (every (lambda (c) (digit-char-p c 16)) (subseq clean 2)))
               (t (every #'digit-char-p clean))))))

(defun nvsass-norm-name (s)
  "Normalize a DocumentSASS operand/field name to a lowercase kebab-case token."
  (let ((out (string-downcase (trim s))))
    (substitute #\- #\_ (substitute #\- #\@ out))))

(defun nvsass-parse-bits-lhs (lhs)
  "Parse BITS_<w>_<hi1>_<lo1>[_<hi2>_<lo2>...]_<field> into (VALUES PAIRS FIELD-NAME)."
  (let* ((toks (split (trim lhs) "_"))
         (rest (cddr toks))
         (nums nil))
    (loop while (and rest (every #'digit-char-p (car rest)))
          do (push (parse-integer (pop rest)) nums))
    (when (or (null nums) (oddp (length nums)))
      (die "nvsass: malformed BITS_ lhs ~A" lhs))
    (let* ((ordered (nreverse nums))
           (pairs (loop for tail on ordered by #'cddr
                        collect (cons (first tail) (second tail))))
           (fname (format nil "~{~A~^_~}" rest)))
      (values pairs fname))))

(defun nvsass-scatter-bits (pairs val state)
  "Scatter VAL bits across (hi . lo) PAIRS (MSB-first) into STATE vector #(mlo mhi vlo vhi)."
  (let ((pos (loop for p in pairs sum (1+ (- (car p) (cdr p))))))
    (dolist (p pairs)
      (let* ((hi (car p))
             (lo (cdr p))
             (pw (1+ (- hi lo))))
        (decf pos pw)
        (dotimes (k pw)
          (let* ((dbit (+ lo k))
                 (bval (if (logbitp (+ pos k) val) 1 0))
                 (idx (if (< dbit 64) 0 1))
                 (bitmask (ash 1 (if (< dbit 64) dbit (- dbit 64)))))
            (setf (aref state idx) (logior (aref state idx) bitmask))
            (when (= bval 1)
              (setf (aref state (+ idx 2)) (logior (aref state (+ idx 2)) bitmask)))))))))

(defun nvsass-control-field-p (pairs fname)
  "Return T when PAIRS or FNAME belong to scheduling/control word bits (>= 102)."
  (or (some (lambda (p) (>= (cdr p) 102)) pairs)
      (member fname '("pm_pred" "opex" "dst_wr_sb" "src_rel_sb" "req_bit_set") :test #'string=)))

;;; ---- Legacy (Maxwell/Pascal) instruction tables -----------------------------------------------------
;;;
;;; A pre-Volta instructions file gives the bit positions of each named field once, as an 88-bit
;;; MSB-first string of '.' and 'X' (`Dest '....XXXXXXXX'`), and each class's ENCODING assigns operands
;;; to those names (`Dest = Rd;`, `Opcode13 = Opcode;`, `!WriteCC;`). Positions [87:64] are the
;;; scheduling/opex bits of the control word, which the encodings here leave out (the OE* names).

(defvar *legacy-fields* nil "alist NAME -> ((HI LO) ...) of a legacy instructions file's field table")

(defun nvsass-parse-legacy-field-line (line)
  "Parse `NAME '<88 bits of . and X>'` into (NAME (HI LO) ...), MSB-first, or NIL."
  (let* ((s (trim line))
         (sp (position #\Space s))
         (q1 (and sp (position #\' s :start sp)))
         (q2 (and q1 (position #\' s :start (1+ q1))))
         (bits (and q2 (subseq s (1+ q1) q2))))
    (when (and sp q1 q2 (plusp (length bits))
               (every (lambda (c) (or (char= c #\.) (char= c #\X))) bits))
      (let ((len (length bits))
            (ranges nil)
            (i 0))
        (loop while (< i len) do
          (if (char= (aref bits i) #\X)
              (let ((j i))
                (loop while (and (< j len) (char= (aref bits j) #\X)) do (incf j))
                ;; positions I..J-1 are bits (LEN-1-I) down to (LEN-J)
                (push (cons (1- (- len i)) (- len j)) ranges)
                (setq i j))
              (incf i)))
        (cons (subseq s 0 sp) (nreverse ranges))))))

(defun nvsass-legacy-field (name)
  "The (HI LO) ranges of legacy field NAME, or NIL."
  (cdr (assoc name *legacy-fields* :test #'string=)))

(defun nvsass-process-legacy-enc-line (line opcode state fields)
  "Update STATE and FIELDS from one legacy ENCODING line, `LHS = RHS;` or `!LHS;`."
  (let ((eqpos (position #\= line)))
    (if (null eqpos)
        (let ((s (trim line)))
          (when (and (plusp (length s)) (char= (char s 0) #\!))
            (let* ((semi (position #\; s))
                   (name (trim (subseq s 1 semi)))
                   (ranges (nvsass-legacy-field name)))
              (when ranges (nvsass-scatter-bits ranges 0 state))))
          fields)
        (let* ((raw-lhs (trim (subseq line 0 eqpos)))
               (neg (plusp (length raw-lhs)))
               (lhs (cond
                      ((and neg (char= (char raw-lhs 0) #\!)) (trim (subseq raw-lhs 1)))
                      ((and (plusp (length raw-lhs)) (char= (char raw-lhs (1- (length raw-lhs))) #\*))
                        (trim (subseq raw-lhs 0 (1- (length raw-lhs)))))
                      (t raw-lhs)))
               (rhs (trim (subseq line (1+ eqpos))))
               (rhs (if (and (plusp (length rhs)) (char= (char rhs (1- (length rhs))) #\;))
                        (trim (subseq rhs 0 (1- (length rhs))))
                        rhs)))
          (if (or (prefixp "OE" lhs) (and neg (char= (char raw-lhs 0) #\!)))
              (if (and neg (prefixp "OE" (trim (subseq raw-lhs 1))))
                  fields
                  (let ((ranges (nvsass-legacy-field lhs)))
                    (when ranges (nvsass-scatter-bits ranges 0 state))
                    fields))
              (let ((ranges (nvsass-legacy-field lhs)))
                (cond
                  ;; A compound LHS (`Bcbank,Bcaddr = ConstBankAddress2(...)`) describes each field
                  ;; of the left side; the function that combines them is not modelled.
                  ((position #\, lhs)
                   (dolist (nm (split lhs ","))
                     (let ((nr (nvsass-legacy-field (trim nm))))
                       (when nr
                         (let ((norm (nvsass-norm-name nm)))
                           (unless (assoc norm fields :test #'string=)
                             (setq fields (cons (cons norm nr) fields)))))))
                   fields)
                  ((null ranges) fields)
                  ((string-equal rhs "Opcode")
                   (nvsass-scatter-bits ranges opcode state)
                   fields)
                  ((nvsass-int-literal-p rhs)
                   (nvsass-scatter-bits ranges (nvsass-parse-int rhs lhs) state)
                   fields)
                  ((and (plusp (length rhs)) (char= (char rhs 0) #\*)
                        (nvsass-int-literal-p (trim (subseq rhs 1))))
                   fields)
                  (t
                   (let ((norm (nvsass-rhs-field-name rhs lhs)))
                     (if (assoc norm fields :test #'string=)
                         fields
                         (cons (cons norm ranges) fields)))))))))))

(defun nvsass-rhs-field-name (rhs fname)
  "Extract normalized operand field name from RHS, falling back to LHS FNAME for function calls."
  (let* ((s (trim (if (and (plusp (length rhs)) (char= (char rhs 0) #\*))
                      (subseq rhs 1)
                      rhs)))
         (paren (position #\( s))
         (space (position #\Space s)))
    (if (and paren (or (null space) (< paren space)))
        (nvsass-norm-name fname)
        (nvsass-norm-name (first (split s (coerce '(#\Space #\Tab) 'string)))))))

(defun nvsass-canon-mnemonic (ops cls)
  "Pick the single non-*_pipe canonical mnemonic and opcode value from OPS."
  (when (null ops)
    (die "nvsass: class ~A has no OPCODES" cls))
  (let ((canon (find-if-not (lambda (op)
                              (let ((n (car op)))
                                (and (>= (length n) 5)
                                     (string= "_pipe" n :start2 (- (length n) 5)))))
                            ops)))
    (unless canon
      (die "nvsass: class ~A has no canonical mnemonic" cls))
    (values (car canon) (cdr canon))))

(defun nvsass-process-enc-line (line opcode state fields)
  "Update STATE mask/value and FIELDS alist from one ENCODING line (BITS_ or legacy)."
  (when (and *legacy-fields* (not (prefixp "BITS_" (trim line))))
    (return-from nvsass-process-enc-line
      (nvsass-process-legacy-enc-line (trim line) opcode state fields)))
  (let ((eqpos (position #\= line)))
    (if (not eqpos)
        fields
        (let* ((lhs (trim (subseq line 0 eqpos)))
             (raw-rhs (trim (subseq line (1+ eqpos))))
             (rhs (trim (if (and (plusp (length raw-rhs))
                                 (char= (char raw-rhs (1- (length raw-rhs))) #\;))
                            (subseq raw-rhs 0 (1- (length raw-rhs)))
                            raw-rhs))))
        (multiple-value-bind (pairs fname) (nvsass-parse-bits-lhs lhs)
          (cond ((string= rhs "Opcode")
                 (nvsass-scatter-bits pairs opcode state)
                 fields)
                ((nvsass-control-field-p pairs fname)
                 fields)
                ((and (char= (char rhs 0) #\*)
                      (nvsass-int-literal-p (trim (subseq rhs 1))))
                 fields)
                ((nvsass-int-literal-p rhs)
                 (nvsass-scatter-bits pairs (nvsass-parse-int rhs fname) state)
                 fields)
                (t
                 (let ((norm (nvsass-rhs-field-name rhs fname)))
                   (if (assoc norm fields :test #'string=)
                       fields
                       (cons (cons norm pairs) fields))))))))))

(defun nvsass-emit-class (sm cls ops enc-lines)
  "Emit one (defnvsass-sidl ...) form for CLS."
  (multiple-value-bind (mnem opcode) (nvsass-canon-mnemonic ops cls)
    (let ((state (vector 0 0 0 0))
          (fields nil))
      (dolist (line enc-lines)
        (setq fields (nvsass-process-enc-line line opcode state fields)))
      (emit "(defnvsass-sidl :~A \"~A\" \"~A\" #x~X #x~X #x~X #x~X #x~X ("
            sm cls mnem opcode (aref state 0) (aref state 1) (aref state 2) (aref state 3))
      (loop for ftail on (nreverse fields)
            for f = (car ftail)
            do (emit "(~A~{ ~D ~D~})"
                     (car f)
                     (loop for p in (cdr f) collect (car p) collect (cdr p)))
               (when (cdr ftail) (emit " ")))
      (emit "))~%"))))

(defun nvsass-parse-class-name (line)
  "Return class name from CLASS \"<name>\" line, or NIL."
  (let ((s (trim line)))
    (when (prefixp "CLASS " s)
      (let* ((q1 (position #\" s))
             (q2 (and q1 (position #\" s :start (1+ q1)))))
        (and q1 q2 (subseq s (1+ q1) q2))))))

(defun nvsass-parse-op-line (line)
  "Return (NAME . VAL) from an OPCODES entry line, or NIL."
  (let ((eqpos (position #\= line)))
    (when eqpos
      (let* ((name (trim (subseq line 0 eqpos)))
             (rhs (trim (subseq line (1+ eqpos))))
             (semi (position #\; rhs)))
        (when (and (plusp (length name)) semi)
          (cons name (nvsass-parse-int (subseq rhs 0 semi) name)))))))

(let* ((in (need-setting "in"))
       (sm (string-downcase (need-setting "sm")))
       (cur nil)
       (in-alt nil)
       (mode nil)
       (ops nil)
       (enc nil))
  (emit ";;;; sidl-~A.lisp - NVIDIA ~A SASS SIDL instruction encodings (generated by tools/isagen/nvsass.lisp, do not edit).~%"
        sm (string-upcase sm))
  (emit ";;;; SPDX-License-Identifier: GPL-3.0-or-later~%~%")
  (emit-line "(in-package :isa.nvsass)")
  (emit-line "")
  (dolist (raw (file-lines in))
    (let* ((s (trim raw))
           (cls (nvsass-parse-class-name s)))
      (cond (cls
             (when cur (nvsass-emit-class sm cur (nreverse ops) (nreverse enc)))
             (setq cur cls in-alt nil mode nil ops nil enc nil))
            ((prefixp "ALTERNATE" s)
             (setq in-alt t mode nil))
            ((or in-alt (null cur))
             (when (null cur)
               (let ((f (nvsass-parse-legacy-field-line s)))
                 (when f (push f *legacy-fields*))))
             nil)
            ((string= s "OPCODES") (setq mode :ops))
            ((string= s "ENCODING") (setq mode :enc enc nil))
            ((or (string= s "CONDITIONS") (string= s "PROPERTIES")
                 (string= s "PREDICATES") (string= s "FORMAT") (prefixp "FORMAT " s))
             (setq mode nil))
            ((eq mode :ops)
             (let ((pair (nvsass-parse-op-line s)))
               (when pair (push pair ops))))
            ((and (eq mode :enc) (prefixp "BITS_" s))
             (push s enc))
            ((eq mode :enc)
             (push s enc)))))
  (when cur (nvsass-emit-class sm cur (nreverse ops) (nreverse enc))))
