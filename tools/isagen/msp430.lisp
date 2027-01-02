;;;; msp430.lisp - generate src/isa/msp430/gen/opcodes.lisp from GNU binutils
;;;;               include/opcode/msp430-decode.h and opcodes/msp430-decode.opc.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings (isagen.cmake):
;;;;   dir      GNU binutils source directory
;;;;   version  binutils version string
;;;;
;;;; Parses MSP430_Opcode_ID / MSP430_Condition from include/opcode/msp430-decode.h
;;;; and every /** VARY ... */ and /** <16-bit pattern> ... */ decoder rule from
;;;; opcodes/msp430-decode.opc, expands format-I/II/III patterns, verifies strict
;;;; pairwise 16-bit disjointness (zero exceptions), and emits defmsp430enc forms.

(in-package :isagen)

;;; ---- Parse include/opcode/msp430-decode.h ----------------------------------

(defun msp430-words (s)
  (let ((out nil) (n (length s)) (i 0))
    (loop while (< i n)
          do (loop while (and (< i n) (member (char s i) '(#\Space #\Tab #\Return #\Newline)))
                   do (incf i))
             (when (< i n)
               (let ((j i))
                 (loop while (and (< j n) (not (member (char s j) '(#\Space #\Tab #\Return #\Newline))))
                       do (incf j))
                 (push (subseq s i j) out)
                 (setq i j))))
    (nreverse out)))

(defun msp430-join (items sep)
  (with-output-to-string (o)
    (let ((first t))
      (dolist (x items)
        (unless first (write-string sep o))
        (setq first nil)
        (write-string x o)))))

(defun msp430-parse-enum-prefix (text prefix)
  "Extract enum member names starting with PREFIX in declaration order."
  (let ((names nil) (n (length text)) (i 0) (plen (length prefix)))
    (loop while (< i n)
          do (let ((pos (search prefix text :start2 i)))
               (cond
                 ((not pos) (return))
                 ((and (> pos 0)
                       (let ((c (char text (1- pos))))
                         (or (alphanumericp c) (char= c #\_))))
                   (setq i (+ pos plen)))
                 (t
                   (let ((j (+ pos plen)))
                     (loop while (and (< j n)
                                      (let ((c (char text j)))
                                        (or (alphanumericp c) (char= c #\_))))
                           do (incf j))
                     (let ((sym (subseq text (+ pos plen) j)))
                       (unless (member sym names :test #'string=)
                         (push sym names)))
                     (setq i j))))))
    (nreverse names)))

;;; ---- Parse opcodes/msp430-decode.opc ---------------------------------------

(defun msp430-extract-opc-rules (text)
  "Extract all /** ... */ rule blocks from msp430-decode.opc.
Returns (values vary-table pattern-rules) where vary-table maps var -> list of bitstrings
and pattern-rules is a list of (tokens comment-str body-str)."
  (let ((vary (make-hash-table :test 'equal))
        (rules nil)
        (n (length text))
        (i 0))
    (loop while (< i n)
          do (let ((s (search "/**" text :start2 i)))
               (if (not s)
                   (return)
                   (let ((e (search "*/" text :start2 (+ s 3))))
                     (unless e (die "msp430: unterminated /** rule"))
                     (let* ((inside (trim (subseq text (+ s 3) e)))
                            (next-s (or (search "/**" text :start2 (+ e 2)) n))
                            (body (subseq text (+ e 2) next-s)))
                       (when (plusp (length inside))
                         (let* ((tab-pos (position #\Tab inside))
                                (pat-part (trim (if tab-pos (subseq inside 0 tab-pos) inside)))
                                (cmt-part (if tab-pos (trim (subseq inside (1+ tab-pos))) ""))
                                (toks (msp430-words pat-part)))
                           (cond
                             ((and toks (string= (first toks) "VARY"))
                              (setf (gethash (second toks) vary) (cddr toks)))
                             (toks
                              (push (list toks cmt-part body) rules)))))
                       (setq i (+ e 2)))))))
    (values vary (nreverse rules))))

(defun msp430-pattern-to-spec (bitstr)
  "Convert a 16-char pattern string of 0/1/letter chars into (values mask val definsn-str).
Consecutive identical letters become a single field <name>:<width>."
  (unless (= (length bitstr) 16)
    (die "msp430: pattern ~S has length ~D (expected 16)" bitstr (length bitstr)))
  (let ((mask 0) (val 0) (parts nil) (i 0))
    (loop while (< i 16)
          do (let ((c (char bitstr i)))
               (cond
                 ((or (char= c #\0) (char= c #\1))
                  (let ((j i))
                    (loop while (and (< j 16) (or (char= (char bitstr j) #\0)
                                                  (char= (char bitstr j) #\1)))
                          do (let ((bit (- 15 j)))
                               (setq mask (logior mask (ash 1 bit)))
                               (when (char= (char bitstr j) #\1)
                                 (setq val (logior val (ash 1 bit)))))
                             (incf j))
                    (push (subseq bitstr i j) parts)
                    (setq i j)))
                 (t
                  (let ((j i))
                    (loop while (and (< j 16) (char= (char bitstr j) c))
                          do (incf j))
                    (push (format nil "~C:~D" c (- j i)) parts)
                    (setq i j))))))
    (values mask val (msp430-join (nreverse parts) " "))))

(defun msp430-named-pattern (tokens field-map)
  "Expand TOKENS (list of 0/1 bits or named fields) into a 16-bit (values mask val enc-str).
FIELD-MAP is an alist ((tok-str . ((bit-or-fname width) ...)) ...)."
  (let ((segs nil) (bits 0) (mask 0) (val 0))
    (labels ((emit-const (s)
               (dotimes (k (length s))
                 (let ((c (char s k))
                       (b (- 15 bits)))
                   (unless (or (char= c #\0) (char= c #\1))
                     (die "msp430: bad const bit ~C in ~S" c s))
                   (setq mask (logior mask (ash 1 b)))
                   (when (char= c #\1) (setq val (logior val (ash 1 b))))
                   (incf bits)))
               (push s segs))
             (emit-field (fname w)
               (push (format nil "~A:~D" fname w) segs)
               (incf bits w)))
      (dolist (tok tokens)
        (let ((entry (assoc tok field-map :test #'string=)))
          (cond
            (entry
             (dolist (item (cdr entry))
               (if (stringp item)
                   (emit-const item)
                   (emit-field (first item) (second item)))))
            ((every (lambda (c) (or (char= c #\0) (char= c #\1))) tok)
             (emit-const tok))
            (t (die "msp430: unknown pattern token ~S" tok))))))
    (unless (= bits 16)
      (die "msp430: expanded pattern ~S has ~D bits (expected 16)" tokens bits))
    ;; Merge adjacent constant bit strings for neat definsn formatting
    (let ((merged nil))
      (dolist (s (nreverse segs))
        (if (and merged
                 (every (lambda (c) (or (char= c #\0) (char= c #\1))) s)
                 (every (lambda (c) (or (char= c #\0) (char= c #\1))) (first merged)))
            (setf (first merged) (concatenate 'string (first merged) s))
            (push s merged)))
      (values mask val (msp430-join (nreverse merged) " ")))))

(defun msp430-bits4 (n)
  (format nil "~4,'0B" (logand n 15)))

(defun msp430-bits3 (n)
  (format nil "~3,'0B" (logand n 7)))

;;; ---- Main MSP430 generator -------------------------------------------------

(defun msp430 ()
  (let* ((dir (need-setting "dir"))
         (version (need-setting "version"))
         (h-text (file-string (format nil "~A/include/opcode/msp430-decode.h" dir)))
         (opc-text (file-string (format nil "~A/opcodes/msp430-decode.opc" dir)))
         (opc-ids (msp430-parse-enum-prefix h-text "MSO_"))
         (conds (msp430-parse-enum-prefix h-text "MSC_")))
    (unless (= (length conds) 8)
      (die "msp430: expected 8 MSC_* conditions in msp430-decode.h, got ~D" (length conds)))
    (multiple-value-bind (vary rules) (msp430-extract-opc-rules opc-text)
      (let ((dopcs (gethash "dopc" vary))
            (out nil)
            (seen-430x-keys (make-hash-table :test 'equal)))
        (unless (= (length dopcs) 12)
          (die "msp430: expected 12 VARY dopc entries in msp430-decode.opc, got ~D" (length dopcs)))
        (flet ((emit-rec (sym enc ext mnem mask val)
                 (push (list sym enc ext mnem mask val) out)))

          ;; 1. Verify & expand every rule parsed from opcodes/msp430-decode.opc
          (dolist (rule rules)
            (destructuring-bind (toks cmt body) rule
              (let ((pat-key (msp430-join toks " ")))
                (cond
                  ;; Format I: dopc sreg a b as dreg (12 double-operand instructions)
                  ((string= (first toks) "dopc")
                   (let ((names '("mov" "add" "addc" "subc" "sub" "cmp"
                                  "dadd" "bit" "bic" "bis" "xor" "and")))
                     (unless (= (length dopcs) (length names))
                       (die "msp430: dopc count mismatch"))
                     (loop for bits in dopcs for name in names
                           do (unless (member name opc-ids :test #'string=)
                                (die "msp430: ~A not in MSO_* enum" name))
                              (multiple-value-bind (m v enc)
                                  (msp430-named-pattern
                                   toks
                                   (list (cons "dopc" (list bits))
                                         '("sreg" ("rs" 4))
                                         '("a"    ("ad" 1))
                                         '("b"    ("bw" 1))
                                         '("as"   ("as" 2))
                                         '("dreg" ("rd" 4))))
                                (emit-rec name enc ":msp430" name m v)))))

                  ;; Format II: 0001 00so c b ad dreg (RRC, SWPB, RRA, SXT, PUSH, CALL; RETI handled below)
                  ((string= pat-key "0001 00so c b ad dreg")
                   (dolist (spec '(("rrc"  "00" "0" t)
                                   ("swpb" "00" "1" nil)
                                   ("rra"  "01" "0" t)
                                   ("sxt"  "01" "1" nil)
                                   ("push" "10" "0" t)
                                   ("call" "10" "1" nil)))
                     (destructuring-bind (name so-b c-b has-bw) spec
                       (unless (member name opc-ids :test #'string=)
                         (die "msp430: ~A not in MSO_* enum" name))
                       (multiple-value-bind (m v enc)
                           (msp430-named-pattern
                            toks
                            (list (cons "00so" (list (concatenate 'string "00" so-b)))
                                  (cons "c"    (list c-b))
                                  (cons "b"    (if has-bw '(("bw" 1)) '("0")))
                                  '("ad"   ("as" 2))
                                  '("dreg" ("rd" 4))))
                         (emit-rec name enc ":msp430" name m v)))))

                  ;; Format III: 001jmp aa addrlsbs (8 conditional/unconditional jumps from MSC_* enum)
                  ((string= pat-key "001jmp aa addrlsbs")
                   (loop for idx from 0 below 8 for cname in conds
                         for jname = (if (string= cname "true") "jmp" (concatenate 'string "j" cname))
                         do (multiple-value-bind (m v enc)
                                (msp430-named-pattern
                                 (list "001" (msp430-bits3 idx) "disp")
                                 '(("disp" ("disp10" 10))))
                              (emit-rec jname enc ":msp430" jname m v))))

                  ;; MSP430X extension word: 0001 1srx t l 00 dsxt
                  ((string= pat-key "0001 1srx t l 00 dsxt")
                   (multiple-value-bind (m v enc)
                       (msp430-named-pattern
                        toks
                        '(("1srx" "1" ("srx" 3))
                          ("t"    ("tbit" 1))
                          ("l"    ("al" 1))
                          ("dsxt" ("dsxt" 4))))
                     (emit-rec "ext-word" enc ":msp430x" "ext" m v)))

                  ;; RETI: 0001 0011 0000 0000 (base MSP430 + MSP430X 20-bit PC restore)
                  ((string= pat-key "0001 0011 0000 0000")
                   (multiple-value-bind (m v enc) (msp430-named-pattern toks nil)
                     (emit-rec "reti" enc ":msp430" "reti" m v)))

                  ;; CALLA forms (MSP430X)
                  ((string= pat-key "0001 0011 01as dstr")
                   (multiple-value-bind (m v enc)
                       (msp430-named-pattern toks '(("01as" "01" ("as" 2)) ("dstr" ("rd" 4))))
                     (emit-rec "calla-ea" enc ":msp430x" "calla" m v)))
                  ((string= pat-key "0001 0011 1000 extb")
                   (multiple-value-bind (m v enc)
                       (msp430-named-pattern toks '(("extb" ("ext4" 4))))
                     (emit-rec "calla-abs" enc ":msp430x" "calla" m v)))
                  ((string= pat-key "0001 0011 1001 extb")
                   (multiple-value-bind (m v enc)
                       (msp430-named-pattern toks '(("extb" ("ext4" 4))))
                     (emit-rec "calla-sym" enc ":msp430x" "calla" m v)))
                  ((string= pat-key "0001 0011 1011 extb")
                   (multiple-value-bind (m v enc)
                       (msp430-named-pattern toks '(("extb" ("ext4" 4))))
                     (emit-rec "calla-imm" enc ":msp430x" "calla" m v)))

                  ;; PUSHM / POPM (MSP430X)
                  ((string= pat-key "0001 010w bits srcr")
                   (multiple-value-bind (m v enc)
                       (msp430-named-pattern toks '(("010w" "010" ("w" 1)) ("bits" ("cnt" 4)) ("srcr" ("rs" 4))))
                     (emit-rec "pushm" enc ":msp430x" "pushm" m v)))
                  ((string= pat-key "0001 011w bits dstr")
                   (multiple-value-bind (m v enc)
                       (msp430-named-pattern toks '(("011w" "011" ("w" 1)) ("bits" ("cnt" 4)) ("dstr" ("rd" 4))))
                     (emit-rec "popm" enc ":msp430x" "popm" m v)))

                  ;; MSP430X multi-bit rotates: 0000 btXX 010w dstr
                  ((and (= (length toks) 4)
                        (string= (first toks) "0000")
                        (string= (third toks) "010w"))
                   (let* ((op (subseq (second toks) 2 4))
                          (name (cond ((string= op "00") "rrcm")
                                      ((string= op "01") "rram")
                                      ((string= op "10") "rlam")
                                      ((string= op "11") "rrum")
                                      (t (die "msp430: unknown rotate op ~S" pat-key)))))
                     (multiple-value-bind (m v enc)
                         (msp430-named-pattern
                          toks
                          (list (list (second toks) '("cnt" 2) op)
                                '("010w" "010" ("w" 1))
                                '("dstr" ("rd" 4))))
                       (emit-rec name enc ":msp430x" name m v))))

                  ;; MSP430X 20-bit address ops: 0000 srcr XXXX dstr
                  ((and (= (length toks) 4)
                        (string= (first toks) "0000")
                        (string= (second toks) "srcr")
                        (string= (fourth toks) "dstr"))
                   ;; Deduplicate identical binutils rule (0000 srcr 1011 dstr appears twice in msp430-decode.opc)
                   (unless (gethash pat-key seen-430x-keys)
                     (setf (gethash pat-key seen-430x-keys) t)
                     (let* ((subop (third toks))
                            (spec (cond
                                    ((string= subop "0000") '("mova-ind"   "mova" "rs"   "rd"))
                                    ((string= subop "0001") '("mova-inc"   "mova" "rs"   "rd"))
                                    ((string= subop "0010") '("mova-abs-r" "mova" "ext4" "rd"))
                                    ((string= subop "0011") '("mova-idx-r" "mova" "rs"   "rd"))
                                    ((string= subop "0110") '("mova-r-abs" "mova" "rs"   "ext4"))
                                    ((string= subop "0111") '("mova-r-idx" "mova" "rs"   "rd"))
                                    ((string= subop "1000") '("mova-imm"   "mova" "ext4" "rd"))
                                    ((string= subop "1001") '("cmpa-imm"   "cmpa" "ext4" "rd"))
                                    ((string= subop "1010") '("adda-imm"   "adda" "ext4" "rd"))
                                    ((string= subop "1011") '("suba-imm"   "suba" "ext4" "rd"))
                                    ((string= subop "1100") '("mova-reg"   "mova" "rs"   "rd"))
                                    ((string= subop "1101") '("cmpa-reg"   "cmpa" "rs"   "rd"))
                                    ((string= subop "1110") '("adda-reg"   "adda" "rs"   "rd"))
                                    ((string= subop "1111") '("suba-reg"   "suba" "rs"   "rd"))
                                    (t (die "msp430: unknown 430x subop ~S (~A)" pat-key cmt)))))
                       (destructuring-bind (name mnem f1 f2) spec
                         (multiple-value-bind (m v enc)
                             (msp430-named-pattern
                              toks
                              (list (list "srcr" (list f1 4))
                                    (list "dstr" (list f2 4))))
                           (emit-rec name enc ":msp430x" mnem m v))))))

                  (t (die "msp430: unhandled opc rule ~S (~A / ~A)" pat-key cmt
                          (subseq body 0 (min 40 (length body)))))))))

        ;; Strict pairwise 16-bit disjointness check (zero exceptions!)
        (setq out (nreverse out))
        (let ((vec (coerce out 'vector)))
          (dotimes (i (length vec))
            (loop for j from (1+ i) below (length vec)
                  do (destructuring-bind (s1 e1 x1 m1 k1 v1) (aref vec i)
                       (declare (ignore e1 m1))
                       (destructuring-bind (s2 e2 x2 m2 k2 v2) (aref vec j)
                         (declare (ignore e2 m2))
                         (let ((cm (logand k1 k2)))
                           (when (= (logand v1 cm) (logand v2 cm))
                             (die "msp430: overlapping encodings ~A (~A ~4,'0X/~4,'0X) and ~A (~A ~4,'0X/~4,'0X)"
                                  s1 x1 k1 v1 s2 x2 k2 v2))))))))

        (emit-line ";;;; opcodes.lisp - TI MSP430 / MSP430X instruction encodings (generated, do not edit).")
        (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
        (emit-line ";;;;")
        (emit ";;;; GENERATED by tools/isagen (msp430.lisp) from GNU binutils ~A,~%" version)
        (emit-line ";;;; include/opcode/msp430-decode.h and opcodes/msp430-decode.opc (GPL-3.0-or-later) [BINUTILS].")
        (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target msp430-regen")
        (emit-line ";;;; (src/isa/msp430/README.md).")
        (emit-line)
        (emit-line "(in-package :isa.msp430)")
        (emit-line)
        (dolist (r out)
          (destructuring-bind (sym enc ext mnem mask val) r
            (declare (ignore mask val))
            (emit-line (format nil "(defmsp430enc ~A ~S :ext ~A :mnem ~S)" sym enc ext mnem)))))))))

(msp430)
