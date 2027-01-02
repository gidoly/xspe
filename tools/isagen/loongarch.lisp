;;;; loongarch.lisp - QEMU's LoongArch decodetree as src/isa/loongarch/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: dir (QEMU's target/loongarch), version ("commit HASH"). It reads
;;;; insns.decode (GPL-2.0-or-later) and the availability of each instruction in
;;;; tcg/insn_trans/*.c.inc (TRANS / TRANS64, or the avail_* test in a trans_
;;;; function). A name with no translator is refused. The output is one
;;;; (deflaenc ...) per instruction, in the decode file's order. Field order
;;;; follows QEMU's decodetree: the first component of a split field is the
;;;; most significant part of the value. !function=shl_N and plus_1 are a shift
;;;; and a bias of the value, not extra instruction bits. The words checked at
;;;; the end are the ones LLVM's assembler writes for the same instructions.
;;;;
;;;; QEMU does not have the virtualisation (LVZ) and binary translation (LBT)
;;;; extensions, nor XVHSELI.D. Their rows are binutils' opcodes/loongarch-opc.c
;;;; (settings binutils, its folder, and binutils-version), after QEMU's.

(in-package :isagen)

(defvar *la-feat-order*
  '(:base :la64 :fp :f :d :lsx :lasx :lam :lam-bh :lamcas :crc :iocsr
    :frecipe :llacq :lspw :scq :lvz :lbt :undoc))

(defvar *la-trans-files*
  '("trans_arith.c.inc" "trans_atomic.c.inc" "trans_bit.c.inc" "trans_branch.c.inc"
    "trans_extra.c.inc" "trans_farith.c.inc" "trans_fcmp.c.inc" "trans_fcnv.c.inc"
    "trans_fmemory.c.inc" "trans_fmov.c.inc" "trans_memory.c.inc" "trans_privileged.c.inc"
    "trans_shift.c.inc" "trans_vec.c.inc"))

(defun la-avail-feats (name)
  "the model features of QEMU's avail_NAME, or NIL when NAME does not gate the instruction"
  (cond ((string= name "ALL") '(:base))
        ((string= name "64") '(:la64))
        ((string= name "FP") '(:fp))
        ((string= name "FP_SP") '(:f))
        ((string= name "FP_DP") '(:d))
        ((string= name "LSPW") '(:lspw))
        ((string= name "LAM") '(:lam))
        ((string= name "LAM_BH") '(:lam-bh))
        ((string= name "LAMCAS") '(:lamcas))
        ((string= name "LSX") '(:lsx))
        ((string= name "LASX") '(:lasx))
        ((string= name "SCQ") '(:scq))
        ((string= name "IOCSR") '(:iocsr))
        ((string= name "CRC") '(:crc))
        ((string= name "FRECIPE") '(:frecipe))
        ((string= name "FRECIPE_FP_SP") '(:frecipe :f))
        ((string= name "FRECIPE_FP_DP") '(:frecipe :d))
        ((string= name "FRECIPE_LSX") '(:frecipe :lsx))
        ((string= name "FRECIPE_LASX") '(:frecipe :lasx))
        ((string= name "LLACQ_SCREL") '(:llacq))
        ((string= name "LLACQ_SCREL_64") '(:llacq :la64))
        ((string= name "DBAR_HINT") nil)
        (t (die "unknown availability ~A" name))))

(defun la-order-feats (feats)
  "FEATS in *LA-FEAT-ORDER*, with no duplicate, or :base when nothing remains"
  (let ((out nil))
    (dolist (k *la-feat-order*)
      (when (member k feats) (push k out)))
    (dolist (k feats)
      (unless (member k *la-feat-order*) (die "feature ~S is not ordered" k)))
    (or (nreverse out) '(:base))))

(defun la-ident-char-p (c)
  (and c (or (char= c #\_) (and (< (char-code c) 128) (alphanumericp c)))))

(defun la-starts (text i s)
  (and (<= (+ i (length s)) (length text)) (string= s text :start2 i :end2 (+ i (length s)))))

(defun la-boundary-p (text i)
  "true when I is not in the middle of an identifier"
  (or (zerop i) (not (la-ident-char-p (char text (1- i))))))

(defun la-read-ident (text i)
  (let ((j i))
    (loop while (and (< j (length text)) (la-ident-char-p (char text j))) do (incf j))
    (values (subseq text i j) j)))

(defun la-strip-c (s)
  "S with // and /* */ comments removed. A newline inside a block comment stays, so line numbers of the
   rest do not matter: the scanner only needs the tokens"
  (let ((o (make-string-output-stream)) (i 0) (n (length s)) (state :code))
    (loop while (< i n)
          do (let ((c (char s i)))
               (case state
                 (:code
                   (cond ((and (char= c #\/) (< (1+ i) n) (char= (char s (1+ i)) #\/))
                          (setq state :line) (incf i 2))
                         ((and (char= c #\/) (< (1+ i) n) (char= (char s (1+ i)) #\*))
                          (setq state :block) (incf i 2))
                         ((char= c #\")
                          (write-char c o) (setq state :str) (incf i))
                         (t (write-char c o) (incf i))))
                 (:line
                   (when (char= c #\Newline) (write-char c o) (setq state :code))
                   (incf i))
                 (:block
                   (cond ((and (char= c #\*) (< (1+ i) n) (char= (char s (1+ i)) #\/))
                          (setq state :code) (incf i 2))
                         (t (when (char= c #\Newline) (write-char c o)) (incf i))))
                 (:str
                   (write-char c o)
                   (cond ((and (char= c #\\) (< (1+ i) n))
                          (write-char (char s (1+ i)) o) (incf i 2))
                         ((char= c #\") (setq state :code) (incf i))
                         (t (incf i)))))))
    (get-output-stream-string o)))

(defun la-join-continuations (s)
  "S with backslash-newline splices removed"
  (let ((o (make-string-output-stream)) (i 0) (n (length s)))
    (loop while (< i n)
          do (let ((c (char s i)))
               (cond ((and (char= c #\\) (< (1+ i) n) (char= (char s (1+ i)) #\Newline))
                      (incf i 2))
                     ((and (char= c #\\) (< (+ i 2) n) (char= (char s (1+ i)) #\Return)
                           (char= (char s (+ i 2)) #\Newline))
                      (incf i 3))
                     (t (write-char c o) (incf i)))))
    (get-output-stream-string o)))

(defun la-hash-comments (s)
  "S with each # comment removed (the decode file's comments)"
  (let ((o (make-string-output-stream)) (i 0) (n (length s)))
    (loop while (< i n)
          do (let ((c (char s i)))
               (cond ((char= c #\#)
                      (loop while (and (< i n) (char/= (char s i) #\Newline)) do (incf i)))
                     (t (write-char c o) (incf i)))))
    (get-output-stream-string o)))

(defun la-lines (s)
  (split s (string #\Newline)))

(defun la-tokens (line)
  (split (trim line) (coerce '(#\Space #\Tab) 'string)))

;;; ---- availability -------------------------------------------------------

(defun la-put-feat (tab name feats src)
  "record NAME's features. A real function (:func) replaces a macro, and the later function replaces the
   earlier one. A macro does not replace a function (the user-only stub is the macro)"
  (let ((old (gethash name tab)))
    (when (or (null old) (eq src :func) (and (eq src :macro) (eq (cdr old) :macro)))
      (unless (and old (eq (cdr old) :func) (eq src :macro))
        (setf (gethash name tab) (cons (la-order-feats feats) src))))))

(defun la-top-args (text start end)
  "the top-level comma-separated arguments of TEXT from START to END"
  (let ((out nil) (i start) (depth 0) (beg start))
    (loop while (< i end)
          do (let ((c (char text i)))
               (cond ((char= c #\() (incf depth))
                     ((char= c #\)) (decf depth))
                     ((and (char= c #\,) (zerop depth))
                      (push (trim (subseq text beg i)) out)
                      (setq beg (1+ i)))))
             (incf i))
    (push (trim (subseq text beg end)) out)
    (nreverse out)))

(defun la-match-paren (text i)
  "the index of the parenthesis that closes the one at I, I at the '('"
  (let ((depth 0) (n (length text)) (j i))
    (loop while (< j n)
          do (let ((c (char text j)))
               (cond ((char= c #\() (incf depth))
                     ((char= c #\))
                      (decf depth)
                      (when (zerop depth) (return j)))))
             (incf j))
    (or (and (< j n) j) (die "unbalanced parenthesis at ~A" (subseq text i (min n (+ i 40)))))))

(defun la-avails-in (text start end)
  "the avail_ names used in TEXT between START and END"
  (let ((out nil) (i start))
    (loop while (< i end)
          do (if (and (la-starts text i "avail_") (la-boundary-p text i))
                 (multiple-value-bind (name j) (la-read-ident text (+ i 6))
                   (when (plusp (length name)) (push name out))
                   (setq i j))
                 (incf i)))
    (nreverse out)))

(defun la-feats-of-avails (names)
  (la-order-feats (mapcan #'la-avail-feats names)))

(defun la-scan-call (text i sixty-four tab)
  "TRANS( or TRANS64( at I, which points at the parenthesis"
  (let* ((close (la-match-paren text i))
         (args (la-top-args text (1+ i) close)))
    (when (< (length args) 2) (die "TRANS call needs a name and an availability: ~A" (subseq text i close)))
    (let ((feats (la-avail-feats (second args))))
      (when sixty-four (setq feats (append '(:la64) feats)))
      (la-put-feat tab (first args) feats :func))))

(defun la-fn-body-end (text brace)
  "the index just past the function body whose opening brace is at BRACE"
  (let ((depth 0) (n (length text)) (j brace) (state :code) (end nil))
    (loop while (and (< j n) (null end))
          do (let ((c (char text j)))
               (case state
                 (:code
                   (cond ((char= c #\") (setq state :str))
                         ((char= c #\{) (incf depth))
                         ((char= c #\})
                          (decf depth)
                          (when (zerop depth) (setq end (1+ j))))))
                 (:str
                   (cond ((and (char= c #\\) (< (1+ j) n)) (incf j))
                         ((char= c #\") (setq state :code)))))
               (incf j)))
    (or end (die "unbalanced brace at ~A" (subseq text brace (min n (+ brace 40)))))))

(defun la-scan-static (text i tab)
  "static bool trans_NAME at I, I pointing at the name. A '##' paste is not a function"
  (multiple-value-bind (name j) (la-read-ident text i)
    (when (plusp (length name))
      (let ((brace (position #\{ text :start j)))
        (unless brace (die "trans_~A has no body" name))
        (let ((end (la-fn-body-end text brace)))
          (la-put-feat tab name (la-feats-of-avails (la-avails-in text j end)) :func))))))

(defun la-define-macro (text i macros)
  "a #define at I (I at the 'd' of define). Record it when its body pastes trans_##"
  (let ((line-end (or (position #\Newline text :start i) (length text)))
        (k i))
    (loop while (and (< k (length text)) (la-ident-char-p (char text k))) do (incf k))
    (when (and (< k (length text)) (char= (char text k) #\())
      (let* ((close (la-match-paren text k))
             (params (la-top-args text (1+ k) close))
             (body (subseq text (1+ close) line-end))
             (paste (search "trans_##" body)))
        (when paste
          (let ((p (+ paste (length "trans_##"))))
            (loop while (and (< p (length body)) (find (char body p) '(#\Space #\Tab))) do (incf p))
            (multiple-value-bind (pname pj) (la-read-ident body p)
              (declare (ignore pj))
              (let ((idx (position pname params :test #'string=)))
                (unless idx (die "trans_## ~A is not a parameter of ~A" pname (subseq text i k)))
                (setf (gethash (subseq text i k) macros)
                      (list idx (la-feats-of-avails (la-avails-in body 0 (length body)))))))))))))

(defun la-scan-invocations (text macros tab)
  "lines that call a translator macro recorded in MACROS. The call may contain spaces, so the
   whole line is matched, not its first token"
  (dolist (line (la-lines text))
    (let ((s (trim line)))
      (when (and (plusp (length s)) (char/= (char s 0) #\#))
        (let ((paren (position #\( s)))
          (when (and paren (plusp paren) (every #'la-ident-char-p (subseq s 0 paren)))
            (let ((mac (gethash (subseq s 0 paren) macros)))
              (when mac
                (let* ((close (la-match-paren s paren))
                       (args (la-top-args s (1+ paren) close)))
                  (unless (< (first mac) (length args))
                    (die "translator call ~A does not pass the pasted name" line))
                  (la-put-feat tab (nth (first mac) args) (second mac) :macro))))))))))

(defun la-scan-file (text tab macros)
  (let ((n (length text)) (i 0))
    (loop while (< i n)
          do (cond ((and (la-starts text i "TRANS64(") (la-boundary-p text i))
                     (la-scan-call text (+ i 7) t tab)
                     (setq i (+ i 7)))
                    ((and (la-starts text i "TRANS(") (la-boundary-p text i))
                     (la-scan-call text (+ i 5) nil tab)
                     (setq i (+ i 5)))
                    ((and (la-starts text i "static bool trans_") (la-boundary-p text i)
                          (< (+ i 18) n) (la-ident-char-p (char text (+ i 18))))
                     (la-scan-static text (+ i 18) tab)
                     (setq i (+ i 18)))
                    ((and (or (zerop i) (char= (char text (1- i)) #\Newline))
                          (la-starts text i "#define ")
                          (la-ident-char-p (char text (+ i 8))))
                     (la-define-macro text (+ i 8) macros)
                     (setq i (+ i 8)))
                    (t (incf i)))))
  (la-scan-invocations text macros tab))

(defun la-features (dir)
  "decode-name -> (features . :func/:macro) from tcg/insn_trans"
  (let ((tab (make-hash-table :test #'equal))
        (macros (make-hash-table :test #'equal)))
    (dolist (name *la-trans-files* tab)
      (let ((path (format nil "~A/tcg/insn_trans/~A" dir name)))
        (la-scan-file (la-join-continuations (la-strip-c (file-string path))) tab macros)))))

;;; ---- the decode file ----------------------------------------------------

(defun la-bit-token-p (tok)
  (and (plusp (length tok)) (every (lambda (c) (find c "01.")) tok)))

(defun la-field-spec (tok)
  "TOK as name:width or name:swidth, or NIL. A numeric name is a decodetree component, not a field"
  (let ((c (position #\: tok)))
    (when (and c (plusp c) (< c (1- (length tok))))
      (let* ((name (subseq tok 0 c))
             (rest (subseq tok (1+ c)))
             (signed (and (plusp (length rest)) (char= (char rest 0) #\s)))
             (num (if signed (subseq rest 1) rest)))
        (when (and (every #'la-ident-char-p name)
                   (not (every #'digit-char-p name))
                   (plusp (length num)) (every #'digit-char-p num))
          (list name (parse-integer num) signed))))))

(defun la-comp-spec (tok)
  "TOK as pos:width or pos:swidth (a % field's component), or NIL"
  (let ((c (position #\: tok)))
    (when (and c (plusp c) (< c (1- (length tok))))
      (let* ((pos (subseq tok 0 c))
             (rest (subseq tok (1+ c)))
             (signed (and (plusp (length rest)) (char= (char rest 0) #\s)))
             (num (if signed (subseq rest 1) rest)))
        (when (and (every #'digit-char-p pos) (plusp (length num)) (every #'digit-char-p num))
          (list (parse-integer pos) (parse-integer num) signed))))))

(defun la-blank-bits ()
  (make-array 32 :initial-element nil))

(defun la-copy-bits (bits)
  (let ((a (la-blank-bits)))
    (dotimes (i 32 a) (setf (aref a i) (aref bits i)))))

(defun la-parse-pattern (tokens ctx)
  "the 32 bits of TOKENS, MSB first, and the tokens that follow the pattern.
   Each bit is :dot, (:bit 0 or 1) or (:field name lsb width signed)"
  (let ((bits (la-blank-bits)) (at 32) (rest tokens))
    (loop while rest
          do (let ((tok (car rest)))
               (cond ((or (char= (char tok 0) #\&) (char= (char tok 0) #\@)
                          (position #\= tok) (string= tok "{") (string= tok "}"))
                      (return))
                     ((la-bit-token-p tok)
                      (loop for ch across tok
                            do (when (zerop at) (die "~A: more than 32 bits at ~A" ctx tok))
                               (decf at)
                               (setf (aref bits at)
                                     (if (char= ch #\.) :dot (list :bit (if (char= ch #\1) 1 0)))))
                      (pop rest))
                     ((la-field-spec tok)
                      (let* ((spec (la-field-spec tok))
                             (name (first spec)) (w (second spec)) (signed (third spec)))
                        (when (< at w) (die "~A: field ~A does not fit" ctx name))
                        (decf at w)
                        (dotimes (k w)
                          (setf (aref bits (+ at k)) (list :field name at w signed))))
                      (pop rest))
                     (t (die "~A: bad token ~A" ctx tok)))))
    (when (/= at 0) (die "~A: ~D bits, not 32" ctx (- 32 at)))
    (dotimes (i 32)
      (unless (aref bits i) (die "~A: bit ~D is empty" ctx i)))
    (values bits rest)))

(defun la-part-name (base index n)
  "the encoding-field name of component INDEX (0 is the most significant) of an N-component value BASE"
  (case n
    (1 base)
    (2 (concatenate 'string base (if (zerop index) "hi" "lo")))
    (t (format nil "~A~D" base index))))

(defun la-paint (bits base components ctx)
  "write COMPONENTS of value BASE onto the dots of BITS. -> the immediate recipe"
  (let ((n (length components)) (parts nil))
    (loop for comp in components for index from 0
          do (let ((lsb (first comp)) (w (second comp)) (signed (third comp))
                   (pname (la-part-name base index n)))
               (when (or (< lsb 0) (> (+ lsb w) 32) (zerop w))
                 (die "~A: ~A component ~A is outside the word" ctx base comp))
               (dotimes (k w)
                 (let ((b (aref bits (+ lsb k))))
                   (unless (eq b :dot)
                     (die "~A: ~A bit ~D is already ~S" ctx base (+ lsb k) b))
                   (setf (aref bits (+ lsb k)) (list :field pname lsb w signed))))
               (push (list pname w) parts)))
    (list base :signed (third (first components)) :shl 0 :bias 0 :parts (nreverse parts))))

(defun la-set-shift (recipe fn ctx)
  (cond ((string= fn "shl_1") (setf (getf (cdr recipe) :shl) 1))
        ((string= fn "shl_2") (setf (getf (cdr recipe) :shl) 2))
        ((string= fn "shl_3") (setf (getf (cdr recipe) :shl) 3))
        ((string= fn "plus_1") (setf (getf (cdr recipe) :bias) 1))
        (t (die "~A: unknown !function ~A" ctx fn)))
  recipe)

(defun la-parse-percent (tokens ctx fields)
  "%name components !function=... into the FIELDS table"
  (let* ((name (subseq (first tokens) 1))
         (comps nil) (fn nil))
    (dolist (tok (rest tokens))
      (cond ((prefixp "!function=" tok) (setq fn (subseq tok 10)))
            ((la-comp-spec tok) (push (la-comp-spec tok) comps))
            (t (die "~A: bad field token ~A" ctx tok))))
    (unless comps (die "~A: %~A has no bits" ctx name))
    (when (gethash name fields) (die "~A: %~A is defined twice" ctx name))
    (setf (gethash name fields) (list (nreverse comps) fn))))

(defun la-parse-argset (tokens ctx argsets)
  (let ((name (subseq (first tokens) 1)))
    (when (gethash name argsets) (die "~A: &~A is defined twice" ctx name))
    (dolist (a (rest tokens))
      (unless (every #'la-ident-char-p a) (die "~A: bad argument ~A" ctx a)))
    ;; a cons, so an empty argument set is present and not "missing"
    (setf (gethash name argsets) (cons :args (rest tokens)))))

(defun la-format-args (tail ctx argsets)
  "the argument names of TAIL's &argset, and TAIL without that token"
  (let ((args nil) (rest nil) (saw nil))
    (dolist (tok tail)
      (cond ((and (plusp (length tok)) (char= (char tok 0) #\&))
             (when saw (die "~A: two argument sets" ctx))
             (setq saw t)
             (let ((a (gethash (subseq tok 1) argsets)))
               (unless a (die "~A: unknown argument set ~A" ctx tok))
               (setq args (cdr a))))
            (t (push tok rest))))
    (unless saw (die "~A: a format needs an argument set" ctx))
    (values args (nreverse rest))))

(defun la-direct-imms (bits imms)
  "recipes for signed fields written in the pattern, other than parts of IMMS"
  (let ((used nil) (out nil))
    (dolist (imm imms)
      (dolist (p (getf (cdr imm) :parts))
        (push (first p) used))
      (when (eq (second imm) :const) (push (first imm) used)))
    (dotimes (i 32)
      (let ((b (aref bits i)))
        (when (and (consp b) (eq (car b) :field) (= i (third b)) (fifth b)
                   (not (member (second b) used :test #'string=)))
          (push (list (second b) :signed t :shl 0 :bias 0
                      :parts (list (list (second b) (fourth b))))
                out)
          (push (second b) used))))
    (nreverse out)))

(defun la-merge-bit (a b ctx i)
  "one bit of an instruction pattern A over a format pattern B"
  (cond ((eq a :dot) b)
        ((eq b :dot) a)
        ((and (consp a) (eq (car a) :bit) (equal a b)) a)
        (t (die "~A: bit ~D conflicts: instruction ~S, format ~S" ctx i a b))))

(defun la-overlay (insn fmt ctx)
  (let ((out (la-blank-bits)))
    (dotimes (i 32 out)
      (setf (aref out i) (la-merge-bit (aref insn i) (aref fmt i) ctx i)))))

(defun la-enc-string (bits ctx)
  "BITS as definsn's notation, MSB first"
  (let ((parts nil) (i 31))
    (loop while (>= i 0)
          do (let ((b (aref bits i)))
               (cond ((and (consp b) (eq (car b) :field))
                      (let ((name (second b)) (lsb (third b)) (w (fourth b)))
                        (unless (= i (+ lsb w -1))
                          (die "~A: field ~A is not contiguous at bit ~D" ctx name i))
                        (push (format nil "~A:~D" name w) parts)
                        (setq i (1- lsb))))
                     (t
                      (let ((chars nil))
                        (loop while (and (>= i 0)
                                         (not (and (consp (aref bits i)) (eq (car (aref bits i)) :field))))
                              do (let ((c (aref bits i)))
                                   (push (cond ((eq c :dot) #\.)
                                               ((and (consp c) (eq (car c) :bit))
                                                (if (= (second c) 1) #\1 #\0))
                                               (t (die "~A: bad bit ~S" ctx c)))
                                         chars)
                                   (decf i)))
                        (push (coerce (nreverse chars) 'string) parts))))))
    (let ((o (make-string-output-stream)))
      (loop for p in (nreverse parts) for k from 0
            do (unless (zerop k) (write-char #\Space o))
               (write-string p o))
      (get-output-stream-string o))))

(defun la-mask-match (bits)
  (let ((mask 0) (match 0))
    (dotimes (i 32 (values mask match))
      (let ((b (aref bits i)))
        (when (and (consp b) (eq (car b) :bit))
          (setq mask (logior mask (ash 1 i)))
          (when (= (second b) 1) (setq match (logior match (ash 1 i)))))))))

(defun la-dotted-name (s)
  (substitute #\. #\_ s))

(defun la-insn-feats (name feats)
  "FEATS, but with LASX for an XV name. [QEMU] tcg/insn_trans/trans_vec.c.inc:1337-1340 gives XVADDWOD_H_BU_B,
   _W_HU_H, _D_WU_W and _Q_DU_D the availability LSX; they write 256 bits, and their neighbours XVADDWEV_H_BU_B to
   _Q_DU_D and every other XV instruction have LASX"
  (if (and (prefixp "xv" name) (member :lsx feats))
      (la-order-feats (cons :lasx (remove :lsx feats)))
      feats))

(defun la-insn (tokens ctx formats feats seen)
  (let ((name (first tokens)))
    (when (gethash name seen) (die "~A: ~A is defined twice" ctx name))
    (multiple-value-bind (ibits rest) (la-parse-pattern (rest tokens) ctx)
      (unless (and rest (char= (char (first rest) 0) #\@))
        (die "~A: ~A has no format" ctx name))
      (let ((fmt (gethash (subseq (first rest) 1) formats)))
        (unless fmt (die "~A: unknown format ~A" ctx (first rest)))
        (dolist (tok (rest rest))
          (unless (or (string= tok "{") (string= tok "}"))
            (die "~A: ~A: extra token ~A" ctx name tok)))
        (let* ((bits (la-overlay ibits (getf fmt :bits) ctx))
               (imms (append (getf fmt :imm) (la-direct-imms bits (getf fmt :imm))))
               (cell (gethash name feats)))
          (unless cell (die "~A: ~A has no translator in tcg/insn_trans" ctx name))
          (setf (gethash name seen) t)
          (list :dec name :name (la-dotted-name name) :bits bits
                :enc (la-enc-string bits ctx) :feat (la-insn-feats name (car cell))
                :args (getf fmt :args) :imm imms))))))

(defun la-read-decode (dir feats)
  (let* ((text (la-join-continuations (la-hash-comments (file-string (format nil "~A/insns.decode" dir)))))
         (lines (la-lines text))
         (percents (make-hash-table :test #'equal))
         (argsets (make-hash-table :test #'equal))
         (formats (make-hash-table :test #'equal))
         (seen (make-hash-table :test #'equal))
         (insns nil)
         (n 0))
    (dolist (raw lines)
      (incf n)
      (let* ((ctx (format nil "insns.decode:~D" n))
             (toks (la-tokens raw)))
        (when toks
          (let ((head (first toks)))
            (cond ((or (string= head "{") (string= head "}")) nil)
                  ((char= (char head 0) #\%) (la-parse-percent toks ctx percents))
                  ((char= (char head 0) #\&) (la-parse-argset toks ctx argsets))
                  ((char= (char head 0) #\@)
                   (multiple-value-bind (bits rest) (la-parse-pattern (rest toks) ctx)
                     (multiple-value-bind (args tail) (la-format-args rest ctx argsets)
                       (let ((imms nil))
                         (dolist (tok tail)
                           (cond ((or (string= tok "{") (string= tok "}")) nil)
                                 ((position #\= tok)
                                  (let* ((eq (position #\= tok))
                                         (dest (subseq tok 0 eq))
                                         (src (subseq tok (1+ eq))))
                                    (cond ((string= src "0")
                                           (push (list dest :const 0) imms))
                                          ((and (plusp (length src)) (char= (char src 0) #\%))
                                           (let ((spec (gethash (subseq src 1) percents)))
                                             (unless spec (die "~A: unknown field ~A" ctx src))
                                             (let ((recipe (la-paint bits dest (first spec) ctx)))
                                               (when (second spec)
                                                 (la-set-shift recipe (second spec) ctx))
                                               (push recipe imms))))
                                          (t (die "~A: bad assignment ~A" ctx tok)))))
                                 (t (die "~A: bad format token ~A" ctx tok))))
                         (let ((fname (subseq head 1)))
                           (when (gethash fname formats)
                             (die "~A: @~A is defined twice" ctx fname))
                           (setf (gethash fname formats)
                                 (list :bits bits :args args :imm (nreverse imms))))))))
                  ((every #'la-ident-char-p head)
                   (push (la-insn toks ctx formats feats seen) insns))
                  (t (die "~A: bad line" ctx)))))))
    (nreverse insns)))

;;; ---- binutils' tables, for what QEMU lacks -------------------------------

(defvar *la-opc-tables*
  '(("loongarch_lvz_opcodes" :lvz) ("loongarch_lbt_opcodes" :lbt))
  "(table feature): the tables of loongarch-opc.c read whole")

(defvar *la-opc-rows*
  '(("xvhseli.d" :lasx :undoc))
  "(name feature ...): single rows of its other tables. :undoc: binutils has it, no manual and no other source does")

(defun la-opc-quoted (s)
  "the first two strings in double quotes of S"
  (let ((out nil) (i 0))
    (loop while (and (< (length out) 2) (position #\" s :start i))
          do (let* ((a (position #\" s :start i)) (b (or (position #\" s :start (1+ a)) (die "~A: an open string" s))))
               (push (subseq s (1+ a) b) out)
               (setq i (1+ b))))
    (nreverse out)))

(defun la-opc-strings (line)
  "the first four items of a table row {match, mask, \"name\", \"format\", ...}, or NIL"
  (let ((s (trim line)))
    (when (and (plusp (length s)) (char= (char s 0) #\{) (find #\" s))
      (let ((items (split (substitute #\Space #\Tab (subseq s 1)) ",")) (q (la-opc-quoted s)))
        (when (and (= (length q) 2) (prefixp "0x" (trim (first items))))
          (list (parse-integer (trim (first items)) :start 2 :radix 16)
                (parse-integer (trim (second items)) :start 2 :radix 16)
                (first q) (second q)))))))

(defun la-opc-field-kind (tok)
  "the letters that start an operand of a format string, and the rest"
  (let ((n (or (position-if #'digit-char-p tok) (die "operand ~A has no position" tok))))
    (values (subseq tok 0 n) (subseq tok n))))

(defun la-opc-parts (text)
  "POS:WIDTH|POS:WIDTH<<SHIFT -> ((pos width) ...) shift"
  (let* ((sh (search "<<" text)) (body (if sh (subseq text 0 sh) text)))
    (values (mapcar (lambda (p)
                      (let ((c (position #\: p)))
                        (list (parse-integer p :end c) (parse-integer p :start (1+ c)))))
                    (split body "|"))
            (if sh (parse-integer text :start (+ sh 2)) 0))))

(defun la-opc-name (kind lsb lone)
  "the field of an operand: a register by its class and place as in the decode file, an immediate IMM, or IMM and its
   place when the instruction has two"
  (let ((slot (case lsb
                (0 "d")
                (5 "j")
                (10 "k")
                (t nil))))
    (cond ((string= kind "r") (concatenate 'string "r" slot))
          ((string= kind "f") (concatenate 'string "f" slot))
          ((string= kind "x") (concatenate 'string "x" slot))
          ((string= kind "cr") (concatenate 'string "s" slot))
          (lone "imm")
          (t (format nil "imm~D" lsb)))))

(defun la-opc-insn (row feats)
  "a table ROW as the decode file's instructions are"
  (destructuring-bind (match mask name format) row
    (let* ((bits (la-blank-bits)) (args nil) (imms nil)
           (toks (remove "" (split format ",") :test #'string=))
           (nimm (count-if (lambda (k) (member (la-opc-field-kind k) '("u" "s" "so") :test #'string=)) toks)))
      (dotimes (i 32)
        (setf (aref bits i) (if (logbitp i mask) (list :bit (if (logbitp i match) 1 0)) :dot)))
      (dolist (tok toks)
        (multiple-value-bind (kind rest) (la-opc-field-kind tok)
          (unless (member kind '("r" "f" "x" "cr" "u" "s" "so") :test #'string=) (die "~A: operand ~A" name tok))
          (multiple-value-bind (parts shift) (la-opc-parts rest)
            (let* ((signed (char= (char kind 0) #\s))
                   (arg (la-opc-name kind (first (first parts)) (= nimm 1)))
                   (recipe (la-paint bits arg (mapcar (lambda (p) (list (first p) (second p) signed)) parts) name)))
              (push arg args)
              (when (or signed (/= shift 0) (rest parts))
                (setf (getf (cdr recipe) :shl) shift)
                (push recipe imms))))))
      (dotimes (i 32)
        ;; a register form binutils also reads as another one leaves its bits free: GCSRXCHG's rj of 0 and 1
        (when (eq (aref bits i) :dot) (die "~A: bit ~D belongs to nothing" name i)))
      (list :dec (substitute #\_ #\. name) :name name :bits bits :enc (la-enc-string bits name)
            :feat (la-order-feats feats) :args (nreverse args) :imm (nreverse imms)))))

(defun la-read-opc (dir)
  "the instructions of binutils' loongarch-opc.c that the decode file lacks"
  (let ((feats nil) (out nil))
    (dolist (line (la-lines (file-string (format nil "~A/opcodes/loongarch-opc.c" dir))))
      (when (prefixp "static struct loongarch_opcode" line)
        (setq feats (rest (find-if (lambda (e) (search (first e) line)) *la-opc-tables*))))
      (let ((row (la-opc-strings line)))
        (when row
          (let ((f (or feats (rest (assoc (third row) *la-opc-rows* :test #'string=)))))
            (when f (push (la-opc-insn row f) out))))))
    (nreverse out)))

;;; ---- the words LLVM's assembler writes, checked before any output --------

(defun la-place (bits fields ctx)
  "BITS with FIELDS ((name . raw) ...) placed in their slices"
  (let ((w 0))
    (dotimes (i 32 w)
      (let ((b (aref bits i)))
        (cond ((eq b :dot) nil)
              ((and (consp b) (eq (car b) :bit))
               (when (= (second b) 1) (setq w (logior w (ash 1 i)))))
              ((and (consp b) (eq (car b) :field) (= i (third b)))
               (let ((cell (assoc (second b) fields :test #'string=)))
                 (unless cell (die "~A: field ~A has no test value" ctx (second b)))
                 (setq w (logior w (ash (logand (cdr cell) (1- (ash 1 (fourth b)))) (third b))))))
              ((and (consp b) (eq (car b) :field)) nil)
              (t (die "~A: bad bit ~S" ctx b)))))))

(defun la-find (insns dec)
  (or (find dec insns :key (lambda (x) (getf x :dec)) :test #'string=)
      (die "self-check: no instruction ~A" dec)))

(defun la-expect-enc (insns dec enc)
  (let ((ins (la-find insns dec)))
    (unless (string= (getf ins :enc) enc)
      (die "self-check: ~A encoding~%  got ~A~%  want ~A" dec (getf ins :enc) enc))))

(defun la-expect-word (insns dec fields word)
  (let* ((ins (la-find insns dec))
         (got (la-place (getf ins :bits) fields dec)))
    (unless (= got word)
      (die "self-check: ~A is #x~8,'0X, LLVM writes #x~8,'0X" dec got word))))

(defun la-self-check (insns)
  ;; llvm-mc --triple=loongarch64, LLVM 23.1.6. The immediate fields are the stored bits, before shl_N.
  (la-expect-enc insns "add_w" "00000000000100000 rk:5 rj:5 rd:5")
  (la-expect-enc insns "b" "010100 offslo:16 offshi:10")
  (la-expect-enc insns "beq" "010110 offs:16 rj:5 rd:5")
  (la-expect-enc insns "beqz" "010000 offslo:16 rj:5 offshi:5")
  (la-expect-word insns "add_w" '(("rd" . 1) ("rj" . 2) ("rk" . 3)) #x00100C41)
  (la-expect-word insns "b" '(("offshi" . 0) ("offslo" . 1)) #x50000400)
  (la-expect-word insns "beq" '(("offs" . 2) ("rj" . 4) ("rd" . 5)) #x58000885)
  (la-expect-word insns "beqz" '(("offshi" . 0) ("offslo" . 1) ("rj" . 6)) #x400004C0)
  (la-expect-word insns "addi_d" '(("imm" . 4095) ("rj" . 2) ("rd" . 1)) #x02FFFC41)
  (la-expect-word insns "lu12i_w" '(("imm" . #xFFFFF) ("rd" . 1)) #x15FFFFE1)
  (la-expect-word insns "jirl" '(("imm" . 1) ("rj" . 2) ("rd" . 1)) #x4C000441)
  (la-expect-word insns "ld_d" '(("imm" . 8) ("rj" . 2) ("rd" . 1)) #x28C02041)
  ;; --mattr=+lbt,+lvz, for binutils' rows
  (la-expect-word insns "gcsrxchg" '(("imm" . 6) ("rj" . 6) ("rd" . 5)) #x050018C5)
  (la-expect-word insns "movgr2scr" '(("rj" . 5) ("sd" . 1)) #x000008A1)
  (la-expect-word insns "jiscr0" '(("immhi" . #x1F) ("immlo" . #xFFFE)) #x4BFFFA1F)
  (la-expect-word insns "addu12i_d" '(("imm" . 29) ("rj" . 6) ("rd" . 5)) #x0029F4C5)
  (la-expect-word insns "fcvt_d_ld" '(("fk" . 3) ("fj" . 2) ("fd" . 1)) #x01150C41)
  (la-expect-word insns "x86rotr_w" '(("rk" . 6) ("rj" . 5)) #x003F98A3)
  (la-expect-word insns "x86settag" '(("imm10" . 200) ("imm5" . 3) ("rd" . 5)) #x005B2065)
  (la-expect-word insns "armslli_w" '(("imm10" . 3) ("rj" . 5) ("imm0" . 14)) #x003C8CBE))

(defun la-unique-masks (insns)
  (let ((tab (make-hash-table :test #'equal)))
    (dolist (ins insns)
      (multiple-value-bind (mask match) (la-mask-match (getf ins :bits))
        (let* ((key (cons mask match))
               (old (gethash key tab)))
          (when old (die "~A and ~A have the same mask and match" old (getf ins :dec)))
          (setf (gethash key tab) (getf ins :dec)))))))

;;; ---- output -------------------------------------------------------------

(defun la-emit-list (items)
  (write-char #\()
  (loop for x in items for k from 0
        do (unless (zerop k) (write-char #\Space))
           (write-string x))
  (write-char #\)))

(defun la-emit-imm (imms)
  (write-string " :imm (")
  (loop for imm in imms for k from 0
        do (unless (zerop k) (write-char #\Space))
           (write-char #\()
           (write-string (first imm))
           (cond ((eq (second imm) :const)
                  (write-string " :const 0"))
                 (t
                  (write-string " :signed ")
                  (write-string (if (getf (cdr imm) :signed) "t" "nil"))
                  (format t " :shl ~D :bias ~D :parts (" (getf (cdr imm) :shl) (getf (cdr imm) :bias))
                  (loop for p in (getf (cdr imm) :parts) for j from 0
                        do (unless (zerop j) (write-char #\Space))
                           (format t "(~A ~D)" (first p) (second p)))
                  (write-char #\))))
           (write-char #\)))
  (write-char #\)))

(defun la-emit (insns version opc-version)
  (emit-line ";;;; opcodes.lisp - LoongArch instruction encodings (generated, do not edit).")
  (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
  (emit-line ";;;;")
  (emit ";;;; GENERATED by tools/isagen (loongarch.lisp) from QEMU target/loongarch ~A:~%" version)
  (emit-line ";;;; insns.decode (GPL-2.0-or-later) and tcg/insn_trans (the availability of each")
  (emit ";;;; instruction), and from binutils ~A opcodes/loongarch-opc.c (GPL-3.0-or-later)~%" opc-version)
  (emit-line ";;;; LVZ, LBT and XVHSELI.D, at the end. Do not edit: build with -DXSPE_REGEN=ON and run the target")
  (emit-line ";;;; loongarch-regen (src/isa/loongarch/README.md).")
  (emit-line ";;;;")
  (emit ";;;; ~D instructions. :feat is the features a model needs. :args is the operand~%" (length insns))
  (emit-line ";;;; order. :imm is (name :signed BOOL :shl N :bias N :parts ((field width) ...))")
  (emit-line ";;;; with the first part the most significant, or (name :const 0). A shifted")
  (emit-line ";;;; immediate's architectural value is (ash (+ stored bias) shl).")
  (emit-line)
  (emit-line "(in-package :isa.loongarch)")
  (emit-line)
  (dolist (ins insns)
    (emit "(deflaenc ~A \"" (getf ins :name))
    (emit "~A\" :feat (" (getf ins :enc))
    (loop for f in (getf ins :feat) for k from 0
          do (unless (zerop k) (write-char #\Space))
             (format t ":~A" (string-downcase (symbol-name f))))
    (write-string ") :args ")
    (la-emit-list (getf ins :args))
    (when (getf ins :imm) (la-emit-imm (getf ins :imm)))
    (emit-line ")")))

(defun la-main ()
  (let* ((dir (need-setting "dir"))
         (version (need-setting "version"))
         (feats (la-features dir))
         (insns (append (la-read-decode dir feats) (la-read-opc (need-setting "binutils")))))
    (when (or (< (length insns) 1600) (> (length insns) 2000))
      (die "~D instructions: expected the decode file's full set" (length insns)))
    (la-self-check insns)
    (la-unique-masks insns)
    (la-emit insns version (need-setting "binutils-version"))))

(la-main)
