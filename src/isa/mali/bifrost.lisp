;;;; bifrost.lisp - the Bifrost decoder and encoder for FMA and ADD words, and the clause's packing (load after gen/bifrost.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Run time, on a Bifrost model (v6, v7; on a Valhall model none of these exist):
;;;;   (bi-decode-fma word) (bi-decode-add word)   the state's index in (bi-states :fma) / (bi-states :add) for a
;;;;                                  23-bit FMA or 20-bit ADD word, -1 when none (INSTR_INVALID_ENC)
;;;;   (bi-say-fma index) (bi-say-add index)   prints the state's instruction name ("*FADD.f32")
;;;;   (bi-encode "*FADD.f32" :srcs (a b) :round "rtz" :neg0 "neg")   the word: modifiers and immediates constant,
;;;;                                  sources constant or run-time 3-bit fields
;;;;   (bi-mod "*FADD.f32" "widen0" word)   the modifier's option (its index in the option list), -1 reserved
;;;;
;;;; The decoder follows Mesa's order (defbi.lisp): states whose bits all candidates fix are told apart by a
;;;; CASE on those bits; where none are shared, the first candidate's bits split the rest, a candidate that
;;;; does not fix the bit going both ways, so the first match in Mesa's order still wins. A derived holding a
;;;; reserved value sends the word on to the next candidate, as gen_disasm.py's decode_op does.
;;;;
;;;; The clause ([MESABI] bifrost.h, bifrost/bi_pack.c, bifrost/disassemble.c), at compile time: a clause is
;;;; 128-bit words. A tuple (one FMA and one ADD instruction, with their register block) packs to 78 bits:
;;;; the register block's 35 bits, the FMA word at 35, the ADD word at 58 (BI-TUPLE-CT). Each clause word has
;;;; a sync byte (its low 8 bits: the tag) and four sub-words (60, 15, 30, 15 bits) that hold the tuples'
;;;; pieces, the 45-bit header, the first embedded constant and the M bits after one of 14 formats
;;;; (*BI-CLAUSE-FORMATS*, bifrost.h's bi_clause_formats); the clause's tuple count picks the formats
;;;; (BI-PACK-CLAUSE-CT, bi_pack_clause); constants that do not fit go in constant words after it
;;;; (tag 3, the last one 7). BI-UNPACK-CLAUSE-CT reads a clause back as disassemble.c's dump_clause does.
;;;; The Z bit (the sync byte's bit 6 in the last tuple word) is set when no constant word follows:
;;;; bi_pack_clause's z = (constant_quads == 0), and dump_clause stops there. (bifrost.h's comment on
;;;; BI_CLAUSE_SUBWORD_Z says the opposite; the code is taken.)

(in-package :isa.mali)

;;;; ---- the run-time decoder --------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bi-reserved-masks (s)
    "((start size reserved-values-mask) ...) of the deriveds of S that have reserved values"
    (loop for (start size conds) in (bs-derived s)
          for m = (loop for c in conds for j from 0 unless c sum (ash 1 j))
          unless (= m 0) collect (list start size m)))

  (defun bi-leaf-test (s known)
    (let* ((m (logandc2 (bs-mask s) known))
           (tests (append (unless (= m 0) `((= (logand insn ,m) ,(logand (bs-exact s) m))))
                          (mapcar (lambda (r) `(not (logbitp (ldb (byte ,(second r) ,(first r)) insn) ,(third r))))
                                  (bi-reserved-masks s)))))
      (cond ((null tests) t) ((null (cdr tests)) (first tests)) (t `(and ,@tests)))))

  (defun bi-high-run (mask)
    "the lowest position and the width of MASK's highest run of 1 bits"
    (let* ((hi (1- (integer-length mask))) (lo hi))
      (loop while (and (> lo 0) (logbitp (1- lo) mask)) do (decf lo))
      (values lo (1+ (- hi lo)))))

  (defun bi-tree (cands known)
    "a form choosing among CANDS (states in Mesa's order) the first that INSN matches, given the bits KNOWN"
    (cond
      ((null cands) -1)
      ((= 0 (logandc2 (bs-mask (first cands)) known))
       ;; the first candidate's bits are all decided: it wins unless a derived is reserved
       (let ((test (bi-leaf-test (first cands) known)))
         (if (eq test t)
             (bs-index (first cands))
             `(if ,test ,(bs-index (first cands)) ,(bi-tree (rest cands) known)))))
      ((null (cdr cands))
       `(if ,(bi-leaf-test (first cands) known) ,(bs-index (first cands)) -1))
      (t
       (let ((common (logandc2 (reduce #'logand (mapcar #'bs-mask cands)) known)))
         (if (/= common 0)
             (multiple-value-bind (lo w) (bi-high-run common)
               (let* ((width (min w 8)) (pos (- (+ lo w) width)) (groups nil)
                      (known2 (logior known (ash (1- (ash 1 width)) pos))))
                 (dolist (s cands)
                   (let* ((key (ldb (byte width pos) (bs-exact s))) (g (assoc key groups)))
                     (if g (push s (cdr g)) (push (list key s) groups))))
                 `(case (ldb (byte ,width ,pos) insn)
                    ,@(mapcar (lambda (g) `(,(car g) ,(bi-tree (reverse (cdr g)) known2)))
                              (sort groups #'< :key #'car))
                    (otherwise -1))))
             ;; no bit all fix: split on the first candidate's highest undecided bit
             (let* ((b (1- (integer-length (logandc2 (bs-mask (first cands)) known))))
                    (side (lambda (v) (remove-if (lambda (s) (and (logbitp b (bs-mask s))
                                                                  (/= v (ldb (byte 1 b) (bs-exact s)))))
                                                 cands)))
                    (known2 (logior known (ash 1 b))))
               `(if (logbitp ,b insn) ,(bi-tree (funcall side 1) known2) ,(bi-tree (funcall side 0) known2)))))))))

(defmacro bi-decode-word (unit word)
  `(let ((insn ,word))
     (declare (type (unsigned-byte 32) insn))
     ,(bi-tree (bi-states unit) 0)))

(defstruct mali-bi-state
  (pc 0 :type u64))

(defisa mali-bifrost-fma :width 32 :endian :little :state mali-bi-state
  :doc "Arm Mali Bifrost 23-bit FMA unit encodings (v6-v7, zero-extended to 32 bits)")

(defisa mali-bifrost-add :width 32 :endian :little :state mali-bi-state
  :doc "Arm Mali Bifrost 20-bit ADD unit encodings (v6-v7, zero-extended to 32 bits)")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bi-state-symbol (st)
    (intern (string-upcase (bs-name st)) :isa.mali))

  (defun bi-encoding-string (st width)
    "32-bit MSB-first core:definsn encoding string for Bifrost state ST (WIDTH 23 for FMA, 20 for ADD)"
    (let ((mask (bs-mask st))
          (exact (bs-exact st))
          (s (make-string 32 :initial-element #\-)))
      (dotimes (k 32 s)
        (let ((bit (- 31 k)))
          (cond ((>= bit width) (setf (char s k) #\0))
                ((logbitp bit mask)
                 (setf (char s k) (if (logbitp bit exact) #\1 #\0)))))))))

(defmacro define-bi-decoder ()
  (when (bi-model-p)
    `(progn
       ,@(loop for s in (bi-states :fma)
               collect `(definsn mali-bifrost-fma ,(bi-state-symbol s) ,(bi-encoding-string s 23)
                          (:doc ,(bs-name s))
                          nil))
       ,@(loop for s in (bi-states :add)
               collect `(definsn mali-bifrost-add ,(bi-state-symbol s) ,(bi-encoding-string s 20)
                          (:doc ,(bs-name s))
                          nil))
       (defun bi-decode-fma (word)
         (declare (type (unsigned-byte 32) word))
         (bi-decode-word :fma word))
       (defun bi-decode-add (word)
         (declare (type (unsigned-byte 32) word))
         (bi-decode-word :add word))
       ,@(loop for (fn unit) in '((bi-say-fma :fma) (bi-say-add :add))
               collect `(defun ,fn (index)
                          (declare (type (signed-byte 32) index))
                          (case index
                            ,@(loop for s in (bi-states unit) collect `(,(bs-index s) (host-write-string ,(bs-ins s))))
                            (otherwise (host-write-string "?")))
                          nil)))))

(declaim (notinline bi-say-fma bi-say-add))
(define-bi-decoder)

;;;; ---- the encoder and a modifier's value ------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bi-uses-ordering-p (name)
    (some (lambda (s) (or (member "ordering" (bi-cond-keys (bs-test s)) :test #'string=)
                          (some (lambda (d) (some (lambda (c) (member "ordering" (bi-cond-keys c) :test #'string=))
                                                  (third d)))
                                (bs-derived s))))
          (bi-ins-states name)))

  (defun bi-try-encode (name srcs mods imms)
    (bi-encode-ct name :srcs srcs :mods mods :imms imms :check nil :soft t)))

(defmacro bi-encode (name &rest args)
  "the word of instruction NAME: :srcs (forms), each modifier and immediate :name \"value\" / number"
  (let* ((s0 (first (bi-ins-states name))) (srcs (getf args :srcs)) (mods nil) (imms nil))
    (loop for (k v) on args by #'cddr
          unless (eq k :srcs)
            do (let ((n (string-downcase (symbol-name k))))
                 (cond ((find n (bs-mods s0) :key #'first :test #'string=) (push (list n v) mods))
                       ((find n (bs-imms s0) :key #'first :test #'string=) (push (list n v) imms))
                       (t (error "~A has no modifier or immediate ~A" name n)))))
    (if (every #'integerp srcs)
        (bi-encode-ct name :srcs srcs :mods mods :imms imms)
        (let* ((n (length srcs)) (vars (loop repeat n collect (gensym "SRC")))
               (clear (lambda (w) (and w (logandc2 w (loop for (start) in (bs-srcs s0) sum (ash 7 start))))))
               (zeros (make-list n :initial-element 0)))
          (when (bi-swaps-fire-p name mods)
            (error "~A: a swap exchanges sources for these modifiers; give constant sources" name))
          (flet ((variant (srcs) (or (funcall clear (bi-try-encode name srcs mods imms)) #xFFFFFFFF))
                 (src-bits () `(logior ,@(loop for v in vars for (start) in (bs-srcs s0)
                                               collect `(ash (ldb (byte 3 0) ,v) ,start)))))
            `(let ,(mapcar #'list vars srcs)
               (logior ,(if (and (>= n 2) (bi-uses-ordering-p name))
                            `(cond ((> ,(first vars) ,(second vars)) ,(variant (list* 1 0 (cddr zeros))))
                                   ((< ,(first vars) ,(second vars)) ,(variant (list* 0 1 (cddr zeros))))
                                   (t ,(variant zeros)))
                            (variant zeros))
                       ,(src-bits))))))))

(defmacro bi-mod (name mod word)
  "the option (its index in the modifier's options) that modifier MOD of state NAME has in WORD, -1 reserved"
  (let* ((s (bi-state name)) (m (bi-mod-of s mod)))
    (if (second m)
        `(bit-field ,word ,(second m) ,(third m))
        (destructuring-bind (keys ordered tables) (bi-lut s)
          (let* ((j (position mod keys :test #'string=))
                 (index `(logior ,@(let ((shift 0))
                                     (loop for (start size) in (bs-derived s)
                                           collect (prog1 `(ash (bit-field w ,start ,size) ,shift) (incf shift size))))))
                 (table-case (lambda (table)
                               (let ((groups nil))
                                 (loop for ctx across table for i from 0
                                       do (let* ((v (if ctx (position (nth j ctx) (fifth m) :test #'string=) -1))
                                                 (g (assoc v groups)))
                                            (if g (push i (cdr g)) (push (list v i) groups))))
                                 `(case idx ,@(mapcar (lambda (g) `(,(reverse (cdr g)) ,(car g)))
                                                      (sort groups #'< :key #'car))
                                    (otherwise -1))))))
            `(let* ((w ,word) (idx ,index))
               ,(if ordered
                    (let ((a (first (first (bs-srcs s)))) (b (first (second (bs-srcs s)))))
                      `(if (> (bit-field w ,a 3) (bit-field w ,b 3))
                           ,(funcall table-case (second tables))
                           ,(funcall table-case (first tables))))
                    (funcall table-case (first tables)))))))))

;;;; ---- the clause ------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *bi-clause-formats*
    ;; (format pos tag-1 tag-2 tag-3 s0-s3 s4 s5-s6 s7): bifrost.h's bi_clause_formats. (:l n) a literal, (:u n)
    ;; tuple n's top 3 bits, (:t n) tuple n's bits, :h the header, :r reserved (zero), :ec the first embedded
    ;; constant, :m the M bits, :z the Z bit, :u23 and :u56 two tuples' top bits
    '((0 0 (:l 0) (:l 5) (:u 0) (:t 0) (:t 0) :h :h)
      (0 0 :z (:l 1) (:u 0) (:t 0) (:t 0) :h :h)
      (1 1 :z (:l 0) (:l 3) (:t 1) (:t 1) :r (:u 1))
      (2 1 (:l 0) (:l 4) (:u 1) (:t 1) (:t 1) (:t 2) (:t 2))
      (3 2 :z (:l 0) (:l 4) :ec :m (:t 2) (:u 2))
      (4 2 (:l 0) (:l 0) (:l 1) (:t 3) (:t 3) (:t 2) :u23)
      (4 2 :z (:l 0) (:l 5) (:t 3) (:t 3) (:t 2) :u23)
      (5 2 (:l 2) (:u 3) (:u 2) (:t 3) (:t 3) (:t 2) :ec)
      (6 3 :z (:l 2) (:u 4) (:t 4) (:t 4) :ec :ec)
      (7 3 (:l 1) (:l 4) (:u 4) (:t 4) (:t 4) (:t 5) (:t 5))
      (8 4 :z (:l 0) (:l 6) :ec :m (:t 5) (:u 5))
      (9 4 :z (:l 0) (:l 7) (:t 6) (:t 6) (:t 5) :u56)
      (10 4 (:l 3) (:u 6) (:u 5) (:t 6) (:t 6) (:t 5) :ec)
      (11 5 :z (:l 3) (:u 7) (:t 7) (:t 7) :ec :ec)))

  (defparameter *bi-header-fields*
    ;; bifrost.h's struct bifrost_header, from bit 0: (name width)
    '((:zero1 5) (:flush-to-zero 2) (:suppress-inf 1) (:suppress-nan 1) (:float-exceptions 2) (:flow-control 3)
      (:zero2 1) (:terminate-discarded-threads 1) (:next-clause-prefetch 1) (:staging-barrier 1)
      (:staging-register 6) (:dependency-wait 8) (:dependency-slot 3) (:message-type 5) (:next-message-type 5)))

  (defparameter *bi-regs-fields*
    ;; struct bifrost_regs, from bit 0 of the tuple's 35-bit register block
    '((:fau-idx 8) (:reg3 6) (:reg2 6) (:reg0 5) (:reg1 6) (:ctrl 4)))

  (defun bi-bits-pack-ct (fields values)
    (let ((w 0) (pos 0))
      (dolist (f fields w)
        (let ((v (getf values (first f) 0)))
          (unless (< -1 v (ash 1 (second f))) (error "~S is ~D bits: ~S" (first f) (second f) v))
          (setq w (logior w (ash v pos)))
          (incf pos (second f))))))

  (defun bi-bits-unpack-ct (fields word)
    (let ((pos 0))
      (loop for f in fields
            append (list (first f) (ldb (byte (second f) pos) word))
            do (incf pos (second f)))))

  (defun bi-header-ct (&rest values) (bi-bits-pack-ct *bi-header-fields* values))
  (defun bi-header-fields-ct (header) (bi-bits-unpack-ct *bi-header-fields* header))
  (defun bi-regs-ct (&rest values) (bi-bits-pack-ct *bi-regs-fields* values))
  (defun bi-regs-fields-ct (regs) (bi-bits-unpack-ct *bi-regs-fields* regs))

  (defun bi-tuple-ct (regs fma add)
    "the 78-bit tuple, as (lo hi): the register block (35 bits), the FMA word at 35, the ADD word at 58 (bi_pack_tuple)"
    (let ((x (logior regs (ash fma 35) (ash add 58))))
      (list (ldb (byte 64 0) x) (ash x -64))))

  (defun bi-tuple-parts-ct (tuple)
    "(regs fma add) of a tuple (lo hi)"
    (let ((x (logior (first tuple) (ash (second tuple) 64))))
      (list (ldb (byte 35 0) x) (ldb (byte 23 35) x) (ldb (byte 20 58) x))))

  (defun bi-tuple-upper-ct (tuples n) (ash (second (nth n tuples)) -11))

  (defun bi-tuple-bits-ct (tuples n offset nbits)
    (let ((x (logior (first (nth n tuples)) (ash (second (nth n tuples)) 64))))
      (ldb (byte nbits offset) x)))

  (defun bi-pack-lu-ct (sw tuples)
    (ecase (first sw) (:l (second sw)) (:u (bi-tuple-upper-ct tuples (second sw)))))

  (defun bi-pack-sync-ct (t1 t2 t3 tuples z)
    "bi_pack_sync: the tag byte"
    (logior (bi-pack-lu-ct t3 tuples) (ash (bi-pack-lu-ct t2 tuples) 3)
            (if (eq t1 :z) (ash (if z 1 0) 6) (ash (second t1) 6))))

  (defun bi-pack-subword-ct (sw format tuples header ec0 m0 tuple-subword width)
    "the 60-, 30- or 15-bit sub-word SW (WIDTH) of format FORMAT"
    (cond ((eq sw :ec) (ecase width
                         (60 ec0)
                         (30 (ldb (byte 30 15) ec0))
                         (15 (if (member format '(5 10)) (ldb (byte 15 0) ec0) (ash ec0 -45)))))
          ((eq sw :h) (if (= width 30) (ldb (byte 30 0) header) (ash header -30)))
          ((eq sw :r) 0)
          ((eq sw :m) m0)
          ((eq sw :u23) (logior (ash (bi-tuple-upper-ct tuples 2) 12) (ash (bi-tuple-upper-ct tuples 3) 9)))
          ((eq sw :u56) (logior (ash (bi-tuple-upper-ct tuples 5) 12) (ash (bi-tuple-upper-ct tuples 6) 9)))
          ((eq (first sw) :u) (ash (bi-tuple-upper-ct tuples (second sw)) 12))
          ((eq (first sw) :t) (bi-tuple-bits-ct tuples (second sw) (* tuple-subword 15) width))
          (t (error "~S is no sub-word" sw))))

  (defun bi-pack-format-ct (index tuples header ec0 m0 z)
    "bi_pack_format: clause word (lo hi) after format INDEX of *BI-CLAUSE-FORMATS*; EC0 the first constant >> 4"
    (destructuring-bind (format pos t1 t2 t3 s03 s4 s56 s7) (nth index *bi-clause-formats*)
      (declare (ignore pos))
      (let ((sync (bi-pack-sync-ct t1 t2 t3 tuples z))
            (s0-s3 (bi-pack-subword-ct s03 format tuples header ec0 m0 0 60))
            (s4 (bi-pack-subword-ct s4 format tuples header ec0 m0 4 15))
            (s5-s6 (bi-pack-subword-ct s56 format tuples header ec0 m0 (if (member format '(2 7)) 0 3) 30))
            (s7 (bi-pack-subword-ct s7 format tuples header ec0 m0 2 15)))
        (list (ldb (byte 64 0) (logior sync (ash (ldb (byte 56 0) s0-s3) 8)))
              (ldb (byte 64 0) (logior (ash s0-s3 -56) (ash s4 4) (ash s5-s6 19) (ash s7 49)))))))

  (defun bi-ec0-packed-p (tuple-count) (and (member tuple-count '(3 5 6 8)) t))

  (defun bi-pack-constants-ct (tuple-count constants word-idx constant-words ec0-packed)
    "bi_pack_constants: constant word WORD-IDX (lo hi)"
    (let* ((index (+ (ash word-idx 1) (if ec0-packed 1 0)))
           (pos (nth word-idx (nth (1- tuple-count) '((0) (1) (3) (2 5) (4 8) (7 11 14) (6 10 13) (9 12)))))
           (tag (if (< (1+ word-idx) constant-words) 3 7))
           (x (logior pos (ash tag 4) (ash (ash (or (nth index constants) 0) -4) 8)
                      (ash (ash (or (nth (1+ index) constants) 0) -4) 68))))
      (list (ldb (byte 64 0) x) (ash x -64))))

  (defun bi-pack-clause-ct (tuples header constants &key (m0 0))
    "bi_pack_clause: the clause's 64-bit words, low first. TUPLES ((lo hi) ...), 1 to 8; CONSTANTS the clause's
     64-bit constants; M0 4 when the PC-relative constant is the first (bi_pack_clause's pcrel_idx == 0)"
    (let* ((n (length tuples)) (ec0-packed (bi-ec0-packed-p n))
           (count (if ec0-packed (max (length constants) 1) (length constants)))
           (quads (ceiling (- count (if ec0-packed 1 0)) 2))
           (ec0 (ash (or (first constants) 0) -4))
           (indices (nth (1- n) '((1) (0 2) (0 3 4) (0 3 6) (0 3 7 8) (0 3 5 9 10) (0 3 5 9 11) (0 3 5 9 12 13)))))
      (append (loop for idx in indices
                    append (bi-pack-format-ct idx tuples header ec0 m0 (= quads 0)))
              (loop for q from 0 below quads
                    append (bi-pack-constants-ct n constants q quads ec0-packed)))))

  (defun bi-unpack-clause-ct (words)
    "dump_clause: (:tuples ((regs fma add) ...) :header h :constants (raw ...) :mods (mod ...) :size quads) of the
     clause at the start of WORDS (64-bit, low first). A mod is :none, :pc-lo, :pc-hi or :pc-lo-hi"
    (let ((w32 (loop for w in words collect (ldb (byte 32 0) w) collect (ash w -32)))
          (instrs (loop repeat 8 collect (list 0 0 0)))      ; (fma add reg)
          (raw (make-list 7 :initial-element 0)) (cmods (make-list 7 :initial-element :none))
          (num-instrs 0) (num-consts 0) (header 0) (i 0))
      (labels ((bits (word lo high) (ldb (byte (- high lo) lo) word))
               (decode-m (k m1 m2 single)
                 (let ((m (cond ((>= m1 8) '(:none :none))
                                ((= m1 7) (nth m2 '((:pc-lo-hi :none) (:pc-lo-hi :pc-hi) (:pc-lo-hi :pc-lo-hi)
                                                    (:pc-lo-hi :pc-hi))))
                                (t (nth m1 '((:none :none) (:pc-lo :none) (:pc-lo :pc-lo) (:reserved :reserved)
                                             (:pc-hi :none) (:pc-hi :pc-hi) (:pc-lo :none)))))))
                   (setf (nth k cmods) (first m))
                   (unless single (setf (nth (1+ k) cmods) (second m))))))
        (loop
          (when (< (length (nthcdr (* 4 i) w32)) 4) (return))   ; the words end before the clause does
          (let* ((w (nthcdr (* 4 i) w32)) (w0 (first w)) (w1 (second w)) (w2 (third w)) (w3 (fourth w))
                 (tag (bits w0 0 8)) (stop (logbitp 6 tag)) (done nil)
                 (add (bits w2 2 19)) (fma (logior (bits w1 11 32) (ash (bits w2 0 2) 21)))
                 (reg (logior (ash (bits w1 0 11) 24) (bits w0 8 32)))
                 (const0 (logior (ash (bits w0 8 32) 4) (ash w1 28) (ash (bits w2 0 4) 60)))
                 (const1 (logior (ash (bits w2 4 32) 4) (ash w3 32))))
            (flet ((main (k add-hi) (setf (nth k instrs) (list fma (logior add (ash add-hi 17)) reg)))
                   (second-half (k add-hi-pos)
                     ;; the instruction whose ADD word's low 17 bits are in word 3 and FMA word's top bits in word 2
                     (let ((e (nth k instrs)))
                       (setf (nth k instrs)
                             (list (logior (first e) (ash (bits w2 19 32) 10))
                                   (logior (bits w3 0 17) (ash add-hi-pos 17)) (third e))))))
              (if (logbitp 7 tag)
                  (let ((idx (if stop 5 2)))           ; format 5 or 10
                    (main (1+ idx) (ldb (byte 3 3) tag))
                    (second-half idx (ldb (byte 3 0) tag))
                    (setf (nth 0 raw) (ash (bits w3 17 32) 4)))
                  (case (ldb (byte 3 3) tag)
                    (0 (case (ldb (byte 3 0) tag)
                         (3 (main 1 (bits w3 29 32)) (setq num-instrs 2 done stop))          ; format 1
                         (4 (second-half 2 (bits w3 29 32)) (setf (nth 0 raw) const0)          ; format 3
                          (decode-m 0 (bits w2 4 8) (bits w2 8 12) t) (setq num-instrs 3 num-consts 1 done stop))
                         ((1 5) (second-half 2 (bits w3 29 32)) (main 3 (bits w3 26 29))       ; format 4
                          (when (= (ldb (byte 3 0) tag) 5) (setq num-instrs 4 done stop)))
                         (6 (second-half 5 (bits w3 29 32)) (setf (nth 0 raw) const0)          ; format 8
                          (decode-m 0 (bits w2 4 8) (bits w2 8 12) t) (setq num-instrs 6 num-consts 1 done stop))
                         (7 (second-half 5 (bits w3 29 32)) (main 6 (bits w3 26 29))           ; format 9
                          (setq num-instrs 7 done stop))
                         (t (error "clause word ~D: tag ~2,'0X is no format" i tag))))
                    ((2 3) (let ((idx (if (= (ldb (byte 3 3) tag) 2) 4 7)))                     ; format 6 or 11
                             (main idx (ldb (byte 3 0) tag))
                             (setf (nth 0 raw) (logior (nth 0 raw) (ash (logior (bits w2 19 32) (ash w3 13)) 19)))
                             (setq num-consts 1 num-instrs (1+ idx) done stop)))
                    (4 (let ((idx (if stop 4 1)))                                               ; format 2
                         (main idx (ldb (byte 3 0) tag))
                         (let ((e (nth (1+ idx) instrs)))
                           (setf (nth (1+ idx) instrs)
                                 (list (logior (first e) (bits w3 22 32)) (second e)
                                       (logior (bits w2 19 32) (ash (bits w3 0 22) 13)))))))
                    ((1 5) (when (= (ldb (byte 3 3) tag) 1) (setq num-instrs 1 done stop))      ; format 0
                     (setq header (logior (bits w2 19 32) (ash w3 13)))
                     (main 0 (ldb (byte 3 0) tag)))
                    ((6 7) (let* ((pos (ldb (byte 4 0) tag))                                     ; format 12
                                  (e (nth pos '((0 1) (0 2) (0 4) (1 3) (1 5) (2 4) (0 7) (1 6) (3 5) (1 8)
                                                (2 7) (3 6) (3 8) (4 7) (5 6) nil))))
                             (unless (and e (= (second e) num-instrs))
                               (error "clause word ~D: constants at position ~D after ~D tuples" i pos num-instrs))
                             (setq num-consts (max num-consts (+ (first e) 2)))
                             (setf (nth (first e) raw) const0 (nth (1+ (first e)) raw) const1)
                             (decode-m (first e) (ldb (byte 4 0) (- (+ 16 (bits w2 0 4)) (bits w3 28 32)))
                                       (ldb (byte 4 0) (- (+ 16 (bits w1 0 4)) (bits w2 28 32))) nil)
                             (setq done stop))))))
            (incf i)
            (when done (return))))
        (list :tuples (loop for k below num-instrs
                            collect (destructuring-bind (fma add reg) (nth k instrs) (list reg fma add)))
              :header header :constants (subseq raw 0 num-consts) :mods (subseq cmods 0 num-consts) :size i)))))
