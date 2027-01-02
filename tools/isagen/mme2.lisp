;;;; mme2.lisp - the Turing macro unit's encoding as src/isa/nvmme/gen/mme2-enc.lisp (was tools/mme2gen)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: root (a Mesa checkout), version (the commit it names). It reads Mesa's description of the MME of
;;;; the 3D engine of Turing, Ampere and Ada ([MESAMME] in docs/refs.md, MIT): src/nouveau/mme/mme_tu104.h and
;;;; mme_tu104.c, and writes the forms that src/isa/nvmme/mme2-def.lisp reads:
;;;;
;;;;   (defmme2enc "FIELD:WIDTH ...")           the fields of an instruction, bit 95 first, as DEFINSN takes them
;;;;   (defmme2words B0 B1 B2)                  the word of memory that holds bits 0-31, 32-63 and 64-95
;;;;   (defmme2enum KIND (NAME CODE) ...)       the codes of one of Mesa's enumerations
;;;;   (defconstant +mme2-dram-words+ N)        the words of the unit's data RAM (MME_TU104_DRAM_COUNT)
;;;;
;;;; The fields come from mme_tu104_encode's lines
;;;;
;;;;   pack_uint(b, LO, HI, insts[i].FIELD);    bits LO to HI of the 96-bit instruction b[0..2]
;;;;
;;;; whose FIELD is end_next, pred_mode, pred, imm[N], alu[N].op, alu[N].dst, alu[N].src[M], out[N].mthd or
;;;; out[N].emit: Lisp's names end-next, pred-mode, pred, immN, aluN-op, aluN-dst, aluN-srcM, outN-mthd, outN-emit.
;;;; The fields must cover the 96 bits once each. The order of the words comes from its lines
;;;;
;;;;   out[i * 3 + W] = b[J];                   b[J] is the instruction's word W in memory
;;;;
;;;; The enumerations are mme_tu104_pred, mme_tu104_reg, mme_tu104_alu_op and mme_tu104_out_op of mme_tu104.h:
;;;; KIND pred, reg, alu-op and out-op, each enumerator MME_TU104_<PREFIX>_<NAME> [= N] with Lisp's name (lower
;;;; case, '_' as '-'). A code that no field of its kind can hold is Mesa's own, not the hardware's (the builder's
;;;; MME_TU104_REG_VIRTUAL0, 32, past the 5 bits of a register field): it is left out, and a comment names it.

(in-package :isagen)

(defun mme2-ws-p (c) (and c (find c '(#\Space #\Tab #\Newline #\Return #\Page #.(code-char 11)))))
(defun mme2-word-p (c) (and c (or (and (alphanumericp c) (< (char-code c) 128)) (char= c #\_))))

(defun mme2-int (s p)
  "the decimal integer (a sign allowed) at P after spaces, as sscanf's %d reads it: the value and the index after
   it, or NIL"
  (loop while (mme2-ws-p (and (< p (length s)) (char s p))) do (incf p))
  (let ((start p))
    (when (and (< p (length s)) (find (char s p) "+-")) (incf p))
    (let ((d p))
      (loop while (and (< p (length s)) (digit-char-p (char s p))) do (incf p))
      (and (> p d) (values (parse-integer s :start start :end p) p)))))

(defun mme2-lit (s p lit)
  "the index after the literal LIT at P (each space of LIT any run of white space, as sscanf's), or NIL"
  (loop for c across lit
        do (cond
             ((char= c #\Space) (loop while (mme2-ws-p (and (< p (length s)) (char s p))) do (incf p)))
             ((and (< p (length s)) (char= (char s p) c)) (incf p))
             (t (return-from mme2-lit nil))))
  p)

(defun mme2-field-name (expr)
  "Mesa's member expression -> (Lisp's field name, the enumeration of its codes)"
  (flet ((indexed (prefix)
           ;; PREFIX[N]: (N rest), or NIL
           (when (prefixp prefix expr)
             (multiple-value-bind (n p) (mme2-int expr (length prefix))
               (and n (< p (length expr)) (char= (char expr p) #\]) (list n (subseq expr (1+ p))))))))
    (cond ((string= expr "end_next") (list "end-next" nil))
          ((string= expr "pred_mode") (list "pred-mode" "pred"))
          ((string= expr "pred") (list "pred" "reg"))
          (t
           (or (let ((x (indexed "imm[")))
                 (and x (string= (second x) "") (list (format nil "imm~D" (first x)) nil)))
               (let ((x (indexed "alu[")))
                 (when x
                   (destructuring-bind (n rest) x
                     (cond ((prefixp ".src[" rest)
                            (multiple-value-bind (m p) (mme2-int rest 5)
                              (and m (< p (length rest)) (char= (char rest p) #\])
                                   (list (format nil "alu~D-src~D" n m) "reg"))))
                           ((string= rest ".op") (list (format nil "alu~D-op" n) "alu-op"))
                           ((string= rest ".dst") (list (format nil "alu~D-dst" n) "reg"))))))
               (let ((x (indexed "out[")))
                 (and x (or (string= (second x) ".mthd") (string= (second x) ".emit"))
                      (list (format nil "out~D-~A" (first x) (subseq (second x) 1)) "out-op")))
               (die "mme_tu104_encode packs ~A, a member this generator does not know" expr))))))

(defun mme2-read-enum (h cname prefix)
  "the enumerators (name . code) of mme_tu104_<cname> of the header H, each MME_TU104_<prefix><NAME>"
  (let* ((pat (format nil "enum ENUM_PACKED mme_tu104_~A {" cname))
         (p (or (search pat h) (die "mme_tu104.h has no ~A" pat)))
         (p (+ p (length pat)))
         (end (or (search "};" h :start2 p) (die "enum mme_tu104_~A has no end" cname)))
         (next 0) (out nil))
    (loop
      (loop while (and (< p end) (mme2-ws-p (char h p))) do (incf p))
      (when (>= p end) (return))
      (unless (and (<= (+ p (length prefix)) (length h)) (string= prefix h :start2 p :end2 (+ p (length prefix))))
        (die "enum mme_tu104_~A: ~A does not start with ~A" cname (subseq h p (min end (+ p 30))) prefix))
      (incf p (length prefix))
      (let ((s p) v)
        (loop while (and (< p end) (mme2-word-p (char h p)) (< (- p s) 63)) do (incf p))
        (let ((name (subseq h s p)))
          (loop while (and (< p end) (char= (char h p) #\Space)) do (incf p))
          (if (char= (char h p) #\=)
              (let ((sc (make-scan h (1+ p))))
                (setq v (scan-c-integer sc (format nil "enum mme_tu104_~A: ~A" cname name)))
                (setq p (scan-pos sc)))
              (setq v next))
          (loop while (and (< p end) (char= (char h p) #\Space)) do (incf p))
          (unless (char= (char h p) #\,) (die "enum mme_tu104_~A: no comma after ~A" cname name))
          (incf p)
          (push (cons (map 'string (lambda (c) (if (char= c #\_) #\- (char-downcase c))) name) v) out)
          (setq next (1+ v)))))
    (nreverse out)))

(defun mme2 ()
  (let* ((root (need-setting "root"))
         (version (need-setting "version"))
         (h (file-string (format nil "~A/src/nouveau/mme/mme_tu104.h" root)))
         (c (file-string (format nil "~A/src/nouveau/mme/mme_tu104.c" root)))
         (enc (let* ((p (or (search (format nil "~%mme_tu104_encode(") c) (die "mme_tu104.c has no function mme_tu104_encode")))
                     (end (or (search (format nil "~%}") c :start2 p) (die "mme_tu104_encode has no end"))))
                (subseq c p end)))
         (fields nil) (words (list -1 -1 -1)))
    ;; the fields: (name lo hi kind)
    (let ((p 0))
      (loop
        (setq p (search "pack_uint(b," enc :start2 p))
        (unless p (return))
        (let* ((q (+ p 12)) lo hi expr)
          (multiple-value-setq (lo q) (mme2-int enc q))
          (setq q (and lo (mme2-lit enc q " , ")))
          (when q (multiple-value-setq (hi q) (mme2-int enc q)))
          (setq q (and q hi (mme2-lit enc q " , insts[i].")))
          (when q
            (let ((e (position #\) enc :start q)))
              (when (and e (> e q)) (setq expr (subseq enc q e)))))
          (unless expr
            (die "a pack_uint line not in the form pack_uint(b, LO, HI, insts[i].FIELD): ~A" (subseq enc p (min (length enc) (+ p 60)))))
          (when (= (length fields) 32) (die "more than 32 fields"))
          (when (or (< lo 0) (< hi lo) (> hi 95)) (die "the field ~A at ~D:~D is not in the 96 bits" expr lo hi))
          (destructuring-bind (name kind) (mme2-field-name expr)
            (setq fields (append fields (list (list name lo hi kind))))))
        (incf p)))
    (unless fields (die "mme_tu104_encode packs no field"))
    ;; the words
    (let ((p 0) (n 0))
      (loop
        (setq p (search "out[i * 3 + " enc :start2 p))
        (unless p (return))
        (multiple-value-bind (w q) (mme2-int enc (+ p 12))
          (let* ((q (and w (mme2-lit enc q "] = b[")))
                 (j (and q (mme2-int enc q))))
            (unless (and w j (<= 0 w 2) (<= 0 j 2))
              (die "a store of a word not in the form out[i * 3 + W] = b[J]: ~A" (subseq enc p (min (length enc) (+ p 40)))))
            (when (>= (nth j words) 0) (die "b[~D] is stored twice" j))
            (setf (nth j words) w)
            (incf n)))
        (incf p))
      (unless (= n 3) (die "mme_tu104_encode stores ~D words, not 3" n)))
    (let ((covered (make-array 96 :initial-element nil)))
      (dolist (f fields)
        (loop for b from (second f) to (third f)
              do (when (aref covered b) (die "bit ~D is in two fields" b))
                 (setf (aref covered b) t)))
      (dotimes (b 96) (unless (aref covered b) (die "bit ~D is in no field" b))))
    (emit-line ";;;; enc.lisp - the Turing macro unit's encoding (GENERATED by tools/isagen (mme2.lisp), do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit-line ";;;; From Mesa's src/nouveau/mme/mme_tu104.h and mme_tu104.c ([MESAMME], MIT, Copyright 2022 Collabora")
    (emit ";;;; Ltd.) at ~A:~%" version)
    (emit-line ";;;; the fields that mme_tu104_encode packs, the order of the three words in memory, and the codes of")
    (emit-line ";;;; its enumerations.")
    (emit-line)
    (emit-line "(in-package :isa.nvmme)")
    (emit-line)
    ;; the fields, bit 95 first
    (emit "(defmme2enc \"")
    (let ((b 95) (first t))
      (loop while (>= b 0)
            do (let ((f (or (find b fields :key #'third) (die "no field ends at bit ~D" b))))
                 (emit "~A~A:~D" (if first "" " ") (first f) (1+ (- (third f) (second f))))
                 (setq first nil b (1- (second f))))))
    (emit-line "\")")
    (emit-line ";; bits 0-31, 32-63 and 64-95 are these words of the instruction in memory")
    (emit "(defmme2words ~D ~D ~D)~%" (first words) (second words) (third words))
    (dolist (k '(("pred" "pred" "MME_TU104_PRED_") ("reg" "reg" "MME_TU104_REG_")
                 ("alu-op" "alu_op" "MME_TU104_ALU_OP_") ("out-op" "out_op" "MME_TU104_OUT_OP_")))
      (let ((e (mme2-read-enum h (second k) (third k)))
            (width 0))
        (when (> (length e) 64) (die "enum mme_tu104_~A has more than 64 enumerators" (second k)))
        (dolist (f fields)
          (when (and (fourth f) (string= (fourth f) (first k)) (> (1+ (- (third f) (second f))) width))
            (setq width (1+ (- (third f) (second f))))))
        (when (zerop width) (die "no field holds a code of ~A" (first k)))
        (dolist (x e)
          (when (>= (cdr x) (ash 1 width))
            (emit ";; ~A's ~A (~D) is left out: no field of ~D bits holds it~%" (first k) (car x) (cdr x) width)))
        (emit "(defmme2enum ~A" (first k))
        (let ((col (+ 13 (length (first k)))))
          (dolist (x e)
            (unless (>= (cdr x) (ash 1 width))
              (let ((item (format nil " (~A ~D)" (car x) (cdr x))))
                (when (> (+ col (length item)) 118)
                  (emit "~% ")
                  (setq col 1))
                (emit "~A" item)
                (incf col (length item))))))
        (emit-line ")")))
    (let* ((key "#define MME_TU104_DRAM_COUNT ")
           (d (or (search key h) (die "mme_tu104.h has no MME_TU104_DRAM_COUNT")))
           (sc (make-scan h (+ d (length key))))
           (n (scan-c-integer sc "MME_TU104_DRAM_COUNT")))
      (unless (plusp n) (die "MME_TU104_DRAM_COUNT is not a number"))
      (emit-line ";; the words of the data RAM that DREAD and DWRITE reach (MME_TU104_DRAM_COUNT)")
      (emit "(defconstant +mme2-dram-words+ #x~X)~%" n))))

(mme2)
