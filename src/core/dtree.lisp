;;;; dtree.lisp - arch-neutral bitfield decision-tree compiler and register-flow AST classifier.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Pure compiler AST utilities shared by GPU control-flow translators:
;;;;   1. Domain-splitting decision-tree compiler over bitfield predicate clauses (DTREE-COMPILE).
;;;;   2. Packed 64-bit register-flow descriptors (constant-array indexed loads, affine transforms,
;;;;      and unsigned upper bounds) extracted directly from instruction write expressions so
;;;;      indirect-branch jump tables resolve without ISA-specific decoders.

(in-package :core)

;;; ---- 64-bit packed register-flow descriptors (runtime + build time) -------------------------
;;; tag (bits 63..60): 0 unknown, 1 indexed constant-array load, 2 affine (ra << sh) + add,
;;; 3 unsigned upper bound [0..max], 4 predicate upper bound (ra in [0..max] when pred == pol),
;;; 5 unknown predicate write (fail-closed clobber).

(defun dtree-pack-cbuf (ra bank base sh)
  "Pack indexed constant-array load descriptor (tag 1): index reg RA, BANK, byte BASE, shift SH."
  (declare (type (unsigned-byte 32) ra bank base sh))
  (logior (ash 1 60)
          (logand ra #xFF)
          (ash (logand bank #xFF) 8)
          (ash (logand base #xFFFFFFFF) 16)
          (ash (logand sh #xFF) 48)))

(defun dtree-pack-affine (ra sh add)
  "Pack linear register transform descriptor (tag 2): ((RA << SH) + ADD) mod 2^32."
  (declare (type (unsigned-byte 32) ra sh add))
  (logior (ash 2 60)
          (logand ra #xFF)
          (ash (logand sh #xFF) 8)
          (ash (logand add #xFFFFFFFF) 16)))

(defun dtree-pack-bound (max-val)
  "Pack unsigned inclusive upper-bound descriptor (tag 3): value in [0, MAX-VAL]."
  (declare (type (unsigned-byte 32) max-val))
  (logior (ash 3 60) (logand max-val #xFFFFFFFF)))

(defun dtree-pack-pbound (ra max-val pol)
  "Pack predicate unsigned upper-bound descriptor (tag 4): RA in [0, MAX-VAL] when pred == POL (0/1)."
  (declare (type (unsigned-byte 32) ra max-val pol))
  (logior (ash 4 60) (logand ra #xFF) (ash (logand max-val #xFFFFFFFF) 8) (ash (logand pol 1) 40)))

(defun dtree-pack-pwrite ()
  "Pack unknown predicate write descriptor (tag 5): predicate was written, not a usable unsigned bound."
  (ash 5 60))

(defun dtree-pack-gpred (idx neg)
  "Pack dynamic guard predicate descriptor: bit 16 valid, bits 8..15 NEG (fall-through value), bits 0..7 IDX."
  (declare (type (unsigned-byte 32) idx neg))
  (logior (ash 1 16) (ash (logand neg 1) 8) (logand idx #xFF)))

(defun dtree-flow-tag (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 4 60) d))
(defun dtree-flow-ra (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 8 0) d))
(defun dtree-flow-bank (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 8 8) d))
(defun dtree-flow-base (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 32 16) d))
(defun dtree-flow-cshift (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 8 48) d))
(defun dtree-flow-sh (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 8 8) d))
(defun dtree-flow-add (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 32 16) d))
(defun dtree-flow-bound (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 32 0) d))
(defun dtree-pbound-ra (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 8 0) d))
(defun dtree-pbound-max (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 32 8) d))
(defun dtree-pbound-pol (d) (declare (type (unsigned-byte 64) d)) (ldb (byte 1 40) d))
(defun dtree-gpred-ok (d) (declare (type (unsigned-byte 32) d)) (ldb (byte 1 16) d))
(defun dtree-gpred-idx (d) (declare (type (unsigned-byte 32) d)) (ldb (byte 8 0) d))
(defun dtree-gpred-neg (d) (declare (type (unsigned-byte 32) d)) (ldb (byte 1 8) d))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(dtree-combine-cond dtree-st-push dtree-st-find dtree-other-val
            dtree-cfg-falls-p dtree-cfg-clear-vis dtree-cfg-pred-fall dtree-cfg-next-jump-pred
            dtree-cfg-push-all-preds dtree-cfg-number-blocks dtree-cfg-enqueue dtree-cfg-add-target
            dtree-cfg-reset dtree-cfg-next-switch dtree-bool-form)))

;;; ---- arch-neutral CFG / static-stack / predecessor helpers (runtime + build time) -----------

(defun dtree-combine-cond (g c)
  "Combine condition C under guard G (each 1, 0, -1 at run time, -2 no plan)."
  (declare (type (signed-byte 64) g c))
  (cond ((or (= g -2) (= c -2)) -2)
        ((or (= g 0) (= c 0)) 0)
        ((and (= g 1) (= c 1)) 1)
        (t -1)))

(defun dtree-st-find (st-kind st-parent s kind)
  "Nearest static-stack node from S matching KIND, or #xFFFFFFFF."
  (declare (type u32 s kind))
  (let ((at s) (found #xFFFFFFFF))
    (declare (type u32 at found))
    (loop
      (when (or (= at 0) (/= found #xFFFFFFFF)) (return))
      (if (= (aref st-kind at) kind) (setq found at) (setq at (aref st-parent at))))
    found))

(defun dtree-st-push (st-depth st-parent st-kind st-target nst size nodes s kind target)
  "Find or append static-stack node (S, KIND, TARGET); #xFFFFFFFF past SIZE, #xFFFFFFFE past NODES."
  (declare (type u32 nst size nodes s kind target))
  (if (>= (aref st-depth s) size)
      #xFFFFFFFF
      (let ((found #xFFFFFFFF))
        (declare (type u32 found))
        (loop for k from 1 below nst
              do (when (and (= (aref st-parent k) s) (= (aref st-kind k) kind) (= (aref st-target k) target))
                   (setq found k)))
        (cond ((/= found #xFFFFFFFF) found)
              ((>= nst nodes) #xFFFFFFFE)
              (t (setf (aref st-parent nst) s (aref st-kind nst) kind
                       (aref st-target nst) target (aref st-depth nst) (+ (aref st-depth s) 1))
                 nst)))))

(defun dtree-other-val (rvals first nvals)
  "Smallest u32 value not present in RVALS[FIRST .. FIRST + NVALS)."
  (declare (type u32 first nvals))
  (let ((v 0) (clash 1))
    (declare (type u32 v) (type u1 clash))
    (loop
      (when (= clash 0) (return))
      (setq clash 0)
      (dotimes (k nvals)
        (when (= (aref rvals (+ first k)) v) (setq clash 1)))
      (when (= clash 1) (setq v (1+ v))))
    v))

(defun dtree-cfg-falls-p (term cond)
  "1 when an instruction with terminator kind TERM (0..6) and condition COND falls through to I + 1."
  (declare (type u8 term) (type s8 cond))
  (if (or (= term 0) (= term 2) (= term 5) (and (or (= term 3) (= term 6)) (/= cond 1))) 1 0))

(defun dtree-cfg-clear-vis (i-seen n mask)
  "Clear temporary DFS visited bits in I-SEEN[0..N) by ANDing with MASK."
  (declare (type u32 n) (type u8 mask))
  (dotimes (m n) (setf (aref i-seen m) (logand (aref i-seen m) mask)))
  nil)

(defun dtree-cfg-pred-fall (k i-seen i-term i-c)
  "Fall-through predecessor K - 1 when reachable and falling through into K, else #xFFFFFFFF."
  (declare (type u32 k))
  (if (and (> k 0)
           (/= (logand (aref i-seen (1- k)) 1) 0)
           (= (dtree-cfg-falls-p (aref i-term (1- k)) (aref i-c (1- k))) 1))
      (1- k)
      #xFFFFFFFF))

(defun dtree-cfg-next-jump-pred (k start n bytes i-seen i-term i-a i-vals i-nvals i-from vals)
  "Next reachable instruction P >= START that jumps to word K (via goto/cond/resolved-switch), else #xFFFFFFFF."
  (declare (type u32 k start n bytes))
  (let ((kbyte (wrap 32 (* k bytes))))
    (declare (type u32 kbyte))
    (loop for p from start below n
          do (when (/= (logand (aref i-seen p) 1) 0)
               (let ((tm (aref i-term p)))
                 (declare (type u8 tm))
                 (cond ((and (or (= tm 1) (= tm 2)) (= (aref i-a p) k))
                        (return-from dtree-cfg-next-jump-pred p))
                       ((and (= tm 3) (= (aref i-from p) 1))
                        (let ((first (aref i-vals p)) (nv (aref i-nvals p)))
                          (declare (type u32 first nv))
                          (dotimes (m nv)
                            (when (= (aref vals (+ first m)) kbyte)
                              (return-from dtree-cfg-next-jump-pred p))))))))))
  #xFFFFFFFF)

(defun dtree-cfg-push-all-preds (k n entry bytes dynamic i-seen i-lead i-term i-a i-c
                                 i-vals i-nvals i-from vals work min-top ptop vis-bit)
  "Push all CFG predecessors of K downward onto WORK (from PTOP down to MIN-TOP) marking VIS-BIT in I-SEEN.
   Returns new PTOP, or #xFFFFFFFF on entry reach, dynamic-stack jump target, or stack collision."
  (declare (type u32 k n entry bytes min-top ptop) (type u8 dynamic vis-bit))
  (when (or (= k entry) (and (= dynamic 1) (/= (logand (aref i-lead k) 2) 0)))
    (return-from dtree-cfg-push-all-preds #xFFFFFFFF))
  (let ((fp (dtree-cfg-pred-fall k i-seen i-term i-c)))
    (declare (type u32 fp))
    (when (and (/= fp #xFFFFFFFF) (= (logand (aref i-seen fp) vis-bit) 0))
      (when (<= ptop min-top) (return-from dtree-cfg-push-all-preds #xFFFFFFFF))
      (setf (aref i-seen fp) (logior (aref i-seen fp) vis-bit)
            ptop (1- ptop) (aref work ptop) fp)))
  (when (/= (logand (aref i-lead k) 2) 0)
    (let ((p 0))
      (declare (type u32 p))
      (loop
        (setq p (dtree-cfg-next-jump-pred k p n bytes i-seen i-term i-a i-vals i-nvals i-from vals))
        (when (= p #xFFFFFFFF) (return))
        (when (= (logand (aref i-seen p) vis-bit) 0)
          (when (<= ptop min-top) (return-from dtree-cfg-push-all-preds #xFFFFFFFF))
          (setf (aref i-seen p) (logior (aref i-seen p) vis-bit)
                ptop (1- ptop) (aref work ptop) p))
        (setq p (1+ p)))))
  ptop)

(defun dtree-cfg-number-blocks (n entry max-blocks i-seen i-lead i-term i-block b-start b-end)
  "Number reachable basic blocks from ENTRY (0), filling I-BLOCK, B-START, B-END.
   Returns block count NB (excluding exit block), or #xFFFFFFFF if NB exceeds MAX-BLOCKS - 1."
  (declare (type u32 n entry max-blocks))
  (let ((nb 1))
    (declare (type u32 nb))
    (setf (aref i-lead entry) (logior (aref i-lead entry) 1) (aref i-block entry) 0)
    (dotimes (i n)
      (when (and (/= (aref i-lead i) 0) (= (aref i-seen i) 1) (/= i entry))
        (if (>= nb (1- max-blocks))
            (return-from dtree-cfg-number-blocks #xFFFFFFFF)
            (progn (setf (aref i-block i) nb) (setq nb (1+ nb))))))
    (dotimes (i n)
      (when (and (/= (aref i-lead i) 0) (= (aref i-seen i) 1))
        (let ((b (aref i-block i)) (j i))
          (declare (type u32 b j))
          (loop
            (when (or (/= (aref i-term j) 0) (>= (1+ j) n)
                      (= (aref i-seen (1+ j)) 0) (/= (aref i-lead (1+ j)) 0))
              (return))
            (setq j (1+ j)))
          (setf (aref b-start b) i (aref b-end b) j)
          (dotimes (k (+ (- j i) 1)) (setf (aref i-block (+ i k)) b)))))
    nb))

(defun dtree-cfg-enqueue (i s nwork i-lead i-stack work)
  "Enqueue word I with stack S. Returns new NWORK, or #xFFFFFFFF when stack mismatch requests restart."
  (declare (type u32 i s nwork))
  (setf (aref i-lead i) (logior (aref i-lead i) 2))
  (let ((have (aref i-stack i)))
    (declare (type u32 have))
    (cond ((= have 0)
           (setf (aref i-stack i) (1+ s) (aref work nwork) i)
           (1+ nwork))
          ((/= have (1+ s)) #xFFFFFFFF)
          (t nwork))))

(defun dtree-cfg-add-target (i rv addr nvals max-vals max-switch verify-p i-vals i-nvals vals rvals)
  "Check/append (RV -> ADDR) for switch word I. Returns: 0 already present, 1 appended, 2 verify-miss, 3 room-full."
  (declare (type u32 i rv addr nvals max-vals max-switch) (type u1 verify-p))
  (let ((first (aref i-vals i)) (nv (aref i-nvals i)))
    (declare (type u32 first nv))
    (dotimes (k nv)
      (when (= (aref rvals (+ first k)) rv) (return-from dtree-cfg-add-target 0)))
    (cond ((= verify-p 1) 2)
          ((or (>= nvals max-vals) (>= nv max-switch)) 3)
          (t (setf (aref vals nvals) addr (aref rvals nvals) rv (aref i-nvals i) (1+ nv)) 1))))

(defun dtree-cfg-reset (n i-seen i-stack i-term i-lead i-nvals i-op i-from st-depth st-parent)
  "Reset CFG discovery arrays for N words."
  (declare (type u32 n))
  (dotimes (i n)
    (setf (aref i-seen i) 0 (aref i-stack i) 0 (aref i-term i) 0 (aref i-lead i) 0
          (aref i-nvals i) 0 (aref i-op i) -1 (aref i-from i) #xFFFFFFFF))
  (setf (aref st-depth 0) 0 (aref st-parent 0) 0)
  nil)

(defun dtree-cfg-next-switch (start n i-seen i-term i-from want-from)
  "Next reachable switch instruction K >= START with I-FROM[K] == WANT-FROM, or #xFFFFFFFF."
  (declare (type u32 start n want-from))
  (loop for k from start below n
        do (when (and (= (aref i-seen k) 1) (= (aref i-term k) 3) (= (aref i-from k) want-from))
             (return-from dtree-cfg-next-switch k)))
  #xFFFFFFFF)

;;; ---- build-time decision-tree compiler & register-flow AST matcher --------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun dtree-bool-form (e)
    "Translate summary boolean test E (NOT, IF with NIL else) into static-subset form."
    (cond ((atom e) e)
          ((eq (car e) 'not) `(not ,(dtree-bool-form (second e))))
          ((and (eq (car e) 'if) (= (length e) 4) (null (fourth e))) `(and ,(dtree-bool-form (second e)) ,(dtree-bool-form (third e))))
          ((and (eq (car e) 'if) (= (length e) 4)) `(if ,(dtree-bool-form (second e)) ,(dtree-bool-form (third e)) ,(dtree-bool-form (fourth e))))
          (t e)))

  (defun dtree-flatten-and (preds)
    "Flatten nested (and ...) forms in PREDS."
    (loop for p in preds
          if (and (consp p) (eq (car p) 'and))
            append (dtree-flatten-and (cdr p))
          else
            collect p))

  (defun dtree-pred-field-val (p widths)
    "-> (values kind field val) for a bitfield predicate P whose field is in WIDTHS, or nil."
    (flet ((field-int (op x y)
             (cond ((and (symbolp x) (assoc x widths) (integerp y)) (values op x y))
                   ((and (symbolp y) (assoc y widths) (integerp x)) (values op y x)))))
      (when (consp p)
        (case (car p)
          ((= eql) (and (= (length p) 3) (field-int :eq (second p) (third p))))
          (/= (and (= (length p) 3) (field-int :ne (second p) (third p))))
          (logbitp (and (= (length p) 3) (integerp (second p)) (symbolp (third p))
                        (assoc (third p) widths)
                        (values :bit (third p) (second p))))
          (not (when (= (length p) 2)
                 (multiple-value-bind (k f v) (dtree-pred-field-val (second p) widths)
                   (case k
                     (:eq (values :ne f v))
                     (:ne (values :eq f v))
                     (:bit (values :nbit f v))
                     (:nbit (values :bit f v))))))))))

  (defun dtree-eval-pred (p domains widths assumed-t assumed-nil)
    "-> :true, :false, or :unknown for predicate P under DOMAINS and ASSUMED-T / ASSUMED-NIL."
    (cond ((member p assumed-t :test #'equal) :true)
          ((member p assumed-nil :test #'equal) :false)
          (t (multiple-value-bind (k f v) (dtree-pred-field-val p widths)
               (if (null k)
                   :unknown
                   (let ((mask (cdr (assoc f domains)))
                         (w (cdr (assoc f widths))))
                     (case k
                       (:eq (if (or (< v 0) (>= v (ash 1 w)))
                                :false
                                (let ((bit (ash 1 v)))
                                  (cond ((= (logand mask bit) 0) :false)
                                        ((= mask bit) :true)
                                        (t :unknown)))))
                       (:ne (if (or (< v 0) (>= v (ash 1 w)))
                                :true
                                (let ((bit (ash 1 v)))
                                  (cond ((= (logand mask bit) 0) :true)
                                        ((= mask bit) :false)
                                        (t :unknown)))))
                       (:bit (let ((m (logand mask (loop for i below (ash 1 w) when (logbitp v i) sum (ash 1 i)))))
                               (cond ((= m 0) :false)
                                     ((= m mask) :true)
                                     (t :unknown))))
                       (:nbit (let ((m (logand mask (loop for i below (ash 1 w) unless (logbitp v i) sum (ash 1 i)))))
                                (cond ((= m 0) :false)
                                      ((= m mask) :true)
                                      (t :unknown))))
                       (t :unknown))))))))

  (defun dtree-restrict-domain (p truth domains widths)
    "DOMAINS updated with P holding (TRUTH non-nil) or failing (TRUTH nil)."
    (multiple-value-bind (k f v) (dtree-pred-field-val p widths)
      (when (null k) (return-from dtree-restrict-domain domains))
      (let* ((entry (assoc f domains))
             (mask (cdr entry))
             (w (cdr (assoc f widths)))
             (eff (if truth k (case k (:eq :ne) (:ne :eq) (:bit :nbit) (:nbit :bit))))
             (new-mask
              (case eff
                (:eq (if (or (< v 0) (>= v (ash 1 w))) 0 (logand mask (ash 1 v))))
                (:ne (if (or (< v 0) (>= v (ash 1 w))) mask (logand mask (lognot (ash 1 v)))))
                (:bit (logand mask (loop for i below (ash 1 w) when (logbitp v i) sum (ash 1 i))))
                (:nbit (logand mask (loop for i below (ash 1 w) unless (logbitp v i) sum (ash 1 i))))
                (t mask))))
        (if (= new-mask mask)
            domains
            (mapcar (lambda (d) (if (eq (car d) f) (cons f new-mask) d)) domains)))))

  (defun dtree-simplify-clauses (clauses domains widths assumed-t assumed-nil)
    "Simplify ordered (PREDS . VAL) CLAUSES under DOMAINS / ASSUMED-T / ASSUMED-NIL."
    (let ((out nil))
      (dolist (c clauses (nreverse out))
        (let ((kept nil) (dead nil))
          (dolist (p (car c))
            (ecase (dtree-eval-pred p domains widths assumed-t assumed-nil)
              (:true nil)
              (:false (setq dead t) (return))
              (:unknown (push p kept))))
          (unless dead
            (let ((rev (nreverse kept)))
              (push (cons rev (cdr c)) out)
              (when (null rev) (return (nreverse out)))))))))

  (defun dtree-pick-split (clauses widths)
    "Pick a predicate from the first clause of CLAUSES that resolves the most clauses."
    (let ((best nil) (best-score -1))
      (dolist (p (caar clauses) best)
        (let ((pf (nth-value 1 (dtree-pred-field-val p widths)))
              (score 0))
          (dolist (c clauses)
            (when (some (lambda (q)
                          (or (equal q p)
                              (and pf (eq pf (nth-value 1 (dtree-pred-field-val q widths))))))
                        (car c))
              (incf score)))
          (when (> score best-score)
            (setq best p best-score score))))))

  (defun dtree-if-node (p a b)
    "Build (if P A B) collapsing equal branches and merging simple OR/AND chains."
    (cond ((equal a b) a)
          ((and (consp b) (eq (car b) 'if) (equal a (third b)))
           (let ((q (second b)))
             `(if ,(if (and (consp q) (eq (car q) 'or)) `(or ,p ,@(cdr q)) `(or ,p ,q))
                  ,a ,(fourth b))))
          ((and (consp a) (eq (car a) 'if) (equal (fourth a) b))
           (let ((q (second a)))
             `(if ,(if (and (consp q) (eq (car q) 'and)) `(and ,p ,@(cdr q)) `(and ,p ,q))
                  ,(third a) ,b)))
          (t `(if ,p ,a ,b))))

  (defun dtree-compile (clauses domains widths assumed-t assumed-nil)
    "Compile ordered (PREDS . VAL) CLAUSES into a compact decision tree (default -1)."
    (let ((sc (dtree-simplify-clauses clauses domains widths assumed-t assumed-nil)))
      (cond ((null sc) -1)
            ((null (caar sc)) (cdar sc))
            ((null (cdr sc))
             (let ((preds (caar sc)) (val (cdar sc)))
               (if (equal val -1)
                   -1
                   `(if ,(if (cdr preds) `(and ,@preds) (first preds)) ,val -1))))
            (t (let* ((p (dtree-pick-split sc widths))
                      (then-t (dtree-compile
                               sc (dtree-restrict-domain p t domains widths)
                               widths (cons p assumed-t) assumed-nil))
                      (else-t (dtree-compile
                               sc (dtree-restrict-domain p nil domains widths)
                               widths assumed-t (cons p assumed-nil))))
                 (dtree-if-node p then-t else-t))))))

  ;; ---- register-flow AST classifier ----

  (defun dtree-static-expr-p (x fields)
    "Non-nil when X depends only on FIELDS, integer constants, and pure arithmetic/logic."
    (cond ((integerp x) t)
          ((member x '(t nil)) t)
          ((symbolp x) (or (and (member x fields) t)
                           (and (not (keywordp x)) (constantp x) (integerp (symbol-value x)))))
          ((atom x) nil)
          ((eq (car x) 'quote) t)
          ((not (symbolp (car x))) nil)
          ((keywordp (car x)) nil)
          ((member (car x) '(aref svref)) nil)
          ((member (car x) '(if and or not)) (every (lambda (a) (dtree-static-expr-p a fields)) (cdr x)))
          ((not (fboundp (car x))) nil)
          (t (every (lambda (a) (dtree-static-expr-p a fields)) (cdr x)))))

  (defun dtree-unwrap32 (e)
    "Strip redundant 32-bit wrap forms around E."
    (loop while (and (consp e)
                     (or (and (eq (car e) 'wrap) (= (length e) 3) (eql (second e) 32))
                         (and (eq (car e) 'logand) (= (length e) 3) (eql (third e) #xFFFFFFFF))))
          do (setq e (if (eq (car e) 'wrap) (third e) (second e))))
    e)

  (defun dtree-find-static-if (e fields)
    "Find the static condition SC of a nested (if SC A B) inside E, or nil."
    (cond ((atom e) nil)
          ((eq (car e) 'quote) nil)
          ((and (eq (car e) 'if) (<= 3 (length e) 4) (dtree-static-expr-p (second e) fields))
           (second e))
          (t (loop for a in (cdr e)
                   for hit = (dtree-find-static-if a fields)
                   when hit return hit))))

  (defun dtree-resolve-static-if (e sc truth)
    "Replace every (if SC A B) matching static condition SC in E with A (TRUTH non-nil) or B."
    (cond ((atom e) e)
          ((eq (car e) 'quote) e)
          ((and (eq (car e) 'if) (<= 3 (length e) 4) (equal (second e) sc))
           (dtree-resolve-static-if (if truth (third e) (fourth e)) sc truth))
          (t (cons (car e) (mapcar (lambda (a) (dtree-resolve-static-if a sc truth)) (cdr e))))))

  (defun dtree-match-linear (e fields)
    "Match E as ((:reg RA) << SH) + ADD with static RA, SH, ADD -> (values ra sh add) or nil."
    (let ((u (desugar-1-step (dtree-unwrap32 e))))
      (cond
        ((and (consp u) (eq (car u) :reg) (= (length u) 2) (dtree-static-expr-p (second u) fields))
         (values (second u) 0 0))
        ((and (consp u) (eq (car u) 'ash) (= (length u) 3) (dtree-static-expr-p (third u) fields))
         (multiple-value-bind (ra s a) (dtree-match-linear (second u) fields)
           (when (and ra (eql s 0) (eql a 0))
             (values ra (third u) 0))))
        ((and (consp u) (eq (car u) '+) (= (length u) 3))
         (cond
           ((dtree-static-expr-p (third u) fields)
            (multiple-value-bind (ra s a) (dtree-match-linear (second u) fields)
              (when ra (values ra s (if (eql a 0) (third u) `(wrap 32 (+ ,a ,(third u))))))))
           ((dtree-static-expr-p (second u) fields)
            (multiple-value-bind (ra s a) (dtree-match-linear (third u) fields)
              (when ra (values ra s (if (eql a 0) (second u) `(wrap 32 (+ ,a ,(second u))))))))))
        ((and (consp u) (eq (car u) '-) (= (length u) 3) (dtree-static-expr-p (third u) fields))
         (let ((neg (if (integerp (third u)) (- (third u)) `(wrap 32 (- ,(third u))))))
           (multiple-value-bind (ra s a) (dtree-match-linear (second u) fields)
             (when ra (values ra s (if (eql a 0) neg `(wrap 32 (+ ,a ,neg)))))))))))

  (defun dtree-const-eq-p (x val)
    "Non-nil when X is integer VAL or a constant symbol whose value equals VAL."
    (or (eql x val)
        (and (symbolp x) (not (keywordp x)) (constantp x) (eql (symbol-value x) val))))

  (defun dtree-match-cbuf (e fields array-words)
    "Match E as an indexed constant-array 32-bit word load -> (values ra bank base sh) or nil."
    (let ((u (dtree-unwrap32 e)))
      (when (and (consp u) (eq (car u) 'aref) (= (length u) 3))
        (let ((entry (assoc (second u) array-words)))
          (when entry
            (let* ((bw (cdr entry))
                   (ix (desugar-1-step (third u))))
              (when (and (consp ix) (eq (car ix) '+) (= (length ix) 3))
                (let ((p1 (second ix)) (p2 (third ix)) (bank nil) (woff nil))
                  (flet ((mul-bank (term)
                           (when (and (consp term) (eq (car term) '*) (= (length term) 3))
                             (cond ((and (dtree-const-eq-p (third term) bw) (dtree-static-expr-p (second term) fields))
                                    (second term))
                                   ((and (dtree-const-eq-p (second term) bw) (dtree-static-expr-p (third term) fields))
                                    (third term))))))
                    (cond ((setq bank (mul-bank p1)) (setq woff p2))
                          ((setq bank (mul-bank p2)) (setq woff p1))))
                  (when (and bank woff)
                    (when (and (consp woff) (eq (car woff) 'wrap) (= (length woff) 3))
                      (setq woff (third woff)))
                    (when (and (consp woff) (eq (car woff) 'ash) (= (length woff) 3) (eql (third woff) -2))
                      (multiple-value-bind (ra sh base) (dtree-match-linear (second woff) fields)
                        (when ra (values ra bank base sh)))))))))))))

  (defun dtree-match-bound (e fields)
    "Match E as an unsigned upper-bounded value in [0, K] -> static form K, or nil."
    (let ((u (dtree-unwrap32 e)))
      (cond
        ((and (consp u) (member (car u) '(logand umin)) (= (length u) 3))
         (cond ((dtree-static-expr-p (third u) fields) (third u))
               ((dtree-static-expr-p (second u) fields) (second u))))
        ((and (consp u) (eq (car u) 'if) (= (length u) 4))
         (let ((c (second u)) (th (dtree-unwrap32 (third u))) (el (dtree-unwrap32 (fourth u)))
               (lt nil))
           (cond ((and (consp c) (eq (car c) '<) (= (length c) 3)) (setq lt c))
                 ((and (consp c) (eq (car c) '=) (= (length c) 3) (eql (third c) 1)
                       (consp (second c)) (eq (car (second c)) 'b2i) (= (length (second c)) 2)
                       (consp (second (second c))) (eq (car (second (second c))) '<) (= (length (second (second c))) 3))
                  (setq lt (second (second c)))))
           (when lt
             (let ((a (dtree-unwrap32 (second lt))) (b (dtree-unwrap32 (third lt))))
               (cond ((and (equal th a) (equal el b)
                           (dtree-static-expr-p b fields)
                           (not (and (consp a) (eq (car a) 'sext))))
                      (third lt))
                     ((and (equal th b) (equal el a)
                           (dtree-static-expr-p a fields)
                           (not (and (consp b) (eq (car b) 'sext))))
                      (second lt))))))))))

  (defun dtree-nodes-within-p (e limit)
    "Non-nil when AST E has at most LIMIT cons cells (guards compile-time splitting on huge bodies)."
    (let ((n 0))
      (labels ((walk (x)
                 (when (and (consp x) (<= n limit))
                   (incf n)
                   (walk (car x))
                   (walk (cdr x)))))
        (walk e)
        (<= n limit))))

  (defun dtree-reg-flow-form (e dst fields array-words &optional (depth 0))
    "Compile register write expression E into a Lisp form returning a packed 64-bit flow descriptor (0 if unknown)."
    (cond
      ((or (> depth 5)
           (not (dtree-nodes-within-p e 800))
           (dtree-static-expr-p e fields)
           (equal (dtree-unwrap32 e) (list :reg dst)))
       0)
      ((and (consp e) (eq (car e) 'if) (<= 3 (length e) 4) (dtree-static-expr-p (second e) fields))
       (let ((a (dtree-reg-flow-form (third e) dst fields array-words (1+ depth)))
             (b (dtree-reg-flow-form (fourth e) dst fields array-words (1+ depth))))
         (dtree-if-node (second e) a b)))
      (t
       (let ((sc (dtree-find-static-if e fields)))
         (if sc
             (let ((a (dtree-reg-flow-form (dtree-resolve-static-if e sc t) dst fields array-words (1+ depth)))
                   (b (dtree-reg-flow-form (dtree-resolve-static-if e sc nil) dst fields array-words (1+ depth))))
               (dtree-if-node sc a b))
             (multiple-value-bind (ra bank base sh) (dtree-match-cbuf e fields array-words)
               (if ra
                   `(dtree-pack-cbuf (wrap 32 ,ra) (wrap 32 ,bank) (wrap 32 ,base) (wrap 32 ,sh))
                   (let ((bnd (dtree-match-bound e fields)))
                     (if bnd
                         `(dtree-pack-bound (wrap 32 ,bnd))
                         (multiple-value-bind (lra lsh ladd) (dtree-match-linear e fields)
                           (if lra
                               (if (integerp lsh)
                                   (if (and (>= lsh 0) (< lsh 32))
                                       `(dtree-pack-affine (wrap 32 ,lra) ,lsh (wrap 32 ,ladd))
                                       0)
                                   `(let ((s ,lsh))
                                      (if (and (>= s 0) (< s 32))
                                          (dtree-pack-affine (wrap 32 ,lra) (wrap 32 s) (wrap 32 ,ladd))
                                          0)))
                               0))))))))))))

  (defun dtree-reg-leaf (e fields)
    "If E is an unsigned (:reg RA) with static RA (no sext), return RA, else nil."
    (let ((u (dtree-unwrap32 e)))
      (when (and (consp u) (eq (car u) :reg) (= (length u) 2) (dtree-static-expr-p (second u) fields))
        (second u))))

  (defun dtree-match-ucmp-bit (e fields)
    "Match E as an unsigned comparison of (:reg RA) against static K -> (values ra k strict-p in-range-pol) or nil.
     STRICT-P t means max = K - 1 (rejecting K = 0); nil means max = K. IN-RANGE-POL is 0 or 1."
    (labels ((b2i-cmp (x)
               (when (and (consp x) (eq (car x) 'b2i) (= (length x) 2) (consp (second x)) (= (length (second x)) 3))
                 (second x)))
             (unwrap (x pol)
               (cond
                 ((and (consp x) (eq (car x) '-) (= (length x) 3) (eql (second x) 1))
                  (unwrap (third x) (- 1 pol)))
                 ((and (consp x) (eq (car x) 'logxor) (= (length x) 3) (eql (third x) 1))
                  (unwrap (second x) (- 1 pol)))
                 ((and (consp x) (eq (car x) 'logxor) (= (length x) 3) (eql (second x) 1))
                  (unwrap (third x) (- 1 pol)))
                 ((and (consp x) (eq (car x) 'logand) (= (length x) 3) (eql (third x) 1))
                  (unwrap (second x) pol))
                 ((and (consp x) (eq (car x) 'logand) (= (length x) 3) (eql (second x) 1))
                  (unwrap (third x) pol))
                 ((and (consp x) (eq (car x) 'logior) (= (length x) 3) (eql (third x) 0))
                  (unwrap (second x) pol))
                 ((and (consp x) (eq (car x) 'logior) (= (length x) 3) (eql (second x) 0))
                  (unwrap (third x) pol))
                 ((and (consp x) (eq (car x) 'logxor) (= (length x) 3) (eql (third x) 0))
                  (unwrap (second x) pol))
                 ((and (consp x) (eq (car x) 'logxor) (= (length x) 3) (eql (second x) 0))
                  (unwrap (third x) pol))
                 (t (values x pol)))))
      (multiple-value-bind (u pol) (unwrap e 1)
        (let ((c (b2i-cmp u)))
          (cond
            (c
             (let ((op (first c)) (lhs (second c)) (rhs (third c)))
               (cond
                 ;; (< ra k) => ra <= k-1 when pred=pol; (> ra k) => ra <= k when pred=1-pol
                 ((and (eq op '<) (dtree-reg-leaf lhs fields) (dtree-static-expr-p rhs fields))
                  (values (dtree-reg-leaf lhs fields) rhs t pol))
                 ((and (eq op '>) (dtree-reg-leaf lhs fields) (dtree-static-expr-p rhs fields))
                  (values (dtree-reg-leaf lhs fields) rhs nil (- 1 pol)))
                 ((and (eq op '>) (dtree-static-expr-p lhs fields) (dtree-reg-leaf rhs fields))
                  (values (dtree-reg-leaf rhs fields) lhs t pol))
                 ((and (eq op '<) (dtree-static-expr-p lhs fields) (dtree-reg-leaf rhs fields))
                  (values (dtree-reg-leaf rhs fields) lhs nil (- 1 pol))))))
            ;; (logior (b2i (< ra k)) (b2i (= ra k))) => ra <= k when pred=pol
            ;; (logior (b2i (> ra k)) (b2i (= ra k))) => ra <= k-1 when pred=1-pol
            ((and (consp u) (eq (car u) 'logior) (= (length u) 3))
             (let ((c1 (b2i-cmp (second u))) (c2 (b2i-cmp (third u))))
               (when (and c1 c2)
                 (when (eq (first c1) '=) (rotatef c1 c2))
                 (when (and (eq (first c2) '=) (equal (second c1) (second c2)) (equal (third c1) (third c2)))
                   (let ((op (first c1)) (lhs (second c1)) (rhs (third c1)))
                     (cond
                       ((and (eq op '<) (dtree-reg-leaf lhs fields) (dtree-static-expr-p rhs fields))
                        (values (dtree-reg-leaf lhs fields) rhs nil pol))
                       ((and (eq op '>) (dtree-reg-leaf lhs fields) (dtree-static-expr-p rhs fields))
                        (values (dtree-reg-leaf lhs fields) rhs t (- 1 pol)))
                       ((and (eq op '>) (dtree-static-expr-p lhs fields) (dtree-reg-leaf rhs fields))
                        (values (dtree-reg-leaf rhs fields) lhs nil pol))
                       ((and (eq op '<) (dtree-static-expr-p lhs fields) (dtree-reg-leaf rhs fields))
                        (values (dtree-reg-leaf rhs fields) lhs t (- 1 pol))))))))))))))

  (defun dtree-pred-bound-form (e dst-flag fields &optional (depth 0))
    "Compile predicate write expression E for DST-FLAG into a Lisp form returning a 64-bit descriptor:
     0 if no-op (writes back DST-FLAG), tag 4 (dtree-pack-pbound) for an unsigned upper bound, or tag 5 (dtree-pack-pwrite)."
    (cond
      ((equal e dst-flag) 0)
      ((> depth 14) '(dtree-pack-pwrite))
      ((and (consp e) (eq (car e) 'if) (<= 3 (length e) 4) (dtree-static-expr-p (second e) fields))
       (let ((a (dtree-pred-bound-form (third e) dst-flag fields (1+ depth)))
             (b (dtree-pred-bound-form (fourth e) dst-flag fields (1+ depth))))
         (dtree-if-node (second e) a b)))
      ((and (consp e) (member (car e) '(logand logior) :test #'eq) (= (length e) 3)
            (or (dtree-static-expr-p (second e) fields) (dtree-static-expr-p (third e) fields)))
       (let* ((s2 (dtree-static-expr-p (second e) fields))
              (st (if s2 (second e) (third e)))
              (dy (if s2 (third e) (second e)))
              (want (if (eq (car e) 'logand) 1 0))
              (sub (dtree-pred-bound-form dy dst-flag fields (1+ depth))))
         (cond
           ((equal sub '(dtree-pack-pwrite)) sub)
           ((integerp st) (if (= (logand st 1) want) sub '(dtree-pack-pwrite)))
           (t (dtree-if-node `(= (logand ,st 1) ,want) sub '(dtree-pack-pwrite))))))
      (t
       (let ((sc (and (dtree-nodes-within-p e 8192) (dtree-find-static-if e fields))))
         (if sc
             (let ((a (dtree-pred-bound-form (dtree-resolve-static-if e sc t) dst-flag fields (1+ depth)))
                   (b (dtree-pred-bound-form (dtree-resolve-static-if e sc nil) dst-flag fields (1+ depth))))
               (dtree-if-node sc a b))
             (multiple-value-bind (ra k strict-p pol) (dtree-match-ucmp-bit e fields)
               (if ra
                   `(let ((kv ,k))
                      (declare (type (signed-byte 64) kv))
                      (if (or (< kv ,(if strict-p 1 0)) (> kv #xFFFFFFFF))
                          (dtree-pack-pwrite)
                          (dtree-pack-pbound (wrap 32 ,ra) (wrap 32 ,(if strict-p '(1- kv) 'kv)) ,pol)))
                   '(dtree-pack-pwrite))))))))

  (defun dtree-guard-pred-form (e fields &optional (depth 0))
    "Compile guard expression E into a Lisp form returning (dtree-pack-gpred idx neg) when dynamically guarded
     by a single flag bit, or 0 when static/unknown."
    (flet ((flag-idx (x)
             (cond ((and (consp x) (eq (car x) :flag) (= (length x) 4) (dtree-static-expr-p (fourth x) fields))
                    (fourth x))
                   ((and (consp x) (eq (car x) 'bit-at) (= (length x) 3)
                         (consp (second x)) (eq (car (second x)) :slot)
                         (dtree-static-expr-p (third x) fields))
                    (third x))))
           (gpred-xor (idx neg)
             `(let ((nv (wrap 32 ,neg)))
                (declare (type (unsigned-byte 32) nv))
                (if (/= (logandc2 nv 1) 0) 0 (dtree-pack-gpred (wrap 32 ,idx) nv)))))
      (cond
        ((or (> depth 12) (dtree-static-expr-p e fields)) 0)
        ((flag-idx e) `(dtree-pack-gpred (wrap 32 ,(flag-idx e)) 0))
        ((and (consp e) (eq (car e) 'logxor) (= (length e) 3))
         (cond
           ((and (flag-idx (second e)) (dtree-static-expr-p (third e) fields))
            (gpred-xor (flag-idx (second e)) (third e)))
           ((and (flag-idx (third e)) (dtree-static-expr-p (second e) fields))
            (gpred-xor (flag-idx (third e)) (second e)))
           (t (let ((sc (dtree-find-static-if e fields)))
                (if sc
                    (dtree-if-node sc
                                   (dtree-guard-pred-form (dtree-resolve-static-if e sc t) fields (1+ depth))
                                   (dtree-guard-pred-form (dtree-resolve-static-if e sc nil) fields (1+ depth)))
                    0)))))
        ((and (consp e) (eq (car e) 'if) (<= 3 (length e) 4) (dtree-static-expr-p (second e) fields))
         (dtree-if-node (second e)
                        (dtree-guard-pred-form (third e) fields (1+ depth))
                        (dtree-guard-pred-form (fourth e) fields (1+ depth))))
        (t
         (let ((sc (dtree-find-static-if e fields)))
           (if sc
               (dtree-if-node sc
                              (dtree-guard-pred-form (dtree-resolve-static-if e sc t) fields (1+ depth))
                              (dtree-guard-pred-form (dtree-resolve-static-if e sc nil) fields (1+ depth)))
               0))))))

  (defun dtree-guard-pred-slot (e)
    "Return the unique predicate register-file/slot symbol referenced by guard expression E, or NIL if 0 or >1."
    (let ((slots nil))
      (labels ((walk (x)
                 (cond ((atom x) nil)
                       ((and (eq (car x) :flag) (= (length x) 4) (symbolp (second x)))
                        (pushnew (second x) slots :test (lambda (a b) (string= (symbol-name a) (symbol-name b)))))
                       ((and (eq (car x) 'bit-at) (= (length x) 3) (consp (second x))
                             (eq (car (second x)) :slot) (symbolp (second (second x))))
                        (pushnew (second (second x)) slots :test (lambda (a b) (string= (symbol-name a) (symbol-name b)))))
                       (t (dolist (c (cdr x)) (walk c))))))
        (walk e)
        (when (= (length slots) 1) (first slots)))))

  (defun dtree-pred-writes-form (w vars pred-slot p-sym)
    "Fold instruction write list W into (values body clobber-p) for flag writes targeting PRED-SLOT against param P-SYM."
    (let ((body 0) (clobber nil))
      (dolist (p (reverse w))
        (let* ((lhs (car p)) (dst (if (and (consp lhs) (eq (car lhs) :place)) (second lhs) lhs)))
          (cond ((and (consp dst) (eq (car dst) :flag)
                      (or (null pred-slot) (and (symbolp (second dst)) (string= (symbol-name (second dst)) (symbol-name pred-slot)))))
                 (if (and (= (length dst) 4) (dtree-static-expr-p (fourth dst) vars))
                     (let ((f (dtree-pred-bound-form (cdr p) dst vars)))
                       (unless (eql f 0)
                         (setq body (if (eql body 0)
                                        `(if (= (wrap 32 ,(fourth dst)) ,p-sym) ,f 0)
                                        `(let ((pb (if (= (wrap 32 ,(fourth dst)) ,p-sym) ,f 0)))
                                           (declare (type (unsigned-byte 64) pb))
                                           (if (/= pb 0) pb ,body))))))
                     (setq clobber t)))
                ((and pred-slot (consp dst) (member (car dst) '(:rf :slot) :test #'eq)
                      (symbolp (second dst)) (string= (symbol-name (second dst)) (symbol-name pred-slot)))
                 (setq clobber t)))))
      (values body clobber)))

  (defun dtree-reg-writes-form (w vars r-sym)
    "Fold instruction write list W into a form: -1 where a register it writes is the one R-SYM names, else -2; or -1,
     where W is not known, or a place in it is no register that VARS decide, no flag and no effect."
    (let ((regs nil))
      (dolist (p (if (consp w) w '(nil)))
        (let* ((lhs (car p)) (dst (if (and (consp lhs) (eq (car lhs) :place)) (second lhs) lhs)))
          (cond ((and (consp dst) (eq (car dst) :reg) (dtree-static-expr-p (second dst) vars))
                 (pushnew `(= (wrap 32 ,(second dst)) ,r-sym) regs :test #'equal))
                ((and (consp dst) (member (car dst) '(:flag :effect) :test #'eq)))
                (t (return-from dtree-reg-writes-form -1)))))
      (if regs `(if (or ,@(nreverse regs)) -1 -2) -2)))

  (defun dtree-static-values (steps roots leaf-fn &optional (pkg :isel))
    "-> (values vals binds): static values of ROOTS in DAG STEPS (each a form, -1 at run time,
     -2 no plan), collapsing identical static branches and sharing multi-use sub-choices in BINDS."
    (let ((step-map (make-hash-table :test 'eq))
          (memo (make-hash-table :test 'eq))
          (hc (make-hash-table :test 'equal))
          (nodes nil)
          (next-id 0))
      (dolist (s steps) (setf (gethash (first s) step-map) (cdr s)))
      (labels ((eval-step (v)
                 (multiple-value-bind (val hit) (gethash v memo)
                   (cond (hit val)
                         ((eq v :none) -2)
                         (t (let ((res (destructuring-bind (kind what &rest rest) (gethash v step-map)
                                         (declare (ignore kind))
                                         (case what
                                           (:leaf (funcall leaf-fn (first rest)))
                                           (:static (let ((a (eval-step (second rest)))
                                                          (b (eval-step (third rest))))
                                                      (if (equal a b)
                                                          a
                                                          (let ((key (list (first rest) a b)))
                                                            (or (gethash key hc)
                                                                (let ((ref (cons :sv next-id)))
                                                                  (push (list next-id (first rest) a b) nodes)
                                                                  (incf next-id)
                                                                  (setf (gethash key hc) ref)))))))
                                           (t -1)))))
                              (setf (gethash v memo) res)))))))
        (let ((rvals (mapcar #'eval-step roots))
              (node-vec (coerce (reverse nodes) 'vector))
              (counts (make-array next-id :initial-element 0))
              (binds nil)
              (bound (make-array next-id :initial-element nil)))
          (labels ((count-ref (x)
                     (when (and (consp x) (eq (car x) :sv))
                       (incf (aref counts (cdr x)))))
                   (emit (x)
                     (if (and (consp x) (eq (car x) :sv))
                         (let ((id (cdr x)))
                           (or (aref bound id)
                               (let ((nd (aref node-vec id)))
                                 `(if ,(second nd) ,(emit (third nd)) ,(emit (fourth nd))))))
                         x)))
            (dolist (rv rvals) (count-ref rv))
            (dotimes (id next-id)
              (let ((nd (aref node-vec id)))
                (count-ref (third nd))
                (count-ref (fourth nd))))
            (dotimes (id next-id)
              (when (>= (aref counts id) 2)
                (let ((nd (aref node-vec id))
                      (var (intern (format nil "SV-~D" id) pkg)))
                  (push `(,var (if ,(second nd) ,(emit (third nd)) ,(emit (fourth nd)))) binds)
                  (setf (aref bound id) var))))
            (values (mapcar #'emit rvals) (nreverse binds)))))))

  (defun dtree-bind-used (fields body)
    "Wrap BODY in LET binding only those (VAR INIT) entries of FIELDS whose VAR appears in BODY."
    (let ((seen (make-hash-table :test #'eq)))
      (labels ((walk (x)
                 (cond ((symbolp x) (setf (gethash x seen) t))
                       ((consp x) (walk (car x)) (walk (cdr x))))))
        (walk body))
      (let ((used (remove-if-not (lambda (f) (gethash (first f) seen)) fields)))
        (if used `(let ,used ,body) body))))

  (defun dtree-group-clauses (clauses)
    "Merge (KEY BODY) CASE clauses with EQUAL bodies into ((K1 K2 ...) BODY) clauses."
    (let ((groups nil))
      (dolist (cl clauses)
        (let* ((k (first cl)) (b (second cl))
               (hit (find b groups :key #'cdr :test #'equal)))
          (if hit
              (push k (car hit))
              (push (cons (list k) b) groups))))
      (mapcar (lambda (g)
                (let ((ks (nreverse (car g))))
                  (list (if (cdr ks) ks (car ks)) (cdr g))))
              (nreverse groups))))
