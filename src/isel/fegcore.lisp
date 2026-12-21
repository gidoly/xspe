;;;; fegcore.lisp - the flat e-graph of equality saturation, in the static subset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The e-graph of ucas src/egraph.c [UCAS] as tools/ctil/src/feg.c had it: nodes, union-find
;;;; classes, FNV-1a hash-consing, congruence closure with folding and x << k = x * 2^k, two-way
;;;; rule matching, and cheapest-term extraction [EGG21]. feg.lisp is its Lisp side.
;;;; FEGC-START starts one e-graph; FEGC-ADD gives expressions, FEGC-PATTERN/FEGC-RULE rules,
;;;; FEGC-SATURATE runs them, FEGC-SAME/FEGC-EXTRACT answer. Class/node/pattern/term numbers are
;;;; 0,1,2... in creation order. +FEG-WRAP+/+FEG-SEXT+ put width in A, operand in B; one-operand
;;;; ops have B -1. -1 is the caller's max-nodes capacity; a full store gives FEGC-FAILED.
;;;; Engine (docs/ctil.md): ctil lowers FEGC-... entries to C; ECL runs this Lisp.

(in-package :isel)

;;; ---- capacities ---------------------------------------------------------------------------

;; Measured on the PPU plans of the x86 search with the ported engines on (ppu-x86-search, 41
;; instructions: 57 saturations, 142 equivalences of the rule inference) and on the isel tests that
;; saturate (feg, rules, port): at most 176 nodes, 383 pattern nodes of 58 rules, patterns of 10
;; nodes and 72 terms extracted in one call; isel_fegnative's e-graphs have 1078 nodes at most. The
;; nodes are the default max-nodes of FEG-SATURATE (feg.c's FEG_DEF_NODES), so that each call within
;; that budget gets feg.c's answer. A capacity that is full makes the call give no answer, and
;; feg.lisp says so on stderr.
(defconstant +feg-nodes+ 16384 "nodes of the e-graph; also its classes: one class for each node")
(defconstant +feg-table+ 32768 "slots of the hash-cons table at most: twice +FEG-NODES+, a power of two")
(defconstant +feg-patterns+ 1024 "pattern nodes of the rules of one e-graph")
(defconstant +feg-rules+ 256)
(defconstant +feg-goals+ 32 "the pattern nodes a match has still to match, at most")
(defconstant +feg-terms+ 16384 "terms extracted in one FEGC-EXTRACT")
(defconstant +feg-matches+ 300 "matches of a rule in one direction, in one round: ucas's limit")
(defconstant +feg-pvars+ 8 "pattern variables of a rule")
(defconstant +feg-match-binds+ 2400 "+FEG-MATCHES+ times +FEG-PVARS+")
(defconstant +feg-alts+ 32 "the cheapest alternatives at the root, at most")
(defconstant +feg-inf+ 1152921504606846976 "2^60: a cost of no term")

;;; ---- codes ----------------------------------------------------------------------------------

;; the operations (feg.c's numbers)
(defconstant +feg-const+ 1 "KI: the value")
(defconstant +feg-var+ 2 "A: the variable's number")
(defconstant +feg-add+ 3)
(defconstant +feg-sub+ 4)
(defconstant +feg-mul+ 5)
(defconstant +feg-and+ 6)
(defconstant +feg-or+ 7)
(defconstant +feg-xor+ 8)
(defconstant +feg-shl+ 9)
(defconstant +feg-shr+ 10 "logical")
(defconstant +feg-sar+ 11 "arithmetic")
(defconstant +feg-neg+ 12)
(defconstant +feg-not+ 13)
(defconstant +feg-andn+ 14 "(logand (lognot a) b)")
(defconstant +feg-wrap+ 15 "A: the width")
(defconstant +feg-sext+ 16 "A: the width")
(defconstant +feg-pvar+ 17 "a pattern variable: A its number")

;; which capacity is full (FEGC-FAILED)
(defconstant +feg-full-nodes+ 1)
(defconstant +feg-full-table+ 2)
(defconstant +feg-full-patterns+ 3)
(defconstant +feg-full-rules+ 4)
(defconstant +feg-full-goals+ 5)
(defconstant +feg-full-terms+ 6)

;;; ---- the store ----------------------------------------------------------------------------

(defstore fegs *fegs*
  (failed) (width) (max-nodes) (nnd) (ncls) (htcap) (htused) (changed)
  (fold-v nil (signed-byte 64))         ; what FEGK-FOLD gave
  ;; nodes
  (nd-op +feg-nodes+ (unsigned-byte 8))
  (nd-a +feg-nodes+ (signed-byte 32)) (nd-b +feg-nodes+ (signed-byte 32))
  (nd-ki +feg-nodes+ (signed-byte 64))
  (nd-cid +feg-nodes+ (signed-byte 32)) ; the class it was made in
  (nd-next +feg-nodes+ (signed-byte 32)); the next node of its class, or -1
  ;; classes
  (uf +feg-nodes+ (signed-byte 32))     ; union-find
  (head +feg-nodes+ (signed-byte 32)) (tail +feg-nodes+ (signed-byte 32))   ; its nodes, or -1
  (cls-ops +feg-nodes+ (unsigned-byte 32)) ; bitmask of ops of its canonical nodes
  (has-k +feg-nodes+ (unsigned-byte 8)) (kv +feg-nodes+ (signed-byte 64))    ; its constant
  ;; the hash-cons table: node + 1, 0 when empty; HT2 while it grows
  (ht +feg-table+ (signed-byte 32)) (ht2 +feg-table+ (signed-byte 32))
  ;; rules
  (npat)
  (pat-op +feg-patterns+ (unsigned-byte 8))
  (pat-a +feg-patterns+ (signed-byte 32)) (pat-b +feg-patterns+ (signed-byte 32))
  (pat-ki +feg-patterns+ (signed-byte 64))
  (nrules) (rule-lhs +feg-rules+) (rule-rhs +feg-rules+) (rule-both +feg-rules+ (unsigned-byte 8))
  ;; matching: the variables bound, the goals still to match (pattern, class), the matches
  (bind +feg-pvars+ (signed-byte 32))
  (goal-p +feg-goals+) (goal-c +feg-goals+ (signed-byte 32))
  (mroot) (nmatch)
  (match-root +feg-matches+ (signed-byte 32)) (match-bind +feg-match-binds+ (signed-byte 32))
  ;; extraction
  (best-cost +feg-nodes+ (signed-byte 64)) (best-nd +feg-nodes+ (signed-byte 32))
  (memo +feg-nodes+ (signed-byte 32)) (vis +feg-nodes+ (unsigned-byte 8))
  (ncand) (cand +feg-nodes+ (signed-byte 32)) (cand-cost +feg-nodes+ (signed-byte 64))
  (cand-ok +feg-nodes+ (unsigned-byte 8))
  (nex) (ex-op +feg-terms+ (unsigned-byte 8))
  (ex-a +feg-terms+ (signed-byte 32)) (ex-b +feg-terms+ (signed-byte 32))
  (ex-ki +feg-terms+ (signed-byte 64))
  (best-root nil (signed-byte 32)) (root-cost nil (signed-byte 64))
  (nalts) (alt-root +feg-alts+ (signed-byte 32)) (alt-cost +feg-alts+ (signed-byte 64)))

(defmacro fegs (slot &optional (index nil index-p))
  "the store's counter SLOT, or element INDEX of its array SLOT"
  (let ((reader (intern (format nil "FEGS-~A" slot) :isel)))
    (if index-p `(aref (,reader *fegs*) ,index) `(,reader *fegs*))))

(defun fegk-fail (why)
  "the capacity of code WHY is full; the first cause is kept"
  (declare (type u32 why))
  (when (= (fegs failed) 0) (setf (fegs failed) why))
  0)

;;; ---- words ----------------------------------------------------------------------------------

(defun fegk-s64 (u)
  "the 64-bit word U as a signed integer"
  (declare (type u64 u))
  (the (signed-byte 64)
       (if (>= u #x8000000000000000) (- (logand u #x7FFFFFFFFFFFFFFF) #x8000000000000000) u)))

(defun fegk-norm (w v)
  "V in W bits, unsigned (ctil_feg_norm): V itself when W is not 1 to 63"
  (declare (type s32 w) (type s64 v))
  (if (or (<= w 0) (>= w 64))
      v
      (let ((k (logand w 63)))
        (declare (type (unsigned-byte 6) k))
        (logand v (- (ash 1 k) 1)))))

(defun fegk-sext (w v)
  "V's low W bits, sign-extended (ctil_feg_sext): V itself when W is not 1 to 63"
  (declare (type s32 w) (type s64 v))
  (if (or (<= w 0) (>= w 64))
      v
      (let* ((k (logand w 63)) (u (logand v (- (ash 1 k) 1))))
        (declare (type (unsigned-byte 6) k) (type u64 u))
        (if (/= (logand u (ash 1 (- k 1))) 0) (- u (ash 1 k)) u))))

(defun fegk-arity (op)
  (declare (type u32 op))
  (cond ((or (= op +feg-neg+) (= op +feg-not+)) 1)
        ((and (>= op +feg-add+) (<= op +feg-sext+)) 2)
        (t 0)))

(defun fegk-imm (op)
  "1 when OP's first operand is a width, not a class"
  (declare (type u32 op))
  (if (or (= op +feg-wrap+) (= op +feg-sext+)) 1 0))

(defun fegk-fold (op ka kb wparam)
  "1 when OP folds on constants KA and KB (WRAP and SEXT: on KB, to WPARAM bits), the value then in
   FOLD-V; else 0"
  (declare (type u32 op) (type s64 ka kb) (type s32 wparam))
  (let* ((w (fegs width))
         (ua (logand (fegk-norm w ka) #xFFFFFFFFFFFFFFFF))
         (ub (logand (fegk-norm w kb) #xFFFFFFFFFFFFFFFF))
         (sh (logand ub 63))
         (r 0) (ok 1))
    (declare (type s32 w) (type u64 ua ub) (type (unsigned-byte 6) sh) (type s64 r) (type u32 ok))
    (cond ((= op +feg-add+) (setq r (fegk-s64 (logand (+ ua ub) #xFFFFFFFFFFFFFFFF))))
          ((= op +feg-sub+) (setq r (fegk-s64 (logand (- ua ub) #xFFFFFFFFFFFFFFFF))))
          ((= op +feg-mul+) (setq r (fegk-s64 (logand (* ua ub) #xFFFFFFFFFFFFFFFF))))
          ((= op +feg-and+) (setq r (fegk-s64 (logand ua ub))))
          ((= op +feg-or+) (setq r (fegk-s64 (logior ua ub))))
          ((= op +feg-xor+) (setq r (fegk-s64 (logxor ua ub))))
          ((= op +feg-andn+) (setq r (fegk-s64 (logand (logxor ua #xFFFFFFFFFFFFFFFF) ub))))
          ((= op +feg-neg+) (setq r (fegk-s64 (logand (- 0 ua) #xFFFFFFFFFFFFFFFF))))
          ((= op +feg-not+) (setq r (fegk-s64 (logxor ua #xFFFFFFFFFFFFFFFF))))
          ((= op +feg-shl+)
           (if (>= ub w) (setq ok 0) (setq r (fegk-s64 (logand (ash ua sh) #xFFFFFFFFFFFFFFFF)))))
          ((= op +feg-shr+)
           (if (>= ub w) (setq ok 0) (setq r (fegk-s64 (ash ua (- sh))))))
          ((= op +feg-sar+)
           (if (>= ub w) (setq ok 0) (setq r (ash (fegk-sext w (fegk-s64 ua)) (- sh)))))
          ((= op +feg-wrap+)
           (if (or (<= wparam 0) (> wparam 64)) (setq ok 0) (setq r (fegk-norm wparam kb))))
          ((= op +feg-sext+)
           (if (or (<= wparam 0) (> wparam 64)) (setq ok 0) (setq r (fegk-sext wparam kb))))
          (t (setq ok 0)))
    (when (= ok 1) (setf (fegs fold-v) (fegk-norm w r)))
    ok))

;;; ---- the hash-cons table ---------------------------------------------------------------------

(defun fegk-hash (op a b ki)
  "FNV-1a over the node's operation, operands and (a constant's) value, folded to 32 bits"
  (declare (type u32 op) (type s32 a b) (type s64 ki))
  (let ((h 1469598103934665603))
    (declare (type u64 h))
    (setq h (logand (* (logxor h op) 1099511628211) #xFFFFFFFFFFFFFFFF))
    (setq h (logand (* (logxor h (logand a #xFFFFFFFF)) 1099511628211) #xFFFFFFFFFFFFFFFF))
    (setq h (logand (* (logxor h (logand b #xFFFFFFFF)) 1099511628211) #xFFFFFFFFFFFFFFFF))
    (when (= op +feg-const+)
      (setq h (logand (* (logxor h (logand ki #xFFFFFFFFFFFFFFFF)) 1099511628211) #xFFFFFFFFFFFFFFFF)))
    (setq h (logxor h (ash h -33)))
    (logand h #xFFFFFFFF)))

(defun fegk-ht-grow ()
  "the table at twice its slots, the nodes put in again in the order of their old slots"
  (let* ((cap (fegs htcap)) (ncap (if (= cap 0) 1024 (* 2 cap))) (mask (- ncap 1)))
    (declare (type u32 cap ncap mask))
    (if (> ncap +feg-table+)
        (fegk-fail +feg-full-table+)
        (progn
          (dotimes (i ncap) (setf (fegs ht2 i) 0))
          (dotimes (i cap)
            (let ((e (fegs ht i)))
              (declare (type s32 e))
              (when (> e 0)
                (let* ((n (- e 1))
                       (s (logand (fegk-hash (fegs nd-op n) (fegs nd-a n) (fegs nd-b n) (fegs nd-ki n)) mask)))
                  (declare (type s32 n) (type u32 s))
                  (loop while (/= (fegs ht2 s) 0) do (setq s (logand (+ s 1) mask)))
                  (setf (fegs ht2 s) e)))))
          (dotimes (i ncap) (setf (fegs ht i) (fegs ht2 i)))
          (setf (fegs htcap) ncap)
          0))))

(defun fegk-ht-find (op a b ki)
  "the node OP A B KI of the table, or -1"
  (declare (type u32 op) (type s32 a b) (type s64 ki))
  (let* ((mask (- (fegs htcap) 1)) (s (logand (fegk-hash op a b ki) mask)) (hit -1))
    (declare (type u32 mask s) (type s32 hit))
    (loop while (and (< hit 0) (/= (fegs ht s) 0))
          do (let ((n (- (fegs ht s) 1)))
               (declare (type s32 n))
               (if (and (= (fegs nd-op n) op) (= (fegs nd-a n) a) (= (fegs nd-b n) b)
                        (or (/= op +feg-const+) (= (fegs nd-ki n) ki)))
                   (setq hit n)
                   (setq s (logand (+ s 1) mask)))))
    hit))

(defun fegk-ht-put (n)
  "node N into the first empty slot from its own"
  (declare (type s32 n))
  (when (>= (* 2 (fegs htused)) (fegs htcap)) (fegk-ht-grow))
  (when (< (* 2 (fegs htused)) (fegs htcap))
    (let* ((mask (- (fegs htcap) 1))
           (s (logand (fegk-hash (fegs nd-op n) (fegs nd-a n) (fegs nd-b n) (fegs nd-ki n)) mask)))
      (declare (type u32 mask s))
      (loop while (/= (fegs ht s) 0) do (setq s (logand (+ s 1) mask)))
      (setf (fegs ht s) (+ n 1) (fegs htused) (+ (fegs htused) 1))))
  0)

;;; ---- classes and nodes ----------------------------------------------------------------------

(defun fegk-find (c)
  "the root of C's class; every class on the way is made to point at it"
  (declare (type s32 c))
  (let ((r c))
    (declare (type s32 r))
    (loop while (/= (fegs uf r) r) do (setq r (fegs uf r)))
    (loop while (/= (fegs uf c) r)
          do (let ((p (fegs uf c)))
               (declare (type s32 p))
               (setf (fegs uf c) r)
               (setq c p)))
    r))

(defun fegk-union (a b)
  "-> 1 when the classes of A and B were apart and are one now (the smaller number its root), else 0"
  (declare (type s32 a b))
  (if (or (< a 0) (< b 0))
      0
      (progn
        (setq a (fegk-find a) b (fegk-find b))
        (if (= a b)
            0
            (progn
              (when (< b a) (let ((x a)) (declare (type s32 x)) (setq a b b x)))
              (setf (fegs uf b) a)
              (when (>= (fegs head b) 0)
                (if (< (fegs head a) 0)
                    (setf (fegs head a) (fegs head b) (fegs tail a) (fegs tail b))
                    (setf (fegs nd-next (fegs tail a)) (fegs head b) (fegs tail a) (fegs tail b)))
                (setf (fegs head b) -1 (fegs tail b) -1))
              (when (and (= (fegs has-k b) 1) (= (fegs has-k a) 0))
                (setf (fegs has-k a) 1 (fegs kv a) (fegs kv b)))
              (setf (fegs cls-ops a) (logior (fegs cls-ops a) (fegs cls-ops b)))
              1)))))

(defun fegk-add-node (op a b ki)
  "the class of node OP A B KI, the node made when it is new; -1 when the e-graph has its MAX-NODES"
  (declare (type u32 op) (type s32 a b) (type s64 ki))
  (let ((ar (fegk-arity op)) (hit -1))
    (declare (type u32 ar) (type s32 hit))
    (cond ((= op +feg-const+) (setq a 0 b 0 ki (fegk-norm (fegs width) ki)))
          ((= op +feg-var+) (setq b 0 ki 0))
          (t (setq ki 0)
             (when (and (>= ar 1) (= (fegk-imm op) 0)) (setq a (fegk-find a)))
             (if (>= ar 2) (setq b (fegk-find b)) (setq b -1))))
    (setq hit (fegk-ht-find op a b ki))
    (cond ((>= hit 0) (fegk-find (fegs nd-cid hit)))
          ((>= (fegs nnd) (fegs max-nodes)) -1)
          ((>= (fegs nnd) +feg-nodes+) (fegk-fail +feg-full-nodes+) -1)
          (t
           (let ((c (fegs ncls)) (n (fegs nnd)))
             (declare (type s32 c n))
             (setf (fegs uf c) c (fegs head c) n (fegs tail c) n (fegs cls-ops c) (ash 1 op) (fegs has-k c) 0 (fegs kv c) 0
                   (fegs ncls) (+ c 1)
                   (fegs nd-op n) op (fegs nd-a n) a (fegs nd-b n) b (fegs nd-ki n) ki
                   (fegs nd-cid n) c (fegs nd-next n) -1
                   (fegs nnd) (+ n 1))
             (fegk-ht-put n)
             (if (= op +feg-const+)
                 (setf (fegs has-k c) 1 (fegs kv c) ki)
                 (when (>= ar 1)
                   (let ((folded 0))
                     (declare (type u32 folded))
                     (cond ((= (fegk-imm op) 1)
                            (when (= (fegs has-k b) 1) (setq folded (fegk-fold op 0 (fegs kv b) a))))
                           ((= ar 1)
                            (when (= (fegs has-k a) 1) (setq folded (fegk-fold op (fegs kv a) 0 0))))
                           (t
                            (when (and (= (fegs has-k a) 1) (= (fegs has-k b) 1))
                              (setq folded (fegk-fold op (fegs kv a) (fegs kv b) 0)))))
                     (when (= folded 1)
                       (let ((kc (fegk-add-node +feg-const+ 0 0 (fegs fold-v))))
                         (declare (type s32 kc))
                         (when (>= kc 0) (fegk-union c kc))
                         (setq c (fegk-find c)))))))
             c)))))

(defun fegk-rebuild ()
  "the congruence closure: each node's operands their roots, congruent nodes' classes one, and
   classes folded to constants, x << k merged with x * 2^k; again until nothing changes. -> 1 when
   it joined classes"
  (let ((any 0) (changed 1))
    (declare (type u32 any changed))
    (loop while (= changed 1)
          do (setq changed 0)
             (dotimes (i (fegs htcap)) (setf (fegs ht i) 0))
             (setf (fegs htused) 0)
             (dotimes (i (fegs nnd))
               (let ((op (fegs nd-op i)))
                 (declare (type u32 op))
                 (setf (fegs nd-cid i) (fegk-find (fegs nd-cid i)))
                 (when (and (>= (fegk-arity op) 1) (= (fegk-imm op) 0))
                   (setf (fegs nd-a i) (fegk-find (fegs nd-a i))))
                 (when (>= (fegk-arity op) 2)
                   (setf (fegs nd-b i) (fegk-find (fegs nd-b i))))
                 (let ((hit (fegk-ht-find op (fegs nd-a i) (fegs nd-b i) (fegs nd-ki i))))
                   (declare (type s32 hit))
                   (if (>= hit 0)
                       (when (= (fegk-union (fegs nd-cid hit) (fegs nd-cid i)) 1)
                         (setq changed 1 any 1))
                       (fegk-ht-put i)))))
             ;; constants folded, and shifts by a constant as products, on the classes as merged
             (let ((ncur (fegs nnd)))
               (declare (type u32 ncur))
               (dotimes (i ncur)
                 (let* ((op (fegs nd-op i)) (a (fegs nd-a i)) (b (fegs nd-b i))
                        (cid (fegk-find (fegs nd-cid i))) (ar (fegk-arity op)))
                   (declare (type u32 op ar) (type s32 a b cid))
                   (unless (or (= op +feg-const+) (= op +feg-var+))
                     (when (= (fegs has-k cid) 0)
                       (let ((folded 0))
                         (declare (type u32 folded))
                         (cond ((= (fegk-imm op) 1)
                                (when (= (fegs has-k b) 1) (setq folded (fegk-fold op 0 (fegs kv b) a))))
                               ((= ar 1)
                                (when (= (fegs has-k a) 1) (setq folded (fegk-fold op (fegs kv a) 0 0))))
                               ((= ar 2)
                                (when (and (= (fegs has-k a) 1) (= (fegs has-k b) 1))
                                  (setq folded (fegk-fold op (fegs kv a) (fegs kv b) 0)))))
                         (when (= folded 1)
                           (let ((kc (fegk-add-node +feg-const+ 0 0 (fegs fold-v))))
                             (declare (type s32 kc))
                             (when (and (>= kc 0) (= (fegk-union cid kc) 1))
                               (setq changed 1 any 1))))))
                     ;; ucas src/egraph.c: x << k = x * 2^k for a constant 0 <= k < width
                     (when (and (= op +feg-shl+) (= (fegs has-k b) 1))
                       (let ((sh (fegs kv b)))
                         (declare (type s64 sh))
                         (when (and (>= sh 0) (< sh (fegs width)) (< sh 63))
                           (let ((k2 (fegk-add-node +feg-const+ 0 0 (ash 1 (logand sh 63)))))
                             (declare (type s32 k2))
                             (when (>= k2 0)
                               (let ((mc (fegk-add-node +feg-mul+ a k2 0)))
                                 (declare (type s32 mc))
                                 (when (and (>= mc 0) (= (fegk-union cid mc) 1))
                                   (setq changed 1 any 1)))))))))))))
    (dotimes (c (fegs ncls)) (setf (fegs head c) -1 (fegs tail c) -1 (fegs cls-ops c) 0))
    (dotimes (i (fegs nnd))
      (let ((op (fegs nd-op i)))
        (declare (type u32 op))
        (when (= (fegk-ht-find op (fegs nd-a i) (fegs nd-b i) (fegs nd-ki i)) i)
          (let ((cid (fegk-find (fegs nd-cid i))))
            (declare (type s32 cid))
            (setf (fegs nd-cid i) cid (fegs nd-next i) -1 (fegs cls-ops cid) (logior (fegs cls-ops cid) (ash 1 op)))
            (if (< (fegs head cid) 0) (setf (fegs head cid) i (fegs tail cid) i) (setf (fegs nd-next (fegs tail cid)) i (fegs tail cid) i))))))
    any))

;;; ---- matching and applying rules --------------------------------------------------------------

;; A match goes over the goals GOAL-P / GOAL-C 0 to TOP - 1: patterns still to match against
;; classes, the last one first. feg.c's continuations are these goals: a pattern of two operands
;; puts its second operand's goal below its first's. A function of a goal puts the goals it
;; changes back before it returns.

(defun fegk-match-found ()
  "the match of the bindings as they are, for the class MROOT, when the limit is not reached"
  (let ((m (fegs nmatch)))
    (declare (type u32 m))
    (when (< m +feg-matches+)
      (setf (fegs match-root m) (fegs mroot))
      (dotimes (v +feg-pvars+) (setf (fegs match-bind (+ (* m +feg-pvars+) v)) (fegs bind v)))
      (setf (fegs nmatch) (+ m 1))))
  0)

(defun fegk-match (top)
  "every match of goals 0 to TOP - 1 under the bindings as they are"
  (declare (type u32 top))
  (cond ((>= (fegs nmatch) +feg-matches+) 0)
        ((= top 0) (fegk-match-found))
        ((>= top +feg-goals+) (fegk-fail +feg-full-goals+))
        (t
         (let* ((i (- top 1)) (p (fegs goal-p i)) (c0 (fegs goal-c i)) (c (fegk-find c0))
                (op (fegs pat-op p)) (above-p (fegs goal-p top)) (above-c (fegs goal-c top)))
           (declare (type u32 i p op above-p) (type s32 c0 c above-c))
           (cond
             ((= op +feg-pvar+)
              (let ((v (fegs pat-a p)))
                (declare (type s32 v))
                (when (and (>= v 0) (< v +feg-pvars+))
                  (let ((prev (fegs bind v)))
                    (declare (type s32 prev))
                    (if (>= prev 0)
                        (when (= (fegk-find prev) c) (fegk-match i))
                        (progn
                          (setf (fegs bind v) c)
                          (fegk-match i)
                          (setf (fegs bind v) -1)))))))
             ((= op +feg-const+)
              (when (and (= (fegs has-k c) 1) (= (fegs kv c) (fegk-norm (fegs width) (fegs pat-ki p))))
                (fegk-match i)))
             (t
              (when (/= (logand (fegs cls-ops c) (ash 1 op)) 0)
                (let ((n (fegs head c)) (ar (fegk-arity op)))
                  (declare (type s32 n) (type u32 ar))
                  (loop while (and (>= n 0) (< (fegs nmatch) +feg-matches+))
                        do (when (= (fegs nd-op n) op)
                             (cond ((= ar 0)
                                    (unless (and (= op +feg-var+) (/= (fegs nd-a n) (fegs pat-a p)))
                                      (fegk-match i)))
                                   ((= ar 1)
                                    (setf (fegs goal-p i) (fegs pat-a p) (fegs goal-c i) (fegs nd-a n))
                                    (fegk-match top))
                                   ((= (fegk-imm op) 1)
                                    (when (= (fegs nd-a n) (fegs pat-a p))
                                      (setf (fegs goal-p i) (fegs pat-b p) (fegs goal-c i) (fegs nd-b n))
                                      (fegk-match top)))
                                   (t
                                    (setf (fegs goal-p i) (fegs pat-b p) (fegs goal-c i) (fegs nd-b n)
                                          (fegs goal-p top) (fegs pat-a p) (fegs goal-c top) (fegs nd-a n))
                                    (fegk-match (+ top 1)))))
                           (setq n (fegs nd-next n)))))))
           (setf (fegs goal-p i) p (fegs goal-c i) c0 (fegs goal-p top) above-p (fegs goal-c top) above-c)
           0))))

(defun fegk-instantiate (p m)
  "the class of pattern P under the bindings of match M, its nodes added; -1 when they cannot be"
  (declare (type u32 p m))
  (let ((op (fegs pat-op p)))
    (declare (type u32 op))
    (cond ((= op +feg-pvar+)
           (let ((v (fegs pat-a p)))
             (declare (type s32 v))
             (if (or (< v 0) (>= v +feg-pvars+) (< (fegs match-bind (+ (* m +feg-pvars+) v)) 0))
                 -1
                 (fegk-find (fegs match-bind (+ (* m +feg-pvars+) v))))))
          ((= op +feg-const+) (fegk-add-node +feg-const+ 0 0 (fegs pat-ki p)))
          ((= op +feg-var+) (fegk-add-node +feg-var+ (fegs pat-a p) 0 0))
          ((= (fegk-arity op) 1)
           (let ((a (fegk-instantiate (fegs pat-a p) m)))
             (declare (type s32 a))
             (if (< a 0) -1 (fegk-add-node op a -1 0))))
          ((= (fegk-imm op) 1)
           (let ((b (fegk-instantiate (fegs pat-b p) m)))
             (declare (type s32 b))
             (if (< b 0) -1 (fegk-add-node op (fegs pat-a p) b 0))))
          (t
           (let ((a (fegk-instantiate (fegs pat-a p) m)))
             (declare (type s32 a))
             (if (< a 0)
                 -1
                 (let ((b (fegk-instantiate (fegs pat-b p) m)))
                   (declare (type s32 b))
                   (if (< b 0) -1 (fegk-add-node op a b 0)))))))))

(defun fegk-apply (lhs rhs)
  "the matches of pattern LHS (+FEG-MATCHES+ at most, classes in order), then each merged with RHS
   under its bindings while the e-graph has fewer than MAX-NODES; CHANGED when one joined classes"
  (declare (type u32 lhs rhs))
  (setf (fegs nmatch) 0)
  (let ((c 0) (rop (fegs pat-op lhs)))
    (declare (type s32 c) (type u32 rop))
    (let ((rmask (if (< rop +feg-pvar+) (ash 1 rop) 0)))
      (declare (type u32 rmask))
      (loop while (and (< c (fegs ncls)) (< (fegs nmatch) +feg-matches+))
            do (when (and (= (fegs uf c) c) (>= (fegs head c) 0) (or (= rmask 0) (/= (logand (fegs cls-ops c) rmask) 0)))
                 (dotimes (v +feg-pvars+) (setf (fegs bind v) -1))
                 (setf (fegs mroot) c (fegs goal-p 0) lhs (fegs goal-c 0) c)
                 (fegk-match 1))
               (setq c (+ c 1)))))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (and (< i (fegs nmatch)) (< (fegs nnd) (fegs max-nodes)))
          do (let ((rc (fegk-instantiate rhs i)))
               (declare (type s32 rc))
               (when (and (>= rc 0) (= (fegk-union (fegs match-root i) rc) 1))
                 (setf (fegs changed) 1)))
             (setq i (+ i 1))))
  0)

(defun fegk-full ()
  "1 when the e-graph has its MAX-NODES, or a capacity is full"
  (if (or (>= (fegs nnd) (fegs max-nodes)) (/= (fegs failed) 0)) 1 0))

(defun fegk-saturate (rounds)
  "the rules, round after round, ROUNDS at most, until a round changes nothing or the e-graph is
   full; -> the rounds run"
  (declare (type s32 rounds))
  (fegk-rebuild)
  (let ((round 0) (done 0))
    (declare (type s32 round) (type u32 done))
    (loop while (and (= done 0) (< round rounds))
          do (setf (fegs changed) 0)
             (let ((r 0))
               (declare (type u32 r))
               (loop while (< r (fegs nrules))
                     do (fegk-apply (fegs rule-lhs r) (fegs rule-rhs r))
                        (when (= (fegs rule-both r) 1) (fegk-apply (fegs rule-rhs r) (fegs rule-lhs r)))
                        (setq r (if (= (fegk-full) 1) (fegs nrules) (+ r 1)))))
             (when (= (fegk-rebuild) 1) (setf (fegs changed) 1))
             (when (or (= (fegs changed) 0) (= (fegk-full) 1)) (setq done 1))
             (setq round (+ round 1)))
    round))

;;; ---- extraction -----------------------------------------------------------------------------

(defun fegk-weight (op)
  "a node's own cost: 0 for a constant or a variable, 1 for an operation"
  (declare (type u32 op))
  (if (or (= op +feg-const+) (= op +feg-var+)) 0 1))

(defun fegk-node-cost (n root)
  "node N's cost with its operands' cheapest terms; -1 when an operand has none, or is class ROOT
   (ROOT -1: none is)"
  (declare (type s32 n root))
  (let* ((op (fegs nd-op n)) (ar (fegk-arity op)) (cost (fegk-weight op)))
    (declare (type u32 op ar) (type s64 cost))
    (cond ((= ar 1)
           (let ((ca (fegk-find (fegs nd-a n))))
             (declare (type s32 ca))
             (if (or (= ca root) (>= (fegs best-cost ca) +feg-inf+)) -1 (+ cost (fegs best-cost ca)))))
          ((and (= ar 2) (= (fegk-imm op) 1))
           (let ((cb (fegk-find (fegs nd-b n))))
             (declare (type s32 cb))
             (if (or (= cb root) (>= (fegs best-cost cb) +feg-inf+)) -1 (+ cost (fegs best-cost cb)))))
          ((= ar 2)
           (let ((ca (fegk-find (fegs nd-a n))) (cb (fegk-find (fegs nd-b n))))
             (declare (type s32 ca cb))
             (if (or (= ca root) (= cb root) (>= (fegs best-cost ca) +feg-inf+) (>= (fegs best-cost cb) +feg-inf+))
                 -1
                 (+ cost (fegs best-cost ca) (fegs best-cost cb)))))
          (t cost))))

(defun fegk-best-table ()
  "each class's cheapest node, BEST-ND, of cost BEST-COST: a fixed point over the classes in order"
  (dotimes (c (fegs ncls)) (setf (fegs best-cost c) +feg-inf+ (fegs best-nd c) -1))
  (let ((changed 1))
    (declare (type u32 changed))
    (loop while (= changed 1)
          do (setq changed 0)
             (dotimes (c (fegs ncls))
               (when (and (= (fegs uf c) c) (>= (fegs head c) 0))
                 (let ((n (fegs head c)))
                   (declare (type s32 n))
                   (loop while (>= n 0)
                         do (let ((cost (fegk-node-cost n -1)))
                              (declare (type s64 cost))
                              (when (and (>= cost 0) (< cost (fegs best-cost c)))
                                (setf (fegs best-cost c) cost (fegs best-nd c) n)
                                (setq changed 1)))
                            (setq n (fegs nd-next n))))))))
  0)

(defun fegk-term (op a b ki)
  "a term of the extraction; -> its number, or -1"
  (declare (type u32 op) (type s32 a b) (type s64 ki))
  (let ((e (fegs nex)))
    (declare (type u32 e))
    (if (>= e +feg-terms+)
        (progn (fegk-fail +feg-full-terms+) -1)
        (progn
          (setf (fegs ex-op e) op (fegs ex-a e) a (fegs ex-b e) b (fegs ex-ki e) ki (fegs nex) (+ e 1))
          e))))

(defun fegk-emit-class (c)
  "the term of class C's cheapest node, once for each class; -1 on a cycle or for no node"
  (declare (type s32 c))
  (setq c (fegk-find c))
  (cond ((>= (fegs memo c) 0) (fegs memo c))
        ((or (= (fegs vis c) 1) (< (fegs best-nd c) 0)) -1)
        (t (setf (fegs vis c) 1)
           (setf (fegs memo c) (fegk-emit-node (fegs best-nd c)))
           (setf (fegs vis c) 0)
           (fegs memo c))))

(defun fegk-emit-node (n)
  "the term of node N, its operands' terms first; -1 when one has none"
  (declare (type s32 n))
  (let* ((op (fegs nd-op n)) (ar (fegk-arity op)) (ea (fegs nd-a n)) (eb (fegs nd-b n)) (ok 1))
    (declare (type u32 op ar ok) (type s32 ea eb))
    (cond ((= ar 1)
           (setq ea (fegk-emit-class (fegs nd-a n)) eb -1)
           (when (< ea 0) (setq ok 0)))
          ((and (= ar 2) (= (fegk-imm op) 1))
           (setq eb (fegk-emit-class (fegs nd-b n)))
           (when (< eb 0) (setq ok 0)))
          ((= ar 2)
           (setq ea (fegk-emit-class (fegs nd-a n)))
           (if (< ea 0)
               (setq ok 0)
               (progn
                 (setq eb (fegk-emit-class (fegs nd-b n)))
                 (when (< eb 0) (setq ok 0))))))
    (if (= ok 0) -1 (fegk-term op ea eb (fegs nd-ki n)))))

;; kernel: one item per I
(defun fegk-cand-item (i)
  "candidate I of the root's nodes (CAND): its cost into CAND-COST, CAND-OK 1 when no operand is
   the root or has no term"
  (declare (type u32 i))
  (let ((cost (fegk-node-cost (fegs cand i) (fegs mroot))))
    (declare (type s64 cost))
    (setf (fegs cand-ok i) (if (>= cost 0) 1 0) (fegs cand-cost i) (if (>= cost 0) cost 0)))
  0)

(defun fegk-cand-less (i j)
  "1 when candidate I comes before candidate J: cheaper, or as cheap and an older node"
  (declare (type u32 i j))
  (if (or (< (fegs cand-cost i) (fegs cand-cost j))
          (and (= (fegs cand-cost i) (fegs cand-cost j)) (< (fegs cand i) (fegs cand j))))
      1
      0))

(defun fegk-alts (root max-alts)
  "into ALT-ROOT / ALT-COST the terms of the MAX-ALTS cheapest nodes of class ROOT (a root) whose
   operands are not ROOT, cheapest first"
  (declare (type s32 root) (type u32 max-alts))
  (let ((n (fegs head root)) (k 0) (kept 0))
    (declare (type s32 n) (type u32 k kept))
    (loop while (>= n 0) do (setf (fegs cand k) n) (setq k (+ k 1) n (fegs nd-next n)))
    (setf (fegs ncand) k (fegs mroot) root)
    (dotimes (i k) (fegk-cand-item i))
    ;; the candidates that have a cost, in their order; then sorted by cost and node
    (dotimes (i k)
      (when (= (fegs cand-ok i) 1)
        (setf (fegs cand kept) (fegs cand i) (fegs cand-cost kept) (fegs cand-cost i))
        (setq kept (+ kept 1))))
    (loop for i from 1 below kept
          do (let ((j i))
               (declare (type u32 j))
               (loop while (and (> j 0) (= (fegk-cand-less j (- j 1)) 1))
                     do (let ((x (fegs cand j)) (xc (fegs cand-cost j)))
                          (declare (type s32 x) (type s64 xc))
                          (setf (fegs cand j) (fegs cand (- j 1)) (fegs cand-cost j) (fegs cand-cost (- j 1))
                                (fegs cand (- j 1)) x (fegs cand-cost (- j 1)) xc))
                        (setq j (- j 1)))))
    (setf (fegs nalts) 0)
    (let ((i 0))
      (declare (type u32 i))
      (loop while (and (< i kept) (< (fegs nalts) max-alts))
            do (let ((at (fegs nex)))
                 (declare (type u32 at))
                 (dotimes (c (fegs ncls)) (setf (fegs memo c) -1))
                 (setf (fegs vis root) 1)
                 (let ((e (fegk-emit-node (fegs cand i))))
                   (declare (type s32 e))
                   (setf (fegs vis root) 0)
                   (if (>= e 0)
                       (setf (fegs alt-root (fegs nalts)) e (fegs alt-cost (fegs nalts)) (fegs cand-cost i)
                             (fegs nalts) (+ (fegs nalts) 1))
                       (setf (fegs nex) at))))
               (setq i (+ i 1)))))
  (fegs nalts))

;;; ---- the entries: what feg.lisp calls ---------------------------------------------------------

(defmacro feg-entry (name c-name lambda-list &body body)
  "an entry of the e-graph, for feg.lisp: ctil lowers it into itself, as fegc_C-NAME (core's
   DEFINE-ENGINE-ENTRY), and runs that C in its place"
  `(define-engine-entry fegcore ,name ,c-name ,lambda-list ,@body))

(feg-entry fegc-start "start" (width max-nodes)
  "an empty e-graph on WIDTH-bit words (64 when not 1 to 64), of MAX-NODES nodes at most (16384
   when not above 0), with no rules"
  (declare (type s64 width max-nodes))
  (setf (fegs failed) 0 (fegs nnd) 0 (fegs ncls) 0 (fegs htcap) 1024 (fegs htused) 0
        (fegs npat) 0 (fegs nrules) 0 (fegs nex) 0 (fegs nalts) 0 (fegs best-root) -1 (fegs root-cost) 0
        (fegs width) (if (and (> width 0) (<= width 64)) width 64)
        (fegs max-nodes) (if (and (> max-nodes 0) (< max-nodes #x80000000)) max-nodes 16384))
  (dotimes (i 1024) (setf (fegs ht i) 0))
  0)

(feg-entry fegc-add "add" (op a b ki)
  "the class of node OP A B KI (+FEG-CONST+: KI; +FEG-VAR+: A), the node added when it is new;
   -1 when the e-graph has its max-nodes"
  (declare (type u32 op) (type s32 a b) (type s64 ki))
  (fegk-add-node op a b ki))

(feg-entry fegc-pattern "pattern" (op a b ki)
  "a pattern node: OP on patterns A and B (made before it), constant KI, variable or pattern
   variable A; -> its number, or -1 when the patterns are full"
  (declare (type u32 op) (type s32 a b) (type s64 ki))
  (let ((p (fegs npat)))
    (declare (type u32 p))
    (if (>= p +feg-patterns+)
        (progn (fegk-fail +feg-full-patterns+) -1)
        (progn
          (setf (fegs pat-op p) op (fegs pat-a p) a (fegs pat-b p) b (fegs pat-ki p) ki (fegs npat) (+ p 1))
          p))))

(feg-entry fegc-rule "rule" (lhs rhs both)
  "the rule LHS -> RHS (patterns), and RHS -> LHS when BOTH is 1"
  (declare (type s32 lhs rhs) (type u32 both))
  (let ((r (fegs nrules)))
    (declare (type u32 r))
    (cond ((or (< lhs 0) (< rhs 0)) 0)
          ((>= r +feg-rules+) (fegk-fail +feg-full-rules+))
          (t (setf (fegs rule-lhs r) lhs (fegs rule-rhs r) rhs (fegs rule-both r) (if (= both 0) 0 1)
                   (fegs nrules) (+ r 1))
             0))))

(feg-entry fegc-saturate "saturate" (rounds)
  "the rules, ROUNDS rounds at most; -> the rounds run"
  (declare (type s32 rounds))
  (fegk-saturate rounds))

(feg-entry fegc-same "same" (a b)
  "1 when classes A and B are one class, else 0 (and when one is -1)"
  (declare (type s32 a b))
  (if (and (>= a 0) (>= b 0) (= (fegk-find a) (fegk-find b))) 1 0))

(feg-entry fegc-extract "extract" (root max-alts)
  "the cheapest term of class ROOT, and those of its MAX-ALTS (1 to 32) cheapest nodes; -> how many
   of these"
  (declare (type s32 root) (type s32 max-alts))
  (setf (fegs nex) 0 (fegs nalts) 0 (fegs best-root) -1 (fegs root-cost) +feg-inf+)
  (when (>= root 0)
    (dotimes (c (fegs ncls)) (setf (fegs memo c) -1 (fegs vis c) 0))
    (fegk-best-table)
    (let ((r (fegk-find root)))
      (declare (type s32 r))
      (setf (fegs best-root) (fegk-emit-class r) (fegs root-cost) (fegs best-cost r))
      (fegk-alts r (max 1 (min +feg-alts+ max-alts)))))
  (fegs nalts))

(feg-entry fegc-failed "failed" ()
  "0, or the code of the capacity that is full (+FEG-FULL-...+): the answers are then of no use"
  (fegs failed))

(feg-entry fegc-best-root "best_root" () "the term of the cheapest, or -1" (fegs best-root))
(feg-entry fegc-best-cost "best_cost" () "its cost; 2^60: none" (fegs root-cost))
(feg-entry fegc-alt-root "alt_root" (i) (declare (type u32 i)) (fegs alt-root i))
(feg-entry fegc-term-op "term_op" (e) (declare (type u32 e)) (fegs ex-op e))
(feg-entry fegc-term-a "term_a" (e) (declare (type u32 e)) (fegs ex-a e))
(feg-entry fegc-term-b "term_b" (e) (declare (type u32 e)) (fegs ex-b e))
(feg-entry fegc-term-ki "term_ki" (e) (declare (type u32 e)) (fegs ex-ki e))
(feg-entry fegc-nodes "nodes" () "the nodes of the e-graph" (fegs nnd))

(feg-entry fegc-classes "classes" ()
  "the classes of the e-graph that are roots and have nodes"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (c (fegs ncls))
      (when (and (= (fegs uf c) c) (>= (fegs head c) 0)) (setq n (+ n 1))))
    n))

(feg-entry fegc-used "used" (what)
  "how much of the capacity of code WHAT (+FEG-FULL-...+) is in use now"
  (declare (type u32 what))
  (cond ((= what +feg-full-nodes+) (fegs nnd)) ((= what +feg-full-table+) (fegs htcap))
        ((= what +feg-full-patterns+) (fegs npat)) ((= what +feg-full-rules+) (fegs nrules))
        ((= what +feg-full-terms+) (fegs nex))
        (t 0)))

;; the evaluator runs ctil's C of the entries above from here on, when ctil was built from this file
#+ctil (%engine 'fegcore)
