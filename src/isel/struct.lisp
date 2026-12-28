;;;; struct.lisp - a control flow graph's structured form: Ramsey's placement of block and loop scopes, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Step 9's gap G6. A target with structured control flow only (SPIR-V's
;;;; selections and loops, each with its merge declared) cannot take a
;;;; guest's branches as they are. This module takes a graph of basic blocks
;;;; and gives the constructs that run the same blocks in the same order,
;;;; as a list of tokens that an emitter reads in order. It knows no ISA and
;;;; no target: a translator makes the graph from its guest (spvxl.lisp
;;;; from SM53's control summaries) and writes the tokens in its target.
;;;;
;;;; The method is Norman Ramsey's [RAMSEY22] ("Beyond Relooper"): on a
;;;; reducible graph, each block is placed under its immediate dominator
;;;; (the dominators by Cooper, Harvey and Kennedy's iteration over reverse
;;;; postorder [CHK01]); a block that more than one forward edge reaches is
;;;; reached by a branch out of a block scope that ends just before it; a
;;;; loop header opens a loop scope, which a branch back to it continues.
;;;; Every scope is a loop construct for the emitter: a block scope runs once
;;;; (its continue target is never reached), so that leaving it is a break
;;;; to its merge. A branch to a scope further out than the innermost stores
;;;; the scope in a variable (the pending exit) and breaks; each scope it
;;;; leaves on the way tests the variable at its merge.
;;;;
;;;; One change to Ramsey's placement keeps the code that leaves a loop out
;;;; of the loop's construct, where the lanes still in the loop would
;;;; otherwise run beside it: a block outside a loop whose immediate
;;;; dominator is inside it is placed under the loop's header, in a block
;;;; scope around the loop, and reached by a branch, even with one
;;;; predecessor. This is ScarletNX's structure.c ([SCARLETNX], src/nx/gpu/
;;;; shader/structure.c, GPL-3.0-or-later), ported here with its tokens.
;;;;
;;;; The graph (SCFG, made with MAKE-SCFG):
;;;;
;;;;   (scfg-begin g nb)            NB blocks, block 0 the entry
;;;;   (scfg-block g b term s0 s1)  block B ends as TERM: +scfg-fall+ (it runs
;;;;                                on into S0), +scfg-goto+ (S0), +scfg-cond+
;;;;                                (S0 where the branch is taken, else S1),
;;;;                                +scfg-switch+ (its cases, next), +scfg-exit+
;;;;                                (the program ends there), +scfg-end+
;;;;                                (control runs off the program's end).
;;;;                                Blocks are given in order 0 .. NB - 1
;;;;   (scfg-case g b target)       a case of switch block B, given right after
;;;;                                it; a target given twice is one case
;;;;   (scfg-structure g)           1 when G is structured, else 0 and
;;;;                                SCFG-WHY says why
;;;;
;;;; The tokens (SCFG-NTOKENS of them; kind, a and b in SCFG-TOK-KIND,
;;;; SCFG-TOK-A and SCFG-TOK-B), in the order an emitter writes them:
;;;;
;;;;   +sct-body+         block a's code
;;;;   +sct-returned+     the body before ended the program (+scfg-exit+)
;;;;   +sct-open-block+   scope a opens; it runs once
;;;;   +sct-open-loop+    scope a opens; it repeats from here
;;;;   +sct-close+        scope a ends: running off its end leaves it
;;;;   +sct-if+           on the condition of the branch that ends the body
;;;;                      before: its taken successor first
;;;;   +sct-else+ +sct-endif+
;;;;   +sct-break+        a: the innermost scope, left; b: the scope + 1 to
;;;;                      store as the pending exit first, 0 for none
;;;;   +sct-continue+     a: the innermost scope, a loop, repeated
;;;;   +sct-end+          control runs off the program's end (+scfg-end+)
;;;;   +sct-switch+       on the case the switch that ends the body before
;;;;                      takes: a cases
;;;;   +sct-case+         a: the case's index, b: its target block
;;;;   +sct-default+      a: the cases; a value of no case comes here
;;;;   +sct-endswitch+
;;;;
;;;; A scope (SCFG-NSCOPES of them): SCFG-SC-LOOP (1 a loop scope),
;;;; SCFG-SC-PARENT (the enclosing scope + 1, 0 for none), and where a pending
;;;; exit may reach its merge: SCFG-SC-CHECK (test it there), SCFG-SC-ARRIVE
;;;; (one there goes to the parent scope), SCFG-SC-BEYOND (one goes further
;;;; out). SCFG-USES-FLAG is 1 when some break stores a pending exit.
;;;;
;;;; Why a graph is not structured (SCFG-WHY): +scfg-why-input+ a successor
;;;; that is no block, a switch with no case, or more blocks or cases than
;;;; the build bounds; +scfg-why-irreducible+ an edge back to a block that
;;;; does not dominate its source; +scfg-why-room+ the tokens, the scopes or
;;;; the nesting past their bounds; +scfg-why-place+ a branch that no scope
;;;; reaches. A translator takes its fallback then.
;;;;
;;;; The bounds are the build's: +SCFG-BLOCKS+ blocks, +SCFG-CASES+ switch
;;;; targets in all, +SCFG-NESTING+ placements deep.

(in-package :isel)

(defconstant +scfg-blocks+ 2048)
(defconstant +scfg-cases+ 256)
(defconstant +scfg-nesting+ 1024)
(defconstant +scfg-none+ #xFFFFFFFF)

;; how a block ends
(defconstant +scfg-fall+ 0)
(defconstant +scfg-goto+ 1)
(defconstant +scfg-cond+ 2)
(defconstant +scfg-switch+ 3)
(defconstant +scfg-exit+ 4)
(defconstant +scfg-end+ 5)

;; the tokens
(defconstant +sct-body+ 0)
(defconstant +sct-returned+ 1)
(defconstant +sct-open-block+ 2)
(defconstant +sct-open-loop+ 3)
(defconstant +sct-close+ 4)
(defconstant +sct-if+ 5)
(defconstant +sct-else+ 6)
(defconstant +sct-endif+ 7)
(defconstant +sct-break+ 8)
(defconstant +sct-continue+ 9)
(defconstant +sct-end+ 10)
(defconstant +sct-switch+ 11)
(defconstant +sct-case+ 12)
(defconstant +sct-default+ 13)
(defconstant +sct-endswitch+ 14)

;; why not
(defconstant +scfg-why-input+ 1)
(defconstant +scfg-why-irreducible+ 2)
(defconstant +scfg-why-room+ 3)
(defconstant +scfg-why-place+ 4)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(make-scfg scfg scfg-begin scfg-block scfg-case scfg-structure scfg-why scfg-nb
            scfg-ntokens scfg-tok-kind scfg-tok-a scfg-tok-b scfg-nscopes scfg-sc-loop scfg-sc-parent
            scfg-sc-check scfg-sc-arrive scfg-sc-beyond scfg-uses-flag scfg-term
            +scfg-blocks+ +scfg-cases+ +scfg-none+
            +scfg-fall+ +scfg-goto+ +scfg-cond+ +scfg-switch+ +scfg-exit+ +scfg-end+
            +sct-body+ +sct-returned+ +sct-open-block+ +sct-open-loop+ +sct-close+ +sct-if+ +sct-else+
            +sct-endif+ +sct-break+ +sct-continue+ +sct-end+ +sct-switch+ +sct-case+ +sct-default+
            +sct-endswitch+)))

(defmacro define-scfg ()
  "the graph's struct, its arrays sized by the build's bounds"
  (let* ((nb +scfg-blocks+) (cases +scfg-cases+)
         ;; a block's body and branches take 6 tokens at most, its scopes' opening and closing 4; a switch
         ;; 4 and 2 a case
         (tokens (+ (* 10 nb) 8 (* 6 cases)))
         (scopes (+ (* 2 nb) 2)))
    (flet ((u32s (n) `(make-array ,n :element-type '(unsigned-byte 32) :initial-element 0))
           (u8s (n) `(make-array ,n :element-type '(unsigned-byte 8) :initial-element 0))
           (t32 (n) `(simple-array (unsigned-byte 32) (,n)))
           (t8 (n) `(simple-array (unsigned-byte 8) (,n))))
      `(defstruct (scfg (:conc-name scfg-))
         (nb 0 :type u32)
         ;; the graph: each block's end, its two successors, a switch's targets (sw-first by block, nb + 1)
         (term ,(u8s nb) :type ,(t8 nb))
         (succ ,(u32s (* 2 nb)) :type ,(t32 (* 2 nb)))
         (sw-first ,(u32s (+ nb 1)) :type ,(t32 (+ nb 1)))
         (sw-target ,(u32s cases) :type ,(t32 cases))
         (nsw 0 :type u32)
         ;; the analysis
         (rpo ,(u32s nb) :type ,(t32 nb))
         (order ,(u32s nb) :type ,(t32 nb))
         (idom ,(u32s nb) :type ,(t32 nb))
         (fwd-in ,(u32s nb) :type ,(t32 nb))
         (loop-of ,(u32s nb) :type ,(t32 nb))
         (loop-parent ,(u32s nb) :type ,(t32 nb))
         (place ,(u32s nb) :type ,(t32 nb))
         (kid-start ,(u32s nb) :type ,(t32 nb))
         (kid-count ,(u32s nb) :type ,(t32 nb))
         (kids ,(u32s nb) :type ,(t32 nb))
         (pred-start ,(u32s (+ nb 1)) :type ,(t32 (+ nb 1)))
         (preds ,(u32s (+ (* 2 nb) cases)) :type ,(t32 (+ (* 2 nb) cases)))
         (work ,(u32s (* 2 nb)) :type ,(t32 (* 2 nb)))
         (mark ,(u32s nb) :type ,(t32 nb))
         (header ,(u8s nb) :type ,(t8 nb))
         (by-branch ,(u8s nb) :type ,(t8 nb))
         (outside ,(u8s nb) :type ,(t8 nb))
         ;; the scopes open where the placement is: the scope, and the block it ends before or the loop's header
         (ctx-scope ,(u32s scopes) :type ,(t32 scopes))
         (ctx-block ,(u32s scopes) :type ,(t32 scopes))
         (nctx 0 :type u32)
         (emitted 0 :type u32)
         (depth 0 :type u32)
         (why 0 :type u8)
         ;; the output
         (ntokens 0 :type u32)
         (tok-kind ,(u8s tokens) :type ,(t8 tokens))
         (tok-a ,(u32s tokens) :type ,(t32 tokens))
         (tok-b ,(u32s tokens) :type ,(t32 tokens))
         (nscopes 0 :type u32)
         (sc-loop ,(u8s scopes) :type ,(t8 scopes))
         (sc-check ,(u8s scopes) :type ,(t8 scopes))
         (sc-arrive ,(u8s scopes) :type ,(t8 scopes))
         (sc-beyond ,(u8s scopes) :type ,(t8 scopes))
         (sc-tail ,(u8s scopes) :type ,(t8 scopes))
         (sc-parent ,(u32s scopes) :type ,(t32 scopes))
         (uses-flag 0 :type u1)))))

(define-scfg)

(defmacro scfg-token-cap () (+ (* 10 +scfg-blocks+) 8 (* 6 +scfg-cases+)))
(defmacro scfg-scope-cap () (+ (* 2 +scfg-blocks+) 2))

;;; ---- the graph ----------------------------------------------------------------------------------

(defun scfg-fail (g why)
  "G is not structured, WHY the first reason kept"
  (declare (type scfg g) (type u8 why))
  (when (= (scfg-why g) 0) (setf (scfg-why g) why))
  nil)

(defun scfg-begin (g nb)
  "a graph of NB blocks, none given yet"
  (declare (type scfg g) (type u32 nb))
  (setf (scfg-why g) 0 (scfg-nsw g) 0 (scfg-ntokens g) 0 (scfg-nscopes g) 0 (scfg-uses-flag g) 0
        (scfg-nctx g) 0 (scfg-emitted g) 0 (scfg-depth g) 0)
  (if (or (= nb 0) (> nb +scfg-blocks+))
      (progn (setf (scfg-nb g) 0) (scfg-fail g +scfg-why-input+))
      (progn (setf (scfg-nb g) nb (aref (scfg-sw-first g) 0) 0)
             (dotimes (b nb)
               (setf (aref (scfg-term g) b) +scfg-end+
                     (aref (scfg-succ g) (* 2 b)) +scfg-none+ (aref (scfg-succ g) (+ (* 2 b) 1)) +scfg-none+
                     (aref (scfg-sw-first g) (+ b 1)) 0))
             nil)))

(defun scfg-block (g b term s0 s1)
  "block B ends as TERM, to S0 and S1 (see the header)"
  (declare (type scfg g) (type u32 b s0 s1) (type u8 term))
  (cond ((or (>= b (scfg-nb g)) (> term +scfg-end+)) (scfg-fail g +scfg-why-input+))
        (t (setf (aref (scfg-term g) b) term
                 (aref (scfg-succ g) (* 2 b)) (if (or (= term +scfg-fall+) (= term +scfg-goto+) (= term +scfg-cond+))
                                                  s0 +scfg-none+)
                 (aref (scfg-succ g) (+ (* 2 b) 1)) (if (= term +scfg-cond+) s1 +scfg-none+)
                 (aref (scfg-sw-first g) (+ b 1)) (scfg-nsw g))
           (when (and (or (= term +scfg-fall+) (= term +scfg-goto+) (= term +scfg-cond+)) (>= s0 (scfg-nb g)))
             (scfg-fail g +scfg-why-input+))
           (when (and (= term +scfg-cond+) (>= s1 (scfg-nb g))) (scfg-fail g +scfg-why-input+))
           nil)))

(defun scfg-case (g b target)
  "a case of switch block B, given right after B: TARGET"
  (declare (type scfg g) (type u32 b target))
  (cond ((or (>= b (scfg-nb g)) (/= (aref (scfg-term g) b) +scfg-switch+) (>= target (scfg-nb g))
             (/= (aref (scfg-sw-first g) (+ b 1)) (scfg-nsw g)))
         (scfg-fail g +scfg-why-input+))
        (t (let ((seen 0))
             (declare (type u1 seen))
             (loop for j from (aref (scfg-sw-first g) b) below (scfg-nsw g)
                   do (when (= (aref (scfg-sw-target g) j) target) (setq seen 1)))
             (when (= seen 0)
               (if (>= (scfg-nsw g) +scfg-cases+)
                   (scfg-fail g +scfg-why-input+)
                   (progn (setf (aref (scfg-sw-target g) (scfg-nsw g)) target)
                          (setf (scfg-nsw g) (+ (scfg-nsw g) 1)))))
             (setf (aref (scfg-sw-first g) (+ b 1)) (scfg-nsw g))
             nil))))

(defun scfg-nsucc (g b)
  "how many successors block B has"
  (declare (type scfg g) (type u32 b))
  (let ((tm (aref (scfg-term g) b)))
    (cond ((or (= tm +scfg-fall+) (= tm +scfg-goto+)) 1)
          ((= tm +scfg-cond+) 2)
          ((= tm +scfg-switch+) (- (aref (scfg-sw-first g) (+ b 1)) (aref (scfg-sw-first g) b)))
          (t 0))))

(defun scfg-succ-at (g b k)
  "block B's successor K"
  (declare (type scfg g) (type u32 b k))
  (if (= (aref (scfg-term g) b) +scfg-switch+)
      (aref (scfg-sw-target g) (+ (aref (scfg-sw-first g) b) k))
      (aref (scfg-succ g) (+ (* 2 b) k))))

(defun scfg-dominates (g a b)
  "does block A dominate block B?"
  (declare (type scfg g) (type u32 a b))
  (let ((x b))
    (declare (type u32 x))
    (loop while (and (/= x a) (/= x 0)) do (setq x (aref (scfg-idom g) x)))
    (if (= x a) 1 0)))

(defun scfg-in-loop (g v header)
  "is block V in the loop of HEADER?"
  (declare (type scfg g) (type u32 v header))
  (let ((h (aref (scfg-loop-of g) v)) (in 0))
    (declare (type u32 h) (type u1 in))
    (loop while (and (/= h +scfg-none+) (= in 0))
          do (if (= h header) (setq in 1) (setq h (aref (scfg-loop-parent g) h))))
    in))

;;; ---- the tokens ---------------------------------------------------------------------------------

(defun scfg-token (g kind a b)
  (declare (type scfg g) (type u8 kind) (type u32 a b))
  (let ((n (scfg-ntokens g)))
    (if (>= n (scfg-token-cap))
        (scfg-fail g +scfg-why-room+)
        (progn (setf (aref (scfg-tok-kind g) n) kind (aref (scfg-tok-a g) n) a (aref (scfg-tok-b g) n) b
                     (scfg-ntokens g) (+ n 1))
               nil))))

(defun scfg-open-scope (g loop block)
  "a scope opens: a loop at header BLOCK (LOOP 1), or a block scope that ends before BLOCK"
  (declare (type scfg g) (type u1 loop) (type u32 block))
  (let ((s (scfg-nscopes g)) (c (scfg-nctx g)))
    (if (or (>= s (scfg-scope-cap)) (>= c (scfg-scope-cap)))
        (scfg-fail g +scfg-why-room+)
        (progn (setf (aref (scfg-sc-loop g) s) loop (aref (scfg-sc-check g) s) 0 (aref (scfg-sc-arrive g) s) 0
                     (aref (scfg-sc-beyond g) s) 0 (aref (scfg-sc-tail g) s) 0
                     (aref (scfg-sc-parent g) s) (if (> c 0) (+ (aref (scfg-ctx-scope g) (- c 1)) 1) 0)
                     (aref (scfg-ctx-scope g) c) s (aref (scfg-ctx-block g) c) block
                     (scfg-nscopes g) (+ s 1) (scfg-nctx g) (+ c 1))
               (scfg-token g (if (= loop 1) +sct-open-loop+ +sct-open-block+) s 0)))))

(defun scfg-close-scope (g)
  (declare (type scfg g))
  (if (= (scfg-nctx g) 0)
      (scfg-fail g +scfg-why-place+)
      (progn (setf (scfg-nctx g) (- (scfg-nctx g) 1))
             (scfg-token g +sct-close+ (aref (scfg-ctx-scope g) (scfg-nctx g)) 0))))

(defun scfg-branch-to (g x tb)
  "control goes from block X to block TB: a continue of TB's loop, a break
   to the scope TB follows, or TB's code here"
  (declare (type scfg g) (type u32 x tb))
  (let ((backward (if (<= (aref (scfg-rpo g) tb) (aref (scfg-rpo g) x)) 1 0)))
    (declare (type u1 backward))
    (if (or (= backward 1) (= (aref (scfg-by-branch g) tb) 1))
        (let ((found 0) (k (scfg-nctx g)))
          (declare (type u1 found) (type u32 k))
          (loop while (and (> k 0) (= found 0))
                do (setq k (- k 1))
                   (when (and (= (aref (scfg-ctx-block g) k) tb)
                              (= (aref (scfg-sc-loop g) (aref (scfg-ctx-scope g) k)) backward))
                     (setq found 1)
                     (scfg-token g +sct-break+ (aref (scfg-ctx-scope g) k)
                                 (aref (scfg-ctx-scope g) (- (scfg-nctx g) 1)))))
          ;; no scope to reach it by: the graph is not what the placement takes
          (when (= found 0) (scfg-fail g +scfg-why-place+))
          nil)
        (scfg-place-tree g tb))))

(defun scfg-place-tree (g x)
  "block X's code and the code of the blocks placed under it, in the scopes
   they need (Ramsey's doTree)"
  (declare (type scfg g) (type u32 x))
  (let ((first (aref (scfg-kid-start g) x)) (count (aref (scfg-kid-count g) x)))
    (declare (type u32 first count))
    (setf (scfg-depth g) (+ (scfg-depth g) 1))
    (when (> (scfg-depth g) +scfg-nesting+) (scfg-fail g +scfg-why-room+))
    (when (= (scfg-why g) 0)
      ;; the children reached by a branch, in decreasing reverse postorder: the last one's scope is innermost
      (when (= (aref (scfg-header g) x) 1)
        (dotimes (k count)
          (when (= (aref (scfg-outside g) (aref (scfg-kids g) (+ first k))) 1)
            (scfg-open-scope g 0 (aref (scfg-kids g) (+ first k)))))
        (scfg-open-scope g 1 x))
      (dotimes (k count)
        (let ((y (aref (scfg-kids g) (+ first k))))
          (when (and (= (aref (scfg-by-branch g) y) 1) (= (aref (scfg-outside g) y) 0))
            (scfg-open-scope g 0 y))))
      (when (= (scfg-why g) 0)
        (scfg-token g +sct-body+ x 0)
        (setf (scfg-emitted g) (+ (scfg-emitted g) 1))
        (let ((tm (aref (scfg-term g) x)))
          (cond ((or (= tm +scfg-fall+) (= tm +scfg-goto+))
                 (scfg-branch-to g x (aref (scfg-succ g) (* 2 x))))
                ((= tm +scfg-cond+)
                 (scfg-token g +sct-if+ 0 0)
                 (scfg-branch-to g x (aref (scfg-succ g) (* 2 x)))
                 (scfg-token g +sct-else+ 0 0)
                 (scfg-branch-to g x (aref (scfg-succ g) (+ (* 2 x) 1)))
                 (scfg-token g +sct-endif+ 0 0))
                ((= tm +scfg-switch+)
                 ;; a case for each target, and a value of no case ends the program
                 (let ((n (scfg-nsucc g x)))
                   (scfg-token g +sct-switch+ n 0)
                   (dotimes (k n)
                     (scfg-token g +sct-case+ k (scfg-succ-at g x k))
                     (scfg-branch-to g x (scfg-succ-at g x k)))
                   (scfg-token g +sct-default+ n 0)
                   (scfg-token g +sct-end+ 0 0)
                   (scfg-token g +sct-endswitch+ 0 0)))
                ((= tm +scfg-exit+) (scfg-token g +sct-returned+ 0 0))
                (t (scfg-token g +sct-end+ 0 0))))
        (let ((k count))
          (declare (type u32 k))
          (loop while (and (> k 0) (= (scfg-why g) 0))
                do (setq k (- k 1))
                   (let ((y (aref (scfg-kids g) (+ first k))))
                     (when (and (= (aref (scfg-by-branch g) y) 1) (= (aref (scfg-outside g) y) 0))
                       (scfg-close-scope g)
                       (scfg-place-tree g y)))))
        (when (= (aref (scfg-header g) x) 1)
          (scfg-close-scope g)
          (let ((k count))
            (declare (type u32 k))
            (loop while (and (> k 0) (= (scfg-why g) 0))
                  do (setq k (- k 1))
                     (let ((y (aref (scfg-kids g) (+ first k))))
                       (when (= (aref (scfg-outside g) y) 1)
                         (scfg-close-scope g)
                         (scfg-place-tree g y))))))))
    (setf (scfg-depth g) (- (scfg-depth g) 1))
    nil))

;;; ---- the analysis -------------------------------------------------------------------------------

(defun scfg-number (g)
  "reverse postorder from the entry, by a depth-first walk with its own
   stack -> the blocks reached"
  (declare (type scfg g))
  (let ((nb (scfg-nb g)) (sp 1) (post 0))
    (declare (type u32 nb sp post))
    (dotimes (b nb) (setf (aref (scfg-rpo g) b) +scfg-none+ (aref (scfg-mark g) b) 0))
    ;; work holds (block, successors taken) pairs
    (setf (aref (scfg-work g) 0) 0 (aref (scfg-work g) 1) 0 (aref (scfg-mark g) 0) 1)
    (loop while (> sp 0)
          do (let* ((at (* 2 (- sp 1))) (b (aref (scfg-work g) at)) (k (aref (scfg-work g) (+ at 1))))
               (declare (type u32 at b k))
               (setf (aref (scfg-work g) (+ at 1)) (+ k 1))
               (if (< k (scfg-nsucc g b))
                   (let ((s (scfg-succ-at g b k)))
                     (when (= (aref (scfg-mark g) s) 0)
                       (setf (aref (scfg-mark g) s) 1
                             (aref (scfg-work g) (* 2 sp)) s (aref (scfg-work g) (+ (* 2 sp) 1)) 0)
                       (setq sp (+ sp 1))))
                   (progn (setf (aref (scfg-order g) post) b)
                          (setq post (+ post 1) sp (- sp 1))))))
    (dotimes (k (floor post 2))
      (let ((tmp (aref (scfg-order g) k)))
        (setf (aref (scfg-order g) k) (aref (scfg-order g) (- post 1 k))
              (aref (scfg-order g) (- post 1 k)) tmp)))
    (dotimes (k post) (setf (aref (scfg-rpo g) (aref (scfg-order g) k)) k))
    post))

(defun scfg-dominators (g reached)
  "the immediate dominators of the blocks reached ([CHK01])"
  (declare (type scfg g) (type u32 reached))
  (let ((changed 1))
    (declare (type u1 changed))
    (dotimes (b (scfg-nb g)) (setf (aref (scfg-idom g) b) +scfg-none+))
    (setf (aref (scfg-idom g) 0) 0)
    (loop while (= changed 1)
          do (setq changed 0)
             (loop for k from 1 below reached
                   do (let ((b (aref (scfg-order g) k)) (best +scfg-none+))
                        (declare (type u32 b best))
                        (loop for p from (aref (scfg-pred-start g) b) below (aref (scfg-pred-start g) (+ b 1))
                              do (let ((a (aref (scfg-preds g) p)))
                                   (declare (type u32 a))
                                   (unless (= (aref (scfg-idom g) a) +scfg-none+)
                                     (if (= best +scfg-none+)
                                         (setq best a)
                                         (let ((x a) (y best))
                                           (declare (type u32 x y))
                                           (loop while (/= x y)
                                                 do (loop while (> (aref (scfg-rpo g) x) (aref (scfg-rpo g) y))
                                                          do (setq x (aref (scfg-idom g) x)))
                                                    (loop while (> (aref (scfg-rpo g) y) (aref (scfg-rpo g) x))
                                                          do (setq y (aref (scfg-idom g) y))))
                                           (setq best x))))))
                        (unless (= best (aref (scfg-idom g) b))
                          (setf (aref (scfg-idom g) b) best)
                          (setq changed 1)))))
    nil))

(defun scfg-resolve-breaks (g)
  "each break to a scope further out than the innermost: the pending exit
   it stores, and the scopes that test it"
  (declare (type scfg g))
  (let ((n (scfg-ntokens g)))
    (declare (type u32 n))
    (dotimes (k n)
      (when (= (aref (scfg-tok-kind g) k) +sct-close+)
        (let* ((s (aref (scfg-tok-a g) k)) (parent (aref (scfg-sc-parent g) s)))
          (setf (aref (scfg-sc-tail g) s)
                (if (and (> parent 0) (< (+ k 1) n) (= (aref (scfg-tok-kind g) (+ k 1)) +sct-close+)
                         (= (aref (scfg-tok-a g) (+ k 1)) (- parent 1)))
                    1 0)))))
    (dotimes (k n)
      (when (= (aref (scfg-tok-kind g) k) +sct-break+)
        (let ((target (aref (scfg-tok-a g) k)) (from (aref (scfg-tok-b g) k)))
          (declare (type u32 target from))
          (setf (aref (scfg-tok-a g) k) from (aref (scfg-tok-b g) k) 0)
          (cond ((= target from)
                 (when (= (aref (scfg-sc-loop g) target) 1) (setf (aref (scfg-tok-kind g) k) +sct-continue+)))
                (t
                 ;; leaving the innermost scope runs off the end of each scope out to a block target: a plain break
                 (let ((x from) (plain 0))
                   (declare (type u32 x) (type u1 plain))
                   (when (= (aref (scfg-sc-loop g) target) 0)
                     (loop while (and (/= x target) (= (aref (scfg-sc-tail g) x) 1))
                           do (setq x (- (aref (scfg-sc-parent g) x) 1)))
                     (when (= x target) (setq plain 1)))
                   (when (= plain 0)
                     (setf (aref (scfg-tok-b g) k) (+ target 1) (scfg-uses-flag g) 1)
                     (setq x from)
                     (loop while (/= x target)
                           do (setf (aref (scfg-sc-check g) x) 1)
                              (if (= (- (aref (scfg-sc-parent g) x) 1) target)
                                  (setf (aref (scfg-sc-arrive g) x) 1)
                                  (setf (aref (scfg-sc-beyond g) x) 1))
                              (setq x (- (aref (scfg-sc-parent g) x) 1))))))))))
    nil))

(defun scfg-structure (g)
  "the placement of G's blocks (see the header) -> 1, or 0 with SCFG-WHY"
  (declare (type scfg g))
  (when (= (scfg-why g) 0)
    (let* ((nb (scfg-nb g)) (reached (scfg-number g)) (i 0))
      (declare (type u32 nb reached i))
      ;; the predecessors among the blocks reached
      (dotimes (b (+ nb 1)) (setf (aref (scfg-pred-start g) b) 0))
      (dotimes (b nb)
        (setf (aref (scfg-fwd-in g) b) 0 (aref (scfg-header g) b) 0 (aref (scfg-by-branch g) b) 0
              (aref (scfg-outside g) b) 0 (aref (scfg-kid-count g) b) 0 (aref (scfg-place g) b) +scfg-none+))
      (dotimes (k reached)
        (let ((x (aref (scfg-order g) k)))
          (dotimes (s (scfg-nsucc g x))
            (let ((tb (scfg-succ-at g x s)))
              (setf (aref (scfg-pred-start g) tb) (+ (aref (scfg-pred-start g) tb) 1))))))
      (dotimes (b (+ nb 1))
        (let ((count (if (< b nb) (aref (scfg-pred-start g) b) 0)))
          (setf (aref (scfg-pred-start g) b) i)
          (setq i (+ i count))))
      (dotimes (b nb) (setf (aref (scfg-mark g) b) 0))
      (dotimes (k reached)
        (let ((x (aref (scfg-order g) k)))
          (dotimes (s (scfg-nsucc g x))
            (let ((tb (scfg-succ-at g x s)))
              (setf (aref (scfg-preds g) (+ (aref (scfg-pred-start g) tb) (aref (scfg-mark g) tb))) x
                    (aref (scfg-mark g) tb) (+ (aref (scfg-mark g) tb) 1))))))
      (scfg-dominators g reached)
      ;; every edge back in reverse postorder goes to a block that dominates its source (a reducible graph): a loop
      (dotimes (k reached)
        (let ((x (aref (scfg-order g) k)))
          (loop for p from (aref (scfg-pred-start g) x) below (aref (scfg-pred-start g) (+ x 1))
                do (let ((a (aref (scfg-preds g) p)))
                     (cond ((> (aref (scfg-rpo g) x) (aref (scfg-rpo g) a))
                            (setf (aref (scfg-fwd-in g) x) (+ (aref (scfg-fwd-in g) x) 1)))
                           ((= (scfg-dominates g x a) 0) (scfg-fail g +scfg-why-irreducible+))
                           (t (setf (aref (scfg-header g) x) 1)))))))
      (when (= (scfg-why g) 0)
        ;; the natural loops, outer headers first (a header dominates the loops inside its own): each block's
        ;; innermost
        (dotimes (b nb) (setf (aref (scfg-loop-of g) b) +scfg-none+ (aref (scfg-loop-parent g) b) +scfg-none+
                              (aref (scfg-mark g) b) 0))
        (dotimes (k reached)
          (let ((h (aref (scfg-order g) k)) (sp 0))
            (declare (type u32 h sp))
            (when (= (aref (scfg-header g) h) 1)
              (setf (aref (scfg-loop-parent g) h) (aref (scfg-loop-of g) h)
                    (aref (scfg-loop-of g) h) h
                    (aref (scfg-mark g) h) (+ h 1))
              (loop for p from (aref (scfg-pred-start g) h) below (aref (scfg-pred-start g) (+ h 1))
                    do (let ((a (aref (scfg-preds g) p)))
                         (when (and (>= (aref (scfg-rpo g) a) (aref (scfg-rpo g) h))
                                    (/= (aref (scfg-mark g) a) (+ h 1)))
                           (setf (aref (scfg-mark g) a) (+ h 1) (aref (scfg-work g) sp) a)
                           (setq sp (+ sp 1)))))
              (loop while (> sp 0)
                    do (setq sp (- sp 1))
                       (let ((x (aref (scfg-work g) sp)))
                         (setf (aref (scfg-loop-of g) x) h)
                         (loop for p from (aref (scfg-pred-start g) x) below (aref (scfg-pred-start g) (+ x 1))
                               do (let ((a (aref (scfg-preds g) p)))
                                    (when (/= (aref (scfg-mark g) a) (+ h 1))
                                      (setf (aref (scfg-mark g) a) (+ h 1) (aref (scfg-work g) sp) a)
                                      (setq sp (+ sp 1))))))))))
        ;; where each block goes: under its immediate dominator, or under the header of the outermost loop that
        ;; holds the dominator but not the block (then outside that loop's scope). A block that is not the one
        ;; successor of the block it goes under is reached by a branch
        (loop for k from 1 below reached
              do (let* ((v (aref (scfg-order g) k)) (d (aref (scfg-idom g) v)) (lift +scfg-none+)
                        (h (aref (scfg-loop-of g) d)))
                   (declare (type u32 v d lift h))
                   (loop while (/= h +scfg-none+)
                         do (when (= (scfg-in-loop g v h) 0) (setq lift h))
                            (setq h (aref (scfg-loop-parent g) h)))
                   (let ((p (if (/= lift +scfg-none+) lift d)))
                     (setf (aref (scfg-place g) v) p
                           (aref (scfg-outside g) v) (if (/= lift +scfg-none+) 1 0)
                           (aref (scfg-by-branch g) v) (if (or (/= lift +scfg-none+) (>= (aref (scfg-fwd-in g) v) 2))
                                                           1 0)
                           (aref (scfg-kid-count g) p) (+ (aref (scfg-kid-count g) p) 1)))))
        (setq i 0)
        (dotimes (b nb)
          (setf (aref (scfg-kid-start g) b) i)
          (setq i (+ i (aref (scfg-kid-count g) b)))
          (setf (aref (scfg-kid-count g) b) 0))
        (let ((k reached))
          (declare (type u32 k))
          (loop while (> k 1)
                do (setq k (- k 1))
                   (let* ((v (aref (scfg-order g) k)) (p (aref (scfg-place g) v)))
                     (setf (aref (scfg-kids g) (+ (aref (scfg-kid-start g) p) (aref (scfg-kid-count g) p))) v
                           (aref (scfg-kid-count g) p) (+ (aref (scfg-kid-count g) p) 1)))))
        (scfg-place-tree g 0)
        (when (and (= (scfg-why g) 0) (or (/= (scfg-emitted g) reached) (/= (scfg-nctx g) 0)))
          (scfg-fail g +scfg-why-place+))
        (when (= (scfg-why g) 0) (scfg-resolve-breaks g)))))
  (if (= (scfg-why g) 0) 1 0))
