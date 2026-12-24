;;;; irreg.lisp - the shared IR: objects in virtual registers, and the registers they are given
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A front end names each object that can live in a register with a virtual register V (a number below
;;;; +SYMS-CAP+ that it chooses) and says, as it walks a function in the order its code will run: where V
;;;; starts to live and each use, with the loop depth; each loop and label; each call. IR-RA-ALLOCATE then
;;;; gives the object registers: this file knows no language and no syntax tree. Which objects may have a
;;;; register at all (no address taken, not volatile, a width that fits +REG-WIDTH+) is the front end's to say.
;;;;
;;;; Each node of a function gets a position in the order of the text. An object is live from its declaration
;;;; to its last use; a use inside a loop that the declaration is outside of keeps it live to the end of that
;;;; loop. A use counts 8 times more for each loop around it. A call inside the live range costs a store and a
;;;; load, with the same weight, since the callee has the same registers and the caller keeps what is live. The
;;;; objects with the largest gain get registers first; two objects share a register when their live ranges do
;;;; not meet. An object with no gain, or with no register left, has none.
;;;;
;;;; Each register's live ranges are a segment of one pool (RI), moved to the pool's end when it grows, as
;;;; lower.c's realloc; the candidates are ranked by a heap sort (lower.c's qsort: the order is total, so any
;;;; sort gives it).
;;;;
;;;; The registers are those of the convention (ir.lisp): +R-OBJ+ to +R-OBJ-END+, of which those from +R-CS+
;;;; up are the callee's to save. cbc has one register class; a target with more (address and data) needs a
;;;; class for each virtual register and a pass for each class.

(in-package :xcc)

(defconstant +pre-cap+ (+ +calls-cap+ 1))
(defconstant +ri-cap+ (cap "ranges" 4194304) "the live ranges of a function's object registers, with room to grow")
(defconstant +fregs-cap+ (+ +funcs-cap+ 2))
(defconstant +kfirst-cap+ (* (+ +funcs-cap+ 1) (+ +nobj+ 1)))
(defconstant +cs-slot+ (- +r-cs+ +r-obj+) "the first callee-saved register's place among the object registers")

(defstore ra *ra*
  ;; a virtual register's register (0 none, 1 a candidate), live range and weight
  (reg +syms-cap+ (unsigned-byte 8)) (decl +syms-cap+) (hi +syms-cap+) (weight +syms-cap+ (unsigned-byte 64))
  ;; the candidates of the function, each call's position and weight, the labels seen so far
  (n) (sym +syms-cap+) (ncall) (cpos +calls-cap+) (cw +calls-cap+ (unsigned-byte 64)) (counter)
  (nlab) (lname +gotos-cap+) (lpos +gotos-cap+)
  ;; the labels a later goto goes back to: the rest of the block after one is a loop's body
  (nloop) (loopname +gotos-cap+)
  ;; the calls' costs, summed up to each; the candidates' ranks
  (pre +pre-cap+ (unsigned-byte 64)) (rgain +syms-cap+ (unsigned-byte 64)) (rat +syms-cap+)
  ;; RI: each object register's live ranges, disjoint, in the order of their starts
  (ritop) (ri-start +nobj+) (ri-n +nobj+) (ri-cap +nobj+)
  (ri-lo +ri-cap+) (ri-hi +ri-cap+) (ri-k +ri-cap+)
  ;; the live objects at a call, in the order of regsym
  (klive +nobj+)
  ;; the virtual registers with a register, each function's first, by register
  (nregsym) (regsym +syms-cap+) (fregs +fregs-cap+) (nkept) (kept +syms-cap+) (kfirst +kfirst-cap+))
(defaccess ra *ra*)

(defmacro ir-vreg-reg (v) "V's register, 0 for none" `(ra reg ,v))
(defmacro ir-vreg-bind (v r) "V is in register R (0: none) from here on" `(setf (ra reg ,v) ,r))
(defmacro ir-ra-now () "the last position" `(ra counter))
(defmacro ir-ra-tick () "a new position" `(setf (ra counter) (+ (ra counter) 1)))

(defun ir-ra-program (nsym nfn)
  "a program of NFN functions and NSYM virtual registers starts"
  (declare (type (unsigned-byte 32) nsym nfn))
  (setf (ra nregsym) 0 (ra nkept) 0)
  (dotimes (v nsym) (setf (ra reg v) 0 (ra decl v) 0 (ra hi v) 0 (ra weight v) 0))
  (dotimes (i (+ nfn 2)) (setf (ra fregs i) 0))
  (dotimes (i (* (+ nfn 1) (+ +nobj+ 1))) (setf (ra kfirst i) 0))
  0)

(defun ir-ra-begin ()
  "a function's walk starts"
  (setf (ra n) 0 (ra ncall) 0 (ra counter) 0 (ra nlab) 0 (ra nloop) 0)
  0)

(defun ir-vreg-live (v pos)
  "V, a candidate for a register, lives from the position POS"
  (declare (type (unsigned-byte 32) v pos))
  (if (>= (ra n) +syms-cap+)
      (lw-full)
      (setf (ra sym (ra n)) v (ra n) (+ (ra n) 1)
            (ra decl v) pos (ra hi v) pos (ra weight v) 0
            (ra reg v) 1))              ; a candidate, until the choice
  0)

(defun ir-vreg-param (v)
  "V, a candidate, holds a parameter: it lives from the function's start and its entry counts as a use"
  (declare (type (unsigned-byte 32) v))
  (ir-vreg-live v 0)
  (setf (ra weight v) 1)
  0)

(defun weight (depth)
  (declare (type (unsigned-byte 32) depth))
  (ash 1 (* 3 (min depth 6))))

(defun ir-vreg-use (v pos depth)
  "V is read or written at POS, DEPTH loops deep (nothing for a V that is no candidate)"
  (declare (type (unsigned-byte 32) v pos depth))
  (when (/= (ra reg v) 0)
    (setf (ra hi v) pos (ra weight v) (+ (ra weight v) (weight depth))))
  0)

(defun ir-vreg-init (v depth)
  "the candidate V takes its initial value here, after that value is worked out. A V with no use inside that
   value is not live until here: a call in it keeps nothing of V"
  (declare (type (unsigned-byte 32) v depth))
  (when (= (ra weight v) 0)
    (let ((dpos (+ (ra counter) 1)))
      (declare (type (unsigned-byte 32) dpos))
      (setf (ra counter) dpos (ra decl v) dpos (ra hi v) dpos)))
  (setf (ra weight v) (+ (ra weight v) (weight depth)))
  0)

(defun ir-ra-loop (st)
  "a loop ran from the position ST to here: what is used in it and declared before it is live to its end, for
   the next turn reads it"
  (declare (type (unsigned-byte 32) st))
  (dotimes (i (ra n))
    (let ((v (ra sym i)))
      (declare (type (unsigned-byte 32) v))
      (when (and (>= (ra hi v) st) (< (ra decl v) st))
        (setf (ra hi v) (ra counter)))))
  0)

;;; A jump back to a label is a loop too. First a pass over the function says each label and jump
;;; (IR-RA-SCAN-...), so that IR-RA-LOOP-LABEL-P knows the labels that are loops' heads; then the walk says
;;; them again (IR-RA-LABEL, IR-RA-GOTO).

(defun ir-ra-loop-label-p (name)
  (declare (type (unsigned-byte 32) name))
  (dotimes (i (ra nloop) nil) (when (= (ra loopname i) name) (return-from ir-ra-loop-label-p t))))

(defun ir-ra-scan-label (name)
  (declare (type (unsigned-byte 32) name))
  (when (< (ra nlab) +gotos-cap+)
    (setf (ra lname (ra nlab)) name (ra nlab) (+ (ra nlab) 1)))
  0)

(defun ir-ra-scan-goto (name)
  (declare (type (unsigned-byte 32) name))
  (dotimes (i (ra nlab))
    (when (and (= (ra lname i) name) (not (ir-ra-loop-label-p name)) (< (ra nloop) +gotos-cap+))
      (setf (ra loopname (ra nloop)) name (ra nloop) (+ (ra nloop) 1))))
  0)

(defun ir-ra-scan-end ()
  "the walk starts: it says the labels again"
  (setf (ra nlab) 0)
  0)

(defun ir-ra-label (name pos)
  (declare (type (unsigned-byte 32) name pos))
  (if (>= (ra nlab) +gotos-cap+)
      (lw-full)
      (setf (ra lname (ra nlab)) name (ra lpos (ra nlab)) pos (ra nlab) (+ (ra nlab) 1)))
  0)

(defun ir-ra-goto (name pos)
  "a jump at POS to the label NAME: if it is behind, what is used after the label and declared before it is
   live to the jump"
  (declare (type (unsigned-byte 32) name pos))
  (dotimes (i (ra nlab))
    (when (= (ra lname i) name)
      (dotimes (st (ra n))
        (let ((v (ra sym st)))
          (declare (type (unsigned-byte 32) v))
          (when (and (>= (ra hi v) (ra lpos i)) (< (ra decl v) (ra lpos i)))
            (setf (ra hi v) pos))))))
  0)

(defun ir-ra-call (pos depth)
  "a call at POS, DEPTH loops deep, whose callee has the same registers"
  (declare (type (unsigned-byte 32) pos depth))
  (if (>= (ra ncall) +calls-cap+)
      (lw-full)
      (setf (ra cpos (ra ncall)) pos (ra cw (ra ncall)) (weight depth) (ra ncall) (+ (ra ncall) 1)))
  0)

(defun above-calls (x)
  "the first of the calls' positions that is above X"
  (declare (type (unsigned-byte 32) x))
  (let ((lo 0) (hi (ra ncall)))
    (declare (type (unsigned-byte 32) lo hi))
    (loop while (< lo hi)
          do (let ((mid (+ lo (floor (- hi lo) 2))))
               (declare (type (unsigned-byte 32) mid))
               (if (<= (ra cpos mid) x) (setq lo (+ mid 1)) (setq hi mid))))
    lo))

(defun above-ri (r x)
  "the first of register R's ranges whose start is above X"
  (declare (type (unsigned-byte 32) r x))
  (let ((lo 0) (hi (ra ri-n r)) (b (ra ri-start r)))
    (declare (type (unsigned-byte 32) lo hi b))
    (loop while (< lo hi)
          do (let ((mid (+ lo (floor (- hi lo) 2))))
               (declare (type (unsigned-byte 32) mid))
               (if (<= (ra ri-lo (+ b mid)) x) (setq lo (+ mid 1)) (setq hi mid))))
    lo))

(defun rank-after (i j)
  "is rank I after rank J: the largest gain first, equal gains in the order of declaration"
  (declare (type (unsigned-byte 32) i j))
  (or (< (ra rgain i) (ra rgain j)) (and (= (ra rgain i) (ra rgain j)) (> (ra rat i) (ra rat j)))))

(defun rank-swap (i j)
  (declare (type (unsigned-byte 32) i j))
  (rotatef (ra rgain i) (ra rgain j))
  (rotatef (ra rat i) (ra rat j)))

(defun rank-sift (root n)
  (declare (type (unsigned-byte 32) root n))
  (loop
    (let ((child (+ (* 2 root) 1)))
      (declare (type (unsigned-byte 32) child))
      (when (>= child n) (return))
      (when (and (< (+ child 1) n) (rank-after (+ child 1) child)) (setq child (+ child 1)))
      (unless (rank-after child root) (return))
      (rank-swap root child)
      (setq root child)))
  0)

(defun rank-sort (n)
  (declare (type (unsigned-byte 32) n))
  (when (> n 1)
    (loop for start from (- (floor n 2) 1) downto 0 do (rank-sift start n))
    (loop for end from (- n 1) downto 1 do (rank-swap 0 end) (rank-sift 0 end)))
  0)

(defun ri-insert (r k lo hi e)
  "the range LO..HI of regsym's entry E into register R's ranges, at K"
  (declare (type (unsigned-byte 32) r k lo hi e))
  (let ((n (ra ri-n r)))
    (declare (type (unsigned-byte 32) n))
    (when (= n (ra ri-cap r))
      (let ((cap (max 4 (* 2 n))) (at (ra ritop)) (old (ra ri-start r)))
        (declare (type (unsigned-byte 32) cap at old))
        (when (> (+ at cap) +ri-cap+) (lw-full-k 5) (return-from ri-insert 0))
        (dotimes (i n)
          (setf (ra ri-lo (+ at i)) (ra ri-lo (+ old i)) (ra ri-hi (+ at i)) (ra ri-hi (+ old i))
                (ra ri-k (+ at i)) (ra ri-k (+ old i))))
        (setf (ra ri-start r) at (ra ri-cap r) cap (ra ritop) (+ at cap))))
    (let ((b (ra ri-start r)))
      (declare (type (unsigned-byte 32) b))
      (loop for i from n above k
            do (setf (ra ri-lo (+ b i)) (ra ri-lo (+ b i -1)) (ra ri-hi (+ b i)) (ra ri-hi (+ b i -1))
                     (ra ri-k (+ b i)) (ra ri-k (+ b i -1))))
      (setf (ra ri-lo (+ b k)) lo (ra ri-hi (+ b k)) hi (ra ri-k (+ b k)) e (ra ri-n r) (+ n 1))))
  0)

(defun ir-ra-allocate (fi)
  "the registers of the candidates of the function of index FI, whose walk is done"
  (declare (type (unsigned-byte 32) fi))
  (when (>= (+ fi 2) (+ +funcs-cap+ 2)) (lw-full-k 6) (return-from ir-ra-allocate 0))
  (setf (ra fregs fi) (ra nregsym))
  ;; the gain: the uses, less a store and a load at each call it is live at; the calls' positions rise, so
  ;; the ones in a range are a difference of sums.
  ;; First tier: hot call-spanning locals get the callee-saved registers (0 per-call save/reload cost,
  ;; only 2 words once in function prologue/epilogue!).
  ;; Second tier: remaining locals get caller-saved ones when sweight > call_cost.
  (setf (ra pre 0) 0)
  (dotimes (j (ra ncall)) (setf (ra pre (+ j 1)) (+ (ra pre j) (* 2 (ra cw j)))))
  (dotimes (i (ra n))
    (let* ((s (ra sym i))
           (cost (- (ra pre (above-calls (ra hi s))) (ra pre (above-calls (ra decl s))))))
      (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) cost))
      (setf (ra reg s) 0
            (ra rgain i) (if (and (>= cost 16) (> (ra weight s) 2)) (ra weight s) 0)
            (ra rat i) i)))
  (rank-sort (ra n))
  (setf (ra ritop) 0)
  (dotimes (r +nobj+) (setf (ra ri-n r) 0 (ra ri-cap r) 0 (ra ri-start r) 0))
  ;; Pass A: pack top call-spanning locals into the callee-saved registers
  (dotimes (i (ra n))
    (when (/= (ra rgain i) 0)
      (let ((s (ra sym (ra rat i))) (k 0) (r +cs-slot+) (found 0))
        (declare (type (unsigned-byte 32) s k r found))
        (loop while (and (= found 0) (< r +nobj+))
              do (setq k (above-ri r (ra hi s)))
                 (if (or (= k 0) (< (ra ri-hi (+ (ra ri-start r) k -1)) (ra decl s)))
                     (setq found 1)
                     (setq r (+ r 1))))
        (when (= found 1)
          (when (>= (ra nregsym) +syms-cap+) (lw-full-k 4) (return-from ir-ra-allocate 0))
          (ri-insert r k (ra decl s) (ra hi s) (ra nregsym))
          (setf (ra reg s) (+ r +r-obj+)
                (ra regsym (ra nregsym)) s (ra nregsym) (+ (ra nregsym) 1))))))
  ;; Pass B: pack remaining locals into caller-saved ones (slots 0..163)
  (dotimes (i (ra n))
    (let* ((s (ra sym i))
           (cost (- (ra pre (above-calls (ra hi s))) (ra pre (above-calls (ra decl s))))))
      (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) cost))
      (if (/= (ra reg s) 0)
          (setf (ra rgain i) 0 (ra rat i) i)
          (setf (ra weight s) (if (> (ra weight s) cost) (- (ra weight s) cost) 0)
                (ra rgain i) (ra weight s) (ra rat i) i))))
  (rank-sort (ra n))
  (dotimes (i (ra n))
    (when (/= (ra rgain i) 0)
      (let ((s (ra sym (ra rat i))) (k 0) (r 0) (found 0))
        (declare (type (unsigned-byte 32) s k r found))
        (loop while (and (= found 0) (< r +cs-slot+))
              do (setq k (above-ri r (ra hi s)))
                 (if (or (= k 0) (< (ra ri-hi (+ (ra ri-start r) k -1)) (ra decl s)))
                     (setq found 1)
                     (setq r (+ r 1))))
        (when (= found 1)
          (when (>= (ra nregsym) +syms-cap+) (lw-full-k 4) (return-from ir-ra-allocate 0))
          (ri-insert r k (ra decl s) (ra hi s) (ra nregsym))
          (setf (ra reg s) (+ r +r-obj+)
                (ra regsym (ra nregsym)) s (ra nregsym) (+ (ra nregsym) 1))))))
  ;; the entries by register, for keep
  (let ((kb (* fi (+ +nobj+ 1))))
    (declare (type (unsigned-byte 32) kb))
    (dotimes (r (+ +nobj+ 1))
      (setf (ra kfirst (+ kb r)) (ra nkept))
      (when (< r +nobj+)
        (when (> (+ (ra nkept) (ra ri-n r)) +syms-cap+) (lw-full-k 4) (return-from ir-ra-allocate 0))
        (dotimes (i (ra ri-n r))
          (setf (ra kept (+ (ra nkept) i)) (ra ri-k (+ (ra ri-start r) i))))
        (setf (ra nkept) (+ (ra nkept) (ra ri-n r))))))
  (setf (ra fregs (+ fi 1)) (ra nregsym))
  0)

;;; ---- what a call keeps ----------------------------------------------------------------------------------

(defmacro ir-do-live ((v fi p) &body forms)
  "FORMS for each virtual register V of the function FI that has a register and is live at the position P"
  (let ((k (gensym)) (nlive (gensym)) (r (gensym)) (kb (gensym)) (lo (gensym)) (hi (gensym))
        (first (gensym)) (mid (gensym)) (e (gensym)) (i (gensym)))
    `(let ((,nlive 0))
       (declare (type (unsigned-byte 32) ,nlive))
       (if (<= (- (ra fregs (+ ,fi 1)) (ra fregs ,fi)) +nobj+)
           (loop for ,k from (ra fregs ,fi) below (ra fregs (+ ,fi 1))
                 do (let ((,v (ra regsym ,k)))
                      (declare (type (unsigned-byte 32) ,v))
                      (when (and (< (ra decl ,v) ,p) (<= ,p (ra hi ,v)))
                        ,@forms)))
           ;; more objects than registers: in each register's ranges, the last that starts before P is the one
           ;; that can hold it (they are disjoint); then in the order of regsym, as above
           (let ((,kb (* ,fi (+ +nobj+ 1))))
             (declare (type (unsigned-byte 32) ,kb))
             (dotimes (,r +nobj+)
               (let ((,lo (ra kfirst (+ ,kb ,r))) (,hi (ra kfirst (+ ,kb ,r 1))) (,first (ra kfirst (+ ,kb ,r))))
                 (declare (type (unsigned-byte 32) ,lo ,hi ,first))
                 (loop while (< ,lo ,hi)
                       do (let ((,mid (+ ,lo (floor (- ,hi ,lo) 2))))
                            (declare (type (unsigned-byte 32) ,mid))
                            (if (< (ra decl (ra regsym (ra kept ,mid))) ,p) (setq ,lo (+ ,mid 1)) (setq ,hi ,mid))))
                 (when (and (> ,lo ,first) (<= ,p (ra hi (ra regsym (ra kept (- ,lo 1))))))
                   (let ((,e (ra kept (- ,lo 1))) (,i ,nlive))
                     (declare (type (unsigned-byte 32) ,e ,i))
                     (loop while (and (> ,i 0) (> (ra klive (- ,i 1)) ,e))
                           do (setf (ra klive ,i) (ra klive (- ,i 1))) (setq ,i (- ,i 1)))
                     (setf (ra klive ,i) ,e)
                     (setq ,nlive (+ ,nlive 1))))))
             (dotimes (,k ,nlive)
               (let ((,v (ra regsym (ra klive ,k))))
                 (declare (type (unsigned-byte 32) ,v))
                 ,@forms)))))))

(defun ir-saved-mask (fi)
  "which callee-saved registers the function FI has objects in: bit K for +R-CS+ + K"
  (declare (type (unsigned-byte 32) fi))
  (let ((mask 0))
    (declare (type (unsigned-byte 32) mask))
    (loop for k from (ra fregs fi) below (ra fregs (+ fi 1))
          do (let ((r (ra reg (ra regsym k))))
               (declare (type (unsigned-byte 32) r))
               (when (and (>= r +r-cs+) (< r +r-cs-end+))
                 (setq mask (logior mask (ash 1 (- r +r-cs+)))))))
    mask))
