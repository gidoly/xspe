;;;; optframe.lisp - xcc's optimizer: values kept in the frame that need no place there (opt.lisp runs it)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The lowering puts an object in the frame when it is a struct, or a scalar that the calls in its life make too dear
;;;; for a register (lreg.lisp decides once for the whole object). Most of what is stored there is read back before
;;;; any call. Here the unit is the value: a store to a place and the loads it reaches, joined where a load has several
;;;; stores. The first round has folded addresses into offsets; a value leaves the frame for an object register when
;;;;   - no address of its place is left: an addi of r255 that lands in an object, or at its end, takes all its bytes;
;;;;     r255 read in any other way, setjmp or a big frame ends the pass for the function;
;;;;   - every store to the place has one width, no load a wider one, and no access starts inside another's bytes;
;;;;   - no access to the place is volatile;
;;;;   - no call comes between its stores and its loads, and none of its loads is reached without a store: what an
;;;;     object holds before its first store is one value for all that read it, the frame's.
;;;; A store that no load reads goes. The words stay as many, and a place is named by ir-frame-alloc's AT, which does not
;;;; depend on the registers saved below it: both passes over a function decide alike.

(in-package :xcc)

(defconstant +fval-bytes+ 32768 "the bytes of a frame that is not big")
(defconstant +fval-ends+ (+ +fval-bytes+ 2) "and the places after its last byte that a count or a step needs")
(defconstant +fval-vars+ 4096 "places looked at in a function; the ones after stay in the frame")
(defconstant +fval-stores+ 16384 "stores to one place; a place with more stays in the frame")
(defconstant +fval-nodes+ (+ +opt-blk-cap+ +fval-stores+))
(defconstant +fval-no+ 255 "FVAL ST: the place keeps its values")
(defconstant +fval-call+ 1 "a node's mark: alive over a call")
(defconstant +fval-entry+ 2 "a node's mark: reached from the function's entry without a store")
(defconstant +fval-load+ 4 "a node's mark: a load reads it")

(defstore fval *fval*
  ;; by AT: the size of the largest object that frame-alloc put there; one past the last AT, and past the last byte
  (size +fval-bytes+) (nat) (top)
  ;; by AT: 1 where an address is left, then their count below AT; the objects that such an address takes, as steps
  (addr +fval-ends+) (taken +fval-ends+)
  ;; by AT: 1 + the width of the stores that start there, or +fval-no+; 1 + the widest load's; the place's number + 1
  (st +fval-bytes+ (unsigned-byte 8)) (ld +fval-bytes+ (unsigned-byte 8)) (var +fval-bytes+ (unsigned-byte 16))
  ;; the places: the first access's word + 1; by word the next access's + 1, and its node
  (nvar) (head +fval-vars+) (next +opt-fn-cap+) (node +opt-fn-cap+)
  ;; one place's nodes, the value at each block's entry and then each store's: the webs' parents and marks
  (par +fval-nodes+) (mark +fval-nodes+ (unsigned-byte 8)))
(defaccess fval *fval*)

(defun fval-begin ()
  "a function begins: no object is in the frame"
  (dotimes (i (fval nat)) (setf (fval size i) 0))
  (setf (fval nat) 0 (fval top) 0)
  0)

(defun fval-object (at size)
  "frame-alloc put an object of SIZE bytes at AT"
  (declare (type (unsigned-byte 32) at size))
  (when (= (opt active) 1)
    (when (> (+ at size) (fval top)) (setf (fval top) (+ at size)))
    (when (< at +fval-bytes+)
      (when (> size (fval size at)) (setf (fval size at) size))
      (when (>= at (fval nat)) (setf (fval nat) (+ at 1)))))
  0)

(defun fval-at (off)
  "ir-frame-alloc's AT of the offset OFF from r255 (ir-frame-off)"
  (declare (type (signed-byte 64) off))
  (- off 8 (if (= (lw pass) 2) (* 8 (lw saves (lw fi))) 0)))

(defun fval-access (k)
  "word K's AT + 1 where it loads or stores a place by its offset from r255, else 0. The words that keep registers
   over a call are not such: their slots are theirs alone, or an object's that is in a register"
  (declare (type (unsigned-byte 32) k))
  (let* ((v (lw w (+ (opt fn-start) k))) (op (ldb (byte 8 56) v)) (at 0))
    (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) op) (type (signed-byte 64) at))
    (when (or (/= (logand (opt wflag k) (logior +of-dead+ +of-save+)) 0) (/= (ldb (byte 16 16) v) +r-sp+))
      (return-from fval-access 0))
    (cond ((= op +o-ld+) (setq at (fval-at (opt-s16 (ldb (byte 16 0) v)))))
          ((= op +o-st+) (setq at (fval-at (opt-s16 (ldb (byte 16 32) v)))))
          (t (return-from fval-access 0)))
    (if (< at 0) 0 (ldb (byte 32 0) (+ at 1)))))            ; below: r254's

(defun fval-collect (n)
  "what each place's accesses are, and the addresses left -> 1, or 0 where r255 goes a way not known"
  (declare (type (unsigned-byte 32) n))
  (let ((fs (opt fn-start)) (top (fval top)))
    (declare (type (unsigned-byte 32) fs top))
    (when (or (= top 0) (>= top +fval-bytes+)) (return-from fval-collect 0))
    (dotimes (i top) (setf (fval addr i) 0 (fval taken i) 0 (fval st i) 0 (fval ld i) 0 (fval var i) 0))
    (setf (fval addr top) 0 (fval addr (+ top 1)) 0 (fval taken top) 0)
    (dotimes (k n)
      (when (= (logand (opt wflag k) +of-dead+) 0)
        (let* ((v (lw w (+ fs k))) (op (ldb (byte 8 56) v)) (w (ldb (byte 4 52) v)) (d (ldb (byte 16 32) v))
               (a (ldb (byte 16 16) v)) (b (ldb (byte 16 0) v)) (at1 (fval-access k)))
          (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) op w d a b at1))
          (cond
            ((and (or (= op +o-ld+) (= op +o-st+)) (= a +r-sp+))
             (when (= (if (= op +o-st+) b d) +r-sp+) (return-from fval-collect 0))
             (when (/= at1 0)
               (let ((at (- at1 1)))
                 (declare (type (unsigned-byte 32) at))
                 (when (> (+ at (ash 1 w)) top) (return-from fval-collect 0))
                 (cond ((/= (logand (opt wflag k) +of-vol+) 0) (setf (fval st at) +fval-no+))
                       ((= op +o-ld+) (when (> (+ w 1) (fval ld at)) (setf (fval ld at) (+ w 1))))
                       ((= (fval st at) 0) (setf (fval st at) (+ w 1)))
                       ((/= (fval st at) (+ w 1)) (setf (fval st at) +fval-no+))))))
            ((and (= op +o-addi+) (= a +r-sp+))
             (when (/= d +r-sp+)                          ; else the frame made or given back
               (let ((to (fval-at (opt-s16 b))))
                 (declare (type (signed-byte 64) to))
                 (when (or (< to 0) (> to top)) (return-from fval-collect 0))
                 (setf (fval addr (ldb (byte 32 0) to)) 1))))
            ((or (opt-insn-reads-p op d a b +r-sp+) (opt-insn-writes-p op d +r-sp+))
             (return-from fval-collect 0)))))))
  1)

(defun fval-alone-p (at size)
  "true if no address takes the SIZE bytes at AT, and no other access starts in them or reaches into them"
  (declare (type (unsigned-byte 32) at size))
  (dotimes (i size)
    (when (or (/= (fval taken (+ at i)) 0) (and (> i 0) (or (/= (fval st (+ at i)) 0) (/= (fval ld (+ at i)) 0))))
      (return-from fval-alone-p nil)))
  (loop for i from 1 to (min at 7)
        do (let ((st (fval st (- at i))) (ld (fval ld (- at i))))
             (declare (type (unsigned-byte 32) st ld))
             (when (= st +fval-no+) (setq st 4))               ; as wide as any
             (when (> (ash 1 (max st ld)) (* 2 i)) (return-from fval-alone-p nil))))
  t)

(defun fval-places ()
  "a number for each place whose values may leave it"
  (let ((top (fval top)) (count 0) (inside 0) (nvar 0))
    (declare (type (unsigned-byte 32) top count inside nvar))
    ;; FVAL ADDR at I: the addresses left below I
    (dotimes (i (+ top 2))
      (let ((here (fval addr i)))
        (declare (type (unsigned-byte 32) here))
        (setf (fval addr i) count)
        (setq count (+ count here))))
    (dotimes (i (min (fval nat) top))
      (let ((end (+ i (fval size i))))
        (declare (type (unsigned-byte 32) end))
        (when (and (> end i) (/= (fval addr (+ end 1)) (fval addr i)))
          (setf (fval taken i) (ldb (byte 32 0) (+ (fval taken i) 1))
                (fval taken end) (ldb (byte 32 0) (- (fval taken end) 1))))))
    (dotimes (i top)
      (setq inside (ldb (byte 32 0) (+ inside (fval taken i))))
      (setf (fval taken i) inside))
    (dotimes (at top)
      (let ((st (fval st at)))
        (declare (type (unsigned-byte 32) st))
        (when (and (/= st 0) (/= st +fval-no+) (<= (fval ld at) st) (< nvar +fval-vars+)
                   (fval-alone-p at (ash 1 (- st 1))))
          (setf (fval head nvar) 0)
          (setq nvar (+ nvar 1))
          (setf (fval var at) nvar))))
    (setf (fval nvar) nvar))
  0)

(defun fval-chain (n)
  "each place's accesses in the words' order; OPT REMAP at K: the calls in the words before K"
  (declare (type (unsigned-byte 32) n))
  (let ((calls 0))
    (declare (type (unsigned-byte 32) calls))
    (dotimes (k n)
      (setf (opt remap k) calls)
      (when (= (logand (opt wflag k) +of-dead+) 0)
        (let ((op (ldb (byte 8 56) (lw w (+ (opt fn-start) k)))))
          (declare (type (unsigned-byte 32) op))
          (when (or (= op +o-call+) (= op +o-callr+) (= op +o-sys+) (= op +o-hcall+)) (setq calls (+ calls 1))))))
    (setf (opt remap n) calls))
  (loop for k from (- n 1) downto 0
        do (let ((at1 (fval-access k)))
             (declare (type (unsigned-byte 32) at1))
             (when (and (/= at1 0) (/= (fval var (- at1 1)) 0))
               (let ((v (- (fval var (- at1 1)) 1)))
                 (declare (type (unsigned-byte 32) v))
                 (setf (fval next k) (fval head v) (fval head v) (+ k 1))))))
  0)

(defun fval-load-p (k)
  (declare (type (unsigned-byte 32) k))
  (= (ldb (byte 8 56) (lw w (+ (opt fn-start) k))) +o-ld+))

(defun fval-live (base)
  "the blocks' liveness (OPT B-IN, B-OUT) of the 256 places from BASE on -> 1, or 0 where it does not settle"
  (declare (type (unsigned-byte 32) base))
  (dotimes (i (* 4 (opt nb))) (setf (opt b-use i) 0 (opt b-def i) 0 (opt b-in i) 0 (opt b-out i) 0))
  (dotimes (bit (min 256 (- (fval nvar) base)))
    (let ((at (fval head (+ base bit))) (stored 0))           ; 1 + the last block that stored to it
      (declare (type (unsigned-byte 32) at stored))
      (loop while (/= at 0)
            do (let* ((k (- at 1)) (bi (opt wblk k)))
                 (declare (type (unsigned-byte 32) k bi))
                 (cond ((not (fval-load-p k)) (opt-bit-set (opt-b-def *opt*) (* 4 bi) bit) (setq stored (+ bi 1)))
                       ((/= stored (+ bi 1)) (opt-bit-set (opt-b-use *opt*) (* 4 bi) bit)))
                 (setq at (fval next k))))))
  (opt-solve-liveness))

(defun fval-find (x)
  (declare (type (unsigned-byte 32) x))
  (loop while (/= (fval par x) x)
        do (setf (fval par x) (fval par (fval par x)))
           (setq x (fval par x)))
  x)

(defun fval-add-mark (x m)
  (declare (type (unsigned-byte 32) x m))
  (let ((r (fval-find x)))
    (declare (type (unsigned-byte 32) r))
    (setf (fval mark r) (logior (fval mark r) m)))
  0)

(defun fval-join (x y)
  (declare (type (unsigned-byte 32) x y))
  (let ((a (fval-find x)) (b (fval-find y)))
    (declare (type (unsigned-byte 32) a b))
    (when (/= a b) (setf (fval par b) a (fval mark a) (logior (fval mark a) (fval mark b)))))
  0)

(defun fval-webs (v bit)
  "the values of place V, whose liveness is in BIT: FVAL NODE of each access -> 1, or 0 past a bound"
  (declare (type (unsigned-byte 32) v bit))
  (let ((nb (opt nb)) (at (fval head v)) (nstore 0) (in (opt-b-in *opt*)) (out (opt-b-out *opt*)))
    (declare (type (unsigned-byte 32) nb at nstore))
    (dotimes (bi nb) (setf (fval par bi) bi (fval mark bi) 0))
    (when (= (opt-bit-get in 0 bit) 1) (setf (fval mark 0) +fval-entry+))
    (dotimes (bi nb)
      ;; CUR: 1 + the node of the value the place holds; FROM: the word of its last access, or the block's first
      (let ((cur (if (= (opt-bit-get in (* 4 bi) bit) 1) (+ bi 1) 0)) (from (opt b-start bi)) (end (opt b-end bi)))
        (declare (type (unsigned-byte 32) cur from end))
        (loop while (and (/= at 0) (<= at end))
              do (let ((k (- at 1)))
                   (declare (type (unsigned-byte 32) k))
                   (cond ((fval-load-p k)
                          (fval-add-mark (- cur 1) +fval-load+)
                          (when (/= (opt remap k) (opt remap from)) (fval-add-mark (- cur 1) +fval-call+)))
                         ((>= nstore +fval-stores+) (return-from fval-webs 0))
                         (t (setq cur (+ nb nstore 1) nstore (+ nstore 1))
                            (setf (fval par (- cur 1)) (- cur 1) (fval mark (- cur 1)) 0)))
                   (setf (fval node k) (- cur 1))
                   (setq from k at (fval next k))))
        (when (= (opt-bit-get out (* 4 bi) bit) 1)
          (when (/= (opt remap end) (opt remap from)) (fval-add-mark (- cur 1) +fval-call+))
          (dotimes (s 2)
            (let ((to (if (= s 0) (opt b-s0 bi) (opt b-s1 bi))))
              (declare (type (unsigned-byte 32) to))
              (when (and (/= to 0) (= (opt-bit-get in (* 4 (- to 1)) bit) 1))
                (fval-join (- cur 1) (- to 1)))))))))
  1)

(defun fval-rewrite (v)
  "place V's values that need no place, to one register, as it held one of them at a time -> 1 where a word changed"
  (declare (type (unsigned-byte 32) v))
  (let ((at (fval head v)) (reg 0) (changed 0))
    (declare (type (unsigned-byte 32) at reg changed))
    (loop while (/= at 0)
          do (let* ((k (- at 1)) (idx (+ (opt fn-start) k)) (m (fval mark (fval-find (fval node k)))) (word (lw w idx))
                    (w (ldb (byte 4 52) word)))
               (declare (type (unsigned-byte 32) k idx m w) (type (unsigned-byte 64) word))
               (cond
                 ((/= (logand m (logior +fval-call+ +fval-entry+)) 0) nil)
                 ((= (logand m +fval-load+) 0)
                  (setf (opt wflag k) (logior (opt wflag k) +of-dead+))
                  (setq changed 1))
                 (t
                  (when (= reg 0)
                    (setq reg (opt-alloc-obj))
                    (when (= reg 0) (return-from fval-rewrite changed)))
                  (setf (lw w idx)
                        (if (fval-load-p k)
                            ;; the register has zeros above what the store kept: a load as wide is a copy
                            (opt-pack +o-zext+ (if (= (+ w 1) (fval st (- (fval-access k) 1))) 3 w)
                                      (ldb (byte 16 32) word) reg 0)
                            (opt-pack +o-zext+ w reg (ldb (byte 16 0) word) 0)))
                  (setq changed 1)))
               (setq at (fval next k))))
    changed))

(defun opt-pass-frame-values (n)
  "the values of the function's N words that need no place in the frame, to registers -> 1 where a word changed"
  (declare (type (unsigned-byte 32) n))
  (when (or (/= (lw big (lw fi)) 0) (= (opt-has-pinned-lab-p) 1) (= (fval-collect n) 0))
    (return-from opt-pass-frame-values 0))
  (fval-places)
  (when (= (fval nvar) 0) (return-from opt-pass-frame-values 0))
  (opt-mark-targets n)
  (when (or (= (opt-build-liveness n 0 1) 0) (= (opt nb) 0)) (return-from opt-pass-frame-values 0))
  (fval-chain n)
  (opt-mark-used-regs n)
  (let ((changed 0))
    (declare (type (unsigned-byte 32) changed))
    (loop for base from 0 below (fval nvar) by 256
          do (when (= (fval-live base) 0) (return))
             (dotimes (bit (min 256 (- (fval nvar) base)))
               (when (and (= (fval-webs (+ base bit) bit) 1) (= (fval-rewrite (+ base bit)) 1)) (setq changed 1))))
    changed))
