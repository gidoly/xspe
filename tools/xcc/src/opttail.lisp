;;;; opttail.lisp - xcc's optimizer: a call whose return is the function's own (opt.lisp runs it last)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Where nothing is left between a call and the function's end, the end's words go before the call, and the call
;;;; is a tail: it leaves r254 as the caller put it, so the callee returns there. The result is in place, as both
;;;; functions give theirs in r0; copies that take it from there and back, as `?:` leaves them, are nothing, and
;;;; neither is a zero extension from the width of the callee's result, which comes extended. That holds for a call that
;;;; names its function, in a function
;;;;   - with no address of the frame about: r255 is read only as the base of a load or a store. An object's address,
;;;;     the area of a ninth argument, a struct's result and setjmp all read it in another way;
;;;;   - whose frame is not a big one, and whose end is one run of words: the kept registers, r254, r255 and the jump.
;;;; A call that never returns has a halt after it and stays. When no other call is left and no word but those of the
;;;; beginning and the ends names r254 or r255, the frame goes too.

(in-package :xcc)

(defconstant +tail-end-cap+ 11 "the most words of a function's end: eight kept registers, r254, r255, the jump")

(defstore tail *tail*
  ;; the words of the function's end, the first one's place
  (nend) (end +tail-end-cap+ (unsigned-byte 64)) (at))
(defaccess tail *tail*)

(defun tail-word-p (v op d a)
  "is V the OP of 8 bytes, or the addi, of D with base A?"
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) op d a))
  (and (= (ldb (byte 8 56) v) op) (= (ldb (byte 16 32) v) d) (= (ldb (byte 16 16) v) a)
       (= (ldb (byte 4 52) v) (if (= op +o-ld+) 3 0))))

(defun tail-find-end (n)
  "the function's end, its last words, into the store -> its first word's place, or N if it has another form"
  (declare (type (unsigned-byte 32) n))
  (let ((fs (opt fn-start)) (at n) (step 0) (count 0))
    (declare (type (unsigned-byte 32) fs at step count))
    ;; from the last word back: the jump, r255, r254 (gone where nothing wrote it), the kept registers
    (loop for k from (- n 1) downto 1
          do (when (= (logand (opt wflag k) +of-dead+) 0)
               (let* ((v (lw w (+ fs k))) (d (ldb (byte 16 32) v)))
                 (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) d))
                 (cond ((= step 0)
                        (unless (and (= (ldb (byte 8 56) v) +o-jr+) (= (ldb (byte 16 16) v) +r-lr+)) (return))
                        (setq step 1))
                       ((= step 1)
                        (unless (tail-word-p v +o-addi+ +r-sp+ +r-sp+) (return))
                        (setq step 2))
                       ((and (= step 2) (tail-word-p v +o-ld+ +r-lr+ +r-sp+) (= (ldb (byte 16 0) v) 0))
                        (setq step 3))
                       ((and (>= d +r-cs+) (< d +r-cs-end+) (tail-word-p v +o-ld+ d +r-sp+) (< count (- +tail-end-cap+ 1)))
                        (setq step 3))
                       (t (return)))
                 (setq at k count (+ count 1))
                 ;; a branch to a word past the first ends the run there
                 (when (= (opt is-tgt k) 1) (return)))))
    (when (or (< step 2) (= at n)) (return-from tail-find-end n))
    (setf (tail nend) 0 (tail at) at)
    (loop for k from at below n
          do (when (= (logand (opt wflag k) +of-dead+) 0)
               (setf (tail end (tail nend)) (lw w (+ fs k)) (tail nend) (+ (tail nend) 1))))
    at))

(defun tail-frame-hidden-p (n)
  "is r255 read only as the base of loads and stores, but where the frame is made and given back?"
  (declare (type (unsigned-byte 32) n))
  (let ((fs (opt fn-start)) (first 1))
    (declare (type (unsigned-byte 32) fs first))
    (dotimes (k n t)
      (when (= (logand (opt wflag k) +of-dead+) 0)
        (let* ((v (lw w (+ fs k))) (op (ldb (byte 8 56) v)) (d (ldb (byte 16 32) v)) (a (ldb (byte 16 16) v))
               (b (ldb (byte 16 0) v)))
          (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) op d a b))
          (unless (or (and (= first 1) (tail-word-p v +o-addi+ +r-sp+ +r-sp+))
                      (and (>= k (tail at)) (tail-word-p v +o-addi+ +r-sp+ +r-sp+))
                      (and (= op +o-ld+) (/= d +r-sp+))
                      (and (= op +o-st+) (/= b +r-sp+)))
            (when (or (opt-insn-reads-p op d a b +r-sp+) (opt-insn-writes-p op d +r-sp+))
              (return-from tail-frame-hidden-p nil)))
          (setq first 0))))))

(defun tail-call-p (k n)
  "is code word K a call with nothing left between it and the function's end but jumps and copies of its result, the
   last one back to r0?"
  (declare (type (unsigned-byte 32) k n))
  (let ((fs (opt fn-start)) (j 0) (r 0)         ; R holds the result, its bits from 8 << WIDE on 0
        (wide (ldb (byte 2 5) (opt wflag k))))
    (declare (type (unsigned-byte 32) fs j r wide))
    (setq wide (if (= wide 0) 3 (- wide 1)))
    (when (or (/= (logand (opt wflag k) +of-dead+) 0) (/= (ldb (byte 8 56) (lw w (+ fs k))) +o-call+)
              (= (opt br-lab k) 0))
      (return-from tail-call-p nil))
    (setq j (opt-next-live (+ k 1) n))
    (dotimes (hop 16 nil)
      (when (= j (tail at)) (return (= r 0)))
      (when (>= j n) (return nil))
      (let* ((v (lw w (+ fs j))) (d (ldb (byte 16 32) v)))
        (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) d))
        (cond ((and (= (ldb (byte 8 56) v) +o-br+) (/= (opt br-lab j) 0))
               (let ((to (lw lab (opt br-lab j))))
                 (declare (type (unsigned-byte 32) to))
                 (unless (and (>= to fs) (< (- to fs) n)) (return nil))
                 (setq j (opt-next-live (- to fs) n))))
              ;; a register that nobody reads past the return
              ((and (= (ldb (byte 8 56) v) +o-zext+) (>= (ldb (byte 4 52) v) wide) (= (ldb (byte 16 16) v) r) (< d +r-cs+))
               (setq r d j (opt-next-live (+ j 1) n)))
              (t (return nil)))))))

(defun tail-drop-frame (n)
  "no call is left and no word but those of the beginning and the ends names r254 or r255: those go, but for the jumps"
  (declare (type (unsigned-byte 32) n))
  (let* ((fs (opt fn-start)) (p0 (opt-next-live 0 n)) (p1 (opt-next-live (+ p0 1) n)))
    (declare (type (unsigned-byte 32) fs p0 p1))
    (when (>= p1 n) (return-from tail-drop-frame 0))
    (flet ((end-word-p (v)
             (declare (type (unsigned-byte 64) v))
             (or (tail-word-p v +o-addi+ +r-sp+ +r-sp+)
                 (and (tail-word-p v +o-ld+ +r-lr+ +r-sp+) (= (ldb (byte 16 0) v) 0)))))
      (unless (and (tail-word-p (lw w (+ fs p0)) +o-addi+ +r-sp+ +r-sp+)
                   (= (lw w (+ fs p1)) (opt-pack +o-st+ 3 0 +r-sp+ +r-lr+)))
        (return-from tail-drop-frame 0))
      (loop for k from (+ p1 1) below n
            do (when (= (logand (opt wflag k) +of-dead+) 0)
                 (let* ((v (lw w (+ fs k))) (op (ldb (byte 8 56) v)) (d (ldb (byte 16 32) v))
                        (a (ldb (byte 16 16) v)) (b (ldb (byte 16 0) v)))
                   (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) op d a b))
                   (when (or (= op +o-call+) (= op +o-callr+) (= op +o-sys+) (= op +o-hcall+)
                             (and (= op +o-jr+) (/= a +r-lr+))
                             (and (/= op +o-jr+) (not (end-word-p v))
                                  (or (opt-insn-reads-p op d a b +r-sp+) (opt-insn-reads-p op d a b +r-lr+)
                                      (opt-insn-writes-p op d +r-sp+) (opt-insn-writes-p op d +r-lr+))))
                     (return-from tail-drop-frame 0)))))
      (dotimes (k n)
        (when (and (= (logand (opt wflag k) +of-dead+) 0) (or (= k p0) (= k p1) (end-word-p (lw w (+ fs k)))))
          (setf (opt wflag k) (logior (opt wflag k) +of-dead+))))))
  0)

(defun opt-pass-tail (n dbg0)
  "each call with nothing after it but the function's end is a tail -> the function's words"
  (declare (type (unsigned-byte 32) n dbg0))
  (let ((fs (opt fn-start)) (made 0))
    (declare (type (unsigned-byte 32) fs made))
    (when (or (/= (lw big (lw fi)) 0) (= (opt-has-pinned-lab-p) 1) (= n 0)) (return-from opt-pass-tail n))
    (opt-mark-targets n)
    (when (or (= (tail-find-end n) n) (not (tail-frame-hidden-p n))) (return-from opt-pass-tail n))
    ;; from the last call back, so that a call's place is still its own when its turn comes
    (loop for k from (- (tail at) 1) downto 1
          do (when (tail-call-p k n)
               (let* ((gap (- (tail nend) 1)) (n2 (opt-insert-gap (+ k 1) gap n dbg0)) (l (opt br-lab k)))
                 (declare (type (unsigned-byte 32) gap n2 l))
                 (when (= n2 n) (return))         ; no room for more words
                 (setq n n2 made 1)
                 (setf (tail at) (+ (tail at) gap) (opt br-lab k) 0)
                 (dotimes (j gap)
                   (setf (lw w (+ fs k j)) (tail end j) (opt wflag (+ k j)) 0))
                 (setf (lw w (+ fs k gap)) (opt-pack-imm32 +o-tail+ 0 0) (opt wflag (+ k gap)) 0
                       (opt br-lab (+ k gap)) l))))
    (when (= made 1)
      (opt-pass-cfg n)
      (tail-drop-frame n))
    n))
