;;;; spui386.lisp - the SPU on IA-32: a 128-bit register as four 32-bit words, its coverings verified and proved.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The pair of the SPU (src/isa/spu) with the IA-32 host (i386.lisp), for
;;;; the PS3 on MS-DOS: the Pentium II baseline, i686 with MMX and no SSE
;;;; (docs/run.md, "The PS3 on MS-DOS"). The host has no 128-bit register
;;;; and the i386 ISA describes no MMX form yet (src/isa/i386/README.md,
;;;; "MMX: not modelled"), so a guest register is four places of 32 bits
;;;; in the host's terms, as the VR4300's 64-bit register is two
;;;; (mipsi386.lisp, "The VR4300: 64-bit registers in two halves"):
;;;;
;;;;   word k of register f, bits 32k .. 32k+31 (LSB-0; the SPU's word lane
;;;;   3-k, big-endian), is (:reg (+ (* 4 f) k))
;;;;
;;;; and the recompiler reads and writes it at byte 4 (4f + k) of the
;;;; state's register file (src/rec/spu.lisp, (:word n)), where the C
;;;; keeps a 128-bit value as its low 64 bits first (ctilrt.h, u128).
;;;;
;;;; What an instruction writes to a register, V (128 bits), is four writes,
;;;; word k the value (ldb (byte 32 (* 32 k)) V) with every register it
;;;; reads in words (SPU-I386-BITS: the lanes of a VMAP, a splat, the
;;;; logical operations, a quadword load of the local store as four big-
;;;; endian words). Each word is planned, and committed, after the one
;;;; before it ((:gpr-then n), src/rec/gen.lisp): the plans hold one result
;;;; at a time, which the four scratch registers of the map allow. That is
;;;; the instruction's value only when no word reads a word of the
;;;; destination that an earlier commit changed: an instruction whose word k
;;;; reads only words k of its registers (a lane map) always; another under
;;;; the guard that its destination is none of the registers it reads
;;;; (SPU-I386-SEQUENTIAL). A write of npc (a branch) is a 32-bit slot,
;;;; planned as it is. Other writes (the FPSCR, a store and its write
;;;; filter's pages) are not split yet: such an instruction runs in the
;;;; interpreter, called from its block.
;;;;
;;;; PROVE-SPU-I386 proves every word's plan equal to its word of what the
;;;; instruction writes as symexec finds it (prove.lisp: SAT), the plan's
;;;; word leaves read back as the bits of the guest's 128-bit registers.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(spu-i386-search spu-i386-tilings prove-spu-i386 print-spu-i386 dump-spu-i386-tilings
            spu-i386-word-number))

  (defvar *spu-i386-tilings* nil
    "precomputed SPU -> IA-32 plans when generated at build time")

  ;; ---- a 128-bit value as words ------------------------------------------------------

  (defun spu-i386-word-leaf (f k)
    "word K of the register named by field F: a 32-bit register of the host's terms"
    (list :reg (if (= k 0) `(* 4 ,f) `(+ (* 4 ,f) ,k))))

  (defun spu-i386-word-number (e)
    "-> the field and the word of a word leaf's number E ((* 4 f) or (+ (* 4 f) k)),
     or nil"
    (flet ((four (x) (and (consp x) (eq (car x) '*) (= (length x) 3)
                          (cond ((eql (second x) 4) (third x)) ((eql (third x) 4) (second x))))))
      (cond ((four e) (values (four e) 0))
            ((and (consp e) (eq (car e) '+) (= (length e) 3))
             (cond ((and (four (second e)) (integerp (third e))) (values (four (second e)) (third e)))
                   ((and (four (third e)) (integerp (second e))) (values (four (third e)) (second e)))))
            (t nil))))

  (defun spu-i386-vector-p (x)
    "is X a 128-bit value of the guest's terms?"
    (and (consp x)
         (case (car x)
           ;; a guest register (:reg f); a word (:reg (* 4 f)) is no vector
           (:reg (symbolp (second x)))
           ((vmap vsplat set-lane-le) t)
           ((wrap bswap rotl) (eql (second x) 128))
           (smem-read (eql (second x) 128))
           ((logand logior logxor) (some #'spu-i386-vector-p (cdr x)))
           (lognot (spu-i386-vector-p (second x)))
           (if (or (spu-i386-vector-p (third x)) (spu-i386-vector-p (fourth x))))
           (t nil))))

  (defun spu-i386-static-int (x)
    "X as an integer when it is a closed constant, else nil"
    (let ((y (simp x)))
      (cond ((integerp y) y)
            ((and (consp y) (not (free-symbols-p y))) (let ((v (eval y))) (and (integerp v) v)))
            (t nil))))

  (defun spu-i386-bits (e p s)
    "the bits P .. P+S-1 of E, a 128-bit value of the guest's terms, as an
     expression whose registers are words (the file's header): S at most 32
     within one word, or a whole 64-bit half; nil when E has a form this does
     not read"
    (let ((k (floor p 32)))
      (cond
        ((integerp e) (ldb (byte s p) e))
        ((and (> s 32) (= s 64) (= (mod p 64) 0))
         (let ((lo (spu-i386-bits e p 32)) (hi (spu-i386-bits e (+ p 32) 32)))
           (and lo hi `(logior ,lo (ash ,hi 32)))))
        ((> (+ (mod p 32) s) 32) nil)
        ((atom e) nil)
        ((eq (car e) :reg)
         (let ((w (spu-i386-word-leaf (second e) k)))
           (if (and (= s 32) (= (mod p 32) 0)) w `(ldb (byte ,s ,(mod p 32)) ,w))))
        ((and (eq (car e) 'wrap) (eql (second e) 128)) (spu-i386-bits (third e) p s))
        ((member (car e) '(logand logior logxor))
         (let ((parts (mapcar (lambda (x) (if (spu-i386-vector-p x) (spu-i386-bits x p s) (spu-i386-scalar x)))
                              (cdr e))))
           (and (every #'identity parts) (cons (car e) parts))))
        ((eq (car e) 'lognot)
         (let ((a (spu-i386-bits (second e) p s))) (and a `(ldb (byte ,s 0) (lognot ,a)))))
        ((eq (car e) 'if)
         (let ((c (spu-i386-scalar (second e)))
               (a (spu-i386-bits (third e) p s)) (b (spu-i386-bits (fourth e) p s)))
           (and c a b `(if ,c ,a ,b))))
        ;; one lane replaced (a link register: pc + 4 in the preferred word, 0 elsewhere)
        ((eq (car e) 'set-lane-le)
         (destructuring-bind (w v i x) (cdr e)
           (let ((i (spu-i386-static-int i)))
             (when (and i (integerp w))
               (let ((lo (* w i)) (hi (* w (+ i 1))))
                 (cond ((or (<= (+ p s) lo) (>= p hi)) (spu-i386-bits v p s))
                       ((and (>= p lo) (<= (+ p s) hi))
                        (let ((y (spu-i386-scalar x))) (and y `(ldb (byte ,s ,(- p lo)) ,y))))
                       (t nil)))))))
        ((eq (car e) 'vsplat)
         (let ((w (second e)) (v (spu-i386-scalar (third e))))
           (and v (spu-i386-lanes w p s (lambda (j) (declare (ignore j)) `(ldb (byte ,w 0) ,v))))))
        ((eq (car e) 'vmap)
         (destructuring-bind (w fn &rest args) (cdr e)
           (and (consp fn) (eq (car fn) 'lambda) (= (length (second fn)) (length args)) (null (cdddr fn))
                (spu-i386-lanes w p s
                                (lambda (j)
                                  (let ((lanes (mapcar (lambda (a) (spu-i386-bits a (* w j) w)) args)))
                                    (and (every #'identity lanes)
                                         (let ((body (spu-i386-scalar
                                                      (simp (sublis (mapcar #'cons (second fn) lanes) (third fn))))))
                                           (and body `(ldb (byte ,w 0) ,body))))))))))
        ;; a quadword of the local store: the guest's big-endian quadword, the
        ;; little-endian read swapped; its bits 32k.. are the big-endian word
        ;; at byte 12 - 4k of the (16-aligned) address
        ((and (eq (car e) 'bswap) (eql (second e) 128) (consp (third e)) (eq (car (third e)) 'smem-read)
              (eql (second (third e)) 128) (= s 32) (= (mod p 32) 0) (null (nthcdr 4 (third e))))
         (let ((a (spu-i386-scalar (third (third e)))))
           (and a `(bswap 32 (smem-read 32 (+ ,a ,(- 12 (* 4 k))) ,(fourth (third e)))))))
        (t nil))))

  (defun spu-i386-lanes (w p s lane)
    "the bits P .. P+S-1 of a vector whose lane j of W bits (LSB-0) is (LANE
     j), each a W-bit value: the lanes they hold, put together"
    (cond ((and (= s w) (= (mod p w) 0)) (funcall lane (floor p w)))
          ((< w s)
           (when (and (= (mod p w) 0) (= (mod s w) 0))
             (let ((parts (loop for j from (floor p w) below (floor (+ p s) w)
                                collect (funcall lane j))))
               (and (every #'identity parts)
                    (cons 'logior (loop for x in parts for i from 0
                                        collect (if (= i 0) x `(ash ,x ,(* i w)))))))))
          (t (let ((x (funcall lane (floor p w))))
               (and x `(ldb (byte ,s ,(mod p w)) ,x))))))

  (defun spu-i386-scalar (x)
    "X, a value of the guest's terms of 64 bits or less, with every part of a
     128-bit value it reads (LANE-LE, BIT-FIELD, LDB at static places) in
     words; nil when it reads one otherwise"
    (cond
      ((atom x) x)
      ((eq (car x) 'quote) x)
      ((spu-i386-vector-p x) nil)
      ((and (eq (car x) 'lane-le) (spu-i386-vector-p (third x)))
       (let ((w (spu-i386-static-int (second x))) (i (spu-i386-static-int (fourth x))))
         (and w i (spu-i386-bits (third x) (* w i) w))))
      ((and (eq (car x) 'bit-field) (spu-i386-vector-p (second x)))
       (let ((p (spu-i386-static-int (third x))) (s (spu-i386-static-int (fourth x))))
         (and p s (spu-i386-bits (second x) p s))))
      ((and (eq (car x) 'bit-at) (spu-i386-vector-p (second x)))
       (let ((p (spu-i386-static-int (third x)))) (and p (spu-i386-bits (second x) p 1))))
      ((and (eq (car x) 'ldb) (consp (second x)) (eq (car (second x)) 'byte) (spu-i386-vector-p (third x)))
       (let ((s (spu-i386-static-int (second (second x)))) (p (spu-i386-static-int (third (second x)))))
         (and p s (spu-i386-bits (third x) p s))))
      ((and (eq (car x) 'wrap) (spu-i386-vector-p (third x)))
       (let ((s (spu-i386-static-int (second x)))) (and s (<= s 64) (spu-i386-bits (third x) 0 s))))
      (t (let ((parts (mapcar #'spu-i386-scalar (cdr x))))
           (and (every (lambda (p y) (or p (null y))) parts (cdr x))
                (cons (car x) parts))))))

  ;; ---- the writes, in the host's terms ----------------------------------------------

  (defun spu-i386-uwidth (insn)
    "the leaves' widths in the host's terms: a word 32 bits, the rest the guest's"
    (let ((base (guest-uwidth-leaf-for (insn-isa insn))))
      (lambda (x)
        (if (and (consp x) (eq (car x) :reg)) 32 (funcall base x)))))

  (defun spu-i386-modular (x &optional wrapped)
    "X in the 32-bit host's terms, by identities of two's complement
     arithmetic: a sum, difference or shift that a mask below 2^32 reads is
     taken modulo 2^32 first ((logand (+ a b) m) is (logand (wrap 32 (+ a b))
     m), 0 <= m < 2^32), and so is one known to fit 32 bits (UWIDTH) that no
     wrap reads (the host's ADD, SUB and SHL give a sum modulo 2^32); a
     narrower wrap of a mask is the mask's low bits ((wrap n (logand a m)) is
     (logand a (wrap n m))). WRAPPED: a wrap reads X"
    (flet ((const (c) (if (and (symbolp c) (constantp c)) (symbol-value c) c)))
      (cond ((atom x) x)
            ((eq (car x) 'quote) x)
            ;; a word leaf, and a value known when the instruction is translated, as they are
            ((or (eq (car x) :reg) (static-p x)) x)
            ((and (eq (car x) 'wrap) (integerp (second x)) (< (second x) 32) (consp (third x))
                  (member (car (third x)) '(logand logandc2)) (= (length (third x)) 3)
                  (integerp (const (third (third x)))))
             (let ((m (const (third (third x)))))
               (spu-i386-modular `(logand ,(second (third x))
                                          ,(ldb (byte (second x) 0) (if (eq (car (third x)) 'logand) m (lognot m))))
                                 wrapped)))
            (t (let* ((y (cons (car x) (mapcar (lambda (z) (spu-i386-modular z (eq (car x) 'wrap))) (cdr x))))
                      (m (and (eq (car y) 'logand) (= (length y) 3) (const (third y)))))
                 (cond ((and (integerp m) (<= 0 m) (< m (ash 1 32))
                             (consp (second y)) (member (car (second y)) '(+ - ash)))
                        `(logand (wrap 32 ,(second y)) ,(third y)))
                       ((and (not wrapped) (member (car y) '(+ -))
                             (let ((w (uwidth x))) (and w (<= w 32))))
                        `(wrap 32 ,y))
                       (t y)))))))

  (defun spu-i386-normal (x insn)
    "X with the wraps that cannot change it dropped (guest-mips.lisp's
     MIPS-NORMAL), then in the 32-bit host's terms (SPU-I386-MODULAR)"
    (let ((*uwidth-leaf* (spu-i386-uwidth insn)))
      (let ((y (simp (width-tidy (simp x)))))
        (loop for z = (simp (width-tidy y)) until (equal z y) do (setq y z))
        (spu-i386-modular y))))

  (defun spu-i386-words-read (x)
    "((field . word) ...) of the word leaves X reads"
    (let ((out nil))
      (labels ((walk (y)
                 (cond ((atom y))
                       ((eq (car y) :reg)
                        (multiple-value-bind (f k) (spu-i386-word-number (second y))
                          (if f (pushnew (cons f k) out :test #'equal) (pushnew (cons :unknown 0) out :test #'equal))))
                       (t (mapc #'walk (cdr y))))))
        (walk x))
      out))

  (defun spu-i386-sequential (dest words)
    "-> the guards under which committing WORDS (the four word values of a
     write to register field DEST, in order) one after the other gives the
     instruction's value, and t; nil when there are none (header)"
    (let ((guards nil) (ok t))
      (loop for x in words for k from 0
            do (dolist (r (spu-i386-words-read x))
                 (cond ((eq (car r) :unknown) (setq ok nil))
                       ;; a later word of any register, or word k itself: never changed before it is read
                       ((>= (cdr r) k))
                       ((eq (car r) dest) (setq ok nil))
                       (t (pushnew `(/= ,dest ,(car r)) guards :test #'equal)))))
      (and ok (values (nreverse guards) t))))

  (defun spu-i386-writes (insn)
    "-> the writes ((target . host expression) ...) of SPU instruction INSN
     in the host's terms and the guards they need, or nil (header)"
    (multiple-value-bind (effects static) (guest-effects 'isa.spu::spu insn (guest-assumptions insn))
      (unless (eq effects :fail)
        ;; the tests under which symexec's effects hold (a branch's D and E bits clear) are guards
        (let ((writes nil) (guards static) (ok t) (host (isel-host :i386)))
          (dolist (e effects)
            (let ((target (car e)) (v (cdr e)))
              (cond
                ((not ok))
                ((eq (car target) :gpr)
                 (let ((words (loop for k below 4 collect (spu-i386-bits v (* 32 k) 32))))
                   (if (notevery #'identity words)
                       (setq ok nil)
                       (let ((words (mapcar (lambda (x)
                                              (spu-i386-normal
                                               (host-memory-model `(wrap 32 ,x) host 'isa.spu::spu) insn))
                                            words)))
                         (multiple-value-bind (g seq) (spu-i386-sequential (second target) words)
                           (if (not seq)
                               (setq ok nil)
                               (progn
                                 (setq guards (append guards g))
                                 (loop for x in words for k from 0
                                       do (push (cons (list :gpr-then (second (spu-i386-word-leaf (second target) k))) x)
                                                writes)))))))))
                ((and (eq (car target) :slot) (eql (third target) 32))
                 (let ((x (spu-i386-scalar v)))
                   (if x
                       (push (cons target (spu-i386-normal (host-memory-model `(wrap 32 ,x) host 'isa.spu::spu) insn))
                             writes)
                       (setq ok nil))))
                (t (setq ok nil)))))
          (and ok writes (values (nreverse writes) guards))))))

  ;; ---- the search -----------------------------------------------------------------

  (defun spu-i386-search (&optional names)
    "for each SPU instruction (of NAMES, or all) whose writes split
     (SPU-I386-WRITES): (name variant ...), each variant (cost guards writes
     assume) of the build model's tiles; an instruction none covers has no
     variant. Searched in WORKER-COUNT workers at once"
    (let* ((host (isel-host :i386))
           (todo (remove-if-not (lambda (i) (or (null names) (member (insn-name i) names)))
                                (isa-insn-list 'isa.spu::spu))))
      (with-isel-host (host)
        (let* ((all (funcall (host-entry host :tiles)))
               ;; the local store is a declared space: its tiles, not flat memory's; none that traps
               (tiles (remove-if (lambda (tl)
                                   (or (getf tl :traps)
                                       (let ((op (getf tl :op))) (and (consp op) (eq (car op) :mem)))))
                                 all))
               (*tile-source* (lambda () tiles))
               (*static-p* #'static-p)
               (*port-cover-memo* (or *port-cover-memo* (make-hash-table :test 'equal))))
          (remove nil
                  (worker-map
                   (lambda (insn)
                     (let* ((*field-widths* (guest-field-widths 'isa.spu::spu insn))
                            (*uwidth-leaf* (spu-i386-uwidth insn))
                            (*uwidth-memo* (make-hash-table :test 'equal))
                            (*pure-fns* (guest-readers 'isa.spu::spu)))
                       (multiple-value-bind (writes guards) (spu-i386-writes insn)
                         (and writes
                              (cons (insn-name insn)
                                    (mapcar (lambda (v) (list* (first v) (append (second v) guards) (cddr v)))
                                            (search-variants insn
                                                             (lambda (i) (list (list (guest-assumptions i) writes
                                                                                     (lambda () (insn-pair-guards i)))))
                                                             (normal-cover-strategy *field-widths*))))))))
                   todo
                   :what "the spu -> i386 plan search" :name #'insn-name))))))

  (defun spu-i386-tilings ()
    "SPU-I386-SEARCH's result, from the build's file when there is one, its search limited (PAIR-SEARCH)"
    (or *spu-i386-tilings* (pair-search "SPU -> IA-32" #'spu-i386-search)))

  ;; ---- the proofs -----------------------------------------------------------------

  (defun spu-i386-guest-view (x)
    "X, a plan's expression, with each word leaf the bits of the guest's 128-bit register"
    (cond ((atom x) x)
          ((eq (car x) :reg)
           (multiple-value-bind (f k) (spu-i386-word-number (second x))
             (if f `(ldb (byte 32 ,(* 32 k)) (:reg ,f)) x)))
          (t (cons (spu-i386-guest-view (car x)) (spu-i386-guest-view (cdr x))))))

  (defun prove-spu-i386 (&optional (tilings (spu-i386-tilings)))
    "((name status microseconds) ...): each word plan of each instruction's
     first variant proved equal to its word of what the instruction writes
     (symexec, the raw guest view), where the variant's guards hold"
    (let ((host (isel-host :i386)))
      (loop for (name . variants) in tilings
            for insn = (find-insn 'isa.spu::spu name)
            for fields = (guest-field-widths 'isa.spu::spu insn)
            when variants
              collect (multiple-value-bind (r us)
                          (timed
                            (let* ((*field-widths* fields)
                                   (effects (guest-effects 'isa.spu::spu insn (guest-assumptions insn)
                                                           :memory-model #'identity))
                                   (v (first variants)))
                              (or (loop for (target . plan) in (third v)
                                        for want = (if (eq (car target) :slot)
                                                       `(wrap 32 ,(cdr (assoc target effects :test #'equal)))
                                                       (multiple-value-bind (f k) (spu-i386-word-number (second target))
                                                         `(ldb (byte 32 ,(* 32 k))
                                                               ,(cdr (assoc (list :gpr f) effects :test #'equal)))))
                                        for p = (catch 'unprovable (host-plan-expr plan host))
                                        for r = (if (and (consp p) (eq (car p) :unsupported))
                                                    p
                                                    (prove-same want
                                                                `(wrap 32 ,(spu-i386-guest-view
                                                                            (funcall (host-entry host :operand) :i64 p)))
                                                                :fields fields :reg-width 128 :isa 'isa.spu::spu
                                                                :assume (and (second v) `(and ,@(second v)))))
                                        unless (eq (car r) :proved) return (append r (list target)))
                                  (list :proved))))
                        (list name r us)))))

  (defun print-spu-i386 (&optional names)
    "every SPU instruction whose writes split: its cheapest variant's plans
     on the build's i386 model, word by word, proved; the forms they hold"
    (let ((rows (if names (spu-i386-search names) (spu-i386-tilings))) (*print-pretty* nil) (forms nil))
      (format t "spu -> i386 (~(~A~), cost model ~(~A~)), registers as four 32-bit words~%"
              (isa.i386::i386-model) *cost-cpu*)
      (dolist (x rows)
        (let ((v (second x)))
          (when v
            (format t "~(~A~) [~D]~@[ when~{ ~(~A~)~}~]~%" (first x) (first v) (second v))
            (dolist (w (third v))
              (dolist (f (i386-plan-forms (cdr w))) (pushnew f forms))
              (format t "  ~(~A~):~{ ~(~A~)~}~%" (car w) (plan-ssa (cdr w)))))))
      (format t "spu: ~D instructions whose writes split, ~D covered~%" (length rows) (count-if #'second rows))
      (format t "not covered:~{ ~(~A~)~}~%" (mapcar #'first (remove-if #'second rows)))
      (prove-report (format nil "spu -> i386 (~(~A~)), words" (isa.i386::i386-model)) (prove-spu-i386 rows))
      (setq forms (sort forms #'string< :key #'symbol-name))
      (format t "forms of the plans:~{ ~(~A~)~}~%" forms)))

  (defun dump-spu-i386-tilings ()
    (dump-guest-tilings 'isel::*spu-i386-tilings* (spu-i386-search)
                        "spui386pl.lisp - the SPU -> IA-32 plans of this build. GENERATED.")))
