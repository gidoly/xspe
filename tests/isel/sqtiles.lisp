;;;; sqtiles.lisp - SUBLEQ sq64 host model tests: host facts, sq64-run tile execution checks,
;;;;                SAT self-checks, and CBC -> :sq64 generic solver cover/verify/prove checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let* ((*print-pretty* nil)
       (fails 0)
       (host (isel-host :sq64))
       (host-sq (isel-host :sq))
       (facts (sq-host-facts 'isa.subleq::sq64))
       (tiles (sq-tiles 'isa.subleq::sq64))
       (trap-tiles (sq-trap-tiles 'isa.subleq::sq64)))
  (labels ((fail (fmt &rest args)
             (incf fails)
             (format t "FAIL: ~?~%" fmt args))
           (check (cond fmt &rest args)
             (unless cond (apply #'fail fmt args)))
           (run-sq-seq (emit-fn &key mem-bytes)
             "Emit a SUBLEQ sequence at org #x100 with optional initial MEM-BYTES ((addr . val) ...),
              run it on isa.subleq::sq64-run, verify halt and *SQ-Z* = 0, and return the result cell."
             (clrhash core::*guest-memory*)
             (dolist (m mem-bytes)
               (isa.subleq:subleq-set-word 64 (car m) (wrap 64 (cdr m))))
             (sq-reset #x100)
             (let* ((start (sq-here))
                    (dst (funcall emit-fn)))
               (sq-op *sq-z* *sq-z* -1)
               (let ((code (sq-link)))
                 (isa.subleq:subleq-set-word 64 0 0)
                 (isa.subleq:subleq-set-word 64 1 0)
                 (isa.subleq:subleq-set-word 64 2 start)
                 (loop for c in code for addr from start
                       do (isa.subleq:subleq-set-word 64 addr (wrap 64 c)))
                 (let ((cpu (isa.subleq:make-subleq)))
                   (setf (isa.subleq:subleq-pc cpu) 0
                         (isa.subleq:subleq-exc cpu) isa.subleq:+exc-none+)
                   (isa.subleq::sq64-run cpu 200000)
                   (check (isa.subleq:subleq-halted-p cpu) "sq64-run did not halt (exc=~D)" (isa.subleq:subleq-exc cpu))
                   (let ((z-val (isa.subleq:subleq-word 64 (gethash *sq-z* *sq-labels*))))
                     (check (= z-val 0) "*sq-z* clobbered: got ~D" z-val))
                   (and dst (isa.subleq:subleq-word 64 (gethash dst *sq-labels*))))))))

    ;; 1. Host table & declarative host facts
    (check (and host host-sq) "missing :sq64 or :sq host table")
    (check (= (host-entry host :gpr-width) 64) ":gpr-width expected 64")
    (check (equal (getf facts :registers) 0) "expected 0 architectural registers")
    (check (and (getf facts :cell-addressed) (getf facts :destructive-2addr)
                (eq (getf facts :branch-cond) :leq))
           "missing expected sq64 host facts: ~S" facts)
    (dolist (tl (append tiles trap-tiles))
      (let ((op (getf tl :op)))
        (check (eq (sq-tile-of op) tl) "sq-tile-of mismatch for ~S" op)
        (check (> (sq-tile-cost op (getf tl :rkind)) 0) "non-positive cost for ~S" op)))
    (format t "sq64 host model: ~D regular tiles, ~D trap tiles~%" (length tiles) (length trap-tiles))

    ;; 2. SAT self-checks of SUBLEQ tile semantic identities
    (let ((sat-cases
           (list
            (list "sq-not"
                  '(wrap 64 (- (- (wrap 64 (:reg 1))) 1))
                  '(wrap 64 (lognot (:reg 1)))
                  nil)
            (list "sq-xor-bit"
                  '(wrap 64 (- 1 (wrap 64 (:reg 1))))
                  '(wrap 64 (logxor (:reg 1) 1))
                  '(and (>= (:reg 1) 0) (<= (:reg 1) 1)))
            (list "sq-le0"
                  '(b2i (<= (sext 64 (:reg 1)) 0))
                  '(if (<= (sext 64 (:reg 1)) 0) 1 0)
                  nil)
            (list "sq-ltu-flip"
                  '(b2i (< (sext 64 (wrap 64 (+ (:reg 1) (- (ash 1 63)))))
                           (sext 64 (wrap 64 (+ (:reg 2) (- (ash 1 63)))))))
                  '(b2i (< (wrap 64 (:reg 1)) (wrap 64 (:reg 2))))
                  nil)
            (list "sq-sext-32"
                  '(let ((d (wrap 32 (:reg 1))))
                     (if (< (sext 64 (wrap 64 (- d (ash 1 31)))) 0)
                         d
                         (wrap 64 (- d (ash 1 32)))))
                  '(wrap 64 (sext 32 (:reg 1)))
                  nil)
            (list "sq-shr-s-neg"
                  '(if (< (sext 64 (:reg 1)) 0)
                       (wrap 64 (- -1 (ash (wrap 64 (- -1 (wrap 64 (:reg 1)))) -7)))
                       (ash (wrap 64 (:reg 1)) -7))
                  '(wrap 64 (ash (sext 64 (:reg 1)) -7))
                  nil))))
      (dolist (sc sat-cases)
        (destructuring-bind (label lhs rhs assume) sc
          (let ((r (prove-same lhs rhs :assume assume :reg-width 64)))
            (check (equal r '(:proved)) "SAT self-check ~A failed: ~S" label r))))
      (format t "sq64 SAT self-checks: ~D of ~D proved~%" (length sat-cases) (length sat-cases)))

    ;; 3. Concrete sq64-run execution checks across tile primitives & memory ops
    (let ((vals (list 0 1 2 7 #x7F #x80 #xFFFF #x80000000 #x7FFFFFFFFFFFFFFF #x8000000000000000 #xFFFFFFFFFFFFFFFF))
          (exec-checks 0))
      (flet ((check-op2 (name fn spec-fn &key (b-vals vals))
               (dolist (a vals)
                 (dolist (b b-vals)
                   (incf exec-checks)
                   (let ((got (run-sq-seq (lambda ()
                                            (let ((ca (sq-cell a)) (cb (sq-cell b)) (d (sq-cell 0)))
                                              (funcall fn d ca cb)
                                              d))))
                         (want (wrap 64 (funcall spec-fn a b))))
                     (check (= got want) "~A(~X, ~X): got ~X want ~X" name a b got want)))))
             (check-op1 (name fn spec-fn &key (a-vals vals))
               (dolist (a a-vals)
                 (incf exec-checks)
                 (let ((got (run-sq-seq (lambda ()
                                          (let ((ca (sq-cell a)) (d (sq-cell 0)))
                                            (funcall fn d ca)
                                            d))))
                       (want (wrap 64 (funcall spec-fn a))))
                   (check (= got want) "~A(~X): got ~X want ~X" name a got want)))))
        (check-op1 "sq-clr" (lambda (d a) (declare (ignore a)) (sq-mov d (sq-const #x1234)) (sq-clr d)) (lambda (a) (declare (ignore a)) 0))
        (check-op2 "sq-sub" (lambda (d a b) (sq-mov d a) (sq-sub d b)) #'- :b-vals '(0 1 7 #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op1 "sq-neg" #'sq-neg #'-)
        (check-op2 "sq-add" (lambda (d a b) (sq-mov d a) (sq-add d b)) #'+ :b-vals '(0 1 7 #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op1 "sq-dbl" (lambda (d a) (sq-mov d a) (sq-dbl d)) (lambda (a) (ash a 1)))
        (check-op1 "sq-not" (lambda (d a) (sq-neg d a) (sq-sub d *sq-one*)) #'lognot)
        (check-op1 "sq-xor-bit" (lambda (d a) (sq-mov d *sq-one*) (sq-sub d a)) (lambda (a) (logxor a 1)) :a-vals '(0 1))
        (check-op2 "sq-and" (lambda (d a b) (sq-bitwise d a b :and)) #'logand :b-vals '(0 1 #xFF #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op2 "sq-or"  (lambda (d a b) (sq-bitwise d a b :or))  #'logior :b-vals '(0 1 #xFF #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op2 "sq-xor" (lambda (d a b) (sq-bitwise d a b :xor)) #'logxor :b-vals '(0 1 #xFF #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op2 "sq-mul" #'sq-mul #'* :b-vals '(0 1 7 #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op2 "sq-shl" #'sq-shl-var (lambda (a c) (ash a c)) :b-vals '(0 1 7 31 63))
        (check-op2 "sq-shru" (lambda (d a c) (sq-shr-var d a c nil)) (lambda (a c) (ash (wrap 64 a) (- c))) :b-vals '(0 1 7 31 63))
        (check-op2 "sq-shrs" (lambda (d a c) (sq-shr-var d a c t)) (lambda (a c) (ash (sext 64 a) (- c))) :b-vals '(0 1 7 31 63))
        (check-op1 "sq-lowbits-32" (lambda (d a) (sq-lowbits d a 32)) (lambda (a) (wrap 32 a)))
        (check-op1 "sq-sext-32" (lambda (d a) (sq-sext d a 32)) (lambda (a) (sext 32 a)))
        (check-op1 "sq-le0" (lambda (d a) (sq-bool d (lambda (y) (sq-jle a y)))) (lambda (a) (if (<= (sext 64 a) 0) 1 0)))
        (check-op1 "sq-eqz" (lambda (d a) (sq-bool d (lambda (y) (sq-jz a y)))) (lambda (a) (if (= (wrap 64 a) 0) 1 0)))
        (check-op1 "sq-lt0" (lambda (d a) (sq-bool d (lambda (y) (sq-jneg a y)))) (lambda (a) (if (< (sext 64 a) 0) 1 0)))
        (check-op2 "sq-eq" #'sq-eq (lambda (a b) (if (= (wrap 64 a) (wrap 64 b)) 1 0)) :b-vals '(0 1 #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op2 "sq-lts" #'sq-lts (lambda (a b) (if (< (sext 64 a) (sext 64 b)) 1 0)) :b-vals '(0 1 #x7FFFFFFFFFFFFFFF #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op2 "sq-ltu" #'sq-ltu (lambda (a b) (if (< (wrap 64 a) (wrap 64 b)) 1 0)) :b-vals '(0 1 #x7FFFFFFFFFFFFFFF #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op2 "sq-divu" (lambda (d a b) (sq-divu d nil a b)) #'truncate :b-vals '(1 7 #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op2 "sq-remu" (lambda (d a b) (sq-divu nil d a b)) #'rem :b-vals '(1 7 #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op2 "sq-divs" (lambda (d a b) (sq-divs d nil a b)) (lambda (a b) (truncate (sext 64 a) (sext 64 b))) :b-vals '(1 7 #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        (check-op2 "sq-rems" (lambda (d a b) (sq-divs nil d a b)) (lambda (a b) (rem (sext 64 a) (sext 64 b))) :b-vals '(1 7 #x8000000000000000 #xFFFFFFFFFFFFFFFF))
        ;; Self-modifying cell load/store round-trip
        (dolist (nbytes '(1 2 4 8))
          (incf exec-checks)
          (let* ((test-val (wrap (* 8 nbytes) #x0123456789ABCDEF))
                 (got (run-sq-seq (lambda ()
                                    (let ((addr (sq-const 64)) (v (sq-const test-val)) (d (sq-cell 0)))
                                      (sq-store addr v nbytes)
                                      (sq-load d addr nbytes)
                                      d)))))
            (check (= got test-val) "sq-store/load(~DB): got ~X want ~X" nbytes got test-val))))
      (format t "sq64 execution checks: ~D runs passed~%" exec-checks))

    ;; 4. Generic solver end-to-end on CBC -> :sq64 (cover + verify + SAT prove)
    (let* ((*trap-guests* (adjoin 'isa.cbc::cbc *trap-guests*))
           (names '(isa.cbc::add32 isa.cbc::add64 isa.cbc::sub32 isa.cbc::sub64 isa.cbc::mul64
                    isa.cbc::divu64 isa.cbc::divs64 isa.cbc::remu64 isa.cbc::rems64
                    isa.cbc::and64 isa.cbc::or64 isa.cbc::xor64
                    isa.cbc::shl64 isa.cbc::shru64 isa.cbc::shrs64
                    isa.cbc::eq64 isa.cbc::ne64 isa.cbc::ltu64 isa.cbc::lts64 isa.cbc::leu64 isa.cbc::les64
                    isa.cbc::zext8 isa.cbc::zext16 isa.cbc::zext32
                    isa.cbc::sext8 isa.cbc::sext16 isa.cbc::sext32
                    isa.cbc::li isa.cbc::lih isa.cbc::addi
                    isa.cbc::ld8 isa.cbc::ld16 isa.cbc::ld32 isa.cbc::ld64
                    isa.cbc::st8 isa.cbc::st16 isa.cbc::st32 isa.cbc::st64
                    isa.cbc::br isa.cbc::bz isa.cbc::bnz isa.cbc::call isa.cbc::callr isa.cbc::jr))
           (found (guest-search 'isa.cbc::cbc host :names names :why t))
           (covered 0)
           (verified 0)
           (proved 0))
      (dolist (entry found)
        (let ((name (first entry)) (variants (rest entry)))
          (cond ((or (null variants) (eq (first variants) :refused) (eq (first variants) :uncovered))
                 (fail "cbc ~(~A~) not covered on :sq64: ~S" name entry))
                (t
                 (incf covered)
                 (let ((all-ok t) (all-proved t))
                   (dolist (v variants)
                     (multiple-value-bind (ok n) (verify-guest-variant 'isa.cbc::cbc host name v 16)
                       (unless (= ok n)
                         (setq all-ok nil)
                         (fail "cbc ~(~A~) verify failed (~D/~D)" name ok n)))
                     (let ((pr (prove-guest-variant 'isa.cbc::cbc host name v)))
                       (unless (eq (car pr) :proved)
                         (setq all-proved nil)
                         (fail "cbc ~(~A~) prove failed: ~S" name pr))))
                   (when all-ok (incf verified))
                   (when all-proved (incf proved)))))))
      (format t "cbc -> :sq64 generic solver: ~D/~D covered, ~D verified, ~D proved~%"
              covered (length names) verified proved)))

  (when (> fails 0)
    (error "isel_sqtiles FAILED with ~D failures" fails)))
