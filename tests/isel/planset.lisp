;;;; planset.lisp - a plan set (src/core/bits.lisp, PLAN-SET-PLANS; cmake/planset.cmake): each plan proved before its use
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The plans of five R5900 instructions as a set: all hold, and are what the search found. Then three spoiled: one that
;;;; computes something else, one with a tile that no host has, one that is no plan at all. Those are not used, the others are.
;;;; And a set whose file cannot be read: every plan of it is searched.
(in-package :isel)

(defun set-check (what got want)
  (format t "~A ~A~@[: ~S~]~%" (if (equal got want) "ok" "FAIL") what (and (not (equal got want)) got)))

(defun spoil (x name change)
  "the set X with CHANGE made to NAME's entry"
  (cons (loop for e in (car x) collect (if (eq (first e) name) (funcall change e) e)) (cdr x)))

(let* ((what "r5900 -> x86, every instruction") (isa 'isa.mips::r5900) (host (isel-host :x86))
       (names '(isa.mips::addu isa.mips::and isa.mips::lui isa.mips::sll isa.mips::psubuw))
       (dir (%setting "plan-set"))
       (check (lambda (e) (let ((*trap-guests* (list isa))) (with-isel-host (host) (catch 'unprovable (auto-pair-check isa host e))))))
       ;; no set yet: the file is what an earlier run of this test left
       (found (progn (%cache-write (plan-set-file dir what) "()") (auto-pair-plans what isa host :names names))))
  (set-check "a search's file has its name in small letters, digits and single hyphens"
             (subseq (plan-set-file "d" "VU-upper -> x86,  every (:best)") 2) "vu-upper-x86-every-best.lisp")
  (%cache-write (plan-set-file dir what) (search-cache-text found))
  (set-check "a set reads back as what was written" (same-plans-p (plan-set-read what) found) t)
  (let* ((x (list 1 "s")) (y (list 1 "s")) (one (list x x '(z (1 "s")))) (two (list x y (list 'z y))))
    (set-check "equal plans have one text, whatever lists they share"
               (list (string= (search-cache-text one) (search-cache-text two)) (equal (equal-lists-once one) one)
                     (string= (search-cache-text (equal-lists-once one)) (search-cache-text (equal-lists-once two))))
               '(nil t t)))
  (set-check "a search that the set has no file of" (plan-set-read "another") nil)
  ;; of a commit where a symbol had another home (#5098)
  (%cache-write (plan-set-file dir "unreadable") "(((isa.mips::addu (1 core:no-such-symbol))))")
  (set-check "a file with a symbol that this tree has not is left out, and is no error" (plan-set-read "unreadable") nil)
  (let ((held (plan-set-held (plan-set-read what) names check 60)))
    (set-check "every plan holds" (mapcar #'first held) (mapcar #'first (car found)))
    (set-check "and is the plan found" (same-plans-p (loop for h in held append (second h)) (car found)) t))
  (flet ((held (set) (mapcar #'first (plan-set-held set names check 60)))
         (tile (from to) (lambda (e) (subst (intern to :isa.x86) (intern from :isa.x86) e))))
    (set-check "a plan that adds where the instruction subtracts is not used"
               (held (spoil found 'isa.mips::psubuw (tile "VPSUBD.XMM.XMM.XMM/M128~2" "VPADDD.XMM.XMM.XMM/M128~2")))
               '(isa.mips::addu isa.mips::and isa.mips::lui isa.mips::sll))
    (set-check "nor one with a tile that the host has not"
               (held (spoil found 'isa.mips::addu (tile "ADD.R/M32.R32" "NO-SUCH-TILE")))
               '(isa.mips::and isa.mips::lui isa.mips::sll isa.mips::psubuw))
    (set-check "nor what is no plan: its error is not the build's"
               (held (spoil found 'isa.mips::and (lambda (e) (list (first e) '(1 :no-plan)))))
               '(isa.mips::addu isa.mips::lui isa.mips::sll isa.mips::psubuw)))
  ;; the whole way, with a search cache: a kept proof has the set's own words for the instruction in its name. The clock is in
  ;; the prices, which no proof reads, so that an earlier run of this test has kept none of them
  (let* ((now (get-internal-real-time))
         (priced (lambda (set names n)
                   (dolist (name names set)
                     (setq set (spoil set name (lambda (e) (list* (first e) (cons (+ n (first (second e))) (rest (second e))) (cddr e))))))))
         (taken (lambda (set) (%cache-write (plan-set-file dir what) (search-cache-text set)) (auto-pair-plans what isa host :names names)))
         (one (funcall priced found names now)) (two (funcall priced one '(isa.mips::lui) 1))
         (without (lambda (set name) (cons (remove-if (lambda (e) (eq (first e) name)) (car set)) (cdr set))))
         (three (spoil (funcall without two 'isa.mips::sll) 'isa.mips::and (lambda (e) (list (first e) (list now :no-plan)))))
         (none (list 'isa.mips::lui (format nil "no covering ~D" now)))
         (plan-of (lambda (r name) (assoc name (car r)))))
    (set-check "a set's plans, each proved" (same-plans-p (funcall taken one) one) t)
    (set-check "the next set has one other plan: that one is proved, four are kept" (same-plans-p (funcall taken two) two) t)
    (let ((r (funcall taken three)))
      (set-check "one that does not hold and one that the set does not name have the plans of a search, kept by it"
                 (loop for n in '(isa.mips::and isa.mips::sll) collect (same-plans-p (funcall plan-of r n) (funcall plan-of found n))) '(t t))
      (set-check "and the others the set's" (loop for n in '(isa.mips::addu isa.mips::lui isa.mips::psubuw)
                                                  collect (same-plans-p (funcall plan-of r n) (funcall plan-of two n))) '(t t t)))
    (%cache-write (plan-set-file dir what) (format nil "(((isa.mips::addu (~D core:no-such-symbol))))" now))
    (set-check "a set that cannot be read: the plans of a search" (same-plans-p (auto-pair-plans what isa host :names names) found) t)
    (let ((r (funcall taken (cons (car (funcall without two 'isa.mips::lui)) (list none)))))
      (set-check "one that the set says has no plan has none, with the set's reason" (list (funcall plan-of r 'isa.mips::lui) (equal (cdr r) (list none)))
                 '(nil t))))
  ;; #6123: plan-set-held reports failing instruction names and reasons
  (multiple-value-bind (held failed)
      (plan-set-held (spoil found 'isa.mips::addu (lambda (e) (subst (intern "NO-SUCH-TILE" :isa.x86) (intern "ADD.R/M32.R32" :isa.x86) e)))
                     names check 60)
    (declare (ignore held))
    (set-check "plan-set-held names failing instructions with reasons"
               (list (mapcar #'car failed) (and (stringp (cdar failed)) (> (length (cdar failed)) 0)))
               '((isa.mips::addu) t)))
  ;; #6123: store-static-test skips compound static-leaf masks (e.g. DEST bit-mask blends)
  ;; while still splitting plain field tests and compound tests with dynamic branches
  (let ((fs '((bc . 2) (dest . 4))))
    (set-check "store-static-test skips compound static-leaf mask"
               (store-static-test '(logior (if (= (ldb (byte 1 (- 3 0)) dest) 1) 4294967295 0) (:reg a)) fs)
               nil)
    (set-check "store-static-test still splits plain field mask"
               (store-static-test '(logior (if (= bc 0) 1 2) (:reg a)) fs)
               '(= bc 0))
    (set-check "store-static-test still splits compound test with dynamic branches"
               (store-static-test '(logior (if (= (ldb (byte 1 0) dest) 1) (:reg a) (:reg b)) 0) fs)
               '(= (ldb (byte 1 0) dest) 1)))
  ;; #6123: assume-implies-p matches stronger conjunctions for *prove-write-memo* reuse
  ;; while preserving nested NIL inside (and ...) as a false conjunct
  (set-check "assume-implies-p matches superset conjunctions"
             (list (core::assume-implies-p '(and (not (= fs 0)) (not (= ft 0))) '(not (= fs 0)))
                   (core::assume-implies-p '(not (= fs 0)) '(and (not (= fs 0)) (not (= ft 0))))
                   (core::assume-implies-p '(not (= fs 0)) nil)
                   (core::assume-implies-p '(and) '(and nil))
                   (core::assume-implies-p '(not (= fs 0)) '(and (not (= fs 0)) nil)))
             '(t nil t nil nil))
  ;; #6123: *prove-write-memo* isolates proofs across distinct host float modes
  (let ((*prove-write-memo* (make-hash-table :test #'equal))
        (h-rz (list :mode '(:round :zero) :operand (lambda (k h) (declare (ignore k)) h) :tiles (lambda () nil)))
        (h-rn (list :mode nil :operand (lambda (k h) (declare (ignore k)) h) :tiles (lambda () nil))))
    (setf (gethash (list '(:gpr isa.mips::rd) 0 '(:leaf 1) nil '(:round :zero)) *prove-write-memo*)
          (list (cons nil '(:proved))))
    (set-check "prove-write memo isolates host float modes"
               (list (car (prove-write '(:gpr isa.mips::rd) 0 '(:leaf 1) :host h-rz :isa 'isa.mips::r5900))
                     (eq (car (prove-write '(:gpr isa.mips::rd) 0 '(:leaf 1) :host h-rn :isa 'isa.mips::r5900)) :proved))
               '(:proved nil)))
  ;; Delta-feature tile filter: zero re-searches when host features are a subset of the plan set's
  ;; baseline; when :pclmulqdq is in delta, only clmul/crc32-eligible partial/refused entries
  ;; re-search (unrelated partial/refused entries and fully covered entries stay untouched), and
  ;; upgraded entries bypass the baseline plan-set cache key (file-of receives nil).
  (let* ((v4-feats '(:sse :sse2 :sse3 :ssse3 :sse4-1 :sse4-2 :popcnt :cx16
                     :avx :avx2 :bmi1 :bmi2 :f16c :fma :lzcnt :movbe :xsave
                     :avx512f :avx512bw :avx512cd :avx512dq :avx512vl))
         (v4-pclmul (cons :pclmulqdq v4-feats))
         (sub-model (list :role :host :isa 'isa.x86::x86 :features v4-feats))
         (ext-model (list :role :host :isa 'isa.x86::x86 :features v4-pclmul))
         (dops-sub (plan-set-delta-new-ops sub-model v4-feats))
         (dops-ext (plan-set-delta-new-ops ext-model v4-feats)))
    ;; Register a tiny synthetic guest ISA with two IEEE CRC32-LE instructions (eligible for clmul)
    ;; and one fully covered IEEE CRC32-LE instruction, leaving isa.mips::lui / isa.mips::sll as unrelated.
    (core::register-insn 'isa.mips::r5900 'mock-crc-part "00000000000000000000000000000001" nil nil
                         '((crc32-le 0 0 32 #xEDB88320)) nil nil)
    (core::register-insn 'isa.mips::r5900 'mock-crc-none "00000000000000000000000000000010" nil nil
                         '((crc32-le 0 0 64 #xEDB88320)) nil nil)
    (core::register-insn 'isa.mips::r5900 'mock-crc-full "00000000000000000000000000000011" nil nil
                         '((crc32-le 0 0 32 #xEDB88320)) nil nil)
    (let* ((full-entry '(isa.mips::addu (1 nil nil)))
           (crc-full-entry '(mock-crc-full (1 nil nil)))
           (unrel-part '(isa.mips::lui (0 ((= isa.mips::rt 0)) nil)))
           (crc-part '(mock-crc-part (0 ((= isa.mips::rt 0)) nil)))
           (mock-set (cons (list full-entry crc-full-entry unrel-part crc-part)
                           '((isa.mips::lui "partial: no covering of one of its cases")
                             (isa.mips::sll "no covering: unrelated refusal")
                             (mock-crc-part "partial: no covering of one of its cases")
                             (mock-crc-none "no covering: missing clmul"))))
           (mock-names '(isa.mips::addu mock-crc-full isa.mips::lui isa.mips::sll mock-crc-part mock-crc-none))
           (mock-chk (lambda (e) (list (first e) (cdr e) nil nil)))
           (mock-file (lambda (n from) (declare (ignore n from)) nil)))
      (set-check "plan-set-extra-features-p detects subset vs extra host features"
                 (list (plan-set-extra-features-p '(:a :b) nil)
                       (plan-set-extra-features-p '(:a :b) '(:a :b))
                       (plan-set-extra-features-p '(:a) '(:a :b))
                       (plan-set-extra-features-p '(:a :b :c) '(:a :b))
                       (plan-set-extra-features-p '(:a) :none)
                       (plan-set-extra-features-p :all '(:a :b)))
                 '(nil nil nil t t t))
      (set-check "plan-set-delta-new-ops derives clmul for :pclmulqdq delta and nil for empty delta"
                 (list (null dops-sub)
                       (and (hash-table-p dops-ext) (gethash 'core:clmul dops-ext) t)
                       (plan-set-insn-eligible-p 'mock-crc-part dops-ext)
                       (plan-set-insn-eligible-p 'isa.mips::lui dops-ext))
                 '(t t t nil))
      (set-check "plan-set-holds keeps unrelated partial and full entries, drops only eligible partial entry"
                 (list (not (null (plan-set-holds mock-set crc-part (funcall mock-chk crc-part) dops-sub)))
                       (not (null (plan-set-holds mock-set unrel-part (funcall mock-chk unrel-part) dops-ext)))
                       (not (null (plan-set-holds mock-set crc-part (funcall mock-chk crc-part) dops-ext)))
                       (not (null (plan-set-holds mock-set crc-full-entry (funcall mock-chk crc-full-entry) dops-ext))))
                 '(t t nil t))
      ;; Subset host features (CI baseline): 0 re-searches
      (let* ((core::*models* (cons (cons 'mock-host sub-model) core::*models*))
             (*plan-set-features* v4-feats)
             (searched-sub nil))
        (plan-set-plans "mock-sub" mock-set mock-names 60 mock-file mock-chk
                        (lambda (todo) (setq searched-sub todo) (cons nil nil)))
        (set-check "plan-set-plans triggers 0 re-searches when host features are a subset of plan-set features"
                   searched-sub nil))
      ;; Extra host features (:pclmulqdq in delta): re-searches ONLY crc32/clmul partial+refused,
      ;; leaves unrelated partial/refused and fully covered entries untouched, and passes nil from to file-of
      (let* ((core::*models* (cons (cons 'mock-host ext-model) core::*models*))
             (*plan-set-features* v4-feats)
             (searched-ext nil)
             (key-froms nil))
        (plan-set-plans "mock-ext" mock-set mock-names 60
                        (lambda (n from) (push (cons n (not (null from))) key-froms) nil)
                        mock-chk
                        (lambda (todo)
                          (setq searched-ext todo)
                          (cons (loop for n in todo collect (list n '(2 nil nil))) nil)))
        (set-check "plan-set-plans re-searches only delta-eligible partial and refused entries"
                   searched-ext '(mock-crc-part mock-crc-none))
        (set-check "plan-set-plans bypasses baseline cache key only for upgraded entries"
                   (list (cdr (assoc 'isa.mips::addu key-froms))
                         (cdr (assoc 'isa.mips::lui key-froms))
                         (cdr (assoc 'mock-crc-full key-froms))
                         (cdr (assoc 'mock-crc-part key-froms))
                         (cdr (assoc 'mock-crc-none key-froms)))
                   '(t t t nil nil))))))
