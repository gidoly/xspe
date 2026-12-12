;;;; Alpha host tiles derived from src/isa/alpha DEFINSNs and DEFREGS :zero aliases (src/isel/alpha.lisp):
;;;; checks semantic soundness (:body == :raw on concrete samples) and encoding round-trip
;;;; (every field assigned, encoded word decodes back to its exact DEFINSN as most-specific match).
(in-package :isel)

(defun alpha-tile-sample-word (isa tl)
  (let* ((insn (find-insn isa (getf tl :insn)))
         (w (insn-match insn))
         (fixed (getf tl :fixed))
         (set-fields nil)
         (reg-idx 1))
    (flet ((put-field (f v)
             (let ((fi (find (symbol-name f) (insn-fields insn)
                             :key (lambda (x) (symbol-name (first x))) :test #'string=)))
               (unless fi (error "tile ~A: ~S has no field ~S" (getf tl :op) (getf tl :insn) f))
               (setq w (logior w (ash (logand v (1- (ash 1 (third fi)))) (second fi))))
               (push (symbol-name f) set-fields))))
      (loop for (f . v) in fixed do (put-field f v))
      (dolist (fi (insn-fields insn))
        (unless (member (symbol-name (first fi)) set-fields :test #'string=)
          (let ((v (if (= (third fi) 5) (prog1 reg-idx (incf reg-idx)) 1)))
            (put-field (first fi) v))))
      (dolist (fi (insn-fields insn))
        (unless (member (symbol-name (first fi)) set-fields :test #'string=)
          (error "tile ~A: unset field ~S on ~S" (getf tl :op) (first fi) (getf tl :insn))))
      w)))

(defun alpha-pure-eval-p (x)
  "T when X is a pure core expression without memory/state accesses or undefined values"
  (cond ((atom x) (not (eq x :unknown)))
        ((eq (car x) 'quote) t)
        ((member (car x) '(:reg :rf :flag :slot :effect mem-read mem-write wmem-read wmem-write undefined)) nil)
        (t (every #'alpha-pure-eval-p (cdr x)))))

(let ((samples '(0 1 2 7 15 31 32 63 #x7FFFFFFF #x80000000 #xFFFFFFFF
                 #x123456789ABCDEF0 #x7FFFFFFFFFFFFFFF #x8000000000000000 #xFFFFFFFFFFFFFFFF)))
  (dolist (isa '(isa.alpha::ev67 isa.alpha::ev56 isa.alpha::ev5 isa.alpha::ev4))
    (let* ((ts (alpha-tiles isa))
           (base-cnt (count-if-not (lambda (tl) (getf tl :fixed)) ts))
           (alias-cnt (count-if (lambda (tl) (getf tl :fixed)) ts))
           (all (isa-insn-list isa))
           (sem-checked 0)
           (sem-bad 0)
           (enc-bad 0))
      (loop for tl in ts for idx from 1
            do (let ((raw (getf tl :raw))
                     (body (getf tl :body)))
                 (when (and (not (eq (getf tl :rkind) :effect))
                            (alpha-pure-eval-p raw) (alpha-pure-eval-p body))
                   (incf sem-checked)
                   (let* ((params (getf tl :params))
                          (okinds (getf tl :okinds))
                          (raw-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap 64 ,raw))))
                          (body-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap 64 ,body)))))
                     (dotimes (trial 8)
                       (let* ((vals (loop for k in okinds for j from 0
                                          collect (let ((v (nth (mod (+ trial (* 3 j) idx) (length samples)) samples)))
                                                    (if (consp k) (logand v (1- (ash 1 (second k)))) v))))
                              (r1 (apply raw-fn vals))
                              (r2 (apply body-fn vals)))
                         (unless (= r1 r2)
                           (incf sem-bad)
                           (format t "SEM MISMATCH ~(~A~) ~A vals=~S raw=~X body=~X~%"
                                   isa (getf tl :op) vals r1 r2)))))))
               (let* ((word (alpha-tile-sample-word isa tl))
                      (want (getf tl :insn))
                      (matches (loop for i in all
                                     when (= (logand word (insn-mask i)) (insn-match i))
                                       collect i))
                      (best-pop (loop for i in matches maximize (logcount (insn-mask i))))
                      (winners (loop for i in matches
                                     when (= (logcount (insn-mask i)) best-pop)
                                       collect (insn-name i))))
                 (unless (and (= (length winners) 1) (eq (first winners) want))
                   (incf enc-bad)
                   (format t "ENC MISMATCH ~(~A~) ~A word=~8,'0X want=~S winners=~S~%"
                           isa (getf tl :op) word want winners))))
      (format t "Alpha ~(~A~) tiles: ~D total (~D base, ~D zero-reg aliases), gpr-width ~D~%"
              isa (length ts) base-cnt alias-cnt (alpha-gpr-width isa))
      (format t "  soundness: ~D pure tiles checked, ~D semantic mismatches, ~D encode/decode mismatches~%"
              sem-checked sem-bad enc-bad)))
  (dolist (op '(isa.alpha::addq isa.alpha::subq/ra31 isa.alpha::subl/ra31 isa.alpha::ornot/ra31
                isa.alpha::addl/ra31 isa.alpha::lda/rb31 isa.alpha::ldah/rb31 isa.alpha::cpysn/fa31))
    (let ((tl (alpha-tile-of 'isa.alpha::ev67 op)))
      (format t "  ~(~A~) insn=~(~A~) fixed=~(~S~) body=~S~%"
              op (getf tl :insn) (getf tl :fixed) (getf tl :body)))))
