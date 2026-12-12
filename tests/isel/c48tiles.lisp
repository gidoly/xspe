;;;; CDC 48-bit host tiles derived directly from src/isa/cdc48 DEFINSNs (src/isel/c48.lisp):
;;;; checks GPR width from DEFREGS, semantic soundness (:body == raw on concrete samples),
;;;; and encode/decode round-trip via src/isa/cdc48/enc.lisp on cdc1604.
(in-package :isel)

(defun c48-check-isa (isa)
  (let* ((ts (c48-tiles isa))
         (all (isa-insn-list isa))
         (model (intern (symbol-name isa) :keyword))
         (w (host-gpr-width isa))
         (samples '(0 1 2 7 15 47 48 127 #x7FFF #x8000 #x7FFFFFFFFFFF #x800000000000 #xFFFFFFFFFFFF))
         (sem-checked 0)
         (sem-bad 0)
         (enc-bad 0))
    (loop for tl in ts for idx from 1
          do (let* ((op (getf tl :op))
                    (insn (find-insn isa op))
                    (enc (isa.cdc48::cdc48-encoder-name model op))
                    (assume (c48-assume insn))
                    (fvals (loop for fi in (insn-fields insn)
                                 for fx = (assoc (first fi) assume)
                                 collect (if fx (cdr fx) (logand 1 (1- (ash 1 (third fi)))))))
                    (word (apply enc fvals)))
               (if (= word isa.cdc48::+enc-refused+)
                   (progn (incf enc-bad) (format t "ENC REFUSED ~A/~A~%" isa op))
                   (let* ((matches (loop for i in all
                                         when (= (logand word (insn-mask i)) (insn-match i))
                                           collect i))
                          (best-pop (loop for i in matches maximize (logcount (insn-mask i))))
                          (winners (loop for i in matches
                                         when (= (logcount (insn-mask i)) best-pop)
                                           collect (insn-name i))))
                     (unless (and (= (length winners) 1) (eq (first winners) op))
                       (incf enc-bad)
                       (format t "ENC MISMATCH ~A/~A word=~6,'0X winners=~S~%" isa op word winners))))
               (when (and (member (getf tl :rkind) '(:a :q))
                          (not (tree-has 'le-mem (getf tl :body))))
                 (multiple-value-bind (key raw-e) (c48-insn-result insn)
                   (when key
                     (incf sem-checked)
                     (let* ((params (getf tl :params))
                            (okinds (getf tl :okinds))
                            (raw (sublis '(((:reg 0) . a) ((:reg 1) . q)) raw-e :test #'equal))
                            (raw-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap ,w ,raw))))
                            (body-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap ,w ,(getf tl :body))))))
                       (dotimes (trial 8)
                         (let* ((vals (loop for k in okinds for j from 0
                                            collect (let ((v (nth (mod (+ trial (* 3 j) idx) (length samples)) samples)))
                                                      (if (consp k) (logand v (1- (ash 1 (second k)))) v))))
                                (r1 (apply raw-fn vals))
                                (r2 (apply body-fn vals)))
                           (unless (= r1 r2)
                             (incf sem-bad)
                             (format t "SEM MISMATCH ~A/~A vals=~S raw=~X body=~X~%" isa op vals r1 r2))))))))))
    (format t "C48 ~(~A~): ~D derived tiles (gpr-width ~D), ~D scalar checked: ~D semantic mismatches, ~D encode/decode mismatches~%"
            isa (length ts) w sem-checked sem-bad enc-bad)))

(let ((*print-pretty* nil))
  (c48-check-isa 'isa.cdc48::cdc1604))
