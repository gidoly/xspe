;;;; AArch32 host tiles derived directly from src/isa/a32 DEFINSNs (src/isel/a32.lisp):
;;;; checks GPR width from DEFREGS, semantic soundness (:body == raw on concrete samples),
;;;; and encode/decode round-trip across A32, T32 and T16 on v7a and v5te.
(in-package :isel)

(defun a32-tile-sample-word (insn fixed)
  (let* ((w (insn-match insn))
         (reg-vals '(1 2 3 4 5 6 7))
         (ri 0)
         (set-fields nil))
    (dolist (fi (insn-fields insn))
      (let* ((f (first fi))
             (pos (second fi))
             (width (third fi))
             (fx (assoc f fixed))
             (val (cond (fx (cdr fx))
                        ((string= (symbol-name f) "COND") 14)
                        ((<= width 4)
                         (let ((v (nth (mod ri (length reg-vals)) reg-vals)))
                           (incf ri)
                           (logand v (1- (ash 1 width)))))
                        (t (logand 1 (1- (ash 1 width)))))))
        (setq w (logior w (ash (logand val (1- (ash 1 width))) pos)))
        (push (symbol-name f) set-fields)))
    (dolist (fi (insn-fields insn))
      (unless (member (symbol-name (first fi)) set-fields :test #'string=)
        (error "a32tiles: unset field ~S on ~S" (first fi) (insn-name insn))))
    w))

(defun a32-check-model (model set)
  (let* ((ts (a32-host-tiles model set))
         (w (host-gpr-width (first (a32-host-isas model set))))
         (samples '(0 1 2 7 15 31 32 63 #x7FFFFFFF #x80000000 #xFFFFFFFF #x12345678))
         (sem-checked 0)
         (sem-bad 0)
         (enc-bad 0))
    (loop for tl in ts for idx from 1
          do (multiple-value-bind (insn fixed) (a32-tile-form (getf tl :op))
               (unless insn
                 (incf enc-bad)
                 (format t "NO FORM ~A~%" (getf tl :op)))
               (when insn
                 ;; encode/decode round-trip
                 (let* ((isa (insn-isa insn))
                        (all (isa-insn-list isa))
                        (word (a32-tile-sample-word insn fixed))
                        (matches (loop for i in all
                                       when (= (logand word (insn-mask i)) (insn-match i))
                                         collect i))
                        (best-pop (loop for i in matches maximize (logcount (insn-mask i))))
                        (winners (loop for i in matches
                                       when (= (logcount (insn-mask i)) best-pop)
                                         collect (insn-name i))))
                   (unless (and (= (length winners) 1) (eq (first winners) (insn-name insn)))
                     (incf enc-bad)
                     (format t "ENC MISMATCH ~A (~A) word=~8,'0X want=~S winners=~S~%"
                             (getf tl :op) isa word (insn-name insn) winners)))
                 ;; semantic soundness for non-memory scalar tiles
                 (when (and (eq (getf tl :rkind) :i64)
                            (not (tree-has 'mem-read (getf tl :body))))
                   (let* ((regs (guest-register-fields insn))
                          (reg-assumes (remove-if-not (lambda (a) (member (car a) regs))
                                                      (guest-assumptions insn)))
                          (assume (append fixed reg-assumes)))
                     (multiple-value-bind (key raw-e) (a32-host-result insn assume)
                       (when key
                         (incf sem-checked)
                         (let* ((params (getf tl :params))
                                (okinds (getf tl :okinds))
                                (vars (loop for p in params for k in okinds
                                            when (eq k :i64) collect (cons (list :reg p) p)))
                                (raw (sublis vars raw-e :test #'equal))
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
                                 (format t "SEM MISMATCH ~A vals=~S raw=~X body=~X~%"
                                         (getf tl :op) vals r1 r2))))))))))))
    (format t "A32 ~(~A~) ~(~A~): ~D derived tiles (gpr-width ~D), ~D scalar checked: ~D semantic mismatches, ~D encode/decode mismatches~%"
            model set (length ts) w sem-checked sem-bad enc-bad)))

(let ((*print-pretty* nil))
  (a32-check-model 'isa.a32::v7a :arm)
  (a32-check-model 'isa.a32::v7a :thumb)
  (a32-check-model 'isa.a32::v5te :arm)
  (a32-check-model 'isa.a32::v5te :thumb))
