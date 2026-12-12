;;;; 6502 host tiles derived from src/isa/m6502 DEFOP/DEFINSNs (src/isel/m65.lisp):
;;;; checks semantic soundness (:body == :raw on concrete 8-bit samples) and encoding round-trip
;;;; (every field assigned, encoded word decodes back to its exact DEFINSN as most-specific match).
(in-package :isel)

(defun m65-tile-sample-word (isa tl)
  (let* ((insn (find-insn isa (getf tl :insn)))
         (w (insn-match insn))
         (set-fields nil))
    (flet ((put-field (f v)
             (let ((fi (find (symbol-name f) (insn-fields insn)
                             :key (lambda (x) (symbol-name (first x))) :test #'string=)))
               (unless fi (error "tile ~A: ~S has no field ~S" (getf tl :op) (getf tl :insn) f))
               (setq w (logior w (ash (logand v (1- (ash 1 (third fi)))) (second fi))))
               (push (symbol-name f) set-fields))))
      (dolist (fi (insn-fields insn))
        (put-field (first fi) 1))
      (dolist (fi (insn-fields insn))
        (unless (member (symbol-name (first fi)) set-fields :test #'string=)
          (error "tile ~A: unset field ~S on ~S" (getf tl :op) (first fi) (getf tl :insn))))
      w)))

(defun m65-pure-eval-p (x)
  "T when X is a pure core expression without memory accesses"
  (cond ((atom x) (not (eq x :unknown)))
        ((eq (car x) 'quote) t)
        ((member (car x) '(:reg :rf :flag :slot :effect mem-read mem-write wmem-read wmem-write)) nil)
        (t (every #'m65-pure-eval-p (cdr x)))))

(let* ((model (m65-host-model))
       (isa (isa.m6502::m6502-model-isa model))
       (ts (m65-tiles model))
       (all (isa-insn-list isa))
       (samples '(0 1 2 7 15 31 #x7F #x80 #xAA #x55 #xFE #xFF))
       (sem-checked 0)
       (sem-bad 0)
       (enc-bad 0))
  (loop for tl in ts for idx from 1
        do (let ((raw (getf tl :raw))
                 (body (getf tl :body)))
             (when (and (not (eq (getf tl :rkind) :effect))
                        (m65-pure-eval-p raw) (m65-pure-eval-p body))
               (incf sem-checked)
               (let* ((params (getf tl :params))
                      (okinds (getf tl :okinds))
                      (raw-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap 8 ,raw))))
                      (body-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap 8 ,body)))))
                 (dotimes (trial 8)
                   (let* ((vals (loop for k in okinds for j from 0
                                      collect (let ((v (nth (mod (+ trial (* 3 j) idx) (length samples)) samples)))
                                                (if (consp k) (logand v (1- (ash 1 (second k)))) v))))
                          (r1 (apply raw-fn vals))
                          (r2 (apply body-fn vals)))
                     (unless (= r1 r2)
                       (incf sem-bad)
                       (format t "SEM MISMATCH ~A vals=~S raw=~X body=~X~%"
                               (getf tl :op) vals r1 r2)))))))
           (let* ((word (m65-tile-sample-word isa tl))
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
               (format t "ENC MISMATCH ~A word=~6,'0X want=~S winners=~S~%"
                       (getf tl :op) word want winners))))
  (format t "6502 ~(~A~) tiles: ~D total, gpr-width ~D~%"
          model (length ts) (m65-gpr-width model))
  (format t "  soundness: ~D pure tiles checked, ~D semantic mismatches, ~D encode/decode mismatches~%"
          sem-checked sem-bad enc-bad)
  (dolist (op '(isa.m6502::lda-imm isa.m6502::lda-zp isa.m6502::sta-abs
                isa.m6502::and-imm isa.m6502::ora-imm isa.m6502::eor-imm
                isa.m6502::asl-acc isa.m6502::lsr-acc isa.m6502::inx-imp
                isa.m6502::tax-imp isa.m6502::sbx-imm))
    (let ((tl (m65-tile-of op model)))
      (format t "  ~(~A~) rkind=~(~S~) insn=~(~A~) body=~S~%"
              op (getf tl :rkind) (getf tl :insn) (getf tl :body)))))
