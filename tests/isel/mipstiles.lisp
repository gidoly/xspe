;;;; MIPS host tiles derived from src/isa/mips DEFINSNs (src/isel/mips.lisp):
;;;; checks semantic soundness (:body == :raw on concrete samples) and encode/decode round-trip
;;;; across both 64-bit (r5900) and 32-bit (r3000a) MIPS models.
(in-package :isel)

(defun mips-tile-pure-p (tl)
  (and (eq (getf tl :rkind) :i64)
       (not (tree-has 'mem-read (getf tl :body)))
       (not (tree-has 'mem-read (getf tl :raw)))
       (not (tree-has :reg (getf tl :body)))
       (not (tree-has :reg (getf tl :raw)))))

(defun mips-tile-sample-word (isa tl)
  (let* ((insn (find-insn isa (getf tl :insn)))
         (w (insn-match insn))
         (dest (getf tl :dest))
         (fields (getf tl :fields))
         (fixed (getf tl :fixed))
         (okinds (getf tl :okinds))
         (set-fields nil))
    (flet ((put-field (f v)
             (let ((fi (find (symbol-name f) (insn-fields insn)
                             :key (lambda (x) (symbol-name (first x))) :test #'string=)))
               (unless fi (error "tile ~A: ~S has no field ~S" (getf tl :op) (getf tl :insn) f))
               (setq w (logior w (ash (logand v (1- (ash 1 (third fi)))) (second fi))))
               (push (symbol-name f) set-fields))))
      (when dest (put-field dest 1))
      (loop for f in fields for k in okinds for idx from 2
            unless (and dest (string= (symbol-name f) (symbol-name dest)))
              do (put-field f (if (consp k) 1 idx)))
      (loop for (f . v) in fixed do (put-field f v))
      (dolist (fi (insn-fields insn))
        (unless (member (symbol-name (first fi)) set-fields :test #'string=)
          (error "tile ~A: unset field ~S on ~S" (getf tl :op) (first fi) (getf tl :insn))))
      w)))

(defun check-mips-model-tiles (isa)
  (let* ((ts (mips-tiles isa))
         (all (isa-insn-list isa))
         (gw (mips-gpr-width isa))
         (mask (1- (ash 1 gw)))
         (samples '(0 1 2 7 15 31 32 63 #x7FFFFFFF #x80000000 #xFFFFFFFF
                    #x123456789ABCDEF0 #x7FFFFFFFFFFFFFFF #x8000000000000000 #xFFFFFFFFFFFFFFFF))
         (base-n (count-if-not (lambda (tl) (getf tl :fixed)) ts))
         (alias-n (count-if (lambda (tl) (getf tl :fixed)) ts))
         (sem-n 0)
         (sem-bad 0)
         (enc-bad 0))
    (loop for tl in ts for idx from 1
          do (when (mips-tile-pure-p tl)
               (incf sem-n)
               (let* ((params (getf tl :params))
                      (okinds (getf tl :okinds))
                      (raw-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap ,gw ,(getf tl :raw)))))
                      (body-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap ,gw ,(getf tl :body))))))
                 (dotimes (trial 8)
                   (let* ((vals (loop for k in okinds for j from 0
                                      collect (let ((v (nth (mod (+ trial (* 3 j) idx) (length samples)) samples)))
                                                (if (consp k)
                                                    (logand v (1- (ash 1 (second k))))
                                                    (logand v mask)))))
                          (r1 (apply raw-fn vals))
                          (r2 (apply body-fn vals)))
                     (unless (= r1 r2)
                       (incf sem-bad)
                       (format t "SEM MISMATCH ~(~A~) ~(~A~) vals=~S raw=~X body=~X~%"
                               isa (getf tl :op) vals r1 r2))))))
             (let* ((word (mips-tile-sample-word isa tl))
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
                 (format t "ENC MISMATCH ~(~A~) ~(~A~) word=~8,'0X want=~S winners=~S~%"
                         isa (getf tl :op) word want winners))))
    (format t "~(~A~) tiles: ~D total (~D base, ~D zero-reg aliases), gpr-width ~D~%"
            isa (length ts) base-n alias-n gw)
    (format t "~(~A~) soundness: ~D pure tiles checked, ~D semantic mismatches, ~D encode/decode mismatches~%"
            isa sem-n sem-bad enc-bad)))

(check-mips-model-tiles 'isa.mips::r5900)
(dolist (op '(isa.mips::addu isa.mips::subu/rs0 isa.mips::dsubu/rs0 isa.mips::nor/rt0
              isa.mips::addiu/rs0 isa.mips::ori/rs0 isa.mips::addu/rt0 isa.mips::sltu/rs0
              isa.mips::movn))
  (let ((tl (mips-tile-of 'isa.mips::r5900 op)))
    (format t "  ~(~A~) insn=~(~A~) tied=~S fixed=~(~S~) body=~(~S~)~%"
            op (getf tl :insn) (getf tl :tied) (getf tl :fixed) (getf tl :body))))

(check-mips-model-tiles 'isa.mips::r3000a)
(dolist (op '(isa.mips::addu isa.mips::subu/rs0 isa.mips::nor/rt0
              isa.mips::addiu/rs0 isa.mips::ori/rs0 isa.mips::sltu/rs0))
  (let ((tl (mips-tile-of 'isa.mips::r3000a op)))
    (format t "  ~(~A~) insn=~(~A~) tied=~S fixed=~(~S~) body=~(~S~)~%"
            op (getf tl :insn) (getf tl :tied) (getf tl :fixed) (getf tl :body))))
