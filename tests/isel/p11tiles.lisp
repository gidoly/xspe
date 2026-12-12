;;;; PDP-11 host tiles derived from src/isa/pdp11 DEFINSNs (src/isel/p11.lisp):
;;;; checks semantic soundness (:body == :raw on concrete 16-bit samples) and encoding round-trip
;;;; (every field assigned, encoded word decodes back to its exact DEFINSN as most-specific match).
(in-package :isel)

(defun p11-tile-sample-word (isa tl)
  (let* ((insn (find-insn isa (getf tl :insn)))
         (w (insn-match insn))
         (set-fields nil)
         (reg-idx 1))
    (flet ((put-field (f v)
             (let ((fi (find (symbol-name f) (insn-fields insn)
                             :key (lambda (x) (symbol-name (first x))) :test #'string=)))
               (unless fi (error "tile ~A: ~S has no field ~S" (getf tl :op) (getf tl :insn) f))
               (setq w (logior w (ash (logand v (1- (ash 1 (third fi)))) (second fi))))
               (push (symbol-name f) set-fields))))
      (dolist (fi (insn-fields insn))
        ;; mode 0 register specifier (< 8, /= 7) for ss/dd/r
        (let ((v (prog1 reg-idx (setq reg-idx (1+ (mod reg-idx 5))))))
          (put-field (first fi) v)))
      (dolist (fi (insn-fields insn))
        (unless (member (symbol-name (first fi)) set-fields :test #'string=)
          (error "tile ~A: unset field ~S on ~S" (getf tl :op) (first fi) (getf tl :insn))))
      w)))

(let ((samples '(0 1 2 7 15 31 #x007F #x0080 #x00FF #x1234 #x7FFF #x8000 #xFF00 #xFFFF)))
  (dolist (isa '(isa.pdp11::j11 isa.pdp11::lsi11 isa.pdp11::pdp1170))
    (let* ((ts (p11-tiles isa))
           (all (isa-insn-list isa))
           (sem-checked 0)
           (sem-bad 0)
           (enc-bad 0))
      (loop for tl in ts for idx from 1
            do (when (not (eq (getf tl :rkind) :effect))
                 (incf sem-checked)
                 (let* ((params (getf tl :params))
                        (okinds (getf tl :okinds))
                        (raw-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap 16 ,(getf tl :raw)))))
                        (body-fn (eval `(lambda ,params (declare (ignorable ,@params)) (wrap 16 ,(getf tl :body))))))
                   (dotimes (trial 8)
                     (let* ((vals (loop for k in okinds for j from 0
                                        collect (let ((v (nth (mod (+ trial (* 3 j) idx) (length samples)) samples)))
                                                  (if (consp k) (logand v (1- (ash 1 (second k)))) v))))
                            (r1 (apply raw-fn vals))
                            (r2 (apply body-fn vals)))
                       (unless (= r1 r2)
                         (incf sem-bad)
                         (format t "SEM MISMATCH ~(~A~) ~A vals=~S raw=~X body=~X~%"
                                 isa (getf tl :op) vals r1 r2))))))
               (let* ((word (p11-tile-sample-word isa tl))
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
                   (format t "ENC MISMATCH ~(~A~) ~A word=~4,'0X want=~S winners=~S~%"
                           isa (getf tl :op) word want winners))))
      (format t "PDP-11 ~(~A~) tiles: ~D total, gpr-width ~D~%"
              isa (length ts) (p11-gpr-width isa))
      (format t "  soundness: ~D tiles checked, ~D semantic mismatches, ~D encode/decode mismatches~%"
              sem-checked sem-bad enc-bad)))
  (dolist (op '(isa.pdp11::mov isa.pdp11::movb isa.pdp11::add isa.pdp11::sub
                isa.pdp11::bic isa.pdp11::bis isa.pdp11::clr isa.pdp11::com
                isa.pdp11::neg isa.pdp11::swab isa.pdp11::xor isa.pdp11::ash))
    (let ((tl (p11-tile-of 'isa.pdp11::j11 op)))
      (format t "  ~(~A~) insn=~(~A~) clobbers=~(~S~) body=~S~%"
              op (getf tl :insn) (getf tl :clobbers) (getf tl :body)))))
