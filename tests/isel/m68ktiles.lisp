;;;; 680x0 host tiles derived from src/isa/m68k DEFINSNs (src/isel/m68k.lisp):
;;;; checks semantic soundness (:body == :raw on concrete samples) and encode/decode round-trip
;;;; across m68020, m68000, and m68060 models.
(in-package :isel)

(defun m68k-tile-pure-p (tl)
  (and (eq (getf tl :rkind) :i64)
       (not (tree-has 'mem-read (getf tl :body)))
       (not (tree-has 'mem-read (getf tl :raw)))
       (not (tree-has :reg (getf tl :body)))
       (not (tree-has :reg (getf tl :raw)))))

(defun m68k-tile-sample-word (isa tl)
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

(defun check-m68k-model-tiles (isa)
  (let* ((ts (m68k-tiles isa))
         (all (isa-insn-list isa))
         (gw (m68k-gpr-width isa))
         (mask (1- (ash 1 gw)))
         (samples '(0 1 2 7 15 31 32 63 127 128 255 #x7FFF #x8000 #xFFFF
                    #x12345678 #x7FFFFFFF #x80000000 #xFFFFFFFF))
         (ccr-n (count-if (lambda (tl) (getf tl :clobbers)) ts))
         (sem-n 0)
         (sem-bad 0)
         (enc-bad 0))
    (loop for tl in ts for idx from 1
          do (when (m68k-tile-pure-p tl)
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
             (let* ((word (m68k-tile-sample-word isa tl))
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
                 (format t "ENC MISMATCH ~(~A~) ~(~A~) word=~4,'0X want=~S winners=~S~%"
                         isa (getf tl :op) word want winners))))
    (format t "~(~A~) tiles: ~D total (~D clobbering :ccr), gpr-width ~D~%"
            isa (length ts) ccr-n gw)
    (format t "~(~A~) soundness: ~D pure tiles checked, ~D semantic mismatches, ~D encode/decode mismatches~%"
            isa sem-n sem-bad enc-bad)))

(check-m68k-model-tiles 'isa.m68k::m68020)
(dolist (op '(isa.m68k::addl.ea.d isa.m68k::addb.ea.d isa.m68k::extl.d
              isa.m68k::swap.d isa.m68k::moveq.i.d isa.m68k::st.ea))
  (let ((tl (m68k-tile-of 'isa.m68k::m68020 op)))
    (format t "  ~(~A~) insn=~(~A~) tied=~S fixed=~(~S~) clobbers=~(~S~) body=~(~S~)~%"
            op (getf tl :insn) (getf tl :tied) (getf tl :fixed) (getf tl :clobbers) (getf tl :body))))

(check-m68k-model-tiles 'isa.m68k::m68000)
(check-m68k-model-tiles 'isa.m68k::m68060)
