;;;; JVM host tiles derived directly from src/isa/jvm DEFINSNs (src/isel/jvm.lisp):
;;;; checks semantic soundness (:body == :raw on concrete samples), O(1) tile lookup, and encoding
;;;; round-trip (every field assigned, encoded 48-bit word decodes back to its exact DEFINSN).
(in-package :isel)

(defun jvm-tile-sample-word (isa tl)
  (let* ((insn (find-insn isa (getf tl :insn)))
         (w (insn-match insn))
         (fields (getf tl :fields))
         (set-fields nil))
    (flet ((put-field (f v)
             (let ((fi (find (symbol-name f) (insn-fields insn)
                             :key (lambda (x) (symbol-name (first x))) :test #'string=)))
               (unless fi (error "tile ~A: ~S has no field ~S" (getf tl :op) (getf tl :insn) f))
               (setq w (logior w (ash (logand v (1- (ash 1 (third fi)))) (second fi))))
               (push (symbol-name f) set-fields))))
      (loop for f in fields for idx from 1
            do (put-field f (+ 2 idx)))
      (dolist (fi (insn-fields insn))
        (unless (member (symbol-name (first fi)) set-fields :test #'string=)
          (error "tile ~A: unset field ~S on ~S" (getf tl :op) (first fi) (getf tl :insn))))
      w)))

(defun jvm-dead-regs (x)
  "any (:reg r) still present in a tile's :raw (popped slots simplified away from :body, e.g. l2i)"
  (let ((regs nil))
    (labels ((walk (y)
               (cond ((atom y) nil)
                     ((eq (car y) 'quote) nil)
                     ((eq (car y) :reg) (pushnew (second y) regs))
                     (t (walk (car y)) (walk (cdr y))))))
      (walk x))
    (nreverse regs)))

(defun jvm-check-model (isa)
  (let* ((ts (jvm-tiles isa))
         (moves (jvm-moves isa))
         (all (isa-insn-list isa))
         (w (jvm-gpr-width isa))
         ;; sample values include small positive addresses (for mem-read/mem-write) and 32-bit edge values
         (samples '(0 1 2 7 15 31 32 64 #x100 #x7FFF #x8000 #xFFFF
                    #x3F800000 #x40000000 #x7FFFFFFF #x80000000 #xFFFFFFFF))
         (sem-bad 0)
         (enc-bad 0)
         (idx-bad 0))
    ;; seed a small memory region so mem-read in array tiles sees deterministic non-zero bytes
    (dotimes (i 512)
      (core:mem-write 8 i (logand (+ (* i 37) 13) #xFF)))
    (loop for tl in ts for idx from 1
          do (unless (eq (jvm-tile-of isa (getf tl :op)) tl)
               (incf idx-bad)
               (format t "LOOKUP MISMATCH ~A~%" (getf tl :op)))
             (let* ((params (getf tl :params))
                    (okinds (getf tl :okinds))
                    (raw (getf tl :raw))
                    (body (getf tl :body))
                    (traps (getf tl :traps))
                    (dead (jvm-dead-regs raw))
                    (dead-vars (mapcar (lambda (r) (cons (list :reg r) r)) dead))
                    (raw-clean (if dead (sublis dead-vars raw :test #'equal) raw))
                    (all-params (append params dead))
                    (all-okinds (append okinds (mapcar (lambda (r) (declare (ignore r)) :i64) dead)))
                    (trap-fns (mapcar (lambda (tr)
                                        (eval `(lambda ,all-params (declare (ignorable ,@all-params)) ,tr)))
                                      traps))
                    (store (eq (getf tl :rkind) :effect)))
               (if store
                   (let ((r-w (second raw-clean))
                         (b-w (second body))
                         (r-addr (eval `(lambda ,all-params (declare (ignorable ,@all-params)) (wrap 32 ,(third raw-clean)))))
                         (b-addr (eval `(lambda ,all-params (declare (ignorable ,@all-params)) (wrap 32 ,(third body)))))
                         (r-val (eval `(lambda ,all-params (declare (ignorable ,@all-params)) (wrap ,(second raw-clean) ,(fourth raw-clean)))))
                         (b-val (eval `(lambda ,all-params (declare (ignorable ,@all-params)) (wrap ,(second body) ,(fourth body))))))
                     (unless (= r-w b-w)
                       (incf sem-bad)
                       (format t "SEM WIDTH MISMATCH ~A raw=~D body=~D~%" (getf tl :op) r-w b-w))
                     (dotimes (trial 8)
                       (let* ((vals (loop for k in all-okinds for j from 0
                                          collect (let ((v (nth (mod (+ trial (* 3 j) idx) (length samples)) samples)))
                                                    (if (consp k) (logand v (1- (ash 1 (second k)))) v))))
                              (a1 (apply r-addr vals)) (a2 (apply b-addr vals))
                              (v1 (apply r-val vals)) (v2 (apply b-val vals)))
                         (unless (and (= a1 a2) (= v1 v2))
                           (incf sem-bad)
                           (format t "SEM STORE MISMATCH ~A vals=~S raw=(~X ~X) body=(~X ~X)~%"
                                   (getf tl :op) vals a1 v1 a2 v2)))))
                   (let ((raw-fn (eval `(lambda ,all-params (declare (ignorable ,@all-params)) (wrap ,w ,raw-clean))))
                         (body-fn (eval `(lambda ,all-params (declare (ignorable ,@all-params)) (wrap ,w ,body)))))
                     (dotimes (trial 8)
                       (let* ((vals (loop for k in all-okinds for j from 0
                                          collect (let ((v (nth (mod (+ trial (* 3 j) idx) (length samples)) samples)))
                                                    (if (consp k) (logand v (1- (ash 1 (second k)))) v)))))
                         ;; skip inputs that raise an arithmetic trap (e.g. idiv/irem with divisor 0)
                         (unless (and (member (getf tl :op) '(isa.jvm::idiv isa.jvm::irem))
                                      (some (lambda (tf) (/= 0 (apply tf vals))) trap-fns))
                           (let ((r1 (apply raw-fn vals))
                                 (r2 (apply body-fn vals)))
                             (unless (= r1 r2)
                               (incf sem-bad)
                               (format t "SEM MISMATCH ~A vals=~S raw=~X body=~X~%"
                                       (getf tl :op) vals r1 r2)))))))))
             (let* ((word (jvm-tile-sample-word isa tl))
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
                 (format t "ENC MISMATCH ~A word=~12,'0X want=~S winners=~S~%" (getf tl :op) word want winners))))
    (format t "JVM ~(~A~) tiles: ~D stack tiles, ~D local moves, gpr-width ~D~%"
            isa (length ts) (length moves) w)
    (format t "  soundness: ~D semantic mismatches, ~D encode/decode mismatches, ~D lookup mismatches~%"
            sem-bad enc-bad idx-bad)))

(jvm-check-model 'isa.jvm::se21)
(jvm-check-model 'isa.jvm::jdk102)
(dolist (op '(isa.jvm::iadd isa.jvm::idiv isa.jvm::ishr isa.jvm::bipush isa.jvm::sipush
              isa.jvm::iload isa.jvm::wide-iload isa.jvm::l2i isa.jvm::fadd
              isa.jvm::iaload isa.jvm::iastore isa.jvm::bastore isa.jvm::arraylength))
  (let ((tl (jvm-tile-of 'isa.jvm::se21 op)))
    (format t "  ~(~A~) insn=~(~A~) fields=~(~S~) pops=~D delta=~@D traps=~D body=~S~%"
            op (getf tl :insn) (getf tl :fields) (getf tl :pops) (getf tl :delta)
            (length (getf tl :traps)) (getf tl :body))))
