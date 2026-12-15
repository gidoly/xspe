;; the F8 as a host (src/isel/f8.lisp, f8f8.lisp): each chip set's tiles, from its semantics; each
;; instruction of a guest chip set with a result in A covered by the host's tiles; then each plan as host
;; code: its tiles put into bytes by F8-ASSEMBLE (the encodings of ops.lisp) and run by the interpreter
;; from random states, against the guest instruction run from the same state. A must agree (W's flags
;; are the tiles' clobbers: not compared).
(in-package :isel)

(defvar *f8-seed* 12345)
(defun f8-rnd8 () (setq *f8-seed* (mod (+ (* *f8-seed* 1103515245) 12345) 2147483648)) (ldb (byte 8 16) *f8-seed*))

(defun f8-run-items (m a items)
  "A after ITEMS (assembled at 100) ran on model M from A, the steps one for each item"
  (let ((cpu (isa.f8:make-f8)))
    (loop for b in (isa.f8:f8-assemble #x100 items) for i from 0
          do (isa.f8:f8-poke cpu (+ #x100 i) b))
    (setf (isa.f8:f8-a cpu) a (isa.f8:f8-pc0 cpu) #x100)
    (setf (aref (isa.f8:f8-r cpu) 12) #x5C (aref (isa.f8:f8-r cpu) 13) #x13
          (aref (isa.f8:f8-r cpu) 14) #xE7 (aref (isa.f8:f8-r cpu) 15) #x2A)
    (dotimes (i (length items)) (funcall (isa.f8:f8-sym m 'step) cpu))
    (isa.f8:f8-a cpu)))

(let ((*print-pretty* nil))
  (dolist (h (isa.f8:f8-models))
    (let ((hisa (isa.f8:f8-model-isa h)))
      (format t "~(~A~) tiles:~{ ~(~A~)~}~%" h (mapcar (lambda (tl) (getf tl :op)) (f8-tiles hisa)))))
  (dolist (g (isa.f8:f8-models))
    (dolist (h (isa.f8:f8-models))
      (let ((ts (fixed-pair-tilings (isa.f8:f8-model-isa g) (f8-host (isa.f8:f8-model-isa h))
                                    :result #'f8-insn-result :target (constantly '(:gpr 0))
                                    :kind (constantly :a) :strategy :cover-or-egraph))
            (runs 0) (agree 0))
        (format t "~(~A -> ~A~)~%" g h)
        (dolist (x ts)
          (destructuring-bind (name cost plan &optional target) x
            (declare (ignore target))
            (when cost
              (let* ((insn (find-insn (isa.f8:f8-model-isa g) name))
                     (fields (remove-if-not #'symbolp (insn-asm insn)))
                     (code (f8-plan-code plan)))
                (format t " ~(~A~) [~D clocks]:~{ ~(~A~)~}~%" name cost code)
                (dotimes (k 16)
                  (let* ((a (f8-rnd8))
                         (vals (mapcar (lambda (f) (ldb (byte (third (find f (insn-fields insn) :key #'first)) 0)
                                                         (f8-rnd8)))
                                       fields))
                         (env (mapcar #'cons fields vals))
                         (host (mapcar (lambda (c) (cons (car c) (mapcar (lambda (o) (eval (sublis env o))) (cdr c))))
                                       code)))
                    (incf runs)
                    (when (= (f8-run-items g a (list (cons name vals))) (f8-run-items h a host))
                      (incf agree))))))))
        (format t " ~D covered of ~D with a result in A; ~D/~D runs agree~%"
                (count-if #'second ts) (length ts) agree runs)))))

;; our program: A <- not ((((A xor 5A) + 3) shl 1) and F0), five guest instructions. Their semantics
;; composed into one expression, covered by each host's tiles, assembled and run against the guest program
(defun f8-compose (isa items)
  "the value of A after ITEMS, as one expression of A"
  (let ((e '(:rf isa.f8::a)))
    (dolist (it items e)
      (let* ((insn (find-insn isa (car it)))
             (fields (remove-if-not #'symbolp (insn-asm insn)))
             (x (nth-value 1 (f8-insn-result insn))))
        (setq e (subst e '(:rf isa.f8::a) (sublis (mapcar #'cons fields (cdr it)) x) :test #'equal))))))

(let ((*print-pretty* nil)
      (prog '((isa.f8::xi #x5A) (isa.f8::ai 3) (isa.f8::sl1) (isa.f8::ni #xF0) (isa.f8::com))))
  (dolist (h (isa.f8:f8-models))
    (let* ((hisa (isa.f8:f8-model-isa h))
           (e (simp (f8-compose hisa prog))))
      (multiple-value-bind (cost plan)
          (with-isel-host ((f8-host hisa)) (cover e :a nil (make-hash-table :test 'equal)))
        (let ((code (f8-plan-code plan)) (agree 0))
          (dotimes (a 256)
            (when (= (f8-run-items h a prog) (f8-run-items h a code)) (incf agree)))
          (format t "program on ~(~A~): [~D clocks]~{ ~(~A~)~}, bytes~{ ~2,'0X~}; ~D/256 values of A agree~%"
                  h cost code (isa.f8:f8-assemble #x100 code) agree))))))
