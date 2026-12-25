;; the Propeller 1 as a host (src/isel/prop1.lisp): the tiles from the semantics, each instruction covered by
;; them and its plan checked on random inputs, and our program covered, encoded from the tiles and run on
;; the cog model
(in-package :isel)

(defun p1h-probe ()
  (let ((tiles (prop1-tiles)) (*print-pretty* nil))
    (let ((add-tl (find 'isa.prop1::add tiles :key (lambda (tl) (getf tl :op)))))
      (unless (and add-tl
                   (member :clocks (getf add-tl :clobbers))
                   (member :wben (getf add-tl :clobbers))
                   (member :wbaddr (getf add-tl :clobbers))
                   (eql (cdr (assoc 'isa.prop1::con (getf add-tl :fixed))) 15)
                   (eq (getf add-tl :dest) 'isa.prop1::d))
        (error "prop1 add tile missing expected :clobbers/:fixed/:dest: ~S" add-tl)))
    (format t "~D tiles:~{ ~(~A~)~}~%" (length tiles) (mapcar (lambda (tl) (getf tl :op)) tiles))
    (let* ((ts (prop1-prop1-tilings)) (ok 0) (n 0))
      (dolist (x ts)
        (when (second x)
          (incf n)
          (let ((g (list (first x) 10 11)) (agree 0))
            (dotimes (k 16)
              (let ((regs (loop repeat 6 collect (p1h-rand))))
                (when (equal (p1h-run (list (isa-encode 'isa.prop1:prop1 (first x) :z 0 :c 0 :r 1 :i 0 :con 15 :d 10 :s 11))
                                      regs)
                             (p1h-run (list (apply #'isa-encode 'isa.prop1:prop1 (p1h-plan-insn (third x) g))) regs))
                  (incf agree))))
            (when (= agree 16) (incf ok)))))
      (format t "~D instructions with a tile's form, ~D covered, ~D of them run 16/16 as host code~%" (length ts) n ok)
      (format t "not covered:~{ ~(~A~)~}~%" (mapcar #'first (remove-if #'second ts))))))

;; our program: register to register instructions (D, S as cog addresses); each is covered by the tiles,
;; its plan's instruction encoded with WR, CON = always, and both run on the cog from the same registers
(defparameter *p1h-prog*
  '((isa.prop1::add 10 11) (isa.prop1::shl 10 12) (isa.prop1::xor 10 13) (isa.prop1::sub 14 10)
    (isa.prop1::andn 14 12) (isa.prop1::rol 14 12) (isa.prop1::neg 15 14) (isa.prop1::max 15 11)
    (isa.prop1::or 15 13)))

(defun p1h-plan-insn (plan g)
  "the host instruction of the one-tile PLAN, its register leaves the guest's D and S; a plan that is a
   leaf (the value of a register) is a MOV"
  (when (eq (car plan) :leaf)
    (return-from p1h-plan-insn
      (list 'isa.prop1::mov :z 0 :c 0 :r 1 :i 0 :con 15 :d (second g)
            :s (if (string= (symbol-name (second (second plan))) "D") (second g) (third g)))))
  (let ((tile (find (second plan) (prop1-tiles) :key (lambda (tl) (getf tl :op)))) (plist nil))
    (loop for p in (getf tile :params) for sp in (nthcdr 4 plan)
          do (let ((f (second (second sp))))
               (setq plist (list* (intern (symbol-name p) :keyword)
                                  (if (string= (symbol-name f) "D") (second g) (third g)) plist))))
    ;; D is the destination even where the value does not read it
    (unless (getf plist :d) (setq plist (list* :d (second g) plist)))
    (unless (getf plist :s) (setq plist (list* :s (third g) plist)))
    (list* (second plan) :z 0 :c 0 :r 1 :i 0 :con 15 plist)))

(defvar *p1h-rand* 777)
(defun p1h-rand () (setq *p1h-rand* (ldb (byte 32 0) (+ (* *p1h-rand* 1103515245) 12345))))

(defun p1h-run (words regs)
  "WORDS at 0, a halt after them, the registers 10..15 from REGS -> 10..15 after"
  (let ((cpu (isa.prop1:make-prop1)) (n (length words)))
    (loop for w in words for k from 0 do (setf (aref (isa.prop1:prop1-ram cpu) k) w))
    ;; the halt: JMP #n
    (setf (aref (isa.prop1:prop1-ram cpu) n) (isa-encode 'isa.prop1:prop1 'isa.prop1::jmpret
                                                         :z 0 :c 0 :r 0 :i 1 :con 15 :d 0 :s n))
    (loop for v in regs for k from 10 do (setf (aref (isa.prop1:prop1-ram cpu) k) v))
    (setf (isa.prop1:prop1-ir cpu) (aref (isa.prop1:prop1-ram cpu) 0))
    (isa.prop1:prop1-run cpu n 100)
    (loop for k from 10 to 15 collect (aref (isa.prop1:prop1-ram cpu) k))))

(defun p1h-program ()
  (let* ((tilings (prop1-prop1-tilings))
         (host (loop for g in *p1h-prog*
                     collect (let ((x (find (car g) tilings :key #'first)))
                               (unless (second x) (error "~S is not covered" (car g)))
                               (p1h-plan-insn (third x) g))))
         (guest (loop for g in *p1h-prog*
                      collect (first (isa.prop1:prop1-assemble 0 (list (list (intern (symbol-name (car g)) :isa.prop1)
                                                                          (second g) (third g)))))))
         (words (mapcar (lambda (h) (apply #'isa-encode 'isa.prop1:prop1 h)) host))
         (agree 0) (*print-pretty* nil))
    ;; the program's words: registers 10..15 are not the code (0..9)
    (format t "program: ~D instructions as host code:~{ ~(~A~)~}~%" (length host) (mapcar #'car host))
    (dotimes (k 32)
      (let ((regs (loop repeat 6 collect (p1h-rand))))
        (when (equal (p1h-run guest regs) (p1h-run words regs)) (incf agree))))
    (let ((one (p1h-run words '(100 5 3 #xFF00 1000 0))))
      (format t "from 100 5 3 ff00 1000 0: R10 ~X R14 ~X R15 ~X; ~D/32 runs agree~%"
              (nth 0 one) (nth 4 one) (nth 5 one) agree))))

(p1h-probe)
(p1h-program)
