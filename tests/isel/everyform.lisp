;;;; everyform.lisp - each form of an instruction that has a meaning has a case of the front's, or is in the refusal.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tests/core/nisa.lisp's ISA with nine instructions whose forms take two or three fields together, and
;;;; one of the A64's. GUEST-FRONT asked one changed field at a time: a form of two was interpreted, and nothing said
;;;; so (#6604).
;;;;  - VEC as the A64's vectors: SZ 1 with Q 0 is undefined, SZ 1 with Q 1 two doubles.
;;;;  - REC as the PowerPC's OE and RC: each has a meaning alone, both together one more.
;;;;  - DEP: A 1 is undefined but with B 1, and there C tells two more forms apart, which no other case names.
;;;;  - UND: undefined where A is 1 and B 0, whatever C and D say. The first such form that raises answers for the other
;;;;    three: the front does not ask them.
;;;;  - GAP: as VEC, but no source says what Q 1 with SZ 1 does. It has no case, and the refusal names it.
;;;;  - CNT: as VEC, a store, and N says how many bytes: the front plans each N alone (its split fields). N 3 does not read
;;;;    Q and SZ, and that case is none for the form of both at another N.
;;;;  - TWI: H is a value alone, so H 1 has the effects of H 0 and is no case of its own, though a name in them is
;;;;    another one.
;;;;  - CYC, SEL: N 1 raises with no test of N on the way: N chooses how often a loop goes round, or a number that is
;;;;    tested. Q 1 has a meaning. The front took every form after N 1 for one that raises too, and said nothing.
;;;;  - PCK: OP is only an argument of an expanded helper function (DEFSEMANTICS), as AArch32's VMAX/VMIN:
;;;;    GUEST-GUARDS expands the call as GUEST-EFFECTS does, so OP gets a guard and (OP 1, Q 1) is not skipped (#6630).
;;;; Then FNEG of the A64's vectors on WebAssembly, which negates two doubles in one instruction.

(in-package :core)

(definsn nrm vec "1111 rd:3 ra:3 q:1 sz:1 0100"
  (if (and (= sz 1) (= q 0)) (raise :illegal) (set-reg gpr rd (wrap 32 (+ (reg gpr ra) q (* 2 sz))))))
(definsn nrm rec "1111 rd:3 ra:3 oe:1 rc:1 0101"
  (when (= oe 1) (set-reg acc (reg gpr ra)))
  (when (= rc 1) (set-reg-field flags z 1))
  (set-reg gpr rd (reg gpr ra)))
(definsn nrm dep "1111 rd:3 a:1 b:1 c:1 .. 0110"
  (cond ((and (= a 1) (= b 0)) (raise :illegal))
        ((= a 0) (set-reg gpr rd 5))
        ((= c 0) (set-reg gpr rd 6))
        (t (set-reg acc 7))))
(definsn nrm und "1111 rd:3 a:1 b:1 c:1 d:1 . 1111"
  (cond ((and (= a 1) (= b 0)) (raise :illegal))
        ((= c 1) (set-reg acc 1))
        ((= d 1) (set-reg acc 2))
        (t (set-reg gpr rd 5))))
(definsn nrm gap "1111 rd:3 ra:3 q:1 sz:1 0111"
  (cond ((= sz 0) (set-reg gpr rd (wrap 32 (+ (reg gpr ra) q))))
        ((= q 0) (raise :illegal))
        (t (unsourced "[KEY]: what two doubles do is not said"))))
(definsn nrm cnt "1111 rd:3 n:2 . q:1 sz:1 1000"
  (cond ((= n 3) (set-mem 8 0 (wrap 8 (reg gpr rd))))
        ((and (= sz 1) (= q 0)) (raise :illegal))
        (t (set-mem 8 0 (wrap 8 (+ (reg gpr rd) q (* 2 sz)))) (when (= n 2) (set-mem 8 1 0)))))
(defmacro isel::set-twice (r x)
  "each byte of R := twice that of X, the byte under a name made anew at each expansion"
  (let ((b (gensym "B"))) `(set-reg gpr ,r (vmap 8 (lambda (,b) (wrap 8 (+ ,b ,b))) ,x))))
(definsn nrm twi "1111 rd:3 ra:3 h:1 s:1 1001"
  (if (= s 1) (isel::set-twice rd (reg gpr ra)) (isel::set-twice rd (wrap 32 (- (reg gpr ra) h)))))
(definsn nrm cyc "1111 rd:3 n:1 q:1 sz:1 . . 1010"
  (dotimes (k (nth-value n (values 0 1))) (raise :illegal))
  (set-mem 8 (nth-value q (values 0 1)) (wrap 8 (reg gpr rd))))
(definsn nrm sel "1111 rd:3 n:1 q:1 sz:1 . . 1011"
  (if (= (nth-value n (values 0 1)) 1) (raise :illegal))
  (set-mem 8 (nth-value q (values 0 1)) (wrap 8 (reg gpr rd))))
(defsemantics nrm nrm-pick ((x (unsigned-byte 32)) (y (unsigned-byte 32)) (hi (unsigned-byte 1)))
  (if (= hi 1) (wrap 32 (+ x y)) (wrap 32 (- x y))))
(definsn nrm pck "1111 rd:3 ra:3 op:1 q:1 1100"
  (set-reg gpr rd (nrm-pick cpu (reg gpr ra) (if (= q 1) 7 3) (- 1 op))))

(in-package :isel)

(defvar *asked* 0 "how many times a front asked for the effects of a form")
(let ((effects #'guest-effects))
  (setf (symbol-function 'guest-effects) (lambda (&rest args) (incf *asked*) (apply effects args))))

(defun every-form (name &rest keys)
  "the cases of instruction NAME of nrm, register 0 as RD left out, what its front lost and how many forms it asked"
  (let ((insn (find-insn 'core::nrm name)) (lost (list nil)))
    (format t "~(~A~{ ~S~}~):~%" name keys)
    (setq *asked* 0)
    (dolist (item (let ((*search-uncovered* lost) (*field-widths* (guest-field-widths 'core::nrm insn)))
                    (funcall (apply #'guest-front 'core::nrm nil keys) insn)))
      (unless (eql 0 (cdr (assoc 'core::rd (first item))))
        (format t "  case~{ ~(~A~)~}, guards~{ ~(~A~)~}~%"
                (remove-if (lambda (a) (member (car a) '(core::rd core::ra))) (first item))
                (remove-if-not (lambda (g)
                                 (mentions-p g '(core::n core::q core::sz core::oe core::rc core::a core::b core::c core::d
                                                 core::h core::s core::op)))
                               (funcall (third item))))))
    (format t "  lost: ~:[nothing~;~:*~(~S~)~]; asked ~D~%" (car lost) *asked*)))

(let ((*print-pretty* nil))
  (dolist (name '(core::vec core::rec core::dep core::und core::gap core::cnt core::twi core::cyc core::sel core::pck))
    (every-form name))
  ;; a caller that says what is combined gets no more cases, and is told
  (every-form 'core::vec :combine '((core::sz)))
  (multiple-value-bind (plans refusals) (guest-plans 'isa.a64::a64 (wasm-host) :names '(isa.a64::fneg-advsimd))
    (dolist (p plans)
      (format t "a64 ~(~A~): planned where~{ ~(~A~)~}~%  refusal: ~A~%" (first p) (mapcar #'second (rest p))
              (or (second (assoc (first p) refusals)) "none")))))
