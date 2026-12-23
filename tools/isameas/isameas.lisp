;;;; isameas.lisp - a CPU cost model measured on a core, from an ISA description's own encodings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ucas's tables (tools/costgen) have the cores that someone transcribed. A newer core (Zen 5 here) has
;;;; no rows there, and the cores of phones and consoles have few. This tool measures the latency and the
;;;; reciprocal throughput of each cost class of an ISA on a core, and writes a model from them. It lists
;;;; no instruction by hand: an ISA's file (x86.lisp, a64.lisp) gives, from its description, the forms of
;;;; each class with their operands, and their bytes from the description's encoder. This file is the
;;;; part that no ISA owns: the dependency chains, the kernels and the model. It runs in two steps under
;;;; ctil --eval, with the ISA's description, this file, the ISA's file and run.lisp loaded
;;;; (tools/isameas/README.md):
;;;;
;;;;   --set isameas=gen --set isameas-base=MODEL --set isameas-out=bench.c [--set isameas-abi=ABI]
;;;;       writes bench.c: for each form, a latency chain and a throughput block of its bytes, as kernels
;;;;       (code bytes) and a table of them (isameas.h). It is data only, for every system: a runner
;;;;       (harness.c on a POSIX system, Amberlith's cost probe elsewhere) makes the code executable,
;;;;       times it and isolates a form the core refuses;
;;;;   --set isameas=model --set isameas-base=MODEL --set isameas-in=results.lisp
;;;;     --set isameas-name=NAME --set isameas-doc=TEXT --set isameas-out=NAME.lisp
;;;;       writes the model: BASE's rows, with the latency and the reciprocal throughput that the run
;;;;       measured in place of BASE's, and the source :x.
;;;;
;;;; A form, as the ISA's file gives it (IM-FORM), has a class and a width of the ISA's cost model, a
;;;; destination (one register operand it writes, or none), its register sources in the description's
;;;; order, and whether it reads and writes the flags. The uops, the ports and the core's widths
;;;; (dispatch, ROB) stay BASE's: a timing does not give them.
;;;;
;;;; The latency chain: instruction K writes register A or B (K even or odd) and reads the other in its
;;;; first source of the destination's type, so that each instruction waits for the one before it. Its
;;;; other sources are two constant registers, never the same one twice (XOR A, B, B would be a zero
;;;; idiom that breaks the chain). A form with no such source and a read-write destination chains
;;;; through the destination. A :w destination does not, even when the body reads it to merge: the core
;;;; breaks that dependency (x86's VMOVD r32, xmm), so the chain would time the throughput. A form with
;;;; neither has no latency here. The throughput block: up to 12 destinations in turn, and only constant
;;;; sources. A form that both reads and writes the flags has no throughput here: the flags would chain it.
;;;;
;;;; The registers of each type: the ISA's file names the type's registers a kernel may use (its ABI's
;;;; fixed registers and the loop's counter left out), in order. The first four are the latency's A, B
;;;; and two constants; the throughput takes the first ones as destinations (12 at most, and two fewer
;;;; than there are) and the next two as its constants.
;;;;
;;;; A kernel is a function of the ISA's ABI (DEFABI, src/core/abi.lisp): k(iterations, constants), the
;;;; constants 64 bytes (16 floats of 1.0). The ISA's file writes its entry (the ABI's callee-saved
;;;; registers kept, the counter set, every register of each type set from the constants or to 1), the
;;;; loop's end (count down, branch back) and its exit. The loop starts on a 64-byte boundary of the
;;;; kernel, which the runner places on one. The reference kernel is the ISA's 1-cycle add in a chain:
;;;; the runner divides each time by its time, so a figure is in core cycles whatever the timer counts.

(defpackage :isameas
  (:use :cl :core)
  (:export #:define-im-target #:make-im-form #:im-form-class #:im-form-width #:im-form-name #:im-form-dest
           #:im-form-sources #:im-form-flags-rw #:im-form-native #:make-im-op #:im-op-id #:im-op-type
           #:im-op-access #:im-forms-of #:*im-forms-per-class* #:im-run))

(in-package :isameas)

(defstruct im-op
  id         ; the ISA's own operand (x86: the description's operand list; a64: the field's name)
  type       ; the register type: a symbol the ISA's pools name (gpr vec kreg vreg)
  access)    ; :r :w :rw

(defstruct im-form
  class width name
  dest       ; the IM-OP it writes, nil for none
  sources    ; the register IM-OPs it reads, in the description's order, the destination left out
  flags-rw   ; true when it reads and writes the flags
  native)    ; the ISA's own form

(defstruct im-target
  isa        ; the name it writes: "x86-64", "a64"
  package    ; the ISA's package, for the model file
  cost-isa   ; the model's :isa (:x86, :a64)
  abi        ; the default ABI of a kernel (DEFABI): sysv-x86-64, aapcs64
  forms      ; (lambda (base)) -> ((class width) form ...) ...: the measured forms (IM-FORMS-OF)
  pools      ; (lambda (abi)) -> ((type reg ...) ...): the registers a kernel may use, in order
  encode     ; (lambda (form plan)) -> the bytes of FORM with PLAN's registers ((im-op . number) ...)
  ref        ; (lambda ()) -> the form of the reference: a 1-cycle add whose destination it reads
  enter      ; (lambda (abi base)) -> the kernel's entry bytes
  loop-end   ; (lambda (abi distance)) -> the bytes that count down and branch back DISTANCE bytes: from the
             ;   loop's start to the end of these bytes
  exit       ; (lambda (abi base)) -> the exit's bytes
  nop        ; the bytes of a NOP: the padding to the loop's start
  classes)   ; (lambda (base)) -> the classes of BASE, in the order the model writes them

(defvar *im-target* nil "the ISA's IM-TARGET, which its file sets (DEFINE-IM-TARGET)")

(defmacro define-im-target (&rest args)
  `(setq *im-target* (make-im-target ,@args)))

(defparameter *im-forms-per-class* 3 "how many forms of a class and width are measured; the model takes the median")
(defparameter *im-lat-n* 64 "instructions in one pass of the latency loop")
(defparameter *im-tp-n* 60 "of the throughput loop: 12 destinations 5 times (5 x86 masks 12 times)")
(defparameter *im-tp-max* 12 "the most destinations of a throughput block")

;;; ---- registers --------------------------------------------------------------------------------

(defun im-pool (regs)
  "REGS (a type's registers a kernel may use, in order) as the plan reads them:
   ((A B C1 C2) (destinations C1 C2))"
  (let ((n (min *im-tp-max* (- (length regs) 2))))
    (list (subseq regs 0 4) (list (subseq regs 0 n) (nth n regs) (nth (+ n 1) regs)))))

(defvar *im-pools* nil "((type . pool) ...) of the run, IM-POOL's")

(defun im-type-pool (type)
  (or (cdr (assoc type *im-pools*))
      (error "isameas: the ISA gives no registers of type ~S" type)))

;;; ---- the chains -------------------------------------------------------------------------------

(defun im-plan (f mode k)
  "an alist (im-op . register number) for instruction K of MODE (:lat or :tp), or nil: no chain"
  (let* ((dest (im-form-dest f))
         (type (and dest (im-op-type dest)))
         (srcs (im-form-sources f))
         (same (remove-if-not (lambda (o) (eq (im-op-type o) type)) srcs))
         (regs (and dest (im-type-pool type)))
         (plan nil) (flip 0))
    (flet ((const (o)
             (let ((r (im-type-pool (im-op-type o))))
               (setq flip (- 1 flip))
               (if (= flip 1) (second (second r)) (third (second r))))))
      (ecase mode
        (:lat
         (unless dest (return-from im-plan nil))
         (let ((a (first (first regs))) (b (second (first regs))))
           (cond (same
                  (push (cons dest (if (evenp k) a b)) plan)
                  (push (cons (first same) (if (evenp k) b a)) plan)
                  (dolist (o (rest same))
                    (push (cons o (if (= (setq flip (- 1 flip)) 1) (third (first regs)) (fourth (first regs)))) plan)))
                 ((eq (im-op-access dest) :rw) (push (cons dest a) plan))
                 (t (return-from im-plan nil)))
           (dolist (o srcs) (unless (assoc o plan) (push (cons o (const o)) plan)))))
        (:tp
         (when dest
           (let ((ds (first (second regs))))
             (push (cons dest (nth (mod k (length ds)) ds)) plan)))
         (dolist (o srcs) (push (cons o (const o)) plan))))
      plan)))

(defun im-block (f mode n)
  "N instructions of MODE, as a list of byte lists; nil when F has no chain of MODE"
  (let ((out nil))
    (dotimes (k n (nreverse out))
      (let ((plan (im-plan f mode k)))
        (when (and (eq mode :lat) (null plan)) (return-from im-block nil))
        (push (funcall (im-target-encode *im-target*) f plan) out)))))

;;; ---- the kernels ------------------------------------------------------------------------------

(defun im-kernel (abi base body)
  "the bytes of a kernel that runs BODY (a list of byte lists) in its loop"
  (let* ((tg *im-target*)
         (code (copy-list (funcall (im-target-enter tg) abi base)))
         (loop-bytes (apply #'append (mapcar #'copy-list body)))
         (end nil))
    (loop while (/= 0 (mod (length code) 64))
          do (setq code (append code (copy-list (im-target-nop tg)))))
    ;; the branch back is measured to the end of its own bytes, whose size its distance may change
    (loop for size = 0 then (length end)
          do (setq end (funcall (im-target-loop-end tg) abi (+ (length loop-bytes) size)))
          until (= size (length end)))
    (append code loop-bytes end (copy-list (funcall (im-target-exit tg) abi base)))))

(defun im-write-bytes (s name bytes)
  (format s "static const unsigned char ~A[] = {" name)
  (let ((i 0))
    (dolist (b bytes)
      (when (= 0 (mod i 16)) (format s "~%  "))
      (format s "0x~(~2,'0X~)," b)
      (incf i)))
  (format s "~%};~%"))

(defun im-gen (base out abi)
  (let* ((tg *im-target*)
         (rows (funcall (im-target-forms tg) base))
         (forms (apply #'append (mapcar #'cdr rows)))
         (table nil))
    (setq *im-pools* (mapcar (lambda (p) (cons (car p) (im-pool (cdr p)))) (funcall (im-target-pools tg) abi)))
    (with-open-file (s out :direction :output :if-exists :supersede)
      (format s "/* generated by tools/isameas/isameas.lisp from the ~A description, base model ~(~A~), ABI ~(~A~): do not edit */~%"
              (im-target-isa tg) (string base) (string abi))
      (format s "#include \"isameas.h\"~%")
      (im-write-bytes s "im_ref" (im-kernel abi base (im-block (funcall (im-target-ref tg)) :lat *im-lat-n*)))
      (let ((i 0))
        (dolist (f forms)
          (let ((lat (im-block f :lat *im-lat-n*))
                (tp (and (not (im-form-flags-rw f)) (im-block f :tp *im-tp-n*))))
            (when lat (im-write-bytes s (format nil "im_lat_~D" i) (im-kernel abi base lat)))
            (when tp (im-write-bytes s (format nil "im_tp_~D" i) (im-kernel abi base tp)))
            (push (list f (and lat t) (and tp t)) table)
            (incf i))))
      (setq table (nreverse table))
      (format s "const struct isameas_kernel isameas_ref = {im_ref, sizeof im_ref, ~D};~%" *im-lat-n*)
      (format s "const struct isameas_form isameas_forms[] = {~%")
      (let ((i 0))
        (dolist (x table)
          (let ((f (first x)))
            (format s "  {\"~(~A~)\", \"~(~A~)\", \"~A\", ~A, ~A},~%"
                    (im-form-class f) (im-form-width f) (im-form-name f)
                    (if (second x) (format nil "{im_lat_~D, sizeof im_lat_~D, ~D}" i i *im-lat-n*) "{0, 0, 0}")
                    (if (third x) (format nil "{im_tp_~D, sizeof im_tp_~D, ~D}" i i *im-tp-n*) "{0, 0, 0}")))
          (incf i)))
      (format s "};~%const int isameas_nforms = ~D;~%" (length forms))
      (format s "const char isameas_isa[] = \"~A\";~%const char isameas_abi[] = \"~(~A~)\";~%"
              (im-target-isa tg) (string abi)))
    (format t "isameas: ~D forms of ~D classes and widths written to ~A~%" (length forms) (length rows) out)))

(defun im-forms-of (forms per-class)
  "((class width) form ...): up to PER-CLASS of FORMS (IM-FORMs, in the order to take them) of each class and width"
  (let ((out nil))
    (dolist (f forms)
      (let* ((class (im-form-class f)) (width (im-form-width f))
             (row (assoc-if (lambda (k) (and (eq (first k) class) (eq (second k) width))) out)))
        (cond ((null row) (push (list (list class width) f) out))
              ((< (length (cdr row)) per-class) (setf (cdr row) (append (cdr row) (list f)))))))
    (reverse out)))

;;; ---- the model --------------------------------------------------------------------------------

(defun im-median (l)
  (let* ((s (sort (copy-list l) #'<)) (n (length s)))
    (if (oddp n) (nth (floor n 2) s) (* 0.5 (+ (nth (- (floor n 2) 1) s) (nth (floor n 2) s))))))

(defun im-round (x)
  "X to 0.01, and to a whole number when it is within 0.05 of one"
  (let ((r (round x)))
    (if (< (abs (- x r)) 0.05) r (* 0.01 (round (* 100 x))))))

(defun im-num (x)
  (if (integerp x) (format nil "~D" x) (string-right-trim "." (string-right-trim "0" (format nil "~,2F" x)))))

(defun im-print (s x)
  "X as the model files write it: keywords and symbols in lower case, strings as they are"
  (cond ((null x) (format s "nil"))
        ((keywordp x) (format s ":~(~A~)" (symbol-name x)))
        ((symbolp x) (format s "~(~A~)" (symbol-name x)))
        ((stringp x) (format s "~S" x))
        ((numberp x) (format s "~A" (im-num x)))
        (t (format s "(")
           (let ((first t))
             (loop while (consp x)
                   do (unless first (format s " ")) (setq first nil) (im-print s (pop x)))
             (when x (format s " . ") (im-print s x))) ; a pair, as :FEATURE-ALIASES' are
           (format s ")"))))

(defun im-model (base in name doc out)
  "BASE's rows, with the median of IN's measurements of each class and width"
  (let* ((tg *im-target*)
         (m (find-cost-model base))
         (results (%read-file-forms in))
         (measured 0) (rows-out nil))
    ;; results: (class width "form" lat-or-nil tp-or-nil)
    (dolist (c (funcall (im-target-classes tg) base))
      (let ((widths (gethash c (core::costm-classes m))))
        (when widths
          (push (cons c (mapcar (lambda (w)
                                  (let* ((e (cdr w))
                                         (rs (remove-if-not (lambda (r) (and (eq (first r) c) (eq (second r) (car w)))) results))
                                         (lats (remove nil (mapcar #'fourth rs)))
                                         (tps (remove nil (mapcar #'fifth rs)))
                                         (lat (if lats (im-round (im-median lats)) (cost-lat e)))
                                         (tp (if tps (im-round (im-median tps)) (cost-rtp e))))
                                    (when (or lats tps) (incf measured))
                                    (list (car w) lat tp (cost-uops e) (cost-ports e)
                                          (cond ((and lats tps) :x) (lats :xl) (tps :xt) (t (cost-src e))))))
                                widths))
                rows-out))))
    (setq rows-out (nreverse rows-out))
    (with-open-file (s out :direction :output :if-exists :supersede)
      (format s ";;;; ~(~A~).lisp - ~A cost model ~(~A~), ~A (generated, do not edit).~%"
              name (im-target-isa tg) name doc)
      (format s ";;;; SPDX-License-Identifier: GPL-3.0-or-later~%;;;;~%")
      (format s ";;;; Generated by tools/isameas/isameas.lisp: ~(~A~)'s rows (~A), with the~%"
              base (or (%setting "isameas-base-file") "?"))
      (format s ";;;; latency and the reciprocal throughput measured on this host, from the description's own~%")
      (format s ";;;; encodings (tools/isameas/README.md), in place of its, in ~D of its ~D rows. Uops, ports and~%"
              measured (reduce #'+ (mapcar (lambda (r) (length (cdr r))) rows-out)))
      (format s ";;;; the core's widths stay ~(~A~)'s. Regenerate with the target isameas.~%;;;;~%" base)
      (format s ";;;; A row: (class (width latency reciprocal-throughput uops \"ports\" source) ...), cycles;~%")
      (format s ";;;; sources as in ~(~A~)'s, and, measured on this host by tools/isameas:~%" base)
      (format s ";;;;   :x   the latency and the reciprocal throughput~%")
      (format s ";;;;   :xl  the latency; the reciprocal throughput is ~(~A~)'s (a form that reads and writes the flags)~%" base)
      (format s ";;;;   :xt  the reciprocal throughput; the latency is ~(~A~)'s (no chain of one register type)~%~%" base)
      (format s "(in-package :~(~A~))~%~%" (im-target-package tg))
      (let ((props (copy-list (costm-props m))))
        (remf props :ucas)
        (setf (getf props :alias) (string-downcase (string name)))
        (format s "(defcostmodel ~(~A~) :isa ~(~S~) :role :cpu :unit :cycle~%  :doc ~S~%  :props "
                name (im-target-cost-isa tg) doc)
        (im-print s props)
        (format s "~%  :rows~%  ("))
      (let ((first t))
        (dolist (r rows-out)
          (unless first (format s "~%   "))
          (setq first nil)
          (format s "(")
          (im-print s (car r))
          (dolist (w (cdr r))
            (format s " ")
            (im-print s w))
          (format s ")")))
      (format s "))~%"))
    (format t "isameas: ~D of the rows measured, written to ~A~%" measured out)))

(defun im-run ()
  "the step that --set isameas= names, for the ISA whose file set *IM-TARGET*"
  (let* ((tg (or *im-target* (error "isameas: no ISA's file was loaded (x86.lisp, a64.lisp)")))
         (step (%setting "isameas"))
         (pkg (find-package (im-target-package tg)))
         (base (intern (string-upcase (%setting "isameas-base")) pkg))
         (abi (let ((a (%setting "isameas-abi"))) (if a (intern (string-upcase a) :core) (im-target-abi tg)))))
    (cond ((equal step "gen") (im-gen base (%setting "isameas-out") abi))
          ((equal step "model")
           (im-model base (%setting "isameas-in") (intern (string-upcase (%setting "isameas-name")) pkg)
                     (%setting "isameas-doc") (%setting "isameas-out")))
          (t (error "isameas: --set isameas=gen or isameas=model")))))
