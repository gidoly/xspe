;;;; crcplan.lisp - the carry-less multiplications and CRC-32 instructions of a host, by what they do, and their prices.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Architecture-neutral, in package :core (mirrors src/core/crypto/plan.lisp): looks in DEFINSN bodies for the core
;;;; primitives CLMUL (64-bit carryless product, directly or via a macro expanding to its 64-bit bit-XOR definition) and
;;;; CRC32-LE (reflected 32-bit CRC over 8/16/32/64 bits), and gates the forms by the model's features and instruction
;;;; costs (src/core/model.lisp, src/core/cost.lisp, src/core/portcost.lisp). AES-GCM's plan takes the first
;;;; (gcmplan.lisp); CRC-32 and GHASH alone are written in steps (crcstep.lisp).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(crc-tiles))

  (defun crc-norm-feature (f)
    "Canonical lower-case feature string with hyphens mapped to dots for model matching."
    (let* ((s (string-downcase (if (symbolp f) (symbol-name f) (string f))))
           (out (copy-seq s)))
      (dotimes (i (length out) out)
        (when (char= (char out i) #\-)
          (setf (char out i) #\.)))))

  (defun crc-feature-allowed-p (req features aliases)
    (let* ((aliased (cdr (assoc req aliases :test #'same-name-p)))
           (cand1 (crc-norm-feature req))
           (cand2 (and aliased (crc-norm-feature aliased))))
      (some (lambda (feat)
              (let ((nf (crc-norm-feature feat)))
                (or (string= nf cand1) (and cand2 (string= nf cand2)))))
            features)))

  (defun clmul64-expansion-p (form)
    "True when FORM is the 64-bit carryless-multiply bit-XOR sum
     (let ((x a) (y b)) (logxor (if (= (bit-at y 0) 1) (ash x 0) 0) ... (k = 0..63)))."
    (and (consp form) (eq (car form) 'let)
         (consp (second form)) (= (length (second form)) 2)
         (null (cdddr form))
         (let* ((b1 (first (second form)))
                (b2 (second (second form)))
                (vx (and (consp b1) (symbolp (car b1)) (car b1)))
                (vy (and (consp b2) (symbolp (car b2)) (car b2)))
                (body (third form)))
           (and vx vy (not (eq vx vy))
                (consp body) (eq (car body) 'logxor)
                (= (length (cdr body)) 64)
                (loop for term in (cdr body)
                      for k from 0
                      always (equal term `(if (= (bit-at ,vy ,k) 1) (ash ,vx ,k) 0)))))))

  (defun clmul64-macro-form-p (form)
    "True when FORM is a non-core macro call (op 64 a b) with non-literal operands A, B
     whose macroexpansion is the 64-bit carryless-multiply bit-XOR sum."
    (let ((op (car form)))
      (and (symbolp op)
           (not (eq op 'clmul))
           (= (length form) 4)
           (eql (second form) 64)
           (not (integerp (third form))) (not (keywordp (third form)))
           (not (integerp (fourth form))) (not (keywordp (fourth form)))
           (let ((pkg (symbol-package op)))
             (and pkg
                  (not (eq pkg (find-package :core)))
                  (not (eq pkg (find-package :common-lisp)))))
           (macro-function op)
           (clmul64-expansion-p (macroexpand-1 form)))))

  (defun crc-expandable-wrapper-p (form)
    "True when FORM is a non-core ISA macro taking only literal integer arguments
     (such as a parameterized instruction-body wrapper), safe to macroexpand without ISA context."
    (let ((head (car form)))
      (and (symbolp head)
           (let ((pkg (symbol-package head)))
             (and pkg
                  (not (eq pkg (find-package :core)))
                  (not (eq pkg (find-package :common-lisp)))))
           (macro-function head)
           (consp (cdr form))
           (every #'integerp (cdr form)))))

  (defun crc-walk-semantics (form depth clmul-fn crc-fn)
    "Walk FORM (expanding safe literal-argument ISA wrapper macros up to DEPTH), invoking
     CLMUL-FN for each 64-bit carryless multiply and CRC-FN with (bits poly) for each CRC32-LE."
    (when (and (consp form) (< depth 6))
      (let ((head (car form)))
        (cond
          ((eq head 'quote) nil)
          ((and (eq head 'clmul) (eql (second form) 64))
           (funcall clmul-fn))
          ((and (eq head 'crc32-le)
                (integerp (fourth form))
                (integerp (fifth form)))
           (funcall crc-fn (fourth form) (wrap 32 (fifth form))))
          ((clmul64-macro-form-p form)
           (funcall clmul-fn))
          ((crc-expandable-wrapper-p form)
           (let ((exp (macroexpand-1 form)))
             (when (and exp (not (eq exp form)))
               (crc-walk-semantics exp (+ depth 1) clmul-fn crc-fn))))
          (t
           (dolist (sub (cdr form))
             (crc-walk-semantics sub depth clmul-fn crc-fn)))))))

  (defun crc-insn-classify (insn)
    "Inspect INSN's semantic body -> (:clmul lanes) or (:crc32 max-bits poly bits-list) or NIL."
    (let ((clmul-count 0) (crc-specs nil))
      (dolist (f (insn-body insn))
        (crc-walk-semantics f 0
                            (lambda () (incf clmul-count))
                            (lambda (bits poly) (push (cons bits poly) crc-specs))))
      (cond
        ((plusp clmul-count)
         (list :clmul clmul-count))
        (crc-specs
         ;; Require a single polynomial across all branches of one instruction form.
         (let ((polys (remove-duplicates (mapcar #'cdr crc-specs))))
           (when (= (length polys) 1)
             (let* ((poly (first polys))
                    (widths (sort (remove-duplicates (mapcar #'car crc-specs)) #'<)))
               (list :crc32 (car (last widths)) poly widths)))))
        (t nil))))

  (defun crc-width-key (lanes)
    (case lanes (4 :z) (2 :y) (t :x)))

  (defun crc-resolve-price (model kind lanes costs)
    "Resolve (values (lat rtp uops) cost-class) for KIND (:clmul or :crc32) at LANES under MODEL."
    (let* ((width (crc-width-key lanes))
           (row (cdr (assoc kind costs)))
           (class (cond ((and row (keywordp (car row))) (car row))
                        ((and (null row) (find-cost-model model nil))
                         (if (eq kind :clmul) :clmul :crc))
                        (t nil)))
           (entry (and class (find-cost-model model nil)
                       (cost-class-entry model class width))))
      (cond
        (entry
         (values (list (cost-lat entry) (cost-rtp entry) (cost-uops entry)) class))
        ((and row (= (length row) 3) (every #'numberp row))
         (values row nil))
        (t (values nil nil)))))

  (defun crc-port-op (model class width &key fusible)
    "Resolve a normalized portcost op plist for CLASS at WIDTH on MODEL, or NIL if unavailable."
    (let ((entry (and class (find-cost-model model nil) (cost-class-entry model class width))))
      (cond
        ((and entry (cost-ports entry))
         (list :class class
               :lat (float (or (cost-lat entry) 1) 1.0d0)
               :rtp (float (or (cost-rtp entry) 1) 1.0d0)
               :uops (max 1 (round (or (cost-uops entry) 1)))
               :ports (cost-ports entry)
               :fusible fusible))
        (t
         (let ((op (and (fboundp 'model-port-op) (model-port-op model class width))))
           (when (and op (getf op :ports))
             (if fusible
                 (list* :fusible fusible op)
                 op)))))))

  (defun crc-port-op-list (model specs)
    "Expand SPECS of (count class width &optional fusible) into portcost op plists,
     or return NIL when MODEL lacks port data or any required class is missing."
    (when (and (fboundp 'model-port-caps) (model-port-caps model))
      (let ((out nil))
        (dolist (sp specs (nreverse out))
          (let* ((cnt (first sp))
                 (cls (second sp))
                 (w (third sp))
                 (fus (fourth sp))
                 (op (and (plusp cnt) (crc-port-op model cls w :fusible fus))))
            (when (plusp cnt)
              (unless op (return-from crc-port-op-list nil))
              (dotimes (i cnt)
                (declare (ignore i))
                (push op out))))))))

  (defun crc-tiles (target model)
    "Priced carryless-multiply and CRC-32 instruction forms discovered from TARGET's DEFINSN
     semantics under MODEL. Missing feature evidence, encoded size, or cost disqualifies a tile."
    (let* ((props (find-model model))
           (costs (getf props :crc-costs))
           (gate (getf props :requires-key))
           (features (getf props :features))
           (aliases (getf props :feature-aliases))
           (has-cost-model (and (find-cost-model model nil) t))
           (out nil))
      (when (and (or costs has-cost-model)
                 (same-name-p target (getf props :family)))
        (dolist (insn (isa-insn-list target))
          (let* ((facts (insn-props insn))
                 (info (and (not (getf facts :absent))
                            (not (getf facts :unread))
                            (crc-insn-classify insn))))
            (when (and info
                       (or (null gate)
                           (eq features :all)
                           (and (getf facts gate)
                                (every (lambda (req) (crc-feature-allowed-p req features aliases))
                                       (getf facts gate)))))
              (let* ((kind (first info))
                     (name (insn-name insn))
                     (bytes (isa-insn-bytes target name))
                     (lanes (if (eq kind :clmul) (second info) 1)))
                (multiple-value-bind (price cost-class) (crc-resolve-price model kind lanes costs)
                  (when (and bytes (plusp bytes) price (= (length price) 3)
                             (every #'numberp price))
                    (if (eq kind :clmul)
                        (push (list :kind :clmul :form name :lanes lanes :bits (* 128 lanes)
                                    :cost-class cost-class :bytes bytes
                                    :lat (first price) :rtp (second price) :uops (third price))
                              out)
                        (push (list :kind :crc32 :form name :step-bits (second info) :poly (third info)
                                    :widths (fourth info) :cost-class cost-class :bytes bytes
                                    :lat (first price) :rtp (second price) :uops (third price))
                              out)))))))))
      (nreverse out))))
