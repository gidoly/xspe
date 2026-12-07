;;;; cost.lisp - Direct3D 12 state-change cost model and build-time plan selector.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluates the cost of Direct3D 12 state transitions from the :cost and
;;;; :writes metadata attached by defdx12 and dx12-pipeline-writes. The host
;;;; cost hierarchy follows D3D12 hardware behavior:
;;;;   dynamic command-list state (:dynamic: viewports, scissors, topology, VBs, IBs, blend factor, stencil ref)
;;;;   < root / target / heap bindings (:bind)
;;;;   < monolithic PSO switch (:pipeline)
;;;;   < optional extended dynamic commands (:commands: List1/8/9)
;;;;   < render pass begin/end (:pass: List4)
;;;;   < data repack / rewrite (:data)
;;;;   < new PSO creation (:bake)
;;;;   < shader recompilation (:shader-key)

(in-package :isa.dx12)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *dx12-cost-classes*
    '((:dynamic    1)
      (:bind       2)
      (:pipeline   4)
      (:commands   8)
      (:draw       10)
      (:pass       20)
      (:data       50)
      (:bake       100)
      (:shader-key 200))
    "cost classes for Direct3D 12 state transitions, in ascending price order")

  (defvar *dx12-cost-hook* nil
    "nil, or a function (iface method class default-cost) -> cost")

  (defun dx12-cost-class (iface method)
    (let ((cmd (dx12-find-command iface method)))
      (or (getf (dx12c-sem cmd) :cost)
          (error "DX12 command ~A::~A has no :cost semantics" iface method))))

  (defun dx12-cost (iface method)
    (let* ((cls (dx12-cost-class iface method))
           (entry (assoc cls *dx12-cost-classes*)))
      (unless entry
        (error "unknown DX12 cost class ~S on ~A::~A (valid: ~{~S~^, ~})"
               cls iface method (mapcar #'car *dx12-cost-classes*)))
      (let ((base (second entry)))
        (if *dx12-cost-hook*
            (funcall *dx12-cost-hook* iface method cls base)
            base))))

  (defun dx12-class-price (cls)
    (let ((entry (assoc cls *dx12-cost-classes*)))
      (unless entry
        (error "unknown DX12 cost class ~S (valid: ~{~S~^, ~})"
               cls (mapcar #'car *dx12-cost-classes*)))
      (second entry)))

  (defun dx12-field-writers (group field)
    "every (iface method) command whose :writes includes (GROUP FIELD)"
    (let ((gf (list group field))
          (out nil))
      (dolist (cmd (dx12-sem-cmds))
        (when (member gf (getf (dx12c-sem cmd) :writes) :test #'equal)
          (push (list (dx12c-iface cmd) (dx12c-name cmd)) out)))
      (nreverse out)))

  (defun dx12-pipeline-field-p (gf)
    (not (null (member gf *dx12-pipeline-writes* :test #'equal))))

  (defun dx12-cmd-id (spec)
    (format nil "~A::~A" (first spec) (second spec)))

  (defun dx12-cmd-class (spec)
    (dx12-cost-class (first spec) (second spec)))

  (defun dx12-cmd-cost (spec)
    (dx12-cost (first spec) (second spec)))

  (defun dx12-command-allowed-p (spec allowed)
    (let ((cls (dx12-cmd-class spec)))
      (cond
        ((member cls '(:dynamic :bind :pass :draw)) t)
        ((eq cls :commands)
         (or (member spec allowed :test #'equal)
             (member (dx12-cmd-id spec) allowed :test #'string-equal)
             (member (second spec) allowed :test #'string-equal)))
        (t nil))))

  (defun dx12-state-change-plan (fields &key (pipeline-cached t) commands)
    "costed transition plan (:cost n :steps s :commands c) for changing FIELDS"
    (let ((cost 0)
          (steps nil)
          (cmds nil)
          (pso-added nil))
      (dolist (gf fields)
        (let* ((writers (remove-if-not (lambda (w) (dx12-command-allowed-p w commands))
                                       (dx12-field-writers (first gf) (second gf))))
               (dynamic-writers (remove-if (lambda (w) (eq (dx12-cmd-class w) :pass)) writers)))
          (cond
            (dynamic-writers
             (let ((best (first dynamic-writers))
                   (best-cost (dx12-cmd-cost (first dynamic-writers))))
               (dolist (w (cdr dynamic-writers))
                 (let ((c (dx12-cmd-cost w)))
                   (when (< c best-cost)
                     (setq best w best-cost c))))
               (unless (member best cmds :test #'equal)
                 (push best cmds)
                 (incf cost best-cost)
                 (pushnew (dx12-cmd-class best) steps))))
            ((dx12-pipeline-field-p gf)
             (unless pso-added
               (setq pso-added t)
               (let ((step (if pipeline-cached :pipeline :bake)))
                 (incf cost (dx12-class-price step))
                 (pushnew step steps))
               (pushnew '("ID3D12GraphicsCommandList" "SetPipelineState") cmds :test #'equal)))
            (writers
             (let ((best (first writers))
                   (best-cost (dx12-cmd-cost (first writers))))
               (unless (member best cmds :test #'equal)
                 (push best cmds)
                 (incf cost best-cost)
                 (pushnew (dx12-cmd-class best) steps))))
            ((eq (first gf) 'program)
             (incf cost (dx12-class-price :shader-key))
             (pushnew :shader-key steps))
            (t
             (incf cost (dx12-class-price :data))
             (pushnew :data steps)))))
      (list :cost cost :steps (nreverse steps) :commands (nreverse cmds))))

  ;; ---- core:gfx op planning ----

  (defun dx12-op-constant (form)
    (cond
      ((integerp form) form)
      ((and (consp form) (eq (car form) 'gfx-code))
       (eval form))
      (t :free)))

  (defun dx12-op-calls (op body)
    "collect argument lists for calls to OP's function inside BODY"
    (let ((fn (gop-fn op))
          (out nil))
      (labels ((walk (x)
                 (when (consp x)
                   (when (eq (car x) fn)
                     ;; Skip the leading gfx state argument.
                     (push (cddr x) out))
                   (mapc #'walk x))))
        (walk body))
      (nreverse out)))

  (defun dx12-find-gfx-op (name)
    (or (find name *gfx-ops* :key #'gop-name :test #'string-equal)
        (error "unknown core:gfx op ~S (known: ~{~S~^, ~})"
               name (mapcar #'gop-name *gfx-ops*))))

  (defun dx12-op-commands (name)
    "every (iface method fixed-plist) DX12 command that executes core:gfx op NAME"
    (let ((op (dx12-find-gfx-op name))
          (out nil))
      (dolist (cmd (dx12-sem-cmds))
        (let* ((sem (dx12c-sem cmd))
               (calls (dx12-op-calls op (getf sem :body))))
          (dolist (args calls)
            (let ((fixed (loop for p in (gop-params op)
                               for a in args
                               for v = (dx12-op-constant a)
                               unless (eq v :free)
                                 append (list (intern (symbol-name (first p)) :keyword) v))))
              (push (list (dx12c-iface cmd) (dx12c-name cmd) fixed) out)))))
      (nreverse out)))

  (defparameter *dx12-format-op-uses*
    '((texel . :texture)
      (vertex-element . :vertex)
      (write-back . :color))
    "core:gfx format op -> dx12-plan use")

  (defun dx12-format-op-plan (name format use)
    (declare (ignore name))
    (let* ((tf (texfmt-find format))
           (plan (and tf (dx12-plan tf use))))
      (if plan
          (list :cost (or (getf plan :cost) 1)
                :steps (list (list :format (getf plan :host) (getf plan :transform)))
                :commands nil
                :plan plan)
          (list :cost 1000 :steps (list (list :format nil :unsupported)) :commands nil :plan nil))))

  (defun dx12-plan-cost (iface method)
    (dx12-cost iface method))

  (defun dx12-fixed-match-p (fixed inputs values)
    "true when FIXED (from the gfx-op call) and optional INPUTS satisfy requested VALUES plist"
    (loop for (k v) on values by #'cddr
          always (let ((fv (getf fixed k :missing))
                       (iv (assoc k inputs :test #'string-equal)))
                   (cond
                     ((not (eq fv :missing)) (eql fv v))
                     (iv (member v (cdr iv) :test #'eql))
                     (t t)))))

  (defun dx12-op-plans (name &rest values)
    "ordered list of implementation plans for core:gfx op NAME with fixed VALUES"
    (let ((fmt-use (cdr (assoc name *dx12-format-op-uses* :test #'string-equal))))
      (if fmt-use
          (list (dx12-format-op-plan name (first values) fmt-use))
          (let ((plans nil))
            (dolist (entry (dx12-op-commands name))
              (destructuring-bind (iface method fixed) entry
                (let ((inputs (dx12-command-inputs iface method)))
                  (when (dx12-fixed-match-p fixed inputs values)
                    (push (list :cost (dx12-plan-cost iface method)
                                :steps (list (dx12-cost-class iface method))
                                :commands (list (list iface method))
                                :fixed fixed)
                          plans)))))
            (sort plans #'< :key (lambda (p) (getf p :cost)))))))

  (defun dx12-op-plan (name &rest values)
    (first (apply #'dx12-op-plans name values)))

  (defun dx12-key-hash (key)
    "FNV-1a 32-bit hash matching host_dx12_on in tools/ctil/resolute/dx12/dx12.c"
    (let ((s (if (symbolp key) (string-downcase (symbol-name key)) key))
          (h #x811C9DC5))
      (loop for c across s do
        (setq h (logand (* (logxor h (char-code c)) #x01000193) #xFFFFFFFF)))
      h)))

(defmacro dx12-on (key)
  "1 when the D3D12 host enables KEY (a feature or command name), else 0"
  `(host-dx12-on ,(dx12-key-hash key)))

(defmacro dx12-op-case (op (&rest values) &body clauses)
  "pick the cheapest Direct3D 12 plan for core:gfx OP with VALUES fixed;
   clauses are ((\"IFACE\" \"METHOD\") form...) or (t form...)"
  (let* ((eval-values (loop for (k v) on values by #'cddr
                            append (list k (if (integerp v) v (eval v)))))
         (plans (apply #'dx12-op-plans op eval-values))
         (otherwise (cdr (assoc t clauses)))
         (named (remove t clauses :key #'car))
         (fallback (if otherwise `(progn ,@otherwise) nil)))
    (dolist (p (reverse plans) fallback)
      (let* ((cmds (getf p :commands))
             (matched (find-if (lambda (c) (member (car c) cmds :test #'equal)) named)))
        (when matched
          (let ((ext (remove-if-not (lambda (s) (eq (dx12-cmd-class s) :commands)) cmds)))
            (setq fallback
                  (if ext
                      `(if (and ,@(mapcar (lambda (s) `(/= (dx12-on ,(dx12-cmd-id s)) 0)) ext))
                           (progn ,@(cdr matched))
                           ,fallback)
                      `(progn ,@(cdr matched))))))))))
