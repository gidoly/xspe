;;;; cost.lisp - Metal 4 command cost model and state-change/operation planner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every Metal command has a cost class; *MTL-COST-CLASSES* gives each
;;;; class a relative cost (the unit is one dynamic encoder call):
;;;;
;;;;   :dynamic        setViewport/setScissorRect/setCullMode/... (1)
;;;;   :bind           setAddress/setArgumentTable/useResidencySet (2)
;;;;   :draw           drawPrimitives/drawIndexedPrimitives/dispatch (4)
;;;;   :other          argument table writes, residency setup (4)
;;;;   :depth-stencil  setDepthStencilState: cheap object bind, no shader recompile (6)
;;;;   :pipeline       setRenderPipelineState: full pipeline reload (25)
;;;;   :pass           renderCommandEncoderWithDescriptor:/endEncoding: TBDR pass restart (60)
;;;;   :ds-create      newDepthStencilStateWithDescriptor: lightweight state object (200)
;;;;   :create         newRenderPipelineState/newLibrary: shader compilation (100000)
;;;;
;;;; Because Metal separates MTLDepthStencilState from MTLRenderPipelineState,
;;;; changing depth/stencil state plans a :depth-stencil switch instead of a
;;;; render pipeline switch or shader recompilation.
;;;;
;;;; Apple M5 native calibration (scarletnx/ucas#653, tests/apple-m5):
;;;;   render single draw 11000.0 ns vs PSO+DSS switch+draw 182.4 ns (~60.3x,
;;;;   matching :pass 60); shader ALU/mem/simd rates live in cost/apple-m5.lisp.

(in-package :isa.mtl)

(defparameter *mtl-cost-classes*
  '((:dynamic . 1) (:bind . 2) (:draw . 4) (:other . 4)
    (:depth-stencil . 6) (:pipeline . 25) (:pass . 60)
    (:ds-create . 200) (:create . 100000)))

(defvar *mtl-cost-hook* nil "nil, or a function (proto selector class default-cost) -> cost")

(defun mtl-cost-class (proto selector)
  (let* ((c (mtl-find-command proto selector))
         (sel (mtlc-selector c)))
    (flet ((starts (s prefix)
             (and (>= (length s) (length prefix)) (string= prefix (subseq s 0 (length prefix))))))
      (or (getf (mtlc-sem c) :cost)
          (cond ((string= sel "setRenderPipelineState:") :pipeline)
                ((string= sel "setDepthStencilState:") :depth-stencil)
                ((or (starts sel "renderCommandEncoder") (string= sel "endEncoding")) :pass)
                ((or (starts sel "draw") (starts sel "dispatch")) :draw)
                ((starts sel "newDepthStencilState") :ds-create)
                ((starts sel "new") :create)
                ((starts sel "set") :dynamic)
                (t :other))))))

(defun mtl-cost (proto selector)
  "the relative cost of one call of Metal command (PROTO SELECTOR)"
  (let* ((c (mtl-find-command proto selector))
         (class (mtl-cost-class (mtlc-proto c) (mtlc-selector c)))
         (default (or (cdr (assoc class *mtl-cost-classes*)) 4)))
    (if *mtl-cost-hook*
        (funcall *mtl-cost-hook* (mtlc-proto c) (mtlc-selector c) class default)
        default)))

(defun mtl-field-writers (group field)
  "the Metal commands with semantics whose DEFMTL assigns (gs GROUP ... FIELD): ((proto selector) ...)"
  (let ((key (list (symbol-name group) (symbol-name field)))
        (out nil))
    (dolist (c *mtl-command-list* (nreverse out))
      (when (and (mtlc-sem c)
                 (member key (mapcar (lambda (w) (mapcar #'symbol-name w)) (getf (mtlc-sem c) :writes))
                         :test #'equal))
        (push (list (mtlc-proto c) (mtlc-selector c)) out)))))

(defun mtl-pipeline-field-p (gf)
  "does MTLRenderPipelineState creation bake field GF (group field)?"
  (member (mapcar #'symbol-name gf)
          (mapcar (lambda (w) (mapcar #'symbol-name w)) *mtl-pipeline-writes*)
          :test #'equal))

(defun mtl-depth-stencil-field-p (gf)
  "does MTLDepthStencilState creation bake field GF (group field)?"
  (member (mapcar #'symbol-name gf)
          (mapcar (lambda (w) (mapcar #'symbol-name w)) *mtl-depth-stencil-writes*)
          :test #'equal))

(defun mtl-cmd-cost (spec)
  (mtl-cost (first spec) (second spec)))

(defun mtl-cmd-class (spec)
  (mtl-cost-class (first spec) (second spec)))

(defun mtl-state-change-plan (fields &key (pipeline-cached t) (ds-cached t) commands)
  "FIELDS: ((group field) ...) that change; PIPELINE-CACHED / DS-CACHED: whether
   cached state objects exist; COMMANDS: optional list of allowed (proto selector)
   for :other commands. -> (:cost n :commands ((proto sel)...) :depth-stencil
   nil/:switch/:create :pipeline nil/:switch/:create :pass nil/:restart
   :shader-key (fields) :data (fields))."
  (let ((commands-out nil) (ds nil) (pipeline nil) (pass nil) (shader-key nil) (data nil))
    (dolist (gf fields)
      (let ((f (gfx-find-field (first gf) (second gf))))
        (unless (gff-cache f)
          (let* ((all (mtl-field-writers (first gf) (second gf)))
                 (writers (remove-if-not
                           (lambda (spec)
                             (let ((cls (mtl-cmd-class spec)))
                               (and (not (member cls '(:pipeline :depth-stencil :pass :create :ds-create)))
                                    (or (gff-binding f)
                                        (eq cls :dynamic)
                                        (eq cls :bind)
                                        (and commands (member spec commands :test #'equal))))))
                           all))
                 (best (car (stable-sort (copy-list writers) #'< :key #'mtl-cmd-cost)))
                 (ds-needed (if ds-cached :switch :create))
                 (pipe-needed (if pipeline-cached :switch :create)))
            (cond ((and (mtl-depth-stencil-field-p gf) (null best))
                   (setq ds ds-needed))
                  (best
                   (unless (some (lambda (w) (member w commands-out :test #'equal)) writers)
                     (push best commands-out)))
                  ((and all (every (lambda (spec) (eq (mtl-cmd-class spec) :pass)) all))
                   (setq pass :restart))
                  ((mtl-pipeline-field-p gf)
                   (setq pipeline pipe-needed))
                  ((eq (gff-part f) :vertex-input)
                   (push gf data))
                  (t
                   (push gf shader-key)
                   (setq pipeline pipe-needed)))))))
    (setq commands-out (nreverse commands-out))
    (list :cost (+ (reduce #'+ (mapcar #'mtl-cmd-cost commands-out) :initial-value 0)
                   (case ds
                     (:switch (mtl-cost "MTL4RenderCommandEncoder" "setDepthStencilState:"))
                     (:create (+ (mtl-cost "MTL4RenderCommandEncoder" "setDepthStencilState:")
                                 (mtl-cost "MTLDevice" "newDepthStencilStateWithDescriptor:")))
                     (t 0))
                   (case pipeline
                     (:switch (mtl-cost "MTL4RenderCommandEncoder" "setRenderPipelineState:"))
                     (:create (+ (mtl-cost "MTL4RenderCommandEncoder" "setRenderPipelineState:")
                                 (mtl-cost "MTLDevice" "newRenderPipelineStateWithDescriptor:error:")))
                     (t 0))
                   (if pass (+ (mtl-cost "MTL4CommandEncoder" "endEncoding")
                               (mtl-cost "MTL4CommandBuffer" "renderCommandEncoderWithDescriptor:"))
                       0))
          :commands commands-out :depth-stencil ds :pipeline pipeline :pass pass
          :shader-key (nreverse shader-key) :data (nreverse data))))

;;; ---- operations ------------------------------------------------------------------------------------

(defun mtl-op-constant (form)
  "FORM's value when it is a constant (a number, a GFX-CODE), else :free"
  (cond ((numberp form) form)
        ((and (consp form) (eq (car form) 'gfx-code)) (gfx-enum-code (second form) (third form)))
        (t :free)))

(defun mtl-op-calls (op body)
  "the calls of operation OP in BODY: each its argument forms (the state's left out)"
  (let ((fn (gop-fn op)) (out nil))
    (labels ((walk (x)
               (when (consp x)
                 (when (eq (car x) fn) (push (cddr x) out))
                 (mapc #'walk x))))
      (walk body))
    (nreverse out)))

(defun mtl-op-commands (name)
  "the commands that make operation NAME: (((proto selector) (param value ...)) ...)"
  (let ((op (gfx-op name)) (out nil))
    (dolist (c *mtl-command-list* (nreverse out))
      (when (mtlc-sem c)
        (dolist (args (mtl-op-calls op (getf (mtlc-sem c) :body)))
          (push (list (list (mtlc-proto c) (mtlc-selector c))
                      (loop for p in (gop-params op) for a in args
                            for v = (mtl-op-constant a)
                            unless (eq v :free) append (list (intern (symbol-name (first p)) :keyword) v)))
                out))))))

(defparameter *mtl-format-op-uses*
  '(("TEXEL" :texture :shadow) ("VERTEX-ELEMENT" :vertex) ("WRITE-BACK" :color :depth))
  "the format primitives (src/isa/mtl/format.lisp) and the plan uses each is matched for")

(defun mtl-format-op-plan (name format use)
  "the host plan of format primitive NAME for guest FORMAT (a code) and USE"
  (let* ((uses (cdr (assoc (symbol-name name) *mtl-format-op-uses* :test #'string=)))
         (use (or use (first uses)))
         (g (texfmt-find format nil)))
    (unless (member use uses)
      (error "~A is matched for ~{~S~^ and ~}, not ~S" name uses use))
    (let ((p (and g (mtl-plan g use))))
      (if p
          (list :op name :format format :use use :host (tf-name (getf p :host))
                :transform (getf p :transform) :cost (texfmt-cost p))
          (list :op name :format format :use use :host nil)))))

(defun mtl-command-inputs (proto selector)
  (getf (mtlc-sem (mtl-find-command proto selector)) :inputs))

(defun mtl-plan-cost (proto selector)
  (+ (mtl-cost proto selector)
     (reduce #'+ (mapcar #'mtl-cmd-cost (mtl-command-inputs proto selector)) :initial-value 0)))

(defun mtl-op-plans (name &rest values)
  "every command that makes operation NAME with VALUES given (:param value ...), cheapest first"
  (let ((out nil))
    (dolist (m (mtl-op-commands name))
      (when (loop for (k v) on values by #'cddr
                  always (let ((fixed (getf (second m) k :free))) (or (eq fixed :free) (eql fixed v))))
        (unless (find (first m) out :key (lambda (p) (getf p :command)) :test #'equal)
          (push (list :op name :command (first m)
                      :cost (mtl-plan-cost (first (first m)) (second (first m)))
                      :fixes (second m))
                out))))
    (stable-sort (nreverse out) #'< :key (lambda (p) (getf p :cost)))))

(defun mtl-op-plan (name &rest values)
  "the cheapest Metal command that makes operation NAME with VALUES given"
  (when (assoc (symbol-name name) *mtl-format-op-uses* :test #'string=)
    (return-from mtl-op-plan (mtl-format-op-plan name (getf values :format) (getf values :use))))
  (let* ((without (getf values :without))
         (values (loop for (k v) on values by #'cddr unless (eq k :without) append (list k v)))
         (best (find-if (lambda (p)
                          (not (member (getf p :command) without :test #'equal)))
                        (apply #'mtl-op-plans name values))))
    (or best (list :op name :command nil :host :presenter))))

;;; ---- run-time plan selection (MTL-ON / MTL-OP-CASE) -----------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mtl-key-hash (key)
    "FNV-1a hash (32 bits) of KEY's name"
    (cost-key-hash key)))

(defmacro mtl-on (key)
  "1 when the Metal device enables KEY (a feature, family, or command string), else 0"
  `(host-mtl-on ,(mtl-key-hash key)))

(defmacro mtl-op-case (op (&rest values) &body clauses)
  "the cheapest plan of operation OP (with VALUES fixed) that the device takes;
   clauses are ((\"MTLProto\" \"selector:\") form...) or (t form...)"
  (let* ((plans (apply #'mtl-op-plans op values))
         (otherwise (cdr (assoc t clauses)))
         (named (remove t clauses :key #'car)))
    (dolist (c named)
      (unless (find (car c) plans :key (lambda (p) (getf p :command)) :test #'equal)
        (error "mtl-op-case ~(~a~): ~S does not make it (~{~S~^, ~})"
               op (car c) (mapcar (lambda (p) (getf p :command)) plans))))
    `(cond ,@(loop for p in plans
                   for cmd = (getf p :command)
                   for c = (find cmd named :key #'car :test #'equal)
                   when c
                     collect `((= (mtl-on ,(format nil "~A.~A" (first cmd) (second cmd))) 1)
                               ,@(cdr c)))
           (t ,@(or otherwise '(nil))))))
