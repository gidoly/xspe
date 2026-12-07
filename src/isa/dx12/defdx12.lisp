;;;; defdx12.lisp - DEFDX12 macro, DX12 reference machine state, and canonical enum maps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each (defdx12 (iface method) (args...) body...) attaches core:gfx state
;;;; semantics to an IDL command from gen/cmds.lisp, extracts :writes via
;;;; core:gfx-collect-writes, and generates a dx12/<method> reference function
;;;; on dx12-model.

(in-package :isa.dx12)

(defstruct (dx12-model (:conc-name dx12-model-))
  (gfx (make-gfx) :type gfx)
  (arena (dx12a-init (make-dx12-arena)) :type dx12-arena)
  (pipes (make-array 256 :initial-element nil))
  (pipe-root-sigs (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
  (pipe-count 1 :type (unsigned-byte 32))
  (current-pso 0 :type (unsigned-byte 64))
  (root-sigs (make-array 64 :initial-element nil))
  (root-sig-count 1 :type (unsigned-byte 32))
  (graphics-root-sig 0 :type (unsigned-byte 64))
  (compute-root-sig 0 :type (unsigned-byte 64))
  (desc-heaps (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
  (rtvs (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
  (rtv-count 0 :type (unsigned-byte 32))
  (dsv 0 :type (unsigned-byte 64))
  (views (make-hash-table :test 'eql))
  (render-pass-active nil :type boolean))

(defun dx12-bool (x)
  "normalize a C BOOL / uint8_t flag to 0 or 1"
  (if (zerop x) 0 1))

;; ---- canonical core:gfx <-> Direct3D 12 enum maps ----

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *dx12-enum-maps* (make-hash-table :test 'eq)
    "canonical gfx enum kind -> list of (gfx-code dx12-value gfx-sym dx12-name)")

  (defun dx12-resolve-enum-val (v)
    (if (integerp v) v (dx12-find-value v))))

(defmacro define-dx12-enum-map (kind &rest pairs)
  (let ((resolved
          (mapcar (lambda (p)
                    (let* ((gsym (intern (symbol-name (first p)) :core))
                           (gcode (eval `(gfx-code ,kind ,gsym)))
                           (dval (dx12-resolve-enum-val (second p))))
                      (list gcode dval gsym (second p))))
                  pairs)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setf (gethash ',kind *dx12-enum-maps*) ',resolved))))

(defmacro dx12->gfx (kind expr &optional (default nil default-p))
  (let ((entries (or (gethash kind *dx12-enum-maps*)
                     (error "unknown DX12 enum map ~S" kind))))
    `(case ,expr
       ,@(mapcar (lambda (e) `(,(second e) ,(first e))) entries)
       (otherwise ,(if default-p
                       default
                       `(error "unsupported DX12 ~A value ~S (valid: ~S)"
                               ',kind ,expr ',(mapcar #'second entries)))))))

(defmacro gfx->dx12 (kind expr &optional (default 0))
  (let ((entries (or (gethash kind *dx12-enum-maps*)
                     (error "unknown DX12 enum map ~S" kind))))
    `(case ,expr
       ,@(mapcar (lambda (e) `(,(first e) ,(second e))) entries)
       (otherwise ,default))))

(define-dx12-enum-map topology
  (point-list     "D3D_PRIMITIVE_TOPOLOGY_POINTLIST")
  (line-list      "D3D_PRIMITIVE_TOPOLOGY_LINELIST")
  (line-strip     "D3D_PRIMITIVE_TOPOLOGY_LINESTRIP")
  (triangle-list  "D3D_PRIMITIVE_TOPOLOGY_TRIANGLELIST")
  (triangle-strip "D3D_PRIMITIVE_TOPOLOGY_TRIANGLESTRIP"))

(define-dx12-enum-map polygon-mode
  (fill "D3D12_FILL_MODE_SOLID")
  (line "D3D12_FILL_MODE_WIREFRAME"))

(define-dx12-enum-map cull-mode
  (none  "D3D12_CULL_MODE_NONE")
  (front "D3D12_CULL_MODE_FRONT")
  (back  "D3D12_CULL_MODE_BACK"))

(define-dx12-enum-map front-face
  (counter-clockwise 1)
  (clockwise         0))

(define-dx12-enum-map compare-op
  (never            "D3D12_COMPARISON_FUNC_NEVER")
  (less             "D3D12_COMPARISON_FUNC_LESS")
  (equal            "D3D12_COMPARISON_FUNC_EQUAL")
  (less-or-equal    "D3D12_COMPARISON_FUNC_LESS_EQUAL")
  (greater          "D3D12_COMPARISON_FUNC_GREATER")
  (not-equal        "D3D12_COMPARISON_FUNC_NOT_EQUAL")
  (greater-or-equal "D3D12_COMPARISON_FUNC_GREATER_EQUAL")
  (always           "D3D12_COMPARISON_FUNC_ALWAYS"))

(define-dx12-enum-map stencil-op
  (keep                "D3D12_STENCIL_OP_KEEP")
  (zero                "D3D12_STENCIL_OP_ZERO")
  (replace             "D3D12_STENCIL_OP_REPLACE")
  (increment-and-clamp "D3D12_STENCIL_OP_INCR_SAT")
  (decrement-and-clamp "D3D12_STENCIL_OP_DECR_SAT")
  (invert              "D3D12_STENCIL_OP_INVERT")
  (increment-and-wrap  "D3D12_STENCIL_OP_INCR")
  (decrement-and-wrap  "D3D12_STENCIL_OP_DECR"))

(define-dx12-enum-map blend-factor
  (zero                     "D3D12_BLEND_ZERO")
  (one                      "D3D12_BLEND_ONE")
  (src-color                "D3D12_BLEND_SRC_COLOR")
  (one-minus-src-color      "D3D12_BLEND_INV_SRC_COLOR")
  (dst-color                "D3D12_BLEND_DEST_COLOR")
  (one-minus-dst-color      "D3D12_BLEND_INV_DEST_COLOR")
  (src-alpha                "D3D12_BLEND_SRC_ALPHA")
  (one-minus-src-alpha      "D3D12_BLEND_INV_SRC_ALPHA")
  (dst-alpha                "D3D12_BLEND_DEST_ALPHA")
  (one-minus-dst-alpha      "D3D12_BLEND_INV_DEST_ALPHA")
  (constant-color           "D3D12_BLEND_BLEND_FACTOR")
  (one-minus-constant-color "D3D12_BLEND_INV_BLEND_FACTOR")
  (constant-alpha           "D3D12_BLEND_ALPHA_FACTOR")
  (one-minus-constant-alpha "D3D12_BLEND_INV_ALPHA_FACTOR")
  (src-alpha-saturate       "D3D12_BLEND_SRC_ALPHA_SAT")
  (src1-color               "D3D12_BLEND_SRC1_COLOR")
  (one-minus-src1-color     "D3D12_BLEND_INV_SRC1_COLOR")
  (src1-alpha               "D3D12_BLEND_SRC1_ALPHA")
  (one-minus-src1-alpha     "D3D12_BLEND_INV_SRC1_ALPHA"))

(define-dx12-enum-map blend-op
  (add              "D3D12_BLEND_OP_ADD")
  (subtract         "D3D12_BLEND_OP_SUBTRACT")
  (reverse-subtract "D3D12_BLEND_OP_REV_SUBTRACT")
  (min              "D3D12_BLEND_OP_MIN")
  (max              "D3D12_BLEND_OP_MAX"))

(define-dx12-enum-map logic-op
  (clear         "D3D12_LOGIC_OP_CLEAR")
  (set           "D3D12_LOGIC_OP_SET")
  (copy          "D3D12_LOGIC_OP_COPY")
  (copy-inverted "D3D12_LOGIC_OP_COPY_INVERTED")
  (no-op         "D3D12_LOGIC_OP_NOOP")
  (invert        "D3D12_LOGIC_OP_INVERT")
  (and           "D3D12_LOGIC_OP_AND")
  (nand          "D3D12_LOGIC_OP_NAND")
  (or            "D3D12_LOGIC_OP_OR")
  (nor           "D3D12_LOGIC_OP_NOR")
  (xor           "D3D12_LOGIC_OP_XOR")
  (equivalent    "D3D12_LOGIC_OP_EQUIV")
  (and-reverse   "D3D12_LOGIC_OP_AND_REVERSE")
  (and-inverted  "D3D12_LOGIC_OP_AND_INVERTED")
  (or-reverse    "D3D12_LOGIC_OP_OR_REVERSE")
  (or-inverted   "D3D12_LOGIC_OP_OR_INVERTED"))

(define-dx12-enum-map index-type
  (uint16 "DXGI_FORMAT_R16_UINT")
  (uint32 "DXGI_FORMAT_R32_UINT")
  (uint8  "DXGI_FORMAT_R8_UINT"))

(define-dx12-enum-map input-rate
  (vertex   "D3D12_INPUT_CLASSIFICATION_PER_VERTEX_DATA")
  (instance "D3D12_INPUT_CLASSIFICATION_PER_INSTANCE_DATA"))

(define-dx12-enum-map address-mode
  (repeat               "D3D12_TEXTURE_ADDRESS_MODE_WRAP")
  (mirrored-repeat      "D3D12_TEXTURE_ADDRESS_MODE_MIRROR")
  (clamp-to-edge        "D3D12_TEXTURE_ADDRESS_MODE_CLAMP")
  (clamp-to-border      "D3D12_TEXTURE_ADDRESS_MODE_BORDER")
  (mirror-clamp-to-edge "D3D12_TEXTURE_ADDRESS_MODE_MIRROR_ONCE"))

(defun dx12-topology-type (gfx-topo)
  "canonical topology code -> D3D12_PRIMITIVE_TOPOLOGY_TYPE for PSO baking"
  (cond
    ((= gfx-topo (gfx-code topology point-list))
     (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_POINT"))
    ((or (= gfx-topo (gfx-code topology line-list))
         (= gfx-topo (gfx-code topology line-strip)))
     (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_LINE"))
    ((or (= gfx-topo (gfx-code topology triangle-list))
         (= gfx-topo (gfx-code topology triangle-strip)))
     (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE"))
    (t (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_UNDEFINED"))))

;; ---- DEFDX12 semantics macro ----

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dx12-method-kebab (method)
    "CamelCase method name (e.g. RSSetViewports) -> RS-SET-VIEWPORTS"
    (let ((out nil)
          (n (length method)))
      (dotimes (i n)
        (let* ((c (char method i))
               (prev (and (> i 0) (char method (1- i))))
               (next (and (< (1+ i) n) (char method (1+ i)))))
          (when (and (> i 0)
                     (upper-case-p c)
                     (or (lower-case-p prev)
                         (and (upper-case-p prev) next (lower-case-p next))))
            (push #\- out))
          (push (char-upcase c) out)))
      (coerce (nreverse out) 'string)))

  (defun dx12-rewrite-io (form arena-expr)
    (cond
      ((atom form) form)
      ((eq (car form) 'dx12-in)
       (destructuring-bind (type addr &optional path) (cdr form)
         `(dx12-read ,arena-expr ,type ,addr ,path)))
      ((eq (car form) 'dx12-out)
       (destructuring-bind (type addr &rest kvs) (cdr form)
         `(dx12-set ,arena-expr ,type ,addr ,@kvs)))
      ((eq (car form) 'quote) form)
      (t (cons (dx12-rewrite-io (car form) arena-expr)
               (dx12-rewrite-io (cdr form) arena-expr)))))

  (defun dx12-parse-sem-body (body)
    (let ((doc nil)
          (cost nil)
          (inputs nil)
          (extra-writes nil)
          (rest body))
      (when (stringp (car rest))
        (setq doc (pop rest)))
      (loop while (and (consp (car rest)) (keywordp (caar rest))) do
        (let ((tag (pop rest)))
          (case (car tag)
            (:cost (setq cost (second tag)))
            (:inputs (setq inputs (cdr tag)))
            (:writes (setq extra-writes (append extra-writes (cdr tag))))
            (t (error "unknown DEFDX12 metadata tag ~S (expected :cost, :inputs, :writes)"
                      (car tag))))))
      (values doc cost inputs extra-writes rest))))

(defmacro defdx12 ((iface method) params &body body)
  (let ((cmd (dx12-find-command iface method)))
    (multiple-value-bind (doc cost inputs extra-writes sem-body) (dx12-parse-sem-body body)
      (let* ((writes nil)
             (fn-name (intern (format nil "DX12/~A" (dx12-method-kebab method))))
             (m-var (intern "M"))
             (a-var (intern "ARENA"))
             (gfx-var (intern "GFX" :core))
             (rewritten (dx12-rewrite-io sem-body a-var)))
        (dolist (w extra-writes)
          (pushnew w writes :test #'equal))
        (dolist (w (gfx-collect-writes sem-body))
          (pushnew w writes :test #'equal))
        (setq writes (nreverse writes))
        (setf (dx12c-sem cmd)
              (list :iface iface
                    :method method
                    :fn fn-name
                    :cost cost
                    :inputs inputs
                    :writes writes
                    :doc doc
                    :params params
                    :body sem-body))
        `(progn
           (eval-when (:compile-toplevel :load-toplevel :execute)
             (let ((c (dx12-find-command ,iface ,method)))
               (setf (dx12c-sem c)
                     ',(list :iface iface :method method :fn fn-name
                             :cost cost :inputs inputs :writes writes
                             :doc doc :params params :body sem-body))))
           (defun ,fn-name (,m-var ,@params)
             ,@(and doc (list doc))
             (declare (ignorable ,m-var ,@params))
             (let ((,gfx-var (dx12-model-gfx ,m-var))
                   (,a-var (dx12-model-arena ,m-var)))
               (declare (ignorable ,gfx-var ,a-var))
               ,@rewritten)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dx12-sem-cmds ()
    "every dx12-command with attached semantics, newest last"
    (remove-if-not #'dx12c-sem (reverse *dx12-command-list*)))

  (defun dx12-command-writes (iface method)
    (getf (dx12c-sem (dx12-find-command iface method)) :writes))

  (defun dx12-command-cost (iface method)
    (getf (dx12c-sem (dx12-find-command iface method)) :cost))

  (defun dx12-command-inputs (iface method)
    (getf (dx12c-sem (dx12-find-command iface method)) :inputs))

  (defun dx12-command-fn (iface method)
    (getf (dx12c-sem (dx12-find-command iface method)) :fn)))
