;;;; dx12grv.lisp - compile and bind shared core:gfx / grv shaders through DXIL on Direct3D 12.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(present-dx12-compile-grv-stage present-dx12-compile-grv-iface
            present-dx12-compile-grv-vs present-dx12-compile-grv-ps present-dx12-compile-grv-cs
            present-dx12-bind-grv-vs present-dx12-bind-grv-ps
            present-dx12-gx-tev-vs present-dx12-gx-tev-ps present-dx12-bind-gx-tev
            present-dx12-grv-why present-dx12-grv-bytes
            +dx12-detile-window+ detile-begin detile-compile-dxil
            dx12-detile-dispatch define-dx12-detile *dx12-detile-dispatches*)))

(defconstant +dx12-gx-cache+ 64 "cached DXIL pixel shaders for GX TEV configurations")

(declaim (type shade-iface *dx12-gx-iface*)
         (type u64 *dx12-gx-vs*)
         (type u32 *dx12-gx-ps-count* *dx12-gx-ps-next*)
         (type (simple-array u64 (64)) *dx12-gx-ps-key* *dx12-gx-ps-ptr*))
(defvar *dx12-gx-iface* (make-shade-iface))
(defparameter *dx12-gx-vs* 0)
(defparameter *dx12-gx-ps-count* 0)
(defparameter *dx12-gx-ps-next* 0)
(defvar *dx12-gx-ps-key* (make-array +dx12-gx-cache+ :element-type 'u64 :initial-element 0))
(defvar *dx12-gx-ps-ptr* (make-array +dx12-gx-cache+ :element-type 'u64 :initial-element 0))

;; The registration ring can forget borrowed handles before the GX cache evicts them.
(declaim (type u32 *dx12-gx-vs-len*) (type (simple-array u32 (64)) *dx12-gx-ps-len*))
(defparameter *dx12-gx-vs-len* 0)
(defvar *dx12-gx-ps-len* (make-array +dx12-gx-cache+ :element-type 'u32 :initial-element 0))

(defun present-gpu-shader-size (ptr)
  (declare (type u64 ptr))
  (when (= ptr *dx12-gx-vs*) (return-from present-gpu-shader-size *dx12-gx-vs-len*))
  (dotimes (i *dx12-gx-ps-count* 0)
    (when (= ptr (aref *dx12-gx-ps-ptr* i))
      (return (aref *dx12-gx-ps-len* i)))))

(defun dx12-grv-finish-shader (len &optional (owned t))
  "Persist LEN bytes of DXBC/DXIL from ISEL:*GD-M* via host_dx12p_shader_make -> ptr or 0."
  (declare (type u32 len))
  (if (= len 0)
      0
      (let ((ptr (host-dx12p-shader-make (dxm-out isel:*gd-m*) len)))
        (declare (type u64 ptr))
        (when (/= ptr 0)
          (present-register-shader ptr len owned))
        ptr)))

(defun present-dx12-compile-grv-stage (stage)
  "Lower the active grv graph for DXIL STAGE into a host D3D12 shader handle -> ptr or 0."
  (declare (type u32 stage))
  (dx12-grv-finish-shader (isel:grvdxil-compile-stage stage)))

(defun present-dx12-compile-grv-iface (stage f &optional (in-attr-types 0) (out-rt-types 0)
                                              (tex-types 0) (relaxed 0) (cbank-range 65536)
                                              (flip-y 0) (origin-bottom 0) (depth-neg-one 0) (owned t))
  "Lower the active grv graph for DXIL STAGE using SHADE-IFACE F into a host D3D12 shader handle -> ptr or 0."
  (declare (type u32 stage in-attr-types out-rt-types relaxed cbank-range flip-y origin-bottom depth-neg-one)
           (type u64 tex-types) (type shade-iface f))
  (dx12-grv-finish-shader
   (isel:grvdxil-compile-iface stage f in-attr-types out-rt-types tex-types relaxed
                               cbank-range flip-y origin-bottom depth-neg-one) owned))

(defun present-dx12-compile-grv-vs ()
  "Lower the active grv vertex graph into a D3D12 vs_6_0 shader handle -> ptr or 0."
  (present-dx12-compile-grv-stage +dxil-stage-vs+))

(defun present-dx12-compile-grv-ps ()
  "Lower the active grv pixel graph into a D3D12 ps_6_0 shader handle -> ptr or 0."
  (present-dx12-compile-grv-stage +dxil-stage-ps+))

(defun present-dx12-compile-grv-cs ()
  "Lower the active grv compute graph into a D3D12 cs_6_0 shader handle -> ptr or 0."
  (present-dx12-compile-grv-stage +dxil-stage-cs+))

(defun present-dx12-bind-grv-vs (g)
  "Compile the active grv vertex graph and bind it to GFX program slot 0 -> ptr or 0."
  (declare (type core:gfx g))
  (let ((ptr (present-dx12-compile-grv-vs)))
    (declare (type u64 ptr))
    (when (/= ptr 0)
      (setf (gfx-ref g program 0 identity) ptr))
    ptr))

(defun present-dx12-bind-grv-ps (g)
  "Compile the active grv pixel graph and bind it to GFX program slot 1 -> ptr or 0."
  (declare (type core:gfx g))
  (let ((ptr (present-dx12-compile-grv-ps)))
    (declare (type u64 ptr))
    (when (/= ptr 0)
      (setf (gfx-ref g program 1 identity) ptr))
    ptr))

(defun present-dx12-gx-tev-vs ()
  "Compile and cache the shared core:gx-tev-vs-graph as a DXIL vs_6_0 shader handle -> ptr or 0."
  (unless (= *dx12-gx-vs* 0)
    (return-from present-dx12-gx-tev-vs *dx12-gx-vs*))
  (when (= (core:gx-tev-vs-graph) 0)
    (return-from present-dx12-gx-tev-vs 0))
  (core:gx-tev-vs-iface *dx12-gx-iface*)
  (let ((ptr (present-dx12-compile-grv-iface +dxil-stage-vs+ *dx12-gx-iface* 0 0 0 0 256 0 0 0 nil)))
    (declare (type u64 ptr))
    (when (/= ptr 0)
      (setq *dx12-gx-vs* ptr *dx12-gx-vs-len* isel:*gd-bytes*))
    ptr))

(defun present-dx12-gx-tev-ps (g)
  "Compile and cache core:gx-tev-fp-graph for GFX state G as a DXIL ps_6_0 shader handle -> ptr or 0."
  (declare (type core:gfx g))
  (let ((key (core:gx-tev-key g)))
    (declare (type u64 key))
    (dotimes (i *dx12-gx-ps-count*)
      (when (= (aref *dx12-gx-ps-key* i) key)
        (return-from present-dx12-gx-tev-ps (aref *dx12-gx-ps-ptr* i))))
    (when (= (core:gx-tev-fp-graph g 1) 0)
      (return-from present-dx12-gx-tev-ps 0))
    (core:gx-tev-fp-iface *dx12-gx-iface*)
    (let ((ptr (present-dx12-compile-grv-iface +dxil-stage-ps+ *dx12-gx-iface* 0 0 0 0 256 0 0 0 nil)))
      (declare (type u64 ptr))
      (when (/= ptr 0)
        (let ((slot (if (< *dx12-gx-ps-count* +dx12-gx-cache+)
                        (let ((n *dx12-gx-ps-count*))
                          (setq *dx12-gx-ps-count* (+ n 1))
                          n)
                        (let ((ev *dx12-gx-ps-next*))
                          (setq *dx12-gx-ps-next* (logand (+ ev 1) (- +dx12-gx-cache+ 1)))
                          (when (/= (aref *dx12-gx-ps-ptr* ev) 0)
                            (present-retire-shader *present* (aref *dx12-gx-ps-ptr* ev)))
                          ev))))
          (declare (type u32 slot))
          (setf (aref *dx12-gx-ps-key* slot) key
                (aref *dx12-gx-ps-len* slot) isel:*gd-bytes*
                (aref *dx12-gx-ps-ptr* slot) ptr)))
      ptr)))

(defun present-dx12-bind-gx-tev (g)
  "Compile/cache GX TEV vertex and pixel DXIL shaders for GFX state G and bind slots 0 and 1 -> 1 or 0."
  (declare (type core:gfx g))
  (let ((vp (present-dx12-gx-tev-vs))
        (pp (present-dx12-gx-tev-ps g)))
    (declare (type u64 vp pp))
    (when (or (= vp 0) (= pp 0))
      (return-from present-dx12-bind-gx-tev 0))
    (setf (gfx-ref g program 0 identity) vp
          (gfx-ref g program 1 identity) pp)
    1))

(defun present-dx12-grv-why ()
  "Return the last grvdxil refusal code (0 on success)."
  isel:*grvdxil-why*)

(defun present-dx12-grv-bytes ()
  "Return the last grvdxil emitted DXBC byte length."
  isel:*gd-bytes*)

(defconstant +dx12-detile-window+ #x1000000 "16 MiB persistent DX12 UAV detile scratch buffer size")

(declaim (type u32 *dx12-detile-gen*) (type u64 *dx12-detile-dispatches*))
(defparameter *dx12-detile-gen* 1)
(defparameter *dx12-detile-dispatches* 0)

(defun detile-begin ()
  "Begin a 64-lane detile compute graph (shared detilebody.lisp RVSDG -> grvdxil)."
  (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
  (sxg-begin))

(defun detile-compile-dxil ()
  "Close the active detile grv graph, compile via grvdxil cs_6_0, and create a DX12 detile PSO -> handle or 0."
  (sxg-end)
  (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
  (let ((sh (present-dx12-compile-grv-cs)))
    (declare (type u64 sh))
    (if (= sh 0) 0 (host-dx12p-detile-pso sh isel:*gd-bytes*))))

(defun dx12-detile-dispatch (p pso at src-bytes row-bytes rows d image level layer x y z width height depth word)
  "Write detile header + 256B-aligned CBV and dispatch PSO -> CopyTextureRegion into IMAGE -> 1 on GPU, 0 fallback."
  (declare (type present p) (type u64 pso)
           (type u32 at src-bytes row-bytes rows d image level layer x y z width height depth word))
  (when (or (= pso 0) (= (pr-open p) 0) (= src-bytes 0) (= row-bytes 0) (= rows 0) (= d 0))
    (return-from dx12-detile-dispatch 0))
  (let* ((src-total (logand (+ 64 src-bytes 3) (lognot 3)))
         (dst-byte-off (logand (+ src-total 511) (lognot 511)))
         (dst-word (ash dst-byte-off -2))
         (out-pitch (logand (+ row-bytes 255) (lognot 255)))
         (out-bytes (* out-pitch rows d))
         (out-words (ash out-bytes -2))
         (src-words (ash (+ src-bytes 3) -2))
         (last-src-word (max 16 (+ 15 src-words)))
         (groups (floor (+ (max 1 out-words) 63) 64))
         (gx (min groups 32768))
         (gy (floor (+ groups gx -1) gx))
         (inv-row (* 64 gx)))
    (declare (type u32 src-total dst-byte-off dst-word out-pitch out-bytes out-words src-words last-src-word
                   groups gx gy inv-row))
    (when (> (+ dst-byte-off out-bytes) +dx12-detile-window+)
      (return-from dx12-detile-dispatch 0))
    (let ((cbv-off (present-reserve-upload p 256 256 1)))
      (declare (type u32 cbv-off))
      (when (= cbv-off #xFFFFFFFF)
        (return-from dx12-detile-dispatch 0))
      ;; Header words in UAV block (copied from upload ring at AT): words 0..7 + word 14 (out-pitch)
      (present-put32 at out-words)
      (present-put32 (+ at 4) 16)
      (present-put32 (+ at 8) dst-word)
      (present-put32 (+ at 12) row-bytes)
      (present-put32 (+ at 16) rows)
      (present-put32 (+ at 20) last-src-word)
      (present-put32 (+ at 24) inv-row)
      (present-put32 (+ at 28) word)
      (present-put32 (+ at 56) out-pitch)
      ;; CBV b0 (8 words: param 0 = base byte offset 0, params 1..7 = header words 0..6)
      (present-put32 cbv-off 0)
      (present-put32 (+ cbv-off 4) out-words)
      (present-put32 (+ cbv-off 8) 16)
      (present-put32 (+ cbv-off 12) dst-word)
      (present-put32 (+ cbv-off 16) row-bytes)
      (present-put32 (+ cbv-off 20) rows)
      (present-put32 (+ cbv-off 24) last-src-word)
      (present-put32 (+ cbv-off 28) inv-row)
      (let ((ok (host-dx12p-detile-dispatch-to-tex pso at src-total cbv-off dst-byte-off gx gy
                                                   image level layer x y z width height depth)))
        (declare (type u32 ok))
        (when (/= ok 0)
          (setq *dx12-detile-dispatches* (+ *dx12-detile-dispatches* 1)))
        ok))))

(defmacro define-dx12-detile (name lane n)
  "Define a DX12 grvdxil GPU detile compute pipeline NAME from DEFLANE LANE (taking x y z and N layout words)."
  (let ((pipe (intern (format nil "*~A-PIPE*" (symbol-name name)) (symbol-package name)))
        (gen  (intern (format nil "*~A-GEN*" (symbol-name name)) (symbol-package name)))
        (body (intern (format nil "~A-BODY" (symbol-name name)) (symbol-package name)))
        (es (loop for k below n collect (intern (format nil "E~D" k) :present))))
    `(progn
       (declaim (type u64 ,pipe) (type u32 ,gen))
       (defparameter ,pipe 0)
       (defparameter ,gen 0)
       (define-detile-body ,name ,lane ,n)
       (defun ,name (p at src-bytes row-bytes rows d image level layer x y z width height depth word ,@es)
         "Compile (once per presenter lifetime) and dispatch DX12 grvdxil detile CS -> 1 on GPU, 0 to fall back."
         (declare (type present p)
                  (type u32 at src-bytes row-bytes rows d image level layer x y z width height depth word ,@es))
         (when (or (= ,pipe 0) (/= ,gen *dx12-detile-gen*))
           (detile-begin)
           (,body)
           (setq ,pipe (detile-compile-dxil)
                 ,gen *dx12-detile-gen*))
         (if (= ,pipe 0)
             0
             (progn
               ,@(loop for e in es for k from 8 collect `(present-put32 (+ at ,(* 4 k)) ,e))
               (dx12-detile-dispatch p ,pipe at src-bytes row-bytes rows d image level layer x y z width height depth word)))))))

(defun present-gpu-close (p)
  "Emit constant-bank folding summary and release cached GX TEV shaders and detile state when DX12 GRV presenter closes."
  (declare (type present p))
  (when (/= *dx12-gx-vs* 0)
    (present-retire-shader p *dx12-gx-vs*)
    (setq *dx12-gx-vs* 0))
  (dotimes (i *dx12-gx-ps-count*)
    (when (/= (aref *dx12-gx-ps-ptr* i) 0)
      (present-retire-shader p (aref *dx12-gx-ps-ptr* i))
      (setf (aref *dx12-gx-ps-ptr* i) 0 (aref *dx12-gx-ps-key* i) 0)))
  (setq *dx12-gx-ps-count* 0 *dx12-gx-ps-next* 0)
  (setq *dx12-detile-gen* (wrap 32 (+ *dx12-detile-gen* 1)))
  (progs-cbfold-summary)
  (progs-cbfold-reset)
  nil)
