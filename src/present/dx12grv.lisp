;;;; dx12grv.lisp - compile and bind shared core:gfx / grv shaders through DXIL on Direct3D 12.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(present-dx12-compile-grv-stage present-dx12-compile-grv-vs
            present-dx12-compile-grv-ps present-dx12-compile-grv-cs
            present-dx12-bind-grv-vs present-dx12-bind-grv-ps
            present-dx12-grv-why present-dx12-grv-bytes)))

(defun present-dx12-compile-grv-stage (stage)
  "Lower the active grv graph for DXIL STAGE into a host D3D12 shader handle -> ptr or 0."
  (declare (type u32 stage))
  (let ((len (isel:grvdxil-compile-stage stage)))
    (declare (type u32 len))
    (if (= len 0)
        0
        (let ((ptr (host-dx12p-shader-make (dxm-out isel:*gd-m*) len)))
          (declare (type u64 ptr))
          (when (/= ptr 0)
            (present-register-shader ptr len))
          ptr))))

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

(defun present-dx12-grv-why ()
  "Return the last grvdxil refusal code (0 on success)."
  isel:*grvdxil-why*)

(defun present-dx12-grv-bytes ()
  "Return the last grvdxil emitted DXBC byte length."
  isel:*gd-bytes*)

(defun present-gpu-close (p)
  "Emit constant-bank folding summary and reset fold state when DX12 GRV presenter closes."
  (declare (type present p) (ignorable p))
  (progs-cbfold-summary)
  (progs-cbfold-reset)
  nil)
