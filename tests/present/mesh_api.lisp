;;;; mesh_api.lisp - symmetric presenter mesh-shader API guard & graceful fallback checks (VK & DX12)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(let ((p *present*))
  ;; Ref host defaults to unsupported (graceful fallback = 0)
  (assert (= (present-mesh-supported) 0))
  (assert (= (present-mesh-pipeline 0 0 0 0 0 0 0 0 0) 0))
  (present-mesh-pipeline-free 0)
  ;; Closed presenter / inactive pass / zero pipeline or grid dimensions must return 0 cleanly
  (assert (= (present-draw-mesh-tasks p 0 1 1 1) 0))
  (assert (= (present-draw-mesh-tasks p 1 0 1 1) 0))
  (assert (= (present-draw-mesh-tasks p 1 1 0 1) 0))
  (assert (= (present-draw-mesh-tasks p 1 1 1 0) 0))
  (format t "present_mesh_api: ok~%"))
