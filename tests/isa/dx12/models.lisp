;; Direct3D 12 feature-level models (fl12_0, fl12_1, fl12_2):
;; compile-time properties, features, and limit/feature resolution.
;; Golden: dx12_models.out.
(in-package :isa.dx12)

(setq *print-pretty* nil)
(dolist (m '(fl12_0 fl12_1 fl12_2))
  (let ((props (core::find-model m)))
    (format t "~(~A~): family=~(~A~) role=~(~A~) fl=#x~X sm=~D rbtier=~D rts=~D tex2d=~D~%"
            m (getf props :family) (getf props :role)
            (getf props :feature-level) (getf props :shader-model)
            (getf props :resource-binding-tier)
            (getf props :max-color-attachments)
            (getf props :max-texture-2d))))

(defun check-last-model ()
  (with-model (dx12)
    (list (model-has :dx12)
          (model-has :mesh-shader-tier1)
          (feature-case (:mesh-shader-tier1 :ultimate) (t :baseline)))))

(format t "with-model(dx12): ~S~%" (check-last-model))
(format t "fl12_0: rbt2=~S rov=~S mesh=~S~%"
        (core::model-has-all 'fl12_0 '(:resource-binding-tier2))
        (core::model-has-all 'fl12_0 '(:rasterizer-ordered-views))
        (core::model-has-all 'fl12_0 '(:mesh-shader-tier1)))
(format t "fl12_1: rov=~S cr1=~S rt11=~S~%"
        (core::model-has-all 'fl12_1 '(:rasterizer-ordered-views))
        (core::model-has-all 'fl12_1 '(:conservative-rasterization-tier1))
        (core::model-has-all 'fl12_1 '(:raytracing-tier1-1)))
(format t "fl12_2: rbt3=~S rt11=~S mesh=~S vrs2=~S~%"
        (core::model-has-all 'fl12_2 '(:resource-binding-tier3))
        (core::model-has-all 'fl12_2 '(:raytracing-tier1-1))
        (core::model-has-all 'fl12_2 '(:mesh-shader-tier1))
        (core::model-has-all 'fl12_2 '(:variable-shading-rate-tier2)))
(format t "spec-features: fl12_0(rov=~S) fl12_1(rov=~S,rt=~S) fl12_2(rt=~S,eb=~S)~%"
        (dx12-feature rasterizer-ordered-views "fl12_0")
        (dx12-feature rasterizer-ordered-views "fl12_1")
        (dx12-feature raytracing-tier1-1 "fl12_1")
        (dx12-feature raytracing-tier1-1 "fl12_2")
        (dx12-feature enhanced-barriers "fl12_2"))
