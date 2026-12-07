;; Generated Direct3D 12 / DXGI registry tables: constants, enums, bitmasks,
;; types, handles, structs, unions, commands, formats, limits, and layouts
;; (golden: dx12_registry.out).
(in-package :isa.dx12)

(setq *print-pretty* nil)
(format t "RGBA8_UNORM ~D D24_S8 ~D D32F_S8X24 ~D BC7_UNORM ~D~%"
        (dx12-value DXGI_FORMAT_R8G8B8A8_UNORM)
        (dx12-value DXGI_FORMAT_D24_UNORM_S8_UINT)
        (dx12-value DXGI_FORMAT_D32_FLOAT_S8X24_UINT)
        (dx12-value DXGI_FORMAT_BC7_UNORM))
(format t "FL12_0 ~X FL12_1 ~X FL12_2 ~X~%"
        (dx12-value D3D_FEATURE_LEVEL_12_0)
        (dx12-value D3D_FEATURE_LEVEL_12_1)
        (dx12-value D3D_FEATURE_LEVEL_12_2))
(format t "ResFlags ~X ColorWriteAll ~X CBAlign ~D~%"
        (dx12-value D3D12_RESOURCE_FLAG_ALLOW_RENDER_TARGET D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS)
        (dx12-value D3D12_COLOR_WRITE_ENABLE_ALL)
        (dx12-value D3D12_CONSTANT_BUFFER_DATA_PLACEMENT_ALIGNMENT))

(dolist (n '("D3D12_VIEWPORT" "DXGI_FORMAT" "D3D12_RESOURCE_STATES"
             "ID3D12GraphicsCommandList" "D3D12_GPU_VIRTUAL_ADDRESS" "D3D12_RESOURCE_BARRIER"))
  (let ((ty (dx12-find-type n)))
    (format t "~A: ~A ~S ~S~%" n (dx12t-name ty) (dx12t-kind ty) (dx12t-base ty))))

(format t "D3D12_VIEWPORT ~D MinDepth ~D; D3D12_RESOURCE_BARRIER ~D Transition ~D; D3D12_CLEAR_VALUE ~D Color ~D~%"
        (dx12-sizeof D3D12_VIEWPORT) (dx12-offsetof D3D12_VIEWPORT :min-depth)
        (dx12-sizeof D3D12_RESOURCE_BARRIER) (dx12-offsetof D3D12_RESOURCE_BARRIER :transition)
        (dx12-sizeof D3D12_CLEAR_VALUE) (dx12-offsetof D3D12_CLEAR_VALUE :color))

(let ((c (dx12-find-command "ID3D12GraphicsCommandList" "DrawIndexedInstanced")))
  (format t "~A::~A -> ~A (~D params)~%" (dx12c-iface c) (dx12c-name c)
          (dx12c-result c) (length (dx12c-params c))))

(let ((f1 (dx12-find-format "DXGI_FORMAT_D24_UNORM_S8_UINT"))
      (f2 (dx12-find-format "DXGI_FORMAT_BC7_UNORM")))
  (format t "D24_S8 ~S; BC7 ~S~%" (cdr f1) (cdr f2)))

(format t "limits: rts=~D vps=~D cbalign=~D; fl12_0 rov=~S rt11=~S~%"
        (dx12-limit max-color-attachments)
        (dx12-limit max-viewports)
        (dx12-limit constant-buffer-alignment)
        (dx12-feature rasterizer-ordered-views)
        (dx12-feature raytracing-tier1-1))

(let ((s 0) (u 0) (e 0) (b 0) (h 0))
  (dolist (ty *dx12-type-list*)
    (unless (dx12t-anon ty)
      (case (dx12t-kind ty)
        (:struct (incf s))
        (:union (incf u))
        (:enum (incf e))
        (:bitmask (incf b))
        (:handle (incf h)))))
  (format t "~D structs ~D unions ~D enums ~D bitmasks ~D handles ~D commands ~D formats~%"
          s u e b h (length *dx12-command-list*) (length *dx12-formats*)))
