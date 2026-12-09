;;;; nv.lisp - NVIDIA Windows WDDM D3DKMT interface (hostisa.d3dkmt.nv): escapes, RM ABI, multi-SM support.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Layered on hostisa.d3dkmt (wddm.lisp, tools/ctil/resolute/d3dkmt) for NVIDIA Windows KMD
;;;; (nvlddmkm.sys) escapes and optional \\.\NvAdminDevice IOCTLs (tools/ctil/resolute/d3dkmt_nv).
;;;; Covers desktop/mobile/server NVIDIA GPUs across SM generations (Maxwell sm53, Pascal sm60,
;;;; Volta sm70, Turing sm75, Ampere sm80/sm86, Ada sm89, Hopper sm90, Blackwell sm100/sm120).
;;;; Separate from Linux /dev/nvidia* / /dev/nvidia-uvm / nouveau interfaces.
;;;;
;;;; Wire structs, opcodes and UMDRIVERPRIVATE offsets follow [NVDRIVER-WIN] (src/common/abi/src/
;;;; wddm.rs, lib.rs, tools/live_wire_probe/src/main.rs).

(in-package :hostisa.d3dkmt.nv)

;;; ---- NVIDIA WDDM escape & RM parameter structs (Win64 LLP64 via core's DEFKMD-STRUCT) --------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *d3dkmt-nv-structs* nil "ordered list of (kmd-name wdk-c-name) for NVIDIA WDDM wire structs"))

(defmacro defnv-wddm-struct (name wdk-c-name &rest fields)
  "Declare an NVIDIA Windows WDDM wire struct via core DEFKMD-STRUCT and record it."
  `(progn
     (defkmd-struct ,name ,@fields)
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (let ((kname (string-downcase (symbol-name ',name))))
         (setq *d3dkmt-nv-structs*
               (append (remove kname *d3dkmt-nv-structs* :key #'first :test #'string=)
                       (list (list kname ,wdk-c-name))))))))

;; Clean-room NVIDIA WDDM escape structs ([NVDRIVER-WIN] src/common/abi/src/wddm.rs & lib.rs)
(defnv-wddm-struct nv_pci_resource_bar nil
  (bar_index :u32) (flags :u32) (physical_address :u64) (size :u64))
(defnv-wddm-struct nvl_escape_header nil
  (signature :u32) (version :u32) (size :u32) (client_signature :u32)
  (escape_id :u32) (reserved0 :u32 3) (context_id :u32) (reserved1 :u32 3))
(defnv-wddm-struct nv_admin_ioctl_header nil
  (adapter_id :u32) (flags :u32) (escape_size :u32))
(defnv-wddm-struct nv_admin_enum_adapters nil
  (mode :u32) (adapter_count :u32) (adapter_ids :u32 32))
(defnv-wddm-struct nv_kmd_adapter_info nil
  (driver_version_num :u32) (reserved0 :u32 3) (branch_name :u8 64) (adapter_name :u8 64))
(defnv-wddm-struct nv_kmd_vram_memory_info nil
  (total_vram_kb :u32) (usable_vram_kb :u32) (free_vram_kb :u32) (reserved0 :u32)
  (shared_sysmem_kb :u32) (reserved1 :u32 4))
(defnv-wddm-struct nv_kmd_driver_version nil
  (branch_major :u32) (branch_minor :u32) (wddm_version :u32) (flags :u32) (driver_string :u8 20))
(defnv-wddm-struct nv_kmd_cuda_sync_obj nil
  (sync_handle :u32) (flags :u32) (fence_gpu_va :u64) (initial_value :u64))
(defnv-wddm-struct nv_kmd_cuda_p2p_caps nil
  (peer_gpu_id :u32) (p2p_caps_mask :u32))
(defnv-wddm-struct nv_kmd_nvml_telemetry nil
  (temp_c :u32) (power_mw :u32) (fan_pct :u32) (sm_clock_mhz :u32)
  (mem_clock_mhz :u32) (power_limit_mw :u32) (pcie_gen :u32) (pcie_width :u32)
  (vram_used_mb :u32) (vram_total_mb :u32) (pstate :u32) (ecc_errors :u32) (reserved :u32 6))
(defnv-wddm-struct nv_kmd_nvml_utilization nil
  (gpu_pct :u32) (mem_pct :u32) (enc_pct :u32) (dec_pct :u32)
  (nvenc_sessions_max :u32) (status :u32) (reserved :u32 2))
(defnv-wddm-struct nv_common_process_adapter_info nil
  (adapter_id :u32) (gpu_id :u32) (chip_id :u32) (wddm_version :u32) (flags :u32) (reserved :u32 38))
(defnv-wddm-struct nv_umd_private_alloc_data nil
  (magic :u32) (umd_kind :u32) (size_bytes :u64) (width :u32) (height :u32)
  (pitch :u32) (format :u32) (flags :u32) (prefer_vram :u32))
(defnv-wddm-struct nv_query_gpu_mmu_caps nil
  (flags :u32) (page_table_update_mode :u32) (va_bit_count :u32)
  (leaf_page_table_size_64k :u32) (page_table_level_count :u32) (legacy_behaviors :u32))
(defnv-wddm-struct nv_escape_header nil
  (magic :u32) (op :u32) (payload_size :u32) (status :u32))

;; NVIDIA RM parameter payloads over NvlEscapeHeader (0x0500_xxxx)
(defnv-wddm-struct nv_rm_alloc21 nil
  (h_root :u32) (h_parent :u32) (h_new :u32) (class :u32) (params :u64) (status :u32) (_pad :u32))
(defnv-wddm-struct nv_rm_config_get nil
  (h_client :u32) (h_device :u32) (index :u32) (value :u32) (status :u32))
(defnv-wddm-struct nv_rm_free nil
  (h_root :u32) (h_parent :u32) (h_object :u32) (status :u32))
(defnv-wddm-struct nv_rm_vid_heap_control nil
  (h_root :u32) (h_object_parent :u32) (function :u32) (h_vaspace :u32)
  (ivc_heap_number :u16) (_pad0 :u16) (status :u32) (total :u64) (free :u64) (data :u8 144))
(defnv-wddm-struct nv_rm_i2c_access nil
  (h_client :u32) (h_device :u32) (param_size :u32) (_pad0 :u32) (param_struct_ptr :u64) (status :u32) (_pad1 :u32))
(defnv-wddm-struct nv_rm_map_memory nil
  (h_client :u32) (h_device :u32) (h_memory :u32) (h_memory_ctx :u32)
  (offset :u64) (length :u64) (linear_address :u64) (flags :u32) (reserved :u32) (status :u32) (_pad :u32))
(defnv-wddm-struct nv_rm_map_memory_dma nil
  (h_client :u32) (h_device :u32) (h_dma :u32) (h_memory :u32)
  (offset :u64) (length :u64) (dma_offset :u64) (status :u32) (flags :u32))
(defnv-wddm-struct nv_rm_unmap_memory_dma nil
  (h_client :u32) (h_device :u32) (h_dma :u32) (h_memory :u32) (dma_offset :u64) (status :u32) (flags :u32))
(defnv-wddm-struct nv_rm_alloc_context_dma2 nil
  (h_object_parent :u32) (h_sub_device :u32) (h_object_new :u32) (h_class :u32)
  (flags :u32) (selector :u32) (h_memory :u32) (_pad0 :u32)
  (offset :u64) (limit :u64) (status :u32) (_pad1 :u32))
(defnv-wddm-struct nv_rm_bind_context_dma nil
  (h_client :u32) (h_channel :u32) (h_ctx_dma :u32) (status :u32))
(defnv-wddm-struct nv_rm_alloc_memory64 nil
  (h_root :u32) (h_object_parent :u32) (h_object_new :u32) (h_class :u32) (flags :u32) (_pad0 :u32)
  (p_memory :u64) (limit :u64) (reserved0 :u64) (reserved1 :u64) (status :u32) (_pad1 :u32))
(defnv-wddm-struct nv_rm_dup_object nil
  (h_client :u32) (h_parent :u32) (h_object :u32) (h_client_src :u32) (h_object_src :u32) (flags :u32) (status :u32))
(defnv-wddm-struct nv_rm_share nil
  (h_client :u32) (h_object :u32) (share_policy :u64) (status :u32) (_pad :u32))
(defnv-wddm-struct nv_rm_alloc_inline_header nil
  (h_root :u32) (h_parent :u32) (h_new :u32) (class :u32) (params_size :u32) (status :u32))
(defnv-wddm-struct nv_rm_control_inline_header nil
  (h_client :u32) (h_object :u32) (cmd :u32) (params_size :u32) (status :u32))
(defnv-wddm-struct nv_rm_alloc nil
  (h_root :u32) (h_parent :u32) (h_new :u32) (class :u32) (params :u64) (rights :u64)
  (params_size :u32) (flags :u32) (status :u32) (_pad :u32))
(defnv-wddm-struct nv_rm_control nil
  (h_client :u32) (h_object :u32) (cmd :u32) (flags :u32) (params :u64) (params_size :u32) (status :u32))
(defnv-wddm-struct nv_rm_mc_arch_info nil
  (architecture :u32) (implementation :u32) (revision :u32))

;;; ---- NVIDIA WDDM Constants & Architecture IDs ([NVDRIVER-WIN] wddm.rs) ------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *d3dkmt-nv-constants*
    '(;; NVIDIA private escape envelope & status ([NVDRIVER-WIN] wddm.rs)
      ("NVL_ESC_SIGNATURE" #x4E564441)           ; "NVDA"
      ("NVL_ESC_VERSION_1_2" #x00010002)
      ("NVL_ESC_CLIENT_SIGNATURE" #x4E562A2A)    ; "NV**"
      ("NVL_ESC_KMD_SIGNATURE" #x4E564B4D)       ; "NVKM"
      ("NVL_ESC_HEADER_BYTES" #x30)
      ("NVL_ESC_STATUS_SUCCESS" 1)
      ;; \\.\NvAdminDevice IOCTLs
      ("IOCTL_NV_ADMIN_ENUM_ADAPTERS" #x08DE0004)
      ("IOCTL_NV_ADMIN_ESCAPE" #x08DE0008)
      ;; KMTQAITYPE_UMDRIVERPRIVATE layout constants
      ("UMDRIVERPRIVATE_SIZE_621" #xCDF8)
      ("UMDRIVERPRIVATE_SIZE_582" #xC115)
      ("UMDRIVERPRIVATE_COMPACT_SIZE" #x040D)
      ("UMDRIVERPRIVATE_VERSION_1_4" #x00010004)
      ("UMDRIVERPRIVATE_OFF_STATUS" #x0010)
      ("UMDRIVERPRIVATE_OFF_ADAPTER_ID" #x001C)
      ("UMDRIVERPRIVATE_OFF_PCI_DEV_ID" #x0030)
      ("UMDRIVERPRIVATE_OFF_PCI_SUBSYS_ID" #x0034)
      ("UMDRIVERPRIVATE_OFF_PCI_REV_ID" #x0038)
      ("UMDRIVERPRIVATE_OFF_PCI_VEN_DEV_ID" #x003C)
      ("UMDRIVERPRIVATE_OFF_ARCH_ID" #x00EC)
      ("UMDRIVERPRIVATE_OFF_GPU_COUNT" #x3DF8)
      ("UMDRIVERPRIVATE_OFF_GPU_COUNT_621" #x3DFC)
      ("UMDRIVERPRIVATE_OFF_GPU_IDS" #x3E04)
      ("UMDRIVERPRIVATE_OFF_BOARD_ID_A" #x3E24)
      ("UMDRIVERPRIVATE_OFF_BOARD_ID_B" #x3E44)
      ("UMDRIVERPRIVATE_OFF_DRV_VER_621" #xBCC0)
      ;; All 39 REA-verified NVIDIA Windows escape_id constants (wddm.rs::esc_id)
      ("NVL_ESC_KMD_ADAPTER_INFO" #x01000001)
      ("NVL_ESC_KMD_QUERY_REGISTRY" #x01000003)
      ("NVL_ESC_KMD_GET_VRAM_MEMORY_INFO" #x01000012)
      ("NVL_ESC_KMD_GET_DRIVER_VERSION" #x01000012)
      ("NVL_ESC_KMD_GET_PCI_LOCATION" #x0100002B)
      ("NVL_ESC_KMD_QUERY_FEATURE_MASK" #x01000046)
      ("NVL_ESC_KMD_GET_DEVICE_CONTEXT_HANDLE" #x01000057)
      ("NVL_ESC_KMD_QUERY_CAPS_69" #x01000069)
      ("NVL_ESC_KMD_D3D_QUERY_06B" #x0100006B)
      ("NVL_ESC_KMD_GET_REGISTRY_DWORD" #x01000077)
      ("NVL_ESC_KMD_QUERY_REBAR_STATE" #x01000080)
      ("NVL_ESC_KMD_D3D_SET_CTX_PROP" #x01000090)
      ("NVL_ESC_KMD_QUERY_GL_CAPS_A7" #x010000A7)
      ("NVL_ESC_KMD_QUERY_GL_FEATURE" #x01000107)
      ("NVL_ESC_KMD_QUERY_NVENC_CAPS" #x0100010E)
      ("NVL_ESC_KMD_CUDA_QUERY_UVA_RANGE" #x01000113)
      ("NVL_ESC_KMD_QUERY_GL_CAPS_124" #x01000124)
      ("NVL_ESC_KMD_QUERY_WDDM_CAPS" #x0100013E)
      ("NVL_ESC_KMD_QUERY_TCC_MODE" #x01000140)
      ("NVL_ESC_KMD_CUDA_INIT_ADAPTER" #x01000144)
      ("NVL_ESC_KMD_CUDA_QUERY_GPU_VA_CAPS" #x01000145)
      ("NVL_ESC_KMD_CUDA_ALLOC_SYNC_OBJ" #x01000146)
      ("NVL_ESC_KMD_CUDA_FREE_SYNC_OBJ" #x01000147)
      ("NVL_ESC_KMD_CUDA_SET_CONTEXT_ATTR" #x01000149)
      ("NVL_ESC_KMD_CUDA_QUERY_ENGINE_CAPS" #x0100014A)
      ("NVL_ESC_KMD_CUDA_RESERVE_VA" #x0100014D)
      ("NVL_ESC_KMD_CUDA_BATCH_MAP_OP" #x0100014E)
      ("NVL_ESC_KMD_CUDA_GET_API_VERSION" #x01000150)
      ("NVL_ESC_KMD_D3D_QUERY_152" #x01000152)
      ("NVL_ESC_KMD_CUDA_QUERY_VA_162" #x01000162)
      ("NVL_ESC_KMD_CUDA_GET_STATIC_TOPOLOGY" #x01000164)
      ("NVL_ESC_KMD_CUDA_REGISTER_RESOURCE" #x01000165)
      ("NVL_ESC_KMD_CUDA_UNREGISTER_RESOURCE" #x01000166)
      ("NVL_ESC_KMD_CUDA_GET_P2P_CAPS" #x0100016B)
      ("NVL_ESC_KMD_CUDA_ACQUIRE_CONTEXT" #x0100016C)
      ("NVL_ESC_KMD_CUDA_RELEASE_CONTEXT" #x0100016D)
      ("NVL_ESC_KMD_CUDA_QUERY_CTX_ID" #x01000170)
      ("NVL_ESC_KMD_CUDA_SET_CTX_PARAM" #x01000171)
      ("NVL_ESC_KMD_NVML_QUERY_POWER_STATE" #x01000176)
      ("NVL_ESC_KMD_NVML_GET_TELEMETRY" #x01000177)
      ("NVL_ESC_KMD_NVML_GET_UTILIZATION" #x0100017B)
      ("NVL_ESC_COMMON_QUERY_CONTEXT_CHANNEL" #x02000002)
      ("NVL_ESC_COMMON_DRS_QUERY" #x0200000C)
      ("NVL_ESC_COMMON_QUERY_EVENT_STATE" #x0200001E)
      ("NVL_ESC_COMMON_GET_PROCESS_ADAPTER_INFO" #x02000026)
      ("NVL_ESC_RM_ALLOC_NVOS21" #x05000003)
      ("NVL_ESC_RM_CONFIG_GET" #x0500000B)
      ("NVL_ESC_RM_FREE" #x0500000C)
      ("NVL_ESC_RM_VID_HEAP_CONTROL" #x05000010)
      ("NVL_ESC_RM_I2C_ACCESS" #x05000016)
      ("NVL_ESC_RM_MAP_MEMORY" #x05000018)
      ("NVL_ESC_RM_MAP_MEMORY_DMA" #x0500001B)
      ("NVL_ESC_RM_UNMAP_MEMORY_DMA" #x0500001C)
      ("NVL_ESC_RM_ALLOC_CONTEXT_DMA2" #x0500001D)
      ("NVL_ESC_RM_BIND_CONTEXT_DMA" #x0500001E)
      ("NVL_ESC_RM_ALLOC_MEMORY64" #x05000020)
      ("NVL_ESC_RM_ALLOC_WITH_RIGHTS" #x05000021)
      ("NVL_ESC_RM_CONTROL" #x05000024)
      ("NVL_ESC_RM_DUP_OBJECT" #x05000026)
      ("NVL_ESC_RM_ALLOC_INLINE" #x0500002A)
      ("NVL_ESC_RM_CONTROL_INLINE" #x0500002B)
      ("NVL_ESC_RM_SHARE" #x0500002C)
      ;; Diagnostic NVWN escape header & UMD client kinds
      ("NVWIN_ESCAPE_MAGIC" #x4E56574E)
      ("NVWN_OP_QUERY_VERSION" 1)
      ("NVWN_OP_QUERY_CHIP_IDENTITY" 2)
      ("NVWN_OP_RM_ALLOC" 3)
      ("NVWN_OP_RM_CONTROL" 4)
      ("NVWN_OP_RM_FREE" 5)
      ("UMD_CLIENT_D3D9" 1)
      ("UMD_CLIENT_D3D11" 2)
      ("UMD_CLIENT_D3D12" 3)
      ("UMD_CLIENT_VULKAN" 4)
      ("UMD_CLIENT_OPENGL" 5)
      ("UMD_CLIENT_CUDA" 6)
      ("UMD_CLIENT_NVENC" 7)
      ;; NVIDIA RM classes & common control commands ([NVDRIVER-WIN] live_wire_probe)
      ("NV01_ROOT_CLIENT" #x00000041)
      ("NV01_DEVICE_0" #x00000080)
      ("NV20_SUBDEVICE_0" #x00002080)
      ("NV0000_CTRL_CMD_GPU_GET_ATTACHED_IDS" #x00000201)
      ("NV0000_CTRL_CMD_GPU_GET_ID_INFO_V2" #x00000205)
      ("NV0080_CTRL_CMD_GPU_GET_NUM_SUBDEVICES" #x00800280)
      ("NV2080_CTRL_CMD_GPU_GET_NAME_STRING" #x20800110)
      ("NV2080_CTRL_CMD_GPU_GET_SHORT_NAME_STRING" #x20800111)
      ("NV2080_CTRL_CMD_MC_GET_ARCH_INFO" #x20801701)
      ;; NVIDIA RM architecture IDs *(unverified: standard NV2080_CTRL_MC_ARCH_INFO_ARCHITECTURE_* except #x0190 Ada observed live)*
      ("NV_ARCH_MAXWELL" #x0120)
      ("NV_ARCH_PASCAL" #x0130)
      ("NV_ARCH_VOLTA" #x0140)
      ("NV_ARCH_TURING" #x0160)
      ("NV_ARCH_AMPERE" #x0170)
      ("NV_ARCH_ADA" #x0190)
      ("NV_ARCH_HOPPER" #x01A0)
      ("NV_ARCH_BLACKWELL" #x01B0)
      ;; Status codes
      ("NV_STATUS_OK" 0)
      ("NV_STATUS_NOT_SUPPORTED" #x56)))

  (defun d3dkmt-nv-const-value (name)
    (let ((c (assoc name *d3dkmt-nv-constants* :test #'string=)))
      (if c (second c) (d3dkmt-const-value name)))))

(defmacro d3dkmt-nv-const (name) (d3dkmt-nv-const-value name))
(defmacro d3dkmt-nv-sizeof (struct) `(d3dkmt-sizeof ,struct))
(defmacro d3dkmt-nv-off (struct field) `(d3dkmt-off ,struct ,field))
(defmacro d3dkmt-nv-put (base struct field value) `(d3dkmt-put ,base ,struct ,field ,value))
(defmacro d3dkmt-nv-get (base struct field) `(d3dkmt-get ,base ,struct ,field))

;;; ---- NVIDIA Win32 admin IOCTL defhost & reference simulator -----------------------------------------

(defvar *d3dkmt-nv-ref-device* #x2684)
(defvar *d3dkmt-nv-ref-arch* #x0190)

(defun nv-ref-query-adapter-info (hadapter qai-type off size)
  (declare (ignore hadapter))
  (cond
    ((and (= qai-type 0)
          (or (= size (d3dkmt-nv-const "UMDRIVERPRIVATE_SIZE_621"))
              (= size (d3dkmt-nv-const "UMDRIVERPRIVATE_SIZE_582"))))
     (d3dkmt-ref-set (+ off #x00) 4 (d3dkmt-nv-const "NVL_ESC_SIGNATURE"))
     (d3dkmt-ref-set (+ off #x04) 4 (d3dkmt-nv-const "UMDRIVERPRIVATE_VERSION_1_4"))
     (d3dkmt-ref-set (+ off #x08) 4 size)
     (d3dkmt-ref-set (+ off #x0C) 4 (d3dkmt-nv-const "NVL_ESC_KMD_SIGNATURE"))
     (d3dkmt-ref-set (+ off (d3dkmt-nv-const "UMDRIVERPRIVATE_OFF_PCI_DEV_ID")) 4 *d3dkmt-nv-ref-device*)
     (d3dkmt-ref-set (+ off (d3dkmt-nv-const "UMDRIVERPRIVATE_OFF_PCI_VEN_DEV_ID")) 4
                     (logior (ash *d3dkmt-nv-ref-device* 16) #x10DE))
     (d3dkmt-ref-set (+ off (d3dkmt-nv-const "UMDRIVERPRIVATE_OFF_ARCH_ID")) 4 *d3dkmt-nv-ref-arch*)
     (when (= size (d3dkmt-nv-const "UMDRIVERPRIVATE_SIZE_621"))
       (d3dkmt-ref-set (+ off (d3dkmt-nv-const "UMDRIVERPRIVATE_OFF_DRV_VER_621")) 4 62147))
     (setq *d3dkmt-ref-status* 0) 0)
    (t (setq *d3dkmt-ref-status* #xC00000BB) (sext 32 #xC00000BB))))

(defun nv-ref-escape (hadapter hdevice hcontext esc-type flags off size)
  (declare (ignore hadapter hdevice hcontext esc-type flags))
  (let ((sig (d3dkmt-ref-get off 4))
        (esc-id (d3dkmt-ref-get (+ off 16) 4)))
    (when (or (/= sig (d3dkmt-nv-const "NVL_ESC_SIGNATURE")) (< size (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES")))
      (setq *d3dkmt-ref-status* #xC000000D)
      (return-from nv-ref-escape (sext 32 #xC000000D)))
    (d3dkmt-ref-set (+ off #x2C) 4 (d3dkmt-nv-const "NVL_ESC_STATUS_SUCCESS"))
    (let ((p (+ off (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES"))))
      (cond
        ((= esc-id (d3dkmt-nv-const "NVL_ESC_KMD_ADAPTER_INFO"))
         (d3dkmt-ref-set (+ p (kmd-off "nv_kmd_adapter_info" "driver_version_num")) 4 62147)
         (d3dkmt-ref-set-ascii (+ p (kmd-off "nv_kmd_adapter_info" "branch_name")) "r620_ref")
         (d3dkmt-ref-set-ascii (+ p (kmd-off "nv_kmd_adapter_info" "adapter_name")) "NVIDIA WDDM Adapter (ref)"))
        ((= esc-id (d3dkmt-nv-const "NVL_ESC_KMD_GET_VRAM_MEMORY_INFO"))
         (d3dkmt-ref-set (+ p (kmd-off "nv_kmd_vram_memory_info" "total_vram_kb")) 4 25153536)
         (d3dkmt-ref-set (+ p (kmd-off "nv_kmd_vram_memory_info" "usable_vram_kb")) 4 24900000)
         (d3dkmt-ref-set (+ p (kmd-off "nv_kmd_vram_memory_info" "free_vram_kb")) 4 23500000))
        ((= esc-id (d3dkmt-nv-const "NVL_ESC_KMD_NVML_GET_TELEMETRY"))
         (d3dkmt-ref-set (+ p (kmd-off "nv_kmd_nvml_telemetry" "temp_c")) 4 36)
         (d3dkmt-ref-set (+ p (kmd-off "nv_kmd_nvml_telemetry" "power_mw")) 4 28000)
         (d3dkmt-ref-set (+ p (kmd-off "nv_kmd_nvml_telemetry" "vram_total_mb")) 4 24564))
        ((= esc-id (d3dkmt-nv-const "NVL_ESC_RM_ALLOC_INLINE"))
         (d3dkmt-ref-set (+ p (kmd-off "nv_rm_alloc_inline_header" "status")) 4 0)
         (d3dkmt-ref-set (+ p (kmd-sizeof "nv_rm_alloc_inline_header")) 4 #xC1D00001))
        ((= esc-id (d3dkmt-nv-const "NVL_ESC_RM_CONTROL_INLINE"))
         (d3dkmt-ref-set (+ p (kmd-off "nv_rm_control_inline_header" "status")) 4 0)
         (d3dkmt-ref-set (+ p (kmd-sizeof "nv_rm_control_inline_header")) 4 #x01000000))
        ((= esc-id (d3dkmt-nv-const "NVL_ESC_RM_FREE"))
         (d3dkmt-ref-set (+ p (kmd-off "nv_rm_free" "status")) 4 0))))
    (setq *d3dkmt-ref-status* 0)
    0))

(defun d3dkmt-nv-ref-enable (&optional (arch-id #x0190) (device-id #x2684))
  "Evaluated tests: point the shared WDDM reference kernel at a simulated NVIDIA card."
  (setq *d3dkmt-nv-ref-arch* arch-id
        *d3dkmt-nv-ref-device* device-id
        *d3dkmt-ref-mode* :nv
        *d3dkmt-ref-vendor* (d3dkmt-const "PCI_VENDOR_NVIDIA")
        *d3dkmt-ref-device* device-id
        *d3dkmt-ref-qai-fn* #'nv-ref-query-adapter-info
        *d3dkmt-ref-escape-fn* #'nv-ref-escape)
  nil)

(defhost host-d3dkmt-nv-admin-open () u32 (if (eq *d3dkmt-ref-mode* :nv) 1 0))
(defhost host-d3dkmt-nv-admin-close () nil nil)
(defhost host-d3dkmt-nv-admin-ioctl ((code u32) (in-off u32) (in-size u32) (out-off u32) (out-size u32)) s32
  (declare (ignore code in-off in-size out-off out-size))
  (if (eq *d3dkmt-ref-mode* :nv) 0 -1))

;;; ---- NVIDIA WDDM state, multi-SM classification & escapes -------------------------------------------

(defstruct (d3dkmt-nv (:conc-name d3dnv-))
  (adapter (make-d3dkmt-adapter) :type d3dkmt-adapter)
  (arch-id 0 :type u32)
  (impl-id 0 :type u32)
  (sm 0 :type u32)
  (drv-ver 0 :type u32)
  (total-vram-kb 0 :type u32)
  (free-vram-kb 0 :type u32)
  (temp-c 0 :type u32)
  (power-mw 0 :type u32)
  (rm-client 0 :type u32))

(defmacro d3dnv-hadapter (g) `(d3da-hadapter (d3dnv-adapter ,g)))
(defmacro d3dnv-hdevice (g) `(d3da-hdevice (d3dnv-adapter ,g)))
(defmacro d3dnv-vendor (g) `(d3da-vendor (d3dnv-adapter ,g)))
(defmacro d3dnv-device (g) `(d3da-device (d3dnv-adapter ,g)))
(defmacro d3dnv-rev (g) `(d3da-rev (d3dnv-adapter ,g)))
(defmacro d3dnv-luid-lo (g) `(d3da-luid-lo (d3dnv-adapter ,g)))
(defmacro d3dnv-luid-hi (g) `(d3da-luid-hi (d3dnv-adapter ,g)))

(defun d3dkmt-nv-arch-sm-code (arch-id impl-id)
  "Map NVIDIA ARCH-ID (UMDRIVERPRIVATE / MC_GET_ARCH_INFO) + IMPL-ID to numeric SM code (53, 86, 89...), or 0."
  (declare (type u32 arch-id impl-id))
  (let ((major (logand arch-id #xFFFFFFF0))
        (minor (if (/= impl-id 0) impl-id (logand arch-id #xF))))
    (declare (type u32 major minor))
    (case major
      (#x0120 53)                                ; GM20x Maxwell -> src/isa/sm53
      (#x0130 60)                                ; GP10x Pascal
      (#x0140 70)                                ; GV10x Volta
      (#x0160 75)                                ; TU10x Turing -> src/isa/cuda/cost/sm75.lisp
      (#x0170 (if (= minor 0) 80 86))            ; GA100 -> sm80, GA10x -> src/isa/sm86
      (#x0190 89)                                ; AD10x Ada Lovelace -> src/isa/sm89
      (#x01A0 90)                                ; GH100 Hopper -> src/isa/cuda/cost/sm90.lisp
      (#x01B0 (if (>= minor 2) 120 100))         ; GB10x -> sm100, GB20x -> sm120
      (otherwise 0))))

(defun d3dkmt-nv-say-sm (sm)
  "Print numeric SM code SM as smNN, or sm? when unknown."
  (declare (type u32 sm))
  (host-write-string "sm")
  (if (> sm 0)
      (host-write-udec sm)
      (host-write-string "?"))
  nil)

(defun d3dkmt-nv-esc-init (escape-id total-size context-id)
  "Zero the packet block and write an NVDA 1.2 NV** NvlEscapeHeader for ESCAPE-ID."
  (declare (type u32 escape-id total-size context-id))
  (host-d3dkmt-arg-clear)
  (d3dkmt-nv-put 0 "nvl_escape_header" "signature" (d3dkmt-nv-const "NVL_ESC_SIGNATURE"))
  (d3dkmt-nv-put 0 "nvl_escape_header" "version" (d3dkmt-nv-const "NVL_ESC_VERSION_1_2"))
  (d3dkmt-nv-put 0 "nvl_escape_header" "size" total-size)
  (d3dkmt-nv-put 0 "nvl_escape_header" "client_signature" (d3dkmt-nv-const "NVL_ESC_CLIENT_SIGNATURE"))
  (d3dkmt-nv-put 0 "nvl_escape_header" "escape_id" escape-id)
  (d3dkmt-nv-put 0 "nvl_escape_header" "context_id" context-id)
  nil)

(defun d3dkmt-nv-escape-on (g hdevice escape-id total-size context-id)
  "Invoke D3DKMTEscape with explicit HDEVICE handle on packet at offset 0 -> NTSTATUS."
  (declare (type d3dkmt-nv g) (type u32 hdevice escape-id total-size context-id) (ignore escape-id))
  (d3dkmt-escape-on (d3dnv-adapter g) hdevice context-id
                    (d3dkmt-const "D3DKMT_ESCAPE_DRIVERPRIVATE") 0 0 total-size))

(defun d3dkmt-nv-escape (g escape-id total-size context-id)
  "Invoke D3DKMTEscape with G's D3DKMT hDevice handle on packet at offset 0 -> NTSTATUS."
  (declare (type d3dkmt-nv g) (type u32 escape-id total-size context-id))
  (d3dkmt-nv-escape-on g (d3dnv-hdevice g) escape-id total-size context-id))

(defun d3dkmt-nv-query-umdriverprivate-size (g sz)
  (declare (type d3dkmt-nv g) (type u32 sz))
  (host-d3dkmt-arg-clear)
  (host-d3dkmt-arg-set32 0 (d3dkmt-nv-const "NVL_ESC_SIGNATURE"))
  (host-d3dkmt-arg-set32 4 (d3dkmt-nv-const "UMDRIVERPRIVATE_VERSION_1_4"))
  (host-d3dkmt-arg-set32 8 sz)
  (host-d3dkmt-arg-set32 12 (d3dkmt-nv-const "NVL_ESC_CLIENT_SIGNATURE"))
  (d3dkmt-query-adapter-info (d3dnv-adapter g) (d3dkmt-const "KMTQAITYPE_UMDRIVERPRIVATE") 0 sz))

(defun d3dkmt-nv-query-umdriverprivate (g)
  "Query KMTQAITYPE_UMDRIVERPRIVATE (0xCDF8 bytes, fallback 0xC115) -> NTSTATUS; records arch-id, sm, drv-ver."
  (declare (type d3dkmt-nv g))
  (let ((sz (d3dkmt-nv-const "UMDRIVERPRIVATE_SIZE_621"))
        (nt 0))
    (declare (type u32 sz) (type s32 nt))
    (setq nt (d3dkmt-nv-query-umdriverprivate-size g sz))
    (when (/= nt 0)
      (setq sz (d3dkmt-nv-const "UMDRIVERPRIVATE_SIZE_582")
            nt (d3dkmt-nv-query-umdriverprivate-size g sz)))
    (when (= nt 0)
      (let* ((arch (host-d3dkmt-arg-get32 (d3dkmt-nv-const "UMDRIVERPRIVATE_OFF_ARCH_ID")))
             (sm (d3dkmt-nv-arch-sm-code arch 0)))
        (declare (type u32 arch sm))
        (setf (d3dnv-arch-id g) arch
              (d3dnv-sm g) sm))
      (when (>= sz (+ (d3dkmt-nv-const "UMDRIVERPRIVATE_OFF_DRV_VER_621") 4))
        (setf (d3dnv-drv-ver g) (host-d3dkmt-arg-get32 (d3dkmt-nv-const "UMDRIVERPRIVATE_OFF_DRV_VER_621")))))
    nt))

(defun d3dkmt-nv-query-adapter-info-kmd (g)
  "Escape KMD_ADAPTER_INFO (0x01000001); updates G drv-ver -> 1 on success, 0 on error."
  (declare (type d3dkmt-nv g))
  (let ((sz (+ (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES") (d3dkmt-nv-sizeof "nv_kmd_adapter_info"))))
    (declare (type u32 sz))
    (d3dkmt-nv-esc-init (d3dkmt-nv-const "NVL_ESC_KMD_ADAPTER_INFO") sz 0)
    (let ((nt (d3dkmt-nv-escape g (d3dkmt-nv-const "NVL_ESC_KMD_ADAPTER_INFO") sz 0)))
      (declare (type s32 nt))
      (if (= nt 0)
          (progn
            (setf (d3dnv-drv-ver g)
                  (d3dkmt-nv-get (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES") "nv_kmd_adapter_info" "driver_version_num"))
            1)
          0))))

(defun d3dkmt-nv-query-vram (g)
  "Escape KMD_GET_VRAM_MEMORY_INFO (0x01000012); populates total/free VRAM KiB -> 1/0."
  (declare (type d3dkmt-nv g))
  (let ((sz (+ (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES") (d3dkmt-nv-sizeof "nv_kmd_vram_memory_info"))))
    (declare (type u32 sz))
    (d3dkmt-nv-esc-init (d3dkmt-nv-const "NVL_ESC_KMD_GET_VRAM_MEMORY_INFO") sz 0)
    (let ((nt (d3dkmt-nv-escape g (d3dkmt-nv-const "NVL_ESC_KMD_GET_VRAM_MEMORY_INFO") sz 0)))
      (declare (type s32 nt))
      (if (= nt 0)
          (progn
            (setf (d3dnv-total-vram-kb g)
                  (d3dkmt-nv-get (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES") "nv_kmd_vram_memory_info" "total_vram_kb")
                  (d3dnv-free-vram-kb g)
                  (d3dkmt-nv-get (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES") "nv_kmd_vram_memory_info" "free_vram_kb"))
            1)
          0))))

(defun d3dkmt-nv-query-telemetry (g)
  "Escape KMD_NVML_GET_TELEMETRY (0x01000177); populates temp-c and power-mw -> 1/0."
  (declare (type d3dkmt-nv g))
  (let ((sz (+ (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES") (d3dkmt-nv-sizeof "nv_kmd_nvml_telemetry"))))
    (declare (type u32 sz))
    (d3dkmt-nv-esc-init (d3dkmt-nv-const "NVL_ESC_KMD_NVML_GET_TELEMETRY") sz 0)
    (let ((nt (d3dkmt-nv-escape g (d3dkmt-nv-const "NVL_ESC_KMD_NVML_GET_TELEMETRY") sz 0)))
      (declare (type s32 nt))
      (if (= nt 0)
          (progn
            (setf (d3dnv-temp-c g)
                  (d3dkmt-nv-get (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES") "nv_kmd_nvml_telemetry" "temp_c")
                  (d3dnv-power-mw g)
                  (d3dkmt-nv-get (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES") "nv_kmd_nvml_telemetry" "power_mw"))
            1)
          0))))

(defun d3dkmt-nv-rm-alloc-root (g)
  "Allocate an NV01_ROOT_CLIENT handle via RM_ALLOC_INLINE (0x0500002A) over D3DKMTEscape -> hClient or 0."
  (declare (type d3dkmt-nv g))
  (let* ((hdr (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES"))
         (ahdr (d3dkmt-nv-sizeof "nv_rm_alloc_inline_header"))
         (sz (+ hdr ahdr 4)))
    (declare (type u32 hdr ahdr sz))
    (d3dkmt-nv-esc-init (d3dkmt-nv-const "NVL_ESC_RM_ALLOC_INLINE") sz 0)
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "h_root" 0)
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "h_parent" 0)
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "h_new" 0)
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "class" (d3dkmt-nv-const "NV01_ROOT_CLIENT"))
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "params_size" 4)
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "status" 0)
    ;; Use hDevice=0 for adapter-level RM escapes: nvlddmkm returns STATUS_INVALID_PARAMETER on
    ;; RM_CONTROL_INLINE when D3DKMT_ESCAPE.hDevice is non-zero.
    (let ((nt (d3dkmt-nv-escape-on g 0 (d3dkmt-nv-const "NVL_ESC_RM_ALLOC_INLINE") sz 0)))
      (declare (type s32 nt))
      (if (and (= nt 0) (= (d3dkmt-nv-get hdr "nv_rm_alloc_inline_header" "status") 0))
          (let ((hc (host-d3dkmt-arg-get32 (+ hdr ahdr))))
            (declare (type u32 hc))
            (setf (d3dnv-rm-client g) hc)
            hc)
          0))))

(defun d3dkmt-nv-rm-control-inline (g hobject cmd params-size)
  "Invoke RM_CONTROL_INLINE (0x0500002B) with zeroed PARAMS-SIZE payload -> RM status (0 = OK, -1 on NT error)."
  (declare (type d3dkmt-nv g) (type u32 hobject cmd params-size))
  (let* ((hdr (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES"))
         (chdr (d3dkmt-nv-sizeof "nv_rm_control_inline_header"))
         (sz (+ hdr chdr params-size)))
    (declare (type u32 hdr chdr sz))
    (d3dkmt-nv-esc-init (d3dkmt-nv-const "NVL_ESC_RM_CONTROL_INLINE") sz 0)
    (d3dkmt-nv-put hdr "nv_rm_control_inline_header" "h_client" (d3dnv-rm-client g))
    (d3dkmt-nv-put hdr "nv_rm_control_inline_header" "h_object" hobject)
    (d3dkmt-nv-put hdr "nv_rm_control_inline_header" "cmd" cmd)
    (d3dkmt-nv-put hdr "nv_rm_control_inline_header" "params_size" params-size)
    (let ((nt (d3dkmt-nv-escape-on g 0 (d3dkmt-nv-const "NVL_ESC_RM_CONTROL_INLINE") sz 0)))
      (declare (type s32 nt))
      (if (= nt 0)
          (sext 32 (d3dkmt-nv-get hdr "nv_rm_control_inline_header" "status"))
          -1))))

(defun d3dkmt-nv-rm-free (g hroot hparent hobject)
  "Invoke RM_FREE (0x0500000C) over D3DKMTEscape -> RM status (0 = OK, -1 on NT error)."
  (declare (type d3dkmt-nv g) (type u32 hroot hparent hobject))
  (let* ((hdr (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES"))
         (sz (+ hdr (d3dkmt-nv-sizeof "nv_rm_free"))))
    (declare (type u32 hdr sz))
    (d3dkmt-nv-esc-init (d3dkmt-nv-const "NVL_ESC_RM_FREE") sz 0)
    (d3dkmt-nv-put hdr "nv_rm_free" "h_root" hroot)
    (d3dkmt-nv-put hdr "nv_rm_free" "h_parent" hparent)
    (d3dkmt-nv-put hdr "nv_rm_free" "h_object" hobject)
    (let ((nt (d3dkmt-nv-escape-on g 0 (d3dkmt-nv-const "NVL_ESC_RM_FREE") sz 0)))
      (declare (type s32 nt))
      (if (= nt 0)
          (sext 32 (d3dkmt-nv-get hdr "nv_rm_free" "status"))
          -1))))

(defun d3dkmt-nv-open (g)
  "Open the NVIDIA WDDM adapter via shared D3DKMT and create a device handle -> 1, or 0."
  (declare (type d3dkmt-nv g))
  (d3dkmt-open-vendor (d3dnv-adapter g) (d3dkmt-const "PCI_VENDOR_NVIDIA")))

(defun d3dkmt-nv-close (g)
  "Free RM client if allocated, destroy the D3DKMT device, and close the adapter handle."
  (declare (type d3dkmt-nv g))
  (when (and (/= (d3dnv-hadapter g) 0) (/= (d3dnv-rm-client g) 0))
    (let ((hc (d3dnv-rm-client g)))
      (declare (type u32 hc))
      (d3dkmt-nv-rm-free g hc hc hc)
      (setf (d3dnv-rm-client g) 0)))
  (d3dkmt-close (d3dnv-adapter g)))
