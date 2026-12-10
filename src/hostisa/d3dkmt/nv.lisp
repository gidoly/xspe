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
  (architecture :u32) (implementation :u32) (revision :u32) (sub_revision :u8) (_pad0 :u8) (_pad1 :u16))
(defnv-wddm-struct nv0080_alloc_parameters nil
  (device_id :u32) (h_client_share :u32) (h_target_client :u32) (h_target_device :u32) (flags :u32) (_pad0 :u32)
  (va_space_size :u64) (va_start_internal :u64) (va_limit_internal :u64) (va_mode :u32) (_pad1 :u32))
(defnv-wddm-struct nv2080_alloc_parameters nil
  (sub_device_id :u32))
(defnv-wddm-struct nv_vaspace_alloc_params nil
  (index :u32) (flags :u32) (va_size :u64) (va_start_internal :u64) (va_limit_internal :u64)
  (big_page_size :u32) (_pad0 :u32) (va_base :u64) (pasid :u32) (_pad1 :u32))
(defnv-wddm-struct nv_memory_desc_params nil
  (base :u64) (size :u64) (address_space :u32) (cache_attrib :u32))
(defnv-wddm-struct nv_channel_alloc_params nil
  (h_object_error :u32) (h_object_buffer :u32) (gp_fifo_offset :u64) (gp_fifo_entries :u32) (flags :u32)
  (h_context_share :u32) (h_vaspace :u32) (h_handle_vaspace :u32) (h_userd_memory :u32 8)
  (userd_offset :u64 8) (engine_type :u32) (cid :u32) (sub_device_id :u32) (h_object_ecc_error :u32)
  (instance_mem nv_memory_desc_params) (userd_mem nv_memory_desc_params)
  (ramfc_mem nv_memory_desc_params) (mthdbuf_mem nv_memory_desc_params)
  (h_phys_channel_group :u32) (internal_flags :u32)
  (error_notifier_mem nv_memory_desc_params) (ecc_error_notifier_mem nv_memory_desc_params)
  (process_id :u32) (sub_process_id :u32) (encrypt_iv :u32 3) (decrypt_iv :u32 3) (hmac_nonce :u32 8)
  (tpc_config_id :u32) (_pad :u32))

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
      ("NV01_CONTEXT_DMA" #x00000002)
      ("NV01_MEMORY_SYSTEM" #x0000003E)
      ("NV01_MEMORY_LOCAL_USER" #x00000040)
      ("NV01_ROOT_CLIENT" #x00000041)
      ("NV01_DEVICE_0" #x00000080)
      ("NV20_SUBDEVICE_0" #x00002080)
      ("FERMI_VASPACE_A" #x000090F1)
      ("MAXWELL_CHANNEL_GPFIFO_A" #x0000B06F)
      ("PASCAL_CHANNEL_GPFIFO_A" #x0000C06F)
      ("VOLTA_CHANNEL_GPFIFO_A" #x0000C36F)
      ("TURING_CHANNEL_GPFIFO_A" #x0000C46F)
      ("AMPERE_CHANNEL_GPFIFO_A" #x0000C56F)
      ("AMPERE_COMPUTE_B" #x0000C7C0)
      ("HOPPER_CHANNEL_GPFIFO_A" #x0000C86F)
      ("BLACKWELL_CHANNEL_GPFIFO_A" #x0000C96F)
      ("ADA_COMPUTE_A" #x0000C9C0)
      ("NV2080_ENGINE_TYPE_GR0" 1)
      ("NV_GPFIFO_FMT_MAXWELL" 0)
      ("NV_GPFIFO_FMT_TURING" 1)
      ("NV_GPFIFO_FMT_HOPPER" 2)
      ("NV_PB_MODE_INCREMENT" 1)
      ("NV_PB_MODE_NON_INCREMENT" 3)
      ("NV_PB_MODE_INCREMENT_ONCE" 5)
      ("NVC56F_SET_OBJECT" #x0000)
      ("NVC56F_NOP" #x0008)
      ("NVC56F_SEMAPHOREA" #x0010)
      ("NVC56F_SEMAPHOREB" #x0014)
      ("NVC56F_SEMAPHOREC" #x0018)
      ("NVC56F_SEMAPHORED" #x001C)
      ("NVC56F_WFI" #x0078)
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
         (when (= (d3dkmt-ref-get (+ p (kmd-off "nv_rm_alloc_inline_header" "class")) 4)
                  (d3dkmt-nv-const "NV01_ROOT_CLIENT"))
           (d3dkmt-ref-set (+ p (kmd-sizeof "nv_rm_alloc_inline_header")) 4 #xC1D00001)))
        ((= esc-id (d3dkmt-nv-const "NVL_ESC_RM_CONTROL_INLINE"))
         (let ((cmd (d3dkmt-ref-get (+ p (kmd-off "nv_rm_control_inline_header" "cmd")) 4))
               (cp (+ p (kmd-sizeof "nv_rm_control_inline_header"))))
           (d3dkmt-ref-set (+ p (kmd-off "nv_rm_control_inline_header" "status")) 4 0)
           (if (= cmd (d3dkmt-nv-const "NV2080_CTRL_CMD_MC_GET_ARCH_INFO"))
               (progn
                 (d3dkmt-ref-set (+ cp (kmd-off "nv_rm_mc_arch_info" "architecture")) 4 *d3dkmt-nv-ref-arch*)
                 (d3dkmt-ref-set (+ cp (kmd-off "nv_rm_mc_arch_info" "implementation")) 4 2)
                 (d3dkmt-ref-set (+ cp (kmd-off "nv_rm_mc_arch_info" "revision")) 4 #xA1)
                 (d3dkmt-ref-set (+ cp (kmd-off "nv_rm_mc_arch_info" "sub_revision")) 1 0))
               (d3dkmt-ref-set cp 4 #x01000000))))
        ((= esc-id (d3dkmt-nv-const "NVL_ESC_RM_BIND_CONTEXT_DMA"))
         (d3dkmt-ref-set (+ p (kmd-off "nv_rm_bind_context_dma" "status")) 4 0))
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

;;; ---- GPFIFO & pushbuffer encoders ([NVDRIVER-WIN] src/nvidia/src/channels.rs) ---------------------

(defun d3dkmt-nv-gpfifo-encode (fmt addr bytes wait-p)
  "Encode a 64-bit GPFIFO entry for FMT (MAXWELL=0, TURING=1, HOPPER=2), 4B-aligned ADDR/BYTES -> u64 or 0."
  (declare (type u32 fmt bytes wait-p) (type u64 addr))
  (when (or (/= (logand addr 3) 0) (/= (logand bytes 3) 0) (= bytes 0) (> (ash bytes -2) #x1FFFFF))
    (return-from d3dkmt-nv-gpfifo-encode 0))
  (let* ((end (+ addr (1- bytes)))
         (low-mask #xFFFFFFFFFF))
    (declare (type u64 end low-mask))
    (when (and (< fmt 2) (> end low-mask))
      (return-from d3dkmt-nv-gpfifo-encode 0))
    (let ((lo (logand (wrap 32 addr) #xFFFFFFFC))
          (hi (logior (logand (wrap 32 (ash addr -32)) #xFF)
                      (ash (ash bytes -2) 10)
                      (if (= fmt (d3dkmt-nv-const "NV_GPFIFO_FMT_MAXWELL")) (ash 1 8) 0)
                      (if (/= wait-p 0) (ash 1 31) 0))))
      (declare (type u32 lo hi))
      (logior (wrap 64 lo) (ash (wrap 64 hi) 32)))))

(defun d3dkmt-nv-pb-header (mode method subchannel count)
  "Encode a 32-bit pushbuffer method header (MODE=1 Inc/3 NonInc/5 IncOnce, byte offset METHOD) -> u32 or 0."
  (declare (type u32 mode method subchannel count))
  (when (or (/= (logand method 3) 0) (> (ash method -2) #xFFF) (> subchannel 7) (= count 0) (> count #x1FFF))
    (return-from d3dkmt-nv-pb-header 0))
  (when (and (/= mode 1) (/= mode 3) (/= mode 5))
    (return-from d3dkmt-nv-pb-header 0))
  (logior (ash mode 29) (ash count 16) (ash subchannel 13) (ash method -2)))

;;; ---- RM object allocations, MC arch query & WDDM execution context ---------------------------------

(defun d3dkmt-nv-rm-alloc-inline (g hroot hparent hnew class params-size)
  "Invoke RM_ALLOC_INLINE (0x0500002A) with caller-populated inline payload -> RM status (0 = OK, -1 on NT error)."
  (declare (type d3dkmt-nv g) (type u32 hroot hparent hnew class params-size))
  (let* ((hdr (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES"))
         (ahdr (d3dkmt-nv-sizeof "nv_rm_alloc_inline_header"))
         (sz (+ hdr ahdr params-size)))
    (declare (type u32 hdr ahdr sz))
    (d3dkmt-nv-put 0 "nvl_escape_header" "signature" (d3dkmt-nv-const "NVL_ESC_SIGNATURE"))
    (d3dkmt-nv-put 0 "nvl_escape_header" "version" (d3dkmt-nv-const "NVL_ESC_VERSION_1_2"))
    (d3dkmt-nv-put 0 "nvl_escape_header" "size" sz)
    (d3dkmt-nv-put 0 "nvl_escape_header" "client_signature" (d3dkmt-nv-const "NVL_ESC_CLIENT_SIGNATURE"))
    (d3dkmt-nv-put 0 "nvl_escape_header" "escape_id" (d3dkmt-nv-const "NVL_ESC_RM_ALLOC_INLINE"))
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "h_root" hroot)
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "h_parent" hparent)
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "h_new" hnew)
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "class" class)
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "params_size" params-size)
    (d3dkmt-nv-put hdr "nv_rm_alloc_inline_header" "status" 0)
    (let ((nt (d3dkmt-nv-escape-on g 0 (d3dkmt-nv-const "NVL_ESC_RM_ALLOC_INLINE") sz 0)))
      (declare (type s32 nt))
      (if (= nt 0)
          (sext 32 (d3dkmt-nv-get hdr "nv_rm_alloc_inline_header" "status"))
          -1))))

(defun d3dkmt-nv-rm-alloc-device (g hnew)
  "Allocate an NV01_DEVICE_0 handle HNEW under G's RM client -> RM status (0 = OK)."
  (declare (type d3dkmt-nv g) (type u32 hnew))
  (let ((hc (d3dnv-rm-client g)))
    (declare (type u32 hc))
    (host-d3dkmt-arg-clear)
    (d3dkmt-nv-rm-alloc-inline g hc hc hnew (d3dkmt-nv-const "NV01_DEVICE_0")
                               (d3dkmt-nv-sizeof "nv0080_alloc_parameters"))))

(defun d3dkmt-nv-rm-alloc-subdevice (g hdevice hnew subdev-id)
  "Allocate an NV20_SUBDEVICE_0 handle HNEW under HDEVICE -> RM status (0 = OK)."
  (declare (type d3dkmt-nv g) (type u32 hdevice hnew subdev-id))
  (let ((off (+ (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES") (d3dkmt-nv-sizeof "nv_rm_alloc_inline_header"))))
    (declare (type u32 off))
    (host-d3dkmt-arg-clear)
    (d3dkmt-nv-put off "nv2080_alloc_parameters" "sub_device_id" subdev-id)
    (d3dkmt-nv-rm-alloc-inline g (d3dnv-rm-client g) hdevice hnew (d3dkmt-nv-const "NV20_SUBDEVICE_0")
                               (d3dkmt-nv-sizeof "nv2080_alloc_parameters"))))

(defun d3dkmt-nv-rm-alloc-vaspace (g hdevice hnew)
  "Allocate a FERMI_VASPACE_A handle HNEW under HDEVICE -> RM status (0 = OK)."
  (declare (type d3dkmt-nv g) (type u32 hdevice hnew))
  (host-d3dkmt-arg-clear)
  (d3dkmt-nv-rm-alloc-inline g (d3dnv-rm-client g) hdevice hnew (d3dkmt-nv-const "FERMI_VASPACE_A")
                             (d3dkmt-nv-sizeof "nv_vaspace_alloc_params")))

(defun d3dkmt-nv-rm-get-arch-info (g hsubdev)
  "Query NV2080_CTRL_CMD_MC_GET_ARCH_INFO (16B) on HSUBDEV; updates G arch-id, impl-id, sm -> RM status."
  (declare (type d3dkmt-nv g) (type u32 hsubdev))
  (let* ((hdr (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES"))
         (chdr (d3dkmt-nv-sizeof "nv_rm_control_inline_header"))
         (st (d3dkmt-nv-rm-control-inline g hsubdev (d3dkmt-nv-const "NV2080_CTRL_CMD_MC_GET_ARCH_INFO")
                                          (d3dkmt-nv-sizeof "nv_rm_mc_arch_info"))))
    (declare (type u32 hdr chdr) (type s32 st))
    (when (= st 0)
      (let* ((p (+ hdr chdr))
             (arch (d3dkmt-nv-get p "nv_rm_mc_arch_info" "architecture"))
             (impl (d3dkmt-nv-get p "nv_rm_mc_arch_info" "implementation")))
        (declare (type u32 p arch impl))
        (setf (d3dnv-arch-id g) arch
              (d3dnv-impl-id g) impl
              (d3dnv-sm g) (d3dkmt-nv-arch-sm-code arch impl))))
    st))

(defun d3dkmt-nv-rm-bind-context-dma (g hchannel hctx-dma)
  "Invoke RM_BIND_CONTEXT_DMA (0x0500001E) -> RM status (0 = OK, -1 on NT error)."
  (declare (type d3dkmt-nv g) (type u32 hchannel hctx-dma))
  (let* ((hdr (d3dkmt-nv-const "NVL_ESC_HEADER_BYTES"))
         (sz (+ hdr (d3dkmt-nv-sizeof "nv_rm_bind_context_dma"))))
    (declare (type u32 hdr sz))
    (d3dkmt-nv-esc-init (d3dkmt-nv-const "NVL_ESC_RM_BIND_CONTEXT_DMA") sz 0)
    (d3dkmt-nv-put hdr "nv_rm_bind_context_dma" "h_client" (d3dnv-rm-client g))
    (d3dkmt-nv-put hdr "nv_rm_bind_context_dma" "h_channel" hchannel)
    (d3dkmt-nv-put hdr "nv_rm_bind_context_dma" "h_ctx_dma" hctx-dma)
    (let ((nt (d3dkmt-nv-escape-on g 0 (d3dkmt-nv-const "NVL_ESC_RM_BIND_CONTEXT_DMA") sz 0)))
      (declare (type s32 nt))
      (if (= nt 0)
          (sext 32 (d3dkmt-nv-get hdr "nv_rm_bind_context_dma" "status"))
          -1))))

(defstruct (d3dkmt-nv-exec (:conc-name d3dnvx-))
  (hpaging-queue 0 :type u32)
  (hpaging-sync 0 :type u32)
  (hfence 0 :type u32)
  (fence-cpu-va 0 :type u64)
  (fence-gpu-va 0 :type u64)
  (hcmd-alloc 0 :type u32)
  (cmd-cpu-va 0 :type u64)
  (cmd-gpu-va 0 :type u64)
  (cmd-bytes 0 :type u32)
  (hcontext 0 :type u32)
  (hhw-queue 0 :type u32)
  (hhw-fence 0 :type u32)
  (hw-fence-cpu-va 0 :type u64)
  (hw-fence-gpu-va 0 :type u64)
  (progress-id 0 :type u64))

(defun d3dkmt-nv-exec-close (e g)
  "Destroy all WDDM execution objects held by E on G."
  (declare (type d3dkmt-nv-exec e) (type d3dkmt-nv g))
  (let ((a (d3dnv-adapter g)))
    (when (/= (d3dnvx-hhw-queue e) 0)
      (d3dkmt-destroy-hw-queue (d3dnvx-hhw-queue e))
      (setf (d3dnvx-hhw-queue e) 0 (d3dnvx-hhw-fence e) 0))
    (when (/= (d3dnvx-hcontext e) 0)
      (d3dkmt-destroy-context (d3dnvx-hcontext e))
      (setf (d3dnvx-hcontext e) 0))
    (when (/= (d3dnvx-cmd-gpu-va e) 0)
      (d3dkmt-free-gpu-va a (d3dnvx-cmd-gpu-va e) (wrap 64 (d3dnvx-cmd-bytes e)))
      (setf (d3dnvx-cmd-gpu-va e) 0))
    (when (or (/= (d3dnvx-hcmd-alloc e) 0) (/= (d3dnvx-cmd-cpu-va e) 0))
      (d3dkmt-destroy-alloc-sysmem a (d3dnvx-hcmd-alloc e) (d3dnvx-cmd-cpu-va e))
      (setf (d3dnvx-hcmd-alloc e) 0 (d3dnvx-cmd-cpu-va e) 0))
    (when (/= (d3dnvx-hfence e) 0)
      (d3dkmt-destroy-sync-object (d3dnvx-hfence e))
      (setf (d3dnvx-hfence e) 0 (d3dnvx-fence-cpu-va e) 0 (d3dnvx-fence-gpu-va e) 0))
    (when (/= (d3dnvx-hpaging-queue e) 0)
      (d3dkmt-destroy-paging-queue (d3dnvx-hpaging-queue e))
      (setf (d3dnvx-hpaging-queue e) 0 (d3dnvx-hpaging-sync e) 0)))
  (setf (d3dnvx-cmd-bytes e) 0 (d3dnvx-progress-id e) 0)
  nil)

(defun d3dkmt-nv-exec-open (e g cmd-bytes)
  "Create WDDM paging queue, monitored fence, mapped sysmem command buffer, virtual context and HwQueue -> 1 or 0."
  (declare (type d3dkmt-nv-exec e) (type d3dkmt-nv g) (type u32 cmd-bytes))
  (d3dkmt-nv-exec-close e g)
  (let ((a (d3dnv-adapter g))
        (pages (wrap 32 (ash (+ (wrap 64 cmd-bytes) 4095) -12)))
        (st 0))
    (declare (type u32 pages) (type s32 st))
    (when (= pages 0) (return-from d3dkmt-nv-exec-open 0))
    (setq st (d3dkmt-create-paging-queue a 0 0 0))
    (when (/= st 0) (d3dkmt-nv-exec-close e g) (return-from d3dkmt-nv-exec-open 0))
    (setf (d3dnvx-hpaging-queue e) (d3dkmt-get 0 "d3dkmt_createpagingqueue" "hpaging_queue")
          (d3dnvx-hpaging-sync e) (d3dkmt-get 0 "d3dkmt_createpagingqueue" "hsync_object"))
    (setq st (d3dkmt-create-monitored-fence a 0 1 0 0))
    (when (/= st 0) (d3dkmt-nv-exec-close e g) (return-from d3dkmt-nv-exec-open 0))
    (setf (d3dnvx-hfence e) (d3dkmt-get 0 "d3dkmt_createsynchronizationobject2" "hsync_object")
          (d3dnvx-fence-cpu-va e) (d3dkmt-get 0 "d3dkmt_createsynchronizationobject2" "fence_value_cpu_va")
          (d3dnvx-fence-gpu-va e) (d3dkmt-get 0 "d3dkmt_createsynchronizationobject2" "fence_value_gpu_va"))
    (let* ((sz (* pages 4096))
           (ha (d3dkmt-create-alloc-sysmem a (wrap 64 sz) 0)))
      (declare (type u32 sz ha))
      (when (= ha 0) (d3dkmt-nv-exec-close e g) (return-from d3dkmt-nv-exec-open 0))
      (setf (d3dnvx-hcmd-alloc e) ha
            (d3dnvx-cmd-cpu-va e) (host-d3dkmt-arg-get64 0)
            (d3dnvx-cmd-bytes e) sz))
    (setq st (d3dkmt-map-gpu-va (d3dnvx-hpaging-queue e) (d3dnvx-hcmd-alloc e)
                                0 (wrap 64 pages) (wrap 64 (d3dkmt-const "D3DDDI_ALLOCATION_PROTECTION_WRITE")) 0))
    (when (and (/= st 0) (/= st (d3dkmt-const "NT_STATUS_PENDING")))
      (d3dkmt-nv-exec-close e g)
      (return-from d3dkmt-nv-exec-open 0))
    (setf (d3dnvx-cmd-gpu-va e) (d3dkmt-get 0 "d3dddi_mapgpuvirtualaddress" "virtual_address"))
    (let ((pfence (d3dkmt-get 0 "d3dddi_mapgpuvirtualaddress" "paging_fence_value")))
      (declare (type u64 pfence))
      (when (and (> pfence 0) (/= (d3dnvx-hpaging-sync e) 0))
        (setq st (d3dkmt-wait-from-cpu a (d3dnvx-hpaging-sync e) pfence 0))
        (when (/= st 0) (d3dkmt-nv-exec-close e g) (return-from d3dkmt-nv-exec-open 0))))
    (let ((hc (d3dkmt-create-context-virtual a 0 1 (d3dkmt-const "D3DDDI_CREATECONTEXTFLAGS_HW_QUEUE_SUPPORTED") 0 0)))
      (declare (type u32 hc))
      (when (= hc 0) (d3dkmt-nv-exec-close e g) (return-from d3dkmt-nv-exec-open 0))
      (setf (d3dnvx-hcontext e) hc))
    (setq st (d3dkmt-create-hw-queue (d3dnvx-hcontext e) 0 0 0 0))
    (when (/= st 0) (d3dkmt-nv-exec-close e g) (return-from d3dkmt-nv-exec-open 0))
    (setf (d3dnvx-hhw-queue e) (d3dkmt-get 0 "d3dkmt_createhwqueue" "hhw_queue")
          (d3dnvx-hhw-fence e) (d3dkmt-get 0 "d3dkmt_createhwqueue" "hhw_queue_progress_fence")
          (d3dnvx-hw-fence-cpu-va e) (d3dkmt-get 0 "d3dkmt_createhwqueue" "fence_cpu_va")
          (d3dnvx-hw-fence-gpu-va e) (d3dkmt-get 0 "d3dkmt_createhwqueue" "fence_gpu_va"))
    1))

(defun d3dkmt-nv-exec-write-nop (e words)
  "Write WORDS 32-bit pushbuffer NOP methods into E's mapped sysmem command buffer."
  (declare (type d3dkmt-nv-exec e) (type u32 words))
  (let ((bytes (* words 4)))
    (declare (type u32 bytes))
    (when (or (= (d3dnvx-cmd-cpu-va e) 0) (> bytes (d3dnvx-cmd-bytes e)))
      (return-from d3dkmt-nv-exec-write-nop 0))
    (host-d3dkmt-arg-clear)
    (let ((hdr (d3dkmt-nv-pb-header (d3dkmt-nv-const "NV_PB_MODE_NON_INCREMENT") (d3dkmt-nv-const "NVC56F_NOP") 0 1))
          (i 0))
      (declare (type u32 hdr i))
      (when (> words 0)
        (host-d3dkmt-arg-set32 0 hdr)
        (setq i 1)
        (loop while (< i words) do
          (host-d3dkmt-arg-set32 (* i 4) 0)
          (incf i))))
    (host-d3dkmt-write-mem (d3dnvx-cmd-cpu-va e) 0 bytes)
    bytes))

(defun d3dkmt-nv-exec-submit-hwq (e cmd-bytes)
  "Submit CMD-BYTES from E's mapped command buffer via D3DKMTSubmitCommandToHwQueue -> NTSTATUS."
  (declare (type d3dkmt-nv-exec e) (type u32 cmd-bytes))
  (let ((fid (+ (d3dnvx-progress-id e) 1)))
    (declare (type u64 fid))
    (setf (d3dnvx-progress-id e) fid)
    (d3dkmt-submit-command-to-hw-queue (d3dnvx-hhw-queue e) fid (d3dnvx-cmd-gpu-va e) cmd-bytes 0 0)))

(defun d3dkmt-nv-exec-sync-fence (e g val)
  "Signal monitored fence to VAL from E's GPU context and wait on CPU -> 1 when fence >= VAL, else 0."
  (declare (type d3dkmt-nv-exec e) (type d3dkmt-nv g) (type u64 val))
  (let ((st (d3dkmt-signal-from-gpu (d3dnvx-hcontext e) (d3dnvx-hfence e) val)))
    (declare (type s32 st))
    (when (/= st 0) (return-from d3dkmt-nv-exec-sync-fence 0))
    (setq st (d3dkmt-wait-from-cpu (d3dnv-adapter g) (d3dnvx-hfence e) val 0))
    (when (/= st 0) (return-from d3dkmt-nv-exec-sync-fence 0))
    (let ((got (host-d3dkmt-read-u64 (d3dnvx-fence-cpu-va e))))
      (declare (type u64 got))
      (if (>= got val) 1 0))))
