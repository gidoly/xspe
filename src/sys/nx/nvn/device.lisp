;;;; device.lisp - NVNdevice and NVNdeviceBuilder.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c (nvn_Device*) and
;;;; docs/layers/gpu/nvn.md ([SCARLETNX]).

(in-package :sys.nx.nvn)

(defun nvn-device-builder-set-defaults (b)
  (declare (type (unsigned-byte 64) b))
  (nw32 (+ b +devb-flags+) 0)
  nil)

(defun nvn-device-builder-set-flags (b flags)
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) flags))
  (nw32 (+ b +devb-flags+) flags)
  nil)

(defun nvn-device-builder-get-flags (b)
  (declare (type (unsigned-byte 64) b))
  (nr32 (+ b +devb-flags+)))

(defun nvn-device-initialize (dev builder)
  "initialize NVNdevice DEV from NVNdeviceBuilder BUILDER -> 1"
  (declare (type (unsigned-byte 64) dev builder))
  (when (or (= dev 0) (= builder 0))
    (return-from nvn-device-initialize 0))
  (nw32 (+ dev +dev-magic+) +nvn-magic-dev+)
  (nw32 (+ dev +dev-flags+) (nr32 (+ builder +devb-flags+)))
  (nw32 (+ dev +dev-origin+) +nvn-origin-lower-left+)
  (nw32 (+ dev +dev-depth-mode+) +nvn-depth-minus-w+)
  (setq *nvn-device* dev)
  1)

(defun nvn-device-finalize (dev)
  (declare (type (unsigned-byte 64) dev))
  (unless (= dev 0)
    (nw32 (+ dev +dev-magic+) 0)
    (when (= *nvn-device* dev)
      (setq *nvn-device* 0)))
  nil)

(defun nvn-device-set-window-origin-mode (dev mode)
  (declare (type (unsigned-byte 64) dev) (type (unsigned-byte 32) mode))
  (if (or (= mode +nvn-origin-lower-left+) (= mode +nvn-origin-upper-left+))
      (nw32 (+ dev +dev-origin+) mode)
      (when (nvn-refuse 3)
        (say 0 "nvn: window origin mode " (udec mode) " is invalid: keeping " (udec (nr32 (+ dev +dev-origin+))))))
  nil)

(defun nvn-device-get-window-origin-mode (dev)
  (declare (type (unsigned-byte 64) dev))
  (nr32 (+ dev +dev-origin+)))

(defun nvn-device-set-depth-mode (dev mode)
  (declare (type (unsigned-byte 64) dev) (type (unsigned-byte 32) mode))
  (if (or (= mode +nvn-depth-minus-w+) (= mode +nvn-depth-zero+))
      (nw32 (+ dev +dev-depth-mode+) mode)
      (when (nvn-refuse 4)
        (say 0 "nvn: depth mode " (udec mode) " is invalid: keeping " (udec (nr32 (+ dev +dev-depth-mode+))))))
  nil)

(defun nvn-device-get-depth-mode (dev)
  (declare (type (unsigned-byte 64) dev))
  (nr32 (+ dev +dev-depth-mode+)))

;; Disjoint scratch inside unused tail of +hook-base+ (+0xDF00..+0xDF23) for probing guest nvnDeviceGetInteger.
(defconstant +nvn-driver-scratch-name+ (+ os.horizon.nn::+hook-base+ #xDF00))
(defconstant +nvn-driver-scratch-out+  (+ os.horizon.nn::+hook-base+ #xDF20))

(defun nvn-driver-ver-slot (what)
  "Map a NULL-safe NVN_DEVICE_INFO_* version query ID to its *NVN-DRIVER-VER* slot 0..5, or 6 if not probed."
  (declare (type (unsigned-byte 32) what))
  (case what (#x00 0) (#x01 1) (#x2E 2) (#x2F 3) (#x30 4) (#x31 5) (otherwise 6)))

(defun nvn-driver-ver-enum (slot)
  (declare (type (unsigned-byte 32) slot))
  (case slot (0 #x00) (1 #x01) (2 #x2E) (3 #x2F) (4 #x30) (otherwise #x31)))

(defun nvn-driver-probe-get-integer (fn)
  "Invoke guest nvnDeviceGetInteger(NULL, pname, out) via hook-call-guest for NULL-safe API/GLSLC version queries."
  (declare (type (unsigned-byte 64) fn))
  (when (or (= fn 0) (/= (logand fn 3) 0)
            (and (or (< fn os.horizon.nn::+hook-base+) (>= fn (+ os.horizon.nn::+hook-base+ #x200000)))
                 (< (os.horizon.kernel::vm-readable-len fn 4) 4)))
    (return-from nvn-driver-probe-get-integer 0))
  (let ((mask 0))
    (declare (type (unsigned-byte 32) mask))
    (dotimes (k 6)
      (let ((pname (nvn-driver-ver-enum k)))
        (declare (type (unsigned-byte 32) pname))
        (nw32 +nvn-driver-scratch-out+ #xFFFFFFFF)
        (when (= (os.horizon.nn::hook-call-guest fn 0 pname +nvn-driver-scratch-out+ 0) 1)
          (let ((v (nr32 +nvn-driver-scratch-out+)))
            (declare (type (unsigned-byte 32) v))
            (when (and (/= v #xFFFFFFFF) (<= v #xFFFF) (or (/= k 0) (> v 0)))
              (setf (aref *nvn-driver-ver* k) v
                    mask (logior mask (ash 1 k))))))))
    (if (logbitp 0 mask)
        (progn
          (setq *nvn-driver-ver-mask* mask)
          (say 1 "nvn: guest driver reports API "
               (udec (aref *nvn-driver-ver* 0)) "." (udec (aref *nvn-driver-ver* 1))
               " (GLSLC " (udec (if (logbitp 3 mask) (aref *nvn-driver-ver* 3) os.horizon:+nvn-glslc-min-major+))
               "." (udec (if (logbitp 5 mask) (aref *nvn-driver-ver* 5) os.horizon:+nvn-glslc-min-minor+))
               ".." (udec (if (logbitp 2 mask) (aref *nvn-driver-ver* 2) os.horizon:+nvn-glslc-max-major+))
               "." (udec (if (logbitp 4 mask) (aref *nvn-driver-ver* 4) os.horizon:+nvn-glslc-max-minor+)) ")")
          1)
        0)))

(defun nvn-driver-probe-bootstrap (cpu)
  "Once on the first nvnBootstrapLoader call, resolve and query the guest driver's own nvnDeviceGetInteger."
  (declare (type a64 cpu))
  (when (/= *nvn-driver-probed* 0)
    (return-from nvn-driver-probe-bootstrap nil))
  (setq *nvn-driver-probed* 1)
  (when (or (= os.horizon.nn::*hook-depth* 0) (= os.horizon.nn::*hook-on-kcpu* 0))
    (return-from nvn-driver-probe-bootstrap nil))
  (let* ((site os.horizon.nn::*hook-site*)
         (tramp (if (and (< site 2048) (= (aref os.horizon.nn::*hook-site-tramp* site) 1))
                    (os.horizon.nn::hook-tramp-at site)
                    0)))
    (declare (type (unsigned-byte 32) site) (type (unsigned-byte 64) tramp))
    (when (= tramp 0)
      (return-from nvn-driver-probe-bootstrap nil))
    ;; Write NUL-terminated "nvnDeviceGetInteger" into the disjoint +hook-base+ scratch slot.
    (nw32 (+ +nvn-driver-scratch-name+  0) #x446E766E)
    (nw32 (+ +nvn-driver-scratch-name+  4) #x63697665)
    (nw32 (+ +nvn-driver-scratch-name+  8) #x74654765)
    (nw32 (+ +nvn-driver-scratch-name+ 12) #x65746E49)
    (nw32 (+ +nvn-driver-scratch-name+ 16) #x00726567)
    (when (= (os.horizon.nn::hook-call-guest tramp +nvn-driver-scratch-name+ 0 0 0) 1)
      (let ((fn (aref (a64-x cpu) (os.horizon.nn::hook-res-reg))))
        (declare (type (unsigned-byte 64) fn))
        ;; Reject our own hook stub region; if the guest function was patched by hook-install, use its trampoline.
        (when (and (/= fn 0) (= (logand fn 3) 0)
                   (or (< fn os.horizon.nn::+hook-base+) (>= fn (+ os.horizon.nn::+hook-base+ #x200000)))
                   (>= (os.horizon.kernel::vm-readable-len fn 4) 4))
          (let ((w (nr32 fn)))
            (declare (type (unsigned-byte 32) w))
            (when (= (logand w #xFFE0001F) #xD4000001)
              (let ((imm (ldb (byte 16 5) w)))
                (declare (type (unsigned-byte 32) imm))
                (setq fn (if (and (> imm os.horizon.nn::+hook-trap+)
                                  (< (- imm os.horizon.nn::+hook-trap+ 1) 2048)
                                  (= (aref os.horizon.nn::*hook-site-tramp* (- imm os.horizon.nn::+hook-trap+ 1)) 1))
                             (os.horizon.nn::hook-tramp-at (- imm os.horizon.nn::+hook-trap+ 1))
                             0)))))
          (unless (= fn 0)
            (nvn-driver-probe-get-integer fn))))))
  nil)

(defun nvn-device-info-default (what)
  "standard GM20B NVN_DEVICE_INFO_* value (NVN 55.17, ScarletNX nvn_object.c [SCARLETNX])"
  (declare (type (unsigned-byte 32) what))
  (case what
    (#x00 os.horizon:+nvn-api-major+)         ; API_MAJOR_VERSION
    (#x01 os.horizon:+nvn-api-minor+)         ; API_MINOR_VERSION
    (#x02 14)         ; UNIFORM_BUFFER_BINDINGS_PER_STAGE
    (#x03 #x10000)    ; MAX_UNIFORM_BUFFER_SIZE
    (#x04 #x100)      ; UNIFORM_BUFFER_ALIGNMENT
    (#x05 8)          ; COLOR_BUFFER_BINDINGS
    (#x06 16)         ; VERTEX_BUFFER_BINDINGS
    (#x07 4)          ; TRANSFORM_FEEDBACK_BUFFER_BINDINGS
    (#x08 16)         ; SHADER_STORAGE_BUFFER_BINDINGS_PER_STAGE
    (#x09 32)         ; TEXTURE_BINDINGS_PER_STAGE
    (#x0A 16)         ; COUNTER_ALIGNMENT
    (#x0B 4)          ; TRANSFORM_FEEDBACK_BUFFER_ALIGNMENT
    (#x0C 4)          ; TRANSFORM_FEEDBACK_CONTROL_ALIGNMENT
    (#x0D 4)          ; INDIRECT_DRAW_ALIGNMENT
    (#x0E 16)         ; VERTEX_ATTRIBUTES
    (#x0F 32)         ; TEXTURE_DESCRIPTOR_SIZE
    (#x10 32)         ; SAMPLER_DESCRIPTOR_SIZE
    (#x11 256)        ; RESERVED_TEXTURE_DESCRIPTORS
    (#x12 256)        ; RESERVED_SAMPLER_DESCRIPTORS
    (#x13 4)          ; COMMAND_BUFFER_COMMAND_ALIGNMENT
    (#x14 8)          ; COMMAND_BUFFER_CONTROL_ALIGNMENT
    (#x15 #x200)      ; COMMAND_BUFFER_MIN_COMMAND_SIZE
    (#x16 #x100)      ; COMMAND_BUFFER_MIN_CONTROL_SIZE
    (#x17 2)          ; SHADER_SCRATCH_MEMORY_SCALE_FACTOR_MINIMUM
    (#x18 256)        ; SHADER_SCRATCH_MEMORY_SCALE_FACTOR_RECOMMENDED
    (#x19 #x1000)     ; SHADER_SCRATCH_MEMORY_ALIGNMENT
    (#x1A #x20000)    ; SHADER_SCRATCH_MEMORY_GRANULARITY
    (#x1B 16)         ; MAX_TEXTURE_ANISOTROPY
    (#x1C 1536)       ; MAX_COMPUTE_WORK_GROUP_SIZE_X
    (#x1D 1024)       ; MAX_COMPUTE_WORK_GROUP_SIZE_Y
    (#x1E 64)         ; MAX_COMPUTE_WORK_GROUP_SIZE_Z
    (#x1F 1536)       ; MAX_COMPUTE_WORK_GROUP_SIZE_THREADS
    (#x20 65535)      ; MAX_COMPUTE_DISPATCH_WORK_GROUPS_X
    (#x21 65535)      ; MAX_COMPUTE_DISPATCH_WORK_GROUPS_Y
    (#x22 65535)      ; MAX_COMPUTE_DISPATCH_WORK_GROUPS_Z
    (#x23 8)          ; IMAGE_BINDINGS_PER_STAGE
    (#x24 #x100000)   ; MAX_TEXTURE_POOL_SIZE
    (#x25 4096)       ; MAX_SAMPLER_POOL_SIZE
    (#x26 16)         ; MAX_VIEWPORTS
    (#x27 #x1000)     ; MEMPOOL_TEXTURE_OBJECT_PAGE_ALIGNMENT
    (#x28 1)          ; SUPPORTS_MIN_MAX_FILTERING
    (#x29 1)          ; SUPPORTS_STENCIL8_FORMAT
    (#x2A 1)          ; SUPPORTS_ASTC_FORMATS
    (#x2B #x40000)    ; L2_SIZE
    (#x2C 15)         ; MAX_TEXTURE_LEVELS
    (#x2D 2048)       ; MAX_TEXTURE_LAYERS
    (#x2E os.horizon:+nvn-glslc-max-major+)   ; GLSLC_MAX_SUPPORTED_GPU_CODE_MAJOR_VERSION
    (#x2F os.horizon:+nvn-glslc-min-major+)   ; GLSLC_MIN_SUPPORTED_GPU_CODE_MAJOR_VERSION
    (#x30 os.horizon:+nvn-glslc-max-minor+)   ; GLSLC_MAX_SUPPORTED_GPU_CODE_MINOR_VERSION
    (#x31 os.horizon:+nvn-glslc-min-minor+)   ; GLSLC_MIN_SUPPORTED_GPU_CODE_MINOR_VERSION
    (#x32 1)          ; SUPPORTS_CONSERVATIVE_RASTER
    (#x33 8)          ; SUBPIXEL_BITS
    (#x34 8)          ; MAX_SUBPIXEL_BIAS_BITS
    (#x35 4)          ; INDIRECT_DISPATCH_ALIGNMENT
    (#x36 32)         ; ZCULL_SAVE_RESTORE_ALIGNMENT
    (#x37 128)        ; SHADER_SCRATCH_MEMORY_COMPUTE_SCALE_FACTOR_MINIMUM
    (#x38 #x20)       ; LINEAR_TEXTURE_STRIDE_ALIGNMENT
    (#x39 #x80)       ; LINEAR_RENDER_TARGET_STRIDE_ALIGNMENT
    (#x3A #x10000)    ; MEMORY_POOL_PAGE_SIZE (UNVERIFIED: derived from ScarletNX nvn_object.c)
    (#x3B 1)          ; SUPPORTS_ZERO_FROM_UNMAPPED_VIRTUAL_POOL_PAGES
    (#x3C 4)          ; UNIFORM_BUFFER_UPDATE_ALIGNMENT (UNVERIFIED: derived from ScarletNX nvn_object.c)
    (#x3D 16384)      ; MAX_TEXTURE_SIZE
    (#x3E #x8000000)  ; MAX_BUFFER_TEXTURE_SIZE
    (#x3F 2048)       ; MAX_3D_TEXTURE_SIZE
    (#x40 16384)      ; MAX_CUBE_MAP_TEXTURE_SIZE
    (#x41 16384)      ; MAX_RECTANGLE_TEXTURE_SIZE
    (#x42 1)          ; SUPPORTS_PASSTHROUGH_GEOMETRY_SHADERS
    (#x43 1)          ; SUPPORTS_VIEWPORT_SWIZZLE
    (#x44 1)          ; SUPPORTS_SPARSE_TILED_PACKAGED_TEXTURES
    (#x45 1)          ; SUPPORTS_ADVANCED_BLEND_MODES
    (#x46 5)          ; MAX_PRESENT_INTERVAL
    (#x47 1)          ; SUPPORTS_DRAW_TEXTURE
    (#x48 1)          ; SUPPORTS_TARGET_INDEPENDENT_RASTERIZATION
    (#x49 1)          ; SUPPORTS_FRAGMENT_COVERAGE_TO_COLOR
    (#x4A 1)          ; SUPPORTS_POST_DEPTH_COVERAGE
    (#x4B 1)          ; SUPPORTS_IMAGES_USING_TEXTURE_HANDLES
    (#x4C 1)          ; SUPPORTS_SAMPLE_LOCATIONS
    (#x4D 16)         ; MAX_SAMPLE_LOCATION_TABLE_ENTRIES
    (#x4E #x400)      ; SHADER_CODE_MEMORY_POOL_PADDING_SIZE
    (#x4F 32)         ; MAX_PATCH_SIZE
    (#x50 #x1000)     ; QUEUE_COMMAND_MEMORY_GRANULARITY
    (#x51 #x10000)    ; QUEUE_COMMAND_MEMORY_MIN_SIZE (UNVERIFIED: derived from ScarletNX nvn_object.c)
    (#x52 #x10000)    ; QUEUE_COMMAND_MEMORY_DEFAULT_SIZE
    (#x53 #x100)      ; QUEUE_COMPUTE_MEMORY_GRANULARITY
    (#x54 #x4000)     ; QUEUE_COMPUTE_MEMORY_MIN_SIZE
    (#x55 #x40000)    ; QUEUE_COMPUTE_MEMORY_DEFAULT_SIZE
    (#x56 #x1000)     ; QUEUE_COMMAND_MEMORY_MIN_FLUSH_THRESHOLD
    (#x57 1)          ; SUPPORTS_FRAGMENT_SHADER_INTERLOCK
    (#x58 4)          ; MAX_TEXTURES_PER_WINDOW
    (#x59 2)          ; MIN_TEXTURES_PER_WINDOW
    (#x5B #x1000)     ; QUEUE_CONTROL_MEMORY_MIN_SIZE (UNVERIFIED: derived from ScarletNX nvn_object.c)
    (#x5C #x4000)     ; QUEUE_CONTROL_MEMORY_DEFAULT_SIZE
    (#x5D #x1000)     ; QUEUE_CONTROL_MEMORY_GRANULARITY (UNVERIFIED: derived from ScarletNX nvn_object.c)
    (#x5E 128)        ; SEPARATE_TEXTURE_BINDINGS_PER_STAGE
    (#x5F 32)         ; SEPARATE_SAMPLER_BINDINGS_PER_STAGE
    (#x60 65535)      ; DEBUG_GROUPS_MAX_DOMAIN_ID
    (#x61 1)          ; EVENTS_SUPPORT_REDUCTION_OPERATIONS
    (#x63 256)
    (#x64 16)
    (#x65 65535)
    (#x66 65535)
    (#x67 256)
    (#x68 16383)
    (otherwise 0)))

(defun nvn-device-info-value (what)
  "NVN_DEVICE_INFO_* value, preferring probed guest driver version constants over the GM20B default table."
  (declare (type (unsigned-byte 32) what))
  (let ((slot (nvn-driver-ver-slot what)))
    (declare (type (unsigned-byte 32) slot))
    (if (and (< slot 6) (logbitp slot *nvn-driver-ver-mask*))
        (aref *nvn-driver-ver* slot)
        (nvn-device-info-default what))))

(defun nvn-device-get-integer (dev what out)
  (declare (type (unsigned-byte 64) dev out) (type (unsigned-byte 32) what) (ignore dev))
  (unless (= out 0)
    (nw32 out (nvn-device-info-value what)))
  nil)

(defun nvn-device-get-texture-handle (dev tex-id smp-id)
  "combined texture+sampler handle: tex in bits 19:0, smp in bits 31:20, bit 32 set (docs/layers/gpu/nvn.md)"
  (declare (type (unsigned-byte 64) dev) (type (unsigned-byte 32) tex-id smp-id) (ignore dev))
  (logior (ash 1 32) (logand tex-id #xFFFFF) (ash (logand smp-id #xFFF) 20)))

(defun nvn-device-get-separate-texture-handle (dev tex-id)
  (declare (type (unsigned-byte 64) dev) (type (unsigned-byte 32) tex-id) (ignore dev))
  (logior (ash 1 32) (logand tex-id #xFFFFF)))

(defun nvn-device-get-separate-sampler-handle (dev smp-id)
  (declare (type (unsigned-byte 64) dev) (type (unsigned-byte 32) smp-id) (ignore dev))
  (ash (logand smp-id #xFFF) 20))

(defun nvn-device-get-image-handle (dev img-id)
  (declare (type (unsigned-byte 64) dev) (type (unsigned-byte 32) img-id) (ignore dev))
  (logand img-id #xFFFFFFFF))

(defun nvn-device-get-current-timestamp-in-nanoseconds (dev)
  (declare (type (unsigned-byte 64) dev) (ignore dev))
  ;; Keep *maxwell-ticks* synchronized with the Horizon virtual clock (614.4 MHz = 384/625 ns^-1) so
  ;; device clock queries match ReportCounter(TIMESTAMP) and avoid 64-bit product overflow via nvn-ns-of-ticks.
  (nv-gpu-wait-idle)
  (let ((ticks (max *maxwell-ticks* (os.horizon.service::gpu-ticks))))
    (declare (type (unsigned-byte 64) ticks))
    (setq *maxwell-ticks* ticks)
    (nvn-ns-of-ticks ticks)))
