;;;; defs.lisp - NVN constants, object layouts in guest memory, format tables and shared state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn.h (MIT, Copyright 2020 h1k421),
;;;; nvn_obj.h and nvn_tic_format.inc ([SCARLETNX]).
;;;;
;;;; Every NVN object lives in place in the guest memory the application hands
;;;; to Initialize/SetDefaults, within the fewest bytes any measured SDK's
;;;; driver writes for that object (ScarletNX's NVN_FITS bounds). No host heap
;;;; allocation occurs at run time.

(in-package :sys.nx.nvn)

;;; ---- guest memory helpers (wide space, little-endian) ------------------------------------------------------

(defun nr8 (a)
  (declare (type (unsigned-byte 64) a))
  (wmem-read 8 a :le))

(defun nr16 (a)
  (declare (type (unsigned-byte 64) a))
  (wmem-read 16 a :le))

(defun nr32 (a)
  (declare (type (unsigned-byte 64) a))
  (wmem-read 32 a :le))

(defun nr64 (a)
  (declare (type (unsigned-byte 64) a))
  (wmem-read 64 a :le))

(defun nw8 (a v)
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 8) v))
  (wmem-write 8 a v :le))

(defun nw16 (a v)
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 16) v))
  (wmem-write 16 a v :le))

(defun nw32 (a v)
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) v))
  (wmem-write 32 a v :le))

(defun nw64 (a v)
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 64) v))
  (wmem-write 64 a v :le))

(defun nvn-zero (a n)
  "zero N bytes of guest memory at A"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) n))
  (dotimes (i n) (nw8 (+ a i) 0))
  nil)

;;; ---- Maxwell subchannels bound by NVN queues ---------------------------------------------------------------

(defconstant +nvn-sub-3d+ 0)
(defconstant +nvn-sub-compute+ 1)
(defconstant +nvn-sub-i2m+ 2)
(defconstant +nvn-sub-2d+ 3)
(defconstant +nvn-sub-dma+ 4)

;; GA10F root-table push-constant methods (src/dev/gpu/nvgpu/gen/ga10f.lisp; Ounce UNVERIFIED)
(defconstant +nvn-meth-root-table-sel+ #x141)
(defconstant +nvn-meth-load-root-table+ #x142)

;;; ---- NVN object magic tags ---------------------------------------------------------------------------------

(defconstant +nvn-magic-dev+ #x00564544)   ; "DEV\0"
(defconstant +nvn-magic-que+ #x00455551)   ; "QUE\0"
(defconstant +nvn-magic-pol+ #x004C4F50)   ; "POL\0"
(defconstant +nvn-magic-buf+ #x00465542)   ; "BUF\0"
(defconstant +nvn-magic-tex+ #x00584554)   ; "TEX\0"
(defconstant +nvn-magic-cmd+ #x00444D43)   ; "CMD\0"
(defconstant +nvn-magic-prg+ #x00475250)   ; "PRG\0"
(defconstant +nvn-magic-snc+ #x00434E53)   ; "SNC\0"
(defconstant +nvn-magic-evt+ #x00545645)   ; "EVT\0"

;;; ---- NVN enums (ScarletNX's src/nx/gpu/nvn/nvn.h, [SCARLETNX]) ---------------------------------------------

;; window origin and depth mode
(defconstant +nvn-origin-lower-left+ 0)
(defconstant +nvn-origin-upper-left+ 1)
(defconstant +nvn-depth-minus-w+ 0)
(defconstant +nvn-depth-zero+ 1)

;; shader stages and stage bits
(defconstant +nvn-stage-vertex+ 0)
(defconstant +nvn-stage-fragment+ 1)
(defconstant +nvn-stage-geometry+ 2)
(defconstant +nvn-stage-tess-ctrl+ 3)
(defconstant +nvn-stage-tess-eval+ 4)
(defconstant +nvn-stage-compute+ 5)

(defconstant +nvn-stage-vertex-bit+ #x01)
(defconstant +nvn-stage-fragment-bit+ #x02)
(defconstant +nvn-stage-geometry-bit+ #x04)
(defconstant +nvn-stage-tess-ctrl-bit+ #x08)
(defconstant +nvn-stage-tess-eval-bit+ #x10)
(defconstant +nvn-stage-compute-bit+ #x20)

;; faces, polygon modes, front face
(defconstant +nvn-face-none+ 0)
(defconstant +nvn-face-front+ 1)
(defconstant +nvn-face-back+ 2)
(defconstant +nvn-face-front-and-back+ 3)

(defconstant +nvn-front-cw+ 0)
(defconstant +nvn-front-ccw+ 1)

(defconstant +nvn-poly-point+ 0)
(defconstant +nvn-poly-line+ 1)
(defconstant +nvn-poly-fill+ 2)

;; texture flags & targets
(defconstant +nvn-tex-flag-sparse+ #x20)
(defconstant +nvn-tex-flag-linear+ #x10)
(defconstant +nvn-tex-flag-linear-rt+ #x40)
(defconstant +nvn-tex-flag-minimal-layout+ #x200)
(defconstant +nvn-tex-target-1d+ 0)
(defconstant +nvn-tex-target-2d+ 1)
(defconstant +nvn-tex-target-3d+ 2)
(defconstant +nvn-tex-target-1d-array+ 3)
(defconstant +nvn-tex-target-2d-array+ 4)
(defconstant +nvn-tex-target-2d-ms+ 5)
(defconstant +nvn-tex-target-2d-ms-array+ 6)
(defconstant +nvn-tex-target-rect+ 7)
(defconstant +nvn-tex-target-cube+ 8)
(defconstant +nvn-tex-target-cube-array+ 9)
(defconstant +nvn-tex-target-buffer+ #xA)

;; barrier bits
(defconstant +nvn-barrier-order-primitives+ #x01)
(defconstant +nvn-barrier-order-fragments+ #x02)
(defconstant +nvn-barrier-order-fragments-tiled+ #x04)
(defconstant +nvn-barrier-order-indirect+ #x08)
(defconstant +nvn-barrier-inv-texture+ #x10)
(defconstant +nvn-barrier-inv-shader+ #x20)
(defconstant +nvn-barrier-inv-tex-desc+ #x40)
(defconstant +nvn-barrier-inv-zcull+ #x80)

;; sync wait results
(defconstant +nvn-sync-already-signaled+ 0)
(defconstant +nvn-sync-condition-satisfied+ 1)
(defconstant +nvn-sync-timeout-expired+ 2)
(defconstant +nvn-sync-failed+ 3)

;; event wait/signal modes
(defconstant +nvn-event-wait-equal+ 0)
(defconstant +nvn-event-wait-gequal+ 1)
(defconstant +nvn-event-signal-write+ 0)
(defconstant +nvn-event-signal-add+ 1)

;; copy flags
(defconstant +nvn-copy-linear-filter+ #x01)
(defconstant +nvn-copy-engine-2d+ #x02)
(defconstant +nvn-copy-mirror-x+ #x04)
(defconstant +nvn-copy-mirror-y+ #x08)
(defconstant +nvn-copy-mirror-z+ #x10)

;;; ---- guest object layouts (offsets in bytes) ---------------------------------------------------------------

;; NVNdeviceBuilder (fits 0x18)
(defconstant +devb-flags+ 0)

;; NVNdevice (fits 0x18)
(defconstant +dev-magic+ 0)
(defconstant +dev-flags+ 4)
(defconstant +dev-origin+ 8)
(defconstant +dev-depth-mode+ 12)

;; NVNmemoryPoolBuilder (fits 0x40)
(defconstant +mpb-device+ 0)
(defconstant +mpb-memory+ 8)
(defconstant +mpb-size+ 16)
(defconstant +mpb-flags+ 24)
(defconstant +mpb-native+ 28)  ; u32: SetNativeHandleNVX's NvRm handle (pool.lisp), 0 for none

;; NVNmemoryPool (fits 0x100)
(defconstant +mp-magic+ 0)
(defconstant +mp-flags+ 4)
(defconstant +mp-memory+ 8)
(defconstant +mp-size+ 16)
(defconstant +mp-gpu+ 24)
(defconstant +mp-nvmap+ 32)

;; NVNbufferBuilder (fits 0x28)
(defconstant +bufb-device+ 0)
(defconstant +bufb-pool+ 8)
(defconstant +bufb-offset+ 16)
(defconstant +bufb-size+ 24)

;; NVNbuffer (fits 0x30)
(defconstant +buf-magic+ 0)
(defconstant +buf-addr+ 8)
(defconstant +buf-size+ 16)
(defconstant +buf-pool+ 24)
(defconstant +buf-offset+ 32)

;; NVNtextureBuilder (fits 0x68)
(defconstant +texb-device+ 0)
(defconstant +texb-pool+ 8)
(defconstant +texb-offset+ 16)
(defconstant +texb-flags+ 24)
(defconstant +texb-target+ 28)
(defconstant +texb-width+ 32)
(defconstant +texb-height+ 36)
(defconstant +texb-depth+ 40)
(defconstant +texb-levels+ 44)
(defconstant +texb-format+ 48)
(defconstant +texb-samples+ 52)
(defconstant +texb-stride+ 56)
(defconstant +texb-swizzle+ 60)   ; u16: r | g << 3 | b << 6 | a << 9, +nvn-tex-swizzle-set+ once set (texture.lisp)
(defconstant +texb-bits+ 62)      ; u8: the packaged block height + 1 (bits 0-3), +nvn-tex-stencil+, +nvn-tex-has-layout+
(defconstant +texb-gl-name+ 64)   ; u32: SetGLTextureName's
(defconstant +texb-layout+ 72)    ; 8 bytes: SetPackagedTextureLayout's
(defconstant +texb-packaged+ 80)  ; u64: SetPackagedTextureData's, copied into the storage at Initialize
(defconstant +texb-bytes+ #x58)

;; NVNtexture (fits 0x70)
(defconstant +tex-magic+ 0)
(defconstant +tex-flags+ 4)
(defconstant +tex-target+ 8)
(defconstant +tex-width+ 12)
(defconstant +tex-height+ 16)
(defconstant +tex-depth+ 20)
(defconstant +tex-levels+ 24)
(defconstant +tex-format+ 28)
(defconstant +tex-samples+ 32)
(defconstant +tex-stride+ 36)
(defconstant +tex-gpu+ 40)
(defconstant +tex-memory+ 48)
(defconstant +tex-size+ 56)
(defconstant +tex-pool+ 64)
(defconstant +tex-swizzle+ 72)    ; u16, as +texb-swizzle+
(defconstant +tex-bits+ 74)       ; u8, as +texb-bits+
(defconstant +tex-offset+ 80)     ; u64: the offset in the memory pool
(defconstant +tex-layout+ 88)     ; 8 bytes, as +texb-layout+
(defconstant +nvn-tex-swizzle-set+ #x8000)
(defconstant +nvn-tex-block-h+ #x0F)
(defconstant +nvn-tex-stencil+ #x10)
(defconstant +nvn-tex-has-layout+ #x20)

;; NVNtexturePool / NVNsamplerPool (fits 0x14)
(defconstant +dpool-pool+ 0)
(defconstant +dpool-offset+ 8)
(defconstant +dpool-count+ 12)

;; NVNqueueBuilder (fits 0x38)
(defconstant +qb-device+ 0)
(defconstant +qb-flags+ 8)
(defconstant +qb-cmd-size+ 12)
(defconstant +qb-compute-size+ 16)
(defconstant +qb-ctl-size+ 20)
(defconstant +qb-flush-thresh+ 24)
(defconstant +qb-memory+ 32)
(defconstant +qb-memory-size+ 40)
(defconstant +qb-priority+ 44)     ; u16: SetQueuePriority's (progqueue.lisp)
(defconstant +qb-set+ 46)          ; u8: the sizes the game set: command 1, compute 2, control 4, flush threshold 8
(defconstant +qb-primary+ 48)      ; u64: SetPrimaryQueue's

;; NVNqueue (fits 0x1748)
(defconstant +q-magic+ 0)
(defconstant +q-channel+ 4)
(defconstant +q-device+ 8)
(defconstant +q-submits+ 16)
(defconstant +q-scratch-gpu+ 24)  ; small GPU scratch area (init pushbuffer + sync packets)
(defconstant +q-origin+ 32)       ; u32: last window origin mode emitted on this queue
(defconstant +q-depth-mode+ 36)   ; u32: last depth clip mode emitted on this queue

;; NVNcommandBuffer (fits 0xA0)
;; Offset +0x10..+0x17 is left reserved: inlined SDK command-buffer wrappers write a state byte at +0x10.
(defconstant +cb-magic+ 0)
(defconstant +cb-recording+ 4)
(defconstant +cb-device+ 8)
(defconstant +cb-sdk-reserved+ 16)   ; 4 bytes (+0x10..+0x13) reserved for inlined SDK state at +0x10
(defconstant +cb-rec-gen+ 20)        ; u32 per-CB recording cache generation counter (+0x14..+0x17)
(defconstant +cb-cmd-gpu-base+ 24)
(defconstant +cb-cmd-gpu-cur+ 32)
(defconstant +cb-cmd-gpu-end+ 40)
(defconstant +cb-seg-gpu+ 48)
(defconstant +cb-ctl-base+ 56)
(defconstant +cb-ctl-cur+ 64)
(defconstant +cb-ctl-end+ 72)
(defconstant +cb-ctl-begin+ 80)
(defconstant +cb-comp-code+ 88)      ; currently bound compute program GPU address
(defconstant +cb-qmd-gpu+ 96)        ; GPU scratch address for compute QMD
(defconstant +cb-callback+ 104)      ; u64 SetMemoryCallback
(defconstant +cb-callback-data+ 112) ; u64 SetMemoryCallbackData
(defconstant +cb-seg-words+ 120)     ; u32 words emitted in the open pushbuffer segment
(defconstant +cb-callback-on+ 124)   ; u32 bit 0 command memory callback on, bit 1 control memory callback on
(defconstant +cb-comp-bx+ 128)       ; packed block x/y (u16 each)
(defconstant +cb-comp-bz+ 132)       ; block z (u16) + shared (u16)
(defconstant +cb-row-stride+ 136)    ; i32 SetCopyRowStride (cmdstate.lisp), 0 = the copy's own row bytes
(defconstant +cb-image-stride+ 140)  ; i32 SetCopyImageStride
(defconstant +cb-cmd-cpu-base+ 144)  ; u64 direct guest CPU VA of current command memory (0 for virtual pools)
(defconstant +cb-cmd-cpu-cur+ 152)   ; u64 direct guest CPU VA cursor matching +cb-cmd-gpu-cur+

;; NVNprogram (fits 0x78 for Switch)
;; 6 stages x 8 bytes (code GPU address) at +16..+63, plus off_a (VertexA) at +64, block/shared at +72
(defconstant +prg-magic+ 0)
(defconstant +prg-comp-cb-size+ 4)  ; u32: compute bank 1 size in bytes (256B-aligned, 0 = none)
(defconstant +prg-device+ 8)
(defconstant +prg-stage-base+ 16) ; +16 + 8*stage -> u64 GPU address (0 = disabled)
(defconstant +prg-vertex-a+ 64)   ; u64 VertexA GPU address (0 = none)
(defconstant +prg-block-xy+ 72)   ; u16 bx, u16 by
(defconstant +prg-block-z+ 76)    ; u16 bz, u16 shared
(defconstant +prg-sample-shading+ 80) ; u16: SetSampleShading's mode (progqueue.lisp)
(defconstant +prg-sub-mask+ 82)       ; u8: bitmask of stages whose shader control section declared subroutines
(defconstant +prg-cb-on+ 83)          ; u8: bits 0..5 = stages 0..5 constant bank 1 valid; bit 6 = fragment mandated early-z
(defconstant +prg-flag-early-z+ 6)    ; bit in +prg-cb-on+: fragment stage requests SET_API_MANDATED_EARLY_Z (UNVERIFIED)
(defconstant +prg-comp-cb-off+ 84)    ; s32: signed delta (cb - code-off) for compute stage
(defconstant +prg-task+ 88)           ; u64 Ounce task stage code address (0 = none)
(defconstant +prg-mesh+ 96)           ; u64 Ounce mesh stage code address (0 = none)
(defconstant +prg-vs-cb-off+ 104)     ; s32: signed delta (cb - code-off) for vertex stage 0
(defconstant +prg-gfx-cb-off+ 108)    ; 4x3B u24: (cb - code-off) for stages 1..4 at +108 + 3*(stage - 1)
(defconstant +prg-bytes+ 120)

;; NVNsync (fits 0x20, fenced from +8 as ScarletNX documents)
(defconstant +snc-magic+ 0)
(defconstant +snc-fenced+ 8)
(defconstant +snc-syncpt+ 12)
(defconstant +snc-value+ 16)
(defconstant +snc-external+ 20)
(defconstant +nvrm-sync-size+ #x40)
(defconstant +nvrm-sync-kind-fence+ 5)

;; NVNeventBuilder (fits 0x10) / NVNevent (fits 0x28)
(defconstant +evtb-pool+ 0)
(defconstant +evtb-offset+ 8)
(defconstant +evt-magic+ 0)
(defconstant +evt-cpu+ 8)
(defconstant +evt-gpu+ 16)
(defconstant +evt-pool+ 24)
(defconstant +evt-offset+ 32)

;; NVNblendState's advanced fields (the first bit of each; stateext.lisp)
(defconstant +blend-adv+ 37)               ; 6 bits, the advanced mode, 0 none
(defconstant +blend-adv-npm+ 43)           ; 1 bit, a normalized destination
(defconstant +blend-adv-ovl+ 44)           ; 2 bits, the overlap
(defconstant +blend-adv-pms+ 46)           ; 1 bit, a premultiplied source

;; NVNmultisampleState (24 bytes): enable (0), samples (1), alpha to coverage (2), then (stateext.lisp)
(defconstant +ms-raster+ 3)                ; the raster samples, 0 when off
(defconstant +ms-coverage-mod+ 4)          ; the coverage modulation mode, 0 to 3
(defconstant +ms-cov-out+ 5)               ; the coverage to color target
(defconstant +ms-flags+ 6)                 ; +nvn-ms-...+
(defconstant +ms-locations+ 8)             ; 16 sample locations, x | y << 4 in 1/16 pixel
(defconstant +nvn-ms-a2c-dither+ #x01)
(defconstant +nvn-ms-cov-to-color+ #x02)
(defconstant +nvn-ms-locations+ #x04)      ; SetSampleLocationsEnable
(defconstant +nvn-ms-grid+ #x08)           ; SetSampleLocationsGridEnable
(defconstant +nvn-ms-cov-trunc+ #x10)      ; the Switch 2's SetCoverageTruncationEnable

;;; ---- shared NVN runtime state (fixed, no allocation) -------------------------------------------------------

(defconstant +nvn-gva-base+ os.horizon:+nvn-gva-base-default+) ; start of NVN's GPU VA allocator
(defconstant +nvn-pool-cpu-no-access+ #x01)                      ; NVN_MEMORY_POOL_FLAGS_CPU_NO_ACCESS_BIT
(defconstant +nvn-pool-cpu-uncached+ #x02)                       ; NVN_MEMORY_POOL_FLAGS_CPU_UNCACHED_BIT
(defconstant +nvn-pool-cpu-cached+ #x04)                         ; NVN_MEMORY_POOL_FLAGS_CPU_CACHED_BIT
(defconstant +nvn-pool-virtual+ #x200)                           ; NVN_POOL_VIRTUAL (ScarletNX nvn_object.c)
(defconstant +nvn-scratch-cpu+ #x7FD0000000) ; 1 MiB internal scratch (init pushbuffers, syncs, QMDs)
(defconstant +nvn-scratch-gpu+ #x01000000)   ; mapped at 16 MiB in GMMU
(defconstant +nvn-scratch-size+ #x100000)
(defconstant +nvn-scratch-ring+ #xF8000)     ; the ring's end: the driver's constant banks are past it (cmdbind.lisp)

(declaim (type (unsigned-byte 64) *nvn-gva-next* *nvn-scratch-next* *nvn-refused* *nvn-words-written* *nvn-submits*
               *nvn-said* *nvn-said-hi* *nvn-now*)
         (type (unsigned-byte 32) *nvn-scratch-mapped*))
(defparameter *nvn-gva-next* +nvn-gva-base+)
(defparameter *nvn-scratch-next* 0)
(defparameter *nvn-scratch-mapped* 0)
(defparameter *nvn-refused* 0)
(defparameter *nvn-words-written* 0)
(declaim (type (simple-array (unsigned-byte 64) (256)) *nvn-weak-words*))
(defparameter *nvn-weak-words* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(weak-globals :own *nvn-weak-words*)

;; Per-thread active command-buffer recording cache (owned by each host thread's sched slot).
;; Invalidated via per-CB generation (+cb-rec-gen+) on BeginRecording, EndRecording, Initialize,
;; Finalize, CallCommands, CopyCommands, indirect/deferred records, and OOM/callback slow paths so
;; skipped emissions only occur within one contiguous recording on the same CB and device modes.
;; *nvn-rec-valid* bits:
;;   0 (#x01): draw bases (bv, bi) + global-base-instance cached
;;   1 (#x02): global-base-vertex cached
;;   2 (#x04): SET_VIEWPORT_SCALE_OFFSET=1 already emitted
;;   3 (#x08): SET_VIEWPORT_Z_CLIP already emitted
;;   4 (#x10): depth-clamp cached
;;   5 (#x20): sample-mask cached
;;   6 (#x40): patch-size cached
;; *nvn-rec-dev-modes* bits:
;;   0 (#x01): cached upper-left origin (0/1)
;;   1 (#x02): cached depth-zero mode (0/1)
;;   2 (#x04): origin cached valid
;;   3 (#x08): depth-mode cached valid
(declaim (type (simple-array (unsigned-byte 64) (256)) *nvn-rec-cb*)
         (type (simple-array (unsigned-byte 32) (256)) *nvn-rec-gen* *nvn-rec-valid* *nvn-rec-dev-modes*
               *nvn-rec-bv* *nvn-rec-bi* *nvn-rec-gbv* *nvn-rec-dclamp* *nvn-rec-smask* *nvn-rec-patch*)
         (type (simple-array (unsigned-byte 16) (256)) *nvn-rec-vp-valid* *nvn-rec-sc-valid*)
         (type (simple-array (unsigned-byte 32) (4096)) *nvn-rec-vp-x* *nvn-rec-vp-y*
               *nvn-rec-vp-w* *nvn-rec-vp-h* *nvn-rec-sc-h* *nvn-rec-sc-v*))
(defparameter *nvn-rec-cb* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-rec-gen* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-valid* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-dev-modes* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-bv* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-bi* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-gbv* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-dclamp* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-smask* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-patch* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-vp-valid* (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *nvn-rec-sc-valid* (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *nvn-rec-vp-x* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-vp-y* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-vp-w* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-vp-h* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-sc-h* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-rec-sc-v* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(weak-globals :own *nvn-rec-cb* *nvn-rec-gen* *nvn-rec-valid* *nvn-rec-dev-modes*
              *nvn-rec-bv* *nvn-rec-bi* *nvn-rec-gbv* *nvn-rec-dclamp* *nvn-rec-smask* *nvn-rec-patch*
              *nvn-rec-vp-valid* *nvn-rec-sc-valid*
              *nvn-rec-vp-x* *nvn-rec-vp-y* *nvn-rec-vp-w* *nvn-rec-vp-h* *nvn-rec-sc-h* *nvn-rec-sc-v*)

(defun nvn-rec-slot ()
  "current thread's slot (0..255) for per-thread recording state"
  (if (sched:sched-host-mode-p) (sched:sched-self) 0))

(defun nvn-rec-prepare (cb)
  "bind current thread's recording cache slot to (CB, +cb-rec-gen+) (clearing validity on mismatch) -> slot"
  (declare (type (unsigned-byte 64) cb))
  (let ((slot (nvn-rec-slot))
        (gen (if (/= cb 0) (nr32 (+ cb +cb-rec-gen+)) 0)))
    (declare (type (unsigned-byte 32) slot gen))
    (when (or (/= (aref *nvn-rec-cb* slot) cb)
              (/= (aref *nvn-rec-gen* slot) gen))
      (setf (aref *nvn-rec-cb* slot) cb
            (aref *nvn-rec-gen* slot) gen
            (aref *nvn-rec-valid* slot) 0
            (aref *nvn-rec-dev-modes* slot) 0
            (aref *nvn-rec-vp-valid* slot) 0
            (aref *nvn-rec-sc-valid* slot) 0))
    slot))

(defun nvn-rec-invalidate (cb)
  "invalidate cached recording state for CB across all threads by bumping +cb-rec-gen+ and clearing local slot"
  (declare (type (unsigned-byte 64) cb))
  (when (/= cb 0)
    (nw32 (+ cb +cb-rec-gen+) (wrap 32 (+ (nr32 (+ cb +cb-rec-gen+)) 1))))
  (let ((slot (nvn-rec-slot)))
    (declare (type (unsigned-byte 32) slot))
    (setf (aref *nvn-rec-valid* slot) 0
          (aref *nvn-rec-dev-modes* slot) 0
          (aref *nvn-rec-vp-valid* slot) 0
          (aref *nvn-rec-sc-valid* slot) 0))
  nil)

(defun nvn-rec-sync-origin (slot upper-left)
  "invalidate cached viewports in SLOT if device UPPER-LEFT origin mode changed"
  (declare (type (unsigned-byte 32) slot))
  (let ((dm (aref *nvn-rec-dev-modes* slot))
        (ul (if upper-left 1 0)))
    (declare (type (unsigned-byte 32) dm ul))
    (when (or (= (logand dm 4) 0) (/= (logand dm 1) ul))
      (setf (aref *nvn-rec-vp-valid* slot) 0
            (aref *nvn-rec-dev-modes* slot) (logior (logand dm (lognot 1)) 4 ul))))
  nil)

(defun nvn-rec-sync-depth-mode (slot depth-zero)
  "invalidate cached z-clip state in SLOT if device DEPTH-ZERO mode changed"
  (declare (type (unsigned-byte 32) slot))
  (let ((dm (aref *nvn-rec-dev-modes* slot))
        (dz (if depth-zero 2 0)))
    (declare (type (unsigned-byte 32) dm dz))
    (when (or (= (logand dm 8) 0) (/= (logand dm 2) dz))
      (setf (aref *nvn-rec-valid* slot) (logand (aref *nvn-rec-valid* slot) (lognot 8))
            (aref *nvn-rec-dev-modes* slot) (logior (logand dm (lognot 2)) 8 dz))))
  nil)

(declaim (type (simple-array (unsigned-byte 8) (256)) *nvn-sync-wait-armed* *nvn-sync-wait-inf*)
         (type (simple-array (unsigned-byte 32) (256)) *nvn-sync-wait-sp* *nvn-sync-wait-val*)
         (type (simple-array (unsigned-byte 64) (256)) *nvn-sync-wait-until*))
(defparameter *nvn-sync-wait-armed* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nvn-sync-wait-inf* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nvn-sync-wait-sp* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-sync-wait-val* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-sync-wait-until* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-submits* 0)
(defparameter *nvn-said* 0)    ; the messages said once (nvn-say-once): bits 0 to 63
(defparameter *nvn-said-hi* 0) ; and bits 64 to 127
(defparameter *nvn-now* 0)
(declaim (type (unsigned-byte 32) *nvn-debug-domain*))
(defparameter *nvn-debug-domain* 0)   ; the next ID of nvnDeviceGenerateDebugDomainId (debug.lisp)
(declaim (type (unsigned-byte 32) *nvn-banks-started* *nvn-sync-wait-count*))
(defparameter *nvn-banks-started* 0)  ; 1: the driver's constant banks have their first contents (bank.lisp)
(defparameter *nvn-sync-wait-count* 0) ; active NVNsync waiter slots in *nvn-sync-wait-armed* (queue.lisp)
(declaim (type (unsigned-byte 64) *nvn-device*))
(defparameter *nvn-device* 0)         ; the device that nvnDeviceInitialize made last, which builders with no room
                                      ; for one give (sampler.lisp)
(defconstant +nvn-comp-ubo-slots+ 5)
(defconstant +nvn-comp-ubo-cbs+ 128)
(defconstant +nvn-c0-rec-bytes+ 20)
(declaim (type (simple-array (unsigned-byte 64) (128)) *nvn-comp-ubo-cbs* *nvn-comp-cb-addr* *nvn-comp-cb-size*)
         (type (simple-array (unsigned-byte 64) (640)) *nvn-comp-ubo-addr* *nvn-comp-ubo-size*)
         (type (simple-array (unsigned-byte 8) (2560)) *nvn-comp-c0-rec*)
         (type (unsigned-byte 32) *nvn-comp-ubo-next* *nvn-win-hdr-used* *nvn-c0-active*))
(defparameter *nvn-comp-ubo-cbs* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-comp-cb-addr* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-comp-cb-size* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-comp-ubo-addr* (make-array 640 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-comp-ubo-size* (make-array 640 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-comp-c0-rec* (make-array 2560 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nvn-comp-ubo-next* 0)
(defparameter *nvn-win-hdr-used* 0)    ; 1 once API 231 window color-space/HDR hooks touched metadata past 0x2c/0x148
(defparameter *nvn-c0-active* 0)
(defparameter *nvn-driver-probed* 0)
(defparameter *nvn-driver-ver-mask* 0)
(defparameter *nvn-driver-ver* (make-array 6 :element-type '(unsigned-byte 32) :initial-element 0))
(declaim (type (unsigned-byte 32) *nvn-driver-probed* *nvn-driver-ver-mask*)
         (type (simple-array (unsigned-byte 32) (6)) *nvn-driver-ver*))       ; 1 once a GA10F Ounce 0xC9 kind-1 compute c[0] record was emitted

(defconstant +nvn-sub-progs+ 64)
(declaim (type (simple-array (unsigned-byte 64) (64)) *nvn-sub-prog* *nvn-c0-prog*)
         (type (simple-array (unsigned-byte 64) (384)) *nvn-sub-map*)
         (type (simple-array (unsigned-byte 8) (1280)) *nvn-c0-rec*)
         (type (unsigned-byte 32) *nvn-sub-next* *nvn-c0-next*))
(defparameter *nvn-sub-prog* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-sub-map* (make-array 384 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-sub-next* 0)
(defparameter *nvn-c0-prog* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-c0-rec* (make-array 1280 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nvn-c0-next* 0)

(defconstant +nvn-xfb-progs+ 1024)
(declaim (type (simple-array (unsigned-byte 64) (1024)) *nvn-xfb-prog*)
         (type (simple-array (unsigned-byte 16) (4096)) *nvn-xfb-stride*)
         (type (simple-array (unsigned-byte 8) (4096)) *nvn-xfb-stream* *nvn-xfb-comp*)
         (type (simple-array (unsigned-byte 32) (131072)) *nvn-xfb-sel*)
         (type (unsigned-byte 32) *nvn-xfb-next*))
(defparameter *nvn-xfb-prog* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-xfb-stride* (make-array 4096 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *nvn-xfb-stream* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nvn-xfb-comp* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nvn-xfb-sel* (make-array 131072 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nvn-xfb-next* 0)

(defconstant +nvn-q-stats+ 16)
(declaim (type (simple-array (unsigned-byte 64) (16)) *nvn-q-stat-q* *nvn-q-cmd-used* *nvn-q-ctl-used* *nvn-q-comp-used*)
         (type (unsigned-byte 32) *nvn-q-stat-next*))
(defparameter *nvn-q-stat-q* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-q-cmd-used* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-q-ctl-used* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-q-comp-used* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-q-stat-next* 0)

(defun nvn-q-stat-slot (q alloc)
  "slot 0..15 for queue Q (allocating when ALLOC=1), or +NVN-Q-STATS+ if absent"
  (declare (type (unsigned-byte 64) q) (type (unsigned-byte 32) alloc))
  (when (= q 0) (return-from nvn-q-stat-slot +nvn-q-stats+))
  (dotimes (i +nvn-q-stats+)
    (when (= (aref *nvn-q-stat-q* i) q)
      (return-from nvn-q-stat-slot i)))
  (when (= alloc 0) (return-from nvn-q-stat-slot +nvn-q-stats+))
  (let ((slot +nvn-q-stats+))
    (declare (type (unsigned-byte 32) slot))
    (dotimes (i +nvn-q-stats+)
      (when (= (aref *nvn-q-stat-q* i) 0)
        (setq slot i)
        (return)))
    (when (= slot +nvn-q-stats+)
      (setq slot (logand *nvn-q-stat-next* 15)
            *nvn-q-stat-next* (logand (+ *nvn-q-stat-next* 1) 15)))
    (setf (aref *nvn-q-stat-q* slot) q
          (aref *nvn-q-cmd-used* slot) 0
          (aref *nvn-q-ctl-used* slot) 0
          (aref *nvn-q-comp-used* slot) 0)
    slot))

(defun nvn-q-stat-add (q cmd ctl comp)
  "add submitted command/control/compute byte counts to queue Q"
  (declare (type (unsigned-byte 64) q cmd ctl comp))
  (let ((slot (nvn-q-stat-slot q 1)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot +nvn-q-stats+)
      (setf (aref *nvn-q-cmd-used* slot) (+ (aref *nvn-q-cmd-used* slot) cmd)
            (aref *nvn-q-ctl-used* slot) (+ (aref *nvn-q-ctl-used* slot) ctl)
            (aref *nvn-q-comp-used* slot) (+ (aref *nvn-q-comp-used* slot) comp))))
  nil)

(defun nvn-q-stat-get (q which)
  "read queue Q's memory usage counter (0=command, 1=control, 2=compute)"
  (declare (type (unsigned-byte 64) q) (type (unsigned-byte 32) which))
  (let ((slot (nvn-q-stat-slot q 0)))
    (declare (type (unsigned-byte 32) slot))
    (if (< slot +nvn-q-stats+)
        (case which
          (0 (aref *nvn-q-cmd-used* slot))
          (1 (aref *nvn-q-ctl-used* slot))
          (otherwise (aref *nvn-q-comp-used* slot)))
        0)))

(defun nvn-q-stat-reset (q)
  "zero queue Q's memory usage counters"
  (declare (type (unsigned-byte 64) q))
  (let ((slot (nvn-q-stat-slot q 0)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot +nvn-q-stats+)
      (setf (aref *nvn-q-cmd-used* slot) 0
            (aref *nvn-q-ctl-used* slot) 0
            (aref *nvn-q-comp-used* slot) 0)))
  nil)

(defun nvn-comp-ubo-find (cb alloc)
  "slot index 0..127 for command buffer CB (allocating on ALLOC=1), or 128 if absent"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) alloc))
  (when (= cb 0) (return-from nvn-comp-ubo-find +nvn-comp-ubo-cbs+))
  (dotimes (i +nvn-comp-ubo-cbs+)
    (when (= (aref *nvn-comp-ubo-cbs* i) cb)
      (return-from nvn-comp-ubo-find i)))
  (when (= alloc 0) (return-from nvn-comp-ubo-find +nvn-comp-ubo-cbs+))
  (let ((slot +nvn-comp-ubo-cbs+))
    (declare (type (unsigned-byte 32) slot))
    (dotimes (i +nvn-comp-ubo-cbs+)
      (when (= (aref *nvn-comp-ubo-cbs* i) 0)
        (setq slot i)
        (return)))
    (when (= slot +nvn-comp-ubo-cbs+)
      (setq slot *nvn-comp-ubo-next*
            *nvn-comp-ubo-next* (mod (+ *nvn-comp-ubo-next* 1) +nvn-comp-ubo-cbs+)))
    (setf (aref *nvn-comp-ubo-cbs* slot) cb
          (aref *nvn-comp-cb-addr* slot) 0
          (aref *nvn-comp-cb-size* slot) 0)
    (let ((base (* slot +nvn-comp-ubo-slots+))
          (cbase (* slot +nvn-c0-rec-bytes+)))
      (declare (type (unsigned-byte 32) base cbase))
      (dotimes (k +nvn-comp-ubo-slots+)
        (setf (aref *nvn-comp-ubo-addr* (+ base k)) 0
              (aref *nvn-comp-ubo-size* (+ base k)) 0))
      (dotimes (k +nvn-c0-rec-bytes+)
        (setf (aref *nvn-comp-c0-rec* (+ cbase k)) 0)))
    slot))

(defun nvn-comp-ubo-clear (cb)
  "release any compute UBO and program constant bank 1 tracking slot for command buffer CB"
  (declare (type (unsigned-byte 64) cb))
  (let ((slot (nvn-comp-ubo-find cb 0)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot +nvn-comp-ubo-cbs+)
      (setf (aref *nvn-comp-ubo-cbs* slot) 0
            (aref *nvn-comp-cb-addr* slot) 0
            (aref *nvn-comp-cb-size* slot) 0)
      (let ((base (* slot +nvn-comp-ubo-slots+))
            (cbase (* slot +nvn-c0-rec-bytes+)))
        (declare (type (unsigned-byte 32) base cbase))
        (dotimes (k +nvn-comp-ubo-slots+)
          (setf (aref *nvn-comp-ubo-addr* (+ base k)) 0
                (aref *nvn-comp-ubo-size* (+ base k)) 0))
        (dotimes (k +nvn-c0-rec-bytes+)
          (setf (aref *nvn-comp-c0-rec* (+ cbase k)) 0)))))
  nil)

(defun nvn-comp-ubo-set (cb index addr size)
  "record compute uniform buffer slot INDEX (0..4 -> QMD constant buffer 3..7) for CB"
  (declare (type (unsigned-byte 64) cb addr size) (type (unsigned-byte 32) index))
  (when (and (/= cb 0) (< index +nvn-comp-ubo-slots+))
    (let ((slot (nvn-comp-ubo-find cb 1)))
      (declare (type (unsigned-byte 32) slot))
      (when (< slot +nvn-comp-ubo-cbs+)
        (let ((pos (+ (* slot +nvn-comp-ubo-slots+) index)))
          (declare (type (unsigned-byte 32) pos))
          (setf (aref *nvn-comp-ubo-addr* pos) addr
                (aref *nvn-comp-ubo-size* pos) size)))))
  nil)

(defun nvn-comp-ubo-addr (cb index)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) index))
  (let ((slot (nvn-comp-ubo-find cb 0)))
    (declare (type (unsigned-byte 32) slot))
    (if (and (< slot +nvn-comp-ubo-cbs+) (< index +nvn-comp-ubo-slots+))
        (aref *nvn-comp-ubo-addr* (+ (* slot +nvn-comp-ubo-slots+) index))
        0)))

(defun nvn-comp-ubo-size (cb index)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) index))
  (let ((slot (nvn-comp-ubo-find cb 0)))
    (declare (type (unsigned-byte 32) slot))
    (if (and (< slot +nvn-comp-ubo-cbs+) (< index +nvn-comp-ubo-slots+))
        (aref *nvn-comp-ubo-size* (+ (* slot +nvn-comp-ubo-slots+) index))
        0)))

(defun nvn-comp-cb-set (cb addr size)
  "record compute program constant bank 1 (QMD slot 1) for CB"
  (declare (type (unsigned-byte 64) cb addr size))
  (when (/= cb 0)
    (let ((slot (nvn-comp-ubo-find cb 1)))
      (declare (type (unsigned-byte 32) slot))
      (when (< slot +nvn-comp-ubo-cbs+)
        (setf (aref *nvn-comp-cb-addr* slot) addr
              (aref *nvn-comp-cb-size* slot) size))))
  nil)

(defun nvn-comp-cb-addr (cb)
  (declare (type (unsigned-byte 64) cb))
  (let ((slot (nvn-comp-ubo-find cb 0)))
    (declare (type (unsigned-byte 32) slot))
    (if (< slot +nvn-comp-ubo-cbs+) (aref *nvn-comp-cb-addr* slot) 0)))

(defun nvn-comp-cb-size (cb)
  (declare (type (unsigned-byte 64) cb))
  (let ((slot (nvn-comp-ubo-find cb 0)))
    (declare (type (unsigned-byte 32) slot))
    (if (< slot +nvn-comp-ubo-cbs+) (aref *nvn-comp-cb-size* slot) 0)))

(defun nvn-comp-c0-clear (cb)
  "clear CB's Ounce 0xC9 compute c[0] record"
  (declare (type (unsigned-byte 64) cb))
  (let ((slot (nvn-comp-ubo-find cb 0)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot +nvn-comp-ubo-cbs+)
      (let ((base (* slot +nvn-c0-rec-bytes+)))
        (declare (type (unsigned-byte 32) base))
        (dotimes (k +nvn-c0-rec-bytes+)
          (setf (aref *nvn-comp-c0-rec* (+ base k)) 0)))))
  nil)

(defun nvn-comp-c0-set-byte (cb idx val)
  "set byte IDX (0..19) of CB's Ounce 0xC9 compute c[0] record"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) idx) (type (unsigned-byte 8) val))
  (when (and (/= cb 0) (< idx +nvn-c0-rec-bytes+))
    (let ((slot (nvn-comp-ubo-find cb 1)))
      (declare (type (unsigned-byte 32) slot))
      (when (< slot +nvn-comp-ubo-cbs+)
        (setf (aref *nvn-comp-c0-rec* (+ (* slot +nvn-c0-rec-bytes+) idx)) val))))
  nil)

(defun nvn-comp-c0-byte (cb idx)
  "read byte IDX (0..19) of CB's Ounce 0xC9 compute c[0] record"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) idx))
  (let ((slot (nvn-comp-ubo-find cb 0)))
    (declare (type (unsigned-byte 32) slot))
    (if (and (< slot +nvn-comp-ubo-cbs+) (< idx +nvn-c0-rec-bytes+))
        (aref *nvn-comp-c0-rec* (+ (* slot +nvn-c0-rec-bytes+) idx))
        0)))

(defun nvn-say-once (bit)
  "t the first time for BIT (0 to 127), nil after it"
  (declare (type (unsigned-byte 8) bit))
  (if (< bit 64)
      (if (logbitp bit *nvn-said*) nil (progn (setq *nvn-said* (logior *nvn-said* (ash 1 bit))) t))
      (let ((b (logand (- bit 64) 63)))
        (declare (type (unsigned-byte 8) b))
        (if (logbitp b *nvn-said-hi*) nil (progn (setq *nvn-said-hi* (logior *nvn-said-hi* (ash 1 b))) t)))))

(defun nvn-refuse (bit)
  (declare (type (unsigned-byte 8) bit))
  (strongly (machine)
    (setq *nvn-refused* (+ *nvn-refused* 1))
    (nvn-say-once bit)))

(defun nvn-scratch-ensure ()
  "map the internal NVN scratch region into the GMMU once"
  (when (= *nvn-scratch-mapped* 0)
    (nv-gpu-wait-idle)
    (when (= *nvn-scratch-mapped* 0)
      (gmmu-map +nvn-scratch-gpu+ +nvn-scratch-cpu+ +nvn-scratch-size+ +gmmu-kind-pitch+)
      (setq *nvn-scratch-mapped* 1)))
  nil)

(defun nvn-scratch-alloc (bytes)
  "allocate BYTES (aligned to 256) from the internal GPU scratch ring -> GPU address"
  (declare (type (unsigned-byte 32) bytes))
  (nvn-scratch-ensure)
  (let ((aligned (logand (+ bytes 255) (lognot 255))))
    (declare (type (unsigned-byte 32) aligned))
    (loop
      (let ((off *nvn-scratch-next*))
        (declare (type (unsigned-byte 64) off))
        (when (or (<= (+ off aligned) +nvn-scratch-ring+)
                  (= off 0))
          (setq *nvn-scratch-next* (+ off aligned))
          (return-from nvn-scratch-alloc (+ +nvn-scratch-gpu+ off)))
        (nv-gpu-wait-idle)
        (when (/= *mx-njobs* 0)
          (setq *maxwell-ticks* (max *maxwell-ticks* (os.horizon.service::gpu-ticks))
                *nvn-now* (max *nvn-now* (sched:clock-now)))
          (nv-gpu-run-unlocked *nvn-now*)
          (os.horizon.service::nv-events-check))
        (when (> (+ *nvn-scratch-next* aligned) +nvn-scratch-ring+)
          (setq *nvn-scratch-next* 0))))))

(defun nvn-reset ()
  "reset NVN HLE state (for tests and machine boot)"
  (setq *nvn-gva-next* +nvn-gva-base+ *nvn-scratch-next* 0 *nvn-scratch-mapped* 0
        *nvn-refused* 0 *nvn-words-written* 0 *nvn-submits* 0 *nvn-said* 0 *nvn-said-hi* 0 *nvn-now* 0
        *nvn-device* 0 *nvn-debug-domain* 0 *nvn-banks-started* 0 *nvn-sync-wait-count* 0
        *nvn-comp-ubo-next* 0 *nvn-win-hdr-used* 0 *nvn-sub-next* 0 *nvn-q-stat-next* 0
        *nvn-c0-next* 0 *nvn-c0-active* 0 *nvn-driver-probed* 0 *nvn-driver-ver-mask* 0)
  (dotimes (i 6) (setf (aref *nvn-driver-ver* i) 0))
  (dotimes (i +nvn-comp-ubo-cbs+)
    (setf (aref *nvn-comp-ubo-cbs* i) 0
          (aref *nvn-comp-cb-addr* i) 0
          (aref *nvn-comp-cb-size* i) 0))
  (dotimes (i (* +nvn-comp-ubo-cbs+ +nvn-comp-ubo-slots+))
    (setf (aref *nvn-comp-ubo-addr* i) 0
          (aref *nvn-comp-ubo-size* i) 0))
  (dotimes (i (* +nvn-comp-ubo-cbs+ +nvn-c0-rec-bytes+))
    (setf (aref *nvn-comp-c0-rec* i) 0))
  (dotimes (i +nvn-sub-progs+)
    (setf (aref *nvn-sub-prog* i) 0
          (aref *nvn-c0-prog* i) 0))
  (dotimes (i (* +nvn-sub-progs+ 6))
    (setf (aref *nvn-sub-map* i) 0))
  (dotimes (i (* +nvn-sub-progs+ +nvn-c0-rec-bytes+))
    (setf (aref *nvn-c0-rec* i) 0))
  (dotimes (i +nvn-q-stats+)
    (setf (aref *nvn-q-stat-q* i) 0
          (aref *nvn-q-cmd-used* i) 0
          (aref *nvn-q-ctl-used* i) 0
          (aref *nvn-q-comp-used* i) 0))
  (dotimes (i 256)
    (setf (aref *nvn-weak-words* i) 0
          (aref *nvn-rec-cb* i) 0
          (aref *nvn-rec-gen* i) 0
          (aref *nvn-rec-valid* i) 0
          (aref *nvn-rec-dev-modes* i) 0
          (aref *nvn-rec-vp-valid* i) 0
          (aref *nvn-rec-sc-valid* i) 0
          (aref *nvn-sync-wait-armed* i) 0
          (aref *nvn-sync-wait-inf* i) 0
          (aref *nvn-sync-wait-sp* i) 0
          (aref *nvn-sync-wait-val* i) 0
          (aref *nvn-sync-wait-until* i) 0))
  nil)

;;; ---- NVN format -> Maxwell color/depth/vertex format codes (nvn_tic_format.inc, [SCARLETNX]) ---------------

(defun nvn-fmt-color (fmt)
  "NVNformat -> Maxwell SET_COLOR_TARGET_FORMAT / 2D format code, or 0 if not a color format"
  (declare (type (unsigned-byte 32) fmt))
  (case fmt
    (#x01 #xF3) ; R8
    (#x02 #xF4) ; R8SN
    (#x03 #xF6) ; R8UI
    (#x04 #xF5) ; R8I
    (#x05 #xF2) ; R16F
    (#x06 #xEE) ; R16
    (#x07 #xEF) ; R16SN
    (#x08 #xF1) ; R16UI
    (#x09 #xF0) ; R16I
    (#x0A #xE5) ; R32F
    (#x0B #xE4) ; R32UI
    (#x0C #xE3) ; R32I
    (#x0D #xEA) ; RG8
    (#x0E #xEB) ; RG8SN
    (#x0F #xED) ; RG8UI
    (#x10 #xEC) ; RG8I
    (#x11 #xDE) ; RG16F
    (#x12 #xDA) ; RG16
    (#x13 #xDB) ; RG16SN
    (#x14 #xDD) ; RG16UI
    (#x15 #xDC) ; RG16I
    (#x16 #xCB) ; RG32F
    (#x17 #xCD) ; RG32UI
    (#x18 #xCC) ; RG32I
    (#x25 #xD5) ; RGBA8
    (#x26 #xD7) ; RGBA8SN
    (#x27 #xD9) ; RGBA8UI
    (#x28 #xD8) ; RGBA8I
    (#x29 #xCA) ; RGBA16F
    (#x2A #xC6) ; RGBA16
    (#x2B #xC7) ; RGBA16SN
    (#x2C #xC9) ; RGBA16UI
    (#x2D #xC8) ; RGBA16I
    (#x2E #xC0) ; RGBA32F
    (#x2F #xC2) ; RGBA32UI
    (#x30 #xC1) ; RGBA32I
    (#x37 #xFA) ; RGBX8_SRGB
    (#x38 #xD6) ; RGBA8_SRGB
    (#x3D #xD1) ; RGB10A2
    (#x3E #xD2) ; RGB10A2UI
    (#x3F #xE0) ; R11G11B10F
    (#x6D #xF9) ; RGBX8
    (#x6E #xD7) ; RGBX8SN
    (#x6F #xD9) ; RGBX8UI
    (#x70 #xD8) ; RGBX8I
    (#x71 #xCE) ; RGBX16F
    (#x72 #xC6) ; RGBX16
    (#x73 #xC7) ; RGBX16SN
    (#x74 #xC9) ; RGBX16UI
    (#x75 #xC8) ; RGBX16I
    (#x76 #xC3) ; RGBX32F
    (#x77 #xC5) ; RGBX32UI
    (#x78 #xC4) ; RGBX32I
    (#x95 #xE8) ; BGR565
    (#x96 #xF8) ; BGR5
    (#x97 #xE9) ; BGR5A1
    (#x99 #xE6) ; BGRX8
    (#x9A #xCF) ; BGRA8
    (#x9B #xE7) ; BGRX8_SRGB
    (#x9C #xD0) ; BGRA8_SRGB
    (otherwise 0)))

(defun nvn-fmt-zeta (fmt)
  "NVNformat -> Maxwell SET_ZT_FORMAT code, or 0 if not a depth/stencil format"
  (declare (type (unsigned-byte 32) fmt))
  (case fmt
    (#x31 #x17) ; STENCIL8
    (#x32 #x13) ; DEPTH16
    (#x33 #x14) ; DEPTH24
    (#x34 #x0A) ; DEPTH32F
    (#x35 #x14) ; DEPTH24_STENCIL8
    (#x36 #x19) ; DEPTH32F_STENCIL8
    (otherwise 0)))

(defun nvn-fmt-bpp (fmt)
  "bytes per texel for uncompressed NVNformat, or 4 as fallback"
  (declare (type (unsigned-byte 32) fmt))
  (case fmt
    ((#x01 #x02 #x03 #x04 #x31) 1)
    ((#x05 #x06 #x07 #x08 #x09 #x0D #x0E #x0F #x10 #x32 #x39 #x3A #x3B #x3C #x95 #x96 #x97 #x98) 2)
    ((#x0A #x0B #x0C #x11 #x12 #x13 #x14 #x15 #x25 #x26 #x27 #x28 #x33 #x34 #x35 #x37 #x38 #x3D #x3E #x3F
      #x6D #x6E #x6F #x70 #x99 #x9A #x9B #x9C) 4)
    ((#x16 #x17 #x18 #x29 #x2A #x2B #x2C #x2D #x36 #x71 #x72 #x73 #x74 #x75) 8)
    ((#x2E #x2F #x30 #x76 #x77 #x78) 16)
    (otherwise 4)))
