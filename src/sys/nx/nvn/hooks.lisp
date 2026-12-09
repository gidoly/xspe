;;;; hooks.lisp - NVN hook bindings into sys/horizon/nn (tools/hookgen + nvn.hook).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn.hook and nvn_loader.c ([SCARLETNX]).
;;;;
;;;; Every NVN function's declaration comes from ScarletNX's src/nx/gpu/nvn/nvn.hook
;;;; through tools/hookgen into src/sys/horizon/nn/gen/hooks.lisp. The two routed
;;;; loaders (nvnBootstrapLoader and nvnDeviceGetProcAddress) are declared here so
;;;; hook-install traps a game's nvnBootstrapLoader export at boot; each call to
;;;; nvnBootstrapLoader or nvnDeviceGetProcAddress resolves the requested name via
;;;; sys.horizon.nn:hook-resolve-stub, allocating a standard stub site in +hook-base+
;;;; (`svc #(+hook-trap+ + 1 + site)`) dispatched by sys.horizon.nn:hook-trap.

(in-package :sys.nx.nvn)

;;; ---- routed loaders (nvn.hook `route` lines) ---------------------------------------------------------------

(defhook-decl "nvnBootstrapLoader"
  :family device :handler nvn-bootstrap-loader :ret :addr
  :args ((name :addr))
  :key :any :lo #x000000 :hi #xFFFFFFFF :layouts () :pure 0 :check nil :pattern 0 :a32 0 :line 18)

(defhook-decl "nvnDeviceGetProcAddress"
  :family device :handler nvn-device-get-proc-address :ret :addr
  :args ((dev :addr) (name :addr))
  :key :any :lo #x000000 :hi #xFFFFFFFF :layouts () :pure 0 :check nil :pattern 0 :a32 0 :line 19)

(defun nvn-bootstrap-loader (name-addr)
  "resolve NAME-ADDR through sys.horizon.nn's hook table -> stub guest address, or 0 (traced at --log 4)"
  (declare (type (unsigned-byte 64) name-addr))
  (hook-lookup-trace 0 name-addr (hook-resolve-stub name-addr)))

(defun nvn-device-get-proc-address (dev name-addr)
  "resolve NAME-ADDR for NVNdevice DEV through sys.horizon.nn's hook table -> stub guest address, or 0 (traced
   at --log 4)"
  (declare (type (unsigned-byte 64) dev name-addr) (ignore dev))
  (hook-lookup-trace 1 name-addr (hook-resolve-stub name-addr)))

(defhook nvn-bootstrap-loader (name) (nvn-bootstrap-loader name))
(defhook nvn-device-get-proc-address (dev name) (nvn-device-get-proc-address dev name))

;;; ---- device ------------------------------------------------------------------------------------------------

(defhook nvn-device-builder-set-defaults (b) (nvn-device-builder-set-defaults b))
(defhook nvn-device-builder-set-flags (b flags) (nvn-device-builder-set-flags b (wrap 32 flags)))
(defhook nvn-device-builder-get-flags (b) (nvn-device-builder-get-flags b))
(defhook nvn-device-initialize (d b) (nvn-device-initialize d b))
(defhook nvn-device-finalize (d) (nvn-device-finalize d))
(defhook nvn-device-set-window-origin-mode (d mode) (nvn-device-set-window-origin-mode d (wrap 32 mode)))
(defhook nvn-device-get-window-origin-mode (d) (nvn-device-get-window-origin-mode d))
(defhook nvn-device-set-depth-mode (d mode) (nvn-device-set-depth-mode d (wrap 32 mode)))
(defhook nvn-device-get-depth-mode (d) (nvn-device-get-depth-mode d))
(defhook nvn-device-get-integer (d what out) (nvn-device-get-integer d (wrap 32 what) out))
(defhook nvn-device-get-texture-handle (d tex smp) (nvn-device-get-texture-handle d (wrap 32 tex) (wrap 32 smp)))
(defhook nvn-device-get-separate-texture-handle (d id) (nvn-device-get-separate-texture-handle d (wrap 32 id)))
(defhook nvn-device-get-separate-sampler-handle (d id) (nvn-device-get-separate-sampler-handle d (wrap 32 id)))
(defhook nvn-device-get-image-handle (d id) (nvn-device-get-image-handle d (wrap 32 id)))
(defhook nvn-device-get-current-timestamp-in-nanoseconds (d) (nvn-device-get-current-timestamp-in-nanoseconds d))

;;; ---- memory pool, buffer, texture, descriptor pools --------------------------------------------------------

(defhook nvn-memory-pool-builder-set-defaults (b) (nvn-memory-pool-builder-set-defaults b))
(defhook nvn-memory-pool-builder-set-device (b d) (nvn-memory-pool-builder-set-device b d))
(defhook nvn-memory-pool-builder-set-storage (b memory size) (nvn-memory-pool-builder-set-storage b memory size))
(defhook nvn-memory-pool-builder-set-flags (b flags) (nvn-memory-pool-builder-set-flags b (wrap 32 flags)))
(defhook nvn-memory-pool-initialize (p b) (nvn-memory-pool-initialize p b))
(defhook nvn-memory-pool-finalize (p) (nvn-memory-pool-finalize p))
(defhook nvn-memory-pool-get-buffer-address (p) (nvn-memory-pool-get-buffer-address p))
(defhook nvn-memory-pool-get-size (p) (nvn-memory-pool-get-size p))
(defhook nvn-memory-pool-get-flags (p) (nvn-memory-pool-get-flags p))
(defhook nvn-memory-pool-map (p) (nvn-memory-pool-map p))

(defhook nvn-buffer-builder-set-defaults (b) (nvn-buffer-builder-set-defaults b))
(defhook nvn-buffer-builder-set-device (b d) (nvn-buffer-builder-set-device b d))
(defhook nvn-buffer-builder-set-storage (b pool offset size)
  (nvn-buffer-builder-set-storage b pool (wrap 64 offset) size))
(defhook nvn-buffer-initialize (buf b) (nvn-buffer-initialize buf b))
(defhook nvn-buffer-finalize (buf) (nvn-buffer-finalize buf))
(defhook nvn-buffer-get-address (buf) (nvn-buffer-get-address buf))
(defhook nvn-buffer-get-size (buf) (nvn-buffer-get-size buf))
(defhook nvn-buffer-map (buf) (nvn-buffer-map buf))

(defhook nvn-texture-builder-set-defaults (b) (nvn-texture-builder-set-defaults b))
(defhook nvn-texture-builder-set-device (b d) (nvn-texture-builder-set-device b d))
(defhook nvn-texture-builder-set-flags (b flags) (nvn-texture-builder-set-flags b (wrap 32 flags)))
(defhook nvn-texture-builder-set-target (b target) (nvn-texture-builder-set-target b (wrap 32 target)))
(defhook nvn-texture-builder-set-width (b w) (nvn-texture-builder-set-width b (wrap 32 w)))
(defhook nvn-texture-builder-set-height (b h) (nvn-texture-builder-set-height b (wrap 32 h)))
(defhook nvn-texture-builder-set-depth (b depth) (nvn-texture-builder-set-depth b (wrap 32 depth)))
(defhook nvn-texture-builder-set-size2-d (b w h) (nvn-texture-builder-set-size-2d b (wrap 32 w) (wrap 32 h)))
(defhook nvn-texture-builder-set-size3-d (b w h d)
  (nvn-texture-builder-set-size-3d b (wrap 32 w) (wrap 32 h) (wrap 32 d)))
(defhook nvn-texture-builder-set-levels (b levels) (nvn-texture-builder-set-levels b (wrap 32 levels)))
(defhook nvn-texture-builder-set-format (b format) (nvn-texture-builder-set-format b (wrap 32 format)))
(defhook nvn-texture-builder-set-samples (b samples) (nvn-texture-builder-set-samples b (wrap 32 samples)))
(defhook nvn-texture-builder-set-stride (b stride) (nvn-texture-builder-set-stride b (wrap 32 stride)))
(defhook nvn-texture-builder-set-storage (b pool offset) (nvn-texture-builder-set-storage b pool (wrap 64 offset)))
(defhook nvn-texture-builder-get-storage-size (b) (nvn-texture-builder-get-storage-size b))
(defhook nvn-texture-builder-get-storage-alignment (b) (nvn-texture-builder-get-storage-alignment b))
(defhook nvn-texture-initialize (tex b) (nvn-texture-initialize tex b))
(defhook nvn-texture-finalize (tex) (nvn-texture-finalize tex))
(defhook nvn-texture-get-width (tex) (nvn-texture-get-width tex))
(defhook nvn-texture-get-height (tex) (nvn-texture-get-height tex))
(defhook nvn-texture-get-depth (tex) (nvn-texture-get-depth tex))
(defhook nvn-texture-get-format (tex) (nvn-texture-get-format tex))
(defhook nvn-texture-get-target (tex) (nvn-texture-get-target tex))
(defhook nvn-texture-get-storage-size (tex) (nvn-texture-get-storage-size tex))
(defhook nvn-texture-get-texture-address (tex) (nvn-texture-get-texture-address tex))

(defhook nvn-texture-pool-initialize (tp pool offset count)
  (nvn-texture-pool-initialize tp pool (wrap 64 offset) (wrap 32 count)))
(defhook nvn-texture-pool-finalize (tp) (nvn-texture-pool-finalize tp))
(defhook nvn-sampler-pool-initialize (sp pool offset count)
  (nvn-sampler-pool-initialize sp pool (wrap 64 offset) (wrap 32 count)))
(defhook nvn-sampler-pool-finalize (sp) (nvn-sampler-pool-finalize sp))

;;; ---- queue -------------------------------------------------------------------------------------------------

(defhook nvn-queue-builder-set-defaults (b) (nvn-queue-builder-set-defaults b))
(defhook nvn-queue-builder-set-device (b d) (nvn-queue-builder-set-device b d))
(defhook nvn-queue-builder-set-flags (b flags) (nvn-queue-builder-set-flags b (wrap 32 flags)))
(defhook nvn-queue-builder-set-command-memory-size (b sz) (nvn-queue-builder-set-command-memory-size b (wrap 32 sz)))
(defhook nvn-queue-builder-set-compute-memory-size (b sz) (nvn-queue-builder-set-compute-memory-size b (wrap 32 sz)))
(defhook nvn-queue-builder-set-control-memory-size (b sz) (nvn-queue-builder-set-control-memory-size b (wrap 32 sz)))
(defhook nvn-queue-builder-set-command-flush-threshold (b sz)
  (nvn-queue-builder-set-command-flush-threshold b (wrap 32 sz)))
(defhook nvn-queue-builder-get-queue-memory-size (b) (nvn-queue-builder-get-queue-memory-size b))
(defhook nvn-queue-builder-set-queue-memory (b mem sz) (nvn-queue-builder-set-queue-memory b mem (wrap 32 sz)))
(defhook nvn-queue-initialize (q b) (nvn-queue-initialize q b))
(defhook nvn-queue-finalize (q) (nvn-queue-finalize q))
(defhook nvn-queue-submit-commands (q n handles) (nvn-queue-submit-commands q (wrap 32 n) handles))
(defhook nvn-queue-flush (q) (nvn-queue-flush q))
(defhook nvn-queue-finish (q) (nvn-queue-finish q))

;;; ---- command buffer ----------------------------------------------------------------------------------------

(defhook nvn-command-buffer-initialize (cb d) (nvn-cmd-initialize cb d))
(defhook nvn-command-buffer-finalize (cb) (nvn-cmd-finalize cb))
(defhook nvn-command-buffer-add-command-memory (cb pool off sz)
  (nvn-cmd-add-command-memory cb pool (wrap 64 off) sz))
(defhook nvn-command-buffer-add-control-memory (cb mem sz) (nvn-cmd-add-control-memory cb mem sz))
(defhook nvn-command-buffer-get-command-memory-size (cb) (nvn-cmd-get-command-memory-size cb))
(defhook nvn-command-buffer-get-command-memory-used (cb) (nvn-cmd-get-command-memory-used cb))
(defhook nvn-command-buffer-get-command-memory-free (cb) (nvn-cmd-get-command-memory-free cb))
(defhook nvn-command-buffer-get-control-memory-size (cb) (nvn-cmd-get-control-memory-size cb))
(defhook nvn-command-buffer-get-control-memory-used (cb) (nvn-cmd-get-control-memory-used cb))
(defhook nvn-command-buffer-get-control-memory-free (cb) (nvn-cmd-get-control-memory-free cb))
(defhook nvn-command-buffer-begin-recording (cb) (nvn-cmd-begin-recording cb))
(defhook nvn-command-buffer-end-recording (cb) (nvn-cmd-end-recording cb))
(defhook nvn-command-buffer-call-commands (cb n handles) (nvn-cmd-call-commands cb (wrap 32 n) handles))
(defhook nvn-command-buffer-barrier (cb bits) (nvn-cmd-barrier cb (wrap 32 bits)))
(defhook nvn-command-buffer-set-texture-pool (cb tp) (nvn-cmd-set-texture-pool cb tp))
(defhook nvn-command-buffer-set-sampler-pool (cb sp) (nvn-cmd-set-sampler-pool cb sp))

;;; ---- state objects & binds ---------------------------------------------------------------------------------

(defhook nvn-blend-state-set-defaults (s) (nvn-blend-state-set-defaults s))
(defhook nvn-blend-state-set-blend-target (s target) (nvn-blend-state-set-blend-target s (wrap 32 target)))
(defhook nvn-blend-state-set-blend-func (s sr dr sa da)
  (nvn-blend-state-set-blend-func s (wrap 32 sr) (wrap 32 dr) (wrap 32 sa) (wrap 32 da)))
(defhook nvn-blend-state-set-blend-equation (s rgb a) (nvn-blend-state-set-blend-equation s (wrap 32 rgb) (wrap 32 a)))

(defhook nvn-color-state-set-defaults (s) (nvn-color-state-set-defaults s))
(defhook nvn-color-state-set-blend-enable (s i on) (nvn-color-state-set-blend-enable s (wrap 32 i) (wrap 32 on)))
(defhook nvn-color-state-set-logic-op (s op) (nvn-color-state-set-logic-op s (wrap 32 op)))
(defhook nvn-color-state-set-alpha-test (s fn) (nvn-color-state-set-alpha-test s (wrap 32 fn)))

(defhook nvn-channel-mask-state-set-defaults (s) (nvn-channel-mask-state-set-defaults s))
(defhook nvn-channel-mask-state-set-channel-mask (s i r g b a)
  (nvn-channel-mask-state-set-channel-mask s (wrap 32 i) (wrap 32 r) (wrap 32 g) (wrap 32 b) (wrap 32 a)))

(defhook nvn-depth-stencil-state-set-defaults (s) (nvn-depth-stencil-state-set-defaults s))
(defhook nvn-depth-stencil-state-set-depth-test-enable (s on)
  (nvn-depth-stencil-state-set-depth-test-enable s (wrap 32 on)))
(defhook nvn-depth-stencil-state-set-depth-write-enable (s on)
  (nvn-depth-stencil-state-set-depth-write-enable s (wrap 32 on)))
(defhook nvn-depth-stencil-state-set-depth-func (s fn) (nvn-depth-stencil-state-set-depth-func s (wrap 32 fn)))
(defhook nvn-depth-stencil-state-set-stencil-test-enable (s on)
  (nvn-depth-stencil-state-set-stencil-test-enable s (wrap 32 on)))
(defhook nvn-depth-stencil-state-set-stencil-func (s face fn)
  (nvn-depth-stencil-state-set-stencil-func s (wrap 32 face) (wrap 32 fn)))
(defhook nvn-depth-stencil-state-set-stencil-op (s face f zf zp)
  (nvn-depth-stencil-state-set-stencil-op s (wrap 32 face) (wrap 32 f) (wrap 32 zf) (wrap 32 zp)))

(defhook nvn-polygon-state-set-defaults (s) (nvn-polygon-state-set-defaults s))
(defhook nvn-polygon-state-set-cull-face (s face) (nvn-polygon-state-set-cull-face s (wrap 32 face)))
(defhook nvn-polygon-state-set-front-face (s face) (nvn-polygon-state-set-front-face s (wrap 32 face)))
(defhook nvn-polygon-state-set-polygon-mode (s mode) (nvn-polygon-state-set-polygon-mode s (wrap 32 mode)))
(defhook nvn-polygon-state-set-polygon-offset-enables (s en)
  (nvn-polygon-state-set-polygon-offset-enables s (wrap 32 en)))

(defhook nvn-multisample-state-set-defaults (s) (nvn-multisample-state-set-defaults s))
(defhook nvn-multisample-state-set-multisample-enable (s on)
  (nvn-multisample-state-set-multisample-enable s (wrap 32 on)))
(defhook nvn-multisample-state-set-samples (s n) (nvn-multisample-state-set-samples s (wrap 32 n)))
(defhook nvn-multisample-state-set-alpha-to-coverage-enable (s on)
  (nvn-multisample-state-set-alpha-to-coverage-enable s (wrap 32 on)))

(defhook nvn-vertex-attrib-state-set-defaults (s) (nvn-vertex-attrib-state-set-defaults s))
(defhook nvn-vertex-attrib-state-set-format (s fmt off)
  (nvn-vertex-attrib-state-set-format s (wrap 32 fmt) (wrap 32 off)))
(defhook nvn-vertex-attrib-state-set-stream-index (s i) (nvn-vertex-attrib-state-set-stream-index s (wrap 32 i)))

(defhook nvn-vertex-stream-state-set-defaults (s) (nvn-vertex-stream-state-set-defaults s))
(defhook nvn-vertex-stream-state-set-stride (s stride) (nvn-vertex-stream-state-set-stride s (wrap 32 stride)))
(defhook nvn-vertex-stream-state-set-divisor (s div) (nvn-vertex-stream-state-set-divisor s (wrap 32 div)))

(defhook nvn-command-buffer-bind-blend-state (cb st) (nvn-cmd-bind-blend-state cb st))
(defhook nvn-command-buffer-bind-color-state (cb st) (nvn-cmd-bind-color-state cb st))
(defhook nvn-command-buffer-bind-channel-mask-state (cb st) (nvn-cmd-bind-channel-mask-state cb st))
(defhook nvn-command-buffer-bind-depth-stencil-state (cb st) (nvn-cmd-bind-depth-stencil-state cb st))
(defhook nvn-command-buffer-bind-polygon-state (cb st) (nvn-cmd-bind-polygon-state cb st))
(defhook nvn-command-buffer-bind-multisample-state (cb st) (nvn-cmd-bind-multisample-state cb st))
(defhook nvn-command-buffer-bind-vertex-attrib-state (cb n st) (nvn-cmd-bind-vertex-attrib-state cb (wrap 32 n) st))
(defhook nvn-command-buffer-bind-vertex-stream-state (cb n st) (nvn-cmd-bind-vertex-stream-state cb (wrap 32 n) st))
(defhook nvn-command-buffer-bind-vertex-buffer (cb i addr sz) (nvn-cmd-bind-vertex-buffer cb (wrap 32 i) addr sz))
(defhook nvn-command-buffer-bind-uniform-buffer (cb st i addr sz)
  (nvn-cmd-bind-uniform-buffer cb (wrap 32 st) (wrap 32 i) addr sz))
(defhook nvn-command-buffer-set-viewport (cb x y w h)
  (nvn-cmd-set-viewport cb (wrap 32 x) (wrap 32 y) (wrap 32 w) (wrap 32 h)))
(defhook nvn-command-buffer-set-depth-range (cb n f) (nvn-cmd-set-depth-range cb n f))
(defhook nvn-command-buffer-set-scissor (cb x y w h)
  (nvn-cmd-set-scissor cb (wrap 32 x) (wrap 32 y) (wrap 32 w) (wrap 32 h)))
(defhook nvn-command-buffer-set-blend-color (cb rgba) (nvn-cmd-set-blend-color cb rgba))
(defhook nvn-command-buffer-set-stencil-value-mask (cb face mask)
  (nvn-cmd-set-stencil-value-mask cb (wrap 32 face) (wrap 32 mask)))
(defhook nvn-command-buffer-set-stencil-mask (cb face mask)
  (nvn-cmd-set-stencil-mask cb (wrap 32 face) (wrap 32 mask)))
(defhook nvn-command-buffer-set-stencil-ref (cb face ref) (nvn-cmd-set-stencil-ref cb (wrap 32 face) (wrap 32 ref)))
(defhook nvn-command-buffer-set-line-width (cb width) (nvn-cmd-set-line-width cb width))
(defhook nvn-command-buffer-set-point-size (cb sz) (nvn-cmd-set-point-size cb sz))
(defhook nvn-command-buffer-set-alpha-ref (cb ref) (nvn-cmd-set-alpha-ref cb ref))
(defhook nvn-command-buffer-set-polygon-offset-clamp (cb factor units clamp)
  (nvn-cmd-set-polygon-offset-clamp cb factor units clamp))
(defhook nvn-command-buffer-set-primitive-restart (cb on idx)
  (nvn-cmd-set-primitive-restart cb (wrap 32 on) (wrap 32 idx)))
(defhook nvn-command-buffer-set-rasterizer-discard (cb on) (nvn-cmd-set-rasterizer-discard cb (wrap 32 on)))
(defhook nvn-command-buffer-set-render-targets (cb n colors views depth dview)
  (nvn-cmd-set-render-targets cb (wrap 32 n) colors views depth dview))

;;; ---- programs, draws, clears, compute, copies --------------------------------------------------------------

(defhook nvn-program-initialize (p d) (nvn-program-initialize p d))
(defhook nvn-program-finalize (p) (nvn-program-finalize p))
(defhook nvn-program-set-shaders (p n sd) (nvn-program-set-shaders p (wrap 32 n) sd))
(defhook nvn-command-buffer-bind-program (cb prog stages) (nvn-cmd-bind-program cb prog (wrap 32 stages)))

(defhook nvn-command-buffer-draw-arrays (cb prim first count)
  (nvn-cmd-draw-arrays cb (wrap 32 prim) (wrap 32 first) (wrap 32 count)))
(defhook nvn-command-buffer-draw-arrays-instanced (cb prim first count base-inst insts)
  (nvn-cmd-draw-arrays-instanced cb (wrap 32 prim) (wrap 32 first) (wrap 32 count)
                                 (wrap 32 base-inst) (wrap 32 insts)))
(defhook nvn-command-buffer-draw-elements (cb prim ty count ib)
  (nvn-cmd-draw-elements cb (wrap 32 prim) (wrap 32 ty) (wrap 32 count) ib))
(defhook nvn-command-buffer-draw-elements-base-vertex (cb prim ty count ib base-v)
  (nvn-cmd-draw-elements-base-vertex cb (wrap 32 prim) (wrap 32 ty) (wrap 32 count) ib (wrap 32 base-v)))
(defhook nvn-command-buffer-draw-elements-instanced (cb prim ty count ib base-v base-inst insts)
  (nvn-cmd-draw-elements-instanced cb (wrap 32 prim) (wrap 32 ty) (wrap 32 count) ib
                                   (wrap 32 base-v) (wrap 32 base-inst) (wrap 32 insts)))
(defhook nvn-command-buffer-clear-color (cb idx rgba mask)
  (nvn-cmd-clear-color cb (wrap 32 idx) rgba (wrap 32 mask)))
(defhook nvn-command-buffer-clear-depth-stencil (cb depth dmask stencil smask)
  (nvn-cmd-clear-depth-stencil cb depth (wrap 32 dmask) (wrap 32 stencil) (wrap 32 smask)))
(defhook nvn-command-buffer-dispatch-compute (cb x y z)
  (nvn-cmd-dispatch-compute cb (wrap 32 x) (wrap 32 y) (wrap 32 z)))

(defhook nvn-command-buffer-copy-buffer-to-buffer (cb src dst sz flags)
  (nvn-cmd-copy-buffer-to-buffer cb src dst sz (wrap 32 flags)))
(defhook nvn-command-buffer-copy-buffer-to-texture (cb src tex view reg flags)
  (nvn-cmd-copy-buffer-to-texture cb src tex view reg (wrap 32 flags)))
(defhook nvn-command-buffer-copy-texture-to-buffer (cb tex view reg dst flags)
  (nvn-cmd-copy-texture-to-buffer cb tex view reg dst (wrap 32 flags)))
(defhook nvn-command-buffer-copy-texture-to-texture (cb s sv sr d dv dr flags)
  (nvn-cmd-copy-texture-to-texture cb s sv sr d dv dr (wrap 32 flags)))
(defhook nvn-command-buffer-update-uniform-buffer (cb buf bsz off sz data)
  (nvn-cmd-update-uniform-buffer cb buf bsz (wrap 64 off) sz data))

;;; ---- sync and events ---------------------------------------------------------------------------------------

(defhook nvn-sync-initialize (s d) (nvn-sync-initialize s d))
(defhook nvn-sync-initialize-from-fenced-glsync (s d gl-sync status)
  (nvn-sync-initialize-from-fenced-glsync s d (wrap 32 gl-sync) status))
(defhook nvn-sync-create-glsync (s gl-sync) (nvn-sync-create-glsync s gl-sync))
(defhook nvn-sync-finalize (s) (nvn-sync-finalize s))
(defhook nvn-sync-wait (s timeout) (nvn-sync-wait s timeout))
(defhook nvn-queue-fence-sync (q s cond flags) (nvn-queue-fence-sync q s (wrap 32 cond) (wrap 32 flags)))
(defhook nvn-queue-wait-sync (q s) (nvn-queue-wait-sync q s) 1)
(defhook nvn-command-buffer-fence-sync (cb s cond flags) (nvn-cmd-fence-sync cb s (wrap 32 cond) (wrap 32 flags)))
(defhook nvn-command-buffer-wait-sync (cb s) (nvn-cmd-wait-sync cb s))

(defhook nvn-event-builder-set-defaults (b) (nvn-event-builder-set-defaults b))
(defhook nvn-event-builder-set-storage (b pool off) (nvn-event-builder-set-storage b pool (wrap 64 off)))
(defhook nvn-event-initialize (e b) (nvn-event-initialize e b))
(defhook nvn-event-finalize (e) (nvn-event-finalize e))
(defhook nvn-event-get-value (e) (nvn-event-get-value e))
(defhook nvn-event-signal (e mode val) (nvn-event-signal e (wrap 32 mode) val))
(defhook nvn-command-buffer-signal-event (cb e mode loc flags val)
  (nvn-cmd-signal-event cb e (wrap 32 mode) (wrap 32 loc) (wrap 32 flags) val))
(defhook nvn-command-buffer-wait-event (cb e mode val) (nvn-cmd-wait-event cb e (wrap 32 mode) val))
