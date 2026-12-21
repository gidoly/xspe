;; nvnstx.lisp - the state objects' other fields (src/sys/nx/nvn/stateext.lisp): the advanced blend modes and
;; the multisample extras, each called through its hook's trap, and their bind run through the 3D engine of
;; src/isa/sm53.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; The values to check by hand:
;;  - a blend state's SetDefaults gives no advanced mode, overlap 0, a premultiplied source and a normalized
;;    destination; the advanced setters change only their own bits (the blend func stays ONE, ZERO, ONE, ZERO);
;;  - a multisample state's SetDefaults gives the alpha to coverage dither on, the others off or 0, and a grid of
;;    4x4 pixels; a raster count of 3, a mode of 5 and a target of 8 are ignored;
;;  - the grid by the larger of the samples and the raster samples: 4 gives 2x2, 16 gives 1x1, 2 gives 2x4;
;;  - SetSampleLocations in 1/16 pixel, x | y << 4: (0.5, 0.25) is #x48 (8.5 and 4.5 rounded down after the
;;    0.5 is added), (NaN, -1) is 0, (1.0, 0.93) is #xFF; locations 2 and 3 keep #x88; first 15 with 2 changes
;;    nothing;
;;  - the bind with 16 raster samples, modulation 2, coverage to color on to target 3, dither on and the
;;    locations on (not a grid): SET_TIR 1, SET_ANTI_ALIAS_RASTER 6 (4x4), SET_TIR_MODULATION 2,
;;    SET_COVERAGE_TO_COLOR #x31, the dither 1, the first position word #x88FF0048 and the fourth #x88888888;
;;    with the locations off, each position word is 0;
;;  - an advanced mode in a bound blend state and coverage truncation say once that they are not drawn;
;;  - the sync's and the window's debug labels answer (no 0) and do nothing.
(in-package :sys.nx.nvn)

(t-reset)

(defun put-name (at s)
  (dotimes (i (length s)) (nw8 (+ at i) (char-code (char s i))))
  (nw8 (+ at (length s)) 0)
  at)
(defun lookup (name) (nvn-device-get-proc-address 0 (put-name (+ +t-obj-base+ #xF000) name)))
(defun trap (name &rest args)
  "call the stub that NAME's lookup gave, with ARGS in X0.., from 0x400000 -> X0"
  (let ((cpu (make-a64)) (stub (lookup name)))
    (loop for a in args for i from 0 do (setf (aref (a64-x cpu) i) a))
    (setf (aref (a64-x cpu) 30) #x400000)
    (hook-trap cpu (ldb (byte 16 5) (nr32 stub)))
    (aref (a64-x cpu) 0)))
(defun nvn (name &rest args) (apply #'trap (concatenate 'string "nvn" name) args))
(defun regs (ch &rest ms) (mapcar (lambda (m) (mx-r3d ch m)) ms))

(let* ((objs (t-setup-basic))
       (q (third objs))
       (cb (fourth objs))
       (ch (nvn-queue-channel q))
       (bs (+ +t-obj-base+ #x800))
       (ms (+ +t-obj-base+ #x840))
       (outs (+ +t-obj-base+ #x880))
       (xy (+ +t-obj-base+ #x8C0))
       (handles (+ +t-obj-base+ #x900)))
  ;; the advanced blend
  (nvn-blend-state-set-defaults bs)
  (flet ((adv () (list (nvn "BlendStateGetAdvancedMode" bs) (nvn "BlendStateGetAdvancedOverlap" bs)
                       (nvn "BlendStateGetAdvancedPremultipliedSrc" bs) (nvn "BlendStateGetAdvancedNormalizedDst" bs))))
    (t-check "blend defaults: mode, overlap, premultiplied, normalized" (adv) '(0 0 1 1))
    (nvn "BlendStateSetAdvancedMode" bs #x15)
    (nvn "BlendStateSetAdvancedOverlap" bs 2)
    (nvn "BlendStateSetAdvancedPremultipliedSrc" bs 0)
    (nvn "BlendStateSetAdvancedNormalizedDst" bs 0)
    (t-check "blend advanced set" (adv) '(#x15 2 0 0))
    (nvn-blend-state-get-blend-func bs outs (+ outs 4) (+ outs 8) (+ outs 12))
    (t-check "blend func kept" (loop for i below 4 collect (nr32 (+ outs (* 4 i)))) '(2 1 2 1)))

  ;; the multisample extras
  (nvn-multisample-state-set-defaults ms)
  (flet ((ext () (list (nvn "MultisampleStateGetAlphaToCoverageDither" ms) (nvn "MultisampleStateGetRasterSamples" ms)
                       (nvn "MultisampleStateGetCoverageModulationMode" ms)
                       (nvn "MultisampleStateGetCoverageToColorEnable" ms)
                       (nvn "MultisampleStateGetCoverageToColorOutput" ms)
                       (nvn "MultisampleStateGetCoverageTruncationEnable" ms)
                       (nvn "MultisampleStateGetSampleLocationsEnable" ms)
                       (nvn "MultisampleStateGetSampleLocationsGridEnable" ms)))
         (grid () (nw32 outs 0) (nw32 (+ outs 4) 0)
           (nvn "MultisampleStateGetSampleLocationsGrid" ms outs (+ outs 4))
           (list (nr32 outs) (nr32 (+ outs 4)))))
    (t-check "multisample defaults: dither, raster, mode, c2c, c2c out, truncation, locations, grid"
             (ext) '(1 0 0 0 0 0 0 0))
    (t-check "default grid" (grid) '(4 4))
    (nvn "MultisampleStateSetRasterSamples" ms 3)
    (nvn "MultisampleStateSetCoverageModulationMode" ms 5)
    (nvn "MultisampleStateSetCoverageToColorOutput" ms 8)
    (t-check "invalid values ignored" (ext) '(1 0 0 0 0 0 0 0))
    (nvn "MultisampleStateSetRasterSamples" ms 4)
    (t-check "grid of raster 4" (grid) '(2 2))
    (nvn "MultisampleStateSetRasterSamples" ms 16)
    (t-check "grid of raster 16" (grid) '(1 1))
    (nvn "MultisampleStateSetRasterSamples" ms 0)
    (nvn-multisample-state-set-samples ms 2)
    (t-check "grid of samples 2" (grid) '(2 4))
    (nvn-multisample-state-set-samples ms 1)
    (nvn "MultisampleStateSetRasterSamples" ms 16)
    (nvn "MultisampleStateSetCoverageModulationMode" ms 2)
    (nvn "MultisampleStateSetCoverageToColorEnable" ms 1)
    (nvn "MultisampleStateSetCoverageToColorOutput" ms 3)
    (nvn "MultisampleStateSetCoverageTruncationEnable" ms 1)
    (nvn "MultisampleStateSetCoverageTruncationEnable" ms 1)
    (nvn "MultisampleStateSetSampleLocationsEnable" ms 1)
    (nvn "MultisampleStateSetSampleLocationsGridEnable" ms 1)
    (t-check "multisample set" (ext) '(1 16 2 1 3 1 1 1))
    (nvn "MultisampleStateSetSampleLocationsGridEnable" ms 0)
    (nvn "MultisampleStateSetCoverageTruncationEnable" ms 0)
    (t-check "flags cleared" (list (nvn "MultisampleStateGetSampleLocationsGridEnable" ms)
                                   (nvn "MultisampleStateGetCoverageTruncationEnable" ms)
                                   (nvn "MultisampleStateGetSampleLocationsEnable" ms))
             '(0 0 1)))
  (nw32 xy (f32-bits 0.5))
  (nw32 (+ xy 4) (f32-bits 0.25))
  (nw32 (+ xy 8) #x7FC00000)
  (nw32 (+ xy 12) (f32-bits -1.0))
  (nw32 (+ xy 16) (f32-bits 1.0))
  (nw32 (+ xy 20) (f32-bits 0.93))
  (nvn "MultisampleStateSetSampleLocations" ms 0 2 xy)
  (nvn "MultisampleStateSetSampleLocations" ms 15 2 (+ xy 16))
  (nvn "MultisampleStateSetSampleLocations" ms 1 1 0)
  (t-check "locations 0 to 3" (loop for i below 4 collect (nr8 (+ ms 8 i))) '(#x48 0 #x88 #x88))
  (nvn "MultisampleStateSetSampleLocations" ms 2 1 (+ xy 16))
  (t-check "location 2" (nr8 (+ ms 10)) #xFF)

  ;; the bind
  (let ((pos (list (mxr :3d set-anti-alias-sample-positions 0) (mxr :3d set-anti-alias-sample-positions 3))))
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-bind-blend-state cb bs)
    (nvn-cmd-bind-blend-state cb bs)
    (nvn-cmd-bind-multisample-state cb ms)
    (nw64 handles (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 handles)
    (nvn-queue-finish q)
    (t-check "bind: tir, raster, modulation, coverage to color, dither"
             (regs ch (mxr :3d set-tir) (mxr :3d set-anti-alias-raster) (mxr :3d set-tir-modulation)
                   (mxr :3d set-coverage-to-color) (mxr :3d set-alpha-to-coverage-dither-control))
             '(1 6 2 #x31 1))
    (t-check "bind: positions 0 and 3" (apply #'regs ch pos) '(#x88FF0048 #x88888888))
    (nvn "MultisampleStateSetSampleLocationsEnable" ms 0)
    (nvn "MultisampleStateSetRasterSamples" ms 0)
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-bind-multisample-state cb ms)
    (nw64 handles (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 handles)
    (nvn-queue-finish q)
    (t-check "bind: no raster, positions 0 and 3"
             (cons (mx-r3d ch (mxr :3d set-tir)) (apply #'regs ch pos)) '(0 0 0)))

  ;; the debug labels of the sync and the window
  (nw64 outs #x1234)
  (nvn "SyncSetDebugLabel" outs xy)
  (nvn "WindowSetDebugLabel" outs xy)
  (t-check "sync and window labels: found, nothing written"
           (list (/= (lookup "nvnSyncSetDebugLabel") 0) (/= (lookup "nvnWindowSetDebugLabel") 0) (nr64 outs))
           '(t t #x1234))

  ;; non-1 truthy :bool values normalize cleanly in SetRenderEnable and SetConservativeRasterEnable
  (nvn-cmd-begin-recording cb)
  (nvn "CommandBufferSetRenderEnable" cb 2)
  (nvn "CommandBufferSetConservativeRasterEnable" cb 2)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "non-1 truthy bool enables render and conservative raster"
           (regs ch (mxr :3d set-render-enable-c) (mxr :3d set-conservative-raster))
           (list (mxv :3d set-render-enable-c mode true) 1))
  (nvn "BlendStateSetAdvancedPremultipliedSrc" bs 0)
  (nvn "BlendStateSetAdvancedNormalizedDst" bs 0)
  (nvn "BlendStateSetAdvancedPremultipliedSrc" bs 2)
  (nvn "BlendStateSetAdvancedNormalizedDst" bs 2)
  (t-check "advanced blend bool setters normalize non-1 truthy values"
           (list (nvn "BlendStateGetAdvancedPremultipliedSrc" bs)
                 (nvn "BlendStateGetAdvancedNormalizedDst" bs))
           '(1 1))
  ;; Iterated blend, coverage truncation (SET_TIR_CONTROL), ZCull ZF32, ResolveDepthBuffer, subtile, thresholds, discard
  (nvn "MultisampleStateSetCoverageTruncationEnable" ms 1)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-bind-blend-state cb bs)
  (nvn-cmd-bind-multisample-state cb ms)
  (nvn "CommandBufferSetZCullZF32CompressionEnable" cb 1)
  (nvn "CommandBufferResolveDepthBuffer" cb)
  (nvn "CommandBufferSetColorReductionThresholds" cb 1 5 9)
  (nvn "CommandBufferOverrideSubtileSize" cb 1 16)
  (nvn "CommandBufferDiscardColor" cb 2)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "iterated blend, coverage truncation, ZCull ZF32, resolve, subtile, discard"
           (regs ch (mxr :3d set-iterated-blend) (mxr :3d set-iterated-blend-pass)
                 (mxr :3d set-tir-control) (mxr :3d set-z-compression)
                 (mxr :3d set-zcull-dir-format) (mxr :3d decompress-zeta-surface)
                 (mxr :3d set-compression-threshold) (mxr :3d set-subtiling-perf-knob-b)
                 (mxr :3d decompress-surface))
           (list 3 21 2 1 (ash 3 16) #x11 5 16 2)))
