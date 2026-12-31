;;;; stateext.lisp - the state objects' other fields: the advanced blend modes and the multisample extras.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c and nvn_obj.h ([SCARLETNX]).
;;;;
;;;; The advanced blend mode (NV_blend_equation_advanced) is in bits 37 to 42
;;;; of the blend state, the normalized destination in bit 43, the overlap in
;;;; bits 44 and 45 and the premultiplied source in bit 46, as ScarletNX keeps
;;;; them. SetDefaults sets the premultiplied source and the normalized
;;;; destination (state.lisp). Maxwell's 3D class has no advanced blend, so a
;;;; bind of a state with an advanced mode draws plain blending and says so
;;;; once (state.lisp).
;;;;
;;;; The multisample state (24 bytes) keeps the raster samples at byte 3, the
;;;; coverage modulation at byte 4, the coverage to color target at byte 5,
;;;; the flags at byte 6 and the 16 sample locations from byte 8 (each x in
;;;; the low nibble and y in the high nibble, in 1/16 pixel). A setter
;;;; ignores a value that the driver does not take. Its bind writes them as
;;;; Maxwell methods (state.lisp). The coverage truncation is a flag of the
;;;; Switch 2 that the 3D class does not have: it is kept for its getter, and
;;;; said once.

(in-package :sys.nx.nvn)

(defun nvn-blend-state-set-field (s pos width v)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 8) pos width) (type (unsigned-byte 32) v))
  (nw64 s (dpb v (byte width pos) (nr64 s)))
  nil)

(defun nvn-blend-state-get-field (s pos width)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 8) pos width))
  (ldb (byte width pos) (nr64 s)))

;;; ---- NVNmultisampleState ----------------------------------------------------------------------------------------

(defun nvn-ms-flag-set (s flag on)
  "set or clear FLAG (+nvn-ms-...+) in the flags of S"
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) flag on))
  (let ((f (nr8 (+ s +ms-flags+))))
    (declare (type (unsigned-byte 32) f))
    (nw8 (+ s +ms-flags+) (if (/= on 0) (logior f flag) (logand f (logxor flag #xFF)))))
  nil)

(defun nvn-ms-flag (s flag)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) flag))
  (if (= (logand (nr8 (+ s +ms-flags+)) flag) 0) 0 1))

(defun nvn-multisample-state-set-raster-samples (s n)
  "0, 2, 4, 8 or 16; the driver ignores another count"
  (declare (type (unsigned-byte 64) s) (type (signed-byte 32) n))
  (when (or (= n 0) (= n 2) (= n 4) (= n 8) (= n 16))
    (nw8 (+ s +ms-raster+) (wrap 8 n)))
  nil)

(defun nvn-multisample-state-set-coverage-modulation-mode (s mode)
  "0 none, 1 RGB, 2 alpha, 3 RGBA; the driver ignores another mode"
  (declare (type (unsigned-byte 64) s) (type (signed-byte 32) mode))
  (when (and (>= mode 0) (<= mode 3))
    (nw8 (+ s +ms-coverage-mod+) (wrap 8 mode)))
  nil)

(defun nvn-multisample-state-set-coverage-to-color-output (s output)
  "a color target, 0 to 7; the driver ignores another"
  (declare (type (unsigned-byte 64) s) (type (signed-byte 32) output))
  (when (and (>= output 0) (< output 8))
    (nw8 (+ s +ms-cov-out+) (wrap 8 output)))
  nil)

(defun nvn-multisample-state-set-coverage-truncation-enable (s on)
  (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) on))
  (nvn-ms-flag-set s +nvn-ms-cov-trunc+ on)
  nil)

(defun nvn-multisample-state-get-sample-locations-grid (s w h)
  "the pixels that the 16 locations cover, by the larger of the samples and the raster samples: 4x4 for one
   sample, 2x4 for two, 2x2 for four, 1x2 for eight and 1x1 for sixteen; another count writes nothing"
  (declare (type (unsigned-byte 64) s w h))
  (let ((n (max (nr8 (+ s 1)) (nr8 (+ s +ms-raster+)))))
    (declare (type (unsigned-byte 32) n))
    (case n
      ((0 1) (nw32 w 4) (nw32 h 4))
      (2 (nw32 w 2) (nw32 h 4))
      (4 (nw32 w 2) (nw32 h 2))
      (8 (nw32 w 1) (nw32 h 2))
      (16 (nw32 w 1) (nw32 h 1))
      (otherwise nil)))
  nil)

(defun nvn-sample-location-q (bits)
  "a location's component (IEEE single BITS, in pixels) in 1/16 pixel, rounded to nearest: a NaN or a negative
   value gives 0, and 15 is the largest"
  (declare (type (unsigned-byte 32) bits))
  (let ((v (bits-f32 bits)))
    (declare (type single-float v))
    (cond ((not (>= v 0.0)) 0)
          ((>= v 0.9375) 15)
          (t (fcvt-to-int :f32 :rtz (f32-bits (+ (* v 16.0) 0.5)) 0 15)))))

(defun nvn-multisample-state-set-sample-locations (s first n xy)
  "locations FIRST.. from N pairs of floats {x, y} at XY; an invalid range changes nothing"
  (declare (type (unsigned-byte 64) s xy) (type (signed-byte 32) first n))
  (unless (or (< first 0) (> first 16) (< n 0) (> n (- 16 first)) (and (> n 0) (= xy 0)))
    (dotimes (i n)
      (let ((at (+ xy (* 8 i))))
        (declare (type (unsigned-byte 64) at))
        (nw8 (+ s +ms-locations+ (wrap 32 (+ first i)))
             (logior (nvn-sample-location-q (nr32 at)) (ash (nvn-sample-location-q (nr32 (+ at 4))) 4))))))
  nil)

(defun nvn-multisample-state-get-sample-locations (s first n xy)
  "write N pairs of floats {x, y} at XY from quantized locations FIRST..; an invalid range writes nothing"
  (declare (type (unsigned-byte 64) s xy) (type (signed-byte 32) first n))
  (unless (or (< first 0) (> first 16) (< n 0) (> n (- 16 first)) (and (> n 0) (= xy 0)))
    (dotimes (i n)
      (let* ((b (nr8 (+ s +ms-locations+ (wrap 32 (+ first i)))))
             (at (+ xy (* 8 i))))
        (declare (type (unsigned-byte 32) b) (type (unsigned-byte 64) at))
        (nw32 at (f32-bits (* (float (logand b 15) 1.0) 0.0625)))
        (nw32 (+ at 4) (f32-bits (* (float (ash b -4) 1.0) 0.0625))))))
  nil)

;;; ---- the hooks ------------------------------------------------------------------------------------------------

(defhook nvn-blend-state-set-advanced-mode "nvnBlendStateSetAdvancedMode"
  :family state :ret :void :args ((s :addr) (mode :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnblendstate* nvn-nvnblendadvancedmode)
  (nvn-blend-state-set-field s +blend-adv+ 6 (wrap 32 mode)))
(defhook nvn-blend-state-get-advanced-mode "nvnBlendStateGetAdvancedMode"
  :family state :ret :i32 :args ((s :addr)) :nvn-ret nvn-nvnblendadvancedmode :nvn-args (nvn-const-nvnblendstate*)
  (nvn-blend-state-get-field s +blend-adv+ 6))
(defhook nvn-blend-state-set-advanced-overlap "nvnBlendStateSetAdvancedOverlap"
  :family state :ret :void :args ((s :addr) (overlap :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnblendstate* nvn-nvnblendadvancedoverlap)
  (nvn-blend-state-set-field s +blend-adv-ovl+ 2 (wrap 32 overlap)))
(defhook nvn-blend-state-get-advanced-overlap "nvnBlendStateGetAdvancedOverlap"
  :family state :ret :i32 :args ((s :addr)) :nvn-ret nvn-nvnblendadvancedoverlap :nvn-args (nvn-const-nvnblendstate*)
  (nvn-blend-state-get-field s +blend-adv-ovl+ 2))
(defhook nvn-blend-state-set-advanced-premultiplied-src "nvnBlendStateSetAdvancedPremultipliedSrc"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvnblendstate* nvn-nvnboolean)
  (nvn-blend-state-set-field s +blend-adv-pms+ 1 (if (/= on 0) 1 0)))
(defhook nvn-blend-state-get-advanced-premultiplied-src "nvnBlendStateGetAdvancedPremultipliedSrc"
  :family state :ret :bool :args ((s :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvnblendstate*)
  (nvn-blend-state-get-field s +blend-adv-pms+ 1))
(defhook nvn-blend-state-set-advanced-normalized-dst "nvnBlendStateSetAdvancedNormalizedDst"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvnblendstate* nvn-nvnboolean)
  (nvn-blend-state-set-field s +blend-adv-npm+ 1 (if (/= on 0) 1 0)))
(defhook nvn-blend-state-get-advanced-normalized-dst "nvnBlendStateGetAdvancedNormalizedDst"
  :family state :ret :bool :args ((s :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvnblendstate*)
  (nvn-blend-state-get-field s +blend-adv-npm+ 1))

(defhook nvn-multisample-state-set-alpha-to-coverage-dither "nvnMultisampleStateSetAlphaToCoverageDither"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-nvnboolean)
  (nvn-ms-flag-set s +nvn-ms-a2c-dither+ on))
(defhook nvn-multisample-state-get-alpha-to-coverage-dither "nvnMultisampleStateGetAlphaToCoverageDither"
  :family state :ret :bool :args ((s :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvnmultisamplestate*)
  (nvn-ms-flag s +nvn-ms-a2c-dither+))
(defhook nvn-multisample-state-set-raster-samples "nvnMultisampleStateSetRasterSamples"
  :family state :ret :void :args ((s :addr) (n :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-int)
  (nvn-multisample-state-set-raster-samples s n))
(defhook nvn-multisample-state-get-raster-samples "nvnMultisampleStateGetRasterSamples"
  :family state :ret :i32 :args ((s :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvnmultisamplestate*)
  (nr8 (+ s +ms-raster+)))
(defhook nvn-multisample-state-set-coverage-modulation-mode "nvnMultisampleStateSetCoverageModulationMode"
  :family state :ret :void :args ((s :addr) (mode :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-nvncoveragemodulationmode)
  (nvn-multisample-state-set-coverage-modulation-mode s mode))
(defhook nvn-multisample-state-get-coverage-modulation-mode "nvnMultisampleStateGetCoverageModulationMode"
  :family state :ret :i32 :args ((s :addr)) :nvn-ret nvn-nvncoveragemodulationmode :nvn-args (nvn-const-nvnmultisamplestate*)
  (nr8 (+ s +ms-coverage-mod+)))
(defhook nvn-multisample-state-set-coverage-to-color-enable "nvnMultisampleStateSetCoverageToColorEnable"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-nvnboolean)
  (nvn-ms-flag-set s +nvn-ms-cov-to-color+ on))
(defhook nvn-multisample-state-get-coverage-to-color-enable "nvnMultisampleStateGetCoverageToColorEnable"
  :family state :ret :bool :args ((s :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvnmultisamplestate*)
  (nvn-ms-flag s +nvn-ms-cov-to-color+))
(defhook nvn-multisample-state-set-coverage-to-color-output "nvnMultisampleStateSetCoverageToColorOutput"
  :family state :ret :void :args ((s :addr) (output :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-int)
  (nvn-multisample-state-set-coverage-to-color-output s output))
(defhook nvn-multisample-state-get-coverage-to-color-output "nvnMultisampleStateGetCoverageToColorOutput"
  :family state :ret :i32 :args ((s :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvnmultisamplestate*)
  (nr8 (+ s +ms-cov-out+)))
(defhook nvn-multisample-state-set-sample-locations-enable "nvnMultisampleStateSetSampleLocationsEnable"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-nvnboolean)
  (nvn-ms-flag-set s +nvn-ms-locations+ on))
(defhook nvn-multisample-state-get-sample-locations-enable "nvnMultisampleStateGetSampleLocationsEnable"
  :family state :ret :bool :args ((s :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvnmultisamplestate*)
  (nvn-ms-flag s +nvn-ms-locations+))
(defhook nvn-multisample-state-set-sample-locations-grid-enable "nvnMultisampleStateSetSampleLocationsGridEnable"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-nvnboolean)
  (nvn-ms-flag-set s +nvn-ms-grid+ on))
(defhook nvn-multisample-state-get-sample-locations-grid-enable "nvnMultisampleStateGetSampleLocationsGridEnable"
  :family state :ret :bool :args ((s :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvnmultisamplestate*)
  (nvn-ms-flag s +nvn-ms-grid+))
(defhook nvn-multisample-state-set-coverage-truncation-enable "nvnMultisampleStateSetCoverageTruncationEnable"
  :family state :ret :void :args ((s :addr) (on :bool))
  (nvn-multisample-state-set-coverage-truncation-enable s on))
(defhook nvn-multisample-state-get-coverage-truncation-enable "nvnMultisampleStateGetCoverageTruncationEnable"
  :family state :ret :bool :args ((s :addr))
  (nvn-ms-flag s +nvn-ms-cov-trunc+))
(defhook nvn-multisample-state-get-sample-locations-grid "nvnMultisampleStateGetSampleLocationsGrid"
  :family state :ret :void :args ((s :addr) (w :addr) (h :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-int* nvn-int*)
  (nvn-multisample-state-get-sample-locations-grid s w h))
(defhook nvn-multisample-state-set-sample-locations "nvnMultisampleStateSetSampleLocations"
  :family state :ret :void :args ((s :addr) (first :i32) (n :i32) (xy :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-int nvn-int nvn-const-float*)
  (nvn-multisample-state-set-sample-locations s first n xy))
(defhook nvn-multisample-state-get-sample-locations "nvnMultisampleStateGetSampleLocations"
  :family state :ret :void :args ((s :addr) (first :i32) (n :i32) (xy :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvnmultisamplestate* nvn-int nvn-int nvn-float*)
  (nvn-multisample-state-get-sample-locations s first n xy))
