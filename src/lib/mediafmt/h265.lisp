;;;; h265.lisp - H.265 (HEVC) byte stream, NAL units, VPS, SPS, PPS, and slice headers as data ([H265] 7.3, Annex B, Annex E).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative transcription of ITU-T H.265 syntax tables using syntax.lisp's vocabulary:
;;;;   - Annex-B start-code framing (B.1, B.2)
;;;;   - 2-byte HEVC NAL unit header + RBSP emulation prevention (7.3.1.2, 7.4.1)
;;;;   - Profile, tier, and level (7.3.3)
;;;;   - Scaling list data and default tables (7.3.4, Table 7-5, Table 7-6)
;;;;   - Video Parameter Set (VPS, 7.3.2.1)
;;;;   - Sequence Parameter Set (SPS, 7.3.2.2.1) with short-term & long-term RPS (7.3.7) and VUI (E.2.1)
;;;;   - Picture Parameter Set (PPS, 7.3.2.3.1)
;;;;   - Slice segment header (7.3.6.1) up through RPS and temporal MVP flags

(in-package :lib)

(defmediaframing h265-annexb
  :spec "[H265] B.1, B.2"
  :kind :start-code :prefix #x000001 :prefix-bytes 3
  :unit h265-nal-unit
  :dispatch ((32 h265-vps) (33 h265-sps) (34 h265-pps)))

(defmediasyntax h265-nal-unit
    (:spec "[H265] 7.3.1.2" :root t :layer :bytes
     :payload (:escaped :zeros 2 :byte 3))
  (forbidden-zero-bit (u 1) :equal 0)
  (nal-unit-type (u 6))
  (nuh-layer-id (u 6))
  (nuh-temporal-id-plus1 (u 3) :min 1))

(defmediasyntax h265-rbsp-trailing-bits (:spec "[H265] 7.3.2.11")
  (rbsp-stop-one-bit (u 1) :equal 1 :local t)
  (:while (/= (mod (:bit-pos) 8) 0)
    (rbsp-alignment-zero-bit (u 1) :equal 0 :local t)))

;; ITU-T H.265 Table 7-5 & 7-6: Default 4x4 (all 16) and 8x8/16x16/32x32 Intra/Inter scaling lists
;; in up-right diagonal scan order (Table 7-5 / 7-6).
(defmediatable h265-default-4x4
  :spec "[H265] Table 7-5" :dims (16)
  :values (16 16 16 16 16 16 16 16 16 16 16 16 16 16 16 16))

(defmediatable h265-default-8x8-intra
  :spec "[H265] Table 7-6 (Intra)" :dims (64)
  :values (16 16 16 16 16 16 16 16 16 16 17 16 17 16 17 18
           17 18 18 17 18 21 19 20 21 20 19 21 24 22 22 24
           24 22 22 24 25 25 27 30 27 25 25 29 31 35 35 31
           29 36 41 44 41 36 47 54 54 47 65 70 65 88 88 115))

(defmediatable h265-default-8x8-inter
  :spec "[H265] Table 7-6 (Inter)" :dims (64)
  :values (16 16 16 16 16 16 16 16 16 16 17 17 17 17 17 18
           18 18 18 18 18 20 20 20 20 20 20 20 24 24 24 24
           24 24 24 24 25 25 25 25 25 25 25 28 28 28 28 28
           28 33 33 33 33 33 41 41 41 41 54 54 54 71 71 91))

;; Up-right diagonal scan order (6.5.3): coded scan index -> raster position (row * N + col).
(defmediatable h265-diag-4x4
  :spec "[H265] 6.5.3 (4x4 up-right diagonal)" :dims (16)
  :values (0 4 1 8 5 2 12 9 6 3 13 10 7 14 11 15))

(defmediatable h265-diag-8x8
  :spec "[H265] 6.5.3 (8x8 up-right diagonal)" :dims (64)
  :values (0 8 1 16 9 2 24 17 10 3 32 25 18 11 4 40
           33 26 19 12 5 48 41 34 27 20 13 6 56 49 42 35
           28 21 14 7 57 50 43 36 29 22 15 58 51 44 37 30
           23 59 52 45 38 31 60 53 46 39 61 54 47 62 55 63))

;; profile_tier_level(profilePresentFlag, maxNumSubLayersMinus1) ([H265] 7.3.3)
(defmediasyntax h265-profile-tier-level
    (:spec "[H265] 7.3.3" :params (profile-present-flag max-num-sub-layers-minus1) :inline ptl)
  (:when profile-present-flag
    (general-profile-space (u 2))
    (general-tier-flag (u 1))
    (general-profile-idc (u 5))
    (general-profile-compatibility-flags (u 32))
    (general-progressive-source-flag (u 1))
    (general-interlaced-source-flag (u 1))
    (general-non-packed-constraint-flag (u 1))
    (general-frame-only-constraint-flag (u 1))
    ;; 44 constraint / reserved bits split as 12 + 32
    (general-constraint-hi (u 12))
    (general-constraint-lo (u 32)))
  (general-level-idc (u 8))
  (:repeat (i max-num-sub-layers-minus1 :max 6)
    (sub-layer-profile-present-flag (u 1))
    (sub-layer-level-present-flag (u 1)))
  (:when (> max-num-sub-layers-minus1 0)
    (:repeat (j (- 8 max-num-sub-layers-minus1) :max 8)
      (reserved-zero-2bits-sl (u 2) :local t)))
  (:repeat (i max-num-sub-layers-minus1 :max 6)
    (:when sub-layer-profile-present-flag
      (sl-profile-space (u 2) :local t)
      (sl-tier-flag (u 1) :local t)
      (sl-profile-idc (u 5) :local t)
      (sl-profile-compat (u 32) :local t)
      (sl-progressive (u 1) :local t)
      (sl-interlaced (u 1) :local t)
      (sl-non-packed (u 1) :local t)
      (sl-frame-only (u 1) :local t)
      (sl-constraint-hi (u 12) :local t)
      (sl-constraint-lo (u 32) :local t))
    (:when sub-layer-level-present-flag
      (sub-layer-level-idc (u 8)))))

;; scaling_list_data() ([H265] 7.3.4)
(defmediasyntax h265-scaling-list-data (:spec "[H265] 7.3.4" :inline sl)
  (:repeat (sid 4 :max 4)
    (:repeat (mid (if (= sid 3) 2 6) :max 6)
      (pred-mode-flag (u 1))
      (:when (not pred-mode-flag)
        (pred-matrix-id-delta (ue) :max 6))
      (:when pred-mode-flag
        (:let next-coef 8)
        (:let coef-num (if (= sid 0) 16 64))
        (:when (> sid 1)
          (dc-coef-minus8 (se) :min -7 :max 247)
          (:set next-coef (+ dc-coef-minus8 8)))
        (:repeat (k coef-num :max 64)
          (delta-coef (se) :min -128 :max 127 :local t)
          (:set next-coef (mod (+ next-coef delta-coef 256) 256))
          (:let scaling-list next-coef :keep t))))))

;; video_parameter_set_rbsp() ([H265] 7.3.2.1)
(defmediasyntax h265-vps (:spec "[H265] 7.3.2.1" :root t :layer :rbsp)
  (vps-video-parameter-set-id (u 4))
  (vps-base-layer-internal-flag (u 1))
  (vps-base-layer-available-flag (u 1))
  (vps-max-layers-minus1 (u 6))
  (vps-max-sub-layers-minus1 (u 3) :max 6)
  (vps-temporal-id-nesting-flag (u 1))
  (vps-reserved-0xffff-16bits (u 16) :equal #xFFFF)
  (:sub h265-profile-tier-level 1 vps-max-sub-layers-minus1)
  (vps-sub-layer-ordering-info-present-flag (u 1))
  (:repeat (i (+ vps-max-sub-layers-minus1 1) :max 7)
    (:when (or vps-sub-layer-ordering-info-present-flag (= i vps-max-sub-layers-minus1))
      (vps-max-dec-pic-buffering-minus1 (ue) :max 15)
      (vps-max-num-reorder-pics (ue) :max 15)
      (vps-max-latency-increase-plus1 (ue))))
  (vps-max-layer-id (u 6))
  (vps-num-layer-sets-minus1 (ue) :max 1023)
  (:repeat (ls vps-num-layer-sets-minus1 :max 1023)
    (:repeat (lid (+ vps-max-layer-id 1) :max 64)
      (layer-id-included-flag (u 1) :local t)))
  (vps-timing-info-present-flag (u 1))
  (:when vps-timing-info-present-flag
    (vps-num-units-in-tick (u 32))
    (vps-time-scale (u 32))
    (vps-poc-proportional-to-timing-flag (u 1))
    (:when vps-poc-proportional-to-timing-flag
      (vps-num-ticks-poc-diff-one-minus1 (ue)))
    (vps-num-hrd-parameters (ue) :local t)))

;; seq_parameter_set_rbsp() ([H265] 7.3.2.2.1, 7.3.7, E.2.1)
(defmediasyntax h265-sps (:spec "[H265] 7.3.2.2.1" :root t :layer :rbsp)
  (sps-video-parameter-set-id (u 4))
  (sps-max-sub-layers-minus1 (u 3) :max 6)
  (sps-temporal-id-nesting-flag (u 1))
  (:sub h265-profile-tier-level 1 sps-max-sub-layers-minus1)
  (sps-seq-parameter-set-id (ue) :max 15)
  (chroma-format-idc (ue) :max 3)
  (:when (= chroma-format-idc 3)
    (separate-colour-plane-flag (u 1)))
  (pic-width-in-luma-samples (ue) :min 1 :max 16384)
  (pic-height-in-luma-samples (ue) :min 1 :max 16384)
  (conformance-window-flag (u 1))
  (:when conformance-window-flag
    (conf-win-left-offset (ue) :max 8192)
    (conf-win-right-offset (ue) :max 8192)
    (conf-win-top-offset (ue) :max 8192)
    (conf-win-bottom-offset (ue) :max 8192))
  (bit-depth-luma-minus8 (ue) :max 8)
  (bit-depth-chroma-minus8 (ue) :max 8)
  (log2-max-pic-order-cnt-lsb-minus4 (ue) :max 12)
  (sps-sub-layer-ordering-info-present-flag (u 1))
  (:repeat (i (+ sps-max-sub-layers-minus1 1) :max 7)
    (:when (or sps-sub-layer-ordering-info-present-flag (= i sps-max-sub-layers-minus1))
      (sps-max-dec-pic-buffering-minus1 (ue) :max 15)
      (sps-max-num-reorder-pics (ue) :max 15)
      (sps-max-latency-increase-plus1 (ue))))
  (log2-min-luma-coding-block-size-minus3 (ue) :max 3)
  (log2-diff-max-min-luma-coding-block-size (ue) :max 3)
  (log2-min-luma-transform-block-size-minus2 (ue) :max 3)
  (log2-diff-max-min-luma-transform-block-size (ue) :max 3)
  (max-transform-hierarchy-depth-inter (ue) :max 4)
  (max-transform-hierarchy-depth-intra (ue) :max 4)
  (scaling-list-enabled-flag (u 1))
  (:when scaling-list-enabled-flag
    (sps-scaling-list-data-present-flag (u 1))
    (:when sps-scaling-list-data-present-flag
      (:sub h265-scaling-list-data)))
  (amp-enabled-flag (u 1))
  (sample-adaptive-offset-enabled-flag (u 1))
  (pcm-enabled-flag (u 1))
  (:when pcm-enabled-flag
    (pcm-sample-bit-depth-luma-minus1 (u 4))
    (pcm-sample-bit-depth-chroma-minus1 (u 4))
    (log2-min-pcm-luma-coding-block-size-minus3 (ue) :max 3)
    (log2-diff-max-min-pcm-luma-coding-block-size (ue) :max 3)
    (pcm-loop-filter-disabled-flag (u 1)))
  ;; Short-term reference picture sets (7.3.7): in SPS, delta_idx_minus1 is absent (RefRpsIdx = i - 1).
  (num-short-term-ref-pic-sets (ue) :max 64)
  (:let prev-ndp 0)
  (:repeat (i num-short-term-ref-pic-sets :max 64)
    (:when (/= i 0)
      (st-rps-inter-pred (u 1)))
    (:when st-rps-inter-pred
      (st-rps-delta-rps-sign (u 1))
      (st-rps-abs-delta-rps-minus1 (ue) :max 32767)
      (:let next-ndp 0)
      (:repeat (j (+ prev-ndp 1) :max 17)
        (st-rps-used-by-curr (u 1))
        (:let ud 1)
        (:when (not st-rps-used-by-curr)
          (st-rps-use-delta (u 1))
          (:set ud st-rps-use-delta))
        (:when ud
          (:set next-ndp (+ next-ndp 1))))
      (:set prev-ndp next-ndp))
    (:when (not st-rps-inter-pred)
      (st-rps-num-neg (ue) :max 16)
      (st-rps-num-pos (ue) :max 16)
      (:repeat (j st-rps-num-neg :max 16)
        (st-rps-delta-poc-s0-minus1 (ue) :max 32767)
        (st-rps-used-s0 (u 1)))
      (:repeat (j st-rps-num-pos :max 16)
        (st-rps-delta-poc-s1-minus1 (ue) :max 32767)
        (st-rps-used-s1 (u 1)))
      (:set prev-ndp (+ st-rps-num-neg st-rps-num-pos)))
    (:let st-rps-num-delta-pocs prev-ndp :keep t))
  (long-term-ref-pics-present-flag (u 1))
  (:when long-term-ref-pics-present-flag
    (num-long-term-ref-pics-sps (ue) :max 32)
    (:repeat (i num-long-term-ref-pics-sps :max 32)
      (lt-ref-pic-poc-lsb-sps (u (+ log2-max-pic-order-cnt-lsb-minus4 4)))
      (used-by-curr-pic-lt-sps-flag (u 1))))
  (sps-temporal-mvp-enabled-flag (u 1))
  (strong-intra-smoothing-enabled-flag (u 1))
  (vui-parameters-present-flag (u 1))
  (:when vui-parameters-present-flag
    (aspect-ratio-info-present-flag (u 1))
    (:when aspect-ratio-info-present-flag
      (aspect-ratio-idc (u 8))
      (:when (= aspect-ratio-idc 255)
        (sar-width (u 16))
        (sar-height (u 16))))
    (overscan-info-present-flag (u 1))
    (:when overscan-info-present-flag
      (overscan-appropriate-flag (u 1)))
    (video-signal-type-present-flag (u 1))
    (:when video-signal-type-present-flag
      (video-format (u 3) :default 5)
      (video-full-range-flag (u 1))
      (colour-description-present-flag (u 1))
      (:when colour-description-present-flag
        (colour-primaries (u 8) :default 2)
        (transfer-characteristics (u 8) :default 2)
        (matrix-coeffs (u 8) :default 2)))
    (chroma-loc-info-present-flag (u 1))
    (:when chroma-loc-info-present-flag
      (chroma-sample-loc-type-top-field (ue) :max 5)
      (chroma-sample-loc-type-bottom-field (ue) :max 5))
    (neutral-chroma-indication-flag (u 1))
    (field-seq-flag (u 1))
    (frame-field-info-present-flag (u 1))
    (default-display-window-flag (u 1))
    (:when default-display-window-flag
      (def-disp-win-left-offset (ue))
      (def-disp-win-right-offset (ue))
      (def-disp-win-top-offset (ue))
      (def-disp-win-bottom-offset (ue)))
    (vui-timing-info-present-flag (u 1))
    (:when vui-timing-info-present-flag
      (vui-num-units-in-tick (u 32))
      (vui-time-scale (u 32))
      (vui-poc-proportional-to-timing-flag (u 1))
      (:when vui-poc-proportional-to-timing-flag
        (vui-num-ticks-poc-diff-one-minus1 (ue)))
      (vui-hrd-parameters-present-flag (u 1) :local t)))
  ;; Derived cropped dimensions (7.4.3.2.1, Table 6-1)
  (:let sub-width-c (if (or (= chroma-format-idc 1) (= chroma-format-idc 2)) 2 1))
  (:let sub-height-c (if (= chroma-format-idc 1) 2 1))
  (:let crop-x (* sub-width-c conf-win-left-offset) :keep t)
  (:let crop-y (* sub-height-c conf-win-top-offset) :keep t)
  (:let width (- pic-width-in-luma-samples
                 (* sub-width-c (+ conf-win-left-offset conf-win-right-offset))) :keep t)
  (:let height (- pic-height-in-luma-samples
                  (* sub-height-c (+ conf-win-top-offset conf-win-bottom-offset))) :keep t)
  (:check (and (> width 0) (> height 0)))
  (:let min-cb-log2 (+ log2-min-luma-coding-block-size-minus3 3) :keep t)
  (:let ctb-log2 (+ min-cb-log2 log2-diff-max-min-luma-coding-block-size) :keep t)
  (:let ctb-size (ash 1 ctb-log2))
  (:let pic-width-in-ctbs-y (floor (+ pic-width-in-luma-samples (- ctb-size 1)) ctb-size) :keep t)
  (:let pic-height-in-ctbs-y (floor (+ pic-height-in-luma-samples (- ctb-size 1)) ctb-size) :keep t)
  (:let pic-size-in-ctbs-y (* pic-width-in-ctbs-y pic-height-in-ctbs-y) :keep t))

;; pic_parameter_set_rbsp() ([H265] 7.3.2.3.1)
(defmediasyntax h265-pps (:spec "[H265] 7.3.2.3.1" :root t :layer :rbsp)
  (pps-pic-parameter-set-id (ue) :max 63)
  (pps-seq-parameter-set-id (ue) :max 15)
  (dependent-slice-segments-enabled-flag (u 1))
  (output-flag-present-flag (u 1))
  (num-extra-slice-header-bits (u 3))
  (sign-data-hiding-enabled-flag (u 1))
  (cabac-init-present-flag (u 1))
  (num-ref-idx-l0-default-active-minus1 (ue) :max 14)
  (num-ref-idx-l1-default-active-minus1 (ue) :max 14)
  (init-qp-minus26 (se) :min -26 :max 25)
  (constrained-intra-pred-flag (u 1))
  (transform-skip-enabled-flag (u 1))
  (cu-qp-delta-enabled-flag (u 1))
  (:when cu-qp-delta-enabled-flag
    (diff-cu-qp-delta-depth (ue) :max 3))
  (pps-cb-qp-offset (se) :min -12 :max 12)
  (pps-cr-qp-offset (se) :min -12 :max 12)
  (pps-slice-chroma-qp-offsets-present-flag (u 1))
  (weighted-pred-flag (u 1))
  (weighted-bipred-flag (u 1))
  (transquant-bypass-enabled-flag (u 1))
  (tiles-enabled-flag (u 1))
  (entropy-coding-sync-enabled-flag (u 1))
  (:when tiles-enabled-flag
    (num-tile-columns-minus1 (ue) :max 19)
    (num-tile-rows-minus1 (ue) :max 21)
    (uniform-spacing-flag (u 1))
    (:when (not uniform-spacing-flag)
      (:repeat (i num-tile-columns-minus1 :max 19)
        (column-width-minus1 (ue)))
      (:repeat (i num-tile-rows-minus1 :max 21)
        (row-height-minus1 (ue))))
    (loop-filter-across-tiles-enabled-flag (u 1)))
  (pps-loop-filter-across-slices-enabled-flag (u 1))
  (deblocking-filter-control-present-flag (u 1))
  (:when deblocking-filter-control-present-flag
    (deblocking-filter-override-enabled-flag (u 1))
    (pps-deblocking-filter-disabled-flag (u 1))
    (:when (not pps-deblocking-filter-disabled-flag)
      (pps-beta-offset-div2 (se) :min -6 :max 6)
      (pps-tc-offset-div2 (se) :min -6 :max 6)))
  (pps-scaling-list-data-present-flag (u 1))
  (:when pps-scaling-list-data-present-flag
    (:sub h265-scaling-list-data))
  (lists-modification-present-flag (u 1))
  (log2-parallel-merge-level-minus2 (ue) :max 4)
  (slice-segment-header-extension-present-flag (u 1))
  (pps-extension-present-flag (u 1)))

;; slice_segment_header() ([H265] 7.3.6.1): parsed through short-term/long-term RPS and temporal MVP.
(defmediasyntax h265-slice-header
    (:spec "[H265] 7.3.6.1" :root t :layer :rbsp
     :params (nal-unit-type dependent-slice-segments-enabled-flag output-flag-present-flag
              num-extra-slice-header-bits pic-size-in-ctbs-y log2-max-poc-lsb
              num-short-term-ref-pic-sets long-term-ref-pics-present-flag num-long-term-ref-pics-sps
              sps-temporal-mvp-enabled-flag st-rps-ref-num-delta-pocs))
  (first-slice-segment-in-pic-flag (u 1))
  (:when (and (>= nal-unit-type 16) (<= nal-unit-type 23))
    (no-output-of-prior-pics-flag (u 1)))
  (slice-pic-parameter-set-id (ue) :max 63)
  (:when (not first-slice-segment-in-pic-flag)
    (:when dependent-slice-segments-enabled-flag
      (dependent-slice-segment-flag (u 1)))
    (:when (> pic-size-in-ctbs-y 1)
      (slice-segment-address (u (:ceil-log2 pic-size-in-ctbs-y)))))
  (:when (not dependent-slice-segment-flag)
    (:repeat (i num-extra-slice-header-bits :max 7)
      (slice-reserved-flag (u 1) :local t))
    (slice-type (ue) :max 2)
    (:when output-flag-present-flag
      (pic-output-flag (u 1) :default 1))
    (:when (and (/= nal-unit-type 19) (/= nal-unit-type 20))
      (slice-pic-order-cnt-lsb (u log2-max-poc-lsb))
      (short-term-ref-pic-set-sps-flag (u 1))
      (:let st-rps-bit-start (:bit-pos) :keep t)
      (:when (not short-term-ref-pic-set-sps-flag)
        (:when (/= num-short-term-ref-pic-sets 0)
          (st-rps-inter-pred (u 1)))
        (:when st-rps-inter-pred
          (st-rps-delta-idx-minus1 (ue) :max 63)
          (st-rps-delta-rps-sign (u 1))
          (st-rps-abs-delta-rps-minus1 (ue) :max 32767)
          (:repeat (j (+ st-rps-ref-num-delta-pocs 1) :max 17)
            (st-rps-used-by-curr (u 1))
            (:when (not st-rps-used-by-curr)
              (st-rps-use-delta (u 1)))))
        (:when (not st-rps-inter-pred)
          (st-rps-num-neg (ue) :max 16)
          (st-rps-num-pos (ue) :max 16)
          (:repeat (j st-rps-num-neg :max 16)
            (st-rps-delta-poc-s0-minus1 (ue) :max 32767)
            (st-rps-used-s0 (u 1)))
          (:repeat (j st-rps-num-pos :max 16)
            (st-rps-delta-poc-s1-minus1 (ue) :max 32767)
            (st-rps-used-s1 (u 1)))))
      (:let st-rps-bit-end (:bit-pos) :keep t)
      (:when (and short-term-ref-pic-set-sps-flag (> num-short-term-ref-pic-sets 1))
        (short-term-ref-pic-set-idx (u (:ceil-log2 num-short-term-ref-pic-sets))))
      (:when long-term-ref-pics-present-flag
        (:when (> num-long-term-ref-pics-sps 0)
          (num-long-term-sps (ue) :max 16))
        (num-long-term-pics (ue) :max 16)
        (:repeat (i (+ num-long-term-sps num-long-term-pics) :max 16)
          (:when (< i num-long-term-sps)
            (:when (> num-long-term-ref-pics-sps 1)
              (lt-idx-sps (u (:ceil-log2 num-long-term-ref-pics-sps)))))
          (:when (>= i num-long-term-sps)
            (poc-lsb-lt (u log2-max-poc-lsb))
            (used-by-curr-pic-lt-flag (u 1)))
          (delta-poc-msb-present-flag (u 1))
          (:when delta-poc-msb-present-flag
            (delta-poc-msb-cycle-lt (ue)))))
      (:when sps-temporal-mvp-enabled-flag
        (slice-temporal-mvp-enabled-flag (u 1))))))
