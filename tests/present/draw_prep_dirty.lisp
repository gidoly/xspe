;;;; draw_prep_dirty.lisp - Unit tests for shared Maxwell draw-prep dirty-bit fast paths,
;;;; rtcache-dirty-set-gen, gfx-sync-draw-inputs dirty gating, and gfx-copy-draw-state-dirty.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defun dpd-check (label cond)
  (unless cond
    (error "FAIL draw_prep_dirty: ~A" label)))

(defun run-draw-prep-dirty-tests ()
  ;; 1. mx-3d-dirty-lut: CB selector A/B/C and bind-group-constant-buffer 0..4 must be 0
  ;;    (mx-cb-bind sets #x40 and *mx-cb-stage-dirty* only when address/size actually changes).
  (mx-3d-dirty-lut-init)
  (dpd-check "selector-a lut == 0" (= (mx-3d-method-dirty-bits (mxr :3d set-constant-buffer-selector-a)) 0))
  (dpd-check "selector-b lut == 0" (= (mx-3d-method-dirty-bits (mxr :3d set-constant-buffer-selector-b)) 0))
  (dpd-check "selector-c lut == 0" (= (mx-3d-method-dirty-bits (mxr :3d set-constant-buffer-selector-c)) 0))
  (dotimes (s 5)
    (dpd-check "bind-group-cb lut == 0"
               (= (mx-3d-method-dirty-bits (mxr :3d bind-group-constant-buffer s)) 0)))

  ;; 2. mx-cb-bind + mx-derive-constants-dirty: sparse per-stage dirty tracking & redundant bind no-op
  (let ((ch 0)
        (g (core:make-gfx)))
    (mx-cb-reset ch)
    (mx-derive-constants-dirty ch g t)
    (setf (aref *mx-3d-dirty* ch) 0)
    (dotimes (s 5)
      (dpd-check "full derive clears stage dirty" (= (aref *mx-cb-stage-dirty* (+ (* ch 5) s)) 0)))
    ;; Write selector A/B/C alone -> must NOT set #x40 in *mx-3d-dirty*
    (mx-3d-method ch (mxr :3d set-constant-buffer-selector-a) #x100 0)
    (mx-3d-method ch (mxr :3d set-constant-buffer-selector-b) 0 0)
    (mx-3d-method ch (mxr :3d set-constant-buffer-selector-c) #x500000 0)
    (dpd-check "selector writes do not dirty #x40" (= (logand (aref *mx-3d-dirty* ch) #x40) 0))
    ;; Bind VS (stage 0) slot 3 -> sets #x40 and bit 3 of stage 0
    (let ((gen0 *mx-cb-bind-gen*))
      (mx-3d-method ch (mxr :3d bind-group-constant-buffer 0) (logior 1 (ash 3 4)) 0)
      (dpd-check "cb bind sets #x40" (/= (logand (aref *mx-3d-dirty* ch) #x40) 0))
      (dpd-check "cb bind sets stage 0 bit 3" (= (aref *mx-cb-stage-dirty* (+ (* ch 5) 0)) (ash 1 3)))
      (dpd-check "cb bind bumps gen" (/= *mx-cb-bind-gen* gen0))
      ;; Sparse derive updates only slot 3 and clears stage mask
      (mx-derive-constants-dirty ch g nil)
      (dpd-check "sparse derive wrote slot 3 addr" (= (core:gfx-ref g constant-buffer 3 address) #x500000))
      (dpd-check "sparse derive wrote slot 3 size" (= (core:gfx-ref g constant-buffer 3 size) #x100))
      (dpd-check "sparse derive cleared stage 0 mask" (= (aref *mx-cb-stage-dirty* (+ (* ch 5) 0)) 0))
      ;; Re-binding exact same address/size is a no-op (no #x40 dirty, no gen bump)
      (setf (aref *mx-3d-dirty* ch) 0)
      (let ((gen1 *mx-cb-bind-gen*))
        (mx-3d-method ch (mxr :3d bind-group-constant-buffer 0) (logior 1 (ash 3 4)) 0)
        (dpd-check "redundant cb bind does not set #x40" (= (logand (aref *mx-3d-dirty* ch) #x40) 0))
        (dpd-check "redundant cb bind does not bump gen" (= *mx-cb-bind-gen* gen1)))))

  ;; 3. rtcache-dirty-set-gen: bumps on new dirty slot, dirty span change, and reset; steady on re-dirty
  (core:rtcache-reset)
  (let ((g0 (core:rtcache-dirty-set-gen)))
    (dpd-check "reset sets non-zero dirty-set-gen" (/= g0 0))
    (core:rtcache-record 0 1 1 #x100000 64 64 1 1 0 256 0 #x4000 0)
    (dpd-check "clean record does not bump dirty-set-gen" (= (core:rtcache-dirty-set-gen) g0))
    (core:rtcache-mark-dirty 1)
    (let ((g1 (core:rtcache-dirty-set-gen)))
      (dpd-check "first dirty bumps dirty-set-gen" (/= g1 g0))
      (core:rtcache-mark-dirty 1)
      (dpd-check "re-dirty same slot does not bump dirty-set-gen" (= (core:rtcache-dirty-set-gen) g1))
      ;; Updating span-bytes on an already-dirty slot bumps dirty-set-gen
      (core:rtcache-record 0 1 0 #x100000 64 128 1 1 0 256 0 #x8000 0)
      (let ((g2 (core:rtcache-dirty-set-gen)))
        (dpd-check "dirty span change bumps dirty-set-gen" (/= g2 g1))
        (core:rtcache-reset)
        (dpd-check "reset bumps dirty-set-gen" (/= (core:rtcache-dirty-set-gen) g2)))))

  ;; 4. gfx-sync-draw-inputs: 0 scans when clean, scans VB/IB/CB only when dirty or rt-gen changed
  (let ((g (core:make-gfx))
        (scans 0))
    (flet ((rec (addr sz)
             (declare (ignore addr sz))
             (setq scans (+ scans 1))
             nil))
      (setf (core:gfx-ref g vertex-buffer 0 address) #x100000
            (core:gfx-ref g vertex-buffer 0 size) 256
            (core:gfx-ref g draw kind) (core:gfx-code draw-kind indexed)
            (core:gfx-ref g draw count) 6
            (core:gfx-ref g index address) #x200000
            (core:gfx-ref g index size) 64
            (core:gfx-ref g constant-buffer 0 address) #x300000
            (core:gfx-ref g constant-buffer 0 size) 256)
      ;; Steady state: vb-dirty=nil, cb-dirty=nil, rt-dirty=nil -> 0 scans
      (core:gfx-sync-draw-inputs g #x100000000 t rec nil nil nil)
      (dpd-check "steady-state gfx-sync-draw-inputs does 0 scans" (= scans 0))
      ;; VB dirty only -> scans VB + IB (2), skips CB
      (core:gfx-sync-draw-inputs g #x100000000 t rec t nil nil)
      (dpd-check "vb-dirty scans VB+IB only" (= scans 2))
      ;; CB dirty only -> scans CB (1), skips VB + IB
      (setq scans 0)
      (core:gfx-sync-draw-inputs g #x100000000 t rec nil t nil)
      (dpd-check "cb-dirty scans CB only" (= scans 1))
      ;; RT dirty gen changed -> scans VB + IB + CB (3)
      (setq scans 0)
      (core:gfx-sync-draw-inputs g #x100000000 t rec nil nil t)
      (dpd-check "rt-dirty scans VB+IB+CB" (= scans 3))
      ;; Index size = 0 -> scans IB even when vb-dirty=nil and rt-dirty=nil
      (setq scans 0)
      (setf (core:gfx-ref g index size) 0)
      (core:gfx-sync-draw-inputs g #x100000000 t rec nil nil nil)
      (dpd-check "index size=0 still scans IB" (= scans 1))))

  ;; 5. gfx-copy-draw-state-dirty: parity on #xFFFF, selective copy, and 512 SO-slot skip when SO disabled
  (let ((src (core:make-gfx))
        (dst (core:make-gfx)))
    (setf (core:gfx-ref src draw count) 12
          (core:gfx-ref src primitive topology) 3
          (core:gfx-ref src color-target 0 format) 7
          (core:gfx-ref src viewport 0 width) 640.0
          (core:gfx-ref src constant-buffer 5 address) #x900000
          (core:gfx-ref src stream-out enable) 0
          (core:gfx-ref src stream-out-slot 7 index) 42
          (core:gfx-ref dst viewport 0 width) 123.0
          (core:gfx-ref dst constant-buffer 5 address) #x111111
          (core:gfx-ref dst stream-out-slot 7 index) 99)
    ;; mask = #x020 with SO disabled -> copies DRAW/PRIMITIVE + stream-out enable, SKIPS 512 stream-out-slots!
    (core:gfx-copy-draw-state-dirty dst src #x020)
    (dpd-check "dirty copy always copies draw count" (= (core:gfx-ref dst draw count) 12))
    (dpd-check "dirty copy #x020 skips clean viewport" (= (core:gfx-ref dst viewport 0 width) 123.0))
    (dpd-check "dirty copy #x020 skips clean cb" (= (core:gfx-ref dst constant-buffer 5 address) #x111111))
    (dpd-check "dirty copy #x020 skips SO slots when SO off" (= (core:gfx-ref dst stream-out-slot 7 index) 99))
    ;; Enable SO -> mask = #x020 copies SO slots
    (setf (core:gfx-ref src stream-out enable) 1)
    (core:gfx-copy-draw-state-dirty dst src #x020)
    (dpd-check "dirty copy #x020 copies SO slots when SO on" (= (core:gfx-ref dst stream-out-slot 7 index) 42))
    ;; Full mask #xFFFF copies everything
    (core:gfx-copy-draw-state-dirty dst src #xFFFF)
    (dpd-check "full dirty copy copies viewport" (= (core:gfx-ref dst viewport 0 width) 640.0))
    (dpd-check "full dirty copy copies cb" (= (core:gfx-ref dst constant-buffer 5 address) #x900000))
    ;; Bit #x100 propagates vertex-stamp vfmt-gen (while mask=0 skips it)
    (setf (core:gfx-ref src vertex-stamp vfmt-gen) 77
          (core:gfx-ref dst vertex-stamp vfmt-gen) 11)
    (core:gfx-copy-draw-state-dirty dst src 0)
    (dpd-check "mask=0 skips clean vertex-stamp vfmt-gen" (= (core:gfx-ref dst vertex-stamp vfmt-gen) 11))
    (core:gfx-copy-draw-state-dirty dst src #x100)
    (dpd-check "mask #x100 propagates vertex-stamp vfmt-gen" (= (core:gfx-ref dst vertex-stamp vfmt-gen) 77))
    ;; 6. IMMEDIATE vertices copied on same-channel mask=0 when count /= 0, and cleared when src returns to 0
    (setf (core:gfx-ref src immediate count) 2
          (core:gfx-ref src immediate 0 x) 1234
          (core:gfx-ref src immediate 0 color) #xAABBCCDD
          (core:gfx-ref dst immediate count) 0
          (core:gfx-ref dst immediate 0 x) 0
          (core:gfx-ref dst immediate 0 color) 0)
    (core:gfx-copy-draw-state-dirty dst src 0)
    (dpd-check "mask=0 copies non-zero immediate count" (= (core:gfx-ref dst immediate count) 2))
    (dpd-check "mask=0 copies immediate vertex x" (= (core:gfx-ref dst immediate 0 x) 1234))
    (dpd-check "mask=0 copies immediate vertex color" (= (core:gfx-ref dst immediate 0 color) #xAABBCCDD))
    (setf (core:gfx-ref src immediate count) 0)
    (core:gfx-copy-draw-state-dirty dst src 0)
    (dpd-check "mask=0 clears stale dst immediate count" (= (core:gfx-ref dst immediate count) 0)))

  ;; 7. Two-channel switch bumps *mx-vb-bind-gen* and *mx-cb-bind-gen* and triggers gfx-sync-draw-inputs scan
  (progn
    (mx-3d-reset 0)
    (mx-3d-reset 1)
    (mx-3d-derive 0 3)
    (let ((vb0 *mx-vb-bind-gen*)
          (cb0 *mx-cb-bind-gen*)
          (scans 0))
      (flet ((rec (addr sz)
               (declare (ignore addr sz))
               (setq scans (+ scans 1))
               nil))
        ;; Switch ch 0 -> ch 1 via mx-3d-derive-dirty: must bump VB/CB gens and set copy-dirty #xFFFF
        (setq *mx-3d-copy-dirty* 0)
        (mx-3d-derive-dirty 1 3)
        (dpd-check "channel switch bumps vb-bind-gen" (/= *mx-vb-bind-gen* vb0))
        (dpd-check "channel switch bumps cb-bind-gen" (/= *mx-cb-bind-gen* cb0))
        (dpd-check "channel switch sets copy-dirty #xFFFF" (= *mx-3d-copy-dirty* #xFFFF))
        ;; Simulate draw input sync seeing the bumped gens on channel 1
        (setf (core:gfx-ref *mx-gfx* vertex-buffer 0 address) #x400000
              (core:gfx-ref *mx-gfx* vertex-buffer 0 size) 256
              (core:gfx-ref *mx-gfx* constant-buffer 0 address) #x410000
              (core:gfx-ref *mx-gfx* constant-buffer 0 size) 256)
        (core:gfx-sync-draw-inputs *mx-gfx* #x100000000 t rec
                                   (/= *mx-vb-bind-gen* vb0) (/= *mx-cb-bind-gen* cb0) nil)
        (dpd-check "channel switch triggers VB+CB sync scans" (= scans 2)))))

  (format t "PASS: draw_prep_dirty~%"))

(run-draw-prep-dirty-tests)
