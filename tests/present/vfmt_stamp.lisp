;;;; vfmt_stamp.lisp - GPU-free test (present_vfmt_stamp): verify shared core:gfx (vfmt-gen, vb-gen)
;;;; validity stamp hit + every invalidation path (vertex format, binding/stride/offset, divisor,
;;;; VB address/size/offset/buffer, explicit invalidate), plus progs-unit-mask and aliased-only
;;;; present-tmemo-invalidate-if-aliased.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *vs-fail* 0)

(defun vs-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *vs-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(let ((g (make-gfx))
      (p (make-present)))
  ;; 1. Initial stamp values and no-op write stability
  (let ((fg0 (gfx-ref g vertex-stamp vfmt-gen))
        (bg0 (gfx-ref g vertex-stamp vb-gen)))
    (vs-check "init-vfmt-gen" fg0 0)
    (vs-check "init-vb-gen" bg0 1)
    ;; Writing same value must NOT bump gen
    (setf (gfx-ref g vertex-attribute 0 enable) 0)
    (setf (gfx-ref g vertex-buffer 0 address) 0)
    (vs-check "noop-attr-no-bump" (gfx-ref g vertex-stamp vfmt-gen) fg0)
    (vs-check "noop-vb-no-bump" (gfx-ref g vertex-stamp vb-gen) bg0)

    ;; 2. Vertex format / attribute changes bump vfmt-gen only
    (setf (gfx-ref g vertex-attribute 0 enable) 1)
    (let ((fg1 (gfx-ref g vertex-stamp vfmt-gen)))
      (vs-check "attr-enable-bumps-vfmt" (> fg1 fg0) t)
      (vs-check "attr-enable-keeps-vb" (gfx-ref g vertex-stamp vb-gen) bg0)
      (setf (gfx-ref g vertex-attribute 0 format) #x1F201)
      (let ((fg2 (gfx-ref g vertex-stamp vfmt-gen)))
        (vs-check "attr-format-bumps-vfmt" (> fg2 fg1) t)
        (setf (gfx-ref g vertex-attribute 0 offset) 12)
        (let ((fg3 (gfx-ref g vertex-stamp vfmt-gen)))
          (vs-check "attr-offset-bumps-vfmt" (> fg3 fg2) t)
          (setf (gfx-ref g vertex-attribute 0 binding) 1)
          (let ((fg4 (gfx-ref g vertex-stamp vfmt-gen)))
            (vs-check "attr-binding-bumps-vfmt" (> fg4 fg3) t)
            (setf (gfx-ref g vertex-attribute 0 binding) 0)
            ;; 3. Binding count / stride / input-rate / divisor changes bump vfmt-gen
            (let ((fg5 (gfx-ref g vertex-stamp vfmt-gen)))
              (setf (gfx-ref g vertex-binding count) 1)
              (let ((fg6 (gfx-ref g vertex-stamp vfmt-gen)))
                (vs-check "binding-count-bumps-vfmt" (> fg6 fg5) t)
                (setf (gfx-ref g vertex-binding 0 stride) 16)
                (let ((fg7 (gfx-ref g vertex-stamp vfmt-gen)))
                  (vs-check "binding-stride-bumps-vfmt" (> fg7 fg6) t)
                  (setf (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate instance))
                  (let ((fg8 (gfx-ref g vertex-stamp vfmt-gen)))
                    (vs-check "binding-rate-bumps-vfmt" (> fg8 fg7) t)
                    (setf (gfx-ref g vertex-binding 0 divisor) 2)
                    (let ((fg9 (gfx-ref g vertex-stamp vfmt-gen)))
                      (vs-check "binding-divisor-bumps-vfmt" (> fg9 fg8) t)
                      (vs-check "vfmt-edits-keep-vb" (gfx-ref g vertex-stamp vb-gen) bg0)))))))))))

  ;; 4. VB address / size / offset / buffer changes bump vb-gen only
  (let ((fg-before (gfx-ref g vertex-stamp vfmt-gen))
        (bg-before (gfx-ref g vertex-stamp vb-gen)))
    (setf (gfx-ref g vertex-buffer 0 address) #x10000)
    (let ((bg1 (gfx-ref g vertex-stamp vb-gen)))
      (vs-check "vb-addr-bumps-vb" (> bg1 bg-before) t)
      (vs-check "vb-addr-keeps-vfmt" (gfx-ref g vertex-stamp vfmt-gen) fg-before)
      (setf (gfx-ref g vertex-buffer 0 size) 256)
      (let ((bg2 (gfx-ref g vertex-stamp vb-gen)))
        (vs-check "vb-size-bumps-vb" (> bg2 bg1) t)
        (setf (gfx-ref g vertex-buffer 0 offset) 32)
        (let ((bg3 (gfx-ref g vertex-stamp vb-gen)))
          (vs-check "vb-offset-bumps-vb" (> bg3 bg2) t)
          (setf (gfx-ref g vertex-buffer 0 buffer) #xBEEF)
          (let ((bg4 (gfx-ref g vertex-stamp vb-gen)))
            (vs-check "vb-buf-bumps-vb" (> bg4 bg3) t)
            (vs-check "vb-edits-keep-vfmt" (gfx-ref g vertex-stamp vfmt-gen) fg-before))))))

  ;; 5. Stamp caching in present-draw-check-verts + room bounds + invalidation
  (setf (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex)
        (gfx-ref g vertex-binding 0 divisor) 1
        (gfx-ref g vertex-attribute 0 offset) 0
        (gfx-ref g vertex-attribute 0 format) #x1F201
        (gfx-ref g draw count) 4
        (gfx-ref g draw first) 0
        (gfx-ref g draw first-instance) 0
        (aref (pr-vb-staged p) 0) 160)
  (vs-check "validate-verts-ok" (present-draw-validate-verts g) 0)
  ;; Simulate vfmt-ok stamp after validate/divisors/repack/offsets passed
  (setf (gfx-ref g vertex-stamp valid-vfmt-gen) (gfx-ref g vertex-stamp vfmt-gen)
        (gfx-ref g vertex-stamp vfmt-ok) 1
        (gfx-ref g vertex-stamp vb-mask) 1)
  (vs-check "expand-divisors-none" (present-draw-expand-divisors p g) 0)
  (vs-check "check-verts-pass" (present-draw-check-verts p g 0 0) 0)
  (vs-check "check-verts-stamped-vb" (= (gfx-ref g vertex-stamp valid-vb-gen) (gfx-ref g vertex-stamp vb-gen)) t)
  (vs-check "check-verts-ok-flag" (gfx-ref g vertex-stamp check-ok) 1)
  ;; vsize=160, offset=0, abytes=16 (test-pdraw-vtx-f32x4), stride=16 -> floor((160-16)/16) = 9
  (vs-check "check-verts-min-vroom" (gfx-ref g vertex-stamp min-vert-room) 9)

  ;; 5b. present-stage-vertices across two identical draws preserves vb-gen (no spurious 0 write)
  (setf (aref *gfx-so-va* 0) #x10000
        (aref *gfx-so-size* 0) 256
        (aref *gfx-so-hi* 0) 256
        (aref *gfx-so-host-buf* 0) #xBEEF
        (aref *gfx-so-stride* 0) 16
        (aref *gfx-so-valid* 0) 1
        (aref *gfx-so-dirty* 0) 1
        (gfx-ref g vertex-buffer 0 address) #x10000
        (gfx-ref g vertex-buffer 0 size) 256)
  (present-stage-vertices p g 1)
  (let ((bg-after-first (gfx-ref g vertex-stamp vb-gen)))
    (present-stage-vertices p g 1)
    (vs-check "stage-verts-stable-vb-gen" (= (gfx-ref g vertex-stamp vb-gen) bg-after-first) t))
  (setf (aref *gfx-so-valid* 0) 0 (aref *gfx-so-dirty* 0) 0)

  ;; Explicit invalidation clears both stamps
  (gfx-vfmt-invalidate g)
  (vs-check "invalidate-clears-vfmt-ok" (gfx-ref g vertex-stamp vfmt-ok) 0)
  (vs-check "invalidate-clears-check-ok" (gfx-ref g vertex-stamp check-ok) 0)
  (vs-check "invalidate-mismatches-vfmt" (/= (gfx-ref g vertex-stamp valid-vfmt-gen) (gfx-ref g vertex-stamp vfmt-gen)) t)
  (vs-check "invalidate-mismatches-vb" (/= (gfx-ref g vertex-stamp valid-vb-gen) (gfx-ref g vertex-stamp vb-gen)) t))

;; 6. progs-unit-mask + bitscan + adopt-hash
(progs-reset)
(let ((idx (progs-store #x1000 0 5 0 #x1111 #x1000 64 #x2222 0 0)))
  (vs-check "progs-unit-mask-init" (progs-unit-mask idx) 0)
  (progs-set-unit idx 0 #x10)
  (progs-set-unit idx 1 #x11)
  (progs-set-unit idx 2 #x12)
  (progs-set-unit idx 17 #x21)
  (progs-set-unit idx 31 #x3F)
  (vs-check "progs-unit-mask-set" (progs-unit-mask idx) (logior (ash 1 0) (ash 1 1) (ash 1 2) (ash 1 17) (ash 1 31)))
  ;; Compute sampled mask with surf-used=#b11, tex-lo=#b01 -> skips unit 1 only
  (let* ((surf-used #b11)
         (tex-lo #b01)
         (um (logand (progs-unit-mask idx) (lognot (logand surf-used (lognot tex-lo)))))
         (visited nil))
    (loop while (/= um 0) do
      (let* ((lsb (logand um (wrap 32 (- 0 um))))
             (u (- (integer-length lsb) 1)))
        (setq um (logand um (- um 1)))
        (push u visited)))
    (vs-check "progs-unit-bitscan" (nreverse visited) '(0 2 17 31)))
  ;; Clearing unit 17 updates mask
  (progs-set-unit idx 17 #xFFFFFFFF)
  (vs-check "progs-unit-mask-clear" (progs-unit-mask idx) (logior (ash 1 0) (ash 1 1) (ash 1 2) (ash 1 31)))
  ;; Adopt preserves unit-mask
  (let ((dst (progs-adopt-hash idx #x2000 0 5 0 #x2000 64)))
    (vs-check "progs-adopt-unit-mask" (progs-unit-mask dst) (progs-unit-mask idx))))

;; 7. Aliased-only present-tmemo-invalidate-if-aliased
(present-tmemo-invalidate)
(vs-check "tmemo-bloom-empty" (present-tmemo-img-aliased-p 42) 0)
(present-tmemo-store #x100 #x200 1 #xAAA #xBBB 42)
(vs-check "tmemo-bloom-hit-42" (present-tmemo-img-aliased-p 42) 1)
(vs-check "tmemo-bloom-miss-7" (present-tmemo-img-aliased-p 7) 0)
(vs-check "tmemo-skip-unaliased-7" (present-tmemo-invalidate-if-aliased 7) 0)
(multiple-value-bind (hit v s img) (present-tmemo-lookup #x100 #x200 1)
  (declare (ignore v s))
  (vs-check "tmemo-still-hit-after-7" (list hit img) '(1 42)))
(vs-check "tmemo-invalidate-aliased-42" (present-tmemo-invalidate-if-aliased 42) 1)
(multiple-value-bind (hit v s img) (present-tmemo-lookup #x100 #x200 1)
  (declare (ignore v s img))
  (vs-check "tmemo-miss-after-42" hit 0))
(vs-check "tmemo-bloom-cleared" (present-tmemo-img-aliased-p 42) 0)
;; RT crop/alias bloom mark: crop image 42 aliasing RT image 99
(present-rt-tmemo-store #x300 #x400 1 #xCCC #xDDD 42)
(present-tmemo-bloom-mark 99)
(vs-check "tmemo-rt-alias-99" (present-tmemo-img-aliased-p 99) 1)
(vs-check "tmemo-invalidate-rt-alias-99" (present-tmemo-invalidate-if-aliased 99) 1)
(multiple-value-bind (hit v s img) (present-rt-tmemo-lookup #x300 #x400 1)
  (declare (ignore v s img))
  (vs-check "tmemo-rt-miss-after-99" hit 0))

;; 8. vertex-stamp is :cache metadata: excluded from draw-plan & baked pipeline, preserved by gfx-copy-draw-state
(vs-check "cache-flag-vfmt-gen" (gff-cache (gfx-find-field 'vertex-stamp 'vfmt-gen)) t)
(vs-check "cache-flag-vb-gen" (gff-cache (gfx-find-field 'vertex-stamp 'vb-gen)) t)
(vs-check "cache-flag-vb-addr" (gff-cache (gfx-find-field 'vertex-buffer 'address)) nil)
(let ((plan-only (isa.vk:vk-state-change-plan '((vertex-stamp vfmt-gen) (vertex-stamp vb-gen))))
      (plan-mix  (isa.vk:vk-state-change-plan '((vertex-buffer offset) (vertex-stamp vb-gen)))))
  (vs-check "plan-stamp-only-cost" (getf plan-only :cost) 0)
  (vs-check "plan-stamp-only-pipe" (getf plan-only :pipeline) nil)
  (vs-check "plan-stamp-only-key" (getf plan-only :shader-key) nil)
  (vs-check "plan-mix-no-switch" (getf plan-mix :pipeline) nil)
  (vs-check "plan-mix-no-key" (getf plan-mix :shader-key) nil))
(let ((src (make-gfx))
      (dst (make-gfx)))
  (setf (gfx-ref src vertex-attribute 0 enable) 1
        (gfx-ref src vertex-buffer 0 address) #x20000)
  (gfx-copy-draw-state dst src)
  (vs-check "copy-draw-state-vfmt-gen" (= (gfx-ref dst vertex-stamp vfmt-gen) (gfx-ref src vertex-stamp vfmt-gen)) t)
  (vs-check "copy-draw-state-vb-gen" (= (gfx-ref dst vertex-stamp vb-gen) (gfx-ref src vertex-stamp vb-gen)) t))

(when (> *vs-fail* 0)
  (error "present_vfmt_stamp: ~D check(s) failed" *vs-fail*))
(format t "PASS present_vfmt_stamp~%")
