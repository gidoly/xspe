;;;; vk_desc_dedup.lisp - GPU-free test (present_vk_desc_dedup): verify PRESENT-VKCACHE-BIND
;;;; deduplicates identical (cb, mask, views, samplers, layouts) binds and re-emits whenever
;;;; cb, mask, any bound view/sampler/layout, or PRESENT-VKCACHE-INVALIDATE-BINDS changes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *vdd-fail* 0)
(defparameter *vdd-writes-calls* 0)
(defparameter *vdd-emit-calls* 0)
(defparameter *vdd-next-writes* 1234)
(defparameter *vdd-last-cb* 0)
(defparameter *vdd-last-count* 0)

(defun vdd-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *vdd-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(setf (symbol-function 'vk-texture-writes)
      (lambda (a mask views samplers layouts color-view)
        (declare (ignore a mask views samplers layouts color-view))
        (incf *vdd-writes-calls*)
        *vdd-next-writes*))

(setf (symbol-function 'vk-emit-descriptors)
      (lambda (a cb layout dev pool set-layout count writes)
        (declare (ignore a layout dev pool set-layout writes))
        (incf *vdd-emit-calls*)
        (setq *vdd-last-cb* cb
              *vdd-last-count* count)
        1))

(setf (symbol-function 'host-vkp-texture-pool) (lambda () 10))
(setf (symbol-function 'host-vkp-texture-set-layout) (lambda () 20))
(setf (symbol-function 'vka-reset) (lambda (a) (declare (ignore a)) nil))

(defun vdd-reset-counters ()
  (setq *vdd-writes-calls* 0
        *vdd-emit-calls* 0
        *vdd-next-writes* 1234
        *vdd-last-cb* 0
        *vdd-last-count* 0))

(defun vdd-main ()
  (let ((p (make-present))
        (c *present-vkcache*))
    (present-vkcache-invalidate-binds)
    (vdd-reset-counters)
    (setf (pr-cb p) #x1001)
    (present-vkcache-set-unit 0 #xA001 #xB001 5)
    (present-vkcache-set-unit 2 #xA002 #xB002 5)

    ;; 1. Empty mask returns 1 without emitting.
    (vdd-check "empty mask returns 1" (present-vkcache-bind p 0) 1)
    (vdd-check "empty mask emits 0" *vdd-emit-calls* 0)

    ;; 2. First bind with mask #b101 emits.
    (vdd-check "first bind returns 1" (present-vkcache-bind p #b101) 1)
    (vdd-check "first bind writes calls" *vdd-writes-calls* 1)
    (vdd-check "first bind emit calls" *vdd-emit-calls* 1)
    (vdd-check "first bind cb" *vdd-last-cb* #x1001)
    (vdd-check "first bind count" *vdd-last-count* 2)

    ;; 3. Identical bind is skipped completely (no vk-texture-writes, no vk-emit-descriptors).
    (vdd-check "dup bind returns 1" (present-vkcache-bind p #b101) 1)
    (vdd-check "dup bind writes calls unchanged" *vdd-writes-calls* 1)
    (vdd-check "dup bind emit calls unchanged" *vdd-emit-calls* 1)

    ;; 4. Changing an unbound unit does NOT force re-emit.
    (present-vkcache-set-unit 1 #xDEAD #xBEEF 5)
    (vdd-check "unbound unit change skipped" (present-vkcache-bind p #b101) 1)
    (vdd-check "unbound unit change emit calls" *vdd-emit-calls* 1)

    ;; 5. Exact mask match required: subset mask #b001 re-emits.
    (vdd-check "subset mask returns 1" (present-vkcache-bind p #b001) 1)
    (vdd-check "subset mask emit calls" *vdd-emit-calls* 2)
    (vdd-check "subset mask count" *vdd-last-count* 1)

    ;; 6. Re-emitting identical subset mask skips.
    (vdd-check "dup subset skipped" (present-vkcache-bind p #b001) 1)
    (vdd-check "dup subset emit calls" *vdd-emit-calls* 2)

    ;; 7. Changing view re-emits.
    (present-vkcache-set-unit 0 #xA009 #xB001 5)
    (vdd-check "view change emits" (present-vkcache-bind p #b001) 1)
    (vdd-check "view change emit calls" *vdd-emit-calls* 3)

    ;; 8. Changing sampler re-emits.
    (present-vkcache-set-unit 0 #xA009 #xB009 5)
    (vdd-check "sampler change emits" (present-vkcache-bind p #b001) 1)
    (vdd-check "sampler change emit calls" *vdd-emit-calls* 4)

    ;; 9. Changing layout re-emits.
    (present-vkcache-set-unit 0 #xA009 #xB009 6)
    (vdd-check "layout change emits" (present-vkcache-bind p #b001) 1)
    (vdd-check "layout change emit calls" *vdd-emit-calls* 5)

    ;; 10. Changing cb re-emits.
    (setf (pr-cb p) #x1002)
    (vdd-check "cb change emits" (present-vkcache-bind p #b001) 1)
    (vdd-check "cb change emit calls" *vdd-emit-calls* 6)
    (vdd-check "cb change last cb" *vdd-last-cb* #x1002)

    ;; 11. Explicit invalidate forces re-emit on identical state.
    (present-vkcache-invalidate-binds)
    (vdd-check "invalidate emits" (present-vkcache-bind p #b001) 1)
    (vdd-check "invalidate emit calls" *vdd-emit-calls* 7)

    ;; 12. present-cb-invalidate also forces re-emit.
    (present-cb-invalidate p)
    (vdd-check "cb-invalidate emits" (present-vkcache-bind p #b001) 1)
    (vdd-check "cb-invalidate emit calls" *vdd-emit-calls* 8)

    ;; 13. Overflow (writes == 0) returns 0 and does NOT poison bound cache.
    (present-vkcache-invalidate-binds)
    (setq *vdd-next-writes* 0)
    (vdd-check "overflow returns 0" (present-vkcache-bind p #b001) 0)
    (vdd-check "overflow did not update bound-mask" (vkc-bound-mask c) 0)
    (vdd-check "overflow did not emit" *vdd-emit-calls* 8)
    (setq *vdd-next-writes* 1234)
    (vdd-check "retry after overflow emits" (present-vkcache-bind p #b001) 1)
    (vdd-check "retry after overflow emit calls" *vdd-emit-calls* 9)

    (vdd-check "total failures" *vdd-fail* 0)
    (when (/= *vdd-fail* 0)
      (error "present_vk_desc_dedup: ~D checks failed" *vdd-fail*)))
  nil)

(vdd-main)
