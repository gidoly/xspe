;;;; perf_cbuf_stage.lisp - perf-regression benchmark (present_perf_cbuf_stage):
;;;; constant-buffer intra-draw dedup, cross-draw continuation cache, surgical dirty-range
;;;; invalidation, vertex-buffer staging reuse, and Vulkan descriptor bind deduplication.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *pcb-fail* 0)
(defparameter *pcb-put-calls* 0)
(defparameter *pcb-put-bytes* 0)
(defparameter *pcb-desc-writes* 0)
(defparameter *pcb-desc-emits* 0)

(defun pcb-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *pcb-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (incf *pcb-put-calls*)
  (incf *pcb-put-bytes* bytes)
  (if (and (/= address 0) (> bytes 0)) 1 0))

(setf (symbol-function 'vk-texture-writes)
      (lambda (a mask views samplers layouts color-view)
        (declare (ignore a mask views samplers layouts color-view))
        (incf *pcb-desc-writes*)
        1234))
(setf (symbol-function 'vk-emit-descriptors)
      (lambda (a cb layout dev pool set-layout count writes)
        (declare (ignore a cb layout dev pool set-layout count writes))
        (incf *pcb-desc-emits*)
        1))
(setf (symbol-function 'host-vkp-texture-pool) (lambda () 10))
(setf (symbol-function 'host-vkp-texture-set-layout) (lambda () 20))
(setf (symbol-function 'vka-reset) (lambda (a) (declare (ignore a)) nil))

(defun pcb-main ()
  (let ((p *present*)
        (g (make-gfx)))
    (present-open 64 64 0)
    ;; Mock guest memory has no hash hook. Track writes for clean bank reuse.
    (present-wpg-set-tracked 1)
    (present-frame p)
    (present-reset-caches)
    (present-cbuf-invalidate)
    (present-vkcache-invalidate-binds)
    (setq *pcb-put-calls* 0 *pcb-put-bytes* 0 *pcb-desc-writes* 0 *pcb-desc-emits* 0)
    (setf (pbc-hits *present-bufcache*) 0
          (pbc-misses *present-bufcache*) 0
          (pbc-invalidated *present-bufcache*) 0
          (pcb-hits *present-cbufcache*) 0
          (pcb-misses *present-cbufcache*) 0
          (pcb-dedups *present-cbufcache*) 0
          (pcb-invalidated *present-cbufcache*) 0
          (pcb-tcb-hits *present-cbufcache*) 0)

    ;; 1. Constant-buffer staging over 200 draws:
    ;;    VS banks 0,1 (#x500000 256B, #x501000 512B) + FS banks 0,1 sharing the EXACT same two UBOs.
    ;;    Draw 1: intra-draw dedup saves 2/4 copies (only 2 puts = 768B).
    ;;    Draws 2..200: continuation cache hits 199 times with 0 puts and 0 upload bytes.
    (setf (gfx-ref g constant-buffer 0 address) #x500000
          (gfx-ref g constant-buffer 0 size) 256
          (gfx-ref g constant-buffer 1 address) #x501000
          (gfx-ref g constant-buffer 1 size) 512
          (gfx-ref g constant-buffer 72 address) #x500000
          (gfx-ref g constant-buffer 72 size) 256
          (gfx-ref g constant-buffer 73 address) #x501000
          (gfx-ref g constant-buffer 73 size) 512)
    (let ((ok-draws 0) (at0 0) (same-at 0) (up0 0))
      (dotimes (d 200)
        (multiple-value-bind (ok at)
            (present-stage-cbufs p g #x10000000000 #x10000 3 3 0 0 0 0 0 0)
          (when (= ok 1) (incf ok-draws))
          (when (= d 0) (setq at0 at up0 (pr-upload p)))
          (when (= at at0) (incf same-at))))
      (pcb-check "cbuf 200 draws ok" ok-draws 200)
      (pcb-check "cbuf all 200 reuse exact upload offset" same-at 200)
      (pcb-check "cbuf upload cursor unchanged after draw 1" (pr-upload p) up0)
      (pcb-check "cbuf total guest puts (intra-draw dedup + cont cache)" *pcb-put-calls* 2)
      (pcb-check "cbuf total guest bytes copied" *pcb-put-bytes* 768)
      (pcb-check "cbuf intra-draw dedups" (pcb-dedups *present-cbufcache*) 2)
      (pcb-check "cbuf continuation hits" (pcb-hits *present-cbufcache*) 199))

    ;; 2. Surgical dirty-range invalidation: 500 non-overlapping writes cause 0 invalidations,
    ;;    1 overlapping write invalidates cleanly and re-stages once.
    (let ((puts-before *pcb-put-calls*))
      (dotimes (k 500)
        (let ((addr (+ #x900000 (* k #x1000))))
          (present-cbuf-invalidate-range addr 256)
          (present-stage-invalidate-range addr 256)))
      (pcb-check "500 non-overlapping writes: 0 cbuf invalidations" (pcb-invalidated *present-cbufcache*) 0)
      (present-stage-cbufs p g #x10000000000 #x10000 3 3 0 0 0 0 0 0)
      (pcb-check "after 500 non-overlapping writes: 0 re-puts" *pcb-put-calls* puts-before)
      ;; 1 overlapping write to #x500080 (inside bank 0): invalidates continuation + bank 0 TCB entry;
      ;; clean bank 1 (#x501000) stays resident in the frame-persistent TCB so only 1 dirty bank re-stages.
      (present-cbuf-invalidate-range #x500080 64)
      (pcb-check "1 overlapping write: 1 cbuf invalidation" (pcb-invalidated *present-cbufcache*) 1)
      (present-stage-cbufs p g #x10000000000 #x10000 3 3 0 0 0 0 0 0)
      (pcb-check "after overlapping write: re-staged 1 dirty bank" *pcb-put-calls* (+ puts-before 1))
      (pcb-check "after overlapping write: 1 clean bank TCB hit" (pcb-tcb-hits *present-cbufcache*) 1))

    ;; 3. Vertex-buffer staging cache: 4 VBs across 100 draws -> exact 4 puts total (396 hits).
    (setf (gfx-ref g vertex-binding count) 4
          (gfx-ref g vertex-buffer 0 address) #x600000 (gfx-ref g vertex-buffer 0 size) 1024
          (gfx-ref g vertex-buffer 1 address) #x601000 (gfx-ref g vertex-buffer 1 size) 1024
          (gfx-ref g vertex-buffer 2 address) #x602000 (gfx-ref g vertex-buffer 2 size) 1024
          (gfx-ref g vertex-buffer 3 address) #x603000 (gfx-ref g vertex-buffer 3 size) 1024)
    (let ((puts-before *pcb-put-calls*))
      (dotimes (d 100)
        (present-stage-vertices p g))
      (pcb-check "4 VBs x 100 draws: exact 4 puts" (- *pcb-put-calls* puts-before) 4)
      (pcb-check "4 VBs x 100 draws: 396 bufcache hits" (pbc-hits *present-bufcache*) 396))

    ;; 4. Descriptor bind deduplication: 200 identical binds (with unbound unit mutations) -> 1 emit.
    (setf (pr-cb p) #x4001)
    (present-vkcache-set-unit 0 #xA001 #xB001 5)
    (present-vkcache-set-unit 2 #xA002 #xB002 5)
    (dotimes (d 200)
      (present-vkcache-set-unit 1 (+ #xC000 d) #xD000 5)
      (present-vkcache-bind p #b101))
    (pcb-check "200 desc binds with unbound mutation: 1 emit" *pcb-desc-emits* 1)
    (pcb-check "200 desc binds with unbound mutation: 1 writes" *pcb-desc-writes* 1)

    (format t "perf: cbuf_stage cbuf_puts=2/800 vb_puts=4/400 desc_emits=1/200 non_overlap_inv=0/500~%")
    (when (> *pcb-fail* 0)
      (error "perf_cbuf_stage: ~D failure(s)" *pcb-fail*))))

(pcb-main)
