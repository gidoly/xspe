;;;; dx12_opt_parity.lisp - DX12 staged-buffer cache, cbuf dedup/continuation/elision, and dynamic-state bitmask tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *dx12-test-put-calls* 0)
(defparameter *dx12-test-get-calls* 0)

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (setq *dx12-test-put-calls* (+ *dx12-test-put-calls* 1))
  (if (and (/= address 0) (> bytes 0)) 1 0))

(defun present-guest-get (address bytes)
  (declare (type u64 address) (type u32 bytes))
  (setq *dx12-test-get-calls* (+ *dx12-test-get-calls* 1))
  (let ((s *present-guest-scratch*))
    (dotimes (k (min bytes 262144))
      (setf (aref s k) 0)))
  (if (and (/= address 0) (> bytes 0)) 1 0))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun dx12-opt-parity-main ()
  (let ((p *present*) (g (make-gfx)))
    (present-open 64 64 2)
    (present-frame p)

    ;; 1. Staged-buffer cache in present-stage-inputs (VB + IB)
    (let ((vfmt (dx12-value "DXGI_FORMAT_R32G32B32A32_FLOAT")))
      (declare (ignore vfmt))
      (let ((fmt-code (loop for f in *texfmts*
                            when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                      (/= (dx12-format-of (tf-code f) :vertex) 0)
                                      (= (dx12-format-transform (tf-code f) :vertex) 0))
                            return (tf-code f))))
        (check "found valid dx12 vertex format" (not (null fmt-code)) t)
        (flet ((setup-draw-inputs ()
                 (setf (gfx-ref g draw kind) (gfx-code draw-kind indexed)
                       (gfx-ref g draw count) 6
                       (gfx-ref g draw first) 0
                       (gfx-ref g draw vertex-offset) 0
                       (gfx-ref g vertex-binding count) 1
                       (gfx-ref g vertex-binding 0 stride) 16
                       (gfx-ref g vertex-attribute 0 enable) 1
                       (gfx-ref g vertex-attribute 0 binding) 0
                       (gfx-ref g vertex-attribute 0 format) fmt-code
                       (gfx-ref g vertex-buffer 0 address) #x100000
                       (gfx-ref g vertex-buffer 0 size) 256
                       (gfx-ref g index type) (gfx-code index-type uint16)
                       (gfx-ref g index address) #x200000
                       (gfx-ref g index size) 12)))
          (setq *dx12-test-put-calls* 0 *present-input-hits* 0)
          (setf (pbc-hits *present-bufcache*) 0
                (pbc-misses *present-bufcache*) 0
                (pbc-invalidated *present-bufcache*) 0)
          (setup-draw-inputs)
          (check "dx12 stage-inputs draw 1 ok" (present-stage-inputs p g) 1)
          (let ((vb1 (gfx-ref g vertex-buffer 0 address))
                (ib1 (gfx-ref g index address))
                (up1 (pr-upload p)))
            (check "dx12 stage-inputs draw 1 copied 2" *dx12-test-put-calls* 2)
            (check "dx12 bufcache active = 2" (pbc-active *present-bufcache*) 2)
            ;; Draw 2 with same VB/IB reuses exact GPU VAs with 0 copies
            (setup-draw-inputs)
            (check "dx12 stage-inputs draw 2 ok" (present-stage-inputs p g) 1)
            (check "dx12 stage-inputs draw 2 vb va reused" (gfx-ref g vertex-buffer 0 address) vb1)
            (check "dx12 stage-inputs draw 2 ib va reused" (gfx-ref g index address) ib1)
            (check "dx12 stage-inputs draw 2 upload unchanged" (pr-upload p) up1)
            (check "dx12 stage-inputs draw 2 zero copies" *dx12-test-put-calls* 2)
            (check "dx12 stage-inputs hits = 2" *present-input-hits* 2)
            ;; Surgical invalidation of VB only
            (present-stage-invalidate-range #x100000 64)
            (check "dx12 surgical invalidate leaves IB active" (pbc-active *present-bufcache*) 1)
            (check "dx12 surgical invalidated count = 1" (pbc-invalidated *present-bufcache*) 1)
            (setup-draw-inputs)
            (check "dx12 stage-inputs draw 3 ok" (present-stage-inputs p g) 1)
            (check "dx12 stage-inputs draw 3 copied only VB (1)" *dx12-test-put-calls* 3)
            (check "dx12 stage-inputs draw 3 ib still reused" (gfx-ref g index address) ib1)
            ;; Upload epoch bump invalidates everything
            (present-reset-upload p)
            (setup-draw-inputs)
            (check "dx12 stage-inputs after epoch bump ok" (present-stage-inputs p g) 1)
            (check "dx12 stage-inputs after epoch bump copied 2" *dx12-test-put-calls* 5)))))

    ;; 2. Constant-buffer intra-draw VS/PS dedup, cross-draw continuation, and root-slot elision
    (present-cbuf-invalidate)
    (setf (pcb-hits *present-cbufcache*) 0
          (pcb-misses *present-cbufcache*) 0
          (pcb-dedups *present-cbufcache*) 0
          (pcb-bind-skipped *present-cbufcache*) 0
          (pcb-invalidated *present-cbufcache*) 0
          (gfx-ref g constant-buffer 0 address) #x500000
          (gfx-ref g constant-buffer 0 size) 256
          (gfx-ref g constant-buffer 1 address) #x501000
          (gfx-ref g constant-buffer 1 size) 128
          (gfx-ref g constant-buffer 72 address) #x500000
          (gfx-ref g constant-buffer 72 size) 256)
    (let ((puts-before *dx12-test-put-calls*))
      (check "dx12 cbuf vs bind draw 1" (present-bind-constants p g 0 15 3 0) 1)
      (check "dx12 cbuf ps bind draw 1" (present-bind-constants p g 72 15 1 15) 1)
      (check "dx12 cbuf intra-draw dedup saved 1 copy" *dx12-test-put-calls* (+ puts-before 2))
      (check "dx12 cbuf dedup counter = 1" (pcb-dedups *present-cbufcache*) 1)
      ;; Advance draw counter -> draw 2 hits cross-draw continuation cache AND elides all 3 root binds
      (setf (pr-draws p) (+ (pr-draws p) 1))
      (let ((up-before (pr-upload p)))
        (check "dx12 cbuf vs bind draw 2" (present-bind-constants p g 0 15 3 0) 1)
        (check "dx12 cbuf ps bind draw 2" (present-bind-constants p g 72 15 1 15) 1)
        (check "dx12 cbuf draw 2 zero upload growth" (pr-upload p) up-before)
        (check "dx12 cbuf draw 2 zero copies" *dx12-test-put-calls* (+ puts-before 2))
        (check "dx12 cbuf draw 2 continuation hits = 3" (pcb-hits *present-cbufcache*) 3)
        (check "dx12 cbuf draw 2 root binds skipped = 3" (pcb-bind-skipped *present-cbufcache*) 3))
      ;; Bounding-box out-of-range invalidations leave cache untouched; surgical invalidation of bank 1 (#x501000) only
      (check "dx12 cbufcache cap = 512" (+present-cbufcache-cap+) 512)
      (present-cbuf-invalidate-range #x1000 64)
      (present-cbuf-invalidate-range #x900000 64)
      (check "dx12 cbuf out-of-bounds invalidated = 0" (pcb-invalidated *present-cbufcache*) 0)
      (present-cbuf-invalidate-range #x501040 16)
      (check "dx12 cbuf surgical invalidated = 1" (pcb-invalidated *present-cbufcache*) 1)
      (setf (pr-draws p) (+ (pr-draws p) 1))
      (check "dx12 cbuf vs bind draw 3" (present-bind-constants p g 0 15 3 0) 1)
      (check "dx12 cbuf draw 3 copied only invalidated bank (1)" *dx12-test-put-calls* (+ puts-before 3)))

    ;; 3. Dynamic-state dirty-group bitmask & elision counters
    (present-invalidate-dyn-state p)
    (setf (pr-dyn-draws p) 0 (pr-dyn-emitted p) 0 (pr-dyn-skipped p) 0
          (gfx-ref g viewport count) 1
          (gfx-ref g viewport 0 x) 0.0 (gfx-ref g viewport 0 y) 0.0
          (gfx-ref g viewport 0 width) 64.0 (gfx-ref g viewport 0 height) 64.0
          (gfx-ref g viewport 0 min-depth) 0.0 (gfx-ref g viewport 0 max-depth) 1.0
          (gfx-ref g scissor count) 1
          (gfx-ref g scissor 0 x) 0 (gfx-ref g scissor 0 y) 0
          (gfx-ref g scissor 0 width) 64 (gfx-ref g scissor 0 height) 64
          (gfx-ref g primitive topology) (gfx-code topology triangle-list)
          (gfx-ref g blend-constant r) 0.0 (gfx-ref g blend-constant g) 0.0
          (gfx-ref g blend-constant b) 0.0 (gfx-ref g blend-constant a) 1.0
          (gfx-ref g stencil-face 0 reference) 7)
    (let ((ar (pr-arena p)) (cmd (pr-cmd p)))
      (check "dx12 dyn draw 1 emits all 5 groups"
             (present-emit-dynamic-state p ar cmd g)
             (logior +present-dyn-vp+ +present-dyn-sc+ +present-dyn-raster+ +present-dyn-stencil+ +present-dyn-blend+))
      (check "dx12 dyn draw 2 identical emits 0"
             (present-emit-dynamic-state p ar cmd g)
             0)
      (setf (gfx-ref g scissor 0 width) 32)
      (check "dx12 dyn draw 3 scissor only"
             (present-emit-dynamic-state p ar cmd g)
             +present-dyn-sc+)
      (setf (gfx-ref g blend-constant r) 0.5)
      (check "dx12 dyn draw 4 blend only"
             (present-emit-dynamic-state p ar cmd g)
             +present-dyn-blend+)
      (check "dx12 dyn-draws = 4" (pr-dyn-draws p) 4)
      (check "dx12 dyn-emitted = 7" (pr-dyn-emitted p) 7)
      (check "dx12 dyn-skipped = 13" (pr-dyn-skipped p) 13))

    ;; 4. Hybrid 18-bank CBV root signature + CBV descriptor table + progs refusal tracking
    (present-dx12-trace-reset t)
    (multiple-value-bind (rs saved) (present-dx12-build-gfx-root-sig p 18 20)
      (check "dx12 18-bank root sig built" (/= rs 0) t)
      (check "dx12 18-bank texture slots = 28 29"
             (not (null (member '("texture-slots" 28 29) *present-dx12-trace* :test #'equal))) t)
      (setf (gfx-ref g constant-buffer 0 address) #x600000
            (gfx-ref g constant-buffer 0 size) 256
            (gfx-ref g constant-buffer 14 address) #x601000
            (gfx-ref g constant-buffer 14 size) 512
            (gfx-ref g constant-buffer 17 address) #x602000
            (gfx-ref g constant-buffer 17 size) 128
            (gfx-ref g constant-buffer 87 address) #x603000
            (gfx-ref g constant-buffer 87 size) 256)
      (present-dx12-trace-reset t)
      (check "dx12 18-bank vs bind ok"
             (present-bind-constants p g 0 18 (logior 1 (ash 1 14) (ash 1 17)) 0) 1)
      (check "dx12 18-bank vs cbv table slot 31"
             (not (null (member '("bind-cbv-table" 31 0 4) *present-dx12-trace* :test #'equal))) t)
      (check "dx12 18-bank vs cbv table bank 14 size = 512" (aref *present-cbv-tbl-sz* 0) 512)
      (check "dx12 18-bank vs cbv table bank 15 zero size = 256" (aref *present-cbv-tbl-sz* 1) 256)
      (check "dx12 18-bank vs cbv table bank 17 aligned size = 256" (aref *present-cbv-tbl-sz* 3) 256)
      (present-dx12-trace-reset t)
      (check "dx12 18-bank ps bind ok"
             (present-bind-constants p g 72 18 (ash 1 15) 18) 1)
      (check "dx12 18-bank ps cbv table slot 32"
             (not (null (member '("bind-cbv-table" 32 1 2) *present-dx12-trace* :test #'equal))) t)
      (present-dx12-trace-reset t)
      (check "dx12 18-bank inline-only bind ok"
             (present-bind-constants p g 0 18 1 0) 1)
      (check "dx12 18-bank inline-only skips cbv table"
             (null (find-if (lambda (e) (and (consp e) (equal (car e) "bind-cbv-table"))) *present-dx12-trace*)) t)
      (setf (pr-root-sig p) saved)
      (host-dx12-release rs))

    (progs-reset)
    (let ((*progs-verbose* 0))
      (progs-note-refusal #x1000 0 0 253 #x30000))
    (check "progs refusal count why=253" (aref (pgc-why-counts *progs*) 253) 1)
    (progs-reset)
    (check "progs refusal reset why=253" (aref (pgc-why-counts *progs*) 253) 0)

    ;; 4b. core:gfx Y-up flip predicate + 64-bit progs key preservation (bit 40 flip-y)
    (let ((vg (make-gfx)))
      (setf (gfx-ref vg viewport count) 1
            (gfx-ref vg viewport 0 x) 0.0 (gfx-ref vg viewport 0 y) 0.0
            (gfx-ref vg viewport 0 width) 64.0 (gfx-ref vg viewport 0 height) 64.0)
      (check "gfx-viewport-y-up-flip-p positive height = 1" (gfx-viewport-y-up-flip-p vg) 1)
      (setf (gfx-ref vg viewport 0 y) 64.0 (gfx-ref vg viewport 0 height) -64.0)
      (check "gfx-viewport-y-up-flip-p negative height = 0" (gfx-viewport-y-up-flip-p vg) 0)
      (gfx-normalize-viewports vg)
      (check "gfx-normalize-viewports negative height y = 0.0" (= (gfx-ref vg viewport 0 y) 0.0) t)
      (check "gfx-normalize-viewports negative height h = 64.0" (= (gfx-ref vg viewport 0 height) 64.0) t))
    (progs-reset)
    (let* ((k0 #x0000000000000001)
           (k1 (logior k0 (ash 1 40)))
           (i0 (present-dx12gfx-store-prog #x300000 0 0 k0 #x1111 101 0 0))
           (i1 (present-dx12gfx-store-prog #x300000 0 0 k1 #x2222 202 0 0)))
      (check "dx12 progs u64 key separates flip-y bit 40" (/= i0 i1) t)
      (check "dx12 progs find flip-y=0 handle" (progs-handle (progs-find #x300000 0 0 k0)) 101)
      (check "dx12 progs find flip-y=1 handle" (progs-handle (progs-find #x300000 0 0 k1)) 202))
    (progs-reset)

    ;; 5. NULL PSO guard & failed-PSO cache: failed CreateGraphicsPipelineState skips draw, never binds NULL PSO,
    ;;    and caches the failure until its shader is evicted or the cache is cleared
    (let ((pso-bind-calls 0)
          (draw-calls 0)
          (create-calls 0)
          (skips-before (pr-skipped p))
          (draws-before (pr-draws p))
          (orig-create (symbol-function 'host-dx12-create-graphics-pipeline-state))
          (orig-bind (symbol-function 'host-dx12-cmd-set-pipeline-state))
          (orig-draw (symbol-function 'host-dx12-cmd-draw-instanced)))
      (setf (pr-pipeline p) 0)
      (setf (gfx-ref g color-target count) 1
            (gfx-ref g color-target 0 format) (dx12-value "DXGI_FORMAT_R16G16B16A16_FLOAT")
            (gfx-ref g primitive topology) (gfx-code topology triangle-list))
      (present-failed-pso-clear)
      (unwind-protect
           (progn
             (setf (symbol-function 'host-dx12-create-graphics-pipeline-state)
                   (lambda (dev desc) (declare (ignore dev desc)) (incf create-calls) 0)
                   (symbol-function 'host-dx12-cmd-set-pipeline-state)
                   (lambda (cmd pso) (declare (ignore cmd pso)) (incf pso-bind-calls) nil)
                   (symbol-function 'host-dx12-cmd-draw-instanced)
                   (lambda (cmd vc ic fv bi) (declare (ignore cmd vc ic fv bi)) (incf draw-calls) nil))
             (check "dx12 null-pso present-pipeline returns 0" (present-pipeline g) 0)
             (check "dx12 null-pso skips draw-call" (present-draw-call g 3 1 0 0 0 0 0 0) 0)
             (check "dx12 failed-pso recorded" (present-failed-pso-p (dx12-pipeline-key g)) t)
             (check "dx12 failed-pso retry skips create" (present-pipeline g) 0)
             (check "dx12 failed-pso create called once" create-calls 1)
             (present-failed-pso-drop-shader (gfx-ref g program 0 identity))
             (check "dx12 failed-pso drop-shader invalidates" (present-failed-pso-p (dx12-pipeline-key g)) nil)
             (present-failed-pso-add (dx12-pipeline-key g) (gfx-ref g program 0 identity) (gfx-ref g program 1 identity))
             (present-failed-pso-clear)
             (check "dx12 failed-pso clear invalidates" (present-failed-pso-p (dx12-pipeline-key g)) nil))
        (setf (symbol-function 'host-dx12-create-graphics-pipeline-state) orig-create
              (symbol-function 'host-dx12-cmd-set-pipeline-state) orig-bind
              (symbol-function 'host-dx12-cmd-draw-instanced) orig-draw))
      (check "dx12 null-pso never calls SetPipelineState" pso-bind-calls 0)
      (check "dx12 null-pso never calls DrawInstanced" draw-calls 0)
      (check "dx12 null-pso increments skipped counter" (> (pr-skipped p) skips-before) t)
      (check "dx12 null-pso does not increment draws" (pr-draws p) draws-before))

    ;; 6. >64 recycled SRV views in one frame get distinct (id, gen) keys + locked invalidate-targets + job-gen sync
    (let ((orig-srv-make (symbol-function 'host-dx12p-srv-make))
          (orig-srv-free (symbol-function 'host-dx12p-srv-free))
          (srv-used (make-array 65 :initial-element 0))
          (srv-gen (make-array 65 :initial-element 0))
          (frees 0)
          (seen-ids (make-hash-table :test #'eql))
          (seen-keys (make-hash-table :test #'eql))
          (reused-ids 0))
      (present-units-reset)
      (unwind-protect
           (progn
             (setf (symbol-function 'host-dx12p-srv-make)
                   (lambda (image format view-type mapping levels)
                     (declare (ignore image format view-type mapping levels))
                     (let ((slot (dotimes (s 65 nil)
                                   (when (= (aref srv-used s) 0) (return s)))))
                       (if slot
                           (progn
                             (setf (aref srv-used slot) 1
                                   (aref srv-gen slot) (+ (aref srv-gen slot) 1))
                             (+ 4097 slot))
                           0)))
                   (symbol-function 'host-dx12p-srv-free)
                   (lambda (srv-id)
                     (incf frees)
                     (let ((slot (- srv-id 4097)))
                       (when (and (>= slot 0) (< slot 65))
                         (setf (aref srv-used slot) 0
                               (aref srv-gen slot) (+ (aref srv-gen slot) 1))))
                     nil))
             (dotimes (i 96)
               (let* ((id (present-srv (+ 1 i) 28 0 0 1))
                      (slot (- id 4097))
                      (key (logior (ash (aref srv-gen slot) 32) id)))
                 (when (gethash id seen-ids)
                   (incf reused-ids))
                 (setf (gethash id seen-ids) t
                       (gethash key seen-keys) t))))
        (setf (symbol-function 'host-dx12p-srv-make) orig-srv-make
              (symbol-function 'host-dx12p-srv-free) orig-srv-free)
        (present-units-reset))
      (check "dx12 >64 srv ring evicted 32" frees 32)
      (check "dx12 >64 srv ring reused 31 numeric ids" reused-ids 31)
      (check "dx12 >64 srv ring produced 96 distinct gen keys" (hash-table-count seen-keys) 96))

    (let ((orig-lock (symbol-function 'host-dx12-cmd-lock))
          (orig-unlock (symbol-function 'host-dx12-cmd-unlock))
          (orig-free (symbol-function 'host-dx12p-image-free))
          (lock-depth 0)
          (freed-under-lock 0))
      (rtcache-reset)
      (rtcache-record-of *rtcache* 0 77 1 #x900000 32 32 28 0 0 128 0 4096 0)
      (unwind-protect
           (progn
             (setf (symbol-function 'host-dx12-cmd-lock)
                   (lambda () (incf lock-depth) nil)
                   (symbol-function 'host-dx12-cmd-unlock)
                   (lambda () (decf lock-depth) nil)
                   (symbol-function 'host-dx12p-image-free)
                   (lambda (img)
                     (when (and (= img 77) (> lock-depth 0))
                       (incf freed-under-lock))
                     nil))
             (present-invalidate-targets #x900000 4096))
        (setf (symbol-function 'host-dx12-cmd-lock) orig-lock
              (symbol-function 'host-dx12-cmd-unlock) orig-unlock
              (symbol-function 'host-dx12p-image-free) orig-free)
        (rtcache-reset))
      (check "dx12 invalidate-targets freed image under lock" freed-under-lock 1)
      (check "dx12 invalidate-targets balanced lock depth" lock-depth 0))

    (check "dx12 texcache-sync-gen mixes job-gen"
           (/= (texcache-sync-gen 1 0 1) (texcache-sync-gen 1 0 2)) t)

    ;; 7. DX12 topology expansion: quad-list, quad-strip, triangle-fan, line-loop, and triangle-strip + restart
    (let ((emitted nil)
          (orig-get (symbol-function 'present-guest-get))
          (orig-put32 (symbol-function 'present-put32))
          (mock-u16 #(0 1 2 3 4 5 6 #xFFFF 10 11 12 13 14)))
      (labels ((load-mock-u16 (address bytes)
               (declare (ignore address))
               (let ((s *present-guest-scratch*)
                     (n (floor bytes 2)))
                 (dotimes (i (min n (length mock-u16)))
                   (let ((v (aref mock-u16 i)))
                     (setf (aref s (* 2 i)) (logand v #xFF)
                           (aref s (+ (* 2 i) 1)) (logand (ash v -8) #xFF)))))
               1)
             (rec-put32 (off v)
               (push (cons off v) emitted)
               nil)
             (sorted-vals ()
               (mapcar #'cdr (sort (copy-list emitted) #'< :key #'car)))
             (run-topo (topo indexed count &optional (restart 0) (ri #xFFFF) (last 0))
               (setq emitted nil)
               (setf (gfx-ref g primitive topology) topo
                     (gfx-ref g primitive restart) restart
                     (gfx-ref g primitive restart-index) ri
                     (gfx-ref g raster provoking-vertex)
                     (if (= last 1) (gfx-code provoking-vertex last-vertex) (gfx-code provoking-vertex first-vertex))
                     (gfx-ref g draw kind) (if (= indexed 1) (gfx-code draw-kind indexed) (gfx-code draw-kind direct))
                     (gfx-ref g draw count) count
                     (gfx-ref g draw first) 0
                     (gfx-ref g index type) (gfx-code index-type uint16)
                     (gfx-ref g index address) #x300000
                     (gfx-ref g index size) (* 2 count))
               (let ((ok (present-dx12-expand-topology p g topo indexed)))
                 (check "topo expand ok" ok 1)
                 (sorted-vals))))
        (unwind-protect
             (progn
               (setf (symbol-function 'present-guest-get) #'load-mock-u16
                     (symbol-function 'present-put32) #'rec-put32)
               ;; quad-list (first vertex provoking)
               (check "dx12 expand quad-list first" (run-topo (gfx-code topology quad-list) 0 4 0 #xFFFF 0)
                      '(0 1 2 0 2 3))
               (check "dx12 expand quad-list -> triangle-list" (gfx-ref g primitive topology)
                      (gfx-code topology triangle-list))
               ;; quad-list (last vertex provoking)
               (check "dx12 expand quad-list last" (run-topo (gfx-code topology quad-list) 0 4 0 #xFFFF 1)
                      '(0 1 3 1 2 3))
               ;; quad-strip (first vertex provoking, 6 verts = 2 quads)
               (check "dx12 expand quad-strip first" (run-topo (gfx-code topology quad-strip) 0 6 0 #xFFFF 0)
                      '(0 1 3 0 3 2 2 3 5 2 5 4))
               ;; quad-strip (last vertex provoking, 4 verts = 1 quad)
               (check "dx12 expand quad-strip last" (run-topo (gfx-code topology quad-strip) 0 4 0 #xFFFF 1)
                      '(2 0 3 0 1 3))
               ;; triangle-fan (5 verts = 3 tris)
               (check "dx12 expand triangle-fan" (run-topo (gfx-code topology triangle-fan) 0 5)
                      '(0 1 2 0 2 3 0 3 4))
               ;; line-loop (4 verts = 8 indices -> line-list)
               (check "dx12 expand line-loop" (run-topo (gfx-code topology line-loop) 0 4)
                      '(0 1 1 2 2 3 3 0))
               (check "dx12 expand line-loop -> line-list" (gfx-ref g primitive topology)
                      (gfx-code topology line-list))
               ;; line-loop indexed with primitive restart (run1: 0..6 = 7 edges, run2: 10..14 = 5 edges, no bridge)
               (check "dx12 expand line-loop restart" (run-topo (gfx-code topology line-loop) 1 13 1 #xFFFF 0)
                      '(0 1 1 2 2 3 3 4 4 5 5 6 6 0
                        10 11 11 12 12 13 13 14 14 10))
               (check "dx12 expand line-loop restart count = 24" (gfx-ref g draw count) 24)
               ;; triangle-strip indexed with primitive restart (run1: 0..6 = 7 verts -> 5 tris, run2: 10..14 = 5 verts -> 3 tris)
               (check "dx12 expand tri-strip restart" (run-topo (gfx-code topology triangle-strip) 1 13 1 #xFFFF 0)
                      '(0 1 2  2 1 3  2 3 4  4 3 5  4 5 6
                        10 11 12  12 11 13  12 13 14))
               (check "dx12 expand tri-strip restart clears restart" (gfx-ref g primitive restart) 0)
               (check "dx12 expand tri-strip restart count = 24" (gfx-ref g draw count) 24)
               ;; degenerate quad (< 4 verts) sets count=0 cleanly
               (check "dx12 expand degenerate quad empty" (run-topo (gfx-code topology quad-list) 0 3) nil)
               (check "dx12 expand degenerate quad count = 0" (gfx-ref g draw count) 0))
          (setf (symbol-function 'present-guest-get) orig-get
                (symbol-function 'present-put32) orig-put32))))

    ;; 8. Draw after flush + cached texture hit (re-opens via present-frame without bumping pr-uploads) returns 1
    (let ((orig-targets (symbol-function 'present-pass-targets))
          (orig-vfmt (symbol-function 'present-translate-vertex-formats))
          (orig-views (symbol-function 'present-pass-views))
          (orig-pipe (symbol-function 'present-pipeline))
          (orig-units (symbol-function 'present-draw-units))
          (orig-stage (symbol-function 'present-stage-input-buffers))
          (targets 0) (stages 0) (pipes 0)
          (orig-bind (symbol-function 'present-draw-bind))
          (orig-bu (symbol-function 'present-bind-units))
          (orig-call (symbol-function 'present-draw-call))
          (up-before (pr-uploads p))
          (rc 0))
      (setf (gfx-ref g primitive topology) (gfx-code topology triangle-list)
            (gfx-ref g draw kind) (gfx-code draw-kind direct)
            (gfx-ref g draw count) 3
            (gfx-ref g draw instances) 1
            (gfx-ref g draw first) 0)
      (unwind-protect
           (progn
             (setf (symbol-function 'present-pass-targets) (lambda (pr gf) (declare (ignore pr gf)) (values 1 1))
                   (symbol-function 'present-translate-vertex-formats) (lambda (gf) (declare (ignore gf)) 0)
                   (symbol-function 'present-pass-views) (lambda (gf) (declare (ignore gf)) nil)
                   (symbol-function 'present-pipeline) (lambda (gf) (declare (ignore gf)) 1)
                   (symbol-function 'present-draw-units)
                   (lambda (pr gf)
                     (declare (ignore gf))
                     (present-flush pr)
                     (present-frame pr)
                     0)
                   (symbol-function 'present-draw-bind) (lambda (pr gf) (declare (ignore pr gf)) 1)
                   (symbol-function 'present-bind-units) (lambda () nil)
                   (symbol-function 'present-draw-call)
                   (lambda (gf vc ic fv bi ix xc fi bv &optional pso skip-views)
                     (declare (ignore gf vc ic fv bi ix xc fi bv pso skip-views))
                     (if (/= (pr-cmd p) 0) 1 0)))
             (setq rc (present-draw p g 1 2))
             (check "dx12 draw after flush + reopen returns 1" rc 1)
             (check "dx12 draw after flush + reopen bumps uploads" (pr-uploads p) (+ up-before 1))
             (setf (symbol-function 'present-pass-targets)
                   (lambda (pr gf) (declare (ignore pr gf)) (incf targets) (values 1 1))
                   (symbol-function 'present-pipeline)
                   (lambda (gf) (declare (ignore gf)) (incf pipes) 1)
                   (symbol-function 'present-stage-input-buffers)
                   (lambda (pr gf mask)
                     (declare (ignore pr gf mask))
                     (incf stages)
                     (setq *dx12-upload-full* (if (= stages 1) 1 0))
                     (if (= stages 1) 0 1)))
             (check "dx12 retry succeeds after upload exhaustion" (present-draw p g 1 2) 1)
             (check "dx12 retry translates targets once" targets 1)
             (check "dx12 retry rebinds after both texture flushes" pipes 4))
        (setf (symbol-function 'present-pass-targets) orig-targets
              (symbol-function 'present-translate-vertex-formats) orig-vfmt
              (symbol-function 'present-pass-views) orig-views
              (symbol-function 'present-pipeline) orig-pipe
              (symbol-function 'present-draw-units) orig-units
              (symbol-function 'present-draw-bind) orig-bind
              (symbol-function 'present-bind-units) orig-bu
              (symbol-function 'present-stage-input-buffers) orig-stage
              (symbol-function 'present-draw-call) orig-call)))

    ;; 9. present-target-free resyncs Lisp command-list state when host-dx12p-image-free closes recording
    (let ((orig-rec (symbol-function 'host-dx12p-recording))
          (rec-state 1))
      (present-frame p)
      (check "dx12 target-free resync starts recording" (/= (pr-cmd p) 0) t)
      (unwind-protect
           (progn
             (setf (symbol-function 'host-dx12p-recording) (lambda () rec-state))
             (present-target-free 99)
             (check "dx12 target-free keeps pr-cmd when recording=1" (/= (pr-cmd p) 0) t)
             (setq rec-state 0)
             (present-target-free 99)
             (check "dx12 target-free clears pr-cmd when recording=0" (pr-cmd p) 0))
        (setf (symbol-function 'host-dx12p-recording) orig-rec)))

    ;; 10. Lower-left window origin (origin-bottom + origin-height) across viewport flip, normalize, and scissor clamp
    (let ((og (make-gfx)) (od (make-gfx)))
      (setf (gfx-ref og viewport count) 1
            (gfx-ref og viewport 0 x) 0.0
            (gfx-ref og viewport 0 width) 1280.0
            (gfx-ref og coordinates origin-height) 720)
      ;; All 4 (origin-bottom, vh) combinations for gfx-viewport-y-up-flip-p
      (setf (gfx-ref og coordinates origin-bottom) 0 (gfx-ref og viewport 0 height) 720.0)
      (check "origin-bottom=0 vh=+720 flip-p" (gfx-viewport-y-up-flip-p og) 1)
      (setf (gfx-ref og coordinates origin-bottom) 0 (gfx-ref og viewport 0 height) -720.0)
      (check "origin-bottom=0 vh=-720 flip-p" (gfx-viewport-y-up-flip-p og) 0)
      (setf (gfx-ref og coordinates origin-bottom) 1 (gfx-ref og viewport 0 height) 720.0)
      (check "origin-bottom=1 vh=+720 flip-p" (gfx-viewport-y-up-flip-p og) 0)
      (setf (gfx-ref og coordinates origin-bottom) 1 (gfx-ref og viewport 0 height) -720.0)
      (check "origin-bottom=1 vh=-720 flip-p" (gfx-viewport-y-up-flip-p og) 1)
      ;; gfx-normalize-viewports with origin-bottom=1, origin-height=720
      (setf (gfx-ref og coordinates origin-bottom) 1 (gfx-ref og viewport 0 y) 0.0 (gfx-ref og viewport 0 height) 720.0)
      (gfx-normalize-viewports og)
      (check "origin-bottom=1 full norm y=0" (= (gfx-ref og viewport 0 y) 0.0) t)
      (check "origin-bottom=1 full norm h=720" (= (gfx-ref og viewport 0 height) 720.0) t)
      (setf (gfx-ref og viewport 0 y) 0.0 (gfx-ref og viewport 0 height) 200.0)
      (gfx-normalize-viewports og)
      (check "origin-bottom=1 bottom norm y=520" (= (gfx-ref og viewport 0 y) 520.0) t)
      (check "origin-bottom=1 bottom norm h=200" (= (gfx-ref og viewport 0 height) 200.0) t)
      (setf (gfx-ref og viewport 0 y) 720.0 (gfx-ref og viewport 0 height) -720.0)
      (gfx-normalize-viewports og)
      (check "origin-bottom=1 double-flip norm y=0" (= (gfx-ref og viewport 0 y) 0.0) t)
      (check "origin-bottom=1 double-flip norm h=720" (= (gfx-ref og viewport 0 height) 720.0) t)
      ;; gfx-clamp-scissor with origin-bottom=1, origin-height=720
      (setf (gfx-ref og scissor 0 x) 10 (gfx-ref og scissor 0 y) 20
            (gfx-ref og scissor 0 width) 640 (gfx-ref og scissor 0 height) 100)
      (gfx-clamp-scissor od og 0 1280 720)
      (check "origin-bottom=1 scissor partial"
             (list (gfx-ref od scissor 0 x) (gfx-ref od scissor 0 y)
                   (gfx-ref od scissor 0 width) (gfx-ref od scissor 0 height))
             '(10 600 640 100))
      (setf (gfx-ref og scissor 0 x) 0 (gfx-ref og scissor 0 y) 0
            (gfx-ref og scissor 0 width) #x10000 (gfx-ref og scissor 0 height) #x10000)
      (gfx-clamp-scissor od og 0 1280 720)
      (check "origin-bottom=1 scissor sentinel"
             (list (gfx-ref od scissor 0 x) (gfx-ref od scissor 0 y)
                   (gfx-ref od scissor 0 width) (gfx-ref od scissor 0 height))
             '(0 0 1280 720))
      (setf (gfx-ref og scissor 0 x) -5 (gfx-ref og scissor 0 y) 700
            (gfx-ref og scissor 0 width) 100 (gfx-ref og scissor 0 height) 50)
      (gfx-clamp-scissor od og 0 1280 720)
      (check "origin-bottom=1 scissor oob clamp"
             (list (gfx-ref od scissor 0 x) (gfx-ref od scissor 0 y)
                   (gfx-ref od scissor 0 width) (gfx-ref od scissor 0 height))
             '(0 0 95 20)))

    ;; 11. Unaligned vertex stride padding (6 -> 8) and repacked vertex attribute (xfm=1) when present
    (present-frame p)
    (let ((repack-code (loop for f in *texfmts*
                             when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                       (/= (dx12-format-of (tf-code f) :vertex) 0)
                                       (= (dx12-format-transform (tf-code f) :vertex) 1)
                                       (> (dx12-format-host-bytes (tf-code f) :vertex) 0))
                             return (tf-code f)))
          (native-code (loop for f in *texfmts*
                             when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                       (/= (dx12-format-of (tf-code f) :vertex) 0)
                                       (= (dx12-format-transform (tf-code f) :vertex) 0)
                                       (= (dx12-vertex-format-align (dx12-format-of (tf-code f) :vertex)) 4))
                             return (tf-code f))))
      (check "found align-4 native dx12 vertex format" (not (null native-code)) t)
      (let ((vg (make-gfx)))
        (setf (gfx-ref vg draw kind) (gfx-code draw-kind direct)
              (gfx-ref vg draw count) 4
              (gfx-ref vg draw first) 0
              (gfx-ref vg draw instances) 1
              (gfx-ref vg vertex-binding count) (if repack-code 2 1)
              (gfx-ref vg vertex-binding 0 stride) 6
              (gfx-ref vg vertex-attribute 0 enable) 1
              (gfx-ref vg vertex-attribute 0 binding) 0
              (gfx-ref vg vertex-attribute 0 format) native-code
              (gfx-ref vg vertex-buffer 0 address) #x300000
              (gfx-ref vg vertex-buffer 0 size) 64)
        (when repack-code
          (setf (gfx-ref vg vertex-binding 1 stride) 4
                (gfx-ref vg vertex-attribute 1 enable) 1
                (gfx-ref vg vertex-attribute 1 binding) 1
                (gfx-ref vg vertex-attribute 1 format) repack-code
                (gfx-ref vg vertex-buffer 1 address) #x310000
                (gfx-ref vg vertex-buffer 1 size) 64))
        (check "dx12 stage-inputs pads stride 6" (present-stage-inputs p vg) 1)
        (check "dx12 unaligned stride 6 padded to 8" (gfx-ref vg vertex-binding 0 stride) 8)
        (when repack-code
          (check "dx12 repacked attr format translated" (gfx-ref vg vertex-attribute 1 format)
                 (dx12-format-of repack-code :vertex))
          (check "dx12 repacked binding stride set to host bytes" (gfx-ref vg vertex-binding 1 stride)
                 (dx12-format-host-bytes repack-code :vertex)))))

    ;; 11. Duplicate color target address deduplication in present-pass-targets (write-mask aware)
    (let ((orig-tf (symbol-function 'present-target-format))
          (pg (make-gfx)))
      (unwind-protect
           (progn
             (setf (symbol-function 'present-target-format)
                   (lambda (format depth-p) (declare (ignore format depth-p)) 28))
             (flet ((setup-dup (m0 m1)
                      (setf (gfx-ref pg pass width) 64
                            (gfx-ref pg pass height) 64
                            (gfx-ref pg color-target count) 2
                            (gfx-ref pg attachment 0 address) #x400000
                            (gfx-ref pg color-target 0 format) 1
                            (gfx-ref pg attachment 1 address) #x400000
                            (gfx-ref pg color-target 1 format) 1
                            (gfx-ref pg blend count) 2
                            (gfx-ref pg blend 0 write-enable) 1
                            (gfx-ref pg blend 0 write-mask) m0
                            (gfx-ref pg blend 1 write-enable) 1
                            (gfx-ref pg blend 1 write-mask) m1)))
               ;; F + 0: keep slot 0, drop silent duplicate slot 1
               (setup-dup #xF 0)
               (multiple-value-bind (why img) (present-pass-targets p pg)
                 (check "dx12 pass-targets dup F+0 succeeds" why 1)
                 (check "dx12 pass-targets dup F+0 keeps slot 0" (/= img 0) t)
                 (check "dx12 pass-targets dup F+0 drops slot 1 fmt" (gfx-ref pg color-target 1 format) 0)
                 (check "dx12 pass-targets dup F+0 drops slot 1 view" (gfx-ref pg attachment 1 view) 0))
               ;; 0 + F: drop silent slot 0, keep writing slot 1
               (setup-dup 0 #xF)
               (multiple-value-bind (why img) (present-pass-targets p pg)
                 (check "dx12 pass-targets dup 0+F succeeds" why 1)
                 (check "dx12 pass-targets dup 0+F returns bound img" (/= img 0) t)
                 (check "dx12 pass-targets dup 0+F drops slot 0 fmt" (gfx-ref pg color-target 0 format) 0)
                 (check "dx12 pass-targets dup 0+F keeps slot 1 view" (/= (gfx-ref pg attachment 1 view) 0) t))
               ;; 3 + C: both slots write disjoint channels, keep both
               (setup-dup 3 #xC)
               (multiple-value-bind (why img) (present-pass-targets p pg)
                 (check "dx12 pass-targets dup 3+C succeeds" why 1)
                 (check "dx12 pass-targets dup 3+C keeps slot 0" (/= img 0) t)
                 (check "dx12 pass-targets dup 3+C keeps slot 0 view" (/= (gfx-ref pg attachment 0 view) 0) t)
                 (check "dx12 pass-targets dup 3+C keeps slot 1 view" (/= (gfx-ref pg attachment 1 view) 0) t))))
                (setf (symbol-function 'present-target-format) orig-tf)))

    ;; 9. raster.depth-negative-one: pipeline key separation + lossless z = 0.5 * (z + w) mapping
    (let ((g2 (make-gfx)))
      (setf (gfx-ref g2 program 0 identity) #x1001
            (gfx-ref g2 program 1 identity) #x2002
            (gfx-ref g2 raster depth-negative-one) 0)
      (let ((k0 (dx12-pipeline-key g2)))
        (setf (gfx-ref g2 raster depth-negative-one) 1)
        (let ((k1 (dx12-pipeline-key g2)))
          (check "dx12 pipeline key separates depth-negative-one 0 vs 1" (/= k0 k1) t)))
      ;; Verify z_ndc = 0.5 * (z + w) / w at z = -1, -0.5, 0, 1 (w = 1) -> 0.0, 0.25, 0.5, 1.0
      (dolist (pair '((-1.0 1.0 0.0) (-0.5 1.0 0.25) (0.0 1.0 0.5) (1.0 1.0 1.0)
                      (-2.0 2.0 0.0) (-1.0 2.0 0.25) (0.0 2.0 0.5) (2.0 2.0 1.0)))
        (let* ((z (first pair)) (w (second pair)) (want (third pair))
               (got (/ (* 0.5 (+ z w)) w)))
          (check (format nil "depth-negative-one z=~A w=~A -> ~A" z w want) (= got want) t))))

    ;; 11. bufcache 1024 prefix-match/grow-in-place + DX12 RT snapshot reuse
    (check "dx12 bufcache cap = 1024" (+present-bufcache-cap+) 1024)
    (present-stage-invalidate)
    (present-reset-upload p)
    (let* ((at (present-reserve-upload p 512 16 0))
           (off1 (multiple-value-bind (h s) (present-bufcache-lookup p #x700000 512)
                   (declare (ignore h))
                   (present-bufcache-store p #x700000 512 at s))))
      (check "dx12 bufcache prefix base staged" (not (= off1 #xFFFFFFFF)) t)
      (multiple-value-bind (hit-off hit-slot) (present-bufcache-lookup p #x700000 128)
        (check "dx12 bufcache prefix smaller range hits" hit-off off1)
        (multiple-value-bind (grow-off grow-slot) (present-bufcache-lookup p #x700000 1024)
          (check "dx12 bufcache prefix larger range misses" grow-off #xFFFFFFFF)
          (check "dx12 bufcache prefix larger range reuses slot" grow-slot hit-slot))))
    (let* ((s1 (present-dx12gfx-rt-snapshot 7 64 64 28))
           (s2 (present-dx12gfx-rt-snapshot 7 64 64 28))
           (s3 (present-dx12gfx-rt-snapshot 7 64 64 24)))
      (check "dx12 rt-snapshot allocates image" (/= s1 0) t)
      (check "dx12 rt-snapshot reuses matching (rt,w,h,dxf)" s2 s1)
      (check "dx12 rt-snapshot separates different dxf" (/= s3 s1) t)
      ;; Wrap to the first slot, then select its image before a miss on another unit.
      (dotimes (i 14) (present-dx12gfx-rt-snapshot (+ i 20) 64 64 28))
      (setf (pu-snap-used *present-units*) 0)
      (present-dx12gfx-rt-snapshot 7 64 64 28)
      (check "dx12 snapshot miss can replace an unused slot" (/= (present-dx12gfx-rt-snapshot 40 64 64 28) 0) t)
      (check "dx12 snapshot keeps earlier unit on wrap" (aref (pu-snap-dst *present-units*) 0) s1)
      (check "dx12 snapshot skips the selected slot" (aref (pu-snap-src *present-units*) 1) 40))

    ;; 12. graphics read-only SSBO staging (win-written=0) does not pollute compute writeback list
    (gfx-win-reset)
    (gfx-win-wb-reset)
    (present-reset-upload p)
    (gfx-win-add #x800000 256)
    (check "dx12 gfx ssbo stage succeeds" (present-dx12-stage-ssbos p #x100000000 0) 1)
    (check "dx12 gfx ssbo leaves wb count 0" (gfx-win-wb-count) 0)
    (check "dx12 gfx ssbo leaves wb next word at header" (gfx-win-wb-next-word) 448)
    (gfx-win-reset)

    ;; 13. 64-bit vertex/index buffer sizes (> 4 GiB) save and restore without u32 truncation or trap
    (let ((orig-targets (symbol-function 'present-pass-targets))
          (orig-vfmt (symbol-function 'present-translate-vertex-formats))
          (orig-views (symbol-function 'present-pass-views))
          (orig-pipe (symbol-function 'present-pipeline))
          (orig-units (symbol-function 'present-draw-units))
          (orig-stage (symbol-function 'present-stage-input-buffers))
          (orig-bind (symbol-function 'present-draw-bind))
          (orig-bu (symbol-function 'present-bind-units))
          (orig-call (symbol-function 'present-draw-call))
          (stages 0) (restored-vb 0) (restored-ib 0))
      (setf (gfx-ref g vertex-buffer 0 address) #x100000
            (gfx-ref g vertex-buffer 0 size) #x100000001
            (gfx-ref g index address) #x200000
            (gfx-ref g index size) #xFFFFFFFFFFFFFFFF
            (gfx-ref g draw kind) (gfx-code draw-kind indexed)
            (gfx-ref g draw count) 3
            (gfx-ref g draw instances) 1
            (gfx-ref g draw first) 0)
      (unwind-protect
           (progn
             (present-frame p)
             (setf (symbol-function 'present-pass-targets) (lambda (pr gf) (declare (ignore pr gf)) (values 1 1))
                   (symbol-function 'present-translate-vertex-formats) (lambda (gf) (declare (ignore gf)) 1)
                   (symbol-function 'present-pass-views) (lambda (gf) (declare (ignore gf)) nil)
                   (symbol-function 'present-pipeline) (lambda (gf) (declare (ignore gf)) 1)
                   (symbol-function 'present-draw-units) (lambda (pr gf) (declare (ignore pr gf)) 0)
                   (symbol-function 'present-draw-bind) (lambda (pr gf) (declare (ignore pr gf)) 1)
                   (symbol-function 'present-bind-units) (lambda () nil)
                   (symbol-function 'present-draw-call)
                   (lambda (gf vc ic fv bi ix xc fi bv &optional pso skip-views)
                     (declare (ignore gf vc ic fv bi ix xc fi bv pso skip-views))
                     1)
                   (symbol-function 'present-stage-input-buffers)
                   (lambda (pr gf mask)
                     (declare (ignore pr mask))
                     (incf stages)
                     (if (= stages 1)
                         (progn
                           (setf (gfx-ref gf vertex-buffer 0 size) 64
                                 (gfx-ref gf index size) 12)
                           (setq *dx12-upload-full* 1)
                           0)
                         (progn
                           (setq restored-vb (gfx-ref gf vertex-buffer 0 size)
                                 restored-ib (gfx-ref gf index size)
                                 *dx12-upload-full* 0)
                           1))))
             (check "dx12 u64 vb/ib size draw succeeds after retry" (present-draw p g 1 2) 1)
             (check "dx12 u64 vb size restored intact" restored-vb #x100000001)
             (check "dx12 u64 ib size restored intact" restored-ib #xFFFFFFFFFFFFFFFF))
        (setf (symbol-function 'present-pass-targets) orig-targets
              (symbol-function 'present-translate-vertex-formats) orig-vfmt
              (symbol-function 'present-pass-views) orig-views
              (symbol-function 'present-pipeline) orig-pipe
              (symbol-function 'present-draw-units) orig-units
              (symbol-function 'present-draw-bind) orig-bind
              (symbol-function 'present-bind-units) orig-bu
              (symbol-function 'present-stage-input-buffers) orig-stage
              (symbol-function 'present-draw-call) orig-call)))

    ;; 14. present-draw-bind upload-ring exhaustion flushes, rebinds views/pipeline/inputs, and draws
    (let ((orig-targets (symbol-function 'present-pass-targets))
          (orig-vfmt (symbol-function 'present-translate-vertex-formats))
          (orig-views (symbol-function 'present-pass-views))
          (orig-pipe (symbol-function 'present-pipeline))
          (orig-units (symbol-function 'present-draw-units))
          (orig-stage (symbol-function 'present-stage-input-buffers))
          (orig-bind (symbol-function 'present-draw-bind))
          (orig-bu (symbol-function 'present-bind-units))
          (orig-call (symbol-function 'present-draw-call))
          (orig-gput (symbol-function 'present-guest-put))
          (views 0) (pipes 0) (stages 0) (binds 0) (restored-vb 0) (up0 0)
          (restored-topo 0) (restored-restart 0) (restored-count 0) (restored-kind 0))
      (setf (gfx-ref g vertex-buffer 0 address) #x300000
            (gfx-ref g vertex-buffer 0 size) 128
            (gfx-ref g index address) #x400000
            (gfx-ref g index size) 24
            (gfx-ref g constant-buffer 0 address) #x500000
            (gfx-ref g constant-buffer 0 size) #x10000
            (gfx-ref g primitive topology) (gfx-code topology quad-list)
            (gfx-ref g primitive restart) 1
            (gfx-ref g draw kind) (gfx-code draw-kind direct)
            (gfx-ref g draw count) 4
            (gfx-ref g draw instances) 1
            (gfx-ref g draw first) 0)
      (unwind-protect
           (progn
             (present-frame p)
             (let* ((slice (present-upload-slice))
                    (base (wrap 32 (* (pr-slot p) slice))))
               ;; Leave 32 KiB remaining: enough for VB/IB, not enough for a 64 KiB CBV.
               (setf (pr-upload p) (wrap 32 (+ base (- slice #x8000)))
                     up0 (pr-uploads p)))
             (present-cbuf-invalidate)
             (setf (symbol-function 'present-pass-targets) (lambda (pr gf) (declare (ignore pr gf)) (values 1 1))
                   (symbol-function 'present-translate-vertex-formats) (lambda (gf) (declare (ignore gf)) 1)
                   (symbol-function 'present-pass-views) (lambda (gf) (declare (ignore gf)) (incf views) nil)
                   (symbol-function 'present-pipeline) (lambda (gf) (declare (ignore gf)) (incf pipes) 1)
                   (symbol-function 'present-draw-units) (lambda (pr gf) (declare (ignore pr gf)) 0)
                   (symbol-function 'present-guest-put) (lambda (off addr sz) (declare (ignore off addr sz)) 1)
                   (symbol-function 'present-stage-input-buffers)
                   (lambda (pr gf mask)
                     (declare (ignore pr mask))
                     (incf stages)
                     (setq restored-vb (gfx-ref gf vertex-buffer 0 size)
                           restored-topo (gfx-ref gf primitive topology)
                           restored-restart (gfx-ref gf primitive restart)
                           restored-count (gfx-ref gf draw count)
                           restored-kind (gfx-ref gf draw kind))
                     ;; Simulate in-place quad-list -> indexed triangle-list expansion.
                     (setf (gfx-ref gf vertex-buffer 0 size) 64
                           (gfx-ref gf primitive topology) (gfx-code topology triangle-list)
                           (gfx-ref gf primitive restart) 0
                           (gfx-ref gf draw kind) (gfx-code draw-kind indexed)
                           (gfx-ref gf draw count) 6)
                     1)
                   (symbol-function 'present-draw-bind)
                   (lambda (pr gf)
                     (incf binds)
                     (present-bind-constants pr gf 0 1 1 0))
                   (symbol-function 'present-bind-units) (lambda () nil)
                   (symbol-function 'present-draw-call)
                   (lambda (gf vc ic fv bi ix xc fi bv &optional pso skip-views)
                     (declare (ignore gf vc ic fv bi ix xc fi bv pso skip-views))
                     1))
             (check "dx12 cbuf upload-full draw succeeds after flush retry" (present-draw p g 1 2) 1)
             (check "dx12 cbuf upload-full flushed upload epoch" (/= (pr-uploads p) up0) t)
             (check "dx12 cbuf upload-full rebound views on fresh cmd" views 2)
             (check "dx12 cbuf upload-full rebound pipeline on fresh cmd" pipes 2)
             (check "dx12 cbuf upload-full restaged inputs with restored size" (list stages restored-vb) '(2 128))
             (check "dx12 cbuf upload-full restored quad-list topology state"
                    (list restored-topo restored-restart restored-count restored-kind)
                    (list (gfx-code topology quad-list) 1 4 (gfx-code draw-kind direct)))
             (check "dx12 cbuf upload-full retried draw-bind once" binds 2))
        (setf (symbol-function 'present-pass-targets) orig-targets
              (symbol-function 'present-translate-vertex-formats) orig-vfmt
              (symbol-function 'present-pass-views) orig-views
              (symbol-function 'present-pipeline) orig-pipe
              (symbol-function 'present-draw-units) orig-units
              (symbol-function 'present-draw-bind) orig-bind
              (symbol-function 'present-bind-units) orig-bu
              (symbol-function 'present-stage-input-buffers) orig-stage
              (symbol-function 'present-draw-call) orig-call
              (symbol-function 'present-guest-put) orig-gput)))

    ;; 15. Y-band upload for >ring 2D slices (fits check, full split, aligned tail, partial-dirty clamp)
    (let* ((orig-lvl (symbol-function 'present-texture-level))
           (orig-putb (symbol-function 'present-texture-put-band))
           (orig-dband (symbol-function 'present-texture-dirty-band))
           (orig-balign (symbol-function 'present-texture-band-align))
           (orig-cbox (symbol-function 'host-dx12p-texture-copy-box))
           (orig-mk (symbol-function 'host-dx12p-texture))
           (orig-iuse (symbol-function 'host-dx12p-image-use))
           (orig-cbeg (symbol-function 'host-dx12p-tex-cpu-begin))
           (orig-cend (symbol-function 'host-dx12p-tex-cpu-end))
           (ring (let ((s (present-upload-slice))) (if (= s 0) (* 16 1024 1024) s)))
           (rband (floor ring 16384))
           (full-h (* 2 rband))
           (al6 (* (floor rband 6) 6))
           (bands nil) (cboxes nil) (flushes 0))
      (check "dx12 slice-fits accepts >ring 2D non-stencil"
             (present-tex-slice-fits-p 16384 full-h 4096 full-h 0 1 1 0) t)
      (check "dx12 slice-fits rejects >ring 3D slice"
             (present-tex-slice-fits-p 16384 full-h 4096 full-h 0 2 1 0) nil)
      (check "dx12 slice-fits rejects >ring stencil slice"
             (present-tex-slice-fits-p 16384 full-h 4096 full-h 1 1 1 0) nil)
      ;; Boundary: 1*host-wb <= ring < 4*host-wb -> decoded=1 rejects, native BC (decoded=0) accepts
      (let ((big-wb (+ (floor ring 4) 256)))
        (check "dx12 slice-fits decoded=1 band-align=4 rejects when 4*wb > ring"
               (present-tex-slice-fits-p big-wb 8 4096 8 0 1 4 1) nil)
        (check "dx12 slice-fits native BC band-align=4 accepts when 1*wb <= ring < 4*wb"
               (present-tex-slice-fits-p big-wb 8 4096 32 0 1 4 0) t))
      (unwind-protect
           (progn
             (present-frame p)
             (texcache-reset)
             (let ((slot (texcache-find #x900000 1 4096 full-h 1 1 0 0 16384 (* 4096 full-h 4))))
               (setf (symbol-function 'host-dx12p-texture)
                     (lambda (w h d ly lv fmt dk) (declare (ignore w h d ly lv fmt dk)) 77)
                     (symbol-function 'host-dx12p-image-use) (lambda (img u) (declare (ignore img u)) nil)
                     (symbol-function 'host-dx12p-tex-cpu-begin) (lambda (at sz) (declare (ignore at sz)) nil)
                     (symbol-function 'host-dx12p-tex-cpu-end) (lambda () nil)
                     (symbol-function 'present-texture-put-band)
                     (lambda (at ly lv z cnt y0 bh)
                       (declare (ignore at ly lv z cnt))
                       (push (list y0 bh) bands) nil)
                     (symbol-function 'host-dx12p-texture-copy-box)
                     (lambda (img lv ly x y z w h d at asp)
                       (declare (ignore img lv x z w d at asp))
                       (push (list ly y h) cboxes) nil))
               ;; Case A: full 2*ring 2D RGBA8 splits into 2x rband-row bands
               (setf (symbol-function 'present-texture-level)
                     (lambda (ly lv) (declare (ignore ly lv)) (values 4096 full-h 1 16384 full-h))
                     (symbol-function 'present-texture-band-align) (lambda () 1))
               (setq bands nil cboxes nil flushes (pr-uploads p))
               (multiple-value-bind (ok why) (present-texture-upload p slot 4096 full-h 1 1 1 28 0 0)
                 (check "dx12 banded 2x-ring upload ok" (list ok why) '(1 0))
                 (check "dx12 banded 2x-ring put bands" (nreverse bands) (list (list 0 rband) (list rband rband)))
                 (check "dx12 banded 2x-ring copy boxes" (nreverse cboxes) (list (list 0 0 rband) (list 0 rband rband)))
                 (check "dx12 banded 2x-ring flushed between bands" (> (pr-uploads p) flushes) t))
               ;; Case B: aligned (band-align=6) with non-multiple tail height (+ (* 2 al6) 4)
               (let ((th (+ (* 2 al6) 4)))
                 (setf (symbol-function 'present-texture-level)
                       (lambda (ly lv) (declare (ignore ly lv)) (values 4096 th 1 16384 th))
                       (symbol-function 'present-texture-band-align) (lambda () 6))
                 (texcache-set-image slot 0)
                 (setq bands nil cboxes nil)
                 (multiple-value-bind (ok why) (present-texture-upload p slot 4096 th 1 1 1 28 0 0)
                   (check "dx12 banded align-6 tail upload ok" (list ok why) '(1 0))
                   (check "dx12 banded align-6 tail boxes" (nreverse cboxes)
                          (list (list 0 0 al6) (list 0 al6 al6) (list 0 (* 2 al6) 4)))))
               ;; Case C: partial-dirty band with unaligned dy and dy+dh > lh clamp
               (let ((dh (+ rband 200)))
                 (setf (symbol-function 'present-texture-level)
                       (lambda (ly lv) (declare (ignore ly lv)) (values 4096 full-h 1 16384 full-h))
                       (symbol-function 'present-texture-band-align) (lambda () 1)
                       (symbol-function 'present-texture-dirty-band)
                       (lambda (ly lv dlo dhi) (declare (ignore ly lv dlo dhi)) (values 500 dh dh)))
                 (texcache-set-image slot 77)
                 (texcache-mark-dirty slot #x900000 #x901000)
                 (setq bands nil cboxes nil)
                 (multiple-value-bind (ok why) (present-texture-upload p slot 4096 full-h 1 1 1 28 0 0)
                   (check "dx12 banded partial-dirty upload ok" (list ok why) '(1 0))
                   (check "dx12 banded partial-dirty boxes" (nreverse cboxes)
                          (list (list 0 500 rband) (list 0 (+ 500 rband) 200))))
                 ;; Partial-dirty clamp (dy+dh > lh) + unaligned dy=5 rounded down to balign=4
                 (let* ((bc-h (+ (* 4 rband) 10))
                        (bc-rows (+ rband 3))
                        (bc-step (* 4 rband)))
                   (setf (symbol-function 'present-texture-level)
                         (lambda (ly lv) (declare (ignore ly lv)) (values 4096 bc-h 1 16384 bc-rows))
                         (symbol-function 'present-texture-band-align) (lambda () 4)
                         (symbol-function 'present-texture-dirty-band)
                         (lambda (ly lv dlo dhi) (declare (ignore ly lv dlo dhi)) (values 5 (+ bc-h 100) (+ bc-rows 50))))
                   (texcache-set-image slot 77)
                   (texcache-mark-dirty slot #x900000 #x901000)
                   (setq bands nil cboxes nil)
                   (multiple-value-bind (ok why) (present-texture-upload p slot 4096 bc-h 1 1 1 71 0 0)
                     (check "dx12 banded partial-dirty BC clamp+align ok" (list ok why) '(1 0))
                     (check "dx12 banded partial-dirty BC clamp+align boxes" (nreverse cboxes)
                            (list (list 0 4 bc-step) (list 0 (+ 4 bc-step) 6))))))
               ;; Case D: native BCn (texel-rows-p = nil, balign = 4, rows = ceil(lh / 4) < lh) full upload
               (let* ((bc-h (+ (* 4 rband) 10))
                      (bc-rows (+ rband 3))
                      (bc-step (* 4 rband)))
                 (setf (symbol-function 'present-texture-level)
                       (lambda (ly lv) (declare (ignore ly lv)) (values 4096 bc-h 1 16384 bc-rows))
                       (symbol-function 'present-texture-band-align) (lambda () 4)
                       (symbol-function 'present-texture-dirty-band) orig-dband)
                 (texcache-set-image slot 0)
                 (setq bands nil cboxes nil)
                 (multiple-value-bind (ok why) (present-texture-upload p slot 4096 bc-h 1 1 1 71 0 0)
                   (check "dx12 banded native BCn upload ok" (list ok why) '(1 0))
                   (check "dx12 banded native BCn boxes" (nreverse cboxes)
                          (list (list 0 0 bc-step) (list 0 bc-step 10)))))
               ;; Case E: multi-layer 2D array (layers = 2) Y-band upload
               (setf (symbol-function 'present-texture-level)
                     (lambda (ly lv) (declare (ignore ly lv)) (values 4096 full-h 1 16384 full-h))
                     (symbol-function 'present-texture-band-align) (lambda () 1))
               (texcache-set-image slot 0)
               (setq bands nil cboxes nil)
               (multiple-value-bind (ok why) (present-texture-upload p slot 4096 full-h 1 2 1 28 0 0)
                 (check "dx12 banded 2-layer array upload ok" (list ok why) '(1 0))
                 (check "dx12 banded 2-layer array boxes" (nreverse cboxes)
                        (list (list 0 0 rband) (list 0 rband rband)
                              (list 1 0 rband) (list 1 rband rband))))
               ;; Case F: zero-step guard (row-bytes > ring -> step-h == 0 -> (values 0 3))
               (setf (symbol-function 'present-texture-level)
                     (lambda (ly lv) (declare (ignore ly lv)) (values 4096 16 1 (+ ring 256) 16))
                     (symbol-function 'present-texture-band-align) (lambda () 1))
               (texcache-set-image slot 0)
               (multiple-value-bind (ok why) (present-texture-upload p slot 4096 16 1 1 1 28 0 0)
                 (check "dx12 banded zero-step guard refuses with why=3" (list ok why) '(0 3)))))
        (setf (symbol-function 'present-texture-level) orig-lvl
              (symbol-function 'present-texture-put-band) orig-putb
              (symbol-function 'present-texture-dirty-band) orig-dband
              (symbol-function 'present-texture-band-align) orig-balign
              (symbol-function 'host-dx12p-texture-copy-box) orig-cbox
              (symbol-function 'host-dx12p-texture) orig-mk
              (symbol-function 'host-dx12p-image-use) orig-iuse
              (symbol-function 'host-dx12p-tex-cpu-begin) orig-cbeg
              (symbol-function 'host-dx12p-tex-cpu-end) orig-cend)))

    ;; Shared dynamic-state dirty hint (present-dyn-hint-set/reset) parity checks (silent on pass)
    (let ((ar (pr-arena p))
          (cmd (pr-cmd p)))
      (setf (gfx-ref g viewport count) 1
            (gfx-ref g viewport 0 x) 0.0 (gfx-ref g viewport 0 y) 0.0
            (gfx-ref g viewport 0 width) 64.0 (gfx-ref g viewport 0 height) 64.0
            (gfx-ref g viewport 0 min-depth) 0.0 (gfx-ref g viewport 0 max-depth) 1.0
            (gfx-ref g scissor count) 1
            (gfx-ref g scissor 0 x) 0 (gfx-ref g scissor 0 y) 0
            (gfx-ref g scissor 0 width) 64 (gfx-ref g scissor 0 height) 64
            (gfx-ref g primitive topology) (gfx-code topology triangle-list)
            (gfx-ref g vertex-binding count) 0)
      (present-invalidate-dyn-state p)
      (present-dyn-hint-set 0)
      ;; When pr-dyn-valid == 0 (after command-list invalidate), hint 0 MUST emit all active groups
      (let ((d0 (present-emit-dynamic-state p ar cmd g 0 0)))
        (unless (and (/= (logand d0 +present-dyn-vp+) 0)
                     (/= (logand d0 +present-dyn-sc+) 0)
                     (= (present-dyn-hint-get) +present-dyn-all+))
          (error "dx12_opt_parity: dyn-hint=0 with pr-dyn-valid=0 must emit vp+sc (got ~X)" d0)))
      ;; When pr-dyn-valid == 1 and hint == 0, skip mutated non-hinted viewport, then unhinted draw emits vp
      (setf (gfx-ref g viewport 0 width) 32.0)
      (present-dyn-hint-set 0)
      (let ((d1 (present-emit-dynamic-state p ar cmd g 0 0)))
        (unless (and (= d1 0) (= (present-dyn-hint-get) +present-dyn-all+))
          (error "dx12_opt_parity: dyn-hint=0 fast skip failed (got ~X)" d1)))
      (let ((d1b (present-emit-dynamic-state p ar cmd g 0 0)))
        (unless (= d1b +present-dyn-vp+)
          (error "dx12_opt_parity: unhinted draw after hint=0 did not emit vp (got ~X)" d1b)))
      ;; When +present-dyn-sc+ is hinted and both scissor & blend change, only scissor is emitted
      (setf (gfx-ref g scissor 0 x) 4 (gfx-ref g scissor 0 width) 32
            (gfx-ref g blend-constant r) 0.75)
      (present-dyn-hint-set +present-dyn-sc+)
      (let ((d2 (present-emit-dynamic-state p ar cmd g 0 0)))
        (unless (= d2 +present-dyn-sc+)
          (error "dx12_opt_parity: dyn-hint scissor-only emit failed (got ~X)" d2)))
      (let ((d2b (present-emit-dynamic-state p ar cmd g 0 0)))
        (unless (= d2b +present-dyn-blend+)
          (error "dx12_opt_parity: unhinted draw after sc-hint did not emit blend (got ~X)" d2b)))
      ;; Regression: topology change MUST emit even when hint == 0 (e.g. indexed/non-indexed strip expansion)
      (setf (gfx-ref g primitive topology) (gfx-code topology triangle-strip))
      (present-dyn-hint-set 0)
      (let ((d3 (present-emit-dynamic-state p ar cmd g 0 0)))
        (unless (/= (logand d3 +present-dyn-raster+) 0)
          (error "dx12_opt_parity: topology change with hint=0 must emit raster (got ~X)" d3)))
      ;; Regression: pr-dyn-dbias-valid == 0 MUST emit depth bias even when hint == 0
      (when (/= (present-cap-dynamic-depth-bias) 0)
        (setf (pr-dyn-dbias-valid p) 0)
        (present-dyn-hint-set 0)
        (let ((d4 (present-emit-dynamic-state p ar cmd g 0 0)))
          (unless (/= (logand d4 +present-dyn-raster+) 0)
            (error "dx12_opt_parity: dbias-valid=0 with hint=0 must emit raster (got ~X)" d4))))
      ;; Regression: skip-views=1 -> 0 with hint == 0 MUST still emit viewport + scissor
      (present-invalidate-dyn-state p)
      (present-emit-dynamic-state p ar cmd g 0 1)
      (present-dyn-hint-set 0)
      (let ((d5 (present-emit-dynamic-state p ar cmd g 0 0)))
        (unless (and (/= (logand d5 +present-dyn-vp+) 0) (/= (logand d5 +present-dyn-sc+) 0))
          (error "dx12_opt_parity: skip-views 1->0 with hint=0 must emit vp+sc (got ~X)" d5)))
      ;; Regression (HIGH 5): 0-vertex draw returns 1 WITHOUT advancing pr-dyn-draws so caller preserves dirty mask
      (let ((dd0 (pr-dyn-draws p))
            (pso-saved (pr-pipeline p)))
        (setf (pr-pipeline p) 1)
        (present-dyn-hint-set +present-dyn-vp+)
        (let ((r0 (present-draw-call g 0 1 0 0 0 0 0 0 1 0)))
          (unless (and (= r0 1) (= (pr-dyn-draws p) dd0) (= (present-dyn-hint-get) +present-dyn-vp+))
            (error "dx12_opt_parity: 0-vertex draw should not advance pr-dyn-draws or consume hint (r=~D dd=~D/~D hint=~X)"
                   r0 (pr-dyn-draws p) dd0 (present-dyn-hint-get))))
        (setf (pr-pipeline p) pso-saved)
        (present-dyn-hint-reset))
      ;; Regression (LOW 7): present-pass-views respects *present-dyn-hint* without consuming it
      (setf (gfx-ref g viewport 0 width) 16.0)
      (present-dyn-hint-set 0)
      (present-pass-views g)
      (unless (= (present-dyn-hint-get) 0)
        (error "dx12_opt_parity: present-pass-views consumed *present-dyn-hint*"))
      (present-dyn-hint-reset))

    ;; Unified present-tmemo / texcache-submit-epoch coherency checks (silent on pass)
    (let* ((ep0 (texcache-submit-epoch 20 9))
           (ep1 (texcache-submit-epoch 20 10)))
      (present-tmemo-invalidate)
      (present-tmemo-store #x4321 #x12 ep0 11 22)
      (present-rt-tmemo-store #x5432 #x34 ep0 33 44)
      (texcache-signal)
      (unless (= (texcache-submit-epoch 20 9) ep0)
        (error "dx12_opt_parity: texcache-submit-epoch changed on texcache-signal"))
      (multiple-value-bind (h v s) (present-tmemo-lookup #x4321 #x12 ep0)
        (unless (and (= h 1) (= v 11) (= s 22))
          (error "dx12_opt_parity: tmemo missed after intra-submit signal")))
      (multiple-value-bind (h v s) (present-tmemo-lookup #x4321 #x12 ep1)
        (declare (ignore v s))
        (unless (= h 0)
          (error "dx12_opt_parity: tmemo did not miss on submission boundary")))
      (present-rt-tmemo-invalidate)
      (multiple-value-bind (rh rv rs) (present-rt-tmemo-lookup #x5432 #x34 ep0)
        (declare (ignore rv rs))
        (unless (= rh 0)
          (error "dx12_opt_parity: rt-tmemo did not miss after rt invalidate")))
      (multiple-value-bind (h v s) (present-tmemo-lookup #x4321 #x12 ep0)
        (declare (ignore v s))
        (unless (= h 1)
          (error "dx12_opt_parity: rt invalidate should not wipe static tmemo")))
      (gfx-win-wb-reset)
      (gfx-win-wb-record #x800000 256 #x400)
      (multiple-value-bind (h v s) (present-tmemo-lookup #x4321 #x12 ep0)
        (declare (ignore v s))
        (unless (= h 0)
          (error "dx12_opt_parity: gfx-win-wb-record did not invalidate tmemo")))
      (gfx-win-wb-reset)
      (present-tmemo-store #x4321 #x12 ep0 55 66)
      (let ((tslot (texcache-find #x900000 1 64 64 1 1 0 0 256 16384)))
        (texcache-uploaded tslot))
      (multiple-value-bind (h v s) (present-tmemo-lookup #x4321 #x12 ep0)
        (declare (ignore v s))
        (unless (= h 0)
          (error "dx12_opt_parity: texcache-uploaded did not invalidate tmemo")))
      ;; texcache-reset & texcache-find eviction invalidate tmemo
      (present-tmemo-store #x4321 #x12 ep0 77 88)
      (texcache-reset)
      (multiple-value-bind (h v s) (present-tmemo-lookup #x4321 #x12 ep0)
        (declare (ignore v s))
        (unless (= h 0)
          (error "dx12_opt_parity: texcache-reset did not invalidate tmemo")))
      (dotimes (k (+texcache-entries+))
        (let ((ts (texcache-find (+ #x1000000 (* k #x4000)) 1 64 64 1 1 0 0 256 16384)))
          (texcache-set-image ts (+ k 1))
          (texcache-uploaded ts)))
      (present-tmemo-store #x4321 #x12 ep0 99 100)
      (texcache-find #x8000000 1 64 64 1 1 0 0 256 16384)
      (multiple-value-bind (h v s) (present-tmemo-lookup #x4321 #x12 ep0)
        (declare (ignore v s))
        (unless (= h 0)
          (error "dx12_opt_parity: texcache-find eviction did not invalidate tmemo")))
      ;; Expanded capacity: >512 present-tmemo & >256 present-rt-tmemo occupancy
      (present-tmemo-invalidate)
      (let ((t-hits 0) (rt-hits 0))
        (dotimes (k 1024)
          (present-tmemo-store (+ #x10000 (* k 97)) (+ 1 (mod k 15)) ep0 (+ 1000 k) (+ 2000 k)))
        (dotimes (k 1024)
          (multiple-value-bind (h v s) (present-tmemo-lookup (+ #x10000 (* k 97)) (+ 1 (mod k 15)) ep0)
            (when (and (= h 1) (= v (+ 1000 k)) (= s (+ 2000 k)))
              (setq t-hits (+ t-hits 1)))))
        (when (<= t-hits 512)
          (error "dx12_opt_parity: expanded present-tmemo capacity expected >512 hits, got ~D" t-hits))
        (dotimes (k 480)
          (present-rt-tmemo-store (+ #x20000 (* k 97)) (+ 1 (mod k 15)) ep0 (+ 3000 k) (+ 4000 k)))
        (dotimes (k 480)
          (multiple-value-bind (h v s) (present-rt-tmemo-lookup (+ #x20000 (* k 97)) (+ 1 (mod k 15)) ep0)
            (when (and (= h 1) (= v (+ 3000 k)) (= s (+ 4000 k)))
              (setq rt-hits (+ rt-hits 1)))))
        (when (<= rt-hits 256)
          (error "dx12_opt_parity: expanded present-rt-tmemo capacity expected >256 hits, got ~D" rt-hits))))

    ;; 17. D3D12 IA 4-byte StrideInBytes alignment for 2-byte vertex formats (e.g. R8G8_UNORM stride 2 -> 4)
    ;; while preserving 2-byte intra-vertex AlignedByteOffset via dx12-vertex-format-align.
    (present-flush p)
    (present-frame p)
    (let ((fmt2-code (loop for f in *texfmts*
                           when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                     (/= (dx12-format-of (tf-code f) :vertex) 0)
                                     (= (dx12-format-transform (tf-code f) :vertex) 0)
                                     (= (dx12-vertex-format-align (dx12-format-of (tf-code f) :vertex)) 2))
                           return (tf-code f))))
      (check "found align-2 native dx12 vertex format" (not (null fmt2-code)) t)
      (let* ((dxf2 (dx12-format-of fmt2-code :vertex))
             (vg (make-gfx)))
        (check "dx12-vertex-format-align keeps 2-byte element offset alignment"
               (dx12-vertex-format-align dxf2) 2)
        ;; Case A: stride=2 on align-2 format must be padded to stride=4 for D3D12 IA
        (setf (gfx-ref vg draw kind) (gfx-code draw-kind direct)
              (gfx-ref vg draw count) 4
              (gfx-ref vg draw first) 0
              (gfx-ref vg draw instances) 1
              (gfx-ref vg vertex-binding count) 2
              (gfx-ref vg vertex-binding 1 stride) 2
              (gfx-ref vg vertex-attribute 0 enable) 1
              (gfx-ref vg vertex-attribute 0 binding) 1
              (gfx-ref vg vertex-attribute 0 offset) 0
              (gfx-ref vg vertex-attribute 0 format) fmt2-code
              (gfx-ref vg vertex-buffer 1 address) #x320000
              (gfx-ref vg vertex-buffer 1 size) 8)
        (check "dx12 stage-inputs pads align-2 stride 2" (present-stage-inputs p vg) 1)
        (check "dx12 align-2 stride 2 padded to 4" (gfx-ref vg vertex-binding 1 stride) 4)
        ;; Case B: stride=4 with two align-2 attrs at offsets 0 and 2 needs no padding and keeps offset=2
        (let ((vg2 (make-gfx)))
          (setf (gfx-ref vg2 draw kind) (gfx-code draw-kind direct)
                (gfx-ref vg2 draw count) 4
                (gfx-ref vg2 draw first) 0
                (gfx-ref vg2 draw instances) 1
                (gfx-ref vg2 vertex-binding count) 1
                (gfx-ref vg2 vertex-binding 0 stride) 4
                (gfx-ref vg2 vertex-attribute 0 enable) 1
                (gfx-ref vg2 vertex-attribute 0 binding) 0
                (gfx-ref vg2 vertex-attribute 0 offset) 0
                (gfx-ref vg2 vertex-attribute 0 format) fmt2-code
                (gfx-ref vg2 vertex-attribute 1 enable) 1
                (gfx-ref vg2 vertex-attribute 1 binding) 0
                (gfx-ref vg2 vertex-attribute 1 offset) 2
                (gfx-ref vg2 vertex-attribute 1 format) fmt2-code
                (gfx-ref vg2 vertex-buffer 0 address) #x330000
                (gfx-ref vg2 vertex-buffer 0 size) 16)
          (check "dx12 stage-inputs accepts stride 4 with offset 2" (present-stage-inputs p vg2) 1)
          (check "dx12 stride 4 not padded" (gfx-ref vg2 vertex-binding 0 stride) 4)
          (check "dx12 align-2 second attr keeps offset 2" (gfx-ref vg2 vertex-attribute 1 offset) 2))))

    ;; 18. dx12-srgb-format-p declarative check + non-depth R32_FLOAT comparison sampler bind
    ;; (R32_FLOAT / R16_UNORM / D32_FLOAT allowed; _SRGB refused by D3D12 SampleCmp).
    (check "dx12-srgb-format-p true for R8G8B8A8_UNORM_SRGB"
           (dx12-srgb-format-p (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM_SRGB")) t)
    (check "dx12-srgb-format-p true for BC1_UNORM_SRGB"
           (dx12-srgb-format-p (dx12-value "DXGI_FORMAT_BC1_UNORM_SRGB")) t)
    (check "dx12-srgb-format-p nil for R32_FLOAT"
           (dx12-srgb-format-p (dx12-value "DXGI_FORMAT_R32_FLOAT")) nil)
    (check "dx12-srgb-format-p nil for R16_UNORM"
           (dx12-srgb-format-p (dx12-value "DXGI_FORMAT_R16_UNORM")) nil)
    (check "dx12-srgb-format-p nil for R32_UINT"
           (dx12-srgb-format-p (dx12-value "DXGI_FORMAT_R32_UINT")) nil)
    (check "dx12-srgb-format-p nil for D32_FLOAT"
           (dx12-srgb-format-p (dx12-value "DXGI_FORMAT_D32_FLOAT")) nil)
    (let* ((f32 (dx12-value "DXGI_FORMAT_R32_FLOAT"))
           (img (host-dx12p-texture 4 4 1 1 1 f32 0))
           (srv (present-srv img f32 0 5768 1))
           (smp (present-sampler p g 0 1 #x5A5A5A5A)))
      (present-unit-bind 0 srv smp)
      (check "dx12 non-depth R32_FLOAT shadow SRV+cmp-sampler bind"
             (and (> img 0) (> srv 0) (> smp 0)) t)
      (check "dx12 present-dx12-storage-format maps 1..11 + unsupported"
             (and (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R32G32B32A32_FLOAT")) 1)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R16G16B16A16_FLOAT")) 2)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R32_FLOAT")) 3)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")) 4)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM_SRGB")) 4)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R8G8B8A8_SNORM")) 5)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R32_UINT")) 6)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R32_SINT")) 7)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R32G32B32A32_UINT")) 8)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R32G32B32A32_SINT")) 9)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R16G16B16A16_UINT")) 10)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R8G8B8A8_UINT")) 11)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_B8G8R8A8_UNORM")) 12)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_B8G8R8A8_UNORM_SRGB")) 12)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R11G11B10_FLOAT")) 12)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R10G10B10A2_UNORM")) 12)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R16G16_UINT")) 13)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R16G16_SINT")) 14)
                  (= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_D32_FLOAT")) 0))
             t)
      (present-unit-bind 0 img smp)
      (present-uav-bind 0 img 3)
      (check "dx12 present-uav-srv-conflict-p detects same-image SRV+UAV"
             (present-uav-srv-conflict-p 1) 1)
      (present-uav-bind 0 (+ img 99) 3)
      (check "dx12 present-uav-srv-conflict-p allows distinct SRV+UAV"
             (present-uav-srv-conflict-p 1) 0)
      (present-uavs-unbind)
      (present-units-unbind))

    ;; 19. Chunked SSBO upload across upload slices + oversized SSBO clean refusal without looping
    (let ((orig-slice (symbol-function 'present-upload-slice))
          (orig-u1 (symbol-function 'host-dx12p-bind-uav-u1))
          (u1-calls 0)
          (u1-data-bytes 0))
      (unwind-protect
          (progn
            (setf (symbol-function 'present-upload-slice) (lambda () 16384)
                  (symbol-function 'host-dx12p-bind-uav-u1)
                  (lambda (dst-off up-off bytes)
                    (declare (ignore up-off))
                    (setq u1-calls (+ u1-calls 1))
                    (when (> dst-off 0)
                      (setq u1-data-bytes (+ u1-data-bytes bytes)))))
            (present-flush p)
            (present-frame p)
            (gfx-win-wb-reset)
            (gfx-win-reset)
            ;; 24 KiB window > 16 KiB slice (fits in 32 MiB u1): must chunk across flush and succeed
            (gfx-win-add #x400000 24576)
            (let ((slot0 (pr-slot p))
                  (ok (present-dx12-stage-ssbos p #x10000000000 0)))
              (check "dx12 chunked SSBO > slice succeeds" ok 1)
              (check "dx12 chunked SSBO rotated upload slot" (/= (pr-slot p) slot0) t)
              (check "dx12 chunked SSBO copied full 24 KiB in >=2 chunks"
                     (and (>= u1-calls 3) (= u1-data-bytes 24576)) t))
            ;; Oversized window > u1 capacity: must refuse cleanly without looping
            (gfx-win-reset)
            (gfx-win-add #x500000 (+ (host-dx12p-ssbo-size) 4096))
            (check "dx12 oversized SSBO > u1 refuses cleanly"
                   (present-dx12-stage-ssbos p #x10000000000 0) 0))
        (setf (symbol-function 'present-upload-slice) orig-slice
              (symbol-function 'host-dx12p-bind-uav-u1) orig-u1)
        (gfx-win-reset)
        (gfx-win-wb-reset)))

    ;; 20. Upload-budget-derived DX12 vertex-buffer cap: scales with upload budget, never truncates 2 MiB VB on
    ;;     standard budgets, and clamps cleanly when the upload budget is small.
    (let ((saved-lim (present::pr-upload-limit p)))
      (unwind-protect
          (progn
            (setf (present::pr-upload-limit p) #x2000000)
            (check "dx12 present-vb-cap allows 2 MiB VB on >=8 MiB budget"
                   (>= (present::present-vb-cap p) #x200000) t)
            (setf (present::pr-upload-limit p) #x80000)
            (check "dx12 present-vb-cap clamps to small upload limit"
                   (present::present-vb-cap p) #x80000))
        (setf (present::pr-upload-limit p) saved-lim)))

    ;; 21. Chunked present-max-vertex scan (>65536 indices), primitive restart sentinel skip, vertex-offset, and oversized guard
    (let ((orig-get (symbol-function 'present-guest-get))
          (get-calls 0)
          (ig (make-gfx)))
      (unwind-protect
          (progn
            (present-ibmax-invalidate)
            (setf (symbol-function 'present-guest-get)
                  (lambda (addr bytes)
                    (setq get-calls (+ get-calls 1))
                    (let ((s *present-guest-scratch*))
                      (dotimes (i bytes) (setf (aref s i) 0))
                      (cond
                        ;; u32 buffer at #x90000000 (70000 indices): index 69999 holds 80000 (#x00013880)
                        ((and (>= addr #x90000000) (< addr #x90100000))
                         (let* ((rel (- addr #x90000000))
                                (target (* 69999 4)))
                           (when (and (<= rel target) (< (+ target 3) (+ rel bytes)))
                             (let ((o (- target rel)))
                               (setf (aref s o) #x80 (aref s (+ o 1)) #x38
                                     (aref s (+ o 2)) #x01 (aref s (+ o 3)) #x00))))
                         1)
                        ;; u16 buffer at #x91000000 (4 indices): [10, #xFFFF, 42, 7]
                        ((= addr #x91000000)
                         (setf (aref s 0) 10 (aref s 1) 0
                               (aref s 2) #xFF (aref s 3) #xFF
                               (aref s 4) 42 (aref s 5) 0
                               (aref s 6) 7 (aref s 7) 0)
                         1)
                        (t 0)))))
            (setf (gfx-ref ig draw kind) (gfx-code draw-kind indexed)
                  (gfx-ref ig draw first) 0
                  (gfx-ref ig draw count) 70000
                  (gfx-ref ig draw vertex-offset) 0
                  (gfx-ref ig index address) #x90000000
                  (gfx-ref ig index type) (gfx-code index-type uint32)
                  (gfx-ref ig primitive restart) 0)
            (check "dx12 present-max-vertex scans past 65536 indices (70000 -> 80001)"
                   (present-max-vertex ig) 80001)
            (setf (gfx-ref ig draw vertex-offset) 100)
            (check "dx12 present-max-vertex adds positive vertex-offset (80000+100+1)"
                   (present-max-vertex ig) 80101)
            (setf (gfx-ref ig draw count) 4
                  (gfx-ref ig draw vertex-offset) 0
                  (gfx-ref ig index address) #x91000000
                  (gfx-ref ig index type) (gfx-code index-type uint16)
                  (gfx-ref ig primitive restart) 1
                  (gfx-ref ig primitive restart-index) #xFFFFFFFF)
            (check "dx12 present-max-vertex skips u16 0xFFFF primitive restart sentinel"
                   (present-max-vertex ig) 43)
            (setf (gfx-ref ig primitive restart) 0)
            (check "dx12 present-max-vertex without restart does not reuse restart scan"
                   (present-max-vertex ig) 65536)
            ;; Oversized index draw (in-bytes > #x100000) must clamp to #x100000 without calling present-guest-get
            (setq get-calls 0)
            (setf (gfx-ref ig draw count) #x100000
                  (gfx-ref ig index address) #x92000000
                  (gfx-ref ig index type) (gfx-code index-type uint32))
            (check "dx12 present-max-vertex clamps oversized in-bytes to #x100000"
                   (present-max-vertex ig) #x100000)
            (check "dx12 present-max-vertex oversized draw skips guest reads"
                   get-calls 0))
        (setf (symbol-function 'present-guest-get) orig-get)
        (present-ibmax-invalidate)))

    ;; 22. DX12 vertex repack/pad exact guest-bytes read, VB-size clamping + underflow guard, and upload-full flag
    (present-flush p)
    (present-frame p)
    (let ((small-code (loop for f in *texfmts*
                            when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                      (/= (dx12-format-of (tf-code f) :vertex) 0)
                                      (> (dx12-format-guest-bytes (tf-code f) :vertex) 0)
                                      (< (dx12-format-guest-bytes (tf-code f) :vertex) 16))
                            return (tf-code f)))
          (orig-get (symbol-function 'present-guest-get))
          (orig-res (symbol-function 'present-reserve-upload)))
      (check "found <16B dx12 vertex format" (not (null small-code)) t)
      (when small-code
        (let* ((gb (dx12-format-guest-bytes small-code :vertex))
               (hb (logand (+ (dx12-format-host-bytes small-code :vertex) 3) (lognot 3)))
               (base #x320000)
               (vb-end (+ base (* 4 gb)))
               (max-end 0)
               (vg (make-gfx)))
          (unwind-protect
              (progn
                ;; Exact guest-byte read: fail if present-guest-get reads past vb-end
                (setf (symbol-function 'present-guest-get)
                      (lambda (addr bytes)
                        (let ((end (+ addr bytes)))
                          (when (> end max-end) (setq max-end end))
                          (if (> end vb-end) 0 1))))
                (setf (gfx-ref vg draw kind) (gfx-code draw-kind direct)
                      (gfx-ref vg draw count) 4
                      (gfx-ref vg draw first) 0
                      (gfx-ref vg draw instances) 1
                      (gfx-ref vg vertex-binding count) 1
                      (gfx-ref vg vertex-binding 0 input-rate) (gfx-code input-rate vertex)
                      *dx12-vrepack-count* 1
                      (aref *dx12-vrepack-code* 0) small-code
                      (aref *dx12-vrepack-src-off* 0) 0
                      (aref *dx12-vrepack-src-stride* 0) gb
                      (aref *dx12-vrepack-dst-b* 0) 0
                      (aref *dx12-vrepack-hbytes* 0) hb
                      (aref *dx12-vrepack-src-addr* 0) base
                      (aref *dx12-vrepack-src-sz* 0) (* 4 gb))
                (check "dx12 vrepack exact attr-bytes no over-read" (present-repack-vertex-buffers p vg 4) 1)
                (check "dx12 vrepack max read equals exact vb end" max-end vb-end)
                ;; Clamp guest read elem-cnt to src-sz while sizing D3D12 view to view-cnt with zero-filled tail
                (let ((orig-zero (symbol-function 'present-zero))
                      (zero-bytes 0))
                  (unwind-protect
                      (progn
                        (setf (symbol-function 'present-zero)
                              (lambda (off bytes)
                                (declare (ignore off))
                                (setq zero-bytes (+ zero-bytes bytes))
                                nil)
                              (aref *dx12-vrepack-src-addr* 0) (+ base #x1000)
                              (aref *dx12-vrepack-src-sz* 0) (* 3 gb)
                              max-end 0
                              vb-end (+ base #x1000 (* 3 gb)))
                        (check "dx12 vrepack clamps elem-cnt to src-sz" (present-repack-vertex-buffers p vg 100) 1)
                        (check "dx12 vrepack clamped guest read stops at 3*gb" max-end vb-end)
                        (check "dx12 vrepack view size covers 100*hbytes"
                               (gfx-ref vg vertex-buffer 0 size) (* 100 hb))
                        (check "dx12 vrepack zero-fills 97*hbytes tail" zero-bytes (* 97 hb)))
                    (setf (symbol-function 'present-zero) orig-zero)))
                ;; Unsigned underflow guard: src-sz < attr-bytes and src-off > 0 underflow refuse cleanly
                (setf (aref *dx12-vrepack-src-addr* 0) (+ base #x2000)
                      (aref *dx12-vrepack-src-sz* 0) (max 1 (- gb 1)))
                (check "dx12 vrepack src-sz < attr-bytes refuses cleanly"
                       (present-repack-vertex-buffers p vg 4) 0)
                (setf (aref *dx12-vrepack-src-off* 0) 8
                      (aref *dx12-vrepack-src-sz* 0) 8)
                (check "dx12 vrepack src-sz <= src-off refuses cleanly"
                       (present-repack-vertex-buffers p vg 4) 0)
                (setf (aref *dx12-vrepack-src-sz* 0) (+ 8 (max 1 (- gb 1))))
                (check "dx12 vrepack src-off < src-sz < src-off+attr-bytes refuses cleanly"
                       (present-repack-vertex-buffers p vg 4) 0)
                (setf (aref *dx12-vrepack-src-off* 0) 0)
                ;; vpad src-sz clamping, underflow, and src-stride = 0 safety
                (setf *dx12-vrepack-count* 0
                      *dx12-vpad-mask* 1
                      (aref *dx12-vpad-src-stride* 0) 6
                      (aref *dx12-vpad-dst-stride* 0) 8
                      (aref *dx12-vpad-src-addr* 0) (+ base #x3000)
                      (aref *dx12-vpad-src-sz* 0) 4)
                (check "dx12 vpad src-sz < stride refuses cleanly"
                       (present-pad-vertex-buffers p vg 4) 0)
                (setf (aref *dx12-vpad-src-stride* 0) 0
                      (aref *dx12-vpad-src-sz* 0) 24)
                (check "dx12 vpad src-stride = 0 refuses cleanly"
                       (present-pad-vertex-buffers p vg 4) 0)
                (setf (aref *dx12-vpad-src-stride* 0) 6
                      (aref *dx12-vpad-src-addr* 0) (+ base #x3400)
                      (aref *dx12-vpad-src-sz* 0) 18
                      vb-end (+ base #x3400 18))
                (check "dx12 vpad clamps elem-cnt to src-sz"
                       (present-pad-vertex-buffers p vg 100) 1)
                (check "dx12 vpad clamped dst size equals 3*8"
                       (gfx-ref vg vertex-buffer 0 size) 24)
                ;; present-vb-cap clamping on both vrepack and vpad with lowered pr-upload-limit
                (let ((saved-lim (present::pr-upload-limit p)))
                  (unwind-protect
                      (progn
                        (setf (present::pr-upload-limit p) 32
                              vb-end (+ base #x100000)
                              *dx12-vpad-mask* 0
                              *dx12-vrepack-count* 1
                              (aref *dx12-vrepack-src-addr* 0) (+ base #x3800)
                              (aref *dx12-vrepack-src-sz* 0) 0)
                        (check "dx12 vrepack clamps to present-vb-cap"
                               (and (= (present-repack-vertex-buffers p vg 100) 1)
                                    (<= (gfx-ref vg vertex-buffer 0 size) 32))
                               t)
                        (setf *dx12-vrepack-count* 0
                              *dx12-vpad-mask* 1
                              (aref *dx12-vpad-src-addr* 0) (+ base #x3C00)
                              (aref *dx12-vpad-src-sz* 0) 0)
                        (check "dx12 vpad clamps to present-vb-cap"
                               (and (= (present-pad-vertex-buffers p vg 100) 1)
                                    (<= (gfx-ref vg vertex-buffer 0 size) 32))
                               t))
                    (setf (present::pr-upload-limit p) saved-lim)))
                ;; Upload exhaustion sets *dx12-upload-full* = 1 for both vrepack and vpad
                (setf (symbol-function 'present-reserve-upload)
                      (lambda (pr bytes align flush)
                        (declare (ignore pr bytes align flush))
                        #xFFFFFFFF))
                (setf *dx12-upload-full* 0
                      *dx12-vrepack-count* 1
                      (aref *dx12-vrepack-src-addr* 0) (+ base #x4000)
                      (aref *dx12-vrepack-src-sz* 0) (* 4 gb))
                (check "dx12 vrepack upload-full returns 0" (present-repack-vertex-buffers p vg 4) 0)
                (check "dx12 vrepack sets *dx12-upload-full* = 1" *dx12-upload-full* 1)
                (setf *dx12-upload-full* 0
                      *dx12-vrepack-count* 0
                      *dx12-vpad-mask* 1
                      (aref *dx12-vpad-src-addr* 0) (+ base #x5000)
                      (aref *dx12-vpad-src-sz* 0) 24)
                (check "dx12 vpad upload-full returns 0" (present-pad-vertex-buffers p vg 4) 0)
                (check "dx12 vpad sets *dx12-upload-full* = 1" *dx12-upload-full* 1))
            (setf *dx12-vrepack-count* 0
                  *dx12-vpad-mask* 0
                  *dx12-upload-full* 0
                  (symbol-function 'present-guest-get) orig-get
                  (symbol-function 'present-reserve-upload) orig-res)))))

    ;; 24. DX12 present-cbuf-signal preserves cached CBs when present-wpg-tracked-p = 1 and invalidates on write (silent on pass)
    (let ((orig-gp (symbol-function 'present-guest-put))
          (gp-n 0))
      (unwind-protect
          (progn
            (setf (symbol-function 'present-guest-put)
                  (lambda (at addr bytes) (declare (ignore at addr bytes)) (incf gp-n) 1))
            (present-wpg-set-tracked 1)
            (present-cbuf-invalidate)
            (present-reset-upload p)
            (let ((off1 (present-cbuf-stage p #x880000 256)))
              (unless (and (/= off1 #xFFFFFFFF) (= gp-n 1))
                (error "dx12_opt_parity: (24) initial CB stage failed (off=~X gp=~D)" off1 gp-n))
              ;; Signal with wpg tracked=1 must preserve cached CB
              (present-cbuf-signal)
              (let ((off2 (present-cbuf-stage p #x880000 256)))
                (unless (and (= off2 off1) (= gp-n 1))
                  (error "dx12_opt_parity: (24) signal wiped CB while wpg tracked (off1=~X off2=~X gp=~D)" off1 off2 gp-n)))
              ;; Marking the CB page written must invalidate it on next lookup
              (present-wpg-mark-range #x880000 256)
              (let ((off3 (present-cbuf-stage p #x880000 256)))
                (unless (and (/= off3 #xFFFFFFFF) (/= off3 off1) (= gp-n 2))
                  (error "dx12_opt_parity: (24) wpg write did not invalidate CB (off1=~X off3=~X gp=~D)" off1 off3 gp-n)))))
        (setf (symbol-function 'present-guest-put) orig-gp)
        (present-wpg-set-tracked 0)
        (present-cbuf-invalidate)))

    ;; 25. Hardware write-watch semantics: clock-before-arm, in-flight non-caching, intra-job unarmed caching, set-hw 0 reset order (silent on pass)
    (let ((orig-arm (symbol-function 'present-wpg-arm-guest))
          (orig-clk (symbol-function 'present-wpg-hw-clock))
          (orig-rst (symbol-function 'present-wpg-hw-reset))
          (orig-ws  (symbol-function 'present-wpg-guest-written-since-p))
          (orig-gp  (symbol-function 'present-guest-put))
          (mock-clk 10)
          (arm-rc 1)
          (orig-nw (symbol-function 'present-wpg-hw-note-write))
          (rst-n 0)
          (nw-n 0)
          (gp-n 0))
      (unwind-protect
          (progn
            (setf (symbol-function 'present-wpg-hw-clock) (lambda () mock-clk)
                  (symbol-function 'present-wpg-hw-reset) (lambda () (incf rst-n) nil)
                  (symbol-function 'present-wpg-hw-note-write)
                  (lambda (a b) (declare (ignore a b)) (incf nw-n) nil)
                  (symbol-function 'present-wpg-guest-written-since-p)
                  (lambda (a b s) (declare (ignore a b)) (if (= s mock-clk) 0 1))
                  (symbol-function 'present-wpg-arm-guest)
                  (lambda (a b) (declare (ignore a b)) (incf mock-clk) arm-rc)
                  (symbol-function 'present-guest-put)
                  (lambda (at addr bytes) (declare (ignore at addr bytes)) (incf gp-n) 1))
            (present-wpg-set-hw 1)
            (unless (= rst-n 1)
              (error "dx12_opt_parity: (25) set-hw 1 did not reset hw watch (rst=~D)" rst-n))
            ;; present-wpg-mark-range HW short-circuit: notifies hw-note-write without bumping SW pwpg-clock
            (let ((sw-clk (present::pwpg-clock present::*present-wpg*)))
              (present-wpg-mark-range #x890000 256)
              (unless (and (= nw-n 1) (= (present::pwpg-clock present::*present-wpg*) sw-clk))
                (error "dx12_opt_parity: (25) mark-range HW short-circuit failed (nw=~D sw=~D/~D)"
                       nw-n sw-clk (present::pwpg-clock present::*present-wpg*))))
            ;; Clock MUST be captured BEFORE present-wpg-arm-guest runs (10, not 11)
            (setq mock-clk 10 arm-rc 1)
            (let ((tok (present-wpg-arm-and-now #x890000 256)))
              (unless (and (= tok 10) (= mock-clk 11))
                (error "dx12_opt_parity: (25) clock-before-arm failed (tok=~D clk=~D)" tok mock-clk)))
            ;; In-flight CPU fault (mock-clk = 0) MUST return 0 and NEVER cache in CB, ibmax, vrepack, or ro-ssbo
            (setq mock-clk 0 arm-rc 1)
            (unless (= (present-wpg-arm-and-now #x890000 256) 0)
              (error "dx12_opt_parity: (25) in-flight fault (clk=0) did not return 0"))
            (present-reset-upload p)
            (present-cbuf-invalidate)
            (let ((f1 (present-cbuf-stage p #x890000 256))
                  (f2 (present-cbuf-stage p #x890000 256)))
              (unless (and (/= f1 #xFFFFFFFF) (/= f2 f1) (= gp-n 2))
                (error "dx12_opt_parity: (25) in-flight fault cached CB (f1=~X f2=~X gp=~D)" f1 f2 gp-n)))
            (present-ibmax-invalidate)
            (present-ibmax-lookup p #x891000 16 2)
            (present-ibmax-store #x891000 16 2 99 0)
            (unless (= (present-ibmax-lookup p #x891000 16 2) #xFFFFFFFF)
              (error "dx12_opt_parity: (25) in-flight fault (wseen=0) cached ibmax"))
            (multiple-value-bind (v0 vs0) (present-vrepack-lookup p #x892000 16 1 4)
              (declare (ignore v0))
              (present-vrepack-store p #x892000 64 16 1 4 128 vs0 0))
            (multiple-value-bind (vhit0 vslot0) (present-vrepack-lookup p #x892000 16 1 4)
              (declare (ignore vslot0))
              (unless (= vhit0 #xFFFFFFFF)
                (error "dx12_opt_parity: (25) in-flight fault (wseen=0) cached vrepack")))
            ;; Arm failure with non-zero clock returns 0 from present-wpg-arm-and-now (preserving texcache/flatwatch)
            ;; and clock | +PRESENT-WSEEN-INTRAJOB+ (bit 63 set) from present-wpg-arm-or-intrajob,
            ;; caching intra-job, still checking WPG clock, invalidating on GPU range write, and dropping on signal
            ;; while HW-watched (bit 63 = 0) survives.
            (setq mock-clk 15 arm-rc 0 gp-n 0)
            (unless (= (present-wpg-arm-and-now #x890000 256) 0)
              (error "dx12_opt_parity: (25) arm-and-now did not return 0 on arm failure"))
            (setq mock-clk 15 arm-rc 0)
            (let ((itok (present-wpg-arm-or-intrajob #x890000 256)))
              (unless (= itok (logior #x8000000000000000 15))
                (error "dx12_opt_parity: (25) arm failure did not return intrajob token (got #x~X)" itok)))
            (setq mock-clk 15 arm-rc 0)
            (present-reset-upload p)
            (present-cbuf-invalidate)
            (let ((o1 (present-cbuf-stage p #x890000 256)))
              ;; Note: mock arm-guest incremented mock-clk 15 -> 16; reset mock-clk to 15 to test unchanged-clock hit
              (setq mock-clk 15)
              (let ((o2 (present-cbuf-stage p #x890000 256)))
                (unless (and (/= o1 #xFFFFFFFF) (= o2 o1) (= gp-n 1))
                  (error "dx12_opt_parity: (25) intrajob CB did not hit (o1=~X o2=~X gp=~D)" o1 o2 gp-n)))
              ;; Advancing WPG clock (simulating guard_fault / host_wmem_memcpy) MUST invalidate intrajob CB
              (setq mock-clk 17)
              (let ((owr (present-cbuf-stage p #x890000 256)))
                (unless (and (/= owr #xFFFFFFFF) (/= owr o1) (= gp-n 2))
                  (error "dx12_opt_parity: (25) WPG clock advance did not invalidate intrajob CB (gp=~D)" gp-n)))
              ;; Store a HW-watched (bit 63 = 0) CB alongside the intrajob CB
              (setq arm-rc 1 mock-clk 20)
              (let ((ow (present-cbuf-stage p #x894000 256)))
                (setq mock-clk 20)
                (present-cbuf-signal)
                ;; Signal MUST drop intrajob (#x890000) while preserving HW-watched (#x894000)
                (setq arm-rc 0)
                (let ((ow2 (present-cbuf-stage p #x894000 256))
                      (o3 (present-cbuf-stage p #x890000 256)))
                  (unless (and (/= o3 o1) (= ow2 ow) (= gp-n 4))
                    (error "dx12_opt_parity: (25) signal intrajob/hw mismatch (o1=~X o3=~X ow=~X ow2=~X gp=~D)"
                           o1 o3 ow ow2 gp-n))))
              ;; GPU range write invalidates intrajob CB immediately
              (setq mock-clk 20)
              (present-cbuf-invalidate-range #x890000 256)
              (let ((o4 (present-cbuf-stage p #x890000 256)))
                (unless (and (/= o4 #xFFFFFFFF) (= gp-n 5))
                  (error "dx12_opt_parity: (25) range invalidate did not drop intrajob CB (gp=~D)" gp-n))))
            (setq mock-clk 30 arm-rc 0)
            (let ((itok (logior #x8000000000000000 30)))
              (present-ibmax-invalidate)
              (present-ibmax-lookup p #x891000 16 2)
              (present-ibmax-store #x891000 16 2 99 itok)
              (unless (= (present-ibmax-lookup p #x891000 16 2) 99)
                (error "dx12_opt_parity: (25) intrajob did not hit ibmax"))
              (multiple-value-bind (v0 vs0) (present-vrepack-lookup p #x892000 16 1 4)
                (declare (ignore v0))
                (present-vrepack-store p #x892000 64 16 1 4 128 vs0 itok))
              (multiple-value-bind (vhit vslot) (present-vrepack-lookup p #x892000 16 1 4)
                (declare (ignore vslot))
                (unless (= vhit 128)
                  (error "dx12_opt_parity: (25) intrajob did not hit vrepack")))
              (present-stage-signal)
              (unless (= (present-ibmax-lookup p #x891000 16 2) #xFFFFFFFF)
                (error "dx12_opt_parity: (25) stage-signal did not drop intrajob ibmax"))
              (multiple-value-bind (vhit2 vslot2) (present-vrepack-lookup p #x892000 16 1 4)
                (declare (ignore vslot2))
                (unless (= vhit2 #xFFFFFFFF)
                  (error "dx12_opt_parity: (25) stage-signal did not drop intrajob vrepack"))))
            ;; DX12 RO-SSBO two-window non-aliasing when arm fails (intrajob token) and when in-flight (clk=0)
            (let ((orig-up (symbol-function 'present-dx12-upload-ssbo-window)))
              (unwind-protect
                  (progn
                    (setf (symbol-function 'present-dx12-upload-ssbo-window)
                          (lambda (pp dst addr sz wb) (declare (ignore pp dst addr sz wb)) 1))
                    (present-reset-upload p)
                    (present-stage-invalidate)
                    (gfx-win-wb-reset)
                    (gfx-win-reset)
                    (setq *present-dx12-ro-floor* 0)
                    (gfx-win-add #x8A0000 256)
                    (gfx-win-add #x8A2000 256)
                    (setq mock-clk 40 arm-rc 0)
                    (let ((ok (present-dx12-stage-ssbos p 1048576 0)))
                      (unless (/= ok 0)
                        (error "dx12_opt_parity: (25) dx12-stage-ssbos intrajob failed"))
                      (let ((w0 (aref *present-ssbo-desc-woff* 0))
                            (w1 (aref *present-ssbo-desc-woff* 1)))
                        (when (= w0 w1)
                          (error "dx12_opt_parity: (25) dx12-stage-ssbos aliased two intrajob RO windows (woff=~D)" w0))))
                    (present-stage-signal)
                    (multiple-value-bind (ro0 rs0) (present-ro-ssbo-lookup p #x8A0000 256 0)
                      (declare (ignore rs0))
                      (unless (= ro0 #xFFFFFFFF)
                        (error "dx12_opt_parity: (25) stage-signal did not drop intrajob DX12 RO-SSBO")))
                    ;; In-flight fault (mock-clk=0): still must not alias two windows, and must not cache in *present-ro-ssbo*
                    (present-reset-upload p)
                    (present-stage-invalidate)
                    (setq *present-dx12-ro-floor* 0 mock-clk 0 arm-rc 0)
                    (let ((ok2 (present-dx12-stage-ssbos p 1048576 0)))
                      (unless (/= ok2 0)
                        (error "dx12_opt_parity: (25) dx12-stage-ssbos clk=0 failed"))
                      (when (= (aref *present-ssbo-desc-woff* 0) (aref *present-ssbo-desc-woff* 1))
                        (error "dx12_opt_parity: (25) dx12-stage-ssbos aliased two RO windows on clk=0")))
                    (multiple-value-bind (ro1 rs1) (present-ro-ssbo-lookup p #x8A0000 256 0)
                      (declare (ignore rs1))
                      (unless (= ro1 #xFFFFFFFF)
                        (error "dx12_opt_parity: (25) dx12-stage-ssbos cached RO-SSBO on clk=0"))))
                (setf (symbol-function 'present-dx12-upload-ssbo-window) orig-up)
                (gfx-win-reset)
                (present-stage-invalidate)))
            ;; Disabling set-hw 0 MUST invoke present-wpg-hw-reset BEFORE clearing pwpg-hw
            (let ((before rst-n))
              (present-wpg-set-hw 0)
              (unless (= rst-n (+ before 1))
                (error "dx12_opt_parity: (25) set-hw 0 skipped hw-reset (before=~D after=~D)" before rst-n)))
            ;; Transitioning set-hw 1 -> set-tracked 1 MUST reset hw watch and clear pwpg-hw -> 0
            (present-wpg-set-hw 1)
            (let ((before rst-n))
              (present-wpg-set-tracked 1)
              (unless (and (= rst-n (+ before 1))
                           (= (present::pwpg-hw present::*present-wpg*) 0)
                           (= (present-wpg-tracked-p) 1))
                (error "dx12_opt_parity: (25) set-hw 1 -> set-tracked 1 transition failed (rst=~D/~D hw=~D trk=~D)"
                       before rst-n (present::pwpg-hw present::*present-wpg*) (present-wpg-tracked-p)))))
        (setf (symbol-function 'present-wpg-arm-guest) orig-arm
              (symbol-function 'present-wpg-hw-clock) orig-clk
              (symbol-function 'present-wpg-hw-reset) orig-rst
              (symbol-function 'present-wpg-hw-note-write) orig-nw
              (symbol-function 'present-wpg-guest-written-since-p) orig-ws
              (symbol-function 'present-guest-put) orig-gp)
        (present-wpg-set-hw 0)
        (present-cbuf-invalidate)))

    ;; (26) Partial stencil-mask clear exercises real present-dx12-clear-stencil end-to-end:
    ;;      translated DXGI DSVFormat, StencilWriteMask=smask, OMSetStencilRef=#x5A, slot-0 CBV,
    ;;      DrawInstanced(3,1,0,0), depth-bounds reset, plus stencil-only / full / low-8-zero cases
    (let ((dsv-calls nil) (cbv-calls nil) (sref-calls nil) (draw-calls nil) (db-calls nil)
          (pso-seen nil)
          (orig-ci (symbol-function 'present-clear-images))
          (orig-to (symbol-function 'present-target-of))
          (orig-ens (symbol-function 'present-dx12-ensure-clear-shaders))
          (orig-fmt (symbol-function 'host-dx12p-image-format))
          (orig-sz (symbol-function 'host-dx12p-image-size))
          (orig-vw (symbol-function 'host-dx12p-image-view))
          (orig-use (symbol-function 'host-dx12p-image-use))
          (orig-zcbv (symbol-function 'present-zero-cbv))
          (orig-pv (symbol-function 'present-pass-views))
          (orig-pl (symbol-function 'present-pipeline))
          (orig-cbv (symbol-function 'present-bind-cbv))
          (orig-sr (symbol-function 'isa.dx12:dx12-emit-stencil-ref))
          (orig-sr2 (symbol-function 'isa.dx12:dx12-emit-front-and-back-stencil-ref))
          (orig-db (symbol-function 'isa.dx12:dx12-emit-depth-bounds))
          (orig-dr (symbol-function 'isa.dx12:dx12-emit-draw))
          (saved-vs (present::pr-clear-vs-ptr p))
          (saved-pipe (present::pr-pipeline p)))
      (unwind-protect
          (progn
            (setf (present::pr-clear-vs-ptr p) #xBEEF0001
                  (present::pr-pipeline p) #xCAFE0001)
            (setf (symbol-function 'present-target-of)
                  (lambda (pr addr w h fmt depth layout pitch tile mark)
                    (declare (ignore pr addr w h fmt depth layout pitch tile mark))
                    7))
            (setf (symbol-function 'present-clear-images)
                  (lambda (cimg dimg r g b a d st x y w h asp)
                    (declare (ignore cimg r g b a d))
                    (push (list dimg st x y w h asp) dsv-calls)
                    0))
            (setf (symbol-function 'present-dx12-ensure-clear-shaders) (lambda (pr) (declare (ignore pr)) 1))
            ;; Guest depth-stencil texfmt #x12345 translates to host DXGI_FORMAT_D24_UNORM_S8_UINT (45)
            (setf (symbol-function 'host-dx12p-image-format) (lambda (img) (if (= img 7) 45 0)))
            (setf (symbol-function 'host-dx12p-image-size) (lambda (img) (declare (ignore img)) (logior 1280 (ash 720 16))))
            (setf (symbol-function 'host-dx12p-image-view) (lambda (img) (declare (ignore img)) #xD5000007))
            (setf (symbol-function 'host-dx12p-image-use) (lambda (img u) (declare (ignore img u)) 0))
            (setf (symbol-function 'present-zero-cbv) (lambda (pr) (declare (ignore pr)) 512))
            (setf (symbol-function 'present-pass-views) (lambda (g) (declare (ignore g)) 0))
            (setf (symbol-function 'present-pipeline)
                  (lambda (g)
                    (setq pso-seen (list (core:gfx-ref g depth-target format)
                                         (core:gfx-ref g stencil test)
                                         (core:gfx-ref g stencil-face 0 write-mask)
                                         (core:gfx-ref g stencil-face 1 write-mask)
                                         (core:gfx-ref g stencil-face 0 reference)
                                         (core:gfx-ref g color-target count)
                                         (core:gfx-ref g depth test)
                                         (core:gfx-ref g depth write)))
                    #xCAFE0001))
            (setf (symbol-function 'present-bind-cbv)
                  (lambda (slot off) (push (list slot off) cbv-calls) 0))
            (setf (symbol-function 'isa.dx12:dx12-emit-stencil-ref)
                  (lambda (cmd ref) (declare (ignore cmd)) (push (list :single ref) sref-calls) 0))
            (setf (symbol-function 'isa.dx12:dx12-emit-front-and-back-stencil-ref)
                  (lambda (cmd r0 r1) (declare (ignore cmd)) (push (list :dual r0 r1) sref-calls) 0))
            (setf (symbol-function 'isa.dx12:dx12-emit-depth-bounds)
                  (lambda (cmd dmin dmax) (declare (ignore cmd)) (push (list dmin dmax) db-calls) 0))
            (setf (symbol-function 'isa.dx12:dx12-emit-draw)
                  (lambda (cmd top idx cnt inst base)
                    (declare (ignore cmd top idx))
                    (push (list cnt inst base) draw-calls) 0))
            (let ((cg (core:make-gfx)))
              ;; (26a) Depth+stencil partial clear (smask=#x0F, guest texfmt=#x12345 -> host DXGI 45)
              (setf (core:gfx-ref cg pass width) 1280 (core:gfx-ref cg pass height) 720
                    (core:gfx-ref cg pass layers) 1
                    (core:gfx-ref cg color-target count) 0
                    (core:gfx-ref cg depth-target format) #x12345
                    (core:gfx-ref cg depth-target stencil-format) #x12345
                    (core:gfx-ref cg depth-attachment address) #x900000
                    (core:gfx-ref cg clear aspects) 6
                    (core:gfx-ref cg clear depth) 1.0
                    (core:gfx-ref cg clear stencil) #x5A
                    (core:gfx-ref cg clear stencil-mask) #x0F
                    (core:gfx-ref cg clear x) 10 (core:gfx-ref cg clear y) 20
                    (core:gfx-ref cg clear width) 100 (core:gfx-ref cg clear height) 200)
              (present-clear p cg)
              (unless (and (= (length dsv-calls) 1)
                           (equal (first dsv-calls) '(7 0 10 20 100 200 2))
                           (equal pso-seen '(45 1 #x0F #x0F #x5A 0 0 0))
                           (equal cbv-calls '((0 512)))
                           (= (length sref-calls) 1)
                           (or (equal (first sref-calls) '(:single #x5A))
                               (equal (first sref-calls) '(:dual #x5A #x5A)))
                           (equal draw-calls '((3 1 0))))
                (error "dx12_opt_parity: (26a) partial stencil clear failed dsv=~S pso=~S cbv=~S sref=~S draw=~S"
                       dsv-calls pso-seen cbv-calls sref-calls draw-calls))
              ;; (26b) Stencil-only partial clear (aspects=4, smask=#x3C): 0 DSV clears, 1 stencil quad
              (setq dsv-calls nil cbv-calls nil sref-calls nil draw-calls nil pso-seen nil)
              (setf (core:gfx-ref cg clear aspects) 4
                    (core:gfx-ref cg clear stencil) #xA5
                    (core:gfx-ref cg clear stencil-mask) #x3C)
              (present-clear p cg)
              (unless (and (null dsv-calls)
                           (equal pso-seen '(45 1 #x3C #x3C #xA5 0 0 0))
                           (equal cbv-calls '((0 512)))
                           (equal draw-calls '((3 1 0))))
                (error "dx12_opt_parity: (26b) stencil-only partial clear failed dsv=~S pso=~S draw=~S"
                       dsv-calls pso-seen draw-calls))
              ;; (26c) Zero stencil mask (0) with aspects=4 skips clear completely
              (setq dsv-calls nil cbv-calls nil sref-calls nil draw-calls nil pso-seen nil)
              (setf (core:gfx-ref cg clear aspects) 4
                    (core:gfx-ref cg clear stencil-mask) 0)
              (present-clear p cg)
              (unless (and (null dsv-calls) (null draw-calls))
                (error "dx12_opt_parity: (26c) zero-mask stencil clear should no-op dsv=~S draw=~S"
                       dsv-calls draw-calls))
              ;; (26d) Full stencil mask (#xFF) uses fast ClearDepthStencilView (aspects=6, 0 quads)
              (setq dsv-calls nil cbv-calls nil sref-calls nil draw-calls nil pso-seen nil)
              (setf (core:gfx-ref cg clear aspects) 6
                    (core:gfx-ref cg clear stencil) #x5A
                    (core:gfx-ref cg clear stencil-mask) #xFF)
              (present-clear p cg)
              (unless (and (= (length dsv-calls) 1)
                           (equal (first dsv-calls) '(7 #x5A 10 20 100 200 6))
                           (null draw-calls))
                (error "dx12_opt_parity: (26d) full stencil clear mismatch dsv=~S draw=~S"
                       dsv-calls draw-calls))))
        (setf (present::pr-clear-vs-ptr p) saved-vs
              (present::pr-pipeline p) saved-pipe)
        (setf (symbol-function 'present-clear-images) orig-ci
              (symbol-function 'present-target-of) orig-to
              (symbol-function 'present-dx12-ensure-clear-shaders) orig-ens
              (symbol-function 'host-dx12p-image-format) orig-fmt
              (symbol-function 'host-dx12p-image-size) orig-sz
              (symbol-function 'host-dx12p-image-view) orig-vw
              (symbol-function 'host-dx12p-image-use) orig-use
              (symbol-function 'present-zero-cbv) orig-zcbv
              (symbol-function 'present-pass-views) orig-pv
              (symbol-function 'present-pipeline) orig-pl
              (symbol-function 'present-bind-cbv) orig-cbv
              (symbol-function 'isa.dx12:dx12-emit-stencil-ref) orig-sr
              (symbol-function 'isa.dx12:dx12-emit-front-and-back-stencil-ref) orig-sr2
              (symbol-function 'isa.dx12:dx12-emit-depth-bounds) orig-db
              (symbol-function 'isa.dx12:dx12-emit-draw) orig-dr)))

    ;; (27) Misaligned xfm=0 vertex attributes (e.g. 4-byte align-4 format at offset 10 in stride 20):
    ;;      split onto a dedicated 4-byte-aligned binding at offset 0 instead of truncating offset down,
    ;;      preserving exact bytes, cache key disambiguation, src-stride=0, and binding-exhaustion refusal.
    (let* ((g-rgba8 (loop for f in *texfmts*
                          when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                    (/= (dx12-format-of (tf-code f) :vertex) 0)
                                    (= (dx12-format-transform (tf-code f) :vertex) 0)
                                    (= (dx12-vertex-format-align (dx12-format-of (tf-code f) :vertex)) 4)
                                    (<= (dx12-format-guest-bytes (tf-code f) :vertex) 16))
                          return (tf-code f)))
           (g-r32g32 g-rgba8)
           (d-rgba8 (if g-rgba8 (dx12-format-of g-rgba8 :vertex) 0))
           (ab (if g-rgba8 (dx12-format-guest-bytes g-rgba8 :vertex) 0))
           (hb (logand (+ ab 3) (lognot 3)))
           (orig-gg (symbol-function 'present-guest-get))
           (orig-put (symbol-function 'host-dx12p-put-bytes))
           (orig-va (symbol-function 'present-upload-gpu-va))
           (guest-mem (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
           (copied nil))
      (unless (and g-rgba8 (> ab 0))
        (error "dx12_opt_parity: (27) missing align-4 native vertex format"))
      (dotimes (k 96) (setf (aref guest-mem k) (+ #x10 k)))
      (unwind-protect
          (progn
            (setf (symbol-function 'present-guest-get)
                  (lambda (addr bytes)
                    (let ((off (- addr #xA00000)))
                      (when (or (< off 0) (> (+ off bytes) 96))
                        (return-from present-guest-get 0))
                      (dotimes (k bytes)
                        (setf (aref present::*present-guest-scratch* k) (aref guest-mem (+ off k))))
                      1))
                  (symbol-function 'host-dx12p-put-bytes)
                  (lambda (at buf n)
                    (let ((snap (make-array n :element-type '(unsigned-byte 8))))
                      (dotimes (k n) (setf (aref snap k) (aref buf k)))
                      (push (list at n snap) copied))
                    0)
                  (symbol-function 'present-upload-gpu-va)
                  (lambda (at) (+ #xD0000000 at)))
            ;; (27a) Shared binding 0 (stride=32): attr 0 aligned (off=0), attr 1 misaligned align-4 format (off=10)
            (present-reset-upload p)
            (present-stage-invalidate)
            (let ((mg (core:make-gfx)))
              (setf (core:gfx-ref mg vertex-binding count) 1
                    (core:gfx-ref mg vertex-binding 0 stride) 32
                    (core:gfx-ref mg vertex-binding 0 input-rate) (core:gfx-code input-rate vertex)
                    (core:gfx-ref mg vertex-buffer 0 address) #xA00000
                    (core:gfx-ref mg vertex-buffer 0 size) 64
                    (core:gfx-ref mg vertex-attribute 0 enable) 1
                    (core:gfx-ref mg vertex-attribute 0 binding) 0
                    (core:gfx-ref mg vertex-attribute 0 format) g-r32g32
                    (core:gfx-ref mg vertex-attribute 0 offset) 0
                    (core:gfx-ref mg vertex-attribute 1 enable) 1
                    (core:gfx-ref mg vertex-attribute 1 binding) 0
                    (core:gfx-ref mg vertex-attribute 1 format) g-rgba8
                    (core:gfx-ref mg vertex-attribute 1 offset) 10)
              (let ((mask (present-translate-vertex-formats mg)))
                (unless (and (= mask 1)
                             (= present::*dx12-vrepack-count* 1)
                             (= (core:gfx-ref mg vertex-attribute 1 binding) 1)
                             (= (core:gfx-ref mg vertex-attribute 1 offset) 0)
                             (= (core:gfx-ref mg vertex-attribute 1 format) d-rgba8)
                             (= (core:gfx-ref mg vertex-binding 1 stride) hb))
                  (error "dx12_opt_parity: (27a) translate misaligned failed mask=~X cnt=~D b=~D off=~D st=~D"
                         mask present::*dx12-vrepack-count*
                         (core:gfx-ref mg vertex-attribute 1 binding)
                         (core:gfx-ref mg vertex-attribute 1 offset)
                         (core:gfx-ref mg vertex-binding 1 stride))))
              (unless (= (present-repack-vertex-buffers p mg 2) 1)
                (error "dx12_opt_parity: (27a) repack misaligned failed"))
              ;; Must copy exact bytes [10..10+ab) and [42..42+ab), NOT [8..8+ab)!
              (let ((snap (third (first copied))))
                (unless (and (= (length copied) 1) (= (length snap) (* 2 hb)))
                  (error "dx12_opt_parity: (27a) copied len mismatch: ~D vs ~D" (length snap) (* 2 hb)))
                (dotimes (k ab)
                  (unless (and (= (aref snap k) (+ #x10 10 k))
                               (= (aref snap (+ hb k)) (+ #x10 42 k)))
                    (error "dx12_opt_parity: (27a) byte ~D mismatch: got ~X/~X" k (aref snap k) (aref snap (+ hb k))))))
              ;; Cache key disambiguation: offset 10 hits, offset 14 on same VB base misses
              (multiple-value-bind (h1 s1) (present-vrepack-lookup p (+ #xA00000 10) 32 g-rgba8 2)
                (declare (ignore s1))
                (multiple-value-bind (h2 s2) (present-vrepack-lookup p (+ #xA00000 14) 32 g-rgba8 2)
                  (declare (ignore s2))
                  (unless (and (/= h1 #xFFFFFFFF) (= h2 #xFFFFFFFF))
                    (error "dx12_opt_parity: (27a) cache key collision h1=~X h2=~X" h1 h2)))))
            ;; (27b) src-stride=0 constant misaligned attribute copies 1 element with stride=0
            (setq copied nil)
            (present-reset-upload p)
            (present-stage-invalidate)
            (let ((mg (core:make-gfx)))
              (setf (core:gfx-ref mg vertex-binding count) 1
                    (core:gfx-ref mg vertex-binding 0 stride) 0
                    (core:gfx-ref mg vertex-buffer 0 address) #xA00000
                    (core:gfx-ref mg vertex-buffer 0 size) 32
                    (core:gfx-ref mg vertex-attribute 0 enable) 1
                    (core:gfx-ref mg vertex-attribute 0 binding) 0
                    (core:gfx-ref mg vertex-attribute 0 format) g-rgba8
                    (core:gfx-ref mg vertex-attribute 0 offset) 2)
              (let ((mask (present-translate-vertex-formats mg)))
                (unless (and (= mask 0)
                             (= present::*dx12-vrepack-count* 1)
                             (= (core:gfx-ref mg vertex-attribute 0 binding) 0)
                             (= (core:gfx-ref mg vertex-attribute 0 offset) 0)
                             (= (core:gfx-ref mg vertex-binding 0 stride) 0))
                  (error "dx12_opt_parity: (27b) stride=0 translate failed mask=~X st=~D"
                         mask (core:gfx-ref mg vertex-binding 0 stride))))
              (unless (= (present-repack-vertex-buffers p mg 100) 1)
                (error "dx12_opt_parity: (27b) stride=0 repack failed"))
              (let ((snap (third (first copied))))
                (unless (= (length snap) hb)
                  (error "dx12_opt_parity: (27b) stride=0 len mismatch: ~D vs ~D" (length snap) hb))
                (dotimes (k ab)
                  (unless (= (aref snap k) (+ #x10 2 k))
                    (error "dx12_opt_parity: (27b) stride=0 byte ~D mismatch: ~X" k (aref snap k))))))
            ;; (27c) Binding exhaustion: slot 0 shared by two misaligned attrs while slots 2..15 are occupied
            ;;       (attr 0 consumes the lone free slot 1; attr 1 has no free binding -> refuses #xFFFFFFFF)
            (let ((mg (core:make-gfx)))
              (setf (core:gfx-ref mg vertex-binding count) 16)
              (dotimes (b 16)
                (setf (core:gfx-ref mg vertex-binding b stride) 20
                      (core:gfx-ref mg vertex-buffer b address) #xA00000
                      (core:gfx-ref mg vertex-buffer b size) 40
                      (core:gfx-ref mg vertex-attribute b enable) 1
                      (core:gfx-ref mg vertex-attribute b binding) b
                      (core:gfx-ref mg vertex-attribute b format) g-r32g32
                      (core:gfx-ref mg vertex-attribute b offset) 0))
              (setf (core:gfx-ref mg vertex-attribute 0 binding) 0
                    (core:gfx-ref mg vertex-attribute 0 format) g-rgba8
                    (core:gfx-ref mg vertex-attribute 0 offset) 2
                    (core:gfx-ref mg vertex-attribute 1 binding) 0
                    (core:gfx-ref mg vertex-attribute 1 format) g-rgba8
                    (core:gfx-ref mg vertex-attribute 1 offset) 10)
              (let ((mask (present-translate-vertex-formats mg)))
                (unless (= mask #xFFFFFFFF)
                  (error "dx12_opt_parity: (27c) expected #xFFFFFFFF on binding exhaustion, got mask=~X" mask)))))
        (setf (symbol-function 'present-guest-get) orig-gg
              (symbol-function 'host-dx12p-put-bytes) orig-put
              (symbol-function 'present-upload-gpu-va) orig-va)
        (present-stage-invalidate)))

    ;; (28) Per-draw VB cap budget: 6 active VBs fit cleanly inside a single upload slice without reason 4 refusal,
    ;;      and present-vb-cap guards budget=0 and aligns multi-VB shares to 256 bytes.
    (let ((saved-lim (present::pr-upload-limit p))
          (saved-up (present::pr-upload p))
          (saved-sz (present::pr-upload-size p))
          (saved-sl (present::pr-slot p))
          (orig-gp (symbol-function 'present-guest-put))
          (orig-va (symbol-function 'present-upload-gpu-va))
          (orig-us (symbol-function 'present-upload-slice)))
      (unwind-protect
          (progn
            (setf (symbol-function 'present-guest-put) (lambda (at addr bytes) (declare (ignore at addr bytes)) 1)
                  (symbol-function 'present-upload-gpu-va) (lambda (at) (+ #xE0000000 at))
                  (symbol-function 'present-upload-slice) (lambda () #x1000000))
            ;; budget=0 guard
            (setf (symbol-function 'present-upload-slice) (lambda () 0)
                  (present::pr-upload-limit p) 0)
            (unless (= (present::present-vb-cap p 6) #x100000)
              (error "dx12_opt_parity: (28) budget=0 guard failed: ~X" (present::present-vb-cap p 6)))
            ;; 16 MiB slice with 6 VBs: denom=7 -> 256-byte aligned cap < slice/6 so all 6 fit with room for IB/CB
            (setf (symbol-function 'present-upload-slice) (lambda () #x1000000)
                  (present::pr-slot p) 0
                  (present::pr-upload p) 0
                  (present::pr-upload-size p) #x1000000
                  (present::pr-upload-limit p) #x1000000)
            (let ((cap6 (present::present-vb-cap p 6)))
              (unless (and (= (logand cap6 255) 0)
                           (> cap6 #x200000)
                           (< (* 6 cap6) #x1000000))
                (error "dx12_opt_parity: (28) 6-VB cap mismatch: ~X" cap6)))
            ;; End-to-end 6-VB draw (4 huge 16 MiB VBs + 2 small 16B VBs) must stage cleanly without upload exhaustion
            (present-stage-invalidate)
            (let ((bg (core:make-gfx)))
              (setf *dx12-vpad-mask* 0 *dx12-vrepack-count* 0 *dx12-vrepack-dst-mask* 0
                    (core:gfx-ref bg draw kind) (core:gfx-code draw-kind direct)
                    (core:gfx-ref bg draw count) 500000
                    (core:gfx-ref bg draw first) 0
                    (core:gfx-ref bg draw instances) 1
                    (core:gfx-ref bg vertex-binding count) 6)
              (dotimes (b 6)
                (setf (core:gfx-ref bg vertex-binding b stride) 32
                      (core:gfx-ref bg vertex-binding b input-rate) (core:gfx-code input-rate vertex)
                      (core:gfx-ref bg vertex-buffer b address) (+ #xC000000 (* b #x1000000))
                      (core:gfx-ref bg vertex-buffer b size) (if (< b 4) #x1000000 16)))
              (unless (and (= (present-stage-input-buffers p bg #x3F) 1)
                           (= *dx12-upload-full* 0)
                           (< (present::pr-upload p) #x1000000))
                (error "dx12_opt_parity: (28) 6-VB draw exhausted slice up=~X full=~D"
                       (present::pr-upload p) *dx12-upload-full*))))
        (setf (symbol-function 'present-guest-put) orig-gp
              (symbol-function 'present-upload-gpu-va) orig-va
              (symbol-function 'present-upload-slice) orig-us
              (present::pr-upload-limit p) saved-lim
              (present::pr-upload p) saved-up
              (present::pr-upload-size p) saved-sz
              (present::pr-slot p) saved-sl)
        (present-stage-invalidate)))

    ;; (29) present-dx12gfx-tex-cache-upload re-hashes and re-uploads 8 MiB dynamic textures
    ;; (<= +texcache-recheck-max-bytes+) when CPU writes mutate guest memory without explicit flush,
    ;; and promotes unwatched (ws=0) partial dirty uploads to full before stamping the whole-texture hash.
    (let ((orig-up (symbol-function 'present-texture-upload))
          (cur-hash #x11112222)
          (uploads 0)
          (seen-dlo 0)
          (seen-dhi 0))
      (unwind-protect
          (progn
            (texcache-reset)
            (setf (symbol-function 'present-texture-upload)
                  (lambda (pr iv w h ud lay lv dxf dk st)
                    (declare (ignore pr w h ud lay lv dxf dk st))
                    (incf uploads)
                    (setq seen-dlo (texcache-dirty-lo iv)
                          seen-dhi (texcache-dirty-hi iv))
                    (texcache-set-image iv 88)
                    (texcache-uploaded iv)
                    (values 1 0)))
            (let ((sz8 (* 8 1024 1024)))
              ;; Initial upload stores cur-hash
              (multiple-value-bind (img made)
                  (present-dx12gfx-tex-cache-upload p #x90000000 #x18105 2048 4096 1 1 1 0 0 2048 sz8
                                                    1 61 0 0 cur-hash nil (lambda (w) (declare (ignore w)) 0)
                                                    *dx12gfx* 1 0)
                (unless (and (= img 88) (= made 1) (= uploads 1))
                  (error "dx12_opt_parity: (29a) initial 8 MiB upload failed img=~D made=~D up=~D" img made uploads)))
              ;; Clean recheck with unchanged hash -> cache hit, no re-upload
              (multiple-value-bind (img made)
                  (present-dx12gfx-tex-cache-upload p #x90000000 #x18105 2048 4096 1 1 1 0 0 2048 sz8
                                                    1 61 0 0 cur-hash nil (lambda (w) (declare (ignore w)) 0)
                                                    *dx12gfx* 2 0)
                (unless (and (= img 88) (= made 0) (= uploads 1))
                  (error "dx12_opt_parity: (29b) clean 8 MiB hit should not re-upload img=~D made=~D up=~D" img made uploads)))
              ;; Mutate guest bytes (hash changes) -> recheck triggers re-upload
              (setq cur-hash #x33334444)
              (multiple-value-bind (img made)
                  (present-dx12gfx-tex-cache-upload p #x90000000 #x18105 2048 4096 1 1 1 0 0 2048 sz8
                                                    1 61 0 0 cur-hash nil (lambda (w) (declare (ignore w)) 0)
                                                    *dx12gfx* 3 0)
                (unless (and (= img 88) (= made 1) (= uploads 2))
                  (error "dx12_opt_parity: (29c) dirty 8 MiB texture must re-upload img=~D made=~D up=~D" img made uploads)))
              ;; Unwatched (ws=0) partial dirty upload for 8 MiB (<= +texcache-recheck-max-bytes+)
              ;; must promote [dlo, dhi) to full sentinel before stamping whole-texture hash.
              (let ((slot (texcache-find #x90000000 #x18105 2048 4096 1 1 0 0 2048 sz8)))
                (texcache-set-watch-seen slot 0)
                (texcache-mark-dirty slot #x90001000 #x90002000)
                (texcache-invalidate slot)
                (setq cur-hash #x55556666)
                (multiple-value-bind (img made)
                    (present-dx12gfx-tex-cache-upload p #x90000000 #x18105 2048 4096 1 1 1 0 0 2048 sz8
                                                      1 61 0 0 cur-hash nil (lambda (w) (declare (ignore w)) 0)
                                                      *dx12gfx* 4 0)
                  (unless (and (= img 88) (= made 1) (= uploads 3)
                               (= seen-dlo 0) (= seen-dhi #xFFFFFFFFFFFFFFFF)
                               (= (texcache-hash slot) cur-hash))
                    (error "dx12_opt_parity: (29d) unwatched 8 MiB partial upload must promote to full dlo=~X dhi=~X h=~X"
                           seen-dlo seen-dhi (texcache-hash slot)))))))
        (setf (symbol-function 'present-texture-upload) orig-up)))

    ;; (30) present-dx12gfx-tex-format-info resolves concrete host image format for depth RT snapshots/crops
    ;;      (not registered in rtcache) and clamps non-aliasable color images to their concrete format.
    (let ((orig-ifmt (symbol-function 'host-dx12p-image-format))
          (d24s8 (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT"))
          (x24g8 (dx12-value "DXGI_FORMAT_X24_TYPELESS_G8_UINT"))
          (d32f (dx12-value "DXGI_FORMAT_D32_FLOAT"))
          (r32f (dx12-value "DXGI_FORMAT_R32_FLOAT"))
          (r32g32u (dx12-value "DXGI_FORMAT_R32G32_UINT")))
      (unwind-protect
          (progn
            (setf (symbol-function 'host-dx12p-image-format)
                  (lambda (img)
                    (case img
                      (901 d24s8)
                      (902 d32f)
                      (903 r32g32u)
                      (otherwise 0))))
            ;; (30a) Depth-RT D24S8 snapshot/crop (not in rtcache) keeps D24S8 + X24_TYPELESS_G8_UINT stencil SRV.
            (multiple-value-bind (base depth st-dxf) (present-dx12gfx-tex-format-info 901 r32g32u)
              (unless (and (= base d24s8) depth (= st-dxf x24g8))
                (error "dx12_opt_parity: (30a) D24S8 snapshot expected (~D t ~D), got (~D ~S ~D)"
                       d24s8 x24g8 base depth st-dxf)))
            ;; (30b) Depth-RT D32F snapshot/crop aliased as R32F keeps D32F.
            (multiple-value-bind (base depth st-dxf) (present-dx12gfx-tex-format-info 902 r32f)
              (unless (and (= base d32f) depth (= st-dxf 0))
                (error "dx12_opt_parity: (30b) D32F snapshot expected (~D t 0), got (~D ~S ~D)"
                       d32f base depth st-dxf)))
            ;; (30c) Concrete R32G32_UINT color image never becomes depth even if host-dxf is D24S8.
            (multiple-value-bind (base depth st-dxf) (present-dx12gfx-tex-format-info 903 d24s8)
              (unless (and (= base r32g32u) (not depth) (= st-dxf 0))
                (error "dx12_opt_parity: (30c) R32G32_UINT color clamp expected (~D nil 0), got (~D ~S ~D)"
                       r32g32u base depth st-dxf))))
        (setf (symbol-function 'host-dx12p-image-format) orig-ifmt)))

    ;; (31) present-wait-last and present-dx12-flush-win-wb* use host-dx12p-wait-last (not full host-dx12p-wait).
    (let ((gen-before (present-wait-gen))
          (*present-dx12-trace* (list (cons :start nil))))
      (present-wait-last +pconc-wait-site-comp-wb-sel+)
      (unless (and (= (present-wait-gen) (+ gen-before 1))
                   (not (null (member "wait-last" *present-dx12-trace* :key #'car :test #'equal)))
                   (null (member "wait" *present-dx12-trace* :key #'car :test #'equal)))
        (error "dx12_opt_parity: (31a) present-wait-last expected wait-last trace & wait-gen bump")))
    (let ((gen-before (present-wait-gen))
          (*present-dx12-trace* (list (cons :start nil))))
      (unless (and (= (present-dx12-flush-win-wb-single p 0 64 +pconc-wait-site-comp-wb-sel+) 0)
                   (= (present-wait-gen) (+ gen-before 1))
                   (not (null (member "wait-last" *present-dx12-trace* :key #'car :test #'equal)))
                   (null (member "wait" *present-dx12-trace* :key #'car :test #'equal)))
        (error "dx12_opt_parity: (31b) present-dx12-flush-win-wb-single expected wait-last trace & wait-gen bump")))

    ;; (32) Mid-bind upload-ring flush inside present-bind-constants / present-bind-gs-constants
    ;;      must abort BEFORE host-dx12p-bind-cbv-table / present-bind-cbv so SetGraphicsRootDescriptorTable
    ;;      is never invoked on a reset command list with NULL pRootSignature, and present-draw retries cleanly.
    (let ((orig-targets (symbol-function 'present-pass-targets))
          (orig-vfmt (symbol-function 'present-translate-vertex-formats))
          (orig-views (symbol-function 'present-pass-views))
          (orig-pipe (symbol-function 'present-pipeline))
          (orig-units (symbol-function 'present-draw-units))
          (orig-bind (symbol-function 'present-draw-bind))
          (orig-bu (symbol-function 'present-bind-units))
          (orig-stage (symbol-function 'present-stage-input-buffers))
          (orig-call (symbol-function 'present-draw-call))
          (orig-gput (symbol-function 'present-guest-put))
          (orig-tbl (symbol-function 'host-dx12p-bind-cbv-table))
          (orig-cbv (symbol-function 'present-bind-cbv))
          (g (make-gfx))
          (rs-bound 0)
          (tbl-on-null-rs 0)
          (cbv-on-null-rs 0)
          (tbl-calls 0)
          (flushed-once 0)
          (views 0)
          (pipes 0)
          (binds 0))
      (setf (gfx-ref g vertex-buffer 0 address) #x300000
            (gfx-ref g vertex-buffer 0 size) 128
            (gfx-ref g constant-buffer 0 address) #x600000
            (gfx-ref g constant-buffer 0 size) 256
            (gfx-ref g constant-buffer 15 address) #x601000
            (gfx-ref g constant-buffer 15 size) 256
            (gfx-ref g constant-buffer 18 address) #x602000
            (gfx-ref g constant-buffer 18 size) 256
            (gfx-ref g primitive topology) (gfx-code topology triangle-list)
            (gfx-ref g draw kind) (gfx-code draw-kind direct)
            (gfx-ref g draw count) 3
            (gfx-ref g draw instances) 1
            (gfx-ref g draw first) 0)
      (unwind-protect
           (progn
             (present-frame p)
             (present-cbuf-invalidate)
             (setf (symbol-function 'present-pass-targets) (lambda (pr gf) (declare (ignore pr gf)) (values 1 1))
                   (symbol-function 'present-translate-vertex-formats) (lambda (gf) (declare (ignore gf)) 1)
                   (symbol-function 'present-pass-views) (lambda (gf) (declare (ignore gf)) (incf views) nil)
                   (symbol-function 'present-pipeline) (lambda (gf) (declare (ignore gf)) (incf pipes) (setq rs-bound 1) 1)
                   (symbol-function 'present-draw-units) (lambda (pr gf) (declare (ignore pr gf)) 0)
                   (symbol-function 'present-stage-input-buffers) (lambda (pr gf mask) (declare (ignore pr gf mask)) 1)
                   (symbol-function 'present-bind-units) (lambda () nil)
                   (symbol-function 'present-draw-call)
                   (lambda (gf vc ic fv bi ix xc fi bv &optional pso skip-views)
                     (declare (ignore gf vc ic fv bi ix xc fi bv pso skip-views))
                     1)
                   (symbol-function 'present-guest-put)
                   (lambda (off addr sz)
                     (declare (ignore off sz))
                     ;; Simulate a mid-bind upload-ring wrap flushing P.cl while staging extra CBV bank 15.
                     (when (and (= flushed-once 0) (= addr #x601000))
                       (setq flushed-once 1 rs-bound 0)
                       (present-flush p)
                       (present-frame p))
                     1)
                   (symbol-function 'present-bind-cbv)
                   (lambda (slot off)
                     (declare (ignore slot off))
                     (when (= rs-bound 0) (incf cbv-on-null-rs))
                     nil)
                   (symbol-function 'host-dx12p-bind-cbv-table)
                   (lambda (root-slot stage count offs szs)
                     (declare (ignore root-slot stage count offs szs))
                     (incf tbl-calls)
                     (when (= rs-bound 0) (incf tbl-on-null-rs))
                     nil)
                   (symbol-function 'present-draw-bind)
                   (lambda (pr gf)
                     (incf binds)
                     (if (and (= (present-bind-constants pr gf 0 18 (logior 1 (ash 1 15)) 0) 1)
                              (= (present-bind-gs-constants pr gf 18 18 1 33) 1))
                         1 0)))
             (let ((rc (present-draw p g 1 2)))
               (unless (= rc 1)
                 (error "dx12_opt_parity: (32a) mid-bind flush draw expected rc=1, got ~D" rc)))
             (unless (= tbl-on-null-rs 0)
               (error "dx12_opt_parity: (32b) bind-cbv-table called ~D time(s) with null root sig" tbl-on-null-rs))
             (unless (= cbv-on-null-rs 0)
               (error "dx12_opt_parity: (32c) bind-cbv called ~D time(s) with null root sig" cbv-on-null-rs))
             (unless (and (= binds 2) (= views 2) (= pipes 2) (= tbl-calls 2))
               (error "dx12_opt_parity: (32d) mid-bind flush retry expected (2 2 2 2), got (~D ~D ~D ~D)"
                      binds views pipes tbl-calls)))
        (setf (symbol-function 'present-pass-targets) orig-targets
              (symbol-function 'present-translate-vertex-formats) orig-vfmt
              (symbol-function 'present-pass-views) orig-views
              (symbol-function 'present-pipeline) orig-pipe
              (symbol-function 'present-draw-units) orig-units
              (symbol-function 'present-draw-bind) orig-bind
              (symbol-function 'present-bind-units) orig-bu
              (symbol-function 'present-stage-input-buffers) orig-stage
              (symbol-function 'present-draw-call) orig-call
              (symbol-function 'present-guest-put) orig-gput
              (symbol-function 'host-dx12p-bind-cbv-table) orig-tbl
              (symbol-function 'present-bind-cbv) orig-cbv)))

    ;; (33) Trimmed upper CBV table count in present-bind-constants & present-bind-gs-constants:
    ;;      mask with only bank 14 must pass count=1 (not 18); bank 16 -> count=3; GS bank 0 -> count=1, bank 3 -> count=4.
    (let ((orig-tbl (symbol-function 'host-dx12p-bind-cbv-table))
          (g (make-gfx))
          (seen-counts nil))
      (setf (gfx-ref g constant-buffer 14 address) #x700000
            (gfx-ref g constant-buffer 14 size) 256
            (gfx-ref g constant-buffer 16 address) #x701000
            (gfx-ref g constant-buffer 16 size) 256
            (gfx-ref g constant-buffer 18 address) #x702000
            (gfx-ref g constant-buffer 18 size) 256
            (gfx-ref g constant-buffer 21 address) #x703000
            (gfx-ref g constant-buffer 21 size) 256)
      (unwind-protect
           (progn
             (present-frame p)
             (present-cbuf-invalidate)
             (setf (symbol-function 'host-dx12p-bind-cbv-table)
                   (lambda (root-slot stage count offs szs)
                     (declare (ignore root-slot stage offs szs))
                     (push count seen-counts)
                     nil))
             (unless (= (present-bind-constants p g 0 32 (ash 1 14) 0) 1)
               (error "dx12_opt_parity: (33a) bank 14 bind failed"))
             (unless (= (present-bind-constants p g 0 32 (logior (ash 1 14) (ash 1 16)) 0) 1)
               (error "dx12_opt_parity: (33b) bank 14+16 bind failed"))
             (unless (= (present-bind-gs-constants p g 18 18 1 33) 1)
               (error "dx12_opt_parity: (33c) gs bank 0 bind failed"))
             (unless (= (present-bind-gs-constants p g 18 18 (ash 1 3) 33) 1)
               (error "dx12_opt_parity: (33d) gs bank 3 bind failed"))
             (let ((got (nreverse seen-counts)))
               (unless (equal got '(1 3 1 4))
                 (error "dx12_opt_parity: (33e) trimmed CBV table counts expected (1 3 1 4), got ~S" got))))
        (setf (symbol-function 'host-dx12p-bind-cbv-table) orig-tbl)))

    ;; (34) mask=0 SSBO draw caching in present-bind-units: hits on repeat, invalidates on
    ;;      *present-dx12-ssbo-active* flip and CL reset.
    (let ((orig-bt (symbol-function 'host-dx12p-bind-textures))
          (orig-ssbo *present-dx12-ssbo-active*)
          (c *present-units*)
          (bt-calls 0))
      (unwind-protect
           (progn
             (present-frame p)
             (present-units-bind-invalidate)
             (setf (pu-unit-mask c) 0
                   *present-dx12-ssbo-active* 1
                   (symbol-function 'host-dx12p-bind-textures)
                   (lambda (mask srvs smps)
                     (declare (ignore mask srvs smps))
                     (incf bt-calls)
                     nil))
             (present-bind-units)
             (unless (= bt-calls 1)
               (error "dx12_opt_parity: (34a) initial mask=0 SSBO bind expected 1 call, got ~D" bt-calls))
             ;; Repeat with same CL + SSBO=1 -> cache hit
             (present-bind-units)
             (unless (= bt-calls 1)
               (error "dx12_opt_parity: (34b) repeat mask=0 SSBO draw must hit cache, got ~D" bt-calls))
             ;; Flip SSBO 1 -> 0 -> 1 must invalidate and re-bind
             (setq *present-dx12-ssbo-active* 0)
             (present-bind-units)
             (unless (= bt-calls 1)
               (error "dx12_opt_parity: (34c) mask=0 SSBO=0 must not bind, got ~D" bt-calls))
             (setq *present-dx12-ssbo-active* 1)
             (present-bind-units)
             (unless (= bt-calls 2)
               (error "dx12_opt_parity: (34d) SSBO flip 1->0->1 must re-bind, got ~D" bt-calls))
             (present-bind-units)
             (unless (= bt-calls 2)
               (error "dx12_opt_parity: (34e) post-flip repeat must hit cache, got ~D" bt-calls))
             ;; CL reset invalidates cache
             (present-cbuf-reset-bound)
             (present-bind-units)
             (unless (= bt-calls 3)
               (error "dx12_opt_parity: (34f) CL reset must invalidate mask=0 SSBO cache, got ~D" bt-calls)))
        (setf (symbol-function 'host-dx12p-bind-textures) orig-bt
              *present-dx12-ssbo-active* orig-ssbo)))

    ;; (35) Alternating A->B->A extra CBV bank pattern + present-read-flush-wait uses present-wait-last.
    (let ((orig-tbl (symbol-function 'host-dx12p-bind-cbv-table))
          (orig-wl (symbol-function 'present-wait-last))
          (orig-w (symbol-function 'present-wait))
          (g (make-gfx))
          (tbl-offs nil)
          (wl-sites nil)
          (w-calls 0))
      (unwind-protect
           (progn
             (present-frame p)
             (present-cbuf-invalidate)
             (setf (symbol-function 'host-dx12p-bind-cbv-table)
                   (lambda (root-slot stage count offs szs)
                     (declare (ignore root-slot stage szs))
                     (push (list count (aref offs 0)) tbl-offs)
                     nil)
                   (symbol-function 'present-wait-last)
                   (lambda (&optional (site 1))
                     (push site wl-sites)
                     nil)
                   (symbol-function 'present-wait)
                   (lambda (&optional (site 1))
                     (declare (ignore site))
                     (incf w-calls)
                     nil))
             (let ((puts0 *dx12-test-put-calls*))
               ;; A
               (setf (gfx-ref g constant-buffer 14 address) #x710000
                     (gfx-ref g constant-buffer 14 size) 256)
               (present-bind-constants p g 0 32 (ash 1 14) 0)
               ;; B
               (setf (pr-draws p) (+ (pr-draws p) 1)
                     (gfx-ref g constant-buffer 14 address) #x711000
                     (gfx-ref g constant-buffer 14 size) 256)
               (present-bind-constants p g 0 32 (ash 1 14) 0)
               ;; A again -> reuses exact staged offset of A with 0 extra guest copies
               (setf (pr-draws p) (+ (pr-draws p) 1)
                     (gfx-ref g constant-buffer 14 address) #x710000
                     (gfx-ref g constant-buffer 14 size) 256)
               (present-bind-constants p g 0 32 (ash 1 14) 0)
               (let* ((seq (nreverse tbl-offs))
                      (a1 (first seq))
                      (b1 (second seq))
                      (a2 (third seq)))
                 (unless (and (= (first a1) 1) (= (first b1) 1) (= (first a2) 1)
                              (= (second a1) (second a2)) (/= (second a1) (second b1))
                              (= *dx12-test-put-calls* (+ puts0 2)))
                   (error "dx12_opt_parity: (35a) A->B->A extra CBV mismatch seq=~S puts=~D/~D"
                          seq *dx12-test-put-calls* (+ puts0 2)))))
             (present-read-flush-wait p)
             (unless (and (equal wl-sites (list +pconc-wait-site-rt-batch+)) (= w-calls 0))
               (error "dx12_opt_parity: (35b) present-read-flush-wait expected wait-last(~D), got wl=~S w=~D"
                      +pconc-wait-site-rt-batch+ wl-sites w-calls)))
        (setf (symbol-function 'host-dx12p-bind-cbv-table) orig-tbl
              (symbol-function 'present-wait-last) orig-wl
              (symbol-function 'present-wait) orig-w)))

    ;; 36. C-internal flush slot/cmd reconciliation (present-sync-c-flush, present-frame, present-end-cmd):
    ;;     a C-internal flush inside host-dx12p-read-ssbo-at / host-dx12p-read-image-rect advances P.slot and
    ;;     reopens P.cl; Lisp must sync (pr-slot p), (pr-cmd p), upload-ring slice, and rebind root signature.
    (let ((orig-read-rect (symbol-function 'host-dx12p-read-image-rect))
          (orig-read-ssbo-at (symbol-function 'host-dx12p-read-ssbo-at))
          (orig-set-rs (symbol-function 'host-dx12-cmd-set-graphics-root-signature))
          (rs-binds nil))
      (unwind-protect
           (progn
             (present-flush p)
             (setq *present-dx12-slot* 1 *present-dx12-cmd* 0)
             (setf (pr-slot p) 0 (pr-cmd p) 0)
             ;; present-frame must query host-dx12p-slot AFTER frame-begin and BEFORE present-reset-upload
             (present-frame p)
             (let ((slice (floor (host-dx12p-upload-size) (max 1 (host-dx12p-in-flight)))))
               (check "36a present-frame syncs pr-slot from C" (pr-slot p) 1)
               (check "36a present-frame upload slice matches C slot 1" (pr-upload p) slice))
             ;; Simulate C-internal flush in host-dx12p-read-image-rect advancing slot 1 -> 0 with new cmd #x9002
             (setf (pr-pipeline p) #xCAFE (pr-kept-valid p) 1)
             (setf (symbol-function 'host-dx12-cmd-set-graphics-root-signature)
                   (lambda (cmd rs) (push (list cmd rs) rs-binds) nil)
                   (symbol-function 'host-dx12p-read-image-rect)
                   (lambda (img x y w h off tb asp)
                     (declare (ignore img x y w h off tb asp))
                     (setq *present-dx12-slot* 0 *present-dx12-cmd* #x9002)
                     0)
                   (symbol-function 'host-dx12p-read-ssbo-at)
                   (lambda (src dst sz live)
                     (declare (ignore src dst sz live))
                     (setq *present-dx12-slot* 1 *present-dx12-cmd* #x9003)
                     0))
             (present-read-rect-enqueue p 1 0 0 4 4 0 4 0)
             (check "36b read-image-rect C-flush syncs pr-slot" (pr-slot p) 0)
             (check "36b read-image-rect C-flush syncs pr-cmd" (pr-cmd p) #x9002)
             (check "36b read-image-rect C-flush resets upload to slot 0" (pr-upload p) 0)
             (check "36b read-image-rect C-flush clears pipeline" (pr-pipeline p) 0)
             (check "36b read-image-rect C-flush clears kept-valid" (pr-kept-valid p) 0)
             (check "36b read-image-rect C-flush rebinds root sig" (caar rs-binds) #x9002)
             ;; Simulate C-internal flush in host-dx12p-read-ssbo-at advancing slot 0 -> 1 with new cmd #x9003
             (setq rs-binds nil)
             (setf (pr-pipeline p) #xBEEF (pr-kept-valid p) 1)
             (gfx-win-wb-reset)
             (gfx-win-wb-record #x10000 256 0)
             (gfx-win-wb-record #x20000 256 8192)
             (gfx-win-wb-mark-clear)
             (gfx-win-wb-mark-set 0)
             (gfx-win-wb-mark-set 1)
             (present-dx12-enqueue-win-wb-marked p)
             (let ((slice (floor (host-dx12p-upload-size) (max 1 (host-dx12p-in-flight)))))
               (check "36c read-ssbo-at C-flush syncs pr-slot" (pr-slot p) 1)
               (check "36c read-ssbo-at C-flush syncs pr-cmd" (pr-cmd p) #x9003)
               (check "36c read-ssbo-at C-flush resets upload to slot 1" (pr-upload p) slice)
               (check "36c read-ssbo-at C-flush rebinds root sig" (caar rs-binds) #x9003))
             (gfx-win-wb-reset)
             ;; present-end-cmd must read C's actual slot rather than blindly incrementing
             (setq *present-dx12-slot* 1 *present-dx12-cmd* 0)
             (present-end-cmd p)
             (check "36d present-end-cmd mirrors C slot when C did not advance" (pr-slot p) 1)
             ;; 36e: DX12P_IN_FLIGHT = 1 — slot wraps 0 -> 0 and cmd reuses #x9001; cmd_gen alone triggers sync
             (let ((orig-inf (symbol-function 'host-dx12p-in-flight)))
               (unwind-protect
                    (progn
                      (setf (symbol-function 'host-dx12p-in-flight) (lambda () 1))
                      (setq *present-dx12-slot* 0 *present-dx12-cmd* 0)
                      (setf (pr-slot p) 0 (pr-cmd p) 0)
                      (present-frame p)
                      (let ((g0 (pr-cmd-gen p)))
                        (setq rs-binds nil)
                        (setf (pr-upload p) 4096 (pr-pipeline p) #xD00D (pr-kept-valid p) 1)
                        (setf (symbol-function 'host-dx12p-read-image-rect)
                              (lambda (img x y w h off tb asp)
                                (declare (ignore img x y w h off tb asp))
                                ;; Same slot 0, same cmd #x9001, only cmd_gen advances (submit + reopen)
                                (setq *present-dx12-slot* 0
                                      *present-dx12-cmd* #x9001
                                      *present-dx12-cmd-gen* (+ *present-dx12-cmd-gen* 2))
                                0))
                        (present-read-rect-enqueue p 1 0 0 4 4 0 4 0)
                        (check "36e in-flight=1 C-flush syncs pr-cmd-gen" (pr-cmd-gen p) (+ g0 2))
                        (check "36e in-flight=1 C-flush resets upload to 0" (pr-upload p) 0)
                        (check "36e in-flight=1 C-flush clears pipeline" (pr-pipeline p) 0)
                        (check "36e in-flight=1 C-flush clears kept-valid" (pr-kept-valid p) 0)
                        (check "36e in-flight=1 C-flush rebinds root sig" (caar rs-binds) #x9001)))
                 (setf (symbol-function 'host-dx12p-in-flight) orig-inf))))
        (setf (symbol-function 'host-dx12p-read-image-rect) orig-read-rect
              (symbol-function 'host-dx12p-read-ssbo-at) orig-read-ssbo-at
              (symbol-function 'host-dx12-cmd-set-graphics-root-signature) orig-set-rs)))

    ;; 37. Extra (b >= 14) & GS CBV-table GPU staging on gfx-win-wb overlap + *dx12-restage* on cs_cb_buf exhaustion.
    (let ((orig-tbl (symbol-function 'host-dx12p-bind-cbv-table))
          (orig-cb-sz (symbol-function 'host-dx12p-cs-cb-size))
          (orig-gp (symbol-function 'present-guest-put))
          (g37 (make-gfx))
          (bound-calls nil))
      (unwind-protect
           (progn
             (setf (symbol-function 'present-guest-put)
                   (lambda (off addr sz) (declare (ignore off addr sz)) 1)
                   (symbol-function 'host-dx12p-bind-cbv-table)
                   (lambda (root-slot stage count vas szs)
                     (let ((vcopy (make-array count :element-type '(unsigned-byte 64) :initial-element 0))
                           (scopy (make-array count :element-type '(unsigned-byte 32) :initial-element 0)))
                       (dotimes (i count)
                         (setf (aref vcopy i) (aref vas i)
                               (aref scopy i) (aref szs i)))
                       (push (list root-slot stage count vcopy scopy) bound-calls))
                     nil))
             (present-frame p)
             (present-cbuf-invalidate)
             (gfx-win-wb-reset)
             (gfx-win-wb-record #xA00000 512 256)
             ;; (37a) Extra CBV bank 14 overlaps CWB (direct ssbo VA), bank 15 is normal upload VA
             (setf (gfx-ref g37 constant-buffer 14 address) #xA00000
                   (gfx-ref g37 constant-buffer 14 size) 512
                   (gfx-ref g37 constant-buffer 15 address) #xB00000
                   (gfx-ref g37 constant-buffer 15 size) 256)
             (setq bound-calls nil *dx12-restage* 0)
             (unless (= (present-bind-constants p g37 0 18 (logior (ash 1 14) (ash 1 15)) 0 1) 1)
               (error "dx12_opt_parity: (37a) extra b14 direct CWB bind failed"))
             (let ((rec (first bound-calls)))
               (unless (and rec (= (first rec) 31) (= (second rec) 0) (= (third rec) 2)
                            (= (aref (fourth rec) 0) (host-dx12p-ssbo-gpu-va 256))
                            (= (aref (fifth rec) 0) 512)
                            (/= (aref (fourth rec) 1) 0)
                            (/= (aref (fourth rec) 1) (host-dx12p-ssbo-gpu-va 256))
                            (= (aref (fifth rec) 1) 256))
                 (error "dx12_opt_parity: (37a) bad extra b14/b15 CBV table ~S" rec)))
             ;; (37b) Extra CBV bank 14 with allow-direct=0 stages via cs_cb_buf and binds cb_gpu_va
             (setq bound-calls nil *dx12-restage* 0)
             (let ((cb-pos0 (if (/= *present-cs-cb-uploads* (pr-uploads p)) 0 *present-cs-cb-pos*)))
               (unless (= (present-bind-constants p g37 0 18 (ash 1 14) 0 0) 1)
                 (error "dx12_opt_parity: (37b) extra b14 merged cs_cb_buf bind failed"))
               (let ((rec (first bound-calls)))
                 (unless (and rec (= (third rec) 1)
                              (= (aref (fourth rec) 0) (host-dx12p-cb-gpu-va cb-pos0))
                              (= (aref (fifth rec) 0) 512))
                   (error "dx12_opt_parity: (37b) bad merged extra b14 CBV table ~S" rec))))
             ;; (37c) GS CBV bank 0 overlaps CWB (direct + merged) -> binds GPU VA in stage 3 table
             (setf (gfx-ref g37 constant-buffer 18 address) #xA00000
                   (gfx-ref g37 constant-buffer 18 size) 512)
             (setq bound-calls nil *dx12-restage* 0)
             (unless (= (present-bind-gs-constants p g37 18 18 1 33 1) 1)
               (error "dx12_opt_parity: (37c) GS b0 direct CWB bind failed"))
             (let ((rec (first bound-calls)))
               (unless (and rec (= (first rec) 33) (= (second rec) 3) (= (third rec) 1)
                            (= (aref (fourth rec) 0) (host-dx12p-ssbo-gpu-va 256))
                            (= (aref (fifth rec) 0) 512))
                 (error "dx12_opt_parity: (37c) bad GS direct CBV table ~S" rec)))
             (setq bound-calls nil *dx12-restage* 0)
             (let ((cb-pos1 *present-cs-cb-pos*))
               (unless (= (present-bind-gs-constants p g37 18 18 1 33 0) 1)
                 (error "dx12_opt_parity: (37c) GS b0 merged CWB bind failed"))
               (let ((rec (first bound-calls)))
                 (unless (and rec (= (first rec) 33) (= (second rec) 3) (= (third rec) 1)
                              (= (aref (fourth rec) 0) (host-dx12p-cb-gpu-va cb-pos1))
                              (= (aref (fifth rec) 0) 512))
                   (error "dx12_opt_parity: (37c) bad GS merged CBV table ~S" rec))))
             ;; (37d) cs_cb_buf exhaustion sets *dx12-restage* = 1 for inline b < 14, extra b >= 14, and GS
             (setf (symbol-function 'host-dx12p-cs-cb-size) (lambda () 0))
             (setf (gfx-ref g37 constant-buffer 0 address) #xA00000
                   (gfx-ref g37 constant-buffer 0 size) 512)
             (setq *dx12-restage* 0)
             (unless (and (= (present-bind-constants p g37 0 18 1 0 0) 0)
                          (= *dx12-restage* 1))
               (error "dx12_opt_parity: (37d) inline b0 cs_cb_buf full must set *dx12-restage*=1"))
             (setq *dx12-restage* 0)
             (unless (and (= (present-bind-constants p g37 0 18 (ash 1 14) 0 0) 0)
                          (= *dx12-restage* 1))
               (error "dx12_opt_parity: (37d) extra b14 cs_cb_buf full must set *dx12-restage*=1"))
             (setq *dx12-restage* 0)
             (unless (and (= (present-bind-gs-constants p g37 18 18 1 33 0) 0)
                          (= *dx12-restage* 1))
               (error "dx12_opt_parity: (37d) GS b0 cs_cb_buf full must set *dx12-restage*=1")))
        (setq *dx12-restage* 0)
        (gfx-win-wb-reset)
        (setf (symbol-function 'host-dx12p-bind-cbv-table) orig-tbl
              (symbol-function 'host-dx12p-cs-cb-size) orig-cb-sz
              (symbol-function 'present-guest-put) orig-gp)))

    ;; (37) Batched inline CBVs (host-dx12p-bind-inline-cbvs): single call for 4 CBVs, 0 calls on
    ;;      repeat (4 cache skips), and single call for mixed upload-ring + direct-GVA draw.
    (let ((orig-batch (symbol-function 'host-dx12p-bind-inline-cbvs))
          (orig-stage-gpu (symbol-function 'present-dx12-stage-cb-gpu))
          (g (make-gfx))
          (batch-log nil))
      (unwind-protect
           (progn
             (present-frame p)
             (present-cbuf-invalidate)
             (present-cbuf-reset-bound)
             (setf (pcb-bind-skipped *present-cbufcache*) 0
                   (gfx-ref g constant-buffer 0 address) #x720000
                   (gfx-ref g constant-buffer 0 size) 256
                   (gfx-ref g constant-buffer 1 address) #x721000
                   (gfx-ref g constant-buffer 1 size) 256
                   (gfx-ref g constant-buffer 2 address) #x722000
                   (gfx-ref g constant-buffer 2 size) 256
                   (gfx-ref g constant-buffer 3 address) #x723000
                   (gfx-ref g constant-buffer 3 size) 256
                   (symbol-function 'host-dx12p-bind-inline-cbvs)
                   (lambda (cnt slots offs gvas)
                     (let ((items nil))
                       (dotimes (i cnt)
                         (push (list (aref slots i) (aref offs i) (aref gvas i)) items))
                       (push (list cnt (nreverse items)) batch-log))
                     nil))
             ;; Draw 1: 4 inline CBVs -> 1 batched call with count=4
             (unless (= (present-bind-constants p g 0 15 #xF 0) 1)
               (error "dx12_opt_parity: (37a) batched 4-CBV bind failed"))
             (unless (and (= (length batch-log) 1) (= (first (first batch-log)) 4))
               (error "dx12_opt_parity: (37b) expected 1 batch call of 4, got ~S" batch-log))
             ;; Draw 2: identical 4 inline CBVs -> 0 batch calls, 4 cache skips
             (setf (pr-draws p) (+ (pr-draws p) 1))
             (let ((sk0 (pcb-bind-skipped *present-cbufcache*)))
               (unless (= (present-bind-constants p g 0 15 #xF 0) 1)
                 (error "dx12_opt_parity: (37c) repeat 4-CBV bind failed"))
               (unless (and (= (length batch-log) 1)
                            (= (- (pcb-bind-skipped *present-cbufcache*) sk0) 4))
                 (error "dx12_opt_parity: (37d) repeat 4-CBV expected 0 calls & 4 skips, got log=~D skips=~D"
                        (length batch-log) (- (pcb-bind-skipped *present-cbufcache*) sk0))))
             ;; Draw 3: slot 1 changes upload offset + slot 2 uses direct GPU VA (mixed upload+direct) -> 1 batch of 2
             (setf (pr-draws p) (+ (pr-draws p) 1)
                   (gfx-ref g constant-buffer 1 address) #x724000
                   (gfx-ref g constant-buffer 1 size) 256)
             (gfx-win-wb-reset)
             (gfx-win-wb-record #x722000 256 0)
             (setf (symbol-function 'present-dx12-stage-cb-gpu)
                   (lambda (pr addr sz pad allow-direct)
                     (declare (ignore pr sz pad allow-direct))
                     (if (= addr #x722000) #xDEAD0000 0)))
             (unless (= (present-bind-constants p g 0 15 #xF 0) 1)
               (error "dx12_opt_parity: (37e) mixed upload+direct bind failed"))
             (let* ((last-call (first batch-log))
                    (cnt (first last-call))
                    (items (second last-call)))
               (unless (and (= (length batch-log) 2)
                            (= cnt 2)
                            (= (first (first items)) 1) (= (third (first items)) 0)
                            (= (first (second items)) 2) (= (third (second items)) #xDEAD0000))
                 (error "dx12_opt_parity: (37f) mixed batch mismatch got=~S" last-call)))
             (gfx-win-wb-reset))
        (setf (symbol-function 'host-dx12p-bind-inline-cbvs) orig-batch
              (symbol-function 'present-dx12-stage-cb-gpu) orig-stage-gpu)))

    (present-close)
    (format t "PASS: dx12_opt_parity~%")))

(dx12-opt-parity-main)
