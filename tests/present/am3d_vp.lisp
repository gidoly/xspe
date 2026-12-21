;;;; am3d_vp.lisp - Solver-driven GPU VP+FP placement, lazy CPU shader skip, and RDNA GPU-VP PM4 checks
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-am3d-vp
  (:use :cl :core :isa.rsx :isa.rdna :present))

(in-package :test-am3d-vp)

(defconstant +w+ 64)
(defconstant +h+ 64)
(defconstant +io+ #x10000000)
(defconstant +control+ #x0FFFF000)
(defconstant +labels+ #x0FF00000)

;;; ---- 1. Declarative core:passplan joint (:shade-vp -> :shade-fp) solver checks across host profiles

(define-passplan-rt-table init-pp-rdna :rdna)
(define-passplan-rt-table init-pp-phoenix :rdna-apu-phoenix)

(defun check-dag-placement (label init-fn dom-cpu mem-host mem-dev vcnt px gpu-res)
  (let ((tbl (make-pp-rt-table))
        (dag (make-pp-rt-dag)))
    (funcall init-fn tbl)
    (pp-rt-dag-reset dag)
    (pp-rt-dag-add-op dag +pp-op-shade-vp+ vcnt (* vcnt 64) 1 2 mem-host #xFFFFFFFF +pp-flag-fused-launch+ 0)
    (pp-rt-dag-add-op dag +pp-op-shade-fp+ px (* px 4) 2 3 #xFFFFFFFF
                      (if (= gpu-res 1) mem-dev #xFFFFFFFF) +pp-flag-fused-launch+ 0)
    (pp-rt-solve-dag dag tbl)
    (let ((d-vp (aref (ppd-op-domain dag) 0))
          (d-fp (aref (ppd-op-domain dag) 1)))
      (format t "dag ~A: vp=~A fp=~A~%" label
              (if (= d-vp dom-cpu) "cpu" "gpu")
              (if (= d-fp dom-cpu) "cpu" "gpu"))
      (values (= d-vp dom-cpu) (= d-fp dom-cpu)))))

(multiple-value-bind (vp-tiny fp-tiny)
    (check-dag-placement "rdna-tiny-host" #'init-pp-rdna
                         (passplan-domain-index :rdna :cpu)
                         (passplan-mem-index :rdna :host)
                         (passplan-mem-index :rdna :device) 3 16 0)
  (multiple-value-bind (vp-big fp-big)
      (check-dag-placement "rdna-big" #'init-pp-rdna
                           (passplan-domain-index :rdna :cpu)
                           (passplan-mem-index :rdna :host)
                           (passplan-mem-index :rdna :device) 1200 16384 0)
    (multiple-value-bind (vp-res fp-res)
        (check-dag-placement "rdna-gpu-res" #'init-pp-rdna
                             (passplan-domain-index :rdna :cpu)
                             (passplan-mem-index :rdna :host)
                             (passplan-mem-index :rdna :device) 6 4096 1)
      (multiple-value-bind (vp-phx fp-phx)
          (check-dag-placement "phoenix-med" #'init-pp-phoenix
                               (passplan-domain-index :rdna-apu-phoenix :cpu)
                               (passplan-mem-index :rdna-apu-phoenix :host)
                               (passplan-mem-index :rdna-apu-phoenix :host) 64 2048 0)
        (unless (and vp-tiny fp-tiny
                     (not vp-big) (not fp-big)
                     (not vp-res) (not fp-res)
                     (not vp-phx) (not fp-phx))
          (error "present_am3d_vp: passplan joint (:shade-vp -> :shade-fp) placement invariant failed"))))))

;;; ---- 2. PM4 packet & register-dedup verifier for inline GPU compute VP + DRAW_INDEX_AUTO / DRAW_INDEX_2

(defvar *vp-pkt-dispatch* 0)
(defvar *vp-pkt-draw-auto* 0)
(defvar *vp-pkt-draw-idx2* 0)
(defvar *vp-pkt-idx-type32* 0)
(defvar *vp-idx2-maxsize-ok* 0)
(defvar *vp-sh-pgm-lo* 0)
(defvar *vp-sh-cs-init* 0)
(defvar *vp-sh-user0* 0)
(defvar *vp-saw-cull-back-ccw* 0)
(defvar *vp-saw-cull-back-cw* 0)

(defun present::am3d-on-submit (ib-dwords)
  (let* ((g present::*am*)
         (m (aref (amdgpu-bo-map g) present::*am3d-bo-ib*))
         (base (* present::*am3d-ring-cur* present::*am3d-ring-ib-slot*))
         (i 0))
    (loop while (< i ib-dwords) do
      (let ((w (host-amdgpu-map-read32 m (+ base (* i 4)))))
        (cond
          ((= w #xFFFF1000) (incf i))
          ((= (ldb (byte 2 30) w) 3)
           (let ((op (ldb (byte 8 8) w))
                 (cnt (+ (ldb (byte 14 16) w) 1)))
             (cond
               ((= op isa.rdna::+pm4-dispatch-direct+) (incf *vp-pkt-dispatch*))
               ((= op isa.rdna::+pm4-draw-index-auto+) (incf *vp-pkt-draw-auto*))
               ((= op isa.rdna::+pm4-index-type+)
                (when (= (host-amdgpu-map-read32 m (+ base (* (+ i 1) 4))) 1)
                  (incf *vp-pkt-idx-type32*)))
               ((= op isa.rdna::+pm4-draw-index-2+)
                (let ((max-sz (host-amdgpu-map-read32 m (+ base (* (+ i 1) 4))))
                      (icnt   (host-amdgpu-map-read32 m (+ base (* (+ i 4) 4)))))
                  (incf *vp-pkt-draw-idx2*)
                  (when (and (= max-sz icnt) (= icnt 6))
                    (incf *vp-idx2-maxsize-ok*))))
               ((= op isa.rdna::+pm4-set-sh-reg+)
                (let ((reg (host-amdgpu-map-read32 m (+ base (* (+ i 1) 4)))))
                  (cond
                    ((= reg isa.rdna::+sh-compute-pgm-lo+) (incf *vp-sh-pgm-lo*))
                    ((= reg isa.rdna::+sh-compute-num-thread-x+) (incf *vp-sh-cs-init*))
                    ((= reg isa.rdna::+sh-compute-user-data-0+) (incf *vp-sh-user0*)))))
               ((= op isa.rdna::+pm4-set-context-reg+)
                (let ((reg (host-amdgpu-map-read32 m (+ base (* (+ i 1) 4)))))
                  (dotimes (k (- cnt 1))
                    (when (= (+ #x28000 (* 4 (+ reg k))) isa.rdna::+reg-pa-su-sc-mode-cntl+)
                      (let ((v (host-amdgpu-map-read32 m (+ base (* (+ i 2 k) 4)))))
                        (when (= (logand v 7) 2) (incf *vp-saw-cull-back-ccw*))
                        (when (= (logand v 7) 6) (incf *vp-saw-cull-back-cw*))))))))
             (incf i (+ 1 cnt))))
          (t (incf i))))))
  nil)

;;; ---- 3. End-to-end RSX GPU-VP scene: tri-list + quad-list + tri-strip + tri-fan + culling + VP dedup

(defun vp-scale-col ()
  (loop for i in (list (isa.rsx::vp-assemble :vec 'isa.rsx::vmul :vres t :dst 0 :isrc 0 :csrc 0
                                             :src0 (isa.rsx::vp-src-bits :input 0)
                                             :src1 (isa.rsx::vp-src-bits :const 0))
                       (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 1 :isrc 3
                                             :src0 (isa.rsx::vp-src-bits :input 0) :end t))
        append (loop for k below 4 collect (ldb (byte 32 (* 32 (- 3 k))) i))))

(defun vp-pos-col ()
  (loop for i in (list (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 0 :isrc 0
                                             :src0 (isa.rsx::vp-src-bits :input 0))
                       (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 1 :isrc 3
                                             :src0 (isa.rsx::vp-src-bits :input 0) :end t))
        append (loop for k below 4 collect (ldb (byte 32 (* 32 (- 3 k))) i))))

(defun fp-col ()
  (isa.rsx::fp-memory-words
   (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 0 :attr 1 :src0 (isa.rsx::fp-src-bits :input 0) :end t))))

(defun mk-draw (mode first count)
  `((NV4097_SET_BEGIN_END ,mode) (NV4097_DRAW_ARRAYS ,(logior first (ash (- count 1) 24))) (NV4097_SET_BEGIN_END 0)))

(setq isa.rdna::*amdgpu-ref-mode* :amdgpu
      isa.rdna::*amdgpu-ref-nodes* '((149 #x13C0))
      isa.rdna::*amdgpu-ref-trace* nil
      present::*am3d-ib-bytes*     #x30000
      present::*am3d-sh-bytes*     #x80000
      present::*am3d-ka-bytes*     #x18000
      present::*am3d-up-bytes*     #x30000
      present::*am3d-color-bytes*  #x40000
      present::*am3d-depth-bytes*  #x40000
      present::*am3d-tex-bytes*    #x10000
      present::*am3d-rb-bytes*     #x40000
      present::*am3d-dispatch-mode* 2
      present::*am3d-gfx-force-emit* 1)

(present-open +w+ +h+ 2)
(let* ((r (make-rsx))
       (src `((NV4097_SET_CONTEXT_DMA_COLOR_A #xFEED0000 #xFEED0000)
              (NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16) #x148 ,(* 4 +w+) 0 #x10000)
              (NV4097_SET_SURFACE_PITCH_Z ,(* 4 +w+))
              (NV4097_SET_SURFACE_COLOR_TARGET 1)
              (NV4097_SET_VIEWPORT_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
              (NV4097_SET_VIEWPORT_OFFSET 32.0 32.0 0.5 0.0 32.0 -32.0 0.5 0.0)
              (NV4097_SET_SCISSOR_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
              (NV4097_SET_CLEAR_RECT_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
              (NV4097_SET_COLOR_CLEAR_VALUE #xFF102030)
              (NV4097_CLEAR_SURFACE #xF0)
              (NV4097_SET_TRANSFORM_PROGRAM_LOAD 0)
              (NV4097_SET_TRANSFORM_PROGRAM ,@(vp-scale-col))
              (NV4097_SET_TRANSFORM_PROGRAM_START 0)
              (NV4097_SET_TRANSFORM_CONSTANT_LOAD 0)
              (NV4097_SET_TRANSFORM_CONSTANT ,(f32-bits 1.0) ,(f32-bits 1.0) ,(f32-bits 1.0) ,(f32-bits 1.0))
              (NV4097_SET_VERTEX_ATTRIB_OUTPUT_MASK 3)
              (NV4097_SET_SHADER_CONTROL #x40)
              (NV4097_SET_SHADER_PROGRAM #x20001)
              (NV4097_SET_VERTEX_DATA_ARRAY_OFFSET #x80100000 0 0 #x80101000)
              (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x1042 0 0 #x0444)
              ;; 1. Triangle list (DRAW_INDEX_AUTO) with CCW cull-back
              (NV4097_SET_CULL_FACE_ENABLE 1)
              (NV4097_SET_FRONT_FACE #x0901) (NV4097_SET_CULL_FACE #x0405)
              ,@(mk-draw 5 0 3)
              ;; 2. Quad list (INDEX_TYPE=32 + DRAW_INDEX_2, 4 verts -> 6 indices, same VP -> dedup!)
              (NV4097_SET_FRONT_FACE #x0900)
              ,@(mk-draw 8 0 4)
              ;; 3. Triangle strip (DRAW_INDEX_2, 4 verts -> 6 indices, same VP -> dedup!)
              ,@(mk-draw 6 0 4)
              ;; 4. Triangle fan (DRAW_INDEX_2, 4 verts -> 6 indices, second VP -> 2nd PGM_LO write)
              (NV4097_SET_TRANSFORM_PROGRAM_LOAD 0)
              (NV4097_SET_TRANSFORM_PROGRAM ,@(vp-pos-col))
              (NV4097_SET_TRANSFORM_PROGRAM_START 0)
              ,@(mk-draw 7 0 4)
              (GCM_FLIP_COMMAND 0)
              done (:jump done)))
       (cmds (rsx-assemble #x1000 src))
       (end (cdr (assoc 'done (rsx-assemble-labels #x1000 src)))))
  (setf (rsx-io-base r) +io+ (rsx-io-size r) #x1000000
        (rsx-control r) +control+ (rsx-label-base r) +labels+
        (aref (rsx-display-width r) 0) +w+ (aref (rsx-display-height r) 0) +h+
        (aref (rsx-display-pitch r) 0) (* 4 +w+) (rsx-display-count r) 1)
  (loop for (x y z w col) in '((-0.8 -0.8 0.5 1.0 #xFFFF2020)
                               ( 0.8 -0.8 0.5 1.0 #xFF20FF20)
                               ( 0.8  0.8 0.5 1.0 #xFF2020FF)
                               (-0.8  0.8 0.5 1.0 #xFFFFFF20))
        for i from 0 do
        (mem-write 32 (+ +io+ #x100000 (* 16 i) 0) (f32-bits x))
        (mem-write 32 (+ +io+ #x100000 (* 16 i) 4) (f32-bits y))
        (mem-write 32 (+ +io+ #x100000 (* 16 i) 8) (f32-bits z))
        (mem-write 32 (+ +io+ #x100000 (* 16 i) 12) (f32-bits w))
        (mem-write 32 (+ +io+ #x101000 (* 4 i)) col))
  (loop for w in (fp-col) for i from 0 do (mem-write 32 (+ #xC0020000 (* 4 i)) w))
  (loop for w in cmds for i from 0 do (mem-write 32 (+ +io+ #x1000 (* 4 i)) w))
  (mem-write 32 (+ +control+ 4) #x1000)
  (mem-write 32 +control+ end)
  (rsx-run r 1000))

(format t "vp-gpu: draws=~D compiled=~D refused=~D routed=~D cpu_tris=~D cpu_frags=~D~%"
        present::*am3d-vp-draws* present::*am3d-vp-compiled* present::*am3d-vp-refused*
        present::*am3d-pp-vp-gpu-routed* present::*sw-tris* present::*sw-frag-total*)
(format t "vp-pm4: dispatches=~D draw_auto=~D draw_idx2=~D idx32=~D maxsize_ok=~D pgm_lo=~D cs_init=~D user0=~D cull=(ccw=~D,cw=~D)~%"
        *vp-pkt-dispatch* *vp-pkt-draw-auto* *vp-pkt-draw-idx2* *vp-pkt-idx-type32*
        *vp-idx2-maxsize-ok* *vp-sh-pgm-lo* *vp-sh-cs-init* *vp-sh-user0*
        *vp-saw-cull-back-ccw* *vp-saw-cull-back-cw*)
(unless (and (= present::*am3d-vp-draws* 4)
             (= present::*am3d-vp-compiled* 2)
             (= present::*am3d-vp-refused* 0)
             (= present::*am3d-pp-vp-gpu-routed* 4)
             (= present::*sw-tris* 0)
             (= present::*sw-frag-total* 0)
             (= *vp-pkt-dispatch* 4)
             (= *vp-pkt-draw-auto* 2) ; 1 clear + 1 tri-list draw
             (= *vp-pkt-draw-idx2* 3) ; quad-list + tri-strip + tri-fan
             (= *vp-pkt-idx-type32* 3)
             (= *vp-idx2-maxsize-ok* 3)
             (= *vp-sh-pgm-lo* 2)     ; deduped across draws 1..3, reloaded for draw 4
             (= *vp-sh-cs-init* 1)    ; emitted once per IB
             (= *vp-sh-user0* 4)      ; 1 kernarg bind per draw
             (= *vp-saw-cull-back-ccw* 1)
             (= *vp-saw-cull-back-cw* 1))
  (error "present_am3d_vp: GPU-VP PM4/dedup invariant check failed"))
(present-close)
