;;;; vkstate.lisp - the Vulkan presenter state struct and scratch objects.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(define-present-state
  (layout 0 :type u64)
  (vs 0 :type u64)
  (fs 0 :type u64)
  ;; the masked clear's fragment shaders by the rendering's attachments (2..4; 1 is FS), made at first use
  (cfs (make-array 5 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (5)))
  ;; integer masked clear shaders (num-kind 1 UINT, 2 SINT): vertex by kind, fragment by (kind - 1) * 4 + att
  (cvs (make-array 3 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (3)))
  (cifs (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8)))
  ;; textured quad fragment shaders (slot 0: no discard, slots 1..7: alpha compare-op 0..6)
  (tex-fs (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8)))
  ;; pass target memo and open-pass serial (ScarletNX#3173 continuation path, [SCARLETNX])
  (pass-serial 0 :type u64)
  (pass-cached 0 :type u1)
  (pass-caddr (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (4)))
  (pass-cfmt (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (pass-daddr 0 :type u64)
  (pass-dfmt 0 :type u32)
  (pass-layers 1 :type u32)
  (pass-hits 0 :type u64)
  ;; kept draw resolve (actual entry key kept when reused) and continuation counts
  (kept-valid 0 :type u8)
  (kept-key 0 :type u64)
  (kept-pipeline 0 :type u64)
  (kept-vs 0 :type u64)
  (kept-fs 0 :type u64)
  (kept-pass-serial 0 :type u64)
  (cont-taken 0 :type u64)
  (cont-why (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (4)))
  ;; dynamic state and vertex-buffer bindings kept on the open command buffer
  (dyn-valid 0 :type u1)
  (dyn-vp-x 0 :type u32) (dyn-vp-y 0 :type u32) (dyn-vp-w 0 :type u32) (dyn-vp-h 0 :type u32)
  (dyn-vp-min 0 :type u32) (dyn-vp-max 0 :type u32)
  (dyn-sc-x 0 :type (signed-byte 32)) (dyn-sc-y 0 :type (signed-byte 32))
  (dyn-sc-w 0 :type u32) (dyn-sc-h 0 :type u32)
  (dyn-dtest 0 :type u1) (dyn-dwrite 0 :type u1) (dyn-dcmp 0 :type u8)
  (dyn-cull 0 :type u8) (dyn-face 0 :type u8) (dyn-ref0 0 :type u32) (dyn-ref1 0 :type u32)
  (dyn-bc-r 0 :type u32) (dyn-bc-g 0 :type u32) (dyn-bc-b 0 :type u32) (dyn-bc-a 0 :type u32)
  (vb-valid 0 :type u32)
  (vb-buf (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (16)))
  (vb-off (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (16)))
  ;; index buffer binding kept across indexed draws on the same command buffer
  (ib-cb 0 :type u64) (ib-buf 0 :type u64) (ib-off 0 :type u64) (ib-type 0 :type u8)
  (ib-binds 0 :type u64) (ib-kept 0 :type u64)
  (ib-why (make-array 5 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (5)))
  ;; occlusion query active for the next draw (SAMPLES_PASSED / ZPASS_PIXEL_CNT)
  (zpass-count 0 :type u1))

(declaim (type present *present*) (type vk-arena *present-arena*) (type gfx *present-gfx*))
(defvar *present* (make-present))
(defvar *present-arena* (make-vk-arena))
(defvar *present-gfx* (make-gfx))       ; scratch: the state a rendering or a pipeline is made from
(defvar *present-clear-gfx* (make-gfx)) ; scratch: the masked clear's pipeline state
