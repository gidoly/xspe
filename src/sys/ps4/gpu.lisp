;;;; gpu.lisp - the PS4's GPU events on the shared vkgfx presenter (loaded when XSPE_GPU_HAS_VK).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Submissions and interrupts live in gpucore.lisp; this file routes
;;;; pm4-event draws and compute dispatches through amdgrv -> core:grv ->
;;;; present:*vkgfx*. Non-Vulkan GPU hosts load presentgen.lisp instead.

(in-package :sys.ps4)

(defun gpu-drawn-count () (present:vgx-draws present:*vkgfx*))
(defun gpu-skip-count () (present:vgx-skips present:*vkgfx*))
(defun gpu-dispatch-count () (present:vgx-dispatches present:*vkgfx*))
(defun gpu-dispatch-skip-count () (present:vgx-dispatch-skips present:*vkgfx*))

(defparameter *vs-walk* (isel:make-gcn-walk :stage 0))
(defparameter *ps-walk* (isel:make-gcn-walk :stage 1))
(defparameter *cs-walk* (isel:make-gcn-walk :stage 2))
(defparameter *xl* (isel:make-gcn-xl))

(defun gpu-walk (lvp w pgm user &optional (nuser 16))
  "walk the GCN program at PGM with NUSER user SGPRs from USER -> 1 or 0"
  (declare (type lvp lvp) (type isel:gcn-walk w) (type u32 pgm user nuser))
  (let ((address (wrap 32 (ash (logior (pm4-reg lvp pgm) (ash (ldb (byte 8 0) (pm4-reg lvp (1+ pgm))) 32)) 8))))
    (when (= address 0) (return-from gpu-walk 0))
    (dotimes (i 16)
      (let ((v (if (< i nuser) (pm4-reg lvp (+ user i)) 0)))
        (setf (aref (isel:gw-table w) i) v (aref (isel:gw-sgpr w) i) v)))
    (let ((r (isel:gcn-walk-program w address)))
      (when (= r 0)
        (say 2 "gpu: stage " (udec (isel:gw-stage w)) " at " (hex address 8) " not walked: why "
             (udec (isel:gw-why w)) " after " (udec (isel:gw-n w)) " instructions")
        (when (>= *fmt-verbose* 2) (isel:amd-say-bad-src (isel:gw-bad-src w) 1)))
      r)))

(defun gpu-module (p w ps-ena extra)
  "compile or look up walked GCN stage W via amdgrv -> core:grv -> present-vkgfx-module"
  (declare (type present:present p) (type isel:gcn-walk w) (type u32 ps-ena) (type u64 extra))
  (let* ((cs (= (isel:gw-stage w) 2))
         (st (cond (cs (gfx-code shade-stage compute))
                   ((= (isel:gw-stage w) 1) (gfx-code shade-stage fragment))
                   (t (gfx-code shade-stage vertex)))))
    (declare (type u32 st))
    (present:present-vkgfx-module
      (present:*vkgfx* p (wrap 64 (logxor (isel:gw-hash w) (* ps-ena #x9E3779B9) extra)) st
       :sb-readonly (if cs 0 1) :lds-dwords (if cs (isel::gx-lds-dwords *xl*) 0)
       :local-x (if cs (isel::gx-cs-x *xl*) 0) :local-y (if cs (isel::gx-cs-y *xl*) 0) :local-z (if cs (isel::gx-cs-z *xl*) 0)
       :translate (isel:amdgrv-translate *xl* w ps-ena)
       :copy-iface (shade-iface-copy isel:*gs-iface* isel:*amdgrv-iface*)
       :failed-code (isel:gx-failed *xl*)
       :on-fail (when (>= *fmt-verbose* 2) (isel:amd-say-bad-src (isel:gx-bad-src *xl*) 1))))))

(defun gpu-texture-image (p g u)
  "ensure unit U's detiled image in the shared presenter cache -> slot+1 or 0"
  (declare (type present:present p) (type gfx g) (type u8 u))
  (let* ((code (gfx-ref g texture u format)) (side (gcn-format-block-side code))
         (gbytes (gcn-format-bytes code)) (w (gfx-ref g texture u width)) (h (gfx-ref g texture u height))
         (d (gfx-ref g texture u depth)) (wb (floor (+ w side -1) side)) (hb (floor (+ h side -1) side))
         (geo (pm4-texture-geometry g u)) (pitch (ldb (byte 32 0) geo)) (rows (ldb (byte 32 32) geo))
         (mode (gfx-ref g texture u tile-mode)) (base (wrap 32 (gfx-ref g texture u address))))
    (declare (type u32 code side gbytes w h d wb hb pitch rows mode base))
    (present:present-vkgfx-texture-image
      (present:*vkgfx* p g u w h d wb hb gbytes (= (gfx-ref g texture u layout) (gfx-code texture-layout amd-tiled))
       (present:present-vk-texture-shape-key g u) (* pitch rows d gbytes) x y z :allow-3d t :track-stats t)
      (wrap 32 (+ base (* (+ (* z pitch rows) (* y pitch)) gbytes)))
      (wrap 32 (+ base (* z pitch rows gbytes) (tile-offset mode (* 8 gbytes) x y pitch rows))))))

(defun gpu-prepare-textures (p g w first)
  "prepare walk W's sampled textures at units FIRST.. -> unit bitmask"
  (declare (type present:present p) (type gfx g) (type isel:gcn-walk w) (type u8 first))
  (let ((img (isel:gw-img w)))
    (present:present-vkgfx-prepare-textures
      (present:*vkgfx* p g first (min (isel:gw-nimg w) (if (= first 0) 16 4)) k u key :depth-rtt t :allow-3d t)
      (progn (gcn-derive-image g u img (* 12 k) (aref (isel:gw-img-shadow w) k)) (gfx-ref g texture u enable))
      (progn (dotimes (i 4) (setq key (present:present-mix key (aref img (+ (* 12 k) 8 i)))))
             (setq key (present:present-mix key (aref (isel:gw-img-shadow w) k))))
      (gpu-texture-image p g u))))

(defun gpu-draw (lvp)
  "run LVP's draw through the guest-agnostic presenter layer"
  (declare (type lvp lvp))
  (let* ((g (lvp-gfx lvp)) (ena (pm4-reg lvp isa.pm4::+spi-ps-input-ena+))
         (rect (if (= (pm4-reg lvp isa.pm4::+vgt-primitive-type+) #x11) 1 0)) (dclear 0) (cntl-hash 0))
    (declare (type u32 ena rect dclear) (type u64 cntl-hash))
    (present:present-vkgfx-draw
      (present:*vkgfx* g (lvp-draw-count lvp) (= (lvp-draw-index lvp) 1) p pg
       :rect-p (= rect 1)
       :walk-form (if (or (= (gpu-walk lvp *vs-walk* isa.pm4::+spi-shader-pgm-lo-vs+ isa.pm4::+spi-shader-user-data-vs-0+) 0)
                          (= (gpu-walk lvp *ps-walk* isa.pm4::+spi-shader-pgm-lo-ps+ isa.pm4::+spi-shader-user-data-ps-0+) 0))
                      0
                      (progn
                        (setq cntl-hash (pm4-ps-cntl-fill lvp isa.pm4::+spi-ps-input-cntl-0+ (isel::gx-ps-cntl *xl*)))
                        (setf (isel:gx-rect *xl*) rect) 1))
       :compile-vs (gpu-module p *vs-walk* 0 (* rect #x52454354))
       :compile-fs (gpu-module p *ps-walk* ena cntl-hash)
       :stage-data (present:present-vkgfx-stage-draw-data
                     (p isel:+gcn-data-buffers+ isel:+gcn-table-dwords+ *vs-walk* *ps-walk*
                      isel:gw-nbuf isel:gw-buf-addr isel:gw-buf-bytes isel:gw-buf-slot isel:gw-table isel:gw-tn
                      :rect-p (= rect 1) :indexed-p (= (lvp-draw-index lvp) 1) :count (lvp-draw-count lvp)
                      :rect-slot isel:+gcn-rect-indices+ :index-var k :index-form (pm4-index lvp k)))
       :prepare-textures (logior (gpu-prepare-textures p g *ps-walk* 0) (gpu-prepare-textures p g *vs-walk* 16))
       :clear-form (let ((aspects (pm4-depth-clear-aspects lvp g (present:pr-pass-depth p))))
                     (declare (type u32 aspects))
                     (setq dclear (if (and (logbitp 1 aspects) (logbitp 0 (pm4-reg lvp #xA000))) 1 0))
                     (unless (= aspects 0)
                       (present:present-clear-pass-rect p aspects 0 0.0 0.0 0.0 0.0
                                                        (min 1.0 (max 0.0 (bits-f32 (pm4-reg lvp #xA00B))))
                                                        (ldb (byte 8 0) (pm4-reg lvp #xA00A)) 0 0
                                                        (present:pr-pass-width p) (present:pr-pass-height p))))
       :patch-pipeline (when (= dclear 1) (setf (gfx-ref pg depth write) 0))
       :blend-r (bits-f32 (pm4-reg lvp #xA105)) :blend-g (bits-f32 (pm4-reg lvp #xA106))
       :blend-b (bits-f32 (pm4-reg lvp #xA107)) :blend-a (bits-f32 (pm4-reg lvp #xA108))
       :index-var k :index-form (pm4-index lvp k)))))

(defun gpu-dispatch (lvp)
  "run LVP's compute dispatch through the guest-agnostic presenter layer"
  (declare (type lvp lvp))
  (let* ((g (lvp-gfx lvp)) (w *cs-walk*) (x *xl*) (cs-img (present:vgx-cs-img present:*vkgfx*))
         (rsrc2 (pm4-reg lvp (+ isa.pm4::+compute-pgm-rsrc1+ 1)))
         (tx (ldb (byte 16 0) (pm4-reg lvp isa.pm4::+compute-num-thread-x+)))
         (ty (ldb (byte 16 0) (pm4-reg lvp (+ isa.pm4::+compute-num-thread-x+ 1))))
         (tz (ldb (byte 16 0) (pm4-reg lvp (+ isa.pm4::+compute-num-thread-x+ 2))))
         (lds (* 128 (ldb (byte 9 15) rsrc2))))
    (declare (type u32 rsrc2 tx ty tz lds))
    (present:present-vkgfx-dispatch
      (present:*vkgfx* p 20 (isel:gw-nsto w) (isel::gx-sto-format x) (isel:gw-hash w)
       rsrc2 tx ty tz lds (lvp-dispatch-x lvp) (lvp-dispatch-y lvp) (lvp-dispatch-z lvp) extra
       :walk-form (let ((ok (gpu-walk lvp w isa.pm4::+compute-pgm-lo+ isa.pm4::+compute-user-data-0+ (ldb (byte 5 1) rsrc2))))
                    (when (= ok 1)
                      (setf (isel::gx-cs-rsrc2 x) rsrc2 (isel::gx-cs-x x) tx (isel::gx-cs-y x) ty (isel::gx-cs-z x) tz
                            (isel::gx-lds-dwords x) lds))
                    ok)
       :prepare-storage (present:pair-prepare-storage-images
                          ((present:vgx-pc present:*vkgfx*) p g (isel:gw-nsto w) (isel::gx-sto-format x) 16 k u :post-reject-vk t)
                          (progn (dotimes (i 12) (setf (aref cs-img (+ (* 12 k) i)) (if (< i 8) (aref (isel:gw-sto w) (+ (* 8 k) i)) 0)))
                                 (gcn-derive-image g u cs-img (* 12 k) 0))
                          (gpu-texture-image p g u))
       :prepare-textures (gpu-prepare-textures p g w 0)
       :compile-module (gpu-module p w 0 extra)
       :stage-data (present:pair-stage-compute-data p (isel:gw-nbuf w) (isel:gw-buf-addr w) (isel:gw-buf-bytes w)
                                                    (isel:gw-buf-slot w) (isel:gw-table w) (isel:gw-tn w)
                                                    (present:pc-cs-buf-off (present:vgx-pc present:*vkgfx*)) isel:+gcn-data-buffers+)
       :nbuf (isel:gw-nbuf w) :buf-wr (isel:gw-buf-wr w) :buf-addr (isel:gw-buf-addr w) :buf-bytes (isel:gw-buf-bytes w)
       :addr-var addr :on-writeback (pm4-meta-cleared lvp addr)))))

(defun pm4-event (lvp kind)
  (declare (type lvp lvp) (type u8 kind))
  (let ((vx present:*vkgfx*))
    (when (= kind +pm4-event-draw+)
      (let ((skips (present:vgx-skips vx)))
        (gpu-draw lvp)
        (unless (= skips (present:vgx-skips vx))
          (say 2 "gpu: draw " (udec (lvp-draws lvp)) " skipped: why " (udec (present:vgx-why vx))
               " failed op " (hex (present:vgx-failed-op vx) 1) " walks " (udec (isel:gw-why *vs-walk*))
               " " (udec (isel:gw-why *ps-walk*)))
          (when (and (>= *fmt-verbose* 2) (> (present:vgx-failed-op vx) 0) (< (present:vgx-failed-op vx) #x10000))
            (host-write-string "gpu: failed opcode ")
            (isa.gcn:gcn-say-op (- (present:vgx-failed-op vx) 1))
            (host-newline)))))
    (when (= kind +pm4-event-dispatch+)
      (let ((skips (present:vgx-dispatch-skips vx)))
        (gpu-dispatch lvp)
        (say 2 "gpu: dispatch " (udec (lvp-dispatches lvp)) " " (udec (lvp-dispatch-x lvp)) "x" (udec (lvp-dispatch-y lvp))
             "x" (udec (lvp-dispatch-z lvp)) " threads " (hex (pm4-reg lvp #x2E07) 1) " " (hex (pm4-reg lvp #x2E08) 1)
             " " (hex (pm4-reg lvp #x2E09) 1) " rsrc2 " (hex (pm4-reg lvp #x2E13) 1)
             " skips " (udec (- (present:vgx-dispatch-skips vx) skips)) " why " (udec (present:vgx-dispatch-why vx))
             " failed op " (hex (present:vgx-failed-op vx) 1) " walk " (udec (isel:gw-why *cs-walk*))))))
  (when (>= *fmt-verbose* 2)
    (let ((gfx (lvp-gfx lvp)))
      (cond ((= kind +pm4-event-draw+)
             (gpu-list-program 0 (gs program (gfx-code shade-stage vertex) identity))
             (gpu-list-program 1 (gs program (gfx-code shade-stage fragment) identity)))
            ((= kind +pm4-event-dispatch+)
             (gpu-list-program 2 (ash (logior (pm4-reg lvp #x2E0C) (ash (ldb (byte 8 0) (pm4-reg lvp #x2E0D)) 32)) 8))))))
  nil)
