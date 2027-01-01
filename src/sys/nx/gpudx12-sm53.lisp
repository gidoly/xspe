;;;; gpudx12-sm53.lisp - SM53/SM86 DXIL shader translator (MXDXIL) and program-cache entry points for Switch/Switch 2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after gpupresent.lisp when XSPE_GPU=dx12. Keeping the load-time SAT
;;;; translator and its MXDXIL entry points separate from gpupresent.lisp lets
;;;; check-machines.py validate the DX12 draw/clear/writeback/present paths in
;;;; seconds without running a live 255-instruction SM53/SM86 SAT search.

(in-package :isel)

(defmacro mx-dx12-sm53 (sm53 &optional sm86)
  (if (gethash 'isa.nvsass::sm53 core::*isas*) sm53 sm86))

(defmacro define-mx-dx12-xl ()
  (let* ((exact (not (eq (build-value :mode :hle) :hle)))
         ;; DXIL SM 6.0 does not guarantee f32 denorm flush or preserve, so exact mode uses software-flushed FTZ
         ;; plans (:dxil-float-swflush, exact under both flushing and preserving GPUs) and integer exact FFMA.
         (dxil-hosts (if exact
                         '(:dxil-float-swflush)
                         '(:dxil-float-flush-any :dxil-float-any))))
    (if (gethash 'isa.nvsass::sm53 core::*isas*)
        `(progn
           (define-handle-tracker mxdx12::mx-dx12-track-handle
             :isa isa.nvsass::sm53 :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard
             :skip isa.nvsass::sm53-sched-p :code-words 16384 :arrays ((isa.nvsass::*sm53-cb* 16384)))
           (define-grv-translator mxdxil :isa isa.nvsass::sm53 :hosts ,dxil-hosts
             :backend :dxil :uniform-range 65536
             :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
             :combine isa.nvsass::*sm53-modifier-sets* :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th :sv isa.nvsass::sv)
             :track-handle mxdx12::mx-dx12-track-handle :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :banks 18))
             :const-read dev.gpu.nvgpu:mx-vk-const-word
             :code-words 16384
             :names ,isa.nvsass:*sm53-xl-names*))
        `(define-sm86-translator mxdxil :ir :dxil :hosts ,dxil-hosts))))

(define-mx-dx12-xl)

(in-package :mxdx12)

(defvar *mx-dx12-xl* (isel::make-mxdxil-xl))

(defun mx-dx12-load (x stage a b half)
  (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 64) a b) (type (unsigned-byte 32) half))
  (let ((k (if (= a 0) 0 1)) (code (isel::mxdxil-code x)) (ent (isel::mxdxil-part-entry x)) (end (isel::mxdxil-part-end x)))
    (declare (type (unsigned-byte 32) k))
    (isel::mx-dx12-sm53
     (if (= (mxgfx-sph-prepare a b *mx-dx12-sph-a* *mx-dx12-sph-b* *mx-dx12-sph* stage (isel::mxdxil-iface x)
                               (isel::mxdxil-in-map x) (isel::mxdxil-in-scale x) (isel::mxdxil-out-word x)
                               (isel::mxdxil-out-reg x)) 0)
         0
         (progn (unless (= a 0) (mx-load-shader-part a code ent end 0 0 half))
                (mx-load-shader-part b code ent end k (* k half) half) (setf (isel::mxdxil-parts x) (+ k 1)) 1))
     (if (or (/= (mx-sph4-read b *mx-dx12-sph4-b*) 0) (/= (mx-load-code128 b code (* k half) half) 0)
             (and (= a 0) (= (isel::mxdxil-setup-sph4 x *mx-dx12-sph4-b* stage 1) 0))
             (and (/= a 0) (or (/= (mx-sph4-read a *mx-dx12-sph4-a*) 0) (/= (mx-load-code128 a code 0 half) 0)
                               (= (isel::mxdxil-setup-dual-vs x *mx-dx12-sph4-a* 0 half *mx-dx12-sph4-b* half (* 2 half)) 0))))
         0 (progn (when (= a 0) (setf (aref ent 0) 0 (aref end 0) half)) 1)))))

(defun mx-dx12-translate (stage a b base-key tex-types flip-y origin-bottom depth-neg-one &optional (surf-formats 0) (attr-def 4))
  (declare (type (unsigned-byte 8) stage flip-y origin-bottom depth-neg-one) (type (unsigned-byte 64) a b tex-types) (type (unsigned-byte 32) base-key surf-formats attr-def))
  (let* ((x *mx-dx12-xl*) (half (isel::mx-dx12-sm53 (if (= a 0) 8192 4096) (if (= a 0) 4096 2048))) (h 0))
    (declare (type (unsigned-byte 32) half) (type (unsigned-byte 64) h))
    (multiple-value-bind (ubase ucount) (mxgfx-stage-unit-range stage)
      (declare (type (unsigned-byte 32) ubase ucount))
      (setf (isel::mxdxil-stage x) stage (isel::mxdxil-tex-types x) tex-types
            (isel::mxdxil-surf-formats x) surf-formats
            (isel::mxdxil-unit-base x) ubase (isel::mxdxil-unit-count x) ucount
            (isel::mxdxil-in-attr-types x) (if (= stage (gfx-code shade-stage vertex)) base-key 0)
            (isel::mxdxil-out-rt-types x) (if (= stage (gfx-code shade-stage fragment)) base-key 0)
            (isel::mxdxil-flip-y x) flip-y
            (isel::mxdxil-origin-bottom x) origin-bottom
            (isel::mxdxil-depth-neg-one x) depth-neg-one))
    (if (= (mx-dx12-load x stage a b half) 0)
        (setf (isel::mxdxil-why x) 255)
        (let ((tess-bad 0))
          (declare (type (unsigned-byte 8) tess-bad))
          (when (= stage (gfx-code shade-stage fragment))
            (setf (sif-early-z (isel::mxdxil-iface x)) (if (/= (gfx-ref *mx-gfx* depth early-z) 0) 1 0)))
          (unless (= stage (gfx-code shade-stage fragment))
            (dev.gpu.nvgpu:mx-sph-attr-default (isel::mxdxil-iface x) (isel::mxdxil-out-word x) attr-def))
          (when (= stage (gfx-code shade-stage geometry))
            (setf (sif-gs-in-prim (isel::mxdxil-iface x)) (ldb (byte 8 0) base-key)))
          (when (or (= stage (gfx-code shade-stage tess-control))
                    (= stage (gfx-code shade-stage tess-eval)))
            (let ((iface (isel::mxdxil-iface x))
                  (pp-in (ldb (byte 8 16) base-key)))
              (declare (type (unsigned-byte 8) pp-in))
              (dev.gpu.nvgpu::mx-sph-tess-params iface (ldb (byte 16 0) base-key))
              (if (= stage (gfx-code shade-stage tess-control))
                  (when (and (/= pp-in 0) (/= (sif-tess-patch-verts iface) pp-in))
                    (setq tess-bad 1))
                  (when (/= pp-in 0)
                    (setf (sif-tess-patch-verts iface) pp-in)))))
          (if (/= tess-bad 0)
              (setf (isel::mxdxil-why x) 255)
              (let ((so-on (if (and (= stage (gfx-code shade-stage vertex))
                                    (/= (gfx-ref *mx-gfx* stream-out enable) 0))
                               (grv-so-load-from-gfx *mx-gfx* (isel::mxdxil-iface x))
                               0))
                    (len (progn
                           (setq isel:*gd-uav-img-base* (if (= stage (gfx-code shade-stage fragment)) 8 0))
                           (let ((n (isel::mxdxil-translate-parts x 0)))
                             (setq isel:*gd-uav-img-base* 0)
                             n))))
                (declare (type (unsigned-byte 32) so-on len) (ignorable so-on))
                (grv-so-clear)
                (when (> len 0)
                  (if (/= (logand (isel::mxdxil-bank-mask x) #xFFFC0000) 0)
                      (setf (isel::mxdxil-why x) 253)
                      (when (= (setq h (present:present-dx12gfx-make-shader (isel::mxdxil-words x) len)) 0)
                        (setf (isel::mxdxil-why x) 254))))))))
    (let* ((k (if (= a 0) 0 1))
           (pe (aref (isel::mxdxil-part-entry x) k))
           (pl (aref (isel::mxdxil-part-last x) k))
           (wa (if (= a 0) 0
                   (if (= (isel::mxdxil-why x) 255) (isel::mx-dx12-sm53 20 32)
                       (mxgfx-part-words 0 (aref (isel::mxdxil-part-last x) 0)))))
           (wb (if (or (= (isel::mxdxil-why x) 255) (< pl pe)) (isel::mx-dx12-sm53 20 32)
                   (mxgfx-part-words pe pl)))
           (so-hash (if (= stage (gfx-code shade-stage vertex))
                        (gfx-so-layout-hash *mx-gfx*) 0))
           (ts-p (or (= stage (gfx-code shade-stage tess-control)) (= stage (gfx-code shade-stage tess-eval))))
           (key0 (logxor (mxgfx-prog-key stage (if ts-p (ldb (byte 16 0) base-key) base-key) tex-types)
                         (ash (the (unsigned-byte 64) flip-y) 40)
                         (ash (the (unsigned-byte 64) depth-neg-one) 41)
                         (ash (the (unsigned-byte 64) origin-bottom) 48)
                         (if (and (= stage (gfx-code shade-stage fragment)) (/= (gfx-ref *mx-gfx* depth early-z) 0)) (ash 1 49) 0)
                         (if ts-p (ash (the (unsigned-byte 64) (ldb (byte 8 16) base-key)) 50) 0)
                         (if (= so-hash 0) 0 (ash (the (unsigned-byte 64) (+ 1 (mod so-hash 7))) 61))))
           (key (logxor (if (= surf-formats 0) key0
                            (logxor key0 (wrap 64 (* (logior #x100000000 (the (unsigned-byte 64) surf-formats)) #x9E3779B97F4A7C15))))
                        (dev.gpu.nvgpu:mx-attr-default-key stage attr-def)))
           (idx (present:present-dx12gfx-store-prog
                 b a stage key (mxgfx-program-hash b wb a wa)
                 h (logior (ldb (byte 18 0) (isel::mxdxil-bank-mask x))
                           (ash (the (unsigned-byte 64) (logand (isel::mxdxil-tex-used x) #xFF)) 18)
                           (ash (the (unsigned-byte 64) (isel::mxdxil-surf-used x)) 26)
                           (ash (the (unsigned-byte 64) (isel::mxdxil-surf-written x)) 34)
                           (ash (the (unsigned-byte 64) (logand (isel::mxdxil-surf-dims x) #xFFFF)) 42)
                           (if (= (isel::mxdxil-win-written x) 1) (ash 1 61) 0)
                           (if (/= (isel::mxdxil-tex-used x) 0) (ash 1 62) 0)
                           (if (= (isel::mxdxil-win-used x) 1) (ash 1 63) 0))
                 (logior wb (ash wa 32)))))
      (declare (type (unsigned-byte 32) k pe pl wa wb idx) (type (unsigned-byte 64) key0 key))
      (when (and (/= h 0) (= stage (gfx-code shade-stage tess-eval)))
        (present::progs-set-in-mask idx (core:grv-iface-varying-in-mask (isel::mxdxil-iface x))))
      (when (or (/= h 0) (/= (isel::mxdxil-surf-used x) 0))
        (let ((ubase (isel::mxdxil-unit-base x)) (ucnt (min 32 (isel::mxdxil-unit-count x))))
          (declare (type (unsigned-byte 32) ubase ucnt))
          (dotimes (u ucnt)
            (let ((slot (+ ubase u)) (tw (aref (isel::mxdxil-tex-word x) u)))
              (declare (type (unsigned-byte 32) slot tw))
              (when (and (< slot 32) (/= tw #xFFFFFFFF)
                         (or (logbitp slot (isel::mxdxil-tex-used x))
                             (and (< slot 8) (logbitp slot (isel::mxdxil-surf-used x)))))
                (present::progs-set-unit idx slot (mxgfx-pack-unit-word tw (aref (isel::mxdxil-tex-flags x) slot)
                                                                        (aref (isel::mxdxil-tex-dim x) slot)))
                (present::progs-set-unit-bindless idx slot (aref (isel::mxdxil-tex-bindless x) u)))))))
      idx)))

(defun mx-dx12-program (stage base-key tex-types flip-y origin-bottom depth-neg-one &optional (surf-formats 0) (attr-def 4))
  (declare (type (unsigned-byte 8) stage flip-y origin-bottom depth-neg-one) (type (unsigned-byte 32) base-key surf-formats attr-def) (type (unsigned-byte 64) tex-types))
  (let* ((gfx *mx-gfx*) (b (gs program stage identity)) (a (gs program stage prefix))
         (so-hash (if (= stage (gfx-code shade-stage vertex))
                      (gfx-so-layout-hash gfx) 0))
         (ts-p (or (= stage (gfx-code shade-stage tess-control)) (= stage (gfx-code shade-stage tess-eval))))
         (key0 (logxor (mxgfx-prog-key stage (if ts-p (ldb (byte 16 0) base-key) base-key) tex-types)
                       (ash (the (unsigned-byte 64) flip-y) 40)
                       (ash (the (unsigned-byte 64) depth-neg-one) 41)
                       (ash (the (unsigned-byte 64) origin-bottom) 48)
                       (if (and (= stage (gfx-code shade-stage fragment)) (/= (gfx-ref *mx-gfx* depth early-z) 0)) (ash 1 49) 0)
                       (if ts-p (ash (the (unsigned-byte 64) (ldb (byte 8 16) base-key)) 50) 0)
                       (if (= so-hash 0) 0 (ash (the (unsigned-byte 64) (+ 1 (mod so-hash 7))) 61))))
         (key (logxor (if (= surf-formats 0) key0
                          (logxor key0 (wrap 64 (* (logior #x100000000 (the (unsigned-byte 64) surf-formats)) #x9E3779B97F4A7C15))))
                      (dev.gpu.nvgpu:mx-attr-default-key stage attr-def))))
    (declare (type (unsigned-byte 64) b a so-hash key0 key))
    (present::progs-resolve b a stage key mxgfx-program-hash
                            (mx-dx12-translate stage a b base-key tex-types flip-y origin-bottom depth-neg-one surf-formats attr-def)
                            *mx-dx12-mask* *mx-dx12-entry* (isel::mxdxil-why *mx-dx12-xl*) mx-dx12-unshaded
                            (if (and (= stage (gfx-code shade-stage fragment)) (= surf-formats 0)) 26 0))))

(defun mx-dx12-comp-translate (code tx ty tz lds-dwords &optional (surf-formats 0))
  "Translate SM53 or SM86 compute shader at GPU VA CODE into DXIL and store in progs cache -> cache idx."
  (declare (type (unsigned-byte 64) code) (type (unsigned-byte 32) tx ty tz lds-dwords surf-formats))
  (let* ((x *mx-dx12-xl*)
         (stage (gfx-code shade-stage compute))
         (key (dev.gpu.nvgpu::mx-comp-key tx ty tz lds-dwords surf-formats))
         (h 0) (loaded 0))
    (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 64) key h) (type (unsigned-byte 32) loaded))
    (setf (isel::mxdxil-stage x) stage (isel::mxdxil-tex-types x) 0
          (isel::mxdxil-unit-base x) 0 (isel::mxdxil-unit-count x) 32
          (isel::mxdxil-surf-formats x) surf-formats
          (isel::mxdxil-in-attr-types x) 0 (isel::mxdxil-out-rt-types x) 0
          (isel::mxdxil-flip-y x) 0
          (isel::mxdxil-cs-x x) tx (isel::mxdxil-cs-y x) ty (isel::mxdxil-cs-z x) tz
          (isel::mxdxil-cs-lds x) lds-dwords)
    (dev.gpu.nvgpu::mx-comp-iface (isel::mxdxil-iface x) (isel::mxdxil-in-map x) (isel::mxdxil-in-scale x)
                                  (isel::mxdxil-out-word x) (isel::mxdxil-out-reg x))
    (setq loaded (isel::mx-dx12-sm53
                  (dev.gpu.nvgpu::mx-comp-load-code64 code (isel::mxdxil-code x) 16384)
                  (dev.gpu.nvgpu::mx-comp-load-code128 code (isel::mxdxil-code x) 8192)))
    (if (= loaded 0)
        (setf (isel::mxdxil-why x) 255)
        (progn
          (setf (isel::mxdxil-parts x) 1
                (aref (isel::mxdxil-part-entry x) 0) 0
                (aref (isel::mxdxil-part-end x) 0) loaded)
          (let ((prev-base isel:*gd-uav-img-base*) (len 0))
            (declare (type (unsigned-byte 32) prev-base len))
            (core:grvxl-win-cb-reset)
            (setq isel:*gd-uav-img-base* 8
                  len (isel::mxdxil-translate-parts x 0)
                  isel:*gd-uav-img-base* prev-base)
            (when (> len 0)
              (if (/= (logand (isel::mxdxil-bank-mask x) #xFFFC0000) 0)
                  (setf (isel::mxdxil-why x) 253)
                  (when (= (setq h (present:present-dx12gfx-make-shader (isel::mxdxil-words x) len)) 0)
                    (setf (isel::mxdxil-why x) 254)))))))
    (let* ((pl (aref (isel::mxdxil-part-last x) 0))
           (wb (if (or (= h 0) (= pl 0)) (min 256 (max 16 (* 2 loaded)))
                   (min 16384 (* (isel::mx-dx12-sm53 2 4) (+ pl 1)))))
           (idx (present:present-dx12gfx-store-prog
                 code 0 stage key (mxgfx-program-hash code wb 0 0)
                 h (logior (logand (isel::mxdxil-bank-mask x) #x3FFFF)
                           (ash (the (unsigned-byte 64) (logand (isel::mxdxil-tex-used x) #xFF)) 18)
                           (ash (the (unsigned-byte 64) (isel::mxdxil-surf-used x)) 26)
                           (ash (the (unsigned-byte 64) (isel::mxdxil-surf-written x)) 34)
                           (ash (the (unsigned-byte 64) (logand (isel::mxdxil-surf-dims x) #xFFFF)) 42)
                           (if (= (isel::mxdxil-win-used x) 1) (ash 1 63) 0)
                           (if (/= (isel::mxdxil-tex-used x) 0) (ash 1 62) 0)
                           (if (= (isel::mxdxil-win-written x) 1) (ash 1 61) 0))
                 wb)))
      (declare (type (unsigned-byte 32) pl wb idx))
      (when (/= h 0)
        (let ((wcn (core:grvxl-win-cb-count))
              (wcd (core:grvxl-win-cb-dynamic)))
          (declare (type (unsigned-byte 32) wcn wcd))
          (present:progs-set-win-cb idx wcn wcd)
          (dotimes (k wcn)
            (present:progs-set-win-cb-slot idx k (core:grvxl-win-cb-slot k)))))
      (when (or (/= h 0) (/= (isel::mxdxil-surf-used x) 0))
        (dotimes (u (present:+progs-units+))
          (let ((tw (aref (isel::mxdxil-tex-word x) u)))
            (declare (type (unsigned-byte 32) tw))
            (when (and (/= tw #xFFFFFFFF)
                       (or (logbitp u (isel::mxdxil-tex-used x))
                           (and (< u 8) (logbitp u (isel::mxdxil-surf-used x)))))
              (present::progs-set-unit idx u (mxgfx-pack-unit-word tw (aref (isel::mxdxil-tex-flags x) u)
                                                                   (aref (isel::mxdxil-tex-dim x) u)))
              (present::progs-set-unit-bindless idx u (aref (isel::mxdxil-tex-bindless x) u))))))
      (when (and (= h 0) (>= lib:*fmt-verbose* 2))
        (say 2 "compute: DXIL translation refused, reason " (udec (isel::mxdxil-why x))))
      idx)))
