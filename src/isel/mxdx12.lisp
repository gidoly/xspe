;;;; mxdx12.lisp - Maxwell (Switch) -> DXIL + Direct3D 12 lowering: shaders, CBVs, draws, clears, textures.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates SM53 shaders to DXIL (isel:define-dxil-translator mxdxil) and
;;;; lowers Maxwell 3D draws, clears, render targets, textures, samplers, and
;;;; constant/vertex/index inputs onto src/present/dx12*.lisp. Thin Switch
;;;; machine hooks (mx-event, mx-show, mx-wrote, mx-flush-targets) live in
;;;; src/sys/nx/gpudx12.lisp.

(defpackage :mxdx12
  (:use :cl :core :lib :isa.sm53)
  (:import-from :isel
    #:gpu-eval-bindless #:gpu-page-walk
    #:define-gpu-texfmt-helpers #:gpu-gfx-index-bytes #:gpu-gfx-normalize-viewports #:gpu-gfx-clamp-scissor
    #:gpu-tex-levels #:gpu-bl-level-bh #:gpu-bl-level-bd)
  (:import-from :isa.sm53
    #:*mx-gfx* #:*mx-tsc* #:+mx-texfmt-first+
    #:mx-derive-targets #:mx-derive-viewports #:mx-derive-raster
    #:mx-derive-tests #:mx-derive-blend #:mx-derive-texture #:mx-gfx-formats
    #:mx-is #:mx-sph-iface #:mx-tex-block-rows #:mx-tex-row-bytes #:mx-texfmt-gpu
    #:reg-3d)
  (:export
    #:mx-dx12-clear #:mx-dx12-draw #:mx-dx12-draw-texture #:mx-dx12-target-at #:mx-dx12-target-for-cpu
    #:mx-dx12-wrote #:mx-dx12-before-read #:mx-dx12-flush-targets
    #:*mx-dx12-last-image* #:*mx-dx12-root-sig*
    #:*mx-dx12-unshaded* #:*mx-dx12-drawn* #:*mx-dx12-why* #:*mx-dx12-mask*
    #:*mx-dx12-tex-refused* #:*mx-dx12-tex-made*
    #:*mx-dx12-units* #:mxdu-unit-mask))

(in-package :mxdx12)

;;; ---- bindless texture handle tracker for SM53 -> DXIL -------------------------------------------------------

;; UNVERIFIED on RTX 4090: iscadd-r, iscadd-c, and iscadd32i bindless handle tracking
;; untested live (iscadd-i bindless PS handle verified in present_mxdx12_gpu).
(isel:define-handle-tracker mx-dx12-track-handle
  :isa isa.sm53::sm53 :decode isa.sm53::sm53-decode
  :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
  :arrays ((isa.sm53::*sm53-cb* 16384)))

(in-package :isel)

(define-dxil-translator mxdxil :isa isa.sm53::sm53
  :hosts (:dxil-float-flush-any :dxil-float-any)
  :decode isa.sm53::sm53-decode
  :guard isa.sm53::sm53-guard
  :skip isa.sm53::sm53-sched-p
  :combine isa.sm53::*sm53-modifier-sets*
  :io (:in isa.sm53::ain :out isa.sm53::aout :handles isa.sm53::th)
  :track-handle mxdx12::mx-dx12-track-handle
  :arrays ((isa.sm53::*sm53-cb* :bank-words 16384 :banks 15))
  :names (isa.sm53::exit isa.sm53::nop isa.sm53::depbar
          isa.sm53::mov-r isa.sm53::mov-c isa.sm53::mov-i isa.sm53::mov32i
          isa.sm53::iadd-r isa.sm53::iadd-c isa.sm53::iadd-i isa.sm53::iadd32i
          isa.sm53::iadd3-r isa.sm53::iadd3-c isa.sm53::iadd3-i
          isa.sm53::iscadd-r isa.sm53::iscadd-c isa.sm53::iscadd-i isa.sm53::iscadd32i
          isa.sm53::lop-r isa.sm53::lop-c isa.sm53::lop-i isa.sm53::lop32i
          isa.sm53::lop3-r isa.sm53::lop3-c isa.sm53::lop3-i
          isa.sm53::sel-r isa.sm53::sel-c isa.sm53::sel-i
          isa.sm53::iset-r isa.sm53::iset-c isa.sm53::iset-i
          isa.sm53::isetp-r isa.sm53::isetp-c isa.sm53::isetp-i
          isa.sm53::imnmx-r isa.sm53::imnmx-c isa.sm53::imnmx-i
          isa.sm53::shl-r isa.sm53::shl-c isa.sm53::shl-i
          isa.sm53::shr-r isa.sm53::shr-c isa.sm53::shr-i
          isa.sm53::shf-li isa.sm53::shf-rr isa.sm53::shf-ri
          isa.sm53::popc-r isa.sm53::popc-c isa.sm53::popc-i
          isa.sm53::flo-r isa.sm53::flo-c isa.sm53::flo-i
          isa.sm53::bfe-i isa.sm53::bfi-i isa.sm53::prmt-i
          isa.sm53::imul-r isa.sm53::imul-c isa.sm53::imul-i isa.sm53::imul32i
          isa.sm53::imad-r isa.sm53::imad-rc isa.sm53::imad-cr isa.sm53::imad-i isa.sm53::imad32i
          isa.sm53::xmad-r isa.sm53::xmad-rc isa.sm53::xmad-cr isa.sm53::xmad-i
          isa.sm53::lea-lr isa.sm53::lea-lc isa.sm53::lea-li isa.sm53::lea-hr isa.sm53::lea-hc
          isa.sm53::icmp-r isa.sm53::icmp-rc isa.sm53::icmp-cr isa.sm53::icmp-i
          isa.sm53::i2i-r isa.sm53::i2i-c isa.sm53::i2i-i
          isa.sm53::i2f-r isa.sm53::i2f-c isa.sm53::i2f-i
          isa.sm53::pset isa.sm53::psetp isa.sm53::cset isa.sm53::csetp
          ;; UNVERIFIED on RTX 4090: p2r-r, p2r-c, and r2p-c verified in isel_sm53dxil_xl (dxc/dxil.dll)
          ;; only; r2p-r and p2r-i verified live on RTX 4090 in present_mxdx12_gpu.
          isa.sm53::p2r-r isa.sm53::p2r-c isa.sm53::p2r-i
          isa.sm53::r2p-r isa.sm53::r2p-c isa.sm53::r2p-i
          isa.sm53::bra isa.sm53::brx isa.sm53::jmp isa.sm53::jmx
          isa.sm53::ssy isa.sm53::sync isa.sm53::pbk isa.sm53::brk
          isa.sm53::cal isa.sm53::jcal isa.sm53::pret isa.sm53::ret
          isa.sm53::pcnt isa.sm53::pexit isa.sm53::cont isa.sm53::kil
          isa.sm53::bar isa.sm53::membar isa.sm53::cctl isa.sm53::cctll isa.sm53::bpt
          isa.sm53::fadd-r isa.sm53::fadd-c isa.sm53::fadd-i isa.sm53::fadd32i
          isa.sm53::fmul-r isa.sm53::fmul-c isa.sm53::fmul-i isa.sm53::fmul32i
          isa.sm53::ffma-r isa.sm53::ffma-rc isa.sm53::ffma-cr isa.sm53::ffma-i isa.sm53::ffma32i
          isa.sm53::fmnmx-r isa.sm53::fmnmx-c isa.sm53::fmnmx-i
          isa.sm53::fset-r isa.sm53::fset-c isa.sm53::fset-i
          isa.sm53::fsetp-r isa.sm53::fsetp-c isa.sm53::fsetp-i
          isa.sm53::fcmp-r isa.sm53::fcmp-rc isa.sm53::fcmp-cr isa.sm53::fcmp-i
          isa.sm53::fchk-r isa.sm53::fchk-c isa.sm53::fchk-i
          isa.sm53::rro-r isa.sm53::rro-c isa.sm53::rro-i isa.sm53::mufu
          isa.sm53::f2f-r isa.sm53::f2f-c isa.sm53::f2f-i isa.sm53::f2i-r isa.sm53::f2i-c isa.sm53::f2i-i
          isa.sm53::ldc isa.sm53::al2p isa.sm53::ald isa.sm53::ast isa.sm53::ipa isa.sm53::isberd
          isa.sm53::texs isa.sm53::tlds isa.sm53::tld4s
          isa.sm53::tex isa.sm53::tld isa.sm53::tld4 isa.sm53::txq
          isa.sm53::tex-b isa.sm53::tld-b isa.sm53::tld4-b isa.sm53::txq-b))

(in-package :mxdx12)

;;; ---- diagnostics and translator state -----------------------------------------------------------------------

(defmacro +mx-dx12-targets+ () 128)
(defmacro +mx-dx12-cb-banks+ () 15)
(defmacro +mx-dx12-tex-stage-size+ () (* 64 1024 1024))
(defmacro +mx-dx12-writeback-size+ () (* 16 1024 1024))
(defmacro +mx-dx12-tile-px+ () 512)
(defmacro +mx-dx12-shader-retire-cap+ () 256)
(defconstant +mx-dx12-va-limit+ #x10000000000)

(defmacro mx-dx12-valid-va-p (addr)
  (let ((a (gensym "ADDR")))
    `(let ((,a ,addr))
       (declare (type (unsigned-byte 64) ,a))
       (and (/= ,a 0) (< ,a +mx-dx12-va-limit+)))))

(defhost host-dx12p-texture-copy-box ((image u32) (level u32) (layer u32) (x u32) (y u32) (z u32)
                                      (width u32) (height u32) (depth u32) (offset u32) (aspect u32))
    nil
  (present::dx12p-trace "texture-copy-box" image level layer x y z width height depth offset aspect)
  nil)

(defhost host-dx12p-copy-image-rect ((dst-image u32) (src-image u32) (sx u32) (sy u32) (width u32) (height u32))
    nil
  (present::dx12p-trace "copy-image-rect" dst-image src-image sx sy width height)
  nil)

(defhost host-dx12p-tex-stage-used () u32 0)

(defhost host-dx12p-read-image-rect ((image u32) (x u32) (y u32) (width u32) (height u32)
                                     (offset u32) (texel-bytes u32) (plane u32))
    s32
  (present::dx12p-trace "read-image-rect" image x y width height offset texel-bytes plane)
  0)

(declaim (type (unsigned-byte 64) *mx-dx12-root-sig* *mx-dx12-saved-root-sig*
               *mx-dx12-unshaded* *mx-dx12-drawn* *mx-dx12-say-mask* *mx-dx12-zero-serial*
               *mx-dx12-sync-gen*)
         (type (simple-array (unsigned-byte 64) (10)) *mx-dx12-why*)
         (type (simple-array (unsigned-byte 64) (2)) *mx-dx12-mask*)
         (type (unsigned-byte 32) *mx-dx12-zero-cbv* *mx-dx12-last-image*)
         (type gfx *mx-dx12-gfx*))

(defparameter *mx-dx12-root-sig* 0)
(defparameter *mx-dx12-saved-root-sig* 0)
(defparameter *mx-dx12-unshaded* 0)
(defparameter *mx-dx12-drawn* 0)
(defparameter *mx-dx12-say-mask* 0)
(defparameter *mx-dx12-zero-serial* #xFFFFFFFFFFFFFFFF)
(defparameter *mx-dx12-sync-gen* 1)
(defparameter *mx-dx12-zero-cbv* 0)
(defparameter *mx-dx12-last-image* 0)
;; 0=missing stage, 1=header/SPH, 2=translator/bank-range/target-format, 3=dx12pso/pass, 4=vertex/index,
;; 5=cbv/upload, 6=target, 7=texture, 8=integer-texture
(defparameter *mx-dx12-why* (make-array 10 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-dx12-mask* (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-dx12-entry* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 32) (2)) *mx-dx12-entry*)
         (type (unsigned-byte 64) *mx-dx12-tex-refused* *mx-dx12-tex-made*))
(defparameter *mx-dx12-tex-refused* 0)
(defparameter *mx-dx12-tex-made* 0)

(defparameter *mx-dx12-tex-hash* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-dx12-tex-bytes* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-dx12-tex-addr* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-dx12-tex-gen* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 64) (256))
               *mx-dx12-tex-hash* *mx-dx12-tex-bytes* *mx-dx12-tex-addr* *mx-dx12-tex-gen*))

(defparameter *mx-dx12-pso-vs* (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-dx12-pso-ps* (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 64) (512)) *mx-dx12-pso-vs* *mx-dx12-pso-ps*))

(defparameter *mx-dx12-shader-retire* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-dx12-shader-retire-frame* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-dx12-shader-retire-count* 0)
(declaim (type (simple-array (unsigned-byte 64) (256))
               *mx-dx12-shader-retire* *mx-dx12-shader-retire-frame*)
         (type (unsigned-byte 32) *mx-dx12-shader-retire-count*))

(defvar *mx-dx12-xl* (isel::make-mxdxil-xl))
(defvar *mx-dx12-sph-a* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-dx12-sph-b* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-dx12-sph* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-dx12-gfx* (make-gfx))

(defstruct (mx-dx12-target-cache (:conc-name mxdtc-))
  (address (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (128)))
  (width (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (height (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (dxgifmt (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (mxfmt (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (image (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (layout (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (128)))
  (pitch (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (tile-mode (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (128)))
  (wb-bytes (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (128)))
  (depth-p (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (128)))
  (dirty (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (128)))
  (write-gen (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (128)))
  (wb-px (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (next 0 :type (unsigned-byte 32)))
(declaim (type mx-dx12-target-cache *mx-dx12-tcache*))
(defparameter *mx-dx12-tcache* (make-mx-dx12-target-cache))

(defun mx-dx12-say-once (bit)
  "true once per diagnostic bit across this run"
  (declare (type (unsigned-byte 32) bit))
  (when (< bit 64)
    (unless (logbitp bit *mx-dx12-say-mask*)
      (setq *mx-dx12-say-mask* (logior *mx-dx12-say-mask* (ash 1 bit)))
      t)))

(defun mx-dx12-unshaded (why)
  "record a refused DX12 draw by reason WHY"
  (declare (type (unsigned-byte 8) why))
  (setq *mx-dx12-unshaded* (+ *mx-dx12-unshaded* 1))
  (when (< why 10)
    (setf (aref *mx-dx12-why* why) (+ (aref *mx-dx12-why* why) 1)))
  (when (mx-dx12-say-once 0)
    (say 0 "maxwell dx12: a draw was refused (reason " (dec why) ")"))
  nil)

;;; ---- dedicated Maxwell D3D12 root signature (b0..b14 VS, b0..b14 PS, t0..t19, s0..s19) -----------------------

(defun mx-dx12-build-root-signature (device ar)
  "allocate and build a 32-parameter D3D12 root signature with independent VS/PS CBV banks b0..b14"
  (declare (type (unsigned-byte 64) device) (type isa.dx12:dx12-arena ar))
  (isa.dx12:dx12a-reset ar)
  (let ((params (isa.dx12:dx12-alloc ar "Dx12RootParamDesc" 32))
        (srv-range (isa.dx12:dx12-alloc ar "Dx12DescriptorRangeDesc"))
        (smp-range (isa.dx12:dx12-alloc ar "Dx12DescriptorRangeDesc"))
        (desc (isa.dx12:dx12-alloc ar "Dx12RootSignatureDesc")))
    (declare (type (unsigned-byte 64) params srv-range smp-range desc))
    (when (/= (isa.dx12:dx12a-overflow ar) 0)
      (isa.dx12:dx12a-reset ar)
      (return-from mx-dx12-build-root-signature 0))
    ;; Vertex CBVs b0..b14 at slots 0..14 (visibility 1), Pixel CBVs b0..b14 at slots 15..29 (visibility 5)
    (dotimes (stage 2)
      (let ((base (* stage 15))
            (vis (if (= stage 0) 1 5)))
        (declare (type (unsigned-byte 32) base vis))
        (dotimes (i (+mx-dx12-cb-banks+))
          (isa.dx12:dx12-set ar "Dx12RootParamDesc" (isa.dx12:dx12-elt "Dx12RootParamDesc" params (+ base i))
                             :parameter-type 2 :shader-visibility vis
                             :ranges 0 :num-ranges 0 :shader-register i
                             :register-space 0 :num-32bit-values 0))))
    ;; SRV table t0..t19 at slot 30 (range-type 0), Sampler table s0..s19 at slot 31 (range-type 3)
    (dotimes (dt 2)
      (let ((rng (if (= dt 0) srv-range smp-range))
            (rtype (if (= dt 0) 0 3)))
        (declare (type (unsigned-byte 64) rng) (type (unsigned-byte 32) rtype))
        (isa.dx12:dx12-set ar "Dx12DescriptorRangeDesc" rng
                           :range-type rtype :num-descriptors 20
                           :base-shader-register 0 :register-space 0 :offset-from-table-start 0)
        (isa.dx12:dx12-set ar "Dx12RootParamDesc" (isa.dx12:dx12-elt "Dx12RootParamDesc" params (+ 30 dt))
                           :parameter-type 0 :shader-visibility 0
                           :ranges rng :num-ranges 1 :shader-register 0
                           :register-space 0 :num-32bit-values 0)))
    (isa.dx12:dx12-set ar "Dx12RootSignatureDesc" desc
                       :parameters params
                       :num-parameters 32
                       :static-samplers 0
                       :num-static-samplers 0
                       :flags 1)
    (let ((rs (isa.dx12:host-dx12-create-root-signature device desc)))
      (declare (type (unsigned-byte 64) rs))
      (isa.dx12:dx12a-reset ar)
      rs)))

(defmacro +mx-dx12-srvs+ () 64)
(defmacro +mx-dx12-samplers+ () 64)
(defmacro +mx-dx12-crops+ () 16)
(defstruct (mx-dx12-units (:conc-name mxdu-))
  (srv-image (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (srv-key (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (srv-id (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (srv-next 0 :type (unsigned-byte 32))
  (smp-key (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (smp-id (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (smp-next 0 :type (unsigned-byte 32))
  (crop-rt (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (crop-w (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (crop-h (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (crop-dxf (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (crop-rt-gen (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (16)))
  (crop-image (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (crop-next 0 :type (unsigned-byte 32))
  (unit-srvs (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (20)))
  (unit-smps (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (20)))
  (unit-mask 0 :type (unsigned-byte 32)))
(declaim (type mx-dx12-units *mx-dx12-units*))
(defparameter *mx-dx12-units* (make-mx-dx12-units))

(defmacro mx-dx12-zero-table (n &rest specs)
  `(dotimes (i ,n)
     ,@(loop for s in specs
             collect (if (consp s) `(setf ,@(loop for acc in s append `(,acc 0))) `(setf ,s 0)))))

(defmacro mx-dx12-clear-table (n id-expr free-fn &rest specs)
  `(dotimes (i ,n)
     (let ((h ,id-expr))
       (declare (type (unsigned-byte 64) h))
       (when (/= h 0) (,free-fn h)))
     ,@(loop for s in specs
             collect (if (consp s) `(setf ,@(loop for acc in s append `(,acc 0))) `(setf ,s 0)))))

(defmacro mx-dx12-drop-matching (n match-arr key id-arr free-fn &rest specs)
  `(dotimes (i ,n)
     (let ((h (aref ,id-arr i)))
       (declare (type (unsigned-byte 32) h))
       (when (and (= (aref ,match-arr i) ,key) (/= h 0))
         (,free-fn h)
         (setf (aref ,id-arr i) 0
               ,@(loop for s in specs append `((aref ,s i) 0)))))))

(defun mx-dx12-units-reset ()
  "release cached DX12 SRV, crop, and sampler descriptors and clear texture unit cache"
  (let ((c *mx-dx12-units*))
    (mx-dx12-clear-table (+mx-dx12-srvs+) (aref (mxdu-srv-id c) i) present:host-dx12p-srv-free
                         ((aref (mxdu-srv-image c) i) (aref (mxdu-srv-key c) i) (aref (mxdu-srv-id c) i)))
    (mx-dx12-clear-table (+mx-dx12-crops+) (aref (mxdu-crop-image c) i) present:host-dx12p-image-free
                         ((aref (mxdu-crop-rt c) i) (aref (mxdu-crop-w c) i) (aref (mxdu-crop-h c) i)
                          (aref (mxdu-crop-dxf c) i) (aref (mxdu-crop-rt-gen c) i) (aref (mxdu-crop-image c) i)))
    (mx-dx12-clear-table (+mx-dx12-samplers+) (aref (mxdu-smp-id c) i) present:host-dx12p-sampler-free
                         ((aref (mxdu-smp-key c) i) (aref (mxdu-smp-id c) i)))
    (setf (mxdu-srv-next c) 0 (mxdu-crop-next c) 0 (mxdu-smp-next c) 0 (mxdu-unit-mask c) 0)
    (mx-dx12-zero-table 20 ((aref (mxdu-unit-srvs c) i) (aref (mxdu-unit-smps c) i))))
  nil)

(defun mx-dx12-clear-target-slot (tc i)
  "clear all fields of target cache slot I"
  (declare (type mx-dx12-target-cache tc) (type (unsigned-byte 32) i))
  (setf (aref (mxdtc-address tc) i) 0 (aref (mxdtc-width tc) i) 0 (aref (mxdtc-height tc) i) 0
        (aref (mxdtc-dxgifmt tc) i) 0 (aref (mxdtc-mxfmt tc) i) 0 (aref (mxdtc-image tc) i) 0
        (aref (mxdtc-layout tc) i) 0 (aref (mxdtc-pitch tc) i) 0 (aref (mxdtc-tile-mode tc) i) 0
        (aref (mxdtc-wb-bytes tc) i) 0 (aref (mxdtc-depth-p tc) i) 0 (aref (mxdtc-dirty tc) i) 0
        (aref (mxdtc-write-gen tc) i) 0)
  nil)

(defun mx-dx12-targets-reset ()
  "forget cached DX12 render targets (after close)"
  (let ((tc *mx-dx12-tcache*))
    (dotimes (i (+mx-dx12-targets+))
      (mx-dx12-clear-target-slot tc i))
    (setf (mxdtc-next tc) 0)
    (setq *mx-dx12-last-image* 0))
  nil)

(defun mx-dx12-free-retired-shaders ()
  "release all queued retired shaders immediately and empty the retirement queue"
  (mx-dx12-clear-table *mx-dx12-shader-retire-count* (aref *mx-dx12-shader-retire* i) present:host-dx12p-shader-free
                       ((aref *mx-dx12-shader-retire* i) (aref *mx-dx12-shader-retire-frame* i)))
  (setq *mx-dx12-shader-retire-count* 0)
  nil)

(defun mx-dx12-coherence-reset ()
  "reset CPU texture hash metadata, PSO-to-shader shadow map, and deferred shader retirement queue"
  (mx-dx12-zero-table (present::+texcache-entries+)
                       ((aref *mx-dx12-tex-hash* i) (aref *mx-dx12-tex-bytes* i)
                        (aref *mx-dx12-tex-addr* i) (aref *mx-dx12-tex-gen* i)))
  (mx-dx12-zero-table 512 ((aref *mx-dx12-pso-vs* i) (aref *mx-dx12-pso-ps* i)))
  (mx-dx12-free-retired-shaders)
  (setq *mx-dx12-sync-gen* 1)
  nil)

(defun mx-dx12-gpu-open (p)
  "install the Maxwell root signature on DX12 presenter P"
  (declare (type present:present p))
  (mx-dx12-coherence-reset)
  (setq *mx-dx12-saved-root-sig* (present:pr-root-sig p)
        *mx-dx12-zero-serial* #xFFFFFFFFFFFFFFFF
        *mx-dx12-zero-cbv* 0
        *mx-dx12-last-image* 0)
  (let ((rs (mx-dx12-build-root-signature (present:pr-device p) (present:pr-arena p))))
    (declare (type (unsigned-byte 64) rs))
    (unless (= rs 0)
      (setq *mx-dx12-root-sig* rs)
      (setf (present:pr-root-sig p) rs)))
  (present:host-dx12p-texture-slots 30 31)
  nil)

(defun mx-dx12-gpu-close (p)
  "release Maxwell DX12 shader cache, textures, descriptors, targets, and root signature"
  (declare (type present:present p))
  (present:present-wait)
  (mx-dx12-units-reset)
  (mx-dx12-clear-table (present::+texcache-entries+) (present::texcache-image i) present:host-dx12p-image-free)
  (present::texcache-reset)
  (mx-dx12-clear-table (present::+progs-entries+) (present::progs-handle i) present:host-dx12p-shader-free)
  (present::progs-reset)
  (mx-dx12-coherence-reset)
  (let ((tc *mx-dx12-tcache*))
    (mx-dx12-clear-table (+mx-dx12-targets+) (aref (mxdtc-image tc) i) present:present-target-free))
  (mx-dx12-targets-reset)
  (present:host-dx12p-texture-slots 2 3)
  (unless (= *mx-dx12-root-sig* 0)
    (setf (present:pr-root-sig p) *mx-dx12-saved-root-sig*)
    (isa.dx12:host-dx12-release *mx-dx12-root-sig*)
    (setq *mx-dx12-root-sig* 0
          *mx-dx12-saved-root-sig* 0))
  nil)

(defun present::present-gpu-open (p)
  (declare (type present:present p))
  (mx-dx12-gpu-open p))

(defun present::present-gpu-close (p)
  (declare (type present:present p))
  (mx-dx12-gpu-close p))

;;; ---- guest GMMU readers and upload staging --------------------------------------------------------------------

(defun mx-gpu-read8 (gva)
  (declare (type (unsigned-byte 64) gva)) (pt-read gmmu 8 gva))

(defun mx-gpu-write8 (gva v)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
  (pt-write gmmu 8 gva (logand v #xFF)) nil)

(macrolet ((def-gmem-rw (bits mask limit)
             (let ((rname (intern (format nil "MX-GPU-READ~D" bits)))
                   (wname (intern (format nil "MX-GPU-WRITE~D" bits)))
                   (bytes (floor bits 8)))
               `(progn
                  (defun ,rname (gva)
                    (declare (type (unsigned-byte 64) gva))
                    (if (and (= (logand gva ,mask) 0) (<= (logand gva #xFFF) ,limit))
                        (pt-read gmmu ,bits gva)
                        (let ((acc 0))
                          (declare (type (unsigned-byte 32) acc))
                          (dotimes (k ,bytes acc)
                            (setq acc (logior acc (ash (mx-gpu-read8 (wrap 64 (+ gva k))) (* 8 k))))))))
                  (defun ,wname (gva v)
                    (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
                    (if (and (= (logand gva ,mask) 0) (<= (logand gva #xFFF) ,limit))
                        (pt-write gmmu ,bits gva (logand v ,(1- (ash 1 bits))))
                        (dotimes (k ,bytes)
                          (mx-gpu-write8 (wrap 64 (+ gva k)) (logand (ash v (* -8 k)) #xFF))))
                    nil)))))
  (def-gmem-rw 16 1 #xFFE)
  (def-gmem-rw 32 3 #xFFC))

(defun mx-gpu-read64 (gva)
  (declare (type (unsigned-byte 64) gva))
  (logior (mx-gpu-read32 gva) (ash (mx-gpu-read32 (wrap 64 (+ gva 4))) 32)))

(defun mx-dx12-bytes-hash (gva bytes)
  "64-bit FNV-1a hash of BYTES bytes starting at guest GPU VA GVA"
  (declare (type (unsigned-byte 64) gva bytes))
  (let ((h #xCBF29CE484222325))
    (declare (type (unsigned-byte 64) h))
    (gpu-page-walk (gva bytes gmmu-translate pa pos)
      :unmap-w (setq h (present:present-mix h 0))
      :unmap-b (setq h (present:present-mix h 0))
      :word-form (setq h (present:present-mix h (wmem-read 32 (+ pa pos))))
      :byte-form (setq h (present:present-mix h (wmem-read 8 (+ pa pos)))))
    h))

(defun mx-dx12-flush-wait-frame (p)
  "flush pending DX12 commands, wait for GPU completion, and reopen frame P"
  (declare (type present:present p))
  (present:present-flush p)
  (present:present-wait)
  (present:present-frame p)
  nil)

(defun mx-dx12-ring-slice ()
  "byte capacity of a single frame's upload ring slice"
  (let ((total (present:host-dx12p-upload-size))
        (slots (max 1 (present:host-dx12p-in-flight))))
    (declare (type (unsigned-byte 32) total slots))
    (if (= total 0) 0 (floor total slots))))

(defun mx-dx12-align256-span (row-bytes rows)
  "byte span of ROWS rows with D3D12 256-byte row-pitch alignment"
  (declare (type (unsigned-byte 64) row-bytes rows))
  (* (wrap 64 (logand (+ row-bytes 255) (lognot 255))) rows))

(defun mx-dx12-tex-stage-fits-p (stage-bytes)
  "true when STAGE-BYTES fit in the remaining 512-byte-aligned texture staging buffer"
  (declare (type (unsigned-byte 32) stage-bytes))
  (let ((aligned (logand (wrap 32 (+ (host-dx12p-tex-stage-used) 511)) (lognot 511))))
    (declare (type (unsigned-byte 32) aligned))
    (<= (+ aligned stage-bytes) (+mx-dx12-tex-stage-size+))))

(defun mx-dx12-reserve-upload (p bytes align can-flush)
  "reserve BYTES aligned to ALIGN in P's current upload ring slice -> offset, or #xFFFFFFFF"
  (declare (type present:present p) (type (unsigned-byte 32) bytes align can-flush))
  (let* ((slice (mx-dx12-ring-slice))
         (al (max 1 align))
         (mask (wrap 32 (- al 1))))
    (declare (type (unsigned-byte 32) slice al mask))
    (when (= bytes 0)
      (return-from mx-dx12-reserve-upload (present:present-upload 0 al)))
    (when (and (> slice 0) (> bytes slice))
      (return-from mx-dx12-reserve-upload #xFFFFFFFF))
    (dotimes (try 2)
      (declare (type (unsigned-byte 32) try))
      (let* ((off (logand (wrap 32 (+ (present:pr-upload-off p) mask)) (lognot mask)))
             (slot-base (wrap 32 (* (present:pr-frame-slot p) slice)))
             (slot-end (wrap 32 (+ slot-base slice))))
        (declare (type (unsigned-byte 32) off slot-base slot-end))
        (when (or (= slice 0)
                  (and (>= off slot-base) (>= (+ off bytes) off) (<= (+ off bytes) slot-end)))
          (return-from mx-dx12-reserve-upload (present:present-upload bytes al)))
        (when (or (= can-flush 0) (= try 1))
          (return-from mx-dx12-reserve-upload #xFFFFFFFF))
        (mx-dx12-flush-wait-frame p)))
    #xFFFFFFFF))

(defun mx-dx12-reserve-tex-upload (p bytes align stage-bytes can-flush)
  "reserve BYTES in upload ring while ensuring STAGE-BYTES fit in P.tex_stage_buf -> offset or #xFFFFFFFF"
  (declare (type present:present p) (type (unsigned-byte 32) bytes align stage-bytes can-flush))
  (when (> stage-bytes (+mx-dx12-tex-stage-size+))
    (return-from mx-dx12-reserve-tex-upload #xFFFFFFFF))
  (unless (mx-dx12-tex-stage-fits-p stage-bytes)
    (when (= can-flush 0)
      (return-from mx-dx12-reserve-tex-upload #xFFFFFFFF))
    (mx-dx12-flush-wait-frame p))
  (let ((off (mx-dx12-reserve-upload p bytes align can-flush)))
    (declare (type (unsigned-byte 32) off))
    (if (or (= off #xFFFFFFFF) (not (mx-dx12-tex-stage-fits-p stage-bytes)))
        #xFFFFFFFF
        off)))

(defun mx-dx12-guest-put (off gva bytes)
  "copy BYTES from guest GPU VA GVA into DX12 upload ring offset OFF, zeroing unmapped pages"
  (declare (type (unsigned-byte 32) off bytes) (type (unsigned-byte 64) gva))
  (gpu-page-walk (gva bytes gmmu-translate pa pos :off off :off-var cur-off)
    :unmap-w (present:present-put32 (wrap 32 (+ cur-off pos)) 0)
    :unmap-b (present:present-put8 (wrap 32 (+ cur-off pos)) 0)
    :word-form (present:present-put32 (wrap 32 (+ cur-off pos)) (wmem-read 32 (+ pa pos)))
    :byte-form (present:present-put8 (wrap 32 (+ cur-off pos)) (wmem-read 8 (+ pa pos))))
  nil)

;;; ---- SM53 -> DXIL translation & program cache -----------------------------------------------------------------

(defun mx-dx12-sph-read (gva out)
  "read the 20-dword Maxwell SPH header at GPU address GVA into OUT"
  (declare (type (unsigned-byte 64) gva) (type (simple-array (unsigned-byte 32) (20)) out))
  (dotimes (i 20) (setf (aref out i) (mx-gpu-read32 (wrap 64 (+ gva (* 4 i))))))
  out)

(defun mx-dx12-hash (b wb a wa)
  "FNV-1a hash of WB 32-bit words at B plus WA words at A when A /= 0"
  (declare (type (unsigned-byte 64) b a) (type (unsigned-byte 32) wb wa))
  (let ((h #xCBF29CE484222325))
    (declare (type (unsigned-byte 64) h))
    (flet ((hash-words (acc gva cnt)
             (declare (type (unsigned-byte 64) acc gva) (type (unsigned-byte 32) cnt))
             (dotimes (i cnt acc)
               (setq acc (present:present-mix acc (mx-gpu-read32 (wrap 64 (+ gva (* 4 i)))))))))
      (setq h (hash-words h b wb))
      (unless (= a 0) (setq h (hash-words h a wa))))
    h))

(define-gpu-texfmt-helpers mx-dx12-texfmt-num-kind mx-dx12-attr-types mx-dx12-rt-types :min-code #.+mx-texfmt-first+)

(defun mx-dx12-retire-shader (p handle)
  "invalidate cached DX12 PSOs referencing HANDLE and defer shader free across in-flight frames"
  (declare (type present:present p) (type (unsigned-byte 64) handle))
  (when (= handle 0)
    (return-from mx-dx12-retire-shader nil))
  (dotimes (s (present::pr-pipe-count p))
    (when (and (/= (aref (present::pr-pipe-handle p) s) 0)
               (or (= (aref *mx-dx12-pso-vs* s) handle)
                   (= (aref *mx-dx12-pso-ps* s) handle)))
      (when (>= (present::pr-pipe-retire-count p) 512)
        (mx-dx12-flush-wait-frame p))
      (let ((rc (present::pr-pipe-retire-count p)))
        (declare (type (unsigned-byte 32) rc))
        (when (< rc 512)
          (setf (aref (present::pr-pipe-retire p) rc) (aref (present::pr-pipe-handle p) s)
                (present::pr-pipe-retire-count p) (+ rc 1))))
      (when (= (present:pr-pso p) (aref (present::pr-pipe-handle p) s))
        (setf (present:pr-pso p) 0))
      (setf (aref (present::pr-pipe-key p) s) 0
            (aref (present::pr-pipe-handle p) s) 0
            (aref *mx-dx12-pso-vs* s) 0
            (aref *mx-dx12-pso-ps* s) 0)))
  (when (>= *mx-dx12-shader-retire-count* (+mx-dx12-shader-retire-cap+))
    (present:present-wait)
    (mx-dx12-free-retired-shaders))
  (let ((idx *mx-dx12-shader-retire-count*))
    (declare (type (unsigned-byte 32) idx))
    (setf (aref *mx-dx12-shader-retire* idx) handle
          (aref *mx-dx12-shader-retire-frame* idx) (present:pr-frames p)
          *mx-dx12-shader-retire-count* (+ idx 1)))
  nil)

(defun mx-dx12-drain-retired-shaders (p)
  "free deferred DX12 shader allocations once in-flight frames using them have completed"
  (declare (type present:present p))
  (when (= *mx-dx12-shader-retire-count* 0)
    (return-from mx-dx12-drain-retired-shaders nil))
  (let ((delay (max 1 (present:host-dx12p-in-flight)))
        (cur-frame (present:pr-frames p))
        (keep 0))
    (declare (type (unsigned-byte 32) delay keep) (type (unsigned-byte 64) cur-frame))
    (dotimes (i *mx-dx12-shader-retire-count*)
      (let ((h (aref *mx-dx12-shader-retire* i))
            (f (aref *mx-dx12-shader-retire-frame* i)))
        (declare (type (unsigned-byte 64) h f))
        (if (>= cur-frame (+ f delay))
            (when (/= h 0) (present:host-dx12p-shader-free h))
            (progn
              (setf (aref *mx-dx12-shader-retire* keep) h
                    (aref *mx-dx12-shader-retire-frame* keep) f)
              (setq keep (+ keep 1))))))
    (loop for tail from keep below *mx-dx12-shader-retire-count* do
      (setf (aref *mx-dx12-shader-retire* tail) 0
            (aref *mx-dx12-shader-retire-frame* tail) 0))
    (setq *mx-dx12-shader-retire-count* keep))
  nil)

(defun mx-dx12-track-pso (p pso vs ps)
  "record VS/PS handles backing PSO in *MX-DX12-PSO-VS/PS* for safe invalidation on eviction"
  (declare (type present:present p) (type (unsigned-byte 64) pso vs ps))
  (dotimes (s (present::pr-pipe-count p))
    (when (= (aref (present::pr-pipe-handle p) s) pso)
      (setf (aref *mx-dx12-pso-vs* s) vs
            (aref *mx-dx12-pso-ps* s) ps)
      (return)))
  nil)

(defun mx-dx12-prog-key (stage base-key tex-types)
  "pack DXIL translation cache key from STAGE, vertex/RT BASE-KEY, and per-unit TEX-TYPES"
  (declare (type (unsigned-byte 8) stage)
           (type (unsigned-byte 32) base-key)
           (type (unsigned-byte 64) tex-types))
  (if (= stage (gfx-code shade-stage vertex))
      (logior base-key (ash (ldb (byte 8 32) tex-types) 32))
      (logior base-key (ash (ldb (byte 32 0) tex-types) 16))))

(defun mx-dx12-translate (stage a b base-key tex-types)
  "translate Maxwell program of STAGE at GPU VA B (plus optional VertexA A) into *PROGS* -> entry index"
  (declare (type (unsigned-byte 8) stage)
           (type (unsigned-byte 64) a b tex-types)
           (type (unsigned-byte 32) base-key))
  (let* ((x *mx-dx12-xl*)
         (half (if (= a 0) 4096 2048))
         (h 0))
    (declare (type (unsigned-byte 32) half) (type (unsigned-byte 64) h))
    (mx-dx12-sph-read b *mx-dx12-sph-b*)
    (if (= a 0)
        (dotimes (i 20) (setf (aref *mx-dx12-sph* i) (aref *mx-dx12-sph-b* i)))
        (mx-sph-dual (mx-dx12-sph-read a *mx-dx12-sph-a*) *mx-dx12-sph-b* *mx-dx12-sph*))
    (setf (isel::mxdxil-stage x) stage
          (isel::mxdxil-in-attr-types x) (if (= stage (gfx-code shade-stage vertex)) base-key 0)
          (isel::mxdxil-out-rt-types x) (if (= stage (gfx-code shade-stage fragment)) base-key 0)
          (isel::mxdxil-tex-types x) tex-types
          (isel::mxdxil-unit-base x) (if (= stage (gfx-code shade-stage vertex)) 16 0)
          (isel::mxdxil-unit-count x) (if (= stage (gfx-code shade-stage vertex)) 4 16))
    (if (= (mx-sph-iface *mx-dx12-sph* stage (isel::mxdxil-iface x)
                         (isel::mxdxil-in-map x) (isel::mxdxil-in-scale x)
                         (isel::mxdxil-out-word x) (isel::mxdxil-out-reg x))
           0)
        (progn
          (setf (isel::mxdxil-why x) 255)
          (setq h 0))
        (let ((k 0))
          (declare (type (unsigned-byte 32) k))
          (flet ((load-part (gva slot base)
                   (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) slot base))
                   (dotimes (i half)
                     (setf (aref (isel::mxdxil-code x) (+ base i))
                           (logior (mx-gpu-read32 (wrap 64 (+ gva 80 (* 8 i))))
                                   (ash (mx-gpu-read32 (wrap 64 (+ gva 84 (* 8 i)))) 32))))
                   (setf (aref (isel::mxdxil-part-entry x) slot) base
                         (aref (isel::mxdxil-part-end x) slot) (+ base half))))
            (unless (= a 0) (load-part a 0 0) (setq k 1))
            (load-part b k (* k half))
            (setf (isel::mxdxil-parts x) (+ k 1)))
          (let ((len (isel::mxdxil-translate-parts x 0)))
            (declare (type (unsigned-byte 32) len))
            (when (> len 0)
              (if (/= (logand (isel::mxdxil-bank-mask x) #xFFFF8000) 0)
                  (setf (isel::mxdxil-why x) 253)
                  (progn
                    (setq h (present:host-dx12p-shader-make (isel::mxdxil-words x) len))
                    (when (= h 0)
                      (setf (isel::mxdxil-why x) 254))
                    (unless (= h 0)
                      (present:present-register-shader h len))))))))
    (let* ((k (if (= a 0) 0 1))
           (wa (if (= a 0) 0 (+ 20 (* 2 (- (aref (isel::mxdxil-part-last x) 0) -1)))))
           (wb (if (= (isel::mxdxil-why x) 255)
                   20
                   (+ 20 (* 2 (- (aref (isel::mxdxil-part-last x) k) (aref (isel::mxdxil-part-entry x) k) -1)))))
           (pkey (mx-dx12-prog-key stage base-key tex-types))
           (idx (present::progs-store b a stage pkey (mx-dx12-hash b wb a wa)
                                      0 0 h (ldb (byte 32 0) (isel::mxdxil-bank-mask x))
                                      (logior wb (ash wa 32)))))
      (declare (type (unsigned-byte 32) k wa wb idx))
      (when (and (/= present::*progs-evicted* 0) (/= present::*progs-evicted* h))
        (mx-dx12-retire-shader present:*present* present::*progs-evicted*))
      (when (/= h 0)
        (let ((ubase (isel::mxdxil-unit-base x))
              (ucnt (min 20 (isel::mxdxil-unit-count x))))
          (declare (type (unsigned-byte 32) ubase ucnt))
          (dotimes (k ucnt)
            (let ((slot (+ ubase k))
                  (tw (aref (isel::mxdxil-tex-word x) k)))
              (declare (type (unsigned-byte 32) slot tw))
              (when (and (< slot 20) (/= tw #xFFFFFFFF) (logbitp slot (isel::mxdxil-tex-used x)))
                (let ((word (logior (logand tw #xFFFF)
                                    (ash (aref (isel::mxdxil-tex-flags x) slot) 16)
                                    (ash (aref (isel::mxdxil-tex-dim x) slot) 24))))
                  (declare (type (unsigned-byte 32) word))
                  (present::progs-set-unit idx slot word)
                  (present::progs-set-unit-bindless idx slot (aref (isel::mxdxil-tex-bindless x) k))))))))
      idx)))

(defun mx-dx12-program (stage base-key tex-types)
  "cached or newly translated DX12 shader handle for STAGE of *MX-GFX* keyed by BASE-KEY and TEX-TYPES, 0 on failure"
  (declare (type (unsigned-byte 8) stage)
           (type (unsigned-byte 32) base-key)
           (type (unsigned-byte 64) tex-types))
  (let* ((gfx *mx-gfx*)
         (b (gs program stage identity))
         (a (gs program stage prefix))
         (slot (if (= stage (gfx-code shade-stage vertex)) 0 1))
         (pkey (mx-dx12-prog-key stage base-key tex-types))
         (i (present::progs-find b a stage pkey)))
    (declare (type (unsigned-byte 64) b a pkey) (type (unsigned-byte 32) slot i))
    (when (= b 0) (mx-dx12-unshaded 0) (return-from mx-dx12-program 0))
    (let* ((hit (not (or (= i (present::+progs-entries+))
                         (= (present::progs-check i (mx-dx12-hash b (ldb (byte 32 0) (present::progs-extra i))
                                                                  a (ldb (byte 32 32) (present::progs-extra i))))
                            0))))
           (j (if hit i (mx-dx12-translate stage a b base-key tex-types)))
           (h (present::progs-handle j)))
      (declare (type (unsigned-byte 32) j) (type (unsigned-byte 64) h))
      (setf (aref *mx-dx12-mask* slot) (present::progs-mask j) (aref *mx-dx12-entry* slot) j)
      (when (= h 0)
        (mx-dx12-unshaded (if hit 2 (case (isel::mxdxil-why *mx-dx12-xl*) (255 1) (254 3) (otherwise 2)))))
      h)))

;;; ---- render targets, clears, crops, and guest writeback --------------------------------------------------------

(defun mx-dx12-drop-image (img)
  "release cached SRVs referencing IMG and free the host DX12 image"
  (declare (type (unsigned-byte 32) img))
  (mx-dx12-srvs-drop img)
  (present:host-dx12p-image-free img)
  nil)

(defun mx-dx12-drop-target-image (img)
  "release cached crops and SRVs referencing target IMG and free it"
  (declare (type (unsigned-byte 32) img))
  (mx-dx12-crops-drop img)
  (mx-dx12-srvs-drop img)
  (present:present-target-free img)
  nil)

(defun mx-dx12-crops-drop (rt-image)
  "release all cached sub-rect crop images referencing RT-IMAGE"
  (declare (type (unsigned-byte 32) rt-image))
  (let ((c *mx-dx12-units*))
    (mx-dx12-drop-matching (+mx-dx12-crops+) (mxdu-crop-rt c) rt-image (mxdu-crop-image c) mx-dx12-drop-image
                           (mxdu-crop-rt c) (mxdu-crop-w c) (mxdu-crop-h c)
                           (mxdu-crop-dxf c) (mxdu-crop-rt-gen c)))
  nil)

(defmacro mx-dx12-ring-store (cap next-place id-arr free-fn id-form &rest sets)
  `(let ((id ,id-form)
         (slot ,next-place))
     (declare (type (unsigned-byte 32) id slot))
     (unless (= id 0)
       (unless (= (aref ,id-arr slot) 0)
         (,free-fn (aref ,id-arr slot)))
       (setf (aref ,id-arr slot) id
             ,@sets
             ,next-place (mod (+ slot 1) ,cap)))
     id))

(defun mx-dx12-target-bpp (mxfmt depth-p)
  "guest bytes per pixel for target format MXFMT"
  (declare (type (unsigned-byte 32) mxfmt))
  (if depth-p
      (case (mx-texfmt-gpu mxfmt) (#x13 2) (#x17 1) (#x19 8) (otherwise 4))
      (max 1 (isa.dx12:dx12-format-host-bytes mxfmt :color))))

(defun mx-dx12-target-span (w h pitch layout tile-mode bpp)
  "total guest byte span of a 2D target of dimensions W x H and BPP bytes/px"
  (declare (type (unsigned-byte 32) w h pitch bpp) (type (unsigned-byte 8) layout tile-mode))
  (let ((wb (if (= layout (gfx-code texture-layout block-linear))
                (if (> pitch 0) pitch (* w bpp))
                (max pitch (* w bpp)))))
    (declare (type (unsigned-byte 32) wb))
    (if (= layout (gfx-code texture-layout block-linear))
        (mx-bl-size wb h 1 (logand tile-mode 15) (ash tile-mode -4))
        (* (the (unsigned-byte 64) wb) h))))

(defun mx-dx12-target-slot-of (image)
  "target cache slot holding DX12 IMAGE, or +MX-DX12-TARGETS+ if none"
  (declare (type (unsigned-byte 32) image))
  (unless (= image 0)
    (let ((tc *mx-dx12-tcache*))
      (dotimes (i (+mx-dx12-targets+))
        (when (= (aref (mxdtc-image tc) i) image)
          (return-from mx-dx12-target-slot-of i)))))
  (+mx-dx12-targets+))

(defun mx-dx12-mark-target-dirty (image)
  "mark cached render target IMAGE as written by GPU and bump its generation"
  (declare (type (unsigned-byte 32) image))
  (let ((slot (mx-dx12-target-slot-of image))
        (tc *mx-dx12-tcache*))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot (+mx-dx12-targets+))
      (setf (aref (mxdtc-dirty tc) slot) 1
            (aref (mxdtc-write-gen tc) slot) (+ (aref (mxdtc-write-gen tc) slot) 1))))
  nil)

(defun mx-dx12-surface-va (gva gx gy bpp wb h bh bd linear-p)
  "guest VA of pixel (GX, GY) in a linear or block-linear 2D surface"
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) gx gy bpp wb h bh bd linear-p))
  (if (/= linear-p 0)
      (wrap 64 (+ gva (* gy wb) (* gx bpp)))
      (wrap 64 (+ gva (mx-bl-offset (* gx bpp) gy 0 wb h bh bd)))))

(defmacro do-wb-tiles ((p img w h max-h bpp plane tx ty tw th) &body body)
  (let ((ym (gensym "YM")) (xm (gensym "XM")))
    `(let ((,ty 0) (,ym ,max-h) (,xm (+mx-dx12-tile-px+)))
       (declare (type (unsigned-byte 32) ,ty ,ym ,xm))
       (loop while (< ,ty ,h) do
         (let ((,th (min ,ym (- ,h ,ty))) (,tx 0))
           (declare (type (unsigned-byte 32) ,th ,tx))
           (loop while (< ,tx ,w) do
             (let ((,tw (min ,xm (- ,w ,tx))))
               (declare (type (unsigned-byte 32) ,tw))
               (present:present-frame ,p)
               (when (= (host-dx12p-read-image-rect ,img ,tx ,ty ,tw ,th 0 ,bpp ,plane) 0)
                 (present:present-flush ,p)
                 (present:present-wait)
                 ,@body)
               (setq ,tx (+ ,tx ,tw))))
           (setq ,ty (+ ,ty ,th)))))))

(defun mx-dx12-finish-writeback (tc slot gva)
  "notify texture cache of GPU writeback at GVA and clear dirty flag for target SLOT"
  (declare (type mx-dx12-target-cache tc) (type (unsigned-byte 32) slot) (type (unsigned-byte 64) gva))
  (present::texcache-wrote gva (aref (mxdtc-wb-bytes tc) slot))
  (setf (aref (mxdtc-dirty tc) slot) 0)
  nil)

(defmacro with-wb-slot ((tc slot img gva w h mxfmt dxf layout pitch tile wb bh bd linear-p bpp-form) &body body)
  `(let* ((,img (aref (mxdtc-image ,tc) ,slot)) (,gva (aref (mxdtc-address ,tc) ,slot))
          (,w (aref (mxdtc-width ,tc) ,slot)) (,h (aref (mxdtc-height ,tc) ,slot))
          (,mxfmt (aref (mxdtc-mxfmt ,tc) ,slot)) (,dxf (aref (mxdtc-dxgifmt ,tc) ,slot))
          (,layout (aref (mxdtc-layout ,tc) ,slot)) (,pitch (aref (mxdtc-pitch ,tc) ,slot))
          (,tile (aref (mxdtc-tile-mode ,tc) ,slot))
          (,bh (logand ,tile 15)) (,bd (ash ,tile -4))
          (,linear-p (if (/= ,layout (gfx-code texture-layout block-linear)) 1 0))
          (,bpp-form (mx-dx12-target-bpp ,mxfmt (/= (aref (mxdtc-depth-p ,tc) ,slot) 0)))
          (,wb (if (= ,linear-p 1) (max ,pitch (* ,w ,bpp-form)) (if (> ,pitch 0) ,pitch (* ,w ,bpp-form)))))
     (declare (ignorable ,dxf)
              (type (unsigned-byte 32) ,img ,w ,h ,mxfmt ,dxf ,pitch ,wb ,bh ,bd ,linear-p ,bpp-form)
              (type (unsigned-byte 8) ,layout ,tile) (type (unsigned-byte 64) ,gva))
     (when (and (/= ,img 0) (mx-dx12-valid-va-p ,gva) (> ,w 0) (> ,h 0))
       ,@body)))

(defmacro do-wb-pixels ((p img w h max-h bpp plane gva sbpp wb bh bd linear-p dst idx) &body body)
  `(do-wb-tiles (,p ,img ,w ,h ,max-h ,bpp ,plane tx ty tw th)
     (dotimes (y th)
       (dotimes (x tw)
         (let ((,dst (mx-dx12-surface-va ,gva (+ tx x) (+ ty y) ,sbpp ,wb ,h ,bh ,bd ,linear-p))
               (,idx (+ x (* y tw))))
           (declare (type (unsigned-byte 32) ,idx) (type (unsigned-byte 64) ,dst))
           ,@body)))))

(defun mx-dx12-writeback-color-slot (p tc slot)
  "copy dirty color render target SLOT from DX12 back into guest RAM in tiles"
  (declare (type present:present p) (type mx-dx12-target-cache tc) (type (unsigned-byte 32) slot))
  (with-wb-slot (tc slot img gva w h mxfmt dxgifmt layout pitch tile wb bh bd linear-p hpp)
    (let* ((xfm (isa.dx12:dx12-format-transform mxfmt :color))
           (max-t (max 64 (min (+mx-dx12-tile-px+)
                               (floor (floor (+mx-dx12-writeback-size+) (max 1 (* hpp (+mx-dx12-tile-px+)))) 1)))))
      (declare (type (unsigned-byte 32) xfm max-t))
      (when (and (/= hpp 0) (/= xfm 1))
        (do-wb-pixels (p img w h max-t hpp 0 gva hpp wb bh bd linear-p dst px)
          (let ((src (* hpp px)))
            (declare (type (unsigned-byte 32) src))
            (if (= xfm 0)
                (case hpp
                  (1 (mx-gpu-write8 dst (present:host-dx12p-get src 1)))
                  (2 (mx-gpu-write16 dst (present:host-dx12p-get src 2)))
                  (otherwise
                   (loop for k from 0 below hpp by 4 do
                     (mx-gpu-write32 (wrap 64 (+ dst k)) (present:host-dx12p-get (wrap 32 (+ src k)) 4)))))
                (loop for k from 0 below hpp by xfm do
                  (dotimes (b xfm)
                    (mx-gpu-write8 (wrap 64 (+ dst k b))
                                   (present:host-dx12p-get (wrap 32 (+ src k (- xfm 1 b))) 1)))))))
        (mx-dx12-finish-writeback tc slot gva))))
  nil)

(defun mx-dx12-writeback-depth-slot (p tc slot)
  "copy dirty depth/stencil target SLOT from DX12 back into guest RAM in tiles"
  (declare (type present:present p) (type mx-dx12-target-cache tc) (type (unsigned-byte 32) slot))
  (with-wb-slot (tc slot img gva w h mxfmt dxgifmt layout pitch tile wb bh bd linear-p bpp)
    (let* ((zcode (mx-texfmt-gpu mxfmt))
           (d-hbpp (case zcode (#x13 2) (#x17 0) (otherwise 4)))
           (s-hbpp (case zcode ((#x14 #x16 #x17 #x19) 1) (otherwise 0)))
           (d32f (= dxgifmt (isa.dx12:dx12-value "DXGI_FORMAT_D32_FLOAT_S8X24_UINT"))))
      (declare (type (unsigned-byte 32) zcode d-hbpp s-hbpp))
      (when (> d-hbpp 0)
        (do-wb-pixels (p img w h (+mx-dx12-tile-px+) d-hbpp 0 gva bpp wb bh bd linear-p dst px)
          (let ((dsrc (* d-hbpp px)))
            (declare (type (unsigned-byte 32) dsrc))
            (case zcode
              (#x13 (mx-gpu-write16 dst (present:host-dx12p-get dsrc 2)))
              ((#x0A #x19) (mx-gpu-write32 dst (present:host-dx12p-get dsrc 4)))
              (otherwise
               (let* ((raw-d (present:host-dx12p-get dsrc 4))
                      (d24 (if d32f
                               (let ((f (min 1.0 (max 0.0 (core:bits-f32 raw-d)))))
                                 (ldb (byte 24 0) (fcvt-to-int :f32 :rne (f32-bits (* f 16777215.0)) 0 #xFFFFFF)))
                               (logand raw-d #xFFFFFF))))
                 (declare (type (unsigned-byte 32) raw-d d24))
                 (case zcode
                   (#x14 (mx-gpu-write32 dst (logior (ash d24 8) (mx-gpu-read8 dst))))
                   (#x16 (mx-gpu-write32 dst (logior d24 (ash (mx-gpu-read8 (wrap 64 (+ dst 3))) 24))))
                   (otherwise (mx-gpu-write32 dst d24)))))))))
      (when (> s-hbpp 0)
        (do-wb-pixels (p img w h (+mx-dx12-tile-px+) 1 1 gva bpp wb bh bd linear-p dst px)
          (let ((s (present:host-dx12p-get px 1)))
            (declare (type (unsigned-byte 32) s))
            (case zcode
              ((#x14 #x17) (mx-gpu-write8 dst s))
              (#x19 (mx-gpu-write32 (wrap 64 (+ dst 4)) s))
              (#x16 (mx-gpu-write8 (wrap 64 (+ dst 3)) s))))))
      (mx-dx12-finish-writeback tc slot gva)))
  nil)

(defun mx-dx12-writeback-slot (p tc slot)
  "write back dirty color or depth render target SLOT to guest RAM"
  (declare (type present:present p) (type mx-dx12-target-cache tc) (type (unsigned-byte 32) slot))
  (if (/= (aref (mxdtc-depth-p tc) slot) 0)
      (mx-dx12-writeback-depth-slot p tc slot)
      (mx-dx12-writeback-color-slot p tc slot)))

(defmacro do-matching-targets ((tc i img gva bytes) &body body)
  (let ((tg (gensym "TG")) (ts (gensym "TS")))
    `(let ((,tc *mx-dx12-tcache*))
       (dotimes (,i (+mx-dx12-targets+))
         (let ((,img (aref (mxdtc-image ,tc) ,i))
               (,tg (aref (mxdtc-address ,tc) ,i))
               (,ts (aref (mxdtc-wb-bytes ,tc) ,i)))
           (declare (type (unsigned-byte 32) ,img) (type (unsigned-byte 64) ,tg ,ts))
           (when (and (/= ,img 0) (/= ,tg 0)
                      (or (= ,bytes 0) (and (< ,gva (+ ,tg ,ts)) (< ,tg (+ ,gva ,bytes)))))
             ,@body))))))

(defun mx-dx12-sync-targets (p gva bytes)
  "write back dirty DX12 render targets overlapping [GVA, GVA + BYTES) (all when BYTES = 0)"
  (declare (type present:present p) (type (unsigned-byte 64) gva bytes))
  (when (= (present:pr-open p) 0) (return-from mx-dx12-sync-targets nil))
  (do-matching-targets (tc i img gva bytes)
    (when (/= (aref (mxdtc-dirty tc) i) 0)
      (mx-dx12-writeback-slot p tc i)))
  nil)

(defun mx-dx12-before-read (gva bytes)
  "flush and write back dirty DX12 render targets overlapping guest read [GVA, GVA + BYTES)"
  (declare (type (unsigned-byte 64) gva bytes))
  (let ((p present:*present*))
    (when (and p (/= (present:pr-open p) 0)) (mx-dx12-sync-targets p gva bytes)))
  nil)

(defun mx-dx12-flush-targets (p)
  "write back all dirty DX12 render targets to guest RAM and flush pending commands"
  (declare (type present:present p))
  (when (/= (present:pr-open p) 0) (mx-dx12-sync-targets p 0 0) (present:present-flush p))
  nil)

(defun mx-dx12-wrote (gva bytes)
  "invalidate cached DX12 render targets whose guest span overlaps write [GVA, GVA + BYTES)"
  (declare (type (unsigned-byte 64) gva bytes))
  (do-matching-targets (tc i img gva bytes)
    (mx-dx12-drop-target-image img)
    (mx-dx12-clear-target-slot tc i))
  nil)

(defun mx-dx12-target-dxf-info (mxfmt depth-p)
  "Resolve (values dxgifmt xform supported-p) for guest render target format MXFMT."
  ;; UNVERIFIED on RTX 4090: X8Z24_X16V8S8 (#x1D) and byte-swapped B8G8R8A8 (#x47, xfm=4) RT paths.
  (declare (type (unsigned-byte 32) mxfmt))
  (let* ((dxf (if depth-p
                  (isa.dx12:dx12-format-of mxfmt :depth)
                  (isa.dx12:dx12-format-of mxfmt :color)))
         (xfm (if depth-p
                  (isa.dx12:dx12-format-transform mxfmt :depth)
                  (isa.dx12:dx12-format-transform mxfmt :color)))
         (ok (and (/= dxf 0)
                  (if depth-p
                      (or (= xfm 0) (= dxf (isa.dx12:dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT")))
                      (/= xfm 1)))))
    (declare (type (unsigned-byte 32) dxf xfm))
    (values dxf xfm ok)))

(defun mx-dx12-target (address width height mxfmt depth-p &optional (layout 0) (pitch 0) (tile-mode 0))
  "find or allocate a DX12 presenter target for (ADDRESS WIDTH HEIGHT MXFMT DEPTH-P) -> image id, 0 on refusal"
  (declare (type (unsigned-byte 64) address)
           (type (unsigned-byte 32) width height mxfmt layout pitch tile-mode))
  (when (or (not (mx-dx12-valid-va-p address)) (= width 0) (= height 0) (= mxfmt 0))
    (return-from mx-dx12-target 0))
  (multiple-value-bind (dxgifmt xform ok) (mx-dx12-target-dxf-info mxfmt depth-p)
    (declare (ignore xform))
    (let* ((bpp (mx-dx12-target-bpp mxfmt depth-p))
           (lay (logand layout #xFF)) (tm (logand tile-mode #xFF))
           (span (mx-dx12-target-span width height pitch lay tm bpp))
           (tc *mx-dx12-tcache*))
      (declare (type (unsigned-byte 32) dxgifmt bpp) (type (unsigned-byte 8) lay tm) (type (unsigned-byte 64) span))
      (unless ok (return-from mx-dx12-target 0))
      (macrolet ((record (i img reset)
                   `(progn
                      (setf (aref (mxdtc-mxfmt tc) ,i) mxfmt (aref (mxdtc-layout tc) ,i) lay
                            (aref (mxdtc-pitch tc) ,i) pitch (aref (mxdtc-tile-mode tc) ,i) tm
                            (aref (mxdtc-wb-bytes tc) ,i) span (aref (mxdtc-depth-p tc) ,i) (if depth-p 1 0))
                      ,@(when reset
                          `((setf (aref (mxdtc-address tc) ,i) address (aref (mxdtc-width tc) ,i) width
                                  (aref (mxdtc-height tc) ,i) height (aref (mxdtc-dxgifmt tc) ,i) dxgifmt
                                  (aref (mxdtc-image tc) ,i) ,img (aref (mxdtc-dirty tc) ,i) 0
                                  (aref (mxdtc-write-gen tc) ,i) 0)))
                      ,img)))
        (dotimes (i (+mx-dx12-targets+))
          (when (and (/= (aref (mxdtc-image tc) i) 0)
                     (= (aref (mxdtc-address tc) i) address) (= (aref (mxdtc-width tc) i) width)
                     (= (aref (mxdtc-height tc) i) height) (= (aref (mxdtc-dxgifmt tc) i) dxgifmt))
            (return-from mx-dx12-target (record i (aref (mxdtc-image tc) i) nil))))
        (let ((img (present:present-target width height dxgifmt))
              (slot (mxdtc-next tc)))
          (declare (type (unsigned-byte 32) img slot))
          (when (= img 0) (return-from mx-dx12-target 0))
          (dotimes (i (+mx-dx12-targets+))
            (when (= (aref (mxdtc-address tc) i) address) (setq slot i) (return)))
          (when (= slot (mxdtc-next tc))
            (dotimes (i (+mx-dx12-targets+))
              (when (= (aref (mxdtc-image tc) i) 0) (setq slot i) (return)))
            (when (and (= slot (mxdtc-next tc)) (/= (aref (mxdtc-image tc) slot) 0))
              (setf (mxdtc-next tc) (mod (+ slot 1) (+mx-dx12-targets+)))))
          (unless (= (aref (mxdtc-image tc) slot) 0)
            (when (and (/= (aref (mxdtc-dirty tc) slot) 0) (/= (aref (mxdtc-address tc) slot) address))
              (mx-dx12-writeback-slot present:*present* tc slot))
            (mx-dx12-drop-target-image (aref (mxdtc-image tc) slot)))
          (record slot img t))))))

(defun mx-dx12-target-at (address)
  "most recent DX12 image matching guest GPU address ADDRESS -> image id or 0"
  (declare (type (unsigned-byte 64) address))
  (unless (= address 0)
    (let ((tc *mx-dx12-tcache*))
      (dotimes (i (+mx-dx12-targets+))
        (when (and (= (aref (mxdtc-address tc) i) address)
                   (/= (aref (mxdtc-image tc) i) 0))
          (return-from mx-dx12-target-at (aref (mxdtc-image tc) i))))))
  0)

(defun mx-dx12-target-for-cpu (cpu-addr width height)
  "colour target in *MX-DX12-TCACHE* whose GMMU address maps to CPU-ADDR, preferring WIDTH x HEIGHT and latest write-gen -> image id or 0"
  (declare (type (unsigned-byte 64) cpu-addr) (type (unsigned-byte 32) width height))
  (let ((tc *mx-dx12-tcache*) (exact-img 0) (any-img 0) (exact-gen 0) (any-gen 0)
        (pa-cpu (ldb (byte 39 0) cpu-addr)))
    (declare (type (unsigned-byte 32) exact-img any-img) (type (unsigned-byte 64) pa-cpu exact-gen any-gen))
    (unless (= pa-cpu 0)
      (dotimes (i (+mx-dx12-targets+))
        (let ((img (aref (mxdtc-image tc) i))
              (fmt (aref (mxdtc-mxfmt tc) i)))
          (declare (type (unsigned-byte 32) img fmt))
          (when (and (/= img 0) (= (isa.dx12:dx12-format-of fmt :depth) 0))
            (let* ((gva (aref (mxdtc-address tc) i))
                   (pa (if (mx-dx12-valid-va-p gva) (gmmu-translate gva) 0))
                   (gen (aref (mxdtc-write-gen tc) i)))
              (declare (type (unsigned-byte 64) gva pa gen))
              (when (and (/= pa 0) (= (ldb (byte 39 0) pa) pa-cpu))
                (when (and (= (aref (mxdtc-width tc) i) width)
                           (= (aref (mxdtc-height tc) i) height)
                           (or (= exact-img 0) (> gen exact-gen)))
                  (setq exact-img img exact-gen gen))
                (when (or (= any-img 0) (> gen any-gen))
                  (setq any-img img any-gen gen))))))))
    (if (/= exact-img 0) exact-img any-img)))

(defun mx-dx12-use-target (addr pw ph fmt depth-p layout pitch tile-mode dirty-p)
  "obtain/allocate render target for ADDR and mark write usage + optional dirty tracking"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) pw ph fmt pitch)
           (type (unsigned-byte 8) layout tile-mode dirty-p))
  (let ((img (mx-dx12-target addr pw ph fmt depth-p layout pitch tile-mode)))
    (declare (type (unsigned-byte 32) img))
    (when (/= img 0)
      (present:present-target-use img 0)
      (when (/= dirty-p 0)
        (mx-dx12-mark-target-dirty img)))
    img))

(defun mx-dx12-clear (p ch)
  "execute a Maxwell 3D clear event on the DX12 presenter over abstract *MX-GFX*"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (unless (isa.sm53::mx-render-on-p ch)
    (return-from mx-dx12-clear nil))
  (let* ((gfx *mx-gfx*)
         (cmask (logand (gs clear write-mask) #xF))
         ;; UNVERIFIED on RTX 4090: zero stencil-mask skip, cmask=0 color skip, and negative gx/gy clipping.
         (aspects (logand (gs clear aspects) (if (= (gs clear stencil-mask) 0) (lognot 4) #xFF)))
         (pw (max 1 (gs pass width)))
         (ph (max 1 (gs pass height)))
         (gx (gs clear x))
         (gy (gs clear y))
         (x0 (min (the (signed-byte 32) pw) (max 0 gx)))
         (y0 (min (the (signed-byte 32) ph) (max 0 gy)))
         (x1 (the (signed-byte 32) (min (the (signed-byte 64) pw) (+ (the (signed-byte 64) gx) (gs clear width)))))
         (y1 (the (signed-byte 32) (min (the (signed-byte 64) ph) (+ (the (signed-byte 64) gy) (gs clear height)))))
         (cw (if (> x1 x0) (- x1 x0) 0))
         (ch-px (if (> y1 y0) (- y1 y0) 0))
         (att (gs clear attachment))
         (cimg 0)
         (dimg 0))
    (declare (type (unsigned-byte 32) pw ph cw ch-px att cimg dimg)
             (type (unsigned-byte 8) cmask aspects)
             (type (signed-byte 32) gx gy x0 y0 x1 y1))
    (when (or (= cw 0) (= ch-px 0) (= aspects 0))
      (return-from mx-dx12-clear nil))
    (present:present-frame p)
    (when (and (/= (logand aspects 1) 0) (/= cmask 0) (< att (min 8 (gs color-target count))))
      (setq cimg (mx-dx12-use-target (gs attachment att address) pw ph (gs color-target att format)
                                     nil (gs attachment att layout) (gs attachment att pitch)
                                     (gs attachment att tile-mode) 1))
      (unless (= cimg 0)
        (setq *mx-dx12-last-image* cimg)))
    (when (/= (logand aspects (if (/= (gs depth-target stencil-format) 0) 6 2)) 0)
      (setq dimg (mx-dx12-use-target (gs depth-attachment address) pw ph (gs depth-target format)
                                     t (gs depth-attachment layout) (gs depth-attachment pitch)
                                     (gs depth-attachment tile-mode) 1)))
    (let* ((dmask (if (and (/= dimg 0) (/= (gs depth-target stencil-format) 0)) 6 2))
           (c-en (if (and (/= cimg 0) (/= cmask 0)) 1 0))
           (dx-aspects (logior c-en (if (/= dimg 0) (logand aspects dmask) 0))))
      (declare (type (unsigned-byte 8) dmask c-en dx-aspects))
      (when (/= dx-aspects 0)
        ;; UNVERIFIED: partial Maxwell clear write-mask routing compiled & routed to
        ;; hardware-validated present-clear-masked; partial-mask Maxwell trigger untested in mxdx12_gpu.
        (when (/= c-en 0)
          (present:present-clear-masked cimg (gs clear r) (gs clear g) (gs clear b) (gs clear a)
                                        cmask x0 y0 cw ch-px))
        (when (/= (logand dx-aspects 6) 0)
          (present:present-clear 0 dimg 0.0 0.0 0.0 0.0 (gs clear depth) (gs clear stencil)
                                 x0 y0 cw ch-px (logand dx-aspects 6))))))
  nil)

;;; ---- textures and samplers (t0..t19, s0..s19) ---------------------------------------------------------------

(defun mx-dx12-srvs-drop (image)
  "release all cached SRVs referencing IMAGE"
  (declare (type (unsigned-byte 32) image))
  (let ((c *mx-dx12-units*))
    (mx-dx12-drop-matching (+mx-dx12-srvs+) (mxdu-srv-image c) image (mxdu-srv-id c) present:host-dx12p-srv-free
                           (mxdu-srv-image c) (mxdu-srv-key c)))
  nil)

(defun mx-dx12-tex-refuse (gfx u why)
  "record texture refusal on unit U -> 0"
  (declare (type gfx gfx) (type (unsigned-byte 32) u) (type (unsigned-byte 8) why))
  (setf (gs texture u enable) 0)
  (setq *mx-dx12-tex-refused* (+ *mx-dx12-tex-refused* 1))
  (when (mx-dx12-say-once (+ 8 why))
    (case why
      (0 (say 0 "maxwell dx12: texture format unsupported or needs repack (counted)"))
      (1 (say 0 "maxwell dx12: invalid cube texture dimensions (counted)"))
      (2 (say 0 "maxwell dx12: texture exceeds 16 MiB upload window (counted)"))
      (otherwise (say 0 "maxwell dx12: DX12 upload ring exhausted during texture upload (counted)"))))
  0)

(defun mx-dx12-put-bl-slice (off gva wb rows z0 batch-d full-rows bh bd)
  "detile block-linear slice range [Z0, Z0 + BATCH-D) of guest surface GVA into DX12 upload ring at OFF"
  (declare (type (unsigned-byte 32) off wb rows z0 batch-d full-rows bh bd) (type (unsigned-byte 64) gva))
  (let ((fast (if (and (= (logand gva 3) 0) (= (logand wb 3) 0)) 1 0)))
    (declare (type (unsigned-byte 8) fast))
    (dotimes (zi batch-d)
      (let ((z (+ z0 zi)))
        (declare (type (unsigned-byte 32) z))
        (dotimes (y rows)
          (let ((row-off (wrap 32 (+ off (* (+ (* zi rows) y) wb)))))
            (declare (type (unsigned-byte 32) row-off))
            (if (/= fast 0)
                (let ((x 0))
                  (declare (type (unsigned-byte 32) x))
                  (loop while (< x wb) do
                    (present:present-put32 (wrap 32 (+ row-off x))
                                           (mx-gpu-read32 (wrap 64 (+ gva (mx-bl-offset x y z wb full-rows bh bd)))))
                    (setq x (+ x 4))))
                (dotimes (x wb)
                  (present:present-put8 (wrap 32 (+ row-off x))
                                        (mx-gpu-read8 (wrap 64 (+ gva (mx-bl-offset x y z wb full-rows bh bd))))))))))))
  nil)

(defun mx-dx12-stencil-offset (comps)
  "guest byte offset of the stencil byte within a texel of TIC COMPONENTS code COMPS, or -1 if none"
  (declare (type (unsigned-byte 32) comps))
  (case comps (#x29 0) (#x2B 3) (#x30 4) (otherwise -1)))

(defun mx-dx12-tex-dxf (code comps)
  "host DXGI format for guest texture CODE (TIC COMPONENTS COMPS), preserving native depth/stencil formats"
  (declare (type (unsigned-byte 32) code comps))
  (case comps
    ((#x29 #x2A #x2B) (isa.dx12:dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT"))
    (#x2F (isa.dx12:dx12-value "DXGI_FORMAT_D32_FLOAT"))
    (#x30 (isa.dx12:dx12-value "DXGI_FORMAT_D32_FLOAT_S8X24_UINT"))
    (#x3A (isa.dx12:dx12-value "DXGI_FORMAT_D16_UNORM"))
    (otherwise (isa.dx12:dx12-format-of code :texture))))

(defun mx-dx12-host-tex-dxf (code comps srgb)
  "resolve base host DXGI format for texture CODE / COMPS with optional SRGB flag"
  (declare (type (unsigned-byte 32) code comps) (type (unsigned-byte 8) srgb))
  (let* ((dxf0 (mx-dx12-tex-dxf code comps))
         (sdxf (if (/= srgb 0) (isa.dx12:dx12-srgb-format dxf0) 0)))
    (declare (type (unsigned-byte 32) dxf0 sdxf))
    (if (/= sdxf 0) sdxf dxf0)))

(defun mx-dx12-target-dxf (img)
  "cached render target DXGI format of DX12 image IMG, or 0"
  (declare (type (unsigned-byte 32) img))
  (if (= img 0)
      0
      (let ((slot (mx-dx12-target-slot-of img)))
        (declare (type (unsigned-byte 32) slot))
        (if (< slot (+mx-dx12-targets+)) (aref (mxdtc-dxgifmt *mx-dx12-tcache*) slot) 0))))

(defmacro mx-dx12-gget (bytes base off)
  (case bytes
    (1 `(mx-gpu-read8 (wrap 64 (+ ,base ,off))))
    (2 `(mx-gpu-read16 (wrap 64 (+ ,base ,off))))
    (4 `(mx-gpu-read32 (wrap 64 (+ ,base ,off))))
    (8 `(mx-gpu-read64 (wrap 64 (+ ,base ,off))))))

(defmacro mx-dx12-uput (bytes base off val limit)
  (case bytes
    (1 `(when (< ,off ,limit) (present:present-put8 (wrap 32 (+ ,base ,off)) ,val)))
    (2 `(when (<= (+ ,off 2) ,limit) (present:present-put16 (wrap 32 (+ ,base ,off)) ,val)))
    (4 `(when (<= (+ ,off 4) ,limit) (present:present-put32 (wrap 32 (+ ,base ,off)) ,val)))
    (8 `(let ((v64 ,val))
          (when (<= (+ ,off 4) ,limit)
            (present:present-put32 (wrap 32 (+ ,base ,off)) (ldb (byte 32 0) v64)))
          (when (<= (+ ,off 8) ,limit)
            (present:present-put32 (wrap 32 (+ ,base ,off 4)) (ldb (byte 32 32) v64)))))))

(defun mx-dx12-target-crop (rt-image w h dxf)
  "return cached or newly copied W x H crop image of render target RT-IMAGE"
  (declare (type (unsigned-byte 32) rt-image w h dxf))
  (let* ((c *mx-dx12-units*)
         (tc *mx-dx12-tcache*)
         (tslot (mx-dx12-target-slot-of rt-image))
         (rt-gen (if (< tslot (+mx-dx12-targets+)) (aref (mxdtc-write-gen tc) tslot) 0)))
    (declare (type (unsigned-byte 32) tslot) (type (unsigned-byte 64) rt-gen))
  (flet ((refresh (img)
           (declare (type (unsigned-byte 32) img))
           (host-dx12p-copy-image-rect img rt-image 0 0 w h)
           (present:host-dx12p-image-use img 1)
           img))
    (dotimes (i (+mx-dx12-crops+))
      (let ((img (aref (mxdu-crop-image c) i)))
        (declare (type (unsigned-byte 32) img))
        (when (and (/= img 0) (= (aref (mxdu-crop-rt c) i) rt-image)
                   (= (aref (mxdu-crop-w c) i) w) (= (aref (mxdu-crop-h c) i) h) (= (aref (mxdu-crop-dxf c) i) dxf))
          (unless (= (aref (mxdu-crop-rt-gen c) i) rt-gen)
            (refresh img)
            (setf (aref (mxdu-crop-rt-gen c) i) rt-gen))
          (return-from mx-dx12-target-crop img))))
    (mx-dx12-ring-store (+mx-dx12-crops+) (mxdu-crop-next c) (mxdu-crop-image c)
                        mx-dx12-drop-image
                        (let ((img (present:host-dx12p-texture w h 1 1 1 dxf 0)))
                          (declare (type (unsigned-byte 32) img))
                          (if (= img 0) 0 (refresh img)))
                        (aref (mxdu-crop-rt c) slot) rt-image (aref (mxdu-crop-w c) slot) w
                        (aref (mxdu-crop-h c) slot) h (aref (mxdu-crop-dxf c) slot) dxf
                        (aref (mxdu-crop-rt-gen c) slot) rt-gen))))

(defun mx-dx12-target-attached-p (gfx image)
  "true when DX12 IMAGE is currently attached as an active color or depth render target"
  (declare (type gfx gfx) (type (unsigned-byte 32) image))
  (let ((nrt (min 8 (gfx-ref gfx color-target count))))
    (declare (type (unsigned-byte 32) nrt))
    (dotimes (c nrt)
      (let ((addr (gfx-ref gfx attachment c address))
            (fmt (gfx-ref gfx color-target c format)))
        (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) fmt))
        (unless (or (= addr 0) (= fmt 0))
          (when (= (mx-dx12-target-at addr) image)
            (return-from mx-dx12-target-attached-p t)))))
    (let ((da (gfx-ref gfx depth-attachment address))
          (df (gfx-ref gfx depth-target format)))
      (declare (type (unsigned-byte 64) da) (type (unsigned-byte 32) df))
      (when (and (/= da 0) (/= df 0)
                 (or (/= (gfx-ref gfx depth test) 0)
                     (/= (gfx-ref gfx depth write) 0)
                     (/= (gfx-ref gfx stencil test) 0)))
        (when (= (mx-dx12-target-at da) image)
          (return-from mx-dx12-target-attached-p t)))))
  nil)

(defun mx-dx12-target-dims (image)
  "return (values width height dxgifmt) of cached render target IMAGE"
  (declare (type (unsigned-byte 32) image))
  (let ((tc *mx-dx12-tcache*))
    (dotimes (i (+mx-dx12-targets+))
      (when (= (aref (mxdtc-image tc) i) image)
        (return-from mx-dx12-target-dims
          (values (aref (mxdtc-width tc) i)
                  (aref (mxdtc-height tc) i)
                  (aref (mxdtc-dxgifmt tc) i))))))
  (values 0 0 0))

(defun mx-dx12-level-bytes (comps w h d bl pitch bh bd level)
  "guest byte size of mip LEVEL of a texture W x H x D"
  (declare (type (unsigned-byte 32) comps w h d pitch bh bd level))
  (let* ((lw (max 1 (ash w (- level))))
         (lh (max 1 (ash h (- level))))
         (ld (max 1 (ash d (- level))))
         (lwb (mx-tex-row-bytes comps lw))
         (lrows (mx-tex-block-rows comps lh)))
    (declare (type (unsigned-byte 32) lw lh ld lwb lrows))
    (if bl
        (mx-bl-size lwb lrows ld (gpu-bl-level-bh lrows bh) (gpu-bl-level-bd d bd level))
        (* (if (= pitch 0) lwb pitch) lrows ld))))

(defun mx-dx12-tex-layer-bytes (comps w h d levels bl pitch bh bd)
  "guest byte stride from one array/cube layer to the next across LEVELS mip levels"
  (declare (type (unsigned-byte 32) comps w h d levels pitch bh bd))
  (let ((sz 0))
    (declare (type (unsigned-byte 64) sz))
    (dotimes (l levels)
      (setq sz (+ sz (mx-dx12-level-bytes comps w h d bl pitch bh bd l))))
    (if bl
        (let* ((rows0 (mx-tex-block-rows comps h))
               (abh (gpu-bl-level-bh rows0 bh))
               (abd (gpu-bl-level-bd d bd 0))
               (al (ash 512 (+ abh abd))))
          (declare (type (unsigned-byte 32) rows0 abh abd) (type (unsigned-byte 64) al))
          (* (floor (+ sz al -1) al) al))
        sz)))

(defun mx-dx12-drop-evicted-tex ()
  (unless (= present::*texcache-evicted* 0)
    (mx-dx12-drop-image present::*texcache-evicted*))
  nil)

(defun mx-dx12-tex-shape (kind)
  "Decode canonical texture KIND -> (values d3-p cube-p)."
  (declare (type (unsigned-byte 8) kind))
  (values (= kind (gfx-code texture-kind d3))
          (or (= kind (gfx-code texture-kind cube))
              (= kind (gfx-code texture-kind cube-shadow)))))

(defun mx-dx12-tex-comps (code)
  "TIC components code for canonical texture format CODE."
  (declare (type (unsigned-byte 32) code))
  (logand (mx-texfmt-gpu code) #x7F))

(defun mx-dx12-tex-src-va (level-gva x y z gbytes lwb lrows lpitch bl lbh lbd)
  (declare (type (unsigned-byte 64) level-gva)
           (type (unsigned-byte 32) x y z gbytes lwb lrows lpitch lbh lbd))
  (wrap 64 (+ level-gva
              (if bl
                  (mx-bl-offset (* x gbytes) y z lwb lrows lbh lbd)
                  (+ (* z lpitch lrows) (* y lpitch) (* x gbytes))))))

(defun mx-dx12-put-xfm-texels (at level-gva lw lh z0 batch-d bl lwb lrows lbh lbd lpitch
                               gbytes comps code xfm ds-repack copy-bpp)
  (declare (type (unsigned-byte 32) at lw lh z0 batch-d lwb lrows lbh lbd lpitch gbytes comps code xfm copy-bpp)
           (type (unsigned-byte 64) level-gva))
  (dotimes (zi batch-d)
    (let ((z (+ z0 zi)))
      (declare (type (unsigned-byte 32) z))
      (dotimes (y lh)
        (dotimes (x lw)
          (let ((src (mx-dx12-tex-src-va level-gva x y z gbytes lwb lrows lpitch bl lbh lbd))
                (uoff (wrap 32 (+ at (* copy-bpp (+ x (* y lw) (* zi lw lh)))))))
            (declare (type (unsigned-byte 64) src) (type (unsigned-byte 32) uoff))
            (cond (ds-repack
                   (let ((raw32 (mx-gpu-read32 src)))
                     (declare (type (unsigned-byte 32) raw32))
                     (present:present-put32 uoff
                                            (case comps
                                              (#x29 (ldb (byte 24 8) raw32))
                                              ((#x2A #x2B) (logand raw32 #xFFFFFF))
                                              (otherwise raw32)))))
                  ((= xfm 1)
                   (macrolet ((rd (bytes off) `(mx-dx12-gget ,bytes src ,off))
                              (wr (bytes off val) `(mx-dx12-uput ,bytes uoff ,off ,val copy-bpp)))
                     (isa.dx12:dx12-repack code :texture rd wr)))
                  (t
                   (loop for k from 0 below copy-bpp by xfm do
                     (dotimes (b xfm)
                       (present:present-put8 (wrap 32 (+ uoff k b))
                                             (mx-gpu-read8 (wrap 64 (+ src k (- xfm 1 b))))))))))))))
  nil)

(defun mx-dx12-tex-alias-dxf (comps dxf tdxf)
  "resolve depth render-target alias format for TIC COMPONENTS COMPS when TDXF is D24S8"
  (declare (type (unsigned-byte 32) comps dxf tdxf))
  (if (and (or (= comps #x0D) (= comps #x0E))
           (= tdxf (isa.dx12:dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT")))
      tdxf
      dxf))

(defun mx-dx12-tex-depth-dxf (image host-dxf)
  "prefer cached depth render-target format of IMAGE over HOST-DXF when IMAGE is a depth target"
  (declare (type (unsigned-byte 32) image host-dxf))
  (let ((tdxf (mx-dx12-target-dxf image)))
    (declare (type (unsigned-byte 32) tdxf))
    (if (and (/= tdxf 0) (isa.dx12:dx12-depth-format-p tdxf)) tdxf host-dxf)))

(defun mx-dx12-texture-at (p ch u handle)
  "resolve or upload guest texture unit U from HANDLE -> DX12 image id, or 0"
  (declare (type present:present p) (type (unsigned-byte 32) ch u handle))
  (let ((gfx *mx-gfx*))
    (when (= (mx-derive-texture ch u handle) 0)
      (return-from mx-dx12-texture-at 0))
    (multiple-value-bind (d3 is-cube) (mx-dx12-tex-shape (gs texture u kind))
      (let* ((code (gs texture u format))
             (raw-d (gs texture u depth))
             (d (if d3 raw-d 1))
             (layers (cond (is-cube 6) ((not d3) (max 1 raw-d)) (t 1)))
             (comps (mx-dx12-tex-comps code))
           (ds-repack (or (= comps #x29) (= comps #x2A) (= comps #x2B) (= comps #x30)))
           (srgb-bit (if (/= (gs texture u srgb) 0) 1 0))
           (host-dxf (mx-dx12-host-tex-dxf code comps srgb-bit))
           (xfm (if ds-repack 1 (isa.dx12:dx12-format-transform code :texture)))
           (w (gs texture u width)) (h (gs texture u height))
           (levels (gpu-tex-levels w h d is-cube (gs texture u levels)))
           (wb (mx-tex-row-bytes comps w)) (rows (mx-tex-block-rows comps h))
           (bl (= (gs texture u layout) (gfx-code texture-layout block-linear)))
           (tile (gs texture u tile-mode)) (bh (logand tile 15)) (bd (ash tile -4))
           (pitch (gs texture u pitch)) (gva (gs texture u address))
           (layer-stride (if (or (= host-dxf 0) (= w 0) (= h 0) (= wb 0) (= rows 0))
                             0 (mx-dx12-tex-layer-bytes comps w h d levels bl pitch bh bd)))
           (size (* (wrap 64 layers) layer-stride))
           (gbytes (if (= w 0) 0 (floor wb w)))
           (host-bpp (if (/= xfm 0) (isa.dx12:dx12-format-host-bytes code :texture) 0))
           (depth-p (isa.dx12:dx12-depth-format-p host-dxf))
           (d32s8 (= host-dxf (isa.dx12:dx12-value "DXGI_FORMAT_D32_FLOAT_S8X24_UINT")))
           (copy-bpp (if ds-repack 4 (if (/= xfm 0) (if d32s8 4 host-bpp) 0)))
           (st-off (mx-dx12-stencil-offset comps))
           (has-ds-stencil (and (/= st-off -1)
                                (or (= host-dxf (isa.dx12:dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT")) d32s8)))
           (host-wb (if (/= xfm 0) (* w copy-bpp) wb))
           (slice-upload (* (wrap 64 host-wb) rows))
           (slice-stage (mx-dx12-align256-span host-wb rows))
           (ring-slice (let ((s (mx-dx12-ring-slice))) (if (= s 0) (* 16 1024 1024) s)))
           (st-slice-stage (mx-dx12-align256-span w h)))
      (declare (type (unsigned-byte 32) code raw-d d layers xfm host-dxf comps
                     w h levels wb rows tile bh bd pitch gbytes host-bpp copy-bpp
                     host-wb ring-slice)
               (type (unsigned-byte 8) srgb-bit) (type (signed-byte 32) st-off)
               (type (unsigned-byte 64) gva layer-stride size slice-upload slice-stage st-slice-stage))
      (cond ((or (not (mx-dx12-valid-va-p gva))
                 (= host-dxf 0) (= w 0) (= h 0) (= wb 0) (= rows 0) (= size 0)
                 (> size (- +mx-dx12-va-limit+ gva))
                 (and (/= xfm 0) (or (= gbytes 0) (= copy-bpp 0))))
             (return-from mx-dx12-texture-at (mx-dx12-tex-refuse gfx u 0)))
            ((and is-cube (or (/= w h) (/= raw-d 1)))
             (return-from mx-dx12-texture-at (mx-dx12-tex-refuse gfx u 1)))
            ((or (= slice-upload 0) (> slice-upload ring-slice) (> slice-stage (+mx-dx12-tex-stage-size+))
                 (and has-ds-stencil (or (> (* w h) ring-slice) (> st-slice-stage (+mx-dx12-tex-stage-size+)))))
             (return-from mx-dx12-texture-at (mx-dx12-tex-refuse gfx u 2))))
      (let ((rt-img (mx-dx12-target-at gva)))
        (declare (type (unsigned-byte 32) rt-img))
        (when (/= rt-img 0)
          (multiple-value-bind (rw rh tdxf) (mx-dx12-target-dims rt-img)
            (let ((alias-dxf (mx-dx12-tex-alias-dxf comps host-dxf tdxf)))
              (declare (type (unsigned-byte 32) alias-dxf))
              (when (and (not d3) (not is-cube) (= layers 1) (= d 1) (= levels 1)
                         (/= tdxf 0) (= tdxf alias-dxf) (<= w rw) (<= h rh)
                         (not (mx-dx12-target-attached-p gfx rt-img)))
                (when (and (= w rw) (= h rh))
                  (present:host-dx12p-image-use rt-img 1)
                  (return-from mx-dx12-texture-at rt-img))
                (unless depth-p
                  (let ((crop (mx-dx12-target-crop rt-img w h alias-dxf)))
                    (declare (type (unsigned-byte 32) crop))
                    (when (/= crop 0) (return-from mx-dx12-texture-at crop)))))))))
      (let* ((tkey (logior tile (ash (if (> layers 1) (logand layers #xFFFF) 0) 8)
                           (ash srgb-bit 24) (ash (if is-cube 1 0) 25)))
             (i (present::texcache-find gva code w h d levels (gs texture u layout) tkey pitch size)))
        (declare (type (unsigned-byte 32) tkey i))
        (mx-dx12-drop-evicted-tex)
        (when (and (= present::*texcache-fresh* 0) (<= size (* 4 1024 1024))
                   (/= (aref *mx-dx12-tex-gen* i) *mx-dx12-sync-gen*))
          (let ((cur-hash (mx-dx12-bytes-hash gva size)))
            (declare (type (unsigned-byte 64) cur-hash))
            (when (or (/= cur-hash (aref *mx-dx12-tex-hash* i))
                      (/= size (aref *mx-dx12-tex-bytes* i))
                      (/= gva (aref *mx-dx12-tex-addr* i)))
              (present::texcache-wrote gva (max 1 size))
              (setq i (present::texcache-find gva code w h d levels (gs texture u layout) tkey pitch size))
              (mx-dx12-drop-evicted-tex))
            (setf (aref *mx-dx12-tex-gen* i) *mx-dx12-sync-gen*)))
        (when (= present::*texcache-fresh* 1)
          (let ((image (present::texcache-image i)))
            (declare (type (unsigned-byte 32) image))
            (dotimes (layer layers)
              (let ((layer-gva (wrap 64 (+ gva (* layer layer-stride)))) (lvl-off 0))
                (declare (type (unsigned-byte 64) layer-gva lvl-off))
                (dotimes (lvl levels)
                   (flet ((batch-cap (up st)
                            (declare (type (unsigned-byte 64) up st))
                            (max 1 (min (floor ring-slice (max 1 up))
                                        (floor (+mx-dx12-tex-stage-size+) (max 1 st))))))
                     (let* ((lw (max 1 (ash w (- lvl)))) (lh (max 1 (ash h (- lvl)))) (ld (max 1 (ash d (- lvl))))
                            (lwb (mx-tex-row-bytes comps lw)) (lrows (mx-tex-block-rows comps lh))
                            (lbh (if bl (gpu-bl-level-bh lrows bh) 0)) (lbd (if bl (gpu-bl-level-bd d bd lvl) 0))
                            (lpitch (if (= pitch 0) lwb pitch))
                            (l-host-wb (if (/= xfm 0) (* lw copy-bpp) lwb))
                            (l-slice-up (* (wrap 64 l-host-wb) lrows))
                            (l-slice-st (mx-dx12-align256-span l-host-wb lrows))
                            (max-batch-d (min ld (batch-cap l-slice-up l-slice-st)))
                            (st-max (if has-ds-stencil
                                        (min max-batch-d (batch-cap (* lw lh) (mx-dx12-align256-span lw lh)))
                                        max-batch-d))
                            (level-gva (wrap 64 (+ layer-gva lvl-off))) (z0 0))
                       (declare (type (unsigned-byte 32) lw lh ld lwb lrows lbh lbd lpitch l-host-wb max-batch-d st-max z0)
                                (type (unsigned-byte 64) l-slice-up l-slice-st level-gva))
                    (loop while (< z0 ld) do
                      (let* ((batch-d (min st-max (- ld z0)))
                             (b-up (wrap 32 (* batch-d l-slice-up)))
                             (b-st (wrap 32 (* batch-d l-slice-st)))
                             (at (mx-dx12-reserve-tex-upload p b-up 16 b-st 1)))
                        (declare (type (unsigned-byte 32) batch-d b-up b-st at))
                        (when (= at #xFFFFFFFF) (return-from mx-dx12-texture-at (mx-dx12-tex-refuse gfx u 3)))
                        (cond ((/= xfm 0)
                               (mx-dx12-put-xfm-texels at level-gva lw lh z0 batch-d bl lwb lrows lbh lbd lpitch
                                                       gbytes comps code xfm ds-repack copy-bpp))
                              (bl (mx-dx12-put-bl-slice at level-gva lwb lrows z0 batch-d lrows lbh lbd))
                              ((= lpitch lwb) (mx-dx12-guest-put at (wrap 64 (+ level-gva (* z0 lpitch lrows))) b-up))
                              (t (dotimes (zi batch-d)
                                   (let ((z (+ z0 zi)))
                                     (declare (type (unsigned-byte 32) z))
                                     (dotimes (y lrows)
                                       (mx-dx12-guest-put (wrap 32 (+ at (* (+ (* zi lrows) y) lwb)))
                                                          (wrap 64 (+ level-gva (* (+ (* z lrows) y) lpitch))) lwb))))))
                        (when (= image 0)
                          (setq image (present:host-dx12p-texture w h (if is-cube 1 d) layers levels host-dxf
                                                                  (cond (d3 2) (is-cube 4) (t 0))))
                          (present::texcache-set-image i image))
                        (when (= image 0) (return-from mx-dx12-texture-at (mx-dx12-tex-refuse gfx u 0)))
                        (if (and (= z0 0) (= batch-d ld) (not has-ds-stencil))
                            (present:host-dx12p-texture-copy image lvl layer lw lh ld at)
                            (host-dx12p-texture-copy-box image lvl layer 0 0 z0 lw lh batch-d at 0))
                        (when has-ds-stencil
                          (let* ((sb-up (wrap 32 (* batch-d lw lh)))
                                 (sb-st (wrap 32 (* batch-d (mx-dx12-align256-span lw lh))))
                                 (sat (mx-dx12-reserve-tex-upload p sb-up 16 sb-st 1)))
                            (declare (type (unsigned-byte 32) sb-up sb-st sat))
                            (when (= sat #xFFFFFFFF) (return-from mx-dx12-texture-at (mx-dx12-tex-refuse gfx u 3)))
                            (dotimes (zi batch-d)
                              (let ((z (+ z0 zi)))
                                (declare (type (unsigned-byte 32) z))
                                (dotimes (y lh)
                                  (dotimes (x lw)
                                    (present:present-put8
                                     (wrap 32 (+ sat x (* y lw) (* zi lw lh)))
                                     (mx-gpu-read8 (wrap 64 (+ (mx-dx12-tex-src-va level-gva x y z gbytes lwb lrows
                                                                                   lpitch bl lbh lbd)
                                                               st-off))))))))
                            (host-dx12p-texture-copy-box image lvl layer 0 0 z0 lw lh batch-d sat 1)))
                        (setq z0 (+ z0 batch-d))))
                    (setq lvl-off (+ lvl-off (mx-dx12-level-bytes comps w h d bl pitch bh bd lvl))))))))
            (present:host-dx12p-image-use image 1)
            (present::texcache-uploaded i)
            (setf (aref *mx-dx12-tex-addr* i) gva (aref *mx-dx12-tex-bytes* i) size
                  (aref *mx-dx12-tex-gen* i) *mx-dx12-sync-gen*
                  (aref *mx-dx12-tex-hash* i) (if (<= size (* 4 1024 1024)) (mx-dx12-bytes-hash gva size) 0))
            (setq *mx-dx12-tex-made* (+ *mx-dx12-tex-made* 1))))
        (present::texcache-image i))))))

(defmacro mx-dx12-pack-swizzle (gfx u s-var &body map-expr)
  `(let ((c0 0) (c1 0) (c2 0) (c3 0))
     (declare (type (unsigned-byte 32) c0 c1 c2 c3))
     (dotimes (o 4)
       (let* ((,s-var (case o
                        (0 (gs texture ,u swizzle-r))
                        (1 (gs texture ,u swizzle-g))
                        (2 (gs texture ,u swizzle-b))
                        (otherwise (gs texture ,u swizzle-a))))
              (v (progn ,@map-expr)))
         (declare (type (unsigned-byte 32) ,s-var v))
         (case o (0 (setq c0 v)) (1 (setq c1 v)) (2 (setq c2 v)) (otherwise (setq c3 v)))))
     (isa.dx12:dx12-shader-component-mapping c0 c1 c2 c3)))

(defun mx-dx12-swizzle (code u)
  "packed D3D12 Shader4ComponentMapping for unit U over guest texture format CODE"
  (declare (type (unsigned-byte 32) code u))
  (let ((gfx *mx-gfx*))
    (mx-dx12-pack-swizzle gfx u s
      (if (< s (gfx-code component-swizzle r))
          s
          (isa.dx12:dx12-texture-channel code (- s (gfx-code component-swizzle r)))))))

(defun mx-dx12-stencil-component (comps)
  "canonical component-swizzle of the stencil channel in TIC COMPONENTS code COMPS, or 0 for none"
  (declare (type (unsigned-byte 32) comps))
  (case comps
    ((#x0E #x29) (gfx-code component-swizzle r))
    ((#x0D #x2B #x30) (gfx-code component-swizzle g))
    (otherwise 0)))

(defun mx-dx12-reads-stencil-p (gfx u comps)
  "non-nil when unit U of GFX samples the stencil channel of a depth/stencil format"
  (declare (type gfx gfx) (type (unsigned-byte 32) u comps))
  (let ((sc (mx-dx12-stencil-component comps)))
    (declare (type (unsigned-byte 32) sc))
    (and (/= sc 0) (= (gs texture u swizzle-r) sc))))

(defun mx-dx12-stencil-srv-format (dxf)
  "DXGI uint stencil SRV format corresponding to depth-stencil format DXF, or 0 if none"
  (declare (type (unsigned-byte 32) dxf))
  (cond ((= dxf (isa.dx12:dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT"))
         (isa.dx12:dx12-value "DXGI_FORMAT_X24_TYPELESS_G8_UINT"))
        ((= dxf (isa.dx12:dx12-value "DXGI_FORMAT_D32_FLOAT_S8X24_UINT"))
         (isa.dx12:dx12-value "DXGI_FORMAT_X32_TYPELESS_G8X24_UINT"))
        (t 0)))

(defun mx-dx12-depth-swizzle (gfx u sc stencil-p)
  "packed D3D12 Shader4ComponentMapping for depth (.r) or stencil (.g in DXGI) SRV of unit U"
  (declare (type gfx gfx) (type (unsigned-byte 32) u sc))
  (mx-dx12-pack-swizzle gfx u s
    (cond (stencil-p
           (cond ((= s sc) (gfx-code component-swizzle g))
                 ((= s (gfx-code component-swizzle one)) (gfx-code component-swizzle one))
                 (t (gfx-code component-swizzle zero))))
          ((= s (gfx-code component-swizzle zero)) (gfx-code component-swizzle zero))
          ((= s (gfx-code component-swizzle one)) (gfx-code component-swizzle one))
          (t (gfx-code component-swizzle r)))))

(defun mx-dx12-reads-stencil-srv-p (gfx u comps dxf)
  "non-nil when unit U samples the stencil plane of DXGI format DXF"
  (declare (type gfx gfx) (type (unsigned-byte 32) u comps dxf))
  (and (/= (mx-dx12-stencil-srv-format dxf) 0) (mx-dx12-reads-stencil-p gfx u comps)))

(defun mx-dx12-srv (image format view-type mapping levels)
  "cached or newly created DX12 SRV id for IMAGE"
  (declare (type (unsigned-byte 32) image format view-type mapping levels))
  (let ((c *mx-dx12-units*)
        (key (present:present-mix (logior format (ash view-type 32) (ash levels 40)) mapping)))
    (declare (type (unsigned-byte 64) key))
    (dotimes (i (+mx-dx12-srvs+))
      (when (and (= (aref (mxdu-srv-image c) i) image)
                 (/= (aref (mxdu-srv-id c) i) 0)
                 (= (aref (mxdu-srv-key c) i) key))
        (return-from mx-dx12-srv (aref (mxdu-srv-id c) i))))
    (mx-dx12-ring-store (+mx-dx12-srvs+) (mxdu-srv-next c) (mxdu-srv-id c)
                        present:host-dx12p-srv-free
                        (present:host-dx12p-srv-make image format view-type mapping levels)
                        (aref (mxdu-srv-image c) slot) image
                        (aref (mxdu-srv-key c) slot) key)))

(defun mx-dx12-sampler (p u force-cmp &optional (int-p 0))
  "cached or newly created DX12 sampler id for *MX-GFX* sampler U; clamps to point/no-compare when INT-P /= 0"
  (declare (type present:present p) (type (unsigned-byte 32) u) (type (unsigned-byte 8) force-cmp int-p))
  (let ((c *mx-dx12-units*)
        (key (present:present-mix #xCBF29CE484222325 (logior force-cmp (ash int-p 8)))))
    (declare (type (unsigned-byte 64) key))
    (dotimes (i 8) (setq key (present:present-mix key (aref *mx-tsc* i))))
    (dotimes (i (+mx-dx12-samplers+))
      (when (and (= (aref (mxdu-smp-key c) i) key) (/= (aref (mxdu-smp-id c) i) 0))
        (return-from mx-dx12-sampler (aref (mxdu-smp-id c) i))))
    (let* ((ar (present:pr-arena p))
           (desc (isa.dx12:dx12-alloc ar "Dx12SamplerDesc"))
           (gfx *mx-gfx*)
           (saved-cmp (gs sampler u compare-enable))
           (saved-min (gs sampler u min-filter))
           (saved-mag (gs sampler u mag-filter))
           (saved-mip (gs sampler u mipmap-mode))
           (saved-aniso (gs sampler u anisotropy)))
      (declare (type (unsigned-byte 64) desc)
               (type (unsigned-byte 8) saved-cmp saved-min saved-mag saved-mip)
               (type single-float saved-aniso))
      (when (or (= force-cmp 0) (/= int-p 0))
        (setf (gs sampler u compare-enable) 0))
      (when (/= int-p 0)
        (setf (gs sampler u min-filter) (gfx-code filter nearest)
              (gs sampler u mag-filter) (gfx-code filter nearest)
              (gs sampler u mipmap-mode) (gfx-code mipmap-mode nearest)
              (gs sampler u anisotropy) 1.0))
      (isa.dx12:dx12-fill-sampler-desc ar desc gfx u (if (/= int-p 0) 0 force-cmp))
      (setf (gs sampler u compare-enable) saved-cmp
            (gs sampler u min-filter) saved-min
            (gs sampler u mag-filter) saved-mag
            (gs sampler u mipmap-mode) saved-mip
            (gs sampler u anisotropy) saved-aniso)
      (mx-dx12-ring-store (+mx-dx12-samplers+) (mxdu-smp-next c) (mxdu-smp-id c)
                          present:host-dx12p-sampler-free
                          (present:host-dx12p-sampler-make desc)
                          (aref (mxdu-smp-key c) slot) key))))

(defun mx-dx12-cbuf-word (stage bank w)
  "word W of STAGE's constant bank BANK in *MX-GFX*, 0 past bank size or outside 40-bit GMMU space"
  (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 32) bank w))
  (when (or (>= bank 18) (>= w #x4000))
    (return-from mx-dx12-cbuf-word 0))
  (let* ((gfx *mx-gfx*)
         (grp (cond ((= stage (gfx-code shade-stage fragment)) 4)
                    ((= stage (gfx-code shade-stage tess-control)) 1)
                    ((= stage (gfx-code shade-stage tess-eval)) 2)
                    ((= stage (gfx-code shade-stage geometry)) 3)
                    (t 0)))
         (e (+ (* 18 grp) bank))
         (size (gs constant-buffer e size))
         (address (gs constant-buffer e address))
         (end (* 4 (+ w 1))))
    (declare (type (unsigned-byte 32) grp e size end) (type (unsigned-byte 64) address))
    (if (or (not (mx-dx12-valid-va-p address)) (< size end) (> (+ address end) +mx-dx12-va-limit+))
        0
        (mx-gpu-read32 (+ address (* 4 w))))))

(defun mx-dx12-unit-handle (ch stage entry u word)
  "texture/sampler handle word for unit U of program ENTRY (STAGE)"
  (declare (type (unsigned-byte 32) ch entry u word) (type (unsigned-byte 8) stage))
  (let ((tag (present::progs-unit-bindless entry u)))
    (declare (type (unsigned-byte 64) tag))
    (if (= tag 0)
        (let* ((gfx *mx-gfx*)
               (bank (mxf :3d set-bindless-texture constant-buffer-slot-select (reg-3d ch set-bindless-texture)))
               (w (logand word #xFFFF)))
          (declare (type (unsigned-byte 32) bank w))
          (mx-dx12-cbuf-word stage bank w))
        (gpu-eval-bindless tag (bank off) (mx-dx12-cbuf-word stage bank off)))))

(defun mx-dx12-stage-tex-key (ch stage entry)
  "packed 2-bit per-unit integer texture numeric kind (1=uint, 2=sint) for active units of STAGE in ENTRY"
  (declare (type (unsigned-byte 32) ch entry) (type (unsigned-byte 8) stage))
  (let ((gfx *mx-gfx*)
        (ubase (if (= stage (gfx-code shade-stage vertex)) 16 0))
        (ucount (if (= stage (gfx-code shade-stage vertex)) 4 16))
        (key 0))
    (declare (type (unsigned-byte 32) ubase ucount) (type (unsigned-byte 64) key))
    (dotimes (k ucount key)
      (let* ((u (+ ubase k))
             (word (present::progs-unit entry u))
             (flags (ldb (byte 8 16) word))
             (dim (ldb (byte 8 24) word)))
        (declare (type (unsigned-byte 32) u word flags dim))
        (unless (or (= word #xFFFFFFFF)
                    (and (logtest flags +shade-sample-array+) (/= dim (gfx-code shade-dim dim-2d))))
          (when (/= (mx-derive-texture ch u (mx-dx12-unit-handle ch stage entry u word)) 0)
            (let* ((code (gs texture u format))
                   (comps (mx-dx12-tex-comps code))
                   (dxf0 (mx-dx12-tex-dxf code comps))
                   (tdxf (mx-dx12-target-dxf (mx-dx12-target-at (gs texture u address))))
                   (dxf (mx-dx12-tex-alias-dxf comps dxf0 tdxf))
                   (reads-stencil (mx-dx12-reads-stencil-srv-p gfx u comps dxf))
                   (nk (if reads-stencil 1 (mx-dx12-texfmt-num-kind code))))
              (declare (type (unsigned-byte 32) code comps dxf0 tdxf dxf)
                       (type (unsigned-byte 8) nk))
              (when (/= nk 0)
                (setq key (logior key (ash nk (* 2 u))))))))))))

(defun mx-dx12-unit (p ch stage entry u word)
  "resolve unit U for program ENTRY (STAGE) into *MX-DX12-UNITS* -> 0 or refusal reason (7)"
  (declare (type present:present p) (type (unsigned-byte 32) ch entry u word) (type (unsigned-byte 8) stage))
  (let* ((c *mx-dx12-units*)
         (gfx *mx-gfx*)
         (flags (ldb (byte 8 16) word))
         (dim (ldb (byte 8 24) word))
         (shadow (logtest flags +shade-sample-shadow+))
         (is-array (logtest flags +shade-sample-array+))
         (image (if (and is-array (/= dim (gfx-code shade-dim dim-2d)))
                    0
                    (mx-dx12-texture-at p ch u (mx-dx12-unit-handle ch stage entry u word)))))
    (declare (type (unsigned-byte 32) flags dim image))
    (when (= image 0)
      (return-from mx-dx12-unit 7))
    (multiple-value-bind (d3 is-cube) (mx-dx12-tex-shape (gs texture u kind))
      (let* ((code (gs texture u format))
             (comps (mx-dx12-tex-comps code))
             (host-dxf (mx-dx12-host-tex-dxf code comps (if (/= (gs texture u srgb) 0) 1 0)))
             (base-dxf (mx-dx12-tex-depth-dxf image host-dxf))
             (depth (isa.dx12:dx12-depth-format-p base-dxf))
             (st-dxf (mx-dx12-stencil-srv-format base-dxf))
             (reads-stencil (and depth (/= st-dxf 0) (mx-dx12-reads-stencil-p gfx u comps)))
             (srv-dxf (if reads-stencil st-dxf base-dxf))
             (mapping (if depth
                          (mx-dx12-depth-swizzle gfx u (mx-dx12-stencil-component comps) reads-stencil)
                          (mx-dx12-swizzle code u)))
             (view-type (cond (d3 1) (is-cube 2) (is-array 4) (t 0)))
             (tex-kind (mx-dx12-texfmt-num-kind code))
             (int-p (if (or reads-stencil (/= tex-kind 0)) 1 0))
             (levels (gpu-tex-levels (gs texture u width) (gs texture u height)
                                     (gs texture u depth) is-cube (gs texture u levels))))
        (declare (type (unsigned-byte 8) tex-kind int-p)
                 (type (unsigned-byte 32) code comps host-dxf base-dxf
                       st-dxf srv-dxf mapping view-type levels))
        (cond ((or (and shadow (or (not depth) (/= int-p 0)))
                   (and is-array (or d3 is-cube))
                   (not (eq d3 (= dim (gfx-code shade-dim dim-3d))))
                   (not (eq is-cube (= dim (gfx-code shade-dim dim-cube)))))
               7)
              (t
               (let ((srv (mx-dx12-srv image srv-dxf view-type mapping levels))
                     (smp (mx-dx12-sampler p u (if shadow 1 0) int-p)))
                 (declare (type (unsigned-byte 32) srv smp))
                 (if (or (= srv 0) (= smp 0))
                     7
                     (progn
                       (setf (aref (mxdu-unit-srvs c) u) srv
                             (aref (mxdu-unit-smps c) u) smp
                             (mxdu-unit-mask c) (logior (mxdu-unit-mask c) (ash 1 u)))
                       0)))))))))

(defun mx-dx12-units (p ch)
  "resolve all active VS/PS texture units for the current draw -> 0 or refusal reason"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (let ((c *mx-dx12-units*)
        (e0 (aref *mx-dx12-entry* 0))
        (e1 (aref *mx-dx12-entry* 1)))
    (declare (type (unsigned-byte 32) e0 e1))
    (setf (mxdu-unit-mask c) 0)
    (dotimes (u 20)
      (let* ((w0 (present::progs-unit e0 u))
             (w1 (present::progs-unit e1 u))
             (vs-p (/= w0 #xFFFFFFFF))
             (w (if vs-p w0 w1)))
        (declare (type (unsigned-byte 32) w0 w1 w))
        (if (/= w #xFFFFFFFF)
            (let ((why (mx-dx12-unit p ch
                                     (if vs-p (gfx-code shade-stage vertex) (gfx-code shade-stage fragment))
                                     (if vs-p e0 e1) u w)))
              (when (/= why 0) (return-from mx-dx12-units why)))
            (setf (aref (mxdu-unit-srvs c) u) 0 (aref (mxdu-unit-smps c) u) 0))))
    0))

;;; ---- constant buffers, vertex/index inputs, and draw ----------------------------------------------------------

(defun mx-dx12-zero-cbv (p)
  "allocate once per frame a 256-byte zeroed CBV in the DX12 upload ring -> ring offset, or #xFFFFFFFF"
  (declare (type present:present p))
  (let ((serial (present:pr-frames p)))
    (declare (type (unsigned-byte 64) serial))
    (when (/= *mx-dx12-zero-serial* serial)
      (let ((off (mx-dx12-reserve-upload p 256 256 0)))
        (declare (type (unsigned-byte 32) off))
        (when (= off #xFFFFFFFF)
          (return-from mx-dx12-zero-cbv #xFFFFFFFF))
        (dotimes (k 64)
          (present:present-put32 (wrap 32 (+ off (* 4 k))) 0))
        (setq *mx-dx12-zero-cbv* off
              *mx-dx12-zero-serial* serial)))
    *mx-dx12-zero-cbv*))

(defun mx-dx12-bind-stage-cbvs (p mask group root-base)
  "upload and bind active CBV banks (0..14) for Maxwell bind group GROUP onto D3D12 root slots ROOT-BASE + b"
  (declare (type present:present p) (type (unsigned-byte 64) mask) (type (unsigned-byte 32) group root-base))
  (let ((gfx *mx-gfx*))
    (dotimes (b (+mx-dx12-cb-banks+) 1)
      (when (logbitp b mask)
        (let* ((e (+ (* 18 group) b))
               (addr (gs constant-buffer e address))
               (sz (gs constant-buffer e size)))
          (declare (type (unsigned-byte 32) e sz) (type (unsigned-byte 64) addr))
          (if (and (mx-dx12-valid-va-p addr) (> sz 0))
              (let* ((csz (min sz (min #x10000 (wrap 32 (min #x10000 (- +mx-dx12-va-limit+ addr))))))
                     (asz (logand (+ csz 255) (lognot 255)))
                     (off (mx-dx12-reserve-upload p asz 256 0)))
                (declare (type (unsigned-byte 32) csz asz off))
                (when (= off #xFFFFFFFF)
                  (return-from mx-dx12-bind-stage-cbvs 0))
                (mx-dx12-guest-put off addr csz)
                (loop for k from (logand csz (lognot 3)) below asz by 4
                      do (present:present-put32 (wrap 32 (+ off k)) 0))
                (present:present-bind-cbv (+ root-base b) off))
              (let ((zoff (mx-dx12-zero-cbv p)))
                (declare (type (unsigned-byte 32) zoff))
                (when (= zoff #xFFFFFFFF)
                  (return-from mx-dx12-bind-stage-cbvs 0))
                (present:present-bind-cbv (+ root-base b) zoff))))))))

(defun mx-dx12-data (p)
  "upload and bind active VS (slots 0..14) and PS (slots 15..29) constant buffers -> 1 on ok, 0 on failure"
  (declare (type present:present p))
  (if (and (= (mx-dx12-bind-stage-cbvs p (aref *mx-dx12-mask* 0) 0 0) 1)
           (= (mx-dx12-bind-stage-cbvs p (aref *mx-dx12-mask* 1) 4 15) 1))
      1 0))

(defun mx-dx12-max-vertex (gfx)
  "upper bound on referenced vertex index (+ 1) from *MX-GFX* direct/indexed draw state"
  (declare (type gfx gfx))
  (if (/= (gs draw kind) (gfx-code draw-kind indexed))
      (the (unsigned-byte 32) (min #x100000 (+ (the (unsigned-byte 64) (gs draw first)) (max 1 (gs draw count)))))
      (let* ((iaddr (gs index address))
             (itype (gs index type))
             (elem (gpu-gfx-index-bytes itype))
             (base (wrap 64 (+ iaddr (* (the (unsigned-byte 64) (gs draw first)) elem))))
             (icnt (gs draw count))
             (mx 0))
        (declare (type (unsigned-byte 8) itype) (type (unsigned-byte 32) elem icnt mx)
                 (type (unsigned-byte 64) iaddr base))
        (when (or (not (mx-dx12-valid-va-p iaddr)) (= icnt 0))
          (return-from mx-dx12-max-vertex 1))
        (when (> icnt 65536)
          (return-from mx-dx12-max-vertex 65536))
        (dotimes (k icnt)
          (let* ((a (wrap 64 (+ base (* (the (unsigned-byte 64) k) elem))))
                 (idx (cond ((= itype (gfx-code index-type uint8)) (mx-gpu-read8 a))
                            ((= itype (gfx-code index-type uint16)) (mx-gpu-read16 a))
                            (t (mx-gpu-read32 a)))))
            (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) idx))
            (when (> idx mx) (setq mx idx))))
        (the (unsigned-byte 32) (min #x100000 (+ (the (unsigned-byte 64) (max 0 (gs draw vertex-offset))) mx 1))))))

(defun mx-dx12-prepare-inputs (gfx pg)
  "translate vertex attribute formats and stage vertex/index buffers into DX12 upload ring -> 1 or 0"
  (declare (type gfx gfx pg))
  (let ((vb-mask 0)
        (max-v (mx-dx12-max-vertex gfx)))
    (declare (type (unsigned-byte 32) vb-mask max-v))
    (dotimes (i 16)
      (when (/= (gs vertex-attribute i enable) 0)
        (let* ((code (gs vertex-attribute i format))
               (dxf (isa.dx12:dx12-format-of code :vertex))
               (xfm (isa.dx12:dx12-format-transform code :vertex))
               (slot (gs vertex-attribute i binding)))
          (declare (type (unsigned-byte 32) code dxf xfm slot))
          (when (or (= dxf 0) (/= xfm 0) (>= slot 16))
            (return-from mx-dx12-prepare-inputs 0))
          (setf (gfx-ref pg vertex-attribute i format) dxf
                vb-mask (logior vb-mask (ash 1 slot))))))
    (dotimes (b 16)
      (if (logbitp b vb-mask)
          (let* ((addr (gfx-ref gfx vertex-buffer b address))
                 (sz (gfx-ref gfx vertex-buffer b size))
                 (stride (gfx-ref gfx vertex-binding b stride))
                 (inst-p (= (gfx-ref gfx vertex-binding b input-rate) (gfx-code input-rate instance)))
                 (elem-cnt (if inst-p
                               (+ (gfx-ref gfx draw first-instance)
                                  (max 1 (ceiling (max 1 (gfx-ref gfx draw instances))
                                                  (max 1 (gfx-ref gfx vertex-binding b divisor)))))
                               max-v))
                 (need (max 16 (* (the (unsigned-byte 64) (max 16 stride)) elem-cnt)))
                 (bytes (min #x100000 (if (and (> sz 0) (<= sz #x100000)) sz need))))
            (declare (type (unsigned-byte 64) addr sz need) (type (unsigned-byte 32) stride elem-cnt bytes))
            (if (not (mx-dx12-valid-va-p addr))
                (return-from mx-dx12-prepare-inputs 0)
                (let ((off (mx-dx12-reserve-upload present:*present* bytes 16 0)))
                  (declare (type (unsigned-byte 32) off))
                  (when (= off #xFFFFFFFF)
                    (return-from mx-dx12-prepare-inputs 0))
                  (mx-dx12-guest-put off addr bytes)
                  (setf (gfx-ref pg vertex-buffer b address) (present:present-upload-gpu-va off)
                        (gfx-ref pg vertex-buffer b size) bytes))))
          (setf (gfx-ref pg vertex-buffer b address) 0
                (gfx-ref pg vertex-buffer b buffer) 0
                (gfx-ref pg vertex-buffer b offset) 0
                (gfx-ref pg vertex-buffer b size) 0)))
    (when (= (gs draw kind) (gfx-code draw-kind indexed))
      (let* ((itype (gs index type))
             (elem (gpu-gfx-index-bytes itype))
             (icnt (gs draw count))
             (first-idx (gs draw first))
             (iaddr (wrap 64 (+ (gs index address) (* (the (unsigned-byte 64) first-idx) elem))))
             (u8-p (= itype (gfx-code index-type uint8)))
             (bytes64 (* (the (unsigned-byte 64) icnt) (if u8-p 2 elem)))
             (bytes (if (> bytes64 #xFFFFFFFF) 0 bytes64))
             (off (if (or (not (mx-dx12-valid-va-p (gs index address))) (= icnt 0) (> bytes64 #xFFFFFFFF))
                      #xFFFFFFFF
                      (mx-dx12-reserve-upload present:*present* bytes 4 0))))
        (declare (type (unsigned-byte 8) itype)
                 (type (unsigned-byte 32) elem icnt first-idx bytes off)
                 (type (unsigned-byte 64) iaddr bytes64))
        (when (= off #xFFFFFFFF)
          (return-from mx-dx12-prepare-inputs 0))
        (if u8-p
            (progn
              (dotimes (k icnt)
                (present:present-put16 (wrap 32 (+ off (* 2 k)))
                                       (mx-gpu-read8 (wrap 64 (+ iaddr k)))))
              (setf (gfx-ref pg index type) (gfx-code index-type uint16)))
            (mx-dx12-guest-put off iaddr bytes))
        (setf (gfx-ref pg index address) (present:present-upload-gpu-va off)
              (gfx-ref pg index size) bytes
              (gfx-ref pg draw first) 0))))
  1)

(defun mx-dx12-prepare-targets (gfx pg)
  "allocate/transition active DX12 color and depth targets for PG -> 1 or refusal reason (> 1)"
  (declare (type gfx gfx pg))
  (let ((w (max 1 (gs pass width))) (h (max 1 (gs pass height))) (nrt (min 8 (gs color-target count))))
    (declare (type (unsigned-byte 32) w h nrt))
    (setf (gfx-ref pg color-target count) nrt (gfx-ref pg blend count) nrt)
    (dotimes (c 8)
      (setf (gfx-ref pg color-target c format) 0 (gfx-ref pg attachment c view) 0)
      (when (< c nrt)
        (let ((addr (gfx-ref gfx attachment c address)) (mxfmt (gfx-ref gfx color-target c format)))
          (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) mxfmt))
          (when (and (/= addr 0) (/= mxfmt 0))
            (multiple-value-bind (dxf xfm ok) (mx-dx12-target-dxf-info mxfmt nil)
              (declare (ignore xfm))
              (unless ok (return-from mx-dx12-prepare-targets 2))
              (let ((img (mx-dx12-use-target addr w h mxfmt nil (gfx-ref gfx attachment c layout)
                                             (gfx-ref gfx attachment c pitch) (gfx-ref gfx attachment c tile-mode) 1)))
                (declare (type (unsigned-byte 32) img))
                (when (= img 0) (return-from mx-dx12-prepare-targets 6))
                (when (= c 0) (setq *mx-dx12-last-image* img))
                (setf (gfx-ref pg color-target c format) dxf
                      (gfx-ref pg attachment c view) (present:present-target-view img))
                (unless (= (mx-dx12-texfmt-num-kind mxfmt) 0) (setf (gfx-ref pg blend c enable) 0))))))))
    (let ((da (gfx-ref gfx depth-attachment address)) (dfmt (gfx-ref gfx depth-target format)))
      (declare (type (unsigned-byte 64) da) (type (unsigned-byte 32) dfmt))
      (if (and (/= da 0) (/= dfmt 0)
               (or (/= (gfx-ref gfx depth test) 0) (/= (gfx-ref gfx depth write) 0) (/= (gfx-ref gfx stencil test) 0)))
          (multiple-value-bind (dxf xfm ok) (mx-dx12-target-dxf-info dfmt t)
            (declare (ignore xfm))
            (unless ok (return-from mx-dx12-prepare-targets 2))
            (let ((dimg (mx-dx12-use-target da w h dfmt t (gfx-ref gfx depth-attachment layout)
                                            (gfx-ref gfx depth-attachment pitch) (gfx-ref gfx depth-attachment tile-mode)
                                            (if (or (/= (gfx-ref gfx depth write) 0) (/= (gfx-ref gfx stencil test) 0)) 1 0))))
              (declare (type (unsigned-byte 32) dimg))
              (when (= dimg 0) (return-from mx-dx12-prepare-targets 3))
              (setf (gfx-ref pg depth-target format) dxf
                    (gfx-ref pg depth-target stencil-format) (if (/= (gfx-ref gfx depth-target stencil-format) 0) dxf 0)
                    (gfx-ref pg depth-attachment view) (present:present-target-view dimg))))
          (setf (gfx-ref pg depth-target format) 0 (gfx-ref pg depth-target stencil-format) 0
                (gfx-ref pg depth-attachment view) 0))))
  1)

(defun mx-dx12-draw (p ch)
  "execute a Maxwell 3D draw event through the DX12 presenter"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (unless (isa.sm53::mx-render-on-p ch) (return-from mx-dx12-draw nil))
  (present:present-frame p)
  (setq *mx-dx12-sync-gen* (+ *mx-dx12-sync-gen* 1))
  (mx-dx12-drain-retired-shaders p)
  (let* ((gfx *mx-gfx*)
         (attr-types (ldb (byte 32 0) (mx-dx12-attr-types gfx)))
         (rt-types (mx-dx12-rt-types gfx))
         (vs 0)
         (ps 0))
    (declare (type (unsigned-byte 32) attr-types rt-types) (type (unsigned-byte 64) vs ps))
    (flet ((resolve-stage (stage base-key slot)
             (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 32) base-key slot))
             (let ((prog (mx-dx12-program stage base-key 0)))
               (declare (type (unsigned-byte 64) prog))
               (when (= prog 0) (return-from resolve-stage 0))
               (let ((tk (mx-dx12-stage-tex-key ch stage (aref *mx-dx12-entry* slot))))
                 (declare (type (unsigned-byte 64) tk))
                 (if (= tk 0) prog (mx-dx12-program stage base-key tk))))))
      (setq vs (resolve-stage (gfx-code shade-stage vertex) attr-types 0))
      (when (= vs 0) (return-from mx-dx12-draw nil))
      (setq ps (resolve-stage (gfx-code shade-stage fragment) rt-types 1))
      (when (= ps 0) (return-from mx-dx12-draw nil)))
    (let ((pg *mx-dx12-gfx*))
      (present::present-copy-gfx pg gfx)
      (setf (gfx-ref pg program 0 identity) vs (gfx-ref pg program 1 identity) ps)
      (let ((t-rc (mx-dx12-prepare-targets gfx pg)))
        (declare (type (unsigned-byte 32) t-rc))
        (unless (= t-rc 1) (mx-dx12-unshaded t-rc) (return-from mx-dx12-draw nil)))
      (let ((u-rc (mx-dx12-units p ch)))
        (declare (type (unsigned-byte 32) u-rc))
        (unless (= u-rc 0) (mx-dx12-unshaded u-rc) (return-from mx-dx12-draw nil)))
      (gpu-gfx-normalize-viewports pg)
      (let ((pw (max 1 (gfx-ref gfx pass width))) (ph (max 1 (gfx-ref gfx pass height))))
        (declare (type (unsigned-byte 32) pw ph))
        (dotimes (i (max 1 (min (gfx-ref pg scissor count) 16)))
          (gpu-gfx-clamp-scissor pg pg i pw ph)))
      (when (= (mx-dx12-prepare-inputs gfx pg) 0)
        (mx-dx12-unshaded 4) (return-from mx-dx12-draw nil))
      (present:present-pass pg)
      (let ((pso (present:present-pipeline pg)))
        (declare (type (unsigned-byte 64) pso))
        (when (= pso 0) (mx-dx12-unshaded 3) (return-from mx-dx12-draw nil))
        (mx-dx12-track-pso p pso vs ps))
      (when (= (mx-dx12-data p) 0) (mx-dx12-unshaded 5) (return-from mx-dx12-draw nil))
      (when (/= (mxdu-unit-mask *mx-dx12-units*) 0)
        (present:host-dx12p-bind-textures (mxdu-unit-mask *mx-dx12-units*)
                                          (mxdu-unit-srvs *mx-dx12-units*) (mxdu-unit-smps *mx-dx12-units*)))
      (let* ((indexed (if (= (gfx-ref pg draw kind) (gfx-code draw-kind indexed)) 1 0))
             (cnt (gfx-ref pg draw count)) (first (gfx-ref pg draw first))
             (ok (present:present-draw pg cnt (max 1 (gfx-ref pg draw instances))
                                       first (gfx-ref pg draw first-instance)
                                       indexed cnt first (gfx-ref pg draw vertex-offset))))
        (declare (type (unsigned-byte 32) indexed cnt first ok))
        (if (= ok 0) (mx-dx12-unshaded 7) (setq *mx-dx12-drawn* (+ *mx-dx12-drawn* 1))))))
  nil)

(defun mx-dx12-draw-texture (p ch handle x0 y0 w h du dv sx0 sy0)
  "execute a 3D engine DRAW_TEXTURE on color target 0 via a DX12 textured quad over abstract *MX-GFX*"
  (declare (type present:present p) (type (unsigned-byte 32) ch handle)
           (type double-float x0 y0 w h du dv sx0 sy0))
  (when (or (= w 0.0d0) (= h 0.0d0))
    (return-from mx-dx12-draw-texture nil))
  (present:present-frame p)
  (let ((gfx *mx-gfx*)
        (cg present::*present-clear-gfx*)
        (c *mx-dx12-units*))
    (mx-derive-targets ch gfx)
    (mx-derive-viewports ch gfx)
    (mx-derive-tests ch gfx)
    (mx-derive-blend ch gfx)
    (let ((lower-left (/= (gfx-ref gfx coordinates origin-bottom) 0)))
      (when lower-left
        (setq y0 (- y0 h)
              sy0 (+ sy0 (* dv h))
              dv (- dv)))
      (let ((image (mx-dx12-texture-at p ch 0 handle)))
        (declare (type (unsigned-byte 32) image))
        (when (or (= image 0)
                  (/= (gfx-ref gfx texture 0 kind) (gfx-code texture-kind d2))
                  (/= (mx-dx12-texfmt-num-kind (gfx-ref gfx texture 0 format)) 0))
          (return-from mx-dx12-draw-texture nil))
        (let* ((code (gfx-ref gfx texture 0 format))
               (host-dxf (mx-dx12-host-tex-dxf code (mx-dx12-tex-comps code)
                                               (if (/= (gfx-ref gfx texture 0 srgb) 0) 1 0)))
               (srv-dxf (mx-dx12-tex-depth-dxf image host-dxf))
               (tex-w (max 1 (gfx-ref gfx texture 0 width)))
               (tex-h (max 1 (gfx-ref gfx texture 0 height)))
               (levels (gpu-tex-levels tex-w tex-h (gfx-ref gfx texture 0 depth)
                                       nil (gfx-ref gfx texture 0 levels)))
               (srv (mx-dx12-srv image srv-dxf 0 (mx-dx12-swizzle code 0) levels))
               (smp (mx-dx12-sampler p 0 0 0))
               (pw (max 1 (gfx-ref gfx pass width)))
               (ph (max 1 (gfx-ref gfx pass height)))
               (ca (gfx-ref gfx attachment 0 address))
               (cf (gfx-ref gfx color-target 0 format)))
          (declare (type (unsigned-byte 32) code host-dxf srv-dxf tex-w tex-h levels srv smp pw ph cf)
                   (type (unsigned-byte 64) ca))
          (multiple-value-bind (cdxf cxfm cok)
              (if (/= cf 0) (mx-dx12-target-dxf-info cf nil) (values 0 1 nil))
            (declare (ignore cxfm))
            (when (or (= srv 0) (= smp 0) (= (gfx-ref gfx color-target count) 0) (= ca 0) (not cok))
              (return-from mx-dx12-draw-texture nil))
            (let ((dst-img (mx-dx12-use-target ca pw ph cf nil (gfx-ref gfx attachment 0 layout)
                                               (gfx-ref gfx attachment 0 pitch) (gfx-ref gfx attachment 0 tile-mode) 1)))
              (declare (type (unsigned-byte 32) dst-img))
              (when (or (= dst-img 0) (= dst-img image))
                (return-from mx-dx12-draw-texture nil))
              (let* ((alpha-en (gfx-ref gfx alpha-test enable))
                     (alpha-cmp (logand (gfx-ref gfx alpha-test compare) 7))
                     (alpha-ref (if (= alpha-en 1) (gfx-ref gfx alpha-test reference) 0.0))
                     (vs (present:present-dx12-ensure-tex-vs p))
                     (ps (present:present-dx12-texture-ps p alpha-en alpha-cmp)))
                (declare (type (unsigned-byte 8) alpha-en alpha-cmp)
                         (type single-float alpha-ref)
                         (type (unsigned-byte 64) vs ps))
                (when (or (= vs 0) (= ps 0))
                  (return-from mx-dx12-draw-texture nil))
                (present:present-target-use image 1)
                (setq *mx-dx12-last-image* dst-img)
                (let* ((fpw (float pw 1d0)) (fph (float ph 1d0))
                       (su (/ 1.0d0 (float tex-w 1d0))) (sv (/ 1.0d0 (float tex-h 1d0)))
                       (nx0 (float (- (/ (* 2.0d0 x0) fpw) 1.0d0) 1.0))
                       (nx1 (float (- (/ (* 2.0d0 (+ x0 w)) fpw) 1.0d0) 1.0))
                       (ny0 (float (if lower-left (- (/ (* 2.0d0 y0) fph) 1.0d0) (- 1.0d0 (/ (* 2.0d0 y0) fph))) 1.0))
                       (ny1 (float (if lower-left (- (/ (* 2.0d0 (+ y0 h)) fph) 1.0d0) (- 1.0d0 (/ (* 2.0d0 (+ y0 h)) fph))) 1.0))
                       (cb-off (present:present-upload 256 256)))
                  (declare (type double-float fpw fph su sv) (type single-float nx0 nx1 ny0 ny1)
                           (type (unsigned-byte 32) cb-off))
                  (macrolet ((put-f (off v) `(present:present-put32 (wrap 32 (+ cb-off ,off)) (f32-bits ,v))))
                    (put-f 0 nx0) (put-f 4 ny0) (put-f 8 nx1) (put-f 12 ny1)
                    (put-f 16 (float (* sx0 su) 1.0)) (put-f 20 (float (* sy0 sv) 1.0))
                    (put-f 24 (float (* (+ sx0 (* du w)) su) 1.0)) (put-f 28 (float (* (+ sy0 (* dv h)) sv) 1.0))
                    (put-f 32 alpha-ref))
                  (dotimes (k 3) (present:present-put32 (wrap 32 (+ cb-off 36 (* 4 k))) 0))
                  (present:present-copy-gfx cg gfx)
                  (dotimes (i 8)
                    (setf (gfx-ref cg color-target i format) 0 (gfx-ref cg attachment i view) 0)
                    (when (> i 0)
                      (setf (gfx-ref cg blend i enable) 0 (gfx-ref cg blend i write-enable) 1
                            (gfx-ref cg blend i write-mask) 0)))
                  (dotimes (i 16) (setf (gfx-ref cg vertex-attribute i enable) 0))
                  (setf (gfx-ref cg color-target count) 1 (gfx-ref cg color-target 0 format) cdxf
                        (gfx-ref cg attachment 0 view) (present:present-target-view dst-img)
                        (gfx-ref cg blend count) 1 (gfx-ref cg depth-target format) 0
                        (gfx-ref cg depth-target stencil-format) 0 (gfx-ref cg depth-attachment view) 0
                        (gfx-ref cg program 0 identity) vs (gfx-ref cg program 1 identity) ps
                        (gfx-ref cg primitive topology) (gfx-code topology triangle-strip)
                        (gfx-ref cg raster polygon-mode-front) (gfx-code polygon-mode fill)
                        (gfx-ref cg raster cull-mode) (gfx-code cull-mode none)
                        (gfx-ref cg raster front-face) (gfx-code front-face counter-clockwise)
                        (gfx-ref cg raster depth-clip) 1 (gfx-ref cg depth-bias enable) 0
                        (gfx-ref cg depth test) 0 (gfx-ref cg depth write) 0 (gfx-ref cg stencil test) 0
                        (gfx-ref cg multisample samples) 1 (gfx-ref cg multisample alpha-to-coverage) 0
                        (gfx-ref cg multisample sample-mask) #xFFFFFFFF (gfx-ref cg vertex-binding count) 0
                        (gfx-ref cg viewport count) 1 (gfx-ref cg viewport 0 x) 0.0 (gfx-ref cg viewport 0 y) 0.0
                        (gfx-ref cg viewport 0 width) (float pw 1.0) (gfx-ref cg viewport 0 height) (float ph 1.0)
                        (gfx-ref cg viewport 0 min-depth) 0.0 (gfx-ref cg viewport 0 max-depth) 1.0
                        (gfx-ref cg scissor count) 1)
                  (unless (= (mx-dx12-texfmt-num-kind cf) 0) (setf (gfx-ref cg blend 0 enable) 0))
                  ;; UNVERIFIED on RTX 4090: negative scissor rx/ry clamping in draw-texture path.
                  (gpu-gfx-clamp-scissor cg gfx 0 pw ph)
                  (present:present-pass cg)
                  (let ((pso (present:present-pipeline cg)))
                    (declare (type (unsigned-byte 64) pso))
                    (when (/= pso 0)
                      (setf (aref (mxdu-unit-srvs c) 0) srv (aref (mxdu-unit-smps c) 0) smp)
                      (present:host-dx12p-bind-textures 1 (mxdu-unit-srvs c) (mxdu-unit-smps c))
                      (present:present-bind-cbv 0 cb-off)
                      (isa.dx12:dx12-emit-blend-factor (present:pr-arena p) (present:pr-cmd p)
                                                       (gfx-ref gfx blend-constant r) (gfx-ref gfx blend-constant g)
                                                       (gfx-ref gfx blend-constant b) (gfx-ref gfx blend-constant a))
                      (isa.dx12:dx12-emit-draw (present:pr-cmd p) (gfx-code topology triangle-strip) 0 4 1 0)
                      (setq *mx-dx12-drawn* (+ *mx-dx12-drawn* 1))))))))))))
  nil)
