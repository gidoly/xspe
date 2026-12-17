;;;; sm86spv.lisp - SM86 (Ampere, Switch 2) -> SPIR-V translator core over SPVXL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Instantiates the generic SPIR-V run-time translator (spvxl.lisp,
;;;; DEFINE-SPV-TRANSLATOR) for SM86 (src/isa/nvsass) using SM86's uniform-aware
;;;; guard (SM86-GUARD), combined modifier sets (*SM86-MODIFIER-SETS*), bindless
;;;; handle tracker (SM86-TRACK-HANDLE), and SPH v4 stage interface setup
;;;; (SM86SPV-SETUP-SPH4, SM86SPV-SETUP-DUAL-VS over SM86-SPH4-IFACE).
;;;;
;;;; Also exports DEFINE-SM86-SPV-TRANSLATOR so callers with Vulkan device caps
;;;; (FMA, float controls) can instantiate device-tuned translators sharing the
;;;; same verified instruction set and constant-bank/I/O bindings.
;;;;
;;;; Refused cleanly at translation time (spvxl reasons):
;;;;   * Unmapped memory loads (LDG/LDG.NOU, +SPVXL-WHY-MEMORY+)
;;;;   * Global stores (STG/STG.NOU), bindless constant buffers (cbuf-cx=1), unsupported modifiers (+SPVXL-WHY-PLAN+)
;;;;   * Unresolved bindless or uniform-register texture handles (+SPVXL-WHY-TEXTURE+)
;;;;   * Deferred groups (not in *SM86SPV-NAMES*, +SPVXL-WHY-UNLISTED+): FSWZADD,
;;;;     warp collectives, matrix/tensor (MOVM/LDSM/HMMA),
;;;;     surfaces/shared/local/atomics/ISBERD/ISBEWR/OUT/STUB_*.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*sm86spv-names* define-sm86-spv-translator
            sm86spv sm86spv-xl make-sm86spv-xl
            sm86spv-translate sm86spv-translate-parts
            sm86spv-code sm86spv-words sm86spv-count
            sm86spv-why sm86spv-fail-pc sm86spv-fail-op
            sm86spv-env sm86spv-relaxed sm86spv-modes-missing sm86spv-floats
            sm86spv-stage sm86spv-iface sm86spv-in-map sm86spv-in-scale
            sm86spv-out-word sm86spv-out-reg
            sm86spv-parts sm86spv-part-entry sm86spv-part-end sm86spv-part-last
            sm86spv-array-base sm86spv-bank-mask
            sm86spv-unit-base sm86spv-unit-count sm86spv-tex-used
            sm86spv-tex-word sm86spv-tex-bindless
            sm86spv-sh sm86spv-module sm86spv-corner-slots sm86spv-tex-corner-mask
            sm86spv-setup-sph4 sm86spv-setup-dual-vs))

  (defparameter *sm86spv-names*
    '(;; control flow and convergence / barriers
      isa.nvsass::exit isa.nvsass::bra isa.nvsass::kill
      isa.nvsass::nop isa.nvsass::depbar isa.nvsass::bssy isa.nvsass::bsync
      isa.nvsass::break isa.nvsass::errbar
      isa.nvsass::warpsync-rr isa.nvsass::warpsync-ir isa.nvsass::warpsync-cr isa.nvsass::warpsync-ur
      isa.nvsass::lepc
      ;; UNVERIFIED: derived from ScarletNX sm86.sail execute_BMOV_* (barrier clears into RZ / B0..B15).
      isa.nvsass::bmov-r isa.nvsass::bmov-bi isa.nvsass::bmov-bl
      ;; moves
      isa.nvsass::mov-rr isa.nvsass::mov-ir isa.nvsass::mov-cr isa.nvsass::mov-ur
      isa.nvsass::umov-ir isa.nvsass::umov-ur
      ;; integer and uniform arithmetic / logic
      isa.nvsass::iadd3-rr isa.nvsass::iadd3-ri isa.nvsass::iadd3-rc
      isa.nvsass::iadd3-ir isa.nvsass::iadd3-cr isa.nvsass::iadd3-ur isa.nvsass::iadd3-ru
      isa.nvsass::uiadd3-rr isa.nvsass::uiadd3-ri isa.nvsass::uiadd3-ir
      isa.nvsass::imad-rr isa.nvsass::imad-ri isa.nvsass::imad-rc
      isa.nvsass::imad-ir isa.nvsass::imad-cr isa.nvsass::imad-ur isa.nvsass::imad-ru
      isa.nvsass::uimad-rr isa.nvsass::uimad-ri isa.nvsass::uimad-ir
      isa.nvsass::imad-wide-rr isa.nvsass::imad-wide-rc isa.nvsass::imad-wide-ir
      isa.nvsass::imad-wide-cr isa.nvsass::imad-wide-ur isa.nvsass::imad-wide-ru
      isa.nvsass::uimad-wide-rr isa.nvsass::uimad-wide-ir
      isa.nvsass::imad-hi-rr isa.nvsass::imad-hi-ri isa.nvsass::imad-hi-rc
      isa.nvsass::imad-hi-ir isa.nvsass::imad-hi-cr isa.nvsass::imad-hi-ur isa.nvsass::imad-hi-ru
      isa.nvsass::imnmx-rr isa.nvsass::imnmx-ir isa.nvsass::imnmx-cr isa.nvsass::imnmx-ur
      isa.nvsass::uimnmx-rr isa.nvsass::uimnmx-ri isa.nvsass::uimnmx-ir
      isa.nvsass::sel-rr isa.nvsass::sel-ir isa.nvsass::sel-cr isa.nvsass::sel-ur
      isa.nvsass::usel-rr isa.nvsass::usel-ri isa.nvsass::usel-ir
      isa.nvsass::flo-rr isa.nvsass::flo-cr isa.nvsass::flo-ur
      isa.nvsass::uflo-rr isa.nvsass::uflo-ri
      isa.nvsass::popc-rr isa.nvsass::popc-cr isa.nvsass::popc-ur
      isa.nvsass::upopc-rr isa.nvsass::upopc-ri
      isa.nvsass::brev-rr isa.nvsass::brev-ir isa.nvsass::brev-cr isa.nvsass::brev-ur
      isa.nvsass::ubrev-rr isa.nvsass::ubrev-ri isa.nvsass::ubrev-ir
      isa.nvsass::iabs-rr isa.nvsass::iabs-ir isa.nvsass::iabs-cr isa.nvsass::iabs-ur
      isa.nvsass::sgxt-rr isa.nvsass::sgxt-ir isa.nvsass::sgxt-cr isa.nvsass::sgxt-ur
      isa.nvsass::usgxt-rr isa.nvsass::usgxt-ri isa.nvsass::usgxt-ir
      isa.nvsass::lea-rr isa.nvsass::lea-ri isa.nvsass::lea-rc
      isa.nvsass::lea-ir isa.nvsass::lea-cr isa.nvsass::lea-ur isa.nvsass::lea-ru
      isa.nvsass::ulea-rr isa.nvsass::ulea-ri isa.nvsass::ulea-ir
      isa.nvsass::lop3-rr isa.nvsass::lop3-ri isa.nvsass::lop3-rc
      isa.nvsass::lop3-ir isa.nvsass::lop3-cr isa.nvsass::lop3-ur isa.nvsass::lop3-ru
      isa.nvsass::ulop3-rr isa.nvsass::ulop3-ri isa.nvsass::ulop3-ir
      isa.nvsass::shf-rr isa.nvsass::shf-ri isa.nvsass::shf-rc
      isa.nvsass::shf-ir isa.nvsass::shf-cr isa.nvsass::shf-ur isa.nvsass::shf-ru
      isa.nvsass::ushf-rr isa.nvsass::ushf-ri isa.nvsass::ushf-ir
      isa.nvsass::prmt-rr isa.nvsass::prmt-ri isa.nvsass::prmt-rc
      isa.nvsass::prmt-ir isa.nvsass::prmt-cr isa.nvsass::prmt-ur isa.nvsass::prmt-ru
      isa.nvsass::uprmt-rr isa.nvsass::uprmt-ri isa.nvsass::uprmt-ir
      ;; predicates and system register transfers
      isa.nvsass::isetp-rr isa.nvsass::isetp-ir isa.nvsass::isetp-cr isa.nvsass::isetp-ur
      isa.nvsass::uisetp-rr isa.nvsass::uisetp-ir
      isa.nvsass::plop3 isa.nvsass::uplop3
      ;; UNVERIFIED: derived from ScarletNX sm86.sail execute_PSETP (predicate combine inferred).
      isa.nvsass::psetp
      isa.nvsass::p2r-ir isa.nvsass::up2ur-rr isa.nvsass::up2ur-ri isa.nvsass::up2ur-ir
      isa.nvsass::r2p-ir
      ;; UNVERIFIED: S2R/S2UR SRZ (#xFF) reads 0 per Ampere SASS; non-SRZ system registers refuse (+SPVXL-WHY-PLAN+).
      isa.nvsass::cs2r isa.nvsass::r2ur isa.nvsass::s2r isa.nvsass::s2ur
      ;; single-precision floating point
      isa.nvsass::fadd-rr isa.nvsass::fadd-ri isa.nvsass::fadd-rc
      isa.nvsass::fadd-ir isa.nvsass::fadd-cr isa.nvsass::fadd-ur isa.nvsass::fadd-ru
      isa.nvsass::fmul-rr isa.nvsass::fmul-ir isa.nvsass::fmul-cr isa.nvsass::fmul-ur
      isa.nvsass::ffma-rr isa.nvsass::ffma-ri isa.nvsass::ffma-rc
      isa.nvsass::ffma-ir isa.nvsass::ffma-cr isa.nvsass::ffma-ur isa.nvsass::ffma-ru
      isa.nvsass::fmnmx-rr isa.nvsass::fmnmx-ir isa.nvsass::fmnmx-cr isa.nvsass::fmnmx-ur
      isa.nvsass::fset-rr isa.nvsass::fset-ir isa.nvsass::fset-cr isa.nvsass::fset-ur
      isa.nvsass::fsetp-rr isa.nvsass::fsetp-ir isa.nvsass::fsetp-cr isa.nvsass::fsetp-ur
      isa.nvsass::fsel-rr isa.nvsass::fsel-ir isa.nvsass::fsel-cr isa.nvsass::fsel-ur
      isa.nvsass::mufu-rr isa.nvsass::mufu-cr isa.nvsass::mufu-ur
      isa.nvsass::f2f-rr isa.nvsass::f2f-ir isa.nvsass::f2f-cr isa.nvsass::f2f-ur
      isa.nvsass::f2i-rr isa.nvsass::f2i-cr isa.nvsass::f2i-ur
      isa.nvsass::i2f-rr isa.nvsass::i2f-cr isa.nvsass::i2f-ur
      isa.nvsass::i2fp-rr isa.nvsass::i2fp-cr isa.nvsass::i2fp-ur
      isa.nvsass::frnd-rr isa.nvsass::frnd-ir isa.nvsass::frnd-cr isa.nvsass::frnd-ur
      ;; packed FP16x2 (exact F32 widening), HADD2 / HADD2.F32, HFMA2.MMA, and F32 -> F16x2 packing
      isa.nvsass::hadd2-rr isa.nvsass::hadd2-rc isa.nvsass::hadd2-cr
      isa.nvsass::hadd2-ur isa.nvsass::hadd2-ru
      isa.nvsass::hmul2-rr isa.nvsass::hmul2-cr isa.nvsass::hmul2-ur
      isa.nvsass::hmnmx2-rr isa.nvsass::hmnmx2-cr isa.nvsass::hmnmx2-ur
      isa.nvsass::hsetp2-rr isa.nvsass::hsetp2-rc
      ;; UNVERIFIED: HFMA2 (non-MMA) lowered via exact F32 widening + TwoSum tie-break; untested on Switch 2.
      isa.nvsass::hfma2-rr isa.nvsass::hfma2-rc isa.nvsass::hfma2-cr
      isa.nvsass::hfma2-ur isa.nvsass::hfma2-ru
      ;; UNVERIFIED: HFMA2.MMA (RZ product + C) lowered via F32 widening; untested on retail Switch 2 hardware
      ;; (HFMA2.MMA-RR matches b-neg=0 with a-neg=0..1; symmetric b-neg=1 is deduplicated by guest-front).
      isa.nvsass::hfma2-mma-rr isa.nvsass::hfma2-mma-ri
      isa.nvsass::f2fp-rr isa.nvsass::f2fp-ri isa.nvsass::f2fp-rc
      isa.nvsass::f2fp-ir isa.nvsass::f2fp-cr isa.nvsass::f2fp-ur isa.nvsass::f2fp-ru
      ;; UNVERIFIED: F2IP packed 2x float->int8 conversion; untested on retail Switch 2 hardware.
      isa.nvsass::f2ip
      ;; double-precision floating point (binary64, Float64 capability)
      isa.nvsass::dadd-rr isa.nvsass::dadd-rc isa.nvsass::dadd-ir
      isa.nvsass::dadd-cr isa.nvsass::dadd-ur isa.nvsass::dadd-ru
      isa.nvsass::dmul-rr isa.nvsass::dmul-cr isa.nvsass::dmul-ur
      isa.nvsass::dfma-rr isa.nvsass::dfma-rc isa.nvsass::dfma-cr
      isa.nvsass::dfma-ur isa.nvsass::dfma-ru
      isa.nvsass::f2f64-rr isa.nvsass::f2f64-cr isa.nvsass::f2f64-ur
      ;; UNVERIFIED: F2I.U64.F32 & I2F.F32.U64 decomposed into 32-bit limbs/MSB; untested on Switch 2 hardware.
      isa.nvsass::f2i64-rr isa.nvsass::f2i64-ir isa.nvsass::f2i64-cr isa.nvsass::f2i64-ur
      isa.nvsass::i2f64-rr
      ;; constant buffers and stage I/O
      isa.nvsass::ldc isa.nvsass::uldc isa.nvsass::uldc-idx
      isa.nvsass::ald isa.nvsass::ast isa.nvsass::ipa isa.nvsass::ipa-u
      ;; barriers and memory (memory loads/stores raise +spvxl-why-memory+ at run time)
      isa.nvsass::bar isa.nvsass::membar
      isa.nvsass::ldg isa.nvsass::ldg-nou isa.nvsass::stg isa.nvsass::stg-nou
      ;; textures (bound, bindless via sm86-track-handle, uniform queries and uniform handles)
      isa.nvsass::txq isa.nvsass::txq-b isa.nvsass::txq-u isa.nvsass::tmml
      isa.nvsass::tex isa.nvsass::tex-b isa.nvsass::tex-u
      isa.nvsass::tld isa.nvsass::tld-u isa.nvsass::tld4 isa.nvsass::tld4-b isa.nvsass::tld4-u
      isa.nvsass::txd isa.nvsass::txd-u)
    "SM86 instructions lowered onto SPIR-V by DEFINE-SM86-SPV-TRANSLATOR."))

(defmacro define-sm86-spv-translator
    (name &key (hosts '(:spv-float-flush-any :spv-float-any))
               (device-modes '(:nan-preserve :denorm-preserve :denorm-flush))
               (uniform-range 16384))
  "Define an SM86 -> SPIR-V run-time translator NAME using SM86's guard, modifier combine sets,
   18-bank storage constant buffers, AIN/AOUT stage interface, and bindless handle tracker."
  `(define-spv-translator ,name :isa isa.nvsass::sm86
     :combine isa.nvsass:*sm86-modifier-sets*
     :hosts ,hosts
     :device-modes ,device-modes
     :decode isa.nvsass:sm86-decode
     :guard isa.nvsass:sm86-guard
     :io (:in isa.nvsass::ain :out isa.nvsass::aout)
     :track-handle isa.nvsass:sm86-track-handle
     :arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
     :uniform-range ,uniform-range
     :names #.*sm86spv-names*))

;; Try flush-to-zero before preserve (step 9 G9): .FTZ shaders get native DenormFlushToZero,
;; non-FTZ shaders fall back cleanly to DenormPreserve; mle selects exact NaN hosts.
(define-sm86-spv-translator sm86spv
  :hosts #.(if (eq (build-value :mode :hle) :mle)
               '(:spv-float-flush :spv-float)
               '(:spv-float-flush-any :spv-float-any)))

(defun sm86spv-setup-sph4 (x sph4 stage &optional (parts 1))
  "Configure SM86SPV-XL X for STAGE (shade-stage vertex or fragment) from 32-word SPH v4 SPH4.
   Returns 1 on success, or 0 with SM86SPV-WHY set to +SPVXL-WHY-INTERFACE+ when refused."
  (declare (type sm86spv-xl x)
           (type (simple-array (unsigned-byte 32) (32)) sph4)
           (type (unsigned-byte 8) stage)
           (type (unsigned-byte 8) parts))
  (let ((ok (isa.nvsass:sm86-sph4-iface sph4 stage (sm86spv-iface x)
                                      (sm86spv-in-map x) (sm86spv-in-scale x)
                                      (sm86spv-out-word x) (sm86spv-out-reg x))))
    (declare (type (unsigned-byte 8) ok))
    (if (= ok 0)
        (progn (setf (sm86spv-why x) +spvxl-why-interface+) 0)
        (progn (setf (sm86spv-stage x) stage (sm86spv-parts x) parts) 1))))

(declaim (type (simple-array (unsigned-byte 32) (32)) *sm86spv-dual-sph*))
(defvar *sm86spv-dual-sph* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))

(defun sm86spv-setup-dual-vs (x sph-a entry-a end-a sph-b entry-b end-b)
  "Configure SM86SPV-XL X for a dual vertex shader (VertexA + VertexB) using SPH4 headers SPH-A and SPH-B."
  (declare (type sm86spv-xl x)
           (type (simple-array (unsigned-byte 32) (32)) sph-a sph-b)
           (type (unsigned-byte 32) entry-a end-a entry-b end-b))
  (let ((merged *sm86spv-dual-sph*))
    (dotimes (i 32) (setf (aref merged i) 0))
    (isa.nvsass:sm86-sph4-dual sph-a sph-b merged)
    (setf (aref (sm86spv-part-entry x) 0) entry-a
          (aref (sm86spv-part-end x) 0) end-a
          (aref (sm86spv-part-entry x) 1) entry-b
          (aref (sm86spv-part-end x) 1) end-b)
    (sm86spv-setup-sph4 x merged (gfx-code shade-stage vertex) 2)))

(defun sm86spv-module (x)
  "Return the underlying SPIR-V module of SM86SPV-XL X."
  (declare (type sm86spv-xl x))
  (isa.spirv::sps-m (sm86spv-sh x)))
