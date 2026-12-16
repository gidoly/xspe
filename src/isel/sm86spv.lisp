;;;; sm86spv.lisp - SM86 (Ampere, Switch 2) -> SPIR-V translator core over SPVXL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Instantiates the generic SPIR-V run-time translator (spvxl.lisp,
;;;; DEFINE-SPV-TRANSLATOR) for SM86 (src/isa/sm86) using SM86's uniform-aware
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
;;;;     TMML/surfaces/shared/local/atomics/ISBERD/ISBEWR/OUT/STUB_*.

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
      isa.sm86::exit isa.sm86::bra isa.sm86::kill
      isa.sm86::nop isa.sm86::depbar isa.sm86::bssy isa.sm86::bsync
      isa.sm86::break isa.sm86::errbar
      isa.sm86::warpsync-rr isa.sm86::warpsync-ir isa.sm86::warpsync-cr isa.sm86::warpsync-ur
      isa.sm86::lepc
      ;; UNVERIFIED: derived from ScarletNX sm86.sail execute_BMOV_* (barrier clears into RZ / B0..B15).
      isa.sm86::bmov-r isa.sm86::bmov-bi isa.sm86::bmov-bl
      ;; moves
      isa.sm86::mov-rr isa.sm86::mov-ir isa.sm86::mov-cr isa.sm86::mov-ur
      isa.sm86::umov-ir isa.sm86::umov-ur
      ;; integer and uniform arithmetic / logic
      isa.sm86::iadd3-rr isa.sm86::iadd3-ri isa.sm86::iadd3-rc
      isa.sm86::iadd3-ir isa.sm86::iadd3-cr isa.sm86::iadd3-ur isa.sm86::iadd3-ru
      isa.sm86::uiadd3-rr isa.sm86::uiadd3-ri isa.sm86::uiadd3-ir
      isa.sm86::imad-rr isa.sm86::imad-ri isa.sm86::imad-rc
      isa.sm86::imad-ir isa.sm86::imad-cr isa.sm86::imad-ur isa.sm86::imad-ru
      isa.sm86::uimad-rr isa.sm86::uimad-ri isa.sm86::uimad-ir
      isa.sm86::imad-wide-rr isa.sm86::imad-wide-rc isa.sm86::imad-wide-ir
      isa.sm86::imad-wide-cr isa.sm86::imad-wide-ur isa.sm86::imad-wide-ru
      isa.sm86::uimad-wide-rr isa.sm86::uimad-wide-ir
      isa.sm86::imad-hi-rr isa.sm86::imad-hi-ri isa.sm86::imad-hi-rc
      isa.sm86::imad-hi-ir isa.sm86::imad-hi-cr isa.sm86::imad-hi-ur isa.sm86::imad-hi-ru
      isa.sm86::imnmx-rr isa.sm86::imnmx-ir isa.sm86::imnmx-cr isa.sm86::imnmx-ur
      isa.sm86::uimnmx-rr isa.sm86::uimnmx-ri isa.sm86::uimnmx-ir
      isa.sm86::sel-rr isa.sm86::sel-ir isa.sm86::sel-cr isa.sm86::sel-ur
      isa.sm86::usel-rr isa.sm86::usel-ri isa.sm86::usel-ir
      isa.sm86::flo-rr isa.sm86::flo-cr isa.sm86::flo-ur
      isa.sm86::uflo-rr isa.sm86::uflo-ri
      isa.sm86::popc-rr isa.sm86::popc-cr isa.sm86::popc-ur
      isa.sm86::upopc-rr isa.sm86::upopc-ri
      isa.sm86::brev-rr isa.sm86::brev-ir isa.sm86::brev-cr isa.sm86::brev-ur
      isa.sm86::ubrev-rr isa.sm86::ubrev-ri isa.sm86::ubrev-ir
      isa.sm86::iabs-rr isa.sm86::iabs-ir isa.sm86::iabs-cr isa.sm86::iabs-ur
      isa.sm86::sgxt-rr isa.sm86::sgxt-ir isa.sm86::sgxt-cr isa.sm86::sgxt-ur
      isa.sm86::usgxt-rr isa.sm86::usgxt-ri isa.sm86::usgxt-ir
      isa.sm86::lea-rr isa.sm86::lea-ri isa.sm86::lea-rc
      isa.sm86::lea-ir isa.sm86::lea-cr isa.sm86::lea-ur isa.sm86::lea-ru
      isa.sm86::ulea-rr isa.sm86::ulea-ri isa.sm86::ulea-ir
      isa.sm86::lop3-rr isa.sm86::lop3-ri isa.sm86::lop3-rc
      isa.sm86::lop3-ir isa.sm86::lop3-cr isa.sm86::lop3-ur isa.sm86::lop3-ru
      isa.sm86::ulop3-rr isa.sm86::ulop3-ri isa.sm86::ulop3-ir
      isa.sm86::shf-rr isa.sm86::shf-ri isa.sm86::shf-rc
      isa.sm86::shf-ir isa.sm86::shf-cr isa.sm86::shf-ur isa.sm86::shf-ru
      isa.sm86::ushf-rr isa.sm86::ushf-ri isa.sm86::ushf-ir
      isa.sm86::prmt-rr isa.sm86::prmt-ri isa.sm86::prmt-rc
      isa.sm86::prmt-ir isa.sm86::prmt-cr isa.sm86::prmt-ur isa.sm86::prmt-ru
      isa.sm86::uprmt-rr isa.sm86::uprmt-ri isa.sm86::uprmt-ir
      ;; predicates and system register transfers
      isa.sm86::isetp-rr isa.sm86::isetp-ir isa.sm86::isetp-cr isa.sm86::isetp-ur
      isa.sm86::uisetp-rr isa.sm86::uisetp-ir
      isa.sm86::plop3 isa.sm86::uplop3
      ;; UNVERIFIED: derived from ScarletNX sm86.sail execute_PSETP (predicate combine inferred).
      isa.sm86::psetp
      isa.sm86::p2r-ir isa.sm86::up2ur-rr isa.sm86::up2ur-ri isa.sm86::up2ur-ir
      isa.sm86::r2p-ir
      ;; UNVERIFIED: S2R/S2UR SRZ (#xFF) reads 0 per Ampere SASS; non-SRZ system registers refuse (+SPVXL-WHY-PLAN+).
      isa.sm86::cs2r isa.sm86::r2ur isa.sm86::s2r isa.sm86::s2ur
      ;; single-precision floating point
      isa.sm86::fadd-rr isa.sm86::fadd-ri isa.sm86::fadd-rc
      isa.sm86::fadd-ir isa.sm86::fadd-cr isa.sm86::fadd-ur isa.sm86::fadd-ru
      isa.sm86::fmul-rr isa.sm86::fmul-ir isa.sm86::fmul-cr isa.sm86::fmul-ur
      isa.sm86::ffma-rr isa.sm86::ffma-ri isa.sm86::ffma-rc
      isa.sm86::ffma-ir isa.sm86::ffma-cr isa.sm86::ffma-ur isa.sm86::ffma-ru
      isa.sm86::fmnmx-rr isa.sm86::fmnmx-ir isa.sm86::fmnmx-cr isa.sm86::fmnmx-ur
      isa.sm86::fset-rr isa.sm86::fset-ir isa.sm86::fset-cr isa.sm86::fset-ur
      isa.sm86::fsetp-rr isa.sm86::fsetp-ir isa.sm86::fsetp-cr isa.sm86::fsetp-ur
      isa.sm86::fsel-rr isa.sm86::fsel-ir isa.sm86::fsel-cr isa.sm86::fsel-ur
      isa.sm86::mufu-rr isa.sm86::mufu-cr isa.sm86::mufu-ur
      isa.sm86::f2f-rr isa.sm86::f2f-ir isa.sm86::f2f-cr isa.sm86::f2f-ur
      isa.sm86::f2i-rr isa.sm86::f2i-cr isa.sm86::f2i-ur
      isa.sm86::i2f-rr isa.sm86::i2f-cr isa.sm86::i2f-ur
      isa.sm86::i2fp-rr isa.sm86::i2fp-cr isa.sm86::i2fp-ur
      isa.sm86::frnd-rr isa.sm86::frnd-ir isa.sm86::frnd-cr isa.sm86::frnd-ur
      ;; packed FP16x2 (exact F32 widening), HADD2 / HADD2.F32, HFMA2.MMA, and F32 -> F16x2 packing
      isa.sm86::hadd2-rr isa.sm86::hadd2-rc isa.sm86::hadd2-cr
      isa.sm86::hadd2-ur isa.sm86::hadd2-ru
      isa.sm86::hmul2-rr isa.sm86::hmul2-cr isa.sm86::hmul2-ur
      isa.sm86::hmnmx2-rr isa.sm86::hmnmx2-cr isa.sm86::hmnmx2-ur
      isa.sm86::hsetp2-rr isa.sm86::hsetp2-rc
      ;; UNVERIFIED: HFMA2 (non-MMA) lowered via exact F32 widening + TwoSum tie-break; untested on Switch 2.
      isa.sm86::hfma2-rr isa.sm86::hfma2-rc isa.sm86::hfma2-cr
      isa.sm86::hfma2-ur isa.sm86::hfma2-ru
      ;; UNVERIFIED: HFMA2.MMA (RZ product + C) lowered via F32 widening; untested on retail Switch 2 hardware
      ;; (HFMA2.MMA-RR matches b-neg=0 with a-neg=0..1; symmetric b-neg=1 is deduplicated by guest-front).
      isa.sm86::hfma2-mma-rr isa.sm86::hfma2-mma-ri
      isa.sm86::f2fp-rr isa.sm86::f2fp-ri isa.sm86::f2fp-rc
      isa.sm86::f2fp-ir isa.sm86::f2fp-cr isa.sm86::f2fp-ur isa.sm86::f2fp-ru
      ;; UNVERIFIED: F2IP packed 2x float->int8 conversion; untested on retail Switch 2 hardware.
      isa.sm86::f2ip
      ;; double-precision floating point (binary64, Float64 capability)
      isa.sm86::dadd-rr isa.sm86::dadd-rc isa.sm86::dadd-ir
      isa.sm86::dadd-cr isa.sm86::dadd-ur isa.sm86::dadd-ru
      isa.sm86::dmul-rr isa.sm86::dmul-cr isa.sm86::dmul-ur
      isa.sm86::dfma-rr isa.sm86::dfma-rc isa.sm86::dfma-cr
      isa.sm86::dfma-ur isa.sm86::dfma-ru
      isa.sm86::f2f64-rr isa.sm86::f2f64-cr isa.sm86::f2f64-ur
      ;; UNVERIFIED: F2I.U64.F32 & I2F.F32.U64 decomposed into 32-bit limbs/MSB; untested on Switch 2 hardware.
      isa.sm86::f2i64-rr isa.sm86::f2i64-ir isa.sm86::f2i64-cr isa.sm86::f2i64-ur
      isa.sm86::i2f64-rr
      ;; constant buffers and stage I/O
      isa.sm86::ldc isa.sm86::uldc isa.sm86::uldc-idx
      isa.sm86::ald isa.sm86::ast isa.sm86::ipa isa.sm86::ipa-u
      ;; barriers and memory (memory loads/stores raise +spvxl-why-memory+ at run time)
      isa.sm86::bar isa.sm86::membar
      isa.sm86::ldg isa.sm86::ldg-nou isa.sm86::stg isa.sm86::stg-nou
      ;; textures (bound, bindless via sm86-track-handle, uniform queries and uniform handles)
      isa.sm86::txq isa.sm86::txq-b isa.sm86::txq-u
      isa.sm86::tex isa.sm86::tex-b isa.sm86::tex-u
      isa.sm86::tld isa.sm86::tld-u isa.sm86::tld4 isa.sm86::tld4-b isa.sm86::tld4-u
      isa.sm86::txd isa.sm86::txd-u)
    "SM86 instructions lowered onto SPIR-V by DEFINE-SM86-SPV-TRANSLATOR."))

(defmacro define-sm86-spv-translator
    (name &key (hosts '(:spv-float-flush-any :spv-float-any))
               (device-modes '(:nan-preserve :denorm-preserve :denorm-flush))
               (uniform-range 16384))
  "Define an SM86 -> SPIR-V run-time translator NAME using SM86's guard, modifier combine sets,
   18-bank storage constant buffers, AIN/AOUT stage interface, and bindless handle tracker."
  `(define-spv-translator ,name :isa isa.sm86::sm86
     :combine isa.sm86:*sm86-modifier-sets*
     :hosts ,hosts
     :device-modes ,device-modes
     :decode isa.sm86:sm86-decode
     :guard isa.sm86:sm86-guard
     :io (:in isa.sm86::ain :out isa.sm86::aout)
     :track-handle isa.sm86:sm86-track-handle
     :arrays ((isa.sm86::*sm86-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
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
  (let ((ok (isa.sm86:sm86-sph4-iface sph4 stage (sm86spv-iface x)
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
    (isa.sm86:sm86-sph4-dual sph-a sph-b merged)
    (setf (aref (sm86spv-part-entry x) 0) entry-a
          (aref (sm86spv-part-end x) 0) end-a
          (aref (sm86spv-part-entry x) 1) entry-b
          (aref (sm86spv-part-end x) 1) end-b)
    (sm86spv-setup-sph4 x merged (gfx-code shade-stage vertex) 2)))

(defun sm86spv-module (x)
  "Return the underlying SPIR-V module of SM86SPV-XL X."
  (declare (type sm86spv-xl x))
  (isa.spirv::sps-m (sm86spv-sh x)))
