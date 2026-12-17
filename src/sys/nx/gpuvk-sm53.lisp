;;;; gpuvk-sm53.lisp - SM53 SPIR-V translator (MXSPV) and bindless handle tracker for Switch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded before gpuvk.lisp when isa.sm53 is present.

(in-package :isa.sm53)

;;; ---- the programs (step 9f) ----------------------------------------------------------------------------------
;;; The translator of the build (src/isel/spvxl.lisp) on SM53: the attribute spaces as the stage's interface
;;; (MX-SPH-IFACE fills it from the header), the constant banks through the draw's data block (set 1 binding 2:
;;; entry 18 g + b of its table the bank b of bind group g, at words 2 e and 2 e + 1 its first word and its
;;; size in words; a word past the size reads 0, a bank past 17 reads 0). LDC from a register reads a bank at an
;;; index read at run time (the array's tile, gpuxl.lisp): its module reads all 18 banks. The instructions are
;;; those step 9's tests cover (straight-line integer and float code, the attribute words); a program with
;;; another is refused with the translator's reason (a branch: flow, step 9d). The float policy is the build's mode's (step 9's Q4): mle's exact, hle's
;;; any NaN. Float control execution modes are gated on the build device's float32 properties so a shader
;;; never declares DenormFlushToZero or DenormPreserve where the device lacks it. Where the build's device has VK_KHR_shader_fma and shaderFmaFloat32, the hosts are the fused ones: FFMA
;;; is OpFmaKHR, one rounding as the guest's ([SPVFMA]). Without it, mle has no plan for FFMA, and hle takes it as the
;;; rounded product, then the rounded sum (spv.lisp, FLOAT-RELAX).

(defmacro mx-sm53-define-handle-tracker ()
  "the translator's bindless handle tracker (:track-handle below), made from the SM53 description by
   src/isel/handles.lisp: where a texture instruction's handle register got its value (an immediate, a
   constant bank word, or two combined), walked back through the program. Ounce's build has its own
   (src/isa/nvsass)"
  (unless (find-package :sm86vk)
    `(isel:define-handle-tracker mx-sm53-track-handle :isa sm53 :decode sm53-decode :guard sm53-guard
                                 :skip sm53-sched-p :arrays ((*sm53-cb* ,+cb-words+)))))

(mx-sm53-define-handle-tracker)

(defmacro mx-define-spv ()
  (when (find-package :sm86vk)
    (return-from mx-define-spv nil))
  `(isel:define-spv-translator mxspv :isa isa.sm53::sm53 :combine isa.sm53::*sm53-modifier-sets*
     :hosts ,(let ((fma (and (isa.vk:vk-extension "VK_KHR_shader_fma") (isa.vk:vk-feature isa.vk::shader-fma-float32)))
                   (mle (eq (build-value :mode :hle) :mle)))
               (cond ((and fma mle) '(:spv-float-flush-fma :spv-float-fma))
                     (fma '(:spv-float-flush-any-fma :spv-float-any-fma))
                     (mle '(:spv-float-flush :spv-float))
                     (t '(:spv-float-flush-any :spv-float-any))))
     :device-modes ,(append (and (isa.vk:vk-limit isa.vk::shader-signed-zero-inf-nan-preserve-float32) '(:nan-preserve))
                            (and (isa.vk:vk-limit isa.vk::shader-denorm-preserve-float32) '(:denorm-preserve))
                            (and (isa.vk:vk-limit isa.vk::shader-denorm-flush-to-zero-float32) '(:denorm-flush))
                            (and (isa.vk:vk-extension "VK_KHR_shader_fma") (isa.vk:vk-feature isa.vk::shader-fma-float32)
                                 '(:fma)))
     :decode isa.sm53::sm53-decode :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
     :io (:in isa.sm53::ain :out isa.sm53::aout :handles isa.sm53::th)
     :track-handle isa.sm53::mx-sm53-track-handle
     :arrays ((isa.sm53::*sm53-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
     :names (isa.sm53::exit
             isa.sm53::mov-r isa.sm53::mov-c isa.sm53::mov-i isa.sm53::mov32i
             isa.sm53::iadd-r isa.sm53::iadd-c isa.sm53::iadd-i isa.sm53::iadd32i isa.sm53::iadd3-r
             isa.sm53::lop-r isa.sm53::lop-c isa.sm53::lop32i
             isa.sm53::sel-r isa.sm53::sel-c
             isa.sm53::isetp-r isa.sm53::isetp-c isa.sm53::isetp-i isa.sm53::iset-r isa.sm53::imnmx-r
             isa.sm53::shl-i isa.sm53::shr-i isa.sm53::shl-r
             isa.sm53::iscadd-r isa.sm53::iscadd32i isa.sm53::popc-r
             isa.sm53::imul-r isa.sm53::imad-r isa.sm53::xmad-r isa.sm53::lea-lr isa.sm53::shf-lr
             isa.sm53::icmp-r isa.sm53::i2i-r
             isa.sm53::pset isa.sm53::psetp
             isa.sm53::bra
             isa.sm53::fadd-r isa.sm53::fadd-c isa.sm53::fmul-r isa.sm53::ffma-r isa.sm53::fmnmx-r
             isa.sm53::fsetp-r isa.sm53::fset-r isa.sm53::fcmp-r isa.sm53::rro-r isa.sm53::fchk-r isa.sm53::mufu
             isa.sm53::ald isa.sm53::ast isa.sm53::ipa
             isa.sm53::texs isa.sm53::tlds isa.sm53::tld4s isa.sm53::tex isa.sm53::tld
             isa.sm53::tex-b isa.sm53::tld-b isa.sm53::txq-b
             ;; FMUL and FSETP with a constant: refusals of step 9f's corpus that need no new feature (F2I and
             ;; ISCADD with a constant have no plan yet: no gain)
             isa.sm53::fmul-c isa.sm53::fsetp-c
             ;; the described instructions that a Switch game's 8248 programs use, and NOP and DEPBAR: with an
             ;; instruction outside this list, a program is refused at its first use (reason 2), so the corpus
             ;; test names the first instruction that has no plan, not the first that is not listed
             isa.sm53::ffma-cr isa.sm53::ffma-rc isa.sm53::ffma-i isa.sm53::fmul-i isa.sm53::fmul32i
             isa.sm53::fadd-i isa.sm53::fadd32i isa.sm53::fmnmx-c isa.sm53::fmnmx-i isa.sm53::fsetp-i
             isa.sm53::fset-i isa.sm53::fset-c isa.sm53::fcmp-cr isa.sm53::csetp
             isa.sm53::f2f-r isa.sm53::f2f-c isa.sm53::f2i-r isa.sm53::f2i-c isa.sm53::i2f-r isa.sm53::i2f-c
             isa.sm53::i2i-c isa.sm53::dmul-r isa.sm53::dfma-r isa.sm53::dadd-r
             isa.sm53::sel-i isa.sm53::lop-i isa.sm53::lop3-r isa.sm53::lop3-i isa.sm53::lop3-c
             isa.sm53::xmad-i isa.sm53::xmad-cr isa.sm53::xmad-rc isa.sm53::iscadd-i isa.sm53::iscadd-c
             isa.sm53::iadd3-i isa.sm53::imnmx-i isa.sm53::icmp-i isa.sm53::icmp-cr isa.sm53::lea-li isa.sm53::shf-rr
             isa.sm53::shr-r isa.sm53::shr-c isa.sm53::iset-i isa.sm53::iset-c
             isa.sm53::bfi-i isa.sm53::bfi-r isa.sm53::bfi-rc isa.sm53::bfi-cr
             isa.sm53::bfe-i isa.sm53::bfe-r isa.sm53::bfe-c
             isa.sm53::prmt-r isa.sm53::prmt-rc isa.sm53::prmt-cr isa.sm53::prmt-i
             isa.sm53::r2p-i isa.sm53::r2p-r isa.sm53::r2p-c
             isa.sm53::p2r-i isa.sm53::p2r-r isa.sm53::p2r-c isa.sm53::s2r
             isa.sm53::ldc isa.sm53::ldg isa.sm53::stg isa.sm53::ldl isa.sm53::stl
             isa.sm53::ssy isa.sm53::sync isa.sm53::pbk isa.sm53::brk isa.sm53::brx isa.sm53::kil
             isa.sm53::cal isa.sm53::jcal isa.sm53::pret isa.sm53::ret isa.sm53::pcnt isa.sm53::pexit isa.sm53::cont
             isa.sm53::bpt
             isa.sm53::shl-c isa.sm53::imul-c isa.sm53::imul-i isa.sm53::imul32i
             isa.sm53::imad-rc isa.sm53::imad-cr isa.sm53::imad-i isa.sm53::imad32i
             isa.sm53::iadd3-c isa.sm53::imnmx-c
             isa.sm53::popc-c isa.sm53::popc-i isa.sm53::flo-r isa.sm53::flo-c isa.sm53::flo-i
             isa.sm53::lea-lc isa.sm53::lea-hr isa.sm53::lea-hc isa.sm53::shf-li isa.sm53::shf-ri
             isa.sm53::icmp-rc isa.sm53::i2i-i isa.sm53::cset
             isa.sm53::ffma32i isa.sm53::f2f-i isa.sm53::f2i-i isa.sm53::i2f-i
             isa.sm53::dadd-c isa.sm53::dadd-i isa.sm53::dmul-c isa.sm53::dmul-i
             isa.sm53::dfma-rc isa.sm53::dfma-cr isa.sm53::dfma-i
             isa.sm53::dmnmx-r isa.sm53::dmnmx-c isa.sm53::dmnmx-i
             isa.sm53::dset-r isa.sm53::dset-c isa.sm53::dset-i
             isa.sm53::dsetp-r isa.sm53::dsetp-c isa.sm53::dsetp-i
             isa.sm53::rro-c isa.sm53::rro-i isa.sm53::fcmp-rc isa.sm53::fcmp-i isa.sm53::fchk-c isa.sm53::fchk-i
             isa.sm53::isberd isa.sm53::txq isa.sm53::tld4 isa.sm53::tld4-b
             isa.sm53::al2p isa.sm53::cs2r
             isa.sm53::nop isa.sm53::depbar isa.sm53::bar isa.sm53::membar
             isa.sm53::cctl isa.sm53::cctll isa.sm53::ide)))
;; in ISEL's package, as the translator's own functions are: DEFSTRUCT interns its constructor and accessors in
;; the package of its expansion
(in-package :isel)
(isa.sm53::mx-define-spv)
(in-package :isa.sm53)

(defmacro mx-define-sm53-xl ()
  (unless (find-package :sm86vk)
    `(progn
       (declaim (type isel::mxspv-xl *mx-xl*))
       (defvar *mx-xl* (isel::make-mxspv-xl)))))
(mx-define-sm53-xl)
