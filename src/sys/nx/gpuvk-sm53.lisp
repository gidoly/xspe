;;;; gpuvk-sm53.lisp - SM53 SPIR-V translator (MXSPV) and bindless handle tracker for Switch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded before gpuvk.lisp when isa.nvsass sm53 is present.

(in-package :isa.nvsass)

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
  `(isel:define-spv-translator mxspv :isa isa.nvsass::sm53 :combine isa.nvsass::*sm53-modifier-sets*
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
     :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
     :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th)
     :track-handle isa.nvsass::mx-sm53-track-handle
     :const-read dev.gpu.nvgpu:mx-vk-const-word
     :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
     :names (isa.nvsass::exit
             isa.nvsass::mov-r isa.nvsass::mov-c isa.nvsass::mov-i isa.nvsass::mov32i
             isa.nvsass::iadd-r isa.nvsass::iadd-c isa.nvsass::iadd-i isa.nvsass::iadd32i isa.nvsass::iadd3-r
             isa.nvsass::lop-r isa.nvsass::lop-c isa.nvsass::lop32i
             isa.nvsass::sel-r isa.nvsass::sel-c
             isa.nvsass::isetp-r isa.nvsass::isetp-c isa.nvsass::isetp-i isa.nvsass::iset-r isa.nvsass::imnmx-r
             isa.nvsass::shl-i isa.nvsass::shr-i isa.nvsass::shl-r
             isa.nvsass::iscadd-r isa.nvsass::iscadd32i isa.nvsass::popc-r
             isa.nvsass::imul-r isa.nvsass::imad-r isa.nvsass::xmad-r isa.nvsass::lea-lr isa.nvsass::shf-lr
             isa.nvsass::icmp-r isa.nvsass::i2i-r
             isa.nvsass::pset isa.nvsass::psetp
             isa.nvsass::bra
             isa.nvsass::fadd-r isa.nvsass::fadd-c isa.nvsass::fmul-r isa.nvsass::ffma-r isa.nvsass::fmnmx-r
             isa.nvsass::fsetp-r isa.nvsass::fset-r isa.nvsass::fcmp-r isa.nvsass::rro-r isa.nvsass::fchk-r isa.nvsass::mufu
             isa.nvsass::ald isa.nvsass::ast isa.nvsass::ipa
             isa.nvsass::texs isa.nvsass::tlds isa.nvsass::tld4s isa.nvsass::tex isa.nvsass::tld
             isa.nvsass::tex-b isa.nvsass::tld-b isa.nvsass::txq-b
             ;; FMUL and FSETP with a constant: refusals of step 9f's corpus that need no new feature (F2I and
             ;; ISCADD with a constant have no plan yet: no gain)
             isa.nvsass::fmul-c isa.nvsass::fsetp-c
             ;; the described instructions that a Switch game's 8248 programs use, and NOP and DEPBAR: with an
             ;; instruction outside this list, a program is refused at its first use (reason 2), so the corpus
             ;; test names the first instruction that has no plan, not the first that is not listed
             isa.nvsass::ffma-cr isa.nvsass::ffma-rc isa.nvsass::ffma-i isa.nvsass::fmul-i isa.nvsass::fmul32i
             isa.nvsass::fadd-i isa.nvsass::fadd32i isa.nvsass::fmnmx-c isa.nvsass::fmnmx-i isa.nvsass::fsetp-i
             isa.nvsass::fset-i isa.nvsass::fset-c isa.nvsass::fcmp-cr isa.nvsass::csetp
             isa.nvsass::f2f-r isa.nvsass::f2f-c isa.nvsass::f2i-r isa.nvsass::f2i-c isa.nvsass::i2f-r isa.nvsass::i2f-c
             isa.nvsass::i2i-c isa.nvsass::dmul-r isa.nvsass::dfma-r isa.nvsass::dadd-r
             isa.nvsass::sel-i isa.nvsass::lop-i isa.nvsass::lop3-r isa.nvsass::lop3-i isa.nvsass::lop3-c
             isa.nvsass::xmad-i isa.nvsass::xmad-cr isa.nvsass::xmad-rc isa.nvsass::iscadd-i isa.nvsass::iscadd-c
             isa.nvsass::iadd3-i isa.nvsass::imnmx-i isa.nvsass::icmp-i isa.nvsass::icmp-cr isa.nvsass::lea-li isa.nvsass::shf-rr
             isa.nvsass::shr-r isa.nvsass::shr-c isa.nvsass::iset-i isa.nvsass::iset-c
             isa.nvsass::bfi-i isa.nvsass::bfi-r isa.nvsass::bfi-rc isa.nvsass::bfi-cr
             isa.nvsass::bfe-i isa.nvsass::bfe-r isa.nvsass::bfe-c
             isa.nvsass::prmt-r isa.nvsass::prmt-rc isa.nvsass::prmt-cr isa.nvsass::prmt-i
             isa.nvsass::r2p-i isa.nvsass::r2p-r isa.nvsass::r2p-c
             isa.nvsass::p2r-i isa.nvsass::p2r-r isa.nvsass::p2r-c isa.nvsass::s2r
             isa.nvsass::ldc isa.nvsass::ldg isa.nvsass::stg isa.nvsass::ldl isa.nvsass::stl
             isa.nvsass::ssy isa.nvsass::sync isa.nvsass::pbk isa.nvsass::brk isa.nvsass::brx isa.nvsass::kil
             isa.nvsass::cal isa.nvsass::jcal isa.nvsass::pret isa.nvsass::ret isa.nvsass::pcnt isa.nvsass::pexit isa.nvsass::cont
             isa.nvsass::bpt
             isa.nvsass::shl-c isa.nvsass::imul-c isa.nvsass::imul-i isa.nvsass::imul32i
             isa.nvsass::imad-rc isa.nvsass::imad-cr isa.nvsass::imad-i isa.nvsass::imad32i
             isa.nvsass::iadd3-c isa.nvsass::imnmx-c
             isa.nvsass::popc-c isa.nvsass::popc-i isa.nvsass::flo-r isa.nvsass::flo-c isa.nvsass::flo-i
             isa.nvsass::lea-lc isa.nvsass::lea-hr isa.nvsass::lea-hc isa.nvsass::shf-li isa.nvsass::shf-ri
             isa.nvsass::icmp-rc isa.nvsass::i2i-i isa.nvsass::cset
             isa.nvsass::ffma32i isa.nvsass::f2f-i isa.nvsass::f2i-i isa.nvsass::i2f-i
             isa.nvsass::dadd-c isa.nvsass::dadd-i isa.nvsass::dmul-c isa.nvsass::dmul-i
             isa.nvsass::dfma-rc isa.nvsass::dfma-cr isa.nvsass::dfma-i
             isa.nvsass::dmnmx-r isa.nvsass::dmnmx-c isa.nvsass::dmnmx-i
             isa.nvsass::dset-r isa.nvsass::dset-c isa.nvsass::dset-i
             isa.nvsass::dsetp-r isa.nvsass::dsetp-c isa.nvsass::dsetp-i
             isa.nvsass::rro-c isa.nvsass::rro-i isa.nvsass::fcmp-rc isa.nvsass::fcmp-i isa.nvsass::fchk-c isa.nvsass::fchk-i
             isa.nvsass::isberd isa.nvsass::txq isa.nvsass::tld4 isa.nvsass::tld4-b isa.nvsass::tmml isa.nvsass::tmml-b
             isa.nvsass::al2p isa.nvsass::cs2r
             isa.nvsass::nop isa.nvsass::depbar isa.nvsass::bar isa.nvsass::membar
             isa.nvsass::cctl isa.nvsass::cctll isa.nvsass::ide)))
;; in ISEL's package, as the translator's own functions are: DEFSTRUCT interns its constructor and accessors in
;; the package of its expansion
(in-package :isel)
(isa.nvsass::mx-define-spv)
(in-package :isa.nvsass)

(defmacro mx-define-sm53-xl ()
  (unless (find-package :sm86vk)
    `(progn
       (declaim (type isel::mxspv-xl *mx-xl*))
       (defvar *mx-xl* (isel::make-mxspv-xl)))))
(mx-define-sm53-xl)
