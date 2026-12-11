;;;; a78c.lisp - the A64 model of a program at EL0 on the Switch 2's Cortex-A78C under an HLE system (Horizon's).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As el0 (model/el0.lisp): A64 at EL0 as ScarletNX's nx.sail fixes it,
;;;; with no state of EL1 to EL3; an exception the program raises is left
;;;; for the machine in A64-EXC. Its features are the EL0 features of the
;;;; Cortex-A78C, which ScarletNX's a64.profile (target ounce, [SCARLETNX])
;;;; reads from the ID registers in the core's TRM (Arm 102226_0002_03):
;;;; ISAR0 #x0010100010211120, ISAR1 #x01200031, PFR0, MMFR1 and MMFR2.
;;;; The src/sys/ounce machine loads it (machine.cmake); a Switch program
;;;; gets el0, so that each build gives UNDEF where its console does
;;;; (Maty's answer (a) to Q3 of the Switch 2's plan).
;;;;
;;;;   :lor        LDLAR, STLLR (FEAT_LOR, ARMv8.1; ldst.lisp)
;;;;   :rcpc       LDAPR (FEAT_LRCPC, ARMv8.3; ldst.lisp)
;;;;   :rcpc2      LDAPUR, STLUR, LDAPURS* (FEAT_LRCPC2, ARMv8.4; ldst.lisp)
;;;;   :lse        CAS, CASP, LDADD .. LDUMIN, SWP (FEAT_LSE, ARMv8.1; lse.lisp)
;;;;   :rdm        SQRDMLAH, SQRDMLSH (FEAT_RDM, ARMv8.1; vint.lisp, vlong.lisp)
;;;;   :dotprod    SDOT, UDOT (FEAT_DotProd, ARMv8.2; vint.lisp, vlong.lisp)
;;;;   :flagm      CFINV, RMIF, SETF8, SETF16 (FEAT_FlagM, ARMv8.4; cond.lisp)
;;;;   :ras        ESB (FEAT_RAS, ARMv8.2; sys.lisp): at EL0 under an HLE
;;;;               system no SError is pending, so it does nothing
;;;;   :pauth      PACIA .. AUTDB, XPAC, PACGA, BRAA .. RETAB, LDRAA, LDRAB
;;;;               (FEAT_PAuth, ARMv8.3; pauth.lisp), with the keys disabled
;;;;               as ScarletNX runs them (Maty's answer (a) to Q4), unless
;;;;               the HLE system gives keys (XSPE_A64_PAC_KEYS)
;;;;   :pauth2     FEAT_PAuth2 (ARMv8.6, optional from ARMv8.3): the code
;;;;               XORed into the pointer, a failed Auth with no error code
;;;;               (ISAR1's APA 3; no FEAT_FPAC, so no fault)
;;;;   :qarma5     ComputePAC is QARMA5 for the four keys (APA) and for
;;;;               PACGA (GPA 1): ISAR1 #x01200031
;;;;
;;;; :va-bits is the size of the program's virtual addresses that XPAC
;;;; strips to: 39, Horizon's address space of a 64-bit process, with no
;;;; top-byte ignore ([SCARLETNX] nx.sail, Strip).
;;;;
;;;; What is here: ARMv8.0-A + LSE, RDM, DotProd, FP16, FlagM, RAS, PAuth2
;;;; with QARMA5, RCpc/RCpc2, LOR. The A78C also has FEAT_PAN and FEAT_UAO,
;;;; which add nothing at EL0. It has no FEAT_JSCVT (FJCVTZS), FEAT_FCMA,
;;;; FEAT_DIT or MSR SSBS (PFR1's SSBS is 1: PSTATE.SSBS without the MSR
;;;; and MRS forms), so they stay undefined (tests/isa/a64/undef.lisp).

(in-package :isa.a64)

(defmodel a78c :family a64 :isa a64
  :doc "A64 at EL0 on the Cortex-A78C under an HLE system: LSE, RDM, DotProd, FP16, FlagM, RAS, PAuth2 with QARMA5 (keys from the system), RCpc, LOR"
  :features (:lor :rcpc :rcpc2 :lse :rdm :dotprod :fp16 :flagm :ras :pauth :pauth2 :qarma5)
  :va-bits 39)
