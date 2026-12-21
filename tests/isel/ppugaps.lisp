;;;; ppugaps.lisp - verify SAT-proved x86-64 plans for PPU fcmp, VMX float, rotate, shift, cmp-CR6 and element load/store.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((host (isel-host :x86))
      (names '(isa.ppc::fcmpu isa.ppc::fcmpo
               isa.ppc::vmaxfp isa.ppc::vminfp isa.ppc::vnmsubfp
               isa.ppc::vrlb isa.ppc::vrlh isa.ppc::vrlw isa.ppc::vsrab
               isa.ppc::vcmpequb isa.ppc::vcmpequh isa.ppc::vcmpequw
               isa.ppc::vcmpgtub isa.ppc::vcmpgtuh isa.ppc::vcmpgtuw
               isa.ppc::vcmpgtsb isa.ppc::vcmpgtsh isa.ppc::vcmpgtsw
               isa.ppc::vcmpeqfp isa.ppc::vcmpgefp isa.ppc::vcmpgtfp
               isa.ppc::vcmpbfp
               isa.ppc::lvebx isa.ppc::lvehx isa.ppc::lvewx
               isa.ppc::stvebx isa.ppc::stvehx isa.ppc::stvewx)))
  (multiple-value-bind (plans refusals)
      (guest-plans 'isa.ppc::ppu host :names names)
    (format t "ppu gaps: ~D/~D planned, ~D refusals~%" (length plans) (length names) (length refusals))
    (dolist (nm names)
      (format t "  ~(~A~): ~D~%" (symbol-name nm) (length (cdr (assoc nm plans)))))
    (unless (and (= (length plans) (length names)) (= (length refusals) 0))
      (error "isel_ppugaps: refusals ~S" refusals))))
